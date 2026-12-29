from __future__ import annotations

import asyncio
import csv
import hashlib
import math
import io
import json
import logging
import os
import re
import threading
from collections import Counter
from pathlib import Path
from typing import Any, Awaitable, Callable, Literal, TypeVar

from dotenv import load_dotenv

from pydantic import BaseModel, ValidationError, field_validator

from .documents import (
    thin_registration_warning,
    DOCUMENT_SEPARATOR_RE,
    clean_document_text,
    extract_text_from_docx,
    extract_text_from_html,
    extract_text_from_xml,
    read_file,
    read_file_as_pdf,
    remove_references,
)
from .embeddings import (
    EmbeddingCorpus,
    build_corpus,
    build_corpus_from_segments,
    get_embedding,
    openai_embed_segments,
    retrieve_relevant_chunks,
)
from .evidence import (
    build_file_evidence_source,
    corpus_segments,
    build_json_evidence_source,
    build_text_evidence_source,
)
from .pdf_parsers import extract_pdf_text
from .text_normalize import decode_bytes
from .report_artifacts import (
    store_manifest,
    store_source_artifacts,
    verify_manifest_artifacts,
)
from . import registries, saved_registration
from .registry_versions import parse_version_selector
from .trials import extract_nct_id, extract_nested_trial_with_metadata
from .llm import (
    _OPENAI_CLIENTS,
    _claude_chat,
    _claude_max_tokens,
    _claude_model,
    _claude_structured,
    _deepseek_model,
    _env_int,
    _env_str,
    _extract_json_payload,
    _message_content_to_text,
    _normalize_reasoning_effort_value,
    _openai_chat_json,
    _openai_chat_text,
    _openai_family_model,
    _gpustack_chat,
    _gpustack_model,
    _qwen_chat,
    _qwen_model,
    _strip_deepseek_reasoning,
    get_deepseek_client,
    get_openai_client,
)
from . import cost_tracking, study_labels
from .dimensions import (
    CLINICAL_DEFAULT_DIMENSIONS,
    PRECLINICAL_DEFAULT_DIMENSIONS,
    _resolve_dimensions,
    append_rr_addons,
)

logger = logging.getLogger(__name__)

load_dotenv()

DEFAULT_MAX_SEGMENTS = 1200
DEFAULT_MAX_CONCURRENT_TASKS = 8

T = TypeVar("T")


def _max_embedding_segments() -> int:
    configured = _env_int("MAX_EMBEDDING_SEGMENTS", DEFAULT_MAX_SEGMENTS)
    return max(100, configured)


def _embedding_model() -> str:
    # EMBEDDINGS_MODEL is the provider-neutral knob (e.g. GPUStack's
    # "qwen3-embedding-0.6b"); OPENAI_EMBEDDING_MODEL is kept for back-compat.
    return _env_str("EMBEDDINGS_MODEL", _env_str("OPENAI_EMBEDDING_MODEL", "text-embedding-3-large"))


def _embedding_max_chunk_tokens() -> int:
    # Small-to-big retrieval: chunks are kept SMALL (tight, readable quotes that match short
    # human extractions and retrieve precisely); the judge is fed expanded neighbour windows
    # at comparison time (see _expand_with_neighbors). Floor lowered to allow experimentation.
    configured = _env_int("EMBEDDING_MAX_CHUNK_TOKENS", 120)
    return max(50, configured)


_comparison_semaphore = asyncio.Semaphore(
    max(1, _env_int("MAX_CONCURRENT_COMPARISON_TASKS", DEFAULT_MAX_CONCURRENT_TASKS))
)


async def run_with_concurrency_limit(func: Callable[[], Awaitable[T]]) -> T:
    """Run a coroutine factory under a shared semaphore to cap concurrent comparisons."""
    async with _comparison_semaphore:
        return await func()


class ComparisonItem(BaseModel):
    dimension: str = ""
    # Reasoning text captured from providers that expose it (e.g. DeepSeek);
    # empty for models that don't. Optional-with-default: old stored payloads
    # simply lack it (report persistence back-compat).
    chain_of_thought: str = ""
    paper_content_quotes: str = ""
    paper_content_summary: str = ""
    registration_content_quotes: str = ""
    registration_content_summary: str = ""
    deviation_judgement: str = ""
    deviation_information: str = ""
    # Elements the judge looked for but could not find in that document's excerpts;
    # drives the targeted full-document verification pass (empty = nothing flagged).
    unlocated_in_paper: str = ""
    unlocated_in_registration: str = ""

    @field_validator(
        "paper_content_quotes",
        "registration_content_quotes",
        mode="before",
    )
    @classmethod
    def _quotes_to_string(cls, v: Any) -> str:
        if v is None:
            return ""
        if isinstance(v, str):
            return v
        if isinstance(v, list):
            parts: list[str] = []
            for item in v:
                try:
                    s = str(item).strip()
                except Exception:
                    s = ""
                if s:
                    parts.append(s)
            return "\n\n".join(parts)
        if isinstance(v, dict):
            # Try common containers for quoted text
            candidates: list[str] = []
            for key in ("quotes", "items", "values", "data"):
                if key in v and isinstance(v[key], list):
                    for item in v[key]:
                        s = str(item).strip()
                        if s:
                            candidates.append(s)
            if candidates:
                return "\n\n".join(candidates)
            try:
                return json.dumps(v, ensure_ascii=False)
            except Exception:
                return str(v)
        return str(v)

    @field_validator(
        "dimension",
        "paper_content_summary",
        "registration_content_summary",
        "deviation_judgement",
        "deviation_information",
        "unlocated_in_paper",
        "unlocated_in_registration",
        mode="before",
    )
    @classmethod
    def _coerce_to_string(cls, v: Any) -> str:
        if v is None:
            return ""
        if isinstance(v, str):
            return v
        if isinstance(v, list):
            parts: list[str] = []
            for item in v:
                try:
                    s = str(item).strip()
                except Exception:
                    s = ""
                if s:
                    parts.append(s)
            return " ".join(parts)
        if isinstance(v, dict):
            # Prefer concatenating string-like values
            vals: list[str] = []
            for val in v.values():
                if isinstance(val, (str, int, float)):
                    vals.append(str(val).strip())
            if vals:
                return " ".join([t for t in vals if t])
            try:
                return json.dumps(v, ensure_ascii=False)
            except Exception:
                return str(v)
        return str(v)


class ThinRegistrationError(ValueError):
    """The registration has almost no text and the caller chose not to run on it."""


class ComparisonResult(BaseModel):
    items: list[ComparisonItem]
    # Live token/cost estimate for the run (see cost_tracking); optional so old
    # stored payloads and bare test results validate unchanged.
    cost: dict[str, Any] | None = None
    # Multi-study isolation outcome, mirroring the Redis task fields of the same
    # name so CLI/batch runs (no Redis) can detect a degraded run: "ok", "failed",
    # "fallback_full_text" (output rejected by the quality gate) or
    # "label_not_found_full_text" (label absent from the paper; isolation skipped).
    # None when isolation was not requested.
    multi_study_isolation: str | None = None
    multi_study_isolation_error: str | None = None
    # Which isolation method produced the text when it succeeded: "labels" or "generative".
    multi_study_isolation_method: str | None = None
    # Whether the paper text points to supplementary material (which is not part of
    # the input unless supplied, e.g. via the CLI's --supplement), plus up to three
    # short matched snippets. None for flows that don't run the detection.
    paper_references_supplement: bool | None = None
    paper_supplement_mentions: list[str] | None = None
    # Trial-registry runs: which registry and registration version were compared
    # (``registries.registration_disclosure``). None for other flows.
    registration: dict[str, Any] | None = None
    # Problems with the inputs that make the verdicts unreliable (currently:
    # "thin_registration", a registration with almost no text). Each is
    # ``{"code", "title", "message", ...}``. None when there is nothing to flag.
    warnings: list[dict[str, Any]] | None = None


class _ComparisonResponseSchema(BaseModel):
    """Schema-constrained decoding shape for judge replies (OpenAI parse()).
    Deliberately EXCLUDES chain_of_thought: that field is captured from the
    provider's reasoning channel, never requested from the model itself."""

    dimension: str = ""
    paper_content_quotes: str = ""
    paper_content_summary: str = ""
    registration_content_quotes: str = ""
    registration_content_summary: str = ""
    deviation_judgement: str = ""
    deviation_information: str = ""
    unlocated_in_paper: str = ""
    unlocated_in_registration: str = ""


def _result_json_with_cost(result_obj: "ComparisonResult") -> str:
    """Serialise a result with the run's current cost snapshot attached, so the
    stored result_json (and the status poll reading it) carries live costs."""
    tracker = cost_tracking.current()
    if tracker is not None:
        result_obj.cost = tracker.snapshot()
    return result_obj.model_dump_json()


def _compute_top_k(total_segments: int, pct: float = 0.1, min_k: int = 6, max_k: int = 20) -> int:
    """Compute a bounded top-k based on a proportion of available segments.

    Short corpora (e.g. an isolated single-study text) get a larger *fraction* so a
    single key fact — a sample size or an exclusion count — isn't cut: at <=40 segments
    we show at least ~45%. Larger corpora keep the ~10% rate. Always bounded by max_k.
    """
    if total_segments <= 0:
        return 0
    estimated = math.ceil(total_segments * pct)
    bounded = max(min_k, estimated)
    if total_segments <= 40:
        bounded = max(bounded, math.ceil(total_segments * 0.45))
    bounded = min(max_k, bounded)
    return min(total_segments, bounded)


def _promote_keyword_hits(
    base_rows: list[tuple[str, str, float]],
    all_rows: list[tuple[str, str, float]],
    keywords: list[str] | None,
    *,
    reserve: int = 2,
    floor_ratio: float = 0.4,
) -> list[tuple[str, str, float]]:
    """Hybrid retrieval guarantee: ensure the best keyword-matching chunks for a
    dimension are shown even when embedding similarity ranked them just outside top-k
    (e.g. a sample-size or exclusion sentence). Promotes up to ``reserve`` not-already-
    selected chunks whose text contains a dimension keyword and whose similarity is at
    least ``floor_ratio`` of the top chunk's — so a stray keyword in an otherwise
    irrelevant chunk isn't force-promoted. ``all_rows`` must be sorted by similarity
    descending (as ``retrieve_relevant_chunks`` returns)."""
    if not keywords:
        return base_rows
    kws = [k.lower() for k in keywords if k]
    if not kws or not all_rows:
        return base_rows
    have = {cid for cid, _t, _s in base_rows}
    top_sim = base_rows[0][2] if base_rows else all_rows[0][2]
    floor = floor_ratio * float(top_sim)
    promoted: list[tuple[str, str, float]] = []
    for cid, text, sim in all_rows:
        if cid in have:
            continue
        if sim < floor:
            break  # sorted desc: nothing further can clear the floor
        low = (text or "").lower()
        if any(k in low for k in kws):
            promoted.append((cid, text, sim))
            if len(promoted) >= reserve:
                break
    return base_rows + promoted


def _judge_context_window() -> int:
    """Small-to-big: how many neighbouring chunks on each side to add around each retrieved
    hit when building the JUDGE's prompt (0 = no expansion, i.e. judge reads only the tight
    retrieved chunks). Display/quotes always remain the tight retrieved chunks."""
    return max(0, _env_int("RAG_JUDGE_CONTEXT_WINDOW", 2))


def _expand_with_neighbors(
    rows: list[tuple[str, str, float]],
    corpus: "EmbeddingCorpus",
    window: int,
) -> list[str]:
    """Expand the retrieved (tight) chunks into their neighbouring chunks for the JUDGE's
    prompt, so it reads coherent source windows instead of isolated fragments. Returns
    labelled ``[CID] text`` strings in source order (retrieved hits keep their relevance
    score; pulled-in neighbours are unscored), de-duplicated where windows overlap. The
    tight retrieved chunks remain what's displayed/quoted — only the prompt is expanded."""
    chunk_ids = list(getattr(corpus, "chunk_ids", []) or [])
    segments = list(getattr(corpus, "segments", []) or [])
    if not rows or not chunk_ids or window <= 0:
        return [f"[{cid}, relevance_score={sim:.3f}] {text}" for cid, text, sim in rows]
    idx_of = {cid: i for i, cid in enumerate(chunk_ids)}
    scored = {cid: sim for cid, _t, sim in rows}
    n = len(chunk_ids)
    keep: set[int] = set()
    for cid, _t, _s in rows:
        i = idx_of.get(cid)
        if i is None:
            continue
        for j in range(max(0, i - window), min(n, i + window + 1)):
            keep.add(j)
    out: list[str] = []
    for i in sorted(keep):
        cid = chunk_ids[i]
        text = segments[i] if i < len(segments) else ""
        if cid in scored:
            out.append(f"[{cid}, relevance_score={scored[cid]:.3f}] {text}")
        else:
            out.append(f"[{cid}] {text}")
    return out


_REFERENCE_HEADING_RE = re.compile(r"^\s*(references|bibliography|works cited)\s*$", re.IGNORECASE | re.MULTILINE)


def _reference_chunk_ids(corpus: "EmbeddingCorpus") -> set[str]:
    """IDs of chunks in the terminal references/bibliography section. Reference lists
    are retrieval noise: citation titles match dimension keywords, and a targeted
    absence-check could 'find' a registered element inside a citation. Detected via
    build-time metadata flags (evidence payloads tag by char span) or, failing that,
    a standalone heading line inside a segment (raw-text corpora keep newlines);
    heading matches in the first 30% of the document are ignored (prose, TOCs).
    The heading fallback stops at the next merged-document separator, so material
    appended after the reference list (e.g. --supplement) stays searchable."""
    flagged = {
        cid
        for cid, meta in zip(corpus.chunk_ids, corpus.metadata or [])
        if isinstance(meta, dict) and meta.get("in_references")
    }
    if flagged:
        return flagged
    segments = corpus.segments or []
    for i, seg in enumerate(segments):
        if _REFERENCE_HEADING_RE.search(seg or "") and i >= max(1, int(len(segments) * 0.3)):
            end = next(
                (j for j in range(i + 1, len(segments)) if DOCUMENT_SEPARATOR_RE.search(segments[j] or "")),
                len(segments),
            )
            return set(corpus.chunk_ids[i:end])
    return set()


# Split on ';'/newlines only OUTSIDE parentheses, so a judge writing
# "pairwise deletion (listwise deletion; complete-case)" keeps one element.
_UNLOCATED_SPLIT_RE = re.compile(r"(?:[;\n](?![^()]*\)))+")
_SYNONYM_GROUP_RE = re.compile(r"\(([^)]*)\)")
_SYNONYM_SEP_RE = re.compile(r"[,;]|\s+or\s+")  # not "/": it occurs inside terms (-1000/RT)

# Cap on augment→re-judge cycles in the targeted verification loop. Each round
# only searches elements not already searched, so the loop converges as soon as
# a judgement stops naming brand-new elements; the cap is a cost/runaway guard.
_MAX_VERIFICATION_ROUNDS = 3


def _split_unlocated(value: str | None, cap: int = 3) -> list[str]:
    """Parse a judge's 'unlocated_in_*' field into at most ``cap`` element strings."""
    items = [s.strip(" .") for s in _UNLOCATED_SPLIT_RE.split(value or "") if s.strip(" .")]
    return [s for s in items if s.lower() not in {"none", "n/a", "na", "-", "empty"}][:cap]


def _element_search_terms(element: str) -> list[str]:
    """The element's name plus any parenthesised synonyms/alternatives, for the
    literal scan. The judge names, in parentheses, both synonyms AND the likely
    alternatives a deviating document would state instead (pairwise → listwise),
    since the alternative is often the strongest evidence of a deviation."""
    name = _SYNONYM_GROUP_RE.sub("", element).strip(" ;,.")
    terms = [name] if name else []
    for group in _SYNONYM_GROUP_RE.findall(element):
        terms.extend(t.strip(" .") for t in _SYNONYM_SEP_RE.split(group) if t.strip(" ."))
    return [t for t in terms if len(t) >= 3]


def _literal_norm(text: str) -> str:
    """Fold case, hyphens and whitespace so 'complete-case' matches 'complete case'."""
    return " ".join((text or "").casefold().replace("-", " ").replace("\u2010", " ").split())


def _verification_sim_threshold() -> float:
    try:
        return float(os.environ.get("VERIFICATION_SIM_THRESHOLD", "0.25"))
    except ValueError:
        return 0.25


# Chunk-ID prefix of the full-paper (pre-isolation) corpus used only by the
# targeted verification pass; distinct from PAPER_ so IDs never collide with the
# isolated corpus's evidence IDs (and never resolve to a displayed quote card).
_FULL_PAPER_CHUNK_PREFIX = "FULLPAPER"
# Serialises lazy corpus builds inside run_comparison, which parallel dimensions
# call from several threads at once.
_LAZY_CORPUS_LOCK = threading.Lock()
# Judge-prompt line for papers that point to supplementary material the run lacks
# (constant per run, so it stays inside the cacheable static prefix).
_SUPPLEMENT_NOTE = (
    "The paper refers to supplementary material, which is NOT part of the input. When a "
    "registered element cannot be located in the paper, say so in 'deviation_information' "
    "(e.g. 'the paper refers to supplementary material, which is not part of the input; the "
    "element may be reported there').\n"
)
_OUTSIDE_ISOLATION_MARK = "[outside the isolated target-study text]"


def _containment_norm(text: str) -> str:
    """Case/whitespace-folded text for substring containment checks across corpora
    whose chunk boundaries differ."""
    return " ".join((text or "").casefold().split())


def _targeted_element_search(
    element: str,
    corpus: "EmbeddingCorpus",
    *,
    exclude_ids: set[str],
    embedding_model: str,
    max_hits: int = 4,
    exclude_contained_in: str | None = None,
) -> list[tuple[str, str, float]]:
    """Search the FULL corpus for one judge-flagged element: cosine hits above a
    similarity floor plus a literal scan for the element's name/synonyms. Returns
    up to ``max_hits`` rows not already shown to the judge; reference-section
    chunks are excluded so citation titles can't corroborate presence. With
    ``exclude_contained_in`` (case/whitespace-folded text already shown), chunks
    whose text is wholly contained in it are skipped too — for searching a
    different corpus than the one the judge's excerpts came from."""
    excluded = exclude_ids | _reference_chunk_ids(corpus)
    if exclude_contained_in:
        excluded |= {
            cid
            for cid, seg in zip(corpus.chunk_ids, corpus.segments)
            if _containment_norm(seg) and _containment_norm(seg) in exclude_contained_in
        }
    semantic: list[tuple[str, str, float]] = []
    try:
        qvec = get_embedding(element, model=embedding_model)
        semantic = [
            row
            for row in retrieve_relevant_chunks(qvec, corpus, top_k=len(corpus.segments))
            if row[0] not in excluded
        ]
    except Exception as exc:  # pragma: no cover - search degrades to the literal scan
        logger.warning("Targeted semantic search failed for %r", element, exc_info=exc)
    threshold = _verification_sim_threshold()
    rows: dict[str, tuple[str, str, float]] = {
        row[0]: row for row in semantic[: max_hits * 3] if row[2] >= threshold
    }
    literal: dict[str, tuple[str, str, float]] = {}
    terms = [_literal_norm(t) for t in _element_search_terms(element)]
    terms = [t for t in terms if t]
    if terms:
        for cid, seg in zip(corpus.chunk_ids, corpus.segments):
            if cid in excluded or cid in rows:
                continue
            hay = _literal_norm(seg)
            if any(t in hay for t in terms):
                literal[cid] = (cid, seg, 0.0)
    if not literal:
        # Floor of evidence beats silence: with no literal match, hand the judge the
        # best semantic candidates even below the threshold (sim > 0 guards degenerate
        # zero vectors); the judge decides whether they bear on the element.
        for row in semantic[:max_hits]:
            if row[2] > 0:
                rows.setdefault(row[0], row)
    # Literal hits carry no similarity score, so a plain score sort would let
    # above-threshold semantic hits crowd out the literal (often alternative-term)
    # match: reserve half the slots for literal hits, fill the rest by score.
    reserved = list(literal.values())[: max(1, max_hits // 2)]
    ranked = sorted(rows.values(), key=lambda r: -r[2])
    chosen = reserved + [r for r in ranked if r[0] not in literal]
    chosen += [r for r in literal.values() if r not in reserved]
    return chosen[:max_hits]


def _ids_in_prompt_blocks(blocks: list[str]) -> set[str]:
    """Chunk IDs already shown to the judge, parsed from '[CID...]' labels."""
    found: set[str] = set()
    for block in blocks:
        found.update(re.findall(r"\[((?:PREREG|PAPER)_\d+)", block or ""))
    return found


def _corpus_cache_key(role: str, text: str) -> str:
    return f"{role}:{hashlib.sha256((text or '').encode('utf-8')).hexdigest()}"


def _augmented_dimension_query(dimension_query: str, dimension_definition: str | None) -> str:
    """The retrieval query for a dimension: its name plus definition (if any).
    Used identically when batch pre-embedding queries and inside run_comparison,
    so the pre-embedded vector keys match what run_comparison looks up."""
    definition = (dimension_definition or "").strip()
    return f"{dimension_query}. {definition}" if definition else dimension_query


def _query_embedding_key(augmented_query: str) -> str:
    return hashlib.sha256(augmented_query.encode("utf-8")).hexdigest()


async def _prebuild_query_embeddings(
    dimensions: list[dict[str, str]], *, embedding_model: str
) -> dict[str, Any]:
    """Embed every dimension's retrieval query in ONE batched call (instead of
    one tiny embedding request per dimension). Returns {query_key: vector} for
    run_comparison to consume; on any failure returns {} so each dimension just
    falls back to its own get_embedding (no correctness impact)."""
    queries: list[str] = []
    for item in dimensions:
        if not isinstance(item, dict):
            continue
        name = (item.get("dimension") or item.get("name") or "").strip()
        if name:
            queries.append(_augmented_dimension_query(name, item.get("definition")))
    if not queries:
        return {}
    try:
        matrix = await asyncio.to_thread(openai_embed_segments, queries, embedding_model)
    except Exception as exc:  # pragma: no cover - degrades to per-dimension embedding
        logger.warning("Batch query pre-embedding failed; falling back per dimension", exc_info=exc)
        return {}
    return {_query_embedding_key(q): vec for q, vec in zip(queries, matrix)}


def _add_evidence_corpus_to_cache(
    corpus_cache: dict[str, EmbeddingCorpus],
    *,
    role: str,
    chunk_prefix: str,
    source_payload: dict[str, Any],
) -> None:
    corpus_cache[_corpus_cache_key(role, source_payload.get("text", ""))] = build_corpus_from_segments(
        source_payload.get("segments") or [],
        model=_embedding_model(),
        chunk_prefix=chunk_prefix,
        max_segments=_max_embedding_segments(),
        metadata=source_payload.get("metadata") or [],
    )


def _assemble_inline_bundle(
    task_id: str | None,
    comparison_type: str,
    source_payloads: list[dict[str, Any]],
) -> tuple[dict[str, Any], dict[str, Any]]:
    """Assemble an in-memory evidence manifest + render_data from the build
    payloads, WITHOUT persisting to Redis/S3. Mirrors the manifest that
    ``_store_evidence_manifest`` builds, but keeps the source entries URL-free so a
    static/offline viewer falls back to text rendering + quote-string tracing
    (no page-image routes to fetch). Used by the CLI's standalone HTML report.
    """
    manifest: dict[str, Any] = {
        "version": 1,
        "task_id": task_id or "local",
        "comparison_type": comparison_type,
        "sources": {},
        "chunks": {},
    }
    render_data: dict[str, Any] = {}
    for payload in source_payloads:
        source = dict(payload["source"])
        source_id = str(source.get("id") or "")
        manifest["sources"][source_id] = source
        manifest["chunks"].update(payload.get("chunks") or {})
        render_data[source_id] = payload.get("render_data") or {}
    return manifest, render_data


async def _store_evidence_manifest(
    *,
    redis_client: Any,
    task_id: str,
    comparison_type: str,
    source_payloads: list[dict[str, Any]],
    ttl_seconds: int,
) -> dict[str, Any]:
    manifest: dict[str, Any] = {
        "version": 1,
        "task_id": task_id,
        "comparison_type": comparison_type,
        "sources": {},
        "chunks": {},
    }
    for payload in source_payloads:
        source = await store_source_artifacts(
            redis_client,
            task_id=task_id,
            source=payload["source"],
            raw_bytes=payload.get("raw_bytes"),
            raw_content_type=payload.get("raw_content_type"),
            render_data=payload.get("render_data") or {},
            ttl_seconds=ttl_seconds,
        )
        manifest["sources"][source["id"]] = source
        manifest["chunks"].update(payload.get("chunks") or {})
    await store_manifest(
        redis_client,
        task_id=task_id,
        manifest=manifest,
        ttl_seconds=ttl_seconds,
    )
    try:
        stats = await verify_manifest_artifacts(
            redis_client,
            task_id=task_id,
            manifest=manifest,
        )
        await redis_client.hset(
            task_id,
            mapping={
                "evidence_status": "ready",
                "evidence_error": "",
                "evidence_storage": "redis",
                "evidence_source_count": stats["source_count"],
                "evidence_chunk_count": stats["chunk_count"],
                "evidence_artifact_count": stats["artifact_count"],
                "evidence_artifact_bytes": stats["artifact_bytes"],
            },
        )
    except Exception as exc:
        raise RuntimeError(f"Evidence manifest save verification failed: {exc}") from exc
    return manifest


async def _persist_evidence_manifest(
    redis_client: Any | None,
    task_id: str | None,
    evidence_manifest: dict[str, Any] | None,
    ttl_seconds: int,
) -> None:
    if not redis_client or not task_id or evidence_manifest is None:
        return
    await store_manifest(
        redis_client,
        task_id=task_id,
        manifest=evidence_manifest,
        ttl_seconds=ttl_seconds,
    )


async def _current_task_ttl(redis_client: Any | None, task_id: str | None) -> int | None:
    """Resolve the TTL (seconds) that evidence artifacts should inherit.

    Honors an explicit `retention` policy on the task hash: "persist" → None
    (no expiry, for signed-in owners' reports); a digit string → that many
    seconds (anonymous reports). Otherwise falls back to the task hash's own
    TTL or the configured default.
    """
    fallback_ttl = max(60, _env_int("TASK_TTL_SECONDS", 3 * 24 * 60 * 60))
    if not redis_client or not task_id:
        return fallback_ttl
    try:
        retention = await redis_client.hget(task_id, "retention")
    except Exception:
        retention = None
    if retention == "persist":
        return None
    if isinstance(retention, str) and retention.isdigit():
        return int(retention)
    try:
        ttl = await redis_client.ttl(task_id)
    except Exception:
        ttl = None
    # Align the evidence lifetime with the report's own: -1 = the task hash is
    # persisted (no expiry) → evidence must persist too (don't let it expire out
    # from under a kept report); >0 = inherit the remaining seconds. Anything
    # else (missing/unknown) falls back, WITHOUT mutating the task hash's expiry
    # — a TTL resolver shouldn't be a side-effecting writer.
    if ttl == -1:
        return None
    if isinstance(ttl, int) and ttl > 0:
        return ttl
    return fallback_ttl


async def _evidence_success_fields(
    redis_client: Any | None,
    task_id: str | None,
    evidence_manifest: dict[str, Any] | None,
) -> dict[str, Any]:
    if not redis_client or not task_id:
        return {}
    if evidence_manifest is None:
        return {
            "evidence_status": "missing",
            "evidence_error": (
                "Evidence manifest was not created by the worker. On Heroku, "
                "ensure the worker dyno is running the same release as the web dyno and rerun the comparison."
            ),
        }
    try:
        stats = await verify_manifest_artifacts(
            redis_client,
            task_id=task_id,
            manifest=evidence_manifest,
        )
        return {
            "evidence_status": "ready",
            "evidence_error": "",
            "evidence_storage": "redis",
            "evidence_source_count": stats["source_count"],
            "evidence_chunk_count": stats["chunk_count"],
            "evidence_artifact_count": stats["artifact_count"],
            "evidence_artifact_bytes": stats["artifact_bytes"],
        }
    except Exception as exc:
        return {
            "evidence_status": "error",
            "evidence_error": f"Could not verify evidence manifest in Redis: {exc}",
        }



# Bump when the isolation prompt below changes so any cached extractions auto-invalidate.
_ISOLATION_PROMPT_VERSION = "2026-11-02.2"


def _isolation_model_tag(client_choice: str, reasoning_effort: str | None) -> str:
    """Identify the model + effort used for isolation, so the (CLI-only) isolation cache
    key changes when the model or reasoning effort changes (no stale extractions)."""
    if client_choice in _OPENAI_CLIENTS:
        effort = _normalize_reasoning_effort_value(
            reasoning_effort or _env_str("OPENAI_EXPERIMENT_REASONING_EFFORT", "medium")
        )
        return f"{_openai_family_model(client_choice, experiment=True)}:{effort}"
    if client_choice == "deepseek":
        return _deepseek_model()
    if client_choice == "qwen":
        return _qwen_model()
    if client_choice == "gpustack":
        return _gpustack_model()
    if client_choice == "claude":
        return _claude_model()
    return client_choice


def _union_isolations(drafts: list[str]) -> str:
    """Union the spans from several independent isolation passes so a sentence is lost
    only if EVERY pass dropped it (the single pass was measured to vary ~20% on
    deviation-relevant content — exclusions, analyses, sample tables). The longest draft
    is the base (most complete single pass; preserves order/headings); substantive
    sentences other drafts caught but the base missed are appended under a markdown
    heading so the boundary-aware chunker keeps them as their own retrievable chunks."""
    drafts = [d for d in drafts if d and d.strip()]
    if not drafts:
        return ""
    if len(drafts) == 1:
        return drafts[0]

    def _sentences(text: str) -> list[str]:
        return [re.sub(r"\s+", " ", s).strip() for s in re.split(r"(?<=[.!?])\s+", text)]

    base = max(drafts, key=len)
    seen = {s.lower() for s in _sentences(base) if len(s) >= 25}
    extras: list[str] = []
    for draft in drafts:
        if draft is base:
            continue
        for sentence in _sentences(draft):
            key = sentence.lower()
            if len(sentence) >= 25 and key not in seen:
                seen.add(key)
                extras.append(sentence)
    if not extras:
        return base
    return (
        base
        + "\n\n## Additional content recovered from parallel isolation passes\n\n"
        + "\n\n".join(extras)
    )


_SUPPLEMENT_REF_RE = re.compile(
    r"\bsupplement(?:al|ary|s)?\b|\bsupporting information\b|\bonline materials?\b",
    re.IGNORECASE,
)


def detect_supplement_references(text: str, *, max_samples: int = 3) -> list[str]:
    """Short snippets where the paper refers to supplementary material ("see the
    Supplement", "Supplementary Table S2", "Supporting Information", "online
    material"). The trailing references section is ignored (journal "Suppl." issues
    and citation titles are not pointers to this paper's supplement). Empty = none."""
    body = remove_references(text or "")
    samples: list[str] = []
    for match in _SUPPLEMENT_REF_RE.finditer(body):
        start = max(0, match.start() - 50)
        snippet = " ".join(body[start : match.end() + 50].split())
        samples.append(("…" if start else "") + snippet + "…")
        if len(samples) >= max_samples:
            break
    return samples


def _read_supplements(paths: list[str]) -> str:
    """Parse supplement files and join them with labelled separators (the paper-side
    mirror of the CLI's --additional-preregistration merge)."""
    parts: list[str] = []
    for index, path in enumerate(paths, start=1):
        source = Path(path)
        if not source.exists():
            raise FileNotFoundError(f"Supplementary material not found: {path}")
        text = read_file(str(source), source.suffix.lower())
        parts.append(
            f"===== Supplementary material {index}: {source.name} =====\n\n{(text or '').strip()}"
        )
    return "\n\n\n".join(parts)


class IsolationRejected(ValueError):
    """The isolation model's output failed the quality gate (a refusal or a
    near-empty extraction); the caller falls back to the full paper text."""


# Refusal phrasings seen from isolation models when the target label can't be
# matched (e.g. 'The paper does not contain a study labeled "Study 1."').
_ISOLATION_REFUSAL_RE = re.compile(
    r"\b(?:does not|doesn't|did not|do not) (?:contain|include|report|describe|mention)\b"
    r"|\bno (?:study|experiment) (?:labell?ed|called|named|numbered)\b"
    r"|\b(?:cannot|can't|could not|couldn't|unable to) (?:find|locate|identify|isolate|extract)\b"
    r"|\bthere (?:is|are) no (?:study|studies|experiment|experiments)\b",
    re.IGNORECASE,
)
_HEADING_LINE_RE = re.compile(
    r"^\s*(?:#{1,6}\s+\S.*|(?:\d+(?:\.\d+)*\.?\s+)?[A-Z][^.!?\n]{0,60})\s*$", re.MULTILINE
)


def _isolation_min_chars(source_chars: int) -> int:
    """Length floor for an accepted isolation: max(2000 chars, 5% of the paper), but
    never above half the source (so very short inputs/fixtures aren't auto-rejected)."""
    return int(min(max(2000, 0.05 * source_chars), 0.5 * source_chars))


def _isolation_rejection_reason(isolated: str, source_text: str) -> str | None:
    """Conservative heuristic quality gate for an isolation draft (no extra LLM call).
    Returns a human-readable reason to reject it, or None to accept. Rejects (1) drafts
    shorter than ``_isolation_min_chars`` of the source and (2) refusal-shaped replies:
    a refusal phrase in the opening lines of a short, heading-less handful of sentences."""
    text = (isolated or "").strip()
    floor = _isolation_min_chars(len(source_text or ""))
    if len(text) < floor:
        return (
            f"isolated text too short ({len(text)} chars; minimum {floor} for a "
            f"{len(source_text or '')}-char paper)"
        )
    sentences = [s for s in re.split(r"(?<=[.!?])\s+", text) if s.strip()]
    if (
        _ISOLATION_REFUSAL_RE.search(text[:400])
        and len(sentences) <= 8
        and not _HEADING_LINE_RE.search(text)
    ):
        snippet = " ".join(text.split())[:120]
        return f"isolation model returned a refusal-shaped reply: {snippet!r}"
    return None


_LABEL_TOKEN_RE = re.compile(r"\b(\d+[a-z]?|[a-z])\s*$", re.IGNORECASE)


def _study_label_in_text(label: str, text: str) -> bool:
    """True if the target-study label (or an obvious variant) occurs in the paper:
    the label verbatim, or its trailing number/letter token prefixed by Study/Studies/
    Experiment/Experiments (so "2", "Study 2" and "Experiment 2" are interchangeable,
    while "Study 1" never matches "Study 10"). Case-insensitive."""
    label = " ".join((label or "").split())
    if not label or not text:
        return False
    tail = r"(?![A-Za-z0-9])"
    variants = [r"(?<![A-Za-z0-9])" + re.escape(label).replace(r"\ ", r"\s+") + tail]
    token = _LABEL_TOKEN_RE.search(label)
    if token is None:
        # A trailing parenthetical ("Experiment 2 (Sample 1)") hides the study token
        # from the end-anchored regex: match on the bare label as well.
        base = re.sub(r"\s*\([^()]*\)$", "", label)
        if base and base != label:
            variants.append(r"(?<![A-Za-z0-9])" + re.escape(base).replace(r"\ ", r"\s+") + tail)
            token = _LABEL_TOKEN_RE.search(base)
    if token:
        tok = re.escape(token.group(1))
        variants.append(rf"\b(?:stud(?:y|ies)|experiments?)\s+{tok}{tail}")
    return any(re.search(v, text, re.IGNORECASE) for v in variants)


def _isolation_llm_text(
    messages: list[dict[str, str]],
    *,
    client_choice: str,
    reasoning_effort: str | None,
    max_tokens: int = 32000,
) -> str:
    """One free-text call to the provider's EXPERIMENT model (isolation and study
    labelling), on the given messages. Returns the reply text."""
    if client_choice in _OPENAI_CLIENTS:
        openai_client = get_openai_client()
        model = _openai_family_model(client_choice, experiment=True)
        normalized_effort = _normalize_reasoning_effort_value(
            reasoning_effort or _env_str("OPENAI_EXPERIMENT_REASONING_EFFORT", "medium")
        )
        return _openai_chat_text(
            openai_client,
            model=model,
            messages=messages,
            reasoning_effort=normalized_effort,
        )
    if client_choice == "deepseek":
        deepseek_client = get_deepseek_client()
        response = deepseek_client.chat.completions.create(
            model=_deepseek_model(),
            messages=messages,
            temperature=0,
        )
        cost_tracking.record_llm_usage(_deepseek_model(), getattr(response, "usage", None))
        raw_content = _message_content_to_text(response.choices[0].message)
        return _strip_deepseek_reasoning(raw_content)
    if client_choice == "qwen":
        # Qwen 3.6 27B (open-weight) via Groq's OpenAI-compatible endpoint.
        return _qwen_chat(messages)
    if client_choice == "gpustack":
        # gpt-oss-120b via Uni Bern GPUStack (reachable only inside the Bern network).
        return _gpustack_chat(messages)
    if client_choice == "claude":
        # Long extraction output; allow a larger token budget than the comparison call.
        return _claude_chat(
            model=_claude_model(),
            messages=messages,
            max_tokens=_claude_max_tokens(max_tokens),
        )
    raise ValueError(f"Invalid client selection for experiment extraction: {client_choice}")


def _isolation_method() -> str:
    """Default multi-study isolation method: "labels" (label the paper's units, filter
    deterministically) or "generative" (the model rewrites the study text). Env
    ISOLATION_METHOD overrides."""
    method = (os.environ.get("ISOLATION_METHOD") or "labels").strip().lower()
    return method if method in {"labels", "generative"} else "labels"


async def extract_experiment_specific_paper_text(
    full_paper_text: str,
    experiment_label: str,
    experiment_note: str | None = None,
    client_choice: str = "openai",
    reasoning_effort: str | None = None,
    cache_dir: str | None = None,
    isolation_passes: int = 1,
    method: str | None = None,
    outcome: dict[str, Any] | None = None,
) -> str:
    """Isolate the text needed to evaluate one target study of a multi-study paper.

    ``method="labels"`` (default): one call labels every paragraph/sentence of the paper
    by study, and the target's text is assembled deterministically from the paper's own
    sentences (see ``study_labels``). If labelling fails (unparseable or unusable labels,
    target not identifiable, quality gate), it falls back to ``"generative"`` isolation.
    ``outcome`` (optional dict) receives ``method`` (the one that produced the text) and
    ``fallback_reason``. Raises like the generative path when both fail."""
    chosen = (method or _isolation_method()).lower()
    if outcome is not None:
        outcome.clear()
    if chosen == "labels" and full_paper_text.strip() and experiment_label.strip():
        try:
            text = await _label_based_study_text(
                full_paper_text,
                experiment_label,
                client_choice=client_choice,
                reasoning_effort=reasoning_effort,
                cache_dir=cache_dir,
            )
            if outcome is not None:
                outcome["method"] = "labels"
            return text
        except Exception as exc:
            logger.warning(
                "Label-based isolation failed (%s: %s); falling back to generative isolation",
                type(exc).__name__,
                exc,
                extra={"study_label": experiment_label},
            )
            if outcome is not None:
                outcome["fallback_reason"] = f"{type(exc).__name__}: {exc}"[:300]
    text = await _generative_study_text(
        full_paper_text,
        experiment_label,
        experiment_note,
        client_choice=client_choice,
        reasoning_effort=reasoning_effort,
        cache_dir=cache_dir,
        isolation_passes=isolation_passes,
    )
    if outcome is not None:
        outcome["method"] = "generative"
    return text


async def _label_based_study_text(
    full_paper_text: str,
    experiment_label: str,
    *,
    client_choice: str,
    reasoning_effort: str | None,
    cache_dir: str | None,
) -> str:
    """Label-based isolation: segment the paper, have the experiment model return
    labels only (cached per paper on the CLI: one label set serves every study), then
    filter deterministically to shared + target units. Raises IsolationRejected when
    the labels are unusable, the target can't be identified, or the result fails the
    quality gate."""
    paras = study_labels.segment(full_paper_text)
    if not paras:
        raise IsolationRejected("paper text has no labellable units")
    rendered = study_labels.render_for_labeller(paras)
    cache_path: Path | None = None
    labels: Any = None
    if cache_dir:
        tag = _isolation_model_tag(client_choice, reasoning_effort)
        key = hashlib.sha256(
            f"{study_labels.LABEL_PROMPT_VERSION}\x00{tag}\x00{rendered}".encode("utf-8")
        ).hexdigest()
        cache_path = Path(cache_dir) / f"study_labels_{key}.json"
        if cache_path.exists():
            try:
                labels = json.loads(cache_path.read_text(encoding="utf-8"))
            except (OSError, ValueError):
                logger.warning("Could not read study-label cache; relabelling", exc_info=True)
                labels = None
            if labels is not None and study_labels.validate_labels(paras, labels):
                labels = None
    if labels is None:
        messages = [
            {"role": "system", "content": study_labels.LABEL_PROMPT},
            {"role": "user", "content": "Label this paper and return the JSON.\n\n" + rendered},
        ]
        raw = await asyncio.to_thread(
            _isolation_llm_text,
            messages,
            client_choice=client_choice,
            reasoning_effort=reasoning_effort,
            max_tokens=16000,
        )
        try:
            labels = json.loads(_extract_json_payload(raw or "") or "")
        except ValueError as exc:
            raise IsolationRejected(f"study labels were not valid JSON ({exc})") from exc
        problems = study_labels.validate_labels(paras, labels)
        if problems:
            raise IsolationRejected("unusable study labels: " + "; ".join(problems))
        if cache_path is not None:
            try:
                cache_path.parent.mkdir(parents=True, exist_ok=True)
                cache_path.write_text(json.dumps(labels), encoding="utf-8")
            except OSError:
                logger.warning("Could not write study-label cache", exc_info=True)
    target = study_labels.resolve_target(labels, experiment_label)
    if target is None:
        found = ", ".join(str(s.get("label") or s.get("id")) for s in labels.get("studies") or [])
        raise IsolationRejected(f'"{experiment_label}" did not match a labelled study ({found})')
    isolated, stats = study_labels.isolate(paras, labels, target)
    if stats["problems"]:
        logger.info("Study-label isolation notes: %s", stats["problems"][:10])
    rejection = _isolation_rejection_reason(isolated, full_paper_text)
    if rejection:
        raise IsolationRejected(rejection)
    logger.info(
        "Label-based isolation kept %d/%d sentences (+%d cross-referenced)",
        stats["kept_sentences"],
        stats["total_sentences"],
        stats["imported_ref_sentences"],
        extra={"study_label": experiment_label, "target_id": target},
    )
    return isolated


async def _generative_study_text(
    full_paper_text: str,
    experiment_label: str,
    experiment_note: str | None = None,
    *,
    client_choice: str = "openai",
    reasoning_effort: str | None = None,
    cache_dir: str | None = None,
    isolation_passes: int = 1,
) -> str:
    """Use a generative LLM to isolate the content needed to evaluate one target study:
    the Introduction, any general/shared content governing all studies (general method,
    shared materials/measures/procedures, transparency/disclosure statements), the target
    study's own section (including method blocks shared across sibling studies), and the
    General Discussion. Other studies' OWN hypotheses/predictions/results are excluded (even
    when stated in the Introduction or General Discussion) so they can't leak into this
    study's comparison. Cross-references to other studies are inlined as verbatim square-
    bracket quotes; section headings are preserved (this also helps boundary-aware chunking).
    (``experiment_label``/``experiment_*`` arg names are kept for API/form stability.)
    """
    if not full_paper_text.strip() or not experiment_label.strip():
        return full_paper_text

    note = (experiment_note or "").strip()
    note_block = (
        f"Additional context from the user about the target study: {note}\n\n" if note else ""
    )
    user_prompt = (
        'You will receive the full text of a paper that reports multiple studies\n'
        '(sometimes labelled "experiments"). You are required to extract ONLY the following, in order, as plain text. Preserve the paper\'s original\n'
        'wording and keep section headings (e.g., "Method", "Participants", "Results"). This should pertain only to the study number defined at the end of this description:\n\n'
        '1) The full Introduction. (If the Introduction states predictions or\n'
        '   hypotheses that pertain specifically to a study OTHER than the target,\n'
        '   omit those particular sentences — keep the general background.)\n\n'
        '2) Any GENERAL or SHARED content that governs all studies, even if it is not\n'
        '   repeated inside the target study\'s own section. This includes: a general\n'
        '   method / "overview of experiments" section; shared materials, measures,\n'
        '   procedures, scenarios, or stimuli; recruitment and sampling details stated\n'
        '   once for the whole series; and any transparency, open-practices,\n'
        '   data-availability, or disclosure statements (e.g., "we report all data\n'
        '   exclusions ... in all experiments"). Include these verbatim.\n\n'
        '3) The full text of the target study (defined below) - its\n'
        '   participants/sample, design, manipulations, measures, procedure, exclusions,\n'
        '   analyses, results, and any study-specific discussion. If the target study\'s\n'
        '   method or materials are described JOINTLY with other studies (e.g., a single\n'
        '   "Method" section covering Studies 3a-3c), include that shared section in full.\n\n'
        '4) The General Discussion.\n\n'
        'Cross-references: when the target study refers to another study instead of\n'
        'restating content (e.g., "we used the same procedure as Study 2", "identical to\n'
        'Experiment 1 except ..."), append - immediately after that reference - a verbatim\n'
        'quote of the referenced content in square brackets. Example: \'we used the same\n'
        'procedure as Study 2 ["Participants were shown images for 500 ms each."]\'.\n\n'
        'Rules:\n'
        '- Preserve original wording and section headings. Do not paraphrase, summarise,\n'
        '  comment, re-order, or invent.\n'
        '- Retain footnotes, table notes, figure/table captions, table contents, and author\n'
        '  notes attached to any content you include (e.g. a footnote on a sentence in the\n'
        '  target study\'s method or results, or a note under one of its tables), verbatim.\n'
        '- If a requested section is absent, omit it — never fabricate content.\n'
        '- EXCLUDE content that belongs specifically to a DIFFERENT study/experiment than\n'
        '  the target: that other study\'s own hypotheses, predictions, manipulations,\n'
        '  measures, analyses, results, and study-specific discussion. Do NOT carry another\n'
        '  study\'s predictions or findings into this extraction even when they appear in the\n'
        '  Introduction or General Discussion. (Genuinely SHARED methodology, materials,\n'
        '  sampling, and transparency statements that apply to all studies are still included\n'
        '  per (2); only another study\'s OWN hypotheses/predictions/results are excluded.)\n'
        '- When uncertain whether shared/general methodology applies to the target study,\n'
        '  INCLUDE it; but when content is another study\'s OWN hypotheses, predictions, or\n'
        '  results, EXCLUDE it.\n\n'
        f"The target study that you need to extract is the Study labelled: '{experiment_label}'.\n\n"
        f"{note_block}"
        'Performing the above extractions, based on the above labelled experiment, on the below full paper text:\n'
        f"{full_paper_text}"
    )

    def _invoke_llm() -> str:
        messages = [
            {
                "role": "system",
                "content": (
                    "You are an expert academic text extractor. From a paper that reports "
                    "multiple studies (sometimes labelled 'experiments'), you extract — verbatim — "
                    "only the content needed to evaluate ONE target study against its preregistration. "
                    "You preserve the original wording and section headings, and you never invent, "
                    "paraphrase, or summarise content."
                ),
            },
            {"role": "user", "content": user_prompt},
        ]
        return _isolation_llm_text(messages, client_choice=client_choice, reasoning_effort=reasoning_effort)

    # Optional, opt-in (CLI-only) isolation cache: the worker/web path passes no cache_dir,
    # so it always re-extracts fresh per job (no cross-job/cross-user reuse). The CLI passes
    # a dir so repeated local runs of the same paper reuse the identical isolated text, making
    # the whole pipeline reproducible across runs. The key folds in the model+effort and a
    # prompt version, so changing any of those invalidates the entry.
    passes = max(1, int(isolation_passes or 1))
    cache_path: Path | None = None
    if cache_dir:
        tag = _isolation_model_tag(client_choice, reasoning_effort)
        key = hashlib.sha256(
            f"{_ISOLATION_PROMPT_VERSION}\x00{tag}\x00passes={passes}\x00{user_prompt}".encode("utf-8")
        ).hexdigest()
        cache_path = Path(cache_dir) / f"isolation_{key}.txt"
        if cache_path.exists():
            try:
                cached = cache_path.read_text(encoding="utf-8").strip()
            except OSError:
                logger.warning("Could not read isolation cache; recomputing", exc_info=True)
                cached = ""
            if cached and _isolation_rejection_reason(cached, full_paper_text) is None:
                logger.info(
                    "Study-specific extraction served from cache",
                    extra={"study_label": experiment_label, "cache_path": str(cache_path)},
                )
                return cached

    if passes == 1:
        cleaned = (await asyncio.to_thread(_invoke_llm) or "").strip()
    else:
        # Belt-and-suspenders: run the isolation N times in parallel and union the spans.
        drafts = [
            (d or "").strip()
            for d in await asyncio.gather(*[asyncio.to_thread(_invoke_llm) for _ in range(passes)])
        ]
        # Gate each draft before the union: one refusal must not poison (or, being
        # the shortest, silently vanish into) an otherwise good ensemble.
        accepted = [d for d in drafts if d and _isolation_rejection_reason(d, full_paper_text) is None]
        cleaned = _union_isolations(accepted or drafts)
        logger.info(
            "Study-specific extraction unioned across %d passes (%d accepted)",
            passes,
            len(accepted),
            extra={"study_label": experiment_label},
        )
    if not cleaned:
        raise ValueError("Received empty experiment-focused extraction from the model")
    # Quality gate: a refusal or near-empty extraction is never used or cached; the
    # caller falls back to the full paper (multi_study_isolation="fallback_full_text").
    rejection = _isolation_rejection_reason(cleaned, full_paper_text)
    if rejection:
        logger.warning(
            "Study-specific extraction rejected by quality gate: %s",
            rejection,
            extra={"study_label": experiment_label},
        )
        raise IsolationRejected(rejection)
    if cache_path is not None:
        try:
            cache_path.parent.mkdir(parents=True, exist_ok=True)
            cache_path.write_text(cleaned, encoding="utf-8")
        except OSError:
            logger.warning("Could not write isolation cache", exc_info=True)
    return cleaned


async def general_preregistration_comparison(
    prereg_path: str,
    prereg_ext: str,
    paper_path: str,
    paper_ext: str,
    client_choice: str,
    parser_choice: str,
    task_id: str | None = None,
    redis_client: Any | None = None,
    selected_dimensions: list[dict[str, str]] | None = None,
    append_previous_output: bool = False,
    pdf_parser: Callable[[str], Awaitable[str]] | None = None,
    dpt_parser: Callable[[str], Awaitable[Any]] | None = None,
    docx_reader: Callable[[str], str] | None = None,
    comparison_runner: Callable[..., ComparisonResult] | None = None,
    reasoning_effort: str | None = None,
    multiple_experiments: str | bool | None = None,
    experiment_number: str | None = None,
    experiment_text: str | None = None,
    evidence_out: dict[str, Any] | None = None,
    num_voters: int = 1,
    isolation_cache_dir: str | None = None,
    isolation_passes: int = 1,
    comparison_context: ComparisonContext = "preregistration",
    supplement_paths: list[str] | None = None,
    on_thin_registration: Callable[[dict[str, Any]], bool] | None = None,
) -> ComparisonResult:
    """``on_thin_registration`` is asked what to do when the registration has
    almost no text (it receives the warning; see ``thin_registration_warning``):
    True runs the comparison with the warning attached, False stops it with
    ``ThinRegistrationError`` before any model is called. Without it the
    comparison runs."""
    cost_tracking.start_run()  # live per-run token/cost accounting
    processed_count = 0
    if prereg_ext == ".pdf":
        try:
            preregistration_input, prereg_parser_used = await extract_pdf_text(
                prereg_path,
                parser_choice=parser_choice,
                pdf_parser=pdf_parser,
                dpt_parser=dpt_parser,
            )
            # Same cleaning as every other registration format (read_file).
            preregistration_input = clean_document_text(preregistration_input, from_pdf=True)
            if task_id and redis_client:
                fields: dict[str, str] = {"prereg_parser_used": prereg_parser_used}
                if prereg_parser_used != (parser_choice or "grobid").lower():
                    fields["status"] = f"Scanned prereg PDF detected; using {prereg_parser_used} fallback"
                await redis_client.hset(task_id, mapping=fields)
        except Exception as exc:
            if task_id and redis_client:
                await redis_client.hset(
                    task_id,
                    mapping={
                        "state": "FAILURE",
                        "status": f"Preregistration parsing failed: {exc}",
                        "processed_dimensions": processed_count,
                    },
                )
            raise
    else:
        try:
            preregistration_input = read_file(prereg_path, prereg_ext)
        except Exception as exc:
            # Name the document + extension so the worker error is self-explanatory
            # (a bare "Unsupported file type" can't be traced to paper vs prereg).
            raise ValueError(
                f"Couldn't read the preregistration ('{prereg_ext or 'unknown'}'): {exc}"
            ) from exc
    # A registration with almost no text (e.g. an OSF stub whose content is held
    # elsewhere): the caller decides whether to go on, before anything is spent.
    thin_warning = (
        thin_registration_warning(preregistration_input)
        if isinstance(preregistration_input, str) and comparison_context == "preregistration"
        else None
    )
    if thin_warning and on_thin_registration is not None and not on_thin_registration(thin_warning):
        raise ThinRegistrationError(
            f"Stopped: only {thin_warning['chars']:,} characters of text could be read from the "
            "registration, which is too little to compare. If its content is in an attached file or "
            "on a linked page, supply that document as the registration."
        )
    try:
        paper_input = read_file_as_pdf(paper_path, paper_ext)
    except Exception as exc:
        raise ValueError(
            f"Couldn't read the paper ('{paper_ext or 'unknown'}'): {exc}"
        ) from exc
    parser_choice_normalized = (parser_choice or "grobid").lower()

    if task_id and redis_client:
        await redis_client.hset(
            task_id,
            mapping={
                "status": f"Parsing paper with {parser_choice_normalized}",
            },
        )
    try:
        if paper_ext == ".pdf":
            extracted_paper_sections, used_parser = await extract_pdf_text(
                paper_input,
                parser_choice=parser_choice_normalized,
                pdf_parser=pdf_parser,
                dpt_parser=dpt_parser,
            )
            if task_id and redis_client:
                # Persist the parser that actually ran (disclosure: the report's
                # "View settings" shows it when it differs from the choice).
                fields: dict[str, str] = {"parser_used": used_parser}
                if used_parser != parser_choice_normalized:
                    fields["status"] = f"Scanned PDF detected; using {used_parser} fallback"
                await redis_client.hset(task_id, mapping=fields)
        elif paper_ext == ".docx":
            reader = docx_reader or extract_text_from_docx
            extracted_paper_sections = reader(paper_input)
        elif paper_ext in (".html", ".htm"):
            extracted_paper_sections = extract_text_from_html(paper_path)
        elif paper_ext == ".xml":
            extracted_paper_sections = extract_text_from_xml(paper_path)
        elif paper_ext == ".txt":
            extracted_paper_sections = decode_bytes(Path(paper_path).read_bytes())  # charset-robust
        else:
            raise ValueError("Problem parsing paper input - try a PDF, DOCX, TXT, HTML, or XML file.")
    except Exception as exc:
        if task_id and redis_client:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "FAILURE",
                    "status": f"Parsing failed: {exc}",
                    "processed_dimensions": processed_count,
                },
            )
        raise

    result_obj = ComparisonResult(items=[])
    # Running on a thin registration: the report says so up front.
    if thin_warning:
        result_obj.warnings = [thin_warning]
        logger.warning(
            "Registration text is thin (%d characters)", thin_warning["chars"], extra={"task_id": task_id}
        )
    if task_id and redis_client:
        # Written empty when there is nothing to flag, so a regenerated report
        # doesn't keep a warning from its previous run.
        await redis_client.hset(
            task_id, mapping={"registration_warning": json.dumps(thin_warning) if thin_warning else ""}
        )
    # Detected on the paper itself, before any supplied supplement is appended.
    supplement_mentions = detect_supplement_references(extracted_paper_sections)
    result_obj.paper_references_supplement = bool(supplement_mentions)
    result_obj.paper_supplement_mentions = supplement_mentions or None
    supplement_text = _read_supplements(list(supplement_paths)) if supplement_paths else ""
    # The judge is told the paper points elsewhere only when that material is absent.
    flag_missing_supplement = bool(supplement_mentions) and not supplement_text
    dimensions_to_compare = _resolve_dimensions(selected_dimensions)
    if comparison_context == "registered_report":
        # RR runs get the add-on dimensions (e.g. outcome-neutral quality checks)
        # on top of whichever discipline set the user selected.
        dimensions_to_compare = append_rr_addons(dimensions_to_compare)
    dimension_names = [item["dimension"] for item in dimensions_to_compare]
    total_dimensions = len(dimensions_to_compare)

    experiment_label = (experiment_number or "").strip()
    experiment_note = (experiment_text or "").strip()
    has_multiple_experiments = False
    if isinstance(multiple_experiments, str):
        has_multiple_experiments = multiple_experiments.strip().lower() == "yes"
    else:
        has_multiple_experiments = bool(multiple_experiments)
    # Told to every per-dimension judgement (also when isolation fails and the full
    # paper is used) so the judge knows which study the registration belongs to.
    target_study = experiment_label if (has_multiple_experiments and experiment_label) else None
    target_study_note = experiment_note if target_study else None
    # The TRUE full paper, handed to the judgement stage only when isolation trimmed
    # it, so the targeted verification pass can reach content isolation dropped
    # (footnotes, table notes, other sections). None = the corpus already is the paper.
    full_paper_text: str | None = None
    target_study_label_found = True
    isolation_status: str | None = None

    if has_multiple_experiments and experiment_label:
        if task_id and redis_client:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "IN_PROGRESS",
                    "result_json": _result_json_with_cost(result_obj),
                    "total_dimensions": total_dimensions,
                    "processed_dimensions": 0,
                    "dimensions": json.dumps(dimension_names),
                    # Quote the user-supplied label: it often already reads "study 1",
                    # which used to render as "Isolating study study 1 text".
                    "status": (
                        f'Isolating "study {experiment_label}" text with the model'
                        if experiment_label.isdigit()
                        else f'Isolating "{experiment_label}" text with the model'
                    ),
                    # Persistent flags so the multi-study outcome is visible on the
                    # report even after later status updates overwrite "status".
                    "multi_study_requested": "1",
                    "multi_study_label": str(experiment_label),
                    "multi_study_isolation": "pending",
                    "multi_study_isolation_error": "",
                },
            )
        isolation_status = "pending"
        isolation_error = ""
        if not _study_label_in_text(experiment_label, extracted_paper_sections):
            # Cheap pre-check: a label that never occurs in the paper (e.g. "Study 1"
            # named only by the registration of a single-study paper) invites a
            # refusal from the isolation model. Skip the call and use the full paper.
            isolation_status = "label_not_found_full_text"
            target_study_label_found = False
            isolation_error = (
                f'The label "{experiment_label}" does not occur in the paper text; '
                "isolation was skipped and the full paper was used"
            )
            logger.warning(
                "Study label not found in paper; skipping isolation",
                extra={"task_id": task_id, "study_label": experiment_label},
            )
            if task_id and redis_client:
                await redis_client.hset(
                    task_id,
                    mapping={
                        "multi_study_isolation": isolation_status,
                        "multi_study_isolation_error": isolation_error[:300],
                        "status": (
                            f"Study {experiment_label} not named in the paper; ran the comparison on the full paper"
                        ),
                    },
                )
        if isolation_status == "pending":
            try:
                isolation_outcome: dict[str, Any] = {}
                canonical_paper_text = await extract_experiment_specific_paper_text(
                    extracted_paper_sections,
                    experiment_label=experiment_label,
                    experiment_note=experiment_note,
                    client_choice=client_choice,
                    reasoning_effort=reasoning_effort,
                    cache_dir=isolation_cache_dir,
                    isolation_passes=isolation_passes,
                    outcome=isolation_outcome,
                )
                full_paper_text = extracted_paper_sections
                extracted_paper_sections = canonical_paper_text
                isolation_status = "ok"
                result_obj.multi_study_isolation_method = isolation_outcome.get("method") or None
                if isolation_outcome.get("fallback_reason"):
                    # Labelling failed and generative isolation stood in: worth knowing in batch runs.
                    isolation_error = "Label-based isolation failed; used generative isolation ({})".format(
                        isolation_outcome["fallback_reason"]
                    )
                logger.info(
                    "Study-specific extraction succeeded",
                    extra={"task_id": task_id, "study_label": experiment_label, "client": client_choice},
                )
                if task_id and redis_client:
                    await redis_client.hset(
                        task_id,
                        mapping={
                            "state": "IN_PROGRESS",
                            "result_json": _result_json_with_cost(result_obj),
                            "total_dimensions": total_dimensions,
                            "processed_dimensions": 0,
                            "dimensions": json.dumps(dimension_names),
                            "multi_study_isolation": "ok",
                            "multi_study_isolation_method": result_obj.multi_study_isolation_method or "",
                            "multi_study_isolation_error": isolation_error[:300],
                            "status": (
                                f"Study {experiment_label} isolated; embedding preregistration and paper"
                            ),
                        },
                    )
            except IsolationRejected as exc:
                # The model answered, but with a refusal or a near-empty extraction:
                # never used, never cached; run on the full paper and flag it distinctly.
                isolation_status = "fallback_full_text"
                isolation_error = f"Isolation output rejected ({exc}); ran on the full paper text"
                logger.warning(
                    "Study-specific extraction rejected (%s); falling back to full paper text",
                    exc,
                    extra={"task_id": task_id, "study_label": experiment_label, "client": client_choice},
                )
                if task_id and redis_client:
                    await redis_client.hset(
                        task_id,
                        mapping={
                            "multi_study_isolation": isolation_status,
                            "multi_study_isolation_error": isolation_error[:300],
                            "status": (
                                f"Could not isolate study {experiment_label}; ran the comparison on the full paper"
                            ),
                        },
                    )
            except Exception as exc:
                # Multi-study isolation is best-effort: on failure we still run the
                # comparison on the FULL paper. But surface it loudly (clear log + a
                # PERSISTENT flag the report can show) so a silently-degraded run on a
                # critical feature isn't mistaken for a successful study-specific one.
                logger.error(
                    "Study-specific extraction FAILED (%s: %s); falling back to full paper text",
                    type(exc).__name__,
                    exc,
                    extra={"task_id": task_id, "study_label": experiment_label, "client": client_choice},
                    exc_info=exc,
                )
                isolation_status = "failed"
                isolation_error = f"{type(exc).__name__}: {exc}"
                if task_id and redis_client:
                    await redis_client.hset(
                        task_id,
                        mapping={
                            "multi_study_isolation": "failed",
                            "multi_study_isolation_error": f"{type(exc).__name__}: {exc}"[:300],
                            "status": (
                                f"Could not isolate study {experiment_label}; ran the comparison on the full paper"
                            ),
                        },
                    )

        result_obj.multi_study_isolation = isolation_status
        result_obj.multi_study_isolation_error = isolation_error[:300] or None

    if supplement_text:
        # Appended AFTER isolation so the isolation model can't drop user-supplied
        # supplements; the full-paper verification corpus gets them too.
        extracted_paper_sections = f"{extracted_paper_sections.rstrip()}\n\n\n{supplement_text}"
        if full_paper_text is not None:
            full_paper_text = f"{full_paper_text.rstrip()}\n\n\n{supplement_text}"

    runner = comparison_runner or run_comparison
    corpus_cache: dict[str, EmbeddingCorpus] = {}
    query_embedding_cache: dict[str, Any] = {}
    evidence_manifest: dict[str, Any] | None = None
    evidence_ttl_seconds = await _current_task_ttl(redis_client, task_id)
    want_evidence = bool(task_id and redis_client) or evidence_out is not None
    if want_evidence:
        if task_id and redis_client:
            await redis_client.hset(
                task_id,
                mapping={
                    "status": "Preparing evidence viewer sources",
                    "evidence_status": "preparing",
                    "evidence_error": "",
                },
            )
        prereg_payload = await asyncio.to_thread(
            build_file_evidence_source,
            source_id="registration",
            label="Preregistration",
            file_path=prereg_path,
            file_ext=prereg_ext,
            text=preregistration_input,
            chunk_prefix="PREREG",
            metadata={"role": "registration", "comparison_type": "general_preregistration"},
            max_chunk_tokens=_embedding_max_chunk_tokens(),
            embedding_model=_embedding_model(),
        )
        # Always the original document: its canonical text (isolated and/or with
        # supplements appended) is chunked, and for a PDF each chunk is placed on the
        # original pages by word alignment; chunks that aren't on the pages (e.g.
        # appended supplements) are found by the viewer's text search instead.
        paper_metadata: dict[str, Any] = {"role": "paper", "comparison_type": "general_preregistration"}
        if isolation_status == "ok":
            paper_metadata["isolated_study"] = experiment_label
        if supplement_text:
            paper_metadata["supplements_appended"] = True
        paper_payload = await asyncio.to_thread(
            build_file_evidence_source,
            source_id="paper",
            label="Paper",
            file_path=paper_input,
            file_ext=paper_ext,
            text=extracted_paper_sections,
            chunk_prefix="PAPER",
            metadata=paper_metadata,
            max_chunk_tokens=_embedding_max_chunk_tokens(),
            embedding_model=_embedding_model(),
        )
        preregistration_input = prereg_payload.get("text") or preregistration_input
        extracted_paper_sections = paper_payload.get("text") or extracted_paper_sections
        await asyncio.to_thread(
            _add_evidence_corpus_to_cache,
            corpus_cache,
            role="prereg",
            chunk_prefix="PREREG",
            source_payload=prereg_payload,
        )
        await asyncio.to_thread(
            _add_evidence_corpus_to_cache,
            corpus_cache,
            role="paper",
            chunk_prefix="PAPER",
            source_payload=paper_payload,
        )
        source_payloads = [prereg_payload, paper_payload]
        if task_id and redis_client:
            evidence_manifest = await _store_evidence_manifest(
                redis_client=redis_client,
                task_id=task_id,
                comparison_type="general_preregistration",
                source_payloads=source_payloads,
                ttl_seconds=evidence_ttl_seconds,
            )
        else:
            evidence_manifest, _ = _assemble_inline_bundle(
                task_id, "general_preregistration", source_payloads
            )

    # Track A (Registered Reports): deterministic carried-forward-text integrity.
    # DISABLED BY DEFAULT (RR_TRACK_A=1 to enable): Jamie wants RR reports to be
    # shape-identical to standard reports — same views, same sections — with only
    # the scaffolding (prompt framing, licensed-changes rule, dimension sets)
    # differing. The engine and its tests remain for a possible future where
    # Track A's findings feed the STANDARD report shape instead of a new panel.
    if comparison_context == "registered_report" and (
        (os.environ.get("RR_TRACK_A") or "").strip().lower() in {"1", "true", "yes", "on"}
    ):
        try:
            if task_id and redis_client:
                await redis_client.hset(
                    task_id, mapping={"status": "Comparing carried-forward Stage 1 text"}
                )
            from .rr_alignment import RR_CLASSIFIER_ENABLED, align_stages, classify_changes

            rr_integrity = await asyncio.to_thread(
                align_stages, preregistration_input, extracted_paper_sections
            )
            if RR_CLASSIFIER_ENABLED and rr_integrity.get("changes"):
                rr_integrity["changes"] = await asyncio.to_thread(
                    classify_changes,
                    rr_integrity["changes"],
                    client_choice=client_choice,
                    reasoning_effort=reasoning_effort,
                )
            if task_id and redis_client:
                await redis_client.hset(
                    task_id, mapping={"rr_integrity": json.dumps(rr_integrity)}
                )
            if evidence_out is not None:
                evidence_out["rr_integrity"] = rr_integrity
        except Exception as exc:  # pragma: no cover - degrade to Track B only
            logger.warning("RR carried-forward alignment failed; Track B continues", exc_info=exc)
    # Inline evidence bundle for callers without Redis (CLI --report-html, demo
    # regeneration). Applies to EVERY general run — it must stay outside the
    # RR/Track-A conditional above.
    if evidence_out is not None:
        inline_manifest, inline_render_data = _assemble_inline_bundle(
            task_id, "general_preregistration", source_payloads
        )
        evidence_out["manifest"] = inline_manifest
        evidence_out["render_data"] = inline_render_data
    logger.info(
        "general_preregistration_comparison start",
        extra={
            "client_choice": client_choice,
            "reasoning_effort": reasoning_effort,
            "total_dimensions": total_dimensions,
        },
    )

    if task_id and redis_client:
        await redis_client.hset(
            task_id,
            mapping={
                "state": "IN_PROGRESS",
                "result_json": _result_json_with_cost(result_obj),
                "total_dimensions": total_dimensions,
                "processed_dimensions": 0,
                "dimensions": json.dumps(dimension_names),
                "status": "Embedding preregistration and paper",
            },
        )

    try:
        if runner is run_comparison:
            # Embed every dimension's retrieval query in one batched call up front.
            query_embedding_cache = await _prebuild_query_embeddings(
                dimensions_to_compare, embedding_model=_embedding_model()
            )
            await _ensure_text_corpora(
                corpus_cache,
                ("prereg", "PREREG", preregistration_input),
                ("paper", "PAPER", extracted_paper_sections),
            )
        if num_voters > 1:
            # Strand-based consensus: independent voters, each with its own append chain.
            result_obj.items.extend(
                await _run_strand_consensus(
                    runner=runner,
                    dimensions=dimensions_to_compare,
                    num_voters=num_voters,
                    preregistration_input=preregistration_input,
                    extracted_paper_sections=extracted_paper_sections,
                    client_choice=client_choice,
                    append_previous_output=append_previous_output,
                    corpus_cache=corpus_cache,
                    query_embedding_cache=query_embedding_cache,
                    reasoning_effort=reasoning_effort,
                    evidence_manifest=evidence_manifest,
                    comparison_context=comparison_context,
                    target_study=target_study,
                    target_study_note=target_study_note,
                    full_paper_text=full_paper_text,
                    paper_references_supplement=flag_missing_supplement,
                    target_study_label_found=target_study_label_found,
                )
            )
        else:

            async def _judge_one(dim: dict[str, Any], previous: list[ComparisonItem] | None) -> ComparisonResult:
                name = (dim.get("dimension") or dim.get("name") or "").strip()
                definition = (dim.get("definition") or "").strip()
                logger.info(
                    "general_preregistration_comparison running dimension",
                    extra={"dimension": name, "reasoning_effort": reasoning_effort},
                )
                if (
                    name == CARRIED_FORWARD_DIMENSION
                    and comparison_context == "registered_report"
                    and runner is run_comparison
                ):
                    return await asyncio.to_thread(
                        run_carried_forward_dimension,
                        preregistration_input,
                        extracted_paper_sections,
                        client_choice,
                        reasoning_effort=reasoning_effort,
                        num_voters=num_voters,
                        definition=definition,
                    )
                return await asyncio.to_thread(
                    runner,
                    preregistration_input,
                    extracted_paper_sections,
                    client_choice,
                    name,
                    dimension_definition=definition,
                    dimension_keywords=dim.get("keywords") or [],
                    num_voters=num_voters,
                    corpus_cache=corpus_cache,
                    query_embedding_cache=query_embedding_cache,
                    reasoning_effort=reasoning_effort,
                    previous_dimension_responses=previous,
                    comparison_context=comparison_context,
                    evidence_manifest=evidence_manifest,
                    target_study=target_study,
                    target_study_note=target_study_note,
                    full_paper_text=full_paper_text,
                    paper_references_supplement=flag_missing_supplement,
                    target_study_label_found=target_study_label_found,
                )

            async def _started(name: str) -> None:
                if task_id and redis_client:
                    await redis_client.hset(
                        task_id, mapping={"status": f"Embedding and retrieving for '{name}'"}
                    )

            async def _done(count: int, name: str) -> None:
                nonlocal processed_count
                processed_count = count
                if append_previous_output:
                    # Sequential run: safe to persist the manifest's growing scores as we go.
                    await _persist_evidence_manifest(
                        redis_client, task_id, evidence_manifest, evidence_ttl_seconds
                    )
                if task_id and redis_client:
                    await redis_client.hset(
                        task_id,
                        mapping={
                            "state": "IN_PROGRESS",
                            "result_json": _result_json_with_cost(result_obj),
                            "processed_dimensions": count,
                            "total_dimensions": total_dimensions,
                            "status": f"Processed {count}/{total_dimensions}: {name}",
                        },
                    )

            await _judge_dimensions(
                dimensions_to_compare,
                result_obj=result_obj,
                append_previous_output=append_previous_output,
                judge_one=_judge_one,
                on_started=_started,
                on_done=_done,
            )
        # Parallel dimensions write relevance scores into the shared manifest from
        # worker threads, so it is persisted once, after they have all finished.
        await _persist_evidence_manifest(redis_client, task_id, evidence_manifest, evidence_ttl_seconds)
    except Exception as exc:
        if task_id and redis_client:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "FAILURE",
                    "status": f"Processing failed: {exc}",
                    "result_json": _result_json_with_cost(result_obj),
                    "processed_dimensions": processed_count,
                    "total_dimensions": total_dimensions,
                },
            )
        raise

    if task_id and redis_client:
        evidence_fields = await _evidence_success_fields(redis_client, task_id, evidence_manifest)
        await redis_client.hset(
            task_id,
            mapping={
                "state": "SUCCESS",
                "result_json": _result_json_with_cost(result_obj),
                "total_dimensions": total_dimensions,
                "processed_dimensions": total_dimensions,
                "dimensions": json.dumps(dimension_names),
                "status": "Report complete",
                **evidence_fields,
            },
        )
    tracker = cost_tracking.current()
    if tracker is not None:
        result_obj.cost = tracker.snapshot()
    return result_obj


def _recovery_disclosure(metadata: dict[str, Any], registration_id: str = "") -> dict[str, Any]:
    """The part of a registry fetch shown in the report's settings: registry,
    version compared and, for ISRCTN, each field's recovery tier."""
    return registries.registration_disclosure(metadata, registration_id)


async def clinical_trial_comparison(
    registration_id: str,
    paper_path: str,
    paper_ext: str,
    client_choice: str,
    task_id: str | None = None,
    redis_client=None,
    parser_choice: str = "grobid",
    pdf_parser: Callable[[str], Awaitable[str]] | None = None,
    dpt_parser: Callable[[str], Awaitable[Any]] | None = None,
    docx_reader: Callable[[str], str] | None = None,
    nct_extractor: Callable[[str], str] | None = None,
    trial_fetcher: Callable[[str], dict[str, dict[str, str]]] | None = None,
    comparison_runner: Callable[..., ComparisonResult] | None = None,
    selected_dimensions: list[dict[str, str]] | None = None,
    append_previous_output: bool = False,
    reasoning_effort: str | None = None,
    num_voters: int = 1,
    registration_version: str | None = None,
    registration_file_path: str | None = None,
    registration_file_ext: str | None = None,
) -> ComparisonResult:
    """Compare a trial-registry record (ClinicalTrials.gov, ISRCTN, EudraCT,
    CTIS, ANZCTR or ChiCTR, told apart by ``registration_id``) to a paper.
    ``registration_version`` picks the registration version (see
    ``registry_versions``); the default is the version in force when the study
    started, where the registry keeps one. ``registration_file_path`` supplies
    the record as a registry page saved from a browser instead of fetching it
    (see ``saved_registration``); ``registration_id`` is then optional."""
    cost_tracking.start_run()  # live per-run token/cost accounting
    logger.info("Started clinical trial comparison", extra={"task_id": task_id})
    trial_metadata: dict[str, Any] = {}
    registration_info: dict[str, Any] | None = None
    version_selector = parse_version_selector(registration_version)
    saved_page_text: str | None = None
    nested_trial: dict[str, dict[str, str]] = {}
    detected = registries.detect_registry(registration_id) if trial_fetcher is None else None
    if nct_extractor is not None and (detected is None or detected[0] == "clinicaltrials.gov"):
        # A caller-supplied extractor decides the ClinicalTrials.gov id.
        detected = ("clinicaltrials.gov", nct_extractor(registration_id))
    if trial_fetcher is not None:
        # Injected registration (tests, offline runs): no registry is contacted.
        registry_label = "ClinicalTrials.gov Registration"
        nested_trial = trial_fetcher((nct_extractor or extract_nct_id)(registration_id))
    elif registration_file_path:
        # The registration is a registry page the user saved; nothing is fetched.
        if redis_client and task_id:
            await redis_client.hset(task_id, mapping={"status": "Reading the saved registration page"})
        saved_page_text, trial_metadata = await asyncio.to_thread(
            saved_registration.read_saved_registration,
            registration_file_path,
            registration_file_ext,
            registration_id=registration_id,
            version=version_selector,
        )
        registration_info = _recovery_disclosure(trial_metadata, trial_metadata.get("registration_id") or "")
        registry_label = f"{registration_info['registry_label']} Registration"
        logger.info(
            "Read saved trial registration: %s",
            registration_info.get("version_label"),
            extra={"task_id": task_id},
        )
        if redis_client and task_id:
            await redis_client.hset(task_id, mapping={"registration_recovery": json.dumps(registration_info)})
    else:
        if detected is None:
            raise ValueError(
                "Unable to find a supported trial registration identifier in the input. "
                + registries.SUPPORTED_IDS_HINT
            )
        registry, canonical_id = detected
        registry_label = f"{registries.REGISTRY_LABELS[registry]} Registration"
        if redis_client and task_id:
            await redis_client.hset(
                task_id, mapping={"status": f"Fetching the {registries.REGISTRY_LABELS[registry]} registration"}
            )
        # ISRCTN keeps no version history (the requested version is reconstructed
        # from the record's change notes); EudraCT and CTIS publish the current
        # record only.
        nested_trial, trial_metadata = await asyncio.to_thread(
            registries.fetch_registration,
            registry,
            canonical_id,
            version_selector,
            ctgov_fetcher=extract_nested_trial_with_metadata,
        )
        registration_info = _recovery_disclosure(trial_metadata, canonical_id)
        logger.info(
            "Fetched trial registration: %s",
            registration_info.get("version_label"),
            extra={"task_id": task_id},
        )
        if redis_client and task_id:
            await redis_client.hset(task_id, mapping={"registration_recovery": json.dumps(registration_info)})
    prereg_text = saved_page_text or "\n\n".join(
        f"{dimension}\n\n" + "\n".join(f"{sub}\n{text}" for sub, text in subcomponents.items())
        for dimension, subcomponents in nested_trial.items()
    )
    dimensions_to_compare = _resolve_dimensions(selected_dimensions, CLINICAL_DEFAULT_DIMENSIONS)
    processed_count = 0
    paper_input = read_file_as_pdf(paper_path, paper_ext)
    parser_choice_normalized = (parser_choice or "grobid").lower()
    if redis_client and task_id:
        await redis_client.hset(
            task_id,
            mapping={"status": f"Parsing paper with {parser_choice_normalized}"},
        )
    try:
        if paper_ext == ".pdf":
            extracted_paper_sections, used_parser = await extract_pdf_text(
                paper_input,
                parser_choice=parser_choice_normalized,
                pdf_parser=pdf_parser,
                dpt_parser=dpt_parser,
            )
            if task_id and redis_client:
                # Persist the parser that actually ran (disclosure: the report's
                # "View settings" shows it when it differs from the choice).
                fields: dict[str, str] = {"parser_used": used_parser}
                if used_parser != parser_choice_normalized:
                    fields["status"] = f"Scanned PDF detected; using {used_parser} fallback"
                await redis_client.hset(task_id, mapping=fields)
        elif paper_ext == ".docx":
            reader = docx_reader or extract_text_from_docx
            extracted_paper_sections = reader(paper_input)
        elif paper_ext in (".html", ".htm"):
            extracted_paper_sections = extract_text_from_html(paper_path)
        elif paper_ext == ".xml":
            extracted_paper_sections = extract_text_from_xml(paper_path)
        elif paper_ext == ".txt":
            extracted_paper_sections = decode_bytes(Path(paper_path).read_bytes())  # charset-robust
        else:
            raise ValueError("Problem parsing paper input - try a PDF, DOCX, TXT, HTML, or XML file.")
    except Exception as exc:
        if redis_client and task_id:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "FAILURE",
                    "status": f"Parsing failed: {exc}",
                    "processed_dimensions": processed_count,
                },
            )
        raise

    result_obj = ComparisonResult(items=[], registration=registration_info)
    dimension_names = [
        (item.get("dimension") or "").strip()
        for item in dimensions_to_compare
        if (item.get("dimension") or "").strip()
    ]
    total_dimensions = len(dimension_names)
    if redis_client and task_id:
        await redis_client.hset(
            task_id,
            mapping={
                "state": "IN_PROGRESS",
                "result_json": _result_json_with_cost(result_obj),
                "total_dimensions": total_dimensions,
                "processed_dimensions": 0,
                "dimensions": json.dumps(dimension_names),
                "status": "Embedding preregistration and paper",
            },
        )
    runner = comparison_runner or run_comparison
    corpus_cache: dict[str, EmbeddingCorpus] = {}
    query_embedding_cache: dict[str, Any] = {}
    evidence_manifest: dict[str, Any] | None = None
    evidence_ttl_seconds = await _current_task_ttl(redis_client, task_id)
    if task_id and redis_client:
        await redis_client.hset(
            task_id,
            mapping={
                "status": "Preparing evidence viewer sources",
                "evidence_status": "preparing",
                "evidence_error": "",
            },
        )
        registration_metadata = {"role": "registration", "comparison_type": "clinical_trials", **trial_metadata}
        if saved_page_text is not None:
            registration_payload = await asyncio.to_thread(
                build_file_evidence_source,
                source_id="registration",
                label=registry_label,
                file_path=registration_file_path,
                file_ext=registration_file_ext or Path(registration_file_path).suffix,
                text=saved_page_text,
                chunk_prefix="PREREG",
                metadata=registration_metadata,
                max_chunk_tokens=_embedding_max_chunk_tokens(),
                embedding_model=_embedding_model(),
            )
        else:
            registration_payload = await asyncio.to_thread(
                build_json_evidence_source,
                source_id="registration",
                label=registry_label,
                data=nested_trial,
                chunk_prefix="PREREG",
                metadata=registration_metadata,
                max_chunk_tokens=_embedding_max_chunk_tokens(),
                embedding_model=_embedding_model(),
            )
        paper_payload = await asyncio.to_thread(
            build_file_evidence_source,
            source_id="paper",
            label="Paper",
            file_path=paper_input,
            file_ext=paper_ext,
            text=extracted_paper_sections,
            chunk_prefix="PAPER",
            metadata={"role": "paper", "comparison_type": "clinical_trials"},
            max_chunk_tokens=_embedding_max_chunk_tokens(),
            embedding_model=_embedding_model(),
        )
        prereg_text = registration_payload.get("text") or prereg_text
        extracted_paper_sections = paper_payload.get("text") or extracted_paper_sections
        await asyncio.to_thread(
            _add_evidence_corpus_to_cache,
            corpus_cache,
            role="prereg",
            chunk_prefix="PREREG",
            source_payload=registration_payload,
        )
        await asyncio.to_thread(
            _add_evidence_corpus_to_cache,
            corpus_cache,
            role="paper",
            chunk_prefix="PAPER",
            source_payload=paper_payload,
        )
        evidence_manifest = await _store_evidence_manifest(
            redis_client=redis_client,
            task_id=task_id,
            comparison_type="clinical_trials",
            source_payloads=[registration_payload, paper_payload],
            ttl_seconds=evidence_ttl_seconds,
        )
    try:
        if runner is run_comparison:
            # Embed every dimension's retrieval query in one batched call up front.
            query_embedding_cache = await _prebuild_query_embeddings(
                dimensions_to_compare, embedding_model=_embedding_model()
            )
            await _ensure_text_corpora(
                corpus_cache,
                ("prereg", "PREREG", prereg_text),
                ("paper", "PAPER", extracted_paper_sections),
            )

        async def _judge_one(dim: dict[str, Any], previous: list[ComparisonItem] | None) -> ComparisonResult:
            return await asyncio.to_thread(
                runner,
                prereg_text,
                extracted_paper_sections,
                client_choice,
                dim.get("dimension", "").strip(),
                dimension_definition=(dim.get("definition") or "").strip(),
                dimension_keywords=dim.get("keywords") or [],
                num_voters=num_voters,
                corpus_cache=corpus_cache,
                query_embedding_cache=query_embedding_cache,
                reasoning_effort=reasoning_effort,
                previous_dimension_responses=previous,
                comparison_context="clinical_trial",
                evidence_manifest=evidence_manifest,
            )

        async def _started(name: str) -> None:
            if redis_client and task_id:
                await redis_client.hset(
                    task_id, mapping={"status": f"Embedding and retrieving for '{name}'"}
                )

        async def _done(count: int, name: str) -> None:
            nonlocal processed_count
            processed_count = count
            if append_previous_output:
                # Sequential run: safe to persist the manifest's growing scores as we go.
                await _persist_evidence_manifest(
                    redis_client, task_id, evidence_manifest, evidence_ttl_seconds
                )
            if redis_client and task_id:
                await redis_client.hset(
                    task_id,
                    mapping={
                        "state": "IN_PROGRESS",
                        "result_json": _result_json_with_cost(result_obj),
                        "processed_dimensions": count,
                        "total_dimensions": total_dimensions,
                        "status": f"LLM judgement complete for '{name}' ({count}/{total_dimensions})",
                    },
                )

        await _judge_dimensions(
            dimensions_to_compare,
            result_obj=result_obj,
            append_previous_output=append_previous_output,
            judge_one=_judge_one,
            on_started=_started,
            on_done=_done,
        )
        # Parallel dimensions write relevance scores into the shared manifest from
        # worker threads, so it is persisted once, after they have all finished.
        await _persist_evidence_manifest(redis_client, task_id, evidence_manifest, evidence_ttl_seconds)
    except Exception as exc:
        if redis_client and task_id:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "FAILURE",
                    "status": f"Processing failed: {exc}",
                    "result_json": _result_json_with_cost(result_obj),
                    "processed_dimensions": processed_count,
                    "total_dimensions": total_dimensions,
                },
            )
        raise

    if redis_client and task_id:
        evidence_fields = await _evidence_success_fields(redis_client, task_id, evidence_manifest)
        await redis_client.hset(
            task_id,
            mapping={
                "state": "SUCCESS",
                "result_json": _result_json_with_cost(result_obj),
                "total_dimensions": total_dimensions,
                "processed_dimensions": total_dimensions,
                "dimensions": json.dumps(dimension_names),
                "status": "Report complete",
                **evidence_fields,
            },
        )
    tracker = cost_tracking.current()
    if tracker is not None:
        result_obj.cost = tracker.snapshot()
    return result_obj


async def animals_trial_comparison(
    registration_id: str,
    paper_path: str,
    paper_ext: str,
    client_choice: str,
    registration_csv_path: str | None = None,
    task_id: str | None = None,
    redis_client=None,
    parser_choice: str = "grobid",
    pdf_parser: Callable[[str], Awaitable[str]] | None = None,
    dpt_parser: Callable[[str], Awaitable[Any]] | None = None,
    docx_reader: Callable[[str], str] | None = None,
    comparison_runner: Callable[..., ComparisonResult] | None = None,
    selected_dimensions: list[dict[str, str]] | None = None,
    append_previous_output: bool = False,
    reasoning_effort: str | None = None,
    num_voters: int = 1,
) -> ComparisonResult:
    cost_tracking.start_run()  # live per-run token/cost accounting
    logger.info(
        "Started animals trial comparison",
        extra={"task_id": task_id, "pct_id": registration_id},
    )
    if not registration_csv_path:
        raise ValueError(
            "Animal trial comparisons currently require a registration CSV with a pct_id column."
        )

    prereg_text = _load_pct_registration_text(registration_id, registration_csv_path)

    dimensions_to_compare = _resolve_dimensions(selected_dimensions, PRECLINICAL_DEFAULT_DIMENSIONS)
    processed_count = 0
    paper_input = read_file_as_pdf(paper_path, paper_ext)
    parser_choice_normalized = (parser_choice or "grobid").lower()
    if redis_client and task_id:
        await redis_client.hset(
            task_id,
            mapping={"status": f"Parsing paper with {parser_choice_normalized}"},
        )
    try:
        if paper_ext == ".pdf":
            extracted_paper_sections, used_parser = await extract_pdf_text(
                paper_input,
                parser_choice=parser_choice_normalized,
                pdf_parser=pdf_parser,
                dpt_parser=dpt_parser,
            )
            if task_id and redis_client:
                # Persist the parser that actually ran (disclosure: the report's
                # "View settings" shows it when it differs from the choice).
                fields: dict[str, str] = {"parser_used": used_parser}
                if used_parser != parser_choice_normalized:
                    fields["status"] = f"Scanned PDF detected; using {used_parser} fallback"
                await redis_client.hset(task_id, mapping=fields)
        elif paper_ext == ".docx":
            reader = docx_reader or extract_text_from_docx
            extracted_paper_sections = reader(paper_input)
        elif paper_ext in (".html", ".htm"):
            extracted_paper_sections = extract_text_from_html(paper_path)
        elif paper_ext == ".xml":
            extracted_paper_sections = extract_text_from_xml(paper_path)
        elif paper_ext == ".txt":
            extracted_paper_sections = decode_bytes(Path(paper_path).read_bytes())  # charset-robust
        else:
            raise ValueError("Problem parsing paper input - try a PDF, DOCX, TXT, HTML, or XML file.")
    except Exception as exc:
        if redis_client and task_id:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "FAILURE",
                    "status": f"Parsing failed: {exc}",
                    "processed_dimensions": processed_count,
                },
            )
        raise

    result_obj = ComparisonResult(items=[])
    dimension_names = [
        (item.get("dimension") or "").strip()
        for item in dimensions_to_compare
        if (item.get("dimension") or "").strip()
    ]
    total_dimensions = len(dimension_names)
    if redis_client and task_id:
        await redis_client.hset(
            task_id,
            mapping={
                "state": "IN_PROGRESS",
                "result_json": _result_json_with_cost(result_obj),
                "total_dimensions": total_dimensions,
                "processed_dimensions": 0,
                "dimensions": json.dumps(dimension_names),
            },
        )

    runner = comparison_runner or run_comparison
    corpus_cache: dict[str, EmbeddingCorpus] = {}
    query_embedding_cache: dict[str, Any] = {}
    evidence_manifest: dict[str, Any] | None = None
    evidence_ttl_seconds = await _current_task_ttl(redis_client, task_id)
    if task_id and redis_client:
        await redis_client.hset(
            task_id,
            mapping={
                "status": "Preparing evidence viewer sources",
                "evidence_status": "preparing",
                "evidence_error": "",
            },
        )
        registration_payload = await asyncio.to_thread(
            build_text_evidence_source,
            source_id="registration",
            label="PCT Registration",
            text=prereg_text,
            chunk_prefix="PREREG",
            kind="text",
            metadata={"role": "registration", "comparison_type": "animals_trials", "registration_id": registration_id},
            raw_bytes=prereg_text.encode("utf-8"),
            raw_content_type="text/plain; charset=utf-8",
            raw_filename=f"{registration_id or 'registration'}.txt",
            max_chunk_tokens=_embedding_max_chunk_tokens(),
            embedding_model=_embedding_model(),
        )
        paper_payload = await asyncio.to_thread(
            build_file_evidence_source,
            source_id="paper",
            label="Paper",
            file_path=paper_input,
            file_ext=paper_ext,
            text=extracted_paper_sections,
            chunk_prefix="PAPER",
            metadata={"role": "paper", "comparison_type": "animals_trials"},
            max_chunk_tokens=_embedding_max_chunk_tokens(),
            embedding_model=_embedding_model(),
        )
        prereg_text = registration_payload.get("text") or prereg_text
        extracted_paper_sections = paper_payload.get("text") or extracted_paper_sections
        await asyncio.to_thread(
            _add_evidence_corpus_to_cache,
            corpus_cache,
            role="prereg",
            chunk_prefix="PREREG",
            source_payload=registration_payload,
        )
        await asyncio.to_thread(
            _add_evidence_corpus_to_cache,
            corpus_cache,
            role="paper",
            chunk_prefix="PAPER",
            source_payload=paper_payload,
        )
        evidence_manifest = await _store_evidence_manifest(
            redis_client=redis_client,
            task_id=task_id,
            comparison_type="animals_trials",
            source_payloads=[registration_payload, paper_payload],
            ttl_seconds=evidence_ttl_seconds,
        )
    try:
        if runner is run_comparison:
            # Embed every dimension's retrieval query in one batched call up front.
            query_embedding_cache = await _prebuild_query_embeddings(
                dimensions_to_compare, embedding_model=_embedding_model()
            )
            await _ensure_text_corpora(
                corpus_cache,
                ("prereg", "PREREG", prereg_text),
                ("paper", "PAPER", extracted_paper_sections),
            )

        async def _judge_one(dim: dict[str, Any], previous: list[ComparisonItem] | None) -> ComparisonResult:
            return await asyncio.to_thread(
                runner,
                prereg_text,
                extracted_paper_sections,
                client_choice,
                dim.get("dimension", "").strip(),
                dimension_definition=(dim.get("definition") or "").strip(),
                dimension_keywords=dim.get("keywords") or [],
                num_voters=num_voters,
                corpus_cache=corpus_cache,
                query_embedding_cache=query_embedding_cache,
                reasoning_effort=reasoning_effort,
                previous_dimension_responses=previous,
                comparison_context="preclinical",
                evidence_manifest=evidence_manifest,
            )

        async def _started(name: str) -> None:
            if redis_client and task_id:
                await redis_client.hset(
                    task_id, mapping={"status": f"Embedding and retrieving for '{name}'"}
                )

        async def _done(count: int, name: str) -> None:
            nonlocal processed_count
            processed_count = count
            if append_previous_output:
                # Sequential run: safe to persist the manifest's growing scores as we go.
                await _persist_evidence_manifest(
                    redis_client, task_id, evidence_manifest, evidence_ttl_seconds
                )
            if redis_client and task_id:
                await redis_client.hset(
                    task_id,
                    mapping={
                        "state": "IN_PROGRESS",
                        "result_json": _result_json_with_cost(result_obj),
                        "processed_dimensions": count,
                        "total_dimensions": total_dimensions,
                        "status": f"LLM judgement complete for '{name}' ({count}/{total_dimensions})",
                    },
                )

        await _judge_dimensions(
            dimensions_to_compare,
            result_obj=result_obj,
            append_previous_output=append_previous_output,
            judge_one=_judge_one,
            on_started=_started,
            on_done=_done,
        )
        # Parallel dimensions write relevance scores into the shared manifest from
        # worker threads, so it is persisted once, after they have all finished.
        await _persist_evidence_manifest(redis_client, task_id, evidence_manifest, evidence_ttl_seconds)
    except Exception as exc:
        if redis_client and task_id:
            await redis_client.hset(
                task_id,
                mapping={
                    "state": "FAILURE",
                    "status": f"Processing failed: {exc}",
                    "result_json": _result_json_with_cost(result_obj),
                    "processed_dimensions": processed_count,
                    "total_dimensions": total_dimensions,
                },
            )
        raise

    if redis_client and task_id:
        evidence_fields = await _evidence_success_fields(redis_client, task_id, evidence_manifest)
        await redis_client.hset(
            task_id,
            mapping={
                "state": "SUCCESS",
                "result_json": _result_json_with_cost(result_obj),
                "total_dimensions": total_dimensions,
                "processed_dimensions": total_dimensions,
                "dimensions": json.dumps(dimension_names),
                "status": "Report complete",
                **evidence_fields,
            },
        )
    tracker = cost_tracking.current()
    if tracker is not None:
        result_obj.cost = tracker.snapshot()
    return result_obj


def _dimension_concurrency() -> int:
    """How many dimensions of ONE job are judged at once (when no append chain links
    them). Bounded per job; the worker separately bounds concurrent jobs."""
    return max(1, _env_int("DIMENSION_CONCURRENCY", 4))


def _build_text_corpus(text: str, chunk_prefix: str) -> EmbeddingCorpus:
    """Embedding corpus over ``text`` with exactly the segments (and reference flags)
    the evidence builder would produce, so a run without the evidence viewer (plain
    CLI, evaluation scripts) retrieves over the same text as the web app."""
    segments, metadata = corpus_segments(
        text, max_chunk_tokens=_embedding_max_chunk_tokens(), embedding_model=_embedding_model()
    )
    return build_corpus_from_segments(
        segments,
        model=_embedding_model(),
        chunk_prefix=chunk_prefix,
        max_segments=_max_embedding_segments(),
        metadata=metadata,
    )


async def _ensure_text_corpora(
    corpus_cache: dict[str, EmbeddingCorpus], *docs: tuple[str, str, str]
) -> None:
    """Build (role, chunk_prefix, text) corpora into the cache under the keys
    run_comparison looks up, once, before dimensions fan out. Without this, parallel
    dimensions (or consensus strands) each saw an empty cache and embedded the same
    documents concurrently. Already-cached corpora (e.g. from the evidence builder)
    are left alone."""
    for role, prefix, text in docs:
        key = _corpus_cache_key(role, text)
        if key in corpus_cache:
            continue
        corpus_cache[key] = await asyncio.to_thread(_build_text_corpus, text, prefix)


async def _judge_dimensions(
    dimensions: list[dict[str, Any]],
    *,
    result_obj: "ComparisonResult",
    append_previous_output: bool,
    judge_one: Callable[[dict[str, Any], list["ComparisonItem"] | None], Awaitable["ComparisonResult"]],
    on_started: Callable[[str], Awaitable[None]] | None = None,
    on_done: Callable[[int, str], Awaitable[None]] | None = None,
) -> None:
    """Judge every dimension, appending items to ``result_obj`` in DIMENSION order.

    With ``append_previous_output`` each judgement sees the items before it, so the
    dimensions run strictly in sequence (unchanged behaviour). Otherwise they are
    independent and run concurrently, up to ``_dimension_concurrency()`` at a time;
    ``result_obj.items`` is rebuilt in dimension order as each finishes, so partial
    results stay ordered. ``on_done(completed_count, name)`` fires after each one."""
    named = [
        (d, (d.get("dimension") or d.get("name") or "").strip())
        for d in dimensions
        if isinstance(d, dict) and (d.get("dimension") or d.get("name") or "").strip()
    ]
    if append_previous_output or len(named) <= 1:
        for count, (dim, name) in enumerate(named, start=1):
            previous = list(result_obj.items) if (append_previous_output and result_obj.items) else None
            if previous:
                logger.info(
                    "Appending %d prior dimension responses for '%s'", len(previous), name
                )
            if on_started is not None:
                await on_started(name)
            comparison = await judge_one(dim, previous)
            result_obj.items.extend(comparison.items)
            if on_done is not None:
                await on_done(count, name)
        return

    base = list(result_obj.items)
    slots: list[list[ComparisonItem] | None] = [None] * len(named)
    gate = asyncio.Semaphore(_dimension_concurrency())
    completed = 0

    async def _one(index: int, dim: dict[str, Any], name: str) -> None:
        nonlocal completed
        async with gate:
            if on_started is not None:
                await on_started(name)
            comparison = await judge_one(dim, None)
        slots[index] = list(comparison.items)
        result_obj.items = base + [item for slot in slots if slot for item in slot]
        completed += 1
        if on_done is not None:
            await on_done(completed, name)

    await asyncio.gather(*(_one(i, dim, name) for i, (dim, name) in enumerate(named)))


def _normalize_comparison_payload(payload: Any) -> dict[str, Any]:
    """Attempt to coerce LLM output to the expected ComparisonItem shape.

    - Accept a top-level list and take the first object.
    - Accept a top-level object with an 'items' list and take its first element.
    - Ensure all expected string fields exist, coercing lists/dicts to strings.
    - Join multiple quotes into a single string for the two quotes fields.
    """
    # Drill into common wrappers
    candidate = payload
    if isinstance(candidate, list):
        candidate = next((x for x in candidate if isinstance(x, dict)), {})
    if isinstance(candidate, dict) and "items" in candidate and isinstance(candidate["items"], list):
        inner = next((x for x in candidate["items"] if isinstance(x, dict)), None)
        if inner is not None:
            candidate = inner

    if not isinstance(candidate, dict):
        try:
            # As a last resort try to parse a stringified JSON inside
            if isinstance(candidate, str):
                maybe = _extract_json_payload(candidate)
                candidate = json.loads(maybe)
        except Exception:
            candidate = {}

    expected_keys = [
        "dimension",
        "paper_content_quotes",
        "paper_content_summary",
        "registration_content_quotes",
        "registration_content_summary",
        "deviation_judgement",
        "deviation_information",
        "unlocated_in_paper",
        "unlocated_in_registration",
    ]

    normalized: dict[str, Any] = {}
    for key in expected_keys:
        value = candidate.get(key)
        if key in ("paper_content_quotes", "registration_content_quotes"):
            if value is None:
                normalized[key] = ""
            elif isinstance(value, list):
                normalized[key] = "\n\n".join(str(x).strip() for x in value if f"{x}".strip())
            elif isinstance(value, dict):
                # try to pull list-like content
                parts: list[str] = []
                for k in ("quotes", "items", "values", "data"):
                    v = value.get(k)
                    if isinstance(v, list):
                        parts.extend(str(x).strip() for x in v if f"{x}".strip())
                if parts:
                    normalized[key] = "\n\n".join(parts)
                else:
                    try:
                        normalized[key] = json.dumps(value, ensure_ascii=False)
                    except Exception:
                        normalized[key] = str(value)
            else:
                normalized[key] = str(value)
        else:
            if value is None:
                normalized[key] = ""
            elif isinstance(value, list):
                normalized[key] = " ".join(str(x).strip() for x in value if f"{x}".strip())
            elif isinstance(value, dict):
                vals = [str(v).strip() for v in value.values() if isinstance(v, (str, int, float)) and f"{v}".strip()]
                if vals:
                    normalized[key] = " ".join(vals)
                else:
                    try:
                        normalized[key] = json.dumps(value, ensure_ascii=False)
                    except Exception:
                        normalized[key] = str(value)
            else:
                normalized[key] = str(value)

    return normalized


def _search_first_text_fragment(payload: Any) -> str:
    if isinstance(payload, str):
        candidate = payload.strip()
        if candidate:
            return candidate
        return ""
    if isinstance(payload, dict):
        prioritized_keys = ("content", "text", "output_text", "answer", "message", "value")
        for key in prioritized_keys:
            if key in payload:
                found = _search_first_text_fragment(payload[key])
                if found:
                    return found
        for value in payload.values():
            found = _search_first_text_fragment(value)
            if found:
                return found
        return ""
    if isinstance(payload, list):
        for item in payload:
            found = _search_first_text_fragment(item)
            if found:
                return found
    return ""


ComparisonContext = Literal["preregistration", "clinical_trial", "preclinical", "registered_report"]


# Anthropic tool schema mirroring ComparisonItem — forcing this tool gives Claude
# schema-constrained (always-parseable) JSON, the equivalent of OpenAI's .parse().
_COMPARISON_TOOL: dict[str, Any] = {
    "name": "record_comparison",
    "description": "Record the structured preregistration-vs-paper comparison for this dimension.",
    "input_schema": {
        "type": "object",
        "properties": {
            "dimension": {"type": "string"},
            "paper_content_quotes": {
                "type": "string",
                "description": "Direct quotes from the paper excerpts, keeping their [PAPER_####] evidence IDs; join multiple quotes with two newlines.",
            },
            "paper_content_summary": {"type": "string"},
            "registration_content_quotes": {
                "type": "string",
                "description": "Direct quotes from the registration excerpts, keeping their [PREREG_####] evidence IDs; join multiple quotes with two newlines.",
            },
            "registration_content_summary": {"type": "string"},
            "deviation_judgement": {
                "type": "string",
                "description": (
                    "'yes' if any deviation exists (judged against the registered specification as literally "
                    "stated: an exact registered value must match exactly; a satisfied registered bound/range/"
                    "condition is not a deviation; the same referent under a different label/abbreviation is not "
                    "a deviation; unregistered additions of new design/analysis units ARE deviations unless a "
                    "registered clause licenses them within its stated scope). 'no' only if every element the "
                    "REGISTRATION specifies is affirmatively reported in the paper and matches in substance — "
                    "unverifiable unregistered or peripheral details do not downgrade 'no'. 'missing' if a "
                    "materially relevant registered element cannot be verified, or neither document addresses "
                    "the dimension. For elements you cannot find in the excerpts, list them in "
                    "unlocated_in_paper/unlocated_in_registration and still give your best verdict. "
                    "Precedence: yes > missing > no; mutual silence is 'missing', never 'no'."
                ),
            },
            "deviation_information": {"type": "string"},
            "unlocated_in_paper": {
                "type": "string",
                "description": "Elements looked for but not found in the paper excerpts (semicolon-separated, with synonyms in parentheses); empty string if none.",
            },
            "unlocated_in_registration": {
                "type": "string",
                "description": "Elements looked for but not found in the registration excerpts (semicolon-separated, with synonyms in parentheses); empty string if none.",
            },
        },
        "required": [
            "dimension",
            "paper_content_quotes",
            "paper_content_summary",
            "registration_content_quotes",
            "registration_content_summary",
            "deviation_judgement",
            "deviation_information",
            "unlocated_in_paper",
            "unlocated_in_registration",
        ],
    },
}


def _dispatch_judgement(
    messages: list[dict[str, str]],
    *,
    client_choice: str,
    reasoning_effort: str | None,
    response_model: type | None = None,
    claude_tool: dict[str, Any] | None = None,
) -> str:
    """Send the assembled prompt to the chosen provider and return the raw reply text
    (expected to be a single JSON object). Provider-specific extraction only; parsing,
    retrying, and validation are handled by the caller. ``response_model`` /
    ``claude_tool`` override the schema-constrained decoding shape (defaults:
    ComparisonItem / the comparison tool) so other flows can reuse the provider
    plumbing with their own schema."""
    if client_choice in _OPENAI_CLIENTS:
        openai_client = get_openai_client()
        model = _openai_family_model(client_choice)
        normalized_effort = (reasoning_effort or "medium").strip().lower()
        if normalized_effort not in {"low", "medium", "high"}:
            normalized_effort = "medium"
        try:
            response = openai_client.chat.completions.parse(
                model=model,
                messages=messages,
                reasoning_effort=normalized_effort,
                response_format=response_model or _ComparisonResponseSchema,
            )
            cost_tracking.record_llm_usage(model, getattr(response, "usage", None))
            return response.choices[0].message.content
        except Exception as exc:
            logger.info(
                "OpenAI parse() failed; falling back to JSON mode",
                extra={"model": model},
                exc_info=exc,
            )
            return _openai_chat_json(
                openai_client,
                model=model,
                messages=messages,
                reasoning_effort=normalized_effort,
            )
    if client_choice == "deepseek":
        deepseek_client = get_deepseek_client()
        response = deepseek_client.chat.completions.create(
            model=_deepseek_model(),
            messages=messages,
            temperature=0,
            response_format={"type": "json_object"},
        )
        cost_tracking.record_llm_usage(_deepseek_model(), getattr(response, "usage", None))
        message = response.choices[0].message
        # DeepSeek reasoning models expose chain-of-thought separately; capture it.
        cost_tracking.stash_reasoning(getattr(message, "reasoning_content", None))
        raw_content = _message_content_to_text(message)
        if not raw_content:
            message_dump = None
            if hasattr(message, "model_dump_json"):
                try:
                    message_dump = json.loads(message.model_dump_json())
                except Exception:
                    message_dump = message.model_dump()
            elif hasattr(message, "model_dump"):
                message_dump = message.model_dump()
            raw_content = _search_first_text_fragment(message_dump)
            if not raw_content:
                response_dump = None
                if hasattr(response, "model_dump_json"):
                    try:
                        response_dump = json.loads(response.model_dump_json())
                    except Exception:
                        response_dump = response.model_dump()
                elif hasattr(response, "model_dump"):
                    response_dump = response.model_dump()
                raw_content = _search_first_text_fragment(response_dump)
            if not raw_content:
                logger.warning(
                    "DeepSeek response returned empty content",
                    extra={"response_id": getattr(response, "id", None), "message_dump": message_dump},
                )
        return _strip_deepseek_reasoning(raw_content)
    if client_choice == "qwen":
        return _qwen_chat(messages, use_json_mode=True)
    if client_choice == "gpustack":
        return _gpustack_chat(messages, use_json_mode=True)
    if client_choice == "claude":
        # Forced tool call => schema-constrained JSON (Claude has no response_format),
        # which removes the sporadic unescaped-quote parse failures.
        return _claude_structured(messages, model=_claude_model(), tool=claude_tool or _COMPARISON_TOOL)
    raise ValueError("Invalid client selection")


_CITED_ID_RE = re.compile(r"(?:PAPER|PREREG)_\d+")


def _judge_cited_ids(item: ComparisonItem) -> set[str]:
    """Every evidence ID the judge cited anywhere in its output — the quote fields
    (bare IDs under quotes-as-IDs, IDs kept in text otherwise), both summaries, and
    the rationale. The union keeps any ID the visible report text references
    resolvable to a displayed quote card."""
    text = " ".join(
        filter(
            None,
            [
                item.paper_content_quotes,
                item.registration_content_quotes,
                item.paper_content_summary,
                item.registration_content_summary,
                item.deviation_information,
            ],
        )
    )
    return set(_CITED_ID_RE.findall(text))


def _filter_display_quotes(retrieved_rows: list[str], cited_ids: set[str]) -> str:
    """Quote cards show the excerpts that ground the judgement, not everything
    retrieved. Keep the retrieved rows (in retrieval/score order) whose chunk ID the
    judge cited; if the judge cited nothing recognisable, fall back to ALL retrieved
    rows so the evidence panel is never empty."""
    if cited_ids:
        kept = [
            row
            for row in retrieved_rows
            if (m := _CITED_ID_RE.search(row)) and m.group(0) in cited_ids
        ]
        if kept:
            return "\n\n".join(kept)
    return "\n\n".join(retrieved_rows)


def _degraded_item(dimension_query: str, paper_top: list[str], prereg_top: list[str]) -> ComparisonItem:
    """Fallback shown when no parseable judgement could be produced for a dimension
    (keeps the deterministic retrieved quotes so the evidence panel is still useful)."""
    return ComparisonItem(
        dimension=dimension_query,
        deviation_judgement="Insufficient evidence",
        deviation_information=(
            "RegCheck couldn’t parse the model’s response for this dimension, so no "
            "judgement was made. The retrieved quotes are shown below; re-running or "
            "choosing a different model may help."
        ),
        paper_content_quotes="\n\n".join(paper_top),
        registration_content_quotes="\n\n".join(prereg_top),
    )


def _is_degraded_item(item: ComparisonItem) -> bool:
    """True if this item is the parse-failure fallback (so it counts as a NON-VOTE when
    aggregating across strands), matching the sentinel set by ``_degraded_item``."""
    return (item.deviation_information or "").startswith("RegCheck couldn’t parse")


async def _run_strand_consensus(
    *,
    runner: Callable[..., ComparisonResult],
    dimensions: list[dict[str, Any]],
    num_voters: int,
    preregistration_input: str,
    extracted_paper_sections: str,
    client_choice: str,
    append_previous_output: bool,
    corpus_cache: dict[str, EmbeddingCorpus] | None,
    query_embedding_cache: dict[str, Any] | None,
    reasoning_effort: str | None,
    evidence_manifest: dict[str, Any] | None,
    comparison_context: ComparisonContext,
    target_study: str | None = None,
    target_study_note: str | None = None,
    full_paper_text: str | None = None,
    paper_references_supplement: bool = False,
    target_study_label_found: bool = True,
) -> list[ComparisonItem]:
    """Independent-voter ("strand") consensus for the preregistration flow.

    Runs ``num_voters`` independent passes over the dimensions; each strand carries its
    OWN append-previous chain, so the strands never share context. Aggregating per
    dimension across strands therefore yields a GENUINELY independent vote (an honest
    confidence tally), while within a strand the model still sees its own prior dimensions
    (preserving cross-dimension coherence). This is the fix for append-previous coupling,
    where all voters of a dimension shared one stochastic history and collapsed to a
    non-reproducible unanimity. Retrieval is deterministic, so every strand reuses the
    shared corpus/query caches; only the first strand writes the (CLI-unused, web-only)
    evidence manifest, avoiding concurrent mutation."""
    valid_dims = [
        d
        for d in dimensions
        if isinstance(d, dict) and (d.get("dimension") or d.get("name") or "").strip()
    ]

    async def _one_strand(strand_idx: int) -> list[ComparisonItem]:
        strand_items: list[ComparisonItem] = []
        manifest = evidence_manifest if strand_idx == 0 else None
        for dim in valid_dims:
            name = (dim.get("dimension") or dim.get("name") or "").strip()
            definition = (dim.get("definition") or "").strip()
            prev = list(strand_items) if (append_previous_output and strand_items) else None
            comparison = await asyncio.to_thread(
                runner,
                preregistration_input,
                extracted_paper_sections,
                client_choice,
                name,
                dimension_definition=definition,
                dimension_keywords=dim.get("keywords") or [],
                num_voters=1,
                corpus_cache=corpus_cache,
                query_embedding_cache=query_embedding_cache,
                reasoning_effort=reasoning_effort,
                previous_dimension_responses=prev,
                comparison_context=comparison_context,
                evidence_manifest=manifest,
                target_study=target_study,
                target_study_note=target_study_note,
                full_paper_text=full_paper_text,
                paper_references_supplement=paper_references_supplement,
                target_study_label_found=target_study_label_found,
            )
            strand_items.append(comparison.items[0])
        return strand_items

    strands = await asyncio.gather(*[_one_strand(s) for s in range(num_voters)])
    aggregated: list[ComparisonItem] = []
    for k in range(len(valid_dims)):
        votes = [strands[s][k] for s in range(num_voters)]
        genuine = [v for v in votes if not _is_degraded_item(v)]
        aggregated.append(
            _aggregate_dimension_votes(genuine, num_voters) if genuine else votes[0]
        )
    return aggregated


_JUDGEMENT_ATTEMPTS = 2


def _judge_dimension_once(
    messages: list[dict[str, str]],
    *,
    client_choice: str,
    dimension_query: str,
    paper_top: list[str],
    prereg_top: list[str],
    reasoning_effort: str | None,
) -> ComparisonItem | None:
    """One independent model judgement for a dimension, on the already-assembled
    ``messages``. Returns a ComparisonItem, or ``None`` when the reply can't be parsed
    into JSON even after a retry — i.e. a NON-VOTE. Providers without schema-constrained
    decoding (Claude/gpustack) occasionally emit malformed JSON (e.g. an unescaped quote
    inside a value); a fresh draw almost never repeats it, so we re-sample once. Treating
    an unparseable reply as ``None`` rather than a verdict means it neither poisons a
    consensus tally as a spurious 'missing' vote nor silently degrades a single judgement
    without a second chance. Quote fields are overridden with the deterministic excerpts.
    The consensus-vote path calls this N times on the SAME ``messages`` (retrieval +
    prompt are built once upstream), so only the stochastic judgement repeats."""
    cost_tracking.pop_reasoning()  # discard any stale stash from a prior call
    parsed_payload: Any = None
    for attempt in range(_JUDGEMENT_ATTEMPTS):
        result_json = _dispatch_judgement(
            messages, client_choice=client_choice, reasoning_effort=reasoning_effort
        )
        cleaned_json = _extract_json_payload(result_json)
        if cleaned_json:
            try:
                parsed_payload = json.loads(cleaned_json)
                break
            except json.JSONDecodeError:
                logger.warning(
                    "Failed to decode JSON completion (attempt %d/%d)",
                    attempt + 1,
                    _JUDGEMENT_ATTEMPTS,
                    extra={"client": client_choice, "raw_result": result_json, "cleaned_result": cleaned_json},
                )
        else:
            logger.warning(
                "Received empty completion content (attempt %d/%d)",
                attempt + 1,
                _JUDGEMENT_ATTEMPTS,
                extra={"client": client_choice},
            )

    if not isinstance(parsed_payload, dict):
        return None

    normalized_payload = _normalize_comparison_payload(parsed_payload)
    try:
        parsed_item = ComparisonItem.model_validate(normalized_payload)
    except ValidationError as ve:
        logger.warning(
            "Validation failed for ComparisonItem; attempting salvage",
            extra={"errors": ve.errors(), "payload_keys": list(normalized_payload.keys())},
        )
        fallback = {
            k: ("\n\n".join(map(str, v)) if isinstance(v, list) else (json.dumps(v, ensure_ascii=False) if isinstance(v, dict) else ("" if v is None else str(v))))
            for k, v in normalized_payload.items()
        }
        parsed_item = ComparisonItem.model_validate(fallback)
    cited = _judge_cited_ids(parsed_item)
    parsed_item.paper_content_quotes = _filter_display_quotes(paper_top, cited)
    parsed_item.registration_content_quotes = _filter_display_quotes(prereg_top, cited)
    parsed_item.chain_of_thought = cost_tracking.pop_reasoning()
    return parsed_item


def _normalize_verdict(value: str | None) -> str:
    """Map any verdict label to one of {'yes','no','missing'} for tallying votes."""
    s = (value or "").strip().lower()
    if s.startswith("yes") or "deviat" in s or "inconsist" in s:
        return "yes"
    if s.startswith("no") or "consist" in s:
        return "no"
    return "missing"  # includes "missing" and the degraded "Insufficient evidence"


def _aggregate_dimension_votes(items: list[ComparisonItem], voters: int) -> ComparisonItem:
    """Consensus-vote aggregation over the PARSED judgements (``items``); ``voters`` is the
    total attempted, so ``voters - len(items)`` is the number of unparseable replies that
    were excluded as non-votes. The verdict is the plurality across the parsed judgements
    (tiebreak yes > missing > no: deviation dominates, and insufficient evidence beats
    consistent — 'no' must be a positive verification, so it never wins a tie). The
    report carries the full output of ONE
    canonical winning judgement — the most grounded (most distinct evidence IDs cited;
    ties → longest rationale, then earliest) — so quotes, summaries, and rationale stay
    internally consistent. A one-line consensus note (incl. any exclusions) is appended."""
    votes = [_normalize_verdict(it.deviation_judgement) for it in items]
    counts = Counter(votes)
    order = {"yes": 0, "missing": 1, "no": 2}
    winner = min(("yes", "missing", "no"), key=lambda k: (-counts.get(k, 0), order[k]))
    winners = [it for it, v in zip(items, votes) if v == winner]

    def _grounding(it: ComparisonItem) -> int:
        text = " ".join(
            filter(None, [it.paper_content_summary, it.registration_content_summary, it.deviation_information])
        )
        return len(set(re.findall(r"(?:PAPER|PREREG)_\d+", text)))

    # max() returns the first item achieving the max, so this is deterministic given order.
    canonical = max(winners, key=lambda it: (_grounding(it), len(it.deviation_information or "")))

    parsed = len(items)
    excluded = max(0, voters - parsed)
    labels = {"yes": "deviation", "no": "consistent", "missing": "insufficient evidence"}
    breakdown = ", ".join(f"{counts[v]} {labels[v]}" for v in ("yes", "no", "missing") if counts.get(v))
    excl_note = (
        f"; {excluded} unparseable {'reply' if excluded == 1 else 'replies'} excluded" if excluded else ""
    )
    note = (
        f"(Consensus verdict from {parsed} of {voters} parsed judgements: {labels[winner]} — "
        f"{counts.get(winner, 0)}/{parsed}; {breakdown}{excl_note}.)"
    )
    base = (canonical.deviation_information or "").rstrip()
    canonical.deviation_information = f"{base}\n\n{note}" if base else note
    return canonical


CARRIED_FORWARD_DIMENSION = "Carried-forward text fidelity"

# Approved preamble for the carried-forward evidence (appended to the dimension
# definition so the standard prompt assembly carries it — no prompt fork).
_CARRIED_FORWARD_PREAMBLE = (
    "The following are the most heavily edited carried-forward passages, selected "
    "mechanically (not by topic). For each pair, judge whether the Stage 2 version "
    "preserves the Stage 1 substance — including the strength and epistemic status of "
    "claims — or changes it beyond the licensed categories. The summary line reports "
    "how much of Stage 1 carried forward unchanged."
)

_EVIDENCE_ID_RE = re.compile(r"\[(?:PREREG|PAPER)_\d+(?:, relevance_score=[0-9.]+)?\]\s*")


def _strip_evidence_ids(text: str) -> str:
    return _EVIDENCE_ID_RE.sub("", text or "").strip()


def run_carried_forward_dimension(
    stage1_text: str,
    stage2_text: str,
    client_choice: str,
    *,
    reasoning_effort: str | None = None,
    num_voters: int = 1,
    definition: str | None = None,
) -> ComparisonResult:
    """RR-only 'Carried-forward text fidelity' dimension. The free deterministic
    alignment engine selects the ~10 most-changed carried-forward block pairs as
    the EVIDENCE for one ordinary judgement through the standard run_comparison
    machinery (RR doctrine, verdict rules, consensus voters all apply). Costs one
    dimension judgement; when nothing changed, no LLM call is made at all.

    The mini-corpora built here use the standard PREREG_/PAPER_ chunk prefixes,
    which would collide with the report manifest's real chunk IDs — so bracketed
    IDs are stripped from the returned item and quote-tracing for this dimension
    falls back to the viewer's string-search tiers (the quoted text is verbatim
    document text, so it locates)."""
    from .rr_alignment import align_stages

    integrity = align_stages(stage1_text or "", stage2_text or "")
    stats = integrity["stats"]
    carried = stats["identical"] + stats["moved"]
    summary_line = (
        f"{carried} of {stats['stage1_blocks']} Stage 1 blocks carried forward unchanged"
        + (f" ({stats['moved']} moved verbatim)" if stats["moved"] else "")
        + f"; {stats['modified']} modified, {stats['deleted']} removed."
    )

    # Most-changed carried-forward material: modified pairs by ascending similarity,
    # then removed blocks. Stage-2 insertions are excluded — appended results and
    # discussion are format-licensed, and unregistered additions are the topical
    # dimensions' job (they carry the content those dimensions retrieve).
    changes = [ch for ch in integrity["changes"] if ch["kind"] in ("modified", "deleted")]
    changes.sort(key=lambda ch: (0 if ch["kind"] == "modified" else 1, ch.get("similarity", 0.0)))
    top = changes[:10]

    if not top:
        item = ComparisonItem(
            dimension=CARRIED_FORWARD_DIMENSION,
            deviation_judgement="no",
            deviation_information=(
                "Mechanical comparison of the two manuscripts found no modified or removed "
                f"carried-forward text. {summary_line}"
            ),
            registration_content_summary=f"Stage 1 comprises {stats['stage1_blocks']} text blocks.",
            paper_content_summary="Stage 2 carries every Stage 1 block forward verbatim.",
        )
        return ComparisonResult(items=[item])

    s1_doc = "\n\n".join(
        (ch["stage1_text"] or "(no Stage 1 counterpart)") for ch in top
    )
    s2_doc = "\n\n".join(
        (ch["stage2_text"] or "(removed in Stage 2 — no counterpart)") for ch in top
    )
    combined_definition = (
        f"{(definition or '').strip()} {_CARRIED_FORWARD_PREAMBLE} "
        f"Summary of the mechanical comparison: {summary_line}"
    ).strip()

    result = run_comparison(
        s1_doc,
        s2_doc,
        client_choice,
        CARRIED_FORWARD_DIMENSION,
        dimension_definition=combined_definition,
        top_k=12,
        num_voters=num_voters,
        reasoning_effort=reasoning_effort,
        comparison_context="registered_report",
    )
    for item in result.items:
        item.paper_content_quotes = _strip_evidence_ids(item.paper_content_quotes)
        item.registration_content_quotes = _strip_evidence_ids(item.registration_content_quotes)
        item.paper_content_summary = _strip_evidence_ids(item.paper_content_summary)
        item.registration_content_summary = _strip_evidence_ids(item.registration_content_summary)
        item.deviation_information = _strip_evidence_ids(item.deviation_information)
    return result


def _target_study_doctrine(
    target_study: str | None,
    target_study_note: str | None = None,
    label_found: bool = True,
) -> str:
    """Prompt paragraph telling the judge WHICH study of a multi-study paper the
    registration corresponds to, so residual mentions of sibling studies are read as
    context rather than as ambiguity or as deviations. Empty when not a multi-study run.
    With ``label_found=False`` (the label never occurs in the paper, so isolation was
    skipped) it makes no claim that the paper has several studies or was pre-filtered."""
    label = (target_study or "").strip()
    if not label:
        return ""
    label_txt = f"Study {label}" if label.isdigit() else label
    note = (target_study_note or "").strip()
    note_txt = f" The user described the target study as: {note}." if note and note != label else ""
    if not label_found:
        return (
            f"TARGET STUDY: the user indicated that the registration corresponds to the study labelled "
            f"'{label_txt}', but the paper never uses that label.{note_txt} The paper may report a single "
            "study, or label its studies differently. The paper excerpts come from the full, unfiltered "
            "paper. If the paper reports one study, compare the registration against that study. If it "
            "reports several, compare against the one that corresponds to the registration and treat the "
            "others as context. The missing label is NOT a deviation and NOT grounds for 'missing': never "
            "report that it is unclear which study the registration refers to.\n\n"
        )
    return (
        f"TARGET STUDY: the paper reports more than one study, and the registration under comparison "
        f"corresponds to the study labelled '{label_txt}' ONLY.{note_txt} The paper excerpts have, where possible, "
        f"been pre-filtered to '{label_txt}' together with material shared across the studies (the "
        "introduction, general or joint method sections, transparency statements, and the general "
        "discussion), so they may still name other studies or the series as a whole. The presence of "
        "other studies is NOT ambiguity, NOT a deviation, and NOT grounds for 'missing': never report "
        f"that it is unclear which study the registration refers to. Compare the registration against "
        f"'{label_txt}' alone. Content that belongs to a different study is irrelevant unless the paper "
        f"states that it also applies to '{label_txt}' (a shared procedure, a joint method section, or a "
        f"cross-reference such as 'the same procedure as Study 1'); in that case treat it as '{label_txt}' "
        "content. Excerpt lines that begin '[From <another study>, cited for: <aspect>]' were imported "
        f"because '{label_txt}' defers to that study for that aspect: treat them as '{label_txt}' content "
        f"for that aspect ONLY, and wherever '{label_txt}''s own text states something different, its own "
        "text takes precedence over the imported line.\n\n"
    )


def run_comparison(
    preregistration_input: str,
    extracted_paper_sections: str,
    client_choice: str,
    dimension_query: str,
    dimension_definition: str | None = None,
    top_k: int | None = None,
    embeddings_prefix: str | None = None,
    corpus_cache: dict[str, EmbeddingCorpus] | None = None,
    previous_dimension_responses: list[ComparisonItem] | None = None,
    reasoning_effort: str | None = None,
    comparison_context: ComparisonContext = "clinical_trial",
    evidence_manifest: dict[str, Any] | None = None,
    query_embedding_cache: dict[str, Any] | None = None,
    dimension_keywords: list[str] | None = None,
    num_voters: int = 1,
    target_study: str | None = None,
    target_study_note: str | None = None,
    full_paper_text: str | None = None,
    paper_references_supplement: bool = False,
    target_study_label_found: bool = True,
) -> ComparisonResult:
    prereg_path = f"{embeddings_prefix}_prereg.pkl" if embeddings_prefix else None
    paper_path = f"{embeddings_prefix}_paper.pkl" if embeddings_prefix else None
    logger.info(
        "run_comparison invoked",
        extra={
            "dimension": dimension_query,
            "client": client_choice,
            "reasoning_effort": reasoning_effort,
            "comparison_context": comparison_context,
        },
    )

    cache = corpus_cache if corpus_cache is not None else {}
    prereg_key = f"prereg:{hashlib.sha256(preregistration_input.encode('utf-8')).hexdigest()}"
    paper_key = f"paper:{hashlib.sha256(extracted_paper_sections.encode('utf-8')).hexdigest()}"

    max_segments = _max_embedding_segments()
    embedding_model = _embedding_model()
    max_chunk_tokens = _embedding_max_chunk_tokens()

    def _lazy_corpus(key: str, text: str, prefix: str, pickle_path: str | None) -> EmbeddingCorpus:
        corpus = cache.get(key)
        if corpus is not None:
            return corpus
        with _LAZY_CORPUS_LOCK:  # parallel dimensions: build each corpus once
            corpus = cache.get(key)
            if corpus is None:
                if pickle_path:  # legacy on-disk embedding cache (embeddings_prefix)
                    corpus = build_corpus(
                        text,
                        model=embedding_model,
                        embeddings_path=pickle_path,
                        chunk_prefix=prefix,
                        max_segments=max_segments,
                        max_chunk_tokens=max_chunk_tokens,
                    )
                else:
                    corpus = _build_text_corpus(text, prefix)
                cache[key] = corpus
        return corpus

    prereg_corpus = _lazy_corpus(prereg_key, preregistration_input, "PREREG", prereg_path)
    paper_corpus = _lazy_corpus(paper_key, extracted_paper_sections, "PAPER", paper_path)

    # Full-paper corpus for the targeted verification pass only (multi-study runs whose
    # isolation trimmed the paper). Built lazily — most dimensions never flag a paper
    # element — and cached alongside the other corpora so dimensions share it.
    full_paper_key: str | None = None
    isolated_norm = ""
    if full_paper_text and full_paper_text.strip() != extracted_paper_sections.strip():
        full_paper_key = _corpus_cache_key("fullpaper", full_paper_text)
        isolated_norm = _containment_norm(extracted_paper_sections)

    def _full_paper_corpus() -> EmbeddingCorpus | None:
        if full_paper_key is None:
            return None
        corpus = cache.get(full_paper_key)
        if corpus is not None:
            return corpus
        with _LAZY_CORPUS_LOCK:  # parallel dimensions: build it once, not once per thread
            corpus = cache.get(full_paper_key)
            if corpus is None:
                corpus = _build_text_corpus(full_paper_text, _FULL_PAPER_CHUNK_PREFIX)
                cache[full_paper_key] = corpus
        return corpus

    # Drop references to large raw texts once corpora are built to ease memory pressure on small dynos.
    preregistration_input = ""
    extracted_paper_sections = ""

    # Definitions are resolved by the caller (_resolve_dimensions): explicitly
    # selected defaults or user-specified values. No name-based fallback here.
    definition_for_query = (dimension_definition or "").strip()
    augmented_query = _augmented_dimension_query(dimension_query, dimension_definition)

    prereg_top_k = top_k if top_k is not None else _compute_top_k(len(prereg_corpus.segments))
    paper_top_k = top_k if top_k is not None else _compute_top_k(len(paper_corpus.segments))

    # Use a pre-embedded query vector when the caller batched them (see
    # _prebuild_query_embeddings); otherwise embed this one query now.
    _qcache = query_embedding_cache if query_embedding_cache is not None else {}
    _qkey = _query_embedding_key(augmented_query)
    query_embedding = _qcache.get(_qkey)
    if query_embedding is None:
        query_embedding = get_embedding(augmented_query, model=embedding_model)
        _qcache[_qkey] = query_embedding

    # Score the whole corpus by similarity (cosine is computed over all segments
    # regardless), so the keyword guarantee can reach chunks ranked outside top-k.
    prereg_scored = retrieve_relevant_chunks(
        query_embedding, prereg_corpus, top_k=len(prereg_corpus.segments)
    )
    paper_scored = retrieve_relevant_chunks(
        query_embedding, paper_corpus, top_k=len(paper_corpus.segments)
    )

    # Reference/bibliography chunks are excluded from retrieval and keyword
    # promotion: citation titles match dimension keywords without being evidence.
    prereg_refs = _reference_chunk_ids(prereg_corpus)
    paper_refs = _reference_chunk_ids(paper_corpus)
    if prereg_refs:
        prereg_scored = [row for row in prereg_scored if row[0] not in prereg_refs]
    if paper_refs:
        paper_scored = [row for row in paper_scored if row[0] not in paper_refs]

    # Base selection = top-k by similarity; then promote the best keyword-matching
    # chunks for this dimension (hybrid retrieval) so high-value facts aren't cut.
    prereg_top_rows = _promote_keyword_hits(
        prereg_scored[:prereg_top_k], prereg_scored, dimension_keywords
    )
    paper_top_rows = _promote_keyword_hits(
        paper_scored[:paper_top_k], paper_scored, dimension_keywords
    )

    def _sort_by_numeric_id(rows: list[tuple[str, str, float]]) -> list[tuple[str, str, float]]:
        def _id_num(cid: str) -> int:
            try:
                # Expect format PREFIX_#### or PREFIX_###### etc.
                parts = cid.split("_")
                return int(parts[-1])
            except Exception:
                return 0

        return sorted(rows, key=lambda x: _id_num(x[0]))

    prereg_top_rows = _sort_by_numeric_id(prereg_top_rows)
    paper_top_rows = _sort_by_numeric_id(paper_top_rows)

    if evidence_manifest is not None:
        chunks = evidence_manifest.setdefault("chunks", {})
        for cid, _text, sim in prereg_top_rows + paper_top_rows:
            chunk_info = chunks.get(cid)
            if not isinstance(chunk_info, dict):
                continue
            score_map = chunk_info.setdefault("relevance_scores_by_dimension", {})
            score_map[dimension_query] = float(sim)
            current_max = chunk_info.get("max_relevance_score")
            if not isinstance(current_max, (int, float)) or sim > current_max:
                chunk_info["max_relevance_score"] = float(sim)

    # Display/quotes use the TIGHT retrieved chunks; the judge's prompt uses expanded
    # neighbour windows (small-to-big). With RAG_JUDGE_CONTEXT_WINDOW=0 the two are identical.
    prereg_top = [f"[{cid}, relevance_score={sim:.3f}] {text}" for cid, text, sim in prereg_top_rows]
    paper_top = [f"[{cid}, relevance_score={sim:.3f}] {text}" for cid, text, sim in paper_top_rows]
    _ctx_window = _judge_context_window()
    prereg_prompt = _expand_with_neighbors(prereg_top_rows, prereg_corpus, _ctx_window)
    paper_prompt = _expand_with_neighbors(paper_top_rows, paper_corpus, _ctx_window)

    history_context = ""
    if previous_dimension_responses:
        dimension_titles = [
            (item.dimension or "").strip()
            for item in previous_dimension_responses
            if (item.dimension or "").strip()
        ]
        history_lines: list[str] = []
        if dimension_titles:
            history_lines.append(
                "Previously, you were asked to provide information about the following dimensions: "
                + ", ".join(dimension_titles)
                + "."
            )
        for item in previous_dimension_responses:
            label = (item.dimension or "this dimension").strip() or "this dimension"
            dumped = json.dumps(item.model_dump(exclude={"chain_of_thought"}))
            history_lines.append(f"For {label}, you gave this output: {dumped}")
        history_context = "\n".join(history_lines).strip()
        logger.debug(
            "History context for '%s' includes dimensions %s",
            dimension_query,
            dimension_titles or ["<unknown>"],
        )
        logger.debug("Full history context for '%s':\n%s", dimension_query, history_context)

    # RR context gets its own framing + format definition + licensed-structure
    # clause; all three are constant per-run, so the cached prefix is unaffected.
    rr_definition = ""
    rr_licensed = ""
    if comparison_context == "registered_report":
        intro_line = (
            "Critically compare the Stage 1 manuscript of a Registered Report with its Stage 2 manuscript based on the below-specified study dimension."
        )
        rr_definition = (
            "These documents are the two stages of a REGISTERED REPORT: Stage 1 is a complete manuscript (introduction, hypotheses, methods, analysis plan, sometimes pilot data) that was peer-reviewed and given in-principle acceptance BEFORE data collection; Stage 2 is the same manuscript completed after data collection, with results and discussion added. The Stage 1 manuscript plays the role of the registration below, and the Stage 2 manuscript plays the role of the paper. Because Stage 2 extends an already-accepted text, carried-forward sections are expected to match Stage 1 except for licensed changes.\n\n"
        )
        rr_licensed = (
            "Format-licensed Stage 2 changes (NOT deviations): appending the results of the registered analyses and a discussion of them; filling placeholders the Stage 1 text explicitly left open (e.g. in the abstract or introduction); converting future tense to past tense; and updating references or formatting. All other changes are judged by the ordinary rules above — in particular, changes to hypotheses, rationale, emphasis, or the strength and epistemic status of claims in carried-forward sections, and any unregistered analyses not clearly labelled as exploratory, are deviations.\n\n"
        )
    elif comparison_context == "preregistration":
        intro_line = (
            "Critically compare the following study preregistration with content from its corresponding published paper based on the below-specified study dimension."
        )
    elif comparison_context == "preclinical":
        intro_line = (
            "Critically compare the following preclinical animal study registration with content from its corresponding published paper based on the below-specified study dimension."
        )
    else:
        intro_line = (
            "Critically compare the following clinical trial registration with content from its corresponding published paper based on the below-specified study dimension."
        )

    # Multi-study papers: the paper text is (best-effort) pre-isolated to the target
    # study upstream, but the judge never saw that happen. Without this block it reads
    # the surviving mentions of sibling studies (introduction, shared method, general
    # discussion, cross-references) as ambiguity and returns 'missing' with "unclear
    # which study the registration refers to". Constant per-run, so cache-safe.
    target_study_block = _target_study_doctrine(
        target_study, target_study_note, label_found=target_study_label_found
    )

    # Quotes-as-IDs (DEFAULT ON): the judge's emitted quote text is DISCARDED after
    # parsing (_judge_dimension_once always overwrites both quote fields with the
    # retrieved chunks), so having the model copy quotes verbatim paid output-token
    # prices for text we throw away (~38k tokens per 9-dimension report). The model
    # emits only the grounding evidence IDs; set QUOTES_AS_IDS=0 to roll back to
    # verbatim emission. Constant per-run, so the cached prefix is unaffected.
    if (os.environ.get("QUOTES_AS_IDS") or "1").strip().lower() in {"1", "true", "yes", "on"}:
        quotes_bullet = (
            "- For 'paper_content_quotes' and 'registration_content_quotes', output ONLY the evidence IDs of the excerpts that ground your judgement (e.g., [PAPER_0001] [PAPER_0007]), space-separated, most relevant first. Do NOT copy quote text.\n"
        )
    else:
        quotes_bullet = (
            "- For 'paper_content_quotes' and 'registration_content_quotes', include direct quotes from the provided excerpts, and keep the evidence IDs (e.g., [PAPER_0001]) in the text. Join multiple quotes with two newlines (\\n\\n). Do NOT return an array.\n"
        )

    # The prompt is assembled STATIC-FIRST for provider prompt caching: everything
    # in static_doctrine is byte-identical across all dimensions of a run (and
    # across voters/re-judges), so it forms a cacheable shared prefix. Variable
    # content — history, the dimension, the excerpts — comes after it.
    static_doctrine = (
        f"{intro_line}\n\n"
        f"{rr_definition}"
        f"{target_study_block}"
        "You have two goals. First, identify and extract quotes from the sources that are relevant to the specified dimension from both the registration and the paper. You will also provide a concise summary of this information for both the registration and paper."
        " Second, make a three-way judgement on the specified dimension: the registration and paper deviate, are verifiably consistent, or provide insufficient evidence to judge."
        " You are looking closely for any deviation or divergence between the paper and the registration, of any kind or size.\n\n"
        "A deviation is anything the paper adds to, changes, or fails to deliver relative to what the preregistration specified for THIS dimension — for example an added, changed, or dropped analysis, correction, measure, covariate, condition, outcome, or exclusion rule, including a registered plan (e.g. a planned analysis or outcome) that the paper never reports.\n\n"
        "Unregistered additions: an addition is a deviation when the paper introduces a new unit of the kind this dimension enumerates — a new hypothesis, measure, manipulation, condition, outcome, analysis, covariate, or exclusion/stopping rule — or when unregistered content is given inferential weight the registration did not assign; per CONSORT outcome logic, an outcome or analysis that differs in variable, measure, metric, aggregation, or time point is a DIFFERENT outcome or analysis (analysing subscales where the registration registered only the composite is a deviation, even though merely reporting subscales is not). An addition is NOT a deviation when it only adds information about an already-registered unit or its reporting: procedural elaboration, reporting detail (descriptives, effect sizes, assumption or reliability checks attached to registered analyses), mandated declarations (ethics, funding, availability), interpretation, or finer-grained restatement of a registered value — but only at granularities the registration left unspecified; whatever granularity the registration DID specify is verified element-by-element at that granularity (registered 'at least 100/100/100 per condition' with 95/105/110 reported is a deviation). If the registration itself licenses a category of additions (e.g. a clause permitting additional exploratory analyses), additions within that clause's stated scope and framing are consistent — note the licensing clause in 'deviation_information'; additions exceeding the clause's scope (a new hypothesis is never licensed by an exploratory-analyses clause: hypotheses must be stated plainly) or presented with a status the clause did not license (e.g. confirmatory framing under an exploratory-only clause) remain deviations.\n\n"
        f"{rr_licensed}"
        "Judge every registered specification by its own literal form, and flag a deviation if and only if the paper fails to satisfy the specification AS STATED — never substitute a stricter or looser reading. If the registration states an exact value, any different value is a deviation: 'we will recruit 300 participants' with 310 recruited is a deviation, however immaterial. If the registration states a bound, range, condition, or approximation, a reported value that satisfies it as stated is NOT a deviation: 'we will recruit at least 300 participants' with 310 recruited is fully consistent, whereas 290 would be a deviation.\n\n"
        "It is important to compare the substance of the registration and paper, rather than just the surface wording. A renaming, abbreviation, synonym, or rewording of the SAME referent is not a deviation: judge whether the underlying identity, values, quantities, entities, and the strength and epistemic status of claims match — a registered prediction demoted to an exploratory or tentative observation (or vice versa) is a substantive change, not a rewording. For example, 'the AMP' vs 'the Affect Misattribution Procedure' is the same measure, and a procedure reported under a shortened name is consistent. This never excuses a substantive difference dressed as rewording: if the referent itself differs - for example, is a different variant, version, instrument, or value - that is a deviation ('Method A, variant B' registered but 'Method A, variant C' reported is a deviation, not a rewording).\n\n"
        "If a dimension involves comparing categorical properties (e.g. a study registered as confirmatory, randomised, blinded, within-subjects), do so based on the design features the documents describe, not by whether the paper repeats the literal label. If the paper's reported features clearly instantiate the registered category — for example, a prespecified primary outcome, an a-priori power calculation, and hypothesis-testing statistics instantiate a registered 'confirmatory' study, even if the paper does not use this term explicitly — that element is verified consistent. Return 'missing' for such an element only when the features needed to infer the category are absent, and 'yes' when they contradict it.\n\n"
        "Your task is to determine whether or not the preregistration and the paper deviate from one another on this dimension. It may be the case that (i) a deviation is very minor, or (ii) a deviation is disclosed. Your task is NOT to judge severity, nor to determine whether deviations are accurately disclosed; your task is simply to flag deviations, regardless of how big or small they are. The severity question is one of human judgement, and the disclosure aspect is a separate question. Therefore, even if a deviation is minor or explicitly disclosed — for example a supplementary or more conservative analysis, an added measure or covariate, or an analysis labelled \"exploratory\" or \"added in response to reviewer feedback\" — it must still be recorded as a deviation. If a deviation is disclosed, note this in the deviation rationale ('deviation_information'), but it must NOT affect the deviation judgement itself ('deviation_judgement').\n\n"
        "Your output must be a single JSON object (no arrays unless specified, no surrounding text, no code fences) with the following fields: "
        "'dimension', 'paper_content_quotes', 'paper_content_summary', 'registration_content_quotes', 'registration_content_summary', "
        "'deviation_judgement', 'deviation_information', 'unlocated_in_paper', and 'unlocated_in_registration'. Each field MUST be a string.\n"
        f"{quotes_bullet}"
        "- For 'paper_content_summary' and 'registration_content_summary', write a SHORT prose summary of that document's content on this dimension: aim for about 50 words (roughly one to three sentences) and do not exceed it. Use plain prose, not bullet points or headings, and cite the evidence IDs you relied upon.\n"
        "- For 'deviation_information', also cite the evidence IDs you relied upon.\n"
        "- 'unlocated_in_paper' and 'unlocated_in_registration': elements you looked for but could not find in that document's excerpts, as a short semicolon-separated list, naming each element followed, in parentheses and comma-separated, by any synonyms or abbreviations it might appear under AND the most likely ALTERNATIVES that document would state instead if it deviated (e.g. 'pairwise deletion (listwise deletion, complete-case analysis)', 'Prolific (MTurk, Amazon Mechanical Turk)'). Use an empty string when there are none.\n"
        "- 'deviation_judgement' must be exactly 'yes', 'no', or 'missing'. Apply these rules in strict order of precedence:\n"
        "  1. 'yes' — a deviation (as defined above) exists on this dimension. This verdict dominates: it applies even if other aspects of the dimension are unverifiable.\n"
        "  2. 'missing' — no deviation is evident, but a materially relevant element that the REGISTRATION specifies for this dimension cannot be verified in the paper (e.g. an ethics approval number recorded in the registration but never echoed in the paper: the paper's silence breaks no registered plan, but consistency cannot be verified) — or the registration itself provides nothing usable on this dimension, so there is nothing to judge against. Mutual silence is NEVER consistency: if neither document provides usable material, the verdict is 'missing', not 'no'. Do NOT return 'missing' because a peripheral or UNREGISTERED detail cannot be verified: verification is owed to what the registration specifies, nothing more.\n"
        "  3. 'no' — every element the registration specifies for this dimension is affirmatively present in the paper and consistent with it in substance. If that holds, return 'no' even when unregistered or peripheral details cannot be verified (but as an important exception: if the paper ADDS unregistered content on this dimension, that is a deviation under rule 1). 'no' is a positive verification of the registered elements, not a default; never return 'no' merely because you found no difference.\n"
        "Materiality guard for rule 2 only (it never weakens rule 1): An unverifiable registered element triggers 'missing' only if it is materially relevant to this dimension as defined; a real difference is 'yes' no matter how minor.\n"
        "Omission and addition claims: you see only retrieved excerpts, never the full documents. If a registered element does not appear in the provided paper excerpts (or paper content appears to be unregistered), phrase this in 'deviation_information' as 'not found in the provided excerpts' — never assert it is absent from the document — and list the element in 'unlocated_in_paper' (or 'unlocated_in_registration'), naming it together with any synonyms, abbreviations, and likely alternatives (what the document would say instead if it deviated) in parentheses. Then still return your best verdict on the evidence you have: a registered element that is conspicuously absent where the paper covers this ground is a deviation; if you genuinely cannot judge, return 'missing'. RegCheck will run a targeted search of the full document for every element you list and re-invoke you with anything it finds, so do not soften a verdict because you suspect a retrieval gap — flag the element instead.\n"
        "When the verdict is 'missing', name in 'deviation_information' the feature(s) that could not be verified and which document is silent.\n"
        f"{_SUPPLEMENT_NOTE if paper_references_supplement else ''}"
    )
    variable_part = (
        f"The dimension along which you should compare the registration and paper is: '{dimension_query}'; this is defined as "
        f"{definition_for_query if definition_for_query else 'not provided by the user.'}\n\n"
        "Use ONLY the provided evidence excerpts. Each excerpt is labeled with an ID in square brackets.\n\n"
        "Registration excerpts:\n"
        f"{' '.join(prereg_prompt)}\n\n"
        "Paper excerpts:\n"
        f"{' '.join(paper_prompt)}\n"
        "\n"
        "Now produce the JSON object described above for this dimension. Reminder — apply the verdict rules in strict precedence: any deviation is 'yes'; an unverifiable materially relevant REGISTERED element (or mutual silence) is 'missing'; 'no' requires every registered element affirmatively verified in substance; list anything you could not find in 'unlocated_in_paper'/'unlocated_in_registration' instead of softening the verdict.\n"
    )
    # History goes AFTER the static doctrine (not before it): prepending varied
    # per-dimension content at position 0 destroyed the cacheable shared prefix
    # whenever append_previous_output was enabled.
    if history_context:
        master_prompt = static_doctrine + history_context + "\n\n" + variable_part
    else:
        master_prompt = static_doctrine + variable_part

    messages = [
        {
            "role": "system",
            "content": (
                "You are RegCheck, a large language model which excels in comparing registered protocols for scientific studies "
                "to the corresponding published papers. You check and flag both consistencies and deviations between the documents "
                "in an easy-to-read format. You are rigorous and comprehensive in your comparisons, and have a very critical eye "
                "for detail."
            ),
        },
        {"role": "user", "content": master_prompt},
    ]

    def _judge(msgs: list[dict[str, str]]) -> ComparisonItem | None:
        return _judge_dimension_once(
            msgs,
            client_choice=client_choice,
            dimension_query=dimension_query,
            paper_top=paper_top,
            prereg_top=prereg_top,
            reasoning_effort=reasoning_effort,
        )

    voters = max(1, int(num_voters or 1))

    # Targeted verification loop: one initial judgement; if it flags elements it
    # could not find in either document's excerpts, search the FULL corpus for
    # each (semantic + literal, references excluded). New material → re-judge on
    # the augmented prompt — and because the re-judgement produces its OWN
    # unlocated_in_* lists (which are what the emitted item carries), those are
    # searched too, looping until a judgement's unlocated elements have all been
    # searched or _MAX_VERIFICATION_ROUNDS augmentations. A single-shot pass let
    # the re-judge assert elements as unlocated that are verbatim in the document
    # (validation article 43: Gorilla.sc, headphone screening, the q17 oddity
    # transform), contaminating rationales and verdicts. Elements are searched at
    # most once per document; nothing found → the standing verdict holds and the
    # rationale records that a full-document search corroborated the absence.
    # In the common case (nothing flagged) this costs zero extra LLM calls: the
    # initial judgement doubles as the single-judge verdict / first voter — and
    # after augmentation the converged probe judgement is reused the same way.
    probe = _judge(messages)
    probe_saw_current_prompt = True
    augmented = False
    searched: list[str] = []
    searched_keys: set[tuple[str, str]] = set()
    if probe is not None:
        shown_ids = _ids_in_prompt_blocks(prereg_prompt + paper_prompt)
        # Text already in front of the judge, for de-duplicating full-paper hits
        # (their chunk IDs differ from the isolated corpus's, so IDs can't).
        shown_paper_norm = _containment_norm(" ".join(paper_prompt))
        for round_number in range(1, _MAX_VERIFICATION_ROUNDS + 1):
            extra_blocks: list[str] = []
            for field_name, corpus, doc_label in (
                ("unlocated_in_paper", paper_corpus, "paper"),
                ("unlocated_in_registration", prereg_corpus, "registration"),
            ):
                for element in _split_unlocated(getattr(probe, field_name, "")):
                    key = (doc_label, " ".join(element.casefold().split()))
                    if key in searched_keys:
                        continue  # already searched; a repeat listing adds no information
                    searched_keys.add(key)
                    full_corpus = _full_paper_corpus() if doc_label == "paper" else None
                    if full_corpus is not None:
                        # Paper-side elements are searched in the TRUE full paper, so a
                        # footnote or section the isolation dropped is still reachable.
                        hits = _targeted_element_search(
                            element,
                            full_corpus,
                            exclude_ids=shown_ids,
                            embedding_model=embedding_model,
                            exclude_contained_in=shown_paper_norm,
                        )
                    else:
                        hits = _targeted_element_search(
                            element, corpus, exclude_ids=shown_ids, embedding_model=embedding_model
                        )
                    searched.append(f"'{element}' ({doc_label})")
                    if hits:
                        shown_ids.update(cid for cid, _t, _s in hits)
                        if full_corpus is not None:
                            shown_paper_norm += " " + _containment_norm(" ".join(t for _c, t, _s in hits))
                        labelled = " ".join(
                            f"[{cid}, relevance_score={sim:.3f}] "
                            + (
                                f"{_OUTSIDE_ISOLATION_MARK} "
                                if full_corpus is not None
                                and _containment_norm(text) not in isolated_norm
                                else ""
                            )
                            + text
                            for cid, text, sim in hits
                        )
                        outside_note = (
                            f" Excerpts marked {_OUTSIDE_ISOLATION_MARK} come from parts of the paper that "
                            "were not in the target study's isolated text (e.g. another study, the general "
                            "discussion, or a footnote or table note); use them only where they apply to "
                            "the target study."
                            if _OUTSIDE_ISOLATION_MARK in labelled
                            else ""
                        )
                        extra_blocks.append(
                            f"Additional targeted {doc_label} excerpts (found by a full-document search for: {element}):{outside_note}\n{labelled}"
                        )
            if not extra_blocks:
                break
            augmented = True
            messages = [
                messages[0],
                {"role": "user", "content": messages[1]["content"] + "\n\n" + "\n\n".join(extra_blocks)},
            ]
            logger.info(
                "Verification pass augmented evidence",
                extra={
                    "dimension": dimension_query,
                    "searched": searched,
                    "blocks": len(extra_blocks),
                    "round": round_number,
                },
            )
            repass = _judge(messages)
            if repass is None:
                # Unparseable re-judgement: the augmented prompt stands and the
                # voters below judge it fresh; the stale probe cannot be reused.
                probe_saw_current_prompt = False
                break
            probe = repass

    # Consensus-vote: judge the IDENTICAL prompt N times (retrieval + prompt were assembled
    # once above, so only the stochastic judgement repeats), then aggregate by plurality.
    # num_voters == 1 is the unchanged single-judge path. _judge_dimension_once returns
    # None for an unparseable reply (a non-vote), so parse failures neither poison the
    # tally nor decide a dimension; we only fall back to the degraded item if EVERY
    # judgement failed to parse. The verification loop above always ends with a probe
    # judged on the FINAL prompt (each augmentation is followed by a re-judgement), so
    # the probe counts as the first voter — unless its re-judgement failed to parse.
    if probe is not None and probe_saw_current_prompt:
        judged = [probe] + [_judge(messages) for _ in range(voters - 1)]
    else:
        judged = [_judge(messages) for _ in range(voters)]
    genuine = [j for j in judged if j is not None]
    if not genuine:
        item = _degraded_item(dimension_query, paper_top, prereg_top)
    elif voters == 1:
        item = genuine[0]
    else:
        item = _aggregate_dimension_votes(genuine, voters)

    # Surface the verification outcome in the rationale so "not found in the
    # provided excerpts" hedges read as verified claims, not retrieval gaps.
    if searched and genuine:
        if augmented:
            note = (
                "(A targeted full-document search retrieved additional excerpts for: "
                + "; ".join(searched)
                + " — the judgement above includes them.)"
            )
        else:
            note = (
                "(RegCheck ran a targeted full-document search for: "
                + "; ".join(searched)
                + ". No further mentions were found beyond the excerpts already provided.)"
            )
        base = (item.deviation_information or "").rstrip()
        item.deviation_information = f"{base}\n\n{note}" if base else note
    return ComparisonResult(items=[item])


def _load_pct_registration_text(pct_id: str, csv_path: str) -> str:
    """Load a preclinical trials registration row by pct_id and stringify its fields."""
    normalized_id = (pct_id or "").strip().lower()
    if not normalized_id:
        raise ValueError("A PCT identifier is required.")

    path = Path(csv_path)
    if not path.exists():
        raise ValueError(f"Registration CSV not found: {csv_path}")

    def _decode_csv_text(bytes_data: bytes) -> str:
        attempts = [
            ("utf-8", "strict"),
            ("utf-8-sig", "strict"),
            ("latin-1", "replace"),
        ]
        last_error: Exception | None = None
        for encoding, errors in attempts:
            try:
                return bytes_data.decode(encoding, errors=errors)
            except UnicodeDecodeError as exc:  # pragma: no cover - defensive decode
                last_error = exc
                continue
        raise ValueError(f"Failed to decode registration CSV '{csv_path}': {last_error}")  # pragma: no cover

    csv_text = _decode_csv_text(path.read_bytes())
    reader = csv.DictReader(io.StringIO(csv_text))
    if not reader.fieldnames:
        raise ValueError("Registration CSV is missing headers.")
    pct_column = next(
        (field for field in reader.fieldnames if (field or "").strip().lower() == "pct_id"),
        None,
    )
    if pct_column is None:
        raise ValueError("Registration CSV must include a 'pct_id' column.")

    for row in reader:
        raw_id = (row.get(pct_column) or "").strip().lower()
        if raw_id != normalized_id:
            continue
        normalized_row: dict[str, str] = {}
        for key, value in row.items():
            if key is None:
                continue
            cleaned_key = str(key).strip()
            if not cleaned_key:
                continue
            cleaned_value = "" if value is None else str(value).strip()
            normalized_row[cleaned_key] = cleaned_value
        if not normalized_row:
            raise ValueError(f"No registration data found for PCT ID '{pct_id}'.")
        lines = [f"{k}: {v}" if v else f"{k}:" for k, v in normalized_row.items()]
        return "\n".join(lines)

    raise ValueError(f"PCT ID '{pct_id}' not found in registration CSV '{csv_path}'.")
