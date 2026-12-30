"""metacheck's local RegCheck server.

RegCheck's own code (backend/) is copied without changes from
https://github.com/JamieCummins/regcheck by data-raw/regcheck.R. This file runs
its comparisons on one computer, without accounts, database, Redis or cloud
storage, and with a language model and an embedding model in Ollama.

It has the same addresses as the public RegCheck server, so that metacheck
talks to both in the same way:
  POST /api/v1/compare            start a comparison
  GET  /api/v1/status/{task_id}   how far it is
  GET  /api/v1/reports/{task_id}  the result

RegCheck reaches models with an OpenAI-compatible address, such as Ollama's,
through its client "gpustack"; the settings below point that client, and the
embeddings, to Ollama. This must be done before RegCheck's code is loaded.
"""
from __future__ import annotations

import asyncio
import fnmatch
import functools
import json
import logging
import os
import secrets
import tempfile
import time
import types
import urllib.request
import uuid
from pathlib import Path
from typing import Any


def _v1(url: str) -> str:
    url = url.rstrip("/")
    return url if url.endswith("/v1") else url + "/v1"


def _use_ollama() -> None:
    url = _v1(os.environ.get("OLLAMA_BASE_URL") or "http://localhost:11434")
    key = os.environ.get("OLLAMA_API_KEY") or "ollama"  # Ollama itself asks no key
    # the embedding model may be in another Ollama, which never gets the key
    # of the first one
    embedding_url = _v1(os.environ.get("OLLAMA_EMBEDDING_BASE_URL") or url)
    os.environ.update({
        "GPUSTACK_BASE_URL": url,
        "GPUSTACK_API_KEY": key,
        "GPUSTACK_MODEL": os.environ.get("OLLAMA_MODEL") or "llama3.2",
        "EMBEDDINGS_BASE_URL": embedding_url,
        "EMBEDDINGS_API_KEY": key if embedding_url == url else "ollama",
        "EMBEDDINGS_MODEL": os.environ.get("OLLAMA_EMBEDDING_MODEL") or "nomic-embed-text-v2-moe",
    })


_use_ollama()

from fastapi import Depends, FastAPI, File, Form, HTTPException, Request, UploadFile  # noqa: E402
from fastapi.responses import JSONResponse  # noqa: E402

from backend.core.logging import configure_logging  # noqa: E402
from backend.services import evidence  # noqa: E402
from backend.services.comparisons import (  # noqa: E402
    clinical_trial_comparison,
    general_preregistration_comparison,
    run_with_concurrency_limit,
)
from backend.services.dimensions import discipline_keys, get_discipline_dimensions  # noqa: E402

logger = logging.getLogger(__name__)

if os.name == "nt":
    # evidence.py opens a temporary file a second time by its name, which
    # Windows only allows when the file is not deleted on closing (Python 3.12)
    evidence.tempfile = types.SimpleNamespace(
        NamedTemporaryFile=functools.partial(tempfile.NamedTemporaryFile, delete_on_close=False)
    )

# A question of RegCheck is about 4,000 tokens long for the shortest texts, and
# was 23,000 tokens on average for a paper of 50,000 characters with a
# registration of 64,000 (gpt-oss:120b, December 2026).
MIN_CONTEXT = 32768

EXTENSIONS = {".pdf", ".docx", ".txt", ".html", ".htm", ".xml"}


class MemStore:
    """The part of Redis that a comparison uses, in this computer's memory.
    Everything is lost when the server stops."""

    def __init__(self) -> None:
        self._data: dict[str, Any] = {}
        self._expiry: dict[str, float] = {}

    def _clean(self) -> None:
        now = time.monotonic()
        for key in [k for k, t in self._expiry.items() if t < now]:
            self._data.pop(key, None)
            self._expiry.pop(key, None)

    async def hset(self, key: str, field: str | None = None, value: Any = None,
                   mapping: dict | None = None) -> int:
        self._clean()
        new = dict(mapping or {})
        if field is not None:
            new[field] = value
        self._data.setdefault(key, {}).update(new)
        return len(new)

    async def hget(self, key: str, field: str) -> Any:
        self._clean()
        return self._data.get(key, {}).get(field)

    async def hgetall(self, key: str) -> dict:
        self._clean()
        return dict(self._data.get(key, {}))

    async def set(self, key: str, value: Any, ex: int | None = None) -> bool:
        self._clean()
        self._data[key] = value
        self._expiry.pop(key, None)
        if ex:
            self._expiry[key] = time.monotonic() + ex
        return True

    async def get(self, key: str) -> Any:
        self._clean()
        return self._data.get(key)

    async def exists(self, *keys: str) -> int:
        self._clean()
        return sum(key in self._data for key in keys)

    async def expire(self, key: str, seconds: int) -> int:
        self._expiry[key] = time.monotonic() + seconds
        return 1

    async def keys(self, pattern: str = "*") -> list[str]:
        self._clean()
        return [k for k in self._data if fnmatch.fnmatchcase(k, pattern)]

    async def delete(self, *keys: str) -> int:
        n = 0
        for key in keys:
            n += self._data.pop(key, None) is not None
            self._expiry.pop(key, None)
        return n


store = MemStore()
tasks: set[asyncio.Task] = set()
configure_logging()
app = FastAPI(title="RegCheck (local)")


def require_token(request: Request) -> None:
    token = os.environ.get("REGCHECK_API_TOKEN") or "metacheck-local"
    scheme, _, supplied = (request.headers.get("authorization") or "").partition(" ")
    if scheme.lower() != "bearer" or not secrets.compare_digest(
        supplied.strip().encode(), token.encode()
    ):
        raise HTTPException(status_code=401, detail="Missing or wrong token.")


def _yes(value: str | None) -> bool:
    return (value or "").strip().lower() in {"yes", "true", "1", "on"}


def _dimensions(dimension_set: str | None, dimensions_data: str | None) -> list[dict[str, str]]:
    if bool(dimension_set) == bool(dimensions_data):
        raise HTTPException(400, "Provide either 'dimension_set' or 'dimensions_data'.")
    if dimension_set:
        dims = get_discipline_dimensions(dimension_set)
        if not dims:
            raise HTTPException(
                400,
                f"Unknown dimension_set '{dimension_set}'. "
                f"Choose one of: {', '.join(discipline_keys())}.",
            )
        return dims
    try:
        dims = json.loads(dimensions_data or "")
        dims = [
            {"dimension": d["dimension"].strip(), "definition": (d.get("definition") or "").strip()}
            for d in dims
        ]
    except (ValueError, KeyError, TypeError, AttributeError) as exc:
        raise HTTPException(400, "Invalid dimensions_data.") from exc
    if not dims or not all(d["dimension"] for d in dims):
        raise HTTPException(400, "Every dimension needs a name.")
    return dims


async def _save(upload: UploadFile | None, what: str) -> tuple[str, str]:
    if upload is None or not (upload.filename or "").strip():
        raise HTTPException(400, f"Provide a {what} file.")
    ext = Path(upload.filename or "").suffix.lower()
    if ext not in EXTENSIONS:
        raise HTTPException(400, f"Unsupported {what} file type '{ext}'.")
    content = await upload.read()
    # a folder of its own, because RegCheck writes a PDF next to the file
    path = Path(tempfile.mkdtemp(prefix="regcheck_")) / f"{what}{ext}"
    path.write_bytes(content)
    return str(path), ext


def _remove(path: str | None) -> None:
    if not path:
        return
    folder = Path(path).parent
    for file in folder.iterdir():
        file.unlink(missing_ok=True)
    folder.rmdir()


def _short_context() -> dict[str, str] | None:
    """A warning, in the form of RegCheck's own, when the context window of the
    language model is too small: Ollama then drops part of each question
    without an error."""
    url = os.environ["GPUSTACK_BASE_URL"].removesuffix("/v1") + "/api/ps"
    try:
        with urllib.request.urlopen(url, timeout=10) as answer:
            loaded = json.load(answer)["models"]
    except (OSError, ValueError, KeyError):
        return None
    name = os.environ["GPUSTACK_MODEL"].removesuffix(":latest")
    for model in loaded:
        size = model.get("context_length") or 0
        if model.get("name", "").removesuffix(":latest") == name and 0 < size < MIN_CONTEXT:
            return {
                "code": "short_context",
                "title": "The model did not read everything",
                "message": (
                    f"The context window of the model {name} is only {size} tokens in Ollama, so that "
                    "part of the texts was probably dropped. Set the environment variable "
                    "OLLAMA_CONTEXT_LENGTH of the Ollama server to at least 32768, restart Ollama, "
                    "and run the comparison again."
                ),
            }
    return None


async def _run(task_id: str, paths: list[str | None], comparison) -> None:
    try:
        await run_with_concurrency_limit(comparison)
        # right after the comparison, while the model is still loaded
        warning = await asyncio.to_thread(_short_context)
        if warning:
            result = json.loads(await store.hget(task_id, "result_json"))
            result["warnings"] = (result.get("warnings") or []) + [warning]
            await store.hset(task_id, "result_json", json.dumps(result))
    except Exception as exc:
        logger.error("Comparison failed", exc_info=exc)
        await store.hset(task_id, mapping={
            "state": "FAILURE", "status": f"{type(exc).__name__}: {exc}"[:480],
        })
    finally:
        for path in paths:
            _remove(path)


@app.get("/")
async def root() -> dict[str, str]:
    return {"server": "metacheck-regcheck"}


@app.post("/api/v1/compare", status_code=202, dependencies=[Depends(require_token)])
async def compare(
    client: str = Form("ollama"),
    reasoning_effort: str | None = Form(None),
    append_previous_output: str = Form("no"),
    multiple_experiments: str = Form("no"),
    experiment_number: str | None = Form(None),
    experiment_text: str | None = Form(None),
    clinical_registration: str = Form("no"),
    registration_id: str | None = Form(None),
    preregistration: UploadFile | None = File(None),
    paper: UploadFile | None = File(None),
    dimensions_data: str | None = Form(None),
    dimension_set: str | None = Form(None),
) -> JSONResponse:
    if client != "ollama":
        raise HTTPException(400, "The local RegCheck server only works with client 'ollama'.")
    dims = _dimensions(dimension_set, dimensions_data)
    clinical = _yes(clinical_registration)
    if clinical and not (registration_id or "").strip():
        raise HTTPException(400, "Provide a registration_id.")

    paper_path, paper_ext = await _save(paper, "paper")
    prereg_path = None
    task_id = str(uuid.uuid4())
    shared: dict[str, Any] = {
        "parser_choice": "pymupdf",
        "task_id": task_id,
        "redis_client": store,
        "selected_dimensions": dims,
        "append_previous_output": _yes(append_previous_output),
        "reasoning_effort": reasoning_effort,
    }
    if clinical:
        async def comparison() -> None:
            await clinical_trial_comparison(
                registration_id, paper_path, paper_ext, "gpustack", **shared
            )
    else:
        try:
            prereg_path, prereg_ext = await _save(preregistration, "preregistration")
        except HTTPException:
            _remove(paper_path)
            raise

        async def comparison() -> None:
            await general_preregistration_comparison(
                prereg_path, prereg_ext, paper_path, paper_ext, "gpustack",
                multiple_experiments=multiple_experiments,
                experiment_number=experiment_number,
                experiment_text=experiment_text,
                **shared,
            )

    await store.hset(task_id, mapping={
        "state": "PENDING", "status": "Task queued",
        "processed_dimensions": 0, "total_dimensions": len(dims),
    })
    task = asyncio.create_task(_run(task_id, [paper_path, prereg_path], comparison))
    tasks.add(task)  # asyncio itself does not keep a running task alive
    task.add_done_callback(tasks.discard)
    return JSONResponse({"task_id": task_id, "state": "PENDING"}, status_code=202)


async def _task(task_id: str) -> dict[str, Any]:
    data = await store.hgetall(task_id)
    if not data:
        raise HTTPException(404, "Report not found")
    return data


@app.get("/api/v1/status/{task_id}", dependencies=[Depends(require_token)])
async def status(task_id: str) -> dict[str, Any]:
    data = await _task(task_id)
    return {"task_id": task_id} | {
        k: data.get(k) for k in ("state", "status", "processed_dimensions", "total_dimensions")
    }


@app.get("/api/v1/reports/{task_id}", dependencies=[Depends(require_token)])
async def report(task_id: str) -> dict[str, Any]:
    data = await _task(task_id)
    result = data.get("result_json")
    return {
        "task_id": task_id,
        "state": data.get("state"),
        "result": json.loads(result) if result else None,
    }
