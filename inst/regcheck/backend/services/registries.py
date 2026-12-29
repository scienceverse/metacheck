"""Trial-registry dispatch: tell registries apart by identifier, fetch the
requested version, and describe what was fetched.

Supported sources and how far each can honour a version request (see
``registry_versions`` for the selector grammar):

==================  ==========================  =================================
Registry            Identifier                  Versions
==================  ==========================  =================================
ClinicalTrials.gov  ``NCT01234567``             full history: any selector
ISRCTN              ``ISRCTN17573805``          reconstructed: auto/latest/first/date
EudraCT (EU CTR)    ``2004-000612-54[/SE]``     current record only
CTIS                ``2022-500024-30-00``       current record only
ANZCTR              ``ACTRN12620000445976``     current record only (WHO ICTRP mirror)
ChiCTR              ``ChiCTR2000029308``        current record only (WHO ICTRP mirror)
==================  ==========================  =================================

ANZCTR and ChiCTR can't be read by a program, so they come from the WHO ICTRP
mirror (``ictrp``). Any registry's record, at any version, can instead be
supplied as a page saved from a browser (``saved_registration``).
"""

from __future__ import annotations

import re
from typing import Any, Callable

from . import ctis, eudract, ictrp, isrctn, trials
from .registry_versions import VersionSelector, parse_version_selector, require_current_only

__all__ = [
    "REGISTRY_LABELS",
    "SUPPORTED_IDS_HINT",
    "ID_KEYS",
    "detect_registry",
    "find_first_registry",
    "check_version_supported",
    "fetch_registration",
    "version_label",
    "parse_version_selector",
    "registration_disclosure",
]

REGISTRY_LABELS = {
    "clinicaltrials.gov": "ClinicalTrials.gov",
    "isrctn": "ISRCTN",
    "eudract": "EudraCT",
    "ctis": "CTIS",
    "anzctr": "ANZCTR",
    "chictr": "ChiCTR",
}

# The metadata key that carries each registry's identifier.
ID_KEYS = {
    "clinicaltrials.gov": "nct_id",
    "isrctn": "isrctn_id",
    "eudract": "eudract_id",
    "ctis": "ctis_id",
    "anzctr": "anzctr_id",
    "chictr": "chictr_id",
}

SUPPORTED_IDS_HINT = (
    "Enter a ClinicalTrials.gov ID (e.g. NCT01234567), an ISRCTN ID (e.g. ISRCTN17573805), "
    "a EudraCT number (e.g. 2004-000612-54, optionally with a country as 2004-000612-54/SE) "
    "an EU CT number from CTIS (e.g. 2022-500024-30-00), an ANZCTR ID (e.g. ACTRN12620000445976) "
    "or a ChiCTR ID (e.g. ChiCTR2000029308)."
)

_NCT_RE = re.compile(r"NCT\d{8}", re.IGNORECASE)


def detect_registry(text: str | None) -> tuple[str, str] | None:
    """Return ``(registry, canonical_id)`` for the identifier or link in
    ``text``, or None. A EudraCT id keeps its country suffix (``number/CC``)."""
    text = text or ""
    nct = _NCT_RE.search(text)
    if nct:
        return "clinicaltrials.gov", nct.group(0).upper()
    isrctn_id = isrctn.find_isrctn_id(text)
    if isrctn_id:
        return "isrctn", isrctn_id
    anzctr_id = ictrp.find_anzctr_id(text)
    if anzctr_id:
        return "anzctr", anzctr_id
    chictr_id = ictrp.find_chictr_id(text)
    if chictr_id:
        return "chictr", chictr_id
    ctis_id = ctis.find_ctis_id(text)  # before EudraCT: a CTIS number has a fourth group
    if ctis_id:
        return "ctis", ctis_id
    eudract_id = eudract.find_eudract_id(text)
    if eudract_id:
        number, country = eudract_id
        return "eudract", f"{number}/{country}" if country else number
    return None


def find_first_registry(text: str | None) -> tuple[str, str] | None:
    """Like ``detect_registry`` for a whole document: the identifier that appears
    first wins (a registry page names its own ID before any cross-registered one)."""
    text = text or ""
    upper = text.upper()
    best: tuple[int, str, str] | None = None
    remaining = text
    seen: set[str] = set()
    # Each pass finds the highest-priority registry still present; removing its
    # id exposes the next, so every registry on the page is considered.
    while True:
        detected = detect_registry(remaining)
        if detected is None or detected[0] in seen:
            break
        seen.add(detected[0])
        registry, canonical_id = detected
        needle = canonical_id.split("/")[0].upper()
        position = upper.find(needle)
        if position < 0:
            position = len(upper)
        if best is None or position < best[0]:
            best = (position, registry, canonical_id)
        remaining = re.sub(re.escape(needle), " ", remaining, flags=re.IGNORECASE)
    return (best[1], best[2]) if best else None


def fetch_registration(
    registry: str,
    registration_id: str,
    version: "VersionSelector | str | int | None" = None,
    *,
    ctgov_fetcher: Callable[..., tuple[dict, dict]] | None = None,
) -> tuple[dict[str, dict[str, str]], dict[str, Any]]:
    """Fetch ``registration_id`` from ``registry`` at ``version`` as
    ``({section: {field: text}}, metadata)``. Blocking (network)."""
    selector = parse_version_selector(version)
    # ``auto`` is passed by omission so a fetcher written before version
    # selection existed (one positional id) still works.
    kwargs: dict[str, Any] = {} if selector.is_auto else {"version": selector}
    if registry == "clinicaltrials.gov":
        fetcher = ctgov_fetcher or trials.extract_nested_trial_with_metadata
        nested, metadata = fetcher(registration_id, **kwargs)
    elif registry == "isrctn":
        nested, metadata = isrctn.extract_nested_trial_with_metadata(registration_id, **kwargs)
    elif registry == "eudract":
        nested, metadata = eudract.extract_nested_trial_with_metadata(registration_id, **kwargs)
    elif registry == "ctis":
        nested, metadata = ctis.extract_nested_trial_with_metadata(registration_id, **kwargs)
    elif registry in ("anzctr", "chictr"):
        nested, metadata = ictrp.extract_nested_trial_with_metadata(registration_id, **kwargs)
    else:
        raise ValueError(f"Unsupported trial registry: {registry}")
    metadata = dict(metadata or {})
    metadata.setdefault("registry", registry)
    metadata.setdefault("version_selector", str(selector))
    return nested, metadata


def check_version_supported(registry: str, version: "VersionSelector | str | int | None") -> None:
    """Raise ValueError if ``registry`` can't serve ``version`` at all (checked
    before queueing a job, so the caller hears about it immediately)."""
    selector = parse_version_selector(version)
    if registry == "isrctn" and selector.kind == "number":
        raise ValueError(
            "ISRCTN records have no numbered versions. Use 'first', 'latest' or a date "
            "(YYYY-MM-DD) to choose the registration version."
        )
    if registry == "eudract":
        require_current_only(selector, "The EU Clinical Trials Register (EudraCT)")
    if registry == "ctis":
        require_current_only(selector, "CTIS")
    if registry in ("anzctr", "chictr"):
        ictrp.require_mirror_version(selector, registry)


def _plural(n: int, word: str) -> str:
    return f"{n} {word}{'' if n == 1 else 's'}"


def version_label(metadata: dict[str, Any], registration_id: str = "") -> str:
    """One sentence saying which version of the registration was compared."""
    registry = metadata.get("registry")
    selector = metadata.get("version_selector") or "auto"
    auto = selector == "auto"
    if metadata.get("source") == "saved_page":
        ident = metadata.get("registration_id") or registration_id
        name = REGISTRY_LABELS.get(registry or "", "")
        page = f"saved {name} page" if name else "saved registry page"
        label = f"{ident}, {page}" if ident else page.capitalize()
        if metadata.get("saved_file"):
            label += f" ({metadata['saved_file']})"
        return label + "; the version compared is the one shown on that page"
    if registry in ("anzctr", "chictr"):
        ident = metadata.get(ID_KEYS[registry]) or registration_id
        label = f"{ident}, current record as mirrored by WHO ICTRP"
        if metadata.get("mirror_last_refreshed"):
            label += f" (last refreshed {metadata['mirror_last_refreshed']})"
        label += "; WHO data set only, no earlier versions"
        start = metadata.get("start_date")
        registered = metadata.get("registration_date")
        if metadata.get("prospective") is False and start and registered:
            label += f". Registered {registered}, after first enrolment ({start})"
        elif start:
            label += f". First enrolment {start}"
        return label
    if registry == "clinicaltrials.gov":
        ident = metadata.get("nct_id") or registration_id
        number = metadata.get("selected_version_number")
        if number is None and metadata.get("selected_version") is not None:
            number = metadata["selected_version"] + 1
        total = (metadata.get("latest_history_version") or 0) + 1 if metadata.get("history_length") else None
        if number is None:
            reason = "no study start date" if not metadata.get("start_date") else "no version history"
            return f"{ident}, current version ({reason})"
        which = f"version {number}" + (f" of {total}" if total else "")
        if metadata.get("selected_version_date"):
            which += f", dated {metadata['selected_version_date']}"
        if not auto:
            why = {"latest": "latest version", "first": "first version"}.get(
                selector, f"in force on {selector}" if "-" in selector else "selected by number"
            )
            return f"{ident}, {which} ({why})"
        start = metadata.get("start_date")
        earliest = metadata.get("earliest_version_date")
        if start and earliest and earliest > start:
            return f"{ident}, {which} (earliest version; first registered after the study started on {start})"
        return f"{ident}, {which} (in force at study start, {start})"
    if registry == "isrctn":
        ident = metadata.get("isrctn_id") or registration_id
        if selector == "latest":
            return f"{ident}, as last updated ({metadata.get('last_updated')})"
        if selector == "first":
            return f"{ident}, as first registered ({metadata.get('registration_date')})"
        if not auto:
            return f"{ident}, version in force on {metadata.get('reference_date') or selector}"
        if metadata.get("prospective") is False:
            return (
                f"{ident}, as first registered ({metadata.get('registration_date')}); registered after "
                f"recruitment started ({metadata.get('start_date')})"
            )
        if metadata.get("start_date"):
            return f"{ident}, version in force at recruitment start ({metadata['start_date']})"
        return f"{ident}, current version (no recruitment start date)"
    if registry == "eudract":
        ident = metadata.get("eudract_id") or registration_id
        others = [c for c in metadata.get("available_countries") or [] if c != metadata.get("country")]
        picked = {
            "earliest_entered": "the earliest-entered member-state record",
            "only_record": "the only member-state record",
            "requested": "as requested",
        }.get(metadata.get("country_selection") or "", "")
        label = f"{ident}, {metadata.get('country')} record" + (f" ({picked})" if picked else "")
        label += ", current version; the register keeps no earlier versions"
        if others:
            label += f". Other records: {', '.join(others)}"
        return label
    if registry == "ctis":
        ident = metadata.get("ctis_id") or registration_id
        label = f"{ident}, currently authorised version"
        if metadata.get("latest_decision_date"):
            label += f" (last decision {metadata['latest_decision_date']})"
        label += "; CTIS publishes no earlier versions"
        after = metadata.get("modifications_after_start")
        if after:
            label += (
                f". {_plural(after, 'modification')} authorised after recruitment started "
                f"({metadata.get('start_date')})"
            )
        elif after == 0:
            label += f". No modification authorised after recruitment started ({metadata.get('start_date')})"
        return label
    return registration_id


_DISCLOSURE_KEYS = (
    "registry",
    "version_selector",
    "source",
    "start_date",
    # ClinicalTrials.gov
    "nct_id",
    "selected_version_number",
    "selected_version_date",
    # ISRCTN
    "isrctn_id",
    "registration_date",
    "last_updated",
    "prospective",
    "reference_date",
    # EudraCT
    "eudract_id",
    "country",
    "country_selection",
    "available_countries",
    "record_url",
    "first_entered_date",
    # ANZCTR, ChiCTR (WHO ICTRP mirror)
    "anzctr_id",
    "chictr_id",
    "mirror",
    "mirror_url",
    "mirror_last_refreshed",
    # Saved registry page
    "registration_id",
    "saved_file",
    # CTIS
    "ctis_id",
    "latest_decision_date",
    "modifications_after_start",
)


def registration_disclosure(metadata: dict[str, Any], registration_id: str = "") -> dict[str, Any]:
    """The part of a registry fetch that is shown to the reader: which registry
    and version were compared, and (ISRCTN) each field's recovery tier."""
    out: dict[str, Any] = {k: metadata.get(k) for k in _DISCLOSURE_KEYS if metadata.get(k) is not None}
    registry = metadata.get("registry")
    out["registry"] = registry
    out["registry_label"] = REGISTRY_LABELS.get(registry or "", registry or "") or "Trial registry"
    out["version_label"] = version_label(metadata, registration_id)
    # Whether the text is known to be the version asked for, or just the current
    # record of a registry that keeps no history.
    out["versioned"] = metadata.get("versioned", True)
    out["fields"] = [
        {"field": f.get("field"), "tier": f.get("tier"), "reason": f.get("reason")}
        for f in metadata.get("fields") or []
    ]
    return out
