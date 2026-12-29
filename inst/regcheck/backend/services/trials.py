from __future__ import annotations

import logging
import re
from datetime import date, datetime
from typing import Any, Dict, Tuple

import requests

from .registry_versions import AUTO, VersionSelector, parse_version_selector

logger = logging.getLogger(__name__)

V2_STUDY_URL = "https://clinicaltrials.gov/api/v2/studies/{nct_id}"
HISTORY_LIST_URL = "https://clinicaltrials.gov/api/int/studies/{nct_id}/history"
HISTORY_VERSION_URL = "https://clinicaltrials.gov/api/int/studies/{nct_id}/history/{version}"


def extract_nct_id(text: str) -> str:
    match = re.search(r"(NCT\d{8})", text, re.IGNORECASE)
    if not match:
        raise ValueError("Unable to parse NCT ID from input")
    return match.group(1).upper()

def parse_date(date_str: str | None) -> date | None:
    if not date_str:
        return None
    for fmt in ("%Y-%m-%d", "%Y-%m", "%Y"):
        try:
            parsed = datetime.strptime(date_str, fmt).date()
        except ValueError:
            continue
        if fmt == "%Y-%m":
            return parsed.replace(day=1)
        if fmt == "%Y":
            return parsed.replace(month=1, day=1)
        return parsed
    return None


def fetch_latest_study(
    nct_id: str, session: requests.Session | None = None
) -> Dict[str, Any]:
    response = (session or requests).get(V2_STUDY_URL.format(nct_id=nct_id), timeout=30)
    response.raise_for_status()
    return response.json()


def fetch_history(
    nct_id: str, session: requests.Session | None = None
) -> list[dict[str, Any]]:
    response = (session or requests).get(HISTORY_LIST_URL.format(nct_id=nct_id), timeout=30)
    response.raise_for_status()
    payload = response.json()
    changes = payload.get("changes", [])
    return changes if isinstance(changes, list) else []


def fetch_version(
    nct_id: str, version: int, session: requests.Session | None = None
) -> Dict[str, Any]:
    response = (session or requests).get(
        HISTORY_VERSION_URL.format(nct_id=nct_id, version=version), timeout=30
    )
    response.raise_for_status()
    payload = response.json()
    if isinstance(payload, dict) and isinstance(payload.get("study"), dict):
        return payload["study"]
    return payload if isinstance(payload, dict) else {}


def select_version_before_start(
    history: list[dict[str, Any]], start_date: date | None
) -> Tuple[int | None, date | None, date | None]:
    if not start_date:
        return None, None, None

    parsed: list[tuple[int, date | None]] = []
    for entry in history:
        version = entry.get("version")
        if version is None:
            continue
        try:
            version_int = int(version)
        except (TypeError, ValueError):
            continue
        parsed.append((version_int, parse_date(entry.get("date"))))

    if not parsed:
        return None, None, None

    with_dates = [(ver, dt) for ver, dt in parsed if dt is not None]
    earliest_date = min((dt for _, dt in with_dates), default=None)
    latest_date = max((dt for _, dt in with_dates), default=None)

    if with_dates:
        eligible = [(ver, dt) for ver, dt in with_dates if dt <= start_date]
        if eligible:
            eligible.sort(key=lambda item: (item[1], item[0]))
            return eligible[-1][0], earliest_date, latest_date
        with_dates.sort(key=lambda item: (item[1], item[0]))
        return with_dates[0][0], earliest_date, latest_date

    parsed.sort(key=lambda item: item[0])
    return parsed[0][0], earliest_date, latest_date


def _history_versions(history: list[dict[str, Any]]) -> list[tuple[int, date | None]]:
    """``(api_version, date)`` per history entry, ordered oldest first. The API
    numbers versions from 0; the website shows the same versions from 1."""
    versions: list[tuple[int, date | None]] = []
    for entry in history:
        try:
            versions.append((int(entry.get("version")), parse_date(entry.get("date"))))
        except (TypeError, ValueError):
            continue
    versions.sort(key=lambda item: item[0])
    return versions


def _resolve_explicit_version(
    nct_id: str, selector: VersionSelector, versions: list[tuple[int, date | None]]
) -> int:
    """The API version number an explicit (non-auto) selector names."""
    if not versions:
        raise ValueError(f"ClinicalTrials.gov returned no version history for {nct_id}.")
    if selector.kind == "latest":
        return versions[-1][0]
    if selector.kind == "first":
        return versions[0][0]
    if selector.kind == "number":
        wanted = (selector.number or 0) - 1  # website numbering is 1-based
        if wanted not in {ver for ver, _ in versions}:
            raise ValueError(
                f"{nct_id} has no version {selector.number}; ClinicalTrials.gov lists versions "
                f"{versions[0][0] + 1} to {versions[-1][0] + 1}."
            )
        return wanted
    if selector.kind == "date":
        on = selector.on
        eligible = [ver for ver, dt in versions if dt is not None and on is not None and dt <= on]
        if not eligible:
            first_date = next((dt for _, dt in versions if dt is not None), None)
            raise ValueError(
                f"{nct_id} had no registered version on {selector}; its first version is dated "
                f"{first_date.isoformat() if first_date else 'unknown'}."
            )
        return eligible[-1]
    raise ValueError(f"Unsupported registration version '{selector}'.")


def fetch_trial_json_with_metadata(
    nct_id: str, version: "VersionSelector | str | int | None" = None
) -> Tuple[Dict[str, Any], Dict[str, Any]]:
    """Fetch ``nct_id`` at the requested registration version (see
    ``registry_versions``); the default is the version in force at study start."""
    selector = parse_version_selector(version)
    # The history endpoints 403 without the ncbi_sid cookie set by the study
    # request, so all three calls must share one session (issue #5).
    with requests.Session() as session:
        return _fetch_trial_json_with_metadata(nct_id, session, selector)


def _fetch_trial_json_with_metadata(
    nct_id: str, session: requests.Session, selector: VersionSelector = AUTO
) -> Tuple[Dict[str, Any], Dict[str, Any]]:
    latest = fetch_latest_study(nct_id, session)
    status = latest.get("protocolSection", {}).get("statusModule", {})
    start_date = parse_date((status.get("startDateStruct") or {}).get("date"))

    # ``selected_version`` / ``target_version`` / ``latest_history_version`` keep
    # the API's 0-based numbering (stored in existing reports);
    # ``selected_version_number`` is the 1-based number the website shows.
    metadata: dict[str, Any] = {
        "registry": "clinicaltrials.gov",
        "nct_id": nct_id,
        "start_date": start_date.isoformat() if start_date else None,
        "version_selector": str(selector),
        "source": "latest",
        "selected_version": None,
        "selected_version_number": None,
        "selected_version_date": None,
        "history_length": 0,
        "target_version": None,
        "earliest_version_date": None,
        "latest_version_date": None,
        "latest_history_version": -1,
    }

    if selector.is_auto and not start_date:
        return latest, metadata

    history = fetch_history(nct_id, session)
    versions = _history_versions(history)
    dated = [dt for _, dt in versions if dt is not None]
    latest_history_version = versions[-1][0] if versions else -1
    metadata.update(
        {
            "history_length": len(history),
            "earliest_version_date": min(dated).isoformat() if dated else None,
            "latest_version_date": max(dated).isoformat() if dated else None,
            "latest_history_version": latest_history_version,
        }
    )

    if selector.is_auto:
        target_version, _earliest, _latest = select_version_before_start(history, start_date)
    else:
        target_version = _resolve_explicit_version(nct_id, selector, versions)
    metadata["target_version"] = target_version
    if target_version is None:
        return latest, metadata

    version_dates = dict(versions)

    def _selected(source: str) -> None:
        selected_date = version_dates.get(target_version)
        metadata.update(
            {
                "source": source,
                "selected_version": target_version,
                "selected_version_number": target_version + 1,
                "selected_version_date": selected_date.isoformat() if selected_date else None,
            }
        )

    if target_version == latest_history_version:
        _selected("latest")
        return latest, metadata

    historical = fetch_version(nct_id, target_version, session)
    if not historical:
        if selector.is_auto:
            return latest, metadata
        raise ValueError(
            f"ClinicalTrials.gov returned no data for version {target_version + 1} of {nct_id}."
        )

    _selected("history")
    logger.info(
        "Using historical ClinicalTrials.gov version for %s",
        nct_id,
        extra={"metadata": metadata},
    )
    return historical, metadata



def nested_flatten_json(
    data: Dict[str, Any], parent_key: str = "", sep: str = " → "
) -> Dict[str, Dict[str, str]]:
    nested: Dict[str, Dict[str, str]] = {}

    def recurse(obj: Any, current_path: list[str]) -> None:
        if isinstance(obj, dict):
            for key, value in obj.items():
                cleaned_key = key.replace("Module", "").replace("module", "")
                new_path = current_path + [cleaned_key]
                recurse(value, new_path)
        elif isinstance(obj, list):
            for index, item in enumerate(obj):
                recurse(item, current_path + [f"[{index}]"])
        elif obj not in [None, ""]:
            if len(current_path) >= 2:
                dimension = current_path[0]
                subcomponent = sep.join(current_path[1:])
                nested.setdefault(dimension, {})[subcomponent] = str(obj)
            elif len(current_path) == 1:
                dimension = current_path[0]
                nested.setdefault(dimension, {})[""] = str(obj)

    recurse(data, [])
    return nested



def extract_nested_trial_with_metadata(
    nct_id: str,
    version: "VersionSelector | str | int | None" = None,
) -> Tuple[Dict[str, Dict[str, str]], Dict[str, Any]]:
    trial_json, metadata = fetch_trial_json_with_metadata(nct_id, version)
    protocol_section = trial_json.get("protocolSection", {})
    return nested_flatten_json(protocol_section), metadata
