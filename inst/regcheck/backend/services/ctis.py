"""Fetch a trial from the EU Clinical Trials Information System (CTIS).

CTIS holds trials authorised under the Clinical Trials Regulation (EU CT
numbers such as ``2022-500024-30-00``); it replaced EudraCT for new trials.
Its public API (``euclinicaltrials.eu/ctis-public-api/retrieve/{number}``,
anonymous JSON) returns the *currently authorised* application only. The
record lists every application that has been authorised (the initial one and
each substantial modification, with decision dates) but not their content, so
there is no way to retrieve the text as it stood at recruitment start. The
metadata therefore reports how many modifications were authorised after
recruitment started, so a reader knows how far the current text may differ
from what was registered then, and a request for an earlier version is refused
(see ``registry_versions``).

An unknown number is answered with HTTP 200 and an empty JSON object.
"""

from __future__ import annotations

import logging
import os
import re
import time
from datetime import date
from typing import Any, Callable

import requests

from .registry_versions import VersionSelector, parse_version_selector, require_current_only

logger = logging.getLogger(__name__)

__all__ = ["find_ctis_id", "extract_ctis_id", "fetch_ctis_json", "extract_nested_trial_with_metadata"]

RETRIEVE_URL = "https://euclinicaltrials.eu/ctis-public-api/retrieve/{ct_number}"
RECORD_URL = "https://euclinicaltrials.eu/search-for-clinical-trials/?lang=en&EUCT={ct_number}"

_ID_RE = re.compile(r"(?<![\d-])(\d{4}-5\d{5}-\d{2}-\d{2})(?![\d-])")


def _int_env(name: str, default: int) -> int:
    try:
        return max(1, int((os.environ.get(name) or "").strip()))
    except (TypeError, ValueError):
        return default


_CONNECT_TIMEOUT = 10
_READ_TIMEOUT = _int_env("CTIS_API_TIMEOUT", 30)
_MAX_ATTEMPTS = _int_env("CTIS_MAX_ATTEMPTS", 3)
_RETRY_STATUS = {502, 503, 504}

# Code lists the retrieve endpoint returns as bare codes. Each label below was
# checked against the label CTIS's own search endpoint gives the same trial; a
# code not listed here is left out of the registration text rather than guessed.
_PHASES = {
    "1": "Human Pharmacology (Phase I) - First administration to humans",
    "2": "Human Pharmacology (Phase I) - Bioequivalence Study",
    "3": "Human Pharmacology (Phase I) - Other",
    "4": "Therapeutic exploratory (Phase II)",
    "5": "Therapeutic confirmatory (Phase III)",
    "6": "Therapeutic use (Phase IV)",
    "7": "Phase I and Phase II (Integrated) - First administration to humans",
    "8": "Phase I and Phase II (Integrated) - Bioequivalence Study",
    "9": "Phase I and Phase II (Integrated) - Other",
    "10": "Phase II and Phase III (Integrated)",
}
_AGE_RANGES = {"2": "0-17 years", "3": "18-64 years", "4": "65+ years"}


def find_ctis_id(text: str | None) -> str | None:
    """Return the EU CT number in ``text`` (bare or inside a URL), or None."""
    match = _ID_RE.search(text or "")
    return match.group(1) if match else None


def extract_ctis_id(text: str) -> str:
    ct_number = find_ctis_id(text)
    if not ct_number:
        raise ValueError("Unable to parse an EU CT (CTIS) number from input")
    return ct_number


def fetch_ctis_json(ct_number: str) -> dict[str, Any]:
    url = RETRIEVE_URL.format(ct_number=ct_number)
    headers = {"Accept": "application/json", "User-Agent": "RegCheck"}
    last_exc: Exception | None = None
    for attempt in range(_MAX_ATTEMPTS):
        try:
            resp = requests.get(url, headers=headers, timeout=(_CONNECT_TIMEOUT, _READ_TIMEOUT))
        except (requests.Timeout, requests.ConnectionError) as exc:
            last_exc = exc
            logger.warning("CTIS request failed (%d/%d): %s", attempt + 1, _MAX_ATTEMPTS, exc)
        else:
            if resp.status_code not in _RETRY_STATUS:
                resp.raise_for_status()
                try:
                    payload = resp.json()
                except ValueError as exc:
                    raise ValueError("CTIS returned a record that couldn't be read.") from exc
                return payload if isinstance(payload, dict) else {}
            last_exc = requests.HTTPError(f"CTIS returned {resp.status_code}")
        if attempt < _MAX_ATTEMPTS - 1:
            time.sleep(1.5 * (attempt + 1))
    raise RuntimeError("CTIS could not be reached; try again later.") from last_exc


# ----------------------------------------------------------------------- helpers


def _dig(obj: Any, *path: str) -> Any:
    for key in path:
        if not isinstance(obj, dict):
            return None
        obj = obj.get(key)
    return obj


def _list(value: Any) -> list[Any]:
    return value if isinstance(value, list) else []


def _clean(value: Any) -> str:
    return re.sub(r"[ \t]+", " ", str(value)).strip() if value not in (None, "") else ""


def _iso(value: Any) -> date | None:
    try:
        return date.fromisoformat(str(value or "")[:10])
    except ValueError:
        return None


def _numbered(items: list[Any], key: str) -> str:
    """Join a CTIS numbered list (``[{number, <key>}, ...]``) into one text."""
    rows = [
        (item.get("number"), _clean(item.get(key)))
        for item in items
        if isinstance(item, dict) and _clean(item.get(key))
    ]
    rows.sort(key=lambda row: row[0] if isinstance(row[0], int) else 0)
    if len(rows) == 1:
        return rows[0][1]
    return "\n".join(
        text if re.match(r"\d+[.)]\s", text) else f"{i}. {text}"  # keep the sponsor's own numbering
        for i, (_n, text) in enumerate(rows, start=1)
    )


def _yes_no(value: Any) -> str:
    return "Yes" if value is True else "No" if value is False else ""


def _build_nested(record: dict[str, Any]) -> dict[str, dict[str, str]]:
    app = record.get("authorizedApplication") or {}
    part1 = app.get("authorizedPartI") or {}
    details = part1.get("trialDetails") or {}
    info = details.get("trialInformation") or {}
    nested: dict[str, dict[str, str]] = {}

    def add(section: str, label: str, value: Any) -> None:
        text = _clean(value) if not isinstance(value, str) else value.strip()
        if text:
            nested.setdefault(section, {})[label] = text

    ids = details.get("clinicalTrialIdentifiers") or {}
    add("Identification", "EU CT number", record.get("ctNumber"))
    add("Identification", "Full title", ids.get("fullTitle"))
    if _clean(ids.get("publicTitle")) != _clean(ids.get("fullTitle")):
        add("Identification", "Public title", ids.get("publicTitle"))
    add("Identification", "Short title", ids.get("shortTitle"))
    for i, reg in enumerate(_list(_dig(ids, "secondaryIdentifyingNumbers", "additionalRegistries")), start=1):
        if isinstance(reg, dict):
            label = _clean(reg.get("ctRegistryName") or reg.get("otherRegistryName") or f"Other registry {i}")
            add("Identification", f"Secondary identifier ({label})", reg.get("number"))
    add("Identification", "Sponsors", "; ".join(
        _clean(_dig(s, "organisation", "name") or s.get("organisationName") or s.get("name"))
        for s in _list(part1.get("sponsors")) if isinstance(s, dict)
    ).strip("; "))

    category = info.get("trialCategory") or {}
    add("Design", "Trial phase", _PHASES.get(str(category.get("trialPhase") or ""), ""))
    add("Design", "Low-intervention trial", _yes_no(category.get("isLowIntervention")))
    add("Design", "Trial category justification", category.get("justificationForTrialCategory"))
    for i, period in enumerate(_list(_dig(details, "protocolInformation", "studyDesign", "periodDetails")), start=1):
        if not isinstance(period, dict):
            continue
        title = _clean(period.get("title")) or f"Period {i}"
        add("Design", f"Period {i}: {title}", period.get("description"))
        for j, arm in enumerate(_list(period.get("armDetails")), start=1):
            if isinstance(arm, dict):
                arm_title = _clean(arm.get("title")) or f"Arm {j}"
                add("Design", f"Period {i} arm {j}: {arm_title}", arm.get("description") or arm_title)

    condition = info.get("medicalCondition") or {}
    add("Conditions", "Medical condition", "\n".join(
        _clean(c.get("medicalCondition")) for c in _list(condition.get("partIMedicalConditions")) if isinstance(c, dict)
    ))
    add("Conditions", "MedDRA terms", ", ".join(
        _clean(t.get("termName")) for t in _list(condition.get("meddraConditionTerms")) if isinstance(t, dict) and t.get("termName")
    ))

    objective = info.get("trialObjective") or {}
    add("Objectives", "Main objective", objective.get("mainObjective"))
    add("Objectives", "Secondary objectives", _numbered(_list(objective.get("secondaryObjectives")), "secondaryObjective"))

    eligibility = info.get("eligibilityCriteria") or {}
    add("Eligibility", "Principal inclusion criteria",
        _numbered(_list(eligibility.get("principalInclusionCriteria")), "principalInclusionCriteria"))
    add("Eligibility", "Principal exclusion criteria",
        _numbered(_list(eligibility.get("principalExclusionCriteria")), "principalExclusionCriteria"))

    endpoints = info.get("endPoint") or {}
    add("Endpoints", "Primary end points", _numbered(_list(endpoints.get("primaryEndPoints")), "endPoint"))
    add("Endpoints", "Secondary end points", _numbered(_list(endpoints.get("secondaryEndPoints")), "endPoint"))

    population = info.get("populationOfTrialSubjects") or {}
    ages = [_AGE_RANGES.get(str(a.get("ageRangeCategoryCode") or ""), "") for a in _list(population.get("ageRanges")) if isinstance(a, dict)]
    add("Population", "Age ranges", ", ".join(a for a in ages if a))
    add("Population", "Subject groups", ", ".join(
        _clean(g.get("name")) for g in _list(population.get("clinicalTrialGroups")) if isinstance(g, dict) and g.get("name")
    ))
    add("Population", "Female subjects", _yes_no(population.get("isFemaleSubjects")))
    add("Population", "Male subjects", _yes_no(population.get("isMaleSubjects")))
    add("Population", "Vulnerable population", _yes_no(population.get("isVulnerablePopulationSelected")))
    planned_total = 0
    for part2 in _list(app.get("authorizedPartsII")):
        if not isinstance(part2, dict):
            continue
        country = _clean(_dig(part2, "mscInfo", "mscName") or _dig(part2, "mscInfo", "countryName"))
        count = part2.get("recruitmentSubjectCount")
        if country and isinstance(count, int):
            add("Population", f"Planned number of subjects ({country})", str(count))
            planned_total += count
    if planned_total:
        add("Population", "Planned number of subjects (all member states concerned)", str(planned_total))
    if isinstance(part1.get("rowSubjectCount"), int) and part1["rowSubjectCount"]:
        add("Population", "Planned number of subjects (rest of world)", str(part1["rowSubjectCount"]))

    for i, product in enumerate(_list(part1.get("products")), start=1):
        if not isinstance(product, dict):
            continue
        pinfo = product.get("productDictionaryInfo") or {}
        bits = [
            _clean(pinfo.get("prodName")),
            _clean(pinfo.get("activeSubstanceName")),
            _clean(pinfo.get("pharmForm")),
        ]
        add("Products", f"Product {i}", ", ".join(b for b in bits if b))
    for i, role in enumerate(_list(part1.get("productRoleGroupInfos")), start=1):
        if isinstance(role, dict):
            add("Products", f"Product role {i}", ": ".join(
                b for b in (_clean(role.get("productRoleName")), _clean(role.get("comments"))) if b
            ))

    duration = info.get("trialDuration") or {}
    add("Dates", "Estimated recruitment start date", duration.get("estimatedRecruitmentStartDate"))
    add("Dates", "Estimated end date", duration.get("estimatedEndDate"))
    return nested


def _recruitment_start(app: dict[str, Any]) -> date | None:
    """Earliest actual recruitment start reported by any member state."""
    starts: list[date] = []
    for part2 in _list(app.get("authorizedPartsII")):
        for period in _list(_dig(part2, "mscInfo", "trialRecruitmentPeriod")):
            start = _iso(period.get("recruitmentStartDate")) if isinstance(period, dict) else None
            if start:
                starts.append(start)
    return min(starts, default=None)


def extract_nested_trial_with_metadata(
    ct_number: str,
    *,
    version: "VersionSelector | str | int | None" = None,
    json_fetcher: Callable[[str], dict[str, Any]] | None = None,
) -> tuple[dict[str, dict[str, str]], dict[str, Any]]:
    """Fetch the currently authorised CTIS record as ``{section: {field: text}}``
    plus metadata listing the authorised applications behind it."""
    selector = parse_version_selector(version)
    require_current_only(selector, "CTIS")
    ct_number = extract_ctis_id(ct_number)
    record = (json_fetcher or fetch_ctis_json)(ct_number)
    app = record.get("authorizedApplication") if isinstance(record, dict) else None
    if not isinstance(app, dict) or not app.get("authorizedPartI"):
        raise ValueError(f"No public CTIS record was found for {ct_number}.")

    nested = _build_nested(record)
    start = _recruitment_start(app)
    applications: list[dict[str, Any]] = []
    for entry in _list(app.get("applicationInfo")):
        if not isinstance(entry, dict):
            continue
        decided = _iso(entry.get("decisionDate"))
        submitted = _iso(entry.get("submissionDate"))
        applications.append(
            {
                "type": _clean(entry.get("type")),
                "key": _clean(entry.get("businessKey")),
                "status": _clean(entry.get("status")),
                "submission_date": submitted.isoformat() if submitted else None,
                "decision_date": decided.isoformat() if decided else None,
            }
        )
    decisions = [date.fromisoformat(a["decision_date"]) for a in applications if a["decision_date"]]
    after_start = (
        sum(
            1 for a in applications
            if a["decision_date"] and a["type"].upper() != "INITIAL" and date.fromisoformat(a["decision_date"]) > start
        )
        if start
        else None
    )
    if start:
        nested.setdefault("Dates", {})["Recruitment start date"] = start.isoformat()
    metadata: dict[str, Any] = {
        "registry": "ctis",
        "ctis_id": ct_number,
        "record_url": RECORD_URL.format(ct_number=ct_number),
        "trial_status": _clean(record.get("ctStatus")),
        "first_decision_date": min(decisions).isoformat() if decisions else None,
        "latest_decision_date": max(decisions).isoformat() if decisions else None,
        "start_date": start.isoformat() if start else None,
        "applications": applications,
        # Applications other than the initial one authorised after recruitment
        # started: each may have changed the text now shown (None = start unknown).
        "modifications_after_start": after_start,
        "transitioned_from_eudract": bool(_dig(app, "eudraCt", "isTransitioned")),
        "version_selector": str(selector),
        "source": "latest",
        "versioned": False,
    }
    return nested, metadata
