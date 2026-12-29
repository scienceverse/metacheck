"""Fetch a EudraCT protocol record from the EU Clinical Trials Register.

The register (``clinicaltrialsregister.eu``) holds trials authorised under the
Clinical Trials Directive. Each EudraCT number has one protocol record *per
member state* (``/ctr-search/trial/{number}/{country}``, country a two-letter
code or ``3rd`` for a trial run outside the EU/EEA), and each record can be
downloaded as plain text, one ``<code> <label>: <value>`` line per field.

Two properties shape this module:

* There is no version history. A record shows its current content only, so the
  version in force at recruitment start can't be recovered and a request for an
  earlier version is refused (see ``registry_versions``).
* The member-state records of one trial are near-identical but not the same
  (national sample size, dates, later national amendments). Given a bare
  EudraCT number, the record that was entered first is used, as the closest to
  the original registration; a country can be named to choose another
  (``2004-000612-54/SE``).

Trials authorised under the Clinical Trials Regulation live in CTIS instead
(see ``ctis``); their numbers have a fourth group (``2022-501234-12-00``).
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

__all__ = [
    "find_eudract_id",
    "extract_eudract_id",
    "list_country_records",
    "fetch_record_text",
    "parse_record_text",
    "extract_nested_trial_with_metadata",
]

BASE_URL = "https://www.clinicaltrialsregister.eu/ctr-search"
SEARCH_URL = BASE_URL + "/search"
DOWNLOAD_URL = BASE_URL + "/rest/download/trial/{eudract_id}/{country}"
RECORD_URL = BASE_URL + "/trial/{eudract_id}/{country}"

# A EudraCT number is YYYY-NNNNNN-CC; a fourth "-NN" group makes it a CTIS number.
_ID_RE = re.compile(r"(?<![\d-])(\d{4}-\d{6}-\d{2})(?![\d-])(?:\s*/\s*([A-Za-z]{2}|3rd)(?![A-Za-z]))?", re.IGNORECASE)
_RECORD_LINK_RE = re.compile(r"/ctr-search/trial/(\d{4}-\d{6}-\d{2})/([A-Za-z]{2}|3rd)(?=[\"'/?#\s])")
_ABSENT = {"", "information not present in eudract"}
_MAX_COUNTRY_RECORDS = 40


def _int_env(name: str, default: int) -> int:
    try:
        return max(1, int((os.environ.get(name) or "").strip()))
    except (TypeError, ValueError):
        return default


_CONNECT_TIMEOUT = 10
_READ_TIMEOUT = _int_env("EUDRACT_API_TIMEOUT", 30)
_MAX_ATTEMPTS = _int_env("EUDRACT_MAX_ATTEMPTS", 3)
_RETRY_STATUS = {502, 503, 504}
_HEADERS = {"User-Agent": "RegCheck"}


# --------------------------------------------------------------------------- ids


def _normalise_country(country: str | None) -> str | None:
    if not country:
        return None
    return "3rd" if country.lower() == "3rd" else country.upper()


def find_eudract_id(text: str | None) -> tuple[str, str | None] | None:
    """Return ``(eudract_number, country_or_None)`` found in ``text`` (a bare
    number, ``number/CC`` or a register URL), or None."""
    match = _ID_RE.search(text or "")
    if not match:
        return None
    return match.group(1), _normalise_country(match.group(2))


def extract_eudract_id(text: str) -> tuple[str, str | None]:
    found = find_eudract_id(text)
    if not found:
        raise ValueError("Unable to parse a EudraCT number from input")
    return found


# ------------------------------------------------------------------------- fetch


def _get(url: str, *, params: dict[str, str] | None = None) -> requests.Response:
    last_exc: Exception | None = None
    for attempt in range(_MAX_ATTEMPTS):
        try:
            resp = requests.get(url, params=params, headers=_HEADERS, timeout=(_CONNECT_TIMEOUT, _READ_TIMEOUT))
        except (requests.Timeout, requests.ConnectionError) as exc:
            last_exc = exc
            logger.warning("EU CTR request failed (%d/%d): %s", attempt + 1, _MAX_ATTEMPTS, exc)
        else:
            if resp.status_code not in _RETRY_STATUS:
                resp.raise_for_status()
                return resp
            last_exc = requests.HTTPError(f"EU Clinical Trials Register returned {resp.status_code}")
        if attempt < _MAX_ATTEMPTS - 1:
            time.sleep(1.5 * (attempt + 1))
    raise RuntimeError("The EU Clinical Trials Register could not be reached; try again later.") from last_exc


def list_country_records(eudract_id: str) -> list[str]:
    """Country codes that have a protocol record for ``eudract_id``, in the
    register's own order. Empty when the number isn't in the register."""
    html = _get(SEARCH_URL, params={"query": f"eudract_number:{eudract_id}"}).text
    countries: list[str] = []
    for number, country in _RECORD_LINK_RE.findall(html):
        code = _normalise_country(country)
        if number == eudract_id and code and code not in countries:
            countries.append(code)
    return countries


def fetch_record_text(eudract_id: str, country: str) -> str:
    """The plain-text download of one member-state record ('' if there is none;
    the register answers an unknown country with an HTTP 500 page)."""
    try:
        resp = _get(DOWNLOAD_URL.format(eudract_id=eudract_id, country=country))
    except requests.HTTPError as exc:
        if exc.response is not None and exc.response.status_code in (404, 500):
            return ""
        raise
    resp.encoding = resp.encoding if resp.encoding and resp.encoding.lower() != "iso-8859-1" else "utf-8"
    return resp.text or ""


# ------------------------------------------------------------------------- parse

_SECTION_RE = re.compile(r"^([A-Z])\. (?!.*:\s)(\S.*?)\s*$")
_GROUP_RE = re.compile(r"^(?:(Sponsor) (\d+)|D\.(IMP): (\d+)|D\.8 (Placebo): (\d+))\s*$")
# A coded line: "E.5.1 Primary end point(s): ...", "B.3.1 and B.3.2\tStatus ...", "N. Date of ...".
_CODED_RE = re.compile(r"^[A-Z]\.(?:\d[\d.]*)?(?:\s+(?:and|to)\s+[A-Z]\.\d[\d.]*)?[ \t]")
_UNCODED_SUBHEADINGS = {"MedDRA Classification"}
_SUMMARY_KEYS = {
    "EudraCT Number",
    "Sponsor's Protocol Code Number",
    "National Competent Authority",
    "Clinical Trial Type",
    "Trial Status",
    "Date on which this record was first entered in the EudraCT database",
    "Link",
}


def parse_record_text(text: str) -> dict[str, dict[str, str]]:
    """Parse a record download into ``{section: {field: value}}``. Fields the
    register marks as absent are dropped; repeated groups (sponsors, IMPs) get
    their group as a prefix so field names stay unique."""
    nested: dict[str, dict[str, str]] = {}
    section = "Summary"
    group = ""
    current: tuple[str, str] | None = None  # (section, key) accepting continuation lines

    def put(key: str, value: str) -> None:
        nonlocal current
        key = re.sub(r"\s+", " ", key).strip()
        if group:
            key = f"{group} → {key}"
        bucket = nested.setdefault(section, {})
        unique, n = key, 2
        while unique in bucket:
            unique, n = f"{key} ({n})", n + 1
        bucket[unique] = value.strip()
        current = (section, unique)

    for raw in (text or "").replace("\r\n", "\n").replace("\r", "\n").split("\n"):
        line = raw.rstrip()
        if not line.strip():
            continue
        if line.strip() == "Summary":
            section, group, current = "Summary", "", None
            continue
        header = _SECTION_RE.match(line)
        if header and ":" not in line:
            section, group, current = f"{header.group(1)}. {header.group(2)}", "", None
            continue
        grp = _GROUP_RE.match(line)
        if grp:
            parts = [p for p in grp.groups() if p]
            group, current = f"{parts[0]} {parts[1]}", None
            continue
        if line.strip() in _UNCODED_SUBHEADINGS:
            current = None
            continue
        coded = bool(_CODED_RE.match(line))
        if line.endswith(":"):  # an empty field whose label may itself contain a colon
            label, sep, value = line[:-1], ":", ""
        else:
            label, sep, value = line.partition(":")
        is_field = sep and (coded or (section == "Summary" and label.strip() in _SUMMARY_KEYS))
        if is_field:
            put(label, value)
        elif coded:
            current = None  # a sub-heading such as "E.5 End points"
        elif current is not None:
            sec, key = current
            nested[sec][key] = (nested[sec][key] + "\n" + line.strip()).strip()
    for sec in list(nested):
        nested[sec] = {k: v for k, v in nested[sec].items() if v.strip().lower() not in _ABSENT}
        if not nested[sec]:
            del nested[sec]
    return nested


def _iso(value: str | None) -> date | None:
    try:
        return date.fromisoformat((value or "").strip()[:10])
    except ValueError:
        return None


def _summary(nested: dict[str, dict[str, str]], key: str) -> str | None:
    return (nested.get("Summary") or {}).get(key)


def _first(nested: dict[str, dict[str, str]], prefix: str) -> str | None:
    for fields in nested.values():
        for key, value in fields.items():
            if key.startswith(prefix):
                return value
    return None


# ------------------------------------------------------------------------ public


def extract_nested_trial_with_metadata(
    eudract_id: str,
    *,
    version: "VersionSelector | str | int | None" = None,
    country_lister: Callable[[str], list[str]] | None = None,
    text_fetcher: Callable[[str, str], str] | None = None,
) -> tuple[dict[str, dict[str, str]], dict[str, Any]]:
    """Fetch the protocol record for ``eudract_id`` (optionally ``number/CC``) as
    ``{section: {field: text}}`` plus metadata saying which member-state record
    was used and that it is the current, unversioned text."""
    selector = parse_version_selector(version)
    require_current_only(selector, "The EU Clinical Trials Register (EudraCT)")
    number, country = extract_eudract_id(eudract_id)
    lister = country_lister or list_country_records
    fetcher = text_fetcher or fetch_record_text

    available = lister(number)[:_MAX_COUNTRY_RECORDS]
    if country:
        # Don't ask the register for a country it doesn't list for this trial.
        chosen_text = fetcher(number, country) if (not available or country in available) else ""
        parsed = parse_record_text(chosen_text)
        if not parsed:
            listed = f" Records exist for: {', '.join(available)}." if available else ""
            raise ValueError(f"The EU Clinical Trials Register has no {country} record for {number}.{listed}")
        chosen, selection = country, "requested"
    else:
        if not available:
            raise ValueError(
                f"No protocol record for {number} was found in the EU Clinical Trials Register. "
                "Trials authorised under the Clinical Trials Regulation are in CTIS and have a "
                "number of the form 2022-501234-12-00."
            )
        # Earliest-entered member-state record: the closest to the original registration.
        candidates: list[tuple[date, int, str, dict[str, dict[str, str]]]] = []
        for index, code in enumerate(available):
            record = parse_record_text(fetcher(number, code))
            if not record:
                continue
            entered = _iso(_summary(record, "Date on which this record was first entered in the EudraCT database"))
            candidates.append((entered or date.max, index, code, record))
        if not candidates:
            raise ValueError(f"The EU Clinical Trials Register returned no readable record for {number}.")
        _entered, _index, chosen, parsed = min(candidates, key=lambda item: (item[0], item[1]))
        selection = "earliest_entered" if len(candidates) > 1 else "only_record"

    first_entered = _iso(_summary(parsed, "Date on which this record was first entered in the EudraCT database"))
    decision = _iso(_first(parsed, "N. Date of Competent Authority Decision"))
    metadata: dict[str, Any] = {
        "registry": "eudract",
        "eudract_id": number,
        "country": chosen,
        "country_selection": selection,
        "available_countries": available or [chosen],
        "record_url": RECORD_URL.format(eudract_id=number, country=chosen),
        "first_entered_date": first_entered.isoformat() if first_entered else None,
        "competent_authority_decision_date": decision.isoformat() if decision else None,
        "trial_status": _summary(parsed, "Trial Status"),
        "start_date": None,  # the protocol record has no recruitment start date
        "version_selector": str(selector),
        "source": "latest",
        "versioned": False,
    }
    return parsed, metadata
