"""Fetch an ANZCTR or ChiCTR registration from the WHO ICTRP search portal.

Neither registry can be read directly by a program: ANZCTR sits behind a
browser challenge and ChiCTR's firewall refuses non-browser clients, and
RegCheck does not work around either. WHO's International Clinical Trials
Registry Platform (``trialsearch.who.int``) mirrors both and serves a record by
its registry ID without a browser.

What the mirror gives, and what it doesn't:

* Only the WHO Trial Registration Data Set (titles, design, eligibility,
  interventions, outcomes, sample size, key dates), not the full registry record.
* The record as it stood when ICTRP last refreshed it. That can be years old
  (the "last refreshed" date is disclosed in the report), and there is no
  version history, so a request for an earlier version is refused.

For the full record, or the version that was in force at a given time, the
registry page itself can be saved from a browser and supplied as a file (see
``saved_registration``).
"""

from __future__ import annotations

import logging
import os
import re
import time
from datetime import date, datetime
from html.parser import HTMLParser
from typing import Any, Callable

import requests

from .registry_versions import VersionSelector, parse_version_selector

logger = logging.getLogger(__name__)

__all__ = [
    "REGISTRY_NAMES",
    "find_anzctr_id",
    "find_chictr_id",
    "fetch_record_html",
    "parse_record_html",
    "extract_nested_trial_with_metadata",
]

RECORD_URL = "https://trialsearch.who.int/Trial2.aspx"
REGISTRY_NAMES = {"anzctr": "ANZCTR", "chictr": "ChiCTR"}

_ANZCTR_RE = re.compile(r"(?<![A-Za-z0-9])ACTRN\s?(\d{14})(?!\d)", re.IGNORECASE)
# ChiCTR2000029308 (since 2018) or the older typed form, e.g. ChiCTR-TRC-12002399,
# ChiCTR-IPR-15006539, ChiCTR-OPN-16009113.
_CHICTR_RE = re.compile(
    r"(?<![A-Za-z0-9])ChiCTR\s?(\d{10}(?!\d)|(?:-[A-Za-z]{2,4}){1,2}-\d{8}(?!\d))", re.IGNORECASE
)


def _int_env(name: str, default: int) -> int:
    try:
        return max(1, int((os.environ.get(name) or "").strip()))
    except (TypeError, ValueError):
        return default


_CONNECT_TIMEOUT = 10
_READ_TIMEOUT = _int_env("ICTRP_API_TIMEOUT", 45)
_MAX_ATTEMPTS = _int_env("ICTRP_MAX_ATTEMPTS", 3)
_RETRY_STATUS = {500, 502, 503, 504}
_HEADERS = {"User-Agent": "RegCheck"}


# --------------------------------------------------------------------------- ids


def find_anzctr_id(text: str | None) -> str | None:
    """Return the canonical ``ACTRN`` + 14 digits found in ``text``, or None."""
    match = _ANZCTR_RE.search(text or "")
    return f"ACTRN{match.group(1)}" if match else None


def find_chictr_id(text: str | None) -> str | None:
    """Return the canonical ChiCTR registration number found in ``text``, or None."""
    match = _CHICTR_RE.search(text or "")
    return f"ChiCTR{match.group(1).upper()}" if match else None


# ------------------------------------------------------------------------- fetch


def fetch_record_html(trial_id: str) -> str:
    """Return the ICTRP record page for ``trial_id``. Blocking (network)."""
    last_error: Exception | None = None
    for attempt in range(_MAX_ATTEMPTS):
        try:
            response = requests.get(
                RECORD_URL,
                params={"TrialID": trial_id},
                headers=_HEADERS,
                timeout=(_CONNECT_TIMEOUT, _READ_TIMEOUT),
            )
            if response.status_code in _RETRY_STATUS and attempt + 1 < _MAX_ATTEMPTS:
                time.sleep(1.5 * (attempt + 1))
                continue
            response.raise_for_status()
            return response.text
        except requests.RequestException as exc:
            last_error = exc
            if attempt + 1 < _MAX_ATTEMPTS:
                time.sleep(1.5 * (attempt + 1))
    raise ValueError(
        f"The WHO ICTRP search portal could not be reached for {trial_id} ({last_error}). "
        "Try again later, or save the registry page from a browser and supply it as a registration file."
    )


# ------------------------------------------------------------------------- parse


class _IdTextCollector(HTMLParser):
    """Collect the text of every ``<span id=...>`` / ``<a id=...>`` on the page
    (the record's values are all id-tagged), keeping ``<br>`` as a line break."""

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.values: dict[str, str] = {}
        self._open: list[tuple[str, str]] = []  # (tag, id)
        self._parts: list[str] = []

    def handle_starttag(self, tag, attrs):
        if self._open:
            if tag == "br":
                self._parts.append("\n")
            return
        if tag in ("span", "a"):
            element_id = dict(attrs).get("id")
            if element_id and not element_id.startswith("Menu"):
                self._open.append((tag, element_id))
                self._parts = []

    def handle_startendtag(self, tag, attrs):
        if self._open and tag == "br":
            self._parts.append("\n")

    def handle_endtag(self, tag):
        if self._open and tag == self._open[-1][0]:
            _, element_id = self._open.pop()
            self.values[element_id] = _clean("".join(self._parts))

    def handle_data(self, data):
        if self._open:
            self._parts.append(data)


def _clean(value: str) -> str:
    lines = [re.sub(r"[ \t\r\f\v ]+", " ", line).strip() for line in value.split("\n")]
    return re.sub(r"\n{3,}", "\n\n", "\n".join(lines)).strip()


def _parse_date(value: str | None) -> date | None:
    value = (value or "").strip()
    if not value:
        return None
    for fmt in ("%Y-%m-%d", "%d/%m/%Y", "%d %B %Y", "%Y/%m/%d"):
        try:
            return datetime.strptime(value, fmt).date()
        except ValueError:
            continue
    return None


def _iso(value: str | None) -> str | None:
    parsed = _parse_date(value)
    return parsed.isoformat() if parsed else None


def _repeated(values: dict[str, str], prefix: str, suffix: str) -> list[tuple[str, str]]:
    """``[(row, value)]`` for a repeated field (``{prefix}_ctlNN_{suffix}``), in page order."""
    pattern = re.compile(rf"^{re.escape(prefix)}_ctl(\d+)_{re.escape(suffix)}$")
    rows = []
    for key, value in values.items():
        match = pattern.match(key)
        if match and value:
            rows.append((int(match.group(1)), value))
    return [(f"{n:02d}", v) for n, v in sorted(rows)]


def _joined(values: dict[str, str], prefix: str, suffix: str, sep: str = "; ") -> str:
    seen: list[str] = []
    for _, value in _repeated(values, prefix, suffix):
        if value not in seen:
            seen.append(value)
    return sep.join(seen)


def _strip_lead(value: str, lead: str) -> str:
    return value[len(lead):].strip() if value.lower().startswith(lead.lower()) else value


def parse_record_html(page: str) -> tuple[dict[str, dict[str, str]], dict[str, str]]:
    """Parse an ICTRP record page into ``({section: {field: text}}, raw)``, where
    ``raw`` holds the unformatted header values (ids, dates, register). Returns
    ``({}, {})`` if the page holds no record (ICTRP answers an unknown ID with an
    empty page, not an error). Contact details are left out."""
    collector = _IdTextCollector()
    collector.feed(page or "")
    v = collector.values
    main = "DataList3_ctl01_"
    if not v.get(main + "TrialIDLabel"):
        return {}, {}

    def head(name: str) -> str:
        return v.get(main + name, "")

    nested: dict[str, dict[str, str]] = {
        "Identification": {
            "Main ID": head("TrialIDLabel"),
            "Register": head("DescriptionLabel"),
            "Public title": head("Public_titleLabel"),
            "Scientific title": head("Scientific_titleLabel"),
            "Acronym": head("AcronymLabel"),
            "Secondary IDs": _joined(v, "DataList16", "SecondaryIDLabel"),
            "Primary sponsor": head("Primary_sponsorLabel"),
            "Secondary sponsors": _joined(v, "DataList20", "Secondary_SponsorLabel"),
            "Sources of monetary support": _joined(v, "DataList18", "Source_NameLabel"),
        },
        "Dates and status": {
            "Date of registration": _iso(head("Date_registrationLabel")) or head("Date_registrationLabel"),
            "Prospective registration": head("Label1"),
            "Date of first enrolment": _iso(head("Date_enrollementLabel")) or head("Date_enrollementLabel"),
            "Recruitment status": head("Recruitment_statusLabel"),
        },
        "Design": {
            "Study type": head("Study_typeLabel"),
            "Study design": head("Study_designLabel"),
            "Allocation": head("AllocationLabel"),
            "Assignment": head("AssignementLabel"),
            "Phase": head("PhaseLabel"),
            "Target sample size": head("Target_sizeLabel"),
            "Countries of recruitment": _joined(v, "DataList2", "Country_Label", ", "),
        },
        "Eligibility": {
            "Inclusion criteria": _strip_lead(v.get("DataList6_ctl01_Inclusion_criteriaLabel", ""), "Inclusion criteria:"),
            "Exclusion criteria": _strip_lead(v.get("DataList6_ctl01_Exclusion_criteriaLabel", ""), "Exclusion criteria:"),
            "Age minimum": v.get("DataList6_ctl01_Label8", ""),
            "Age maximum": v.get("DataList6_ctl01_Label11", ""),
            "Gender": v.get("DataList6_ctl01_Label12", ""),
        },
        "Conditions and interventions": {
            "Health conditions or problems studied": _joined(v, "DataList8", "Condition_FreeTextLabel"),
            "Interventions": _joined(v, "DataList10", "Intervention_FreeTextLabel", "\n\n"),
        },
        "Outcomes": {},
        "Ethics review": {
            "Status": _joined(v, "DataList5", "Label2001"),
            "Approval date": _joined(v, "DataList5", "Label2002"),
        },
    }
    for kind, prefix, frame in (("Primary", "DataList12", "Time_Frame1Label"), ("Secondary", "DataList14", "Time_Frame2Label")):
        rows = _repeated(v, prefix, "Outcome_NameLabel")
        for index, (row, text) in enumerate(rows, start=1):
            timeframe = v.get(f"{prefix}_ctl{row}_{frame}", "")
            if timeframe:
                text = f"{text} [Timepoint: {timeframe}]"
            label = f"{kind} outcome" + (f" {index}" if len(rows) > 1 else "")
            nested["Outcomes"][label] = text

    nested = {
        section: {field: text for field, text in fields.items() if text and text.strip()}
        for section, fields in nested.items()
    }
    nested = {section: fields for section, fields in nested.items() if fields}
    raw = {
        "trial_id": head("TrialIDLabel"),
        "register": head("DescriptionLabel"),
        "last_refreshed": head("Last_updatedLabel"),
        "registration_date": head("Date_registrationLabel"),
        "start_date": head("Date_enrollementLabel"),
        "prospective": head("Label1"),
        "recruitment_status": head("Recruitment_statusLabel"),
        "record_url": head("HyperLink12"),
    }
    return nested, raw


# --------------------------------------------------------------------- top level


def require_mirror_version(selector: VersionSelector, registry: str) -> None:
    """ICTRP carries one copy of a record. Refuse a request for an earlier version."""
    if selector.kind in ("auto", "latest"):
        return
    name = REGISTRY_NAMES.get(registry, registry)
    raise ValueError(
        f"{name} records are read from the WHO ICTRP mirror, which holds only the current record, "
        f"so registration version '{selector}' can't be retrieved. Use 'latest' (or leave the version "
        f"unset), or save that version's page from the {name} website and supply it as a registration file."
    )


def extract_nested_trial_with_metadata(
    trial_id: str,
    *,
    version: "VersionSelector | str | int | None" = None,
    html_fetcher: Callable[[str], str] | None = None,
) -> tuple[dict[str, dict[str, str]], dict[str, Any]]:
    """Return ``({section: {field: text}}, metadata)`` for an ANZCTR or ChiCTR
    registration, read from the WHO ICTRP mirror. Blocking (network)."""
    selector = parse_version_selector(version)
    anzctr_id = find_anzctr_id(trial_id)
    chictr_id = None if anzctr_id else find_chictr_id(trial_id)
    if not anzctr_id and not chictr_id:
        raise ValueError(
            "Unable to find an ANZCTR ID (e.g. ACTRN12620000445976) or a ChiCTR ID "
            "(e.g. ChiCTR2000029308) in the input."
        )
    registry = "anzctr" if anzctr_id else "chictr"
    canonical = anzctr_id or chictr_id or ""
    require_mirror_version(selector, registry)
    name = REGISTRY_NAMES[registry]

    page = (html_fetcher or fetch_record_html)(canonical)
    nested, raw = parse_record_html(page)
    if not nested:
        raise ValueError(
            f"The WHO ICTRP search portal has no record for {canonical}. Check the ID; if the trial "
            f"was registered recently it may not have been mirrored yet, in which case save its page "
            f"from the {name} website and supply it as a registration file."
        )
    prospective = {"yes": True, "no": False}.get(raw["prospective"].strip().lower())
    metadata: dict[str, Any] = {
        "registry": registry,
        f"{registry}_id": canonical,
        "trial_id": raw["trial_id"] or canonical,
        "record_url": raw["record_url"] or None,
        "mirror": "WHO ICTRP",
        "mirror_url": f"{RECORD_URL}?TrialID={canonical}",
        "mirror_last_refreshed": _iso(raw["last_refreshed"]) or raw["last_refreshed"] or None,
        "registration_date": _iso(raw["registration_date"]),
        "start_date": _iso(raw["start_date"]),
        "prospective": prospective,
        "trial_status": raw["recruitment_status"] or None,
        "version_selector": str(selector),
        "source": "ictrp",
        # The mirror's copy is the current record, not the one in force at
        # recruitment start; ICTRP keeps no history.
        "versioned": False,
    }
    logger.info(
        "Fetched %s registration from WHO ICTRP",
        name,
        extra={"trial_id": canonical, "last_refreshed": metadata["mirror_last_refreshed"]},
    )
    return nested, metadata
