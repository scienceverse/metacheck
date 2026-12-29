"""Which version of a trial registration to compare against.

One selector grammar is shared by every registry source (CLI
``--registration-version``, API form field ``registration_version``):

* ``auto``        the version in force when recruitment started (the default,
                  and the only behaviour before this option existed);
* ``latest``      the record as it stands today;
* ``first``       the record as first registered;
* ``YYYY-MM-DD``  the version in force on that date;
* ``N``           version number N, counted from 1 as the registry's own
                  website counts them.

What a registry can honour depends on what history it keeps:

* ClinicalTrials.gov keeps every version: all selectors work.
* ISRCTN keeps dated change notes but no numbered versions: ``auto``,
  ``latest``, ``first`` and a date work (reconstructed field by field).
* EudraCT (EU Clinical Trials Register) and CTIS publish only the current
  record: ``auto`` and ``latest`` return it, and anything that asks for an
  earlier version is refused rather than silently answered with today's text.
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from datetime import date

__all__ = ["VersionSelector", "AUTO", "parse_version_selector", "require_current_only"]

_KINDS = ("auto", "latest", "first", "number", "date")
_ALIASES = {
    "": "auto",
    "auto": "auto",
    "default": "auto",
    "start": "auto",
    "latest": "latest",
    "current": "latest",
    "last": "latest",
    "first": "first",
    "original": "first",
    "initial": "first",
}
_NUMBER_RE = re.compile(r"^v?(\d{1,5})$", re.IGNORECASE)
_DATE_RE = re.compile(r"^(\d{4})-(\d{1,2})-(\d{1,2})$")


@dataclass(frozen=True)
class VersionSelector:
    kind: str = "auto"
    number: int | None = None  # 1-based, as shown on the registry website
    on: date | None = None

    def __post_init__(self) -> None:
        if self.kind not in _KINDS:
            raise ValueError(f"Unknown version selector kind: {self.kind}")

    @property
    def is_auto(self) -> bool:
        return self.kind == "auto"

    def __str__(self) -> str:
        if self.kind == "number":
            return str(self.number)
        if self.kind == "date":
            return self.on.isoformat() if self.on else "date"
        return self.kind


AUTO = VersionSelector()

_HELP = "use auto, latest, first, a version number (1 = first), or a date as YYYY-MM-DD"


def parse_version_selector(value: "str | int | VersionSelector | None") -> VersionSelector:
    """Parse a user-supplied selector; ``None``/empty means ``auto``.
    Raises ValueError with a message fit to show the user."""
    if isinstance(value, VersionSelector):
        return value
    if value is None:
        return AUTO
    text = str(value).strip().lower()
    if text in _ALIASES:
        return VersionSelector(_ALIASES[text])
    number = _NUMBER_RE.match(text)
    if number:
        n = int(number.group(1))
        if n < 1:
            raise ValueError("Registration versions are numbered from 1.")
        return VersionSelector("number", number=n)
    dated = _DATE_RE.match(text)
    if dated:
        try:
            return VersionSelector("date", on=date(*(int(g) for g in dated.groups())))
        except ValueError as exc:
            raise ValueError(f"'{value}' is not a valid date.") from exc
    raise ValueError(f"Unrecognised registration version '{value}': {_HELP}.")


def require_current_only(selector: VersionSelector, registry_name: str) -> None:
    """For registries that publish only the current record: accept ``auto`` and
    ``latest``, refuse a request for any earlier version."""
    if selector.kind in ("auto", "latest"):
        return
    raise ValueError(
        f"{registry_name} publishes only the current version of a record, so registration "
        f"version '{selector}' can't be retrieved. Use 'latest' (or leave the version unset)."
    )
