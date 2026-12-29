"""Read a trial registration from a registry page the user saved themselves.

Some registries can't be read by a program (ANZCTR, ChiCTR), and most publish
earlier versions of a record only as web pages. A person can open any of those
pages in a browser and save it (as HTML, or printed to PDF); this module turns
that file into the registration text for a clinical comparison. It is the only
route to the full ANZCTR or ChiCTR record and to their historical versions.

Nothing is fetched. The version compared is whatever the saved page shows, so a
registration version can't be requested alongside a file.
"""

from __future__ import annotations

import logging
import re
from html.parser import HTMLParser
from pathlib import Path
from typing import Any

from .documents import read_file, thin_registration_threshold
from .registry_versions import VersionSelector, parse_version_selector
from .text_normalize import decode_bytes

logger = logging.getLogger(__name__)

__all__ = [
    "SUPPORTED_EXTENSIONS",
    "check_version",
    "extract_page_text",
    "read_saved_registration",
]

SUPPORTED_EXTENSIONS = (".html", ".htm", ".pdf", ".txt", ".docx")
# A saved page with less text than the shared "thin registration" threshold is
# almost certainly not the record (a blocked-page notice, a login wall, a page
# whose content loads by script). Unlike a thin preregistration, which the user
# may choose to run, this is refused: a registry record is never that short.


def check_version(version: "VersionSelector | str | int | None") -> None:
    """A saved page is one fixed version. Refuse a version request alongside it."""
    selector = parse_version_selector(version)
    if selector.kind in ("auto", "latest"):
        return
    raise ValueError(
        f"A registration version ('{selector}') can't be combined with a saved registration file: "
        "the comparison uses the version shown on the saved page. Save the page of the version you "
        "want, and leave the version unset."
    )


class _PageTextExtractor(HTMLParser):
    """Readable text of a saved web page: site chrome (navigation, menus, form
    controls, scripts) is dropped, block elements become line breaks, and the
    cells of a table row are kept on one line as ``label: value``."""

    _SKIP = {
        "script", "style", "head", "noscript", "template", "nav", "footer",
        "select", "option", "button", "svg", "iframe",
    }
    _BLOCK = {
        "p", "br", "div", "li", "ul", "ol", "tr", "table", "section", "article", "header",
        "blockquote", "pre", "h1", "h2", "h3", "h4", "h5", "h6", "dl", "dt", "dd", "hr",
    }
    _VOID = {"br", "hr", "img", "input", "meta", "link"}

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self._parts: list[str] = []
        self._skip_depth = 0
        self._cells_in_row = 0

    def handle_starttag(self, tag, attrs):
        if tag in self._SKIP:
            self._skip_depth += 1
            return
        if self._skip_depth:
            return
        if tag == "tr":
            self._cells_in_row = 0
        if tag in ("td", "th"):
            # Separate the cells of a row; a label cell usually carries its own colon.
            if self._cells_in_row:
                self._parts.append(" \t ")
            self._cells_in_row += 1
        elif tag in self._BLOCK:
            self._parts.append("\n")

    def handle_startendtag(self, tag, attrs):
        if not self._skip_depth and tag in self._BLOCK:
            self._parts.append("\n")

    def handle_endtag(self, tag):
        if tag in self._SKIP:
            if self._skip_depth:
                self._skip_depth -= 1
            return
        if not self._skip_depth and tag in self._BLOCK and tag not in self._VOID:
            self._parts.append("\n")

    def handle_data(self, data):
        if not self._skip_depth:
            # Line breaks in the markup are layout, not content; structure comes
            # from the block elements.
            self._parts.append(re.sub(r"\s+", " ", data))

    def text(self) -> str:
        raw = "".join(self._parts).replace(" ", " ")
        lines = []
        for line in raw.split("\n"):
            cells = [re.sub(r"\s+", " ", cell).strip() for cell in line.split("\t")]
            cells = [cell for cell in cells if cell]
            if not cells:
                lines.append("")
            elif len(cells) == 1:
                lines.append(cells[0])
            else:
                label = cells[0] if cells[0].endswith((":", "：")) else cells[0] + ":"
                lines.append(f"{label} " + " | ".join(cells[1:]))
        text = "\n".join(lines)
        return re.sub(r"\n{3,}", "\n\n", text).strip()


def extract_page_text(markup: str) -> str:
    """Readable text of a saved registry page (see ``_PageTextExtractor``)."""
    extractor = _PageTextExtractor()
    extractor.feed(markup or "")
    extractor.close()
    return extractor.text()


def _squash(text: str) -> str:
    return re.sub(r"[\s\-‐-―]+", "", text or "").upper()


def read_saved_registration(
    file_path: str,
    file_ext: str | None = None,
    *,
    registration_id: str | None = None,
    version: "VersionSelector | str | int | None" = None,
) -> tuple[str, dict[str, Any]]:
    """Return ``(text, metadata)`` for a saved registry page.

    ``registration_id`` (optional) names the trial; it must appear on the page,
    which catches the wrong file being supplied. With no id, the registry and id
    are read from the page itself where one can be recognised."""
    from . import registries  # local: registries imports this module's siblings

    check_version(version)
    path = Path(file_path)
    ext = (file_ext or path.suffix).lower()
    if ext not in SUPPORTED_EXTENSIONS:
        raise ValueError(
            f"Unsupported registration file type '{ext}'. Save the registry page as HTML "
            "(or print it to PDF) and supply that file."
        )
    if not path.is_file():
        raise ValueError(f"Registration file not found: {file_path}")
    if ext in (".html", ".htm"):
        text = extract_page_text(decode_bytes(path.read_bytes()))
    else:
        text = read_file(str(path), ext)
    text = (text or "").strip()
    if len(text) < thin_registration_threshold():
        raise ValueError(
            "The saved registration file contains almost no text, so it is probably not the registry "
            "record (for example a blocked-page notice, or a page saved before its content loaded). "
            "Open the record in a browser, wait for it to load, then save the page as HTML or print it to PDF."
        )

    detected = registries.detect_registry(registration_id) if (registration_id or "").strip() else None
    if (registration_id or "").strip() and detected is None:
        raise ValueError(
            "Unable to find a supported trial registration identifier in the input. "
            + registries.SUPPORTED_IDS_HINT
        )
    if detected is not None:
        registry, canonical_id = detected
        # A EudraCT id may carry a country suffix that the page won't show next to it.
        needle = canonical_id.split("/")[0]
        if _squash(needle) not in _squash(text):
            raise ValueError(
                f"The saved registration file doesn't mention {needle}. Check that it is the saved "
                "page of that trial's registry record."
            )
    else:
        found = registries.find_first_registry(text)
        registry, canonical_id = found if found else ("", "")

    metadata: dict[str, Any] = {
        "registry": registry or None,
        "registration_id": canonical_id or None,
        "saved_file": re.sub(r"^[0-9a-f-]{36}_registration_", "", path.name),
        "version_selector": "auto",
        "source": "saved_page",
        # The page is a fixed version chosen by whoever saved it.
        "versioned": True,
    }
    if registry:
        metadata[registries.ID_KEYS[registry]] = canonical_id
    logger.info(
        "Read saved registration page",
        extra={"registry": registry, "registration_id": canonical_id, "chars": len(text)},
    )
    return text, metadata
