# Word (.docx): the body, beyond what .word_blocks() already reads ----
#
# .word_blocks()/.word_inline() (R/import-office.R) already turn a Word
# body into blocks: heading levels (by style name, in many languages, and
# by outline level), paragraphs, lists, tables (merged cells repeated,
# see `.docx_table_grid()` below) and inline formatting (bold/italic/sup/sub/hyperlinks,
# tracked changes already resolved as accept-all since a deletion's text
# is in a <del> this walk never visits). What is still missing for a real
# .docx, read here: Zotero/Mendeley/EndNote/Word's rendered bibliography
# excluded from body text (it is read structurally instead, see
# R/import-docx-refs.R), figures, and endnotes.

#' Does this paragraph start a rendered bibliography field?
#'
#' Zotero (`ADDIN ZOTERO_BIBL ... CSL_BIBLIOGRAPHY`), Mendeley (`ADDIN
#' Mendeley Bibliography ... CSL_BIBLIOGRAPHY`), EndNote (`ADDIN
#' EN.REFLIST`), Paperpile (`ADDIN paperpile_bibliography`), Citavi
#' (`ADDIN CITAVI.BIBLIOGRAPHY`) and Word's own feature (`BIBLIOGRAPHY`) each render their
#' bibliography starting from one field in the first reference's
#' paragraph; every later reference is its own plain paragraph with no
#' field marker of its own, so a bibliography is recognised by this one
#' marker paragraph and the paragraphs after it up to where the field
#' closes (see `.docx_bibliography_rows()`), not by matching every
#' paragraph that looks like a reference.
#'
#' @param p a w:p node (prefixes removed)
#' @returns TRUE if `p` carries a bibliography field's instruction text
#' @noRd
.docx_starts_bibliography <- function(p) {
  instr <- paste(xml2::xml_text(.xml_all(p, ".//instrText")), collapse = "")
  if (!nzchar(instr)) return(FALSE)
  grepl("ADDIN\\s+ZOTERO_BIBL", instr) ||
    grepl("ADDIN\\s+(Mendeley\\s+)?Bibliography", instr, ignore.case = TRUE) ||
    grepl("ADDIN\\s+EN\\.REFLIST", instr) ||
    grepl("ADDIN\\s+paperpile_bibliography", instr) ||
    grepl("ADDIN\\s+CITAVI\\.?\\s?BIBLIOGRAPHY", instr, ignore.case = TRUE) ||
    grepl("^\\s*BIBLIOGRAPHY\\b", instr)
}

#' Which top-level paragraphs make up the rendered bibliography?
#'
#' The bibliography is one Word field: it opens (`fldChar` "begin") in
#' the paragraph that carries its instruction text (see
#' `.docx_starts_bibliography()`) and closes (`fldChar` "end") in the
#' paragraph of the last reference. The paragraphs from the first to the
#' last of these are the bibliography; what follows (an appendix, notes)
#' is body text. A field inside the bibliography (a web address) opens
#' and closes within it, so the bibliography ends where as many fields
#' have closed as were opened. When the paragraph that starts the
#' bibliography opens no field at all, or the field never closes, where
#' the bibliography ends is unknown, and it is taken to run to the end of
#' the document.
#'
#' @param ps the body's top-level p nodes (prefixes removed)
#' @returns the positions in `ps` of the bibliography's paragraphs
#'   (`integer(0)` when there is none)
#' @noRd
.docx_bibliography_rows <- function(ps) {
  starts <- vapply(ps, .docx_starts_bibliography, logical(1))
  if (!any(starts)) return(integer(0))
  from <- which(starts)[1]
  depth <- 0L
  opened <- FALSE
  for (i in from:length(ps)) {
    type <- xml2::xml_attr(.xml_all(ps[[i]], ".//fldChar"), "w-fldCharType")
    opened <- opened || any(type %in% "begin")
    depth <- depth + sum(type %in% "begin") - sum(type %in% "end")
    if (opened && depth <= 0L) return(from:i)
  }
  from:length(ps)
}

#' Remove a document body's rendered bibliography paragraphs
#'
#' Removes the top-level paragraphs of a rendered bibliography (see
#' `.docx_bibliography_rows()`) from a working copy of `body`, so
#' `.word_blocks()` does not also keep the bibliography as flattened body
#' prose when a citation manager's structured data already provides it
#' (see R/import-docx-refs.R).
#'
#' @param body a body node (prefixes removed); modified in place via a
#'   copy, the original is untouched
#' @returns the body, with the bibliography removed
#' @noRd
.docx_strip_bibliography <- function(body) {
  body <- xml2::xml_new_root(body, .copy = TRUE) # a fresh, standalone copy
  ps <- .xml_all(body, "./p")
  for (p in ps[.docx_bibliography_rows(ps)]) xml2::xml_remove(p)
  body
}

#' Expand a table's merged cells into a rectangular grid
#'
#' `w:gridSpan` (a column merge) repeats a cell's text into every column
#' position it visually spans; `w:vMerge` (a row merge) repeats the text
#' of the cell above it; `w:gridBefore`/`w:gridAfter` (on the row, not a
#' cell: a row with no cell in the first/last N grid columns, e.g. a
#' ragged-left table of varying row widths) are empty columns, so a row's
#' cells line up under the right columns instead of sliding left.
#' `.word_blocks()` reads every table of the body through this function;
#' a table inside a cell is part of that cell's text.
#'
#' @param tbl_node a tbl node (prefixes removed)
#' @param links named vector: relationship id -> address (for inline
#'   markup inside a cell)
#' @returns a list of character vectors, one per row, all the same length
#' @noRd
.docx_table_grid <- function(tbl_node, links) {
  row_nodes <- .xml_all(tbl_node, "./tr")
  int_attr <- function(node, xpath) {
    n <- .xml_first(node, xpath)
    if (inherits(n, "xml_missing")) 0L else suppressWarnings(as.integer(xml2::xml_attr(n, "w-val"))) %NA% 0L
  }
  rows <- lapply(row_nodes, \(tr) {
    before <- int_attr(tr, "./trPr/gridBefore")
    after <- int_attr(tr, "./trPr/gridAfter")
    cells <- rep(list(list(text = "", continues = FALSE)), max(before, 0L))
    for (tc in .xml_all(tr, "./tc")) {
      text <- .tei_squish(paste(vapply(.xml_all(tc, ".//p"), \(p) .word_inline(p, links), ""), collapse = " "))
      span_node <- .xml_first(tc, ".//gridSpan")
      span <- if (inherits(span_node, "xml_missing")) 1L else suppressWarnings(as.integer(xml2::xml_attr(span_node, "w-val"))) %NA% 1L
      vmerge_node <- .xml_first(tc, ".//vMerge")
      continues <- !inherits(vmerge_node, "xml_missing") &&
        (is.na(xml2::xml_attr(vmerge_node, "w-val")) || identical(xml2::xml_attr(vmerge_node, "w-val"), "continue"))
      cells <- c(cells, rep(list(list(text = text, continues = continues)), max(span, 1L)))
    }
    c(cells, rep(list(list(text = "", continues = FALSE)), max(after, 0L)))
  })
  # a vMerge continuation cell repeats the cell above it in the same column
  for (r in seq_along(rows)) {
    for (c in seq_along(rows[[r]])) {
      if (isTRUE(rows[[r]][[c]]$continues) && r > 1 && c <= length(rows[[r - 1L]])) {
        rows[[r]][[c]]$text <- rows[[r - 1L]][[c]]$text
      }
    }
  }
  lapply(rows, \(row) vapply(row, `[[`, "", "text"))
}

#' Does this paragraph carry Word's "Caption" style?
#' @param p a w:p node (prefixes removed)
#' @param caption_style_id the style id resolving to "Caption", or NA
#' @noRd
.docx_is_caption <- function(p, caption_style_id) {
  if (is.na(caption_style_id) || !nzchar(caption_style_id)) return(FALSE)
  sid <- xml2::xml_attr(.xml_first(p, "./pPr/pStyle"), "w-val")
  !is.na(sid) && identical(sid, caption_style_id)
}

#' The style id whose english name matches, resolved via styles.xml
#'
#' A style's id is per-template and can be localised; its `<name val=...>`
#' stays in English regardless of locale (the same problem `.word_blocks()`
#' solves for headings by reading the style's resolved name instead of its
#' id).
#' @param styles_xml the styles.xml document (prefixes removed), or NULL
#' @param name the style's English name (e.g. "Caption")
#' @noRd
.docx_style_id_for_name <- function(styles_xml, name) {
  if (is.null(styles_xml)) return(NA_character_)
  for (n in .xml_all(styles_xml, ".//style/name")) {
    if (identical(tolower(xml2::xml_attr(n, "w-val") %NA% ""), tolower(name))) {
      return(xml2::xml_attr(xml2::xml_parent(n), "w-styleId"))
    }
  }
  NA_character_
}

#' Build blocks for a real .docx document body
#'
#' Reuses `.word_blocks()`/`.word_inline()` (R/import-office.R) for
#' headings, paragraphs, lists, tables and inline markup; adds figure
#' captions, which `.word_blocks()` does not read.
#'
#' @param body the body node (prefixes removed), with any rendered
#'   bibliography already stripped (see `.docx_strip_bibliography()`)
#' @param styles,outline,traits see `.word_blocks()`
#' @param links named vector: relationship id -> address
#' @param caption_style_id the style id for "Caption", or NA
#' @returns a list of blocks (see R/import-xml-blocks.R)
#' @noRd
.docx_body_blocks <- function(body, styles, outline, links, caption_style_id, traits = NULL) {
  blocks <- .word_hand_headings(.word_blocks(body, styles, outline, links, traits))

  # figures: a paragraph with a drawing's image, captioned by the next
  # paragraph when it is styled "Caption" (a table's caption is the
  # paragraph above it; a figure's is the paragraph below, Word's own
  # convention for each)
  ps <- .xml_all(body, "./p")
  fig_blocks <- list()
  for (i in seq_along(ps)) {
    p <- ps[[i]]
    # a modern drawing's blip, or (an older document, or an embedded object's
    # preview) VML's imagedata
    has_image <- length(.xml_all(p, ".//*[local-name()='blip' or local-name()='imagedata']")) > 0
    if (!has_image) next
    caption <- ""
    if (i < length(ps) && .docx_is_caption(ps[[i + 1L]], caption_style_id)) {
      caption <- .tei_squish(.word_inline(ps[[i + 1L]], links))
    }
    fig_blocks[[length(fig_blocks) + 1L]] <- .blk_fig(caption)
  }
  c(blocks, fig_blocks)
}

#' The blocks of a reference list typed under a "References" heading
#'
#' A Word file whose references no citation manager wrote (typed by hand,
#' or rendered by Quarto with a CSL style) has no bibliography field (see
#' `.docx_bibliography_rows()`): its reference list is the paragraphs and
#' list items under the heading `.blk_heading_kind()` knows as the
#' references, up to the next heading of the same or a higher level.
#' `.docx_to_bibr12()` reads them with the fallback parser (#766), so they
#' are parsed into fields, as a citation manager's references are, instead
#' of kept as plain text.
#'
#' @param blocks the body's blocks (see `.word_blocks()`)
#' @returns the positions in `blocks` of the entries (`integer(0)` when
#'   there is no such heading, or nothing stands under it)
#' @noRd
.docx_reference_blocks <- function(blocks) {
  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    if (!identical(b$type, "h") || !identical(.blk_heading_kind(b$text), "references")) next
    at <- integer(0)
    j <- i + 1L
    while (j <= length(blocks)) {
      bj <- blocks[[j]]
      if (identical(bj$type, "h") && bj$level <= b$level) break
      if (bj$type %in% c("p", "list")) at <- c(at, j)
      j <- j + 1L
    }
    # the list ends at its last entry that looks like a reference: figure
    # captions or the authors' statements after it are not references
    # (`.blk_reference_list_end()`); with no such entry, all is kept as before
    end <- .blk_reference_list_end(lapply(blocks[at], \(b) if (b$type == "list") unlist(b$items) else b$text))
    if (end > 0L) at <- at[seq_len(end)]
    return(at)
  }
  integer(0)
}
