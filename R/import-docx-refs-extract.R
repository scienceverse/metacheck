# Word (.docx): the reference list, from whichever citation manager
# wrote the document ----
#
# Tries each citation manager's field-code format in turn (Zotero,
# legacy Mendeley field codes, Mendeley Cite content controls, EndNote),
# then Word's own native bibliography feature; falls back to the
# rendered bibliography's plain text when none is found.

#' Extract every reference a .docx document declares
#'
#' @param document the document.xml document (prefixes removed)
#' @param custom_xml a named list of xml2 documents, for Word's native
#'   bibliography feature (see `.word_native_extract_refs()`)
#' @param bibliography_lines rendered bibliography lines, for the
#'   fallback parser when no citation-manager data is found
#' @returns a list of references, `.zotero_csl_to_ref()`'s shape. Each
#'   citation field in `document` (its begin marker, or Mendeley Cite's
#'   `sdt` node) is given an attribute `mc-rids` naming the references it
#'   cites as `.docx_to_bibr12()` numbers them (`"r1 r3"`), for
#'   `.word_inline()` to write the cross-reference (#767)
#' @noRd
.docx_refs_extract_all <- function(document, custom_xml = list(), bibliography_lines = character(0)) {
  fields <- .docx_find_fields(document)
  sdt_nodes <- .xml_all(document, ".//sdt")

  # one entry per citation: the node that marks it, and its references
  cites <- list()
  cite <- function(node, refs) cites[[length(cites) + 1L]] <<- list(node = node, refs = refs)
  has_word_native_citation <- FALSE

  for (f in fields) {
    csl <- .zotero_parse_citation(f$instr)
    if (!is.null(csl)) {
      cite(f$begin_node, .docx_refs_from_csl_citation_items(csl, .zotero_csl_to_ref))
      next
    }
    csl <- .mendeley_parse_legacy_citation(f$instr)
    if (!is.null(csl)) {
      cite(f$begin_node, .docx_refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
      next
    }
    endnote_xml <- .endnote_parse_citation(f$instr, f$begin_node)
    if (!is.null(endnote_xml)) {
      cite(f$begin_node, lapply(.xml_all(endnote_xml, ".//Cite/record"), .endnote_record_to_ref))
      next
    }
    if (.word_native_is_citation_field(f$instr)) has_word_native_citation <- TRUE
  }

  for (sdt in sdt_nodes) {
    csl <- .mendeley_parse_sdt_citation(sdt)
    if (!is.null(csl)) cite(sdt, .docx_refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
  }

  refs <- unlist(lapply(cites, `[[`, "refs"), recursive = FALSE) %||% list()
  if (has_word_native_citation) refs <- c(refs, .word_native_extract_refs(custom_xml))

  keys <- .docx_ref_keys(refs)
  refs <- refs[!duplicated(keys)]
  keys <- unique(keys)

  # which of the kept references each citation cites (#767)
  for (ct in cites) {
    rid <- unique(match(.docx_ref_keys(ct$refs), keys))
    rid <- rid[!is.na(rid)]
    if (length(rid) && !is.null(ct$node) && !inherits(ct$node, "xml_missing")) {
      xml2::xml_set_attr(ct$node, "mc-rids", paste0("r", rid, collapse = " "))
    }
  }

  if (length(refs) == 0 && length(bibliography_lines) > 0) {
    refs <- .fallback_parse_reference_list(bibliography_lines)
  }
  refs
}

#' A CSL citation field's citationItems as reference list(s)
#' @param csl parsed CSL-JSON citation object (has `citationItems`)
#' @param converter `.zotero_csl_to_ref()` or `.mendeley_csl_to_ref()`
#' @noRd
.docx_refs_from_csl_citation_items <- function(csl, converter) {
  items <- csl[["citationItems"]]
  if (is.null(items)) return(list())
  lapply(items, \(item) converter(item[["itemData"]]))
}

#' Remove duplicate references (the same work cited more than once):
#' extracted once per in-text citation, so most references repeat.
#' Deduplicates on DOI when present, else on normalised title + year.
#' A reference without a DOI and without a title is the same as another
#' only when everything read of it is the same (two different works
#' without a title are not one work).
#' @noRd
.docx_refs_deduplicate <- function(refs) {
  if (length(refs) == 0) return(refs)
  refs[!duplicated(.docx_ref_keys(refs))]
}

#' The key that tells one work from another, for each reference (see
#' `.docx_refs_deduplicate()`)
#' @noRd
.docx_ref_keys <- function(refs) {
  vapply(refs, \(r) {
    doi <- r$doi %NA% ""
    title <- tolower(trimws(r$title %NA% ""))
    if (nzchar(doi)) {
      paste0("doi:", tolower(doi))
    } else if (nzchar(title)) {
      paste0("ty:", title, "|", r$year %NA% "")
    } else {
      paste0("all:", paste(unlist(r), collapse = "|"))
    }
  }, character(1))
}
