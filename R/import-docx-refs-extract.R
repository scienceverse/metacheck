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
#' @returns a list of references, `.zotero_csl_to_ref()`'s shape
#' @noRd
.docx_refs_extract_all <- function(document, custom_xml = list(), bibliography_lines = character(0)) {
  fields <- .docx_find_fields(document)
  sdt_nodes <- xml2::xml_find_all(document, ".//sdt")

  refs <- list()
  has_word_native_citation <- FALSE

  for (f in fields) {
    csl <- .zotero_parse_citation(f$instr)
    if (!is.null(csl)) {
      refs <- c(refs, .docx_refs_from_csl_citation_items(csl, .zotero_csl_to_ref))
      next
    }
    csl <- .mendeley_parse_legacy_citation(f$instr)
    if (!is.null(csl)) {
      refs <- c(refs, .docx_refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
      next
    }
    endnote_xml <- .endnote_parse_citation(f$instr, f$begin_node)
    if (!is.null(endnote_xml)) {
      refs <- c(refs, lapply(xml2::xml_find_all(endnote_xml, ".//Cite/record"), .endnote_record_to_ref))
      next
    }
    if (.word_native_is_citation_field(f$instr)) has_word_native_citation <- TRUE
  }

  for (sdt in sdt_nodes) {
    csl <- .mendeley_parse_sdt_citation(sdt)
    if (!is.null(csl)) refs <- c(refs, .docx_refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
  }

  if (has_word_native_citation) refs <- c(refs, .word_native_extract_refs(custom_xml))

  refs <- .docx_refs_deduplicate(refs)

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
#' @noRd
.docx_refs_deduplicate <- function(refs) {
  if (length(refs) == 0) return(refs)
  keys <- vapply(refs, \(r) {
    if (!is.na(r$doi) && nzchar(r$doi)) {
      paste0("doi:", tolower(r$doi))
    } else {
      paste0("ty:", tolower(trimws(r$title %||% "")), "|", r$year %||% "")
    }
  }, character(1))
  refs[!duplicated(keys)]
}
