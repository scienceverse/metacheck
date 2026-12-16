# Word (.docx): the reference list, from whichever citation manager
# wrote the document ----
#
# Tries each citation manager's field-code format in turn (Zotero,
# legacy Mendeley field codes, EndNote, Paperpile, Citavi, Mendeley Cite
# content controls),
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
.docx_refs_extract_all <- function(document, custom_xml = list(), bibliography_lines = character(0),
                                   notes = list()) {
  # citations in footnotes and endnotes count too: a reference cited only
  # in a note was left out of the reference list (3 of 270 Word preprints
  # have citation fields in notes; a note style, common with Citavi, has
  # them all there)
  docs <- c(list(document), Filter(Negate(is.null), notes))
  fields <- unlist(lapply(docs, .docx_find_fields), recursive = FALSE)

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
    items <- .paperpile_parse_citation(f$instr)
    if (!is.null(items)) {
      cite(f$begin_node, lapply(items, .paperpile_item_to_ref))
      next
    }
    references <- .citavi_parse_citation(f$instr)
    if (!is.null(references)) {
      cite(f$begin_node, lapply(references, .citavi_reference_to_ref))
      next
    }
    if (.word_native_is_citation_field(f$instr)) has_word_native_citation <- TRUE
  }

  for (d in docs) {
    for (sdt in .xml_all(d, ".//sdt")) {
      csl <- .mendeley_parse_sdt_citation(sdt)
      if (!is.null(csl)) cite(sdt, .docx_refs_from_csl_citation_items(csl, .mendeley_csl_to_ref))
    }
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

#' Which references of a typed reference list a citation manager already has
#'
#' A typed entry (`.fallback_parse_one_reference()`) is the same work as a
#' citation manager's reference when they share the DOI (or the entry's
#' text holds the reference's DOI); when their titles begin the same,
#' ignoring case, spaces and punctuation; when an entry the parser could
#' not split holds the reference's title; when the entry begins with the
#' reference's first author or title, holds its title (however short) and
#' its year (when it has one); or when the first author's family
#' name and the year are the same and the titles share at least half of
#' their words of four letters or more (or one has no title).
#' @param typed references from the fallback parser
#' @param known a citation manager's references
#' @returns one TRUE or FALSE per element of `typed`
#' @noRd
.docx_ref_known <- function(typed, known) {
  if (!length(typed)) return(logical(0))
  norm <- function(x) gsub("[^a-z0-9]", "", tolower(x %NA% ""))
  words <- function(x) unique(regmatches(tolower(x %NA% ""), gregexpr("[[:alpha:]]{4,}", tolower(x %NA% "")))[[1]])
  first_family <- function(r) {
    if (!length(r$authors)) return("")
    a <- r$authors[[1]]
    norm((a$family %||% NA_character_) %NA% (a$literal %||% NA_character_))
  }
  k_doi <- vapply(known, \(r) tolower(r$doi %NA% ""), "")
  k_title <- vapply(known, \(r) norm(r$title), "")
  k_words <- lapply(known, \(r) words(r$title))
  k_family <- vapply(known, first_family, "")
  k_year <- vapply(known, \(r) substr(r$year %NA% "", 1, 4), "")
  vapply(typed, \(t) {
    raw <- tolower(t$raw_text %||% "")
    doi <- tolower(t$doi %NA% "")
    if (nzchar(doi) && doi %in% k_doi) return(TRUE)
    if (any(nzchar(k_doi) & vapply(k_doi, \(d) nzchar(d) && grepl(d, raw, fixed = TRUE), TRUE))) return(TRUE)
    title <- norm(t$title)
    begin <- function(x) substr(x, 1, 40)
    long <- nchar(k_title) >= 15
    if (nchar(title) >= 15 && any(long & (startsWith(k_title, begin(title)) | startsWith(title, begin(k_title))))) {
      return(TRUE)
    }
    if (!nzchar(title) &&
        any(long & vapply(k_title, \(k) grepl(begin(k), norm(raw), fixed = TRUE), TRUE))) return(TRUE)
    # a short title ("OSF", "Suicide"), often of a web page the parser
    # could not split: the entry begins with the reference's author or
    # title, holds its title, and its year when it has one
    raw_n <- norm(sub("^\\s*\\[?[0-9]+[].)]?\\s*", "", raw))
    short <- nchar(k_title) >= 3 & (startsWith(raw_n, k_title) | (nchar(k_family) >= 3 & startsWith(raw_n, k_family))) &
      vapply(k_title, \(k) nzchar(k) && grepl(k, raw_n, fixed = TRUE), TRUE) &
      (!nzchar(k_year) | vapply(k_year, \(y) grepl(y, raw, fixed = TRUE), TRUE))
    if (any(short)) return(TRUE)
    family <- first_family(t)
    year <- substr(t$year %NA% "", 1, 4)
    if (!nzchar(family) || !nzchar(year)) return(FALSE)
    same <- which(k_family == family & k_year == year)
    tw <- words(t$title)
    any(vapply(same, \(i) {
      kw <- k_words[[i]]
      !length(kw) || !length(tw) || length(intersect(kw, tw)) / min(length(kw), length(tw)) >= 0.5
    }, TRUE))
  }, logical(1))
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
