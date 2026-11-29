# Word (.docx): references parsed from rendered bibliography text ----
#
# Used when no recognised citation-manager field codes are found (a
# manually typed reference list, or a document with none of the above).
# Lower-confidence than field-code extraction: a reference this parses
# keeps `low_confidence = TRUE` and its `raw_text`.

#' Parse a reference list from rendered bibliography lines
#' @param lines character vector, one rendered reference per element
#' @returns a list of reference lists, `.zotero_csl_to_ref()`'s shape
#' @noRd
.fallback_parse_reference_list <- function(lines) lapply(lines, .fallback_parse_one_reference)

#' Parse one rendered reference line
#'
#' Recognises `Family, G. (Year). Title. Source, Volume(Issue),
#' fpage-lpage.`; keeps only the raw text when the pattern does not
#' match, rather than guessing at fields it can't support.
#' @param line a reference entry, as rendered text
#' @noRd
.fallback_parse_one_reference <- function(line) {
  line <- trimws(line)
  doi <- .fallback_extract_doi(line)
  m <- .docx_regmatches_first(line, paste0(
    "^(?<authors>.+?)\\((?<year>\\d{4}[a-z]?)\\)\\.\\s*",
    "(?<title>.+?)\\.\\s*",
    "(?<source>[^,]+)",
    "(?:,\\s*(?<volume>\\d+)(?:\\((?<issue>[^)]+)\\))?)?",
    "(?:,\\s*(?<fpage>\\d+)-(?<lpage>\\d+))?\\.?\\s*$"
  ))
  if (is.null(m)) {
    return(list(authors = list(), title = NA_character_, source = NA_character_, year = NA_character_,
                volume = NA_character_, issue = NA_character_, fpage = NA_character_, lpage = NA_character_,
                doi = doi, url = NA_character_, publication_type = NA_character_,
                low_confidence = TRUE, raw_text = line))
  }
  list(
    authors = .fallback_split_authors(m[["authors"]]), title = trimws(m[["title"]]),
    source = trimws(m[["source"]]), year = m[["year"]], volume = m[["volume"]], issue = m[["issue"]],
    fpage = m[["fpage"]], lpage = m[["lpage"]], doi = doi, url = NA_character_,
    publication_type = NA_character_, low_confidence = TRUE, raw_text = line
  )
}

#' A DOI from rendered reference text (a bare id or a doi.org URL)
#' @noRd
.fallback_extract_doi <- function(line) {
  m <- .docx_regmatches_first(line, "(?:https?://(?:dx\\.)?doi\\.org/|doi:\\s*)(?<doi>10\\.\\S+?)\\.?\\s*$")
  if (is.null(m)) NA_character_ else sub("[.,;]+$", "", m[["doi"]])
}

#' Split a rendered author-list string ("Family, G. N., & Family2, A.")
#' into family/given parts; a heuristic over free text
#' @noRd
.fallback_split_authors <- function(text) {
  text <- trimws(sub("\\s*,?\\s*$", "", text))
  parts <- strsplit(text, ",\\s*&\\s*|\\s*&\\s*|;\\s*")[[1]]
  lapply(parts, \(p) {
    bits <- strsplit(trimws(p), ",\\s*")[[1]]
    list(family = bits[1] %||% NA_character_, given = if (length(bits) > 1) bits[2] else NA_character_,
         literal = NA_character_)
  })
}
