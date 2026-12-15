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
#' fpage-lpage. https://doi.org/...`, where everything after the title
#' may be missing (a software reference is a title and a link), the page
#' range may use a hyphen or a dash, and the source may hold commas
#' ("Cognitive, Affective, & Behavioral Neuroscience"); the link at the
#' end is a DOI (`doi`) or another web address (`url`) (#766). Keeps only
#' the raw text when the pattern does not match, rather than guessing at
#' fields it can't support.
#' @param line a reference entry, as rendered text
#' @noRd
.fallback_parse_one_reference <- function(line) {
  line <- trimws(line)
  doi <- .fallback_extract_doi(line)
  # the link at the end is read first, then the pattern applies to the text
  # before it (a link's own full stops are not the end of a field)
  link <- .docx_regmatches_first(line, "(?:^|\\s)(?<link>(?:https?://|doi:\\s*)\\S+?)[.,;]*\\s*$")
  rest <- line
  url <- NA_character_
  if (!is.null(link)) {
    rest <- trimws(sub("(?:^|\\s)(?:https?://|doi:\\s*)\\S+?[.,;]*\\s*$", "", line, perl = TRUE))
    if (is.na(doi)) url <- link[["link"]]
  }
  dash <- "[-\u2010\u2011\u2012\u2013\u2014]"
  m <- .docx_regmatches_first(rest, paste0(
    "^(?<authors>.+?)\\((?<year>\\d{4}[a-z]?)\\)\\.\\s*",
    "(?<title>.+?)",
    # the source: up to the volume or the end; a comma inside it is not
    # followed by a number
    "(?:\\.\\s*(?<source>[^,]+?(?:,(?!\\s*\\d)[^,]+?)*))?",
    "(?:,\\s*(?<volume>\\d+)(?:\\((?<issue>[^)]+)\\))?)?",
    "(?:,\\s*(?<fpage>\\d+)(?:", dash, "(?<lpage>\\d+))?)?\\.?\\s*$"
  ))
  if (is.null(m)) {
    return(list(authors = list(), title = NA_character_, source = NA_character_, year = NA_character_,
                volume = NA_character_, issue = NA_character_, fpage = NA_character_, lpage = NA_character_,
                doi = doi, url = url, publication_type = NA_character_,
                low_confidence = TRUE, raw_text = line))
  }
  title <- trimws(m[["title"]])
  source <- trimws(m[["source"]])
  # A title that ends in a question or exclamation mark has no full stop
  # after it (APA), so the journal follows it directly and the pattern above
  # read both as the title (#858). When no source was found and the reference
  # has a volume or a first page (an article), the title ends at its last "?"
  # or "!" that more text follows. Measured on 3,406 references with "?" or
  # "!" in Psychological Science, Meta-Psychology and JDM: 1,289 changed,
  # 1,234 of them to the right title (none was right before); without the
  # volume or page condition many more were split wrongly.
  if ((is.na(source) || !nzchar(source)) && !is.na(title) &&
      (!is.na(m[["volume"]]) || !is.na(m[["fpage"]]))) {
    q <- regexpr("[?!][\"'\u201d]?\\s+(?=\\S)(?!.*[?!][\"'\u201d]?\\s+\\S)", title, perl = TRUE)
    if (q > 0) {
      cut <- q + attr(q, "match.length") - 1L
      source <- trimws(substr(title, cut + 1L, nchar(title)))
      title <- trimws(substr(title, 1L, cut))
    }
  }
  list(
    authors = .fallback_split_authors(m[["authors"]]), title = title,
    source = source, year = m[["year"]], volume = m[["volume"]], issue = m[["issue"]],
    fpage = m[["fpage"]], lpage = m[["lpage"]], doi = doi, url = url,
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
  # "Family, G., Family2, H." before the "&": one author per pair (#766)
  one <- function(family, given) list(family = family, given = given, literal = NA_character_)
  unlist(lapply(parts, \(p) {
    bits <- strsplit(trimws(p), ",\\s*")[[1]]
    if (length(bits) < 2) return(list(one(bits[1] %||% NA_character_, NA_character_)))
    pairs <- seq(1, length(bits) - 1L, by = 2)
    c(lapply(pairs, \(i) one(bits[i], bits[i + 1L])),
      if (length(bits) %% 2 == 1) list(one(bits[length(bits)], NA_character_)))
  }), recursive = FALSE)
}
