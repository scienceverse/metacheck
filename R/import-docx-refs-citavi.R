# Word (.docx): references from Citavi ----
#
# Citavi (6 and later) writes each citation as a content control tagged
# `CitaviPlaceholder#<id>` around a field `ADDIN CitaviPlaceholder{...}`:
# between the braces, base64-encoded JSON in Citavi's own structure. Its
# `Entries` are the cited references; each entry's `Reference` holds
# `Authors` (`LastName`, `FirstName`, `MiddleName`), `Title`, `Year` (or
# `YearResolved`), `Doi`, `Periodical$Name`, `Volume`, `Number`,
# `PageRange` (a string ending in `<os>first-last</os>`; the entry's own
# `PageRange` is the page cited, not the reference's), `ReferenceType`,
# and for a chapter a `ParentReference` (the book). The JSON keeps each
# object once: a later copy is `{"$ref": "<$id>"}`, resolved here. Its
# bibliography is the field `ADDIN CITAVI.BIBLIOGRAPHY`. An older form,
# `ADDIN CITAVI.PLACEHOLDER <id> <data>`, is not read: no example was
# found. Sources: a Citavi document in pandoc's tests
# (test/docx/sdt_in_footnote.docx), pandoc issue #7841, and the readers
# of BiblioJSON (src/import/docx-citations.ts) and transpect's docx2hub.

#' Parse a Citavi citation field
#' @param instr concatenated field instruction text
#' @returns a list of Citavi `Reference` objects, or NULL
#' @noRd
.citavi_parse_citation <- function(instr) {
  if (!grepl("ADDIN\\s+CitaviPlaceholder\\{", instr)) return(NULL)
  b64 <- sub("^.*?ADDIN\\s+CitaviPlaceholder\\{([^}]*)\\}.*$", "\\1", instr, perl = TRUE)
  json <- tryCatch(rawToChar(base64enc::base64decode(gsub("\\s", "", b64))), error = \(e) NA_character_)
  if (is.na(json)) return(NULL)
  Encoding(json) <- "UTF-8"
  x <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = \(e) NULL)
  if (!is.list(x) || !length(x[["Entries"]])) return(NULL)
  x <- .citavi_resolve_refs(x)
  refs <- lapply(x[["Entries"]], \(e) e[["Reference"]])
  refs <- refs[vapply(refs, is.list, logical(1))]
  if (length(refs)) refs else NULL
}

#' Put each `{"$ref": id}` of Citavi's JSON back as the object it names
#' @param x the parsed JSON
#' @returns `x`, with every `$ref` replaced by the object with that `$id`
#' @noRd
.citavi_resolve_refs <- function(x) {
  seen <- new.env(parent = emptyenv())
  collect <- function(o) {
    if (!is.list(o)) return(invisible())
    id <- o[["$id"]]
    if (is.character(id) && length(id) == 1) assign(id, o, envir = seen)
    for (ch in o) collect(ch)
  }
  collect(x)
  resolve <- function(o, depth = 0L) {
    if (!is.list(o) || depth > 20L) return(o)
    ref <- o[["$ref"]]
    if (is.character(ref) && length(ref) == 1 && exists(ref, envir = seen, inherits = FALSE)) {
      return(get(ref, envir = seen))
    }
    nm <- names(o)
    o <- lapply(o, resolve, depth = depth + 1L)
    names(o) <- nm
    o
  }
  resolve(x)
}

#' One Citavi `Reference` as a reference list
#' @param r a Citavi `Reference` object
#' @returns a list in the same shape `.zotero_csl_to_ref()` returns
#' @noRd
.citavi_reference_to_ref <- function(r) {
  s <- function(x) {
    if (is.null(x) || !length(x) || is.list(x)) return(NA_character_)
    x <- trimws(as.character(x[[1]]))
    if (nzchar(x)) x else NA_character_
  }
  parent <- r[["ParentReference"]]
  if (!is.list(parent)) parent <- list()
  person <- function(a) {
    given <- trimws(paste(s(a[["FirstName"]]) %NA% "", s(a[["MiddleName"]]) %NA% ""))
    list(family = s(a[["LastName"]]), given = if (nzchar(given)) given else NA_character_,
         literal = NA_character_)
  }
  authors <- lapply(Filter(is.list, r[["Authors"]] %||% list()), person)
  # the year: four digits in Year or YearResolved, else in the book's
  year_of <- function(x) {
    y <- regmatches(x %NA% "", regexpr("[12][0-9]{3}", x %NA% ""))
    if (length(y)) y else NA_character_
  }
  year <- year_of(s(r[["YearResolved"]]) %NA% s(r[["Year"]])) %NA%
    year_of(s(parent[["YearResolved"]]) %NA% s(parent[["Year"]]))
  # PageRange: "<sp>...</sp><ep>...</ep><os>123-145</os>"; the last <os>
  # is the range as written
  pr <- s(r[["PageRange"]])
  os <- if (is.na(pr)) character(0) else regmatches(pr, gregexpr("<os>[^<]*</os>", pr))[[1]]
  pages <- .docx_pages_split(if (length(os)) gsub("</?os>", "", os[length(os)]) else pr)
  periodical <- r[["Periodical"]]
  publishers <- Filter(is.list, parent[["Publishers"]] %||% r[["Publishers"]] %||% list())
  list(
    authors = authors, title = s(r[["Title"]]),
    source = (if (is.list(periodical)) s(periodical[["Name"]]) else NA_character_) %NA%
      s(parent[["Title"]]) %NA% (if (length(publishers)) s(publishers[[1]][["Name"]]) else NA_character_),
    year = year, volume = s(r[["Volume"]]), issue = s(r[["Number"]]),
    fpage = pages$fpage, lpage = pages$lpage, doi = s(r[["Doi"]]) %NA% s(parent[["Doi"]]),
    publication_type = s(r[["ReferenceType"]]),
    url = NA_character_
  )
}
