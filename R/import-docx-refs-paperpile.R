# Word (.docx): references from Paperpile ----
#
# Paperpile's Word add-in writes each citation as a field `ADDIN
# paperpile_citation <clusterId>...</clusterId><metadata>...</metadata>
# <data>...</data>`: `<data>` holds the cited references as a JSON array
# in Paperpile's own structure (`author` with `first`, `last` or
# `collective`; `title`; `journalfull`; `published$year`; `volume`;
# `issue`; `pages`; `doi`; `pubtype` such as "PP_ARTICLE"), compressed
# with zlib and base64-encoded. Its bibliography is the field `ADDIN
# paperpile_bibliography`. A document written with Paperpile in Google
# Docs and downloaded as .docx holds no reference data, only links to
# paperpile.com around each citation, and is read as a document without a
# citation manager.

#' Parse a Paperpile citation field
#' @param instr concatenated field instruction text
#' @returns a list of Paperpile reference items, or NULL
#' @noRd
.paperpile_parse_citation <- function(instr) {
  if (!grepl("ADDIN\\s+paperpile_citation", instr)) return(NULL)
  data <- regmatches(instr, regexpr("<data>[^<]*</data>", instr))
  if (!length(data)) return(NULL)
  data <- gsub("</?data>|\\s", "", data)
  json <- tryCatch(rawToChar(memDecompress(base64enc::base64decode(data), "gzip")),
                   error = \(e) NA_character_)
  if (is.na(json)) return(NULL)
  Encoding(json) <- "UTF-8"
  items <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = \(e) NULL)
  if (!is.list(items) || !length(items)) return(NULL)
  items
}

#' One Paperpile reference item as a reference list
#' @param item one element of `.paperpile_parse_citation()`'s list
#' @returns a list in the same shape `.zotero_csl_to_ref()` returns
#' @noRd
.paperpile_item_to_ref <- function(item) {
  # a value, or the first of a list of values (`url` is a list)
  s <- function(x) {
    if (is.list(x) && length(x)) x <- x[[1]]
    if (is.null(x) || !length(x) || is.list(x)) return(NA_character_)
    x <- as.character(x[[1]])
    if (nzchar(x)) x else NA_character_
  }
  authors <- lapply(item[["author"]] %||% list(), \(a) {
    list(family = s(a[["last"]]), given = s(a[["first"]]), literal = s(a[["collective"]]))
  })
  pages <- .docx_pages_split(s(item[["pages"]]))
  list(
    authors = authors, title = s(item[["title"]]),
    source = s(item[["journalfull"]]) %NA% s(item[["journal"]]) %NA% s(item[["booktitle"]]) %NA%
      s(item[["publisher"]]),
    year = s(item[["published"]][["year"]]), volume = s(item[["volume"]]),
    issue = s(item[["issue"]]) %NA% s(item[["number"]]),
    fpage = pages$fpage, lpage = pages$lpage, doi = s(item[["doi"]]),
    publication_type = tolower(sub("^PP_", "", s(item[["pubtype"]]))),
    url = s(item[["url"]])
  )
}
