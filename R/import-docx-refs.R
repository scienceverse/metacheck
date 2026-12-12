# Word (.docx): references from a citation manager ----
#
# Zotero, Mendeley, EndNote, Paperpile, Citavi and Word's own "Manage Sources" feature each
# store a reference's structured fields (authors, title, year, DOI...)
# somewhere in the document, not just its rendered text. Each reader in
# R/import-docx-refs-*.R returns such a reference as a plain list (`authors`,
# `title`, `source`, `year`, `volume`, `issue`, `fpage`, `lpage`, `doi`,
# `url`, `publication_type`); `.docx_ref_to_element_citation()` renders that
# list as a JATS `<element-citation>`, the tag vocabulary `.jats_bibl()`
# already reads (R/import-jats.R), for `meta$extra_refs`.

#' Extract the first balanced `{...}` JSON object from a string
#'
#' A citation manager's field instruction places a JSON object directly
#' after its keyword, sometimes followed by other text (a trailing random
#' token, or `CSL_BIBLIOGRAPHY`); this finds the brace-balanced object so
#' trailing text does not break parsing.
#'
#' @param text a string beginning at or before the opening brace
#' @returns the substring from the first `{` to its matching `}`, or NULL
#' @noRd
.json_extract_first_object <- function(text) {
  start <- regexpr("\\{", text)
  if (start == -1) return(NULL)

  chars <- strsplit(text, "")[[1]]
  depth <- 0
  in_string <- FALSE
  escaped <- FALSE
  end <- NA_integer_

  for (i in seq.int(start, length(chars))) {
    ch <- chars[i]
    if (in_string) {
      if (escaped) {
        escaped <- FALSE
      } else if (ch == "\\") {
        escaped <- TRUE
      } else if (ch == '"') {
        in_string <- FALSE
      }
      next
    }
    if (ch == '"') {
      in_string <- TRUE
    } else if (ch == "{") {
      depth <- depth + 1
    } else if (ch == "}") {
      depth <- depth - 1
      if (depth == 0) {
        end <- i
        break
      }
    }
  }
  if (is.na(end)) return(NULL)
  substr(text, start, end)
}

#' Split a page range string into first/last page
#'
#' Used for the CSL-JSON `page` field and EndNote's `<pages>`. A range is
#' separated by a hyphen or dash, or is a single page number (`lpage` NA).
#' @param pages a string, or NA
#' @returns a list with `fpage` and `lpage`
#' @noRd
.docx_pages_split <- function(pages) {
  if (is.na(pages) || !nzchar(pages)) {
    return(list(fpage = NA_character_, lpage = NA_character_))
  }
  dash <- paste0("[", intToUtf8(0x2013), intToUtf8(0x2014), "-]")
  parts <- trimws(strsplit(pages, dash)[[1]])
  list(fpage = parts[1], lpage = if (length(parts) > 1) parts[2] else NA_character_)
}

#' Match a PCRE regex with named groups, as a named list
#' @param text a string
#' @param pattern a PCRE pattern with `(?<name>...)` named groups
#' @returns a named list of the matched groups, or NULL if no match
#' @noRd
.docx_regmatches_first <- function(text, pattern) {
  m <- regexpr(pattern, text, perl = TRUE)
  if (m == -1) return(NULL)
  groups <- attr(m, "capture.names")
  starts <- attr(m, "capture.start")[1, ]
  lens <- attr(m, "capture.length")[1, ]
  result <- list()
  for (i in seq_along(groups)) {
    if (!nzchar(groups[i])) next
    result[[groups[i]]] <- if (lens[i] <= 0) NA_character_ else substr(text, starts[i], starts[i] + lens[i] - 1)
  }
  result
}

# a citation manager's or EndNote's/Word's own publication-type vocabulary,
# to the JATS publication-type values .jats_bibl() recognises (is_journal:
# journal, article, periodical, article-journal, journal-article)
.docx_publication_type <- function(raw) {
  if (is.na(raw) || !nzchar(raw)) return(NA_character_)
  t <- tolower(trimws(raw))
  map <- c(
    "article-journal" = "article-journal", "journal-article" = "article-journal",
    "journal article" = "article-journal", "journalarticle" = "article-journal",
    article = "article-journal", journal = "article-journal",
    "book" = "book", "book-section" = "book", "book section" = "book",
    "booksection" = "book", chapter = "book",
    # Citavi's chapter and edited book; BibTeX's names for a chapter
    contribution = "book", bookedited = "book", inbook = "book", incollection = "book",
    thesis = "thesis", report = "report", webpage = "website",
    "web page" = "website", website = "website"
  )
  # a type that is not in the list is unknown (`map[[t]]` stopped the paper)
  if (t %in% names(map)) map[[t]] else NA_character_
}

#' A citation-manager reference list as a JATS `<element-citation>`
#'
#' @param ref a list as `.zotero_csl_to_ref()` and the other
#'   `.*_to_ref()` readers return: `authors` (list of `family`/`given`/
#'   `literal`), `title`, `source`, `year`, `volume`, `issue`, `fpage`,
#'   `lpage`, `doi`, `url`, `publication_type`
#' @param id the reference's `<ref id="...">` id, unique in the article
#' @returns a `<ref id="...">...<ref>` string, for `meta$extra_refs`
#' @noRd
.docx_ref_to_element_citation <- function(ref, id) {
  esc <- .tei_esc
  wrap <- function(tag, x) {
    if (is.null(x) || is.na(x) || !nzchar(x)) "" else sprintf("<%s>%s</%s>", tag, esc(x), tag)
  }
  authors <- vapply(ref$authors %||% list(), \(a) {
    fam <- a$family %||% NA_character_
    giv <- a$given %||% NA_character_
    lit <- a$literal %||% NA_character_
    if (!is.na(fam) && nzchar(fam)) {
      sprintf("<name>%s%s</name>", wrap("surname", fam), wrap("given-names", giv %NA% ""))
    } else if (!is.na(lit) && nzchar(lit)) {
      sprintf("<string-name>%s</string-name>", esc(lit))
    } else ""
  }, character(1))
  authors <- authors[nzchar(authors)]

  ptype <- .docx_publication_type(ref$publication_type %||% NA_character_)
  doi <- ref$doi %||% NA_character_
  url <- ref$url %||% NA_character_
  pages <- if (!is.null(ref$fpage) && !is.na(ref$fpage)) {
    paste0(wrap("fpage", ref$fpage), wrap("lpage", ref$lpage %||% NA_character_))
  } else ""

  sprintf(
    "<ref id=\"%s\"><element-citation%s>%s%s%s%s%s%s%s%s%s</element-citation></ref>",
    .tei_attr(id),
    if (!is.na(ptype)) sprintf(" publication-type=\"%s\"", ptype) else "",
    if (length(authors)) paste0("<person-group person-group-type=\"author\">", paste(authors, collapse = ""), "</person-group>") else "",
    wrap("article-title", ref$title %||% NA_character_),
    wrap("source", ref$source %||% NA_character_),
    wrap("year", ref$year %||% NA_character_),
    wrap("volume", ref$volume %||% NA_character_),
    wrap("issue", ref$issue %||% NA_character_),
    pages,
    if (!is.na(doi) && nzchar(doi)) sprintf("<pub-id pub-id-type=\"doi\">%s</pub-id>", esc(doi)) else "",
    if (!is.na(url) && nzchar(url)) sprintf("<ext-link href=\"%s\">%s</ext-link>", .tei_attr(url), esc(url)) else ""
  )
}
