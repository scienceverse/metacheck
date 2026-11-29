# Word (.docx): references from Zotero ----
#
# A Zotero inline citation's field instruction begins with `ADDIN
# ZOTERO_ITEM CSL_CITATION`, directly followed by a CSL-JSON object
# (Zotero's own standard, also used by Mendeley's legacy field code; see
# R/import-docx-refs-mendeley.R). The bibliography field uses `ADDIN
# ZOTERO_BIBL ... CSL_BIBLIOGRAPHY` instead (recognised in
# R/import-docx-sections.R's `.docx_starts_bibliography()`, not read for
# its data: the reference list comes from each citation's own field).

#' Parse a Zotero citation field's instruction text
#' @param instr concatenated field instruction text
#' @returns a parsed CSL-JSON list, or NULL if not a Zotero citation
#' @noRd
.zotero_parse_citation <- function(instr) {
  if (!grepl("ADDIN\\s+ZOTERO_ITEM\\s+CSL_CITATION", instr)) return(NULL)
  json_text <- .json_extract_first_object(sub(".*ADDIN\\s+ZOTERO_ITEM\\s+CSL_CITATION", "", instr))
  if (is.null(json_text)) return(NULL)
  tryCatch(jsonlite::fromJSON(json_text, simplifyVector = FALSE), error = \(e) NULL)
}

#' Convert one Zotero/Mendeley CSL-JSON `itemData` to a reference list
#' @param item_data the `itemData` of one `citationItems` entry
#' @returns a list: `authors`, `title`, `source`, `year`, `volume`,
#'   `issue`, `fpage`, `lpage`, `doi`, `url`, `publication_type`
#' @noRd
.zotero_csl_to_ref <- function(item_data) {
  authors <- lapply(item_data[["author"]], \(a) {
    list(family = a[["family"]] %||% NA_character_, given = a[["given"]] %||% NA_character_,
         literal = a[["literal"]] %||% NA_character_)
  })
  date_parts <- item_data[["issued"]][["date-parts"]]
  year <- if (!is.null(date_parts) && length(date_parts) > 0 && length(date_parts[[1]]) > 0) {
    as.character(date_parts[[1]][[1]])
  } else NA_character_
  pages <- .docx_pages_split(item_data[["page"]] %||% NA_character_)
  list(
    authors = authors, title = item_data[["title"]] %||% NA_character_,
    source = item_data[["container-title"]] %||% item_data[["publisher"]] %||% NA_character_,
    year = year, volume = item_data[["volume"]] %||% NA_character_,
    issue = item_data[["issue"]] %||% NA_character_,
    fpage = pages$fpage, lpage = pages$lpage,
    doi = item_data[["DOI"]] %||% NA_character_,
    publication_type = item_data[["type"]] %||% NA_character_,
    url = item_data[["URL"]] %||% NA_character_
  )
}
