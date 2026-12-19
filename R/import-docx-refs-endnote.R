# Word (.docx): references from EndNote ----
#
# EndNote stores a citation's data as a custom <EndNote><Cite>...
# </EndNote> XML payload, either entity-escaped directly in the field's
# instruction text (`ADDIN EN.CITE`) or base64-encoded in a `w:fldData`
# blob attached to the field's begin marker (an outer `ADDIN EN.CITE`
# field wrapping an inner `ADDIN EN.CITE.DATA` field); both can appear in
# the same document. EndNote 21 and later, with documents made
# compatible with its Word Online add-in, write `ADDIN EN.JS.CITE` with
# the same XML in `w:fldData` and no inner field; its bibliography is a
# content control tagged `EndNote.ReferenceList`, not an `EN.REFLIST`
# field. The `<Cite>` element's own `<Pages>` child is the
# in-text citation's locator, distinct from `<pages>` inside each
# `<record>`, the reference's own page range. `.docx_find_fields()` (see
# R/import-docx-refs-fields.R) finds this field, shared with Zotero and
# legacy Mendeley.

#' Parse an EndNote citation field
#' @param instr concatenated field instruction text
#' @param begin_node the field's begin fldChar node (for the fldData
#'   fallback)
#' @returns an xml2 document for the `<EndNote>` payload, or NULL
#' @noRd
.endnote_parse_citation <- function(instr, begin_node = NULL) {
  if (!grepl("ADDIN\\s+EN\\.(JS\\.)?CITE", instr)) return(NULL)
  xml_text <- NULL
  inline_start <- regexpr("<EndNote>", instr, fixed = TRUE)
  if (inline_start != -1) {
    xml_text <- substr(instr, inline_start, nchar(instr))
    end_pos <- regexpr("</EndNote>", xml_text, fixed = TRUE)
    if (end_pos != -1) xml_text <- substr(xml_text, 1, end_pos + nchar("</EndNote>") - 1)
  }
  if (is.null(xml_text) && !is.null(begin_node)) {
    decoded <- .docx_field_data_text(begin_node)
    if (!is.na(decoded) && grepl("<EndNote>", decoded, fixed = TRUE)) xml_text <- decoded
  }
  if (is.null(xml_text)) return(NULL)
  tryCatch(xml2::read_xml(xml_text), error = \(e) NULL)
}

#' One EndNote `<record>` as a reference list
#' @param record an xml2 node for EndNote/Cite/record
#' @returns a list in the same shape `.zotero_csl_to_ref()` returns
#' @noRd
.endnote_record_to_ref <- function(record) {
  authors <- lapply(.xml_all(record, ".//contributors/authors/author"), \(a) {
    parts <- strsplit(xml2::xml_text(a), ",\\s*")[[1]]
    list(family = parts[1] %||% NA_character_, given = if (length(parts) > 1) parts[2] else NA_character_,
         literal = NA_character_)
  })
  text1 <- function(xpath) {
    n <- .xml_first(record, xpath)
    if (inherits(n, "xml_missing")) NA_character_ else xml2::xml_text(n)
  }
  pages <- .docx_pages_split(text1(".//pages"))
  list(
    authors = authors, title = text1(".//titles/title"), source = text1(".//titles/secondary-title"),
    year = text1(".//dates/year"), volume = text1(".//volume"), issue = text1(".//number"),
    fpage = pages$fpage, lpage = pages$lpage, doi = text1(".//electronic-resource-num"),
    publication_type = text1(".//ref-type/@name"), url = text1(".//urls/related-urls/url")
  )
}
