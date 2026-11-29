# Word (.docx): references from Mendeley ----
#
# Legacy Mendeley Desktop writes a classic field code, `ADDIN CSL_CITATION
# {json}` (an older form: `ADDIN Mendeley Citation{UUID} CSL_CITATION
# {json}`), the same CSL-JSON shape Zotero uses. The current Mendeley
# Cite add-in writes no field code at all: a content control (`w:sdt`)
# whose tag starts with `MENDELEY_CITATION_v3_` followed by base64-
# encoded JSON, with the rendered citation text in `w:sdtContent`.

#' Parse a legacy Mendeley field's instruction text
#' @param instr concatenated field instruction text
#' @returns a parsed CSL-JSON list, or NULL
#' @noRd
.mendeley_parse_legacy_citation <- function(instr) {
  if (!grepl("ADDIN\\s+(Mendeley\\s+Citation\\{[^}]*\\}\\s+)?CSL_CITATION", instr)) return(NULL)
  json_text <- .json_extract_first_object(sub(".*CSL_CITATION", "", instr))
  if (is.null(json_text)) return(NULL)
  tryCatch(jsonlite::fromJSON(json_text, simplifyVector = FALSE), error = \(e) NULL)
}

#' Parse a Mendeley Cite content control (sdt)
#' @param sdt_node an sdt node (prefixes removed)
#' @returns a parsed JSON list, or NULL if not a Mendeley Cite citation
#' @noRd
.mendeley_parse_sdt_citation <- function(sdt_node) {
  tag_node <- xml2::xml_find_first(sdt_node, ".//tag")
  if (inherits(tag_node, "xml_missing")) return(NULL)
  tag_val <- xml2::xml_attr(tag_node, "w-val")
  if (is.na(tag_val) || !grepl("^MENDELEY_CITATION_v3_", tag_val)) return(NULL)
  decoded <- tryCatch(rawToChar(base64enc::base64decode(sub("^MENDELEY_CITATION_v3_", "", tag_val))),
                      error = \(e) NA_character_)
  if (is.na(decoded)) return(NULL)
  tryCatch(jsonlite::fromJSON(decoded, simplifyVector = FALSE), error = \(e) NULL)
}

#' Mendeley's CSL-JSON `itemData` is the same shape Zotero's is
#' @noRd
.mendeley_csl_to_ref <- function(item_data) .zotero_csl_to_ref(item_data)
