# Word (.docx): complex field codes ----
#
# Zotero, EndNote and legacy Mendeley all store a citation's data in a
# "complex field" (unlike the simpler `w:fldSimple`): a begin marker, one
# or more instruction runs, a separate marker, the displayed result runs,
# and an end marker.

#' Locate complex field codes in a document
#'
#' Word splits the instruction text across multiple `instrText` runs
#' whenever formatting changes inside it, so every instruction run
#' between begin and separate is concatenated, not just the first.
#'
#' @param document the document.xml document (prefixes removed)
#' @returns a list of fields, each `list(instr, begin_node, result_nodes)`
#' @noRd
.docx_find_fields <- function(document) {
  all_runs <- xml2::xml_find_all(document, ".//r")
  fields <- list()
  state <- "outside"
  current_instr <- character(0)
  current_begin <- NULL
  current_result <- list()
  for (run in all_runs) {
    fld_char <- xml2::xml_find_first(run, "./fldChar")
    instr_text <- xml2::xml_find_first(run, "./instrText")
    if (!inherits(fld_char, "xml_missing")) {
      type <- xml2::xml_attr(fld_char, "w-fldCharType")
      if (identical(type, "begin")) {
        state <- "instr"
        current_instr <- character(0)
        current_begin <- fld_char
        current_result <- list()
      } else if (identical(type, "separate")) {
        state <- "result"
      } else if (identical(type, "end")) {
        if (state %in% c("instr", "result") && length(current_instr) > 0) {
          fields[[length(fields) + 1L]] <- list(
            instr = paste0(current_instr, collapse = ""),
            begin_node = current_begin, result_nodes = current_result)
        }
        state <- "outside"
        current_instr <- character(0)
        current_begin <- NULL
        current_result <- list()
      }
      next
    }
    if (state == "instr" && !inherits(instr_text, "xml_missing")) {
      current_instr <- c(current_instr, xml2::xml_text(instr_text))
    } else if (state == "result") {
      current_result[[length(current_result) + 1L]] <- run
    }
  }
  fields
}

#' Base64 field data attached to a field's begin marker
#'
#' EndNote sometimes stores its citation XML as base64 inside a
#' `w:fldData` child of the begin marker instead of as entity-escaped
#' text in `instrText`.
#' @param begin_node the begin fldChar node
#' @returns decoded string, or NA if no fldData child is present
#' @noRd
.docx_field_data_text <- function(begin_node) {
  if (is.null(begin_node)) return(NA_character_)
  fld_data <- xml2::xml_find_first(begin_node, "./fldData")
  if (inherits(fld_data, "xml_missing")) return(NA_character_)
  rawToChar(base64enc::base64decode(xml2::xml_text(fld_data)))
}
