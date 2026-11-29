# Word (.docx): footnotes and endnotes ----
#
# word/footnotes.xml and word/endnotes.xml each hold their notes keyed by
# id, in the same <footnote>/<endnote> shape (prefixes removed); ids -1
# and 0 are Word's reserved separator/continuation-separator notes, which
# hold no article content.

#' Footnote and endnote blocks from their parts
#'
#' @param footnotes_xml the footnotes.xml document (prefixes removed), or
#'   NULL if the part is absent
#' @param endnotes_xml the endnotes.xml document (prefixes removed), or
#'   NULL
#' @param links named vector: relationship id -> address
#' @returns a list of `.blk_note()` blocks
#' @noRd
.docx_note_blocks <- function(footnotes_xml, endnotes_xml, links) {
  one_part <- function(part, tag) {
    if (is.null(part)) return(list())
    nodes <- xml2::xml_find_all(part, paste0(".//", tag, "[not(@w-type)]"))
    blocks <- list()
    for (n in nodes) {
      id <- suppressWarnings(as.integer(xml2::xml_attr(n, "w-id")))
      if (is.na(id) || id < 1L) next
      txt <- .tei_squish(paste(vapply(xml2::xml_find_all(n, ".//p"), \(p) .word_inline(p, links), ""), collapse = " "))
      if (nzchar(.blk_plain(txt))) blocks[[length(blocks) + 1L]] <- .blk_note(txt, as.character(id))
    }
    blocks
  }
  c(one_part(footnotes_xml, "footnote"), one_part(endnotes_xml, "endnote"))
}
