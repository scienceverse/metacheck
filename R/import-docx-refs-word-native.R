# Word (.docx): references from Word's own "Manage Sources" ----
#
# Word's native bibliography feature stores each source as a `<b:Source>`
# element under `<b:Sources>` in a customXml/item*.xml part. Only fields
# confirmed against Microsoft's own documentation are read (Tag,
# SourceType, Title, Year, Volume, Pages, JournalName, nested author
# names); a DOI, URL or publisher field name could not be confirmed from
# a real populated example and is deliberately left unmapped rather than
# guessed at.

#' References from every customXml part's Word-native sources
#' @param custom_xml a named list of xml2 documents (prefixes removed),
#'   as returned by `.docx_read_parts()$custom_xml`
#' @returns a list of references in `.zotero_csl_to_ref()`'s shape, or an
#'   empty list if no customXml part has a Sources root
#' @noRd
.word_native_extract_refs <- function(custom_xml) {
  refs <- list()
  for (doc in custom_xml) {
    for (s in xml2::xml_find_all(doc, ".//*[local-name()='Source']")) {
      refs[[length(refs) + 1L]] <- .word_native_source_to_ref(s)
    }
  }
  refs
}

#' @noRd
.word_native_source_to_ref <- function(source_node) {
  text1 <- function(xpath) {
    n <- xml2::xml_find_first(source_node, xpath)
    if (inherits(n, "xml_missing")) NA_character_ else xml2::xml_text(n)
  }
  authors <- lapply(xml2::xml_find_all(source_node, ".//*[local-name()='Author']//*[local-name()='Person']"), \(p) {
    node_text <- function(n) if (inherits(n, "xml_missing")) NA_character_ else xml2::xml_text(n)
    list(family = node_text(xml2::xml_find_first(p, "./*[local-name()='Last']")),
         given = node_text(xml2::xml_find_first(p, "./*[local-name()='First']")),
         literal = NA_character_)
  })
  pages <- .docx_pages_split(text1(".//*[local-name()='Pages']"))
  list(
    authors = authors, title = text1(".//*[local-name()='Title']"),
    source = text1(".//*[local-name()='JournalName']"), year = text1(".//*[local-name()='Year']"),
    volume = text1(".//*[local-name()='Volume']"), issue = NA_character_,
    fpage = pages$fpage, lpage = pages$lpage, doi = NA_character_, url = NA_character_,
    publication_type = text1(".//*[local-name()='SourceType']")
  )
}

#' Does this field instruction cite Word's native bibliography feature?
#' @param instr field instruction text
#' @noRd
.word_native_is_citation_field <- function(instr) grepl("^\\s*CITATION\\b", instr)
