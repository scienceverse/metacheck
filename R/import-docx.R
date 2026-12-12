# Word (.docx): a real ZIP archive, read directly ----
#
# Unlike R/import-office.R's `.word_to_bibr12()` (a single-file XML
# package, already flattened), a real .docx is unzipped first (see
# R/import-docx-unzip.R); the body is read into blocks with
# R/import-office.R's own `.word_blocks()`/`.word_inline()`, plus
# figure captions `.word_blocks()` does not read (see
# R/import-docx-sections.R); the reference list is read from whichever
# citation manager wrote the document (Zotero, Mendeley, EndNote,
# Paperpile, Citavi, or Word's own "Manage Sources"), structurally rather than as flattened
# body text (see R/import-docx-refs-*.R), and rendered as JATS
# `<element-citation>` fragments for `meta$extra_refs`. Author names come
# from docProps/core.xml's dc:creator (e.g. Quarto writes one there): no
# part of the body names authors structurally the way a citation
# manager's fields name references. The blocks and metadata are then
# read as a paper the same way every other format without JATS's
# structure is (`.blocks_to_bibr12()`, R/import-xml-blocks.R).

#' Convert a real .docx file (a ZIP archive) to a paper
#' @param xml_path path to the .docx file
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.docx_to_bibr12 <- function(xml_path) {
  parts <- .docx_read_parts(xml_path)
  if (is.null(parts$document)) stop("the Word file has no word/document.xml", call. = FALSE)

  body <- .xml_first(parts$document, ".//body")
  if (inherits(body, "xml_missing")) stop("the Word file has no body", call. = FALSE)

  st <- if (is.null(parts$styles)) list() else .xml_all(parts$styles, ".//style")
  ids <- vapply(st, \(s) xml2::xml_attr(s, "w-styleId") %NA% "", "")
  styles <- stats::setNames(vapply(st, \(s) tolower(xml2::xml_attr(.xml_first(s, "./name"), "w-val") %NA% ""), ""), ids)
  outline <- stats::setNames(vapply(st, \(s) {
    suppressWarnings(as.integer(xml2::xml_attr(.xml_first(s, "./pPr/outlineLvl"), "w-val")))
  }, integer(1)), ids)
  outline <- outline[!is.na(outline) & outline < 9]
  links <- parts$rels
  caption_style_id <- .docx_style_id_for_name(parts$styles, "Caption")

  # the rendered bibliography's lines, for the fallback reference parser,
  # read before the body is stripped of them
  ps <- .xml_all(body, "./p")
  bib_lines <- vapply(ps[.docx_bibliography_rows(ps)], \(p) .tei_squish(.word_inline(p, links)), character(1))
  # as plain text: the parser reads "&", not "&amp;", and no italics (#766)
  bib_lines <- .blk_plain(bib_lines[nzchar(bib_lines)])

  # the references, read before the body is copied: each citation field is
  # marked with the references it cites, and the copy keeps the marks (#767)
  refs <- .docx_refs_extract_all(parts$document, parts$custom_xml, bib_lines,
                                 notes = list(parts$footnotes, parts$endnotes))

  body_stripped <- .docx_strip_bibliography(body)
  blocks <- .docx_body_blocks(body_stripped, styles, outline, links, caption_style_id,
                              .word_style_traits(st))
  blocks <- c(blocks, .docx_note_blocks(parts$footnotes, parts$endnotes, links))

  # no citation manager: the reference list is the paragraphs under the
  # "References" heading, read by the fallback parser (#766), and the
  # citations are found in the text by author and year (#767)
  at <- .docx_reference_blocks(blocks)
  lines <- unlist(lapply(blocks[at], \(b) if (b$type == "list") b$items else b$text))
  if (!length(refs)) {
    if (length(lines)) {
      # as plain text: the parser reads "&", not "&amp;", and no italics
      refs <- .fallback_parse_reference_list(.blk_plain(lines))
      blocks <- blocks[-at]
    }
  } else if (length(lines) && !any(vapply(refs, \(r) isTRUE(r$low_confidence), logical(1)))) {
    # a citation manager's references, and a reference list under the
    # "References" heading that no bibliography field marks (Mendeley
    # Cite's and EndNote's content control, or a list typed by hand next to
    # Zotero's citations): it was kept as well, so most references were
    # there twice (18 of 61 Word preprints with a citation manager). The
    # list is read by the fallback parser, and what the citation manager
    # does not have is added (a reference typed by hand, in a paper where
    # only some citations come from the manager); a section whose lines
    # are mostly not references (no year, no DOI) is left as it was
    plain <- .blk_plain(lines)
    is_ref <- grepl("(?<![0-9])(1[89]|20)[0-9]{2}(?![0-9])|\\b10\\.[0-9]{4,9}/", plain, perl = TRUE)
    if (mean(is_ref) >= 0.5) {
      typed <- .fallback_parse_reference_list(plain[is_ref])
      refs <- c(refs, typed[!.docx_ref_known(typed, refs)])
      blocks <- blocks[-at]
    }
  }
  if (length(refs) && all(vapply(refs, \(r) isTRUE(r$low_confidence), logical(1)))) {
    blocks <- .docx_cite_author_year(blocks, refs)
  }
  extra_refs <- vapply(seq_along(refs), \(i) .docx_ref_to_element_citation(refs[[i]], paste0("r", i)), character(1))

  # the title: a paragraph in the "Title" style, else docProps/core.xml's
  is_title <- vapply(blocks, \(b) identical(b$type, "title"), TRUE)
  title <- if (any(is_title)) blocks[[which(is_title)[1]]]$text else ""
  blocks <- blocks[!is_title]
  if (!nzchar(title) && !is.null(parts$core_props)) {
    t <- xml2::xml_text(.xml_first(parts$core_props, ".//title"))
    if (!is.na(t) && !grepl("\\.(docx?|indd)$", t) && !.blk_not_title(t)) title <- .tei_esc(.tei_squish(t))
  }

  # authors: nothing in the body names them structurally (unlike a
  # citation manager's references), so document-properties metadata is
  # the only source; dc:creator is semicolon-separated full names
  authors <- list()
  if (!is.null(parts$core_props)) {
    creator <- xml2::xml_text(.xml_first(parts$core_props, ".//creator"))
    if (!is.na(creator) && nzchar(trimws(creator))) {
      names <- trimws(strsplit(creator, ";")[[1]])
      authors <- lapply(names[nzchar(names)], \(n) list(literal = n))
    }
  }

  meta <- list(title_markup = if (nzchar(title)) title else NULL, version = "docx",
               authors = authors, extra_refs = as.list(extra_refs))
  # a Word file is not a publisher's XML (open_practices reads badges only
  # from those)
  .blocks_to_bibr12(xml_path, blocks, meta, "word_docx", input_format = "docx")
}
