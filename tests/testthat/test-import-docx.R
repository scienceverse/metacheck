# Real .docx files produced by Zotero and Mendeley (not hand-built test
# XML), to validate the citation-manager reference parsers against genuine
# software output; see tests/testthat/fixtures/docx/README.md.
docxfile <- function(name) test_path("fixtures", "docx", name)

test_that("read - a real Zotero-authored .docx", {
  p <- read(docxfile("zotero_citations.docx"))
  expect_true(.is_paper(p))
  expect_true(paper_validate(p))

  # the 3 citations' structured CSL-JSON data, not a plain-text fallback
  b <- p$bib
  expect_equal(nrow(b), 3)
  expect_true(all(b$bib_type == "journal_article"))
  expect_true("10.1007/s00382-013-1683-2" %in% b$doi)
  expect_true("10.5194/gmd-9-3751-2016" %in% b$doi)
  expect_true("10.1002/2016gl069961" %in% b$doi)

  # the rendered bibliography is read structurally (its own reference,
  # section_type "references"), not also duplicated as flattened body
  # prose: only one row has this reference's printed text, and it is in
  # the references section, not the article's own body
  hit <- grep("Geophys. Res. Lett", p$text$text, fixed = TRUE)
  expect_equal(length(hit), 1)
  expect_equal(p$section$section_type[p$text$section_id[hit]], "references")
})

test_that("read - a real Mendeley-authored .docx", {
  p <- read(docxfile("mendeley_citations.docx"))
  expect_true(.is_paper(p))

  b <- p$bib
  expect_equal(nrow(b), 4)
  expect_true("10.1145/1929887.1929902" %in% b$doi)
  hit <- grep("ACM Inroads", p$text$text, fixed = TRUE)
  expect_equal(length(hit), 1)
  expect_equal(p$section$section_type[p$text$section_id[hit]], "references")
})

test_that(".docx_publication_type", {
  expect_equal(.docx_publication_type("article-journal"), "article-journal")
  expect_equal(.docx_publication_type("Journal Article"), "article-journal")
  expect_equal(.docx_publication_type("JournalArticle"), "article-journal")
  expect_equal(.docx_publication_type("book-section"), "book")
  expect_equal(.docx_publication_type(NA_character_), NA_character_)
  # a type that is not in the list is unknown, and does not stop the paper
  expect_equal(.docx_publication_type("patent"), NA_character_)
})

test_that(".docx_ref_to_element_citation", {
  ref <- list(authors = list(list(family = "Smith", given = "A. B.", literal = NA_character_)),
              title = "A study of tests", source = "Test Journal", year = "2020",
              volume = "3", issue = "1", fpage = "1", lpage = "10",
              doi = "10.1234/tj.2020.1", url = NA_character_, publication_type = "article-journal")
  frag <- .docx_ref_to_element_citation(ref, "r1")
  cit <- xml2::read_xml(frag)
  expect_equal(xml2::xml_attr(cit, "id"), "r1")
  el <- xml2::xml_find_first(cit, ".//element-citation")
  expect_equal(xml2::xml_attr(el, "publication-type"), "article-journal")
  expect_equal(xml2::xml_text(xml2::xml_find_first(el, ".//surname")), "Smith")
  expect_equal(xml2::xml_text(xml2::xml_find_first(el, ".//pub-id")), "10.1234/tj.2020.1")
})

test_that(".docx_starts_bibliography and .docx_strip_bibliography", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:p><w:r><w:t>Some text.</w:t></w:r></w:p>",
    "<w:p><w:r><w:instrText>ADDIN ZOTERO_BIBL {} CSL_BIBLIOGRAPHY</w:instrText></w:r>",
    "<w:r><w:t>Ref one.</w:t></w:r></w:p>",
    "<w:p><w:r><w:t>Ref two.</w:t></w:r></w:p>",
    "</w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  stripped <- .docx_strip_bibliography(body)
  ps <- xml2::xml_find_all(stripped, "./p")
  expect_equal(length(ps), 1)
  expect_match(.word_inline(ps[[1]]), "Some text")
})

test_that(".docx_refs_deduplicate: references without DOI and title are merged only when they are the same", {
  ref <- function(source = NA_character_, title = NA_character_, year = NA_character_, doi = NA_character_) {
    list(authors = list(), title = title, source = source, year = year, doi = doi)
  }
  refs <- list(ref("Report one"), ref("Report two"), ref("Report one"),
               ref(title = "Same", year = "2000"), ref("Elsewhere", title = " same", year = "2000"),
               ref(title = "A", doi = "10.1/X"), ref(title = "B", doi = "10.1/x"))
  kept <- .docx_refs_deduplicate(refs)
  expect_equal(vapply(kept, \(r) r$source %NA% r$title, ""), c("Report one", "Report two", "Same", "A"))
})

test_that(".endnote_parse_citation reads EndNote's newer EN.JS.CITE field (data in fldData)", {
  rec <- paste0("<EndNote><Cite><Author>Smith</Author><Year>2020</Year><record><ref-type name=\"Journal Article\">17</ref-type>",
                "<contributors><authors><author>Smith, Ann</author></authors></contributors>",
                "<titles><title>A title</title><secondary-title>A Journal</secondary-title></titles>",
                "<dates><year>2020</year></dates><pages>1-9</pages><electronic-resource-num>10.1/abc</electronic-resource-num>",
                "</record></Cite></EndNote>")
  begin <- xml2::read_xml(paste0("<fldChar><fldData>", base64enc::base64encode(charToRaw(rec)), "</fldData></fldChar>"))
  x <- .endnote_parse_citation(" ADDIN EN.JS.CITE ", begin)
  ref <- .endnote_record_to_ref(xml2::xml_find_first(x, ".//Cite/record"))
  expect_equal(ref$authors[[1]]$family, "Smith")
  expect_equal(ref$title, "A title")
  expect_equal(ref$doi, "10.1/abc")
  expect_null(.endnote_parse_citation(" ADDIN EN.JS.OTHER ", begin))
})

test_that(".paperpile_parse_citation reads the compressed JSON of Paperpile's Word add-in", {
  items <- list(
    list(author = list(list(first = "Szabolcs", last = "Kéri")), title = "Category learning",
         journalfull = "Brain Research Reviews", journal = "Brain Res. Rev.", published = list(year = "2003", month = "9"),
         volume = "43", issue = "1", pages = "85-109", doi = "10.1016/x", pubtype = "PP_ARTICLE",
         url = list("http://dx.doi.org/10.1016/x", "https://example.org")),
    list(author = list(list(collective = "Veritas Health Innovation")), title = "Covidence",
         published = list(year = "2026"), pubtype = "PP_MISC"))
  json <- jsonlite::toJSON(items, auto_unbox = TRUE)
  data <- base64enc::base64encode(memCompress(charToRaw(enc2utf8(as.character(json))), "gzip"))
  instr <- paste0("ADDIN paperpile_citation <clusterId>U538</clusterId><metadata><citation><id>1</id></citation></metadata><data>",
                  data, "</data>")
  refs <- lapply(.paperpile_parse_citation(instr), .paperpile_item_to_ref)
  expect_length(refs, 2)
  expect_equal(refs[[1]]$authors[[1]]$family, "Kéri")
  expect_equal(refs[[1]]$source, "Brain Research Reviews")
  expect_equal(refs[[1]][c("year", "volume", "issue", "fpage", "lpage", "doi", "url")],
               list(year = "2003", volume = "43", issue = "1", fpage = "85", lpage = "109", doi = "10.1016/x",
                    url = "http://dx.doi.org/10.1016/x"))
  expect_equal(.docx_publication_type(refs[[1]]$publication_type), "article-journal")
  expect_equal(refs[[2]]$authors[[1]]$literal, "Veritas Health Innovation")
  expect_null(.paperpile_parse_citation("ADDIN paperpile_citation <data>not base64 zlib</data>"))
  expect_null(.paperpile_parse_citation("ADDIN ZOTERO_ITEM CSL_CITATION {}"))
})

test_that(".citavi_parse_citation reads Citavi's base64 JSON and resolves its $ref copies", {
  x <- list(`$id` = "1", Entries = list(
    list(`$id` = "2", PageRange = list(`$id` = "3", OriginalString = "4"),
         Reference = list(`$id` = "4", Authors = list(list(`$id` = "5", LastName = "Smith", FirstName = "Ann", MiddleName = "B.")),
                          Title = "First", Year = "2020", Doi = "10.1/a", Periodical = list(`$id` = "6", Name = "J Test"),
                          PageRange = "<sp>\r\n  <n>1</n>\r\n</sp>\r\n<ep>\r\n  <n>9</n>\r\n</ep>\r\n<os>1-9</os>",
                          Volume = "3", Number = "2", ReferenceType = "JournalArticle")),
    list(`$id` = "7", Reference = list(`$id` = "8", Authors = list(list(`$ref` = "5")), Title = "A chapter",
                                       ReferenceType = "Contribution",
                                       ParentReference = list(`$id` = "9", Title = "The Book", Year = "[In press] 2024")))))
  b64 <- base64enc::base64encode(charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE))))
  refs <- lapply(.citavi_parse_citation(paste0("ADDIN CitaviPlaceholder{", b64, "}")), .citavi_reference_to_ref)
  expect_length(refs, 2)
  expect_equal(refs[[1]]$authors[[1]][c("family", "given")], list(family = "Smith", given = "Ann B."))
  expect_equal(refs[[1]][c("title", "source", "year", "volume", "issue", "fpage", "lpage", "doi")],
               list(title = "First", source = "J Test", year = "2020", volume = "3", issue = "2",
                    fpage = "1", lpage = "9", doi = "10.1/a"))
  # the second entry's author is a copy of the first's, written as {"$ref": "5"}
  expect_equal(refs[[2]]$authors[[1]]$family, "Smith")
  expect_equal(refs[[2]][c("source", "year")], list(source = "The Book", year = "2024"))
  expect_equal(.docx_publication_type(refs[[2]]$publication_type), "book")
  expect_null(.citavi_parse_citation("ADDIN CitaviPlaceholder{bm90IGpzb24=}"))
})

test_that(".docx_refs_extract_all reads citation fields in footnotes", {
  zot <- function(title) {
    paste0("ADDIN ZOTERO_ITEM CSL_CITATION {\"citationItems\":[{\"itemData\":{\"type\":\"article-journal\",\"title\":\"",
           title, "\",\"author\":[{\"family\":\"Doe\",\"given\":\"J\"}],\"issued\":{\"date-parts\":[[2019]]}}}]}")
  }
  field <- function(title) {
    paste0("<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText>", zot(title), "</w:instrText></w:r>",
           "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>(Doe, 2019)</w:t></w:r>",
           "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r>")
  }
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  read_plain <- function(x) {
    f <- withr::local_tempfile(fileext = ".xml", .local_envir = parent.frame(2))
    writeLines(x, f)
    .xml_read_plain(f)
  }
  doc <- read_plain(paste0("<w:document ", ns, "><w:body><w:p>", field("In the text"), "</w:p></w:body></w:document>"))
  notes <- read_plain(paste0("<w:footnotes ", ns, "><w:footnote w:id=\"1\"><w:p>", field("Only in a note"),
                             "</w:p></w:footnote></w:footnotes>"))
  refs <- .docx_refs_extract_all(doc, notes = list(notes, NULL))
  expect_equal(vapply(refs, `[[`, "", "title"), c("In the text", "Only in a note"))
  expect_length(.docx_refs_extract_all(doc), 1)
})

test_that(".docx_ref_known: a typed reference list's entries that a citation manager already has", {
  known <- list(
    list(authors = list(list(family = "Long", given = "B.")), title = "A familiar-size Stroop effect", year = "2017",
         doi = "10.1016/j.cognition.2017.06.025"),
    list(authors = list(list(family = "World Health Organization", given = NA_character_)), title = "Suicide",
         year = "2025", doi = NA_character_),
    list(authors = list(), title = "OSF", year = NA_character_, doi = NA_character_),
    list(authors = list(list(family = "Silk", given = "J. B.")), title = "Using the F-word in primatology", year = "2002",
         doi = NA_character_))
  typed <- .fallback_parse_reference_list(c(
    # the same DOI
    "Long, B., & Konkle, T. (2017). Another rendering of the title. Cognition, 168, 234-242. https://doi.org/10.1016/j.cognition.2017.06.025",
    # a short title the parser cannot split
    "World Health Organization. (2025, March 25). Suicide. https://www.who.int/news-room/fact-sheets/detail/suicide",
    "19. OSF. Accessed March 14, 2024. https://osf.io/",
    # same author and year, similar title
    "Silk, J. B. (2002). Using the 'F-word' in primatology. Behaviour, 139, 421-446.",
    # not in the citation manager
    "World Health Organization. (2021). Suicide worldwide in 2019. WHO.",
    "Bernstein, E. M., & Putnam, F. W. (1986). Development, reliability, and validity of a dissociation scale. Journal of Nervous and Mental Disease, 174, 727-735.",
    "Silk, J. B. (2002). The form and function of reconciliation in primates. Annual Review of Anthropology, 31, 21-44.",
    "Nosek, B. A. (2015). Promoting an open research culture. Science, 348, 1422-1425. https://osf.io/abc"))
  expect_equal(.docx_ref_known(typed, known), c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
})


test_that("text after a rendered bibliography stays in the paper", {
  # the bibliography field opens in the first reference's paragraph and
  # closes in the last; a web address inside it is a field of its own
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:p><w:r><w:t>Some text.</w:t></w:r></w:p>",
    "<w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>",
    "<w:r><w:instrText>ADDIN ZOTERO_BIBL {} CSL_BIBLIOGRAPHY</w:instrText></w:r>",
    "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
    "<w:r><w:t>Ref one.</w:t></w:r></w:p>",
    "<w:p><w:r><w:t>Ref two. </w:t></w:r>",
    "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>",
    "<w:r><w:instrText>HYPERLINK \"https://example.org\"</w:instrText></w:r>",
    "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
    "<w:r><w:t>https://example.org</w:t></w:r>",
    "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>",
    "<w:p><w:r><w:t>Ref three.</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>",
    "<w:p><w:r><w:t>Appendix text.</w:t></w:r></w:p>",
    "</w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  expect_equal(.docx_bibliography_rows(xml2::xml_find_all(body, "./p")), 2:4)
  ps <- xml2::xml_find_all(.docx_strip_bibliography(body), "./p")
  expect_equal(vapply(ps, .word_inline, ""), c("Some text.", "Appendix text."))

  # a whole file: an appendix after the Zotero bibliography
  skip_if_not(file.exists(docxfile("zotero_citations.docx")), "fixture not present")
  tmp <- withr::local_tempdir()
  utils::unzip(docxfile("zotero_citations.docx"), exdir = tmp)
  doc_path <- file.path(tmp, "word", "document.xml")
  doc <- paste(readLines(doc_path, warn = FALSE, encoding = "UTF-8"), collapse = "
")
  appendix <- paste0(
    "<w:p><w:pPr><w:outlineLvl w:val=\"0\"/></w:pPr><w:r><w:t>Appendix A</w:t></w:r></w:p>",
    "<w:p><w:r><w:t>The full wording of every item of the questionnaire is given here.</w:t></w:r></w:p>"
  )
  doc <- sub("<w:sectPr", paste0(appendix, "<w:sectPr"), doc, fixed = TRUE)
  writeLines(enc2utf8(doc), doc_path, useBytes = TRUE)
  out <- withr::local_tempfile(fileext = ".docx")
  old_wd <- getwd()
  setwd(tmp)
  utils::zip(out, list.files(".", recursive = TRUE), flags = "-q")
  setwd(old_wd)

  p <- .docx_to_bibr12(out)
  expect_equal(nrow(p$bib), 3)
  in_appendix <- p$text$section_id %in% p$section$section_id[p$section$header %in% "Appendix A"]
  expect_match(p$text$text[in_appendix], "full wording of every item")
})

test_that("equations: OMML is read as MathML, wrapped as a JATS formula", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    "xmlns:m=\"http://schemas.openxmlformats.org/officeDocument/2006/math\">",
    "<w:p><w:r><w:t xml:space=\"preserve\">the equation </w:t></w:r>",
    "<m:oMath><m:f><m:fPr/><m:num><m:r><m:t>a</m:t></m:r></m:num>",
    "<m:den><m:r><m:t>b</m:t></m:r></m:den></m:f></m:oMath></w:p></w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  p_node <- xml2::xml_find_first(body, "./p")
  inl <- .word_inline(p_node)
  expect_match(inl, "<inline-formula>", fixed = TRUE)
  expect_match(inl, "mfrac", fixed = TRUE)
  expect_no_match(inl, "^<\\?xml")
})

test_that("equations: a radical with no visible degree is a square root (msqrt), not an empty mroot", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    "xmlns:m=\"http://schemas.openxmlformats.org/officeDocument/2006/math\">",
    "<w:p><m:oMath><m:rad><m:radPr/><m:deg/><m:e><m:r><m:t>x</m:t></m:r></m:e></m:rad></m:oMath></w:p></w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  p_node <- xml2::xml_find_first(body, "./p")
  inl <- .word_inline(p_node)
  expect_match(inl, "<msqrt>", fixed = TRUE)
  expect_no_match(inl, "mroot", fixed = TRUE)
})

test_that("equations: a radical with a visible degree is mroot", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    "xmlns:m=\"http://schemas.openxmlformats.org/officeDocument/2006/math\">",
    "<w:p><m:oMath><m:rad><m:radPr/><m:deg><m:r><m:t>3</m:t></m:r></m:deg>",
    "<m:e><m:r><m:t>x</m:t></m:r></m:e></m:rad></m:oMath></w:p></w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  p_node <- xml2::xml_find_first(body, "./p")
  inl <- .word_inline(p_node)
  expect_match(inl, "<mroot>", fixed = TRUE)
})

test_that("tables: merged cells (gridSpan, vMerge) are expanded", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:tbl>",
    "<w:tr><w:tc><w:tcPr><w:gridSpan w:val=\"2\"/></w:tcPr><w:p><w:r><w:t>Header</w:t></w:r></w:p></w:tc></w:tr>",
    "<w:tr><w:tc><w:p><w:r><w:t>A1</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>B1</w:t></w:r></w:p></w:tc></w:tr>",
    "</w:tbl></w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  tbl <- xml2::xml_find_first(body, ".//tbl")
  grid <- .docx_table_grid(tbl, character(0))
  expect_equal(grid[[1]], c("Header", "Header"))
  expect_equal(grid[[2]], c("A1", "B1"))
})

test_that("tables: a table inside a cell does not shift the contents of later tables", {
  para <- function(t) sprintf("<w:p><w:r><w:t>%s</w:t></w:r></w:p>", t)
  cell <- function(inner) sprintf("<w:tc>%s</w:tc>", inner)
  tbl <- function(...) sprintf("<w:tbl>%s</w:tbl>", paste0("<w:tr>", c(...), "</w:tr>", collapse = ""))
  inner <- tbl(paste0(cell(para("inner 1")), cell(para("inner 2"))))
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    tbl(paste0(cell(para("outer A")), cell(paste0(para("outer B"), inner))),
        paste0(cell(para("outer C")), cell(para("outer D")))),
    para("Some text between the two tables."),
    tbl(paste0(cell(para("second 1")), cell(para("second 2"))),
        paste0(cell(para("second 3")), cell(para("second 4")))),
    "</w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  blocks <- .docx_body_blocks(body, character(0), integer(0), character(0), NA_character_)
  tables <- blocks[vapply(blocks, \(b) identical(b$type, "table"), TRUE)]
  expect_equal(length(tables), 2)
  expect_equal(tables[[1]]$rows, list(c("outer A", "outer B inner 1 inner 2"), c("outer C", "outer D")))
  expect_equal(tables[[2]]$rows, list(c("second 1", "second 2"), c("second 3", "second 4")))
})

test_that("read - a synthetic .docx: title, table, footnote, hyperlink, equation", {
  skip_if_not(file.exists(docxfile("zotero_citations.docx")), "fixture not present")
  tmp <- withr::local_tempdir()
  utils::unzip(docxfile("zotero_citations.docx"), exdir = tmp)

  ns <- paste0(
    "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    "xmlns:m=\"http://schemas.openxmlformats.org/officeDocument/2006/math\" ",
    "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\""
  )
  body <- paste0(
    "<w:p><w:pPr><w:pStyle w:val=\"Title\"/></w:pPr><w:r><w:t>A Synthetic Test Manuscript Title</w:t></w:r></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>Results</w:t></w:r></w:p>",
    "<w:p><w:r><w:t xml:space=\"preserve\">The effect was significant. See </w:t></w:r>",
    "<w:r><w:footnoteReference w:id=\"2\"/></w:r>",
    "<w:hyperlink r:id=\"rIdHL\"><w:r><w:t>our repository</w:t></w:r></w:hyperlink>",
    "<w:r><w:t>.</w:t></w:r></w:p>",
    "<w:tbl><w:tr><w:tc><w:tcPr><w:gridSpan w:val=\"2\"/></w:tcPr><w:p><w:r><w:t>Header spans two</w:t></w:r></w:p></w:tc></w:tr>",
    "<w:tr><w:tc><w:p><w:r><w:t>A1</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>B1</w:t></w:r></w:p></w:tc></w:tr></w:tbl>"
  )
  new_doc <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:document ", ns,
                     "><w:body>", body, "</w:body></w:document>")
  writeLines(new_doc, file.path(tmp, "word", "document.xml"), useBytes = TRUE)

  fn <- paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:footnotes ", ns, ">",
    "<w:footnote w:id=\"-1\" w:type=\"separator\"><w:p/></w:footnote>",
    "<w:footnote w:id=\"0\" w:type=\"continuationSeparator\"><w:p/></w:footnote>",
    "<w:footnote w:id=\"2\"><w:p><w:r><w:t>A footnote.</w:t></w:r></w:p></w:footnote>",
    "</w:footnotes>"
  )
  writeLines(fn, file.path(tmp, "word", "footnotes.xml"), useBytes = TRUE)

  rels_path <- file.path(tmp, "word", "_rels", "document.xml.rels")
  rels_txt <- paste(readLines(rels_path, warn = FALSE), collapse = "\n")
  rels_txt <- sub(
    "</Relationships>",
    paste0("<Relationship Id=\"rIdHL\" ",
           "Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink\" ",
           "Target=\"https://example.org/repo\" TargetMode=\"External\"/></Relationships>"),
    rels_txt, fixed = TRUE
  )
  writeLines(rels_txt, rels_path, useBytes = TRUE)

  out <- withr::local_tempfile(fileext = ".docx")
  old_wd <- getwd()
  setwd(tmp)
  utils::zip(out, list.files(".", recursive = TRUE), flags = "-q")
  setwd(old_wd)

  p <- .docx_to_bibr12(out)
  expect_equal(p$info$title, "A Synthetic Test Manuscript Title")
  expect_equal(nrow(p$footnote), 1)
  expect_equal(nrow(p$table), 1)
  # the merged header cell ("Header spans two", gridSpan 2) is kept in
  # both columns the merge visually covers
  expect_equal(p$table$contents[[1]][[1]], c("Header spans two / A1", "Header spans two / B1"))
  expect_true("https://example.org/repo" %in% p$url$href)
})

test_that("tables: gridBefore/gridAfter keep a row's cells under the right columns", {
  # a row missing its first grid column (e.g. a ragged-left table of
  # varying row widths) is not a cell: its text must not slide left under
  # the wrong header
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:tbl>",
    "<w:tr><w:tc><w:p><w:r><w:t>A</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>B</w:t></w:r></w:p></w:tc></w:tr>",
    "<w:tr><w:trPr><w:gridBefore w:val=\"1\"/></w:trPr>",
    "<w:tc><w:p><w:r><w:t>only-B</w:t></w:r></w:p></w:tc></w:tr>",
    "</w:tbl></w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  tbl <- xml2::xml_find_first(body, ".//tbl")
  grid <- .docx_table_grid(tbl, character(0))
  expect_equal(grid[[1]], c("A", "B"))
  expect_equal(grid[[2]], c("", "only-B"))
})

test_that("figures: a VML (legacy) image is recognised, not only a DrawingML blip", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
    "xmlns:v=\"urn:schemas-microsoft-com:vml\">",
    "<w:p><w:r><w:pict><v:shape><v:imagedata r-id=\"rId1\"/></v:shape></w:pict></w:r></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"Caption1\"/></w:pPr><w:r><w:t>Figure 1. A legacy image.</w:t></w:r></w:p>",
    "</w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  styles_txt <- paste0(
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:style w:styleId=\"Caption1\"><w:name w:val=\"Caption\"/></w:style></w:styles>"
  )
  f2 <- withr::local_tempfile(fileext = ".xml")
  writeLines(styles_txt, f2)
  styles <- .xml_read_plain(f2)
  caption_id <- .docx_style_id_for_name(styles, "Caption")
  blocks <- .docx_body_blocks(body, character(0), integer(0), character(0), caption_id)
  figs <- Filter(\(b) identical(b$type, "fig"), blocks)
  expect_equal(length(figs), 1)
  expect_match(figs[[1]]$caption, "A legacy image", fixed = TRUE)
})

test_that("a soft hyphen is kept as a character, not dropped", {
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:p><w:r><w:t xml:space=\"preserve\">co</w:t></w:r><w:r><w:softHyphen/></w:r>",
    "<w:r><w:t>operate</w:t></w:r></w:p></w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  p_node <- xml2::xml_find_first(body, "./p")
  inl <- .word_inline(p_node)
  expect_equal(inl, paste0("co", intToUtf8(0xAD), "operate"))
})

test_that("a document part at a non-conventional path is still found", {
  # efetch-style indirection, here for the main document part: its real
  # path is resolved from the package's root relationships, not assumed
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "word"), recursive = TRUE)
  dir.create(file.path(tmp, "_rels"))
  writeLines(paste0(
    "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
    "<Relationship Id=\"rId1\" ",
    "Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" ",
    "Target=\"/word/document2.xml\"/></Relationships>"
  ), file.path(tmp, "_rels", ".rels"))
  writeLines(paste0(
    "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:body><w:p><w:r><w:t>Found at a renamed path.</w:t></w:r></w:p></w:body></w:document>"
  ), file.path(tmp, "word", "document2.xml"))

  out <- withr::local_tempfile(fileext = ".docx")
  old_wd <- getwd()
  setwd(tmp)
  # all.files = TRUE: _rels/.rels is a dotfile, left out of list.files()
  # by default (and so out of the archive) otherwise
  utils::zip(out, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q")
  setwd(old_wd)

  parts <- .docx_read_parts(out)
  expect_false(is.null(parts$document))
  expect_match(xml2::xml_text(parts$document), "Found at a renamed path", fixed = TRUE)
})

test_that("authors come from docProps/core.xml's dc:creator when nothing in the body names them (Quarto)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "word"), recursive = TRUE)
  dir.create(file.path(tmp, "docProps"))
  writeLines(paste0(
    "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:body><w:p><w:r><w:t>No author is named in the body text.</w:t></w:r></w:p></w:body></w:document>"
  ), file.path(tmp, "word", "document.xml"))
  writeLines(paste0(
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?><cp:coreProperties ",
    "xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" ",
    "xmlns:dc=\"http://purl.org/dc/elements/1.1/\">",
    "<dc:creator>Jane Doe; John Smith</dc:creator></cp:coreProperties>"
  ), file.path(tmp, "docProps", "core.xml"))

  out <- withr::local_tempfile(fileext = ".docx")
  old_wd <- getwd()
  setwd(tmp)
  utils::zip(out, list.files(".", recursive = TRUE), flags = "-q")
  setwd(old_wd)

  p <- .docx_to_bibr12(out)
  expect_equal(p$author$given, c("Jane", "John"))
  expect_equal(p$author$family, c("Doe", "Smith"))
})

test_that("the abstract is recognised by Quarto's own \"Abstract Title\" style name, not only \"Heading 1\"", {
  # Quarto's docx template marks the abstract's own heading with a custom
  # style whose english name is "Abstract Title", not a numbered Heading
  # style; .word_blocks() must not mistake it for the article's title
  # (it ends in "Title", like a journal template's "Article Title" style)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "word"), recursive = TRUE)
  writeLines(paste0(
    "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:body>",
    "<w:p><w:pPr><w:pStyle w:val=\"Title\"/></w:pPr><w:r><w:t>The Real Title</w:t></w:r></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"AbstractTitle\"/></w:pPr><w:r><w:t>Abstract</w:t></w:r></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"Abstract\"/></w:pPr><w:r><w:t>The abstract's own text.</w:t></w:r></w:p>",
    "<w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>Introduction</w:t></w:r></w:p>",
    "<w:p><w:r><w:t>Body text, not part of the abstract.</w:t></w:r></w:p>",
    "</w:body></w:document>"
  ), file.path(tmp, "word", "document.xml"))
  writeLines(paste0(
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:style w:styleId=\"Title\" w:type=\"paragraph\"><w:name w:val=\"Title\"/></w:style>",
    "<w:style w:styleId=\"AbstractTitle\" w:type=\"paragraph\"><w:name w:val=\"Abstract Title\"/></w:style>",
    "<w:style w:styleId=\"Abstract\" w:type=\"paragraph\"><w:name w:val=\"Abstract\"/></w:style>",
    "<w:style w:styleId=\"Heading1\" w:type=\"paragraph\"><w:name w:val=\"heading 1\"/></w:style>",
    "</w:styles>"
  ), file.path(tmp, "word", "styles.xml"))

  out <- withr::local_tempfile(fileext = ".docx")
  old_wd <- getwd()
  setwd(tmp)
  utils::zip(out, list.files(".", recursive = TRUE), flags = "-q")
  setwd(old_wd)

  p <- .docx_to_bibr12(out)
  expect_equal(p$info$title, "The Real Title")
  expect_equal(p$info$abstract, "The abstract's own text.")
})

test_that("headings made by hand: a short bold or centred paragraph is a heading", {
  para <- function(text, bold = FALSE, centred = FALSE, style = NULL) {
    paste0("<w:p><w:pPr>", if (!is.null(style)) paste0("<w:pStyle w:val=\"", style, "\"/>"),
           if (centred) "<w:jc w:val=\"center\"/>", "</w:pPr><w:r>",
           if (bold) "<w:rPr><w:b/></w:rPr>", "<w:t>", text, "</w:t></w:r></w:p>")
  }
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "word"), recursive = TRUE)
  writeLines(paste0(
    "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:body>",
    para("A Study of Headings Made by Hand", bold = TRUE, centred = TRUE),
    para("Jane Doe", centred = TRUE),
    para("Abstract", bold = TRUE),
    para("The abstract's own text is one sentence long."),
    para("Introduction", style = "Heading2"),
    para("The introduction is not part of the abstract, although its heading has a lower level."),
    para("Method", centred = TRUE),
    para("Forty people took part in the study, which lasted an hour."),
    para("Results", bold = TRUE),
    para("The effect was large and in the direction that was predicted."),
    para("A whole sentence in bold, which is too long to be a heading because it ends in a full stop.", bold = TRUE),
    para("Daftar Pustaka", bold = TRUE),
    para("Doe, J. (2020). A first article about headings. Journal of Tests, 1(2), 3-4."),
    para("Smith, J. (2021). A second article about headings. Journal of Tests, 2(3), 5-6."),
    "</w:body></w:document>"
  ), file.path(tmp, "word", "document.xml"))
  writeLines(paste0(
    "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:style w:styleId=\"Heading2\" w:type=\"paragraph\"><w:name w:val=\"heading 2\"/></w:style>",
    "</w:styles>"
  ), file.path(tmp, "word", "styles.xml"))
  out <- withr::local_tempfile(fileext = ".docx")
  old_wd <- getwd()
  setwd(tmp)
  utils::zip(out, list.files(".", recursive = TRUE), flags = "-q")
  setwd(old_wd)

  p <- .docx_to_bibr12(out)
  expect_equal(p$info$input_format, "docx")
  expect_equal(p$info$title, "A Study of Headings Made by Hand")
  # the abstract ends at the next heading, whatever its level
  expect_equal(p$info$abstract, "The abstract's own text is one sentence long.")
  expect_true(all(c("Introduction", "Method", "Results") %in% p$section$header))
  # the author's line above the abstract and the bold sentence are text
  expect_false(any(grepl("Jane Doe|whole sentence", p$section$header)))
  expect_true(any(grepl("whole sentence in bold", p$text$text)))
  # the reference list under its Indonesian heading
  expect_equal(nrow(p$bib), 2)
})

test_that("a reference list's heading is recognised in other languages", {
  for (h in c("References", "REFERENCES CITED", "Daftar Pustaka", "Kaynak\u00e7a", "Bibliographie",
              "Literaturverzeichnis", "\u53c2\u8003\u6587\u732e", "\u0421\u043f\u0438\u0441\u043e\u043a \u043b\u0438\u0442\u0435\u0440\u0430\u0442\u0443\u0440\u044b")) {
    expect_equal(.blk_heading_kind(h), "references", info = h)
  }
  expect_equal(.blk_heading_kind("Abstrak"), "abstract")
  expect_equal(.blk_heading_kind("Kata Kunci:"), "keywords")
  expect_true(is.na(.blk_heading_kind("Pendahuluan")))
})

test_that("a search without namespaces gives what xml2's own search gives", {
  doc <- .xml_read_plain(txt = "<w:a xmlns:w=\"urn:x\"><w:b w:val=\"1\"/><w:b w:val=\"2\"><w:c/></w:b></w:a>")
  expect_equal(xml2::xml_attr(.xml_all(doc, ".//b"), "w-val"), c("1", "2"))
  expect_equal(xml2::xml_attr(.xml_first(doc, ".//b[c]"), "w-val"), "2")
  expect_s3_class(.xml_first(doc, ".//none"), "xml_missing")
  expect_length(.xml_all(doc, ".//none"), 0)
})

test_that("a reference list is found under a list item, in a table and under subheadings", {
  n_refs <- function(blocks) {
    xml <- xml2::read_xml(.jats_from_blocks(blocks, list(title = "A title that is long enough")))
    list(refs = length(.xml_all(xml, "//ref")), xml = xml)
  }
  ref1 <- "Doe, J. (2020). A first article about headings. Journal of Tests, 1, 3-4."
  ref2 <- "Smith, J. (2021). A second article about headings. Journal of Tests, 2, 5-6."
  text <- .blk_p("A paragraph of the body that is not a reference at all.")

  # the heading is the last item of a numbered list
  items <- list(type = "list", ordered = TRUE, items = list("A point of the conclusion", "References"))
  r <- n_refs(list(.blk_h("Conclusion", 1L), text, items, .blk_p(ref1), .blk_p(ref2)))
  expect_equal(r$refs, 2)
  expect_equal(xml2::xml_text(.xml_all(r$xml, "//list-item")), "A point of the conclusion")

  # the list is a table with the number in the first column; a table
  # without years after it stays in the paper
  refs_table <- .blk_table(list(c("[1]", ref1), c("[2]", ref2)))
  other_table <- .blk_table(list(c("Group", "Mean"), c("A", "1.5")))
  r <- n_refs(list(.blk_h("Method", 1L), text, .blk_h("References", 1L), refs_table, other_table))
  expect_equal(r$refs, 2)
  expect_false(grepl("[1]", xml2::xml_text(.xml_first(r$xml, "//ref")), fixed = TRUE))
  expect_length(.xml_all(r$xml, "//table-wrap"), 1)

  # the list is divided under subheadings; the section after it is not
  r <- n_refs(list(.blk_h("References", 1L), .blk_h("Journals", 1L), .blk_p(ref1),
                   .blk_h("Books", 1L), .blk_p(ref2), .blk_h("Appendix", 1L), text))
  expect_equal(r$refs, 2)
  expect_equal(xml2::xml_text(.xml_all(r$xml, "//sec/title")), "Appendix")

  # a footnote placed after the list is still a footnote
  r <- n_refs(list(.blk_h("References", 1L), .blk_p(ref1), .blk_note("The text of a footnote.", "1")))
  expect_equal(r$refs, 1)
  expect_length(.xml_all(r$xml, "//fn"), 1)
})

test_that("a paragraph in the title style below the text is a heading", {
  blocks <- list(list(type = "title", text = "The Title of the Paper"), .blk_p("Text of the paper."),
                 list(type = "title", text = "References"), .blk_p("Doe, J. (2020). An article."))
  out <- .word_hand_headings(blocks)
  expect_equal(vapply(out, \(b) b$type, ""), c("title", "p", "h", "p"))
})

test_that("a web address after a character outside the basic plane is put back in its place", {
  tei <- withr::local_tempfile(fileext = ".xml")
  writeLines(enc2utf8(paste0(
    "<TEI xmlns=\"http://www.tei-c.org/ns/1.0\"><text><body><div><p>The letter \U0001d6fd and \U0001d6fc, ",
    "see <ref type=\"url\" target=\"https://osf.io/abc12\">https://osf.io/abc12</ref> for the data.</p>",
    "</div></body></text></TEI>")), tei, useBytes = TRUE)
  xml <- .xml_read_grobid(tei, pdf_repairs = FALSE)
  expect_equal(xml2::xml_attr(.xml_first(xml, "//ref"), "target"), "https://osf.io/abc12")
  expect_equal(xml2::xml_text(.xml_first(xml, "//ref")), "https://osf.io/abc12")
})

test_that("bold or italic that is switched off is not read as on (I-14)", {
  run <- function(prop) paste0("<w:r><w:rPr>", prop, "</w:rPr><w:t>word</w:t></w:r>")
  txt <- paste0(
    "<w:body xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">",
    "<w:p>", run("<w:b/>"), "</w:p>",
    "<w:p>", run("<w:b w:val=\"true\"/>"), "</w:p>",
    "<w:p>", run("<w:b w:val=\"off\"/>"), "</w:p>",
    "<w:p>", run("<w:b w:val=\"0\"/>"), "</w:p>",
    "<w:p>", run("<w:b w:val=\"false\"/>"), "</w:p>",
    "<w:p>", run("<w:i w:val=\"off\"/>"), "</w:p>",
    "<w:p>", run("<w:i w:val=\"none\"/>"), "</w:p>",
    "<w:p>", run(""), "</w:p>",
    "</w:body>"
  )
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(txt, f)
  body <- .xml_read_plain(f)
  ps <- xml2::xml_find_all(body, "./p")
  obs <- vapply(ps, .word_inline, "")
  expect_equal(obs, c("<bold>word</bold>", "<bold>word</bold>", rep("word", 6)))

  # the same rule where headings are detected
  b <- function(val) xml2::xml_find_first(ps[[val]], "./r/rPr/b")
  expect_true(.word_on(b(1)))
  expect_false(.word_on(b(3)))
  expect_true(is.na(.word_on(b(8))))
})

# A Word file whose body is `body` (w:body content), built on the Zotero
# fixture's other parts, as `read - a synthetic .docx` does
synthetic_docx <- function(body) {
  skip_if_not(file.exists(docxfile("zotero_citations.docx")), "fixture not present")
  tmp <- withr::local_tempdir(.local_envir = parent.frame())
  utils::unzip(docxfile("zotero_citations.docx"), exdir = tmp)
  ns <- "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\""
  doc <- paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?><w:document ", ns,
                "><w:body>", body, "</w:body></w:document>")
  writeLines(doc, file.path(tmp, "word", "document.xml"), useBytes = TRUE)
  out <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
  withr::with_dir(tmp, utils::zip(out, list.files(".", recursive = TRUE), flags = "-q"))
  out
}

test_that("fallback reference parser: a reference that ends in a DOI link or a web address keeps its fields (#766)", {
  dash <- "–"
  r <- .fallback_parse_one_reference(paste0(
    "MacLeod, C. M. (1991). Half a century of research on the Stroop effect: An integrative review. ",
    "Psychological Bulletin, 109(2), 163", dash, "203. https://doi.org/10.1037/0033-2909.109.2.163"))
  expect_equal(r$authors[[1]]$family, "MacLeod")
  expect_equal(r$authors[[1]]$given, "C. M.")
  expect_equal(r$year, "1991")
  expect_equal(r$title, "Half a century of research on the Stroop effect: An integrative review")
  expect_equal(r$source, "Psychological Bulletin")
  expect_equal(c(r$volume, r$issue, r$fpage, r$lpage), c("109", "2", "163", "203"))
  expect_equal(r$doi, "10.1037/0033-2909.109.2.163")
  expect_true(is.na(r$url))
  # no pages
  r <- .fallback_parse_one_reference(paste0(
    "Lakens, D. (2013). Calculating and reporting effect sizes to facilitate cumulative science: ",
    "A practical primer for t-tests and ANOVAs. Frontiers in Psychology, 4. https://doi.org/10.3389/fpsyg.2013.00863"))
  expect_equal(r$source, "Frontiers in Psychology")
  expect_equal(r$volume, "4")
  expect_true(is.na(r$fpage))
  expect_equal(r$doi, "10.3389/fpsyg.2013.00863")
  # software: a title and a link
  r <- .fallback_parse_one_reference(
    "Champely, S. (2020). Pwr: Basic functions for power analysis. https://doi.org/10.32614/CRAN.package.pwr")
  expect_equal(r$title, "Pwr: Basic functions for power analysis")
  expect_true(is.na(r$source))
  expect_equal(r$doi, "10.32614/CRAN.package.pwr")
  # commas in the journal's name, three authors, no volume
  r <- .fallback_parse_one_reference(paste0(
    "Hortensius, R., Schutter, D. J. L. G., & Gelder, B. de. (2016). Personal distress, but not sympathy, ",
    "predicts the negative influence of bystanders on responding to an emergency. ",
    "Cognitive, Affective, & Behavioral Neuroscience. https://doi.org/10.3758/s13415-014-0326-3"))
  expect_equal(vapply(r$authors, `[[`, "", "family"), c("Hortensius", "Schutter", "Gelder"))
  expect_equal(r$title, "Personal distress, but not sympathy, predicts the negative influence of bystanders on responding to an emergency")
  expect_equal(r$source, "Cognitive, Affective, & Behavioral Neuroscience")
  # a web address that is not a DOI, a bare DOI, and the form from before
  r <- .fallback_parse_one_reference("Doe, J. (2019). A web page about things. Some Site. https://example.org/things")
  expect_equal(r$source, "Some Site")
  expect_true(is.na(r$doi))
  expect_equal(r$url, "https://example.org/things")
  r <- .fallback_parse_one_reference("Roe, R. (2018). A report. doi:10.1000/xyz123.")
  expect_equal(r$title, "A report")
  expect_equal(r$doi, "10.1000/xyz123")
  r <- .fallback_parse_one_reference("Smith, A. B., & Jones, C. (2001). A study of tests. Test Journal, 3(1), 1-10.")
  expect_equal(c(r$source, r$volume, r$issue, r$fpage, r$lpage), c("Test Journal", "3", "1", "1", "10"))
  # not a reference: only the text is kept
  r <- .fallback_parse_one_reference("Some words without a year")
  expect_true(is.na(r$title))
  expect_equal(r$raw_text, "Some words without a year")
})

test_that("read - a Zotero .docx: each citation is a cross-reference to its reference (#767)", {
  p <- read(docxfile("zotero_citations.docx"))
  x <- p$xref[p$xref$xref_type == "bib", ]
  expect_equal(nrow(x), 3)
  expect_setequal(x$target_id, p$bib$bib_id)
  # the citation's text as shown, not the field's instruction
  expect_false(any(grepl("ZOTERO|CSL_CITATION", p$text$text)))
  expect_equal(module_run(p, "ref_consistency")$traffic_light, "green")
})

test_that("read - a Mendeley .docx: each citation is a cross-reference to its reference (#767)", {
  p <- read(docxfile("mendeley_citations.docx"))
  # the first paragraph, with the first citation, is read as the title
  x <- p$xref[p$xref$xref_type == "bib", ]
  expect_equal(nrow(x), 3)
  expect_setequal(x$target_id, p$bib$bib_id[-1])
  expect_match(x$contents[1], "Seo, 2019")
})

test_that(".docx_cite_author_year: citations by author and year become cross-references (#767)", {
  refs <- .fallback_parse_reference_list(c(
    "Hortensius, R., Schutter, D. J. L. G., & Gelder, B. de. (2016). Personal distress. Cognitive, Affective, & Behavioral Neuroscience. https://doi.org/10.3758/s13415-014-0326-3",
    "Long, B., & Konkle, T. (2017). A familiar-size Stroop effect. Cognition, 168, 234-242.",
    "Konkle, T. (2017a). Another paper. Journal, 1, 1-2."))
  blocks <- list(
    .blk_p("Interference arises (Long &amp; Konkle, 2017)."),
    .blk_p("Used in an emergency (Hortensius et al., 2016). Long and Konkle (2017) agree; Konkle (2017a) too (see Smith, 2017; Long &amp; Konkle, 2017)."),
    .blk_p("The year alone (2017), Long (2016) and MacLeod (1991) are not cited."),
    .blk_h("Long (2017) in a heading", 2L),
    .blk_list(list("in a list (Konkle, 2017a)", "not here")))
  out <- .docx_cite_author_year(blocks, refs)
  xref <- function(rid, text) sprintf("<xref ref-type=\"bibr\" rid=\"%s\">%s</xref>", rid, text)
  expect_equal(out[[1]]$text, paste0("Interference arises (", xref("r2", "Long &amp; Konkle, 2017"), ")."))
  expect_equal(out[[2]]$text, paste0(
    "Used in an emergency (", xref("r1", "Hortensius et al., 2016"), "). ",
    xref("r2", "Long and Konkle (2017)"), " agree; ", xref("r3", "Konkle (2017a)"), " too (",
    xref("r2", "see Smith, 2017; Long &amp; Konkle, 2017"), ")."))
  # a wrong year is not a citation, nor is a year alone or a heading
  expect_equal(out[[3]]$text, blocks[[3]]$text)
  expect_equal(out[[4]]$text, blocks[[4]]$text)
  expect_equal(out[[5]]$items[[1]], paste0("in a list (", xref("r3", "Konkle, 2017a"), ")"))
  expect_equal(out[[5]]$items[[2]], "not here")
  # nothing to match on: the blocks come back as they were
  expect_equal(.docx_cite_author_year(blocks, list(list(authors = list(), year = NA_character_))), blocks)
})

test_that(".blk_reference_list_end: the list ends at its last reference; captions and statements after it are not references", {
  expect_equal(.blk_is_reference_entry(c(
    "Long, B. (2017). A title. Cognition, 168, 234-242.", "Smith, J. (n.d.). A page.", "Doe, J. (in press). Title.",
    "A report. https://doi.org/10.1234/abc", "Table 1. Descriptive statistics for 2010 to 2020",
    "Figure 2: Ratings across Terwee et al. (2007) criteria.", "Appendix A: Call for research proposals for 2025",
    "Note. M = mean.", "Competing interests The authors declare none.")),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  refs <- list("Long, B. (2017). A title. Cognition, 168, 234-242.", "Silk, J. B. (2002). Another. Behaviour, 139, 421-446.")
  expect_equal(.blk_reference_list_end(c(refs, list("Table 1", "Descriptive Statistics", "Note. M = mean."))), 2L)
  expect_equal(.blk_reference_list_end(list("Table 1", "Note. M = mean.")), 0L)
  # a reference without a year (software, a web page) right after the list:
  # its parts are separated by full stops, or it has a part in brackets
  numbered <- list("16. Smith J. A title. Journal. 2020;1:1-2.", "17. Doe J. Another. Journal. 2021;2:3-4.",
                   "18. Chang W, et al. shiny: Web Application Framework for R. R package documentation. Available from: https://x.org/",
                   "19. DHIS2. DHIS2 documentation. Oslo: University of Oslo.", "Table 1. Characteristics")
  expect_equal(.blk_reference_list_end(numbered), 4L)
  expect_equal(.blk_reference_list_end(c(refs, list("OSF. Accessed March 14. https://osf.io/", "Table 1"))), 3L)
  expect_equal(.blk_reference_list_end(c(refs, list(
    "the International Classification of Functioning (ICF): Exposure draft. World Health Organization.", "Figure 1"))), 3L)
  # prose, a note and a statement are not references, even with brackets
  expect_equal(.blk_reference_shaped(c(
    "Texts were translated with the help of ChatGPT (GPT-5 and GPT4) to ensure consistency.",
    "Note. BMI = Body Mass Index; DSD = Differences in Sex Development.",
    "Competing interests The authors declare none.")), c(FALSE, FALSE, FALSE))
  # a web address further down does not stretch the list
  expect_equal(.blk_reference_list_end(c(refs, list("Contact: the authors", "https://sites.google.com/view/x"))), 2L)
})

test_that(".jats_from_blocks and .docx_reference_blocks: what follows the reference list stays in the paper", {
  blocks <- list(
    .blk_h("Introduction", 1L), .blk_p("Text."),
    .blk_h("References", 1L),
    .blk_p("Long, B. (2017). A title. Cognition, 168, 234-242."),
    .blk_p("Silk, J. B. (2002). Another. Behaviour, 139, 421-446."),
    .blk_p("Table 1. Participant characteristics (N = 43)."),
    .blk_p("Figure 1. The design of the study."))
  jats <- .jats_from_blocks(blocks)
  x <- xml2::read_xml(jats)
  expect_length(xml2::xml_find_all(x, "//ref-list/ref"), 2)
  expect_match(xml2::xml_text(xml2::xml_find_first(x, "//body")), "Table 1. Participant characteristics")
  expect_equal(.docx_reference_blocks(blocks), 4:5)
  # with a citation manager's references and nothing under the heading that
  # looks like a reference, nothing there is taken for a reference
  jats <- .jats_from_blocks(blocks[-(4:5)], list(extra_refs = list("<ref id=\"r1\"><element-citation/></ref>")))
  x <- xml2::read_xml(jats)
  expect_length(xml2::xml_find_all(x, "//ref-list/ref"), 1)
  expect_match(xml2::xml_text(xml2::xml_find_first(x, "//body")), "Figure 1. The design")
})

test_that(".docx_cite_author_year: a citation that crosses bold text or a link gives well-formed XML", {
  refs <- .fallback_parse_reference_list(c(
    "Long, B., & Konkle, T. (2017). A familiar-size Stroop effect. Cognition, 168, 234-242.",
    "Silk, J. B. (2002). Using the F-word in primatology. Behaviour, 139, 421-446."))
  xref <- function(rid, text) sprintf("<xref ref-type=\"bibr\" rid=\"%s\">%s</xref>", rid, text)
  cite <- function(text) .docx_cite_author_year(list(.blk_p(text)), refs)[[1]]$text
  well_formed <- function(text) {
    expect_no_error(xml2::read_xml(paste0("<p>", text, "</p>")))
  }
  # the bracket is bold, the citation is not (umzsk_v1): the closing tag stays outside
  out <- cite("limits<bold> (</bold>Long &amp; Konkle, 2017). More")
  expect_equal(out, paste0("limits<bold> (</bold>", xref("r1", "Long &amp; Konkle, 2017"), "). More"))
  # bold ends inside the citation (yvs2j_v1): closed before it, opened again inside
  out <- cite("<bold>Scale (DBT-WCCL</bold>; Long &amp; Konkle, 2017)")
  expect_equal(out, paste0("<bold>Scale (</bold>", xref("r1", "<bold>DBT-WCCL</bold>; Long &amp; Konkle, 2017"), ")"))
  well_formed(out)
  # a link begins inside the citation and ends after it (Paperpile, vgwqt_v2):
  # closed at the citation's end, opened again after it
  out <- cite("friends (e.g., <ext-link href=\"a\">Silk, 2002</ext-link>; but see <ext-link href=\"b\">Long &amp; Konkle, 2017)</ext-link> next")
  expect_equal(out, paste0(
    "friends (", xref("r2 r1", "e.g., <ext-link href=\"a\">Silk, 2002</ext-link>; but see <ext-link href=\"b\">Long &amp; Konkle, 2017</ext-link>"),
    "<ext-link href=\"b\">)</ext-link> next"))
  well_formed(out)
  # brackets inside a link's address are not a citation
  text <- "see <ext-link href=\"https://x.org/a_(Silk_2002)\">a page</ext-link>"
  expect_equal(cite(text), text)
})

test_that("read - a .docx whose citation crosses bold text is read (six of 270 Word preprints were not)", {
  r_ <- function(text, bold = FALSE) {
    paste0("<w:r>", if (bold) "<w:rPr><w:b/></w:rPr>", "<w:t xml:space=\"preserve\">", text, "</w:t></w:r>")
  }
  p_ <- function(..., style = NULL) {
    paste0("<w:p>", if (!is.null(style)) sprintf("<w:pPr><w:pStyle w:val=\"%s\"/></w:pPr>", style), ..., "</w:p>")
  }
  out <- synthetic_docx(paste0(
    p_(r_("A Manuscript Without Fields"), style = "Title"),
    p_(r_("Introduction"), style = "Heading1"),
    p_(r_("The Stroop Checklist (SC", bold = TRUE), r_("; Long &amp; Konkle, 2017) was used.")),
    p_(r_("References"), style = "Heading1"),
    p_(r_("Long, B., &amp; Konkle, T. (2017). A familiar-size Stroop effect. Cognition, 168, 234-242."))
  ))
  p <- .docx_to_bibr12(out)
  expect_equal(nrow(p$bib), 1)
  expect_equal(sum(p$xref$xref_type == "bib"), 1)
})

test_that("read - a .docx with a citation manager and a reference list no field marks lists each reference once", {
  zot <- function(family, title, year) {
    paste0("ADDIN ZOTERO_ITEM CSL_CITATION {\"citationItems\":[{\"itemData\":{\"type\":\"article-journal\",\"title\":\"",
           title, "\",\"author\":[{\"family\":\"", family, "\",\"given\":\"A\"}],\"issued\":{\"date-parts\":[[", year, "]]}}}]}")
  }
  field <- function(family, title, year) {
    paste0("<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\">", zot(family, title, year),
           "</w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r>",
           "<w:r><w:t>(", family, ", ", year, ")</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>")
  }
  p_ <- function(..., style = NULL) {
    paste0("<w:p>", if (!is.null(style)) sprintf("<w:pPr><w:pStyle w:val=\"%s\"/></w:pPr>", style), ..., "</w:p>")
  }
  t_ <- function(text) paste0("<w:r><w:t xml:space=\"preserve\">", text, "</w:t></w:r>")
  out <- synthetic_docx(paste0(
    p_(t_("A Manuscript"), style = "Title"),
    p_(t_("Introduction"), style = "Heading1"),
    p_(t_("Interference arises "), field("Long", "A familiar-size Stroop effect", 2017), t_(" and more "),
       field("Silk", "Using the F-word in primatology", 2002), t_(".")),
    p_(t_("References"), style = "Heading1"),
    # typed by hand (or a Mendeley Cite list, which no field marks): two
    # entries the manager has, one it does not
    p_(t_("Long, A. (2017). A familiar-size Stroop effect. Cognition, 168, 234-242.")),
    p_(t_("Nosek, B. A. (2015). Promoting an open research culture. Science, 348, 1422-1425.")),
    p_(t_("Silk, A. (2002). Using the F-word in primatology. Behaviour, 139, 421-446."))
  ))
  p <- .docx_to_bibr12(out)
  expect_equal(nrow(p$bib), 3)
  expect_setequal(p$bib$title, c("A familiar-size Stroop effect", "Using the F-word in primatology",
                                 "Promoting an open research culture"))
  expect_equal(sum(p$xref$xref_type == "bib"), 2)
})

test_that("read - a .docx without citation fields: references under the heading are parsed, citations found (#766, #767)", {
  p_ <- function(text, style = NULL) {
    paste0("<w:p>", if (!is.null(style)) sprintf("<w:pPr><w:pStyle w:val=\"%s\"/></w:pPr>", style),
           "<w:r><w:t xml:space=\"preserve\">", text, "</w:t></w:r></w:p>")
  }
  out <- synthetic_docx(paste0(
    p_("A Manuscript Without Fields", "Title"),
    p_("Introduction", "Heading1"),
    p_("Stroop-like interference arises for familiar size (Long &amp; Konkle, 2017)."),
    p_("Hortensius et al. (2016) studied bystanders. A result was significant (p = 0.03)."),
    p_("References", "Heading1"),
    p_(paste0("Hortensius, R., Schutter, D. J. L. G., &amp; Gelder, B. de. (2016). Personal distress, but not sympathy, ",
              "predicts the negative influence of bystanders on responding to an emergency. Cognitive, Affective, ",
              "&amp; Behavioral Neuroscience. https://doi.org/10.3758/s13415-014-0326-3")),
    p_(paste0("Long, B., &amp; Konkle, T. (2017). A familiar-size Stroop effect in the absence of basic-level recognition. ",
              "Cognition, 168, 234–242. https://doi.org/10.1016/j.cognition.2017.06.025"))
  ))
  p <- .docx_to_bibr12(out)
  expect_equal(nrow(p$bib), 2)
  expect_equal(p$bib$title, c(
    "Personal distress, but not sympathy, predicts the negative influence of bystanders on responding to an emergency",
    "A familiar-size Stroop effect in the absence of basic-level recognition"))
  expect_equal(p$bib$doi, c("10.3758/s13415-014-0326-3", "10.1016/j.cognition.2017.06.025"))
  expect_equal(p$bib$year, c(2016L, 2017L))
  x <- p$xref[p$xref$xref_type == "bib", ]
  expect_equal(nrow(x), 2)
  expect_setequal(x$contents, c("Long & Konkle, 2017", "Hortensius et al. (2016)"))
  expect_setequal(x$target_id, p$bib$bib_id)
  # the reference list is not also body text
  expect_equal(sum(grepl("Behavioral Neuroscience", p$text$text)), 1)
  expect_equal(module_run(p, "ref_consistency")$traffic_light, "green")
})

test_that(".docx_reference_blocks: the entries under the references heading, up to the next heading of its level", {
  blocks <- list(.blk_h("Results", 1L), .blk_p("text"), .blk_h("References", 1L), .blk_p("A (2001). B."),
                 .blk_h("Journals", 2L), .blk_list(list("C (2002). D.")), .blk_fig("a figure"),
                 .blk_h("Appendix", 1L), .blk_p("more"))
  expect_equal(.docx_reference_blocks(blocks), c(4L, 6L))
  expect_equal(.docx_reference_blocks(blocks[1:2]), integer(0))
  expect_equal(.docx_reference_blocks(list(.blk_h("References", 1L))), integer(0))
})

test_that("fallback reference parser: a title that ends in a question or exclamation mark keeps its journal apart (#858)", {
  r <- .fallback_parse_one_reference(paste0(
    "Job, V., Dweck, C. S., & Walton, G. M. (2010). Ego depletion: Is it all in your head? ",
    "Psychological Science, 21(11), 1686-1693. https://doi.org/10.1177/0956797610384745"))
  expect_equal(r$title, "Ego depletion: Is it all in your head?")
  expect_equal(r$source, "Psychological Science")
  expect_equal(c(r$volume, r$issue, r$fpage, r$lpage), c("21", "11", "1686", "1693"))
  r <- .fallback_parse_one_reference("Roe, R. (2015). Is it real? Yes! Journal of Tests, 3, 1-9.")
  expect_equal(r$title, "Is it real? Yes!")
  expect_equal(r$source, "Journal of Tests")
  # a question mark inside a title that a full stop ends is part of the title
  r <- .fallback_parse_one_reference("Roe, R. (2015). Is it real? A test of things. Journal of Tests, 3, 1-9.")
  expect_equal(r$title, "Is it real? A test of things")
  expect_equal(r$source, "Journal of Tests")
  # without a volume or a page (not an article) the title is left whole
  r <- .fallback_parse_one_reference("Roe, R. (2015). What now? A guide to things.")
  expect_equal(r$title, "What now? A guide to things")
})
