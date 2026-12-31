fmt <- function(name) test_path("fixtures", "formats", name)

test_that(".xml_format", {
  expect_equal(.xml_format(demofile("xml"))$format, "tei")
  expect_equal(.xml_format(fmt("apa.xml"))$format, "jats")
  expect_equal(.xml_format(fmt("published.cermine.xml"))$format, "jats")
  expect_equal(.xml_format(fmt("jats_cases.xml"))$format, "jats")
  expect_match(.xml_format(fmt("jats_cases.xml"))$doctype, "JATS")
  expect_equal(.xml_format(fmt("elsevier_cases.xml"))$format, "elsevier")
  expect_equal(.xml_format(fmt("wiley_cases.xml"))$format, "wiley")

  other <- withr::local_tempfile(fileext = ".xml")
  writeLines("<?xml version=\"1.0\"?><!-- <article> --><dataset><a/></dataset>", other)
  f <- .xml_format(other)
  expect_equal(f$format, "unknown")
  expect_equal(f$root, "dataset")
  expect_error(.read_xml_fulltext(other), "first element is <dataset>")
  expect_warning(read(other), "not an XML format metacheck reads")
})

test_that("read - JATS wrapped in efetch's <pmc-articleset> (#741)", {
  wrapped <- withr::local_tempfile(fileext = ".xml")
  xml <- readLines(fmt("jats_cases.xml"))
  decl <- grepl("^<\\?xml", xml)
  writeLines(c(xml[decl], "<pmc-articleset>", xml[!decl], "</pmc-articleset>"), wrapped)

  expect_equal(.xml_format(wrapped)$format, "jats")
  p <- read(wrapped)
  expect_true(.is_paper(p))
  expect_equal(p$author$family, c("Smith", "Jones"))
  expect_equal(p$bib$bib_type[1:2], c("journal_article", "book"))
})

test_that("read - JATS: publication-type=\"article-journal\" is a journal article (#740)", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><article-meta><title-group>",
    "<article-title>Test</article-title></title-group></article-meta></front>",
    "<back><ref-list><ref id=\"r1\"><element-citation publication-type=\"article-journal\">",
    "<person-group person-group-type=\"author\"><name><surname>Lee</surname>",
    "<given-names>D</given-names></name></person-group>",
    "<article-title>An earlier study</article-title><source>Earlier Journal</source>",
    "<year>2020</year><volume>10</volume><fpage>11</fpage><lpage>20</lpage>",
    "</element-citation></ref></ref-list></back></article>"), f)

  p <- read(f)
  expect_equal(p$bib$bib_type, "journal_article")
})

test_that(".jats_table_grid: the cells of a table, with spans filled in, and the markup made from them", {
  table <- xml2::read_xml(paste0(
    "<table><thead><tr><th rowspan=\"2\">Group</th><th colspan=\"2\">Score &amp; <italic>SD</italic></th></tr>",
    "<tr><th>M</th><th>  SD  </th></tr></thead>",
    "<tbody><tr><td>A</td><td>p &lt; .05</td><td/></tr></tbody></table>"))
  grid <- .jats_table_grid(table, character(0))
  expect_equal(grid, list(c("Group", "Score & SD", "Score & SD"), c("Group", "M", "SD"), c("A", "p < .05", "")))
  expect_equal(.jats_table_tei(table, character(0)), paste0(
    "<table><row><cell>Group</cell><cell>Score &amp; SD</cell><cell>Score &amp; SD</cell></row>",
    "<row><cell>Group</cell><cell>M</cell><cell>SD</cell></row>",
    "<row><cell>A</cell><cell>p &lt; .05</cell><cell></cell></row></table>"))
  expect_equal(.jats_table_grid(xml2::read_xml("<table/>"), character(0)), list())
  expect_equal(.jats_table_tei(xml2::read_xml("<table/>"), character(0)), "")
})

test_that("read - JATS: the text of a structured reference has a space between given name and surname", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><article-meta><title-group>",
    "<article-title>Test</article-title></title-group></article-meta></front>",
    "<back><ref-list><ref id=\"r1\"><element-citation publication-type=\"journal\">",
    "<person-group person-group-type=\"author\"><name><surname>Smith</surname>",
    "<given-names>Doug M.</given-names></name><name><surname>O'Brien &amp; Sons</surname>",
    "<given-names>Rosie</given-names></name><collab>The Team</collab></person-group>",
    "<article-title>An earlier study</article-title><source>Earlier Journal</source>",
    "<year>2020</year><volume>10</volume></element-citation></ref></ref-list></back></article>"), f)

  p <- read(f)
  ref_text <- p$text$text[nrow(p$text)]
  expect_match(ref_text, "Doug M. Smith, Rosie O'Brien & Sons, The Team. (2020). An earlier study", fixed = TRUE)
})

test_that("read - JATS: the older NLM citation-type is read as the publication type", {
  ref <- function(attr) {
    xml2::read_xml(sprintf(paste0(
      '<ref id="r1"><citation %s><person-group person-group-type="author">',
      '<name><surname>Smith</surname><given-names>J</given-names></name></person-group>',
      '<article-title>A title</article-title><source>Psychological Science</source>',
      '<year>2010</year></citation></ref>'), attr))
  }
  # a journal article without a volume: only the type says it is one
  expect_match(.jats_bibl(ref('citation-type="journal"'), "b0"),
               '<title level="j">Psychological Science</title>', fixed = TRUE)
  expect_match(.jats_bibl(ref('publication-type="journal"'), "b0"),
               '<title level="j">Psychological Science</title>', fixed = TRUE)
})

test_that("read - JATS", {
  p <- read(fmt("jats_cases.xml"))
  expect_true(.is_paper(p))
  expect_true(paper_validate(p))
  expect_equal(p$paper_id, "jats_cases")

  # metadata, from the front matter
  info <- p$info
  # a named entity (&mdash;) is kept; the subtitle is part of the title
  expect_equal(info$title, "Reading publisher XML\u2014a test: Cases from many publishers")
  expect_equal(info$doi, "10.1234/jtc.2026.001")
  expect_equal(info$journal, "Journal of Test Cases")
  expect_equal(c(info$volume, info$issue, info$first_page, info$last_page),
               c("12", "2", "101", "120"))
  expect_equal(info$published_date, "2026-03-05")
  expect_equal(info$pmid, "12345678")
  expect_equal(info$license_url, "https://creativecommons.org/licenses/by/4.0/")
  expect_equal(info$input_format, "jats")
  expect_equal(info$file_name, "jats_cases.xml")
  expect_equal(unlist(info$keywords), c("JATS", "testing"))
  # the abstract, not the teaser
  expect_equal(info$abstract, "We tested whether p values are read.")

  # statements: in the front matter, the author notes, and a top-level
  # section whose whole heading is a statement heading
  expect_match(info$funding_statement, "Test Foundation")
  expect_match(info$data_availability, "osf.io/abcde")
  expect_match(info$coi_statement, "no competing interests")
  types <- p$section$section_type
  expect_true(all(c("funding", "data_availability", "coi", "author_contributions",
                    "acknowledgment", "references") %in% types))
  # "Funding of Public Goods" is a section of the paper, not a statement
  pg <- p$section$section_id[p$section$header %in% "Funding of Public Goods"]
  expect_false(p$section$section_type[pg] == "funding")

  # authors: affiliations by a link and (APA) by the author's own rid; the
  # corresponding author's e-mail from the author notes; no editors
  expect_equal(p$author$family, c("Smith", "Jones"))
  expect_equal(p$author$email[1], "anna.smith@example.org")
  expect_equal(p$author$orcid[1], "https://orcid.org/0000-0002-1825-0097")
  # corresp="yes" on Smith's <contrib> (#739)
  expect_equal(p$author$corresponding, c(TRUE, FALSE))
  expect_equal(nrow(p$affiliation), 2)
  expect_match(p$affiliation$text[1], "^Department of Psychology, Test University, Netherlands$")

  # sections: nested sections are flat; a heading-only section is kept
  # without a text row; "1." is written as "1"
  expect_true(all(c("1 Method", "Participants", "Study 1", "Results") %in% p$section$header))
  expect_false(any(grepl("^>|<head", p$text$text)))
  # text outside any section is the introduction
  expect_equal(p$section$section_type[is.na(p$section$header)], "intro")

  # text: an exponent keeps its ^; a list's items are paragraphs
  expect_true(any(grepl("10^\u22125", p$text$text, fixed = TRUE)))
  expect_true("A second point." %in% p$text$text)

  # cross-references point to their targets; several targets are rows
  x <- p$xref
  expect_equal(sum(x$xref_type == "bib"), 6)
  expect_true(all(!is.na(x$target_id)))
  expect_equal(sort(x$target_id[x$contents == "Smith, 2020; Jones et al., 2019"]), 1:2)
  # "[1-3]", linked at 1 and 3, also cites reference 2
  bib <- x[x$xref_type == "bib", ]
  expect_equal(sort(bib$target_id[bib$contents %in% c("1", "3")]), 1:3)
  expect_true(all(c("table", "figure", "foot") %in% x$xref_type))

  # links: a DOI link gets its address, a link's own text is kept
  expect_true("https://doi.org/10.17605/OSF.IO/XYZ12" %in% p$url$href)
  expect_true(all(c("https://osf.io/abcde/", "https://test.example.org/") %in% p$url$href))

  # references: mixed and element citations; the id on the citation (APA);
  # the year of a reference printed as text only
  b <- p$bib
  expect_equal(nrow(b), 3)
  expect_equal(b$doi[1], "10.1234/tj.2020.1")
  expect_equal(c(b$volume[1], b$issue[1], b$first_page[1], b$last_page[1]),
               c("3", "1", "1", "10"))
  expect_equal(b$bib_type[1:2], c("journal_article", "book"))
  expect_equal(b$authors[2], "Jones, C; Brown, D")
  expect_equal(b$year, c(2020L, 2019L, 2018L))
  expect_equal(b$doi[3], "10.1234/sj.2018.4")
  # the reference text keeps its spaces: the PDF repair "1. 5" -> "1.5" is
  # not applied to publisher text
  expect_true(any(grepl("1\u201310. 10.1234/tj.2020.1", p$text$text, fixed = TRUE)))

  # floats: the table's row and column spans are filled in; its footnote
  # joins the caption; the reviewer's figure is not the article's
  expect_equal(nrow(p$table), 1)
  # the header rows the file marks (thead), joined per column; a cell that
  # spans both header rows is named once
  expect_equal(p$table$contents[[1]][[1]], c("Group", "Age / M", "Age / SD"))
  expect_equal(p$table$header_rows, 1L)
  expect_equal(p$table$contents[[1]][[3]], c("Old", "68.0", "5.4"))
  expect_match(p$table$caption, "^Table 1 Participants a One value was missing\\.$")
  expect_equal(nrow(p$figure), 1)
  expect_equal(p$figure$caption, "Figure 1 Mean scores. Error bars show 95% CIs.")
  expect_equal(p$footnote$type, c("corresp", NA))
  expect_false(any(grepl("reviewer", p$text$text)))

  # statistics
  expect_true(all(c("t", "p") %in% p$eq$lhs))

  expect_equal(p$extraction$producer$name, "jats")
  expect_equal(p$extraction$producer$version, "1.3")
  codes <- vapply(p$extraction$warnings, `[[`, "", "code")
  expect_false("METACHECK_SOURCE_IS_TEI" %in% codes)
})

test_that("read - JATS: a cross-reference to a missing table/figure is kept, not dropped", {
  # rid points at a table-wrap/fig that was never defined (e.g. it only
  # exists in supplementary material, which is excluded on purpose, or the
  # id is simply wrong) -- the xref row must survive with a NA target
  # rather than erroring or vanishing
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><article-meta><title-group>",
    "<article-title>Test</article-title></title-group></article-meta></front>",
    "<body><p>See <xref ref-type=\"table\" rid=\"t99\">Table 1</xref> and ",
    "<xref ref-type=\"fig\" rid=\"f99\">Figure 1</xref>.</p></body></article>"), f)

  p <- read(f)
  expect_true(.is_paper(p))
  expect_equal(nrow(p$table), 0)
  expect_equal(nrow(p$figure), 0)

  x <- p$xref
  expect_equal(sort(x$xref_type), c("figure", "table"))
  expect_true(all(is.na(x$target_id)))
})

test_that("read - JATS: PubMed Central's forms (#743, #744, #745)", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\" ",
    "xmlns:ali=\"http://www.niso.org/schemas/ali/1.0/\">",
    "<front><article-meta><article-id pub-id-type=\"doi\">10.1234/abc</article-id>",
    "<title-group><article-title>Test paper</article-title></title-group>",
    # the licence only in <ali:license_ref>, no xlink:href on <license>
    "<permissions><license><ali:license_ref>https://creativecommons.org/licenses/by/4.0/",
    "</ali:license_ref><license-p>Open access.</license-p></license></permissions>",
    "</article-meta></front>",
    "<body><sec><title>Intro</title><p>Water is H<sub>2</sub>O.</p></sec></body>",
    "<back><fn-group>",
    # a statement's title as the bold first words of its paragraph
    "<fn fn-type=\"other\"><p><bold>Ethics:</bold> Approval was granted by the board.</p></fn>",
    "<fn fn-type=\"other\"><p><bold>Artificial Intelligence</bold>: No AI tools were used.</p></fn>",
    "<fn fn-type=\"other\"><title>Funding</title><p>Funded by X.</p></fn>",
    # bold first words that name no statement stay in the footnote
    "<fn id=\"fn1\"><p><bold>Note:</bold> an ordinary footnote.</p></fn>",
    "</fn-group><ref-list>",
    # tagged parts with nothing between them
    "<ref id=\"r1\"><mixed-citation publication-type=\"journal\">",
    "<name><surname>Rhim</surname><given-names>AD</given-names></name>, ",
    "<name><surname>Mirek</surname><given-names>ET</given-names></name>, ",
    "<etal>et al</etal><article-title>Dissemination of H<sub>2</sub>O</article-title>. ",
    "<source>Cell</source>. <year>2012</year>;<volume>148</volume>:<fpage>349</fpage>. ",
    "<pub-id pub-id-type=\"doi\">10.1016/j.cell.2011.11.025</pub-id>",
    "<pub-id pub-id-type=\"pmid\">22265420</pub-id>",
    "<pub-id pub-id-type=\"pmcid\">PMC3266542</pub-id></mixed-citation></ref>",
    "</ref-list></back></article>"), f)

  p <- read(f)
  expect_equal(p$info$license_url, "https://creativecommons.org/licenses/by/4.0/")

  expect_equal(p$info$ethics_statement, "Approval was granted by the board.")
  expect_equal(p$info$ai_statement, "No AI tools were used.")
  expect_equal(p$info$funding_statement, "Funded by X.")
  expect_true(any(grepl("Note: an ordinary footnote", p$text$text, fixed = TRUE)))

  ref <- p$text$text[grepl("Rhim", p$text$text)]
  expect_equal(ref, paste(
    "Rhim AD, Mirek ET, et al Dissemination of H2O. Cell. 2012;148:349.",
    "10.1016/j.cell.2011.11.025 22265420 PMC3266542"))
  expect_equal(p$bib$doi, "10.1016/j.cell.2011.11.025")
})

test_that("read - JATS: footnotes of type other at the end of the article", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\"><front><article-meta>",
    "<title-group><article-title>End notes</article-title></title-group>",
    "<contrib-group><contrib contrib-type=\"author\"><name><surname>Smith</surname>",
    "<given-names>Anna</given-names></name></contrib></contrib-group>",
    # a note about an author
    "<author-notes><fn fn-type=\"other\"><p>Anna Smith is now in Leiden.</p></fn></author-notes>",
    "</article-meta></front>",
    "<body><sec><title>Intro</title><p>The text.</p></sec></body>",
    "<back><fn-group>",
    # the publisher's form, and PubMed Central's with the label in bold
    "<fn fn-type=\"other\"><title>Authors' Note</title><p>The data are at ",
    "<ext-link xlink:href=\"https://osf.io/epf3x/\">https://osf.io/epf3x/</ext-link>.</p></fn>",
    "<fn fn-type=\"other\"><p><bold>Supplemental Material:</bold> The code is at ",
    "github.com/someone/project.</p></fn>",
    "<fn fn-type=\"other\"><p><bold>ORCID iD:</bold> Anna Smith ",
    "<ext-link xlink:href=\"https://orcid.org/0000-0002-1825-0097\">",
    "https://orcid.org/0000-0002-1825-0097</ext-link></p></fn>",
    # no label in words: a footnote of the text
    "<fn fn-type=\"other\"><label>1</label><p>A numbered remark.</p></fn>",
    "<fn fn-type=\"other\"><p>This article is a direct submission.</p></fn>",
    "</fn-group></back></article>"), f)

  p <- read(f)
  expect_true(paper_validate(p))
  sec_of <- function(words) {
    id <- p$text$section_id[grepl(words, p$text$text, fixed = TRUE)]
    p$section[match(id, p$section$section_id), ]
  }
  note <- sec_of("The data are at")
  expect_equal(note$header, "Authors' Note")
  expect_equal(note$section_type, "appendix")
  supp <- sec_of("The code is at")
  expect_equal(supp$header, "Supplemental Material")
  expect_equal(supp$section_type, "appendix")

  # the links are where the modules look for them
  expect_true(any(grepl("osf.io/epf3x", osf_links(p)$href, fixed = TRUE)))
  expect_true(any(grepl("github.com/someone/project", github_links(p)$href, fixed = TRUE)))

  # footnotes of the text
  expect_true(any(grepl("A numbered remark.", p$text$text, fixed = TRUE)))
  expect_true(any(grepl("This article is a direct submission.", p$text$text, fixed = TRUE)))
  expect_false("1" %in% p$section$header)

  # nothing is left out: the authors' ORCIDs and a note about an author
  expect_equal(sec_of("0000-0002-1825-0097")$header, "ORCID iD")
  leiden <- p$text$text_id[p$text$text == "Anna Smith is now in Leiden."]
  expect_equal(p$footnote$type[p$footnote$text_id == leiden], "other")
})

test_that("read - JATS: every author note is kept, with its type (#972)", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\"><front><article-meta>",
    "<title-group><article-title>Author notes</article-title></title-group>",
    "<contrib-group><contrib contrib-type=\"author\"><name><surname>Smith</surname>",
    "<given-names>Anna</given-names></name>",
    "<bio><title>Anna Smith</title><p>She studies frogs.</p></bio></contrib>",
    "<aff><institution>Test University</institution><corresp>inside@example.org</corresp></aff>",
    "</contrib-group><author-notes>",
    "<corresp id=\"cor1\"><label>*</label>Write to <email>smith@example.org</email></corresp>",
    "<fn fn-type=\"other\"><p>Electronic supplementary material is available online at ",
    "<uri xlink:href=\"https://doi.org/10.6084/m9.figshare.c.4764620\">",
    "https://doi.org/10.6084/m9.figshare.c.4764620</uri>.</p></fn>",
    "<fn fn-type=\"equal\"><p>Both contributed equally.</p></fn>",
    "<fn fn-type=\"present-address\"><p>Present address: Leiden.</p></fn>",
    "<fn fn-type=\"current-aff\"><title>Now at</title><p>Utrecht.</p></fn>",
    "<fn fn-type=\"deceased\"><p>Died in 2025.</p></fn>",
    "<fn fn-type=\"corresp\"><p>Write to Smith.</p></fn>",
    "<fn fn-type=\"edited-by\"><p>Edited by: Eve Handler</p></fn>",
    "<fn custom-type=\"reviewer\"><p>Reviewed by: Rob Judge</p></fn>",
    "<fn><p>A note without a type.</p></fn>",
    "<fn fn-type=\"conflict\"><p>No conflicts exist.</p></fn>",
    "</author-notes></article-meta></front>",
    "<body><sec><title>Intro</title><p>The text.</p></sec></body>",
    # a biography at the end of the article, and one with only a photograph
    "<back><bio><p>Bob Jones is a professor.</p></bio>",
    "<bio><graphic xlink:href=\"photo.jpg\"/></bio></back>",
    # the notes of a peer review are not the article's
    "<sub-article><front-stub><author-notes><fn fn-type=\"other\"><p>Not this one.</p></fn>",
    "</author-notes></front-stub></sub-article></article>"), f)

  p <- read(f)
  expect_true(paper_validate(p))
  note <- p$text$text[match(p$footnote$text_id, p$text$text_id)]
  expect_equal(note, c(
    "Anna Smith: She studies frogs.", "Write to smith@example.org",
    "Electronic supplementary material is available online at https://doi.org/10.6084/m9.figshare.c.4764620.",
    "Both contributed equally.", "Present address: Leiden.", "Now at: Utrecht.",
    "Died in 2025.", "Write to Smith.", "Edited by: Eve Handler", "Reviewed by: Rob Judge",
    "A note without a type.", "Bob Jones is a professor."))
  expect_equal(p$footnote$type, c("bio", "corresp", "other", "equal", "present-address",
                                  "current-aff", "deceased", "corresp", "edited-by",
                                  "reviewer", NA, "bio"))
  expect_equal(p$footnote$label[2], "*")
  # each note is in the text once
  expect_true(all(table(p$text$text)[note] == 1))

  expect_true(any(grepl("figshare.c.4764620", figshare_links(p)$href, fixed = TRUE)))
  # the editor and the reviewer are still contributors, the conflict a statement
  expect_equal(p$contributor$literal, c("Eve Handler", "Rob Judge"))
  expect_match(p$info$coi_statement, "No conflicts exist")

  # the type is metacheck's own: in its paper object, not in a bibr export
  out <- withr::local_tempdir()
  own <- read(paper_write(p, "own", out, schema_version = NULL))
  expect_equal(own$footnote$type, p$footnote$type)
  for (v in c("12.0", "13.0")) {
    json <- jsonlite::read_json(paper_write(p, paste0("v", v), out, schema_version = v))
    expect_length(json$footnote, 12)
    expect_null(json$footnote[[1]]$type)
  }
})

test_that("read - links in the cells of a table are in the url table", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\"><front><article-meta>",
    "<title-group><article-title>Table links</article-title></title-group>",
    "</article-meta></front>",
    "<body><sec><title>Methods</title><p>The text.</p>",
    # a label and no caption, as eLife's key resources table
    "<table-wrap id=\"keyresource\"><label>Key resources table</label><table>",
    "<thead><tr><th>Resource</th><th>Source</th></tr></thead><tbody>",
    "<tr><td>Software</td><td><ext-link xlink:href=\"https://github.com/someone/project\">",
    "the code</ext-link></td></tr>",
    "<tr><td>Data</td><td><ext-link xlink:href=\"https://osf.io/epf3x/\">https://osf.io/epf3x/",
    "</ext-link></td></tr>",
    # a number is no web address
    "<tr><td>Paper</td><td><ext-link ext-link-type=\"pmid\" xlink:href=\"17510286\">17510286",
    "</ext-link></td></tr>",
    "</tbody></table></table-wrap>",
    "<table-wrap id=\"t1\"><label>Table 1</label><caption><p>Scores, see ",
    "<ext-link xlink:href=\"https://zenodo.org/records/123456\">the data</ext-link>.</p></caption>",
    "<table><tbody><tr><td><uri>https://zenodo.org/records/123456</uri></td></tr></tbody></table>",
    "</table-wrap></sec></body></article>"), f)

  p <- read(f)
  expect_true(paper_validate(p))
  key <- p$text$text_id[p$text$text == "Key resources table"]
  expect_equal(p$table$text_id[[1]], key)
  cell <- p$url[p$url$text_id == key, ]
  expect_equal(cell$href, c("https://github.com/someone/project", "https://osf.io/epf3x/"))
  expect_equal(cell$link_text, c("the code", NA))
  expect_true(all(is.na(cell$start)))
  expect_true(any(grepl("someone/project", github_links(p)$href, fixed = TRUE)))
  expect_true(any(grepl("osf.io/epf3x", osf_links(p)$href, fixed = TRUE)))
  # the caption's own link is not listed a second time for the cell
  expect_equal(sum(grepl("zenodo.org/records/123456", p$url$href, fixed = TRUE)), 1)

  # Elsevier's and Wiley's forms are read the same way
  x <- readLines(fmt("elsevier_cases.xml"), warn = FALSE)
  x <- sub("<entry>M</entry>", paste0(
    "<entry>M <ce:inter-ref xlink:href=\"https://github.com/els/cell\" xlink:type=\"simple\">",
    "code</ce:inter-ref></entry>"), x, fixed = TRUE)
  e <- withr::local_tempfile(fileext = ".xml")
  writeLines(x, e)
  expect_true("https://github.com/els/cell" %in% read(e)$url$href)

  x <- readLines(fmt("wiley_cases.xml"), warn = FALSE)
  x <- sub("<entry colname=\"col2\">12.1</entry>", paste0(
    "<entry colname=\"col2\">12.1 <url href=\"https://zenodo.org/records/123456\">data</url></entry>"),
    x, fixed = TRUE)
  w <- withr::local_tempfile(fileext = ".xml")
  writeLines(x, w)
  expect_true("https://zenodo.org/records/123456" %in% read(w)$url$href)
})

test_that("read - JATS: a box with sections, and addresses kept as written", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\"><front><article-meta>",
    "<title-group><article-title>Boxes</article-title></title-group>",
    "</article-meta></front>",
    "<body><sec><title>Intro</title><p>Before the box.</p>",
    "<boxed-text><label>Box 1</label><caption><title>Recommendations</title></caption>",
    "<sec><title>For funders</title><p>Explain the project, see ",
    "<ext-link xlink:href=\"https://doi.org/10.5281/zenodo.16810770\">",
    "https://doi.org/10.5281/zenodo.16810770</ext-link>.</p>",
    "<sec><title>In detail</title><p>A deeper point.</p></sec></sec>",
    "</boxed-text>",
    # a box without sections stays a block of paragraphs
    "<boxed-text><p>A plain box.</p></boxed-text>",
    "<p>After the box, rp2 = .12. The code is at ",
    "<ext-link xlink:href=\"https://github.com/ajrp2/ss_classifier\">",
    "https://github.com/ajrp2/ss_classifier</ext-link> and http://R2.amc.nl.</p>",
    "</sec></body></article>"), f)

  p <- read(f)
  expect_true(paper_validate(p))
  # the box's label and title are its heading
  expect_true(all(c("Box 1 Recommendations", "For funders", "In detail") %in% p$section$header))
  sec_of <- function(words) {
    id <- p$text$section_id[grepl(words, p$text$text, fixed = TRUE)]
    p$section$header[match(id, p$section$section_id)]
  }
  expect_equal(sec_of("Explain the project"), "For funders")
  expect_equal(sec_of("A deeper point."), "In detail")
  expect_equal(sec_of("A plain box."), "Intro")
  expect_true("https://doi.org/10.5281/zenodo.16810770" %in% p$url$href)

  # a statistic is repaired, a web address is not
  after <- p$text$text[grepl("After the box", p$text$text, fixed = TRUE)]
  expect_match(after, paste0("rp", intToUtf8(0xB2), " = .12"), fixed = TRUE)
  expect_true("https://github.com/ajrp2/ss_classifier" %in% p$url$href)
  expect_true(any(grepl("https://github.com/ajrp2/ss_classifier", p$text$text, fixed = TRUE)))
  expect_true(any(grepl("http://R2.amc.nl", p$text$text, fixed = TRUE)))
})

test_that("read - JATS variants: APA and CERMINE", {
  # APA's Journal Archive DTD: ids on the citations, affiliations by the
  # author's rid, figures labelled with a number only
  p <- read(fmt("apa.xml"))
  expect_true(paper_validate(p))
  expect_equal(p$info$doi, "10.1037/emo0001047")
  expect_equal(nrow(p$bib), 78)
  expect_gt(nrow(p$xref), 100)
  expect_true(all(!is.na(p$xref$target_id[p$xref$xref_type == "bib"])))
  expect_equal(nrow(p$affiliation), 2)
  expect_match(p$figure$caption[1], "^Figure 1 ")

  # CERMINE writes JATS without a DOCTYPE
  p <- read(fmt("published.cermine.xml"))
  expect_true(paper_validate(p))
  expect_match(p$info$title, "Inferring Benign and Malicious Envy")
  expect_gt(nrow(p$bib), 50)
})

test_that("read - Elsevier", {
  p <- read(fmt("elsevier_cases.xml"))
  expect_true(.is_paper(p))
  expect_true(paper_validate(p))

  info <- p$info
  expect_equal(info$title, "An Elsevier test article")
  expect_equal(info$doi, "10.1016/j.test.2026.100001")
  expect_equal(info$journal, "Journal of Elsevier Tests")
  expect_equal(info$issn, "1234-5678")
  expect_equal(info$published_date, "2026-06-30")
  expect_equal(info$pmid, "87654321")
  expect_equal(info$input_format, "xml")
  # the author abstract, not the highlights
  expect_equal(info$abstract, "We test reading Elsevier XML.")
  expect_equal(unlist(info$keywords), c("Elsevier", "XML"))
  expect_match(info$data_availability, "osf.io/fghij")
  expect_match(info$coi_statement, "no competing interests")
  expect_match(info$funding_statement, "Example Council")

  # both authors of the group have its affiliation
  expect_equal(p$author$family, c("Lee", "Moss"))
  expect_equal(p$author$email[1], "dana.lee@example.org")
  expect_equal(p$affiliation$author_ids[[1]], 1:2)

  expect_true(all(c("1 Introduction", "2 Method", "2.1 Participants") %in% p$section$header))
  expect_true(any(grepl("t(48) = 2.10, p = .041", p$text$text, fixed = TRUE)))

  x <- p$xref
  expect_equal(sort(x$target_id[x$xref_type == "bib"]), c(1L, 1L, 2L))
  expect_true(all(c("table", "figure") %in% x$xref_type))
  expect_equal(p$url$href, "https://osf.io/fghij/")

  # references: a journal article, a chapter in an edited book, a reference
  # given as text; the printed text is the reference text
  b <- p$bib
  expect_equal(b$bib_type[1:2], c("journal_article", "book_chapter"))
  expect_equal(b$doi[1], "10.1234/ej.2020.10")
  expect_equal(b$container[2], "The Edited Book")
  expect_equal(b$editors[2], "Editor, F.")
  expect_equal(b$year, c(2020L, 2021L, 1999L))
  expect_true("Lee, D., 2020. An earlier study. Earlier Journal 10 (2), 11\u201320." %in% p$text$text)

  # the CALS table's spans
  expect_equal(p$table$contents[[1]][[1]], c("Group", "Score / M", "Score / SD"))
  expect_match(p$table$caption, "Scores range from 1 to 5\\.$")
  # the notes in the header, then the footnote of the text
  expect_equal(p$footnote$type, c("corresp", "edited-by", NA))
  expect_true("Corresponding author." %in% p$text$text)
  expect_equal(p$extraction$producer$name, "elsevier")
})

test_that("read - Elsevier: every author note is kept (#972)", {
  # the notes Elsevier's article DTD allows in the header and at the end
  x <- paste(readLines(fmt("elsevier_cases.xml"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  add <- function(x, before, new) {
    expect_true(grepl(before, x, fixed = TRUE))
    sub(before, paste0(new, before), x, fixed = TRUE)
  }
  x <- add(x, "</ce:author-group>", paste0(
    "<ce:footnote id=\"fnA\"><ce:label>1</ce:label><ce:note-para>These authors contributed ",
    "equally.</ce:note-para></ce:footnote>"))
  x <- sub("<ja:head>", paste0(
    "<ja:head><ce:article-footnote><ce:label>\u2606</ce:label><ce:note-para>The data are at ",
    "<ce:inter-ref xlink:href=\"https://osf.io/epf3x/\">https://osf.io/epf3x/</ce:inter-ref>.",
    "</ce:note-para></ce:article-footnote>"), x, fixed = TRUE)
  x <- add(x, "</ja:tail>", paste0(
    "<ce:biography><ce:link locator=\"fx1\"/><ce:simple-para>Dana Lee is a professor.",
    "</ce:simple-para></ce:biography>"))
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(enc2utf8(x), f, useBytes = TRUE)

  p <- read(f)
  note <- p$text$text[match(p$footnote$text_id, p$text$text_id)]
  expect_true(all(c("These authors contributed equally.", "The data are at https://osf.io/epf3x/.",
                    "Dana Lee is a professor.") %in% note))
  expect_equal(p$footnote$type[note == "Dana Lee is a professor."], "bio")
  expect_equal(anyDuplicated(note), 0)
  expect_true(any(grepl("osf.io/epf3x", osf_links(p)$href, fixed = TRUE)))

  # a short article (an editorial) has another header element
  x <- gsub("(</?)ja:(head|tail)>", "\\1ja:simple-\\2>", x)
  writeLines(enc2utf8(x), f, useBytes = TRUE)
  p2 <- read(f)
  expect_equal(p2$author$family, p$author$family)
  expect_equal(p2$footnote$type, p$footnote$type)
})

test_that("read - an Elsevier response without the article text", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<full-text-retrieval-response xmlns=\"http://www.elsevier.com/xml/svapi/article/dtd\" ",
    "xmlns:prism=\"http://prismstandard.org/namespaces/basic/2.0/\"><coredata>",
    "<prism:doi>10.1016/x</prism:doi></coredata></full-text-retrieval-response>"), f)
  expect_error(.read_xml_fulltext(f), "no article text")
})

test_that("read - Wiley", {
  p <- read(fmt("wiley_cases.xml"))
  expect_true(.is_paper(p))
  expect_true(paper_validate(p))

  info <- p$info
  expect_equal(info$title, "A test of reading Wiley XML")
  expect_equal(info$doi, "10.1111/tst.10101")
  expect_equal(info$journal, "Journal of Wiley Tests")
  expect_equal(info$issn, "1234-5678")
  expect_equal(c(info$volume, info$issue, info$first_page, info$last_page),
               c("12", "3", "301", "312"))
  expect_equal(info$published_date, "2026-02-01")
  expect_equal(info$license_url, "http://creativecommons.org/licenses/by/4.0/")
  expect_equal(info$language, "en")
  expect_equal(info$input_format, "xml")
  expect_equal(unlist(info$keywords), c("Wiley", "in situ testing"))
  # the main abstract (a list: its items are paragraphs), not the graphical one
  expect_equal(info$abstract, "We test whether Wiley XML is read. It is.")

  # statements: typed sections, the ones "Open Research" groups, a heading
  # with a typographic apostrophe, the funding note
  expect_match(info$data_availability, "Dryad")
  expect_match(info$coi_statement, "no conflict of interest")
  expect_match(info$funding_statement, "TRC-1")
  types <- p$section$section_type
  expect_true(all(c("intro", "method", "results", "acknowledgment", "coi",
                    "data_availability", "author_contributions", "funding",
                    "references") %in% types))
  # "contributed equally" is a note about the authors, not a statement
  equal <- p$text[grepl("contributed equally", p$text$text), ]
  expect_equal(nrow(equal), 1)
  expect_equal(p$footnote$type[p$footnote$text_id %in% equal$text_id], "equal")

  # authors: affiliations by reference, the corresponding author's e-mail;
  # the editor is a contributor, named once although a note names her too
  expect_equal(p$author$family, c("Byron", "van der Berg"))
  expect_equal(p$author$email[1], "ada.byron@example.org")
  expect_equal(p$author$orcid[1], "https://orcid.org/0000-0002-1825-0097")
  expect_equal(p$affiliation$text[1], "Department of Testing, Test University, Eindhoven, The Netherlands")
  expect_equal(p$affiliation$author_ids[[1]], 1:2)
  # the second author's second affiliation is kept
  expect_equal(p$affiliation$text[2], "Other University, Bristol, UK")
  expect_equal(p$affiliation$author_ids[[2]], 2L)
  expect_equal(p$contributor$family, "Handler")
  expect_equal(p$contributor$role[[1]], "Editor")

  # text: program code keeps its lines apart; a hypothesis starts with its
  # name; a formula printed as an image leaves no text; MathML is read
  expect_true("x <- 1 y <- 2" %in% p$text$text)
  expect_true("H1 Tadpoles hide more when predators are near." %in% p$text$text)
  expect_false("1" %in% p$text$text)
  expect_true(any(p$eq$lhs == "F" & p$eq$rhs == "6.25"))
  expect_true(all(c("t", "p") %in% p$eq$lhs))

  # cross-references: Wiley links only the year of a citation; the citation
  # is its names and year, and the sentence keeps its spaces
  x <- p$xref
  expect_equal(x$target_id[x$xref_type == "bib"], 1:3)
  expect_equal(x$contents[x$xref_type == "bib"], c("Smith, 2020", "Jones & Lee, 2019", "Byron, 2026"))
  expect_true("Earlier work tested this (Smith, 2020; Jones & Lee, 2019), as Figure 1 shows." %in% p$text$text)
  expect_true(all(c("figure", "table") %in% x$xref_type))
  # the notes in the header, then the footnote of the text
  expect_equal(p$footnote$type, c("corresp", "handling-editor", "equal", NA))
  expect_true("Ada Byron; Email: ada.byron@example.org" %in% p$text$text)
  expect_true("Handling Editor: Cleo Handler" %in% p$text$text)

  # a note in the header whose words are in no paragraph
  x <- paste(readLines(fmt("wiley_cases.xml"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  x <- sub("(<note type=\"handlingEditor\")",
           "<note numbered=\"no\"><b>Correction:</b> added on 2 July 2021.</note>\\1", x)
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(enc2utf8(x), f, useBytes = TRUE)
  p2 <- read(f)
  expect_true("Correction: added on 2 July 2021." %in% p2$text$text)
  expect_true(all(c("https://github.com/example/test", "https://doi.org/10.5061/dryad.test") %in% p$url$href))

  # references: a journal article, a book chapter with its editor, a data
  # citation whose DOI is printed with Wiley's hyphen (U+2010)
  b <- p$bib
  expect_equal(b$bib_type, c("journal_article", "book_chapter", "dataset"))
  expect_equal(b$doi[c(1, 3)], c("10.1234/tj.2020.1", "10.5061/dryad-test"))
  expect_equal(b$editors[2], "Editor, E.")
  expect_equal(b$container[2], "The Book of Tests")
  expect_equal(b$year, c(2020L, 2019L, 2026L))

  # floats: the CALS table's spans, its note in the caption
  expect_equal(p$table$contents[[1]][[1]], c("Treatment", "Hiding (s) / M", "Hiding (s) / SD"))
  expect_equal(p$table$caption, "Table 1 Hiding time by treatment a Predator cue added.")
  expect_equal(p$figure$caption, "Figure 1 Mean hiding time of R. dalmatina per treatment.")

  expect_equal(p$extraction$producer$name, "wiley")
})

test_that("read - Wiley: what the file declares beyond the text (bibr 12.6)", {
  p <- read(fmt("wiley_cases.xml"))
  info <- p$info
  expect_equal(info$schema_version, "12.6")
  expect_equal(info$article_type, "research-article")
  expect_equal(c(info$received_date, info$revised_date, info$accepted_date),
               c("2025-09-01", "2025-12-15", "2026-01-10"))
  expect_equal(info$copyright_holder, "The Authors")
  expect_equal(info$copyright_year, 2026L)
  expect_equal(c(info$word_count, info$figure_count, info$table_count, info$page_count),
               c(4000L, 1L, 1L, 12L))
  expect_equal(p$subject$scheme, c("heading", "toc-heading", "subject"))
  expect_equal(p$subject$term, c("RESEARCH ARTICLE", "Test methods", "Test ecology"))
  # the peer review history: its address holds the article's DOI, which is
  # not the review's
  expect_equal(p$related$relation, "peer_review")
  expect_true(is.na(p$related$doi))
  expect_equal(p$review$url, "https://publons.com/publon/10.1111/tst.10101")
  expect_equal(p$supplement$file_name, "tst10101-sup-0001-Appendix.pdf")
  expect_equal(p$supplement$media_type, "application/pdf")
  expect_equal(p$supplement$caption, "Appendix S1. Extra analyses.")
  expect_equal(p$funding$funder, "Test Research Council")
  expect_equal(p$funding$funder_doi, "10.13039/501100000270")
  expect_equal(p$funding$award_ids[[1]], c("TRC-1", "TRC-2"))
})

test_that(".statement_heading", {
  expect_equal(.statement_heading("Declaration of Competing Interest"), "conflict")
  expect_equal(.statement_heading("CRediT authorship contribution statement"), "contribution")
  expect_equal(.statement_heading("AUTHORS' CONTRIBUTIONS"), "contribution")
  expect_equal(.statement_heading("Authors\u2019 contributions"), "contribution")
  expect_equal(.statement_heading("Data availability"), "availability")
  expect_equal(.statement_heading("Funding."), "funding")
  expect_true(is.na(.statement_heading("Funding of public goods")))
  expect_true(is.na(.statement_heading("Results")))
})

test_that("read - JATS: what the file declares beyond the text (bibr 12.6)", {
  p <- read(fmt("jats_cases.xml"))
  expect_equal(p$info$schema_version, "12.6")
  info <- p$info
  expect_equal(info$article_type, "research-article")
  expect_equal(c(info$received_date, info$revised_date, info$accepted_date),
               c("2025-10-01", "2026-01", "2026-02-02"))
  expect_equal(info$copyright_holder, "The Authors")
  expect_equal(info$copyright_year, 2026L)
  expect_equal(c(info$word_count, info$ref_count), c(2500L, 3L))
  # statements by their heading: a box, a footnote, a back section
  expect_equal(info$significance_statement, "This matters for everyone who reads XML.")
  expect_equal(info$open_practices_statement, "All data and materials are on OSF.")
  expect_equal(info$ai_statement, "No generative AI was used.")

  # subject terms, with an open-science badge
  expect_equal(p$subject$scheme, c("heading", "open-science-badge", "research-organism"))
  expect_equal(p$subject$code[2], "open-data")
  expect_equal(p$related$relation, "preprint")
  expect_equal(p$related$doi, "10.31234/osf.io/abcde")

  # editors and reviewers are contributors, not authors
  expect_equal(p$contributor$family, c("Editor", "Reviewer"))
  expect_equal(p$contributor$role[[1]], "Academic Editor")
  expect_false("Editor" %in% p$author$family)

  # peer reviews: their paragraphs are kept apart from the paper's text
  expect_equal(p$review$review_type, c("referee_report", "author_response"))
  expect_equal(p$review$doi[1], "10.1234/jtc.2026.001.r001")
  expect_equal(p$review$contributor_ids[[1]], 2L)
  expect_equal(p$review_text$text, c("The reviewer liked it.", "We thank the reviewer.",
                                     "We changed the analysis."))
  expect_false(any(grepl("reviewer liked", p$text$text)))
  # a translation of the article, printed as a sub-article, is not a review
  # and not part of the article's text
  expect_false(any(grepl("Texto traducido", c(p$review_text$text, p$text$text))))

  expect_equal(p$supplement$file_name, "s1_data.csv")
  expect_equal(p$supplement$media_type, "text/csv")
  expect_equal(p$supplement$doi, "10.1234/jtc.2026.001.s001")

  # funders with their registry DOI, award numbers and recipients
  expect_equal(p$funding$funder, "Test Foundation")
  expect_equal(p$funding$funder_doi, "10.13039/501100001659")
  expect_equal(p$funding$award_ids[[1]], "TF-123")
  expect_equal(p$funding$recipients[[1]], "Anna B. Smith")

  # CRediT roles, ROR IDs, figure text alternatives, header rows, data citations
  expect_equal(p$author$credit_roles[[1]],
               "https://credit.niso.org/contributor-roles/conceptualization/")
  expect_equal(p$affiliation$ror[1], "https://ror.org/02c2kyt77")
  expect_false(grepl("ror.org", p$affiliation$text[1]))
  expect_equal(p$figure$alt_text, "A bar chart of two means.")
  expect_equal(p$table$header_rows, 1L)
  expect_equal(p$bib$relation, c(NA, NA, "supplements"))

  # written as a 12.6 export, and read back the same
  out <- withr::local_tempdir()
  json <- paper_write(p, "jats", out, "12.0")
  x <- jsonlite::read_json(json)
  expect_equal(x$schema_version, "12.6")
  expect_true(all(c("subject", "review", "review_text") %in% names(x)))
  back <- read(json)
  expect_equal(back$review_text$text, p$review_text$text)
  expect_equal(back$funding$funder_doi, p$funding$funder_doi)
})

test_that("read - Elsevier: what the file declares beyond the text (bibr 12.6)", {
  p <- read(fmt("elsevier_cases.xml"))
  expect_equal(p$info$article_type, "research-article")
  expect_equal(c(p$info$received_date, p$info$revised_date, p$info$accepted_date),
               c("2025-07-11", "2026-03-01", "2026-03-28"))
  expect_equal(p$subject$scheme, "jel")
  expect_equal(p$subject$term, "C93")
  expect_equal(p$contributor$literal, "Frank Editor")
  expect_equal(p$author$credit_roles[[1]],
               "https://credit.niso.org/contributor-roles/formal-analysis/")
  expect_equal(p$section$section_type[p$section$header %in% "2 Method"], "method")
})

test_that("paper_write - a Grobid paper in 12.0 form has no 12.6 keys", {
  g <- suppressWarnings(grobid_to_bibr(demofile("xml"), NULL, schema_version = "12.0"))
  out <- withr::local_tempdir()
  x <- jsonlite::read_json(paper_write(g, "g", out, "12.0"))
  expect_equal(x$schema_version, "12.0")
  expect_false(any(.bibr12_v126$tables %in% names(x)))
  expect_false(any(.bibr12_v126$cols$metadata %in% names(x$metadata)))
})

test_that("read - JATS: plain-text links, reference links, MathML statistics", {
  p <- read(fmt("jats_cases.xml"))
  # web addresses printed without a link element; "e.g." and "Fig.1" are none
  expect_true(all(c("https://osf.io/qwert1", "https://www.example.org") %in% p$url$href))
  expect_false(any(grepl("e\\.g|Fig", p$url$href)))
  u <- p$url[p$url$href == "https://osf.io/qwert1", ]
  row <- p$text$text[p$text$text_id == u$text_id]
  expect_equal(substr(row, u$start + 1, u$end), "osf.io/qwert1")

  # a reference's web address, not its DOI link
  expect_equal(p$bib$url, c(NA, "https://books.example.org/tests", NA))

  # the formula's main comparison, not the sign inside the bracket; a comma
  # separates two comparisons
  e <- p$eq[grepl("^P\\(|^N$", p$eq$lhs), ]
  expect_true(any(e$lhs == "P(\u03b2 > 0)" & e$comp == "=" & e$rhs == ".97"))
  expect_true(any(e$lhs == "N" & e$comp == "=" & e$rhs == "40"))
  expect_false(any(p$eq$rhs %in% "0)"))
})

test_that("read - a real Quarto JATS export (format: jats)", {
  # rendered by `quarto render --to jats` from a .qmd with YAML author/
  # affiliation/corresponding/abstract/keywords, a citeproc reference, a
  # table and an equation -- unmodified beyond ASCII-safe entities
  p <- read(fmt("quarto_jats.xml"))
  expect_equal(p$info$title, "A Quarto Test Article")
  expect_equal(p$author$family, c("Doe", "Smith"))
  expect_equal(p$author$corresponding, c(TRUE, FALSE))
  expect_equal(p$author$email[1], "jane.doe@example.edu")
  expect_match(p$info$abstract, "^This is the abstract")
  expect_equal(nrow(p$bib), 1)
  expect_equal(p$bib$doi, "10.1234/example.2020.001")
  expect_equal(nrow(p$table), 1)
  expect_equal(nrow(p$eq), 1)
})

test_that("read - Quarto's JATS: an abstract of one paragraph, written without <p>, is kept (E-3)", {
  # `abstract: <one line>` in the YAML header is rendered as bare text
  # (quarto 1.9.37); `abstract: |` gives a <p> and was read before
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(c(
    "<?xml version=\"1.0\" encoding=\"utf-8\" ?>",
    "<article xmlns:mml=\"http://www.w3.org/1998/Math/MathML\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" dtd-version=\"1.2\" article-type=\"other\">",
    "<front>", "<article-meta>", "<title-group>", "<article-title>A Quarto Test Article</article-title>", "</title-group>",
    "<contrib-group>", "<contrib contrib-type=\"author\">", "<name>", "<surname>Doe</surname>", "<given-names>Jane</given-names>",
    "</name>", "<string-name>Jane Doe</string-name>", "</contrib>", "</contrib-group>", "<history></history>",
    "<abstract>", "This is the one-paragraph abstract of the test article. It describes a",
    "<italic>short</italic> study.", "</abstract>", "</article-meta>", "</front>",
    "<body>", "<sec id=\"introduction\">", "  <title>Introduction</title>",
    "  <p>This is the introduction text of the paper.</p>", "</sec>", "</body>", "<back>", "</back>", "</article>"), f)
  p <- read(f)
  expect_equal(p$info$abstract, "This is the one-paragraph abstract of the test article. It describes a short study.")
  ab <- p$section$section_id[p$section$section_type %in% "abstract"]
  expect_equal(p$text$text[p$text$section_id %in% ab],
               c("This is the one-paragraph abstract of the test article.", "It describes a short study."))
  expect_equal(sum(grepl("one-paragraph abstract", p$text$text)), 1)
})

test_that("Springer Nature's JATS: access rights are no funding statement, and a section inside the ethics section keeps its own type (#753)", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><journal-meta><journal-title-group><journal-title>A Journal</journal-title>",
    "</journal-title-group></journal-meta><article-meta>",
    "<title-group><article-title>A paper from Springer Nature</article-title></title-group>",
    "<custom-meta-group>",
    "<custom-meta><meta-name>article-grants-type</meta-name><meta-value>OpenChoice</meta-value></custom-meta>",
    "<custom-meta><meta-name>metadata-grant</meta-name><meta-value>OpenAccess</meta-value></custom-meta>",
    "<custom-meta><meta-name>Data Availability</meta-name><meta-value>All data are in the paper.</meta-value></custom-meta>",
    "</custom-meta-group></article-meta></front>",
    "<body><sec><title>Introduction</title><p>The text of the paper.</p></sec></body>",
    "<back><sec sec-type=\"ethics-statement\">",
    "<sec sec-type=\"COI-statement\"><title>Competing interests</title>",
    "<p>The authors declare no competing interests.</p></sec>",
    "<sec><title>Ethics approval</title><p>The board approved the study.</p></sec>",
    "</sec></back></article>"), f)
  p <- read(f)
  expect_true(is.na(p$info$funding_statement))
  expect_false(any(grepl("grant", p$section$header)))
  expect_equal(p$info$coi_statement, "The authors declare no competing interests.")
  expect_equal(p$info$ethics_statement, "The board approved the study.")
  expect_equal(p$info$data_availability, "All data are in the paper.")
})

test_that("Europe PMC's JATS: editors in a group typed as editors are contributors, not authors (E-1)", {
  # Europe PMC types the group, not the person:
  # <contrib-group content-type="editor"><contrib>
  p <- read(fmt("europepmc_cases.xml"))
  expect_equal(p$author$family, c("Doe", "Roe"))
  # (the reviewer is named in the decision letter)
  expect_equal(p$contributor$family, c("Editorson", "Senior", "Reviewer"))
  expect_equal(p$contributor$role[[1]], "Reviewing Editor")
  expect_equal(p$contributor$role[[2]], "editor")
  expect_equal(p$affiliation$text, "Department of Testing, University of Example, Eindhoven, Netherlands")

  # an untyped contributor in an untyped group is an author, as before
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><article-meta><title-group><article-title>Test</article-title></title-group>",
    "<contrib-group><contrib><name><surname>Lee</surname><given-names>Dana</given-names></name></contrib>",
    "<contrib contrib-type=\"author\"><name><surname>Kim</surname><given-names>Jo</given-names></name></contrib>",
    "<contrib contrib-type=\"editor\"><name><surname>Park</surname><given-names>Ed</given-names></name></contrib>",
    "</contrib-group></article-meta></front>",
    "<body><p>The text.</p></body></article>"), f)
  p <- read(f)
  expect_equal(p$author$family, c("Lee", "Kim"))
  expect_equal(p$contributor$family, "Park")
})

test_that("Europe PMC's JATS: a statement in a group under the statement's heading is that statement (E-6)", {
  # Europe PMC writes eLife's back matter in the body, each statement as a
  # footnote without type or label: <sec><title>Competing interests</title>
  # <fn-group><fn><p>No competing interests declared.</p></fn></fn-group></sec>
  p <- read(fmt("europepmc_cases.xml"))
  expect_equal(p$info$coi_statement, "No competing interests declared.")
  coi <- p$section$section_id[p$section$header %in% "Competing interests"]
  expect_length(coi, 1)
  expect_equal(p$section$section_type[p$section$section_id == coi], "coi")
  expect_equal(p$text$text[p$text$section_id %in% coi], "No competing interests declared.")
  con <- p$section$section_id[p$section$header %in% "Author contributions"]
  expect_length(con, 1)
  expect_equal(p$section$section_type[p$section$section_id == con], "author_contributions")
  expect_equal(p$text$text[p$text$section_id %in% con], c("Conceptualization, Writing - original draft.", "Formal analysis."))
  # neither statement is a footnote any more
  expect_false(any(p$text$text[p$text$text_id %in% p$footnote$text_id] %in%
                     c("No competing interests declared.", "Formal analysis.")))
  # a footnote of the text under an ordinary heading stays a footnote
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><article-meta><title-group><article-title>Test</article-title></title-group>",
    "</article-meta></front><body><sec><title>Methods</title><p>We ran a study.</p>",
    "<fn-group><fn id=\"fn1\"><p>The task is described elsewhere.</p></fn></fn-group></sec></body></article>"), f)
  p <- read(f)
  expect_equal(p$text$text[p$text$text_id %in% p$footnote$text_id], "The task is described elsewhere.")
  expect_true(is.na(p$info$coi_statement))
})

test_that("Europe PMC's JATS: a licence given only as a link in its text is the licence (E-5)", {
  # <license><license-p>... <ext-link xlink:href="https://creativecommons.org/licenses/by/4.0/">
  p <- read(fmt("europepmc_cases.xml"))
  expect_equal(p$info$license_url, "https://creativecommons.org/licenses/by/4.0/")
  expect_match(p$info$license, "^This article is distributed under the terms")
  # a link to anything but a Creative Commons licence is not taken for one
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\"><front><article-meta>",
    "<title-group><article-title>Test</article-title></title-group>",
    "<permissions><license><license-p>See the <ext-link xlink:href=\"https://www.example.org/terms\">terms of use</ext-link>.",
    "</license-p></license></permissions></article-meta></front><body><p>The text.</p></body></article>"), f)
  expect_true(is.na(read(f)$info$license_url))
})

test_that("read - JATS: a section titled Transparency is no data statement; a labelled footnote inside it is (#750)", {
  # Psychological Science: the editors and the authors' contributions under
  # "Transparency", and the data statement in a footnote without a type
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article><front><article-meta><article-id pub-id-type=\"doi\">10.1234/abc</article-id>",
    "<title-group><article-title>Test paper</article-title></title-group>",
    "</article-meta></front>",
    "<body><sec><title>Intro</title><p>We ran a study.</p></sec></body>",
    "<back><sec><title>Transparency</title>",
    "<p><italic>Action Editor:</italic> A. Editor</p>",
    "<p><italic>Author Contributions</italic></p><p>A. Author designed the study.</p>",
    "<fn-group>",
    "<fn fn-type=\"conflict\"><label>Declaration of Conflicting Interests</label><p>None declared.</p></fn>",
    "<fn><label>Open Practices</label><p>All data have been made publicly available via Zenodo.</p></fn>",
    "</fn-group></sec></back></article>"), f)
  p <- read(f)
  type_of <- function(header) p$section$section_type[p$section$header %in% header]
  expect_equal(type_of("Transparency"), "appendix")
  expect_equal(type_of("Open Practices"), "data_availability")
  expect_equal(p$info$data_availability, "All data have been made publicly available via Zenodo.")
  expect_equal(p$info$coi_statement, "None declared.")

  # transparency together with openness is a data statement
  expect_equal(.jats_back_type("", "Transparency and Openness"), "availability")
  expect_equal(.jats_back_type("", "Research Transparency Statement"), "availability")
  expect_equal(.jats_back_type("", "Transparency statement"), "annex")
})

test_that("read - JATS: a table note keeps its label, the marker of a significance note (#736)", {
  p <- jats_736()
  expect_match(p$table$caption, "Note: Robust standard errors. ** p < .01. ***p < .001. a Means with different subscripts differ at p < .05.",
               fixed = TRUE)
})

test_that("read - Elsevier: a box is read where the text refers to it", {
  box <- function(id, label, title, body) {
    paste0("<ce:textbox id=\"", id, "\"><ce:label>", label, "</ce:label><ce:caption><ce:simple-para>", title,
           "</ce:simple-para></ce:caption><ce:textbox-body><ce:sections>", body, "</ce:sections></ce:textbox-body></ce:textbox>")
  }
  x <- paste(readLines(fmt("elsevier_cases.xml"), warn = FALSE), collapse = "\n")
  before <- read(fmt("elsevier_cases.xml"))
  x <- sub("</ce:para>", "<ce:float-anchor refid=\"b1\"/></ce:para>", x, fixed = TRUE)
  x <- sub("</ce:floats>", paste0(
    box("b1", "Box 1", "A box without sections", "<ce:para>The first box, p = .012.</ce:para>"),
    box("b2", "Box 2", "A box with sections", paste0(
      "<ce:section><ce:section-title>Inside</ce:section-title><ce:para>The second box.</ce:para></ce:section>",
      "<ce:para><ce:display><ce:figure id=\"figI\"><ce:label>Fig. I</ce:label><ce:caption><ce:simple-para>A figure in a box.",
      "</ce:simple-para></ce:caption></ce:figure></ce:display></ce:para>")),
    "</ce:floats>"), x, fixed = TRUE)
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(x, f)
  p <- read(f)
  expect_true(paper_validate(p))
  expect_true(all(before$text$text %in% p$text$text))
  expect_equal(sum(grepl("The first box, p = .012.", p$text$text, fixed = TRUE)), 1)
  at <- match("The second box.", p$text$text)
  expect_equal(p$section$header[match(p$text$section_id[at], p$section$section_id)], "Inside")
  expect_true(any(grepl("A box with sections", p$section$header, fixed = TRUE)))
  # a figure in a box is a figure, and its caption stands once in the text
  expect_equal(nrow(p$figure), nrow(before$figure) + 1)
  expect_equal(sum(grepl("A figure in a box.", p$text$text, fixed = TRUE)), 1)
})

test_that("read - Wiley: the text of a letter is read", {
  before <- read(fmt("wiley_cases.xml"))
  x <- paste(readLines(fmt("wiley_cases.xml"), warn = FALSE), collapse = "\n")
  x <- sub("(<body[^>]*>)", "\\1<letter xml:id=\"l1\">", x)
  x <- sub("</body>", "</letter></body>", x, fixed = TRUE)
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(x, f)
  p <- read(f)
  expect_equal(p$text$text, before$text$text)
  expect_equal(p$section$header, before$section$header)
})

test_that("read - JATS: a table in the OASIS (CALS) model, as Taylor & Francis writes it, is read with its cells", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<article xmlns:oasis=\"http://www.niso.org/standards/z39-96/ns/oasis-exchange/table\" ",
    "xmlns:xlink=\"http://www.w3.org/1999/xlink\" xmlns:mml=\"http://www.w3.org/1998/Math/MathML\">",
    "<front><article-meta><title-group><article-title>Test</article-title></title-group></article-meta></front>",
    "<body><sec><title>Results</title><p>See <xref ref-type=\"table\" rid=\"t0001\">Table 1</xref>.</p>",
    "<table-wrap id=\"t0001\"><label>Table 1. </label><caption><p>Group means.</p></caption>",
    "<oasis:table frame=\"topbot\"><oasis:tgroup cols=\"3\">",
    "<oasis:colspec colnum=\"1\" colname=\"col1\"/><oasis:colspec colnum=\"2\" colname=\"col2\"/>",
    "<oasis:colspec colnum=\"3\" colname=\"col3\"/>",
    "<oasis:thead><oasis:row><oasis:entry colname=\"col1\">Group</oasis:entry>",
    "<oasis:entry namest=\"col2\" nameend=\"col3\">Score &amp; <italic>SD</italic></oasis:entry></oasis:row></oasis:thead>",
    "<oasis:tbody><oasis:row><oasis:entry morerows=\"1\" colname=\"col1\">Athletes</oasis:entry>",
    "<oasis:entry colname=\"col2\">t(38) = 2.10</oasis:entry><oasis:entry colname=\"col3\">p = .042</oasis:entry></oasis:row>",
    "<oasis:row><oasis:entry colname=\"col2\"><mml:math><mml:mi>x</mml:mi></mml:math></oasis:entry>",
    "<oasis:entry colname=\"col3\"><ext-link xlink:href=\"https://osf.io/abcde\">data</ext-link></oasis:entry></oasis:row>",
    "</oasis:tbody></oasis:tgroup></oasis:table>",
    "<table-wrap-foot><fn><p>Note. A note.</p></fn></table-wrap-foot></table-wrap></sec></body></article>"), f)
  expect_no_warning(p <- read(f))
  expect_equal(nrow(p$table), 1)
  expect_equal(p$table$contents[[1]], list(
    c("Group", "Score & SD", "Score & SD"),
    c("Athletes", "t(38) = 2.10", "p = .042"),
    c("Athletes", "x", "data")))
  expect_equal(p$table$header_rows, 1L)
  expect_true("https://osf.io/abcde" %in% p$url$href)
  expect_equal(nrow(text_search(p, "p = .042")), 1)
  # a file without such a table is not changed
  x <- xml2::read_xml("<article><body><table-wrap><table><tr><td>a</td></tr></table></table-wrap></body></article>")
  before <- as.character(x)
  .jats_cals_tables(x)
  expect_equal(as.character(x), before)
})

test_that("read - Elsevier: a formula straight in the text is read on one line", {
  # Elsevier prints MathML with its parts on lines of their own, without
  # an element around it
  math <- function(...) {
    parts <- c(...)
    el <- ifelse(grepl("[0-9]", parts), "mn", ifelse(grepl("[A-Za-z]", parts), "mi", "mo"))
    parts <- gsub("<", "&lt;", parts, fixed = TRUE)
    paste0("<mml:math altimg=\"si1.svg\"><mml:mrow>\n",
           paste0("  <mml:", el, ">", parts, "</mml:", el, ">", collapse = "\n"), "\n</mml:mrow></mml:math>")
  }
  x <- paste(readLines(fmt("elsevier_cases.xml"), warn = FALSE), collapse = "\n")
  before <- read(fmt("elsevier_cases.xml"))
  x <- sub("</ce:para>", paste0(
    " The groups differed, ", math("t", "(", "202", ")", "=", "6", ".", "66"), ", ",
    math("p", "<", ".", "0001"), ". The next sentence.</ce:para>"), x, fixed = TRUE)
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(x, f)
  p <- read(f)
  expect_true(paper_validate(p))
  expect_true("The groups differed, t(202) = 6.66, p < .0001." %in% p$text$text)
  expect_true("The next sentence." %in% p$text$text)
  expect_equal(nrow(extract_p_values(p)), nrow(extract_p_values(before)) + 1)
  expect_true(.0001 %in% extract_p_values(p)$p_value)
})

test_that("read - Elsevier: a math element with running text, as in articles of about 2002 to 2004, keeps its text", {
  x <- paste(readLines(fmt("elsevier_cases.xml"), warn = FALSE), collapse = "\n")
  old <- "<math altimg=\"si9.gif\">F(2,84)=9.40,<ce:hsp sp=\"0.35\"/>p&lt;.001<ce:hsp sp=\"0.35\"/>(d<inf>1</inf>=.18)</math>"
  # straight in the text, and in a formula element
  x <- sub("</ce:para>", paste0(" The first effect, ", old, ", was large. The second effect, <ce:formula>", old,
                                "</ce:formula>, was too.</ce:para>"), x, fixed = TRUE)
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(x, f)
  p <- read(f)
  expect_true("The first effect, F(2,84)=9.40, p<.001 (d1=.18), was large." %in% p$text$text)
  expect_true("The second effect, F(2,84)=9.40, p<.001 (d1=.18), was too." %in% p$text$text)
})
