# Grobid TEI to bibr export schema 12.0: grobid_to_bibr(schema_version)

tei <- function(name) test_path("fixtures", "formats", paste0(name, ".pdf.tei.xml"))

test_that("Grobid TEI converts to bibr 12.0 that reads back the same", {
  save_path <- withr::local_tempdir()

  for (xml_path in c(demofile("xml"), tei("published"), tei("preprint"))) {
    paper <- .grobid_to_bibr(xml_path, schema_version = "12.0")
    expect_true(paper_validate(paper))

    json_path <- grobid_to_bibr(xml_path, save_path, schema_version = "12.0")
    if (requireNamespace("jsonvalidate", quietly = TRUE)) {
      expect_valid_bibr12(json_path)
    }

    paper2 <- read(json_path)
    expect_equal(paper2, paper)
  }
})

test_that("Grobid 12.0: source, producer, ids and targets", {
  paper <- .grobid_to_bibr(demofile("xml"), schema_version = "12.0")

  # the source is the PDF next to the TEI
  expect_equal(paper$paper_id, "to_err_is_human")
  expect_equal(paper$info$file_name, "to_err_is_human.pdf")
  expect_equal(paper$info$input_format, "pdf")
  expect_equal(paper$info$sha256, .bibr12_sha256(demofile("pdf")))
  expect_equal(paper$extraction$producer,
               list(name = "grobid", version = "0.9.0", build_sha = NULL))
  expect_equal(paper$extraction$converter$name, "metacheck")
  # when Grobid extracted it: <application when="2026-05-27T08:58+0000">
  expect_equal(paper$extraction$completed_at, "2026-05-27T08:58:00Z")

  # 1-based ids, references before captions and footnotes
  expect_equal(paper$section$section_id, seq_len(nrow(paper$section)))
  expect_equal(paper$bib$bib_id, 1:5)
  expect_equal(paper$text$text_id, seq_len(nrow(paper$text)))
  refs <- paper$section$section_id[paper$section$section_type == "references"]
  expect_equal(paper$text$section_id[paper$bib$text_id], rep(refs, 5))
  expect_true(max(paper$bib$text_id) < min(paper$figure$text_id))

  # a citation resolves to the right reference
  cite <- paper$xref[paper$xref$xref_type == "bib", ]
  expect_equal(cite$contents, "(Gino and Wiltermuth 2014)")
  expect_equal(paper$bib$title[[cite$target_id]],
               "Evil Genius? How Dishonesty Can Lead to Greater Creativity")

  # figures in document order: Grobid lists Figure 2 first
  expect_equal(paper$figure$label, c("2", "1"))
  # a caption starts with its label, which Grobid's figDesc can leave out
  expect_equal(paper$figure$caption[[2]], "Figure 1: The simulated data.")
  expect_equal(paper$text$text[paper$figure$text_id], paper$figure$caption)
  expect_true(all(is.na(paper$text$section_id[paper$figure$text_id])))
  fig <- paper$xref[paper$xref$xref_type == "figure", ]
  expect_equal(paper$figure$label[fig$target_id], fig$contents)

  # a table, and a table reference Grobid did not link
  expect_equal(paper$table$label, "1")
  expect_match(paper$table$caption, "^Table 1: The average number of mistakes")
  expect_equal(paper$table$contents[[1]][[2]], c("control", "10.90", "4.50"))
  tab <- paper$xref[paper$xref$xref_type == "table", ]
  expect_true(is.na(tab$target_id))

  # a footnote and the reference to it
  expect_equal(paper$footnote$label, "1")
  expect_equal(paper$text$text[[paper$footnote$text_id]],
               "Remember, this is a demo and none of this is real.")
  foot <- paper$xref[paper$xref$xref_type == "foot", ]
  expect_equal(foot$target_id, paper$footnote$footnote_id)

  # no caption or footnote pseudo-sections
  expect_false(any(paper$section$section_type %in% c("figure", "table", "foot")))
  body <- paper$text[!paper$text$text_id %in% c(paper$figure$text_id,
                                                paper$table$text_id,
                                                paper$footnote$text_id), ]
  expect_false(anyNA(body$section_id))

  # warnings are codes and messages
  codes <- vapply(paper$extraction$warnings, \(w) w$code, character(1))
  expect_equal(codes, "METACHECK_FLOAT_SECTION_UNKNOWN")
})

test_that("Grobid 12.0 figure and footnote references target their rows", {
  paper <- .grobid_to_bibr(tei("preprint"), schema_version = "12.0")

  fig <- paper$xref[paper$xref$xref_type == "figure", ]
  expect_false(anyNA(fig$target_id))
  expect_equal(paper$figure$label[fig$target_id], fig$contents)

  paper <- .grobid_to_bibr(tei("published"), schema_version = "12.0")
  foot <- paper$xref[paper$xref$xref_type == "foot", ]
  expect_equal(paper$footnote$label[foot$target_id], c("1", "2"))
})

test_that("Grobid 12.0 without the PDF: the TEI is the source", {
  xml_path <- file.path(withr::local_tempdir(), "demo.xml")
  file.copy(demofile("xml"), xml_path)

  paper <- .grobid_to_bibr(xml_path, schema_version = "12.0")
  expect_equal(paper$paper_id, "demo")
  expect_equal(paper$info$file_name, "demo.xml")
  expect_equal(paper$info$input_format, "tei")
  expect_equal(paper$info$sha256, .bibr12_sha256(xml_path))
  codes <- vapply(paper$extraction$warnings, \(w) w$code, character(1))
  expect_in("METACHECK_SOURCE_IS_TEI", codes)
})

test_that("Grobid 12.0 without an extraction time: the conversion time", {
  xml_path <- file.path(withr::local_tempdir(), "demo.xml")
  readLines(demofile("xml"), warn = FALSE) |>
    sub('(<application[^>]*) when="[^"]*"', "\\1", x = _) |>
    writeLines(xml_path)

  paper <- .grobid_to_bibr(xml_path, schema_version = "12.0")
  completed_at <- as.POSIXct(paper$extraction$completed_at, tz = "UTC",
                             format = "%Y-%m-%dT%H:%M:%SZ")
  expect_lt(abs(difftime(completed_at, Sys.time(), units = "mins")), 10)
})

test_that("grobid_to_bibr gives the 12.x form by default", {
  # the same tables and columns as a publisher's XML; Grobid and its version
  # are the producer
  paper <- grobid_to_bibr(demofile("xml"), NULL)
  expect_equal(paper, grobid_to_bibr(demofile("xml"), NULL, schema_version = "12.0"))
  expect_equal(paper$extraction$producer$name, "grobid")
  expect_match(paper$extraction$producer$version, "^[0-9]+[.][0-9]+")
  expect_equal(paper$info$input_format, "pdf")
  jats <- read(test_path("fixtures", "formats", "jats_cases.xml"))
  expect_setequal(names(paper), names(jats))
  for (tbl in names(paper)) {
    if (is.data.frame(paper[[tbl]])) expect_setequal(names(paper[[tbl]]), names(jats[[tbl]]))
  }

  expect_error(grobid_to_bibr(demofile("xml"), NULL, schema_version = "11"),
               "schema_version must be NULL or \"12.0\"")
})

test_that("the same PDF through bibr and Grobid has the same source.sha256", {
  # bibr exports of the fixture PDFs; set METACHECK_BIBR12_EXPORTS to a folder
  # with published.json and preprint.json to check both
  exports <- Sys.getenv("METACHECK_BIBR12_EXPORTS",
                        test_path("fixtures", "bibr12"))

  for (name in c("preprint", "published")) {
    bibr_path <- file.path(exports, paste0(name, ".json"))
    if (!file.exists(bibr_path)) next

    bibr <- read(bibr_path)
    grobid <- .grobid_to_bibr(tei(name), schema_version = "12.0")

    expect_equal(grobid$info$sha256, bibr$info$sha256)
    expect_equal(grobid$info$file_name, bibr$info$file_name)
    expect_equal(grobid$info$input_format, "pdf")
    expect_equal(bibr$info$input_format, "pdf")
    expect_equal(bibr$extraction$producer$name, "bibr")
    expect_equal(grobid$extraction$producer$name, "grobid")

    # both find about the same number of references
    expect_lt(abs(nrow(grobid$bib) - nrow(bibr$bib)), 0.1 * nrow(bibr$bib))
  }

  bibr_path <- file.path(exports, "preprint.json")
  skip_if_not(file.exists(bibr_path), "no bibr export of preprint.pdf")
  expect_equal(.grobid_to_bibr(tei("preprint"), schema_version = "12.0")$info$title,
               read(bibr_path)$info$title)
})

test_that("a URL is printed only in its own row, and body text is squished (U27, U28)", {
  # the link text "osf" was replaced in every row, also inside other links
  # ("https://https://osf.io/q2.io/48ncu"), a link without a target made every
  # row printing its text NA, and 12.0 body rows kept runs of spaces
  x <- xml2::read_xml(demofile("xml"))
  xml2::xml_ns_strip(x)
  div <- xml2::xml_add_child(xml2::xml_find_first(x, "//body"), "div")
  p1 <- xml2::xml_add_child(div, "p", "Data are on ")
  xml2::xml_add_child(p1, "ref", "osf", type = "url", target = "https://osf.io/q2")
  p2 <- xml2::xml_add_child(div, "p", "The osf project   has   spaces and a link ")
  xml2::xml_add_child(p2, "ref", "here", type = "url")
  f <- withr::local_tempfile(fileext = ".tei.xml")
  xml2::write_xml(x, f)

  for (sv in list(NULL, "12.0")) {
    txt <- suppressWarnings(.grobid_to_bibr(f, schema_version = sv))$text$text
    expect_false(any(is.na(txt)))
    expect_false(any(grepl("https://https://", txt, fixed = TRUE)))
    expect_true("Data are on osf (https://osf.io/q2)" %in% txt)
  }
  txt12 <- suppressWarnings(.grobid_to_bibr(f, schema_version = "12.0"))$text$text
  expect_true("The osf project has spaces and a link here" %in% txt12)
})

test_that("the text of a link is not lost", {
  # Grobid can take whole sentences for a link; they were replaced by its
  # address, with the statistics in them
  link <- function(target, text) {
    sprintf("<ref type=\"url\" target=\"%s\">%s</ref>", target, text)
  }
  f <- withr::local_tempfile(fileext = ".tei.xml")
  writeLines(paste0(
    "<TEI xmlns=\"http://www.tei-c.org/ns/1.0\"><teiHeader/><text><body><div><head>Results</head>",
    "<p>There was ", link("https://doi.org/10.1162/a.34", "no effect, t(45) = 0.11, p = .742, in the test"), ".</p>",
    "<p>See ", link("https://osf.io/abc12", "https://osf.io/ abc12"), " for the data.</p>",
    "<p>See ", link("https://osf.io/abc12", "osf.io/abc12)."), "</p>",
    "<p>See ", link("https://osf.io/abc12", "Fig"), " 3 and ", link("https://osf.io/abc12", "the supplement"), ".</p>",
    "</div></body></text></TEI>"), f)
  paper <- .grobid_to_bibr(f)
  expect_equal(paper$text$text, c(
    "There was no effect, t(45) = 0.11, p = .742, in the test (https://doi.org/10.1162/a.34).",
    "See https://osf.io/abc12 for the data.",
    "See https://osf.io/abc12).",
    "See Fig (https://osf.io/abc12) 3 and the supplement."))
  expect_equal(paper$url$link_text, c(
    "no effect, t(45) = 0.11, p = .742, in the test", NA, NA, "Fig", "the supplement"))
  expect_equal(extract_p_values(paper)$p_value, 0.742)
})

test_that("the text of a link that is its address is recognised", {
  url <- "https://doi.org/10.1234/abc.5"
  expect_true(all(.link_text_is_url(
    c(url, "doi:10.1234/abc.5", "10.1234/abc. 5", "http://dx.doi.org/10.1234/ABC.5.", "https://doi.org/10.1234/"), url)))
  expect_false(any(.link_text_is_url(c("Figure", "abc", "", NA, "see 10.1234/abc.5 for more", "10.1234/abc.55"), url)))
  expect_false(.link_text_is_url("here", NA))
  expect_true(.link_text_is_url("https://www.lets- wave.org/", "https://www.letswave.org"))
  expect_true(.link_text_is_url("a.b@tue.nl", "mailto:a.b@tue.nl"))
  # a link that ends inside a number
  expect_equal(.print_link_urls("p = .03 here", "p = .0", "https://osf.io/abc12", FALSE),
               "p = .03 (https://osf.io/abc12) here")
  expect_equal(.print_link_urls("See the supplement. Next", "the supplement.", "https://osf.io/abc12", FALSE),
               "See the supplement (https://osf.io/abc12). Next")
  # what Grobid takes for an address, but is none
  expect_equal(.print_link_urls("OFC: F(2, 74) = 6.04", "F(2, 74", "https://F(2,74", TRUE), "OFC: F(2, 74) = 6.04")
  expect_true(.url_is_printed("https://osf.io/abc12", "at osf.io/abc12."))
  expect_false(.url_is_printed("https://osf.io/abc12", "at osf.io/abc123."))
})

test_that(".bibr12_utc writes four-digit years and works on a vector (U26)", {
  # years before 1000 lost their zero padding; a vector failed
  expect_equal(.bibr12_utc(c("0026-05-27T08:58+0000", "2024-03-01T12:30:45+01:00", "bad")),
               c("0026-05-27T08:58:00Z", "2024-03-01T11:30:45Z", NA))
})

test_that("the publication date of the header is stored (#716)", {
  paper <- .grobid_to_bibr12(test_path("fixtures", "formats", "published.pdf.tei.xml"))
  expect_equal(paper$info$published_date, "2022-01-06")
  expect_true(paper_validate(paper))
  # a header without a publication date, or with one in another form
  none <- xml2::read_xml("<TEI><teiHeader><fileDesc><publicationStmt><date/></publicationStmt></fileDesc></teiHeader></TEI>")
  expect_true(is.na(.grobid_published_date(none)))
  odd <- xml2::read_xml("<TEI><teiHeader><fileDesc><publicationStmt><date type='published' when='May 2020'/></publicationStmt></fileDesc></teiHeader></TEI>")
  expect_true(is.na(.grobid_published_date(odd)))
  part <- xml2::read_xml("<TEI><teiHeader><fileDesc><publicationStmt><date type='published' when='2015-05'/></publicationStmt></fileDesc></teiHeader></TEI>")
  expect_equal(.grobid_published_date(part), "2015-05")
})

test_that("the day on which the PDF was downloaded is not its publication date", {
  tei <- function(when, line) {
    xml2::read_xml(paste0("<TEI><teiHeader><fileDesc><publicationStmt><date type='published' when='", when,
                          "'/></publicationStmt></fileDesc></teiHeader><text><body><p>Some text.</p>",
                          "<note place='foot'><p>", line, "</p></note></body></text></TEI>"))
  }
  line <- "Downloaded from http://online.ucpress.edu/collabra/article-pdf/4/1/3/468229/100.pdf by Eindhoven University of Technology user on 15 January 2024"
  expect_true(is.na(.grobid_published_date(tei("2024-01-15", line))))
  # another date in the header is that of the publication
  expect_equal(.grobid_published_date(tei("2018-01-26", line)), "2018-01-26")
  # the same date without such a line, or in a sentence about something else
  expect_equal(.grobid_published_date(tei("2024-01-15", "Published on 15 January 2024")), "2024-01-15")
  expect_equal(.grobid_published_date(tei("2024-01-15", "Downloaded from the website.")), "2024-01-15")
  expect_equal(.download_dates("Downloaded from http://a.b by guest on June 6, 2026"), "2026-06-06")
  expect_equal(.download_dates("Downloaded from http://a.b by guest on\n 06 June 2026 x Downloaded on 7 May 2025"),
               c("2026-06-06", "2025-05-07"))
  expect_equal(.download_dates("No date"), character(0))
})

test_that("the notes below a table are read with its caption", {
  f <- withr::local_tempfile(fileext = ".tei.xml")
  writeLines(paste0(
    "<TEI xmlns=\"http://www.tei-c.org/ns/1.0\"><teiHeader/><text><body><div><head>Results</head>",
    "<p>The groups differed, t(45) = 2.90, p = .006.</p></div>",
    "<figure type=\"table\" xml:id=\"tab_0\"><head>Table 1</head><label>1</label><figDesc>Means per group.</figDesc>",
    "<table><row><cell>A</cell><cell>2*</cell></row></table>",
    "<note><p>* p &lt; .05, ** p &lt; .01. Data: <ref type=\"url\" target=\"https://osf.io/abc12\">https://osf.io/abc12</ref></p></note></figure>",
    "<figure type=\"table\" xml:id=\"tab_1\"><head>Table 2</head><label>2</label><figDesc/>",
    "<table><row><cell>B</cell><cell>3</cell></row></table><note><p>N = 20.</p></note></figure>",
    "</body></text></TEI>"), f)
  paper <- .grobid_to_bibr(f)
  expect_true(paper_validate(paper))
  expect_equal(paper$table$caption, c(
    "Table 1 Means per group. * p < .05, ** p < .01. Data: https://osf.io/abc12", "Table 2 N = 20."))
  expect_equal(paper$text$text[match(paper$table$text_id, paper$text$text_id)], paper$table$caption)
  expect_equal(paper$url$text_id, paper$table$text_id[[1]])
  # the thresholds are known as such, and are no results
  p <- extract_p_values(paper)
  expect_equal(p$place, c("body", "table_note", "table_note"))
  p <- module_run(paper, "stat_p_exact")$table
  expect_equal(p$not_a_test %in% "marker", c(FALSE, TRUE, TRUE))
})
