# bibr export schema 12.6 is the one paper format bibr and metacheck share:
# what metacheck writes from a publisher's XML is valid bibr 12.6, and what
# bibr writes as 12.6 reads into metacheck without losing its new keys.

xml_fmt <- function(name) test_path("fixtures", "formats", name)

test_that("paper_write - a paper read from publisher XML is valid bibr 12.6", {
  skip_if_not_installed("jsonvalidate")
  out <- withr::local_tempdir()
  for (name in c("jats_cases.xml", "wiley_cases.xml", "elsevier_cases.xml")) {
    p <- read(xml_fmt(name))
    json <- paper_write(p, sub("\\.xml$", "", name), out, "12.0")
    expect_equal(jsonlite::read_json(json)$schema_version, "12.6")
    expect_valid_bibr126(json)
  }
})

test_that("paper_write - 12.6 leaves out what only metacheck keeps", {
  p <- read(xml_fmt("jats_cases.xml"))
  out <- withr::local_tempdir()
  x <- jsonlite::read_json(paper_write(p, "jats", out, "12.0"))

  # bibr 12.6 keys are written
  expect_true(all(c("supplement", "subject", "contributor", "review",
                    "review_text") %in% names(x)))
  expect_equal(x$metadata$article_type, "research-article")
  expect_equal(x$affiliation[[1]]$ror, "https://ror.org/02c2kyt77")
  expect_equal(x$funding[[1]]$funder_doi, "10.13039/501100001659")

  # metacheck-only keys are not
  expect_false(any(.bibr12_metacheck_only$tables %in% names(x)))
  expect_false(any(.bibr12_metacheck_only$cols$metadata %in% names(x$metadata)))
  expect_false("recipients" %in% names(x$funding[[1]]))
  expect_false(any(vapply(x$bib, \(b) "relation" %in% names(b), logical(1))))
  expect_false(any(vapply(x$figure, \(f) "alt_text" %in% names(f), logical(1))))
  expect_false(any(vapply(x$table, \(t) "header_rows" %in% names(t), logical(1))))

  # the paper itself keeps them
  expect_equal(p$related$relation, "preprint")
  expect_equal(p$info$received_date, "2025-10-01")
})

test_that("read - bibr's own 12.6 export keeps its new keys", {
  p <- read(test_path("fixtures", "bibr12", "publisher_xml_12_6.json"))
  expect_equal(p$info$schema_version, "12.6")
  expect_equal(p$info$article_type, "research-article")
  expect_equal(p$supplement$file_name, "s1_data.csv")
  expect_equal(p$supplement$text_id, 2L)
  expect_equal(p$subject$code[2], "open-data")
  expect_equal(p$contributor$family, c("Editor", "Reviewer"))
  expect_equal(p$review$review_type, c("referee_report", "author_response"))
  expect_equal(p$review_text$text, c("The reviewer liked it.", "We thank the reviewer."))
  expect_false(any(p$review_text$text %in% p$text$text))
  expect_equal(p$affiliation$ror, "https://ror.org/02c2kyt77")
  expect_equal(p$funding$funder_doi, "10.13039/501100001659")
  expect_true("table_id" %in% names(p$url))
  expect_true("title_formatted" %in% names(p$info))
})

test_that("read - a bibr 12.x export without the 12.6 tables has them empty", {
  p <- read(test_path("fixtures", "bibr12", "full.json"))
  for (tbl in c("supplement", "subject", "contributor", "review", "review_text")) {
    expect_equal(NROW(p[[tbl]]), 0L, info = tbl)
  }
})

test_that("paper_write - a format bibr does not list is written as unknown", {
  p <- read(xml_fmt("wiley_cases.xml"))
  out <- withr::local_tempdir()
  x <- jsonlite::read_json(paper_write(p, "wiley", out, "12.0"))
  expect_equal(x$source$input_format, "unknown")
  expect_equal(p$info$input_format, "xml")
})
