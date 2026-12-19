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

test_that("paper_write - 12.6 keeps everything metacheck reads from publisher XML", {
  p <- read(xml_fmt("jats_cases.xml"))
  out <- withr::local_tempdir()
  json <- paper_write(p, "jats", out, "12.0")
  x <- jsonlite::read_json(json)

  # every 12.6 table, in bibr's order, and the new keys of existing tables
  expect_true(all(c("supplement", "subject", "related", "contributor", "review",
                    "review_text") %in% names(x)))
  expect_equal(x$metadata$article_type, "research-article")
  expect_equal(x$metadata$received_date, "2025-10-01")
  expect_equal(x$affiliation[[1]]$ror, "https://ror.org/02c2kyt77")
  expect_equal(x$funding[[1]]$funder_doi, "10.13039/501100001659")
  expect_equal(x$related[[1]]$relation, "preprint")

  # read back, the paper has every field it had: the dates, statements and
  # counts of the metadata, and the 12.6 columns and tables
  p2 <- read(json)
  for (k in .bibr12_v126$cols$metadata) {
    expect_equal(p2$info[[k]], p$info[[k]], info = k)
  }
  for (tbl in setdiff(names(.bibr12_v126$cols), "metadata")) {
    for (col in .bibr12_v126$cols[[tbl]]) {
      expect_equal(p2[[tbl]][[col]], p[[tbl]][[col]], info = paste0(tbl, "$", col))
    }
  }
  for (tbl in .bibr12_v126$tables) {
    expect_equal(as.data.frame(p2[[tbl]]), as.data.frame(p[[tbl]]), info = tbl)
  }
})

test_that("paper_write - a figure's image file survives a 12.6 file", {
  p <- read(xml_fmt("jats_cases.xml"))
  p$figure$image_file <- paste0("fig", seq_len(nrow(p$figure)), ".tif")
  out <- withr::local_tempdir()
  p2 <- read(paper_write(p, "jats", out, "12.0"))
  expect_equal(p2$figure$image_file, p$figure$image_file)
})

test_that("read - bibr's full 12.6 example keeps every key", {
  p <- read(test_path("fixtures", "bibr12", "publisher_xml_full_12_6.json"))
  expect_equal(p$info$received_date, "2025-10-01")
  expect_equal(p$info$copyright_year, 2026L)
  expect_equal(p$info$word_count, 4210L)
  expect_equal(p$related$relation, "preprint")
  expect_equal(p$funding$recipients[[1]], "Anna Smith")
  expect_equal(p$bib$relation, "supplements")
  expect_equal(p$figure$alt_text, "A bar chart of mean scores in two groups.")
  expect_equal(p$figure$image_file, "pone.0000001.g001.tif")
  expect_equal(p$table$header_rows, 2L)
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
  for (tbl in c("supplement", "subject", "related", "contributor", "review", "review_text")) {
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
