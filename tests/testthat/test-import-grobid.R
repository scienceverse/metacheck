# grobid_to_bibr ----

testthat::local_mocked_bindings(
  online = \(...) TRUE
)

test_that("grobid_to_bibr", {
  expect_true(is.function(metacheck::grobid_to_bibr))
  expect_true(is.function(metacheck:::.grobid_to_bibr))
  expect_no_error(helplist <- help(grobid_to_bibr, metacheck))

  expect_error(grobid_to_bibr(1))
}, "mock")

test_that("1 paper, fail", {
  # empty: fails to parse under both the strict TEI route and the lenient
  # publisher-XML recovery route (a malformed-but-recoverable TEI fragment no
  # longer fails here, now that .read_xml_fulltext() reads such files on
  # purpose; see #741)
  xml_file <- test_path("fixtures", "problems", "corrupt.xml")
  expect_warning(paper <- grobid_to_bibr(xml_file, NULL))
  expect_null(paper)
}, "mock")

test_that("multiple paper, one fails", {
  xml_file <- c(
    test_path("fixtures", "formats", "preprint.pdf.tei.xml"),
    test_path("fixtures", "problems", "corrupt.xml")
  )
  expect_warning( paper <- grobid_to_bibr(xml_file, NULL) )
  expect_equal(length(paper), 1)
  # the source is the PDF Grobid read
  expect_equal(paper[[1]]$info$file_name, "preprint.pdf")
}, "mock")


test_that("1 paper, NULL save_path, no CR lookup", {
  xml_file <- demofile("xml")
  paper <- grobid_to_bibr(xml_file, NULL)

  expect_s3_class(paper, "scivrs_paper")
  expect_contains(paper$bib$doi, "10.0000/0123456789")
  expect_equal(nrow(paper$bib_match), 0)
  expect_true(paper_validate(paper))
  # the source is the PDF; Grobid and its version are the producer
  expect_equal(paper$info$input_format, "pdf")
  expect_equal(paper$extraction$producer$name, "grobid")
  expect_match(paper$extraction$producer$version, "0\\.\\d\\.\\d")

  expect_length(paper$info$keywords[[1]], 0)
  expect_contains(paper$bib$authors, "Smith, F")

  expect_equal(paper$table$table_id, 1)
  # a caption is a text row without a section, which the table points at
  cap <- paper$text[paper$text$text_id == paper$table$text_id, ]
  expect_equal(nrow(cap), 1)
  expect_true(is.na(cap$section_id))

  expect_equal(paper$figure$figure_id, 1:2)
  expect_true(all(is.na(paper$text$section_id[paper$text$text_id %in% paper$figure$text_id])))
}, "mock")


test_that("1 paper, save_path, no CR lookup", {
  xml_file1 <- system.file("demos/to_err_is_human.xml", package = "metacheck")
  paper1 <- grobid_to_bibr(xml_file1, NULL)

  xml_file2 <- system.file("demos/to_err_is_human.xml", package = "metacheck")
  save_path <- withr::local_tempdir()
  json_path <- grobid_to_bibr(xml_file2, save_path)
  paper2 <- read(json_path)
  expect_true(paper_validate(paper2))
  # JSON round-trip may add template columns, change int/numeric types,
  # or convert list columns to different representations
  compare_shared <- function(a, b) {
    cols <- intersect(names(a), names(b))
    # skip list/data.frame columns that don't survive JSON round-trip identically
    atomic_cols <- cols[sapply(cols, function(col) is.atomic(a[[col]]) && is.atomic(b[[col]]))]
    a <- a[, atomic_cols, drop = FALSE]
    b <- b[, atomic_cols, drop = FALSE]
    for (col in atomic_cols) {
      if (is.numeric(a[[col]]) && is.numeric(b[[col]])) {
        a[[col]] <- as.numeric(a[[col]])
        b[[col]] <- as.numeric(b[[col]])
      }
    }
    expect_setequal(a, b)
  }
  suppressWarnings({
    compare_shared(paper1$info,    paper2$info)
    compare_shared(paper1$author,  paper2$author)
    compare_shared(paper1$eq,      paper2$eq)
    compare_shared(paper1$figure,  paper2$figure)
    compare_shared(paper1$url,     paper2$url)
    compare_shared(paper1$section, paper2$section)
    compare_shared(paper1$table,   paper2$table)
    compare_shared(paper1$text,    paper2$text)
    compare_shared(paper1$xref,    paper2$xref)

    # authors not converting right yet?
    p1bib <- paper1$bib; p2bib <- paper2$bib
    p1bib$authors <- NULL; p2bib$authors <- NULL
    compare_shared(p1bib, p2bib)
  })
}, "mock")


test_that("multiple papers, NULL save_path, no CR lookup", {
  xml_file <- c(
    test_path("fixtures", "formats", "preprint.pdf.tei.xml"),
    test_path("fixtures", "formats", "published.pdf.tei.xml")
  )

  papers <- grobid_to_bibr(xml_file, save_path = NULL)
  expect_s3_class(papers, "scivrs_paperlist")
  expect_true(paper_validate(papers[[1]]))
  expect_true(paper_validate(papers[[2]]))
}, "mock")


test_that("multiple papers, save_path, no CR lookup", {
  xml_file <- c(
    test_path("fixtures", "formats", "preprint.pdf.tei.xml"),
    test_path("fixtures", "formats", "published.pdf.tei.xml")
  )
  save_path <- withr::local_tempdir()
  zip_path <- grobid_to_bibr(xml_file, save_path)
  expect_equal(length(zip_path), 2)
  papers <- read(zip_path)
  expect_s3_class(papers, "scivrs_paperlist")
}, "mock")


test_that("1 paper, NULL save_path, CR lookup", {
  skip("CrossRef problems")
  xml_file <- demofile("xml")
  paper_cr <- grobid_to_bibr(xml_file, NULL, TRUE)
  expect_equal(paper_cr$bib_match$service[[1]], "crossref")
}, "mock")


test_that("multiple papers, NULL save_path, CR lookup", {
  skip("CrossRef problems")

  xml_file <- c(
    demofile("xml"),
    demofile("xml")
  )
  papers_cr <- grobid_to_bibr(xml_file, NULL, TRUE)
  expect_equal(papers_cr[[1]]$bib_match$service[[1]], "crossref")
  expect_equal(papers_cr[[2]]$bib_match$service[[2]], "crossref")
}, "mock")

# read ----

test_that("read", {
  expect_true(is.function(metacheck::read))
  expect_no_error(helplist <- help(read, metacheck))

  expect_error(read(bad_arg))
})

test_that("read grobid xml", {
  xml_file <- demofile("xml")
  title <- "To Err is Human: An Empirical Investigation"

  obs_xml <- read(xml_file)
  expect_s3_class(obs_xml, "scivrs_paper")
  expect_equal(obs_xml$info$title, title)

})

test_that("bibr file", {
  bibr_file <- demofile("json")
  obs_bibr <- read(bibr_file)
  expect_s3_class(obs_bibr, "scivrs_paper")
  expect_match(obs_bibr$info$title, "To Err is Human")
})

test_that("both grobid xml and bibr", {
  xml_file <- test_path("fixtures", "formats", "preprint.pdf.tei.xml")
  json_file <- demofile("json")

  file_path <- c(xml_file, json_file)
  obs <- read(file_path)
  expect_equal(length(obs), 2)
  expect_s3_class(obs, "scivrs_paperlist")
})

test_that("a link with a query string is read", {
  f <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0(
    "<TEI xmlns=\"http://www.tei-c.org/ns/1.0\"><teiHeader/><text><body><div><head>Data</head>",
    "<p>The gridded soil data are available at <ref type=\"url\" ",
    "target=\"https://daac.ornl.gov/cgi-bin/dsviewer.pl?ds_id=2358\">ORNL DAAC</ref> ",
    "for download.</p></div></body></text></TEI>"), f)
  expect_no_error(p <- .grobid_to_bibr(f))
  expect_equal(p$url$href, "https://daac.ornl.gov/cgi-bin/dsviewer.pl?ds_id=2358")
  expect_equal(p$url$link_text, "ORNL DAAC")
})

# convert_grobid ----

test_that("convert_grobid", {
  expect_true(is.function(metacheck::convert_grobid))
  expect_no_error(helplist <- help(convert_grobid, metacheck))

  expect_error(convert_grobid(bad_arg))

  filename <- "wrongfile.pdf"
  expect_error(convert_grobid(filename), "Files do not exist")

  filename <- c("wrongfile.pdf", "wrongfile.pdf")
  expect_error(convert_grobid(filename), "Files do not exist")
}, "mock")

test_that("convert_grobid - a folder: an empty one gives a warning, and the page and consolidate arguments reach each file", {
  local_mocked_bindings(.grobid_isalive = function(api_url, error = TRUE) TRUE)
  empty <- withr::local_tempdir()
  expect_warning(xmls <- convert_grobid(empty, empty, api_url = "https://grobid.example.org"),
                 "There are no PDF files in the directory")
  expect_equal(xmls, character(0))

  # two PDFs, and a file whose name only contains ".pdf"
  dir <- withr::local_tempdir()
  for (name in c("a.pdf", "b.PDF", "notes.pdf.txt")) writeLines("%PDF-1.5", file.path(dir, name))
  out <- withr::local_tempdir()
  sent <- list()
  httr2::local_mocked_responses(function(req) {
    sent[[length(sent) + 1L]] <<- req$body$data
    httr2::response(body = charToRaw("<TEI/>"))
  })
  xmls <- suppressMessages(
    convert_grobid(dir, out, api_url = "https://grobid.example.org", start_page = 2, end_page = 5,
                   consolidate_citations = 1, consolidate_header = 1, consolidate_funders = 1)
  )
  expect_equal(sort(basename(xmls)), c("a.xml", "b.xml"))
  expect_equal(length(sent), 2)
  field <- function(name) vapply(sent, \(d) as.character(d[[name]]), "")
  expect_equal(field("start"), c("2", "2"))
  expect_equal(field("end"), c("5", "5"))
  expect_equal(field("consolidateCitations"), c("1", "1"))
  expect_equal(field("consolidateHeader"), c("1", "1"))
  expect_equal(field("consolidateFunders"), c("1", "1"))
})

test_that("invalid URL error", {
  filename <- demofile("pdf")
  expect_error(suppressWarnings(
    convert_grobid(filename, api_url = "notawebsite")
  ))

  # URL without http/https detected"
  expect_error(suppressWarnings(
    convert_grobid(filename, api_url = "kermitt2-grobid.hf.space")
    ))
}, "mock")


test_that("non-Grobid URL rejected", {
  filename <- demofile("pdf")
  expect_error(convert_grobid(filename, api_url = "https://google.com"))
}, "mock")


test_that("bad PDF", {
  filename <- test_path("fixtures", "problems", "xml_with_pdf_extension.pdf")
  # a folder is given, so the error is the bad PDF, not the missing folder
  out <- withr::local_tempdir()
  expect_error(convert_grobid(filename, out, api_url = grobid_url))

  filename2 <- c(filename, "wrongfile.pdf")
  expect_error( x <- convert_grobid(filename2, out, api_url = grobid_url) )
  # expect_warning( x <- convert_grobid(filename2), "2 of 2 files did not convert")
  # exp <- c(NA_character_, NA_character_)
  # names(exp) <- filename2
  # expect_equal(x, exp)
}, "mock")


test_that("makes missing save directory - single", {
  newdir <- file.path(withr::local_tempdir(), "testnewdir")

  # single file, path with uncreated dir
  save_path <- file.path(newdir, "file.xml")
  file_path <- demofile("pdf")
  obs_path <- convert_grobid(file_path, save_path = save_path,
                             api_url = grobid_url)
  expect_true(dir.exists(newdir))
  expect_equal(obs_path, save_path)
}, "mock")

test_that("makes missing save directory - multiple", {
  save_path <- file.path(withr::local_tempdir(), "testnewdir")

  # multiple files with uncreated dir
  f1 <- test_path("fixtures", "debruine")
  filename <- list.files(f1, "pdf", full.names = TRUE)[1:2]
  obs_path <- convert_grobid(filename, save_path = save_path,
                             api_url = grobid_url)
  exp_path <- sub(paste0("^", f1 , "/"), "", filename) |>
    sub("\\.pdf", "\\.xml", x = _) |>
    file.path(save_path, x = _) |>
    setNames(filename)
  expect_true(dir.exists(save_path))
  expect_equal(obs_path, exp_path)
  expect_true(file.exists(exp_path[[1]]))
  expect_true(file.exists(exp_path[[2]]))
}, "mock")

test_that("makes missing save directory - specific", {
  newdir <- file.path(withr::local_tempdir(), "testnewdir")

  # multiple files with uncreated dir and specific file names (no .xml)
  save_path <- file.path(newdir, c("A", "B"))
  dir <- test_path("fixtures", "debruine")
  filename <- list.files(dir, "pdf", full.names = TRUE)[1:2]
  obs_path <- convert_grobid(filename, save_path = save_path,
                             api_url = grobid_url)
  exp_path <- paste0(save_path, ".xml") |> setNames(filename)
  expect_true(dir.exists(newdir))
  expect_equal(obs_path, exp_path)
  expect_true(file.exists(exp_path[[1]]))
  expect_true(file.exists(exp_path[[2]]))
}, "mock")

test_that("defaults", {
  pdf <- demofile("pdf")
  paper <- convert_grobid(pdf, NULL, api_url = grobid_url)
  expect_s3_class(paper, "scivrs_paper")

  # save to withr::local_tempdir
  dir <- withr::local_tempdir()
  xml_file <- convert_grobid(pdf, dir, api_url = grobid_url)
  exp <- file.path(dir, "to_err_is_human.xml")
  expect_equal(xml_file, exp)

  # parameters
  # https://grobid.readthedocs.io/en/latest/Grobid-service/

  default_params <- list(
    start=-1,
    end=-1,
    consolidate_citations=0, # 0, 1, 2
    consolidate_header=0, # 0, 1, 2, 3
    consolidate_funders=0, # 0, 1, 2
    includeRawAffiliations=0,
    includeRawCitations=0,
    includeRawCopyrights=0,
    teiCoordinates=list(),
    segmentSentences=0,
    generateIDs=0,
    flavor=NULL # https://grobid.readthedocs.io/en/latest/Grobid-specialized-processes/
  )
}, "mock")

test_that("reference consolidation", {
  xml_file <- demofile("xml")
  xml_text <- readLines(xml_file, warn = FALSE) |>
    paste(collapse = "\n") |>
    # fixes a glitch that stops grobid xml from being read
    gsub(' xmlns="http://www.tei-c.org/ns/1.0"', "",
         x = _, fixed = TRUE
    )
  xml <- xml2::read_xml(xml_text)

  pdf <- demofile("pdf")
  paper0 <- convert_grobid(pdf, NULL, api_url = grobid_url, consolidate_citations = 0)
  paper1 <- convert_grobid(pdf, NULL, api_url = grobid_url, consolidate_citations = 1)
  paper2 <- convert_grobid(pdf, NULL, api_url = grobid_url, consolidate_citations = 2)

  ref_n <- 4
  wrongtitle <- "Equivalence Testing for Psychological Research"
  righttitle <- "Equivalence Testing for Psychological Research: A Tutorial"
  expect_equal(paper0$bib$title[[ref_n]], wrongtitle)
  expect_equal(paper1$bib$title[[ref_n]], righttitle)
  expect_equal(paper2$bib$title[[ref_n]], wrongtitle)

  rightauthors <- "Lakens, Daniël; Scheel, Anne M; Isager, Peder M"
  wrongauthors <- "Lakens, Daniël"
  expect_equal(paper0$bib$authors[[ref_n]], wrongauthors)
  expect_equal(paper1$bib$authors[[ref_n]], rightauthors)
  expect_equal(paper2$bib$authors[[ref_n]], wrongauthors)
}, "mock")

test_that("change start and end pages", {
  save_path <- withr::local_tempdir()
  pdf <- demofile("pdf")
  xml_path <- convert_grobid(pdf, save_path, api_url = grobid_url,
                         start = 2, end = 3)
  xml <- xml2::read_html(xml_path)
  body <- xml2::xml_find_all(xml, "//body") |> xml2::xml_text()

  p1 <- "Although intentional dishonesty might be a successful way to boost creativity"
  p2 <- "We also asked researchers to rate how useful they found the checklist or app on a scale"
  p3 <- "On average researchers in the experimental condition found the app marginally significantly more useful"
  p4 <- "The authors declare a conflict of interest."

  expect_false(grepl(p1, body, fixed = TRUE))
  expect_true(grepl(p2, body, fixed = TRUE))
  expect_true(grepl(p3, body, fixed = TRUE))
  expect_false(grepl(p4, body, fixed = TRUE))
}, "mock")

test_that("batch - directory", {
  grobid_dir <- test_path("fixtures", "debruine")
  save_path <- withr::local_tempdir()

  xml_files <- convert_grobid(grobid_dir, save_path, api_url = grobid_url)
  actual <- list.files(save_path, "\\.xml")
  expected <- list.files(grobid_dir, "\\.xml")
  expect_equal(actual, expected)
}, "mock")

test_that("batch - multiple filenames", {
  grobid_dir <- test_path("fixtures", "debruine")
  save_path <- withr::local_tempdir()

  filenames <- list.files(grobid_dir, ".pdf", full.names = TRUE)
  xml_files <- convert_grobid(filenames[2:3], save_path, api_url = grobid_url)
  actual <- list.files(save_path, "\\.xml")
  expected <- list.files(grobid_dir, "\\.xml")[2:3]
  expect_equal(actual, expected)
}, "mock")

test_that(".grobid_isalive", {
  expect_true(is.function(metacheck:::.grobid_isalive))

  expect_error(suppressWarnings(.grobid_isalive()))

  # not a url
  api_url <- "grobid"
  expect_error(.grobid_isalive(api_url))
  expect_false(.grobid_isalive(api_url, error = FALSE))

  # url, not grobid
  api_url <- "https://google.com"
  expect_error(.grobid_isalive(api_url))
  expect_false(.grobid_isalive(api_url, error = FALSE))

  api_url <- grobid_url
  alive <- .grobid_isalive(api_url, error = FALSE)
  expect_in(alive, c(TRUE, FALSE))
}, "mock")

test_that("null section import", {
  xml_file <- test_path("fixtures", "problems", "203020.xml")
  # written to a temporary folder: written next to the fixture, every test run
  # changed 203020.json in the package source
  dir <- withr::local_tempdir()
  json <- convert(xml_file, dir)

  paper <- read(json)
  expect_true(!any(is.na(paper$section$section_id)))
})



test_that("in-text refs", {
  # grobid XML like this borks things:

  # The learning bias for the self condition and the learning bias for the stranger condition were not significantly correlated, r(76) = .10, p = .386 (see <ref type="url" target="https://journals.sagepub.com/doi/suppl/10.1177/0956797617737129">Fig</ref>. <ref type="figure" target="#fig_1">S3b</ref> <ref type="url" target="https://journals.sagepub.com/doi/suppl/10.1177/0956797617737129">in the Supplemental Material</ref>).</p><p>Strikingly, we found that participants with an optimistic learning bias for strangers donated on average almost 3 times as much to charity as participants with a pessimistic learning bias for strangers, t(74) = 2.26, p = .026 (see Fig. <ref type="figure" target="#fig_2">4</ref>). Individual differences in the magnitude of vicarious optimism for strangers were positively correlated with donations to charity, r(76) = .26, p = .02 (see <ref type="url" target="https://journals.sagepub.com/doi/suppl/10.1177/0956797617737129">Fig</ref>. <ref type="figure" target="#fig_2">S4b</ref> <ref type="url" target="https://journals.sagepub.com/doi/suppl/10.1177/0956797617737129">in the Supplemental Material). This  relationship was robust to controlling for the magnitude  of the optimistic learning bias for self, age, gender,  education, and income, partial r(70) = .29, p = .012 (see  the Supplemental Material</ref> for details).
  xml_file <- test_path("fixtures", "problems", "0956797617737129.xml")
  # paper <- read(xml_file)
  # x <- grep("Strikingly", paper$text$text)
  # txt <- paper$text$text[[x]]
  # expect_false(grepl("journals.sagepub.com", txt, fixed = TRUE))


  xml_text <- readLines(xml_file, warn = FALSE) |>
    paste(collapse = "\n") |>
    # fixes a glitch that stops grobid xml from being read
    gsub(' xmlns="http://www.tei-c.org/ns/1.0"', "",
         x = _, fixed = TRUE
    )

  xml <- xml2::read_xml(xml_text)
  text <- .tei_text(xml)
  x <- grep("Strikingly", text$text)
  expect_false(grepl("<ref", text$text[[x]], fixed = TRUE))
  expect_true(grepl("<ref", text$formatted[[x]], fixed = TRUE))
  expect_true(length(unique(text$paragraph_id)) > 1)
})


test_that("URL in text", {
  skip("no test yet")
  xml_file <- "data-raw/psychsci/grobid_0.9.0-crf/0956797616647519.xml"
  xml_text <- readLines(xml_file, warn = FALSE) |>
    paste(collapse = "\n") |>
    # fixes a glitch that stops grobid xml from being read
    gsub(' xmlns="http://www.tei-c.org/ns/1.0"', "",
         x = _, fixed = TRUE
    ) |>
    gsub("Fig\\. (\\d{1,2})(\\s*\\.)?", "Fig \\1", x = _) |>
    gsub("Figure\\. (\\d{1,2})(\\s*\\.)?", "Figure \\1", x = _) |>
    gsub("Tab\\. (\\d{1,2})(\\s*\\.)?", "Tab \\1", x = _) |>
    gsub("Table\\. (\\d{1,2})(\\s*\\.)?", "Table \\1", x = _)

  xml <- xml2::read_xml(xml_text)
  text2 <- .tei_text(xml)
#   grep("doi", text$text, fixed = TRUE)
})

test_that("OSF view_only links", {
  xml_path <- test_path("fixtures", "problems", "0956797615569889.xml")
  xml <- .xml_read_grobid(xml_path)
  paper <- grobid_to_bibr(xml_path, NULL)
  obs <- text_search(paper, "view_only")$text
  exp <- "The stimuli used in the main think/no-think task reported in this article are available at https://osf.io/t9j8e/?view_only=f171281f212f4435917b16a9e581a73b."
  expect_equal(obs, exp)

  # .tei_text (retains rogue spaces)
  text <- .tei_text(xml)
  obs <- text_search(text, "view_only")$text
  exp <- "The stimuli used in the main think/no-think task reported in this article are available at https://osf.io/t9j8e/?view_only=f171 281f212f4435917b16a9e581a73b."
  expect_equal(obs, exp)

  # .process_full_text
  full_text <- data.frame(
    p = 1,
    div = 1,
    section = 1,
    header = "demo",
    formatted = c("<p>The stimuli used in the main think/no-think task reported in this article are available at <ref type=\"url\" target=\"https://osf.io/t9j8e/?view_only=f171281f212f4435917b16a9e581a73b\">https://osf.io/t9j8e/?view_only=f171  281f212f4435917b16a9e581a73b</ref>. The complete Open Practices Disclosure for this article can be found at <ref type=\"url\" target=\"http://pss.sagepub.com/content/by/supplemental-data\">http://pss.sagepub  .com/content/by/supplemental-data</ref>.</p>",
    "<p>No urls here!</p>",
    "<p>A non-problematic <ref type=\"url\" target=\"https://osf.io/t9j8e\">URL</ref>.</p>"
  ))

  text <- .process_full_text(full_text)
  exp <- c("The stimuli used in the main think/no-think task reported in this article are available at https://osf.io/t9j8e/?view_only=f171  281f212f4435917b16a9e581a73b.",
           "The complete Open Practices Disclosure for this article can be found at http://pss.sagepub  .com/content/by/supplemental-data.",
           "No urls here!",
           "A non-problematic URL.")
  expect_equal(text$text, exp)
})

test_that(".process_full_text puts every reference back where it stood, and parses only sentences with markup", {
  ref <- function(n) sprintf('<ref type="bibr" target="#b%d">(Same, 2020)</ref>', n)
  full_text <- data.frame(p = 1:2, div = 1, section = 1, header = "demo", formatted = c(
    sprintf("<p>First %s. Then %s and %s again.</p>", ref(1), ref(2), ref(1)),
    sprintf("<p>Other %s here. This &amp; that. No reference  here. Nor there.</p>", ref(1))
  ))

  parsed <- 0L
  read_html <- xml2::read_html
  local_mocked_bindings(read_html = function(...) {
    parsed <<- parsed + 1L
    read_html(...)
  }, .package = "xml2")
  obs <- .process_full_text(full_text)

  expect_equal(obs$text, c("First (Same, 2020).", "Then (Same, 2020) and (Same, 2020) again.",
                           "Other (Same, 2020) here.", "This & that.", "No reference  here.", "Nor there."))
  expect_equal(obs$formatted, c(sprintf("First %s.", ref(1)), sprintf("Then %s and %s again.", ref(2), ref(1)),
                                sprintf("Other %s here.", ref(1)), "This &amp; that.", NA, NA))
  expect_equal(parsed, 4)
})

test_that(".process_full_text leaves a text that only looks like the key of a reference as it is", {
  full_text <- data.frame(p = 1:2, div = 1, section = 1, header = "demo", formatted = c(
    '<p>See <ref type="bibr" target="#b0">(A, 2020)</ref> and {{ref9-9}} here. The page used {{ref9-8}} there.</p>',
    '<p>Then <ref type="bibr" target="#b1">(B, 2021)</ref> came.</p>'
  ))
  expect_equal(.process_full_text(full_text)$text,
               c("See (A, 2020) and {{ref9-9}} here.", "The page used {{ref9-8}} there.", "Then (B, 2021) came."))

  # without any reference
  full_text <- data.frame(p = 1, div = 1, section = 1, header = "demo", formatted = "<p>It used {{ref1-1}} there.</p>")
  expect_equal(.process_full_text(full_text)$text, "It used {{ref1-1}} there.")

  # the very key of a reference, after it, before it and inside it
  ref <- '<ref type="bibr" target="#b0">(A, 2020)</ref>'
  full_text <- data.frame(p = 1:3, div = 1, section = 1, header = "demo", formatted = c(
    sprintf("<p>See %s for the template {{ref1-1}}.</p>", ref),
    sprintf("<p>The template {{ref2-1}} is by %s.</p>", ref),
    '<p>It is <ref type="bibr" target="#b0">{{ref3-2}}</ref> or {{ref3-1}}.</p>'
  ))
  expect_equal(.process_full_text(full_text)$text,
               c("See (A, 2020) for the template {{ref1-1}}.", "The template {{ref2-1}} is by (A, 2020).",
                 "It is {{ref3-2}} or {{ref3-1}}."))
})

test_that(".process_full_text: an empty reference does not take in the text up to the next one", {
  # the sentences between the two became one row
  text_of <- function(formatted) {
    .process_full_text(data.frame(p = seq_along(formatted), div = 1, section = 1,
                                  header = "demo", formatted = formatted))$text
  }
  ref <- '<ref type="bibr" target="#b0">(A, 2020)</ref>'
  empty <- sprintf('<p>We saw it <ref type="bibr"/>. The second sentence is here. And a third %s.</p>', ref)
  exp <- c("We saw it .", "The second sentence is here.", "And a third (A, 2020).")
  expect_equal(text_of(empty), exp)
  # with the same reference in a paragraph before it
  expect_equal(text_of(c(sprintf("<p>First %s.</p>", ref), empty)), c("First (A, 2020).", exp))
})

test_that("read: an empty link is not cut at the question mark of its address", {
  # the end of the address became text, and the link was missing from the url table
  address <- "https://dataverse.harvard.edu/dataset.xhtml?PersistentId=doi:10.7910/DVN/ABC"
  xml <- c(
    tei = paste0(
      '<TEI xmlns="http://www.tei-c.org/ns/1.0"><teiHeader/><text><body><div><head>Data</head>',
      '<p>The data are here <ref type="url" target="', address, '"/> for all. They are complete.</p>',
      '<p>See also <ref type="url" target="', address, '"/> and <ref type="bibr" target="#b0">(A, 2020)</ref>.</p>',
      "</div></body></text></TEI>"),
    jats = paste0(
      '<article xmlns:xlink="http://www.w3.org/1999/xlink"><front/><body><sec><title>Data</title>',
      '<p>The data are here <ext-link xlink:href="', address, '"/> for all. They are complete.</p>',
      '<p>See also <ext-link xlink:href="', address, '"/> and <xref ref-type="bibr" rid="r1">(A, 2020)</xref>.</p>',
      "</sec></body></article>")
  )
  for (x in xml) {
    f <- withr::local_tempfile(fileext = ".xml")
    writeLines(x, f)
    paper <- read(f)
    expect_equal(paper$text$text, c("The data are here for all.", "They are complete.", "See also and (A, 2020)."))
    expect_equal(paper$url$href, c(address, address))
  }
})

test_that(".process_full_text collapses GROBID's doi.org/https line-wrap whitespace (issue #411)", {
  # GROBID's PDF-to-text extraction sometimes re-flows a PDF column/line-wrap
  # boundary as a literal space, splitting a repository DOI/URL right where
  # it happened to wrap -- confirmed live against real corpus papers as both
  # "https ://..." and "doi. org/..." / "doi.org/ 10....". Every current
  # doi\.org regex in the archive-*.R backends then fails to match.
  full_text <- data.frame(
    p = 1, div = 1, section = 1, header = "demo",
    formatted = c(
      "<p>Data are available at https ://doi. org/10.5061/dryad.m20hf10.</p>",
      "<p>See also https://doi.org/ 10.5281/zenodo.5070812.</p>",
      "<p>A normal http://example.com/page link, unaffected.</p>"
    ))

  obs <- .process_full_text(full_text)
  exp <- c("Data are available at https://doi.org/10.5061/dryad.m20hf10.",
           "See also https://doi.org/10.5281/zenodo.5070812.",
           "A normal http://example.com/page link, unaffected.")
  expect_equal(obs$text, exp)
})

test_that(".process_full_text collapses more GROBID line-wrap whitespace shapes (issue #458)", {
  # A 50-paper re-validation of #411's fix found 23 papers still corrupted by
  # the same underlying GROBID line-wrap artifact, just at a different
  # position than the two patterns #411 already covers. These additional
  # cases are real corrupted text from 6 of those papers (one per fixed
  # anchor added), confirmed to resolve correctly against the real DOI/URL.
  full_text <- data.frame(
    p = 1, div = 1, section = 1, header = "demo",
    formatted = c(
      "<p>See https://zenodo. org/ record/8347003 for the data.</p>",
      "<p>Available at https://doi. org/ 10.17026/ dans-zqs-g6cn.</p>",
      "<p>Hosted at 10.5061/dryad. dz08kprzw as a Dryad package.</p>",
      "<p>DOI: https://doi.org/10.13020/ 1f35-rn20.</p>",
      "<p>Zenodo record 10.5281/ zenodo.5810881 holds the materials.</p>",
      "<p>A normal reference (Smith et al., 2020) stays untouched.</p>"
    ))

  obs <- .process_full_text(full_text)
  exp <- c("See https://zenodo.org/record/8347003 for the data.",
           "Available at https://doi.org/10.17026/dans-zqs-g6cn.",
           "Hosted at 10.5061/dryad.dz08kprzw as a Dryad package.",
           "DOI: https://doi.org/10.13020/1f35-rn20.",
           "Zenodo record 10.5281/zenodo.5810881 holds the materials.",
           "A normal reference (Smith et al., 2020) stays untouched.")
  expect_equal(obs$text, exp)
})

test_that(".process_full_text's issue #458 anchors never fire on ordinary prose", {
  # Each sentence specifically targets one new anchor's literal substring in
  # a way that must NOT be collapsed: a real URL immediately followed by
  # ordinary prose (the risk the general "collapse any URL-like whitespace"
  # approach had and this fix deliberately avoids), and three sentences
  # using "dryad"/"zenodo"/"records" as ordinary English words, not as part
  # of a host or DOI suffix.
  full_text <- data.frame(
    p = 1, div = 1, section = 1, header = "demo",
    formatted = c(
      "<p>See https://doi.org/10.5061/dryad.abc123 (Smith et al., 2020).</p>",
      "<p>We studied the dryad population over several years.</p>",
      "<p>Our approach was zenodo-adjacent in spirit.</p>",
      "<p>The records/datasets we collected were extensive.</p>"
    ))

  obs <- .process_full_text(full_text)
  exp <- c("See https://doi.org/10.5061/dryad.abc123 (Smith et al., 2020).",
           "We studied the dryad population over several years.",
           "Our approach was zenodo-adjacent in spirit.",
           "The records/datasets we collected were extensive.")
  expect_equal(obs$text, exp)
})

test_that("p. 100", {
  full_text <- data.frame(
    p = 1,
    div = 1,
    section = 1,
    header = "demo",
    formatted = c(
      '<p>The authors used structural equation modeling (SEM) assuming linear relationships between the variables, and it is essential to test this assumption <ref type="bibr">(Bentler &amp; Chou, 1987, p. 86;</ref> <ref type="bibr">Ullman, 2007, p. 683)</ref>.</p>'
    ))

  obs <- .process_full_text(full_text)
  exp <- c("The authors used structural equation modeling (SEM) assuming linear relationships between the variables, and it is essential to test this assumption (Bentler & Chou, 1987, p. 86; Ullman, 2007, p. 683).")
  expect_equal(obs$text, exp)

  # not in ref
  fmt <- 'This research (Frith &amp; Singer, 2008, p. 3876).'
  full_text <- data.frame(
    p = 1,
    div = 1,
    section = 1,
    header = "demo",
    formatted = fmt
  )

  obs <- .process_full_text(full_text)
  exp <- "This research (Frith & Singer, 2008, p. 3876)."
  expect_equal(obs$text, exp)
  expect_equal(obs$formatted, fmt)
})


test_that("<head>", {
  xml_path <- test_path("fixtures/problems/0956797615569889.xml")

  # remove from text, but keep in section list
  paper <- grobid_to_bibr(xml_path, NULL)
  expect_equal(grep("^Results$", paper$section$header) |> length(), 1)
  expect_equal(grep("^Results$", paper$text$text) |> length(), 0)
})

test_that("bibstruct", {
  xml_text <- '<listBibl><biblStruct status="extracted" xml:id="b37">
	<monogr>
		<title level="m" type="main">When are organizations punished for organizational misconduct? A review and research agenda</title>
		<author>
			<persName><forename type="first">M</forename><forename type="middle">H</forename><surname>Mcdonnell</surname></persName>
		</author>
		<author>
			<persName><forename type="first">S</forename><surname>Nurmohamed</surname></persName>
		</author>
		<idno type="DOI">10.1016/j.riob.2021.100150</idno>
		<ptr target="https://doi.org/10.1016/j.riob.2021.100150" />
		<imprint>
			<date type="published" when="2021">2021</date>
		</imprint>
	</monogr>
	<note>Research in Organizational Behavior, 41, Article 100150</note>
	<note type="raw_reference">McDonnell, M. H., &amp; Nurmohamed, S. (2021). When are organizations punished for organizational misconduct? A review and research agenda. Research in Organizational Behavior, 41, Article 100150. https://doi.org/10.1016/j .riob.2021.100150</note>
</biblStruct></listBibl>'
  xml <- xml2::read_xml(xml_text)
  bib <- .tei_bib(xml)
  exp <- "When are organizations punished for organizational misconduct? A review and research agenda"
  expect_equal(bib$title, exp)
})


test_that("GROBID TEI edge cases load; the paper DOI comes from the header only (U17)", {
  # a page range with only `from`, a reference without a raw-text note and a
  # link without text stopped the whole paper; the DOI fell back to the first
  # reference's DOI
  p <- .grobid_to_bibr(test_path("fixtures", "grobid_edge.xml"))
  expect_false(identical(p$info$doi, "10.1234/first.reference"))
  expect_equal(p$bib$first_page[p$bib$bib_id == 1], "12")
  expect_equal(nrow(p$bib), 3)
})

test_that("the reference list's heading keeps its type in a back section of another type", {
  # grobid found no reference list and put its lines in the availability section
  tei <- paste0('<?xml version="1.0" encoding="UTF-8"?><TEI><teiHeader/><text><body>',
    '<div><head>Introduction</head><p>We study faces. They matter a lot.</p></div></body><back>',
    '<div type="availability"><div><head>Data availability statement</head><p>The scripts are on Zenodo.</p></div>',
    '<div><head>References</head><p>Honnibal, M. (2020). spaCy. Zenodo. https://doi.org/10.5281/zenodo.1212303</p></div>',
    '<div><head>Preferences of readers</head><p>Readers prefer short texts.</p></div></div></back></text></TEI>')
  body <- .tei_text(xml2::read_xml(tei))
  type <- function(h) unique(body$section_type[grepl(h, body$header)])
  expect_equal(type("Data availability"), "availability")
  expect_equal(type("References"), "references")
  expect_equal(type("Preferences"), "availability")
})

test_that("only a heading that names the reference list makes a section one", {
  section_types <- function(headings) {
    divs <- sprintf("<div><head>%s</head><p>The groups differed, t(20) = 2.50, p = .021.</p></div>", headings)
    tei <- paste0('<?xml version="1.0" encoding="UTF-8"?><TEI><teiHeader/><text><body>',
                  paste(divs, collapse = ""), "</body></text></TEI>")
    body <- .tei_text(xml2::read_xml(tei))
    body$section_type[match(headings, gsub("<[^>]+>", "", body$header))]
  }

  # these hold the word, and keep the type of the section before them
  for (h in c("Leadership style preferences.", "Reference group", "Reference genome",
              "Frames of reference", "Traffic references.", "Number of studies References")) {
    expect_equal(section_types(c("Results", h, "Time perspective")), rep("results", 3), info = h)
  }
  expect_equal(section_types(c("Method", "Reference standard method")), rep("method", 2))

  for (h in c("References", "7. REFERENCES", "R E FE R E N C E S", "Reference list", "Bibliography",
              "References and Notes", "Literature cited")) {
    expect_equal(section_types(c("Results", h)), c("results", "references"), info = h)
  }
})

# sentences ----
test_that(".process_full_text does not split a sentence after an abbreviation", {
  split <- function(x) {
    .process_full_text(data.frame(
      p = seq_along(x), div = 1, section = NA_character_, header = "demo",
      formatted = paste0("<p>", x, "</p>")
    ))$text
  }

  # one sentence each, followed by another
  one <- c(
    "The rate did not differ (10.0% vs. 8.2%, p = .310; Table 4).",
    "Planned contrasts compared Far vs. No competitor.",
    "Some species (e.g. Iberian magpie) were seen.",
    "The scores (i.e. No records of 1) were low.",
    "The effect was small (cf. Table 2 and Figure 3).",
    "The results are shown in Supplementary Fig. 2A.",
    "The predictors are in the supplement (Figs. S1 and S2).",
    "This was the case in the last study (Exp. 2).",
    "Quotes are on several pages (Smith, 1998, pp. 3-4).",
    "It was approved by the committee (protocol no. 1234-5).",
    "Models were fitted in lme4 (v. 1.1 and ver. 2.0).",
    "This replicates the study of Adam et al. (2017) in full.",
    "This was found before (Grossman et al. 2008).",
    "The groups had the same age (M = 4.25, s.d. = 1.46).",
    "The mean was low (M = 80.3%, s.d. 10.3%, s.e.m. \u00b1 2).",
    "The test was significant (F = 51.18, d.f. = 1,24).",
    "The error was small (s.e. &lt; 0.2).",
    "The slope was positive (std. coef. = 0.33, p &lt; .001).",
    "The electrode contained 80 wt. % of it.",
    "The antibody (cat. #555997) was used."
  )
  plain <- gsub("&lt;", "<", one, fixed = TRUE)
  expect_equal(split(paste(one, "The next one is short.")),
               c(rbind(plain, "The next one is short.")))

  # a tag around the abbreviation, or in the text that follows
  expect_equal(
    split("Far <hi rend=\"italic\">vs.</hi> Near and Smith <hi>et al</hi>. <hi>(2014)</hi> agree. We stop."),
    c("Far vs. Near and Smith et al. (2014) agree.", "We stop.")
  )
  # inside a reference
  expect_equal(
    split("See <ref type=\"bibr\">Smith et al. (2014) vs. Jones</ref> here. We stop."),
    c("See Smith et al. (2014) vs. Jones here.", "We stop.")
  )
})

test_that(".process_full_text still splits where an abbreviation ends a sentence", {
  split <- function(x) {
    .process_full_text(data.frame(
      p = 1, div = 1, section = NA_character_, header = "demo",
      formatted = paste0("<p>", x, "</p>")
    ))$text
  }
  two <- list(
    c("This follows the study of Pavan et al.", "Additionally, it was stiff."),
    c("The profiles are shown in S10 Fig.", "The protein was estimated."),
    c("The tree is shown in S1 Fig.", "S2 Fig shows the other."),
    c("Data are presented as mean \u00b1 s.e.m.", "Normality was assessed."),
    c("Error bars show the s.e.m.", "(B) Same as in A."),
    c("All 15 subjects said no.", "The average was low."),
    c("It was sonicated for 20 sec.", "1% Triton was added."),
    c("It was not significant, n.s.", "This was expected."),
    c("They used a mobile app.", "12.5% of them stopped."),
    # the axis of a chart
    c("These were the least and the greatest.", "% 0 20 40")
  )
  for (x in two) expect_equal(split(paste(x, collapse = " ")), x)

  # the last word of a paragraph
  expect_equal(split("This is A vs."), "This is A vs.")
})

test_that(".process_full_text splits after a single capital that is no initial", {
  split <- function(x) {
    .process_full_text(data.frame(
      p = 1, div = 1, section = NA_character_, header = "demo",
      formatted = paste0("<p>", x, "</p>")
    ))$text
  }
  two <- list(
    c("We used the lme4 package in R.", "The model was linear."),
    c("The rats got vitamin D.", "This was mixed in <b>food</b>."),
    c("It is common in the U.S.", "We asked adults."),
    c("Values are in Appendix B.", "For each site we took one.")
  )
  for (x in two) expect_equal(split(paste(x, collapse = " ")), gsub("</?b>", "", x))
  one <- c("This is by J. Smith and R. A. Fisher.", "It grows with S. Typhimurium.",
           "B. The panel shows the mean.")
  for (x in one) expect_equal(split(x), x)
})
