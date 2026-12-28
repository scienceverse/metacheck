test_that("all_urls recognises split e-mail addresses and real domains", {
  p <- test_paper(c(
    "We grew A.under controlled conditions.", "Mail team @ institute.org or see osf.io.",
    "Contact author@science. ac.uk.", "Contact author@lab.\u0441om.ua.",
    "Smith et.al measured 34 mol.kg-1.",
    "The files included run.py and filter_reads.pl.", "fit.co <- model$new()"
  ))
  expect_equal(metacheck:::.all_urls_run(p)$table$url, "https://osf.io")
})

test_that("a DOI suffix and a separate domain in one sentence are distinct", {
  p <- test_paper(c(
    "The DOI 10.4321/ABC.XYZ/1234 and ABC.XYZ/1234 are distinct.",
    "A second deposited dataset.",
    "Email the researcher.",
    "See https://example.net/data.",
    "Printed literally as https://10.4321/record.14."
  ))
  p$url <- data.frame(
    text_id = 1:5, start = c(8L, rep(NA_integer_, 4L)),
    href = c("http://10.4321/ABC.XYZ/1234", "10.4321/record.13",
             "https://researcher@example.org", "https://doi.org/https://example.net/data",
             "https://10.4321/record.14")
  )
  tbl <- metacheck:::.all_urls_run(p)$table
  expect_equal(tbl$url, c("https://doi.org/10.4321/ABC.XYZ/1234", "https://ABC.XYZ/1234",
                          "https://doi.org/10.4321/record.13", "https://example.net/data",
                          "https://10.4321/record.14"))
  expect_equal(tbl$source, c("link", "text", "link", "link", "link"))
})

test_that("a record and an archive within that record stay separate", {
  record <- "https://example.org/records/123"
  archive <- paste0(record, "/files/research.zip")
  sentence <- paste0("Record ", record, " and archive ", archive, ".")
  for (targets in list(c(record, archive), record)) {
    p <- test_paper(sentence)
    p$url <- data.frame(
      text_id = 1L, href = targets,
      start = vapply(targets, function(u) regexpr(u, sentence, fixed = TRUE)[[1L]] - 1L, integer(1))
    )
    tbl <- metacheck:::.all_urls_run(p)$table
    expect_equal(tbl$url, c(record, archive))
    expect_equal(tbl$source, c("link", if (length(targets) == 2L) "link" else "text"))
  }
})

test_that("a labelled link does not swallow a separate printed URL", {
  record <- "https://example.org/study/23"
  archive <- paste0(record, "/file.zip")
  p <- test_paper(c(
    paste0("Use here ", archive, "."),
    "Download at example.org and see example.org again."
  ))
  for (ends in list(c(8L, 23L), c(NA_integer_, NA_integer_))) {
    p$url <- data.frame(
      text_id = 1:2, start = c(4L, 12L), end = ends,
      href = record, link_text = c("here", "example.org")
    )
    tbl <- metacheck:::.all_urls_run(p)$table
    expect_equal(tbl$url, c(record, archive, record, "https://example.org"))
    expect_equal(tbl$source, c("link", "text", "link", "text"))
  }
})

test_that("a cell retains a live caption ID without absorbing the caption's links", {
  address <- "https://example.org/study/data"
  p <- test_paper(paste0("See Table 1 at ", address, "."))
  p$url <- data.frame(table_id = 1L, href = address)
  p$table <- data.frame(table_id = 1L, text_id = 50L, section_id = 1L)
  tbl <- metacheck:::.all_urls_run(p)$table
  expect_equal(tbl$url, rep(address, 2L))
  expect_true(is.na(tbl$text_id[tbl$source == "link"]))
  p$table$text_id <- 1L
  tbl <- metacheck:::.all_urls_run(p)$table
  expect_equal(tbl$url, rep(address, 2L))
  expect_equal(tbl$text_id, rep(1L, 2L))
})

test_that("dotted initials, degrees, units and filenames are not plain-text links", {
  p <- test_paper(c(
    "The B.Sc. students measured 40N.cm and 1 ml.kg.-1.",
    "A.T., J.Ma and R.D. did the analysis.",
    "Data S2: raw.zip.",
    "The command compute.sh failed with p..gy.",
    "See 3exp.it, X.AI, https://raw.zip and https://10.0.0.1/x."
  ))
  expect_equal(metacheck:::.all_urls_run(p)$table$url,
               c("https://3exp.it", "https://X.AI", "https://raw.zip", "https://10.0.0.1/x"))
})

test_that("explicit links are preserved and wrapped domains joined", {
  p <- test_paper(c(
    "1www.example.org.Copyright 2025.",
    "Contact the repository at https://exa\u200b mple.net/data.",
    "See doi:https://doi.org/10.4321/abc\u200b-x.",
    "Code at https://example.py/ or https://example.net/run_it.py.",
    "The online survey is at example.pl."
  ))
  expect_equal(metacheck:::.all_urls_run(p)$table$url, c(
    "https://www.example.org", "https://example.net/data",
    "https://doi.org/10.4321/abc-x", "https://example.py",
    "https://example.net/run_it.py", "https://example.pl"
  ))
})

test_that("publisher notices are distinct from research links", {
  doi <- "10.1234/Article"
  url <- paste0("https://doi.org/", doi)
  licence <- "https://creativecommons.org/licenses/by/4.0"
  p <- test_paper(c(
    paste("To view a copy of this licence see", licence),
    paste("Licence information for the archived data is at", licence),
    paste0(url, "."),
    paste0(url, ".g001"),
    paste0(url, ".s001"),
    paste0("Reanalysed the experiment from ", url, "."),
    "The main text links to the figure.",
    paste0(url, "2.g001")
  ))
  p$info$doi <- tolower(doi)
  p$url <- data.frame(
    text_id = c(1L, 7L), href = c(licence, paste0(url, ".g001")),
    link_text = c(licence, "the figure")
  )
  expect_equal(metacheck:::.all_urls_run(p)$table$text_id, seq_len(8L))
  tbl <- metacheck:::.all_urls_run(p, scope = "article")$table
  expect_equal(tbl$text_id, c(2L, 5L, 6L, 7L, 8L))
  expect_equal(tbl$url, c(licence, paste0(url, ".s001"), url, paste0(url, ".g001"), paste0(url, "2.g001")))
})

test_that("article scope omits publication history and keeps study materials", {
  doi <- "10.4321/Study"
  url <- paste0("https://doi.org/", doi)
  p <- test_paper(c(
    paste0("Citation: A. Researcher, Journal (2025) ", url, "."),
    paste0("The editorial history of this paper is at ", url, "."),
    paste0("Reviewed preprint v2, author response ", url, ".2.report1."),
    "Preprint posted 10 March 2025.",
    paste0("See supplementary material in the version of record ", url, ".s001."),
    paste0("See a different version of record ", url, "9.1."),
    paste0("Data supporting this paper are at ", url, "."),
    "Article reuse guidelines: example.org/journals-permissions"
  ))
  p$info$doi <- doi
  p$url <- data.frame(
    text_id = c(4L, 8L),
    href = c("https://doi.org/10.4321/pre", "https://example.org/journals-permissions"),
    link_text = c("10 March 2025", "example.org/journals-permissions")
  )
  expect_equal(metacheck:::.all_urls_run(p)$table$text_id, 1:8)
  expect_equal(metacheck:::.all_urls_run(p, "article")$table$text_id, 5:7)
})

test_that("article scope omits editorial profiles only in a credit line", {
  profile <- "https://example.org/people/456"
  report <- "https://example.org/report/456"
  p <- test_paper(c("Reviewed by: A. Editor, see report.", "We sampled profiles such as A. Editor."))
  p$url <- data.frame(
    text_id = c(1L, 1L, 2L), href = c(profile, report, profile),
    link_text = c("A. Editor", "report", "A. Editor")
  )
  expect_equal(metacheck:::.all_urls_run(p)$table$url, c(profile, report, profile))
  expect_equal(metacheck:::.all_urls_run(p, "article")$table$url, c(report, profile))
})

test_that("article scope distinguishes author profiles from ORCID studies", {
  url <- "https://orcid.org/0000-0001-2345-678X"
  authors <- test_paper(paste("A. Researcher", url))
  authors$section$header <- "ORCID iDs"
  expect_equal(metacheck:::.all_urls_run(authors)$table$url, url)
  expect_equal(nrow(metacheck:::.all_urls_run(authors, "article")$table), 0L)
  methods <- test_paper(paste0("We verified profiles such as ", url, "."))
  expect_equal(metacheck:::.all_urls_run(methods, "article")$table$url, url)
})

test_that("only explicit furniture is added on request", {
  p <- test_paper("No links in this sentence.")
  p$url <- data.frame(
    text_id = rep(NA_integer_, 4L),
    href = c("https://example.org/page", "https://example.org/ref",
             "https://example.org/unknown", "mailto:editor@example.org"),
    where = c("furniture", "references", NA_character_, "furniture")
  )
  expect_equal(nrow(metacheck:::.all_urls_run(p)$table), 0L)
  out <- module_run(p, "all_urls", use_bibr = TRUE, scope = "with_furniture")
  expect_equal(out$table$url, "https://example.org/page")
  expect_equal(out$table$section_type, "furniture")
  expect_true(is.na(out$table$text_id))
  expect_equal(out$summary_table$urls, 1L)
  expect_error(module_run(p, "all_urls", scope = "article"), "use_bibr")
  expect_error(module_run(p, "all_urls", use_bibr = TRUE, scope = "unknown"))
})

test_that("all_urls keeps explicit destinations when a URL is used as link text", {
  p <- test_paper(c("Code at https://example.org/cut.", "The datasets are here."))
  p$url <- data.frame(
    text_id = c(1L, 2L),
    href = c("https://example.net/full", "www.example.org/data"),
    link_text = c("https://example.org/cut", "here")
  )
  tbl <- metacheck:::.all_urls_run(p)$table
  expect_equal(tbl$url, c("https://example.net/full", "https://www.example.org/data"))
  expect_equal(tbl$link_text, p$url$link_text)
  expect_equal(tbl$source, c("link", "link"))
})

test_that("table links without captions stay with the correct paper and section", {
  make_paper <- function(name, page) {
    p <- test_paper("See the table.")
    p$section <- data.frame(section_id = 1L, header = name, section_type = "method")
    p$table <- data.frame(table_id = 1L, section_id = 1L, page_number = page, label = "Table 1")
    p$url <- data.frame(
      table_id = 1L, href = paste0("https://osf.io/", name), link_text = "dataset"
    )
    p
  }
  a <- make_paper("study1", 3L)
  b <- make_paper("study2", 7L)
  tbl <- metacheck:::.all_urls_run(paperlist(a, b))$table
  expect_equal(tbl$url, c("https://osf.io/study1", "https://osf.io/study2"))
  expect_equal(tbl$header, c("study1", "study2"))
  expect_equal(tbl$section_type, c("method", "method"))
  expect_true(all(is.na(tbl$text_id)))
})
