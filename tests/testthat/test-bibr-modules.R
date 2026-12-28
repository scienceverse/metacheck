test_that(".all_urls_run bibr-readiness helper merges paper$url links and filters non-URLs via PSL TLDs (D82 prep)", {
  p <- test_paper(
    text = c(
      "We ran pwr.t.test and checked is.na(x) on Version 1.9.12.31 using data.csv.",
      "Materials are on osf.io and https://aspredicted.org/i9vw6.pdf).foot_2 here.",
      "See the project page for details."
    ),
    url = c("https://github.com/scienceverse/metacheck")
  )
  p$url <- data.frame(
    text_id = 3L,
    href = "https://zenodo.org/records/12345",
    link_text = "project page",
    start = 9L,
    end = 21L,
    stringsAsFactors = FALSE
  )

  res <- metacheck:::.all_urls_run(p)
  expect_equal(res$traffic_light, "info")
  tbl <- res$table
  expect_true(all(c("link_text", "url", "domain", "source") %in% names(tbl)))
  expect_false(any(grepl("pwr\\.t\\.test|is\\.na|1\\.9\\.12\\.31|data\\.csv", tbl$text)))
  expect_true("osf.io" %in% tbl$text)
  expect_true("https://aspredicted.org/i9vw6.pdf" %in% tbl$url)
  expect_true("https://zenodo.org/records/12345" %in% tbl$url)
  z_row <- tbl[tbl$url == "https://zenodo.org/records/12345", ]
  expect_equal(z_row$source, "link")
  expect_equal(z_row$link_text, "project page")
  expect_equal(z_row$domain, "zenodo.org")

  demo_urls <- metacheck:::.all_urls_run(demopaper())
  expect_false("pwr.t.test" %in% demo_urls$table$text)
  expect_contains(demo_urls$table$url, "https://osf.io/48ncu")
  expect_equal(metacheck:::.all_urls_run(paper())$traffic_light, "na")
})

test_that("the declared funding statement and .paper_skipped_types are ready for bibr switch (D84/D85 prep)", {
  p <- test_paper(text = "This study examines visual perception in adults.")
  p$info$funding_statement <- "Supported by National Grant 12345."

  # the declared statement is used with and without use_bibr (#719)
  for (ub in c(FALSE, TRUE)) {
    res <- module_run(p, "funding_check", use_bibr = ub)
    expect_equal(res$traffic_light, "green")
    expect_equal(res$summary_table$funding_source, "metadata")
    expect_equal(res$table$text, "Supported by National Grant 12345.")
  }

  p$info$paper_type <- "review"
  p$info$paper_type_confidence <- 0.9
  sk <- metacheck:::.paper_skipped_types(p, metacheck:::.PAPER_NO_LIVE_DATA)
  expect_equal(unname(sk), "review")
  expect_equal(metacheck:::.paper_type_name("meta_analysis"), "a meta-analysis")
  expect_equal(metacheck:::.paper_type_name("erratum"), "an erratum")

  p$info$paper_type_confidence <- 0.4
  expect_length(metacheck:::.paper_skipped_types(p, metacheck:::.PAPER_NO_LIVE_DATA), 0L)
})

test_that("author_check validates ORCID check digits, affiliations, ROR, and corresponding author", {
  expect_true(metacheck:::.author_orcid_valid("0000-0002-1825-0097"))
  expect_true(metacheck:::.author_orcid_valid("https://orcid.org/0000-0001-5109-3700"))
  expect_true(metacheck:::.author_orcid_valid("0000-0002-1694-233X"))
  expect_false(metacheck:::.author_orcid_valid("0000-0002-1825-0098"))

  p <- test_paper(text = "Body text.")
  p$author <- data.frame(
    author_id = c(1L, 2L, 3L),
    given = c("Ada", "Alan", NA),
    family = c("Lovelace", "Turing", NA),
    literal = c(NA, NA, "The Open Consortium"),
    orcid = c("0000-0002-1825-0097", "0000-0002-1825-0098", NA),
    corresponding = c(TRUE, FALSE, FALSE),
    email = c("ada@example.org", NA, NA),
    stringsAsFactors = FALSE
  )
  p$affiliation <- data.frame(
    affiliation_id = c("aff1"),
    stringsAsFactors = FALSE
  )
  p$affiliation$author_ids <- list(c(1L, 2L, 3L))
  p$affiliation_match <- data.frame(
    affiliation_id = "aff1",
    service = "ror",
    stringsAsFactors = FALSE
  )

  res <- module_run(p, "author_check")
  expect_equal(res$traffic_light, "yellow")
  expect_match(res$summary_text, "Alan Turing.*invalid check digit")
  expect_false(grepl("Consortium", res$summary_text))
  expect_equal(res$table$ror_matched, c(1L, 1L, 1L))

  p$author$orcid[[2]] <- "0000-0002-1694-233X"
  res_ok <- module_run(p, "author_check")
  expect_equal(res_ok$traffic_light, "green")

  expect_equal(module_run(paper(), "author_check")$traffic_light, "na")
})

test_that("license_check cascades info$license_spdx, license_url, and body text", {
  p1 <- test_paper(text = "No license mentioned in body.")
  p1$info$license_spdx <- "CC-BY-4.0"
  r1 <- module_run(p1, "license_check")
  expect_equal(r1$traffic_light, "green")
  expect_equal(r1$table$license[[1]], "CC-BY-4.0")
  expect_equal(r1$table$found_by[[1]], "bibr")

  p2 <- test_paper(text = "No license mentioned in body.")
  p2$info$license_url <- "https://creativecommons.org/licenses/by-nc-nd/4.0/"
  r2 <- module_run(p2, "license_check")
  expect_equal(r2$traffic_light, "yellow")
  expect_equal(r2$table$license[[1]], "CC-BY-NC-ND-4.0")
  expect_equal(r2$table$license_kind[[1]], "restricted")

  p3 <- test_paper(text = "This article is distributed under a Creative Commons Attribution 4.0 License.")
  r3 <- module_run(p3, "license_check")
  expect_equal(r3$traffic_light, "green")
  expect_equal(r3$table$license[[1]], "CC-BY-4.0")
  expect_equal(r3$table$found_by[[1]], "text")

  p4 <- test_paper(text = "Copyright 2026 Publisher. All rights reserved.")
  r4 <- module_run(p4, "license_check")
  expect_equal(r4$traffic_light, "yellow")
  expect_true(is.na(r4$table$license[[1]]))
  expect_equal(r4$table$license_kind[[1]], "restricted")

  expect_equal(module_run(paper(), "license_check")$traffic_light, "na")
})

test_that("figure_table_refs checks xref links and body-text mentions outside captions", {
  p <- test_paper(text = c(
    "As shown in Figure 1, scores increased over time.",
    "Figure 1: Scores over time.",
    "Table 1: Demographics.",
    "Table 2: Extra numbers."
  ))
  p$figure <- data.frame(
    figure_id = "fig1", label = "1", text_id = 2L, caption = "Scores over time.",
    stringsAsFactors = FALSE
  )
  p$table <- data.frame(
    table_id = c("tab1", "tab2"), label = c("1", "2"),
    text_id = c(3L, 4L), caption = c("Demographics.", "Extra numbers."),
    stringsAsFactors = FALSE
  )
  p$xref <- data.frame(
    xref_type = "table", target_id = "tab1", text_id = 1L,
    stringsAsFactors = FALSE
  )

  res <- module_run(p, "figure_table_refs")
  expect_equal(res$traffic_light, "yellow")
  expect_match(res$summary_text, "1 of 3 figures and tables is not referred to in the text: Table 2")
  expect_equal(res$table$found_by, c("text", "xref", NA_character_))

  p$text$text[[1]] <- "As shown in Figure 1 and Table 2, scores increased."
  res2 <- module_run(p, "figure_table_refs")
  expect_equal(res2$traffic_light, "green")

  expect_equal(module_run(paper(), "figure_table_refs")$traffic_light, "na")
})

test_that("convert() uses BIBR_URL via backend = 'bibr' before probing SURF/GROBID (D59)", {
  withr::local_envvar(BIBR_URL = "https://bibr.example.org", BIBR_API_KEY = "tok_12345678")
  local_mocked_bindings(.bibr_sleep = function(seconds) invisible(NULL))

  seen <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen <<- c(seen, req$url)
    if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "conv1"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(paper_id = "c1"))
    } else {
      httr2::response_json(body = list(status = "succeeded"))
    }
  })

  out_dir <- withr::local_tempdir()
  out <- suppressMessages(convert(demofile("pdf"), out_dir))
  expect_true(file.exists(out))
  expect_equal(seen[[1]], "https://bibr.example.org/papers/jobs")

  # Explicit api_key without backend = "bibr" must not send Scienceverse key to BIBR_URL
  seen_sv <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen_sv <<- c(seen_sv, req$url)
    httr2::response_json(status_code = 401, body = list(detail = "unauthorized"))
  })
  suppressMessages(tryCatch(
    convert(demofile("pdf"), out_dir, api_key = "sv_explicit_key"),
    error = function(e) NULL
  ))
  expect_false(any(grepl("bibr.example.org", seen_sv, fixed = TRUE)))
})

test_that("author_check reads bibr 12.6 affiliation$ror and figure_table_refs ignores caption xrefs", {
  p <- paper()
  p$text <- data.frame(text_id = 1L, text = "Body text.", stringsAsFactors = FALSE)
  p$author <- data.frame(
    author_id = "a1", given = "Ada", family = "Lovelace",
    orcid = "0000-0001-2345-6789", corresponding = TRUE, email = "a@b.org",
    stringsAsFactors = FALSE
  )
  p$affiliation <- data.frame(
    affiliation_id = "aff1", name = "Uni", ror = "https://ror.org/012345",
    stringsAsFactors = FALSE
  )
  p$affiliation$author_ids <- list("a1")
  res_a <- module_run(p, "author_check")
  expect_equal(res_a$table$ror_matched, 1L)

  p2 <- paper()
  p2$text <- data.frame(text_id = c(1L, 2L), text = c("Body text.", "Caption citing Table 1."),
                        stringsAsFactors = FALSE)
  p2$table <- data.frame(table_id = "tab1", label = "1", text_id = 2L,
                         caption = "Caption citing Table 1.", stringsAsFactors = FALSE)
  p2$xref <- data.frame(xref_type = "table", target_id = "tab1", text_id = 2L,
                        stringsAsFactors = FALSE)
  res_f <- module_run(p2, "figure_table_refs")
  expect_equal(res_f$traffic_light, "yellow")
  expect_true(is.na(res_f$table$found_by))
})

test_that("all_urls defaults to use_bibr = TRUE (merges paper$url) while use_bibr = FALSE lists text only (D82)", {
  p <- paper()
  p$text <- data.frame(
    text_id = c(1L, 2L),
    section_id = c(1L, 1L),
    paragraph_id = c(1L, 2L),
    text = c(
      "We ran pwr.t.test on data.csv and uploaded materials to our OSF repo.",
      "See also https://zenodo.org/records/12345."
    ),
    stringsAsFactors = FALSE
  )
  p$section <- data.frame(section_id = 1L, header = "Methods", stringsAsFactors = FALSE)
  p$url <- data.frame(
    url_id = 1L,
    href = "https://osf.io/abcde/",
    link_text = "OSF repo",
    text_id = 1L,
    start = 59L,
    end = 67L,
    stringsAsFactors = FALSE
  )

  # Default (use_bibr = TRUE): merges paper$url link
  r_def <- module_run(p, "all_urls")
  expect_true("source" %in% names(r_def$table))
  expect_true(any(grepl("osf.io/abcde", r_def$table$url, fixed = TRUE)))
  expect_true(any(grepl("zenodo.org/records/12345", r_def$table$url, fixed = TRUE)))
  expect_false(any(grepl("pwr\\.t\\.test|data\\.csv", r_def$table$url, perl = TRUE)))
  expect_equal(r_def$summary_text, "We found 2 possible URLs.")
  expect_match(paste(r_def$report, collapse = "\n"), "https://osf.io/abcde", fixed = TRUE)

  # Opt-out (use_bibr = FALSE): the text only (misses anchor-only link)
  r_legacy <- module_run(p, "all_urls", use_bibr = FALSE)
  expect_false(any(grepl("osf.io/abcde", r_legacy$table$text, fixed = TRUE)))
  expect_false("source" %in% names(r_legacy$table))
  expect_equal(r_legacy$table$text, "https://zenodo.org/records/12345")
})

test_that("all_urls(use_bibr = TRUE) keeps an address printed beside a link to the site's home page", {
  run <- function(text, href, link_text) {
    p <- test_paper(text, url = href)
    p$url$link_text <- link_text
    p$url$text_id <- 1L
    module_run(p, "all_urls", use_bibr = TRUE)$table$url
  }
  expect_setequal(run("The data are on the Open Science Framework: https://osf.io/abcde.",
                      "https://osf.io/", "Open Science Framework"),
                  c("https://osf.io/", "https://osf.io/abcde"))
  # the same in the other order of links, and with a link for each
  expect_setequal(run("The Open Science Framework has https://osf.io/abcde.",
                      c("https://osf.io/", "https://osf.io/abcde"),
                      c("Open Science Framework", "https://osf.io/abcde")),
                  c("https://osf.io/", "https://osf.io/abcde"))
  # not the text of a link with the next word glued to it
  expect_equal(run("See https://osf.io/abcde/The data.", "https://osf.io/abcde", "https://osf.io/abcde/"),
               "https://osf.io/abcde")
})

test_that("all_urls(use_bibr = TRUE) gives a DOI and its link as one address", {
  p <- test_paper("Data: doi:10.5281/zenodo.123, code: 10.17605/OSF.IO/AB12C, site: https://www.max\u2010planck.org/a.",
                  url = c("https://doi.org/10.5281/zenodo.123", "https://www.max-planck.org/a"))
  p$url$text_id <- 1L
  t <- module_run(p, "all_urls", use_bibr = TRUE)$table
  expect_setequal(t$url, c("https://doi.org/10.5281/zenodo.123", "https://doi.org/10.17605/OSF.IO/AB12C",
                           "https://www.max-planck.org/a"))
  expect_setequal(t$domain, c("doi.org", "max-planck.org"))
})

test_that("funding_check(use_bibr = TRUE) falls back to info$funding_statement and bibr notices (D84)", {
  p <- paper()
  p$paper_id <- "fund_bibr"
  p$info <- list(
    paper_id = "fund_bibr",
    funding_statement = "This research received no external funding."
  )
  p$text <- data.frame(
    text_id = 1L, section_id = 1L, paragraph_id = 1L,
    text = "We conducted a behavioral experiment with 40 volunteers.",
    stringsAsFactors = FALSE
  )
  p$section <- data.frame(section_id = 1L, header = "Methods", stringsAsFactors = FALSE)

  # the declared statement is used without the option as well (#719)
  r_def <- module_run(p, "funding_check")
  expect_equal(r_def$traffic_light, "green")
  expect_true(r_def$summary_table$funding_found)
  expect_equal(r_def$summary_table$funding_source, "metadata")

  r_bibr <- module_run(p, "funding_check", use_bibr = TRUE)
  expect_equal(r_bibr$traffic_light, "green")
  expect_true(r_bibr$summary_table$funding_found)
  expect_equal(r_bibr$summary_table$funding_source, "metadata")
  expect_match(r_bibr$table$text[1], "no external funding", fixed = TRUE)

  # Bibr retraction notice skips funding requirement only when use_bibr = TRUE
  p_ret <- paper()
  p_ret$paper_id <- "ret1"
  p_ret$info <- list(paper_id = "ret1", paper_type = "retraction", paper_type_confidence = 0.95)
  p_ret$text <- data.frame(text_id = 1L, section_id = 1L, paragraph_id = 1L,
                           text = "This article has been retracted.", stringsAsFactors = FALSE)
  p_ret$section <- data.frame(section_id = 1L, header = "Notice", stringsAsFactors = FALSE)
  expect_equal(module_run(p_ret, "funding_check")$traffic_light, "red")
  r_ret <- module_run(p_ret, "funding_check", use_bibr = TRUE)
  expect_equal(r_ret$traffic_light, "na")
  expect_equal(r_ret$summary_table$notice, "a retraction")
})

test_that("ethics_check(use_bibr = TRUE) respects confident info$paper_type while gating low confidence (D85)", {
  make_review <- function(conf) {
    p <- paper()
    p$paper_id <- paste0("rev_", conf)
    p$info <- list(paper_id = p$paper_id, paper_type = "review", paper_type_confidence = conf)
    p$text <- data.frame(
      text_id = c(1L, 2L, 3L), section_id = c(1L, 1L, 2L), paragraph_id = c(1L, 2L, 3L),
      text = c(
        "We recruited 120 undergraduate participants (mean age = 20.4 years, SD = 1.8) who provided informed consent and completed the Stroop task in our laboratory.",
        "Participants were randomly assigned to two experimental conditions and completed a questionnaire.",
        "Reaction times differed across conditions, t(118) = 3.52, p < .001, d = 0.64."
      ),
      stringsAsFactors = FALSE
    )
    p$section <- data.frame(section_id = c(1L, 2L), header = c("Method", "Results"),
                            stringsAsFactors = FALSE)
    p
  }

  p_hi <- make_review(0.9)
  r_def <- module_run(p_hi, "ethics_check")
  expect_equal(r_def$traffic_light, "yellow")
  expect_true(r_def$summary_table$needs_ethics)

  r_bibr <- module_run(p_hi, "ethics_check", use_bibr = TRUE)
  expect_equal(r_bibr$traffic_light, "na")
  expect_false(r_bibr$summary_table$needs_ethics)
  expect_equal(r_bibr$summary_table$data_source, "none")
  expect_match(r_bibr$summary_table$data_source_signs, "bibr paper_type: review", fixed = TRUE)

  # Low-confidence paper_type (< 0.7) must NOT skip ethics_check
  p_lo <- make_review(0.5)
  r_lo <- module_run(p_lo, "ethics_check", use_bibr = TRUE)
  expect_equal(r_lo$traffic_light, "yellow")
  expect_true(r_lo$summary_table$needs_ethics)
})

test_that("open_practices and coi_check honor use_bibr = TRUE for paper_type and open_practices_statement (D85)", {
  p_com <- paper()
  p_com$paper_id <- "com1"
  p_com$info <- list(paper_id = "com1", paper_type = "commentary", paper_type_confidence = 0.9)
  p_com$text <- data.frame(
    text_id = 1L, section_id = 1L, paragraph_id = 1L,
    text = "We discuss methodological considerations for future trials.",
    stringsAsFactors = FALSE
  )
  p_com$section <- data.frame(section_id = 1L, header = "Commentary", stringsAsFactors = FALSE)

  # open_practices: commentary skipped when use_bibr = TRUE, yellow when FALSE
  expect_equal(module_run(p_com, "open_practices")$traffic_light, "yellow")
  r_op <- module_run(p_com, "open_practices", use_bibr = TRUE)
  expect_equal(r_op$traffic_light, "na")
  expect_equal(r_op$summary_table$notice, "a commentary")

  # coi_check: commentary is NOT skipped (commentaries still need COI), but erratum IS
  expect_equal(module_run(p_com, "coi_check", use_bibr = TRUE)$traffic_light, "red")
  p_err <- p_com
  p_err$paper_id <- "err1"
  p_err$info <- list(paper_id = "err1", paper_type = "erratum", paper_type_confidence = 0.92)
  expect_equal(module_run(p_err, "coi_check")$traffic_light, "red")
  r_coi <- module_run(p_err, "coi_check", use_bibr = TRUE)
  expect_equal(r_coi$traffic_light, "na")
  expect_equal(r_coi$summary_table$notice, "an erratum")

  # open_practices: bibr 12.6 open_practices_statement fallback when use_bibr = TRUE
  p_ops <- paper()
  p_ops$paper_id <- "ops1"
  p_ops$info <- list(
    paper_id = "ops1",
    open_practices_statement = "All data are publicly available on OSF at https://osf.io/xyz99/."
  )
  p_ops$text <- data.frame(
    text_id = 1L, section_id = 1L, paragraph_id = 1L,
    text = "We tested 50 participants on a memory task.",
    stringsAsFactors = FALSE
  )
  p_ops$section <- data.frame(section_id = 1L, header = "Method", stringsAsFactors = FALSE)

  r_ops_def <- module_run(p_ops, "open_practices")
  expect_equal(r_ops_def$summary_table$data_statement_kind, "none")
  expect_false(r_ops_def$summary_table$data_open)

  r_ops_bibr <- module_run(p_ops, "open_practices", use_bibr = TRUE)
  expect_equal(r_ops_bibr$summary_table$data_statement_kind, "repository")
  expect_true(r_ops_bibr$summary_table$data_open)
})

# figure_table_refs on a paper with these sentences and figures and tables
# (named by label, with their captions)
float_paper <- function(text, figure = NULL, table = NULL) {
  captions <- c(figure, table)
  p <- test_paper(text = c(text, unname(captions)))
  ids <- length(text) + seq_along(captions)
  rows <- \(x, id, text_id) {
    out <- data.frame(id = seq_along(x), label = names(x), text_id = text_id, caption = unname(x))
    names(out)[1] <- id
    out
  }
  if (length(figure)) p$figure <- rows(figure, "figure_id", ids[seq_along(figure)])
  if (length(table)) p$table <- rows(table, "table_id", utils::tail(ids, length(table)))
  p
}
not_mentioned <- \(...) {
  mo <- module_run(float_paper(...), "figure_table_refs")
  if (mo$traffic_light == "yellow") sub("^.* in the text: (.*?)\\.?$", "\\1", mo$summary_text) else mo$traffic_light
}

test_that("figure_table_refs reads lists and ranges of figures and tables", {
  figs <- c("1" = "Figure 1 A.", "2" = "Figure 2 B.", "3" = "Figure 3 C.")
  tabs <- c("1" = "Table 1 A.", "2" = "Table 2 B.")
  expect_equal(not_mentioned("Figures 1, 2, and 3 show the means.", figs), "green")
  expect_equal(not_mentioned("Figures 1, 2, & 3 show the means.", figs), "green")
  expect_equal(not_mentioned("Figures 1\u20133 show the means.", figs), "green")
  expect_equal(not_mentioned("Figures 1 to 3 show the means.", figs), "green")
  expect_equal(not_mentioned("Figures 1 through 3 show the means.", figs), "green")
  expect_equal(not_mentioned("Figures 1a\u20133b show the means.", figs), "green")
  expect_equal(not_mentioned("Figures 1\u22123 show the means.", figs), "green")
  supp <- c("S1" = "Figure S1 A.", "S2" = "Figure S2 B.", "S3" = "Figure S3 C.")
  expect_equal(not_mentioned("Figures S1\u2013S3 show the means.", supp), "green")
  expect_equal(not_mentioned("Figures S1-3 show the means.", supp), "green")
  expect_equal(not_mentioned("Tables 1,2 show the means.", table = tabs), "green")
  expect_equal(not_mentioned("Tab. 1 and Tab. 2 show the means.", table = tabs), "green")
  # no range, and other numbers
  expect_equal(not_mentioned("Figure 1 shows 3 to 5 points, and Figure 3 more.", figs), "Figure 2")
  expect_equal(not_mentioned("Figure 1 shows the 95% range, 1.2-3.4, as Figure 3 does.", figs), "Figure 2")
  expect_equal(not_mentioned("Table 1.2 and Table 25 are in the supplement.", table = tabs), "Table 1, Table 2")
})

test_that("figure_table_refs does not take a part of a word for a label", {
  roman <- c("I" = "Table I A.")
  expect_equal(not_mentioned("Table II shows the means.", table = roman), "Table I")
  expect_equal(not_mentioned("The table is printed below.", table = roman), "Table I")
  expect_equal(not_mentioned("Table I shows the means.", table = roman), "green")
  expect_equal(not_mentioned("We split the table into 2 parts.", table = c("2" = "Table 2 B.")), "Table 2")
  # a letter behind a number is a panel
  expect_equal(not_mentioned("See Figure 2a.", c("2" = "Figure 2 B.")), "green")
})

test_that("figure_table_refs does not count a note on where a table goes", {
  tab <- c("2" = "Table 2 B.")
  expect_equal(not_mentioned("[Insert Table 2 about here]", table = tab), "Table 2")
  expect_equal(not_mentioned("Please insert Tables 1 and 2 approximately here.", table = tab), "Table 2")
  expect_equal(not_mentioned("Table 2 here", table = tab), "Table 2")
  expect_equal(not_mentioned("Table 2 goes here", table = tab), "Table 2")
  expect_equal(not_mentioned("[Insert Table 2]", table = tab), "Table 2")
  expect_equal(not_mentioned("Table 2 lists the items used here.", table = tab), "green")
})

test_that("figure_table_refs tells a scheme or an extended data figure from a figure", {
  # the readers list "Scheme 1" as the figure "1", which hid it behind Figure 1
  both <- c("1" = "Figure 1 The means.", "1" = "Scheme 1 The synthesis.")
  expect_equal(not_mentioned("Figure 1 shows the means.", both), "Scheme 1")
  expect_equal(not_mentioned("Figure 1 and Scheme 1 show it.", both), "green")
  # a caption that begins with such a word but is no scheme or box
  expect_equal(not_mentioned("See Figure 1.", c("1" = "Box plots of 1 group.")), "green")
  # a label with words, of which the readers remove the spaces
  worded <- c("ExtendedDataFig.1" = "Extended Data Fig. 1 The means.")
  expect_equal(not_mentioned("(see Extended Data Fig. 1)", worded), "green")
  expect_equal(not_mentioned("Figure 1 shows the means.", worded), "Extended Data Fig. 1")
  # the same with another word, or another language's
  for (caption in c("Algorithm 1 The steps.", "Graph 1 The means.", "Figura 1 The means.",
                    "\u0420\u0438\u0441. 1 The means.")) {
    name <- sub("^(\\S+ 1) .*$", "\\1", caption)
    worded <- stats::setNames(caption, sub(" ", "", name))
    expect_equal(not_mentioned(paste("We show it in", name), worded), "green")
    expect_equal(not_mentioned("We show it below.", worded), name)
  }
  key <- c("Keyresourcestable" = "Key resources table")
  expect_equal(not_mentioned("All are in the key resources table.", table = key), "green")
  expect_equal(not_mentioned("The table is below.", table = key), "Key resources table")
})

test_that("author_check: a group author needs no affiliation", {
  p <- test_paper(text = "Body text.")
  p$author <- data.frame(author_id = 1:2, given = c("Ada", NA), family = c("Lovelace", NA),
                         literal = c(NA, "The Open Consortium"), orcid = c("0000-0002-1825-0097", NA),
                         corresponding = c(TRUE, FALSE), email = NA_character_)
  p$affiliation <- data.frame(affiliation_id = "aff1", name = "Uni")
  p$affiliation$author_ids <- list(1L)
  expect_equal(module_run(p, "author_check")$traffic_light, "green")
  p$affiliation$author_ids <- list(2L)
  expect_match(module_run(p, "author_check")$summary_text, "for 1 of 1 authors: Ada Lovelace.", fixed = TRUE)
})

test_that("license_check reads any dash or space in the name of a license", {
  license <- function(s) metacheck:::.license_from_text(s)
  expect_equal(license("Creative Commons Attribution\u2010NonCommercial\u2010NoDerivs License"), "CC-BY-NC-ND")
  expect_equal(license("Creative Commons Attribution Non Commercial License"), "CC-BY-NC")
  expect_equal(license("under CC BY--NC"), "CC-BY-NC")
  expect_equal(license("under CC BY\u2013NC\u2013ND."), "CC-BY-NC-ND")
  expect_equal(license("under CC BY- NC- ND 4.0"), "CC-BY-NC-ND-4.0")
  expect_equal(license("under CC BY 4.0"), "CC-BY-4.0")
  expect_equal(license("Creative Commons Attribution, NonCommercial, NoDerivs"), "CC-BY-NC-ND")
  # a number is no license
  expect_equal(license("Rats received 2 cc 0.9% saline."), NA_character_)
  expect_equal(license("The CC 0.85 was high."), NA_character_)
  expect_equal(license("released as CC0 1.0"), "CC0-1.0")
})

test_that("license_check takes the license of the article, not of its data or figures", {
  own <- "This is an open-access article distributed under the terms of the Creative Commons Attribution 4.0 International License (CC-BY 4.0)."
  data <- "All data are licensed under a Creative Commons license (CC BY-NC 4.0)."
  mo <- module_run(test_paper(c(data, own)), "license_check")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$license, "CC-BY-4.0")
  expect_equal(mo$table$statement, own)
  for (s in c(data, "Performed the experiments: YT CC BY YW.",
              "Reprinted from ref. 26 under the Creative Commons Attribution (CC BY) license.",
              "All data are available under a CC BY 4.0 license by citing this article.",
              "Supplementary data to this article are under CC BY 4.0.",
              "The figure is from an open-access article under the terms of CC BY-NC 4.0.",
              "The author has applied a CC BY public copyright licence to any Author Accepted Manuscript version arising from this article.")) {
    expect_equal(module_run(test_paper(s), "license_check")$traffic_light, "na", info = s)
  }
  # as publishers print it
  for (s in c("Published by the Royal Society under the terms of the Creative Commons Attribution License.",
              "All article content, except where otherwise noted, is licensed under a Creative Commons Attribution (CC BY) license.",
              "The article is published under a CC BY 4.0 license.", "Open access under CC BY 4.0 license.",
              "Este es un art\u00edculo de acceso abierto bajo la licencia CC BY 4.0.",
              "Dieser Artikel ist lizenziert unter CC\u00a0BY 4.0.")) {
    expect_equal(module_run(test_paper(s), "license_check")$traffic_light, "green", info = s)
  }
  # a Creative Commons license before "all rights reserved"
  mo <- module_run(test_paper(c("Copyright 2026 Publisher. All rights reserved.", own)), "license_check")
  expect_equal(mo$table$license, "CC-BY-4.0")
  # as the Royal Society of Chemistry prints it
  mo <- module_run(test_paper("Published on 02 December 2026 Licensed under CC-BY-NC 4.0"), "license_check")
  expect_equal(mo$table$license, "CC-BY-NC-4.0")
})

test_that("license_check: the address fits the license, and open is NA when no license was found", {
  p <- test_paper("Text.")
  p$info$license_url <- "https://www.example.org/terms"
  p$info_match <- data.frame(paper_id = p$paper_id, service = "crossref",
                             license_url = "https://creativecommons.org/licenses/by-nc/4.0/")
  mo <- module_run(p, "license_check")
  expect_equal(mo$table$license, "CC-BY-NC-4.0")
  expect_equal(mo$table$license_url, "https://creativecommons.org/licenses/by-nc/4.0/")
  expect_equal(mo$table$statement, mo$table$license_url)
  p$info_match <- NULL
  p$text$text <- "This article is published under CC BY 4.0."
  expect_equal(module_run(p, "license_check")$table$license_url, NA_character_)

  papers <- paperlist(test_paper("Nothing."), test_paper("This article is published under CC BY 4.0."),
                      test_paper("Copyright 2026 Publisher. All rights reserved."))
  expect_equal(module_run(papers, "license_check")$summary_table$open, c(NA, TRUE, FALSE))
})
