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

test_that(".funding_bibr_statements and .paper_skipped_types helpers are ready for bibr switch (D84/D85 prep)", {
  p <- test_paper(text = "This study examines visual perception in adults.")
  p$info$funding_statement <- "Supported by   National Grant 12345."

  got <- metacheck:::.funding_bibr_statements(p)
  expect_equal(nrow(got), 1L)
  expect_equal(got$text[[1]], "Supported by National Grant 12345.")
  expect_equal(nrow(metacheck:::.funding_bibr_statements(p, skip_ids = paper_id(p))), 0L)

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
