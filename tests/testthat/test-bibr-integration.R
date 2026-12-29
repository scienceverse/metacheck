# Unit tests for Phase 1 bibr deep-integration improvements

test_that("convert_bibr sends optional bibr serve form fields and cancels on timeout", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  local_mocked_bindings(.bibr_sleep = function(seconds) invisible(NULL))

  # 1. Optional form fields forwarded on backend = "bibr"
  seen_sub <- NULL
  httr2::local_mocked_responses(function(req) {
    if (grepl("/papers/jobs$", req$url)) {
      seen_sub <<- req
      httr2::response_json(status_code = 202, body = list(job_id = "opt1"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(paper_id = "opt1"))
    } else {
      httr2::response_json(body = list(status = "succeeded"))
    }
  })

  out <- convert_bibr(
    file_path, save_path,
    backend = "bibr",
    api_url = "https://bibr.example.org",
    poll_interval = 0.01,
    include_region_meta = TRUE,
    enrich_references = FALSE,
    ocr_mode = "auto"
  )
  expect_true(file.exists(out))
  expect_equal(seen_sub$body$data$include_region_meta, "true")
  expect_equal(seen_sub$body$data$enrich_references, "false")
  expect_equal(seen_sub$body$data$ocr_mode, "auto")

  # 2. Optional form fields omitted when NULL (default behaviour unchanged)
  seen_sub <- NULL
  convert_bibr(
    file_path, save_path,
    backend = "bibr",
    api_url = "https://bibr.example.org",
    poll_interval = 0.01
  )
  expect_null(seen_sub$body$data$include_region_meta)
  expect_null(seen_sub$body$data$enrich_references)
  expect_null(seen_sub$body$data$ocr_mode)

  # 3. Timeout triggers best-effort DELETE /papers/jobs/{job_id}
  delete_seen <- NULL
  httr2::local_mocked_responses(function(req) {
    if (identical(req$method, "DELETE")) {
      delete_seen <<- req
      httr2::response(status_code = 204)
    } else if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "slow-job-1"))
    } else {
      httr2::response_json(body = list(status = "running"))
    }
  })

  expect_error(
    convert_bibr(
      file_path, save_path,
      backend = "bibr",
      api_url = "https://bibr.example.org",
      api_key = "tok_cancel_1234",
      poll_interval = 0.5,
      timeout = 0.5
    ),
    "timed out.*cancellation was requested"
  )
  expect_false(is.null(delete_seen))
  expect_equal(delete_seen$method, "DELETE")
  expect_equal(delete_seen$url, "https://bibr.example.org/papers/jobs/slow-job-1")
  expect_false(is.null(delete_seen$headers$Authorization))
  expect_identical(delete_seen$options$followlocation, FALSE)
})


test_that("all_urls preserves bibr 12.5+/13.0 table-cell URLs (table_id with NA text_id)", {
  p <- test_paper(c("Results are summarised in Table 1.", "Table 1. Links to repositories."))
  p$table <- data.frame(
    table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
    html = NA_character_, caption = "Table 1. Links to repositories.",
    page_number = 1L, header_rows = 1L, stringsAsFactors = FALSE
  )
  p$table$contents <- list(list(c("Repo", "Link"), c("OSF", "osf.io/xyz99")))
  p$url <- data.frame(
    url_id = 1L,
    href = "https://osf.io/xyz99",
    link_text = "OSF data",
    text_id = NA_integer_,
    start = NA_integer_,
    end = NA_integer_,
    table_id = 1L,
    stringsAsFactors = FALSE
  )

  res <- module_run(p, "all_urls", use_bibr = TRUE)
  expect_true("https://osf.io/xyz99" %in% res$table$url)
  # text_search() also finds the URL in the row of the table: listed once,
  # at that row and not at the caption
  hit <- res$table[res$table$url == "https://osf.io/xyz99", ]
  expect_equal(nrow(hit), 1L)
  expect_true(.is_table_line(hit$text_id))
  expect_equal(hit$table_id, 1L)
  expect_equal(hit$place, "table_cell")
  expect_equal(hit$source, "link")
  expect_equal(hit$link_text, "OSF data")

  # a link whose URL is not written in a cell stays at the caption
  p$table$contents <- list(list(c("Repo", "Link"), c("OSF", "data")))
  res <- module_run(p, "all_urls", use_bibr = TRUE)
  hit <- res$table[res$table$url == "https://osf.io/xyz99", ]
  expect_equal(nrow(hit), 1L)
  expect_equal(hit$text_id, 2L)
})


test_that(".paper_says_one_sided excludes reference sections and v13 kind == 'reference'", {
  p <- test_paper(c(
    "We tested the difference between groups, t(20) = 2.09, p = .049.",
    "Smith, J. (2020). Why one-tailed directional tests improve power."
  ))
  p$section <- data.frame(
    section_id = c(1L, 2L),
    header = c("Results", "References"),
    level = c(1L, 1L),
    parent_section_id = c(NA_integer_, NA_integer_),
    section_type = c("results", "references"),
    stringsAsFactors = FALSE
  )
  p$text$section_id <- c(1L, 2L)
  expect_false(unname(.paper_says_one_sided(p)[[1L]]))

  # Moving the one-sided statement into the method section DOES count
  p$text$text[[1L]] <- "All tests were one-sided."
  expect_true(unname(.paper_says_one_sided(p)[[1L]]))

  # v13 text$kind == "reference" also excluded even when section_type is unknown
  p2 <- test_paper(c(
    "We tested the difference between groups.",
    "Doe, A. (2021). One-sided hypothesis testing."
  ))
  p2$text$kind <- c("body", "reference")
  expect_false(unname(.paper_says_one_sided(p2)[[1L]]))
})


test_that("ref_miscitation finds DOIs enriched in bib_match via ref_table()", {
  p <- test_paper(c(
    "As shown previously (Smith, 2020).",
    "Smith, J. (2020). A commonly miscited paper."
  ))
  p$bib <- data.frame(
    bib_id = 1L, text_id = 2L, doi = NA_character_,
    stringsAsFactors = FALSE
  )
  p$bib_match <- data.frame(
    bib_id = 1L, service = "crossref", service_id = "10.1234/miscite",
    score = 0.99, doi = "10.1234/miscite",
    stringsAsFactors = FALSE
  )
  p$xref <- data.frame(
    xref_id = 1L, target_id = 1L, xref_type = "bib",
    contents = "(Smith, 2020)", text_id = 1L,
    start = NA_integer_, end = NA_integer_,
    stringsAsFactors = FALSE
  )
  db <- data.frame(
    doi = "10.1234/miscite",
    reftext = "Smith (2020)",
    warning = "Often cited for the wrong claim.",
    stringsAsFactors = FALSE
  )

  res <- module_run(p, "ref_miscitation", db = db)
  expect_equal(res$traffic_light, "yellow")
  expect_equal(nrow(res$table), 1L)
  expect_equal(res$table$doi[[1L]], "10.1234/miscite")
})


test_that("extract_p_values honours multi-row table header_rows from bibr 12.6", {
  p <- test_paper(c("Main text without p values.", "Table 1. Multi-row header results."))
  p$info$schema_version <- "12.6"
  p$table <- data.frame(
    table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
    html = NA_character_, caption = "Table 1. Multi-row header results.",
    page_number = 1L, header_rows = 2L, stringsAsFactors = FALSE
  )
  p$table$contents <- list(list(
    c("Variable", "Study 1", "Study 1", "Study 2", "Study 2"),
    c("Variable", "b", "p", "b", "p"),
    c("Age", "0.42", ".013", "0.18", ".240")
  ))

  pvals <- extract_p_values(p)
  tc <- pvals[pvals$place == "table_cell", , drop = FALSE]
  expect_equal(nrow(tc), 2L)
  expect_equal(sort(tc$p_value), c(0.013, 0.24))
})


test_that("funding_check enriches a declared funder's DOI from funding_match", {
  p1 <- test_paper("We conducted a study.")
  p1$funding <- data.frame(
    funding_id = 1L, funder = "National Science Foundation",
    funder_doi = NA_character_, stringsAsFactors = FALSE
  )
  p1$funding$award_ids <- list("BCS-12345")
  p1$funding_match <- data.frame(
    funding_id = 1L, service = "crossref", service_id = "100000001",
    score = 0.98, name = "National Science Foundation",
    country_code = "US", funder_doi = "10.13039/100000001",
    stringsAsFactors = FALSE
  )
  r1 <- module_run(p1, "funding_check")
  expect_equal(r1$traffic_light, "green")
  expect_equal(r1$funders$funder_doi[[1L]], "10.13039/100000001")
})

# Leave the funding and license on the matched Crossref record only (#861).
match_only_paper <- function() {
  p <- read(test_path("fixtures", "bibr12", "v13_full.json"))
  p$funding <- p$funding[0, , drop = FALSE]
  p$info$funding_statement <- NA_character_
  p$info$license <- p$info$license_url <- p$info$license_spdx <- NA_character_
  p
}

test_that("funding and license checks ignore weak, missing or invalid matches (#861)", {
  p <- match_only_paper()
  for (score in list(0.30, 0.90, 0.9899, 1.0001, 99, NA_real_, Inf, "1", TRUE, NULL)) {
    p$info_match$score <- score
    funding <- module_run(p, "funding_check", use_bibr = TRUE)
    expect_equal(funding$traffic_light, "red")
    expect_equal(nrow(funding$matched_funders), 0L)
    expect_equal(module_run(p, "license_check")$traffic_light, "na")
  }
})

test_that("even a score of 1 requires the checked paper's DOI (#861)", {
  p <- match_only_paper()
  p$info_match$score <- 1
  p$info$doi <- "https://doi.org/10.1234/DEMO"
  other <- p
  other$paper_id <- "other"
  other$info$doi <- "10.1234/other"
  missing <- p
  missing$paper_id <- "missing"
  missing$info_match$doi <- NA_character_
  unknown <- p
  unknown$paper_id <- "unknown"
  unknown$info$doi <- NA_character_
  malformed <- p
  malformed$paper_id <- "malformed"
  malformed$info$doi <- malformed$info_match$doi <- "unknown"
  papers <- paperlist(other, p, missing, unknown, malformed)
  funding <- module_run(papers, "funding_check", use_bibr = TRUE)
  expect_equal(funding$matched_funders$paper_id, p$paper_id)
  expect_equal(module_run(papers, "license_check")$table$paper_id, p$paper_id)
})

test_that("a matched record can supply context but never a funding declaration (#861)", {
  p <- match_only_paper()
  off <- module_run(p, "funding_check")
  expect_equal(off$traffic_light, "red")
  expect_equal(nrow(off$matched_funders), 0L)
  expect_false(any(grepl("National Science Foundation", off$report)))

  on <- module_run(p, "funding_check", use_bibr = TRUE)
  expect_equal(on$traffic_light, "red")
  expect_false(on$summary_table$funding_found)
  expect_true(is.na(on$summary_table$funding_source))
  expect_equal(on$summary_table$funder_n, 0L)
  expect_equal(on$summary_table$award_n, 0L)
  expect_equal(nrow(on$funders), 0L)
  expect_equal(on$matched_funders$service, "crossref")
  expect_equal(on$matched_funders$score, 0.99)
  expect_equal(on$matched_funders$funder, "National Science Foundation")
  expect_equal(on$matched_funders$funder_doi, "10.13039/100000001")
  expect_equal(on$matched_funders$award_ids[[1]], "12345")
  expect_true(any(grepl("matched", on$report)))
  expect_true(any(grepl("Crossref", on$report)))
})

test_that("license_check prefers the checked document to the version of record (#861)", {
  p <- match_only_paper()
  p$info$license_url <- "https://example.org/rights"
  p$text$text[1] <- "This preprint is licensed under CC BY-NC-ND 4.0."
  res <- module_run(p, "license_check")
  expect_equal(res$traffic_light, "yellow")
  expect_equal(res$table$license, "CC-BY-NC-ND-4.0")
  expect_equal(res$table$found_by, "text")
  expect_true(is.na(res$table$license_url))

  p$text$text[1] <- "All rights reserved."
  res <- module_run(p, "license_check")
  expect_equal(res$table$license_kind, "restricted")
  expect_equal(res$table$found_by, "text")
  expect_true(is.na(res$table$license))
  p$info$license_spdx <- "CC0-1.0"
  res <- module_run(p, "license_check")
  expect_equal(res$table$license, "CC0-1.0")
  expect_equal(res$table$found_by, "bibr")
})

test_that("the best usable match is selected per paper and labelled as a match (#861)", {
  p <- match_only_paper()
  other <- p$info_match
  p$info_match$score <- 1
  other$service <- "openalex"
  other$license_spdx <- "CC0-1.0"
  other$license_url <- NA_character_
  other$funder[[1]][[1]]$name <- "Other funder"
  p$info_match$license_spdx <- NA_character_ # use the matched license URL
  p$info_match <- rbind(other, p$info_match)
  declared <- read(test_path("fixtures", "bibr12", "v13_full.json"))
  declared$paper_id <- "declared"
  text <- p
  text$paper_id <- "text"
  text$text$text[1] <- "This research received no external funding."
  papers <- paperlist(p, declared, text)
  funding <- module_run(papers, "funding_check", use_bibr = TRUE)
  expect_equal(funding$summary_table$funding_found, c(FALSE, TRUE, TRUE))
  expect_equal(funding$funders$funder, "NSF")
  expect_equal(funding$matched_funders$paper_id, p$paper_id)
  expect_equal(funding$matched_funders$funder, "National Science Foundation")

  res <- module_run(p, "license_check")
  expect_equal(res$table$license, "CC-BY-4.0")
  expect_equal(res$table$found_by, "match")
  expect_equal(res$traffic_light, "info")
  expect_match(res$report, "matched record")
  expect_match(res$summary_text, "matched record")
  licenses <- module_run(papers, "license_check")
  expect_equal(licenses$table$found_by, c("match", "bibr", "match"))
  expect_equal(licenses$summary_table$found_by, licenses$table$found_by)
  expect_match(licenses$report, "matched record")
  expect_match(licenses$summary_text, "open license was found in 1 of 3 papers")
  expect_match(licenses$summary_text, "2 papers")
})

test_that("a matched license is informational even when restricted (#861)", {
  p <- match_only_paper()
  p$info_match$license_spdx <- "CC-BY-NC-ND-4.0"
  p$info_match$license_url <- NULL
  res <- module_run(p, "license_check")
  expect_equal(res$traffic_light, "info")
  expect_equal(res$summary_table$found_by, "match")
  expect_false(res$summary_table$open)
  expect_match(res$report, "CC-BY-NC-ND-4.0")
})

test_that("matches stay with their own paper across different export formats (#861)", {
  p <- match_only_paper()
  other <- p
  other$info$doi <- "10.1234/other"
  other$info_match$year <- "2026" # integer in the other export
  plain <- test_paper("An article with no matches.")
  plain$info_match <- NULL
  expect_warning(papers <- paperlist(other, p, plain), "shared a paper_id")
  funding <- module_run(papers, "funding_check", use_bibr = TRUE)
  expect_equal(funding$matched_funders$paper_id, "demo~2")
  licenses <- module_run(papers, "license_check")
  expect_equal(licenses$table$paper_id, "demo~2")
  expect_match(licenses$report, "No license was found for 2 papers")
})

test_that("notices and papers with declared statements omit matched funders (#861)", {
  p <- match_only_paper()
  p$info$article_type <- "correction"
  declared <- match_only_paper()
  declared$paper_id <- "declared"
  declared$info$funding_statement <- "None."
  res <- module_run(paperlist(p, declared), "funding_check", use_bibr = TRUE)
  expect_equal(res$summary_table$funding_found, c(FALSE, TRUE))
  expect_equal(nrow(res$matched_funders), 0L)
  expect_false(any(grepl("National Science Foundation", res$report)))
})

test_that("incomplete fields leave other matched data usable (#861)", {
  p <- match_only_paper()
  p$info_match$service <- NULL
  p$info_match$funder[[1]][[1]]$funder_doi <- list()
  p$info_match$funder[[1]][[2]] <- list(name = c("one", "two"))
  p$info_match$license_spdx <- list(character())
  funding <- module_run(p, "funding_check", use_bibr = TRUE)
  expect_equal(funding$matched_funders$funder, "National Science Foundation")
  expect_identical(funding$matched_funders$funder_doi, NA_character_)
  expect_identical(funding$matched_funders$service, NA_character_)
  expect_equal(module_run(p, "license_check")$table$license, "CC-BY-4.0")
})

test_that("a higher scoring record with no usable data leaves the next match available (#861)", {
  p <- match_only_paper()
  empty <- p$info_match
  empty$score <- 1
  empty$funder <- list(list(list(name = " ")))
  empty$license_spdx <- empty$license_url <- NA_character_
  p$info_match$service <- "openalex"
  p$info_match$funder[[1]][[2]] <- list(name = "Wellcome Trust", award = list("WT-99"))
  p$info_match <- rbind(empty, p$info_match)
  res <- module_run(p, "funding_check", use_bibr = TRUE)
  expect_equal(res$matched_funders$funder, c("National Science Foundation", "Wellcome Trust"))
  expect_equal(res$matched_funders$award_ids[[2]], "WT-99")
  expect_true(any(grepl("OpenAlex", res$report)))
  expect_equal(module_run(p, "license_check")$table$license, "CC-BY-4.0")
})


test_that("extraction_quality summarises bibr extraction abstention and warning diagnostics", {
  expect_true(is.function(metacheck::extraction_quality))

  p_ok <- demopaper()
  q_ok <- extraction_quality(p_ok)
  expect_equal(nrow(q_ok), 1L)
  expect_false(q_ok$abstained[[1L]])
  expect_false(q_ok$incomplete[[1L]])

  p_bad <- test_paper("Partial text")
  p_bad$extraction$producer <- list(name = "bibr", version = "0.9.3")
  p_bad$extraction$qualification <- list(status = "abstained")
  p_bad$extraction$diagnostics <- list(incomplete = TRUE)
  p_bad$extraction$warnings <- list(
    list(code = "FRONT_MATTER_ABSTAINED", message = "Could not parse front matter")
  )
  q_bad <- extraction_quality(p_bad)
  expect_equal(q_bad$producer[[1L]], "bibr")
  expect_true(q_bad$abstained[[1L]])
  expect_true(q_bad$incomplete[[1L]])
  expect_equal(q_bad$n_warnings[[1L]], 1L)
  expect_match(q_bad$warnings[[1L]], "FRONT_MATTER_ABSTAINED")

  # Paperlist support
  pl <- paperlist(p_ok, p_bad)
  q_pl <- extraction_quality(pl)
  expect_equal(nrow(q_pl), 2L)
  expect_equal(q_pl$abstained, c(FALSE, TRUE))
})


test_that(".table_tests honours multi-row header_rows from bibr 12.6", {
  p <- test_paper(c("Results in Table 1.", "Table 1. Regression summary."))
  p$info$schema_version <- "12.6"
  p$table <- data.frame(
    table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
    html = NA_character_, caption = "Table 1. Regression summary.",
    page_number = 1L, header_rows = 2L, stringsAsFactors = FALSE
  )
  p$table$contents <- list(list(
    c("Predictor", "Model 1", "Model 1", "Model 1"),
    c("Predictor", "b", "SE", "p"),
    c("Treatment", "0.52", "0.14", ".001")
  ))

  tests <- .table_tests(p)
  expect_equal(length(tests), 1L)
  fams <- vapply(tests[[1L]]$components, `[[`, character(1), "family")
  expect_true(all(c("b", "se", "p") %in% fams))
})


test_that("reg_check excludes reference list rows when passing paper text to RegCheck", {
  seen_paper_text <- NULL
  testthat::local_mocked_bindings(
    regcheck_compare = function(paper_text, prereg_text, ...) {
      seen_paper_text <<- paper_text
      data.frame(
        dimension = "Sample size",
        deviation_judgement = "no",
        paper_summary = "N = 100",
        prereg_summary = "N = 100",
        deviation_information = "Consistent.",
        paper_quotes = "",
        prereg_quotes = "",
        stringsAsFactors = FALSE
      )
    },
    .package = "metacheck"
  )

  p <- test_paper(c(
    "Methods: We recruited N = 100 participants.",
    "Cited Paper (2019). N = 999999 participants in another study."
  ))
  p$section <- data.frame(
    section_id = c(1L, 2L),
    header = c("Methods", "References"),
    level = c(1L, 1L),
    parent_section_id = c(NA_integer_, NA_integer_),
    section_type = c("methods", "references"),
    stringsAsFactors = FALSE
  )
  p$text$section_id <- c(1L, 2L)

  prereg_tbl <- data.frame(
    paper_id = paper_id(p), id = "mock-reg-1",
    url = "https://osf.io/mock-reg-1", text = "Preregistered N = 100.",
    stringsAsFactors = FALSE
  )
  testthat::local_mocked_bindings(
    get_prev_outputs = function(module, field = NULL) prereg_tbl,
    .package = "metacheck"
  )
  res <- module_run(p, "reg_check")
  expect_equal(res$traffic_light, "info")
  expect_match(seen_paper_text, "N = 100")
  expect_false(grepl("999999", seen_paper_text, fixed = TRUE))
})

