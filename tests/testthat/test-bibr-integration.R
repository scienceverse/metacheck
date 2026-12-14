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
  expect_equal(res$table$text_id[res$table$url == "https://osf.io/xyz99"][[1L]], 2L)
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


test_that("extract_p_values honours multi-row table header_rows from bibr 12.6+/13.0", {
  p <- test_paper(c("Main text without p values.", "Table 1. Multi-row header results."))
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


test_that("funding_check enriches funder_doi from funding_match and falls back to info_match$funder", {
  # 1. funding_match fills missing funder_doi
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

  # 2. info_match$funder fallback when paper$funding is empty
  p2 <- test_paper("We conducted a study.")
  p2$funding <- p2$funding[0, , drop = FALSE]
  p2$info_match <- data.frame(service = "crossref", doi = "10.1234/x", stringsAsFactors = FALSE)
  p2$info_match$funder <- list(list(
    list(name = "Wellcome Trust", doi = "10.13039/100010269", award = list("WT-99"))
  ))
  r2 <- module_run(p2, "funding_check")
  expect_equal(r2$traffic_light, "green")
  expect_equal(r2$funders$funder[[1L]], "Wellcome Trust")
  expect_equal(r2$funders$funder_doi[[1L]], "10.13039/100010269")
  expect_equal(r2$funders$award_ids[[1L]], "WT-99")
})


test_that("license_check falls back to info_match license metadata before text scan", {
  p <- test_paper("An article with no license printed in the body.")
  p$info$license <- NA_character_
  p$info$license_url <- NA_character_
  p$info$license_spdx <- NA_character_
  p$info_match <- data.frame(
    service = "crossref",
    license_spdx = "CC-BY-4.0",
    license_url = "https://creativecommons.org/licenses/by/4.0/",
    stringsAsFactors = FALSE
  )

  res <- module_run(p, "license_check")
  expect_equal(res$traffic_light, "green")
  expect_equal(res$table$license[[1L]], "CC-BY-4.0")
  expect_equal(res$table$found_by[[1L]], "bibr")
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


test_that(".table_tests honours multi-row header_rows from bibr 12.6+/13.0", {
  p <- test_paper(c("Results in Table 1.", "Table 1. Regression summary."))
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



test_that("bibr contents already flatten the HTML header before the first result", {
  for (version in c("12.6", "12.7", "13.0")) {
    p <- test_paper(c("Results.", "Table 1. Regression summary."))
    p$info$schema_version <- version
    p$table <- data.frame(
      table_id = 1L, section_id = 1L, text_id = 2L,
      caption = "Table 1. Regression summary.", header_rows = 2L
    )
    p$table$contents <- list(list(
      c("Predictor", "Model / b", "Model / SE", "Model / p"),
      c("Treatment", "0.52", "0.14", ".001"),
      c("Age", "0.10", "0.08", ".214")
    ))
    expect_equal(extract_p_values(p)$p_value, c(.001, .214))
    expect_length(.table_tests(p), 2L)
    expect_equal(p$table$header_rows, 2L)
  }
})


test_that("legacy PDFium hyphens are safe in table headers and cells", {
  x <- list(
    schema_version = "13.0", paper_id = "legacy",
    table = list(
      list(
        table_id = 1L, html = "<table>well\uFFFEbeing</table>",
        contents = list(c("well\uFFFEbeing", "p"), c("\u22122", ".127"))
      ),
      list(
        table_id = 2L, html = NULL,
        contents = NULL
      )
    )
  )
  p <- .read_bibr12_from_list(x)
  expect_equal(p$table$html[[1]], "<table>well-being</table>")
  expect_equal(p$table$contents[[1]], list(c("well-being", "p"), c("\u22122", ".127")))
  expect_true(is.na(p$table$html[[2]]))
  expect_equal(p$table$contents[[2]], list())
})

test_that(".contents_header_rows handles int IDs, duplicate IDs, future versions, and unflattened JATS", {
  # 1. Future numeric versions ("13", "14.0") and integer paper_id in a paperlist
  for (ver in c("13", "14.0")) {
    p <- test_paper(c("Main text.", "Table 1."))
    p$paper_id <- 123L
    p$info$schema_version <- ver
    p$table <- data.frame(
      table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
      html = NA_character_, caption = "Table 1.",
      page_number = 1L, header_rows = 2L, stringsAsFactors = FALSE
    )
    p$table$contents <- list(list(c("Var", "Model / p"), c("X", ".011")))
    pl <- paperlist(p)
    pv <- extract_p_values(pl)
    expect_equal(pv$p_value[pv$place == "table_cell"], 0.011)
  }

  # 2. Duplicate paper_id across mixed schemas aligns by position, not ID
  p_raw <- test_paper(c("Main text.", "Table 1."))
  p_raw$paper_id <- "dup"
  p_raw$info$schema_version <- "12.5"
  p_raw$table <- data.frame(
    table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
    html = NA_character_, caption = "Table 1.",
    page_number = 1L, header_rows = 2L, stringsAsFactors = FALSE
  )
  p_raw$table$contents <- list(list(c("Var", "Model"), c("Var", "p"), c("X", ".021")))

  p_flat <- test_paper(c("Main text.", "Table 1."))
  p_flat$paper_id <- "dup"
  p_flat$info$schema_version <- "13.0"
  p_flat$table <- data.frame(
    table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
    html = NA_character_, caption = "Table 1.",
    page_number = 1L, header_rows = 2L, stringsAsFactors = FALSE
  )
  p_flat$table$contents <- list(list(c("Var", "Model / p"), c("X", ".032")))

  pl_dup <- paperlist(p_raw, p_flat)
  pv_dup <- extract_p_values(pl_dup)
  expect_equal(sort(pv_dup$p_value[pv_dup$place == "table_cell"]), c(0.021, 0.032))

  # 3. JATS-extras unflattened fallback (schema_version=12.6, contents rows == HTML <tr> count)
  p_jats <- test_paper(c("Main text.", "Table 1."))
  p_jats$info$schema_version <- "12.6"
  p_jats$table <- data.frame(
    table_id = 1L, label = "1", section_id = 1L, text_id = 2L,
    html = "<table><thead><tr><th>Var</th><th>Model</th></tr><tr><th>Var</th><th>p</th></tr></thead><tbody><tr><td>X</td><td>.043</td></tr></tbody></table>",
    caption = "Table 1.", page_number = 1L, header_rows = 2L, stringsAsFactors = FALSE
  )
  p_jats$table$contents <- list(list(c("Var", "Model"), c("Var", "p"), c("X", ".043")))
  pv_jats <- extract_p_values(p_jats)
  expect_equal(pv_jats$p_value[pv_jats$place == "table_cell"], 0.043)
  expect_equal(length(.table_tests(p_jats)), 1L)
})

test_that("bibr 12.x import recursively repairs U+FFFE in list-typed contents rows", {
  x <- list(
    schema_version = "12.7",
    metadata = list(title = "Nested list contents"),
    text = list(list(text_id = 1L, section_id = 1L, text = "Table 1.")),
    table = list(
      list(
        table_id = 1L,
        html = "<table>p\uFFFEvalue</table>",
        contents = list(list("well\uFFFEbeing", NULL), list("\u22122", ".05"))
      )
    )
  )
  p <- .read_bibr12_from_list(x)
  expect_equal(p$table$html[[1]], "<table>p-value</table>")
  expect_false(any(grepl("\uFFFE", unlist(p$table$contents[[1]]), fixed = TRUE)))
})
