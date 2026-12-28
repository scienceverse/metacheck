test_that("text_search excludes text$kind == 'reference' even when section_id is NA", {
  p <- test_paper(c("The treatment improved accuracy, p = .012.",
                    "Smith, A. (2020). Placebo effects in memory, p = .045."))
  p$text$kind <- c("body", "reference")
  p$text$section_id <- c(1L, NA_integer_)
  body <- text_search(p)
  expect_equal(body$text_id, 1L)
  expect_equal(extract_p_values(p)$p_value, 0.012)
  with_refs <- text_search(p, include_refs = TRUE)
  expect_equal(with_refs$text_id, 1:2)
})

test_that("strict v13.0 export warns on dropped 12.6 fields and supports lossless sidecar roundtrip", {
  f <- test_path("fixtures", "bibr12", "full.json")
  p <- read(f)
  # Convert to 12.6 converted paper with populated 12.6 fields
  p$info$schema_version <- "12.6"
  p$extraction$producer <- list(name = "metacheck-jats", version = "0.6.1")
  p$info$copyright_holder <- "Author Collective"
  p$info$word_count <- 4200L
  p$info$ai_statement <- "No generative AI was used."
  p$funding <- data.frame(
    funding_id = 1L, funder = "NWO", funder_doi = "10.13039/501100003246",
    stringsAsFactors = FALSE
  )
  p$funding$award_ids <- list("VI.Vidi.123")
  p$funding$recipients <- list(c("A. Smith"))
  p$bib <- data.frame(
    bib_id = 1L, text_id = NA_integer_, bib_type = "dataset",
    doi = "10.5281/zenodo.1", title = "Dataset", authors = "Smith, A.",
    relation = "isSupplementTo", stringsAsFactors = FALSE
  )
  p$figure <- data.frame(
    figure_id = 1L, label = "1", caption = "Fig 1.",
    alt_text = "Scatter plot of scores", image_file = "fig1.png",
    stringsAsFactors = FALSE
  )
  p$related <- data.frame(
    related_id = 1L, relation = "preprint", doi = "10.31234/osf.io/abcde",
    url = "https://osf.io/abcde", title = "Preprint", stringsAsFactors = FALSE
  )

  tmp <- tempfile("v13_drop_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  expect_warning(
    out_path <- paper_write(p, "strict_v13", tmp, schema_version = "13.0", sidecar = TRUE),
    "METACHECK_V13_DROPPED_FIELDS|omitted populated 12.6 field"
  )
  raw <- jsonlite::read_json(out_path, simplifyVector = FALSE)
  expect_equal(raw$schema_version, "13.0")
  # Strict v13 JSON must NOT contain non-v13 keys
  expect_null(raw$related)
  expect_null(raw$metadata$copyright_holder)
  expect_null(raw$funding[[1]]$recipients)
  expect_null(raw$bib[[1]]$relation)
  expect_null(raw$figure[[1]]$alt_text)
  # Warning is recorded explicitly in extraction.warnings
  codes <- vapply(raw$extraction$warnings, \(w) w$code %||% "", character(1))
  expect_true("METACHECK_V13_DROPPED_FIELDS" %in% codes)
  # Sidecar preserves all dropped 12.6 fields losslessly and restores on read()
  sc_path <- file.path(tmp, "strict_v13.v126-extras.json")
  expect_true(file.exists(sc_path))
  reread <- read(out_path)
  expect_equal(reread$info$copyright_holder, "Author Collective")
  expect_equal(reread$info$word_count, 4200L)
  expect_equal(reread$info$ai_statement, "No generative AI was used.")
  expect_equal(reread$funding$recipients[[1]], "A. Smith")
  expect_equal(reread$bib$relation[[1]], "isSupplementTo")
  expect_equal(reread$figure$alt_text[[1]], "Scatter plot of scores")
  expect_equal(reread$figure$image_file[[1]], "fig1.png")
  expect_equal(nrow(reread$related), 1L)
  expect_equal(reread$related$doi[[1]], "10.31234/osf.io/abcde")
})

test_that("table$html fallback parses p-values and table tests when table$contents is empty", {
  p <- test_paper("Table 1. Regression results.")
  p$table <- data.frame(
    table_id = 1L, section_id = 1L, text_id = 1L, label = "1",
    caption = "Table 1. Regression results.",
    html = paste0(
      "<table><thead>",
      "<tr><th rowspan='2'>Predictor</th><th colspan='3'>Model 1</th></tr>",
      "<tr><th>b</th><th>t</th><th>p-value</th></tr>",
      "</thead><tbody>",
      "<tr><td>Age</td><td>\u22120.42</td><td>\u22122.15</td><td>0.034</td></tr>",
      "</tbody></table>",
      "<table><thead>",
      "<tr><th rowspan='2'>Predictor</th><th colspan='3'>Model 1</th></tr>",
      "<tr><th>b</th><th>t</th><th>p-value</th></tr>",
      "</thead><tbody>",
      "<tr><td>Income</td><td>0.51</td><td>3.80</td><td>\u22640.001</td></tr>",
      "</tbody></table>"
    ),
    stringsAsFactors = FALSE
  )
  p$table$contents <- list(list())

  pv <- extract_p_values(p)
  expect_equal(pv$place, c("table_cell", "table_cell"))
  expect_equal(pv$p_value, c(0.034, 0.001))
  expect_equal(pv$p_comp, c("=", "\u2264"))

  res <- module_run(p, "stat_p_exact")
  expect_equal(nrow(res$table), 2L)
  expect_equal(res$traffic_light, "green")

  tests <- .table_tests(p)
  expect_equal(length(tests), 2L)
  fams <- vapply(tests[[1]]$components, `[[`, "", "family")
  expect_true(all(c("b", "t", "p") %in% fams))
})

test_that("v13 StatExport with null offsets and url.where='furniture' roundtrip cleanly", {
  payload <- list(
    paper_id = "v13_edge",
    schema_version = "13.0",
    source = list(file_name = "v13_edge.pdf", sha256 = NULL, input_format = "pdf"),
    metadata = list(title = "Edge Case Paper", doi = "10.1234/edge.1"),
    author = list(), affiliation = list(), funding = list(),
    text = list(
      list(text_id = 1L, text = "We found t(24) = \u22122.40, p \u2264 .025 and p \u226a .001.",
           kind = "body", paragraph_id = 1L, section_id = 1L, page_number = 1L, formatted = NULL),
      list(text_id = 2L, text = "Doe, J. (2021). Cited paper, p = .99.",
           kind = "reference", paragraph_id = 2L, section_id = NULL, page_number = 2L, formatted = NULL)
    ),
    section = list(
      list(section_id = 1L, header = "Results", level = 1L, parent_section_id = NULL, section_type = "results")
    ),
    url = list(
      list(url_id = 1L, href = "https://osf.io/abcde", link_text = "OSF", text_id = 1L,
           start = NULL, end = NULL, table_id = NULL, where = "body"),
      list(url_id = 2L, href = "https://publisher.example/terms", link_text = "Terms",
           text_id = NULL, start = NULL, end = NULL, table_id = NULL, where = "furniture")
    ),
    bib = list(), bib_author = list(), xref = list(), figure = list(),
    table = list(), footnote = list(), equation = list(),
    stat = list(
      list(stat_id = 1L, text_id = 1L, lhs = "t", df = "24", comp = "=", rhs = "\u22122.40",
           start = NULL, end = NULL)
    ),
    supplement = list(), subject = list(), contributor = list(),
    review = list(), review_text = list(),
    metadata_match = list(), affiliation_match = list(),
    funding_match = list(), bib_match = list(),
    extraction = list(
      producer = list(name = "bibr", version = "0.13.0", build_sha = NULL),
      converter = NULL, completed_at = "2026-12-28T00:00:00Z",
      ocr = NULL, llm = NULL, warnings = list()
    )
  )
  tmp <- tempfile("v13_rt_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  src <- file.path(tmp, "in.json")
  jsonlite::write_json(payload, src, auto_unbox = TRUE, null = "null", na = "null")

  p <- read(src)
  expect_equal(p$url$where, c("body", "furniture"))
  expect_true(all(is.na(p$stat$start)))
  expect_equal(text_search(p)$text_id, 1L)
  expect_equal(module_run(p, "all_urls")$table$url, "https://osf.io/abcde")
  expect_equal(module_run(p, "all_urls", scope = "main")$table$url, "https://osf.io/abcde")
  expect_equal(
    module_run(p, "all_urls", scope = "with_furniture")$table$url,
    c("https://osf.io/abcde", "https://publisher.example/terms")
  )

  out <- paper_write(p, "out", tmp, schema_version = "13.0")
  p2 <- read(out)
  expect_equal(p2$url$where, c("body", "furniture"))
  expect_equal(nrow(p2$stat), 1L)
  expect_true(is.na(p2$stat$start[[1]]))
})

test_that("open_practices and repository finders surface repo links in supplement[].url without duplicating url[]", {
  p <- test_paper("We ran an experiment with 50 participants.")
  p$info$doi <- "10.1234/v13.supp.1"
  p$info$data_availability <- "All boundary fixtures and code are archived at https://osf.io/abcde."
  p$url <- data.frame(
    url_id = 1L, href = "https://osf.io/abcde", link_text = NA_character_,
    text_id = 1L, start = NA_integer_, end = NA_integer_, table_id = NA_integer_,
    where = "body", stringsAsFactors = FALSE
  )
  p$supplement <- data.frame(
    supplement_id = 1L, label = "Supplementary Data 1", text_id = NA_integer_,
    caption = "Boundary test bundle.", doi = "10.17605/osf.io/abcde",
    url = "https://osf.io/abcde", file_name = "boundary_cases.csv",
    media_type = "text/csv", stringsAsFactors = FALSE
  )

  # Does not duplicate url[] entry in osf_links() / .paper_links()
  expect_equal(nrow(osf_links(p)), 1L)
  expect_equal(osf_links(p)$href, "https://osf.io/abcde")

  # open_practices detects data_open via supplement[].url
  mo <- module_run(p, "open_practices")
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "repository")
  expect_true(any(grepl("https://osf.io/abcde", mo$report, fixed = TRUE)))

  # When url[] is empty and link appears ONLY in supplement[].url, both find it
  p_only <- p
  p_only$url <- p$url[0, , drop = FALSE]
  p_only$info$data_availability <- NA_character_
  expect_equal(osf_links(p_only)$href, "https://osf.io/abcde")
  mo_only <- module_run(p_only, "open_practices")
  expect_true(mo_only$summary_table$data_open)
  expect_equal(mo_only$summary_table$data_sharing, "repository")
})
