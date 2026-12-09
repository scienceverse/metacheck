test_that(".json_text serializes empty named and unnamed lists as valid JSON (U270)", {
  expect_equal(metacheck:::.json_text(stats::setNames(list(), character(0))), "{}")
  expect_equal(metacheck:::.json_text(list()), "[]")
  nested <- list(a = stats::setNames(list(), character(0)), b = list(), c = 1L)
  txt <- metacheck:::.json_text(nested)
  expect_true(jsonlite::validate(txt))
  expect_equal(txt, '{"a":{},"b":[],"c":1}')
})

test_that(".rocrate_variables produces empty ids for empty variable lists (U271)", {
  res <- metacheck:::.rocrate_variables(list())
  expect_equal(res$ids, character(0))
  expect_length(res$entities, 0L)
})

test_that(".FAIR_repo_merge_description does not match NA names to NA (U273)", {
  own <- list(variableMeasured = list(
    list(description = "author unnamed"),
    list(name = "age", description = "author age")
  ))
  made <- list(variableMeasured = list(
    list(description = "metacheck unnamed", valueType = "numeric"),
    list(name = "age", valueType = "numeric"),
    list(name = "rt", valueType = "numeric")
  ))
  merged <- metacheck:::.FAIR_repo_merge_description(own, made)
  vm <- merged$variableMeasured
  expect_length(vm, 4L)
  # Author's unnamed variable kept untouched (no valueType merged from metacheck's unnamed)
  expect_null(vm[[1]]$valueType)
  expect_equal(vm[[1]]$description, "author unnamed")
  # Named "age" merged
  expect_equal(vm[[2]]$description, "author age")
  expect_equal(vm[[2]]$valueType, "numeric")
  # Both metacheck's unnamed variable and "rt" added
  descs <- vapply(vm, \(x) x$description %||% "", character(1))
  expect_true("metacheck unnamed" %in% descs)
})

test_that("extract_p_values reads decimal commas with trailing spaces inside sentences (U268)", {
  p <- test_paper("The difference was significant, p = 0,037 was found, and x p=0,04 and y.")
  res <- extract_p_values(p)
  expect_equal(res$p_value, c(0.037, 0.04))
})

test_that(".norm_value normalizes Unicode minus, dashes, superscript minus, and spaces before decimal commas (U266)", {
  forms <- c("\u22120,5", "\u2212 0,5", "\u2212,5", "\u2013 0,5", "\u2014 0,5",
             "- 0,5", "\u207b0,5", "\u00c00,5")
  for (f in forms) {
    v <- metacheck:::.norm_value(f)
    expect_equal(v$num, -0.5, info = f)
    expect_equal(v$dec, 1L, info = f)
  }
  expect_equal(metacheck:::.norm_value("\u22120,05")$num, -0.05)
  # Thousands separators remain intact
  expect_equal(metacheck:::.norm_value("1,234")$num, 1234)
  expect_equal(metacheck:::.norm_value("1.234,5")$num, 1234.5)
})

test_that(".numeric_col_fraction preserves bit64::integer64 columns including negatives and NA (U262)", {
  skip_if_not_installed("bit64")
  df <- data.frame(
    id = c(1L, 2L, 3L),
    big = bit64::as.integer64(c("12345678901", NA, "-5")),
    stringsAsFactors = FALSE
  )
  expect_equal(metacheck:::.numeric_col_fraction(df), 1)
})

test_that("paper_write(schema_version = NULL) round-trips 12.x papers without losing fields (U259)", {
  dp <- demopaper()
  d <- tempfile("mc_u259_")
  dir.create(d, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  path <- paper_write(dp, "demo_rt", d, schema_version = NULL)
  rt <- read(path)

  expect_equal(rt$paper_id, dp$paper_id)
  expect_equal(rt$info$schema_version, dp$info$schema_version)
  expect_equal(rt$info$sha256, dp$info$sha256)
  expect_equal(rt$info$file_hash, dp$info$file_hash)
  expect_equal(rt$info$abstract, dp$info$abstract)
  expect_equal(nrow(rt$footnote), nrow(dp$footnote))
  expect_equal(rt$xref$target_id, dp$xref$target_id)
  expect_equal(rt$figure$caption, dp$figure$caption)
  expect_equal(rt$table$caption, dp$table$caption)
})

test_that(".title_lines_with_next handles NA lines without crashing (U252)", {
  fc <- asNamespace("metacheck")
  art <- c("Funding", NA_character_, "Grant 123")
  expect_equal(fc$.title_lines_with_next(1L, art), 1L)
  art2 <- c("Funding", "", NA_character_)
  expect_equal(fc$.title_lines_with_next(1L, art2), 1L)
})

test_that("ref_miscitation handles factor doi columns in custom db (U253)", {
  dp <- demopaper()
  doi1 <- dp$bib$doi[!is.na(dp$bib$doi) & nzchar(dp$bib$doi)][1]
  db <- data.frame(
    doi = factor(doi1),
    reftext = "Test ref",
    warning = "Check citation",
    stringsAsFactors = FALSE
  )
  res <- module_run(dp, "ref_miscitation", db = db)
  expect_equal(res$traffic_light, "yellow")
  expect_gte(nrow(res$table), 1L)
})

test_that("figshare_info tolerates non-list/atomic authors fields (U254)", {
  local_mocked_bindings(online = \(...) TRUE)
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(
      id = 12345L,
      title = "Sample Dataset",
      doi = "10.6084/m9.figshare.12345",
      authors = "Jane Doe",
      files = list(list(name = "data.csv", size = 100L,
                        download_url = "https://ndownloader.figshare.com/files/1"))
    ))
  })
  res <- figshare_info("https://figshare.com/articles/dataset/sample/12345")
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 1L)
  expect_equal(res$title, "Sample Dataset")
  expect_equal(res$authors[[1]], character(0))
})

test_that(".download_failed_text replaces NA/empty errors with 'no reason given' (U256)", {
  failed <- data.frame(
    repo_url = c("https://osf.io/abcde", "https://osf.io/abcde"),
    file_name = c("a.csv", "b.csv"),
    error = c(NA_character_, ""),
    stringsAsFactors = FALSE
  )
  txt <- metacheck:::.download_failed_text(failed)
  expect_true(any(grepl("no reason given (2)", txt$report, fixed = TRUE)))
})

test_that(".grobid_to_bibr12 uses explicit source_pdf when provided (U260)", {
  pdf_path <- demofile("pdf")
  xml_path <- demofile("xml")
  tmp_xml <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp_xml), add = TRUE)
  file.copy(xml_path, tmp_xml)

  p <- metacheck:::.grobid_to_bibr12(tmp_xml, source_pdf = pdf_path)
  expect_equal(p$info$file_name, basename(pdf_path))
  expect_equal(p$info$input_format, "pdf")
  expect_equal(p$info$sha256, metacheck:::.bibr12_sha256(pdf_path))
  warn_codes <- vapply(p$extraction$warnings %||% list(), \(w) w$code %||% "", character(1))
  expect_false("METACHECK_SOURCE_IS_TEI" %in% warn_codes)
})

test_that(".bibr10_to_bibr12 does not assign body text to sectionless floats (U261)", {
  p10 <- paper()
  p10$paper_id <- "legacy_na_float"
  p10$info$schema_version <- NULL
  p10$info$file_name <- "legacy.json"
  p10$section <- data.frame(section_id = 1L, header = "Intro", section_type = "body",
                            stringsAsFactors = FALSE)
  p10$text <- data.frame(
    text_id = c(1L, 2L),
    section_id = c(1L, NA_integer_),
    paragraph_id = c(1L, 2L),
    text = c("Body text.", "Unsectioned stray text."),
    stringsAsFactors = FALSE
  )
  p10$figure <- data.frame(figure_id = 1L, section_id = NA_integer_,
                           stringsAsFactors = FALSE)
  p10$table <- data.frame(table_id = 1L, section_id = NA_integer_,
                          stringsAsFactors = FALSE)
  p12 <- metacheck:::.bibr10_to_bibr12(p10, "legacy.json")
  expect_true(is.na(p12$figure$text_id[1]))
  expect_true(is.na(p12$figure$caption[1]))
  expect_true(is.na(p12$table$text_id[1]))
  expect_true(is.na(p12$table$caption[1]))
})

test_that("psychds_file_plan normalizes backslashes in file_name fallback (U264)", {
  s <- data.frame(
    file_name = "a\\b.R",
    file_path = NA_character_,
    data_type = "code",
    stringsAsFactors = FALSE
  )
  plan <- psychds_file_plan(s)
  expect_equal(plan$table$current_path, "a/b.R")
})

test_that("stat_check and stat_effect_size accept text tables with no matches (U269)", {
  tx <- data.frame(
    paper_id = c("p1", "p1", "p2"),
    section_id = c(1L, 1L, 1L),
    paragraph_id = c(1L, 2L, 1L),
    text_id = c(1L, 2L, 1L),
    text = c("No stats here.", "Still none.", "Another paper without tests."),
    stringsAsFactors = FALSE
  )
  r1 <- module_run(tx, "stat_check")
  expect_equal(r1$traffic_light, "na")
  expect_equal(unique(r1$summary_table$paper_id), c("p1", "p2"))

  r2 <- module_run(tx, "stat_effect_size")
  expect_equal(r2$traffic_light, "na")
  expect_equal(unique(r2$summary_table$paper_id), c("p1", "p2"))
})

test_that("report_qmd preserves literal %s in paper titles (U244)", {
  p <- test_paper("Some body text.")
  p$info$title <- "A 100%s title with %s markers"
  p$info$doi <- "10.1234/test-doi"
  out <- report_qmd(list(), paper = p)
  qmd_txt <- paste(out, collapse = "\n")
  expect_true(grepl("A 100%s title with %s markers", qmd_txt, fixed = TRUE))
  expect_true(grepl("10.1234/test-doi", qmd_txt, fixed = TRUE))
  expect_false(grepl("%s <!-- doi", qmd_txt, fixed = TRUE))
})

test_that("repo_check no_repo_info reads osf_desc_all for preprint-only OSF links (U272)", {
  preprint_url <- "https://osf.io/preprints/psyarxiv/abcde"
  local_mocked_bindings(
    online = \(...) TRUE,
    osf_info = function(osf_url, ...) {
      data.frame(
        osf_url = osf_url,
        osf_id = "abcde",
        osf_type = "preprints",
        parent = NA_character_,
        kind = NA_character_,
        public = TRUE,
        name = "Our Study Preprint",
        description = "Preprint manuscript",
        path = NA_character_,
        download_url = NA_character_,
        size = NA_real_,
        filetype = NA_character_,
        provider = NA_character_,
        stringsAsFactors = FALSE
      )
    }
  )
  p <- test_paper(paste("Preprint available at", preprint_url))
  mo <- suppressMessages(module_run(p, "repo_check", references = FALSE, peek_zips = FALSE))
  expect_equal(mo$summary_table$repo_n, 0)
  expect_equal(mo$ownership$dep_title[1], "Our Study Preprint")
  expect_equal(mo$ownership$ownership_group[1], "not_data")
  expect_equal(mo$summary_table$repo_own, 0L)
})

test_that("reproducibility_check sequential paperlist preserves chained prev_outputs (U265)", {
  p1 <- test_paper("Paper 1 text."); p1$paper_id <- "p1"
  p2 <- test_paper("Paper 2 text."); p2$paper_id <- "p2"
  pl <- paperlist(p1, p2)

  # Build a minimal chained code_check output with 1 script for p1 and 0 for p2
  d <- tempfile("mc_u265_")
  dir.create(d, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  s1 <- file.path(d, "script1.R")
  writeLines("x <- 1 + 1", s1)

  fake_code <- structure(list(
    paper = pl,
    module = "code_check",
    summary_table = data.frame(paper_id = c("p1", "p2"), stringsAsFactors = FALSE),
    table = data.frame(
      paper_id = "p1",
      repo_url = "local",
      file_name = "script1.R",
      file_path = "script1.R",
      file_location = s1,
      language = "R",
      parses = TRUE,
      stringsAsFactors = FALSE
    ),
    prev_outputs = list(
      data_check = list(
        module = "data_check",
        structure = data.frame(
          paper_id = "p1",
          repo_url = "local",
          file_name = "script1.R",
          file_path = "script1.R",
          file_location = s1,
          data_type = "code",
          stringsAsFactors = FALSE
        )
      )
    )
  ), class = "metacheck_module_output")

  # Ensure code_check is NOT re-invoked (its chained table must be used)
  res <- suppressMessages(module_run(fake_code, "reproducibility_check",
                                     execute = FALSE, workers = 1))
  expect_equal(nrow(res$summary_table), 2L)
  expect_equal(res$summary_table$paper_id, c("p1", "p2"))
  expect_equal(res$summary_table$repro_code_n[1], 1L)
  expect_equal(res$summary_table$repro_code_n[2], 0L)
})

test_that(".zip_fetch_members serves small zips from zip_peek tail cache with zero extra requests (D67)", {
  # Build a valid uncompressed zip in memory using zip::zipr
  skip_if_not_installed("zip")
  src <- tempfile("mc_d67_src_")
  dir.create(src, recursive = TRUE)
  on.exit(unlink(src, recursive = TRUE), add = TRUE)
  writeLines("x,y\n1,2", file.path(src, "data.csv"))
  writeLines("hello world", file.path(src, "notes.txt"))
  zf <- tempfile(fileext = ".zip")
  on.exit(unlink(zf), add = TRUE)
  zip::zipr(zf, c(file.path(src, "data.csv"), file.path(src, "notes.txt")))
  bytes <- readBin(zf, "raw", file.info(zf)$size)

  url <- "https://tail-cache.example/small.zip"
  withr::defer({
    suppressWarnings(rm(list = url, envir = metacheck:::.zip_peek_cache))
    metacheck:::.zip_tail_cache_drop(url)
  })

  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    # Simulate a host that returns 200 with full body even for Range requests
    httr2::response(
      status_code = 200L,
      headers = list(`Content-Length` = as.character(length(bytes))),
      body = bytes
    )
  })

  cd <- metacheck:::zip_peek(url, size = length(bytes))
  expect_setequal(cd$name, c("data.csv", "notes.txt"))
  expect_equal(calls, 1L)

  calls <- 0L
  dest <- tempfile("mc_d67_dest_")
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  got <- metacheck:::.zip_fetch_members(url, dest = dest)
  expect_true(all(got$ok))
  # Zero additional HTTP requests: served directly from cached tail bytes!
  expect_equal(calls, 0L)
  expect_equal(readLines(file.path(dest, "notes.txt")), "hello world")
})

test_that(".download_many_parallel skips known rate-limited hosts upfront when skip_on_api_limit is TRUE (D68)", {
  host <- "rl-parallel-test.example"
  url1 <- paste0("https://", host, "/file1.csv")
  url2 <- paste0("https://", host, "/file2.csv")
  # Seed known rate limit window for this host
  metacheck:::.host_rate_limit_record(host, 60)
  withr::defer(suppressWarnings(rm(list = host, envir = metacheck:::.host_rate_limit_cache)))

  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    httr2::response(status_code = 200L, body = charToRaw("ok"))
  })

  dests <- c(tempfile(fileext = ".csv"), tempfile(fileext = ".csv"))
  on.exit(unlink(dests), add = TRUE)
  errs <- metacheck:::.download_many_parallel(c(url1, url2), dests, skip_on_api_limit = TRUE)
  expect_equal(calls, 0L)
  expect_equal(errs, rep("API rate limit exhausted: known rate-limited host, skip_on_api_limit", 2L))
})

test_that("dataset_description.json is classified as collection-level documentation (D90)", {
  expect_equal(data_classify_files("dataset_description.json"), "documentation")
  expect_equal(data_classify_files("sub/dataset_description.json"), "documentation")
  expect_equal(metacheck:::.data_doc_role("dataset_description.json"), "readme")
  expect_equal(data_classify_files("ro-crate-metadata.json"), "documentation")
})
