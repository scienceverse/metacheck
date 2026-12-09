test_that("module_info and module_run caches invalidate when a module file changes", {
  tmp <- tempfile(fileext = ".R")
  on.exit(unlink(tmp), add = TRUE)

  writeLines(c(
    "#' Cache Test V1",
    "#' @description Version 1",
    "#' @keywords general",
    "#' @param paper a paper",
    "#' @returns a list",
    "cache_test_mod <- function(paper) list(traffic_light = 'green', summary_text = 'v1')"
  ), tmp)

  info1 <- module_info(tmp)
  expect_equal(info1$title, "Cache Test V1")
  res1 <- module_run(test_paper("hello"), tmp)
  expect_equal(res1$summary_text, "v1")

  # Rewrite with a different size and content: cache must invalidate immediately
  writeLines(c(
    "#' Cache Test Version Two",
    "#' @description Version 2 updated",
    "#' @keywords method",
    "#' @param paper a paper",
    "#' @returns a list",
    "cache_test_mod <- function(paper) list(traffic_light = 'yellow', summary_text = 'v2-updated')"
  ), tmp)

  info2 <- module_info(tmp)
  expect_equal(info2$title, "Cache Test Version Two")
  res2 <- module_run(test_paper("hello"), tmp)
  expect_equal(res2$summary_text, "v2-updated")
  expect_equal(res2$traffic_light, "yellow")
})

test_that("multi-pattern text_search calls paper_table once per table, not once per pattern", {
  dp <- demopaper()
  pats <- c("significant", "error", "study", "data", "participants", "alpha")

  calls <- 0L
  orig_pt <- paper_table
  testthat::local_mocked_bindings(
    paper_table = function(...) {
      calls <<- calls + 1L
      orig_pt(...)
    }
  )

  res_multi <- text_search(dp, pats)
  # One call for "text" and one call for "section" across all 6 patterns
  expect_lte(calls, 2L)

  # Exact equivalence against per-pattern search
  expected <- do.call(dplyr::bind_rows, lapply(pats, \(p) text_search(dp, p))) |> unique()
  expect_equal(res_multi, expected)

  # Exclude equivalence
  res_excl <- text_search(dp, pats, exclude = TRUE)
  expected_excl <- Reduce(dplyr::intersect, lapply(pats, \(p) text_search(dp, p, exclude = TRUE))) |> unique()
  expect_equal(res_excl, expected_excl)
})

test_that("session memo invalidates when paper is mutated", {
  p <- test_paper(c("Alpha sentence.", "Beta sentence."))
  .with_session({
    r1 <- text_search(p, "Alpha")
    expect_equal(nrow(r1), 1L)

    p$text$text[1] <- "Gamma sentence."
    r2 <- text_search(p, "Alpha")
    r3 <- text_search(p, "Gamma")
    expect_equal(nrow(r2), 0L)
    expect_equal(nrow(r3), 1L)
  })
})

test_that("session memo reuses derived tables and nested repo_check within report_module_run", {
  dp <- demopaper()

  ref_calls <- 0L
  orig_pt <- paper_table
  testthat::local_mocked_bindings(
    paper_table = function(paper, table, cols = NULL) {
      if (identical(table, "bib")) ref_calls <<- ref_calls + 1L
      orig_pt(paper, table, cols)
    }
  )

  .with_session({
    r1 <- ref_table(dp)
    r2 <- ref_table(dp)
    r3 <- ref_table(dp)
    expect_identical(r1, r2)
    expect_identical(r2, r3)
  })
  expect_false(.session_active())
  expect_equal(ref_calls, 1L)

  # report_module_run() must also cleanly tear down its session on exit
  report_module_run(dp, c("stat_p_exact"))
  expect_false(.session_active())
  module_run(dp, "stat_p_exact")
  expect_false(.session_active())
})

test_that("retractionwatch and FLoRA cache RDS reads in process", {
  # Warm cache once
  rw1 <- retractionwatch()
  fl1 <- FLoRA()
  expect_gt(nrow(rw1), 0L)
  expect_gt(nrow(fl1), 0L)

  # Subsequent calls return the same cached frames without re-reading disk
  expect_identical(retractionwatch(), rw1)
  expect_identical(FLoRA(), fl1)
})

test_that("codebook dictionary scan prefilter matches brute-force PCRE scan identically", {
  cbc <- new.env(parent = asNamespace("metacheck"))
  sys.source(module_find("codebook_check"), envir = cbc)

  # Test on demopaper + synthetic paper covering possessives, hyphenless joins,
  # acronyms, and single-word names
  dp <- demopaper()
  synth <- test_paper(c(
    "Participants completed Raven's Advanced Progressive Matrices and BFI-2.",
    "We administered a metaanalysis task, a Stroop task, and the DASS-21.",
    "The Beck Depression Inventory (BDI) and PANAS were collected."
  ))

  brute <- function(paper, dict) {
    hay <- paste(as.character(paper$text$text), collapse = " \n ")
    hit <- vapply(seq_len(nrow(dict)), function(i) {
      pat <- cbc$.scale_text_pattern(dict$name[i], dict$acronym[i])
      isTRUE(tryCatch(grepl(pat, hay, perl = TRUE, ignore.case = TRUE),
                      error = function(e) FALSE))
    }, logical(1))
    unique(dict$name[hit])
  }

  for (p in list(dp, synth)) {
    expect_equal(cbc$.scan_paper_with_dict(p, cbc$.scale_dictionary()),
                 brute(p, cbc$.scale_dictionary()))
    expect_equal(cbc$.scan_paper_with_dict(p, cbc$.task_dictionary()),
                 brute(p, cbc$.task_dictionary()))
  }
})

test_that(".dv_careless_block skips IRV when unflagged and matches full IRV when flagged", {
  skip_if_not_installed("careless")
  df_clean <- data.frame(q1 = c(1, 2, 3, 4), q2 = c(2, 3, 4, 5), q3 = c(3, 4, 5, 1),
                         q4 = c(4, 5, 1, 2), q5 = c(5, 1, 2, 3))
  expect_null(.dv_careless_block(df_clean, paste0("p", 1:4), "1-5", "q"))

  df_flag <- rbind(df_clean, c(3, 3, 3, 3, 3), c(2, 2, 2, 2, 2))
  res <- .dv_careless_block(df_flag, paste0("p", 1:6), "1-5", "q")
  expect_equal(nrow(res), 2L)
  expect_equal(res$respondent, c("p5", "p6"))
  expect_equal(res$irv, c(0, 0))
})
