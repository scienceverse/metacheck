test_that("inplasy_info", {
  expect_true(is.function(metacheck::inplasy_info))
  expect_no_error(helplist <- help(inplasy_info, metacheck))

  expect_error(inplasy_info(bad_arg))
  expect_error(inplasy_info(list(1)), "id must be")

  # nothing asked for, or no INPLASY id: no request
  local_mocked_bindings(.inplasy_fetch = function(id) stop("no request expected"), .package = "metacheck")
  r <- inplasy_info(character(0))
  expect_equal(nrow(r), 0)
  r <- inplasy_info("NCT01234567")
  expect_equal(r$error, "not an INPLASY number")
  expect_equal(metacheck:::.inplasy_key(c("INPLASY202050001", "inplasy 202050001", "10.37766/inplasy2020.5.0001",
                                          "https://doi.org/10.37766/inplasy2025.10.0001", "INPLASY2020")),
               c("INPLASY202050001", "INPLASY202050001", "INPLASY202050001", "INPLASY2025100001", NA))
  expect_equal(metacheck:::.inplasy_url(c("INPLASY202050001", "INPLASY2025100001")),
               c("https://inplasy.com/inplasy-2020-5-0001/", "https://inplasy.com/inplasy-2025-10-0001/"))
})

test_that("the sections of an INPLASY protocol", {
  labels <- c("Review question / Objective", "Main outcome(s)", "Conflicts of interest",
              "Review Stage at time of this submission", "Support")
  # the form until 2024: "Label:", a label broken over two lines, a section
  # given twice (the body's copy is taken)
  old <- paste("Review question / Objective: Is it safe? INTRODUCTION",
               "Review Stage at time of this\nsubmission: The review has not yet started.",
               "Review question / Objective: Is massage safe?",
               "Main outcome(s): Weekly bowel movements.", sep = "\n")
  s <- metacheck:::.inplasy_sections(old, labels)
  expect_equal(s[["Review question / Objective"]], "Is massage safe?")
  expect_equal(s[["Review Stage at time of this submission"]], "The review has not yet started.")
  expect_equal(s[["Main outcome(s)"]], "Weekly bowel movements.")
  # the form since 2025: "Label - ", a label alone at the start of a line,
  # a drop cap
  new <- paste("Support - California Northstate University.",
               "Review Stage at time of this submission - Completed but not published.",
               "R\n eview question / Objective In patients with eating disorders?",
               "Main outcome(s) Percentage change from baseline.", sep = "\n")
  s <- metacheck:::.inplasy_sections(new, labels)
  expect_equal(s[["Support"]], "California Northstate University.")
  expect_equal(s[["Review Stage at time of this submission"]], "Completed but not published.")
  expect_equal(s[["Review question / Objective"]], "In patients with eating disorders?")
  expect_equal(s[["Main outcome(s)"]], "Percentage change from baseline.")
  expect_equal(metacheck:::.inplasy_sections("nothing here", labels), list())

  # a page in two columns is read column by column
  page <- paste0(sprintf("%-50s%s", paste("left", 1:4), paste("right", 1:4)), collapse = "\n")
  page <- paste0(page, "\n", strrep("x", 70))
  txt <- metacheck:::.inplasy_pdf_text(page)
  expect_match(txt, "left 4\n", fixed = TRUE)
  expect_true(regexpr("left 4", txt) < regexpr("right 1", txt))
})

test_that("inplasy_info reads a protocol's PDF", {
  skip_if_not_installed("pdftools")
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.prereg.wait = 0)
  r <- inplasy_info(c("INPLASY202050001", "10.37766/inplasy2020.5.0001", "INPLASY202099999"))
  expect_equal(r$id, c("INPLASY202050001", "INPLASY202050001", "INPLASY202099999"))
  expect_equal(r$error, c(NA, NA, "not found on INPLASY"))
  expect_equal(r$url[1], "https://inplasy.com/inplasy-2020-5-0001/")
  expect_match(r$title[1], "^Short and long-term efficacy of massage")
  expect_equal(r$date_registered[1], "2020-05-01")
  expect_equal(r$research_questions[1], "Is massage treatment effectiveness and safe for patients?")
  expect_match(r$primary_outcomes[1], "weekly spontaneous bowel movements", fixed = TRUE)
  expect_match(r$statistical_tests[1], "^Data analysis will be performed with Review Manager")
  expect_equal(r$review_stage[1], "The review has not yet started.")
  expect_equal(r$conflicts_of_interest[1], "No.")
  expect_equal(r$contact[1], "Ying Tang, 894736772@qq.com")
  expect_equal(r$language_restriction[1], "English and Chinese.")
  expect_true(is.na(r$registered_prospectively[1]))
}, mock = "mock")

test_that("prereg_check reads the review's INPLASY registration", {
  skip_if_not_installed("pdftools")
  metacheck:::.prereg_session_clear()
  p <- test_paper("The protocol was registered on INPLASY (INPLASY202050001).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on INPLASY was read", fixed = TRUE)
  expect_match(report, "The review has not yet started.", fixed = TRUE)
}, mock = "mock")
