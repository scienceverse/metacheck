test_that("pcte_info", {
  expect_true(is.function(metacheck::pcte_info))
  expect_no_error(helplist <- help(pcte_info, metacheck))

  expect_error(pcte_info(bad_arg))
  expect_error(pcte_info(list(1)), "id must be")

  # nothing asked for, or no PreclinicalTrials.eu id: no request
  local_mocked_bindings(.pcte_fetch = function() stop("no request expected"), .package = "metacheck")
  r <- pcte_info(character(0))
  expect_equal(nrow(r), 0)
  r <- pcte_info("NCT01234567")
  expect_equal(r$error, "not a PreclinicalTrials.eu number")
  expect_equal(metacheck:::.pcte_key(c("PCTE0000405", "pcte 0000405", "PCTE405")),
               c("PCTE0000405", "PCTE0000405", NA))
})

test_that("the text of a PreclinicalTrials.eu item", {
  txt <- metacheck:::.pcte_text
  expect_equal(txt("<p>Male <b>Wistar</b> rats</p>"), "Male Wistar rats")
  expect_equal(txt(list("investigator_driven", "other")), c("investigator_driven", "other"))
  expect_equal(txt(list(list(type = "control", number = "12"))), "control, 12")
  expect_equal(txt("computer_generated"), "computer generated")
  expect_equal(txt(NULL), character(0))
})

test_that("pcte_info reads all protocols in one request, with what was registered", {
  metacheck:::.prereg_session_clear()
  n <- 0
  fetch <- metacheck:::.pcte_fetch
  local_mocked_bindings(.pcte_fetch = function() { n <<- n + 1; fetch() }, .package = "metacheck")
  r <- pcte_info(c("PCTE0000687", "PCTE0000405", "PCTE9999999"))
  expect_equal(n, 1)
  expect_equal(r$error, c(NA, NA, "not found on PreclinicalTrials.eu"))
  expect_equal(r$url[1], "https://preclinicaltrials.eu/database/PCTE0000687")
  # the start date was moved after registration; the registered one counts
  expect_equal(r$date_registered[1], "2026-02-16")
  expect_equal(r$date_start_registered[1], "2026-02-02")
  expect_equal(r$date_start[1], "2026-03-02")
  expect_false(r$registered_prospectively[1])
  expect_equal(r$days_registered_after_start[1], 14)
  expect_match(r$changed_since_registration[1], "primary_outcomes", fixed = TRUE)
  expect_false(identical(r$primary_outcomes[1], r$primary_outcomes_registered[1]))
  expect_equal(r$sample_size[1:2], c(9L, 70L))
  expect_equal(r$revisions[1:2], c(1L, 1L))

  # another one: no second request
  expect_equal(pcte_info("PCTE0000405")$title, r$title[2])
  metacheck:::.prereg_session_clear()
  expect_equal(nrow(pcte_info("PCTE0000405")), 1)
  expect_equal(n, 2)
}, mock = "mock")

test_that("prereg_check reads the study's PreclinicalTrials.eu registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The study protocol was registered at PreclinicalTrials.eu (PCTE0000687).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registered_after_start, 1)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on PreclinicalTrials.eu was read", fixed = TRUE)
  expect_match(report, "the primary readout parameter was changed after registration", fixed = TRUE)
  # the sample size as written, of which sample_size is the first number (#889)
  expect_match(report, "n = 9 animals per group are required", fixed = TRUE)
}, mock = "mock")
