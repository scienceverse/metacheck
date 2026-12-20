test_that("ctis_info", {
  expect_true(is.function(metacheck::ctis_info))
  expect_no_error(helplist <- help(ctis_info, metacheck))

  expect_error(ctis_info(bad_arg))
  expect_error(ctis_info(list(1)), "id must be")

  # nothing asked for, or no EU CT number: no request
  local_mocked_bindings(.ctis_fetch = function(id) stop("no request expected"), .package = "metacheck")
  r <- ctis_info(character(0))
  expect_equal(nrow(r), 0)
  r <- ctis_info("2015-001314-10")
  expect_equal(r$error, "not a CTIS number")
  expect_true(is.na(r$transitioned))
  expect_equal(metacheck:::.ctis_key(c("2023-507164-39-00", "2023-507164-39-00 ", "2015-001314-10", "2023-407164-39-00")),
               c("2023-507164-39-00", "2023-507164-39-00", NA, NA))
})

test_that("the CTIS rows of the fields table", {
  f <- metacheck:::.prereg_registry_fields("ctis")
  expect_true(all(c("title", "primary_outcomes", "date_registered", "date_start",
                    "sample_size", "eudract_number", "contact") %in% f$field))
})

test_that("ctis_info reads trials, and one moved from EudraCT", {
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.prereg.wait = 0)
  r <- ctis_info(c("2023-507164-39-00", "2026-527098-13-00", "2023-599999-99-00", "foo"))
  expect_equal(r$error, c(NA, NA, "not found on CTIS", "not a CTIS number"))
  expect_equal(r$url[2], "https://euclinicaltrials.eu/search-for-clinical-trials/?lang=en&EUCT=2026-527098-13-00")

  # submitted to CTIS before it started
  expect_false(r$transitioned[2])
  expect_equal(r$date_registered[2], "2026-09-16")
  expect_equal(r$date_start[2], "2026-12-09")
  expect_true(r$registered_prospectively[2])
  expect_equal(r$days_registered_after_start[2], -84)
  expect_equal(r$sample_size[2], 17L)
  expect_match(r$primary_outcomes[2], "FVC", fixed = TRUE)
  expect_match(r$contact[2], "@", fixed = TRUE)

  # moved from EudraCT: registered there, so no timing from CTIS
  expect_true(r$transitioned[1])
  expect_equal(r$eudract_number[1], "2020-000233-41")
  expect_true(is.na(r$date_registered[1]))
  expect_true(is.na(r$registered_prospectively[1]))
  expect_equal(r$date_start[1], "2021-12-01")
  expect_match(r$title[1], "OutPatienT InductiON", fixed = TRUE)
  expect_match(r$documents[1], "Protocol", fixed = TRUE)
}, mock = "mock")

test_that("prereg_check reads the trial's CTIS registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The trial was registered in CTIS (EU CT 2023-507164-39-00).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registered_after_start, 0)
  expect_equal(mo$registration_info$id, "2023-507164-39-00")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration in CTIS was read", fixed = TRUE)
  expect_match(report, "moved from EudraCT 2020-000233-41", fixed = TRUE)
}, mock = "mock")
