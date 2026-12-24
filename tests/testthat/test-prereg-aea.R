test_that("aea_info", {
  expect_true(is.function(metacheck::aea_info))
  expect_no_error(helplist <- help(aea_info, metacheck))

  expect_error(aea_info(bad_arg))
  expect_error(aea_info(list(1)), "id must be")

  # nothing asked for, or no AEA id: no request
  local_mocked_bindings(.aea_fetch = function(id) stop("no request expected"), .package = "metacheck")
  r <- aea_info(character(0))
  expect_equal(nrow(r), 0)
  r <- aea_info("NCT01234567")
  expect_equal(r$error, "not an AEA RCT Registry number")
  expect_equal(metacheck:::.aea_key(c("AEARCTR-0001234", "aearctr-0001234", "AEARCTR-123")),
               c("AEARCTR-0001234", "AEARCTR-0001234", NA))
  expect_equal(metacheck:::.aea_date(c("July 26, 2016", "July 26, 2016,  2:47 PM EDT", "", NA)),
               c("2016-07-26", "2016-07-26", NA, NA))
})

test_that("aea_info reads a trial's page", {
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.prereg.wait = 0)
  r <- aea_info(c("AEARCTR-0001234", "AEARCTR-0000211", "AEARCTR-9999999"))
  expect_equal(r$error, c(NA, NA, "not found on the AEA RCT Registry"))
  expect_equal(r$url[1], "https://www.socialscienceregistry.org/trials/1234")
  expect_match(r$title[1], "^Behind the GATE Experiment")
  # registered years after the trial
  expect_equal(r$date_registered[1], "2016-07-26")
  expect_equal(r$date_start[1], "2003-09-01")
  expect_false(r$registered_prospectively[1])
  # and one registered before it started
  expect_true(r$registered_prospectively[2])
  expect_equal(r$days_registered_after_start[2], -196)
  expect_equal(r$sample_size[1:2], c(4197L, 3392L))
  # the answer as written: 3392 women and as many men (#889)
  expect_equal(r$sample_size_text[1], "4,197 individuals")
  expect_match(r$sample_size_text[2], "^3392 women and 3392 men at baseline")
  expect_equal(r$contact[1], "Dean Karlan, Northwestern University")
  expect_match(r$ethics_approval[2], "^MIT, Committee")
  expect_true(is.na(r$ethics_approval[1]))
  expect_equal(r$analysis_plan[1:2], c("none", "on request"))
  expect_true(all(is.na(r$statistical_tests)))
  expect_match(r$primary_outcomes[1], "business plan", fixed = TRUE)
}, mock = "mock")

test_that("prereg_check reads the study's AEA registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The experiment was registered in the AEA RCT Registry (AEARCTR-0001234).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registered_after_start, 1)
  expect_equal(mo$traffic_light, "yellow")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on the AEA RCT Registry was read", fixed = TRUE)
  expect_match(report, "4712 days after it started", fixed = TRUE)
  # the sample size as written (#889)
  expect_match(report, "4,197 individuals", fixed = TRUE)
}, mock = "mock")

test_that("a long sample size is shown from its start", {
  # a long cell is cut around the text of another cell of its row, here "public"
  ae <- data.frame(
    id = "AEARCTR-0001234", url = "https://www.socialscienceregistry.org/trials/1234",
    date_registered = "2016-07-26", date_start = "2016-09-01",
    registered_prospectively = TRUE, days_registered_after_start = -37L, sample_size = 1200L,
    sample_size_text = paste0("1,200 pupils. ", strrep("The power is 80%. ", 20), "All are in public schools."),
    primary_outcomes = "Test score", analysis_plan = "public")
  report <- paste(unlist(metacheck:::.prereg_aea_report(ae)), collapse = "\n")
  expect_match(report, "1,200 pupils", fixed = TRUE)
})

test_that("a registration given as a link to its page is read (#662)", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The experiment was registered: https://www.socialscienceregistry.org/trials/1234.")
  expect_equal(registration_ids(p)$read_via, "aea")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$registration_info$id, "AEARCTR-0001234")
  expect_equal(mo$summary_table$registered_after_start, 1)
}, mock = "mock")
