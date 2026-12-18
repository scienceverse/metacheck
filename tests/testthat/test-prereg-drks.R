test_that("drks_info", {
  expect_true(is.function(metacheck::drks_info))
  expect_no_error(helplist <- help(drks_info, metacheck))

  expect_error(drks_info(bad_arg))
  expect_error(drks_info(list(1)), "id must be")

  # nothing asked for, or no DRKS id: no request
  local_mocked_bindings(.drks_fetch = function(id) stop("no request expected"), .package = "metacheck")
  r <- drks_info(character(0))
  expect_equal(nrow(r), 0)
  expect_equal(names(r)[1:2], c("id", "url"))
  r <- drks_info("NCT01234567")
  expect_equal(r$error, "not a DRKS number")
  expect_equal(metacheck:::.drks_key(c("DRKS00023505", "drks 00023505", "DRKS0002350", "foo")),
               c("DRKS00023505", "DRKS00023505", NA, NA))
})

test_that("the DRKS rows of the fields table", {
  f <- metacheck:::.prereg_registry_fields("drks")
  expect_true(all(c("title", "primary_outcomes", "date_registered", "date_start",
                    "sample_size", "registration_type", "contact") %in% f$field))
  expect_match(f$path[f$field == "primary_outcomes"], "Primary outcome:", fixed = TRUE)
})

test_that("an empty item of an HTML page is left out", {
  doc <- xml2::read_html("<dl><dt>A:</dt><dd>No Entry</dd><dt>B:</dt><dd> 12 </dd></dl>")
  expect_equal(metacheck:::.prereg_html_value(doc, "//dt[.='A:']/following-sibling::dd[1]"), character(0))
  expect_equal(metacheck:::.prereg_html_value(doc, "//dt[.='B:']/following-sibling::dd[1]"), "12")
  expect_equal(metacheck:::.prereg_html_value(NULL, "//dd"), character(0))
})

test_that("drks_info reads a trial's page", {
  metacheck:::.prereg_session_clear()
  # no waiting between the mocked requests
  withr::local_options(metacheck.prereg.wait = 0)
  r <- drks_info(c("DRKS00023505", "DRKS 00023505", "DRKS00000000", "foo"))
  expect_equal(r$id, c("DRKS00023505", "DRKS00023505", "DRKS00000000", "foo"))
  expect_equal(r$error, c(NA, NA, "not found on DRKS", "not a DRKS number"))
  expect_equal(r$url[1], "https://drks.de/search/en/trial/DRKS00023505")
  expect_match(r$title[1], "^Randomized controlled trial to test the")
  expect_equal(r$date_registered[1], "2020-11-03")
  expect_equal(r$date_start[1], "2021-03-01")
  expect_equal(r$date_start_type[1], "actual")
  expect_equal(r$registration_type[1], "Prospective")
  expect_true(r$registered_prospectively[1])
  expect_equal(r$days_registered_after_start[1], -118)
  expect_equal(r$sample_size[1], 532L)
  expect_equal(r$status[1], "Recruiting complete, study complete")
  expect_match(r$primary_outcomes[1], "Hopkins Symptom Checklist", fixed = TRUE)
  expect_equal(r$conditions[1], "psychological distress\nfunctional impairment")
  expect_match(r$contact[1], "Sebastian Burchert, Schwendenerstr. 27", fixed = TRUE)
  expect_true(is.na(r$documents[1]))

  local_mocked_bindings(.drks_fetch = function(id) stop("no request expected"), .package = "metacheck")
  expect_equal(drks_info("DRKS00023505")$title, r$title[1])
}, mock = "mock")

test_that("prereg_check reads the trial's DRKS registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The trial was registered in the German Clinical Trials Register (DRKS00023505).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registered_after_start, 0)
  expect_equal(mo$traffic_light, "info")
  expect_equal(mo$registration_info$id, "DRKS00023505")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on DRKS was read", fixed = TRUE)
  expect_match(report, "before it started", fixed = TRUE)
}, mock = "mock")
