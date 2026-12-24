test_that("euctr_info", {
  expect_true(is.function(metacheck::euctr_info))
  expect_no_error(helplist <- help(euctr_info, metacheck))

  expect_error(euctr_info(bad_arg))
  expect_error(euctr_info(list(1)), "id must be")

  # nothing asked for, or no EudraCT number: no request
  local_mocked_bindings(.euctr_fetch = function(keys) stop("no request expected"), .package = "metacheck")
  r <- euctr_info(character(0))
  expect_equal(nrow(r), 0)
  r <- euctr_info("NCT01234567")
  expect_equal(r$error, "not a EU Clinical Trials Register number")
  expect_equal(metacheck:::.euctr_key(c("2015-001314-10", " 2015-001314-10", "2015-00131-10", "2023-507164-39-00")),
               c("2015-001314-10", "2015-001314-10", NA, NA))
})

test_that("the protocols of a full text download", {
  txt <- paste(
    "This file contains full details.", "", "Summary", "EudraCT Number: 2015-001314-10",
    "Date on which this record was first entered in the EudraCT database: 2016-10-10", "",
    "A. Protocol Information", "A.1 Member State Concerned: Portugal - INFARMED",
    "E.5 End points", "E.5.1 Primary end point(s): 1- Change in NC", "2- Change in NPS",
    "E.5.1.1 Timepoint(s) of evaluation of this end point: Week 24", "F.4.1 In the member state: 18",
    "", "Summary", "EudraCT Number: 2015-001314-10",
    "Date on which this record was first entered in the EudraCT database: 2016-09-14",
    "A.1 Member State Concerned: Sweden - MPA", "E.5.1 Primary end point(s): 1- Change in NC",
    "F.4.2.2 In the whole clinical trial: 720", "N. Date of Competent Authority Decision: 2016-11-03",
    sep = "\n")
  p <- metacheck:::.euctr_parse(txt)
  expect_equal(length(p), 2)
  # a value over more lines; a heading is not an item
  expect_equal(p[[1]][["E.5.1 Primary end point(s)"]], "1- Change in NC\n2- Change in NPS")
  expect_false("E.5 End points" %in% names(p[[1]]))
  r <- metacheck:::.euctr_record_row(p, metacheck:::.prereg_registry_fields("euctr"))
  # the protocol entered first (Sweden), the earliest date
  expect_equal(r$date_registered, "2016-09-14")
  expect_equal(r$primary_outcomes, "1- Change in NC")
  expect_equal(r$sample_size, 720L)
  # an item the first protocol lacks, from another one
  expect_equal(r$primary_outcomes_time_frame, "Week 24")
  expect_equal(r$date_authorised, "2016-11-03")
  expect_equal(r$member_states, "Portugal - INFARMED; Sweden - MPA")
  expect_true(is.na(r$registered_prospectively))
  expect_equal(metacheck:::.euctr_parse("nothing"), list())
})

test_that("euctr_info reads several trials in one request", {
  metacheck:::.prereg_session_clear()
  n <- 0
  fetch <- metacheck:::.euctr_fetch
  local_mocked_bindings(.euctr_fetch = function(keys) { n <<- n + 1; fetch(keys) }, .package = "metacheck")
  r <- euctr_info(c("2015-001314-10", "2012-002776-14", "2099-999999-99", "foo"))
  expect_equal(n, 1)
  expect_equal(r$error, c(NA, NA, "not found on EU Clinical Trials Register", "not a EU Clinical Trials Register number"))
  expect_equal(r$url[1], "https://www.clinicaltrialsregister.eu/ctr-search/search?query=eudract_number:2015-001314-10")
  expect_match(r$title[1], "Dupilumab", fixed = TRUE)
  expect_equal(r$date_registered[1:2], c("2016-09-14", "2012-11-06"))
  expect_equal(r$date_authorised[1:2], c("2016-11-03", "2013-03-15"))
  expect_equal(r$sample_size[1:2], c(720L, 400L))
  expect_equal(r$phases[1:2], c("Phase III", "Phase IV"))
  expect_equal(r$protocols[1:2], c(4L, 3L))
  expect_equal(r$acronym[1], "SINUS-52")
  expect_match(r$contact[1], "@", fixed = TRUE)
  expect_true(all(is.na(r$registered_prospectively)))
}, mock = "mock")

test_that("a trial on a page that does not come is not called not found", {
  metacheck:::.prereg_session_clear()
  # a first page of 20 protocols, all of one trial; the second page fails
  protocol <- "Summary\nEudraCT Number: 2015-001314-10\nA.1 Member State Concerned: Portugal - INFARMED"
  local_mocked_bindings(
    .prereg_get = function(url, name, ...) {
      if (grepl("&page=2", url, fixed = TRUE)) return(paste(name, "answered with status 503"))
      httr2::response(body = charToRaw(paste(rep(protocol, 20), collapse = "\n")))
    }, .package = "metacheck")
  r <- euctr_info(c("2015-001314-10", "2012-002776-14"))
  expect_equal(r$error, c(NA, "the EU Clinical Trials Register answered with status 503"))
  expect_equal(r$protocols[1], 20L)
})

test_that("prereg_check reads the trial's EudraCT registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The trial was registered in the EU Clinical Trials Register (EudraCT 2015-001314-10).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registered_after_start, 0)
  expect_equal(mo$registration_info$id, "2015-001314-10")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on the EU Clinical Trials Register was read", fixed = TRUE)
}, mock = "mock")
