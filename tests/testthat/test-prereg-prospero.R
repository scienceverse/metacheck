test_that("prospero_info", {
  expect_true(is.function(metacheck::prospero_info))
  expect_no_error(helplist <- help(prospero_info, metacheck))

  expect_error(prospero_info(bad_arg))
  expect_error(prospero_info(list(1)), "id must be")

  # nothing asked for, or no PROSPERO id: no request
  local_mocked_bindings(.prospero_fetch = function(id) stop("no request expected"), .package = "metacheck")
  r <- prospero_info(character(0))
  expect_equal(nrow(r), 0)
  expect_equal(names(r)[1:2], c("id", "url"))
  expect_equal(tail(names(r), 3), c("registered_prospectively", "days_registered_after_start", "error"))
  r <- prospero_info("NCT01234567")
  expect_equal(r$error, "not a PROSPERO id")
  expect_true(is.na(r$url))
})

test_that("PROSPERO helpers", {
  key <- metacheck:::.prospero_key
  expect_equal(key(c("CRD42018089581", "PROSPERO record 89581", "CRD420251000000", "89581", "foo")),
               c("89581", "89581", "1000000", "89581", NA))
  expect_equal(metacheck:::.prospero_date(c("12 February 2018", "02 May 2016", "1 dec 2020", "", NA)),
               c("2018-02-12", "2016-05-02", "2020-12-01", NA, NA))
  expect_equal(metacheck:::.prospero_text("<p>One &amp; two</p><ul><li>a</li><li>b</li></ul>"),
               "One & two\na\nb")
  expect_true(is.na(metacheck:::.prospero_text("<p> </p>")))
  stage <- paste0(
    '<table><tr class="preview-row"><td class="preview-caption">Pilot work</td>',
    '<td class="preview-border preview-green">&check;&nbsp;</td><td class="preview-green">&check;</td></tr>',
    '<tr class="preview-row"><td class="preview-caption">Formal searching/study identification</td>',
    '<td class="preview-border preview-green">&check;&nbsp;</td><td class="preview-blank"></td></tr>',
    '<tr class="preview-row"><td class="preview-caption">Data extraction or receipt of IP</td>',
    '<td class="preview-border preview-blank">&nbsp;</td><td class="preview-blank"></td></tr></table>')
  expect_equal(metacheck:::.prospero_stage(stage),
               "Pilot work completed; Formal searching/study identification started")
  expect_equal(metacheck:::.prospero_stage(gsub("preview-green", "preview-blank", stage)), "not started")
})

test_that("the PROSPERO rows of the fields table", {
  f <- metacheck:::.prereg_registry_fields("prospero")
  expect_true(all(c("title", "primary_outcomes", "statistical_tests", "date_registered",
                    "review_stage") %in% f$field))
  # the names and e-mail addresses of the review team are not read
  expect_true(is.na(f$path[f$field == "review_team"]))
})

test_that("prospero_info reads every version in one request", {
  rm(list = ls(metacheck:::.prospero_session), envir = metacheck:::.prospero_session)
  r <- prospero_info(c("CRD42016034040", "CRD 42016034040", "PROSPERO record 88609",
                       "CRD420251000000", "foo"))
  expect_equal(nrow(r), 5)
  expect_equal(r$id, c("CRD42016034040", "CRD42016034040", "CRD42018088609", "CRD420251000000", "foo"))
  expect_equal(r$error, c(NA, NA, NA, "not found on PROSPERO", "not a PROSPERO id"))
  expect_equal(r$url[1], "https://www.crd.york.ac.uk/PROSPERO/view/CRD42016034040")
  expect_match(r$title[1], "^Gabapentinoids")
  # three versions; what was registered first differs from the current version
  expect_equal(r$versions[1], 3)
  expect_equal(r$version_current[1], "1.2")
  expect_match(r$primary_outcomes_registered[1], "^Pain Relief")
  expect_match(r$primary_outcomes[1], "^Pain relief and safety")
  expect_match(r$changed_since_registration[1], "primary_outcomes", fixed = TRUE)
  expect_equal(r$review_stage_at_registration[1],
               "Pilot work started; Formal searching/study identification started")
  expect_false(r$data_extraction_started_at_registration[1])
  # first submitted (9 December 2018) after it was published (4 February
  # 2016): the earlier date
  expect_equal(r$date_registered[1], "2016-02-04")
  expect_equal(r$date_start[1], "2015-12-01")
  # registered after the start date, but before data extraction started,
  # as PROSPERO asks
  expect_equal(r$days_registered_after_start[1], 65)
  expect_true(r$registered_prospectively[1])

  # a record with one version
  expect_equal(r$versions[3], 1)
  expect_true(is.na(r$changed_since_registration[3]))
  expect_true(r$data_extraction_started_at_registration[3])
  expect_false(r$registered_prospectively[3])

  # read again from the session, without a request
  local_mocked_bindings(.prospero_fetch = function(id) stop("no request expected"), .package = "metacheck")
  expect_equal(prospero_info("CRD42016034040")$title, r$title[1])
}, mock = "mock")

test_that("prospero_info by record number, with a table and the cache", {
  rm(list = ls(metacheck:::.prospero_session), envir = metacheck:::.prospero_session)
  dir <- withr::local_tempdir()
  withr::local_options(metacheck.repo_info_cache.dir = dir)
  p <- test_paper(c("The review protocol is at https://www.crd.york.ac.uk/PROSPERO/display_record.php?RecordID=88609.",
                    "The trial was registered as NCT01234567."))
  regs <- registration_ids(p)
  r <- prospero_info(regs, cache = TRUE)
  expect_equal(nrow(r), 1)
  expect_true(all(c("paper_id", "role", "title") %in% names(r)))
  expect_equal(r$url, "https://www.crd.york.ac.uk/PROSPERO/view/CRD42018088609")
  expect_true(file.exists(metacheck:::.repo_info_cache_path("prospero", "88609")))

  rm(list = ls(metacheck:::.prospero_session), envir = metacheck:::.prospero_session)
  local_mocked_bindings(.prospero_fetch = function(id) stop("no request expected"), .package = "metacheck")
  expect_equal(prospero_info("CRD42018088609", cache = TRUE)$title, r$title)
}, mock = "mock")

test_that("a PROSPERO record link and its CRD number are one registration", {
  p <- test_paper(c("The review was registered in PROSPERO (CRD42016034040).",
                    "See https://www.crd.york.ac.uk/PROSPERO/display_record.php?RecordID=34040 for the protocol."))
  r <- registration_ids(p)
  expect_equal(r$id, "CRD42016034040")
})

test_that("prereg_check reads the review's PROSPERO registration", {
  rm(list = ls(metacheck:::.prospero_session), envir = metacheck:::.prospero_session)
  p <- test_paper(c("The review was registered in PROSPERO (CRD42016034040).",
                    "See https://www.crd.york.ac.uk/PROSPERO/display_record.php?RecordID=34040 for the protocol."))
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  # data extraction had not started when it was registered
  expect_equal(mo$summary_table$registered_after_start, 0)
  expect_equal(mo$traffic_light, "info")
  expect_equal(mo$registration_info$id, "CRD42016034040")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on PROSPERO was read", fixed = TRUE)
  expect_match(report, "the main outcomes were changed after registration", fixed = TRUE)
  expect_match(report, "65 days after it started", fixed = TRUE)
}, mock = "mock")
