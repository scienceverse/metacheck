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
  expect_equal(r$error, "not a PROSPERO number")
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
  # the review team and the named contact, as PROSPERO makes them public
  expect_equal(f$path[f$field == "review_team"], "TemplateReviewTeam")
  expect_equal(f$path[f$field == "contact"], "TemplateNamedContact")
})

test_that("prospero_info reads every version in one request", {
  metacheck:::.prereg_session_clear()
  r <- prospero_info(c("CRD42016034040", "CRD 42016034040", "PROSPERO record 88609",
                       "CRD420251000000", "foo"))
  expect_equal(nrow(r), 5)
  expect_equal(r$id, c("CRD42016034040", "CRD42016034040", "CRD42018088609", "CRD420251000000", "foo"))
  expect_equal(r$error, c(NA, NA, NA, "not found on PROSPERO", "not a PROSPERO number"))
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

  # the named contact
  expect_match(r$contact[3], "@", fixed = TRUE)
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
  metacheck:::.prereg_session_clear()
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

  metacheck:::.prereg_session_clear()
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
  metacheck:::.prereg_session_clear()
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

test_that("the id is read from a citation with characters outside the basic plane", {
  # bold mathematical letters in an author's name (CRD420261338806): on
  # Windows the match was cut 3 characters too early without perl = TRUE
  name <- intToUtf8(c(0x1D403, 0x1D422, 0x1D427))
  cite <- paste0("<p><span>", name, "</span>. A review. PROSPERO 2026 CRD420261338806 Available from: ",
                 "<a href=\"https://www.crd.york.ac.uk/PROSPERO/view/CRD420261338806\">link</a></p>")
  body <- list(record = list(), json = list(list(blockcontent = list(list(
    TemplateSection = "TemplateProsperoFullCitation",
    PublishedHTML = list(list(VersionID = 1, MinorVersionID = 0, PublishedHTML = cite)))))))
  row <- metacheck:::.prospero_record_row(body, metacheck:::.prospero_fields())
  expect_equal(row$id, "CRD420261338806")
})

test_that("a record without a date of submission is registered on the day it was published", {
  # CRD42016047186: "The record has not been submitted", published 29 November 2016
  section <- function(key, html) list(TemplateSection = key, PublishedHTML = list(list(
    VersionID = 1, MinorVersionID = 0, PublishedHTML = html)))
  body <- list(record = list(), json = list(list(blockcontent = list(
    section("TemplateFirstSubmitted", "<p>The record has not been submitted</p>"),
    section("TemplateFirstPublished", "<p>29 November 2016</p>"),
    section("TemplateReviewTimeline", "<p>Start date: 01 September 2016. End date: 30 January 2017</p>")))))
  row <- metacheck:::.prospero_record_row(body, metacheck:::.prospero_fields())
  expect_equal(row$date_registered, "2016-11-29")
  expect_equal(row$date_first_posted, "2016-11-29")
  expect_equal(row$days_registered_after_start, 89)
})

test_that("a date of submission before PROSPERO opened is not used", {
  # CRD42018038040: "01 January 1900", published 22 May 2018
  section <- function(key, html) list(TemplateSection = key, PublishedHTML = list(list(
    VersionID = 1, MinorVersionID = 0, PublishedHTML = html)))
  body <- list(record = list(), json = list(list(blockcontent = list(
    section("TemplateFirstSubmitted", "01 January 1900"),
    section("TemplateFirstPublished", "<p>22 May 2018</p>"),
    section("TemplateReviewTimeline", "<p>Start date: 18 February 2018. End date: 30 January 2019</p>")))))
  row <- metacheck:::.prospero_record_row(body, metacheck:::.prospero_fields())
  expect_equal(row$date_registered, "2018-05-22")
  expect_equal(row$days_registered_after_start, 93)
})

test_that("a review is read from the online snapshot by its CRD number", {
  skip_if_not_installed("arrow")
  # the files are named by the start of the CRD number, the key is the record number
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "registries", "prospero"), recursive = TRUE)
  rows <- data.frame(id = c("CRD42018088609", "CRD42018088700"),
                     title = c("An online review", "Another online review"),
                     date_registered = c("2018-02-12", "2018-03-01"),
                     registry = "prospero", snapshot_date = "2026-12-21")
  arrow::write_parquet(rows, file.path(dir, "registries", "prospero", "CRD42018088.parquet"))
  manifest <- list(topic = "registries", registries = list(prospero = list(
    registry = "prospero", prefix_length = 11,
    files = list(list(path = "registries/prospero/CRD42018088.parquet", records = 2)))))
  jsonlite::write_json(manifest, file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  withr::local_options(metacheck.snapshot.dir = NULL, metacheck.snapshot.url = dir)
  metacheck:::.prereg_session_clear()
  asked <- character(0)
  local_mocked_bindings(.prospero_fetch = function(id, ...) { asked <<- c(asked, id); "not found on PROSPERO" },
                        .package = "metacheck")
  r <- prospero_info(c("crd 42018088609", "CRD42018088700", "CRD42018088999", "12345"))
  expect_equal(r$title[1:2], c("An online review", "Another online review"))
  expect_equal(r$date_registered[1], "2018-02-12")
  # only the review that is not in the file, and the record number alone, are asked for
  expect_equal(asked, c("CRD42018088999", "12345"))
  expect_equal(r$error, c(NA, NA, "not found on PROSPERO", "not found on PROSPERO"))
})
