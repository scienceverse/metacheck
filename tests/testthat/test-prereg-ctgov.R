test_that("ctgov_info", {
  expect_true(is.function(metacheck::ctgov_info))
  expect_no_error(helplist <- help(ctgov_info, metacheck))

  expect_error(ctgov_info(bad_arg))
  expect_error(ctgov_info(list(1)), "id must be")

  # nothing asked for: the columns, no rows, and no request
  local_mocked_bindings(.ctgov_fetch = function(ids) stop("no request expected"), .package = "metacheck")
  r <- ctgov_info(character(0))
  expect_equal(nrow(r), 0)
  expect_equal(names(r)[1:2], c("id", "url"))
  expect_equal(tail(names(r), 3), c("registered_prospectively", "days_registered_after_start", "error"))

  # not an NCT number: not asked for
  r <- ctgov_info("ISRCTN12345678")
  expect_equal(r$error, "not a ClinicalTrials.gov number")
  expect_true(is.na(r$url))
})

test_that("the fields table", {
  f <- metacheck:::.prereg_registry_fields()
  expect_equal(names(f), c("registry", "format", "path", "label", "field", "type", "notes"))
  expect_false(anyDuplicated(paste(f$registry, f$format, f$field)) > 0)
  expect_true(all(f$type %in% c("character", "integer", "logical")))
  reg <- metacheck:::.prereg_registries()
  expect_true(all(f$registry %in% c(reg$registry, reg$read_via)))
  ct <- metacheck:::.prereg_registry_fields("ctgov")
  expect_true(all(c("id", "date_registered", "date_start", "sample_size",
                    "primary_outcomes", "ethics_approval") %in% ct$field))
  # an item ClinicalTrials.gov does not make public has no path
  expect_true(is.na(ct$path[ct$field == "ethics_approval"]))
})

test_that("reading a record by the fields table", {
  rec <- list(protocolSection = list(
    identificationModule = list(nctId = "NCT01234567", briefTitle = "A trial"),
    statusModule = list(studyFirstSubmitDate = "2020-01-05",
                        startDateStruct = list(date = "2020-02", type = "ACTUAL")),
    designModule = list(enrollmentInfo = list(count = 120, type = "ESTIMATED")),
    outcomesModule = list(primaryOutcomes = list(
      list(measure = "Pain", timeFrame = "12 weeks"),
      list(measure = "Function", timeFrame = "")))
  ), hasResults = FALSE)
  expect_equal(metacheck:::.json_path(rec, "protocolSection.identificationModule.nctId"), "NCT01234567")
  expect_equal(metacheck:::.json_path(rec, "protocolSection.outcomesModule.primaryOutcomes[].measure"),
               c("Pain", "Function"))
  expect_equal(metacheck:::.json_path(rec, "protocolSection.nothing.here"), NULL)

  row <- metacheck:::.prereg_record_row(rec, metacheck:::.prereg_registry_fields("ctgov"))
  expect_equal(nrow(row), 1)
  expect_equal(row$title, "A trial")
  expect_identical(row$sample_size, 120L)
  expect_equal(row$sample_size_type, "ESTIMATED")
  expect_equal(row$primary_outcomes, "Pain\nFunction")
  # an empty value gives no line
  expect_equal(row$primary_outcomes_time_frame, "12 weeks")
  expect_identical(row$has_results, FALSE)
  expect_true(is.na(row$official_title))
  # items without a path are not columns
  expect_false("ethics_approval" %in% names(row))
})

test_that("registered before the study started", {
  pro <- metacheck:::.ctgov_prospective
  expect_equal(pro("2020-01-05", "2020-02-01"), TRUE)
  expect_equal(pro("2020-02-01", "2020-02-01"), TRUE)
  expect_equal(pro("2020-03-05", "2020-02-01"), FALSE)
  # a start date that is a month only
  expect_equal(pro("2020-01-05", "2020-02"), TRUE)
  expect_equal(pro("2020-03-01", "2020-02"), FALSE)
  expect_equal(pro("2020-02-20", "2020-02"), NA)
  expect_equal(pro("2020-02-20", NA), NA)
  expect_equal(pro(c("2020-01-05", "2020-03-05"), c("2020-02", "2020-02-01")), c(TRUE, FALSE))
})

test_that("ctgov_info reads records in one request", {
  metacheck:::.prereg_session_clear()
  r <- ctgov_info(c("NCT04582994", "nct 00000102", "NCT99999999", "foo", "NCT04582994"))
  expect_equal(nrow(r), 5)
  expect_equal(r$id, c("NCT04582994", "NCT00000102", "NCT99999999", "foo", "NCT04582994"))
  expect_equal(r$error, c(NA, NA, "not found on ClinicalTrials.gov", "not a ClinicalTrials.gov number", NA))
  expect_equal(r$url[1], "https://clinicaltrials.gov/study/NCT04582994")
  expect_equal(r$title[1], "The Role of Beta Oscillation in Mental Time Travel")
  expect_equal(r$date_registered[1], "2020-10-04")
  expect_equal(r$date_start[1], "2019-02-01")
  expect_identical(r$sample_size[1], 30L)
  expect_false(r$registered_prospectively[1])
  expect_equal(r$days_registered_after_start[1], 611)
  # an old record without a start date
  expect_true(is.na(r$registered_prospectively[2]))
  expect_equal(r$date_registered[2], "1999-11-03")

  # read again from the session, without a request
  local_mocked_bindings(.ctgov_fetch = function(ids) stop("no request expected"), .package = "metacheck")
  expect_equal(ctgov_info("NCT04582994")$title, r$title[1])
}, mock = "mock")

test_that("ctgov_info with a table and the cache", {
  metacheck:::.prereg_session_clear()
  dir <- withr::local_tempdir()
  withr::local_options(metacheck.repo_info_cache.dir = dir)
  p <- test_paper(c("This trial was registered at ClinicalTrials.gov (NCT03052504).",
                    "It is also registered as ISRCTN12345678."))
  regs <- registration_ids(p)
  r <- ctgov_info(regs, cache = TRUE)
  # the rows of other registries are left out, the table's columns kept
  expect_equal(nrow(r), 1)
  expect_true(all(c("paper_id", "role", "title", "registered_prospectively") %in% names(r)))
  expect_equal(r$id, "NCT03052504")
  expect_false(r$registered_prospectively)
  expect_true(file.exists(metacheck:::.repo_info_cache_path("ctgov", "NCT03052504")))

  # a new session reads it from the cache, without a request
  metacheck:::.prereg_session_clear()
  local_mocked_bindings(.ctgov_fetch = function(ids) stop("no request expected"), .package = "metacheck")
  expect_equal(ctgov_info("NCT03052504", cache = TRUE)$title, r$title)
}, mock = "mock")

test_that("ClinicalTrials.gov cannot be reached", {
  metacheck:::.prereg_session_clear()
  local_mocked_bindings(.ctgov_fetch = function(ids) "ClinicalTrials.gov could not be reached: timeout",
                        .package = "metacheck")
  r <- ctgov_info(c("NCT01234567", "NCT07654321"))
  expect_equal(r$error, rep("ClinicalTrials.gov could not be reached: timeout", 2))
})

test_that("a request that fails gives its reason in one line", {
  # httr2's message, without a connection
  local_mocked_bindings(req_perform = function(req, ...) stop(paste0(
    "Failed to perform HTTP request.\nCaused by error in `curl::curl_fetch_memory()`:\n",
    "! Could not resolve hostname [www.isrctn.com]:\nCould not resolve host: www.isrctn.com")), .package = "httr2")
  why <- "could not be reached: Could not resolve host: www.isrctn.com"
  expect_equal(metacheck:::.prereg_get("https://www.isrctn.com", "ISRCTN"), paste("ISRCTN", why))
  expect_equal(metacheck:::.ctgov_fetch("NCT01234567"), paste("ClinicalTrials.gov", why))
})

test_that("prereg_check reads the study's ClinicalTrials.gov registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper(c("This trial was registered at ClinicalTrials.gov (NCT03052504).",
                    "Earlier work (NCT00000102) found effects.",
                    "It is also registered as ISRCTN12345678."))
  mo <- module_run(p, "prereg_check")
  # registered after it started
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$registered_after_start, 1)
  expect_match(mo$summary_text, "1 was registered after the study started.", fixed = TRUE)
  expect_equal(mo$registration_info$id, "NCT03052504")
  expect_equal(mo$registration_info$paper_id, mo$summary_table$paper_id)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on ClinicalTrials.gov was read", fixed = TRUE)
  expect_match(report, "162 days after it started", fixed = TRUE)
  # the ISRCTN registration is named as not read; the mentioned trial is not read
  expect_match(report, "The following registration could not be read, for the reason given", fixed = TRUE)
  expect_match(report, "ISRCTN could not be reached", fixed = TRUE)
  expect_false(grepl("Congenital Adrenal", report))
}, mock = "mock")

test_that("a snapshot of the registry is read instead of asking", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "ctgov"))
  fields <- metacheck:::.prereg_registry_fields("ctgov")
  snap <- metacheck:::.prereg_timing(metacheck:::.prereg_record_row(list(protocolSection = list(
    identificationModule = list(nctId = "NCT99999901", briefTitle = "A snapshot trial"),
    statusModule = list(studyFirstSubmitDate = "2020-01-05",
                        startDateStruct = list(date = "2020-02-01", type = "ACTUAL")))), fields))
  snap$url <- "https://clinicaltrials.gov/study/NCT99999901"
  snap$snapshot_date <- "2026-12-17"
  saveRDS(snap, file.path(dir, "ctgov", "ctgov.rds"))
  withr::local_options(metacheck.snapshot.dir = dir)
  rm(list = ls(metacheck:::.prereg_session), envir = metacheck:::.prereg_session)

  asked <- character(0)
  local_mocked_bindings(.ctgov_fetch = function(ids) { asked <<- c(asked, ids); list() }, .package = "metacheck")
  r <- ctgov_info(c("NCT99999901", "NCT99999902"))
  # only the number that is not in the snapshot is asked for
  expect_equal(asked, "NCT99999902")
  expect_equal(r$title[1], "A snapshot trial")
  expect_true(r$registered_prospectively[1])
  expect_true(is.na(r$error[1]))
  expect_equal(r$error[2], "not found on ClinicalTrials.gov")
  expect_false("snapshot_date" %in% names(r))
  expect_equal(r$url[1], "https://clinicaltrials.gov/study/NCT99999901")

  # no snapshot there: nothing changes
  withr::local_options(metacheck.snapshot.dir = withr::local_tempdir())
  expect_null(metacheck:::.prereg_snapshot("ctgov", identity))
})

# A folder laid out as the online snapshots (registries/manifest.json and
# registries/ctgov/<prefix>.parquet) with two made-up studies
ctgov_online_snapshot <- function(dir) {
  dir.create(file.path(dir, "registries", "ctgov"), recursive = TRUE)
  rows <- data.frame(id = c("NCT99999901", "NCT99999903"),
                     title = c("An online trial", "Another online trial"),
                     date_registered = c("2020-01-05", "2021-03-01"),
                     date_start = c("2020-02-01", "2021-01-01"),
                     registered_prospectively = c(TRUE, FALSE),
                     registry = "ctgov", snapshot_date = "2026-12-17")
  arrow::write_parquet(rows, file.path(dir, "registries", "ctgov", "NCT9999.parquet"))
  manifest <- list(topic = "registries", registries = list(ctgov = list(
    registry = "ctgov", prefix_length = 7,
    files = list(list(path = "registries/ctgov/NCT9999.parquet", records = 2)))))
  jsonlite::write_json(manifest, file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  dir
}

test_that("the online snapshot is read before asking ClinicalTrials.gov", {
  skip_if_not_installed("arrow")
  withr::local_options(metacheck.snapshot.dir = NULL,
                       metacheck.snapshot.url = ctgov_online_snapshot(withr::local_tempdir()))
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())

  asked <- character(0)
  read <- character(0)
  file <- metacheck:::.prereg_snapshot_file
  local_mocked_bindings(
    .ctgov_fetch = function(ids) { asked <<- c(asked, ids); list() },
    .prereg_snapshot_file = function(base, rel, ...) { read <<- c(read, rel); file(base, rel, ...) },
    .package = "metacheck")
  r <- ctgov_info(c("NCT99999901", "NCT99999902", "nct 99999903", "NCT01234567"))
  # only numbers not in the snapshot are asked for
  expect_equal(asked, c("NCT99999902", "NCT01234567"))
  expect_equal(r$title[c(1, 3)], c("An online trial", "Another online trial"))
  expect_equal(r$id[3], "NCT99999903")
  expect_equal(r$registered_prospectively[c(1, 3)], c(TRUE, FALSE))
  expect_true(all(is.na(r$error[c(1, 3)])))
  expect_equal(r$error[2], "not found on ClinicalTrials.gov")
  expect_equal(r$url[1], "https://clinicaltrials.gov/study/NCT99999901")
  # only the reader's columns
  expect_false(any(c("registry", "snapshot_date", "key") %in% names(r)))
  # the manifest and one file: NCT0123 has no file, so it is not asked for
  expect_equal(read, c("registries/manifest.json", "registries/ctgov/NCT9999.parquet"))

  # a new number of the same file: read from the file read before
  read <- character(0)
  asked <- character(0)
  e <- metacheck:::.prereg_session_env("ctgov")
  rm(list = ls(e), envir = e)
  r <- ctgov_info("NCT99999901")
  expect_equal(r$title, "An online trial")
  expect_length(read, 0)
  expect_length(asked, 0)
  # columns the file does not have (such as a contact, which the snapshots never hold) are empty
  expect_true("sponsor" %in% names(r))
  expect_true(is.na(r$sponsor))
})

test_that("a study that changed after the registry's files were written is read from the file of changes", {
  skip_if_not_installed("arrow")
  dir <- ctgov_online_snapshot(withr::local_tempdir())
  day <- file.path(dir, "registries", "ctgov", "changes", "2026-12-27")
  dir.create(day, recursive = TRUE)
  arrow::write_parquet(data.frame(id = c("NCT07000001", "NCT99999903"),
                                  title = c("A new trial", "Another online trial, changed"),
                                  registry = "ctgov", snapshot_date = "2026-12-27"),
                       file.path(day, "NCT0.parquet"))
  arrow::write_parquet(data.frame(id = c("NCT07000001", "NCT99999903"),
                                  path = "registries/ctgov/changes/2026-12-27/NCT0.parquet"),
                       file.path(dir, "registries", "ctgov", "changes", "index.parquet"))
  m <- jsonlite::read_json(file.path(dir, "registries", "manifest.json"))
  m$registries$ctgov$changes <- list(
    records = 2, index = list(path = "registries/ctgov/changes/index.parquet"),
    days = list(list(date = "2026-12-27", prefix_length = 4,
                     files = list(list(path = "registries/ctgov/changes/2026-12-27/NCT0.parquet")))))
  jsonlite::write_json(m, file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  withr::local_options(metacheck.snapshot.dir = NULL, metacheck.snapshot.url = dir)
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())

  asked <- character(0)
  read <- character(0)
  file <- metacheck:::.prereg_snapshot_file
  local_mocked_bindings(
    .ctgov_fetch = function(ids) { asked <<- c(asked, ids); list() },
    .prereg_snapshot_file = function(base, rel, ...) { read <<- c(read, rel); file(base, rel, ...) },
    .package = "metacheck")
  r <- ctgov_info(c("NCT99999901", "NCT99999903", "NCT07000001"))
  expect_equal(r$title, c("An online trial", "Another online trial, changed", "A new trial"))
  expect_length(asked, 0)
  expect_setequal(read, c("registries/manifest.json", "registries/ctgov/changes/index.parquet",
                          "registries/ctgov/changes/2026-12-27/NCT0.parquet",
                          "registries/ctgov/NCT9999.parquet"))

  # a file of changes that cannot be read: the record in the registry's file
  unlink(file.path(day, "NCT0.parquet"))
  metacheck:::.prereg_session_clear()
  r <- ctgov_info(c("NCT99999903", "NCT07000001"))
  expect_equal(r$title[1], "Another online trial")
  expect_equal(asked, "NCT07000001")

  # without changes in the manifest the registry's files alone are read
  m$registries$ctgov$changes <- NULL
  jsonlite::write_json(m, file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  metacheck:::.prereg_session_clear()
  read <- character(0)
  r <- ctgov_info("NCT99999903")
  expect_equal(r$title, "Another online trial")
  expect_equal(read, c("registries/manifest.json", "registries/ctgov/NCT9999.parquet"))
})

test_that("without the online snapshot, ClinicalTrials.gov is asked", {
  skip_if_not_installed("arrow")
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())
  asked <- character(0)
  read <- 0
  local_mocked_bindings(
    .ctgov_fetch = function(ids) { asked <<- c(asked, ids); list() },
    .prereg_get = function(url, name, ...) { read <<- read + 1; "the snapshot could not be reached: timeout" },
    .package = "metacheck")
  withr::local_options(metacheck.snapshot.dir = NULL)

  # turned off: nothing is read
  for (off in list(FALSE, "")) {
    withr::local_options(metacheck.snapshot.url = off)
    ctgov_info("NCT99999901")
    expect_equal(read, 0)
  }

  # not reached: asked from the registry, and the snapshot is not tried again
  withr::local_options(metacheck.snapshot.url = "https://snapshots.example.org/data/")
  metacheck:::.prereg_session_clear()
  asked <- character(0)
  r <- ctgov_info("NCT99999901")
  expect_equal(asked, "NCT99999901")
  expect_equal(read, 1)
  ctgov_info("NCT99999904")
  expect_equal(read, 1)

  # an empty folder, or a manifest without the registry
  dir <- withr::local_tempdir()
  withr::local_options(metacheck.snapshot.url = dir)
  expect_equal(metacheck:::.prereg_snapshot_online("ctgov", "NCT99999901", identity, "id"), list())
  dir.create(file.path(dir, "registries"))
  writeLines('{"registries": {"prospero": {"prefix_length": 3, "files": []}}}',
             file.path(dir, "registries", "manifest.json"))
  metacheck:::.prereg_session_clear()
  expect_equal(metacheck:::.prereg_snapshot_online("ctgov", "NCT99999901", identity, "id"), list())
})

test_that("the online snapshot's address and file names", {
  skip_if_not_installed("arrow")
  urls <- character(0)
  local_mocked_bindings(
    .prereg_get = function(url, name, ...) { urls <<- c(urls, url); "not found on the snapshot" },
    .package = "metacheck")
  expect_null(metacheck:::.prereg_snapshot_file("https://example.org/data", "registries/manifest.json"))
  expect_equal(urls, "https://example.org/data/registries/manifest.json")
  # the default address is the data branch of scienceverse/snapshots
  expect_match(metacheck:::.prereg_snapshot_url, "scienceverse/snapshots/data$")
  # characters other than letters, digits and '-' are '_' in a file name
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "registries", "x"), recursive = TRUE)
  arrow::write_parquet(data.frame(id = "AB/12-3", title = "slash"),
                       file.path(dir, "registries", "x", "AB_1.parquet"))
  jsonlite::write_json(list(registries = list(x = list(prefix_length = 4,
    files = list(list(path = "registries/x/AB_1.parquet"))))),
    file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  withr::local_options(metacheck.snapshot.url = dir)
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())
  got <- metacheck:::.prereg_snapshot_online("x", "AB/12-3", identity, c("id", "title"))
  expect_equal(got[["AB/12-3"]]$title, "slash")
})

test_that("the online snapshots are read at the EOSC first, then on GitHub", {
  withr::local_options(metacheck.snapshot.url = NULL)
  expect_equal(metacheck:::.db_snapshot_bases(),
               c("https://s3.eu-1.iaas.open-science-cloud.ec.europa.eu/metacheck",
                 "https://raw.githubusercontent.com/scienceverse/snapshots/data"))
  # the databases look in the same order before their own sources
  for (sources in list(metacheck:::.FLoRA_sources(), metacheck:::.rw_sources(),
                       metacheck:::.journal_sources(), metacheck:::.pps_sources())) {
    expect_equal(vapply(sources[1:2], \(s) s$kind, ""), c("snapshot", "snapshot"))
    expect_equal(vapply(sources[1:2], \(s) s$url, ""), metacheck:::.db_snapshot_bases())
  }
  # addresses that are set are used instead, in their order
  withr::local_options(metacheck.snapshot.url = c("https://a.example.org/data/", "/some/folder"))
  expect_equal(metacheck:::.db_snapshot_bases(), c("https://a.example.org/data", "/some/folder"))
  for (off in list(FALSE, "", NA_character_, character(0))) {
    withr::local_options(metacheck.snapshot.url = off)
    expect_equal(metacheck:::.db_snapshot_bases(), character(0))
  }
})

test_that("a registry's file is read from the next address when the first fails", {
  skip_if_not_installed("arrow")
  withr::local_options(metacheck.snapshot.dir = NULL)
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())
  good <- ctgov_online_snapshot(withr::local_tempdir())
  e <- metacheck:::.prereg_session_env("snapshots_online")

  # the first address cannot be reached: the manifest and the files come from the second
  urls <- character(0)
  seen_quick <- logical(0)
  local_mocked_bindings(
    .prereg_get = function(url, name, ..., quick = FALSE) {
      urls <<- c(urls, url)
      seen_quick <<- c(seen_quick, quick)
      "the snapshot could not be reached: timeout"
    },
    .package = "metacheck")
  withr::local_options(metacheck.snapshot.url = c("https://down.example.org/data", good))
  got <- metacheck:::.prereg_snapshot_online("ctgov", "NCT99999901", identity, c("id", "title"))
  expect_equal(got[["NCT99999901"]]$title, "An online trial")
  # one quick look at the address that is down, and not again
  expect_equal(urls, "https://down.example.org/data/registries/manifest.json")
  expect_true(seen_quick)
  expect_equal(e$base, good)
  metacheck:::.prereg_snapshot_online("ctgov", "NCT99999903", identity, c("id", "title"))
  expect_length(urls, 1)

  # the first address has the manifest but not a file: the file is read from
  # the second, which is used first from then on
  partial <- withr::local_tempdir()
  dir.create(file.path(partial, "registries"))
  file.copy(file.path(good, "registries", "manifest.json"), file.path(partial, "registries"))
  withr::local_options(metacheck.snapshot.url = c(partial, good))
  got <- metacheck:::.prereg_snapshot_online("ctgov", "NCT99999903", identity, c("id", "title"))
  expect_equal(got[["NCT99999903"]]$title, "Another online trial")
  expect_equal(e$base, good)
  expect_equal(e$others, partial)

  # no address has it: nothing is found, and the registry would be asked
  withr::local_options(metacheck.snapshot.url = c(partial, withr::local_tempdir()))
  expect_equal(metacheck:::.prereg_snapshot_online("ctgov", "NCT99999901", identity, "id"), list())
})

test_that("a local snapshot in Parquet is read in part", {
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "ctgov"))
  fields <- metacheck:::.prereg_registry_fields("ctgov")
  study <- function(id, title) {
    x <- metacheck:::.prereg_timing(metacheck:::.prereg_record_row(list(protocolSection = list(
      identificationModule = list(nctId = id, briefTitle = title),
      statusModule = list(studyFirstSubmitDate = "2020-01-05",
                          startDateStruct = list(date = "2020-02-01", type = "ACTUAL")))), fields))
    x$url <- paste0("https://clinicaltrials.gov/study/", id)
    x$snapshot_date <- "2026-12-17"
    x
  }
  snap <- rbind(study("NCT99999901", "A snapshot trial"), study("NCT99999904", "Another"),
                study("NCT99999905", "A third"))
  saveRDS(snap, file.path(dir, "ctgov", "ctgov.rds"))
  withr::local_options(metacheck.snapshot.dir = dir, metacheck.snapshot.url = FALSE)
  local_mocked_bindings(.ctgov_fetch = function(ids) list(), .package = "metacheck")
  metacheck:::.prereg_session_clear()
  from_rds <- ctgov_info(c("NCT99999905", "NCT99999901", "NCT99999902"))

  arrow::write_parquet(snap, file.path(dir, "ctgov", "ctgov.parquet"))
  metacheck:::.prereg_session_clear()
  # only the rows asked for are read, and the R file is not
  local_mocked_bindings(readRDS = function(...) stop("the R file was read"), .package = "base")
  got <- metacheck:::.prereg_snapshot("ctgov", identity, c("NCT99999905", "NCT99999902"))
  expect_equal(got$id, "NCT99999905")
  expect_equal(nrow(metacheck:::.prereg_snapshot("ctgov", identity, "NCT99999902")), 0)
  expect_equal(nrow(metacheck:::.prereg_snapshot("ctgov", identity)), 3)
  metacheck:::.prereg_session_clear()
  from_parquet <- ctgov_info(c("NCT99999905", "NCT99999901", "NCT99999902"))
  expect_equal(from_parquet, from_rds)
  expect_equal(from_parquet$title[1:2], c("A third", "A snapshot trial"))
})
