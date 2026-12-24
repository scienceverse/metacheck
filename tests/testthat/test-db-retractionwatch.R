test_that("exists", {
  expect_true(is.function(metacheck::retractionwatch))
  expect_true(is.function(metacheck::rw))
  expect_true(is.function(metacheck::rw_date))
  expect_true(is.function(metacheck::rw_update))
  expect_no_error(helplist <- help(retractionwatch, metacheck))
})

test_that("errors", {
  expect_error(retractionwatch(bad_arg))
})

test_that("defaults", {
  rw <- retractionwatch()
  expect_equal(names(rw), c("doi", "retractionwatch", "retraction_date"))
  expect_equal(rw, rw())

  date <- rw_date()
  expect_equal(date, attr(rw, "date"))
})

test_that("retractionwatch has no blank DOIs (U15)", {
  # a blank DOI matched every reference without a DOI in a join on doi
  r <- retractionwatch()
  expect_false(any(is.na(r$doi) | !nzchar(r$doi)))
})

test_that("the table has a date for every kind of notice (#716)", {
  r <- retractionwatch()
  n_kinds <- lengths(strsplit(r$retractionwatch, ";"))
  n_dates <- lengths(strsplit(paste0(r$retraction_date, ";."), ";")) - 1L
  expect_equal(n_dates, n_kinds)
  # the Wakefield paper: corrected in 2004, retracted in 2010
  w <- r[tolower(r$doi) == "10.1016/s0140-6736(97)11096-0", ]
  expect_equal(w$retractionwatch, "Correction;Retraction")
  expect_equal(w$retraction_date, "2004-03-06;2010-02-06")
})

test_that(".rw_summarise keeps the kinds in the file's order, each with its earliest date (#716)", {
  csv <- data.frame(
    OriginalPaperDOI = c("10.1/a ", "10.1/a", "10.1/a", "10.1/b", "unavailable", "", "10.1/c"),
    RetractionNature = c("Retraction", "Expression of concern", "Retraction", "Correction",
                         "Retraction", "Retraction", ""),
    RetractionDate = c("10/29/2023 0:00", "6/8/2023 0:00", "1/2/2023 0:00", "", "1/1/2020 0:00",
                       "1/1/2020 0:00", "1/1/2020 0:00"))
  out <- .rw_summarise(csv)
  expect_equal(names(out), c("doi", "retractionwatch", "retraction_date"))
  expect_equal(out$doi, c("10.1/a", "10.1/b"))
  expect_equal(out$retractionwatch, c("Retraction;Expression of concern", "Correction"))
  # of the two retraction records the earliest date; a record without a date
  # keeps an empty place
  expect_equal(out$retraction_date, c("2023-01-02;2023-06-08", ""))
})

test_that("a downloaded copy without dates is not used (#716)", {
  dir <- tools::R_user_dir("metacheck", "data")
  path <- file.path(dir, "retractionwatch.Rds")
  skip_if(file.exists(path), "a downloaded copy exists")
  dir.create(dir, FALSE, TRUE)
  old <- data.frame(doi = "10.1/only-in-old-copy", retractionwatch = "Retraction")
  attr(old, "date") <- Sys.Date() + 1
  saveRDS(old, path)
  withr::defer(unlink(path))
  expect_true("retraction_date" %in% names(retractionwatch()))
  expect_false("10.1/only-in-old-copy" %in% retractionwatch()$doi)
  # with dates, the newer downloaded copy is used
  old$retraction_date <- "2020-01-01"
  saveRDS(old, path)
  expect_equal(retractionwatch()$doi, "10.1/only-in-old-copy")
})

# a folder laid out as metacheck's online snapshots, with a Retraction Watch summary
rw_snapshot_dir <- function(df, prepared = Sys.Date(), version = format(Sys.Date() - 1), sha = "sha-a",
                            columns = names(df), md5 = NULL) {
  base <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(base, "databases", "retractionwatch"), recursive = TRUE)
  path <- file.path(base, "databases", "retractionwatch", "retractionwatch.csv")
  readr::write_csv(df, path, na = "", eol = "\n")
  manifest <- list(databases = list(retractionwatch = list(
    version = version, prepared_at = paste0(format(prepared), "T05:00:14+00:00"),
    source = "https://gitlab.com/crossref/retraction-watch-data/-/blob/x/retraction_watch.csv",
    sha256_source = sha, records = nrow(df), columns = columns,
    files = list(list(path = "databases/retractionwatch/retractionwatch.csv",
                      md5 = md5 %||% unname(tools::md5sum(path)))))))
  jsonlite::write_json(manifest, file.path(base, "databases", "manifest.json"), auto_unbox = TRUE)
  base
}

# retractionwatch() with these sources, a user folder of its own, and the look of the day not yet made
local_rw <- function(sources, check = 1, env = parent.frame()) {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_options(metacheck.rw.check = check, .local_envir = env)
  local_mocked_bindings(.rw_sources = function() sources, .env = env)
  dir.create(dirname(.rw_local_path()), recursive = TRUE, showWarnings = FALSE)
  reset_rw()
  withr::defer(reset_rw(), envir = env)
}
reset_rw <- function() {
  rm(list = ls(.rw_cache_check), envir = .rw_cache_check)
  rm(list = ls(.rw_cache), envir = .rw_cache)
}
rw_snap <- function(base) list(kind = "snapshot", url = base)
rw_offline <- list(kind = "snapshot", url = "http://127.0.0.1:9")
rw_builtin <- function() readRDS(system.file("databases/retractionwatch.Rds", package = "metacheck"))

test_that("retractionwatch() takes a newer copy from metacheck's snapshots and keeps it", {
  b <- rw_builtin()
  local_rw(list(rw_snap(rw_snapshot_dir(b[1:20, ], version = format(attr(b, "date") + 1)))))
  r <- retractionwatch()
  expect_equal(nrow(r), 20)
  expect_equal(names(r), names(b))
  # the date is the day Crossref changed its file, not the day of the download
  expect_equal(rw_date(), attr(b, "date") + 1)
  expect_equal(attr(r, "source_sha256"), "sha-a")
  expect_match(attr(r, "source"), "gitlab.com", fixed = TRUE)
  expect_true(file.exists(.rw_local_path()))
  # a document without a date for a notice keeps an empty place, as in the built-in copy
  expect_equal(r$retraction_date, b$retraction_date[1:20])
  # the module ref_retraction reads the same copy
  expect_equal(.rw_index()$df$doi, r$doi)
})

test_that("retractionwatch() looks online at most once a day", {
  b <- rw_builtin()
  local_rw(list(rw_snap(rw_snapshot_dir(b[1:20, ], version = format(attr(b, "date") + 1)))))
  expect_equal(nrow(retractionwatch()), 20)
  newer <- rw_snapshot_dir(b[1:10, ], version = format(attr(b, "date") + 2), sha = "sha-b")
  local_mocked_bindings(.rw_sources = function() list(rw_snap(newer)))
  rm(list = ls(.rw_cache_check), envir = .rw_cache_check)
  expect_equal(nrow(retractionwatch()), 20)
  withr::local_options(metacheck.rw.check = 0)
  rm(list = ls(.rw_cache_check), envir = .rw_cache_check)
  expect_equal(nrow(retractionwatch()), 10)
  withr::local_options(metacheck.rw.check = FALSE)
  rm(list = ls(.rw_cache_check), envir = .rw_cache_check)
  local_mocked_bindings(.rw_sources = function() stop("not to be asked"))
  expect_equal(nrow(retractionwatch()), 10)
})

test_that("retractionwatch() goes on when a source does not answer, lacks a column, is a week old, or differs from its checksum", {
  b <- rw_builtin()
  later <- format(attr(b, "date") + 1)
  good <- rw_snapshot_dir(b[1:20, ], version = later, sha = "sha-good")
  cases <- list(
    offline = rw_offline,
    missing = rw_snap(file.path(tempdir(), "no-such-folder")),
    lacking = rw_snap(rw_snapshot_dir(b[1:5, ], version = later, columns = c("doi", "retractionwatch"))),
    stale = rw_snap(rw_snapshot_dir(b[1:5, ], version = later, prepared = Sys.Date() - 10)),
    checksum = rw_snap(rw_snapshot_dir(b[1:5, ], version = later, md5 = "0"))
  )
  for (case in names(cases)) {
    local_rw(list(cases[[case]], rw_snap(good)))
    expect_equal(attr(retractionwatch(), "source_sha256"), "sha-good", label = case)
  }
})

test_that("without a connection retractionwatch() uses the copy kept last, or the built-in one, without an error", {
  b <- rw_builtin()
  local_rw(list(rw_offline, list(kind = "gitlab", url = "http://127.0.0.1:9", api = "http://127.0.0.1:9"),
                list(kind = "labs", url = "http://127.0.0.1:9")))
  took <- system.time(expect_no_error(r <- retractionwatch()))[["elapsed"]]
  expect_equal(nrow(r), nrow(b))
  expect_lt(took, 30)
  kept <- b[1:5, ]
  attr(kept, "date") <- attr(b, "date") + 1
  saveRDS(kept, .rw_local_path())
  withr::local_options(metacheck.rw.check = 0)
  reset_rw()
  expect_equal(nrow(retractionwatch()), 5)
})

test_that("an older copy does not replace a newer one", {
  b <- rw_builtin()
  local_rw(list(rw_snap(rw_snapshot_dir(b[1:20, ], version = format(attr(b, "date") + 1)))))
  kept <- b[1:5, ]
  attr(kept, "date") <- attr(b, "date") + 2
  saveRDS(kept, .rw_local_path())
  expect_equal(nrow(retractionwatch()), 5)
})

test_that("rw_update() looks now, keeps the copy got, and says when nothing answers", {
  b <- rw_builtin()
  local_rw(list(rw_snap(rw_snapshot_dir(b[1:20, ], version = format(attr(b, "date"))))), check = FALSE)
  path <- rw_update()
  expect_equal(nrow(readRDS(path)), 20)
  expect_no_error(rw_update())
  local_mocked_bindings(.rw_sources = function() list(rw_offline))
  expect_error(rw_update(), "could not be downloaded")
})

test_that("a download that is not the Retraction Watch file is not read (#305)", {
  # the Labs API answers a refused request with status 200 and a message in JSON
  json <- withr::local_tempfile(fileext = ".csv")
  writeLines('{"status":"error","message":"email required"}', json)
  expect_null(.rw_read_raw(json))
  csv <- withr::local_tempfile(fileext = ".csv")
  write.csv(data.frame(Record.ID = 1, OriginalPaperDOI = "10.1/a", RetractionNature = "Retraction",
                       RetractionDate = "6/8/2023 0:00"), csv, row.names = FALSE)
  out <- .rw_read_raw(csv)
  expect_equal(out$retraction_date, "2023-06-08")
})

test_that("Crossref's file on GitLab is read only when it changed", {
  skip_if_quick()
  skip_on_cran()
  skip_if_offline("gitlab.com")
  src <- Filter(\(s) s$kind == "gitlab", .rw_sources())[[1]]
  h <- .db_head(paste0(src$api, "/repository/files/retraction_watch.csv?ref=main"))
  current <- rw_builtin()
  attr(current, "source_sha256") <- h[["x-gitlab-content-sha256"]]
  expect_equal(.rw_from_gitlab(src$url, src$api, current), "current")
})

test_that("the DOIs that notices are looked up by are not percent-encoded", {
  idx <- .rw_index()
  expect_false(any(grepl("%3c|%3e|#", idx$doi_lower, ignore.case = TRUE)))
  expect_true("10.1002/1521-4095(20020219)14:4<323::aid-adma323>3.0.co;2-5" %in% idx$doi_lower)
  # the table itself keeps them as RetractionWatch has them
  expect_equal(nrow(idx$df), length(idx$doi_lower))
})
