test_that("exists", {
  expect_true(is.function(metacheck::FLoRA))
  expect_no_error(helplist <- help(FLoRA, metacheck))

  expect_true(is.function(metacheck::FLoRA_date))
  expect_no_error(helplist <- help(FLoRA_date, metacheck))

  expect_true(is.function(metacheck::FLoRA_update))
  expect_no_error(helplist <- help(FLoRA_update, metacheck))
})

test_that("FLoRA", {
  f <- FLoRA()
  expect_true(nrow(f) >= 2800) # might get larger in the future
  expect_equal(ncol(f), 10)

  # has a date format
  d <- FLoRA_date()
  expect_true(grepl("\\d{4}-\\d{2}-\\d{2}", d))
  expect_equal(attr(f, "date"), d)

  # names the version (the day FORRT prepared it, or a Zenodo version) and where it comes from
  expect_match(attr(f, "version"), "^\\d{4}[.-]\\d{2}[.-]\\d+$")
  expect_match(attr(f, "source"), "^https://")

  # a reproduction has an outcome (the release leaves outcome empty for it)
  expect_false(anyNA(f$outcome[f$type == "reproduction"]))
})

test_that(".FLoRA_summarise() keeps usable rows and combines reproduction outcomes", {
  raw <- data.frame(
    doi_o = c("10.1/a", "10.1/b", NA, "10.1/d", "10.1/a"),
    apa_ref_o = "Ref O",
    doi_r = c("10.2/a", NA, "10.2/c", NA, "10.2/a"),
    apa_ref_r = "Ref R",
    url_r = c(NA, "https://osf.io/abcde/", NA, NA, NA),
    title_r = "Title R",
    alt_identifier_r = c("10.31234/osf.io/abcde", NA, NA, NA, "10.31234/osf.io/abcde"),
    outcome = c("successful", NA, "failed", "failed", "successful"),
    outcome_quote = c("q", NA, "q", "q", "q"),
    type = c("replication", "reproduction", "replication", "replication", "replication"),
    outcome_computation = c(NA, "computationally reproducible", NA, NA, NA),
    outcome_computational_quote = c(NA, "same numbers", NA, NA, NA),
    outcome_robustness = c(NA, "not checked", NA, NA, NA),
    outcome_robustness_quote = NA,
    source = "FReD"
  )
  f <- .FLoRA_summarise(raw)
  # no original DOI, no replication DOI or URL, and a duplicate are left out
  expect_equal(f$doi_o, c("10.1/a", "10.1/b"))
  expect_equal(f$outcome, c("successful", "computationally reproducible, robustness not checked"))
  expect_equal(f$outcome_quote[2], "Computational reproducibility: same numbers")
})

test_that("FLoRA() uses a downloaded copy from the same or a later release date", {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  dir <- tools::R_user_dir("metacheck", "data")
  dir.create(dir, FALSE, TRUE)
  save_copy <- function(x) saveRDS(x, file.path(dir, "FLoRA.Rds"))

  # a release from the same day or later is used
  later <- builtin[1:10, ]
  save_copy(later)
  expect_equal(nrow(FLoRA()), 10)
  attr(later, "date") <- attr(builtin, "date") + 1
  save_copy(later)
  expect_equal(nrow(FLoRA()), 10)
  expect_equal(FLoRA_date(), attr(builtin, "date") + 1)

  # but not an earlier one (downloaded before metacheck was updated)
  earlier <- later
  attr(earlier, "date") <- attr(builtin, "date") - 1
  save_copy(earlier)
  expect_equal(nrow(FLoRA()), nrow(builtin))

  # nor a former OSF download (lacks columns metacheck uses, dated by download day)
  osf <- as.data.frame(builtin[1:10, c("doi_o", "apa_ref_o", "doi_r", "apa_ref_r",
                                       "url_r", "outcome", "outcome_quote", "type")])
  attr(osf, "date") <- Sys.Date() + 1
  save_copy(osf)
  expect_equal(nrow(FLoRA()), nrow(builtin))
})

# FLoRA's online sources, as folders on disk ----------------------------------

# a copy of the snapshots with metacheck's summary of FLoRA (databases/)
flora_snapshot_dir <- function(df, prepared = Sys.Date(), sha = "sha-a",
                               columns = names(df), md5 = NULL) {
  base <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(base, "databases", "flora"), recursive = TRUE)
  path <- file.path(base, "databases", "flora", "flora.csv")
  readr::write_csv(df, path, na = "")
  manifest <- list(databases = list(flora = list(
    version = format(prepared), prepared_at = paste0(format(prepared), "T03:37:14+00:00"),
    source = "https://github.com/forrtproject/flora-validation/blob/x/output/flora.csv",
    sha256_source = sha, records = nrow(df), columns = columns,
    files = list(list(path = "databases/flora/flora.csv", md5 = md5 %||% unname(tools::md5sum(path)))))))
  jsonlite::write_json(manifest, file.path(base, "databases", "manifest.json"), auto_unbox = TRUE)
  base
}

# a copy of FORRT's output/ folder: flora.csv as FORRT makes it, and its manifest
flora_forrt_dir <- function(prepared = Sys.Date(), sha = "sha-forrt") {
  base <- withr::local_tempdir(.local_envir = parent.frame())
  raw <- data.frame(
    id = c("1", "2", "3"), doi_o = c("10.1/a", "10.1/b", "10.1/c"), apa_ref_o = "Ref O",
    doi_r = c("10.2/a", "10.2/b", NA), apa_ref_r = "Ref R", url_r = c(NA, NA, "https://osf.io/abcde/"),
    title_r = "Title R", alt_identifier_r = NA, outcome = c("successful", "failed", NA),
    outcome_quote = "q", type = c("replication", "replication", "reproduction"),
    outcome_computation = c(NA, NA, "computationally reproducible"), outcome_computational_quote = NA,
    outcome_robustness = c(NA, NA, "not checked"), outcome_robustness_quote = NA
  )
  path <- file.path(base, "flora.csv")
  readr::write_csv(raw, path, na = "NA")
  jsonlite::write_json(list(generated_at = paste0(format(prepared), "T03:37:14+00:00"), sha256 = sha,
                            md5 = unname(tools::md5sum(path)), rows = 3),
                       file.path(base, "flora_release_manifest.json"), auto_unbox = TRUE)
  base
}

# FLoRA() with these sources, a user folder of its own, and the look of the day not yet made
local_flora <- function(sources, check = 1, env = parent.frame()) {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_options(metacheck.flora.check = check, .local_envir = env)
  local_mocked_bindings(.FLoRA_sources = function() sources, .env = env)
  dir.create(dirname(.FLoRA_local_path()), recursive = TRUE, showWarnings = FALSE)
  rm(list = ls(.flora_cache), envir = .flora_cache)
  withr::defer(rm(list = ls(.flora_cache), envir = .flora_cache), envir = env)
}
snap <- function(base) list(kind = "snapshot", url = base)
offline <- list(kind = "snapshot", url = "http://127.0.0.1:9")

test_that("FLoRA() takes a newer copy from metacheck's snapshots and keeps it", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  local_flora(list(snap(flora_snapshot_dir(builtin[1:20, ]))))
  f <- FLoRA()
  expect_equal(nrow(f), 20)
  expect_equal(FLoRA_date(), Sys.Date())
  expect_equal(attr(f, "source_sha256"), "sha-a")
  expect_true(file.exists(.FLoRA_local_path()))
  # an empty field is NA, as in the built-in copy
  expect_equal(is.na(f$doi_r), is.na(builtin$doi_r[1:20]))
})

test_that("FLoRA() looks online at most once a day", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  dir <- flora_snapshot_dir(builtin[1:20, ])
  local_flora(list(snap(dir)))
  expect_equal(nrow(FLoRA()), 20)
  # a newer copy appears: not looked for again in this session, nor in another today
  newer <- flora_snapshot_dir(builtin[1:10, ], sha = "sha-b")
  local_mocked_bindings(.FLoRA_sources = function() list(snap(newer)))
  expect_equal(nrow(FLoRA()), 20)
  rm(list = ls(.flora_cache), envir = .flora_cache)
  expect_equal(nrow(FLoRA()), 20)
  # with metacheck.flora.check = 0 it is looked for at each new session
  withr::local_options(metacheck.flora.check = 0)
  rm(list = ls(.flora_cache), envir = .flora_cache)
  expect_equal(nrow(FLoRA()), 10)
  # and FALSE never looks
  withr::local_options(metacheck.flora.check = FALSE)
  rm(list = ls(.flora_cache), envir = .flora_cache)
  local_mocked_bindings(.FLoRA_sources = function() stop("not to be asked"))
  expect_equal(nrow(FLoRA()), 10)
})

test_that("FLoRA() goes on to the next source when one does not answer", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  good <- flora_snapshot_dir(builtin[1:20, ])
  local_flora(list(offline, snap(file.path(tempdir(), "no-such-folder")), snap(good)))
  expect_equal(nrow(FLoRA()), 20)
})

test_that("FLoRA() summarises FORRT's file when the snapshots lack a column, are a week old, or differ from their checksum", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  forrt <- list(kind = "forrt", url = flora_forrt_dir())
  cases <- list(
    lacking = flora_snapshot_dir(builtin[1:20, ], columns = setdiff(names(builtin), "title_r")),
    stale = flora_snapshot_dir(builtin[1:20, ], prepared = Sys.Date() - 10),
    checksum = flora_snapshot_dir(builtin[1:20, ], md5 = "0")
  )
  for (case in names(cases)) {
    local_flora(list(snap(cases[[case]]), forrt))
    f <- FLoRA()
    expect_equal(f$doi_o, c("10.1/a", "10.1/b", "10.1/c"), label = case)
    expect_equal(f$outcome[3], "computationally reproducible, robustness not checked", label = case)
    expect_equal(attr(f, "source_sha256"), "sha-forrt", label = case)
  }
})

test_that("FLoRA() takes the latest Zenodo version when no other source answers", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  forrt <- flora_forrt_dir()
  # a version published after the built-in copy
  record <- list(doi = "10.5281/zenodo.1", metadata = list(publication_date = format(attr(builtin, "date") + 1), version = "2099.01.1"),
                 files = list(list(key = "flora.csv", links = list(self = file.path(forrt, "flora.csv")),
                                   checksum = paste0("md5:", unname(tools::md5sum(file.path(forrt, "flora.csv")))))))
  json <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(record, json, auto_unbox = TRUE)
  local_flora(list(offline, list(kind = "zenodo", url = json)))
  f <- FLoRA()
  expect_equal(nrow(f), 3)
  expect_equal(attr(f, "version"), "2099.01.1")
  expect_equal(attr(f, "doi"), "10.5281/zenodo.1")
})

test_that("without a connection FLoRA() uses the copy kept last, or the built-in one, without an error", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  local_flora(list(offline, list(kind = "forrt", url = "http://127.0.0.1:9"),
                   list(kind = "zenodo", url = "http://127.0.0.1:9")))
  took <- system.time(expect_no_error(f <- FLoRA()))[["elapsed"]]
  expect_equal(nrow(f), nrow(builtin))
  expect_lt(took, 30)
  # a copy kept before is used
  kept <- builtin[1:5, ]
  attr(kept, "date") <- attr(builtin, "date") + 1
  saveRDS(kept, .FLoRA_local_path())
  withr::local_options(metacheck.flora.check = 0)
  rm(list = ls(.flora_cache), envir = .flora_cache)
  expect_equal(nrow(FLoRA()), 5)
})

test_that("an older copy does not replace a newer one", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  local_flora(list(snap(flora_snapshot_dir(builtin[1:20, ], prepared = Sys.Date() - 2))))
  kept <- builtin[1:5, ]
  attr(kept, "date") <- Sys.Date()
  saveRDS(kept, .FLoRA_local_path())
  expect_equal(nrow(FLoRA()), 5)
})

test_that("FLoRA_update() looks now, keeps the copy got, and says when nothing answers", {
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  dir <- flora_snapshot_dir(builtin[1:20, ])
  local_flora(list(snap(dir)), check = FALSE)
  path <- FLoRA_update()
  expect_equal(nrow(readRDS(path)), 20)
  # again with the same copy online: kept again, no error
  expect_no_error(FLoRA_update())
  local_mocked_bindings(.FLoRA_sources = function() list(offline))
  expect_error(FLoRA_update(), "could not be downloaded")
})

test_that("FLoRA_update() downloads the newest FLoRA", {
  skip_if_quick()
  skip_on_cran()
  skip_if_offline("raw.githubusercontent.com")
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())

  path <- FLoRA_update()
  f <- readRDS(path)
  expect_true(nrow(f) >= 2800)
  expect_s3_class(attr(f, "date"), "Date")
  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  expect_false(attr(f, "date") < attr(builtin, "date"))
  # FLoRA() gives the newest copy, downloaded or built in
  rm(list = ls(.flora_cache), envir = .flora_cache)
  expect_equal(attr(FLoRA(), "version"), attr(f, "version"))
})
