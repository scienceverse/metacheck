# Tests for download_repo_files() and its cache. Run offline by pointing
# file_url at local file:// URLs (httr2 fetches these without network).

# Mark the one-per-session cache-location notice as already shown, so it does
# not fire inside unrelated download tests. The dedicated notice test opts back
# in with withr::local_options(metacheck.repo_cache.notified = NULL).
# Also isolate BOTH caches from the real user cache: the persistent cache
# (repo_cache.dir) and the per-session temp cache (repo_cache.session_dir), so
# no test writes into the user's actual downloads or sees another test's files.
options(
  metacheck.repo_cache.notified = TRUE,
  metacheck.repo_cache.dir = file.path(tempdir(), "mc-test-persist-cache"),
  metacheck.repo_cache.session_dir = file.path(tempdir(), "mc-test-session-cache"))

# Helpers -----------------
# Build a files data.frame (repo_check shape) pointing at local source files.
# Each call uses a fresh unique repo URL so tests never collide in either cache
# (cache = FALSE writes to the session dir, which persists across tests in a run).
make_dl_files <- function(sizes = c(100, 100)) {
  repo <- paste0("https://example.org/repo-test-",
                 paste(sample(c(letters, 0:9), 12, TRUE), collapse = ""))
  srcs <- vapply(seq_along(sizes), function(i) {
    p <- tempfile(fileext = ".csv")
    writeLines(paste(rep("x", sizes[i]), collapse = ""), p)
    p
  }, character(1))
  data.frame(
    repo_url  = repo,
    file_name = paste0("f", seq_along(srcs), ".csv"),
    file_path = paste0("data/f", seq_along(srcs), ".csv"),
    file_url  = paste0("file:///", gsub("\\\\", "/", srcs)),
    file_size = file.info(srcs)$size,
    file_location = NA_character_,
    stringsAsFactors = FALSE
  )
}

# Tests -----

test_that("download_repo_files downloads and populates file_location", {
  # isolate the cache so the test is hermetic
  files <- make_dl_files()
  # clear any prior cache for this repo
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_equal(sum(!is.na(dl$file_location)), 2)
  expect_true(all(file.exists(dl$file_location)))
  expect_equal(nrow(attr(dl, "gated")), 0)
})

test_that("download_repo_files reuses the cache without re-downloading", {
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  dl1 <- download_repo_files(files)
  # Break the source URLs so a re-download would fail; reuse must still work.
  files$file_url <- "file:///nonexistent/path.csv"
  dl2 <- download_repo_files(files)
  expect_equal(dl1$file_location, dl2$file_location)
  expect_true(all(file.exists(dl2$file_location)))
})

test_that("a file over the per-file cap is skipped, the rest downloads", {
  # max_file_size is a per-file filter: the oversized file is left out but the
  # rest of the repository still downloads (the repo is NOT gated).
  files <- make_dl_files(sizes = c(50, 5000))   # 2nd file much larger on disk
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  cap_mb <- files$file_size[2] / (1024 * 1024) * 0.5   # between the two sizes
  dl <- download_repo_files(files, max_file_size = cap_mb,
                            max_download_size = 100)
  expect_equal(sum(!is.na(dl$file_location)), 1)        # the small one only
  expect_equal(nrow(attr(dl, "gated")), 0)              # repo not gated
  os <- attr(dl, "oversize_skipped")
  expect_equal(nrow(os), 1)
  expect_equal(os$file_name, "f2.csv")
})

test_that("a repo over the total cap downloads the smallest files up to the budget", {
  # The per-repository budget is a cap on the repo's total cached footprint, met
  # by taking the SMALLEST files first until the next would exceed it (partial
  # fill), rather than skipping the whole repo. Two files, budget between one and
  # two of them → exactly one (the smaller/first) downloads, one is omitted.
  files <- make_dl_files(sizes = c(1000, 3000))  # ~1 KB and ~3 KB on disk
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  small_mb <- files$file_size[1] / (1024 * 1024)
  total_mb <- sum(files$file_size) / (1024 * 1024)
  # budget fits the small file but not both.
  cap <- (small_mb + total_mb) / 2
  expect_warning(
    dl <- download_repo_files(files, max_file_size = 100, max_download_size = cap),
    "per-repository budget"
  )
  expect_equal(sum(!is.na(dl$file_location)), 1)     # smallest file downloaded
  # a partial-fill note is recorded (the larger file omitted).
  expect_true(nrow(attr(dl, "gated")) >= 1)
  expect_match(attr(dl, "gated")$message, "per-repository budget")
})

test_that("max_files_per_repo gates a repository by file COUNT, not size", {
  # Regression test for a real production incident (confirmed live
  # 2026-09-07, Cooper corpus rerun): a repository with an extreme file count
  # (a real Zenodo record, SAPFLUXNET, ~4000 files -- individually small, so
  # neither max_file_size nor max_download_size caught it) took hours and
  # multiple GB of memory in data_check's per-file classification and
  # full-content read, for a single paper's repository. max_files_per_repo
  # gates the whole repo immediately by file count alone, before any of that
  # per-file work (or even the per-file size resolution) begins.
  files <- make_dl_files(sizes = c(100, 100, 100, 100, 100))  # 5 tiny files
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  expect_message(expect_warning(
    dl <- download_repo_files(files, max_file_size = 100, max_download_size = 500,
                              max_files_per_repo = 3),
    "exceeding the 3-file cap"
  ))
  expect_equal(sum(!is.na(dl$file_location)), 0)  # nothing downloaded
  expect_equal(nrow(attr(dl, "gated")), 1)
  expect_match(attr(dl, "gated")$message, "exceeding the 3-file cap")

  # Under the cap: downloads normally.
  files2 <- make_dl_files(sizes = c(100, 100))
  unlink(metacheck:::.repo_cache_subdir(files2$repo_url[1]), recursive = TRUE)
  dl2 <- download_repo_files(files2, max_file_size = 100, max_download_size = 500,
                             max_files_per_repo = 3)
  expect_equal(sum(!is.na(dl2$file_location)), 2)
})

test_that(".omit_for_size() keeps the smallest files that fit (#699)", {
  pb <- list(tick = function(...) invisible(NULL))
  mb <- 1024 * 1024
  size <- c(4, 1, 3, 2, NA, 30) * mb
  name <- c("d", "a", "c", "b", "unknown", "big")
  exempt <- c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  # budget 6 MB: a (1) + b (2) + c (3) fit, d (4) does not
  omit <- metacheck:::.omit_for_size(size, name, exempt, max_file_size = 10,
                                     max_download_size = 6, pb = pb)
  expect_equal(name[omit], "d")
  # budget 4.5 MB: a + b; the unknown size and the exempt zip are kept
  omit <- metacheck:::.omit_for_size(size, name, exempt, max_file_size = 10,
                                     max_download_size = 4.5, pb = pb)
  expect_equal(sort(name[omit]), c("c", "d"))
  # over max_file_size: left out whatever the budget; exempt and unknown sizes kept
  omit <- metacheck:::.omit_for_size(size, name, exempt, max_file_size = 3.5,
                                     max_download_size = Inf, pb = pb)
  expect_equal(name[omit], "d")
})

test_that("a long path is shortened below the repository's folder, so the budget counts it (#699)", {
  # Under a long folder, a path over the length limit had every folder name
  # over 40 characters shortened, the repository's own folder included: the
  # files of an archive went to a second folder beside it, which the
  # repository's budget (counting its own folder) did not see.
  skip_on_os(c("mac", "linux", "solaris"))   # the 250-character limit is Windows' only
  root <- file.path(withr::local_tempdir(), strrep("d", 40))
  withr::local_options(metacheck.repo_cache.session_dir = root)
  repo <- "https://github.com/someone/a-repository-name-of-more-than-forty-characters"
  sub <- gsub("\\\\", "/", metacheck:::.repo_cache_subdir(repo, cache = FALSE))
  expect_gt(nchar(basename(sub)), 40)
  p <- suppressWarnings(metacheck:::.archive_member_paths(
    paste0("https://raw.githubusercontent.com/someone/", strrep("x", 60), "/main/archives/bundle.zip"),
    repo, cache = FALSE))
  expect_true(startsWith(p$arc_path, paste0(sub, "/")))
  expect_true(startsWith(p$member_dest, paste0(sub, "/")))
  expect_lte(nchar(normalizePath(p$member_dest, winslash = "/", mustWork = FALSE)),
             metacheck:::.max_path_chars)
})

test_that("each file left out by a limit is named with its reason (#699)", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir())

  # over max_file_size
  files <- make_dl_files(sizes = c(50, 5000))
  cap_mb <- files$file_size[2] / (1024 * 1024) * 0.5
  dl <- suppressMessages(download_repo_files(files, max_file_size = cap_mb,
                                             max_download_size = 100))
  refused <- attr(dl, "limit_refused")
  expect_length(refused, 2)
  expect_true(is.na(refused[1]))
  expect_match(refused[2], "per-file limit (max_file_size)", fixed = TRUE)

  # over the budget
  files <- make_dl_files(sizes = c(1000, 3000))
  cap <- (files$file_size[1] + sum(files$file_size)) / 2 / (1024 * 1024)
  dl <- suppressWarnings(download_repo_files(files, max_file_size = 100,
                                             max_download_size = cap))
  refused <- attr(dl, "limit_refused")
  expect_true(is.na(refused[1]))
  expect_match(refused[2], "budget for its repository was spent", fixed = TRUE)

  # over max_files_per_repo
  files <- make_dl_files(sizes = c(100, 100, 100))
  dl <- suppressMessages(suppressWarnings(
    download_repo_files(files, max_files_per_repo = 2)))
  expect_match(attr(dl, "limit_refused"), "more than max_files_per_repo (2)",
               fixed = TRUE)

  # of unknown size and over its limit while downloading
  local_mocked_bindings(.remote_size = function(...) NA_real_)
  files <- make_dl_files(c(5000))
  files$file_size <- NA_real_
  dl <- suppressMessages(download_repo_files(files, max_file_size = 0.001))
  expect_match(attr(dl, "limit_refused"), "per-file limit", fixed = TRUE)

  # a file that is downloaded is not named
  files <- make_dl_files(c(100, 200))
  dl <- download_repo_files(files)
  expect_equal(attr(dl, "limit_refused"), c(NA_character_, NA_character_))
})

test_that("NA manifest size falls back to a HEAD Content-Length probe", {
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  files$file_size <- NA_real_   # force the probe path

  # Stub .remote_size so both files resolve to 6 GB (> the 100 MB per-file cap):
  # both are filtered out individually, so nothing downloads but the repo is not
  # "gated" — it's the per-file filter, recorded in oversize_skipped.
  local_mocked_bindings(.remote_size = function(url) 6e9)  # 6 GB
  dl <- download_repo_files(files, max_file_size = 100, max_download_size = 500)
  expect_equal(sum(!is.na(dl$file_location)), 0)
  expect_equal(nrow(attr(dl, "oversize_skipped")), 2)
})

test_that("a file whose size cannot be determined is downloaded with a limit, not gating the repo", {
  # An unknown-size file cannot be budgeted in advance. It used to be left out
  # without any record (#583); it is now downloaded with the per-file limit,
  # and the repository is not "gated".
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  files$file_size <- NA_real_

  local_mocked_bindings(.remote_size = function(url) NA_real_)  # no header
  dl <- download_repo_files(files, max_file_size = 100, max_download_size = 500)
  expect_equal(sum(!is.na(dl$file_location)), 2)   # both downloaded
  expect_equal(nrow(attr(dl, "gated")), 0)
})

test_that("failed downloads are reported and recorded, not swallowed", {
  # One good local file, one URL that cannot resolve: the good file downloads,
  # the bad one lands in the "failed" attribute and a message names it (the
  # old behaviour was a silent FALSE — the batch looked complete while files
  # were missing).
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  files$file_url[2] <- "file:///nonexistent/never/there.csv"

  expect_message(
    dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100),
    "failed after retries"
  )
  expect_false(is.na(dl$file_location[1]))
  expect_true(is.na(dl$file_location[2]))
  fa <- attr(dl, "failed")
  expect_equal(nrow(fa), 1)
  expect_equal(fa$file_name, "f2.csv")
  expect_true(nzchar(fa$error))
  # file_url is carried along so a caller can point someone at the file
  # directly (e.g. a manifest entry) without re-deriving the link.
  expect_equal(fa$file_url, files$file_url[2])
})

# The time limit per repository (#839, #890) -----
test_that("the time limits are read from their options", {
  withr::local_options(metacheck.max_download_time = NULL, metacheck.max_read_time = NULL)
  expect_equal(metacheck:::.download_time_limit(), 15 * 60)
  expect_equal(metacheck:::.read_time_limit(), 15 * 60)
  withr::local_options(metacheck.max_download_time = 2, metacheck.max_read_time = 0.5)
  expect_equal(metacheck:::.download_time_limit(), 120)
  expect_equal(metacheck:::.read_time_limit(), 30)
  withr::local_options(metacheck.max_download_time = Inf, metacheck.max_read_time = Inf)
  expect_equal(metacheck:::.download_time_limit(), Inf)
  expect_equal(metacheck:::.read_time_limit(), Inf)
  # nonsense is the default
  withr::local_options(metacheck.max_download_time = "soon", metacheck.max_read_time = -1)
  expect_equal(metacheck:::.download_time_limit(), 15 * 60)
  expect_equal(metacheck:::.read_time_limit(), 15 * 60)
})

test_that("all repositories of one paper share a time limit, twice that of one repository", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir(),
    metacheck.max_download_time = 0.5 / 60)
  local_mocked_bindings(
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      Sys.sleep(0.6)
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )
  # one file in each of four repositories: every repository has time left
  files <- make_dl_files(sizes = c(100, 100, 100, 100))
  files$repo_url <- paste0("https://example.org/r", 1:4)
  files$paper_id <- "p1"
  get <- function(files) suppressMessages(suppressWarnings(
    download_repo_files(files, max_file_size = 10, max_download_size = 100)))
  dl <- get(files)
  expect_equal(is.na(dl$file_location), c(FALSE, FALSE, TRUE, TRUE))
  expect_match(attr(dl, "limit_refused")[3:4], "all repositories of one paper")
  expect_match(attr(dl, "gated")$message, "all repositories of one paper")
  expect_equal(nrow(attr(dl, "failed")), 0)

  # two papers have the time each; without a paper only the limit per
  # repository holds
  files$repo_url <- paste0("https://example.org/s", 1:4)
  files$paper_id <- c("p1", "p1", "p2", "p2")
  expect_false(anyNA(get(files)$file_location))
  files$repo_url <- paste0("https://example.org/t", 1:4)
  files$paper_id <- NULL
  expect_false(anyNA(get(files)$file_location))
})

test_that("files are left out, with the reason, once a repository's time is used up (#839)", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir(),
    metacheck.max_download_time = 0.1 / 60)
  n_asked <- 0L
  local_mocked_bindings(
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      n_asked <<- n_asked + 1L
      Sys.sleep(0.3)
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )
  files <- make_dl_files(sizes = c(100, 100, 100))
  expect_message(
    dl <- suppressWarnings(download_repo_files(files, max_file_size = 10, max_download_size = 100)),
    "2 files not downloaded, because the 0 minutes for downloading")
  expect_equal(n_asked, 1L)
  expect_equal(sum(!is.na(dl$file_location)), 1)
  refused <- attr(dl, "limit_refused")
  expect_equal(sum(grepl("metacheck.max_download_time", refused, fixed = TRUE)), 2)
  # left out, not failed
  expect_equal(nrow(attr(dl, "failed")), 0)
  expect_match(attr(dl, "gated")$message, "metacheck.max_download_time", fixed = TRUE)

  # no limit: every file is asked for
  withr::local_options(metacheck.max_download_time = Inf)
  n_asked <- 0L
  files <- make_dl_files(sizes = c(100, 100, 100))
  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_equal(n_asked, 3L)
  expect_equal(sum(!is.na(dl$file_location)), 3)
  expect_equal(nrow(attr(dl, "gated")), 0)
})

test_that("the checks of one run share a repository's time (#839)", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir(),
    metacheck.max_download_time = 0.1 / 60)
  n_asked <- 0L
  local_mocked_bindings(
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      n_asked <<- n_asked + 1L
      Sys.sleep(0.3)
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )
  files <- make_dl_files(sizes = c(100, 100))
  other <- make_dl_files(sizes = 100)
  metacheck:::.with_session({
    dl1 <- suppressWarnings(suppressMessages(download_repo_files(files[1, ], max_file_size = 10, max_download_size = 100)))
    # the second call of the run finds the repository's time used up
    dl2 <- suppressWarnings(suppressMessages(download_repo_files(files[2, ], max_file_size = 10, max_download_size = 100)))
    # another repository has its own time
    dl3 <- suppressWarnings(suppressMessages(download_repo_files(other, max_file_size = 10, max_download_size = 100)))
  })
  expect_false(is.na(dl1$file_location))
  expect_true(is.na(dl2$file_location))
  expect_match(attr(dl2, "limit_refused"), "metacheck.max_download_time", fixed = TRUE)
  expect_false(is.na(dl3$file_location))
  expect_equal(n_asked, 2L)
})

test_that("many files are fetched in groups, the files the checks need most first (#839)", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir(),
    metacheck.max_download_time = 0.1 / 60)
  groups <- list()
  local_mocked_bindings(
    .download_many_parallel = function(urls, dests, sizes, skip_on_api_limit = FALSE) {
      groups[[length(groups) + 1L]] <<- urls
      Sys.sleep(0.3)
      for (d in dests) {
        dir.create(dirname(d), showWarnings = FALSE, recursive = TRUE)
        writeBin(raw(1), d)
      }
      rep(NA_character_, length(urls))
    },
    .package = "metacheck"
  )
  repo <- "https://osf.io/tmlmt"
  files <- data.frame(
    repo_url = repo,
    file_name = c(sprintf("img%03d.png", 1:119), "analysis.R"),
    file_url = c(sprintf("https://osf.io/download/img%03d/", 1:119), "https://osf.io/download/script/"),
    # the script is the largest, so by size alone it is fetched last
    file_size = c(rep(100, 119), 5000),
    file_location = NA_character_,
    provider = "osfstorage"
  )
  files$file_path <- files$file_name
  dl <- suppressWarnings(suppressMessages(download_repo_files(files, max_file_size = 10, max_download_size = 100)))
  # one group of 50, then the time is used up
  expect_length(groups, 1)
  expect_length(groups[[1]], 50)
  expect_true("https://osf.io/download/script/" %in% groups[[1]])
  expect_equal(sum(!is.na(dl$file_location)), 50)
  expect_false(is.na(dl$file_location[dl$file_name == "analysis.R"]))
  expect_equal(sum(grepl("metacheck.max_download_time", attr(dl, "limit_refused"), fixed = TRUE)), 70)
})

test_that(".download_priority() puts code and documentation before tables, and tables before the rest", {
  files <- data.frame(
    repo_url = "https://example.org/prio",
    file_name = c("photo.png", "data.csv", "analysis.R", "README.md", "codebook.xlsx", "movie.mp4"),
    file_path = c("stim/photo.png", "data/data.csv", "analysis.R", "README.md", "codebook.xlsx", "movie.mp4")
  )
  expect_equal(metacheck:::.download_priority(files), c(3L, 2L, 1L, 1L, 1L, 3L))
  expect_equal(metacheck:::.download_priority(files[0, ]), integer(0))
})

test_that("hundreds of files wanted from GitHub take the archive (#890)", {
  # 7,243 files wanted of a repository of 700 MB were fetched one request
  # each, about one a second, and the check was stopped after 70 minutes.
  make_files <- function(n, repo) data.frame(
    repo_url = repo,
    file_name = sprintf("f%04d.csv", seq_len(n)),
    file_path = sprintf("data/f%04d.csv", seq_len(n)),
    file_url = sprintf("https://raw.githubusercontent.com/owner/repo/main/data/f%04d.csv", seq_len(n)),
    file_size = 1024,
    file_location = NA_character_
  )
  # the repository also holds a file of 50 MB that is not wanted, so the
  # archive is far more than twice the bytes wanted
  listing_of <- function(files) rbind(files, data.frame(
    repo_url = files$repo_url[1], file_name = "big.bin", file_path = "big.bin",
    file_url = "https://raw.githubusercontent.com/owner/repo/main/big.bin",
    file_size = 50 * 1024 * 1024, file_location = NA_character_))
  archive_n <- 0L
  one_n <- 0L
  local_mocked_bindings(
    github_repo = function(repo) "owner/repo",
    .download_zip_to_cache = function(files, row_idx, ...) {
      archive_n <<- archive_n + 1L
      files$file_location[row_idx] <- files$.cache_path[row_idx]
      files
    },
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      one_n <<- one_n + 1L
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )

  files <- make_files(501, "https://github.com/owner/repo-many")
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  dl <- suppressWarnings(suppressMessages(download_repo_files(files, max_file_size = 10, max_download_size = 100,
                                             repo_listing = listing_of(files))))
  expect_equal(archive_n, 1L)
  expect_equal(one_n, 0L)
  expect_equal(sum(!is.na(dl$file_location)), 501)

  # 60 files wanted: one request each, as before
  files <- make_files(60, "https://github.com/owner/repo-some")
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  dl <- suppressWarnings(suppressMessages(download_repo_files(files, max_file_size = 10, max_download_size = 100,
                                             repo_listing = listing_of(files))))
  expect_equal(archive_n, 1L)
  expect_equal(one_n, 60L)
})

test_that("the budget is not worked out for files that are all on disk (#839)", {
  # data_check downloads a sample of each group of similar files with a call
  # of its own; for a repository of 10,726 files each call spent half a
  # minute on the budget, although its files were on disk already.
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir())
  files <- make_dl_files(sizes = c(100, 100, 100))
  dl1 <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_equal(sum(!is.na(dl1$file_location)), 3)

  local_mocked_bindings(
    .repo_budget = function(...) stop("the budget should not be worked out"),
    .package = "metacheck"
  )
  dl2 <- download_repo_files(files[2:3, ], max_file_size = 10, max_download_size = 100,
                             repo_listing = files)
  expect_equal(dl2$file_location, dl1$file_location[2:3])
  expect_equal(nrow(attr(dl2, "gated")), 0)
})

test_that(".budget_place() keeps a place for the run, and works it out each time without one", {
  n <- 0L
  make <- function() {
    n <<- n + 1L
    "a/place"
  }
  expect_equal(metacheck:::.budget_place("key", make), "a/place")
  expect_equal(metacheck:::.budget_place("key", make), "a/place")
  expect_equal(n, 2L)
  metacheck:::.with_session({
    expect_equal(metacheck:::.budget_place("key", make), "a/place")
    expect_equal(metacheck:::.budget_place("key", make), "a/place")
    expect_equal(metacheck:::.budget_place("other", make), "a/place")
  })
  expect_equal(n, 4L)
  # a place that cannot be used (NA) is kept as well
  m <- 0L
  metacheck:::.with_session({
    for (i in 1:2) metacheck:::.budget_place("gone", function() {
      m <<- m + 1L
      NA_character_
    })
  })
  expect_equal(m, 1L)
})

test_that(".repo_budget() gives the same budget within a run as without one", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir())
  files <- make_dl_files(sizes = c(100, 200, 300))
  budget <- function() as.list(metacheck:::.repo_budget(files$repo_url[1], files, max_download_size = 100))
  before <- budget()
  expect_equal(before$reserve, sum(files$file_size))
  dl <- download_repo_files(files[1:2, ], max_file_size = 10, max_download_size = 100,
                            repo_listing = files)
  plain <- budget()
  expect_equal(plain$reserve, files$file_size[3])
  expect_equal(plain$disk, sum(files$file_size[1:2]))
  metacheck:::.with_session({
    first <- budget()
    again <- budget()
  })
  expect_equal(first[order(names(first))], plain[order(names(plain))])
  expect_equal(again[order(names(again))], plain[order(names(plain))])
})

# Captured as plain top-level code before any test below replaces them, and
# put back explicitly after the tests that do (see the note on
# .real_req_perform below: local_mocked_bindings()'s own restore does not
# reliably take effect in this setup). Verified 2026-10-13: the constant
# .dryad_doi() stand-in of the two Dryad quota tests was still in place in
# the OSF/Zenodo routing tests that follow them, so every repo there was
# treated as a Dryad dataset.
.real_zip_fetch_members <- get(".zip_fetch_members", envir = asNamespace("metacheck"),
                               inherits = FALSE)
.real_dryad_doi <- get(".dryad_doi", envir = asNamespace("metacheck"), inherits = FALSE)

# Build a files data.frame shaped like repo_check's zip-peek expansion: no
# file_url (an archive-member row has none), but archive_url/archive_member
# instead (see download_repo_files()'s own header comment on this block).
make_archive_member_files <- function() {
  repo <- paste0("https://example.org/repo-test-",
                paste(sample(c(letters, 0:9), 12, TRUE), collapse = ""))
  data.frame(
    repo_url = repo,
    file_name = "member.R",
    file_path = "data/member.R",
    file_url = NA_character_,
    file_size = 100,
    file_location = NA_character_,
    archive_url = paste0(repo, "/archive.zip"),
    archive_member = "member.R",
    paper_id = "p.1",
    stringsAsFactors = FALSE
  )
}

test_that("a repository over max_files_per_repo has no files fetched from its archives either (#699)", {
  # On Lakens/metacheck-download-test (41 files, max_files_per_repo = 20) the
  # repository was reported as "skipped entirely" while the scripts in its zip
  # and tar were fetched: a call given only the archive rows counted 2 files.
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir())
  files <- make_archive_member_files()
  listing <- rbind(files, make_dl_files(sizes = c(100, 100, 100))[, names(files)[1:6]] |>
                     transform(repo_url = files$repo_url, archive_url = NA_character_,
                               archive_member = NA_character_, paper_id = "p.1"))
  called <- FALSE
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) { called <<- TRUE; stop("must not be called") }
  )
  expect_message(expect_warning(
    dl <- download_repo_files(files, repo_listing = listing, max_files_per_repo = 3),
    "holds 4 files, exceeding the 3-file cap"))
  expect_false(called)
  expect_true(is.na(dl$file_location[1]))
  expect_match(attr(dl, "limit_refused")[1], "more than max_files_per_repo (3)", fixed = TRUE)
  expect_equal(nrow(attr(dl, "gated")), 1)

  # within the limit, the member is fetched as before
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) { called <<- TRUE; NULL }
  )
  suppressWarnings(download_repo_files(files, repo_listing = listing, max_files_per_repo = 4))
  expect_true(called)
})

test_that("a failed archive-member fetch is recorded in `failed`, not silently dropped (#429)", {
  # Regression test: download_repo_files()'s archive-member block used to wrap
  # .zip_fetch_members() in tryCatch(..., error = function(e) NULL) and move on
  # with a bare `next` on any failure -- file_location stayed NA with nothing
  # recorded anywhere, for either a thrown error or a per-member ok = FALSE.
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) stop("simulated network failure")
  )
  dl <- download_repo_files(files)
  expect_true(is.na(dl$file_location[1]))
  fa <- attr(dl, "failed")
  expect_equal(nrow(fa), 1)
  expect_match(fa$error, "simulated network failure")
  expect_equal(fa$file_name, "member.R")
})

test_that("a per-member ok=FALSE from .zip_fetch_members is recorded in `failed` (#429)", {
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) {
      data.frame(name = names, path = NA_character_, size = 100, ok = FALSE,
                error = "CRC32 mismatch (corrupt download)", stringsAsFactors = FALSE)
    }
  )
  dl <- download_repo_files(files)
  expect_true(is.na(dl$file_location[1]))
  fa <- attr(dl, "failed")
  expect_equal(nrow(fa), 1)
  expect_match(fa$error, "CRC32 mismatch")
})

test_that("archive members not fetched for lack of time are left out, not failed (#839)", {
  # reported by .zip_fetch_members() when its deadline passed
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) {
      data.frame(name = names, path = NA_character_, size = 100, ok = FALSE,
                 error = metacheck:::.download_time_error)
    }
  )
  dl <- suppressWarnings(suppressMessages(download_repo_files(files)))
  expect_true(is.na(dl$file_location[1]))
  expect_equal(nrow(attr(dl, "failed")), 0)
  expect_match(attr(dl, "limit_refused"), "metacheck.max_download_time", fixed = TRUE)
  expect_match(attr(dl, "gated")$message, "1 file not downloaded")

  # with no time left, the archive is not asked for at all
  withr::local_options(metacheck.max_download_time = 0)
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  local_mocked_bindings(
    .zip_fetch_members = function(...) stop("the archive should not be asked for")
  )
  dl <- suppressWarnings(suppressMessages(download_repo_files(files)))
  expect_true(is.na(dl$file_location[1]))
  expect_equal(nrow(attr(dl, "failed")), 0)
  expect_match(attr(dl, "limit_refused"), "metacheck.max_download_time", fixed = TRUE)
})

test_that("the members of a large archive are given their order of use, with a time limit (#839)", {
  repo <- paste0("https://example.org/repo-test-", paste(sample(c(letters, 0:9), 12, TRUE), collapse = ""))
  files <- data.frame(
    repo_url = repo,
    file_name = c(sprintf("img%03d.png", 1:118), "data.csv", "analysis.R"),
    file_url = NA_character_,
    file_size = 100,
    file_location = NA_character_,
    archive_url = paste0(repo, "/archive.zip"),
    paper_id = "p.1"
  )
  files$file_path <- files$file_name
  files$archive_member <- files$file_name
  unlink(metacheck:::.repo_cache_subdir(repo, cache = FALSE), recursive = TRUE)
  given <- list()
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ..., priority = NULL) {
      given[[length(given) + 1L]] <<- list(names = names, priority = priority)
      dir.create(dest, recursive = TRUE, showWarnings = FALSE)
      for (nm in names) writeBin(raw(100), file.path(dest, nm))
      data.frame(name = names, path = file.path(dest, names), size = 100, ok = TRUE,
                 error = NA_character_)
    }
  )
  dl <- suppressWarnings(suppressMessages(download_repo_files(files)))
  # one request for all members, with the order for the ranges
  expect_length(given, 1)
  order_of <- stats::setNames(given[[1]]$priority, given[[1]]$names)
  expect_equal(order_of[["analysis.R"]], 1L)
  expect_equal(order_of[["data.csv"]], 2L)
  expect_equal(unique(unname(order_of[grepl("png$", names(order_of))])), 3L)
  expect_equal(sum(!is.na(dl$file_location)), 120)

  # without a time limit, no order is given
  withr::local_options(metacheck.max_download_time = Inf)
  unlink(metacheck:::.repo_cache_subdir(repo, cache = FALSE), recursive = TRUE)
  given <- list()
  dl <- suppressWarnings(suppressMessages(download_repo_files(files)))
  expect_length(given, 1)
  expect_null(given[[1]]$priority)
  expect_equal(sum(!is.na(dl$file_location)), 120)
})

test_that("a member the archive no longer holds is recorded in `failed`", {
  # .zip_fetch_members() gives rows only for the names it finds in the
  # archive; a listed member that was no longer there was left out without
  # any record
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) {
      data.frame(name = character(0), path = character(0), size = numeric(0),
                 ok = logical(0), error = character(0))
    }
  )
  dl <- download_repo_files(files)
  expect_true(is.na(dl$file_location[1]))
  fa <- attr(dl, "failed")
  expect_equal(nrow(fa), 1)
  expect_equal(fa$file_name, "member.R")
  expect_match(fa$error, "not found in the archive")
})

test_that(".dataverse_guestbook_hint names a guestbook, and nothing else", {
  answer <- function(txt) httr2::response(status_code = 400, body = charToRaw(txt))
  expect_match(
    metacheck:::.dataverse_guestbook_hint(answer(
      '{"status":"ERROR","message":"You may not download this file without the required Guestbook response for guestbookID 270."}')),
    "guestbook form")
  expect_equal(metacheck:::.dataverse_guestbook_hint(answer('{"status":"ERROR","message":"Bad request"}')), "")
  expect_equal(metacheck:::.dataverse_guestbook_hint(httr2::response(status_code = 400)), "")
})

test_that("a restricted file is not requested", {
  repo <- paste0("https://example.org/repo-test-", paste(sample(c(letters, 0:9), 12, TRUE), collapse = ""))
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
  files <- data.frame(
    repo_url = repo, file_name = "closed.csv", file_path = "closed.csv",
    file_url = paste0(repo, "/closed.csv"), file_size = 100,
    file_location = NA_character_, file_restricted = TRUE
  )
  local_mocked_bindings(
    req_perform = function(...) stop("must not be requested"),
    .package = "httr2"
  )
  dl <- download_repo_files(files)
  expect_true(is.na(dl$file_location[1]))
  expect_equal(nrow(attr(dl, "failed")), 0)
})

test_that("an archive member without a size is recorded in `failed`, not silently dropped", {
  files <- make_archive_member_files()
  files$file_size <- NA_real_
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) stop("must not be called")
  )
  dl <- download_repo_files(files)
  expect_true(is.na(dl$file_location[1]))
  fa <- attr(dl, "failed")
  expect_equal(nrow(fa), 1)
  expect_equal(fa$file_name, "member.R")
  expect_match(fa$error, "no size")
})

test_that("an archive member saved by an earlier run is not fetched again (#561)", {
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) {
      path <- file.path(dest, names)
      writeBin(raw(100), path)
      data.frame(name = names, path = path, size = 100, ok = TRUE, error = NA_character_)
    }
  )
  first <- download_repo_files(files)
  expect_equal(file.size(first$file_location), 100)

  # the saved file is used as it is
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) stop("fetched again")
  )
  second <- download_repo_files(files)
  expect_equal(second$file_location, first$file_location)
  expect_equal(nrow(attr(second, "failed")), 0)

  # a saved file of the wrong size is not trusted
  writeBin(raw(10), first$file_location)
  third <- download_repo_files(files)
  expect_match(attr(third, "failed")$error, "fetched again")
})

test_that("archive members share one budget per repository with its other files (#698)", {
  # three archives of three 300,000-byte members under a 1 MB budget: each
  # archive had its own budget, so all 9 members were fetched
  repo <- paste0("https://example.org/repo-698-", paste(sample(c(letters, 0:9), 10, TRUE), collapse = ""))
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
  g <- expand.grid(a = 1:3, m = 1:3)
  files <- data.frame(
    repo_url = repo, file_name = sprintf("m%d_%d.csv", g$a, g$m),
    file_path = sprintf("arc%d.zip/m%d_%d.csv", g$a, g$a, g$m),
    file_url = NA_character_, file_size = 300000, file_location = NA_character_,
    archive_url = sprintf("%s/arc%d.zip", repo, g$a),
    archive_member = sprintf("m%d_%d.csv", g$a, g$m), paper_id = "p", stringsAsFactors = FALSE)
  fetched <- character(0)
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) {
      fetched <<- c(fetched, names)
      path <- file.path(dest, names)
      for (p in path) writeBin(raw(300000), p)
      data.frame(name = names, path = path, size = 300000, ok = TRUE, error = NA_character_)
    }
  )
  expect_message(suppressWarnings(first <- download_repo_files(files, max_download_size = 1)),
                 "Repository .* exceeds the 1 MB per-repository budget: fetched archive members up to the cap .*, 6 members omitted")
  expect_length(fetched, 3)
  expect_equal(sum(!is.na(first$file_location)), 3)

  # a second call counts the saved members first and fetches nothing new
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) stop("fetched again")
  )
  second <- suppressWarnings(suppressMessages(download_repo_files(files, max_download_size = 1)))
  expect_equal(nrow(attr(second, "failed")), 0)
  expect_equal(second$file_location, first$file_location)

  # a file with its own address shares the budget: the members kept
  # (900,000 bytes) leave no room for 200,000 bytes more
  own <- data.frame(repo_url = repo, file_name = "own.csv", file_path = "own.csv",
                    file_url = paste0(repo, "/own.csv"), file_size = 200000,
                    file_location = NA_character_, archive_url = NA_character_,
                    archive_member = NA_character_, paper_id = "p", stringsAsFactors = FALSE)
  expect_message(suppressWarnings(third <- download_repo_files(rbind(files, own), max_download_size = 1)),
                 "downloaded files up to the cap .*, 1 file omitted")
  expect_true(is.na(third$file_location[10]))
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
})

test_that("one choice of files per repository holds across calls, in any order (#699)", {
  withr::local_options(metacheck.repo_cache.session_dir = withr::local_tempdir())
  mb <- 1024 * 1024
  files <- make_dl_files(sizes = c(3000, 3000, 3000, 500))
  files$file_name <- c("d1.csv", "d2.csv", "d3.csv", "analysis.R")
  files$file_path <- paste0("x/", files$file_name)
  # the three data files fit the budget, but not with the script as well
  budget <- (sum(files$file_size[1:3]) + 10) / mb
  dir <- metacheck:::.repo_cache_subdir(files$repo_url[1], cache = FALSE)

  # data_check first, asking for the data files only: the script's place is
  # kept, so the largest data file is left out
  dl1 <- suppressMessages(suppressWarnings(
    download_repo_files(files[1:3, ], max_download_size = budget, repo_listing = files)))
  expect_equal(is.na(dl1$file_location), c(FALSE, FALSE, TRUE))
  expect_match(attr(dl1, "limit_refused")[3], "budget for its repository", fixed = TRUE)

  # code_check next: the script still fits
  dl2 <- download_repo_files(files[4, ], max_download_size = budget, repo_listing = files)
  expect_false(is.na(dl2$file_location))

  # asking again for everything adds nothing; the folder stays within the budget
  dl3 <- suppressMessages(suppressWarnings(
    download_repo_files(files, max_download_size = budget, repo_listing = files)))
  expect_true(is.na(dl3$file_location[3]))
  expect_lte(metacheck:::.repo_disk_bytes(dir), budget * mb)

  # without the listing, the first call took all three data files, and the
  # script did not fit afterwards
  files2 <- make_dl_files(sizes = c(3000, 3000, 3000, 500))
  files2$file_name <- files$file_name
  files2$file_path <- files$file_path
  dl4 <- download_repo_files(files2[1:3, ], max_download_size = budget)
  expect_true(all(!is.na(dl4$file_location)))
  dl5 <- suppressMessages(suppressWarnings(
    download_repo_files(files2[4, ], max_download_size = budget)))
  expect_true(is.na(dl5$file_location))
})

test_that("what a repository's folder already holds counts for its budget (#699)", {
  withr::local_options(metacheck.repo_cache.session_dir = withr::local_tempdir())
  files <- make_dl_files(sizes = c(1000))
  dir <- metacheck:::.repo_cache_subdir(files$repo_url[1], cache = FALSE)
  dir.create(dir, recursive = TRUE)
  writeBin(raw(5000), file.path(dir, "from_an_earlier_call.bin"))
  dl <- suppressMessages(suppressWarnings(
    download_repo_files(files, max_download_size = 5500 / 1024^2)))
  expect_true(is.na(dl$file_location))
  dl <- download_repo_files(files, max_download_size = 7000 / 1024^2)
  expect_false(is.na(dl$file_location))
})

test_that(".repo_disk_bytes() counts an archive and the files unpacked from it (#699)", {
  dir <- withr::local_tempdir()
  # both are on disk: osf.io/nugzb held 61 MB under a 50 MB budget when the
  # files unpacked from a 7.1 MB zip were left out
  writeBin(raw(100), file.path(dir, "a.zip"))
  dir.create(file.path(dir, "a.zip.contents", "sub"), recursive = TRUE)
  writeBin(raw(1000), file.path(dir, "a.zip.contents", "sub", "x.csv"))
  # members fetched one by one, without a copy of their archive, count
  dir.create(file.path(dir, ".archive_members", "b.zip.contents"), recursive = TRUE)
  writeBin(raw(50), file.path(dir, ".archive_members", "b.zip.contents", "y.csv"))
  expect_equal(metacheck:::.repo_disk_bytes(dir), 1150)
  expect_equal(metacheck:::.repo_disk_bytes(file.path(dir, "absent")), 0)
})

test_that("files of unknown size together stay within what is left of the budget (#699)", {
  withr::local_options(metacheck.repo_cache.session_dir = withr::local_tempdir())
  local_mocked_bindings(.remote_size = function(...) NA_real_)
  files <- make_dl_files(sizes = c(3000, 3000))
  files$file_size <- NA_real_
  # each one alone fits the budget, both together do not
  dl <- suppressMessages(download_repo_files(files, max_download_size = 4000 / 1024^2))
  expect_equal(sum(!is.na(dl$file_location)), 1)
  expect_match(stats::na.omit(attr(dl, "limit_refused")), "budget for its repository",
               fixed = TRUE)
})

test_that(".budget_counted() counts the kinds of files the checks download (#699)", {
  listing <- data.frame(
    repo_url = "r",
    file_name = c("a.R", "b.csv", "c.sav", "README.md", "codebook.pdf", "notes.txt",
                  "run.iqdat", "out.spv", "report.html", "data.zip", "photo.png",
                  "paper.pdf", "talk.mp4", "lib.R"),
    file_path = c("a.R", "b.csv", "c.sav", "README.md", "codebook.pdf", "notes.txt",
                  "run.iqdat", "out.spv", "report.html", "data.zip", "photo.png",
                  "paper.pdf", "talk.mp4", "renv/library/lib.R"))
  expect_equal(metacheck:::.budget_counted(listing),
               c(rep(TRUE, 10), FALSE, FALSE, FALSE, FALSE))
  expect_equal(metacheck:::.budget_counted(listing[0, ]), logical(0))
  # code and documentation come first, then tables, output files and code no
  # check reads, such as JavaScript (#920)
  expect_equal(metacheck:::.budget_group(listing),
               c(1, 2, 2, 1, 1, 3, 3, 2, 3, 3, 0, 0, 0, 0))
  js <- data.frame(repo_url = "r", file_name = "task.js", file_path = "task.js")
  expect_equal(metacheck:::.budget_group(js), 2)
  expect_equal(metacheck:::.budget_group(listing[0, ]), integer(0))
})

test_that("files in folders of installed software do not count for the budget (#920)", {
  listing <- data.frame(
    repo_url = "https://github.com/a/b",
    file_name = c("a.R", "index.js", "package.json", "README.md", "mod.py", "b.csv"),
    file_path = c("a.R", "exp/node_modules/x/index.js", "exp/node_modules/x/package.json",
                  "node_modules/README.md", "env/site-packages/mod.py", "node_modules_data/b.csv"))
  expected <- c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE)
  expect_equal(metacheck:::.budget_counted(listing), expected)
  # also when the authors' code will be run, which needs nearly every file
  withr::local_options(metacheck.download_for_run = TRUE)
  expect_equal(metacheck:::.budget_counted(listing), expected)
  expect_equal(metacheck:::.run_download_want(listing), expected)
})

test_that("code is chosen before tables and tables before the rest, whatever their size (#920)", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir())
  files <- make_dl_files(sizes = c(100, 200, 3000, 4000, 9000))
  # the smallest files are texts, the largest is a script
  files$file_name <- c("t1.txt", "t2.txt", "small.csv", "large.csv", "analysis.R")
  files$file_path <- files$file_name
  chosen <- function(kb) {
    st <- metacheck:::.repo_budget(files$repo_url[1], files, max_download_size = kb / 1024)
    files$file_name[metacheck:::.budget_row_key(files) %in% st$pick]
  }
  # what is left after the script holds the smallest text, not a table
  expect_equal(chosen(9), c("t1.txt", "analysis.R"))
  # the smaller table first; the texts fill what is left
  expect_equal(chosen(12.5), c("t1.txt", "t2.txt", "small.csv", "analysis.R"))
  expect_equal(chosen(100), files$file_name)
  # a script larger than the whole budget leaves the room to the others
  expect_equal(chosen(8), files$file_name[1:4])

  # the script is downloaded although every other file is asked for first
  dl <- suppressWarnings(suppressMessages(
    download_repo_files(files[1:4, ], max_download_size = 9 / 1024, repo_listing = files)))
  expect_equal(is.na(dl$file_location), c(FALSE, TRUE, TRUE, TRUE))
  dl <- suppressWarnings(suppressMessages(
    download_repo_files(files, max_download_size = 9 / 1024, repo_listing = files)))
  expect_false(is.na(dl$file_location[5]))
})

test_that("a successful archive-member fetch still populates file_location (#429)", {
  # Guards the happy path against the same change: a real ok = TRUE row must
  # still set file_location, not get swept into `failed`.
  files <- make_archive_member_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  extracted <- tempfile()
  writeLines("ok", extracted)

  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ...) {
      data.frame(name = names, path = extracted, size = 100, ok = TRUE,
                error = NA_character_, stringsAsFactors = FALSE)
    }
  )
  dl <- download_repo_files(files)
  expect_equal(dl$file_location[1], extracted)
  expect_equal(nrow(attr(dl, "failed")), 0)
})

# Captured as plain top-level code (not inside test_that()) so it runs
# unconditionally before the mock below, with no dependency on any
# defer/frame-exit machinery -- see the comment on the restore line below.
.real_req_perform <- get("req_perform", envir = asNamespace("httr2"), inherits = FALSE)

test_that(".download_one applies a size-scaled req_timeout, not an unbounded req_perform", {
  # Regression test for a real production hang (confirmed live 2026-09-07,
  # Cooper corpus rerun): req_perform() had no timeout of its own, so a
  # connection the remote accepted but then stalled mid-transfer blocked
  # indefinitely (near-zero CPU, one ESTABLISHED socket, no data, no error --
  # the same failure mode .download_zip_to_cache() had before ITS deadline
  # fix, just via the plain blocking req_perform() path instead of a manual
  # read loop). req_timeout() lets curl abort a stalled connection so it
  # becomes an ordinary httr2 error req_retry() can act on.
  #
  # local_mocked_bindings()'s own cleanup is NOT trusted here: confirmed live
  # 2026-09-12 (testthat 3.3.2 / withr 3.0.3 / httr2 1.3.0) that its deferred
  # restore of req_perform silently does not take effect, even though a plain
  # on.exit()/withr::defer() canary in the same block DOES fire -- the
  # deferred call runs, but this specific assignInNamespace() restore inside
  # it does not stick. req_perform_sequential() (the path every later
  # download in this file takes, since TESTTHAT == "true") calls req_perform()
  # internally, so a leaked mock here breaks every later real download in this
  # file with "stop before any real request". Belt-and-suspenders fix:
  # restore explicitly, as plain top-level code immediately after this
  # test_that() call below -- that runs unconditionally.
  captured <- NULL
  local_mocked_bindings(
    req_perform = function(req, ...) {
      captured <<- req
      stop("stop before any real request -- only inspecting req$options")
    },
    .package = "httr2"
  )

  # Small file: the caller's own 60s floor wins.
  tryCatch(
    metacheck:::.download_one("https://example.org/a.csv", tempfile(),
                              expected_bytes = 1024),
    error = function(e) NULL)
  expect_equal(captured$options$timeout_ms, 60000)

  # Large file (500MB at the 200KB/s floor is ~2560s): the size-derived value
  # must win over the 60s default.
  tryCatch(
    metacheck:::.download_one("https://example.org/big.csv", tempfile(),
                              expected_bytes = 500 * 1024 * 1024),
    error = function(e) NULL)
  expect_equal(captured$options$timeout_ms,
              (500 * 1024 * 1024) / (200 * 1024) * 1000)
})
# See the comment inside the test above: force req_perform back to the real
# httr2 implementation regardless of whether local_mocked_bindings() already
# did so, since it is not reliable for this specific binding here.
assignInNamespace("req_perform", .real_req_perform, ns = "httr2")

# Captured as plain top-level code (not inside test_that()) so it runs
# unconditionally before the mock below, with no dependency on any
# defer/frame-exit machinery -- see the comment on the restore line below.
.real_req_perform_parallel <- get("req_perform_parallel", envir = asNamespace("httr2"),
                                  inherits = FALSE)

test_that(".download_many_parallel applies a size-scaled req_timeout per request", {
  # Same fix as .download_one() above, for the parallel path -- more urgent
  # there, since a stalled connection blocks every OTHER request in the same
  # parallel batch, not just its own.
  #
  # local_mocked_bindings()'s own cleanup is NOT trusted here: confirmed live
  # 2026-09-12 (in this exact testthat 3.3.2 / withr 3.0.3 / httr2 1.3.0
  # combination) that its deferred restore of req_perform_parallel silently
  # does not take effect -- get()-ing the binding right after this test_that()
  # block still returns the mock, even though a plain on.exit()/withr::defer()
  # canary in the same block DOES fire, so the deferred call itself runs but
  # this specific assignInNamespace() restore inside it does not stick. Every
  # later test in this file that goes through .download_many_parallel() while
  # this leaked mock is in place fails with "stop before any real request".
  # Belt-and-suspenders fix: restore explicitly, as plain top-level code
  # immediately after this test_that() call below -- that runs
  # unconditionally, with no dependency on any defer/frame-exit machinery.
  captured <- list()
  local_mocked_bindings(
    req_perform_parallel = function(reqs, ...) {
      captured <<- reqs
      stop("stop before any real request -- only inspecting req$options")
    },
    .package = "httr2"
  )
  withr::local_envvar(TESTTHAT = "false")  # use the parallel path, not sequential

  tryCatch(
    metacheck:::.download_many_parallel(
      c("https://example.org/a.csv", "https://example.org/big.csv"),
      c(tempfile(), tempfile()),
      expected_size = c(1024, 500 * 1024 * 1024)),
    error = function(e) NULL)

  expect_equal(captured[[1]]$options$timeout_ms, 60000)
  expect_equal(captured[[2]]$options$timeout_ms,
              (500 * 1024 * 1024) / (200 * 1024) * 1000)
})
# See the comment inside the test above: force req_perform_parallel back to
# the real httr2 implementation regardless of whether local_mocked_bindings()
# already did so, since it is not reliable for this specific binding here.
assignInNamespace("req_perform_parallel", .real_req_perform_parallel, ns = "httr2")

test_that("cache paths are stable and per-repo", {
  a <- metacheck:::.repo_cache_subdir("https://osf.io/abc")
  b <- metacheck:::.repo_cache_subdir("https://osf.io/abc")
  cc <- metacheck:::.repo_cache_subdir("https://osf.io/xyz")
  expect_equal(a, b)          # stable
  expect_false(a == cc)       # distinct repos differ
})

test_that("repo_cache_clear removes cached files and reports freed space", {
  # Isolate from the real user cache so size checks are hermetic.
  withr::local_options(metacheck.repo_cache.dir = withr::local_tempdir())
  # Download two small files (cache = TRUE → persistent cache), then clear one
  # repo, then everything.
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100,
                            cache = TRUE)
  expect_true(all(file.exists(dl$file_location)))
  before <- repo_cache_size()
  expect_gt(before, 0)

  # Targeted clear: only this repo's subdir is removed.
  expect_message(
    freed <- repo_cache_clear(files$repo_url[1]),
    "Cleared 1 cached repository")
  expect_gt(freed, 0)
  expect_false(dir.exists(metacheck:::.repo_cache_subdir(files$repo_url[1])))
  expect_false(any(file.exists(dl$file_location)))

  # Clearing a now-absent repo frees nothing and does not error.
  expect_equal(suppressMessages(repo_cache_clear(files$repo_url[1])), 0)
})

test_that("repo_cache_clear() with no args empties the whole cache", {
  withr::local_options(metacheck.repo_cache.dir = withr::local_tempdir())
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  download_repo_files(files, max_file_size = 10, max_download_size = 100,
                      cache = TRUE)
  expect_gt(repo_cache_size(), 0)

  freed <- suppressMessages(repo_cache_clear())
  expect_gt(freed, 0)
  # The root is not recreated: an empty folder is not left behind, and the
  # downloads create their own folders.
  expect_false(dir.exists(repo_cache_dir()))
  expect_equal(repo_cache_size(), 0)
})

test_that("cache = TRUE notice is printed once per session; cache = FALSE stays silent", {
  withr::local_options(metacheck.repo_cache.notified = NULL,
                       metacheck.repo_cache.dir = withr::local_tempdir())
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  # First persistent-cache download announces the cache + how to clear it.
  expect_message(
    download_repo_files(files, max_file_size = 10, max_download_size = 100,
                        cache = TRUE),
    "repo_cache_clear\\(\\)")

  # A second download does not repeat it (flag is set).
  files2 <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files2$repo_url[1]), recursive = TRUE)
  msgs <- character(0)
  withCallingHandlers(
    download_repo_files(files2, max_file_size = 10, max_download_size = 100,
                        cache = TRUE),
    message = function(m) msgs <<- c(msgs, conditionMessage(m)))
  expect_false(any(grepl("repo_cache_clear", msgs)))
})

test_that("cache = FALSE downloads to a temp dir and never touches the persistent cache", {
  withr::local_options(metacheck.repo_cache.notified = NULL,
                       metacheck.repo_cache.dir = withr::local_tempdir(),
                       metacheck.repo_cache.session_dir = NULL)
  files <- make_dl_files()

  # No cache-location notice for a non-persistent download.
  msgs <- character(0)
  dl <- withCallingHandlers(
    download_repo_files(files, max_file_size = 10, max_download_size = 100),
    message = function(m) msgs <<- c(msgs, conditionMessage(m)))
  expect_false(any(grepl("repo_cache_clear", msgs)))

  # Files were fetched, but into the session temp dir — not the persistent cache.
  expect_true(all(file.exists(dl$file_location)))
  expect_equal(repo_cache_size(), 0)
  session_dir <- getOption("metacheck.repo_cache.session_dir")
  expect_true(all(startsWith(normalizePath(dl$file_location),
                             normalizePath(session_dir))))
})

test_that("zip timeout is passed to zip transport", {
  files <- data.frame(
    repo_url = "https://github.com/owner/repo-timeout",
    file_name = "a.csv",
    file_path = "a.csv",
    file_url = "https://raw.githubusercontent.com/owner/repo/main/a.csv",
    file_size = 1024,
    file_location = NA_character_,
    stringsAsFactors = FALSE
  )
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    github_repo = function(repo) "owner/repo",
    # A listed (small) file size gives the archive an estimate within budget,
    # so the zip transport path -- which forwards zip_timeout_s -- actually runs.
    .download_zip_to_cache = function(files, row_idx, zip_url, strip_dir,
                                      req_func, timeout_s, max_bytes = Inf,
                                      skip_on_api_limit = FALSE,
                                      expected_bytes = NA_real_) {
      expect_equal(timeout_s, 7)
      files$file_location[row_idx] <- files$.cache_path[row_idx]
      files
    },
    .package = "metacheck"
  )

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100,
                            zip_timeout_s = 7)
  expect_false(is.na(dl$file_location[1]))
})

test_that(".zip_timeout_for_size scales the timeout up for a large expected transfer", {
  # Regression test: a fixed timeout_s is either needlessly short for a
  # large, honestly-slow archive or needlessly long for a small stalled one
  # -- confirmed live against a real ~65MB OSF Waterbutler zip that
  # transferred at ~2.2MB/s before the underlying connection stalled
  # entirely (a fixed 120s timeout would have let that same rate look
  # "fine" for a tiny archive while cutting off a large, merely-slow one at
  # the same wall-clock point).
  fn <- metacheck:::.zip_timeout_for_size

  # NA/unknown/zero expected_bytes: caller's timeout_s passed through as-is.
  expect_equal(fn(120, NA_real_), 120)
  expect_equal(fn(120, 0), 120)
  expect_equal(fn(120, -5), 120)

  # A small transfer: the caller's own timeout_s must win (200KB/s makes
  # 1024 bytes trivially fast).
  expect_equal(fn(10, 1024), 10)

  # A large transfer (500MB at a 200KB/s floor is ~2560s): the size-derived
  # value must win over a much smaller caller timeout_s.
  expected_bytes <- 500 * 1024 * 1024
  got <- fn(10, expected_bytes)
  expect_gt(got, 10)
  expect_equal(got, expected_bytes / (200 * 1024))

  # A custom, faster assumed rate scales the result down proportionally.
  expect_equal(fn(10, expected_bytes, min_bytes_per_s = 1024 * 1024),
              expected_bytes / (1024 * 1024))
})

test_that("a GitHub archive is downloaded with a limit of 2x the budget", {
  # Issue #424: GitHub's zipball reports no size, so it used to be downloaded
  # with no byte limit at all. It is now limited like Dryad's archive.
  files <- data.frame(
    repo_url = "https://github.com/owner/repo-cap",
    file_name = "a.csv",
    file_path = "a.csv",
    file_url = "https://raw.githubusercontent.com/owner/repo/main/a.csv",
    file_size = 1024,
    file_location = NA_character_,
    stringsAsFactors = FALSE
  )
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  cap <- NA_real_
  local_mocked_bindings(
    github_repo = function(repo) "owner/repo",
    .download_zip_to_cache = function(files, row_idx, zip_url, strip_dir,
                                      req_func, timeout_s, max_bytes = Inf,
                                      skip_on_api_limit = FALSE,
                                      expected_bytes = NA_real_) {
      cap <<- max_bytes
      files$file_location[row_idx] <- files$.cache_path[row_idx]
      files
    },
    .package = "metacheck"
  )

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_equal(cap, 2 * 100 * 1024 * 1024)
  expect_false(is.na(dl$file_location[1]))
})

test_that("a GitHub archive with no listed sizes, or too large, is not used", {
  # No whole-repository archive reports its size, so the size is estimated
  # from the listed file sizes. With none listed there is no estimate, and an
  # estimate above 2x the budget is refused: both go file by file instead.
  make_files <- function(size, repo) data.frame(
    repo_url = repo,
    file_name = paste0(letters[seq_along(size)], ".csv"),
    file_path = paste0(letters[seq_along(size)], ".csv"),
    file_url = sprintf("https://raw.githubusercontent.com/owner/repo/main/%s.csv",
                       letters[seq_along(size)]),
    file_size = size,
    file_location = NA_character_,
    stringsAsFactors = FALSE
  )

  fallback_n <- 0L
  local_mocked_bindings(
    github_repo = function(repo) "owner/repo",
    # A file whose size is unknown is sized on the spot; report it as 1 KB so
    # the per-repository budget lets it through to the download step.
    .remote_size = function(url) 1024,
    .download_zip_to_cache = function(...) {
      stop("the archive should not be used")
    },
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      fallback_n <<- fallback_n + 1L
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )

  files <- make_files(NA_real_, "https://github.com/owner/repo-unsized")
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  expect_message(
    dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100),
    "archive size unknown")
  expect_false(is.na(dl$file_location[1]))

  # A 0.5 MB wanted file next to a 5 MB file the per-file cap skips: the
  # archive would still hold both (5.5 MB), over 2x the 1 MB budget.
  files <- make_files(c(0.5, 5) * 1024 * 1024, "https://github.com/owner/repo-toolarge")
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  expect_message(
    dl <- download_repo_files(files, max_file_size = 1, max_download_size = 1),
    "exceeds 2x the 1 MB budget")
  expect_false(is.na(dl$file_location[1]))
  expect_equal(fallback_n, 2L)
})

# Dryad's zip-vs-file-by-file threshold is quota-aware, unlike every other
# host's (see repo-download.R's own comment on quota_worth_it for the full
# rationale: Dryad's zip downloads are throttled to 100/day per IP,
# file downloads to 500/day -- 5x more headroom -- so a small dataset should
# route through the file-by-file path even though the plain request-count
# logic alone would pick zip.
test_that("Dryad datasets with few files skip zip even when a plain request-count check would use it", {
  files <- data.frame(
    repo_url = rep("https://doi.org/10.5061/dryad.testquota1", 3),
    file_name = c("a.csv", "b.csv", "c.csv"),
    file_path = c("a.csv", "b.csv", "c.csv"),
    file_url = c("https://datadryad.org/api/v2/files/1/download",
                 "https://datadryad.org/api/v2/files/2/download",
                 "https://datadryad.org/api/v2/files/3/download"),
    file_size = c(1024, 1024, 1024),
    file_location = NA_character_,
    stringsAsFactors = FALSE
  )
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  zip_called <- FALSE
  local_mocked_bindings(
    .dryad_doi = function(x) "10.5061/dryad.testquota1",
    # The listed sizes (3 KB in total) pass the size gate -- confirms the skip
    # is because of the file-count quota gate, not a size issue.
    .download_zip_to_cache = function(...) {
      zip_called <<- TRUE
      stop("zip transport should not be called for a 3-file Dryad dataset")
    },
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeLines("x", dest)
      NA_character_
    },
    .package = "metacheck"
  )

  expect_message(
    dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100),
    "only 3 files wanted"
  )
  expect_false(zip_called)
  expect_true(all(!is.na(dl$file_location)))
})

test_that("Dryad datasets with enough files still use zip", {
  n <- 16
  files <- data.frame(
    repo_url = rep("https://doi.org/10.5061/dryad.testquota2", n),
    file_name = paste0("f", seq_len(n), ".csv"),
    file_path = paste0("f", seq_len(n), ".csv"),
    file_url = sprintf("https://datadryad.org/api/v2/files/%d/download", seq_len(n)),
    file_size = rep(1024, n),
    file_location = NA_character_,
    stringsAsFactors = FALSE
  )
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  local_mocked_bindings(
    .dryad_doi = function(x) "10.5061/dryad.testquota2",
    .download_zip_to_cache = function(files, row_idx, zip_url, strip_dir,
                                      req_func, timeout_s, max_bytes = Inf,
                                      skip_on_api_limit = FALSE,
                                      expected_bytes = NA_real_) {
      files$file_location[row_idx] <- files$.cache_path[row_idx]
      files
    },
    .package = "metacheck"
  )

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_true(all(!is.na(dl$file_location)))
})

test_that("a row without repo_url and a stale location do not break the Dryad zip (U74)", {
  # a row with repo_url NA made the zip gate NA, which stopped the call for
  # 13-50 wanted files; a wanted row with an out-of-date file_location
  # counted as delivered although the zip did not write it, so it was never
  # fetched
  n <- 16
  repo <- "https://doi.org/10.5061/dryad.u74test"
  files <- data.frame(
    repo_url = c(rep(repo, n), NA),
    file_name = paste0("f", seq_len(n + 1), ".csv"),
    file_path = paste0("f", seq_len(n + 1), ".csv"),
    file_url = sprintf("https://datadryad.org/api/v2/files/%d/download", seq_len(n + 1)),
    file_size = rep(1024, n + 1),
    file_location = c("C:/old/stale/f1.csv", rep(NA_character_, n)),
    stringsAsFactors = FALSE)
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
  fetched <- character(0)
  local_mocked_bindings(
    .dryad_doi = function(x) if (is.na(x)) NA_character_ else "10.5061/dryad.u74test",
    .download_zip_to_cache = function(files, row_idx, ...) {   # delivers all but f1
      w <- row_idx[files$file_name[row_idx] != "f1.csv"]
      files$file_location[w] <- files$.cache_path[w]
      files
    },
    .download_one = function(url, dest, ...) {
      fetched <<- c(fetched, url); NA_character_
    },
    .download_many_parallel = function(urls, dests, ...) {
      fetched <<- c(fetched, urls); rep(NA_character_, length(urls))
    },
    .package = "metacheck"
  )
  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_true(any(grepl("/files/1/download", fetched)))
  expect_false(identical(dl$file_location[1], "C:/old/stale/f1.csv"))
})
assignInNamespace(".dryad_doi", .real_dryad_doi, ns = "metacheck")

test_that(".download_many_parallel reports HTTP errors and retries a truncated download", {
  # Real (non-mocked) file:// downloads, exercising the actual success path,
  # HTTP-status-derived failure path, and expected_size mismatch -> retry path.
  # Deliberately placed before any test that mocks .download_many_parallel
  # itself (see the routing test below), so this always calls the real
  # implementation regardless of local_mocked_bindings() cleanup ordering.
  d1 <- tempfile(fileext = ".csv"); writeLines("a,b\n1,2", d1)
  ok_url <- paste0("file:///", gsub("\\\\", "/", d1))
  bad_url <- "file:///nonexistent/never/there.csv"

  tmp <- withr::local_tempdir()
  dests <- file.path(tmp, c("ok.csv", "bad.csv"))

  errs <- .download_many_parallel(c(ok_url, bad_url), dests)
  expect_true(is.na(errs[1]))
  expect_true(file.exists(dests[1]))
  expect_false(is.na(errs[2]))
  expect_false(file.exists(dests[2]))

  # expected_size mismatch is treated as a truncated download: retried once,
  # and since the retried fetch reports the same (correct, but "wrong" per the
  # bogus expected_size) byte count again, it is reported as truncated rather
  # than silently accepted -- proves the size check is load-bearing, not
  # decorative.
  real_size <- file.size(d1)
  errs2 <- .download_many_parallel(ok_url, file.path(tmp, "ok2.csv"),
                                   expected_size = real_size + 1)
  expect_true(grepl("^truncated \\(", errs2))
})

test_that("an empty or partial download is not left at the cache path (U75, U203)", {
  # an empty response left a 0-byte file, and a stopped download a partial
  # one, which the next run's file.exists() check reused as the file
  empty <- tempfile(fileext = ".csv"); file.create(empty)
  full  <- tempfile(fileext = ".csv"); writeLines("a,b\n1,2", full)
  url <- function(p) paste0("file:///", gsub("\\\\", "/", p))
  tmp <- withr::local_tempdir()

  expect_equal(.download_one(url(empty), file.path(tmp, "e1.csv")), "empty response")
  expect_equal(.download_many_parallel(url(empty), file.path(tmp, "e2.csv")), "empty response")
  expect_true(is.na(.download_one(url(full), file.path(tmp, "f1.csv"))))
  expect_true(is.na(.download_many_parallel(url(full), file.path(tmp, "f2.csv"))))
  # only the complete files, and no ".part" files
  expect_setequal(list.files(tmp), c("f1.csv", "f2.csv"))
})

test_that("osfstorage and Zenodo file-by-file rows use the parallel path, others don't", {
  # OSF and Zenodo have no archive route (issue #424), so every row goes to
  # the file-by-file section. Routing within it must be decided per FILE
  # (provider / file_url),
  # not per repo -- an osfstorage row and a Zenodo row should both reach
  # .download_many_parallel(), while a same-repo non-osfstorage row (e.g. a
  # Dropbox add-on file living in an OSF node) must still go through
  # .download_one(), because only the first two have been verified not to need
  # .download_one()'s per-host throttle.
  files <- data.frame(
    repo_url = c("https://osf.io/abcde", "https://osf.io/abcde",
                "https://doi.org/10.5281/zenodo.123456"),
    file_name = c("a.csv", "b.csv", "c.csv"),
    file_path = c("a.csv", "b.csv", "c.csv"),
    file_url = c(
      "https://files.osf.io/v1/resources/abcde/providers/osfstorage/a.csv",
      "https://files.osf.io/v1/resources/abcde/providers/dropbox/b.csv",
      "https://zenodo.org/api/records/123456/files/c.csv/content"
    ),
    file_size = c(1024, 1024, 1024),
    file_location = rep(NA_character_, 3),
    stringsAsFactors = FALSE
  )
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[3]), recursive = TRUE)

  parallel_urls <- character(0)
  sequential_urls <- character(0)
  local_mocked_bindings(
    .download_many_parallel = function(urls, dests, expected_size = NA_real_,
                                       skip_on_api_limit = FALSE) {
      parallel_urls <<- c(parallel_urls, urls)
      for (d in dests) { dir.create(dirname(d), showWarnings = FALSE, recursive = TRUE); writeBin(raw(1), d) }
      rep(NA_character_, length(urls))
    },
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      sequential_urls <<- c(sequential_urls, url)
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)

  expect_setequal(parallel_urls, files$file_url[c(1, 3)])
  expect_equal(sequential_urls, files$file_url[2])
  expect_true(all(!is.na(dl$file_location)))
})

test_that("OSF, Zenodo and Dataverse repos are downloaded file by file", {
  # Issue #424: their whole-record archives never report a size, so the
  # archive route for them never ran and was removed. No archive request may
  # be made for them.
  files <- data.frame(
    repo_url = c("https://osf.io/fghij", "https://doi.org/10.5281/zenodo.424424",
                 "https://doi.org/10.7910/DVN/ABCDEF"),
    file_name = c("a.csv", "b.csv", "c.csv"),
    file_path = c("a.csv", "b.csv", "c.csv"),
    file_url = c(
      "https://files.osf.io/v1/resources/fghij/providers/osfstorage/a.csv",
      "https://zenodo.org/api/records/424424/files/b.csv/content",
      "https://dataverse.harvard.edu/api/access/datafile/1"),
    file_size = c(1024, 1024, 1024),
    file_location = rep(NA_character_, 3),
    stringsAsFactors = FALSE
  )
  for (r in unique(files$repo_url))
    unlink(metacheck:::.repo_cache_subdir(r), recursive = TRUE)

  local_mocked_bindings(
    .download_zip_to_cache = function(...) {
      stop("no archive should be requested for OSF, Zenodo or Dataverse")
    },
    .download_many_parallel = function(urls, dests, expected_size = NA_real_,
                                       skip_on_api_limit = FALSE) {
      for (d in dests) { dir.create(dirname(d), showWarnings = FALSE, recursive = TRUE); writeBin(raw(1), d) }
      rep(NA_character_, length(urls))
    },
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeBin(raw(1), dest)
      NA_character_
    },
    .package = "metacheck"
  )

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100)
  expect_true(all(!is.na(dl$file_location)))
})


# Rate-limit-aware retry (.rate_limit_wait / .storage_retry_after_factory /
# .storage_is_transient_factory / skip_on_api_limit). Confirmed live
# 2026-08-31 against real 429 responses from Dryad, Zenodo, GitHub, and
# GitLab -- see repo-download.R's own comments for the full story. These
# tests cover the pure header-parsing logic directly (a live network 429 is
# not reproducible on demand), plus skip_on_api_limit's fast-give-up path via
# download_repo_files() end to end.

mk_ratelimit_resp <- function(remaining, reset, prefix = "ratelimit") {
  headers <- stats::setNames(
    list(remaining, reset),
    paste0(prefix, c("-remaining", "-reset")))
  httr2::response(status_code = 429, headers = headers, body = raw(0))
}

test_that(".rate_limit_wait reads both RateLimit-* and X-RateLimit-* header families", {
  future_reset <- as.character(round(as.numeric(Sys.time())) + 900)

  # The wait is measured a moment after `future_reset` was set, from a time
  # rounded to whole seconds, so it can be 899.x: allow a few seconds.
  wait_ratelimit <- metacheck:::.rate_limit_wait(
    mk_ratelimit_resp("0", future_reset, "ratelimit"))
  expect_lt(abs(wait_ratelimit - 900), 5)

  wait_x_ratelimit <- metacheck:::.rate_limit_wait(
    mk_ratelimit_resp("0", future_reset, "x-ratelimit"))
  expect_lt(abs(wait_x_ratelimit - 900), 5)
})

test_that(".rate_limit_wait returns NA when the bucket is not confirmed exhausted", {
  future_reset <- as.character(round(as.numeric(Sys.time())) + 900)

  # remaining > 0: not exhausted
  expect_true(is.na(metacheck:::.rate_limit_wait(
    mk_ratelimit_resp("5", future_reset))))

  # no rate-limit headers at all (OSF/Figshare/Dataverse shape)
  expect_true(is.na(metacheck:::.rate_limit_wait(
    httr2::response(status_code = 429, body = raw(0)))))

  # malformed reset value
  expect_true(is.na(metacheck:::.rate_limit_wait(
    mk_ratelimit_resp("0", "not-a-number"))))
})

test_that(".rate_limit_wait clamps a reset already in the past to 0, not negative", {
  past_reset <- as.character(round(as.numeric(Sys.time())) - 60)
  expect_equal(metacheck:::.rate_limit_wait(mk_ratelimit_resp("0", past_reset)), 0)
})

test_that(".storage_retry_after_factory(skip_on_api_limit = TRUE) always returns NA", {
  future_reset <- as.character(round(as.numeric(Sys.time())) + 900)
  resp <- mk_ratelimit_resp("0", future_reset)

  after_wait   <- metacheck:::.storage_retry_after_factory(FALSE)
  after_skip   <- metacheck:::.storage_retry_after_factory(TRUE)

  expect_equal(round(suppressMessages(after_wait(resp))), 900)
  expect_true(is.na(after_skip(resp)))
})

# .host_rate_limit_cache / .host_rate_limit_record / .host_rate_limit_remaining
# / .wait_out_known_rate_limit: the shared session-level record of a
# confirmed rate-limit reset per host, added so several independent
# requests to the same freshly-throttled host (zip_peek()'s HEAD + Range
# GET, or a later download_repo_files() call on the same archive) don't
# each pay their own full wait rediscovering the same 429 -- see
# repo-download.R's own comment on .host_rate_limit_cache for the confirmed
# live case (2026-09-13 Cooper validation rerun) this fixes. Tests use a
# fake, never-real hostname so they cannot collide with a real host's
# record from another test or a real network call.
test_that(".host_rate_limit_record / .host_rate_limit_remaining round-trip a wait", {
  host <- "test-ratelimit-roundtrip.invalid"
  metacheck:::.host_rate_limit_record(host, 5)
  remaining <- metacheck:::.host_rate_limit_remaining(host)
  expect_true(remaining > 4 && remaining <= 5)
})

test_that(".host_rate_limit_record keeps the LATER of two recorded resets, never moves it earlier", {
  host <- "test-ratelimit-later-wins.invalid"
  metacheck:::.host_rate_limit_record(host, 100)
  metacheck:::.host_rate_limit_record(host, 1)  # a shorter wait must NOT shrink it
  expect_true(metacheck:::.host_rate_limit_remaining(host) > 90)

  metacheck:::.host_rate_limit_record(host, 200)  # a longer wait DOES extend it
  expect_true(metacheck:::.host_rate_limit_remaining(host) > 190)
})

test_that(".host_rate_limit_remaining returns NA for a host with no recorded wait", {
  expect_true(is.na(metacheck:::.host_rate_limit_remaining("test-ratelimit-unseen.invalid")))
})

test_that(".host_rate_limit_remaining clears and returns NA once the window has passed", {
  host <- "test-ratelimit-expiring.invalid"
  metacheck:::.host_rate_limit_record(host, 0.1)
  Sys.sleep(0.15)
  expect_true(is.na(metacheck:::.host_rate_limit_remaining(host)))
  # cleared, not just expired-but-still-checked: a second read must also be NA
  expect_true(is.na(metacheck:::.host_rate_limit_remaining(host)))
})

test_that(".wait_out_known_rate_limit sleeps out a known host's remaining wait", {
  host <- "test-ratelimit-wait.invalid"
  metacheck:::.host_rate_limit_record(host, 0.2)
  t0 <- Sys.time()
  result <- metacheck:::.wait_out_known_rate_limit(paste0("https://", host, "/x"))
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  expect_true(result)
  expect_true(elapsed >= 0.15)  # actually slept, not a no-op
})

test_that(".wait_out_known_rate_limit returns TRUE immediately for a host with nothing recorded", {
  t0 <- Sys.time()
  result <- metacheck:::.wait_out_known_rate_limit("https://test-ratelimit-clean.invalid/x")
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  expect_true(result)
  expect_true(elapsed < 0.1)  # no sleep
})

test_that(".wait_out_known_rate_limit(skip_on_api_limit = TRUE) returns FALSE without waiting", {
  host <- "test-ratelimit-skip.invalid"
  metacheck:::.host_rate_limit_record(host, 5)
  t0 <- Sys.time()
  result <- metacheck:::.wait_out_known_rate_limit(paste0("https://", host, "/x"),
                                                    skip_on_api_limit = TRUE)
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  expect_false(result)
  expect_true(elapsed < 0.1)  # gave up, did not wait the recorded 5s
})

test_that(".storage_retry_after_factory records the host's reset for later requests to reuse", {
  host <- "test-ratelimit-factory-record.invalid"
  future_reset <- as.character(round(as.numeric(Sys.time())) + 30)
  resp <- httr2::response(
    status_code = 429,
    url = paste0("https://", host, "/api/x"),
    headers = list("ratelimit-remaining" = "0", "ratelimit-reset" = future_reset),
    body = raw(0)
  )
  after_wait <- metacheck:::.storage_retry_after_factory(FALSE)
  suppressMessages(after_wait(resp))

  # round(as.numeric(Sys.time())) can round UP to the next second, so the
  # recorded wait can land fractionally over 30 -- generous bounds, not a
  # tight one, since this checks "the host got recorded with roughly the
  # right reset," not the exact float.
  remaining <- metacheck:::.host_rate_limit_remaining(host)
  expect_true(!is.na(remaining) && remaining > 25 && remaining <= 31)
})

test_that(".storage_is_transient_factory(skip_on_api_limit = TRUE) treats a confirmed-exhausted 429 as non-transient", {
  future_reset <- as.character(round(as.numeric(Sys.time())) + 900)
  exhausted_429 <- mk_ratelimit_resp("0", future_reset)
  # A 429 with no confirmed exhaustion signal (e.g. an ordinary burst refusal
  # with no rate-limit headers at all) -- skip_on_api_limit should NOT affect
  # this case, since there is nothing confirmed to skip past.
  plain_429 <- httr2::response(status_code = 429, body = raw(0))

  is_transient_wait <- metacheck:::.storage_is_transient_factory(FALSE)
  is_transient_skip <- metacheck:::.storage_is_transient_factory(TRUE)

  expect_true(is_transient_wait(exhausted_429))
  expect_false(is_transient_skip(exhausted_429))
  # both still treat an ordinary (non-confirmed) 429 as transient
  expect_true(is_transient_wait(plain_429))
  expect_true(is_transient_skip(plain_429))
  # unaffected statuses unchanged
  expect_true(is_transient_wait(httr2::response(status_code = 503)))
  expect_true(is_transient_skip(httr2::response(status_code = 503)))
  expect_false(is_transient_skip(httr2::response(status_code = 200)))
})

test_that("skip_on_api_limit = TRUE gives up on a confirmed rate limit fast, with a filterable message", {
  # Mocked at the httr2::request() level (not local_mocked_bindings(), which
  # every other test in this file uses for metacheck's own functions) --
  # this is the one function in the chain that actually needs to exercise
  # req_retry()'s real is_transient/after wiring, not a stand-in for it.
  #
  # Confirmed live 2026-08-31: this exact test passes reliably standalone,
  # and in a minimal two-test reproduction paired with the
  # .storage_is_transient_factory test immediately before it in this file --
  # but intermittently returns a stale/wrong result (NA instead of the
  # expected error) specifically when run as part of the FULL suite via
  # devtools::test()/test_file(), for reasons not pinned down after
  # substantial isolated investigation (httr2's local_mocked_responses() is
  # independently confirmed to not genuinely drive req_retry()'s retry loop
  # at all -- see the comment on the download_repo_files() test after this
  # one, which covers the identical behaviour through
  # local_mocked_bindings() instead and passes reliably in every context
  # tried, including the full suite). Skipped as a known environment/mocking
  # interaction rather than asserting against it; the behaviour itself is
  # covered by the next test.
  skip("httr2 local_mocked_responses() + req_retry() interacts unreliably with full-suite test ordering; see download_repo_files(skip_on_api_limit=TRUE) test below for the same coverage via a reliable mock path")

  future_reset <- as.character(round(as.numeric(Sys.time())) + 3600)
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 429,
                    headers = list(`ratelimit-remaining` = "0",
                                  `ratelimit-reset` = future_reset),
                    body = raw(0))
  })

  t0 <- Sys.time()
  err <- suppressMessages(metacheck:::.download_one(
    "https://example.org/rate-limited-file", tempfile(), skip_on_api_limit = TRUE))
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

  expect_true(startsWith(err, "API rate limit exhausted:"))
  expect_lt(elapsed, 5)  # gave up immediately, did not wait for the mocked hour
})

test_that("download_repo_files(skip_on_api_limit = TRUE) records exhausted-quota failures distinctly in the failed attribute", {
  files <- make_dl_files()
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)

  future_reset <- as.character(round(as.numeric(Sys.time())) + 3600)
  local_mocked_bindings(
    .download_one = function(url, dest, skip_on_api_limit = FALSE,
                             expected_bytes = NA_real_) {
      "API rate limit exhausted: HTTP 429 Too Many Requests."
    },
    .package = "metacheck"
  )

  dl <- download_repo_files(files, max_file_size = 10, max_download_size = 100,
                            skip_on_api_limit = TRUE)
  fa <- attr(dl, "failed")
  expect_equal(nrow(fa), nrow(files))
  expect_true(all(startsWith(fa$error, "API rate limit exhausted:")))
})

# ── Archive members: whole-archive mode for every host ──────────────────────
# download_repo_files() used to allow .zip_fetch_members()'s whole-archive mode
# for Dryad only (max_whole_bytes = 0 everywhere else). Every host now passes
# the archive's budget and lets the cost rule decide; Dryad alone counts
# requests only (request_bytes = Inf).

test_that("archive members on any host may use whole-archive mode; Dryad counts requests only", {
  seen <- list()
  local_mocked_bindings(
    .zip_fetch_members = function(url, names, dest, ..., max_whole_bytes = 0,
                                  request_bytes = 1048576, size = NULL) {
      seen[[url]] <<- list(max_whole_bytes = max_whole_bytes,
                           request_bytes = request_bytes, size = size)
      data.frame(name = names, path = NA_character_, size = 100, ok = FALSE,
                 error = "not fetched in this test", stringsAsFactors = FALSE)
    }
  )
  files <- rbind(make_archive_member_files(), make_archive_member_files())
  files$archive_url[2] <- "https://datadryad.org/api/v2/files/1/download"
  files$archive_size <- c(5000, 6000)
  for (r in files$repo_url) unlink(metacheck:::.repo_cache_subdir(r), recursive = TRUE)
  suppressMessages(download_repo_files(files, max_download_size = 10))

  # a whole copy may use what is left of the repository's budget (#698) after
  # its 100-byte member: the member unpacked from the copy stays on disk
  # beside it, so both count (#699)
  other <- seen[[files$archive_url[1]]]
  expect_equal(other$max_whole_bytes, 10 * 1024 * 1024 - 100)
  expect_equal(other$request_bytes, 1048576)
  expect_equal(other$size, 5000)   # carried from repo_check's listing
  dryad <- seen[[files$archive_url[2]]]
  expect_equal(dryad$max_whole_bytes, 10 * 1024 * 1024 - 100)
  expect_true(is.infinite(dryad$request_bytes))
  expect_equal(dryad$size, 6000)

  # the whole copy is a file like any other: held to max_file_size too (#699)
  seen <- list()
  for (r in files$repo_url) unlink(metacheck:::.repo_cache_subdir(r), recursive = TRUE)
  suppressMessages(download_repo_files(files, max_file_size = 2, max_download_size = 10))
  expect_equal(seen[[files$archive_url[1]]]$max_whole_bytes, 2 * 1024 * 1024)
  expect_equal(seen[[files$archive_url[2]]]$max_whole_bytes, 2 * 1024 * 1024)
})

test_that(".code_expand_zip() fetches code files within the repository's budget (#699)", {
  seen <- NULL
  local_mocked_bindings(
    zip_peek = function(...) data.frame(name = c("a.R", "big.R"),
                                        size = c(10, 3 * 1024 * 1024)),
    .zip_fetch_members = function(url, names, dest, ..., max_whole_bytes = 0) {
      seen <<- list(names = names, max_whole_bytes = max_whole_bytes)
      data.frame(name = names, path = NA_character_, size = 10, ok = FALSE,
                 error = "not fetched in this test", stringsAsFactors = FALSE)
    }
  )
  repo <- paste0("https://osf.io/zip", paste(sample(letters, 8, TRUE), collapse = ""))
  dir <- metacheck:::.repo_cache_subdir(repo, FALSE)
  unlink(dir, recursive = TRUE)
  files <- data.frame(repo_url = repo, file_name = "code.zip",
                      file_path = "code.zip", file_url = "https://osf.io/download/zzzzz",
                      file_size = 5000, stringsAsFactors = FALSE)
  # a whole copy of the zip is held to max_file_size
  suppressMessages(metacheck:::.code_expand_zip(files, max_download_size = 50,
                                                max_file_size = 20))
  expect_setequal(seen$names, c("a.R", "big.R"))
  expect_equal(seen$max_whole_bytes, 20 * 1024 * 1024)
  # a code file over max_file_size is left out
  seen <- NULL
  suppressMessages(metacheck:::.code_expand_zip(files, max_download_size = 50,
                                                max_file_size = 2))
  expect_equal(seen$names, "a.R")
  # what the repository's folder holds counts: a full folder leaves no room,
  # where the code files were fetched with no budget at all before
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  writeBin(raw(1024 * 1024), file.path(dir, "full.bin"))
  seen <- NULL
  out <- suppressMessages(metacheck:::.code_expand_zip(files, max_download_size = 1,
                                                       max_file_size = 2))
  expect_null(seen)
  expect_equal(nrow(out), 1)
  unlink(dir, recursive = TRUE)
})

assignInNamespace(".zip_fetch_members", .real_zip_fetch_members, ns = "metacheck")
test_that("an archive member inside a zip already on disk is extracted without a request", {
  # A ResearchBox box is downloaded whole by repo_check, so repo_check's
  # expansion of a zip inside it records the zip's local path as archive_url.
  d <- withr::local_tempdir()
  writeLines("x <- 1", file.path(d, "member.R"))
  withr::with_dir(d, utils::zip("inner.zip", "member.R", flags = "-q"))
  zip <- file.path(d, "inner.zip")
  skip_if_not(file.exists(zip), "zip utility unavailable")
  files <- make_archive_member_files()
  files$archive_url <- zip
  unlink(metacheck:::.repo_cache_subdir(files$repo_url[1]), recursive = TRUE)
  httr2::local_mocked_responses(function(req) stop("no request expected"))

  dl <- download_repo_files(files)
  expect_false(is.na(dl$file_location[1]))
  expect_equal(readLines(dl$file_location[1]), "x <- 1")
  expect_equal(nrow(attr(dl, "failed")), 0)
})

# ── Dryad bulk download: any Dryad DOI form ─────────────────────────────────
# The bulk path matched only "datadryad.org" or "doi.org/10.5061/dryad", so a
# dataset cited by one of Dryad's other DOI prefixes, or as a bare
# "10.5061/dryad.x", fell back to file-by-file. .dryad_doi() is real here (not
# mocked), so the test covers the prefixes it knows.
test_that("the Dryad bulk download is used for every Dryad DOI form", {
  for (repo in c("https://doi.org/10.25338/B8N33J", "10.5061/dryad.testbare1")) {
    n <- 16
    files <- data.frame(
      repo_url = rep(repo, n),
      file_name = paste0("f", seq_len(n), ".csv"),
      file_path = paste0("f", seq_len(n), ".csv"),
      file_url = sprintf("https://datadryad.org/api/v2/files/%d/download", seq_len(n)),
      file_size = rep(1024, n),
      file_location = NA_character_,
      stringsAsFactors = FALSE
    )
    unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
    zip_url <- NULL
    local_mocked_bindings(
      .download_zip_to_cache = function(files, row_idx, zip_url, ...) {
        zip_url <<- zip_url
        files$file_location[row_idx] <- files$.cache_path[row_idx]
        files
      },
      .package = "metacheck"
    )
    dl <- suppressMessages(download_repo_files(files, max_file_size = 10,
                                               max_download_size = 100))
    expect_match(zip_url, "datadryad\\.org/api/v2/datasets/doi%3A10\\.")
    expect_true(all(!is.na(dl$file_location)))
  }
})

test_that(".github_raw_parts reads the repository, branch and path of a GitHub file address (#675)", {
  p <- metacheck:::.github_raw_parts(c(
    "https://raw.githubusercontent.com/Lakens/open_peer_review/master/peerj/10.txt",
    "https://raw.githubusercontent.com/o/r/main/data%20raw/a%20b.csv",
    "https://osf.io/download/abcde/", NA))
  expect_equal(p$repo, c("Lakens/open_peer_review", "o/r", NA, NA))
  expect_equal(p$ref, c("master", "main", NA, NA))
  expect_equal(p$path, c("peerj/10.txt", "data raw/a b.csv", NA, NA))
})

test_that(".osf_storage_totals counts each OSF storage once per file (#675)", {
  f <- data.frame(
    osf_node = c("n1", "n1", "n1", "n2", "n1", NA),
    provider = c("osfstorage", "osfstorage", "github", "osfstorage", "osfstorage", "osfstorage"),
    file_path = c("a.csv", "b.csv", "c.R", "a.csv", "a.csv", "x.csv"),
    file_size = c(100, 50, 10, NA, 100, 5))
  t <- metacheck:::.osf_storage_totals(f)
  # the 5th row repeats the 1st (listed through a registration and its project)
  expect_equal(t$storage_size, c(150, 150, 10, NA, 150, NA))
  expect_equal(t$storage_n, c(2L, 2L, 1L, 1L, 2L, NA))
  # a table without the columns is returned as it is
  expect_identical(metacheck:::.osf_storage_totals(data.frame(repo_name = character(0))),
                   data.frame(repo_name = character(0)))
})

test_that(".osf_storage_totals counts only listings of whole storages, and the archive needs them (#679)", {
  # a project listed in full (rows 1-3) and two single files linked from
  # another storage (rows 4-5); row 6 is row 1's file, linked on its own too
  f <- data.frame(
    osf_node = c("n1", "n1", "n1", "n2", "n2", "n1"),
    provider = "osfstorage",
    file_path = c("a.csv", "b.csv", "c.R", "x.R", "y.R", "a.csv"),
    file_size = c(100, 50, 10, 20, 30, 100))
  t <- metacheck:::.osf_storage_totals(f, complete = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(t$storage_size, c(160, 160, 160, NA, NA, 160))
  expect_equal(t$storage_n, c(3L, 3L, 3L, NA, NA, 3L))
  # the counted copy is kept when a file not counted comes first
  t2 <- metacheck:::.osf_storage_totals(f[c(6, 1:3), ], complete = c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(t2$storage_size, rep(160, 4))
  # unknown totals: no archive, whatever the wanted files would suggest
  why <- metacheck:::.storage_archive_skip(t, 4:5, max_download_size = 500, mb = 1024^2)
  expect_match(why, "not listed in full", fixed = TRUE)
  expect_true(is.na(metacheck:::.storage_archive_skip(t, 1:3, max_download_size = 500, mb = 1024^2)))
})

test_that("files of an OSF project's GitHub storage and its OSF Storage under the same path are kept apart (#679)", {
  rel <- metacheck:::.repo_cache_rel
  expect_equal(rel("https://osf.io/haz6u", "Data/a.csv", "github"), "osf.io_haz6u/_storage_github/Data/a.csv")
  expect_equal(rel("https://osf.io/haz6u", "Data/a.csv", "osfstorage"), "osf.io_haz6u/Data/a.csv")
  expect_equal(rel("https://osf.io/haz6u", "Data/a.csv"), "osf.io_haz6u/Data/a.csv")
  expect_equal(rel("https://github.com/o/r", c("x.R", "y.R"), NA), c("github.com_o_r/x.R", "github.com_o_r/y.R"))

  # osf.io/haz6u: the same path in its GitHub storage and in its OSF Storage,
  # two different files
  repo <- "https://osf.io/haz6u-679"
  files <- data.frame(
    repo_url = repo, file_name = "a.csv", file_path = "Data/a.csv",
    file_url = c("https://raw.githubusercontent.com/o/r/master/Data/a.csv", "https://osf.io/download/zz1/"),
    file_size = c(1, 2), provider = c("github", "osfstorage"), osf_node = "haz6u",
    storage_size = NA_real_, storage_n = NA_integer_, file_location = NA_character_)
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
  local_mocked_bindings(
    .download_many_parallel = function(urls, dests, ...) {
      for (k in seq_along(dests)) {
        dir.create(dirname(dests[k]), FALSE, TRUE)
        writeLines(if (grepl("github", urls[k])) "from github" else "from osf", dests[k])
      }
      rep(NA_character_, length(urls))
    },
    # a GitHub file is fetched on its own (.download_one())
    .download_one = function(url, dest, ...) {
      dir.create(dirname(dest), FALSE, TRUE)
      writeLines(if (grepl("github", url)) "from github" else "from osf", dest)
      NA_character_
    },
    .package = "metacheck"
  )
  dl <- suppressMessages(download_repo_files(files, max_file_size = 10, max_download_size = 100))
  expect_false(anyNA(dl$file_location))
  expect_false(identical(dl$file_location[1], dl$file_location[2]))
  expect_equal(readLines(dl$file_location[1]), "from github")
  expect_equal(readLines(dl$file_location[2]), "from osf")
  expect_match(dl$file_location[1], "_storage_github", fixed = TRUE)
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
})

test_that(".zip_timeout_for_size also allows time for each file in the archive (#679)", {
  fn <- metacheck:::.zip_timeout_for_size
  # 612 files, 8.5 MB, as the OSF zip of osf.io/xe9v7 that took 178 s
  t <- fn(120, 8463365, expected_files = 612)
  expect_gt(t, 178)
  expect_equal(t, 8463365 / (200 * 1024) + 612 * 0.4)
  expect_equal(fn(120, NA_real_, expected_files = 10), 120)   # the floor
  expect_equal(fn(120, NA_real_, expected_files = 1000), 400)
  expect_equal(fn(120, 1024), 120)                             # as before without files
})

test_that(".archive_worth_it needs enough files and not much more data than they hold (#675)", {
  w <- metacheck:::.archive_worth_it
  expect_true(w(n_wanted = 3, record_n = 3, wanted_bytes = 100, archive_bytes = 100))
  expect_true(w(n_wanted = 60, record_n = 500, wanted_bytes = 1e6, archive_bytes = 1.5e6))
  expect_false(w(n_wanted = 3, record_n = 500, wanted_bytes = 1e6, archive_bytes = 1.1e6))   # too few files
  expect_false(w(n_wanted = 60, record_n = 61, wanted_bytes = 1e6, archive_bytes = 1e9))     # too much data
  expect_false(w(n_wanted = 3, record_n = 3, wanted_bytes = 0, archive_bytes = 100))         # sizes unknown
  expect_false(w(n_wanted = 3, record_n = 3, wanted_bytes = 100, archive_bytes = NA))
})

test_that("download_repo_files fetches a GitHub repository behind an OSF project and OSF Storage as archives (#675)", {
  repo <- "https://osf.io/abcde-675"
  gh <- sprintf("https://raw.githubusercontent.com/own/rep/master/%s", c("a.R", "dir%20x/b.csv"))
  files <- data.frame(
    repo_url = repo,
    file_name = c("a.R", "b.csv", "c.csv", "d.csv", "e.csv"),
    file_path = c("a.R", "dir x/b.csv", "c.csv", "d.csv", "e.csv"),
    file_url = c(gh, sprintf("https://osf.io/download/f%d/", 3:5)),
    file_size = c(1000, 1000, 1000, 1000, 1000),
    provider = c("github", "github", "osfstorage", "osfstorage", "osfstorage"),
    osf_node = c("abcde", "abcde", "abcde", "abcde", "kid12"),
    storage_size = c(2000, 2000, 2000, 2000, 1e6),
    storage_n = c(2L, 2L, 2L, 2L, 400L),
    file_location = NA_character_)
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
  calls <- list()
  one_by_one <- character(0)
  local_mocked_bindings(
    .download_zip_to_cache = function(files, row_idx, zip_url, strip_dir = FALSE, ...,
                                      rel_paths = NULL) {
      calls[[length(calls) + 1L]] <<- list(url = zip_url, strip_dir = strip_dir,
                                           rel = rel_paths %||% files$file_path[row_idx])
      files$file_location[row_idx] <- files$.cache_path[row_idx]
      files
    },
    .download_many_parallel = function(urls, dests, ...) {
      one_by_one <<- c(one_by_one, urls)
      for (d in dests) { dir.create(dirname(d), FALSE, TRUE); writeBin(raw(1), d) }
      rep(NA_character_, length(urls))
    },
    .package = "metacheck"
  )
  dl <- suppressMessages(download_repo_files(files, max_file_size = 10, max_download_size = 100))
  expect_true(all(!is.na(dl$file_location)))
  urls <- vapply(calls, `[[`, "", "url")
  # the GitHub repository's archive, matched by the paths in the addresses
  expect_equal(urls[1], "https://api.github.com/repos/own/rep/zipball/master")
  expect_true(calls[[1]]$strip_dir)
  expect_equal(calls[[1]]$rel, c("a.R", "dir x/b.csv"))
  # component abcde's OSF Storage (2 of its 2 files wanted) as one zip
  expect_equal(urls[2], "https://files.osf.io/v1/resources/abcde/providers/osfstorage/?zip=")
  expect_false(calls[[2]]$strip_dir)
  expect_length(calls, 2)
  # component kid12: 1 file wanted of 400, so not its archive
  expect_equal(one_by_one, "https://osf.io/download/f5/")

  # files whose storage was not listed in full (single files linked, #679)
  # go file by file, though the 2 wanted would make the archive look worth it
  calls <- list(); one_by_one <- character(0)
  single <- files[3:4, ]
  single$repo_url <- "https://osf.io/abcde-679"
  single$file_url <- sprintf("https://osf.io/download/s%d/", 3:4)
  single$storage_size <- NA_real_; single$storage_n <- NA_integer_
  unlink(metacheck:::.repo_cache_subdir(single$repo_url[1]), recursive = TRUE)
  dl <- suppressMessages(download_repo_files(single, max_file_size = 10, max_download_size = 100))
  expect_length(calls, 0)
  expect_length(one_by_one, 2)

  # a listing made before the component was recorded goes file by file
  calls <- list(); one_by_one <- character(0)
  old <- files[3:4, setdiff(names(files), c("osf_node", "storage_size", "storage_n"))]
  unlink(metacheck:::.repo_cache_subdir(repo), recursive = TRUE)
  dl <- suppressMessages(download_repo_files(old, max_file_size = 10, max_download_size = 100))
  expect_length(calls, 0)
  expect_length(one_by_one, 2)
})

test_that("two GitHub repositories behind OSF projects each get their own rows and paths", {
  # the rows of the second repository were read from the list of rows still
  # wanted after the first archive had shortened it: its files were matched
  # to other files' paths, or its archive was never requested
  behind <- function(osf, gh, prefix) {
    x <- data.frame(
      repo_url = osf,
      file_name = sprintf("%s%02d.R", prefix, 1:60),
      file_size = 2000, provider = "github", osf_node = sub(".*/", "", osf),
      storage_size = 60 * 2000, storage_n = 60L, file_location = NA_character_)
    x$file_path <- paste0("code/", x$file_name)
    x$file_url <- paste0("https://raw.githubusercontent.com/", gh, "/main/", x$file_path)
    x
  }
  files <- rbind(behind("https://osf.io/gh1d1", "lab/first", "a"),
                 behind("https://osf.io/gh2d1", "lab/second", "b"))
  for (r in unique(files$repo_url)) unlink(metacheck:::.repo_cache_subdir(r), recursive = TRUE)
  calls <- list()
  deliver_all <- TRUE
  local_mocked_bindings(
    .download_zip_to_cache = function(files, row_idx, zip_url, ..., rel_paths = NULL) {
      calls[[length(calls) + 1L]] <<- list(url = zip_url, rows = row_idx, rel = rel_paths)
      got <- if (deliver_all) row_idx else row_idx[1:30]
      files$file_location[got] <- files$.cache_path[got]
      files
    },
    .download_one = function(url, dest, ...) "not downloaded in this test",
    .package = "metacheck"
  )
  # every archive delivers all its rows
  dl <- suppressMessages(download_repo_files(files, max_file_size = 10, max_download_size = 100))
  expect_equal(vapply(calls, `[[`, "", "url"),
               sprintf("https://api.github.com/repos/lab/%s/zipball/main", c("first", "second")))
  expect_equal(calls[[2]]$rows, 61:120)
  expect_equal(calls[[2]]$rel, files$file_path[61:120])

  # each archive delivers half of its rows
  calls <- list(); deliver_all <- FALSE
  dl <- suppressWarnings(suppressMessages(
    download_repo_files(files, max_file_size = 10, max_download_size = 100)))
  expect_length(calls, 2)
  expect_equal(calls[[2]]$rows, 61:120)
  expect_equal(calls[[2]]$rel, files$file_path[61:120])
})

# #508: the OSF moved its storage to Oracle, which refuses a pre-signed address
# that also carries an Authorization header (HTTP 400). The token used to
# follow every redirect (unrestricted_auth); now the first redirect, to the
# OSF's own file server, is asked for with the token, and the download goes
# there directly, so curl drops the token when it leaves the OSF.
test_that(".osf_file_server_url follows only the redirect to an OSF file server (#508)", local({
  osf_cache_clear()
  withr::defer(osf_cache_clear())
  seen <- list()
  answer <- "https://files.de-1.osf.io/v1/resources/m4nbv/providers/osfstorage/696a"
  httr2::local_mocked_responses(function(req) {
    seen[[length(seen) + 1]] <<- req
    httr2::response(status_code = 302, headers = list(Location = answer))
  })
  url <- "https://osf.io/download/6v3pt/"
  expect_equal(.osf_file_server_url(url, "tok"), answer)
  # asked with the token, without following the redirect
  expect_equal(httr2::req_get_headers(seen[[1]], "reveal")$Authorization, "Bearer tok")
  expect_false(seen[[1]]$options$followlocation)

  # the answer is remembered: asked once per file
  n <- length(seen)
  expect_equal(.osf_file_server_url(url, "tok"), answer)
  expect_length(seen, n)

  # a redirect that leaves the OSF is not followed
  osf_cache_clear()
  answer <- "https://x.compat.objectstorage.us-ashburn-1.oraclecloud.com/p/signed"
  expect_equal(.osf_file_server_url(url, "tok"), url)

  # an address that is not on osf.io itself is not asked for at all
  n <- length(seen)
  expect_equal(.osf_file_server_url("https://files.osf.io/v1/resources/abc/?zip=", "tok"),
               "https://files.osf.io/v1/resources/abc/?zip=")
  expect_equal(.osf_file_server_url("https://api.osf.io/v2/nodes/abc/", "tok"),
               "https://api.osf.io/v2/nodes/abc/")
  expect_length(seen, n)
}))

test_that(".auth_for_url never sends a token to every redirect (#508)", local({
  osf_cache_clear()
  withr::defer(osf_cache_clear())
  local_mocked_bindings(osf_pat = function(...) "tok", zenodo_pat = function(...) "ztok")
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 302,
                    headers = list(Location = "https://files.osf.io/v1/resources/m4nbv/providers/osfstorage/696a"))
  })
  req <- .auth_for_url(httr2::request("https://osf.io/download/6v3pt/"))
  expect_equal(req$url, "https://files.osf.io/v1/resources/m4nbv/providers/osfstorage/696a")
  expect_equal(httr2::req_get_headers(req, "reveal")$Authorization, "Bearer tok")
  expect_null(req$options$unrestricted_auth)

  req <- .auth_for_url(httr2::request("https://zenodo.org/records/1/files/a.csv"))
  expect_equal(httr2::req_get_headers(req, "reveal")$Authorization, "Bearer ztok")
  expect_null(req$options$unrestricted_auth)

  # a draft's file opens with the draft's token, kept when its link was
  # read, and with that alone: Zenodo refuses it when the user's token comes
  # along (403)
  state <- metacheck:::.zenodo_draft_tokens
  withr::defer(rm(list = ls(state, all.names = TRUE), envir = state))
  assign("7", "eyJ.a.b", envir = state)
  req <- .auth_for_url(httr2::request("https://zenodo.org/api/records/7/draft/files/a.csv/content"))
  expect_equal(req$url, "https://zenodo.org/api/records/7/draft/files/a.csv/content?token=eyJ.a.b")
  expect_null(httr2::req_get_headers(req, "reveal")$Authorization)
  # a published record's file still gets the user's token
  req <- .auth_for_url(httr2::request("https://zenodo.org/api/records/8/files/a.csv/content"))
  expect_equal(httr2::req_get_headers(req, "reveal")$Authorization, "Bearer ztok")
}))

# An OSF Storage file's listing names its file server (links$upload), so a
# read of it goes there directly, with or without a token, and no request to
# osf.io is needed to find it (#634)
test_that("a file server the OSF listing named is used without asking osf.io", local({
  osf_cache_clear()
  withr::defer(osf_cache_clear())
  server <- "https://files.de-1.osf.io/v1/resources/x7dar/providers/osfstorage/646cea"
  .osf_file_server_remember("https://osf.io/download/kxjhg/", server)
  seen <- 0
  httr2::local_mocked_responses(function(req) { seen <<- seen + 1; httr2::response(status_code = 500) })

  # with a token: the remembered server, with the token, no request
  expect_equal(.osf_file_server_url("https://osf.io/download/kxjhg/", "tok"), server)
  local_mocked_bindings(osf_pat = function(...) "tok")
  req <- .auth_for_url(httr2::request("https://osf.io/download/kxjhg/"))
  expect_equal(req$url, server)
  expect_equal(httr2::req_get_headers(req, "reveal")$Authorization, "Bearer tok")
  expect_equal(seen, 0)

  # without a token: the remembered server, without a token
  local_mocked_bindings(osf_pat = function(...) "")
  req <- .auth_for_url(httr2::request("https://osf.io/download/kxjhg/"))
  expect_equal(req$url, server)
  expect_null(httr2::req_get_headers(req, "reveal")$Authorization)
  # a file not named by a listing is left as it is
  req <- .auth_for_url(httr2::request("https://osf.io/download/other/"))
  expect_equal(req$url, "https://osf.io/download/other/")
  expect_equal(seen, 0)

  # forgotten with the listings
  osf_cache_clear()
  expect_true(is.na(.osf_file_server_known("https://osf.io/download/kxjhg/")))
}))

test_that("a file the listing says is empty is written when the host refuses it (#575, item 5)", {
  # GitHub answered "HTTP 501 Not Implemented" for the empty data/*/.dummy files
  # of pgcorpus/gutenberg (10.1002/pan3.10256)
  tmp <- withr::local_tempdir()
  local_mocked_bindings(
    req_perform = function(...) rlang::abort("HTTP 501 Not Implemented.",
                                             class = c("httr2_http_501", "httr2_http", "httr2_error")),
    .package = "httr2")
  expect_true(is.na(.download_one("https://example.org/.dummy", file.path(tmp, ".dummy"), expected_bytes = 0)))
  expect_equal(file.size(file.path(tmp, ".dummy")), 0)
  # a file with bytes is still a failed download
  expect_false(is.na(.download_one("https://example.org/x.csv", file.path(tmp, "x.csv"), expected_bytes = 10)))
  expect_false(file.exists(file.path(tmp, "x.csv")))
})

test_that("a file of unknown size is downloaded with a limit, not left out (#583)", {
  withr::local_options(
    metacheck.repo_cache.dir = withr::local_tempdir(),
    metacheck.repo_cache.session_dir = withr::local_tempdir())
  # the host gives no size either
  local_mocked_bindings(.remote_size = function(...) NA_real_)

  # no file_size column at all: it was left out with no record
  files <- make_dl_files(c(500, 600))
  files$file_size <- NULL
  dl <- suppressMessages(download_repo_files(files))
  expect_true(all(file.exists(dl$file_location)))
  expect_false("file_size" %in% names(dl))   # the column is not added
  expect_false(".byte_cap" %in% names(dl))

  # over its limit: stopped, reported as over the limit, nothing left behind
  files <- make_dl_files(c(5000))
  files$file_size <- NA_real_
  expect_message(dl <- download_repo_files(files, max_file_size = 0.001),
                 "had no known size and was larger than")
  expect_true(is.na(dl$file_location))
  ov <- attr(dl, "oversize_skipped")
  expect_equal(nrow(ov), 1)
  expect_gt(ov$file_size, 0.001 * 1024 * 1024)
  expect_length(list.files(getOption("metacheck.repo_cache.session_dir"), "[.]part$",
                           recursive = TRUE), 0)

  # no budget left: not downloaded, with a record
  files <- make_dl_files(c(500))
  files$file_size <- NA_real_
  dl <- suppressWarnings(suppressMessages(download_repo_files(files, max_download_size = 0)))
  expect_true(is.na(dl$file_location))
  expect_match(attr(dl, "gated")$message, "unknown size not downloaded")
})

test_that("paths that differ only in capital letters get names of their own on disk (#700)", {
  rel <- c("names/case/Data.csv", "names/case/data.csv", "names/case/DATA.CSV", "a.R", "Dir/x", "dir/x")
  expect_equal(.case_clash_rename(rep("r", 6), rel),
               c("names/case/Data~2.csv", "names/case/data~3.csv", "names/case/DATA.CSV",
                 "a.R", "Dir/x", "dir/x~2"))
  # the same name in every call: chosen from the full listing
  listing <- data.frame(repo_url = "r", file_path = rel, file_name = basename(rel))
  expect_equal(.case_clash_rename("r", "names/case/data.csv", listing), "names/case/data~3.csv")
  # paths of different repositories do not clash
  expect_equal(.case_clash_rename(c("r", "s"), c("a.csv", "A.csv")), c("a.csv", "A.csv"))
  expect_equal(.case_clash_rename(character(0), character(0)), character(0))
})

test_that("download_repo_files() stores files that differ only in capital letters apart (#700)", {
  src <- file.path(tempdir(), "dl_case_src"); unlink(src, recursive = TRUE); dir.create(src)
  withr::defer(unlink(src, recursive = TRUE))
  writeLines("upper", file.path(src, "u.csv")); writeLines("lower", file.path(src, "l.csv"))
  files <- data.frame(repo_url = "https://example.org/case700", file_name = c("Data.csv", "data.csv"),
                      file_path = c("Data.csv", "data.csv"),
                      file_size = file.size(file.path(src, c("u.csv", "l.csv"))),
                      file_url = c("https://example.org/u.csv", "https://example.org/l.csv"),
                      file_location = NA_character_)
  local_mocked_bindings(.download_one = function(url, dest, ...) {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(src, basename(url)), dest, overwrite = TRUE)
    NA_character_
  })
  dl <- suppressMessages(download_repo_files(files))
  expect_false(dl$file_location[1] == dl$file_location[2])
  expect_equal(readLines(dl$file_location[1]), "upper")
  expect_equal(readLines(dl$file_location[2]), "lower")
})

test_that(".repo_links() reads a link's target from its folder and marks broken links (#700)", {
  l <- .repo_links(c("links/to_small.csv", "links/broken.R", "top.R", "links/up.R"),
                   all_paths = c("data/small.csv", "links", "data"),
                   raw_urls = NA, targets = c("../data/small.csv", "missing.R", NA, "../../x.R"))
  expect_equal(l$broken, c(FALSE, TRUE, NA, TRUE))
  expect_equal(l$target[1], "../data/small.csv")
})

test_that(".download_zip_to_cache() gives each row the file of its own path in the archive", {
  skip_if_not_installed("zip")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "top", "sub dir"), recursive = TRUE)
  writeLines("a,b", file.path(d, "top", "a.csv"))
  writeLines("x <- 1", file.path(d, "top", "sub dir", "b.R"))
  writeLines("c", file.path(d, "top", "c.txt"))
  file.create(file.path(d, "top", "empty.txt"))
  z <- file.path(d, "arc.zip")
  zip::zip(z, "top", root = d)
  url <- paste0("file:///", gsub("\\\\", "/", z))
  files <- data.frame(
    repo_url = "r",
    file_name = c("a.csv", "b.R", "empty.txt", "missing.csv", "a.csv", NA),
    file_path = c("a.csv", "sub dir\\b.R", "/empty.txt", "missing.csv", "a.csv", "c.txt"),
    file_location = NA_character_)
  files$.cache_path <- file.path(d, "out", c("a.csv", "sub/b.R", "empty.txt", "missing.csv", "a2.csv", "c.txt"))

  # the top folder of the archive left out, as for a GitHub archive
  out <- suppressMessages(.download_zip_to_cache(files, 1:6, url, strip_dir = TRUE))
  expect_equal(out$file_location, replace(files$.cache_path, 4, NA))
  expect_equal(readLines(out$file_location[2]), "x <- 1")
  expect_equal(readLines(out$file_location[6]), "c")
  expect_equal(file.size(out$file_location[3]), 0)   # an empty member is an empty file

  # each row's path in the archive given apart from its file_path
  files$.cache_path <- file.path(d, "out2", basename(files$.cache_path))
  out <- suppressMessages(.download_zip_to_cache(
    files, 1:6, url, strip_dir = FALSE,
    rel_paths = c("top/a.csv", "top/sub dir/b.R", "top/empty.txt", "nope", "top/c.txt", NA)))
  expect_equal(is.na(out$file_location), c(FALSE, FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(readLines(out$file_location[5]), "c")
})

test_that("the archive of a whole repository is judged from its whole listing, not from the files still wanted", {
  mb <- 1024^2
  asked <- character(0)
  local_mocked_bindings(
    .download_zip_to_cache = function(files, row_idx, zip_url, ...) {
      asked <<- c(asked, zip_url)
      files
    },
    .download_one = function(url, dest, ...) "not downloaded in this test",
    .package = "metacheck"
  )
  run <- function(wanted, listing) {
    asked <<- character(0)
    unlink(metacheck:::.repo_cache_subdir(listing$repo_url[1]), recursive = TRUE)
    msgs <- character(0)
    withCallingHandlers(
      suppressWarnings(download_repo_files(wanted, repo_listing = listing)),
      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
    msgs
  }
  big <- function(repo, base) {
    x <- data.frame(repo_url = repo, file_name = c("analysis.R", sprintf("img%03d.tif", 1:499)),
                    file_path = c("analysis.R", sprintf("raw/img%03d.tif", 1:499)),
                    file_size = c(2000, rep(900 * mb / 499, 499)))
    x$file_url <- paste0(base, x$file_path)
    x
  }

  # GitHub and GitLab: 1 small script wanted of 500 files (900 MB): the
  # whole archive was requested
  gh <- big("https://github.com/lab/bigrepo-d11", "https://raw.githubusercontent.com/lab/bigrepo-d11/main/")
  msgs <- run(gh[1, ], gh)
  expect_length(asked, 0)
  expect_match(msgs[1], "the archive holds 500 files (900 MB) for 1 wanted", fixed = TRUE)
  gl <- big("https://gitlab.com/lab/bigrepo-d11", "https://gitlab.com/lab/bigrepo-d11/-/raw/main/")
  msgs <- run(gl[1, ], gl)
  expect_length(asked, 0)
  # the whole repository wanted: its archive, as before
  small <- gh[1:20, ]
  small$file_size <- 2000
  run(small, small)
  expect_equal(asked, "https://api.github.com/repos/lab/bigrepo-d11/zipball")
  # most of a repository wanted: its archive
  run(small[1:15, ], small)
  expect_length(asked, 1)
  # a few files wanted of a small repository (under 5 MB): its archive, one
  # request and not one per file; one file alone is fetched by itself
  run(small[1:3, ], small)
  expect_equal(asked, "https://api.github.com/repos/lab/bigrepo-d11/zipball")
  run(small[1, ], small)
  expect_length(asked, 0)
  # the same few files of a repository over 5 MB: one by one
  mid <- small
  mid$file_size[20] <- 6 * mb
  run(mid[1:3, ], mid)
  expect_length(asked, 0)

  # Dryad: 13 files wanted of a dataset of 1,000, which "dataset holds N
  # files for M wanted" was written for and could never say
  dr <- data.frame(repo_url = "https://doi.org/10.5061/dryad.d11test01",
                   file_name = c(sprintf("s%02d.R", 1:13), sprintf("scan%03d.nii", 1:987)),
                   file_size = 2000)
  dr$file_path <- dr$file_name
  dr$file_url <- sprintf("https://datadryad.org/api/v2/files/%d/download", seq_len(nrow(dr)))
  msgs <- run(dr[1:13, ], dr)
  expect_length(asked, 0)
  expect_match(msgs[1], "dataset holds 1000 files for 13 wanted", fixed = TRUE)
})

test_that(".id_from_patterns gives the first group of the first pattern that matches (A2-13)", {
  patterns <- c("^([0-9]+)$", "example\\.org/a/([0-9]+)", "example\\.org/([a-z]+)")
  x <- c("12", " 34 ", "https://EXAMPLE.org/a/56/x", "https://example.org/abc", "other", "", NA)
  expect_equal(.id_from_patterns(x, patterns), c("12", "34", "56", "abc", NA, NA, NA))
  expect_equal(.id_from_patterns(character(0), patterns), character(0))
  expect_equal(.id_from_patterns(list("12", "other"), patterns), c("12", NA))
  expect_equal(.id_from_patterns(factor("12"), patterns), "12")
})

test_that(".json_get gives the parsed answer, the answer of any status, or the response, and NULL on failure (A2-12)", {
  json <- function(x, status = 200L, type = "application/json") httr2::response(
    status, headers = list(`Content-Type` = type),
    body = charToRaw(jsonlite::toJSON(x, auto_unbox = TRUE)))
  sent <- NULL
  answer <- NULL
  httr2::local_mocked_responses(function(req) { sent <<- req; answer(req) })

  answer <- function(req) json(list(a = 1))
  expect_equal(.json_get("https://x.example/a b"), list(a = 1))
  # the address is encoded and JSON is asked for, as .psycharchives_rest() did
  expect_equal(sent$url, "https://x.example/a%20b")
  expect_equal(sent$headers$Accept, "application/json")
  expect_equal(sent$options$low_speed_time, 60L)
  # what the other callers sent: no stall limits, a time limit, no Accept
  # header, no following of a redirect
  .json_get("https://x.example/a", plain = TRUE, timeout = 30, accept = FALSE, follow = FALSE)
  expect_null(sent$options$low_speed_time)
  expect_equal(sent$options$timeout_ms, 30000)
  expect_null(sent$headers$Accept)
  expect_false(sent$options$followlocation)

  # another status: NULL for "json", the body for "body", the response itself
  answer <- function(req) json(list(responseCode = 100), 404L)
  expect_null(.json_get("https://x.example/a"))
  expect_equal(.json_get("https://x.example/a", get = "body"), list(responseCode = 100))
  expect_equal(httr2::resp_status(.json_get("https://x.example/a", get = "response")), 404L)

  # a body the server does not call JSON is read only with check_type = FALSE
  answer <- function(req) json(list(a = 1), type = "text/json")
  expect_null(.json_get("https://x.example/a"))
  expect_equal(.json_get("https://x.example/a", check_type = FALSE), list(a = 1))

  # a request that fails, or a body that is no JSON, is NULL and no error
  answer <- function(req) stop("could not connect")
  expect_null(.json_get("https://x.example/a"))
  expect_null(.json_get("https://x.example/a", get = "response"))
  answer <- function(req) httr2::response(200L, headers = list(`Content-Type` = "application/json"),
                                          body = charToRaw("<html>"))
  expect_null(.json_get("https://x.example/a"))
})

# A repository on disk with the files `files` (name = content), from which git
# can fetch single files as from GitHub; its address
local_git_repo <- function(files, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  git <- function(...) processx::run("git", c("-c", "core.autocrlf=false", "-c", "user.name=t", "-c", "user.email=t@example.org", ...), wd = dir)
  git("init", "-q", "-b", "main")
  for (f in names(files)) {
    dir.create(dirname(file.path(dir, f)), showWarnings = FALSE, recursive = TRUE)
    writeBin(charToRaw(enc2utf8(files[[f]])), file.path(dir, f))
  }
  # stored as they are, whatever their .gitattributes says
  dir.create(file.path(dir, ".git/info"), showWarnings = FALSE)
  writeLines("* -text -ident !eol !filter", file.path(dir, ".git/info/attributes"))
  git("add", "-A")
  git("commit", "-q", "-m", "files")
  git("config", "uploadpack.allowFilter", "true")
  git("config", "uploadpack.allowAnySHA1InWant", "true")
  paste0("file:///", sub("^/", "", normalizePath(dir, "/")))
}

test_that(".download_git_to_cache fetches the wanted files as they are in the repository", {
  skip_if(!nzchar(Sys.which("git")))
  skip_if_not_installed("processx")
  # line endings and Git LFS are not to be changed by the repository's settings
  lfs <- "version https://git-lfs.github.com/spec/v1\noid sha256:0\nsize 5\n"
  content <- list(".gitattributes" = "*.csv text eol=crlf\n*.bin filter=lfs\n*.txt ident\n",
                  "data/a.csv" = "x,y\n1,2\n", "data/b c.csv" = "x\r\n3\r\n", "caf\u00e9/d.txt" = "$Id$",
                  "e.bin" = lfs, "empty.csv" = "", "copy.csv" = "x,y\n1,2\n", "other.csv" = "not wanted")
  url <- local_git_repo(content)
  want <- c("data/a.csv", "data/b c.csv", "caf\u00e9/d.txt", "e.bin", "empty.csv", "copy.csv", "gone.csv", "other.csv")
  cache <- withr::local_tempdir()
  size <- unname(vapply(want, function(f) length(charToRaw(enc2utf8(content[[f]] %||% "abc"))), 1L))
  size[8] <- 3 # the listed size is another: not the file that was listed
  files <- data.frame(repo_url = "r", file_name = basename(want), file_path = want, file_size = size,
                      file_location = NA_character_, .cache_path = file.path(cache, seq_along(want), "f"))
  before <- list.files(tempdir(), "^repo-git-")
  expect_no_message(got <- .download_git_to_cache(files, 1:8, url, want, protocol = "file"))
  expect_equal(got$file_location, c(files$.cache_path[1:6], NA, NA))
  for (i in 1:6) expect_identical(readBin(got$file_location[i], "raw", 1000), charToRaw(enc2utf8(content[[want[i]]])))
  expect_equal(list.files(tempdir(), "^repo-git-"), before)

  # in parts, and two rows for one file
  files$.cache_path <- file.path(cache, "parts", c(1:6, 1, 8))
  got <- .download_git_to_cache(files[c(1:6, 1), ], 1:7, url, want[c(1:6, 1)], branch = "main", protocol = "file", part_bytes = 5)
  expect_equal(is.na(got$file_location), rep(FALSE, 7))

  # git fails, or there is no time: a message, and no location
  expect_message(got <- .download_git_to_cache(files, 1:8, url, want, branch = "none", protocol = "file"), "git failed")
  expect_true(all(is.na(got$file_location)))
  expect_message(got <- .download_git_to_cache(files, 1:8, url, want, seconds = function() 0, protocol = "file"), "no time left")
  expect_true(all(is.na(got$file_location)))
  # only the protocol asked for
  expect_message(.download_git_to_cache(files, 1:8, url, want), "not allowed")
})

test_that(".git_source gives the repository, the branch and the key on one line", {
  local_mocked_bindings(.key_use = function(service, ...) if (service == "github") strrep("k", 93) else "")
  gh <- data.frame(repo_url = "https://github.com/a/b", file_path = c("x/y z.csv", "w.R"), file_name = c("y z.csv", "w.R"),
                   file_url = paste0("https://raw.githubusercontent.com/a/b/main/", c("x/y%20z.csv", "w.R")))
  from <- .git_source(gh, 1:2)
  expect_equal(from[c("url", "branch", "path")], list(url = "https://github.com/a/b.git", branch = NULL, path = gh$file_path))
  # a line break in it made GitHub refuse the request
  expect_false(grepl("\n", from$header))
  expect_equal(rawToChar(jsonlite::base64_dec(sub("Authorization: Basic ", "", from$header))),
               paste0("x-access-token:", strrep("k", 93)))
  # behind an OSF project, by the files' addresses
  osf <- transform(gh, repo_url = "https://osf.io/abcde", file_path = paste0("github/", file_path))
  expect_equal(.git_source(osf, 1:2)[c("url", "branch", "path")],
               list(url = "https://github.com/a/b.git", branch = "main", path = gh$file_path))
  gl <- transform(gh, repo_url = "https://gitlab.com/a/sub/b", file_url = "u")
  expect_equal(.git_source(gl, 1:2), list(url = "https://gitlab.com/a/sub/b.git", branch = NULL, header = NULL, path = gh$file_path))
  expect_null(.git_source(transform(gh, repo_url = "https://zenodo.org/records/1", file_url = "u"), 1:2))
})

test_that("many files of a repository that is not fetched as an archive are fetched with git", {
  n <- 60
  # 2 GB: too large for one archive
  files <- data.frame(repo_url = "https://github.com/lab/big", file_name = sprintf("d%02d.csv", 1:n),
                      file_path = sprintf("data/d%02d.csv", 1:n), file_size = 5,
                      file_url = sprintf("https://raw.githubusercontent.com/lab/big/main/data/d%02d.csv", 1:n))
  listing <- rbind(files, transform(files[1, ], file_name = "big.bin", file_path = "big.bin", file_size = 2e9))
  by_git <- 0L
  one <- character(0)
  local_mocked_bindings(
    .git_available = function() TRUE,
    .key_use = function(...) "",
    .download_git_to_cache = function(files, row_idx, ...) {
      by_git <<- length(row_idx)
      for (i in row_idx[-1]) {
        dir.create(dirname(files$.cache_path[i]), showWarnings = FALSE, recursive = TRUE)
        writeLines("1234", files$.cache_path[i], sep = "\n")
        files$file_location[i] <- files$.cache_path[i]
      }
      files
    },
    .download_one = function(url, dest, ...) {
      one <<- c(one, url)
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      writeLines("1234", dest, sep = "\n")
      NA_character_
    })
  get <- function(rows) {
    withr::local_options(metacheck.repo_cache.session_dir = withr::local_tempdir())
    suppressMessages(download_repo_files(files[rows, ], repo_listing = listing, cache = FALSE))
  }
  got <- get(1:n)
  expect_equal(by_git, n)
  # the one git did not bring is fetched by its address
  expect_length(one, 1)
  expect_false(anyNA(got$file_location))
  # not for a few files, nor without git
  by_git <- 0L
  one <- character(0)
  get(1:20)
  expect_equal(by_git, 0)
  expect_length(one, 20)
  local_mocked_bindings(.git_available = function() FALSE)
  one <- character(0)
  get(1:n)
  expect_equal(by_git, 0)
  expect_length(one, n)
})
