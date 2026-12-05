# The results of the three modules for the demo repository, as if it had been
# read from a web address: the same tables, with `url` as the repository.
web_results <- function(url) {
  repo <- demofile("repo")
  args <- list(repo_check = list(local_path = repo, local_only = TRUE),
               data_check = list(local_only = TRUE), codebook_check = list(local_only = TRUE))
  ops <- suppressMessages(report_module_run(test_paper(), names(args), args = args))
  for (m in c("repo_check", "data_check")) {
    ops[[m]]$table$repo_url <- rep(url, nrow(ops[[m]]$table))
    if (is.data.frame(ops[[m]]$structure)) ops[[m]]$structure$repo_url <- rep(url, nrow(ops[[m]]$structure))
  }
  ops
}

read_graph <- function(dir) {
  graph <- jsonlite::fromJSON(file.path(dir, "ro-crate-metadata.json"), simplifyVector = FALSE)[["@graph"]]
  stats::setNames(graph, vapply(graph, `[[`, "", "@id"))
}

test_that("each module adds its part to the description of a repository", {
  withr::local_options(metacheck.cache.dir = withr::local_tempdir(), metacheck.metadata = NULL)
  rm(list = ls(.metadata_session), envir = .metadata_session)
  url <- "https://example.org/some/repository"
  ops <- web_results(url)
  dir <- .metadata_repo_dir(url)
  expect_equal(dirname(dir), metadata_cache_dir())
  expect_equal(basename(dirname(dir)), ".metacheck_metadata")
  expect_equal(basename(dir), basename(.repo_cache_subdir(url, cache = TRUE)))

  # one downloaded file in the cache of files; the others were not downloaded
  repo <- demofile("repo")
  cached <- .repo_cache_path(url, "data/raw/stroop_raw.csv", cache = TRUE)
  dir.create(dirname(cached), recursive = TRUE)
  file.copy(file.path(repo, "data/raw/stroop_raw.csv"), cached)

  # repo_check: the list of files
  .metadata_after_module("repo_check", ops$repo_check, list(cache = TRUE))
  g <- read_graph(dir)
  expect_equal(g[["./"]]$url, url)
  expect_setequal(vapply(g[["./"]]$hasPart, `[[`, "", "@id"), ops$repo_check$table$file_path)
  csv <- g[["data/raw/stroop_raw.csv"]]
  expect_true(csv[["metacheck:stored"]])
  expect_equal(csv$sha256, .sha256_file(cached))
  expect_equal(csv$contentSize, as.character(file.size(cached)))
  other <- g[["data/stroop_data.csv"]]
  expect_false(other[["metacheck:stored"]])
  expect_null(other$sha256)
  expect_equal(other[["metacheck:dataType"]], "data")
  expect_false(any(vapply(g, function(e) identical(e[["@type"]], "PropertyValue"), logical(1))))

  # data_check: the variables of the data tables
  .metadata_after_module("data_check", ops$data_check, list(cache = TRUE))
  g <- read_graph(dir)
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), g)
  expect_equal(length(vars), nrow(ops$data_check$table))
  expect_equal(g[["data/raw/stroop_raw.csv"]]$caseQuantity,
               nrow(utils::read.csv(file.path(repo, "data/raw/stroop_raw.csv"))))
  expect_false(any(vapply(vars, function(v) !is.null(v$description), logical(1))))
  expect_setequal(vapply(g[["./"]]$hasPart, `[[`, "", "@id"), ops$repo_check$table$file_path)

  # codebook_check: the labels, without a cache argument of its own
  .metadata_after_module("codebook_check", ops$codebook_check, list())
  g <- read_graph(dir)
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), g)
  labelled <- sum(ops$codebook_check$table$label_status %in% c("labelled", "llm"))
  expect_gt(labelled, 0)
  expect_equal(sum(vapply(vars, function(v) !is.null(v$description), logical(1))), labelled)

  # the cache overview shows the folder
  info <- suppressMessages(metacheck_cache_info())
  expect_equal(info$path[info$cache == "metadata"], metadata_cache_dir())
})

test_that("a downloaded file is hashed once", {
  withr::local_options(metacheck.cache.dir = withr::local_tempdir(), metacheck.metadata = NULL)
  rm(list = ls(.metadata_session), envir = .metadata_session)
  url <- "https://example.org/another/repository"
  ops <- web_results(url)
  cached <- .repo_cache_path(url, "data/raw/stroop_raw.csv", cache = TRUE)
  dir.create(dirname(cached), recursive = TRUE)
  file.copy(file.path(demofile("repo"), "data/raw/stroop_raw.csv"), cached)
  .metadata_after_module("repo_check", ops$repo_check, list(cache = TRUE))
  dir <- .metadata_repo_dir(url)
  # a wrong hash kept for the unchanged file is used again, so it was not hashed anew
  parts <- readRDS(file.path(dir, "parts.rds"))
  parts$hashes$sha256 <- "kept"
  saveRDS(parts, file.path(dir, "parts.rds"))
  .metadata_after_module("data_check", ops$data_check, list(cache = TRUE))
  expect_equal(read_graph(dir)[["data/raw/stroop_raw.csv"]]$sha256, "kept")
  # a changed file is hashed again
  cat("1,2,3\n", file = cached, append = TRUE)
  .metadata_after_module("data_check", ops$data_check, list(cache = TRUE))
  expect_equal(read_graph(dir)[["data/raw/stroop_raw.csv"]]$sha256, .sha256_file(cached))
})

test_that("the description is written only when asked for", {
  root <- withr::local_tempdir()
  withr::local_options(metacheck.cache.dir = root, metacheck.metadata = NULL)
  rm(list = ls(.metadata_session), envir = .metadata_session)
  url <- "https://example.org/third/repository"
  ops <- web_results(url)
  dir <- .metadata_repo_dir(url)

  # without a cache: nothing, also not from codebook_check
  .metadata_after_module("repo_check", ops$repo_check, list(cache = FALSE))
  .metadata_after_module("data_check", ops$data_check, list())
  .metadata_after_module("codebook_check", ops$codebook_check, list())
  expect_false(dir.exists(metadata_cache_dir()))

  # the option switches it off with a cache, and on without one
  withr::with_options(list(metacheck.metadata = FALSE), {
    .metadata_after_module("repo_check", ops$repo_check, list(cache = TRUE))
    .metadata_after_module("codebook_check", ops$codebook_check, list())
  })
  expect_false(dir.exists(metadata_cache_dir()))
  withr::with_options(list(metacheck.metadata = TRUE),
                      .metadata_after_module("repo_check", ops$repo_check, list()))
  expect_true(file.exists(file.path(dir, "ro-crate-metadata.json")))

  # another module's result is never written
  expect_null(.metadata_after_module("power", list(table = ops$repo_check$table), list(cache = TRUE)))
})

test_that("a folder on the computer and a failure write nothing and stop nothing", {
  root <- withr::local_tempdir()
  withr::local_options(metacheck.cache.dir = root, metacheck.metadata = NULL)
  rm(list = ls(.metadata_session), envir = .metadata_session)
  # a real run on a local folder, with a cache: no entry, and no file in the folder read
  repo <- withr::local_tempdir()
  file.copy(list.files(demofile("repo"), full.names = TRUE), repo, recursive = TRUE)
  before <- list.files(repo, recursive = TRUE, all.files = TRUE)
  res <- suppressMessages(module_run(test_paper(), "repo_check", local_path = repo, local_only = TRUE, cache = TRUE))
  expect_s3_class(res, "metacheck_module_output")
  expect_equal(list.files(repo, recursive = TRUE, all.files = TRUE), before)
  expect_equal(length(list.files(metadata_cache_dir())), 0)

  # a result that cannot be described does not raise an error
  bad <- list(table = data.frame(repo_url = "https://example.org/x", file_path = NA_character_))
  expect_no_error(.metadata_after_module("repo_check", bad, list(cache = TRUE)))
  expect_no_error(.metadata_after_module("data_check", list(table = "not a table"), list(cache = TRUE)))
})
