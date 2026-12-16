test_that(".onLoad", {
  op.defaults <- c(
    metacheck.llm_max_calls = 30L,
    metacheck.llm.use = FALSE,
    metacheck.osf.delay = 0,
    metacheck.osf.api = "https://api.osf.io/v2"
  )
  ops <- c(names(op.defaults), "metacheck.llm.model")
  # the options are as they were after the test
  withr::local_options(stats::setNames(lapply(ops, getOption), ops))
  # no LLM key in the environment, whatever this computer has
  vars <- metacheck:::.llm_key_vars()
  withr::local_envvar(stats::setNames(rep(NA_character_, length(vars)), vars))
  unset <- function() options(stats::setNames(rep(list(NULL), length(ops)), ops))

  unset()
  expect_true(sapply(ops, getOption) |> sapply(is.null) |> all())
  metacheck:::.onLoad()
  expect_equal(sapply(names(op.defaults), getOption), op.defaults)
  # without a key, no provider
  expect_null(getOption("metacheck.llm.model"))

  # a key makes its provider the default, whichever provider it is
  for (provider in names(vars)) {
    withr::with_envvar(stats::setNames("key", vars[[provider]]), {
      unset()
      metacheck:::.onLoad()
      expect_identical(getOption("metacheck.llm.model"), provider)
    })
  }

  # with several keys, the first in the list wins
  withr::with_envvar(stats::setNames(c("key", "key"), vars[c(3, 2)]), {
    unset()
    metacheck:::.onLoad()
    expect_identical(getOption("metacheck.llm.model"), names(vars)[2])
  })

  # an option already set is kept
  withr::with_envvar(stats::setNames("key", vars[[1]]), {
    unset()
    options(metacheck.llm.model = "chosen/model")
    metacheck:::.onLoad()
    expect_identical(getOption("metacheck.llm.model"), "chosen/model")
  })
})

test_that(".onAttach", {
  op <- capture_message(metacheck:::.onAttach())
  expect_true(grepl("Welcome to metacheck", op))
  expect_true(grepl("This is beta software", op))
})


test_that("llm_use", {
  withr::defer(llm_use(FALSE))
  expect_true(is.function(metacheck::llm_use))
  expect_no_error(helplist <- help(llm_use, metacheck))

  expect_error(llm_use("G"))
  expect_invisible(llm_use(TRUE))
  expect_visible(llm_use())

  expect_equal(llm_use(FALSE), FALSE)
  expect_equal(llm_use(), FALSE)
  expect_equal(llm_use(TRUE), TRUE)
  expect_equal(getOption("metacheck.llm.use"), TRUE)
  expect_equal(llm_use(0), FALSE)
  expect_equal(llm_use("FALSE"), FALSE)

  # llm_use() only true if online & API
  llm_use(1)
  expect_equal(getOption("metacheck.llm.use"), TRUE)
  llm_use("TRUE")
  expect_equal(getOption("metacheck.llm.use"), TRUE)
})

test_that("email", {
  orig <- email()
  e <- "debruine@gmail.com"
  expect_invisible(email(email = e))
  expect_error(email("email"))
  expect_equal(email(), e)
  expect_equal(email(email = e), e)
  expect_equal(email(), e)
  expect_visible(email())
  email(orig)
})


test_that(".batch_query", {
  expect_true(is.function(metacheck:::.batch_query))

  expect_error(.batch_query())

  urls <- c()
  obs <- .batch_query(urls)
  exp <- list()
  expect_equal(obs, exp)

  urls <- "notawebsite"
  expect_warning(obs <- .batch_query(urls), "notawebsite")

  # skip_api("httpbin.org")

  urls <- "https://httpbin.org/get"
  obs <- .batch_query(urls)
  expect_equal(length(obs), 1)

  urls <- c("https://httpbin.org/status/429",
            "https://httpbin.org/status/404",
            "https://httpbin.org/status/200")
  batch_size <- 2
  msg <- "X"
  delay = 0
  obs <- .batch_query(urls, batch_size, msg, delay)
  expect_equal(length(obs), 3)
  expect_equal(obs[[1]]$status_code, 429)
  expect_equal(obs[[2]]$status_code, 404)
  expect_equal(obs[[3]]$status_code, 200)
}, "mock")

test_that(".batch_query goes on after a bad address while web answers are recorded (C-9)", {
  # in the one-by-one route used for recording, a bad address ended the loop,
  # so no address after it was asked
  withr::local_envvar(MOCK_CAPTURE = "TRUE")
  asked <- character(0)
  local_mocked_bindings(req_perform = function(req, ...) {
    asked <<- c(asked, req$url)
    httr2::response(200)
  }, .package = "httr2")
  urls <- c("http://a.example/1", NA, "http://a.example/3")
  expect_warning(obs <- .batch_query(urls, msg = NULL, delay = 0), "Bad URL")
  expect_equal(asked, urls[c(1, 3)])
  expect_equal(vapply(obs, is.null, TRUE), c(FALSE, TRUE, FALSE))
})

test_that(".batch_query sets a per-request timeout, default and overridden", {
  # Regression test for a real production hang (confirmed live 2026-09-07,
  # Cooper corpus rerun): req_perform_sequential() has no timeout of its own,
  # so a connection the remote accepts but then stalls on (no error, no
  # close, just silence) blocks forever. This is the shared query helper
  # behind every repository/API integration in the package (OSF, Dataverse,
  # Dryad, Figshare, Zenodo, Crossref, ...) -- the actual hang was
  # zenodo_info()'s call here, stuck over an hour on one Zenodo record lookup.
  captured <- NULL
  local_mocked_bindings(
    req_perform_sequential = function(reqs, ...) {
      captured <<- reqs
      stop("stop before any real request -- only inspecting req$options")
    },
    .package = "httr2"
  )

  tryCatch(.batch_query("https://example.org/a"), error = function(e) NULL)
  expect_equal(captured[[1]]$options$timeout_ms, 60000)  # 60s default

  tryCatch(.batch_query("https://example.org/a", timeout_s = 5),
          error = function(e) NULL)
  expect_equal(captured[[1]]$options$timeout_ms, 5000)
})


test_that(".batch_query normalizes a connection-level failure to NULL", {
  # Regression test for a real crash (confirmed live 2026-09-16, Cooper
  # corpus rerun / 4TU DOI investigation): req_error(is_error = \(resp) FALSE)
  # only suppresses errors on a real HTTP status, not a connection-level
  # failure (timeout, DNS, dropped connection). req_perform_sequential's
  # on_error = "continue" still returns something for that slot, but an
  # httr2_failure condition object rather than an httr2_response -- and
  # every archive-*.R caller (dryad_info, figshare_info, dataverse_info,
  # mendeley_info, dataone_info, gitlab_info, reshare_info, ...) checks only
  # is.null(resp) before calling httr2::resp_status(resp), which errors
  # ("resp must be an HTTP response object") on an httr2_failure. This
  # normalizes any non-response result to NULL here, once, so every
  # existing is.null(resp) check downstream already does the right thing.
  failure <- structure(
    list(message = "Failed to connect"),
    class = c("httr2_failure", "error", "condition")
  )
  local_mocked_bindings(
    req_perform_sequential = function(reqs, ...) list(failure),
    .package = "httr2"
  )

  obs <- .batch_query("https://example.org/a")
  expect_equal(obs, list(NULL))
})


test_that(".batch_query waits between batches but not after the last one", local({
  # Regression test (2026-10-13 survey): the courtesy delay ran after EVERY
  # batch, including the last, so a single-URL lookup -- what every *_info()
  # record query sends -- paid a flat extra `delay` with no request after it
  # to pace. Sys.sleep() is in base R and cannot be mocked, so this is timed:
  # requests are answered instantly by the mock, leaving the delay as the
  # only time spent. The bounds are wide so a slow machine cannot fail it.
  n_calls <- 0
  local_mocked_bindings(
    req_perform_sequential = function(reqs, ...) {
      n_calls <<- n_calls + 1
      lapply(reqs, \(r) httr2::response(status_code = 200))
    },
    .package = "httr2"
  )

  # one URL, one batch: no sleep at all
  t1 <- system.time(obs <- .batch_query("https://example.org/a", msg = NULL,
                                        delay = 2))[["elapsed"]]
  expect_length(obs, 1)
  expect_lt(t1, 1.5)

  # three URLs in batches of two: one sleep, between batch 1 and batch 2
  t2 <- system.time(obs <- .batch_query(
    paste0("https://example.org/", 1:3), batch_size = 2, msg = NULL,
    delay = 1))[["elapsed"]]
  expect_length(obs, 3)
  expect_gte(t2, 0.9)
  expect_lt(t2, 1.9)
  expect_equal(n_calls, 3)   # 1 batch, then 2 batches
}))


test_that("path_sanitize", {
  expect_true(is.function(metacheck::path_sanitize))
  expect_no_error(helplist <- help(path_sanitize, metacheck))

  expect_error(path_sanitize())

  # defaults
  path <- " has/ spaces/\\backslashes/><|?chars/.dot.is.ok "
  obs <- path_sanitize(path)
  exp <- "has/_spaces/_backslashes/_chars/.dot.is.ok"
  expect_equal(exp, obs)

  # replacement
  obs <- path_sanitize(path, replacement = "~")
  exp <- "has/~spaces/~backslashes/~chars/.dot.is.ok"
  expect_equal(exp, obs)

  # remove_whitespace
  obs <- path_sanitize(path, remove_whitespace = FALSE)
  exp <- "has/ spaces/_backslashes/_chars/.dot.is.ok"
  expect_equal(exp, obs)

  # keep_sep
  obs <- path_sanitize(path, keep_sep = FALSE)
  exp <- "has_spaces_backslashes_chars_.dot.is.ok"
  expect_equal(exp, obs)
})

test_that(".portable_path changes names some operating system cannot write (#557)", {
  # characters not allowed in a Windows name, and control characters
  expect_equal(.portable_path("Title: a subtitle/code*1?.R"), "Title_ a subtitle/code_1_.R")
  expect_equal(.portable_path('a<b>c"d|e.csv'), "a_b_c_d_e.csv")
  expect_equal(.portable_path("Icon\r"), "Icon_")
  # Windows drops a final dot or space, so "x " and "x" would be different folders elsewhere
  expect_equal(.portable_path("day_files /Rabdeau_et_al./a.csv"), "day_files/Rabdeau_et_al/a.csv")
  # reserved names, in any case and with any extension
  expect_equal(.portable_path(c("CON", "data/nul.txt", "lpt1.csv")), c("_CON", "data/_nul.txt", "_lpt1.csv"))
  # a backslash separates folders on Windows only
  expect_equal(.portable_path("a\\b.csv"), "a/b.csv")
  # names that are fine stay as they are
  expect_equal(.portable_path(c("data/a b-c_d.e.csv", "console.R", NA)), c("data/a b-c_d.e.csv", "console.R", NA))
  # a name of only dots or spaces keeps a name; "." and ".." are left to the caller
  expect_equal(.portable_path(c("a/.../b", " /b", "../b")), c("a/_/b", "_/b", "../b"))
})

test_that(".safe_write_path makes each part portable but keeps a drive (#557)", {
  expect_equal(.safe_write_path("C:/x/a:b.txt"), "C:/x/a_b.txt")
  expect_equal(.safe_write_path("/x/y: z/a.txt"), "/x/y_ z/a.txt")
  expect_equal(.safe_write_path("x/a.txt"), "x/a.txt")
})

test_that(".safe_write_path keeps the folders of `root`, unless that is not enough (#699)", {
  skip_on_os(c("mac", "linux", "solaris"))   # the 250-character limit is Windows' only
  base <- file.path(gsub("\\\\", "/", tempdir()), strrep("b", 50))
  root <- file.path(base, paste0("repo_", strrep("r", 50)))   # a folder name over 40
  path <- file.path(root, strrep("m", 100), paste0(strrep("f", 80), ".csv"))
  # without root, the repository's folder is shortened too
  p0 <- suppressWarnings(.safe_write_path(path))
  expect_false(startsWith(p0, paste0(root, "/")))
  # with root, only the part below it
  p1 <- suppressWarnings(.safe_write_path(path, root = root))
  expect_true(startsWith(p1, paste0(root, "/")))
  expect_lte(nchar(normalizePath(p1, winslash = "/", mustWork = FALSE)), .max_path_chars)
  expect_match(p1, "[.]csv$")
  # a root that alone is too long: shortened as before
  long_root <- file.path(base, strrep("q", 250))
  p2 <- suppressWarnings(.safe_write_path(file.path(long_root, "a.csv"), root = long_root))
  expect_false(startsWith(p2, paste0(long_root, "/")))
  # a path not below root: shortened as before
  expect_equal(suppressWarnings(.safe_write_path(path, root = file.path(tempdir(), "other"))), p0)
})

test_that(".url_decode keeps a % that starts no code, where URLdecode dropped or stopped", {
  # utils::URLdecode() warned, made "50%" "50" and "a%2" "a", and stopped on
  # "bad%zz.png" and "%00"
  expect_no_warning(out <- .url_decode(c("a%20b", "50%", "a%2", "bad%zz.png",
                                         "x%00y", "plain", NA, "%3A%2f")))
  expect_equal(out, c("a b", "50%", "a%2", "bad%zz.png", "x%00y", "plain", NA, ":/"))
  expect_equal(.url_decode(character(0)), character(0))
})

test_that(".zip_member_target makes a member's name portable and still refuses leaving the folder (#557)", {
  expect_equal(.zip_member_target("File S5/ Almont*1.jpg", "dest"), "dest/File S5/ Almont_1.jpg")
  expect_true(is.na(.zip_member_target("../x.csv", "dest")))
})

test_that(".pkg_problem tells a package that is not installed from one that cannot be loaded (#620)", {
  expect_true(is.na(.pkg_problem("stats")))
  expect_equal(.pkg_problem("notapkgzzz"), "the R package 'notapkgzzz' is not installed")

  # a package that is installed but stops while loading
  skip_if_quick()
  src <- file.path(withr::local_tempdir(), "brokenpkgzzz")
  dir.create(file.path(src, "R"), recursive = TRUE)
  writeLines(c("Package: brokenpkgzzz", "Version: 0.0.1", "Title: Test", "Description: Test.",
               "License: MIT", "Encoding: UTF-8"), file.path(src, "DESCRIPTION"))
  writeLines("", file.path(src, "NAMESPACE"))
  writeLines(".onLoad <- function(libname, pkgname) stop(\"unable to load shared object 'brokenpkgzzz.so'\")",
             file.path(src, "R", "zzz.R"))
  lib <- withr::local_tempdir()
  # without the test load, which removes a package that does not load
  suppressMessages(utils::install.packages(src, lib = lib, repos = NULL, type = "source", quiet = TRUE,
                                           INSTALL_opts = "--no-test-load"))
  withr::local_libpaths(lib, action = "prefix")
  problem <- .pkg_problem("brokenpkgzzz")
  expect_match(problem, "the R package 'brokenpkgzzz' is installed (in ", fixed = TRUE)
  expect_match(problem, "but cannot be loaded on this computer", fixed = TRUE)
  expect_match(problem, "unable to load shared object", fixed = TRUE)
  expect_match(problem, "built for another version of the operating system", fixed = TRUE)

  # module_run() says so too, instead of "not installed"
  mod <- file.path(withr::local_tempdir(), "needs_broken.R")
  writeLines(c("#' Needs a broken package", "#'", "#' @description", "#' Test.", "#'",
               "#' @import brokenpkgzzz", "#'", "#' @param paper a paper",
               "#' @returns a list", "needs_broken <- function(paper) list(traffic_light = \"na\")"), mod)
  expect_error(module_run(test_paper(), mod), "is installed (in ", fixed = TRUE)
})

test_that("module_run says when a package a module needs is not installed (#620)", {
  mod <- file.path(withr::local_tempdir(), "needs_missing.R")
  writeLines(c("#' Needs a missing package", "#'", "#' @description", "#' Test.", "#'",
               "#' @import notapkgzzz", "#'", "#' @param paper a paper",
               "#' @returns a list", "needs_missing <- function(paper) list(traffic_light = \"na\")"), mod)
  expect_error(module_run(test_paper(), mod),
               "cannot run: the R package 'notapkgzzz' is not installed.", fixed = TRUE)
})

test_that("module_run names how to install a package only on GitHub (#223)", {
  module_lines <- function(func, import) {
    c("#' Needs packages", "#'", "#' @description", "#' Test.", "#'", import,
      "#'", "#' @param paper a paper", "#' @returns a list",
      paste0(func, " <- function(paper) list(traffic_light = \"na\")"))
  }
  dir <- withr::local_tempdir()

  # @import owner/pkg
  mod <- file.path(dir, "needs_github.R")
  writeLines(module_lines("needs_github", "#' @import someone/notapkgzzz"), mod)
  expect_error(module_run(test_paper(), mod),
               paste0("cannot run: the R package 'notapkgzzz' is not installed; ",
                      "install it from GitHub with remotes::install_github(\"someone/notapkgzzz\")."),
               fixed = TRUE)

  # @importFrom owner/pkg fun
  mod <- file.path(dir, "needs_github_fun.R")
  writeLines(module_lines("needs_github_fun", "#' @importFrom someone/notapkgzzz f"), mod)
  expect_error(module_run(test_paper(), mod),
               "'notapkgzzz::f' is required, but the R package 'notapkgzzz' is not installed; install it from GitHub",
               fixed = TRUE)

  # an installed package named with its GitHub repository is loaded by its name
  mod <- file.path(dir, "has_github.R")
  writeLines(module_lines("has_github", "#' @import tidyverse/dplyr"), mod)
  expect_equal(module_run(test_paper(), mod)$traffic_light, "na")

  # one @import line can name several packages
  mod <- file.path(dir, "needs_two.R")
  writeLines(module_lines("needs_two", "#' @import dplyr tidyr"), mod)
  expect_equal(module_run(test_paper(), mod)$traffic_light, "na")
})

test_that(".meta_col and its helpers turn a deposit's people and text into one string per row (#634)", {
  # Zenodo: a list of people with name and ORCID; Figshare: a vector of names;
  # Dryad: a data frame with first and last names
  df <- data.frame(id = 1:3)
  df$creators <- list(
    list(list(name = "Päll, Taavi", orcid = "0000-0001-7606-675X"), list(name = "Tenson, Tanel")),
    c("Daxue Kan", "Ann Lee"),
    data.frame(firstName = "Jo", lastName = "Smith", orcid = "0000-0002-0260-3601"))
  expect_equal(metacheck:::.meta_col(df, c("creators", "authors"), metacheck:::.meta_people),
               c("Päll, Taavi; Tenson, Tanel", "Daxue Kan; Ann Lee", "Jo Smith"))
  expect_equal(metacheck:::.meta_col(df, "creators", metacheck:::.meta_orcids),
               c("0000-0001-7606-675X", NA, "0000-0002-0260-3601"))
  # a missing column, an empty table
  expect_equal(metacheck:::.meta_col(df, "keywords", metacheck:::.meta_people), rep(NA_character_, 3))
  expect_equal(metacheck:::.meta_col(df[0, , drop = FALSE], "creators", metacheck:::.meta_people), character(0))
  # text without HTML, shortened
  expect_equal(metacheck:::.meta_text("<p>We analysed&nbsp;the   field</p>"), "We analysed the field")
  expect_equal(nchar(metacheck:::.meta_text(strrep("a", 2000), 100)), 100)
  # a missing value stays missing and is not the text "NA"
  expect_true(is.na(metacheck:::.meta_text(NA)))
  expect_true(is.na(metacheck:::.meta_text(list(NA_character_, NA))))
  expect_equal(metacheck:::.meta_text(c(NA, "a title")), "a title")
  expect_equal(metacheck:::.meta_text(""), "")
  expect_equal(metacheck:::.meta_text(list()), "")
  expect_equal(metacheck:::.meta_col(data.frame(title = c(NA, "T")), "title", metacheck:::.meta_text),
               c(NA, "T"))
})

test_that(".lfs_pointer_size() tells a Git LFS pointer from other files (#700)", {
  d <- file.path(tempdir(), "lfs700"); unlink(d, recursive = TRUE); dir.create(d)
  withr::defer(unlink(d, recursive = TRUE))
  writeLines(c("version https://git-lfs.github.com/spec/v1",
               "oid sha256:4d7a214614ab2935c943f9e0ff69d22eadbb8f32b1258daaa5e2ca24d17e2393",
               "size 734003200"), file.path(d, "large_data.csv"))
  writeLines(c("version https://git-lfs.github.com/spec/v1", "oid sha256:ab"), file.path(d, "nosize.csv"))
  writeLines(c("a,b", "1,2"), file.path(d, "real.csv"))
  f <- file.path(d, c("large_data.csv", "nosize.csv", "real.csv", "absent.csv"))
  expect_equal(.lfs_pointer_size(f), c(734003200, -1, NA, NA))
  txt <- .lfs_pointer_text("git_lfs/large_data.csv", 734003200)
  expect_match(txt$summary, "^1 file is a Git LFS pointer")
  expect_true("- `git_lfs/large_data.csv` (the file itself is 700.0 MB)" %in% txt$report)
  expect_null(.lfs_pointer_text(character(0), numeric(0))$summary)
})
