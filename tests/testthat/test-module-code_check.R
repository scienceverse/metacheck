test_that("code_check offline", {
  module <- "code_check"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no relevant text
  paper <- test_paper("no text")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "na")
  # A typed zero-row data frame, not NULL, since e213d79 ("fix empty-result
  # schema loss on batch runs") -- the empty case now keeps its expected
  # columns (file_name, repo_url, language) so bind_rows() across batches
  # doesn't silently drop this paper's schema.
  expect_equal(nrow(mo$table), 0)
  expect_true(all(c("file_name", "repo_url", "language") %in% names(mo$table)))
  exp <- data.frame(paper_id = paper$paper_id,
                    code_n = 0)
  expect_equal(mo$summary_table, exp)
  expect_match(mo$summary_text, "0")
  expect_match(mo$report, "0")
})


test_that("OSF no files", {
  # OSF but no R files

  module <- "code_check"
  paper <- test_paper(url = "https://osf.io/y6a34")
  mo <- module_run(paper, module)

  expect_equal(mo$traffic_light, "na")
  exp <- data.frame(paper_id = paper$paper_id,
                    code_n = 0)
  expect_equal(mo$summary_table, exp)
  expect_match(mo$summary_text, "0")
  expect_match(mo$report, "0")
}, "mock")

test_that("no code files", {
  module <- "code_check"
  paper <- test_paper(url = "https://osf.io/m4nbv")
  mo <- module_run(paper, module)

  exp <- data.frame(paper_id = paper$paper_id,
                    code_n = 0)
  expect_equal(mo$summary_table, exp)

  # JASP is listed alongside the analysed languages (see `listed_langs` in the
  # module): a .jasp is a binary bundle we count but do not parse. Mplus and
  # MATLAB were added to `listed_langs` alongside JASP/R/SAS/SPSS/Stata, and
  # Python (.py and .ipynb) after them.
  exp <- "We found 0 R, 0 Python, 0 SAS, 0 SPSS, 0 Stata, 0 Mplus, 0 MATLAB, and 0 JASP code files."
  expect_equal(mo$summary_text, exp)
  expect_equal(mo$report, exp)
}, "mock")

test_that("OSF", {
  skip_if_quick()

  module <- "code_check"
  paper <- test_paper(url = "https://osf.io/629bx")
  mo <- module_run(paper, module)

  expect_equal(mo$traffic_light, "yellow")
  exp <- data.frame(paper_id = paper$paper_id,
                    code_n = 2,
                    code_checked = 2,
                    code_abs_path = 3,
                    code_missing_files = 2)
  # Compared by column name: summary_table has gained columns since this was
  # written (code_setwd now sits between code_abs_path and
  # code_missing_files), which a positional 1:5 comparison mistook for a
  # changed result.
  expect_equal(mo$summary_table[, names(exp)], exp)
}, "mock")

test_that("all code files are checked (no per-repo cap)", {
  # There is no file_limit: every code file in a repo is checked.
  paper <- test_paper()
  local_path <- test_path("fixtures", "demo", "code") # has 25 files
  n_files <- list.files(local_path) |> length()
  mo <- module_run(paper, "code_check", local_path = local_path)
  expect_equal(nrow(mo$table), n_files)
  expect_equal(mo$summary_table$code_n, n_files)
  expect_equal(mo$summary_table$code_checked, n_files)   # all checked
}, "mock")


test_that("multiple paper issue", {
  # https://github.com/scienceverse/metacheck/issues/260
  # Error: Running the module 'code_check' produced errors: arguments imply differing number of rows: 0, 1

  #paper <- psychsci[6:10]

  # problem is multiple papers with no code files
  paper <- paperlist(
    test_paper(url = "https://osf.io/t9j8e/"),
    test_paper()
  )
  mo <- module_run(paper, "code_check")

  expect_setequal(mo$summary_table$paper_id, paper_id(paper))
}, "mock")

test_that("downloaded files keep their analysis results (join regression)", {
  # Code files listed remotely (file_location = NA) are downloaded before the
  # analysis loop, which updates file_location in the checked copies. Results
  # were then joined back onto the original rows by every column — so every
  # downloaded file mismatched on file_location and got all-NA analysis
  # columns: the report claimed "N scripts loaded 0 files" and printed no
  # absolute paths (the collabra.102 case). Offline via a file:// URL.
  withr::local_options(
    metacheck.repo_cache.notified = TRUE,
    metacheck.repo_cache.dir = file.path(tempdir(), "mc-test-codecheck-cache"),
    metacheck.repo_cache.session_dir = file.path(tempdir(), "mc-test-codecheck-session"))

  src <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "# read the data",
    'dat <- read.csv("C:/Users/lisa/project/data.csv")',
    'other <- read.csv("not_in_repo.csv")'
  ), src)

  paper <- test_paper()
  # same shape as a repo_check table row (paper_id is required: the summary
  # step aggregates with .by = paper_id)
  files <- data.frame(
    paper_id = paper_id(paper),
    repo_name = "code-join-regression",
    repo_url = "https://example.org/code-join-regression",
    file_name = "analysis.R",
    file_path = "code/analysis.R",
    file_url = paste0("file:///", gsub("\\\\", "/", src)),
    file_size = file.info(src)$size,
    file_type = "code",
    file_location = NA_character_
  )
  # hand code_check a repo_check result via the module pipeline, so it takes
  # the download path instead of a local_path
  fake_repo <- list(
    module = "repo_check",
    table = files,
    summary_table = data.frame(paper_id = paper_id(paper)),
    paper = paper
  )
  class(fake_repo) <- "metacheck_module_output"

  mo <- module_run(fake_repo, "code_check", download = TRUE)

  row <- mo$table[mo$table$file_name == "analysis.R", ]
  expect_true(row$checked)
  expect_gte(row$code_abs_path, 1L)
  expect_match(row$absolute_paths, "lisa")
  expect_equal(row$loaded_files_missing, 2L)
  expect_match(row$loaded_files_missing_names, "not_in_repo.csv")
  expect_gte(mo$summary_table$code_abs_path, 1)
  expect_equal(mo$summary_table$code_missing_files, 2)
  # the report carries the actual paths and counts, not NA
  expect_true(any(grepl("lisa", mo$report, fixed = TRUE)))
  expect_false(any(grepl("loaded 0 files", mo$report, fixed = TRUE)))
})

# code_check() + local_path ----

test_that("code_check reads non-UTF-8 encoded files without NA", {
  # stata_latin1.do: Windows-1252 encoded (non-ASCII bytes invalid in UTF-8)
  # stata_utf16.do:  UTF-16 LE encoded (NUL bytes after every ASCII char)
  # Both previously produced code_lines=0 and percentage_comment=NA
  paper <- test_paper()
  local_path <- test_path("fixtures", "code_files", "stata_latin1.do")
  mo <- module_run(paper, "code_check", local_path = local_path)
  expect_gt(mo$table$code_lines, 0)


  local_path <- test_path("fixtures", "code_files", "stata_utf16.do")
  mo <- module_run(paper, "code_check", local_path = local_path)
  expect_gt(mo$table$code_lines, 0)
})

test_that("code_check local_path errors", {
  # non-existent path propagates as an error
  expect_warning(
    module_run(test_paper(), "code_check", local_path = "/no/such/path/exists"),
    "/no/such/path/exists"
  )
})

test_that("code_check local_path no code files", {
  tmp <- withr::local_tempdir()
  writeLines("x,y\n1,2", file.path(tmp, "data.csv"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)

  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$code_n, 0)
})

test_that("code_check local_path finds code files", {
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "code_check", local_path = local_path)

  expect_equal(mo$traffic_light, "yellow")
  # fixture has analysis.R, analysis_no_comments.R, subdir/helper.R, stata_latin1.do, stata_utf16.do
  expect_equal(mo$summary_table$code_n, 5)
  expect_true(all(c("analysis.R", "analysis_no_comments.R", "helper.R",
                    "stata_latin1.do", "stata_utf16.do") %in% mo$table$file_name))
})

test_that("code_check finds the code in a zip given as local_path, or in a local folder (#757)", {
  # data_check unpacked such a zip, but code_check did not look inside it
  # and reported no code
  d <- withr::local_tempdir()
  src <- file.path(d, "src")
  dir.create(file.path(src, "Code"), recursive = TRUE)
  dir.create(file.path(src, "Data"))
  writeLines(c("# read the data", "x <- read.csv('Data/d.csv')"), file.path(src, "Code", "analysis.R"))
  writeLines(c("a,b", "1,2"), file.path(src, "Data", "d.csv"))
  z <- file.path(d, "box.zip")
  withr::with_dir(src, utils::zip(z, c("Code/analysis.R", "Data/d.csv"), flags = "-q"))
  skip_if_not(file.exists(z), "zip utility unavailable")

  mo <- module_run(test_paper(), "code_check", local_path = z, local_only = TRUE)
  expect_equal(mo$summary_table$code_n, 1)
  expect_equal(mo$table$file_name, "analysis.R")
  expect_equal(mo$table$file_path, "box.zip/Code/analysis.R")
  expect_equal(mo$table$language, "R")

  folder <- file.path(d, "folder")
  dir.create(folder)
  file.copy(z, folder)
  mo <- module_run(test_paper(), "code_check", local_path = folder, local_only = TRUE)
  expect_equal(mo$summary_table$code_n, 1)
  expect_equal(mo$table$file_name, "analysis.R")
})

test_that("code_check local_path names the files in its report table", {
  # A local file has no web address; its name was turned into a link to that
  # missing address, which left the File Name column empty (NA).
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "code_check", local_path = local_path)
  tbl <- paste(mo$report, collapse = "\n")
  expect_false(grepl("\"File Name\" = c(NA", tbl, fixed = TRUE))
  # shown by the path in the folder
  expect_true(grepl("subdir/helper.R", tbl, fixed = TRUE))
  expect_true(grepl("analysis_no_comments.R", tbl, fixed = TRUE))
})

test_that("code_check local_path: present files are not flagged missing", {
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "code_check", local_path = local_path)

  # analysis.R loads data.csv, which IS in the fixture dir
  analysis_row <- mo$table[mo$table$file_name == "analysis.R", ]
  expect_equal(analysis_row$loaded_files_missing, 0)
})

test_that("code_check local_path: absent files are flagged missing", {
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "code_check", local_path = local_path)

  # analysis_no_comments.R loads missing_file.csv, which is NOT in the fixture dir
  no_comments_row <- mo$table[mo$table$file_name == "analysis_no_comments.R", ]
  expect_equal(no_comments_row$loaded_files_missing, 1)
  expect_match(no_comments_row$loaded_files_missing_names, "missing_file.csv")
})

test_that("code_check local_path: files without comments are flagged", {
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "code_check", local_path = local_path)

  no_comments_row <- mo$table[mo$table$file_name == "analysis_no_comments.R", ]
  expect_equal(no_comments_row$percentage_comment, 0)
})

test_that("code_check records loaded packages per file and per paper", {
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "code_check", local_path = local_path)

  # analysis.R loads dplyr + ggplot2; analysis_no_comments.R loads dplyr;
  # the Stata / helper files load nothing.
  by_name <- stats::setNames(mo$table$packages, mo$table$file_name)
  expect_equal(by_name[["analysis.R"]], "dplyr, ggplot2")
  expect_equal(by_name[["analysis_no_comments.R"]], "dplyr")
  expect_equal(by_name[["stata_latin1.do"]], "")

  n_by_name <- stats::setNames(mo$table$packages_n, mo$table$file_name)
  expect_equal(n_by_name[["analysis.R"]], 2L)
  expect_equal(n_by_name[["helper.R"]], 0L)

  # paper-level distinct union: dplyr + ggplot2 = 2
  expect_equal(mo$summary_table$code_packages_n, 2L)
  # The package count left the brief summary_text on purpose (commit 7208868,
  # "trim redundant summary lines"); the full report still states it.
  expect_match(paste(mo$report, collapse = "\n"), "2 distinct packages")
  expect_match(paste(mo$report, collapse = "\n"), "ggplot2")
})

test_that("code_check flags no pinned environment as a reproducibility gap", {
  tmp <- withr::local_tempdir()
  writeLines(c("library(dplyr)", "x <- 1"), file.path(tmp, "analysis.R"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)

  expect_false(mo$summary_table$code_version_pinned)
  expect_match(mo$summary_text, "No pinned")
  expect_true(any(grepl("renv.lock", mo$report, fixed = TRUE)))
})

test_that("code_check gives Python code Python advice on package versions", {
  tmp <- withr::local_tempdir()
  writeLines(c("# analysis", "import numpy as np", "x = np.zeros(3)"), file.path(tmp, "analysis.py"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_false(mo$summary_table$code_version_pinned)
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "No list of Python package versions")
  # no R advice for Python code, in the summary and in the report's
  # paragraph on the environment
  expect_false(grepl("renv", mo$summary_text, fixed = TRUE))
  env_par <- mo$report[[which(mo$report == "#### Reproducible Environment") + 1]]
  expect_false(grepl("renv", env_par, fixed = TRUE))
  expect_match(env_par, "pip freeze", fixed = TRUE)

  writeLines("numpy==1.26.4", file.path(tmp, "requirements.txt"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$summary_table$code_version_pinned)
  expect_equal(mo$traffic_light, "green")
  expect_match(mo$summary_text, "A list of Python packages was found (requirements.txt)", fixed = TRUE)
  expect_true(mo$version_pin$python_pinned)
  # pinned stays about R
  expect_false(mo$version_pin$pinned)
})

test_that(".code_env_pinned", {
  vp <- list(pinned = TRUE, python_pinned = FALSE)
  expect_true(.code_env_pinned(vp, "R"))
  expect_false(.code_env_pinned(vp, "Python"))
  expect_false(.code_env_pinned(vp, c("R", "Python")))
  expect_true(.code_env_pinned(list(pinned = FALSE, python_pinned = TRUE), "Python"))
  # neither R nor Python: the R mechanisms, as before
  expect_true(.code_env_pinned(vp, "SPSS"))
  expect_false(.code_env_pinned(list(pinned = FALSE), "Stata"))
})

test_that("code_check detects a renv.lock and its R version + locked packages", {
  tmp <- withr::local_tempdir()
  writeLines(c("library(dplyr)", "x <- 1"), file.path(tmp, "analysis.R"))
  writeLines(jsonlite::toJSON(list(
    R = list(Version = "4.3.1",
            Repositories = list(list(Name = "CRAN", URL = "https://cran.rstudio.com"))),
    Packages = list(
      dplyr = list(Package = "dplyr", Version = "1.1.3",
                  Source = "Repository", Repository = "CRAN")
    )
  ), auto_unbox = TRUE, pretty = TRUE), file.path(tmp, "renv.lock"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)

  expect_true(mo$summary_table$code_version_pinned)
  expect_match(mo$summary_text, "pinned R/package environment")
  report_txt <- paste(mo$report, collapse = "\n")
  expect_match(report_txt, "renv.lock", fixed = TRUE)
  expect_match(report_txt, "4.3.1", fixed = TRUE)
  expect_match(report_txt, "dplyr", fixed = TRUE)
})

test_that("code_check counts packages and the pinned environment of a folder checked without a paper (K-1)", {
  tmp <- withr::local_tempdir()
  writeLines(c("library(dplyr)", "library(lme4)", "x <- 1"), file.path(tmp, "analysis.R"))
  writeLines('{"R": {"Version": "4.3.1"}, "Packages": {"dplyr": {"Package": "dplyr", "Version": "1.1.4", "Source": "Repository"}}}',
             file.path(tmp, "renv.lock"))

  # without a paper the paper_id is NA, and split() dropped the NA group
  mo <- module_run(NULL, "code_check", local_path = tmp, local_only = TRUE)
  expect_equal(mo$summary_table$code_packages_n, 2L)
  expect_true(mo$summary_table$code_version_pinned)
})

test_that("code_check detects a sessionInfo.txt dump by filename + content", {
  tmp <- withr::local_tempdir()
  writeLines(c("library(dplyr)", "x <- 1"), file.path(tmp, "analysis.R"))
  writeLines(c(
    "R version 4.4.2 (2024-10-31)",
    "Platform: aarch64-apple-darwin20",
    "Running under: macOS Sequoia 15.1"
  ), file.path(tmp, "sessionInfo.txt"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)

  expect_true(mo$summary_table$code_version_pinned)
  report_txt <- paste(mo$report, collapse = "\n")
  expect_match(report_txt, "sessionInfo", fixed = TRUE)
  expect_match(report_txt, "4.4.2", fixed = TRUE)
})

test_that("code_check requires an actual groundhog/checkpoint pin, not just library()", {
  tmp <- withr::local_tempdir()
  # library(groundhog) alone does not pin anything -- must not count.
  writeLines(c("library(groundhog)", "x <- 1"), file.path(tmp, "analysis.R"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_false(mo$summary_table$code_version_pinned)
})

test_that("code_check detects a real groundhog.library() date-pin", {
  tmp <- withr::local_tempdir()
  writeLines(c(
    'groundhog.library("dplyr", "2022-01-01")',
    "x <- 1"
  ), file.path(tmp, "analysis.R"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$summary_table$code_version_pinned)
  expect_match(paste(mo$report, collapse = "\n"), "groundhog", fixed = TRUE)
})

test_that("code_check detects a groundhog date held in a variable, not one in a comment", {
  tmp <- withr::local_tempdir()
  writeLines(c('day <- "2022-01-01"', 'groundhog.library("dplyr", day)'), file.path(tmp, "analysis.R"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$summary_table$code_version_pinned)
  expect_equal(mo$version_pin$pin_dates$date, "2022-01-01")
  expect_match(paste(mo$report, collapse = "\n"), "2022-01-01", fixed = TRUE)

  tmp <- withr::local_tempdir()
  writeLines(c('# groundhog.library("dplyr", "2022-01-01")', "x <- 1"), file.path(tmp, "analysis.R"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_false(mo$summary_table$code_version_pinned)
})

test_that("code_check keeps the package versions of a sessionInfo record", {
  tmp <- withr::local_tempdir()
  writeLines(c("library(lme4)", "x <- 1"), file.path(tmp, "analysis.R"))
  writeLines(c("R version 4.2.0 (2022-04-22)", "other attached packages:", "[1] lme4_1.1-21"),
             file.path(tmp, "sessionInfo.txt"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_equal(mo$version_pin$session_packages$package, "lme4")
  expect_equal(mo$version_pin$session_packages$version, "1.1-21")
  expect_equal(mo$version_pin$session_packages$file_name, "sessionInfo.txt")
  expect_match(paste(mo$report, collapse = "\n"), "lists 1 package version", fixed = TRUE)

  # a README that only names an R version still counts, but lists no packages
  tmp <- withr::local_tempdir()
  writeLines("x <- 1", file.path(tmp, "analysis.R"))
  writeLines("We used R version 4.0.0.", file.path(tmp, "README.md"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true("sessionInfo" %in% mo$version_pin$mechanisms)
  expect_equal(nrow(mo$version_pin$session_packages), 0)
})

test_that("code_check reads a sessionInfo record pasted into a script", {
  record <- c("# R version 4.2.0 (2022-04-22)", "#other attached packages:",
              "#  [1] lme4_1.1-21   dplyr_1.0.7", "#[3] R6_2.5.1")
  tmp <- withr::local_tempdir()
  writeLines(c("library(lme4)", record, "x <- 1"), file.path(tmp, "a.R"))
  writeLines(c(record, "y <- 2"), file.path(tmp, "b.R"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$summary_table$code_version_pinned)
  expect_true("sessionInfo" %in% mo$version_pin$mechanisms)
  expect_setequal(mo$version_pin$session_packages$package, c("lme4", "dplyr", "R6"))
  # named by the script, and counted once when two scripts hold the same record
  expect_setequal(mo$version_pin$session_packages$file_name, c("a.R", "b.R"))
  expect_equal(mo$version_pin$r_versions, "4.2.0")
  expect_match(paste(mo$report, collapse = "\n"), "lists 3 package versions", fixed = TRUE)

  # a session_info() record without comment signs; code that names a version is not a record of it
  tmp <- withr::local_tempdir()
  writeLines(c('print("R version 3.1.0")', " version  R version 4.3.0 (2023-04-21 ucrt)",
               " package * version date (UTC) lib source", " lme4    * 1.1-21  2019-03-05 [1] CRAN (R 4.3.0)"),
             file.path(tmp, "a.R"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_equal(mo$version_pin$session_packages$package, "lme4")
  expect_equal(mo$version_pin$r_versions, "4.3.0")

  # a comment that only names an R version, or heads a list with nothing in it
  tmp <- withr::local_tempdir()
  writeLines(c("# needs R version 4.2.0", "# other attached packages:", "x <- 1"), file.path(tmp, "a.R"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_false(mo$summary_table$code_version_pinned)
  expect_length(mo$version_pin$r_versions, 0)
})

test_that("code_check does not count a README in a revdep folder as a version record", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "revdep"))
  writeLines("x <- 1", file.path(tmp, "a.R"))
  writeLines("|version  |R version 4.1.2 (2021-11-01) |", file.path(tmp, "revdep", "README.md"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_false(mo$version_pin$pinned)
  expect_length(mo$version_pin$r_versions, 0)

  # the README at the top of the repository still counts
  writeLines("Analyses were carried out using R version 4.1.0 (2021-05-18).", file.path(tmp, "README.md"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$version_pin$pinned)
  expect_equal(mo$version_pin$r_versions, "4.1.0")
})

test_that("code_check does not download files of installed software one by one (#920)", {
  # a committed node_modules folder held 380 READMEs and 16 .html pages, each
  # downloaded to look for a sessionInfo() or an analysis report
  paper <- test_paper()
  files <- c("analysis.py", "README.md", "report.html",
             "node_modules/seedrandom/README.md",
             "node_modules/seedrandom/coverage/lcov-report/index.html",
             "lib/site-packages/numpy/readme.txt")
  tbl <- data.frame(paper_id = paper_id(paper), repo_url = "https://github.com/a/b",
                    file_name = basename(files), file_path = files,
                    file_url = paste0("https://raw.githubusercontent.com/a/b/HEAD/", files),
                    file_location = NA_character_, file_size = 100)
  asked <- character(0)
  local_mocked_bindings(download_repo_files = function(files, ...) {
    asked <<- c(asked, files$file_path)
    files
  })
  fake <- structure(list(module = "repo_check", table = tbl, paper = paper,
                         summary_table = data.frame(paper_id = paper_id(paper))),
                    class = "metacheck_module_output")
  mo <- suppressWarnings(module_run(fake, "code_check"))
  expect_true(all(c("analysis.py", "README.md", "report.html") %in% asked))
  expect_false(any(grepl("node_modules|site-packages", asked)))

  # nor when the code will run, nor an output file or the code in a zip of
  # such a folder
  tbl <- rbind(tbl, tbl[1:3, ])
  tbl$file_path[7:9] <- c("model.out", "node_modules/less/test/expected.out", "task.zip")
  tbl$file_name <- basename(tbl$file_path)
  tbl$file_url <- paste0("https://raw.githubusercontent.com/a/b/HEAD/", tbl$file_path)
  fake$table <- tbl
  local_mocked_bindings(zip_peek = function(...)
    data.frame(name = c("task/run.py", "task/node_modules/node-gyp/gyp_main.py"), size = 100))
  for (run in c(FALSE, TRUE)) {
    withr::local_options(metacheck.download_for_run = run)
    asked <- character(0)
    mo <- suppressWarnings(module_run(fake, "code_check"))
    expect_true(all(c("analysis.py", "model.out", "task.zip/task/run.py") %in% asked))
    expect_false(any(grepl("node_modules|site-packages", asked)))
  }

  # nor a zip or code in such a folder
  tbl$file_path[7:8] <- c("node_modules/less/task.zip", "study1/jspm_packages/less/build.py")
  tbl$file_name <- basename(tbl$file_path)
  tbl$file_url <- paste0("https://raw.githubusercontent.com/a/b/HEAD/", tbl$file_path)
  fake$table <- tbl
  asked <- character(0)
  mo <- suppressWarnings(module_run(fake, "code_check"))
  expect_true("task.zip/task/run.py" %in% asked)
  expect_false(any(grepl("node_modules|site-packages|jspm_packages", asked)))
  expect_equal(mo$table$file_path, "analysis.py")
})

test_that("code_check keeps where a GitHub package in renv.lock came from", {
  tmp <- withr::local_tempdir()
  writeLines("library(papaja)", file.path(tmp, "analysis.R"))
  writeLines(jsonlite::toJSON(list(
    R = list(Version = "4.3.1"),
    Packages = list(
      dplyr = list(Package = "dplyr", Version = "1.1.3", Source = "Repository", Repository = "CRAN"),
      papaja = list(Package = "papaja", Version = "0.1.2", Source = "GitHub",
                    RemoteUsername = "crsh", RemoteRepo = "papaja", RemoteSha = "abc123"))
  ), auto_unbox = TRUE, pretty = TRUE), file.path(tmp, "renv.lock"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  renv <- mo$version_pin$renv_packages
  expect_equal(renv$remote[renv$package == "papaja"], "crsh/papaja@abc123")
  expect_true(is.na(renv$remote[renv$package == "dplyr"]))
  # the report's table still has its four columns
  expect_match(paste(mo$report, collapse = "\n"), "Lockfile", fixed = TRUE)
})

test_that("code_check reports a refused repository once, with its whole listing (U88)", {
  # the catch-up download counted the code files only, so the refusal was
  # reported twice: "holds 6 files" and "holds 4 files"
  paper <- test_paper()
  tbl <- data.frame(paper_id = paper_id(paper), repo_url = "https://osf.io/abcde",
                    file_name = c("a.R", "b.R", "c.R", "d.R", "x.csv", "y.csv"),
                    file_url = paste0("https://osf.io/download/", 1:6),
                    file_location = NA_character_, file_size = 100)
  counts <- list()
  local_mocked_bindings(download_repo_files = function(files, ..., repo_listing = NULL) {
    # the whole listing is passed, from which the counts are taken (#699)
    n <- sum(repo_listing$repo_url == "https://osf.io/abcde")
    counts[[length(counts) + 1]] <<- n
    attr(files, "gated") <- data.frame(repo_url = "https://osf.io/abcde",
      message = sprintf("The repository holds %d files.", n))
    files
  })
  fake <- structure(list(module = "repo_check", table = tbl, paper = paper,
                         summary_table = data.frame(paper_id = paper_id(paper))),
                    class = "metacheck_module_output")
  mo <- suppressWarnings(module_run(fake, "code_check"))
  expect_true(all(unlist(counts) == 6L))
  expect_equal(lengths(regmatches(mo$summary_text, gregexpr("holds", mo$summary_text))), 1L)
})

test_that("code_check scans every same-named R file for a date-pin (U89)", {
  # the texts were kept by file name, so b/analysis.R replaced a/analysis.R
  # and its groundhog pin was never seen
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "a")); dir.create(file.path(tmp, "b"))
  writeLines('groundhog.library("dplyr", "2022-01-01")', file.path(tmp, "a", "analysis.R"))
  writeLines("x <- 1", file.path(tmp, "b", "analysis.R"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$summary_table$code_version_pinned)
})

test_that("code_check detects a real checkpoint() date-pin", {
  tmp <- withr::local_tempdir()
  writeLines(c(
    'checkpoint("2022-01-01")',
    "x <- 1"
  ), file.path(tmp, "analysis.R"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_true(mo$summary_table$code_version_pinned)
  expect_match(paste(mo$report, collapse = "\n"), "checkpoint", fixed = TRUE)
})

test_that("code_check merges packages into a supplied manifest", {
  withr::local_options(metacheck.llm.use = FALSE)
  local_path <- test_path("fixtures", "code_files")
  mdir <- withr::local_tempdir()

  mo <- module_run(test_paper(), "code_check",
                   local_path = local_path, manifest = mdir)

  mf <- list.files(mdir, pattern = "\\.manifest\\.json$", full.names = TRUE)
  expect_length(mf, 1)
  m <- jsonlite::fromJSON(mf[[1]], simplifyVector = FALSE)
  expect_setequal(unlist(m$code$packages), c("dplyr", "ggplot2"))
})

test_that("code_check records failed code-file downloads in the manifest, with file_url", {
  # Same synthetic repo_check() + download_repo_files() mock shape as the
  # "API rate limit exhausted" traffic-light test above, but this time also
  # supplying `manifest =` so the failure reaches the manifest's
  # `code$files_failed` section instead of only affecting the traffic light.
  paper <- test_paper(url = "https://doi.org/10.5061/dryad.does-not-matter")
  fake_repo_check <- structure(
    list(
      module = "repo_check",
      paper = paper,
      summary_table = data.frame(paper_id = paper_id(paper)),
      table = data.frame(
        paper_id = paper_id(paper),
        file_name = "analysis.R",
        repo_url = "https://doi.org/10.5061/dryad.does-not-matter",
        file_url = "https://datadryad.org/does-not-matter/analysis.R",
        file_location = NA_character_,
        stringsAsFactors = FALSE
      )
    ),
    class = "metacheck_module_output"
  )
  mdir <- withr::local_tempdir()

  mo <- with_mocked_bindings(
    module_run(fake_repo_check, "code_check", manifest = mdir),
    download_repo_files = function(files, ...) {
      files$file_location <- NA_character_
      attr(files, "failed") <- data.frame(
        repo_url = files$repo_url, file_name = files$file_name,
        file_url = files$file_url,
        error = "download failed (nothing was written)",
        stringsAsFactors = FALSE)
      files
    },
    .package = "metacheck"
  )

  mf <- list.files(mdir, pattern = "\\.manifest\\.json$", full.names = TRUE)
  expect_length(mf, 1)
  m <- jsonlite::fromJSON(mf[[1]], simplifyVector = FALSE)
  expect_length(m$code$files_failed, 1)
  expect_equal(m$code$files_failed[[1]]$file_name, "analysis.R")
  expect_equal(m$code$files_failed[[1]]$file_url,
              "https://datadryad.org/does-not-matter/analysis.R")
  expect_match(m$code$files_failed[[1]]$error, "download failed")
})

test_that("code_check manifest is split one file per paper for a paperlist batch", {
  # Regression test for a real production bug (confirmed live 2026-09-07):
  # code_check() is called ONCE per module_run(), so a paperlist batch's
  # packages and failed downloads used to collapse into ONE manifest named
  # after whichever paper happened to be first. Two papers here -- one whose
  # code loads a package, one whose download fails -- must land in two
  # separate manifest files, each holding only its own paper's data.
  withr::local_options(metacheck.llm.use = FALSE)
  good_r <- withr::local_tempfile(fileext = ".R")
  writeLines(c("library(ggplot2)", "x <- 1"), good_r)

  fake_repo_check <- structure(
    list(
      module = "repo_check",
      paper = test_paper(),
      summary_table = data.frame(paper_id = c("paperX", "paperY")),
      table = data.frame(
        paper_id = c("paperX", "paperY"),
        file_name = c("good.R", "bad.R"),
        repo_url = c("https://doi.org/10.5061/dryad.aaa",
                     "https://doi.org/10.5061/dryad.bbb"),
        file_url = c("file:///does/not/exist/good.R",
                     "file:///does/not/exist/bad.R"),
        file_location = NA_character_,
        stringsAsFactors = FALSE
      )
    ),
    class = "metacheck_module_output"
  )
  mdir <- withr::local_tempdir()

  mo <- with_mocked_bindings(
    module_run(fake_repo_check, "code_check", manifest = mdir),
    download_repo_files = function(files, ...) {
      is_x <- files$paper_id == "paperX"
      files$file_location[is_x] <- good_r  # a real, readable local file
      attr(files, "failed") <- data.frame(
        repo_url = files$repo_url[!is_x], file_name = files$file_name[!is_x],
        file_url = files$file_url[!is_x], paper_id = files$paper_id[!is_x],
        error = "download failed (nothing was written)",
        stringsAsFactors = FALSE)
      files
    },
    .package = "metacheck"
  )

  mf <- list.files(mdir, pattern = "\\.manifest\\.json$")
  expect_setequal(mf, c("paperX.manifest.json", "paperY.manifest.json"))

  mX <- jsonlite::fromJSON(file.path(mdir, "paperX.manifest.json"), simplifyVector = FALSE)
  mY <- jsonlite::fromJSON(file.path(mdir, "paperY.manifest.json"), simplifyVector = FALSE)

  expect_equal(unlist(mX$code$packages), "ggplot2")
  expect_null(mX$code$files_failed)   # paperX's success does not leak in

  expect_null(mY$code$packages)       # paperY's failure does not carry paperX's package
  expect_length(mY$code$files_failed, 1)
  expect_equal(mY$code$files_failed[[1]]$file_name, "bad.R")
})


test_that("code_check paper + local_path", {
  skip_if_quick()

  # OSF 629bx has 2 code files; fixture_dir has 5 (3 R + 2 Stata) → total 7
  local_path <- test_path("fixtures", "code_files")
  paper <- test_paper(url = "https://osf.io/629bx")
  mo <- module_run(paper, "code_check", local_path = local_path)

  expect_equal(mo$summary_table$code_n, 7)

  # code files from both repos in the table
  expect_true("analysis.R" %in% mo$table$file_name)  # local
  expect_true("bad.R" %in% mo$table$file_name)        # OSF

  # two distinct repo_url values
  expect_setequal(
    unique(mo$table$repo_url),
    c("https://osf.io/629bx", local_path)
  )
}, "mock")


# code_check() + local_only ----

test_that("code_check local_only = TRUE ignores online repos, checks local only", {
  # paper has OSF link (629bx has 2 R files); local fixture has 5 code files
  local_path <- test_path("fixtures", "code_files")
  paper      <- test_paper(url = "https://osf.io/629bx")
  mo <- module_run(paper, "code_check", local_path = local_path, local_only = TRUE)

  # only the local fixture code files (analysis.R, analysis_no_comments.R, helper.R,
  # stata_latin1.do, stata_utf16.do) — OSF code files absent
  expect_equal(mo$summary_table$code_n, 5)
  expect_true("analysis.R"  %in% mo$table$file_name)
  expect_false("bad.R"       %in% mo$table$file_name)   # OSF file — should not appear
  expect_false("bad.Rmd"     %in% mo$table$file_name)   # OSF file — should not appear
}, "mock")

test_that("code_check local_only = TRUE with no local_path returns na", {
  # nothing to check: online skipped, no local path
  mo <- module_run(test_paper(), "code_check", local_only = TRUE)

  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$code_n, 0)
})

test_that("code_check local_only = TRUE with online URLs but no local_path returns na", {
  # paper has OSF link; local_only suppresses it; no local_path
  paper <- test_paper(url = "https://osf.io/629bx")
  mo <- module_run(paper, "code_check", local_only = TRUE)

  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$code_n, 0)
}, "mock")

test_that("code_check local_only = FALSE is the same as the default", {
  local_path <- test_path("fixtures", "code_files")
  paper      <- test_paper()

  mo_default  <- module_run(paper, "code_check", local_path = local_path)
  mo_explicit <- module_run(paper, "code_check", local_path = local_path, local_only = FALSE)

  expect_equal(mo_default$summary_table, mo_explicit$summary_table)
  expect_equal(mo_default$traffic_light, mo_explicit$traffic_light)
})

test_that("code_check local_only = TRUE checks all local code files", {
  local_path <- test_path("fixtures", "demo", "code")
  n_files    <- length(list.files(local_path))
  mo <- module_run(test_paper(), "code_check",
                   local_path = local_path, local_only = TRUE)

  expect_equal(nrow(mo$table), n_files)
  expect_equal(mo$summary_table$code_checked, n_files)  # all checked, no cap
  expect_equal(mo$summary_table$code_n, n_files)
})


# parse errors ----

test_that("files a download or unpacking in the code may make are not missing (#648, K3a)", {
  expect_true(.code_fetches_unnamed('osf_retrieve_node("x") %>% osf_ls_files(pattern = "a.Rda") %>% osf_download()'))
  expect_true(.code_fetches_unnamed('unzip("data.zip")'))
  expect_true(.code_fetches_unnamed('zipfile.ZipFile(p).extractall("data")'))
  expect_false(.code_fetches_unnamed('x <- read.csv("a.csv")'))
  d <- withr::local_tempdir()
  writeLines('osf_retrieve_node("abcde") %>% osf_ls_files(pattern = "VIA.Rda") %>% osf_download()',
             file.path(d, "0_fetch.R"))
  writeLines(c('load("VIA.Rda")', 'x <- read.csv("present.csv")'), file.path(d, "1_fit.R"))
  writeLines("a,b", file.path(d, "present.csv"))
  mo <- module_run(NULL, "code_check", local_path = d, local_only = TRUE)
  expect_equal(mo$table$loaded_files_missing, c(0L, 0L))
  expect_equal(mo$table$loaded_files_fetched_names[mo$table$file_name == "1_fit.R"], "VIA.Rda")
  rep <- paste(mo$report, collapse = "\n")
  expect_match(rep, "All other files that the code loads by name (web addresses left out) were present", fixed = TRUE)
  expect_match(rep, "is not counted as missing: VIA.Rda", fixed = TRUE)
  # without the script that downloads, the file is missing
  file.remove(file.path(d, "0_fetch.R"))
  mo <- module_run(NULL, "code_check", local_path = d, local_only = TRUE)
  expect_equal(mo$table$loaded_files_missing_names, "VIA.Rda")
})

test_that("parse errors", {
  local_path <- test_path("fixtures", "parse-errors")
  paper <- test_paper()
  module <- "code_check"
  mo <- module_run(paper, module, local_path = local_path)

  exp <- data.frame(
    paper_id = rep(paper_id(paper), 8),
    repo_name = rep("parse-errors", 8),
    repo_url = rep(local_path, 8),
    file_name = c(
      "error-ok.qmd",
      "error.R",
      "error.Rmd",
      "error.qmd",
      "knit-error.Rmd",
      "ok.R",
      "ok.Rmd",
      "ok.qmd"
    ),
    file_url = rep(NA_character_, 8),
    # file_size and file_location are intentionally omitted: file_size's exact
    # byte count depends on the line endings of the checked-out fixtures (LF vs
    # CRLF), which differs by platform/git config, and file_location is an
    # absolute path that depends on where the repo is checked out. Both are
    # asserted separately below in an environment-independent way rather than
    # matched against hard-coded values.
    # file_path: each fixture file sits directly in local_path with no
    # subdirectory, so it is identical to file_name here.
    file_path = c(
      "error-ok.qmd", "error.R", "error.Rmd", "error.qmd",
      "knit-error.Rmd", "ok.R", "ok.Rmd", "ok.qmd"
    ),
    file_type = rep("code", 8),
    # data_type / doc_role / group come from the data_check classification
    # layer that repo_check now carries through (data_classify_files() and the
    # study-grouping pass): every fixture here is a plain code file in a single
    # unnamed study, so the type is "code", there is no documentation role, and
    # all rows share one group.
    data_type = rep("code", 8),
    doc_role = rep(NA_character_, 8),
    # what repo_check counts each file as (#648; .repo_file_kind())
    file_kind = rep("code", 8),
    group = rep("ex1", 8),
    # the group comes from a study in the path, not from the repository alone
    group_by_repo = rep(FALSE, 8),
    language = rep("R", 8),
    checked = rep(TRUE, 8),
    parse_error = rep(c(TRUE, FALSE), c(4, 4)),
    parse_error_msg = c("line:5:1: unexpected symbol\n4: \n5: a\n   ^",
                        "line:4:1: unexpected symbol\n3: \n4: a\n   ^",
                        "line:4:1: unexpected symbol\n3: \n4: a\n   ^",
                        "line:4:1: unexpected symbol\n3: \n4: a\n   ^",
                        NA, NA, NA, NA),
    code_abs_path = c(0L, 0L, 0L, 1L, 0L, 0L, 0L, 0L),
    absolute_paths = c("", "", "", "/User/lisa/file.csv", "", "", "", ""),
    # none of the fixture files call setwd()
    code_setwd = rep(0L, 8),
    setwd_calls = rep("", 8),
    # none of the fixture files call install.packages()
    code_install_packages = rep(0L, 8),
    install_packages_calls = rep("", 8),
    library_lines = c(1L, 1L, 1L, 1L, 0L, 3L, 0L, 0L),
    library_max_between = c(NA, NA, NA, NA, NA, 4L, NA, NA),
    # packages/packages_n are alphabetical by file_name (see arrange() below):
    # error-ok.qmd, error.R, error.Rmd, error.qmd each load dplyr (the malformed
    # `library(dplyr` still yields the name); knit-error.Rmd/ok.Rmd/ok.qmd load
    # none; ok.R loads dplyr + tidyr.
    packages_n = c(1L, 1L, 1L, 1L, 0L, 2L, 0L, 0L),
    packages = c("dplyr", "dplyr", "dplyr", "dplyr", "",
                 "dplyr, tidyr", "", ""),
    comment_lines = c(1L, 1L, 1L, 3L, 1L, 2L, 4L, 4L),
    code_lines = c(4L, 2L, 2L, 3L, 1L, 7L, 1L, 1L),
    percentage_comment = c(0.2, 1/3, 1/3, 0.5, 0.5, 2/9, 0.8, 0.8) ,
    # has_docstring is Python-only (NA otherwise); every fixture here is R.
    has_docstring = rep(NA, 8),
    # none of the fixture files writes a file (#648)
    files_written = rep("", 8),
    loaded_files_missing = c(0L, 0L, 0L, 1L, 0L, 0L, 0L, 0L),
    loaded_files_missing_names = c("", "", "", "file.csv", "", "", "", ""),
    # no fixture downloads or unpacks files it does not name (#648)
    loaded_files_fetched_names = rep(NA_character_, 8)
  ) |> dplyr::arrange(file_name)
  obs <- dplyr::arrange(mo$table, file_name)

  # compare every column except file_size (line-ending / OS dependent) and
  # file_location (an absolute path that depends on where the repo checkout
  # lives)
  for (nm in setdiff(names(obs), c("file_size", "file_location"))) {
    expect_equal(obs[[nm]], exp[[nm]])
  }

  # file_size: assert it is present and positive for every file, without
  # depending on the exact byte count (which varies with LF vs CRLF endings)
  expect_true(all(obs$file_size > 0))
  expect_equal(length(obs$file_size), 8)

  # file_location: each fixture file was read locally, so every row should
  # resolve to an existing path on disk (the absolute value itself depends on
  # the checkout location, so it is not matched against a hard-coded string)
  expect_true(all(file.exists(obs$file_location)))

  # summary table
  exp <- data.frame(
    paper_id = paper_id(paper),
    code_n = 8,
    code_checked = 8,
    code_abs_path = 1,
    code_setwd = 0L,
    code_install_packages = 0L,
    code_missing_files = 1,
    code_min_comments = 0.2,
    code_parse_errors = 4,
    # distinct packages across all 8 files: dplyr + tidyr (from ok.R)
    code_packages_n = 2L,
    code_files_failed = 0L,
    # none of these fixtures pin an R/package environment (no renv.lock,
    # sessionInfo.txt, or groundhog/checkpoint date-pin call)
    code_version_pinned = FALSE
  )
  expect_equal(mo$summary_table, exp)
})


test_that("code files found but every download fails does not crash (invalid subscript type 'list')", {
  # Confirmed live 2026-08-31: a real 1861-paper corpus run crashed here when
  # a batch's Dryad downloads hit a genuinely exhausted rate limit and EVERY
  # file in a paper's code_check() call failed to download. This is a
  # different scenario from "no code files" above (code_n == 0, nothing
  # matched a checked language) -- here, real code files ARE found (code_n >
  # 0), but every one of them errors out in the per-file try block before
  # ever setting its analysis columns (percentage_comment, code_abs_path,
  # etc.), leaving code_files with real rows but those columns absent
  # entirely (not just NA). Two separate, real bugs were found and fixed for
  # this: (1) library_sep <- sapply(...) on that resulting zero-length
  # column silently returned list() instead of logical(0), and
  # code_files$file_name[list()] threw "invalid subscript type 'list'";
  # (2) several column references in the final dplyr::summarise() (0
  # code_abs_path, 0 loaded_files_missing, 0 percentage_comment) were
  # unguarded against the column being absent (code_setwd already was,
  # which is what made the asymmetry visible) and threw "undefined columns
  # selected" once (1) was fixed.
  paper <- test_paper(url = "https://doi.org/10.5061/dryad.does-not-matter")

  # A synthetic repo_check() result, fed to code_check() via module_run()'s
  # normal chaining mechanism (get_prev_outputs("repo_check", "table"),
  # exactly like build_master_comparison.R's own
  # module_run(res_repo_check, "data_check") pattern) -- avoids needing to
  # mock repo_check() itself, which module_run() dispatches via source() +
  # eval() rather than an ordinary exported binding testthat can intercept.
  fake_repo_check <- structure(
    list(
      module = "repo_check",
      paper = paper,
      # module_run() seeds its OWN outer summary_table from the previous
      # module's summary_table (prev$summary_table %||%
      # data.frame(paper_id = character(0))), then left_join()s code_check()'s
      # result onto it -- an empty seed here silently produces a 0-row result
      # regardless of what code_check() itself computes, so this needs a real
      # one-row-per-paper summary_table, same as a genuine repo_check() call
      # would have returned.
      summary_table = data.frame(paper_id = paper_id(paper)),
      table = data.frame(
        paper_id = paper_id(paper),
        file_name = c("analysis.R", "helpers.R"),
        repo_url = "https://doi.org/10.5061/dryad.does-not-matter",
        # file:// to a path that does not exist -- code_read()'s fallback
        # (file_path <- file_url when file_location is NA, since the mock
        # below never sets it) then fails LOCALLY and fast, same failure
        # shape as a real unreachable URL would produce, without this test
        # making a real network request to a fake host.
        file_url = c("file:///does/not/exist/analysis.R",
                     "file:///does/not/exist/helpers.R"),
        file_location = NA_character_,
        stringsAsFactors = FALSE
      )
    ),
    class = "metacheck_module_output"
  )

  mo <- with_mocked_bindings(
    module_run(fake_repo_check, "code_check"),
    download_repo_files = function(files, ...) {
      # Every file "found" but none downloaded -- the exact real-world shape
      # (file_location stays NA throughout) a confirmed-exhausted rate limit
      # produces.
      files$file_location <- NA_character_
      attr(files, "failed") <- data.frame(
        repo_url = files$repo_url, file_name = files$file_name,
        error = "API rate limit exhausted: HTTP 429 Too Many Requests.",
        stringsAsFactors = FALSE)
      files
    },
    .package = "metacheck"
  )

  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$code_n, 2)
  # "checked" means "code_check() attempted to read it" (set unconditionally
  # at the top of the per-file loop, before the read itself is tried), not
  # "successfully read" -- both files here were attempted, just failed to
  # download/read, so this is 2, not 0.
  expect_equal(mo$summary_table$code_checked, 2)
  # Every one of these was the crash site (or would have been, unguarded):
  # confirm they resolve to a safe default rather than erroring, for a
  # paper where nothing could actually be read.
  expect_equal(mo$summary_table$code_abs_path, 0L)
  expect_equal(mo$summary_table$code_setwd, 0L)
  expect_equal(mo$summary_table$code_missing_files, 0L)
  expect_true(is.na(mo$summary_table$code_min_comments))
  expect_equal(mo$summary_table$code_parse_errors, 0L)
})


test_that("code_check local_path: green light and parse errors", {
  tmp <- withr::local_tempdir()
  writeLines(c("# comment", "x <- 1"), file.path(tmp, "good.R"))

  # Green also requires the package versions to be recorded (the "Reproducible
  # Environment" check added in 9285b1f), so the clean case needs an
  # renv.lock alongside the code.
  writeLines(c("{", "  \"R\": {\"Version\": \"4.4.1\"},", "  \"Packages\": {}", "}"),
             file.path(tmp, "renv.lock"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_equal(mo$traffic_light, "green")

  # parse errors are reported when more than one file is checked
  writeLines("x <- (1", file.path(tmp, "bad.R"))
  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$table$parse_error, c(T, F))
  expect_true(any(grepl("bad.R", mo$report, fixed = TRUE)))
})

test_that("code_check handles empty code files without errors or warnings", {
  # Issue #425: empty files (an empty __init__.py marks a Python package) were
  # recorded with an error and gave "Unknown or uninitialised column"
  # warnings. They are now checked like any other file, and are not flagged
  # for having no comments.
  tmp <- withr::local_tempdir()
  file.create(file.path(tmp, "__init__.py"))
  file.create(file.path(tmp, "empty.R"))
  writeLines(c("# comment", "x <- 1"), file.path(tmp, "good.R"))
  expect_no_warning(mo <- module_run(test_paper(), "code_check", local_path = tmp))
  expect_false("error" %in% names(mo$table) && any(!is.na(mo$table$error)))
  expect_equal(mo$table$comment_lines[mo$table$file_name == "__init__.py"], 0)
  expect_true(any(grepl("All your code files had comments", mo$report, fixed = TRUE)))
})

test_that("code_check takes a listing without file_url, and empty code files (U87)", {
  # a listing without file_url crashed the report (link(NULL, file_name)),
  # and an empty file got a per-file error
  llm_use(FALSE)
  d <- withr::local_tempdir()
  writeLines(c("# analysis", "x <- 1", "mean(x)"), file.path(d, "analysis.R"))
  file.create(file.path(d, "empty.R"), file.path(d, "empty.py"))
  paper <- test_paper()
  fn <- c("analysis.R", "empty.R", "empty.py")
  repo <- structure(list(
    module = "repo_check", paper = paper,
    summary_table = data.frame(paper_id = paper_id(paper)),
    table = data.frame(paper_id = paper_id(paper), file_name = fn, repo_url = d,
                       file_location = file.path(d, fn))),
    class = "metacheck_module_output")
  mo <- suppressWarnings(suppressMessages(module_run(repo, "code_check")))
  expect_true(all(is.na(mo$table$error) | mo$table$error == ""))
  txt <- module_report(mo)
  expect_match(txt, "analysis.R", fixed = TRUE)
})

test_that("code_check leaves out renv's own files in a renv/ folder (#548)", {
  # renv/activate.R is written by renv, not by the authors: it has setwd()
  # and absolute paths, which were blamed on the authors. The old exclusion
  # matched "renv/" against file_name, which holds no folder.
  tmp <- withr::local_tempdir()
  writeLines(c("# comment", "x <- 1"), file.path(tmp, "good.R"))
  writeLines(c("{", "  \"R\": {\"Version\": \"4.4.1\"},", "  \"Packages\": {}", "}"),
             file.path(tmp, "renv.lock"))
  dir.create(file.path(tmp, "renv", "library", "pkg", "R"), recursive = TRUE)
  writeLines(c("old <- setwd(tempdir())", "f <- '~/.Rprofile'"),
             file.path(tmp, "renv", "activate.R"))
  writeLines("y <- 2", file.path(tmp, "renv", "library", "pkg", "R", "pkg.R"))

  mo <- module_run(test_paper(), "code_check", local_path = tmp)
  expect_equal(mo$table$file_name, "good.R")
  expect_equal(mo$summary_table$code_n, 1)
  expect_false(grepl("setwd", mo$summary_text, fixed = TRUE))
  # renv.lock, next to the renv/ folder, is still found
  expect_true(mo$summary_table$code_version_pinned)
  expect_equal(mo$traffic_light, "green")
})

test_that("code_check does not read from the web a file left out by a download limit (#699)", {
  paper <- test_paper()
  tbl <- data.frame(paper_id = paper_id(paper), repo_url = "https://osf.io/abcde",
                    file_name = c("small.R", "big.R"),
                    file_url = c("https://osf.io/download/1", "https://osf.io/download/2"),
                    file_location = NA_character_, file_size = c(100, 5e8))
  why <- "it was not downloaded, because it is larger than the 100 MB per-file limit (max_file_size)"
  fetched <- character(0)
  local_mocked_bindings(
    download_repo_files = function(files, ...) {
      attr(files, "limit_refused") <- ifelse(files$file_name == "big.R", why, NA_character_)
      files
    },
    .code_fetch_capped = function(url, file_name, ...) {
      fetched <<- c(fetched, file_name)
      p <- tempfile(fileext = ".R")
      writeLines("x <- 1", p)
      p
    })
  fake <- structure(list(module = "repo_check", table = tbl, paper = paper,
                         summary_table = data.frame(paper_id = paper_id(paper))),
                    class = "metacheck_module_output")
  mo <- suppressWarnings(module_run(fake, "code_check"))
  # only the file within the limits is fetched from the web
  expect_equal(unique(fetched), "small.R")
  expect_equal(mo$table$error[mo$table$file_name == "big.R"], why)
  expect_true(is.na(mo$table$error[mo$table$file_name == "small.R"]))
})

# a repo_check result with the given files, for a check on files with no local copy
listed_files <- function(file_name, file_location = NA_character_, repo_url = "https://github.com/a/b") {
  paper <- test_paper()
  structure(list(module = "repo_check", paper = paper,
                 summary_table = data.frame(paper_id = paper_id(paper)),
                 table = data.frame(paper_id = paper_id(paper), repo_url = repo_url, file_name = file_name,
                                    file_path = file_name, file_url = paste0("file:///does/not/exist/", file_name),
                                    file_location = file_location, file_size = 10)),
            class = "metacheck_module_output")
}
download_fails <- function(files, ...) {
  attr(files, "failed") <- data.frame(repo_url = files$repo_url, file_name = files$file_name,
                                      file_url = files$file_url, paper_id = files$paper_id,
                                      error = "HTTP 503 Service Unavailable.")
  files
}

test_that("code_check does not call an renv.lock or sessionInfo file that was not downloaded absent", {
  # the report said that none "was found anywhere in the repository"
  d <- withr::local_tempdir()
  writeLines(c("# c", "x <- 1"), file.path(d, "a.R"))
  local_mocked_bindings(download_repo_files = download_fails)
  run <- function(other) suppressWarnings(module_run(
    listed_files(c("a.R", other), c(file.path(d, "a.R"), NA)), "code_check"))
  for (f in c("renv.lock", "sessionInfo.txt", "session_info.md"))
    expect_true(run(f)$summary_table$code_version_pinned, info = f)
  # a script or a table of that name says nothing without its text
  for (f in c("sessionInfo.R", "session_info.csv"))
    expect_false(run(f)$summary_table$code_version_pinned, info = f)
})

test_that("code_check is not green when a code file or a repository was not checked", {
  d <- withr::local_tempdir()
  renv <- '{"R": {"Version": "4.4.1"}, "Packages": {}}'
  writeLines(renv, file.path(d, "renv.lock"))
  writeLines(c("# c", "x <- 1"), file.path(d, "a.R"))
  run <- function(...) suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE, ...))
  # a JAGS model is no R code, and its authors can do nothing about it
  writeLines(c("model{", "  for (i in 1:N) { y[i] ~ dnorm(mu, tau) }", "  mu ~ dnorm(0, 0.001)", "}"),
             file.path(d, "model.R"))
  expect_equal(run()$traffic_light, "green")
  writeLines(c("version https://git-lfs.github.com/spec/v1", "oid sha256:ab", "size 99"), file.path(d, "b.R"))
  mo <- run()
  expect_match(mo$summary_text, "2 code files were not checked")
  expect_equal(mo$traffic_light, "yellow")

  # a repository refused for its number of files, beside a clean one
  clean <- listed_files(c("a.R", "renv.lock"), file.path(d, c("a.R", "renv.lock")))
  big <- listed_files(sprintf("x%d.csv", 1:5), repo_url = "https://github.com/a/big")$table
  clean$table <- rbind(clean$table, big)
  local_mocked_bindings(download_repo_files = function(files, ...) files)
  said <- character(0)
  mo <- withCallingHandlers(module_run(clean, "code_check", max_files_per_repo = 4), warning = function(w) {
    said <<- c(said, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_match(mo$summary_text, "https://github.com/a/big")
  expect_equal(mo$traffic_light, "yellow")
  # the refusal was warned about twice
  expect_equal(sum(grepl("https://github.com/a/big", said, fixed = TRUE)), 1)
})

test_that("code_check does not ask for recorded package versions without R or Python code", {
  # yellow, with no fault named in the report
  d <- withr::local_tempdir()
  writeLines(c("* read the data.", "FREQUENCIES VARIABLES=a."), file.path(d, "a.sps"))
  mo <- suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE))
  expect_equal(mo$traffic_light, "green")
})

test_that("code_check does not say that a file was not downloaded when a later attempt got it", {
  d <- withr::local_tempdir()
  writeLines(c("# c", "x <- 1"), file.path(d, "a.R"))
  run <- function(gets) {
    n <- 0
    local_mocked_bindings(download_repo_files = function(files, ...) {
      n <<- n + 1
      if (n == 1) return(download_fails(files))
      files$file_location <- ifelse(files$file_path %in% gets, file.path(d, "a.R"), NA)
      files
    })
    fake <- listed_files(c("a.R", "a.R"))
    fake$table$file_path <- c("s1/a.R", "s2/a.R")
    paste(suppressWarnings(module_run(fake, "code_check"))$report, collapse = "\n")
  }
  expect_no_match(run(c("s1/a.R", "s2/a.R")), "could not be downloaded", fixed = TRUE)
  # another file of that name was not read
  expect_match(run("s1/a.R"), "could not be downloaded", fixed = TRUE)
})

test_that("code_check counts the lines between imports, and not those of one import in brackets", {
  d <- withr::local_tempdir()
  between <- function(lines, name) {
    writeLines(c("# c", lines), file.path(d, name))
    mo <- suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE))
    unlink(file.path(d, name))
    c(mo$table$library_max_between, grepl("multiple places", mo$summary_text))
  }
  # 3 lines were flagged, and the report says "more than 3"
  expect_equal(between(c("library(a)", paste("x <-", 1:3), "library(b)"), "a.R"), c(3, 0))
  expect_equal(between(c("library(a)", paste("x <-", 1:4), "library(b)"), "a.R"), c(4, 1))
  expect_equal(between(c("p_load(", paste0("  ", letters[1:6], ","), "  g)", "library(b)"), "a.R"), c(0, 0))
  expect_equal(between(c("from x import (", paste0("    ", letters[1:6], ","), ")", "import os"), "a.py"), c(0, 0))
})

test_that("code_check counts a missing file once, however many scripts load it", {
  d <- withr::local_tempdir()
  writeLines(c("# c", "x <- read.csv('data.csv')"), file.path(d, "a.R"))
  writeLines(c("# c", "x <- read.csv('Data.csv')", "y <- read.csv('other.csv')"), file.path(d, "b.R"))
  mo <- suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE))
  expect_match(paste(mo$report, collapse = "\n"), "2 scripts loaded 2 files that could not", fixed = TRUE)
  # the summary table keeps the count for each script
  expect_equal(mo$summary_table$code_missing_files, 3)
})

test_that("code_check names the code of a deposit that has only code it does not check", {
  # "We found 0 R, 0 Python, ... files", with no word about the Julia code
  d <- withr::local_tempdir()
  writeLines("x = 1", file.path(d, "analysis.jl"))
  mo <- suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE))
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "1 file of a kind this check does not read (Julia): analysis.jl.", fixed = TRUE)
})

test_that("code_check has no section on the environment for a deposit with only JASP files", {
  # the heading had nothing under it, and the section on packages pointed to it
  d <- withr::local_tempdir()
  writeBin(as.raw(c(0x50, 0x4b, 3, 4)), file.path(d, "a.jasp"))
  mo <- suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE))
  expect_no_match(paste(mo$report, collapse = "\n"), "Reproducible Environment", fixed = TRUE)
})

test_that("code_check does not add the code of an output file whose script is in the deposit", {
  d <- withr::local_tempdir()
  out <- c("Mplus VERSION 8.4", "MUTHEN & MUTHEN", "", "INPUT INSTRUCTIONS", "",
           "  TITLE: one factor;", "  DATA: FILE IS d.dat;", "  MODEL: f BY y1-y4;", "", "",
           "INPUT READING TERMINATED NORMALLY", "", "MODEL FIT INFORMATION")
  writeLines(out, file.path(d, "m1.out"))
  run <- function() suppressMessages(module_run(test_paper(), "code_check", local_path = d, local_only = TRUE))
  # alone, the output file gives the script
  expect_equal(run()$table$file_name, "m1.inp")
  writeLines(out[6:8], file.path(d, "M1.inp"))
  expect_equal(run()$table$file_name, "M1.inp")
  # a script of that name in another folder is another one
  dir.create(file.path(d, "study2"))
  writeLines(sub("d.dat", "e.dat", out, fixed = TRUE), file.path(d, "study2", "m1.out"))
  expect_setequal(run()$table$file_name, c("M1.inp", "m1.inp"))
})
