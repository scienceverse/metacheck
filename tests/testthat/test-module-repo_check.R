test_that("repo_check offline", {
  module <- "repo_check"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no relevant text
  paper <- test_paper("No repos")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)
  exp <- data.frame(paper_id = paper$paper_id,
                    repo_n = 0,
                    files_n = NA,
                    files_data = NA,
                    files_code = NA,
                    files_readme = NA,
                    files_zip = NA,
                    file_share_n = 0L,
                    supplement_n = 0L,
                    # the columns a paper with repositories has (K-15)
                    repo_unchecked = 0L, files_unknown = 0L, naming_issues = 0L,
                    repo_own = 0L, repo_others = 0L, ref_others = 0L,
                    icpsr_own_n = 0L, cran_own_n = 0L, archive_own_n = 0L,
                    ref_own = 0L, repo_view_only = 0L, roster_mismatch = FALSE)
  expect_equal(mod_output$summary_table, exp)
  exp <- "We found no links to repositories on the Open Science Framework, GitHub, GitLab, ResearchBox, DSpace, EPrints (ReShare and others), Invenio (Zenodo and others), Dataverse, Figshare, Dryad, 4TU.ResearchData, Mendeley Data, DataONE, LDbase, CKAN data portals, GEO, SRA, ENA, DDBJ, ArrayExpress, CRAN, or ICPSR (openICPSR, AEA Data and Code Repository), and no link to or name of another repository registered at re3data.org."
  expect_equal(mod_output$summary_text, exp)
  expect_equal(mod_output$report, exp)
})


test_that("OSF view_only link", {
  osf_url <- "https://osf.io/t9j8e/? view_only=f171281f212f4435917b16a9e581a73b"
  paper <- test_paper(url = osf_url)
  obs <- module_run(paper, "repo_check")

  expect_in(obs$table$repo_url, osf_url)
}, "mock")

test_that("OSF no files", {
  # OSF but no R files

  module <- "repo_check"
  paper <- test_paper()
  paper$url <- data.frame(href = "https://osf.io/y6a34", text_id = 1)
  mod_output <- module_run(paper, module)

  expect_equal(mod_output$traffic_light, "yellow")
  exp <- data.frame(paper_id = paper$paper_id,
                    repo_n = 1,
                    repo_unchecked = 0L,
                    files_n = 0,
                    files_data = 0,
                    files_code = 0,
                    files_readme = 0,
                    files_zip = 0,
                    files_unknown = 0L,
                    naming_issues = 0L,
                    # a link in the text, not shown to be anyone else's (#634)
                    repo_own = 1L,
                    repo_others = 0L,
                    ref_others = 0L,
                    file_share_n = 0L,
                    supplement_n = 0L,
                    icpsr_own_n = 0L,
                    cran_own_n = 0L,
                    archive_own_n = 0L,
                    ref_own = 0L,
                    repo_view_only = 0L,
                    roster_mismatch = FALSE)
  expect_equal(mod_output$summary_table, exp)
  exp <- " 0 files "
  expect_true(grepl(exp, mod_output$summary_text))
}, "mock")

test_that("no code files", {
  module <- "repo_check"
  paper <- test_paper()
  paper$url <- data.frame(href = "https://osf.io/m4nbv", text_id = 1)
  mod_output <- module_run(paper, module)

  expect_true(grepl("We found 2 files ", mod_output$summary_text))
  # Both files ARE classifiable from their names alone: README.md is the
  # readme, and the archive is named "code.zip", which the name-based rule in
  # data_classify_files() types as data_type "code" (see R/data_check_helpers.R
  # — an archive's EXTENSION crosswalks to "unknown", but an explicit "code" in
  # the file name overrides that). Nothing is left unclassifiable, so
  # files_unknown is 0 and the naming check finds no issue either. files_code
  # counts files whose file_type is code, which an archive's is not — hence 0
  # there while data_type is "code".
  exp <- data.frame(paper_id = paper$paper_id,
                    repo_n = 1,
                    repo_unchecked = 0L,
                    files_n = 2,
                    files_data = 0,
                    files_code = 0,
                    files_readme = 1,
                    files_zip = 1,
                    files_unknown = 0L,
                    naming_issues = 0L,
                    # a link in the text, not shown to be anyone else's (#634)
                    repo_own = 1L,
                    repo_others = 0L,
                    ref_others = 0L,
                    file_share_n = 0L,
                    supplement_n = 0L,
                    icpsr_own_n = 0L,
                    cran_own_n = 0L,
                    archive_own_n = 0L,
                    ref_own = 0L,
                    repo_view_only = 0L,
                    roster_mismatch = FALSE)
  expect_equal(mod_output$summary_table, exp)
}, "mock")

test_that("OSF", {
  module <- "repo_check"
  paper <- test_paper()
  paper$url <- data.frame(href = "https://osf.io/629bx", text_id = 1)
  mod_output <- module_run(paper, module)

  expect_true(grepl("We found 4 files ", mod_output$summary_text))
  # The fixture's Archive.zip is not classifiable by name/extension without
  # opening it (repo_check never downloads), but an archive is neither an
  # unclassified file nor a naming problem (#648): "Archive Files" reports
  # it. test_paper()'s empty
  # manuscript text names no studies at all, so roster_check$roster is empty —
  # nothing for the file-derived "ex1" group to disagree with, hence FALSE
  # (not a real mismatch, just an absence of roster evidence to compare).
  exp <- data.frame(paper_id = paper$paper_id,
                    repo_n = 1,
                    repo_unchecked = 0L,
                    files_n = 4,
                    files_data = 1,
                    files_code = 2,
                    files_readme = 0,
                    files_zip = 1,
                    files_unknown = 0L,
                    naming_issues = 0L,
                    # a link in the text, not shown to be anyone else's (#634)
                    repo_own = 1L,
                    repo_others = 0L,
                    ref_others = 0L,
                    file_share_n = 0L,
                    supplement_n = 0L,
                    icpsr_own_n = 0L,
                    cran_own_n = 0L,
                    archive_own_n = 0L,
                    ref_own = 0L,
                    repo_view_only = 0L,
                    roster_mismatch = FALSE)
  expect_equal(mod_output$summary_table, exp)
}, "mock")

test_that("OSF and github", {
  # relevant text - info
  module <- "repo_check"
  text <- c("osf.io/629bx",
            "github.com/scienceverse/demo")
  paper <- test_paper()
  paper$url <- data.frame(href = text, text_id = 1:2)
  mod_output <- module_run(paper, module)

  expect_equal(mod_output$traffic_light, "yellow")
  exp <- c("bad.R", "bad.Rmd", "good-example.R")
  expect_contains(mod_output$table$file_name, exp)
  expect_equal(mod_output$summary_table$paper_id, paper$paper_id)
  expect_equal(mod_output$summary_table$repo_n, 2)
  expect_equal(mod_output$summary_table$files_n, nrow(mod_output$table))
  expect_gte(mod_output$summary_table$files_data, 1)
  expect_gte(mod_output$summary_table$files_code, 1)
  expect_gte(mod_output$summary_table$files_zip, 1)
}, "mock")

test_that("ResearchBox", {
  # Not mocked, unlike the rest of this file. ResearchBox builds its zip from a
  # POST to download_files.php, and httptest2 records that binary body as a
  # separate .R-FILE payload referenced by find_mock_file(), which is internal
  # to httptest2 and not in scope when the fixture is evaluated -- so a recorded
  # response cannot be replayed. (The varying `reference` token in the POST body
  # is handled by the redactor in helper.R, but that only fixes the file NAME,
  # not this.) So this one goes to the live site.
  skip_if_not(online("researchbox.org"))
  skip_on_cran()
  # ResearchBox does not serve GitHub's test machines: box 4377 failed there
  # (2026-10-20) while it downloads from elsewhere
  skip_on_ci()

  module <- "repo_check"
  paper <- test_paper()
  paper$url <- data.frame(href = "https://researchbox.org/4377", text_id = 1)
  mod_output <- suppressWarnings(module_run(paper, module))
  # after several downloads from one computer ResearchBox refuses more for a while
  skip_if(any(grepl("asks for a captcha", unlist(mod_output$report), fixed = TRUE)),
          "ResearchBox asks for a captcha")

  # `file_name` holds the file's NAME; its position inside the repository (or
  # inside an expanded archive) lives in `file_path`. The ResearchBox archive
  # stores this script at "Code/Study 1.r", so the subfolder is asserted
  # against file_path and the bare name against file_name.
  expect_contains(mod_output$table$file_name, "Study 1.r")
  expect_contains(mod_output$table$file_path, "Code/Study 1.r")
  expect_equal(mod_output$summary_table$repo_n, 1)
  expect_gte(mod_output$summary_table$files_data, 1)
  expect_gte(mod_output$summary_table$files_code, 1)
})

test_that("Zenodo", {
  paper <- test_paper(url = "https://zenodo.org/records/17754445")
  module <- "repo_check"
  mod_output <- module_run(paper, module)

  expect_equal(mod_output$table$file_name, "ResearchBox_4377.zip")
  expect_equal(mod_output$summary_table$files_zip, 1)

  paper <- paperlist(
    test_paper(url = "https://zenodo.org/records/17754445"),
    test_paper(url = "https://zenodo.org/records/123456789")
  )
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$summary_table$files_n, c(1, 1))
  expect_equal(mod_output$summary_table$files_zip, c(1, 0))
}, "mock")

# repo_check() + local_path ----

test_that("repo_check tolerates files with an unknown (NA) size", {
  # Regression: OSF sometimes returns no size for a file. The size column was
  # formatted with utils:::format.object_size(), whose `if (x <= 0)` errors on
  # NA ("missing value where TRUE/FALSE needed"), crashing repo_check for the
  # whole paper. Stub file.size() to NA so a local file flows the missing-size
  # path (archive_local() sets file_size from file.size()).
  d <- withr::local_tempdir()
  writeLines("x <- 1", file.path(d, "analysis.R"))
  paper <- test_paper()

  local_mocked_bindings(file.size = function(...) NA_real_, .package = "base")
  expect_no_error(mo <- module_run(paper, "repo_check", local_path = d))

  # The unknown size flows through and renders as the placeholder, not a crash.
  expect_true(is.na(mo$table$file_size))
  expect_true(any(grepl("—", mo$report)))
})

test_that("repo_check: an unknown file type is not a naming problem (#648)", {
  d <- withr::local_tempdir()
  writeLines("x,y\n1,2", file.path(d, "data.csv"))
  writeLines("x <- 1", file.path(d, "analysis.R"))
  writeLines("", file.path(d, "model.joblib"))      # a type metacheck does not know
  writeLines("* text=auto", file.path(d, ".gitattributes"))  # a tool's settings
  writeLines("all:", file.path(d, "Makefile"))
  writeLines("help", file.path(d, "asdoc.sthlp"))
  mo <- module_run(test_paper(), "repo_check", local_path = d)
  # only model.joblib is listed as unclassified; nothing is a naming problem
  expect_equal(mo$summary_table$files_unknown, 1L)
  expect_equal(mo$summary_table$naming_issues, 0L)
  expect_false("unclassifiable" %in% mo$naming_issues$rule)
  expect_true(grepl("We could not classify 1 file", mo$summary_text))
  expect_equal(mo$table$data_type[mo$table$file_name == "Makefile"], "code")
  expect_equal(mo$table$data_type[mo$table$file_name == "asdoc.sthlp"], "documentation")
})

test_that("repo_check counts files with the classification it reports, and sets bundled code aside (#648)", {
  # one classification for the counts and the File Classification
  f <- c("run.sh", "data.nc", "x.log.gz", "scan.nii.gz", "a.tar.gz", "b.7z", "c.zip", "t.jar",
         "README.md", "LICENSE_code_MIT.txt", "data_report.html")
  dt <- data_classify_files(f, f)
  expect_equal(.repo_file_kind(f, dt, c(rep(10, 8), 0, 10, 10)),
               c("code", "data", "documentation", "data", "archive", "archive", "archive", "materials",
                 "documentation", "documentation", "documentation"))
  expect_equal(.repo_file_kind("README.md", "documentation", NA), "readme")
  # code by others that a deposit bundles is material, not the authors' code
  expect_equal(.is_others_code_path(c("analysis/extra_ados/asdoc.ado", "task/jspsych-6.3.1/jspsych.js",
                                      "js/jquery.min.js", "node_modules/x/index.js", "analysis/main.do",
                                      "lib/helpers.py", "external/census.csv")),
               c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(data_classify_files(c("asdoc.ado", "census.csv"), c("extra_ados/asdoc.ado", "external/census.csv")),
               c("materials", "data"))
  # a folder named after a release is the authors' own code when the
  # repository has no code outside it (a GitHub release), and others' code
  # when it sits beside the code that uses it
  rel <- c("analysis-v2.1.0/main.py", "analysis-v2.1.0/utils/x.py",
           "exp/jspsych-6.3.1/jspsych.js", "exp/experiment.js")
  expect_equal(.is_others_code_path(rel, group = c("a", "a", "b", "b")), c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(.is_others_code_path(rel[1:2]), c(FALSE, FALSE))
  expect_equal(.is_others_code_path(rel), c(TRUE, TRUE, TRUE, FALSE))
  # only code outside the folder counts, not data
  expect_equal(.is_others_code_path(c("tool-1.2/run.py", "data.csv"), is_code = c(TRUE, FALSE)),
               c(FALSE, FALSE))
  expect_equal(data_classify_files(basename(rel), rel, group = c("a", "a", "b", "b")),
               c("code", "code", "materials", "code"))
  # code_check: by repository, with code being a file of a language it reads
  cf <- data.frame(file_name = c("main.R", "fit.R", "plot.R", "data.csv"),
                   file_path = c("Coronial-NLP-Analysis-v2.1.0/main.R", "lib/pkg-1.0.2/fit.R",
                                 "plot.R", "data.csv"),
                   repo_url = c("osf.io/aaaaa", "osf.io/bbbbb", "osf.io/bbbbb", "osf.io/aaaaa"))
  cf$language <- code_lang(cf$file_name)
  expect_equal(.in_others_code_folder(cf), c(FALSE, TRUE, FALSE, FALSE))
  # files R leaves behind
  expect_equal(.useless_file_kind(c(".RDataTmp", ".Rapp.history")), c("temporary files", "R history"))

  d <- withr::local_tempdir()
  for (p in c("data.csv", "analysis.R", "run.sh", "model.joblib", "run.log.gz", "b.tar.gz",
              "analysis/extra_ados/asdoc.ado", "task/jspsych-6.3.1/jspsych.js")) {
    dir.create(dirname(file.path(d, p)), recursive = TRUE, showWarnings = FALSE)
    writeLines("x", file.path(d, p))
  }
  mo <- module_run(NULL, "repo_check", local_path = d, local_only = TRUE)
  expect_equal(mo$summary_table$files_code, 2L)    # analysis.R and run.sh
  expect_equal(mo$summary_table$files_zip, 1L)     # b.tar.gz, not run.log.gz
  expect_equal(mo$summary_table$files_unknown, 1L) # model.joblib, listed for information
  rep <- paste(mo$report, collapse = "\n")
  expect_match(rep, "This is no problem in itself", fixed = TRUE)
  expect_no_match(rep, "Add a recognisable keyword", fixed = TRUE)
  expect_no_match(rep, "not ZIP archives: [^.]*run.log.gz")
})

test_that("repo_check counts naming problems of a local folder without a paper (#650)", {
  d <- withr::local_tempdir()
  writeLines("x,y\n1,2", file.path(d, "my data.csv"))
  writeLines("x <- 1", file.path(d, "analysis two.R"))
  writeLines("x <- 1", file.path(d, "clean.R"))
  mo <- module_run(NULL, "repo_check", local_path = d, local_only = TRUE)
  expect_true(grepl("2 file naming problems", mo$summary_text))
  expect_equal(mo$summary_table$naming_issues, 2L)
  expect_setequal(mo$naming_issues$file_name[mo$naming_issues$rule == "spaces"],
                  c("my data.csv", "analysis two.R"))
  # data_check's file tree shows them too
  dc <- module_run(NULL, "data_check", local_path = d, local_only = TRUE)
  expect_true(grepl("my data.csv[^\n]*contains a space", paste(dc$report, collapse = "\n")))
})

test_that("repo_check vector of local paths", {
  local_path <- c(
    test_path("fixtures", "code_files", "analysis.R"),
    test_path("fixtures", "code_files", "README.md")
  )
  paper <- test_paper()
  module <- "repo_check"
  mo <- module_run(paper, module, local_path = local_path)

  expect_equal(mo$summary_table$repo_n, 2)
  expect_true("analysis.R" %in% mo$table$file_name)
  expect_true("README.md"  %in% mo$table$file_name)
})

test_that("repo_check local_path only", {
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(test_paper(), "repo_check", local_path = local_path)

  # one repo: the local folder
  expect_equal(mo$summary_table$repo_n, 1)
  expect_equal(mo$summary_table$files_n, 7)
  expect_equal(mo$summary_table$files_code, 5)  # .do is "stats" type, not "code"
  expect_equal(mo$summary_table$files_data, 1)
  expect_equal(mo$summary_table$files_readme, 1)
  expect_equal(mo$summary_table$files_zip, 0)

  # repo type is "local"
  expect_true("analysis.R" %in% mo$table$file_name)
  expect_true("README.md" %in% mo$table$file_name)

  # README present, no zip: green
  expect_equal(mo$traffic_light, "green")
})

test_that("repo_check paper + local_path", {
  # osf/629bx mock: 4 files (2 code, 1 data, 0 readme, 1 zip)
  # fixture_dir:    5 files (3 code, 1 data, 1 readme, 0 zip)
  paper <- test_paper(url = "https://osf.io/629bx")
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(paper, "repo_check", local_path = local_path)

  # two repos: OSF + local
  expect_equal(mo$summary_table$repo_n, 2)
  expect_equal(mo$summary_table$files_n, 11)

  # combined counts
  expect_equal(mo$summary_table$files_code, 7)  # .do is "stats" type, not "code"
  expect_equal(mo$summary_table$files_readme, 1)  # only local has README
  expect_equal(mo$summary_table$files_zip, 1)      # only OSF has zip

  # files from both sources present in table
  expect_true("README.md" %in% mo$table$file_name)   # local
  expect_true("analysis.R" %in% mo$table$file_name)  # local
  expect_true(any(grepl("bad\\.R$", mo$table$file_name, ignore.case = TRUE))) # OSF

  # OSF still has no README → repo_no_readme > 0 → yellow
  expect_equal(mo$traffic_light, "yellow")
}, "mock")


# repo_check() + R package exclusion ----

test_that("repo_check excludes an R package's own source tree", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "R"))
  dir.create(file.path(d, "man"))
  writeLines("Package: mypkg\nVersion: 0.1.0", file.path(d, "DESCRIPTION"))
  writeLines("export(foo)", file.path(d, "NAMESPACE"))
  writeLines("foo <- function() 1", file.path(d, "R", "foo.R"))
  writeLines("\\name{foo}", file.path(d, "man", "foo.Rd"))
  writeLines("x <- 1", file.path(d, "analysis.R"))
  writeLines("a,b\n1,2", file.path(d, "data.csv"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  # package files gone entirely, non-package files still listed
  expect_false(any(grepl("^DESCRIPTION$|^NAMESPACE$|foo\\.R$|foo\\.Rd$",
                         mo$table$file_name)))
  expect_true("analysis.R" %in% mo$table$file_name)
  expect_true("data.csv" %in% mo$table$file_name)
  expect_equal(mo$summary_table$files_n, 2)
})

test_that("repo_check keeps files when DESCRIPTION has no matching NAMESPACE", {
  d <- withr::local_tempdir()
  writeLines("Package: mypkg\nVersion: 0.1.0", file.path(d, "DESCRIPTION"))
  writeLines("x <- 1", file.path(d, "analysis.R"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_true("DESCRIPTION" %in% mo$table$file_name)
  expect_true("analysis.R" %in% mo$table$file_name)
})

test_that("repo_check keeps a root-level package's own files when it IS the deposit", {
  # a study that shares its own data and analysis code packaged as an R
  # package (e.g. a study-specific GitHub repo like wx-ecology/BaBA): only
  # packaging scaffolding (.Rbuildignore, .Rproj, LICENSE, README) sits
  # outside the package's R/, man/, data/ -- nothing data/code-shaped, so
  # there is no "outside" for the study's content to live in and the
  # exclusion must not strip the package's own real data/code.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "R"))
  dir.create(file.path(d, "man"))
  dir.create(file.path(d, "data"))
  writeLines("Package: mypkg\nVersion: 0.1.0", file.path(d, "DESCRIPTION"))
  writeLines("export(foo)", file.path(d, "NAMESPACE"))
  writeLines("foo <- function() 1", file.path(d, "R", "foo.R"))
  writeLines("\\name{foo}", file.path(d, "man", "foo.Rd"))
  save(list = "x", file = file.path(d, "data", "study_data.rda"), envir = list2env(list(x = 1)))
  writeLines("", file.path(d, ".Rbuildignore"))
  writeLines("MIT", file.path(d, "LICENSE"))
  writeLines("# mypkg", file.path(d, "README.md"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_true("DESCRIPTION" %in% mo$table$file_name)
  expect_true("NAMESPACE" %in% mo$table$file_name)
  expect_true("foo.R" %in% mo$table$file_name)
  expect_true("study_data.rda" %in% mo$table$file_name)
})

test_that("a root-level package that IS the deposit is kept despite its CI config files (#469)", {
  # .travis.yml / codecov.yml / GitHub Actions workflows classify as "code"
  # by their .yml extension, which made the package look vendored and
  # removed all of its files. They are build/test configuration, not analysis
  # code, and stay listed themselves.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "R"))
  dir.create(file.path(d, ".github", "workflows"), recursive = TRUE)
  writeLines("Package: mypkg\nVersion: 0.1.0", file.path(d, "DESCRIPTION"))
  writeLines("export(foo)", file.path(d, "NAMESPACE"))
  writeLines("foo <- function() 1", file.path(d, "R", "foo.R"))
  writeLines("language: r", file.path(d, ".travis.yml"))
  writeLines("comment: false", file.path(d, "codecov.yml"))
  writeLines("on: push", file.path(d, ".github", "workflows", "R-CMD-check.yaml"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_true("foo.R" %in% mo$table$file_name)
  expect_true("DESCRIPTION" %in% mo$table$file_name)
  expect_true("codecov.yml" %in% mo$table$file_name)
})

test_that("a paper's own config.yml still counts as content next to a root-level package", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "R"))
  writeLines("Package: mypkg\nVersion: 0.1.0", file.path(d, "DESCRIPTION"))
  writeLines("export(foo)", file.path(d, "NAMESPACE"))
  writeLines("foo <- function() 1", file.path(d, "R", "foo.R"))
  writeLines("alpha: 0.05", file.path(d, "config.yml"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_false("foo.R" %in% mo$table$file_name)
  expect_true("config.yml" %in% mo$table$file_name)
})

# files that do not belong in a repository ----

test_that(".useless_file_kind recognises every kind of useless file", {
  os <- "operating system"
  expected <- c(
    # macOS: __MACOSX/ folder (also as the folder itself), "._" copies,
    # .DS_Store, .localized, Icon\r, volume folders
    "LAMP.zip/__MACOSX/LAMP/._data.csv"     = os,
    "__MACOSX"                              = os,
    "study/._analysis.R"                    = os,
    "study/.DS_Store"                       = os,
    "study/.localized"                      = os,
    "study/Icon\r"                          = os,
    ".AppleDouble/data.csv"                 = os,
    ".Spotlight-V100/store.db"              = os,
    ".Trashes/501/x"                        = os,
    ".fseventsd/0001"                       = os,
    # Windows (backslashes, any case) and Linux desktops
    "img\\Thumbs.db"                        = os,
    "img/ehthumbs.db"                       = os,
    "Desktop.ini"                           = os,
    "$RECYCLE.BIN/S-1-5/x.csv"              = os,
    ".Trash-1000/files/x.csv"               = os,
    "study/.directory"                      = os,
    # RStudio, Jupyter, Python, open documents
    "LAMP/.Rproj.user/shared/notebooks/x"   = "RStudio session files",
    "nb/.ipynb_checkpoints/a-checkpoint.ipynb" = "Jupyter checkpoints",
    "code/__pycache__/utils.cpython-311.pyc" = "compiled Python files",
    "code/utils.pyc"                        = "compiled Python files",
    "docs/~$report.docx"                    = "open-document lock files",
    # at the top level: basename() would expand the leading "~"
    "~$report.docx"                         = "open-document lock files",
    "data/~$scores.xlsx"                    = "open-document lock files",
    "slides/~$talk.pptx"                    = "open-document lock files",
    "docs/.~lock.report.docx#"              = "open-document lock files",
    "~$notes.txt"                           = "open-document lock files",
    # the junk rules of TU/e's data managers (RAPS data manager check)
    ".TemporaryItems/folders.501/x"         = os,
    ".Rhistory"                             = "R history",
    "code/.Rhistory"                        = "R history",
    "analysis~"                             = "editor backups",
    "analysis.R.bak"                        = "editor backups",
    "code/.analysis.R.swp"                  = "editor backups",
    "code/.analysis.R.swo"                  = "editor backups",
    "notes.tmp"                             = "temporary files",
    "export.TEMP"                           = "temporary files",
    ".git/config"                           = "version control",
    "sub/.git/objects/ab/cdef"              = "version control",
    ".svn/entries"                          = "version control",
    ".hg/store/data"                        = "version control",
    ".idea/workspace.xml"                   = "editor settings",
    ".vscode/settings.json"                 = "editor settings"
  )
  expect_equal(.useless_file_kind(names(expected)), unname(expected))
  expect_true(all(.is_useless_file(names(expected))))
})

test_that(".useless_file_severity", {
  kinds <- c("operating system", "R history", "editor backups", "temporary files",
             "open-document lock files", "version control", "editor settings", NA)
  expect_equal(.useless_file_severity(kinds),
               c(rep("problem", 5), "suggestion", "suggestion", NA))
})

test_that(".useless_file_kind keeps every file that may matter", {
  keep <- c("data.csv", "study/a_.csv", "MACOSX_notes.txt", "analysis.R",
            # may matter to someone, deliberately not treated as useless
            ".RData", "report_cache/html/chunk.rdb", "renv.lock", ".gitignore",
            # names that only look like useless files
            "my.Rproj", ".Rproj.user.txt", "pycache_notes.txt", "utils.py",
            "Thumbs.db.csv", "lock.docx", ".github/workflows/check.yml",
            "git/notes.txt", "temperature.csv", "data.backup.csv",
            "Rhistory_notes.txt", "tmp/data.csv")
  expect_true(all(is.na(.useless_file_kind(keep))))
  expect_false(any(.is_useless_file(keep)))
  expect_true(is.na(.useless_file_kind(NA_character_)))
  expect_equal(.useless_file_kind(character(0)), character(0))
  expect_equal(.is_useless_file(character(0)), logical(0))
})

test_that("repo_check leaves out and reports files that do not belong in a repository", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "__MACOSX"))
  dir.create(file.path(d, "__pycache__"))
  writeLines("a,b\n1,2", file.path(d, "data.csv"))
  writeLines("x <- 1", file.path(d, "analysis.R"))
  writeLines("junk", file.path(d, "__MACOSX", "data.csv"))
  writeLines("junk", file.path(d, "Thumbs.db"))
  writeLines("junk", file.path(d, "__pycache__", "utils.cpython-311.pyc"))
  writeLines("junk", file.path(d, "~$report.docx"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  # only the real files are listed and counted
  expect_setequal(mo$table$file_name, c("data.csv", "analysis.R"))
  expect_equal(mo$summary_table$files_n, 2)
  # the useless files are reported, by kind
  expect_match(mo$summary_text, "left out 4 files that do not belong in a repository", fixed = TRUE)
  expect_match(mo$summary_text, "operating system (2)", fixed = TRUE)
  expect_match(mo$summary_text, "compiled Python files (1)", fixed = TRUE)
  expect_match(mo$summary_text, "open-document lock files (1)", fixed = TRUE)
  report <- paste(mo$report, collapse = "\n")
  expect_match(report, "Files that do not belong in the repository", fixed = TRUE)
  expect_match(report, "Thumbs.db", fixed = TRUE)
  # and they are not flagged for naming
  expect_false(any(grepl("Thumbs|pycache|~\\$", mo$naming_issues$file_name %||% character(0))))
  # they are something to fix, and returned for other modules
  expect_equal(mo$traffic_light, "red")
  expect_equal(nrow(mo$useless_files), 4)
  expect_true(all(c("repo_url", "file_path", "kind", "severity") %in% names(mo$useless_files)))
  expect_true(all(mo$useless_files$severity == "problem"))
})

test_that("repo_check finds hidden useless files in a local folder", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "code"))
  writeLines("a,b\n1,2", file.path(d, "data.csv"))
  writeLines("x <- 1", file.path(d, "code", "analysis.R"))
  writeLines("junk", file.path(d, ".DS_Store"))
  writeLines("q()", file.path(d, "code", ".Rhistory"))
  # a hidden file that is not useless stays out of the listing, as before
  writeLines("data/", file.path(d, ".gitignore"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_setequal(mo$table$file_name, c("data.csv", "analysis.R"))
  expect_setequal(mo$useless_files$kind, c("operating system", "R history"))
  expect_equal(mo$traffic_light, "red")
  expect_match(mo$summary_text, "left out 2 files that do not belong", fixed = TRUE)
})

test_that("repo_check: version control and editor settings are suggestions", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, ".git"))
  dir.create(file.path(d, ".vscode"))
  writeLines("a,b\n1,2", file.path(d, "data.csv"))
  writeLines("[core]", file.path(d, ".git", "config"))
  writeLines("{}", file.path(d, ".vscode", "settings.json"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_equal(mo$table$file_name, "data.csv")
  expect_equal(sort(mo$useless_files$kind), c("editor settings", "version control"))
  expect_true(all(mo$useless_files$severity == "suggestion"))
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "Keep them only if you mean to share them", fixed = TRUE)
  expect_no_match(mo$summary_text, "Remove", fixed = TRUE)
})

test_that("repo_check reports nothing when there are no useless files", {
  d <- withr::local_tempdir()
  writeLines("a,b\n1,2", file.path(d, "data.csv"))
  mo <- module_run(test_paper(), "repo_check", local_path = d)
  expect_no_match(mo$summary_text, "do not belong", fixed = TRUE)
  expect_no_match(paste(mo$report, collapse = "\n"), "do not belong", fixed = TRUE)
  expect_equal(nrow(mo$useless_files), 0)
  expect_true(mo$traffic_light != "red")
})

test_that("data_check leaves useless files out of a zip it unpacks", {
  skip_if_not_installed("zip")
  llm_use(FALSE)
  src <- withr::local_tempdir()
  dir.create(file.path(src, "__MACOSX"))
  write.csv(data.frame(id = 1:5, score = c(2.5, 3.1, 4.0, 3.3, 2.9)),
            file.path(src, "scores.csv"), row.names = FALSE)
  writeLines("junk", file.path(src, "__MACOSX", "._scores.csv"))
  d <- withr::local_tempdir()
  zip::zip(file.path(d, "study.zip"), c("scores.csv", "__MACOSX/._scores.csv"), root = src)

  mo <- module_run(test_paper(), "data_check", local_path = d, local_only = TRUE)

  expect_true("scores.csv" %in% mo$structure$file_name)
  expect_false(any(.is_useless_file(mo$structure$file_path %||% mo$structure$file_name)))
  expect_false("._scores.csv" %in% mo$structure$file_name)
})

test_that("repo_check excludes a nested vendored package but keeps real sibling content", {
  # a study's repo that bundles a vendored copy of someone else's general-
  # purpose package (its own DESCRIPTION+NAMESPACE nested in a subfolder)
  # alongside the study's OWN real analysis files at the repo root -- only
  # the vendored package's files should be excluded.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "vendored_pkg", "R"), recursive = TRUE)
  writeLines("Package: vendoredpkg\nVersion: 0.1.0", file.path(d, "vendored_pkg", "DESCRIPTION"))
  writeLines("export(bar)", file.path(d, "vendored_pkg", "NAMESPACE"))
  writeLines("bar <- function() 1", file.path(d, "vendored_pkg", "R", "bar.R"))
  writeLines("x <- 1", file.path(d, "analysis.R"))
  writeLines("a,b\n1,2", file.path(d, "data.csv"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_false(any(grepl("^DESCRIPTION$|^NAMESPACE$|bar\\.R$", mo$table$file_name)))
  expect_true("analysis.R" %in% mo$table$file_name)
  expect_true("data.csv" %in% mo$table$file_name)
})

test_that("repo_check keeps a package in a subfolder when nothing else is real data or code (#505)", {
  # the paper's own package one folder down, as in github.com/afernandez1303/good
  # ("good 2/"), with a README.Rmd beside it and a README.md at the top: the
  # package is the deposit, so its files are kept
  d <- withr::local_tempdir()
  pkg <- file.path(d, "good 2")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines("Package: good\nVersion: 0.1.0", file.path(pkg, "DESCRIPTION"))
  writeLines("export(dgood)", file.path(pkg, "NAMESPACE"))
  writeLines("dgood <- function(x) x", file.path(pkg, "R", "dgood.R"))
  writeLines("# good", file.path(pkg, "README.Rmd"))
  writeLines("# good", file.path(d, "README.md"))

  mo <- module_run(test_paper(), "repo_check", local_path = d)

  expect_true(all(c("DESCRIPTION", "NAMESPACE", "dgood.R") %in% mo$table$file_name))
})


# repo_check() + local_only ----

test_that("repo_check local_only = TRUE ignores online repos, checks local only", {
  # paper has OSF link that would normally return 4 files
  paper     <- test_paper(url = "https://osf.io/629bx")
  local_path <- test_path("fixtures", "code_files")
  mo <- module_run(paper, "repo_check", local_path = local_path, local_only = TRUE)

  # only 1 repo: the local folder — OSF link silently skipped
  expect_equal(mo$summary_table$repo_n, 1)
  # all files come from the local fixture (7 files)
  expect_equal(mo$summary_table$files_n, 7)
  # no OSF URLs anywhere in the table
  expect_false(any(grepl("osf\\.io", mo$table$repo_url, ignore.case = TRUE)))
  # local files present
  expect_true("analysis.R" %in% mo$table$file_name)
  expect_true("README.md"  %in% mo$table$file_name)
})

test_that("repo_check local_only = TRUE with no local_path returns na", {
  # nothing to check: online skipped, no local path provided
  mo <- module_run(test_paper(), "repo_check", local_only = TRUE)

  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$repo_n, 0)
})

test_that("repo_check local_only = TRUE with online URLs but no local_path returns na", {
  # paper has an OSF link, but local_only suppresses online lookup; no local_path given
  paper <- test_paper(url = "https://osf.io/629bx")
  mo <- module_run(paper, "repo_check", local_only = TRUE)

  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$repo_n, 0)
})

test_that("repo_check local_only = FALSE is the same as the default", {
  # passing local_only = FALSE should produce identical output to omitting it
  local_path <- test_path("fixtures", "code_files")
  paper      <- test_paper()

  mo_default  <- module_run(paper, "repo_check", local_path = local_path)
  mo_explicit <- module_run(paper, "repo_check", local_path = local_path, local_only = FALSE)

  expect_equal(mo_default$summary_table, mo_explicit$summary_table)
  expect_equal(mo_default$table,         mo_explicit$table)
  expect_equal(mo_default$traffic_light, mo_explicit$traffic_light)
}, "mock")

test_that("repo_check local_only = TRUE without local_path ignores multiple online repo types", {
  # paper has OSF, GitHub, and ResearchBox links — all should be skipped
  text  <- c("osf.io/629bx", "github.com/scienceverse/demo", "https://researchbox.org/4377")
  paper <- test_paper()
  paper$url <- data.frame(href = text, text_id = 1:3)
  mo <- module_run(paper, "repo_check", local_only = TRUE)

  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$repo_n, 0)
})

# repo_check() + a zip inside a ResearchBox ----
# A ResearchBox row carries the box's web page as file_url and the copy
# unpacked from the box's zip as file_location. A zip inside the box used to be
# peeked at the web page (which answers a Range request with 406, verified
# 2026-10-13); it is now listed from the local copy, with no request.
.real_rbox_file_download <- get("rbox_file_download", envir = asNamespace("metacheck"),
                                inherits = FALSE)
test_that("a zip inside a ResearchBox is listed from its local copy", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "Data"))
  writeLines("id,x\n1,2", file.path(d, "Data", "study1.csv"))
  writeLines("x <- 1", file.path(d, "analysis.R"))
  withr::with_dir(d, utils::zip("inner.zip", c("Data/study1.csv", "analysis.R"),
                                flags = "-q"))
  skip_if_not(file.exists(file.path(d, "inner.zip")), "zip utility unavailable")
  box <- "https://researchbox.org/99999"
  local_mocked_bindings(rbox_file_download = function(rb_url, pb = NULL, ...) {
    data.frame(rb_url = box, name = "ResearchBox 99999/inner.zip",
               file_location = file.path(d, "inner.zip"),
               size = file.size(file.path(d, "inner.zip")), type = "archive",
               isdir = FALSE, stringsAsFactors = FALSE)
  }, .rbox_box_meta = \(...) data.frame(RB_license = NA_character_, RB_status = NA_character_))
  httr2::local_mocked_responses(function(req) stop("no request expected: ", req$url))

  paper <- test_paper(url = box)
  mo <- module_run(paper, "repo_check")
  expect_setequal(mo$table$file_name, c("study1.csv", "analysis.R"))
  expect_true(all(mo$table$archive_url == file.path(d, "inner.zip")))
  expect_true(all(is.na(mo$table$file_location)))
})
assignInNamespace("rbox_file_download", .real_rbox_file_download, ns = "metacheck")

test_that("repo_check reads the licence of the project a cited registration was made from (#486)", {
  # 10.1002/2688-8319.12402 cites registration TP78A, made from project
  # qw685, whose files repo_check lists. The licence numbers come from the
  # records osf_info() reads anyway; only their names are asked for.
  parent_lic <- "cc-by"
  reg_lic <- NA_character_
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE, ...) {
    if (grepl("tp78a", osf_url, ignore.case = TRUE))
      return(data.frame(osf_url = osf_url, osf_id = "tp78a", osf_type = "registrations",
                        parent = "qw685", license_id = reg_lic,
                        kind = NA_character_, public = TRUE, name = NA_character_,
                        path = NA_character_, download_url = NA_character_, size = NA_real_,
                        filetype = NA_character_, provider = NA_character_))
    data.frame(osf_url = osf_url, osf_id = c("qw685", "f1"), osf_type = c("nodes", "files"),
               parent = NA_character_, license_id = c(parent_lic, NA),
               kind = c(NA, "file"), public = TRUE, name = c(NA, "data.csv"),
               path = c(NA, "/data.csv"), download_url = c(NA, "https://osf.io/download/abcde"),
               size = c(NA, 10), filetype = c(NA, "data"), provider = c(NA, "osfstorage"))
  }
  paper <- test_paper(text = "Data: https://doi.org/10.17605/OSF.IO/TP78A")
  asked <- character(0)
  local_mocked_bindings(
    online = \(...) TRUE, osf_info = osf_info_mock,
    .osf_license_name = \(ids) {
      asked <<- c(asked, ids)
      ifelse(ids %in% "cc-by", "CC-By Attribution 4.0 International", NA_character_)
    }
  )
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_equal(mo$repo_metadata$repo_url, "https://osf.io/qw685")
  expect_equal(mo$repo_metadata$license, "CC-By Attribution 4.0 International")
  expect_false(is.na(mo$repo_metadata$paper_id))
  expect_equal(asked, "cc-by")

  # a parent without a licence takes the registration's
  parent_lic <- NA_character_
  reg_lic <- "cc-by"
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_equal(mo$repo_metadata$license, "CC-By Attribution 4.0 International")

  # neither has one: no licence
  reg_lic <- NA_character_
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_true(is.na(mo$repo_metadata$license))
})

test_that("repo_check names an OSF project listed only in part at osf_max_requests", {
  asked <- NULL
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE,
                            max_requests = Inf, ...) {
    asked <<- c(asked, max_requests)
    d <- data.frame(osf_url = osf_url, osf_id = "abcde", osf_type = c("nodes", "files"),
                    parent = NA_character_, kind = c(NA, "file"), public = TRUE,
                    name = c("A study", "data.csv"), path = c(NA, "/data.csv"),
                    download_url = c(NA, "https://osf.io/download/fghij"),
                    size = c(NA, 10), filetype = c(NA, "data"), provider = c(NA, "osfstorage"))
    if (is.finite(max_requests)) d$listing_cut <- TRUE
    d
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  paper <- test_paper(text = "Data: https://osf.io/abcde")

  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_equal(asked, 50)
  expect_equal(mo$partial_repos$repo_url, "https://osf.io/abcde")
  expect_equal(mo$partial_repos$files_listed, 1L)
  expect_true(mo$ownership$listing_cut[mo$ownership$repo_url == "https://osf.io/abcde"])
  expect_true(any(grepl("Partly Listed Repositories", mo$report)))
  expect_match(mo$summary_text, "listed only part of 1 OSF project")

  # without a limit nothing is cut
  mo <- module_run(paper, "repo_check", peek_zips = FALSE, osf_max_requests = Inf)
  expect_equal(nrow(mo$partial_repos), 0)
  expect_false(any(mo$ownership$listing_cut))
  expect_false(any(grepl("Partly Listed Repositories", mo$report)))
})

test_that("a listing the OSF refused in part, and a project it could not look up, are named by repo_check, code_check and data_check (#681)", {
  llm_use(FALSE)
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE,
                            max_requests = Inf, ...) {
    if (grepl("fghij", osf_url))
      return(data.frame(osf_url = osf_url, osf_id = "fghij", osf_type = "error",
                        error = "the OSF API did not answer (HTTP 503)"))
    d <- data.frame(osf_url = osf_url, osf_id = c("abcde", "f1", "f2"),
                    osf_type = c("nodes", "files", "files"),
                    parent = NA_character_, kind = c(NA, "file", "file"), public = TRUE,
                    name = c("A study", "data.csv", "analysis.R"),
                    path = c(NA, "/data.csv", "/analysis.R"),
                    download_url = c(NA, "https://osf.io/download/f1", "https://osf.io/download/f2"),
                    size = c(NA, 10, 10), filetype = c(NA, "data", "code"),
                    provider = c(NA, "osfstorage", "osfstorage"))
    d$listing_short <- TRUE
    d
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  paper <- test_paper(text = "Data: https://osf.io/abcde and code: https://osf.io/fghij")

  out <- suppressWarnings(suppressMessages(report_module_run(
    paper, c("repo_check", "code_check", "data_check"),
    args = list(repo_check = list(peek_zips = FALSE),
                code_check = list(download = FALSE),
                data_check = list(download = "none")))))
  rc <- out$repo_check
  expect_equal(rc$partial_repos$repo_url, "https://osf.io/abcde")
  expect_equal(rc$partial_repos$reason, "refused by the OSF")
  expect_equal(rc$partial_repos$files_listed, 2L)
  expect_true(rc$ownership$listing_short[rc$ownership$repo_url == "https://osf.io/abcde"])
  expect_false(rc$ownership$listing_cut[rc$ownership$repo_url == "https://osf.io/abcde"])
  expect_match(paste(rc$report, collapse = " "),
               "The OSF refused part of the listing of https://osf.io/abcde (2 files listed)", fixed = TRUE)
  expect_match(rc$summary_text, "because the OSF refused part of the listing; run the check again", fixed = TRUE)
  expect_equal(rc$gated_repos$paper_id, paper$paper_id)
  expect_equal(rc$gated_repos$repo_url, "https://osf.io/fghij")

  for (m in c("code_check", "data_check")) {
    mo <- out[[m]]
    expect_false(identical(mo$traffic_light, "fail"), info = m)
    # files went unchecked, so the light is at least yellow
    expect_true(mo$traffic_light %in% c("yellow", "red"), info = m)
    report <- paste(unlist(mo$report), collapse = " ")
    expect_match(report, "Repositories not listed in full", fixed = TRUE, info = m)
    expect_match(report, "https://osf.io/abcde: the OSF refused part of the listing", fixed = TRUE, info = m)
    expect_match(report, "https://osf.io/fghij: could not be listed (the OSF API did not answer (HTTP 503))",
                 fixed = TRUE, info = m)
    expect_match(mo$summary_text, "We could not list every file of 2 repositories", fixed = TRUE, info = m)
  }
})

test_that(".repos_not_listed_text names partly listed and unlisted repositories, with their reason (#681)", {
  partial <- data.frame(paper_id = "p", repo_url = c("https://osf.io/aaaaa", "https://osf.io/bbbbb"),
                        files_listed = c(7L, 1L), reason = c("refused by the OSF", "request limit"))
  gated <- data.frame(paper_id = "p",
                      repo_url = c("https://osf.io/ccccc", "https://osf.io/ddddd", "https://osf.io/aaaaa"),
                      repo_type = "osf", repo_error = c("the OSF API did not answer (HTTP 503)", "private", "x"))
  # ddddd has files, so it was listed; aaaaa is named once, as partly listed
  x <- .repos_not_listed_text(partial, gated, "https://osf.io/ddddd")
  expect_equal(x$report[1], "#### Repositories not listed in full")
  expect_length(x$report, 5)
  expect_match(x$report[3], "https://osf.io/aaaaa: the OSF refused part of the listing, also when asked again (7 files listed). Run the check again later.", fixed = TRUE)
  expect_match(x$report[4], "the listing stopped at the request limit (1 file listed)", fixed = TRUE)
  expect_match(x$report[5], "https://osf.io/ccccc: could not be listed (the OSF API did not answer (HTTP 503))", fixed = TRUE)
  expect_match(x$summary, "^We could not list every file of 3 repositories")
  # a table without `reason` (an older repo_check output) is a cut listing
  x <- .repos_not_listed_text(partial[2, 1:3], NULL, character(0))
  expect_match(x$report[2], "this repository, because it could not", fixed = TRUE)
  expect_match(x$report[3], "request limit", fixed = TRUE)
  expect_null(.repos_not_listed_text(NULL, NULL, character(0))$report)
  expect_null(.repos_not_listed_text(partial[0, ], gated[0, ], character(0))$summary)
  expect_null(.repos_not_listed_text(NULL, gated[2, ], "https://osf.io/ddddd")$report)
})

test_that("code_check says a missing file may be in a repository not listed in full (#681)", {
  p <- test_paper()
  dir <- withr::local_tempdir()
  script <- file.path(dir, "analysis.R")
  writeLines(c("# read the data", "dat <- read.csv('results.csv')"), script)
  tbl <- data.frame(paper_id = p$paper_id, repo_url = "https://osf.io/abcde",
                    repo_type = "osf", file_name = "analysis.R", file_path = "analysis.R",
                    file_url = NA_character_, file_size = 100, file_type = "code",
                    file_location = script)
  partial <- data.frame(paper_id = p$paper_id, repo_url = "https://osf.io/abcde",
                        files_listed = 1L, reason = "refused by the OSF")
  prev <- structure(list(paper = p, module = "repo_check", table = tbl, partial_repos = partial,
                         summary_table = data.frame(paper_id = p$paper_id)),
                    class = "metacheck_module_output")
  mo <- module_run(prev, "code_check", download = FALSE)
  report <- paste(unlist(mo$report), collapse = " ")
  expect_match(report, "could not be automatically identified in the same repository as the script (a file you share in another repository is listed here too). This may be because a repository was listed only in part or not at all", fixed = TRUE)
  expect_match(mo$summary_text, "We could not list every file of 1 repository", fixed = TRUE)

  # listed in full: the sentence is as before
  prev$partial_repos <- NULL
  mo <- module_run(prev, "code_check", download = FALSE)
  report <- paste(unlist(mo$report), collapse = " ")
  expect_match(report, "could not be automatically identified in the same repository as the script (a file you share in another repository is listed here too). Check whether", fixed = TRUE)
  expect_false(grepl("not listed in full", report, fixed = TRUE))
})

test_that(".cap_report_partial words a refused listing apart from a cut one (#681)", {
  partial <- data.frame(paper_id = "p", repo_url = c("https://osf.io/abcde", "https://osf.io/zzzzz"),
                        files_listed = c(3L, 1L), reason = c("refused by the OSF", "request limit"))
  w <- character(0)
  withCallingHandlers(
    suppressMessages(metacheck:::.cap_report_partial(partial, partial$repo_url)),
    warning = \(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  expect_length(w, 2)
  expect_match(w[1], "the OSF refused part of the listing, also when asked again", fixed = TRUE)
  expect_false(grepl("osf_max_requests", w[1]))
  expect_match(w[2], "osf_max_requests", fixed = TRUE)
})

test_that("a listing its host could not give in full is named in the report, the download warning and the other checks (A2-6)", {
  # LDbase could not read one item of the project: only a warning said so
  u <- "https://ldbase.org/projects/55d2face-9550-48e2-990f-c04bfe6dded5"
  ldbase_mock <- function(ldbase_url, ...) {
    d <- data.frame(ldbase_url = ldbase_url, doi = NA_character_, license = NA_character_,
                    files_incomplete = TRUE)
    d$files <- list(data.frame(file_name = c("data.csv", "analysis.R"),
                               file_path = c("Study/data.csv", "Study/analysis.R"),
                               file_url = paste0("https://ldbase.org/f/", 1:2)))
    d
  }
  local_mocked_bindings(online = \(...) TRUE, ldbase_info = ldbase_mock)
  paper <- test_paper(text = paste("Data and code:", u))
  mo <- suppressWarnings(suppressMessages(module_run(paper, "repo_check", peek_zips = FALSE)))
  expect_equal(mo$partial_repos$repo_url, u)
  expect_equal(mo$partial_repos$reason, "listing incomplete")
  expect_equal(mo$partial_repos$files_listed, 2L)
  r <- paste(mo$report, collapse = "\n")
  expect_match(r, "Partly Listed Repositories", fixed = TRUE)
  expect_match(r, "The host could not list every file of", fixed = TRUE)
  expect_match(mo$summary_text, "because the host could not list every file", fixed = TRUE)
  # not worded as an OSF project at the request limit
  expect_false(grepl("osf_max_requests", r, fixed = TRUE))

  # a complete listing is not named
  local_mocked_bindings(ldbase_info = function(...) { d <- ldbase_mock(...); d$files_incomplete <- FALSE; d })
  mo <- suppressWarnings(suppressMessages(module_run(paper, "repo_check", peek_zips = FALSE)))
  expect_equal(nrow(mo$partial_repos), 0)

  # the texts of the download warning and of code_check and data_check
  partial <- data.frame(paper_id = "p", repo_url = u, files_listed = 2L, reason = "listing incomplete")
  x <- .repos_not_listed_text(partial, NULL, character(0))
  expect_match(x$report[3], "the host could not list every file (2 files listed)", fixed = TRUE)
  expect_match(x$summary, "the host could not list every file", fixed = TRUE)
  expect_false(grepl("request limit", paste(c(x$report, x$summary), collapse = " "), fixed = TRUE))
  w <- character(0)
  withCallingHandlers(
    suppressMessages(metacheck:::.cap_report_partial(partial, u)),
    warning = \(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  expect_length(w, 1)
  expect_match(w, "the host could not list every file", fixed = TRUE)
  expect_false(grepl("osf_max_requests", w, fixed = TRUE))
})

test_that(".cap_report_partial warns once per partly listed repository that is downloaded from", {
  partial <- data.frame(paper_id = "p", repo_url = c("https://osf.io/abcde", "https://osf.io/abcde", "https://osf.io/zzzzz"),
                        files_listed = c(3L, 3L, 1L))
  w <- character(0)
  withCallingHandlers(
    suppressMessages(metacheck:::.cap_report_partial(partial, c("https://osf.io/abcde", "https://github.com/a/b"))),
    warning = \(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  expect_length(w, 1)
  expect_match(w, "https://osf.io/abcde was listed only in part \\(3 files listed\\)")
  expect_match(w, "osf_max_requests")
  expect_silent(metacheck:::.cap_report_partial(NULL, "https://osf.io/abcde"))
  expect_silent(metacheck:::.cap_report_partial(partial[0, ], "https://osf.io/abcde"))
})

test_that("repo_check names a private OSF project read through a view-only link, once (8dn4g_v1)", {
  vo <- "https://osf.io/j9sdn/overview?view_only=0123456789abcdef0123456789abcdef"
  osf_info_mock <- function(osf_url, ...) {
    if (grepl("view_only=", osf_url)) {
      # the OSF lists the files through the view-only link, and says the
      # project is not public
      data.frame(osf_url = osf_url, osf_id = "j9sdn?view_only=0123456789abcdef0123456789abcdef",
                 osf_type = c("nodes", "files"), parent = NA_character_, kind = c(NA, "file"),
                 public = c(FALSE, NA), name = c("A study", "data.csv"), path = c(NA, "/data.csv"),
                 download_url = c(NA, "https://osf.io/download/abcde"), size = c(NA, 10),
                 filetype = c(NA, "data"), provider = c(NA, "osfstorage"))
    } else {
      data.frame(osf_url = osf_url, osf_id = "j9sdn", osf_type = "private", public = FALSE)
    }
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  for (both in c(TRUE, FALSE)) {
    paper <- test_paper(text = if (both) "Data: https://osf.io/j9sdn" else "Data: see the link.", url = vo)
    mo <- module_run(paper, "repo_check", peek_zips = FALSE)
    # the plain link to the same private project is not "could not check"
    expect_equal(nrow(mo$gated_repos), 0, info = both)
    expect_equal(mo$summary_table$repo_n, 1, info = both)
    expect_equal(mo$summary_table$repo_unchecked, 0, info = both)
    expect_equal(mo$summary_table$repo_view_only, 1, info = both)
    expect_equal(mo$view_only$project, "https://osf.io/j9sdn")
    expect_match(mo$summary_text, "The OSF project https://osf.io/j9sdn is private. Metacheck examined the files through the view_only link.", fixed = TRUE)
    expect_match(module_report(mo), "Private repositories checked through a view-only or peer-review link", fixed = TRUE)
    expect_equal(mo$traffic_light, "yellow")
  }
  # a public project read through a view-only link is not named
  local_mocked_bindings(osf_info = function(osf_url, ...) {
    x <- osf_info_mock(osf_url); x$public[x$osf_type == "nodes"] <- TRUE; x })
  mo <- module_run(test_paper(text = "Data: see the link.", url = vo), "repo_check", peek_zips = FALSE)
  expect_equal(nrow(mo$view_only), 0)
  expect_false(grepl("view_only link", mo$summary_text, fixed = TRUE))
})

test_that("osf_type() puts a view-only key at the end of the address (8dn4g_v1)", {
  asked <- NULL
  local_mocked_bindings(osf_get_all_pages = function(url, ...) {
    asked <<- url
    list(relationships = list(referent = list(links = list(related = list(meta = list(type = "nodes"))))))
  })
  expect_equal(osf_type("j9sdn?view_only=0123456789abcdef0123456789abcdef"), "nodes")
  expect_match(asked, "/guids/j9sdn/?resolve=false&view_only=0123456789abcdef0123456789abcdef", fixed = TRUE)
  osf_type("j9sdn")
  expect_true(endsWith(asked, "/guids/j9sdn/?resolve=false"))
})

test_that("repo_check reports an expired Dryad sharing link with its reason (#484)", {
  local_mocked_bindings(
    online = \(...) TRUE,
    .dryad_share_doi = \(url) list(doi = NA_character_, error = "private or expired Dryad sharing link")
  )
  paper <- test_paper(text = "Data: https://datadryad.org/stash/share/NOTAREALTOKEN123")
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_equal(mo$gated_repos$repo_error, "private or expired Dryad sharing link")
})

test_that("repo_check reports each link's own reason when every link of a platform fails (#476)", {
  # When every Figshare link failed, figshare_info() returned no doi/license
  # columns, and building the metadata table stopped with "arguments imply
  # differing number of rows", which then replaced each link's reason.
  local_mocked_bindings(
    online = \(...) TRUE,
    figshare_info = function(figshare_url, ...) data.frame(
      figshare_url = figshare_url, figshare_id = NA_character_, error = "unfound")
  )
  paper <- test_paper(text = "Data: https://figshare.com/articles/dataset/x/99999999")
  mo <- module_run(paper, "repo_check")
  expect_equal(mo$gated_repos$repo_error, "unfound")
  expect_false(any(grepl("differing number of rows", mo$gated_repos$repo_error)))
})

test_that("a publication set aside keeps its title and type in ownership (#634, #637)", {
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = function(zenodo_url, ...) {
      out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "4002076", title = "Kanata Declaration 2020",
                        resource_type = "publication", resource_subtype = "report",
                        doi = "10.5281/zenodo.4002076", license = "cc-by-4.0")
      out$files <- list(list(list(key = "declaration.pdf", size = 1000,
                                  links = list(self = "https://zenodo.org/api/records/4002076/files/declaration.pdf/content"))))
      out
    }
  )
  paper <- test_paper(text = "See the declaration at https://doi.org/10.5281/zenodo.4002076")
  mo <- module_run(paper, "repo_check", references = FALSE)
  # not a deposit, as before: no repository and no files
  expect_equal(mo$summary_table$repo_n, 0)
  o <- mo$ownership
  expect_equal(o$ownership_reason, .own_pub_reason)
  # but its row says what it is
  expect_equal(o$dep_title, "Kanata Declaration 2020")
  expect_equal(o$dep_type, "Report")
  expect_equal(o$n_files, 1L)
})

test_that("a publication whose only other file is a zip is read inside the zip (#634, #637)", local({
  inside <- c("IAS Assessment.bib", "IAS Assessment.ris")
  peeked <- 0
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = function(zenodo_url, ...) {
      out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "7430682", title = "IPBES assessment: full report",
                        resource_type = "publication", resource_subtype = "report",
                        doi = "10.5281/zenodo.7430682", license = "cc-by-4.0")
      f <- \(key, size) list(key = key, size = size,
                             links = list(self = paste0("https://zenodo.org/api/records/7430682/files/", key, "/content")))
      out$files <- list(list(f("Full report.pdf", 1.5e8), f("Citation.zip", 1075)))
      out
    },
    zip_peek = function(url, ...) {
      peeked <<- peeked + 1
      data.frame(name = inside, size = c(500, 500))
    }
  )
  paper <- test_paper(text = "See the report at https://doi.org/10.5281/zenodo.7430682")
  # (peek_zips = FALSE: the publication check reads the zip all the same)
  mo <- module_run(paper, "repo_check", references = FALSE, peek_zips = FALSE)
  expect_equal(peeked, 1)
  expect_equal(mo$ownership$ownership_reason, .own_pub_reason)
  expect_equal(mo$summary_table$repo_n, 0)
  # a zip holding data keeps the record a deposit
  inside <- c("data.csv", "codebook.pdf")
  mo <- module_run(paper, "repo_check", references = FALSE, peek_zips = FALSE)
  expect_false(mo$ownership$ownership_reason %in% .own_pub_reason)
  expect_equal(mo$summary_table$repo_n, 1)
}))

test_that("the files of the authors' own deposit in the reference list are checked, those of a cited tool are not (#785, #737)", {
  tree <- function(url, ...) list(
    gated = FALSE, license = "MIT", info = list(owner = "taiyun", description = "A tool on correlation matrix"),
    files = data.frame(repo = url, name = "corrplot.R", path = "R/corrplot.R", size = 100, type = "file",
                       download_url = paste0(url, "/corrplot.R")))
  record <- function(zenodo_url, ...) {
    out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "123", title = "Beetle traits", resource_type = "dataset",
                      creators = "Smith, Anna", doi = "10.5281/zenodo.123", license = "cc-by-4.0")
    out$files <- list(list(list(key = "traits.csv", size = 200, links = list(self = "https://zenodo.org/traits.csv"))))
    out
  }
  local_mocked_bindings(online = \(...) TRUE, github_tree_files = tree, zenodo_info = record,
                        .github_owner_names = \(owners, ...) rep(NA_character_, length(owners)))
  p <- paper("p1")
  p$info <- data.frame(title = "Extinction risk of beetles", doi = "10.1234/abc")
  p$author <- data.frame(author_id = 1L, given = "Anna", family = "Smith")
  p$text <- data.frame(
    text = c("Data are available on Zenodo (Smith, 2021).", "We created the correlation matrix in corrplot (Wei, 2017).",
             "Smith, A. (2021). Beetle traits. Zenodo. https://doi.org/10.5281/zenodo.123",
             "Wei, T. (2017). R package corrplot. https://github.com/taiyun/corrplot"),
    text_id = 1:4, paragraph_id = 1:4, section_id = c(1L, 1L, 2L, 2L), paper_id = "p1")
  p$section <- data.frame(section_id = 1:2, header = c("Methods", "References"), section_type = c("method", "references"))
  p$bib <- data.frame(bib_id = c("b1", "b2"), authors = c("Smith, A", "Wei, T"), year = c("2021", "2017"),
                      title = c("Beetle traits", "R package corrplot"), doi = NA_character_, text_id = 3:4)
  p$xref <- data.frame(xref_id = c("b1", "b2"), xref_type = "bibr", contents = c("Smith, 2021", "Wei, 2017"), text_id = 1:2)
  mo <- module_run(p, "repo_check", peek_zips = FALSE)
  expect_setequal(mo$ownership$ownership, c("own_this", "others_code"))
  expect_equal(mo$table$file_name, "traits.csv")
  expect_equal(mo$summary_table$ref_own, 1L)
  expect_true(any(grepl("https://doi.org/10.5281/zenodo.123", mo$summary_text, fixed = TRUE)))
})

test_that("a GitHub listing stored without the repository's description is asked for again (#634)", local({
  withr::local_options(metacheck.repo_info_cache.dir = withr::local_tempdir())
  n_calls <- 0
  with_info <- FALSE
  local_mocked_bindings(
    online = \(...) TRUE,
    github_tree_files = function(repo) {
      n_calls <<- n_calls + 1
      out <- list(gated = FALSE, reason = NA_character_, default_branch = "main", license = NA_character_,
                  files = data.frame(repo = "a/b", clean_repo = "a/b", name = "analysis.R", path = "analysis.R",
                                     download_url = "https://raw.githubusercontent.com/a/b/main/analysis.R",
                                     size = 10, type = "code"))
      # as a listing stored before #634 was: without `info`
      if (with_info) out$info <- list(full_name = "a/b", description = "Code for the study", stars = "5")
      out
    }
  )
  paper <- test_paper(text = "Our code is at https://github.com/a/b")
  module_run(paper, "repo_check", references = FALSE, cache = TRUE)
  expect_equal(n_calls, 1)
  with_info <- TRUE
  mo <- module_run(paper, "repo_check", references = FALSE, cache = TRUE)
  expect_equal(n_calls, 2)
  expect_equal(mo$ownership$dep_description, "Code for the study")
  # a complete listing is reused
  module_run(paper, "repo_check", references = FALSE, cache = TRUE)
  expect_equal(n_calls, 2)
}))

test_that("repo_check reports the symbolic links of a GitLab repository (#700)", {
  # gitlab_tree_files() returns them as `links`, as github_tree_files() does;
  # repo_check read `links` for GitHub only
  local_mocked_bindings(
    online = function(...) TRUE,
    gitlab_tree_files = function(repo) {
      list(gated = FALSE, reason = NA_character_, default_branch = "main", license = NA_character_,
           files = data.frame(repo = repo, clean_repo = "a/b", name = "analysis.R", path = "analysis.R",
                              download_url = "https://gitlab.com/a/b/-/raw/main/analysis.R",
                              size = 10, type = "code"),
           links = data.frame(path = "data.csv", target = "../big/data.csv", broken = TRUE))
    }
  )
  paper <- test_paper(text = "Our code is at https://gitlab.com/a/b")
  mo <- module_run(paper, "repo_check", references = FALSE)
  expect_equal(mo$symlinks$path, "data.csv")
  expect_equal(mo$symlinks$repo_url, "https://gitlab.com/a/b")
  expect_equal(mo$table$file_path, "analysis.R")
  expect_match(mo$report, "We left out 1 symbolic link", fixed = TRUE, all = FALSE)
})

test_that("a file without a known extension has no type in the table and is \"other\" in the report (A1-18b)", {
  local_mocked_bindings(
    online = function(...) TRUE,
    gitlab_tree_files = function(repo) {
      list(gated = FALSE, reason = NA_character_, default_branch = "main", license = NA_character_,
           files = .tree_files_table(repo, "a/b", c("analysis.R", "model.joblib"),
                                     "https://gitlab.com/a/b/-/raw/main/", size = 10))
    }
  )
  paper <- test_paper(text = "Our code is at https://gitlab.com/a/b")
  mo <- module_run(paper, "repo_check", references = FALSE)
  expect_equal(mo$table$file_type[match(c("analysis.R", "model.joblib"), mo$table$file_name)], c("code", NA))
  files_tbl <- grep("model.joblib", mo$report, fixed = TRUE, value = TRUE)
  expect_match(files_tbl, "other", fixed = TRUE, all = FALSE)
  expect_false(any(grepl('"NA"', files_tbl, fixed = TRUE)))
})

test_that("repo_check reports why a ResearchBox box could not be downloaded", {
  # rbox_file_download() lists each box that failed in its "failed" attribute;
  # repo_check used to give every box the same reason when all of them failed
  box <- "https://researchbox.org/99999997"
  local_mocked_bindings(
    online = \(...) TRUE,
    rbox_file_download = function(rb_url, ...) .rbox_no_files(data.frame(
      rb_url = box, name = NA_character_, error = "unfound")),
    # a box that could not be downloaded is not asked about again
    .rbox_box_meta = \(...) stop("no licence request expected")
  )
  paper <- test_paper(url = box)
  mo <- suppressWarnings(module_run(paper, "repo_check"))
  expect_equal(mo$gated_repos$repo_error, "ResearchBox did not serve the box: unfound")
  expect_match(mo$summary_text, "We could not check 1 repository", fixed = TRUE)
  expect_equal(nrow(mo$repo_metadata), 0)
})

test_that("repo_check gives a ResearchBox box's licence", {
  d <- withr::local_tempdir()
  writeLines("id,x\n1,2", file.path(d, "study1.csv"))
  box <- "https://researchbox.org/99999"
  local_mocked_bindings(
    online = \(...) TRUE,
    rbox_file_download = function(rb_url, ...) data.frame(
      rb_url = box, name = "Data/study1.csv", file_location = file.path(d, "study1.csv"),
      size = 9, type = "data", isdir = FALSE),
    .rbox_box_meta = \(rb_url, cache = FALSE) data.frame(RB_license = "CC-BY-4.0", RB_status = "public")
  )
  mo <- module_run(test_paper(url = box), "repo_check", peek_zips = FALSE)
  expect_equal(mo$repo_metadata$repo_url, box)
  expect_equal(mo$repo_metadata$license, "CC-BY-4.0")
  expect_true(is.na(mo$repo_metadata$doi))
  # a public box read through its plain link is not named as private
  expect_equal(nrow(mo$view_only), 0)
  expect_equal(mo$summary_table$repo_view_only, 0)
})

test_that("repo_check advises on a ResearchBox box that readers cannot open (#621)", {
  # 7eaw6_v1 links https://researchbox.org/8285 without its passcode; the API
  # and the web page do not show the box
  box <- "https://researchbox.org/8285"
  why <- paste("HTTP 404: This box either does not exist or is not public; web page:",
               "not public: ResearchBox asks for a captcha instead of showing the box;",
               "a peer-review link with its passcode is needed")
  for (err in c(why, "not public: ResearchBox asks for a captcha instead of showing the box")) {
    local_mocked_bindings(
      online = \(...) TRUE,
      rbox_file_download = function(rb_url, ...) .rbox_no_files(data.frame(
        rb_url = rb_url, name = NA_character_, error = err)),
      .rbox_box_meta = \(...) stop("no licence request expected")
    )
    mo <- suppressWarnings(module_run(test_paper(url = box), "repo_check"))
    expect_match(mo$summary_text, paste(
      "The ResearchBox box https://researchbox.org/8285 does not exist or is not public, so",
      "readers who follow the link cannot open it. If the paper is public, consider making",
      "the box public. If the box has to stay private for now, link to its full peer-review",
      "link (https://researchbox.org/8285&PEER_REVIEW_passcode=...), so that the link itself",
      "opens the box."), fixed = TRUE)
    expect_match(module_report(mo), "Repositories that readers cannot open", fixed = TRUE)
    # still a repository that could not be checked
    expect_equal(mo$summary_table$repo_unchecked, 1)
    expect_equal(mo$summary_table$repo_view_only, 0)
    expect_equal(mo$traffic_light, "yellow")
  }

  # not for a box that was not served for another reason, or for a link that
  # has its passcode
  for (u in c(box, paste0(box, "&PEER_REVIEW_passcode=NNONJR"))) {
    err <- if (u == box) "API rate limit exhausted: try later" else why
    local_mocked_bindings(
      online = \(...) TRUE,
      rbox_file_download = function(rb_url, ...) .rbox_no_files(data.frame(
        rb_url = rb_url, name = NA_character_, error = err)),
      .rbox_box_meta = \(...) stop("no licence request expected")
    )
    mo <- suppressWarnings(module_run(test_paper(url = u), "repo_check"))
    expect_match(mo$summary_text, "We could not check 1 repository", fixed = TRUE, info = u)
    expect_false(grepl("readers who follow the link cannot open it", mo$summary_text, fixed = TRUE),
                 info = u)
  }
})

test_that("repo_check names a private ResearchBox box read through its peer-review link (#621)", {
  d <- withr::local_tempdir()
  writeLines("id,x\n1,2", file.path(d, "study1.csv"))
  link <- "https://researchbox.org/8285&PEER_REVIEW_passcode=NNONJR"
  for (status in c("private", NA, "public")) {
    local_mocked_bindings(
      online = \(...) TRUE,
      rbox_file_download = function(rb_url, ...) data.frame(
        rb_url = rb_url, name = "Data/study1.csv", file_location = file.path(d, "study1.csv"),
        size = 9, type = "data", isdir = FALSE),
      .rbox_box_meta = \(rb_url, cache = FALSE) data.frame(RB_license = "CC-BY-4.0",
                                                          RB_status = status)
    )
    mo <- module_run(test_paper(url = link), "repo_check", peek_zips = FALSE)
    expect_equal(mo$summary_table$files_n, 1, info = status)
    if (status %in% "public") {
      # the box is public: the passcode in the link does no harm
      expect_equal(nrow(mo$view_only), 0)
      expect_equal(mo$summary_table$repo_view_only, 0)
      expect_false(grepl("is private", mo$summary_text, fixed = TRUE))
    } else {
      # private, or not known (no ResearchBox key): the passcode shows it is a
      # link meant for peer review
      expect_equal(mo$view_only$project, "https://researchbox.org/8285", info = status)
      expect_equal(mo$summary_table$repo_view_only, 1, info = status)
      expect_match(mo$summary_text, paste(
        "The ResearchBox box https://researchbox.org/8285 is private. Metacheck examined the",
        "files through the peer-review link. If the paper is public, consider making the box",
        "public."), fixed = TRUE)
      expect_match(module_report(mo), "Private repositories checked through a view-only or peer-review link",
                   fixed = TRUE)
      expect_equal(mo$traffic_light, "yellow", info = status)
    }
  }
})

test_that("repo_check reports OSF links it could not check, instead of dropping them (#501)", {
  # During an OSF outage (HTTP 503) every OSF link was removed with the
  # registrations, so the paper read as linking no repository at all.
  paper <- test_paper(text = "Data and code: https://doi.org/10.17605/OSF.IO/CKZVE")
  for (status in c(503L, 404L)) {
    osf_cache_clear()
    local_mocked_bindings(
      online = \(...) TRUE,
      .batch_query = function(urls, ...) lapply(urls, \(u) httr2::response(status_code = status)))
    mo <- suppressWarnings(module_run(paper, "repo_check", cache = FALSE))
    expect_equal(nrow(mo$gated_repos), 1)
    expect_equal(mo$gated_repos$repo_error,
                 if (status == 503L) "the OSF API did not answer (HTTP 503)"
                 else "not found on the OSF (HTTP 404)")
    expect_equal(mo$summary_table$repo_n, 1)
    expect_equal(mo$summary_table$repo_unchecked, 1)
    # not counted as empty, nor as lacking a README
    expect_match(mo$summary_text, "We could not check 1 repository", fixed = TRUE)
    expect_false(grepl("empty repositor", mo$summary_text))
    expect_match(mo$summary_text, "0 repositories without READMEs", fixed = TRUE)
    expect_equal(mo$traffic_light, "yellow")
  }
  # the failed lookups were not kept for the session: the 404 run above asked
  # the OSF again instead of replaying the 503
  osf_cache_clear()
})

test_that("repo_check reports the project of a registration that could not be looked up as not checked", {
  # it was reported as an empty repository without a README, although nothing
  # was known about it
  reason <- "the OSF refused the request (HTTP 403); try again later"
  reg_file <- FALSE
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE, ...) {
    row <- function(type, ...) utils::modifyList(
      data.frame(osf_url = osf_url, osf_type = type, parent = NA_character_, kind = NA_character_,
                 public = NA, name = NA_character_, path = NA_character_, download_url = NA_character_,
                 size = NA_real_, filetype = NA_character_, provider = NA_character_,
                 error = NA_character_), list(...))
    if (!grepl("bbbbb", osf_url)) return(row("error", error = reason))
    reg <- row("registrations", parent = "ccccc", public = TRUE)
    if (!reg_file) return(reg)
    rbind(reg, row("files", kind = "file", public = TRUE, name = "data.csv", path = "/data.csv",
                   download_url = "https://osf.io/download/data", size = 10, filetype = "data",
                   provider = "osfstorage"))
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  paper <- test_paper(text = "Data: https://osf.io/bbbbb")
  mo <- module_run(paper, "repo_check", peek_zips = FALSE, references = FALSE)
  expect_equal(mo$gated_repos$repo_url, "https://osf.io/ccccc")
  # with the registration, as the paper does not link the project itself
  expect_equal(mo$gated_repos$repo_error,
               paste0("source project of the registration https://osf.io/bbbbb: ", reason))
  expect_match(mo$summary_text, "We could not check 1 repository", fixed = TRUE)
  expect_match(module_report(mo), "The contents of this repository could not be retrieved, so nothing below describes them.", fixed = TRUE)
  expect_match(module_report(mo), "source project of the registration https://osf.io/bbbbb", fixed = TRUE)
  expect_false(grepl("empty repositor|closed", mo$summary_text))
  expect_equal(mo$traffic_light, "yellow")

  # the registration's own files are listed, as before, and the report says
  # that they are not read from the project, and why
  reg_file <- TRUE
  for (reason in c(reason, "the OSF API did not answer (HTTP 503)")) {
    mo <- module_run(paper, "repo_check", peek_zips = FALSE, references = FALSE)
    expect_equal(mo$table$file_name, "data.csv")
    expect_equal(mo$table$repo_url, "https://osf.io/ccccc")
    why <- paste0("source project not checked, files retrieved from its registration https://osf.io/bbbbb: ", reason)
    expect_equal(mo$gated_repos$repo_error, why)
    expect_match(module_report(mo), paste0("https://osf.io/ccccc: ", why), fixed = TRUE)
    expect_match(mo$summary_text, paste0(
      "We could not look up 1 registration-linked OSF project: https://osf.io/ccccc (", why, ")."), fixed = TRUE)
    expect_false(grepl("closed", mo$summary_text))
    # its files were listed, so it is not a repository that could not be checked
    expect_equal(mo$summary_table$repo_unchecked, 0)
  }
})

# osf_info() with made-up answers, one for each OSF id: a list with the `type`
# and, where they apply, the `parent` project, the `files` (their names), the
# `error`, and `short` for a listing the OSF refused part of
osf_answers <- function(...) {
  answers <- list(...)
  function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE, ...) {
    a <- answers[[osf_check_id(osf_url)]]
    n <- length(a$files)
    file <- rep(c(FALSE, TRUE), c(1, n))
    name <- c(NA_character_, a$files)
    of_file <- function(x) ifelse(file, x, NA_character_)
    data.frame(osf_url = osf_url, osf_type = ifelse(file, "files", a$type),
               parent = ifelse(file, NA_character_, a$parent %||% NA_character_),
               kind = of_file("file"), public = !a$type %in% "private",
               name = name, path = of_file(paste0("/", name)),
               download_url = of_file(paste0(osf_url, "/", name)),
               size = ifelse(file, 10, NA_real_), filetype = of_file(filetype(name)),
               provider = "osfstorage",
               error = ifelse(file, NA_character_, a$error %||% NA_character_),
               listing_short = isTRUE(a$short))
  }
}

test_that("repo_check: files refused for a registration do not make a listing of its project short", {
  run <- function(...) {
    local_mocked_bindings(online = \(...) TRUE, osf_info = osf_answers(...))
    module_run(test_paper(text = "Data and code: https://osf.io/bbbbb"), "repo_check",
               peek_zips = FALSE, references = FALSE)
  }
  reg <- list(type = "registrations", parent = "ccccc", short = TRUE)
  refused <- list(type = "error", error = "the OSF refused the request (HTTP 403); try again later")

  # every file of the project was listed
  mo <- run(bbbbb = reg, ccccc = list(type = "nodes", files = c("README.md", "data.csv", "analysis.R")))
  expect_equal(nrow(mo$table), 3)
  expect_equal(nrow(mo$partial_repos), 0)
  expect_false(grepl("refused", mo$summary_text))
  # the project could not be looked up either: named once, as not checked
  mo <- run(bbbbb = reg, ccccc = refused)
  expect_equal(nrow(mo$partial_repos), 0)
  expect_match(mo$summary_text, "We could not check 1 repository", fixed = TRUE)

  # still listed in part: what is listed under the project's address is what
  # was read of the registration
  reg$files <- c("README.md", "data.csv")
  for (project in list(refused, list(type = "nodes", files = "README.md"))) {
    mo <- run(bbbbb = reg, ccccc = project)
    expect_equal(mo$partial_repos$repo_url, "https://osf.io/ccccc")
    expect_equal(mo$partial_repos$files_listed, 2)
  }
  # and a closed project, whose files may be in the part that was refused
  reg$files <- NULL
  mo <- run(bbbbb = reg, ccccc = list(type = "private"))
  expect_equal(mo$partial_repos$repo_url, "https://osf.io/ccccc")
})

test_that("repo_check says that the OSF did not show a link the paper calls a preregistration", {
  # the report only said that no data or code file was reached through it
  run <- function(...) {
    local_mocked_bindings(online = \(...) TRUE, osf_info = osf_answers(...))
    module_run(test_paper(text = "The study was preregistered at https://osf.io/bbbbb."), "repo_check",
               peek_zips = FALSE, references = FALSE)
  }
  refused <- list(type = "error", error = "the OSF refused the request (HTTP 403); try again later")
  reg <- list(type = "registrations", parent = "ccccc")
  said <- "as a deposit of data and code: https://osf.io/bbbbb"
  # the link itself, the project it was made from, or some of its files
  mo <- run(bbbbb = refused)
  why <- paste0(" (could not be read: ", refused$error, ")")
  expect_match(mo$summary_text, paste0(said, why), fixed = TRUE)
  expect_match(module_report(mo), paste0("no data or code file was reached through it", why), fixed = TRUE)
  mo <- run(bbbbb = reg, ccccc = refused)
  why <- paste0(" (its source project https://osf.io/ccccc could not be read: ", refused$error, ")")
  expect_match(mo$summary_text, paste0(said, why), fixed = TRUE)
  why <- "could not be listed in full: the OSF refused part of it)"
  mo <- run(bbbbb = c(reg, short = TRUE), ccccc = list(type = "nodes", files = "plan.pdf"))
  expect_match(mo$summary_text, paste0(said, " (", why), fixed = TRUE)
  mo <- run(bbbbb = reg, ccccc = list(type = "nodes", short = TRUE))
  expect_match(mo$summary_text, paste0(said, " (its source project https://osf.io/ccccc ", why), fixed = TRUE)
  # nothing is added for a link the OSF answered for: one it does not have,
  # and one that was read
  mo <- run(bbbbb = list(type = "unfound", error = "not found on the OSF (HTTP 404)"))
  expect_match(mo$summary_text, paste0(said, "."), fixed = TRUE)
  mo <- run(bbbbb = reg, ccccc = list(type = "nodes", files = "plan.pdf"))
  expect_match(mo$summary_text, paste0(said, "."), fixed = TRUE)
  # the light stays as it was
  expect_equal(mo$traffic_light, "na")
})

test_that("repo_check does not call a project empty whose folders the OSF refused, nor say that READMEs were found when nothing was listed", {
  run <- function(...) {
    local_mocked_bindings(online = \(...) TRUE, osf_info = osf_answers(...))
    ids <- names(list(...))
    module_run(test_paper(text = paste("Data and code:", paste0("https://osf.io/", ids, collapse = " and "))),
               "repo_check", peek_zips = FALSE, references = FALSE)
  }
  refused <- list(type = "error", error = "the OSF refused the request (HTTP 403); try again later")
  read <- list(type = "nodes", files = c("README.md", "data.csv", "analysis.R"))
  found <- "README files were found in all repositories"

  # the project was looked up, but all its folders were refused
  mo <- run(ccccc = list(type = "nodes", short = TRUE))
  expect_match(mo$summary_text, "We listed only part of 1 OSF project", fixed = TRUE)
  expect_false(grepl("empty repositor", mo$summary_text))
  expect_match(mo$summary_text, "0 repositories without READMEs", fixed = TRUE)
  expect_false(grepl(found, module_report(mo), fixed = TRUE))
  expect_equal(mo$traffic_light, "yellow")
  # an empty project is still called empty
  mo <- run(ccccc = list(type = "nodes"))
  expect_match(mo$summary_text, "We found 1 empty repository", fixed = TRUE)
  expect_match(mo$summary_text, "1 repository without READMEs", fixed = TRUE)

  # no repository could be read
  for (project in list(refused, list(type = "private"))) {
    mo <- run(ccccc = project)
    expect_false(grepl(found, module_report(mo), fixed = TRUE))
  }
  # one was read, the other not
  mo <- run(ccccc = read, ddddd = refused)
  expect_match(module_report(mo), paste(found, "that could be listed."), fixed = TRUE)
  mo <- run(ccccc = read, ddddd = read)
  expect_match(module_report(mo), paste0(found, "."), fixed = TRUE)
})

test_that("an invalid OSF link is reported, and a nameless file does not stop the naming check (U122)", {
  # with only invalid OSF ids, filter(osf_type ...) found the osf_type()
  # function and dplyr's error text became the reason; beside valid links the
  # invalid one vanished
  llm_use(FALSE)
  mo <- suppressWarnings(suppressMessages(module_run(test_paper(url = "https://osf.io/ab"), "repo_check")))
  expect_equal(mo$gated_repos$repo_error, "not a valid OSF link")
  # check_file_naming(NA) stopped the module
  out <- check_file_naming(c(NA, "my file.csv"), c(NA, "my file.csv"))
  expect_equal(out$file_name, "my file.csv")
})

test_that("repo_check leaves out private files row by row, and keeps distinct files with repeated fields (U121, U123)", {
  # !isFALSE(public) tested the whole column; and duplicated(url) &
  # duplicated(path), tested separately, dropped one project's readme.txt
  # because another project had a file with the same (missing) URL and path
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE, ...) {
    data.frame(osf_url = osf_url, osf_type = c("nodes", "files", "files"),
               parent = NA_character_, kind = c(NA, "file", "file"),
               public = c(TRUE, TRUE, FALSE), name = c(NA, "readme.txt", "secret.csv"),
               path = c(NA, "/readme.txt", "/secret.csv"),
               download_url = NA_character_, size = c(NA, 10, 10),
               filetype = c(NA, "text", "data"), provider = c(NA, "osfstorage", "osfstorage"))
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  paper <- test_paper(text = "Data: https://osf.io/aaaaa and https://osf.io/bbbbb")
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_false("secret.csv" %in% mo$table$file_name)
  expect_equal(sum(mo$table$file_name == "readme.txt"), 2)
})

test_that("repo_check lists an OSF project with one file next to a registration (K-8)", {
  # the names of the lookup of registrations became row names: "row names
  # contain missing values", and every OSF link was reported as failed
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE, ...) {
    if (grepl("bbbbb", osf_url))
      return(data.frame(osf_url = osf_url, osf_type = "registrations", parent = "ccccc",
                        kind = NA_character_, public = TRUE, name = NA_character_,
                        path = NA_character_, download_url = NA_character_, size = NA_real_,
                        filetype = NA_character_, provider = NA_character_))
    f <- paste0("data_", sub("^.*/", "", osf_url), ".csv")
    data.frame(osf_url = osf_url, osf_type = c("nodes", "files"), parent = NA_character_,
               kind = c(NA, "file"), public = TRUE, name = c(NA, f),
               path = c(NA, paste0("/", f)), download_url = c(NA, paste0("https://osf.io/download/", f)),
               size = c(NA, 10), filetype = c(NA, "data"), provider = c(NA, "osfstorage"))
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  paper <- test_paper(text = c("Data: https://osf.io/aaaaa", "Preregistration: https://osf.io/bbbbb"))
  mo <- module_run(paper, "repo_check", peek_zips = FALSE, references = FALSE)
  expect_setequal(mo$table$file_name, c("data_aaaaa.csv", "data_ccccc.csv"))
  expect_false(any(grepl("row names", mo$gated_repos$repo_error)))

  # in a list of papers, the project a registration was made from belongs to
  # the paper that links the registration, not to the first paper with an OSF link
  a <- test_paper(text = "Data: https://osf.io/aaaaa")
  b <- test_paper(text = "Data: https://osf.io/bbbbb")
  a$paper_id <- "paperA"
  b$paper_id <- "paperB"
  mo <- module_run(paperlist(a, b), "repo_check", peek_zips = FALSE, references = FALSE)
  expect_equal(mo$table$paper_id[mo$table$repo_url == "https://osf.io/ccccc"], "paperB")
  expect_equal(mo$table$paper_id[mo$table$repo_url == "https://osf.io/aaaaa"], "paperA")
  expect_equal(mo$summary_table$files_n[match(c("paperA", "paperB"), mo$summary_table$paper_id)], c(1, 1))
})

test_that("repo_check counts the README files it checked, and gives every paper its own partly listed project (K-8)", {
  # the count was taken before useless files were left out: "1 README file"
  # for the copy macOS makes
  d <- withr::local_tempdir()
  dir.create(file.path(d, "__MACOSX"))
  writeLines("x,y\n1,2", file.path(d, "data.csv"))
  writeLines("junk", file.path(d, "__MACOSX", "._README.md"))
  mo <- module_run(test_paper(), "repo_check", local_path = d, local_only = TRUE)
  expect_match(mo$summary_text, "We found 0 README files", fixed = TRUE)
  expect_equal(mo$summary_table$files_readme, 0)

  # two papers link the same project, listed in part: one row for each paper,
  # with that paper's files (it was one row, with the files of both)
  osf_info_mock <- function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE, max_requests = Inf, ...) {
    d <- data.frame(osf_url = osf_url, osf_id = "abcde", osf_type = c("nodes", "files", "files"),
                    parent = NA_character_, kind = c(NA, "file", "file"), public = TRUE,
                    name = c("A study", "data.csv", "README.md"), path = c(NA, "/data.csv", "/README.md"),
                    download_url = c(NA, "https://osf.io/download/fghij", "https://osf.io/download/fghik"),
                    size = c(NA, 10, 5), filetype = c(NA, "data", "text"), provider = c(NA, "osfstorage", "osfstorage"))
    d$listing_cut <- TRUE
    d
  }
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_info_mock)
  a <- test_paper(text = "Data: https://osf.io/abcde")
  b <- test_paper(text = "Data: https://osf.io/abcde")
  a$paper_id <- "paperA"
  b$paper_id <- "paperB"
  mo <- module_run(paperlist(a, b), "repo_check", peek_zips = FALSE, references = FALSE)
  expect_setequal(mo$partial_repos$paper_id, c("paperA", "paperB"))
  expect_equal(mo$partial_repos$files_listed, c(2L, 2L))
})

test_that("a platform that fails keeps the reason a link already has (K-13)", {
  # the private share link was given the reason of the failure that came after
  # it: "Figshare seems to be offline"
  local_mocked_bindings(
    online = \(...) TRUE,
    figshare_info = function(figshare_url, ...) stop("Figshare seems to be offline"))
  paper <- test_paper(text = c("Data: https://figshare.com/s/0123456789abcdef0123",
                               "Code: https://figshare.com/articles/dataset/x/99999999"))
  mo <- module_run(paper, "repo_check", references = FALSE)
  why <- mo$gated_repos$repo_error[match(c("https://figshare.com/s/0123456789abcdef0123",
                                           "https://figshare.com/articles/dataset/x/99999999"),
                                         mo$gated_repos$repo_url)]
  expect_match(why[1], "private share link", fixed = TRUE)
  expect_equal(why[2], "Figshare seems to be offline")
})

test_that("the files of a platform's records are listed with the record's link, name, address and size (K-13)", {
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = function(zenodo_url, ...) {
      out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "1234567", title = "Data for the study",
                        resource_type = "dataset", doi = "10.5281/zenodo.1234567", license = "cc-by-4.0")
      out$files <- rep(list(lapply(c("data.csv", "prog.R", "notes"), \(f) list(
        key = f, size = 1000,
        links = list(self = paste0("https://zenodo.org/api/records/1234567/files/", f, "/content"))))), nrow(out))
      out
    })
  paper <- test_paper(text = "Data: https://doi.org/10.5281/zenodo.1234567")
  mo <- module_run(paper, "repo_check", peek_zips = FALSE, references = FALSE)
  expect_setequal(mo$table$file_name, c("data.csv", "prog.R", "notes"))
  expect_equal(unique(mo$table$repo_url), "https://doi.org/10.5281/zenodo.1234567")
  expect_equal(mo$table$file_url[mo$table$file_name == "prog.R"],
               "https://zenodo.org/api/records/1234567/files/prog.R/content")
  expect_equal(unique(mo$table$file_size), 1000)
})

test_that("repo_check's summary table has the same columns with and without repositories, and useless files have their paper (K-15)", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "__MACOSX"))
  writeLines("x,y\n1,2", file.path(d, "data.csv"))
  writeLines("junk", file.path(d, "__MACOSX", "._data.csv"))
  paper <- test_paper("No repos")
  with_repo <- module_run(paper, "repo_check", local_path = d, local_only = TRUE)
  without <- module_run(paper, "repo_check")
  # a paper without links had 9 columns, a paper with links 21
  expect_setequal(names(without$summary_table), names(with_repo$summary_table))
  # `useless_files` had no paper_id, although its documentation names it
  expect_equal(with_repo$useless_files$paper_id, paper$paper_id)
  expect_equal(with_repo$useless_files$file_path, "__MACOSX/._data.csv")
})

test_that(".repo_standard_files gives each platform's listing in one form (A2-15)", {
  # one record with two files in each platform's own listing; the second file
  # has no size, and no known extension
  listing <- list(
    zenodo = list(list(key = "data.csv", size = 10, links = list(self = "https://z/1")),
                  list(key = "notes")),
    dataverse = list(list(label = "data.csv", directoryLabel = "sub", dataFile = list(id = 1, filesize = 10)),
                     list(label = "notes", dataFile = list(id = 2), restricted = TRUE)),
    figshare = list(list(name = "data.csv", size = 10, download_url = "https://f/1"), list(name = "notes")),
    researchdata4tu = list(list(name = "data.csv", size = 10, download_url = "https://f/1"), list(name = "notes")),
    dryad = list(list(path = "data.csv", size = 10, `_links` = list(`stash:download` = list(href = "/api/v2/files/1/download"))),
                 list(path = "notes")),
    reshare = list(list(filename = "data.csv", filesize = 10, uri = "http://r/1"), list(filename = "notes")),
    mendeley = list(list(filename = "data.csv", content_details = list(size = 10, download_url = "https://m/1")),
                    list(filename = "notes")),
    dataone = list(list(key = "data.csv", size = 10, pid = "urn:uuid:1 a"), list(key = "notes", pid = NA_character_)),
    ldbase = data.frame(file_name = c("data.csv", "notes"), file_path = c("Study/data.csv", "notes"),
                        file_url = c("https://l/1", NA)),
    ckan = data.frame(file_name = c("data.csv", "notes"), file_path = c("data.csv", "notes"),
                      file_url = c("https://c/1", NA), file_size = c(10, NA)))
  url <- c(zenodo = "https://z/1", dataverse = "https://dataverse.harvard.edu/api/access/datafile/1",
           figshare = "https://f/1", researchdata4tu = "https://f/1",
           dryad = "https://datadryad.org/api/v2/files/1/download", reshare = "https://r/1",
           mendeley = "https://m/1",
           dataone = "https://knb.ecoinformatics.org/knb/d1/mn/v2/object/urn%3Auuid%3A1%20a",
           ldbase = "https://l/1", ckan = "https://c/1")
  for (service in names(listing)) {
    info <- data.frame(link = c("https://example.org/a", "https://example.org/b"),
                       dataverse_host = "dataverse.harvard.edu", dataone_host = "knb.ecoinformatics.org",
                       storage_size = c(123, NA))
    # the second record has no files
    info$files <- list(listing[[service]], NULL)
    got <- .repo_standard_files(info, "link", service)
    expect_equal(got$repo_url, rep("https://example.org/a", 2), label = service)
    expect_equal(got$file_name, c("data.csv", "notes"), label = service)
    expect_equal(got$file_url, c(url[[service]], if (service == "dataverse") "https://dataverse.harvard.edu/api/access/datafile/2" else NA),
                 label = service)
    expect_equal(got$file_size, c(if (service == "ldbase") NA_real_ else 10, NA), label = service)
    expect_equal(got$file_location, c(NA_character_, NA_character_), label = service)
    # a type from the extension; none for a name without one
    expect_equal(got$file_type, c("data", NA), label = service)
    path <- switch(service, dataverse = c("sub/data.csv", "notes"), ldbase = c("Study/data.csv", "notes"),
                   c("data.csv", "notes"))
    expect_equal(got$file_path, path, label = service)
    more <- switch(service, dataverse = "file_restricted", dryad = "repo_size", character(0))
    expect_equal(names(got), c("repo_url", "file_name", "file_path", "file_url", "file_location", "file_size",
                               more, "file_type"), label = service)
  }
  # Dryad's size of the whole dataset is on each of its files; Dataverse's
  # column for restricted files is there only when a file is restricted
  info <- data.frame(link = "https://example.org/a", storage_size = 123, dataverse_host = "dataverse.harvard.edu")
  info$files <- list(listing$dryad)
  expect_equal(.repo_standard_files(info, "link", "dryad")$repo_size, c(123, 123))
  info$files <- list(listing$dataverse)
  expect_equal(.repo_standard_files(info, "link", "dataverse")$file_restricted, c(FALSE, TRUE))
  info$files <- list(listing$dataverse[1])
  expect_false("file_restricted" %in% names(.repo_standard_files(info, "link", "dataverse")))
  # no rows, no column of files, no files at all, and a platform it does not know
  empty <- data.frame(repo_name = character(0))
  expect_identical(.repo_standard_files(info[0, ], "link", "zenodo"), empty)
  expect_identical(.repo_standard_files(info["link"], "link", "zenodo"), empty)
  info$files <- list(NULL)
  expect_equal(nrow(.repo_standard_files(info, "link", "zenodo")), 0)
  info$files <- list(listing$zenodo)
  expect_error(.repo_standard_files(info, "link", "elsewhere"), "no file listing is known")
})

test_that(".repo_file_type reads the type from the extension (A2-15)", {
  expect_equal(.repo_file_type(c("a.csv", "sub.dir/b.R", "c.CSV", "README", "sub.dir/README", "d.xyz9", NA)),
               c("data", "code", "data", NA, NA, NA, NA))
})

test_that(".repo_standard_files gives the same table without rows whether or not unread records have the column files (A2-16b)", {
  unread <- data.frame(link = c("https://example.org/a", "https://example.org/b"), error = "unfound")
  before <- .repo_standard_files(unread, "link", "figshare")
  unread$title <- NA_character_
  unread$files <- list(NULL, NULL)
  expect_identical(.repo_standard_files(unread, "link", "figshare"), before)
  expect_identical(before, data.frame(repo_name = character(0)))
  # a record that was read and has no files is not such a table
  unread$error <- c(NA, "unfound")
  expect_identical(names(.repo_standard_files(unread, "link", "figshare")), "file_type")
})

test_that("an archive or CRAN deposit beside the publisher's supplementary files is listed (E-11)", {
  # the paper's own GEO series and its own R package, with and without a
  # supplementary file the publisher hosts; no request leaves the computer
  doi_url <- "https://doi.org/10.1371/journal.pbio.0000001"
  geo_url <- "https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523"
  supp <- data.frame(paper_id = NA_character_, repo_url = doi_url, file_name = "S1_Data.csv",
                     file_path = "S1_Data.csv", file_url = paste0(doi_url, ".s001"), file_size = 1000,
                     label = "S1 Data", caption = "Raw counts", source = "address in the XML",
                     page_url = doi_url, holds = NA_character_)
  with_supp <- TRUE
  local_mocked_bindings(
    supplement_files = function(paper, lookup = TRUE, cache = FALSE) {
      if (!with_supp) return(supp[0, ])
      supp$paper_id <- paper_id(paper)
      supp
    },
    seq_archive_info = function(seq_url, ...) data.frame(
      seq_url = geo_url, accession = "GSE149523", repo_type = "geo", title = "Leaf fungal microbiome",
      creators = "Acer Vanwallendael; David Lowry", organisation = "Michigan State University",
      publication_date = "2021-05-10", description = "Sequencing of leaf samples",
      resource_type = "Dataset", related = NA_character_, error = NA_character_),
    seq_archive_size = function(info) data.frame(seq_url = geo_url, units = 12L, unit = "samples", bytes = 5e6),
    cran_info = function(cran_url, ...) data.frame(
      cran_url = .cran_url("leafmicro"), package = "leafmicro", title = "Leaf Microbiome Tools",
      creators = "Acer Vanwallendael; David Lowry", version = "1.0.0", publication_date = "2021-05-10",
      error = NA_character_),
    data_group_llm = function(...) NULL)
  local_mocked_bindings(req_perform = function(req, ...) httr2::response(status_code = 503),
                        .package = "httr2")
  make_paper <- function(text) {
    p <- test_paper(text = text)
    p$info$doi <- "10.1371/journal.pbio.0000001"
    p$info$title <- "Host genotype controls ecological change in the leaf fungal microbiome"
    p$author <- data.frame(paper_id = paper_id(p), author_id = 1:2,
                           family = c("Vanwallendael", "Lowry"), given = c("Acer", "David"))
    p
  }
  run <- function(p) module_run(p, "repo_check", references = FALSE, peek_zips = FALSE)
  report_of <- function(mo) paste(unlist(mo$report), collapse = " ")

  geo <- make_paper("Data availability. Our sequencing data have been deposited in GEO under accession GSE149523.")
  for (with_supp in c(TRUE, FALSE)) {
    mo <- run(geo)
    expect_equal(mo$summary_table$archive_own_n, 1L)
    expect_equal(mo$summary_table$supplement_n, as.integer(with_supp))
    expect_equal(mo$summary_table$repo_n, 0)
    expect_equal(mo$archive_deposits$accession, "GSE149523")
    expect_match(report_of(mo), "Sequence and expression archives", fixed = TRUE)
    expect_no_match(report_of(mo), "We found no links to repositories", fixed = TRUE)
    expect_match(paste(mo$summary_text, collapse = " "), "GEO: GSE149523", fixed = TRUE)
    if (with_supp) {
      expect_match(report_of(mo), "Supplementary files hosted by the publisher", fixed = TRUE)
      expect_equal(mo$supplement_files$file_name, "S1_Data.csv")
      expect_true("S1_Data.csv" %in% mo$table$file_name)
    }
  }

  with_supp <- TRUE
  cran <- make_paper("We developed the R package leafmicro, available at https://CRAN.R-project.org/package=leafmicro.")
  mo <- run(cran)
  expect_equal(mo$summary_table$cran_own_n, 1L)
  expect_equal(mo$summary_table$supplement_n, 1L)
  expect_match(report_of(mo), "R packages on CRAN", fixed = TRUE)
})

test_that("repo_check does not check a preregistration as the paper's deposit (#747)", {
  reg_mock <- function(file, type) function(osf_url, recursive = TRUE, pb = NULL, cache = FALSE,
                                            max_requests = Inf, ...) {
    data.frame(osf_url = osf_url, osf_id = c("abcde", "f1"), osf_type = c("registrations", "files"),
               parent = NA_character_, kind = c(NA, "file"), public = TRUE,
               name = c("Hypotheses of the study", file), path = c(NA, paste0("/", file)),
               download_url = c(NA, "https://osf.io/download/f1"), size = c(NA, 10),
               filetype = c(NA, type), provider = c(NA, "osfstorage"),
               template = c("OSF Preregistration", NA))
  }
  paper <- test_paper(text = "The hypotheses were preregistered: https://osf.io/abcde.")
  local_mocked_bindings(online = \(...) TRUE, osf_info = reg_mock("prereg.pdf", "text"))
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_equal(mo$ownership$ownership, "preregistration")
  expect_equal(mo$ownership$osf_template, "OSF Preregistration")
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$repo_own, 0L)
  expect_match(mo$summary_text, "We did not check 1 linked preregistration or protocol", fixed = TRUE)
  rep <- paste(unlist(mo$report), collapse = "\n")
  expect_match(rep, "Preregistrations and protocols", fixed = TRUE)
  expect_match(rep, "a preregistration or protocol, not a deposit", fixed = TRUE)
  expect_false(grepl("Deposits we did not check", rep, fixed = TRUE))

  # a data file reached through it: the paper's deposit, checked as before
  local_mocked_bindings(osf_info = reg_mock("data.csv", "data"))
  mo <- module_run(paper, "repo_check", peek_zips = FALSE)
  expect_equal(mo$ownership$ownership, "own_this")
  expect_equal(mo$table$file_name, "data.csv")
  expect_false(grepl("Preregistrations and protocols", paste(unlist(mo$report), collapse = "\n"), fixed = TRUE))
})

test_that("a repository registered at re3data is listed but not read, and leaves the light as it is (#755, #660)", {
  local_registry()
  local_mocked_bindings(data_group_llm = function(...) NULL)
  local_mocked_bindings(req_perform = function(req, ...) httr2::response(status_code = 503),
                        .package = "httr2")
  run <- function(p) module_run(p, "repo_check", references = FALSE, peek_zips = FALSE)
  report_of <- function(mo) paste(unlist(mo$report), collapse = " ")
  # named only
  mo <- run(test_paper("Atomic coordinates have been deposited in the Protein Data Bank under accession 6JNX."))
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$repo_n, 0)
  expect_match(report_of(mo), "Repositories we recognise but cannot read", fixed = TRUE)
  expect_match(report_of(mo), "RCSB Protein Data Bank", fixed = TRUE)
  expect_match(report_of(mo), "named in the text", fixed = TRUE)
  expect_no_match(report_of(mo), "We found no links to repositories", fixed = TRUE)
  expect_match(paste(mo$summary_text, collapse = " "), "RCSB Protein Data Bank", fixed = TRUE)
  expect_equal(nrow(mo$table), 0)
  # linked, with controlled access
  mo <- run(test_paper("The data are held by the UK Data Service at https://ukdataservice.ac.uk/study/8000.",
                       url = "https://ukdataservice.ac.uk/study/8000"))
  expect_equal(mo$traffic_light, "na")
  expect_match(report_of(mo), "controlled access", fixed = TRUE)
  expect_match(report_of(mo), "how readers apply", fixed = TRUE)
  expect_match(report_of(mo), "ukdataservice.ac.uk/study/8000", fixed = TRUE)
  # a paper without any such repository is as before
  mo <- run(test_paper("No data were shared."))
  expect_match(report_of(mo), "We found no links to repositories", fixed = TRUE)
  expect_match(report_of(mo), "registered at re3data.org", fixed = TRUE)
})

test_that("repo_check does not call a preprint a repository that it could not check", {
  no_answer <- list(type = "error", error = "the OSF API did not answer (HTTP 503)")
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_answers(
    k5qe8_v1 = no_answer, tfybu = no_answer, bbbbb = no_answer))
  run <- function(...) module_run(test_paper(c(...)), "repo_check", peek_zips = FALSE, references = FALSE)
  preprint <- "A preprint is at https://osf.io/preprints/psyarxiv/k5qe8_v1."
  mo <- run(preprint, "Another is at https://doi.org/10.31234/osf.io/tfybu.", "Also: https://osf.io/tfybu.",
            "Data: https://osf.io/bbbbb.")
  expect_equal(mo$gated_repos$repo_url, "https://osf.io/bbbbb")
  expect_equal(mo$summary_table$repo_n, 1)
  own <- stats::setNames(mo$ownership$ownership, mo$ownership$repo_url)
  expect_equal(own[["https://osf.io/preprints/psyarxiv/k5qe8_v1"]], "not_data")
  # (known by its DOI in another sentence)
  expect_equal(own[["https://osf.io/tfybu"]], "not_data")
  # alone: no repository
  mo <- run(preprint)
  expect_equal(mo$summary_table$repo_n, 0)
  expect_equal(mo$ownership$ownership, "not_data")
  expect_equal(mo$traffic_light, "na")
})

test_that("repo_check names an empty repository also beside one with files", {
  local_mocked_bindings(online = \(...) TRUE, osf_info = osf_answers(
    aaaaa = list(type = "nodes", files = c("README.md", "data.csv")), bbbbb = list(type = "nodes")))
  mo <- module_run(test_paper(c("Data: https://osf.io/aaaaa", "Our code is at https://osf.io/bbbbb")), "repo_check",
                   peek_zips = FALSE, references = FALSE)
  expect_equal(mo$summary_table$repo_n, 2)
  expect_match(mo$summary_text, "We found 1 empty repository.", fixed = TRUE)
  expect_equal(mo$traffic_light, "yellow")
})

test_that("two papers of a list that link one deposit in two forms both keep its files", {
  local_mocked_bindings(online = \(...) TRUE, osf_info = function(osf_url, ...) {
    # one project: the same files, whatever the form of its address
    x <- osf_answers(aaaaa = list(type = "nodes", files = c("README.md", "data.csv")))(osf_url, ...)
    x$download_url <- ifelse(x$osf_type %in% "files", paste0("https://osf.io/download/", x$name), NA)
    x
  })
  a <- test_paper("Our data: https://osf.io/aaaaa"); a$paper_id <- a$info$paper_id <- "a"
  b <- test_paper("Our data: https://doi.org/10.17605/OSF.IO/AAAAA"); b$paper_id <- b$info$paper_id <- "b"
  mo <- module_run(paperlist(a, b), "repo_check", peek_zips = FALSE, references = FALSE)
  st <- mo$summary_table
  expect_equal(st$repo_n[match(c("a", "b"), st$paper_id)], c(1, 1))
  expect_equal(st$files_n[match(c("a", "b"), st$paper_id)], c(2, 2))
  # one paper that links both forms has the files once
  both <- test_paper(c("Our data: https://osf.io/aaaaa", "Our data: https://osf.io/aaaaa/files/osfstorage"))
  mo <- module_run(both, "repo_check", peek_zips = FALSE, references = FALSE)
  expect_equal(mo$summary_table$files_n, 2)
})

test_that("a preregistration without files is reported beside the publisher's supplementary files", {
  doi_url <- "https://doi.org/10.1371/journal.pbio.0000001"
  local_mocked_bindings(
    online = \(...) TRUE,
    osf_info = osf_answers(bbbbb = list(type = "nodes")),
    supplement_files = function(paper, lookup = TRUE, cache = FALSE) data.frame(
      paper_id = paper_id(paper), repo_url = doi_url, file_name = "S1_Data.csv", file_path = "S1_Data.csv",
      file_url = paste0(doi_url, ".s001"), file_size = 1000, label = "S1 Data", caption = "Raw counts",
      source = "address in the XML", page_url = doi_url, holds = NA_character_),
    data_group_llm = function(...) NULL)
  mo <- module_run(test_paper("The hypotheses were preregistered: https://osf.io/bbbbb."), "repo_check",
                   peek_zips = FALSE, references = FALSE)
  expect_equal(mo$ownership$ownership, "preregistration")
  report <- paste(unlist(mo$report), collapse = " ")
  expect_no_match(report, "We found no links to repositories", fixed = TRUE)
  expect_match(report, "Preregistrations and protocols", fixed = TRUE)
  expect_equal(mo$summary_table$supplement_n, 1L)
})

test_that("symbolic links in a deposit of other people are not reported", {
  local_mocked_bindings(
    online = \(...) TRUE,
    github_tree_files = function(repo) list(
      gated = FALSE, reason = NA_character_, default_branch = "main", license = NA_character_,
      files = data.frame(repo = "a/b", clean_repo = "a/b", name = "tool.R", path = "tool.R",
                         download_url = "https://raw.githubusercontent.com/a/b/main/tool.R", size = 10, type = "code"),
      info = list(full_name = "a/b", stars = "5000"),
      links = data.frame(path = "data.csv", target = "../big/data.csv", broken = TRUE)))
  mo <- module_run(test_paper("We used the toolbox at https://github.com/a/b."), "repo_check", references = FALSE)
  expect_equal(mo$ownership$ownership, "others_code")
  expect_equal(NROW(mo$symlinks), 0)
  expect_false(any(grepl("symbolic link", c(mo$report, mo$summary_text), fixed = TRUE)))
})
