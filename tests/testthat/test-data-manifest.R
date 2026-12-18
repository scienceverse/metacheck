# Tests for the data_check file manifest: provenance metadata and the
# intentional / unintentional split of files that were not downloaded.

test_that("manifest separates intentional and unintentional non-downloads", {
  withr::local_options(metacheck.llm.use = FALSE)

  real <- withr::local_tempfile(fileext = ".csv")
  writeLines("a,b\n1,2", real)

  files <- data.frame(
    repo_url  = "https://osf.io/xxxxx",
    file_name = c("gotit.csv", "big.rdata", "stim.mp4",
                  "lost.csv", "nourl.csv", "notes.pdf"),
    file_path = c("gotit.csv", "big.rdata", "stim.mp4",
                  "lost.csv", "nourl.csv", "notes.pdf"),
    file_url  = c(rep("https://osf.io/download/x/", 4), NA, "https://osf.io/download/y/"),
    file_size = c(100, 5e8, 1e6, 100, 100, 100),
    data_type = c("data", "data", "materials", "data", "data", "documentation"),
    data_format = "tabular",
    file_location = c(real, NA, NA, NA, NA, NA),
    stringsAsFactors = FALSE
  )
  want <- c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE)   # download = "data" semantics
  oversize <- data.frame(repo_url = files$repo_url[2], file_name = "big.rdata",
                         file_size = 5e8)
  failed <- data.frame(repo_url = files$repo_url[4], file_name = "lost.csv",
                       error = "HTTP 429 Too Many Requests.\ndetails")

  path <- withr::local_tempfile(fileext = ".json")
  metacheck:::.data_check_write_manifest(
    path, files, want, gated = NULL, paper_id = "p1", download = "data",
    max_file_size = 100, max_download_size = 500, skip_types = "materials",
    oversize = oversize, failed = failed, model = "test-model")

  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)

  # Split summary: exactly the failed download and the URL-less file are
  # unintentional (the re-run signal); cap/type/mode skips are intentional.
  expect_equal(m$not_downloaded$unintentional_n, 2)
  expect_equal(m$not_downloaded$intentional_n, 3)
  expect_true(m$not_downloaded$rerun_recommended)
  un_names <- vapply(m$not_downloaded$unintentional_files,
                     function(f) f$file_name, character(1))
  expect_setequal(un_names, c("lost.csv", "nourl.csv"))

  # Per-file status and classification.
  by_name <- stats::setNames(m$files, vapply(m$files, `[[`, "", "file_name"))
  expect_equal(by_name$gotit.csv$status, "downloaded")
  expect_null(by_name$gotit.csv$skip_reason)
  expect_equal(by_name$big.rdata$status, "skipped")
  expect_true(by_name$big.rdata$skip_intentional)
  expect_match(by_name$big.rdata$skip_reason, "max_file_size")
  expect_equal(by_name$stim.mp4$status, "skipped")
  expect_match(by_name$stim.mp4$skip_reason, "excluded type 'materials'")
  expect_equal(by_name$lost.csv$status, "failed")
  expect_false(by_name$lost.csv$skip_intentional)
  expect_match(by_name$lost.csv$skip_reason, "429")
  expect_false(grepl("details", by_name$lost.csv$skip_reason))  # first line only
  expect_equal(by_name$nourl.csv$status, "failed")
  expect_equal(by_name$notes.pdf$status, "skipped")
  expect_match(by_name$notes.pdf$skip_reason, "download = \"all\"", fixed = TRUE)
})

test_that("manifest gives the real reason for a file inside an archive", {
  withr::local_options(metacheck.llm.use = FALSE)

  arc <- "https://osf.io/download/arc/"
  files <- data.frame(
    repo_url = "https://osf.io/xxxxx",
    file_name = c("big.csv", "packed.csv", "unsized.csv", "inner.csv", "nourl.csv"),
    file_path = c("a.zip/big.csv", "a.zip/packed.csv", "a.zip/unsized.csv", "a.zip/inner.csv", "nourl.csv"),
    file_url = NA_character_,
    file_size = c(5e8, 100, NA, 100, 100),
    data_type = "data", data_format = "tabular",
    file_location = NA_character_,
    archive_url = c(arc, arc, arc, arc, NA)
  )
  oversize <- data.frame(repo_url = files$repo_url[1], file_name = "big.csv", file_size = 5e8)
  failed <- data.frame(repo_url = files$repo_url[1], file_name = c("packed.csv", "unsized.csv"),
                       error = c("unsupported compression method (9)", "no size for this file"))

  path <- withr::local_tempfile(fileext = ".json")
  metacheck:::.data_check_write_manifest(
    path, files, rep(TRUE, 5), gated = NULL, paper_id = "p1", download = "data",
    max_file_size = 100, max_download_size = 500, skip_types = "materials",
    oversize = oversize, failed = failed, model = "test-model")
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  by_name <- stats::setNames(m$files, vapply(m$files, `[[`, "", "file_name"))

  expect_equal(by_name$big.csv$status, "skipped")
  expect_match(by_name$big.csv$skip_reason, "max_file_size")
  expect_equal(by_name$packed.csv$status, "failed")
  expect_match(by_name$packed.csv$skip_reason, "unsupported compression method (9)", fixed = TRUE)
  expect_match(by_name$unsized.csv$skip_reason, "no size", fixed = TRUE)
  # nothing recorded for it: not blamed on a URL it could never have
  expect_equal(by_name$inner.csv$skip_reason, "download failed")
  # outside an archive, a missing URL is still the reason
  expect_equal(by_name$nourl.csv$skip_reason, "no download URL in the listing")
})

test_that("manifest reports a restricted file as skipped, not failed", {
  withr::local_options(metacheck.llm.use = FALSE)

  files <- data.frame(
    repo_url = "https://dataverse.nl/x", file_name = c("closed.csv", "open.csv"),
    file_path = c("closed.csv", "open.csv"),
    file_url = c("https://dataverse.nl/api/access/datafile/1", "https://dataverse.nl/api/access/datafile/2"),
    file_size = 100, data_type = "data", data_format = "tabular",
    file_location = NA_character_, file_restricted = c(TRUE, FALSE)
  )
  path <- withr::local_tempfile(fileext = ".json")
  metacheck:::.data_check_write_manifest(
    path, files, c(TRUE, TRUE), gated = NULL, paper_id = "p1", download = "data",
    max_file_size = 100, max_download_size = 500, skip_types = "materials",
    oversize = NULL, failed = NULL, model = "test-model")
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  by_name <- stats::setNames(m$files, vapply(m$files, `[[`, "", "file_name"))

  expect_equal(by_name$closed.csv$status, "skipped")
  expect_equal(by_name$closed.csv$skip_reason, "access restricted by the depositor")
  expect_true(by_name$closed.csv$skip_intentional)
  expect_equal(by_name$open.csv$status, "failed")
})

test_that("manifest records reproducibility provenance", {
  withr::local_options(metacheck.llm.use = FALSE)
  files <- data.frame(
    repo_url = "https://osf.io/xxxxx", file_name = "a.csv", file_path = "a.csv",
    file_url = "https://osf.io/download/x/", file_size = 10,
    data_type = "data", data_format = "tabular",
    file_location = NA_character_, stringsAsFactors = FALSE
  )
  path <- withr::local_tempfile(fileext = ".json")
  metacheck:::.data_check_write_manifest(
    path, files, want = TRUE, gated = NULL, paper_id = "p1", download = "none",
    max_file_size = 100, max_download_size = 500, skip_types = "materials")

  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_equal(m$provenance$software$name, "metacheck")
  expect_true(nzchar(m$provenance$software$version))
  expect_match(m$provenance$r_version, "^R version")
  expect_equal(m$provenance$prod_date, m$generated)
  expect_false(m$provenance$llm$used)
  expect_equal(unlist(m$skip_types), "materials")
  # The DDI-Codebook mapping ships inside the manifest (self-describing).
  expect_match(m$provenance$ddi_mapping[["files[].status"]], "ProcStat")
  # download = "none" is an intentional skip, so no re-run is recommended.
  expect_equal(m$not_downloaded$unintentional_n, 0)
  expect_false(m$not_downloaded$rerun_recommended)
})

test_that("manifest records the LLM model when LLM assistance is on", {
  withr::local_options(metacheck.llm.use = TRUE)
  files <- data.frame(
    repo_url = "https://osf.io/xxxxx", file_name = "a.csv", file_path = "a.csv",
    file_url = "https://osf.io/download/x/", file_size = 10,
    data_type = "data", data_format = "tabular",
    file_location = NA_character_, stringsAsFactors = FALSE
  )
  path <- withr::local_tempfile(fileext = ".json")
  metacheck:::.data_check_write_manifest(
    path, files, want = FALSE, gated = NULL, paper_id = "p1", download = "none",
    max_file_size = 100, max_download_size = 500, model = "groq/test-model")
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  # data_check's LLM classifications are blocked (.data_llm_classify(), #893),
  # so no model is recorded, also with LLM assistance on
  expect_false(m$provenance$llm$used)

  # with the classifications running again, the model is recorded
  local_mocked_bindings(.data_llm_classify = function() TRUE)
  metacheck:::.data_check_write_manifest(
    path, files, want = FALSE, gated = NULL, paper_id = "p1", download = "none",
    max_file_size = 100, max_download_size = 500, model = "groq/test-model")
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_true(m$provenance$llm$used)
  expect_equal(m$provenance$llm$model, "groq/test-model")
})

test_that("manifest_merge creates, overlays, and preserves sections", {
  path <- withr::local_tempfile(fileext = ".json")

  # No file yet -> creates one holding just the patch.
  manifest_merge(path, list(code = list(packages = list("dplyr", "tidyr"))))
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_equal(unlist(m$code$packages), c("dplyr", "tidyr"))

  # A second writer patching a different key must not drop the first's section.
  manifest_merge(path, list(files = list(list(file_name = "a.csv"))))
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_equal(unlist(m$code$packages), c("dplyr", "tidyr"))   # preserved
  expect_equal(m$files[[1]]$file_name, "a.csv")                # added

  # Re-patching a key replaces that key wholesale, others untouched.
  manifest_merge(path, list(code = list(packages = list("readr"))))
  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_equal(unlist(m$code$packages), "readr")
  expect_equal(m$files[[1]]$file_name, "a.csv")
})

test_that("data_check manifest write preserves a code section", {
  # A code_check-style `code` section written first must survive a later
  # data_check manifest write (section ownership, not overwrite).
  withr::local_options(metacheck.llm.use = FALSE)
  path <- withr::local_tempfile(fileext = ".json")
  manifest_merge(path, list(code = list(packages = list("dplyr"))))

  files <- data.frame(
    repo_url = "https://osf.io/xxxxx", file_name = "a.csv", file_path = "a.csv",
    file_url = "https://osf.io/download/x/", file_size = 10,
    data_type = "data", data_format = "tabular",
    file_location = NA_character_, stringsAsFactors = FALSE
  )
  metacheck:::.data_check_write_manifest(
    path, files, want = TRUE, gated = NULL, paper_id = "p1", download = "none",
    max_file_size = 100, max_download_size = 500)

  m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_equal(unlist(m$code$packages), "dplyr")   # code section survived
  expect_equal(m$provenance$software$name, "metacheck")  # data_check section present
})

test_that("manifest is split one file per paper for a paperlist batch", {
  # Regression test for a real production bug (confirmed live 2026-09-07,
  # during the Cooper corpus rerun): data_check()/code_check() are each
  # called ONCE per module_run(), so for a paperlist batch `files` holds
  # every paper's rows together. The manifest path used to be derived from
  # only the FIRST paper's id, so an entire batch's files silently collapsed
  # into one manifest mislabeled under paper 1 -- live, a single manifest
  # ended up holding 46+ distinct repo_urls from dozens of different papers.
  # Grouping by files$paper_id (repo_check attaches this to every row) fixes
  # it: one manifest per paper, each holding only its own files.
  withr::local_options(metacheck.llm.use = FALSE)
  mdir <- withr::local_tempdir()

  # paperA's file is downloaded successfully (a real on-disk file); paperB's
  # is not, and is the one reported in `failed` below. Giving paperA a real
  # `file_location` is what actually makes `rerun_recommended` FALSE for it
  # meaningful -- left as NA, it would fall through .data_check_write_manifest's
  # generic "wanted, has a URL, not downloaded, no recorded reason" branch,
  # which is unintentional (a re-run signal) by design, not a bug this test
  # is about.
  real_a <- withr::local_tempfile(fileext = ".csv")
  writeLines("a,b\n1,2", real_a)

  files <- data.frame(
    paper_id  = c("paperA", "paperB"),
    repo_url  = c("https://osf.io/aaaaa", "https://osf.io/bbbbb"),
    file_name = c("dataA.csv", "dataB.csv"),
    file_path = c("dataA.csv", "dataB.csv"),
    file_url  = c("https://osf.io/download/aaaaa/", "https://osf.io/download/bbbbb/"),
    file_size = c(100, 100),
    data_type = c("data", "data"), data_format = c("tabular", "tabular"),
    file_location = c(real_a, NA_character_),
    stringsAsFactors = FALSE
  )
  failed <- data.frame(repo_url = "https://osf.io/bbbbb", file_name = "dataB.csv",
                       file_url = "https://osf.io/download/bbbbb/", paper_id = "paperB",
                       error = "download failed (nothing was written)",
                       stringsAsFactors = FALSE)

  paths <- metacheck:::.data_check_write_manifest(
    mdir, files, want = c(TRUE, TRUE), gated = NULL,
    paper_id = c("paperA", "paperB"), download = "data",
    max_file_size = 100, max_download_size = 500, failed = failed)

  expect_length(paths, 2)
  written <- list.files(mdir, pattern = "\\.manifest\\.json$")
  expect_setequal(written, c("paperA.manifest.json", "paperB.manifest.json"))

  mA <- jsonlite::fromJSON(file.path(mdir, "paperA.manifest.json"), simplifyVector = FALSE)
  mB <- jsonlite::fromJSON(file.path(mdir, "paperB.manifest.json"), simplifyVector = FALSE)

  # Each paper's own file only -- no cross-contamination.
  expect_equal(mA$paper_id, "paperA")
  expect_equal(mA$n_files, 1)
  expect_equal(mA$files[[1]]$file_name, "dataA.csv")

  expect_equal(mB$paper_id, "paperB")
  expect_equal(mB$n_files, 1)
  expect_equal(mB$files[[1]]$file_name, "dataB.csv")
  expect_equal(mB$files[[1]]$status, "failed")
  expect_true(mB$not_downloaded$rerun_recommended)
  expect_false(mA$not_downloaded$rerun_recommended)
})

test_that("manifest_merge keeps small numbers and nulls (U62)", {
  # digits = 4 wrote 0.000012345 as 0; a null became {} on the next merge
  f <- withr::local_tempfile(fileext = ".json")
  manifest_merge(f, list(a = 0.000012345, c = list(x = NULL)))
  manifest_merge(f, list(d = 1))
  m <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  expect_equal(m$a, 0.000012345)
  expect_true("x" %in% names(m$c))
  expect_null(m$c$x)
  expect_false(grepl("{}", paste(readLines(f), collapse = ""), fixed = TRUE))
})
