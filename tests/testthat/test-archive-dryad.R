test_that("dryad_links recognises every alternate Dryad DOI prefix", {
  # Regression test: repo_check missed real Dryad deposits cited under a
  # prefix other than the usual 10.5061/dryad.* form. The full prefix list
  # (see .dryad_doi_prefixes()'s own header comment) was found by
  # exhaustively random-sampling DataCite's DOI index for Dryad's client id
  # until no new prefix appeared across 40 consecutive batches, then each
  # one individually confirmed live via doi.org's own handle API to resolve
  # to a real datadryad.org dataset page.
  expect_true(is.function(metacheck::dryad_links))

  alt_prefixes <- setdiff(metacheck:::.dryad_doi_prefixes(), "10.5061")
  urls <- c(
    "https://doi.org/10.5061/dryad.j1fd7",
    paste0("https://doi.org/", alt_prefixes, "/ABC123"),
    "https://doi.org/10.9999/unrelated123"
  )
  paper <- test_paper(url = urls)

  links <- dryad_links(paper)

  expect_equal(nrow(links), length(alt_prefixes) + 1)
  expect_true(all(paste0(c("10.5061", alt_prefixes), "/") %in%
                    paste0(sub("[^/]+$", "", tolower(unname(links$dryad_doi))))))
})

test_that(".dryad_doi extracts the DOI from every recognised prefix", {
  expect_true(is.function(metacheck:::.dryad_doi))

  expect_equal(
    metacheck:::.dryad_doi("https://doi.org/10.5061/dryad.j1fd7"),
    "10.5061/dryad.j1fd7"
  )
  expect_equal(
    metacheck:::.dryad_doi("https://doi.org/10.25338/B8N33J"),
    "10.25338/b8n33j"
  )
  expect_equal(
    metacheck:::.dryad_doi("https://doi.org/10.5068/D14671"),
    "10.5068/d14671"
  )
  expect_equal(
    metacheck:::.dryad_doi("https://doi.org/10.6075/j0w37ttw"),
    "10.6075/j0w37ttw"
  )
  expect_equal(
    metacheck:::.dryad_doi("https://doi.org/10.7941/d18907"),
    "10.7941/d18907"
  )
  # An unrelated DOI under a different registrant prefix must not match --
  # the alternate-prefix list is an explicit, verified allowlist, not a
  # wildcard, precisely to avoid this.
  expect_true(is.na(metacheck:::.dryad_doi("https://doi.org/10.9999/unrelated123")))
})

test_that("dryad_info() does not crash on dryad_links()'s own output for an unfound DOI", {
  # Regression test: dryad_info(dryad_links(paper)) -- the documented,
  # normal usage -- crashed with "Join columns in `x` must be present in
  # the data" whenever the dataset wasn't found. dryad_links()'s output
  # already carries a dryad_doi column; dryad_info() independently
  # recomputed its own `ids$dryad_doi` and left-joined it onto the table
  # without dropping the caller's existing column first, producing
  # dryad_doi.x/.y suffixes that broke the SECOND join further down
  # (by = "dryad_doi") -- confirmed live 2026-09-19, and the same shape
  # in 6 other archive-*.R files (see their own test files / commit).
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(...) list(httr2::response(404)))
  paper <- test_paper(url = "https://doi.org/10.5061/dryad.notarealdataset999")
  links <- dryad_links(paper)
  expect_warning(
    expect_no_error(info <- dryad_info(links)),
    "could not be found on Dryad"
  )
  expect_equal(info$error, "unfound")
})

test_that(".dryad_download_one_file reports a 401 distinctly from other failures (issue #456.6)", {
  # Dryad's file-byte endpoints 401 without an API key, even for a fully
  # public dataset. Before this fix, dryad_file_download() (the standalone
  # export) left no record of WHY a file failed, so this looked identical to
  # any other download problem once the file stayed un-downloaded. The main
  # pipeline path (download_repo_files(), tested in test-repo-download.R) was
  # already fixed for this; this covers the same mechanism in the
  # less-used standalone export.
  target <- withr::local_tempfile()
  withr::local_envvar(DRYAD_PAT = "", DRYAD_CLIENT_ID = "", DRYAD_CLIENT_SECRET = "")

  httr2::local_mocked_responses(list(
    httr2::response(status_code = 401, url = "https://datadryad.org/api/v2/files/1/download")
  ))
  got <- metacheck:::.dryad_download_one_file(
    "https://datadryad.org/api/v2/files/1/download", target)
  expect_false(got$ok)
  expect_match(got$error, "^HTTP 401")
  expect_match(got$error, "Dryad requires an API key")
  expect_false(file.exists(target))

  # A real public-host 401 (not Dryad) must NOT get the Dryad-specific hint.
  httr2::local_mocked_responses(list(
    httr2::response(status_code = 401, url = "https://example.com/file/1")
  ))
  got_other <- metacheck:::.dryad_download_one_file("https://example.com/file/1", target)
  expect_false(got_other$ok)
  expect_equal(got_other$error, "HTTP 401")

  # A genuine success writes the bytes and reports no error.
  httr2::local_mocked_responses(list(
    httr2::response(status_code = 200, body = charToRaw("file contents"),
                    url = "https://datadryad.org/api/v2/files/1/download")
  ))
  got_ok <- metacheck:::.dryad_download_one_file(
    "https://datadryad.org/api/v2/files/1/download", target)
  expect_true(got_ok$ok)
  expect_true(file.exists(target))
  expect_equal(rawToChar(readBin(target, "raw", n = file.size(target))), "file contents")
})


# The test bodies below are wrapped in local(): helper.R's test_that()
# wrapper evaluates a test's code in the test FILE's environment, so a
# withr/testthat local_*() call made directly in it would stay in force
# until the end of the file instead of the end of the test.

# Clear every Dryad credential for one test, so .dryad_headers() adds no
# OAuth step (which would send its own token request past the mocks) and
# the once-per-session "no Dryad API key" message stays quiet.
local_no_dryad_key <- function(env = parent.frame()) {
  withr::local_envvar(DRYAD_PAT = "", DRYAD_CLIENT_ID = "", DRYAD_CLIENT_SECRET = "",
                      .local_envir = env)
  withr::local_options(list(metacheck.dryad.pat = NULL,
                            metacheck.dryad.client_id = NULL,
                            metacheck.dryad.client_secret = NULL,
                            metacheck.dryad_pat.notified = TRUE),
                       .local_envir = env)
}

test_that(".dryad_list_files follows _links.next to the last page", local({
  # Recorded 2026-10-13 from doi:10.5061/dryad.9ghx3ffgc (22 files), read at
  # per_page = 10 so the 22 files arrive over three pages; the fixtures are
  # trimmed to the fields metacheck reads. Before this fix only the first
  # page (Dryad's default 20 files) was ever read.
  local_no_dryad_key()
  files <- metacheck:::.dryad_list_files("/api/v2/versions/104509/files",
                                         dryad_doi = "10.5061/dryad.9ghx3ffgc",
                                         per_page = 10)
  expect_length(files, 22)
  expect_equal(attr(files, "dryad_total"), 22)
  expect_null(attr(files, "dryad_incomplete"))
  paths <- vapply(files, \(f) f$path, character(1))
  expect_equal(length(unique(paths)), 22)
}), "mock")

test_that(".dryad_info lists more than 20 files and reports storageSize", local({
  local_no_dryad_key()
  info <- metacheck:::.dryad_info("10.5061/dryad.9ghx3ffgc")
  expect_length(info$files[[1]], 22)
  expect_equal(info$storage_size, 756438)
  expect_equal(info$files_total, 22)
  expect_false(info$files_incomplete)
  # storageSize equals the sum of the listed sizes for this dataset
  expect_equal(sum(vapply(info$files[[1]], \(f) as.numeric(f$size), numeric(1))),
               info$storage_size)
}), "mock")

test_that(".dryad_list_files warns and marks a listing that stops early", local({
  local_no_dryad_key()
  page1 <- list(
    `_links` = list(`next` = list(href = "/api/v2/versions/1/files?page=2&per_page=100")),
    count = 2, total = 3,
    `_embedded` = list(`stash:files` = list(list(path = "a.csv", size = 1),
                                            list(path = "b.csv", size = 2))))
  httr2::local_mocked_responses(function(req) {
    if (grepl("page=2", req$url)) return(httr2::response(status_code = 404, url = req$url))
    httr2::response_json(body = page1)
  })
  expect_warning(
    files <- metacheck:::.dryad_list_files("/api/v2/versions/1/files", dryad_doi = "10.5061/dryad.x"),
    "only 2 of 3 files")
  expect_length(files, 2)
  expect_equal(attr(files, "dryad_incomplete"), c(expected = 3, got = 2))

  # A first page that fails altogether is reported too, not returned as an
  # empty dataset.
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404, url = req$url))
  expect_warning(
    files <- metacheck:::.dryad_list_files("/api/v2/versions/1/files", dryad_doi = "10.5061/dryad.x"),
    "only 0 of its files")
  expect_length(files, 0)
  expect_false(is.null(attr(files, "dryad_incomplete")))

  # A single complete page: no warning, no mark.
  one <- page1
  one$`_links` <- list()
  one$total <- 2
  httr2::local_mocked_responses(function(req) httr2::response_json(body = one))
  expect_no_warning(
    files <- metacheck:::.dryad_list_files("/api/v2/versions/1/files"))
  expect_length(files, 2)
  expect_null(attr(files, "dryad_incomplete"))
}))

test_that(".archive_verify_downloads checks SHA-256 as well as MD5 digests", local({
  dir <- withr::local_tempdir()
  writeLines("hello dryad", file.path(dir, "a.txt"))
  writeLines("second file", file.path(dir, "b.txt"))
  writeLines("third file", file.path(dir, "c.txt"))
  sha_a <- metacheck:::.bibr12_sha256(file.path(dir, "a.txt"))
  skip_if(is.na(sha_a), "no SHA-256 implementation available")
  md5_b <- unname(tools::md5sum(file.path(dir, "b.txt")))

  files <- data.frame(
    path = c("a.txt", "b.txt", "c.txt"),
    size = file.size(file.path(dir, c("a.txt", "b.txt", "c.txt"))),
    checksum = c(sha_a, md5_b, strrep("0", 64)),
    # digestType as Dryad publishes it ("sha-256", "md5")
    checksum_type = c("sha-256", "md5", "sha-256"),
    downloaded = TRUE
  )
  out <- metacheck:::.archive_verify_downloads(files, dir)
  expect_equal(out$checksum_ok, c(TRUE, TRUE, FALSE))
  expect_equal(out$downloaded, c(TRUE, TRUE, FALSE))

  # An unrecognised digest type is left unverified rather than failed.
  files$checksum_type <- c("sha-512", "md5", NA)
  out <- metacheck:::.archive_verify_downloads(files, dir)
  expect_equal(out$checksum_ok, c(NA, TRUE, NA))
  expect_equal(out$downloaded, c(TRUE, TRUE, TRUE))
}))

test_that("a Dryad sharing link is followed to its DOI (#484)", local({
  # Verified live 2026-10-16: the sharing link cited by 10.1111/1365-2664.13980
  # answers 302 to the landing page of doi:10.5061/dryad.t76hdr81n, and an
  # unknown token answers 404.
  share <- "https://datadryad.org/stash/share/M9h0katm5VCYRhfTCUkYBUx_zRYNnnFM3BXgzV_fhMU"
  expired <- "https://datadryad.org/stash/share/NOTAREALTOKEN123"
  expect_equal(.dryad_share_token(c(share, "https://datadryad.org/share/abc_D-1",
                                    "https://doi.org/10.5061/dryad.j1fd7")),
               c("M9h0katm5VCYRhfTCUkYBUx_zRYNnnFM3BXgzV_fhMU", "abc_D-1", NA))
  expect_true(is.na(.dryad_doi(share)))

  seen <- character(0)
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      seen <<- c(seen, req$url)
      if (grepl("NOTAREALTOKEN", req$url)) return(httr2::response(status_code = 404))
      httr2::response(status_code = 302, headers = list(
        location = "https://datadryad.org/landing/show?id=doi%3A10.5061%2Fdryad.t76hdr81n"))
    },
    .package = "httr2"
  )
  expect_equal(.dryad_share_doi(share),
               list(doi = "10.5061/dryad.t76hdr81n", error = NA_character_))
  # the redirect is read, not followed: one request to /share/
  expect_equal(seen, "https://datadryad.org/share/M9h0katm5VCYRhfTCUkYBUx_zRYNnnFM3BXgzV_fhMU")
  expect_equal(.dryad_share_doi(expired)$error, "private or expired Dryad sharing link")

  # dryad_info() looks the dataset up by the resolved DOI, and keeps the
  # reason for a link that leads nowhere
  testthat::local_mocked_bindings(
    online = \(...) TRUE,
    .dryad_info = function(dryad_doi, pb = NULL)
      data.frame(dryad_doi = dryad_doi, doi = paste0("doi:", dryad_doi), license = "cc0")
  )
  info <- suppressMessages(dryad_info(c(share, expired)))
  expect_equal(info$dryad_doi, c("10.5061/dryad.t76hdr81n", NA))
  expect_equal(info$license, c("cc0", NA))
  expect_equal(info$error, c(NA, "private or expired Dryad sharing link"))
  # also when no link leads anywhere
  info <- suppressMessages(dryad_info(expired))
  expect_equal(info$error, "private or expired Dryad sharing link")

  # a bare sharing link in the text is found
  paper <- test_paper(paste("Data are available at", share))
  expect_equal(dryad_links(paper)$dryad_url, share)
}))

test_that("*_info() takes a table or vector with an NA, and a failed connection (U33)", {
  # the id helpers named their result by the URLs, and data.frame() made an
  # NA name an NA row name: "row names contain missing values"; a connection
  # failure (NULL from .batch_query()) also stopped zenodo_info()
  local_mocked_bindings(.batch_query = function(urls, ...) rep(list(NULL), length(urls)),
                        online = function(...) TRUE)
  tables <- list(
    dryad_info = "https://doi.org/10.5061/dryad.abc123",
    figshare_info = "https://figshare.com/articles/dataset/x/123456",
    zenodo_info = "https://zenodo.org/records/123456",
    dataone_info = "https://search.dataone.org/view/doi:10.5063/F1",
    reshare_info = "https://reshare.ukdataservice.ac.uk/854321/",
    mendeley_info = "https://data.mendeley.com/datasets/abcdefgh12")
  for (f in names(tables)) {
    tb <- data.frame(u = c(tables[[f]], NA), extra = 1:2)
    info <- suppressWarnings(suppressMessages(get(f)(tb)))
    expect_equal(nrow(info), 2, label = f)
  }
  # 4TU kept only the id column of a table, and stopped on c(id, NA)
  info <- suppressWarnings(suppressMessages(researchdata4tu_info(c("16766929", NA))))
  expect_equal(nrow(info), 1)
  info <- suppressWarnings(suppressMessages(
    researchdata4tu_info(data.frame(href = c("16766929", NA), extra = 1:2))))
  expect_true(all(c("href", "extra") %in% names(info)))
})

test_that("*_info() takes a list of links, as zenodo_info() does (A2-8)", {
  # repo_check has passed a list column; only zenodo_info() accepted it, the
  # others stopped with "Join columns in `x` must be present in the data"
  local_mocked_bindings(.batch_query = function(urls, ...) rep(list(NULL), length(urls)),
                        online = function(...) TRUE,
                        .dryad_warn_if_no_key = function() NULL)
  links <- list(
    zenodo_info = list("https://zenodo.org/records/1", "https://zenodo.org/records/2"),
    reshare_info = list("854001", "854002"),
    mendeley_info = list("abc", "abd"),
    figshare_info = list("123", "124"),
    dryad_info = list("10.5061/dryad.a", "10.5061/dryad.b"))
  for (f in names(links)) {
    info <- suppressWarnings(suppressMessages(get(f)(links[[f]])))
    expect_equal(nrow(info), 2, label = f)
  }
})

test_that("*_info() always has the column error, NA for a record that was read (A1-19a)", {
  # OSF, ResearchBox, AsPredicted, FSD and Figshare had the column only when
  # a record had failed; CKAN, CRAN, ICPSR and Zenodo always had it
  local_mocked_bindings(
    online = function(...) TRUE,
    rbox_token = function(...) "",
    .aspredicted_warn_if_no_key = function() NULL,
    .osf_info = function(osf_id, ...) data.frame(osf_id = osf_id, name = "P", osf_type = "nodes"),
    .rbox_info = function(rb_url, ...) data.frame(rb_url = rb_url, RB_license = "CC0-1.0"),
    .aspredicted_info = function(ap_url, ...) data.frame(ap_url = ap_url, AP_authors = "A"),
    .fsd_info = function(fsd_url, ...) data.frame(fsd_url = fsd_url, FSD_abstract = "x"),
    .figshare_info = function(figshare_id, ...) data.frame(figshare_id = as.character(figshare_id), doi = "d"))
  withr::local_options(metacheck.osf.cache = FALSE)
  links <- list(
    osf_info = "https://osf.io/abcde",
    rbox_info = "https://researchbox.org/801",
    aspredicted_info = "https://aspredicted.org/ve2qn.pdf",
    fsd_info = "https://services.fsd.tuni.fi/catalogue/FSD2653",
    figshare_info = "https://figshare.com/articles/dataset/x/123456")
  for (f in names(links)) {
    info <- suppressMessages(get(f)(links[[f]]))
    expect_true("error" %in% names(info), label = f)
    expect_identical(info$error, NA_character_, label = f)
    # also for a table of links
    info <- suppressMessages(get(f)(data.frame(href = c(links[[f]], NA), extra = 1:2)))
    expect_identical(info$error, c(NA_character_, NA_character_), label = f)
  }
})

test_that("a record that was not read has the columns of one that was (A2-16)", {
  # the single-record functions return only the identifier and `error` for a
  # record they cannot read; Zenodo, CKAN, CRAN, ICPSR, LDbase and the
  # sequence archives returned every column already
  unread <- function(...) {
    obj <- data.frame(...)
    obj$error <- "unfound"
    obj
  }
  local_mocked_bindings(
    online = function(...) TRUE,
    .any_host_online = function(...) TRUE,
    rbox_token = function(...) "",
    .aspredicted_warn_if_no_key = function() NULL,
    .researchdata4tu_pat = function(...) "",
    .dataverse_info = function(host, doi, ...) unread(dataverse_host = host, dataverse_doi = doi),
    .dataone_info = function(pid, host, ...) unread(dataone_host = host, dataone_pid = pid),
    .dryad_info = function(dryad_doi, ...) unread(dryad_doi = dryad_doi),
    .figshare_info = function(figshare_id, ...) unread(figshare_id = as.character(figshare_id)),
    .mendeley_info = function(mendeley_id, ...) unread(mendeley_id = mendeley_id),
    .reshare_info = function(reshare_id, ...) unread(reshare_id = as.character(reshare_id)),
    .psycharchives_info = function(pa_url, ...) unread(pa_url = pa_url),
    .rbox_info = function(rb_url, ...) unread(rb_url = rb_url),
    .aspredicted_info = function(ap_url, ...) unread(ap_url = ap_url),
    .fsd_info = function(fsd_url, ...) unread(fsd_url = fsd_url))
  cases <- list(
    dataverse_info = list("https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/GGDUND", .dataverse_info_cols),
    dataone_info = list("https://knb.ecoinformatics.org/view/doi:10.5063/PG1Q4B", .dataone_info_cols),
    dryad_info = list("https://doi.org/10.5061/dryad.t76hdr81n", .dryad_info_cols),
    figshare_info = list("https://figshare.com/articles/dataset/x/123456", .figshare_info_cols),
    researchdata4tu_info = list("https://data.4tu.nl/articles/dataset/some_title/16766929", .figshare_info_cols),
    mendeley_info = list("https://data.mendeley.com/datasets/vjtxybrc28/1", .mendeley_info_cols),
    reshare_info = list("http://reshare.ukdataservice.ac.uk/854001", .reshare_info_cols),
    psycharchives_info = list("https://hdl.handle.net/20.500.12034/1", .psycharchives_info_cols),
    rbox_info = list("https://researchbox.org/801", .rbox_info_cols),
    aspredicted_info = list("https://aspredicted.org/ve2qn.pdf", .aspredicted_info_cols),
    fsd_info = list("https://services.fsd.tuni.fi/catalogue/FSD2653", .fsd_info_cols))
  kind <- function(x) if (is.list(x)) "list" else typeof(x)
  for (f in names(cases)) {
    cols <- cases[[f]][[2]]
    cols[cols == "numeric"] <- "double"
    info <- suppressMessages(get(f)(cases[[f]][[1]]))
    expect_equal(nrow(info), 1, label = f)
    expect_identical(info$error, "unfound", label = f)
    # every column of a read record, of the same kind, and `error` last
    expect_true(all(names(cols) %in% names(info)), label = f)
    expect_identical(vapply(info[names(cols)], kind, ""), cols, label = f)
    expect_identical(names(info)[[ncol(info)]], "error", label = f)
    # empty in each of them: NA, and no entry in a list column
    empty <- vapply(info[names(cols)], \(x) if (is.list(x)) is.null(x[[1]]) else is.na(x), NA)
    expect_true(all(empty), label = f)
    # the same for a table of links
    info <- suppressMessages(get(f)(data.frame(href = c(cases[[f]][[1]], NA), extra = 1:2)))
    expect_true(all(c("extra", names(cols), "error") %in% names(info)), label = f)
    expect_equal(nrow(info), 2, label = f)
  }
})

test_that(".info_same_columns adds only what is missing (A2-16)", {
  cols <- c(title = "character", files = "list", n = "numeric", ok = "logical", k = "integer")
  # a table that has the columns is returned as it is
  full <- data.frame(id = "a", title = "T", n = 1, ok = TRUE, k = 2L, error = NA_character_)
  full$files <- list(data.frame(name = "x"))
  expect_identical(.info_same_columns(full, cols), full)
  # missing columns are added after the others, and `error` comes last
  got <- .info_same_columns(data.frame(id = c("a", "b"), error = "unfound", title = c("T", NA)), cols)
  expect_identical(names(got), c("id", "title", "files", "n", "ok", "k", "error"))
  expect_identical(got$title, c("T", NA))
  expect_identical(got$files, list(NULL, NULL))
  expect_identical(got$n, c(NA_real_, NA_real_))
  expect_identical(got$ok, c(NA, NA))
  expect_identical(got$k, c(NA_integer_, NA_integer_))
  # a table with a record that was read is returned as it is, also when that
  # record lacks a column (one stored before the column existed)
  part <- data.frame(id = c("a", "b"), title = c("T", NA), error = c(NA, "unfound"))
  expect_identical(.info_same_columns(part, cols), part)
  expect_identical(.info_same_columns(part[1, c("id", "title")], cols), part[1, c("id", "title")])
  # no rows, and no table
  none <- data.frame(id = character(0), error = character(0))
  expect_identical(.info_same_columns(none, cols), none)
  expect_null(.info_same_columns(NULL, cols))
})

test_that("a stored Dryad listing from before the paging fix is fetched again (#506)", local({
  withr::local_options(metacheck.repo_info_cache.dir = withr::local_tempdir())
  doi <- "10.5061/dryad.m8j17"
  url <- paste0("https://doi.org/", doi)
  # stored before 0.3.3.1: the first page of files only, no files_total
  old <- data.frame(dryad_doi = doi, doi = paste0("doi:", doi), license = "cc0")
  .repo_info_cache_put("dryad", doi, old)
  n_calls <- 0
  testthat::local_mocked_bindings(
    online = \(...) TRUE,
    .dryad_info = function(dryad_doi, pb = NULL) {
      n_calls <<- n_calls + 1
      # `related` as .dryad_info() always gives it: a stored listing without
      # it is from before #634, and is fetched again
      data.frame(dryad_doi = dryad_doi, doi = paste0("doi:", dryad_doi), license = "cc0",
                 files_total = 22, files_incomplete = FALSE, related = NA_character_)
    }
  )
  info <- suppressMessages(dryad_info(url, cache = TRUE))
  expect_equal(n_calls, 1)
  expect_equal(info$files_total, 22)
  # the complete listing is stored, and reused
  info <- suppressMessages(dryad_info(url, cache = TRUE))
  expect_equal(n_calls, 1)
  expect_equal(info$files_total, 22)
  # a stored listing marked incomplete is fetched again too
  .repo_info_cache_put("dryad", doi, transform(old, files_total = 22, files_incomplete = TRUE))
  info <- suppressMessages(dryad_info(url, cache = TRUE))
  expect_equal(n_calls, 2)
}))

test_that("dryad_links keeps a hyphen inside a newer Dryad DOI (#634)", {
  paper <- test_paper("Condit, R. (2019). Dryad. https://doi.org/10.15146/5xcp-0d46 and more.")
  obs <- dryad_links(paper)
  expect_equal(obs$href, "https://doi.org/10.15146/5xcp-0d46")
  expect_equal(unname(obs$dryad_doi), "10.15146/5xcp-0d46")
})

test_that(".repo_info_table: several identifiers, and the steps a platform gives as functions (A1-15)", local({
  withr::local_options(metacheck.repo_info_cache.dir = withr::local_tempdir())
  said <- character(0)
  bar <- list(tick = function(n, tokens) said <<- c(said, tokens$what))
  asked <- character(0)
  # links "host/id"; the record of a host and an id
  ids_of <- function(urls) data.frame(sub("/.*$", "", urls), ifelse(grepl("/", urls), sub("^.*/", "", urls), NA))
  fetch <- function(host, id, pb) {
    asked <<- c(asked, paste(host, id))
    out <- data.frame(the_host = host, the_id = id, title = paste("T", id), n = nchar(id))
    if (id == "gone") out$error <- "unfound"
    out
  }
  run <- function(x, ...) .repo_info_table(
    x, 1, url_col = "the_url", id_name = c("the_host", "the_id"), id_fun = ids_of, fetch = fetch,
    label = "Test", unit = "record", cache = TRUE, pb = bar, cache_host = "testhost", ...)

  # two links of one record are read once; NA is left out of a vector
  got <- run(c("h1/a", "h1/a", "h2/a", NA, "h1/gone", "nothing"), as_text = FALSE,
             key = function(host, id) paste(host, id))
  expect_equal(asked, c("h1 a", "h2 a", "h1 gone"))
  # (a vector that is not read as text keeps the note of na.omit(), as before)
  expect_equal(as.vector(got$the_url), c("h1/a", "h2/a", "h1/gone", "nothing"))
  expect_equal(got$title, c("T a", "T a", "T gone", NA))
  expect_equal(got$error, c(NA, NA, "unfound", NA))
  expect_equal(said, c("Starting Test retrieval for 3 records...", "...Test retrieval complete!"))
  # stored under the name `key` gives; the record that failed is not stored
  expect_setequal(list.files(getOption("metacheck.repo_info_cache.dir")),
                  c("testhost_h1_a.rds", "testhost_h2_a.rds"))

  # stored records are used; `stored_ok` refuses one, `store_ok` keeps the
  # new answer out of the store
  asked <- character(0)
  got <- run(c("h1/a", "h2/a"), key = function(host, id) paste(host, id),
             stored_ok = function(record) record$the_host != "h2", store_ok = function(record) FALSE)
  expect_equal(asked, "h2 a")
  expect_equal(got$title, c("T a", "T a"))

  # `ids_step` changes the identifiers before the records are read, `check`
  # sees the identifiers that will be read, `after` the records, `finish`
  # the result, and `suffix` names a record's column the table has too
  asked <- character(0)
  seen <- NULL
  got <- run(data.frame(link = c("h3/x", "h3/y"), title = c("own 1", "own 2"), the_id = "old"),
             key = function(host, id) NA,
             ids_step = function(ids) { ids$the_id[ids$the_id == "y"] <- "z"; ids },
             check = function(valid) seen <<- valid,
             after = function(info) { info$extra <- "e"; info },
             finish = function(data) { data$done <- TRUE; data },
             suffix = ".rec")
  expect_equal(asked, c("h3 x", "h3 z"))
  expect_equal(seen$the_id, c("x", "z"))
  expect_equal(names(got), c("link", "title", "the_url", "the_host", "the_id", "title.rec", "n", "extra", "done"))
  expect_equal(got$the_id, c("x", "z"))
  expect_equal(got$title.rec, c("T x", "T z"))
  # a key of NA: nothing is stored
  expect_false(any(grepl("h3", list.files(getOption("metacheck.repo_info_cache.dir")))))

  # `check` can stop the call before a record is read; `finish` is applied
  # also when no link names a record
  asked <- character(0)
  expect_error(run("h4/a", check = function(valid) stop("the host seems to be offline")), "offline")
  expect_length(asked, 0)
  said <- character(0)
  got <- run(c("nothing", NA), finish = function(data) { data$done <- TRUE; data })
  expect_equal(got, data.frame(the_url = "nothing", the_host = "nothing", the_id = NA, done = TRUE))
  expect_equal(said, "No valid Test links")
}))

test_that(".repo_info_table: links that are their own identifier (A1-15)", local({
  withr::local_options(metacheck.repo_info_cache.dir = withr::local_tempdir())
  bar <- list(tick = function(n, tokens) NULL)
  asked <- character(0)
  fetch <- function(url, pb) {
    asked <<- c(asked, url)
    data.frame(the_url = url, title = paste("T", url))
  }
  run <- function(x, ...) .repo_info_table(
    x, "link", url_col = "the_url", fetch = fetch, label = "Test", unit = "record",
    cache = TRUE, pb = bar, cache_host = "testlinks", ...)
  # a table is left as it is and gets the records by its own column of links
  tbl <- data.frame(n = 1:4, link = c("u/1", NA, "u/2?x", "u/1"))
  got <- run(tbl)
  expect_equal(asked, c("u/1", "u/2?x"))
  expect_equal(names(got), c("n", "link", "title"))
  expect_equal(got$title, c("T u/1", NA, "T u/2?x", "T u/1"))
  # with `key` a record is stored under another name than its link, and a
  # stored record gets the link that was asked for; a key of NA stores nothing
  asked <- character(0)
  number <- function(url) if (grepl("none", url)) NA_character_ else sub("[?].*$", "", sub("^u/", "", url))
  got <- run(data.frame(link = c("u/7?a", "none")), key = number)
  got <- run(data.frame(link = c("u/7?b", "none")), key = number)
  expect_equal(asked, c("u/7?a", "none", "none"))
  expect_equal(got$title, c("T u/7?a", "T none"))
  expect_true("testlinks_7.rds" %in% list.files(getOption("metacheck.repo_info_cache.dir")))
  # no link: the table as it was given
  expect_identical(run(data.frame(n = 1, link = NA_character_)), data.frame(n = 1, link = NA_character_))
}))
