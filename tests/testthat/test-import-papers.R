test_that("exists", {
  expect_true(is.function(metacheck::papers_available))
  expect_true(is.function(metacheck::papers_load))
  expect_true(is.function(metacheck::papers_remove))
  expect_true(is.function(metacheck::papers_metadata))
  expect_no_error(helplist <- help(papers_available, metacheck))
  expect_no_error(helplist <- help(papers_load, metacheck))
  expect_no_error(helplist <- help(papers_remove, metacheck))
  expect_no_error(helplist <- help(papers_metadata, metacheck))
})

test_that("papers_available", {
  avail <- papers_available("scienceverse/papers")

  expect_equal(names(avail), c("name", "tag", "size_mb", "cached"))
  expect_setequal(avail$name, c("bmcmed", "plosmed", "collabra", "jdm"))
  expect_true(all(avail$size_mb > 0))
  expect_true(is.logical(avail$cached))

  # tags follow the {corpus}-{date} convention
  expect_true(all(grepl("^[a-z]+-\\d{4}-\\d{2}-\\d{2}$", avail$tag)))
}, "mock")

test_that("papers_available reflects cache state", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(.papers_cache_dir = function() tmp, .package = "metacheck")

  avail <- papers_available("scienceverse/papers")
  expect_true(all(!avail$cached))

  file.create(file.path(tmp, "jdm.rds"))
  avail2 <- papers_available("scienceverse/papers")
  expect_true(avail2$cached[avail2$name == "jdm"])
  expect_false(avail2$cached[avail2$name == "bmcmed"])
}, "mock")

test_that(".papers_release_assets resolves immutable re-tags to the newest release per corpus family", {
  httptest2::with_mock_dir("apis_papers_retag", {
    assets <- metacheck:::.papers_release_assets("scienceverse/retagtest")
  })

  # demo-2026-06-18 was superseded by demo-2026-06-20 (e.g. after fixing a
  # mistake in an older, now-immutable release) -- only the newer one is kept
  expect_equal(nrow(assets[assets$name == "demo.rds", ]), 1)
  expect_equal(assets$tag[assets$name == "demo.rds"], "demo-2026-06-20")
  expect_equal(assets$size[assets$name == "demo.rds"], 2000)

  # other family is unaffected, non-rds assets (manifest.csv) are excluded,
  # and a release with zero assets contributes no rows
  expect_true("other.rds" %in% assets$name)
  expect_false("manifest.csv" %in% assets$name)
  expect_equal(nrow(assets), 2)
})

test_that(".papers_release_assets handles repos with no releases", {
  httptest2::with_mock_dir("apis_papers_empty", {
    assets <- metacheck:::.papers_release_assets("scienceverse/norealeases")
  })
  expect_equal(nrow(assets), 0)
  expect_equal(names(assets), c("name", "tag", "size", "download_url", "api_url"))
})

test_that(".papers_release_assets errors on unreachable repo", {
  httptest2::with_mock_dir("apis_papers_404", {
    expect_error(
      metacheck:::.papers_release_assets("scienceverse/doesnotexist12345"),
      "GitHub API error"
    )
  })
})

# fakes the binary asset download (httr2::req_perform(req, path = ...)) while
# leaving the releases-list JSON call (which has no `path` arg) untouched --
# delegates to the real (pre-mock) req_perform via httptest2's own mock_api,
# since local_mocked_bindings would otherwise recurse into itself
fake_download <- function(rds_path) {
  real_req_perform <- httr2::req_perform
  function(req, path = NULL, ...) {
    if (is.null(path)) return(real_req_perform(req))
    file.copy(rds_path, path, overwrite = TRUE)
    structure(list(method = "GET", url = req$url, status_code = 200L,
                   headers = structure(list(), class = "httr2_headers"),
                   body = raw(0), cache = new.env(parent = emptyenv())),
              class = "httr2_response")
  }
}

test_that("papers_load downloads and returns a corpus", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(.papers_cache_dir = function() tmp, .package = "metacheck")

  fake_paper <- list(info = list(title = "fake paper"))
  class(fake_paper) <- "scivrs_paperlist"

  rds_path <- tempfile(fileext = ".rds")
  saveRDS(fake_paper, rds_path)
  withr::defer(unlink(rds_path))

  httptest2::with_mock_dir("apis_papers_retag", {
    testthat::local_mocked_bindings(req_perform = fake_download(rds_path), .package = "httr2")
    op <- capture_messages(
      result <- papers_load("demo", repo = "scienceverse/retagtest")
    )
  })

  expect_equal(result, fake_paper)
})

test_that("papers_load caches when cache = TRUE", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(.papers_cache_dir = function() tmp, .package = "metacheck")

  fake_paper <- list(info = list(title = "fake paper"))
  rds_path <- tempfile(fileext = ".rds")
  saveRDS(fake_paper, rds_path)
  withr::defer(unlink(rds_path))

  httptest2::with_mock_dir("apis_papers_retag", {
    testthat::local_mocked_bindings(req_perform = fake_download(rds_path), .package = "httr2")
    op <- capture_messages(
      result <- papers_load("demo", repo = "scienceverse/retagtest", cache = TRUE)
    )
  })

  cache_path <- file.path(tmp, "demo.rds")
  expect_true(file.exists(cache_path))
  expect_equal(result, fake_paper)

  # second call with cache = TRUE reuses the cached file without re-downloading
  no_download <- function(...) stop("should not be called when reading from cache")
  op <- capture_messages(
    result2 <- with_mocked_bindings(
      papers_load("demo", repo = "scienceverse/retagtest", cache = TRUE),
      req_perform = no_download, .package = "httr2"
    )
  )
  expect_equal(result2, fake_paper)
})

test_that("papers_load errors for an unknown corpus name", {
  expect_error(
    papers_load("not_a_real_corpus", repo = "scienceverse/papers"),
    "not found in releases"
  )
}, "mock")

# a repository with a corpus in both versions (joc), one with only a version
# from the PDFs (jdm) and one with only a version from XML (hssc); every
# download gives a paperlist of which the title is the name of the file
local_versions <- function(env = parent.frame()) {
  tmp <- withr::local_tempdir(.local_envir = env)
  names <- c("joc.rds", "joc_xml.rds", "joc_xml_publisher.rds", "jdm.rds", "hssc_xml.rds")
  assets <- data.frame(name = names, tag = "x-2026-01-01", size = 1e6,
                       download_url = paste0("https://example.org/", names),
                       api_url = NA_character_)
  seen <- new.env()
  seen$listed <- 0
  testthat::local_mocked_bindings(
    .papers_cache_dir = function() tmp,
    .papers_release_assets = function(repo) { seen$listed <- seen$listed + 1; assets },
    .package = "metacheck", .env = env)
  testthat::local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      saveRDS(list(info = list(title = sub("\\.rds$", "", basename(req$url)))), path)
      httr2::response(200, url = req$url)
    }, .package = "httr2", .env = env)
  seen$dir <- tmp
  seen
}
loaded <- function(...) suppressMessages(papers_load(...))$info$title

test_that("papers_load gives the XML version when there is one", {
  local_versions()

  expect_equal(loaded("joc"), "joc_xml")
  expect_equal(loaded("hssc"), "hssc_xml")
  expect_equal(loaded("jdm"), "jdm")

  # the version from the PDFs, and versions asked for by their full name
  expect_equal(loaded("joc", version = "grobid"), "joc")
  expect_equal(loaded("joc_xml"), "joc_xml")
  expect_equal(loaded("joc_xml_publisher"), "joc_xml_publisher")

  expect_error(loaded("hssc", version = "grobid"), "no version from PDFs")
  expect_error(loaded("joc_xml", version = "grobid"), "the name of the corpus, 'joc'")
  expect_error(loaded("nope"), "not found in releases")
  expect_error(loaded("joc", version = "pdf"), "should be one of")
})

test_that("papers_load says which version it loaded", {
  local_versions()
  said <- function(...) paste(capture_messages(papers_load(...)), collapse = "")

  expect_match(said("joc"), "Loaded joc_xml: 1 papers, read from the publisher's XML.", fixed = TRUE)
  expect_match(said("joc"), 'papers_load("joc", version = "grobid")', fixed = TRUE)
  # nothing to point to: no version from the PDFs, or a version chosen by name
  for (name in c("hssc", "joc_xml", "jdm")) {
    expect_no_match(said(name), "version = \"grobid\"", fixed = TRUE)
  }
  expect_no_match(said("jdm"), "XML", fixed = TRUE)
})

test_that("papers_load does not give a cached version from PDFs as the XML version", {
  seen <- local_versions()

  expect_equal(loaded("joc", version = "grobid", cache = TRUE), "joc")
  expect_equal(list.files(seen$dir), "joc.rds")

  # joc.rds is cached, but there is an XML version
  expect_equal(loaded("joc", cache = TRUE), "joc_xml")
  expect_setequal(list.files(seen$dir), c("joc.rds", "joc_xml.rds"))

  # both are cached now: neither needs the list of releases
  seen$listed <- 0
  expect_equal(loaded("joc", cache = TRUE), "joc_xml")
  expect_equal(loaded("joc_xml", cache = TRUE), "joc_xml")
  expect_equal(loaded("joc", version = "grobid", cache = TRUE), "joc")
  expect_equal(seen$listed, 0)
  loaded("joc", cache = TRUE, overwrite = TRUE)
  expect_equal(seen$listed, 1)
})

test_that("papers_load uses a cached corpus when there is no XML version or no internet", {
  seen <- local_versions()
  saveRDS(list(info = list(title = "cached jdm")), file.path(seen$dir, "jdm.rds"))
  saveRDS(list(info = list(title = "cached joc")), file.path(seen$dir, "joc.rds"))
  saveRDS(list(info = list(title = "cached old")), file.path(seen$dir, "old.rds"))

  expect_equal(loaded("jdm", cache = TRUE), "cached jdm")
  expect_equal(loaded("old", cache = TRUE), "cached old")

  local_mocked_bindings(.papers_release_assets = function(repo) stop("Could not reach GitHub API"),
                        .package = "metacheck")
  expect_message(joc <- papers_load("joc", cache = TRUE), "Could not look for an XML version")
  expect_equal(joc$info$title, "cached joc")
  expect_error(loaded("joc"), "Could not reach GitHub API")
})

test_that(".papers_release_assets reads every page and leaves out drafts", {
  rel <- function(i, draft = FALSE) {
    name <- paste0("c", i, ".rds")
    list(tag_name = paste0("c", i, "-2026-01-01"), draft = draft,
         published_at = if (!draft) "2026-01-01T00:00:00Z",
         assets = list(list(name = name, size = 1, browser_download_url = name)))
  }
  pages <- list(lapply(1:100, rel), c(lapply(101:103, rel), list(rel(104, draft = TRUE))))
  asked <- character(0)
  local_mocked_bindings(req_perform = function(req, ...) {
    asked <<- c(asked, req$url)
    httr2::response_json(body = pages[[length(asked)]])
  }, .package = "httr2")

  assets <- .papers_release_assets("scienceverse/papers")
  expect_setequal(assets$name, paste0("c", 1:103, ".rds"))
  expect_match(asked, "per_page=100")
  expect_equal(sub(".*[&?]page=", "", asked), c("1", "2"))
})

test_that("papers_remove deletes every version of a corpus, or the one named", {
  seen <- local_versions()
  files <- c("joc.rds", "joc_xml.rds", "joc_xml_publisher.rds", "jdm.rds")
  file.create(file.path(seen$dir, files))

  expect_message(papers_remove("joc_xml_publisher"), "joc_xml_publisher")
  expect_setequal(list.files(seen$dir), c("joc.rds", "joc_xml.rds", "jdm.rds"))
  expect_message(papers_remove("joc"), "joc_xml, joc")
  expect_equal(list.files(seen$dir), "jdm.rds")
})

test_that("papers_remove", {
  tmp <- withr::local_tempdir()
  testthat::local_mocked_bindings(.papers_cache_dir = function() tmp, .package = "metacheck")

  # nothing cached yet
  expect_message(removed <- papers_remove("jdm"), "not cached")
  expect_false(removed)

  cache_path <- file.path(tmp, "jdm.rds")
  file.create(cache_path)
  expect_true(file.exists(cache_path))

  expect_message(removed2 <- papers_remove("jdm"), "Removed cached corpus")
  expect_true(removed2)
  expect_false(file.exists(cache_path))
})

test_that("papers_metadata", {
  meta <- papers_metadata("jdm")

  expect_equal(meta$`@type`, "Dataset")
  expect_true(grepl("Judgment and Decision Making", meta$dc_title))
  expect_equal(meta$dc_coverage, "2006-01-01/2022-12-31")

  # nested dc:provenance object is preserved as a nested list
  expect_true(is.list(meta$dc_provenance))
  expect_equal(meta$dc_provenance$conversion_tool, "GROBID 0.8")

  # list-valued fields (dc:subject, dc:format, dc:relation) stay vectors
  expect_true("judgment" %in% meta$dc_subject)
  expect_gt(length(meta$dc_format), 1)

  # colons in original dc:field names are replaced with underscores
  expect_false(any(grepl(":", names(meta)[-(1:2)], fixed = TRUE)))
}, "mock")

test_that("papers_metadata errors for an unknown corpus name", {
  expect_error(
    papers_metadata("doesnotexist999"),
    "No metadata.json found"
  )
}, "mock")

test_that("papers_available without .rds assets, and convert() of XML offline (U18)", {
  # a release without .rds files stopped papers_available(); convert() of XML
  # looked up conversion servers it does not use, so it stopped offline
  local({
    local_mocked_bindings(req_perform = function(req, ...) httr2::response_json(body = list(
      list(tag_name = "x-2026-01-01", published_at = "2026-01-01",
           assets = list(list(name = "a.zip", size = 1, browser_download_url = "u"))))),
      .package = "httr2")
    expect_equal(nrow(papers_available()), 0)
  })
  xml <- list.files(c(system.file("extdata", package = "metacheck"), test_path("fixtures")),
                    "\\.xml$", full.names = TRUE, recursive = TRUE)[1]
  skip_if(is.na(xml), "no XML file to convert")
  local_mocked_bindings(online = function(...) FALSE, .surf_isalive = function(...) FALSE)
  expect_no_error(convert(xml, withr::local_tempfile(fileext = ".json")))
})
