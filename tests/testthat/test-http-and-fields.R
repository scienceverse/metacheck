test_that(".field uses exact matching and tolerates atomic/NULL inputs", {
  x <- list(bib_match = "wrong", relation_type = list(id = "isSupplementTo"), a = 1L)
  expect_null(metacheck:::.field(x, "bib"))
  expect_null(metacheck:::.field(x, "relation"))
  expect_equal(metacheck:::.field(x, "bib", "fallback"), "fallback")
  expect_equal(metacheck:::.field(x, "a"), 1L)
  expect_equal(metacheck:::.field(metacheck:::.field(x, "relation_type"), "id"), "isSupplementTo")
  # Never throws "$ operator is invalid for atomic vectors"
  expect_null(metacheck:::.field("atomic string", "key"))
  expect_equal(metacheck:::.field(42, "key", "def"), "def")
  expect_null(metacheck:::.field(NULL, "key"))
})

test_that("zenodo_info reads InvenioRDM relation_type without partial-match shadowing", {
  local_mocked_bindings(online = \(...) TRUE)
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(
      id = "999999",
      doi = "10.5281/zenodo.999999",
      metadata = list(
        title = "InvenioRDM Deposit",
        resource_type = list(id = "dataset"),
        related_identifiers = list(list(
          identifier = "10.1234/paper.2026",
          relation_type = list(id = "issupplementto")
        ))
      ),
      files = list(entries = list(list(
        file_id = "f1",
        filename = "data.csv",
        filesize = 42L,
        links = list(content = "https://zenodo.org/api/records/999999/files/data.csv/content")
      )))
    ))
  })
  withr::local_options(warnPartialMatchDollar = TRUE)
  res <- zenodo_info("https://zenodo.org/records/999999")
  expect_equal(res$title, "InvenioRDM Deposit")
  expect_equal(res$resource_type, "dataset")
  expect_match(res$related, "issupplementto:10.1234/paper.2026", fixed = TRUE)
  expect_equal(res$files[[1]][[1]]$key, "data.csv")
})

test_that(".http_is_loopback and .http_may_send_token enforce HTTPS except on loopback", {
  expect_true(metacheck:::.http_is_loopback("localhost"))
  expect_true(metacheck:::.http_is_loopback("LOCALHOST."))
  expect_true(metacheck:::.http_is_loopback("127.0.0.1"))
  expect_true(metacheck:::.http_is_loopback("127.0.1.254"))
  expect_true(metacheck:::.http_is_loopback("::1"))
  expect_true(metacheck:::.http_is_loopback("[::1]"))
  expect_false(metacheck:::.http_is_loopback("evil.localhost"))
  expect_false(metacheck:::.http_is_loopback("127.999.0.1"))
  expect_false(metacheck:::.http_is_loopback("example.com"))

  expect_true(metacheck:::.http_may_send_token("https://bibr.example.org/api"))
  expect_true(metacheck:::.http_may_send_token("http://localhost:8000"))
  expect_true(metacheck:::.http_may_send_token("http://127.0.0.1:8000"))
  expect_true(metacheck:::.http_may_send_token("http://[::1]:8000"))
  expect_false(metacheck:::.http_may_send_token("http://bibr.example.org"))
  expect_false(metacheck:::.http_may_send_token("http://sub.localhost:8000"))
  expect_false(metacheck:::.http_may_send_token("ftp://localhost/file"))
})

test_that(".http_perform_parallel works sequentially under testthat mocking", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200L, body = charToRaw(req$url))
  })
  reqs <- list(
    metacheck:::.mc_request("https://example.org/a"),
    metacheck:::.mc_request("https://example.org/b")
  )
  resps <- metacheck:::.http_perform_parallel(reqs)
  expect_length(resps, 2L)
  expect_equal(httr2::resp_body_string(resps[[1]]), "https://example.org/a")
  expect_equal(httr2::resp_body_string(resps[[2]]), "https://example.org/b")
})

test_that("core offline paper modules run without warnPartialMatchDollar warnings", {
  withr::local_options(warnPartialMatchDollar = TRUE)
  dp <- demopaper()
  partial_warnings <- character(0)
  withCallingHandlers({
    ref_table(dp)
    text_search(dp, c("significant", "data"))
    for (m in c("all_p_values", "stat_check", "stat_effect_size",
                "ref_retraction", "ref_miscitation", "coi_check",
                "ethics_check", "funding_check", "open_practices",
                "peer_review", "power")) {
      suppressMessages(module_run(dp, m))
    }
  }, warning = function(w) {
    msg <- conditionMessage(w)
    if (grepl("partial match", msg, ignore.case = TRUE)) {
      partial_warnings <<- c(partial_warnings, msg)
    }
    invokeRestart("muffleWarning")
  })
  expect_length(partial_warnings, 0L)
})

test_that("a refused request or an archive that does not answer is not 'unfound' (#974)", {
  expect_equal(.unread_reason(NULL), "unreachable")
  expect_equal(.unread_reason(httr2::response(404)), "unfound")
  expect_equal(.unread_reason(httr2::response(410)), "unfound")
  expect_equal(.unread_reason(httr2::response(403)), "HTTP 403")
  expect_equal(.unread_reason(httr2::response(400)), "HTTP 400")
  expect_equal(.unread_reason(httr2::response(400), gone = 400L), "unfound")
  expect_warning(.unread_warning("x", "unfound", "Dryad"), "x could not be found on Dryad", fixed = TRUE)
  expect_warning(.unread_warning("x", "unreachable"), "x could not be read: the archive did not answer", fixed = TRUE)
  expect_warning(.unread_warning("x", "HTTP 403", "Dryad"), "Dryad answered HTTP 403", fixed = TRUE)

  # every repository function, for a missing record, a refusal, a server error
  # and no answer. Requests are not repeated and do not leave the computer.
  local_mocked_bindings(online = function(...) TRUE)
  withr::local_options(metacheck.repo_info_cache.dir = withr::local_tempdir())
  real_batch <- .batch_query
  local_mocked_bindings(.batch_query = function(..., max_tries) real_batch(..., max_tries = 1))
  uuid <- "0a1b2c3d-1111-4222-8333-444455556666"
  read <- list(
    zenodo = \() zenodo_info("https://zenodo.org/records/8416391"),
    figshare = \() figshare_info("https://doi.org/10.6084/m9.figshare.1008334"),
    fourtu = \() researchdata4tu_info("https://doi.org/10.4121/21257379"),
    dryad = \() dryad_info("https://doi.org/10.5061/dryad.9ghx3ffmz"),
    dataverse = \() dataverse_info("https://doi.org/10.7910/DVN/8KH0GB"),
    mendeley = \() mendeley_info("https://doi.org/10.17632/vjtxybrc28"),
    reshare = \() reshare_info("https://reshare.ukdataservice.ac.uk/854321"),
    dataone = \() dataone_info("https://doi.org/10.18739/A2HM52K9N"),
    ckan = \() ckan_info("https://data.cnra.ca.gov/dataset/statewide-crop-mapping"),
    dspace7_uuid = \() .dspace7_info("conservancy.umn.edu", uuid = uuid),
    dspace7_handle = \() .dspace7_info("conservancy.umn.edu", handle = "11299/208294"),
    psycharchives = \() .psycharchives_info("https://www.psycharchives.org/handle/20.500.12034/17526"),
    fsd = \() .fsd_info("https://services.fsd.tuni.fi/catalogue/FSD2653"),
    ldbase = \() .ldbase_info(paste0("https://ldbase.org/datasets/", uuid))
  )
  errors <- function(answer, connected = TRUE) {
    # a lost connection comes back from .batch_query() as NULL
    if (!connected) local_mocked_bindings(.batch_query = function(...) list(NULL))
    httr2::local_mocked_responses(answer)
    vapply(read, \(f) suppressMessages(suppressWarnings(f()))$error, character(1)) |> unique()
  }
  expect_equal(errors(\(req) httr2::response(404)), "unfound")
  expect_equal(errors(\(req) httr2::response(403)), "HTTP 403")
  expect_equal(errors(\(req) httr2::response(500)), "HTTP 500")
  expect_equal(errors(\(req) stop("no connection"), connected = FALSE), "unreachable")

  cran <- function(status) {
    local_mocked_bindings(.seq_fetch = function(url) list(text = NULL, unreachable = status != 404))
    cran_info("https://CRAN.R-project.org/package=lme4")$error
  }
  expect_equal(cran(404), "unfound")
  expect_equal(cran(403), "unreachable")
  httr2::local_mocked_responses(\(req) httr2::response(403))
  expect_true(.seq_fetch("https://www.ebi.ac.uk/x")$unreachable)
})

test_that("only an answer that says so makes a repository, DOI or registration one that does not exist (#974)", {
  local_mocked_bindings(online = function(...) TRUE)
  withr::local_options(metacheck.repo_info_cache.dir = withr::local_tempdir())
  real_batch <- .batch_query
  local_mocked_bindings(.batch_query = function(..., max_tries) real_batch(..., max_tries = 1))
  gives <- function(status, code) suppressMessages(suppressWarnings(
    httr2::with_mocked_responses(\(req) httr2::response(status), code)))

  # GitHub and GitLab: not listed, and not called invalid
  expect_equal(gives(404, github_tree_files("owner/repo"))$reason, "invalid or inaccessible GitHub repository")
  gh <- gives(403, github_tree_files("owner/repo"))
  expect_true(gh$gated)
  expect_equal(gh$reason, "GitHub answered HTTP 403")
  expect_equal(gives(404, gitlab_tree_files("https://gitlab.com/grp/proj"))$reason,
               "invalid or inaccessible GitLab repository")
  expect_equal(gives(403, gitlab_tree_files("https://gitlab.com/grp/proj"))$reason, "GitLab answered HTTP 403")
  expect_warning(httr2::with_mocked_responses(\(req) httr2::response(503), github_repo("owner/repo")),
                 "github.com answered HTTP 503")
  # a GitLab file list that is refused is not an empty one
  tree <- httr2::with_mocked_responses(
    \(req) if (grepl("/tree", req$url)) httr2::response(403) else httr2::response_json(body = list(default_branch = "main")),
    gitlab_tree_files("https://gitlab.com/grp/proj"))
  expect_true(tree$gated)

  # whether a link exists
  for (type in c("github", "gitlab")) {
    link <- sprintf("https://%s.com/owner/repo", type)
    expect_true(gives(200, .repo_link_exists(link, type)))
    expect_false(gives(404, .repo_link_exists(link, type)))
    expect_true(is.na(gives(503, .repo_link_exists(link, type))))
  }

  # DOIs
  expect_false(gives(404, doi_resolves("10.1038/a")))
  expect_true(is.na(gives(403, doi_resolves("10.1038/a"))))
  expect_equal(gives(404, openalex_doi("10.1038/a"))[[1]]$error, "not found")
  expect_equal(gives(500, openalex_doi("10.1038/a"))[[1]]$error, "HTTP 500")

  # a Figshare project has no record of its own, but its link gets the reason
  project <- "https://figshare.com/projects/some_name/12345"
  expect_equal(gives(403, figshare_info(project))$error, "HTTP 403")
  expect_equal(gives(404, figshare_info(project))$error, "unfound")

  # registries: a page without a registration
  page <- function(text, code) httr2::with_mocked_responses(
    \(req) httr2::response(200, headers = "Content-Type: text/html",
                           body = charToRaw(sprintf("<html><body><p>%s</p></body></html>", text))), code)
  expect_equal(page("Trial not found.", .aea_fetch("AEARCTR-9999999")), "not found on the AEA RCT Registry")
  expect_match(page("Maintenance", .aea_fetch("AEARCTR-9999999")), "without a registration")
  expect_equal(page("No study data for the given DRKS ID \"DRKS99999999\" found.", .drks_fetch("DRKS99999999")), "not found on DRKS")
  expect_match(page("Maintenance", .drks_fetch("DRKS99999999")), "without a registration")
  expect_match(page("Maintenance", .ctis_fetch("2023-599999-99-00")), "could not be read")
  expect_equal(httr2::with_mocked_responses(\(req) httr2::response_json(body = structure(list(), names = character(0))),
                                            .ctis_fetch("2023-599999-99-00")), "not found on CTIS")
})

test_that("a request is not tried again when the service asks for a long wait", {
  withr::local_options(metacheck.max_retry_wait = NULL)
  refusal <- \(wait, host, status = 429) httr2::response(
    status, url = paste0("https://", host, "/x"), headers = list(`Retry-After` = wait))
  again <- \(req, resp) req$policies$retry_is_transient(resp)
  req <- .req_retry(httr2::request("https://example.org"), max_tries = 3)

  # up to 5 minutes is waited out, as is a refusal that names no time
  expect_no_message(expect_true(again(req, refusal("300", "short.example.org"))))
  expect_true(again(req, httr2::response(429)))
  expect_true(again(req, httr2::response(503)))
  expect_false(again(req, httr2::response(404)))

  # longer is not, with one message for each service
  expect_message(expect_false(again(req, refusal("13604", "long.example.org"))),
                 "long.example.org refused a request and asks to wait 3.8 hours", fixed = TRUE)
  expect_no_message(expect_false(again(req, refusal("13604", "long.example.org"))))
  expect_message(again(req, refusal("13604", "other.example.org")), "other.example.org")

  # a time of day instead of a number of seconds
  dated <- httr2::response(429, url = "https://dated.example.org/x", headers = list(
    Date = "Mon, 28 Dec 2026 18:00:00 GMT", `Retry-After` = "Tue, 29 Dec 2026 00:00:00 GMT"))
  expect_message(expect_false(again(req, dated)), "6.0 hours")

  # a rule of its own is kept
  own <- .req_retry(httr2::request("https://example.org"), max_tries = 3,
                    is_transient = \(resp) httr2::resp_status(resp) == 500)
  expect_true(again(own, httr2::response(500)))
  expect_false(again(own, httr2::response(429)))

  # the maximum can be set; a value that is no number of seconds is not used
  withr::local_options(metacheck.max_retry_wait = 20000)
  expect_true(again(req, refusal("13604", "set.example.org")))
  withr::local_options(metacheck.max_retry_wait = "x")
  expect_equal(.max_retry_wait(), 300)
})
