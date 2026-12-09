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
