test_that("convert_bibr selfhosted backend", {
  expect_true(is.function(metacheck::convert_bibr))
  expect_no_error(helplist <- help(convert_bibr, metacheck))

  expect_error(convert_bibr(bad_arg))

  skip_api("localhost:8000")
  skip_if_quick()
  skip_if_not(.bibr_isalive("http://localhost:8000", error = FALSE), message = "bibr local host not available")

  # pdf
  file_name <- "to_err_is_human.pdf"
  file_path <- system.file("demo", file_name, package = "metacheck")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "selfhosted")
  expect_match(json_path, "to_err_is_human\\.json")
  expect_true(file.exists(json_path) |> all())
  pdf <- .read_bibr(json_path)
  expect_equal(pdf$info$file_name, file_name)
  expect_match(pdf$paper_id, "^[a-f0-9]{16}$")

  # docx
  file_name <- "to_err_is_human.docx"
  file_path <- system.file("demo", file_name, package = "metacheck")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "selfhosted")
  expect_true(file.exists(json_path) |> all())
  expect_match(json_path, "to_err_is_human\\.json")
  docx <- .read_bibr(json_path)
  expect_equal(docx$info$file_name, file_name)
  expect_match(docx$paper_id, "^[a-f0-9]{16}$")

  # doc
  file_name <- "to_err_is_human.doc"
  file_path <- system.file("demo", file_name, package = "metacheck")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "selfhosted")
  expect_true(file.exists(json_path) |> all())
  expect_match(json_path, "to_err_is_human\\.json")
  doc <- .read_bibr(json_path)
  expect_equal(doc$info$file_name, file_name)
  expect_match(doc$paper_id, "^[a-f0-9]{16}$")

  # multiple files
  file_name <- c("preprint.pdf", "published.pdf")
  file_path <- c(test_path("fixtures", "formats", file_name))
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "selfhosted")
  expect_match(json_path[[1]], "preprint\\.json")
  expect_match(json_path[[2]], "published\\.json")
  expect_true(file.exists(json_path) |> all())

})

test_that("convert_bibr selfhosted sends include_figures in request", {
  file_path <- demofile("pdf")

  captured_body <- NULL
  httr2::local_mocked_responses(function(req) {
    captured_body <<- req$body$data
    httr2::response_json(body = list(status = "ok"))
  })

  save_path <- withr::local_tempdir()
  tryCatch(
    convert_bibr(file_path, save_path, backend = "selfhosted",
                 include_figures = TRUE),
    error = function(e) NULL
  )
  expect_equal(captured_body$include_figures, "true")

  captured_body <- NULL
  tryCatch(
    convert_bibr(file_path, save_path, backend = "selfhosted",
                 include_figures = FALSE),
    error = function(e) NULL
  )
  expect_equal(captured_body$include_figures, "false")
})

test_that("convert_bibr selfhosted sends page params in request", {
  file_path <- demofile("pdf")

  captured_body <- NULL
  httr2::local_mocked_responses(function(req) {
    captured_body <<- req$body$data
    httr2::response_json(body = list(status = "ok"))
  })

  save_path <- withr::local_tempdir()
  tryCatch(
    convert_bibr(file_path, save_path, backend = "selfhosted",
                 start_page = 3, end_page = 10),
    error = function(e) NULL
  )
  # zero-based: start_page 3 -> 2, end_page 10 -> 9
  expect_equal(captured_body$start_page, "2")
  expect_equal(captured_body$end_page, "9")

  # defaults omit page fields entirely
  captured_body <- NULL
  tryCatch(
    convert_bibr(file_path, save_path, backend = "selfhosted",
),
    error = function(e) NULL
  )
  expect_null(captured_body$start_page)
  expect_null(captured_body$end_page)

  # start_page = 1 is default, still omitted
  captured_body <- NULL
  tryCatch(
    convert_bibr(file_path, save_path, backend = "selfhosted",
                 start_page = 1, end_page = 5),
    error = function(e) NULL
  )
  expect_null(captured_body$start_page)
  expect_equal(captured_body$end_page, "4")
})


test_that("convert_bibr scivrs backend", {
  skip_api(bibr_url)
  skip_if_quick()
  skip_if_not(.bibr_isalive(bibr_url, error = FALSE),
              message = "bibr not available")

  # pdf
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "scivrs")
  expect_match(json_path, "to_err_is_human\\.json")
  expect_true(file.exists(json_path) |> all())
  pdf <- .read_bibr(json_path)
  expect_equal(pdf$info$file_name, basename(file_path))
  #expect_match(pdf$paper_id, "^[a-f0-9]{16}$")

  # docx
  file_path <- demofile("docx")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "scivrs")
  expect_true(file.exists(json_path) |> all())
  expect_match(json_path, "to_err_is_human\\.json")
  docx <- .read_bibr(json_path)
  expect_equal(docx$info$file_name, basename(file_path))
  #expect_match(docx$paper_id, "^[a-f0-9]{16}$")

  # doc
  file_path <- demofile("doc")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "scivrs")
  expect_true(file.exists(json_path) |> all())
  expect_match(json_path, "to_err_is_human\\.json")
  doc <- .read_bibr(json_path)
  expect_equal(doc$info$file_name, basename(file_path))
  #expect_match(doc$paper_id, "^[a-f0-9]{16}$")

  # multiple files
  file_name <- c("preprint.pdf", "published.pdf")
  file_path <- test_path("fixtures", "formats", file_name)
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "scivrs")
  expect_match(json_path[[1]], "preprint\\.json")
  expect_match(json_path[[2]], "published\\.json")
  expect_true(file.exists(json_path) |> all())

})

test_that("convert_bibr scivrs sends include_figures in request", {
  skip_if_quick()

  file_path <- demofile("pdf")

  captured_body <- NULL
  httr2::local_mocked_responses(function(req) {
    if (!is.null(req$body$data)) {
      captured_body <<- req$body$data
    }
    if (grepl("/jobs$", req$url)) {
      httr2::response_json(body = list(job_id = "test-job"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(text = "mock"))
    } else {
      httr2::response_json(body = list(status = "complete"))
    }
  })

  save_path <- withr::local_tempdir()
  withr::local_envvar(SCIVRS_API_KEY = "sv_test_key")
  tryCatch(
    convert_bibr(file_path, save_path, backend = "scivrs", include_figures = TRUE),
    error = function(e) NULL
  )
  expect_equal(captured_body$include_figures, "true")

  captured_body <- NULL
  tryCatch(
    convert_bibr(file_path, save_path, backend = "scivrs", include_figures = FALSE),
    error = function(e) NULL
  )
  expect_equal(captured_body$include_figures, "false")
})

test_that("convert_bibr scivrs sends page params in request", {
  file_path <- demofile("pdf")

  captured_body <- NULL
  httr2::local_mocked_responses(function(req) {
    if (!is.null(req$body$data)) {
      captured_body <<- req$body$data
    }
    if (grepl("/jobs$", req$url)) {
      httr2::response_json(body = list(job_id = "test-job"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(text = "mock"))
    } else {
      httr2::response_json(body = list(status = "complete"))
    }
  })

  save_path <- withr::local_tempdir()
  withr::local_envvar(SCIVRS_API_KEY = "sv_test_key")
  tryCatch(
    convert_bibr(file_path, save_path, backend = "scivrs",
                 start_page = 2, end_page = 5),
    error = function(e) NULL
  )
  # zero-based: start_page 2 -> 1, end_page 5 -> 4
  expect_equal(captured_body$start_page, "1")
  expect_equal(captured_body$end_page, "4")

  # defaults omit page fields
  captured_body <- NULL
  tryCatch(
    convert_bibr(file_path, save_path, backend = "scivrs"),
    error = function(e) NULL
  )
  expect_null(captured_body$start_page)
  expect_null(captured_body$end_page)
})

test_that("an empty address variable counts as not set", {
  # Linux keeps a variable set to "" (Windows removes it), so
  # Sys.getenv(x, default) gave "" there and no request could be made
  surf_url <- "https://metacheckserve.metacheck.src.surf-hosted.nl/api"
  withr::local_envvar(SURF_API_URL = "")
  expect_equal(metacheck:::.surf_api_url(), surf_url)
  withr::local_envvar(SURF_API_URL = "https://example.org/api")
  expect_equal(metacheck:::.surf_api_url(), "https://example.org/api")
})

test_that("convert_bibr auto-detects backend", {
  withr::local_envvar(
    SCIVRS_API_KEY = "", BIBR_API_URL = "", SURF_API_URL = "",
    BIBR_URL = "", BIBR_API_KEY = ""
  )

  # match the default URLs resolved inside convert_bibr()
  surf_url <- "https://metacheckserve.metacheck.src.surf-hosted.nl/api"
  scivrs_url <- "https://platform.metacheck.app"
  selfhosted_url <- "http://localhost:8000"

  captured_url <- NULL
  httr2::local_mocked_responses(function(req) {
    captured_url <<- req$url
    if (grepl("/jobs$", req$url)) {
      httr2::response_json(body = list(job_id = "test-job"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(text = "mock"))
    } else {
      httr2::response_json(body = list(status = "complete"))
    }
  })
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()

  # no key or bibr address set -> surf
  tryCatch(convert_bibr(file_path, save_path), error = function(e) NULL)
  expect_equal(captured_url, paste0(surf_url, "/convert"))

  # SURF_API_URL set -> surf at that address
  withr::local_envvar(SURF_API_URL = "https://surf.example.org/api")
  captured_url <- NULL
  tryCatch(convert_bibr(file_path, save_path), error = function(e) NULL)
  expect_equal(captured_url, "https://surf.example.org/api/convert")

  # BIBR_API_URL set -> selfhosted (no auth needed)
  withr::local_envvar(BIBR_API_URL = selfhosted_url)
  captured_url <- NULL
  tryCatch(convert_bibr(file_path, save_path), error = function(e) NULL)
  expect_true(startsWith(captured_url, selfhosted_url))

  # explicit api_url -> selfhosted, as convert() passes for a local bibr
  withr::local_envvar(BIBR_API_URL = "")
  captured_url <- NULL
  tryCatch(convert_bibr(file_path, save_path, api_url = "http://localhost:8001"),
           error = function(e) NULL)
  expect_true(startsWith(captured_url, "http://localhost:8001/papers/extract"))

  # SCIVRS_API_KEY set -> scivrs
  withr::local_envvar(SCIVRS_API_KEY = "sv_test")
  captured_url <- NULL
  tryCatch(convert_bibr(file_path, save_path), error = function(e) NULL)
  expect_true(startsWith(captured_url, scivrs_url))

  # explicit api_key -> scivrs
  withr::local_envvar(SCIVRS_API_KEY = "")
  captured_url <- NULL
  tryCatch(
    convert_bibr(file_path, save_path, api_key = "sv_explicit"),
    error = function(e) NULL
  )
  expect_true(startsWith(captured_url, scivrs_url))
})

test_that("convert_bibr surf backend sends the PDF to /convert", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()

  captured <- NULL
  httr2::local_mocked_responses(function(req) {
    captured <<- req
    httr2::response(
      status_code = 200,
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"paper_id":"abc","source":{"file_name":"input.pdf"},"metadata":{"title":"T"}}')
    )
  })

  json_path <- convert_bibr(file_path, save_path, backend = "surf",
                            api_url = "https://surf.example.org/api")
  expect_equal(captured$url, "https://surf.example.org/api/convert")
  expect_equal(httr2::req_get_method(captured), "POST")
  expect_named(captured$body$data, "file")
  # no key is sent
  expect_null(captured$headers$Authorization)

  # saved under the PDF's name, with the PDF's own name in the JSON
  # (the server calls every upload input.pdf)
  expect_equal(json_path, file.path(save_path, "to_err_is_human.json"))
  json <- jsonlite::read_json(json_path)
  expect_equal(json$source$file_name, "to_err_is_human.pdf")
  expect_equal(json$metadata$title, "T")

  # page and figure settings are not used, and say so
  expect_warning(
    convert_bibr(file_path, save_path, backend = "surf", start_page = 2),
    "not used"
  )
  expect_warning(
    convert_bibr(file_path, save_path, backend = "surf", include_figures = TRUE),
    "not used"
  )
})

test_that("convert_bibr surf backend errors", {
  save_path <- withr::local_tempdir()

  # only PDFs, refused before anything is sent
  httr2::local_mocked_responses(function(req) stop("nothing should be sent"))
  expect_error(convert_bibr(demofile("docx"), save_path, backend = "surf"),
               "converts only PDF files")

  # the server's reason is passed on
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 422,
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"error":"bibr could not read the PDF"}')
    )
  })
  expect_error(convert_bibr(demofile("pdf"), save_path, backend = "surf"),
               "HTTP 422.*bibr could not read the PDF")

  # an answer without JSON gives the HTTP status
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 503)
  })
  expect_error(convert_bibr(demofile("pdf"), save_path, backend = "surf"),
               "HTTP 503")
})

test_that("convert_bibr surf backend converts", {
  surf_url <- "https://metacheckserve.metacheck.src.surf-hosted.nl/api"
  skip_api(paste0(surf_url, "/health"))
  skip_if_quick()

  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  json_path <- convert_bibr(file_path, save_path, backend = "surf")
  expect_match(json_path, "to_err_is_human\\.json")
  expect_true(file.exists(json_path))
})

test_that(".bibr_isalive", {
  expect_true(is.function(metacheck:::.bibr_isalive))

  expect_error(.bibr_isalive())

  # not a url
  api_url <- "bibr"
  expect_error(.bibr_isalive(api_url))
  expect_false(.bibr_isalive(api_url, error = FALSE))

  # url, not bibr
  api_url <- "https://google.com"
  expect_error(.bibr_isalive(api_url))
  expect_false(.bibr_isalive(api_url, error = FALSE))

  # TODO: mock this
  skip_api(bibr_url)

  api_url <- bibr_url
  alive <- .bibr_isalive(api_url, error = FALSE)
  expect_in(alive, c(TRUE, FALSE))

  # wrong API key
  api_key <- "XXX"
  expect_error(.bibr_isalive(api_url, api_key),
               "API key is not valid")
  alive <- .bibr_isalive(api_url, api_key, error = FALSE)
  expect_false(alive)
})


test_that("format_bib_authors", {
  expect_true(is.function(metacheck::format_bib_authors))
  expect_no_error(helplist <- help(format_bib_authors, metacheck))

  expect_error(format_bib_authors(bad_arg))

  # NULL
  authors <- NULL
  obs <- format_bib_authors(authors)
  exp <- NA_character_
  expect_equal(obs, exp)

  # empty df
  authors <- data.frame(given = character(0),
                        family = character(0))
  obs <- format_bib_authors(authors)
  exp <- NA_character_
  expect_equal(obs, exp)

  # 1 df
  authors <- data.frame(given = c("Alice H.", "Wendy"),
                        family = c("Eagly", "Wood"))
  obs <- format_bib_authors(authors)
  exp <- "Eagly, Alice H.; Wood, Wendy"
  expect_equal(obs, exp)

  # list of dfs
  authors <- list(
    data.frame(given = c("Alice H.", "Wendy"),
               family = c("Eagly", "Wood")),
    data.frame(given = "Lisa",
               family = "DeBruine")
  )
  obs <- format_bib_authors(authors)
  exp <- c("Eagly, Alice H.; Wood, Wendy",
           "DeBruine, Lisa")
  expect_equal(obs, exp)

  # character vector
  authors <- c("DeBruine, L", "Lakens, D")
  obs <- format_bib_authors(authors)
  exp <- c("DeBruine, L; Lakens, D")
  expect_equal(obs, exp)

  # list of character vectors
  authors <- list(
    c("DeBruine, L", "Lakens, D"),
    "Werner, J"
  )
  obs <- format_bib_authors(authors)
  exp <- c("DeBruine, L; Lakens, D", "Werner, J")
  expect_equal(obs, exp)
})


test_that("convert_bibr selfhosted sends the bearer token and timeout (#490)", {
  file_path <- demofile("pdf")
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    seen$auth <<- !is.null(req$headers$Authorization)
    seen$timeout <<- req$options$timeout_ms
    httr2::response_json(body = list(status = "ok"))
  })
  save_path <- withr::local_tempdir()

  withr::local_envvar(BIBR_API_KEY = "test-token")
  convert_bibr(file_path, save_path, backend = "selfhosted", timeout = 900)
  expect_true(seen$auth)
  expect_equal(seen$timeout, 900 * 1000)

  seen <- list()
  withr::local_envvar(BIBR_API_KEY = "")
  convert_bibr(file_path, save_path, backend = "selfhosted")
  expect_false(seen$auth)
})

test_that(".bibr_isalive accepts a self-hosted bibr /ready answer (#491)", {
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(
      status = "ready",
      checks = list(ocr = "ok", classifiers = "ok", redis = "ok")
    ))
  })
  expect_true(.bibr_isalive("http://localhost:8000", NULL, error = FALSE))

  # the platform's answer, with a failing bibr check, is still "not ready"
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(status = "ready",
                                     checks = list(bibr = "error")))
  })
  expect_false(.bibr_isalive("http://localhost:8000", NULL, error = FALSE))
})

test_that(".surf_isalive", {
  expect_true(is.function(metacheck:::.surf_isalive))
  api_url <- "https://surf.example.org/api"

  # ready
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(status = "ok", bibr = TRUE))
  })
  expect_true(.surf_isalive(api_url))

  # its bibr is not ready, but it has a GROBID of its own, which its /convert
  # then uses
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(status = "ok", bibr = FALSE, grobid = "local"))
  })
  expect_true(.surf_isalive(api_url))

  # up, but neither its bibr nor a GROBID of its own
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(status = "ok", bibr = FALSE, grobid = "remote"))
  })
  expect_false(.surf_isalive(api_url, error = FALSE))
  expect_error(.surf_isalive(api_url), "bibr is not ready")

  # an error status
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 502)
  })
  expect_false(.surf_isalive(api_url, error = FALSE))
  expect_error(.surf_isalive(api_url), "HTTP 502")

  # not a url
  expect_false(.surf_isalive("surf", error = FALSE))
  expect_error(.surf_isalive("surf"), "Connection to the SURF API failed")
})


test_that("convert_bibr auto-detects bibr backend from BIBR_URL and lone BIBR_API_KEY (D59)", {
  withr::local_envvar(
    SCIVRS_API_KEY = "", BIBR_API_URL = "", SURF_API_URL = "",
    BIBR_URL = "", BIBR_API_KEY = ""
  )
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  local_mocked_bindings(.bibr_sleep = function(seconds) invisible(NULL))

  seen_urls <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "job-auto"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(paper_id = "p1", metadata = list(title = "T")))
    } else if (grepl("/papers/jobs/", req$url)) {
      httr2::response_json(body = list(status = "succeeded"))
    } else if (grepl("/jobs$", req$url)) {
      httr2::response_json(body = list(job_id = "scivrs-1"))
    } else {
      httr2::response_json(body = list(status = "complete"))
    }
  })

  # BIBR_URL -> bibr async job API
  withr::local_envvar(BIBR_URL = "https://bibr.example.org")
  seen_urls <- character(0)
  out <- convert_bibr(file_path, save_path, poll_interval = 0.01)
  expect_true(file.exists(out))
  expect_equal(seen_urls[1], "https://bibr.example.org/papers/jobs")

  # Lone BIBR_API_KEY (no SCIVRS_API_KEY, no explicit api_url) -> bibr on localhost
  withr::local_envvar(BIBR_URL = "", BIBR_API_KEY = "bibr-secret-token")
  seen_urls <- character(0)
  out2 <- convert_bibr(file_path, save_path, poll_interval = 0.01)
  expect_true(file.exists(out2))
  expect_equal(seen_urls[1], "http://localhost:8000/papers/jobs")

  # SCIVRS_API_KEY still wins over BIBR_API_KEY when BIBR_URL is unset
  withr::local_envvar(SCIVRS_API_KEY = "sv_test")
  seen_urls <- character(0)
  tryCatch(convert_bibr(file_path, save_path, poll_interval = 0.01), error = function(e) NULL)
  expect_true(startsWith(seen_urls[1], "https://platform.metacheck.app"))
})


test_that("convert_bibr bibr backend submits, polls through 409, ignores status_url, and saves JSON (D59)", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  slept <- numeric(0)
  local_mocked_bindings(.bibr_sleep = function(seconds) {
    slept <<- c(slept, seconds)
    invisible(NULL)
  })

  requests <- list()
  poll_n <- 0L
  result_n <- 0L
  httr2::local_mocked_responses(function(req) {
    requests[[length(requests) + 1L]] <<- req
    if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(
        status_code = 202,
        body = list(
          job_id = "job/42..safe",
          status = "queued",
          status_url = "https://attacker.example/steal-token"
        )
      )
    } else if (grepl("/result$", req$url)) {
      result_n <<- result_n + 1L
      if (result_n == 1L) {
        httr2::response_json(status_code = 409, body = list(detail = "not ready"))
      } else {
        httr2::response_json(status_code = 200, body = list(paper_id = "ok123", text = "done"))
      }
    } else {
      poll_n <<- poll_n + 1L
      st <- c("queued", "running", "succeeded", "succeeded")[min(poll_n, 4L)]
      httr2::response_json(status_code = 200, body = list(status = st))
    }
  })

  out <- convert_bibr(
    file_path, save_path,
    backend = "bibr",
    api_url = "https://bibr.example.org/api",
    api_key = "tok_1234567890",
    include_figures = TRUE,
    start_page = 2,
    end_page = 5,
    poll_interval = 1
  )

  expect_true(file.exists(out))
  parsed <- jsonlite::read_json(out)
  expect_equal(parsed$paper_id, "ok123")

  # Submission checked: multipart params, bearer auth, redirects disabled
  sub_req <- requests[[1]]
  expect_equal(sub_req$url, "https://bibr.example.org/api/papers/jobs")
  expect_equal(sub_req$body$data$include_figures, "true")
  expect_equal(sub_req$body$data$start_page, "1")
  expect_equal(sub_req$body$data$end_page, "4")
  expect_false(is.null(sub_req$headers$Authorization))
  expect_identical(sub_req$options$followlocation, FALSE)

  # All follow-up requests stay on configured host with URL-encoded job_id
  urls <- vapply(requests, `[[`, character(1), "url")
  expect_false(any(grepl("attacker\\.example", urls)))
  expect_true(any(grepl("job%2F42\\.\\.safe$", urls)))
  expect_true(any(grepl("job%2F42\\.\\.safe/result$", urls)))

  # Backoff grows 1 -> 1.5 -> 2.25
  expect_equal(slept, c(1, 1.5, 2.25))
})


test_that("convert_bibr bibr backend enforces bearer-token transport policy and poll_interval (D59)", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) stop("must fail before network"))

  # Plain HTTP to remote host with token refused
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "http://bibr.example.org", api_key = "secret_token_value"),
    "Refusing to send the bibr API token over plain http"
  )
  # *.localhost also refused
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "http://evil.localhost:8000", api_key = "secret_token_value"),
    "Refusing to send the bibr API token over plain http"
  )
  # Selfhosted keeps allowing plain HTTP on internal LAN/Docker networks with a token
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(paper_id = "sh"))
  })
  expect_true(file.exists(convert_bibr(
    file_path, save_path, backend = "selfhosted",
    api_url = "http://remote.example.org:8000", api_key = "secret_token_value"
  )))
  httr2::local_mocked_responses(function(req) stop("must fail before network"))
  # Non-http(s) URL refused
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr", api_url = "ftp://bibr.example.org"),
    "must start with http:// or https://"
  )
  # Invalid numeric retry/timeout bounds refused
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", max_retries = Inf),
    "max_retries must be a finite"
  )
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", max_retries = NA_real_),
    "max_retries must be a finite"
  )
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", timeout = 0),
    "timeout must be a finite positive"
  )
  # Non-positive or infinite poll_interval refused
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", poll_interval = 0),
    "poll_interval must be a positive number"
  )
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", poll_interval = Inf),
    "poll_interval must be a positive number"
  )

  # Loopback plain HTTP (127.0.0.1 and [::1]) allowed with token
  httr2::local_mocked_responses(function(req) {
    if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "lb1"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(paper_id = "lb"))
    } else {
      httr2::response_json(body = list(status = "succeeded"))
    }
  })
  expect_true(file.exists(convert_bibr(
    file_path, save_path, backend = "bibr",
    api_url = "http://127.0.0.1:8000", api_key = "local_tok", poll_interval = 0.01
  )))
  expect_true(file.exists(convert_bibr(
    file_path, save_path, backend = "bibr",
    api_url = "http://[::1]:8000", api_key = "local_tok", poll_interval = 0.01
  )))

  # .bibr_isalive withholds bearer token over non-loopback plain http
  seen_auth <- NA
  httr2::local_mocked_responses(function(req) {
    seen_auth <<- !is.null(req$headers$Authorization)
    httr2::response_json(status_code = 200, body = list(status = "ready"))
  })
  expect_true(.bibr_isalive("http://remote.example.org:8000", api_key = "secret_tok", error = FALSE))
  expect_false(seen_auth)
})

test_that("BIBR_API_URL + BIBR_API_KEY preserves selfhosted auto-detection, api_key='' suppresses batch token, and redaction runs before truncation", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()

  # 1. Documented self-hosted setup (BIBR_API_URL + BIBR_API_KEY, no BIBR_URL) -> selfhosted (/papers/extract)
  seen_url <- NULL
  withr::local_envvar(
    BIBR_URL = "",
    BIBR_API_URL = "http://selfhosted.internal:8000",
    BIBR_API_KEY = "my-selfhosted-token",
    SCIVRS_API_KEY = ""
  )
  httr2::local_mocked_responses(function(req) {
    seen_url <<- req$url
    httr2::response_json(body = list(paper_id = "ok"))
  })
  convert_bibr(file_path, save_path)
  expect_true(startsWith(seen_url, "http://selfhosted.internal:8000/papers/extract"))

  # 2. Explicit api_key = "" suppresses BIBR_API_KEY across all files in a batch
  seen_auth <- logical(0)
  d_in <- withr::local_tempdir()
  file.copy(file_path, file.path(d_in, "a.pdf"))
  file.copy(file_path, file.path(d_in, "b.pdf"))
  httr2::local_mocked_responses(function(req) {
    seen_auth <<- c(seen_auth, !is.null(req$headers$Authorization))
    httr2::response_json(body = list(paper_id = "ok"))
  })
  convert_bibr(d_in, save_path, backend = "selfhosted", api_key = "")
  expect_equal(seen_auth, c(FALSE, FALSE))

  # 3. Secret straddling 300-char detail limit is redacted before truncation,
  #    and submission-failure echo is redacted too.
  tok <- "SECRET_TOKEN_XYZ_12345"
  long_detail <- paste0(strrep("x", 290), tok, "tail")
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(status_code = 500, body = list(detail = long_detail))
  })
  err1 <- tryCatch(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", api_key = tok),
    error = function(e) conditionMessage(e)
  )
  expect_false(grepl("SECRET_TOKEN", err1, fixed = TRUE))

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200, body = charToRaw(paste0("oops ", tok)))
  })
  err2 <- tryCatch(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", api_key = tok),
    error = function(e) conditionMessage(e)
  )
  expect_false(grepl("SECRET_TOKEN", err2, fixed = TRUE))

  # 4. 429 retries exhausted on short Retry-After reports retries exhausted (not wait too long)
  local_mocked_bindings(.bibr_sleep = function(s) NULL, .package = "metacheck")
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 429, headers = list("Retry-After" = "1"))
  })
  err3 <- tryCatch(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", max_retries = 1, max_retry_wait = 60),
    error = function(e) conditionMessage(e)
  )
  expect_match(err3, "allowed number of retries", fixed = TRUE)
  expect_false(grepl("more than metacheck will", err3, fixed = TRUE))
})


test_that("convert_bibr bibr backend handles 429 Retry-After, redirects, token redaction, and 401 batch abort (D59)", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  slept <- numeric(0)
  local_mocked_bindings(.bibr_sleep = function(seconds) {
    slept <<- c(slept, seconds)
    invisible(NULL)
  })

  # 429 Retry-After within budget succeeds on retry
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (calls == 1L) {
      httr2::response(status_code = 429, headers = list(`Retry-After` = "3"))
    } else if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "r1"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(paper_id = "retried"))
    } else {
      httr2::response_json(body = list(status = "succeeded"))
    }
  })
  out <- convert_bibr(file_path, save_path, backend = "bibr",
                      api_url = "https://bibr.example.org", poll_interval = 0.5)
  expect_true(file.exists(out))
  expect_equal(slept, 3)

  # 429 Retry-After exceeding max_retry_wait fails immediately without sleeping
  slept <- numeric(0)
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 429, headers = list(`Retry-After` = "300"))
  })
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", max_retry_wait = 60),
    "HTTP 429.*300 s"
  )
  expect_length(slept, 0L)

  # Redirect refused cleanly without following
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 307, headers = list(Location = "https://other.example/papers/jobs"))
  })
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", api_key = "tok_secret_1234"),
    "redirected.*other\\.example.*does not follow redirects"
  )

  # Token echoed in server error detail is redacted
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(
      status_code = 401,
      body = list(detail = "Invalid token tok_secret_1234 supplied")
    )
  })
  err <- tryCatch(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", api_key = "tok_secret_1234"),
    error = function(e) e
  )
  expect_s3_class(err, "metacheck_bibr_auth_error")
  expect_match(conditionMessage(err), "\\*\\*\\*")
  expect_false(grepl("tok_secret_1234", conditionMessage(err), fixed = TRUE))

  # Multi-file batch aborts on first 401 rather than hitting server for every file
  n_reqs <- 0L
  httr2::local_mocked_responses(function(req) {
    n_reqs <<- n_reqs + 1L
    httr2::response_json(status_code = 401, body = list(detail = "bad token"))
  })
  expect_error(
    convert_bibr(c(file_path, file_path, file_path), save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", api_key = "tok_bad_12345"),
    "HTTP 401"
  )
  expect_equal(n_reqs, 1L)
})


test_that("convert_bibr bibr backend handles failed jobs and tolerates transient 503 outages (D59)", {
  file_path <- demofile("pdf")
  save_path <- withr::local_tempdir()
  local_mocked_bindings(.bibr_sleep = function(seconds) invisible(NULL))

  # Job failure reports error message and code
  httr2::local_mocked_responses(function(req) {
    if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "fail1"))
    } else {
      httr2::response_json(
        status_code = 200,
        body = list(status = "failed", error = list(message = "Corrupt PDF", error_code = "PARSE_ERR"))
      )
    }
  })
  expect_error(
    convert_bibr(file_path, save_path, backend = "bibr",
                 api_url = "https://bibr.example.org", poll_interval = 1),
    "Job fail1 failed: Corrupt PDF \\(PARSE_ERR\\)"
  )

  # 5 consecutive 503s during polling are tolerated and recover on the 6th
  poll_n <- 0L
  httr2::local_mocked_responses(function(req) {
    if (grepl("/papers/jobs$", req$url)) {
      httr2::response_json(status_code = 202, body = list(job_id = "outage1"))
    } else if (grepl("/result$", req$url)) {
      httr2::response_json(body = list(paper_id = "recovered"))
    } else {
      poll_n <<- poll_n + 1L
      if (poll_n <= 5L) httr2::response(status_code = 503)
      else httr2::response_json(body = list(status = "succeeded"))
    }
  })
  out <- convert_bibr(file_path, save_path, backend = "bibr",
                      api_url = "https://bibr.example.org", poll_interval = 1)
  expect_equal(jsonlite::read_json(out)$paper_id, "recovered")
})
