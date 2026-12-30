# a raw RegCheck API result, as returned by GET /api/v1/comparisons/{task_id}
canned_regcheck_result <- list(
  items = list(
    list(
      dimension = "Sample size",
      deviation_judgement = "yes",
      paper_content_summary = "The paper reports 120 participants [PAPER_0001].",
      registration_content_summary = "The registration plans 100 participants [REG_0001].",
      deviation_information = "The paper sample (120) exceeds the preregistered sample (100).",
      paper_content_quotes = "[PAPER_0001] We recruited 120 participants.",
      registration_content_quotes = "[REG_0001] We will collect 100 participants."
    ),
    list(
      dimension = "Hypotheses",
      deviation_judgement = "no",
      paper_content_summary = "H1: condition A > B.",
      registration_content_summary = "H1: condition A > B.",
      deviation_information = "The hypotheses are consistent.",
      paper_content_quotes = "[PAPER_0002] We predicted A > B.",
      registration_content_quotes = "[REG_0002] We predict A > B."
    ),
    list(
      dimension = "Exclusion criteria",
      deviation_judgement = "missing",
      paper_content_summary = "Not described.",
      registration_content_summary = "Exclude RTs under 200 ms.",
      deviation_information = "The paper does not report exclusions, so this cannot be assessed.",
      paper_content_quotes = "",
      registration_content_quotes = "[REG_0003] We will exclude RTs under 200 ms."
    )
  )
)

test_that("regcheck_base_url defaults", {
  withr::local_envvar(REGCHECK_BASE_URL = "")

  # local fork for ollama, hosted app for API clients
  expect_equal(regcheck_base_url("ollama"), "http://localhost:8000")
  expect_match(regcheck_base_url("claude"), "^https://")
  expect_match(regcheck_base_url("openai"), "^https://")

  # an explicit URL always wins, and trailing slashes are stripped
  expect_equal(regcheck_base_url("ollama", "https://my.server/"),
               "https://my.server")
  expect_equal(regcheck_base_url("claude", "http://localhost:9999//"),
               "http://localhost:9999")

  # the env var beats the client default but not an explicit URL
  withr::local_envvar(REGCHECK_BASE_URL = "https://env.server/")
  expect_equal(regcheck_base_url("ollama"), "https://env.server")
  expect_equal(regcheck_base_url("ollama", "https://arg.server"),
               "https://arg.server")
})

test_that("regcheck_compare input validation", {
  # no token for a hosted client that requires one
  withr::local_envvar(REGCHECK_API_TOKEN = "")
  expect_error(regcheck_compare("paper text", "prereg text", client = "openai"),
               "REGCHECK_API_TOKEN")

  withr::local_envvar(REGCHECK_API_TOKEN = "test-token")

  # need exactly one of prereg_text / registration_id
  expect_error(regcheck_compare("paper text"),
               "exactly one")
  expect_error(
    regcheck_compare("paper text", "prereg text",
                     registration_id = "NCT01234567"),
    "exactly one"
  )

  # paper_text must be a non-empty string
  expect_error(regcheck_compare("", "prereg text"), "paper_text")
  expect_error(regcheck_compare(c("a", "b"), "prereg text"), "paper_text")
})

test_that("unknown client gives a friendly error", {
  withr::local_envvar(REGCHECK_API_TOKEN = "tok")
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "gpt5"),
    regexp = "openai|claude|deepseek|qwen",
    ignore.case = TRUE
  )
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "gpt5"),
    regexp = "regcheck",
    ignore.case = TRUE
  )
})

test_that("groq is refused with the name of its replacement", {
  expect_error(regcheck_compare("paper text", "prereg text", client = "groq"),
               "no longer offers \"groq\".*qwen")
})

test_that("missing token for hosted client gives a friendly error", {
  withr::local_envvar(REGCHECK_API_TOKEN = "")
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "openai"),
    regexp = "REGCHECK_API_TOKEN"
  )
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "openai"),
    regexp = "edit_r_environ"
  )
})

test_that("401 for ollama points to regcheck_start_local", {
  withr::local_envvar(REGCHECK_API_TOKEN = "bad-token")
  testthat::local_mocked_bindings(
    req_perform = function(...) {
      rlang::abort("HTTP 401 Unauthorized", class = c("httr2_http_401", "httr2_http", "error"))
    },
    .package = "httr2"
  )
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "ollama"),
    regexp = "local RegCheck server rejected"
  )
})

test_that("401 for hosted client points to .Renviron", {
  withr::local_envvar(REGCHECK_API_TOKEN = "bad-token")
  testthat::local_mocked_bindings(
    req_perform = function(...) {
      rlang::abort("HTTP 401 Unauthorized", class = c("httr2_http_401", "httr2_http", "error"))
    },
    .package = "httr2"
  )
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "openai"),
    regexp = "REGCHECK_API_TOKEN"
  )
})

test_that("connection refused for ollama points to regcheck_start_local", {
  withr::local_envvar(REGCHECK_API_TOKEN = "tok")
  testthat::local_mocked_bindings(
    req_perform = function(...) {
      rlang::abort("Could not connect to server", class = c("httr2_failure", "error"))
    },
    .package = "httr2"
  )
  expect_error(
    regcheck_compare("paper text", "prereg text", client = "ollama"),
    regexp = "regcheck_start_local"
  )
})

test_that("regcheck_tidy", {
  tidy <- regcheck_tidy(canned_regcheck_result)

  expect_s3_class(tidy, "data.frame")
  expect_equal(nrow(tidy), 3)
  expect_equal(names(tidy), c(
    "dimension", "deviation_judgement", "paper_summary", "prereg_summary",
    "deviation_information", "paper_quotes", "prereg_quotes"
  ))
  expect_equal(tidy$dimension,
               c("Sample size", "Hypotheses", "Exclusion criteria"))
  expect_equal(tidy$deviation_judgement, c("yes", "no", "missing"))

  # missing fields become NA rather than erroring
  partial <- list(items = list(list(dimension = "Sample size")))
  tidy_partial <- regcheck_tidy(partial)
  expect_equal(nrow(tidy_partial), 1)
  expect_true(is.na(tidy_partial$deviation_judgement))

  # empty / absent items give a 0-row data frame with the same columns
  empty <- regcheck_tidy(list(items = list()))
  expect_equal(nrow(empty), 0)
  expect_equal(names(empty), names(tidy))
  expect_equal(nrow(regcheck_tidy(list())), 0)
})

test_that("the key of the public server is never sent to a local server", {
  withr::local_envvar(REGCHECK_API_TOKEN = "rc_live_secret")
  expect_equal(.regcheck_token("ollama"), .regcheck_default_token)
  expect_equal(.regcheck_token("openai"), "rc_live_secret")
  expect_equal(.regcheck_token("ollama", "mine"), "mine")
})

# plays the RegCheck server: keeps the requests and the uploaded texts, and
# answers as GET /status and GET /reports do
regcheck_server <- function(final = "SUCCESS", report = canned_regcheck_result) {
  seen <- new.env()
  seen$polls <- 0
  seen$req_perform <- function(req, ...) {
    path <- httr2::url_parse(req$url)$path
    answer <- if (grepl("/compare$", path)) {
      seen$submit <- req
      fields <- req$body$data
      files <- Filter(\(x) inherits(x, "form_file"), fields)
      seen$texts <- lapply(files, \(x) paste(readLines(x$path, encoding = "UTF-8"), collapse = "\n"))
      seen$fields <- lapply(fields[setdiff(names(fields), names(files))], \(x) {
        if (is.raw(x)) rawToChar(x) else as.character(x)
      })
      list(task_id = "t1", state = "PENDING")
    } else if (grepl("/status/t1$", path)) {
      seen$polls <- seen$polls + 1
      list(state = if (seen$polls < 2) "IN_PROGRESS" else final, status = "the reason",
           processed_dimensions = 1, total_dimensions = 3)
    } else if (grepl("/reports/t1$", path)) {
      list(state = final, result = report)
    } else {
      stop("unexpected address: ", path)
    }
    httr2::response_json(body = answer)
  }
  seen
}

test_that("a comparison goes to the addresses of RegCheck, with the text of the paper", {
  server <- regcheck_server()
  testthat::local_mocked_bindings(req_perform = server$req_perform, .package = "httr2")

  suppressMessages(rc <- regcheck_compare(
    "We tested 150 students, \u03b1 = .05.", "We will test 100 students.",
    client = "openai", api_token = "rc_live_x", poll_interval = 0
  ))
  expect_equal(rc$deviation_judgement, c("yes", "no", "missing"))
  expect_equal(server$polls, 2)

  # the words of the paper reach the server unchanged (they were turned into
  # the code of a PDF file)
  expect_equal(server$texts$paper, "We tested 150 students, \u03b1 = .05.")
  expect_equal(server$texts$preregistration, "We will test 100 students.")
  expect_equal(server$fields$client, "openai")
  expect_equal(server$fields$visibility, "private")
  expect_equal(server$fields$dimension_set, "psychology")
  expect_null(server$fields$dimensions_data)
})

test_that("dimensions of one's own replace the set, and a trial gets the clinical set", {
  server <- regcheck_server()
  testthat::local_mocked_bindings(req_perform = server$req_perform, .package = "httr2")
  own <- data.frame(dimension = "Sample size", definition = "The number of people")
  suppressMessages(regcheck_compare("paper", "prereg", dimensions = own, poll_interval = 0))
  expect_null(server$fields$dimension_set)
  expect_equal(jsonlite::fromJSON(server$fields$dimensions_data), own)

  suppressMessages(regcheck_compare("paper", registration_id = "NCT01234567", poll_interval = 0))
  expect_equal(server$fields$dimension_set, "clinical")
  expect_equal(server$fields$clinical_registration, "yes")
  expect_equal(server$fields$registration_id, "NCT01234567")
  expect_null(server$texts$preregistration)

  suppressMessages(regcheck_compare("paper", "prereg", dimension_set = "economics", poll_interval = 0))
  expect_equal(server$fields$dimension_set, "economics")

  expect_error(regcheck_compare("paper", "prereg", dimensions = data.frame(x = 1)),
               "dimension and definition")
})

test_that("a failed comparison gives the reason", {
  server <- regcheck_server(final = "FAILURE")
  testthat::local_mocked_bindings(req_perform = server$req_perform, .package = "httr2")
  expect_error(
    suppressMessages(regcheck_compare("paper", "prereg", poll_interval = 0)),
    "RegCheck comparison failed: the reason"
  )
})

test_that("a server without the address gives a friendly error", {
  testthat::local_mocked_bindings(
    req_perform = function(...) {
      rlang::abort("HTTP 404 Not Found.", class = c("httr2_http_404", "httr2_http", "error"))
    },
    .package = "httr2"
  )
  expect_error(regcheck_compare("paper", "prereg", client = "openai", api_token = "x"),
               "newer version of metacheck")
  expect_error(regcheck_compare("paper", "prereg"), "regcheck_start_local")
})

test_that(".regcheck_error_body gives RegCheck's explanation", {
  expect_equal(
    .regcheck_error_body(httr2::response_json(400, body = list(detail = "Paper upload is required"))),
    "Paper upload is required"
  )
  expect_null(.regcheck_error_body(httr2::response(500)))
})

test_that(".regcheck_ollama_models checks and chooses the models", {
  ollama <- data.frame(
    id = c("glm-ocr", "small", "big", "bge-m3"),
    capabilities = c("completion,vision", "completion", "completion,tools", "embedding"),
    size = c(9, 1, 5, 2)
  )
  local_mocked_bindings(models_ollama = function(...) ollama, .package = "ellmer")

  # not a model that only reads images, however large
  expect_message(m <- .regcheck_ollama_models("http://x"), "Auto-selected")
  expect_equal(m, list(model = "big", embedding_model = "bge-m3"))
  expect_equal(suppressMessages(.regcheck_ollama_models("http://x", "small:latest"))$model,
               "small:latest")
  expect_error(.regcheck_ollama_models("http://x", "absent"), "ollama pull absent")

  ollama <- rbind(ollama, data.frame(id = "nomic-embed-text-v2-moe",
                                     capabilities = "embedding", size = 1))
  expect_equal(suppressMessages(.regcheck_ollama_models("http://x"))$embedding_model,
               "nomic-embed-text-v2-moe")

  ollama <- ollama[ollama$capabilities != "embedding", ]
  expect_error(suppressMessages(.regcheck_ollama_models("http://x")),
               "ollama pull nomic-embed-text-v2-moe")
  ollama <- ollama[ollama$id == "glm-ocr", ]
  expect_error(.regcheck_ollama_models("http://x"), "No language model")
  ollama <- ollama[0, ]
  expect_error(.regcheck_ollama_models("http://x"), "not running at http://x")
})
