# tests that don't require a web connections
test_that("llm", {
  expect_true(is.function(metacheck::llm))
  expect_no_error(helplist <- help(llm, metacheck))

  # the checks of the arguments come before any call, but after the model is
  # known: some model is set here, as no LLM key may be in the environment
  # (no call is made, so any name does)
  withr::local_options(metacheck.llm.model = "provider/model")
  llm_use(TRUE)

  expect_error(llm())
  expect_error(llm("hi"))

  # top_p
  params <-  list(top_p = "a")
  expect_error(llm("hi", "repeat this", params = params),
               "`top_p` must be a number",
               fixed = TRUE)
  params <- list(top_p = -3)
  expect_error(llm("hi", "repeat this", params = params),
               "`top_p` must be a number",
               fixed = TRUE)

  llm_use(FALSE)
  expect_error(llm("hi", "repeat this", model = "provider/model"),
               "llm_use(TRUE)",
               fixed = TRUE)

})

test_that("llm fails fast when model is unset or params are malformed", {
  withr::local_options(metacheck.llm.use = TRUE)
  model0 <- llm_model()
  withr::defer(llm_model(model0))

  llm_model(NULL)
  expect_error(
    llm("hi", "repeat this"),
    "No LLM model set",
    fixed = TRUE
  )

  expect_error(
    llm("hi", "repeat this", model = "groq/llama-3.1-8b-instant", params = 1),
    "params must be a named list",
    fixed = TRUE
  )
})

test_that(".llm_error_message surfaces the provider's error body", {
  # A bare "HTTP 400 Bad Request." hides the provider's actual reason (e.g.
  # Groq's oversized-prompt message); when the condition carries the httr2
  # response — directly or via its parent, as ellmer wraps it — the body's
  # error message is appended.
  resp <- httr2::response_json(
    status_code = 400,
    body = list(error = list(message = "Please reduce the length of the messages."))
  )
  e <- simpleError("HTTP 400 Bad Request.")
  e$resp <- resp
  msg <- metacheck:::.llm_error_message(e)
  expect_match(msg, "HTTP 400 Bad Request", fixed = TRUE)
  expect_match(msg, "Please reduce the length of the messages", fixed = TRUE)

  # response on the parent condition (ellmer-style wrapping)
  wrapper <- simpleError("Failed to call chat API.")
  wrapper$parent <- e
  expect_match(metacheck:::.llm_error_message(wrapper),
               "Please reduce the length of the messages", fixed = TRUE)

  # no response attached: the original message comes back unchanged
  plain <- simpleError("boom")
  expect_identical(metacheck:::.llm_error_message(plain), "boom")
})

test_that(".llm_json_retryable catches JSON parse/code-fence failures", {
  e1 <- simpleError("Failed to generate JSON")
  expect_true(metacheck:::.llm_json_retryable(e1))

  e2 <- simpleError(
    "lexical error: invalid char in json text. ```json { \"studies\": [] }"
  )
  expect_true(metacheck:::.llm_json_retryable(e2))

  e3 <- simpleError("HTTP 401 Unauthorized")
  expect_false(metacheck:::.llm_json_retryable(e3))
})

test_that("llm routes vllm/<model> through chat_vllm", {
  withr::local_options(
    metacheck.llm.use = TRUE,
    metacheck.llm.cache = FALSE,
    metacheck.llm.vllm.base_url = "https://example.test/v1"
  )

  called <- FALSE
  seen <- list()
  testthat::local_mocked_bindings(
    chat_vllm = function(model, base_url, credentials,
                         system_prompt, params, ...) {
      called <<- TRUE
      seen$model <<- model
      seen$base_url <<- base_url
      seen$token <<- credentials()
      structure(list(
        chat = function(text, echo = FALSE) "TRUE"
      ), class = "Chat")
    },
    .package = "ellmer"
  )

  withr::local_envvar(VLLM_API_KEY = "test-key")
  out <- llm("hello", "Answer TRUE", model = "vllm/GLM-5.2-NVFP4")

  expect_true(called)
  expect_identical(seen$model, "GLM-5.2-NVFP4")
  expect_identical(seen$base_url, "https://example.test/v1")
  expect_identical(seen$token, "test-key")
  expect_identical(out$answer[[1]], "TRUE")
})

test_that("llm reports clear error when vllm base URL is not configured", {
  withr::local_options(
    metacheck.llm.use = TRUE,
    metacheck.llm.cache = FALSE,
    metacheck.llm.vllm.base_url = NULL
  )

  out <- suppressWarnings(llm("hello", "Answer TRUE", model = "vllm/GLM-5.2-NVFP4"))
  expect_true(out$error[[1]])
  expect_match(out$error_msg[[1]], "metacheck.llm.vllm.base_url", fixed = TRUE)
})

test_that("llm_use", {
  expect_true(is.function(metacheck::llm_use))
  expect_no_error(helplist <- help(llm_use, metacheck))

  expect_error(llm_use("no"))

  obs <- llm_use(TRUE)
  expect_true(obs)
  expect_true(llm_use())

  obs <- llm_use(FALSE)
  expect_false(obs)
  expect_false(llm_use())
})



test_that("llm_model", {
  expect_true(is.function(metacheck::llm_model))
  expect_no_error(helplist <- help(llm_model, metacheck))

  orig_model <- llm_model()

  expect_error(llm_model(T))
  expect_equal(orig_model, llm_model())

  model <- "groq/llama-3.1-8b-instant"
  llm_model(model)
  expect_equal(llm_model(), model)

  llm_model(NULL)
  expect_null(llm_model())

  llm_model(orig_model)
  expect_equal(llm_model(), orig_model)
})

test_that("llm_max_calls", {
  expect_true(is.function(metacheck::llm_max_calls))
  expect_no_error(helplist <- help(llm_max_calls, metacheck))

  model0 <- llm_model()
  withr::defer(llm_model(model0))
  llm_model("groq/llama-3.1-8b-instant")
  withr::defer(llm_use(FALSE))

  n <- getOption("metacheck.llm_max_calls")
  n2 <- llm_max_calls()
  expect_true(is.integer(n))
  expect_true(n > 0)
  expect_equal(n, n2)

  expect_error(llm_max_calls("a"), "n must be a number")
  expect_equal(getOption("metacheck.llm_max_calls"), n)

  expect_warning(llm_max_calls(0), "n must be greater than 0")
  expect_equal(getOption("metacheck.llm_max_calls"), n)

  expect_no_error(llm_max_calls(8))
  expect_equal(getOption("metacheck.llm_max_calls"), 8)

  text <- data.frame(
    text = 1:20,
    id = 1:20
  )
  llm_use(TRUE)
  expect_error(llm(text, "summarise"),
               "This would make 20 calls to the LLM")

  # return to original value
  expect_no_error(llm_max_calls(n))
  expect_equal(llm_max_calls(), n)
})


# https://github.com/scienceverse/metacheck/issues/337 -- these tests used to
# rely on recorded HTTP fixtures under tests/testthat/apis/api.groq.com/,
# which drifted out of sync (a bare "groq" model resolves to whichever model
# ellmer/Groq currently default to -- openai/gpt-oss-20b at the time of this
# fix -- and no fixture was ever recorded for that specific model, so every
# request hashed to "unexpected request" and silently fell through to a real
# network call, or NA on failure). Mocking ellmer::chat() directly (as
# "llm handles an empty structured result without error" below already does
# for the structured path) tests the same llm() logic without depending on
# live network access, a real API key, or fixture files staying in sync with
# whatever Groq's current default model happens to be.

test_that("llm warns on an unrecognised provider", {
  # ellmer rejects an unknown provider before any network call is made, so
  # this needs no mock -- kept in its own test (not inside "llm_use TRUE"
  # below) so an active local_mocked_bindings(chat = ...) elsewhere can never
  # accidentally swallow this real ellmer::chat() dispatch behaviour.
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE)
  expect_warning(x <- llm("hi", "repeat this", model = "not a model"),
               "Can't find provider")
})

test_that("llm_use TRUE", {
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE)

  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat = function(text, echo = FALSE) {
        is_num <- !is.na(suppressWarnings(as.numeric(text)))
        if (is_num) "TRUE" else "FALSE"
      }
    ), class = "Chat"), .package = "ellmer")

  text <- c("hello", "number", "ten", 12)
  system_prompt <- "Is this a number? Answer only 'TRUE' or 'FALSE'"
  is_number <- llm(text, system_prompt, model = "groq/x")
  expect_equal(is_number$text, text)
  expect_equal(is_number$answer[[1]], "FALSE")
  expect_equal(is_number$answer[[4]], "TRUE")

  # duplicates should only generate 1 call per unique text
  call_count <- 0
  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat = function(text, echo = FALSE) {
        call_count <<- call_count + 1
        if (grepl("^[A-Za-z]$", text)) "TRUE" else "FALSE"
      }
    ), class = "Chat"), .package = "ellmer")

  text <- c("A", "A", 1, 1)
  system_prompt <- "Is this a letter A-Z? Answer only 'TRUE' or 'FALSE'"
  is_letter <- llm(text, system_prompt, model = "groq/x")

  expect_equal(is_letter$text, text)
  expect_equal(is_letter$answer[[1]], is_letter$answer[[2]])
  expect_equal(is_letter$answer[[3]], is_letter$answer[[4]])
  expect_equal(call_count, 2) # 4 inputs, 2 unique texts
})


test_that("llm_model_list", {
  expect_true(is.function(metacheck::llm_model_list))
  expect_no_error(helplist <- help(llm_model_list, metacheck))

  expect_error(llm_model_list("notamodel"), "Invalid platform")

  o <- llm_model_list("ollama")
  expect_equal(nrow(o), 2)

  httptest2::without_internet({
    o <- llm_model_list("ollama")
    expect_equal(nrow(o), 0)
  })
}, "mock")

test_that("llm_model_list checks the connection once, not once for each platform (C-12)", {
  n <- 0
  local_mocked_bindings(online = function(...) {
    n <<- n + 1
    FALSE
  })
  m <- llm_model_list(c("groq", "openai", "anthropic"))
  expect_equal(n, 1)
  expect_equal(nrow(m), 0)
})

test_that("llm_model_list lists Gemini models with only GEMINI_API_KEY set (C-13)", {
  local_mocked_bindings(online = function(...) TRUE)
  # stand-ins for ellmer's functions, so no request goes to Google
  local_mocked_bindings(
    models_google_gemini = function(...) data.frame(id = "gemini-test"),
    models_google_vertex = function(...) data.frame(id = "vertex-test"),
    .package = "ellmer"
  )
  platforms <- c("google_gemini", "google_vertex")

  # no key: neither platform is asked
  withr::local_envvar(GOOGLE_API_KEY = "", GEMINI_API_KEY = "")
  expect_equal(nrow(llm_model_list(platforms)), 0)

  # only GEMINI_API_KEY: google_gemini is asked, google_vertex is not
  withr::local_envvar(GEMINI_API_KEY = "test-key")
  m <- llm_model_list(platforms)
  expect_equal(m$platform, "google_gemini")
  expect_equal(m$id, "gemini-test")

  # GOOGLE_API_KEY: both are asked, as before
  withr::local_envvar(GOOGLE_API_KEY = "test-key", GEMINI_API_KEY = "")
  m <- llm_model_list(platforms)
  expect_equal(m$platform, platforms)
})

test_that(".llm_model_list_groq", {
  expect_true(is.function(metacheck:::.llm_model_list_groq))

  expect_error(.llm_model_list_groq(1))

  g1 <- .llm_model_list_groq()
  g2 <- llm_model_list("groq")
  expect_in("platform", names(g2))
  expect_disjoint(names(g1), "platform")
  expect_setequal(g1$id, g2$id)
  expect_true(inherits(g1$created_at, "Date"))
}, "mock")


test_that("gemini", {
  # See the issue-337 note above test-llm.R:205 -- same stale-fixture problem,
  # different provider (Gemini instead of Groq).
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE)

  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat = function(text, echo = FALSE) {
        if (text %in% c("A", "E", "I", "O", "U")) "TRUE" else "FALSE"
      }
    ), class = "Chat"), .package = "ellmer")

  text <- LETTERS[1:2]
  system_prompt <- "Is this a vowel? Answer only 'TRUE' or 'FALSE'."
  model <- "google_gemini"
  obs <- llm(text, system_prompt, model = model)
  expect_equal(unclass(obs$answer),
               as.character(c(T, F)))
})


test_that(".llm_ollama_native", {
  expect_true(is.function(metacheck:::.llm_ollama_native))
  # llm() refuses unless LLM use is switched on. This test used to rely on an
  # earlier test's llm_use(TRUE) still being in force (helper.R's test_that()
  # wrapper delayed that test's cleanup to the end of the file until
  # 2026-10-13), so it switches it on itself.
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))

  text <- "A"
  system_prompt <- "Is this a vowel? Answer only 'TRUE' or 'FALSE'."
  model <- "qwen2.5:3b"
  resp <- .llm_ollama_native(text, system_prompt, model)
  expect_in(resp, c("TRUE", "FALSE"))

  resp2 <- llm(text, system_prompt, model = "ollama/qwen2.5:3b")
  expect_message(resp3 <- llm(text, system_prompt, model = "ollama"), "Using model")

  expect_equal(names(resp2), c("text", "answer"))
  expect_equal(names(resp3), c("text", "answer"))

  expect_error(.llm_ollama_native(text, system_prompt, "notamodel"))

  expect_error(llm(text, system_prompt, model = "ollama/notamodel"),
               "Ollama is installed, but the model notamodel is not available")

  # TODO: test thinking
  # model <- "ollama/smollm:135m"
  # default <- llm(text, system_prompt, model = model)
  # think <- llm(text, system_prompt, model = model, params = list(think = TRUE))
  # nothink <- llm(text, system_prompt, model = model, params = list(think = FALSE))
}, "mock")


# test_that("no internet", {
#   httptest2::without_internet({
#     expect_error(
#       llm("A", "Is this a vowel?", model = "ollama"),
#       "Ollama is not running"
#     )
#   })
# })


test_that(".unnest_result", {
  expect_true(is.function(metacheck:::.unnest_result))

  expect_error(.unnest_result(bad_arg))

  # Structured extraction
  # llm_use(TRUE)
  # chat <- ellmer::chat(
  #   name = "groq/openai/gpt-oss-safeguard-20b",
  #   system_prompt = "Classify the input.",
  #   params = list(temperature = 0)
  # )
  #
  # type <- ellmer::type_object(
  #   n_letters = ellmer::type_integer("How many letters in the input"),
  #   is_number = ellmer::type_boolean("Whether the input is a number")
  # )
  #
  # result <- chat$chat_structured("hello", type = type)

  result <- list(n_letters = 5L, is_number = FALSE)
  df <- .unnest_result(result)
  exp <- data.frame(n_letters = 5, is_number = FALSE)
  expect_equal(df, exp)

  # a field holding a list of values stays one row, as a list column, also
  # when the list is empty or has several values
  df <- .unnest_result(list(is_scale = TRUE, remove = list(), reason = "r"))
  expect_equal(nrow(df), 1)
  expect_true(df$is_scale)
  expect_length(df$remove[[1]], 0)
  df <- .unnest_result(list(is_scale = FALSE, remove = c("a", "b"), reason = NULL))
  expect_equal(nrow(df), 1)
  expect_equal(df$remove[[1]], c("a", "b"))
  expect_true(is.na(df$reason))
})

test_that("llm handles an empty structured result without error", {
  # A wrapped empty array ({variables: []}) unnests to 0 rows; the join must
  # not error and inputs should come back with NA extracted columns.
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE)
  ts <- ellmer::type_object(variables = ellmer::type_array(
    ellmer::type_object(variable_name = ellmer::type_string(),
                        label = ellmer::type_string())))

  # every call empty
  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat_structured = function(text, type) list(variables = list())),
      class = "Chat"), .package = "ellmer")
  res <- llm(text = data.frame(text = c("a", "b")), text_col = "text",
             system_prompt = "x", type = ts, model = "groq/x")
  expect_equal(nrow(res), 2)
  expect_false(any(c("variable_name", "label") %in% names(res)) &&
                 any(!is.na(res$variable_name)))

  # mixed: first input returns a row, second is empty
  n <- 0
  testthat::local_mocked_bindings(
    chat = function(...) structure(list(chat_structured = function(text, type) {
      n <<- n + 1
      if (n == 1) list(variables = list(list(variable_name = "dv", label = "outcome")))
      else list(variables = list())
    }), class = "Chat"), .package = "ellmer")
  res2 <- llm(text = data.frame(text = c("has", "empty")), text_col = "text",
              system_prompt = "x", type = ts, model = "groq/x")
  expect_equal(res2$variable_name, c("dv", NA))
})


test_that(".llm_apply_reasoning switches Qwen 3 reasoning off on Ollama's /v1 too (#494)", {
  withr::local_options(metacheck.llm_reasoning = "low")
  out <- metacheck:::.llm_apply_reasoning(list(), "ollama/qwen3.5:4b")
  expect_false(out$params_list$think)
  expect_identical(out$api_args$reasoning_effort, "none")

  # an explicit caller setting still wins
  out <- metacheck:::.llm_apply_reasoning(list(), "ollama/qwen3.5:4b",
                                          api_args = list(reasoning_effort = "low"))
  expect_identical(out$api_args$reasoning_effort, "low")
})

test_that("llm(): a failed call keeps the other answers; sanitised, numeric and NA texts (U19)", {
  # one failure stopped the whole call (bind_rows of ellmer_output and NA),
  # answers were joined on the sanitised text, numeric text failed at the
  # join, and NA was sent as "NA"
  llm_use(TRUE); llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)
  sent <- character(0)
  local_mocked_bindings(
    chat = function(...) structure(list(
      chat = function(text, echo = FALSE) {
        sent <<- c(sent, text)
        if (grepl("fail", text)) stop("HTTP 500: server error")
        structure(paste("answer to", text), class = c("ellmer_output", "character"))
      }), class = "Chat"), .package = "ellmer")
  txt <- c("first ok", "this will fail", "control\x01char", NA)
  expect_warning(r <- llm(txt, "Say something"), "following rows: 2")
  expect_equal(r$answer, c("answer to first ok", NA, "answer to controlchar", NA))
  expect_false("NA" %in% sent)
  expect_equal(llm(c(1, 2), "Say something")$answer, c("answer to 1", "answer to 2"))
})

test_that("llm(): when every text is NA, every answer is NA (C-2)", {
  # stopped with "object 'structured' not found": the variable was used
  # before it was made
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_options(metacheck.llm.cache = FALSE)
  r <- llm(NA_character_, "Say something", model = "groq/x")
  expect_equal(nrow(r), 1)
  expect_equal(r$answer, NA_character_)

  # with a type, no answer column is added
  type <- ellmer::type_object(a = ellmer::type_string())
  r <- llm(c(NA, NA), "Say something", type = type, model = "groq/x")
  expect_equal(nrow(r), 2)
  expect_null(r$answer)
})

test_that("llm() bounds each request by llm_timeout() and stops retrying after it (tue_datamanager_check#4)", {
  # ellmer's 5-minute default with 3 tries, times 5 attempts, let one answer
  # take over an hour, and a job hung at "Querying LLM"
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_options(metacheck.llm_timeout = 0.5)
  withr::local_envvar(GROQ_API_KEY = "x")
  seen <- c(); attempts <- 0
  fake_chat <- list(
    chat_structured = function(...) {
      attempts <<- attempts + 1
      seen <<- c(seen, getOption("ellmer_timeout_s"))
      Sys.sleep(0.6)
      stop("Failed to generate JSON")
    },
    chat = function(...) "x")
  local_mocked_bindings(chat = function(...) fake_chat, .package = "ellmer")
  suppressWarnings(llm("text", "system", type = ellmer::type_object(a = ellmer::type_string()),
                       model = "groq/llama"))
  expect_equal(attempts, 1)
  expect_equal(unique(seen), 0.5)
})

# A made-up provider for the tests of llm_max_active(): httr2's mocked responses,
# so that ellmer's own code reads the answers. `sent` holds the texts in the order
# they were sent. An answer names its text, so an answer in the wrong row shows.
# By the text: "bad" is refused, "crash" gets a server error, "odd" a reply
# without a body, "cut" is cut off the first time, "long" always and "null"
# before it said anything, "blocked" is stopped by the provider's filter, "none"
# has nothing to report. What "long" and "blocked" said can be read as JSON.
local_fake_provider <- function(env = parent.frame()) {
  log <- new.env()
  log$sent <- character(0)
  withr::local_options(
    metacheck.llm.use = TRUE,
    metacheck.llm.cache = FALSE,
    metacheck.llm.vllm.base_url = "https://example.test/v1",
    .local_envir = env
  )
  withr::local_envvar(VLLM_API_KEY = "x", OLLAMA_BASE_URL = "http://ollama.test",
                      .local_envir = env)
  local_mocked_bindings(models_ollama = \(...) data.frame(id = "m"),
                        .package = "ellmer", .env = env)
  httr2::local_mocked_responses(function(req) {
    body <- req$body$data
    if (is.null(body)) return(httr2::response_json(body = list(version = "0")))
    content <- body$messages[[2]]$content
    text <- if (is.list(content)) content[[1]]$text else content
    first <- !text %in% log$sent
    log$sent <- c(log$sent, text)
    if (grepl("bad", text)) {
      return(httr2::response_json(400, body = list(
        error = list(message = paste("Too long:", text)))))
    }
    if (grepl("crash", text)) return(httr2::response(500))
    if (grepl("odd", text)) return(httr2::response(200))
    answer <- if (is.null(body$response_format)) paste("answer to", text) else
      jsonlite::toJSON(list(items = if (grepl("none", text)) list() else list(
        list(name = text, kind = "a", note = NULL),
        list(name = toupper(text), kind = "b", note = "n"))),
        auto_unbox = TRUE, null = "null")
    if (grepl("cut", text) && first) answer <- substr(answer, 1, 30)
    message <- list(role = "assistant", content = as.character(answer))
    if (grepl("null", text)) message$content <- NULL
    reason <- if (grepl("long|null", text)) "length" else
      if (grepl("blocked", text)) "content_filter" else "stop"
    httr2::response_json(body = list(
      choices = list(list(message = message, finish_reason = reason)),
      message = message, done_reason = reason))
  }, env = env)
  log
}

test_that("llm_max_active", {
  withr::local_options(metacheck.llm_max_active = NULL)
  expect_equal(llm_max_active(), 1)
  expect_equal(llm_max_active(8), 8)
  expect_equal(llm_max_active(), 8)
  expect_error(llm_max_active("a"), "n must be a number")
  expect_warning(llm_max_active(0), "n must be greater than 0")
  expect_equal(llm_max_active(), 8)
})

test_that("the settings for numbers refuse what is not one number", {
  withr::local_options(metacheck.llm_max_active = 8, metacheck.llm_max_calls = 8,
                       metacheck.llm_max_tokens = 8)
  for (setting in list(llm_max_active, llm_max_calls, llm_max_tokens)) {
    for (n in list(NA_integer_, Inf, 1e10, c(2, 4), numeric(0)))
      expect_error(setting(n), "n must be a number")
    expect_equal(setting(), 8)
  }
})

test_that("llm() with several requests at once gives the same rows (#696)", {
  log <- local_fake_provider()
  type <- ellmer::type_object(items = ellmer::type_array(ellmer::type_object(
    name = ellmer::type_string(),
    kind = ellmer::type_enum(c("a", "b")),
    note = ellmer::type_string(required = FALSE))))
  text <- c("t1", "cut", "none", "bad", "null", "long", "blocked", NA, "t1", "t2")
  ask <- function(text, ...) {
    log$sent <- character(0)
    suppressWarnings(llm(text, "List", type = type, model = "vllm/m", ...))
  }

  one <- ask(text)
  expect_equal(log$sent, c("t1", "cut", "cut", "none", "bad", "null", "long",
                           "blocked", "t2"))

  # the first text is asked on its own, the others together; then those
  # without an answer, one at a time
  withr::local_options(metacheck.llm_max_active = 3)
  several <- ask(text)
  expect_equal(several, one)
  expect_equal(log$sent, c("t1", "cut", "none", "bad", "null", "long", "blocked",
                           "t2", "cut", "bad", "null", "long", "blocked"))
  expect_equal(several$items.name[several$text %in% "cut"], c("cut", "CUT"))
  # an answer that was cut off or blocked is not taken for a whole one, also when
  # it can be read
  failed <- c("bad", "null", "long", "blocked")
  expect_equal(several$text[several$.error %in% TRUE], failed)
  expect_match(several$.error_msg[several$text %in% c("null", "long")], "max_tokens")
  expect_match(several$.error_msg[several$text %in% "blocked"], "filtered")
  expect_equal(is.na(several$items.name), several$text %in% c("none", failed, NA))

  # the early answers have no reasoning: one at a time
  reasoning <- ask(c("t1", "cut", "t2"), capture_reasoning = TRUE)
  expect_equal(log$sent, c("t1", "cut", "cut", "t2"))
  expect_true(".reasoning" %in% names(reasoning))
})

test_that("llm() with several requests at once keeps single values as they are (#696)", {
  # a type whose answer is one row, with a missing value, lists with several
  # values, one and none, a choice that is not in the list, a number that is not
  # whole, and an answer that does not fit the type
  answers <- list(
    a = list(n = 3, kind = "b", note = NULL, tags = list("x", "y"), inner = list(p = "q")),
    b = list(n = 2.5, kind = "B", note = "m", tags = list("z"), inner = list(p = "r")),
    c = list(n = 1, kind = "a", note = NULL, tags = NULL, inner = list(p = "s")),
    d = "no object")
  local_fake_provider()
  httr2::local_mocked_responses(function(req) {
    answer <- answers[[req$body$data$messages[[2]]$content[[1]]$text]]
    httr2::response_json(body = list(choices = list(list(message = list(
      role = "assistant",
      content = as.character(jsonlite::toJSON(answer, auto_unbox = TRUE, null = "null")))))))
  })
  type <- ellmer::type_object(
    n = ellmer::type_integer(),
    kind = ellmer::type_enum(c("a", "b")),
    note = ellmer::type_string(required = FALSE),
    tags = ellmer::type_array(ellmer::type_string(), required = FALSE),
    inner = ellmer::type_object(p = ellmer::type_string()))
  ask <- \() suppressWarnings(llm(names(answers), "Describe", type = type, model = "vllm/m"))

  one <- ask()
  # one value next to several in a list of values stopped the whole call
  expect_equal(unclass(one$tags), list(c("x", "y"), "z", NULL, NULL))
  expect_equal(one$n, c(3, 2.5, 1, NA))
  expect_equal(one$kind, c("b", "B", "a", NA))
  expect_equal(one$.error, c(NA, NA, NA, TRUE))
  withr::local_options(metacheck.llm_max_active = 3)
  expect_equal(ask(), one)
})

test_that("llm() with several requests at once uses and fills the cache (#696)", {
  log <- local_fake_provider()
  withr::local_options(metacheck.llm.cache = TRUE, metacheck.llm_max_active = 2,
                       metacheck.cache.dir = withr::local_tempdir())
  llm(c("t2", "t4"), "Say", model = "ollama/m")
  log$sent <- character(0)

  # more texts than fit in one block (10 times llm_max_active())
  text <- c(paste0("t", 1:25), "bad", "t\x013")
  expect_warning(r <- llm(text, "Say", model = "ollama/m"), "following rows: 26")
  # "t\x013" is sent as "t3", which has an answer by then
  expect_setequal(log$sent, setdiff(text, c("t2", "t4", "t\x013")))
  expect_equal(anyDuplicated(setdiff(log$sent, "bad")), 0)
  expect_equal(r$text, text)
  expect_equal(r$answer, c(paste("answer to", text[1:25]), NA, "answer to t3"))

  # every answer was stored
  log$sent <- character(0)
  llm(text[1:25], "Say", model = "ollama/m")
  expect_length(log$sent, 0)
})

test_that("llm() warns when an answer in plain text was cut off (#643, #696)", {
  log <- local_fake_provider()
  for (model in c("vllm/m", "ollama/m")) for (n in c(1, 3)) {
    withr::local_options(metacheck.llm_max_active = n)
    expect_warning(r <- llm(c("t1", "long", "t2"), "Say", model = model),
                   "truncated because it hit the")
    expect_equal(r$answer, paste("answer to", c("t1", "long", "t2")))
  }
})

test_that("llm() with several requests at once: one text that goes wrong (#696)", {
  log <- local_fake_provider()
  withr::local_options(metacheck.llm_max_active = 2)
  withr::defer(.llm_systemic_notice$reset())

  # Ollama's own address: only this text is asked again
  expect_warning(r <- llm(c("t1", "odd", "t2"), "Say", model = "ollama/m"),
                 "following rows: 2")
  expect_equal(log$sent, c("t1", "odd", "t2", "odd"))
  expect_equal(r$answer, c("answer to t1", NA, "answer to t2"))

  # a server error for one text: only this text is asked again, and the next
  # block still goes together ("bad" is sent again after "v1")
  log$sent <- character(0)
  text <- c("t1", "crash", paste0("u", 1:19), "bad", "v1")
  r <- suppressMessages(suppressWarnings(llm(text, "Say", model = "vllm/m")))
  expect_equal(log$sent, c(text[1:21], "crash", "bad", "v1", "bad"))
  expect_equal(which(is.na(r$answer)), c(2, 22))

  # the same for a reply that cannot be read
  log$sent <- character(0)
  text[2] <- "odd"
  expect_warning(r <- llm(text, "Say", model = "vllm/m"), "following rows: 2, 22")
  expect_equal(log$sent, c(text[1:21], "odd", "bad", "v1", "bad"))
  expect_equal(which(is.na(r$answer)), c(2, 22))
})

test_that("llm() goes on one at a time when no text of a block has an answer (#696)", {
  # the server stops working after the first block of 20 texts
  log <- local_fake_provider()
  withr::local_options(metacheck.llm_max_active = 2, metacheck.llm_max_calls = 44)
  withr::defer(.llm_systemic_notice$reset())
  text <- c(paste0("t", 1:21), paste0("crash", 1:23))
  r <- suppressMessages(suppressWarnings(llm(text, "Say", model = "ollama/m")))
  expect_equal(log$sent, c(text[1:41], text[22:44]))
  expect_equal(which(is.na(r$answer)), 22:44)
})

test_that("llm() repeats a refused request only within llm_timeout() (#696)", {
  # httr2 repeats it without end when it has several requests
  withr::local_options(metacheck.llm_timeout = 0.5)
  local_mocked_bindings(.http_perform_parallel = \(reqs, ...) reqs)
  req <- .llm_send_parallel(list(httr2::request("https://example.test")), 2)[[1]]
  again <- req$policies$retry_is_transient
  expect_true(again(httr2::response(429)))
  expect_false(again(httr2::response(500)))
  # nor when the server asks to wait longer: httr2 waited for hours
  expect_false(again(httr2::response(429, headers = list("Retry-After" = "3600"))))
  expect_true(again(httr2::response(429, headers = list("Retry-After" = "0"))))
  Sys.sleep(0.6)
  expect_false(again(httr2::response(429)))
})

test_that("llm() with several requests at once leaves the caller's time limit (#696)", {
  local_fake_provider()
  withr::local_options(metacheck.llm_max_active = 2)
  ask <- \() llm(c("t1", "t2", "t3"), "Say", model = "ollama/m")
  ask() # the first call can be slow
  withr::defer(setTimeLimit())
  setTimeLimit(elapsed = 3, transient = TRUE)
  r <- ask()
  expect_equal(r$answer, paste("answer to", r$text))
  end <- Sys.time() + 5
  expect_error(while (Sys.time() < end) Sys.sleep(0.05))
})

test_that("llm() sees when a structured answer of Claude was cut off (#696)", {
  # Claude can answer through a tool. When the answer is cut off, the part that
  # was ready looks like a whole answer; only the stop reason shows it.
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE,
                       metacheck.llm_max_active = 2)
  withr::local_envvar(ANTHROPIC_API_KEY = "x")
  sent <- character(0)
  httr2::local_mocked_responses(function(req) {
    text <- req$body$data$messages[[1]]$content[[1]]$text
    sent <<- c(sent, text)
    cut <- text == "cut"
    httr2::response_json(body = list(
      content = list(list(type = "tool_use", id = "1", name = "_structured_tool_call",
                          input = list(data = list(items = if (cut) list() else
                            list(list(name = text)))))),
      stop_reason = if (cut) "max_tokens" else "tool_use",
      usage = list(input_tokens = 1, output_tokens = 1)))
  })
  type <- ellmer::type_object(items = ellmer::type_array(ellmer::type_object(
    name = ellmer::type_string())))
  r <- suppressWarnings(llm(c("t1", "cut", "t2"), "List", type = type,
                            model = "anthropic/claude-3-haiku-20240307"))
  expect_equal(sent, c("t1", "cut", "t2", "cut"))
  expect_equal(r$name, c("t1", NA, "t2"))
  expect_equal(r$.error, c(NA, TRUE, NA))
  expect_match(r$.error_msg[2], "max_tokens")
})

test_that("llm() with Ollama: no model named, and a reply without an answer", {
  local_fake_provider()
  # with `think` the name went to ellmer without a model, and every text failed
  r <- suppressMessages(llm("t1", "Say", model = "ollama", params = list(think = TRUE)))
  expect_equal(r$answer, "answer to t1")

  # one such reply stopped the whole call
  for (n in c(1, 2)) {
    withr::local_options(metacheck.llm_max_active = n)
    expect_warning(r <- llm(c("t1", "null", "t2"), "Say", model = "ollama/m"),
                   "following rows: 2")
    expect_equal(r$answer, c("answer to t1", NA, "answer to t2"))
  }
})

test_that("llm() asks one at a time when the server cannot answer (#696)", {
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE,
                       metacheck.llm.vllm.base_url = "https://example.test/v1",
                       metacheck.llm_max_active = 4)
  withr::local_envvar(VLLM_API_KEY = "x")
  withr::defer(.llm_systemic_notice$reset())
  several <- 0
  local_mocked_bindings(.http_perform_parallel = function(...) {
    several <<- several + 1
    list(NULL)
  })
  sent <- 0
  httr2::local_mocked_responses(function(req) {
    sent <<- sent + 1
    httr2::response_json(401, body = list(error = list(message = "wrong key")))
  })
  r <- suppressMessages(suppressWarnings(llm(c("a", "b", "c"), "Say", model = "vllm/m")))
  expect_equal(sent, 3)
  expect_equal(several, 0)
  expect_match(r$error_msg, "wrong key")

  # no request can be made at all
  options(metacheck.llm.vllm.base_url = NULL)
  r <- suppressWarnings(llm(c("a", "b", "c"), "Say", model = "vllm/m"))
  expect_match(r$error_msg, "metacheck.llm.vllm.base_url", fixed = TRUE)
})

test_that("llm() sends Ollama its own name for max_tokens (#643)", {
  # Ollama ignored the limit: it does not know options$max_tokens, and before
  # version 0.40.23 not max_completion_tokens either
  local_mocked_bindings(models_ollama = function(...) data.frame(id = c("m", "gpt-oss:20b")),
                        .package = "ellmer")
  withr::local_options(metacheck.llm.use = TRUE, metacheck.llm.cache = FALSE)
  withr::local_envvar(OLLAMA_BASE_URL = "http://ollama.test")
  sent <- list()
  httr2::local_mocked_responses(function(req) {
    if (is.null(req$body)) return(httr2::response_json(body = list(version = "0")))
    sent[[length(sent) + 1]] <<- req$body$data
    message <- list(role = "assistant", content = "{\"a\": \"x\"}")
    httr2::response_json(body = list(message = message,
                                     choices = list(list(message = message))))
  })
  type <- ellmer::type_object(a = ellmer::type_string())

  llm("t", "Say", model = "ollama/m")
  expect_equal(sent[[1]]$options$num_predict, 4096)
  expect_null(sent[[1]]$options$max_tokens)
  llm("t", "Say", model = "ollama/m", params = list(max_tokens = 50))
  expect_equal(sent[[2]]$options$num_predict, 50)

  r <- llm("t", "Say", type = type, model = "ollama/m",
           params = list(max_tokens = 50))
  expect_equal(sent[[3]]$max_tokens, 50)
  expect_equal(r$a, "x")
  # beside the reasoning setting
  r <- llm("t", "Say", type = type, model = "ollama/gpt-oss:20b")
  expect_equal(sent[[4]]$max_tokens, 4096)
  expect_equal(sent[[4]]$reasoning_effort, "low")

  # several at once on the native route
  sent <- list()
  withr::local_options(metacheck.llm_max_active = 2)
  r <- llm(c("t", "u", "v"), "Say", model = "ollama/m")
  expect_equal(vapply(sent, \(b) b$messages[[2]]$content, ""), c("t", "u", "v"))
  expect_equal(r$answer, rep("{\"a\": \"x\"}", 3))
})
