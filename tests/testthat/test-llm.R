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

test_that("llm() asks again when Ollama stops an answer that repeats itself (#956)", {
  repeat_error <- function() {
    e <- simpleError("HTTP 500 Internal Server Error.")
    e$resp <- httr2::response(
      status_code = 500, headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"error":{"message":"prediction aborted, token repeat limit reached"}}'))
    e
  }
  expect_true(.llm_json_retryable(repeat_error()))
  # one failed answer, not a server that does not work
  expect_false(.llm_is_systemic_error(repeat_error()))
  # another HTTP 500 still is, and is not asked again
  other <- simpleError("HTTP 500 Internal Server Error.")
  other$resp <- httr2::response(status_code = 500, body = charToRaw("out of memory"))
  expect_true(.llm_is_systemic_error(other))
  expect_false(.llm_json_retryable(other))

  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_options(metacheck.llm.cache = FALSE)
  withr::local_envvar(GROQ_API_KEY = "x")
  .llm_systemic_notice$reset()
  withr::defer(.llm_systemic_notice$reset())
  type <- ellmer::type_object(a = ellmer::type_string())
  attempts <- 0
  fails <- 2
  local_mocked_bindings(chat = function(...) list(
    chat_structured = function(...) {
      attempts <<- attempts + 1
      if (attempts <= fails) stop(repeat_error())
      list(a = "answer")
    }), .package = "ellmer")
  r <- llm("text", "system", type = type, model = "groq/x")
  expect_equal(attempts, 3)
  expect_equal(r$a, "answer")

  # at most five attempts, and no message that the model is unavailable
  attempts <- 0
  fails <- Inf
  expect_no_message(
    r <- suppressWarnings(llm("text", "system", type = type, model = "groq/x")),
    message = "LLM appears unavailable")
  expect_equal(attempts, 5)
  expect_true(r$.error)
  expect_match(r$.error_msg, "token repeat limit reached", fixed = TRUE)
})

test_that("llm(max_chars) limits the text fields of an Ollama answer (#956)", {
  type <- ellmer::type_object(
    found = ellmer::type_array(ellmer::type_object(
      name = ellmer::type_string("a name", required = FALSE),
      n = ellmer::type_number(),
      kind = ellmer::type_enum(c("a", "b"))
    )),
    note = ellmer::type_string()
  )
  expect_equal(.llm_string_limits(type, 100), list(properties = list(
    found = list(items = list(properties = list(name = list(maxLength = 100L)))),
    note = list(maxLength = 100L)
  )))
  expect_null(.llm_string_limits(ellmer::type_object(n = ellmer::type_number()), 100))

  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_options(metacheck.llm.cache = FALSE)
  expect_error(llm("text", "system", type = type, model = "groq/x", max_chars = bad_arg))
  expect_error(llm("text", "system", type = type, model = "groq/x", max_chars = "a"), "max_chars")
  expect_error(llm("text", "system", type = type, model = "groq/x", max_chars = 0), "max_chars")

  # what is sent: a limit for Ollama, none for another provider
  withr::local_envvar(OLLAMA_BASE_URL = "http://127.0.0.1:1", GROQ_API_KEY = "x")
  sent <- list()
  fake <- function(...) {
    sent <<- list(...)$api_args
    list(chat_structured = function(...) list(note = "x"))
  }
  local_mocked_bindings(
    chat = fake, chat_vllm = fake,
    models_ollama = function(...) data.frame(id = "gpt-oss:120b"), .package = "ellmer")
  local_mocked_bindings(
    req_perform = function(...) httr2::response(status_code = 200), .package = "httr2")
  r <- llm("text", "system", type = type, model = "ollama/gpt-oss:120b", max_chars = 100)
  expect_equal(r$note, "x")
  expect_equal(sent$response_format$json_schema$schema, .llm_string_limits(type, 100))
  expect_equal(sent$reasoning_effort, "low")
  llm("text", "system", type = type, model = "ollama/gpt-oss:120b")
  expect_null(sent$response_format)
  llm("text", "system", type = type, model = "groq/gpt-oss-120b", max_chars = 100)
  expect_null(sent$response_format)
})
