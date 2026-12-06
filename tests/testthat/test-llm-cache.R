# Offline tests for the on-disk LLM response cache (R/llm-cache.R). No network:
# these exercise key hashing, read/write round-trips, the toggle, and clearing.
# The cache dir is redirected to a tempdir so the user's real cache is untouched.

local_cache_dir <- function(env = parent.frame()) {
  d <- file.path(tempdir(), paste0("llmcache_", as.integer(runif(1, 1, 1e7))))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  withr::local_envvar(METACHECK_LLM_CACHE_DIR = d, .local_envir = env)
  # the folder is used only for the lasting cache, which is off by default
  withr::local_options(metacheck.llm.cache = TRUE, .local_envir = env)
  d
}

test_that("llm_cache() toggles and validates", {
  withr::local_options(metacheck.llm.cache = TRUE)
  expect_true(llm_cache())
  expect_invisible(llm_cache(FALSE))
  expect_false(llm_cache())
  llm_cache(TRUE)
  expect_true(llm_cache())
  expect_error(llm_cache("yes"), "TRUE or FALSE")
})

test_that("cache key is stable and sensitive to inputs", {
  k1 <- metacheck:::.llm_cache_key("hi", "sys", NULL, "groq/x", list(temperature = 0))
  k2 <- metacheck:::.llm_cache_key("hi", "sys", NULL, "groq/x", list(temperature = 0))
  expect_identical(k1, k2)
  # different text / prompt / model / params all change the key
  expect_false(k1 == metacheck:::.llm_cache_key("bye", "sys", NULL, "groq/x", list(temperature = 0)))
  expect_false(k1 == metacheck:::.llm_cache_key("hi", "other", NULL, "groq/x", list(temperature = 0)))
  expect_false(k1 == metacheck:::.llm_cache_key("hi", "sys", NULL, "groq/y", list(temperature = 0)))
  expect_false(k1 == metacheck:::.llm_cache_key("hi", "sys", NULL, "groq/x", list(temperature = 1)))
  # param order does not matter
  expect_identical(
    metacheck:::.llm_cache_key("hi", "s", NULL, "m", list(a = 1, b = 2)),
    metacheck:::.llm_cache_key("hi", "s", NULL, "m", list(b = 2, a = 1))
  )
})

test_that("cache put/get round-trips and misses return NULL", {
  local_cache_dir()
  key <- metacheck:::.llm_cache_key("hi", "sys", NULL, "m", list())
  df  <- data.frame(answer = "yes", .join_key. = "hi")
  metacheck:::.llm_cache_put(key, df, raw = list(reasoning = "because"))
  hit <- metacheck:::.llm_cache_get(key)
  expect_identical(hit$df, df)
  expect_equal(hit$raw$reasoning, "because")
  expect_null(metacheck:::.llm_cache_get("no-such-key"))
})

test_that("llm_cache_clear removes entries and reports the count", {
  local_cache_dir()
  for (i in 1:3) {
    k <- metacheck:::.llm_cache_key(paste0("t", i), "s", NULL, "m", list())
    metacheck:::.llm_cache_put(k, data.frame(x = i))
  }
  expect_equal(llm_cache_clear(), 3)
  expect_equal(llm_cache_clear(), 0)
})

test_that("the key holds the reasoning setting; without one it is the key of before (C-7)", {
  k0 <- metacheck:::.llm_cache_key("hi", "sys", NULL, "m", list(temperature = 0))
  expect_identical(k0, metacheck:::.llm_cache_key("hi", "sys", NULL, "m", list(temperature = 0), list()))
  low <- metacheck:::.llm_cache_key("hi", "sys", NULL, "m", list(temperature = 0),
                                    list(reasoning_effort = "low"))
  high <- metacheck:::.llm_cache_key("hi", "sys", NULL, "m", list(temperature = 0),
                                     list(reasoning_effort = "high"))
  expect_false(low == high)
  expect_false(low == k0)
})

test_that("llm() gives a stored answer back for the right setting, text and columns (C-7)", {
  local_cache_dir()
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_envvar(GROQ_API_KEY = "x")
  withr::local_options(metacheck.llm_reasoning = "low")
  type <- ellmer::type_object(a = ellmer::type_string())
  calls <- 0
  local_mocked_bindings(
    chat = function(...) structure(list(chat_structured = function(text, type) {
      calls <<- calls + 1
      list(a = paste("answer", calls))
    }), class = "Chat"), .package = "ellmer")

  # (a) the answer made with reasoning "low" was given after a change to "high"
  r <- llm("a text", "prompt", type = type, model = "groq/openai/gpt-oss-20b")
  expect_equal(r$a, "answer 1")
  r <- llm("a text", "prompt", type = type, model = "groq/openai/gpt-oss-20b")
  expect_equal(r$a, "answer 1")
  expect_equal(calls, 1)
  withr::local_options(metacheck.llm_reasoning = "high")
  r <- llm("a text", "prompt", type = type, model = "groq/openai/gpt-oss-20b")
  expect_equal(r$a, "answer 2")

  # (b) two texts that differ only by a control character have one key; the
  # second got no answer and the first was given twice (3 rows for 2 texts)
  r <- llm(c("some\001 text", "some text"), "prompt", type = type, model = "groq/x")
  expect_equal(r$text, c("some\001 text", "some text"))
  expect_equal(r$a, c("answer 3", "answer 3"))

  # (c) an answer stored without capture_reasoning came back without .reasoning
  r <- llm("some text", "prompt", type = type, model = "groq/x", capture_reasoning = TRUE)
  expect_equal(r$a, "answer 3")
  expect_true(".reasoning" %in% names(r))
  expect_equal(calls, 3)
})

test_that("the caches of .rds files share one read, write and clear (.cache_rds_*)", {
  d <- withr::local_tempdir()
  p <- file.path(d, "sub", "entry.rds")
  expect_null(.cache_rds_get(p))
  v <- data.frame(a = 1:3)
  expect_invisible(.cache_rds_put(p, v))
  expect_equal(.cache_rds_get(p), v)
  # a new value replaces the entry, and no temporary file is left behind
  .cache_rds_put(p, NULL)
  expect_null(.cache_rds_get(p))
  expect_equal(list.files(dirname(p)), "entry.rds")
  # an unreadable entry is a miss
  writeBin(as.raw(1:10), p)
  expect_null(.cache_rds_get(p))
  expect_equal(.cache_rds_clear(dirname(p)), 1)
  expect_equal(.cache_rds_clear(file.path(d, "no such folder")), 0)

  # the repository-listing cache and the LLM cache write and read through them
  withr::local_options(metacheck.repo_info_cache.dir = file.path(d, "info"))
  .repo_info_cache_put("zenodo", "123", v)
  expect_equal(.repo_info_cache_get("zenodo", "123"), v)
  expect_null(.repo_info_cache_get("zenodo", "123", need = "related"))
  expect_equal(list.files(file.path(d, "info")), "zenodo_123.rds")
  expect_equal(repo_info_cache_clear(), 1)
  local_cache_dir()
  .llm_cache_put("k1", v)
  expect_equal(.llm_cache_get("k1")$df, v)
  expect_equal(list.files(.llm_cache_dir()), "k1.rds")
})
