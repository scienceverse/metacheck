# Unit tests for plumber response helpers.
# Sources helpers.R directly — no running API needed.

# The plumber API is left out of the built package (.Rbuildignore), so these
# tests run only from the source folder; covr and R CMD check run the tests
# on the installed package, where the file does not exist.
plumber_file <- testthat::test_path("..", "..", "inst", "plumber", "utils", "helpers.R")
testthat::skip_if_not(file.exists(plumber_file), "the plumber API is not in the installed package")
source(plumber_file)

# Regression: LLM modules embed `ellmer_output`-classed values (from ellmer's
# structured extraction) in their table columns. jsonlite has no asJSON method
# for that class, so serializing a /check or /module response aborted the whole
# request with "No method asJSON S3 class: ellmer_output". json_safe() must
# strip such classes to plain, serializable values.

ellmer_table <- function() {
  t <- data.frame(claim = c("c1", "c2"), stringsAsFactors = FALSE)
  t$apriori <- structure(c('{"apriori": false}', '{"apriori": true}'),
                         class = "ellmer_output")
  t
}

test_that("raw ellmer_output column is unserializable (the bug)", {
  expect_error(
    jsonlite::toJSON(ellmer_table(), auto_unbox = TRUE),
    "asJSON"
  )
})

test_that("json_safe strips ellmer_output so the table serializes", {
  safe <- json_safe(ellmer_table())
  expect_silent(out <- jsonlite::toJSON(safe, auto_unbox = TRUE))
  # underlying JSON-string values are preserved, just declassed
  expect_false(inherits(safe$apriori, "ellmer_output"))
  expect_equal(safe$apriori, c('{"apriori": false}', '{"apriori": true}'))
})

test_that("json_safe handles a list-column of per-row ellmer_output", {
  t <- data.frame(x = 1:2)
  t$llm <- I(list(structure("a", class = "ellmer_output"),
                  structure("b", class = "ellmer_output")))
  safe <- json_safe(list(module = "m", summary_table = t))
  expect_silent(jsonlite::toJSON(safe, auto_unbox = TRUE))
})

test_that("json_safe sanitizes nested module-output lists", {
  obj <- structure(
    list(module = "coi_check", table = ellmer_table(),
         section = "general", traffic_light = "info"),
    class = "metacheck_module_output"
  )
  expect_silent(jsonlite::toJSON(json_safe(obj), auto_unbox = TRUE))
})

test_that("json_safe leaves ordinary columns untouched", {
  t <- data.frame(
    n = 1:2,
    f = factor(c("a", "b")),
    d = as.Date(c("2026-01-01", "2026-01-02"))
  )
  safe <- json_safe(t)
  expect_equal(safe$n, 1:2)
  expect_s3_class(safe$d, "Date")
  expect_s3_class(safe$f, "factor")
  expect_silent(jsonlite::toJSON(safe, auto_unbox = TRUE))
})

# --- parse_bool -------------------------------------------------------------

test_that("parse_bool reads truthy/falsy spellings and falls back to default", {
  for (v in c("true", "TRUE", "True", "1", "yes", "y", "t")) expect_true(parse_bool(v))
  for (v in c("false", "FALSE", "False", "0", "no", "n", "f")) expect_false(parse_bool(v))
  # absent / blank -> default
  expect_true(parse_bool(NULL))
  expect_true(parse_bool(""))
  expect_true(parse_bool(character(0)))
  expect_false(parse_bool(NULL, default = FALSE))
  # unrecognised -> default (honours the supplied default)
  expect_true(parse_bool("maybe"))
  expect_false(parse_bool("maybe", default = FALSE))
})

# --- endpoint logic without a running API (runs in CI) ----------------------
# These exercise the real /check + /module paths — module run -> json_safe ->
# JSON serialization, and the HTML report render — without an HTTP server, so
# the headline endpoints are covered even where the API integration tests skip.
# A cheap, non-LLM, network-free module keeps them fast and deterministic.
CHEAP_MODULE <- "all_urls"

test_that("info_fields returns paper_id plus requested fields, tolerating absent ones", {
  skip_if_not(exists("demopaper"), "metacheck not loaded")
  paper <- demopaper()
  out <- info_fields(paper, c("title", "doi", "definitely_absent_field"))
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 1L)
  expect_true("paper_id" %in% names(out))
  expect_true(all(c("title", "definitely_absent_field") %in% names(out)))
  expect_true(is.na(out$definitely_absent_field)) # absent field -> NA
})

test_that("the /check module pipeline yields a JSON-serializable result", {
  skip_if_not(exists("demopaper"), "metacheck not loaded")
  paper <- demopaper()
  mo <- module_run(paper, CHEAP_MODULE)
  # The exact JSON-safe view /check builds for each module.
  view <- json_safe(list(
    module = mo$module, title = mo$title, table = mo$table,
    summary_table = mo$summary_table, summary_text = mo$summary_text,
    report = mo$report, traffic_light = mo$traffic_light
  ))
  expect_silent(jsonlite::toJSON(view, auto_unbox = TRUE))
})

test_that("/check runs its modules in one chain, repo_check first and ethics_check last (R-12)", {
  skip_if_not(exists("demopaper"), "metacheck not loaded")
  paper <- demopaper()
  # stand-in for the chain: records the order and what each module received
  asked <- NULL
  local_mocked_bindings(
    report_module_run = function(paper, modules, ...) {
      asked <<- modules
      out <- lapply(modules, \(m) {
        structure(list(module = m, section = if (m == "marginal") NULL else "method"),
                  class = "metacheck_module_output")
      })
      names(out) <- modules
      out
    },
    .package = "metacheck"
  )
  out <- run_modules(paper, c("all_urls", "codebook_check", "ethics_check",
                              "marginal", "repo_check", "data_check"))
  expect_equal(asked, c("repo_check", "data_check", "codebook_check",
                        "all_urls", "marginal", "ethics_check"))
  expect_equal(names(out), asked)
  # a module without a section (one that failed) gets one for the report
  expect_equal(out$marginal$section, "general")
  expect_equal(out$all_urls$section, "method")
})

test_that("/check keeps a module that stops with an error as a failed result (R-12)", {
  skip_if_not(exists("demopaper"), "metacheck not loaded")
  paper <- demopaper()
  mods <- c(test_path("modules", "no_error.R"), test_path("modules", "module-error.R"))
  out <- run_modules(paper, mods)
  expect_equal(length(out), 2)
  lights <- vapply(out, \(x) x$traffic_light, "")
  expect_equal(unname(lights[mods[2]]), "fail")
  expect_false(unname(lights[mods[1]]) == "fail")
  expect_true(all(vapply(out, \(x) is.character(x$section), TRUE)))
})

test_that("/module runs a module as /check does, and keeps its extra fields (R-3)", {
  skip_if_not(exists("demopaper"), "metacheck not loaded")
  paper <- demopaper()
  # a module that names a package in @import and returns an extra field
  out <- run_module(paper, test_path("modules", "no_error.R"))
  mo <- module_run(paper, test_path("modules", "no_error.R"))
  # the fields of /check, with the same values
  for (f in c("module", "title", "table", "summary_table", "summary_text",
              "report", "traffic_light")) {
    expect_equal(out[[f]], json_safe(mo[[f]]))
  }
  # the module's own extra field stays; the copy of the paper is left out
  expect_equal(out$na_replace, 0)
  expect_false(any(c("paper", "prev_outputs") %in% names(out)))
  expect_null(attr(out, "class"))
  expect_silent(jsonlite::toJSON(out, auto_unbox = TRUE))
})

test_that("render_report_html renders HTML from real module outputs", {
  skip_if_not(exists("demopaper"), "metacheck not loaded")
  skip_if_not(nzchar(Sys.which("quarto")), "quarto CLI not available")
  paper <- demopaper()
  mo <- module_run(paper, CHEAP_MODULE)
  html <- render_report_html(stats::setNames(list(mo), CHEAP_MODULE), paper, "test")
  expect_type(html, "character")
  expect_length(html, 1L)
  expect_match(html, "<html|<!DOCTYPE", ignore.case = TRUE)
})

test_that("render_report_html degrades gracefully (never throws, one string)", {
  # Best-effort contract: any failure returns "" rather than erroring, so the
  # JSON /check response is never sunk by a bad render. (It logs the failure
  # with logger, which the API's image installs and metacheck only suggests.)
  skip_if_not_installed("logger")
  out <- tryCatch(render_report_html(list(), list(), "test"),
                  error = function(e) e)
  expect_false(inherits(out, "error"))
  expect_type(out, "character")
  expect_length(out, 1L)
})

# A multipart body as .NET's MultipartFormDataContent (PowerShell, C#) writes
# it, with each part's Content-Type header before its Content-Disposition, or
# as curl and httr2 write it. mime::parse_multipart() found no file in the
# first order (#498).
.multipart_498 <- function(net_order, n_files = 1) {
  b <- "5d2572d0-bf4c-4881-b097-e37483cfc876"
  part <- function(headers, value) c(paste0("--", b), if (net_order) rev(headers) else headers, "", value)
  file_part <- function(i) part(c(sprintf('Content-Disposition: form-data; name="file"; filename="paper%d.json"', i),
                                  "Content-Type: application/json"), sprintf('{"x": %d}', i))
  lines <- c(unlist(lapply(seq_len(n_files), file_part)),
             part(c('Content-Disposition: form-data; name="modules"',
                    "Content-Type: text/plain; charset=utf-8"), "power,stat_check"),
             paste0("--", b, "--"), "")
  list(bodyRaw = charToRaw(paste(lines, collapse = "\r\n")),
       CONTENT_TYPE = paste0("multipart/form-data; boundary=", b))
}

test_that("parse_upload reads a part's headers in either order (#498)", {
  skip_if_not_installed("webutils")
  for (net_order in c(TRUE, FALSE)) {
    mp <- parse_upload(.multipart_498(net_order))
    f <- extract_uploaded_file(mp)
    withr::defer(unlink(f))
    expect_length(f, 1)
    expect_equal(readLines(f, warn = FALSE), '{"x": 1}')
    expect_equal(tools::file_ext(f), "json")
    expect_equal(mp$file$name, "paper1.json")
    expect_equal(mp$modules, "power,stat_check")
  }
})

test_that("parse_upload returns every file sent under one field, for rejection (#498)", {
  skip_if_not_installed("webutils")
  mp <- parse_upload(.multipart_498(TRUE, n_files = 2))
  f <- extract_uploaded_file(mp)
  withr::defer(unlink(f))
  expect_length(f, 2)
})

test_that("parse_upload returns no fields for a body that is not multipart", {
  expect_equal(parse_upload(list(bodyRaw = charToRaw("{}"), CONTENT_TYPE = "application/json")), list())
  expect_equal(parse_upload(list()), list())
})

# --- D79: plain, unboxed, full-precision JSON serialization -----------------

test_that("plain_json writes unboxed scalars, full numeric precision, and null for NA/NaN/Inf/NULL (D79)", {
  df <- data.frame(
    p = c(0.00001234, NA_real_, NaN, Inf, -Inf),
    label = c("sig", NA_character_, "nan", "inf", "ninf"),
    stringsAsFactors = FALSE
  )
  payload <- list(
    status = "ok",
    count = 1L,
    report_html = "<html></html>",
    absent_field = NULL,
    modules_run = json_array("all_urls"),
    empty_modules = json_array(character(0)),
    references = table_or_empty(NULL),
    empty_tbl = table_or_empty(df[0, , drop = FALSE]),
    results = df,
    ellmer = ellmer_table()
  )

  raw_json <- as.character(plain_json(payload))

  # Unboxed scalars (never ["ok"] or [1])
  expect_match(raw_json, '"status":"ok"', fixed = TRUE)
  expect_match(raw_json, '"count":1', fixed = TRUE)
  expect_match(raw_json, '"report_html":"<html>', fixed = TRUE)
  # NULL is JSON null, not {}
  expect_match(raw_json, '"absent_field":null', fixed = TRUE)
  # Single-element array stays an array; absent/empty tables are []
  expect_match(raw_json, '"modules_run":["all_urls"]', fixed = TRUE)
  expect_match(raw_json, '"empty_modules":[]', fixed = TRUE)
  expect_match(raw_json, '"references":[]', fixed = TRUE)
  expect_match(raw_json, '"empty_tbl":[]', fixed = TRUE)
  # Full precision preserved (0.00001234 is not rounded to 0)
  expect_match(raw_json, "1.234e-05|0\\.00001234", perl = TRUE)
  # Non-finite values are null, never "NaN"/"Inf"/"-Inf"/"NA" strings
  expect_false(grepl('"NaN"|"Inf"|"-Inf"|"NA"', raw_json, perl = TRUE))

  # Parse back and verify every row retains every column with NULL for missing
  parsed <- jsonlite::fromJSON(raw_json, simplifyVector = FALSE)
  expect_identical(parsed$status, "ok")
  expect_identical(parsed$count, 1L)
  expect_identical(parsed$report_html, "<html></html>")
  expect_null(parsed$absent_field)
  expect_equal(parsed$modules_run, list("all_urls"))
  expect_equal(parsed$references, list())
  expect_length(parsed$results, 5L)
  expect_equal(parsed$results[[1]]$p, 0.00001234, tolerance = 1e-12)
  for (i in 2:5) {
    expect_true("p" %in% names(parsed$results[[i]]))
    expect_null(parsed$results[[i]]$p)
  }
  expect_true("label" %in% names(parsed$results[[2]]))
  expect_null(parsed$results[[2]]$label)
})

test_that("json_safe preserves Date and POSIXct while sanitizing non-finite doubles (D79)", {
  ts <- as.POSIXct("2026-12-09 12:00:00", tz = "UTC")
  d <- as.Date("2026-12-09")
  out <- json_safe(list(ts = ts, d = d, x = c(1.5, NaN, Inf, -Inf)))
  expect_s3_class(out$ts, "POSIXct")
  expect_s3_class(out$d, "Date")
  expect_equal(out$x, c(1.5, NA_real_, NA_real_, NA_real_))
  raw <- as.character(plain_json(list(status = "ok", timestamp = ts)))
  expect_match(raw, '"status":"ok"', fixed = TRUE)
  expect_match(raw, '"timestamp":"2026-12-09', fixed = TRUE)
})

test_that("plain_json keeps data-frame list-columns (e.g. keywords) as JSON arrays for any length (D79)", {
  df <- data.frame(id = 1:4, stringsAsFactors = FALSE)
  df$keywords <- I(list(character(0), "solo", c("a", "b"), NULL))
  raw <- as.character(plain_json(df))
  expect_match(raw, '"id":1,"keywords":\\[\\]', perl = TRUE)
  expect_match(raw, '"id":2,"keywords":\\["solo"\\]', perl = TRUE)
  expect_match(raw, '"id":3,"keywords":\\["a","b"\\]', perl = TRUE)
  expect_match(raw, '"id":4,"keywords":null', perl = TRUE)

  parsed <- jsonlite::fromJSON(raw, simplifyVector = FALSE)
  expect_equal(parsed[[1]]$keywords, list())
  expect_equal(parsed[[2]]$keywords, list("solo"))
  expect_equal(parsed[[3]]$keywords, list("a", "b"))
  expect_null(parsed[[4]]$keywords)
})

test_that("endpoints/paper.R uses the default modules of report() and registers plain_json_serializer", {
  paper_ep <- testthat::test_path("..", "..", "inst", "plumber", "endpoints", "paper.R")
  skip_if_not(file.exists(paper_ep), "endpoints/paper.R not in installed package")
  lines <- readLines(paper_ep, warn = FALSE)
  txt <- paste(lines, collapse = "\n")
  expect_match(txt, "pr_set_serializer\\(pr,\\s*plain_json_serializer\\(\\)\\)", perl = TRUE)
  expect_match(txt, "DEFAULT_MODULES\\s*<-\\s*eval\\(formals\\(metacheck::report\\)\\$modules\\)", perl = TRUE)

  # the parts that set the defaults, run on their own: the defaults are those
  # of report(), the modules not among them are not, and "all" is every module
  env <- new.env()
  env$AVAILABLE_MODULES <- tools::file_path_sans_ext(list.files(system.file("modules", package = "metacheck"), "\\.R$"))
  start <- grep("^DEFAULT_MODULES <-", lines)
  parse_start <- grep("^\\.parse_modules <- function", lines)
  parse_end <- parse_start - 1 + match("}", lines[parse_start:length(lines)])
  eval(parse(text = c(lines[start], lines[parse_start:parse_end])), envir = env)
  expect_equal(env$.parse_modules(NULL), eval(formals(report)$modules))
  expect_equal(env$.parse_modules(""), eval(formals(report)$modules))
  expect_false(any(c("author_check", "license_check", "figure_table_refs", "tortured_phrases") %in% env$.parse_modules(NULL)))
  expect_equal(env$.parse_modules("all"), env$AVAILABLE_MODULES)
  expect_equal(env$.parse_modules("ALL"), env$AVAILABLE_MODULES)
  expect_equal(env$.parse_modules("power, tortured_phrases"), c("power", "tortured_phrases"))
})

test_that("the API enables only explicitly selected local models without a Gemini key", {
  withr::local_options(metacheck.llm.use = FALSE, metacheck.llm.model = NULL,
                       metacheck.llm_max_calls = 30L, metacheck.llm.vllm.base_url = NULL)
  withr::local_envvar(GEMINI_API_KEY = "", GOOGLE_API_KEY = "", METACHECK_LLM_MAX_CALLS = "7",
                      OLLAMA_BASE_URL = "http://localhost:11434",
                      VLLM_BASE_URL = "http://localhost:8001/v1")
  for (model in c("", "ollama/", "ollama/   ", "ollama-cloud/m", "openai/m")) {
    withr::with_envvar(c(METACHECK_LLM_MODEL = model), configure_llm())
    expect_false(llm_use())
    expect_null(llm_model())
    expect_equal(llm_max_calls(), 30L)
  }
  for (model in c("ollama/qwen3.5:2b", "lmstudio/qwen", "vllm/Qwen/Qwen3.5-2B")) {
    llm_use(FALSE)
    withr::with_envvar(c(METACHECK_LLM_MODEL = model), configure_llm())
    expect_true(llm_use())
    expect_identical(llm_model(), model)
    expect_equal(llm_max_calls(), 7L)
  }
  expect_equal(getOption("metacheck.llm.vllm.base_url"), "http://localhost:8001/v1")
})

test_that("an explicit local model takes precedence and an outage stays local", {
  withr::local_options(metacheck.llm.use = FALSE, metacheck.llm.model = NULL,
                       metacheck.llm_max_calls = 30L, metacheck.llm.cache = FALSE)
  withr::local_envvar(GEMINI_API_KEY = "test-key", METACHECK_LLM_MODEL = "",
                      METACHECK_LLM_MAX_CALLS = "", OLLAMA_BASE_URL = "http://localhost:19191")
  configure_llm()
  expect_true(llm_use())
  expect_equal(llm_model(), "google_gemini/gemini-3.1-flash-lite-preview")
  expect_equal(llm_max_calls(), 200L)

  withr::local_envvar(METACHECK_LLM_MODEL = "ollama/qwen3.5:2b")
  configure_llm()
  expect_equal(llm_model(), "ollama/qwen3.5:2b")
  urls <- character()
  testthat::local_mocked_bindings(req_perform = function(req, ...) {
    urls <<- c(urls, req$url)
    stop("connection refused")
  }, .package = "httr2")
  expect_error(llm("hello", "Answer TRUE"), "Ollama is not running")
  expect_equal(urls, "http://localhost:19191/api/version")
})

test_that("a vllm model needs an endpoint before the API enables generation", {
  withr::local_options(metacheck.llm.use = FALSE, metacheck.llm.vllm.base_url = NULL)
  withr::local_envvar(METACHECK_LLM_MODEL = "vllm/org/model", VLLM_BASE_URL = "")
  expect_error(configure_llm(), "VLLM_BASE_URL")
  expect_false(llm_use())
})
