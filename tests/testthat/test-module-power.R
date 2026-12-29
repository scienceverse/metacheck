# Helpers ----

# Mocked ellmer::chat() constructor for the STRUCTURED path: chat_structured()
# is looked up against a table of known input texts (matching on a fixed
# substring so paragraph_id splits of the same source text still match) and
# returns the power_analyses array a real provider would for that text. Used
# by every "power, with LLM (structured)" scenario below in place of the old
# HTTP-recorded fixtures, since those fixtures only ever captured the
# UNSTRUCTURED (prompt-fenced) request/response shape -- the structured
# request body (response_format/json_schema) never matches them.
.mock_structured_chat <- function(lookup) {
  function(...) structure(list(
    chat_structured = function(text, type) {
      hit <- Filter(function(pat) grepl(pat, text, fixed = TRUE), names(lookup))
      if (length(hit) == 0) return(list(power_analyses = list()))
      lookup[[hit[[1]]]]
    }
  ), class = "Chat")
}

# The module asks the model twice: first to classify each paragraph (the
# question that names the field whose_study), then to read the values of the
# paragraphs that report a power analysis. .classified() wraps a mocked chat
# constructor so that the classification is answered with `answer` (a list, or
# a function of the paragraph that returns one) and every other call goes to
# `constructor`. By default each paragraph sets out a power analysis of the
# authors' own study, so that the second call decides what the test sees.
.set_out <- list(quote = "", whose_study = "own_study", role = "set_out", explanation = "")
.no_power <- list(quote = "", whose_study = "none", role = "none", explanation = "")
.is_classification <- function(system_prompt) {
  grepl("whose_study", system_prompt %||% "", fixed = TRUE)
}
.classified <- function(constructor, answer = .set_out) {
  force(constructor)
  function(..., system_prompt = NULL) {
    if (.is_classification(system_prompt)) {
      return(structure(list(
        chat_structured = function(text, type) {
          if (is.function(answer)) answer(text) else answer
        }
      ), class = "Chat"))
    }
    constructor(..., system_prompt = system_prompt)
  }
}

# Tests ----

test_that("power, no LLM", {
  module <- "power"
  mods <- module_list()
  expect_true(module %in% mods$name)

  llm_use(FALSE)

  # no relevant text
  paper <- test_paper("I love to power pose.")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 0)
  expect_equal(mo$summary_table$power_complete, NA_integer_)

  # several power sentences in one paragraph
  power_text <- c(
    "An a priori power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, an alpha level of 0.05, and a desired power level of 80% required at least 64 participants in each group.",
    "A sensitivity power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that with 64 participants in each group, and an alpha level of 0.05, a desired power level of 80% was reached for an effect size of d = 0.5."
  )
  paper <- test_paper(power_text)
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")
  # an a priori and a sensitivity analysis in one paragraph, each in its own
  # sentence: one row for each
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$software, c("pwr", "pwr"))
  expect_equal(mo$table$alpha_level, c("0.05", "0.05"))
  expect_equal(mo$table$power, c("0.8", "0.8"))
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 2)
  # complete: the alpha level, the power and the effect size were found
  expect_equal(mo$summary_table$power_complete, 2)

  # multiple paragraphs
  paper$text$paragraph_id <- 0:1
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 2)
  # complete: the alpha level, the power and the effect size were found
  expect_equal(mo$summary_table$power_complete, 2)

  # multiple papers
  paper <- paperlist(
    test_paper(power_text[[1]]),
    test_paper(power_text[[2]])
  )
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(nrow(mo$summary_table), 2)
  expect_equal(mo$summary_table$power_n, c(1, 1))
  expect_equal(mo$summary_table$power_complete, c(1, 1))

  # a sentence with the word power that reports no power analysis: its
  # wording gives it too few points to be reported without an LLM
  paper <- test_paper(text = "Our 12 participants have a lot of power to detect a moth.")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$power_n, 0)

  # a power analysis without the word power
  paper <- test_paper(text = "Our final sample (N = 836) provided an 80% chance to detect effects of size d = 0.20 at an alpha level of .05, as computed with G*Power.")
  mo <- module_run(paper, module)
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, "sensitivity")
  expect_equal(mo$table$software, "G*Power")
  expect_true(any(grepl("smallest effect size of interest", mo$report, fixed = TRUE)))
})

test_that("power, with LLM (structured)", {
  module <- "power"
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  # only false positives
  paper <- test_paper(text = "Our 12 participants have a lot of power to detect a moth.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list()), .no_power), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$power_n, 0)

  # only some info
  paper <- test_paper(text = "The a priori power analysis determined a sample size of 15 in each group for 80% power with a medium effect size.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "sample size of 15" = list(power_analyses = list(list(
        power_type = "apriori", sample_size = 30, power = 0.8
      )))
    ))), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$sample_size, "30")
  expect_equal(mo$table$power, "0.8")
  expect_equal(mo$table$effect_size, NA_character_)
  expect_equal(mo$table$alpha_level, NA_character_)
  expect_equal(mo$table$complete, FALSE)

  # the example from the prompt: two power analyses in one paragraph
  paper <- test_paper(text = "An a priori power analysis was conducted to estimate the sample size required to achieve 80% power to detect a Cohen's d of 0.2 using an unpaired t-test at an alpha level of 0.05. This required a total sample size of 300 participants. A second a priori power analysis was conducted to estimate the required sample size for a secondary outcome. To achieve 80% power to detect a Cohen's f of 0.1 using a one-way ANOVA, a sample size of 350 was required. The a priori power analyses were conducted with G*Power.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "A second a priori power analysis" = list(power_analyses = list(
        list(power_type = "apriori", statistical_test = "unpaired t-test",
             sample_size = 300, alpha_level = 0.05, power = 0.8,
             effect_size = 0.2, effect_size_metric = "Cohen's d",
             software = "G*Power"),
        list(power_type = "apriori", statistical_test = "1-way ANOVA",
             sample_size = 350, power = 0.8,
             effect_size = 0.1, effect_size_metric = "Cohen's f",
             software = "G*Power")
      ))
    ))), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$statistical_test,
               c("unpaired t-test", "1-way ANOVA"))
  expect_equal(mo$table$sample_size, c("300", "350"))
  # the alpha level is read by rule, not asked from the model: the one alpha
  # level of the paragraph holds for each of its power analyses
  expect_equal(mo$table$alpha_level, c("0.05", "0.05"))
  expect_equal(mo$table$power, c("0.8", "0.8"))
  expect_equal(mo$table$effect_size, c("0.2", "0.1"))
  expect_equal(mo$table$effect_size_metric, c("Cohen's d", "Cohen's f"))
  expect_equal(mo$table$software, c("G*Power", "G*Power"))
  expect_equal(mo$table$complete, c(T, T))

  # no relevant text
  paper <- test_paper("I love to power pose.")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 0)
  expect_equal(mo$summary_table$power_complete, NA_integer_)

  # several power sentences in one paragraph
  power_text <- c(
    "An a priori power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, an alpha level of 0.05, and a desired power level of 80% required at least 64 participants in each group.",
    "A sensitivity power analysis for an independent samples t-test, conducted using G*Power, indicated that with 64 participants in each group, and an alpha level of 0.05, power of 0.91 was reached for an effect size of d = 0.5."
  )
  paper <- test_paper(power_text)
  # both sentences land in the SAME paragraph (test_paper() defaults every
  # string to paragraph_id 0, per the "no LLM" test's own "multiple
  # paragraphs" section above) -- one LLM call, whose array response holds
  # both power analyses.
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "pwr.t.test function from pwr" = list(power_analyses = list(
        list(power_type = "apriori", statistical_test = "unpaired t-test",
             sample_size = 128, alpha_level = 0.05, power = 0.8,
             effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"),
        list(power_type = "sensitivity", statistical_test = "unpaired t-test",
             sample_size = 128, alpha_level = 0.05, power = 0.91,
             effect_size = 0.5, effect_size_metric = "Cohen's d", software = "G*Power")
      ))
    ))), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "green")
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "unpaired t-test"))
  expect_equal(mo$table$sample_size, c("128", "128"))
  expect_equal(mo$table$alpha_level, c("0.05", "0.05"))
  expect_equal(mo$table$power, c("0.8", "0.91"))
  expect_equal(mo$table$effect_size, c("0.5", "0.5"))
  expect_equal(mo$table$effect_size_metric, c("Cohen's d", "Cohen's d"))
  expect_equal(mo$table$software, c("pwr", "G*Power"))
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 2)
  expect_equal(mo$summary_table$power_complete, 2)

  # incomplete power
  power_text <- c(
    "An a priori power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, and a desired power level of 80% required at least 64 participants in each group.",
    "A sensitivity power analysis for a paired samples t-test, conducted using G-Power, indicated that with 64 participants, an adequate power was reached for an effect size of d = 0.5."
  )
  paper <- test_paper(power_text)
  apriori_incomplete <- list(power_type = "apriori", statistical_test = "unpaired t-test",
                             sample_size = 128, power = 0.8, effect_size = 0.5,
                             effect_size_metric = "Cohen's d", software = "pwr")
  sensitivity_incomplete <- list(power_type = "sensitivity", statistical_test = "paired t-test",
                                 sample_size = 64, effect_size = 0.5,
                                 effect_size_metric = "Cohen's d", software = "G*Power")
  # single paper: both sentences share paragraph_id 0 (test_paper() default),
  # so this is ONE call whose array holds both objects.
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "for a Cohen's d = 0.5, and a desired power" = list(
        power_analyses = list(apriori_incomplete, sensitivity_incomplete))
    ))), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$sample_size, c("128", "64"))
  expect_equal(mo$table$alpha_level, c(NA_character_, NA_character_))
  expect_equal(mo$table$power, c("0.8", NA_character_))
  expect_equal(mo$table$effect_size, c("0.5", "0.5"))
  expect_equal(mo$table$effect_size_metric, c("Cohen's d", "Cohen's d"))
  expect_equal(mo$table$software, c("pwr", "G*Power"))
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 2)
  expect_equal(mo$summary_table$power_complete, 0)

  # multiple papers: each paper's text is now its own call
  paper <- paperlist(
    test_paper(power_text[[1]]),
    test_paper(power_text[[2]])
  )
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "for a Cohen's d = 0.5, and a desired power" = list(power_analyses = list(apriori_incomplete)),
      "paired samples t-test" = list(power_analyses = list(sensitivity_incomplete))
    ))), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$sample_size, c("128", "64"))
  expect_equal(mo$table$alpha_level, c(NA_character_, NA_character_))
  expect_equal(mo$table$power, c("0.8", NA_character_))
  expect_equal(mo$table$effect_size, c("0.5", "0.5"))
  expect_equal(mo$table$effect_size_metric, c("Cohen's d", "Cohen's d"))
  expect_equal(mo$table$software, c("pwr", "G*Power"))
  expect_equal(nrow(mo$summary_table), 2)
  expect_equal(mo$summary_table$power_n, c(1, 1))
  expect_equal(mo$summary_table$power_complete, c(0,0))
})

test_that("power, with LLM (structured), model attribution and fallback notice", {
  llm_use(TRUE)
  test_model <- "groq/llama-3.3-70b-versatile" # any valid-shaped model id; not called live
  llm_model(test_model)
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "An a priori power analysis indicated 64 participants per group, d = 0.5, alpha = .05, power = 80%, using an unpaired t-test, run with pwr.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "64 participants per group" = list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "unpaired t-test",
        sample_size = 128, alpha_level = 0.05, power = 0.8,
        effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"
      )))
    ))), .package = "ellmer")
  mo <- module_run(paper, "power")

  expect_equal(nrow(mo$table), 1)
  # report attributes the run to whatever model was actually used, not a
  # specific hardcoded model id (which providers deprecate over time)
  expect_match(mo$report, test_model, fixed = TRUE, all = FALSE)
  # structured mode succeeded, so the report should NOT mention the fallback
  expect_false(any(grepl("prompt-based extraction", mo$report, fixed = TRUE)))
})

test_that("power falls back to prompt-fenced extraction when structured output is rejected outright", {
  # Simulates a provider whose structured-output validator rejects the power
  # schema (e.g. Groq 400ing on openai/gpt-oss-20b, per issue #323) -- every
  # structured call fails, so the module must fall back to the original
  # prompt-instructed + json_expand() approach rather than losing the check.
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "An a priori power analysis indicated 64 participants per group, d = 0.5, alpha = .05, power = 80%, using an unpaired t-test, run with pwr.")

  testthat::local_mocked_bindings(
    chat = function(..., system_prompt = NULL) structure(list(
      chat_structured = function(text, type)
        stop("HTTP 400: json_validate_failed"),
      chat = function(text, echo = FALSE) if (.is_classification(system_prompt)) "```json\n{\"quote\":\"\",\"whose_study\":\"own_study\",\"role\":\"set_out\",\"explanation\":\"\"}\n```" else paste0(
        "```json\n[{\"power_type\":\"apriori\",\"statistical_test\":\"unpaired t-test\",",
        "\"statistical_test_other\":null,\"sample_size\":128,\"alpha_level\":0.05,",
        "\"power\":0.8,\"effect_size\":0.5,\"effect_size_metric\":\"Cohen's d\",",
        "\"effect_size_metric_other\":null,\"software\":\"pwr\"}]\n```"
      )
    ), class = "Chat"), .package = "ellmer")

  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, "apriori")
  expect_equal(mo$table$statistical_test, "unpaired t-test")
  expect_equal(mo$table$sample_size, "128")
  expect_equal(mo$table$power, "0.8")
  expect_true(any(grepl("prompt-based extraction", mo$report, fixed = TRUE)))
})

test_that("power reports a failed LLM check distinctly from a genuine negative result", {
  # Both structured AND the prompt-fenced fallback fail outright (e.g. the
  # provider is unreachable) -- the module must say the check failed to run,
  # not "no power analyses were detected", which would misrepresent a failure
  # as a real negative finding.
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "An a priori power analysis determined a sample size of 30 for 80% power with a medium effect size, using an unpaired t-test, run with pwr.")

  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat_structured = function(text, type) stop("HTTP 400: json_validate_failed"),
      chat = function(text, echo = FALSE) stop("connection refused")
    ), class = "Chat"), .package = "ellmer")

  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "failed to run", fixed = TRUE)
  expect_no_match(mo$summary_text, "No power analyses were detected", fixed = TRUE)
})

test_that("power still reports a genuine negative result as such, not as a failure", {
  # Contrast case for the test above: structured mode succeeds and legitimately
  # finds nothing (an empty power_analyses array) -- this is a real result, not
  # a failure, so the ordinary "no power analyses were detected" message must
  # still be shown.
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "Our 12 participants have a lot of power to detect a moth.")
  testthat::local_mocked_bindings(
    chat = .classified(function(...) structure(list(
      chat_structured = function(text, type) list(power_analyses = list())
    ), class = "Chat"), .no_power), .package = "ellmer")

  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_text, "No power analyses were detected.")
})

test_that("power structured extraction handles an empty result across all paragraphs", {
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "Our 12 participants have a lot of power to detect a moth.")
  testthat::local_mocked_bindings(
    chat = .classified(function(...) structure(list(
      chat_structured = function(text, type) list(power_analyses = list())
    ), class = "Chat"), .no_power), .package = "ellmer")

  mo <- module_run(paper, "power")
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$power_n, 0)
})

test_that("power structured extraction unwraps a tibble-shaped power_analyses array (real ellmer shape)", {
  # Confirmed LIVE against Groq (groq/openai/gpt-oss-20b): ellmer's
  # chat_structured() returns a type_array()'s items as an already-built
  # tibble, not a plain nested list -- so list(power_analyses = list(list(...)))
  # (every mock elsewhere in this file) is NOT representative of what a real
  # provider response looks like. .unnest_result()'s "unwrap a single-field
  # array" fast path only fires for is.list(inner) && !is.data.frame(inner),
  # so a tibble inner value falls through to R's default as.data.frame()
  # flattening instead, producing dotted "power_analyses.field" column names.
  # Reproduces that exact shape (rather than only the live call) so this stays
  # covered without needing network access.
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "An a priori power analysis using G*Power indicated 64 participants per group were needed to detect a Cohen's d = 0.5 with 80% power at an alpha level of .05, using an independent samples t-test.")
  # Any data.frame (not specifically a tibble) triggers .unnest_result()'s
  # fall-through: the "unwrap a single-field array" fast path requires
  # is.list(inner) && !is.data.frame(inner), which a data.frame fails.
  tibble_result <- list(power_analyses = data.frame(
    power_type = factor("apriori", levels = c("apriori", "sensitivity", "posthoc", "unknown")),
    statistical_test = factor("unpaired t-test", levels = c("paired t-test", "unpaired t-test")),
    statistical_test_other = NA_character_,
    sample_size = 64, alpha_level = 0.05, power = 0.8, effect_size = 0.5,
    effect_size_metric = factor("Cohen's d", levels = c("Cohen's d", "other")),
    effect_size_metric_other = NA_character_,
    software = factor("G*Power", levels = c("G*Power", "pwr"))
  ))
  testthat::local_mocked_bindings(
    chat = .classified(function(...) structure(list(
      chat_structured = function(text, type) tibble_result
    ), class = "Chat")), .package = "ellmer")

  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, "apriori")
  expect_equal(mo$table$statistical_test, "unpaired t-test")
  expect_equal(mo$table$sample_size, "64")
  expect_equal(mo$table$alpha_level, "0.05")
  expect_equal(mo$table$power, "0.8")
  expect_equal(mo$table$effect_size, "0.5")
  expect_equal(mo$table$effect_size_metric, "Cohen's d")
  expect_equal(mo$table$software, "G*Power")
  expect_true(mo$table$complete)
  # every enum-typed column must come back as plain character, not factor --
  # a factor leaking through would print as raw structure() internals in the
  # report's embedded table and could break string comparisons downstream
  expect_true(is.character(mo$table$power_type))
  expect_true(is.character(mo$table$statistical_test))
  expect_true(is.character(mo$table$effect_size_metric))
  expect_true(is.character(mo$table$software))
})

test_that("power structured extraction treats an omitted optional key as not-extracted, not as complete", {
  # A provider may legally omit an optional (required = FALSE) key entirely
  # rather than emitting it as null, since ellmer's schema only lists
  # required fields -- confirm the column still ends up NA (not silently
  # dropped from the completeness check).
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  paper <- test_paper(text = "An a priori power analysis determined a sample size of 30 for 80% power with a medium effect size, using an unpaired t-test, run with pwr.")
  testthat::local_mocked_bindings(
    chat = .classified(function(...) structure(list(
      chat_structured = function(text, type) list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "unpaired t-test",
        sample_size = 30, power = 0.8, effect_size = 0.5,
        effect_size_metric = "Cohen's d", software = "pwr"
        # alpha_level key entirely absent, not null
      )))
    ), class = "Chat")), .package = "ellmer")

  mo <- module_run(paper, "power")
  expect_true("alpha_level" %in% names(mo$table))
  expect_true(is.na(mo$table$alpha_level))
  expect_false(mo$table$complete)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
})

test_that("power structured extraction keeps rows from a partially-failing call", {
  # Only some rows of a multi-paragraph call fail structured extraction (not
  # a systemic rejection) -- llm()'s own retry already covers transient
  # failures, so this should NOT trigger the module's fallback; the failed
  # paragraph is simply treated as "no power analysis found" there, same as
  # a genuinely empty array.
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  power_text <- c(
    "An a priori power analysis indicated 64 participants per group, d = 0.5, alpha = .05, power = 80%, using an unpaired t-test, run with pwr.",
    "A different paragraph that always errors during structured extraction."
  )
  paper <- test_paper(power_text)
  paper$text$paragraph_id <- 0:1

  testthat::local_mocked_bindings(
    chat = .classified(function(...) structure(list(chat_structured = function(text, type) {
      if (grepl("64 participants per group", text, fixed = TRUE)) {
        list(power_analyses = list(list(
          power_type = "apriori", statistical_test = "unpaired t-test",
          sample_size = 128, alpha_level = 0.05, power = 0.8,
          effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"
        )))
      } else {
        stop("HTTP 400: json_validate_failed")
      }
    }), class = "Chat")), .package = "ellmer")

  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, "apriori")
  expect_false(any(grepl("prompt-based extraction", mo$report, fixed = TRUE)))
})

test_that("power, with Ollama (structured)", {
  # The old HTTP-recorded fixtures (localhost-11434/api/chat-*) only ever
  # captured Ollama's NATIVE /api/chat endpoint, used for unstructured calls;
  # structured mode routes through the OpenAI-compatible /v1/ endpoint
  # instead (see llm()'s use_ollama_native <- ... && !structured), which those
  # recordings never exercised. This is a structural check (mocked, like the
  # Groq scenarios above) rather than a live-model-quality regression test --
  # the previous version of this test recorded genuine qwen2.5:3b imprecision
  # (see git history), which a mock cannot represent.
  module <- "power"
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_options(metacheck.llm.cache = FALSE)
  llm_model("ollama/qwen2.5:3b")

  power_text <- c(
    "An a priori power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, and a desired power level of 80% required at least 64 participants in each group.",
    "A sensitivity power analysis for a paired samples t-test, conducted using G-Power, indicated that with 64 participants, an adequate power was reached for an effect size of d = 0.5."
  )

  paper <- paperlist(
    test_paper(power_text[[1]]),
    test_paper(power_text[[2]])
  )
  # Structured Ollama calls go through ellmer::chat_vllm() on Ollama's /v1
  # address since #494, so that is replaced as well as ellmer::chat().
  mock_chat <- .mock_structured_chat(list(
    "for a Cohen's d = 0.5, and a desired power" = list(power_analyses = list(list(
      power_type = "apriori", statistical_test = "unpaired t-test",
      sample_size = 128, power = 0.8,
      effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"
    ))),
    "paired samples t-test" = list(power_analyses = list(list(
      power_type = "sensitivity", statistical_test = "paired t-test",
      sample_size = 64,
      effect_size = 0.5, effect_size_metric = "Cohen's d", software = "G*Power"
    )))
  ))
  mock_chat <- .classified(mock_chat)
  testthat::local_mocked_bindings(chat = mock_chat, chat_vllm = mock_chat,
                                  .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$sample_size, c("128", "64"))
  expect_equal(mo$table$alpha_level, c(NA_character_, NA_character_))
  expect_equal(mo$table$power, c("0.8", NA_character_))
  expect_equal(mo$table$effect_size, c("0.5", "0.5"))
  expect_equal(mo$table$effect_size_metric, c("Cohen's d", "Cohen's d"))
  expect_equal(mo$table$software, c("pwr", "G*Power"))
  expect_equal(nrow(mo$summary_table), 2)
  expect_equal(mo$summary_table$power_n, c(1, 1))
  expect_equal(mo$summary_table$power_complete, c(0,0))
}, "mock") # "mock" activates the HTTP fixtures llm()'s own ollama_up / model-
           # exists pre-checks need (localhost-11434/api/version.json,
           # api/tags.json) -- the actual chat call is still mocked above via
           # local_mocked_bindings(), since those fixtures only cover the
           # native /api/chat endpoint, not structured mode's /v1/ one.


# Module internal helpers live in the package namespace (R/mod-power.R).
.pw <- asNamespace("metacheck")

test_that("power maps free-text answers onto the known values (#475)", {
  sw <- .pw$.power_canonical(
    c("G*Power 3.1", "GPower", "POWSIM v4.1", "pwr.t.test in R", "the pwrss package",
      "simulation using simr", "Monte Carlo simulation", "pass.lme", "NCSS PASS",
      "R", "none", NA),
    .pw$.power_software_rules())
  expect_equal(sw, c("G*Power", "G*Power", "POWSIM", "pwr", "pwrss", "simr",
                     "simulation", "pass.lme", "PASS", "other", NA, NA))
  # every listed R package maps onto itself
  pkgs <- .pw$.power_software_packages()
  expect_equal(.pw$.power_canonical(pkgs, .pw$.power_software_rules()), pkgs)

  tests <- .pw$.power_canonical(
    c("independent samples t-test", "paired-samples t test", "one-sample t-test",
      "one-way ANOVA", "2 x 2 ANOVA", "2 x 3 x 2 ANOVA", "MANOVA", "logistic regression",
      "chi-square test", "Pearson correlation", "t-test", "linear mixed model",
      "two\u2011sample t\u2011test", "2\u202f\u00d7\u202f2 between\u2011subjects ANOVA",
      "ANOVA: repeated measures, within-between interaction"),
    .pw$.power_test_rules())
  expect_equal(tests, c("unpaired t-test", "paired t-test", "one-sample t-test",
                        "1-way ANOVA", "2-way ANOVA", "3-way ANOVA", "MANOVA",
                        "regression", "chi-square", "correlation", "other", "other",
                        "unpaired t-test", "2-way ANOVA", "2-way ANOVA"))

  es <- .pw$.power_canonical(
    c("Cohen's d", "Cohen\u2019s dz", "d", "Hedges' g", "Cohen's f", "Cohen's f2",
      "partial eta squared", "\u03b7p\u00b2", "eta squared", "raw mean difference",
      "standardized mean difference", "odds ratio"),
    .pw$.power_es_rules())
  expect_equal(es, c("Cohen's d", "Cohen's d", "Cohen's d", "Hedges' g", "Cohen's f",
                     "other", "partial eta squared", "partial eta squared",
                     "eta squared", "unstandardised", "other", "other"))

  pt <- .pw$.power_canonical(c("a priori", "Sensitivity", "post-hoc", "observed power",
                               "compromise", "none"),
                             .pw$.power_type_rules(), other = "unknown")
  expect_equal(pt, c("apriori", "sensitivity", "posthoc", "posthoc", "unknown", NA))

  # an answer that becomes "other" is kept in the *_other column
  tbl <- .pw$.power_canonicalise(data.frame(
    power_type = "a priori", software = c("POWSIM", "a custom R script"),
    statistical_test = c("unpaired t-test", "linear mixed model")))
  expect_equal(tbl$software, c("POWSIM", "other"))
  expect_equal(tbl$software_other, c(NA, "a custom R script"))
  expect_equal(tbl$statistical_test_other, c(NA, "linear mixed model"))

  # the schema has no enum left that an answer could fail
  spec <- .pw$.power_type_spec()
  item <- spec@properties$power_analyses@items@properties
  expect_false(any(vapply(item, \(p) inherits(p, "ellmer::TypeEnum"), logical(1))))
})

test_that("power reports paragraphs the LLM could not check (#475)", {
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  power_text <- c(
    "We used POWSIM v4.1 to estimate power: with 40 loci, an alpha level of 0.05 and Cohen's d = 0.5, an a priori power analysis for an unpaired t-test gave 80% power with 128 samples.",
    "A sensitivity power analysis for a paired samples t-test indicated that with 64 participants, an adequate power was reached for an effect size of d = 0.5."
  )
  paper <- paperlist(test_paper(power_text[[1]]), test_paper(power_text[[2]]))
  # the first paragraph's answer names software the old fixed list lacked;
  # the second paragraph's call fails, as Groq's did for issue #475
  mock <- function(...) structure(list(
    chat_structured = function(text, type) {
      if (grepl("paired samples", text, fixed = TRUE))
        stop("HTTP 400 Bad Request. Generated JSON does not match the expected schema")
      list(power_analyses = list(list(
        power_type = "a priori", statistical_test = "independent samples t-test",
        sample_size = 128, alpha_level = 0.05, power = 0.8, effect_size = 0.5,
        effect_size_metric = "Cohen's d", software = "POWSIM v4.1")))
    }
  ), class = "Chat")
  testthat::local_mocked_bindings(chat = .classified(mock), .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))

  # the wording of the failed paragraph leaves no doubt that it reports a
  # power analysis, so it is kept with what the rules read
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$software, c("POWSIM", NA))
  expect_equal(mo$table$complete, c(TRUE, FALSE))
  # the failed paragraph is reported, and turns a green result yellow
  expect_match(mo$summary_text, "1 of 2 paragraphs could not be checked by the LLM",
               fixed = TRUE)
  expect_true(any(grepl("could not be checked", mo$report, fixed = TRUE)))
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$power_unchecked[order(mo$summary_table$paper_id)],
               c(0, 1)[order(paper_id(paper))])
})

test_that("power's fallback uses the module's own schema, and a field no answer gives is missing (U108)", {
  # the fallback downloaded its schema from scienceverse.org (failing
  # offline); a field missing from every answer was skipped by any_of(),
  # which could mark the analysis complete
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)
  paper <- test_paper(text = "An a priori power analysis indicated 64 participants per group, d = 0.5.")
  prompts <- character(0)
  testthat::local_mocked_bindings(
    chat = function(..., system_prompt = NULL) {
      prompts <<- c(prompts, system_prompt %||% "")
      structure(list(
        chat_structured = function(text, type) stop("HTTP 400: json_validate_failed"),
        chat = function(text, echo = FALSE) if (.is_classification(system_prompt)) "```json\n{\"quote\":\"\",\"whose_study\":\"own_study\",\"role\":\"set_out\",\"explanation\":\"\"}\n```" else paste0(
          "```json\n[{\"power_type\":\"apriori\",\"statistical_test\":\"unpaired t-test\",",
          "\"sample_size\":128,\"effect_size\":0.5,\"effect_size_metric\":\"Cohen's d\"}]\n```")
      ), class = "Chat")
    }, .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(mo$table$power_type, "apriori")
  expect_false(isTRUE(mo$table$complete))    # alpha, power and software were not given
  expect_true(any(grepl("\"title\": \"Power Analyses\"", prompts, fixed = TRUE)))
})

test_that("power: the llm argument sets the model for this module only (#894)", {
  module <- "power"
  withr::local_options(metacheck.llm.use = FALSE, metacheck.llm.cache = FALSE)
  llm_model("groq/llama-3.3-70b-versatile")
  paper <- test_paper(text = "The a priori power analysis determined a sample size of 15 in each group for 80% power with a medium effect size.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "sample size of 15" = list(power_analyses = list(list(
        power_type = "apriori", sample_size = 30, power = 0.8
      )))
    ))), .package = "ellmer")

  # the model is off globally: only llm = TRUE asks it (without it the rules
  # read the number per group; the paragraph gives no alpha level)
  mo <- module_run(paper, module)
  expect_equal(mo$table$sample_size, "15")
  expect_equal(mo$table$sample_size_is, "per group")
  expect_false(mo$table$complete)
  mo <- module_run(paper, module, llm = TRUE)
  expect_equal(mo$table$sample_size, "30")
  expect_false(llm_use())

  # the model is on globally: llm = FALSE keeps this module from asking it
  llm_use(TRUE)
  mo <- module_run(paper, module, llm = FALSE)
  expect_equal(mo$table$sample_size, "15")
  expect_true(llm_use())

  # in a series, ethics_check reads the result power made with its own value
  llm_use(FALSE)
  out <- report_module_run(paper, c("power", "ethics_check"),
                           args = list(power = list(llm = TRUE)))
  expect_equal(out$power$table$sample_size, "30")
  expect_true(out$power$llm)
  expect_false(out$ethics_check$llm)
})

test_that("power: the points of a paragraph tell a reported power analysis from other text about power", {
  reported <- c(
    "An a priori power analysis in G*Power indicated that 128 participants were required to detect d = 0.5 with 80% power at an alpha level of .05.",
    "With our final sample of 139 participants we had 95% power to detect r = .30.",
    # no word "power"
    "Our final sample (N = 836) provided an 80% chance to detect effects of size d = 0.20."
  )
  other <- c(
    "Peak power output was measured during the 30-s cycling sprint.",
    "The original study had 33% power to detect an effect of this size, so the replication used a larger sample.",
    "The small sample limited the statistical power of our analyses.",
    "Imagine you had 40 participants in each group and wanted 80% power."
  )
  expect_true(all(.power_points(reported) >= 8))
  expect_true(all(.power_points(other) < 8))
  # a heading about participants or method adds points, a missing heading none
  expect_equal(.power_points(reported[1], "Participants") - .power_points(reported[1], NA), 2)
  # every paragraph the points are computed for is found by the wide search
  expect_true(all(grepl(.power_wide_pattern(), reported, perl = TRUE, ignore.case = TRUE)))
})

test_that("power: alpha, power, sample size and software are read from the text", {
  text <- "An a priori power analysis in G*Power 3.1 (Faul et al., 2007) showed that a sample size of 128 participants would provide 80% power to detect d = 0.5 at \u03b1 = .05."
  expect_equal(.power_rule_alpha(text), 0.05)
  expect_equal(.power_rule_power(text), 0.8)
  expect_equal(.power_rule_n(text), list(value = 128, status = "value", per_group = NA_real_))
  expect_equal(.power_rule_software(text), "G*Power")

  # two different values: the rule gives none
  expect_true(is.na(.power_rule_power("We had 80% power for the main effect and 60% power for the interaction.")))
  expect_true(is.na(.power_rule_alpha("No alpha level is given here.")))
  expect_equal(.power_rule_alpha("at a significance level of 5%"), 0.05)
  expect_equal(.power_rule_power("power (1 - \u03b2) = .95"), 0.95)

  # only a number per group: the total cannot be told
  n <- .power_rule_n("The power analysis indicated that 64 participants per group were needed to detect d = 0.5.")
  expect_equal(n$status, "per_group")
  expect_true(is.na(n$value))
  # an explicit total goes before the number per group
  n <- .power_rule_n("The power analysis indicated that 64 participants per group (128 in total) were needed to detect d = 0.5.")
  expect_equal(n[c("value", "status")], list(value = 128, status = "value"))
  expect_equal(.power_rule_n("We collected data in spring.")$status, "none")

  # software: written together with its version, a name that is also a word,
  # and a named tool before "simulation"
  expect_equal(.power_rule_software("We used G*Power3 for this."), "G*Power")
  expect_true(is.na(.power_rule_software("All participants passed the attention check, and the proper order was used.")))
  expect_equal(.power_rule_software("Sample size was computed in PASS 15."), "PASS")
  expect_equal(.power_rule_software("A simulation-based power analysis with the simr package."), "simr")
  expect_equal(.power_rule_software("Power was estimated by Monte Carlo simulation."), "simulation")
  expect_equal(.power_rule_software("We used TOSTER and Minitab for the power analysis."), "TOSTER, Minitab")
  # a general statistics program counts only in a sentence about power or sample size
  expect_true(is.na(.power_rule_software("The sample size came from a power analysis. Data were analysed using Stata 17.")))
  expect_equal(.power_rule_software("The power analysis was run in Stata 17."), "Stata")
  # the program, not the words "more power"
  expect_equal(.power_rule_software("A sensitivity analysis with More-Power 6.0 was run."), "Morepower")
  expect_true(is.na(.power_rule_software("A larger sample would give more power to detect the effect.")))
  expect_equal(.power_rule_software("Power was simulated with DeclareDesign."), "DeclareDesign")
  expect_equal(.power_rule_software("Power was computed with multiTree."), "multiTree")
})

test_that("power: the type of power analysis is read from the wording", {
  type <- function(x) .power_rule_type(x)
  expect_equal(type("A power analysis indicated that 128 participants were needed to detect d = 0.5 with 80% power."), "apriori")
  # power for a sample that was already there, with an assumed effect, is a sensitivity analysis
  expect_equal(type("With our final sample of 139 participants we had 95% power to detect r = .30."), "sensitivity")
  expect_equal(type("A sensitivity analysis showed that the smallest effect we could detect with 80% power was d = 0.24."), "sensitivity")
  expect_equal(type("Observed power for this effect was .62."), "posthoc")
  # a sample size and the power it gives, and nothing about which came first
  expect_equal(type("We preregistered a target sample size of N = 60, which provides 80% power for paired effects of dz = 0.37."), "unclear")
  # "not determined a priori" is not an a priori analysis
  expect_equal(type("The sample size was not determined a priori. This sample provided 80% power to detect d = 0.4."), "sensitivity")
  expect_equal(type("An a priori power analysis required 64 participants. A sensitivity power analysis showed that 64 participants gave 80% power for d = 0.5."), "several")
  # how the participants were found says nothing about the type
  expect_equal(type("A power analysis indicated that 400 participants would be necessary to detect f2 = 0.02 with 80% power. We recruited a convenience sample."), "apriori")
  # the sample size came from the power analysis
  expect_equal(type("A sample size of 300 participants per cell was predetermined using power simulations from pilot data."), "apriori")
  expect_equal(type("The sample size was selected after power calculations showing that N = 96 gives 85% power to detect d = .31."), "apriori")
  expect_equal(type("Based on power analyses, we estimated that 500 participants would provide 90% power to detect a small effect."), "apriori")
  expect_equal(type("For a power of .95 and an effect of f2 = .30, the analysis pointed to a minimum of 38 respondents."), "apriori")
  # the sample was there first
  expect_equal(type("This sample size is sufficient to detect r = .32 with a statistical power of .80."), "sensitivity")
  expect_equal(type("The study had approximately 85% power to detect a correlation of .20."), "sensitivity")
  expect_equal(type("The final sample size was 275, yielding 94% power to detect d = .43."), "sensitivity")
  # called post hoc, but about the effects that can be detected
  expect_equal(type("A post hoc power analysis indicated 80% power to detect effects of about .20."), "sensitivity")
  expect_equal(type("A post hoc power analysis showed a power of .62 to detect the effect of condition."), "posthoc")
  expect_equal(type("Power is discussed in the next section."), "none")
})

test_that("power: the rules' answers go before the model's, and unclear statements are reported", {
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  # the model calls a sensitivity analysis a priori and gives no alpha or software
  paper <- test_paper(text = "With our final sample of 139 participants we had 95% power to detect r = .30 at an alpha level of .05, as computed with the pwr package.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "139 participants" = list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "correlation", sample_size = 139,
        sample_size_is = "total", power = 0.95, effect_size = 0.3,
        effect_size_metric = "r")))
    ))), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(mo$table$power_type, "sensitivity")
  expect_equal(mo$table$alpha_level, "0.05")
  expect_equal(mo$table$software, "pwr")
  expect_equal(mo$table$sample_size_is, "total")
  expect_true(mo$table$complete)
  expect_equal(mo$traffic_light, "green")
  expect_true(any(grepl("smallest effect size of interest", mo$report, fixed = TRUE)))

  # a sample size and the power it gives: the type cannot be told, and the
  # model does not know whether the number is the total or per group
  paper <- test_paper(text = "We preregistered a target sample size of N = 60, which provides 80% power for paired effects of dz = 0.37 at an alpha level of .05, computed in G*Power.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "target sample size" = list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "paired t-test", sample_size = 60,
        sample_size_is = "unclear", alpha_level = 0.05, power = 0.8, effect_size = 0.37,
        effect_size_metric = "Cohen's d")))
    ))), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(mo$table$power_type, "unknown")
  # the alpha level, the power and the effect size are there; the light is
  # yellow because the type cannot be told
  expect_true(mo$table$complete)
  expect_equal(mo$table$light, "yellow")
  expect_equal(mo$traffic_light, "yellow")
  expect_true(mo$table$type_unclear)
  expect_true(any(grepl("gives a sample size and the power it provides", mo$report, fixed = TRUE)))
  # the rules read N = 60 as the total, so the report does not ask which it is
  expect_equal(mo$table$sample_size_is, "total")

  # the rules read no number, and the model does not know whether its number
  # is the total or per group: the report asks
  paper <- test_paper(text = "An a priori power analysis in G*Power showed that 60 would give 80% power to detect d = 0.37 at an alpha level of .05.")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "that 60 would" = list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "paired t-test", sample_size = 60,
        sample_size_is = "unclear", alpha_level = 0.05, power = 0.8, effect_size = 0.37,
        effect_size_metric = "Cohen's d")))
    ))), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(mo$table$sample_size_is, "unclear")
  expect_true(any(grepl("total sample size or the sample size per group", mo$report, fixed = TRUE)))

  # the model sees no power analysis in a paragraph of the Method section
  # whose wording leaves no doubt: it is kept, with what the rules read
  paper <- test_paper(text = "An a priori power analysis in G*Power indicated that 128 participants were required to detect d = 0.5 with 80% power at an alpha level of .05.")
  paper$section$section_type <- "method"
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list()), .no_power), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$verdict, "clear")
  expect_equal(mo$table$power_type, "apriori")
  expect_equal(mo$table$sample_size, "128")
  # every value was found by the rules: green
  expect_equal(mo$traffic_light, "green")

  # the same paragraph outside the Method section: the model decides
  paper$section$section_type <- "discussion"
  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 0)
})

test_that("power: the verdict follows from the model's classification", {
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  text <- c(
    own = "We aimed for 150 participants, which gives 90% power to detect d = 0.3 according to a power analysis.",
    refers = "The effect was smaller than the effect size of d = 0.3 that our power analysis assumed for 90% power.",
    others = "The original study of 40 participants had only 35% power to detect the effect size it reported.",
    methods = "With 50 clusters the test reached 80% power for a slope of 0.3 in the power simulations.",
    caption = "Table 2. Power analysis: 90% power to detect d = 0.3 with 150 participants at an alpha level of .05."
  )
  paper <- test_paper(unname(text))
  paper$text$paragraph_id <- seq_along(text)
  seen <- character(0)
  answer <- function(input) {
    seen <<- c(seen, input)
    cls <- function(whose, role) list(quote = "", whose_study = whose, role = role, explanation = "")
    if (grepl("We aimed for", input, fixed = TRUE)) return(cls("own_study", "set_out"))
    if (grepl("smaller than", input, fixed = TRUE)) return(cls("own_study", "refers_back"))
    if (grepl("original study", input, fixed = TRUE)) return(cls("other_studies", "set_out"))
    if (grepl("clusters", input, fixed = TRUE)) return(cls("methods_or_example", "set_out"))
    stop("the caption is not sent to the model")
  }
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "We aimed for" = list(power_analyses = list(list(
        power_type = "apriori", sample_size = 150, power = 0.9, effect_size = 0.3,
        effect_size_metric = "Cohen's d")))
    )), answer), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 1)
  expect_match(mo$table$text, "We aimed for", fixed = TRUE)
  expect_equal(mo$table$verdict, "set_out")
  expect_equal(mo$table$whose_study, "own_study")
  expect_equal(mo$table$effect_size, "0.3")

  # the model gets the facts about the manuscript and the heading before the
  # paragraph
  expect_true(all(grepl("^Facts about the manuscript\\. Title: Test Paper\\. p-values: 0\\.", seen)))
  expect_true(all(grepl("Section heading: Test", seen, fixed = TRUE)))
})

test_that("power: a paragraph the model could not classify is reported as not checked", {
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  text <- c(
    "An a priori power analysis in G*Power indicated that 128 participants were required to detect d = 0.5 with 80% power at an alpha level of .05.",
    "We aimed for 150 participants, which gives 90% power to detect d = 0.3 according to a power analysis."
  )
  paper <- test_paper(text)
  paper$text$paragraph_id <- 1:2
  # the answer to the first paragraph names no class
  answer <- function(input) {
    if (grepl("G*Power", input, fixed = TRUE)) return(list(quote = "", explanation = ""))
    .set_out
  }
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list(
      "We aimed for" = list(power_analyses = list(list(
        power_type = "apriori", sample_size = 150, power = 0.9)))
    )), answer), .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))
  # its wording leaves no doubt, so it is kept with what the rules read
  expect_equal(nrow(mo$table), 2)
  expect_setequal(mo$table$verdict, c("set_out", "unchecked"))
  expect_equal(mo$summary_table$power_unchecked, 1)
  expect_match(mo$summary_text, "1 of 2 paragraphs could not be checked by the LLM", fixed = TRUE)
})

test_that("power: facts about the manuscript, captions and clear paragraphs", {
  # captions
  expect_equal(.pw$.power_is_caption(
    c("Table 2. Power for each scenario.", "Figures show power.", "We report power in Table 2.", "Power was 80%."),
    c("Results", NA, "Method", "Table 4")),
    c(TRUE, FALSE, FALSE, TRUE))
  expect_true(.pw$.power_is_caption("Fig. 3 Power curves", ""))

  # clear paragraphs: only in the Method section, and not about a replication
  clear <- "An a priori power analysis in G*Power indicated that 128 participants were required to detect d = 0.5 with 80% power at an alpha level of .05."
  expect_true(.pw$.power_is_clear(clear, "Participants", "method"))
  expect_false(.pw$.power_is_clear(clear, "Participants", "discussion"))
  expect_false(.pw$.power_is_clear(paste(clear, "The original study had 40 participants."), "Participants", "method"))
  expect_false(.pw$.power_is_clear("The study may have been underpowered.", "Participants", "method"))

  # facts
  paper <- test_paper(c(
    "Experiment 1 tested 40 participants. The effect was significant, t(38) = 2.5, p = .017.",
    "A power analysis was run by simulation.",
    "Smith, J. (2020). A study with p < .05 and many participants."))
  paper$text$paragraph_id <- 1:3
  paper$text$section_id <- c(1L, 1L, 2L)
  paper$section <- data.frame(section_id = 1:2, header = c("Method", "References"),
                              section_type = c("method", "references"))
  facts <- .pw$.power_paper_facts(paper)
  expect_equal(facts$title, "Test Paper")
  expect_equal(facts$counts$p, 1)            # the reference list is not counted
  expect_equal(facts$counts$tests, 1)
  expect_equal(facts$counts$participants, 1)
  expect_equal(facts$counts$simulation, 1)
  expect_equal(facts$n_studies, 0)

  potential <- data.frame(paper_id = c(paper$paper_id, "another paper"),
                          section_id = 1L, paragraph_id = 2L)
  known <- .pw$.power_facts(paper, potential)
  expect_match(known$facts[1], "Test results: 1. Mentions of participants: 1. Mentions of simulation: 1. Separate studies named in headings: 0. The paragraph is in: the only study or no study.", fixed = TRUE)
  expect_equal(known$facts[2], "Facts about the manuscript: not available.")
  expect_equal(known$study, c(NA_character_, NA_character_))
})

test_that("power: a statement that no power analysis was done is reported when none is found", {
  stated <- c(
    "No a priori power analysis was conducted; we recruited as many participants as possible.",
    "We did not conduct a power analysis for this study.",
    "A power analysis was not performed before data collection.",
    "The sample size was determined by feasibility rather than by an a priori power analysis.",
    "No sample size calculation was performed for this study."
  )
  expect_true(all(.pw$.power_none_stated(stated)))
  expect_false(any(.pw$.power_none_stated(c(
    "An a priori power analysis was conducted in G*Power.",
    "If you did not perform an a priori power analysis, you can report a sensitivity analysis.",
    "Many researchers do not conduct power analyses.",
    "There was no power difference between the conditions."
  ))))

  llm_use(FALSE)
  paper <- test_paper(stated[1])
  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$traffic_light, "info")
  expect_match(mo$summary_text, "states that no power analysis was performed", fixed = TRUE)
  expect_equal(mo$summary_table$power_none_stated, 1)
  expect_true(any(grepl("sensitivity power analysis", mo$report, fixed = TRUE)))

  # a paper that says so, and then reports a sensitivity analysis: the power
  # analysis is reported, the statement is not
  paper <- test_paper(paste(stated[1], "A sensitivity power analysis in G*Power showed that our sample of 120 participants gave 80% power to detect d = 0.26 at an alpha level of .05."))
  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$summary_table$power_none_stated, 0)
  expect_no_match(mo$summary_text, "no power analysis was performed", fixed = TRUE)

  # a caption with a power analysis is not reported
  mo <- module_run(test_paper("Table 2. An a priori power analysis in G*Power indicated that 128 participants were required to detect d = 0.5 with 80% power at an alpha level of .05."), "power")
  expect_equal(nrow(mo$table), 0)

  # no statement
  mo <- module_run(test_paper("I love to power pose."), "power")
  expect_equal(mo$summary_table$power_none_stated, 0)
  expect_equal(mo$traffic_light, "na")

  # with a model: not when the model says the paragraph is teaching text
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)
  paper <- test_paper("We did not conduct a power analysis when designing the example study; entering 40 for N gives 80% power to detect d = 0.63.")
  teaching <- list(quote = "", whose_study = "methods_or_example", role = "set_out", explanation = "")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list()), teaching), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$power_none_stated, 0)
  remark <- list(quote = "", whose_study = "own_study", role = "remark", explanation = "")
  testthat::local_mocked_bindings(
    chat = .classified(.mock_structured_chat(list()), remark), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(mo$summary_table$power_none_stated, 1)
  expect_equal(mo$traffic_light, "info")
})

test_that("power: the studies of a paper without a power analysis are named", {
  llm_use(FALSE)
  set_out <- "An a priori power analysis in G*Power showed that 128 participants were needed for 80% power to detect d = 0.5 with an alpha level of .05."
  paper <- test_paper(c("We report three studies.", set_out,
                        "Sixty people took part.", "Ninety people took part.",
                        "The studies agree."))
  paper$text$paragraph_id <- 1:5
  paper$text$section_id <- 1:5
  paper$section <- data.frame(
    section_id = 1:5,
    header = c("Introduction", "Study 1", "Study 2", "Study 3", "General Discussion"),
    section_type = c("intro", "method", "method", "method", "discussion"))

  mo <- module_run(paper, "power")
  expect_equal(mo$table$study, "ex1")
  expect_equal(mo$summary_table$power_studies, 3)
  expect_equal(mo$summary_table$power_studies_without, 2)
  expect_true(any(grepl("name 3 separate studies. We found a power analysis in the text of Study 1, and none in the text of Study 2 and Study 3.",
                        mo$report, fixed = TRUE)))

  # a power analysis outside the text of a single study
  paper$text$section_id <- c(1L, 1L, 3:5)
  mo <- module_run(paper, "power")
  expect_true(any(grepl("We found no power analysis in the text of Study 1, Study 2 and Study 3. 1 power analysis is reported in a part of the manuscript that belongs to no single study",
                        mo$report, fixed = TRUE)))

  # a study with parts ("Study 2a", "Study 2b") is not counted next to them,
  # and a power analysis in its own text holds for each part
  paper$section$header <- c("Study 1", "Study 2", "Study 2a", "Study 2b", "General Discussion")
  paper$text$section_id <- c(1L, 2L, 3:5)
  mo <- module_run(paper, "power")
  expect_equal(mo$summary_table$power_studies, 3)
  expect_true(any(grepl("We found a power analysis in the text of Study 2a and Study 2b, and none in the text of Study 1.",
                        mo$report, fixed = TRUE)))
  paper$section$header <- c("Introduction", "Study 1", "Study 2", "Study 3", "General Discussion")

  # nothing is said when every study has one, or the paper has one study
  paper$text$text[3:4] <- set_out
  paper$text$section_id <- 1:5
  mo <- module_run(paper, "power")
  expect_equal(mo$summary_table$power_studies_without, 0)
  expect_false(any(grepl("separate studies", mo$report, fixed = TRUE)))
  paper$section$header <- c("Introduction", "Method", "Results", "Discussion", "Conclusion")
  mo <- module_run(paper, "power")
  expect_true(is.na(mo$summary_table$power_studies))
  expect_false(any(grepl("separate studies", mo$report, fixed = TRUE)))
})

# the tests above switch the language model on: switch it off, so that the
# test files that follow do not ask a real model
llm_use(FALSE)

test_that("power: more wordings of alpha, power and sample size are read", {
  expect_equal(.power_rule_alpha("We used an \u03b1 error of 5% in the power analysis."), 0.05)
  expect_equal(.power_rule_alpha("The power analysis assumed a .05 criterion for significance."), 0.05)
  expect_equal(.power_rule_power("The sample gave us .80 power to detect the effect."), 0.8)
  expect_equal(.power_rule_power("We aimed for a power (80%) to detect a medium effect."), 0.8)

  # a required number counts in any sentence
  n <- .power_rule_n("The required sample size was 90 participants.")
  expect_equal(n$value, 90)
  expect_equal(n$status, "value")
  n <- .power_rule_n("The power analysis indicated that 128 participants would be needed.")
  expect_equal(n$value, 128)
  # a number of people who happen to be there counts only in a sentence about power
  expect_equal(.power_rule_n("With 200 participants we ran the study in spring.")$status, "none")
  expect_equal(.power_rule_n("With 200 participants we had 80% power to detect d = 0.4.")$value, 200)
  # one number per group is kept apart from the total
  n <- .power_rule_n("The power analysis indicated that 64 participants per group were needed to detect d = 0.5.")
  expect_equal(n$per_group, 64)
})

test_that("power: effect size, its measure and the test are read from the text", {
  es <- .power_rule_es("An a priori power analysis showed that 128 participants give 80% power to detect d = 0.5.")
  expect_equal(es$value, 0.5)
  expect_equal(es$metric, "Cohen's d")
  es <- .power_rule_es("The power analysis assumed a partial eta squared of .06.")
  expect_equal(es$metric, "partial eta squared")
  # two different effect sizes: no value
  expect_true(is.na(.power_rule_es("We had 80% power to detect d = 0.5 for the first test and d = 0.3 for the second.")$value))
  # a number that is not in a sentence about power or effect sizes
  expect_true(is.na(.power_rule_es("The groups differed, d = 0.5.")$value))

  expect_equal(.power_rule_test("The power analysis for a paired t-test indicated 34 participants."), "paired t-test")
  expect_equal(.power_rule_test("The sample size was computed for a 2 (group) \u00d7 3 (time) mixed ANOVA with 80% power."), "2-way ANOVA")
  expect_true(is.na(.power_rule_test("The intraclass correlation was high, and power was 80%.")))
  expect_true(is.na(.power_rule_test("We had 80% power for the t-test and for the regression.")))

  # without the model the table carries what the rules read
  table <- .power_rules_table(data.frame(text = "An a priori power analysis for an independent samples t-test showed that 128 participants give 80% power to detect d = 0.5 at \u03b1 = .05."))
  expect_equal(table$effect_size, "0.5")
  expect_equal(table$effect_size_metric, "Cohen's d")
  expect_equal(table$statistical_test, "unpaired t-test")
  expect_equal(table$sample_size, "128")
})

test_that("power: alpha, effect size and software in further wordings", {
  expect_equal(.power_rule_alpha("We needed 30 participants for 95% power at a 0.05 significance level."), 0.05)
  expect_equal(.power_rule_alpha("Assuming an alpha error probability of 0.05 and a power of 0.80, 15 participants were needed."), 0.05)
  expect_equal(.power_rule_alpha("The power analysis used \u03b1 equal to .05."), 0.05)
  expect_equal(.power_rule_alpha("The required sample size to detect an effect size of d = 0.50 at p < .05 was 54."), 0.05)
  expect_equal(.power_rule_alpha("Forty participants give 80% power to detect the difference at a false positive rate of 5%."), 0.05)
  expect_equal(.power_rule_alpha("The power analysis used a power of 0.90 and a Type I error probability for the test of the null hypothesis, 0.05."), 0.05)
  expect_true(is.na(.power_rule_alpha("We controlled the Type I error rate and aimed for an effect size of 0.15.")))
  expect_equal(.power_rule_alpha("We needed 444 cases for a power of 90% and an alpha risk of 5%."), 0.05)
  expect_equal(.power_rule_alpha("Using G*Power (\u03b1 error prob = 0.05), 11 participants were needed per group."), 0.05)
  expect_equal(.power_rule_alpha("Using an \u03b1-level (.05) and a desired power (.80), we computed the sample size."), 0.05)
  expect_equal(.power_rule_alpha("The sample gives a power of 90% on a 5% significance level."), 0.05)
  expect_equal(.power_rule_alpha("A sample of 200 gives a power of .8 (\u0251=.05, two-tailed)."), 0.05)
  # not Cronbach's alpha, not alpha power in EEG, not another number named in between
  expect_true(is.na(.power_rule_alpha("Cronbach's alpha was .15 in the pilot, and power was 80%.")))
  expect_true(is.na(.power_rule_alpha("The power analysis used alpha and an effect size of 0.15.")))
  # a p-value of a result is not an alpha level
  expect_true(is.na(.power_rule_alpha("The effect was significant, p < .05, and power was 80%.")))

  # the symbol in parentheses, and the value later in the sentence
  es <- .power_rule_es("A sensitivity analysis showed that the smallest effect size (f) that could be detected with this sample size was .12.")
  expect_equal(es$value, 0.12)
  expect_equal(es$metric, "Cohen's f")
  # "was 119" is not the effect size w
  expect_true(is.na(.power_rule_es("The power analysis indicated that our required sample size was 119.")$value))
  # an effect size that other studies found is set aside for the one that is assumed
  es <- .power_rule_es("Smith et al. (2010) reported effect sizes of d = 0.80. We ran a power analysis to detect d = 0.40 with 90% power.")
  expect_equal(es$value, 0.4)
  # the sentences about power point back to the one effect size in the paragraph
  es <- .power_rule_es("The original effect was moderate (Cohen's d = 0.43). A power analysis indicated that 136 participants were required to detect such an effect.")
  expect_equal(es$value, 0.43)
  expect_equal(es$metric, "Cohen's d")
  # the first of two equivalent effect sizes, and not the correlation among repeated measures
  expect_equal(.power_rule_es("We planned to detect an effect size of f = .20 (equivalent to \u03b7\u00b2 = .039) at 80% power.")$value, 0.2)
  expect_equal(.power_rule_es("The power analysis used a medium effect size (f = 0.25) and a correlation among repeated measures of r = 0.5.")$value, 0.25)

  expect_equal(.power_rule_software("The sample size was computed with the Power Analysis and Sample Size software."), "PASS")
  expect_equal(.power_rule_software("Power analyses were performed using the MATLAB function sampsizepwr."), "MATLAB")
  expect_true(is.na(.power_rule_software("All analyses were performed in MATLAB. Power was 80%.")))
  expect_equal(.power_rule_software("We determined the sample size with an online sample size calculator."), "calculator")
  expect_equal(.power_rule_software("The power analysis was run in the Superpower Shiny app."), "Superpower")
})

test_that("power: names of tests as G*Power writes them", {
  expect_equal(.power_rule_test("A sensitivity analysis for a two-tailed t-test (difference between two independent means) showed 80% power for d = 0.4."), "unpaired t-test")
  expect_equal(.power_rule_test("The a priori power analysis was for the comparison of two dependent means."), "paired t-test")
  expect_equal(.power_rule_test("The power analysis was run for a repeated-measures ANOVA (within-between interaction)."), "2-way ANOVA")
  expect_equal(.power_rule_test("The power analysis (two-tailed Pearson product-moment correlation, power = 0.80) gave 84 participants."), "correlation")
  expect_equal(.power_rule_test("We had 80% power to detect a correlation between the two scales of r = .25."), "correlation")
  # a t test without its kind is none of the listed tests
  expect_true(is.na(.power_rule_test("The power analysis for a one-tailed t test indicated 60 participants.")))
})

test_that("power: without the model, a paragraph is parted into its power analyses", {
  two <- "An a priori power analysis in G*Power showed that a sample size of 28 participants would achieve a power of .80 for detecting effects of f = 0.25 at \u03b1 = .05. With the final sample size of 17, a sensitivity analysis showed that the study could detect effects of f = 0.33 with a power of .80."
  expect_length(.power_split(two), 2)
  table <- .power_rules_table(data.frame(text = two))
  expect_equal(table$power_type, c("apriori", "sensitivity"))
  expect_equal(table$sample_size, c("28", "17"))
  expect_equal(table$effect_size, c("0.25", "0.33"))
  # the second part has no alpha level of its own: that of the paragraph
  expect_equal(table$alpha_level, c("0.05", "0.05"))
  # the whole paragraph stays the text of both rows
  expect_equal(table$text, c(two, two))

  # a remark about the same analysis is not a new part
  one <- "An a priori power analysis showed that 128 participants give 80% power to detect d = 0.5. This sample size is therefore sufficient to detect the expected effect."
  expect_length(.power_split(one), 1)
  # scenarios of one analysis are not parted
  scenarios <- "For a d of 0.4 we had 62% power. For a d of 0.2 we had 14% power. For a d of 0.5 we had 84% power."
  expect_length(.power_split(scenarios), 1)
})

test_that("power: several values of one kind are reported, not missing", {
  listed <- "For the ANOVAs with a medium effect size of f = .25 and \u03b1 = .05, post hoc power analyses revealed a power of .78 for Study 1, .75 for Study 2, and .69 for Study 3."
  expect_true(is.na(.power_rule_power(listed)))
  expect_equal(.power_rule_power(listed, all = TRUE), c(0.78, 0.75, 0.69))
  table <- .power_rules_table(data.frame(text = listed))
  expect_equal(nrow(table), 1)
  # all of them, in the column of the one value, as text
  expect_equal(table$power, "0.78, 0.75, 0.69")
  expect_equal(table$effect_size, "0.25")
  expect_false("several_values" %in% names(table))
  expect_true(all(is.na(.power_rule_several("An a priori power analysis showed that 128 participants give 80% power to detect d = 0.5."))))
  # a single value is text as well, and as.numeric() gives the number
  one <- .power_rules_table(data.frame(text = "An a priori power analysis showed that 128 participants give 80% power to detect d = 0.5 at \u03b1 = .05."))
  expect_equal(c(one$sample_size, one$alpha_level, one$power, one$effect_size), c("128", "0.05", "0.8", "0.5"))

  # the report shows them
  withr::local_options(metacheck.llm.use = FALSE)
  mo <- module_run(test_paper(text = listed), "power", llm = FALSE)
  expect_true(any(grepl("0.78, 0.75, 0.69", mo$report, fixed = TRUE)))
  expect_equal(mo$table$power, "0.78, 0.75, 0.69")
})

test_that("power: effect sizes in further wordings", {
  es <- function(x) .power_rule_es(x)$value
  # the symbol in parentheses after the word
  expect_equal(es("With this sample we can detect effects (fs) greater than .09 with a power of .90."), 0.09)
  expect_equal(es("The power analysis was set to detect a small correlation (r) of 0.15 with 90% power."), 0.15)
  # in words
  expect_equal(es("A sample of 100 gives sufficient power to detect a correlation of roughly .30."), 0.3)
  expect_equal(.power_rule_es("A sample of 100 gives sufficient power to detect a correlation of roughly .30.")$metric, "other")
  expect_equal(es("The power analysis recommended 40 participants for a power of 0.95 and a medium-size effect of 0.3."), 0.3)
  expect_equal(es("The analysis showed that effect sizes with magnitudes of .06 could be detected with this sample size."), 0.06)
  expect_equal(es("The power analysis used a power of .90, an effect size, or d, of .30, and an \u03b1 of .05."), 0.3)
  expect_equal(es("Simulations with standardized mean differences of 0.31 achieved 80% power."), 0.31)
  # a regression weight, but not the beta of the power or of the type II error
  expect_equal(es("The design had 80% power to detect a small effect of the condition (\u03b2 = 0.30)."), 0.3)
  expect_equal(es("We had 90% power to detect a standardized cross-lagged effect of b' = 0.15."), 0.15)
  expect_true(is.na(es("The sample size was computed with \u03b1 = .05 and \u03b2 = .20.")))
  expect_true(is.na(es("The sample gives a power of 1 - \u03b2 = .80 for the planned test.")))
  # a range gives both ends
  expect_true(is.na(es("We had 90% power to detect effects (d) between 0.51 and 0.55.")))
  expect_equal(.power_rule_es("We had 90% power to detect effects (d) between 0.51 and 0.55.", all = TRUE), c(0.51, 0.55))
  expect_equal(.power_rule_es("The study could detect effects of approximately \u03b2 = .16-.27 with 80% power.", all = TRUE), c(0.16, 0.27))
  # the typographic minus sign, in a sentence the power analysis points back to
  expect_equal(es("In a pilot study this correlation (r) had a value of \u2212.36. Assuming this effect size, we needed 76 participants to achieve 90% power."), -0.36)
})

test_that("power: wordings met in a new batch of papers", {
  # letters of mathematical type and the dashes become plain
  expect_equal(.power_plain("\U0001D451\U0001D467 = 0.5, 1 \u2212 \U0001D6FD = 0.8, \U0001D6FC = .05"), "dz = 0.5, 1 - \u03b2 = 0.8, \u03b1 = .05")
  expect_equal(.power_plain("power"), "power")

  # alpha level
  al <- .power_rule_alpha
  expect_equal(al("The sample size was calculated with a significance value of 0.05 and a power of 0.80."), 0.05)
  expect_equal(al("The effect was tested with the planned sample and type I (0.05) and type II (0.20) error."), 0.05)
  expect_equal(al("The calculation used 80 % power and a 5 % type I error rate."), 0.05)
  expect_equal(al("The sample gives 80% power to detect a correlation of .17 at a p level of .05."), 0.05)
  expect_equal(al("We estimated that with 95% power, and p < 0.05, 52 participants had to be tested."), 0.05)
  expect_equal(al("The final sample was adequately powered (1-\u03b2 = 0.80; p = 0.05)."), 0.05)
  # a p value of a result is not an alpha level
  expect_true(is.na(al("The difference was significant, t(29) = 2.16, p = .04, and the power was low.")))

  # power
  pw <- .power_rule_power
  expect_equal(pw("The calculation was based on an alpha level of 0.05 and a power value of 0.85."), 0.85)
  expect_equal(pw("Our experiment had sufficient (80%) power to detect medium effects."), 0.8)
  expect_equal(pw("The study was sufficiently powered (80%) to detect a minimum effect size of d = 0.40."), 0.8)
  expect_equal(pw("A power analysis with an alpha of .05 and power equal to 90% indicated that we needed 266 participants."), 0.9)
  expect_equal(pw("Power was set to 90% and alpha to 5%."), 0.9)
  expect_equal(pw("Alpha was set to .05. Power was set to .80."), 0.8)
  expect_equal(pw("This sample gives us 100% power to detect an effect of this size."), 1)
  expect_equal(pw("The analysis resulted in an observed statistical power of 1.0."), 1)
  expect_equal(pw("The desired power (1\u2212\u03b2 error probability) was set at 0.80."), 0.8)
  expect_equal(pw("We assumed a moderate effect and a moderate-high power (\U0001D6FD= 0.90)."), 0.9)
  # "the power was 1 - beta = 0.8" is a power of 0.8, not of 1
  expect_equal(pw("The power was 1 \u2212 \u03b2 = 0.8 and the alpha level was 0.05."), 0.8)

  # sample size
  n <- function(text) .power_rule_n(text)$value
  expect_equal(n("We aimed to detect r = 0.10 with a power of .90, which suggested the total sample size of 1046."), 1046)
  expect_equal(n("A power analysis was conducted and indicated a sample of 64."), 64)
  expect_equal(n("The power calculation used alpha = 0.05 and power = 0.8, indicating 28 participants."), 28)
  expect_equal(n("The power analysis with a power of 0.8 was run, yielding N = 34."), 34)
  expect_equal(n("The minimum required sample size for the present study was therefore estimated in 44 players."), 44)
  expect_equal(n("Assuming a power of 0.90, the minimum required sample size was calculated as 10."), 10)
  expect_equal(n("The parameters were: alpha = 0.05; power = .85; sample size required = 10."), 10)
  expect_equal(n("For 90% power, an N of 809 would be required."), 809)
  expect_equal(n("With 95% power, 52 participants had to be tested."), 52)
  expect_equal(n("Based on a power analysis, the study required 222 participants to obtain 95% power."), 222)
  expect_equal(n("A minimum of 100 participants (50 per group) were required for 90% power."), 100)
  expect_equal(n("The sample could detect effects as small as 0.15 (n = 324, alpha = .05, 1 - beta = 0.90)."), 324)
  expect_equal(n("Given a power of .80, a total sample size of 382 students, and a Type I error rate of .05, the detectable effect was .20."), 382)
  expect_equal(n("On the basis of the same power analysis, we sought to recruit 67 participants."), 67)

  # effect size and its measure
  es <- function(text) .power_rule_es(text)$value
  expect_equal(es("The analysis assumed a moderate effect size (\U0001D451\U0001D467 = 0.5) and a power of 0.90."), 0.5)
  expect_equal(es("A sample of 34 was needed to detect a correlation of medium effect size (r = ~.4) with power of .80."), 0.4)
  expect_equal(es("The sample was sufficient to detect effect sizes (ds) as small as 0.154."), 0.154)
  expect_equal(es("The study had 80% power to detect any correlation greater than |.17|."), 0.17)
  expect_equal(.power_rule_es("The study had 80% power to detect any correlation greater than |.17|.")$metric, "other")
  expect_equal(es("The sample size of 30 was sufficiently powered to detect a medium effect size (\u22650.50)."), 0.5)
  expect_equal(es("A sample size of 12 would be required using a large effect size (ES = 0.38)."), 0.38)
  # a sentence that ends in "et al." does not hide the effect size before it
  expect_equal(es("Sample size was determined with a medium effect size of Cohen's f = 0.25, derived from the effect reported by Fang et al. (2022), with power = .80."), 0.25)
  # several values of one measure: no single value, but the measure
  r <- .power_rule_es("We would have 80% power to detect a small-to-medium effect, dz = 0.35\u20130.45.")
  expect_true(is.na(r$value))
  expect_equal(r$metric, "Cohen's d")
  # an effect size that is expected, in a sentence without the word power
  expect_equal(es("Prior research indicated a modest effect (Cohen's d = 0.24) (Moyn et al., 2013). Based on these findings, we anticipated a small effect (f = 0.14). Using G*Power with 80% power, we computed the sample size."), 0.14)

  # statistical test
  expect_equal(.power_rule_test("A sample size calculation was completed for a repeated measures ANOVA with within\u2013between interaction."), "2-way ANOVA")
  expect_equal(.power_rule_test("The power analysis was set as ANOVA: repeated measures, within \u2013 between interaction."), "2-way ANOVA")
  expect_equal(.power_rule_test("The study had 80% power to detect any correlation greater than .17."), "correlation")
  expect_equal(.power_rule_test("To estimate the sample size, two-sided correlation test power analyses were performed."), "correlation")
  expect_true(is.na(.power_rule_test("The required sample size was 54 to detect medium effects (f = .25), assuming a default correlation of r = .05 between the measures.")))

  # type
  expect_equal(.power_rule_type("On the basis of a statistical power analysis, we determined the ideal number of participants necessary for the study."), "apriori")
  expect_equal(.power_rule_type("A power analysis based on the effect size in Experiment 3 was conducted and indicated a sample of 64."), "apriori")
  expect_equal(.power_rule_type("We planned our sample size using the same power analysis as in Study 2."), "apriori")
  expect_equal(.power_rule_type("On the basis of the power analysis used in Study 1, we attempted to recruit 67 participants."), "apriori")
  expect_equal(.power_rule_type("A sample of 790 individuals was chosen on the basis of a power analysis for the expected effect."), "apriori")
  expect_equal(.power_rule_type("We chose this sample size to yield 80% power to detect a moderately large effect."), "apriori")
  expect_equal(.power_rule_type("With 95% power, 52 participants had to be tested."), "apriori")
  expect_equal(.power_rule_type("A sensitivity power analysis was performed instead of an a priori power calculation."), "sensitivity")
  expect_equal(.power_rule_type("A sample of 120 was realistic given our funding and allowed us to detect an effect of d = 0.55."), "sensitivity")
  expect_equal(.power_rule_type("The analysis resulted in an observed statistical power of 1.0."), "posthoc")

  # software
  expect_equal(.power_rule_software("We used PowerUp! for the power analysis."), "PowerUp")
  expect_equal(.power_rule_software("Power was computed with mc_power_med."), "mc_power_med")
  expect_equal(.power_rule_software("A power simulation was run in Mplus."), "Mplus")
  expect_true(is.na(.power_rule_software("The model was fitted in Mplus. The sample was large.")))
})

test_that("power: wordings met in a second new batch of papers", {
  # numbers written as words; "one", "two" and "three" stay words
  expect_equal(.power_number_words("Twenty-four adults and one hundred thirty-nine students in two groups"),
               "24 adults and 139 students in two groups")
  expect_equal(.power_number_words("a one-tailed test with seven items"), "a one-tailed test with 7 items")

  # power
  pw <- .power_rule_power
  expect_equal(pw("Observed power for the between-subjects analysis was .91."), 0.91)
  expect_equal(pw("The observed power for this effect was 47%."), 0.47)
  expect_equal(pw("The sample was planned to obtain statistical power at the recommended .80 level."), 0.8)
  expect_equal(pw("We assumed a medium effect size (f = 0.15) and power at the level of .90."), 0.9)
  expect_equal(pw("A sample of 25 would be needed to achieve 82% (95% confidence interval = [78.5, 85.5]) power."), 0.82)
  expect_equal(pw("The settings were an effect size of 0.5 and 1-\u03b2 err prob = 0.8."), 0.8)
  # the type II error: the power is one minus it
  expect_equal(pw("The number of participants was calculated with \u03b2 = 0.20, \u03b1 = 0.05 and an effect size of 0.6."), 0.8)
  expect_equal(pw("The error rates were set at \u03b1 = 0.05 and \u03b2 = 0.10."), 0.9)
  expect_equal(pw("We accepted a type II error of 0.20 and a type I error of 0.05."), 0.8)
  # the power written as beta
  expect_equal(pw("The minimal sample was based on an earlier study (d = .71, \u03b2 = .80, \u03b1 = .05)."), 0.8)
  # a regression weight is not a type II error, and "power for f = 0.25" is not a power
  expect_true(is.na(pw("We wanted to detect a small effect (\u03b2 = .10) in the regression.")))
  expect_equal(pw("Achieved power for f = 0.25 and n = 222: 0.96; the power was .96."), 0.96)

  # sample size
  n <- function(text) .power_rule_n(text)$value
  expect_equal(n("The sample size was calculated with an effect size of 0.50 and a power of 0.80, which required a minimum of 15 participants."), 15)
  expect_equal(n("We used an effect size of 0.3, which required a sample size of approximately 90 participants for 80% power."), 90)
  expect_equal(n("A power analysis determined that at least 99 samples would be necessary to detect such an effect."), 99)
  expect_equal(n("Detecting a small effect (f = .15) in an ANOVA requires a sample of N = 351."), 351)
  expect_equal(n("We aimed for a power of 95%, which indicated a requirement of 45 participants."), 45)
  expect_equal(n("At an alpha level of .05, the sample size needed to achieve the predicted effect was approximately 24 individuals."), 24)
  expect_equal(n("According to this analysis, a total number of ten participants was required."), 10)
  expect_equal(n("A minimum of forty-two athletes were required to reach a power of 0.8."), 42)
  expect_equal(n("A power analysis revealed that the sample should include approximately 34 participants."), 34)
  expect_equal(n("Our target, based on a priori power analyses, was 35."), 35)
  expect_equal(n("Calculations indicated that 34 completers would provide sufficient power to detect a medium effect."), 34)
  expect_equal(n("A sample size of N = 110 was found to be the minimum to provide at least 90% power."), 110)
  expect_equal(n("A power analysis determined that a sample of 160 would be adequate, assuming 80% power."), 160)
  expect_equal(n("The effect was d = 0.66, which would require a sample size of 39 participants to reach a power of 80%."), 39)
  expect_equal(n("With this design, a sample size of 35 could detect the effects with a power of 0.80."), 35)
  expect_equal(n("The analyses compute the smallest effect we could detect given the sample size (N = 152) and a power of 80%."), 152)
  # the sample that was collected is not the outcome of the analysis
  expect_equal(.power_rule_n("For a power of 0.9, 86 participants were needed in each condition, so this study (N = 300) was sufficiently powered.")$per_group, 86)
  # "this sample size" points back to the one number of participants in the paragraph
  expect_equal(n("Twenty-six students were tested. This sample size was determined with a power analysis for a medium effect and 80% power."), 26)
  # two numbers of participants: which one is meant cannot be told
  expect_true(is.na(n("We recruited 650 participants and analyzed 615 participants. This sample size was determined with a power analysis.")))
  # no reference back: the number of participants is not taken
  expect_true(is.na(n("We recruited 397 participants. The sample size was determined a priori with a power analysis.")))

  # effect size
  es <- .power_rule_es
  expect_equal(es("The sample size was calculated a priori based on ES of 0.50 and a power of 0.80.")$value, 0.5)
  expect_equal(es("We determined the sample size needed to detect a moderate correlation (i.e., 0.40) with 80% power.")$metric, "other")
  expect_equal(es("A sample size of 200 gives more than 80% power for effects of |\u03c1| = .20.")$value, 0.2)
  hr <- es("The sample size calculation was based on a postulated hazard ratio of 1.25 and 80% power.")
  expect_equal(hr$value, 1.25)
  expect_equal(hr$name, "hazard ratio")
  expect_equal(es("The power analysis was based on the effect in the pilot study (b = 0.12) and 80% power.")$metric, "unstandardised")
  expect_equal(es("Assuming a smaller coefficient of 0.15, we ran a simulation to estimate the power.")$value, 0.15)
  # a number of participants is not an effect size
  expect_true(is.na(es("The sample size needed to achieve the predicted effect size was approximately 24 individuals for 80% power.")$value))
  # the measure outside the known ones keeps its name in the table
  table <- .power_rules_table(data.frame(text = "The sample size calculation was based on an odds ratio of 2.5, 80% power and alpha = .05.", id = 1))
  expect_equal(table$effect_size_metric, "other")
  expect_equal(table$effect_size_metric_other, "odds ratio")

  # test
  tt <- .power_rule_test
  expect_equal(tt("A power analysis for a mixed ANOVA (2-level between subject variable, 3-level within subject variable) indicated 80 participants."), "2-way ANOVA")
  expect_equal(tt("The sample size was calculated for a repeated-measures analysis of variance with one between-subject factor (four groups) and one within-subject factor (time)."), "2-way ANOVA")
  expect_equal(tt("A sensitivity analysis for the main hypotheses (two-tailed correlations) showed 80% power for r = .27."), "correlation")
  expect_equal(tt("A power analysis for a two-tailed bivariate normal model correlation determined a required sample size of 29."), "correlation")
  expect_equal(tt("A two-sample calculation (pwr.t.test function in the pwr package) assumed d = .25 and 80% power."), "unpaired t-test")
  # a t test that is not said to be paired or unpaired stays open
  expect_true(is.na(tt("We ran a power analysis for a two-tailed t-test with 80% power.")))
  # a test named for the analysis of the data, outside the sentences about power, does not count
  expect_true(is.na(tt("The data were analysed with a regression model. The power analysis indicated 80 participants.")))

  # type
  ty <- .power_rule_type
  expect_equal(ty("We targeted recruitment of approximately 150 participants so that the study would have 80% power to detect an effect of f = .1."), "apriori")
  expect_equal(ty("A power analysis was conducted prior to data collection and is available online."), "apriori")
  expect_equal(ty("Based on a power analysis (see the section on statistical analyses for more details), and anticipating some dropouts between the two waves of the experiment, we recruited 300 participants."), "apriori")
  expect_equal(ty("The sample size was selected based on the ability to detect a moderate effect size (f = 0.33)."), "apriori")
  expect_equal(ty("A sensitivity analysis conducted in G*Power indicated that the current sample size is sufficient to detect a medium effect (r = 0.27) at 80% power."), "sensitivity")
  expect_equal(ty("Sample size was determined a priori based on available funding. A sensitivity power analysis indicated that the sample provided 80% power to detect associations as small as r = .12."), "sensitivity")
})

test_that("power: wordings met in a third new batch of papers", {
  # power
  pw <- .power_rule_power
  expect_equal(pw("The sample size was set so that there was an 80% chance of detecting the effect."), 0.8)
  expect_equal(pw("The analysis sample was powered at 80% to detect correlations of r = .28."), 0.8)
  expect_equal(pw("We could detect a medium effect size of .30 with a .90 level of power."), 0.9)
  expect_equal(pw("The calculation used a power and an alpha level of 0.80 and 0.05, respectively."), 0.8)
  expect_equal(pw("With the original sample size we achieved good power (around 80 %) for the main effect."), 0.8)
  expect_equal(pw("We assumed an alpha level of 0.05 and a beta level of 0.2."), 0.8)
  expect_equal(pw("The sample was sufficient to detect r = .27 at an alpha-rate of 5% and a beta-rate of 20%."), 0.8)
  expect_equal(pw("A sample of 30 would detect it with a power of only about 36%."), 0.36)

  # sample size
  n <- function(text) .power_rule_n(text)$value
  expect_equal(n("With an alpha of .05 and 80% power, we needed a sample size of 90 participants."), 90)
  expect_equal(n("The analysis indicated that we would need to recruit 273 participants."), 273)
  expect_equal(n("The power analysis suggested that we should recruit 310 participants per country.") %in% NA, TRUE)
  expect_equal(.power_rule_n("The power analysis suggested that we should recruit 310 participants per group.")$per_group, 310)
  expect_equal(n("The total sample size suggested was n = 115."), 115)
  expect_equal(n("The calculation was based on a large effect (f = 0.4), requiring 64 participants given an alpha of 0.05."), 64)
  expect_equal(n("The required sample size to achieve 90% power with equivalence bounds of -.20 and .20 is 267."), 267)
  expect_equal(n("Under these assumptions, a total sample size of 28 participants (14 per group) was deemed sufficient."), 28)
  expect_equal(n("A total sample size of 236 would be required to determine close fit with 80% power."), 236)
  expect_equal(n("With a power of 0.80, the analysis gave as output a sample size of 15 participants."), 15)
  expect_equal(n("An a priori power analysis revealed that at least 265 data sets must be collected to detect d = 0.2."), 265)
  expect_equal(n("This left an analysis sample of 545, which offered over 80% power to detect effects of f = .15."), 545)
  expect_equal(n("The estimated power to detect an effect of 0.30 is high when N = 600."), 600)
  # the second number of a range is not one sample size
  expect_true(is.na(n("A sample of between 160-200 individuals would ensure a statistical power of 80%.")))
  # the sample follows from the analysis, in the same sentence
  expect_equal(n("A power analysis was run. On the basis of this analysis, we aimed to collect data from 800 participants."), 800)
  expect_equal(n("A power analysis was run. Based on the power analysis, we recruited 1700 respondents."), 1700)
  expect_equal(n("The sample size for the validation was set at 360 participants based on power analyses."), 360)
  expect_equal(n("To achieve 90% power a larger sample was called for. We therefore recruited 104 participants."), 104)
  # an aim without the analysis as its basis is not taken
  expect_true(is.na(n("A power analysis was run. Based on the available budget, we aimed to recruit about 500 participants.")))
  # a sensitivity analysis is about the sample that was collected
  expect_equal(n("The final sample consisted of 141 participants. A sensitivity power analysis showed that we could detect effects of d = 0.24 with 80% power."), 141)

  # type
  ty <- .power_rule_type
  expect_equal(ty("There was no formal sample size planning, stopping rule, or a priori power analysis. A sample size of 1,192 gave us 99% power to detect an effect of d = .12."), "sensitivity")
  expect_equal(ty("We aimed for a minimum of 28 participants per group based on rough power estimates from our earlier study."), "apriori")
  expect_equal(ty("Sample size was determined so that there was at least an 80% chance of detecting the estimated effect size (d = 0.37)."), "apriori")
  expect_equal(ty("Based on our sample size, a maximum of eight predictors were included, resulting in 80% power to detect a medium effect size."), "sensitivity")
  expect_equal(ty("The analysis sample was powered at 80% to detect correlations of r = .28."), "sensitivity")
})

test_that("power: measure in further wordings, several power values, more software", {
  es <- function(x) .power_rule_es(x)$name
  # the name before the words, and in parentheses after the value
  expect_equal(es("Our sample of 527 would allow us to detect a Cohen's d effect size of 0.16 with a probability of .95."), "Cohen's d")
  expect_equal(es("A power analysis for an effect size of 0.40 (Cohen's f) and 80% power gave 52 participants."), "Cohen's f")
  # the symbol between bars or asterisks
  expect_equal(es("The smallest effect size (|dz|) of 0.23 could be detected with 80% power."), "Cohen's d")
  expect_equal(es("We assumed a medium effect size (Cohen's *f*2 = 0.25) for the interaction and 80% power."), "f2")
  # another character printed for eta, and further measures
  expect_equal(es("A power analysis based on \u019ep2 = .18 and 80% power indicated 40 participants."), "partial eta squared")
  expect_equal(es("We assumed a large effect size (Cramer's V = .50), and a power analysis indicated 80 participants."), "Cramer's V")
  expect_equal(es("With standardized mean differences of 0.31 we achieved 80% power."), "standardised mean difference")

  # several power values are all listed, none is chosen
  expect_true(is.na(.power_rule_power("We aimed for 80% power to detect d = 0.5. The achieved power was 85%.")))
  expect_equal(.power_rule_power("We aimed for 80% power to detect d = 0.5. The achieved power was 85%.", all = TRUE), c(0.8, 0.85))

  expect_equal(.power_rule_software("Power analysis was done using the R package pwr2 (Version 1.0)."), "pwr2")
  expect_equal(.power_rule_software("The sample size was planned using rpact or gsDesign."), "gsDesign, rpact")
  expect_equal(.power_rule_software("A power analysis with the website StatistikGuru gave 90 participants."), "StatistikGuru")
  # "powerAnalysis" is not taken as the name of a package: too close to the words
  expect_true(is.na(.power_rule_software("The power was calculated with the powerAnalysis package.")))
})


test_that("power: the light of each power analysis and its texts", {
  full <- "An a priori power analysis for an independent samples t-test, conducted in G*Power 3.1, indicated that a total sample size of 128 participants (64 per group) is required to detect an effect size of Cohen's d = 0.5 with 80% power at an alpha level of 0.05."
  run <- function(text, section = "method") {
    paper <- test_paper(text = text)
    paper$section$section_type <- section
    module_run(paper, "power")
  }
  has <- function(mo, text) any(grepl(text, mo$report, fixed = TRUE))

  # without the model ----
  llm_use(FALSE)

  # every value is found: green, also without the model
  mo <- run(full)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$described, "clear")
  expect_equal(mo$table$light, "green")
  expect_true(mo$table$complete)
  expect_equal(mo$summary_text, "We found 1 power analysis. It states the alpha level, the power and the effect size.")
  expect_true(has(mo, "read a value wrongly in about 1 of 100 cases"))
  # the test and the software never change the light
  mo <- run("An a priori power analysis indicated that a total sample size of 128 participants is required to detect an effect size of Cohen's d = 0.5 with 80% power at an alpha level of 0.05.")
  expect_equal(mo$traffic_light, "green")
  expect_true(has(mo, "The statistical test is not named for the power analysis."))
  expect_true(has(mo, "The software used for the power analysis is not named."))

  # a clear power analysis without the alpha level: red, and the text only
  # names what is missing
  mo <- run("An a priori power analysis in G*Power indicated that a total sample size of 128 participants is required to detect an effect size of Cohen's d = 0.5 with 80% power.")
  expect_equal(mo$traffic_light, "red")
  expect_false(mo$table$complete)
  expect_true("The power analysis does not state the alpha level." %in% mo$report)
  expect_equal(mo$summary_text, "We found 1 power analysis. It does not state the alpha level.")

  # without the model a power or effect size that the rules do not find is
  # yellow: the rules do not read every wording
  mo <- run("An a priori power analysis in G*Power indicated that a total sample size of 128 participants is required for 80% power at an alpha level of 0.05.")
  expect_equal(mo$traffic_light, "yellow")
  expect_true(has(mo, "We could not find the effect size of the power analysis. The rules do not read every wording, so please check that it is stated."))
  expect_equal(mo$summary_text, "We found 1 power analysis. We recommend additions.")

  # the same paragraph outside the Method section is described briefly
  mo <- run("An a priori power analysis in G*Power indicated that a total sample size of 128 participants is required to detect an effect size of Cohen's d = 0.5 with 80% power.", "discussion")
  expect_equal(mo$table$described, "brief")
  expect_equal(mo$traffic_light, "yellow")
  expect_true(has(mo, "The power analysis is described briefly, and we found no alpha level. If this value is reported elsewhere"))

  # post-hoc power: red, with the accuracy of this classification, and
  # nothing else is asked of it
  mo <- run("Post hoc power analysis showed that the observed power for the main effect was 47%.")
  expect_equal(mo$table$power_type, "posthoc")
  expect_equal(mo$traffic_light, "red")
  expect_true(has(mo, "20 of 29 (69%)"))
  expect_true(has(mo, "difficult to detect and important to prevent"))
  expect_false(has(mo, "described briefly"))
  expect_false(has(mo, "We could not find"))
  expect_equal(mo$summary_text, "We found 1 power analysis. It was classified as post-hoc.")

  # the guidance and the wordings that are read close the report
  expect_true(has(mo, "A power analysis can only be interpreted and repeated when it states"))
  expect_true(has(mo, "Wordings that the rules read:"))
  expect_true(has(mo, "The desired power was 80%."))

  # with the model ----
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  withr::local_options(metacheck.llm.cache = FALSE)
  mock <- function(...) {
    testthat::local_mocked_bindings(
      chat = .classified(.mock_structured_chat(list(
        "power analysis" = list(power_analyses = list(list(...)))
      ))), .package = "ellmer", .env = parent.frame())
  }

  # the model read the values and gives no effect size: red
  mock(power_type = "apriori", sample_size = 128, sample_size_is = "total",
       alpha_level = 0.05, power = 0.8)
  mo <- run("An a priori power analysis in G*Power indicated that a total sample size of 128 participants is required for 80% power at an alpha level of 0.05.")
  expect_equal(mo$traffic_light, "red")
  expect_true("The power analysis does not state the effect size." %in% mo$report)

  # several values are missing: they are named in one sentence
  mock(power_type = "apriori", sample_size = 128, sample_size_is = "total", power = 0.8)
  mo <- run("An a priori power analysis in G*Power indicated that a total sample size of 128 participants is required for 80% power.")
  expect_equal(mo$traffic_light, "red")
  expect_true("The power analysis does not state the alpha level and the effect size." %in% mo$report)

  # an effect size without its measure: yellow
  mock(power_type = "apriori", sample_size = 128, sample_size_is = "total",
       alpha_level = 0.05, power = 0.8, effect_size = 0.5)
  mo <- run("An a priori power analysis in G*Power indicated that a total sample size of 128 participants is required to detect an effect of 0.5 with 80% power at an alpha level of 0.05.")
  expect_equal(mo$traffic_light, "yellow")
  expect_true(has(mo, "the effect size is given without its measure"))

  # everything is there: green
  mock(power_type = "apriori", statistical_test = "independent samples t-test",
       sample_size = 128, sample_size_is = "total", alpha_level = 0.05, power = 0.8,
       effect_size = 0.5, effect_size_metric = "Cohen's d", software = "G*Power")
  mo <- run(full)
  expect_equal(mo$traffic_light, "green")
  expect_true("The alpha level, the power and the effect size are stated for every power analysis." %in% mo$report)

  # post-hoc with the model: the accuracy of the version with the model
  mock(power_type = "posthoc", power = 0.47)
  mo <- run("Post hoc power analysis showed that the observed power for the main effect was 47%.")
  expect_equal(mo$traffic_light, "red")
  expect_true(has(mo, "24 of 40 (60%)"))
})
