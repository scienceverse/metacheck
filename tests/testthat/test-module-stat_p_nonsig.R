# Helpers ----

# Mocked ellmer::chat() constructor: chat_structured() returns the answer of the
# first entry of `lookup` whose name is part of the text, and else "the text is
# correct". The texts it was asked about are added to `seen$text`.
.mock_nonsig_chat <- function(lookup = list(), seen = new.env()) {
  function(...) structure(list(
    chat_structured = function(text, type) {
      seen$text <- c(seen$text, text)
      answer <- list(
        reported_result = "did not differ significantly", conclusion = "",
        about_statistic_of_interest = TRUE, claim_form = "significance",
        out_of_scope = FALSE, explanation = "Because.", confidence = 0.97
      )
      hit <- Filter(function(pat) grepl(pat, text, fixed = TRUE), names(lookup))
      if (length(hit) > 0) {
        if (identical(lookup[[hit[[1]]]], "error")) stop("HTTP 400 Bad Request")
        answer <- utils::modifyList(answer, lookup[[hit[[1]]]])
      }
      answer
    },
    chat = function(...) stop("HTTP 400 Bad Request")
  ), class = "Chat")
}

# llm_use() etc. are set back after each test
.local_nonsig_llm <- function(max_calls = 30, env = parent.frame()) {
  withr::local_options(
    metacheck.llm.use = TRUE, metacheck.llm.model = "groq/openai/gpt-oss-120b",
    metacheck.llm.cache = FALSE, metacheck.llm_max_calls = max_calls,
    .local_envir = env
  )
  withr::local_envvar(GROQ_API_KEY = "test", .local_envir = env)
}

absent <- list(reported_result = "the groups did not differ", claim_form = "absence")

# Tests ----

test_that("stat_p_nonsig, no LLM", {
  withr::local_options(metacheck.llm.use = FALSE)
  paper <- test_paper(c("The groups did not differ, p = .41.", "They differed, p = .01."))
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$table$text, "p = .41")
  expect_false("misinterpreted" %in% names(mo$table))
  expect_equal(mo$summary_text, "We found 1 non-significant p value that should be checked for appropriate interpretation.")
})

test_that("stat_p_nonsig, LLM: clear, possible, mild and correct", {
  .local_nonsig_llm()
  seen <- new.env()
  testthat::local_mocked_bindings(chat = .mock_nonsig_chat(list(
    "groups did not differ" = absent,
    "was equal" = list(claim_form = "conclusion", conclusion = "accuracy was equal"),
    "No effect was found" = list(claim_form = "not_found", reported_result = "No effect was found")
  ), seen), .package = "ellmer")

  # no word about significance: clear, red
  paper <- test_paper(c("The groups did not differ, p = .41.", "They differed, p = .01."))
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$table$certainty, "clear")
  expect_equal(mo$table$misinterpretation_type, "nonsig_absence")
  expect_equal(mo$summary_table$n_clear_misinterpretation, 1)
  expect_match(mo$summary_text, "found 1 clear misinterpretation.", fixed = TRUE)
  expect_match(paste(mo$report, collapse = " "), "clear misinterpretation</span>", fixed = TRUE)
  # only the sentence with a nonsignificant p-value was sent
  expect_length(seen$text, 1)

  # a word about significance: possible, yellow
  paper <- test_paper("Scores did not differ significantly, p = .41, so accuracy was equal.")
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$table$certainty, "possible")
  expect_match(paste(mo$report, collapse = " "), "check which result that word refers to", fixed = TRUE)

  paper <- test_paper("No effect was found, p = .41.")
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$table$misinterpretation_type, "nonsig_not_found")
  expect_match(mo$summary_text, "1 is mild", fixed = TRUE)

  paper <- test_paper("Scores did not differ significantly, p = .41.")
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$misinterpreted, FALSE)
  expect_match(mo$summary_text, "none appeared to misinterpret it", fixed = TRUE)

  # nothing to check
  mo <- module_run(test_paper("They differed, p = .01."), "stat_p_nonsig")
  expect_equal(mo$traffic_light, "na")
})

test_that("stat_p_nonsig, LLM: the input", {
  .local_nonsig_llm()
  seen <- new.env()
  testthat::local_mocked_bindings(chat = .mock_nonsig_chat(seen = seen), .package = "ellmer")
  s <- "A mattered (p = 4.9e-6), B did not (p = .30, 95% CI [-0.1, 0.4]) and C did not (p = .52)."
  mo <- module_run(test_paper(c(s, "So B is absent.")), "stat_p_nonsig")
  # one question about a sentence, and its verdict with both p-values
  expect_length(seen$text, 1)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$misinterpreted, c(FALSE, FALSE))
  expect_match(seen$text, "p = 4.9e-6 [significant]; p = .30 [nonsignificant]; p = .52 [nonsignificant]; 95% CI", fixed = TRUE)
  expect_match(seen$text, "<next_sentence>So B is absent.</next_sentence>", fixed = TRUE)
})

test_that("stat_p_nonsig, LLM: the llm and seed arguments", {
  withr::local_options(metacheck.llm.use = FALSE, metacheck.llm.cache = FALSE,
                       metacheck.llm.model = "groq/openai/gpt-oss-120b")
  withr::local_envvar(GROQ_API_KEY = "test")
  testthat::local_mocked_bindings(
    chat = .mock_nonsig_chat(list("groups did not differ" = absent)), .package = "ellmer")
  paper <- test_paper("The groups did not differ, p = .41.")
  expect_equal(module_run(paper, "stat_p_nonsig")$traffic_light, "yellow")
  expect_equal(module_run(paper, "stat_p_nonsig", llm = TRUE)$traffic_light, "red")
  expect_equal(module_run(paper, "stat_p_nonsig", llm = TRUE, seed = 1)$traffic_light, "red")
})

test_that("stat_p_nonsig, LLM: more sentences than llm_max_calls()", {
  .local_nonsig_llm(max_calls = 1)
  testthat::local_mocked_bindings(chat = .mock_nonsig_chat(), .package = "ellmer")
  paper <- test_paper(c("The groups did not differ, p = .41.", "Nor did the ages, p = .31."))
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(nrow(mo$table), 2)
  expect_match(mo$summary_text, "llm_max_calls(2)", fixed = TRUE)
})

test_that("stat_p_nonsig, LLM: failed calls", {
  .local_nonsig_llm()
  testthat::local_mocked_bindings(chat = .mock_nonsig_chat(list("p =" = "error")), .package = "ellmer")
  paper <- test_paper(c("The groups did not differ, p = .41.", "The ages did not differ significantly, p = .31."))
  mo <- suppressWarnings(module_run(paper, "stat_p_nonsig"))
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "failed to run", fixed = TRUE)

  # one sentence without an answer: not green
  testthat::local_mocked_bindings(chat = .mock_nonsig_chat(list("groups" = "error")), .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "stat_p_nonsig"))
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$n_unchecked, 1)
  expect_match(mo$summary_text, "no usable answer for 1 other sentence", fixed = TRUE)
})

test_that(".p_nonsig_verdict: rules in code", {
  verdict <- function(sentence, form, reported, conclusion = "") {
    .p_nonsig_verdict(data.frame(
      sentence = sentence, claim_form = form, reported_result = reported, conclusion = conclusion,
      about_statistic_of_interest = TRUE, out_of_scope = FALSE))
  }
  # 'significant' carries over within a sentence
  x <- verdict("There was a significant effect of A (p = .01), but no effect of B (p = .41).", "absence", "no effect of B")
  expect_false(x$misinterpreted)
  # not without the word, nor for a claim of sameness
  x <- verdict("There was an effect of A (p = .01), but no effect of B (p = .41).", "absence", "no effect of B")
  expect_true(x$misinterpreted)
  x <- verdict("A had a significant effect (p = .01), but B was similar (p = .41).", "absence", "but B was similar")
  expect_true(x$misinterpreted)
  expect_match(x$feedback, "similar or comparable")
  # no evidence for a significant effect
  x <- verdict("There was no evidence for a significant effect (p = .41).", "significance", "no evidence for a significant effect")
  expect_equal(x$misinterpretation_type, "p_no_evidence")
  # 'not reliably' and 'not robust' are words about significance
  x <- verdict("Recall did not reliably differ (p = .41).", "absence", "Recall did not reliably differ")
  expect_false(x$misinterpreted)
  x <- verdict("There was no robust effect (p = .41).", "not_found", "There was no robust effect")
  expect_false(x$misinterpreted)
  # not in a name, a claim of sameness, a claim of no evidence, or with a further conclusion
  x <- verdict("The reliable group improved, the unreliable group did not (p = .41).", "absence", "the unreliable group did not")
  expect_true(x$misinterpreted)
  x <- verdict("Recall did not reliably differ and was similar (p = .41).", "absence", "did not reliably differ and was similar")
  expect_true(x$misinterpreted)
  x <- verdict("There was no evidence for a reliable effect (p = .41).", "absence", "no evidence for a reliable effect")
  expect_true(x$misinterpreted)
  x <- verdict("Recall did not reliably differ (p = .41), so age plays no role.", "conclusion", "did not reliably differ", "age plays no role")
  expect_true(x$misinterpreted)
  # 'but not B' without a word about significance in the sentence
  x <- verdict("Age predicted recall in A (p = .01), but not in B (p = .41).", "significance", "but not in B")
  expect_true(x$misinterpreted)
  expect_equal(x$certainty, "clear")
  x <- verdict("Age significantly predicted recall in A (p = .01), but not in B (p = .41).", "significance", "but not in B")
  expect_false(x$misinterpreted)
  x <- verdict("Recall was higher in A (p = .01), but not in B (n.s., p = .41).", "significance", "but not in B")
  expect_false(x$misinterpreted)
  # a trend is not judged; no answer is no verdict
  expect_false(verdict("There was a trend (p = .07).", "absence", "a trend")$misinterpreted)
  expect_true(is.na(verdict("X (p = .41).", NA, NA)$misinterpreted))
})
