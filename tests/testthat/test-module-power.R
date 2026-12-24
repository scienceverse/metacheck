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
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, c("apriori"))
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 1)
  expect_equal(mo$summary_table$power_complete, NA_integer_)

  # multiple paragraphs
  paper$text$paragraph_id <- 0:1
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(nrow(mo$summary_table), 1)
  expect_equal(mo$summary_table$power_n, 2)
  expect_equal(mo$summary_table$power_complete, NA_integer_)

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
  expect_equal(mo$summary_table$power_complete, rep(NA_integer_, 2))

  # only false positives
  paper <- test_paper(text = "Our 12 participants have a lot of power to detect a moth.")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$summary_table$power_n, 1)
})

# the module's result for a paper with each of these texts as its own
# paragraph, with the table in the order of the texts
.power_rows <- function(text) {
  paper <- test_paper(text)
  paper$text$paragraph_id <- seq_along(text)
  mo <- module_run(paper, "power", llm = FALSE)
  mo$table <- dplyr::arrange(mo$table, paragraph_id)
  mo
}

test_that("power, no LLM: 'power' in another sense is not reported (#715)", {
  # wording of real papers
  other <- c(
    # a word that ends in "g" before "power" is not G*Power
    "The reducing-power response of the 12 samples was measured at 700 nm.",
    "A network was built with a soft-thresholding power of 14.",
    "The soft-thresholding power = 12 was selected for the network.",
    # "%" and "achieve" elsewhere in the paragraph
    "The model with p-tau181 had the highest discriminatory power (AUC = 0.82, 95% CI 0.75 to 0.87).",
    "A pump power of 19.6 kW is required to achieve the lowest scattering.",
    "The interactive power brush removed 38.1% of the plaque.",
    "The teeth were treated with 0.25 W power for 30 s.",
    # found by a search without perl = TRUE
    "The rate rose when the power was 1 W (P < 0.05). When the power was 1.5 W, it fell (P < 0.05; \u00b1 0.2).",
    # not a sensitivity analysis
    "The explanatory power of the 3 scales differed for dentine hypersensitivity.",
    # a power with a unit
    "The results showed that a power of 1 W combined with NaOCl caused the greatest reduction.",
    "The laser (power: 0.5, 1 and 1.5 W) was used for 30 s.",
    "The spherical lens power was -0.50 D in 40 eyes.",
    "Delta spectral power at 0.5-4 Hz was measured in 30 people.",
    "The probe had a power of 30 nW, and the output a power of 10 dBm.",
    "The lens had a power of 21.5 dioptres in 30 eyes.",
    "Alpha power was 0.8 \u00b5V\u00b2 in 30 people.",
    "Beta power of the 30 people is shown in Figure 2.",
    # the number is in the next sentence
    "The party lost power. 0.8 million people did not vote.",
    # an exponent, a magnification, the number of a section
    "Metabolic rate scales with the 0.75 power of body mass across 50 species.",
    "Mass was scaled with a 0.75 power law in 50 species.",
    "The microscope had a 2.5 power objective lens.",
    "Section 2.3 Power supply",
    # any power can be calculated or estimated
    "Theta power was calculated for each epoch of 500 ms.",
    "The intraocular lens (IOL) power calculation used the Barrett formula for 45 eyes.",
    # not a priori
    "Oral health is a priority for power companies serving 50 towns."
  )
  mo <- .power_rows(other)
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$traffic_light, "na")

  # real power analyses without another of the module's phrases are found
  real <- c(
    "The inclusion of 40 patients yielded 90% power for the study.",
    "In total 32 patients were enrolled, with 86.5% statistical power.",
    "The 40 patients gave .85 power for the main comparison.",
    "The effect of 0.388 was above the threshold, with 98.6% retrospective power.",
    "The group size of 12 was chosen for a study power of approximately 80%.",
    "We recruited 64 participants to achieve sufficient power.",
    "A power calculation showed that 45 patients were needed.",
    "With 48 clusters, the power was estimated as 0.898.",
    "The following assumptions were made. Power of the test = 0.8, and 32 patients.",
    "Power was set at 0.80 and alpha at 5%, which gave 64 participants per group.",
    "The study was powered at 80% with an alpha of 5%, for which 128 patients were needed.",
    "The alpha was 5%, power: 80%, and d = 0.5, so 64 patients per arm were needed.",
    "With an alpha of 5%, power (1-beta) of 0.80 and a dropout of 10%, 64 patients were needed.",
    "The shaded band shows odds ratios of 0.61 to 1.65 (power below 80%).",
    "We aimed for power \u2265 80% and recruited 64 patients per arm.",
    "We aimed for power >= 80% and recruited 64 patients per arm.",
    "The 64 patients per arm gave good power (> 90%) for the main comparison.",
    "With 50 patients per arm, we had 80% overall power at an alpha of 5%.",
    "We powered the study at 80% with an alpha of 5%, for which 128 patients were needed.",
    "Power reached 80% with 64 patients per arm.",
    "With 64 patients per arm, power would be 80%.",
    "With 64 patients per arm, the .80 power level was met.",
    "With 64 patients per arm and d = 0.5, power was .80, d being the smallest difference of interest."
  )
  mo <- .power_rows(real)
  expect_equal(mo$table$text, real)
})

test_that("power, no LLM: the type comes from words about the power analysis (#715)", {
  text <- c(
    "This retrospective cohort study needed 60 patients for a power of 95% (G*Power).",
    "Groups were compared with ANOVA and Tukey post-hoc tests. Power analysis gave a sample size of 24.",
    "Dentine hypersensitivity was the outcome, and a sample size of 30 gives 80% power.",
    "The test had a sensitivity of 82%, and a sample size of 90 gives 80% power.",
    "The test had a sensitivity of 82%. Power was 80% with a sample size of 90.",
    "Oral hygiene is not a priority for all, and a sample size of 30 gives 80% power.",
    "This was a retrospective study with a power of 80% for a sample size of 64.",
    "We used Tukey post hoc tests with 80% power for a sample size of 64.",
    "Groups were compared post hoc; power was 80% for a sample size of 64.",
    "In this retrospective, single-center study, power was 80% for a sample size of 64.",
    "This retrospective analysis had 80% power for a sample size of 64.",
    "For post-hoc Tukey's tests, power was 80% with a sample size of 64.",
    "Power was 80% for post hoc pairwise t tests with a sample size of 64.",
    "The study had 80% power for post hoc analyses with a sample size of 64.",
    "A sample size of 64 was needed for a posteriori comparisons with 80% power.",
    "Age was a retrospective powerful predictor, and a sample size of 64 gives 80% power."
  )
  mo <- .power_rows(text)
  expect_equal(mo$table$power_type, rep("unknown", length(text)))
  # so nobody is told that they reported a post-hoc power analysis
  expect_false(any(grepl("almost never useful", mo$report, fixed = TRUE)))

  text <- c(
    "A post hoc power analysis showed 87% power with 64 participants.",
    "Statistical power was estimated a posteriori, and was .89 with 64 participants.",
    "Observed (post hoc) statistical power was 80% with 64 participants.",
    "We retrospectively calculated the power for a sample size of 64, which was 80%.",
    "A post-hoc sample size analysis showed that 88 participants give 90% power for the observed effect.",
    "Post-hoc determination of the power revealed an 89% chance with 64 participants.",
    "Statistical power was 0.89, estimated a posteriori, with 64 participants.",
    "Achieved power (0.87) was calculated post hoc for 64 participants.",
    "We measured the observed power of each model in a post-hoc analysis of 64 participants.",
    "A post hoc .80 power analysis was conducted with 64 participants.",
    "A sensitivity analysis in G*Power showed that 64 participants give 80% power for d = 0.5.",
    "In a sensitivity analysis, 64 participants and an alpha of 5% gave d = 0.5 for 80% power.",
    "A post hoc sensitivity power analysis gave d = 0.5 for 80% power.",
    "Sensitivity power simulations informed our sample size (N = 94).",
    "The sensitivity curves in Figure 1 show that 64 participants give 95% power.",
    "The sensitivity was calculated by post hoc power analyses using G*Power (two-tailed, 64 participants).",
    "A sensitivity test a posteriori was performed with GPower 3.1 and gave f = 0.47 with a power of 95%.",
    "Post-hoc simulations of power suggest that we had 90% sensitivity to detect an interaction.",
    "A post-hoc power sensitivity-analysis with 64 participants gave d = 0.5.",
    "A post-hoc power sensitivity calculation with 64 participants gave d = 0.5.",
    "The post hoc power analysis gave 80% sensitivity to detect d = 0.5 with 64 participants.",
    "The effect size detectable with 80% power was estimated post hoc for 64 participants.",
    "The sample size of 64 was set a-priori for 80% power."
  )
  mo <- .power_rows(text)
  expect_equal(mo$table$power_type,
               c(rep("posthoc", 10), rep("sensitivity", 12), "apriori"))
  expect_true(any(grepl("almost never useful", mo$report, fixed = TRUE)))
})

test_that("the report shows a power analysis's whole paragraph (#936)", {
  # long and not cut in the report, with the default for other tables set
  withr::local_options(metacheck.llm.use = FALSE,
                       metacheck.report_max_cell_chars = NULL)
  power_text <- c(
    "An a priori power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, an alpha level of 0.05, and a desired power level of 80% required at least 64 participants in each group.",
    "We expected that one in five participants would not finish the second session, and therefore recruited 160 participants, which is the last number of this paragraph."
  )
  mo <- module_run(test_paper(power_text), "power")
  shown <- .report_extract_tables(mo$report)
  shown <- shown[[length(shown)]]$text
  expect_gt(nchar(paste(power_text, collapse = " ")), 300)
  expect_equal(gsub("</?strong>", "", shown), paste(power_text, collapse = " "))
  expect_false(any(grepl("are cut", mo$report, fixed = TRUE)))

  # the brief report's to-do list still quotes the first 300 characters
  todo <- .report_flagged_bullets(module_run(test_paper(sub("a priori ", "", power_text)), "power"))
  quote <- grep("independent samples t-test", todo, fixed = TRUE, value = TRUE)
  expect_length(quote, 1)
  expect_match(quote, "\u2026", fixed = TRUE)
  expect_no_match(quote, "160 participants", fixed = TRUE)
})

test_that("power, with LLM (structured)", {
  module <- "power"
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)

  # only false positives
  paper <- test_paper(text = "Our 12 participants have a lot of power to detect a moth.")
  testthat::local_mocked_bindings(
    chat = .mock_structured_chat(list()), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$power_n, 0)

  # only some info
  paper <- test_paper(text = "The a priori power analysis determined a sample size of 15 in each group for 80% power with a medium effect size.")
  testthat::local_mocked_bindings(
    chat = .mock_structured_chat(list(
      "sample size of 15" = list(power_analyses = list(list(
        power_type = "apriori", sample_size = 30, power = 0.8
      )))
    )), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$sample_size, 30)
  expect_equal(mo$table$power, 0.8)
  expect_equal(mo$table$effect_size, NA)
  expect_equal(mo$table$alpha_level, NA)
  expect_equal(mo$table$complete, FALSE)

  # the example from the prompt: two power analyses in one paragraph
  paper <- test_paper(text = "An a priori power analysis was conducted to estimate the sample size required to achieve 80% power to detect a Cohen's d of 0.2 using an unpaired t-test at an alpha level of 0.05. This required a total sample size of 300 participants. A second a priori power analysis was conducted to estimate the required sample size for a secondary outcome. To achieve 80% power to detect a Cohen's f of 0.1 using a one-way ANOVA, a sample size of 350 was required. The a priori power analyses were conducted with G*Power.")
  testthat::local_mocked_bindings(
    chat = .mock_structured_chat(list(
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
    )), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$statistical_test,
               c("unpaired t-test", "1-way ANOVA"))
  expect_equal(mo$table$sample_size, c(300, 350))
  expect_equal(mo$table$alpha_level, c(0.05, NA))
  expect_equal(mo$table$power, c(0.8, 0.8))
  expect_equal(mo$table$effect_size, c(0.2, 0.1))
  expect_equal(mo$table$effect_size_metric, c("Cohen's d", "Cohen's f"))
  expect_equal(mo$table$software, c("G*Power", "G*Power"))
  expect_equal(mo$table$complete, c(T, F))
  # the brief report's to-do list has only the second, with its paragraph
  todo <- .report_flagged_bullets(mo)
  expect_length(todo, 1)
  expect_match(todo, "1-way ANOVA", fixed = TRUE)
  expect_match(todo, "a total sample size of 300 participants", fixed = TRUE)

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
    chat = .mock_structured_chat(list(
      "pwr.t.test function from pwr" = list(power_analyses = list(
        list(power_type = "apriori", statistical_test = "unpaired t-test",
             sample_size = 128, alpha_level = 0.05, power = 0.8,
             effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"),
        list(power_type = "sensitivity", statistical_test = "unpaired t-test",
             sample_size = 128, alpha_level = 0.05, power = 0.91,
             effect_size = 0.5, effect_size_metric = "Cohen's d", software = "G*Power")
      ))
    )), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "green")
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "unpaired t-test"))
  expect_equal(mo$table$sample_size, c(128, 128))
  expect_equal(mo$table$alpha_level, c(0.05, 0.05))
  expect_equal(mo$table$power, c(0.8, 0.91))
  expect_equal(mo$table$effect_size, c(0.5, 0.5))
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
    chat = .mock_structured_chat(list(
      "for a Cohen's d = 0.5, and a desired power" = list(
        power_analyses = list(apriori_incomplete, sensitivity_incomplete))
    )), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$sample_size, c(128, 64))
  expect_equal(mo$table$alpha_level, c(NA, NA))
  expect_equal(mo$table$power, c(0.8, NA))
  expect_equal(mo$table$effect_size, c(0.5, 0.5))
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
    chat = .mock_structured_chat(list(
      "for a Cohen's d = 0.5, and a desired power" = list(power_analyses = list(apriori_incomplete)),
      "paired samples t-test" = list(power_analyses = list(sensitivity_incomplete))
    )), .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$sample_size, c(128, 64))
  expect_equal(mo$table$alpha_level, c(NA, NA))
  expect_equal(mo$table$power, c(0.8, NA))
  expect_equal(mo$table$effect_size, c(0.5, 0.5))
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
    chat = .mock_structured_chat(list(
      "64 participants per group" = list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "unpaired t-test",
        sample_size = 128, alpha_level = 0.05, power = 0.8,
        effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"
      )))
    )), .package = "ellmer")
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
    chat = function(...) structure(list(
      chat_structured = function(text, type)
        stop("HTTP 400: json_validate_failed"),
      chat = function(text, echo = FALSE) paste0(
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
  expect_equal(mo$table$sample_size, 128)
  expect_equal(mo$table$power, 0.8)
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
    chat = function(...) structure(list(
      chat_structured = function(text, type) list(power_analyses = list())
    ), class = "Chat"), .package = "ellmer")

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
    chat = function(...) structure(list(
      chat_structured = function(text, type) list(power_analyses = list())
    ), class = "Chat"), .package = "ellmer")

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
    chat = function(...) structure(list(
      chat_structured = function(text, type) tibble_result
    ), class = "Chat"), .package = "ellmer")

  mo <- module_run(paper, "power")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, "apriori")
  expect_equal(mo$table$statistical_test, "unpaired t-test")
  expect_equal(mo$table$sample_size, 64)
  expect_equal(mo$table$alpha_level, 0.05)
  expect_equal(mo$table$power, 0.8)
  expect_equal(mo$table$effect_size, 0.5)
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
    chat = function(...) structure(list(
      chat_structured = function(text, type) list(power_analyses = list(list(
        power_type = "apriori", statistical_test = "unpaired t-test",
        sample_size = 30, power = 0.8, effect_size = 0.5,
        effect_size_metric = "Cohen's d", software = "pwr"
        # alpha_level key entirely absent, not null
      )))
    ), class = "Chat"), .package = "ellmer")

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
    chat = function(...) structure(list(chat_structured = function(text, type) {
      if (grepl("64 participants per group", text, fixed = TRUE)) {
        list(power_analyses = list(list(
          power_type = "apriori", statistical_test = "unpaired t-test",
          sample_size = 128, alpha_level = 0.05, power = 0.8,
          effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr"
        )))
      } else {
        stop("HTTP 400: json_validate_failed")
      }
    }), class = "Chat"), .package = "ellmer")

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
  testthat::local_mocked_bindings(chat = mock_chat, chat_vllm = mock_chat,
                                  .package = "ellmer")
  mo <- module_run(paper, module)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$power_type, c("apriori", "sensitivity"))
  expect_equal(mo$table$statistical_test, c("unpaired t-test", "paired t-test"))
  expect_equal(mo$table$sample_size, c(128, 64))
  expect_equal(mo$table$alpha_level, c(NA, NA))
  expect_equal(mo$table$power, c(0.8, NA))
  expect_equal(mo$table$effect_size, c(0.5, 0.5))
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
      "chi-square test", "Pearson correlation", "t-test", "linear mixed model"),
    .pw$.power_test_rules())
  expect_equal(tests, c("unpaired t-test", "paired t-test", "one-sample t-test",
                        "1-way ANOVA", "2-way ANOVA", "3-way ANOVA", "MANOVA",
                        "regression", "chi-square", "correlation", "other", "other"))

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

  # "sample size calculation" and the like: the sample size is the result, so
  # a priori, unless the answer names another type (#715)
  pt <- .pw$.power_canonical(c("sample_size_calculation", "sample size estimation",
                               "sample_size", "post-hoc sample size analysis",
                               "sensitivity for the achieved sample size", "power analysis",
                               "required_sample_size", "power for the given sample size",
                               "effect size detectable with this sample size"),
                             .pw$.power_type_rules(), other = "unknown")
  expect_equal(pt, c("apriori", "apriori", "apriori", "posthoc", "sensitivity", "unknown",
                     "apriori", "unknown", "unknown"))
  expect_equal(.pw$.power_canonical(c("TOSTER", "the TOSTER R package (Lakens, 2017)"),
                                    .pw$.power_software_rules()),
               c("TOSTER", "TOSTER"))

  # power and alpha answered as a percentage are written as a proportion (#715)
  tbl <- .pw$.power_canonicalise(data.frame(
    power_type = "apriori", power = c(80, 0.9, 1, NA, 850), alpha_level = c(5, 0.05, 1, NA, 0.1)))
  expect_equal(tbl$power, c(0.8, 0.9, 1, NA, 850))
  expect_equal(tbl$alpha_level, c(0.05, 0.05, 0.01, NA, 0.1))
  # a column without any answer stays a number
  tbl <- .pw$.power_canonicalise(data.frame(
    power_type = "apriori", power = NA_real_, alpha_level = NA_real_))
  expect_type(tbl$power, "double")
  expect_type(tbl$alpha_level, "double")

  # "not specified" is a missing value, but as a type it is an unknown type (#715)
  tbl <- .pw$.power_canonicalise(data.frame(
    power_type = "not specified", software = c("not specified", "unspecified", "G*Power"),
    effect_size_metric = c("Not stated", "not_reported", "Cohen's d")))
  expect_equal(tbl$power_type, rep("unknown", 3))
  expect_equal(tbl$software, c(NA, NA, "G*Power"))
  expect_equal(tbl$effect_size_metric, c(NA, NA, "Cohen's d"))
  expect_equal(tbl$software_other, rep(NA_character_, 3))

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
  testthat::local_mocked_bindings(chat = mock, .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))

  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$power_type, "apriori")
  expect_equal(mo$table$statistical_test, "unpaired t-test")
  expect_equal(mo$table$software, "POWSIM")
  expect_true(mo$table$complete)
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
        chat = function(text, echo = FALSE) paste0(
          "```json\n[{\"power_type\":\"apriori\",\"statistical_test\":\"unpaired t-test\",",
          "\"sample_size\":128,\"effect_size\":0.5,\"effect_size_metric\":\"Cohen's d\"}]\n```")
      ), class = "Chat")
    }, .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(mo$table$power_type, "apriori")
  expect_false(isTRUE(mo$table$complete))    # alpha, power and software were not given
  expect_true(any(grepl("\"title\": \"Power Analyses\"", prompts, fixed = TRUE)))

  # all fields are given, but the software as "not specified": not complete (#715)
  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat_structured = function(text, type) stop("HTTP 400: json_validate_failed"),
      chat = function(text, echo = FALSE) paste0(
        "```json\n[{\"power_type\":\"apriori\",\"statistical_test\":\"unpaired t-test\",",
        "\"sample_size\":128,\"alpha_level\":0.05,\"power\":0.8,\"effect_size\":0.5,",
        "\"effect_size_metric\":\"Cohen's d\",\"software\":\"not specified\"}]\n```")
    ), class = "Chat"), .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(nrow(mo$table), 1)
  expect_false(mo$table$complete)
  expect_equal(mo$traffic_light, "yellow")
})

test_that("power: the llm argument sets the model for this module only (#894)", {
  module <- "power"
  withr::local_options(metacheck.llm.use = FALSE, metacheck.llm.cache = FALSE)
  llm_model("groq/llama-3.3-70b-versatile")
  paper <- test_paper(text = "The a priori power analysis determined a sample size of 15 in each group for 80% power with a medium effect size.")
  testthat::local_mocked_bindings(
    chat = .mock_structured_chat(list(
      "sample size of 15" = list(power_analyses = list(list(
        power_type = "apriori", sample_size = 30, power = 0.8
      )))
    )), .package = "ellmer")

  # the model is off globally: only llm = TRUE asks it
  mo <- module_run(paper, module)
  expect_false("sample_size" %in% names(mo$table))
  mo <- module_run(paper, module, llm = TRUE)
  expect_equal(mo$table$sample_size, 30)
  expect_false(llm_use())

  # the model is on globally: llm = FALSE keeps this module from asking it
  llm_use(TRUE)
  mo <- module_run(paper, module, llm = FALSE)
  expect_false("sample_size" %in% names(mo$table))
  expect_true(llm_use())

  # in a series, ethics_check reads the result power made with its own value
  llm_use(FALSE)
  out <- report_module_run(paper, c("power", "ethics_check"),
                           args = list(power = list(llm = TRUE)))
  expect_equal(out$power$table$sample_size, 30)
  expect_true(out$power$llm)
  expect_false(out$ethics_check$llm)
})

test_that("power: a sample size of four digits is a number, a year is not", {
  text <- c("An a priori power analysis showed that 1200 participants were needed to detect a small effect.",
            "An a priori power analysis was done to detect a small effect (Cohen, 1988; Lakens, 2022).")
  expect_equal(.power_rows(text)$table$text, text[[1]])
})

test_that("power: an analysis of unknown type is not complete", {
  llm_use(TRUE)
  llm_model("groq/llama-3.3-70b-versatile")
  withr::local_options(metacheck.llm.cache = FALSE)
  paper <- test_paper("A power analysis indicated 64 participants per group, d = 0.5, alpha = .05, power = 80%, for a t-test, run with pwr.")
  answer <- list(power_type = "unknown", statistical_test = "unpaired t-test", sample_size = 128, alpha_level = 0.05,
                 power = 0.8, effect_size = 0.5, effect_size_metric = "Cohen's d", software = "pwr")
  testthat::local_mocked_bindings(
    chat = .mock_structured_chat(list("64 participants" = list(power_analyses = list(answer)))), .package = "ellmer")
  mo <- module_run(paper, "power")
  expect_equal(mo$traffic_light, "yellow")
  expect_false(mo$table$complete)
  expect_true(any(grepl("could not be detected: power_type", mo$report, fixed = TRUE)))
  # the brief report lists it
  tbl <- as.data.frame(mo$table[c("text", names(answer))])
  expect_equal(nrow(.report_table_filters$power(tbl)), 1)
  tbl$power_type <- "apriori"
  expect_equal(nrow(.report_table_filters$power(tbl)), 0)

  # the same without structured output
  testthat::local_mocked_bindings(
    chat = function(...) structure(list(
      chat_structured = function(text, type) stop("HTTP 400: json_validate_failed"),
      chat = function(text, echo = FALSE) paste0("```json\n", jsonlite::toJSON(list(answer), auto_unbox = TRUE), "\n```")
    ), class = "Chat"), .package = "ellmer")
  mo <- suppressWarnings(module_run(paper, "power"))
  expect_equal(mo$traffic_light, "yellow")
  expect_false(mo$table$complete)
})

test_that("power keeps what the model answered: G*Power3, correlated samples, generalized eta squared", {
  expect_equal(.power_canonical(c("G*Power3", "G*Power3.1", "GPower3.1", "G\u2217Power", "MLPowSim", "ggpower"),
                                .power_software_rules()),
               c(rep("G*Power", 4), "MLPowSim", "ggpower"))
  expect_equal(.power_canonical(c("correlated samples t-test", "Pearson correlation"), .power_test_rules()),
               c("paired t-test", "correlation"))
  expect_equal(.power_canonical(c("generalized eta squared", "generalised \u03b7\u00b2", "eta squared", "partial eta squared"),
                                .power_es_rules()),
               c("other", "other", "eta squared", "partial eta squared"))
})
