test_that("stat_effect_size", {
  module <- "stat_effect_size"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no relevant text
  paper <- test_paper("There are no stats.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_equal(nrow(mod_output$table), 0)

  # relevant text - red
  paper <- test_paper(c(
    "A was bigger than B, t(124) = 1.23, p 0.013.",
    "We also ran an ANOVA, F(1, 13) = 2.34, p = .23."
  ))
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "red")
  expect_equal(nrow(mod_output$table), 2)
  expect_equal(mod_output$summary_table$ttests_with_es, 0)
  expect_equal(mod_output$summary_table$ttests_without_es, 1)
  expect_equal(mod_output$summary_table$Ftests_with_es, 0)
  expect_equal(mod_output$summary_table$Ftests_without_es, 1)

  # relevant text - yellow
  paper <- test_paper(c(
    "A was bigger than B, t(124) = 1.23, p 0.013, d = 0.34.",
    "We also ran an ANOVA, F(1, 13) = 2.34, p = .23."
  ))
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "yellow")
  expect_equal(nrow(mod_output$table), 2)
  expect_equal(mod_output$summary_table$ttests_with_es, 1)
  expect_equal(mod_output$summary_table$ttests_without_es, 0)
  expect_equal(mod_output$summary_table$Ftests_with_es, 0)
  expect_equal(mod_output$summary_table$Ftests_without_es, 1)

  # relevant text - green
  # ES values are coherent with the test statistics: d = 0.34 matches
  # t(124) = 1.23 under the independent unequal-n range, and ηp² = 0.15
  # matches F(1, 13) = 2.34 (implied partial eta-squared = 0.1525)
  paper <- test_paper(c(
    "A was bigger than B, t(124) = 1.23, p 0.013, d = 0.34.",
    "We also ran an ANOVA, F(1, 13) = 2.34, p = .23, ηp² = 0.15."
  ))
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(nrow(mod_output$table), 2)
  expect_equal(mod_output$summary_table$ttests_with_es, 1)
  expect_equal(mod_output$summary_table$ttests_without_es, 0)
  expect_equal(mod_output$summary_table$Ftests_with_es, 1)
  expect_equal(mod_output$summary_table$Ftests_without_es, 0)

  # iterate
  paper <- paperlist(
    test_paper("A was bigger than B, t(124) = 1.23, p 0.013, d = 0.34."),
    test_paper("We also ran an ANOVA, F(1, 13) = 2.34, p = .23.")
  )
  mod_output <- module_run(paper, module)
  t <- mod_output$table
  s <- mod_output$summary_table
  expect_equal(t$test_text[[1]], "t(124) = 1.23")
  expect_equal(t$test_text[[2]], "F(1, 13) = 2.34")
  expect_equal(t$test[[1]], "t-test")
  expect_equal(t$test[[2]], "F-test")
  expect_equal(s$ttests_with_es, c(1, 0))
  expect_equal(s$ttests_without_es, c(0, 0))
  expect_equal(s$Ftests_without_es, c(0, 1))
  expect_equal(s$Ftests_with_es, c(0, 0))

  # coherence checks for d in t-tests
  paper <- test_paper("A was bigger than B, t(124) = 1.23, p 0.013, d = 0.34.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")
  expect_true(mod_output$table$d_coherence_assumption[[1]] %in% c(
    "paired_dz",
    "independent_equal_n",
    "independent_unequal_n_range"
  ))

  paper <- test_paper("A was bigger than B, t(20) = 1.00, p 0.32, d = 3.00.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "no_match")
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "none")

  # multiple t-tests and d values in one sentence should split into paired rows
  paper <- test_paper("A was bigger than B, t(23) = 2.73; t(23) = 2.98; t(23) = 4.74, d = 0.56; d = 0.61; d = 0.97.")
  mod_output <- module_run(paper, module)
  expect_equal(nrow(mod_output$table), 3)
  expect_equal(mod_output$table$test_text, c("t(23) = 2.73", "t(23) = 2.98", "t(23) = 4.74"))
  expect_equal(mod_output$table$es, c("d = 0.56", "d = 0.61", "d = 0.97"))
  expect_equal(mod_output$table$d_coherence, rep("match_under_assumptions", 3))
  expect_equal(mod_output$table$d_coherence_assumption, rep("paired_dz", 3))

  # F-tests with multiple values and eta-squared values in one sentence should split into paired rows
  paper <- test_paper("The model was significant, F(5, 120) = 91.32; F(5, 120) = 74.45; F(5, 120) = 388.16, η² = .79; η² = .67; η² = .94.")
  mod_output <- module_run(paper, module)
  expect_equal(nrow(mod_output$table), 3)
  expect_equal(mod_output$table$test_text, c("F(5, 120) = 91.32", "F(5, 120) = 74.45", "F(5, 120) = 388.16"))
  expect_equal(mod_output$table$es, c("η² = .79", "η² = .67", "η² = .94"))
  expect_equal(mod_output$table$eta_coherence, rep("indeterminate", 3))
  expect_equal(mod_output$table$eta_coherence_assumption, rep("eta_squared", 3))

  paper <- test_paper("The model was significant, F(1, 13) = 2.34, p = .23, ηp² = 0.15.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$eta_coherence[[1]], "match_under_assumptions")
  expect_equal(mod_output$table$eta_coherence_assumption[[1]], "partial_eta_squared")

  # Cohen's f: not checked regardless of whether other ES are present
  paper <- test_paper("The model was significant, F(1, 48) = 5.23, p = .026, f = 0.37.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$eta_coherence[[1]], "indeterminate")
  expect_equal(mod_output$table$eta_coherence_note[[1]],
               "Cohen's f not checked: cannot determine whether based on eta squared or partial eta squared.")

  # Cohen's f alongside partial eta: partial eta is still checked, f is ignored
  paper <- test_paper("The model was significant, F(1, 13) = 2.34, p = .23, ηp² = 0.15, f = 0.42.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$eta_coherence[[1]], "match_under_assumptions")
  expect_equal(mod_output$table$eta_coherence_assumption[[1]], "partial_eta_squared")

  # ωp² cannot be verified from F and dfs alone — should be indeterminate, not no_match
  paper <- test_paper("The model was significant, F(2, 151) = 1.00, p = .37, ωp² = 0.00.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$eta_coherence[[1]], "indeterminate")
})

test_that("stat_effect_size emits no warnings for a paper with no stats (#308)", {
  paper <- test_paper("There are no stats.")
  expect_no_warning(mod_output <- module_run(paper, "stat_effect_size"))
  expect_equal(mod_output$traffic_light, "na")
  expect_equal(nrow(mod_output$table), 0)
})

test_that("stat_effect_size reports the sample sizes behind a d coherence match", {
  module <- "stat_effect_size"

  # equal-n: t(48) = 2.00 implies d = 0.566 for n1 = n2 = 25 (N = 50)
  mod_output <- module_run(test_paper("t(48) = 2.00, d = 0.57."), module)
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "independent_equal_n")
  expect_equal(mod_output$table$d_implied_n[[1]], "n1 = n2 = 25, N = 50")
  expect_match(mod_output$table$d_coherence_note[[1]], "n1 = n2 = 25, N = 50", fixed = TRUE)

  # unequal-n: closest split is reported as n1, n2 and N
  mod_output <- module_run(test_paper("t(38) = 2.10, d = 0.68."), module)
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "independent_unequal_n_range")
  expect_equal(mod_output$table$d_implied_n[[1]], "n1 = 16, n2 = 24, N = 40")
  expect_match(mod_output$table$d_coherence_note[[1]], "n1 = 16, n2 = 24, N = 40", fixed = TRUE)

  # paired dz: n recorded (n = df + 1) but not added to the note
  mod_output <- module_run(test_paper("t(23) = 2.73, d = 0.56."), module)
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "paired_dz")
  expect_equal(mod_output$table$d_implied_n[[1]], "n = 24")
  expect_equal(mod_output$table$d_coherence_note[[1]],
               "Match under paired-samples dz assumption.")
})

test_that("stat_effect_size checks numeric coherence for Hedges' g, not just Cohen's d (#450)", {
  module <- "stat_effect_size"

  # Hedges' g is on the same scale as Cohen's d, so a reported g should be
  # checked against the same implied-d values, not skipped as unparseable.
  paper <- test_paper("A was bigger than B, t(124) = 1.23, p 0.013, Hedges' g = 0.34.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")
  expect_true(mod_output$table$d_coherence_assumption[[1]] %in% c(
    "paired_dz",
    "independent_equal_n",
    "independent_unequal_n_range"
  ))

  # a genuinely incoherent Hedges' g should still be flagged as no_match,
  # the same way an incoherent Cohen's d already is
  paper <- test_paper("A was bigger than B, t(20) = 1.00, p 0.32, Hedges' g = 3.00.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "no_match")
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "none")

  # bare "g =" (no "Hedges'" prefix) is also recognized
  paper <- test_paper("A was bigger than B, t(23) = 2.73, p 0.013, g = 0.56.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "paired_dz")
})

test_that("stat_effect_size recognizes a GROBID subscript collapse like 'g av' (#448)", {
  module <- "stat_effect_size"

  # GROBID renders a subscripted Hedges' g_av as plain-text "Hedges' g av" --
  # extract_eq() must keep the whole label (not drop it or split off "av" as
  # an unrelated statistic), and stat_effect_size must still recognize it as
  # an effect size and check its numeric coherence, the same as unsubscripted
  # Hedges' g.
  paper <- test_paper("A was bigger than B, t(23) = 2.73, p 0.013, Hedges' g av = 0.56.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(mod_output$table$es[[1]], "Hedges' g av = 0.56")
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "paired_dz")

  # same for Cohen's d z / d rm collapsed subscripts
  paper <- test_paper("A was bigger than B, t(23) = 2.73, p 0.013, Cohen's d z = 0.56.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")

  # the same collapsed subscript with no "Hedges'"/"Cohen's" prefix word at
  # all -- "g av" (space) and "g_av" (literal underscore) must both still be
  # recognized as an effect size and have their numeric value parsed for
  # coherence checking, not just classified as present
  paper <- test_paper("A was bigger than B, t(23) = 2.73, p 0.013, g av = 0.56.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(mod_output$table$es[[1]], "g av = 0.56")
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")

  paper <- test_paper("A was bigger than B, t(23) = 2.73, p 0.013, g_av = 0.56.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(mod_output$table$es[[1]], "g_av = 0.56")
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")
})

test_that("stat_effect_size labels an unmatched subscripted Hedges' g as indeterminate, not no_match (#455)", {
  module <- "stat_effect_size"

  # Hedges' g_av (Cumming, 2012's bias-corrected average-variance
  # standardizer) also depends on the individual condition SDs and the true
  # observed correlation, neither of which a bare t(df) preserves -- unlike
  # d_z/d_rm(r=0.5), which ARE fully determined by t/df alone. A correctly-
  # reported g_av can therefore legitimately fail every tested formula
  # without being an error, so it must be flagged as unverifiable
  # ("indeterminate"), not as a confirmed inconsistency ("no_match").
  paper <- test_paper("A was bigger than B, t(130) = 18.04, p < .001, Hedges' g av = 1.76.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(mod_output$table$d_coherence[[1]], "indeterminate")
  expect_equal(mod_output$table$d_coherence_assumption[[1]], "none")
  expect_match(mod_output$table$d_coherence_note[[1]], "g_av depends on", fixed = TRUE)

  # same without the apostrophe (GROBID sometimes drops it along with the
  # subscript: "Hedges g av" rather than "Hedges' g av") -- parse_d_stats()
  # captures the whole phrase as one label in this shape, so the check must
  # still strip the leading "Hedges" word before testing for a subscript
  paper <- test_paper("A was bigger than B, t(130) = 18.04, p < .001, Hedges g av = 1.76.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "indeterminate")

  # literal underscore and bare "gs" forms, with and without a prefix word
  for (txt in c(
    "A was bigger than B, t(130) = 18.04, p < .001, Hedges' g_av = 1.76.",
    "A was bigger than B, t(130) = 18.04, p < .001, g av = 1.76.",
    "A was bigger than B, t(130) = 18.04, p < .001, g_av = 1.76.",
    "A was bigger than B, t(130) = 18.04, p < .001, gs = 1.76."
  )) {
    mod_output <- module_run(test_paper(txt), module)
    expect_equal(mod_output$table$d_coherence[[1]], "indeterminate")
  }

  # plain, UNSUBSCRIPTED "Hedges' g" is ambiguous (could be the original
  # Hedges, 1981 small-sample correction of d_z/d_s, a deterministic
  # multiplier of d just as checkable as d_z itself) and is NOT covered by
  # this exemption -- a genuinely incoherent plain g must still be no_match,
  # the same as an incoherent Cohen's d (unchanged from #450)
  paper <- test_paper("A was bigger than B, t(20) = 1.00, p 0.32, Hedges' g = 3.00.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "no_match")

  paper <- test_paper("A was bigger than B, t(20) = 1.00, p 0.32, d = 3.00.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "no_match")

  # a genuinely COHERENT subscripted g_av must still report match, not be
  # swallowed into indeterminate just because it carries a subscript
  paper <- test_paper("A was bigger than B, t(23) = 2.73, p 0.013, Hedges' g av = 0.56.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$table$d_coherence[[1]], "match_under_assumptions")
})

test_that("stat_effect_size: d next to an F-test is not eta-squared, and F(0, 0) does not stop it (U126)", {
  s <- c("There was an effect, F(1, 40) = 6.2, p = .02, d = 0.45.",
         "Another effect, F(0, 0) = 3.1, p = .04, \u03b7p2 = .10.")
  mo <- module_run(test_paper(s), "stat_effect_size")
  expect_false(any(grepl("Eta-squared reported", mo$table$eta_coherence_note)))
  expect_true(any(mo$table$eta_coherence %in% "indeterminate"))
})

test_that("stat_effect_size keeps the note that both eta-squared kinds were reported (U125)", {
  # the partial-eta result overwrote it
  s <- "An effect, F(1, 40) = 6.2, p = .02, \u03b72 = .13, \u03b7p2 = .13."
  mo <- module_run(test_paper(s), "stat_effect_size")
  expect_true(any(grepl("Both eta-squared and partial eta-squared", mo$table$eta_coherence_note)))
})

test_that("Hedges' corrected d, eta squared in words and a t counter (#695, point 10)", {
  txt <- c("The effect was large, t(19) = 4.04, p < .001, g_z = .87.",
           "The groups differed, t(38) = 2.5, p = .017, g = .78.",
           "There was an effect, F(1, 40) = 6.5, p = .015, partial eta squared = .14.",
           "We repeat this for t = 1, ..., T datasets.",
           "Time points t = 1, 2, 3 were used.")
  t <- as.data.frame(module_run(test_paper(txt), "stat_effect_size")$table)
  # Hedges' g_z (dz times J) and g_s (equal-n d times J) match
  expect_equal(t$d_coherence_assumption[t$text_id == 1], "paired_gz")
  expect_equal(t$d_coherence_assumption[t$text_id == 2], "independent_equal_n_g")
  # "partial eta squared" written in words is read and checked
  expect_match(t$es[t$text_id == 3], "partial eta squared", fixed = TRUE)
  expect_equal(t$eta_coherence[t$text_id == 3], "match_under_assumptions")
  # a counter is no test
  expect_false(any(t$text_id %in% 4:5))
})

test_that("eta written with a look-alike letter or as n, R-squared of an F test, and t as a count (#748)", {
  txt <- c("F(2, 37) = 0.63, ƞp2 = .03, p = .95.",
           "F(1, 65) = 4.22, p = .04, Ƞp2 = .06.",
           "F(21, 41) = 2.20, p < 0.05, partial ɳ2 = 0.53.",
           "F(1,10) = 200.56, p < .001, np2 = .95.",
           "F(1,10) = 69.510, p < 0.001, n2p = 0.874.",
           "The model was significant, R² = 0.64, F(3,95) = 55.22, p < .001.",
           "F (3, 40) = 9.83, p < 0.001), accounting for 42% of the variance.",
           "At baseline (t = 0) values were stable.",
           "The groups differed, t = 3, p = .01.",
           "In groups of n1 = 20 and n2 = 22, t(40) = 2.1, p = .04, d = 0.65.",
           "The prediction error differed from zero, t(30) = 2.5, p = .02, R² = .40.",
           "R² = .30, ΔR² = .05, F(1, 95) = 6.8, p = .01.",
           "R² = .90, F(2, 50) = 3.1, p = .05.")
  mo <- module_run(test_paper(txt), "stat_effect_size")
  t <- as.data.frame(mo$table)
  coh <- function(i) t$eta_coherence[t$text_id == i]
  # look-alike letters and n read as eta, and checked
  expect_equal(t$es[t$text_id %in% 1:2], c("ηp2 = .03", "ηp2 = .06"))
  expect_equal(t$es[t$text_id == 3], "partial η2 = 0.53")
  expect_equal(t$es[t$text_id %in% 4:5], c("ηp2 = .95", "ηp2 = 0.874"))
  for (i in 1:5) expect_equal(coh(i), "match_under_assumptions", info = i)
  # R-squared, and the share of variance in words, for an F test
  expect_equal(coh(6), "match_under_assumptions")
  expect_equal(t$eta_coherence_assumption[t$text_id == 6], "r_squared")
  expect_equal(t$es[t$text_id == 7], "variance explained = 0.42")
  expect_equal(coh(7), "match_under_assumptions")
  # a count is no test; a t with a p value is, here without an effect size
  expect_false(8 %in% t$text_id)
  expect_true(is.na(t$es[t$text_id == 9]))
  # n2, the size of a group, is no effect size
  expect_equal(t$es[t$text_id == 10], "d = 0.65")
  # R-squared next to a t test belongs to another result
  expect_true(is.na(t$es[t$text_id == 11]))
  # next to a change in R-squared the F test may test the change
  expect_equal(coh(12), "indeterminate")
  expect_equal(coh(13), "no_match")
  # a sentence with an F test and a t test: R-squared goes with the F test only
  s <- "F(1, 30) = 5.2, p = .03, R² = .15, and t(28) = 2.2, p = .04."
  b <- as.data.frame(module_run(test_paper(s), "stat_effect_size")$table)
  expect_equal(b$es, c("R² = .15", NA))
  # an adjusted R-squared keeps its word and is not checked as R-squared; an F
  # value with a thousands separator is read whole; "t < 1" is a test
  s <- c("sitting, F(11, 67) = 9.31, p < 0.001, adjusted R² = 0.54.",
         "The model explained 87.1% of the variance, F(1, 473) = 3,193, p < .001, R² = .87.",
         "There was no difference, t < 1.")
  b <- as.data.frame(module_run(test_paper(s), "stat_effect_size")$table)
  expect_equal(b$es[1], "adjusted R² = 0.54")
  expect_equal(b$eta_coherence[1:2], c("indeterminate", "match_under_assumptions"))
  expect_equal(b$test_text[2], "F(1, 473) = 3193")
  expect_equal(b$test_text[3], "t < 1")
})

test_that("extract_eq reads a letter that looks like eta as eta (#748)", {
  eq <- extract_eq(c("F(2, 37) = 0.63, ƞp2 = .03", "partial ɳ2 = 0.53", "Ƞp2 = .06"))
  expect_equal(eq$lhs[eq$lhs != "F"], c("ηp2", "η2", "ηp2"))
  # and with its subscript after it, it is no p-value (#336)
  pv <- extract_p_values(c("F(1, 20) = 5, ɳ²p = .20", "Ƞ² p = .06, p = .03"))
  expect_equal(pv$p_value, .03)
})

test_that("a test without an effect size is shown when its sentence is long (#957)", {
  for (n in c(80, 400)) {
    s <- paste0("The groups ", strrep("word ", n), "differed, t(38) = 2.35, p = .024.")
    mo <- module_run(test_paper(s), "stat_effect_size")
    report <- paste(mo$report, collapse = "\n")
    first <- .report_extract_tables(mo$report)[[1]]
    expect_equal(names(first), c("Reported Test", "Sentence"))
    expect_match(first$Sentence, "t(38) = 2.35", fixed = TRUE)
    # the brief report lists the sentence
    expect_match(.report_flagged_bullets(mo), "missing effect size, namely", fixed = TRUE, all = FALSE)
  }
})

test_that("the subscript t of another symbol is no t-test (#995)", {
  no_test <- c("All other zones combined had a median R t <1 in every week.",
               "The estimate was R t = 1.35 in week 3.",
               "The estimate was R t = 0.64 (95% CrI 0.54-0.77).",
               "Reliability was good (\u03b1 = .84, \u03c9 t = .85) in the sample.",
               "The scales were reliable, \u03a9 t = .74 and \u03a9\u00a0t = .71, respectively.",
               "Power was higher in this group (M t = -.31, 95% CI = [-.40, -.22]).",
               "The logarithm fell in both years (r t = \u22120.41 and r t = \u22120.38).",
               "The carrying capacity was set at N t = 1,000.")
  mo <- module_run(test_paper(no_test), "stat_effect_size")
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$traffic_light, "na")

  is_test <- c("The groups did not differ, t < 1.",
               "The groups differed, t = 2.31.",
               "The groups differed in condition B t = 2.31, p = .03.",
               "The groups differed in condition B t = 2.31, df = 26, p = .03.",
               "One station showed an increase (L t = \u22126.6, p adj = .0003).",
               "The groups differed in condition B t(26) = 2.31.",
               "The groups differed, Student's t = 2.31.",
               "The groups differed, Welch\u2019s t = 2.31.",
               "The groups differed, Student s t = 2.31.",
               "Latency had no influence (LMM t = 0.99, N = 15).",
               "It differed at 20 \u03bcm t = -8.19.")
  t <- as.data.frame(module_run(test_paper(is_test), "stat_effect_size")$table)
  expect_equal(t$text_id, seq_along(is_test))

  # a real test in the same sentence stays, also with the same value or a
  # value that begins with the same digits
  both <- c("With \u03c9 t = .85, the groups differed, t = 2.31.",
            "With \u03c9 t = .8, the groups differed, t = .85.")
  t <- as.data.frame(module_run(test_paper(both), "stat_effect_size")$table)
  expect_equal(t$test_text, c("t = 2.31", "t = .85"))
  same <- "With \u03c9 t = .85, the groups differed, t = .85."
  expect_true(nrow(module_run(test_paper(same), "stat_effect_size")$table) > 0)
})
