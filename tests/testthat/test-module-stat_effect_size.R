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

test_that("F tests with decimal degrees of freedom", {
  s <- c("There was an effect of time, F(1.80, 161.94) = 12.4, p < .001, ηp² = .12.",
         "The effect of time, F(1.66, 30) = 15.268, p < .001, ηp² = .337, was large.",
         "The model was significant, F(6, 16177.8) = 7.31, p < .001.",
         "In Figure F(1.2) we show the data, p = .03.")
  mo <- module_run(test_paper(s), "stat_effect_size")
  t <- as.data.frame(mo$table)
  expect_equal(t$text_id, 1:3)
  expect_equal(t$test, rep("F-test", 3))
  expect_equal(t$test_text[1], "F(1.80, 161.94) = 12.4")
  expect_equal(t$es, c("ηp² = .12", "ηp² = .337", NA))
  # 1.66 * 15.268 / (1.66 * 15.268 + 30) = .458
  expect_equal(t$eta_coherence, c("match_under_assumptions", "no_match", "indeterminate"))
})

# the effect sizes of each test in a sentence, named by the value of the test
es <- function(...) {
  t <- as.data.frame(module_run(test_paper(paste0(...)), "stat_effect_size")$table)
  stats::setNames(t$es, sub("^([Ft][^=<]*[=<] ).*?([-0-9.]+)$", "\\2", t$test_text))
}

# the same in the order of the tests
expect_owners <- function(s, expected) expect_equal(unname(es(s)), expected)

test_that("each test of a sentence gets its own effect sizes", {
  # eta squared belongs to the F test, d to the t test
  expect_equal(
    es("The interaction, F(1, 34) = 3.456, p = .072, ηp² = .092, was due to a change in ",
       "one condition, t(17) = 4.134, p = .001, but not in the other, t(17) = 1.506, p = .15."),
    c("3.456" = "ηp² = .092", "4.134" = NA, "1.506" = NA))
  expect_equal(
    es("The factors interacted, F(1, 110) = 34.04, p < .001: interference was significant in ",
       "one group, t(55) = 7.35, p < .001, d = .98, and not in the other, t(55) = .25, ",
       "p = .40, d = .03."),
    c("34.04" = NA, "7.35" = "d = .98", ".25" = "d = .03"))
  # an effect size is not one of the test after it
  s <- paste("The interaction was significant in younger adults, F(1, 49) = 41.38, p < .001,",
             "ηp² = .458, but not older adults, F(1, 49) = 1.95, p = .169.")
  expect_equal(es(s), c("41.38" = "ηp² = .458", "1.95" = NA))
  mo <- module_run(test_paper(s), "stat_effect_size")
  expect_equal(mo$table$eta_coherence, c("match_under_assumptions", "indeterminate"))
  expect_equal(mo$traffic_light, "yellow")
  # after two tests, it is of the second
  expect_equal(
    es("Accuracy did not differ, F(1, 40) = 0.5, p = .48, but speed did, F(1, 40) = 8.1, ",
       "p = .007, ηp² = .40."),
    c("0.5" = NA, "8.1" = "ηp² = .40"))
  # a test and its effect size in turn, also with eta squared for a t test
  expect_equal(
    es("Accuracy differed, t(17) = 4.12, p < .001, η² = .50, and so did speed, ",
       "F(1, 17) = 5.08, p = .04, η² = .23."),
    c("4.12" = "η² = .50", "5.08" = "η² = .23"))
  # only F tests: a d is kept
  expect_equal(
    es("Both effects were small, F(1, 40) = 4.2, p = .047, d = 0.6, and F(1, 40) = 4.4, ",
       "p = .042, d = 0.7."),
    c("4.2" = "d = 0.6", "4.4" = "d = 0.7"))
})

test_that("an effect size belongs to the test it stands next to", {
  # tests in a row, then their effect sizes: by kind
  expect_equal(
    es("Both were significant, F(1, 34) = 12.5, p = .001, and t(17) = 4.13, p < .001 ",
       "(d = 0.98, ηp² = .27)."),
    c("12.5" = "ηp² = .27", "4.13" = "d = 0.98"))
  # two effect sizes of one test
  expect_equal(
    es("The effect was significant, F(1, 34) = 12.5, p = .001; a follow-up showed ",
       "t(17) = 4.13, p < .001, d = 0.98, g = 0.93."),
    c("12.5" = NA, "4.13" = "d = 0.98; g = 0.93"))
  expect_equal(
    es("The effect was significant, F(1, 34) = 12.5, p = .001, ωp² = .25, ηp² = .90, and ",
       "pairwise t(17) = 4.13, p < .001."),
    c("12.5" = "ωp² = .25; ηp² = .90", "4.13" = NA))
  # an effect size is not moved to a later test whose value it fits by chance
  expect_equal(
    es("Model 1 was significant, F(1, 95) = 6.8, p = .01, R² = .30, ΔR² = .05, as was the ",
       "predictor, t(95) = 2.6, p = .01; Model 2 was not, F(1, 95) = 1.1, p = .30."),
    c("6.8" = "R² = .30; ΔR² = .05", "2.6" = NA, "1.1" = NA))
  expect_equal(
    es("Group A improved, t(38.4) = 2.50, p = .017, d = 0.78, while Group B showed ",
       "t(40) = 2.52, p = .016."),
    c("2.50" = "d = 0.78", "2.52" = NA))
  s <- paste("Younger adults did not differ, F(1, 49) = 1.95, p = .169, ηp² = .458, while older",
             "adults did, F(1, 49) = 41.38, p < .001.")
  expect_equal(es(s), c("1.95" = "ηp² = .458", "41.38" = NA))
  mo <- module_run(test_paper(s), "stat_effect_size")
  expect_equal(mo$table$eta_coherence, c("no_match", "indeterminate"))
  expect_equal(mo$traffic_light, "red")
  # tests after one without an effect size keep their own
  expect_equal(
    es("We found A, t(20) = 2.30, p = .032, d = 0.51, B, t(20) = 0.40, p = .69, C, ",
       "t(20) = 2.70, p = .014, d = 0.60, and D, t(20) = 3.10, p = .006, d = 0.69."),
    c("2.30" = "d = 0.51", "0.40" = NA, "2.70" = "d = 0.60", "3.10" = "d = 0.69"))
  # a bound is of all tests before it
  expect_equal(
    es("There was no effect, t(40) = 1.25, p = .22, and t(40) = 0.30, p = .77, all ds < 0.20."),
    c("1.25" = "ds < 0.20", "0.30" = "ds < 0.20"))
})

test_that("an effect size can stand before its test", {
  expect_equal(
    es("Distress was related to well-being within subjects, b = -0.14, SE = 0.01, ",
       "t(1152) = -9.71, p < .001, and between subjects, b = -0.39, SE = 0.06, ",
       "t(222) = -6.89, p < .001."),
    c("-9.71" = "b = -0.14", "-6.89" = "b = -0.39"))
  expect_equal(
    es("Accuracy differed, η² = .50, t(17) = 4.12, p < .001, and so did speed, η² = .23, ",
       "F(1, 17) = 5.08, p = .04."),
    c("4.12" = "η² = .50", "5.08" = "η² = .23"))
  # the coefficients of a regression are not those of the F test of the model
  expect_equal(
    es("In the final model, F(5, 559) = 7.96, p < .001, sex was related to the scores ",
       "(β = .10, t = 2.42, p = .016), and so was discrepancy (β = -.22, t = -5.16, p < .001)."),
    c("7.96" = NA, "2.42" = "β = .10", "-5.16" = "β = -.22"))
  # once after and once before
  expect_equal(
    es("The groups differed, t(20) = 2.3, p = .03, d = 0.5, and d = 0.6, t(20) = 2.7, p = .01."),
    c("2.3" = "d = 0.5", "2.7" = "d = 0.6"))
  # with words in between, in front of the first of two tests
  expect_equal(
    es("The correlation was r = .48 in the whole sample, t(80) = 4.90, p < .001, and in women, ",
       "t(38) = 3.10, p = .004."),
    c("4.90" = "r = .48", "3.10" = NA))
})

test_that("the words between them decide, for each effect size on its own", {
  # a coefficient after its test, in a sentence that ends with a test
  expect_equal(
    es("Predictor A predicted Y, t(100) = 3.45, p < .001, β = 0.32, and groups differed, ",
       "t(100) = 2.50, p = .014, d = 0.50."),
    c("3.45" = "β = 0.32", "2.50" = "d = 0.50"))
  expect_equal(
    es("Age predicted Y, t(100) = 3.45, p < .001, b = 0.32, sex did as well, t(100) = 2.50, ",
       "p = .014, b = 0.50, but income did not, t(100) = 0.50, p = .62."),
    c("3.45" = "b = 0.32", "2.50" = "b = 0.50", "0.50" = NA))
  # a sentence that begins and ends with an effect size
  expect_equal(
    es("Model 1 was significant, R² = .25, F(2, 50) = 8.33, p < .001, and Model 2 was also ",
       "significant, F(3, 49) = 8.79, p < .001, R² = .35."),
    c("8.33" = "R² = .25", "8.79" = "R² = .35"))
  expect_equal(
    es("Model 1 explained variance, R² = .25, F(2, 50) = 8.33, p < .001, and adding Z ",
       "improved fit, ΔR² = .10, F(1, 49) = 7.54, p = .008, R² = .35."),
    c("8.33" = "R² = .25", "7.54" = "ΔR² = .10; R² = .35"))
  # the d before a t test is not one of the F test before it
  s <- paste("The interaction was significant, F(1, 40) = 12.5, p = .001, ηp² = .24; simple effects",
             "showed d = 1.08, t(40) = 3.5, p = .001, and d = 0.15, t(40) = 0.5, p = .62.")
  expect_equal(es(s), c("12.5" = "ηp² = .24", "3.5" = "d = 1.08", "0.5" = "d = 0.15"))
  expect_equal(module_run(test_paper(s), "stat_effect_size")$traffic_light, "green")
  # first after the test, then before it
  expect_equal(
    es("Group A differed, t(20) = 2.30, p = .03, d = 0.50, while for Group B, d = 0.59, ",
       "t(20) = 2.70, p = .01, and Group C showed t(20) = 3.10, p = .005."),
    c("2.30" = "d = 0.50", "2.70" = "d = 0.59", "3.10" = NA))
  expect_equal(
    es("Group A had t(20) = 2.30, p = .03, d = 0.50, Group B had d = 0.59, t(20) = 2.70, ",
       "p = .01, and Group C had d = 0.68, t(20) = 3.10, p = .005."),
    c("2.30" = "d = 0.50", "2.70" = "d = 0.59", "3.10" = "d = 0.68"))
  # an effect size with words on both sides is not one of a test without any
  expect_owners(
    paste0("Age and speed were related, r = .42, p = .001, and older adults were slower, t(54) = ",
           "2.60, p = .012, but not less accurate, t(54) = 0.80, p = .427, d = 0.22."),
    c(NA, "d = 0.22"))
  # brackets and semicolons do not separate
  expect_owners(
    paste0("The groups differed at baseline, t(60) = 2.50, p = .015, d = 0.63, and at follow-up ",
           "the difference was larger (d = 0.91), t(60) = 3.60, p < .001."),
    c("d = 0.63", "d = 0.91"))
  expect_owners(
    paste0("Trust rose after contact (t(48) = 2.90; p = .006; d = 0.41), and so did liking ",
           "(d = 0.52; t(48) = 3.68; p < .001) and closeness (d = 0.35; t(48) = 2.48; p = .017)."),
    c("d = 0.41", "d = 0.52", "d = 0.35"))
})

test_that("words within a result do not separate", {
  expect_owners(
    paste0("Both groups improved, t(24) = 4.10, p < .001, with an effect size of d = 0.82, and ",
           "t(23) = 2.20, p = .038, respectively."),
    c("d = 0.82", NA))
  expect_owners(
    paste0("The cue sped up responses, t(23) = 4.41, p < .001, mean difference = 34 ms, dz = 0.90, ",
           "and t(23) = 2.10, p = .047, in the first and in the second block."),
    c("dz = 0.90", NA))
  expect_owners(
    paste0("Two contrasts were significant, t(40) = 2.90, Holm-adjusted p = .012, d = 0.91, and ",
           "t(40) = 2.60, Holm-adjusted p = .013."),
    c("d = 0.91", NA))
  expect_owners(
    paste0("Accuracy and speed differed, F(1, 38) = 9.20, p = .004 (Bonferroni corrected), ηp² = .19, ",
           "and F(1, 38) = 4.40, p = .043 (Bonferroni corrected)."),
    c("ηp² = .19", NA))
  expect_owners(
    paste0("Income and education predicted trust, β = 0.32 (SE 0.08), t(211) = 4.00, p < .001, and ",
           "β = 0.21, standard error = 0.07, t(211) = 3.00, p = .003."),
    c("β = 0.32", "β = 0.21"))
  expect_owners(
    paste0("Pain and disability fell, d = 0.46, 95% CI 0.13 to 0.79, t(142) = 2.78, p = .006, and ",
           "d = 0.38, 95% credible interval [0.05, 0.71], t(142) = 2.27, p = .025."),
    c("d = 0.46", "d = 0.38"))
})

test_that("tests and effect sizes in turn", {
  # whatever the words, and the kind of test
  expect_owners(
    paste0("Men scored higher in both, t(310) = 4.52, p < .001, a difference of 1.34 points, ",
           "d = 0.51, and t(310) = 2.48, p = .014, a difference of 0.71 points, d = 0.28."),
    c("d = 0.51", "d = 0.28"))
  expect_owners(
    paste0("Speed and accuracy showed the effect, t(23) = 3.10, p = .005, ηp² = .29, and ",
           "F(2, 46) = 4.40, p = .018, ηp² = .16."),
    c("ηp² = .29", "ηp² = .16"))
  # one name before and one after each test
  expect_owners(
    paste0("Reading and vocabulary predicted recall, b = 0.32, SE = 0.08, t(211) = 4.00, p < .001, ",
           "β = 0.28, and b = 0.21, SE = 0.07, t(211) = 3.00, p = .003, β = 0.20."),
    c("b = 0.32; β = 0.28", "b = 0.21; β = 0.20"))
  # the first effect size is of a test that is not read
  expect_owners(
    paste0("Men and women differed (d = 0.40), but older adults did not, t(60) = 0.80, p = .427, ",
           "d = 0.20, and neither did students, t(60) = 0.60, p = .551."),
    c("d = 0.20", NA))
})

test_that("as many effect sizes as tests go by their order", {
  # also when one of them is a limit
  s <- paste("Two tests were run, F(1, 40) = 0.10, p = .75, and F(1, 40) = 0.15, p = .70",
             "(ηp² < .01 and ηp² = .50).")
  expect_equal(es(s), c("0.10" = "ηp² < .01", "0.15" = "ηp² = .50"))
  expect_equal(module_run(test_paper(s), "stat_effect_size")$traffic_light, "red")
  # the same name, written in two ways
  expect_equal(
    es("Both differed, t(23) = 2.73, p = .012, and t(23) = 2.98, p = .007 (Hedges's g = 0.56 ",
       "and g = 0.61)."),
    c("2.73" = "Hedges's g = 0.56", "2.98" = "g = 0.61"))
  expect_equal(
    es("Both differed, t(23) = 2.73, p = .012, and t(23) = 2.98, p = .007 (d_z = 0.56 and dz = 0.61)."),
    c("2.73" = "d_z = 0.56", "2.98" = "dz = 0.61"))
  expect_equal(
    es("Both differed, F(1, 40) = 8.2, p = .007, and F(1, 40) = 12.6, p = .001 (partial η² = .17 ",
       "and ηp² = .24)."),
    c("8.2" = "partial η² = .17", "12.6" = "ηp² = .24"))
  expect_equal(
    es("Both predicted Y, t(40) = 2.2, p = .034, and t(40) = 3.6, p = .001 (beta = .17 and β = .24)."),
    c("2.2" = "beta = .17", "3.6" = "β = .24"))
  # Cohen's f is of the F test
  expect_equal(
    es("Main effect A, F(1, 40) = 8.1, p = .007, and comparison B, t(40) = 2.5, p = .017, had ",
       "f = 0.45 and d = 0.78."),
    c("8.1" = "f = 0.45", "2.5" = "d = 0.78"))
})

test_that("partial eta squared of Welch's ANOVA is not checked", {
  s <- c("Welch's ANOVA showed a significant group difference, F(2, 43.34) = 6.17, p = .004, ηp² = .15.",
         "The groups differed, F(2, 43.34) = 6.17, p = .004, ηp² = .22.")
  mo <- module_run(test_paper(s), "stat_effect_size")
  expect_equal(mo$table$eta_coherence, c("indeterminate", "match_under_assumptions"))
  expect_match(mo$table$eta_coherence_note[1], "Welch")
  expect_equal(mo$traffic_light, "green")
})

test_that("effect sizes and their tests in sentences of real papers", {
  # from papers in Psychological Science, the Journal of Cognition, PLOS ONE
  # and BMC journals, as metacheck reads them
  # effect sizes after their tests
  expect_owners(
    paste0("The congruency effect was significant for both faces, F(1, 21) = 14.64, p < .001, ",
           "ηp² = .41, and dot patterns, F(1, 21) = 14.53, p = .001, ηp² = .41, as was the ",
           "interaction between congruency and alignment, F(1, 21) = 9.17, p = .006, ηp² = .30, ",
           "and F(1, 21) = 6.39, p = .020, ηp² = .23, respectively."),
    c("ηp² = .41", "ηp² = .41", "ηp² = .30", "ηp² = .23"))
  expect_owners(
    paste0("At pretest, the groups did not differ, F(2, 72) = 0.65, p = .526; ηp² = .02, ",
           "whereas they did differ at posttest, F(2, 72) = 3.13, p = .0497, ηp² = .08."),
    c("ηp² = .02", "ηp² = .08"))
  expect_owners(
    paste0("Finally, significant effects of Age (t = 4.22; p < 0.0001; ηp² = 0.029) and Gender ",
           "(t = 5.31; p < 0.0001; ηp² = 0.046) were observed."),
    c("ηp² = 0.029", "ηp² = 0.046"))
  expect_owners(
    paste0("ANOVA indicated a main effect of Set 2 rotation (F(5,20) = 44.71, p < .001, η² p = ",
           ".92) and a main effect of proportion (F(3,12) = 62.18, p < .001, η² p = .94)."),
    c("η² p = .92", "η² p = .94"))
  # before them
  expect_owners(
    paste0("Contrary to our prediction, results showed that neither classifier's performance ",
           "was significantly correlated with performance on the touch-communication ",
           "task-sender: r = -.05, 95% CI = [-.41, .33], t(27) = -0.24, p = .8153; receiver: r ",
           "= -.19, 95% CI = [-.52, .19], t(27) = -1.02, p = .3166 (including only those ",
           "individuals with classifier data for at least 10 trials; Fig. 2e)."),
    c("r = -.05", "r = -.19"))
  expect_owners(
    paste0("In other words, veracity had a much bigger impact on accuracy judgments, Cohen's d ",
           "= 0.657, 95% confidence interval (CI) = [0.477, 0.836], F(1, 25586) = 42.24, p < ",
           ".0001, than on sharing intentions, d = 0.121, 95% CI = [0.030, 0.212], F(1, 25586) ",
           "= 6.74, p = .009."),
    c("Cohen's d = 0.657", "d = 0.121"))
  expect_owners(
    paste0("Examining resilience factors individually revealed an identical pattern of for ",
           "social support and mastery, b = -0.58, SE = 0.21, β = -0.121, t(182) = 2.73, p = ",
           ".007, and b = -0.27, SE = 0.09, β = -0.150, t(170) = 3.18, p = .002, respectively."),
    c("b = -0.58; β = -0.121", "b = -0.27; β = -0.150"))
  expect_owners(
    paste0("Current trial type did not interact with prior trial type (b = -8.67, 95% CI = ",
           "[-23.05, 5.71], d = 0.05, t = -1.18, p = .237) or with trial order (b = 5.55, 95% ",
           "CI = [-0.71, 11.8], d = 0.03, t = 1.74, p = .082)."),
    c("b = -8.67; d = 0.05", "b = 5.55; d = 0.03"))
  expect_owners(
    paste0(": corrugator, b = -0.05, 95% CI [-0.14, 0.03], F(1, 82.1) = 1.64; levator, b = ",
           "0.01, 95% CI [-0.06, 0.07], F(1, 82.0) = 0.05; zygomaticus, b = 0.00, 95% CI ",
           "[-0.07, 0.06], F(1, 81.9) = 0.01; depressor b = -0.03, 95% CI [-0.21, 0.16], F(1, ",
           "47.8) = 0.07; all p > .204."),
    c("b = -0.05", "b = 0.01", "b = 0.00", "b = -0.03"))
  expect_owners(
    paste0("No significant effect of intervention type was found for pre-post change in ",
           "participant on-task thought (Adjusted R² change = -0.0071, F(3, 111) = 0.57, p = ",
           "0.57) nor change in otherfocused thought (Adjusted R² = -0.0078, F(2, 111) = 0.56, ",
           "p = 0.57)."),
    c("ΔR² = -0.0071", "adjusted R² = -0.0078"))
  expect_owners(
    paste0("Similar results were obtained when fitting the dependent variables in two ",
           "exhaustive GLMMs that considered RT (early: β = -.022, t = -1.56, p = .12; late: β ",
           "= -.019, t = -3.22, **p = .001) and accuracy (early: β = .023, z = .26, p = .79; ",
           "late: β = -.07, z = -.84, p = .4) as the dependent variables and participants as a ",
           "random effect (see Methods for details)."),
    c("β = -.022", "β = -.019"))
  # a second one behind the p value
  expect_owners(
    paste0("There was also a significant effect of avatar-age (β = 86.91, t(4042) = 2.23, p = ",
           "0.026; Std. β = 0.11) with slower response times for child avatars."),
    "β = 86.91; β = 0.11")
  # words within a result, but tests and effect sizes in turn
  expect_owners(
    paste0("Next, we compared these data with those obtained from Experiment 1 and found that ",
           "the strength of motion perception induced by the predictive cues was equivalent to ",
           "those induced by 10%-or 20%-motion signals-10%: t(38) = 0.11, false discovery rate ",
           "(FDR)-corrected p = .913, Cohen's d = 0.03; 20%: t(38) = -1.13, FDR-corrected p = ",
           ".308, Cohen's d = 0.35, independent-samples t tests."),
    c("Cohen's d = 0.03", "Cohen's d = 0.35"))
  # with effect sizes of other results, or of tests that are not read
  expect_owners(
    paste0("There was a significant effect of Frequency in error rates (b = 0.88; SE = 0.18; z ",
           "= 4.87) and RTs (b = 0.04; SE = 0.00; t = 4.88)."),
    "b = 0.04")
  expect_owners(
    paste0("The PE-ANOVA only yielded a significant main effect of transition (i.e., overall ",
           "switch costs of 4.41%), F(1, 69) = 73.96, p < .001, ηp² = .52 (with all other ps > ",
           ".342, ηp² < .02)."),
    c("ηp² = .52"))
  expect_owners(
    paste0("Although the means of the two liking ratings did not differ significantly, t(617) = ",
           "1.27, p = .20, d = 0.05, the baseline and postconversation liking measures were ",
           "only moderately correlated (r = .48, p < .001)."),
    c("d = 0.05"))
  expect_owners(
    paste0("This was expressed both in RTs (b = 76.23, SE = 28.69, t = 2.66) and errors (b = ",
           "0.76, SE = 0.16, z = 4.65)."),
    c("b = 76.23"))
  expect_owners(
    paste0("Unsurprisingly given that the two instruction groups had so far had identical ",
           "experiences, there was no main effect of instruction group, F < 1, p = .808, ηp² = ",
           "0.01, nor interaction between instruction group and distractor type, F (1,183) = ",
           "1.96, p = .164, ηp² =0.01."),
    c("ηp² = 0.01"))
  expect_owners(
    paste0("As expected, the implementation based on the usage of four different task sets for ",
           "the four task-dimension combinations, revealed the preparation and task switch ",
           "reduction effects: F(1,18) = 165.41, p < 0.001, ηp² = 0.90 for the factor CTI, ",
           "F(1,18 = 29.07, p < 0.001, ηp² = 0.62 for the task switch cost, and F(1,18) = ",
           "55.99, p < 0.001, ηp² = 0.77 for their interaction."),
    c("ηp² = 0.90", "ηp² = 0.77"))
  expect_owners(
    paste0("An ANOVA parallel to the one conducted on median RTs revealed only (marginal) ",
           "significant main effects of transition, F(1, 31) = 3.37, p = .076, ηp² = .10, and ",
           "mapping, F(1, 31) = 4.58, p = .040, ηp² = .13, but no significant interaction (with ",
           "p = .458 and ηp² = .02)."),
    c("ηp² = .10", "ηp² = .13"))
  expect_owners(
    paste0("F(1, 78.0) = 0.35, p = .557; levator, b = 0.00, 95% CI [-0.03, 0.03], F(1, 77.9) = ",
           "0.05, p = .829; zygomaticus, b = 0.01, 95% CI [-0.01, 0.04], F(1, 77.8) = 0.90, p = ",
           ".345; depressor, b = 0.00, 95% CI [-0.07, 0.07], F(1, 67.2) = 0.00, p = 996."),
    c(NA, "b = 0.00", "b = 0.01", "b = 0.00"))
  # sentences that begin in the middle of a result
  expect_owners(") = 4.15, p < .001, d = 0.85; 330 ms: t(47) = 4.46, p < .001, d = 0.85.", "d = 0.85")
  expect_owners(
    paste0(",176) = 150.48, MSe = 309.2, 2 p η = .46, showed that all participants repeated the ",
           "same strategy more often on repeated (78.3%) than on neutral (60.3%; F(1,88) = 71.20, ",
           "MSe = 208.7, or than on unrepeated targets (33.6%; F(1,88) = 181.65, MSe = 505.8, 2 p ",
           "η = .67), and more often on neutral than on unrepeated targets (F(1,88) = 154.15, MSe ",
           "= 213.0, 2 p η = .64)."),
    c(NA, "η = .67", "η = .64"))
})

test_that("semicolons, limits and names", {
  # a semicolon within a result
  expect_owners("In accuracy, t(20) = 2.30; p = .03; d = 0.50, and t(20) = 2.70; p = .01; d = 0.59.",
                c("d = 0.50", "d = 0.59"))
  # a limit in the plural, or one after "both", is of all tests of the row, another one is not
  expect_owners(paste("There was no effect, t(40) = 1.25, p = .22, and t(40) = 0.30, p = .77,",
                      "both Cohen's d < 0.20."), rep("Cohen's d < 0.20", 2))
  expect_owners("Both groups improved, t(24) = 2.25, p = .034, and t(24) = 2.27, p = .032, both ds = 0.45.",
                rep("ds = 0.45", 2))
  expect_owners("A differed, F(1, 19) = 14.36, p = .001, but B did not, F(1, 19) = 0.01, p = .93, ηp² < .001.",
                c(NA, "ηp² < .001"))
  # an effect size of the next test, with words between it and both
  expect_owners(paste("Group A differed, t(20) = 2.30, p = .03, generalized η² = .21, and Group B did not,",
                      "t(20) = 0.30, p = .77, generalized η² = .01."), c("η² = .21", "η² = .01"))
  # F is a test, f an effect size
  expect_owners("Position mattered, F(2, 58) = 517.05, p < .001, f = 4.22, size did not, F(2, 58) = 3.09, p = .053.",
                c("f = 4.22", NA))
  # a minus of Unicode, and a sentence in which an equation stands twice
  expect_owners(paste("A was negative, b = \u2212 0.12, t(50) = \u22122.10, p = .04, and so was B,",
                      "b = \u22120.12, t(50) = \u22122.10, p = .04."), rep("b = -0.12", 2))
})

# the table of the module for these sentences, a row for each test
es_table <- function(...) as.data.frame(module_run(test_paper(c(...)), "stat_effect_size")$table)

test_that("an effect size given as a bound fits when an implied value is on its side", {
  t <- es_table("F(1, 50) = 0.50, p = .48, ηp² < .05.", "F(1, 50) = 20.50, p < .001, ηp² < .05.",
                "F(1, 50) = 20.50, p < .001, ηp² ≥ .20.", "F(1, 50) = 0.50, p = .48, R² < .05.",
                # an exact one counts more
                "F(1, 50) = 0.50, p = .48, ηp² = .10, ηp² < .15.")
  expect_equal(t$eta_coherence == "match_under_assumptions", c(TRUE, FALSE, TRUE, TRUE, FALSE))
  t <- es_table("t(40) = 0.20, p = .84, d < 0.20.", "t(40) = 0.20, p = .84, d > 0.80.",
                "t(40) = 3.20, p = .003, d > 0.80.", "t(40) = 0.20, p = .84, d = 0.50, ds < 0.60.",
                "t(40) = -0.20, p = .84, d > -0.20.", "t(40) = -0.20, p = .84, d < -0.80.")
  expect_equal(t$d_coherence == "match_under_assumptions", c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE))
})

test_that("each F test gets its own share of variance, and an additional share is not checked", {
  t <- es_table(paste("Step 1 explained 23% of the variance, F(2, 97) = 14.49, p < .001, and Step 2 explained",
                      "31% of the variance, F(3, 96) = 14.38, p < .001."),
                "It explained 23% and not 31% of the variance or 40% of the variance, F(3, 96) = 14.38, p < .001.",
                "Anxiety explained an additional 5% of the variance, F(1, 95) = 6.80, p = .01.",
                "R² = .30, a further 5% of variance, F(1, 95) = 6.80, p = .01.",
                "It explained 5% of the variance over and above age, F(1, 95) = 6.80, p = .01.")
  expect_equal(t$es, c("variance explained = 0.23", "variance explained = 0.31",
                       "variance explained = 0.31; variance explained = 0.4",
                       "additional variance explained = 0.05",
                       "R² = .30; additional variance explained = 0.05", "additional variance explained = 0.05"))
  expect_equal(t$eta_coherence, c(rep("match_under_assumptions", 3), rep("indeterminate", 3)))
  # one share for two tests: it is not known whose it is
  t <- es_table("The model explained 42% of the variance, F(3, 40) = 9.83, p < .001, and so did age, F(1, 40) = 5.10, p = .03.")
  expect_equal(t$es, rep("variance explained (by one of these tests) = 0.42", 2))
  expect_equal(t$eta_coherence, rep("indeterminate", 2))
})

test_that("a change in R squared in words, and 'adjusted R^2', are not checked as R squared", {
  t <- es_table("R² = .30, R² change = .05, F(1, 95) = 6.80, p = .01.", "The change in R² = .05, F(1, 95) = 6.80, p = .01.",
                "R2change = .05, F(1, 95) = 6.80, p = .01.", "R2_change = .05, F(1, 95) = 6.80, p = .01.",
                "\u2206R2 = .05, F(1, 95) = 6.80, p = .01.", "F(11, 67) = 9.31, p < .001, adjusted R^2 = .54.",
                "The change = .05, F(1, 95) = 6.80, p = .01.", "F(11, 67) = 9.31, p < .001, R^2 = .30.")
  expect_equal(t$es, c("R² = .30; ΔR² = .05", rep("ΔR² = .05", 3), "ΔR2 = .05", "adjusted R^2 = .54", NA, "R^2 = .30"))
  expect_equal(t$eta_coherence, c(rep("indeterminate", 7), "no_match"))
})

test_that("R squared fits as a percentage, or as an adjusted one that is not called so", {
  t <- es_table("F(1, 28) = 24, p < .001, R² = 46%.", "F(1, 28) = 24, p < .001, R-sq = 46 %.", "F(1, 28) = 24, p < .001, ηp² = 46%.",
                # a point is missing here
                "F(1, 28) = 24, p < .001, ηp² = 46.", "t(39) = 3.00, p = .005, d = 0.47, SEM = 0.47%.",
                "F(1, 11) = 6.48, p = .03, R² = .313.", "F1,11 = 0.59, P = 0.46, R² = -0.036.", "F(1, 11) = 0.59, p = .46, R² = -0.36.")
  expect_equal(t$es, c("R² = 46%", "R-sq = 46%", "ηp² = 46%", "ηp² = 46", "d = 0.47", "R² = .313", "R² = -0.036", "R² = -0.36"))
  expect_equal(t$eta_coherence, c(rep("match_under_assumptions", 3), "no_match", NA, rep("match_under_assumptions", 2), "indeterminate"))
  expect_equal(grepl("adjusted R-squared of the whole model", t$eta_coherence_note), c(rep(FALSE, 5), TRUE, TRUE, FALSE))
})

test_that("eta squared is read with spaces in its name", {
  t <- es_table("F(1, 52) = 4.17, p = .046, η p2 = .07.", "F(1, 52) = 4.17, p = .046, ɳ p 2 = .07.",
                "F(1, 52) = 4.17, p = .046, ηP 2 = .07.", "F(1, 52) = 4.17, p = .046, η 2 = .07.")
  expect_equal(t$es, c("ηp2 = .07", "ηp2 = .07", "ηP2 = .07", "η2 = .07"))
  expect_equal(t$eta_coherence, c(rep("match_under_assumptions", 3), "indeterminate"))
})

test_that("names of effect sizes: Cohen's d is not f, 'partial eta-squared', d_s and g_s", {
  t <- es_table("F(1, 40) = 6.20, p = .02, Cohen's d = 0.79.", "F(1, 40) = 6.20, p = .02, Cohen's f² = 0.15.",
                "F(1, 40) = 6.20, p = .02, Cohen's f^2 = 0.15.")
  expect_equal(grepl("Cohen's f not checked", t$eta_coherence_note), c(FALSE, TRUE, TRUE))
  t <- es_table("F(1, 40) = 6.50, p = .015, partial eta-squared = .40.", "F(1, 40) = 6.50, p = .015, partial η^2 = .14.",
                "F(1, 40) = 6.50, p = .015, eta-squared = .14.")
  expect_equal(t$eta_coherence, c("no_match", "match_under_assumptions", "indeterminate"))
  t <- es_table("t(20) = 1.00, p = .33, d_s = 3.00.", "t(20) = 1.00, p = .33, d_s = 0.43.",
                "t(20) = 1.00, p = .33, g_s = 3.00.", "t(20) = 1.00, p = .33, g_s = 0.43.")
  expect_equal(t$d_coherence, c("no_match", "match_under_assumptions", "indeterminate", "match_under_assumptions"))
})

test_that("a time is no t test", {
  expect_null(es_table("At t = 30 min, it was higher, p < .05.", "The signal peaked at t = 2.5 s.",
                       "It grew until t = 1.0 × 10^7 generations (p < .05).", "The step was ∆t = 1.25, p < .05.")$test)
  expect_equal(es_table("They differed, t = 2.5, p = .01.", "They differed, t = 2.5 (see Table 2).")$test,
               rep("t-test", 2))
})

test_that("tests with their degrees of freedom elsewhere, and eta read as h, are found", {
  t <- es_table("F1,97 = 393.17, p < .001, ηp2 = .80.", "t30 = 4.09, p < .001, d = 0.73.",
                "It differed (F = 11.12, df = 1/87, p = 0.001).", "F(1, 35) = 16.47, p < .001, 2 p h = .320.")
  expect_equal(t$test_text, c("F(1, 97) = 393.17", "t(30) = 4.09", "F(1, 87) = 11.12", "F(1, 35) = 16.47"))
  expect_equal(t$es, c("ηp2 = .80", "d = 0.73", NA, "ηp2 = .320"))
  expect_equal(c(t$eta_coherence[c(1, 4)], t$d_coherence[2]), rep("match_under_assumptions", 3))
})

test_that("the implied d_rm, whole people in two groups, and both problems in the summary", {
  t <- es_table("t(23) = 2.73, p = .01, d = 1.09.", "t(23) = 2.73, p = .01, g = 1.06.")
  # d_rm = d_z * sqrt(2 * (1 - r)), which is d_z for r = .5
  expect_equal(t$d_implied_paired_drm_r05, t$d_implied_paired_dz)
  expect_equal(t$d_implied_n, rep("n1 = 12, n2 = 13, N = 25", 2))
  for (i in 1:2) expect_match(t$d_coherence_note[i], "n1 = 12, n2 = 13", fixed = TRUE)

  s <- c("t(23) = 2.73, p = .01, d = 0.56.", "t(20) = 1.00, p = .33.", "t(20) = 1.00, p = .33, d = 3.00.")
  summary_of <- function(s) module_run(test_paper(s), "stat_effect_size")$summary_text
  expect_match(summary_of(s), "without an effect size.*also appear inconsistent")
  expect_no_match(summary_of(s[1:2]), "inconsistent")
})

test_that("a minus printed as a dash does not part a test from its effect size", {
  for (minus in c("-", "\u2212", "\u2212 ", "\u2013", "\u2013 ")) {
    t <- es_table(sprintf("t(92) = 2.10, p = .04, M = %s1.20, d = 0.44; t(92) = 5.33, p < .001.", minus))
    expect_equal(t$es, c("d = 0.44", NA), info = minus)
    expect_equal(t$d_coherence, c("match_under_assumptions", "indeterminate"), info = minus)
    # and keeps the word before the name
    t <- es_table(sprintf("Adjusted R\u00b2 = %s0.04, F(2, 40) = 0.12, p = .89.", minus))
    expect_equal(t$es, "adjusted R\u00b2 = -0.04", info = minus)
    expect_equal(t$eta_coherence, "indeterminate", info = minus)
  }
})
