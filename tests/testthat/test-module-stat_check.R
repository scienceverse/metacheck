
test_that("stat_check counts one-sided tests as consistent when the paper says its tests are one-sided (#695, point 5)", {
  t <- data.frame(test_type = c("t", "t", "t", "F"), df1 = c(NA, NA, NA, 1), df2 = c(507.82, 40, 40, 40),
                  test_value = c(-1.93, 1.93, 1.93, 3.72), p_comp = "=", reported_p = c(.973, .03, .30, .03),
                  raw = c("t(507.82) = -1.93, p = .973", "t(40) = 1.93, p = .03", "t(40) = 1.93, p = .30",
                          "F(1, 40) = 3.72, p = .03"))
  # the other direction, half the two-sided p, not a wrong p, and F(1, df) as t squared
  expect_equal(.stat_one_sided_fits(t), c(TRUE, TRUE, FALSE, TRUE))
  one <- test_paper(c("All hypothesis tests were one-sided.",
                      "The effect went the other way, t(507.82) = -1.93, p = .973."))
  two <- test_paper("The effect went the other way, t(507.82) = -1.93, p = .973.")
  expect_true(.paper_says_one_sided(one))
  expect_equal(module_run(one, "stat_check")$traffic_light, "green")
  expect_false(module_run(two, "stat_check")$traffic_light == "green")
  # an equivalence test is left out
  tost <- test_paper("The equivalence test was significant, t(507.82) = 1.93, p = .973.")
  expect_equal(nrow(module_run(tost, "stat_check")$table), 0)
})

test_that("stat_check reads a statistic with < as a bound, and a variance test's two-sided p (#695, point 6)", {
  t <- data.frame(test_type = c("F", "F", "F", "t"), df1 = c(1, 20, 20, NA), df2 = c(104, 20, 20, 30),
                  test_comp = c("<", "=", "=", ">"), test_value = c(0.01, 1.4, 1.4, 3),
                  p_comp = c("=", "=", "=", "<"), reported_p = c(.939, .458, .458, .01),
                  raw = c("F(1, 104) < 0.01, p = .939", "F(20, 20) = 1.40, p = .458",
                          "F(20, 20) = 1.40, p = .458", "t(30) > 3, p < .01"),
                  text = c("x", "The variances were equal, F(20, 20) = 1.40, p = .458.",
                           "An effect, F(20, 20) = 1.40, p = .458.", "y"))
  # a bound fits; twice the p fits only in a sentence about equal variances
  expect_equal(.stat_bound_or_variance_fits(t), c(TRUE, TRUE, NA, TRUE))
  expect_equal(module_run(test_paper("There was no effect, F(1, 104) < 0.01, p = .939."), "stat_check")$traffic_light,
               "green")
})

test_that("stat_check reads the rounding of a p with an exponent at its power of ten", {
  # "2.0e-13" was read as a p with one decimal, so every p below .05 fitted it
  half <- .stat_half_units(c("t(40) = 2.50, p = 2.0e-13", "t(40) = 2.5, p = 1.5E-3", "t(40) = 2, p = .008"))
  expect_equal(half$test, c(.005, .05, .5))
  expect_equal(half$p, c(.5e-14, .5e-4, .0005))
  t <- data.frame(test_type = "t", df1 = NA, df2 = 40, test_value = 2.5, p_comp = "=",
                  reported_p = c(2e-13, 8.3e-3, .008),
                  raw = c("t(40) = 2.50, p = 2.0e-13", "t(40) = 2.50, p = 8.3e-3", "t(40) = 2.50, p = .008"))
  expect_equal(.stat_one_sided_fits(t), c(FALSE, TRUE, TRUE))
  bound <- data.frame(test_type = "F", df1 = 1, df2 = 104, test_comp = "<", test_value = 0.01,
                      p_comp = "=", reported_p = 2e-13, raw = "F(1, 104) < 0.01, p = 2.0e-13", text = "x")
  expect_false(.stat_bound_or_variance_fits(bound))
  paper <- test_paper(c("All tests were one-sided.", "There was an effect, t(40) = 2.50, p = 2.0e-13."))
  expect_equal(module_run(paper, "stat_check")$traffic_light, "red")
})

test_that("stat_check says that a flagged p can be corrected for multiple comparisons (#992)", {
  says <- function(txt) {
    mo <- module_run(test_paper(txt), "stat_check")
    # the flag stays, whether or not the sentence is shown
    expect_equal(mo$traffic_light, "red")
    hit <- grep("mentions? a correction for multiple comparisons", mo$report, value = TRUE)
    if (length(hit)) hit else ""
  }
  too_high <- "The first two groups did not differ, t(77.6) = 2.11, p = .292."
  too_low <- "The first two groups differed, t(77.6) = 2.11, p = .012."

  one <- says(c("We used Games-Howell post-hoc tests.", too_high))
  expect_match(one, "This paper mentions a correction for multiple comparisons (Games-Howell).", fixed = TRUE)
  expect_match(one, "higher than the recomputed ones", fixed = TRUE)
  two <- says(c("Tests were Bonferroni corrected.", "Post-hoc tests used Tukey's HSD.", too_high))
  expect_match(two, "(Bonferroni, Tukey)", fixed = TRUE)
  # a correction without a name
  none <- says(c("All p-values were corrected for multiple comparisons.", too_high))
  expect_match(none, "multiple comparisons. StatCheck", fixed = TRUE)

  # a p that is too low cannot be a corrected one, and no correction is named
  expect_equal(says(c("We used Games-Howell post-hoc tests.", too_low)), "")
  expect_equal(says(too_high), "")
})

test_that(".paper_names_correction reads the corrections of the paper itself (#992)", {
  named <- function(txt) unname(.paper_names_correction(test_paper(txt)))
  expect_equal(named("We used Holm-Bonferroni corrected p-values."), "Bonferroni, Holm")
  expect_equal(named("P-values were adjusted with the Benjamini-Hochberg method."), "false discovery rate")
  expect_equal(named("Tests were adjusted with Hochberg's method."), "Hochberg")
  expect_equal(named("Pairwise comparisons used the \u0160id\u00e1k correction."), "\u0160id\u00e1k")
  expect_equal(named("Contrasts were tested with Scheff\u00e9's method."), "Scheff\u00e9")
  expect_equal(named("Multiple comparisons corrections were applied."), "")
  expect_equal(named("The difference did not survive Bonferroni correction."), "Bonferroni")
  # no correction, or no correction of the p-values
  expect_equal(named("P-values were not corrected for multiple comparisons."), NA_character_)
  expect_equal(named("We used t-tests which were not Bonferroni-corrected."), NA_character_)
  expect_equal(named("We report p-values without Bonferroni correction."), NA_character_)
  expect_equal(named("We used a Bonferroni-corrected alpha level of .0125."), NA_character_)
  expect_equal(named("Tukey boxplots show the data."), NA_character_)
  expect_equal(named("Participants differed, as Holm et al. (2010) found in a test."), NA_character_)
  expect_equal(named("The groups differed."), NA_character_)
  # a cited title in the reference list is no statement of the paper
  p <- test_paper(c("The groups differed.", "Holm, S. (1979). A multiple test procedure."))
  expect_equal(unname(.paper_names_correction(p)), "Holm")
  p$text$kind <- c("sentence", "reference")
  expect_equal(unname(.paper_names_correction(p)), NA_character_)
})
