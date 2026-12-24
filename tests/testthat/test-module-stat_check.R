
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

test_that("stat_check: a one-sided test elsewhere in the paper does not excuse every p-value", {
  light <- function(...) module_run(test_paper(c(...)), "stat_check")$traffic_light
  one <- "The first hypothesis was tested with a one-tailed test."
  # "p > .05" fits 1 minus half the two-sided p for every t
  expect_equal(light(one, "They did not differ, t(40) = 3.50, p > .05."), "red")
  expect_equal(light(one, "They did not differ, t(40) = -3.50, p > .05, one-tailed."), "green")
  expect_equal(light(one, "They did not differ, t(40) = -3.50, p > .99."), "green")
  # p = .000 is always an error, also for a bound
  expect_equal(light(one, "It was strong, t(40) = 8.00, p = .000."), "red")
  expect_equal(light("It was strong, F(1, 40) > 100, p = .000."), "red")
  # the test's own sentence decides
  expect_equal(light(one, "It was positive, t(28) = 1.80, p = .041."), "green")
  for (two in c("Two-tailed", "2-tailed", "Two\u2010tailed"))
    expect_equal(light(one, paste(two, "t-tests showed an effect, t(28) = 1.80, p = .041.")), "red", info = two)
  # with other hyphens and as a digit
  for (s in c("The test was one\u2010tailed.", "The test was one\u2013sided.", "The test was 1-tailed."))
    expect_equal(light(s, "It was positive, t(28) = 1.80, p = .041."), "green", info = s)
  # a paper that says that its tests are not one-sided
  for (s in c("We used no one-tailed tests.", "We tested non-directional hypotheses.",
              "We had no directional predictions.", "The tests were not one-sided."))
    expect_equal(light(s, "It was positive, t(28) = 1.80, p = .041."), "red", info = s)
})

test_that("stat_check: the smaller tail of a variance ratio below 1, and a bound is not rounded", {
  light <- function(x) module_run(test_paper(x), "stat_check")$traffic_light
  expect_equal(light("The variances were equal, F(20, 20) = 0.71, p = .451."), "green")
  expect_equal(light("The variances were equal, F(20, 20) = 1.00, p = 1.00."), "green")
  expect_equal(light("The variances were equal, F(20, 20) = 0.71, p = .300."), "red")
  # an F below 1 has a p above .32 here
  expect_equal(light("There was no effect, F(1, 40) < 1, p = .25."), "red")
  expect_equal(light("There was no effect, F(1, 40) < 1, p = .35."), "green")
})

test_that("stat_check: a corrected p-value is larger than the recomputed one", {
  light <- function(x) module_run(test_paper(x), "stat_check")$traffic_light
  for (s in c("They differed, t(28) = 2.80, p = .027 (Bonferroni corrected).", "Tukey's test: t(28) = 2.80, p = .025.",
              "They differed, t(28) = 2.80, p = .018, corrected for multiple comparisons.",
              "With the \u0160id\u00e1k method, t(28) = 2.80, p = .027.", "They differed, t(28) = 2.80, p = .03, FDR-adjusted.",
              "They differed, t(28) = 2.80, p = .03 (Newman\u2013Keuls test).", "They differed, t(28) = 2.80, p = .03, family-wise error corrected.",
              "After a correction for multiple comparisons, t(28) = 2.80, p = .03.",
              "They did not differ after Bonferroni correction, t(28) = 2.80, n.s."))
    expect_equal(light(s), "green", info = s)
  # smaller, or only the alpha level is corrected, or something else is
  for (s in c("Tukey's test: t(28) = 2.80, p = .004.", "At a Bonferroni-corrected alpha level of .01, t(28) = 2.80, p = .027.",
              "The alpha level was Bonferroni-corrected, t(28) = 2.80, p = .027.",
              "The groups differed, t(28) = 2.80, p = .027. Tukey's test was used for the pairs.",
              "Corrected recognition differed, t(28) = 2.80, p = .027.", "As in Holmes et al., t(28) = 2.80, p = .027.",
              "Adjusted for age, they differed, t(28) = 2.80, p = .027.",
              "They differed, t(28) = 2.80, p = .027, not corrected for multiple comparisons.",
              "They differed, t(28) = 2.80, p = .027, without Bonferroni correction."))
    expect_equal(light(s), "red", info = s)
})

test_that("stat_check leaves out tests in a sentence about a permutation test", {
  mo <- module_run(test_paper(c("A PERMANOVA showed a difference, F(2, 45) = 1.90, p = .003.",
                                "In a permutational MANOVA they differed, F(2, 45) = 1.90, p = .003.",
                                "A cluster-based permutation test showed it, t(23) = 2.10, p = .012.",
                                "The stimuli were permuted, t(23) = 2.10, p = .012.")), "stat_check")
  expect_equal(mo$table$text, "The stimuli were permuted, t(23) = 2.10, p = .012.")
})

test_that("stat_check notes that a p-value can be corrected for sphericity", {
  gg <- "We used the Greenhouse-Geisser correction where sphericity was violated."
  mo <- module_run(test_paper(c(gg, "There was an effect, F(2, 60) = 3.40, p = .055.")), "stat_check")
  expect_equal(mo$traffic_light, "red")
  expect_match(mo$table$note, "mentions a correction for sphericity")
  expect_match(paste(mo$report, collapse = " "), "mentions a correction for sphericity")
  # no error when the sentence itself names it, or gives its epsilon
  for (s in c("There was an effect, F(2, 60) = 3.40, p = .055 (G-G corrected).", "There was an effect, F(2, 60) = 3.40, p = .055, \u03b5 = .81.")) {
    mo <- module_run(test_paper(s), "stat_check")
    expect_equal(mo$traffic_light, "green", info = s)
  }
  # the names in other forms
  for (s in c("Huynh-Feldt corrections were used.", "Huyhn-Feldt corrections were used.", "We corrected p (Greenhouse & Geisser, 1959).",
              "The Geisser and Greenhouse (1959) correction was used.", "We corrected for violations of sphericity."))
    expect_match(module_run(test_paper(c(s, "They differed, F(2, 60) = 3.40, p = .055.")), "stat_check")$table$note, "sphericity", info = s)
  # another Greenhouse, and another Huynh
  for (s in c("Greenhouse gas emissions differed, F(2, 60) = 3.40, p = .055.", "As in Huynh et al. (2019), F(2, 60) = 3.40, p = .055.")) {
    mo <- module_run(test_paper(s), "stat_check")
    expect_equal(mo$traffic_light, "red", info = s)
    expect_true(is.na(mo$table$note), info = s)
  }
  # below the plain p, above that of the strongest correction (.075), and an
  # F-test that cannot be corrected
  s <- c("F(2, 60) = 3.40, p = .020.", "F(2, 60) = 3.40, p = .090.", "F(1, 60) = 3.40, p = .090.")
  mo <- module_run(test_paper(c(gg, s)), "stat_check")
  expect_equal(mo$table$error, rep(TRUE, 3))
  expect_true(all(is.na(mo$table$note)))
  expect_no_match(paste(mo$report, collapse = " "), "sphericity")
})

test_that("stat_check shows no recomputed p of 0", {
  mo <- module_run(test_paper(c("It was strong, t(40) = 8.00, p = .000.", "It was not, t(40) = 3.50, p = .5.")), "stat_check")
  report <- paste(mo$report, collapse = " ")
  expect_match(report, "&lt; 0.00001</td>", fixed = TRUE)
  expect_match(report, ">0.00116</td>", fixed = TRUE)
})
