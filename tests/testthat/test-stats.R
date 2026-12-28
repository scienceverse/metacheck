test_that("stats", {
  expect_true(is.function(metacheck::stats))
  expect_no_error(helplist <- help(stats, metacheck))

  expect_error(stats(bad_arg))
})

test_that("defaults", {
  # search a paper object
  paper <- test_paper("Test (M=4.5, t(97.2) = -1.96, p = 0.152).")
  stat_table <- stats(paper)
  expect_true(is.data.frame(stat_table))
  expect_equal(nrow(stat_table), 1)
  expect_equal(stat_table$test_type, "t")
  expect_equal(stat_table$df2, 97.2)
  expect_equal(stat_table$test_comp, "=")
  expect_equal(stat_table$test_value, -1.96)
  expect_equal(stat_table$p_comp, "=")
  expect_equal(stat_table$reported_p, 0.152)
  expect_equal(stat_table$error, TRUE)

  # no matches
  paper <- test_paper("No stats here")
  stat_table <- stats(paper)
  expect_equal(stat_table, data.frame())
})

test_that("statcheck options", {
  test_text <- data.frame(
    text = c("t(20) = 4.23, p = .002",
             "t(20) = 4.23, p = 0.0004",
             "(z = 1.4, p < .05)",
             "z = 1.4, p < .05", # doesn't parse as Z; wierd!
             "H = 2.2, p = .000")
  )

  z_table <- stats(test_text, stat = "Z")
  expect_equal(nrow(z_table), 1)

  t_table <- stats(test_text, stat = "t")
  expect_equal(nrow(t_table), 2)
  expect_equal(t_table$error, c(T, F))

  all_table <- stats(test_text, AllPValues = TRUE)
  expect_equal(nrow(all_table), nrow(test_text))
})

test_that("stats asks statcheck only about sentences that can hold a test", {
  text <- c("The sample had 40 people, 20 of them men.",
            "It was 3.5, and p < .05 for none.",
            "It was significant, t(28) = 2.20, p = .036.",
            "It was not, F(1, 30) = 1.20, ns.",
            "Nor was r(50) = .10,p > .05.",
            "And \u03c72(1, N = 90) = 3.20, n.s. (see Table 2)")
  # with every p-value asked for, no sentence is left out
  expect_equal(nrow(stats(text, AllPValues = TRUE)), 5)

  asked <- character(0)
  statcheck <- statcheck::statcheck
  local_mocked_bindings(statcheck = function(texts, ...) {
    asked <<- c(asked, texts)
    statcheck(texts, ...)
  }, .package = "statcheck")

  obs <- stats(text)
  expect_equal(asked, text[3:6])
  expect_equal(obs$raw, c("t(28) = 2.20, p = .036", "F(1, 30) = 1.20, ns.", "r(50) = .10,p > .05",
                          "\u03c72(1, N = 90) = 3.20, n.s."))
})

test_that("stats leaves out no sentence when AllPValues is not FALSE", {
  # statcheck asks only whether AllPValues equals FALSE, so 1 means TRUE to it
  text <- c("t(28) = 2.20, p = .036", "It was 3.5 and p < .05 for 12.", "There was no effect (p > .05).")
  all_p <- stats(text, AllPValues = TRUE)
  expect_equal(nrow(all_p), 3)
  expect_equal(stats(text, AllPValues = 1), all_p)
  expect_equal(stats(text, AllPValues = "TRUE"), all_p)
  expect_equal(nrow(stats(text, AllPValues = FALSE)), 1)
  expect_equal(nrow(stats(text, AllPValues = 0)), 1)
})

test_that("statcheck's pattern still ends with the place that stats() looks for", {
  # stats() leaves out sentences by a copy of the end of this pattern. When a
  # new version of statcheck finds more, the copy has to follow
  expect_match(utils::getFromNamespace("RGX_NHST", "statcheck"),
               "\\d+\\s?,\\s?(([^a-z]n\\.?s\\.?)|(p\\s?[<>=]\\s?\\d?\\.\\d+e?-?\\d*))", fixed = TRUE)
})

test_that("error", {
  skip_no_psychsci()
  # errored out at 154
  # Error in missing value where TRUE/FALSE needed
  paper <- psychsci[100]
  expect_no_error( stats <- stats(paper) )
})


test_that("stats keeps a sentence's results after a statcheck warning, and checks its arguments (U4)", {
  # one unparseable p-value dropped every valid result of the sentence, an
  # unknown argument gave an empty table, and a string stopped
  s <- "It was significant, t(28) = 2.20, p = .036, and the trend was not, p = .05-.10."
  expect_equal(stats(test_paper(s))$raw, "t(28) = 2.20, p = .036")
  expect_equal(nrow(stats(s)), 1)
  expect_error(stats(test_paper(s), alfa = .01), "named statcheck() arguments", fixed = TRUE)
})

test_that("stats reads a capital P, subscripted or later degrees of freedom, and past the mean square error", {
  s <- c("It differed, t(28) = 2.80, P = .009.", "It differed, F(1, 28) = 7.80, MSE = 1,250.3, p = .009.",
         "It differed, F1,97 = 7.80, p = .006.", "It differed, F(1, 97) = 7.80; P = .006.",
         "It differed, t60.2 = 2.80, p = .007.", "It differed (F = 11.12, d.f. = 1/87, p = 0.001).",
         "It differed, F2,97 = 7.80, MSE = 0.02, p = .001.")
  st <- stats(s)
  expect_equal(st$text, s)
  expect_equal(st$df1, c(NA, 1, 1, 1, NA, 1, 2))
  expect_equal(st$df2, c(28, 28, 97, 97, 60.2, 87, 97))
  expect_equal(st$error, rep(FALSE, 7))
  # a comma before one or two digits is a decimal one
  expect_equal(stats("It differed, t(89) = 2,35, p = .021.")$test_value, 2.35)
  expect_equal(stats("It differed, F(1, 89) = 2,350, p < .001.")$test_value, 2350)
  # the end of a word is no t, but that of "t-test" is
  expect_equal(nrow(stats(c("They differed, chi-square test(4) = 10.2; P = 0.037.", "It was at (5) = 0.40, p = .02."))), 0)
  for (s in c("They differed, t-test(28) = 2.80, p = .009.", "They differed, T\u2011Test(28) = 2.80, p = .009."))
    expect_equal(stats(s)$df2, 28, info = s)
  # the number of one of several tests, a time point and an alpha level are no
  # degrees of freedom, nor is a P in a word; the p of a pseudo-F comes from
  # permutations
  s <- c("They differed (pseudo-F1,28 = 11.48, P < .001).", "They differed (t1 = 2.5, p = .01; t2 = 3.1, p = .004; t3 = 2.0, p = .05).",
         "At t2 = 30, it was over.", "It rose at t2 = 30, p < .05.", "It was above t0.05 = 2.10, p < .05.", "The SNP = 3, and F1 = 2.5.")
  expect_equal(nrow(stats(s)), 0)
})

test_that("stats checks a p-value in scientific notation with all its digits", {
  s <- c("It differed, t(100) = 4.60, p = 1.23e-05.", "It differed, F(1, 58) = 31.20, p = 6.5E\u221207.",
         "It differed, t(100) = 4.60, p < 1e-04.", "It differed, t(100) = 4.60, p = 9.9e-04.")
  st <- stats(s)
  expect_equal(st$reported_p, c(1.23e-05, 6.5e-07, 1e-04, 9.9e-04))
  expect_equal(st$error, c(FALSE, FALSE, FALSE, TRUE))
  # and shows it as printed, with a plain minus
  expect_equal(st$raw, c("t(100) = 4.60, p = 1.23e-05", "F(1, 58) = 31.20, p = 6.5E-07",
                         "t(100) = 4.60, p < 1e-04", "t(100) = 4.60, p = 9.9e-04"))
})

test_that("stats reads a chi-squared printed with the sign \u00b2, and a p after the 2 of eta squared", {
  # statcheck knows the 2 only as a plain "2": the test was not found
  s <- c("It differed, \u03c7\u00b2(1) = 3.20, p = .07.", "It differed, \u03c7 \u00b2(1, N = 90) = 3.20, p = .07.",
         "It differed, X\u00b2(1) = 3.20, p = .07.", "It differed, \u03c72(1) = 3.20, p = .07.")
  st <- stats(s)
  expect_equal(st$test_type, rep("Chi2", 4))
  expect_equal(st$computed_p, rep(stats::pchisq(3.2, 1, lower.tail = FALSE), 4))
  # the test is shown as the paper prints it
  expect_equal(st$raw, c("\u03c7\u00b2(1) = 3.20, p = .07", "\u03c7 \u00b2(1, N = 90) = 3.20, p = .07",
                         "X\u00b2(1) = 3.20, p = .07", "\u03c72(1) = 3.20, p = .07"))
  expect_equal(st$text, s)
  for (chi in c("\u03c7", "\u03a7", "X", "x", "\uab53", "\U0001D712", "\U0001D6D8", "\U0001D74C")) {
    st <- stats(sprintf("It differed, %s\u00b2(1) = 3.20, p = .07.", chi))
    expect_equal(st$raw, sprintf("%s\u00b2(1) = 3.20, p = .07", chi), info = chi)
  }
  # the letter as a word, as in "chi2(1)"
  s <- c("It differed, Chi\u00b2(1) = 3.20, p = .07.", "It differed, chi\u00b2(1, N = 90) = 3.20, p = .07.")
  expect_equal(stats(s)$test_type, c("Chi2", "Chi2"))
  # the end of another word is no chi
  expect_equal(nrow(stats("The model had index\u00b2(1) = 4.00, p = .25.")), 0)
  # the end of a partial eta squared is not a second p-value
  s <- c("F(1, 48) = 5.68, p = .021, \u03b72 p = .11.", "F(1, 48) = 5.68, p = .021, \u03b7\u00b2p = .11.",
         "F(1, 48) = 5.68, p = .021, \u03b7p2 = .11.")
  expect_equal(stats(s)$apa_factor, c(1, 1, 1))
  # nor that of omega and epsilon squared, of the mathematical letters, and of
  # the letters that look like eta
  for (eta in c("\u03c9", "\U0001D702", "\U0001D714", "\u019e", "\u0220", "\u0273"))
    expect_equal(stats(sprintf("F(1, 48) = 5.68, p = .021, %s2 p = .11.", eta))$apa_factor, 1, info = eta)
  for (eps in c("\u03b52p", "\u03b5\u00b2p", "\u03b5\u00b2 p"))
    expect_equal(stats(sprintf("F(1, 48) = 5.68, p = .021, %s = .11.", eps))$apa_factor, 1, info = eps)
  # an allele of APOE and its p-value
  expect_equal(stats("F(1, 48) = 5.68, p = .021, and for APOE \u03b52 p = .043.", AllPValues = TRUE)$reported_p, c(.021, .043))
  # a real second p-value still counts
  expect_equal(stats("F(1, 48) = 5.68, p = .021, and later p = .11.")$apa_factor, 0.5)
})

test_that("stats reads a sentence with an exponent that has a true minus sign", {
  s <- "An effect, F(1,41) = 5.95, p = 0.019, and a difference, t(41) = 2.98, p = 6.46e\u22123, d = 0.46."
  res <- stats(s)
  expect_equal(res$raw, c("F(1,41) = 5.95, p = 0.019", "t(41) = 2.98, p = 6.46e-3"))
  expect_equal(res$reported_p, c(.019, .00646))
})

test_that("stats keeps a separated t sign and raised decimals / scientific p-values at printed precision", {
  parts <- c("t(35)=− 4.36, p = 1.09e-4", "t(20) = - 2.00, p = .059", "t(20) = −2.00, p = .059")
  tab <- stats(paste(parts, collapse = "; "))
  expect_identical(tab$raw, parts)
  expect_equal(tab$test_value, c(-4.36, -2, -2))
  expect_equal(tab$error, c(FALSE, FALSE, FALSE))

  sci <- c("t(35) = 4.36, p = 1.09e-4", "t(35) = 4.36, p = 1.09 \u00d7 10\u22124",
           "t(35) = 4.36, p = 1.32e-5", "t(35) = 4\u22c536, p < 0\u22c5001")
  sentence <- paste(sci, collapse = "; ")
  tab2 <- stats(sentence, OneTailedTxt = TRUE)
  expect_equal(tab2$raw, sci)
  expect_equal(tab2$reported_p, c(1.09e-4, 1.09e-4, 1.32e-5, .001))
  expect_equal(tab2$error, c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(.statcheck_text("p = 1.20e\u22124"), "p = 0.000120")
  expect_identical(.statcheck_text("p = 2e\u2212999"), "p = 2e-999")
})

test_that("stats parses Unicode \u2264 and \u2265 comparators cleanly", {
  s <- c(
    "Follow-up confirmed t(42) = \u22122.35, p \u2264 .05.",
    "Inconsistent lower bound t(42) = \u22122.35, p \u2264 .01.",
    "Decision error t(42) = \u22121.50, p \u2264 .05.",
    "Consistent upper bound t(42) = 1.00, p \u2265 .05.",
    "Inconsistent upper bound t(42) = 3.00, p \u2265 .05."
  )
  st <- stats(s)
  expect_equal(nrow(st), 5)
  expect_equal(st$test_type, rep("t", 5))
  expect_equal(st$df2, rep(42, 5))
  expect_equal(st$test_value, c(-2.35, -2.35, -1.5, 1.0, 3.0))
  expect_equal(st$p_comp, c("<", "<", "<", ">", ">"))
  expect_equal(st$reported_p, c(0.05, 0.01, 0.05, 0.05, 0.05))
  expect_equal(st$error, c(FALSE, TRUE, TRUE, FALSE, TRUE))
  expect_equal(st$decision_error, c(FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(
    st$raw,
    c(
      "t(42) = \u22122.35, p \u2264 .05",
      "t(42) = \u22122.35, p \u2264 .01",
      "t(42) = \u22121.50, p \u2264 .05",
      "t(42) = 1.00, p \u2265 .05",
      "t(42) = 3.00, p \u2265 .05"
    )
  )
  sc <- module_run(test_paper(s[1]), "stat_check")
  expect_equal(sc$traffic_light, "green")
  expect_equal(nrow(sc$table), 1)
  expect_equal(sc$table$raw, "t(42) = \u22122.35, p \u2264 .05")
})
