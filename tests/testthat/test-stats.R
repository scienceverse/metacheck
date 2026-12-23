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
  # the end of a partial eta squared is not a second p-value
  s <- c("F(1, 48) = 5.68, p = .021, \u03b72 p = .11.", "F(1, 48) = 5.68, p = .021, \u03b7\u00b2p = .11.",
         "F(1, 48) = 5.68, p = .021, \u03b7p2 = .11.")
  expect_equal(stats(s)$apa_factor, c(1, 1, 1))
  # a real second p-value still counts
  expect_equal(stats("F(1, 48) = 5.68, p = .021, and later p = .11.")$apa_factor, 0.5)
})
