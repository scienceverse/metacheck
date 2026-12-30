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

test_that("stats reads a sentence with an exponent that has a true minus sign", {
  s <- "An effect, F(1,41) = 5.95, p = 0.019, and a difference, t(41) = 2.98, p = 6.46e\u22123, d = 0.46."
  res <- stats(s)
  expect_equal(res$raw, c("F(1,41) = 5.95, p = 0.019", "t(41) = 2.98, p = 6.46e-3"))
  expect_equal(res$reported_p, c(.019, .00646))
})

test_that("stats reads numbers as extract_p_values() does", {
  # "2,13" was read as 213, so a correct p was an error, and tests with
  # "p = 0,042", a raised point or a power of ten were not read
  s <- c("A gain, t(29) = 2,13, p = 0.042.",
         "A gain, t(29) = 2,13, p = 0,042, and a loss, t(89) = \u22122,35, p = 0,021.",
         "A gain, t(29,5) = 2,13, p = 0,042.",
         "A gain, t(40) = 2,134, p = 0,039.",
         "A gain, t(29) = 2\u00b713, p = 0\u00b7042.",
         "A gain, t(40) = 10.62, p = 3.3 \u00d7 10\u221213.",
         "A gain, t(40) = 10.62, p = 3,3e-13.")
  res <- stats(s)
  expect_equal(res$test_value, c(2.13, 2.13, -2.35, 2.13, 2.134, 2.13, 10.62, 10.62))
  expect_equal(res$df2[4], 29.5)
  expect_equal(res$reported_p, c(.042, .042, .021, .042, .039, .042, 3.3e-13, 3.3e-13))
  expect_equal(res$reported_p, extract_p_values(s)$p_value)
  expect_false(any(res$error))
  # the sentence itself stays as written
  expect_equal(res$text[[1]], s[[1]])
  # thousands, two degrees of freedom and lists stay as they are
  same <- c("A gain, t(1,47) = 1.11, p = .273.", "An effect, F(1, 29) = 1,234, p < .001.", "An effect, F(1,29) = 1,234.56, p < .001.",
            "An effect, F(1,29) = 4.10, p = .052.", "The items p = 0,1,2 were left out.")
  expect_equal(.stat_plain_numbers(same), same)
  expect_equal(stats(same)$test_value, c(1234, 1234.56, 4.10))
})

test_that("stats judges a p with an exponent by its own rounding", {
  # statcheck called the first four errors; the last two are
  res <- stats(c("An effect, F(1, 76.74) = 31.84, p = 2.686e-7.", "An effect, t(33) = 10.9, p = 1.9e-12.",
                 "An effect, F(2, 16) = 24.21, p = 1.4e-5.", "An effect, z = 4.26, p = 2.06e-5.",
                 "An effect, F(3, 25) = 32.12, p = 1.8e-13.", "An effect, t(40) = 2.50, p = 2.0e-13."))
  expect_equal(res$error, c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
})
