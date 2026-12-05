test_that("accuracy", {
  exp <- rep(c(T, F), 50)
  obs <- exp
  obs[1:20] <- !obs[1:20]
  a <- accuracy(exp, obs)
  expect_equal(a$hits, 40)
  expect_equal(a$misses, 10)
  expect_equal(a$false_alarms, 10)
  expect_equal(a$correct_rejections, 40)
  expect_equal(a$accuracy, 0.8)
  expect_equal(a$sensitivity, 0.8)
  expect_equal(a$specificity, 0.8)
  expect_equal(round(a$d_prime, 2), 1.68)
  expect_equal(a$beta, 1)
})

test_that("accuracy: sensitivity and specificity are proportions of the counts (C-3)", {
  # specificity was the false-alarm rate, and sensitivity the value adjusted
  # for d-prime (0.5 instead of 1 when there is one hit and no miss)
  exp <- c(TRUE, FALSE, FALSE, FALSE, FALSE)
  obs <- c(TRUE, TRUE, FALSE, FALSE, FALSE)
  a <- accuracy(exp, obs)
  expect_equal(a$hits, 1)
  expect_equal(a$misses, 0)
  expect_equal(a$false_alarms, 1)
  expect_equal(a$correct_rejections, 3)
  expect_equal(a$sensitivity, 1)
  expect_equal(a$specificity, 0.75)
  # d-prime still uses the adjusted hit rate
  expect_equal(a$d_prime, stats::qnorm(0.5) - stats::qnorm(0.25))
})

test_that("validate", {
  expect_true(is.function(metacheck::validate))
  expect_no_error(helplist <- help(validate, metacheck))

  expect_error(validate())

  # set up example
  text <- c("p < .05", "p = 0.034", "p > .10")
  imprecise <- c(T, F, T)
  p_comp <- c("<", "=", ">")

  # no ground truth
  gt <- text
  module <- "stat_p_exact"
  v <- validate(gt, module)
  expect_equal(v$imprecise, imprecise)
  expect_equal(v$p_comp, p_comp)

  # has ground truth
  gt <- data.frame(
    paper_id = as.character(1:3),
    text = text,
    p_comp = p_comp
  )
  module <- "stat_p_exact"
  v <- validate(gt, module)
  expect_equal(v$imprecise, imprecise)
  exp <- c("p_comp.gt", "p_comp.mod", "p_comp.valid")
  expect_in(exp, names(v))
  expect_equal(v$p_comp.valid, c(T, T, T))
})

test_that("validate makes one test paper per paper_id, not per row (C-8)", {
  # two rows with the same id gave the paper twice: 5 result rows for 3
  # texts, and a warning that a paper was renamed
  gt <- data.frame(
    paper_id = c("a", "a", "b"),
    text = c("p < .05", "p = 0.034", "p > .10")
  )
  expect_no_warning(v <- validate(gt, "stat_p_exact"))
  expect_equal(v$paper_id, c("a", "a", "b"))
  expect_equal(v$p_comp, c("<", "=", ">"))
})
