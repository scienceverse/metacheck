test_that("extract_urls", {
  expect_true(is.function(metacheck::extract_urls))
  expect_no_error(helplist <- help(extract_urls, metacheck))

  expect_error(extract_urls(bad_arg))

  # valid urls
  valid_urls <- c(
    "https://osf.io/48ncu",
    "http://researchbox.org/4377",
    "osf.io/48ncu",
    "http://researchbox.org/4377?PASWORD=10&hi"
  )

  paper <- test_paper(valid_urls)
  urls <- extract_urls(paper)
  expect_equal(urls$text, valid_urls)

  # invalid URLs
  invalid_urls <- c(
    "http is a way to get osf .io",
    "It is done. And now...",
    "."
    # TODO: needs work
    # "3.full text is available"
  )

  paper <- test_paper(invalid_urls)
  urls <- extract_urls(paper)
  expect_equal(nrow(urls), 0)

  # paperlist
  skip_no_psychsci()
  paper <- psychsci[1:10]
  urls <- extract_urls(paper)
  expect_in(urls$paper_id, names(paper))
})

test_that("extract_urls skips e-mail addresses and 'et al.' glued to a word (U158, U206)", {
  # both halves of an address were listed, and "et al.Inhibitory" gave the
  # URL "al.Inhibitory"
  paper <- test_paper(c("Catarino et al.Inhibitory Control was studied.",
                        "Contact k.aristovich@ucl.ac.uk for data.",
                        "Mail john@site.com, or visit site.com or twitter.com/@user."))
  expect_equal(extract_urls(paper)$text, c("site.com", "twitter.com/@user"))
})

test_that("extract_urls reads DOIs without an address, brackets in an address and printed hyphens", {
  paper <- test_paper(c("Data: DOI: 10.5281/zenodo.123, code doi:10.17605/OSF.IO/AB12C.",
                        "See 10.1016/S0140-6736(20)30183-5 (https://osf.io/48ncu), or https://en.wikipedia.org/wiki/Bias_(statistics).",
                        "It is at https://aspredicted.org/i9vw6.pdf).foot_2 and https://www.max\u2010planck.org/a."))
  expect_equal(extract_urls(paper)$text, c(
    "10.5281/zenodo.123", "doi:10.17605/OSF.IO/AB12C", "10.1016/S0140-6736(20)30183-5",
    "https://osf.io/48ncu", "https://en.wikipedia.org/wiki/Bias_(statistics)",
    "https://aspredicted.org/i9vw6.pdf", "https://www.max\u2010planck.org/a"))
  # a bracket in a bracket, and one that is never closed
  paper <- test_paper(c("(https://a.org/x_(b_(c))_d)", "https://osf.io/abcde(Supplement"))
  expect_equal(extract_urls(paper)$text, c("https://a.org/x_(b_(c))_d", "https://osf.io/abcde"))

  # a DOI without the number of its record leads nowhere
  text <- c("doi:10.5061/dryad. 7r7812c and 10.7910/DVN/ IVQ2ZK (DOI 10.6084/m9.figshare.)",
            "10.5061/dryad.835s6, 10.6084/m9.figshare.5226166")
  expect_equal(grep("10\\.", extract_urls(text), value = TRUE),
               c("10.5061/dryad.835s6", "10.6084/m9.figshare.5226166"))

  # the paper's own DOI, in a page footer or under a figure, is no link in it;
  # written as an address it stays, and so does a DOI that only begins alike
  paper <- test_paper(c("Journal of Cognition DOI: 10.5334/joc.50", "doi:10.5334/JOC.50.g001",
                        "https://doi.org/10.5334/joc.50", "See doi:10.5334/joc.501."))
  own_kept <- c("https://doi.org/10.5334/joc.50", "doi:10.5334/joc.501")
  for (doi in c("https://doi.org/10.5334/joc.50", "doi:10.5334/JOC.50", "10.5334/joc.50")) {
    paper$info$doi <- doi
    expect_equal(extract_urls(paper)$text, own_kept)
  }
  # (a space after a full stop in it cuts it; another record's number may begin it)
  cut <- test_paper(c("DOI: 10.5334/joc. 50", "See 10.5334/joc.5."))
  cut$info$doi <- "10.5334/joc.50"
  expect_equal(extract_urls(cut)$text, "10.5334/joc.5")
  other <- test_paper("doi:10.5334/joc.50")
  expect_equal(extract_urls(paperlist(paper, other))$text, c(own_kept, "doi:10.5334/joc.50"))
  # text without a paper has no DOI of its own
  expect_equal(extract_urls("doi:10.5334/joc.50"), "doi:10.5334/joc.50")
})


test_that("extract_p_values", {
  expect_true(is.function(metacheck::extract_p_values))
  expect_no_error(helplist <- help(extract_p_values, metacheck))

  expect_error(extract_p_values(bad_arg))

  paper <- test_paper(c(
    "t = 2.23, p = 0.005.",
    "(p = 0.152)",
    "peta = 2.3; p > .05, ppp = 2",
    "2 = p",
    "MAP = .5, P = .04"
  ))
  p <- extract_p_values(paper)
  expect_equal(nrow(p), 4)
  expect_equal(p$text, c("p = 0.005", "p = 0.152", "p > .05", "P = .04"))
  expect_equal(p$p_value, c(0.005, 0.152, 0.050, 0.04))
  expect_equal(p$p_comp, c("=", "=", ">", "="))

  # iteration: text modules need no special adaptation
  skip_no_psychsci()
  paper <- psychsci
  p <- extract_p_values(paper)


  # specific values
  expected <- c(
    "p=.05",
    "p\n=\n.05",
    "p = .05",
    "p < .05",
    "p > .05",
    "p <= .05",
    "p >= .05",
    "p == .05",
    "p << .05",
    "p >> .05",
    "p ≤ .05",
    "p ≥ .05",
    "p ≪ .05",
    "p ≫ .05",
    "p ≠ .05",
    "p-value = .05",
    "pvalue = .05",
    "p = 0.05",
    "p = 0.05",
    "p = 0.5e-1",
    "p = n.s.",
    "p = ns",
    "p = 5.0x10^-2",
    "p = 5.0 x 10^-2",
    "p = 5.0 x 10 ^ -2",
    "p = 5.0 * 10 ^ -2",
    "p = 5.0e-2",
    "p = 5.0 e-2",
    "p = 5.0 e -2"
  )
  not <- c(
    "up = 0.05",
    "p = stuff",
    "p = -0.05",
    "p less than 0.05",
    "p = 12.05"
  )

  paper <- data.frame(
    id = 1,
    text = c(expected, not),
    expected = rep(c(T, F), c(length(expected), length(not)))
  )
  p <- extract_p_values(paper)
  expect_true(!"" %in% p$p_comp)
  expect_equal(p$p_value[1:20], rep(0.05, 20))
  expect_equal(p$p_value[21:22], rep(NA_real_, 2))
  expect_equal(p$p_value[23:29], rep(0.05, 7))
})


test_that("extract_p_values reads ps, p's, x 10 and the Unicode minus (U204, U205)", {
  # "ps < .05" gave no row, and "p = 1.8 x 10 -6" was read as 1.8
  txt <- c("All ps < .05.", "Both p's > .10.", "Both p\u2019s > .10.",
           "The p-values < .001.", "p = 1.8 \u00d7 10 -6", "p = 6.1 \u00d7 10\u22125",
           "p=2.14e\u2212213", "p = 5.0 x 10^-2")
  pv <- extract_p_values(txt)
  expect_equal(pv$p_value, c(.05, .10, .10, .001, 1.8e-6, 6.1e-5, 2.14e-213, .05))
})

test_that("extract_p_values reads a p with the sides of its test (#695)", {
  txt <- c("the effect was significant, p one-sided = .014.", "t(20) = 2.1, p (two-tailed) = .048",
           "t(20) = 2.1, p (one-sided) = .024", "t(20) = 2.1, p one-tailed < .05", "t(20) = 2.1, p 2-tailed = .03")
  pv <- extract_p_values(txt)
  expect_equal(pv$text_id, seq_along(txt))
  expect_equal(pv$p_value, c(0.014, 0.048, 0.024, 0.05, 0.03))
  # the statistics reader takes "p one-sided" as the p, not "one-sided" as a statistic
  eq <- extract_eq(data.frame(text = txt[1], text_id = 1))
  expect_equal(eq$lhs, "p one-sided")
})

test_that("extract_p_values reads numbers without a decimal point (#642)", {
  # scientific notation with a whole first number, a capital E, 10 to a
  # power with nothing before it, and GROBID's A-accent signs for the
  # multiplication and minus signs
  txt <- c("p < 1e-10", "p < 1 \u00d7 10 -6", "P < 1x10 -29", "p<1e -4",
           "p = 2.4E-08", "p < 1E-5", "p < 10 -15", "p-value<10 -13",
           "p<1\u00c210 \u00c04", "p = 4.1\u00c210 \u00c05", "p = 1 \u00c3 10 -6")
  pv <- extract_p_values(txt)
  expect_equal(pv$text_id, seq_along(txt))
  expect_equal(pv$p_value, c(1e-10, 1e-6, 1e-29, 1e-4, 2.4e-8, 1e-5, 1e-15,
                             1e-13, 1e-4, 4.1e-5, 1e-6))

  # a whole 0 or 1 after "=", in a sentence that reports a test
  txt <- c("No effect of condition (t(20) = 0.1, p = 1).",
           "No difference between groups (Fisher's exact test, P = 1).",
           "The groups did not differ, p = 1.",
           "Both differed, chi2(1) = 40, p = 0; see Table 2.",
           "All were significant (permutation test, p \u2248 0).",
           "Interactions with time were also not significant for sCort (p = 1).")
  pv <- extract_p_values(txt)
  expect_equal(pv$text_id, seq_along(txt))
  expect_equal(pv$p_value, c(1, 1, 1, 0, 0, 1))

  # not p-values: a probability or parameter in a sentence without a test,
  # a bound, a fraction, a unit, the digits of "p < 0.05" lost after "0.",
  # a decimal comma, a value above 1, an exponent that cannot be read
  txt <- c("The option was chosen with p = 1, as before.",
           "Constraining the parameter to zero (p = 0) gave the model.",
           "for all 0 < p < 1 the map converges, t = 2",
           "with p = 1/6 in a single die roll, tested",
           "pressure P = 1 bar in the test",
           "Bolded values are significant at the p < 0.",
           "the groups differed, p = 12.05",
           "the groups differed, p = 10",
           # a statistic of 0 is not the test of a p of 0
           "the best model had ARIMA values p = 0, d = 0, q = 2.")
  expect_equal(nrow(extract_p_values(txt)), 0)
  # but it is the test of a p of 1
  expect_equal(extract_p_values("No difference, z = 0, p = 1.")$p_value, 1)

  # a paper object
  paper <- test_paper(c("We found no difference, t(10) = 0.2, p = 1.",
                        "The model used p = 1."))
  expect_equal(extract_p_values(paper)$text, "p = 1")
})

test_that("extract_p_values reads an en dash or superscript exponent, a decimal comma and ', 95% CI' (#647)", {
  en <- "\u2013"
  txt <- c(paste0("the effect was clear, p = 1.5e", en, "5"),      # SAGE's XML writes the minus as an en dash
           paste0("the effect was clear, p = 2.64 \u00d7 10", en, "14"),
           paste0("the effect was clear, p < 10", en, "4"),
           "the effect was clear, p = 3e\u201415",                  # an em dash
           "the effect was clear, P = 2.05 \u00d7 10\u207b\u00b9\u2075\u00b9",  # superscript minus and digits
           "the effect was clear, P = 2.05 \u00d7 10 -\u00b9\u2075\u00b9",
           "the groups differed (p < 1 \u00d7 10\u207b\u00b9\u2070)",
           "the groups differed, p = 0,037",                        # a decimal comma
           "the groups differed, p<0,001",
           "t(20) = 1.2, p = 1, 95% CI = [0.2, 0.5]",              # a whole 1 or 0 before a percentage
           "t(20) = 9.1, P = 0, 95% CI [1.2, 2.0]",
           paste0("aged 10", en, "15 years, the groups differed, p = .03"))
  p <- extract_p_values(txt)
  expect_equal(p$p_value, c(1.5e-5, 2.64e-14, 1e-4, 3e-15, 2.05e-151, 2.05e-151, 1e-10, 0.037, 0.001, 1, 0, 0.03))
  expect_equal(p$text[1], paste0("p = 1.5e", en, "5"))
  # a thousands separator, a list of orders, a second glued comma: no p-value
  no <- c("we ran p = 1,000 permutations", "p = 0,1,2 were the orders", "the groups differed, p = 0,05,3",
          "the model used p = 1, 2 and 3")
  expect_equal(nrow(extract_p_values(no)), 0)
  # a statistic in absolute-value bars counts as a reported test
  expect_true(.reports_test("|t(68)| < 2, pFDR > .2"))
  expect_false(.reports_test("the orders were p = 1, 2 and 3"))
  # extract_eq(): the exponent belongs to a p-value; a range stays a number
  eq <- extract_eq(c(paste0("N = 10", en, "15 years"), paste0("p = 3e", en, "15"), paste0("p < 10", en, "4")))
  expect_equal(eq$rhs, c("10", paste0("3e", en, "15"), paste0("10", en, "4")))
  expect_equal(.sci_text(eq$rhs[2:3], ten_power = TRUE), c("3e-15", "1e-4"))
  # a paper with such p-values has no impossible p-value (two papers of
  # Psychological Science were red for this)
  paper <- test_paper(c(paste0("The effect was clear, t(40) = 7.1, p = 4.79e", en, "8."),
                        paste0("Also t(40) = 8.1, p = 2.64 \u00d7 10", en, "14.")))
  res <- module_run(paper, "stat_p_exact")
  expect_equal(res$traffic_light, "green")
})

test_that("extract_p_values reads p with a correction or p-value name (#642)", {
  txt <- c("pFWE = .006", "p adj = .034", "p Bonferroni < .05", "P MCMC = 0.27",
           "p interaction = 0.003", "p_FDR < .001", "p-corrected = .01",
           "Ptrend < .001", "adjusted p = .02",
           # a test name (#21)
           "pMantel < .01", "p ANOVA < 10 -10", "p Wilcoxon = .021", "P MWU = 2.2 x 10 -9",
           "PBinomial = 0.97", "Pchi2 = 0.56")
  pv <- extract_p_values(txt)
  expect_equal(pv$text_id, seq_along(txt))
  expect_equal(pv$p_value, c(.006, .034, .05, .27, .003, .001, .01, .001, .02,
                             .01, 1e-10, .021, 2.2e-9, .97, .56))
  # the name after the p, NA for a plain p
  expect_equal(pv$p_name, c("FWE", "adj", "Bonferroni", "MCMC", "interaction", "FDR",
                            "corrected", "trend", NA, "Mantel", "ANOVA", "Wilcoxon",
                            "MWU", "Binomial", "chi2"))
  # another word after p is not a correction name
  expect_equal(nrow(extract_p_values(c("PSA (ng/ml) = 0.5", "pH = 0.5", "pre = .5"))), 0)
})

test_that("partial eta squared written with its subscript after it is not a p-value (#336)", {
  txt <- c("F(2, 63) = 590, p < .001, ƞ²p = .95",
           "an effect (η² p = .06) as",
           "t = 2, η² P = 0.029, p = .04",
           "η 2 p = .10 and p < .001",
           "η² = .05, p = .03")
  pv <- extract_p_values(txt)
  expect_equal(pv$text_id, c(1L, 3L, 4L, 5L))
  expect_equal(pv$p_value, c(.001, .04, .001, .03))

  # the Latin letter that looks like eta is read as eta (#748)
  eq <- extract_eq(txt)
  expect_equal(eq$lhs, c("F", "p", "η²p", "η² p", "t", "η² P", "p",
                         "η 2 p", "p", "η²", "p"))
})

test_that("extract_eq reads p-values as extract_p_values does (#642)", {
  x <- c("t(20) = 3.1, p < 10 -15.", "t(20) = 3.1, p<2.2\u00c210 \u00c016.",
         "t(20) = 3.1, p adj = .034.", "t(20) = 3.1, N = 10 -15 years.",
         "t(20) = 3.1, M = 10-15.")
  eq <- extract_eq(x)
  eq <- eq[eq$lhs != "t", ]
  expect_equal(eq$lhs, c("p", "p", "p adj", "N", "M"))
  # 10 to a power only for a p-value; a range stays as it was
  expect_equal(eq$rhs, c("10 -15", "2.2\u00c210 \u00c016", ".034", "10", "10-15"))
})

test_that("extract_eq is not emptied by a bracket full of numbers (#645)", {
  # this sentence made the search stop at its step limit, and extract_eq()
  # returned no rows at all, also for the sentence before it
  txt <- c("We found t(20) = 2.1, p = .04.",
           "Amino acid distances were binned as shown on the figure (n = 308, 1,168, 564, 654, 1,492).")
  expect_no_warning(eq <- extract_eq(txt))
  expect_equal(eq$lhs, c("t", "p", "n"))
  expect_equal(eq$rhs, c("2.1", ".04", "308"))
  # degrees of freedom with N, in either order, are read as before
  eq <- extract_eq("chi2(1, N = 200) = 4.2, F(2, 57) = 3.1, t (n = 30, 28) = 2.0.")
  expect_equal(eq$df, c("(1, N = 200)", "(2, 57)", "(n = 30, 28)"))
})

test_that("extract_eq reads the Unicode minus, and 'and z' is z (U205, U218)", {
  eq <- extract_eq("t(28) = \u22122.15, r(98) = \u2212.32, r = \u2212 0.12, and z = 3.1.")
  expect_equal(eq$lhs, c("t", "r", "r", "z"))
  expect_equal(eq$rhs, c("-2.15", "-.32", "-0.12", "3.1"))
})

test_that("extract_eq reads a leading en dash as a minus", {
  # the Journal of Cognition prints its negative numbers so, and bibr keeps the sign
  eq <- extract_eq("They differed, t(92) = \u20135.33, p < .001, d = \u2013 0.40, r(614) = \u2013.07.")
  expect_equal(eq$lhs, c("t", "p", "d", "r"))
  expect_equal(eq$rhs, c("-5.33", ".001", "-0.40", "-.07"))
  # the en dash of a range is none
  expect_equal(extract_eq("with k = 4\u20136 trials")$rhs, "4")
})

test_that("extract_eq", {
  expect_true(is.function(metacheck::extract_eq))
  expect_no_error(helplist <- help(extract_eq, metacheck))

  expect_error(extract_eq(bad_arg))

  paper <- test_paper(c(
    "t(10) = 2.23, p = 0.005.",
    "(F(1, 23) = 9.23, p = .023)",
    "peta = 2.3; p > .05, 95% CI = [2, 4]",
    "p-value >= 0.2",
    "2 = p"
  ))
  eq <- extract_eq(paper)

  exp <- dplyr::tribble(
    ~text_id, ~grp_id, ~lhs,         ~df,   ~comp, ~rhs,
    1,        1,       "t",      "(10)",     "=",   "2.23",
    1,        1,       "p",          NA,     "=",   "0.005",
    2,        2,       "F",   "(1, 23)",     "=",   "9.23",
    2,        2,       "p",          NA,     "=",   ".023",
    3,        3,       "peta",       NA,     "=",   "2.3",
    3,        3,       "p",          NA,     ">",   ".05",
    3,        3,       "95% CI",     NA,     "=",   "[2, 4]",
    4,        4,       "p-value",    NA,     ">=",  "0.2"
  )
  exp$paper_id <- paper$paper_id

  expect_equal(eq, exp)
})

test_that("extract_eq complex", {
  paper <- test_paper("A Mantel-Cox log rank test indicated that the difference between conditions was significant, Mantel-Cox χ2 (1, N = 60) = 6.99, p = .008, with children waiting less in the unaware condition (M = 307.10 s, nonparametric bootstrapped 95% CI = [207.69, 406.51]) than in the unaware/additional rewards condition (M = 529.73 s, nonparametric bootstrapped 95% CI = [408.56, 650.91]).")
  eq <- extract_eq(paper)

  expect_equal(eq$lhs[[1]], "χ2")
  expect_equal(eq$df[[1]], "(1, N = 60)")

  # no stats
  paper <- test_paper("No stats.")
  eq <- extract_eq(paper)
  expect_equal(nrow(eq), 0)
  expect_setequal(names(eq), c("text_id", "grp_id", "lhs", "df", "comp", "rhs", "paper_id"))

  # no df
  paper <- test_paper("Stats are t = 2.4.")
  eq <- extract_eq(paper)
  expect_equal(eq$df, NA_character_)

  # possessive stats
  paper <- test_paper(c(
    "What if Cohen's d > 1.0?",
    "(..., Hedges's g = 0.32, ...)"
  ))
  eq <- extract_eq(paper)
  expect_equal(eq$lhs, c("Cohen's d", "Hedges's g"))

  # GROBID collapses a subscript to a plain space ("g_av" -> "g av"); when a
  # Hedges'/Cohen's prefix precedes it, the extra word is absorbed into lhs
  # only then, so an unrelated adjacent clause ("beta = ...") is not fused
  # into the preceding statistic's name (#448)
  paper <- test_paper(c(
    "t(130) = 18.04, p < 0.001, Hedges' g av = 1.76.",
    "t(23) = 2.73, p = .01, Cohen's d z = 0.56.",
    "This was significant (beta = 0.74, t(260) = 11.32)."
  ))
  eq <- extract_eq(paper)
  expect_equal(eq$lhs, c(
    "t", "p", "Hedges' g av",
    "t", "p", "Cohen's d z",
    "beta", "t"
  ))

  # the same collapsed subscript with no "Hedges'"/"Cohen's" prefix word at
  # all ("g av"/"g_av" on its own) is recognized too, scoped to exactly the
  # known letter+subscript-word pairs so it does not fuse unrelated words
  # ("sample size n = 40", "mean age years = 25") into a false statistic name
  paper <- test_paper(c(
    "t(34) = 3.4, p = .003, g av = 0.43.",
    "t(34) = 3.4, p = .003, g_av = 0.43.",
    "the sample size n = 40.",
    "mean age years = 25."
  ))
  eq <- extract_eq(paper)
  expect_equal(eq$lhs, c(
    "t", "p", "g av",
    "t", "p", "g_av",
    "n",
    "years"
  ))

  # all eq
  skip_if_quick()
  skip_no_psychsci()
  #eq <- paper_table(psychsci, "eq")
  eq <- extract_eq(psychsci)
  lhs <- dplyr::count(eq, lhs, sort = TRUE)
  num_lhs <- dplyr::filter(eq, grepl("^[0-9]$", lhs)) |>
    expand_text(psychsci) |>
    dplyr::rename(text = expanded) |>
    text_search(".{10}\\d = [0-9\\.-].{10}", return = "match")
  expect_equal(nrow(num_lhs), 0)
})


test_that("bibr vs extract_eq", {
  skip("Failures expected")

  eq_bibr <- paper_table(psychsci, "eq")
  #eq_bibr$rhs <- as.numeric(eq_bibr$rhs)
  eq_bibr$grp_id <- NULL
  eq_bibr$bibr <- TRUE
  eq_bibr$eq_type <- NULL

  eq_mc <- extract_eq(psychsci)
  eq_mc$grp_id <- NULL
  eq_mc$eq_type <- NULL
  eq_mc$mc <- TRUE

  compare <-dplyr::full_join(
    eq_bibr, eq_mc,
    by = c("paper_id", "text_id", "lhs", "comp", "rhs"),
    suffix = c(".bibr", ".mc")
  ) |>
    dplyr::arrange(paper_id, text_id)


  dplyr::count(compare, bibr, mc)

  dplyr::filter(compare, is.na(bibr) | is.na(mc)) |> View()

})

test_that("extract_p_values and extract_eq search a character vector (U150)", {
  # both stopped on a plain character vector, while extract_urls() took one
  txt <- c("We found t(28) = 2.4, p = .03.", "No effect, p > .05.")
  p <- extract_p_values(txt)
  expect_equal(p$p_value, c(0.03, 0.05))
  expect_equal(p$text_id, 1:2)
  eq <- extract_eq(txt)
  expect_equal(eq$lhs, c("t", "p", "p"))
  expect_equal(eq$grp_id, c(1, 1, 2))
  # a text table without paper_id or text_id stopped extract_eq's grouping
  expect_equal(nrow(extract_eq(data.frame(text = txt))), 3)
})

test_that("extract_tests gives each paper of a list its own tests, once (U10)", {
  # every test was repeated for every paper id
  p1 <- test_paper(c("We found t(20) = 2.1, p = .04.", "Also F(1, 30) = 4.5, p = .04.")); p1$paper_id <- "a"
  p2 <- test_paper("Here t(10) = 3.2, p = .01."); p2$paper_id <- "b"
  tests <- extract_tests(paperlist(p1, p2))
  expect_equal(as.vector(table(tests$paper_id)[c("a", "b")]), c(2L, 1L))
  eq <- extract_eq(paperlist(p1, p2))
  expect_equal(eq$grp_id[eq$paper_id == "a"], c(1, 1, 2, 2))
})

test_that("a raised dot between two digits is read as a decimal point, as The Lancet writes it (#648)", {
  x <- c("Mortality was lower (p = 0\u20220079).", "p<0\u00b7001 in all groups", "items 2 \u00b7 3")
  expect_equal(extract_p_values(x)$p_value, c(0.0079, 0.001))
  expect_equal(extract_eq(x)$rhs, c("0.0079", "0.001"))
  # also in each paper of a paper list (#351)
  pl <- paperlist(test_paper("The effect, t(20) = 3.1, p = 0·0079."),
                  test_paper("Another, t(20) = 2.2, p = 0·039."))
  expect_equal(extract_p_values(pl)$p_value, c(0.0079, 0.039))
})

test_that("a p that is the subscript of another symbol is not a p-value; after a note's marker it is (#351)", {
  x <- c("A correlation emerged (r p = 0.51, P < 0.001).",   # Pearson's r
         "Refinement gave R p = 3.83% and R wp = 4.13%.",    # a reliability factor
         "F(2, 54) = 0.77, ²p = 0.02, p = 0.46.",          # partial eta squared, eta lost
         "The contingency is Δp = .33.",                   # a contingency
         "Reliability was α s = 0.67, α p = 0.64.",       # Cronbach's alpha
         "Significant: a p < 0.05, b p < 0.01.",             # markers of a note
         "ΔΔ p < 0.01, α p < 0.05.",                   # markers of a note
         "Mann-Whitney U p = .199, or p = .03.")
  pv <- extract_p_values(x)
  expect_equal(pv$text_id, c(1L, 3L, 6L, 6L, 7L, 7L, 8L, 8L))
  expect_equal(pv$text, c("P < 0.001", "p = 0.46", "p < 0.05", "p < 0.01",
                          "p < 0.01", "p < 0.05", "p = .199", "p = .03"))
})

test_that("a value above 1 with a unit, a logarithm or in a ratio is not a p-value (#351)", {
  x <- c("The depth was constant for P = 2.9 μm.", "A cut-off (-log 10 P > 1.3) was applied.",
         "Intrafibrillar apatite (Ca/P = 1.53) was found.", "The pressure was P = 6.02 MPa.",
         "Groups differed (Z = 3.091, P = 3.091).")
  pv <- extract_p_values(x)
  expect_equal(pv$text_id, 5L)
  expect_equal(pv$p_value, 3.091)
})

test_that("p-values written with a minus are found apart, and not by extract_p_values (#351)", {
  x <- c("Trials differed, t(134) = -2.32, p = -.13, d = -0.4.",
         "An effect (β = 0.94; |t| = 5.70; p < -0.001).",
         "It was p = −.05 and p = À0.41 here.",
         "Coordinates were A/P = -2.90 mm.", "In p 1-p = -4.42 + 8.47a.",
         "A correlation (r p = -.64, p < .001).", "The contingency Δp = -.33.",
         "Not negative, p = .05.")
  expect_false(any(extract_p_values(x)$p_value < 0, na.rm = TRUE))
  neg <- .p_extract(x, negative = TRUE)
  expect_equal(neg$text_id, c(1L, 2L, 3L, 3L))
  expect_equal(neg$p_value, c(-.13, -.001, -.05, -.41))
})

test_that("extract_eq reads degrees of freedom in a subscript or after the value", {
  eq <- extract_eq(c("F1,97=393.17; P<.001.", "t60.2 = \u20134.09, p < .001.", "F = 11.12, df = 1/87, p = 0.001."))
  eq <- eq[eq$lhs != "p" & eq$lhs != "P", ]
  expect_equal(eq$lhs, c("F", "t", "F"))
  expect_equal(eq$df, c("(1, 97)", "(60.2)", "(1, 87)"))
  expect_equal(eq$rhs, c("393.17", "-4.09", "11.12"))
  # without a p-value they are something else
  expect_true(all(is.na(extract_eq(c("At t3 = 30 it was over.", "They differed, t1 = 2.5, p = .01; t3 = 2.0, p = .05."))$df)))
})

test_that("extract_eq reads eta squared with a space in it, and the sign for an increment", {
  eq <- extract_eq(c("\u03b7 p2 = .05", "\u03b7p 2 = .06", "\u03c9 \u00b2 = .07", "\u2206R2 = .08", "\u2206 R\u00b2 = .09", "\u2206t = 2"))
  expect_equal(eq$lhs, c("\u03b7p2", "\u03b7p2", "\u03c9\u00b2", "\u0394R2", "\u0394R\u00b2", "\u0394t"))
})

test_that("chi-squared is read with a space before its 2 (#351)", {
  x <- c("χ 2 (10) = 9.61, p = .02", "χ ² (1) = 3.20, p = .07", "X 2 (1) = 3.20, p = .07",
         "χ 2 (1, N = 200) = 4.10, p = .04", "Pearson's χ 2 test (χ 2 = 3.9, p = .048)",
         "chi-square(2) = 5.10, p = .08")
  eq <- extract_eq(x)
  eq <- eq[eq$lhs != "p", ]
  expect_equal(eq$lhs, c("χ2", "χ²", "X2", "χ2", "χ2", "chi-square"))
  expect_equal(eq$rhs, c("9.61", "3.20", "3.20", "4.10", "3.9", "5.10"))
  # a statistic before a p-value, for .p_not_test() and .reports_test()
  before <- sub(",? p = .*$", "", x)
  expect_true(all(grepl(.test_stat_pattern, before, perl = TRUE)))
})

test_that("extract_p_values: where each p-value stands, and the p-values in the cells of a table (#736)", {
  p <- jats_736()
  x <- extract_p_values(p)
  x$text <- trimws(x$text)
  x <- x[order(x$place, x$text), ]
  expect_equal(x$text[x$place == "body"], c("p < .05", "p = .042"))
  expect_equal(x$text[x$place == "figure_caption"], "p < .05")
  expect_setequal(x$text[x$place == "table_note"], c("p < .01", "p < .001", "p < .05"))
  # the p column's values with their own comparison, "n.s." as it is written,
  # and a p-value written out in another cell; all at the table's line
  expect_setequal(x$text[x$place == "table_cell"], c("p = .004", "p < .001", "p = n.s.", "p = .12"))
  expect_equal(unique(x$text_id[x$place == "table_cell"]), p$table$text_id)
  expect_equal(x$p_value[x$place == "table_cell" & x$text == "p = .004"], 0.004)
  expect_equal(x$p_comp[x$place == "table_cell" & x$text == "p < .001"], "<")
  # a character vector or a text table has no tables: everything is body
  expect_equal(unique(extract_p_values(c("p = .03", "and p < .05"))$place), "body")
  expect_equal(unique(extract_p_values(test_paper(c("p = .03", "p < .05")))$place), "body")
})

test_that("extract_p_values: a note stored as a footnote, and a table without a caption", {
  # the notes below a table are often read as footnotes
  p <- test_paper(c("Groups differed at p < .05.", "Means with no superscript letter in common differ significantly at p < .05.",
                    "A caption, p < .01.", "Note. Correlations above .20 are significant at p < .05.",
                    "In this analysis the two groups differed at p < .05."))
  p$text$section_id <- c(1L, NA, NA, NA, NA)
  p$footnote <- dplyr::tibble(footnote_id = 1:3, label = NA_character_, text_id = c(2L, 4L, 5L))
  p$table <- dplyr::tibble(table_id = 1L, text_id = 3L, section_id = 1L)
  x <- extract_p_values(p)
  expect_equal(x$place[order(x$text_id)], c("body", "footnote", "table_note", "footnote", "footnote"))
  # and are read as one: these are legends, not results. The last footnote
  # reports a result
  x$expanded <- p$text$text[match(x$text_id, p$text$text_id)]
  expect_equal(.p_not_test(x[order(x$text_id), ]), c(NA_character_, "legend", NA_character_, "legend", NA_character_))
  # letters that mark groups, and letters in the study itself
  notes <- c("Within a column, means that do not share a letter differ at p < .05." = "legend",
             "Means with the same lowercase letter are not significantly different at p > .05." = "legend",
             "In the letter-naming task, the two groups differed significantly at p < .05." = NA,
             "After the consent letters were sent, the two groups differed at p < .05." = NA)
  x <- extract_p_values(names(notes))
  x$expanded <- names(notes)
  x$place <- "footnote"
  expect_equal(.p_not_test(x), unname(notes))

  # a table for which no caption was found has no line of its own; its
  # section_id is the section it is printed in, whose p-values stay in the body
  p$table <- dplyr::tibble(table_id = 1L, text_id = NA_integer_, section_id = 1L)
  p$section <- dplyr::tibble(section_id = 1L, header = "Results", section_type = "results")
  x <- extract_p_values(p)
  expect_equal(x$place[x$text_id == 1], "body")
  # an older file, in which the table is a section
  p$section$section_type <- "table"
  x <- extract_p_values(p)
  expect_equal(x$place[x$text_id == 1], "table_note")
})

test_that("extract_p_values: the section of a table, figure or footnote without a line of its own", {
  p <- test_paper("Groups differed at p < .05.")
  p$text$section_id <- 1L
  place <- function(type, float) {
    p$section <- dplyr::tibble(section_id = 1L, header = "x", section_type = type)
    p[[float]] <- dplyr::tibble(text_id = NA_integer_, section_id = 1L)
    extract_p_values(p)$place
  }
  expect_equal(place("figure", "figure"), "figure_caption")
  expect_equal(place(NA_character_, "table"), "table_note")
  expect_equal(place("foot", "footnote"), "footnote")
  expect_equal(place("footnote", "footnote"), "footnote")
  expect_equal(place("results", "figure"), "body")
})

test_that("degrees of freedom as a subscript or in square brackets are read (#569)", {
  read_df <- function(x) {
    eq <- extract_eq(x)
    paste0(eq$lhs, ifelse(is.na(eq$df), "", eq$df), eq$comp, eq$rhs)
  }
  # as ecology journals write them, and as GROBID gives the subscript
  expect_equal(read_df("Yield differed (F1,97=393.17; P<.001; η²=0.80)."), c("F(1, 97)=393.17", "P<.001", "η²=0.80"))
  expect_equal(read_df("time (F 1,131 =0.07; P=.80)"), c("F(1, 131)=0.07", "P=.80"))
  expect_equal(read_df("layer (F 2,9 = 378.2, P < 0.005)"), c("F(2, 9)=378.2", "P<0.005"))
  expect_equal(read_df("warming (F[1, 62] = 4.31, p = .042)"), c("F(1, 62)=4.31", "p=.042"))
  expect_equal(read_df("Welch t60.2 = 4.09, p < .001"), c("t(60.2)=4.09", "p<.001"))
  expect_equal(read_df("SD = 27.9; t 43 = \u22122.94, p = 0.005"), c("SD=27.9", "t(43)=-2.94", "p=0.005"))
  expect_equal(read_df("(t[59] = 3.67, d = 0.48)"), c("t(59)=3.67", "d=0.48"))
  # the 2 of chi-squared is not one of them
  expect_equal(read_df("depth: χ 23 = 5.758, p = 0.124"), c("χ2(3)=5.758", "p=0.124"))
  expect_equal(read_df("sex: χ²1 = 4.29, p = 0.038"), c("χ²(1)=4.29", "p=0.038"))
  expect_equal(read_df("sex: χ2 = 4.29, p = 0.038"), c("χ2=4.29", "p=0.038"))
  # a point in time, a score and brackets as before
  expect_equal(read_df("at time t10 = 10 min, t60 = 60 min"), c("t10=10", "t60=60"))
  expect_equal(read_df("at the end, t2 = 2.5 h, p < .05"), c("t2=2.5", "p<.05"))
  expect_equal(read_df("the F1 = 0.85"), "F1=0.85")
  expect_equal(read_df("F(1, 62) = 4.31, t(20) = 2.10"), c("F(1, 62)=4.31", "t(20)=2.10"))
})

test_that("extract_tests reads odds ratios, but not the word or (#569)", {
  tests <- extract_tests(test_paper(c(
    "Members were more often exposed (OR = 2.54, p = .027).",
    "The odds rose (aOR = 1.80, p = .041) or fell (aOR = 0.62, p = .33).",
    "Trials with latencies < 80 ms or > 550 ms were left out.")))
  expect_equal(tests$reported, c("OR = 2.54, p = .027", "aOR = 1.80, p = .041", "aOR = 0.62, p = .33"))
  expect_equal(tests$anchor, c("or", "aor", "aor"))
})

test_that("extract_tests takes the statistics of a bibr paper in the order of the text (#569)", {
  # bibr lists them by kind: every p-value of the sentence before the first F
  s <- "Neglect (F = 11.12, p = .001) and abuse (F = 9.04, p = .003) were higher."
  paper <- test_paper(s)
  paper$stat <- data.frame(text_id = paper$text$text_id[1], lhs = c("p", "p", "F", "F"), df = NA_character_,
                           comp = "=", rhs = c(".001", ".003", "11.12", "9.04"))
  paper$stat$start <- vapply(paste(paper$stat$lhs, "=", paper$stat$rhs), regexpr, 1L, text = s, fixed = TRUE)
  expect_equal(extract_tests(paper)$reported, c("F = 11.12, p = .001", "F = 9.04, p = .003"))
})

test_that("extract_p_values reads 'p value' with a space, in any case", {
  found <- extract_p_values(test_paper(c(
    "The groups differed (p value = .03).", "All p values < .05.", "It was P-Value = .04.",
    "The p value adj = .02 was small.")))
  expect_equal(found$p_value, c(.03, .05, .04, .02))
  expect_equal(found$p_name, c(NA, NA, NA, "adj"))
  expect_equal(extract_p_values(test_paper("The groups did not differ (p = NS)."))$p_value, NA_real_)
  expect_equal(nrow(extract_p_values(test_paper("We set p = NSim."))), 0)
})

test_that("extract_p_values reads a p-value given in words, not a level", {
  found <- extract_p_values(test_paper(c(
    "The p-value was 0.14.", "This gave a p value of .012 for age.", "The P values were 0.003 and .021.")))
  expect_equal(found$p_value, c(.14, .012, .003, .021))

  levels <- c("A p-value of 0.05 was used.", "The p value was .001.", "We kept items with a p-value of 0.20.",
              "A p value of .0125 or smaller counted.", "A p-value of 0.03 was considered significant.",
              "The critical p value was .017.", "The threshold p value of .0071 was used.",
              "The Bonferroni corrected P-value of 0.004 was used.", "A p value of .03% was found.",
              "A p value of .008 was adopted.", "We tested this using a p value of .017.",
              "Tests were run at a p value of .017 (.05/3).")
  expect_equal(nrow(extract_p_values(test_paper(levels))), 0)
})

test_that("extract_p_values reads every p-value of a list", {
  found <- extract_p_values(test_paper(c(
    "Neither effect was significant (p = .88 and .37).",
    "The ages did not differ, ps = .88, .37 and .54, respectively.",
    "The three tests (p = 0.41, 0.13, 0.76) agreed.")))
  expect_equal(found$p_value, c(.88, .37, .88, .37, .54, .41, .13, .76))
  expect_equal(unique(found$p_comp), "=")

  # another number behind the p-value
  one <- c("The effect (p = .03 and .45 of the variance) was small.", "It fell, p = .009, and 0.1% stayed.",
           "It rose, p = .022 and 0.52 [0.33 to 0.84].", "The effect, p = .105, .06 at most, was small.",
           "The slope (b = .21, p = .003, .08, .34) was small.", "The slopes were .21, p = .04, and .13, SE = .05.")
  expect_equal(extract_p_values(test_paper(one))$p_value, c(.03, .009, .022, .105, .003, .04))
  expect_equal(extract_p_values(test_paper("Both fell (P = 0.92, and 0.39, respectively)."))$p_value, c(.92, .39))
  # a list may be followed by its effect sizes
  expect_equal(extract_p_values(test_paper("Both fell, ps = .04 and .03, ds = 0.30 and 0.41."))$p_value, c(.04, .03))
})

test_that("raised decimals and multiplication by a power of ten stay distinct", {
  txt <- c("F(2, 45) = 3\u22c541, p = 0\u22c5040", "p = 6\u22c510\u22124", "p < 3\u00b710^-4",
           "p = 2.3 10\u22125", "p = 1.2 10^-3")
  expect_equal(extract_p_values(txt)$p_value, c(.04, .0006, .0003, .000023, .0012))
  expect_equal(extract_eq(txt)$rhs, c("3.41", "0.040", "6\u00d710-4", "3\u00d710^-4",
                                       "2.3\u00d710-5", "1.2\u00d710^-3"))
  expect_identical(.stat_numeric_text("0\u22c510\u20130\u22c520"), "0.10\u20130.20")
  other <- c("2 \u22c5 3", "p = .4 10\u201314", "p = 0.4 10\u22124", "n = 2.5 10\u22124")
  expect_identical(.stat_numeric_text(other), other)
})

test_that("mathematical eta keeps its subscript and the next p-value survives", {
  for (eta in c("\U0001d6c8", "\U0001d702", "\U0001d73c", "\U0001d776", "\U0001d7b0")) {
    text <- paste0("F(1, 20) = 5, ", eta, "2 p = .20, p = .037.")
    paper <- test_paper(text)
    expect_equal(extract_p_values(paper)$p_value, 0.037)
    expect_equal(extract_eq(paper)$lhs, c("F", "\u03b72 p", "p"))
    paper$text$formatted <- sub(paste0(eta, "2 p"),
                                paste0("<i>", eta, "</i><sup>2</sup> <sub>p</sub>"), text)
    expect_equal(extract_p_values(paper)$p_value, 0.037)
    expect_equal(module_run(paper, "stat_effect_size")$table$es, "\u03b7p\u00b2 = .20")
    expect_equal(paper$text$text, text)
  }
})

test_that("partial eta in a table cell cannot contribute a p-value", {
  p <- test_paper("Table 1. Effects.")
  p$table <- data.frame(table_id = 1L, section_id = 1L, text_id = 1L)
  p$table$contents <- list(list(
    c("Group", "Results"),
    c("A", "\U0001d7022 p < .001, p = .42"),
    c("B", "\u03b7\u00b2 p = .12")
  ))
  expect_equal(extract_p_values(p)$p_value, 0.42)
})

test_that("a captionless table needs a p-value heading and keeps its missing text_id", {
  p <- test_paper("We observed p = .41.")
  p$table <- data.frame(table_id = 1L, section_id = 1L, text_id = NA_integer_)
  p$table$contents <- list(list(
    c("Group", "Model / P- value", "Adjusted p\u2010value", "p", "Rate"),
    c("A", "8.0 \u00d7 10\u22127", "0\u00b7012", "0.32", "0.5"),
    c("B", "1.3e\u2212 04", "2\u00d710\u207b\u2075", "0.62", "0.2"),
    c("C", "\ufe640.05\u1d43", "10^-7", "0.11", "0.1"),
    c("D", "0.1\u20130.2", "1", "0.22", "0.9")
  ))
  pv <- extract_p_values(p)
  expect_equal(pv$place, c("body", rep("table_cell", 6L)))
  expect_true(all(is.na(pv$text_id[-1L])))
  expect_equal(pv$p_value, c(0.41, 8e-7, 0.012, 1.3e-4, 2e-5, 0.05, 1e-7), tolerance = 1e-14)
  expect_equal(pv$p_comp[6], "<")
  expect_equal(nrow(module_run(p, "stat_p_exact")$table), 7L)
})

test_that("a comparison wraps only to the next row in the same p column", {
  p <- test_paper("Table 1. Effects.")
  p$table <- data.frame(table_id = 1L, section_id = 1L, text_id = 1L)
  p$table$contents <- list(list(
    c("Group", "p", "P-value"),
    c("A", "<", "0.03 <"),
    c("B", ".02", ".005"),
    c("C", ">", "<"),
    c("D", "", "\u2264.004"),
    c("E", ".15", "n.s.")
  ))
  expect_equal(extract_p_values(p)$text,
               c("p = 0.03", "p < .02", "p < .005", "p \u2264 .004", "p = .15", "p = n.s."))
})
