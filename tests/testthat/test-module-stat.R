test_that("stat_p_exact", {
  paper <- test_paper("The p = .0123")

  module <- "stat_p_exact"
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "green")
  expect_equal(nrow(mod_output$table), 1)

  # add imprecise p-values
  paper <- test_paper(c(
    "Bad p-value example (p < .05)",
    "Bad p-value example (p<.05)",
    "Bad p-value example (p < 0.05)",
    "Bad p-value example; p < .05",
    "Bad p-value example (p < .005)",
    "Bad p-value example (p > 0.05)",
    "Bad p-value example (p > .1)",
    "Bad p-value example (p = n.s.)",
    "Bad p-value example; p=ns",
    "OK p-value example; p \u2264 .001",
    "OK p-value example; p < .001",
    "OK p-value example; p < .0005"
  ))

  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "red")
  expect_equal(nrow(mod_output$table), 12)
  expect_equal(sum(mod_output$table$imprecise), 9)

  # zero p-values
  paper <- test_paper(c(
    "Significant result (p = .000)",
    "Significant result (p = 0.000)",
    "Significant result (p = 0.00)"
  ))

  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "red")
  expect_equal(nrow(mod_output$table), 3)
  expect_true(all(mod_output$table$zero))
  expect_false(any(mod_output$table$imprecise))
  expect_equal(mod_output$summary_table$n_zero, 3)

  # imprecise and zero together
  paper <- test_paper(c(
    "Imprecise p-value example (p < .05)",
    "Zero p-value example (p = .000)"
  ))

  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "red")
  expect_equal(nrow(mod_output$table), 2)
  expect_equal(sum(mod_output$table$imprecise), 1)
  expect_equal(sum(mod_output$table$zero), 1)

  # iteration
  skip_no_psychsci()
  paper <- psychsci
  mod_output <- module_run(paper, module)
  lt05 <- grepl("p < .05", mod_output$table$text) |> sum()
  # expect_equal(lt05, 174)
  expect_equal(mod_output$table$p_comp[[1]], "<")
  expect_equal(mod_output$table$p_value[[1]], 0.001)
})

test_that("marginal", {
  module <- "marginal"

  # no relevant text
  paper <- test_paper("This effect is absent.")
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_equal(nrow(mod_output$table), 0)

  # add marginal text
  paper <- test_paper(c(
    "This effect was marginally significant (p = .065).",
    "This effect approached significance (p = 0.34)."
  ))

  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "red")
  expect_equal(nrow(mod_output$table), 2)

  # "significan..." close after the trigger word, also with a hyphen (#695, point 9)
  txt <- c("It was marginally non-significant (p = .07).", "A trend-level significance was found.",
           "Results approached conventional levels of significance.",
           "This approach is a significant contribution.", "The trend was significant.",
           "There was almost no significant change.", "The margins had significantly more cover.")
  found <- module_run(test_paper(txt), module)$table$text
  expect_equal(found, txt[1:3])

  # other terms for the same
  txt <- c("The effect was close to significance.", "The effect just missed significance.",
           "This was not quite significant.", "The effect was on the verge of significance.",
           "We found two (marginally) significant effects.",
           "There was a non-significant trend towards more errors.",
           "There was a (non-significant) trend towards more errors.",
           "There was a non-significant tendency to make more errors.",
           "The effect approached, but did not reach, significance.",
           "The effect approaches conventional levels of significance.",
           "The effect neared significance.", "The effect was just not significant.",
           "Age was marginally associated with accuracy.",
           "There was a marginal three-way interaction.",
           "The interaction between age and group was only marginal.")
  found <- module_run(test_paper(txt), module)$table$text
  expect_equal(found, txt)

  # reports a non-significant result as such
  txt <- c("The effect fell short of significance (p = .06).",
           "The effect was not significant (p = .06).")
  expect_equal(nrow(module_run(test_paper(txt), module)$table), 0)

  # iteration
  skip_no_psychsci()
  mod_output <- module_run(psychsci, module)
  # expect_true(unique(mod_output$table$id) |> length() > 1)
})

test_that("marginal, terms that need a p-value", {
  module <- "marginal"

  # the first p-value after the term is from .05 to .10
  txt <- c("There was a marginal effect of age, F(1, 30) = 3.20, p = .07.",
           "Women scored marginally higher, t(40) = 1.80, p < .10.",
           "There was a trend towards more errors, p = 0.051.",
           "Women tended to score higher, p = .08.",
           "Women tended (p = .08) to score higher.",
           "Only a statistical trend was found, p = .08.",
           "The interaction was trending, p = .06.",
           "The effect missed significance, p = .06.")
  found <- module_run(test_paper(txt), module)$table$text
  expect_equal(found, txt)

  # no p-value, another p-value, or first another p-value
  txt <- c("The marginal effect of income was large.",
           "There was a marginal effect of age, p = .012.",
           "There was a marginal effect of age, p < .05.",
           "Women tended to score higher, p = .03.",
           "The effect missed significance, p = .40.",
           "The marginal effect of income is 0.4, p < .001, and that of age 0.1, p = .07.",
           # p of a partial eta squared
           "There was a marginal effect, F(1, 3) = 2.00, \u03b7\u00b2 p = 0.06, p = .20.",
           "The marginal means differed, p = .06.",
           "The average marginal effects differed, p = .06.",
           # what was measured, a tested trend, and a note about symbols
           "The groups differed in their tendency to share news, p = .06.",
           "The linear trend was tested, p = .06.",
           "The table shows marginal effects. * p < .10, ** p < .05.",
           # a p-value in the next sentence of a caption
           "Figure 1 shows the marginal effects of income. Age was not significant, p = .06.")
  expect_equal(nrow(module_run(test_paper(txt), module)$table), 0)
})

test_that("marginal, red and yellow flags", {
  module <- "marginal"

  # a p-value from .05 to .10 in the sentence
  red <- c("The effect was marginally significant (p = .065).",
           "The effect was marginally significant, p < .10.",
           "The effect approached significance, p = 0.05.",
           "The effect approached significance, p \u2264 .10.",
           "With a p-value of .08, age was marginally significant.")
  mod_output <- module_run(test_paper(red), module)
  expect_equal(mod_output$table$flag, rep("red", 5))
  expect_equal(mod_output$traffic_light, "red")
  expect_match(paste(mod_output$report, collapse = " "), "98% of such sentences", fixed = TRUE)
  expect_no_match(paste(mod_output$report, collapse = " "), "Please check them", fixed = TRUE)

  # no p-value, or another one
  yellow <- c("The effect was marginally significant.",
              "The effect approached significance (p = 0.34).",
              "The effect was marginally significant, p < .05.",
              "The effect was marginally significant, p = .012.",
              "The effect was marginally significant, p = .105.")
  mod_output <- module_run(test_paper(yellow), module)
  expect_equal(mod_output$table$flag, rep("yellow", 5))
  expect_equal(mod_output$traffic_light, "yellow")
  expect_match(mod_output$summary_text, "5 sentences", fixed = TRUE)
  expect_match(paste(mod_output$report, collapse = " "), "88% of such sentences", fixed = TRUE)
  expect_no_match(paste(mod_output$report, collapse = " "), "98% of such sentences", fixed = TRUE)

  # both: red, with each group under its own text
  mod_output <- module_run(test_paper(c(yellow[[1]], red[[1]])), module)
  expect_equal(mod_output$table$flag, c("yellow", "red"))
  expect_equal(mod_output$traffic_light, "red")
  report <- paste(mod_output$report, collapse = " ")
  expect_match(report, "98% of such sentences.*88% of such sentences")

  # every outcome says that the check can be wrong, with the validation result
  expect_match(report, "can be wrong.*98% of.*can be wrong.*88% of")
  mod_output <- module_run(test_paper("This effect is absent."), module)
  expect_match(mod_output$report, "can be wrong.*96% of")

  expect_equal(.marginal_flag(character(0)), character(0))
})

test_that("marginal, denials", {
  module <- "marginal"

  txt <- c("No other effects approached significance.",
           "None of the interactions was close to significance.",
           "The interaction was nowhere near significant.",
           "The effect was not even marginally significant.",
           "The effect did not reach the level of marginal significance.",
           "There were no significant or marginally significant effects.",
           "There was no significant (or near-significant) interaction.")
  mod_output <- module_run(test_paper(txt), module)
  expect_equal(nrow(mod_output$table), 0)
  expect_equal(mod_output$traffic_light, "na")

  # the denial is about something else, or only about one of two terms
  txt <- c("There was no main effect of age and a marginally significant interaction.",
           "No interaction approached significance, but age was marginally significant.",
           "Effects that were not significant approached significance.",
           # "no" in the name of a condition, and a denial before a bracket
           "The effect in the no-task condition approached significance.",
           "The effect for no responses approached significance.",
           "There were no main effects (congruency nearing significance: p = .06).",
           "Age had no effects other than a nearly significant effect on speed.",
           # "without" and "or not" that belong to other words
           "The groups without any training in the first week approached significance.",
           "Whether or not they were trained, the effect approached significance.",
           "The effect was not merely close to significance, but also large.")
  found <- module_run(test_paper(txt), module)$table$text
  expect_equal(found, txt)

  # "tended to" describes the means when the same result is not significant
  txt <- c("Women tended to score higher, but this was not significant, p = .08.",
           "Women tended to score higher (p = .08), although the difference did not reach significance.",
           "Even though not significant, women tended to score higher, p = .08.",
           "Although women tended to score higher, this difference was not significant (p = .07).",
           "There was a tendency to score higher, which was, however, non-significant, p = .07.")
  expect_equal(nrow(module_run(test_paper(txt), module)$table), 0)

  # another result is not significant, or it is also called nearly significant
  txt <- c("Women tended to score higher, p = .08, but no other effect was significant.",
           "Women tended to score higher, p = .08, but the effect of age was not significant.",
           "Women tended to score higher, p = .08, but did not differ significantly in age.",
           "Women tended to score higher, but this was not quite significant, p = .08.",
           "The effect tended towards but did not reach significance, p = .08.",
           "There was a marginal effect, but this was not significant, p = .08.")
  found <- module_run(test_paper(txt), module)$table$text
  expect_equal(found, txt)

  expect_equal(.marginal_denied(character(0)), logical(0))
})

# test_that("sample-size", {
#   skip("python install is messed up")
#   skip_on_cran()
#   model_dir <- system.file("modules/sample-size", package = "metacheck")
#
#   if (model_dir == "") {
#     skip("needs big classifier: sample-size")
#   }
#
#   paper <- demopaper() |>
#     search_text(".{30, }", section = "method", return = "sentence")
#   module <- "sample-size-ml"
#
#   mod_output <- module_run(paper, module)
#   expect_equal(mod_output$traffic_light, "green")
#   expect_equal(nrow(mod_output$table), 2)
#   expect_equal(mod_output$module, module)
# })



test_that("stat_check", {
  paper <- test_paper(c(
    "This is right: t(17.4), p = 0.137",
    "This is wrong: t(97.2) = -1.96, p = 0.152"
  ))
  module <- "stat_check"

  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "red")
  expect_equal(nrow(mod_output$table), 1)
  expect_equal(mod_output$table$raw[[1]],
               "t(97.2) = -1.96, p = 0.152")
  expect_equal(mod_output$module, module)

  # iteration
  paper <- paperlist(
    test_paper("This is right: t(17.4), p = 0.137"),
    test_paper("This is wrong: t(97.2) = -1.96, p = 0.152")
  )
  expect_no_error(
    mod_output <- module_run(paper, module)
  )
  expect_equal(nrow(mod_output$table), 1)
  expect_equal(mod_output$table$paper_id, names(paper)[[2]])
})

test_that("stat_check reads a test as one-sided when its sentence says so (#695)", {
  # p = .041 is half the two-sided p of t(28) = 1.80
  mo <- module_run(test_paper("The effect was positive, t(28) = 1.80, p = .041 (one-tailed)."), "stat_check")
  expect_equal(mo$traffic_light, "green")
  expect_false(any(mo$table$error))
  mo <- module_run(test_paper("The effect was positive, t(28) = 1.80, p = .041."), "stat_check")
  expect_equal(mo$traffic_light, "red")
  expect_true(all(mo$table$error))
})



test_that("stat_p_nonsig", {
  paper <- test_paper(c("Significant; p \u2264 .01", "Nonsignificant; p = .20"))
  mod_output <- module_run(paper, "stat_p_nonsig")
  expect_equal(mod_output$table$text, "p = .20")
})

test_that("stat_p_nonsig: p = 1 is non-significant, p \u2248 0 and p = 2.4E-08 are not (#642)", {
  paper <- test_paper(c("No difference between groups (Fisher's exact test, p = 1).",
                        "A difference (permutation test, p \u2248 0).",
                        "A difference, p = 2.4E-08.",
                        "Another, p ~ .01."))
  mod_output <- module_run(paper, "stat_p_nonsig")
  expect_equal(mod_output$table$text, "p = 1")
})

test_that("notes: GROBID's asterisks and markers in brackets; stat_p_nonsig leaves notes out (#642)", {
  s <- c("Significant differences: \u00c3 p < 0.05, \u00c3\u00c3 p < 0.01.",
         "Stars: (*) p<0.05; (**) p<0.01.",
         "Significance at p < 0.05 (*) and p < 0.01 (**).",
         "For binary variables, *p < 0.05. \u204e\u204e p < 0.01.",
         "Group A differed, F(1, 20) = 5.1, p < .05 (*).",
         "The metformin group was higher than the insulin group (P < 0.05) and GLP-1 group (P < 0.01).")
  tp <- test_paper(s)
  p <- text_expand(extract_p_values(tp), tp)
  nt <- .p_not_test(p)
  expect_equal(nt[p$text_id %in% 1:4], rep("marker", 8))
  # a marker after a test statistic belongs to a result; so do plain results
  expect_true(all(is.na(nt[p$text_id %in% 5:6])))

  # stat_p_nonsig lists a non-significant result, not a note
  # a p-value next to threshold words is kept: often a result against the level
  s <- c("\u2020 p < .10, * p < .05.", "Main effects were not significant (ps > .05).",
         "This difference did not quite meet the conventional threshold for statistical significance (p = .054).")
  mo <- module_run(test_paper(s), "stat_p_nonsig")
  expect_equal(trimws(mo$table$text), c("ps > .05", "p = .054"))
})

test_that("stat_p_exact: a p with a correction name counts only after a statistic (#642)", {
  s <- c("Genes with padj < 0.05 were selected for the enrichment analysis.",
         "Activity increased in the left insula (t(37) = 7.17, p FWE < .05).",
         "Thresholds were calculated at the cluster level using TFCE, P FWE < 0.05, K = 10.")
  mo <- module_run(test_paper(s), "stat_p_exact")
  expect_equal(mo$table$text[mo$table$imprecise], "p FWE < .05")
  # the third is a threshold by its words already
  expect_equal(mo$table$not_a_test[!mo$table$imprecise], c("named", "threshold"))
})

test_that("stat_p_exact: p = 0 is zero, a value too small for R is not (#642)", {
  s <- c("The groups differed, chi2(1) = 40, p = 0).",
         "The groups differed, z = 40, p < 10 -324.",
         "The groups differed, z = 40, p = 1e-400.")
  mo <- module_run(test_paper(s), "stat_p_exact")
  expect_equal(mo$summary_table$n_zero, 1)
  expect_equal(mo$table$text[mo$table$zero], "p = 0")
})

test_that("stat_p_exact: p < .000 is zero, == is =, and a starred footnote hides only itself (U127)", {
  s <- c("The effect was strong, p < .000.",
         "Another, p == .000.",
         "Group A differed, p < .05, and group B differed, p < .01 (*p < .05).")
  mo <- module_run(test_paper(s), "stat_p_exact")
  expect_equal(mo$summary_table$n_zero, 2)
  expect_equal(mo$summary_table$n_imprecise, 2)   # .05 and .01, not the starred footnote
})

test_that("stat_p_exact lists impossible p-values: below 0, or above 1 after a statistic (#351)", {
  s <- c("The groups differed, t(134) = -2.32, p = -.13, d = -0.4.",
         "Controls and the BMS group differed (Z = 3.091, P = 3.091).",
         "Age did not differ, χ 2 (10) = 9.61, p = 7.15.",
         "Less garbage was found (p = 3.23, CI = 2.11-4.61).",       # no statistic: a proportion
         "The model fit, z = 4.61, p = 8.06 × 10 -06.",             # read right
         "An effect, z = 7.68, p = 6.57 � 10 -14.",                 # power of ten garbled
         "Both were negative, p < -0.6 -0.4 -0.2 0.0 0.2.",            # a figure's axis
         "The ratio was N: P = À0.23*P concentration + 1.17.",      # a formula
         "Group A differed, p < .05.")
  mo <- module_run(test_paper(s), "stat_p_exact")
  expect_equal(mo$table$text[mo$table$impossible], c("P = 3.091", "p = 7.15", "p = -.13"))
  expect_equal(mo$summary_table$n_impossible, 3)
  # an impossible p-value is not also imprecise
  expect_equal(mo$summary_table$n_imprecise, 1)
  expect_equal(mo$traffic_light, "red")
  expect_match(mo$summary_text, "3 impossible \\*p\\* values")
  expect_true(any(grepl("cannot be right", mo$report, fixed = TRUE)))
})

test_that("stat_p_exact gives each p-value its own row (#351)", {
  # two separate reports in one sentence, and the same sentence in two papers
  s <- "The indirect effect was significant (p < .01), as was the direct effect (p < .01)."
  mo <- module_run(test_paper(s), "stat_p_exact")
  expect_equal(mo$summary_table$n_imprecise, 2)
  expect_match(mo$summary_text, "2 imprecise")
  p1 <- test_paper(s); p1$paper_id <- "a"
  p2 <- test_paper(s); p2$paper_id <- "b"
  mo <- module_run(paperlist(p1, p2), "stat_p_exact")
  expect_equal(sum(mo$table$imprecise), 4)
  expect_match(mo$summary_text, "4 imprecise")
})

test_that("stat_p_exact leaves out table notes, legends and thresholds, not results (#604)", {
  # each sentence from a real paper (PsyArXiv reports and the open-access
  # collections); the p-value in the second column
  cases <- list(
    # notes with markers
    list("Note. ** = p < .01, * = p < .05.", "p < .05", "marker"),
    list("Data are presented as mean ± SD. ns, p > 0.05; **p < 0.01; ***p < 0.001.", "p > 0.05", "marker"),
    list("Error bars indicate standard error. + p < 0.10, * p <0.05.", "p < 0.10", "marker"),
    list("Model fit: χ2 = 129.59, df = 89, p < .01, CFI = 0.95, SRMR = .06, N = 135, *p <.05.", "p <.05", "marker"),
    list("Error bars represent ±1 SEM.* p < 0.05 (two-tailed).", "p < 0.05", "marker"),
    # thresholds
    list("A p-value < 0.05 was considered statistically significant.", "p-value < 0.05", "threshold"),
    list("The significance level was set at p <.05.", "p <.05", "threshold"),
    list("All the reported clusters survived a cFWE-corrected threshold of P < 0.05.", "P < 0.05", "threshold"),
    list("Contrasts, with a Bonferroni corrected alpha of p<.02 for 4 comparisons, showed an interaction.", "p<.02", "threshold"),
    # legends
    list("Asterisks indicate significant differences between conditions (p < .05).", "p < .05", "legend"),
    list("Note: Correlations significant at the p < .05 level are highlighted in bold.", "p < .05", "legend"),
    list("Black and white markers indicate reported effects that did (black) and did not (white) differ significantly (p < 0.05) from the corresponding expected effect.", "p < 0.05", "legend"),
    # results, which stay
    list("More importantly, there was a significant interaction [F(1,18) ¼ 6.05, P < 0.05, g2 ¼ 0.25].", "P < 0.05", NA),
    list("The indirect effect through hopelessness was significant (β = 0.115*, p < 0.05).", "p < 0.05", NA),
    list("Trials were more variable (paired t-test, n = 95, t52 = 6.92, ***p<<0.001, and for monkey D).", "p<<0.001", NA),
    list("Silencing (overground n = 135/600 vs treadmill n = 22/151, *p<0.05 [z = 2.38]; hindlimbs).", "p<0.05", NA),
    list("Tor1a +/+ p<0.05; Tor1a +/Dgag p<0.01.", "p<0.05", NA),
    list("No other main effects or interactions reached conventional significance levels (all ps > 0.09).", "ps > 0.09", NA),
    list("This effect remained significant when the maps were thresholded at varying levels (all Ps < 0.002).", "Ps < 0.002", NA),
    list("Participants showed a higher exit threshold (P < 0.05).", "P < 0.05", NA),
    list("The Kansas and Florida lines differed in DT but not PA (t-test, P>0.05, data not shown).", "P>0.05", NA),
    list("Alpha power was higher in the online group than in the offline group (p < .05).", "p < .05", NA),
    list("Participants who met the inclusion criteria scored higher (p < .05).", "p < .05", NA)
  )
  p <- data.frame(paper_id = "x", text_id = seq_along(cases),
                  expanded = vapply(cases, `[[`, "", 1), text = vapply(cases, `[[`, "", 2))
  expect_equal(.p_not_test(p), vapply(cases, function(x) as.character(x[[3]]), ""))

  # the same note under two tables: both copies are left out, not one (b92ku_v1)
  note <- "The table reports standard errors and asymptotic p-values. * p < .05. * * p < .01. * * * p < .001."
  mo <- module_run(test_paper(c(note, "Some results.", note)), "stat_p_exact")
  expect_equal(mo$summary_table$n_imprecise %||% 0, 0)
  # a legend joined to a table's cells (z2hpt_v1)
  mo <- module_run(test_paper(paste(cases[[12]][[1]], ".064 (.006; .122)* .008 (-.017; .033)")), "stat_p_exact")
  expect_equal(mo$summary_table$n_imprecise %||% 0, 0)
  # a result reported imprecisely is still found, next to a note
  mo <- module_run(test_paper(c("Group A differed, F(1, 30) = 5.20, p < .05.", note)), "stat_p_exact")
  expect_equal(mo$summary_table$n_imprecise, 1)
  expect_equal(sum(!is.na(mo$table$not_a_test)), 3)
  # the report says where the threshold words can be wrong
  expect_true(any(grepl("sometimes flags false positives when sentences discuss how p-value thresholds were set",
                        mo$report, fixed = TRUE)))
})

test_that("stat_check without statistics gives every paper of a list a summary row (U124)", {
  p1 <- test_paper("no stats"); p1$paper_id <- "a"
  p2 <- test_paper("none"); p2$paper_id <- "b"
  mo <- module_run(paperlist(p1, p2), "stat_check")
  expect_equal(mo$summary_table$paper_id, c("a", "b"))
})

test_that("stat_check and stat_effect_size without tests give every paper its counts as 0 (M-12)", {
  p1 <- test_paper("no stats"); p1$paper_id <- "a"
  p2 <- test_paper("none"); p2$paper_id <- "b"
  pl <- paperlist(p1, p2)

  mo <- module_run(pl, "stat_check")
  expect_equal(mo$summary_table$paper_id, c("a", "b"))
  expect_equal(mo$summary_table$statcheck_found, c(0L, 0L))
  expect_equal(mo$summary_table$statcheck_errors, c(0L, 0L))
  expect_equal(mo$summary_table$statcheck_decision_errors, c(0L, 0L))

  # a list of papers gave a table without any column
  mo <- module_run(pl, "stat_effect_size")
  expect_equal(mo$summary_table$paper_id, c("a", "b"))
  expect_equal(mo$summary_table$ttests_with_es, c(0L, 0L))
  expect_equal(mo$summary_table$ttests_without_es, c(0L, 0L))
  expect_equal(mo$summary_table$Ftests_with_es, c(0L, 0L))
  expect_equal(mo$summary_table$Ftests_without_es, c(0L, 0L))

  # the same columns as for a paper with tests
  with_tests <- module_run(demopaper(), "stat_effect_size")$summary_table
  expect_equal(names(mo$summary_table), names(with_tests))
  with_tests <- module_run(demopaper(), "stat_check")$summary_table
  expect_equal(names(module_run(pl, "stat_check")$summary_table), names(with_tests))
})

test_that("stat_p_exact, stat_p_nonsig and all_p_values agree about a sentence (M-11)", {
  s <- paste("The first effect was reliable, t(134) = -2.32, p = -.13, the second too",
             "(p ≤ .001), and the third was close (p ≈ .04), unlike the fourth (p ≤ .05).")
  p <- test_paper(s)
  exact <- module_run(p, "stat_p_exact")
  all_p <- module_run(p, "all_p_values")

  # the same p-values, the negative one too
  expect_equal(sort(all_p$table$text), sort(exact$table$text))
  expect_equal(nrow(all_p$table), 4)
  expect_equal(all_p$summary_table$p_values, 4)
  expect_true(any(all_p$table$p_value < 0))

  # "p <= .001" is precise, "p <= .05" and "p ~ .04" are not
  tab <- exact$table
  expect_false(tab$imprecise[grepl("≤ .001", tab$text, fixed = TRUE)])
  expect_true(tab$imprecise[grepl("≤ .05", tab$text, fixed = TRUE)])
  expect_true(tab$imprecise[grepl("≈", tab$text, fixed = TRUE)])
  expect_equal(exact$summary_table$n_imprecise, 2)
  expect_equal(exact$summary_table$n_impossible, 1)
})

test_that("stat_p_exact: the legend forms of a table note or figure caption are not results (#736)", {
  p <- jats_736()
  m <- module_run(p, "stat_p_exact")
  tab <- m$table
  expect_equal(tab$not_a_test[tab$place == "table_note" & tab$text == "p < .01"], "marker")
  expect_equal(tab$not_a_test[tab$place == "table_note" & tab$text == "p < .05"], "legend")
  expect_equal(tab$not_a_test[tab$place == "figure_caption"], "legend")
  # the imprecise p-values: the body's "differ at p < .05" is a result there,
  # and a cell's "n.s." has no value
  expect_setequal(paste(tab$place, tab$text)[tab$imprecise %in% TRUE], c("body p < .05", "table_cell p = n.s."))
  expect_true(all(is.na(tab$not_a_test[tab$place == "table_cell"])))
  # the same words in the body are not a legend
  s <- c("Means with different subscripts differ at p < .05.", "Differences are significant at p < .05 for all.")
  q <- data.frame(paper_id = "x", text_id = 1:2, expanded = s, text = c("p < .05", "p < .05"))
  expect_equal(.p_not_test(q), c(NA_character_, NA_character_))
  q$place <- "table_note"
  expect_equal(.p_not_test(q), c("legend", "legend"))
  # the all_p_values and stat_p_nonsig tables carry the place
  expect_true("place" %in% names(module_run(p, "all_p_values")$table))
  ns <- module_run(p, "stat_p_nonsig")$table
  expect_true(all(ns$place %in% c("body", "table_cell")))
})

test_that("\"n.s.\" after a statistic is imprecise and nonsignificant (#949)", {
  paper <- test_paper("There was no interaction, F(1, 47) = 0.02, n.s.")
  mo <- module_run(paper, "stat_p_exact")
  expect_equal(mo$traffic_light, "red")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$summary_table$n_imprecise, 1)

  llm_use(FALSE)
  mo <- module_run(paper, "stat_p_nonsig")
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$n_nonsignificant, 1)

  expect_equal(nrow(module_run(paper, "all_p_values")$table), 1)
})
