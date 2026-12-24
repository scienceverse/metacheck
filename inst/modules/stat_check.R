#' StatCheck
#'
#' @description
#' Check consistency of p-values and test statistics
#'
#' @details
#' The Statcheck module runs Statcheck. Statcheck uses regular expressions to find text that matches a predefined pattern, and so identifies statistical tests reported in APA style. More information on the package can be found at <https://github.com/cran/statcheck>. The module only returns Statcheck results for t-tests and F-tests, as these are the only tests which have been validated, see <https://osf.io/preprints/psyarxiv/tcxaj_v1/>.
#'
#' Statcheck was developed by Michèle Nuijten and Sacha Epskamp.
#'
#' Statcheck considers p = 0.000 an error, as you should report p < 0.001. Furthermore, p < 0.03 is an error if the p-value was 0.031, and one should simply report exact p-values (p = 0.031). When the sentence of a test says it is one-sided ("one-tailed", "one-sided" or "directional"), a p-value that fits a one-sided test counts as consistent (statcheck's `OneTailedTxt` setting; #695). When the paper mentions a one-sided test or a directional hypothesis anywhere outside its reference list (other than to say that it had none), this holds for all its t-tests and its F-tests with 1 numerator degree of freedom whose own sentence does not say "two-tailed", and in both directions: a p-value counts as consistent when it is half the two-sided p, or 1 minus that half for an effect against the predicted direction. As "p > .05" fits the second value for every test, it counts there only when the sentence of the test says it is one-sided. A test in a sentence with a phrase such as "equivalence test", "TOST" or "two one-sided tests" is left out, as the p-value of an equivalence test does not test the difference. A test in a sentence that names a permutation test or PERMANOVA is left out as well, as its p-value is not found from the t or F distribution. An equivalence test described in other words can still be flagged. A statistic written with "<" or ">" is read as a bound, and in a sentence about equal variances an F-test's two-sided p (twice the smaller tail) counts as consistent. A p-value that is larger than the recomputed one counts as consistent when the sentence of the test names a correction for several tests or for sphericity, such as Tukey, Bonferroni, Holm or Greenhouse-Geisser (also by its epsilon, "ε = .78"). When only another sentence names one for sphericity, an F-test whose p-value it could explain is still flagged, with a note. For more information, see [StatCheck](https://statcheck.io/).
#'
#' Statcheck reads tests in APA style. The module also reads them with a capital P or a semicolon before the p-value, with a mean square error between the test and its p-value ("F(1, 28) = 7.80, MSE = 0.02, p = .009"), and with the degrees of freedom as a subscript ("F1,97 = 7.80") or after the value ("F = 11.12, df = 1/87"). The report shows these tests in APA style, next to their sentence as it is in the paper.
#'
#' This module only checks statistical results reported in the running text of the manuscript. It cannot (yet) process statistics reported only in tables.
#'
#' <validation>In a sample of 685 tests with 34 instances of inconsistent reporting, Statcheck correctly detected 34 of them, and incorrectly identified 26. Therefore 0% of true instances were missed, and 43% of detections were false positives. These figures are for Statcheck itself. They were measured before this module added its rules for one-sided tests, equivalence tests, bounds, tests of equal variances and corrected p-values, so the module's own error rates can differ. See <https://osf.io/preprints/psyarxiv/tcxaj_v1/> for more details of the validation.</validation>
#'
#'
#' @keywords results
#'
#' @references
#' Nuijten M, Epskamp S (2024). _statcheck: Extract Statistics from Articles and
#' Recompute P-Values_. R package version 1.5.0,
#' <https://CRAN.R-project.org/package=statcheck>.
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
stat_check <- function(paper, llm = llm_use()) {
  # detailed table of results ----
  # a test whose own sentence says it is one-sided is checked as one: of 29
  # flags in 149 Meta-Psychology papers, 14 were one-sided tests, and 4 of
  # them said so in their sentence (#695). stats() reads one sentence at a
  # time, so the word has to be in the test's own sentence.
  stat_table <- metacheck::stats(paper, OneTailedTxt = TRUE)

  # handle no stats
  if (nrow(stat_table) == 0) {
    ret <- list(
      # every paper of a list (U124), with its counts as 0, as a paper
      # without tests gets beside papers with tests
      summary_table = .per_paper_table(paper, statcheck_found = 0L,
                                       statcheck_errors = 0L,
                                       statcheck_decision_errors = 0L),
      table = data.frame(),
      traffic_light = "na",
      report = "No detectable t- or F-tests. StatCheck currently only detects statistics written in APA format.",
      summary_text = "No detectable t- or F-tests. StatCheck currently only detects statistics written in APA format."
    )

    return(ret)
  }

  # We only select t-tests and F-tests for now,
  # as statcheck is only validated for these tests.
  stat_filter <- (stat_table$test_type == "t") |
    (stat_table$test_type == "F")
  table <- stat_table[stat_filter, ]

  # An equivalence test (TOST) reports the p of a test against the equivalence
  # bounds, not of the difference, so statcheck's p cannot be compared with it:
  # mp20202474's two equivalence tests were flagged (#695, point 5). Nor can the
  # p of a permutation test, which is found by reordering the data
  table <- table[!grepl(paste0("\\bequivalence\\s+(?:tests?|testing|bounds?|margins?|intervals?|ranges?)\\b|\\bTOST\\b|\\btwo\\s+one[- ]sided\\s+tests?\\b|",
                               "\\bpermutation(?:al)?\\s+(?:t[- ]?)?(?:tests?|testing|(?:M?AN|ANC)OVAs?|multivariate)\\b|\\bPERMANOVAs?\\b"),
                        table$text %||% rep("", nrow(table)), ignore.case = TRUE, perl = TRUE), , drop = FALSE]
  # In a paper that says its tests are one-sided, anywhere in its text, a p that
  # fits a one-sided test in either direction is consistent (#695, point 5; see
  # .paper_says_one_sided() and .stat_one_sided_fits())
  if (nrow(table)) {
    one_sided <- .paper_says_one_sided(paper)
    in_paper <- one_sided[as.character(table$paper_id)] %in% TRUE &
      !grepl(.two_sided_words, .stat_sentence(table), ignore.case = TRUE, perl = TRUE)
    fits <- .stat_one_sided_fits(table)
    table$one_sided_fit <- table$error %in% TRUE & in_paper & fits %in% TRUE
    table$error[table$one_sided_fit] <- FALSE
    table$decision_error[table$one_sided_fit] <- FALSE
    # a statistic written with "<" or ">" is a bound, and an F-test for equal
    # variances reports a two-sided p (#695, point 6; see .stat_bound_or_variance_fits())
    table$bound_or_variance_fit <- table$error %in% TRUE & .stat_bound_or_variance_fits(table) %in% TRUE
    table$error[table$bound_or_variance_fit] <- FALSE
    table$decision_error[table$bound_or_variance_fit] <- FALSE
    # a p-value corrected for several tests or for sphericity is larger than the
    # one that statcheck computes
    table$corrected_fit <- table$error %in% TRUE & .stat_corrected_fits(table) %in% TRUE
    table$error[table$corrected_fit] <- FALSE
    table$decision_error[table$corrected_fit] <- FALSE
    # where only another sentence names the one for sphericity, the error stays,
    # with a note
    tx <- .non_ref_text_rows(paper)
    says <- tx$paper_id[grepl(.sphericity_words, tx$text, ignore.case = TRUE, perl = TRUE)]
    table$note <- ifelse(
      table$error %in% TRUE & table$paper_id %in% says & .stat_sphericity_fits(table) %in% TRUE,
      "The paper mentions a correction for sphericity. If this p-value was corrected, it is larger than the recomputed one and can be right.",
      NA)
  }

  # no validated stats
  if (nrow(table) == 0) {
    ret <- list(
      # every paper of a list (U124), with its counts as 0, as a paper
      # without tests gets beside papers with tests
      summary_table = .per_paper_table(paper, statcheck_found = 0L,
                                       statcheck_errors = 0L,
                                       statcheck_decision_errors = 0L),
      table = data.frame(),
      traffic_light = "na",
      report = "No t-tests or F-tests to check were detected.\n\nThe accuracy of StatCheck has only been validated for *t*-tests and *F*-tests. Tests in a sentence about equivalence testing or permutation tests are left out.",
      summary_text = "No t-tests or F-tests to check were detected"
    )

    return(ret)
  }

  # summary output for paperlists ----
  summary_table <- dplyr::summarise(
    table,
    statcheck_found = dplyr::n(),
    statcheck_errors = sum(error, na.rm = TRUE),
    statcheck_decision_errors = sum(decision_error, na.rm = TRUE),
    .by = paper_id
  )

  # determine the traffic light ----
  tl <- "green"
  if (any(table$error)) tl <- "red"

  if (tl == "green") {
    report <- "We detected no errors in t-tests or F-tests."
    summary_text <- report
  } else if (tl == "red") {
    n_errors <- sum(table$error, na.rm = TRUE)
    report_text <- "We detected possible errors in *t*-tests or *F*-tests: the reported p-value does not fit the test statistic and the degrees of freedom, or it is given as p = .000. We only check *t*-tests and *F*-tests, because the accuracy of StatCheck has only been validated for these tests."
    summary_text <- sprintf(
      "%d possible error%s in t-tests or F-tests",
      n_errors, ifelse(n_errors == 1, "", "s")
    )

    # report_table ----
    # Only show these columns in the HTML view (if they exist)
    errors <- table[table$error, , drop = FALSE]
    wanted <- c("raw", "computed_p", if (any(!is.na(errors$note))) "note", "section", "text")
    cols <- intersect(wanted, names(table))
    report_table <- errors[, cols, drop = FALSE]
    # a recomputed p of 0 would look like the "p = .000" that is an error
    report_table$computed_p <- ifelse(
      errors$computed_p < 0.00001, "< 0.00001",
      formatC(errors$computed_p, format = "f", digits = 5, drop0trailing = TRUE))

    # rename the labels for more clarity during checking the table
    label_map <- c(
      raw         = "Text",
      computed_p  = "Recomputed p",
      note        = "Note",
      section     = "Section",
      text        = "Sentence"
    )
    colnames(report_table) <- label_map[cols]

    guidance <- c(
      "For metascientific research on the validity of statcheck, and its usefulness to prevent statistical reporting errors, see:",
      format_ref(Nuijten2017),
      format_ref(Nuijten2024)
    )

    report <- c(
      report_text,
      scroll_table(report_table, colwidths = c("10em", NA, NA, NA)),
      collapse_section(guidance)
    )
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

## references ----
Nuijten2017 <- bibentry(
  bibtype = "Misc",
  title = "The validity of the tool \"statcheck\" in discovering statistical reporting inconsistencies",
  author = c(
    person("M. B.", "Nuijten"),
    person("M. A. L. M.", "van Assen"),
    person("C. H. J.", "Hartgerink"),
    person("S.", "Epskamp"),
    person("J. M.", "Wicherts")
  ),
  year = 2017,
  journal = "PsyArXiv",
  doi = "10.31234/osf.io/tcxaj",
  note = "Preprint"
)

Nuijten2024 <- bibentry(
  bibtype = "Article",
  title = "Implementing statcheck during peer review is related to a steep decline in statistical-reporting inconsistencies",
  author = c(
    person("M. B.", "Nuijten"),
    person("J. M.", "Wicherts")
  ),
  year = 2024,
  journal = "Advances in Methods and Practices in Psychological Science",
  volume = 7,
  number = 2,
  pages = "25152459241258945",
  doi = "10.1177/25152459241258945"
)
