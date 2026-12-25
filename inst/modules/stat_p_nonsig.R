#' Non-Significant P Value Check
#'
#' @description
#' This module finds sentences that report a nonsignificant p value. With a language model, it checks whether they misinterpret the result, for example by concluding that there is no effect. Without one, it lists the sentences to check.
#'
#' @details
#' The nonsignificant p-value check uses regular expressions to find p-values written with a comparison sign ("p = .20", "p > .05"), and selects those that are not reported to be smaller than or equal to 0.05. It returns these p-values, and the sentence of each one (for a p-value in a table, the caption). A p-value given in words is found when it can be no level ("the p-value was 0.14", not "a p-value of 0.20"; see `extract_p_values()`). A value above 1 is left out: it does not say whether a result is significant.
#'
#' When a large language model is used (`llm_use(TRUE)`, or `llm = TRUE` for this module), it is asked about each sentence with a nonsignificant p value, together with the next sentence. The model quotes the words that describe the result and any conclusion, and classifies the claim; fixed rules turn these answers into a verdict. Three kinds of misinterpretation are reported (column `misinterpretation_type`):
#'
#' - **nonsig_absence**: the result is read as showing that there is no effect or no difference, or that groups or conditions are the same ("the groups did not differ, p = .41"). Claims that a model fits or that an assumption holds, and claims that there is no large difference, are included.
#' - **p_no_evidence**: the result is read as no evidence or no support for a hypothesis (Lakens, 2022).
#' - **nonsig_not_found**: the study is said not to have found an effect, without the word 'significant' ("no difference was found"). This is a milder misinterpretation.
#'
#' A flagged sentence is a "clear" misinterpretation when it has no word related to significance (such as 'significant', 'statistical' or 'reliable'), and a "possible" one when it has such a word (column `certainty`): the model then had to decide which result the word belongs to, and it makes more mistakes there. The traffic light is red when there is a clear misinterpretation, yellow when there are only possible ones or when a sentence got no usable answer, and green otherwise. P values in the cells of tables are listed, but not judged. When there are more sentences than `llm_max_calls()` allows, the module lists the sentences without judging them.
#'
#' If you want to help to improve the module, reach out to the Metacheck development team.
#'
#' A p-value that only explains a symbol or a mark, in a table note ("† p < .10, * p < .05") or a figure legend ("dashed lines indicate non-significant paths (p > .05)"), is left out, as in stat_p_exact, where the column `not_a_test` says why. So is a "p value" that names a level ("variables with a p value < 0.25 were entered"). The module tries to keep results reported in table notes and figure captions. A p-value next to words that state a threshold is kept, because such sentences often report a result against that level ("not significant at the conventional threshold (p = .054)").
#'
#' This module checks the p-values in the running text of the manuscript and in the cells of its tables: a p-value written out in a cell, and the values in a column or row whose name is that of a p-value. Tables for which no caption was found are skipped.
#'
#' <validation>Validated on three hand-coded sets of papers (scienceverse/validation: 249 Psychological Science, 250 Economics and 250 MDPI papers). Of 1,783 non-significant p-values in the ground truth, version 0.4.4.3 found 1,719 (3.6% missed), and 94.8% of its 1,814 detections were in the ground truth. Some differences come from the ground truth: it lacks p-values with a correction name ("p Bonf = .061"), and counts partial eta squared written with its subscript after it ("η 2 p = .05"), "p = .05", and some table notes and figure legends ("† p < .10, *p < .05"), which this module leaves out, as non-significant p-values. These figures measure agreement with the hand-coding, which has known errors in both directions (scienceverse/validation#48). The check with a language model was compared with 924 sentences coded by a person, many of them chosen because they are difficult, using gpt-oss:120b: 89.5% were judged correctly (98% of 627 clear and 71% of 297 ambiguous sentences). Of the flags called clear 94% were right (336 of 356), and of those called possible 79% (74 of 94). About 93% of ordinary sentences are expected to be judged correctly. Other models have not been validated. See Lakens/llm_p_ci_interpretation.</validation>
#'
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @references
#' Appelbaum, M., Cooper, H., Kline, R. B., Mayo-Wilson, E., Nezu, A. M., & Rao, S. M. (2018). Journal article reporting standards for quantitative research in psychology: The APA Publications and Communications Board task force report. American Psychologist, 73(1), 3–25. https://doi.org/10.1037/amp0000191
#'
#' Lakens, D. (2022). Why P values are not measures of evidence. Trends in Ecology & Evolution, 37(4), 289–290. https://doi.org/10.1016/j.tree.2021.12.006
#'
#' Murphy, S. L., Merz, R., Reimann, L.-E., & Fernández, A. (2025). Nonsignificance misinterpreted as an effect’s absence in psychology: Prevalence and temporal analyses. Royal Society Open Science, 12(3), 242167. https://doi.org/10.1098/rsos.242167
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param seed a seed for the LLM
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`
#'
#' @returns a list
stat_p_nonsig <- function(paper, seed = 8675309, llm = llm_use()) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # detailed table of results ----
  p_values <- extract_p_values(paper)
  table <- p_values

  # Specify conditions for a significant result
  cond <- !is.na(table$p_value) &
    table$p_value <= 0.05 &
    !is.na(table$p_comp) &
    # "==" is "=" (U127); "p \u2248 0" or "p ~ .01" is significant too (#642),
    # and so is "p << .001"
    table$p_comp %in% c("<", "=", "==", "\u2264", "<=", "=<", "\u2248", "~", "\u226a", "<<")

  table$significance <- ifelse(cond, "significant", "nonsignificant")
  # A value above 1 does not say whether a result is significant: its power of
  # ten was lost ("p = 1.6 10 -5"), the statistic was copied into it ("Z =
  # 3.945, P = 3.945"), or it is no p-value (a pH). stat_p_exact lists the
  # impossible ones
  table <- subset(table, significance == "nonsignificant" & (is.na(p_value) | p_value <= 1))

  # Expand the sentences so the full sentence can be seen
  table <- text_expand(
    table,
    paper,
    expand_to = c("sentence")
  )

  # A p-value in a table note or a figure legend is not a result whose
  # interpretation can be checked ("\u2020 p < .10, * p < .05", "dashed lines
  # indicate non-significant paths (p > .05)"), nor is the level of a rule
  # ("variables with a p value < 0.25 were entered"): left out, as stat_p_exact
  # does (.p_not_test(), R/stat_helpers.R; #604, #642). A "threshold" is kept:
  # in 40 that .p_not_test() took for one, 14 were results reported against the
  # level ("significant when the categorical measure was used (p = .003) but
  # not when the continuous measure was used (p = .08)"); markers and legends
  # were results in 3 and 2 of 40.
  table$not_a_test <- .p_not_test(table)
  table <- table[is.na(table$not_a_test) | table$not_a_test == "threshold", , drop = FALSE]

  # check the interpretation with an LLM ----
  judged <- NULL    # one row per sentence, when the LLM was used
  llm_note <- NULL  # why the LLM gave no verdicts
  if (nrow(table) > 0 && llm_use()) {
    sentences <- .p_nonsig_sentences(table, p_values, paper)
    n_sentences <- nrow(sentences)
    if (n_sentences == 0) {
      judged <- sentences
    } else if (n_sentences > llm_max_calls()) {
      llm_note <- sprintf(
        "The interpretation was not checked by the LLM: this needs %d calls, but the maximum number of calls is set to %d. Set `llm_max_calls(%d)` (or higher) to allow it.",
        n_sentences, llm_max_calls(), n_sentences
      )
    } else {
      answers <- .p_nonsig_ask(sentences, seed)
      if (!is.null(answers)) judged <- .p_nonsig_verdict(answers$table)
      if (is.null(answers) || all(is.na(judged$misinterpreted))) {
        judged <- NULL
        llm_note <- "The LLM check of the interpretation failed to run, so the sentences were not checked. Please check them manually or re-run the check."
      } else {
        # the verdict about a sentence stands with each of its p values
        keys <- c("paper_id", "section_id", "paragraph_id", "text_id")
        verdict_cols <- c("misinterpreted", "certainty", "misinterpretation_type",
                          "claim_form", "quoted_claim", "explanation", "feedback")
        cells <- table$place %in% "table_cell"
        table <- dplyr::bind_rows(
          dplyr::left_join(table[!cells, ], judged[c(keys, verdict_cols)], by = keys),
          table[cells, ]
        )
      }
    }
  }

  # summary_table ----
  # must have id column as the id of each paper, one row per paper
  # further columns to be added to a master summary table
  summary_table <- dplyr::summarise(table,
    n_nonsignificant = sum(significance == "nonsignificant", na.rm = TRUE),
    .by = paper_id
  )
  if (!is.null(judged) && nrow(judged) > 0) {
    verdicts <- dplyr::summarise(judged,
      n_clear_misinterpretation = sum(certainty %in% "clear"),
      n_possible_misinterpretation = sum(certainty %in% "possible"),
      n_unchecked = sum(is.na(misinterpreted)),
      .by = paper_id
    )
    summary_table <- dplyr::left_join(summary_table, verdicts, by = "paper_id")
  }

  # traffic light ----
  # possible values: na, info, red, yellow, green, fail
  # no nonsignificant p values: nothing to check, so "na", not green
  tl <- if (sum(summary_table$n_nonsignificant) > 0) "yellow" else "na"

  if (tl == "na") {
    report <- "We detected no nonsignificant p values."
    summary_text <- report
  } else if (!is.null(judged) && nrow(judged) == 0) {
    # only in the cells of tables: no sentence that can misinterpret them
    tl <- "na"
    report <- "We detected nonsignificant p values only in the cells of tables, so there were no sentences to check."
    summary_text <- report
  } else if (!is.null(judged)) {
    n_clear <- sum(judged$certainty %in% "clear")
    n_possible <- sum(judged$certainty %in% "possible")
    n_mild <- sum(judged$misinterpretation_type %in% "nonsig_not_found")
    n_unchecked <- sum(is.na(judged$misinterpreted))

    tl <- if (n_clear > 0) "red" else if (n_possible + n_unchecked > 0) "yellow" else "green"

    found <- c(
      if (n_clear > 0) sprintf("%d clear misinterpretation%s", n_clear, plural(n_clear)),
      if (n_possible > 0) sprintf("%d possible misinterpretation%s", n_possible, plural(n_possible))
    )
    summary_text <- c(
      sprintf("We checked %d sentence%s with a nonsignificant p value, and %s.",
              nrow(judged) - n_unchecked, plural(nrow(judged) - n_unchecked),
              if (length(found) > 0) paste("found", paste(found, collapse = " and ")) else
                "none appeared to misinterpret it"),
      if (n_mild > 0) sprintf("Of these, %d %s mild: the wording ('no difference was found') could be read as saying the effect is absent.",
                              n_mild, plural(n_mild, "is", "are")),
      if (n_unchecked > 0) sprintf("The LLM gave no usable answer for %d other sentence%s; please check %s manually.",
                                   n_unchecked, plural(n_unchecked), plural(n_unchecked, "it", "them"))
    ) |> paste(collapse = " ")

    explanation <- c(
      "It is incorrect to infer that there is 'no effect', 'no difference', or that groups are 'the same' after p > 0.05. It is possible that there is a true non-zero effect, but that the study did not detect it. It is correct to say that an effect is 'not significantly' different.",
      sprintf("We used the LLM model '%s' to check %d sentence%s that report%s a nonsignificant p value.",
              answers$model, nrow(judged), plural(nrow(judged)), plural(nrow(judged), "s", "")),
      if (!answers$structured) "(The provider does not support structured outputs for this schema; used prompt-based extraction instead.)",
      "This check makes mistakes. In our validation with the model gpt-oss:120b, about 94% of the flags called 'clear misinterpretation' and 79% of those called 'possible misinterpretation' were right. Check each flagged sentence yourself. The check can miss a conclusion that follows correct wording ('did not differ significantly, so the groups were equal')."
    )

    guidance <- c(
      "For why a nonsignificant p value does not mean there is no evidence or support for a hypothesis, see:",
      format_ref(lakens2022),
      "For metascientific articles demonstrating the rate of misinterpretations of non-significant results is high, see:",
      format_ref(aczel2018),
      format_ref(murphy2025),
      "For educational material on preventing the misinterpretation of p values, see [Improving Your Statistical Inferences](https://lakens.github.io/statistical_inferences/01-pvalue.html#sec-misconception1)."
    )

    report <- c(
      explanation,
      scroll_table(.p_nonsig_report_table(judged), colwidths = c(.1, .45, .15, .3), maxrows = 10),
      collapse_section(guidance)
    ) |> paste(collapse = "\n\n")
  } else {
    summary_text <- sprintf(
      "We found %d non-significant p value%s that should be checked for appropriate interpretation.",
      nrow(table), ifelse(nrow(table) == 1, "", "s")
    )
    summary_text <- paste(c(summary_text, llm_note), collapse = " ")

    explanation <- c(
      "Meta-scientific research has shown nonsignificant p values are commonly misinterpreted. It is incorrect to infer that there is 'no effect', 'no difference', or that groups are 'the same' after p > 0.05.",
      "It is possible that there is a true non-zero effect, but that the study did not detect it. Make sure your inference acknowledges that it is possible that there is a non-zero effect. It is correct to conclude that the effect is 'not significantly' different from zero, although this just restates that p > 0.05.",
      llm_note %||% "Metacheck can check with a large language model whether these sentences interpret the p-values correctly (see `llm_use()`). It was not used here, so we recommend manually checking the sentences below for possibly misinterpreted non-significant p values."
    )

    guidance <- c(
      "For metascientific articles demonstrating the rate of misinterpretations of non-significant results is high, see:",
      format_ref(aczel2018),
      format_ref(murphy2025),
      "For educational material on preventing the misinterpretation of p values, see [Improving Your Statistical Inferences](https://lakens.github.io/statistical_inferences/01-pvalue.html#sec-misconception1)."
    )

    cols <- c("text", "expanded")
    report_table <- table[, cols]
    colnames(report_table) <- c("Text", "Sentence")

    # report text
    report <- c(
      explanation,
      scroll_table(report_table, colwidths = c(.1, .9), maxrows = 10),
      collapse_section(guidance)
    ) |> paste(collapse = "\n\n")
  }

  # return a list ----
  list(
    summary_table = summary_table,
    table = table,
    na_replace = 0,
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}


aczel2018 <- bibentry(
  bibtype = "Article",
  title = "Quantifying Support for the Null Hypothesis in Psychology: An Empirical Investigation",
  author = c(
    person("B.", "Aczel"),
    person("B.", "Palfi"),
    person("A.", "Szollosi"),
    person("M.", "Kovacs"),
    person("B.", "Szaszi"),
    person("P.", "Szecsi"),
    person("M.", "Zrubka"),
    person("Q. F.", "Gronau"),
    person("D.", "van den Bergh"),
    person("E.-J.", "Wagenmakers")
  ),
  journal = "Advances in Methods and Practices in Psychological Science",
  year = 2018,
  volume = 1,
  number = 3,
  pages = "357--366",
  doi = "10.1177/2515245918773742"
)

murphy2025 <- bibentry(
  bibtype = "Article",
  title = "Nonsignificance misinterpreted as an effect’s absence in psychology: Prevalence and temporal analyses",
  author = c(
    person("S. L.", "Murphy"),
    person("R.", "Merz"),
    person("L.-E.", "Reimann"),
    person("A.", "Fernández")
  ),
  journal = "Royal Society Open Science",
  year = 2025,
  volume = 12,
  number = 3,
  pages = "242167",
  doi = "10.1098/rsos.242167"
)

lakens2022 <- bibentry(
  bibtype = "Article",
  title = "Why P values are not measures of evidence",
  author = person("D.", "Lakens"),
  journal = "Trends in Ecology & Evolution",
  year = 2022,
  volume = 37,
  number = 4,
  pages = "289--290",
  doi = "10.1016/j.tree.2021.12.006"
)
