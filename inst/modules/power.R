#' Power Analysis Check
#'
#' @description
#' This module searches for paragraphs in which the authors set out a statistical power analysis for their own study, and reads the type of power analysis, the alpha level, the power, the sample size, the effect size and its measure, the statistical test and the software from the text. If specified by the user, it also uses a large language model (LLM) to decide which paragraphs set out a power analysis, and to read the values that the rules could not read.
#'
#' @details
#' A power analysis is counted where the authors set it out for their own study: an a-priori, sensitivity or post-hoc power analysis, also when some of its values are missing or are given elsewhere (a supplement, a preregistration, an earlier study of the same paper). Not counted are later references to the power analysis (in the Results or Discussion, in the caption of a table or figure), remarks about power without a calculation, the power of other people's studies, and power in papers about statistical methods or in teaching examples.
#'
#' The Power Analysis Check module gives each paragraph points for words that occur in reports of power analyses (a power value next to the word 'power', 'power analysis', 'to detect', a sample size, software such as G*Power), and takes points away for words that point to something else (physical power, the power of an original study, teaching text). The caption or note of a table or figure is never counted. Without an LLM, paragraphs with 8 points or more are reported.
#'
#' With an LLM, the model classifies each paragraph with 3 points or more: whose study the power is about (the authors' own study, other studies, a methods paper or example), and what the paragraph does (it sets the power analysis out, refers back to it, or only remarks on power). A paragraph is reported when it sets out a power analysis of the authors' own study. Before the paragraph the model reads its heading and a few facts about the manuscript that are counted by rules: the title, the number of p-values and test results, how often the text speaks of participants and of simulations, how many separate studies the headings name, and the study the paragraph is in. A paragraph in the Method section whose wording leaves no doubt (10 points or more, a type that the rules can read, and at least two of the values) is reported whatever the model answers. The model is then asked for the values of the reported paragraphs.
#'
#' The values are read from the text by rules where the wording leaves no doubt. The alpha level and the software always come from the rules. With an LLM, the model's answer is used for the type, the power and the sample size where the rules give none, and for the effect size, its measure and the statistical test, where the rules only fill in what the model did not give. The sample size, alpha level, power and effect size are text columns: a paragraph that gives several values of one kind that cannot be told apart ('a power of .78 for Study 1, .75 for Study 2') gets all of them ('0.78, 0.75'), and `as.numeric()` gives the number of a single value. Without an LLM, a paragraph is parted into several power analyses when a later sentence names another type, gives the sample that was obtained, or announces a further analysis. A power analysis for which the sample size was derived is 'a-priori'. A power analysis for a sample size that was already fixed is a 'sensitivity' analysis, whether it reports the effect size that can be detected or the power for an assumed effect size. Only power for the effect size that the study itself observed is 'post-hoc', which is rarely useful. A statement that only gives a sample size and the power it provides cannot be classified, and the module asks the authors to state the type.
#'
#' In a paper with separate studies or experiments, the table names the study that each power analysis belongs to, from the headings of the paper, and the report names the studies in whose text no power analysis was found (`power_studies` and `power_studies_without` in the summary table). When no power analysis is found and the paper states that none was performed, the module reports that statement.
#'
#' The module can miss power analyses, report text that is not a power analysis, or read a value wrongly. The LLM sees one paragraph at a time, not the rest of the paper.
#'
#' <validation>On 500 paragraphs from 7 collections of articles and preprints that were not used to build the module, weighted by how often such paragraphs occur: with an LLM (gpt-oss:120b), 94% of the reported paragraphs set out a power analysis (12 of 209 did not) and 97% of the power analyses were found (197 of 204); without an LLM, 90% and 88%. Whether a paragraph sets out a power analysis was judged by automated readers, with instructions that agreed with the coding of 60 paragraphs by one of the authors in 93%. In paragraphs with one power analysis, the rules were right in 401 of the 441 types they named (91%). The reading of the values was last checked on 169 reported paragraphs with one power analysis, from 745 papers that were not used to write the rules (psychology, neuroscience and sport science journals, and preprints). There the module with an LLM gave the same value as an automated reader for 130 of 161 types (81%), 84 of 93 alpha levels (90%), 144 of 148 power values (97%), 134 of 148 sample sizes (91%), 124 of 128 effect sizes (97%), 75 of 76 effect size measures (99%) and 46 of the 51 statistical tests that the paragraph names (90%), and named the same software in 105 of 111 paragraphs. Without an LLM the rules gave the same value for 122 types (76%), 83 alpha levels (89%), 125 power values (84%), 86 sample sizes (58%), 95 effect sizes (74%), 61 measures (80%) and 39 tests (76%); where the rules give no single value the module shows none, or all the values the paragraph gives, and they gave a value other than the reader's for 16 types, 1 alpha level, 1 power value, 4 sample sizes, 3 effect sizes, 1 measure and 1 test. On the paragraphs that were used to write the rules these shares are higher (the sample size without an LLM: 83% instead of 58%), so only figures from unused papers are given here. In 75 papers with several studies, automated readers found no power analysis either in 109 of the 116 studies in whose text the module found none (94%).</validation>
#'
#' @keywords method
#'
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#' @author Daniel Lakens (\email{d.lakens@tue.nl})
#' @author Cristian Mesquida (\email{c.mesquida.caldentey@tue.nl})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param seed a seed for the LLM
#' @param llm whether this check may use the language model (TRUE or FALSE). The default copies the global setting `llm_use()`; give TRUE or FALSE to set it for this check only. A check that this check starts itself gets the same value
#'
#' @returns a list
power <- function(paper, seed = 8675309, llm = llm_use()) {
  # find potential power analyses ----

  # paragraphs that may be about a power analysis, with the points that their
  # wording gives them (see .power_points() in R/mod-power.R)
  potential_power <- text_search(paper, .power_wide_pattern(),
                                 return = "paragraph", perl = TRUE)
  potential_power$points <- .power_points(potential_power$text,
                                          potential_power$header)

  # With 3 points or more a paragraph is worth asking the model about: this
  # keeps 98% of the reported power analyses. With 8 points or more the
  # wording alone says that it reports one (right in 94%), so such a
  # paragraph is kept without the model, and also when the model finds none.
  points_ask <- 3
  points_sure <- 8

  # classify paragraphs ----

  # columns of a power analysis
  llm_cols <- c(
    "power_type", # also defined by regex
    "statistical_test",
    "sample_size",
    "alpha_level",
    "power",
    "effect_size",
    "effect_size_metric",
    "software"
  )

  llm_failed <- FALSE
  unchecked <- NULL   # paragraphs the LLM could not check, per paper (#475)
  candidates <- potential_power   # every paragraph found, whatever its points
  not_own <- character(0)         # paragraphs that the model says are not about the study itself
  # the caption or note of a table or figure never sets out a power analysis
  potential_power <- potential_power[!.power_is_caption(potential_power$text,
                                                        potential_power$header), , drop = FALSE]
  if (llm_use()) {
    potential_power <- potential_power[potential_power$points >= points_ask, , drop = FALSE]
  } else {
    potential_power <- potential_power[potential_power$points >= points_sure, , drop = FALSE]
  }

  if (nrow(potential_power) > 0 && llm_use()) {
    ## use LLM ----

    # First the model classifies each paragraph: whose study the power is
    # about, and whether the paragraph sets the power analysis out or only
    # refers to it. The verdict follows from its answers by rule (see
    # "classification" in R/mod-power.R). Then the values are read, only in
    # the paragraphs that report a power analysis.
    known <- .power_facts(paper, potential_power)
    potential_power$study <- known$study
    classified <- .power_classify(potential_power, known$facts, seed)

    if (is.null(classified)) {
      # no paragraph got an answer: the check is reported as failed
      llm_failed <- TRUE
      llm_model_used <- llm_model()
      structured <- TRUE
      unchecked <- .power_unchecked(potential_power, rep(TRUE, nrow(potential_power)))
      table <- .power_apply_rules(potential_power[0, , drop = FALSE])
    } else {
      llm_model_used <- classified$model
      structured <- classified$structured
      checked <- classified$table
      checked$verdict <- .power_verdict(checked, points_sure)
      unchecked <- .power_unchecked(checked, checked$unanswered)
      not_own <- .power_key(checked)[checked$whose_study %in% c("other_studies", "methods_or_example")]
      checked$unanswered <- NULL
      reported <- checked[!is.na(checked$verdict), , drop = FALSE]

      # read the values, where the model classified the paragraph
      to_read <- reported[!reported$verdict %in% "unchecked", , drop = FALSE]
      if (nrow(to_read) > 0) {
        extraction <- .power_llm_extract(to_read, seed)
        structured <- structured && extraction$structured
        # the rules' answers go before the model's where the rules give one
        table <- .power_apply_rules(extraction$table)
        # a paragraph whose values the model could not read is still reported
        # (below, with what the rules read), and counted as not checked
        unchecked <- dplyr::bind_rows(unchecked, extraction$unchecked) |>
          dplyr::summarise(power_unchecked = sum(power_unchecked), .by = paper_id)
      } else {
        table <- .power_apply_rules(reported[0, , drop = FALSE])
      }

      # A paragraph that reports a power analysis for which the second call
      # gave no values (it found none to read, or failed), and a paragraph
      # that the model could not classify while its wording says that it
      # reports one: kept, with what the rules read.
      rest <- reported[!.power_key(reported) %in% .power_key(table), , drop = FALSE]
      if (nrow(rest) > 0) {
        add <- .power_rules_table(rest)
        # a column in which the model gave no value at all is logical (all NA),
        # which cannot be joined to the same column with values
        for (col in intersect(names(table), names(add))) {
          if (is.logical(table[[col]]) && all(is.na(table[[col]]))) {
            storage.mode(table[[col]]) <- typeof(add[[col]])
          } else if (is.logical(add[[col]]) && all(is.na(add[[col]]))) {
            storage.mode(add[[col]]) <- typeof(table[[col]])
          }
        }
        # the four values are text in both (.power_value_text())
        for (col in intersect(c("sample_size", "alpha_level", "power", "effect_size"), names(table))) {
          table[[col]] <- .power_value_text(table[[col]])
        }
        table <- dplyr::bind_rows(table, add)
      }
    }

    # complete: every value is there, the type is known, and it is clear
    # what the sample size is
    for (col in setdiff(llm_cols, names(table))) table[[col]] <- rep(NA, nrow(table))
    table$complete <- !unname(apply(is.na(table[llm_cols]), 1, any)) &
      !table$power_type %in% "unknown" & !table$sample_size_is %in% "unclear"

    # set up report text
    report_text <- sprintf("We searched for paragraphs whose wording suggests a power analysis, and used the LLM model '%s' to check %d paragraph%s: whether the paragraph sets out a power analysis of the study itself, and not one of other studies, an example, or a later reference to the power analysis. The type of power analysis, the alpha level, the power, the sample size and the software were read from the text by rules where the wording left no doubt, and by the model otherwise.",
                           llm_model_used,
                           nrow(potential_power),
                           plural(nrow(potential_power)))
    if (!structured) {
      report_text <- c(report_text,
        "(The provider does not support structured outputs for this schema; used prompt-based extraction instead.)")
    }

    # check for NAs in LLM columns
    has_na <- dplyr::select(table, dplyr::any_of(llm_cols)) |>
      is.na() |>
      apply(2, any)

    if (nrow(table) == 0) {
      # do nothing -- handle later
    } else if (all(table$complete)) {
      # only complete power analyses
      tl <- "green"
      report_text <- c(report_text, "All essential information could be detected.")
    } else {
      # incomplete power analyses; yellow, not red, until a validation shows people agree with most of its red findings (#695, point 2)
      tl <- "yellow"

      cols_with_na <- names(has_na)[has_na]

      if (length(cols_with_na) > 0) {
        report_text <- c(
          report_text,
          sprintf(
            "Some essential information could not be detected: %s",
            paste(cols_with_na, collapse = ", ")
          )
        )
      }
    }
  } else if (nrow(potential_power) > 0) {
    ## use regex ----

    table <- .power_rules_table(potential_power)

    tl <- "yellow"

    report_text <- "You chose to not use an LLM, so the power analyses were found from their wording alone, and the type of power analysis, the alpha level, the power, the sample size and the software were read from the text by rules. A value that is missing below may be in the paper in words that the rules do not read, so please check for all required information manually. The statistical test, the effect size and its measure are read where the paragraph states one in plain words. Where a paragraph sets out more than one power analysis in separate sentences, each is listed; where it gives several values of one kind in one sentence, all of them are shown."
  } else {
    table <- potential_power
  }

  # a statement that no power analysis was done ----
  # Only in a paper for which no power analysis is reported, and not in a
  # paragraph that the model says is about other studies or is teaching text.
  none_stated <- candidates[.power_none_stated(candidates$text), , drop = FALSE]
  none_stated <- none_stated[!none_stated$paper_id %in% table$paper_id &
                               !.power_key(none_stated) %in% not_own, , drop = FALSE]
  if (llm_failed) none_stated <- none_stated[0, , drop = FALSE]

  # generate report ----

  # general guidance to insert in report later
  guidance <- c(
    "Power analyses need to contain the following information to be interpretable: the type of power analysis, the statistical test, the software used, sample size, critical alpha criterion, power level, effect size, and an effect size metric. In addition, it is recommended to make sure the power analysis is reproducible (by sharing the code, or a screenshot, of the power analysis), and to provide good arguments for why the study was designed to detect an effect of this size.",
    "For an a-priori power analysis, where the sample size is determined, reporting all information would look like:",
    "> An a priori power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, an alpha level of 0.05, and a desired power level of 80% required at least 64 participants in each group.",
    "For a sensitivity power analysis, this sentence would look like:",
    "> A sensitivity power analysis for an independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that with 64 participants in each group, and an alpha level of 0.05, a desired power level of 80% was reached for an effect size of d = 0.5."
  )

  if (nrow(table) == 0) {
    ## no power detected ----
    tl <- "na"
    summary_text <- if (llm_failed) {
      "The LLM check for power analyses failed to run; no results could be extracted. This is not the same as finding no power analyses -- please check manually or re-run the check."
    } else if (nrow(none_stated) > 0) {
      "No power analyses were detected. The manuscript states that no power analysis was performed."
    } else {
      "No power analyses were detected."
    }
    report <- c(summary_text, collapse_section(guidance))
    if (nrow(none_stated) > 0) {
      tl <- "info"
      report <- c(
        summary_text,
        "Not every study needs an a-priori power analysis, but readers do need to know how the sample size was decided, and which effect sizes the study could detect. Consider reporting a sensitivity power analysis for the sample that was collected, and comparing the effect size that could be detected with a [smallest effect size of interest](https://lakens.github.io/statistical_inferences/09-equivalencetest.html#sec-sesoi). Other ways to justify a sample size are described in this [chapter on sample size justification](https://lakens.github.io/statistical_inferences/08-samplesizejustification.html).",
        # the paragraphs, with the words that say so in bold
        scroll_table(
          data.frame(text = gsub(paste0("(", .power_none_pattern(), ")"), "<strong>\\1</strong>",
                                 unique(none_stated$text), perl = TRUE, ignore.case = TRUE)),
          maxrows = 5, maxchars = 10000),
        collapse_section(guidance)
      )
    }

    # no rows for an empty paper or list ("replacement has 1 row", U79)
    summary_table <- .per_paper_table(paper, power_n = 0,
                                      power_complete = NA_integer_)
  } else {
    ## power detected ----
    # check for observed power and add text/type
    observed_power_text <- ifelse(
      any(table$power_type == "posthoc"),
      observed_power_text <- "You reported a power analysis that has been classified as 'post-hoc'. Calculating observed power is [almost never useful](https://lakens.github.io/statistical_inferences/08-samplesizejustification.html#sec-posthocpower). If you actually performed a sensitivity power analysis, label it as such explicitly.",
      ""
    )

    # advice that depends on what was found ----
    advice <- character()
    n_grey <- sum(table$type_unclear %in% TRUE)
    if (n_grey > 0) {
      advice <- c(advice, sprintf(
        "For %d power %s we could not tell the type: the statement gives a sample size and the power it provides, but not whether the sample size was derived from the power analysis (a-priori) or was already fixed when the power was computed (sensitivity). Please state which of the two it is.",
        n_grey, plural(n_grey, "analysis", "analyses")))
    }
    n_unknown <- sum(table$power_type %in% "unknown" & !table$type_unclear %in% TRUE)
    if (n_unknown > 0) {
      advice <- c(advice, sprintf(
        "For %d power %s we could not tell the type. This is easily solved by stating explicitly whether the power analysis is 'a-priori' or a 'sensitivity' analysis.",
        n_unknown, plural(n_unknown, "analysis", "analyses")))
    }
    n_unclear <- sum(table$sample_size_is %in% "unclear")
    if (n_unclear > 0) {
      advice <- c(advice, sprintf(
        "For %d power %s we could not tell whether the sample size is the total sample size or the sample size per group. Please clarify this.",
        n_unclear, plural(n_unclear, "analysis", "analyses")))
    }
    if (any(table$power_type %in% "sensitivity")) {
      advice <- c(advice, "You reported a sensitivity power analysis. The effect size that a study can detect is most informative when it is compared with a [smallest effect size of interest](https://lakens.github.io/statistical_inferences/09-equivalencetest.html#sec-sesoi): explain which effect sizes would be large enough to matter, and whether the study could detect them.")
    }

    # report tables
    table$power_id <- seq_along(table$text)

    info_cols <- append(llm_cols, "sample_size_is", after = match("sample_size", llm_cols))
    # the study each power analysis is in (known already when the model was
    # asked), and the studies of the paper without a power analysis
    if (!"study" %in% names(table)) table$study <- .power_facts(paper, table)$study
    per_study <- .power_per_study(paper, table)
    # the study a power analysis belongs to, in a paper with separate studies
    if ("study" %in% names(table) && any(!is.na(table$study))) {
      info_cols <- c("study", info_cols)
    }
    info_table <- dplyr::select(table, power_id, dplyr::any_of(info_cols))
    if ("study" %in% names(info_table)) info_table$study <- .study_label(info_table$study)
    text_table <- table |>
      dplyr::summarise(
        power_id = paste(power_id, collapse = ";"),
        .by = text
      ) |>
      dplyr::select(power_id, text)

    if (nrow(table) == 1) {
      # power_id not needed for a single power analysis
      info_table$power_id <- NULL
      text_table$power_id <- NULL
    }

    # highlight important terms in text
    highlighted_terms <- c(
      "power",
      "a[- ]?priori",
      "sensitivity",
      "a[- ]?posteriori",
      "post[- ]?hoc",
      "observed power",
      "retrospective power"
    )
    text_table$text <- highlighted_terms |>
      paste(collapse = "|") |>
      paste0("(", x = _, ")") |>
      gsub("<strong>\\1</strong>", text_table$text, ignore.case = TRUE)

    # summary_text ----
    summary_text <- sprintf(
      "We detected %d potential power %s.",
      nrow(table),
      plural(nrow(table), "analysis", "analyses")
    )

    # summary_table ----
    summary_table <- dplyr::summarise(
      table,
      power_n = dplyr::n(),
      power_complete = sum(complete),
      # exclude power_type
      dplyr::across(dplyr::any_of(llm_cols[-1]),
                    \(x) sum(!is.na(x)),
                    .names = "power_{.col}"
      ),
      .by = paper_id
    )

    # report ----
    report <- c(
      report_text,
      scroll_table(info_table, maxrows = 5),
      .power_per_study_text(per_study),
      observed_power_text,
      advice,
      # the full paragraphs (#936)
      scroll_table(text_table, maxrows = 5, maxchars = 10000),
      collapse_section(guidance)
    )
  }

  # the number of separate studies, and of studies without a power analysis,
  # in papers with several studies and a reported power analysis
  summary_table$power_studies <- NA_integer_
  summary_table$power_studies_without <- NA_integer_
  if (nrow(table) > 0) {
    at <- match(summary_table$paper_id, per_study$paper_id)
    summary_table$power_studies <- per_study$power_studies[at]
    summary_table$power_studies_without <- per_study$power_studies_without[at]
  }

  # papers that say that no power analysis was done, and report none
  summary_table$power_none_stated <- as.integer(summary_table$paper_id %in% none_stated$paper_id)

  # paragraphs the LLM could not check ----
  # Reported rather than dropped without a word (#475): a power analysis in
  # such a paragraph is not counted, so the counts above are too low. When
  # every paragraph failed, the summary already says the check failed.
  # power_unchecked lets a corpus run find these papers and re-run them.
  if (!is.null(unchecked)) {
    # full_join: a paper whose every paragraph failed has no other row here
    summary_table <- dplyr::full_join(summary_table, unchecked, by = "paper_id")
    summary_table$power_unchecked[is.na(summary_table$power_unchecked)] <- 0L
    n_unchecked <- sum(unchecked$power_unchecked)
    if (n_unchecked > 0 && !llm_failed) {
      msg <- sprintf(
        "%d of %d paragraph%s could not be checked by the LLM. A power analysis in %s is only counted when the wording alone leaves no doubt, and then without its statistical test and effect size. Re-run the check, or check %s manually.",
        n_unchecked, nrow(potential_power), plural(nrow(potential_power)),
        plural(n_unchecked, "it", "them"), plural(n_unchecked, "it", "them"))
      summary_text <- paste(summary_text, msg)
      report <- c(msg, report)
      if (tl %in% c("green", "na")) tl <- "yellow"
    }
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = c(power_n = 0, power_unchecked = 0, power_none_stated = 0),
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
