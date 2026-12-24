#' Power Analysis Check
#'
#' @description
#' This module uses regular expressions to identify paragraphs that contain a statistical power analysis. If specified by the user, it also uses a large language model (LLM) to extract information reported in power analyses, including the statistical test, sample size, alpha level, desired level of power, and magnitude and type of effect size.
#'
#' @details
#' The Power Analysis Check module uses regular expressions to identify paragraphs that contain a statistical power analysis. Without the use of an LLM, the module uses regular expressions to classify the power analysis as a-priori, sensitivity, compromise or post-hoc, or as unknown if it cannot tell the type. With the use of an LLM, it checks if the power analysis is reported with all required information. An analysis of unknown type counts as incomplete.
#'
#' The regular expressions can miss power analyses, or fail to classify them correctly. The type of power analysis is often difficult to classify, which can easily be solved by explicitly specifying the type of power analysis as 'a-priori', 'sensitivity', or 'post-hoc'. Note that 'post-hoc' or 'observed' power is rarely useful. The LLM can fail to identify information in the paper, and will not have access to information in paragraphs in the paper other than those that contain the word 'power'. This module was validated by the Metacheck team on articles in Psychological Science.
#'
#' <validation>In a sample of 128 papers with 246 instances of power statements, 203 were correctly detected (true positives), 22 were missed (false negatives) and 21 were incorrectly detected (false positives). Overall, among all instances flagged as power statements, 90.6% were correct (positive predictive value).</validation>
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
  # find potential power anlayses ----

  # select paragraphs with power/powers/powered
  # will not match e.g., powerful
  power_pattern <- "\\bpower(ed|s)?\\b"

  # words for a sensitivity analysis; "sensitivity" alone is often that of a
  # test, a person or a tooth (#715)
  sensitivity_pattern <- paste0(
    "\\bsensitivity[- ](analys|calculat|curve",
    "|to detect .{0,30}(effect|interaction|difference|\\b[dfr] ?=))",
    # e.g., sensitivity power analysis, sensitivity was calculated with G*Power
    "|\\bsensitivity[^\\w.;]+([a-z]+[^\\w.;]+){0,6}(g\\W?)?power",
    "|\\beffect( size)?s? detectable" # e.g., with 80% power
  )

  # statistical power is a number without a unit, unlike the power of a laser
  # (0.5 to 1 W), a lens (0.75 D) or a brain signal (0.5-4 Hz)
  no_unit <- paste0(
    "(?![\\d.]*(([^\\w.;]|and|or|to)+[\\d.]+)*",
    " ?([kmgn\u00b5\u03bc]?(w(atts?)?|v|hz)|dbm?|d|diopt(re|er)s?|hp)",
    "[2\u00b2]?(?![a-z0-9])(?! ?=))"
  )

  # a value of statistical power, e.g., power (1-beta) was set to at least 80%
  power_value <- paste0(
    "power(ed)?( \\([^)]{1,30}\\))?",
    "( (was|is|be|would|will|level|set|fixed|estimated?|calculated|reached|exceeded",
    "|as|at|of|to|the|study|trial|test|about|approximately|around|equal",
    "|at least|over|above|below|more than|greater than))*",
    "[^\\w.;]{0,5}(0?\\.[5-9]", no_unit, "|[0-9.]+ ?%)"
  )

  # phrases that should also be in the paragraph
  power_words <- c(
    "power analy",
    "effect size",
    "sized? effect",
    "sample[- ]size",
    "\\bg[-* ]?power", # not e.g., reducing-power
    "a[- ]?priori\\b", # not e.g., a priority
    "a[- ]?posteriori",
    "post[- ]?hoc",
    sensitivity_pattern,
    "pwr",
    "statistical power",
    "to detect",
    "achiev\\w* .{0,15}power",
    "(small|medium|large) effect",
    "(observed|retrospective) power",
    paste0("\\ba power of", no_unit), # not e.g., "beta power of"
    # only the noun, as any power can be calculated; that of a lens has the noun
    # too ("IOL power calculation")
    "(?<!lens |iol |iol\\) )power[- ](calculation|estimation)",
    # e.g., 80% power, but not an exponent ("the 0.75 power of body mass")
    "(%|(?<![0-9]|the )0?\\.[5-9][0-9]*) ((overall|study|test) )?power(ed)?\\b(?! law)",
    "(?<![0-9])0?\\.[5-9][0-9]* power level", # also "the .80 power level"
    power_value,
    paste0("(?<!threshold |thresholding )power\\s*=", no_unit)
  )

  # only keep paragraphs with a number
  # Pattern for digits, but not years
  numeric_pattern <- "\\b(?!(?:19|20)\\d{2}\\b)\\d+(?:[.,]\\d+)?\\b"

  # search for paragraphs with "power" and at least one power word
  # perl = TRUE for the power words: without it, R finds the patterns with
  # groups in groups also in some paragraphs that do not have them
  potential_power <- paper |>
    text_search(power_pattern, return = "paragraph") |>
    text_search(power_words, return = "paragraph", perl = TRUE) |>
    text_search(numeric_pattern, return = "paragraph", perl = TRUE)


  # classify paragraphs ----

  # columns to be defined by LLM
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
  if (nrow(potential_power) > 0 && llm_use()) {
    ## use LLM ----

    extraction <- .power_llm_extract(potential_power, seed)
    llm_model_used <- extraction$model
    table <- extraction$table
    llm_failed <- isTRUE(extraction$failed)
    unchecked <- extraction$unchecked

    # set up report text
    report_text <- sprintf("We used the LLM model '%s' to check the contents of %d paragraph%s that contained words suggesting they might contain power analyses.",
                           llm_model_used,
                           nrow(potential_power),
                           plural(nrow(potential_power)))
    if (!extraction$structured) {
      report_text <- c(report_text,
        "(Structured output did not work for this request; used prompt-based extraction instead.)")
    }

    # check for NAs in LLM columns; "unknown" is a missing type
    has_na <- dplyr::select(table, dplyr::any_of(llm_cols)) |>
      is.na() |>
      apply(2, any)
    has_na["power_type"] <- any(table$power_type %in% c(NA, "unknown"))

    if (nrow(table) == 0) {
      # do nothing -- handle later
    } else if (!any(has_na)) {
      # LLM found only complete power analyses
      tl <- "green"
      report_text <- c(report_text, "All essential information could be detected.")
    } else {
      # LLM found incomplete power analyses; yellow, not red, until a validation shows people agree with most of its red findings (#695, point 2)
      tl <- "yellow"

      cols_with_na <- names(has_na)[has_na]

      report_text <- c(
        report_text,
        sprintf(
          "Some essential information could not be detected: %s",
          paste(cols_with_na, collapse = ", ")
        )
      )
    }
  } else if (nrow(potential_power) > 0) {
    ## use regex ----

    # "post hoc" and the like count only when they are said of the power itself,
    # not of tests or of the study (#715)
    posthoc <- "(post[- ]?hoc|a[- ]?posteriori|retrospectively)"
    gap <- "[^\\w.,;]{1,3}"
    # up to five words of one sentence; the point in 0.89 does not end it
    words <- "(([^\\w.;]|\\.(?=\\d))+\\w+){0,5}([^\\w.;]|\\.(?=\\d))+"
    posthoc_power <- paste0(
      # e.g., post hoc (observed) power, post hoc analysis of the power,
      # retrospectively calculated power, retrospective power
      "(", posthoc, ",?(", gap, "(the|our|of|statistical|observed|achieved|[\\d.]+",
      "|(analys|assess|calculat|comput|determin|estimat|evaluat|simulat)\\w*))*",
      "|\\bretrospective( statistical| observed| achieved)?)", gap, "(g\\W?)?power\\b",
      # e.g., power was 0.89, estimated a posteriori; power in a post hoc analysis
      "|\\bpower\\b", words, posthoc, "(?=[^\\w -]|$| (analysis|and|as|at|based",
      "|by|for|from|in|is|on|to|using|was|were|with)\\b)",
      "|post[- ]?hoc sample[- ]size"
    )

    table <- dplyr::mutate(
      potential_power,
      power_type = dplyr::case_when(
        grepl("a[- ]?priori\\b", tolower(text)) ~ "apriori",
        grepl(sensitivity_pattern, tolower(text), perl = TRUE) ~ "sensitivity",
        grepl("compromise power", tolower(text)) ~ "compromise",
        grepl(posthoc_power, tolower(text), perl = TRUE) ~ "posthoc",
        TRUE ~ "unknown"
      ),
      complete = NA
    )

    tl <- "yellow"

    report_text <- "No LLM was used to assess if all information was reported, so please check for all required information manually."
  } else {
    table <- potential_power
  }

  # generate report ----

  # general guidance to insert in report later
  guidance <- c(
    "Power analyses need to contain the following information to be interpretable: the type of power analysis, the statistical test, the software used, sample size, critical alpha criterion, power level, effect size, and an effect size metric. In addition, it is recommended to make sure the power analysis is reproducible (by sharing the code, or a screenshot, of the power analysis), and to provide good arguments for why the study was designed to detect an effect of this size.",
    "For an a-priori power analysis, where the sample size is determined, reporting all information would look like:",
    "> An a priori power analysis for a two-sided independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that for a Cohen's d = 0.5, an alpha level of 0.05, and a desired power level of 80%, at least 64 participants are required in each group.",
    "For a sensitivity power analysis, this sentence would look like:",
    "> A sensitivity power analysis for a two-sided independent samples t-test, conducted using the pwr.t.test function from pwr (Champely, 2020), indicated that with 64 participants in each group, and an alpha level of 0.05, a desired power level of 80% was reached for an effect size of d = 0.5."
  )

  if (nrow(table) == 0) {
    ## no power detected ----
    tl <- "na"
    summary_text <- if (llm_failed) {
      "The LLM check for power analyses failed to run; no results could be extracted. This is not the same as finding no power analyses -- please check manually or re-run the check."
    } else {
      "No power analyses were detected."
    }
    report <- c(summary_text, collapse_section(guidance))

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

    # report tables
    table$power_id <- seq_along(table$text)

    info_table <- dplyr::select(table, power_id, dplyr::any_of(llm_cols))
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
    # without an LLM the table has a row per paragraph, which can hold
    # several power analyses
    summary_text <- if (llm_use()) sprintf(
      "We detected %d potential power %s.",
      nrow(table),
      plural(nrow(table), "analysis", "analyses")
    ) else sprintf(
      "We detected %d paragraph%s that may contain a power analysis.",
      nrow(table), plural(nrow(table))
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
      observed_power_text,
      # the whole paragraph, however long (#936)
      scroll_table(text_table, maxrows = 5, maxchars = Inf),
      collapse_section(guidance)
    )
  }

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
        "%d of %d paragraph%s could not be checked by the LLM, so power analyses in %s are not counted. Re-run the check, or check %s manually.",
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
    na_replace = c(power_n = 0, power_unchecked = 0),
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
