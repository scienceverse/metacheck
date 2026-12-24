#' Marginal Significance
#'
#' @description
#' List all sentences that describe an effect as 'marginally significant'.
#'
#' @details
#' The marginal module searches for sentences that match a predefined pattern (a regular expression). The list of terms is a subset of those listed in a [blog post by Matthew Hankins](https://web.archive.org/web/20251001114321/https://mchankins.wordpress.com/2013/04/21/still-not-significant-2/). The module returns all sentences that match terms describing ‘marginally significant’ results.
#'
#' "Marginally" with another word ("marginally better") is found only when the first p-value after it in its part of the sentence is one from .05 to .10, and not when the sentence calls the result not significant before that p-value. "Trend-level" is found before "significant" and before words such as "effect" or "association". Statements that say the opposite are left out: a term right after "no", "not", "not even" or "never" ("did not approach significance"), and "none of the effects approached significance".
#'
#' Some of the terms identified might not be problematic in some contexts, and there are ways to describe ‘marginal significance’ that are not detected by the module.
#'
#' <validation>In a sample of 51 papers with 87 statements, this module correctly identified 38 statements (true positives) and incorrectly flagged 22 statements (false positives). It failed to detect 27 statements. Thus, among all statements flagged by the module, 63% were genuine cases (positive predictive value). However, the module missed 42% of all true statements (false negative rate). This validation was made with an earlier, looser pattern; the pattern now requires "significant" or "significance" to follow the trigger word closely (#695), except in the forms with "marginally" and "trend-level" named above, which are newer than the validation.</validation>
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
marginal <- function(paper, llm = llm_use()) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # table ----
  # "significan..." has to follow the trigger word closely (#695, point 9): the
  # pattern allowed up to five words between them, so "approach is a significant
  # contribution", "almost certainly significant", "trends were significant" and
  # "margins had significantly" were found. Compared on 16 corpora (15,685 papers
  # across disciplines), this pattern leaves out 243 sentences, all but about 5
  # not about a nearly significant result, and finds 71 more ("marginally
  # non-significant", "trend-level significance"), which the hyphen hid. Four more
  # corpora gave the same picture, and two forms found there were added.
  # Right after "not", "not even" and the like the words say the opposite: "did
  # not approach significance", "no trend toward significance". So they do with
  # "no", "none" or "neither" as the subject and no other verb between: "none of
  # the effects approached significance", not "no effect was found, but age
  # approached significance".
  stat <- "(?:statistical(?:ly)?\\s+)?"
  p <- paste0("\\b", .p_word, "\\s*")
  pattern <- paste0(
    "\\b(?:no|none|neither)\\b(?=.{1,200}?\\bapproach)",
    "(?:(?!\\b(?:but|while|whereas|although|though|however|was|were|is|are|had|has|have|and\\s+(?:the|an?))\\b)",
    "(?:[^.;]|\\.\\d))+?",
    "\\bapproach(?:ed|es|ing)?\\s+", stat, "significance\\b(*SKIP)(*FAIL)|",
    "(?<!\\bnot\\s|\\bnot\\seven\\s|\\bnot\\squite\\s|\\bnever\\s|n['\u2019]t\\s|\\bno\\s)(?:",
    "(?<!sub)marginal(?:ly)?\\s+(?:(?:above\\s+the\\s+threshold\\s+for|failed\\s+to\\s+(?:be|reach)|",
    "and\\s+probably\\s+not|short\\s+of|or\\s+not|or\\s+non-?|but\\s+not|and\\s+not|above|below|over|",
    "under|outside|not)\\s*)?(?:the\\s+)?(?:levels?\\s+of\\s+)?", stat, "(?:non-?)?significan\\w*|",
    # "marginally better (p = .07)": without a p-value from .05 to .10 the words
    # often stand for a small but significant effect. "The marginally employed"
    # are a group of people
    "\\bmarginally\\b(?!\\s+(?:employed|housed|attached)\\b)(?=.{1,150}?", p, "[=<])",
    "(?:(?!", p, "[=<>]|\\b(?:not|non-?|in)\\s*", stat, "significan)(?:[^.;]|\\.\\d))+?",
    p, "(?:=\\s*0?\\.(?:0[5-9]\\d*|10*\\b)|<\\s*0?\\.10*\\b)|",
    "\\btrend(?:s|ed|ing)?\\s+(?:towards?|to)\\s+(?:a\\s+)?", stat, "significan\\w*|",
    "\\btendenc(?:y|ies)\\s+(?:towards?|to)\\s+(?:a\\s+)?", stat, "significan(?:t|ce)\\b|",
    "\\b(?:a|the)\\s+trend\\s+(?:of|for)\\s+", stat, "significan\\w*|",
    "\\btrend(?:-|\\s)?level\\s+(?:", stat, "significan\\w*|(?:associations?|effects?|differences?|interactions?|",
    "increases?|decreases?|reductions?|correlations?|relationships?)\\b)|\\btrending\\s+(?:towards?\\s+)?", stat, "significan\\w*|",
    "\\bapproach(?:ed|ing)\\s+(?:a\\s+|the\\s+)?(?:(?:conventional|nominal|genome-?wide|traditional)\\s+)?",
    "(?:levels?\\s+of\\s+)?", stat, "significan\\w*|",
    "\\bapproach(?:es)?\\s+", stat, "significance\\b(?!\\s+test)|",
    "\\bborderline\\s+(?:of\\s+)?(?:the\\s+)?", stat, "(?:non-?)?significan\\w*|",
    "\\bborder(?:ed|ing)?\\s+(?:on|at|of|to)\\s+(?:the\\s+)?(?:level\\s+of\\s+)?", stat, "significan\\w*|",
    "\\bborder(?:ed|ing)\\s+", stat, "significance\\b|",
    "\\bjust\\s+(?:missed|short\\s+of|failed\\s+to\\s+reach)\\s+", stat, "significance\\b|",
    "\\b(?:almost|nearly)\\s+(?:reach(?:ed|ing)?\\s+|achiev(?:ed|ing)\\s+|attain(?:ed|ing)\\s+)?", stat, "significan\\w*|",
    "\\bclose\\s+to\\s+(?:reaching\\s+|achieving\\s+|being\\s+|be\\s+)?(?:the\\s+)?", stat, "significan\\w*)")
  # "signifcant" is a common typing error
  pattern <- gsub("significan", "signifi?can", pattern, fixed = TRUE)
  table <- text_search(paper, pattern, perl = TRUE)

  # summary_table ----
  summary_table <- dplyr::count(table, paper_id, name = "marginal")

  # traffic light ----
  # no such terms: nothing to check, so "na" (not applicable), not green
  tl <- ifelse(nrow(table), "red", "na")

  # summary_text ----
  summary_text <- if (tl == "na") {
    "We found no terms related to 'marginally significant'."
  } else {
    sprintf("We found %d sentence%s with terms related to 'marginally significant'.", nrow(table), ifelse(nrow(table) == 1, "", "s"))
  }


  # report ----
  if (tl == "na") {
    report <- "We found no terms related to 'marginally significant'."
  } else if (tl == "red") {
    report_text <- "You used terms related to 'marginally significant'. If *p* values above the alpha level are interpreted as an effect, the Type 1 error rate increases. If a *p* value is higher than the prespecified alpha level, it should be interpreted as a non-significant result."

    guidance <- c(
      "For a metascientific article demonstrating the rate at which non-significant p-values are interpreted as marginally significant, see:",
      format_ref(marg_ref),
      "The terms this module searches for are based on the longer list in this [blog post by Matthew Hankins](https://web.archive.org/web/20251001114321/https://mchankins.wordpress.com/2013/04/21/still-not-significant-2/)."
    )

    cols <- c("text", "header")
    report_table <- table[, cols, drop = FALSE]
    names(report_table) <- c("Text", "Section Header")

    report <- c(
      report_text,
      scroll_table(report_table),
      collapse_section(guidance)
    )
  }

  # return list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

marg_ref <- bibentry(
  bibtype = "Article",
  title = "The Prevalence of Marginally Significant Results in Psychology Over Time",
  # person() objects: as one string, R's formatter re-parsed the names into
  # "van Assen, M. MAL, Hartgerink &amp;, J. CH" (U3)
  author = c(person(given = "A.", family = "Olsson-Collentine"),
             person(given = c("M.", "A.", "L.", "M."), family = "van Assen"),
             person(given = c("C.", "H.", "J."), family = "Hartgerink")),
  year = "2019",
  journal = "Psychological Science",
  volume = 30,
  issue = 4,
  pages = "576--586",
  doi = "10.1177/0956797619830326"
)
