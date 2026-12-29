#' Marginal Significance
#'
#' @description
#' List all sentences that describe an effect as 'marginally significant'.
#'
#' @details
#' The marginal module searches for regular expressions that match a predefined pattern. The terms are based on those listed in a [blog post by Matthew Hankins](https://web.archive.org/web/20251001114321/https://mchankins.wordpress.com/2013/04/21/still-not-significant-2/). The module returns all sentences that match terms describing ‘marginally significant’ results.
#'
#' Terms such as "marginally significant", "approached significance", "nearly significant" and "non-significant trend" are always listed. Terms that often mean something else, such as "marginal effect", "a trend towards" and "tended to", are only listed when the first *p* value after them is from .05 to .10. Sentences that deny such a result ("no other effects approached significance") are not listed, and neither is "fell short of significance", which reports a non-significant result as such. "Tended to" is also not listed when the sentence says that this same result was not significant ("women tended to score higher, but this was not significant, p = .08"), because it can then simply describe the means.
#'
#' A listed sentence that gives a *p* value from .05 to .10 gets a red flag, and every other listed sentence a yellow flag (column `flag` of the table). The traffic light is red when at least one sentence has a red flag, and yellow when all flags are yellow.
#'
#' Some of the terms identified might not be problematic in some contexts, for example when a sentence is about the results of another paper, and there are ways to describe ‘marginal significance’ that are not detected by the module. It does not detect non-significant results that are presented as an effect without such a term ("the groups differed, p = .06").
#'
#' <validation>The module was run on 50,651 papers, in which it lists about 17,200 sentences in 8,300 papers. Of these sentences, 9,411 were read, and an estimated 94% of all listed sentences describe a result as marginally significant (positive predictive value, 95% CI 93% to 95%). Most of the others are about the reporting of such results in general, such as the legend of a table, or about the results of another paper. In a random sample of 600 sentences with an exact *p* value above .05 and up to .10, each from a different paper, 240 described the result as marginally significant, and the module found 231 of these (96%, 95% CI 93% to 98%). Descriptions without such a *p* value are missed more often: an estimated 8,000 sentences in these papers, about half of them with the word "trend", which often only describes a pattern in the data. In all 9,769 listed sentences that were read during the development of the module, 98% of those with a red flag (7,661 of 7,797) and 88% of those with a yellow flag (1,731 of 1,972) described a result as marginally significant. The sentences were coded by a large language model (Claude), not by people.</validation>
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
  # the terms, and the rule for sentences that deny them, are in R/mod-marginal.R
  pattern <- .marginal_pattern()
  table <- text_search(paper, pattern, perl = TRUE)
  table <- table[!.marginal_denied(table$text, pattern), , drop = FALSE]
  # red with a p value from .05 to .10 in the sentence, otherwise yellow
  table$flag <- .marginal_flag(table$text)

  # summary_table ----
  summary_table <- dplyr::count(table, paper_id, name = "marginal")

  # traffic light ----
  # no such terms: nothing to check, so "na" (not applicable), not green
  tl <- if ("red" %in% table$flag) "red" else if (nrow(table) > 0) "yellow" else "na"

  # summary_text ----
  summary_text <- if (tl == "na") {
    "No effects were described with terms related to 'marginally significant'."
  } else if (tl == "red") {
    sprintf("You described %d effect%s with terms related to 'marginally significant'.", nrow(table), ifelse(nrow(table) == 1, "", "s"))
  } else {
    sprintf("We found %d sentence%s with terms related to 'marginally significant' that should be checked.", nrow(table), ifelse(nrow(table) == 1, "", "s"))
  }


  # report ----
  if (tl == "na") {
    report <- "No effects were described with terms related to 'marginally significant'. This check can be wrong, because there are ways to describe such a result that it does not recognize. In our validation, it found 96% of the descriptions with an exact *p* value above .05 and up to .10 (231 of 240). It misses descriptions without such a *p* value more often."
  } else {
    red_text <- "You described effects with a *p* value from .05 to .10 with terms related to 'marginally significant'. If *p* values above 0.05 are interpreted as an effect, you inflate the alpha level, and increase the Type 1 error rate. If a *p* value is higher than the prespecified alpha level, it should be interpreted as a non-significant result. This check can be wrong: a sentence can also be about how such results are reported, or about the results of another paper. In our validation, 98% of such sentences did describe a result as marginally significant (7,661 of 7,797)."
    yellow_text <- "These sentences use terms related to 'marginally significant', but do not give a *p* value from .05 to .10. Please check them. This check can be wrong: a sentence can also be about how such results are reported, or about the results of another paper. In our validation, 88% of such sentences did describe a result as marginally significant (1,731 of 1,972)."

    guidance <- c(
      "For metascientific articles demonstrating the rate at which non-significant p-values are interpreted as marginally significant, see:",
      format_ref(marg_ref),
      "For the list of terms used to identifify marginally significant results, see this [blog post by Matthew Hankins](https://web.archive.org/web/20251001114321/https://mchankins.wordpress.com/2013/04/21/still-not-significant-2/)."
    )

    # the text about a flag, and the table of its sentences
    flagged <- function(flag, text) {
      rows <- table$flag %in% flag
      if (!any(rows)) return(NULL)
      report_table <- table[rows, c("text", "header"), drop = FALSE]
      names(report_table) <- c("Text", "Section Header")
      c(text, scroll_table(report_table, maxchars = 1000))
    }

    report <- c(
      flagged("red", red_text),
      flagged("yellow", yellow_text),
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
