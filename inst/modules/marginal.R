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
#' Some of the terms identified might not be problematic in some contexts, for example when a sentence is about the results of another paper, and there are ways to describe ‘marginal significance’ that are not detected by the module. It does not detect non-significant results that are presented as an effect without such a term ("the groups differed, p = .06").
#'
#' <validation>The module was run on 50,651 papers, in which it lists about 17,200 sentences in 8,300 papers. Of these sentences, 9,411 were read, and an estimated 94% of all listed sentences describe a result as marginally significant (positive predictive value, 95% CI 93% to 95%). Most of the others are about the reporting of such results in general, such as the legend of a table, or about the results of another paper. In a random sample of 600 sentences with an exact *p* value above .05 and up to .10, each from a different paper, 240 described the result as marginally significant, and the module found 231 of these (96%, 95% CI 93% to 98%). Descriptions without such a *p* value are missed more often: an estimated 8,000 sentences in these papers, about half of them with the word "trend", which often only describes a pattern in the data. The sentences were coded by a large language model (Claude), not by people.</validation>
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

  # summary_table ----
  summary_table <- dplyr::count(table, paper_id, name = "marginal")

  # traffic light ----
  # no such terms: nothing to check, so "na" (not applicable), not green
  tl <- ifelse(nrow(table), "red", "na")

  # summary_text ----
  summary_text <- if (tl == "na") {
    "No effects were described with terms related to 'marginally significant'."
  } else {
    sprintf("You described %d effect%s with terms related to 'marginally significant'.", nrow(table), ifelse(nrow(table) == 1, "", "s"))
  }


  # report ----
  if (tl == "na") {
    report <- "No effects were described with terms related to 'marginally significant'."
  } else if (tl == "red") {
    report_text <- "You described effects with terms related to 'marginally significant'. If *p* values above 0.05 are interpreted as an effect, you inflate the alpha level, and increase the Type 1 error rate. If a *p* value is higher than the prespecified alpha level, it should be interpreted as a non-significant result."

    guidance <- c(
      "For metascientific articles demonstrating the rate at which non-significant p-values are interpreted as marginally significant, see:",
      format_ref(marg_ref),
      "For the list of terms used to identifify marginally significant results, see this [blog post by Matthew Hankins](https://web.archive.org/web/20251001114321/https://mchankins.wordpress.com/2013/04/21/still-not-significant-2/)."
    )

    cols <- c("text", "header")
    report_table <- table[, cols, drop = FALSE]
    names(report_table) <- c("Text", "Section Header")

    report <- c(
      report_text,
      scroll_table(report_table, maxchars = 1000),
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
