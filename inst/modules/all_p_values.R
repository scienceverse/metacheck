#' List All P-Values
#'
#' @description
#' List detected p-values from text and structured tables with their document locations.
#'
#' @details
#' Note that this will not catch p-values reported like "the p-value is 0.03" because that results in a ton of false positives when papers discuss p-value thresholds. If you need to detect text like that, use `text_search()` function and a custom pattern like "\\bp(-| )?values?\\s+.{1,20}\\s+[0-9\\.]+"
#'
#' This will catch most comparators like =<>~≈≠≤≥≪≫ and most versions of scientific notation like 5.0 x 10^-2, 5.0e-2, 5E-2 or 10^-15, and a p with a correction name such as pFWE or p adj. If you find any formats that are not correctly handled by this function, please contact the author.
#'
#' The check also lists negative values written in prose, such as p = -.13. It can miss a minus sign and the associated value in a structured table.
#'
#' The module reads prose and structured tables. A cell can contain an explicit p-value or a number under a recognised p heading. For rows with `place = "table_cell"`, `text_id` points to the caption. Check the original row, column and adjustment label. One printed cell spanning several rows can produce multiple entries, and a missing caption link can hide a table.
#'
#' A value inferred from an adjusted column can appear as plain p with a missing `p_name`. Count these rows as detections. The count alone cannot establish how many distinct tests the paper reports.
#'
#' @keywords results
#'
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
all_p_values <- function(paper, llm = llm_use()) {
  # is its own function now
  p <- extract_p_values(paper)
  # p-values written with a minus ("p = -.13") are listed too, as
  # stat_p_exact lists them (M-11)
  p <- dplyr::bind_rows(p, .p_extract(paper, negative = TRUE))

  # summary_table ----
  summary_table <- dplyr::count(p, paper_id, name = "p_values")

  # traffic_light ----
  tl <- if (nrow(p)) "info" else "na"

  # summary_text ----
  summary_text <- sprintf(
    "We found %d p-value%s",
    nrow(p),
    ifelse(nrow(p) == 1, "", "s")
  )

  # report ----
  cols <- c("text", "expanded")
  report_table <- text_expand(p, paper)[, cols]
  names(report_table) <- c("Text", "Sentence")
  report_table_code <- scroll_table(report_table, colwidths = c("5em", NA))
  explan <- "This will catch most comparators like =<>~≈≠≤≥≪≫ and most versions of scientific notation like 5.0 x 10^-2, 5.0e-2, 5E-2 or 10^-15, and a p with a correction name such as pFWE or p adj. If you find any formats that are not correctly handled by this function, please contact debruine@gmail.com."
  report <- c(report_table_code, explan)

  # return a list ----
  list(
    table = p,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
