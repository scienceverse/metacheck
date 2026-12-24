#' List All P-Values
#'
#' @description
#' List all p-values in the text, returning the matched text (e.g., 'p = 0.04') and document location in a table.
#'
#' @details
#' A p-value given in words is read too ("the p-value was 0.14", "a p value of .077"), unless it can be a level: not after words such as "critical" or "corrected" ("a critical p value of .017"), not before words such as "or smaller", "considered" or "was used", and not .05, .01, .001, .10, .15, .20 or .25. Each p-value of a list is read ("p = .88, .37 and .54"). Both are returned written with their sign ("p-value = 0.14", "p = .37"). To find other forms, use the `text_search()` function with a custom pattern, like `text_search(paper, "\\bp(-| )?values?\\s+.{1,20}\\s+[0-9\\.]+")`
#'
#' This will catch most comparators like =<>~≈≠≤≥≪≫ and most versions of scientific notation like 5.0 x 10^-2, 5.0e-2, 5E-2 or 10^-15, and a p with a correction name such as pFWE or p adj. If you find any formats that are not correctly handled by this function, please contact the author.
#'
#' A p-value written with a minus (e.g., 'p = -.13'), which no p-value can be, is listed too.
#'
#' This module checks the p-values in the running text of the manuscript and in the cells of its tables: a p-value written out in a cell, and the values in a column or row whose name is that of a p-value (except a bare 0 or 1). A cell over several columns or rows counts once. The report shows the caption of the table with these. In cells, p-values written with a minus are not listed. The cells of tables for which no caption was found are skipped. P-values in captions, table notes and footnotes are listed too, and so are significance levels ("* p < .05", "p < .05 was considered significant").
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
