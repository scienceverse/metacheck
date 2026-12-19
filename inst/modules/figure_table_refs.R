#' Figure and Table References
#'
#' @description
#' Check that every figure and table is referred to in the text.
#'
#' @details
#' Lists the figures and tables of the paper and the sentences that refer to
#' them. References are read from bibr's `xref` cross-reference table first;
#' when a figure or table has no linked cross-reference, the body text outside
#' captions is searched for its label ("Figure 2", "Fig. 2a", "Tables 1 and 2").
#' Any figure or table never referred to in the text is flagged yellow.
#'
#' @keywords general
#'
#' @author Jakub Werner (\email{jakub@jakubwerner.com})
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
figure_table_refs <- function(paper, llm = llm_use()) {
  .figure_table_refs_run(paper)
}
