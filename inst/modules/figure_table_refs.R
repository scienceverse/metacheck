#' Figure and Table References
#'
#' @description
#' Check that every figure and table is referred to in the text.
#'
#' @details
#' Lists the figures and tables of the paper, the number of references found
#' for each, and the `text_id` of the first sentence with one. References are read from bibr's `xref` cross-reference table first;
#' when a figure or table has no linked cross-reference, the body text outside
#' captions is searched for its label ("Figure 2", "Fig. 2a", "Tables 1 and 2",
#' "Figures 1-3"). A line that only marks where one goes ("[Insert Table 2 about
#' here]") does not count.
#' The traffic light is yellow when a figure or table is never referred to in
#' the text. One that has neither a label nor a linked cross-reference cannot be
#' checked and does not turn the light yellow. For several papers the light is
#' "info", and the summary table gives the number of such figures and tables in
#' each paper.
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
