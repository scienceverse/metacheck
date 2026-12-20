#' License
#'
#' @description
#' Check under which license the paper is published.
#'
#' @details
#' Reads the license bibr extracted from the document (its SPDX identifier,
#' link, or statement) and, when none is present, searches the text for a
#' Creative Commons license ("CC BY 4.0", a creativecommons.org link,
#' "Creative Commons Attribution License") or "all rights reserved". An open
#' license (CC BY, CC BY-SA, CC0, PDDL, ODC-BY) is green; a license that
#' restricts commercial reuse or derivatives, or "all rights reserved", is
#' yellow; no license found is na.
#'
#' Only when neither source identifies a license does the check use a record
#' bibr matched to the paper. The paper and record must have the same valid
#' DOI after normalization and the match score must be between 0.99 and 1
#' inclusive. A matched license gets an informational light because the
#' version of record may have a different license from the checked document.
#' Both `table` and `summary_table` mark this source with `found_by = "match"`.
#' The `open` column describes the license from the indicated source.
#'
#' @keywords general
#'
#' @author Jakub Werner (\email{jakub@jakubwerner.com})
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
license_check <- function(paper, llm = llm_use()) {
  .license_check_run(paper)
}
