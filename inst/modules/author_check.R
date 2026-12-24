#' Author Information
#'
#' @description
#' Check that every author has an ORCID and an affiliation, and that a
#' corresponding author is named.
#'
#' @details
#' Lists the authors found in the paper with their ORCID (and whether its ISO
#' 7064 MOD 11-2 check digit is valid), whether they are marked as corresponding
#' author, their email address, their number of affiliations (and how many
#' matched a ROR record or have a ROR identifier in the file), and their number
#' of CRediT roles. For a single paper, the check is yellow when no ORCID was
#' found for a person author, no affiliation was found for a person author, an ORCID
#' has an invalid check digit, or no corresponding author was found.
#'
#' @keywords general
#'
#' @author Jakub Werner (\email{jakub@jakubwerner.com})
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
author_check <- function(paper, llm = llm_use()) {
  .author_check_run(paper)
}
