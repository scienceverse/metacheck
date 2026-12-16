#' Author Information
#'
#' @description
#' Check that every author has an ORCID and an affiliation, and that a
#' corresponding author is named.
#'
#' @details
#' Lists the authors bibr extracted with their ORCID (and whether its ISO 7064
#' MOD 11-2 check digit is valid), whether they are marked as corresponding
#' author, their email address, their number of affiliations (and how many
#' matched a ROR record), and their number of CRediT roles. The check is yellow
#' when a person author has no ORCID or no affiliation, an ORCID has an invalid
#' check digit, or no corresponding author is marked.
#'
#' @keywords general
#'
#' @author Jakub Werner (\email{jakub@jakubwerner.com})
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a list
author_check <- function(paper) {
  .author_check_run(paper)
}
