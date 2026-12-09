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
#' @keywords general
#'
#' @author Jakub Werner (\email{jakub@jakubwerner.com})
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a list
license_check <- function(paper) {
  .license_check_run(paper)
}
