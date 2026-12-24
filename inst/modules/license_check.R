#' License
#'
#' @description
#' Check under which license the paper is published.
#'
#' @details
#' Reads the license in the paper's information (its SPDX identifier, link, or
#' statement, from bibr or the publisher's XML). When that gives no license
#' the check knows, it takes the one in the Crossref or OpenAlex record that
#' bibr matched to the paper, and after that searches the text for a Creative
#' Commons license ("CC BY 4.0", a creativecommons.org link, "Creative Commons
#' Attribution License") or "all rights reserved", in a sentence about the
#' article itself ("This is an open access article under ..."), not about its
#' data, a figure or a cited report. An open license (CC BY,
#' CC BY-SA, CC0, PDDL, ODC-BY, or the Public Domain Mark) is green; a license
#' that restricts commercial reuse or derivatives, "all rights reserved", or
#' any other SPDX identifier is yellow. When no license the check knows was
#' found, the light is na, also when the paper gives a publisher's own license.
#' A list of papers gives info, or na when no license was found in any of them.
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
