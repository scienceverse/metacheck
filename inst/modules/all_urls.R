#' List All URLs
#'
#' @description
#' List all the URLs in the main text.
#'
#' @details
#' Checks for valid URLs using a regular expression.
#'
#' @keywords general
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param use_bibr logical; when `TRUE`, merges hyperlinks from bibr's
#'   `paper$url` table with plain-text URLs and filters bare dotted non-URLs
#'   using the Public Suffix List (opt-in pending validation; default `FALSE`
#'   keeps legacy text-regex extraction)
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
all_urls <- function(paper, use_bibr = FALSE, llm = llm_use()) {
  if (isTRUE(use_bibr)) return(.all_urls_run(paper))

  # detailed table of results ----
  table <- extract_urls(paper)

  # summary output for paperlists ----
  summary_table <- dplyr::count(table, paper_id, name = "urls")

  # determine the traffic light ----
  tl <- if (nrow(table)) "info" else "na"

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl
  )
}
