#' List All URLs
#'
#' @description
#' List the URLs written out in the text, leaving out the reference list. Links behind words are added only with `use_bibr = TRUE`.
#'
#' @details
#' Looks for text that has the form of a web address, using a regular expression. It does not check that an address works. By default, other names with a dot in them, such as `pwr.t.test` or `data.csv`, are listed too.
#'
#' @keywords general
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param use_bibr logical; when `TRUE`, merges hyperlinks from bibr's
#'   `paper$url` table with plain-text URLs and leaves out names with a dot
#'   whose ending is not in the Public Suffix List, such as `data.csv`; a name
#'   such as `analysis.py` stays, because `.py` is also a domain ending (opt-in
#'   pending validation; default `FALSE` keeps legacy text-regex extraction)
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
