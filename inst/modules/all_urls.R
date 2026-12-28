#' List All URLs
#'
#' @description
#' List all the URLs in the main text, leaving out the reference list. By default (`use_bibr = TRUE`), merges hyperlinks from `paper$url` with plain-text URLs.
#'
#' @details
#' Lists hyperlinks recorded in `paper$url` (including links whose visible text is not the URL, and table-cell links) together with URLs written as plain text, found with a regular expression. It does not check that an address works. Dotted names that are not URLs (`pwr.t.test`, `is.na(x)`, `data.csv`) are left out against the Public Suffix List. With `use_bibr = FALSE`, only plain-text matches from `extract_urls()` are returned.
#'
#' @keywords general
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param use_bibr logical; when `TRUE` (default), merges hyperlinks from
#'   `paper$url` with plain-text URLs and gives each its full address, domain,
#'   and source; set `FALSE` to list only what is written in the text
#' @param scope with `use_bibr = TRUE`, `"main"` (default) reports main text and
#'   table links, `"article"` omits publication notices and `"with_furniture"`
#'   adds running header and footer links recorded by bibr.
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
all_urls <- function(paper, use_bibr = TRUE, scope = "main", llm = llm_use()) {
  scope <- match.arg(scope, c("main", "article", "with_furniture"))
  if (isTRUE(use_bibr)) return(.all_urls_run(paper, scope))
  if (scope != "main") stop("Set use_bibr = TRUE to select an alternative scope.", call. = FALSE)

  # detailed table of results ----
  table <- extract_urls(paper)
  # without the names with a dot that are no address, such as "data.csv"
  table <- table[!is.na(.all_urls_repaired(table, text_search(paper))), , drop = FALSE]

  # summary output for paperlists ----
  summary_table <- dplyr::count(table, paper_id, name = "urls")

  # determine the traffic light ----
  tl <- if (nrow(table)) "info" else "na"

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    summary_text = .all_urls_summary(nrow(table)),
    report = scroll_table(data.frame(URL = table$text), escape = TRUE)
  )
}
