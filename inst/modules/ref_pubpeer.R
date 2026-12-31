#' PubPeer Comments
#'
#' @description
#' This module checks references and warns for citations that have comments on pubpeer (excluding Statcheck comments).
#'
#' @details
#' The PubPeer module uses the PubPeer API to check for each reference that has a DOI whether there are comments on the post-publication peer review platform. If comments are found, the report gives their number, who commented, the date of the last comment, the notices PubPeer lists for the paper (such as a retraction or an expression of concern) and a link to the comments. Comments by ‘Statcheck’ on PubPeer are ignored, see https://retractionwatch.com/2016/09/02/heres-why-more-than-50000-psychology-studies-are-about-to-have-pubpeer-entries/.
#'
#' The module requires that the reference has a DOI: the DOI in the paper's reference list, or one looked up with `add_bib_match()` before the module runs (see `ref_table()`). References without a DOI are not checked.
#'
#' For more information, see [PubPeer](https://www.pubpeer.com/static/about).
#'
#' @keywords reference
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
ref_pubpeer <- function(paper, llm = llm_use()) {
  # create table ----
  refs <- ref_table(paper)
  # the number of references, with and without a DOI
  n_refs <- nrow(unique(refs[, c("paper_id", "bib_id")]))
  # said when the search for a DOI failed (#541)
  failed_text <- .ref_lookup_failed_text(paper, refs)
  bib <- refs |>
    dplyr::filter(!is.na(doi), doi != "")

  # If there are no rows, return immediately
  if (nrow(bib) == 0) {
    norefs <- list(
      traffic_light = "na",
      summary_text = paste0("We found no references with DOIs.", failed_text)
    )
    return(norefs)
  }

  ## join to  pubpeer ----
  pp <- pubpeer_comments(bib$doi)
  # NULL when PubPeer answered with an error: the join below stopped on it
  # ("`x` and `y` must share the same src", U23)
  if (is.null(pp)) {
    return(list(
      traffic_light = "fail",
      summary_text = "PubPeer could not be reached (the request failed), so the references were not checked for comments."
    ))
  }
  # Statcheck posted one automatic comment on each paper it scanned. Where others
  # commented too, that comment was in the count, so "excluding Statcheck" held
  # only for papers Statcheck alone commented on: 14 rows in the Meta-Psychology
  # run (#695, point 14). PubPeer gives the commenters and the total, not a count
  # per commenter, so one comment is taken off, and Statcheck off the commenters.
  by_statcheck <- vapply(strsplit(pp$users %||% rep(NA_character_, nrow(pp)), ","),
                         function(u) "statcheck" %in% tolower(trimws(u)), logical(1))
  pp$total_comments <- pp$total_comments - by_statcheck
  # Statcheck posted its comments in 2016, so a last comment of that year on a
  # paper it commented on can be Statcheck's: then the date is not given
  for (col in c("last_comment", "notices")) {
    if (!col %in% names(pp)) pp[[col]] <- rep(NA_character_, nrow(pp))
  }
  pp$last_comment[by_statcheck & grepl("^2016", pp$last_comment)] <- NA_character_
  pp$users <- vapply(strsplit(pp$users %||% rep(NA_character_, nrow(pp)), ","), function(u) {
    u <- trimws(u)
    paste(u[!is.na(u) & tolower(u) != "statcheck"], collapse = ", ")
  }, character(1))
  pp <- pp[pp$total_comments > 0, ]
  # pubpeer_comments() gives one row per DOI looked up, so a DOI cited three
  # times joined to three rows each (9 rows); each commented DOI counts once
  # per paper (U118)
  pp <- pp[!duplicated(pp$doi), , drop = FALSE]
  if (!"url" %in% names(pp)) pp$url <- rep(NA_character_, nrow(pp))
  table <- dplyr::inner_join(bib, pp, by = "doi")
  table <- table[!duplicated(table[, c("paper_id", "doi")]), , drop = FALSE]

  # traffic_light ----
  tl <- if (nrow(table)) "info" else "na"

  # summary_table ----
  summary_table <- dplyr::summarise(
    table,
    .by = "paper_id",
    pubpeer_comments = sum(total_comments, na.rm = TRUE)
  )

  # summary_text & report ----
  if (nrow(table) == 0) {
    summary_text <- paste0("No references with comments in PubPeer were found.", failed_text)
    report <- sprintf(
      "%s %s",
      .ref_checked_text(sum(!is.na(bib$doi)), n_refs), summary_text
    )
  } else {
    ## summary_text ----
    n <- sum(table$total_comments > 0, na.rm = TRUE)
    summary_text <- sprintf(
      "You cited %d reference%s with comments in PubPeer.%s",
      n, plural(n), failed_text
    )

    ## report_text ----
    n_doi <- sum(!is.na(bib$doi))
    report_text <- sprintf(
      "%s %s\n\nPubpeer is a platform for post-publication peer review. We have filtered out Pubpeer comments by 'Statcheck'. You can check out the comments by visiting the URLs below:",
      .ref_checked_text(n_doi, n_refs), summary_text
    )

    ## report_table ----
    # every commented reference, with a link where PubPeer gives one: rows
    # without a url were left out, and without a url column this stopped (U118)
    cols <- c("text", "total_comments", "users", "last_comment", "notices", "url")
    report_table <- table[, cols]
    report_table$text <- .ref_shown(table$text, table, paper)
    report_table$url <- ifelse(is.na(report_table$url), "",
                               link(report_table$url, "link"))
    # who commented, so a reader can tell a discussion from a single remark (#695)
    names(report_table) <- c("Reference", "Comments", "Commenters", "Last Comment",
                             "Notices", "PubPeer Link")
    report_table[["Last Comment"]][is.na(report_table[["Last Comment"]])] <- ""
    # most papers have no notice: the column is shown only when one has
    if (all(is.na(report_table$Notices))) {
      report_table$Notices <- NULL
    } else {
      report_table$Notices[is.na(report_table$Notices)] <- ""
    }

    ## report ----
    report <- c(report_text, scroll_table(report_table, maxrows = 10))
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
