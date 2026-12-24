#' RetractionWatch
#'
#' @description
#' This module checks references and warns for citations in the RetractionWatch Database.
#'
#' @details
#' The RetractionWatch Check module compares the reference list against studies in the RetractionWatch database based on the DOI. If a study in the database is found, a reminder is provided that the study was retracted, has an expression of concern or a correction, or was reinstated.
#'
#' The module requires that the reference has a DOI: the DOI in the paper's reference list, or one looked up with `add_bib_match()` before the module runs (see `ref_table()`). References without a DOI are not checked.
#'
#' It is possible the authors are already aware that a study was retracted, but the module can't evaluate this.
#'
#' The table gives the date of each kind of notice (`retraction_date`, in the order of the kinds in `retractionwatch`; the earliest date when a study has several notices of one kind). For a paper with a publication date (`published_date` in `info`), `notice_after_paper` says whether every notice of a reference is dated after it: the authors could not have known of such a notice when they wrote the paper.
#'
#' metacheck looks for a newer copy of the database once a day (see `retractionwatch()`), and `rw_update()` looks at once. For more information, see https://gitlab.com/crossref/retraction-watch-data.
#'
#' @keywords reference
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
ref_retraction <- function(paper, llm = llm_use()) {
  # for testing: paper <- demopaper()

  # table ----
  refs <- ref_table(paper)
  # the number of references, with and without a DOI
  n_refs <- nrow(unique(refs[, c("paper_id", "bib_id")]))
  bib <- refs |>
    dplyr::filter(!is.na(doi), doi != "")

  # If there are no rows, return immediately
  if (nrow(bib) == 0) {
    norefs <- list(
      traffic_light = "na",
      summary_text = "We found no references with DOIs"
    )
    return(norefs)
  }
  # (a reference with several bib_match rows is in bib several times)
  n_doi <- nrow(unique(bib[, c("paper_id", "bib_id")]))

  ## join to rw table
  # DOIs compared in lower case: a fifth of the RetractionWatch DOIs have
  # capitals (the Wakefield paper, 10.1016/S0140-6736(97)11096-0), while
  # reference DOIs are lower case, so they were never flagged (U157). A DOI
  # listed under two spellings gets both notices; the reference keeps its DOI.
  # Percent-encoding is undone on both sides ("%3c" for "<").
  # Only the rows for this paper's DOIs are grouped: grouping all 61,000 rows
  # of the database took about two seconds on every run.
  rw_idx <- .rw_index()
  bib$.doi_key <- tolower(doi_clean(bib$doi))
  keep_rw <- rw_idx$doi_lower %in% bib$.doi_key
  rw_lower <- rw_idx$df[keep_rw, , drop = FALSE]
  rw_lower$.doi_key <- rw_idx$doi_lower[keep_rw]
  # one row per notice (a nature and its date), so that the natures of a DOI
  # under two spellings are joined with their dates: of two notices of one
  # nature the earliest date is kept (#716)
  if (is.null(rw_lower$retraction_date)) rw_lower$retraction_date <- rep("", nrow(rw_lower))
  notices <- do.call(rbind, lapply(seq_len(nrow(rw_lower)), \(i) {
    kind <- strsplit(rw_lower$retractionwatch[[i]], ";")[[1]]
    # ";." keeps an empty date at the end, which strsplit() would drop
    date <- strsplit(paste0(rw_lower$retraction_date[[i]], ";."), ";")[[1]]
    date <- c(date[-length(date)], rep("", length(kind)))[seq_along(kind)]
    data.frame(.doi_key = rep(rw_lower$.doi_key[[i]], length(kind)), kind = kind, date = date)
  }))
  if (is.null(notices)) notices <- data.frame(.doi_key = character(0), kind = character(0), date = character(0))
  notices <- notices[order(notices$date == "", notices$date), , drop = FALSE]
  notices <- notices[!duplicated(notices[, c(".doi_key", "kind")]), , drop = FALSE]
  rw_lower <- dplyr::summarise(
    notices, .by = ".doi_key",
    retractionwatch = paste(kind, collapse = ";"),
    retraction_date = paste(date, collapse = ";"))
  table <- dplyr::inner_join(bib, rw_lower, by = ".doi_key")
  table$.doi_key <- NULL
  bib$.doi_key <- NULL

  # whether every notice of a reference is dated after the paper's own
  # publication date, so that the authors could not have known of it; NA when
  # the paper has no publication date (a manuscript) or a notice has no date.
  # The dates are compared as far as the paper's date goes: a paper of "2021"
  # and a notice of 2021-11-03 are of the same year, so not later
  own <- paper_table(paper, "info", c("doi", "published_date"))
  if (!"published_date" %in% names(own)) own$published_date <- rep(NA_character_, nrow(own))
  own_date <- as.character(own$published_date[match(table$paper_id, own$paper_id)])
  table$notice_after_paper <- vapply(seq_len(nrow(table)), \(i) {
    dates <- strsplit(table$retraction_date[[i]], ";")[[1]]
    if (is.na(own_date[[i]]) || !nzchar(own_date[[i]]) || !length(dates) || any(!nzchar(dates))) return(NA)
    all(substr(dates, 1, nchar(own_date[[i]])) > own_date[[i]])
  }, logical(1))

  # traffic_light ----
  tl <- if (nrow(table)) "info" else "na"

  # summary_table ----
  summary_table <- dplyr::summarise(
    table,
    .by = "paper_id",
    # an article that is in the reference list twice counts once, also with its
    # DOI in two spellings
    retractionwatch = dplyr::n_distinct(tolower(doi_clean(doi))),
  )

  # summary_text & report ----
  if (nrow(table) == 0) {
    summary_text <- "No citations to articles in the RetractionWatch database were found."
    report <- sprintf(
      "%s %s",
      .ref_checked_text(n_doi, n_refs), summary_text
    )
  } else {
    ## sumary_text ----
    n_articles <- dplyr::n_distinct(tolower(doi_clean(table$doi)))
    summary_text <- sprintf(
      "You cited %d article%s in the RetractionWatch database.",
      n_articles,
      plural(n_articles)
    )

    ## report_text ----
    report_text <- sprintf(
      "%s %s\n\nCheck if you are aware of the retraction, correction, expression of concern, or reinstatement for each reference, and consider whether it still supports your claims.",
      .ref_checked_text(n_doi, n_refs), summary_text
    )

    n_after <- sum(table$notice_after_paper %in% TRUE)
    if (n_after > 0) report_text <- paste0(report_text, sprintf(
      "\n\nFor %d reference%s every notice is dated after your paper was published. A notice dated after your paper could not have been known to you.",
      n_after, plural(n_after)))

    ## report_table ----
    report_table <- table[, c("text", "retractionwatch", "retraction_date")]
    report_table$text <- .ref_shown(table$text, table, paper)
    report_table$retraction_date <- gsub(";", "; ", report_table$retraction_date, fixed = TRUE)
    names(report_table) <- c("Reference", "RW Type", "Notice date")

    ## report ----
    report <- c(report_text, scroll_table(report_table))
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
