#' Summarise References
#'
#' @description
#' Summarise information about each reference in a paper.
#'
#' @details
#' This module summarises the results of these reference section modules, if they were run before it: ref_accuracy (which the default report does not run), ref_pubpeer, ref_replication, and ref_retraction. A missing column means that the module was not run, failed, or found nothing. ref_pubpeer, ref_replication and ref_retraction check only references with a DOI.
#'
#' @keywords reference
#'
#' @author Lisa DeBruine (\email{debruine@gmail.com})
#'
#' @import dplyr
#' @import tidyr
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns report list
ref_summary <- function(paper, ..., llm = llm_use()) {
  # if all tables null, quit here
  refs <- table <- ref_table(paper)
  if (nrow(table) == 0) {
    to_return <- list(
      traffic_light = "na",
      summary_text = "No references to summarise"
    )

    return(to_return)
  }

  # module code ----
  tables <- list()
  tables$accuracy <- get_prev_outputs("ref_accuracy", "table")
  tables$pubpeer <- get_prev_outputs("ref_pubpeer", "table")
  tables$replication <- get_prev_outputs("ref_replication", "table")
  tables$retraction <- get_prev_outputs("ref_retraction", "table")

  # for dev only ----
  # if (TRUE) {
    # paper <- demopaper()
    # checks <- paper |>
    #   module_run("ref_accuracy") |>
    #   module_run("ref_pubpeer") |>
    #   module_run("ref_replication") |>
    #   module_run("ref_retraction")
    #
    # tables <- list()
    # tables$accuracy <- checks$prev_outputs$ref_accuracy$table
    # tables$pubpeer <- checks$prev_outputs$ref_pubpeer$table
    # tables$replication <- checks$prev_outputs$ref_replication$table
    # tables$retraction <- checks$table
  # }

  # create return items ----

  # one row per reference: ref_table() repeats a reference that has several
  # bib_match rows. Several replications or PubPeer rows for a reference
  # repeated it too, so the summary counted 7 references for a paper with 6
  # (U119); their values are combined
  table <- table[!duplicated(table[, c("paper_id", "bib_id")]), , drop = FALSE]
  one_per_ref <- function(tbl) {
    keys <- c("paper_id", "bib_id")
    vals <- setdiff(names(tbl), keys)
    dplyr::summarise(tbl, dplyr::across(dplyr::all_of(vals), \(x) {
      x <- unique(x[!is.na(x) & nzchar(as.character(x))])
      if (length(x)) paste(x, collapse = "; ") else NA_character_
    }), .by = dplyr::all_of(keys))
  }

  ## accuracy -----
  if (!is.null(tables$accuracy) && nrow(tables$accuracy) > 0) {
    # "no match" decided per reference, before mismatches are filtered: a
    # reference with no_match and every *_mismatch FALSE dropped out and got
    # NA; a table without no_match stopped the module (U119)
    acc <- tables$accuracy
    if (!"no_match" %in% names(acc)) acc$no_match <- NA
    acc <- acc[!duplicated(acc[, c("paper_id", "bib_id")]), , drop = FALSE]
    mm <- grep("_mismatch$", names(acc), value = TRUE)
    # ref_accuracy searches no titles for a paper that was not looked up at Crossref
    papers <- if (.is_paper_list(paper)) paper else list(paper)
    not_looked_up <- unlist(lapply(papers, \(p)
      if (NROW(p$bib_match) == 0 && !isTRUE(attr(p$bib_match, "looked_up"))) as.character(p$paper_id)))
    acc$accuracy_mismatch <- vapply(seq_len(nrow(acc)), \(i) {
      # a title search found the work nowhere, or failed
      if (isTRUE(acc$not_found[[i]])) return("not found")
      if (isTRUE(acc$search_failed[[i]])) return("not checked")
      # an entry that was not read reliably is not compared, also when it has a record
      if (isTRUE(acc$tier[[i]] == "unreadable")) return("not read")
      if (isTRUE(acc$no_match[[i]])) {
        # ref_accuracy's tier says why there is no record: a cited DOI that
        # does not exist is not the same as one that was not looked up
        return(switch(acc$tier[[i]] %||% NA_character_,
                      unresolved = "DOI not found",
                      registered = , unconfirmed = "not checked",
                      not_checked = "not looked up",
                      if (acc$paper_id[[i]] %in% not_looked_up) "not looked up" else "no match"))
      }
      hit <- mm[vapply(mm, \(m) isTRUE(acc[[m]][[i]]), logical(1))]
      if (length(hit)) paste(sub("_mismatch$", "", hit), collapse = ", ") else NA_character_
    }, character(1))
    tbl <- acc[!is.na(acc$accuracy_mismatch), c("paper_id", "bib_id", "accuracy_mismatch")]
    table <- dplyr::left_join(table, tbl, by = c("paper_id", "bib_id"))
  }

  ## pubpeer ----
  if (!is.null(tables$pubpeer) && nrow(tables$pubpeer) > 0) {
    # joined by DOI, as ref_pubpeer lists a DOI that is cited twice once
    cols <- intersect(c("paper_id", "doi", "url"), names(tables$pubpeer))
    tbl <- dplyr::inner_join(refs[, c("paper_id", "bib_id", "doi")],
                             tables$pubpeer[, cols], by = c("paper_id", "doi"))
    tbl$doi <- NULL
    if ("url" %in% names(tbl)) {
      tbl$pubpeer <- ifelse(is.na(tbl$url), NA_character_, link(tbl$url, "Link"))
      tbl$url <- NULL
    }
    table <- dplyr::left_join(table, one_per_ref(tbl), by = c("paper_id", "bib_id"))
  }

  ## replication ----
  if (!is.null(tables$replication) && nrow(tables$replication) > 0) {
    cols <- intersect(
      c("paper_id", "bib_id", "replication_type"),
      names(tables$replication)
    )
    tbl <- tables$replication[, cols]
    table <- dplyr::left_join(table, one_per_ref(tbl), by = c("paper_id", "bib_id"))
  }

  ## retraction ----
  if (!is.null(tables$retraction) && nrow(tables$retraction) > 0) {
    cols <- setdiff(names(tables$retraction), c("text", "doi"))
    tbl <- tables$retraction[, cols]
    table <- dplyr::left_join(table, one_per_ref(tbl), by = c("paper_id", "bib_id"))
  }

  ## traffic light ----
  tl <- "info"

  cols <- grep("^(pubpeer.*|replication.*|retractionwatch|.*_mismatch)$",
               names(table), value = TRUE)
  cols <- c("text", cols)

  ## summary_text ----
  # the references that a check reported something about
  n_info <- sum(rowSums(!is.na(table[, setdiff(cols, "text"), drop = FALSE])) > 0)
  summary_text <- sprintf(
    "The reference checks gave information on %d of %d reference%s",
    n_info, nrow(table), plural(nrow(table))
  )

  ## report ----
  report_table <- table[, cols]
  report_table$text <- .ref_shown(table$text, table, paper)
  names(report_table) <- unname(c(
    text = "Reference", accuracy_mismatch = "Mismatch or not checked",
    pubpeer = "PubPeer", replication_type = "In FLoRA",
    retractionwatch = "RW Type")[cols])
  colwidths <- c(0.75, rep(NA, length(cols) - 1))
  report <- c(
    if (n_info > 0) "See the specific reports above for details.",
    scroll_table(report_table, maxrows = 10, colwidths = colwidths)
  )

  # return a list ----
  list(
    table = table,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
