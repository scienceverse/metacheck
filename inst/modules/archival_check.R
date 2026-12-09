#' Non-Commercial and Archival Repository Check
#'
#' @description
#' Assess whether linked research repositories are non-commercial and meet
#' long-term archival standards (persistent identifiers and preservation).
#'
#' @details
#' Evaluates repository links found in the manuscript — either from a preceding
#' `repo_check` run (via `get_prev_outputs("repo_check", "ownership")`) or
#' directly via `.repository_links()` and `file_share_links()` — using
#' [repo_archival_info()] (#571).
#'
#' When chained after `repo_check`, focuses on the paper's own deposits
#' (`ownership == "own_this"`) when any exist, and always includes any
#' file-sharing links (Google Drive, Dropbox, OneDrive, etc.).
#'
#' Traffic-light logic:
#' - `"na"`: no repository or file-sharing links found.
#' - `"green"`: every linked repository satisfies the active criteria.
#' - `"yellow"`: at least one linked repository satisfies the criteria, alongside
#'   others that do not (for example, both a GitHub repository and a Zenodo
#'   archive).
#' - `"red"`: repository or file-sharing links were found, but none satisfy the
#'   criteria.
#'
#' @keywords results
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#' @param require_non_commercial logical; if `TRUE` (default), require
#'   non-commercial governance (excludes commercial hosts such as GitHub,
#'   Figshare, Mendeley Data, and file-sharing services).
#' @param require_archival logical; if `TRUE` (default), require long-term
#'   archival preservation / immutability (excludes mutable GitHub/GitLab repos,
#'   unfrozen OSF projects, ResearchBox, and file-sharing services).
#'
#' @returns a list
archival_check <- function(paper,
                           require_non_commercial = TRUE,
                           require_archival = TRUE) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  ids <- paper_id(paper)
  prev_own <- get_prev_outputs("repo_check", "ownership")

  links_df <- NULL
  if (is.data.frame(prev_own) && nrow(prev_own) &&
      all(c("paper_id", "repo_url", "repo_type") %in% names(prev_own))) {
    sub <- prev_own
    if ("ownership" %in% names(sub)) {
      own_this <- sub$ownership %in% "own_this"
      if (any(own_this)) {
        sub <- sub[own_this, , drop = FALSE]
      } else {
        sub <- sub[!(sub$ownership %in% c("not_data", "preregistration")), , drop = FALSE]
      }
    }
    if (nrow(sub)) {
      links_df <- data.frame(
        paper_id = as.character(sub$paper_id),
        repo_url = as.character(sub$repo_url),
        repo_type = as.character(sub$repo_type),
        stringsAsFactors = FALSE
      )
    }
  } else {
    found <- tryCatch(.repository_links(paper, except = "handle"), error = \(e) list())
    parts <- list()
    for (nm in names(found)) {
      df <- found[[nm]]
      if (is.data.frame(df) && nrow(df) && all(c("paper_id", "href") %in% names(df))) {
        rt <- if ("repo_type" %in% names(df)) as.character(df$repo_type) else rep(nm, nrow(df))
        parts[[length(parts) + 1L]] <- data.frame(
          paper_id = as.character(df$paper_id),
          repo_url = as.character(df$href),
          repo_type = rt,
          stringsAsFactors = FALSE
        )
      }
    }
    if (length(parts)) links_df <- dplyr::bind_rows(parts)
  }

  # Always include file-sharing links (Google Drive, Dropbox, OneDrive, etc.)
  fs <- tryCatch(file_share_links(paper), error = \(e) NULL)
  if (is.data.frame(fs) && nrow(fs) && all(c("paper_id", "href") %in% names(fs))) {
    fs_df <- data.frame(
      paper_id = as.character(fs$paper_id),
      repo_url = as.character(fs$href),
      repo_type = rep("file_share", nrow(fs)),
      stringsAsFactors = FALSE
    )
    links_df <- if (is.null(links_df)) fs_df else dplyr::bind_rows(links_df, fs_df)
  }

  if (is.null(links_df) || !nrow(links_df)) {
    table <- data.frame(
      paper_id = character(0), repo_url = character(0), repo_type = character(0),
      governance = character(0), archival = logical(0),
      meets_standards = logical(0), archival_note = character(0),
      stringsAsFactors = FALSE
    )
    summary_table <- data.frame(
      paper_id = ids,
      n_repos = rep(0L, length(ids)),
      n_non_commercial = rep(0L, length(ids)),
      n_archival = rep(0L, length(ids)),
      n_meets_standards = rep(0L, length(ids)),
      all_meet_standards = rep(NA, length(ids)),
      stringsAsFactors = FALSE
    )
    msg <- "No repository or file-sharing links were found to assess for archival compliance."
    return(list(
      table = table,
      summary_table = summary_table,
      na_replace = list(n_repos = 0L, n_non_commercial = 0L, n_archival = 0L, n_meets_standards = 0L),
      traffic_light = "na",
      summary_text = msg,
      report = msg
    ))
  }

  # Deduplicate by (paper_id, normalized url)
  key <- paste(links_df$paper_id, tolower(sub("/+$", "", trimws(links_df$repo_url))))
  links_df <- links_df[!duplicated(key), , drop = FALSE]

  info <- repo_archival_info(links_df$repo_type, links_df$repo_url)
  ok_nc <- if (isTRUE(require_non_commercial)) info$governance %in% "non_commercial" else rep(TRUE, nrow(info))
  ok_ar <- if (isTRUE(require_archival)) info$archival %in% TRUE else rep(TRUE, nrow(info))
  meets <- ok_nc & ok_ar

  table <- data.frame(
    paper_id = links_df$paper_id,
    repo_url = info$repo_url,
    repo_type = info$repo_type,
    governance = info$governance,
    archival = info$archival,
    meets_standards = meets,
    archival_note = info$archival_note,
    stringsAsFactors = FALSE
  )

  sum_rows <- lapply(ids, function(pid) {
    sub <- table[table$paper_id == pid, , drop = FALSE]
    n_r <- nrow(sub)
    n_nc <- sum(sub$governance %in% "non_commercial")
    n_ar <- sum(sub$archival %in% TRUE)
    n_ok <- sum(sub$meets_standards %in% TRUE)
    data.frame(
      paper_id = pid,
      n_repos = as.integer(n_r),
      n_non_commercial = as.integer(n_nc),
      n_archival = as.integer(n_ar),
      n_meets_standards = as.integer(n_ok),
      all_meet_standards = if (n_r == 0L) NA else (n_ok == n_r),
      stringsAsFactors = FALSE
    )
  })
  summary_table <- dplyr::bind_rows(sum_rows)

  n_tot <- nrow(table)
  n_ok_tot <- sum(table$meets_standards %in% TRUE)
  n_bad_tot <- n_tot - n_ok_tot

  criteria_lbl <- if (isTRUE(require_non_commercial) && isTRUE(require_archival)) {
    "non-commercial and long-term archival"
  } else if (isTRUE(require_non_commercial)) {
    "non-commercial"
  } else if (isTRUE(require_archival)) {
    "long-term archival"
  } else {
    "repository"
  }

  if (n_bad_tot == 0L) {
    tl <- "green"
    summary_text <- sprintf(
      "All %d linked repositor%s meet%s %s standards.",
      n_tot, plural(n_tot, "y", "ies"), if (n_tot == 1L) "s" else "", criteria_lbl
    )
  } else if (n_ok_tot > 0L) {
    tl <- "yellow"
    summary_text <- sprintf(
      "%d of %d linked repositor%s meet %s standards (%d do%s not).",
      n_ok_tot, n_tot, plural(n_tot, "y", "ies"), criteria_lbl,
      n_bad_tot, if (n_bad_tot == 1L) "es" else ""
    )
  } else {
    tl <- "red"
    summary_text <- sprintf(
      "None of the %d linked repositor%s meet %s standards. Consider archiving materials in a non-commercial archival repository such as Zenodo, PsychArchives, or 4TU.ResearchData.",
      n_tot, plural(n_tot, "y", "ies"), criteria_lbl
    )
  }

  report <- c(
    summary_text,
    scroll_table(
      table[, c("repo_url", "repo_type", "governance", "archival", "meets_standards", "archival_note"), drop = FALSE],
      maxrows = 15
    )
  )

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(n_repos = 0L, n_non_commercial = 0L, n_archival = 0L, n_meets_standards = 0L),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
