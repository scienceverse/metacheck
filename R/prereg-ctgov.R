# Reading registrations on ClinicalTrials.gov. The items of a record and the
# fields they are read into are in inst/extdata/prereg_registry_fields.tsv
# (made by data-raw/prereg_registry_fields.R, which describes the columns),
# so the readers of other registries can give the same columns.

# The fields table, read once per session
.prereg_fields_cache <- new.env(parent = emptyenv())
.prereg_registry_fields <- function(registry = NULL) {
  if (!exists("table", envir = .prereg_fields_cache, inherits = FALSE)) {
    f <- system.file("extdata", "prereg_registry_fields.tsv", package = "metacheck")
    tbl <- utils::read.delim(f, colClasses = "character", quote = "", na.strings = "",
                             encoding = "UTF-8", check.names = FALSE)
    assign("table", tbl, envir = .prereg_fields_cache)
  }
  tbl <- get("table", envir = .prereg_fields_cache)
  if (is.null(registry)) tbl else tbl[tbl$registry %in% registry, , drop = FALSE]
}

# The values at `path` in a record read from JSON (a list): names joined by
# ".", with "[]" after a name that holds a list, whose every element is read.
# Gives a vector, empty when the record has no value there.
.json_path <- function(x, path) {
  vals <- list(x)
  for (p in strsplit(path, ".", fixed = TRUE)[[1]]) {
    each <- endsWith(p, "[]")
    key <- sub("\\[\\]$", "", p)
    vals <- unlist(lapply(vals, \(v) {
      y <- if (is.list(v)) v[[key]] else NULL
      if (is.null(y)) list() else if (each) y else list(y)
    }), recursive = FALSE)
  }
  unlist(vals, use.names = FALSE)
}

# One row of fields from one record, by the registry's rows of the fields
# table. A list of values is joined with a new line between them.
.prereg_record_row <- function(record, fields) {
  fields <- fields[!is.na(fields$path), , drop = FALSE]
  row <- lapply(seq_len(nrow(fields)), \(i) {
    v <- .json_path(record, fields$path[i])
    v <- v[!is.na(v) & nzchar(as.character(v))]
    switch(fields$type[i],
      integer = if (length(v)) as.integer(v[[1]]) else NA_integer_,
      logical = if (length(v)) as.logical(v[[1]]) else NA,
      if (length(v)) paste(v, collapse = "\n") else NA_character_)
  })
  names(row) <- fields$field
  as.data.frame(row, check.names = FALSE)
}

# The day a date of ClinicalTrials.gov stands for: "2019-02" is a month, read
# as its first day
.ctgov_date <- function(x) {
  x <- ifelse(grepl("^\\d{4}-\\d{2}$", x), paste0(x, "-01"), x)
  suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
}

# Whether the study was registered before it started. When the start date is
# a month only, registration in that same month cannot be placed before or
# after it, and gives NA.
.ctgov_prospective <- function(registered, start) {
  reg <- .ctgov_date(registered)
  st <- .ctgov_date(start)
  out <- reg <= st
  month_only <- grepl("^\\d{4}-\\d{2}$", start)
  same_month <- month_only & format(reg, "%Y-%m") == substr(start, 1, 7)
  out[same_month %in% TRUE] <- NA
  out
}

# Records already read this session, by NCT number
.ctgov_session <- new.env(parent = emptyenv())

# Ask ClinicalTrials.gov for the records of up to `batch` NCT numbers in one
# request. Gives the parsed records by NCT number, or an error message.
.ctgov_fetch <- function(ids) {
  url <- paste0("https://clinicaltrials.gov/api/v2/studies?filter.ids=",
                paste(ids, collapse = ","),
                "&fields=protocolSection,documentSection,hasResults&pageSize=1000&format=json")
  resp <- tryCatch(
    .mc_request(url) |>
      httr2::req_headers(Accept = "application/json") |>
      .http_req_retry() |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(),
    error = \(e) conditionMessage(e))
  if (is.character(resp))
    return(paste("ClinicalTrials.gov could not be reached:", resp))
  if (httr2::resp_status(resp) != 200)
    return(sprintf("ClinicalTrials.gov answered with status %d", httr2::resp_status(resp)))
  body <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE),
                   error = \(e) NULL)
  if (is.null(body)) return("ClinicalTrials.gov's answer could not be read")
  studies <- body$studies %||% list()
  names(studies) <- vapply(studies, \(s)
    s$protocolSection$identificationModule$nctId %||% NA_character_, character(1))
  studies
}

#' Retrieve registrations from ClinicalTrials.gov
#'
#' Reads the registrations of studies on ClinicalTrials.gov with its API, up
#' to 100 in one request, and gives each item in the field it has for every
#' registry (see the details). A number asked for twice is read once, and a
#' registration read before in the session is not asked for again.
#'
#' The items of the registration and the fields they are read into are in
#' `system.file("extdata", "prereg_registry_fields.tsv", package =
#' "metacheck")`, which also names the items ClinicalTrials.gov has no place
#' for, or does not make public (the hypothesis, the analysis plan, the
#' ethics approval). Some of the fields: `title`, `date_registered` (the date
#' the registration was first submitted), `date_start` and `date_start_type`
#' (`ACTUAL` or `ESTIMATED`), `study_type`, `randomization`, `blinding`,
#' `sample_size` and `sample_size_type` (`ESTIMATED` for a planned number,
#' `ACTUAL` for the number enrolled), `primary_outcomes`,
#' `secondary_outcomes`, `eligibility_criteria` and `documents` (an uploaded
#' protocol or analysis plan). Several values (two primary outcomes, say) are
#' given one per line.
#'
#' `registered_prospectively` is `TRUE` when the registration was submitted
#' on or before the start date, `FALSE` when after, and `NA` when it cannot
#' be told (no start date, or a start date that is a month only, the month
#' the registration was submitted). `days_registered_after_start` gives the
#' difference in days (the first of the month for a start date that is a
#' month only).
#'
#' ClinicalTrials.gov's API gives the current version of a registration.
#' What was registered before the study started may differ from it:
#' `date_last_update` gives the date of the last change, and the record's
#' history is on its page on ClinicalTrials.gov.
#'
#' @param nct NCT numbers (such as "NCT04582994"), or a table that holds them
#'   (as made by `registration_ids()`, whose rows of other registries are
#'   left out)
#' @param id_col the name or index of the column with the NCT numbers, if
#'   `nct` is a table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per NCT number: `id`, `url`, the
#'   fields, `registered_prospectively`, `days_registered_after_start`, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its NCT numbers with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("clinicaltrials.gov")) {
#'   ctgov_info("NCT04582994")
#' }
#' }
ctgov_info <- function(nct, id_col = "id", cache = FALSE) {
  table <- NULL
  if (is.data.frame(nct)) {
    table <- nct
    if ("registry" %in% names(table)) table <- table[table$registry %in% "ctgov", , drop = FALSE]
    nct <- table[[id_col]]
  }
  if (!is.character(nct) && !is.factor(nct) && !(is.atomic(nct) && length(nct) == 0))
    stop("nct must be NCT numbers or a table that holds them.")
  nct <- as.character(nct)
  # the usual form, from "nct 04582994" or a link to the record
  found <- regmatches(nct, regexpr("(?i)NCT\\s?\\d{8}", nct, perl = TRUE))
  ids <- rep(NA_character_, length(nct))
  ids[grepl("(?i)NCT\\s?\\d{8}", nct, perl = TRUE)] <- toupper(gsub("\\s", "", found))

  fields <- .prereg_registry_fields("ctgov")
  wanted <- unique(ids[!is.na(ids)])
  records <- list()
  for (id in wanted) {
    rec <- .ctgov_session[[id]]
    if (is.null(rec) && isTRUE(cache)) rec <- .repo_info_cache_get("clinicaltrials.gov", id)
    if (!is.null(rec)) records[[id]] <- rec
  }
  ask <- setdiff(wanted, names(records))
  failed <- character(0)
  for (batch in split(ask, ceiling(seq_along(ask) / 100))) {
    got <- .ctgov_fetch(batch)
    if (is.character(got)) {
      failed[batch] <- got
      next
    }
    for (id in batch) {
      if (is.null(got[[id]])) {
        failed[id] <- "not found on ClinicalTrials.gov"
        next
      }
      rec <- .prereg_record_row(got[[id]], fields)
      records[[id]] <- rec
      .ctgov_session[[id]] <- rec
      if (isTRUE(cache)) .repo_info_cache_put("clinicaltrials.gov", id, rec)
    }
  }

  # one row per number asked for, in the order given
  empty <- .prereg_record_row(list(), fields)
  rows <- lapply(seq_along(nct), \(i) {
    id <- ids[i]
    row <- if (!is.na(id) && !is.null(records[[id]])) records[[id]] else empty
    row$id <- if (is.na(id)) nct[i] else id
    row$error <- if (is.na(id)) "not an NCT number"
                 else if (id %in% names(failed)) failed[[id]]
                 else NA_character_
    row
  })
  info <- if (length(rows)) do.call(rbind, rows) else empty[0, , drop = FALSE]
  if (!length(rows)) info$error <- character(0)
  info$url <- ifelse(is.na(ids), NA_character_, paste0("https://clinicaltrials.gov/study/", ids))
  info$registered_prospectively <- .ctgov_prospective(info$date_registered, info$date_start)
  info$days_registered_after_start <- as.integer(
    .ctgov_date(info$date_registered) - .ctgov_date(info$date_start))
  first <- c("id", "url")
  last <- c("registered_prospectively", "days_registered_after_start", "error")
  info <- info[, c(first, setdiff(names(info), c(first, last)), last), drop = FALSE]
  rownames(info) <- NULL

  if (is.null(table)) return(info)
  keep <- setdiff(names(table), setdiff(names(info), id_col))
  out <- cbind(table[, keep, drop = FALSE], info[, setdiff(names(info), "id"), drop = FALSE])
  rownames(out) <- NULL
  out
}

# The part of prereg_check's report on the study's own registrations read
# from ClinicalTrials.gov (`ct`, rows of ctgov_info() with `paper_id`): when
# each was registered and the study started, the sample size and the primary
# outcomes, to compare with the article. `list` adds the paper_id column.
.prereg_ctgov_report <- function(ct, list = FALSE) {
  when <- ifelse(is.na(ct$registered_prospectively),
                 ifelse(is.na(ct$date_start), "no start date", "the month it started"),
                 ifelse(ct$registered_prospectively, "before it started",
                        sprintf("%d days after it started", ct$days_registered_after_start)))
  start <- ifelse(ct$date_start_type %in% "ESTIMATED",
                  paste(ct$date_start, "(planned)"), ct$date_start)
  n <- ifelse(is.na(ct$sample_size), NA_character_,
              paste(ct$sample_size, ifelse(ct$sample_size_type %in% "ESTIMATED", "(planned)", "(enrolled)")))
  outcomes <- ifelse(is.na(ct$primary_outcomes), NA_character_,
                     gsub("\n", "; ", ct$primary_outcomes, fixed = TRUE))
  shown <- data.frame(
    registration = link(ct$url, ct$id),
    registered = ct$date_registered,
    study_start = start,
    registered_when = when,
    sample_size = n,
    primary_outcomes = outcomes,
    last_changed = ct$date_last_update
  )
  if (list) shown <- cbind(paper_id = ct$paper_id, shown)
  c(sprintf("The study's registration%s on ClinicalTrials.gov %s read. ClinicalTrials.gov gives the current version of a registration; a registration changed after the study started may differ from what was registered then (its history is on its page). Compare %s with the article:",
            plural(nrow(ct)), plural(nrow(ct), "was", "were"), plural(nrow(ct), "it", "them")),
    scroll_table(shown))
}
