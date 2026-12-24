# Reading registrations in CTIS, the EU's Clinical Trials Information System
# (trials under the Clinical Trials Regulation, from 2023), with its public
# API, one request per trial. The items read and their fields are in
# inst/extdata/prereg_registry_fields.tsv.

# An EU CT number ("2023-507164-39-00")
.ctis_key <- function(x) {
  x <- gsub("\\s", "", x)
  ifelse(grepl("^\\d{4}-5\\d{5}-\\d{2}-\\d{2}$", x), x, NA_character_)
}

# One trial: the parsed answer, or an error message
.ctis_fetch <- function(id) {
  resp <- .prereg_get(paste0("https://euclinicaltrials.eu/ctis-public-api/retrieve/", id), "CTIS")
  if (is.character(resp)) return(resp)
  body <- .prereg_json(resp)
  if (is.null(body)) return("CTIS's answer could not be read")
  # CTIS answers {} for a number it does not have
  if (!length(body)) return("not found on CTIS")
  if (is.null(body$ctNumber)) return("CTIS's answer could not be read")
  body
}

# One row of fields from one trial (or an empty list for the empty row)
.ctis_record_row <- function(record, fields) {
  row <- .prereg_record_row(record, fields)
  apps <- record$authorizedApplication$applicationInfo %||% list()
  initial <- Filter(\(a) identical(a$type, "INITIAL"), apps)
  row$date_registered <- if (length(initial)) substr(initial[[1]]$submissionDate %||% NA_character_, 1, 10) else NA_character_
  row$date_authorised <- substr(row$date_authorised, 1, 10)
  counts <- .json_path(record, "authorizedApplication.authorizedPartsII[].recruitmentSubjectCount")
  row$sample_size <- if (length(counts)) as.integer(sum(as.numeric(counts))) else NA_integer_
  # the scientific contact, with an e-mail address when it is public
  sci <- record$authorizedApplication$authorizedPartI$sponsors %||% list()
  sci <- unlist(lapply(sci, \(s) lapply(s$scientificContacts %||% list(), \(c)
    paste(c(c$functionalName, c$functionalEmailAddress), collapse = ", "))))
  row$contact <- if (length(sci)) paste(unique(sci), collapse = "\n") else NA_character_
  row$transitioned <- if (length(record)) isTRUE(record$authorizedApplication$eudraCt$isTransitioned) else NA
  # a trial moved from EudraCT was registered there; its first submission
  # to CTIS is the date of the move
  if (row$transitioned %in% TRUE) {
    row$date_registered <- NA_character_
    .prereg_timing(row, registered = NA_character_)
  } else {
    .prereg_timing(row)
  }
}

#' Retrieve registrations from CTIS
#'
#' Reads trial registrations in CTIS, the EU's Clinical Trials Information
#' System (EU CT numbers, such as "2023-507164-39-00", of trials under the
#' Clinical Trials Regulation), with its public API, one request per trial. A
#' registration asked for twice is read once, and one read before in the
#' session is not asked for again.
#'
#' The fields are read from the authorised application: `title`,
#' `research_questions` (the main objective), `conditions`,
#' `primary_outcomes` (the primary end points), `secondary_outcomes`,
#' `eligibility_inclusion`, `interventions`, `sample_size` (the sum over the
#' member states), `documents`, `contact` (the scientific contact) and
#' others, as listed in `system.file("extdata",
#' "prereg_registry_fields.tsv", package = "metacheck")`. CTIS publishes the
#' objectives and end points of a phase I trial only 30 months after it
#' ends.
#'
#' `date_registered` is the date of the first submission and `date_start`
#' the start of the trial in the EU; `registered_prospectively` is `TRUE`
#' when it was submitted on or before that date. A trial moved from EudraCT
#' (`transitioned`) was registered there, and its first submission to CTIS
#' is the date of the move: for it, `date_registered` and
#' `registered_prospectively` are `NA`, and `eudract_number` gives its
#' EudraCT number (see [euctr_info()]).
#'
#' @param id EU CT numbers, or a table that holds them (as made by
#'   `registration_ids()`, whose rows of other registries are left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its EU CT numbers with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("euclinicaltrials.eu")) {
#'   ctis_info("2023-507164-39-00")
#' }
#' }
ctis_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("ctis")
  .prereg_read(
    id, id_col, registry = "ctis", name = "CTIS",
    key = .ctis_key,
    fetch = \(keys, given) {
      rec <- .ctis_fetch(keys[1])
      out <- list(if (is.character(rec)) rec else .ctis_record_row(rec, fields))
      names(out) <- keys[1]
      out
    },
    empty = .ctis_record_row(list(), fields),
    url = \(id) paste0("https://euclinicaltrials.eu/search-for-clinical-trials/?lang=en&EUCT=", id),
    batch = 1, wait = 1, cache = cache)
}

# The part of prereg_check's report on the study's own registrations read
# from CTIS (`ct`, rows of ctis_info() with `paper_id`). `list` adds the
# paper_id column.
.prereg_ctis_report <- function(ct, list = FALSE) {
  when <- ifelse(ct$transitioned %in% TRUE, paste("moved from EudraCT", ct$eudract_number),
                 ifelse(is.na(ct$registered_prospectively), "no start date",
                        ifelse(ct$registered_prospectively,
                               ifelse(ct$days_registered_after_start %in% 0, "on the day it started", "before it started"),
                               sprintf("%d days after it started", ct$days_registered_after_start))))
  outcomes <- gsub("\n", " ", ct$primary_outcomes, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(ct$url, ct$id),
    registered = ct$date_registered,
    study_start = ct$date_start,
    registered_when = when,
    sample_size = ct$sample_size,
    primary_outcomes = outcomes
  )
  if (list) shown <- cbind(paper_id = ct$paper_id, shown)
  n_moved <- sum(ct$transitioned %in% TRUE)
  c(paste(sprintf("The study's registration%s in CTIS %s read.", plural(nrow(ct)), plural(nrow(ct), "was", "were")),
          if (n_moved > 0) sprintf("%d %s moved from the EU Clinical Trials Register (EudraCT), where it was first registered: when it was registered is in its EudraCT record.", n_moved, plural(n_moved, "was", "were")) else "",
          sprintf("Compare %s with the article:", plural(nrow(ct), "it", "them"))),
    scroll_table(shown))
}
