# Reading registrations on DRKS, the German Clinical Trials Register, from
# the public page of each trial, one every 10 seconds as DRKS's robots.txt
# asks. The items read and their fields are in
# inst/extdata/prereg_registry_fields.tsv.

# The number of a DRKS id ("DRKS00023505", "DRKS 00023505")
.drks_key <- function(x) {
  x <- toupper(gsub("\\s", "", x))
  ifelse(grepl("^DRKS\\d{8}$", x), x, NA_character_)
}

# The page of one trial: the parsed page, or an error message
.drks_fetch <- function(id) {
  doc <- .prereg_get_html(paste0("https://drks.de/search/en/trial/", id), "DRKS")
  if (is.character(doc)) return(doc)
  if (!length(xml2::xml_find_all(doc, "//dt[normalize-space()='DRKS-ID:']")))
    return(if (grepl("No study data", xml2::xml_text(doc), fixed = TRUE)) "not found on DRKS" else
      "DRKS's answer could not be read")
  doc
}

# One row of fields from one trial's page (or NULL for the empty row)
.drks_record_row <- function(doc, fields) {
  row <- .prereg_fields_row(fields, \(path) .prereg_html_value(doc, path))
  # an address is given one line at a time
  for (f in c("sponsor", "contact")) row[[f]] <- gsub("\n", ", ", row[[f]], fixed = TRUE)
  # the planned start date when there is no actual one
  row$date_start_type <- ifelse(is.na(row$date_start), ifelse(is.na(row$date_start_planned), NA, "planned"), "actual")
  row$date_start <- ifelse(is.na(row$date_start), row$date_start_planned, row$date_start)
  .prereg_timing(row)
}

#' Retrieve registrations from DRKS
#'
#' Reads trial registrations on DRKS, the German Clinical Trials Register,
#' from the public page of each trial: one request every 10 seconds, as
#' DRKS asks of robots. A registration asked for twice is read once, and one
#' read before in the session is not asked for again.
#'
#' The items of the registration and the fields they are read into are in
#' `system.file("extdata", "prereg_registry_fields.tsv", package =
#' "metacheck")`: `title`, `description`, `conditions`, `interventions`,
#' `primary_outcomes`, `secondary_outcomes`, `study_type`, `randomization`,
#' `blinding`, `sample_size`, `eligibility_inclusion`, `ethics_approval`,
#' `data_sharing`, `contact` (the contact for scientific queries; DRKS shows
#' no e-mail address) and others, from the current version.
#' `registration_type` is DRKS's own label ("Prospective" or
#' "Retrospective"). `date_start` is the actual start date, or the planned
#' one when there is none (`date_start_type`); `registered_prospectively` is
#' `TRUE` when the trial was registered on or before that date, and
#' `days_registered_after_start` gives the days between them. DRKS keeps
#' earlier versions of a registration, which are not read.
#'
#' @param id DRKS ids (such as "DRKS00023505"), or a table that holds them
#'   (as made by `registration_ids()`, whose rows of other registries are
#'   left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its DRKS ids with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("drks.de")) {
#'   drks_info("DRKS00023505")
#' }
#' }
drks_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("drks")
  .prereg_read(
    id, id_col, registry = "drks", name = "DRKS",
    key = .drks_key,
    fetch = \(keys, given) {
      doc <- .drks_fetch(keys[1])
      out <- list(if (is.character(doc)) doc else .drks_record_row(doc, fields))
      names(out) <- keys[1]
      out
    },
    empty = .drks_record_row(NULL, fields),
    url = \(id) paste0("https://drks.de/search/en/trial/", id),
    batch = 1, wait = 10, cache = cache)
}

# The part of prereg_check's report on the study's own registrations read
# from DRKS (`dr`, rows of drks_info() with `paper_id`). `list` adds the
# paper_id column.
.prereg_drks_report <- function(dr, list = FALSE) {
  when <- ifelse(is.na(dr$registered_prospectively), "no start date",
                 ifelse(dr$registered_prospectively,
                        ifelse(dr$days_registered_after_start %in% 0, "on the day it started", "before it started"),
                        sprintf("%d days after it started", dr$days_registered_after_start)))
  outcomes <- gsub("\n", " ", dr$primary_outcomes, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(dr$url, dr$id),
    registered = dr$date_registered,
    study_start = ifelse(dr$date_start_type %in% "planned", paste(dr$date_start, "(planned)"), dr$date_start),
    registered_when = when,
    sample_size = dr$sample_size,
    primary_outcomes = outcomes,
    last_changed = dr$date_last_update
  )
  if (list) shown <- cbind(paper_id = dr$paper_id, shown)
  c(sprintf("The study's registration%s on DRKS %s read. The page gives the current version of a registration; DRKS keeps the earlier versions on the registration's page (Version History). Compare %s with the article:",
            plural(nrow(dr)), plural(nrow(dr), "was", "were"), plural(nrow(dr), "it", "them")),
    scroll_table(shown))
}
