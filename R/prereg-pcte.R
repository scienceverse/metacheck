# Reading registrations on PreclinicalTrials.eu, the register of animal
# studies. Its API gives all published protocols in one request, with their
# revisions, so the protocols are asked for once per session. The items read
# and their fields are in inst/extdata/prereg_registry_fields.tsv.

# A PreclinicalTrials.eu id ("PCTE0000405")
.pcte_key <- function(x) {
  x <- toupper(gsub("\\s", "", x))
  ifelse(grepl("^PCTE\\d{7}$", x), x, NA_character_)
}

# All published protocols, named by id, or an error message
.pcte_fetch <- function() {
  resp <- .prereg_get("https://preclinicaltrials.eu/api/protocols", "PreclinicalTrials.eu")
  if (is.character(resp)) return(resp)
  body <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = \(e) NULL)
  if (is.null(body$protocols)) return("PreclinicalTrials.eu's answer could not be read")
  protocols <- body$protocols
  names(protocols) <- vapply(protocols, \(p) p$pct_id %||% NA_character_, character(1))
  protocols
}

# The text of an item's value: HTML as text, a list of choices or of
# records (study arms, centres) one per line
.pcte_text <- function(v) {
  if (is.null(v)) return(character(0))
  if (is.list(v)) {
    v <- vapply(v, \(x) if (is.list(x)) paste(unlist(x), collapse = ", ") else as.character(x), character(1))
    return(v[nzchar(v)])
  }
  v <- as.character(v)
  if (grepl("<[a-z]", v)) v <- .prospero_text(v)
  if (is.na(v) || !nzchar(v)) character(0) else gsub("_", " ", v)
}

# One row of fields from one protocol (or an empty list for the empty row):
# the current version, and what was registered, from the revisions
.pcte_record_row <- function(protocol, fields) {
  details <- list()
  for (d in protocol$details %||% list()) details[[d$key]] <- d$value
  value <- function(path) {
    if (startsWith(path, "record.")) return(.pcte_text(protocol[[sub("^record\\.", "", path)]]))
    .pcte_text(details[[path]])
  }
  row <- .prereg_fields_row(fields, value)
  # the first old value of an item that was changed is the value registered
  revisions <- protocol$revisions %||% list()
  revisions <- revisions[order(vapply(revisions, \(r) r$created_at %||% "", character(1)))]
  first_old <- list()
  for (r in revisions) for (ch in r$changes %||% list())
    if (is.null(first_old[[ch$key]])) first_old[[ch$key]] <- list(ch$old_value)
  registered <- function(key, field) {
    if (is.null(first_old[[key]])) return(row[[field]])
    v <- .pcte_text(first_old[[key]][[1]])
    if (length(v)) paste(v, collapse = "\n") else NA_character_
  }
  row$research_questions_registered <- registered("hypothesis", "research_questions")
  row$primary_outcomes_registered <- registered("primary_readout_parameter", "primary_outcomes")
  row$date_start_registered <- registered("start_date", "date_start")
  # the items of the study (not its status, embargo or links) changed since
  study <- fields$path[!is.na(fields$path) & !startsWith(fields$path, "record.") &
                         !fields$path %in% c("study_status", "link_to_data", "link_to_publication")]
  changed <- fields$field[match(intersect(study, names(first_old)), fields$path)]
  row$changed_since_registration <- if (length(changed)) paste(changed, collapse = "; ") else NA_character_
  row$revisions <- length(revisions)
  # registered before the study started, as first planned
  .prereg_timing(row, start = row$date_start_registered)
}

#' Retrieve registrations from PreclinicalTrials.eu
#'
#' Reads the registrations of animal studies on PreclinicalTrials.eu. Its
#' API gives all published protocols in one request, so they are asked for
#' once per session, however many are read.
#'
#' The fields are read from the current version: `title`,
#' `research_questions` (the hypothesis), `species`, `interventions` (the
#' study arms), `primary_outcomes` (the primary readout parameter),
#' `study_design_overview` (the experimental design), `power_analysis` (the
#' sample size calculation), `sample_size` (the sum of animals),
#' `randomization`, `blinding`, `ethics_approval` and others, as listed in
#' `system.file("extdata", "prereg_registry_fields.tsv", package =
#' "metacheck")`. PreclinicalTrials.eu keeps each change to a protocol, so
#' what was registered is given too: `research_questions_registered`,
#' `primary_outcomes_registered`, `date_start_registered`, and
#' `changed_since_registration`, the items of the study changed since.
#' `registered_prospectively` is `TRUE` when the protocol was registered on
#' or before the start date it was registered with.
#'
#' @param id PreclinicalTrials.eu ids (such as "PCTE0000405"), or a table
#'   that holds them (as made by `registration_ids()`, whose rows of other
#'   registries are left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its PreclinicalTrials.eu ids
#'   with these columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("preclinicaltrials.eu")) {
#'   pcte_info("PCTE0000405")
#' }
#' }
pcte_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("pcte")
  .prereg_read(
    id, id_col, registry = "pcte", name = "PreclinicalTrials.eu",
    key = .pcte_key,
    fetch = \(keys, given) {
      # all protocols come in one request, kept for the session
      session <- .prereg_session_env("pcte_all")
      all <- session$protocols
      if (is.null(all)) {
        all <- .pcte_fetch()
        if (is.character(all)) return(all)
        session$protocols <- all
      }
      lapply(all[intersect(keys, names(all))], .pcte_record_row, fields = fields)
    },
    empty = .pcte_record_row(list(), fields),
    url = \(id) paste0("https://preclinicaltrials.eu/database/", id),
    batch = 10000, cache = cache)
}

# The part of prereg_check's report on the study's own registrations read
# from PreclinicalTrials.eu (`pc`, rows of pcte_info() with `paper_id`).
# `list` adds the paper_id column.
.prereg_pcte_report <- function(pc, list = FALSE) {
  when <- ifelse(is.na(pc$registered_prospectively), "no start date",
                 ifelse(pc$registered_prospectively,
                        ifelse(pc$days_registered_after_start %in% 0, "on the day it started", "before it started"),
                        sprintf("%d days after it started", pc$days_registered_after_start)))
  outcomes <- gsub("\n", " ", pc$primary_outcomes_registered, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(pc$url, pc$id),
    registered = pc$date_registered,
    study_start = pc$date_start_registered,
    registered_when = when,
    sample_size = .prereg_sample_shown(pc),
    changed_since = ifelse(is.na(pc$changed_since_registration), "nothing",
                           gsub("_", " ", pc$changed_since_registration)),
    primary_outcomes_registered = outcomes
  )
  if (list) shown <- cbind(paper_id = pc$paper_id, shown)
  n_out <- sum(grepl("\\bprimary_outcomes\\b", pc$changed_since_registration))
  c(paste(sprintf("The study's registration%s on PreclinicalTrials.eu %s read. PreclinicalTrials.eu keeps each change to a protocol; the primary readout shown is the one first registered.",
                  plural(nrow(pc)), plural(nrow(pc), "was", "were")),
          if (n_out > 0) sprintf("For %d, the primary readout parameter was changed after registration: compare the outcomes the article reports with the registered ones.", n_out) else "",
          sprintf("Compare %s with the article:", plural(nrow(pc), "it", "them"))),
    scroll_table(shown))
}
