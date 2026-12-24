# Reading registrations on the AEA RCT Registry from the public page of each
# trial. The items read and their fields are in
# inst/extdata/prereg_registry_fields.tsv.

# An AEA RCT Registry id ("AEARCTR-0001234")
.aea_key <- function(x) {
  x <- toupper(gsub("\\s", "", x))
  ifelse(grepl("^AEARCTR-\\d{7}$", x), x, NA_character_)
}

# The page of one trial: the parsed page, or an error message
.aea_fetch <- function(id) {
  num <- as.integer(sub("^AEARCTR-", "", id))
  doc <- .prereg_get_html(paste0("https://www.socialscienceregistry.org/trials/", num), "the AEA RCT Registry")
  if (is.character(doc)) return(doc)
  if (!length(xml2::xml_find_all(doc, "//div[@class='field-label'][normalize-space()='RCT ID']")))
    return(if (grepl("Trial not found", xml2::xml_text(doc), fixed = TRUE)) "not found on the AEA RCT Registry" else
      "the AEA RCT Registry's answer could not be read")
  doc
}

# "July 26, 2016" or "July 26, 2016,  2:47 PM EDT" as "2016-07-26"
.aea_date <- function(x) {
  m <- regmatches(x, regexec("([A-Za-z]+) (\\d{1,2}), (\\d{4})", x))
  vapply(m, \(p) {
    if (length(p) < 4) return(NA_character_)
    mon <- match(tolower(substr(p[2], 1, 3)), tolower(month.abb))
    if (is.na(mon)) return(NA_character_)
    sprintf("%s-%02d-%02d", p[4], mon, as.integer(p[3]))
  }, character(1))
}

# One row of fields from one trial's page (or NULL for the empty row)
.aea_record_row <- function(doc, fields) {
  row <- .prereg_fields_row(fields, \(path) .prereg_html_value(doc, path))
  for (f in c("date_registered", "date_first_posted")) row[[f]] <- .aea_date(row[[f]])
  row$contact <- gsub("\n", ", ", row$contact, fixed = TRUE)
  # a pre-analysis plan the registry gives only on request
  hidden <- grepl("unavailable to the public", row$statistical_tests, fixed = TRUE)
  row$analysis_plan <- if (is.na(row$statistical_tests)) "none" else if (hidden) "on request" else "public"
  if (hidden) row$statistical_tests <- NA_character_
  .prereg_timing(row)
}

#' Retrieve registrations from the AEA RCT Registry
#'
#' Reads registrations on the AEA RCT Registry, the American Economic
#' Association's registry of randomised trials in the social sciences, from
#' the public page of each trial, one request per trial. A registration asked
#' for twice is read once, and one read before in the session is not asked
#' for again.
#'
#' The fields are read from the current version: `title`, `description`
#' (the abstract), `interventions`, `primary_outcomes`, `secondary_outcomes`,
#' `study_design_overview` (the experimental design), `randomization`,
#' `sample_size` (the planned number of observations: the first number of the
#' answer, which `sample_size_text` gives as written), `power_analysis` (the
#' minimum detectable effect size), `statistical_tests` (the documents of a
#' pre-analysis plan, when it is public; `analysis_plan` says whether there
#' is one, and whether it is public or given on request), `contact` (the principal investigator) and
#' others, as listed in `system.file("extdata",
#' "prereg_registry_fields.tsv", package = "metacheck")`. `date_registered`
#' is the initial registration date and `date_start` the start date of the
#' trial; `registered_prospectively` is `TRUE` when it was registered on or
#' before that date. The registry keeps earlier versions of a registration,
#' which are not read.
#'
#' @param id AEA RCT Registry ids (such as "AEARCTR-0001234"), or a table that
#'   holds them (as made by `registration_ids()`, whose rows of other
#'   registries are left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its AEA ids with these columns
#'   added.
#' @export
#' @examples
#' \donttest{
#' if (online("www.socialscienceregistry.org")) {
#'   aea_info("AEARCTR-0001234")
#' }
#' }
aea_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("aea")
  .prereg_read(
    id, id_col, registry = "aea", name = "AEA RCT Registry",
    key = .aea_key,
    fetch = \(keys, given) {
      doc <- .aea_fetch(keys[1])
      out <- list(if (is.character(doc)) doc else .aea_record_row(doc, fields))
      names(out) <- keys[1]
      out
    },
    empty = .aea_record_row(NULL, fields),
    url = \(id) paste0("https://www.socialscienceregistry.org/trials/", suppressWarnings(as.integer(sub("^AEARCTR-", "", id)))),
    batch = 1, wait = 1, cache = cache)
}

# The part of prereg_check's report on the study's own registrations read
# from the AEA RCT Registry (`ae`, rows of aea_info() with `paper_id`).
# `list` adds the paper_id column.
.prereg_aea_report <- function(ae, list = FALSE) {
  when <- ifelse(is.na(ae$registered_prospectively), "no start date",
                 ifelse(ae$registered_prospectively,
                        ifelse(ae$days_registered_after_start %in% 0, "on the day it started", "before it started"),
                        sprintf("%d days after it started", ae$days_registered_after_start)))
  outcomes <- gsub("\n", " ", ae$primary_outcomes, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(ae$url, ae$id),
    registered = ae$date_registered,
    study_start = ae$date_start,
    registered_when = when,
    sample_size = .prereg_sample_shown(ae),
    primary_outcomes = outcomes,
    analysis_plan = ae$analysis_plan
  )
  if (list) shown <- cbind(paper_id = ae$paper_id, shown)
  c(sprintf("The study's registration%s on the AEA RCT Registry %s read. The page gives the current version of a registration; the registry keeps the earlier versions (the registration's history). Compare %s with the article:",
            plural(nrow(ae)), plural(nrow(ae), "was", "were"), plural(nrow(ae), "it", "them")),
    scroll_table(shown))
}
