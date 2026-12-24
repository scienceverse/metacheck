# Reading registrations on ISRCTN with its API (https://www.isrctn.com/api/),
# up to 40 trials in one request. The items read and their fields are in
# inst/extdata/prereg_registry_fields.tsv. ISRCTN keeps the history of a
# record in its text ("Current primary outcome measure as of 30/04/2024: ...
# Previous primary outcome measure: ..."), so the text as registered is read
# from there.

# The number of an ISRCTN id ("ISRCTN17573805", "ISRCTN 17573805")
.isrctn_key <- function(x) {
  x <- gsub("\\s", "", x)
  ifelse(grepl("^(?i:ISRCTN)?\\d{8}$", x, perl = TRUE), sub("^\\D*", "", x), NA_character_)
}

# The trials with these numbers: a list of their fullTrial nodes (namespace
# stripped) named by number, or an error message
.isrctn_fetch <- function(keys) {
  # a query of bare numbers joined by OR finds the trials with these numbers
  # (and those that mention them, which are left out)
  url <- paste0("https://www.isrctn.com/api/query/format/default?q=",
                utils::URLencode(paste(keys, collapse = " OR "), reserved = TRUE),
                "&limit=", 2 * length(keys) + 10)
  resp <- .prereg_get(url, "ISRCTN", accept = "application/xml")
  if (is.character(resp)) return(resp)
  doc <- tryCatch(xml2::read_xml(httr2::resp_body_string(resp, encoding = "UTF-8")),
                  error = \(e) NULL)
  if (is.null(doc) || xml2::xml_name(doc) != "allTrials") return("ISRCTN's answer could not be read")
  xml2::xml_ns_strip(doc)
  trials <- xml2::xml_find_all(doc, "//fullTrial")
  nums <- xml2::xml_text(xml2::xml_find_first(trials, "trial/isrctn"))
  out <- lapply(seq_along(trials), \(i) trials[[i]])
  names(out) <- nums
  out[names(out) %in% keys]
}

# The public contacts of a trial: "Miss Lucy Ellis (Scientific),
# lucy@example.org"
.isrctn_contacts <- function(trial) {
  contacts <- xml2::xml_find_all(trial, "contact")
  txt <- vapply(contacts, \(cn) {
    privacy <- xml2::xml_text(xml2::xml_find_first(cn, "privacy"))
    if (!is.na(privacy) && !privacy %in% "Public") return(NA_character_)
    part <- \(p) {
      v <- xml2::xml_text(xml2::xml_find_all(cn, p))
      v <- trimws(v[nzchar(trimws(v))])
      if (length(v)) paste(v, collapse = ", ") else NA_character_
    }
    name <- paste(stats::na.omit(c(part("title"), part("forename"), part("surname"))), collapse = " ")
    role <- part("contactTypes/contactType")
    email <- part("contactDetails/email")
    paste0(name, if (!is.na(role)) paste0(" (", role, ")"), if (!is.na(email)) paste0(", ", email))
  }, character(1))
  txt[!is.na(txt) & nzchar(txt)]
}

# One row of fields from one trial (a fullTrial node, or NULL for the empty
# row): the current text, and what was registered first
.isrctn_record_row <- function(trial, fields) {
  fields <- fields[!is.na(fields$path), , drop = FALSE]
  registered <- list()
  changed <- character(0)
  value <- function(path) {
    if (is.null(trial)) return(character(0))
    if (path == "contact") return(.isrctn_contacts(trial))
    v <- xml2::xml_text(xml2::xml_find_all(trial, path))
    v <- v[nzchar(trimws(v))]
    # the current text of an item that keeps its history, and the first one
    hist <- lapply(v, .prereg_inline_history)
    registered[[path]] <<- vapply(hist, `[[`, character(1), "registered")
    if (any(vapply(hist, `[[`, logical(1), "changed"))) changed <<- c(changed, path)
    vapply(hist, `[[`, character(1), "current")
  }
  row <- .prereg_fields_row(fields, value)
  for (f in c("date_registered", "date_start", "date_recruitment_end", "date_completion", "date_last_update"))
    row[[f]] <- substr(row[[f]], 1, 10)
  num <- if (is.null(trial)) character(0) else xml2::xml_text(xml2::xml_find_first(trial, "trial/isrctn"))
  row$id <- if (length(num) && !is.na(num)) paste0("ISRCTN", num) else NA_character_
  first_text <- \(field) {
    v <- registered[[fields$path[fields$field == field]]]
    if (length(v)) paste(trimws(v), collapse = "\n") else NA_character_
  }
  row$research_questions_registered <- first_text("research_questions")
  row$primary_outcomes_registered <- first_text("primary_outcomes")
  # (the first field of a path that fills two, such as the sample size)
  changed <- unique(fields$field[match(changed, fields$path)])
  row$changed_since_registration <- if (length(changed)) paste(changed, collapse = "; ") else NA_character_
  # ISRCTN calls a trial prospectively registered when its number was
  # assigned before recruitment started
  .prereg_timing(row)
}

#' Retrieve registrations from ISRCTN
#'
#' Reads trial registrations on ISRCTN with its API, up to 40 in one request.
#' A registration asked for twice is read once, and one read before in the
#' session is not asked for again.
#'
#' The items of the registration and the fields they are read into are in
#' `system.file("extdata", "prereg_registry_fields.tsv", package =
#' "metacheck")`: `title`, `research_questions` (the study hypothesis),
#' `study_type`, `study_design_overview`, `interventions`,
#' `primary_outcomes`, `secondary_outcomes`, `eligibility_inclusion`,
#' `sample_size` (the target number of participants: the first number of the
#' answer, which `sample_size_text` gives as written), `ethics_approval`,
#' `data_sharing`, `documents` (attached files, such as the protocol),
#' `contact` (the name, role and e-mail address of each contact ISRCTN makes
#' public) and others, with the current text.
#'
#' ISRCTN keeps the history of a registration in its text ("Current primary
#' outcome measure as of 30/04/2024: ... Previous primary outcome measure:
#' ..."). The fields give the current text; `primary_outcomes_registered` and
#' `research_questions_registered` give the first text, as registered, and
#' `changed_since_registration` the fields whose text was changed.
#'
#' `date_registered` is the date the ISRCTN number was assigned, and
#' `date_start` the start of recruitment, which is what ISRCTN goes by when
#' it calls a trial prospectively registered: `registered_prospectively` is
#' `TRUE` when the number was assigned on or before that date, and
#' `days_registered_after_start` gives the days between them.
#'
#' @param id ISRCTN ids (such as "ISRCTN17573805"), or a table that holds
#'   them (as made by `registration_ids()`, whose rows of other registries are
#'   left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its ISRCTN ids with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("www.isrctn.com")) {
#'   isrctn_info("ISRCTN17573805")
#' }
#' }
isrctn_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .isrctn_fields()
  .prereg_read(
    id, id_col, registry = "isrctn", name = "ISRCTN",
    key = .isrctn_key,
    fetch = \(keys, given) {
      trials <- .isrctn_fetch(keys)
      if (is.character(trials)) return(trials)
      lapply(trials, .isrctn_record_row, fields = fields)
    },
    empty = .isrctn_record_row(NULL, fields),
    url = \(id) paste0("https://www.isrctn.com/", id),
    batch = 40, wait = 1, cache = cache)
}

# ISRCTN's rows of the fields table
.isrctn_fields <- function() .prereg_registry_fields("isrctn")

# The part of prereg_check's report on the study's own registrations read
# from ISRCTN (`ir`, rows of isrctn_info() with `paper_id`): when each was
# registered and recruitment started, and what has changed since, to compare
# with the article. `list` adds the paper_id column.
.prereg_isrctn_report <- function(ir, list = FALSE) {
  when <- ifelse(is.na(ir$registered_prospectively), "no start date",
                 ifelse(ir$registered_prospectively,
                        ifelse(ir$days_registered_after_start %in% 0, "on the day recruitment started", "before recruitment started"),
                        sprintf("%d days after recruitment started", ir$days_registered_after_start)))
  outcomes <- gsub("\n", " ", ir$primary_outcomes_registered, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(ir$url, ir$id),
    registered = ir$date_registered,
    recruitment_start = ir$date_start,
    registered_when = when,
    sample_size = .prereg_sample_shown(ir),
    changed_since = ifelse(is.na(ir$changed_since_registration), "nothing",
                           gsub("_", " ", ir$changed_since_registration)),
    primary_outcomes_registered = outcomes
  )
  if (list) shown <- cbind(paper_id = ir$paper_id, shown)
  n_out <- sum(grepl("\\bprimary_outcomes\\b", ir$changed_since_registration))
  c(paste(sprintf("The study's registration%s on ISRCTN %s read. ISRCTN keeps the earlier text of a changed item in the registration; the primary outcomes shown are those first registered.",
                  plural(nrow(ir)), plural(nrow(ir), "was", "were")),
          if (n_out > 0) sprintf("For %d, the primary outcomes were changed after registration: compare the outcomes the article reports with the registered ones.", n_out) else "",
          sprintf("Compare %s with the article:", plural(nrow(ir), "it", "them"))),
    scroll_table(shown))
}
