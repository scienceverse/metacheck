# Reading registrations on PROSPERO, the register of systematic reviews, with
# the API its public pages use (https://www.crd.york.ac.uk/PROSPERO/api/),
# with CRD's consent for good-faith use: one request per registration, which
# gives every version of it. The sections read and their fields are in
# inst/extdata/prereg_registry_fields.tsv.

# The text of a section's HTML, with a new line for each paragraph and item
.prospero_text <- function(h) {
  if (is.null(h) || is.na(h) || !nzchar(trimws(h))) return(NA_character_)
  h <- gsub("(?i)</p>|<br\\s*/?>|</li>|</h\\d>|</tr>", "\n", h, perl = TRUE)
  txt <- tryCatch(xml2::xml_text(xml2::read_html(paste0("<div>", h, "</div>"))),
                  error = \(e) gsub("<[^>]+>", " ", h))
  txt <- gsub("[ \t\r ]+", " ", txt)
  txt <- gsub(" *\n[ \n]*", "\n", txt)
  txt <- trimws(txt)
  if (nzchar(txt)) txt else NA_character_
}

# The stages of the review the stage table marks as started or completed
# ("Pilot work completed; Formal searching/study identification started")
.prospero_stage <- function(h) {
  if (is.null(h) || is.na(h)) return(NA_character_)
  rows <- regmatches(h, gregexpr('<td class="preview-caption">.*?</td>\\s*<td class="[^"]*">.*?</td>\\s*<td class="[^"]*">', h, perl = TRUE))[[1]]
  if (!length(rows)) return(NA_character_)
  stage <- vapply(rows, \(r) {
    caption <- sub('.*?<td class="preview-caption">(.*?)</td>.*', "\\1", r, perl = TRUE)
    classes <- regmatches(r, gregexpr('<td class="[^"]*preview-(?:green|blank)[^"]*">', r, perl = TRUE))[[1]]
    ticked <- grepl("preview-green", classes)
    if (length(ticked) < 2) return(NA_character_)
    if (ticked[2]) paste(caption, "completed")
    else if (ticked[1]) paste(caption, "started")
    else NA_character_
  }, character(1), USE.NAMES = FALSE)
  stage <- stage[!is.na(stage)]
  if (length(stage)) paste(stage, collapse = "; ") else "not started"
}

# "12 February 2018" as "2018-02-12" (month names in English, whatever the
# locale)
.prospero_date <- function(x) {
  m <- regmatches(x, regexec("(\\d{1,2}) ([A-Za-z]+) (\\d{4})", x))
  vapply(m, \(p) {
    if (length(p) < 4) return(NA_character_)
    mon <- match(tolower(substr(p[3], 1, 3)), tolower(month.abb))
    if (is.na(mon)) return(NA_character_)
    sprintf("%s-%02d-%02d", p[4], mon, as.integer(p[2]))
  }, character(1))
}

# The record number of a PROSPERO id: "CRD42018089581" and "PROSPERO record
# 89581" are the same registration
.prospero_key <- function(x) {
  crd <- grepl("^CRD4\\d{10,13}$", x)
  # a record number alone, or as registration_ids() gives a record link
  rec <- grepl("^(?i:PROSPERO\\s*record\\s*)?\\d+$", x, perl = TRUE)
  num <- ifelse(crd, substring(x, 9), ifelse(rec, sub("^\\D*", "", x), NA_character_))
  out <- suppressWarnings(as.character(as.integer(num)))
  out[!grepl("^\\d+$", num)] <- NA_character_
  out
}

# One registration from PROSPERO: the parsed answer, or an error message
.prospero_fetch <- function(id) {
  url <- paste0("https://www.crd.york.ac.uk/PROSPERO/api/view/", id, "/0/0")
  # the header PROSPERO's own pages send with each request
  token <- base64enc::base64encode(charToRaw(format(round(as.numeric(Sys.time()) * 1000), scientific = FALSE)))
  resp <- tryCatch(
    .mc_request(url) |>
      httr2::req_headers(Accept = "application/json", `prospero-auth-token` = token) |>
      httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
      .http_req_retry() |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(),
    error = \(e) conditionMessage(e))
  if (is.character(resp)) return(paste("PROSPERO could not be reached:", resp))
  if (httr2::resp_status(resp) != 200)
    return(sprintf("PROSPERO answered with status %d", httr2::resp_status(resp)))
  body <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = \(e) NULL)
  if (is.null(body)) return("PROSPERO's answer could not be read")
  if (!length(body$json)) return("not found on PROSPERO")
  body
}

# The sections of a record: for each, the HTML of each version, newest first
.prospero_sections <- function(body) {
  secs <- list()
  for (b in body$json) for (cnt in b$blockcontent %||% list()) {
    key <- cnt$TemplateSection %||% ""
    ph <- cnt$PublishedHTML %||% list()
    secs[[key]] <- list(
      version = vapply(ph, \(p) paste0(p$VersionID %||% NA, ".", p$MinorVersionID %||% NA), character(1)),
      html = vapply(ph, \(p) p$PublishedHTML %||% NA_character_, character(1)))
  }
  secs
}

# One row of fields from one record: the current version, and what was
# registered first
.prospero_record_row <- function(body, fields) {
  fields <- fields[!is.na(fields$path), , drop = FALSE]
  secs <- .prospero_sections(body)
  versions <- as.character(unique(unlist(lapply(secs, `[[`, "version"))))
  versions <- versions[!grepl("NA", versions)]
  # numbered major.minor, so 1.10 comes after 1.9
  num <- vapply(strsplit(versions, ".", fixed = TRUE), \(v) as.numeric(v[1]) * 1e4 + as.numeric(v[2]), numeric(1))
  versions <- versions[order(num)]
  first <- if (length(versions)) versions[1] else NA_character_
  current <- if (length(versions)) versions[length(versions)] else NA_character_
  html_of <- function(key, version) {
    s <- secs[[key]]
    if (is.null(s) || !length(s$html)) return(NA_character_)
    i <- match(version, s$version)
    if (is.na(i)) s$html[1] else s$html[i]
  }
  value <- function(path, version) {
    if (startsWith(path, "record.")) {
      v <- body$record[[sub("^record\\.", "", path)]]
      return(if (is.null(v) || !nzchar(v)) NA_character_ else as.character(v))
    }
    h <- html_of(path, version)
    if (path == "TemplateReviewStage") .prospero_stage(h) else .prospero_text(h)
  }
  row <- lapply(fields$path, value, version = current)
  names(row) <- fields$field
  row <- as.data.frame(row, check.names = FALSE)
  for (f in c("date_registered", "date_first_posted")) row[[f]] <- .prospero_date(row[[f]])
  # in some older records the date of first submission is later than the
  # date the record was published (CRD42016034040: submitted 9 December 2018,
  # published 4 February 2016); a record is not published before it is
  # submitted, so the earlier date is taken
  later <- !is.na(row$date_registered) & !is.na(row$date_first_posted) &
    row$date_registered > row$date_first_posted
  row$date_registered[later] <- row$date_first_posted[later]
  timeline <- row$review_timeline %||% NA_character_
  row$date_start <- .prospero_date(sub(".*Start date:\\s*([^.]*).*", "\\1", timeline))
  if (!grepl("Start date:", timeline %||% "")) row$date_start <- NA_character_
  row$date_end <- .prospero_date(sub(".*End date:\\s*([^.]*).*", "\\1", timeline))
  if (!grepl("End date:", timeline %||% "")) row$date_end <- NA_character_

  # the id as PROSPERO gives it, from the record's citation
  cite <- paste(html_of("TemplateProsperoFullCitation", current), html_of("TemplateProsperoCitation", current))
  crd <- regmatches(cite, regexpr("CRD4\\d{10,13}", cite))
  row$id <- if (length(crd)) crd else NA_character_
  row$versions <- length(versions)
  row$version_current <- current
  # what was registered first, and which items have changed since
  row$review_stage_at_registration <- value("TemplateReviewStage", first)
  row$data_extraction_started_at_registration <- if (is.na(row$review_stage_at_registration)) NA else
    grepl("Data extraction", row$review_stage_at_registration)
  row$primary_outcomes_registered <- value("TemplateOutcomesMain", first)
  compare <- fields[!fields$field %in% c("date_registered", "date_first_posted", "review_stage",
                                          "revision_note", "review_timeline"), , drop = FALSE]
  changed <- compare$field[vapply(compare$path, \(p) {
    a <- value(p, first)
    b <- value(p, current)
    !identical(gsub("\\s+", " ", a %||% ""), gsub("\\s+", " ", b %||% ""))
  }, logical(1))]
  row$changed_since_registration <- if (length(changed)) paste(changed, collapse = "; ") else NA_character_
  row
}

#' Retrieve registrations from PROSPERO
#'
#' Reads the registrations of systematic reviews on PROSPERO, with the API
#' that PROSPERO's public pages use, which CRD lets good-faith tools use: one
#' request per registration, which gives every version of it. A registration
#' asked for twice (also as "CRD42018089581" and "PROSPERO record 89581") is
#' read once, and one read before in the session is not asked for again.
#'
#' The sections of the registration and the fields they are read into are in
#' `system.file("extdata", "prereg_registry_fields.tsv", package =
#' "metacheck")`: `title`, `study_type` (the review type),
#' `research_questions`, `searches`, `eligibility_population`,
#' `interventions`, `comparators`, `primary_outcomes`, `secondary_outcomes`,
#' `risk_of_bias`, `statistical_tests` (the strategy for data synthesis),
#' `subgroup_analyses`, `date_registered` (first submitted),
#' `date_first_posted` (registered), `review_stage` and others, from the
#' current version. The names and e-mail addresses of the review team are
#' not read.
#'
#' What was registered first is given too: `review_stage_at_registration`
#' (the stages that had started or were completed when the first version was
#' submitted), `data_extraction_started_at_registration`,
#' `primary_outcomes_registered`, and `changed_since_registration`, the
#' fields whose text differs between the first and the current version.
#' `versions` gives the number of versions. `date_start` and `date_end` are
#' the review's start and end dates from its timeline, and
#' `days_registered_after_start` the days between the start date and the
#' registration. PROSPERO registers a review until data extraction has
#' started, so `registered_prospectively` is `TRUE` when data extraction had
#' not started when the first version was submitted; for a record without
#' the stage of the review, when it was submitted on or before the start
#' date.
#'
#' @param id PROSPERO ids (such as "CRD42018089581" or "PROSPERO record
#'   89581"), or a table that holds them (as made by `registration_ids()`,
#'   whose rows of other registries are left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its PROSPERO ids with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("www.crd.york.ac.uk")) {
#'   prospero_info("CRD42018088609")
#' }
#' }
prospero_info <- function(id, id_col = "id", cache = FALSE) {
  table <- NULL
  if (is.data.frame(id)) {
    table <- id
    if ("registry" %in% names(table)) table <- table[table$registry %in% "prospero", , drop = FALSE]
    id <- table[[id_col]]
  }
  if (!is.character(id) && !is.factor(id) && !(is.atomic(id) && length(id) == 0))
    stop("id must be PROSPERO ids or a table that holds them.")
  given <- gsub("\\s", "", as.character(id))
  given <- sub("^(?i)crd", "CRD", given, perl = TRUE)
  keys <- .prospero_key(given)

  fields <- .prospero_fields()
  wanted <- unique(keys[!is.na(keys)])
  records <- list()
  failed <- character(0)
  asked <- 0
  for (k in wanted) {
    rec <- .prospero_session[[k]]
    if (is.null(rec) && isTRUE(cache)) rec <- .repo_info_cache_get("prospero", k)
    if (!is.null(rec)) {
      records[[k]] <- rec
      next
    }
    # ask by the CRD number when one was given, else by the record number
    crd <- given[keys %in% k & grepl("^CRD4", given)]
    if (asked > 0) Sys.sleep(0.5)
    asked <- asked + 1
    body <- .prospero_fetch(if (length(crd)) crd[1] else k)
    if (is.character(body)) {
      failed[k] <- body
      next
    }
    rec <- .prospero_record_row(body, fields)
    records[[k]] <- rec
    .prospero_session[[k]] <- rec
    if (isTRUE(cache)) .repo_info_cache_put("prospero", k, rec)
  }

  empty <- .prospero_record_row(list(record = list(), json = list()), fields)
  rows <- lapply(seq_along(given), \(i) {
    k <- keys[i]
    row <- if (!is.na(k) && !is.null(records[[k]])) records[[k]] else empty
    if (is.na(row$id)) row$id <- given[i]
    row$error <- if (is.na(k)) "not a PROSPERO id"
                 else if (k %in% names(failed)) failed[[k]]
                 else NA_character_
    row
  })
  info <- if (length(rows)) do.call(rbind, rows) else empty[0, , drop = FALSE]
  if (!length(rows)) info$error <- character(0)
  info$url <- ifelse(is.na(info$error) | grepl("^CRD4", info$id),
                     paste0("https://www.crd.york.ac.uk/PROSPERO/view/", info$id), NA_character_)
  info$url[is.na(keys)] <- NA_character_
  # PROSPERO registers a review until data extraction has started: that is
  # the rule when the first version says how far the review was, and the
  # start date of its timeline otherwise
  info$registered_prospectively <- ifelse(
    is.na(info$data_extraction_started_at_registration),
    .ctgov_prospective(info$date_registered, info$date_start),
    !info$data_extraction_started_at_registration)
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

# Records already read this session, by record number
.prospero_session <- new.env(parent = emptyenv())

# PROSPERO's rows of the fields table
.prospero_fields <- function() .prereg_registry_fields("prospero")

# The part of prereg_check's report on the review's own registrations read
# from PROSPERO (`pr`, rows of prospero_info() with `paper_id`): when each
# was registered and the review started, how far the review was when it was
# registered, and what has changed since, to compare with the article.
# `list` adds the paper_id column.
.prereg_prospero_report <- function(pr, list = FALSE) {
  when <- ifelse(is.na(pr$days_registered_after_start), "no start date",
                 ifelse(pr$days_registered_after_start <= 0, "before it started",
                        sprintf("%d days after it started", pr$days_registered_after_start)))
  changed <- ifelse(pr$versions <= 1, "one version",
                    ifelse(is.na(pr$changed_since_registration), "nothing",
                           gsub("_", " ", pr$changed_since_registration)))
  outcomes <- gsub("\n", " ", pr$primary_outcomes_registered, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(pr$url, pr$id),
    registered = pr$date_registered,
    review_start = pr$date_start,
    registered_when = when,
    stage_when_registered = pr$review_stage_at_registration,
    changed_since = changed,
    main_outcomes_registered = outcomes
  )
  if (list) shown <- cbind(paper_id = pr$paper_id, shown)
  n_extract <- sum(pr$data_extraction_started_at_registration %in% TRUE)
  n_out <- sum(grepl("\\bprimary_outcomes\\b", pr$changed_since_registration))
  notes <- c(
    if (n_extract > 0) sprintf("For %d, data extraction had started when the review was registered; PROSPERO registers a review before data extraction starts.", n_extract),
    if (n_out > 0) sprintf("For %d, the main outcomes were changed after registration: compare the outcomes the article reports with the registered ones.", n_out))
  c(paste(sprintf("The review's registration%s on PROSPERO %s read. PROSPERO keeps every version of a registration; the stage of the review and the main outcomes are those of the first version, as registered.",
                  plural(nrow(pr)), plural(nrow(pr), "was", "were")),
          paste(notes, collapse = " "),
          sprintf("Compare %s with the article:", plural(nrow(pr), "it", "them"))),
    scroll_table(shown))
}
