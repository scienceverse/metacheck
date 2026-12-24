# Reading registrations on PROSPERO, the register of systematic reviews, with
# the API its public pages use (https://www.crd.york.ac.uk/PROSPERO/api/),
# one request per registration, which gives every version of it. The sections read and their fields are in
# inst/extdata/prereg_registry_fields.tsv.

# The text of a section's HTML, with a new line for each paragraph and item
.prospero_text <- function(h) {
  if (is.null(h) || is.na(h) || !nzchar(trimws(h))) return(NA_character_)
  h <- gsub("(?i)</p>|<br\\s*/?>|</li>|</h\\d>|</tr>", "\n", h, perl = TRUE)
  txt <- tryCatch(xml2::xml_text(xml2::read_html(paste0("<div>", h, "</div>"))),
                  error = \(e) gsub("<[^>]+>", " ", h))
  txt <- gsub("[ \t\r\u00a0]+", " ", txt)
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
  resp <- .prereg_get(url, "PROSPERO", headers = list(`prospero-auth-token` = token))
  if (is.character(resp)) return(resp)
  body <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = \(e) NULL)
  if (is.null(body$json)) return("PROSPERO's answer could not be read")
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
  # a few records show "01 January 1900" for the date of first submission
  # (CRD42018038040); PROSPERO opened in February 2011, so a date before 2011
  # is not a date of submission
  row$date_registered[!is.na(row$date_registered) & row$date_registered < "2011-01-01"] <- NA_character_
  # older records (most of 2011-2017) show "The record has not been
  # submitted" for the date of first submission: the date the record was
  # published is then the earliest date known for the registration
  none <- is.na(row$date_registered)
  row$date_registered[none] <- row$date_first_posted[none]
  timeline <- row$review_timeline %||% NA_character_
  row$date_start <- .prospero_date(sub(".*Start date:\\s*([^.]*).*", "\\1", timeline))
  if (!grepl("Start date:", timeline %||% "")) row$date_start <- NA_character_
  row$date_end <- .prospero_date(sub(".*End date:\\s*([^.]*).*", "\\1", timeline))
  if (!grepl("End date:", timeline %||% "")) row$date_end <- NA_character_

  # the id as PROSPERO gives it, from the record's citation
  cite <- paste(html_of("TemplateProsperoFullCitation", current), html_of("TemplateProsperoCitation", current))
  # perl = TRUE: without it the match is cut at the wrong place on Windows
  # when a name before it has characters outside the basic plane (bold
  # mathematical letters in CRD420261338806)
  crd <- regmatches(cite, regexpr("CRD4\\d{10,13}", cite, perl = TRUE))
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
  # PROSPERO registers a review until data extraction has started: that is
  # the rule when the first version says how far the review was, and the
  # start date of its timeline otherwise
  row <- .prereg_timing(row)
  if (!is.na(row$data_extraction_started_at_registration))
    row$registered_prospectively <- !row$data_extraction_started_at_registration
  row
}

#' Retrieve registrations from PROSPERO
#'
#' Reads the registrations of systematic reviews on PROSPERO, with the API
#' that PROSPERO's public pages use: one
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
#' `subgroup_analyses`, `date_registered` (first submitted; when PROSPERO shows no date of
#' submission, or one before 2011, the date the record was published),
#' `date_first_posted` (registered), `review_stage` and others, from the
#' current version, and `review_team` and `contact` (the named contact, with
#' an e-mail address), as PROSPERO makes them public.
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
#' @details Reviews in a snapshot of the whole registry are read from it, without
#' asking: set `options(metacheck.snapshot.dir = dir)` to a folder with
#' `prospero/prospero.parquet` or `prospero/prospero.rds`, as made by
#' `data-raw/prospero_snapshot.R`. Of the Parquet file only the reviews asked
#' for are read (the arrow package is needed); the R file is read whole, which
#' takes 3.5 GB of memory.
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
  fields <- .prospero_fields()
  .prereg_read(
    id, id_col, registry = "prospero", name = "PROSPERO",
    key = \(x) .prospero_key(sub("^(?i)crd", "CRD", gsub("\\s", "", x), perl = TRUE)),
    fetch = \(keys, given) {
      # asked by the CRD number when one was given, else by the record number
      g <- sub("^(?i)crd", "CRD", gsub("\\s", "", given[[1]]), perl = TRUE)
      crd <- g[grepl("^CRD4", g)]
      body <- .prospero_fetch(if (length(crd)) crd[1] else keys[1])
      out <- list(if (is.character(body)) body else .prospero_record_row(body, fields))
      names(out) <- keys[1]
      out
    },
    empty = .prospero_record_row(list(record = list(), json = list()), fields),
    url = \(id) ifelse(grepl("^CRD4", id), paste0("https://www.crd.york.ac.uk/PROSPERO/view/", id), NA_character_),
    batch = 1, wait = 0.5, cache = cache,
    # the online snapshot's files are named by the start of the CRD number;
    # a record number alone does not tell the file
    snapshot_id = \(given) {
      g <- sub("^(?i)crd", "CRD", gsub("\\s", "", given), perl = TRUE)
      g <- g[grepl("^CRD4\\d{10,13}$", g)]
      if (length(g)) g[1] else NA_character_
    })
}

# PROSPERO's rows of the fields table
.prospero_fields <- function() .prereg_registry_fields("prospero")

# The part of prereg_check's report on the review's own registrations read
# from PROSPERO (`pr`, rows of prospero_info() with `paper_id`): when each
# was registered and the review started, how far the review was when it was
# registered, and what has changed since, to compare with the article.
# `list` adds the paper_id column.
.prereg_prospero_report <- function(pr, list = FALSE) {
  when <- ifelse(is.na(pr$days_registered_after_start), "no start date",
                 ifelse(pr$days_registered_after_start < 0, "before it started",
                        ifelse(pr$days_registered_after_start == 0, "on the day it started",
                               sprintf("%d days after it started", pr$days_registered_after_start))))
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
    if (n_extract > 0) sprintf("For %d, data extraction had started when the review was registered.", n_extract),
    if (n_out > 0) sprintf("For %d, the main outcomes were changed after registration: compare the outcomes the article reports with the registered ones.", n_out))
  c(paste(sprintf("The review's registration%s on PROSPERO %s read. PROSPERO keeps every version of a registration; the stage of the review and the main outcomes are those of the first version, as registered.",
                  plural(nrow(pr)), plural(nrow(pr), "was", "were")),
          paste(notes, collapse = " "),
          sprintf("Compare %s with the article:", plural(nrow(pr), "it", "them"))),
    scroll_table(shown))
}
