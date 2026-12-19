# Reading registrations of the registries in the WHO network (ANZCTR,
# ChiCTR, CRiS, CTRI, jRCT, UMIN, IRCT, PACTR, the Dutch register and
# others) from a snapshot of the WHO ICTRP, made by
# data-raw/ictrp_snapshot.R from the search portal's XML export. No request
# is made: a trial not in the snapshot is not found. The items read and
# their fields are in inst/extdata/prereg_registry_fields.tsv.

# The registries read from ICTRP, as rows of the registry table (numbers
# only: the context words some forms need in an article are not needed for
# a number given as such)
.ictrp_registries <- function() {
  reg <- .prereg_registries()
  reg <- reg[reg$read_via %in% "ictrp" & reg$kind %in% "number", , drop = FALSE]
  reg$context <- NA
  reg
}

# A number of a registry read from ICTRP in the form registration_ids()
# gives ("ACTRN12618000123456", "UMIN000012345", "NL7254"), or NA
.ictrp_key <- function(x) {
  out <- rep(NA_character_, length(x))
  if (!length(x)) return(out)
  found <- .prereg_numbers_in(as.character(x), .ictrp_registries())
  found <- found[!duplicated(found$i), , drop = FALSE]
  out[found$i] <- found$id
  out
}

# The snapshot (a table, one row per trial) and its index (the row of each
# registration number a trial has: its own and its secondary ids), read
# once per session; NULL when there is none
.ictrp_snapshot <- function() {
  dir <- getOption("metacheck.snapshot.dir")
  if (is.null(dir)) return(NULL)
  path <- file.path(path.expand(dir), "ictrp", "ictrp.rds")
  if (!file.exists(path)) return(NULL)
  env <- .prereg_session_env("snapshots")
  if (!identical(env$ictrp_path, path)) {
    snap <- tryCatch(readRDS(path), error = \(e) NULL)
    if (is.null(snap) || !all(c("TrialID", "ids") %in% names(snap))) return(NULL)
    ids <- strsplit(ifelse(is.na(snap$ids), "", snap$ids), "; ", fixed = TRUE)
    index <- data.frame(key = unlist(ids), row = rep(seq_along(ids), lengths(ids)))
    # a number that is a trial's own id goes before the same number given
    # as another trial's secondary id
    own <- .ictrp_key(snap$TrialID)
    index$own <- index$key == own[index$row]
    index <- index[order(!index$own), , drop = FALSE]
    index <- index[!duplicated(index$key), , drop = FALSE]
    env$ictrp <- list(table = snap, index = index)
    env$ictrp_path <- path
  }
  env$ictrp
}

# A date in any of the forms ICTRP gives ("20240301", "2024-03-01",
# "2024/03/01", "01/03/2024", "01-03-2024", "March 1, 2024", "1 March
# 2024") as "yyyy-mm-dd", or NA
.ictrp_date <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA_character_, length(x))
  forms <- list(
    c("^\\d{8}$", "%Y%m%d"),
    c("^\\d{4}-\\d{1,2}-\\d{1,2}", "%Y-%m-%d"),
    c("^\\d{4}/\\d{1,2}/\\d{1,2}", "%Y/%m/%d"),
    c("^\\d{1,2}/\\d{1,2}/\\d{4}", "%d/%m/%Y"),
    c("^\\d{1,2}-\\d{1,2}-\\d{4}", "%d-%m-%Y"),
    c("^[A-Za-z]+ \\d{1,2}, \\d{4}", "%B %d, %Y"),
    c("^\\d{1,2} [A-Za-z]+ \\d{4}", "%d %B %Y")
  )
  for (f in forms) {
    i <- is.na(out) & grepl(f[1], x)
    if (any(i)) {
      d <- withr::with_locale(c(LC_TIME = "C"), as.Date(x[i], format = f[2]))
      out[i] <- format(d)
    }
  }
  # the placeholder some registries give for no date
  out[out %in% "1900-01-01"] <- NA_character_
  out
}

# One row of fields from one trial of the snapshot (a one-row data frame, or
# an empty list for the empty row)
.ictrp_record_row <- function(record, fields) {
  value <- \(path) {
    v <- record[[path]]
    if (is.null(v) || all(is.na(v))) character(0) else as.character(v)
  }
  row <- .prereg_fields_row(fields, value)
  row$ictrp_id <- row$id
  # some registries give their text as HTML (the Dutch register)
  for (f in c("primary_outcomes", "secondary_outcomes", "interventions", "conditions",
              "eligibility_criteria", "exclusion_criteria", "design"))
    if (!is.null(row[[f]]) && grepl("<[a-zA-Z/][^>]*>", ifelse(is.na(row[[f]]), "", row[[f]])))
      row[[f]] <- .prospero_text(row[[f]])
  row$date_registered <- .ictrp_date(row$date_registered)
  if (is.na(row$date_registered) && length(value("Date_registration")))
    row$date_registered <- .ictrp_date(value("Date_registration"))
  # ChiCTR and ITMCTR give 1990-01-01 for a trial without a date of
  # registration (no registry in the network registered trials then)
  if (row$date_registered %in% "1990-01-01") row$date_registered <- NA_character_
  row$date_start <- .ictrp_date(row$date_start)
  row$ethics_approval_date <- .ictrp_date(row$ethics_approval_date)
  # the contact: name, affiliation and e-mail (a registry with several
  # contacts gives each item as a list split by ";")
  part <- \(path) {
    v <- unique(trimws(unlist(strsplit(value(path), ";", fixed = TRUE))))
    # and the Dutch register's "Selecteer" (an unfilled choice)
    v <- v[nzchar(v) & !v %in% "Selecteer"]
    if (length(v)) paste(v, collapse = "; ") else NULL
  }
  name <- paste(c(part("Contact_Firstname"), part("Contact_Lastname")), collapse = " ")
  contact <- c(if (nzchar(name)) name, part("Contact_Affiliation"), part("Contact_Email"))
  row$contact <- if (length(contact)) paste(contact, collapse = ", ") else NA_character_
  row <- .prereg_timing(row)
  # WHO's own judgement when the dates cannot be compared
  if (is.na(row$registered_prospectively) && !is.na(row$prospective_who))
    row$registered_prospectively <- tolower(row$prospective_who) %in% "yes"
  row
}

#' Retrieve registrations from the WHO ICTRP
#'
#' Reads the registrations of the clinical trial registries in the WHO
#' network that metacheck has no reader of its own for: ANZCTR, ChiCTR,
#' CRiS, CTRI, jRCT and UMIN (JPRN), IRCT, PACTR, the Dutch register (NL,
#' NTR and NL-OMON numbers), ReBEC, TCTR, SLCTR, LBCTR, ITMCTR, RPCEC, REPEC
#' and others, from a snapshot of the WHO International Clinical Trials
#' Registry Platform (ICTRP). The fields are the items of the WHO Trial
#' Registration Data Set: `title`, `source_register`, `date_registered`,
#' `date_start` (the date of first enrolment), `sample_size`,
#' `primary_outcomes`, `secondary_ids` (the trial's numbers in other
#' registries), `contact`, `ethics_approval` and others, with
#' `prospective_who` (WHO's own judgement of whether the trial was
#' registered before it started) and `date_processed` (when the snapshot
#' was exported, which WHO's terms ask to show). A trial is found by its own
#' number or by one of its secondary ids, so an old NTR number finds its
#' NL-OMON record. ICTRP gives the current version of a registration only.
#'
#' No request is made: the snapshot is the table `ictrp/ictrp.rds` in the
#' folder `getOption("metacheck.snapshot.dir")`, made by
#' `data-raw/ictrp_snapshot.R` from the XML export of the ICTRP search
#' portal (https://trialsearch.who.int/). Without a snapshot every number
#' gives an error, and a trial registered after the snapshot is not found.
#' The data are WHO ICTRP's: credit WHO ICTRP when you publish them.
#'
#' @param id registration numbers (such as "ACTRN12618000123456",
#'   "ChiCTR2000029308" or "UMIN000012345"), or a table that holds them (as
#'   made by `registration_ids()`, whose rows of registries not read from
#'   ICTRP are left out)
#' @param id_col the name or index of the column with the numbers, if `id`
#'   is a table
#' @param cache not used: the snapshot is read once per session
#'
#' @returns a data frame with one row per number: `id`, `url` (the record on
#'   the registry's own site), the fields, and `error`, which is `NA` for a
#'   registration that was read and gives the reason otherwise. For a table,
#'   the rows of its numbers with these columns added.
#' @export
#' @examples
#' \donttest{
#' if (!is.null(getOption("metacheck.snapshot.dir"))) {
#'   ictrp_info("ACTRN12618000123456")
#' }
#' }
ictrp_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("ictrp")
  info <- .prereg_read(
    id, id_col, registry = "ictrp", name = "WHO ICTRP",
    key = .ictrp_key,
    fetch = \(keys, given) {
      snap <- .ictrp_snapshot()
      if (is.null(snap))
        return("no WHO ICTRP snapshot (see ?ictrp_info)")
      rows <- snap$index$row[match(keys, snap$index$key)]
      out <- lapply(seq_along(keys), \(i) {
        if (is.na(rows[i])) return(NULL)
        row <- .ictrp_record_row(snap$table[rows[i], , drop = FALSE], fields)
        # the number as asked for (an NTR number found as a secondary id of
        # its NL-OMON record keeps the NTR number); ICTRP's own is ictrp_id
        row$id <- keys[i]
        row
      })
      names(out) <- keys
      out
    },
    empty = .ictrp_record_row(list(), fields),
    url = \(id) paste0("https://trialsearch.who.int/Trial2.aspx?TrialID=", id),
    batch = 10000, cache = FALSE)
  # the record on the registry's own site, when ICTRP gives it
  own <- !is.na(info$registry_url)
  info$url[own] <- info$registry_url[own]
  info
}

# The part of prereg_check's report on the study's own registrations read
# from the WHO ICTRP snapshot (`ic`, rows of ictrp_info() with `paper_id`).
# `list` adds the paper_id column.
.prereg_ictrp_report <- function(ic, list = FALSE) {
  when <- ifelse(is.na(ic$registered_prospectively), "no start date",
                 ifelse(ic$registered_prospectively, "before it started",
                        ifelse(is.na(ic$days_registered_after_start), "after it started (WHO)",
                               sprintf("%d days after it started", ic$days_registered_after_start))))
  outcomes <- ifelse(is.na(ic$primary_outcomes), NA_character_,
                     gsub("\n", "; ", ic$primary_outcomes, fixed = TRUE))
  shown <- data.frame(
    registration = link(ic$url, ic$id),
    registry = ic$source_register,
    registered = ic$date_registered,
    study_start = ic$date_start,
    registered_when = when,
    sample_size = ic$sample_size,
    primary_outcomes = outcomes
  )
  if (list) shown <- cbind(paper_id = ic$paper_id, shown)
  processed <- unique(stats::na.omit(substr(as.character(ic$date_processed), 1, 10)))
  c(sprintf("The study's registration%s %s read from the WHO International Clinical Trials Registry Platform (ICTRP)%s, which gives the current version of a registration in the items of the WHO Trial Registration Data Set. Compare %s with the article:",
            plural(nrow(ic)), plural(nrow(ic), "was", "were"),
            if (length(processed)) paste0(" (data processed by WHO ICTRP on ", paste(processed, collapse = ", "), ")") else "",
            plural(nrow(ic), "it", "them")),
    scroll_table(shown))
}
