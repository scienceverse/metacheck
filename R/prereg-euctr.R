# Reading registrations on the EU Clinical Trials Register (EudraCT) from the
# register's full text download of a search, several trials in one request.
# The download gives a trial's protocol once for each member state it was
# submitted to; the fields are read from the protocol submitted first. The
# items read and their fields are in inst/extdata/prereg_registry_fields.tsv.

# A EudraCT number ("2015-001314-10")
.euctr_key <- function(x) {
  x <- gsub("\\s", "", x)
  ifelse(grepl("^\\d{4}-\\d{6}-\\d{2}$", x), x, NA_character_)
}

# The protocols in a full text download: a list with, for each member state,
# its items (a list named by "code label", the value of each), in the order
# of the download
.euctr_parse <- function(txt) {
  lines <- strsplit(gsub("\r", "", txt, fixed = TRUE), "\n", fixed = TRUE)[[1]]
  start <- which(lines == "Summary")
  if (!length(start)) return(list())
  ends <- c(start[-1] - 1, length(lines))
  summary_labels <- c("EudraCT Number", "Sponsor's Protocol Code Number", "National Competent Authority",
                      "Clinical Trial Type", "Trial Status", "Link",
                      "Date on which this record was first entered in the EudraCT database")
  lapply(seq_along(start), \(b) {
    block <- lines[(start[b] + 1):ends[b]]
    items <- list()
    key <- NULL
    for (l in block) {
      lab <- sub(":.*", "", l)
      lab <- gsub("\\s+", " ", trimws(lab))
      new_item <- grepl(":", l, fixed = TRUE) &&
        (grepl("^[A-Z]\\.(\\d+(\\.\\d+)*)?\\s", l) || grepl("^[A-Z]\\. ", l) || lab %in% summary_labels)
      if (new_item) {
        key <- lab
        val <- trimws(sub("^[^:]*:", "", l))
        items[[length(items) + 1]] <- val
        names(items)[length(items)] <- key
      } else if (!is.null(key) && nzchar(trimws(l)) && !grepl("^[A-Z]\\.(\\d+(\\.\\d+)*)?\\s", l) &&
                 !grepl("^[A-Z]\\. [A-Z]", l)) {
        # a value that goes on over more lines
        i <- length(items)
        items[[i]] <- trimws(paste(items[[i]], l, sep = "\n"))
      } else if (grepl("^[A-Z]\\.", l)) {
        # a heading ("E.5 End points"): what follows is not its value
        key <- NULL
      }
    }
    items
  })
}

# The trials with these numbers: a list of the protocols of each, named by
# number (or an error message for a trial), or an error message for all. A
# search gives 20 protocols a page.
.euctr_fetch <- function(keys) {
  protocols <- list()
  failed <- NULL
  for (page in 1:20) {
    url <- paste0("https://www.clinicaltrialsregister.eu/ctr-search/rest/download/full?query=",
                  utils::URLencode(paste(keys, collapse = " OR "), reserved = TRUE),
                  "&mode=current_page", if (page > 1) paste0("&page=", page))
    resp <- .prereg_get(url, "the EU Clinical Trials Register", accept = "text/plain")
    if (is.character(resp)) {
      if (page == 1) return(resp)
      failed <- resp
      break
    }
    got <- .euctr_parse(httr2::resp_body_string(resp, encoding = "UTF-8"))
    protocols <- c(protocols, got)
    if (length(got) < 20) break
  }
  num <- vapply(protocols, \(p) p[["EudraCT Number"]] %||% NA_character_, character(1))
  out <- split(protocols, num)
  out <- out[names(out) %in% keys]
  # a trial not on the pages before one that did not come is not "not found"
  if (!is.null(failed)) out[setdiff(keys, names(out))] <- failed
  out
}

# One row of fields from the protocols of one trial (or NULL for the empty
# row): those of the protocol submitted first (an item it lacks from the
# others), the earliest date of entry,
# and the earliest decision of an authority
.euctr_record_row <- function(protocols, fields) {
  entered <- vapply(protocols, \(p) p[["Date on which this record was first entered in the EudraCT database"]] %||% NA_character_, character(1))
  first <- if (length(protocols)) protocols[[order(entered)[1]]] else list()
  value <- function(path) {
    alts <- trimws(strsplit(path, "|", fixed = TRUE)[[1]])
    if (startsWith(path, "E.7.1 ")) {
      # the phases answered Yes
      yes <- alts[vapply(alts, \(a) identical(first[[a]], "Yes"), logical(1))]
      return(sub(".*\\((Phase [IV]+)\\)$", "\\1", yes))
    }
    if (path == "B.5.6 E-mail") {
      parts <- unlist(first[c("B.5.1 Name of organisation", "B.5.2 Functional name of contact point", "B.5.6 E-mail")])
      parts <- parts[nzchar(parts)]
      return(if (length(parts)) paste(parts, collapse = ", ") else character(0))
    }
    # from the protocol submitted first, else from the others
    for (p in c(list(first), protocols)) for (a in alts) {
      v <- unlist(p[names(p) == a])
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v)) return(unique(v))
    }
    character(0)
  }
  row <- .prereg_fields_row(fields, value)
  dates <- sort(entered[!is.na(entered) & nzchar(entered)])
  row$date_registered <- if (length(dates)) dates[1] else NA_character_
  decided <- unlist(lapply(protocols, \(p) p[["N. Date of Competent Authority Decision"]]))
  decided <- sort(decided[!is.na(decided) & grepl("^\\d{4}-\\d{2}-\\d{2}$", decided)])
  row$date_authorised <- if (length(decided)) decided[1] else NA_character_
  row$member_states <- if (length(protocols)) paste(unique(vapply(protocols, \(p) p[["A.1 Member State Concerned"]] %||% NA_character_, character(1))), collapse = "; ") else NA_character_
  row$protocols <- length(protocols)
  # the register gives no start date of the trial
  .prereg_timing(row, start = NA_character_)
}

#' Retrieve registrations from the EU Clinical Trials Register
#'
#' Reads trial registrations on the EU Clinical Trials Register (EudraCT
#' numbers, trials submitted from 2004 to 2023 under the Clinical Trials
#' Directive) from the register's full text download, several trials in one
#' request. A registration asked for twice is read once, and one read before
#' in the session is not asked for again.
#'
#' The register holds a trial's protocol once for each member state it was
#' submitted to. The fields are read from the protocol submitted first:
#' `title`, `research_questions` (the main objective), `conditions`,
#' `primary_outcomes` (the primary end points), `secondary_outcomes`,
#' `eligibility_inclusion`, `randomization`, the blinding, `phases`,
#' `interventions` (the investigational products), `sample_size` (planned,
#' in the whole trial), `contact` (the sponsor's contact point, with an
#' e-mail address) and others, as listed in `system.file("extdata",
#' "prereg_registry_fields.tsv", package = "metacheck")`. `date_registered`
#' is the earliest date a protocol was entered, `date_authorised` the
#' earliest decision of a national authority, and `member_states` the
#' states it was submitted to. The register gives no start date of the
#' trial, so `registered_prospectively` is `NA`.
#'
#' @param id EudraCT numbers (such as "2015-001314-10"), or a table that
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
#'   reason otherwise. For a table, the rows of its EudraCT numbers with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("www.clinicaltrialsregister.eu")) {
#'   euctr_info("2015-001314-10")
#' }
#' }
euctr_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("euctr")
  .prereg_read(
    id, id_col, registry = "euctr", name = "EU Clinical Trials Register",
    key = .euctr_key,
    fetch = \(keys, given) {
      trials <- .euctr_fetch(keys)
      if (is.character(trials)) return(trials)
      lapply(trials, \(t) if (is.character(t)) t else .euctr_record_row(t, fields))
    },
    empty = .euctr_record_row(list(), fields),
    url = \(id) paste0("https://www.clinicaltrialsregister.eu/ctr-search/search?query=eudract_number:", id),
    batch = 5, wait = 1, cache = cache)
}

# The part of prereg_check's report on the study's own registrations read
# from the EU Clinical Trials Register (`eu`, rows of euctr_info() with
# `paper_id`). `list` adds the paper_id column.
.prereg_euctr_report <- function(eu, list = FALSE) {
  outcomes <- gsub("\n", " ", eu$primary_outcomes, fixed = TRUE)
  outcomes <- ifelse(nchar(outcomes) > 300, paste0(substr(outcomes, 1, 297), "..."), outcomes)
  shown <- data.frame(
    registration = link(eu$url, eu$id),
    registered = eu$date_registered,
    first_authorised = eu$date_authorised,
    sample_size = eu$sample_size,
    primary_outcomes = outcomes,
    member_states = eu$member_states
  )
  if (list) shown <- cbind(paper_id = eu$paper_id, shown)
  c(sprintf("The study's registration%s on the EU Clinical Trials Register %s read, from the protocol submitted first. The register gives no start date of a trial, so whether it was registered before it started cannot be told from it. Compare %s with the article:",
            plural(nrow(eu)), plural(nrow(eu), "was", "were"), plural(nrow(eu), "it", "them")),
    scroll_table(shown))
}
