# Reading registrations on the Animal Study Registry from the DataCite
# metadata of their DOIs, many in one request. The registration itself is a
# PDF on the registry's site, which is not read. The items read and their
# fields are in inst/extdata/prereg_registry_fields.tsv.

# An Animal Study Registry DOI ("10.17590/asr.0000274")
.asr_key <- function(x) {
  x <- tolower(sub("^(?i)(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", gsub("\\s", "", x), perl = TRUE))
  ifelse(grepl("^10\\.17590/asr\\.\\d{7}$", x), x, NA_character_)
}

# The DataCite records of these DOIs, named by DOI, or an error message
.asr_fetch <- function(keys) {
  query <- paste(sprintf('doi:"%s"', keys), collapse = " OR ")
  url <- paste0("https://api.datacite.org/dois?query=", utils::URLencode(query, reserved = TRUE),
                "&page%5Bsize%5D=", length(keys))
  resp <- .prereg_get(url, "DataCite", accept = "application/vnd.api+json")
  if (is.character(resp)) return(resp)
  body <- .prereg_json(resp)
  # the list of records is there, but empty, when none has these DOIs
  if (!is.list(body$data)) return("DataCite's answer could not be read")
  recs <- lapply(body$data, \(d) d$attributes)
  names(recs) <- tolower(vapply(recs, \(a) a$doi %||% NA_character_, character(1)))
  recs[names(recs) %in% keys]
}

# One row of fields from one DOI's metadata (or an empty list for the empty
# row)
.asr_record_row <- function(record, fields) {
  row <- .prereg_record_row(record, fields)
  row$id <- tolower(row$id)
  dates <- record$dates %||% list()
  created <- Filter(\(d) identical(d$dateType, "Created"), dates)
  row$date_registered <- if (length(created)) substr(created[[1]]$date, 1, 10) else NA_character_
  # a person's name, and the organisation when the record names one apart
  people <- vapply(record$creators %||% list(), \(c) {
    name <- trimws(paste(c$givenName, c$familyName))
    org <- c$name
    if (is.null(org) || !nzchar(name) || grepl(c$familyName %||% "", org, fixed = TRUE)) org <- NULL
    paste(c(if (nzchar(name)) name else c$name, org), collapse = ", ")
  }, character(1))
  row$contact <- if (length(people)) paste(people, collapse = "\n") else NA_character_
  .prereg_timing(row, start = NA_character_)
}

#' Retrieve registrations from the Animal Study Registry
#'
#' Reads the registrations of animal studies on the Animal Study Registry
#' from the DataCite metadata of their DOIs (such as
#' "10.17590/asr.0000274"), many in one request: `title`, `description`
#' (the abstract), `conditions` (the keywords), `contact` (the creator),
#' `date_registered` (the date the DOI was created) and `record_version`.
#' The registration itself, with the hypotheses, outcomes and start date,
#' is a PDF on the registry's site, which is not read, so
#' `registered_prospectively` is `NA`.
#'
#' @param id Animal Study Registry DOIs, or a table that holds them (as made
#'   by `registration_ids()`, whose rows of other registries are left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its Animal Study Registry
#'   DOIs with these columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("api.datacite.org")) {
#'   asr_info("10.17590/asr.0000274")
#' }
#' }
asr_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("asr")
  .prereg_read(
    id, id_col, registry = "asr", name = "Animal Study Registry",
    key = .asr_key,
    fetch = \(keys, given) {
      recs <- .asr_fetch(keys)
      if (is.character(recs)) return(recs)
      lapply(recs, .asr_record_row, fields = fields)
    },
    empty = .asr_record_row(list(), fields),
    url = \(id) paste0("https://doi.org/", id),
    batch = 50, wait = 1, cache = cache)
}

# The part of prereg_check's report on the study's own registrations read
# from the Animal Study Registry (`as`, rows of asr_info() with
# `paper_id`). `list` adds the paper_id column.
.prereg_asr_report <- function(as, list = FALSE) {
  shown <- data.frame(
    registration = link(as$url, as$id),
    registered = as$date_registered,
    title = as$title,
    version = as$record_version
  )
  if (list) shown <- cbind(paper_id = as$paper_id, shown)
  c(sprintf("The study's registration%s on the Animal Study Registry %s found. The registration itself is a PDF on the registry's site (follow the link): compare its hypotheses, outcomes and dates with the article.",
            plural(nrow(as)), plural(nrow(as), "was", "were")),
    scroll_table(shown))
}
