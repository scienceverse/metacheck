# Shared by the built-in databases that look for a newer copy online (FLoRA(),
# retractionwatch(), the journal lists, the Problematic Paper Screener's
# tortured phrases): where metacheck's own summaries are published, when to
# look, and how a file is got without keeping a computer without a connection
# waiting.

# The addresses of metacheck's online snapshots (github.com/scienceverse/snapshots:
# the registries, and the daily summaries of the databases), in the order they
# are tried. By default the copy at the EOSC (the European Open Science Cloud),
# then the same files on GitHub; the snapshots' update writes both. A value of
# getOption("metacheck.snapshot.url") (one or more web addresses or folders
# with the same layout) is used instead, in its order; FALSE or "" turns the
# online snapshots off.
.snapshot_url_eosc <- "https://s3.eu-1.iaas.open-science-cloud.ec.europa.eu/metacheck"

.db_snapshot_bases <- function() {
  snap <- getOption("metacheck.snapshot.url")
  if (is.null(snap)) snap <- c(.snapshot_url_eosc, .prereg_snapshot_url)
  if (!is.character(snap) || !length(snap) || is.na(snap[1]) || !nzchar(snap[1])) return(character(0))
  snap <- snap[!is.na(snap) & nzchar(snap)]
  unique(sub("/+$", "", snap))
}

# Whether it is time to look for a newer copy: once a session, and at most once
# every `every` days (an option; FALSE never), counted from the time written in
# the file `stamp`. When it is time, the time is written at once: an attempt
# counts also when there is no connection, so once a day is enough.
.db_check_due <- function(stamp, every, cache) {
  if (isFALSE(every) || !is.numeric(every) || isTRUE(cache$checked)) return(FALSE)
  cache$checked <- TRUE
  last <- suppressWarnings(as.numeric(tryCatch(readLines(stamp, n = 1, warn = FALSE), error = \(e) NA)))
  if (every > 0 && length(last) && !is.na(last) && as.numeric(Sys.time()) - last < every * 86400) return(FALSE)
  .db_stamp(stamp)
  TRUE
}

.db_stamp <- function(stamp) {
  dir.create(dirname(stamp), recursive = TRUE, showWarnings = FALSE)
  try(writeLines(sprintf("%.0f", as.numeric(Sys.time())), stamp), silent = TRUE)
}

# A file at an address on the web, or under a folder on disk (a copy of the
# snapshots, or tests), to `path`: TRUE when it was got, else NULL. A short time
# to connect, and no repeats, so a computer without a connection is not kept
# waiting.
.db_fetch <- function(url, path) {
  if (!grepl("^https?://", url)) {
    from <- path.expand(url)
    if (!file.exists(from)) return(NULL)
    return(if (file.copy(from, path, overwrite = TRUE)) TRUE else NULL)
  }
  resp <- tryCatch(
    .mc_request(url, low_speed_time = 30) |>
      httr2::req_options(connecttimeout = 5L) |>
      httr2::req_timeout(300) |>
      httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(path = path),
    error = \(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) != 200) return(NULL)
  TRUE
}

.db_fetch_json <- function(url) {
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.db_fetch(url, tmp))) return(NULL)
  tryCatch(jsonlite::fromJSON(paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                              simplifyVector = FALSE),
           error = \(e) NULL)
}

# The headers of an address on the web (a HEAD request, with the same short
# limits as .db_fetch()), or NULL
.db_head <- function(url) {
  resp <- tryCatch(
    .mc_request(url, low_speed_time = 30) |>
      httr2::req_method("HEAD") |>
      httr2::req_options(connecttimeout = 5L) |>
      httr2::req_timeout(60) |>
      httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(),
    error = \(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) != 200) return(NULL)
  httr2::resp_headers(resp)
}

# metacheck's entry for a database in the snapshots' databases/manifest.json,
# and its first file, when the entry has every column in `columns`:
# list(entry, file, prepared, checked), with the date the summary was made and
# the date the snapshots' daily job last found it current (`checked_at`; a
# manifest written before that field has only the first), or NULL. A summary
# whose source did not change for weeks is not old; one not checked for a
# week means the daily job stopped.
.db_snapshot_entry <- function(base, name, columns) {
  manifest <- .db_fetch_json(paste0(base, "/databases/manifest.json"))
  entry <- manifest$databases[[name]]
  file <- entry$files[[1]]
  if (is.null(file$path) || is.null(file$md5) || !all(columns %in% unlist(entry$columns))) return(NULL)
  prepared <- as.Date(substr(entry$prepared_at %||% "", 1, 10), optional = TRUE)
  if (is.na(prepared)) return(NULL)
  checked <- as.Date(substr(entry$checked_at %||% "", 1, 10), optional = TRUE)
  if (is.na(checked)) checked <- prepared
  list(entry = entry, file = file, prepared = prepared, checked = checked)
}
