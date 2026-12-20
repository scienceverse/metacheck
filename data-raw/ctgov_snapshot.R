# A snapshot of all of ClinicalTrials.gov: the current version of every
# registration, so metacheck can look registrations up without asking
# ClinicalTrials.gov each time, and as a lasting copy. Made with API v2, 1,000
# studies a request (~620 requests for all studies), identified as metacheck.
#
#   Rscript data-raw/ctgov_snapshot.R fetch    # every study (3-4 hours; resumes)
#   Rscript data-raw/ctgov_snapshot.R update   # the studies changed since the last download
#   Rscript data-raw/ctgov_snapshot.R auto     # update, or fetch when the full download is
#                                              # missing, unfinished or older than full_every days
#   Rscript data-raw/ctgov_snapshot.R build    # one table of all studies
#   Rscript data-raw/ctgov_snapshot.R build full   # the same, every page read again
#
# A full download is made every half year; in between, `update` asks only for
# the studies whose "last update posted" date is on or after the day of the
# last download, minus 3 days to cover records posted late. `build` keeps the
# rows it read from each download (full_table.rds, updates/<day>/table.rds),
# so only new downloads are read; it reads them all again when the rows read
# again from three pages of the full download differ from the stored ones
# (metacheck reads records differently), or with `build full`. A study in
# several downloads gets its row from the newest one.
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# ctgov/:
#   raw/page_<n>.json.gz        the full download (the API's answer as is)
#   next_page.txt               where the full download goes on (empty: finished)
#   download_date.txt           the day (UTC) the full download began
#   updates/<day>/              a download of changed studies begun that day (UTC):
#                               page_<n>.json.gz, next_page.txt, since.txt
#   previous/                   the full download and updates before the last full download
#   ctgov.tsv.gz, ctgov.rds and ctgov.parquet (sorted by number, for the
#   snapshots' publish.R, which reads it a group of studies at a time). A
#   record's snapshot_date is the day of the first download that gave it as it
#   is (later downloads gave it the same), so it changes only when the record
#   changes (the newest is the day of the last download that changed one).

args <- commandArgs(TRUE)
step <- if (length(args)) args[1] else "fetch"
full_every <- 182   # days between full downloads
overlap <- 3        # days before the last download that an update asks for again
dir <- Sys.getenv("METACHECK_SNAPSHOT_DIR", getOption("metacheck.snapshot.dir", "~/metacheck_snapshots"))
dir <- file.path(path.expand(trimws(dir)), "ctgov")
dir.create(file.path(dir, "raw"), recursive = TRUE, showWarnings = FALSE)
ua <- "metacheck (https://www.scienceverse.org/metacheck/)"
# A table as a Parquet file sorted by id, written in chunks of rows, so that
# little more memory is needed than the table takes; row groups of 10,000
# rows let a reader skip the ones that hold no number it looks for
write_parquet_sorted <- function(x, path, rows = 50000) {
  o <- order(x$id, method = "radix")
  schema <- arrow::arrow_table(x[0, , drop = FALSE])$schema
  tmp <- paste0(path, ".tmp")
  sink <- arrow::FileOutputStream$create(tmp)
  writer <- arrow::ParquetFileWriter$create(schema, sink,
    properties = arrow::ParquetWriterProperties$create(names(x), compression = "zstd"))
  for (start in seq(1, nrow(x), by = rows)) {
    i <- o[start:min(nrow(x), start + rows - 1)]
    writer$WriteTable(arrow::arrow_table(x[i, , drop = FALSE], schema = schema), chunk_size = 10000)
  }
  writer$Close()
  sink$close()
  file.rename(tmp, path)
}

log_line <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n")
utc_today <- function() format(Sys.time(), "%Y-%m-%d", tz = "UTC")
read_text <- function(f) if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "") else ""
pages_in <- function(d) sort(list.files(d, "^page_\\d+\\.json\\.gz$", full.names = TRUE))
# a download is finished when its first page is there and no next page is left
finished <- function(d, state = file.path(d, "next_page.txt")) {
  length(pages_in(d)) > 0 && file.exists(state) && !nzchar(read_text(state))
}
full_finished <- function() finished(file.path(dir, "raw"), file.path(dir, "next_page.txt"))

# The day the full download began; for a download made before this was
# stored, the day its first page was written
full_date <- function() {
  d <- read_text(file.path(dir, "download_date.txt"))
  if (grepl("^\\d{4}-\\d{2}-\\d{2}$", d)) return(d)
  p <- file.path(dir, "raw", "page_0001.json.gz")
  if (!file.exists(p)) return(NA_character_)
  d <- format(file.mtime(p), "%Y-%m-%d", tz = "UTC")
  log_line("download_date.txt is missing; the day the first page was written is used:", d)
  d
}

# The folders of the updates made since the full download, oldest first;
# with all = FALSE only the finished ones
update_dirs <- function(all = FALSE) {
  ds <- list.dirs(file.path(dir, "updates"), recursive = FALSE)
  ds <- sort(ds[grepl("^\\d{4}-\\d{2}-\\d{2}$", basename(ds))])
  fd <- full_date()
  if (!is.na(fd)) ds <- ds[basename(ds) >= fd]
  if (!all) ds <- ds[vapply(ds, finished, logical(1))]
  ds
}

# Every page of a search, 1,000 studies a page, written to `out` as
# page_<n>.json.gz, with the token of the next page in `state`; a download
# started again goes on after the last page written
fetch_pages <- function(out, state, query = list()) {
  page <- length(pages_in(out)) + 1
  token <- if (page > 1) read_text(state) else ""
  if (page > 1 && !nzchar(token)) {
    log_line("all pages were fetched")
    return(invisible())
  }
  repeat {
    req <- httr2::request("https://clinicaltrials.gov/api/v2/studies") |>
      httr2::req_url_query(format = "json", pageSize = 1000,
                           fields = "protocolSection,documentSection,hasResults",
                           !!!query,
                           countTotal = if (page == 1) "true",
                           pageToken = if (nzchar(token)) token)
    resp <- req |>
      httr2::req_user_agent(ua) |>
      httr2::req_retry(max_tries = 6, backoff = \(i) 30 * i) |>
      httr2::req_timeout(300) |>
      httr2::req_perform()
    raw <- httr2::resp_body_raw(resp)
    con <- gzfile(file.path(out, sprintf("page_%04d.json.gz", page)), "wb")
    writeBin(raw, con)
    close(con)
    body <- jsonlite::fromJSON(rawToChar(raw), simplifyVector = FALSE)
    if (page == 1) log_line(body$totalCount, "studies")
    token <- body$nextPageToken %||% ""
    writeLines(token, state)
    log_line("page", page, "-", length(body$studies), "studies")
    if (!nzchar(token)) break
    page <- page + 1
    Sys.sleep(1)
  }
  log_line("done")
}

do_fetch <- function() {
  if (!length(pages_in(file.path(dir, "raw")))) writeLines(utc_today(), file.path(dir, "download_date.txt"))
  fetch_pages(file.path(dir, "raw"), file.path(dir, "next_page.txt"))
}

# The studies whose last update was posted on or after the day of the last
# download (minus `overlap` days), into updates/<today>/; an unfinished
# update is finished first
do_update <- function() {
  if (!full_finished()) stop("the full download is not finished: run the step fetch first")
  open <- setdiff(update_dirs(all = TRUE), update_dirs())
  if (length(open)) {
    ud <- open[length(open)]
    since <- read_text(file.path(ud, "since.txt"))
    log_line("the update begun on", basename(ud), "goes on")
  } else {
    last <- max(c(full_date(), basename(update_dirs())))
    if (last >= utc_today()) {
      log_line("the last download is from today:", last)
      return(invisible())
    }
    since <- format(as.Date(last) - overlap)
    ud <- file.path(dir, "updates", utc_today())
    dir.create(ud, recursive = TRUE, showWarnings = FALSE)
    writeLines(since, file.path(ud, "since.txt"))
  }
  log_line("studies with an update posted on or after", since)
  fetch_pages(ud, file.path(ud, "next_page.txt"),
              list(filter.advanced = sprintf("AREA[LastUpdatePostDate]RANGE[%s,MAX]", since)))
}

# The full download and its updates move to previous/ (replacing what was
# there), so that a new full download can begin
start_new_full <- function() {
  prev <- file.path(dir, "previous")
  unlink(prev, recursive = TRUE)
  dir.create(prev)
  for (x in c("raw", "updates", "next_page.txt", "download_date.txt", "full_table.rds"))
    if (file.exists(file.path(dir, x))) file.rename(file.path(dir, x), file.path(prev, x))
  dir.create(file.path(dir, "raw"))
}

do_auto <- function() {
  fd <- full_date()
  if (is.na(fd) || !full_finished()) {
    log_line("full download", if (is.na(fd)) "begins" else "goes on")
    do_fetch()
  } else if (as.numeric(as.Date(utc_today()) - as.Date(fd)) > full_every) {
    log_line("the full download of", fd, "is older than", full_every, "days: a new one begins")
    start_new_full()
    do_fetch()
  } else {
    do_update()
  }
}

# One table of all studies, with the fields of ctgov_info()
do_build <- function(again = FALSE) {
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  if (!full_finished()) stop("the full download is not finished")
  fields <- metacheck:::.prereg_registry_fields("ctgov")
  read_pages <- function(files) {
    rows <- vector("list", length(files))
    for (i in seq_along(files)) {
      body <- jsonlite::fromJSON(paste(readLines(files[i], warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                                 simplifyVector = FALSE)
      rows[[i]] <- dplyr::bind_rows(lapply(body$studies, \(s)
        metacheck:::.prereg_timing(metacheck:::.prereg_record_row(s, fields))))
      if (i %% 50 == 0) log_line(i, "of", length(files), "pages")
    }
    dplyr::bind_rows(rows)
  }
  # the rows read from a download, stored in `cache`; read again when a page is
  # newer than the stored rows or `again` is TRUE
  rows_of <- function(files, cache, again, stored = NULL) {
    if (!again && file.exists(cache) && all(file.mtime(files) <= file.mtime(cache)))
      return(if (is.null(stored)) readRDS(cache) else stored)
    x <- read_pages(files)
    saveRDS(x, cache)
    x
  }
  raw <- pages_in(file.path(dir, "raw"))
  cache <- file.path(dir, "full_table.rds")
  # Rows read again from three pages are compared with the stored rows of
  # their studies (those that are once in the full download): when they
  # differ, metacheck reads records differently now and every page is read again
  full <- NULL
  if (!again && file.exists(cache)) {
    full <- readRDS(cache)
    once <- full$id[!duplicated(full$id) & !duplicated(full$id, fromLast = TRUE)]
    check <- read_pages(unique(raw[c(1, ceiling(length(raw) / 2), length(raw))]))
    check <- check[check$id %in% once & !duplicated(check$id), , drop = FALSE]
    stored <- full[match(check$id, full$id), , drop = FALSE]
    same <- identical(names(full), names(check)) &&
      isTRUE(all.equal(as.list(stored), as.list(check), check.attributes = FALSE))
    if (!same) log_line("rows read now differ from the stored rows: every page is read again")
    again <- !same
    rm(stored, check)
  }
  tables <- list(rows_of(raw, cache, again, full))
  rm(full)
  ups <- update_dirs()
  for (u in ups) tables[[length(tables) + 1]] <- rows_of(pages_in(u), file.path(u, "table.rds"), again)
  n_full <- nrow(tables[[1]])
  days <- c(full_date(), basename(ups))
  for (i in seq_along(tables)) tables[[i]]$snapshot_date <- rep(days[i], nrow(tables[[i]]))
  out <- dplyr::bind_rows(tables)
  rm(tables)
  # A study in several downloads (or twice in one) keeps its newest row, with
  # the day of the first download that gave that row as it is: an update also
  # gives studies that did not change since the download before it (the days
  # of overlap), and their date stays, so that the snapshots' publish.R sees
  # only the studies that changed
  dup <- which(out$id %in% out$id[duplicated(out$id)])
  if (length(dup)) {
    d <- out[dup, , drop = FALSE]
    cols <- setdiff(names(d), "snapshot_date")
    h <- do.call(paste, c(lapply(d[cols], as.character), sep = "\x1f"))
    o <- order(d$id, dup, method = "radix")
    same_before <- c(FALSE, d$id[o][-1] == d$id[o][-length(o)] & h[o][-1] == h[o][-length(o)])
    run <- cumsum(!same_before)
    out$snapshot_date[dup[o]] <- d$snapshot_date[o][match(run, run)]
    rm(d, h)
  }
  out <- out[!duplicated(out$id, fromLast = TRUE), , drop = FALSE]
  out <- out[order(out$id, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out$url <- paste0("https://clinicaltrials.gov/study/", out$id)
  out <- out[, c(setdiff(names(out), "snapshot_date"), "snapshot_date")]
  log_line(n_full, "rows from the full download of", full_date(), "and",
           length(ups), "updates", if (length(ups)) paste0("(", paste(basename(ups), collapse = ", "), ")"),
           "give", nrow(out), "studies as of", max(days), "-",
           paste(names(table(out$snapshot_date)), table(out$snapshot_date), sep = ": ", collapse = ", "))
  con <- gzfile(file.path(dir, "ctgov.tsv.gz"), "w", encoding = "UTF-8")
  utils::write.table(out, con, sep = "\t", quote = TRUE, row.names = FALSE, na = "")
  close(con)
  saveRDS(out, file.path(dir, "ctgov.rds"))
  write_parquet_sorted(out, file.path(dir, "ctgov.parquet"))
  log_line(nrow(out), "studies written to", file.path(dir, "ctgov.tsv.gz"), "and ctgov.parquet")
}

switch(step,
  fetch = do_fetch(),
  update = do_update(),
  auto = do_auto(),
  build = do_build(again = identical(args[2], "full")),
  stop("unknown step ", step, ": fetch, update, auto or build"))
