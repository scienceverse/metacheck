# A snapshot of all of ClinicalTrials.gov: the current version of every
# registration, so metacheck can look registrations up without asking
# ClinicalTrials.gov each time, and as a lasting copy. Made with API v2, 1,000
# studies a request (~620 requests), identified as metacheck.
#
#   Rscript data-raw/ctgov_snapshot.R fetch   # every study (1-2 hours; resumes)
#   Rscript data-raw/ctgov_snapshot.R build   # one table of all studies
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# ctgov/: raw/page_<n>.json.gz (the API's answer as is), next_page.txt (where
# to go on), ctgov.tsv.gz, ctgov.rds and ctgov.parquet (sorted by number, for
# the snapshots' publish.R, which reads it a group of studies at a time).

args <- commandArgs(TRUE)
step <- if (length(args)) args[1] else "fetch"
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

if (step == "fetch") {
  state <- file.path(dir, "next_page.txt")
  done <- list.files(file.path(dir, "raw"), "^page_\\d+\\.json\\.gz$")
  page <- length(done) + 1
  token <- if (file.exists(state) && page > 1) readLines(state, warn = FALSE) else ""
  if (page > 1 && !nzchar(token)) {
    log_line("all pages were fetched")
    quit(save = "no")
  }
  repeat {
    url <- paste0("https://clinicaltrials.gov/api/v2/studies?format=json&pageSize=1000",
                  "&fields=protocolSection,documentSection,hasResults",
                  if (page == 1) "&countTotal=true" else "",
                  if (nzchar(token)) paste0("&pageToken=", token) else "")
    resp <- httr2::request(url) |>
      httr2::req_user_agent(ua) |>
      httr2::req_retry(max_tries = 6, backoff = \(i) 30 * i) |>
      httr2::req_timeout(300) |>
      httr2::req_perform()
    raw <- httr2::resp_body_raw(resp)
    con <- gzfile(file.path(dir, "raw", sprintf("page_%04d.json.gz", page)), "wb")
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

# One table of all studies, with the fields of ctgov_info()
if (step == "build") {
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  fields <- metacheck:::.prereg_registry_fields("ctgov")
  files <- sort(list.files(file.path(dir, "raw"), "^page_\\d+\\.json\\.gz$", full.names = TRUE))
  rows <- list()
  for (i in seq_along(files)) {
    body <- jsonlite::fromJSON(paste(readLines(files[i], warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                               simplifyVector = FALSE)
    rows[[i]] <- dplyr::bind_rows(lapply(body$studies, \(s)
      metacheck:::.prereg_timing(metacheck:::.prereg_record_row(s, fields))))
    if (i %% 50 == 0) log_line(i, "of", length(files), "pages")
  }
  out <- dplyr::bind_rows(rows)
  out <- out[!duplicated(out$id), ]
  out$url <- paste0("https://clinicaltrials.gov/study/", out$id)
  out$snapshot_date <- format(Sys.Date())
  con <- gzfile(file.path(dir, "ctgov.tsv.gz"), "w", encoding = "UTF-8")
  utils::write.table(out, con, sep = "\t", quote = TRUE, row.names = FALSE, na = "")
  close(con)
  saveRDS(out, file.path(dir, "ctgov.rds"))
  write_parquet_sorted(out, file.path(dir, "ctgov.parquet"))
  log_line(nrow(out), "studies written to", file.path(dir, "ctgov.tsv.gz"), "and ctgov.parquet")
}
