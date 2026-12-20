# A snapshot of the WHO ICTRP: the trials of every registry in the WHO
# network (ANZCTR, ChiCTR, CRiS, CTRI, jRCT, UMIN, IRCT, PACTR, the Dutch
# register and more) in the WHO data set's 24 items, so metacheck can read
# registries it has no reader of its own for. Made by the XML export of the
# advanced search, by month of registration, with WHO's consent for this
# use (as relayed by the user): one request at a time, identified as
# metacheck. WHO's terms ask that the data be credited to WHO ICTRP, kept
# current, show the date WHO processed them, and not be used commercially.
#
#   Rscript data-raw/ictrp_snapshot.R fetch   # every month since 1999 (~1,300 requests; resumes)
#   Rscript data-raw/ictrp_snapshot.R update  # the months of the last 90 days again
#   Rscript data-raw/ictrp_snapshot.R gaps    # the days no stored export covers (after failures)
#   Rscript data-raw/ictrp_snapshot.R build   # one table of all trials
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# ictrp/: raw/<from>_<to>.xml.gz (the export as is), errors.tsv,
# parts/<from>_<to>.parquet (each export as a table), ictrp.parquet (one row
# per trial, for the snapshots' publish.R), and, unless the environment
# variable ICTRP_PARQUET_ONLY is set, ictrp.rds and ictrp.tsv.gz.

args <- commandArgs(TRUE)
step <- if (length(args)) args[1] else "fetch"
dir <- Sys.getenv("METACHECK_SNAPSHOT_DIR", getOption("metacheck.snapshot.dir", "~/metacheck_snapshots"))
dir <- file.path(path.expand(trimws(dir)), "ictrp")
dir.create(file.path(dir, "raw"), recursive = TRUE, showWarnings = FALSE)
search_url <- "https://trialsearch.who.int/AdvSearch.aspx"
ua <- "metacheck (https://www.scienceverse.org/metacheck/)"

log_line <- function(...) {
  x <- lapply(list(...), \(v) if (inherits(v, "Date")) format(v) else v)
  do.call(cat, c(list(format(Sys.time(), "%Y-%m-%d %H:%M:%S")), x, list("\n")))
}

# The advanced search is an ASP.NET form: each step posts the form's
# fields back with the button pressed
form_fields <- function(html) {
  doc <- xml2::read_html(html)
  inp <- xml2::xml_find_all(doc, "//input[@type='hidden' or @type='text']")
  v <- xml2::xml_attr(inp, "value")
  v[is.na(v)] <- ""
  stats::setNames(as.list(v), xml2::xml_attr(inp, "name"))
}

post <- function(h, fields) {
  body <- paste(paste0(curl::curl_escape(names(fields)), "=", curl::curl_escape(unlist(fields))), collapse = "&")
  curl::handle_setopt(h, post = TRUE, postfields = body)
  curl::handle_setheaders(h, "Content-Type" = "application/x-www-form-urlencoded")
  r <- curl::curl_fetch_memory(search_url, handle = h)
  curl::handle_setopt(h, httpget = TRUE)
  Sys.sleep(2)
  r
}

# The trials registered from `from` to `to` (Dates) as XML (raw), or an
# error message; 0 trials gives an empty export
export_range <- function(from, to) {
  h <- curl::new_handle(useragent = ua, cookiefile = "", followlocation = TRUE, timeout = 900)
  r <- curl::curl_fetch_memory(search_url, handle = h)
  if (r$status_code != 200) return(paste("search page: status", r$status_code))
  f <- form_fields(rawToChar(r$content))
  f[["ctl00$ContentPlaceHolder1$ddlTitle"]] <- "OperatorNone"
  f[["ctl00$ContentPlaceHolder1$ddlOperatorCondition"]] <- "OperatorAND"
  f[["ctl00$ContentPlaceHolder1$ddlOperatorIntervention"]] <- "OperatorAND"
  f[["ctl00$ContentPlaceHolder1$ddlRecruitingStatus"]] <- "ALL"
  f[["ctl00$ContentPlaceHolder1$txtDateStart"]] <- format(from, "%d/%m/%Y")
  f[["ctl00$ContentPlaceHolder1$txtDateEnd"]] <- format(to, "%d/%m/%Y")
  f[["ctl00$ContentPlaceHolder1$btnSearch"]] <- "Search"
  r <- post(h, f)
  html <- rawToChar(r$content)
  found <- regmatches(html, regexpr("[0-9]+ records for [0-9]+ trials found", html))
  if (!length(found)) {
    if (grepl("No results|0 records", html)) return(charToRaw("<Trials_downloaded_from_ICTRP></Trials_downloaded_from_ICTRP>"))
    return("search: no result count")
  }
  # the terms of use
  f <- form_fields(html)
  f[["ctl00$ContentPlaceHolder1$btnExport"]] <- "I agree"
  r <- post(h, f)
  f <- form_fields(rawToChar(r$content))
  f[["ctl00$ContentPlaceHolder1$ucExportDefault$butExportAllTrials"]] <- "Export all trials to XML"
  r <- post(h, f)
  type <- curl::parse_headers_list(r$headers)[["content-type"]]
  if (r$status_code != 200 || !grepl("xml", type %||% ""))
    return(sprintf("export: status %d, %s", r$status_code, type %||% "no type"))
  tail <- rawToChar(utils::tail(r$content, 200))
  if (!grepl("</Trials_downloaded_from_ICTRP>", tail)) return("export: cut off")
  attr(r$content, "found") <- found
  r$content
}

raw_path <- function(from, to) file.path(dir, "raw", sprintf("%s_%s.xml.gz", from, to))

# A range, split in halves when its export fails (down to one day)
fetch_range <- function(from, to, again = FALSE) {
  path <- raw_path(from, to)
  if (file.exists(path) && !again) return(invisible(TRUE))
  got <- tryCatch(export_range(from, to), error = \(e) conditionMessage(e))
  if (is.raw(got)) {
    con <- gzfile(path, "wb")
    writeBin(as.vector(got), con)
    close(con)
    log_line(from, "to", to, "-", attr(got, "found") %||% "0 trials", sprintf("(%.1f MB)", length(got) / 1e6))
    return(invisible(TRUE))
  }
  cat(format(from), format(to), gsub("[\t\n]", " ", got), format(Sys.time()), sep = "\t", file = file.path(dir, "errors.tsv"), append = TRUE)
  cat("\n", file = file.path(dir, "errors.tsv"), append = TRUE)
  log_line(from, "to", to, "failed:", got)
  if (to > from) {
    mid <- from + floor(as.numeric(to - from) / 2)
    fetch_range(from, mid, again)
    fetch_range(mid + 1, to, again)
  } else {
    Sys.sleep(60)
  }
}

months <- function(from, to) {
  starts <- seq(as.Date(format(from, "%Y-%m-01")), to, by = "month")
  ends <- c(starts[-1] - 1, to)
  ends[length(ends)] <- min(ends[length(ends)], to)
  data.frame(from = starts, to = pmin(ends, to))
}

# 1. Every month of registration since 1999, and all before 1999 at once
if (step == "fetch") {
  fetch_range(as.Date("1900-01-01"), as.Date("1998-12-31"))
  m <- months(as.Date("1999-01-01"), Sys.Date())
  # the last month is not complete: fetched again by update
  for (i in seq_len(nrow(m))) fetch_range(m$from[i], m$to[i])
  log_line("done")
}

# 2. The months of the last 90 days again, for new and changed trials
if (step == "update") {
  m <- months(Sys.Date() - 90, Sys.Date())
  old <- list.files(file.path(dir, "raw"), "\\.xml\\.gz$", full.names = TRUE)
  ranges <- do.call(rbind, strsplit(sub("\\.xml\\.gz$", "", basename(old)), "_"))
  for (i in seq_len(nrow(m))) {
    # the ranges stored for this month are replaced by the new month
    gone <- old[as.Date(ranges[, 1]) >= m$from[i] & as.Date(ranges[, 2]) <= m$to[i] |
                as.Date(ranges[, 1]) >= m$from[i] & as.Date(ranges[, 1]) <= m$to[i]]
    fetch_range(m$from[i], m$to[i], again = TRUE)
    if (file.exists(raw_path(m$from[i], m$to[i]))) unlink(setdiff(gone, raw_path(m$from[i], m$to[i])))
  }
  log_line("done")
}

# 2b. The days that no stored export covers (a range whose export failed
# down to single days, as when the network dropped), fetched one by one
if (step == "gaps") {
  old <- list.files(file.path(dir, "raw"), "\\.xml\\.gz$")
  ranges <- do.call(rbind, strsplit(sub("\\.xml\\.gz$", "", old), "_"))
  from <- as.Date(ranges[, 1])
  to <- as.Date(ranges[, 2])
  days <- seq(as.Date("1999-01-01"), max(to), by = "day")
  covered <- unique(do.call(c, lapply(which(from >= as.Date("1999-01-01")), \(i) seq(from[i], to[i], by = "day"))))
  missing <- days[!days %in% covered]
  log_line(length(missing), "days not covered:", paste(format(missing), collapse = ", "))
  for (d in as.list(missing)) fetch_range(d, d)
  log_line("done")
}

# 3. One table of all trials: one row per trial (the last export of it),
# the 24 items as text, and the date WHO processed it. Each export file is
# read once into a part (parts/<file>.parquet, made again only when the file
# is newer), so the whole table (8 GB in memory) is never held at once: the
# newest export of each trial is chosen from the numbers and dates alone, and
# ictrp.parquet is written in groups of trials, sorted by number. ictrp.rds
# and ictrp.tsv.gz (for metacheck's ictrp_info() with a local snapshot) are
# made from it unless ICTRP_PARQUET_ONLY is set.
if (step == "build") {
  files <- sort(list.files(file.path(dir, "raw"), "\\.xml\\.gz$", full.names = TRUE))
  part_dir <- file.path(dir, "parts")
  dir.create(part_dir, showWarnings = FALSE)
  part_of <- file.path(part_dir, sub("\\.xml\\.gz$", ".parquet", basename(files)))
  for (i in seq_along(files)) {
    if (file.exists(part_of[i]) && file.mtime(part_of[i]) >= file.mtime(files[i])) next
    doc <- xml2::read_xml(gzfile(files[i]), options = c("HUGE", "NOBLANKS", "RECOVER"))
    trials <- xml2::xml_find_all(doc, "//Trial")
    fields <- if (length(trials)) unique(xml2::xml_name(xml2::xml_children(trials[[1]]))) else "TrialID"
    cols <- lapply(fields, \(f) trimws(xml2::xml_text(xml2::xml_find_first(trials, f))))
    names(cols) <- fields
    rows <- as.data.frame(cols)
    rows[rows == ""] <- NA
    # where each row is, to choose between exports of the same date as before
    rows$part <- rep(i, nrow(rows))
    rows$row <- seq_len(nrow(rows))
    arrow::write_parquet(rows, part_of[i], compression = "zstd")
    if (i %% 25 == 0) log_line(i, "of", length(files), "files")
  }
  unlink(setdiff(list.files(part_dir, "\\.parquet$", full.names = TRUE), part_of))
  parts <- arrow::open_dataset(part_of, unify_schemas = TRUE)
  # the newest export of each trial; of exports of the same date, the first
  # in the order of the files
  ix <- as.data.frame(dplyr::collect(dplyr::select(parts, TrialID, Export_date, Secondary_ID, part, row)))
  ix$Export_date <- as.POSIXct(ix$Export_date, format = "%m/%d/%Y %H:%M:%S", tz = "UTC")
  ix <- ix[order(-as.numeric(ix$Export_date), ix$part, ix$row, na.last = TRUE), , drop = FALSE]
  ix <- ix[!duplicated(ix$TrialID), , drop = FALSE]
  ix <- ix[order(ix$TrialID), , drop = FALSE]
  # every registration number of a trial (its own and its secondary ids), in
  # the form registration_ids() gives, so ictrp_info() finds a trial by any
  # of them (an old NTR number finds its NL-OMON record); the context words
  # some forms need in an article are not needed here
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  registries <- metacheck:::.prereg_registries()
  registries$context <- NA
  registries <- registries[registries$kind %in% "number", , drop = FALSE]
  text <- paste(ix$TrialID, ifelse(is.na(ix$Secondary_ID), "", ix$Secondary_ID))
  # in chunks: all 1.2 million texts at once take gigabytes for each pattern
  found <- do.call(rbind, lapply(split(seq_along(text), (seq_along(text) - 1) %/% 100000), \(i) {
    f <- metacheck:::.prereg_numbers_in(text[i], registries)
    f$i <- i[f$i]
    f
  }))
  ids <- tapply(found$id, found$i, \(x) paste(unique(x), collapse = "; "))
  ix$ids <- NA_character_
  ix$ids[as.integer(names(ids))] <- ids
  log_line(sum(!is.na(ix$ids)), "of", nrow(ix), "trials with a registration number metacheck knows")
  # the table as Parquet, in groups of 50,000 trials, with the start of each
  # trial's number, so that the snapshots' publish.R reads only the columns
  # and trials it needs
  columns <- setdiff(names(parts), c("part", "row"))
  schema <- NULL
  tmp <- file.path(dir, "ictrp.parquet.tmp")
  sink <- arrow::FileOutputStream$create(tmp)
  writer <- NULL
  for (start in seq(1, nrow(ix), by = 50000)) {
    want <- ix[start:min(nrow(ix), start + 49999), c("TrialID", "part", "row", "ids")]
    rows <- as.data.frame(dplyr::collect(dplyr::filter(parts, TrialID %in% want$TrialID)))
    rows <- merge(rows, want, by = c("TrialID", "part", "row"))
    rows <- rows[order(rows$TrialID), c(columns, "ids"), drop = FALSE]
    rows$Export_date <- as.POSIXct(rows$Export_date, format = "%m/%d/%Y %H:%M:%S", tz = "UTC")
    rows$trial_prefix <- sub("[-/0-9].*$", "", toupper(rows$TrialID))
    if (is.null(writer)) {
      schema <- arrow::arrow_table(rows[0, , drop = FALSE])$schema
      writer <- arrow::ParquetFileWriter$create(schema, sink,
        properties = arrow::ParquetWriterProperties$create(names(rows), compression = "zstd"))
    }
    writer$WriteTable(arrow::arrow_table(rows, schema = schema), chunk_size = 10000)
  }
  writer$Close()
  sink$close()
  file.rename(tmp, file.path(dir, "ictrp.parquet"))
  log_line(nrow(ix), "trials written to", file.path(dir, "ictrp.parquet"))
  if (!nzchar(Sys.getenv("ICTRP_PARQUET_ONLY"))) {
    out <- as.data.frame(arrow::read_parquet(file.path(dir, "ictrp.parquet")))
    out$trial_prefix <- NULL
    con <- gzfile(file.path(dir, "ictrp.tsv.gz"), "w", encoding = "UTF-8")
    utils::write.table(out, con, sep = "\t", quote = TRUE, row.names = FALSE, na = "")
    close(con)
    saveRDS(out, file.path(dir, "ictrp.rds"))
    log_line(nrow(out), "trials written to", file.path(dir, "ictrp.tsv.gz"), "and ictrp.rds")
  }
}
