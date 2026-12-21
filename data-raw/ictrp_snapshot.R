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
#   Rscript data-raw/ictrp_snapshot.R check   # every trial of the registries taken from ICTRP again, compared with the table
#   Rscript data-raw/ictrp_snapshot.R build   # one table of all trials
#
# update finds new trials, by date of registration. A trial that changes later
# is not found by it: the portal cannot be searched by date of change. check
# (every three months) therefore exports each registry again, by the start of
# its trial numbers, compares every trial with the table and writes what
# changed (check/<day>/report.txt, changes.parquet, old_versions.parquet);
# build then takes the new exports, unless more trials changed than
# ICTRP_CHECK_MAX_CHANGED (default 0.2) allows: then the exports wait until
# build is run with ICTRP_CHECK_ACCEPT=1. In Chinese trials of April 2020, 5%
# had changed by December 2026, and of those one in five had a primary outcome
# that was no outcome before. Registries metacheck reads itself
# (ClinicalTrials.gov, ISRCTN, EU-CTR, CTIS, DRKS) are left out of check.
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# ictrp/: raw/<from>_<to>.xml.gz (the export as is), errors.tsv,
# raw_check/ (the exports of the last check), check/<day>/ (a check: its
# exports until build takes them, and its report), ids_cache.parquet (the
# registration numbers found in each trial),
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
  # the portal's failures pass (a month fails and a larger one succeeds a
  # minute later), so a range is asked for once more before it is halved
  if (!is.raw(got)) {
    log_line(from, "to", to, "failed:", got, "- asked once more")
    Sys.sleep(60)
    got <- tryCatch(export_range(from, to), error = \(e) conditionMessage(e))
  }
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

# An export file as a table: one row per trial in it, the items as text. The
# items are those of all its trials: a trial has no element for an item that
# is empty, so the first trial alone does not name them all (until 0.6.1.8 it
# was used, and a file whose first trial had no primary outcome gave none for
# any of its trials).
read_export <- function(file) {
  doc <- xml2::read_xml(gzfile(file), options = c("HUGE", "NOBLANKS", "RECOVER"))
  trials <- xml2::xml_find_all(doc, "//Trial")
  fields <- if (length(trials)) unique(xml2::xml_name(xml2::xml_find_all(doc, "//Trial/*"))) else "TrialID"
  cols <- lapply(fields, \(f) trimws(xml2::xml_text(xml2::xml_find_first(trials, f))))
  names(cols) <- fields
  rows <- as.data.frame(cols)
  rows[rows == ""] <- NA
  rows
}

# The trials the portal's simple search finds for `query` (the start of a
# trial number and *), as XML (raw) with the number of trials found, or an
# error message. The search looks in every item, so it also gives trials of
# other registries that name such a number.
default_url <- "https://trialsearch.who.int/Default.aspx"
export_search <- function(query, expected) {
  h <- curl::new_handle(useragent = ua, cookiefile = "", followlocation = TRUE, timeout = 1800)
  post_default <- function(fields) {
    body <- paste(paste0(curl::curl_escape(names(fields)), "=", curl::curl_escape(unlist(fields))), collapse = "&")
    curl::handle_setopt(h, post = TRUE, postfields = body)
    curl::handle_setheaders(h, "Content-Type" = "application/x-www-form-urlencoded")
    r <- curl::curl_fetch_memory(default_url, handle = h)
    curl::handle_setopt(h, httpget = TRUE)
    Sys.sleep(2)
    r
  }
  r <- curl::curl_fetch_memory(default_url, handle = h)
  if (r$status_code != 200) return(paste("search page: status", r$status_code))
  f <- form_fields(rawToChar(r$content))
  f[["TextBox1"]] <- query
  f[["chkWithoutSynonyms"]] <- "on"
  f[["Button1"]] <- "Search"
  r <- post_default(f)
  html <- rawToChar(r$content)
  found <- regmatches(html, regexpr("[0-9]+ records for [0-9]+ trials found", html))
  if (!length(found)) return(if (grepl("No results", html)) "search: no results" else "search: no result count")
  n <- as.numeric(sub(".* for ([0-9]+) trials.*", "\\1", found))
  # a search that finds far fewer or far more trials than the table has with
  # this start does not search the numbers (PER* finds every word in per)
  if (n < 0.9 * expected || n > max(3 * expected, expected + 10000))
    return(sprintf("search: %d trials found, %d expected", n, expected))
  # the terms of use
  f <- form_fields(html)
  f[["Button13"]] <- "I agree"
  r <- post_default(f)
  f <- form_fields(rawToChar(r$content))
  f[["Button14"]] <- "Export all trials to XML"
  r <- post_default(f)
  type <- curl::parse_headers_list(r$headers)[["content-type"]]
  if (r$status_code != 200 || !grepl("xml", type %||% ""))
    return(sprintf("export: status %d, %s", r$status_code, type %||% "no type"))
  tail <- rawToChar(utils::tail(r$content, 200))
  if (!grepl("</Trials_downloaded_from_ICTRP>", tail)) return("export: cut off")
  attr(r$content, "found") <- found
  r$content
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

# 2c. Every trial of the registries taken from ICTRP again, to find the
# trials that changed since they were stored. Each registry is exported by
# the start of its trial numbers, in pieces of at most about 12,000 trials
# (the numbers the table has tell the pieces); a piece whose search or export
# fails is asked for once more and then split. Each trial is then compared
# with the table, item by item. Nothing outside check/<day>/ changes: build
# takes the exports. A check that was stopped goes on where it was.
if (step == "check") {
  table_path <- file.path(dir, "ictrp.parquet")
  if (!file.exists(table_path)) stop("no ictrp.parquet to compare with: run build first")
  # registries metacheck reads itself are not taken from ICTRP
  own <- c("ClinicalTrials.gov", "ISRCTN", "EU Clinical Trials Register", "German Clinical Trials Register",
           "Clinical Trials Information System")
  only <- trimws(strsplit(Sys.getenv("ICTRP_CHECK_REGISTRIES"), ",")[[1]])
  stored <- arrow::open_dataset(table_path)
  have <- as.data.frame(dplyr::collect(dplyr::select(stored, TrialID, Source_Register)))
  have <- have[!have$Source_Register %in% own & !is.na(have$TrialID), , drop = FALSE]
  if (length(only)) have <- have[have$Source_Register %in% only, , drop = FALSE]
  runs <- list.dirs(file.path(dir, "check"), recursive = FALSE)
  open_runs <- runs[!file.exists(file.path(runs, "status.txt"))]
  run <- if (length(open_runs)) max(open_runs) else file.path(dir, "check", format(Sys.Date()))
  dir.create(run, recursive = TRUE, showWarnings = FALSE)
  log_line("check", basename(run), "-", nrow(have), "trials of", length(unique(have$Source_Register)), "registries")
  most <- as.integer(Sys.getenv("ICTRP_CHECK_PIECE", "12000"))
  piece_file <- function(start) file.path(run, paste0(gsub("[^A-Za-z0-9]", "_", start), ".xml.gz"))
  # The search takes a number apart at hyphens and slashes and matches whole
  # words, or the start of a word of at least three characters: ChiCTR24*,
  # CTRI/2024* and NL-OMON5* find their trials, CTRI/2024/01* and RBR-1* find
  # none. So a piece that is too large is split by the next character, and
  # when its parts cannot be searched, the piece is asked for whole, up to
  # ICTRP_CHECK_PIECE_MOST trials (default 30,000).
  hard <- as.integer(Sys.getenv("ICTRP_CHECK_PIECE_MOST", "30000"))
  # the trials a piece did not give, with the reason
  not_covered <- list()
  # the searches that cannot give their trials (too many others found, or none)
  # are not asked again when a check goes on; a search the portal failed on is
  # asked again
  failed_file <- file.path(run, "failed.tsv")
  failed <- if (file.exists(failed_file)) utils::read.delim(failed_file, header = FALSE, col.names = c("start", "why"), quote = "") else
    data.frame(start = character(0), why = character(0))
  # can the search find numbers by this start (a hyphen or slash at its end is left out)
  searchable <- function(start) {
    word <- sub("[-/]+$", "", start)
    !grepl("[-/]", word) | nchar(sub("^.*[-/]", "", word)) >= 3
  }
  # gives TRUE when the trials of `ids` that begin with `start` are exported
  fetch_piece <- function(start, ids, whole = FALSE) {
    mine <- ids[startsWith(ids, start)]
    if (!length(mine)) return(TRUE)
    children <- sort(unique(substr(mine[nchar(mine) > nchar(start)], 1, nchar(start) + 1)))
    in_parts <- function() all(vapply(children, fetch_piece, logical(1), ids = mine))
    if (length(mine) > most && !whole && length(children)) {
      # (CTRI/2024/ has only parts that cannot be searched, CTRI/2024/0 and /1)
      whole_first <- length(mine) <= hard && searchable(start) && !any(searchable(children))
      if (!whole_first && in_parts()) return(TRUE)
      if (length(mine) > hard) return(FALSE)
      ok <- fetch_piece(start, ids, whole = TRUE)
      if (ok) not_covered[startsWith(as.character(names(not_covered)), start)] <<- NULL
      return(ok)
    }
    path <- piece_file(start)
    if (file.exists(path)) return(TRUE)
    give_up <- function(why, split) {
      if (split && !whole && length(children)) return(in_parts())
      not_covered[[start]] <<- data.frame(TrialID = mine, reason = why)
      FALSE
    }
    if (!searchable(start)) return(give_up("the search needs three characters of a word", split = TRUE))
    query <- paste0(sub("[-/]+$", "", start), "*")
    if (start %in% failed$start) return(give_up(failed$why[match(start, failed$start)], split = length(mine) > 2000))
    got <- tryCatch(export_search(query, length(mine)), error = \(e) conditionMessage(e))
    if (!is.raw(got) && !grepl("^search: (no results|[0-9])", got)) {
      log_line(query, "failed:", got, "- asked once more")
      Sys.sleep(60)
      got <- tryCatch(export_search(query, length(mine)), error = \(e) conditionMessage(e))
    }
    if (is.raw(got)) {
      tmp <- paste0(path, ".tmp")
      con <- gzfile(tmp, "wb")
      writeBin(as.vector(got), con)
      close(con)
      # the export must hold the trials the table has with this start
      there <- read_export(tmp)$TrialID
      if (mean(mine %in% there) >= 0.95) {
        file.rename(tmp, path)
        log_line(query, "-", attr(got, "found"), sprintf("(%.1f MB); %d of %d stored trials in it", length(got) / 1e6,
                                                          sum(mine %in% there), length(mine)))
        return(TRUE)
      }
      unlink(tmp)
      got <- sprintf("export holds %d of the %d stored trials", sum(mine %in% there), length(mine))
    }
    log_line(query, "failed:", got, "-", length(mine), "trials")
    if (grepl("^search: (no results|[0-9])", got))
      cat(start, "\t", gsub("[\t\r\n]", " ", got), "\n", sep = "", file = failed_file, append = TRUE)
    # a large piece is tried in parts; a small one that cannot be searched is left
    give_up(got, split = length(mine) > 2000)
  }
  # the starts: each trial number up to its first digit (ChiCTR, ChiCTR-TRC-,
  # CTRI/, JPRN-UMIN), without the ones that begin with another
  starts <- sort(unique(sub("[0-9].*$", "", have$TrialID)))
  starts <- starts[nzchar(starts)]
  starts <- starts[!vapply(starts, \(x) any(starts != x & startsWith(x, starts)), logical(1))]
  for (start in starts) fetch_piece(start, have$TrialID)
  not_covered <- dplyr::bind_rows(c(list(data.frame(TrialID = character(0), reason = character(0))), not_covered))
  if (nrow(not_covered)) log_line(nrow(not_covered), "trials not covered:", paste(names(table(not_covered$reason)), table(not_covered$reason), collapse = "; "))
  none <- have$TrialID[!grepl("^[^0-9]", have$TrialID)]
  if (length(none)) not_covered <- rbind(not_covered, data.frame(TrialID = none, reason = "number starts with a digit"))

  # The comparison: the items of each exported trial beside the ones in the
  # table (spaces made equal). The date of export, WHO's internal number and
  # the date WHO last refreshed the trial are not items of the trial.
  squish <- function(x) {
    x <- gsub("\\s+", " ", trimws(as.character(x)))
    x[is.na(x)] <- ""
    x
  }
  aside <- c("Export_date", "Internal_Number", "Last_Refreshed_on", "ids", "trial_prefix", "part", "row")
  changes <- list()
  old_versions <- list()
  seen <- character(0)
  counts <- list()
  for (f in list.files(run, "\\.xml\\.gz$", full.names = TRUE)) {
    new <- read_export(f)
    new <- new[!is.na(new$TrialID) & !duplicated(new$TrialID) & !new$TrialID %in% seen, , drop = FALSE]
    # trials of other registries that the search also gave are not compared
    new <- new[new$TrialID %in% have$TrialID | !new$Source_Register %in% own, , drop = FALSE]
    if (length(only)) new <- new[new$Source_Register %in% only, , drop = FALSE]
    if (!nrow(new)) next
    seen <- c(seen, new$TrialID)
    ids <- new$TrialID
    old <- as.data.frame(dplyr::collect(dplyr::filter(stored, TrialID %in% !!ids)))
    old <- old[match(new$TrialID, old$TrialID), , drop = FALSE]
    is_new <- is.na(old$TrialID)
    items <- setdiff(intersect(names(new), names(old)), aside)
    differs <- vapply(items, \(i) squish(new[[i]]) != squish(old[[i]]), logical(nrow(new)))
    differs <- matrix(differs, nrow = nrow(new), dimnames = list(NULL, items))
    differs[is_new, ] <- FALSE
    at <- which(differs, arr.ind = TRUE)
    if (nrow(at)) changes[[f]] <- data.frame(
      TrialID = new$TrialID[at[, 1]], Source_Register = new$Source_Register[at[, 1]], item = items[at[, 2]],
      old = old[cbind(at[, 1], match(items[at[, 2]], names(old)))],
      new = new[cbind(at[, 1], match(items[at[, 2]], names(new)))],
      refreshed_old = old$Last_Refreshed_on[at[, 1]], refreshed_new = new$Last_Refreshed_on[at[, 1]])
    changed <- rowSums(differs) > 0
    if (any(changed)) old_versions[[f]] <- old[changed, , drop = FALSE]
    counts[[f]] <- data.frame(Source_Register = new$Source_Register, new = is_new, changed = changed,
                              refreshed = !is_new & squish(new$Last_Refreshed_on) != squish(old$Last_Refreshed_on))
  }
  changes <- dplyr::bind_rows(c(list(data.frame(TrialID = character(0), item = character(0))), changes))
  counts <- dplyr::bind_rows(counts)
  # (the files of an earlier comparison of this check are not left)
  unlink(file.path(run, c("changes.parquet", "old_versions.parquet", "not_covered.tsv")))
  if (nrow(changes)) arrow::write_parquet(changes, file.path(run, "changes.parquet"), compression = "zstd")
  if (length(old_versions)) arrow::write_parquet(dplyr::bind_rows(old_versions), file.path(run, "old_versions.parquet"), compression = "zstd")
  if (nrow(not_covered)) utils::write.table(not_covered, file.path(run, "not_covered.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
  missing <- setdiff(have$TrialID, c(seen, not_covered$TrialID))
  compared <- sum(!counts$new)
  share <- if (compared) sum(counts$changed) / compared else 0
  limit <- as.numeric(Sys.getenv("ICTRP_CHECK_MAX_CHANGED", "0.2"))
  per <- function(x) table(factor(x, levels = sort(unique(have$Source_Register))))
  by_registry <- data.frame(stored = as.vector(per(have$Source_Register)),
                            compared = as.vector(per(counts$Source_Register[!counts$new])),
                            changed = as.vector(per(counts$Source_Register[counts$changed])),
                            refreshed_by_WHO = as.vector(per(counts$Source_Register[counts$refreshed])),
                            new = as.vector(per(counts$Source_Register[counts$new])),
                            not_covered = as.vector(per(have$Source_Register[have$TrialID %in% not_covered$TrialID])),
                            not_in_exports = as.vector(per(have$Source_Register[have$TrialID %in% missing])),
                            row.names = names(per(have$Source_Register)))
  by_item <- sort(table(changes$item), decreasing = TRUE)
  report <- c(
    sprintf("ICTRP check of %s, compared on %s", basename(run), format(Sys.time(), "%Y-%m-%d %H:%M")),
    sprintf("%d trials in the table for the registries checked; %d compared, %d changed (%.2f%%), %d new, %d not covered, %d not in the exports",
            nrow(have), compared, sum(counts$changed), 100 * share, sum(counts$new), nrow(not_covered), length(missing)),
    "", "Per registry:", utils::capture.output(print(by_registry)),
    "", "Trials changed per item:", if (length(by_item)) utils::capture.output(print(as.data.frame(by_item, responseName = "trials"))) else "none",
    "", "changes.parquet: each changed item with its old and new text; old_versions.parquet: the changed trials as they were in the table.")
  writeLines(report, file.path(run, "report.txt"))
  cat(report, sep = "\n")
  status <- if (share > limit) sprintf("held: %.1f%% of the compared trials changed, more than %.0f%%; read report.txt, then build with ICTRP_CHECK_ACCEPT=1",
                                        100 * share, 100 * limit) else "ok"
  covered <- if (nrow(not_covered) + length(missing) == 0 && !length(only)) "covered: all" else
    sprintf("covered: all but %d trials", nrow(not_covered) + length(missing))
  writeLines(c(status, covered), file.path(run, "status.txt"))
  log_line("check", basename(run), "-", status, "-", covered)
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
  # the exports of a finished check are taken first (see step 2c)
  taken <- file.path(dir, "raw_check")
  dir.create(taken, showWarnings = FALSE)
  for (run in list.dirs(file.path(dir, "check"), recursive = FALSE)) {
    status <- if (file.exists(file.path(run, "status.txt"))) readLines(file.path(run, "status.txt"), warn = FALSE) else ""
    if (file.exists(file.path(run, "taken.txt")) || !length(status)) next
    held <- grepl("^held", status[1])
    if (!grepl("^ok", status[1]) && !(held && nzchar(Sys.getenv("ICTRP_CHECK_ACCEPT")))) {
      if (held) log_line("the check of", basename(run), "waits:", status[1], "(ICTRP_CHECK_ACCEPT=1 takes it)")
      next
    }
    new <- list.files(run, "\\.xml\\.gz$", full.names = TRUE)
    # the exports of earlier checks are replaced when this one covers every trial
    if (any(grepl("^covered: all", status))) unlink(list.files(taken, "\\.xml\\.gz$", full.names = TRUE))
    file.rename(new, file.path(taken, paste0("check_", basename(run), "_", basename(new))))
    writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), file.path(run, "taken.txt"))
    log_line("check of", basename(run), "taken:", length(new), "exports")
  }
  files <- sort(c(list.files(file.path(dir, "raw"), "\\.xml\\.gz$", full.names = TRUE),
                  list.files(taken, "\\.xml\\.gz$", full.names = TRUE)))
  part_dir <- file.path(dir, "parts")
  dir.create(part_dir, showWarnings = FALSE)
  part_of <- file.path(part_dir, sub("\\.xml\\.gz$", ".parquet", basename(files)))
  # every export is read again when the function that reads one changed
  reader <- rlang::hash(deparse(read_export))
  reader_file <- file.path(part_dir, "reader.txt")
  same_reader <- file.exists(reader_file) && identical(readLines(reader_file, warn = FALSE), reader)
  if (!same_reader) log_line("the reading of an export changed: all", length(files), "exports are read again")
  for (i in seq_along(files)) {
    if (same_reader && file.exists(part_of[i]) && file.mtime(part_of[i]) >= file.mtime(files[i])) next
    rows <- read_export(files[i])
    # where each row is, to choose between exports of the same date as before
    rows$part <- rep(i, nrow(rows))
    rows$row <- seq_len(nrow(rows))
    arrow::write_parquet(rows, part_of[i], compression = "zstd")
    if (i %% 25 == 0) log_line(i, "of", length(files), "files")
  }
  writeLines(reader, reader_file)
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
  # The numbers found in each trial are kept (ids_cache.parquet), so that only
  # new trials, and trials whose own or secondary numbers changed, are
  # searched: the search of all 1.2 million took 11 minutes of each build. The
  # cache is made again when the registries or the search change.
  cache_path <- file.path(dir, "ids_cache.parquet")
  code <- rlang::hash(list(registries, deparse(body(metacheck:::.prereg_numbers_in))))
  cache <- if (file.exists(cache_path)) as.data.frame(arrow::read_parquet(cache_path)) else NULL
  if (is.null(cache) || !identical(unique(cache$code), code)) cache <- data.frame(text = character(0), ids = character(0))
  ix$ids <- cache$ids[match(text, cache$text)]
  todo <- which(!text %in% cache$text)
  log_line(length(todo), "of", nrow(ix), "trials searched for registration numbers")
  if (length(todo)) {
    # in chunks: all 1.2 million texts at once take gigabytes for each pattern
    found <- do.call(rbind, lapply(split(todo, (seq_along(todo) - 1) %/% 100000), \(i) {
      f <- metacheck:::.prereg_numbers_in(text[i], registries)
      f$i <- i[f$i]
      f
    }))
    ids <- tapply(found$id, found$i, \(x) paste(unique(x), collapse = "; "))
    ix$ids[todo] <- NA_character_
    ix$ids[as.integer(names(ids))] <- ids
  }
  arrow::write_parquet(data.frame(text = text, ids = ix$ids, code = code), cache_path, compression = "zstd")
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
