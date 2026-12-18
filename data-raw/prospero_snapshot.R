# A snapshot of all of PROSPERO: every registration with every version, so
# metacheck can look registrations up without asking PROSPERO each time, and
# as a lasting copy. Made with the API PROSPERO's public pages use, with the
# consent of CRD for good-faith use: one request at a time, about three a
# second, identified as metacheck.
#
#   Rscript data-raw/prospero_snapshot.R list    # the record ids (~540 requests)
#   Rscript data-raw/prospero_snapshot.R fetch   # every record (~2 days; resumes)
#   Rscript data-raw/prospero_snapshot.R build   # one table of all records
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# prospero/: ids.tsv, raw/<thousands>/<record id>.json.gz (the API's answer
# as is), errors.tsv, and prospero.tsv.gz.

args <- commandArgs(TRUE)
step <- if (length(args)) args[1] else "list"
dir <- Sys.getenv("METACHECK_SNAPSHOT_DIR", getOption("metacheck.snapshot.dir", "~/metacheck_snapshots"))
dir <- file.path(path.expand(trimws(dir)), "prospero")
dir.create(file.path(dir, "raw"), recursive = TRUE, showWarnings = FALSE)
api <- "https://www.crd.york.ac.uk/PROSPERO/api/"
ua <- "metacheck (https://www.scienceverse.org/metacheck/)"

# the header PROSPERO's own pages send with each request
token <- function() base64enc::base64encode(charToRaw(format(round(as.numeric(Sys.time()) * 1000), scientific = FALSE)))

request <- function(req) {
  req |>
    httr2::req_user_agent(ua) |>
    httr2::req_headers(`prospero-auth-token` = token()) |>
    httr2::req_retry(max_tries = 5, backoff = \(i) 30 * i,
                     is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
    httr2::req_timeout(120) |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()
}

log_line <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n")

# 1. The ids of all records, by pages of 1,000 of a search that finds every
# record (all records are of a review). The search gives at most 500,000
# results, and the order of the pages is not strictly by id, so the ids are
# deduplicated, and searched again from the other end for the rest, until
# 5 pages add nothing. About 1,600 of the total (0.3%) are not found either
# way. Each page is kept (list/), so the step resumes where it stopped.
if (step == "list") {
  dir.create(file.path(dir, "list"), showWarnings = FALSE)
  ids <- list()
  total <- NA
  n <- 0
  for (order in c("asc", "desc")) {
    page <- 1
    idle <- 0
    repeat {
      path <- file.path(dir, "list", sprintf("%s_%03d.rds", order, page))
      if (file.exists(path)) {
        got <- readRDS(path)
      } else {
        body <- list(term = "review", actual = "review", line = 1, page = page, nperpage = 1000,
                     sort = "id", sortorder = order, filters = list(), download = FALSE)
        resp <- request(httr2::request(paste0(api, "search")) |> httr2::req_body_json(body))
        if (httr2::resp_status(resp) != 200) stop("search page ", page, ": status ", httr2::resp_status(resp))
        res <- httr2::resp_body_json(resp)[[1]]
        hits <- res$retvals$hits$hits
        # past the last page the search gives (no total, no hits)
        if (is.null(res$retvals$hits$total$value) || !length(hits)) break
        got <- list(total = res$retvals$hits$total$value, ids = do.call(rbind, lapply(hits, \(h) {
          s <- h[["_source"]]
          data.frame(recordid = s$recordid, accessionnumber = s$accessionnumber,
                     yearfirstpublished = s$yearfirstpublished %||% NA, recordtype = s$recordtype %||% NA,
                     reviewstatus = s$reviewstatus %||% NA, editingstatus = s$editingstatus %||% NA)
        })))
        saveRDS(got, path)
        Sys.sleep(1)
      }
      total <- got$total
      ids[[length(ids) + 1]] <- got$ids
      n_before <- n
      n <- length(unique(unlist(lapply(ids, `[[`, "recordid"))))
      idle <- if (n > n_before) 0 else idle + 1
      log_line(order, "page", page, "of", ceiling(total / 1000), "-", n, "ids of", total)
      # the pages from the other end that add nothing more
      if (n >= total || page * 1000 >= total || (order == "desc" && idle >= 5)) break
      page <- page + 1
    }
    if (!is.na(total) && n >= total) break
  }
  ids <- do.call(rbind, ids)
  ids <- ids[!duplicated(ids$recordid), ]
  ids <- ids[order(as.integer(ids$recordid)), ]
  utils::write.table(ids, file.path(dir, "ids.tsv"), sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  log_line(nrow(ids), "ids of", total, "written to", file.path(dir, "ids.tsv"))
}

raw_path <- function(recordid) {
  file.path(dir, "raw", as.integer(recordid) %/% 1000, paste0(recordid, ".json.gz"))
}

# 2. Every record, with every version, as the API gives it. A record stored
# already is not asked for again, so the step can be stopped and started.
if (step == "fetch") {
  ids <- utils::read.delim(file.path(dir, "ids.tsv"), colClasses = "character")
  todo <- ids[!file.exists(raw_path(ids$recordid)), ]
  log_line(nrow(todo), "of", nrow(ids), "records to fetch")
  errors <- file.path(dir, "errors.tsv")
  start <- Sys.time()
  for (i in seq_len(nrow(todo))) {
    id <- todo$accessionnumber[i]
    rec <- todo$recordid[i]
    resp <- tryCatch(request(httr2::request(paste0(api, "view/", id, "/0/0"))),
                     error = \(e) conditionMessage(e))
    status <- if (is.character(resp)) resp else httr2::resp_status(resp)
    if (identical(status, 200L)) {
      path <- raw_path(rec)
      dir.create(dirname(path), showWarnings = FALSE)
      con <- gzfile(path, "wb")
      writeBin(httr2::resp_body_raw(resp), con)
      close(con)
    } else {
      cat(rec, id, gsub("[\t\n]", " ", status), format(Sys.time()), sep = "\t", file = errors, append = TRUE)
      cat("\n", file = errors, append = TRUE)
      # a server that does not answer: wait before going on
      if (is.character(resp) || status >= 500) Sys.sleep(60)
    }
    if (i %% 500 == 0) {
      rate <- i / as.numeric(difftime(Sys.time(), start, units = "secs"))
      log_line(i, "of", nrow(todo), sprintf("(%.2f a second; %.1f days to go)", rate, (nrow(todo) - i) / rate / 86400))
    }
    Sys.sleep(0.2)
  }
  log_line("done")
}

# 3. One table of all records, with the fields of prospero_info(): the
# current version and what was registered first
if (step == "build") {
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  fields <- metacheck:::.prospero_fields()
  files <- list.files(file.path(dir, "raw"), "\\.json\\.gz$", recursive = TRUE, full.names = TRUE)
  log_line(length(files), "records")
  rows <- vector("list", length(files))
  for (i in seq_along(files)) {
    body <- tryCatch(jsonlite::fromJSON(paste(readLines(files[i], warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                                        simplifyVector = FALSE), error = \(e) NULL)
    if (is.null(body) || !length(body$json)) next
    rows[[i]] <- tryCatch(metacheck:::.prospero_record_row(body, fields), error = \(e) NULL)
    if (i %% 10000 == 0) log_line(i, "of", length(files))
  }
  out <- dplyr::bind_rows(rows)
  out$url <- paste0("https://www.crd.york.ac.uk/PROSPERO/view/", out$id)
  out$snapshot_date <- format(Sys.Date())
  con <- gzfile(file.path(dir, "prospero.tsv.gz"), "w", encoding = "UTF-8")
  utils::write.table(out, con, sep = "\t", quote = TRUE, row.names = FALSE, na = "")
  close(con)
  saveRDS(out, file.path(dir, "prospero.rds"))
  log_line(nrow(out), "records written to", file.path(dir, "prospero.tsv.gz"))
}
