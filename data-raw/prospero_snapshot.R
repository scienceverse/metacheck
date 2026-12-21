# A snapshot of all of PROSPERO: every registration with every version, so
# metacheck can look registrations up without asking PROSPERO each time, and
# as a lasting copy. Made with the API PROSPERO's public pages use, with the
# consent of CRD for good-faith use: one request at a time, about three a
# second, identified as metacheck.
#
#   Rscript data-raw/prospero_snapshot.R list    # the record ids (~540 requests)
#   Rscript data-raw/prospero_snapshot.R fetch   # every record (~2 days; resumes)
#   Rscript data-raw/prospero_snapshot.R build   # one table of all records (new folders only; several cores)
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# prospero/: ids.tsv, raw/<thousands>/<record id>.json.gz (the API's answer
# as is), errors.tsv, and prospero.parquet (sorted by id, written 50,000 rows
# at a time, so that the build needs little memory) and, unless the
# environment variable PROSPERO_PARQUET_ONLY is set, prospero.rds and
# prospero.tsv.gz, which need the memory of the whole table.
# Run fetch again after network failures: it fetches the records still missing.
# build lists the records that gave no row in build_missing.tsv, with the reason,
# and builds only the folders of raw/ whose records changed since its last run.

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
  # The records are built a folder of raw/ at a time (the records of one
  # thousand record ids), in worker processes (METACHECK_BUILD_CORES, default
  # 6). Each folder's rows are saved in build_parts/, and a folder is built
  # again only when its files are no longer the ones its part was made of, or
  # when the code that reads a record has changed. So an update builds the
  # folders that got new records, and a build that is stopped goes on where
  # it was. METACHECK_BUILD_ALL=1 builds every folder again.
  cores <- as.integer(Sys.getenv("METACHECK_BUILD_CORES", "6"))
  parts_dir <- file.path(dir, "build_parts")
  dir.create(parts_dir, showWarnings = FALSE)
  record_of <- function(f) sub("\\.json\\.gz$", "", basename(f))
  chunks <- split(files, basename(dirname(files)))
  parts <- file.path(parts_dir, paste0(names(chunks), ".rds"))
  # the code a row depends on: the functions that read a record, and the fields
  reads <- c(".prospero_record_row", ".prospero_sections", ".prospero_text", ".prospero_stage",
             ".prospero_date", ".prereg_timing")
  code <- rlang::hash(list(lapply(reads, \(f) deparse(body(get(f, asNamespace("metacheck"))))), fields))
  all_again <- nzchar(Sys.getenv("METACHECK_BUILD_ALL"))
  built <- vapply(seq_along(chunks), \(k) {
    if (all_again || !file.exists(parts[k])) return(FALSE)
    x <- tryCatch(readRDS(parts[k]), error = \(e) NULL)
    is.list(x) && identical(x$code, code) && setequal(x$records, record_of(chunks[[k]]))
  }, logical(1))
  todo <- which(!built)
  log_line(length(todo), "of", length(chunks), "folders of records to build on", cores, "cores")
  # one record as a row, or the reason why it gives none
  read_record <- function(f, fields) {
    body <- tryCatch(jsonlite::fromJSON(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                                        simplifyVector = FALSE), error = \(e) conditionMessage(e))
    if (is.character(body)) return(paste("file not read:", body))
    # in the list of records, but PROSPERO shows no record ("not found")
    if (!length(body$json)) return("no content at PROSPERO")
    row <- tryCatch(metacheck:::.prospero_record_row(body, fields), error = \(e) conditionMessage(e))
    if (is.character(row)) return(paste("record not read:", row))
    row$recordid <- record_of(f)
    row
  }
  # the rows of a set of files, and the records that gave none with the reason
  read_records <- function(f, fields) {
    rows <- lapply(f, read_record, fields = fields)
    none <- vapply(rows, is.character, logical(1))
    list(rows = dplyr::bind_rows(rows[!none]),
         missing = data.frame(recordid = record_of(f[none]), reason = gsub("[\t\n]", " ", as.character(unlist(rows[none])))))
  }
  build_part <- function(k) {
    part <- read_records(chunks[[k]], fields)
    saveRDS(c(part, list(records = record_of(chunks[[k]]), code = code)), parts[k])
    cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "folder", names(chunks)[k], "\n", file = log_file, append = TRUE)
    k
  }
  log_file <- file.path(dirname(dir), "prospero_log.txt")
  if (length(todo)) {
    cl <- parallel::makePSOCKcluster(min(cores, length(todo)))
    parallel::clusterCall(cl, \(p) suppressMessages(devtools::load_all(p, quiet = TRUE)), normalizePath("."))
    parallel::clusterExport(cl, c("chunks", "fields", "parts", "code", "log_file", "read_record", "read_records", "record_of"),
                            environment())
    parallel::parLapplyLB(cl, todo, build_part)
    parallel::stopCluster(cl)
  }
  # The table is written without holding all of it (3.5 GB in December 2026):
  # first each part's record ids are read, then the rows go to
  # prospero.parquet 50,000 at a time, sorted by id.
  seen <- lapply(parts, \(p) {
    x <- readRDS(p)
    # (a part of a folder whose records all gave no row has no columns)
    index <- if (nrow(x$rows)) data.frame(recordid = x$rows$recordid, cited = x$rows$id) else
      data.frame(recordid = character(0), cited = character(0))
    list(index = index, missing = x$missing, types = x$rows[0, , drop = FALSE])
  })
  # the records that gave no row are read once more here, so that a failure
  # in a worker process does not lose a record; the ones that still give none
  # are listed with the reason in build_missing.tsv
  left <- dplyr::bind_rows(lapply(seen, `[[`, "missing"))$recordid
  again <- read_records(files[match(left, record_of(files))], fields)
  missing <- again$missing
  ids <- utils::read.delim(file.path(dir, "ids.tsv"), colClasses = "character")
  missing$accessionnumber <- ids$accessionnumber[match(missing$recordid, ids$recordid)]
  utils::write.table(missing[c("recordid", "accessionnumber", "reason")], file.path(dir, "build_missing.tsv"),
                     sep = "\t", quote = FALSE, row.names = FALSE)
  log_line(length(left), "records gave no row in the parts;", nrow(again$rows), "read now;",
           sum(missing$reason == "no content at PROSPERO"), "without content at PROSPERO;",
           sum(missing$reason != "no content at PROSPERO"), "not read (build_missing.tsv)")
  # where each record's row is: the part (0: read just now), and its id
  index <- dplyr::bind_rows(lapply(seq_along(seen), \(k) cbind(seen[[k]]$index, part = rep(k, nrow(seen[[k]]$index)))))
  if (nrow(again$rows)) index <- rbind(index, data.frame(recordid = again$rows$recordid, cited = again$rows$id, part = 0L))
  # the id is the number PROSPERO lists the record under. The number in the
  # citation, which .prospero_record_row() reads, is absent in some records
  # (189 of 531,763 in December 2026) and that of another record in a few
  number <- ids$accessionnumber[match(index$recordid, ids$recordid)]
  log_line(sum(!is.na(number) & is.na(index$cited)), "records without a number in the citation,",
           sum(!is.na(number) & !is.na(index$cited) & index$cited != number), "with another number there")
  index$id <- ifelse(is.na(number), index$cited, number)
  if (anyDuplicated(index$id[!is.na(index$id)])) stop("the table has the same id more than once")
  # sorted by id (by bytes, as arrow compares text) and in row groups of
  # 10,000 rows, a reader skips the row groups that hold no id it looks for
  index <- index[order(index$id, method = "radix"), , drop = FALSE]
  # the columns and their types over all parts (a column that is empty in
  # one part has the type it has in the others)
  types <- dplyr::bind_rows(c(lapply(seen, `[[`, "types"), list(again$rows[0, , drop = FALSE])))
  rm(seen)
  today <- format(Sys.Date())
  slice_rows <- as.integer(Sys.getenv("METACHECK_BUILD_ROWS", "50000"))
  tmp <- file.path(dir, "prospero.parquet.tmp")
  sink <- arrow::FileOutputStream$create(tmp)
  writer <- NULL
  for (start in seq(1, nrow(index), by = slice_rows)) {
    want <- index[start:min(nrow(index), start + slice_rows - 1), , drop = FALSE]
    rows <- lapply(setdiff(unique(want$part), 0L), \(k) {
      x <- readRDS(parts[k])$rows
      x[x$recordid %in% want$recordid[want$part == k], , drop = FALSE]
    })
    if (any(want$part == 0L)) rows <- c(rows, list(again$rows[again$rows$recordid %in% want$recordid, , drop = FALSE]))
    rows <- dplyr::bind_rows(c(list(types), rows))
    rows <- as.data.frame(rows[match(want$recordid, rows$recordid), , drop = FALSE])
    rows$id <- want$id
    rows$recordid <- NULL
    rows$url <- paste0("https://www.crd.york.ac.uk/PROSPERO/view/", rows$id)
    rows$snapshot_date <- today
    if (is.null(writer)) {
      schema <- arrow::arrow_table(rows[0, , drop = FALSE])$schema
      writer <- arrow::ParquetFileWriter$create(schema, sink,
        properties = arrow::ParquetWriterProperties$create(names(rows), compression = "zstd"))
    }
    writer$WriteTable(arrow::arrow_table(rows, schema = schema), chunk_size = 10000)
  }
  writer$Close()
  sink$close()
  file.rename(tmp, file.path(dir, "prospero.parquet"))
  log_line(nrow(index), "records written to", file.path(dir, "prospero.parquet"))
  # prospero.rds and prospero.tsv.gz hold the same table; writing them takes
  # the memory of the whole table twice (8 GB in December 2026), and metacheck
  # reads prospero.parquet, so PROSPERO_PARQUET_ONLY leaves them out
  if (!nzchar(Sys.getenv("PROSPERO_PARQUET_ONLY"))) {
    out <- as.data.frame(arrow::read_parquet(file.path(dir, "prospero.parquet")))
    con <- gzfile(file.path(dir, "prospero.tsv.gz"), "w", encoding = "UTF-8")
    utils::write.table(out, con, sep = "\t", quote = TRUE, row.names = FALSE, na = "")
    close(con)
    saveRDS(out, file.path(dir, "prospero.rds"))
    log_line(nrow(out), "records written to", file.path(dir, "prospero.tsv.gz"), "and prospero.rds")
  }
}
