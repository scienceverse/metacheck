# Reading registrations in other study registries. Each registry metacheck
# reads has a function `<registry>_info()` that hands its own steps to
# .prereg_read(): how a number becomes the key a record is asked for by, how
# records are fetched (one or many per request), and the address of a record.
# .prereg_read() does the rest the same way for all: a number asked for twice
# is read once, a record read before in the session (or, with cache = TRUE,
# stored by an earlier session) is not asked for again, every number gives a
# row in the order given, with `error` when it could not be read, and a table
# of registration_ids() keeps its columns.
#
# prereg_check reads the study's own registrations with the readers in
# .prereg_readers(), by the registry's read_via in
# inst/extdata/prereg_registries.tsv.

.prereg_readers <- function() {
  readers <- c("ctgov", "prospero", "isrctn", "ctis", "euctr", "aea", "pcte", "asr", "drks", "inplasy", "ictrp")
  ns <- environment(.prereg_readers)
  out <- lapply(readers, \(r) {
    info <- paste0(r, "_info")
    report <- paste0(".prereg_", r, "_report")
    if (!exists(info, envir = ns) || !exists(report, envir = ns)) return(NULL)
    list(info = get(info, envir = ns), report = get(report, envir = ns))
  })
  names(out) <- readers
  out[!vapply(out, is.null, logical(1))]
}

# Records read this session, one environment per registry
.prereg_session <- new.env(parent = emptyenv())

# Forget the records read this session (all registries)
.prereg_session_clear <- function() {
  rm(list = ls(.prereg_session), envir = .prereg_session)
  invisible(NULL)
}

.prereg_session_env <- function(registry) {
  env <- .prereg_session[[registry]]
  if (is.null(env)) {
    env <- new.env(parent = emptyenv())
    assign(registry, env, envir = .prereg_session)
  }
  env
}

# The shared steps of the readers.
#
# id        the numbers, or a table of registration_ids() rows (rows of other
#           registries are left out)
# id_col    the column of the table with the numbers
# registry  the registry's key (prereg_registries.tsv)
# name      the registry's name, for the error messages
# key       function: the numbers as given -> the key each is asked for by
#           (NA for a number that is not of this registry)
# fetch     function(keys, given): `given` is a list with the numbers as
#           given for each key. Returns a list named by key, each a one-row
#           data frame of fields or an error message (a key it leaves out
#           was not found), or one error message for all of them
# empty     a one-row data frame with every field NA
# url       function: ids -> the address of each record
# batch     the most keys one call of `fetch` gets
# wait      seconds between calls of `fetch` (the option metacheck.prereg.wait
#           overrides it, for tests)
# cache     store and reuse records between sessions (repo_info cache)
# snapshot_id  function: the numbers given for one key -> the id as it stands
#           in the online snapshot, whose files are named by the start of
#           the id (NA: not looked up there); needed when the key is not the
#           id (PROSPERO's key is the record number, its id CRD42018088609)
.prereg_read <- function(id, id_col, registry, name, key, fetch, empty, url,
                         batch = 1, wait = 0, cache = FALSE, snapshot_id = NULL) {
  table <- NULL
  if (is.data.frame(id)) {
    table <- id
    # the rows of this registry, or of the registries it is read through
    # (read_via: ICTRP reads ANZCTR, ChiCTR and others)
    if ("registry" %in% names(table)) {
      keep <- table$registry %in% registry
      if ("read_via" %in% names(table)) keep <- keep | table$read_via %in% registry
      table <- table[keep, , drop = FALSE]
    }
    id <- table[[id_col]]
  }
  if (!is.character(id) && !is.factor(id) && !(is.atomic(id) && length(id) == 0))
    stop("id must be ", name, " numbers or a table that holds them.", call. = FALSE)
  given <- as.character(id)
  keys <- key(given)
  wait <- getOption("metacheck.prereg.wait", wait)

  session <- .prereg_session_env(registry)
  wanted <- unique(keys[!is.na(keys)])
  records <- list()
  failed <- character(0)
  snapshot <- if (length(wanted)) .prereg_snapshot(registry, key, wanted) else NULL
  for (k in wanted) {
    rec <- session[[k]]
    if (is.null(rec) && isTRUE(cache)) rec <- .repo_info_cache_get(registry, k)
    # a snapshot of the whole registry (see .prereg_snapshot())
    if (is.null(rec) && !is.null(snapshot)) {
      i <- match(k, snapshot$key)
      if (!is.na(i)) rec <- snapshot[i, setdiff(names(snapshot), c("key", "url", "snapshot_date")), drop = FALSE]
    }
    if (!is.null(rec)) records[[k]] <- rec
  }
  ask <- setdiff(wanted, names(records))
  # the online snapshot of the registry (see .prereg_snapshot_online())
  ids <- if (is.null(snapshot_id)) ask else
    vapply(ask, \(k) snapshot_id(unique(given[keys %in% k])), character(1), USE.NAMES = FALSE)
  online <- if (length(ask)) .prereg_snapshot_online(registry, ask, key, names(empty), ids = ids) else list()
  for (k in names(online)) {
    records[[k]] <- online[[k]]
    session[[k]] <- online[[k]]
  }
  ask <- setdiff(ask, names(online))
  batches <- split(ask, ceiling(seq_along(ask) / batch))
  for (b in seq_along(batches)) {
    keys_b <- batches[[b]]
    if (b > 1 && wait > 0) Sys.sleep(wait)
    got <- fetch(keys_b, lapply(keys_b, \(k) unique(given[keys %in% k])))
    if (is.character(got) && is.null(names(got))) {
      failed[keys_b] <- got[1]
      next
    }
    for (k in keys_b) {
      rec <- got[[k]]
      if (is.null(rec)) {
        failed[k] <- paste("not found on", name)
      } else if (is.character(rec)) {
        failed[k] <- rec
      } else {
        records[[k]] <- rec
        session[[k]] <- rec
        if (isTRUE(cache)) .repo_info_cache_put(registry, k, rec)
      }
    }
  }

  # one row per number asked for, in the order given
  rows <- lapply(seq_along(given), \(i) {
    k <- keys[i]
    row <- if (!is.na(k) && !is.null(records[[k]])) records[[k]] else empty
    # a record read gives its id in the usual form; otherwise the number as given
    if (is.null(row$id) || is.na(row$id)) row$id <- given[i]
    row$error <- if (is.na(k)) sprintf("not %s %s number", if (grepl("^([AIO]|E(?!U)|U(?![A-Z]))", name, perl = TRUE)) "an" else "a", name)
                 else if (k %in% names(failed)) failed[[k]]
                 else NA_character_
    row
  })
  info <- if (length(rows)) dplyr::bind_rows(rows) else {
    e <- empty[0, , drop = FALSE]
    e$id <- character(0)
    e$error <- character(0)
    e
  }
  info$url <- ifelse(is.na(keys), NA_character_, url(info$id))
  for (col in c("registered_prospectively", "days_registered_after_start"))
    if (!col %in% names(info)) info[[col]] <- NA
  first <- c("id", "url")
  last <- c("registered_prospectively", "days_registered_after_start", "error")
  info <- as.data.frame(info[, c(first, setdiff(names(info), c(first, last)), last), drop = FALSE])
  rownames(info) <- NULL

  if (is.null(table)) return(info)
  keep <- setdiff(names(table), setdiff(names(info), id_col))
  out <- cbind(table[, keep, drop = FALSE], info[, setdiff(names(info), "id"), drop = FALSE])
  rownames(out) <- NULL
  out
}

# One row of fields from one record, by a registry's rows of the fields
# table: `value(path)` gives the values at a path (a vector), which are
# joined with a new line; `type` converts them
.prereg_fields_row <- function(fields, value) {
  fields <- fields[!is.na(fields$path), , drop = FALSE]
  row <- lapply(seq_len(nrow(fields)), \(i) {
    v <- value(fields$path[i])
    v <- v[!is.na(v) & nzchar(trimws(as.character(v)))]
    switch(fields$type[i],
      integer = if (length(v)) .prereg_first_number(v[[1]]) else NA_integer_,
      logical = if (length(v)) as.logical(v[[1]]) else NA,
      if (length(v)) paste(trimws(v), collapse = "\n") else NA_character_)
  })
  names(row) <- fields$field
  as.data.frame(row, check.names = FALSE)
}

# The sample size as a report shows it: the answer as it was written, for a
# registry whose answer is text ("Control:50;Probiotics:50;", #889), else the
# number (a record stored before the text was kept has only that). A long
# answer is shown from its start, where the number mostly is: scroll_table()
# would cut it around the text of another cell of its row ("public", "nothing")
.prereg_sample_shown <- function(x) {
  number <- as.character(x$sample_size)
  text <- x[["sample_size_text"]] %||% number
  shown <- ifelse(is.na(text), number, text)
  ifelse(nchar(shown) > 300, paste0(substr(shown, 1, 297), "..."), shown)
}

# The first whole number in a text ("1500 (500 per arm)": 1500), with
# thousands separators ("1,200") read as part of it
.prereg_first_number <- function(x) {
  x <- gsub("(?<=[0-9])[,.](?=[0-9]{3}\\b)", "", as.character(x), perl = TRUE)
  m <- regmatches(x, regexpr("[0-9]+", x))
  if (length(m)) suppressWarnings(as.integer(m)) else NA_integer_
}

# Whether a study was registered on or before it started, and how many days
# after it started it was registered (negative: before). Dates are
# "YYYY-MM-DD", or "YYYY-MM" for a month (see .ctgov_prospective()).
.prereg_timing <- function(row, registered = row$date_registered, start = row$date_start) {
  registered <- registered %||% NA_character_
  start <- start %||% NA_character_
  row$registered_prospectively <- .ctgov_prospective(registered, start)
  row$days_registered_after_start <- as.integer(.ctgov_date(registered) - .ctgov_date(start))
  row
}

# What went wrong with a request that failed: httr2's message has several
# lines, and the last one says it ("Could not resolve host: www.isrctn.com")
.prereg_request_error <- function(e) {
  utils::tail(strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1]], 1)
}

# A request to a registry, identified as metacheck; gives the response, or
# an error message
.prereg_get <- function(url, name, accept = "application/json", headers = list(), quick = FALSE) {
  req <- .mc_request(url) |>
    httr2::req_headers(Accept = accept, !!!headers) |>
    httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)")
  # quick: 5 seconds to connect and no repeats, for a first look at an address
  # that has another to fall back on
  req <- if (quick) httr2::req_options(req, connecttimeout = 5L) else .http_req_retry(req)
  resp <- tryCatch(
    req |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(),
    error = .prereg_request_error)
  if (is.character(resp)) return(paste(name, "could not be reached:", resp))
  if (httr2::resp_status(resp) == 404) return(paste("not found on", name))
  if (httr2::resp_status(resp) != 200)
    return(sprintf("%s answered with status %d", name, httr2::resp_status(resp)))
  # nothing, or a web page where none was asked for, is not the registry's
  # answer but a fault, a login page or a notice, which says nothing about the number
  if (!httr2::resp_has_body(resp) ||
      (!accept %in% c("text/html", "*/*") && httr2::resp_content_type(resp) %in% "text/html"))
    return(paste0(name, "'s answer could not be read"))
  resp
}

# The JSON of an answer as a list, NULL when it is none or only a text or a
# number ("Too many requests")
.prereg_json <- function(resp) {
  body <- tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = \(e) NULL)
  if (is.list(body)) body
}

# A text that keeps its history inline, as ISRCTN does ("Current primary
# outcome measure as of 30/04/2024: ... _____ Previous primary outcome
# measure: ..."): the current text and the first (registered) one
.prereg_inline_history <- function(x) {
  if (is.na(x) || !grepl("(?i)(^|\\n)\\s*(Current|Previous|Original)\\b[^:\\n]{0,80}:", x, perl = TRUE))
    return(list(current = x, registered = x, changed = FALSE))
  blocks <- trimws(strsplit(x, "\\n?\\s*_{3,}\\s*\\n?", perl = TRUE)[[1]])
  blocks <- blocks[nzchar(blocks)]
  strip <- function(b) trimws(sub("(?is)^\\s*(Current|Previous|Original)\\b[^:\\n]{0,80}:\\s*", "", b, perl = TRUE))
  list(current = strip(blocks[1]), registered = strip(blocks[length(blocks)]),
       changed = length(blocks) > 1)
}

# The texts at an XPath of a registry's HTML page, without the placeholders
# registries show for an empty item ("No Entry", "/", "n/a")
.prereg_html_value <- function(doc, path) {
  if (is.null(doc)) return(character(0))
  v <- trimws(gsub("\r", "", xml2::xml_text(xml2::xml_find_all(doc, path)), fixed = TRUE))
  v[nzchar(v) & !tolower(v) %in% c("no entry", "/", "n/a", "na", "-", "keine angabe")]
}

# A registry's HTML page, parsed; or an error message
.prereg_get_html <- function(url, name) {
  resp <- .prereg_get(url, name, accept = "text/html")
  if (is.character(resp)) return(resp)
  doc <- tryCatch(xml2::read_html(httr2::resp_body_raw(resp), encoding = "UTF-8"), error = \(e) NULL)
  if (is.null(doc)) return(paste0(name, "'s page could not be read"))
  doc
}

# The rows of `ids` in a Parquet file (the column `column` holds them). The
# range lets arrow skip the row groups that hold none of them, in a file
# sorted by that column; arrow compares text by its bytes, hence the sort by
# bytes (radix)
.prereg_parquet_rows <- function(path, ids, column = "id") {
  ids <- sort(unique(ids), method = "radix")
  lo <- ids[1]
  hi <- ids[length(ids)]
  ds <- arrow::open_dataset(path, format = "parquet")
  col <- as.name(column)
  # !!: the values themselves, since a file may have a column of the same
  # name (ICTRP's table has a column ids)
  as.data.frame(dplyr::collect(dplyr::filter(ds, !!col >= !!lo, !!col <= !!hi, !!col %in% !!ids)))
}

# A snapshot of a whole registry, made by data-raw/<registry>_snapshot.R, in
# <dir>/<registry>/, where <dir> is getOption("metacheck.snapshot.dir").
# Records found in it are not asked for. With <registry>.parquet (and arrow
# installed) only the ids are read, once per session, and then the rows of
# `keys` (all rows when NULL): a whole registry takes gigabytes of memory
# (PROSPERO 3.5 GB in December 2026). Else <registry>.rds is read whole, once
# per session. Gives the rows with the key of each record; NULL when there is
# no snapshot.
.prereg_snapshot <- function(registry, key, keys = NULL) {
  dir <- getOption("metacheck.snapshot.dir")
  if (is.null(dir)) return(NULL)
  env <- .prereg_session_env("snapshots")
  path <- file.path(path.expand(dir), registry, paste0(registry, ".parquet"))
  if (file.exists(path) && requireNamespace("arrow", quietly = TRUE)) {
    if (!identical(env[[paste0(registry, "_path")]], path)) {
      ids <- tryCatch(as.data.frame(arrow::read_parquet(path, col_select = dplyr::any_of("id"))), error = \(e) NULL)
      if ("id" %in% names(ids)) {
        ids$key <- key(ids$id)
        env[[registry]] <- ids[!is.na(ids$key) & !duplicated(ids$key), , drop = FALSE]
        env[[paste0(registry, "_path")]] <- path
      }
    }
    if (identical(env[[paste0(registry, "_path")]], path)) {
      index <- env[[registry]]
      if (!is.null(keys)) index <- index[index$key %in% keys, , drop = FALSE]
      if (!nrow(index)) return(index)
      snap <- tryCatch(.prereg_parquet_rows(path, index$id), error = \(e) NULL)
      if (!is.null(snap)) {
        snap$key <- index$key[match(snap$id, index$id)]
        return(snap[!duplicated(snap$key), , drop = FALSE])
      }
    }
  }
  path <- file.path(path.expand(dir), registry, paste0(registry, ".rds"))
  if (!file.exists(path)) return(NULL)
  if (!identical(env[[paste0(registry, "_path")]], path)) {
    snap <- tryCatch(readRDS(path), error = \(e) NULL)
    if (is.null(snap) || !"id" %in% names(snap)) return(NULL)
    snap$key <- key(snap$id)
    snap <- snap[!is.na(snap$key) & !duplicated(snap$key), , drop = FALSE]
    env[[registry]] <- snap
    env[[paste0(registry, "_path")]] <- path
  }
  env[[registry]]
}

# The online snapshots of whole registries (github.com/scienceverse/snapshots),
# at the addresses of .db_snapshot_bases(): by default the copy at the EOSC,
# then the same files on GitHub; getOption("metacheck.snapshot.url") replaces
# them (a folder on disk with the same layout works too), and FALSE or "" turns
# them off. The manifest is read from the first address that answers, and the
# files from the same address; a file that cannot be read there is read from
# the next address, which is then used for the rest of the session. The
# records of a registry are in Parquet files of about
# 2,000 records named by the start of their number (registries/manifest.json
# says how many characters, and which files there are), so a number is found
# by reading one file of about 1 MB, not the whole registry (or the file of
# changes that holds it, for a record that changed after the registry's files
# were written: see .prereg_snapshot_changes()). The manifest and
# each file are read once per session, and not at all when no number is asked
# for; when the snapshot cannot be reached, or arrow is not installed, nothing
# is found in it and the registry is asked. Gives the records found, named by
# key, with the `columns` the reader gives. The snapshots hold no personal
# contact information, so `contact` (and any other column a file lacks) is
# empty in a record found there. With `file_columns`, only those columns of a
# file are read and kept (the OSF's files have hundreds of columns, one for
# each question of each template). The attribute `unread` names the keys whose
# file could not be read, for a reader with no registry to ask instead (ICTRP).
.prereg_snapshot_url <- "https://raw.githubusercontent.com/scienceverse/snapshots/data"

.prereg_snapshot_online <- function(registry, keys, key, columns, file_columns = NULL, ids = keys) {
  manifest <- .prereg_snapshot_manifest()
  entry <- manifest$registries[[registry]]
  if (is.null(entry$prefix_length) || !length(entry$files)) return(list())
  have <- vapply(entry$files, \(f) f$path %||% NA_character_, character(1))
  # a file is named by the start of the ids it holds (`ids`: the id of each
  # key, when the key is not the id itself)
  rel <- sprintf("registries/%s/%s.parquet", registry,
                 gsub("[^A-Za-z0-9-]", "_", substr(ids, 1, entry$prefix_length)))
  rel[is.na(ids)] <- NA_character_
  # a record that changed after the registry's files were written is in a
  # file of changes (see .prereg_snapshot_changes()); when that file cannot
  # be read, the record in the registry's file is used
  changed <- .prereg_snapshot_changes(entry, key)
  now <- unname(changed[keys])
  out <- list()
  unread <- character(0)
  take <- function(r, ks) {
    tab <- .prereg_snapshot_part(r, key, file_columns)
    if (is.null(tab)) {
      unread <<- c(unread, ks)
      return()
    }
    for (k in ks) {
      i <- match(k, tab$key)
      if (is.na(i)) next
      rec <- tab[i, intersect(columns, names(tab)), drop = FALSE]
      for (col in setdiff(columns, names(rec))) rec[[col]] <- NA
      out[[k]] <<- rec[, columns, drop = FALSE]
    }
  }
  for (r in unique(now[!is.na(now)])) take(r, keys[now %in% r])
  for (r in unique(rel[rel %in% have])) {
    ks <- setdiff(keys[rel %in% r], names(out))
    if (length(ks)) take(r, ks)
  }
  unread <- setdiff(unread, names(out))
  if (length(unread)) attr(out, "unread") <- unread
  out
}

# The files of changes of a registry's online snapshot: a registry that is
# updated between full downloads by adding files (ClinicalTrials.gov) has in
# its manifest entry `changes`, whose index (registries/<registry>/changes/
# index.parquet, read once per session) gives, for each record that changed
# after the registry's files were written, the file that holds it now. Gives
# those files' paths named by the key of the record's id; empty when there
# are none or the index cannot be read.
.prereg_snapshot_changes <- function(entry, key) {
  rel <- entry$changes$index$path
  if (is.null(rel) || identical(entry$changes$records, 0L) || identical(entry$changes$records, 0)) return(character(0))
  tab <- .prereg_snapshot_part(rel, key)
  if (is.null(tab) || !all(c("key", "path") %in% names(tab))) return(character(0))
  stats::setNames(tab$path, tab$key)
}

# The manifest of the online snapshots (a list), read once per session from
# the first address of .db_snapshot_bases() that gives it (a quick look at
# each, so an address that is down costs a few seconds once); NULL when the
# snapshots are turned off, none can be reached, or arrow is not installed
# (then not asked for again in the session). The session keeps the address
# it came from (`base`) and the ones after it (`others`).
.prereg_snapshot_manifest <- function() {
  bases <- .db_snapshot_bases()
  if (!length(bases)) return(NULL)
  if (!requireNamespace("arrow", quietly = TRUE)) return(NULL)
  env <- .prereg_session_env("snapshots_online")
  if (!identical(env$bases, bases)) {
    rm(list = ls(env), envir = env)
    env$bases <- bases
  }
  # FALSE: the manifest could not be read
  if (is.null(env$manifest)) {
    env$manifest <- FALSE
    for (i in seq_along(bases)) {
      got <- .prereg_snapshot_file(bases[i], "registries/manifest.json", quick = TRUE)
      man <- if (is.null(got)) NULL else
        tryCatch(jsonlite::fromJSON(rawToChar(got), simplifyVector = FALSE), error = \(e) NULL)
      if (is.list(man)) {
        env$manifest <- man
        env$base <- bases[i]
        env$others <- bases[-seq_len(i)]
        break
      }
    }
  }
  if (is.list(env$manifest)) env$manifest else NULL
}

# A file of the online snapshots (`rel`) as raw bytes, from the address the
# manifest came from, else from the next address that has it, which is then
# used first for the rest of the session; NULL when none has it
.prereg_snapshot_get <- function(rel) {
  env <- .prereg_session_env("snapshots_online")
  if (is.null(env$base)) return(NULL)
  got <- .prereg_snapshot_file(env$base, rel)
  for (other in env$others) {
    if (!is.null(got)) break
    got <- .prereg_snapshot_file(other, rel)
    if (!is.null(got)) {
      env$others <- c(setdiff(env$others, other), env$base)
      env$base <- other
    }
  }
  got
}

# A file of the online snapshots as a table (`rel`, such as
# "registries/ctgov/NCT0458.parquet"), with the `key` of each row's id (only
# the `file_columns` and id, when given), read once per session; NULL when it
# cannot be read (not asked for again). At most
# getOption("metacheck.snapshot.files", 200) files are kept for the session,
# the ones read last: a run over thousands of papers would otherwise keep
# every file of a registry in memory.
.prereg_snapshot_part <- function(rel, key = identity, file_columns = NULL) {
  env <- .prereg_session_env("snapshots_online")
  if (is.null(env[[rel]])) {
    got <- .prereg_snapshot_get(rel)
    tab <- if (is.null(got)) NULL else tryCatch({
      if (is.null(file_columns)) as.data.frame(arrow::read_parquet(got)) else
        as.data.frame(arrow::read_parquet(got, col_select = dplyr::any_of(c("id", file_columns))))
    }, error = \(e) NULL)
    if (is.null(tab)) {
      env[[rel]] <- FALSE
    } else {
      # (a crosswalk has a key of its own)
      if ("id" %in% names(tab) && !"key" %in% names(tab)) tab$key <- key(tab$id)
      env[[rel]] <- tab
      env$kept_files <- c(setdiff(env$kept_files, rel), rel)
      most <- getOption("metacheck.snapshot.files", 200)
      if (is.numeric(most) && length(env$kept_files) > most) {
        drop <- utils::head(env$kept_files, length(env$kept_files) - most)
        rm(list = drop, envir = env)
        env$kept_files <- setdiff(env$kept_files, drop)
      }
    }
  }
  if (is.data.frame(env[[rel]])) env[[rel]] else NULL
}

# Where the online snapshots' crosswalk puts numbers of `registry` given as
# another registry's secondary id: a data frame of key, registry and id (the
# record's registry and number), from crosswalk/<registry>.parquet; NULL when
# there is none, FALSE when it cannot be read
.prereg_snapshot_crosswalk <- function(registry) {
  manifest <- .prereg_snapshot_manifest()
  rel <- file.path("registries", "crosswalk", paste0(registry, ".parquet"))
  have <- vapply(manifest$crosswalk %||% list(), \(f) f$path %||% NA_character_, character(1))
  if (!rel %in% have) return(NULL)
  tab <- .prereg_snapshot_part(rel)
  if (is.null(tab) || !all(c("key", "registry", "id") %in% names(tab))) return(FALSE)
  tab
}

# A file of the online snapshots at one address (`base`; `rel`, such as
# "registries/manifest.json") as raw bytes, from the web or from a folder;
# NULL when it cannot be read. quick: see .prereg_get().
.prereg_snapshot_file <- function(base, rel, quick = FALSE) {
  if (!grepl("^https?://", base)) {
    path <- file.path(path.expand(base), rel)
    if (!file.exists(path)) return(NULL)
    return(readBin(path, "raw", file.size(path)))
  }
  resp <- .prereg_get(paste0(base, "/", rel), "the snapshot", accept = "*/*", quick = quick)
  if (is.character(resp)) return(NULL)
  httr2::resp_body_raw(resp)
}

# A table of the online snapshots that is not a registry's records, by its
# name in the manifest's `tables` (such as "osf_templates"), read once per
# session; NULL when the snapshots are off or the table cannot be read
.prereg_snapshot_table <- function(name) {
  manifest <- .prereg_snapshot_manifest()
  rel <- manifest$tables[[name]]$path
  if (is.null(rel)) return(NULL)
  env <- .prereg_session_env("snapshots_online")
  slot <- paste0("table:", name)
  if (is.null(env[[slot]])) {
    got <- .prereg_snapshot_get(rel)
    tab <- if (is.null(got)) NULL else
      tryCatch(as.data.frame(arrow::read_parquet(got)), error = \(e) NULL)
    env[[slot]] <- if (is.null(tab)) FALSE else tab
  }
  if (is.data.frame(env[[slot]])) env[[slot]] else NULL
}
