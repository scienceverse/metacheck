# On-disk cache for repository LISTING/metadata results (repo_check's own API
# calls: dryad_info(), zenodo_info() -- "what files does this repository
# have," not the file BYTES themselves, which download_repo_files() already
# caches separately, see repo-download.R).
#
# Unlike a file download, a listing has no natural on-disk footprint to check
# for reuse, so every repo_check() call re-queries every repository's host API
# from scratch -- even for a repository whose files are already fully
# downloaded and cached. For a host with a strict quota (Dryad: confirmed live
# 2026-09-08 against the Cooper corpus rerun, a ~100-request limit before a
# 429; the real corpus workload -- listing each repository once -- needed
# nowhere near that many requests, but RESTARTING an interrupted run re-issues
# every listing call again from scratch, and did so 11 times in one morning
# for a single 50-paper batch alone (20+ Dryad repositories x 2 requests each
# x 11 restarts = 440+ requests from re-listing, against a workload that
# genuinely needed a handful) -- this repeated re-querying, not the actual
# download volume, was what was exhausting the quota. Caching the LISTING
# result makes a restart free for anything already listed once.
#
# Off by default (a repo_check() caller that does not pass cache = TRUE is
# unaffected) -- opt in explicitly, same shape as download caching's own
# cache = TRUE/FALSE parameter.

#' Clear the on-disk repository-listing cache
#'
#' Deletes all cached repository listings. Safe at any time -- a cleared entry
#' is simply re-fetched from the host's API the next time it is needed.
#'
#' With `cache = TRUE`, `repo_check` (and `code_check` and `data_check`, which
#' pass it on), and the `*_info()` functions such as [dryad_info()] and
#' [zenodo_info()], store each repository's listing result (dataset metadata +
#' file list) on disk and reuse it on a later call for the same repository,
#' instead of re-querying the host's API. This is a SEPARATE cache from the
#' downloaded-file-bytes cache (see [repo_cache_dir()]) -- listing a repository
#' and downloading its files are different costs, and a restart that has
#' nothing new to download would otherwise still re-pay the full listing cost
#' every time. A cached listing is not refreshed automatically; a published
#' dataset's own metadata/file list rarely changes once public, but if a
#' paper's repository has genuinely been updated, clear the cache with this
#' function.
#'
#' @returns the number of cache entries removed, invisibly
#' @export
#' @examples
#' repo_info_cache_clear()
repo_info_cache_clear <- function() {
  .cache_rds_clear(.repo_info_cache_dir())
}

# Root directory for cached repository listings. Defaults to
# ".metacheck_repo_info_cache" in the working directory (see
# .metacheck_cache_subdir); `metacheck.repo_info_cache.dir` overrides just
# this cache, `metacheck.cache.dir` relocates all caches together.
.repo_info_cache_dir <- function() {
  .metacheck_cache_subdir(".metacheck_repo_info_cache",
                          override = getOption("metacheck.repo_info_cache.dir"))
}

# Stable, filesystem-safe cache key for one host + identifier pair (a DOI, a
# record ID, ...).
.repo_info_cache_key <- function(host, id) {
  key <- paste0(host, "_", as.character(id %||% "unknown"))
  key <- gsub("[^A-Za-z0-9._-]+", "_", key)
  key <- gsub("^_+|_+$", "", key)
  if (!nzchar(key)) key <- paste0(host, "_unknown")
  key
}

# Path of the cache file for one host + identifier pair.
.repo_info_cache_path <- function(host, id) {
  file.path(.repo_info_cache_dir(), paste0(.repo_info_cache_key(host, id), ".rds"))
}

# Read a cached listing, or NULL on a miss / unreadable file. `need` names
# columns a stored table must have: one stored before a column was added to
# the host's record (e.g. `related`, #634) is not reused, so the host is
# asked again and the new answer is stored.
.repo_info_cache_get <- function(host, id, need = NULL) {
  value <- .cache_rds_get(.repo_info_cache_path(host, id))
  if (length(need) && is.data.frame(value) && !all(need %in% names(value))) return(NULL)
  value
}

# Write a listing result for one host + identifier pair, through a temporary
# file, so an interrupted write leaves no partial entry (.cache_rds_put()).
# Failures are swallowed (a caching miss is never worse than the uncached
# behaviour).
.repo_info_cache_put <- function(host, id, value) {
  .cache_rds_put(.repo_info_cache_path(host, id), value)
}

# Every *_info() worker here (.dryad_info(), .zenodo_info(), etc.) reports a
# failed lookup (host down, 404, unparseable response) via its own `error`
# column rather than raising a condition -- caching that result verbatim
# would turn a TRANSIENT failure into a PERMANENT one, since a later restart
# would keep replaying the same cached failure forever instead of trying
# again. Only a result with no (or all-NA) `error` column is worth caching.
.repo_info_ok <- function(value) {
  if (is.null(value) || !is.data.frame(value)) return(FALSE)
  if ("error" %in% names(value) && !all(is.na(value$error))) return(FALSE)
  # A listing without a title, a DOI and any file is not kept either: a
  # platform's answer without the record's fields was saved as an empty
  # repository, and every later run read it so (#711). Such an answer is asked
  # again next time; a real record has at least one of them.
  if (nrow(value) == 1 && all(c("title", "doi", "files") %in% names(value))) {
    no_text <- function(x) is.null(x) || !length(x) || all(is.na(x) | !nzchar(as.character(x)))
    files <- value$files[[1]]
    no_files <- is.null(files) || (is.data.frame(files) && !nrow(files)) || (!is.data.frame(files) && !length(files))
    if (no_text(value$title) && no_text(value$doi) && no_files) return(FALSE)
  }
  TRUE
}

# Why a record was not read, for the column `error` of the *_info() functions,
# from the answer of its host (`resp`, NULL when none came). "unfound" only
# when the host said that it has no such record, with one of the statuses in
# `gone`. A host that is down, that refuses the request or whose limit is
# reached says nothing about the record: every such deposit was reported as
# "unfound", as if its link were wrong (#541).
.unread_reason <- function(resp, host, gone = c(404L, 410L)) {
  status <- if (inherits(resp, "httr2_response")) httr2::resp_status(resp) else NA_integer_
  if (status %in% gone) return("unfound")
  if (is.na(status)) return(paste(host, "did not answer"))
  # an answer that is not the record, such as a web page
  if (status < 400L) return("parse_error")
  if (status == 429L) return(sprintf("the rate limit of %s was reached (HTTP 429)", host))
  sprintf(if (status == 408L || status >= 500L) "%s did not answer (HTTP %d)" else
    "%s refused the request (HTTP %d)", host, status)
}

# What a request gives in place of a record that was not read: an empty list
# with the reason in the attribute `unread`
.unread <- function(resp, host) structure(list(), unread = .unread_reason(resp, host))

# The end of the warning about such a record: `unfound` when its host does not
# have it, else the reason
.unread_text <- function(reason, unfound = " could not be found") {
  if (identical(reason, "unfound")) unfound else paste0(" could not be read: ", reason)
}

# The records of an *_info() function with the column `error` that every
# such function returns: NA for a record that was read. The single-record
# functions add `error` only after a failure, so a call in which nothing
# failed had no such column, and callers had to test for its presence.
.info_error_col <- function(info) {
  if (is.data.frame(info) && !"error" %in% names(info)) {
    info$error <- rep(NA_character_, nrow(info))
  }
  info
}

# The records of an *_info() function with every column a record that was
# read has. `cols` names those columns and the kind of each ("character",
# "numeric", "integer", "logical" or "list"). The single-record functions
# return only the identifier and `error` for a record they could not read, so
# a call in which no record was read gave a table without title, doi, files
# and so on, and callers had to test for each column (.zenodo_unread() made
# the full row for Zenodo only). A column that is missing is added with NA,
# or with an empty entry (NULL) for a list column, which is what binding an
# unread record to a read one already gave; `error` is then the last column.
# Only a table in which no record was read is changed: with a read record in
# it the columns are there already, and a record stored before a column
# existed is not given an empty one (repo_check reads the first column it
# finds of several, and an empty `orcids` would hide the ORCID iDs that such
# a record has in `authors`).
.info_same_columns <- function(info, cols) {
  if (is.null(cols) || !is.data.frame(info) || !nrow(info)) return(info)
  if (!"error" %in% names(info) || anyNA(info$error)) return(info)
  if (all(names(cols) %in% names(info))) return(info)
  info <- .info_add_columns(info, cols)
  info[c(setdiff(names(info), "error"), "error")]
}

# `info` with the columns of `cols` that it does not have, empty
.info_add_columns <- function(info, cols) {
  for (col in setdiff(names(cols), names(info))) {
    info[[col]] <- if (cols[[col]] == "list") vector("list", nrow(info)) else
      as.vector(rep(NA, nrow(info)), mode = cols[[col]])
  }
  info
}

# The records of rbox_info(), aspredicted_info() and fsd_info() with the
# title in the column `title`, as in the other *_info() functions, and also
# in the column it had before (`old`: "RB_title", "AP_title", "FSD_title"),
# which is kept for now so that code written for it keeps working. A record
# stored before `title` existed has the old column only, so `title` is filled
# from it; records without either column (failed lookups) get neither.
.info_title_col <- function(info, old) {
  if (!is.data.frame(info) || !any(c("title", old) %in% names(info))) return(info)
  if (!"title" %in% names(info)) info$title <- info[[old]]
  if (!old %in% names(info)) info[[old]] <- info$title
  fill <- is.na(info$title) & !is.na(info[[old]])
  info$title[fill] <- info[[old]][fill]
  info
}

# The two halves of .repo_info_table() for links that are their own
# identifier, which aspredicted_info(), ckan_info(), cran_info() and
# icpsr_info() use directly, with a loop of their own between them.
#
# What these functions are given: a
# vector of links, or a table with the links in column `id_col`. Returns the
# table to join the records to (for a vector: one column called `name`, with
# each link once and no NA), the name of its column of links, and the links
# to look up (`valid`).
.info_links_input <- function(x, id_col, name) {
  if (is.data.frame(x)) {
    table <- x
    id_col_name <- colnames(table[id_col])
    raw_urls <- table[[id_col]]
  } else {
    id_col_name <- name
    raw_urls <- unique(x) |> stats::na.omit()
    table <- stats::setNames(data.frame(raw_urls), name)
  }
  list(table = table, id_col_name = id_col_name,
       valid = unique(raw_urls[!is.na(raw_urls)]))
}

# .info_links_input() for ckan_info(), cran_info() and icpsr_info(), which
# look up no empty link: a vector is read as text and loses its empty links,
# as it did when these functions returned one row per link; a table keeps
# every row, and the rows without a link get no record.
.info_links_input_text <- function(x, id_col, name) {
  if (!is.data.frame(x)) {
    x <- unique(stats::na.omit(as.character(x)))
    x <- x[nzchar(x)]
  }
  input <- .info_links_input(x, id_col, name)
  input$valid <- unique(as.character(input$valid))
  input$valid <- input$valid[nzchar(input$valid)]
  input
}

# The table of .info_links_input() with the records `info` joined to it by
# the link; a column both have gets `suffix` in the records.
.info_links_join <- function(input, info, name, suffix) {
  dplyr::left_join(input$table, info,
                   by = stats::setNames(name, input$id_col_name),
                   suffix = c("", suffix))
}

# The part the *_info() functions share: from the links given to one row per
# link with the record's information.
#
# `x` is a vector or list of links, or a table with the links in column
# `id_col`. A table keeps its columns. A vector is used once per link,
# without NA; with `as_text` it is read as text first (a list too: a list
# column given to data.frame() makes one column per link).
#
# With `id_name` the links are turned into identifiers: `id_fun` gives the
# identifier of each link (a vector, or for several names in `id_name` a data
# frame with a column for each), the result gets the link in the column
# `url_col` and the identifiers in `id_name`, and the records are joined by
# the identifiers. A table that already has a column named in `id_name` (the
# *_links() functions give one) loses it first: the identifiers are worked
# out again here, and joining them to a table that has that name gave
# <id>.x and <id>.y columns, on which the second join stopped when a record
# was not found. Without `id_name` the link itself is the identifier: the
# table is left as it is, and the records are joined by `url_col` to its
# column of links.
#
# `fetch(<identifiers>, pb = pb)` gives the one-row table of one record.
# `label` and `unit` are the words for the progress text. With `cache = TRUE`
# a record is read from and written to the stored listings under
# `cache_host` (see .repo_info_cache_get(); `need` names columns a stored
# record must have); a failed lookup is not stored.
#
# What differs between platforms is given as a function, each optional:
# * `ids_step(ids)` returns the table of links and identifiers after a step
#   of its own between working out the identifiers and reading the records
#   (Figshare lists the articles of a project, Dryad follows a sharing link);
# * `check(valid)` is called with the identifiers that will be read, before
#   the first is read (it stops when none of their hosts answers);
# * `key(<identifiers>)` gives the name a record is stored under (default:
#   the identifier), NA for a record that is not stored; a stored record of
#   a link that is its own identifier gets that link in `url_col`;
# * `stored_ok(record)` says whether a stored record may be used, and
#   `store_ok(record)` whether a record that was read may be stored;
# * `after(info)` is applied to the records before they are joined;
# * `finish(data)` is applied to the result, also when no link was valid.
# `suffix` is added to a record's column that the given table has too.
# `cols` are the columns of a read record and the kind of each: when no
# record was read, the records get them, empty (see .info_same_columns()).
.repo_info_table <- function(x, id_col, url_col, fetch, label, unit, cache, pb, cache_host,
                             id_name = NULL, id_fun = NULL, need = NULL, as_text = TRUE,
                             ids_step = NULL, check = NULL, key = NULL,
                             stored_ok = NULL, store_ok = NULL, after = NULL,
                             finish = NULL, suffix = paste0(".", cache_host),
                             cols = NULL) {
  say <- function(...) pb$tick(0, tokens = list(what = paste0(...)))
  done <- function(data) if (is.null(finish)) data else finish(data)
  by_link <- is.null(id_name)

  if (by_link) {
    input <- .info_links_input(x, id_col, url_col)
    valid <- input$valid
    # the identifier(s) of each record, as the arguments of fetch() and key()
    valid_ids <- lapply(valid, list)
  } else {
    if (is.data.frame(x)) {
      table <- x
      table[[url_col]] <- table[[id_col]]
      for (name in id_name) table[[name]] <- NULL
    } else if (as_text) {
      raw_urls <- unique(as.character(x))
      table <- stats::setNames(data.frame(raw_urls[!is.na(raw_urls)]), url_col)
    } else {
      raw_urls <- unique(x) |> stats::na.omit()
      table <- do.call(data.frame, stats::setNames(list(raw_urls), url_col))
    }

    id_values <- id_fun(table[[url_col]])
    id_values <- stats::setNames(if (is.data.frame(id_values)) as.list(id_values) else list(id_values), id_name)
    ids <- unique(do.call(data.frame, c(stats::setNames(list(table[[url_col]]), url_col), id_values)))
    ids <- ids[!is.na(ids[[url_col]]), , drop = FALSE]
    if (!is.null(ids_step)) ids <- ids_step(ids)
    # one lookup per record, not per link: two links may name one record
    valid <- unique(ids[stats::complete.cases(ids[id_name]), id_name, drop = FALSE])
    valid_ids <- lapply(seq_len(nrow(valid)), \(i) unname(as.list(valid[i, , drop = FALSE])))
  }

  if (length(valid_ids) == 0) {
    say("No valid ", label, " links")
    return(done(if (by_link) input$table else dplyr::left_join(table, ids, by = url_col)))
  }
  if (!is.null(check)) check(valid)

  say("Starting ", label, " retrieval for ", length(valid_ids), " ", unit,
      ifelse(length(valid_ids) == 1, "", "s"), "...")

  id_info <- lapply(valid_ids, function(id) {
    ckey <- if (is.null(key)) id[[1]] else do.call(key, id)
    stored <- isTRUE(cache) && !is.na(ckey)
    cached <- if (stored) .repo_info_cache_get(cache_host, ckey, need = need) else NULL
    if (!is.null(cached) && !is.null(stored_ok) && !stored_ok(cached)) cached <- NULL
    if (!is.null(cached)) {
      if (by_link && !is.null(key)) cached[[url_col]] <- id[[1]]
      return(cached)
    }
    res <- do.call(fetch, c(id, list(pb = pb)))
    if (stored && .repo_info_ok(res) && (is.null(store_ok) || store_ok(res)))
      .repo_info_cache_put(cache_host, ckey, res)
    res
  })

  info <- dplyr::bind_rows(id_info)
  if (!is.null(after)) info <- after(info)
  info <- .info_same_columns(info, cols)
  data <- if (by_link) .info_links_join(input, info, url_col, suffix) else
    table |>
      dplyr::left_join(ids, by = url_col) |>
      dplyr::left_join(info, by = id_name, suffix = c("", suffix))
  data <- done(data)

  say("...", label, " retrieval complete!")

  data
}

# github_tree_files() and gitlab_tree_files() report a failed listing
# (invalid/inaccessible repo, or a host error) as a list with gated = TRUE,
# rather than a data.frame `error` column -- same transient-failure concern
# as .repo_info_ok() above, just a different result shape. Only a
# successfully-listed repository (gated = FALSE) is worth caching.
.repo_info_list_ok <- function(value) {
  is.list(value) && !isTRUE(value$gated)
}
