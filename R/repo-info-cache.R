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

# The part zenodo_info(), reshare_info() and mendeley_info() share: from the
# links given to one row per link with the record's information.
#
# `x` is a vector or list of links, or a table with the links in column
# `id_col`. A table keeps its columns; a vector is read as text, once per
# link, without NA (a list too: a list column given to data.frame() makes one
# column per link). A table that already has a column named `id_name` (the
# *_links() functions give one) loses it first: the identifiers are worked
# out again here, and joining them to a table that has that name gave
# <id>.x and <id>.y columns, on which the second join stopped when a record
# was not found.
#
# `url_col` and `id_name` name the link and identifier columns of the result,
# `id_fun` gives the identifier of each link, `fetch(id, pb = pb)` the one-row
# table of one record. `label` and `unit` are the words for the progress
# text. With `cache = TRUE` a record is read from and written to the stored
# listings under `cache_host` (see .repo_info_cache_get(); `need` names
# columns a stored record must have); a failed lookup is not stored.
.repo_info_table <- function(x, id_col, url_col, id_name, id_fun, fetch, label, unit,
                             cache, pb, cache_host, need = NULL) {
  if (is.data.frame(x)) {
    table <- x
    table[[url_col]] <- table[[id_col]]
    table[[id_name]] <- NULL
  } else {
    raw_urls <- unique(as.character(x))
    table <- stats::setNames(data.frame(raw_urls[!is.na(raw_urls)]), url_col)
  }

  ids <- unique(stats::setNames(
    data.frame(table[[url_col]], id_fun(table[[url_col]])),
    c(url_col, id_name)))
  ids <- ids[!is.na(ids[[url_col]]), , drop = FALSE]
  valid_ids <- unique(stats::na.omit(ids[[id_name]]))

  if (length(valid_ids) == 0) {
    pb$tick(0, tokens = list(what = paste("No valid", label, "links")))
    return(dplyr::left_join(table, ids, by = url_col))
  }

  pb$tick(0, tokens = list(what = paste0(
    "Starting ", label, " retrieval for ", length(valid_ids), " ", unit,
    ifelse(length(valid_ids) == 1, "", "s"), "...")))

  id_info <- lapply(valid_ids, function(id) {
    cached <- if (isTRUE(cache)) .repo_info_cache_get(cache_host, id, need = need) else NULL
    if (!is.null(cached)) return(cached)
    res <- fetch(id, pb = pb)
    if (isTRUE(cache) && .repo_info_ok(res)) .repo_info_cache_put(cache_host, id, res)
    res
  })

  data <- table |>
    dplyr::left_join(ids, by = url_col) |>
    dplyr::left_join(dplyr::bind_rows(id_info), by = id_name,
                     suffix = c("", paste0(".", cache_host)))

  pb$tick(0, tokens = list(what = paste0("...", label, " retrieval complete!")))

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
