# The metadata cache: for each repository a module has read, a folder in
# ".metacheck_metadata" (next to the other caches, see cache.R) that holds
# ro-crate-metadata.json, the description of the repository's files and of the
# variables in its data tables (see repo-file-metadata.R). The description is
# kept apart from the downloaded files (repo-download.R): the modules list
# every file in a repository's folder there, so a file of metacheck's own in
# it would be taken for a file of the repository.
#
# The description is written from what the modules have just found, so it
# costs no second reading of the data: module_run() calls
# .metadata_after_module() when repo_check, data_check or codebook_check has
# finished. repo_check gives the list of files, data_check the columns of the
# data tables, codebook_check their labels; each adds its part to the same
# file, so the file holds what has been run so far.
#
# It is written when the module ran with cache = TRUE, as the other lasting
# caches are. options(metacheck.metadata = TRUE) writes it also without a
# cache, options(metacheck.metadata = FALSE) never. A folder checked from the
# computer itself (local_path) gets no entry: repo_file_metadata() describes
# one where the user wants it.

# The modules whose results go into the description.
.metadata_modules <- c("repo_check", "data_check", "codebook_check")

# The repositories described in this session, by the name of their folder,
# and whether their files are in the lasting cache. codebook_check has no
# `cache` argument and its table does not name a repository, so it adds its
# labels to the descriptions repo_check and data_check wrote in this session.
.metadata_session <- new.env(parent = emptyenv())

.metadata_cache_dir <- function() {
  .metacheck_cache_subdir(".metacheck_metadata",
                          override = getOption("metacheck.metadata.dir"))
}

#' Location of the metadata cache
#'
#' When `repo_check`, `data_check` or `codebook_check` run with `cache = TRUE`,
#' metacheck keeps a description of each repository's files: a folder per
#' repository with `ro-crate-metadata.json` (see [repo_file_metadata()] for
#' what it holds). This returns the folder those are in.
#'
#' The location defaults to the folder `.metacheck_metadata` in the working
#' directory, next to the other caches (see [metacheck_cache_info()]). Change
#' it with `options(metacheck.metadata.dir = "/some/path")`, or move every
#' cache with `options(metacheck.cache.dir = "/some/path")`. Set
#' `options(metacheck.metadata = FALSE)` to write no descriptions, or `TRUE`
#' to write them also when a module runs without a cache.
#'
#' @returns the path of the metadata cache (character)
#' @seealso [repo_file_metadata()], [repo_cache_dir()], [metacheck_cache_info()]
#' @export
#' @examples
#' metadata_cache_dir()
metadata_cache_dir <- function() {
  .metadata_cache_dir()
}

# The folder of one repository in the metadata cache: the same name as its
# folder in the cache of downloaded files.
.metadata_repo_dir <- function(repo_url) {
  file.path(.metadata_cache_dir(), basename(.repo_cache_subdir(repo_url, cache = TRUE)))
}

# Called by module_run() with the name of the module that ran, its result and
# the arguments it was given. Writes or adds to the descriptions of the
# repositories in the result. An error in here is caught: a description that
# cannot be written must not stop a check.
.metadata_after_module <- function(module, results, args = list()) {
  if (!(module %in% .metadata_modules)) return(invisible(NULL))
  option <- getOption("metacheck.metadata")
  if (isFALSE(option)) return(invisible(NULL))
  cache <- isTRUE(args$cache)
  # codebook_check adds to what this session described, under the same rule
  if (module != "codebook_check" && !(if (is.null(option)) cache else isTRUE(option)))
    return(invisible(NULL))
  tryCatch(.metadata_update(module, results, cache), error = function(e) NULL)
  invisible(NULL)
}

# The parts of one repository's description, as kept beside the file
# (parts.rds): `url`, `files` (repo_check), `licence`, `columns` and
# `structure` (data_check), `labels` (codebook_check), and `hashes` (the
# SHA-256 hash of each downloaded file, with the size and time it was made
# for, so a file is hashed once).
.metadata_parts_read <- function(dir) {
  f <- file.path(dir, "parts.rds")
  if (file.exists(f)) tryCatch(readRDS(f), error = function(e) list()) else list()
}

# Put the result of `module` into the parts of each repository it names and
# write their descriptions again.
.metadata_update <- function(module, results, cache) {
  by_repo <- function(tbl) {
    if (!is.data.frame(tbl) || !nrow(tbl) || !("repo_url" %in% names(tbl))) return(list())
    tbl <- tbl[.FAIR_repo_is_web(tbl$repo_url), , drop = FALSE]
    split(tbl, tbl$repo_url)
  }
  if (module == "codebook_check") {
    labels <- results$table
    if (!is.data.frame(labels) || !nrow(labels)) return(invisible(NULL))
    for (dir in ls(.metadata_session)) {
      parts <- .metadata_parts_read(dir)
      if (!is.data.frame(parts$columns)) next
      mine <- labels[labels$source_file %in% parts$columns$source_file, , drop = FALSE]
      if (!nrow(mine)) next
      parts$labels <- mine
      .metadata_write_entry(dir, parts, cache = get(dir, envir = .metadata_session))
    }
    return(invisible(NULL))
  }

  tables <- if (module == "repo_check") list(files = by_repo(results$table))
            else list(columns = by_repo(results$table), structure = by_repo(results$structure))
  for (url in unique(unlist(lapply(tables, names)))) {
    dir <- .metadata_repo_dir(url)
    parts <- .metadata_parts_read(dir)
    parts$url <- url
    for (part in names(tables)) if (!is.null(tables[[part]][[url]])) parts[[part]] <- tables[[part]][[url]]
    if (module == "repo_check" && is.data.frame(results$repo_metadata)) {
      licence <- results$repo_metadata$license[results$repo_metadata$repo_url %in% url]
      parts$licence <- licence[!is.na(licence) & nzchar(licence)]
    }
    .metadata_write_entry(dir, parts, cache)
    assign(dir, cache, envir = .metadata_session)
  }
  invisible(NULL)
}

# Write the description of one repository from its parts, into `dir`, and
# keep the parts beside it. The list of files is repo_check's; when only
# data_check has run, the list it worked from. A file that is in the cache of
# downloaded files gets its SHA-256 hash and is marked as stored; any other
# file is marked as not stored.
.metadata_write_entry <- function(dir, parts, cache) {
  listed <- if (is.data.frame(parts$files)) parts$files else parts$structure
  if (!is.data.frame(listed) || !nrow(listed)) return(invisible(NULL))
  listed <- listed[!is.na(listed$file_path) & !duplicated(listed$file_path), , drop = FALSE]
  col <- function(name, missing) if (name %in% names(listed)) listed[[name]] else rep(missing, nrow(listed))
  local <- .repo_cache_path(parts$url, listed$file_path, cache = cache,
                            storage = col("provider", NA_character_))
  stored <- file.exists(local)

  # hash a downloaded file once: again only when its size or time changed
  now <- data.frame(path = listed$file_path, size = file.size(local),
                    time = as.numeric(file.mtime(local)), stringsAsFactors = FALSE)
  old <- parts$hashes
  same <- rep(FALSE, nrow(now))
  now$sha256 <- NA_character_
  if (is.data.frame(old) && nrow(old)) {
    at <- match(now$path, old$path)
    same <- stored & (old$size[at] == now$size) %in% TRUE & (old$time[at] == now$time) %in% TRUE
    now$sha256[same] <- old$sha256[at[same]]
  }
  todo <- stored & !same
  now$sha256[todo] <- vapply(local[todo], .sha256_file, character(1), USE.NAMES = FALSE)
  parts$hashes <- now[stored, , drop = FALSE]

  size <- suppressWarnings(as.numeric(col("file_size", NA_real_)))
  files <- data.frame(path = listed$file_path, size = ifelse(stored, now$size, size),
                      sha256 = now$sha256, type = col("data_type", NA_character_),
                      url = col("file_url", NA_character_), repo = parts$url %||% NA_character_, stored = stored,
                      reason = NA_character_, stringsAsFactors = FALSE)
  described <- .repo_metadata_tables(parts$columns, parts$structure, parts$labels)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  .repo_metadata_write(dir, basename(dir), parts$url, files, described$variables,
                       described$rows, parts$licence %||% character(0))
  saveRDS(parts, file.path(dir, "parts.rds"))
  invisible(NULL)
}
