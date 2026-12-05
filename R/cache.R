# Shared cache-location logic for metacheck's lasting on-disk caches:
#   * the downloaded-repository-file cache (see repo-download.R)
#   * the repository-listing and zip-listing caches (repo-info-cache.R,
#     zip-peek-cache.R)
#   * the LLM-response cache (see llm-cache.R)
#
# None of them lasts beyond the session unless the user asks for it (cache =
# TRUE in a module, or llm_cache(TRUE)): CRAN does not allow a package to keep
# files outside the session's temporary folder by default. A lasting cache
# the user asks for goes in a folder in the CURRENT WORKING DIRECTORY, so a project's
# cache lives with the project — easy to find, easy to inspect, easy to delete,
# and gone when the project folder is. This is a deliberate choice over a hidden
# per-user OS cache: metacheck caches are per-analysis, not shared across
# projects, and a visible in-project folder is far more transparent (a hidden
# cache is exactly what can be silently lost).
#
# The location is overridable. `options(metacheck.cache.dir = "/some/path")`
# relocates BOTH caches under that root; each cache also keeps its own override
# (metacheck.repo_cache.dir option / METACHECK_LLM_CACHE_DIR env var) for finer
# control and backward compatibility.

# Default cache root: the working directory. One shared parent so both caches
# sit together and a single override moves them as a unit.
.metacheck_cache_root <- function() {
  getOption("metacheck.cache.dir", getwd())
}

# Resolve one named cache directory. `subdir` is the folder name under the
# root (e.g. ".metacheck_repo_cache"). `override` is an already-resolved path
# from a cache-specific option/env var, or NULL/"" to use the shared root. The
# folder is NOT created here: looking up a location (metacheck_cache_info(),
# the *_cache_clear() functions) must not leave empty folders in the working
# directory; the functions that write a cache entry create it. The cache
# folders are named ".metacheck_*"; a user who wants them out of git can add
# ".metacheck_*" to their own .gitignore (metacheck does not write into the
# project itself — see metacheck_cache_info()).
.metacheck_cache_subdir <- function(subdir, override = NULL) {
  dir <- if (!is.null(override) && nzchar(override)) override
         else file.path(.metacheck_cache_root(), subdir)
  normalizePath(dir, winslash = "/", mustWork = FALSE)
}

# A cache of one .rds file per entry in a folder: the read, write and clear
# steps that the zip-listing cache, the repository-listing cache and the
# LLM-response cache share (each had its own copy).
#
# Read the entry stored at `path`, or NULL on a miss / unreadable file.
.cache_rds_get <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

# Write `value` as the entry at `path`. The entry is written to a temporary
# file and renamed into place, so an interrupted write leaves no partial
# entry (only the zip-listing cache did this; the other two could leave a
# broken entry). Write failures are swallowed (a caching miss is never worse
# than the uncached behaviour).
.cache_rds_put <- function(path, value) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- sub("\\.rds$", paste0(".tmp", Sys.getpid(), ".rds"), path)
  tryCatch({
    saveRDS(value, tmp)
    if (!file.rename(tmp, path)) unlink(tmp)
  }, error = function(e) unlink(tmp))
  invisible(value)
}

# Remove every entry in the cache folder `dir`. Returns the number removed,
# invisibly.
.cache_rds_clear <- function(dir) {
  files <- list.files(dir, pattern = "\\.rds$", full.names = TRUE)
  if (length(files)) unlink(files)
  invisible(length(files))
}

# Total size (bytes) of a cache dir's contents.
.metacheck_dir_size <- function(dir) {
  if (!dir.exists(dir)) return(0)
  files <- list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE,
                      no.. = TRUE)
  if (length(files) == 0) return(0)
  sum(file.size(files), na.rm = TRUE)
}

#' Show where metacheck's caches live and how big they are
#'
#' Prints the location and size of all four on-disk caches — the downloaded
#' repository-FILE cache, the repository-LISTING cache (dataset/record
#' metadata, off by default -- see [repo_info_cache_clear()]), the LLM-response
#' cache, and the METADATA cache (a description of each repository's files,
#' see [metadata_cache_dir()]) — so they are never hidden. Files are kept
#' between sessions only when
#' you ask for it (`cache = TRUE` in a module, or `llm_cache(TRUE)`); each
#' lasting cache then sits in a folder in the current working directory
#' (`.metacheck_repo_cache`, `.metacheck_repo_info_cache`,
#' `.metacheck_llm_cache` and `.metacheck_metadata`); relocate all four with
#' `options(metacheck.cache.dir = "/some/path")`. While [llm_cache()] is
#' `FALSE`, the LLM row shows this session's temporary folder.
#'
#' @returns a data.frame (`cache`, `path`, `size_mb`), invisibly.
#' @seealso [repo_cache_dir()], [repo_cache_clear()], [repo_info_cache_clear()],
#'   [llm_cache_clear()]
#' @export
#' @examples
#' metacheck_cache_info()
metacheck_cache_info <- function() {
  repo_dir <- .repo_cache_dir()
  info_dir <- .repo_info_cache_dir()
  llm_dir  <- .llm_cache_dir()
  meta_dir <- .metadata_cache_dir()
  info <- data.frame(
    cache   = c("repo_files", "repo_info", "llm", "metadata"),
    path    = c(repo_dir, info_dir, llm_dir, meta_dir),
    size_mb = round(c(.metacheck_dir_size(repo_dir),
                      .metacheck_dir_size(info_dir),
                      .metacheck_dir_size(llm_dir),
                      .metacheck_dir_size(meta_dir)) / 1024^2, 1),
    stringsAsFactors = FALSE)
  message("metacheck caches:")
  for (i in seq_len(nrow(info)))
    message(sprintf("  %-11s %s  (%s MB)", info$cache[i], info$path[i],
                    format(info$size_mb[i], big.mark = ",")))
  # If the caches sit inside a git repo, remind the user to ignore them — a
  # repository-file cache can reach many GB and should not be committed.
  in_wd <- is.null(getOption("metacheck.cache.dir")) ||
    identical(normalizePath(getOption("metacheck.cache.dir"), mustWork = FALSE),
              normalizePath(getwd(), mustWork = FALSE))
  if (in_wd && dir.exists(".git"))
    message("  tip: add '.metacheck_*' to your .gitignore so these are not committed.")
  invisible(info)
}
