# Selective, cached download of repository files for the modules that read file
# contents (data_check, code_check). repo_check lists files without fetching
# them (file_location = NA for OSF/GitHub/Zenodo); these helpers fetch only the
# files a module needs, into a shared persistent cache, so downloads are reused
# across modules and R sessions.

# Root cache directory for downloaded repository files. Defaults to
# ".metacheck_repo_cache" in the working directory (see .metacheck_cache_subdir);
# the `metacheck.repo_cache.dir` option overrides just this cache, and
# `metacheck.cache.dir` relocates both caches together.
.repo_cache_dir <- function() {
  .metacheck_cache_subdir(".metacheck_repo_cache",
                          override = getOption("metacheck.repo_cache.dir"))
}

# Stable per-repo cache subdirectory. Keyed by a filesystem-safe encoding of the
# repo URL so different repos never collide and the same repo always resolves to
# the same folder (enabling cross-session reuse). With `cache = FALSE` the
# folder is in the session's temporary cache (.repo_session_dir()) instead,
# which R removes when the session ends: CRAN does not allow keeping files
# outside the temporary folder unless the user asks for it.
.repo_cache_subdir <- function(repo_url, cache = TRUE) {
  key <- as.character(repo_url %||% "unknown")
  key <- gsub("^https?://", "", key)          # scheme is noise
  key <- gsub("[^A-Za-z0-9._-]+", "_", key)   # filesystem-safe
  key <- gsub("^_+|_+$", "", key)
  if (!nzchar(key)) key <- "unknown"
  root <- if (isTRUE(cache)) .repo_cache_dir() else .repo_session_dir()
  file.path(root, key)
}

# Repo-relative cache location (per-repo key + repo-relative path), shared by the
# persistent and the session cache so both use an identical on-disk layout.
# `storage` is an OSF file's storage (`provider`): a storage other than OSF
# Storage, such as a GitHub repository linked to the project, gets a folder
# of its own ("_storage_github"), as its paths can be the same as OSF
# Storage's under the same repository address. osf.io/haz6u holds 458 files
# under the same paths in both, not always the same file (Data/CogBIAS_DPT.csv
# of 7,273,516 and 7,408,565 bytes); with one place for both, one copy
# replaced the other, and the GitHub rows were fetched one by one although
# the OSF zip had filled their place (#679). Any other file keeps its path.
.repo_cache_rel <- function(repo_url, file_path, storage = NA_character_) {
  rel <- gsub("\\\\", "/", file_path)
  rel <- gsub("^/+", "", rel)
  key <- as.character(repo_url %||% "unknown")
  key <- gsub("^https?://", "", key)
  key <- gsub("[^A-Za-z0-9._-]+", "_", key)
  key <- gsub("^_+|_+$", "", key)
  if (!nzchar(key)) key <- "unknown"
  st <- as.character(storage %||% NA_character_)
  st[is.na(st)] <- ""
  own <- nzchar(st) & tolower(st) != "osfstorage"
  key <- ifelse(own, file.path(key, paste0("_storage_", gsub("[^A-Za-z0-9._-]+", "_", st))), key)
  file.path(key, rel)
}

# Local cache path for one file, preserving its repo-relative path so files with
# the same basename in different folders don't collide. With `cache = FALSE`
# the path is in the session's temporary cache (see .repo_cache_subdir()).
.repo_cache_path <- function(repo_url, file_path, cache = TRUE, storage = NA_character_) {
  root <- if (isTRUE(cache)) .repo_cache_dir() else .repo_session_dir()
  file.path(root, .repo_cache_rel(repo_url, file_path, storage))
}

# Per-session scratch cache used when cache = FALSE: a single temp directory
# (created once per session, removed by R on exit) that holds this run's
# downloads without persisting them. Mirrors the persistent cache's layout.
.repo_session_dir <- function() {
  dir <- getOption("metacheck.repo_cache.session_dir",
                   file.path(tempdir(), "metacheck-repo-files"))
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  options(metacheck.repo_cache.session_dir = dir)
  dir
}

#' Locate the downloaded-repository file cache
#'
#' Files fetched from OSF/GitHub/Zenodo/ResearchBox by `data_check` and
#' `code_check` with `cache = TRUE` are stored in a lasting on-disk cache so
#' they are reused across modules and R sessions (never re-downloaded). This
#' returns that cache's root directory. With `cache = FALSE` (the default) the
#' files are kept in a temporary folder that R removes when the session ends.
#'
#' The cache is never cleared automatically — it has no size cap or expiry, so
#' it is safe to reuse but grows without bound. Use [repo_cache_clear()] to
#' delete it (e.g. to reclaim disk space after a large corpus run).
#'
#' The location defaults to the folder `.metacheck_repo_cache` in the working
#' directory; override it with `options(metacheck.repo_cache.dir = "/some/path")`,
#' or move all caches with `options(metacheck.cache.dir = "/some/path")`.
#'
#' @returns the cache root directory path (character), invisibly
#' @seealso [repo_cache_clear()], [repo_cache_size()]
#' @export
#' @examples
#' repo_cache_dir()
repo_cache_dir <- function() {
  invisible(.repo_cache_dir())
}

#' Size of the downloaded-repository file cache
#'
#' @returns total size of the cache in bytes (numeric). 0 when the cache is
#'   empty or absent.
#' @seealso [repo_cache_dir()], [repo_cache_clear()]
#' @export
#' @examples
#' # human-readable
#' format(structure(repo_cache_size(), class = "object_size"), units = "auto")
repo_cache_size <- function() {
  .metacheck_dir_size(.repo_cache_dir())
}

#' Delete the downloaded-repository file cache
#'
#' Removes files fetched from data repositories by `data_check` / `code_check`
#' from the on-disk cache (see [repo_cache_dir()]). The cache only speeds up
#' re-runs — anything deleted is simply re-downloaded when next needed — so
#' clearing it is always safe; the usual reason is to reclaim disk space after a
#' large corpus build.
#'
#' By default the whole cache is removed. Pass `repo_url` to remove only the
#' cached files of specific repositories.
#'
#' @param repo_url optional character vector of repository URLs. When supplied,
#'   only those repositories' cached files are deleted; otherwise the entire
#'   cache is cleared.
#' @param quiet if `FALSE` (default), report how much was freed.
#'
#' @returns the number of bytes freed (numeric), invisibly.
#' @seealso [repo_cache_dir()], [repo_cache_size()]
#' @export
#' @examples
#' # a cache in a temporary folder, so no real cache is cleared
#' old <- options(metacheck.repo_cache.dir = file.path(tempdir(), "repo_cache"))
#' repo_cache_clear()
#'
#' # clear one repository only
#' repo_cache_clear("https://osf.io/abcde")
#' options(old)
repo_cache_clear <- function(repo_url = NULL, quiet = FALSE) {
  # Safety guard: refuse to delete a real cache while tests are running unless
  # the test has redirected the cache location (via metacheck.repo_cache.dir or
  # the shared metacheck.cache.dir) to a temp dir. Without this, a test that
  # forgets to redirect would wipe whatever cache is in the working directory.
  # Guards the whole-cache clear only — a targeted repo_url clear is scoped.
  if (is.null(repo_url) &&
      identical(Sys.getenv("TESTTHAT"), "true") &&
      is.null(getOption("metacheck.repo_cache.dir")) &&
      is.null(getOption("metacheck.cache.dir"))) {
    stop("repo_cache_clear() refused to empty the cache during tests without a ",
         "redirected location. Set one first, e.g. ",
         "withr::local_options(metacheck.cache.dir = withr::local_tempdir()).",
         call. = FALSE)
  }

  targets <- if (is.null(repo_url)) .repo_cache_dir()
             else vapply(repo_url, .repo_cache_subdir, character(1))
  targets <- unique(targets[dir.exists(targets)])

  freed <- sum(vapply(targets, function(d) {
    files <- list.files(d, recursive = TRUE, full.names = TRUE,
                        all.files = TRUE, no.. = TRUE)
    if (length(files) == 0) 0 else sum(file.size(files), na.rm = TRUE)
  }, numeric(1)))

  # The root is not recreated: the downloads create their own folders.
  for (d in targets) unlink(d, recursive = TRUE)

  if (!isTRUE(quiet)) {
    human <- format(structure(freed, class = "object_size"), units = "auto")
    scope <- if (is.null(repo_url)) "the repository file cache"
             else sprintf("%d cached repositor%s", length(targets),
                          if (length(targets) == 1) "y" else "ies")
    message(sprintf("Cleared %s (%s freed).", scope, human))
  }
  invisible(freed)
}

# Resolve a remote file's size (bytes) before downloading it. Used to turn a
# missing manifest size into a real size, so an unsized 5 GB file is caught by
# the gate. NA on any error or when the host reports no size at all.
#
# Tries a HEAD request first, then a one-byte ranged GET whose Content-Range
# carries the size (.head_size()/.range_size(), R/zip-peek.R). The fallback is
# needed because Dryad, Figshare and Harvard Dataverse redirect downloads to
# Amazon S3, which refuses HEAD with 403 (issue #424) -- before it, a file on
# those hosts whose size the listing did not report was silently dropped from
# the download candidate set.
#
# Both requests go through .auth_for_url(): Dryad answers 401 to an
# unauthenticated request on ANY byte-touching endpoint (verified live
# 2026-08-16, see .dryad_headers()'s own comment).
# Why a download failed, in one line, for each error message of
# download_repo_files()'s attribute "failed": the first line that says why
# (httr2 starts with "Failed to perform HTTP request." and "Caused by error
# in ...:", and gives the reason after them).
.download_failed_reason <- function(error) {
  vapply(strsplit(as.character(error), "\n", fixed = TRUE), function(l) {
    if (!length(l) || all(is.na(l))) return("no reason given")
    l <- trimws(sub("^! ", "", l[!is.na(l)]))
    keep <- l[nzchar(l) & !grepl("^Failed to perform HTTP request\\.?$|^Caused by error", l)]
    msg <- if (length(keep)) keep[[1]] else if (length(l)) l[[1]] else ""
    msg <- sub(":$", "", msg)
    if (!nzchar(msg)) "no reason given" else msg
  }, character(1))
}

# The report section and summary sentence for files whose download failed
# (#667). Until 0.4.4.12 a failure was said only in a message during the run,
# not in the report or the results, so a fault that lost the same kind of file
# in every repository (an address with a space: about 2,070 data and code
# files in 45 papers of the PsyArXiv, medRxiv and BES runs) went unnoticed for
# three months. `failed` is download_repo_files()'s attribute "failed"
# (repo_url, file_name, error). Returns list(report, summary), NULL when none.
.download_failed_text <- function(failed) {
  if (!is.data.frame(failed) || !nrow(failed)) return(list(report = NULL, summary = NULL))
  failed <- failed[!duplicated(paste(failed$repo_url, failed$file_name)), , drop = FALSE]
  n <- nrow(failed)
  err <- .download_failed_reason(failed$error)
  kinds <- sort(table(err), decreasing = TRUE)
  why <- paste(sprintf("%s (%d)", names(kinds), as.integer(kinds))[seq_len(min(3, length(kinds)))],
               collapse = "; ")
  shown <- utils::head(failed$file_name, 10)
  report <- c(
    "#### Files that could not be downloaded",
    sprintf(paste("%d file%s could not be downloaded, so the checks did not see %s: %s%s.",
                  "The reason%s given: %s. Re-running the check fetches only the missing files."),
            n, plural(n), plural(n, "it", "them"), paste(sprintf("`%s`", shown), collapse = ", "),
            if (n > 10) sprintf(", and %d more", n - 10) else "", plural(length(kinds), "", "s"), why))
  summary <- sprintf("%d file%s could not be downloaded, so the checks did not see %s.",
                     n, plural(n), plural(n, "it", "them"))
  list(report = report, summary = summary)
}

# Paths of one repository that differ only in capital letters ("data.csv",
# "Data.csv", "DATA.CSV") are one file on Windows and macOS: every row was
# given the first one's copy, so the others silently carried its content
# (#700). The second and later of each such set get a name of their own on
# disk, "~2", "~3" before the extension ("data~2.csv"), in the order of their
# paths, so the first keeps its name. Done on every system, as .portable_name()
# is, so a result does not depend on the computer. The sets are found in the
# full listing (`listing`, else the rows themselves), so every call gives a
# file the same name. `repo` and `rel` are the rows' repositories and paths;
# returns the paths to store them under.
.case_clash_rename <- function(repo, rel, listing = NULL) {
  if (!length(rel)) return(rel)
  if (NROW(listing) && "repo_url" %in% names(listing)) {
    lp <- listing$file_path %||% listing$file_name
    lp <- ifelse(is.na(lp), listing$file_name, lp)
    all_repo <- c(listing$repo_url, repo)
    all_rel <- c(lp, rel)
  } else {
    all_repo <- repo
    all_rel <- rel
  }
  ok <- !is.na(all_rel) & !is.na(all_repo)
  for (r in unique(repo[!is.na(repo)])) {
    p <- sort(unique(all_rel[ok & all_repo == r]), method = "radix")
    low <- tolower(gsub("\\\\", "/", p))
    clash <- low %in% low[duplicated(low)]
    if (!any(clash)) next
    p <- p[clash]
    k <- stats::ave(seq_along(p), low[clash], FUN = seq_along)
    ext <- tools::file_ext(p)
    stem <- ifelse(nzchar(ext), substr(p, 1L, nchar(p) - nchar(ext) - 1L), p)
    new <- ifelse(k == 1L, p, paste0(stem, "~", k, ifelse(nzchar(ext), paste0(".", ext), "")))
    at <- which(repo %in% r)
    hit <- match(rel[at], p)
    rel[at[!is.na(hit)]] <- new[hit[!is.na(hit)]]
  }
  rel
}

# The message for a repository refused because it holds more files than
# max_files_per_repo, the same in download_repo_files(), data_check and
# code_check.
.repo_count_message <- function(repo, n, max_files_per_repo) {
  sprintf(paste0("Repository %s holds %d files, exceeding the %d-file cap: ",
                 "skipped entirely (not size-capped, file-count-capped). ",
                 "Raise `max_files_per_repo` to include it."),
          repo, as.integer(n), as.integer(max_files_per_repo))
}

# The repositories of `listing` (a file table with repo_url, a repository's
# full listing) that hold more files than max_files_per_repo, as a data frame
# repo_url, n_files, message (0 rows when none). data_check and code_check
# refuse them before their first step on each file (#702): refused only by
# download_repo_files(), a repository of 369,548 files was first classified
# and grouped file by file, which took hours.
.repos_over_count <- function(listing, max_files_per_repo) {
  none <- data.frame(repo_url = character(0), n_files = integer(0),
                     message = character(0))
  if (!is.finite(max_files_per_repo) || !NROW(listing) ||
      !"repo_url" %in% names(listing)) return(none)
  n <- table(listing$repo_url)
  over <- n[n > max_files_per_repo]
  if (!length(over)) return(none)
  data.frame(repo_url = names(over), n_files = as.integer(over),
             message = .repo_count_message(names(over), over, max_files_per_repo))
}

# The repositories an earlier check refused for their number of files (data_check's
# or code_check's `count_refused`), added to a check's own (#706): data_check's
# `structure` no longer has their rows, so a later check that counts its files
# cannot see them, and code_check reported "0 code files" as if there were none.
.count_refused_add <- function(own, earlier) {
  if (!is.data.frame(earlier) || !nrow(earlier) || !"repo_url" %in% names(earlier)) return(own)
  as.data.frame(dplyr::bind_rows(own, earlier[!earlier$repo_url %in% own$repo_url, , drop = FALSE]))
}

# A check that found nothing to check names the repositories an earlier check
# refused for their number of files, and is then yellow, not "na" (#706). `text`
# is its own sentence; returns list(summary_text, traffic_light), or NULL when
# none was refused.
.count_refused_note <- function(text, refused) {
  if (!is.data.frame(refused) || !nrow(refused) || !"message" %in% names(refused)) return(NULL)
  list(summary_text = paste("\n- ", c(text, refused$message), collapse = ""),
       traffic_light = "yellow")
}

# The report section and summary sentence for repositories repo_check could
# not list in full (#681), for code_check and data_check: OSF projects listed
# only in part (repo_check's `partial_repos`, with `reason` "request limit"
# or "refused by the OSF"), and repositories that could not be listed at all
# (its `gated_repos`, with `repo_error`) and have no files in `repo_urls`,
# the repositories of the files the check has; repo_check's own report names
# the same ones as "could not be checked". Until 0.4.4.22 these checks said
# nothing of either, so a check on part of the files read as a check on all
# of them: code_check reported 13 files as missing from a repository whose
# folders holding them the OSF had refused to list. Returns list(report,
# summary), NULL when there is none.
.repos_not_listed_text <- function(partial, gated, repo_urls) {
  none <- list(report = NULL, summary = NULL)
  if (!is.data.frame(partial) || !"repo_url" %in% names(partial)) partial <- NULL
  if (!is.data.frame(gated) || !"repo_url" %in% names(gated)) gated <- NULL
  if (!is.null(partial)) partial <- partial[!duplicated(partial$repo_url), , drop = FALSE]
  if (!is.null(gated)) {
    gated <- gated[!is.na(gated$repo_url) & !gated$repo_url %in% repo_urls &
                     !gated$repo_url %in% partial$repo_url, , drop = FALSE]
    gated <- gated[!duplicated(gated$repo_url), , drop = FALSE]
  }
  n_part <- if (is.null(partial)) 0L else nrow(partial)
  n_gated <- if (is.null(gated)) 0L else nrow(gated)
  if (n_part + n_gated == 0) return(none)

  part_line <- part_why <- character(0)
  if (n_part > 0) {
    refused <- (partial$reason %||% rep(NA_character_, n_part)) %in% "refused by the OSF"
    n <- partial$files_listed %||% rep(NA_integer_, n_part)
    listed <- ifelse(is.na(n), "", sprintf(" (%d file%s listed)", n, ifelse(n == 1, "", "s")))
    # a host other than the OSF that could not list every file (Dryad, LDbase)
    incomplete <- (partial$reason %||% rep(NA_character_, n_part)) %in% "listing incomplete"
    part_line <- ifelse(incomplete,
      sprintf("- %s: the host could not list every file%s. Run the check again later.",
              partial$repo_url, listed),
      ifelse(refused,
      sprintf("- %s: the OSF refused part of the listing, also when asked again%s. Run the check again later.",
              partial$repo_url, listed),
      sprintf("- %s: the listing stopped at the request limit%s. Run the check again with `cache = TRUE` to list the next part, or raise `osf_max_requests`.",
              partial$repo_url, listed)))
    part_why <- sprintf("%s (%s)", partial$repo_url,
                        ifelse(incomplete, "the host could not list every file",
                               ifelse(refused, "the OSF refused part of the listing",
                                      "listed in part: the request limit was reached")))
  }
  gated_line <- gated_why <- character(0)
  if (n_gated > 0) {
    err <- as.character(gated$repo_error %||% rep(NA_character_, n_gated))
    err[is.na(err) | !nzchar(err)] <- "no reason given"
    gated_line <- sprintf("- %s: could not be listed (%s), so none of its files were checked.",
                          gated$repo_url, err)
    gated_why <- sprintf("%s (could not be listed: %s)", gated$repo_url, err)
  }
  n_all <- n_part + n_gated
  report <- c(
    "#### Repositories not listed in full",
    paste("The checks below did not see every file of",
          if (n_all == 1) "this repository, because it" else "these repositories, because they",
          "could not be listed in full:"),
    part_line, gated_line)
  summary <- sprintf(
    "We could not list every file of %d %s, so the checks did not see all %s files: %s.",
    n_all, plural(n_all, "repository", "repositories"), if (n_all == 1) "its" else "their",
    paste(c(part_why, gated_why), collapse = "; "))
  list(report = report, summary = summary)
}

.remote_size <- function(url) {
  # a space or other character an address may not hold, encoded (#667);
  # a file on disk is left as it is
  url <- .url_encoded(url)
  size <- .head_size(url)
  if (is.na(size)) size <- .range_size(url)
  size
}

# Which files of a dataset the size limits leave out (MB), for the
# *_file_download() functions: over `max_file_size` each, then the largest
# until the rest fits `max_download_size`. What is kept is the smallest files
# that fit, whatever their kind (download_repo_files() chooses code first,
# .repo_budget()). A file of unknown size is not left out. `exempt` (zips read member by member) are
# never left out. Returns a logical vector; the files stay in the caller's
# table with downloaded = FALSE, as documented -- they were removed from it
# (U36). Each omission is reported on `pb`, as before.
.omit_for_size <- function(size, name, exempt, max_file_size, max_download_size, pb) {
  size <- suppressWarnings(as.numeric(size))
  omit <- rep(FALSE, length(size))
  say <- function(i) paste0("- omitting ", name[[i]], " (",
                           round(size[[i]] / 1024 / 1024, 1), "MB)") |>
    list(what = _) |>
    pb$tick(0, tokens = _)
  if (!is.null(max_file_size) && is.finite(max_file_size) && max_file_size > 0) {
    for (i in which(size > max_file_size * 1024 * 1024 & !exempt)) {
      say(i)
      omit[i] <- TRUE
    }
  }
  if (!is.null(max_download_size) && is.finite(max_download_size) && max_download_size > 0) {
    capped <- function() which(!exempt & !omit)
    while (length(capped()) > 0 &&
           sum(size[capped()], na.rm = TRUE) > max_download_size * 1024 * 1024) {
      i <- capped()[which.max(size[capped()])]
      say(i)
      omit[i] <- TRUE
    }
  }
  omit
}

# The identifier in each link of `x`: the first bracketed group of the first
# of `patterns` (regular expressions, tried in order, letter case ignored)
# that matches. NA for a link no pattern matches, for "" and for NA. Works on
# the whole vector at once; the .mendeley_id(), .researchdata4tu_id() and
# .figshare_id() functions each had this loop and called themselves once per
# link.
.id_from_patterns <- function(x, patterns) {
  x <- trimws(as.character(x))
  out <- rep(NA_character_, length(x))
  for (p in patterns) {
    todo <- is.na(out) & !is.na(x) & nzchar(x)
    if (!any(todo)) break
    m <- regmatches(x[todo], regexec(p, x[todo], perl = TRUE, ignore.case = TRUE))
    out[todo] <- vapply(m, \(g) if (length(g) >= 2) g[[2]] else NA_character_, character(1))
  }
  out
}

# One GET request for JSON that never stops its caller. Six functions each
# built "request, no error for a refusing status, perform, NULL when the
# request fails" by hand (the REST requests of DSpace 6 and 7, DataONE's
# sizes, DSpace 7's handle lookup and the two lookups of a handle's
# registered address). What each of them sent is kept, through the arguments:
# `plain` leaves out .mc_request()'s stall limits, `timeout` is the whole
# request's limit in seconds, `accept` asks for JSON in the Accept header,
# `follow = FALSE` does not follow a redirect, `check_type = FALSE` reads a
# body the server did not label as JSON.
#
# `get` says what is returned: "json", the parsed body of a 200 answer and
# NULL for any other status; "body", the parsed body whatever the status (the
# Handle System gives its answer code in the body of a 404); "response", the
# response itself. NULL in each case when the request failed or the body
# could not be read.
.json_get <- function(url, get = c("json", "body", "response"), plain = FALSE,
                      timeout = NULL, accept = TRUE, follow = TRUE, check_type = TRUE) {
  get <- match.arg(get)
  tryCatch({
    req <- if (plain) httr2::request(url) else .mc_request(url)
    if (accept) req <- httr2::req_headers(req, Accept = "application/json")
    if (!is.null(timeout)) req <- httr2::req_timeout(req, timeout)
    if (!follow) req <- httr2::req_options(req, followlocation = FALSE)
    resp <- req |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform()
    if (get == "response") return(resp)
    if (get == "json" && httr2::resp_status(resp) != 200) return(NULL)
    httr2::resp_body_json(resp, check_type = check_type)
  }, error = \(e) NULL)
}

# One JSON record: `json`, the parsed body of a 200 answer (else NULL), and
# `error`, NA or why there is none (see .unread_reason()).
.json_answer <- function(url) {
  resp <- .json_get(url, get = "response")
  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    return(list(json = NULL, error = .unread_reason(resp)))
  }
  json <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
  list(json = json, error = if (is.null(json)) "parse_error" else NA_character_)
}

# TRUE when one or more of `hosts` can be found on the web (see online()).
# The *_info() functions that ask several hosts stop only when none of them
# can be found, which is what a computer without a connection gives; one host
# that does not answer gives its own records an error row and leaves the
# other hosts' records to be read.
.any_host_online <- function(hosts) {
  for (host in unique(hosts)) if (online(host)) return(TRUE)
  FALSE
}

# A response's bytes, raw(0) for an empty body: resp_body_raw() refuses one
# ("Can't retrieve empty body"), outside any tryCatch(), so one zero-byte file
# stopped a whole *_file_download() (U36).
.resp_bytes <- function(resp) {
  if (httr2::resp_has_body(resp)) httr2::resp_body_raw(resp) else raw(0)
}

#' Fetch selected files out of a .zip on a platform without downloading it
#'
#' Each member of a zip is compressed on its own, and Zenodo, Dataverse,
#' Figshare, Dryad and EPrints serve a file with byte-range support, so single
#' members are fetched while the rest is never transferred (see
#' `.zip_member_fetch()`). Used by the `*_file_download()` functions of those
#' five, which each had a copy of this function.
#'
#' This is not possible for every archive. `.7z`, `.rar` and `.tar.gz` compress
#' all their files as one stream, so nothing inside can be read without
#' decompressing everything before it. Such a file is downloaded whole.
#'
#' @param url the zip's download address
#' @param dest directory to write the extracted members into
#' @param keep_types file categories worth extracting, as
#'   [data_classify_files()] names them; the default keeps data and
#'   documentation and skips materials, matching [zip_decision()]
#' @param max_file_size largest member to extract (in MB), applied per member
#'   exactly as the record-level cap is applied per file
#' @param size the zip's size in bytes as the platform lists it, or `NULL`.
#'   Passed on to [zip_peek()], which otherwise sends a `HEAD` request to learn
#'   it; a Figshare address answers that request with 403.
#'
#' @returns a data frame with one row per extracted member (`name`, `path`,
#'   `size`, `ok`), or `NULL` when the archive could not be listed and the
#'   caller should download it whole instead
#' @keywords internal
.archive_zip_members <- function(url, dest,
                                 keep_types = c("data", "documentation"),
                                 max_file_size = 100, size = NULL) {
  listing <- tryCatch(zip_peek(url, size = size), error = \(e) NULL)
  if (is.null(listing) || nrow(listing) == 0) return(NULL)

  types <- data_classify_files(basename(listing$name))
  keep <- types %in% keep_types

  # A member whose size is unknown (NA, as Zip64 entries are) is not extracted:
  # the size cap cannot be applied to it and its bytes cannot be located.
  if (!is.null(max_file_size) && is.finite(max_file_size) && max_file_size > 0)
    keep <- keep & !is.na(listing$size) &
      listing$size <= max_file_size * 1024 * 1024

  if (!any(keep)) return(listing[0, c("name", "size"), drop = FALSE])

  .zip_fetch_members(url, names = listing$name[keep], dest = dest)
}

#' Check downloaded files against the file system
#'
#' Confirms that every file a `*_file_download()` function planned to save is
#' present, has the size the platform listed and matches the checksum the
#' platform published. Used for Zenodo, Dataverse, Figshare, Dryad and EPrints,
#' which each had a copy of this function.
#'
#' Before this check `downloaded` records only that the transfer step ran. A
#' request that failed, a copy that did not happen or a truncated write all
#' leave a row marked TRUE with nothing usable on disk.
#'
#' The checksum's kind is named in `checksum_type` ("md5", "sha-256"); without
#' that column it is MD5 (Zenodo writes the hash after "md5:", Figshare the bare hash).
#' MD5 and SHA-256 are checked; for any other kind, and for a file without a
#' checksum, the size check stands on its own. Where no SHA-256 can be
#' computed (see `.bibr12_sha256()`), `checksum_ok` stays NA: not verified,
#' rather than marked as failed.
#'
#' A row whose `extracted` count is set is exempt from both checks: the size
#' and checksum describe the zip as published, and that zip was never
#' downloaded, only chosen members were. Each member is verified against the
#' CRC32 stored in the zip as it is extracted, in `.zip_member_fetch()`.
#'
#' @param files the file table being built, with `path`, `size`, `checksum`
#'   and `downloaded` columns, and optionally `checksum_type` and `extracted`
#' @param download_to the folder the files were saved in
#'
#' @returns `files` with `downloaded` corrected against the file system, plus
#'   `size_on_disk` and `checksum_ok` columns
#' @keywords internal
.archive_verify_downloads <- function(files, download_to) {
  if (is.null(files) || nrow(files) == 0) return(files)

  # Rows whose members were extracted rather than whose file was downloaded.
  unzipped <- if ("extracted" %in% names(files)) !is.na(files$extracted)
              else rep(FALSE, nrow(files))

  files$size_on_disk <- NA_real_
  files$checksum_ok <- NA

  if (!"path" %in% names(files)) {
    files$downloaded <- FALSE
    return(files)
  }

  has_path <- !is.na(files$path)
  full <- rep(NA_character_, nrow(files))
  full[has_path] <- file.path(download_to, files$path[has_path])

  on_disk <- rep(FALSE, nrow(files))
  on_disk[has_path] <- file.exists(full[has_path]) & !dir.exists(full[has_path])
  files$size_on_disk[on_disk] <- file.size(full[on_disk])

  ok <- on_disk & !is.na(files$size_on_disk)

  # Size: a file present at the wrong length is worse than an absent one,
  # because it looks complete to everything downstream.
  expected <- suppressWarnings(as.numeric(files$size %||% rep(NA_real_, nrow(files))))
  ok <- ok & (is.na(expected) | files$size_on_disk == expected) %in% TRUE

  # Checksum: only for files that passed the checks above, since hashing is
  # the expensive part and there is no point hashing a file that is missing.
  sum <- sub("^md5:", "", files$checksum %||% rep(NA_character_, nrow(files)))
  type <- if ("checksum_type" %in% names(files))
    tolower(gsub("[^A-Za-z0-9]", "", files$checksum_type)) else rep("md5", nrow(files))
  is_md5 <- !is.na(type) & type == "md5" & !is.na(sum) &
    grepl("^[0-9a-f]{32}$", sum, ignore.case = TRUE)
  is_sha256 <- !is.na(type) & type == "sha256" & !is.na(sum) &
    grepl("^[0-9a-f]{64}$", sum, ignore.case = TRUE)
  for (i in which(ok & (is_md5 | is_sha256))) {
    got <- tryCatch(
      if (is_md5[[i]]) unname(tools::md5sum(full[[i]])) else .bibr12_sha256(full[[i]]),
      error = \(e) NA_character_)
    # no SHA-256 could be computed: not verified. An MD5 can always be
    # computed, so a missing one means the file could not be read.
    if (is.na(got) && is_sha256[[i]]) next
    files$checksum_ok[[i]] <- identical(tolower(got), tolower(sum[[i]]))
  }
  ok <- ok & !(files$checksum_ok %in% FALSE)

  files$downloaded <- ok & files$downloaded %in% TRUE

  # Restore the unzipped rows, which every check above failed: they have no
  # `path`, because the zip itself was never written to disk.
  if (any(unzipped)) files$downloaded[unzipped] <- TRUE
  files
}

# The table a *_file_download() function returns when the size limits leave
# out every file: each one listed with downloaded = FALSE and no folder (none
# is made), instead of NULL (U36). `id_cols` are the function's own id
# columns, e.g. list(zenodo_id = "123").
.all_omitted_table <- function(files, id_cols) {
  files$downloaded <- FALSE
  files$extracted <- NA_integer_
  files$path <- NA_character_
  files$size_on_disk <- NA_real_
  files$checksum_ok <- NA
  files$folder <- NA_character_
  for (nm in names(id_cols)) files[[nm]] <- id_cols[[nm]]
  cols <- c("folder", names(id_cols), "id", "key", "path", "size",
            "size_on_disk", "checksum", "checksum_ok", "self",
            "downloaded", "extracted")
  for (col in setdiff(cols, names(files))) files[[col]] <- NA
  out <- files[, cols]
  attr(out, "failed") <- data.frame(key = character(0), member = character(0),
                                    error = character(0), stringsAsFactors = FALSE)
  out
}

# Estimated size (bytes) of a repository's whole-archive download: the sum of
# the file sizes listed for it in `files`, or NA when none are listed. Used
# because no whole-archive endpoint reports its size ahead of time (see
# download_repo_files()'s archive section). `files` may hold only the rows a
# caller still needs (data_check passes just those), so this can
# underestimate the archive; the byte limit enforced during the download is
# what actually bounds it. A zip is compressed, which pulls the other way.
.archive_size_estimate <- function(files, repo) {
  # A repository's own total, where its listing reports one (Dryad's
  # storageSize, carried by repo_check as `repo_size`), is used first: it does
  # not depend on `files` holding every row, which the sum below does.
  total <- suppressWarnings(as.numeric(files$repo_size[files$repo_url == repo]))
  total <- total[is.finite(total) & total > 0]
  if (length(total) > 0) return(max(total))
  est <- sum(as.numeric(files$file_size[files$repo_url == repo]), na.rm = TRUE)
  if (est > 0) est else NA_real_
}

# Estimated size (bytes) of the archive of the storage that rows `idx` belong
# to: the storage's own listed total (repo_check's `storage_size`, which does
# not depend on `files` holding every row), else the sum of these rows' sizes,
# or NA when neither is known (#675).
.storage_size_estimate <- function(files, idx) {
  total <- suppressWarnings(as.numeric(files$storage_size[idx]))
  total <- total[is.finite(total) & total > 0]
  if (length(total) > 0) return(max(total))
  est <- sum(as.numeric(files$file_size[idx]), na.rm = TRUE)
  if (est > 0) est else NA_real_
}

# Whether the archive of a storage is worth downloading for the files wanted
# from it (#675): it must save requests (more than 50 files wanted, or at least
# half of the storage's files) without bringing much data nobody asked for (at
# most twice the bytes of the wanted files): counting files alone would take
# a storage's whole archive for 51 small files beside one large file nobody
# wants. Wanted files of unknown size, or an archive of unknown size, are
# fetched one by one.
.archive_worth_it <- function(n_wanted, record_n, wanted_bytes, archive_bytes) {
  (n_wanted > 50L || record_n <= 2L * n_wanted) &&
    isTRUE(is.finite(archive_bytes)) && isTRUE(wanted_bytes > 0) &&
    archive_bytes <= 2 * wanted_bytes
}

# Why the archive of the storage that rows `idx` belong to is not downloaded
# for them, or NA when it is (#675): refused on size (.archive_size_refusal())
# or not worth it (.archive_worth_it()). Used for the storages of an OSF
# project, whose size and number of files repo_check records
# (`storage_size`, `storage_n`; else those of the rows passed).
.storage_archive_skip <- function(files, idx, max_download_size, mb) {
  # Without the storage's own totals, the archive's size is not known: the
  # rows passed are only the files wanted, and when the paper linked single
  # files they are not the storage either (#679: 6 linked files, 35 KB, of a
  # storage of 612 files, 8.5 MB). repo_check records the totals only for a
  # storage it listed in full (.osf_storage_totals()).
  known_size <- suppressWarnings(as.numeric(files$storage_size[idx]))
  known_n <- suppressWarnings(as.numeric(files$storage_n[idx]))
  if (!any(is.finite(known_size)) || !any(is.finite(known_n)))
    return("the size of the whole storage is not known, as it was not listed in full")
  archive_bytes <- .storage_size_estimate(files, idx)
  size_why <- .archive_size_refusal(archive_bytes, max_download_size, mb)
  if (!is.na(size_why)) return(size_why)
  n_wanted <- length(idx)
  record_n <- suppressWarnings(max(as.numeric(files$storage_n[idx]), na.rm = TRUE))
  if (!is.finite(record_n)) record_n <- n_wanted
  wanted_bytes <- sum(as.numeric(files$file_size[idx]), na.rm = TRUE)
  if (.archive_worth_it(n_wanted, record_n, wanted_bytes, archive_bytes))
    return(NA_character_)
  sprintf("the archive holds %s files (%s MB) for %d wanted (%s MB)",
          format(record_n, big.mark = ","), format(round(archive_bytes / mb, 1)),
          n_wanted, format(round(wanted_bytes / mb, 1)))
}

# Each OSF file's storage (its component and provider, such as osfstorage or
# a linked GitHub repository): its listed total size (`storage_size`, NA when
# no size is listed) and number of files (`storage_n`). download_repo_files()
# decides from these whether to fetch the storage as one archive (#675); it
# is passed only the files a check wants, so it cannot count the storage
# itself. A file listed twice (through a registration and its project) counts
# once. A table without `osf_node` and `provider` is returned as it is.
# `complete` marks the rows of a listing that holds whole storages (a linked
# project, component or registration listed in full); only those are counted
# (#679). Rows from a link to a single file or folder are not the storage: six
# linked files of 35 KB were counted as a storage that holds 612 files and
# 8.5 MB, and its zip was fetched for them. A storage with no complete rows
# gets NA, and its files are fetched one by one (.storage_archive_skip()).
.osf_storage_totals <- function(files, complete = rep(TRUE, nrow(files))) {
  if (!is.data.frame(files) || !nrow(files) ||
      !all(c("osf_node", "provider", "file_size") %in% names(files))) return(files)
  key <- ifelse(is.na(files$osf_node) | is.na(files$provider), NA_character_,
                paste(files$osf_node, files$provider))
  cand <- !is.na(key) & complete %in% TRUE
  # a row that is not counted never hides a counted copy of the same file
  use <- cand & !duplicated(ifelse(cand, paste(key, files$file_path), paste("not counted", seq_along(key))))
  size <- suppressWarnings(as.numeric(files$file_size))
  total <- tapply(size[use], key[use], function(s) if (any(!is.na(s))) sum(s, na.rm = TRUE) else NA_real_)
  n <- tapply(key[use], key[use], length)
  files$storage_size <- unname(as.numeric(total[key]))
  files$storage_n <- unname(as.integer(n[key]))
  files
}

# The GitHub repository ("owner/repo"), branch and path in the repository of
# each file address on raw.githubusercontent.com, as GitHub's listing gives
# them (.osf_github_files(), github_tree_files()); NA for any other address.
# The path is decoded, as the address encodes it (#667). A branch with a "/"
# in its name cannot be told from the path here; its archive then matches no
# file, and the files are fetched one by one.
.github_raw_parts <- function(urls) {
  urls <- as.character(urls %||% character(0))
  pat <- "^https?://raw\\.githubusercontent\\.com/([^/]+)/([^/]+)/([^/]+)/(.+)$"
  hit <- !is.na(urls) & grepl(pat, urls, ignore.case = TRUE)
  # every column as long as `urls`: a single NA for ref and path gave one
  # row when there were no urls, and data.frame() stopped with "differing
  # number of rows: 0, 1"
  none <- rep(NA_character_, length(urls))
  out <- data.frame(repo = none, ref = none, path = none)
  if (any(hit)) {
    m <- regmatches(urls[hit], regexec(pat, urls[hit], ignore.case = TRUE))
    out$repo[hit] <- vapply(m, \(x) paste(x[2], x[3], sep = "/"), "")
    out$ref[hit]  <- vapply(m, \(x) utils::URLdecode(x[4]), "")
    out$path[hit] <- vapply(m, \(x) utils::URLdecode(x[5]), "")
  }
  out
}

# Why a whole-archive download is refused on size, or NA when it is allowed:
# refused when its size is unknown or above 2x the per-repository budget (a
# one-request transport earns a 2x allowance over the per-file path).
.archive_size_refusal <- function(zip_bytes, max_download_size, mb) {
  if (is.na(zip_bytes)) return("archive size unknown: no file sizes listed")
  if (is.finite(max_download_size) && zip_bytes > 2 * max_download_size * mb)
    return(sprintf("estimated archive size %s MB exceeds 2x the %s MB budget",
                   .cap_num(round(zip_bytes / mb)), .cap_num(max_download_size)))
  NA_character_
}

# Add the right authorisation to a file-download request, based on its host.
#
# Listing calls all go through .osf_headers(), so an OSF token reveals every
# private project and its file names and sizes. The file BYTES were fetched
# anonymously, which fails in a way that is easy to miss: the OSF does not
# answer 403 for a private file, it returns HTTP 200 and an HTML sign-in page
# (verified 2026-08-13 on osf.io/download/854te/, which returned
# "<title>OSF | Sign in</title>" with status 200). That page was then written
# to disk as if it were the file, and only the size check caught it -- as
# "truncated", which read like a network problem rather than a missing token.
#
# Zenodo behaves the same way for a restricted record, so its token is added
# too where one is set.
#
# The service is chosen by the address's host name only: matching anywhere in
# the address sent a key to any host whose path or query merely mentioned
# "osf.io" or "zenodo.org" (such as a link shortener or a web archive).
.auth_for_url <- function(req) {
  url <- req$url %||% ""
  if (.url_host_is(url, "osf.io")) {
    pat <- tryCatch(.key_use("osf", check = .osf_key_check), error = \(e) "")
    # A file in OSF Storage whose file-server address its listing gave (see
    # .osf_file_server_remember()) goes there directly, without a token as
    # well: the request to osf.io that only answers with that address is
    # not needed.
    if (!nzchar(pat %||% "")) {
      known <- .osf_file_server_known(url)
      if (!is.na(known)) req <- httr2::req_url(req, known)
    }
    if (nzchar(pat %||% "")) {
      # osf.io/download/<id>/ answers 302 to a REGIONAL file server --
      # files.de-1.osf.io for a European project, files.osf.io for others --
      # which needs the token for a private file (403 without it, verified
      # 2026-08-13 on osf.io/download/854te/), and which redirects again, to
      # a pre-signed address on the cloud storage (Oracle since 2026-10,
      # #508). curl drops the Authorization header when a redirect crosses to
      # another host, so the token would not reach the file server.
      #
      # This used unrestricted_auth = TRUE, which made curl send the token to
      # EVERY host a redirect led to, the cloud storage included: the token
      # left the OSF, and Oracle refuses a pre-signed address that also has
      # an Authorization header (HTTP 400, "The authorization mechanism you
      # have provided is not supported"), so every OSF-stored file failed for
      # a user with a token. Now the first redirect is asked for here, with
      # the token and without following it, and the request goes straight to
      # the file server, with the token; curl drops it at the storage host.
      # The hop to the file server was made anyway, so the number of requests
      # stays the same.
      req <- req |>
        httr2::req_url(.osf_file_server_url(url, pat)) |>
        httr2::req_headers(Authorization = sprintf("Bearer %s", pat))
    }
  } else if (.url_host_is(url, "zenodo.org")) {
    sandbox <- .url_host_is(url, "sandbox.zenodo.org")
    # A file of a draft shared for review (.../api/records/<id>/draft/files/)
    # opens with the draft's token, kept when its link was read (see
    # .zenodo_draft_tokens), and with that alone: with the user's own token
    # as well, Zenodo answers 403 (checked 2026-12-24)
    draft_id <- regmatches(url, regexec("zenodo\\.org/api/records/([0-9]+)/draft/", url))[[1]]
    draft_token <- if (length(draft_id) >= 2) .zenodo_draft_tokens[[draft_id[[2]]]]
    if (!is.null(draft_token) && !grepl("[?&]token=", url)) req <- httr2::req_url_query(req, token = draft_token)
    draft <- !is.null(draft_token) || grepl("[?&]token=", url)
    pat <- if (draft) "" else tryCatch(zenodo_pat(sandbox = sandbox), error = \(e) "")
    if (nzchar(pat %||% "")) {
      # Zenodo serves a file itself (HTTP 200, no redirect; checked
      # 2026-10-19), so the token reaches it without unrestricted_auth, which
      # would also send it to any other host a redirect led to (#508).
      req <- req |>
        httr2::req_headers(Authorization = sprintf("Bearer %s", pat))
    }
  } else if (.url_host_is(url, .dataverse_hosts())) {
    # Dataverse's token is per-installation (see .dataverse_pat()), unlike
    # OSF/Zenodo's single shared token, and is sent as X-Dataverse-key rather
    # than a Bearer Authorization header -- .dataverse_headers() applies it.
    req <- .dataverse_headers(req)
  } else if (.url_host_is(url, "figshare.com")) {
    # Figshare's token (see .figshare_pat()) is sent as "Authorization: token
    # X" rather than a Bearer scheme -- .figshare_headers() applies it. Public
    # files download without one; a token here only raises rate limits or
    # unlocks a private article.
    req <- .figshare_headers(req)
  } else if (.url_host_is(url, "datadryad.org")) {
    # Dryad's token (see .dryad_pat()) is a Bearer token like OSF/Zenodo, but
    # unlike every other host handled here it is REQUIRED to download file
    # bytes even from a fully public dataset (verified live 2026-08-16: both
    # the per-file and whole-dataset download endpoints answer 401 with no
    # token) -- .dryad_headers() applies it when set, but with none set every
    # Dryad download in this function will fail.
    req <- .dryad_headers(req)
  } else if (.url_host_is(url, .eprints_hosts())) {
    # ReShare and the other EPrints data repositories (#637) have no
    # documented personal-access-token scheme; public deposits
    # download without any auth header at all (verified live 2026-08-16).
    # .reshare_headers() only sets User-Agent.
    req <- .reshare_headers(req)
  } else if (.url_host_is(url, "data.4tu.nl")) {
    # 4TU.ResearchData's Djehuty platform reuses Figshare's auth scheme
    # ("Authorization: token X") but issues its own tokens, meaningless to
    # real Figshare -- see .researchdata4tu_pat(). Applied directly here
    # (rather than via .figshare_headers(), which reads figshare_pat()) so a
    # file URL reached outside researchdata4tu_file_download()'s own
    # temporary option override still gets the right token.
    pat <- tryCatch(.researchdata4tu_pat(), error = \(e) "")
    req <- req |> httr2::req_headers(`User-Agent` = "metacheck")
    if (nzchar(pat %||% "")) {
      req <- req |> httr2::req_headers(Authorization = sprintf("token %s", pat))
    }
  }
  req
}

# Web addresses with every character an address may not hold encoded: a
# space, a letter outside ASCII, and a "%" that does not begin an escape
# (#667). Escapes already in the address are kept. utils::URLencode() was
# used for this, but it returns an address untouched as soon as it holds one
# escape, so "https://x.org/my data/100%25 done.csv" kept its spaces. A path
# of a file on disk and NA are returned as they are.
.url_encoded <- function(url) {
  web <- !is.na(url) & grepl("^https?://", url)
  url[web] <- gsub("%(?![0-9A-Fa-f]{2})", "%25", url[web], perl = TRUE)
  # ("]" first and no backslash: inside brackets a backslash is itself a
  # character, and would then be allowed)
  allowed <- "][!$&'()*+,;=:/?@#A-Za-z0-9._~%-"
  todo <- which(web & grepl(paste0("[^", allowed, "]"), url))
  url[todo] <- vapply(url[todo], function(u) {
    ch <- strsplit(enc2utf8(u), "", fixed = TRUE)[[1]]
    bad <- !grepl(paste0("^[", allowed, "]$"), ch)
    ch[bad] <- vapply(ch[bad], function(x)
      paste0("%", toupper(as.character(charToRaw(x))), collapse = ""), "")
    paste(ch, collapse = "")
  }, "", USE.NAMES = FALSE)
  url
}

# TRUE when the host name of `url` is one of `domains`, or ends in "." and one
# of them ("files.osf.io" for "osf.io").
.url_host_is <- function(url, domains) {
  host <- tolower(tryCatch(httr2::url_parse(url)$hostname, error = \(e) "") %||% "")
  if (!nzchar(host)) return(FALSE)
  domains <- tolower(domains)
  any(host == domains | endsWith(host, paste0(".", domains)))
}

# The OSF file server a download address on osf.io itself redirects to
# (osf.io/download/<id>/ -> files.osf.io/v1/resources/...), asked for with the
# token and without following the redirect, so the download can go there
# directly with the token (see .auth_for_url()). Any other address -- the
# file servers, the API, a redirect that leaves the OSF, no redirect, or a
# failed request -- is returned as it is.
.osf_file_server_url <- function(url, pat) {
  host <- tolower(httr2::url_parse(url)$hostname %||% "")
  if (!host %in% c("osf.io", "www.osf.io")) return(url)
  known <- .osf_file_server_known(url)
  if (!is.na(known)) return(known)
  resp <- tryCatch(
    .mc_request(url) |>
      httr2::req_headers(Authorization = sprintf("Bearer %s", pat)) |>
      httr2::req_options(followlocation = FALSE) |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(),
    error = \(e) NULL)
  if (is.null(resp) || !httr2::resp_status(resp) %in% c(301, 302, 303, 307, 308)) return(url)
  location <- httr2::resp_header(resp, "location") %||% ""
  to <- tolower(tryCatch(httr2::url_parse(location)$hostname, error = \(e) "") %||% "")
  if (!grepl("(^|\\.)osf\\.io$", to)) return(url)
  # asked once per file: a zip whose index needs a second, larger read
  # asked twice before
  .osf_file_server_remember(url, location)
  location
}

# The file server of each file in OSF Storage, by its download address
# (osf.io/download/<id>/ -> files.osf.io/v1/resources/<node>/providers/
# osfstorage/<id>, or the region's server, files.de-1.osf.io for a European
# project). Every file's listing names it (links$upload), so the request to
# osf.io that only redirects there can be skipped: one request fewer for
# every zip whose contents are read and every file downloaded (checked
# 2026-11-13: the listings of cbjq6, jukx9 and the European x7dar give
# exactly the address osf.io/download/ redirects to, and the file server
# answers a range request for a public file without a token). Only files in
# OSF Storage: an add-on's file (GitHub, Dropbox) is served by its own
# provider, and a preprint's listing names its folder, not the file. Kept
# for the session, like the listings themselves (.osf_listing_cache).
.osf_file_server_memo <- new.env(parent = emptyenv())

.osf_file_server_remember <- function(download, server) {
  ok <- !is.na(download) & nzchar(download %||% "") & !is.na(server) & nzchar(server %||% "")
  for (i in which(ok)) assign(download[[i]], server[[i]], envir = .osf_file_server_memo)
  invisible(sum(ok))
}

.osf_file_server_known <- function(url) {
  if (length(url) != 1 || is.na(url) || !nzchar(url)) return(NA_character_)
  if (exists(url, envir = .osf_file_server_memo, inherits = FALSE))
    get(url, envir = .osf_file_server_memo, inherits = FALSE) else NA_character_
}

# A 401 from Dryad almost always means the same thing: no API key was set, and
# Dryad (unlike OSF/Zenodo/Figshare/Dataverse) REQUIRES one to download file
# bytes even from a fully public dataset (see .dryad_headers()'s own comment).
# Appended to the raw HTTP error so the existing failure-reporting message in
# download_repo_files() names the real cause instead of a bare "HTTP 401".
#
# With a key set, a 401 means Dryad refused the key (a token from
# dryad_pat() lasts 10 hours): that is recorded, so the apps can ask visitors
# for their own key (see api_key_status()).
.dryad_401_hint <- function(url, status) {
  if (!identical(status, 401L) || !.url_host_is(url, "datadryad.org"))
    return("")
  has_key <- nzchar(tryCatch(dryad_pat(), error = \(e) "") %||% "") ||
    !is.null(tryCatch(.dryad_oauth_client(), error = \(e) NULL))
  if (has_key) {
    source <- .key_source("dryad")
    .key_problem_record("dryad", "rejected", source = source)
    return(paste0(" (", .key_problem_message("dryad", "rejected", source = source), ")"))
  }
  paste0(" (Dryad requires an API key to download file bytes, even from a ",
         "public dataset -- see ?dryad_pat. Please provide your own Dryad key ",
         "to continue (you can make one at ", .key_services$dryad$url, "))")
}

# Did this response serve a login page instead of the file?
#
# An unauthenticated request for a private OSF file returns HTTP 200 with an
# HTML sign-in page. Treated as a normal download it produces a file of the
# wrong size, reported as "truncated", which sends the reader looking for a
# network fault. Recognising it lets the real cause be named.
.is_login_page <- function(path, expected_size = NA_real_) {
  if (!file.exists(path)) return(FALSE)
  size <- file.size(path)
  # A sign-in page is small and is HTML; a data file of the same size would
  # have to begin with an HTML doctype to be confused with one.
  if (is.na(size) || size == 0 || size > 200000) return(FALSE)

  # Read RAW BYTES, not characters. Most downloads are binary (PDFs, xlsx,
  # gzip), and readChar() on those emits "truncating string with embedded
  # nuls" and "unable to translate ... to a wide string" for every file --
  # 15 warnings on a 31-file project, all of them noise about files that were
  # downloaded perfectly. Bytes have no encoding to get wrong.
  raw_head <- tryCatch(readBin(path, "raw", n = 400), error = \(e) raw(0))
  if (length(raw_head) == 0) return(FALSE)

  # A NUL byte in the first bytes means binary, and rules out an HTML page
  # before any text comparison is attempted.
  if (any(raw_head == as.raw(0))) return(FALSE)

  head_txt <- rawToChar(raw_head)
  # The bytes may still not be valid in the native encoding, so compare them
  # as bytes rather than letting R re-encode them.
  grepl("<!DOCTYPE html|<html", head_txt, ignore.case = TRUE, useBytes = TRUE) &&
    grepl("sign in|log in|osf \\| sign", head_txt,
          ignore.case = TRUE, useBytes = TRUE)
}

# Which HTTP statuses are worth retrying when fetching a FILE from repository
# storage. httr2's default covers 429 and 503. 403 is added because OSF does
# not serve files from api.osf.io directly: it redirects to a pre-signed
# cloud-storage URL, and that URL answers 403 both when the signature has
# expired and when the storage host refuses a request from a burst. Neither is
# permanent, but the default treats 403 as "not allowed, do not retry", so a
# file is silently lost from an otherwise complete download. Observed live on
# 2026-08-12: one file of 56 from pngda failed this way while the test suite
# was downloading concurrently, and succeeded on every run made on its own.
#
# This applies only to downloading file BYTES from storage hosts. A 403 from
# the OSF API itself means a private resource and is handled separately, by
# .osf_status_error(), which is untouched by this.
# Shared storage retry, backoff, and per-host rate-limit helpers live in R/http.R.

# Download one file to `dest`. Returns NA_character_ on success, or a short
# error description on failure (for the caller's failure report). Files are
# size-gated upfront by the caller, so this just fetches. Transient server
# refusals — OSF rate-limits bursts with 429, answers 403 from its pre-signed
# storage URLs, and 503s happen — are retried with backoff (Retry-After is
# honoured), because a batch of many small requests otherwise loses files at
# random.
#
# skip_on_api_limit: see download_repo_files()'s own parameter of the same
# name. When a 429 is given up on because of it (rather than because
# max_tries ran out on an ordinary transient refusal), the returned message
# is prefixed "API rate limit exhausted: " -- a fixed, greppable string so a
# caller (or a future retry script reading download_repo_files()'s `failed`
# attribute) can filter these out from every other kind of download failure
# and know a plain re-run, once the host's own quota has reset, is expected
# to succeed rather than needing any other fix.
# Download a file whose size is not known in advance, stopping once more than
# `max_bytes` have arrived (#583): .download_one()'s req_perform() cannot stop
# a transfer partway, and older libcurl versions cannot either when no size
# was announced. The bytes are streamed to "<dest>.part" and the file is moved
# into place only when complete, as in .download_one(). Returns NA on success,
# else the reason; a file over the limit returns "over the byte limit" with
# attributes over_cap = TRUE and bytes (how many had arrived).
# `url` may also be a prepared httr2 request (with its own method, headers and
# body, such as ResearchBox's download from a box's web page), so that every
# download of unknown size goes through this one function (#699); it is sent
# as it is.
.download_capped <- function(url, dest, max_bytes = Inf, timeout_s = 120,
                             skip_on_api_limit = FALSE) {
  if (inherits(url, "httr2_request")) {
    req <- url
    url <- req$url
  } else {
    # a space or other character an address may not hold, encoded (#667);
    # a file on disk is left as it is
    url <- .url_encoded(url)
    req <- httr2::request(url) |> .auth_for_url()
  }
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  final <- dest
  dest <- paste0(final, ".part")
  on.exit(if (file.exists(dest)) unlink(dest), add = TRUE)
  if (!.wait_out_known_rate_limit(url, skip_on_api_limit)) {
    return("API rate limit exhausted: known rate-limited host, skip_on_api_limit")
  }
  timeout_s <- .zip_timeout_for_size(timeout_s,
                                     if (is.finite(max_bytes)) max_bytes else NA_real_)
  resp <- tryCatch(
    req |>
      httr2::req_error(is_error = function(r) FALSE) |>
      # non-blocking, so a stalled read cannot defeat the deadline below (see
      # .download_zip_to_cache())
      httr2::req_perform_connection(blocking = FALSE),
    error = function(e) e)
  if (inherits(resp, "error")) return(conditionMessage(resp))
  on.exit(close(resp), add = TRUE)
  status <- httr2::resp_status(resp)
  if (status >= 400) return(sprintf("HTTP %d", status))

  con <- file(dest, open = "wb")
  written <- 0
  why <- NA_character_
  deadline <- Sys.time() + timeout_s
  repeat {
    if (Sys.time() > deadline) {
      why <- sprintf("download exceeded the %ds timeout", as.integer(ceiling(timeout_s)))
      break
    }
    chunk <- httr2::resp_stream_raw(resp, kb = 512)
    if (length(chunk) == 0) {
      if (httr2::resp_stream_is_complete(resp)) break
      Sys.sleep(0.1)
      next
    }
    writeBin(chunk, con)
    written <- written + length(chunk)
    if (is.finite(max_bytes) && written > max_bytes) {
      why <- structure("over the byte limit", over_cap = TRUE, bytes = written)
      break
    }
  }
  close(con)
  if (!is.na(why)) return(why)
  if (.is_login_page(dest)) {
    return("not authorised (the OSF returned a sign-in page; see ?osf_pat)")
  }
  if (!(file.exists(dest) && file.size(dest) > 0)) return("empty response")
  if (!file.rename(dest, final)) return("could not move the download into place")
  NA_character_
}

.download_one <- function(url, dest, skip_on_api_limit = FALSE,
                          expected_bytes = NA_real_) {
  # a space or other character an address may not hold, encoded (#667);
  # a file on disk is left as it is
  url <- .url_encoded(url)
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  # Written to "<dest>.part" and renamed when complete: an interrupted
  # download left a partial file at `dest`, and an empty response a 0-byte
  # one, which the next run's file.exists() check reused as the file
  # (U75, U203).
  final <- dest
  dest <- paste0(final, ".part")
  on.exit(if (file.exists(dest)) unlink(dest), add = TRUE)
  tryCatch({
    # Throttle realm = the host (explicit: the default derivation errors on
    # host-less URLs such as file://, which the tests use).
    host <- tryCatch(httr2::url_parse(url)$hostname, error = function(e) NULL)
    if (is.null(host) || !length(host) || is.na(host) || !nzchar(host))
      host <- "local"
    # req_perform() below is a single blocking call with no timeout of its
    # own -- confirmed live 2026-09-07 (Cooper corpus rerun) to hang
    # indefinitely on a connection the remote accepted but then stalled mid-
    # transfer (near-zero CPU, one ESTABLISHED socket, no data, no error --
    # the exact same failure mode .download_zip_to_cache() had before its own
    # deadline fix, just via req_perform() instead of a manual read loop).
    # req_timeout() makes curl itself abort a stalled connection so it turns
    # into an ordinary httr2 error that req_retry() (already wired up below)
    # can act on, same size-scaled floor as the zip path's own timeout.
    req <- httr2::request(url) |>
      # A private file needs the token, or the OSF serves a sign-in page with
      # status 200 instead. See .auth_for_url().
      .auth_for_url() |>
      # Pace the requests instead of firing the whole batch back-to-back: a
      # leaky bucket per host that allows a short burst of 10, then sustains
      # ~1 request/second. Downloads are sequential either way; this only
      # inserts waits when the burst budget is spent, which is what keeps OSF
      # from answering 429.
      httr2::req_throttle(capacity = 10, fill_time_s = 10, realm = host) |>
      httr2::req_timeout(.zip_timeout_for_size(60, expected_bytes)) |>
      .http_req_retry(skip_on_api_limit = skip_on_api_limit) |>
      httr2::req_progress()
    # See .wait_out_known_rate_limit()'s own comment: a host this session
    # already learned is rate-limited (from an earlier file's download, or
    # from a zip_peek() call on the same archive) waits out the remaining
    # time up front, rather than sending this request only to rediscover
    # the same 429 and re-announce the same wait from scratch.
    if (!.wait_out_known_rate_limit(url, skip_on_api_limit)) {
      return("API rate limit exhausted: known rate-limited host, skip_on_api_limit")
    }
    httr2::req_perform(req, path = dest)
    if (.is_login_page(dest)) {
      unlink(dest)
      return("not authorised (the OSF returned a sign-in page; see ?osf_pat)")
    }
    # A file the listing says is empty is empty: in 10.1111/2041-210X.13798, 55
    # of the 64 empty files of a repository were reported as failed downloads (#568)
    if (!(file.exists(dest) && file.size(dest) > 0)) {
      if (!isTRUE(as.numeric(expected_bytes) == 0)) return("empty response")
      if (!file.exists(dest)) file.create(dest)
    }
    if (!file.rename(dest, final)) return("could not move the download into place")
    NA_character_
  }, error = function(e) {
    # Read before the file goes: the response body was written to `dest`.
    guestbook <- if (inherits(e, "httr2_http_400") && !is.null(e$resp))
      .dataverse_guestbook_hint(e$resp) else ""
    if (file.exists(dest)) unlink(dest)
    # A file the listing says is empty needs nothing from the host: GitHub
    # answered "HTTP 501 Not Implemented" for three empty data/*/.dummy files of
    # pgcorpus/gutenberg, which then had no location, and the scripts that write
    # into their folders stopped (10.1002/pan3.10256; #575, item 5)
    if (inherits(e, "httr2_http") && isTRUE(as.numeric(expected_bytes) == 0) &&
        isTRUE(file.create(final))) return(NA_character_)
    # A 429 caught here (rather than retried away) means .storage_is_transient
    # -- via the skip_on_api_limit factory -- declared it non-transient, i.e.
    # gave up specifically because the bucket is confirmed exhausted. e$resp
    # is httr2's own attached response for an httr2_http_* condition.
    if (isTRUE(skip_on_api_limit) && inherits(e, "httr2_http_429") &&
        !is.null(e$resp) && !is.na(.rate_limit_wait(e$resp))) {
      return(paste0("API rate limit exhausted: ", conditionMessage(e)))
    }
    hint <- if (inherits(e, "httr2_http_401") && !is.null(e$resp))
      .dryad_401_hint(url, httr2::resp_status(e$resp)) else ""
    paste0(conditionMessage(e), hint, guestbook)
  })
}

# A Dataverse depositor can ask people to fill in a form (a guestbook) before
# downloading. The listing does not say so; the host answers 400 with this
# message (verified live 2026-10-31, Harvard Dataverse datafile 3670464). The
# form asks for a person's details, so metacheck does not submit it.
.dataverse_guestbook_hint <- function(resp) {
  txt <- tryCatch(httr2::resp_body_string(resp), error = \(e) "")
  if (grepl("Guestbook response", txt, fixed = TRUE))
    " (the depositor requires a guestbook form to be filled in before download)"
  else ""
}

# Download several files in parallel, with no proactive throttle. Only used for
# hosts verified not to need one: OSF's `download_url` and Zenodo's file `self`
# links both resolve (after a redirect through the host's own API) to
# pre-signed URLs on a cloud storage backend (OSF: Google Cloud Storage, Oracle Cloud since 2026-10, #508; the
# redirect is per-file, so there is no shared per-host bottleneck the way
# api.osf.io or Waterbutler's own listing endpoints have). A live burst of 23
# concurrent OSF download_url requests returned all-200 with no rate-limit
# headers surfacing at all (checked 2026-08-08), consistent with a CDN-backed
# signed-URL design rather than a per-client-limited API. Unlike
# `.download_one()`, this does NOT throttle -- do not route an unverified host
# through this path; `.download_one()`'s per-host throttle remains the default
# for everything else (e.g. ResearchBox), for exactly the reason its own
# comment gives.
#
# `expected_size` (optional, bytes, NA for "unknown"): a concurrent-download
# burst was observed once (2026-08-08) to leave a small number of files short
# of their reported size while still returning HTTP 200 (a partial write that
# passes a bare `size > 0` check) -- likely a dropped connection mid-transfer
# under parallel load, not seen when the same files were fetched again
# immediately after. Checking against the size OSF/Zenodo already reported in
# their file listing catches this as a retriable failure instead of silently
# keeping a truncated file.
#
# Returns a character vector the same length as `urls`, NA_character_ for a
# success and an error description for a failure -- same contract as
# `.download_one()`, so callers can loop over the result identically.
#
# skip_on_api_limit: see download_repo_files()'s own parameter of the same
# name. A 429 given up on because of it is reported with the same
# "API rate limit exhausted: " prefix .download_one() uses (see there for
# why: a fixed, greppable string a caller can filter on to know a plain
# re-run after the host's quota resets is expected to succeed).
.download_many_parallel <- function(urls, dests, expected_size = NA_real_,
                                    .retried = FALSE, skip_on_api_limit = FALSE) {
  # a space or other character an address may not hold, encoded (#667);
  # a file on disk is left as it is
  urls <- .url_encoded(urls)
  if (length(urls) == 0) return(character(0))
  # Each file is written to "<dest>.part" and renamed when complete, as in
  # .download_one() (U75, U203).
  final <- dests
  dests <- paste0(final, ".part")
  on.exit(unlink(dests[file.exists(dests)]), add = TRUE)

  expected_size <- rep_len(as.numeric(expected_size), length(urls))
  for (d in dests) dir.create(dirname(d), showWarnings = FALSE, recursive = TRUE)

  # Check known per-host rate limits upfront before issuing parallel requests
  # (D68): when skip_on_api_limit is active, skip known rate-limited hosts
  # immediately without wasting requests; otherwise wait out the reset once.
  rl_skipped <- rep(FALSE, length(urls))
  for (i in seq_along(urls)) {
    if (!.wait_out_known_rate_limit(urls[i], skip_on_api_limit)) {
      rl_skipped[i] <- TRUE
    }
  }

  # req_timeout() per request (same size-scaled floor .download_one() and the
  # zip path use): without it, req_perform_parallel() below blocks on
  # whichever request stalls, same failure mode as .download_one() before its
  # own fix -- for a PARALLEL batch this is worse, since one stalled
  # connection holds up every other request in the batch too, not just itself.
  reqs <- lapply(seq_along(urls), \(i) {
    if (rl_skipped[i]) return(NULL)
    tryCatch({
      httr2::request(urls[i]) |>
        .auth_for_url() |>
        httr2::req_timeout(.zip_timeout_for_size(60, expected_size[i])) |>
        .http_req_retry(skip_on_api_limit = skip_on_api_limit) |>
        httr2::req_error(is_error = \(resp) FALSE)
    }, error = \(e) NULL)
  })

  valid <- !vapply(reqs, is.null, logical(1))
  resps <- vector("list", length(urls))
  if (any(valid)) {
    resps[valid] <- .http_perform_parallel(reqs[valid], paths = dests[valid],
                                           on_error = "continue", progress = FALSE)
  }

  errs <- vapply(seq_along(urls), \(i) {
    if (rl_skipped[i]) return("API rate limit exhausted: known rate-limited host, skip_on_api_limit")
    if (!valid[i]) return("bad URL")
    r <- resps[[i]]
    if (inherits(r, "error")) {
      # req_perform*(path = ...) can create an empty/partial file at the
      # destination before the request itself fails (observed for a broken
      # file:// URL); .download_one() cleans this up on its own error branch,
      # do the same here so a failed row isn't mistaken for a successful one
      # by any caller that only checks file.exists().
      if (file.exists(dests[i])) unlink(dests[i])
      return(conditionMessage(r))
    }
    sc <- httr2::resp_status(r)
    # A file:// URL has no real HTTP status line -- httr2 reports 0 for it,
    # not an error, matching .download_one()'s tolerance (it never inspects
    # status for a local read, only whether the destination ended up
    # non-empty). Real HTTP failures (4xx/5xx) still get caught below.
    if (!sc %in% c(200, 0)) {
      if (file.exists(dests[i])) unlink(dests[i])
      # a file the listing says is empty needs nothing from the host (#575, item 5;
      # see .download_one())
      if (isTRUE(expected_size[i] == 0) && isTRUE(file.create(dests[i]))) return(NA_character_)
      if (isTRUE(skip_on_api_limit) && sc == 429L && !is.na(.rate_limit_wait(r)))
        return(paste0("API rate limit exhausted: HTTP ", sc))
      return(paste0(sprintf("HTTP %d", sc), .dryad_401_hint(urls[i], sc)))
    }
    if (!file.exists(dests[i]) || file.size(dests[i]) == 0) {
      # httptest2's mock-API mode returns the response object in memory but
      # does not honour req_perform*(path = ...) streaming, so a real HTTP 200
      # with a real body still leaves no file on disk under mocking. Recover
      # by writing the already-fetched body directly; a genuine empty response
      # has no body either, so this still reports "empty response" for that
      # case (checked below).
      body <- tryCatch(httr2::resp_body_raw(r), error = \(e) raw(0))
      if (length(body) == 0 && isTRUE(expected_size[i] == 0)) {
        # a file the listing says is empty is empty (#568; see .download_one())
        file.create(dests[i])
      } else if (length(body) == 0) {
        if (file.exists(dests[i])) unlink(dests[i])   # no 0-byte file (U75)
        return("empty response")
      } else writeBin(body, dests[i])
    }
    # A sign-in page served in place of the file: the file is private and the
    # request was not authorised. Named as such, because "truncated" sent
    # readers looking for a network fault instead of a missing token.
    if (.is_login_page(dests[i], expected_size[i])) {
      unlink(dests[i])
      return("not authorised (the OSF returned a sign-in page; see ?osf_pat)")
    }
    exp <- expected_size[i]
    if (!is.na(exp) && exp > 0) {
      got <- file.size(dests[i])
      # `got` is NA when the file is not there at all, which is a failed
      # download rather than a truncated one; saying "truncated (NA of ...)"
      # described the symptom in a way that hid the cause.
      if (is.na(got)) {
        return("download failed (nothing was written)")
      }
      if (got != exp) {
        unlink(dests[i])
        return(sprintf("truncated (%.0f of %.0f bytes)", got, exp))
      }
    }
    NA_character_
  }, character(1))

  # One retry pass for size-mismatch/truncation only -- transient under a
  # parallel burst, not worth retrying an outright HTTP error or bad URL.
  # .retried stops this at one pass: an `expected_size` that is simply wrong
  # (as opposed to a genuinely truncated transfer) would otherwise recurse
  # forever, since every attempt reports the same "mismatch".
  for (i in which(is.na(errs)))
    if (!file.rename(dests[i], final[i])) errs[i] <- "could not move the download into place"

  retry <- if (.retried) integer(0) else which(!is.na(errs) & startsWith(errs, "truncated ("))
  if (length(retry) > 0) {
    retry_errs <- .download_many_parallel(urls[retry], final[retry], expected_size[retry],
                                          .retried = TRUE, skip_on_api_limit = skip_on_api_limit)
    errs[retry] <- retry_errs
  }

  errs
}

# Download a repository as a single zip archive and extract only the requested
# files into the shared cache. Used instead of N individual file downloads for
# OSF (Waterbutler zip) and GitHub (API zipball).
#
# strip_dir: strip the first path component of each zip entry, because GitHub
#   zipball prepends "owner-repo-sha/" to every path; OSF waterbutler does not.
# req_func:  request configurator (.osf_headers or .github_config).
# max_bytes: hard cap enforced DURING the download itself (bytes; Inf = no
#   cap), not just a pre-flight Content-Length check. Needed because a
#   pre-flight size check can be wrong or entirely unavailable -- e.g. Dryad's
#   bulk-download endpoint never reports Content-Length (verified live
#   2026-08-30: HEAD 403s, GET is chunked with no length header), so its
#   gate upstream can only ever pass an ESTIMATE, not a confirmed size. Issue
#   #366 documented exactly this failure mode on OSF: a single failed text
#   file triggered a whole-repo zip fallback that pulled 2.47GB before timing
#   out, because the only protection was req_timeout(), which bounds wall-clock
#   time, not bytes -- a fast connection can pull many GB inside any
#   reasonable timeout. Streaming with req_perform_stream() and aborting once
#   the cap is crossed bounds the actual resource that matters (bytes), and
#   works even when no upstream size estimate exists at all.
#
# Returns `files` with file_location filled for successfully extracted rows.
# A row this fails to fill is left for the caller's file-by-file fallback to
# retry -- see skip_on_api_limit below for what that fallback then reports.
#
# skip_on_api_limit: see download_repo_files()'s own parameter of the same
# name. When FALSE (default), a confirmed-exhausted 429 here gets exactly
# ONE wait-and-retry (see the loop below); when TRUE, it gives up on the zip
# immediately without waiting at all, same as the per-file paths -- either
# way, whatever rows are still missing after this function returns fall
# through to download_repo_files()'s own file-by-file fallback, which is
# where skip_on_api_limit's "API rate limit exhausted: " message actually
# gets recorded (this function does not track per-file failures itself; it
# only fills what it can and leaves the rest for that fallback to report).
#' Scale a zip download timeout up for a large expected transfer
#'
#' A fixed `timeout_s` is either needlessly short for a large,
#' genuinely-slow-but-healthy archive or needlessly long for a small one
#' that has actually stalled -- confirmed live (a real ~65MB OSF zip
#' transferred at ~2.2MB/s before the underlying connection stalled
#' entirely, so a fixed 120s timeout would have both accepted that same
#' rate as fine for a small archive AND cut off a large, merely-slow one at
#' the same wall-clock point). `expected_bytes` (the sum of the selected
#' files' own sizes -- the same estimate every zip-download call site
#' already computes to decide whether the zip is worth taking over
#' file-by-file) is scaled at a conservative floor of 200KB/s -- slower
#' than every real transfer observed so far (Zenodo, Dryad, OSF all
#' measured well above 1MB/s when healthy) but fast enough not to fail a
#' large, honestly slow connection.
#'
#' @param timeout_s the caller's own timeout, in seconds -- a floor, never
#'   reduced: a small archive still gets at least this many seconds even
#'   when the size-derived value would be shorter
#' @param expected_bytes the expected transfer size in bytes, or `NA` when
#'   unknown (in which case `timeout_s` is returned unchanged)
#' @param min_bytes_per_s the conservative transfer-rate floor used to
#'   derive a timeout from `expected_bytes`
#' @param expected_files the number of files in the archive, or `NA` when
#'   unknown. The OSF builds its zips file by file, and sent zips of many
#'   small files at about 0.3 to 0.4 seconds per file (612 files, 8.5 MB in
#'   178 s; 458 files, 9.8 MB in 190 s; #679), far below the byte rate
#' @param s_per_file the seconds allowed per file in the archive
#'
#' @returns the timeout to actually use, in seconds
#' @keywords internal
.zip_timeout_for_size <- function(timeout_s, expected_bytes = NA_real_,
                                  min_bytes_per_s = 200 * 1024,
                                  expected_files = NA_real_, s_per_file = 0.4) {
  bytes_s <- if (is.na(expected_bytes) || expected_bytes <= 0) 0 else expected_bytes / min_bytes_per_s
  files_s <- if (is.na(expected_files) || expected_files <= 0) 0 else expected_files * s_per_file
  max(timeout_s, bytes_s + files_s)
}

.download_zip_to_cache <- function(files, row_idx, zip_url,
                                   strip_dir = FALSE,
                                   req_func = identity,
                                   timeout_s = 120,
                                   max_bytes = Inf,
                                   skip_on_api_limit = FALSE,
                                   expected_bytes = NA_real_,
                                   rel_paths = NULL,
                                   expected_files = NA_real_) {
  # rel_paths: each row's path inside the archive, one per row_idx, when it is
  # not the row's file_path (a GitHub repository behind an OSF project, whose
  # path is read from the file's address, #675)
  # a space or other character an address may not hold, encoded (#667);
  # a file on disk is left as it is
  zip_url <- .url_encoded(zip_url)
  zip_tmp <- tempfile(fileext = ".zip")
  on.exit(unlink(zip_tmp), add = TRUE)

  timeout_s <- .zip_timeout_for_size(timeout_s, expected_bytes, expected_files = expected_files)

  # One connection attempt, then (if it was rate-limited AND
  # skip_on_api_limit is FALSE) ONE retry after waiting for the host's own
  # stated reset -- not a general retry loop (see the streaming-corruption
  # note below, still accurate for repeated attempts), but a single
  # rate-limit-aware retry is safe: nothing has been written to `con` yet at
  # this point, so there is no partial-write risk the way a mid-stream retry
  # would have.
  resp <- NULL
  conn_err <- NULL
  for (attempt in 1:2) {
    req <- httr2::request(zip_url) |>
      req_func() |>
      httr2::req_error(is_error = \(r) FALSE)
    # blocking = FALSE: see the read loop below (confirmed live, issue #382's
    # own successor) -- a BLOCKING connection's resp_stream_raw() can itself
    # hang indefinitely on a single stalled read (observed live: a real OSF
    # Waterbutler zip download stalled mid-stream with the underlying TCP
    # connection sitting in CLOSE_WAIT -- the remote had already closed its
    # side, but the blocking read never returned to let the loop's own
    # deadline check run again), which defeats the `deadline`/timeout_s
    # check entirely: that check only runs BETWEEN reads, never during one.
    attempt_resp <- tryCatch(httr2::req_perform_connection(req, blocking = FALSE),
                             error = \(e) e)
    if (inherits(attempt_resp, "error")) {
      conn_err <- attempt_resp
      break
    }

    # A 429 never reaches the streaming loop below: its body is a short
    # error page/JSON, not archive bytes, and treating that as "downloaded
    # 37 bytes successfully" would go on to fail unzip() with a confusing
    # "not a zip file" error instead of a clear rate-limit one. Confirmed
    # live 2026-08-31 that Dryad's bulk-download endpoint DOES send the same
    # RateLimit-* headers on this path as its per-file endpoint.
    if (httr2::resp_status(attempt_resp) == 429L) {
      wait <- .rate_limit_wait(attempt_resp)
      # Read the host before close() -- parsing resp_url() needs the
      # response's own request URL, which may not survive closing the
      # connection.
      host <- tryCatch(httr2::url_parse(httr2::resp_url(attempt_resp))$hostname,
                       error = \(e) NULL)
      close(attempt_resp)
      if (!isTRUE(skip_on_api_limit) && attempt == 1 && !is.na(wait) && wait > 0) {
        .announce_rate_limit_wait(wait, host = host)
        Sys.sleep(wait)
        next
      }
      return(files)  # rate-limited with no usable wait, skip_on_api_limit, or already retried once
    }
    resp <- attempt_resp
    break
  }
  if (is.null(resp)) {
    if (!is.null(conn_err))
      message(sprintf("Zip download failed (%s): %s", zip_url, conditionMessage(conn_err)))
    return(files)
  }

  dl_err <- tryCatch({
    on.exit(close(resp), add = TRUE)

    con <- file(zip_tmp, open = "wb")
    written <- 0
    over_cap <- FALSE
    timed_out <- FALSE
    deadline <- Sys.time() + timeout_s
    repeat {
      if (Sys.time() > deadline) {
        timed_out <- TRUE
        break
      }
      chunk <- httr2::resp_stream_raw(resp, kb = 512)
      if (length(chunk) == 0) {
        if (httr2::resp_stream_is_complete(resp)) break
        # Non-blocking connection (see req_perform_connection() call above):
        # an empty chunk here means "no data available yet", not
        # end-of-stream, so a brief sleep avoids busy-looping the CPU while
        # still returning control to the deadline check every iteration --
        # unlike the old blocking connection, where this same "keep reading"
        # intent relied on resp_stream_raw() itself blocking until data
        # arrived, which is exactly what let a stalled read defeat the
        # deadline entirely.
        Sys.sleep(0.1)
        next
      }
      writeBin(chunk, con)
      written <- written + length(chunk)
      if (is.finite(max_bytes) && written > max_bytes) {
        over_cap <- TRUE
        break
      }
    }
    close(con)

    if (isTRUE(over_cap)) {
      sprintf("archive exceeded the %s MB cap during download and was aborted",
              .cap_num(round(max_bytes / (1024 * 1024))))
    } else if (isTRUE(timed_out)) {
      # whole seconds: %d with a fractional timeout failed, and its own error
      # ("invalid format '%d'") was reported instead (U73)
      sprintf("archive download exceeded the %ds timeout", as.integer(ceiling(timeout_s)))
    } else if (!file.exists(zip_tmp) || file.size(zip_tmp) == 0) {
      "empty response"
    } else {
      NA_character_
    }
  }, error = \(e) conditionMessage(e))

  if (!is.na(dl_err)) {
    message(sprintf("Zip download failed (%s): %s", zip_url, dl_err))
    return(files)
  }

  # names in valid UTF-8: a name stored in the old DOS characters stopped
  # gsub() below, and could not match the listed path (see .unzip_list())
  entries <- .unzip_list(zip_tmp)
  if (is.null(entries) || nrow(entries) == 0) return(files)

  zip_entries  <- entries$Name
  zip_entries  <- zip_entries[!grepl("/$", zip_entries)]   # drop dir entries
  lookup_paths <- if (strip_dir) sub("^[^/]*/", "", zip_entries)
                  else zip_entries
  lookup_paths <- gsub("\\\\", "/", lookup_paths)
  lookup_paths <- gsub("^/+",  "",  lookup_paths)

  # without a file_path column the paths were empty, nothing matched, and
  # the archive was downloaded for nothing (U73)
  rel <- if (length(rel_paths) == length(row_idx)) rel_paths
         else (files$file_path %||% files$file_name)[row_idx]
  empty_rel <- is.na(rel) | !nzchar(rel %||% "")
  rel[empty_rel] <- files$file_name[row_idx][empty_rel]
  rel <- gsub("\\\\", "/", rel)
  rel <- gsub("^/+",  "",  rel)

  # every row looked up at once: one row at a time took 46 seconds for an
  # archive of 50,000 files
  matched_entry <- zip_entries[match(rel, lookup_paths)]

  to_extract <- matched_entry[!is.na(matched_entry)]
  if (length(to_extract) == 0) return(files)

  extract_dir <- tempfile(pattern = "repo-zip-")
  dir.create(extract_dir)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)
  # a member stored under the old DOS characters is taken out by its position
  # (.unzip_all()); one that cannot be unpacked at all is named here, and its
  # row is left for the file-by-file download
  unpacked <- .unzip_all(zip_tmp, extract_dir, files = unique(to_extract))
  if (is.null(unpacked)) return(files)
  note <- .unzip_failed_note(unpacked, zip_url)
  if (!is.null(note)) message(note, " (downloaded file by file instead)")

  src_of <- unpacked$path[match(matched_entry, unpacked$name)]
  # an empty member is an empty file, as the archive itself states (#575, item 5)
  empty_of <- entries$Length[match(matched_entry, entries$Name)] %in% 0
  for (j in which(!is.na(matched_entry) & !is.na(src_of))) {
    src <- src_of[j]
    dest <- files$.cache_path[row_idx[j]]
    empty_member <- empty_of[j]
    if (file.exists(src) && (file.size(src) > 0 || empty_member)) {
      dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
      if (.copy_into_place(src, dest))
        files$file_location[row_idx[j]] <- dest
    }
  }

  files
}

# Many files of a GitHub or GitLab repository that is not fetched as one
# archive, by one request with git. One request per file is about one file a
# second: of the 10,000 files wanted from github.com/schminin/Ebola_data_Codex
# (medrxiv 2026.12.22.26371140v1), too large for one archive, the time limit
# left out most, while git sent them in under 20 seconds. Git first gets the
# newest version of the repository without the content of any file
# (`--filter=blob:none`), then the content of the wanted files, at most
# `part_bytes` at a time so that what arrived is kept when the time is up.
# `rel_paths` are the paths of the rows `row_idx` in the repository, `branch`
# the branch (NULL for the default one), `header` a header with a key, and
# `seconds()` the time left. Gives `files` with the location of each file that
# arrived with its listed size; the others are left for the file-by-file
# download, as all are when git is not installed or fails.
# The repository's own settings are not followed: nothing in it is run, no
# line endings are converted, no Git LFS file or submodule is fetched (as with
# a file's raw address). The files are written under temporary names, so a name
# this computer does not allow, or two names that differ only in capitals,
# cause no mistake.
.git_download_min <- 50L   # as in .archive_worth_it()
.git_available <- function() {
  isTRUE(getOption("metacheck.use_git", TRUE)) && nzchar(Sys.which("git")) &&
    requireNamespace("processx", quietly = TRUE)
}
.download_git_to_cache <- function(files, row_idx, git_url, rel_paths, branch = NULL,
                                   header = NULL, timeout_s = 120, seconds = function() Inf,
                                   part_bytes = 100 * 1024^2, protocol = "https") {
  dir <- tempfile("repo-git-")
  dir.create(dir)
  # (git makes its files read-only, which Windows deletes only with `force`)
  on.exit(unlink(dir, recursive = TRUE, force = TRUE), add = TRUE)
  settings <- c(core.longpaths = "true", core.symlinks = "false", core.autocrlf = "false",
                core.hooksPath = file.path(dir, "none"), credential.helper = "",
                gc.auto = "0", maintenance.auto = "false", advice.detachedHead = "false")
  # a key goes in the environment, as other users can read a program's
  # arguments, and only to the host of the repository
  if (!is.null(header)) settings[[sprintf("http.%s/.extraHeader", sub("^(https?://[^/]+)/.*$", "\\1", git_url))]] <- header
  env <- c("current", GIT_TERMINAL_PROMPT = "0", GCM_INTERACTIVE = "never", GIT_LFS_SKIP_SMUDGE = "1",
           GIT_ALLOW_PROTOCOL = protocol, GIT_CONFIG_COUNT = as.character(length(settings)),
           stats::setNames(names(settings), paste0("GIT_CONFIG_KEY_", seq_along(settings) - 1L)),
           stats::setNames(unname(settings), paste0("GIT_CONFIG_VALUE_", seq_along(settings) - 1L)))
  repo_dir <- file.path(dir, "r")
  out <- file.path(dir, "out")
  # stops with git's own message when git fails
  git <- function(args, wd = repo_dir, stdin = NULL, bytes = 0) {
    limit <- min(.zip_timeout_for_size(timeout_s, bytes), seconds())
    if (limit <= 0) stop("no time left", call. = FALSE)
    res <- processx::run("git", args, wd = wd, env = env, stdin = stdin, stdout = out,
                         error_on_status = FALSE, timeout = limit, cleanup_tree = TRUE)
    if (isTRUE(res$timeout)) stop(sprintf("git took longer than %d seconds", as.integer(ceiling(limit))), call. = FALSE)
    if (!identical(res$status, 0L))
      stop(utils::tail(c("git failed", grep("\\S", strsplit(res$stderr %||% "", "\r?\n")[[1]], value = TRUE)), 1),
           call. = FALSE)
    invisible(NULL)
  }
  # texts git separates with a zero byte, as names can hold any other character
  read_out <- function() {
    b <- readBin(out, "raw", file.size(out))
    b[b == as.raw(0)] <- as.raw(1)
    x <- strsplit(rawToChar(b), "\001", fixed = TRUE, useBytes = TRUE)[[1]]
    Encoding(x) <- "UTF-8"
    x
  }
  write_in <- function(x, end) {
    f <- file.path(dir, "in")
    writeBin(unlist(lapply(enc2utf8(x), function(t) c(charToRaw(t), end))), f)
    f
  }
  err <- tryCatch({
    git(c("clone", "--quiet", "--depth", "1", "--filter=blob:none", "--no-checkout", "--no-tags",
          "--single-branch", "--template=", if (!is.null(branch)) c("--branch", branch),
          "--", git_url, repo_dir), wd = dir)
    info <- file.path(repo_dir, ".git", "info")
    dir.create(info, showWarnings = FALSE)
    writeLines("* -text -ident !eol !filter !working-tree-encoding", file.path(info, "attributes"))
    git(c("ls-tree", "-r", "-z", "HEAD"))
    tree <- read_out()
    path <- sub("^[^\t]*\t", "", tree)
    # "100644 blob <id>\t<path>"; not a symbolic link (120000) or submodule
    is_file <- grepl("^100[0-7]{3} blob ", tree)
    rel <- gsub("^/+", "", gsub("\\\\", "/", enc2utf8(rel_paths)))
    at <- match(rel, ifelse(is_file, path, NA_character_), incomparables = NA)
    todo <- which(!is.na(at))
    if (!length(todo)) stop("none of the files are in the repository", call. = FALSE)
    id <- sub("^[0-9]+ blob ([0-9a-f]+)\t.*$", "\\1", tree[at])
    size <- as.numeric(files$file_size[row_idx])
    size[is.na(size)] <- 0
    git(c("read-tree", "HEAD"))
    for (part in split(todo, cumsum(size[todo]) %/% part_bytes)) {
      git(c("-c", "fetch.negotiationAlgorithm=noop", "fetch", "--quiet", "origin", "--no-tags",
            "--no-write-fetch-head", "--recurse-submodules=no", "--filter=blob:none", "--stdin"),
          stdin = write_in(unique(id[part]), as.raw(10)), bytes = sum(size[part]))
      # prints "<temporary name>\t<path>" for each file
      git(c("checkout-index", "--temp", "-z", "--stdin"),
          stdin = write_in(unique(rel[part]), as.raw(0)), bytes = sum(size[part]))
      made <- read_out()
      src <- file.path(repo_dir, sub("\t.*$", "", made))[match(rel[part], sub("^[^\t]*\t", "", made))]
      listed <- as.numeric(files$file_size[row_idx[part]])
      ok <- !is.na(src) & file.exists(src) & (is.na(listed) | file.size(src) == listed)
      # moved, which is faster than copying thousands of files; two rows can be
      # the same file, whose second row copies the first
      dest <- files$.cache_path[row_idx[part]]
      for (folder in unique(dirname(dest[ok]))) dir.create(folder, showWarnings = FALSE, recursive = TRUE)
      again <- ok & duplicated(src)
      new <- ok & !again
      half <- paste0(dest, ".part")
      new[new] <- suppressWarnings(file.rename(src[new], half[new]))
      new[new] <- suppressWarnings(file.rename(half[new], dest[new]))
      for (k in which(ok & !new)) {
        from <- if (again[k]) dest[match(src[k], src)] else src[k]
        new[k] <- file.exists(from) && (identical(from, dest[k]) || .copy_into_place(from, dest[k]))
      }
      files$file_location[row_idx[part[new]]] <- dest[new]
      unlink(src[!is.na(src) & !new], force = TRUE)
    }
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(err)) message(sprintf("Download with git failed (%s): %s", git_url, sub("\n.*", "", err)))
  files
}

# Where git gets the repository a file is in, for rows of `files` from GitHub
# or GitLab: list(url, branch, header, path), or NULL for any other host.
# A key is sent as git expects it, as the password of a fixed user name.
.git_source <- function(files, idx) {
  repo <- files$repo_url[idx[1]] %||% ""
  path <- as.character((files$file_path %||% files$file_name)[idx])
  basic <- function(user, key) {
    if (!nzchar(key %||% "")) return(NULL)
    # (base64_enc() breaks a long text into lines, which GitHub answers with 400)
    paste("Authorization: Basic", gsub("\\s", "", jsonlite::base64_enc(charToRaw(paste0(user, ":", key)))))
  }
  if (.url_host_is(sub("^(?!https?://)", "https://", repo, perl = TRUE), "gitlab.com")) {
    name <- tryCatch(.gitlab_repo_path(repo), error = \(e) NULL)
    if (is.null(name)) return(NULL)
    key <- tryCatch(.key_use("gitlab", check = .gitlab_key_check), error = \(e) "")
    return(list(url = sprintf("https://gitlab.com/%s.git", name), branch = NULL,
                header = basic("oauth2", key), path = path))
  }
  # the address of each file names the repository, also of one behind an OSF
  # project; such a file's path is the one in its address
  raw <- .github_raw_parts(files$file_url[idx])
  own <- .url_host_is(sub("^(?!https?://)", "https://", repo, perl = TRUE), "github.com")
  name <- if (own) tryCatch(.github_repo_name(repo), error = \(e) NULL) else raw$repo[1]
  if (is.null(name) || is.na(name)) return(NULL)
  key <- tryCatch(.key_use("github", check = .github_key_check), error = \(e) "")
  list(url = sprintf("https://github.com/%s.git", name), branch = if (!own) raw$ref[1],
       header = basic("x-access-token", key), path = if (own) path else raw$path)
}

# Copy `src` to `dest` through "<dest>.part", so an interrupted copy leaves no
# partial file at `dest` for the next run to reuse as complete (U203).
.copy_into_place <- function(src, dest) {
  part <- paste0(dest, ".part")
  ok <- isTRUE(file.copy(src, part, overwrite = TRUE)) && isTRUE(file.rename(part, dest))
  if (!ok && file.exists(part)) unlink(part)
  ok
}


# Whether the modules of this check will run the repository's code
# (reproducibility_check with execute = TRUE). report_module_run() and
# reproducibility_check() set the option for the duration of the check, so the
# first module that downloads (code_check, then data_check) fetches what a run
# needs in the same call, and no module asks a host for the same repository
# twice (#568). A whole-repository archive (GitHub, GitLab, Dryad) was downloaded
# once by code_check and again by data_check.
.download_for_run <- function() isTRUE(getOption("metacheck.download_for_run"))

# ── A time limit for downloading from one repository (#839, #890) ───────────
# The budget of download_repo_files() counts bytes only, and thousands of
# small files cost next to nothing in bytes but a request each: checks of
# deposits with thousands of files ran until the computer that started them
# stopped the whole check, and the report was lost (an OSF zip of 49,669
# members took 87 minutes by byte range, a GitHub repository of 9,929 files
# 120 minutes one file per request). options(metacheck.max_download_time)
# gives the minutes that may be spent on requests for the files of one
# repository within one run (15 by default; Inf for no limit). When they
# are used up, the files not yet fetched are left out and reported with that
# reason, as the files over the byte budget are, and the check goes on with
# the files it has. A request that is under way is not cut short.
# All repositories of one paper together get .download_paper_factor times
# that: three large repositories each used their own 14 minutes, and the
# check was stopped from outside at 70 (medRxiv 2026.12.22.26371140v1).
.download_paper_factor <- 2
.download_time_limit <- function() {
  minutes <- suppressWarnings(as.numeric(getOption("metacheck.max_download_time", 15)))
  if (length(minutes) != 1L || is.na(minutes) || minutes < 0) minutes <- 15
  minutes * 60
}

# The same for reading: the minutes data_check may spend reading the data
# files of one paper (options(metacheck.max_read_time), 15 by default; Inf
# for no limit). Four checks of deposits with 974 to 9,841 data files were
# stopped from outside at the end of that loop (#839); the files not read by
# then are named in the report, and the check goes on with the others.
.read_time_limit <- function() {
  minutes <- suppressWarnings(as.numeric(getOption("metacheck.max_read_time", 15)))
  if (length(minutes) != 1L || is.na(minutes) || minutes < 0) minutes <- 15
  minutes * 60
}

# The seconds spent per repository: kept for the run (report_module_run() or
# a top-level module_run(), see session.R), so that the checks of one run
# share the limit as they share the byte budget; without a run, for one call.
.download_clock <- function() {
  sess <- .mc_session_env$current
  if (is.null(sess)) return(new.env(parent = emptyenv()))
  if (is.null(sess$download_time)) sess$download_time <- new.env(parent = emptyenv())
  sess$download_time
}

# What .zip_fetch_members() records for a member it did not ask for because
# its deadline had passed
.download_time_error <- "the time for downloading was used up"

# The order in which files are fetched one by one when there are many, so
# that what the time limit leaves out is what the checks need least: code,
# readmes and codebooks first, then tables of data, then the rest. The order
# within each kind is kept (smallest first).
.download_priority <- function(files) {
  if (is.null(files) || !nrow(files)) return(integer(0))
  name <- as.character(files$file_name %||% basename(files$file_path))
  path <- as.character(files$file_path %||% name)
  type <- tryCatch(data_classify_files(name, path, group = files$repo_url),
                   error = function(e) rep(NA_character_, length(name)))
  ext <- tolower(tools::file_ext(name))
  first <- type %in% c("code", "output") | !is.na(code_lang(name)) |
    (type %in% "documentation" & .data_doc_role(name) %in% c("codebook", "readme"))
  second <- type %in% "data" & data_format(ext) %in% "tabular"
  unname(ifelse(first, 1L, ifelse(second, 2L, 3L)))
}

# Images, sound, video and documents, by the extension of their names: the
# files that are not stored unless the code reads them (repo_files_to_store()),
# and that a folder named in the code does not bring in (.repro_named_files()).
.media_file_re <- paste0("\\.(png|jpe?g|gif|bmp|svg|eps|ps|ico|webp|heic|",
                         "wav|mp3|flac|ogg|m4a|aac|mp4|avi|mov|mkv|wmv|webm|",
                         "pdf|docx?|pptx?|odt|odp|key|pages)$")

# The files of a listing to download first when the code will be run. From a
# repository that download_repo_files() fetches as one archive (GitHub, GitLab,
# Dryad, within the size limit of .archive_size_refusal()): every file, as its
# bytes arrive anyway (#568). From any other, where each file is a request of
# its own: only the files the checks download themselves (.check_download_kinds())
# and settings files (.settings_file_re). What else the code names, by file,
# extension or folder, reproducibility_check() fetches before the run
# (.repro_named_files()), and a file a script then looks for in vain after it
# (.repro_fetch_unopened()). Every file but images, sound, video and documents
# was asked for before: of two GitHub repositories too large for one archive
# that was 3,516 MB in 19,076 files, mostly logs of language models, where the
# checks need 168 MB in 7,417 (medRxiv 2026.12.22.26371140v1). renv's own
# library and folders of installed software such as node_modules are left out,
# as in code_check (#920). The size limits of download_repo_files() still apply.
#
# With `sampled = TRUE`, the tables of a group of similar files (one per
# participant, say) are not asked for: data_check looks at three of them first,
# and fetches the others only when these differ (.data_sample_similar(), #864).
# Asked for here, they were all fetched before it looked. A script gets the
# files it names before the run, as above. Not for a repository that is
# fetched as one archive, which brings them anyway, nor for a settings file, in
# which code_check looks for keys.
.run_download_want <- function(files, max_download_size = 500, sampled = FALSE) {
  if (is.null(files) || !nrow(files)) return(logical(0))
  # a GitHub repository linked to an OSF project is fetched as one archive too,
  # known by its files' addresses (#675)
  repo <- as.character(files$repo_url %||% rep("", nrow(files)))
  # A Dryad dataset by any address download_repo_files() takes it by
  # (.dryad_doi()): papers link Dryad as "doi.org/10.5061/dryad...", which
  # the text "datadryad.org" does not match, so images and documents of such
  # a dataset were left out here although its archive brings them anyway.
  repos <- unique(repo[!is.na(repo)])
  dryad <- repos[vapply(repos, function(r) {
    doi <- tryCatch(.dryad_doi(r), error = \(e) NA_character_)
    length(doi) == 1 && !is.na(doi) && nzchar(doi)
  }, logical(1), USE.NAMES = FALSE)]
  linked_github <- grepl("^https?://raw\\.githubusercontent\\.com/", files$file_url %||% "",
                         ignore.case = TRUE)
  whole_archive <- grepl("github\\.com|gitlab\\.com|datadryad\\.org", repo, ignore.case = TRUE) |
    repo %in% dryad | linked_github
  # too large for one archive: its files are fetched one by one. Without sizes
  # it is not known here, and the archive is not used either.
  key <- paste(repo, linked_github, sep = "\r")
  for (k in unique(key[whole_archive])) {
    rows <- which(key == k)
    size <- .archive_size_estimate(files[rows, , drop = FALSE], repo[rows[1]])
    if (!is.na(size) && !is.na(.archive_size_refusal(size, max_download_size, 1024 * 1024)))
      whole_archive[rows] <- FALSE
  }
  name <- as.character(files$file_name %||% basename(files$file_path))
  settings <- grepl(.settings_file_re, name, ignore.case = TRUE)
  want <- (whole_archive | .check_download_kinds(files) > 0L | settings) &
    !.in_renv_folder(files) & !.in_installed_software_rows(files)
  if (isTRUE(sampled) && .sample_similar_on()) {
    rows <- which(want & !whole_archive & !settings & .is_sampled_kind(files))
    want[rows[.in_similar_group(files, rows)]] <- FALSE
  }
  want
}

# Settings files, by name: a script can need one, and keys are often kept in
# one (.key_scan_repo_files()). Metacheck's file types class most of them as
# materials ("settings.ini", ".env") or as data ("config.json").
.settings_file_re <- paste0(
  "^\\.(env|renviron|rprofile|netrc|npmrc|pypirc|pgpass|git-credentials)([.].+)?$|",
  "[.](env|ini|cfg|conf|config|properties|toml|ya?ml|netrc|pem|ppk)$|",
  "^(config|settings|secrets?|credentials?|api[-_ ]?keys?)([-_.][^.]*)?([.](json|txt|xml))?$|",
  "^id_(rsa|dsa|ecdsa|ed25519)$")

# The files of a listing that count for a repository's download budget: the
# kinds the checks download, judged by name only, so that every check, in any
# order, makes the same choice from the same listing (#699). Code (and the
# output files code_check recovers code from: .spv, .smcl, .out, .html), what
# data_check downloads with download = "data" (tabular data, codebooks and
# readmes, .txt and .iqdat, archives that can be opened) and, when the code
# will run, what the run needs. Without the language-model step of
# data_check: a file it later calls data is downloaded from what is left of
# the budget after these. renv's own folder is left out, as in code_check, and
# so are folders of installed software such as node_modules: in one repository
# of 24,021 files (#920), 19,426 were in such a folder.
#
# The files that count are in three groups, in the order in which .repo_budget()
# chooses them: 1 for code in a language code_check knows (code_lang()),
# readmes and codebooks, 2 for tables of data, the output files code_check
# recovers code from and other code, 3 for the rest; 0 is a file that does not
# count. When only the size decided, thousands of small files used up the
# budget first, and 33 of the 60 notebooks of that repository were left out
# (#920). Output files are not in group 1, unlike in
# .download_priority(): one deposit held 1.9 GB of them, which left room for
# 28 of its 305 tables. Nor is code that no check reads: the JavaScript of that
# repository is 270 MB, and in group 1 it left room for 1,604 of the 3,524
# tables instead of 3,119.
# Kept for the session per listing: download_repo_files() asks for it in each
# call, code_check makes about ten, and sorting repo_from_hell's 10,158
# entries takes 5 seconds.
# `max_download_size` decides which repositories fit in one archive
# (.run_download_want()).
.budget_group_memo <- new.env(parent = emptyenv())
.budget_group <- function(listing, max_download_size = 500) {
  if (is.null(listing) || !nrow(listing)) return(integer(0))
  name <- as.character(listing$file_name %||% basename(listing$file_path))
  path <- as.character(listing$file_path %||% name)
  similar <- as.character(listing$similar_to %||% rep(NA_character_, nrow(listing)))
  key <- digest::digest(list(name, path, as.character(listing$repo_url),
                             as.character(listing$file_url), .download_for_run(), similar,
                             if (.download_for_run()) list(max_download_size, listing$file_size, listing$repo_size)),
                        algo = "sha1")
  if (!is.null(.budget_group_memo[[key]])) return(.budget_group_memo[[key]])
  kinds <- .check_download_kinds(listing)
  # A file taken to be like a sampled one (`similar_to`, #864) is not
  # downloaded, so it does not count: in 9msby_v3 the 714 zips repo_check
  # did not open (recordings, which no check reads; without sampling their
  # files are in the listing in their place) took the room of two tables of
  # 41 and 65 MB. A zip data_check downloads after all, when its own sample
  # disagrees, comes from what is left.
  counted <- kinds > 0L & is.na(similar)
  if (.download_for_run()) counted <- counted | .run_download_want(listing, max_download_size)
  counted <- counted & !.in_renv_folder(listing) & !.in_installed_software_rows(listing)
  group <- unname(ifelse(!counted, 0L, ifelse(kinds > 0L, kinds, 3L)))
  .budget_group_memo[[key]] <- group
  group
}
.budget_counted <- function(listing) .budget_group(listing) > 0L

# The kinds of files the checks download, by name only: the groups 1, 2 and 3
# of .budget_group(), 0 for a file no check downloads
.check_download_kinds <- function(listing) {
  name <- as.character(listing$file_name %||% basename(listing$file_path))
  path <- as.character(listing$file_path %||% name)
  type <- data_classify_files(name, path, group = listing$repo_url)
  ext <- tolower(tools::file_ext(name))
  first <- (!is.na(code_lang(name)) & !type %in% "output") |
    (type %in% "documentation" & .data_doc_role(name) %in% c("codebook", "readme"))
  second <- type %in% c("code", "output") | (type %in% "data" & data_format(ext) %in% "tabular")
  third <- grepl("[.](txt|iqdat|html?)$", name, ignore.case = TRUE) | .is_readable_archive(name)
  unname(ifelse(first, 1L, ifelse(second, 2L, ifelse(third, 3L, 0L))))
}

# The bytes a repository's download folder holds (`dir`, from
# .repo_cache_subdir()): every file, hidden ones included. Files unpacked from
# an archive count at their unpacked size, and a copy of the archive kept
# beside them counts as well, as both are on disk; a member's listed size is
# its unpacked size too (zip_peek()). Leaving out the unpacked files of an
# archive in the folder let osf.io/nugzb hold 61 MB under a 50 MB budget:
# a 7.1 MB zip counted, the 46.8 MB unpacked from it did not (#699).
.repo_disk_bytes <- function(dir) {
  if (!dir.exists(dir)) return(0)
  f <- list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE,
                  no.. = TRUE)
  sum(file.size(f), na.rm = TRUE)
}

# One key per row of a listing, to tell the rows of a repository's choice of
# files (.repo_budget()) from the others.
.budget_row_key <- function(df) {
  n <- nrow(df)
  col <- function(x) as.character(df[[x]] %||% rep(NA_character_, n))
  paste(col("repo_url"), col("file_path"), col("file_name"), col("file_url"),
        col("archive_url"), col("archive_member"), sep = "\r")
}

# Where the members of an archive at `arc` (its URL, or its path on disk) are
# kept in `repo`'s download folder (`member_dest`), and where a whole copy of
# the archive is kept (`arc_path`). See download_repo_files()'s own comment
# on why this is keyed off the archive's address.
.archive_member_paths <- function(arc, repo, cache = FALSE) {
  arc_key <- gsub("^https?://", "", arc)
  arc_key <- gsub("[^A-Za-z0-9._-]+", "_", arc_key)
  # shortened below the repository's folder only, so its budget counts them
  root <- .repo_cache_subdir(repo, cache)
  arc_path <- .safe_write_path(.repo_cache_path(repo, file.path(".archive_members", arc_key),
                                                cache = cache), root = root)
  list(arc_path = arc_path,
       member_dest = .safe_write_path(paste0(arc_path, ".contents"), root = root))
}

# A place on disk that .repo_budget() works out (`make()`), kept under `key`
# for the run (report_module_run() or a top-level module_run(), see
# session.R); without a run it is worked out each time. Each place costs a
# look at its folder and at the full path's length (.safe_write_path()), and
# .repo_budget() asks for the place of every chosen file of a repository in
# every call of download_repo_files(). data_check downloads a sample of each
# group of similar files with a call of its own (#864): for a repository of
# 10,726 files (github.com/JClingo/decanalization) that took over 40 minutes
# of working out the same places, and the computer that ran the check stopped
# it (#839). The places depend only on the repository, the file's path and
# the download folder, which are in the key.
.budget_place <- function(key, make) {
  sess <- .mc_session_env$current
  if (is.null(sess)) return(make())
  if (is.null(sess$budget_places)) sess$budget_places <- new.env(parent = emptyenv())
  place <- sess$budget_places[[key]]
  if (is.null(place)) {
    place <- make()
    sess$budget_places[[key]] <- place
  }
  place
}

# The download budget of one repository (#699): from its full listing
# (`listing`, repo_check()'s table), the files of the kinds the checks
# download (.budget_counted()), with a known size and none over
# `max_file_size`, are chosen until `max_download_size` is reached: code,
# readmes and codebooks first, then tables, then the rest (.budget_group(),
# #920), smallest first within each group. Returns an environment, changed in
# place as files are taken (.budget_take()): `pick` (the keys of the chosen files, .budget_row_key()),
# `reserve` (the bytes of the chosen files not yet on disk), `disk` (the bytes
# the repository's folder holds, .repo_disk_bytes(), plus what was taken
# since) and `cap` (the budget in bytes). A file of the choice may be
# downloaded while the folder stays within the budget; any other file, or
# the files unpacked from an archive, only from what is left after the whole
# choice (.budget_free()), so that no step crowds out a chosen file a later
# step still has to download. Used by download_repo_files() and by
# data_check's unpacking of archives.
.repo_budget <- function(repo, listing, cache = FALSE, max_file_size = 100,
                         max_download_size = 500) {
  mb <- 1024 * 1024
  st <- new.env(parent = emptyenv())
  st$cap <- if (is.finite(max_download_size)) max_download_size * mb else Inf
  L <- if (is.null(listing)) data.frame(repo_url = character(0))
       else listing[listing$repo_url %in% repo, , drop = FALSE]
  n <- nrow(L)
  size <- suppressWarnings(as.numeric(L$file_size %||% rep(NA_real_, n)))
  arc_col <- L$archive_url %||% rep(NA_character_, n)
  mem_col <- L$archive_member %||% rep(NA_character_, n)
  is_mem <- !is.na(arc_col) & nzchar(arc_col) & !is.na(mem_col)
  url_col <- L$file_url %||% rep(NA_character_, n)
  has_target <- (!is.na(url_col) & nzchar(url_col)) | is_mem
  restricted <- (L$file_restricted %||% rep(FALSE, n)) %in% TRUE
  group <- .budget_group(L, max_download_size)
  ok <- has_target & !restricted & !is.na(size) & size <= max_file_size * mb &
    group > 0L
  pick <- logical(n)
  used <- 0
  keys <- .budget_row_key(L)
  for (j in which(ok)[order(group[ok], size[ok], keys[ok])]) {
    if (used + size[j] <= st$cap) {
      pick[j] <- TRUE
      used <- used + size[j]
    }
  }
  # which chosen files are on disk: at their ordinary place, or, for a file
  # inside an archive, in the folder its archive's members are kept in
  rel <- L$file_path %||% L$file_name
  rel <- ifelse(is.na(rel), L$file_name, rel)
  # under the names download_repo_files() stores them by (#700)
  rel <- .case_clash_rename(rep(repo, n), rel)
  storage_col <- L$provider %||% rep(NA_character_, n)
  # Where a chosen file is kept, and where a member of an archive is: the
  # same in every call of a run, so worked out once per run (.budget_place()).
  root <- .repo_cache_subdir(repo, cache)
  picked <- which(pick)
  place <- vapply(picked, function(j)
    .budget_place(paste("file", root, storage_col[j], rel[j], sep = "\r"), function()
      suppressWarnings(.safe_write_path(
        .repo_cache_path(repo, rel[j], cache = cache, storage = storage_col[j]),
        root = root))), character(1))
  # the sizes of all of them in one question to the disk
  on_disk <- (file.size(place) > 0) %in% TRUE
  in_archive <- which(!on_disk & is_mem[picked])
  if (length(in_archive)) {
    member <- vapply(picked[in_archive], function(j)
      .budget_place(paste("member", root, arc_col[j], mem_col[j], sep = "\r"), function()
        .zip_member_target(mem_col[j], .budget_place(paste("archive", root, arc_col[j], sep = "\r"), function()
          .archive_member_paths(arc_col[j], repo, cache)$member_dest))), character(1))
    on_disk[in_archive] <- (file.size(member) > 0) %in% TRUE
  }
  st$pick <- keys[pick]
  st$reserve <- sum(size[pick][!on_disk])
  st$disk <- .repo_disk_bytes(.repo_cache_subdir(repo, cache))
  st
}

# What a file outside the choice of a repository's budget (.repo_budget())
# may still use, in bytes
.budget_free <- function(st) max(st$cap - st$disk - st$reserve, 0)

# Whether a file of `size` bytes may be taken under a repository's budget
# (.repo_budget()), `chosen` if it is one of the choice; if so, it is counted
.budget_take <- function(st, size, chosen = FALSE) {
  if (chosen) {
    if (st$disk + size > st$cap) return(FALSE)
    st$reserve <- max(st$reserve - size, 0)
  } else if (size > .budget_free(st)) {
    return(FALSE)
  }
  st$disk <- st$disk + size
  TRUE
}

#' Download the files listed by `repo_check()`
#'
#' Fetches the bytes for a table of repository files (as produced by
#' `repo_check()`), writing each into a per-session temp directory or a
#' persistent on-disk cache, and fills in `file_location` for every file it
#' successfully retrieves. For Dryad (`stash:download` endpoint), GitHub
#' (zipball) and GitLab (`archive.zip`), a whole-repo archive download is used
#' instead of one HTTP request per file. A GitHub repository linked to an OSF
#' project, and each OSF component's OSF Storage (`?zip=`), are downloaded as
#' one archive when more than 50 of their files, or at least half of them, are
#' wanted and the archive is at most twice the size of the wanted files (the
#' component and the storage's size come from `repo_check()`'s `osf_node`,
#' `storage_size` and `storage_n`). None of these archives reports its
#' size in advance, so the size is estimated from the listed file sizes: an
#' archive with no listed sizes, or an estimate above twice
#' `max_download_size`, is not used, and a download that grows past twice
#' `max_download_size` is stopped. A repo whose archive is not used or fails
#' falls back to file-by-file fetching automatically, as do all other hosts.
#'
#' Two independent size gates apply: `max_file_size` skips oversize files
#' individually (the rest of the repository still downloads); `max_download_size`
#' is a budget per repository, for everything its download folder holds. From
#' the repository's full listing (`repo_listing`, else the rows of `files`),
#' the files of the kinds the checks download (code, tabular data, codebooks
#' and readmes, text files, archives) are chosen, none over `max_file_size`,
#' until the budget is reached: first the code that the checks read, readmes and
#' codebooks, then tabular data, the output files of programs such as SPSS and
#' Stata and other code (such as JavaScript), then the rest, and the smallest
#' first within each of these groups. Files in folders of installed software,
#' such as `node_modules`, are not chosen. The same listing and limits give
#' the same choice in every call, whichever check calls and in whatever
#' order, so code files cannot be crowded out by data files fetched earlier.
#' A requested file outside that choice (another kind, or one of unknown size)
#' is downloaded only from what is left of the budget after the whole choice.
#' Whatever the choice, nothing is downloaded once the folder holds
#' `max_download_size`: files from earlier calls, earlier runs (with
#' `cache = TRUE`), archive copies and the files unpacked from them all count,
#' a file unpacked from an archive at its unpacked size (#699).
#'
#' A third limit counts time: the requests for the files of one repository may
#' take 15 minutes within one run (`options(metacheck.max_download_time = )`,
#' in minutes; `Inf` for no limit). Thousands of small files fit any budget in
#' bytes, but each is a request, and such downloads took over an hour (#839).
#' When the time is used up, the files not yet fetched are left out and
#' reported like the files over the budget. With more than 100 files to fetch
#' one by one, code, readmes and codebooks are asked for first, then tables of
#' data, then the rest, so that the files left out are those the checks need
#' least. All repositories of one paper together (the rows of `files` with the
#' same `paper_id`) may take twice that time. From GitHub and GitLab, more than
#' 500 wanted files are fetched as the repository's archive, whatever else it
#' holds (#890). When the archive is too large or holds much that is not wanted,
#' more than 50 files are fetched together with the program git, if it is
#' installed (`options(metacheck.use_git = FALSE)` for never).
#'
#' @param files a data.frame of files (as returned by `repo_check()`'s
#'   `table`): needs `repo_url`, `file_url`, and `file_path` or `file_name`
#' @param max_file_size largest single file to download, in MB
#' @param max_download_size largest total cached footprint per repository, in
#'   MB. A repository may be fetched as one archive of up to twice this size,
#'   to save requests; only the wanted files are kept from it, so what stays
#'   on disk is still held to this budget.
#' @param max_files_per_repo largest file COUNT a single repository may have
#'   before it is refused outright (same `"gated"` reporting as the size caps
#'   above), default 100,000 (`Inf` for no cap; it was `Inf` until #702). The
#'   count is the repository's full listing
#'   (`repo_file_counts`, else `repo_listing`), files repo_check found inside
#'   its archives included, and a refused repository has none of its files
#'   fetched, also none from inside its archives (#699). Unlike `max_file_size`/`max_download_size`,
#'   this catches a repo whose FILE COUNT (not byte size) makes it impractical
#'   to process one file at a time -- confirmed live 2026-09-07 against a real
#'   Zenodo record (SAPFLUXNET, ~4000 files) whose per-file classification and
#'   full-content read (in data_check, downstream of this function) took hours
#'   and multiple GB of memory for a single paper's repository.
#' @param repo_file_counts optional named vector/table, `repo_url` -> TRUE
#'   total row count for that repo in the caller's FULL listing, before any
#'   filtering to "still need downloading". `files` here is routinely a
#'   filtered subset (data_check()/code_check() only pass rows that are
#'   wanted and not yet on disk), so `length(idx)` for a repo within `files`
#'   undercounts its real size -- confirmed live 2026-09-09: the SAME
#'   SAPFLUXNET record above (~4000 files total) had under `max_files_per_repo`
#'   "still need downloading" rows on one run, so the gate never fired, and
#'   several hundred individual files were then requested from a host that
#'   was, at the time, answering every one with a persistent (not transient)
#'   403 -- each retried independently, compounding into a multi-hour stall
#'   with no single wait long enough to look like the real problem. When a
#'   repo's URL is not a name in this vector (e.g. NULL, the default, for a
#'   caller that has not been updated to pass it), falls back to
#'   `length(idx)` exactly as before. Worked out from `repo_listing` when
#'   that is given and this is not.
#' @param repo_listing optional data.frame, the caller's full listing of the
#'   repositories (`repo_check()`'s table, before it is filtered to the rows
#'   still to download), with `repo_url`, `file_name`, `file_path`,
#'   `file_size`, `file_url` and, for files inside an archive, `archive_url`
#'   and `archive_member`. The choice of files for the budget is made from
#'   it (see Details). `NULL` (the default) makes the choice from `files`.
#' @param zip_timeout_s timeout (seconds) for a whole-repo zip download attempt
#'   before falling back to file-by-file fetching
#' @param cache if `TRUE`, write into the lasting cache (see [repo_cache_dir()]; survives
#'   across sessions, never cleared automatically — see `repo_cache_clear()`);
#'   if `FALSE` (default), write into a per-session temp directory that R
#'   removes on exit
#' @param skip_on_api_limit if `FALSE` (the default), a download that hits a
#'   host-confirmed exhausted rate limit (a 429 whose response carries
#'   `RateLimit-Remaining: 0`/`X-RateLimit-Remaining: 0` and a parseable
#'   reset time — currently known to apply to Dryad, Zenodo, GitHub, and
#'   GitLab; other hosts do not expose this and are unaffected either way)
#'   waits for the host's own stated reset before retrying, however long that
#'   is — appropriate for an unattended corpus build, where completeness
#'   matters more than wall-clock time. Set `TRUE` to give up on that file
#'   immediately instead: it is recorded in the `"failed"` attribute with an
#'   `"API rate limit exhausted: "`-prefixed message, filterable from every
#'   other kind of failure, so a caller can re-run later (once the quota has
#'   reset) targeting only those specific files rather than waiting inline.
#'   An ordinary transient refusal (a 429 without a confirmed exhausted-quota
#'   signal, a 403/5xx) still retries with ordinary backoff regardless of
#'   this setting — it only changes what happens once a real quota
#'   exhaustion is confirmed.
#' @param pb an optional progress bar object (see `pb()`), ticked as files
#'   download
#'
#' @returns `files` with `file_location` filled in for every file retrieved
#'   (unchanged, i.e. `NA`, for files that were skipped or failed), and three
#'   attributes: `"gated"` (data.frame: `repo_url`, `message` — repositories
#'   refused outright by the size caps), `"oversize_skipped"` (data.frame:
#'   `repo_url`, `file_name`, `file_size` — individual files skipped under
#'   `max_file_size`), and `"failed"` (data.frame: `repo_url`, `file_name`,
#'   `file_url`, `paper_id`, `error` — files whose download was attempted but
#'   errored, e.g. a transient network failure, or — when `skip_on_api_limit =
#'   TRUE` and the host confirmed it — an exhausted API rate limit; see
#'   `skip_on_api_limit`. `file_url` is carried along so a caller can point
#'   someone at the file directly instead of re-deriving the link. `paper_id`
#'   is `files$paper_id[i]` when `files` carries that column (e.g. a
#'   paperlist batch), `NA` otherwise — lets a caller attribute a failure back
#'   to the paper it belongs to without re-joining on `repo_url`). A fourth
#'   attribute, `"limit_refused"`, is a character vector with one element per
#'   row of `files`: why a file was left out by `max_file_size`,
#'   `max_download_size`, `max_files_per_repo` or the time for downloading
#'   (`options(metacheck.max_download_time)`), and `NA` for every other
#'   row, so that a caller does not fetch such a file another way (#699).
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' if (online("raw.githubusercontent.com")) {
#'   files <- data.frame(
#'     repo_url = "https://github.com/scienceverse/metacheck",
#'     file_url = "https://raw.githubusercontent.com/scienceverse/metacheck/main/DESCRIPTION",
#'     file_name = "DESCRIPTION", file_path = "DESCRIPTION", file_size = 3000)
#'   # kept in this session's temporary folder (cache = FALSE)
#'   dl <- download_repo_files(files)
#'   dl$file_location
#' }
#' }
download_repo_files <- function(files,
                                max_file_size = 100,
                                max_download_size = 500,
                                max_files_per_repo = 100000,
                                repo_file_counts = NULL,
                                repo_listing = NULL,
                                zip_timeout_s = 120,
                                cache = FALSE,
                                skip_on_api_limit = FALSE,
                                pb = NULL) {
  if (is.null(files) || nrow(files) == 0) return(files)
  if (!"file_location" %in% names(files))
    files$file_location <- NA_character_
  # Without a file_size column, files$file_size[idx] was NULL, so no size was
  # looked up and every file was left out without a record (#583). An empty
  # column for the duration of the call; removed again at the end.
  had_size <- "file_size" %in% names(files)
  if (!had_size) files$file_size <- NA_real_

  # Where downloaded files are written.
  #   cache = TRUE  → the lasting cache (see repo_cache_dir()): files survive the session
  #     and are reused on later runs (but the cache grows without bound and is
  #     never cleared automatically; see repo_cache_clear()).
  #   cache = FALSE (default) → a per-session temp directory that R removes on
  #     exit: files are available for this run only, nothing accumulates on disk.
  # The layout (per-repo subdir, repo-relative path) is identical either way, so
  # the rest of the function does not care which root is in use.
  cache_root <- if (isTRUE(cache)) NULL else .repo_session_dir()
  cache_path <- function(repo_url, file_path, storage = NA_character_) {
    if (is.null(cache_root)) .repo_cache_path(repo_url, file_path, storage = storage)
    else file.path(cache_root, .repo_cache_rel(repo_url, file_path, storage))
  }
  storage <- files$provider %||% rep(NA_character_, nrow(files))

  # Cache path per file; reuse anything already cached.
  rel_path <- files$file_path %||% files$file_name
  rel_path <- ifelse(is.na(rel_path), files$file_name, rel_path)
  # a name of its own for each of the paths that differ only in capital
  # letters, chosen from the full listing (#700)
  rel_path <- .case_clash_rename(files$repo_url, rel_path, repo_listing)
  files$.cache_path <- vapply(seq_len(nrow(files)), function(i) {
    # Guard the cache path against the OS path-length limit (a deeply nested repo
    # file under a long OneDrive root can exceed ~260 chars). .safe_write_path
    # shortens + warns; using its result for BOTH the download target and the
    # recorded file_location keeps the on-disk name and the record in agreement.
    # Only the part below the repository's folder is shortened, so the
    # repository's budget, which counts that folder, counts the file (#699).
    .safe_write_path(cache_path(files$repo_url[i], rel_path[i], storage[i]),
                     root = .repo_cache_subdir(files$repo_url[i], cache))
  }, character(1))

  already <- file.exists(files$.cache_path)
  # An empty cached file of a file the listing says has bytes is a download that
  # failed, so it is fetched again: an empty copy of phy_spp_names.csv (18 KB),
  # cached in August, made 23 scripts of 10.1111/1365-2435.14173 stop with "no
  # lines available in input" (#568).
  listed_size <- suppressWarnings(as.numeric(files$file_size %||% rep(NA_real_, nrow(files))))
  empty_copy <- already & !is.na(listed_size) & listed_size > 0 &
    file.size(files$.cache_path) %in% 0
  already <- already & !empty_copy
  files$file_location[already] <- files$.cache_path[already]
  # Why a file was left out by a limit, per row (NA for the others): returned
  # as the attribute "limit_refused", so that a caller can tell these files
  # from failed downloads and does not fetch them another way (#699).
  files$.limit_refused <- rep(NA_character_, nrow(files))
  refused_size <- sprintf(
    "it was not downloaded, because it is larger than the %s MB per-file limit (max_file_size)",
    .cap_num(max_file_size))
  refused_budget <- sprintf(
    "it was not downloaded, because the %s MB budget for its repository was spent (max_download_size)",
    .cap_num(max_download_size))

  mb <- 1024 * 1024
  gated <- data.frame(repo_url = character(0), message = character(0),
                      stringsAsFactors = FALSE)
  # The time limit per repository (.download_time_limit(), #839): the seconds
  # each repository's requests have taken in this run, and what is left of
  # them. A file not fetched because they were used up is left out with
  # `refused_time`, like a file over the byte budget.
  time_limit <- .download_time_limit()
  clock <- .download_clock()
  # All repositories of one paper share a limit too. A repository of several
  # papers counts for each, and stops only when none of them has time left.
  # Rows without a paper have the limit per repository only.
  clock_key <- function(repo) paste0("repo:", repo)
  repo_papers <- if ("paper_id" %in% names(files))
    lapply(split(as.character(files$paper_id), files$repo_url), \(p) unique(p[!is.na(p)])) else list()
  paper_keys <- function(repo) {
    p <- if (repo %in% names(repo_papers)) repo_papers[[repo]]
    if (length(p)) paste0("paper:", p) else character(0)
  }
  paper_limit <- time_limit * .download_paper_factor
  time_left_paper <- function(repo) {
    keys <- paper_keys(repo)
    if (!length(keys)) return(Inf)
    max(vapply(keys, \(k) paper_limit - (clock[[k]] %||% 0), numeric(1)))
  }
  time_left <- function(repo) {
    if (!is.finite(time_limit)) return(Inf)
    min(time_limit - (clock[[clock_key(repo)]] %||% 0), time_left_paper(repo))
  }
  time_spend <- function(repo, since, share = 1) {
    secs <- as.numeric(difftime(Sys.time(), since, units = "secs")) * share
    for (key in unlist(lapply(unique(repo), \(r) c(clock_key(r), paper_keys(r))))) {
      clock[[key]] <- (clock[[key]] %||% 0) + secs
    }
    invisible(NULL)
  }
  # which of the two limits left a repository's files out
  time_reasons <- sprintf(
    "it was not downloaded, because the %s minutes for downloading the files of %s were used up (options(metacheck.max_download_time))",
    vapply(round(c(time_limit, paper_limit) / 60, 1), .cap_num, character(1)),
    c("one repository", "all repositories of one paper"))
  refused_time <- function(repo) time_reasons[[if (time_left_paper(repo) <= 0) 2L else 1L]]
  # Individual files skipped because they exceed max_file_size (the repo is still
  # downloaded — only these files are left out). Recorded for reporting. Moved
  # up here (was previously defined just before the has_url loop below) so the
  # archive-member block, which runs first, can record into it too.
  oversize_skipped <- data.frame(repo_url = character(0), file_name = character(0),
                                 file_size = numeric(0), stringsAsFactors = FALSE)
  # Same reason `oversize_skipped` was moved up (see above): `failed` was
  # previously defined just before the has_url loop, so the archive-member
  # block below had nowhere to record a fetch failure and simply discarded it
  # (issue #429) -- moved up here so it can append to the SAME table the
  # has_url path already reports through.
  failed <- data.frame(repo_url = character(0), file_name = character(0),
                       file_url = character(0), paper_id = character(0),
                       error = character(0), stringsAsFactors = FALSE)

  has_url <- !is.na(files$file_url) & nzchar(files$file_url) &
    !((files$file_restricted %||% rep(FALSE, nrow(files))) %in% TRUE)
  cap_bytes <- if (is.finite(max_download_size)) max_download_size * mb else Inf

  # ── One budget per repository, one choice of files (#698, #699) ─────────────
  # The budget (max_download_size) is shared by archive members and by files
  # with their own address (#698): it was applied to each archive on its own,
  # from zero, and a Dryad repository of 10.1111/1365-2435.12871 with many
  # archives fetched 30 GB in one call under a 2,000 MB budget. It was also
  # counted per call, over the rows passed in only, and code_check, data_check
  # and reproducibility_check make several calls each, so one repository
  # could receive several times the budget; on the Meta-Psychology papers,
  # four repositories held 51 to 53 MB under a 50 MB budget (#699).
  #
  # Now each repository's files are chosen once, from its full listing
  # (repo_listing, else `files`): the kinds the checks download
  # (.budget_counted()), with a known size and none over max_file_size,
  # code first, then tables, then the rest (.budget_group(), #920), smallest
  # first in each, until the budget is reached. Every call makes the same
  # choice, so the order of the checks does not matter. A file of the choice
  # is downloaded as long as the folder stays within the budget; any other
  # file (another kind, a file the listing does not hold, a file of unknown
  # size) only from what is left after the whole choice, the part not yet on
  # disk included. What the repository's folder holds counts first
  # (.repo_disk_bytes()), so no call, rerun or earlier run takes it past the
  # budget.
  listing <- repo_listing %||% files
  if (is.null(repo_file_counts) && !is.null(repo_listing))
    repo_file_counts <- table(repo_listing$repo_url)
  files_key <- .budget_row_key(files)
  budgets <- new.env(parent = emptyenv())
  # The budget of a repository (.repo_budget()), worked out on first use and
  # kept for the rest of this call
  budget_of <- function(repo) {
    key <- paste0("repo:", repo)
    if (is.null(budgets[[key]]))
      budgets[[key]] <- .repo_budget(repo, listing, cache = cache,
                                     max_file_size = max_file_size,
                                     max_download_size = max_download_size)
    budgets[[key]]
  }
  free_bytes <- .budget_free
  take_bytes <- .budget_take
  # Where the members of an archive are kept. A member's cache destination
  # must NOT reuse .cache_path (built from the display file_path, which embeds
  # the archive's own file name as a path component, e.g. ".../SharpRT/
  # CMV_Spread-v1.0.zip/Program/main.m"): if that same archive was ALSO
  # downloaded whole by the normal file_url path (a real FILE at
  # ".../CMV_Spread-v1.0.zip"), creating a directory of the identical name and
  # path fails on Windows -- confirmed live, "cannot create dir ... reason 'No
  # such file or directory'" for exactly this collision. Instead, key the
  # extraction directory off the ARCHIVE's own URL (repo-relative, via the same
  # cache_path() helper every other file in this function uses, just with a
  # synthetic relative path that cannot collide with a real file_path),
  # suffixed ".contents" to match data_check's own zip-expansion convention
  # (.expand_zip(), R/zip-peek.R: dest <- paste0(zip_path, ".contents")).
  # `arc_path` is where a whole copy of the archive is kept.
  # (.archive_member_paths())
  arc_paths <- function(arc, repo) .archive_member_paths(arc, repo, cache)

  # ── Repositories over max_files_per_repo ────────────────────────────────────
  # A repo with an extreme file count (e.g. a global multi-site database --
  # confirmed live 2026-09-07 against a real Zenodo record, SAPFLUXNET, with
  # ~4000 files) is refused before anything else, before any per-file size
  # resolution (which would itself mean thousands of HEAD probes / cache-size
  # checks). Beyond the download cost, data_check's own full-content read of
  # every file does not scale to this many files for one paper's repo either.
  #
  # Counted from repo_file_counts (the TRUE total of the repository, worked
  # out from repo_listing), not from the rows of `files`: `files` is routinely
  # a caller-filtered subset (only rows still needing a download), which
  # undercounts a repository whose remaining rows fall under the cap although
  # its real size does not (SAPFLUXNET again: slipped through on the row
  # count, then several hundred files individually hit a host returning a
  # persistent 403, each retried, compounding into a multi-hour stall).
  #
  # Refused here, before the archive members below, for its files inside
  # archives as well: when the refusal came after them, a repository of 41
  # files under max_files_per_repo = 20 was reported as "skipped entirely",
  # while the two scripts in its zip and tar were fetched (#699).
  count_gated <- character(0)
  if (is.finite(max_files_per_repo)) {
    for (repo in unique(files$repo_url)) {
      idx <- which(files$repo_url == repo)
      true_n <- if (!is.null(repo_file_counts) && repo %in% names(repo_file_counts))
        repo_file_counts[[repo]] else length(idx)
      if (true_n <= max_files_per_repo) next
      msg <- .repo_count_message(repo, true_n, max_files_per_repo)
      .cap_report(msg)
      files$.limit_refused[idx[!already[idx]]] <- sprintf(
        "it was not downloaded, because its repository holds %d files, more than max_files_per_repo (%s)",
        true_n, .cap_num(max_files_per_repo))
      gated <- rbind(gated, data.frame(repo_url = repo, message = msg,
                                       stringsAsFactors = FALSE))
      count_gated <- c(count_gated, repo)
    }
  }

  # ── Archive members (repo_check's zip-peek expansion) ───────────────────────
  # A row from repo_check's zip-peek expansion (inst/modules/repo_check.R,
  # "look inside .zip archives") has file_url = NA -- an entry inside an
  # archive has no address a plain GET/HEAD can request -- but carries
  # archive_url (the parent zip's own URL) and archive_member (its exact name
  # within the archive, from zip_peek()'s own listing) instead. Fetch those
  # here, via the same per-member byte-range mechanism
  # (.zip_fetch_members()/.zip_member_fetch(), R/zip-peek.R) every
  # archive-*.R platform file already uses for its own zip-vs-file-by-file
  # download decision -- this just reaches it from the OTHER direction, a row
  # that already knows it wants ONE named member rather than "the whole zip,
  # filtered by type/size". Still gated by cache reuse and skipped when it
  # fails (host cannot range-request, member cannot be located): file_location
  # stays NA and the row is simply never downloaded, same as any other
  # unresolvable file. Does not touch a row with a real file_url, so this is
  # purely additive for archive-member rows.
  if ("archive_url" %in% names(files)) {
    is_arc_row <- !is.na(files$archive_url) & nzchar(files$archive_url %||% "") &
      !is.na(files$archive_member %||% NA_character_)
    is_member <- is_arc_row & !already
    # every repository with archive members, also one whose members are all
    # cached, so that they are counted for its files with their own address
    for (repo in setdiff(unique(files$repo_url[is_arc_row]), count_gated)) {
      idx <- which(is_member & files$repo_url == repo)

      # The max_file_size and max_download_size caps: until they were added,
      # an archive-member row (no file_url, fetched via .zip_fetch_members()'s
      # byte-range mechanism instead) was invisible to both caps entirely:
      # confirmed live 2026-09-09 against a real OSF repository whose zip-peek
      # listing named several 1-2 GB CSV members, every one of which downloaded
      # in full (8.1 GB total for one paper) despite max_file_size = 100 (MB)
      # and max_download_size = 500 (MB).
      member_sizes <- as.numeric(files$file_size[idx])
      over <- !is.na(member_sizes) & member_sizes > max_file_size * mb
      files$.limit_refused[idx[over]] <- refused_size
      if (any(over)) {
        oversize_skipped <- rbind(oversize_skipped, data.frame(
          repo_url  = files$repo_url[idx[over]],
          file_name = files$file_name[idx[over]],
          file_size = member_sizes[over],
          stringsAsFactors = FALSE))
      }
      # A member without a size cannot be held to the caps, so it is not
      # fetched; recorded here so that the reason is not lost.
      unsized <- idx[is.na(member_sizes)]
      if (length(unsized) > 0) {
        failed <- rbind(failed, data.frame(
          repo_url = files$repo_url[unsized], file_name = files$file_name[unsized],
          file_url = files$archive_url[unsized],
          paper_id = if ("paper_id" %in% names(files)) files$paper_id[unsized] else NA_character_,
          error = "the archive's list of contents gives no size for this file"))
      }
      ok <- !over & !is.na(member_sizes)
      cand <- idx[ok]
      cand_size <- member_sizes[ok]

      # A member saved by an earlier run is used as it is. `already` above
      # cannot see it: it looks at .cache_path, and a member is stored under
      # its archive's ".contents" folder (#561). Without this check every
      # member is unpacked or fetched from the host again on every run.
      # (worked out once per archive: an archive can hold thousands of members)
      cand_arcs <- unique(files$archive_url[cand])
      arc_dest <- vapply(cand_arcs, \(a) arc_paths(a, repo)$member_dest, character(1),
                         USE.NAMES = FALSE)
      dest_of <- arc_dest[match(files$archive_url[cand], cand_arcs)]
      member_target <- vapply(seq_along(cand), \(j)
        .zip_member_target(files$archive_member[cand[j]], dest_of[j]), character(1))
      member_on_disk <- file.size(member_target)
      saved <- !is.na(member_target) & !is.na(member_on_disk) & member_on_disk > 0 &
        member_on_disk == cand_size
      files$file_location[cand[saved]] <- member_target[saved]

      # What the repository's folder holds counts first; then the missing
      # members, smallest first: a member of the repository's choice of files
      # while the folder stays within the budget, any other member from what
      # is left after the whole choice (see budget_of() above, #699)
      # (worked out only when a member is missing: it looks at every chosen
      # file of the repository, and a call for files that are all on disk,
      # such as data_check's samples of similar files, needs none of it, #839)
      miss <- which(!saved)
      st <- if (length(miss)) budget_of(repo)
      chosen <- if (length(miss)) files_key[cand] %in% st$pick else logical(length(cand))
      miss <- miss[order(cand_size[miss], files$archive_url[cand[miss]],
                         files$archive_member[cand[miss]])]
      take <- logical(length(cand))
      for (o in miss) take[o] <- take_bytes(st, cand_size[o], chosen[o])
      files$.limit_refused[cand[!saved & !take]] <- refused_budget
      n_omitted <- sum(!saved & !take)
      if (n_omitted > 0 && is.finite(cap_bytes)) {
        msg <- sprintf(
          paste0("Repository %s exceeds the %s MB per-repository budget: ",
                 "fetched archive members up to the cap (code first, then tables, then the rest), %d member%s ",
                 "omitted. Raise `max_download_size` to include more."),
          repo, .cap_num(max_download_size), n_omitted, plural(n_omitted))
        .cap_report(msg)
        gated <- rbind(gated, data.frame(repo_url = repo, message = msg,
                                         stringsAsFactors = FALSE))
      }
      to_fetch <- cand[take]

      for (arc in unique(files$archive_url[to_fetch])) {
        idx <- to_fetch[files$archive_url[to_fetch] == arc]
        # no time left for this repository (#839)
        if (time_left(repo) <= 0) {
          files$.limit_refused[idx] <- refused_time(repo)
          next
        }
        arc_t0 <- Sys.time()
        arc_deadline <- if (is.finite(time_limit)) arc_t0 + time_left(repo)
        ap <- arc_paths(arc, repo)
        arc_path <- ap$arc_path
        member_dest <- ap$member_dest
        dir.create(member_dest, showWarnings = FALSE, recursive = TRUE)
        had_copy <- file.exists(arc_path)

        # An archive may be downloaded once and the members extracted locally
        # instead of fetched by byte range (.zip_fetch_members()'s
        # whole-archive mode). The archive is kept at `arc_path` (the
        # ".contents" directory's own name without the suffix, mirroring
        # .expand_zip()) so a restarted run does not request it again. As that
        # copy stays on disk, it is taken only when it fits in what is left of
        # the repository's budget (#698); it was allowed up to the whole
        # budget for every archive. The members unpacked from the copy are
        # counted already (take_bytes() above, at their unpacked size), and
        # stay on disk beside the copy, so the copy must fit in what is free
        # after them (#699): counting the copy in place of its members let
        # osf.io/nugzb hold 61 MB under a 50 MB budget.
        #
        # This used to be done for Dryad only. Every other host fetched
        # member by member, which is far slower whenever many members are
        # wanted from a small archive: data_check on Figshare article
        # 33065816 made 38 range requests for 19 members (23 s), where one
        # download of the 1.3 MB zip takes one request (~1 s); a Zenodo zip
        # of ~2,732 entries would have cost ~194 requests (measured
        # 2026-10-13). Every host now gets whichever is cheaper
        # (.zip_whole_is_cheaper()). Dryad keeps taking the archive whenever
        # it fits the budget (`request_bytes = Inf`, counting requests only),
        # because Dryad counts every request against a strict daily quota
        # (issue #471).
        # The archive is a file like any other, so it is held to
        # max_file_size as well (#699): an OSF zip of 20.5 MB, reported as
        # left out by a 20 MB limit, was still downloaded whole to take its
        # members. A larger archive has its members fetched by byte range.
        whole_bytes <- min(free_bytes(st), max_file_size * mb)
        request_bytes <- if (grepl("datadryad\\.org", arc, ignore.case = TRUE)) Inf else 1048576
        # The archive's own size, carried from repo_check's listing, saves
        # zip_peek() a HEAD request when this runs in a new session (within
        # one run the peek is already cached).
        arc_size <- if ("archive_size" %in% names(files))
          suppressWarnings(as.numeric(files$archive_size[idx[1]])) else NULL
        # Record what actually went wrong instead of discarding it: a bare
        # `next` here left every member of `arc` at file_location = NA with no
        # trace of why, so a transient failure worth retrying and a host that
        # will never support range requests looked identical after the fact
        # (issue #429).
        # A member of a plain .tar (repo_check lists those by downloading the
        # archive whole, see .tar_peek()) is taken from that session copy, or
        # from one new download of the archive; a tar has no index to fetch
        # members by byte range from.
        is_tar_arc <- identical((files$archive_format %||%
                                   rep(NA_character_, nrow(files)))[idx[1]], "tar")
        fetched <- tryCatch(
          if (is_tar_arc)
            .tar_fetch_members(arc, names = files$archive_member[idx], dest = member_dest,
                               archive_path = arc_path, size = arc_size,
                               max_whole_bytes = whole_bytes,
                               skip_on_api_limit = skip_on_api_limit)
          else
            # With many members wanted and a time limit, the byte ranges with
            # the members the checks need most are asked for first
            # (.download_priority(), #839): of the 49,669 members of the zips
            # of osf.io/vd2jm the limit left out 16,113, among them most of
            # its 292 tables.
            .zip_fetch_members(arc, names = files$archive_member[idx], dest = member_dest,
                              cache = cache, skip_on_api_limit = skip_on_api_limit,
                              max_whole_bytes = whole_bytes, archive_path = arc_path,
                              request_bytes = request_bytes, size = arc_size,
                              deadline = arc_deadline,
                              priority = if (!is.null(arc_deadline) && length(idx) > 100L)
                                .download_priority(files[idx, , drop = FALSE])),
          error = function(e) conditionMessage(e))
        time_spend(repo, arc_t0)
        # a whole copy of the archive kept by this fetch counts against the
        # budget, beside its members (#698, #699)
        if (!had_copy && file.exists(arc_path))
          st$disk <- st$disk + file.size(arc_path)
        if (is.character(fetched)) {
          failed <- rbind(failed, data.frame(
            repo_url = files$repo_url[idx[1]], file_name = files$file_name[idx],
            file_url = arc,
            paper_id = if ("paper_id" %in% names(files)) files$paper_id[idx] else NA_character_,
            error = fetched, stringsAsFactors = FALSE))
          next
        }
        if (is.null(fetched)) {
          # zip_peek() itself failed to list the archive at all (host refused
          # ranges, or the listing could not be read) -- .zip_fetch_members()'s
          # own contract for this case, distinct from an error thrown mid-fetch.
          failed <- rbind(failed, data.frame(
            repo_url = files$repo_url[idx[1]], file_name = files$file_name[idx],
            file_url = arc,
            paper_id = if ("paper_id" %in% names(files)) files$paper_id[idx] else NA_character_,
            error = "could not list the archive (host may not support range requests)",
            stringsAsFactors = FALSE))
          next
        }
        # each member's row, found for all at once: one comparison of all
        # names per member took minutes for an archive of 20,000 members
        at <- match(files$archive_member[idx], fetched$name)
        for (j in seq_along(idx)) {
          k <- idx[j]
          row <- fetched[if (is.na(at[j])) 0L else at[j], , drop = FALSE]
          if (nrow(row) == 0) {
            # the archive no longer holds it: recorded, as every other member
            # that could not be fetched is
            failed <- rbind(failed, data.frame(
              repo_url = files$repo_url[k], file_name = files$file_name[k],
              file_url = arc,
              paper_id = if ("paper_id" %in% names(files)) files$paper_id[k] else NA_character_,
              error = "not found in the archive (its contents may have changed since they were listed)"))
            next
          }
          if (!isTRUE(row$ok[[1]]) || is.na(row$path[[1]])) {
            # not asked for, because the repository's time was used up (#839)
            if (identical(row$error[[1]], .download_time_error)) {
              files$.limit_refused[k] <- refused_time(repo)
              next
            }
            # a file whose path would leave its folder ("../escape.txt") is
            # refused on purpose: reported as "failed after retries ... Re-run
            # to retry", which cannot help (#700), it is named with its reason
            # among the files left out, as a limit's are
            if (grepl("path traversal|leads outside the folder", row$error[[1]] %||% "")) {
              files$.limit_refused[k] <- "it was not unpacked, because its path leads outside its folder"
              next
            }
            failed <- rbind(failed, data.frame(
              repo_url = files$repo_url[k], file_name = files$file_name[k],
              file_url = arc,
              paper_id = if ("paper_id" %in% names(files)) files$paper_id[k] else NA_character_,
              error = row$error[[1]] %||% "unknown failure", stringsAsFactors = FALSE))
            next
          }
          files$file_location[k] <- row$path[[1]]
        }
      }
    }
  }

  to_get <- integer(0)
  # the byte limit for a file of unknown size (see below); NA for the others
  files$.byte_cap <- rep(NA_real_, nrow(files))

  # ── Per-repository budget + per-file size filter ────────────────────────────
  # max_file_size is a PER-FILE filter: files over it are skipped individually,
  # the rest of the repo still downloads. max_download_size is a REPO BUDGET on
  # everything the repository's folder holds, NOT on a single run's increment
  # (see budget_of() above, #699). A repo whose chosen files fit the budget
  # downloads them all; a larger one downloads files up to the cap (partial
  # fill; see .repo_budget() for the order), the same set every run and every
  # call.
  for (repo in unique(files$repo_url[has_url])) {
    idx <- which(files$repo_url == repo & has_url)
    if (length(idx) == 0) next
    # refused above for its number of files (see "Repositories over
    # max_files_per_repo")
    if (repo %in% count_gated) next

    is_cached <- already[idx]

    # Resolve sizes (bytes): manifest size; for a cached file the on-disk size;
    # else a HEAD Content-Length probe for a still-missing file.
    sizes <- as.numeric(files$file_size[idx])
    for (k in which(is.na(sizes))) {
      if (is_cached[k]) {
        sz <- tryCatch(file.size(files$.cache_path[idx[k]]), error = function(e) NA_real_)
        sizes[k] <- if (is.finite(sz)) sz else NA_real_
      } else {
        sizes[k] <- .remote_size(files$file_url[idx[k]])
      }
    }

    repo_file_cap  <- max_file_size
    repo_total_cap <- max_download_size

    # Per-file filter: drop files over the per-file cap (keep the rest). Reported
    # only for missing files — a cached oversize file is already on disk.
    over <- if (is.finite(repo_file_cap)) !is.na(sizes) & sizes > repo_file_cap * mb
            else rep(FALSE, length(idx))
    if (any(over & !is_cached)) {
      o <- over & !is_cached
      files$.limit_refused[idx[o]] <- refused_size
      oversize_skipped <- rbind(oversize_skipped, data.frame(
        repo_url  = repo,
        file_name = files$file_name[idx[o]],
        file_size = sizes[o],
        stringsAsFactors = FALSE))
    }

    # Unknown-size files are excluded from the candidate set (we cannot budget
    # them), rather than gating the whole repo. Candidates = kept, known-size.
    # A repo with no known-size file goes on too: its unknown-size files are
    # downloaded with a limit below (it used to be skipped here, #583).
    cand <- !over & !is.na(sizes)
    c_idx    <- idx[cand]
    c_size   <- sizes[cand]
    c_cached <- is_cached[cand]

    # What the repository's folder holds counts first (cached files, archive
    # members and archive copies, those fetched above included); then the
    # missing files, smallest first: a file of the repository's choice while
    # the folder stays within the budget, any other file from what is left
    # after the whole choice (see budget_of() above, #698, #699)
    # (worked out only when a file is missing, as for the members above)
    missing_order <- which(!c_cached)
    st <- if (length(missing_order)) budget_of(repo)
    chosen <- if (length(missing_order)) files_key[c_idx] %in% st$pick else logical(length(c_idx))
    missing_order <- missing_order[order(c_size[missing_order],
                                         files$.cache_path[c_idx[missing_order]])]
    take_missing <- integer(0)
    for (k in missing_order) {
      if (take_bytes(st, c_size[k], chosen[k])) take_missing <- c(take_missing, k)
      # keep scanning: a later, smaller file may still fit under the budget
    }

    # Download only the newly-selected (still-missing) members of the set.
    to_get <- c(to_get, c_idx[take_missing])

    # A still-missing file whose size neither the listing nor the host gives
    # was left out without any record (#583). It is downloaded with a limit
    # instead: the per-file cap, or what the budget has left if that is less.
    # .download_capped() stops the transfer once the limit is passed, and the
    # file is then reported as over the limit. Such a file is outside the
    # choice (its size is not known), so it may use what is left after the
    # whole choice; the limit is worked out again for each file as it is
    # downloaded, so that together they stay within it (#699).
    unknown <- idx[!over & is.na(sizes) & !is_cached]
    if (length(unknown) > 0) {
      left <- free_bytes(budget_of(repo))
      lim <- min(if (is.finite(repo_file_cap)) repo_file_cap * mb else Inf, left)
      if (lim > 0) {
        files$.byte_cap[unknown] <- lim
        to_get <- c(to_get, unknown)
      } else {
        files$.limit_refused[unknown] <- refused_budget
        msg <- sprintf(
          paste0("Repository %s: %d file%s of unknown size not downloaded, ",
                 "because the %s MB per-repository budget is spent. ",
                 "Raise `max_download_size` to include more."),
          repo, length(unknown), plural(length(unknown)), .cap_num(repo_total_cap))
        .cap_report(msg)
        gated <- rbind(gated, data.frame(repo_url = repo, message = msg,
                                         stringsAsFactors = FALSE))
      }
    }

    # Report a partial fill: some kept files were left out because the budget was
    # reached (distinct from the per-file oversize skips reported separately).
    omitted <- setdiff(missing_order, take_missing)
    files$.limit_refused[c_idx[omitted]] <- refused_budget
    if (length(omitted) > 0 && is.finite(cap_bytes)) {
      msg <- sprintf(
        paste0("Repository %s exceeds the %s MB per-repository budget: ",
               "downloaded files up to the cap (code first, then tables, then the rest), %d file%s omitted. ",
               "Raise `max_download_size` to include more."),
        repo, .cap_num(repo_total_cap),
        length(omitted), plural(length(omitted)))
      .cap_report(msg)
      gated <- rbind(gated, data.frame(repo_url = repo, message = msg,
                                       stringsAsFactors = FALSE))
    }
  }

  # Report the individually-skipped oversized files (one message per repo).
  if (nrow(oversize_skipped) > 0) {
    for (repo in unique(oversize_skipped$repo_url)) {
      sub <- oversize_skipped[oversize_skipped$repo_url == repo, ]
      message(sprintf(
        paste0("%d file%s in %s exceeded the %s MB per-file limit and %s ",
               "skipped (the rest of the repository was downloaded). ",
               "Largest: %s. Raise max_file_size to include them."),
        nrow(sub), plural(nrow(sub)), repo, .cap_num(max_file_size),
        if (nrow(sub) == 1) "was" else "were",
        paste(sprintf("%s (%s MB)", sub$file_name[order(-sub$file_size)][1],
                      # rounded up to 0.1 MB: rounded to whole MB, a 1.4 MB
                      # file over a 1 MB limit read "(1 MB)" (#699)
                      .cap_num(ceiling(max(sub$file_size) / mb * 10) / 10)))))
    }
  }

  # ── Download the files of repositories that passed the gate ─────────────────
  # For Dryad repos, use the dataset's own stash:download endpoint (one request
  # for the whole dataset); for GitHub and GitLab repos, the repository's
  # archive zip. One request is cheaper and less rate-limit-sensitive than N
  # individual file requests. Every other host goes file-by-file below, and so
  # does any repo whose archive download fails or that the archive gate below
  # rejects.
  #
  # OSF (?zip=), Zenodo (files-archive) and Dataverse (/api/access/dataset)
  # also offer a whole-record archive, and this function used to try them --
  # but only when a HEAD request reported the archive's size, and none of the
  # three ever does: they build the zip on request and stream it with no
  # Content-Length (verified live 2026-09-24, issue #424). Those branches
  # therefore never ran and were removed.
  #
  # The same is true of the three archives still used here, so their size is
  # ESTIMATED from the file sizes listed for the repository
  # (.archive_size_estimate()). One rule applies to all three:
  #   - no estimate (no listed sizes), or an estimate above 2x the per-repo
  #     budget (a one-request transport earns a 2x allowance): skip the
  #     archive and download the files individually;
  #   - otherwise download the archive with that same 2x limit enforced on
  #     the bytes as they arrive (.download_zip_to_cache()'s max_bytes), so a
  #     low estimate cannot turn into an unbounded download. An archive that
  #     crosses the limit is aborted and its files are downloaded
  #     individually.
  if (length(to_get) > 0) {
    remaining <- to_get
    archive_cap <- 2 * max_download_size * mb   # Inf when there is no budget

    # Is a file on OSF's osfstorage? Used by the file-by-file loop below to
    # pick the downloads that are safe to run in parallel. Authoritative
    # source is the `provider` column repo_check now carries; fall back to the
    # file_url form for older rows that predate it.
    is_osfstorage <- function(i) {
      if ("provider" %in% names(files) && !is.na(files$provider[i]))
        return(identical(tolower(files$provider[i]), "osfstorage"))
      url <- files$file_url[i]
      if (is.na(url) || !nzchar(url)) return(FALSE)
      grepl("/providers/osfstorage/", url, ignore.case = TRUE)
    }

    # ── Dryad: whole-dataset archive ────────────────────────────────────────────
    # /api/v2/datasets/<encoded-doi>/download is Dryad's documented bulk-
    # download endpoint (verified live: it is the "stash:download" link
    # carried on every dataset's own API response, the same link a dataset
    # page's own "Download Dataset" button uses). It is all-or-nothing for the
    # dataset, so the archive gate above applies.
    #
    # repo_url is whatever a paper cited -- confirmed against a real 1861-paper
    # corpus run that every single Dryad repo_url is the doi.org citation form
    # (e.g. "https://doi.org/10.5061/dryad.8sf7m0cjc"), never a bare
    # datadryad.org URL, even though file_url (the per-file download link) is
    # always datadryad.org. Matching only "datadryad\\.org" here missed every
    # one of them, so this whole branch was silently dead code for the entire
    # corpus: every Dryad dataset fell through to file-by-file downloads (2 + N
    # requests each, one per file), which is what was driving the 429s seen at
    # corpus scale -- not a missing token (file_url downloads were already
    # authorised correctly by .auth_for_url()).
    #
    # The same applied to the form of the DOI: matching
    # "doi.org/10.5061/dryad" still missed a dataset cited by one of Dryad's
    # other DOI prefixes (e.g. 10.25338/B8N33J, see .dryad_doi_prefixes()) or
    # as a bare "10.5061/dryad.x" with no doi.org in front, and those fell
    # back to file-by-file. Any repo_url .dryad_doi() can read a Dryad DOI from
    # is now taken, the same test the loop below already applied.
    # One attempt to fetch the rows `ridx` as one archive: the steps every kind
    # of archive below shares. `skip_why` is why the archive is not used (NA
    # when it is used); the rows the archive does not deliver stay in
    # `remaining` for the file-by-file loop below. `...` goes to
    # .download_zip_to_cache(). These steps were written out five times, once
    # per kind of archive.
    try_archive <- function(ridx, label, zip_url, skip_why, ...) {
      if (!is.na(skip_why)) {
        message(sprintf(
          "Skipping zip for %s (%s); downloading its files individually.",
          label, skip_why))
        return(invisible(NULL))
      }
      # no time left for this repository: its rows stay in `remaining`, where
      # the file-by-file loop below records why they were not fetched (#839)
      zip_repo <- files$repo_url[ridx[1]]
      if (time_left(zip_repo) <= 0) return(invisible(NULL))
      zip_t0 <- Sys.time()
      on.exit(time_spend(zip_repo, zip_t0), add = TRUE)
      # These rows are not cached, so a location they carry is out of date;
      # cleared, a location after the zip means the zip wrote that file.
      # Kept, a row the zip did not deliver counted as done and was never
      # fetched (U74).
      files$file_location[ridx] <<- NA_character_
      message(sprintf("Downloading %s as zip (%d file%s)...",
                      label, length(ridx), plural(length(ridx))))
      files <<- .download_zip_to_cache(files, ridx, zip_url,
                                       timeout_s = zip_timeout_s,
                                       max_bytes = archive_cap,
                                       skip_on_api_limit = skip_on_api_limit, ...)
      remaining <<- setdiff(remaining, ridx[!is.na(files$file_location[ridx])])
      invisible(NULL)
    }

    # Dryad's own reason not to take the archive, or NA.
    #
    # Request-COUNT decision: take the archive when most of the dataset's
    # files are wanted or more than 50 are (the per-request latency then
    # outweighs a little wasted data) -- but Dryad additionally gates on a
    # QUOTA-aware threshold, because Dryad (confirmed
    # 2026-09-01 against its own open-source rate-limit config,
    # datadryad/dryad-app config/initializers/rack_attack.rb +
    # config/app_config.yml) runs the zip and per-file download paths
    # through two INDEPENDENT per-IP quota buckets with very different
    # sizes: zip_downloads_per_day = 100, file_downloads_per_day = 500 (5x
    # more headroom), each tracked under its own Rack::Attack cache key
    # regardless of how many bytes/files a request involves. The plain
    # request-count logic (worth_it) always prefers zip once a
    # dataset's wanted files are >=half of it (true for nearly every
    # real dataset, since callers almost always want "all of it") -- which
    # means EVERY Dryad dataset routes through the strict 100/day zip
    # bucket while the far larger 500/day file bucket sits unused.
    #
    # Threshold raised from 4 to 12 files on 2026-09-01, mid-corpus-run:
    # even with the original threshold of 4, the ZIP BUCKET'S HOURLY CAP
    # (20/hour, separate from and much tighter than the 100/day ceiling)
    # was still being tripped repeatedly -- confirmed live against the
    # real Cooper-validation corpus run, batch 29, hitting the same
    # 5-file dataset on three consecutive restarts because the hourly
    # bucket had no time to recover between them (restarting the SCRIPT
    # does not reset the HOST's quota clock; only real elapsed time does).
    # Recomputed against the corpus data on disk at the time (873 Dryad
    # datasets): threshold 4 -> 190 zip requests corpus-wide (9.5/hour
    # average if spent over the minimum 2 zip-days, i.e. routinely
    # exceeding the 20/hour ceiling on its own even before accounting for
    # a real run's uneven, bursty pacing); threshold 12 -> only 33 zip
    # requests corpus-wide (1.6/hour average), a much larger safety
    # margin against the hourly wall specifically. This trades away some
    # of the daily-quota-optimality the threshold-sweep analysis found
    # (12 is not the sweep's minimum-day threshold, 3-6 was) for
    # practical hourly headroom that matters more once a real run is
    # actually hitting the hourly cap repeatedly -- a deliberate,
    # observed-behaviour-driven adjustment, not a re-run of that sweep.
    dryad_few <- function(repo, ridx) {
      n_wanted <- length(ridx)
      # Counted in the repository's whole listing: `files` is often only the
      # part still wanted, and counted there, "dataset holds N files for M
      # wanted" could never be true.
      # na.rm: a row without a repo_url made this NA, and with 13-50 wanted
      # files the if() below stopped with "missing value where TRUE/FALSE
      # needed" (U74)
      record_n <- sum(listing$repo_url == repo, na.rm = TRUE)
      if (n_wanted <= 12L)
        return(sprintf("only %d file%s wanted -- Dryad's zip quota (100/day) is 5x stricter than its per-file quota (500/day), not worth spending on a small dataset",
                       n_wanted, plural(n_wanted)))
      if (!(n_wanted > 50L || record_n <= 2L * n_wanted))
        return(sprintf("dataset holds %d files for %d wanted (>2x) and wanted <= 50",
                       record_n, n_wanted))
      NA_character_
    }

    # Whether the archive of a whole GitHub or GitLab repository is worth it
    # for the files wanted, by the rule the storages of an OSF project follow
    # (.archive_worth_it(), #675, #679): enough of the repository's files
    # wanted, and not much more data than they hold. Returns the reason not to
    # take the archive, or NA. Without it, one script of 2,000 bytes wanted
    # from a repository of 5,000 files (900 MB) fetched the whole archive.
    few_wanted <- function(repo, ridx) {
      n_wanted <- length(ridx)
      record_n <- sum(listing$repo_url == repo, na.rm = TRUE)
      wanted_bytes <- sum(as.numeric(files$file_size[ridx]), na.rm = TRUE)
      archive_bytes <- .archive_size_estimate(listing, repo)
      if (.archive_worth_it(n_wanted, record_n, wanted_bytes, archive_bytes))
        return(NA_character_)
      # hundreds of files wanted: the archive, whatever else it holds. One by
      # one they take a request each, about one a second: 7,243 files of a
      # repository of 700 MB were not fetched in 70 minutes (#890). The
      # archive's size was held to twice the budget before this is asked
      # (.archive_size_refusal()).
      if (n_wanted > 500L && isTRUE(is.finite(archive_bytes))) return(NA_character_)
      # a small archive is taken for any two or more files: one request for
      # under 5 MB costs less than one request per file, and GitHub limits
      # the number of requests per hour
      if (n_wanted > 1L && isTRUE(archive_bytes <= 5 * mb)) return(NA_character_)
      sprintf("the archive holds %s files (%s MB) for %d wanted (%s MB)",
              format(record_n, big.mark = ","), format(round(archive_bytes / mb, 1)),
              n_wanted, format(round(wanted_bytes / mb, 1)))
    }

    # The repositories fetched as one archive of the whole repository, tried
    # in this order. `zip_url` gives the archive's address for a repo_url, or
    # NA when the repo_url is not of this kind; `strip_dir` and `req_func` go
    # to .download_zip_to_cache(); `skip_why` is a reason of the kind's own
    # not to take the archive, asked after the size rule that applies to all.
    repo_archives <- list(
      dryad = list(
        zip_url = function(repo) {
          doi <- tryCatch(.dryad_doi(repo), error = \(e) NA_character_)
          if (length(doi) != 1 || is.na(doi) || !nzchar(doi)) return(NA_character_)
          sprintf("https://datadryad.org/api/v2/datasets/%s/download",
                  utils::URLencode(paste0("doi:", doi), reserved = TRUE))
        },
        strip_dir = FALSE, req_func = .dryad_headers, skip_why = dryad_few),
      # GitHub: API zipball
      github = list(
        zip_url = function(repo) {
          if (!grepl("github\\.com", repo, ignore.case = TRUE)) return(NA_character_)
          # The name only, without github_repo()'s HEAD request to github.com: the
          # repository was already confirmed when it was listed, and the zipball
          # request below answers 404 by itself (one request saved per repository,
          # 2026-10-13).
          name <- tryCatch(.github_repo_name(repo), error = \(e) NULL)
          # Omitting the ref makes GitHub use the default branch.
          if (is.null(name)) NA_character_
          else sprintf("https://api.github.com/repos/%s/zipball", name)
        },
        strip_dir = TRUE, req_func = .github_config, skip_why = few_wanted),
      # GitLab: repository archive.zip
      # GitLab's archive.zip does not support HTTP Range requests (confirmed
      # live: a Range header request comes back 200, not 206, accept-ranges:
      # none) and streams with no Content-Length, so like the others its size
      # is estimated from the listed file sizes.
      gitlab = list(
        zip_url = function(repo) {
          if (!grepl("gitlab\\.com", repo, ignore.case = TRUE)) return(NA_character_)
          # The path only, without gitlab_repo()'s HEAD request (see GitHub
          # above for why).
          path <- tryCatch(.gitlab_repo_path(repo), error = \(e) NULL)
          # Omitting sha makes GitLab use the default branch.
          if (is.null(path)) NA_character_
          else sprintf("https://gitlab.com/api/v4/projects/%s/repository/archive.zip",
                       .gitlab_project_id(path))
        },
        # strip_dir = TRUE: like GitHub's zipball, GitLab's archive.zip wraps
        # every entry in a single top-level folder
        # ("namespace-project-<ref>-<sha>/..."), which must be stripped so the
        # extracted paths match the plain repo-relative paths already recorded
        # in `files` from gitlab_tree_files().
        strip_dir = TRUE, req_func = .gitlab_config, skip_why = few_wanted))
    for (kind in repo_archives) {
      for (repo in unique(files$repo_url[remaining])) {
        if (is.na(repo)) next
        zip_url <- kind$zip_url(repo)
        if (is.na(zip_url)) next
        ridx <- intersect(remaining, which(files$repo_url == repo))
        if (length(ridx) == 0) next
        # the archive's size from the repository's whole listing: the archive
        # holds every file, not only the rows of `files` still wanted
        skip_why <- .archive_size_refusal(.archive_size_estimate(listing, repo),
                                          max_download_size, mb)
        if (is.na(skip_why) && !is.null(kind$skip_why)) skip_why <- kind$skip_why(repo, ridx)
        try_archive(ridx, repo, zip_url, skip_why,
                    strip_dir = kind$strip_dir, req_func = kind$req_func,
                    expected_bytes = sum(as.numeric(files$file_size[ridx]), na.rm = TRUE))
      }
    }

    # ── GitHub storage behind an OSF project: API zipball (#675) ────────────
    # A GitHub repository linked to an OSF component is listed through GitHub
    # (.osf_github_files()), so each file's address names the repository and
    # branch (raw.githubusercontent.com/<owner>/<repo>/<branch>/<path>), but
    # its repo_url is the OSF project the paper links, which the GitHub loop
    # above does not take. Such files were fetched one request each: 10,313
    # for osf.io/9526a, at about 80 a minute. They are fetched as the
    # repository's archive, matched by the path in each address, when the
    # archive is worth it (.storage_archive_skip(): enough files wanted, and
    # not much more data than they hold), else one by one.
    # the rows as they are now: `remaining` shrinks inside the loop
    behind_rows <- remaining
    gh_raw <- .github_raw_parts(files$file_url[behind_rows])
    behind <- !is.na(gh_raw$repo) &
      !grepl("github\\.com", files$repo_url[behind_rows] %||% "", ignore.case = TRUE)
    gh_key <- paste(gh_raw$repo, gh_raw$ref, sep = "@")
    for (key in unique(gh_key[behind])) {
      sel <- which(behind & gh_key == key)
      ridx <- behind_rows[sel]
      repo_name <- gh_raw$repo[sel[1]]
      try_archive(ridx,
                  sprintf("github.com/%s (linked to %s)", repo_name, files$repo_url[ridx[1]]),
                  sprintf("https://api.github.com/repos/%s/zipball/%s", repo_name,
                          utils::URLencode(gh_raw$ref[sel[1]], reserved = TRUE)),
                  .storage_archive_skip(files, ridx, max_download_size, mb),
                  strip_dir = TRUE, req_func = .github_config,
                  # the archive holds the whole repository, not only the files wanted (#679)
                  expected_bytes = .storage_size_estimate(files, ridx),
                  rel_paths = gh_raw$path[sel])
    }

    # ── OSF Storage: one zip per component (#675) ──────────────────────────
    # The OSF builds a zip of one component's OSF Storage on request
    # (files.osf.io/v1/resources/<component>/providers/osfstorage/?zip=), with
    # the files under their paths in that storage and no folder above them
    # (checked on osf.io/9526a, 2026-11-18). It was removed (#424) because it
    # gives no size in advance; it now follows the rule above, with the size
    # repo_check listed for the storage (`storage_size`, which includes any zip
    # file in it, though its members are fetched by byte range). The zip holds
    # only that component's storage, not its components or other storages, so
    # each component is asked for on its own, when the archive is worth it
    # (.storage_archive_skip(): more than 50 of the storage's files wanted or
    # at least half of them, and an archive at most twice the size of the
    # wanted files): data_check wanting 3 data files of a storage of 500
    # fetches the 3. Rows of a listing made before repo_check recorded the
    # component (`osf_node`) are fetched one by one.
    osf_node <- files$osf_node %||% rep(NA_character_, nrow(files))
    osf_zip_rows <- remaining[!is.na(osf_node[remaining]) &
                                vapply(remaining, is_osfstorage, logical(1))]
    for (node in unique(osf_node[osf_zip_rows])) {
      ridx <- osf_zip_rows[osf_node[osf_zip_rows] == node]
      try_archive(ridx, sprintf("OSF Storage of osf.io/%s", node),
                  sprintf("https://files.osf.io/v1/resources/%s/providers/osfstorage/?zip=", node),
                  .storage_archive_skip(files, ridx, max_download_size, mb),
                  strip_dir = FALSE, req_func = .osf_headers,
                  # the time limit follows the whole storage, which the zip holds, and its
                  # number of files, as the OSF builds the zip file by file (#679)
                  expected_bytes = .storage_size_estimate(files, ridx),
                  expected_files = suppressWarnings(max(as.numeric(files$storage_n[ridx]), na.rm = TRUE)))
    }

    # ── GitHub and GitLab: the wanted files with git ─────────────────────────
    # What the archives left: a repository too large for one, or with only a
    # part of its files wanted. More than .git_download_min files are fetched
    # by one request with git (.download_git_to_cache()). A file of unknown size
    # is not, as its bytes could not be held to its limit.
    if (length(remaining) > .git_download_min && .git_available()) {
      by_git <- remaining[is.na(files$.byte_cap[remaining])]
      raw <- .github_raw_parts(files$file_url[by_git])
      own <- grepl("(^|[/.])(github|gitlab)\\.com/", files$repo_url[by_git], ignore.case = TRUE)
      key <- ifelse(own, files$repo_url[by_git],
                    ifelse(is.na(raw$repo), NA, paste(files$repo_url[by_git], raw$repo, raw$ref, sep = "\r")))
      for (k in unique(key[!is.na(key)])) {
        ridx <- by_git[key %in% k]
        repo <- files$repo_url[ridx[1]]
        if (length(ridx) <= .git_download_min || time_left(repo) <= 0) next
        # most needed first, as in the file-by-file loop below
        ridx <- ridx[order(.download_priority(files[ridx, , drop = FALSE]))]
        from <- .git_source(files, ridx)
        if (is.null(from)) next
        message(sprintf("Downloading %d files of %s with git...", length(ridx), repo))
        t0 <- Sys.time()
        # half of the time at most, so that when git does not get on, some is
        # left to fetch files one by one
        end <- t0 + time_left(repo) / 2
        files$file_location[ridx] <- NA_character_
        files <- .download_git_to_cache(files, ridx, from$url, from$path, branch = from$branch,
                                        header = from$header, timeout_s = zip_timeout_s,
                                        seconds = function() as.numeric(end - Sys.time(), units = "secs"))
        time_spend(repo, t0)
        remaining <- setdiff(remaining, ridx[!is.na(files$file_location[ridx])])
      }
    }

    # ── File-by-file for ResearchBox / zip fallbacks ────────────────────────────
    if (length(remaining) > 0) {
      if (is.null(pb)) {
        pb <- pb(length(remaining), "Downloading files [:bar] :current/:total")
        on.exit(pb$terminate())
      }

      # OSF osfstorage and Zenodo file URLs redirect to pre-signed cloud-storage
      # links (verified: see .download_many_parallel()'s comment) and can be
      # fetched in parallel with no proactive throttle. This is a property of
      # the FILE's own URL, not its parent repo -- an OSF node can hold
      # non-osfstorage rows (e.g. a linked Dropbox add-on) that reach a
      # completely different host and have not been checked the same way, so
      # checking repo_url alone would wrongly route those through the
      # unthrottled path too. is_osfstorage() (defined above) already makes
      # this per-file distinction; reuse it here.
      # With many files to fetch, those the checks need most come first, so
      # that the time limit leaves out the others (.download_priority(), #839)
      if (is.finite(time_limit) && length(remaining) > 100L) {
        repo_order <- match(files$repo_url[remaining], unique(files$repo_url[remaining]))
        remaining <- remaining[order(repo_order, .download_priority(files[remaining, , drop = FALSE]))]
      }
      is_zenodo_file <- grepl("zenodo\\.org", files$file_url[remaining], ignore.case = TRUE)
      # a file of unknown size is fetched one at a time with its byte limit
      # (.download_capped(), #583)
      is_parallel_safe <- (vapply(remaining, is_osfstorage, logical(1)) | is_zenodo_file) &
        is.na(files$.byte_cap[remaining])
      remaining_parallel <- remaining[is_parallel_safe]
      remaining_seq <- remaining[!is_parallel_safe]

      # In groups of 50 when there are more, so that the time limit can be
      # looked at between them (#839); the time of a group is shared by its
      # repositories by their number of files
      parallel_groups <- if (is.finite(time_limit) && length(remaining_parallel) > 50L)
        split(remaining_parallel, ceiling(seq_along(remaining_parallel) / 50)) else
        list(remaining_parallel)
      for (group_rows in parallel_groups) {
        if (length(group_rows) == 0) next
        late <- vapply(files$repo_url[group_rows], \(r) time_left(r) <= 0, logical(1))
        files$.limit_refused[group_rows[late]] <- vapply(files$repo_url[group_rows[late]], refused_time, character(1))
        if (!is.null(pb)) for (k in which(late)) pb$tick()
        group_rows <- group_rows[!late]
        if (length(group_rows) == 0) next
        group_t0 <- Sys.time()
        errs <- .download_many_parallel(
          files$file_url[group_rows], files$.cache_path[group_rows],
          as.numeric(files$file_size[group_rows]),
          skip_on_api_limit = skip_on_api_limit)
        for (r in unique(files$repo_url[group_rows]))
          time_spend(r, group_t0, share = mean(files$repo_url[group_rows] %in% r))
        for (k in seq_along(group_rows)) {
          i <- group_rows[k]
          if (is.na(errs[k])) {
            files$file_location[i] <- files$.cache_path[i]
          } else {
            failed <- rbind(failed, data.frame(
              repo_url = files$repo_url[i], file_name = files$file_name[i],
              file_url = files$file_url[i],
              paper_id = if ("paper_id" %in% names(files)) files$paper_id[i] else NA_character_,
              error = errs[k], stringsAsFactors = FALSE))
          }
          if (!is.null(pb)) pb$tick()
        }
      }

      for (i in remaining_seq) {
        # no time left for this file's repository (#839)
        if (time_left(files$repo_url[i]) <= 0) {
          files$.limit_refused[i] <- refused_time(files$repo_url[i])
          if (!is.null(pb)) pb$tick()
          next
        }
        file_t0 <- Sys.time()
        # A file of unknown size gets what is left after the files of
        # unknown size before it (#699)
        st_i <- if (!is.na(files$.byte_cap[i])) budget_of(files$repo_url[i])
        if (!is.null(st_i)) {
          files$.byte_cap[i] <- min(files$.byte_cap[i], free_bytes(st_i))
          if (files$.byte_cap[i] <= 0) {
            files$.limit_refused[i] <- refused_budget
            if (!is.null(pb)) pb$tick()
            next
          }
        }
        err <- if (!is.na(files$.byte_cap[i])) {
          .download_capped(files$file_url[i], files$.cache_path[i],
                           max_bytes = files$.byte_cap[i],
                           skip_on_api_limit = skip_on_api_limit)
        } else {
          .download_one(files$file_url[i], files$.cache_path[i],
                        skip_on_api_limit = skip_on_api_limit,
                        expected_bytes = as.numeric(files$file_size[i]))
        }
        if (identical(attr(err, "over_cap"), TRUE)) {
          # a file of unknown size that passed its limit: reported as over the
          # limit, like a file whose listed size is over it. Its limit was
          # the per-file limit, or what the budget had left when that is less.
          files$.limit_refused[i] <-
            if (files$.byte_cap[i] < max_file_size * mb) refused_budget else refused_size
          oversize_skipped <- rbind(oversize_skipped, data.frame(
            repo_url = files$repo_url[i], file_name = files$file_name[i],
            file_size = attr(err, "bytes"), stringsAsFactors = FALSE))
          message(sprintf(
            paste0("%s in %s had no known size and was larger than its %s MB ",
                   "limit, so it was not kept. Raise max_file_size (or ",
                   "max_download_size) to include it."),
            files$file_name[i], files$repo_url[i],
            .cap_num(round(files$.byte_cap[i] / mb))))
        } else if (is.na(err)) {
          files$file_location[i] <- files$.cache_path[i]
          if (!is.null(st_i))
            st_i$disk <- st_i$disk + sum(file.size(files$.cache_path[i]), na.rm = TRUE)
        } else {
          failed <- rbind(failed, data.frame(
            repo_url = files$repo_url[i], file_name = files$file_name[i],
            file_url = files$file_url[i],
            paper_id = if ("paper_id" %in% names(files)) files$paper_id[i] else NA_character_,
            error = err, stringsAsFactors = FALSE))
        }
        time_spend(files$repo_url[i], file_t0)
        if (!is.null(pb)) pb$tick()
      }
    }
  }

  # Report the files left out because a repository's time was used up (#839),
  # as the files left out by the byte budget are reported.
  timed_out <- files$.limit_refused %in% time_reasons & is.na(files$file_location)
  for (repo in unique(files$repo_url[timed_out])) {
    late <- timed_out & files$repo_url %in% repo
    n_late <- sum(late)
    by_paper <- any(files$.limit_refused[late] %in% time_reasons[[2]])
    msg <- sprintf(
      paste0("Repository %s: %d file%s not downloaded, because the %s minutes for ",
             "downloading the files of %s were used up. Raise ",
             "`options(metacheck.max_download_time = )` to include more."),
      repo, n_late, plural(n_late),
      .cap_num(round((if (by_paper) paper_limit else time_limit) / 60, 1)),
      if (by_paper) "all repositories of one paper" else "one repository")
    .cap_report(msg)
    gated <- rbind(gated, data.frame(repo_url = repo, message = msg,
                                     stringsAsFactors = FALSE))
  }

  # Report the failures instead of swallowing them: without this, a transient
  # refusal (e.g. OSF rate-limiting a burst) looks like a complete download —
  # the progress bar reaches N/N and the files are just silently absent.
  if (nrow(failed) > 0) {
    for (repo in unique(failed$repo_url)) {
      frows <- failed[failed$repo_url == repo, ]
      message(sprintf(
        paste0("%d download%s from %s failed after retries (e.g. %s: %s). ",
               "Re-run to retry: cached files are reused, only the missing ",
               "files are fetched."),
        nrow(frows), plural(nrow(frows)), repo,
        frows$file_name[1], sub("\n.*", "", frows$error[1])))
    }
  }

  # When persistent caching is on, point the user at the cache and how to clear
  # it, once files have actually been fetched. Only meaningful for cache = TRUE
  # (cache = FALSE writes to a temp dir R discards on exit, so there is nothing
  # to clear). Shown at most once per session (this runs once per paper in a
  # corpus build, so repeating it would be noise); reset with
  # options(metacheck.repo_cache.notified = NULL) to see it again.
  if (isTRUE(cache) && length(to_get) > 0 &&
      !isTRUE(getOption("metacheck.repo_cache.notified"))) {
    message(sprintf(
      paste0("Downloaded files are cached in %s and reused on re-runs (never ",
             "cleared automatically). Free the space with repo_cache_clear()."),
      .repo_cache_dir()))
    options(metacheck.repo_cache.notified = TRUE)
  }

  files$.cache_path <- NULL
  files$.byte_cap <- NULL
  limit_refused <- files$.limit_refused
  # a file that is on disk after all (a copy found later) was not refused
  limit_refused[!is.na(files$file_location)] <- NA_character_
  files$.limit_refused <- NULL
  if (!had_size) files$file_size <- NULL
  attr(files, "gated") <- gated
  attr(files, "oversize_skipped") <- oversize_skipped
  attr(files, "failed") <- failed
  attr(files, "limit_refused") <- limit_refused
  files
}
