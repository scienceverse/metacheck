# GitLab.com is a single hosted service, matched by hostname the same way
# github_links() matches github.com. Self-hosted GitLab instances (a
# different institution's own gitlab.example.org) are not detected: unlike
# GitHub, which is one host, "GitLab" as Cooper et al. code it could be any
# of thousands of independently-run instances, and there is no way to tell
# a self-hosted GitLab URL apart from an arbitrary institutional website by
# pattern alone.
#
# API notes verified live 2026-08-30 against real public projects
# (gitlab-org/gitlab, gitlab-org/gitlab-runner):
#   - GET /api/v4/projects/:id returns default_branch directly, and a
#     `license` object (key/name/html_url) ONLY when the request includes
#     `?license=true` -- omitted otherwise. This differs from GitHub, whose
#     equivalent call includes license by default.
#   - GET /api/v4/projects/:id/repository/tree?recursive=true is PAGINATED
#     (up to 100 entries per page by default, more with per_page up to 100;
#     x-total-pages / x-next-page response headers), unlike GitHub's Git
#     Trees API, which returns an entire recursive tree in one request. A
#     full listing needs a page-following loop.
#   - The tree endpoint does NOT return file size (only id/name/type/path/
#     mode). File size requires a SEPARATE call; the per-file REST endpoint
#     (/repository/files/:file_path) returns one file's size but is
#     impractical to call once per file for a large repository. The
#     GraphQL API's repository.blobs(paths: [...]) query returns size for
#     a batch of paths in a single request -- used here instead of N
#     separate REST calls. GraphQL enforces its own query-complexity budget
#     (default max 200) that a large paths: array can exceed; see
#     .gitlab_blob_sizes()'s own comment for the confirmed-live cutoff and
#     the batch size used here.
#   - GET /api/v4/projects/:id/repository/archive.zip?sha=<ref> returns the
#     whole repository as a zip. It does NOT support HTTP Range requests
#     (confirmed live: a Range header request came back 200, not 206, with
#     accept-ranges: none), so the zip_peek()-style trick used for GitHub's
#     zipball (reading only the central directory via a Range request) does
#     not work here -- the archive must be downloaded in full, the same way
#     Dryad's whole-dataset endpoint is already handled.
#   - :id in every endpoint above accepts either the numeric project id or
#     the URL-encoded "namespace/project" path (e.g. "gitlab-org%2Fgitlab").
#     This module uses the path form throughout, so no separate id lookup
#     is needed -- but every query string in this file is built directly
#     into the URL rather than via httr2::req_url_query(): confirmed live
#     that req_url_query() on a request whose PATH already contains a
#     percent-encoded segment (the %2F in the project path) breaks the
#     request (404, where the identical call with the query hand-built into
#     the URL string 200s).

#' Find GitLab Links in Papers
#'
#' GitLab.com links can appear in papers the same two ways GitHub links do: a
#' real hyperlink, or a bare "owner/repo" mention near the word "gitlab".
#' Only gitlab.com is matched; a self-hosted GitLab instance's own domain is
#' indistinguishable from an arbitrary institutional website (see the file
#' header comment).
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the GitLab url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' gitlab_links(paper)
gitlab_links <- function(paper) {
  href <- text <- text_id <- NULL

  gitlab_regex <- "(?:https?://)?gitlab\\.com/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+(?:/[A-Za-z0-9_.-]+)*"

  found_gl <- .url_hrefs(paper) |>
    text_search(gitlab_regex, perl = TRUE) |>
    dplyr::select(href, text_id, paper_id)

  # a full GitLab link written in the text that is not in the url table, as
  # github_links() does (see .links_in_text())
  found_gl <- dplyr::bind_rows(
    found_gl,
    .links_in_text(paper, gitlab_regex, found_gl, \(h) .gitlab_repo_path(h)))

  # find gitlab repos referenced only by "owner/repo" near "gitlab" (+-10
  # words), the same fallback pattern github_links() uses for GitHub.
  strip_text <- text_search(paper, ".*[^\\.$]", return = "match", perl = TRUE)
  plusminus <- "(?:\\b\\w+\\b\\W+){0,10}\\bgitlab(\\.com)?\\b(?:\\W+\\b\\w+\\b){0,10}"
  no_gitlab_regex <- "[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+(?:\\.git)?"
  other_gl <- text_search(strip_text, "gitlab") |>
    text_search(gitlab_regex, exclude = TRUE, perl = TRUE) |>
    text_search("gitlab.io", exclude = TRUE) |>
    text_search(plusminus, return = "match") |>
    text_search(no_gitlab_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, text_id, paper_id)
  # as github_links() (#634): not "and/or", and not a name that is a number
  # ("doi.org/10.5281", "488 nm/50 mW")
  other_gl <- other_gl[!grepl("/[0-9.]+$", other_gl$href) &
                         !grepl("^(?i:and/or)$", other_gl$href, perl = TRUE), ,
                       drop = FALSE]

  all_gl <-dplyr::bind_rows(found_gl, other_gl)

  return(all_gl)
}

#' Get Short GitLab Project Path
#'
#' @param repo The URL of the project (in the format "namespace/project" or
#'   "https://gitlab.com/namespace/project")
#'
#' @returns character string of the "namespace/project" path, or NULL if the
#'   project does not exist / is not reachable
#' @export
#'
#' @examples
#' gitlab_repo("gitlab-org/gitlab")
#' gitlab_repo("https://gitlab.com/gitlab-org/gitlab/")
#' gitlab_repo("https://gitlab.com/gitlab-org/gitlab.git")
gitlab_repo <- function(repo) {
  if (length(repo) == 0) {
    return(NULL)
  }

  if (length(repo) > 1) {
    res <- sapply(repo, gitlab_repo)
    return(res)
  }

  path <- .gitlab_repo_path(repo)
  if (is.null(path)) {
    return(NULL)
  }

  url <- paste0("https://gitlab.com/", path)
  resp <- .mc_request(url) |>
    httr2::req_method("HEAD") |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()

  if (httr2::resp_status(resp) != 200) {
    return(NULL)
  }

  return(path)
}

# The "namespace/project" path of a GitLab URL or bare mention, WITHOUT
# checking that the project exists (gitlab_repo() adds that check with a HEAD
# request to the gitlab.com page). gitlab_tree_files() uses this instead:
# its first API request (GET /api/v4/projects/:id) already answers 404 for a
# project that does not exist or cannot be seen, so the HEAD only added one
# request per project (survey 2026-10-13). The path pattern is still
# enforced, so text that is not shaped like a project path never reaches the
# API. Returns NULL when there is no valid path. Single value only.
.gitlab_repo_path <- function(repo) {
  if (length(repo) != 1 || is.na(repo)) return(NULL)

  # A GitLab path can itself contain slashes (subgroups, e.g.
  # "gitlab-org/quality/triage-ops"), unlike GitHub's flat "owner/repo" --
  # so, unlike github_repo()'s regex, this only strips a leading
  # gitlab.com/ (if present) and a trailing .git, keeping every remaining
  # path segment rather than matching exactly two.
  path <- sub("^(?:https?://)?(?:www\\.)?gitlab\\.com/", "", repo,
             ignore.case = TRUE, perl = TRUE)
  path <- sub("\\.git/?$", "", path)
  path <- sub("/+$", "", path)
  path <- trimws(path)

  if (!nzchar(path) || !grepl("^[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)+$", path)) {
    return(NULL)
  }
  path
}

# GitLab's :id path segment: the URL-encoded "namespace/project" form,
# accepted everywhere a numeric project id would also work (see file header).
.gitlab_project_id <- function(path) {
  utils::URLencode(path, reserved = TRUE)
}

#' GitLab Configuration
#'
#' Adds GitLab auth headers to an httr2 request. A token is optional for
#' public projects (used here only to raise the low unauthenticated rate
#' limit); see [gitlab_pat()].
#'
#' @param req an httr2 request object
#'
#' @returns the modified request
#' @keywords internal
.gitlab_config <- function(req) {
  req <- req |> httr2::req_headers(`User-Agent` = "scienceverse/metacheck")
  pat <- tryCatch(.key_use("gitlab", check = .gitlab_key_check), error = \(e) "")
  if (nzchar(pat %||% "")) {
    req <- req |> httr2::req_headers(`PRIVATE-TOKEN` = pat)
  }
  req
}

# A token GitLab refuses answers 401 even for a public project, such as
# GitLab's own (project 278964, gitlab-org/gitlab).
.gitlab_key_check <- function(key) {
  .key_check_request("https://gitlab.com/api/v4/projects/278964",
                     list(`PRIVATE-TOKEN` = key))
}

# The message for a response refused because GitLab's limit was reached
# (recorded, see .key_limit_reached()), or NULL for any other response.
# GitLab answers 429 with the end of the limit in RateLimit-Reset (seconds
# since 1970) and the wait in Retry-After.
.gitlab_limit <- function(resp) {
  if (is.null(resp) || httr2::resp_status(resp) != 429L) return(NULL)
  reset <- suppressWarnings(as.numeric(httr2::resp_header(resp, "ratelimit-reset")))
  wait <- suppressWarnings(as.numeric(httr2::resp_header(resp, "retry-after")))
  until <- if (length(reset) == 1 && !is.na(reset)) {
    as.POSIXct(reset, origin = "1970-01-01")
  } else if (length(wait) == 1 && !is.na(wait)) {
    Sys.time() + wait
  } else NA
  .key_limit_reached("gitlab", until)
}

#' Set or get a GitLab API token
#'
#' A personal access token from gitlab.com account settings. Optional for
#' listing/downloading PUBLIC projects (used here only to raise GitLab's
#' unauthenticated rate limit); required for private projects.
#'
#' Store it as the `GITLAB_PAT` environment variable so it is read every
#' time R starts.
#'
#' @param pat the token to set, or NULL to get the current token
#'
#' @returns the current token (character; `""` when none is set)
#' @export
#'
#' @examples
#' gitlab_pat() # returns "" unless a token is set
gitlab_pat <- function(pat = NULL) {
  .gitlab_pat(pat)
}

.gitlab_pat <- function(pat = NULL) {
  opt <- "metacheck.gitlab.pat"
  env <- "GITLAB_PAT"

  if (is.null(pat)) {
    return(getOption(opt) %||% Sys.getenv(env))
  }
  if (!is.character(pat) || length(pat) != 1 || is.na(pat)) {
    stop("Set gitlab_pat with a single string containing your GitLab token",
         call. = FALSE)
  }
  args <- list(pat)
  names(args) <- opt
  do.call(options, args)
  invisible(pat)
}

#' Get GitLab project files, license, and default branch
#'
#' Fetches a GitLab project's file tree (following pagination, since
#' GitLab's tree endpoint caps at 100 entries per page, unlike GitHub's
#' single-request Git Trees API), its detected licence, and default branch.
#' File sizes are backfilled with a single batched GraphQL
#' `repository.blobs(paths: [...])` query, since the REST tree listing does
#' not include size.
#'
#' @param repo GitLab project URL or "namespace/project" string
#' @returns a list with:
#' \describe{
#'   \item{\code{gated}}{logical; \code{TRUE} only when the project could
#'     not be listed at all (invalid/inaccessible)}
#'   \item{\code{reason}}{character reason, or \code{NA}}
#'   \item{\code{files}}{data.frame with repo/clean_repo/name/path/
#'     download_url/size/type, or \code{NULL} when the tree could not be
#'     fetched}
#'   \item{\code{default_branch}}{character}
#'   \item{\code{license}}{character SPDX-style key (e.g. "mit"), or NA}
#'   \item{\code{links}}{data.frame of the symbolic links (path, target,
#'     broken), which are left out of \code{files}; \code{NULL} when there
#'     are none}
#' }
#'
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' if (online("gitlab.com")) {
#'   tree <- gitlab_tree_files("gitlab.com/gitlab-org/gitlab-test")
#'   head(tree$files$name)
#' }
#' }
.gitlab_base <- function() {
  sub("/+$", "", getOption("metacheck.gitlab.api", "https://gitlab.com"))
}

.gitlab_meta_req <- function(proj_id) {
  .mc_request(sprintf("%s/api/v4/projects/%s?license=true", .gitlab_base(), proj_id)) |>
    .gitlab_config() |>
    httr2::req_error(is_error = \(r) FALSE)
}

.gitlab_tree_page_req <- function(proj_id, page = 1L) {
  .mc_request(sprintf(
    "%s/api/v4/projects/%s/repository/tree?recursive=true&per_page=100&page=%d",
    .gitlab_base(), proj_id, page)) |>
    .gitlab_config() |>
    httr2::req_error(is_error = \(r) FALSE)
}

.gitlab_finish_entries <- function(repo, clean_repo, all_entries, default_branch, license) {
  blobs <- Filter(\(x) x$type == "blob", all_entries)
  is_link <- vapply(blobs, \(x) identical(x$mode, "120000"), logical(1))
  link_paths <- vapply(blobs[is_link], \(x) x$path %empty_or% "", character(1))
  blobs <- blobs[!is_link]
  paths <- vapply(blobs, \(x) x$path %empty_or% "", character(1))
  sizes <- .gitlab_blob_sizes(clean_repo, paths)
  files_df <- .tree_files_table(
    repo, clean_repo, paths,
    raw_base = sprintf("%s/%s/-/raw/%s/",
                       .gitlab_base(), clean_repo, utils::URLencode(default_branch)),
    size = if (length(sizes) > 0) unname(sizes[paths]) else NA_real_)

  links <- if (length(link_paths)) {
    enc_links <- vapply(strsplit(link_paths, "/", fixed = TRUE),
                        \(p) paste(utils::URLencode(p, reserved = TRUE), collapse = "/"), character(1))
    .repo_links(link_paths,
                all_paths = vapply(all_entries, \(x) x$path %empty_or% "", character(1)),
                raw_urls = sprintf("%s/%s/-/raw/%s/%s", .gitlab_base(), clean_repo,
                                   utils::URLencode(default_branch), enc_links))
  }

  list(gated = FALSE, reason = NA_character_,
       files = files_df, default_branch = default_branch, license = license,
       links = links)
}

gitlab_tree_files <- function(repo) {
  clean_repo <- .gitlab_repo_path(repo)
  if (is.null(clean_repo)) {
    is_account <- !is.na(repo) && grepl(
      "^(?:https?://)?(?:www\\.)?gitlab\\.com/[A-Za-z0-9_.-]+/?[.,;:)]*$",
      trimws(repo), perl = TRUE, ignore.case = TRUE)
    return(list(gated = TRUE,
                reason = if (isTRUE(is_account))
                  "links to a GitLab user or group, not to a specific repository"
                else "invalid or inaccessible GitLab repository",
                files  = NULL, default_branch = NA_character_,
                license = NA_character_))
  }

  proj_id <- .gitlab_project_id(clean_repo)

  meta_resp <- tryCatch(
    .gitlab_meta_req(proj_id) |> .http_session_perform(),
    error = \(e) NULL)
  limit <- .gitlab_limit(meta_resp)
  if (!is.null(limit)) {
    return(list(gated = TRUE, reason = limit, files = NULL,
                default_branch = NA_character_, license = NA_character_))
  }
  if (is.null(meta_resp) || httr2::resp_status(meta_resp) != 200) {
    return(list(gated = TRUE,
                reason = "invalid or inaccessible GitLab repository",
                files  = NULL, default_branch = NA_character_,
                license = NA_character_))
  }

  meta           <- httr2::resp_body_json(meta_resp)
  default_branch <- meta$default_branch %||% "main"
  license        <- .field_or_value(meta$license, "key") %empty_or% NA_character_

  all_entries <- list()
  page <- 1L
  repeat {
    tree_resp <- tryCatch(
      .gitlab_tree_page_req(proj_id, page) |> .http_session_perform(),
      error = \(e) NULL)
    limit <- .gitlab_limit(tree_resp)
    if (!is.null(limit)) {
      return(list(gated = TRUE, reason = limit, files = NULL,
                  default_branch = default_branch, license = license))
    }
    if (is.null(tree_resp) || httr2::resp_status(tree_resp) != 200) {
      if (page > 1L || is.null(tree_resp) ||
          httr2::resp_status(tree_resp) >= 500) {
        return(list(gated = TRUE,
                    reason = "GitLab did not send the whole file list",
                    files = NULL, default_branch = default_branch,
                    license = license))
      }
      return(list(gated = FALSE, reason = NA_character_,
                  files = NULL, default_branch = default_branch,
                  license = license))
    }
    page_entries <- httr2::resp_body_json(tree_resp)
    if (length(page_entries) == 0) break
    all_entries <- c(all_entries, page_entries)

    headers <- httr2::resp_headers(tree_resp)
    next_page <- headers$`x-next-page`
    if (is.null(next_page) || !nzchar(next_page)) break
    page <- as.integer(next_page)
  }

  .gitlab_finish_entries(repo, clean_repo, all_entries, default_branch, license)
}
attr(gitlab_tree_files, "mc_native") <- TRUE

# Fetch GitLab project metadata and trees for multiple URLs in parallel waves,
# preserving exact caching, unhyphenated fallback, pagination, and order.
.gitlab_tree_files_many <- function(urls, cache = FALSE, max_active = 5L) {
  n <- length(urls)
  if (n == 0L) return(list())

  fetch_one <- function(url) {
    cached <- if (isTRUE(cache)) .repo_info_cache_get("gitlab", url) else NULL
    if (!is.null(cached)) return(cached)
    result <- tryCatch(
      gitlab_tree_files(url),
      error = \(e) list(gated = TRUE, reason = conditionMessage(e),
                        files = NULL, default_branch = NA_character_,
                        license = NA_character_))
    if (identical(result$reason, "invalid or inaccessible GitLab repository")) {
      alt <- .repo_link_unhyphenated(url, gitlab_repo)
      if (!is.null(alt)) {
        alt_result <- tryCatch(gitlab_tree_files(alt), error = \(e) NULL)
        if (!is.null(alt_result) && !isTRUE(alt_result$gated)) {
          result <- alt_result
          result$repo_url <- alt
        }
      }
    }
    if (isTRUE(cache) && .repo_info_list_ok(result)) {
      .repo_info_cache_put("gitlab", url, result)
    }
    result
  }

  if (!.http_use_parallel() || n < 2L || !.is_native_fn(gitlab_tree_files)) {
    return(lapply(urls, fetch_one))
  }

  out <- vector("list", n)
  need_idx <- integer(0)
  clean_repos <- character(n)
  proj_ids <- character(n)

  for (i in seq_len(n)) {
    url <- urls[[i]]
    cached <- if (isTRUE(cache)) .repo_info_cache_get("gitlab", url) else NULL
    if (!is.null(cached)) {
      out[[i]] <- cached
      next
    }
    cr <- .gitlab_repo_path(url)
    if (is.null(cr)) {
      is_account <- !is.na(url) && grepl(
        "^(?:https?://)?(?:www\\.)?gitlab\\.com/[A-Za-z0-9_.-]+/?[.,;:)]*$",
        trimws(url), perl = TRUE, ignore.case = TRUE)
      out[[i]] <- list(
        gated = TRUE,
        reason = if (isTRUE(is_account))
          "links to a GitLab user or group, not to a specific repository"
        else "invalid or inaccessible GitLab repository",
        files = NULL, default_branch = NA_character_, license = NA_character_)
      next
    }
    clean_repos[[i]] <- cr
    proj_ids[[i]] <- .gitlab_project_id(cr)
    need_idx <- c(need_idx, i)
  }

  if (length(need_idx) > 0L) {
    meta_reqs <- lapply(need_idx, \(i) .gitlab_meta_req(proj_ids[[i]]))
    meta_resps <- .http_session_perform_parallel(meta_reqs, max_active = max_active)

    p1_idx <- integer(0)
    p1_reqs <- list()
    branches <- rep(NA_character_, n)
    licenses <- rep(NA_character_, n)

    for (k in seq_along(need_idx)) {
      i <- need_idx[[k]]
      url <- urls[[i]]
      meta_resp <- meta_resps[[k]]
      limit <- .gitlab_limit(meta_resp)
      if (!is.null(limit)) {
        out[[i]] <- list(gated = TRUE, reason = limit, files = NULL,
                         default_branch = NA_character_, license = NA_character_)
        next
      }
      if (is.null(meta_resp) || httr2::resp_status(meta_resp) != 200L) {
        result <- list(gated = TRUE,
                       reason = "invalid or inaccessible GitLab repository",
                       files = NULL, default_branch = NA_character_,
                       license = NA_character_)
        alt <- .repo_link_unhyphenated(url, gitlab_repo)
        if (!is.null(alt)) {
          alt_result <- tryCatch(gitlab_tree_files(alt), error = \(e) NULL)
          if (!is.null(alt_result) && !isTRUE(alt_result$gated)) {
            result <- alt_result
            result$repo_url <- alt
          }
        }
        out[[i]] <- result
        next
      }
      meta <- httr2::resp_body_json(meta_resp)
      branches[[i]] <- meta$default_branch %||% "main"
      licenses[[i]] <- .field_or_value(meta$license, "key") %empty_or% NA_character_
      p1_idx <- c(p1_idx, i)
      p1_reqs[[length(p1_reqs) + 1L]] <- .gitlab_tree_page_req(proj_ids[[i]], 1L)
    }

    if (length(p1_idx) > 0L) {
      p1_resps <- .http_session_perform_parallel(p1_reqs, max_active = max_active)
      entries_by_i <- vector("list", n)
      extra_reqs <- list()
      extra_meta <- list()
      ready_idx <- integer(0)

      for (k in seq_along(p1_idx)) {
        i <- p1_idx[[k]]
        tree_resp <- p1_resps[[k]]
        limit <- .gitlab_limit(tree_resp)
        if (!is.null(limit)) {
          out[[i]] <- list(gated = TRUE, reason = limit, files = NULL,
                           default_branch = branches[[i]], license = licenses[[i]])
          next
        }
        if (is.null(tree_resp) || httr2::resp_status(tree_resp) != 200L) {
          if (is.null(tree_resp) || httr2::resp_status(tree_resp) >= 500L) {
            out[[i]] <- list(gated = TRUE,
                             reason = "GitLab did not send the whole file list",
                             files = NULL, default_branch = branches[[i]],
                             license = licenses[[i]])
          } else {
            out[[i]] <- list(gated = FALSE, reason = NA_character_,
                             files = NULL, default_branch = branches[[i]],
                             license = licenses[[i]])
          }
          next
        }
        page_entries <- httr2::resp_body_json(tree_resp)
        entries_by_i[[i]] <- page_entries
        headers <- httr2::resp_headers(tree_resp)
        next_page <- headers$`x-next-page`
        total_pages <- suppressWarnings(as.integer(headers$`x-total-pages` %||% NA_character_))
        if (length(page_entries) > 0L && !is.null(next_page) && nzchar(next_page)) {
          np <- suppressWarnings(as.integer(next_page))
          if (!is.na(total_pages) && total_pages >= 2L && total_pages <= 50L) {
            for (pg in seq.int(2L, total_pages)) {
              extra_reqs[[length(extra_reqs) + 1L]] <- .gitlab_tree_page_req(proj_ids[[i]], pg)
              extra_meta[[length(extra_meta) + 1L]] <- list(i = i, page = pg)
            }
            ready_idx <- c(ready_idx, i)
          } else if (!is.na(np)) {
            cur <- entries_by_i[[i]]
            pg <- np
            failed <- FALSE
            repeat {
              tr <- tryCatch(.gitlab_tree_page_req(proj_ids[[i]], pg) |> .http_session_perform(),
                             error = \(e) NULL)
              lim <- .gitlab_limit(tr)
              if (!is.null(lim)) {
                out[[i]] <- list(gated = TRUE, reason = lim, files = NULL,
                                 default_branch = branches[[i]], license = licenses[[i]])
                failed <- TRUE
                break
              }
              if (is.null(tr) || httr2::resp_status(tr) != 200L) {
                out[[i]] <- list(gated = TRUE,
                                 reason = "GitLab did not send the whole file list",
                                 files = NULL, default_branch = branches[[i]],
                                 license = licenses[[i]])
                failed <- TRUE
                break
              }
              pe <- httr2::resp_body_json(tr)
              if (length(pe) == 0L) break
              cur <- c(cur, pe)
              nx <- httr2::resp_headers(tr)$`x-next-page`
              if (is.null(nx) || !nzchar(nx)) break
              pg <- as.integer(nx)
            }
            if (!failed) {
              entries_by_i[[i]] <- cur
              ready_idx <- c(ready_idx, i)
            }
          }
        } else {
          ready_idx <- c(ready_idx, i)
        }
      }

      if (length(extra_reqs) > 0L) {
        extra_resps <- .http_session_perform_parallel(extra_reqs, max_active = max_active)
        failed_i <- integer(0)
        for (k in seq_along(extra_meta)) {
          i <- extra_meta[[k]]$i
          if (i %in% failed_i) next
          tr <- extra_resps[[k]]
          lim <- .gitlab_limit(tr)
          if (!is.null(lim)) {
            out[[i]] <- list(gated = TRUE, reason = lim, files = NULL,
                             default_branch = branches[[i]], license = licenses[[i]])
            failed_i <- c(failed_i, i)
            next
          }
          if (is.null(tr) || httr2::resp_status(tr) != 200L) {
            out[[i]] <- list(gated = TRUE,
                             reason = "GitLab did not send the whole file list",
                             files = NULL, default_branch = branches[[i]],
                             license = licenses[[i]])
            failed_i <- c(failed_i, i)
            next
          }
          pe <- httr2::resp_body_json(tr)
          if (length(pe) > 0L) entries_by_i[[i]] <- c(entries_by_i[[i]], pe)
        }
        ready_idx <- setdiff(ready_idx, failed_i)
      }

      for (i in ready_idx) {
        out[[i]] <- tryCatch(
          .gitlab_finish_entries(urls[[i]], clean_repos[[i]], entries_by_i[[i]],
                                 branches[[i]], licenses[[i]]),
          error = \(e) list(gated = TRUE, reason = conditionMessage(e),
                            files = NULL, default_branch = NA_character_,
                            license = NA_character_))
      }
    }

    if (isTRUE(cache)) {
      for (i in need_idx) {
        if (!is.null(out[[i]]) && .repo_info_list_ok(out[[i]])) {
          .repo_info_cache_put("gitlab", urls[[i]], out[[i]])
        }
      }
    }
  }

  out
}

# File sizes for a batch of paths in a GitLab project, via the GraphQL
# repository.blobs(paths: [...]) query -- confirmed live to return size for
# multiple paths in one request, unlike the REST tree listing (no size) and
# the REST per-file endpoint (one file per request).
#
# Batched at 90 paths per request, NOT 100: GitLab's GraphQL API enforces a
# query complexity budget (default max 200), and a blobs(paths:) query's
# complexity scales with the number of paths requested. Confirmed live
# against gitlab-org/gitlab-runner: 94 paths succeeds, 95 paths already
# fails ("Query has complexity of 202, which exceeds max complexity of
# 200"), and 100 paths fails at complexity 212. A failed batch returns
# these errors in the response body with HTTP 200 (not a 4xx/5xx status),
# so this is silent unless checked -- the very first version of this
# function batched at 100 and silently returned zero sizes for most files
# in a >100-file repository, exactly this failure. 90 keeps a small margin
# below the empirically-confirmed 94-path cutoff, since complexity may vary
# slightly by path content/length in a different repository, not just count.
.gitlab_blob_sizes <- function(clean_repo, paths) {
  if (length(paths) == 0) return(numeric(0))

  batches <- split(paths, ceiling(seq_along(paths) / 90))
  reqs <- lapply(batches, function(batch) {
    body <- list(query = sprintf(
      'query { project(fullPath: "%s") { repository { blobs(paths: [%s]) { nodes { path size } } } } }',
      clean_repo,
      paste(sprintf('"%s"', gsub('"', '\\\\"', batch)), collapse = ",")
    ))
    tryCatch(
      .mc_request(paste0(.gitlab_base(), "/api/graphql")) |>
        httr2::req_method("POST") |>
        httr2::req_body_json(body) |>
        .gitlab_config() |>
        httr2::req_error(is_error = \(r) FALSE),
      error = \(e) NULL
    )
  })
  resps <- vector("list", length(reqs))
  valid <- !vapply(reqs, is.null, logical(1))
  if (any(valid)) {
    got <- if (!.http_use_parallel() || sum(valid) == 1L) {
      lapply(reqs[valid], function(r) tryCatch(httr2::req_perform(r), error = \(e) NULL))
    } else {
      .http_perform_parallel(reqs[valid], on_error = "continue",
                             progress = FALSE, max_active = 5L)
    }
    resps[valid] <- got
  }
  parts <- lapply(resps, function(resp) {
    if (!inherits(resp, "httr2_response") || httr2::resp_status(resp) != 200) return(NULL)
    res <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
    nodes <- res$data$project$repository$blobs$nodes
    if (length(nodes) == 0) return(NULL)
    # %empty_or% (not %||%) because a field can come back as a length-zero
    # value rather than NULL; vapply(..., character(1)/numeric(1)) requires
    # exactly length 1 from every call.
    sizes <- vapply(nodes, \(n) as.numeric(n$size %empty_or% NA_real_), numeric(1))
    names(sizes) <- vapply(nodes, \(n) n$path %empty_or% NA_character_, character(1))
    sizes
  })

  # unname() the outer list before c()-ing: parts is a named list (named by
  # batch index), and c() on a named list of named vectors prefixes each
  # inner name with its outer name ("1..dockerignore" instead of
  # ".dockerignore") -- confirmed live this silently broke every lookup in
  # gitlab_tree_files() (sizes[files_df$path] found nothing, leaving every
  # file's size NA even though this function returned real values).
  parts <- unname(parts[!vapply(parts, is.null, logical(1))])
  if (length(parts) == 0) return(numeric(0))
  do.call(c, parts)
}
