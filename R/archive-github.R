# A paper's url table with its href as the text to search. Without a text
# column, text_search() searches the table's first column, which in a bibr
# 12.x paper is the integer url_id, so no GitHub or GitLab link was ever
# found (U196).
.url_hrefs <- function(paper) {
  urls <- .paper_links(paper)
  if ("href" %in% names(urls)) urls$text <- urls$href
  urls
}

# Links written in full in a paper's text that match `regex`, one row per
# paper and repository, leaving out those already in `found` (from the url
# table). `repo_of` gives a link's repository ("owner/repo"), so that
# "https://github.com/x/y" and "github.com/x/y/tree/main" count as one; a
# full stop that ends the sentence is not part of the link.
#
# The text often holds the url table's link with an extraction error: its
# end repeated ("California-Vaccine-PolicyPolicy" beside the table's
# "California-Vaccine-Policy"), a word of the next sentence attached
# ("throwinglight.The"), or a hyphen lost ("attentionclusters" beside
# "attention-clusters"). Such a link is the same repository, written wrongly,
# so it is left out when a repository already found for the paper begins it,
# or is the same once hyphens are removed. A found link cut off at a hyphen
# ("giuntoli-group/ionic-") is not a whole name, and its full form in the
# text is kept. Of the 97 GitHub links the text adds in 17 corpora (13,706
# papers), 55 exist; these two rules keep all 55 and leave out 33 of the 42
# that do not (checked online 2026-11-11).
.links_in_text <- function(paper, regex, found, repo_of) {
  href <- text <- text_id <- NULL
  x <- text_search(paper, regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, text_id, paper_id)
  x$href <- sub("[.]+$", "", x$href)
  repo <- function(h) {
    tolower(vapply(h, \(u) repo_of(u) %||% u, character(1), USE.NAMES = FALSE))
  }
  x_repo <- repo(x$href)
  f_repo <- repo(found$href)
  whole <- !grepl("-$", f_repo)
  same <- vapply(seq_len(nrow(x)), \(i) {
    here <- found$paper_id == x$paper_id[[i]]
    fr <- f_repo[whole & here]
    x_repo[[i]] %in% f_repo[here] || any(startsWith(x_repo[[i]], fr) |
          gsub("-", "", x_repo[[i]], fixed = TRUE) == gsub("-", "", fr, fixed = TRUE))
  }, logical(1))
  k <- paste(x$paper_id, x_repo)
  x[!same & !duplicated(k), , drop = FALSE]
}

#' Find GitHub Links in Papers
#'
#' GitHub links can be in PDFs in several ways.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the GitHub url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' github_links(paper)
github_links <- function(paper) {
  href <- text <- text_id <- NULL

  # # strip punctuation off the end of sentences to avoid weird matches
  strip_text <- text_search(paper, ".*[^\\.$]", return = "match", perl = TRUE)
  #
  # # search for github URLS
  github_regex <- "(?:https?://)?github\\.com/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+(?:/[A-Za-z0-9_.-]+)*"
  # found_gh <- text_search(strip_text, github_regex, return = "match", perl = TRUE)

  found_gh <- .url_hrefs(paper) |>
    text_search(github_regex, perl = TRUE) |>
    dplyr::select(href, text_id, paper_id)

  # A link to an account ("https://github.com/OneZoom/") names no repository,
  # but is kept so repo_check can report it as an account rather than drop it
  # without a word (see .github_account_name(), #485).
  account_regex <- "^(?:https?://)?(?:www\\.)?github\\.com/(?:orgs/)?[A-Za-z0-9-]+/?[.,;:)]*$"
  found_account <- .url_hrefs(paper) |>
    text_search(account_regex, perl = TRUE) |>
    dplyr::select(href, text_id, paper_id)
  found_account <- found_account[
    !vapply(found_account$href, \(u) is.null(.github_account_name(u)), logical(1)), ,
    drop = FALSE]
  found_gh <- dplyr::bind_rows(found_gh, found_account)

  # A full GitHub link written in the text that the PDF did not make
  # clickable, so it is not in the url table. A sentence with a full link
  # was left out of the search below as well, so such a link was never found:
  # 55 repositories that exist, in the main text of 17 corpora (13,706
  # papers). Kept only when the url table does not have the repository
  # already, also not written wrongly (see .links_in_text()).
  found_text <- .links_in_text(paper, github_regex, found_gh,
                               \(h) .github_repo_name(h))
  found_gh <- dplyr::bind_rows(found_gh, found_text)

  # find github repos referenced only by org/repo near github (+-10 words)
  # like "See our github repo at scienceverse/metacheck"
  plusminus <- "(?:\\b\\w+\\b\\W+){0,10}\\bgithub(\\.com)?\\b(?:\\W+\\b\\w+\\b){0,10}"
  no_github_regex <- "[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+(?:\\.git)?"
  other_gh <- text_search(strip_text, "github") |>
    text_search(github_regex, exclude = TRUE, perl = TRUE) |>
    text_search("github.io", exclude = TRUE) |>
    text_search(plusminus, return = "match") |>
    text_search(no_github_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, text_id, paper_id)
  # A GitHub account's name has only letters, digits and hyphens, never a
  # full stop: "GitHub. https://doi.org/10.5281/zenodo.7002689" gave
  # "doi.org/10.5281", and "on github at: https://zenodo.org/doi/..." gave
  # "zenodo.org/doi" (#634)
  # ("github.com/<account>" itself stays: its rest often follows after a
  # space, which .repo_links_joined() joins)
  # A measurement or ratio near the word ("488 nm/50 mW", "and/or") has the
  # shape "word/word" too; a repository is not named by a number alone
  other_gh <- other_gh[(grepl("^[A-Za-z0-9][A-Za-z0-9-]*/", other_gh$href) &
                          !grepl("/[0-9]+$", other_gh$href) &
                          !grepl("^(?i:and/or)$", other_gh$href, perl = TRUE)) |
                         grepl("^(?:www\\.)?github\\.com/", other_gh$href, ignore.case = TRUE), ,
                       drop = FALSE]

  all_gh <- dplyr::bind_rows(found_gh, other_gh)

  return(all_gh)
}

#' Get GitHub Repo Info
#'
#' @param repo The URL of the repository (in the format "username/repo" or "https://github.com/username/repo")
#' @param recursive whether to search the files recursively
#'
#' @returns a list of information about the repo
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   tryCatch(github_info("scienceverse/metacheck"),
#'            error = function(e) message(conditionMessage(e)))
#' }
#' }
github_info <- function(repo, recursive = FALSE) {
  repo <- github_repo(repo)
  if (is.null(repo)) {
    return(NULL)
  }

  readme <- github_readme(repo)
  languages <- github_languages(repo)
  files <- github_files(repo, recursive = recursive)

  list(
    repo = repo,
    readme = readme,
    files = files,
    languages = languages
  )
}

#' Get Short GitHub Repo Name
#'
#' @param repo The URL of the repository (in the format "username/repo" or "https://github.com/username/repo")
#'
#' @returns character string of short repo name
#' @export
#'
#' @examples
#' github_repo("scienceverse/metacheck")
#' github_repo("https://github.com/scienceverse/metacheck/")
#' github_repo("https://github.com/scienceverse/metacheck.git")
github_repo <- function(repo) {
  if (length(repo) == 0) {
    return(NULL)
  }

  if (length(repo) > 1) {
    res <- sapply(repo, github_repo)
    return(res)
  }

  simple_repo <- .github_repo_name(repo)
  if (is.null(simple_repo)) {
    return(NULL)
  }

  url <- paste0("https://github.com/", simple_repo)
  resp <- .mc_request(url) |>
    httr2::req_method("HEAD") |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()

  if (httr2::resp_status(resp) != 200) {
    return(NULL)
  }

  return(simple_repo)
}

# The "owner/repo" text of a GitHub URL or bare mention, WITHOUT checking that
# the repository exists (github_repo() adds that check with a HEAD request to
# the github.com page). For a caller whose next step is a GitHub API request
# about the same repository -- github_tree_files()'s /repos/{owner}/{repo} --
# that HEAD is redundant: the API's own 404 gives the same answer, so the
# check cost one extra request per repository (survey 2026-10-13). The
# owner/repo pattern is still enforced here, which is what keeps an arbitrary
# "word/word" text match near the word "github" (github_links()'s bare-mention
# fallback) from reaching the API at all. Returns NULL when no owner/repo
# pattern is found. Single value only.
.github_repo_name <- function(repo) {
  if (length(repo) != 1 || is.na(repo)) return(NULL)

  match <- regexec("(?<=^|/)([a-z0-9-])+/([a-z0-9\\._-])+(?=\\.git|/|$)",
    repo,
    perl = TRUE, ignore.case = TRUE
  )
  thematch <- regmatches(repo, match)

  if (length(thematch) == 0 || length(thematch[[1]]) == 0) {
    return(NULL)
  }

  out <- sub("\\.git$", "", x = thematch[[1]][[1]])
  # GitHub does not allow a repository named "." or "..". Such a match is an
  # account address followed by a sentence's full stop
  # ("https://github.com/OneZoom/."), see .github_account_name() (#485).
  if (grepl("/\\.+$", out)) return(NULL)
  out
}

# The account (user or organisation) name of a GitHub address that names an
# account but no repository: "https://github.com/OneZoom", with or without a
# trailing slash or sentence punctuation, or "github.com/orgs/OneZoom". Such
# a page lists an account's repositories, but does not say which one holds a
# paper's files (#485). NULL when the address is not an account page. Single
# value only.
.github_account_name <- function(url) {
  if (length(url) != 1 || is.na(url)) return(NULL)
  m <- regmatches(url, regexec(
    "^(?:https?://)?(?:www\\.)?github\\.com/(?:orgs/)?([A-Za-z0-9-]+)/?[.,;:)]*$",
    trimws(url), perl = TRUE, ignore.case = TRUE))[[1]]
  if (length(m) < 2) return(NULL)
  # GitHub's own pages at the same depth are not accounts.
  site_pages <- c("about", "features", "topics", "explore", "marketplace",
                  "pricing", "sponsors", "settings", "login", "join",
                  "trending", "collections", "search", "enterprise", "orgs")
  if (tolower(m[[2]]) %in% site_pages) return(NULL)
  m[[2]]
}

#' Get README from GitHub
#'
#' @param repo The URL of the repository (in the format "username/repo" or "https://github.com/username/repo")
#'
#' @returns a character string of the README contents
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   tryCatch(github_readme("scienceverse/metacheck"),
#'            error = function(e) message(conditionMessage(e)))
#' }
#' }
github_readme <- function(repo) {
  if (length(repo) > 1) {
    res <- sapply(repo, github_readme)
    return(res)
  }

  repo <- github_repo(repo)
  if (is.null(repo)) {
    return("")
  }

  readme_url <- sprintf(
    "https://api.github.com/repos/%s/readme",
    repo
  )

  resp <- .mc_request(readme_url) |>
    .github_config() |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()
  if (httr2::resp_status(resp) == 200) {
    content <- httr2::resp_body_json(resp)
    readme <- base64enc::base64decode(content$content) |> rawToChar()
  } else {
    readme <- ""
  }

  return(readme)
}

#' Get File List from GitHub
#'
#' @param repo The URL of the repository (in the format "username/repo" or "https://github.com/username/repo")
#' @param dir an optional directory name to search
#' @param recursive whether to search the files recursively
#'
#' @returns a data frame of files
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   tryCatch(github_files("scienceverse/metacheck"),
#'            error = function(e) message(conditionMessage(e)))
#' }
#' }
github_files <- function(repo, dir = "",
                         recursive = FALSE) {
  # vectorise
  if (length(repo) > 1) {
    unique_repos <- unique(repo) |> setdiff(NA)

    # dir passed on: each repository was listed from its root (U48)
    file_lists <- lapply(unique_repos, github_files, dir = dir, recursive = recursive)
    info <- do.call(dplyr::bind_rows, args = file_lists)
    orig <- data.frame(repo = repo)
    # none of the names is a repository: there is no table to join
    if (!"repo" %in% names(info)) return(orig)
    df <- dplyr::left_join(orig, info, by = "repo")

    return(df)
  }

  clean_repo <- github_repo(repo)
  if (is.null(clean_repo)) {
    return(NULL)
  }

  .github_dir_files(repo, clean_repo, dir, recursive)
}

# The files of one folder of a repository, and of the folders below it when
# `recursive`. Calls itself for each folder, so that github_files() checks
# only once that the repository exists (it was once per folder).
.github_dir_files <- function(repo, clean_repo, dir = "", recursive = FALSE) {
  url <- sprintf(
    "https://api.github.com/repos/%s/contents/%s",
    clean_repo,
    dir
  ) |> utils::URLencode()

  resp <- .mc_request(url) |>
    .github_config() |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()
  headers <- httr2::resp_headers(resp)
  contents <- tryCatch(httr2::resp_body_json(resp), error = \(e) list())

  if (httr2::resp_status(resp) != 200) {
    limit <- .github_limit(resp)
    if (!is.null(limit)) {
      message(limit)
    } else {
      message(dir, ": ", contents$message)
    }
    # return NULL instead of error to handle rate limit exceeding at end of file list, will still return files up to that point
    return(NULL)
  }

  # a single file comes back as one object, not a list of them, and an
  # empty folder as an empty list; both stopped the listing (U48)
  if (!is.null(contents$name)) contents <- list(contents)
  if (length(contents) == 0) return(NULL)

  files <- lapply(contents, \(file) {
    data.frame(
      repo = repo,
      clean_repo = clean_repo,
      name = file$name,
      path = file$path,
      download_url = ifelse(is.null(file$download_url), NA, file$download_url),
      ft = file$type,
      size = file$size
    )
  }) |> do.call(rbind, args = _)

  # fix double slashes
  files$name <- files$name |>
    gsub("/+", "/", x = _) |>
    gsub("^/|/$", "", x = _)

  files <- sort_by(files, files$path)
  files$ext <- strsplit(files$name, "\\.") |>
    sapply(\(x) {
      if (length(x) < 2) {
        return("")
      }
      x[[length(x)]]
    }) |>
    tolower()
  files <- dplyr::left_join(files, metacheck::file_types, by = "ext")
  # a folder is "dir"; a file whose extension is not in `file_types` keeps a
  # missing type, as in every other archive
  is_dir <- is.na(files$type) & files$ft %in% "dir"
  files$type[is_dir] <- "dir"
  files$ft <- NULL

  # get dir contents if recursive ----
  if (isTRUE(recursive)) {
    subdirs <- files$path[files$type %in% "dir"]
    if (length(subdirs)) {
      dir_contents <- lapply(subdirs, \(subdir) {
        # message(subdir)
        .github_dir_files(repo, clean_repo, subdir, recursive = TRUE)
      }) |> do.call(rbind, args = _)

      files <- rbind(files, dir_contents)
    }
  }

  return(files)
}


#' Get GitHub repository files via the Git Trees API
#'
#' Fetches the complete file tree of a GitHub repository in two API calls
#' (repo metadata + recursive tree), rather than the N-request recursive
#' \code{/contents/} crawl used by \code{github_files()}.
#'
#' A repository is listed in full whatever its size, matching how every other
#' archive source (OSF, Zenodo, ResearchBox, PsychArchives, local) is treated.
#' Because the Git Trees API returns the whole tree in ONE request, listing a
#' large repository costs no more than listing a small one, so there is nothing
#' to protect against at this stage. What a repository's size does limit is how
#' much of it is DOWNLOADED, and that is handled downstream by
#' \code{download_repo_files()}'s per-file and per-repository budgets, which
#' fill smallest-file-first up to the cap and report what was omitted.
#'
#' The one case that still refuses is GitHub's own hard API limit: a tree with
#' more than 100,000 entries comes back flagged \code{truncated}, meaning the
#' response is incomplete. There is no way to list such a repository through
#' this endpoint, so it is reported rather than silently returning a partial
#' file list.
#'
#' @param repo GitHub repo URL or \code{"owner/repo"} string
#' @returns a list with:
#' \describe{
#'   \item{\code{gated}}{logical; \code{TRUE} only when the repository could
#'     not be listed at all (invalid/inaccessible, or a truncated tree)}
#'   \item{\code{reason}}{character reason, or \code{NA}}
#'   \item{\code{files}}{data.frame shaped like \code{github_files()} output
#'     (\code{repo}, \code{clean_repo}, \code{name}, \code{path},
#'     \code{download_url}, \code{size}, \code{ext}, \code{type}), or
#'     \code{NULL} when the tree could not be fetched}
#'   \item{\code{default_branch}}{character}
#'   \item{\code{license}}{character licence key, or NA}
#'   \item{\code{info}}{list with the repository's \code{full_name},
#'     \code{description}, \code{created} and \code{pushed} dates,
#'     \code{owner} and \code{owner_type}, \code{homepage}, \code{topics},
#'     \code{stars}, \code{forks} and \code{fork}, from the same metadata
#'     request; absent when that request failed}
#' }
#'
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   tree <- github_tree_files("scienceverse/metacheck")
#'   head(tree$files$name)
#' }
#' }
.github_api_base <- function() {
  sub("/+$", "", getOption("metacheck.github.api", "https://api.github.com"))
}

.github_raw_base <- function() {
  sub("/+$", "", getOption("metacheck.github.raw", "https://raw.githubusercontent.com"))
}

.github_meta_req <- function(clean_repo) {
  .mc_request(sprintf("%s/repos/%s", .github_api_base(), clean_repo)) |>
    .github_config() |>
    httr2::req_error(is_error = \(r) FALSE)
}

.github_tree_req <- function(clean_repo, default_branch) {
  .mc_request(
    sprintf("%s/repos/%s/git/trees/%s?recursive=1",
            .github_api_base(), clean_repo, default_branch)) |>
    .github_config() |>
    httr2::req_error(is_error = \(r) FALSE)
}

.github_parse_meta <- function(meta_resp) {
  meta           <- httr2::resp_body_json(meta_resp)
  default_branch <- meta$default_branch %||% "main"
  # %empty_or% (not %||%) because spdx_id can come back as a length-zero
  # value rather than NULL, which would otherwise propagate as a
  # length-zero "license" into the caller's vapply(..., character(1)).
  license <- .field_or_value(meta$license, "spdx_id") %empty_or% NA_character_
  chr1 <- \(v) if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1]])
  info <- list(
    full_name = chr1(meta$full_name), description = chr1(meta$description),
    created = substr(chr1(meta$created_at), 1, 10), pushed = substr(chr1(meta$pushed_at), 1, 10),
    owner = chr1(meta$owner$login), owner_type = chr1(meta$owner$type),
    homepage = chr1(meta$homepage),
    topics = if (length(meta$topics)) paste(unlist(meta$topics), collapse = "; ") else NA_character_,
    stars = chr1(meta$stargazers_count), forks = chr1(meta$forks_count), fork = chr1(meta$fork))
  list(default_branch = default_branch, license = license, info = info)
}

.github_parse_tree <- function(repo, clean_repo, tree_resp, default_branch, license, info) {
  limit <- if (!is.null(tree_resp)) .github_limit(tree_resp)
  if (!is.null(limit)) {
    return(list(gated = TRUE, reason = limit, files = NULL,
                default_branch = default_branch, license = license, info = info))
  }
  if (is.null(tree_resp) || httr2::resp_status(tree_resp) != 200) {
    crawled <- .github_crawl(repo, default_branch, license)
    crawled$info <- info
    return(crawled)
  }

  tree <- httr2::resp_body_json(tree_resp)
  if (isTRUE(tree$truncated)) {
    return(list(
      gated  = TRUE,
      reason = "GitHub repo tree truncated (>100 000 items); too large to list",
      files  = NULL, default_branch = default_branch, license = license, info = info))
  }

  blobs   <- Filter(\(x) x$type == "blob", tree$tree %||% list())
  # Symbolic links (mode 120000) are stored as a small text file holding the
  # path they point to, and their raw address serves that text: a check read
  # "../data/small.csv" as the file's content (#700). They are left out of the
  # files and returned as `links`, with their targets (.repo_links()).
  is_link <- vapply(blobs, \(x) identical(x$mode, "120000"), logical(1))
  link_paths <- vapply(blobs[is_link], \(x) x$path %empty_or% "", character(1))
  blobs   <- blobs[!is_link]
  paths <- vapply(blobs, \(x) x$path %empty_or% "", character(1))
  raw_root <- sprintf("%s/%s/%s/", .github_raw_base(), clean_repo, default_branch)
  files_df <- .tree_files_table(
    repo, clean_repo, paths,
    raw_base = raw_root,
    size = vapply(blobs, \(x) x$size %empty_or% NA_real_, numeric(1)),
    keep_ext = TRUE)

  links <- if (length(link_paths)) {
    enc_links <- vapply(strsplit(link_paths, "/", fixed = TRUE),
                        \(p) paste(utils::URLencode(p, reserved = TRUE), collapse = "/"), character(1))
    .repo_links(link_paths,
                all_paths = vapply(tree$tree, \(x) x$path %empty_or% "", character(1)),
                raw_urls = paste0(raw_root, enc_links))
  }

  list(gated = FALSE, reason = NA_character_,
       files = files_df, default_branch = default_branch, license = license, info = info,
       links = links)
}

github_tree_files <- function(repo) {
  invalid <- list(gated = TRUE,
                  reason = "invalid or inaccessible GitHub repository",
                  files  = NULL, default_branch = NA_character_,
                  license = NA_character_)

  # Text pattern only -- no HEAD request to the github.com page first (see
  # .github_repo_name()): the metadata request below answers "does this
  # repository exist?" itself, with a 404.
  # An account page is reachable; it is just not a repository (#485). Checked
  # first, because "github.com/orgs/OneZoom" also has the owner/repo shape.
  if (!is.null(.github_account_name(repo))) {
    invalid$reason <- "links to a GitHub account, not to a specific repository"
    return(invalid)
  }
  clean_repo <- .github_repo_name(repo)
  if (is.null(clean_repo)) return(invalid)

  # ── 1. Repo metadata (size + default branch, 1 request) ─────────────────────
  meta_resp <- tryCatch(
    .github_meta_req(clean_repo) |> .http_session_perform(),
    error = \(e) NULL)
  # 404 = no such repository, or a private one this token cannot see: the
  # same outcome the github.com HEAD check used to report before this request
  # was ever made. Any OTHER failure (403/429 rate limit, 5xx, no connection)
  # says nothing about the repository, so it still falls through to the
  # github_files() crawl below, as before.
  if (!is.null(meta_resp) && httr2::resp_status(meta_resp) == 404) return(invalid)
  # GitHub's limit (60 requests per hour without a key, 5,000 with one) makes
  # the repository "not listed", not empty: the crawl below would be refused
  # too, and its empty result read as a repository without files.
  limit <- if (!is.null(meta_resp)) .github_limit(meta_resp)
  if (!is.null(limit)) {
    return(list(gated = TRUE, reason = limit, files = NULL,
                default_branch = NA_character_, license = NA_character_))
  }
  if (is.null(meta_resp) || httr2::resp_status(meta_resp) != 200) {
    return(.github_crawl(repo, "main", NA_character_))
  }

  parsed <- .github_parse_meta(meta_resp)

  # ── 2. Git tree (recursive, 1 request) ──────────────────────────────────────
  tree_resp <- tryCatch(
    .github_tree_req(clean_repo, parsed$default_branch) |> .http_session_perform(),
    error = \(e) NULL)

  .github_parse_tree(repo, clean_repo, tree_resp,
                     parsed$default_branch, parsed$license, parsed$info)
}
attr(github_tree_files, "mc_native") <- TRUE

# Fetch GitHub repo metadata and recursive file trees for multiple URLs in two
# parallel waves (wave 1: /repos/<owner>/<repo>; wave 2: /git/trees/<branch>),
# preserving exact per-URL caching, unhyphenated-link fallback, and result order.
.github_tree_files_many <- function(urls, cache = FALSE, max_active = 5L) {
  n <- length(urls)
  if (n == 0L) return(list())

  fetch_one <- function(url) {
    cached <- if (isTRUE(cache)) .repo_info_cache_get("github", url) else NULL
    if (!is.null(cached) && !is.null(cached$info)) return(cached)
    result <- tryCatch(
      github_tree_files(url),
      error = \(e) list(gated = TRUE, reason = conditionMessage(e),
                        files = NULL, default_branch = NA_character_))
    if (identical(result$reason, "invalid or inaccessible GitHub repository")) {
      alt <- .repo_link_unhyphenated(url, github_repo)
      if (!is.null(alt)) {
        alt_result <- tryCatch(github_tree_files(alt), error = \(e) NULL)
        if (!is.null(alt_result) && !isTRUE(alt_result$gated)) {
          result <- alt_result
          result$repo_url <- alt
        }
      }
    }
    if (isTRUE(cache) && .repo_info_list_ok(result)) {
      .repo_info_cache_put("github", url, result)
    }
    result
  }

  if (!.http_use_parallel() || n < 2L || !.is_native_fn(github_tree_files)) {
    return(lapply(urls, fetch_one))
  }

  invalid <- list(gated = TRUE,
                  reason = "invalid or inaccessible GitHub repository",
                  files  = NULL, default_branch = NA_character_,
                  license = NA_character_)

  out <- vector("list", n)
  need_idx <- integer(0)
  clean_repos <- character(n)
  from_cache <- logical(n)

  for (i in seq_len(n)) {
    url <- urls[[i]]
    cached <- if (isTRUE(cache)) .repo_info_cache_get("github", url) else NULL
    if (!is.null(cached) && !is.null(cached$info)) {
      out[[i]] <- cached
      from_cache[[i]] <- TRUE
      next
    }
    if (!is.null(.github_account_name(url))) {
      res <- invalid
      res$reason <- "links to a GitHub account, not to a specific repository"
      out[[i]] <- res
      next
    }
    cr <- .github_repo_name(url)
    if (is.null(cr)) {
      out[[i]] <- invalid
      next
    }
    clean_repos[[i]] <- cr
    need_idx <- c(need_idx, i)
  }

  if (length(need_idx) > 0L) {
    # Wave 1: repo metadata
    meta_reqs <- lapply(need_idx, \(i) .github_meta_req(clean_repos[[i]]))
    meta_resps <- .http_session_perform_parallel(meta_reqs, max_active = max_active)

    tree_idx <- integer(0)
    tree_meta <- list()
    tree_reqs <- list()

    for (k in seq_along(need_idx)) {
      i <- need_idx[[k]]
      url <- urls[[i]]
      meta_resp <- meta_resps[[k]]
      if (!is.null(meta_resp) && httr2::resp_status(meta_resp) == 404L) {
        result <- invalid
        alt <- .repo_link_unhyphenated(url, github_repo)
        if (!is.null(alt)) {
          alt_result <- tryCatch(github_tree_files(alt), error = \(e) NULL)
          if (!is.null(alt_result) && !isTRUE(alt_result$gated)) {
            result <- alt_result
            result$repo_url <- alt
          }
        }
        out[[i]] <- result
        next
      }
      limit <- if (!is.null(meta_resp)) .github_limit(meta_resp)
      if (!is.null(limit)) {
        out[[i]] <- list(gated = TRUE, reason = limit, files = NULL,
                         default_branch = NA_character_, license = NA_character_)
        next
      }
      if (is.null(meta_resp) || httr2::resp_status(meta_resp) != 200L) {
        out[[i]] <- tryCatch(
          .github_crawl(url, "main", NA_character_),
          error = \(e) list(gated = TRUE, reason = conditionMessage(e),
                            files = NULL, default_branch = NA_character_))
        next
      }
      parsed <- tryCatch(.github_parse_meta(meta_resp), error = \(e) NULL)
      if (is.null(parsed)) {
        out[[i]] <- invalid
        next
      }
      tree_idx <- c(tree_idx, i)
      tree_meta[[length(tree_meta) + 1L]] <- parsed
      tree_reqs[[length(tree_reqs) + 1L]] <- .github_tree_req(clean_repos[[i]], parsed$default_branch)
    }

    # Wave 2: recursive trees
    if (length(tree_idx) > 0L) {
      tree_resps <- .http_session_perform_parallel(tree_reqs, max_active = max_active)
      for (k in seq_along(tree_idx)) {
        i <- tree_idx[[k]]
        p <- tree_meta[[k]]
        out[[i]] <- tryCatch(
          .github_parse_tree(urls[[i]], clean_repos[[i]], tree_resps[[k]],
                             p$default_branch, p$license, p$info),
          error = \(e) list(gated = TRUE, reason = conditionMessage(e),
                            files = NULL, default_branch = NA_character_))
      }
    }

    if (isTRUE(cache)) {
      for (i in need_idx) {
        if (!is.null(out[[i]]) && .repo_info_list_ok(out[[i]])) {
          .repo_info_cache_put("github", urls[[i]], out[[i]])
        }
      }
    }
  }

  out
}

# The table of files of a GitHub or GitLab tree listing: repo, clean_repo,
# name, path, download_url, size and type (from metacheck::file_types, NA
# for an extension that is not in it). `paths` are the files' paths,
# `raw_base` the address their paths are added to, `size` their sizes. With
# `keep_ext`, the extension is kept as the column `ext` before `type`, where
# github_files() has it: github_tree_files() gave `ext` only when it had to
# list the repository folder by folder with github_files().
.tree_files_table <- function(repo, clean_repo, paths, raw_base, size = NA_real_, keep_ext = FALSE) {
  if (length(paths) == 0) {
    out <- data.frame(
      repo = character(0), clean_repo = character(0), name = character(0),
      path = character(0), download_url = character(0), size = numeric(0),
      ext = character(0), type = character(0))
    if (!keep_ext) out$ext <- NULL
    return(out)
  }
  # each part of the path encoded (a space, "#", "?", "%" or "+" in a
  # folder or file name), the slashes kept; `path` and `name` stay as they
  # are, as the cache's file names and the paths a paper's code reads are
  # built from them. Unencoded, curl refused every address with a space,
  # and 184 files of one OSF project's GitHub storage were lost (#667).
  enc_paths <- vapply(strsplit(paths, "/", fixed = TRUE),
                      \(p) paste(utils::URLencode(p, reserved = TRUE), collapse = "/"), character(1))
  files_df <- data.frame(
    repo = repo,
    clean_repo = clean_repo,
    name = basename(paths),
    path = paths,
    download_url = paste0(raw_base, enc_paths),
    size = size)
  files_df$ext <- tolower(tools::file_ext(files_df$name))
  files_df <- dplyr::left_join(files_df, metacheck::file_types, by = "ext")
  if (!keep_ext) files_df$ext <- NULL
  files_df
}

# The symbolic links of a repository listing, as a data frame: path, target
# (the path the link holds, NA when it could not be read) and broken (TRUE
# when the target is not in the repository, NA when unknown). `link_paths` are
# the links' paths, `all_paths` every path of the listing (files and folders),
# `raw_urls` the addresses that serve each link's text. At most `max_links`
# targets are read, one request each (#700); `targets` gives them instead.
.repo_links <- function(link_paths, all_paths, raw_urls, max_links = 50L, targets = NULL) {
  n <- length(link_paths)
  target <- targets %||% rep(NA_character_, n)
  if (is.null(targets) && n > 0L) {
    m <- min(n, max_links)
    reqs <- lapply(seq_len(m), function(i) {
      tryCatch(
        httr2::request(raw_urls[i]) |>
          httr2::req_timeout(20) |>
          httr2::req_error(is_error = \(r) FALSE),
        error = function(e) NULL
      )
    })
    resps <- .http_session_perform_parallel(reqs, max_active = 8L)
    for (i in seq_len(m)) {
      r <- resps[[i]]
      if (inherits(r, "httr2_response") && httr2::resp_status(r) >= 200L && httr2::resp_status(r) < 300L) {
        target[i] <- tryCatch(trimws(httr2::resp_body_string(r)), error = function(e) NA_character_)
      }
    }
  }
  # the target from the link's own folder; NA when it leaves the repository
  resolved <- vapply(seq_len(n), function(i) {
    if (is.na(target[i]) || startsWith(target[i], "/")) return(NA_character_)
    parts <- c(strsplit(dirname(link_paths[i]), "/", fixed = TRUE)[[1]],
               strsplit(target[i], "/", fixed = TRUE)[[1]])
    out <- character(0)
    for (p in parts) {
      if (p %in% c("", ".")) next
      if (p == "..") {
        if (!length(out)) return(NA_character_)
        out <- out[-length(out)]
      } else out <- c(out, p)
    }
    paste(out, collapse = "/")
  }, character(1))
  data.frame(path = link_paths, target = target,
             broken = ifelse(is.na(target), NA, !resolved %in% all_paths))
}


# The /contents/ crawl of github_files(), for when the tree could not be
# fetched. A crawl that GitHub's limit stopped is "not listed", like the tree
# requests above, rather than a repository without files.
.github_crawl <- function(repo, default_branch, license) {
  files_df <- tryCatch(github_files(repo, recursive = TRUE), error = \(e) NULL)
  problem <- .key_problem("github")
  if (is.null(files_df) && identical(problem$problem, "limit")) {
    return(list(gated = TRUE, files = NULL,
                reason = paste0("API rate limit exhausted: ",
                                .key_problem_message("github", "limit", problem$until)),
                default_branch = default_branch, license = license))
  }
  list(gated = FALSE, reason = NA_character_, files = files_df,
       default_branch = default_branch, license = license)
}

# The message for a response refused because GitHub's limit was reached
# (recorded, see .key_limit_reached()), or NULL for any other response.
# GitHub answers 403 or 429 with x-ratelimit-remaining 0 and the end of the
# hour in x-ratelimit-reset; its secondary limit (too many requests at once)
# answers the same statuses with retry-after instead.
# The name a GitHub account gives itself (a person's, "Anna Wierczeiko", or
# an organisation's, "Bourne & Mura Computational Biosciences Lab"), one
# request to /users/<login> per account. Its repository's record gives only
# the login. NA when the account gives no name or the request fails; kept for
# the session, and in the lasting cache when `cache` is TRUE (a failed
# request is kept in neither, so it is asked again).
.github_owner_memo <- new.env(parent = emptyenv())
.github_owner_names <- function(logins, cache = FALSE) {
  logins <- as.character(logins)
  out <- rep(NA_character_, length(logins))
  non_empty <- logins[!is.na(logins) & nzchar(logins)]
  if (!length(non_empty)) return(out)
  # GitHub logins are case-insensitive: keep first spelling per lowercased key
  uniq <- non_empty[!duplicated(tolower(non_empty))]
  logins_lower <- tolower(logins)

  need_lg <- character(0)
  for (lg in uniq) {
    key <- tolower(lg)
    nm <- .github_owner_memo[[key]]
    if (is.null(nm) && isTRUE(cache)) {
      hit <- .repo_info_cache_get("github_user", key)
      if (is.list(hit) && "name" %in% names(hit)) nm <- hit$name
    }
    if (is.null(nm)) {
      need_lg <- c(need_lg, lg)
    } else {
      out[!is.na(logins_lower) & logins_lower == key] <- nm
    }
  }

  if (length(need_lg) > 0L) {
    reqs <- lapply(need_lg, function(lg) {
      tryCatch(
        .mc_request(sprintf("%s/users/%s", .github_api_base(), utils::URLencode(lg, reserved = TRUE))) |>
          .github_config() |>
          httr2::req_error(is_error = \(r) FALSE),
        error = \(e) NULL
      )
    })
    resps <- .http_session_perform_parallel(reqs, max_active = 6L)
    for (k in seq_along(need_lg)) {
      lg <- need_lg[[k]]
      key <- tolower(lg)
      resp <- resps[[k]]
      if (inherits(resp, "httr2_response") && httr2::resp_status(resp) %in% c(200L, 404L)) {
        body <- if (httr2::resp_status(resp) == 200L) tryCatch(httr2::resp_body_json(resp), error = \(e) list()) else list()
        v <- body$name
        nm <- if (is.null(v) || !length(v) || is.na(v[[1]]) || !nzchar(trimws(v[[1]]))) NA_character_ else as.character(v[[1]])
        assign(key, nm, envir = .github_owner_memo)
        if (isTRUE(cache)) .repo_info_cache_put("github_user", key, list(name = nm))
      } else {
        nm <- NA_character_
      }
      out[!is.na(logins_lower) & logins_lower == key] <- nm
    }
  }
  out
}

.github_limit <- function(resp) {
  if (!httr2::resp_status(resp) %in% c(403L, 429L)) return(NULL)
  remaining <- httr2::resp_header(resp, "x-ratelimit-remaining")
  reset <- suppressWarnings(as.numeric(httr2::resp_header(resp, "x-ratelimit-reset")))
  wait <- suppressWarnings(as.numeric(httr2::resp_header(resp, "retry-after")))
  if (!identical(remaining, "0") && length(wait) == 0) return(NULL)
  until <- if (length(reset) == 1 && !is.na(reset)) {
    as.POSIXct(reset, origin = "1970-01-01")
  } else if (length(wait) == 1 && !is.na(wait)) {
    Sys.time() + wait
  } else NA
  .key_limit_reached("github", until)
}

#' GitHub Configuration
#'
#' Adds GitHub auth and accept headers to an httr2 request. The key is the
#' one [github_pat()] returns, left out when GitHub refuses it (see
#' [api_key_status()]).
#'
#' @param req an httr2 request object
#'
#' @returns the modified request
#'
#' @keywords internal
.github_config <- function(req) {
  token <- .key_use("github", check = .github_key_check)

  req <- req |>
    httr2::req_headers(
      Accept = "application/vnd.github.v3+json",
      `User-Agent` = "scienceverse/metacheck"
    )

  if (nzchar(token)) {
    req <- req |>
      httr2::req_headers(Authorization = paste("token", token))
  }

  return(req)
}

# GitHub's /rate_limit does not count toward the limit.
.github_key_check <- function(key) {
  .key_check_request("https://api.github.com/rate_limit",
                     list(Authorization = paste("token", key)))
}

#' Set or get a GitHub token
#'
#' A token raises GitHub's limit from 60 to 5,000 requests per hour. A
#' fine-grained token with access to public repositories only reads nothing
#' that is not public: make one at
#' <https://github.com/settings/personal-access-tokens/new>, choose "Public
#' repositories" under "Repository access", and add no permissions.
#'
#' Without a token set here, the token is found the way git finds one: the
#' `GITHUB_PAT` environment variable, else git's credential store (see
#' [gitcreds::gitcreds_get()]). Store it in your `.Renviron` file as
#' `GITHUB_PAT="your-token"` so it is read every time R starts.
#'
#' @param pat the token to set, or NULL to get the current token
#'
#' @returns the current token (character; `""` when none is set)
#' @export
#'
#' @examples
#' \dontrun{
#' github_pat()
#' }
github_pat <- function(pat = NULL) {
  opt <- "metacheck.github.pat"
  if (is.null(pat)) {
    set <- getOption(opt) %||% ""
    if (nzchar(set)) return(set)
    token <- tryCatch(gitcreds::gitcreds_get(), error = \(e) NULL)
    return(token$password %||% "")
  }
  if (!is.character(pat) || length(pat) != 1 || is.na(pat)) {
    stop("Set github_pat with a single string containing your GitHub token",
         call. = FALSE)
  }
  options(metacheck.github.pat = pat)
  invisible(pat)
}

#' Get Languages from GitHub Repo
#'
#' @param repo The URL of the repository (in the format "username/repo" or "https://github.com/username/repo")
#'
#' @returns vector of languages
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   tryCatch(github_languages("scienceverse/metacheck"),
#'            error = function(e) message(conditionMessage(e)))
#' }
#' }
github_languages <- function(repo) {
  if (length(repo) > 1) {
    res <- lapply(repo, github_languages)
    tbl <- do.call(dplyr::bind_rows, res)
    return(tbl)
  }

  repo <- github_repo(repo)
  if (is.null(repo)) {
    return(NULL)
  }

  url <- sprintf(
    "https://api.github.com/repos/%s/languages",
    repo
  )

  resp <- .mc_request(url) |>
    .github_config() |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_perform()
  languages <- tryCatch(httr2::resp_body_json(resp), error = \(e) list())
  # an error answer's fields ("message", "documentation_url") are no languages (U48)
  if (httr2::resp_status(resp) != 200) languages <- list()
  if (length(languages)) {
    lang_df <- data.frame(
      repo = repo,
      language = names(languages),
      bytes = unlist(languages),
      row.names = NULL
    )
  } else {
    lang_df <- data.frame(
      repo = repo,
      language = NA_character_,
      bytes = NA_real_,
      row.names = NULL
    )
  }

  return(lang_df)
}
