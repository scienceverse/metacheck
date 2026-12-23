#' List available paper corpora
#'
#' Queries the GitHub Releases API for the scienceverse/papers repository and
#' returns a table of available paper corpora that can be loaded with
#' [papers_load()].
#'
#' @param repo GitHub repository in "owner/repo" format; a private
#'   repository needs a GitHub token with access to it (see [github_pat()])
#'
#' @returns a data frame with columns `name`, `tag`, `size_mb`, and `cached`
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   tryCatch(papers_available(), error = function(e) message(conditionMessage(e)))
#' }
#' }
papers_available <- function(repo = "scienceverse/papers") {
  assets <- .papers_release_assets(repo)
  cache_dir <- .papers_cache_dir()

  corpus_name <- tools::file_path_sans_ext(assets$name)
  data.frame(
    name    = corpus_name,
    tag     = assets$tag,
    size_mb = round(assets$size / 1e6, 1),
    # paste0(character(0), ".rds") is ".rds": one value for no corpora (U18)
    cached  = if (length(corpus_name)) file.exists(file.path(cache_dir, paste0(corpus_name, ".rds"))) else logical(0)
  )
}


#' Load a paper corpus
#'
#' Downloads a paper corpus RDS file from the scienceverse/papers GitHub
#' repository and loads it into R as a paperlist object. By default the file
#' is downloaded to a temporary location and discarded after loading, which
#' is the right choice for one-off use. Set `cache = TRUE` to save it
#' permanently in the user data directory instead, so subsequent calls reuse
#' the cached copy rather than re-downloading. Use [papers_remove()] to
#' delete a cached corpus.
#'
#' Many corpora come in two versions: one read from the publisher's full-text
#' XML and one read from the PDFs, converted by Grobid. The XML holds the text
#' as the publisher wrote it, so `papers_load("joc")` loads the XML version
#' (`joc_xml`) when there is one, and otherwise the version from the PDFs. The
#' XML version can hold fewer papers, because not every paper has XML; use
#' `version = "grobid"` for the version from the PDFs. A full name, such as
#' `"joc_xml_publisher"`, always loads that version. A message says which
#' version was loaded.
#'
#' With `cache = TRUE`, a corpus of which only the version from the PDFs is
#' cached is looked up online first, to see whether there is an XML version;
#' the cached version is used when there is none or GitHub cannot be reached.
#'
#' A corpus in a private repository (such as `scienceverse/papers_private`)
#' is read with the GitHub token [github_pat()] returns, which needs access
#' to that repository.
#'
#' @param name name of the corpus, without the `.rds` extension
#'   (see [papers_available()]); without `_xml` at the end, `version` decides
#'   which version is loaded
#' @param repo GitHub repository in "owner/repo" format; a private
#'   repository needs a GitHub token with access to it (see [github_pat()])
#' @param cache whether to save the corpus to the user data directory for
#'   reuse across sessions, instead of downloading it fresh each time
#' @param overwrite whether to re-download if already cached (only relevant
#'   when `cache = TRUE`)
#' @param version `"xml"` (default) for the version read from the publisher's
#'   XML when there is one, or `"grobid"` for the version from the PDFs
#'
#' @returns a paperlist object
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   collabra <- tryCatch(papers_load("collabra"),
#'                        error = function(e) message(conditionMessage(e)))
#'
#'   # the version from the PDFs, of a corpus that also has XML
#'   joc <- tryCatch(papers_load("joc", version = "grobid"),
#'                   error = function(e) message(conditionMessage(e)))
#' }
#' }
papers_load <- function(name,
                         repo = "scienceverse/papers",
                         cache = FALSE,
                         overwrite = FALSE,
                         version = c("xml", "grobid")) {
  version <- match.arg(version)
  if (version == "grobid" && .papers_is_xml(name)) {
    stop("'", name, "' is a version read from XML; use version = \"grobid\" ",
         "with the name of the corpus, '", sub(.papers_xml_pattern, "", name),
         "'.", call. = FALSE)
  }

  # the names to look for, the preferred version first
  wanted <- .papers_versions(name, version)
  cache_dir <- .papers_cache_dir()
  cache_path <- file.path(cache_dir, paste0(wanted, ".rds"))
  use_cache <- cache && !overwrite
  cached <- if (use_cache) wanted[file.exists(cache_path)] else character(0)

  if (wanted[[1]] %in% cached) {
    return(.papers_load_cached(wanted[[1]], cache_dir))
  }

  assets <- tryCatch(.papers_release_assets(repo), error = \(e) {
    if (!length(cached)) stop(conditionMessage(e), call. = FALSE)
    message("Could not look for an XML version of ", name, ": ",
            conditionMessage(e))
    NULL
  })
  if (is.null(assets)) return(.papers_load_cached(cached[[1]], cache_dir))

  corpus_names <- tools::file_path_sans_ext(assets$name)
  found <- wanted[wanted %in% corpus_names]

  if (!length(found)) {
    # a corpus that is cached but no longer (or not) in this repository
    if (length(cached)) return(.papers_load_cached(cached[[1]], cache_dir))
    available <- paste(corpus_names, collapse = ", ")
    hint <- if (version == "grobid" &&
                any(.papers_versions(name) %in% corpus_names)) {
      paste0("'", name, "' has no version from PDFs, only from XML. ")
    } else ""
    stop("'", name, "' not found in releases of ", repo, ". ", hint,
         "Available: ", available, call. = FALSE)
  }

  # a corpus asked for without "_xml", of which there is also a version from
  # the PDFs
  other <- if (found[[1]] != name && name %in% corpus_names) name
  name <- found[[1]]
  if (name %in% cached) return(.papers_load_cached(name, cache_dir))

  cache_path <- file.path(cache_dir, paste0(name, ".rds"))
  entry <- assets[corpus_names == name, ]

  size_mb <- round(entry$size[[1]] / 1e6, 1)
  message("Downloading ", name, " (", size_mb, " MB) ...")

  tmp <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)

  # a private repository's file can only be downloaded through the API, with
  # the token (#369); GitHub then sends the request on to where the file is
  # stored, and the token is not sent there
  token <- .key_use("github", check = .github_key_check)
  if (nzchar(token) && !is.na(entry$api_url[[1]])) {
    req <- .mc_request(entry$api_url[[1]]) |>
      .github_config() |>
      httr2::req_headers(Accept = "application/octet-stream")
  } else {
    req <- .mc_request(entry$download_url[[1]])
  }
  req <- httr2::req_error(req, is_error = \(r) FALSE)
  if (verbose()) req <- httr2::req_progress(req, type = "down")

  resp <- tryCatch(
    httr2::req_perform(req, path = tmp),
    error = \(e) stop("Download failed: ", e$message, call. = FALSE)
  )

  if (httr2::resp_status(resp) != 200) {
    stop("Download failed (status ", httr2::resp_status(resp), "): ",
         entry$download_url[[1]], call. = FALSE)
  }

  if (cache) {
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    file.copy(tmp, cache_path, overwrite = TRUE)
    message("Cached to ", cache_path)
  }

  message("Loading ", name, " ...")
  papers <- .paper_repair_text(readRDS(tmp))
  .papers_version_message(name, papers, other)
  papers
}


#' Remove a cached paper corpus
#'
#' Deletes the locally cached RDS file for a corpus to free disk space. With
#' the name of a corpus (`"joc"`), all its cached versions are deleted, also
#' those read from XML (`joc_xml`); with the full name of an XML version, only
#' that version.
#'
#' @param name name of the corpus (see [papers_available()])
#'
#' @returns `TRUE` invisibly if deleted, `FALSE` if not cached
#' @export
#'
#' @examples
#' \dontrun{
#' papers_remove("collabra")
#' }
papers_remove <- function(name) {
  cache_dir <- .papers_cache_dir()
  versions <- .papers_versions(name)
  path <- file.path(cache_dir, paste0(versions, ".rds"))
  cached <- file.exists(path)

  if (!any(cached)) {
    message("'", name, "' is not cached; nothing to remove.")
    return(invisible(FALSE))
  }

  unlink(path[cached])
  message("Removed cached corpus: ", paste(versions[cached], collapse = ", "))
  invisible(TRUE)
}


#' Get a paper corpus's Dublin Core metadata
#'
#' Fetches and parses `metadata.json` for a corpus from the scienceverse/papers
#' GitHub repository. This file documents provenance that is not stored in the
#' corpus `.rds` itself: how the corpus was built, what years/license it
#' covers, and so on. See each corpus's `README.md` on the
#' [papers repository](https://github.com/scienceverse/papers) for a fuller
#' narrative description, including known gaps and data-quality caveats.
#'
#' @param name name of the corpus (see [papers_available()])
#' @param repo GitHub repository in "owner/repo" format; a private
#'   repository needs a GitHub token with access to it (see [github_pat()])
#'
#' @returns a named list of the corpus's Dublin Core metadata fields (colons
#'   in the original `dc:field` names are replaced with underscores, e.g.
#'   `dc:title` becomes `dc_title`)
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.github.com")) {
#'   # GitHub can refuse when its request limit is reached; then this says why
#'   meta <- tryCatch(papers_metadata("jdm"),
#'                    error = function(e) message(conditionMessage(e)))
#'   if (!is.null(meta)) meta$dc_coverage
#' }
#' }
papers_metadata <- function(name, repo = "scienceverse/papers") {
  url <- sprintf(
    "https://raw.githubusercontent.com/%s/main/%s/metadata.json", repo, name
  )

  resp <- tryCatch(
    .mc_request(url) |>
      .github_config() |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform(),
    error = \(e) stop("Could not reach GitHub: ", e$message, call. = FALSE)
  )

  if (httr2::resp_status(resp) == 404) {
    avail <- paste(papers_available(repo)$name, collapse = ", ")
    stop("No metadata.json found for '", name, "' in ", repo, ". ",
         "Available: ", avail, call. = FALSE)
  }
  if (httr2::resp_status(resp) != 200) {
    stop("GitHub error (status ", httr2::resp_status(resp), "): ", url,
         call. = FALSE)
  }

  # raw.githubusercontent.com serves .json files as text/plain, so the
  # content-type check in resp_body_json() must be disabled
  meta <- httr2::resp_body_json(resp, check_type = FALSE, simplifyVector = TRUE)
  names(meta) <- gsub(":", "_", names(meta), fixed = TRUE)
  meta
}


# ----- internal helpers ------------------------------------------------------

#' @keywords internal
.papers_cache_dir <- function() {
  tools::R_user_dir("metacheck", "data") |>
    file.path("papers")
}

# the end of the name of a version read from XML: joc_xml, joc_xml_publisher,
# glasgow_spn_xml_europepmc
.papers_xml_pattern <- "_xml(_[a-z]+)?$"

#' @keywords internal
.papers_is_xml <- function(name) grepl(.papers_xml_pattern, name)

#' The versions of a corpus, the preferred one first
#'
#' `_xml` comes before `_xml_publisher`, the publisher's own version of the
#' same XML, because in the open corpora it covers as many papers or more.
#'
#' @returns a character vector of names; only `name` itself when it is the
#'   full name of an XML version or the version from the PDFs is asked for
#' @keywords internal
.papers_versions <- function(name, version = "xml") {
  if (version == "grobid" || .papers_is_xml(name)) return(name)
  c(paste0(name, c("_xml", "_xml_publisher", "_xml_europepmc")), name)
}

#' @keywords internal
.papers_load_cached <- function(name, cache_dir) {
  message("Loading cached ", name, " ...")
  # a corpus saved before the repair of split links (see .repair_links())
  papers <- .paper_repair_text(
    readRDS(file.path(cache_dir, paste0(name, ".rds"))))
  .papers_version_message(name, papers)
  papers
}

#' Say which version of a corpus was loaded
#'
#' @param name full name of the version
#' @param papers the paperlist
#' @param other name of the version from the PDFs, if it was not the one asked
#'   for by its full name
#' @keywords internal
.papers_version_message <- function(name, papers, other = NULL) {
  message("Loaded ", name, ": ", length(papers), " papers",
          if (.papers_is_xml(name)) ", read from the publisher's XML", ".",
          if (!is.null(other)) {
            paste0(" The version from the PDFs can hold more papers: ",
                   "papers_load(\"", other, "\", version = \"grobid\").")
          })
}

#' Fetch all RDS release assets from a GitHub repo
#'
#' Queries all releases (not just the latest) so corpora can be spread across
#' multiple releases. Release tags follow a `{corpus}-{date}` convention
#' (e.g. `collabra-2026-06-18`); if a corpus has been re-released under a new
#' tag (e.g. to fix a mistake in an older, now-immutable release), only the
#' most recently published release for that corpus family is kept. Drafts,
#' which GitHub shows to people who can change the repository, are left out.
#' Returns one row per .rds asset.
#'
#' @returns a data frame with columns `name`, `tag`, `size`, `download_url`
#'   and `api_url` (the address a private repository's file is downloaded
#'   from, with a token), one row per .rds asset (no rows when there is none)
#' @keywords internal
.papers_release_assets <- function(repo = "scienceverse/papers") {
  # GitHub gives 30 releases at a time unless asked for more, and 100 at most
  releases <- list()
  page <- 1
  repeat {
    new <- .papers_releases_page(repo, page)
    releases <- c(releases, new)
    if (length(new) < 100) break
    page <- page + 1
  }

  # a draft has no publication date, and its files cannot be downloaded by all
  releases <- Filter(\(rel) !isTRUE(rel$draft), releases)

  if (length(releases) == 0) {
    return(data.frame(name = character(0), tag = character(0),
                      size = integer(0), download_url = character(0),
                      api_url = character(0)))
  }

  # keep only the most recently published release per corpus family
  # (tag minus its trailing -YYYY-MM-DD date)
  tags <- sapply(releases, `[[`, "tag_name")
  published <- sapply(releases, `[[`, "published_at")
  family <- sub("-\\d{4}-\\d{2}-\\d{2}$", "", tags)
  newest <- order(published, decreasing = TRUE)
  releases <- releases[newest][!duplicated(family[newest])]

  rows <- lapply(releases, \(rel) {
    tag <- rel$tag_name
    assets <- rel$assets
    if (length(assets) == 0) return(NULL)
    rds <- Filter(\(a) grepl("\\.rds$", a$name, ignore.case = TRUE), assets)
    if (length(rds) == 0) return(NULL)
    data.frame(
      name         = sapply(rds, `[[`, "name"),
      tag          = tag,
      size         = sapply(rds, `[[`, "size"),
      download_url = sapply(rds, `[[`, "browser_download_url"),
      api_url      = vapply(rds, \(a) a$url %||% NA_character_, character(1))
    )
  })

  out <- do.call(rbind, Filter(Negate(is.null), rows))
  # no release with an .rds file: an empty table, as for no releases; NULL here
  # stopped papers_available() and then papers_load() (U18)
  if (is.null(out)) out <- data.frame(name = character(0), tag = character(0),
                                      size = numeric(0), download_url = character(0),
                                      api_url = character(0))
  out
}

#' One page of at most 100 releases of a GitHub repo
#'
#' @keywords internal
.papers_releases_page <- function(repo, page = 1) {
  url <- sprintf("https://api.github.com/repos/%s/releases?per_page=100&page=%d",
                 repo, as.integer(page))

  resp <- tryCatch(
    .mc_request(url) |>
      .github_config() |>
      httr2::req_headers(Accept = "application/vnd.github+json") |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform(),
    error = \(e) stop("Could not reach GitHub API: ", e$message, call. = FALSE)
  )

  if (httr2::resp_status(resp) != 200) {
    # GitHub answers 404 for a private repository it is not shown
    hint <- if (httr2::resp_status(resp) == 404) {
      paste0(" If the repository is private, set a GitHub token with access ",
             "to it (see ?github_pat).")
    } else ""
    stop("GitHub API error (status ", httr2::resp_status(resp), "): ", url,
         hint, call. = FALSE)
  }

  httr2::resp_body_json(resp)
}
