#' Find Zenodo Links in Papers
#'
#' Get all Zenodo links: real hyperlinks from the paper's own `url` table,
#' plus a body-text fallback for a BARE mention (a DOI like
#' "10.5281/zenodo.1234567" is routinely cited without any URL scheme at all)
#' that the source PDF/HTML never encoded as an actual hyperlink — the `url`
#' table only ever contains links the source document itself made clickable.
#' Same two-tier approach `github_links()` uses for GitHub.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the Zenodo url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' zenodo_links(paper)
zenodo_links <- function(paper) {
  .zenodo_links_only(paper)
}

# Zenodo runs Invenio; other installations of it answer the same
# /api/records/<id> request (#636), in one of three record formats (checked
# 2026-11-13): Zenodo's (files a list of key/size/checksum/links$self),
# InvenioRDM's (files$entries, a file's bytes at links$content; Caltech's
# data.caltech.edu and most others), and an older Invenio's (filename/
# filesize/links$download; Hamburg's fdr.uni-hamburg.de). .invenio_files()
# reads all three into Zenodo's. A record on Zenodo keeps its numeric id
# ("2669586"); one on another host is "<host>/<id>"
# ("data.caltech.edu/j4k4w-p8331"). Zenodo's token is only ever sent to
# zenodo.org (repo-download.R), never to another installation.

# Invenio installations: Zenodo, Hamburg's research data repository (an older
# Invenio, whose search address answers differently, so the survey's check
# did not find it; its /api/records/<id> answers, checked 2026-11-13), and
# the hosts the repository survey found (R/repo-tables.R)
.invenio_hosts <- function() {
  c(
    "zenodo.org",                    # Zenodo (CERN)
    "fdr.uni-hamburg.de"             # Forschungsdaten-Repositorium, Universität Hamburg
  ) |>
    c(.invenio_hosts_survey()) |>
    unique()
}

#' Find Invenio Repository Links in Papers
#'
#' Get all links to records on Zenodo (see [zenodo_links()]) and on the other
#' Invenio installations in metacheck's list (Caltech's data repository,
#' CERN's, TU Wien's, Hamburg's, EUDAT's B2SHARE, ...): real hyperlinks from
#' the paper's own `url` table, bare mentions in the text, and DOIs under one
#' of these installations' DOI prefixes, which are looked up once at DataCite
#' to find the record's address; a DOI DataCite calls a publication is left
#' out, and a DOI under any other prefix is not looked up.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the record's url in the first (text) column, and
#'   `zenodo_url`, `zenodo_id` (the record id on Zenodo, `host/id` on
#'   another installation) and `zenodo_link`
#' @export
#'
#' @examples
#' paper <- demopaper()
#' invenio_links(paper)
invenio_links <- function(paper) {
  href <- text <- NULL
  zen <- .zenodo_links_only(paper)
  other <- setdiff(.invenio_hosts(), "zenodo.org")
  rx <- paste(gsub("\\.", "\\\\.", other), collapse = "|")
  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl(rx, href, ignore.case = TRUE))
  bare <- text_search(paper, paste0("(?:https?://)?(?:www\\.)?(?:", rx, ")/(?:records?|doi)/[-A-Za-z0-9.:/_]+[A-Za-z0-9]"),
                      return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))
  # a DOI under another installation's prefix, replaced by the address it is
  # registered with when that is on one of these hosts
  # Hamburg's prefix by hand, as Hamburg itself (see .invenio_hosts())
  pre <- unique(c("10.25592", .invenio_doi_prefixes()))
  by_doi <- NULL
  if (length(pre)) {
    doi_rx <- paste0("(?:https?://)?(?:dx\\.)?(?:doi\\.org/)?((?:", paste(gsub("\\.", "\\\\.", pre), collapse = "|"),
                     ")/[-._;()/:A-Za-z0-9]+[A-Za-z0-9])")
    by_doi <- text_search(paper, doi_rx, return = "match", perl = TRUE) |>
      dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))
    if (nrow(by_doi)) {
      doi <- sub(doi_rx, "\\1", by_doi$href, perl = TRUE, ignore.case = TRUE)
      by_doi$href <- vapply(doi, \(d) {
        u <- .repo_doi_url(d)$url
        if (!is.na(u) && .url_host_is(u, other)) u else NA_character_
      }, character(1), USE.NAMES = FALSE)
      by_doi <- by_doi[!is.na(by_doi$href), , drop = FALSE]
    }
  }
  more <- dplyr::bind_rows(found_href, bare, by_doi)
  if (nrow(more)) {
    more$href <- sub("/+$", "", more$href)
    # an address by DOI (data.caltech.edu/doi/10.22002/...) leads to the
    # record's own address: followed once
    by_doi_addr <- grepl("/doi/", more$href, fixed = TRUE)
    more$href[by_doi_addr] <- vapply(more$href[by_doi_addr], .invenio_record_url, character(1), USE.NAMES = FALSE)
    more <- unique(more)
    more$zenodo_url <- more$href
    more$zenodo_id <- .zenodo_id(more$zenodo_url)
    more$zenodo_link <- more$href
  }
  # a table without rows has empty logical columns, which cannot be joined
  # to text columns
  if (!nrow(more)) return(zen)
  if (!nrow(zen)) return(more)
  dplyr::bind_rows(zen, more) |> unique()
}

# The record address an Invenio "/doi/<doi>" address redirects to (one
# request), or the address as given when it cannot be followed
.invenio_record_url <- function(url) {
  u <- if (grepl("^https?://", url)) url else paste0("https://", url)
  r <- tryCatch(.mc_request(u) |> httr2::req_error(is_error = \(e) FALSE) |>
                  httr2::req_timeout(30) |> httr2::req_perform(), error = \(e) NULL)
  if (!is.null(r) && httr2::resp_status(r) == 200 && grepl("/records?/", r$url)) r$url else url
}

# Zenodo's own links and DOIs (zenodo_links())
.zenodo_links_only <- function(paper) {
  href <- text <- NULL

  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl("zenodo\\.org|10\\.5281/zenodo", href, ignore.case = TRUE))

  zen_bare_regex <- paste0(
    "(?:https?://)?zenodo\\.org/(?:record|records)/[0-9]+",
    "|(?:https?://)?(?:doi\\.org/)?10\\.5281/zenodo\\.[0-9]+"
  )
  other_zen <- text_search(paper, zen_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # See osf_links() for why this normalization is needed: a real hyperlink and
  # a bare body-text mention of the same repo commonly differ only by a
  # trailing slash, and left un-normalized that turns one repo into two
  # throughout repo_check.
  links <- dplyr::bind_rows(found_href, other_zen) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()

  links$zenodo_url <- links$href
  links$zenodo_id <- .zenodo_id(links$zenodo_url)
  links$zenodo_link <- ifelse(
    is.na(links$zenodo_id),
    NA_character_,
    paste0("https://doi.org/10.5281/zenodo.", links$zenodo_id)
  )

  return(links)
}

# A draft on Zenodo, not yet published, opens only through the link its owner
# shares for review: zenodo.org/records/<id>?preview=1&token=<token>. The
# record's address alone answers "not found" (preprint 44nea_v1). Zenodo's API
# gives the draft and its files at /api/records/<id>/draft with the same token,
# and each file at its links$self with the token added (checked 2026-12-24).
# The token of each record whose link has one is kept for the session, so a
# link to the same record without it reads the draft too.
.zenodo_draft_tokens <- new.env(parent = emptyenv())

# The draft token in each Zenodo link, NA for a link without one
.zenodo_draft_token <- function(url) {
  url <- gsub("&amp;", "&", as.character(url), fixed = TRUE)
  url[is.na(url)] <- ""
  rx <- "(?i)^(?:https?://)?(?:www\\.)?zenodo\\.org/(?:records?|uploads)/[0-9]+/?\\?(?:[^#\\s]*&)?token=([A-Za-z0-9._~-]+)"
  m <- regmatches(url, regexec(rx, url, perl = TRUE))
  vapply(m, \(x) if (length(x) >= 2) x[[2]] else NA_character_, character(1))
}

# Keep the draft tokens of the links given, under their record's id
.zenodo_draft_note <- function(urls) {
  urls <- as.character(urls)
  urls <- urls[!is.na(urls)]
  if (!length(urls)) return(invisible(NULL))
  tok <- .zenodo_draft_token(urls)
  ids <- .zenodo_id(urls)
  for (i in which(!is.na(tok) & !is.na(ids) & !grepl("/", ids, fixed = TRUE))) {
    assign(ids[[i]], tok[[i]], envir = .zenodo_draft_tokens)
  }
  invisible(NULL)
}

#' Get zenodo ID from URL
#'
#' @param zenodo_url a vector of URLs to zenodo repos
#'
#' @returns a character vector of IDs
#' @keywords internal
.zenodo_id <- function(zenodo_url) {
  if (length(zenodo_url) == 0) {
    return(character(0))
  }

  if (length(zenodo_url) > 1) {
    return(vapply(zenodo_url, .zenodo_id, character(1), USE.NAMES = FALSE))
  }

  # handle single zenodo_url ----
  zenodo_url <- trimws(as.character(zenodo_url))

  if (is.na(zenodo_url) || !nzchar(zenodo_url)) {
    return(NA_character_)
  }

  if (grepl("^[0-9]+$", zenodo_url)) {
    return(zenodo_url)
  }

  # a record on another Invenio installation (.invenio_hosts()): its address,
  # /records/<id>, /record/<id> or /api/records/<id>; a "<host>/<id>" key too.
  # The host is kept as the link writes it, "www." included: Hamburg's
  # answers only at www.fdr.uni-hamburg.de (checked 2026-11-13)
  other <- setdiff(.invenio_hosts(), "zenodo.org")
  if (length(other)) {
    m <- regmatches(zenodo_url, regexec(paste0(
      "(?i)^(?:https?://)?((?:www\\.)?(?:", paste(gsub("\\.", "\\\\.", other), collapse = "|"),
      "))/(?:(?:api/)?records?/)?([A-Za-z0-9]+(?:-[A-Za-z0-9]+)*)(?:[/?#].*)?$"), zenodo_url, perl = TRUE))[[1]]
    if (length(m) >= 3) return(paste0(tolower(m[[2]]), "/", m[[3]]))
  }

  patterns <- c(
    "10\\.5281/zenodo\\.([0-9]+)",
    "zenodo\\.org/(?:records?|uploads)/([0-9]+)",
    "zenodo\\.([0-9]+)"
  )

  for (pattern in patterns) {
    match <- regexec(pattern, zenodo_url, perl = TRUE, ignore.case = TRUE)
    groups <- regmatches(zenodo_url, match)[[1]]
    if (length(groups) >= 2) {
      return(groups[[2]])
    }
  }

  return(NA_character_)
}

#' Retrieve info from Zenodo by URL
#'
#' @param zenodo_url an Zenodo URL, or a table containing them (e.g., as created by `zenodo_links()`)
#' @param id_col the index or name of the column that contains Zenodo URLs, if id is a table
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a previously cached listing for a record
#'   already looked up (see [repo_info_cache_clear()]) instead of re-querying
#'   Zenodo's API. Off by default.
#'
#' @returns a data frame of information
#' @export
#' @examples
#' \donttest{
#' if (online("zenodo.org")) {
#'   # get info on one zenodo link
#'   zenodo_info("https://doi.org/10.5281/zenodo.18648142")
#' }
#' }
zenodo_info <- function(zenodo_url, id_col = 1, pb = NULL, cache = FALSE) {
  # only Zenodo's own records need Zenodo; a record on another Invenio
  # installation that does not answer gets an error row (.zenodo_info())
  urls <- if (is.data.frame(zenodo_url)) zenodo_url[[id_col]] else zenodo_url
  .zenodo_draft_note(urls)
  ids0 <- .zenodo_id(urls)
  if (any(!is.na(ids0) & !grepl("/", ids0, fixed = TRUE)) && !online("zenodo.org")) {
    stop("Zenodo.org seems to be offline")
  }

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Zenodo Retrieve"))
    on.exit(pb$terminate())
  }

  .repo_info_table(zenodo_url, id_col, url_col = "zenodo_url", id_name = "zenodo_id",
                   id_fun = .zenodo_id, fetch = .zenodo_info, label = "Zenodo",
                   unit = "file", cache = cache, pb = pb, cache_host = "zenodo",
                   need = "related",
                   # a draft is not stored: it can still change, and its
                   # listing is not the published record's
                   key = \(zenodo_id) if (is.null(.zenodo_draft_tokens[[zenodo_id]])) zenodo_id else NA_character_)
}

# The frame .zenodo_info() returns for a record it could not read, with the
# SAME columns as the frame it returns for a record it did read.
#
# The two used to differ: an unreadable record produced only `zenodo_id` (plus
# `error`), so a paper whose every Zenodo record came back unreadable yielded
# an `info` table with no doi/license/files columns at all. Callers build their
# own data.frames straight out of those columns (see `repo_check()`'s Zenodo
# block), and `as.character(NULL)` is `character(0)` -- a zero-length column
# beside the n-row `repo_url` column, which data.frame() rejects with
# "arguments imply differing number of rows: n, 0". That message is exactly
# what a real corpus run recorded for 106 of its 190 unresolvable Zenodo rows
# (n = the number of distinct Zenodo URLs on the paper, which is why the
# counts came in as 75x "1, 0", 26x "2, 0" and 5x "5, 0"), and it took the
# whole Zenodo block down for that paper. `files` is a list column holding
# NULL, not an absent column: repo_check() checks for the column's presence
# and then treats an empty/NULL entry as "no files", which is the right answer
# for a record nobody could read.
.zenodo_unread <- function(zenodo_id, error) {
  data.frame(
    zenodo_id        = as.character(zenodo_id),
    title            = NA_character_,
    doi              = NA_character_,
    description      = NA_character_,
    publication_date = NA_character_,
    updated_date     = NA_character_,
    creators         = I(list(NULL)),
    keywords         = I(list(NULL)),
    resource_type    = NA_character_,
    resource_subtype = NA_character_,
    related          = NA_character_,
    journal          = I(list(NULL)),
    owners           = I(list(NULL)),
    license          = NA_character_,
    downloads        = NA_real_,
    unique_downloads = NA_real_,
    views            = NA_real_,
    files            = I(list(NULL)),
    error            = as.character(error),
    stringsAsFactors = FALSE
  )
}

#' Retrieve info from Zenodo by ID
#'
#' @param zenodo_id a Zenodo ID or URL
#' @param pb a progress bar passed from another function
#'
#' @returns a data frame of information
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' if (online("zenodo.org")) {
#'   .zenodo_info("https://doi.org/10.5281/zenodo.18648142")
#' }
#' }
.zenodo_info <- function(zenodo_id, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  .zenodo_draft_note(zenodo_id)
  zenodo_id <- .zenodo_id(zenodo_id)
  paste0("* Retrieving info from Zenodo ID ", zenodo_id, "...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  # Build the URL: "<host>/<id>" for another Invenio installation
  host <- if (grepl("/", zenodo_id, fixed = TRUE)) sub("/.*$", "", zenodo_id) else "zenodo.org"
  zenodo_api_url <- sprintf("https://%s/api/records/%s", host, sub("^.*/", "", zenodo_id))

  # a draft shared for review (see .zenodo_draft_tokens); when its link no
  # longer opens it (it may have been published since), the record itself
  token <- if (host == "zenodo.org") .zenodo_draft_tokens[[zenodo_id]] else NULL
  resp <- NULL
  if (!is.null(token)) {
    resp <- .batch_query(paste0(zenodo_api_url, "/draft?token=", utils::URLencode(token, reserved = TRUE)),
                         msg = NULL)[[1]]
    if (is.null(resp) || httr2::resp_status(resp) != 200) {
      token <- NULL
      resp <- NULL
    }
  }
  if (is.null(resp)) resp <- .batch_query(zenodo_api_url, msg = NULL)[[1]]

  # a connection failure comes back from .batch_query() as NULL (U33)
  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    reason <- .unread_reason(resp, host)
    warning(zenodo_id, .unread_text(reason), call. = FALSE)
    return(.zenodo_unread(zenodo_id, reason))
  }

  rec <- tryCatch(
    httr2::resp_body_json(resp),
    error = \(e) NULL
  )
  if (is.null(rec)) {
    return(.zenodo_unread(zenodo_id, "parse_error"))
  }

  # set up return table
  obj <- data.frame(
    zenodo_id = zenodo_id
  )

  metadata <- .field(rec, "metadata", list())

  # Basic metadata (exact .field() lookups avoid R's `$` partial matching, e.g.
  # r$relation matching r$relation_type on InvenioRDM records).
  obj$title <-            .field(metadata, "title") %empty_or% NA_character_
  obj$doi <-              .field(rec, "doi") %empty_or%
                          .field(.field(.field(rec, "pids"), "doi"), "identifier") %empty_or%
                          NA_character_
  obj$description <-      .field(metadata, "description") %empty_or% NA_character_
  obj$publication_date <- .field(metadata, "publication_date") %empty_or% NA_character_
  obj$updated_date <-     .field(rec, "updated") %empty_or% .field(rec, "modified") %empty_or% NA_character_
  obj$creators <-         list(.field(metadata, "creators")) %||% list(c())
  obj$keywords <-         list(.field(metadata, "keywords")) %||% list(c())
  rt <- .field(metadata, "resource_type")
  obj$resource_type <-    .field(rt, "type") %empty_or% .field(rt, "id") %empty_or%
                          .field(metadata, "upload_type") %empty_or% NA_character_
  obj$resource_subtype <- .field(rt, "subtype") %empty_or% NA_character_
  rel <- .field(metadata, "related_identifiers")
  if (is.list(rel)) rel <- lapply(rel, \(r) {
    if (is.list(r) && is.null(.field(r, "relation")) && is.list(.field(r, "relation_type"))) {
      r$relation <- .field(.field(r, "relation_type"), "id")
    }
    r
  })
  obj$related <-          .meta_related(rel, "relation", "identifier")
  obj$journal <-          list(.field(metadata, "journal")) %||% list(c())
  obj$owners <-           list(.field(rec, "owners")) %||% list(c())
  lic <- .field(metadata, "license")
  obj$license <-          .field_or_value(lic, "id") %empty_or%
                          .field_or_value(lic, "title") %empty_or%
                          lic %empty_or%
                          NA_character_
  stats <- .field(rec, "stats")
  obj$downloads <-        .field(stats, "downloads") %empty_or% NA_real_
  obj$unique_downloads <- .field(stats, "unique_downloads") %empty_or% NA_real_
  obj$views <-            .field(stats, "views") %empty_or% NA_real_
  # a draft's files (.../draft/files/<name>/content) open with its token too,
  # which the download adds (.auth_for_url()): written into their addresses,
  # it would be replaced by "[key removed]" in repo_check's result before
  # data_check and code_check download from them
  obj$files <-            list(.invenio_files(.field(rec, "files")))

  return(obj)
}

# A record's files in Zenodo's format (a list of id, key, size, checksum and
# links$self, the file's bytes), from any of Invenio's three formats:
# Zenodo's own; InvenioRDM's files$entries, whose bytes are at links$content
# (its links$self describes the file); an older Invenio's filename, filesize
# and links$download. A restricted record lists none.
.invenio_files <- function(files) {
  if (is.list(files) && !is.null(names(files)) && "entries" %in% names(files)) files <- unname(.field(files, "entries"))
  if (!is.list(files) || !length(files)) return(list())
  lapply(files, \(x) {
    lx <- .field(x, "links")
    list(
      id = .field(x, "id") %||% .field(x, "file_id") %||% NA_character_,
      key = .field(x, "key") %||% .field(x, "filename") %||% NA_character_,
      size = .field(x, "size") %||% .field(x, "filesize") %||% NA_real_,
      checksum = .field(x, "checksum") %||% NA_character_,
      links = list(self = .field(lx, "content") %||% .field(lx, "download") %||% .field(lx, "self") %||% NA_character_)
    )
  })
}


# Same-session memory of whether Zenodo's whole-record files-archive endpoint
# works at all; `unavailable` is set TRUE after its first 404 (see the bulk
# archive step in zenodo_file_download()). Reset only by restarting R.
.zenodo_files_archive_state <- new.env(parent = emptyenv())

#' Download all Zenodo Project Files
#'
#' Creates a directory for the Zenodo ID and downloads all of the files using a folder structure from the Zenodo project nodes and file storage structure. Returns (invisibly) a data frame with file info.
#'
#' You can limit downloads to only files under a specific size (defaults to 100 MB) and to a maximum download size (defaults to 500 MB): the smallest files are kept while they fit and the rest omitted, as in [download_repo_files()]. Omitted files will be listed as messages in verbose mode, and included in the returned data frame with the downloaded column value set to FALSE.
#'
#' A `.zip` in the record is normally fetched whole and left as a zip. Set
#' `unzip_types` to pull only the files you want out of it instead: Zenodo
#' serves per-file URLs with byte-range support and each member of a zip is
#' compressed separately, so the wanted members can be read out of the archive
#' while the rest is never transferred. A zip of stimuli and three data files
#' then costs the three data files. When the archive cannot be read that way
#' (the listing fails, or the host refuses ranges) it is downloaded whole as
#' before, so this never loses a file -- it only avoids transferring one.
#'
#' @param zenodo_id an Zenodo ID or URL
#' @param download_to path to download to; there is no default, because CRAN does not allow writing into the
#'   working directory unless you ask for it
#' @param max_file_size maximum file size to download (in MB) - set to NULL or Inf for no restrictions
#' @param max_download_size maximum total size to download - set to NULL of Inf for no restrictions
#' @param unzip_types file categories to extract from `.zip` files in the record
#'   rather than downloading the zip whole, named as [data_classify_files()]
#'   names them: `"data"`, `"code"`, `"materials"`, `"documentation"`,
#'   `"output"`, `"unknown"`. More than one may be given. `NULL` (the default)
#'   downloads zips whole and leaves them zipped, as before. `max_file_size`
#'   applies to each extracted member rather than to the archive.
#' @param pb a progress bar passed from another function
#'
#' @returns data frame of file info. When members are extracted from a zip, its
#'   row reports the zip with `extracted` giving the number of members written;
#'   `size_on_disk` and `checksum_ok` are then `NA`, because what is on disk is
#'   the members rather than the archive Zenodo published a size and MD5 for.
#' @export
#'
#' @examples
#' \donttest{
#' if (online("zenodo.org")) {
#'   dl <- zenodo_file_download("2591593",
#'                              download_to = file.path(tempdir(), "zenodo"),
#'                              max_download_size = 10)
#' }
#' }
zenodo_file_download <- function(zenodo_id,
                                 download_to,
                                 max_file_size = 100,
                                 max_download_size = 500,
                                 unzip_types = NULL,
                                 pb = NULL) {
  zenodo_id <- .zenodo_id(zenodo_id) |>
    stats::na.omit() |>
    unique()
  if (length(zenodo_id) == 0) return(NULL)

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Zenodo File Download"))
    on.exit(pb$terminate())
  }

  # --- iterate over multiple IDs ----
  if (length(zenodo_id) > 1) {
    paste0(
      "Starting downloads for ", length(zenodo_id),
      " Zenodo records...\n"
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)

    dl_list <- lapply(zenodo_id, function(x) {
      tryCatch(
        zenodo_file_download(
          x,
          download_to = download_to,
          max_file_size = max_file_size,
          max_download_size = max_download_size,
          unzip_types = unzip_types,
          pb = pb
        ),
        error = function(e) {
          warning(x, " resulted in an error:\n  ", conditionMessage(e), "\n")
          return(NULL)
        }
      )
    })

    # bind all rows; drop NULLs safely
    dl_list <- dl_list[!vapply(dl_list, is.null, logical(1))]
    if (length(dl_list) == 0) return(NULL)

    dl <- dplyr::bind_rows(dl_list)
    paste0(
      "...Completed downloads for ", length(zenodo_id),
      " Zenodo records"
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dl)
  }

  # --- retrieve record contents ----
  paste0("Starting retrieval for ", zenodo_id) |>
    list(what = _) |>
    pb$tick(0, tokens = _)
  contents <- suppressMessages(zenodo_info(zenodo_id, pb = pb))

  files_list <- list()
  if ("files" %in% names(contents) && nrow(contents) > 0) {
    files_list <- contents$files[[1]]
  }

  if (is.null(files_list) || length(files_list) == 0) {
    paste0("- ", zenodo_id, " contained no files") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(NULL)
  }

  # Build a flat table from nested entries
  rows <- lapply(
    files_list,
    function(x) {
      dplyr::tibble(
        id       = x$id %||% NA_character_,
        key      = x$key %||% NA_character_,
        size     = as.numeric( x$size %||% NA_real_),
        checksum = x$checksum %||% NA_character_,
        self     = x$links$self %||% NA_character_
      )
    }
  )

  files <- dplyr::bind_rows(rows)

  if (nrow(files) == 0) {
    message("- ", zenodo_id, " contained no files")
    return(NULL)
  }

  # A zip we were asked to look inside is exempt from the size caps below.
  # Those caps measure the file Zenodo would send, and for these that number
  # describes bytes we have decided not to transfer: only selected members are
  # fetched, each capped individually by `max_file_size` at extraction time.
  # Judging a 130 MB archive by its full size would discard it before the
  # extraction that makes it cheap -- which is exactly the archive `unzip_types`
  # exists for, so without this exemption the option could never do anything.
  unzippable <- rep(FALSE, nrow(files))
  if (!is.null(unzip_types) && length(unzip_types) > 0)
    unzippable <- .is_zip(files$key) & !is.na(files$self) & nzchar(files$self %||% "")

  # --- size filters (MB) ----
  # Omitted files stay in the table with downloaded = FALSE, as documented;
  # they were dropped from it (U36).
  omit <- .omit_for_size(files$size, files$key, unzippable,
                         max_file_size, max_download_size, pb)

  if (all(omit)) {
    paste0("- All files omitted due to size constraints") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(invisible(.all_omitted_table(files, list(zenodo_id = as.character(zenodo_id)))))
  }

  # --- target directory (avoid overwrite) ----
  # download_to <- fs::path_abs(download_to)
  download_to <- normalizePath(download_to, winslash = "/", mustWork = FALSE)
  if (dir.exists(download_to)) {
    download_to <- file.path(download_to, gsub("/", "_", as.character(zenodo_id)))  # "<host>/<id>": one folder
  }
  # the base name is kept as it is: stripping "_<digits>" on each pass also
  # stripped the deposit id of "figshare_<id>", so the next download went to
  # "figshare_1" instead of "figshare_<id>_1" (U37)
  i <- 0L
  base <- download_to
  while (dir.exists(download_to)) {
    i <- i + 1L
    download_to <- paste0(base, "_", i)
  }
  dir.create(download_to, showWarnings = FALSE, recursive = FALSE)
  paste0("- Created directory ", download_to) |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  # --- download into temp, then copy to target ----
  # temppath <- fs::file_temp()
  temppath <- tempfile()
  on.exit(unlink(temppath, recursive = TRUE), add = TRUE)
  dir.create(temppath)

  n <- nrow(files)
  files$downloaded <- FALSE

  # --- bulk archive, when every file in the record survived the size filters ---
  # files-archive is all-or-nothing for the record (undocumented in Zenodo's API
  # reference; the URL Zenodo's own record pages linked to as "Download all",
  # but answering 404 as of 2026-10-13 -- see below). It is only used here when nothing
  # was filtered out above, so the archive's contents are exactly the files we
  # want -- no wasted transport, unlike the general download_repo_files() case
  # where a caller may want only a subset of a record.
  used_bulk <- FALSE
  n_in_record <- length(files_list)

  # `unzippable` (computed with the size filters above, and kept aligned with
  # `files` as rows were dropped) marks the zips to be read member by member.
  # Their presence also rules out the bulk archive: it would transfer the whole
  # record, including the zip contents being avoided, before anything could be
  # selected from it.
  unzip_me <- unzippable

  # Not even tried once files-archive has answered 404 earlier this session:
  # on 2026-10-13 it returned 404 for every record tested (7852893, 1123389,
  # 4624962 -- GET, under both /api/records/ and /records/), so each record
  # paid one wasted request before the file-by-file loop below did the real
  # work. Remembered per session rather than removed outright, so the bulk
  # path comes back by itself if Zenodo restores the endpoint.
  # !any(omit): omitted files now stay in `files` (U36), so the row count
  # alone no longer shows that the size limits left nothing out
  # Zenodo's own records only: another Invenio installation is read file by
  # file ("<host>/<id>")
  if (n == n_in_record && !any(omit) && !any(unzip_me) &&
      !grepl("/", zenodo_id, fixed = TRUE) &&
      !isTRUE(.zenodo_files_archive_state$unavailable)) {
    zip_url <- sprintf("https://zenodo.org/api/records/%s/files-archive", zenodo_id)
    zip_path <- file.path(temppath, "archive.zip")
    dl_ok <- tryCatch({
      resp <- httr2::request(zip_url) |>
        httr2::req_timeout(600) |>
        httr2::req_error(is_error = \(resp) FALSE) |>
        httr2::req_retry(max_tries = 3, retry_on_failure = TRUE) |>
        httr2::req_perform(path = zip_path)
      # Only a 404 marks the endpoint as gone: the record itself was just
      # found by zenodo_info() above, so a 404 here is about files-archive,
      # not the record. A timeout or 5xx is treated as passing trouble and
      # the endpoint is tried again for the next record.
      if (identical(as.integer(httr2::resp_status(resp)), 404L))
        .zenodo_files_archive_state$unavailable <- TRUE
      httr2::resp_status(resp) == 200 && file.exists(zip_path) && file.size(zip_path) > 0
    }, error = \(e) FALSE)

    if (isTRUE(dl_ok)) {
      # a name in the old DOS characters (CP437) stopped a whole-zip
      # utils::unzip() on Windows after writing no file, so every file was
      # downloaded again one by one (#680); .unzip_all() takes such a member
      # out by its position. A file it cannot unpack is still downloaded on
      # its own below.
      extract_dir <- file.path(temppath, "extracted")
      unpacked <- .unzip_all(zip_path, extract_dir)
      if (!is.null(unpacked) && nrow(unpacked) > 0) {
        for (i in seq_len(n)) {
          # where .unzip_all() wrote it: under another name when its own is
          # not allowed on every system (#752)
          src <- unpacked$path[match(files$key[[i]], unpacked$name)]
          if (!is.na(src) && file.exists(src) && file.size(src) > 0) {
            file.copy(src, file.path(temppath, files$id[[i]]))
            files$downloaded[i] <- TRUE
          }
        }
        used_bulk <- all(files$downloaded)
      }
    }
    unlink(zip_path)
    # Reported only when the archive really supplied every file; this used to
    # print after any attempt, including a 404, so the log claimed a bulk
    # download that never happened while the files actually came one by one.
    if (used_bulk) {
      "Downloaded as one archive" |>
        list(what = _) |>
        pb$tick(0, tokens = _)
    }
  }

  # --- file-by-file fallback (used when the bulk archive was skipped, or
  # extraction did not account for every wanted file) ----
  files$extracted <- NA_integer_
  failed <- data.frame(key = character(0), member = character(0),
                       error = character(0), stringsAsFactors = FALSE)
  if (!used_bulk) {
    for (i in seq_len(n)) {
      if (omit[i]) next                       # left out for its size (U36)
      if (isTRUE(files$downloaded[i])) next   # already extracted from the archive

      # --- selected members out of a zip, instead of the whole zip ----
      # Members are written straight into the target directory, not into
      # temppath: they keep their own names from inside the archive, whereas the
      # file-by-file path below stages each download under the Zenodo file `id`
      # and renames it when copying.
      if (unzip_me[i]) {
        paste0("Reading zip contents of ", files$key[[i]]) |>
          list(what = _) |>
          pb$tick(0, tokens = _)
        got <- tryCatch(
          .archive_zip_members(files$self[[i]], dest = download_to,
                               keep_types = unzip_types,
                               max_file_size = max_file_size,
                               size = files$size[[i]]),
          error = \(e) NULL)
        if (!is.null(got)) {
          # A readable archive with nothing wanted inside is a success with zero
          # members, not a failure: there was nothing to fetch.
          files$extracted[i] <- sum(got$ok %in% TRUE)
          files$downloaded[i] <- TRUE
          paste0("- extracted ", files$extracted[i], " file",
                 plural(files$extracted[i]), " from ", files$key[[i]]) |>
            list(what = _) |>
            pb$tick(0, tokens = _)
          # A member that failed to extract left a row with ok == FALSE; report
          # what actually went wrong instead of only counting successes, so a
          # transient failure worth retrying can be told apart from one that
          # will not resolve on its own (#429).
          bad <- got[!(got$ok %in% TRUE), , drop = FALSE]
          if (nrow(bad) > 0) {
            failed <- rbind(failed, data.frame(
              key = files$key[[i]], member = bad$name, error = bad$error,
              stringsAsFactors = FALSE))
            for (j in seq_len(nrow(bad)))
              paste0("  - failed to extract ", bad$name[j], ": ", bad$error[j]) |>
                list(what = _) |>
                pb$tick(0, tokens = _)
          }
          next
        }
        # Listing failed (host refused ranges, or the directory was unreadable):
        # fall through and download the archive whole, as before.
        paste0("- could not read ", files$key[[i]],
               " without downloading it; fetching the whole archive") |>
          list(what = _) |>
          pb$tick(0, tokens = _)
      }

      ok <- FALSE
      if (!is.na(files$self[[i]]) && nzchar(files$self[[i]])) {
        # write to a stable temp filename (use Zenodo file `id`)
        target_path <- file.path(temppath, files$id[[i]])
        resp <- tryCatch(
          {
            httr2::request(files$self[[i]]) |>
              httr2::req_timeout(600) |>
              httr2::req_error(is_error = \(resp) FALSE) |>
              httr2::req_perform()
          },
          error = \(e) NULL
        )
        if (!is.null(resp) && httr2::resp_status(resp) == 200) {
          writeBin(.resp_bytes(resp), target_path)
          ok <- TRUE
        }
      }
      files$downloaded[i] <- isTRUE(ok)
      paste0("Downloading file ", i, " of ", n) |>
        list(what = _) |>
        pb$tick(0, tokens = _)
    }
  }

  # copy to flat target directory using original filename if available
  files$path <- NA_character_
  for (i in seq_len(nrow(files))) {
    # An unzipped row has no staged file to copy: its members were written to
    # download_to directly, under their own names inside the archive.
    if (!is.na(files$extracted[i])) next
    if (isTRUE(files$downloaded[i])) {
      from <- file.path(temppath, files$id[[i]])
      fname <- if (!is.na(files$key[[i]]) && nzchar(files$key[[i]])) files$key[[i]] else files$id[[i]]
      to <- file.path(download_to, fname)
      dir.create(dirname(to), showWarnings = FALSE, recursive = TRUE)
      file.copy(from, to, overwrite = TRUE)
      files$path[[i]] <- fname
    }
  }

  # --- verify what actually reached the disk ----
  files <- .archive_verify_downloads(files, download_to)

  n_missing <- sum(!files$downloaded & !omit)   # omitted files were never meant to arrive
  if (n_missing > 0) {
    worst <- files[!files$downloaded & !omit, ]
    warning(sprintf(
      "%d of %d file%s from Zenodo record %s did not arrive intact (e.g. %s). The returned table marks %s downloaded = FALSE. Run again to retry.",
      n_missing, nrow(files), plural(nrow(files)), zenodo_id,
      paste(utils::head(worst$key, 3), collapse = ", "),
      if (n_missing == 1) "it" else "them"), call. = FALSE)
  }

  # --- return table ----
  files$folder    <- basename(download_to)
  files$zenodo_id <- as.character(zenodo_id)
  files <- files[, c("folder", "zenodo_id", "id", "key", "path", "size",
                     "size_on_disk", "checksum", "checksum_ok", "self",
                     "downloaded", "extracted")]
  attr(files, "failed") <- failed

  invisible(files)
}

