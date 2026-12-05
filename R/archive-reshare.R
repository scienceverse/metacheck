# ReShare (https://reshare.ukdataservice.ac.uk) is the UK Data Service's
# self-deposit repository for social science research data. Unlike Dataverse/
# Zenodo/Figshare/Dryad, it runs on EPrints (a customised installation, not
# DSpace or the Figshare-family software) -- verified live 2026-08-16:
# GET reshare.ukdataservice.ac.uk/api/info/version (the Dataverse-specific
# endpoint) returns 404, ruling out the Dataverse listing some third-party
# registries wrongly carry for this host.
#
# EPrints exposes a generic REST/export API at /id/eprint/<id>, content-
# negotiated via the Accept header (https://wiki.eprints.org/w/API:EPrints/
# Apache/REST). Verified live against two real deposits (eprint 854001, DOI
# 10.5255/UKDA-SN-854001, and eprint 854243): GET .../id/eprint/854001 with
# Accept: application/json returns full metadata with no authentication
# required, and a DOI resolves (via dx.doi.org) straight to
# reshare.ukdataservice.ac.uk/<id>/, so the numeric id is the id both the
# metadata endpoint and the DOI redirect agree on. Field names below
# (title/doi/creators/lastmod/documents[].files[]) were read from that real
# response, not guessed from EPrints' generic documentation, which does not
# itself specify what fields an install exposes.
#
# File bytes are served from .../id/file/<fileid> (verified live: HTTP 200,
# Content-Length matching the metadata's filesize, MD5 matching the metadata's
# hash, and Accept-Ranges: bytes / 206 Partial Content on a Range request --
# so zip_peek()/unzip_types work here exactly as for the other hosts).
#
# ReShare is one EPrints installation; every EPrints data repository answers
# the same /id/eprint/<id> request (verified live 2026-11-13 on LSHTM Data
# Compass, Glasgow's and UCLan's research data repositories and Mannheim's
# MADATA: JSON with the same documents[].files[] shape). So the functions
# below take the host from the link, as the legacy DSpace functions do for
# .dspace_legacy_hosts() (archive-psycharchives.R), and eprints_links() is the
# general (all-hosts) counterpart to reshare_links() (#637). A deposit on
# ReShare keeps its plain eprint id ("854001"); one on another host is
# "<host>/<id>" ("datacompass.lshtm.ac.uk/4333").

# EPrints repositories: ReShare, UCLan's data repository (its DOIs,
# 10.17030, are registered at uclandata.uclan.ac.uk, while DataCite's sample
# landed on its older name data.lancashire.ac.uk; verified live 2026-11-13:
# /cgi/oai2?verb=Identify names EPrints and /id/eprint/150 answers in JSON),
# and the EPrints hosts the repository survey found (#637; R/repo-tables.R).
# Most of those mainly hold papers and theses, but they hold datasets too
# (eprints.soton.ac.uk, wrap.warwick.ac.uk): repo_check ignores a record
# whose own type says it is a publication (R/repo-kind.R).
.eprints_hosts <- function() {
  c(
    "reshare.ukdataservice.ac.uk",   # ReShare, UK Data Service
    "uclandata.uclan.ac.uk"          # UCLan Data Repository (UK)
  ) |>
    c(.eprints_hosts_survey()) |>
    unique()
}

.eprints_host_regex <- function() {
  paste(gsub("\\.", "\\\\.", .eprints_hosts()), collapse = "|")
}

#' Find EPrints Repository Links in Papers
#'
#' Get all links to records on an EPrints repository: ReShare (see
#' [reshare_links()]) and the others in metacheck's list, data repositories
#' (LSHTM Data Compass, Glasgow's, Bath's and Reading's research data
#' repositories, Mannheim's MADATA, ...) and university repositories that
#' also hold datasets. Real hyperlinks from the paper's own `url` table, bare
#' mentions in the text, and DOIs under one of these repositories' DOI
#' prefixes, which are looked up once at DataCite to find the record's
#' address; a DOI DataCite calls a publication (a paper, book or thesis) is
#' left out, and a DOI under any other prefix is not looked up. A link to a
#' publication is found here, and the `repo_check` module ignores it once its record
#' says what it is.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the deposit's url in the first (text) column, and
#'   `reshare_url` and `reshare_id` (the eprint id on ReShare, `host/id` on
#'   another host)
#' @export
#'
#' @examples
#' paper <- demopaper()
#' eprints_links(paper)
eprints_links <- function(paper) {
  href <- text <- NULL
  host_regex <- .eprints_host_regex()

  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl(paste0(host_regex, "|10\\.5255/ukda-sn"), href, ignore.case = TRUE))

  bare_regex <- paste0(
    "(?:https?://)?(?:www\\.)?(?:", host_regex, ")/(?:id/eprint/)?[0-9]+/?",
    "|(?:https?://)?(?:dx\\.)?(?:doi\\.org/)?10\\.5255/UKDA-SN-[0-9]+(?:-[0-9]+)?"
  )
  other <- text_search(paper, bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # a DOI under an EPrints repository's prefix, replaced by the address
  # it is registered with when that is on one of these hosts
  doi_rx <- paste0("(?:https?://)?(?:dx\\.)?(?:doi\\.org/)?((?:",
                   paste(gsub("\\.", "\\\\.", .eprints_doi_prefixes()), collapse = "|"),
                   ")/[-._;()/:A-Za-z0-9]+[A-Za-z0-9])")
  by_doi <- if (length(.eprints_doi_prefixes())) {
    d <- text_search(paper, doi_rx, return = "match", perl = TRUE) |>
      dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))
    if (nrow(d)) {
      doi <- sub(doi_rx, "\\1", d$href, perl = TRUE, ignore.case = TRUE)
      d$href <- vapply(doi, .eprints_resolve_doi_url, character(1), USE.NAMES = FALSE)
      d[!is.na(d$href), , drop = FALSE]
    } else d
  } else NULL

  links <- dplyr::bind_rows(found_href, other, by_doi) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()
  links$reshare_url <- links$href
  links$reshare_id <- .reshare_id(links$reshare_url)
  links
}

# The address a DOI is registered with, when it is on an EPrints repository
# in .eprints_hosts() and DataCite does not call it a publication
# (.repo_doi_url(), R/repo-kind.R: DataCite's record, one request); NA
# otherwise.
.eprints_resolve_doi_url <- function(doi) {
  url <- .repo_doi_url(doi)$url
  if (!is.na(url) && .url_host_is(url, .eprints_hosts())) url else NA_character_
}

#' Find ReShare Links in Papers
#'
#' Get all ReShare links: real hyperlinks from the paper's own `url` table,
#' plus a body-text fallback for a BARE mention (a DOI like
#' "10.5255/UKDA-SN-854001" is routinely cited without any URL scheme at all)
#' that the source PDF/HTML never encoded as an actual hyperlink -- the `url`
#' table only ever contains links the source document itself made clickable.
#' Same two-tier approach `zenodo_links()` uses.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the ReShare url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' reshare_links(paper)
reshare_links <- function(paper) {
  href <- text <- NULL

  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl("reshare\\.ukdataservice\\.ac\\.uk|10\\.5255/ukda-sn",
                        href, ignore.case = TRUE))

  reshare_bare_regex <- paste0(
    "(?:https?://)?(?:www\\.)?reshare\\.ukdataservice\\.ac\\.uk/[0-9]+/?",
    # with its edition, when given ("10.5255/UKDA-SN-5050-20"; #634)
    "|(?:https?://)?(?:dx\\.)?(?:doi\\.org/)?10\\.5255/UKDA-SN-[0-9]+(?:-[0-9]+)?"
  )
  other_reshare <- text_search(paper, reshare_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # See osf_links() for why this normalization is needed: a real hyperlink and
  # a bare body-text mention of the same repo commonly differ only by a
  # trailing slash, and left un-normalized that turns one repo into two
  # throughout repo_check.
  links <- dplyr::bind_rows(found_href, other_reshare) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()

  links$reshare_url <- links$href
  links$reshare_id <- .reshare_id(links$reshare_url)

  return(links)
}

#' Get ReShare eprint ID from URL or DOI
#'
#' @param reshare_url a vector of URLs or DOIs to reshare deposits
#'
#' @returns a character vector of numeric eprint IDs
#' @keywords internal
.reshare_id <- function(reshare_url) {
  if (length(reshare_url) == 0) {
    return(character(0))
  }

  if (length(reshare_url) > 1) {
    return(vapply(reshare_url, .reshare_id, character(1), USE.NAMES = FALSE))
  }

  # handle single reshare_url ----
  reshare_url <- trimws(as.character(reshare_url))

  if (is.na(reshare_url) || !nzchar(reshare_url)) {
    return(NA_character_)
  }

  if (grepl("^[0-9]+$", reshare_url)) {
    return(reshare_url)
  }

  # a deposit on another EPrints repository (.eprints_hosts()): its
  # address, /<id>/ or /id/eprint/<id>; already a "<host>/<id>" key too
  other <- setdiff(.eprints_hosts(), "reshare.ukdataservice.ac.uk")
  if (length(other)) {
    m <- regmatches(reshare_url, regexec(paste0(
      "(?i)^(?:https?://)?(?:www\\.)?(", paste(gsub("\\.", "\\\\.", other), collapse = "|"),
      ")/(?:id/eprint/)?([0-9]+)(?:[/?#].*)?$"), reshare_url, perl = TRUE))[[1]]
    if (length(m) >= 3) return(paste0(tolower(m[[2]]), "/", m[[3]]))
  }

  # A DOI (10.5255/UKDA-SN-854001) carries the eprint id as its final numeric
  # segment -- verified live to be the same id the URL path and the metadata
  # endpoint both use, so no separate DOI-to-id lookup call is needed the way
  # Dataverse's persistentId requires.
  patterns <- c(
    "10\\.5255/UKDA-SN-([0-9]+)",
    # also EPrints' own record address, /id/eprint/<id> (#637)
    "reshare\\.ukdataservice\\.ac\\.uk/(?:id/eprint/)?([0-9]+)"
  )

  for (pattern in patterns) {
    match <- regexec(pattern, reshare_url, perl = TRUE, ignore.case = TRUE)
    groups <- regmatches(reshare_url, match)[[1]]
    if (length(groups) >= 2) {
      return(groups[[2]])
    }
  }

  return(NA_character_)
}

#' Retrieve info from ReShare by URL
#'
#' @param reshare_url a ReShare URL or DOI, or a table containing them (e.g.,
#'   as created by [reshare_links()])
#' @param id_col the index or name of the column that contains ReShare URLs,
#'   if `reshare_url` is a table
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a previously cached listing for a deposit
#'   already looked up (see [repo_info_cache_clear()]) instead of re-querying the
#'   API. Off by default.
#'
#' @returns a data frame of information
#' @export
#' @examples
#' \donttest{
#' if (online("reshare.ukdataservice.ac.uk")) {
#'     reshare_info("https://doi.org/10.5255/UKDA-SN-854001")
#' }
#' }
reshare_info <- function(reshare_url, id_col = 1, pb = NULL, cache = FALSE) {
  # only ReShare's own deposits need ReShare; another EPrints host that does
  # not answer gives its deposit an error row (.reshare_info())
  urls <- if (is.data.frame(reshare_url)) reshare_url[[id_col]] else reshare_url
  ids0 <- .reshare_id(urls)
  if (any(!is.na(ids0) & !grepl("/", ids0, fixed = TRUE)) &&
      !online("reshare.ukdataservice.ac.uk")) {
    stop("ReShare seems to be offline")
  }

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "ReShare Retrieve"))
    on.exit(pb$terminate())
  }

  if (is.data.frame(reshare_url)) {
    table <- reshare_url
    table$reshare_url <- table[[id_col]]
    # A caller passing reshare_links()'s own output back in (the
    # documented, normal usage) already has a reshare_id column of its
    # own; ids below recomputes it independently, and left joining ids
    # onto a table that already has that name produces reshare_id.x/.y
    # suffixes instead of a plain reshare_id column -- silently breaking
    # the SECOND join further down (by = "reshare_id"), which then errors
    # with "must be present in the data" only when a dataset isn't found
    # (confirmed live 2026-09-19). Dropped here so ids's own recomputed
    # values are always what flows through, never stale/duplicated ones.
    # Same fix applied identically across every archive-*.R file sharing
    # this table/ids/left_join shape (dataone, dataverse, dryad, figshare,
    # mendeley, zenodo).
    table$reshare_id <- NULL
  } else {
    # as.character() first: a list of links (a list column of a table) made
    # data.frame() give one column per link, and the joins below stopped
    raw_urls <- unique(as.character(reshare_url))
    raw_urls <- raw_urls[!is.na(raw_urls)]
    table <- data.frame(reshare_url = raw_urls)
  }

  ids <- data.frame(
    reshare_url = table$reshare_url,
    reshare_id = .reshare_id(table$reshare_url)
  ) |>
    unique()
  ids <- ids[!is.na(ids$reshare_url), , drop = FALSE]
  valid_ids <- unique(stats::na.omit(ids$reshare_id))

  if (length(valid_ids) == 0) {
    ("No valid ReShare links") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dplyr::left_join(table, ids, by = "reshare_url"))
  }

  paste0(
    "Starting ReShare retrieval for ",
    length(valid_ids), " deposit",
    ifelse(length(valid_ids) == 1, "", "s"), "..."
  ) |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  id_info <- vector("list", length(valid_ids))
  for (i in seq_along(valid_ids)) {
    id <- valid_ids[[i]]
    cached <- if (isTRUE(cache)) .repo_info_cache_get("reshare", id) else NULL
    if (!is.null(cached)) {
      id_info[[i]] <- cached
    } else {
      id_info[[i]] <- .reshare_info(id, pb = pb)
      if (isTRUE(cache) && .repo_info_ok(id_info[[i]]))
        .repo_info_cache_put("reshare", id, id_info[[i]])
    }
  }

  info <- do.call(dplyr::bind_rows, id_info)

  data <- table |>
    dplyr::left_join(ids, by = "reshare_url") |>
    dplyr::left_join(info, by = "reshare_id", suffix = c("", ".reshare"))

  paste0("...ReShare retrieval complete!") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  return(data)
}

#' Retrieve info from one ReShare deposit
#'
#' @param reshare_id a ReShare eprint ID
#' @param pb a progress bar passed from another function
#'
#' @returns a data frame of information
#' @keywords internal
.reshare_info <- function(reshare_id, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  paste0("* Retrieving info from ReShare eprint ", reshare_id, "...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  obj <- data.frame(reshare_id = as.character(reshare_id))

  # "<host>/<id>" for another EPrints repository (see .reshare_id())
  host <- if (grepl("/", reshare_id, fixed = TRUE)) sub("/.*$", "", reshare_id) else "reshare.ukdataservice.ac.uk"
  api_url <- sprintf("https://%s/id/eprint/%s", host, sub("^.*/", "", reshare_id))

  resp <- .batch_query(api_url, msg = NULL, req_func = .reshare_headers)[[1]]

  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    warning(reshare_id, " could not be found on ",
            if (host == "reshare.ukdataservice.ac.uk") "ReShare" else host, call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  rec <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
  if (is.null(rec)) {
    obj$error <- "parse_error"
    return(obj)
  }

  creators_field <- rec$creators
  authors <- if (is.list(creators_field)) {
    # %empty_or% (not %||%) because nm$given/nm$family can come back as
    # length-zero values rather than NULL; vapply(..., character(1))
    # requires exactly length 1 from every call.
    vapply(creators_field, function(a) {
      nm <- a$name %||% list()
      full <- trimws(paste(nm$given %empty_or% "", nm$family %empty_or% ""))
      if (nzchar(full)) full else NA_character_
    }, character(1))
  } else {
    character(0)
  }

  # documents[] holds one entry per uploaded item (often an archive), each
  # with its own files[] (usually length 1: the item's single underlying
  # file) -- verified live: eprint 854001 has 10 documents, each wrapping one
  # file. Flattened here so downstream code sees one row per actual file, the
  # same shape .figshare_info()/.dryad_info() return.
  docs <- rec$documents %||% list()
  files_flat <- list()
  for (d in docs) {
    for (f in (d$files %||% list())) {
      f$content <- d$content %||% NA_character_   # data / documentation / readme / ...
      files_flat[[length(files_flat) + 1L]] <- f
    }
  }

  # Scalar fields use %empty_or% (not %||%) because a JSON field can come
  # back as a length-zero value (e.g. an empty array) rather than NULL; %||%
  # would let that through unchanged and break the $<- assignment above with
  # "replacement has 0 rows".
  obj$title <-            rec$title %empty_or% NA_character_
  # what the record is (data_collection, dataset, article, thesis, ...):
  # repo_check ignores a publication (#637; .repo_publication_type())
  obj$record_type <-      rec$type %empty_or% NA_character_
  obj$doi <-              rec$doi %empty_or% NA_character_
  obj$publication_date <- rec$datestamp %empty_or% NA_character_
  obj$updated_date <-     rec$lastmod %empty_or% NA_character_
  obj$authors <-          list(authors)
  obj$license <-          NA_character_
  obj$files <-            list(files_flat)

  return(obj)
}

# Add the right auth header to a ReShare API/download request. Public
# deposits are readable without a token (verified live against eprint 854001:
# metadata and file bytes both retrieved with no Authorization header at
# all). ReShare has no documented personal-access-token scheme the way
# Figshare/Dataverse/Zenodo/OSF do, so no token support is offered here --
# every function in this file works only against public deposits.
.reshare_headers <- function(req) {
  req |> httr2::req_headers(`User-Agent` = "metacheck")
}

#' Download all files from a ReShare deposit
#'
#' Creates a directory for the deposit and downloads all of its files.
#' Returns (invisibly) a data frame with file info.
#'
#' Like Figshare, ReShare's EPrints REST API documents no whole-deposit
#' bulk-download endpoint -- each file is served from its own
#' `.../id/file/<fileid>` URL, so this always downloads file by file. A
#' `.zip` already present in the deposit (ReShare's own documents are
#' frequently zips of related files, e.g. all interviews for one country) is
#' still handled the same way [dataverse_file_download()] handles one:
#' fetched whole and left as a zip unless `unzip_types` asks for only
#' specific members out of it.
#'
#' You can limit downloads to only files under a specific size (defaults to
#' 100 MB) and to a maximum download size (defaults to 500 MB): the smallest
#' files are kept while they fit and the rest omitted, as in
#' [download_repo_files()]. Omitted files will be listed as messages in
#' verbose mode, and included in the returned data frame with the `downloaded`
#' column value set to FALSE.
#'
#' @param reshare_id a ReShare eprint ID, URL, or DOI
#' @param download_to path to download to; there is no default, because CRAN does not allow writing into the
#'   working directory unless you ask for it
#' @param max_file_size maximum file size to download (in MB) - set to NULL or
#'   Inf for no restrictions
#' @param max_download_size maximum total size to download - set to NULL or
#'   Inf for no restrictions
#' @param unzip_types file categories to extract from `.zip` files in the
#'   deposit rather than downloading the zip whole, named as
#'   [data_classify_files()] names them: `"data"`, `"code"`, `"materials"`,
#'   `"documentation"`, `"output"`, `"unknown"`. More than one may be given.
#'   `NULL` (the default) downloads zips whole and leaves them zipped, as
#'   before. `max_file_size` applies to each extracted member rather than to
#'   the archive.
#' @param pb a progress bar passed from another function
#'
#' @returns data frame of file info. When members are extracted from a zip, its
#'   row reports the zip with `extracted` giving the number of members written;
#'   `size_on_disk` and `checksum_ok` are then `NA`, because what is on disk is
#'   the members rather than the archive ReShare published a size and MD5 for.
#' @export
#'
#' @examples
#' \donttest{
#' if (online("reshare.ukdataservice.ac.uk")) {
#'   dl <- reshare_file_download("854001",
#'                               download_to = file.path(tempdir(), "reshare"),
#'                               max_download_size = 10)
#' }
#' }
reshare_file_download <- function(reshare_id,
                                  download_to,
                                  max_file_size = 100,
                                  max_download_size = 500,
                                  unzip_types = NULL,
                                  pb = NULL) {
  reshare_id <- .reshare_id(reshare_id) |>
    stats::na.omit() |>
    unique()
  if (length(reshare_id) == 0) return(NULL)

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "ReShare File Download"))
    on.exit(pb$terminate())
  }

  # --- iterate over multiple deposits ----
  if (length(reshare_id) > 1) {
    paste0(
      "Starting downloads for ", length(reshare_id), " ReShare deposit",
      ifelse(length(reshare_id) == 1, "", "s"), "...\n"
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)

    dl_list <- lapply(reshare_id, function(x) {
      tryCatch(
        reshare_file_download(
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

    dl_list <- dl_list[!vapply(dl_list, is.null, logical(1))]
    if (length(dl_list) == 0) return(NULL)

    dl <- dplyr::bind_rows(dl_list)
    paste0(
      "...Completed downloads for ", length(reshare_id), " ReShare deposit",
      ifelse(length(reshare_id) == 1, "", "s")
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dl)
  }

  # --- retrieve deposit contents ----
  paste0("Starting retrieval for ReShare deposit ", reshare_id) |>
    list(what = _) |>
    pb$tick(0, tokens = _)
  contents <- suppressMessages(.reshare_info(reshare_id, pb = pb))

  files_list <- list()
  if ("files" %in% names(contents) && nrow(contents) > 0) {
    files_list <- contents$files[[1]]
  }

  if (is.null(files_list) || length(files_list) == 0) {
    paste0("- ", reshare_id, " contained no files") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(NULL)
  }

  # Build a flat table from entries (verified live field names: fileid,
  # filename, filesize, hash, hash_type, uri -- see .reshare_info()). `uri`
  # is already the full download URL (http://reshare.ukdataservice.ac.uk/id/
  # file/<fileid>) -- upgraded to https here since the API serves both.
  # %empty_or% (not %||%) because a field can come back as a length-zero
  # value rather than NULL; %||% letting that through would break the
  # !is.na() check above (errors with "argument is of length zero" on a
  # length-zero input) or dplyr::tibble()'s recycling.
  rows <- lapply(files_list, function(x) {
    self_url <- x$uri %empty_or% NA_character_
    if (!is.na(self_url)) self_url <- sub("^http://", "https://", self_url)
    dplyr::tibble(
      id       = as.character(x$fileid %empty_or% NA_character_),
      key      = x$filename %empty_or% NA_character_,
      size     = as.numeric(x$filesize %empty_or% NA_real_),
      checksum = x$hash %empty_or% NA_character_,
      checksum_type = tolower(x$hash_type %empty_or% NA_character_),
      self     = self_url
    )
  })

  files <- dplyr::bind_rows(rows)
  if (nrow(files) == 0) {
    message("- ", reshare_id, " contained no files")
    return(NULL)
  }

  # A zip we were asked to look inside is exempt from the size caps below, for
  # the same reason zenodo_file_download() exempts it: the caps measure the
  # file ReShare would send, and for these we have decided not to transfer
  # that -- only selected members are fetched, each capped individually by
  # `max_file_size` at extraction time.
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
    return(invisible(.all_omitted_table(files, list(reshare_id = as.character(reshare_id)))))
  }

  # --- target directory (avoid overwrite) ----
  download_to <- normalizePath(download_to, winslash = "/", mustWork = FALSE)
  folder_name <- paste0("reshare_", gsub("/", "_", reshare_id))  # "<host>/<id>" (another EPrints host)
  if (dir.exists(download_to)) {
    download_to <- file.path(download_to, folder_name)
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
  temppath <- tempfile()
  on.exit(unlink(temppath, recursive = TRUE), add = TRUE)
  dir.create(temppath)

  n <- nrow(files)
  files$downloaded <- FALSE
  files$extracted <- NA_integer_
  failed <- data.frame(key = character(0), member = character(0),
                       error = character(0), stringsAsFactors = FALSE)

  for (i in seq_len(n)) {
    if (omit[i]) next   # left out for its size (U36)
    # --- selected members out of a zip, instead of the whole zip ----
    if (unzippable[i]) {
      paste0("Reading zip contents of ", files$key[[i]]) |>
        list(what = _) |>
        pb$tick(0, tokens = _)
      got <- tryCatch(
        .reshare_zip_members(files$self[[i]], dest = download_to,
                            keep_types = unzip_types,
                            max_file_size = max_file_size,
                            size = if ("size" %in% names(files)) files$size[[i]] else NULL),
        error = \(e) NULL)
      if (!is.null(got)) {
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
      paste0("- could not read ", files$key[[i]],
             " without downloading it; fetching the whole archive") |>
        list(what = _) |>
        pb$tick(0, tokens = _)
    }

    ok <- FALSE
    if (!is.na(files$self[[i]]) && nzchar(files$self[[i]])) {
      target_path <- file.path(temppath, files$id[[i]])
      resp <- tryCatch(
        {
          httr2::request(files$self[[i]]) |>
            .reshare_headers() |>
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

  # copy to flat target directory using original filename if available
  files$path <- NA_character_
  for (i in seq_len(nrow(files))) {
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
  files <- .reshare_verify_downloads(files, download_to)

  n_missing <- sum(!files$downloaded & !omit)   # omitted files were never meant to arrive
  if (n_missing > 0) {
    worst <- files[!files$downloaded & !omit, ]
    warning(sprintf(
      "%d of %d file%s from ReShare deposit %s did not arrive intact (e.g. %s). The returned table marks %s downloaded = FALSE. Run again to retry.",
      n_missing, nrow(files), plural(nrow(files)), reshare_id,
      paste(utils::head(worst$key, 3), collapse = ", "),
      if (n_missing == 1) "it" else "them"), call. = FALSE)
  }

  # --- return table ----
  files$folder <- basename(download_to)
  files$reshare_id <- as.character(reshare_id)
  files <- files[, c("folder", "reshare_id", "id", "key", "path", "size",
                     "size_on_disk", "checksum", "checksum_ok", "self",
                     "downloaded", "extracted")]
  attr(files, "failed") <- failed

  invisible(files)
}

#' Fetch selected files out of a .zip in a ReShare deposit without downloading it
#'
#' A zip published on ReShare is often mostly material a reader does not
#' need: stimuli, images, or videos alongside the few data files. ReShare's
#' per-file download URLs support byte-range requests and every member of a
#' zip is compressed on its own, so individual members can be pulled out of
#' the archive while the rest is never transferred (see `.zip_member_fetch()`,
#' shared with the identical Zenodo/Dataverse/Figshare/Dryad path).
#'
#' @param url the file's download URL
#' @param dest directory to write the extracted members into
#' @param keep_types file categories worth extracting, as
#'   [data_classify_files()] names them; the default keeps data and
#'   documentation and skips materials, matching [zip_decision()]
#' @param max_file_size largest member to extract (in MB), applied per member
#'   exactly as the deposit-level cap is applied per file
#'
#' @param size the zip's size in bytes as the listing gives it, or `NULL`.
#'   Passed on to [zip_peek()] so it does not have to send a `HEAD` request to
#'   learn a size the listing already gave.
#'
#' @returns a data frame with one row per extracted member (`name`, `path`,
#'   `size`, `ok`), or `NULL` when the archive could not be listed and the
#'   caller should download it whole instead
#' @keywords internal
.reshare_zip_members <- function(url, dest,
                                 keep_types = c("data", "documentation"),
                                 max_file_size = 100, size = NULL) {
  listing <- tryCatch(zip_peek(url, size = size), error = \(e) NULL)
  if (is.null(listing) || nrow(listing) == 0) return(NULL)

  types <- data_classify_files(basename(listing$name))
  keep <- types %in% keep_types

  if (!is.null(max_file_size) && is.finite(max_file_size) && max_file_size > 0)
    keep <- keep & !is.na(listing$size) &
      listing$size <= max_file_size * 1024 * 1024

  if (!any(keep)) return(listing[0, c("name", "size"), drop = FALSE])

  .zip_fetch_members(url, names = listing$name[keep], dest = dest)
}

#' Check downloaded ReShare files against the file system
#'
#' Mirrors [`.dataverse_verify_downloads()`]: confirms every file the
#' download planned to save is present, is the size ReShare reported, and
#' (when ReShare published an MD5 hash) matches the checksum.
#'
#' A row whose `extracted` count is set is exempt from both checks, for the
#' same reason as the Dataverse case: ReShare's size and hash describe the
#' zip as published, and that zip was deliberately never downloaded -- only
#' chosen members were, each verified against the CRC32 in the archive's own
#' central directory as it is extracted.
#'
#' @param files the file table being built, with `path`, `size`, `checksum`,
#'   `checksum_type`, and `downloaded` columns, and optionally `extracted`
#' @param download_to the folder the deposit was saved in
#'
#' @returns `files` with `downloaded` corrected against the file system, plus
#'   `size_on_disk` and `checksum_ok` columns
#' @keywords internal
.reshare_verify_downloads <- function(files, download_to) {
  if (is.null(files) || nrow(files) == 0) return(files)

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

  expected <- suppressWarnings(as.numeric(files$size %||% rep(NA_real_, nrow(files))))
  ok <- ok & (is.na(expected) | files$size_on_disk == expected) %in% TRUE

  # ReShare's hash_type has only ever been observed as "MD5" (verified live on
  # a real file), but the field is published per-file rather than fixed, so
  # the type is checked exactly as Dataverse's checksum_type is, rather than
  # assumed.
  is_md5 <- !is.na(files$checksum_type) & files$checksum_type == "md5"
  to_hash <- which(ok & is_md5 & !is.na(files$checksum) &
                     grepl("^[0-9a-f]{32}$", files$checksum, ignore.case = TRUE))
  for (i in to_hash) {
    got <- tryCatch(unname(tools::md5sum(full[[i]])), error = \(e) NA_character_)
    files$checksum_ok[[i]] <- identical(tolower(got), tolower(files$checksum[[i]]))
  }
  ok <- ok & !(files$checksum_ok %in% FALSE)

  files$downloaded <- ok & files$downloaded %in% TRUE

  if (any(unzipped)) files$downloaded[unzipped] <- TRUE
  files
}
