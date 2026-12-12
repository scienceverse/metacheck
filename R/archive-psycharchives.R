# PsychArchives (ZPID) is a DSpace repository. Unlike ResearchBox (which has no
# API, forcing archive-researchbox.R to scrape HTML and download a whole zip just
# to list its contents), PsychArchives exposes the legacy DSpace 6 REST API at
# https://www.psycharchives.org/rest/. That lets us LIST public bitstreams
# (name, size, retrieve URL) without downloading anything, so this file mirrors
# archive-researchbox.R structurally but defers the actual byte-fetch to
# download_repo_files() (the Zenodo/OSF pattern) rather than downloading eagerly.
#
# Access control is handled for us by the API: a restricted item's protected
# bitstreams simply do not appear in /bitstreams, so listing only ever yields
# publicly retrievable files.
#
# PsychArchives is not the only installation of this API: any DSpace <=6
# installation exposes the identical /rest/ shape. The functions below
# (.psycharchives_rest, .psycharchives_info, and therefore the exported
# psycharchives_info()/psycharchives_file_download()) take/derive a `host`
# rather than assuming www.psycharchives.org, so they work unmodified for any
# host in .dspace_legacy_hosts() -- see dspace_links() below, which is the
# general (all-hosts) counterpart to psycharchives_links() (PsychArchives
# only, kept for anyone calling it directly and expecting only PsychArchives
# results). Other installations found and verified live 2026-09-11 via
# DataCite's public client registry (api.datacite.org/clients?software=dspace,
# 169 results) filtered to hosts answering GET /rest/test with "REST api is
# running." (the same legacy-API health check psycharchives.org answers) --
# hosts answering the newer DSpace 7+ /server/api/ shape instead are handled
# separately, in archive-dspace7.R.
.dspace_legacy_hosts <- function() {
  c(
    "www.psycharchives.org",         # PsychArchives, ZPID (Germany)
    "bonndoc.ulb.uni-bonn.de",       # bonndoc, University of Bonn (Germany)
    # dspace.ut.ee (University of Tartu) was listed here AND in
    # .dspace7_hosts(), so every citation of it was looked up through both
    # API families and listed twice. It runs DSpace 7: its /server/api
    # answers with a HAL root document (application/hal+json, HTTP 200, in
    # Internet Archive captures from 2024-01 to 2026-08-26), while its /rest
    # is DSpace 7's optional copy of the old API, whose own index page reads
    # "This REST API is deprecated and will be removed in v8" (capture of
    # 2025-08-05). Kept in .dspace7_hosts() only (2026-10-13; the host
    # itself did not answer from here that day, so the captures were used).
    "qsardb.org",                    # QsarDB
    "repositorio-digital.cide.edu",  # CIDE (Mexico)
    "ses.library.usyd.edu.au",       # University of Sydney eScholarship (Australia)

    # -- added 2026-10-05, issue #461: confirmed live via GET /rest/test ->
    # "REST api is running." (the same legacy-API health check as the hosts
    # above). Note: ecommons.cornell.edu, also proposed by issue #461 under
    # this same list, was NOT added here -- confirmed live 2026-10-05 that
    # /rest/test actually 404s there (a DSpace-CRIS branded 404 page), and
    # /server/api instead returns a real DSpace 8 root document -- it is a
    # DSpace 7+ host and belongs in .dspace7_hosts() (archive-dspace7.R)
    # instead, where it has been added.
    "datastorre.stir.ac.uk"          # University of Stirling DataSTORRE (UK)
  ) |>
    # and the hosts the repository survey found (#636; R/repo-tables.R)
    c(.dspace_legacy_hosts_survey())
}

.dspace_legacy_host_regex <- function() {
  paste(gsub("\\.", "\\\\.", .dspace_legacy_hosts()), collapse = "|")
}

# Extract (host, handle) from any reference to a known legacy-DSpace
# installation: a real hyperlink already carries its own host, so the handle
# is read out of the URL regardless of that installation's own handle prefix
# (e.g. "20.500.xxxx"); a BARE mention with no host attached (no domain in the
# text at all) can only be attributed to PsychArchives, since its prefix
# (20.500.12034) is the only one this package has on record -- another
# installation's own prefix would need to be looked up and added here before
# its bare mentions could be recognised the same way.
#
# Vectorised; returns a data.frame(host, handle) the same length as `url`,
# both NA for an element that matches neither case.
.dspace_legacy_parse <- function(url) {
  url <- as.character(url)
  n <- length(url)
  host <- rep(NA_character_, n)
  handle <- rep(NA_character_, n)
  has_url <- !is.na(url) & nzchar(url)
  if (!any(has_url)) return(data.frame(host = host, handle = handle, stringsAsFactors = FALSE))

  host_regex <- .dspace_legacy_host_regex()
  for (i in which(has_url)) {
    u <- url[i]
    hm <- regmatches(u, regexpr(host_regex, u, ignore.case = TRUE, perl = TRUE))
    if (length(hm) > 0) {
      host[i] <- tolower(hm)
    } else if (grepl("20\\.500\\.12034/[0-9]+", u)) {
      host[i] <- "www.psycharchives.org"
    }
    hd <- regmatches(u, regexpr("[0-9]{1,5}(?:\\.[0-9]+){0,3}/[0-9A-Za-z.]+", u, perl = TRUE))
    if (length(hd) > 0) handle[i] <- sub("[.,;]+$", "", hd)
  }
  data.frame(host = host, handle = handle, stringsAsFactors = FALSE)
}

# Extract the handle suffix (e.g. "20.500.12034/17526") from any PsychArchives
# reference: a hdl.handle.net URL, a psycharchives.org item page, or a bare
# handle. Returns NA_character_ when no handle is present. Kept as a thin
# wrapper over the general .dspace_legacy_parse() so existing callers are
# unaffected.
.psycharchives_handle <- function(url) {
  .dspace_legacy_parse(url)$handle[[1]]
}

#' Find DSpace (legacy REST API) Links in Papers
#'
#' Get all links to any of the legacy-DSpace-REST installations in
#' \code{.dspace_legacy_hosts()} (PsychArchives plus the others verified
#' 2026-09-11 -- see the note at the top of this file): real hyperlinks from
#' the paper's own \code{url} table, plus a body-text fallback. The fallback
#' recognises a bare mention (no hostname attached) only for PsychArchives'
#' own handle prefix (20.500.12034) -- see \code{.dspace_legacy_parse()} for
#' why the other installations' bare mentions cannot be resolved the same way.
#' This is the general (all-hosts) counterpart to \code{psycharchives_links()},
#' which stays PsychArchives-only for anyone calling it directly.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the DSpace url in the first (href) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' dspace_links(paper)
dspace_links <- function(paper) {
  href <- text <- NULL
  host_regex <- .dspace_legacy_host_regex()

  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl(host_regex, href, ignore.case = TRUE))

  ds_bare_regex <- paste0(
    "(?:https?://)?(?:www\\.)?(?:", host_regex, ")/[A-Za-z0-9/._-]+",
    "|(?:https?://)?(?:hdl\\.handle\\.net/)?20\\.500\\.12034/[0-9]+"
  )
  other_ds <- text_search(paper, ds_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  dplyr::bind_rows(found_href, other_ds, .dspace_legacy_doi_links(paper)) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()
}

# PsychArchives' DOIs (prefix 10.23668), each replaced by the address it is
# registered with when that is on a legacy-DSpace host (#695). A paper may
# give its data only as a DOI ("doi.org/10.23668/psycharchives.12959"), and
# the number in the DOI is not the item's handle: that DOI leads to
# www.psycharchives.org/jspui/handle/20.500.12034/8459 (DataCite, checked
# 2026-11-19), so the address has to be looked up, as invenio_links() does
# for DOIs of InvenioRDM installations. A DOI that leads elsewhere, that
# DataCite calls a publication (#637; .repo_doi_url(), R/repo-kind.R), or
# that could not be looked up, gives no row.
.dspace_legacy_doi_links <- function(paper) {
  href <- text <- NULL
  doi_rx <- "(?:https?://)?(?:dx\\.)?(?:doi\\.org/)?(10\\.23668/[-._;()/:A-Za-z0-9]+[A-Za-z0-9])"
  in_url <- .paper_links(paper)
  in_url <- in_url[grepl(doi_rx, in_url$href, perl = TRUE, ignore.case = TRUE), , drop = FALSE]
  in_text <- text_search(paper, doi_rx, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))
  found <- dplyr::bind_rows(in_url, in_text)
  if (nrow(found) == 0) return(found)
  doi <- regmatches(found$href, regexpr(doi_rx, found$href, perl = TRUE, ignore.case = TRUE))
  doi <- sub(doi_rx, "\\1", doi, perl = TRUE, ignore.case = TRUE)
  host_regex <- .dspace_legacy_host_regex()
  uniq_doi <- unique(doi[!is.na(doi) & nzchar(doi)])
  if (length(uniq_doi) >= 2L && .is_native_fn(.repo_doi_url)) {
    tryCatch(.repo_doi_records(uniq_doi), error = \(e) NULL)
  }
  found$href <- vapply(doi, \(d) {
    u <- .repo_doi_url(d)$url
    if (!is.na(u) && grepl(host_regex, u, ignore.case = TRUE, perl = TRUE)) u else NA_character_
  }, character(1), USE.NAMES = FALSE)
  found[!is.na(found$href), , drop = FALSE]
}

#' Find PsychArchives Links in Papers
#'
#' Get all PsychArchives links: real hyperlinks from the paper's own `url`
#' table, plus a body-text fallback for a BARE mention (a handle like
#' "20.500.12034/17526" is routinely cited without any URL scheme at all)
#' that the source PDF/HTML never encoded as an actual hyperlink — the `url`
#' table only ever contains links the source document itself made clickable.
#' Same two-tier approach `github_links()` uses for GitHub.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the PsychArchives url in the first (href) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' psycharchives_links(paper)
psycharchives_links <- function(paper) {
  href <- text <- NULL

  # Match both the psycharchives.org item pages and the hdl.handle.net handle
  # form (20.500.12034/...) that resolves to the same item.
  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl("psycharchives\\.org|20\\.500\\.12034/", href,
                        ignore.case = TRUE))

  pa_bare_regex <- paste0(
    "(?:https?://)?(?:www\\.)?psycharchives\\.org/[A-Za-z0-9/._-]+",
    "|(?:https?://)?(?:hdl\\.handle\\.net/)?20\\.500\\.12034/[0-9]+"
  )
  other_pa <- text_search(paper, pa_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # See osf_links() for why this normalization is needed: a real hyperlink and
  # a bare body-text mention of the same repo commonly differ only by a
  # trailing slash, and left un-normalized that turns one repo into two
  # throughout repo_check.
  # a PsychArchives DOI, by the address it is registered with (#695)
  by_doi <- .dspace_legacy_doi_links(paper)
  by_doi <- by_doi[grepl("psycharchives\\.org", by_doi$href, ignore.case = TRUE), , drop = FALSE]
  dplyr::bind_rows(found_href, other_pa, by_doi) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()
}

# The columns of a record that was read and the kind of each, which the
# records get too when none of a call was read (see .info_same_columns())
.psycharchives_info_cols <- c(
  PA_title = "character", PA_authors = "character", PA_doi = "character",
  PA_type = "character", PA_rights = "character", PA_license = "character",
  PA_date = "character", PA_abstract = "character", files = "list")

#' Retrieve info from PsychArchives by URL
#'
#' @param pa_url a PsychArchives URL (item page, handle, or hdl.handle.net link),
#'   or a table containing them (e.g., as created by `psycharchives_links()`)
#' @param id_col the index or name of the column that contains PsychArchives URLs,
#'   if `pa_url` is a table
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a cached listing from a prior call for the
#'   same item instead of re-querying PsychArchives (see
#'   [repo_info_cache_clear()]); default `FALSE`
#'
#' @returns a data frame of information
#'   When no record of a call could be read, the result still has the columns
#'   of a record that was read, empty (`NA`), and each reason in `error`.
#' @export
#' @examples
#' \donttest{
#' if (online("www.psycharchives.org")) {
#'   psycharchives_info("https://hdl.handle.net/20.500.12034/17526")
#' }
#' }
psycharchives_info <- function(pa_url, id_col = 1, pb = NULL, cache = FALSE) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "PsychArchives Retrieve"))
    on.exit(pb$terminate())
  }

  # handle list of links
  if (is.data.frame(pa_url)) {
    table <- pa_url
    id_col_name <- colnames(table[id_col])
    raw_urls <- table[[id_col]]
  } else {
    id_col_name <- "pa_url"
    raw_urls <- unique(pa_url) |> stats::na.omit()
    table <- data.frame(pa_url = raw_urls)
  }

  # remove blank, missing, duplicate, or invalid IDs
  ids <- data.frame(
    pa_url = raw_urls
  )
  ids <- ids[!is.na(ids$pa_url), , drop = FALSE] |> unique()
  valid_ids <- unique(ids$pa_url)

  if (length(valid_ids) == 0) {
    ("No valid PsychArchives links") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(table)
  }

  # The hosts of the links are checked (this function serves every DSpace 6
  # host, see .dspace_legacy_hosts()), not psycharchives.org alone; a link
  # without a known host is asked at PsychArchives (.psycharchives_info()).
  hosts <- .dspace_legacy_parse(valid_ids)$host
  hosts[is.na(hosts)] <- "www.psycharchives.org"
  if (!.any_host_online(hosts)) {
    stop(paste(unique(hosts), collapse = ", "), " seems to be offline")
  }

  # iterate over valid IDs
  paste0(
    "Starting PsychArchives retrieval for ",
    length(valid_ids), " item",
    ifelse(length(valid_ids) == 1, "", "s"), "..."
  ) |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  id_info <- vector("list", length(valid_ids))
  miss_idx <- integer(0)
  for (i in seq_along(valid_ids)) {
    id <- valid_ids[[i]]
    cached <- if (isTRUE(cache)) .repo_info_cache_get("psycharchives", id) else NULL
    if (!is.null(cached)) {
      id_info[[i]] <- cached
    } else {
      miss_idx <- c(miss_idx, i)
    }
  }
  if (length(miss_idx) > 1L && .is_native_fn(.psycharchives_info) && .is_native_fn(.psycharchives_rest)) {
    miss_urls <- valid_ids[miss_idx]
    parsed <- .dspace_legacy_parse(miss_urls)
    hosts <- parsed$host
    hosts[is.na(hosts)] <- "www.psycharchives.org"
    handles <- parsed$handle
    valid_h <- which(!is.na(handles))
    items <- vector("list", length(miss_idx))
    if (length(valid_h) > 0L) {
      api_urls <- paste0("https://", hosts[valid_h], "/rest/handle/",
                         handles[valid_h], "?expand=metadata,bitstreams")
      items[valid_h] <- .json_get_many(api_urls, max_active = 6L)
    }
    for (k in seq_along(miss_idx)) {
      i <- miss_idx[[k]]
      info <- .psycharchives_info_parse(miss_urls[[k]], hosts[[k]], handles[[k]],
                                        items[[k]], pb = pb)
      if (isTRUE(cache) && .repo_info_ok(info))
        .repo_info_cache_put("psycharchives", miss_urls[[k]], info)
      id_info[[i]] <- info
    }
  } else {
    for (i in miss_idx) {
      id <- valid_ids[[i]]
      info <- .psycharchives_info(id, pb = pb)
      if (isTRUE(cache) && .repo_info_ok(info))
        .repo_info_cache_put("psycharchives", id, info)
      id_info[[i]] <- info
    }
  }

  info <- id_info |>
    do.call(dplyr::bind_rows, args = _) |>
    .info_same_columns(.psycharchives_info_cols) |>
    dplyr::left_join(ids, by = "pa_url")

  # reduplicate and add original table info
  by <- stats::setNames("pa_url", id_col_name)
  data <- dplyr::left_join(table, info,
    by = by,
    suffix = c("", ".pa")
  )

  paste0("...PsychArchives retrieval complete!") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  return(data)
}

#' Retrieve info from PsychArchives by URL
#'
#' @param pa_url a PsychArchives URL
#' @param pb a progress bar passed from another function
#'
#' @returns a data frame of information
#' @keywords internal
.psycharchives_info <- function(pa_url, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  # Host is derived from pa_url itself (any known legacy-DSpace installation,
  # falling back to PsychArchives for a bare handle with no host attached --
  # see .dspace_legacy_parse()), so this function needs no host parameter of
  # its own and every existing caller (psycharchives_info(),
  # psycharchives_file_download()) automatically supports every host in
  # .dspace_legacy_hosts() without any change on their part.
  parsed <- .dspace_legacy_parse(pa_url)
  # NA is not NULL: a handle on an unknown host requested https://NA/rest (U42)
  host <- parsed$host[[1]]
  if (is.null(host) || is.na(host)) host <- "www.psycharchives.org"
  handle <- parsed$handle[[1]]
  item <- if (is.na(handle)) NULL else
    .psycharchives_rest(paste0("/handle/", handle, "?expand=metadata,bitstreams"), host = host)
  .psycharchives_info_parse(pa_url, host, handle, item, pb = pb)
}
attr(.psycharchives_info, "mc_native") <- TRUE

.psycharchives_info_parse <- function(pa_url, host, handle, item, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  paste0("* Retrieving info from ", pa_url, "...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  # set up return table
  obj <- data.frame(
    pa_url = pa_url
  )

  if (is.na(handle)) {
    warning(pa_url, " is not a valid PsychArchives handle", call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  item_id <- item$uuid %||% item$id
  if (is.null(item) || is.null(item_id)) {
    warning(pa_url, " could not be found", call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  # Item-level metadata (title, authors, DOI, rights, date).
  md <- item$metadata
  if (is.null(md)) {
    meta <- .psycharchives_rest(paste0("/items/", item_id, "?expand=metadata"), host = host)
    md <- meta$metadata
  }
  md <- md %||% list()
  md_val <- function(key) .dspace_md_val(md, key)

  # %empty_or% (not %||%) because item$name can come back as a length-zero
  # value rather than NULL; %||% letting that through would break the $<-
  # assignment below with "replacement has 0 rows".
  obj$PA_title    <- item$name %empty_or% md_val("dc.title")
  obj$PA_authors  <- md_val("dc.contributor.author")
  obj$PA_doi      <- md_val("dc.identifier.doi")
  # what the item is (dc.type): repo_check ignores a publication (#637)
  obj$PA_type     <- md_val("dc.type")
  # Two different things, kept apart (2026-10-13). dc.rights holds the ACCESS
  # level on PsychArchives ("openAccess", "restrictedAccess", ...), which drives
  # repo_check's restricted-access flag. The reuse licence is in
  # dc.rights.license (its text, e.g. "Terms for individual files apply") and
  # dc.rights.uri (its address); 20.500.12034/17526 has all three. Before, the
  # access level was also reported as the licence.
  # Other installations put the licence itself in dc.rights (DSpace 5's
  # datastorre.stir.ac.uk: "CC-BY 4.0"), so dc.rights is the licence of last
  # resort when it is not one of the standard access-level terms.
  obj$PA_rights   <- md_val("dc.rights")
  obj$PA_license  <- md_val("dc.rights.license")
  if (is.na(obj$PA_license)) obj$PA_license <- md_val("dc.rights.uri")
  if (is.na(obj$PA_license) && !is.na(obj$PA_rights) && !.dspace_access_word(obj$PA_rights))
    obj$PA_license <- obj$PA_rights
  obj$PA_date     <- md_val("dc.date.available")
  obj$PA_abstract <- md_val("dc.description.abstract")

  # Public bitstream list. Restricted bitstreams are omitted by the API, so this
  # only ever contains publicly retrievable files.
  bitstreams <- item$bitstreams
  if (is.null(bitstreams)) {
    bitstreams <- .psycharchives_rest(paste0("/items/", item_id, "/bitstreams?limit=1000"),
                                      host = host)
  }
  # Only the ORIGINAL bundle holds what the author deposited, as for DSpace 7
  # (see archive-dspace7.R). The others are added by DSpace itself: LICENSE
  # (license.txt, the deposit agreement with the repository, not the reuse
  # licence, which is read from the metadata above), TEXT (text extracted from
  # deposited PDFs, e.g. paper.pdf.txt) and THUMBNAIL (preview images). Listing
  # them counted files nobody shared. A bitstream without a bundleName is kept.
  bundle <- vapply(bitstreams, \(b) b$bundleName %empty_or% NA_character_,
                   character(1))
  bitstreams <- bitstreams[is.na(bundle) | bundle == "ORIGINAL"]
  file_list <- if (length(bitstreams) == 0) {
    data.frame(
      name = character(0),
      size = numeric(0),
      retrieve = character(0)
    )
  } else {
    # %empty_or% (not %||%) because a field can come back as a length-zero
    # value rather than NULL; vapply(..., character(1)/numeric(1)) requires
    # exactly length 1 from every call.
    data.frame(
      name = vapply(bitstreams, \(b) b$name %empty_or% NA_character_, character(1)),
      size = vapply(bitstreams, \(b) as.numeric(b$sizeBytes %empty_or% NA_real_), numeric(1)),
      # DSpace 6 gives the link from the server root ("/rest/bitstreams/
      # <uuid>/retrieve"), DSpace 5 from the REST root ("/bitstreams/<id>/
      # retrieve"), which answers 404 unless /rest is put in front
      # (datastorre.stir.ac.uk, verified 2026-10-13).
      retrieve = vapply(bitstreams,
        \(b) if (is.null(b$retrieveLink)) NA_character_
             else paste0("https://", host,
                         if (startsWith(b$retrieveLink, "/rest/")) "" else "/rest",
                         b$retrieveLink),
        character(1))
    )
  }
  obj$files <- list(file_list)

  return(obj)
}

# One DSpace legacy-REST request returning parsed JSON, or NULL on any failure
# / non-200. `host` defaults to PsychArchives so any pre-existing call site
# that never passed one keeps its exact prior behaviour. Kept internal and
# unexported; mirrors the httr2 error handling used elsewhere.
.psycharchives_rest <- function(path, host = "www.psycharchives.org") {
  .json_get(paste0("https://", host, "/rest", path))
}
attr(.psycharchives_rest, "mc_native") <- TRUE

# TRUE for a dc.rights value that is one of the standard words for the level
# of access ("openAccess", "restrictedAccess", ...): a statement about who
# may open the item, not a licence. Used for DSpace 6 and DSpace 7.
.dspace_access_word <- function(rights) {
  grepl("^(open|restricted|embargoed|closed|metadataOnly)Access$", rights, ignore.case = TRUE)
}

# The values a DSpace item's metadata has for the first of `keys` that it has
# a value for, joined by "; "; NA when it has none. `md` is the item's
# metadata as either version gives it: DSpace 6 a list of entries that each
# name their `key` and `value`, DSpace 7 a list by key of the entries with
# their `value`. Both functions that read an item defined this themselves.
.dspace_md_val <- function(md, keys) {
  for (key in keys) {
    entries <- if (is.null(names(md))) Filter(\(m) identical(m$key, key), md) else md[[key]]
    if (!is.null(entries) && length(entries) > 0) {
      # %empty_or% (not %||%) because m$value can come back as a length-zero
      # value rather than NULL; vapply(..., character(1)) requires exactly
      # length 1 from every call.
      vals <- vapply(entries, \(m) m$value %empty_or% NA_character_, character(1))
      vals <- vals[!is.na(vals)]
      if (length(vals) > 0) return(paste(vals, collapse = "; "))
    }
  }
  NA_character_
}

# The table of files psycharchives_file_download() and
# dspace7_file_download() return, which was written out in both: one row per
# file of each link (`url_col`, name, file_url, file_location, size, isdir,
# ext, type), for several links the links as given with the files joined.
# `info_of(url)` gives the record of one link, or NULL (also a record with an
# `error` column counts as not read: NULL is returned for that link).
# `fields` names, for each attribute the result carries (a value per link,
# named by the link), the column of the record that holds it. `say_empty`:
# whether the progress bar is told that a record has no files.
.dspace_file_listing <- function(urls, url_col, info_of, fields, pb, say_empty = FALSE) {
  with_attrs <- function(x, values) {
    for (k in names(values)) attr(x, k) <- values[[k]]
    x
  }
  one <- function(url) {
    paste0("* Listing files from ", url, "...") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    info <- info_of(url)
    if (is.null(info) || "error" %in% names(info)) return(NULL)
    values <- lapply(fields, \(col) stats::setNames(info[[col]] %||% NA_character_, url))

    file_list <- info$files[[1]]
    if (is.null(file_list) || nrow(file_list) == 0) {
      if (say_empty) {
        paste0("- ", url, " contained no files") |>
          list(what = _) |>
          pb$tick(0, tokens = _)
      }
      empty <- data.frame(
        url = character(0), name = character(0), file_url = character(0),
        file_location = character(0), size = numeric(0), isdir = logical(0),
        ext = character(0), type = character(0))
      names(empty)[[1]] <- url_col
      return(with_attrs(empty, values))
    }

    # file_location = NA marks the file as not yet downloaded: only its
    # address and size are listed, and download_repo_files() fetches it later
    files <- data.frame(
      url = rep(url, nrow(file_list)),
      name = file_list$name,
      file_url = file_list$retrieve,
      file_location = NA_character_,
      size = file_list$size,
      isdir = FALSE)
    names(files)[[1]] <- url_col
    files$ext <- strsplit(files$name, "\\.") |>
      sapply(\(x) if (length(x) < 2) "" else x[[length(x)]]) |>
      tolower()
    files <- dplyr::left_join(files, metacheck::file_types, by = "ext")
    with_attrs(files, values)
  }

  if (length(urls) == 1) return(one(urls))

  # several links: each distinct one listed once, then joined to the links
  # as given
  file_lists <- lapply(unique(urls) |> setdiff(NA), one)
  info <- do.call(dplyr::bind_rows, args = file_lists)
  if (nrow(info) == 0) return(NULL)
  df <- dplyr::left_join(stats::setNames(data.frame(urls), url_col), info, by = url_col)
  with_attrs(df, lapply(stats::setNames(nm = names(fields)),
                        \(k) unlist(lapply(file_lists, \(x) attr(x, k)))))
}

#' Retrieve public file list from PsychArchives by URL
#'
#' Lists the publicly retrievable bitstreams of one or more PsychArchives items
#' via the DSpace REST API, without downloading them. Each row carries an
#' absolute `file_url` (the bitstream retrieve endpoint) so the actual bytes are
#' fetched later by [download_repo_files()], the same deferred path used for
#' Zenodo and OSF. Restricted files are omitted by the API and never appear here.
#'
#' @param pa_url a vector of PsychArchives URLs
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a cached listing from a prior call for the
#'   same item instead of re-querying PsychArchives (see
#'   [repo_info_cache_clear()]); default `FALSE`
#'
#' @returns a data frame of file information (one row per public bitstream)
#' @export
#' @examples
#' \donttest{
#' if (online("www.psycharchives.org")) {
#'   # lists the public files, which download_repo_files() can then fetch
#'   psycharchives_file_download("https://hdl.handle.net/20.500.12034/17526")
#' }
#' }
psycharchives_file_download <- function(pa_url, pb = NULL, cache = FALSE) {
  # no link: nothing to list (the function stopped with "subscript out of
  # bounds")
  if (length(pa_url) == 0) return(NULL)

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  # Pre-batch uncached REST item lookups when multiple unique URLs are passed
  uniq_urls <- setdiff(unique(pa_url), NA)
  prefetched <- new.env(parent = emptyenv())
  if (length(uniq_urls) > 1L && .is_native_fn(.psycharchives_info) && .is_native_fn(.psycharchives_rest)) {
    miss_urls <- uniq_urls[!vapply(uniq_urls, function(u) {
      isTRUE(cache) && !is.null(.repo_info_cache_get("psycharchives", u))
    }, logical(1))]
    if (length(miss_urls) > 1L) {
      parsed <- .dspace_legacy_parse(miss_urls)
      hosts <- parsed$host
      hosts[is.na(hosts)] <- "www.psycharchives.org"
      handles <- parsed$handle
      valid_h <- which(!is.na(handles))
      items <- vector("list", length(miss_urls))
      if (length(valid_h) > 0L) {
        api_urls <- paste0("https://", hosts[valid_h], "/rest/handle/",
                           handles[valid_h], "?expand=metadata,bitstreams")
        items[valid_h] <- .json_get_many(api_urls, max_active = 6L)
      }
      for (k in seq_along(miss_urls)) {
        info <- .psycharchives_info_parse(miss_urls[[k]], hosts[[k]], handles[[k]],
                                          items[[k]], pb = pb)
        if (isTRUE(cache) && .repo_info_ok(info))
          .repo_info_cache_put("psycharchives", miss_urls[[k]], info)
        assign(miss_urls[[k]], info, envir = prefetched)
      }
    }
  }

  # the record of one link, from the stored listings when asked
  info_of <- function(url) {
    if (exists(url, envir = prefetched, inherits = FALSE)) {
      return(get(url, envir = prefetched, inherits = FALSE))
    }
    cached <- if (isTRUE(cache)) .repo_info_cache_get("psycharchives", url) else NULL
    if (!is.null(cached)) return(cached)
    info <- .psycharchives_info(url, pb = pb)
    if (isTRUE(cache) && .repo_info_ok(info))
      .repo_info_cache_put("psycharchives", url, info)
    info
  }
  # Rights flag (e.g. "restrictedAccess"), licence, doi and type of record
  # are carried as attributes rather than columns, so the file table stays
  # file-only while repo_check can still read them without a new request.
  # The licence is its own attribute: PA_rights is the access level, which
  # used to be reported as the licence.
  .dspace_file_listing(pa_url, "pa_url", info_of, pb = pb,
                       fields = c(rights = "PA_rights", license = "PA_license",
                                  doi = "PA_doi", record_type = "PA_type"))
}
