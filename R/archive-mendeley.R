# Mendeley Data (https://data.mendeley.com) is a single hosted service run by
# Elsevier, the same relationship Figshare has to its own institutional
# "branded" pages (see archive-figshare.R) -- an institution can run a
# white-labelled front end on its own domain (e.g. Washington University's
# "Digital Commons Data", digitalcommonsdata.wustl.edu) while the data itself
# lives on the same backend: verified live 2026-09-12, that front end's own
# /public-api/datasets/<id> answered with a real Mendeley Data dataset (not
# one belonging to that institution), proving the API is host-independent.
# Detection therefore keys off the DOI prefix (10.17632, always resolves via
# data.mendeley.com regardless of which domain a paper's citation used)
# rather than a host list, unlike Dataverse/DSpace's many independent
# installations.
#
# Every field name below (name/doi/contributors/data_licence/files/
# content_details) was read from a real response, not guessed from
# documentation -- verified live 2026-09-12 against dataset vjtxybrc28
# (GET https://data.mendeley.com/public-api/datasets/vjtxybrc28).
#
# Known API quirk: passing a `version` query parameter (even the dataset's
# only/current version) makes the `files` array come back empty -- confirmed
# live 2026-09-12 across three different real datasets. This looks like a bug
# in Mendeley's own API rather than anything specific to a particular
# dataset, but it means this integration can only reliably list files for a
# dataset's CURRENT version, not a specific older version a paper's DOI might
# cite (data.mendeley.com/datasets/<id>/<version>) -- .mendeley_id() below
# therefore drops any version suffix, the same way .figshare_id() does for
# Figshare's own version suffix.

#' Find Mendeley Data Links in Papers
#'
#' Get all Mendeley Data links: real hyperlinks from the paper's own `url`
#' table, plus a body-text fallback for a BARE mention (a DOI like
#' "10.17632/vjtxybrc28.1" is routinely cited without any URL scheme at all)
#' that the source PDF/HTML never encoded as an actual hyperlink -- the `url`
#' table only ever contains links the source document itself made clickable.
#' Same two-tier approach `zenodo_links()` uses.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the Mendeley Data url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' mendeley_links(paper)
mendeley_links <- function(paper) {
  href <- text <- NULL

  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl("data\\.mendeley\\.com|10\\.17632/", href, ignore.case = TRUE))

  mendeley_bare_regex <- paste0(
    "(?:https?://)?data\\.mendeley\\.com/datasets/[A-Za-z0-9]+(?:/[0-9]+)?",
    "|(?:https?://)?(?:doi\\.org/)?10\\.17632/[A-Za-z0-9]+(?:\\.[0-9]+)?"
  )
  other_mendeley <- text_search(paper, mendeley_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # See osf_links() for why this normalization is needed: a real hyperlink and
  # a bare body-text mention of the same repo commonly differ only by a
  # trailing slash, and left un-normalized that turns one repo into two
  # throughout repo_check.
  links <- dplyr::bind_rows(found_href, other_mendeley) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()

  links$mendeley_url <- links$href
  links$mendeley_id <- .mendeley_id(links$mendeley_url)
  links$mendeley_link <- ifelse(
    is.na(links$mendeley_id),
    NA_character_,
    paste0("https://doi.org/10.17632/", links$mendeley_id)
  )

  return(links)
}

#' Get Mendeley Data dataset ID from URL or DOI
#'
#' @param mendeley_url a vector of URLs or DOIs to Mendeley Data datasets
#'
#' @returns a character vector of dataset IDs
#' @keywords internal
.mendeley_id <- function(mendeley_url) {
  # The version suffix (DOI's trailing ".<n>", or the URL's trailing
  # "/<n>") is dropped -- see the file-level note above on why only the
  # current version's files can be listed at all.
  patterns <- c(
    # a bare id
    "^([A-Za-z0-9]+)$",
    "10\\.17632/([A-Za-z0-9]+)(?:\\.[0-9]+)?",
    "data\\.mendeley\\.com/datasets/([A-Za-z0-9]+)(?:/[0-9]+)?"
  )

  .id_from_patterns(mendeley_url, patterns)
}

# The columns of a record that was read and the kind of each, which the
# records get too when none of a call was read (see .info_same_columns())
.mendeley_info_cols <- c(
  title = "character", doi = "character", description = "character",
  publication_date = "character", updated_date = "character",
  authors = "list", license = "character", files = "list")

#' Retrieve info from Mendeley Data by URL
#'
#' @param mendeley_url a Mendeley Data URL or DOI, or a table containing them
#'   (e.g., as created by [mendeley_links()])
#' @param id_col the index or name of the column that contains Mendeley Data
#'   URLs, if `mendeley_url` is a table
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a previously cached listing for a dataset
#'   already looked up (see [repo_info_cache_clear()]) instead of re-querying the
#'   API. Off by default.
#'
#' @returns a data frame of information
#'   When no record of a call could be read, the result still has the columns
#'   of a record that was read, empty (`NA`), and each reason in `error`.
#' @export
#' @examples
#' \donttest{
#' if (online("data.mendeley.com")) {
#'     mendeley_info("https://doi.org/10.17632/vjtxybrc28.1")
#' }
#' }
mendeley_info <- function(mendeley_url, id_col = 1, pb = NULL, cache = FALSE) {
  if (!online("data.mendeley.com")) {
    stop("data.mendeley.com seems to be offline")
  }

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Mendeley Data Retrieve"))
    on.exit(pb$terminate())
  }

  fetch_many <- if (.is_native_fn(.mendeley_info)) {
    function(id_lists, pb = NULL) {
      mids <- vapply(id_lists, function(x) as.character(x[[1]]), character(1))
      api_urls <- paste0("https://data.mendeley.com/public-api/datasets/", mids)
      resps <- .batch_query_throttled(api_urls, msg = NULL,
                                      throttle_capacity = 5, throttle_fill_time_s = 1)
      lapply(seq_along(mids), function(i) {
        .mendeley_info_parse(mids[[i]], resps[[i]], pb = pb)
      })
    }
  } else NULL

  .repo_info_table(mendeley_url, id_col, url_col = "mendeley_url", id_name = "mendeley_id",
                   id_fun = .mendeley_id, fetch = .mendeley_info, label = "Mendeley Data",
                   unit = "dataset", cache = cache, pb = pb, cache_host = "mendeley",
                   cols = .mendeley_info_cols, fetch_many = fetch_many)
}

#' Retrieve info from one Mendeley Data dataset
#'
#' @param mendeley_id a Mendeley Data dataset ID
#' @param pb a progress bar passed from another function
#'
#' @returns a data frame of information
#' @keywords internal
.mendeley_info <- function(mendeley_id, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  # No `version` query param -- see the file-level note above: adding one
  # (even the dataset's only version) makes the API's own `files` array come
  # back empty, so this always reads the CURRENT version's files.
  api_url <- paste0("https://data.mendeley.com/public-api/datasets/", mendeley_id)

  resp <- .batch_query(api_url, msg = NULL)[[1]]
  .mendeley_info_parse(mendeley_id, resp, pb = pb)
}
attr(.mendeley_info, "mc_native") <- TRUE

.mendeley_info_parse <- function(mendeley_id, resp, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  paste0("* Retrieving info from Mendeley Data ", mendeley_id, "...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  obj <- data.frame(mendeley_id = mendeley_id)

  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    warning(mendeley_id, " could not be found", call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  rec <- tryCatch(
    httr2::resp_body_json(resp),
    error = \(e) NULL
  )
  if (is.null(rec)) {
    obj$error <- "parse_error"
    return(obj)
  }
  # A missing dataset has also been answered with HTTP 200 and only an error in
  # the body ({"error":{"message":"error - dataset not found","status":404}},
  # seen 2026-10-05; by 2026-10-14 the same request returned HTTP 400). Treat
  # that body as "unfound" as well, rather than as a dataset with no fields.
  if (!is.null(rec$error) && is.null(rec$id)) {
    warning(mendeley_id, " could not be found", call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  authors_field <- rec$contributors
  authors <- if (is.list(authors_field)) {
    # %empty_or% (not %||%) because first_name/last_name can come back as
    # length-zero values rather than NULL; vapply(..., character(1))
    # requires exactly length 1 from every call.
    vapply(authors_field, function(a) {
      full <- trimws(paste(a$first_name %empty_or% "", a$last_name %empty_or% ""))
      if (nzchar(full)) full else NA_character_
    }, character(1))
  } else {
    character(0)
  }

  # Scalar fields use %empty_or% (not %||%) because a JSON field can come
  # back as a length-zero value (e.g. an empty array) rather than NULL; %||%
  # would let that through unchanged and break the $<- assignment below with
  # "replacement has 0 rows". List-wrapped fields (authors, files) don't
  # need it: wrapping in list() always yields length 1.
  obj$title <-            rec$name %empty_or% NA_character_
  obj$doi <-              .field_or_value(rec$doi, "id") %empty_or% NA_character_
  obj$description <-      rec$description %empty_or% NA_character_
  obj$publication_date <- rec$publish_date %empty_or% NA_character_
  obj$updated_date <-     rec$modified_on %empty_or% NA_character_
  obj$authors <-          list(authors)
  obj$license <-          .field_or_value(rec$data_licence, "short_name") %empty_or%
                          .field_or_value(rec$data_licence, "full_name") %empty_or%
                          NA_character_
  obj$files <-            list(rec$files %||% list())

  return(obj)
}
