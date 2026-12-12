# Is a repository record a data or code deposit, or a publication (#637)?
#
# Institutional repositories (DSpace, EPrints) hold papers, books and theses
# beside data, and a paper often cites one of its own earlier papers or a
# thesis there. Such a record is not a deposit, and repo_check ignores it.
# - A DOI's kind is known before its record is read: DataCite's record of a
#   DOI gives its registered address and its resource type in one request
#   (verified 2026-11-13: 10.17037/data.174, 10.5525/gla.researchdata.2235
#   and 10.7801/330 are "Dataset"). A DOI DataCite does not have (a journal
#   article registered with Crossref) is looked up through the handle
#   service, as before.
# - A plain link carries no type, so the record read anyway decides: EPrints
#   records give `type` (data_collection or dataset on the data repositories;
#   article on IIASA's), DSpace items dc.type. When the record gives none,
#   the deposit is kept only when it holds data or code files.

# DataCite resource types (resourceTypeGeneral) of publications
.publication_resource_types <- c(
  "Text", "JournalArticle", "Journal", "Book", "BookChapter", "ConferencePaper",
  "ConferenceProceeding", "Dissertation", "Preprint", "Report", "PeerReview", "Standard")

# Does a repository record's own type (EPrints `type`, DSpace dc.type, or a
# DataCite resource type) say it is a publication? NA when there is no type.
# EPrints' own publication types: article, book, book_section, monograph,
# conference_item, thesis, patent; DSpace's dc.type is free text ("Article",
# "Journal article", "Doctoral thesis", "Working paper", "Text", ...).
.repo_publication_type <- function(type) {
  t <- tolower(trimws(as.character(type)))
  t <- gsub("[_-]+", " ", t)
  # Zenodo's "publication" (InvenioRDM: "publication-article", ...), poster
  # and presentation are publications too
  out <- grepl(paste0("\\b(publication|article|articles|book|book section|chapter|monograph|conference( item| paper| proceedings?)?",
                      "|proceedings?|thesis|theses|dissertation|patent|report|working paper|preprint|review|journal|text",
                      "|journalarticle|bookchapter|conferencepaper|conferenceproceeding|peerreview|standard",
                      "|letter|editorial|poster|presentation|lecture)\\b"), t, perl = TRUE) |
    t %in% tolower(.publication_resource_types)
  # a record that also names data or software is not a publication
  out <- out & !grepl("\\b(dataset|data set|data collection|data|software|code)\\b", t, perl = TRUE)
  out[is.na(type) | !nzchar(t)] <- NA
  out
}

# Same-session memo of .repo_doi_records(), keyed by the lower-cased DOI
.repo_doi_cache <- new.env(parent = emptyenv())

# DataCite's record of each DOI: its registered address and resource type,
# several requests at once. `in_datacite` is FALSE for a DOI DataCite does not
# have, and NA when the request failed (not remembered, so asked again).
#
# @param doi a character vector of DOIs
# @returns a data frame with doi (lower case), url, resource_type, in_datacite
.repo_doi_records <- function(doi) {
  doi <- unique(tolower(as.character(doi)))
  doi <- doi[!is.na(doi) & nzchar(doi)]
  todo <- doi[!vapply(doi, exists, NA, envir = .repo_doi_cache, inherits = FALSE)]
  if (length(todo)) {
    found_in_batch <- character(0)
    all_conn_failed <- FALSE
    batchable <- !grepl(",", todo, fixed = TRUE)
    batch_dois <- todo[batchable]

    if (length(batch_dois) >= .MULTI_DOI_MIN) {
      enc_dc <- function(d) utils::URLencode(d, reserved = TRUE)
      prefix_len <- nchar("https://api.datacite.org/dois?ids=&page[size]=50", type = "bytes")
      chunks <- .chunk_by_url_budget(
        batch_dois,
        encode_fn = enc_dc,
        prefix_len = prefix_len,
        sep_len = 1L,
        max_items = .DATACITE_BATCH_MAX
      )
      batch_urls <- vapply(chunks, function(ch) {
        sprintf("https://api.datacite.org/dois?ids=%s&page[size]=%d",
                paste(vapply(ch, enc_dc, character(1)), collapse = ","),
                length(ch))
      }, character(1))
      batch_resps <- .batch_query_throttled(batch_urls, msg = NULL,
                                            throttle_capacity = 3, throttle_fill_time_s = 1,
                                            max_active = 3L)
      all_conn_failed <- length(batch_resps) > 0L &&
        all(vapply(batch_resps, function(r) is.null(r) || inherits(r, "error"), logical(1)))
      for (r in batch_resps) {
        if (!inherits(r, "httr2_response") || httr2::resp_status(r) != 200) next
        body <- tryCatch(httr2::resp_body_json(r), error = \(e) NULL)
        items <- if (is.list(body) && is.list(body$data) && is.null(names(body$data))) body$data else list()
        for (it in items) {
          att <- if (is.list(it)) it$attributes else NULL
          d_raw <- if (is.list(it)) (it$id %||% (if (is.list(att)) att$doi else NULL)) else NULL
          if (is.character(d_raw) && length(d_raw) == 1L && nzchar(d_raw) && is.list(att)) {
            k <- tolower(d_raw)
            val <- list(url = att$url %||% NA_character_,
                        resource_type = att$types$resourceTypeGeneral %||% NA_character_,
                        in_datacite = TRUE)
            assign(k, val, envir = .repo_doi_cache)
            found_in_batch <- c(found_in_batch, k)
          }
        }
      }
    }

    fb_todo <- if (all_conn_failed) todo[!batchable] else setdiff(todo, found_in_batch)
    if (length(fb_todo)) {
      resps <- .batch_query_throttled(paste0("https://api.datacite.org/dois/", utils::URLencode(fb_todo)),
                                      msg = NULL, throttle_capacity = 3, throttle_fill_time_s = 1,
                                      max_active = 3L)
      for (k in seq_along(fb_todo)) {
        r <- resps[[k]]
        st <- if (inherits(r, "httr2_response")) httr2::resp_status(r) else NA_integer_
        a <- if (st %in% 200) tryCatch(httr2::resp_body_json(r)$data$attributes, error = \(e) NULL)
        val <- if (!is.null(a)) {
          list(url = a$url %||% NA_character_, resource_type = a$types$resourceTypeGeneral %||% NA_character_, in_datacite = TRUE)
        } else if (st %in% 404) {
          list(url = NA_character_, resource_type = NA_character_, in_datacite = FALSE)
        }
        if (!is.null(val)) assign(fb_todo[k], val, envir = .repo_doi_cache)
      }
    }
  }
  rec <- lapply(doi, \(d) if (exists(d, envir = .repo_doi_cache, inherits = FALSE)) get(d, envir = .repo_doi_cache) else
    list(url = NA_character_, resource_type = NA_character_, in_datacite = NA))
  data.frame(doi = doi,
             url = vapply(rec, \(x) as.character(x$url %||% NA), character(1)),
             resource_type = vapply(rec, \(x) as.character(x$resource_type %||% NA), character(1)),
             in_datacite = vapply(rec, \(x) as.logical(x$in_datacite), logical(1)))
}

# The address a DOI is registered with, unless DataCite calls it a
# publication: DataCite's registered address, else (a DOI DataCite does not
# have, or DataCite did not answer) the handle service's.
#
# @returns list(url, ok, publication): `ok` is FALSE when no lookup answered,
#   as .handle_registered_url() gives it
.repo_doi_url <- function(doi) {
  none <- list(url = NA_character_, ok = FALSE, publication = FALSE)
  if (length(doi) != 1 || is.na(doi) || !nzchar(doi)) return(none)
  r <- .repo_doi_records(doi)
  if (isTRUE(.repo_publication_type(r$resource_type)))
    return(list(url = NA_character_, ok = TRUE, publication = TRUE))
  if (!is.na(r$url)) return(list(url = r$url, ok = TRUE, publication = FALSE))
  reg <- tryCatch(.handle_registered_url(doi), error = \(e) none)
  list(url = reg$url %||% NA_character_, ok = isTRUE(reg$ok), publication = FALSE)
}
attr(.repo_doi_url, "mc_native") <- TRUE
