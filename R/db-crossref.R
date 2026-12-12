
.MULTI_DOI_MIN <- 3L
.CROSSREF_BATCH_MAX <- 40L
.OPENALEX_BATCH_MAX <- 50L
.DATACITE_BATCH_MAX <- 50L
.BATCH_URL_MAX <- 1800L

.CROSSREF_SELECTABLE <- c(
  "DOI", "ISBN", "ISSN", "URL", "abstract", "accepted", "alternative-id",
  "approved", "archive", "article-number", "assertion", "author", "chair",
  "clinical-trial-number", "container-title", "content-created",
  "content-domain", "contributor", "created", "degree", "deposited", "editor",
  "event", "funder", "group-title", "indexed", "is-referenced-by-count",
  "issn-type", "issue", "issued", "license", "link", "member",
  "original-title", "page", "posted", "prefix", "published",
  "published-online", "published-print", "publisher", "publisher-location",
  "reference", "references-count", "relation", "resource", "score",
  "short-container-title", "short-title", "standards-body", "subject",
  "subtitle", "title", "translator", "type", "update-policy", "update-to",
  "updated-by", "volume"
)

# Map Crossref `select` columns to valid API `select=` fields, or NULL if full
# records are needed. Crossref's `/works` route rejects `journal-issue` in
# `select=` (HTTP 400), and `.crossref_parse_item()` prefers
# `journal-issue$published-print` over `published` for `year`, so any request
# asking for `year` omits `select=` to guarantee identical results to `/works/<doi>`.
.crossref_api_select <- function(select) {
  if (is.null(select) || length(select) == 0L) return(NULL)
  fields <- c("DOI")
  for (f in select) {
    if (identical(f, "error")) next
    if (identical(f, "year")) return(NULL)
    if (f %in% .CROSSREF_SELECTABLE) {
      fields <- c(fields, f)
    } else {
      return(NULL)
    }
  }
  unique(fields)
}

# Partition character vector `items` into chunks whose combined encoded length
# keeps the resulting URL under `max_url_len` and count <= `max_items`.
.chunk_by_url_budget <- function(items, encode_fn, prefix_len, sep_len,
                                 max_items, max_url_len = .BATCH_URL_MAX) {
  if (length(items) == 0L) return(list())
  chunks <- list()
  cur <- character(0)
  cur_len <- prefix_len
  for (it in items) {
    tok_len <- nchar(encode_fn(it), type = "bytes")
    add_len <- tok_len + if (length(cur) > 0L) sep_len else 0L
    if (length(cur) > 0L && (length(cur) >= max_items || cur_len + add_len > max_url_len)) {
      chunks[[length(chunks) + 1L]] <- cur
      cur <- it
      cur_len <- prefix_len + tok_len
    } else {
      cur <- c(cur, it)
      cur_len <- cur_len + add_len
    }
  }
  if (length(cur) > 0L) chunks[[length(chunks) + 1L]] <- cur
  chunks
}

#' Doi.org Info from DataCite
#'
#' @param doi the DOI(s) to get info for
#'
#' @return bib_match data frame
#' @export
#' @examples
#' doi <- "10.5281/zenodo.2669586"
#' \donttest{
#' if (online("api.datacite.org")) {
#'   doi_info <- datacite_doi(doi)
#' }
#' }
datacite_doi <- function(doi) {
  if (length(doi) == 0) {
    return(data.frame(
      service = character(0),
      title = character(0),
      authors = I(list()),
      doi = character(0)
    ))
  }

  # a DOI that is given more than once is requested once
  if (is.character(doi) && anyDuplicated(doi)) {
    u <- unique(doi)
    res <- datacite_doi(u)
    return(res[match(doi, u), , drop = FALSE])
  }

  # build requests for non-NA DOIs, batching >= 3 unique DOIs via /dois?ids=...
  cleaned <- doi_clean(doi)
  is_valid <- !is.na(doi)
  valid_idx <- which(is_valid)

  bibdata <- vector("list", length(doi))
  for (i in seq_along(doi)) {
    if (!is_valid[i]) {
      bibdata[[i]] <- list(doi = doi[i])
    }
  }

  if (length(valid_idx) > 0L) {
    found_by_lower <- new.env(parent = emptyenv())
    todo_pos <- integer(0)
    for (j in seq_along(valid_idx)) {
      i <- valid_idx[j]
      key <- tolower(cleaned[i])
      hit <- .doi_cache_get("datacite", key)
      if (!is.null(hit)) {
        assign(key, hit, envir = found_by_lower)
      } else {
        todo_pos <- c(todo_pos, j)
      }
    }

    todo_dois <- cleaned[valid_idx[todo_pos]]
    batchable_mask <- !grepl(",", todo_dois, fixed = TRUE) & nzchar(todo_dois)
    batch_dois <- todo_dois[batchable_mask]
    all_conn_failed <- FALSE

    if (length(batch_dois) >= .MULTI_DOI_MIN) {
      enc_dc <- function(d) utils::URLencode(d, reserved = FALSE)
      chunks <- .chunk_by_url_budget(
        batch_dois,
        encode_fn = enc_dc,
        prefix_len = nchar("https://api.datacite.org/dois?ids=&page[size]=50"),
        sep_len = 1L,
        max_items = .DATACITE_BATCH_MAX
      )
      batch_urls <- vapply(chunks, function(ch) {
        sprintf("https://api.datacite.org/dois?ids=%s&page[size]=%d",
                paste(vapply(ch, enc_dc, character(1)), collapse = ","),
                length(ch))
      }, character(1))
      # DataCite identified rate limit is 1,000 req / 5 min (~3.3 req/s; R/utils.R)
      batch_resps <- .batch_query(batch_urls, msg = "Querying DataCite",
                                  throttle_capacity = 3, throttle_fill_time_s = 1,
                                  max_active = 3L)
      all_conn_failed <- length(batch_resps) > 0L && all(vapply(batch_resps, is.null, logical(1)))
      for (resp in batch_resps) {
        if (is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400) next
        body <- tryCatch({
          if (httr2::resp_content_type(resp) == "application/json") httr2::resp_body_json(resp) else NULL
        }, error = \(e) NULL)
        items <- .field(body, "data")
        if (!is.list(items)) next
        for (it in items) {
          att <- .field(it, "attributes")
          d_raw <- .field(att, "doi") %||% .field(it, "id")
          if (is.character(d_raw) && length(d_raw) == 1L && nzchar(d_raw)) {
            k <- tolower(doi_clean(d_raw))
            wrapped <- list(data = it)
            assign(k, wrapped, envir = found_by_lower)
            .doi_cache_put("datacite", k, wrapped)
          }
        }
      }
    }

    fallback_pos <- if (all_conn_failed) {
      todo_pos[!batchable_mask]
    } else {
      todo_pos[!vapply(todo_dois, function(d) exists(tolower(d), envir = found_by_lower, inherits = FALSE), logical(1))]
    }

    if (length(fallback_pos) > 0L) {
      fb_dois <- cleaned[valid_idx[fallback_pos]]
      fb_urls <- paste0("https://api.datacite.org/dois/", fb_dois)
      fb_resps <- .batch_query(fb_urls, msg = "Querying DataCite",
                               throttle_capacity = 3, throttle_fill_time_s = 1,
                               max_active = 3L)
      for (k_i in seq_along(fallback_pos)) {
        resp <- fb_resps[[k_i]]
        failed <- is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400
        bd <- if (failed) NULL else tryCatch({
          if (httr2::resp_content_type(resp) == "application/json") httr2::resp_body_json(resp) else NULL
        }, error = \(e) NULL)
        if (!is.null(bd)) {
          key <- tolower(fb_dois[k_i])
          assign(key, bd, envir = found_by_lower)
          .doi_cache_put("datacite", key, bd)
        }
      }
    }

    # A failed lookup is an empty row of its own (U12)
    for (j in seq_along(valid_idx)) {
      i <- valid_idx[j]
      key <- tolower(cleaned[i])
      bd <- if (exists(key, envir = found_by_lower, inherits = FALSE)) {
        get(key, envir = found_by_lower, inherits = FALSE)
      } else NULL
      bibdata[i] <- list(bd %||% list(doi = doi[i]))
    }
  }

  bib_table <- lapply(bibdata, \(bd) {
    att <- bd$data$attributes

    # authors
    authors <- lapply(att$creators, \(a) {
      if (is.null(a) || length(a) == 0) {
        data.frame(given = character(0), family = character(0))
      } else {
        data.frame(
          given = a$givenName %||% NA_character_,
          family = a$familyName %||% NA_character_
        )
      }
    }) |> dplyr::bind_rows()

    info <- list(
      service    = "datacite",
      service_id = bd$data$id %||% NA_character_,
      score      = NA_real_,
      doi        = att$doi %||% NA_character_,
      bib_type   = att$types$bibtex %||% NA_character_,
      title      = unlist(att$titles)[[1]] %||% NA_character_,
      authors    = NA,
      container  = unlist(att$container)[[1]] %||% NA_character_,
      publisher  = att[["publisher"]] %||% NA_character_,
      year       = att$publicationYear %||% NA_real_,
      date       = unlist(att$dates)[[1]] %||% NA_character_,
      url        = att[["url"]] %||% NA_character_,
      version    = att[["version"]] %||% NA_character_
    )

    info <- lapply(info, \(i) {
      if (length(i) == 1 & is.atomic(i)) return(i[[1]])
      unlist(i) |> paste(sep = ", ", collapse = "; ")
    })

    info$authors <- list(authors)
    info
  }) |> dplyr::bind_rows()

  bib_table
}

#' Convert crossref/doi types to bibtex types
#'
#' @param type a vector of crossref types
#'
#' @returns a vector of bibtext types
#' @keywords internal
#'
.bibtype_convert <- function(type) {
  if (is.null(type)) return(NULL)

  # required <- list(
  #   "article" = c("author", "title", "journal", "year"),
  #   "book" = c("title", "publisher", "year"),  # plus author OR editor
  #   "booklet" = c("title"),
  #   "conference" = c("author", "title", "booktitle", "year"),
  #   "inbook" = c("title", "publisher", "year"),  # plus author OR editor; and chapter OR pages
  #   "incollection" = c("author", "title", "booktitle", "publisher", "year"),
  #   "inproceedings" = c("author", "title", "booktitle", "year"),
  #   "manual" = c("title"),
  #   "mastersthesis" = c("author", "title", "school", "year"),
  #   "misc" = character(0),
  #   "phdthesis" = c("author", "title", "school", "year"),
  #   "proceedings" = c("title", "year"),
  #   "techreport" = c("author", "title", "institution", "year"),
  #   "unpublished" = c("author", "title", "note")
  # )

  dplyr::recode_values(type,
    "journal-article"        ~ "article",
    "book"                   ~ "book",
    "book-chapter"           ~ "incollection",
    "book-part"              ~ "inbook",
    "book-section"           ~ "inbook",
    "book-series"            ~ "book",
    "edited-book"            ~ "book",
    "reference-book"         ~ "book",
    "monograph"              ~ "book",
    "report"                 ~ "techreport",
    "proceedings-article"    ~ "inproceedings",
    "proceedings"            ~ "proceedings",
    "conference-paper"       ~ "inproceedings",
    "conference-proceeding"  ~ "proceedings",
    "posted-content"         ~ "misc",
    "dissertation"           ~ "phdthesis",
    "thesis"                 ~ "phdthesis",
    "dataset"                ~ "misc",
    "standard"               ~ "misc",
    "reference-entry"        ~ "incollection",
    "reference-work"         ~ "book",
    "report-series"          ~ "techreport",
    "other"                  ~ "misc",
    default = type)
}


# CrossRef Functions ----

#' CrossRef Info from DOI
#'
#' Valid selects for crossref API are:
#'
#' abstract, URL, resource, member, posted, score, created, degree, update-policy, short-title, license, ISSN, container-title, issued, update-to, issue, prefix, approved, indexed, article-number, clinical-trial-number, accepted, author, group-title, DOI, is-referenced-by-count, updated-by, event, chair, standards-body, original-title, funder, translator, published, archive, published-print, alternative-id, subject, subtitle, published-online, publisher-location, content-domain, reference, title, link, type, publisher, volume, references-count, ISBN, issn-type, assertion, deposited, page, content-created, short-container-title, relation, editor
#'
#' @param doi the DOI of the paper to get info for
#' @param select what fields to select from the crossref API
#'
#' @return data frame with DOIs and info
#' @export
#' @examples
#' doi <- "10.7717/peerj.4375"
#' \donttest{
#' if (online("api.crossref.org")) {
#'   cr_info <- crossref_doi(doi)
#' }
#' }
crossref_doi <- function(doi, select = c(
                           "DOI",
                           "type",
                           "title",
                           "author",
                           "container-title",
                           "volume",
                           "issue",
                           "page",
                           "URL",
                           "abstract",
                           "year",
                           "error"
                         )) {
  if (length(doi) == 0) {
    return(data.frame())
  } else if (all(is.na(doi))) {
    return(data.frame(DOI = doi))
  }

  if (.is_paper(doi) || .is_paper_list(doi)) {
    papers <- doi
    doi <- paper_table(papers, "info", "doi")$doi
  }

  # a DOI that is given more than once (the same reference in several papers)
  # is requested once
  if (is.character(doi) && anyDuplicated(doi)) {
    u <- unique(doi)
    res <- crossref_doi(u, select)
    res <- res[match(doi, u), , drop = FALSE]
    rownames(res) <- NULL
    return(res)
  }

  if (!online("api.crossref.org")) {
    message("Crossref is offline")
    return(data.frame(DOI = doi, error = "offline"))
  }

  ## vectorise with parallel requests ----
  cleaned <- doi_clean(doi)
  valid <- doi_valid_format(cleaned)

  # build requests only for valid DOIs
  valid_idx <- which(valid)
  invalid_idx <- which(!valid)

  if (length(valid_idx) > 0) {
    api_select <- .crossref_api_select(select)
    found_items <- new.env(parent = emptyenv())
    todo_pos <- integer(0)
    for (j in seq_along(valid_idx)) {
      i <- valid_idx[j]
      key <- tolower(cleaned[i])
      hit <- .doi_cache_get("crossref", key, required_fields = api_select)
      if (!is.null(hit)) {
        assign(key, hit, envir = found_items)
      } else {
        todo_pos <- c(todo_pos, j)
      }
    }

    todo_dois <- cleaned[valid_idx[todo_pos]]
    batchable_mask <- !grepl(",", todo_dois, fixed = TRUE) & nzchar(todo_dois)
    batch_dois <- todo_dois[batchable_mask]
    all_conn_failed <- FALSE

    if (length(batch_dois) >= .MULTI_DOI_MIN) {
      select_q <- if (!is.null(api_select)) {
        paste0("&select=", paste(api_select, collapse = ","))
      } else ""
      mailto <- email()
      prefix_len <- nchar(sprintf("https://api.crossref.org/works?filter=&rows=40&mailto=%s%s",
                                  mailto, select_q), type = "bytes")
      enc_cr <- function(d) paste0("doi:", utils::URLencode(d, reserved = TRUE))
      chunks <- .chunk_by_url_budget(
        batch_dois,
        encode_fn = enc_cr,
        prefix_len = prefix_len,
        sep_len = 1L,
        max_items = .CROSSREF_BATCH_MAX
      )
      batch_urls <- vapply(chunks, function(ch) {
        sprintf("https://api.crossref.org/works?filter=%s&rows=%d&mailto=%s%s",
                paste(vapply(ch, enc_cr, character(1)), collapse = ","),
                length(ch), mailto, select_q)
      }, character(1))
      # Crossref list/filter /works endpoint: polite pool allows 3 req/s and
      # at most 3 simultaneous requests (x-concurrency-limit: 3).
      batch_resps <- .batch_query(batch_urls, msg = "Querying CrossRef by DOI",
                                  throttle_capacity = 3, throttle_fill_time_s = 1,
                                  max_active = 3L)
      all_conn_failed <- length(batch_resps) > 0L && all(vapply(batch_resps, is.null, logical(1)))
      for (resp in batch_resps) {
        if (is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400) next
        body <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
        if (!is.list(body) || !identical(body[["status"]], "ok")) next
        items <- .field(.field(body, "message"), "items")
        if (!is.list(items)) next
        for (it in items) {
          d_raw <- .field(it, "DOI")
          if (is.character(d_raw) && length(d_raw) == 1L && nzchar(d_raw)) {
            k <- tolower(d_raw)
            assign(k, it, envir = found_items)
            .doi_cache_put("crossref", k, it, fields = api_select)
          }
        }
      }
    }

    fallback_pos <- if (all_conn_failed) {
      todo_pos[!batchable_mask]
    } else {
      todo_pos[!vapply(todo_dois, function(d) exists(tolower(d), envir = found_items, inherits = FALSE), logical(1))]
    }

    fb_errors <- new.env(parent = emptyenv())
    if (length(fallback_pos) > 0L) {
      fb_dois <- cleaned[valid_idx[fallback_pos]]
      urls <- sprintf(
        "https://api.crossref.org/works/%s?mailto=%s",
        utils::URLencode(fb_dois, reserved = TRUE),
        email()
      )
      # api.crossref.org single-record works/{doi} lookup: polite pool allows
      # up to 10 req/s sustained, capped at 3 simultaneous requests
      # (x-concurrency-limit: 3). Pace parallel fallback at 5 req/s, max 3 active.
      resps <- .batch_query(urls, msg = "Querying CrossRef by DOI",
                            throttle_capacity = 5, throttle_fill_time_s = 1,
                            max_active = 3L)
      for (k_i in seq_along(fallback_pos)) {
        key <- tolower(fb_dois[k_i])
        resp <- resps[[k_i]]
        err_msg <- tryCatch({
          if (is.null(resp) || inherits(resp, "error")) {
            "connection error"
          } else if (httr2::resp_status(resp) >= 400) {
            paste("HTTP", httr2::resp_status(resp))
          } else {
            item <- httr2::resp_body_json(resp)
            if (!identical(item[["status"]], "ok")) {
              item$body$`message-type` %||% "unknown"
            } else {
              assign(key, item$message, envir = found_items)
              .doi_cache_put("crossref", key, item$message, fields = NULL)
              NULL
            }
          }
        }, error = \(e) e$message)
        if (!is.null(err_msg)) assign(key, err_msg, envir = fb_errors)
      }
    }

    valid_results <- lapply(seq_along(valid_idx), \(j) {
      i <- valid_idx[j]
      key <- tolower(cleaned[i])
      if (exists(key, envir = found_items, inherits = FALSE)) {
        tryCatch(
          .crossref_parse_item(get(key, envir = found_items, inherits = FALSE), select),
          error = \(e) data.frame(DOI = doi[i], error = e$message)
        )
      } else if (exists(key, envir = fb_errors, inherits = FALSE)) {
        data.frame(DOI = doi[i], error = get(key, envir = fb_errors, inherits = FALSE))
      } else if (all_conn_failed) {
        data.frame(DOI = doi[i], error = "connection error")
      } else {
        data.frame(DOI = doi[i], error = "HTTP 404")
      }
    })
  } else {
    valid_results <- list()
  }

  invalid_results <- lapply(invalid_idx, \(i) {
    data.frame(DOI = doi[i], error = "malformed")
  })

  # combine in original order
  all_results <- vector("list", length(doi))
  for (j in seq_along(valid_idx)) all_results[[valid_idx[j]]] <- valid_results[[j]]
  for (j in seq_along(invalid_idx)) all_results[[invalid_idx[j]]] <- invalid_results[[j]]
  # handle all-NA DOIs
  na_idx <- which(is.na(doi))
  for (i in na_idx) all_results[[i]] <- data.frame(DOI = NA_character_)

  table <- do.call(dplyr::bind_rows, all_results)
  return(table)
}


#' Parse a CrossRef item into a data frame row
#' @param item a list from CrossRef API response
#' @param select fields to select
#' @returns a data frame
#' @keywords internal
.crossref_parse_item <- function(item, select = c("DOI", "type", "title", "author",
                                                    "container-title", "volume",
                                                    "issue", "page", "URL",
                                                    "abstract", "year", "error")) {
  if (length(item$title)) {
    item$title <- item$title[[1]]
  } else {
    item$title <- NULL
  }

  if (length(item$`container-title`)) {
    item$`container-title` <- item$`container-title`[[1]]
  } else {
    item$`container-title` <- NULL
  }

  if (length(item$`journal-issue`$`published-print`$`date-parts`) &
      length(item$`journal-issue`$`published-print`$`date-parts`[[1]])) {
    item$year <- item$`journal-issue`$`published-print`$`date-parts`[[1]][[1]]
  } else if (length(item$published$`date-parts`) &
    length(item$published$`date-parts`[[1]])) {
    item$year <- item$published$`date-parts`[[1]][[1]]
  }
  item$published <- NULL

  authors <- lapply(item$author, \(a) {
    cols <- c("given", "family", "ORCID")
    suba <- a[cols]
    names(suba) <- cols
    suba
  }) |> do.call(dplyr::bind_rows, args = _)
  item$author <- NULL

  to_select <- intersect(select, names(item))

  # A JSON null leaves a field of length zero, which stopped data.frame()
  # ("differing number of rows: 1, 0"), and a list-valued field gave deparsed
  # column names; empty fields are left out and lists become one text (U13)
  vals <- item[to_select]
  vals <- vals[lengths(vals) > 0]
  vals <- lapply(vals, \(v) if (is.list(v) || length(v) > 1)
    paste(unlist(v), collapse = "; ") else v)
  ret <- if (length(vals)) data.frame(vals, check.names = FALSE) else
    data.frame(DOI = NA_character_)
  if ("author" %in% select & nrow(authors)) ret$author <- list(authors)

  return(ret)
}


#' Look up Reference in CrossRef
#'
#' @details
#' The argument `ref` can take many formats.  Crossref queries only look for authors, title, and container-title (e.g., journal or book), but extra information doesn't seem to hurt.
#'
#' - a text reference or fragment
#' - a bibentry object (authors, title and container will be extracted)
#' - a vector of text or bibentry objects
#' - a paper object (the bib table will be extracted)
#'
#' Valid selects for this route are: abstract, URL, resource, member, posted, score, created, degree, update-policy, short-title, license, ISSN, container-title, issued, update-to, issue, prefix, approved, indexed, article-number, clinical-trial-number, accepted, author, group-title, DOI, is-referenced-by-count, updated-by, event, chair, standards-body, original-title, funder, translator, published, archive, published-print, alternative-id, subject, subtitle, published-online, publisher-location, content-domain, reference, title, link, type, publisher, volume, references-count, ISBN, issn-type, assertion, deposited, page, content-created, short-container-title, relation, editor
#'
#' @param ref the full text reference of the paper to get info for, see Details
#' @param min_score minimal score that is taken to be a reliable match (default 50)
#' @param rows the maximum number of rows to return per reference (default 1)
#' @param select what fields to select from the crossref API
#'
#' @return doi
#' @export
#' @examples
#' ref <- paste(
#'   "Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024).",
#'   "The benefits of preregistration and Registered Reports.",
#'   "Evidence-Based Toxicology, 2(1)."
#' )
#' \donttest{
#' if (online("api.crossref.org")) {
#'   cr <- crossref_query(ref)
#' }
#' }
crossref_query <- function(ref, min_score = 50, rows = 1,
                           select = c(
                             "DOI",
                             "score",
                             "type",
                             "title",
                             "author",
                             "editor",
                             "publisher",
                             "container-title",
                             "year",
                             "volume",
                             "issue",
                             "page",
                             "URL"
                           )) {
  if (.is_paper(ref)) {
    # pull the whole reference list
    paper <- ref
    ref <- paper$bib
  }

  if (length(ref) == 0) {
    return(data.frame())
  }

  if (inherits(ref, "bibentry") || is.data.frame(ref)) {
    # to take advantage of query.title, query.author, query.container-title
    x <- data.frame(
      title = ref$title,
      author =(ref$authors %||% ref$author), # |> paste(collapse = ", "),
      container = ref$container %||% ref$journal %||% ref$booktitle
    )
    # a missing title, author or container is left out of the search:
    # URLencode(NA) is "NA", which was sent to Crossref as a search word
    x[is.na(x)] <- ""
    # split into a list of 1-row tables (revisit)
    ref <- lapply(seq_along(x$title), \(i) x[i, , drop = FALSE])
  }

  if (!online("api.crossref.org")) {
    message("Crossref is offline")
    # one row per reference; a reference table is by now a list of one-row
    # tables, which data.frame() spread over the columns of a single row
    out <- data.frame(DOI = rep(NA_character_, length(ref)), error = "offline")
    if (is.character(ref)) out <- cbind(data.frame(ref = ref), out)
    return(out)
  }

  # build requests in parallel
  urls <- lapply(ref, \(r) {
    if (inherits(r, "bibentry") || is.data.frame(r)) {
      title <- utils::URLencode(r$title, reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)
      author <- utils::URLencode(r$author, reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)
      container <- (r$container %||% r$journal %||% r$booktitle) |>
        utils::URLencode(reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)

      url <- sprintf(
        "https://api.crossref.org/works?mailto=%s&rows=%d&sort=score",
        email(), rows
      )
      if (nzchar(title))  url <- sprintf("%s&query.title=%s", url, title)
      if (nzchar(author))  url <- sprintf("%s&query.author=%s", url, author)
      if (nzchar(container))  url <- sprintf("%s&query.container-title=%s", url, container)

      url
    } else {
      query <- utils::URLencode(r, reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)

      sprintf(
        "https://api.crossref.org/works?mailto=%s&rows=%d&sort=score&query.bibliographic=%s",
        email(), rows, query
      )
    }
  })

  # api.crossref.org list/search (query.*) endpoint: polite pool allows only
  # 3 req/s here, vs 10 req/s for single-record works/{doi} lookups
  # (https://www.crossref.org/blog/announcing-changes-to-rest-api-rate-limits/,
  # effective 2025-12-01; verified with mailto identified above)
  # an address that occurs more than once (the same reference in several
  # papers) is requested once
  urls <- unlist(urls)
  unique_urls <- unique(urls)
  resps <- .batch_query(unique_urls, msg = "Querying CrossRef",
                        throttle_capacity = 3, throttle_fill_time_s = 1,
                        max_active = 3L)
  resps <- resps[match(urls, unique_urls)]

  table <- lapply(seq_along(ref), \(i) {
    r <- if (is.character(ref[[i]])) {
      data.frame(ref = ref[[i]])
    } else {
      nonblank <- !ref[[i]] %in% c("", NA_character_)
      ref[[i]][, nonblank] |>
        paste(collapse = "; \\n") |>
        data.frame(ref = _)
    }
    tryCatch({
      resp <- resps[[i]]
      if (is.null(resp) ||
          inherits(resp, "error") ||
          httr2::resp_status(resp) >= 400) {
        r$DOI <- NA_character_
        r$error  <- "request failed"
        return(r)
      }
      j <- httr2::resp_body_json(resp)
      if (j$status != "ok") {
        r$DOI <- NA_character_
        r$error = j$body$message %||% "unknown"
        return(r)
      }
      x <- .crossref_query_parse(j$message$items, min_score, select)
      x$ref <- r$ref
      x
    }, error = \(e) {
      r$DOI <- NA_character_
      r$error = e$message
      r
    })
  }) |> do.call(dplyr::bind_rows, args = _)

  return(table)
}

#' Parse crossref query items into a table
#' @param items list of items from CrossRef query response
#' @param min_score minimum score threshold
#' @param select fields to select
#' @returns a data frame
#' @keywords internal
.crossref_query_parse <- function(items, min_score, select) {
  scores <- sapply(items, `[[`, "score")
  if (length(items) == 0 || all(scores < min_score)) {
    return(data.frame(DOI = NA_character_))
  }
  items <- items[scores >= min_score]

  parsed_items <- lapply(items, \(item) {
    .crossref_parse_item(item, select)
  })

  table <- do.call(dplyr::bind_rows, parsed_items)
  cols <- intersect(select, names(table))
  table[, cols, drop = FALSE]
}


#' Match table from bib table
#'
#' @param paper a paper or paperlist object
#' @param min_score minimal score that is taken to be a reliable match
#'
#' @returns the paper or paperlist with bib_match table added
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.crossref.org")) {
#'   paper <- demopaper()
#'   paper$bib_match <- NULL # remove existing
#'   paper2 <- add_bib_match(paper)
#'   paper2$bib_match
#' }
#' }
add_bib_match <- function(paper, min_score = 50) {
  page <- paper_id <- bib_id <- NULL
  bib <- paper_table(paper, "bib")

  if (nrow(bib) == 0) {
    return(paper)
  }

  # look up by doi
  has_doi <- doi_valid_format(bib$doi) %in% TRUE

  # look up papers with DOI
  cr_data_doi <- data.frame()
  if (sum(has_doi) > 0) {
    cr_data_doi <- crossref_doi(bib$doi[has_doi])
    cr_data_doi$paper_id <- bib$paper_id[has_doi]
    cr_data_doi$bib_id <- bib$bib_id[has_doi]
  }
  # look up papers without
  cr_data_no <- data.frame()
  if (sum(!has_doi) > 0) {
    cr_data_no <- crossref_query(bib[!has_doi, ], min_score = min_score)
    cr_data_no$ref <- NULL
    cr_data_no$paper_id <- bib$paper_id[!has_doi]
    cr_data_no$bib_id <- bib$bib_id[!has_doi]
  }

  cr_data <- dplyr::bind_rows(cr_data_doi, cr_data_no)

  # Warn about lookups that did not complete for network reasons (offline,
  # dropped connection, timeout, or a 5xx server error), as opposed to a DOI
  # CrossRef genuinely could not find ("Not Found"). A network failure means the
  # bib_match table is incomplete, so downstream checks that treat a missing
  # match as a problem (e.g. flagging an unresolvable DOI) could misfire. We do
  # not store this in bib_match; we surface it here, at lookup time.
  if (!is.null(cr_data$error)) {
    net_err <- grepl("offline|connection|timeout|failed|http 5",
                     tolower(cr_data$error))
    n_net <- sum(net_err, na.rm = TRUE)
    if (n_net > 0) {
      msg <- sprintf(
        "%d of %d reference lookups did not complete (network error); the bib_match table may be incomplete. Re-run add_bib_match() with a stable connection for full data.",
        n_net, nrow(cr_data))
      message(msg)
      logger("add_bib_match", list(network_errors = n_net,
                                   total = nrow(cr_data), msg = msg))
    }
  }

  if ("page" %in% names(cr_data)) {
    cr_data <- tidyr::separate(
      cr_data, page,
      c("first_page", "last_page"),
      sep = "-", extra = "merge", fill = "right"
    )
  }

  # convert CrossRef author list to list of given/family data.frames
  if (is.null(cr_data$author)) {
    authors <- replicate(nrow(cr_data),
      data.frame(given = character(0), family = character(0)),
      simplify = FALSE
    )
  } else {
    authors <- lapply(cr_data$author, \(a) {
      if (is.null(a) || nrow(a) == 0) {
        data.frame(given = character(0), family = character(0))
      } else {
        data.frame(
          given = a$given %||% NA_character_,
          family = a$family %||% NA_character_
        )
      }
    })
  }

  bib_match <- data.frame(
    paper_id         = cr_data$paper_id,
    bib_id           = cr_data$bib_id,
    service          = "crossref",
    service_id       = NA_character_,
    score            = cr_data$score %||% NA_real_,
    bib_type         = .bibtype_convert(cr_data$type) %||% NA_character_,
    doi              = cr_data$DOI %||% NA_character_,
    title            = cr_data$title %||% NA_character_,
    authors          = NA,
    editors          = NA,
    publisher        = cr_data$publisher %||% NA_character_,
    year             = cr_data$year %||% NA_integer_,
    date             = NA_character_,
    container        = cr_data$`container-title` %||% NA_character_,
    volume           = cr_data$volume %||% NA_character_,
    issue            = cr_data$issue %||% NA_character_,
    first_page       = cr_data$first_page %||% NA_character_,
    last_page        = cr_data$last_page %||% NA_character_,
    edition          = NA_character_,
    version          = NA_character_,
    url              = cr_data$URL %||% NA_character_
  )
  bib_match$authors <- authors
  bib_match$editors <- replicate(nrow(bib_match),
    data.frame(given = character(0), family = character(0)),
    simplify = FALSE
  )

  # remove unfound
  bib_match_table <- bib_match[!is.na(bib_match$title), ] |>
    dplyr::arrange(paper_id, bib_id)

  # add bib_match table to paper object(s)
  if (.is_paper(paper)) {
    bib_match_table$paper_id <- NULL
    paper$bib_match <- bib_match_table
  } else if (.is_paper_list(paper)) {
    paper <- lapply(paper, \(p) {
      bib_match_i <- bib_match_table[bib_match_table$paper_id == p$paper_id, ]
      bib_match_i$paper_id <- NULL
      p$bib_match <- bib_match_i
      p
    }) |> paperlist()
  }

  paper
}


# OpenAlex functions ----

#' OpenAlex info from DOI
#'
#' See details for a list of root-level fields that can be selected.
#'
#' See <https://docs.openalex.org/api-entities/works/work-object> for explanations of the information you can retrieve about works.
#'
#' Root-level fields for the select argument:
#'
#' * id
#' * doi
#' * title
#' * display_name
#' * publication_year
#' * publication_date
#' * ids
#' * language
#' * primary_location
#' * type
#' * type_crossref
#' * indexed_in
#' * open_access
#' * authorships
#' * institution_assertions
#' * countries_distinct_count
#' * institutions_distinct_count
#' * corresponding_author_ids
#' * corresponding_institution_ids
#' * apc_list
#' * apc_paid
#' * fwci
#' * has_fulltext
#' * fulltext_origin
#' * cited_by_count
#' * citation_normalized_percentile
#' * cited_by_percentile_year
#' * biblio
#' * is_retracted
#' * is_paratext
#' * primary_topic
#' * topics
#' * keywords
#' * concepts
#' * mesh
#' * locations_count
#' * locations
#' * best_oa_location
#' * sustainable_development_goals
#' * grants
#' * datasets
#' * versions
#' * referenced_works_count
#' * referenced_works
#' * related_works
#' * abstract_inverted_index
#' * abstract_inverted_index_v3
#' * cited_by_api_url
#' * counts_by_year
#' * updated_date
#' * created_date
#'
#' @param doi the DOI of the paper to get info for
#' @param select a vector of fields to return, NULL returns all
#'
#' @return list with DOIs and info
#' @export
#'
#' @examples
#' doi <- "10.7717/peerj.4375"
#' \donttest{
#' if (online("api.openalex.org")) {
#'   oa_info <- openalex_doi(doi)
#'   oa_info <- openalex_doi(doi, "title")
#' }
#' }
openalex_doi <- function(doi, select = NULL) {
  # handle papers, paperlists, and vectors of multiple dois
  if (length(doi) == 0) {
    return(list())
  } else if (all(is.na(doi))) {
    return(list(DOI = doi))
  }

  if (.is_paper(doi) || .is_paper_list(doi)) {
    papers <- doi
    doi <- paper_table(papers, "info", "doi")$doi
  }

  # a DOI that is given more than once is requested once
  if (is.character(doi) && anyDuplicated(doi)) {
    u <- unique(doi)
    res <- openalex_doi(u, select)
    # the offline answer is one list for all DOIs, not one entry per DOI
    if (!is.null(names(res))) return(list(DOI = doi, error = res$error))
    return(res[match(doi, u)])
  }

  if (!online("api.openalex.org")) {
    message("OpenAlex is offline")
    return(list(DOI = doi, error = "offline"))
  }

  cleaned <- doi_clean(doi)
  valid <- !is.na(doi) & doi_valid_format(cleaned)

  # build requests only for valid DOIs
  valid_idx <- which(valid)
  invalid_idx <- which(!valid)

  oa <- vector("list", length(doi))
  for (i in seq_along(doi)) {
    if (is.na(doi[i])) {
      oa[[i]] <- list(DOI = doi[i])
    } else if (!valid[i]) {
      oa[[i]] <- list(DOI = doi[i], error = "malformed")
    }
  }

  if (length(valid_idx) > 0L) {
    found_oa <- new.env(parent = emptyenv())
    limit_oa <- new.env(parent = emptyenv())
    todo_pos <- integer(0)
    for (j in seq_along(valid_idx)) {
      i <- valid_idx[j]
      key <- tolower(cleaned[i])
      hit <- .doi_cache_get("openalex", key)
      if (!is.null(hit)) {
        assign(key, hit, envir = found_oa)
      } else {
        todo_pos <- c(todo_pos, j)
      }
    }

    todo_dois <- cleaned[valid_idx[todo_pos]]
    batchable_mask <- !grepl("[|,]", todo_dois) & nzchar(todo_dois)
    batch_dois <- todo_dois[batchable_mask]
    all_conn_failed <- FALSE

    if (length(batch_dois) >= .MULTI_DOI_MIN) {
      mailto <- email()
      enc_oa <- function(d) paste0("https://doi.org/", utils::URLencode(d, reserved = FALSE))
      prefix_len <- nchar(sprintf("https://api.openalex.org/works?filter=doi:&per-page=50&mailto=%s",
                                  mailto), type = "bytes")
      chunks <- .chunk_by_url_budget(
        batch_dois,
        encode_fn = enc_oa,
        prefix_len = prefix_len,
        sep_len = 1L,
        max_items = .OPENALEX_BATCH_MAX
      )
      batch_urls <- vapply(chunks, function(ch) {
        sprintf("https://api.openalex.org/works?filter=doi:%s&per-page=%d&mailto=%s",
                paste(vapply(ch, enc_oa, character(1)), collapse = "|"),
                length(ch), mailto)
      }, character(1))
      # Batched /works?filter=doi:... costs 1 credit ($0.0001) per up to 50 DOIs
      # vs 0 credits for single-DOI lookups. Do not retry 429 on this list
      # endpoint (a keyless user's daily budget may be spent, with Retry-After
      # pointing to midnight UTC): fall through immediately to free single-DOI
      # lookups instead of waiting or setting limit_oa prematurely.
      oa_batch_req <- function(req) {
        .openalex_headers(req) |>
          httr2::req_retry(
            max_tries = 5,
            retry_on_failure = TRUE,
            is_transient = \(resp) httr2::resp_status(resp) %in% c(500, 502, 503, 504)
          )
      }
      batch_resps <- .batch_query(batch_urls, msg = "Querying OpenAlex by DOI",
                                  req_func = oa_batch_req,
                                  throttle_capacity = 10, throttle_fill_time_s = 1)
      all_conn_failed <- length(batch_resps) > 0L && all(vapply(batch_resps, is.null, logical(1)))
      for (c_i in seq_along(batch_resps)) {
        resp <- batch_resps[[c_i]]
        failed <- is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400
        if (failed) next
        body <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
        results_list <- .field(body, "results")
        if (!is.list(results_list)) next
        for (it in results_list) {
          d_raw <- .field(it, "doi")
          if (is.character(d_raw) && length(d_raw) == 1L && nzchar(d_raw)) {
            k <- tolower(doi_clean(d_raw))
            parsed <- tryCatch(.openalex_add_abstract(it), error = \(e) it)
            assign(k, parsed, envir = found_oa)
            .doi_cache_put("openalex", k, parsed)
          }
        }
      }
    }

    fallback_pos <- if (all_conn_failed) {
      todo_pos[!batchable_mask]
    } else {
      todo_pos[!vapply(todo_dois, function(d) {
        k <- tolower(d)
        exists(k, envir = found_oa, inherits = FALSE) || exists(k, envir = limit_oa, inherits = FALSE)
      }, logical(1))]
    }

    if (length(fallback_pos) > 0L) {
      fb_dois <- cleaned[valid_idx[fallback_pos]]
      urls <- sprintf(
        "https://api.openalex.org/works/https://doi.org/%s?mailto=%s",
        utils::URLencode(fb_dois, reserved = TRUE),
        email()
      )
      resps <- .batch_query(urls, msg = "Querying OpenAlex by DOI",
                            req_func = .openalex_headers,
                            throttle_capacity = 10, throttle_fill_time_s = 1)
      for (k_i in seq_along(fallback_pos)) {
        resp <- resps[[k_i]]
        key <- tolower(fb_dois[k_i])
        failed <- is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400
        if (failed) {
          lim <- .openalex_limit(resp)
          if (!is.null(lim)) assign(key, lim, envir = limit_oa)
          next
        }
        parsed <- tryCatch(.openalex_add_abstract(httr2::resp_body_json(resp)), error = \(e) NULL)
        if (!is.null(parsed)) {
          assign(key, parsed, envir = found_oa)
          .doi_cache_put("openalex", key, parsed)
        }
      }
    }

    # each DOI its own entry (U12)
    for (j in seq_along(valid_idx)) {
      i <- valid_idx[j]
      key <- tolower(cleaned[i])
      if (exists(key, envir = found_oa, inherits = FALSE)) {
        oa[[i]] <- get(key, envir = found_oa, inherits = FALSE)
      } else if (exists(key, envir = limit_oa, inherits = FALSE)) {
        oa[[i]] <- list(DOI = doi[i], error = get(key, envir = limit_oa, inherits = FALSE))
      } else {
        oa[[i]] <- list(DOI = doi[i], error = "not found")
      }
    }
  }
  return(oa)
}

#' Set or get an OpenAlex API key
#'
#' OpenAlex works without a key, with a budget of US$0.10 per day: about
#' 1,000 searches, while looking up a work by its DOI or OpenAlex ID is free.
#' A free key raises the budget to US$1 per day. Make one by signing up at
#' `https://openalex.org/signup` and copying the key from
#' `https://openalex.org/settings/api-key`.
#'
#' Store it as the `OPENALEX_API_KEY` environment variable so it is read every
#' time R starts. A key OpenAlex refuses makes it refuse every request, so a
#' refused key is left out (see [api_key_status()]).
#'
#' @param key the key to set, or NULL to get the current key
#'
#' @returns the current key (character; `""` when none is set)
#' @export
#'
#' @examples
#' openalex_key() # returns "" unless a key is set
openalex_key <- function(key = NULL) {
  opt <- "metacheck.openalex.key"
  if (is.null(key)) {
    return(getOption(opt) %||% Sys.getenv("OPENALEX_API_KEY"))
  }
  if (!is.character(key) || length(key) != 1 || is.na(key)) {
    stop("Set openalex_key with a single string containing your OpenAlex key",
         call. = FALSE)
  }
  options(metacheck.openalex.key = key)
  invisible(key)
}

# Adds the OpenAlex key (see openalex_key()) to a request, when one is set
# and OpenAlex has not refused it.
.openalex_headers <- function(req) {
  key <- tryCatch(.key_use("openalex", check = .openalex_key_check),
                  error = \(e) "")
  if (nzchar(key %||% "")) {
    req <- req |> httr2::req_headers(Authorization = sprintf("Bearer %s", key))
  }
  req
}

# A key OpenAlex refuses answers 401 even for a single work (checked
# 2026-10-28); a lookup by ID costs nothing from the budget.
.openalex_key_check <- function(key) {
  .key_check_request("https://api.openalex.org/works/W2741809807?select=id",
                     list(Authorization = sprintf("Bearer %s", key)))
}

# The message for a response refused because OpenAlex's budget or speed limit
# was reached (recorded, see .key_limit_reached()), or NULL for any other
# response. The daily budget starts again at midnight UTC.
.openalex_limit <- function(resp) {
  if (is.null(resp) || inherits(resp, "error") ||
      httr2::resp_status(resp) != 429L) return(NULL)
  wait <- suppressWarnings(as.numeric(httr2::resp_header(resp, "retry-after")))
  until <- if (length(wait) == 1 && !is.na(wait)) {
    Sys.time() + wait
  } else {
    as.POSIXct(paste(as.Date(Sys.time(), tz = "UTC") + 1, "00:00:00"), tz = "UTC")
  }
  .key_limit_reached("openalex", until)
}

#' Add abstract from inverted index
#' @param info OpenAlex response list
#' @returns the info list with abstract field added
#' @keywords internal
.openalex_add_abstract <- function(info) {
  # an empty index ({}) has no words to put in order: rep() stopped (U14)
  if (length(info$abstract_inverted_index) > 0) {
    aii <- info$abstract_inverted_index
    words <- rep(names(aii), sapply(aii, length))
    order <- unname(unlist(aii))
    info$abstract <- paste(words[order(order)], collapse = " ")
  }
  info
}


#' Look up a reference in OpenAlex
#'
#' @param title The title of the work
#' @param source The source (journal or book)
#' @param authors The authors
#' @param strict Whether to return NULL or the best match if there isn't a single match
#'
#' @returns A data frame with citation info
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.openalex.org")) {
#'   openalex_query("Sample Size Justification", "Collabra Psychology")
#' }
#' }
openalex_query <- function(title, source = NA, authors = NA, strict = TRUE) {
  relevance_score <- title_match <- source_match <- NULL

  if (is.null(email())) {
    stop("You need to set an email with email('your@address.org') to use OpenAlex")
  }

  fields <- c(
    "id",
    "doi",
    "relevance_score",
    "display_name",
    "publication_year",
    "primary_location",
    "authorships",
    "type",
    "biblio"
  ) |>
    paste0(collapse = ",")

  url <- paste0(
    "https://api.openalex.org/works?filter=title.search:",
    utils::URLencode(gsub(",", "", title)),
    "&mailto=", email(),
    "&select=", fields
  )

  j <- tryCatch({
    resp <- .mc_request(url) |>
      httr2::req_headers(Accept = "application/json") |>
      .openalex_headers() |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform()
    limit <- .openalex_limit(resp)
    if (!is.null(limit)) {
      message(limit)
      return(NULL)
    }
    httr2::resp_body_json(resp)
  },
    error = \(e) {
      if (grepl("Couldn't resolve host name|Could not resolve host",
                e$message)) {
        return("offline")
      }
      "error"
    }
  )

  if (is.character(j)) {
    if (j == "offline") {
      message("OpenAlex is offline")
      return(NULL)
    } else if (j == "error") {
      message("Error querying OpenAlex")
      return(NULL)
    }
  }

  if (is.null(j$results) || length(j$results) == 0) {
    if (grepl(":", title)) {
      # try partial title match
      maintitle <- strsplit(title, ":", TRUE)[[1]][[1]]
      bib <- openalex_query(maintitle, source, authors, strict)
      return(bib)
    } else {
      message("No results from OpenAlex")
      return(NULL)
    }
  }

  info <- lapply(j$results, \(res) {
    res$source <- res$primary_location$source$display_name
    res$primary_location <- NULL
    res$authors <- res$authorships |>
      sapply(\(a) a$raw_author_name) |>
      paste(collapse = "; ")
    res$authorships <- NULL
    res <- unlist(res)
  }) |>
    do.call(dplyr::bind_rows, args = _) |>
    # unlist() made every field text, so the scores were sorted as text
    # ("9.5" before "10.2") (U13)
    dplyr::arrange(dplyr::desc(suppressWarnings(as.numeric(relevance_score))))

  required_cols <- c("display_name", "source")
  for (rq in required_cols) {
    if (!rq %in% names(info)) info[[rq]] <- ""
  }

  info$title_match <- tolower(info$display_name) == tolower(title)
  info$source_match <- tolower(info$source) == tolower(source)
  # TODO: fuzzy match authors

  matches <- dplyr::filter(info, title_match, source_match)

  if (nrow(matches) == 1) {
    message("1 title/source match")
    return(matches)
  } else if (nrow(matches) > 1) {
    message("multiple title/source matches")
    if (strict) {
      return(NULL)
    }
    return(matches[1, ])
  }

  matches <- dplyr::filter(info, title_match)
  if (nrow(matches) == 1) {
    message("matches title, not source")
    if (strict) {
      return(NULL)
    }
    return(matches[1, ])
  } else if (nrow(matches) > 1) {
    message("multiple title matches, no source match")
    if (strict) {
      return(NULL)
    }
    return(matches[1, ])
  }

  message("no title/journal exact matches")
  if (strict) {
    return(NULL)
  }
  return(info[1, ])
}

