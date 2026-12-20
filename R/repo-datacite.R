# Optional deposit discovery through DataCite (#786). Only a repository
# repo_check knows how to read or list can become a row of its results.
.route_deposit_urls <- function(urls) {
  urls <- unique(urls[!is.na(urls) & nzchar(urls)])
  out <- data.frame(address = urls, href = urls, repo_type = rep(NA_character_, length(urls)))
  if (!length(urls)) return(out)
  q <- .own_reference_paper("route", urls)
  q$url <- data.frame(url_id = seq_along(urls), href = urls, link_text = urls, text_id = seq_along(urls))
  finders <- .repo_link_finders()
  for (k in names(finders)) {
    x <- finders[[k]](q)
    if (!nrow(x)) next
    i <- match(seq_along(urls), x$text_id)
    use <- is.na(out$repo_type) & !is.na(i) & !is.na(x$href[i])
    out$href[use] <- x$href[i[use]]
    out$repo_type[use] <- k
  }
  # Match each address separately. registry_links() groups deposits on one
  # host, which would lose the second paper when checking a paper list.
  missing <- which(is.na(out$repo_type))
  reg <- .registry_match_hosts(urls[missing])
  out$repo_type[missing[!is.na(reg)]] <- "registry"
  out[!is.na(out$repo_type), , drop = FALSE]
}

# A direct call warns. The module also records the affected papers and the
# DOI in lookup_errors, including when there were no deposits to check.
.datacite_problem <- function(paper_id, doi, why) {
  warning(warningCondition(paste("DataCite lookup failed for", doi, "-", why),
                           class = "datacite_lookup_warning", paper_id = paper_id, doi = doi))
}

# The DOI in a marked link may be absent from the text. Leave reference-list
# entries to the separate ownership check of cited deposits.
.unknown_doi_mentions <- function(paper, known_urls) {
  tx <- .text_search_prepare(paper)$text
  refs <- tx$section_type %in% "references"
  urls <- .paper_links(paper)
  if (any(refs)) {
    urls <- dplyr::anti_join(urls, tx[refs, ], by = c("paper_id", "text_id"))
  }
  body <- tx[!refs, ]
  rx <- "\\b10\\.\\d{4,9}/[^[:space:]<>\"',;?]+"
  strings <- c(urls$href, body$text)
  hits <- regmatches(strings, gregexpr(rx, strings, perl = TRUE))
  links <- data.frame(paper_id = rep(c(urls$paper_id, body$paper_id), lengths(hits)),
                      text_id = rep(c(urls$text_id, body$text_id), lengths(hits)),
                      doi = tolower(doi_clean(unlist(hits))))
  links <- links[doi_valid_format(links$doi) & !duplicated(links[c("paper_id", "doi")]), , drop = FALSE]
  if (!nrow(links)) return(links)
  info <- paper_table(paper, "info", "doi")
  own <- tolower(doi_clean(info$doi))[match(links$paper_id, info$paper_id)]
  # Use the same keys as ownership, so osf.io/5tbm9 also covers
  # doi.org/10.17605/osf.io/5tbm9. The module supplies per-paper links.
  key <- .own_key(links$doi)
  known <- if (is.data.frame(known_urls)) {
    paste(links$paper_id, key) %in% paste(known_urls$paper_id, .own_key(known_urls$repo_url))
  } else key %in% .own_key(known_urls)
  links[!known & (is.na(own) | links$doi != own), , drop = FALSE]
}

#' Find deposits linked by a DOI with an unrecognised prefix
#'
#' Checks DOIs in the text and its hyperlinks, excluding the paper's own DOI,
#' known deposits and DOIs registered elsewhere (e.g. Crossref). When the
#' registration agency is unknown, DataCite is still tried. Publications and
#' addresses outside the supported repositories and re3data are left out.
#' A failed DataCite lookup warns and other results are kept.
#'
#' @param paper a paper object or paperlist object
#' @param known_urls character vector of URLs or DOIs already found, or a
#'   data frame with `paper_id` and `repo_url` for a paper list
#' @returns A data frame with `paper_id`, `href` (the resolved address),
#'   `repo_type`, `doi` and `text_id`.
#' @export
unknown_doi_links <- function(paper, known_urls = character(0)) {
  none <- data.frame(paper_id = character(), href = character(), repo_type = character(),
                     doi = character(), text_id = integer())
  links <- .unknown_doi_mentions(paper, known_urls)
  if (!nrow(links)) return(none)
  # doi.org answers up to 20 DOIs in one request.
  ra <- doi_ra(unique(links$doi))
  todo <- ra$doi[!ra$exists %in% FALSE & (is.na(ra$ra) | ra$ra %in% "DataCite")]
  if (!length(todo)) return(none)
  rec <- .repo_doi_records(todo)
  for (d in rec$doi[is.na(rec$in_datacite)]) {
    .datacite_problem(links$paper_id[links$doi == d], d, "no usable response")
  }
  rec <- rec[rec$in_datacite %in% TRUE & !.repo_publication_type(rec$resource_type) %in% TRUE, ]
  if (!nrow(rec)) return(none)
  routed <- .route_deposit_urls(rec$url)
  k <- match(rec$url[match(links$doi, rec$doi)], routed$address)
  take <- which(!is.na(k))
  if (!length(take)) return(none)
  out <- data.frame(paper_id = links$paper_id[take], href = routed$href[k[take]],
                    repo_type = routed$repo_type[k[take]], doi = links$doi[take],
                    text_id = links$text_id[take])
  out[!duplicated(out[c("paper_id", "href")]), , drop = FALSE]
}

# The API searches identifiers across a record. Check direction and DOI on
# the *same* relation. A deposit that cites the paper (Cites, References)
# is not evidence that the paper uses the deposit.
.datacite_candidate <- function(item, doi) {
  a <- item$attributes
  type <- .json_chr(a$types$resourceTypeGeneral)
  id <- tolower(.json_chr(item$id))
  if (!type %in% c("Dataset", "Software") || !doi_valid_format(id) || id == doi) return(NULL)
  rel <- a$relatedIdentifiers
  if (!length(rel)) return(NULL)
  field <- function(name) vapply(rel, function(r) .json_chr(r[[name]]), character(1))
  target <- tolower(doi_clean(field("relatedIdentifier")))
  kind <- field("relationType")
  is_doi <- field("relatedIdentifierType") %in% "DOI"
  accepted <- c("IsCitedBy", "IsReferencedBy", "IsSupplementTo")
  # Some repositories mark whole bibliographies as supplements (e.g.
  # 10.24435/materialscloud:3k-4e). A supplement to several journal articles
  # alone does not identify this paper's deposit.
  articles <- is_doi & kind %in% "IsSupplementTo" & field("resourceTypeGeneral") %in% "JournalArticle"
  if (length(unique(target[articles])) > 1L) accepted <- setdiff(accepted, "IsSupplementTo")
  hits <- kind[is_doi & target %in% doi & kind %in% accepted]
  if (!length(hits)) return(NULL)
  title <- if (length(a$titles)) .json_chr(a$titles[[1]]$title) else NA_character_
  data.frame(doi = doi, deposit_doi = id, landing = .json_chr(a$url),
             title = title, resource_type = type, relation = hits[1])
}

# Ask once per distinct paper DOI, batching each round of pages. Rebuild the
# next request on the same host. Numbered pages cover the first 10,000 hits.
.datacite_pages <- function(info) {
  pending <- unique(info$doi)
  rows <- list()
  page <- 0L
  while (length(pending)) {
    page <- page + 1L
    query <- utils::URLencode(sprintf('relatedIdentifiers.relatedIdentifier:"%s"', pending), reserved = TRUE)
    urls <- paste0("https://api.datacite.org/dois?query=", query,
                   "&resource-type-id=dataset,software&disable-facets=true",
                   "&page%5Bsize%5D=100&page%5Bnumber%5D=", page)
    responses <- .batch_query(urls, msg = NULL)
    more <- logical(length(pending))
    for (i in seq_along(pending)) {
      d <- pending[i]
      ids <- info$paper_id[info$doi == d]
      r <- responses[[i]]
      status <- if (inherits(r, "httr2_response")) httr2::resp_status(r) else NA_integer_
      if (!status %in% 200L) {
        why <- if (is.na(status)) "no response" else paste("HTTP", status)
        .datacite_problem(ids, d, paste("page", page, why))
        next
      }
      body <- tryCatch(httr2::resp_body_json(r), error = function(e) NULL)
      if (!is.list(body) || !is.list(body$data) || !is.null(names(body$data)) ||
          !all(vapply(body$data, is.list, logical(1)))) {
        .datacite_problem(ids, d, paste("invalid response on page", page))
        next
      }
      rows[[length(rows) + 1L]] <- dplyr::bind_rows(lapply(body$data, .datacite_candidate, doi = d))
      more[i] <- .json_int(body$meta$totalPages, 0L) > page || nzchar(.json_chr(body$links[["next"]], ""))
      if (more[i] && (page >= 100L || !length(body$data))) {
        .datacite_problem(ids, d, paste("incomplete results after page", page))
        more[i] <- FALSE
      }
    }
    pending <- pending[more]
  }
  dplyr::bind_rows(rows)
}

#' Find deposits linked to a paper in DataCite
#'
#' Returns datasets and software that name the exact paper DOI with
#' `IsCitedBy`, `IsReferencedBy` or `IsSupplementTo`. A supplement naming
#' several journal articles is ambiguous and that relation is ignored.
#' These links are candidates. The repository check determines ownership.
#' Only supported repositories and re3data entries are returned. The search
#' warns on a failed page or a result beyond 10,000 records and keeps the
#' results already read.
#'
#' @param paper a paper object or paperlist object
#' @returns A data frame with `paper_id`, `href`, `repo_type`, `deposit_doi`,
#'   `title`, `resource_type` and `relation`.
#' @export
datacite_related_deposits <- function(paper) {
  none <- data.frame(paper_id = character(), href = character(), repo_type = character(),
                     deposit_doi = character(), title = character(), resource_type = character(),
                     relation = character())
  info <- paper_table(paper, "info", "doi")
  if (!"doi" %in% names(info)) return(none)
  info$doi <- tolower(doi_clean(info$doi))
  info <- info[doi_valid_format(info$doi), ]
  if (!nrow(info)) return(none)
  found <- .datacite_pages(info)
  if (!nrow(found)) return(none)
  found <- found[!duplicated(found[c("doi", "deposit_doi")]), ]
  # Some finders resolve the DOI again. Reuse its registration record.
  for (i in which(!is.na(found$landing) & nzchar(found$landing))) {
    assign(found$deposit_doi[i], list(url = found$landing[i], resource_type = found$resource_type[i],
                                      in_datacite = TRUE), envir = .repo_doi_cache)
  }
  # Prefer the DOI when its finder recognises it, then try the landing page.
  urls <- paste0("https://doi.org/", found$deposit_doi)
  routed <- .route_deposit_urls(urls)
  fallback <- !urls %in% routed$address
  if (any(fallback)) {
    urls[fallback] <- found$landing[fallback]
    routed <- rbind(routed, .route_deposit_urls(urls[fallback]))
  }
  k <- match(urls, routed$address)
  found$href <- routed$href[k]
  found$repo_type <- routed$repo_type[k]
  found <- found[!is.na(k), ]
  out <- dplyr::inner_join(info, found, by = "doi", relationship = "many-to-many")
  as.data.frame(out[, names(none)])
}

# Report failures separately from repositories with unreadable files. A
# failed lookup is not itself a deposit and cannot count towards repo_n.
.repo_lookup <- function(paper, known, reverse, skip_on_api_limit) {
  if (isTRUE(skip_on_api_limit)) {
    old <- options(metacheck.skip_on_api_limit = TRUE)
    on.exit(options(old))
  }
  errors <- data.frame(paper_id = character(), doi = character(), lookup = character(), repo_error = character())
  record <- function(id, doi, why) {
    errors <<- rbind(errors, data.frame(paper_id = id, doi = doi, repo_error = why,
                                       lookup = if (reverse) "datacite_reverse" else "resolve_unknown_dois"))
  }
  links <- tryCatch(withCallingHandlers(
    if (reverse) datacite_related_deposits(paper) else unknown_doi_links(paper, known),
    datacite_lookup_warning = function(w) {
      record(w$paper_id, w$doi, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) {
      record(paper_id(paper), NA_character_, paste("DataCite lookup failed.", conditionMessage(e)))
      NULL
    })
  if (NROW(links)) {
    key <- paste(links$paper_id, .own_key(links$href))
    seen <- paste(known$paper_id, .own_key(known$repo_url))
    keep <- !duplicated(key) & !key %in% seen
    if (reverse) keep <- keep & !paste(links$paper_id, .own_key(links$deposit_doi)) %in% seen
    links <- links[keep, , drop = FALSE]
  }
  list(links = links, errors = errors)
}

.repo_report_lookups <- function(result, errors) {
  if (!nrow(errors)) return(result)
  result$lookup_errors <- errors
  details <- unique(paste(errors$lookup, errors$repo_error, sep = " - "))
  result$report <- c(result$report %||% result$summary_text, "#### Incomplete DataCite lookups",
                     paste("-", details))
  result$summary_text <- paste(c(result$summary_text, details), collapse = "\n- ")
  result
}
