# Optional deposit discovery through DataCite (#786). Only a repository
# repo_check knows how to read or list can become a row of its results.
.route_deposit_urls <- function(urls) {
  urls <- unique(urls[!is.na(urls) & nzchar(urls)])
  out <- data.frame(address = urls, href = urls, repo_type = rep(NA_character_, length(urls)))
  if (!length(urls)) return(out)
  q <- .own_reference_paper("route", urls)
  q$url <- data.frame(url_id = seq_along(urls), href = urls, link_text = urls, text_id = seq_along(urls))
  # These are literal URLs. Prose matching would read e.g. a Figshare
  # slug containing "github" as a GitHub owner/repository pair.
  q$text$text <- ""
  finders <- c(.repo_link_finders(), list(icpsr = icpsr_links, cran = cran_links))
  for (k in names(finders)) {
    x <- tryCatch(finders[[k]](q), error = function(e) {
      .datacite_problem(NULL, NA_character_, paste(k, "link finder:", conditionMessage(e)))
      NULL
    })
    if (!NROW(x)) next
    i <- match(seq_along(urls), x$text_id)
    use <- is.na(out$repo_type) & !is.na(i) & !is.na(x$href[i])
    if (k %in% c("github", "gitlab")) {
      use <- use & grepl(paste0("^(https?://)?(www[.])?", k, "[.]com/"), urls, ignore.case = TRUE)
    }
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
  msg <- if (is.na(doi)) paste("DataCite lookup failed.", why) else paste("DataCite lookup failed for", doi, "-", why)
  warning(warningCondition(msg,
                           class = "datacite_lookup_warning", paper_id = paper_id, doi = doi))
}

# A repository landing page can be another spelling of its DOI. Restrict
# these extra keys to the optional lookups so existing checks are unchanged.
.datacite_key <- function(url) {
  key <- .own_key(url)
  # Compare the same record IDs as the repository readers. Restrict each
  # parser to its own URLs, since some also accept bare numeric IDs.
  alias <- function(pattern, parse, prefix = "") {
    i <- which(grepl(pattern, key))
    if (!length(i)) return()
    id <- tolower(parse(key[i]))
    ok <- !is.na(id) & nzchar(id)
    if (any(ok)) key[i[ok]] <<- paste0(prefix, id[ok])
  }
  alias("^datadryad[.]org/", .dryad_doi)
  alias("^zenodo[.]org/", .zenodo_id, "10.5281/zenodo.")
  alias("^(([^/]+[.])?figshare[.]com/articles/|10[.]6084/m9[.]figshare[.])", .figshare_id, "10.6084/m9.figshare.")
  alias("persistentid=doi", function(u) .dataverse_parse(u)$doi)
  alias("^(data[.]4tu[.]nl|10[.]4121)/", .researchdata4tu_id, "10.4121/")
  alias("^(data[.]mendeley[.]com|10[.]17632)/", .mendeley_id, "10.17632/")
  alias("^(openicpsr[.]org|icpsr[.]umich[.]edu)/", .icpsr_doi_of)
  alias("^cran[.]r-project[.]org/", .cran_pkg_of, "10.32614/cran.package.")
  key
}

# Search for whole DOI tokens both when discovering a deposit and when
# finding its sentences. A DOI may be the prefix of another deposit's DOI.
.datacite_mentions <- function(strings) {
  rx <- "\\b10\\.\\d{4,9}/[^[:space:]<>\"',;?]+"
  hits <- regmatches(strings, gregexpr(rx, strings, perl = TRUE))
  doi <- tolower(doi_clean(unlist(hits)))
  valid <- doi_valid_format(doi)
  data.frame(row = rep(seq_along(strings), lengths(hits))[valid], doi = doi[valid])
}

# The DOI in a marked link may be absent from the text. Leave reference-list
# entries to the separate ownership check of cited deposits.
.unknown_doi_mentions <- function(paper, known_urls) {
  tx <- .text_search_prepare(paper)$text
  refs <- tx$section_type %in% "references"
  urls <- .paper_links(paper)
  if (nrow(urls) && any(refs)) {
    urls <- dplyr::anti_join(urls, tx[refs, ], by = c("paper_id", "text_id"))
  }
  if (!nrow(urls)) urls <- data.frame(paper_id = character(), text_id = integer(), href = character())
  body <- tx[!refs, ]
  hits <- .datacite_mentions(c(urls$href, body$text))
  links <- data.frame(paper_id = c(urls$paper_id, body$paper_id)[hits$row],
                      text_id = c(urls$text_id, body$text_id)[hits$row],
                      doi = hits$doi)
  links <- links[!duplicated(links[c("paper_id", "doi")]), , drop = FALSE]
  if (!nrow(links)) return(links)
  info <- paper_table(paper, "info", "doi")
  own <- tolower(doi_clean(info[["doi"]]))[match(links$paper_id, info$paper_id)]
  # Use the same keys as ownership, so osf.io/5tbm9 also covers
  # doi.org/10.17605/osf.io/5tbm9. The module supplies per-paper links.
  key <- .datacite_key(links$doi)
  known <- if (is.data.frame(known_urls)) {
    paste(links$paper_id, key) %in% paste(known_urls$paper_id, .datacite_key(known_urls$repo_url))
  } else key %in% .datacite_key(known_urls)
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
  a <- item[["attributes"]]
  type <- .json_chr(a$types$resourceTypeGeneral)
  id <- tolower(.json_chr(item[["id"]]))
  if (is.na(type) || !doi_valid_format(id)) stop("Missing resource type or invalid DOI.")
  if (!type %in% c("Dataset", "Software") || id == doi) return(NULL)
  rel <- a$relatedIdentifiers
  if (!length(rel)) return(NULL)
  field <- function(name) vapply(rel, function(r) .json_chr(r[[name]]), character(1))
  identifier <- field("relatedIdentifier")
  target <- tolower(doi_clean(identifier))
  kind <- field("relationType")
  type_id <- field("relatedIdentifierType")
  is_doi <- type_id %in% "DOI" | (type_id %in% "URL" &
    grepl("^https?://(dx[.])?doi[.]org/10[.]", identifier, ignore.case = TRUE))
  accepted <- c("IsCitedBy", "IsReferencedBy", "IsSupplementTo")
  # Some repositories mark whole bibliographies as supplements (e.g.
  # 10.24435/materialscloud:3k-4e). A supplement to several journal articles
  # alone does not identify this paper's deposit.
  articles <- is_doi & kind %in% "IsSupplementTo" & field("resourceTypeGeneral") %in% "JournalArticle"
  if (length(unique(target[articles])) > 1L) accepted <- setdiff(accepted, "IsSupplementTo")
  hits <- kind[is_doi & target %in% doi & kind %in% accepted]
  if (!length(hits)) return(NULL)
  title <- if (length(a$titles)) .json_chr(a$titles[[1]]$title) else NA_character_
  # Zenodo registers both a concept DOI and a DOI for each version.
  # Only group them when DataCite explicitly records that relationship.
  zenodo <- is_doi & grepl("^10[.]5281/zenodo[.][0-9]+$", target) & startsWith(id, "10.5281/zenodo.")
  parent <- unique(target[zenodo & kind %in% "IsVersionOf"])
  versions <- target[zenodo & kind %in% "HasVersion"]
  data.frame(doi = doi, deposit_doi = id, landing = .json_chr(a$url),
             title = title, resource_type = type, relation = hits[1],
             concept = if (length(parent) == 1L) parent else id,
             versions = I(list(versions)), created = .json_chr(a$created, ""))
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
    responses <- tryCatch(.batch_query(urls, msg = NULL), error = function(e) e)
    more <- logical(length(pending))
    for (i in seq_along(pending)) {
      d <- pending[i]
      ids <- info$paper_id[info$doi == d]
      if (inherits(responses, "error")) {
        .datacite_problem(ids, d, paste("page", page, conditionMessage(responses)))
        next
      }
      r <- if (i <= length(responses)) responses[[i]]
      status <- if (inherits(r, "httr2_response")) httr2::resp_status(r) else NA_integer_
      if (!status %in% 200L) {
        why <- if (is.na(status)) "no response" else paste("HTTP", status)
        .datacite_problem(ids, d, paste("page", page, why))
        next
      }
      body <- tryCatch(httr2::resp_body_json(r), error = function(e) NULL)
      if (!is.list(body) || !is.list(body[["data"]]) || !is.null(names(body$data))) {
        .datacite_problem(ids, d, paste("invalid response on page", page))
        next
      }
      # A malformed item should not discard good results from this or
      # earlier pages, or affect another paper in the batch.
      items <- lapply(body$data, function(item) {
        tryCatch(.datacite_candidate(item, d), error = function(e) {
          .datacite_problem(ids, d, paste("invalid record on page", page))
          NULL
        })
      })
      rows[[length(rows) + 1L]] <- dplyr::bind_rows(items)
      if ((!is.null(body$meta) && !is.list(body$meta)) || (!is.null(body$links) && !is.list(body$links))) {
        .datacite_problem(ids, d, paste("invalid pagination on page", page))
        next
      }
      more[i] <- .json_int(body$meta$totalPages, 0L) > page || nzchar(.json_chr(body$links[["next"]], ""))
      total <- .json_int(body$meta$total, 0L)
      more[i] <- more[i] || total > page * 100L
      # DataCite can count a record and not send it. Without a further page
      # to read, that would look like a search that found nothing.
      short <- !more[i] && total > (page - 1L) * 100L + length(body$data)
      if (short || (more[i] && (page >= 100L || !length(body$data)))) {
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
#' For versions of one Zenodo deposit, keeps the most recently registered
#' matching version. The repository check gives a link in the paper
#' precedence over all versions found this way and determines ownership.
#' Only supported repositories and re3data entries are returned. The search
#' warns on a failed page or a result beyond 10,000 records and keeps the
#' results already read.
#'
#' @param paper a paper object or paperlist object
#' @returns A data frame with `paper_id`, `href`, `repo_type`, `deposit_doi`,
#'   `title`, `resource_type` and `relation`.
#' @export
datacite_related_deposits <- function(paper) {
  .datacite_related(paper, known = NULL)
}

.datacite_related <- function(paper, known) {
  none <- data.frame(paper_id = character(), href = character(), repo_type = character(),
                     deposit_doi = character(), title = character(), resource_type = character(),
                     relation = character())
  info <- paper_table(paper, "info", "doi")
  if (!"doi" %in% names(info)) info$doi <- rep(NA_character_, nrow(info))
  info$doi <- tolower(doi_clean(info$doi))
  info <- info[doi_valid_format(info$doi), ]
  missing <- setdiff(paper_id(paper), info$paper_id)
  if (length(missing)) .datacite_problem(missing, NA_character_, "No valid paper DOI for the reverse lookup.")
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
  if (!nrow(out)) return(none)
  # A version linked in the paper wins over the entire family, including
  # siblings that happen to name the paper. Keep this decision per paper.
  if (NROW(known)) {
    seen <- paste(known$paper_id, .datacite_key(known$repo_url))
    linked <- vapply(seq_len(nrow(out)), function(i) {
      ids <- c(out$concept[i], out$deposit_doi[i], out$versions[[i]])
      any(paste(out$paper_id[i], ids) %in% seen)
    }, logical(1))
    group <- paste(out$paper_id, out$concept)
    out <- out[!group %in% group[linked], ]
  }
  # Prefer a matching version over a concept (which may resolve to a
  # different latest version). DataCite creation times are in UTC.
  out <- out[order(out$concept != out$deposit_doi, out$created, decreasing = TRUE), ]
  as.data.frame(out[!duplicated(out[c("paper_id", "concept")]), names(none)])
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
    if (is.null(id)) id <- paper_id(paper)
    if (!length(id)) return()
    errors <<- rbind(errors, data.frame(paper_id = id, doi = doi, repo_error = why,
                                       lookup = if (reverse) "datacite_reverse" else "resolve_unknown_dois"))
  }
  links <- tryCatch(withCallingHandlers(
    if (reverse) .datacite_related(paper, known) else unknown_doi_links(paper, known),
    datacite_lookup_warning = function(w) {
      record(w$paper_id, w$doi, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) {
      record(paper_id(paper), NA_character_, paste("DataCite lookup failed.", conditionMessage(e)))
      NULL
    })
  if (NROW(links)) {
    key <- paste(links$paper_id, .datacite_key(links$href))
    seen <- paste(known$paper_id, .datacite_key(known$repo_url))
    keep <- !duplicated(key) & !key %in% seen
    if (reverse) keep <- keep & !paste(links$paper_id, .datacite_key(links$deposit_doi)) %in% seen
    links <- links[keep, , drop = FALSE]
  }
  list(links = links, errors = errors)
}

.repo_report_lookups <- function(result, errors) {
  if (ncol(errors)) result$lookup_errors <- errors
  if (!nrow(errors)) return(result)
  details <- unique(paste(errors$lookup, errors$repo_error, sep = " - "))
  result$report <- c(result$report %||% result$summary_text, "#### Incomplete DataCite lookups",
                     paste("-", details))
  result$summary_text <- paste(c(result$summary_text, details), collapse = "\n- ")
  result
}
