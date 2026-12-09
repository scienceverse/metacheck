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
    resps <- .batch_query(paste0("https://api.datacite.org/dois/", utils::URLencode(todo)), msg = NULL)
    for (k in seq_along(todo)) {
      r <- resps[[k]]
      st <- if (inherits(r, "httr2_response")) httr2::resp_status(r) else NA_integer_
      a <- if (st %in% 200) tryCatch(httr2::resp_body_json(r)$data$attributes, error = \(e) NULL)
      val <- if (!is.null(a)) {
        list(url = a$url %||% NA_character_, resource_type = a$types$resourceTypeGeneral %||% NA_character_, in_datacite = TRUE)
      } else if (st %in% 404) {
        list(url = NA_character_, resource_type = NA_character_, in_datacite = FALSE)
      }
      if (!is.null(val)) assign(todo[k], val, envir = .repo_doi_cache)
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

# Route a character vector of candidate deposit URLs/DOIs through all built-in
# repository finders and the re3data registry (helper shared by #786 functions).
.route_deposit_urls <- function(urls) {
  empty <- data.frame(source_idx = integer(0), href = character(0), repo_type = character(0))
  if (!length(urls)) return(empty)
  q <- .own_reference_paper("route", urls)
  q$url <- data.frame(
    url_id = seq_along(urls),
    href = as.character(urls),
    link_text = as.character(urls),
    text_id = seq_along(urls),
    stringsAsFactors = FALSE
  )
  finders <- .repo_link_finders()
  hits <- dplyr::bind_rows(lapply(names(finders), function(k) {
    x <- tryCatch(suppressMessages(suppressWarnings(finders[[k]](q))), error = \(e) NULL)
    if (!is.data.frame(x) || !nrow(x) || !"href" %in% names(x)) return(NULL)
    data.frame(
      source_idx = as.integer(x$text_id %||% NA_integer_),
      href = as.character(x$href),
      repo_type = rep(k, nrow(x)),
      stringsAsFactors = FALSE
    )
  }))
  # fall back to re3data registry for any URL not claimed by a specialised finder
  matched_idx <- if (nrow(hits)) unique(hits$source_idx) else integer(0)
  reg <- tryCatch(suppressMessages(suppressWarnings(registry_links(q))), error = \(e) NULL)
  if (is.data.frame(reg) && nrow(reg) && "href" %in% names(reg)) {
    reg_idx <- as.integer(reg$text_id %||% NA_integer_)
    keep <- !(reg_idx %in% matched_idx)
    if (any(keep)) {
      hits <- dplyr::bind_rows(hits, data.frame(
        source_idx = reg_idx[keep],
        href = as.character(reg$href[keep]),
        repo_type = rep("registry", sum(keep)),
        stringsAsFactors = FALSE
      ))
    }
  }
  if (!nrow(hits)) return(empty)
  hits[!duplicated(hits[c("source_idx", "repo_type")]), , drop = FALSE]
}

.unknown_doi_rx <- "(?i)(?:https?://(?:dx\\.)?doi\\.org/|doi:\\s*)?(10\\.\\d{4,9}/[^\\s<>\"')\\],;]+)"

#' Find deposits cited by an unknown-prefix DOI (#786)
#'
#' Extracts DOIs mentioned in the paper body that are not already claimed by a
#' known repository finder (and are not the paper's own DOI), looks them up in
#' DataCite, skips publications (articles, books, preprints, reports), and
#' routes each resolved landing URL through metacheck's repository finders
#' (DSpace, Dataverse, Invenio, EPrints, CKAN, and the re3data registry).
#'
#' @param paper a paper object or paperlist object
#' @param known_urls optional character vector of URLs/DOIs already claimed by
#'   other repository finders
#'
#' @returns a data frame with columns `paper_id`, `href`, `repo_type`, `doi`,
#'   and `text_id`
#' @export
unknown_doi_links <- function(paper, known_urls = character(0)) {
  none <- data.frame(
    paper_id = character(0), href = character(0), repo_type = character(0),
    doi = character(0), text_id = integer(0), stringsAsFactors = FALSE
  )
  href <- text <- NULL
  found_href <- .paper_links(paper)
  found_href <- found_href[grepl(.unknown_doi_rx, found_href$href %||% character(0), perl = TRUE), , drop = FALSE]
  in_text <- text_search(paper, .unknown_doi_rx, return = "match", perl = TRUE, include_refs = FALSE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))
  links <- dplyr::bind_rows(found_href, in_text)
  if (!nrow(links)) return(none)
  if (!"paper_id" %in% names(links)) links$paper_id <- paper_id(paper)[1] %||% NA_character_
  if (!"text_id" %in% names(links)) links$text_id <- NA_integer_
  links$href <- sub("[.,;:]+$", "", trimws(links$href))
  links$doi <- tolower(sub(.unknown_doi_rx, "\\1", links$href, perl = TRUE))
  links$doi <- sub("[.,;:]+$", "", links$doi)

  # drop the paper's own DOI(s) and any DOI already claimed by known_urls
  own_info <- tryCatch(paper_table(paper, "info", "doi"), error = \(e) NULL)
  own_dois <- if (is.data.frame(own_info) && "doi" %in% names(own_info)) {
    tolower(doi_clean(own_info$doi))
  } else character(0)
  known_dois <- tolower(unlist(regmatches(
    as.character(known_urls),
    gregexpr("10\\.\\d{4,9}/[^\\s<>\"')\\],;]+", as.character(known_urls), perl = TRUE)
  )))
  known_dois <- sub("[.,;:]+$", "", known_dois)
  skip <- unique(c(own_dois[!is.na(own_dois)], known_dois))
  links <- links[!(links$doi %in% skip) & nzchar(links$doi), , drop = FALSE]
  links <- links[!duplicated(links[c("paper_id", "doi")]), c("paper_id", "href", "doi", "text_id"), drop = FALSE]
  if (!nrow(links)) return(none)

  recs <- tryCatch(.repo_doi_records(links$doi), error = \(e) NULL)
  if (!is.data.frame(recs) || !nrow(recs)) return(none)
  k <- match(links$doi, recs$doi)
  links$resolved <- recs$url[k]
  links$rtype <- recs$resource_type[k]
  links$in_datacite <- recs$in_datacite[k]
  is_pub <- .repo_publication_type(links$rtype)
  keep <- isTRUE_vec(links$in_datacite) & !isTRUE_vec(is_pub) &
    !is.na(links$resolved) & nzchar(links$resolved)
  links <- links[keep, , drop = FALSE]
  if (!nrow(links)) return(none)

  routed <- .route_deposit_urls(links$resolved)
  if (!nrow(routed)) return(none)
  out <- data.frame(
    paper_id = links$paper_id[routed$source_idx],
    href = routed$href,
    repo_type = routed$repo_type,
    doi = links$doi[routed$source_idx],
    text_id = as.integer(links$text_id[routed$source_idx]),
    stringsAsFactors = FALSE
  )
  # remember the DOI alias so ownership finds the citing sentence
  for (i in seq_len(nrow(out))) {
    core <- .own_core(out$href[i])
    if (!is.na(core)) assign(core, links$href[routed$source_idx[i]], envir = .repo_link_alias)
  }
  out[!duplicated(out[c("paper_id", "href")]), , drop = FALSE]
}

isTRUE_vec <- function(x) !is.na(x) & as.logical(x)

#' Find deposits that cite a paper via DataCite reverse lookup (#786)
#'
#' Queries DataCite for datasets and software whose `relatedIdentifiers` name
#' the paper's DOI, then routes each returned deposit DOI or landing URL
#' through metacheck's repository finders.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a data frame with columns `paper_id`, `href`, `repo_type`,
#'   `deposit_doi`, `title`, and `resource_type`
#' @export
datacite_related_deposits <- function(paper) {
  none <- data.frame(
    paper_id = character(0), href = character(0), repo_type = character(0),
    deposit_doi = character(0), title = character(0), resource_type = character(0),
    stringsAsFactors = FALSE
  )
  info <- tryCatch(paper_table(paper, "info", "doi"), error = \(e) NULL)
  if (!is.data.frame(info) || !nrow(info) || !"doi" %in% names(info)) return(none)
  info$doi_clean <- tolower(doi_clean(info$doi))
  info <- info[!is.na(info$doi_clean) & nzchar(info$doi_clean), , drop = FALSE]
  if (!nrow(info)) return(none)

  rows <- lapply(seq_len(nrow(info)), function(i) {
    pid <- info$paper_id[i]
    pdoi <- info$doi_clean[i]
    q <- utils::URLencode(
      sprintf('relatedIdentifiers.relatedIdentifier:"%s"', pdoi),
      reserved = TRUE
    )
    url <- paste0("https://api.datacite.org/dois?query=", q, "&resource-type-id=dataset,software")
    resp <- tryCatch(
      .mc_request(url) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform(),
      error = \(e) NULL
    )
    if (is.null(resp) || httr2::resp_status(resp) != 200) return(NULL)
    body <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
    items <- body$data
    if (!length(items)) return(NULL)

    cands <- lapply(items, function(it) {
      dep_doi <- tolower(as.character(it$id %||% ""))
      if (!nzchar(dep_doi) || identical(dep_doi, pdoi)) return(NULL)
      attrs <- it$attributes %||% list()
      rtype <- as.character(attrs$types$resourceTypeGeneral %||% NA_character_)
      if (isTRUE(.repo_publication_type(rtype))) return(NULL)
      titles <- attrs$titles
      ttl <- if (length(titles) && is.list(titles[[1]])) as.character(titles[[1]]$title %||% "") else ""
      landing <- as.character(attrs$url %||% "")
      doi_url <- paste0("https://doi.org/", dep_doi)
      list(dep_doi = dep_doi, doi_url = doi_url, landing = landing, title = ttl, rtype = rtype)
    })
    cands <- Filter(Negate(is.null), cands)
    if (!length(cands)) return(NULL)

    # try routing the DOI URL first, then fall back to the landing URL
    doi_urls <- vapply(cands, `[[`, character(1), "doi_url")
    landings <- vapply(cands, `[[`, character(1), "landing")
    routed <- .route_deposit_urls(doi_urls)
    missing_idx <- setdiff(seq_along(cands), routed$source_idx)
    if (length(missing_idx)) {
      land_routed <- .route_deposit_urls(landings[missing_idx])
      if (nrow(land_routed)) {
        land_routed$source_idx <- missing_idx[land_routed$source_idx]
        routed <- dplyr::bind_rows(routed, land_routed)
      }
    }
    if (!nrow(routed)) {
      # keep as unrouted DOI links with repo_type "datacite"
      return(data.frame(
        paper_id = rep(pid, length(cands)),
        href = doi_urls,
        repo_type = rep("datacite", length(cands)),
        deposit_doi = vapply(cands, `[[`, character(1), "dep_doi"),
        title = vapply(cands, `[[`, character(1), "title"),
        resource_type = vapply(cands, `[[`, character(1), "rtype"),
        stringsAsFactors = FALSE
      ))
    }
    data.frame(
      paper_id = rep(pid, nrow(routed)),
      href = routed$href,
      repo_type = routed$repo_type,
      deposit_doi = vapply(cands[routed$source_idx], `[[`, character(1), "dep_doi"),
      title = vapply(cands[routed$source_idx], `[[`, character(1), "title"),
      resource_type = vapply(cands[routed$source_idx], `[[`, character(1), "rtype"),
      stringsAsFactors = FALSE
    )
  })
  out <- dplyr::bind_rows(rows)
  if (!is.data.frame(out) || !nrow(out)) return(none)
  out[!duplicated(out[c("paper_id", "deposit_doi")]), , drop = FALSE]
}
