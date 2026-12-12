# The peer review of an article ----
#
# Where an article's peer review is public, it can be found in three places:
#   - the publisher's XML prints the reviews with the article (eLife, F1000,
#     part of PLOS): a paper read from such XML has them in its `review` and
#     `review_text` tables (bibr export schema 12.6);
#   - Crossref registers a review as a record of its own, with a DOI, linked
#     to the article it reviews (over a million records: Wiley, Copernicus,
#     the Royal Society of Chemistry, eLife, F1000, PeerJ, the Royal Society
#     and others). The record gives the kind of document, the round, the
#     date, the reviewer when named, and an address; not the text. For Wiley,
#     the Royal Society, the Royal Society of Chemistry, SAGE, IOP and others
#     the address is on Web of Science (earlier on Publons);
#   - Europe PMC's XML of an article in PubMed Central holds the reviews the
#     publisher printed, also for an article metacheck read from a PDF.
# The peer_review module (inst/modules/peer_review.R) puts these together.

#' Peer Reviews of an Article in Crossref
#'
#' Asks Crossref for the peer review documents registered for an article:
#' referee reports, decision letters and editors' reports, author responses.
#' Crossref gives what each document is and where it can be read, not its
#' text.
#'
#' @param doi the DOI of an article (one DOI)
#'
#' @returns a data frame with a row per document: `article_doi`, `doi` (the
#'   document's own DOI), `review_type` ("referee_report", "editor_report",
#'   "author_response", "other"), `stage` ("pre-publication" or
#'   "post-publication"), `round`, `date`, `reviewer` (the names given, NA
#'   for an anonymous review), `title` and `url`; no rows when Crossref has
#'   none, NULL when Crossref could not be asked
#' @export
#' @examples
#' \donttest{
#' if (online("api.crossref.org")) {
#'   crossref_peer_reviews("10.7554/eLife.80984")
#' }
#' }
.crossref_pr_base <- function() {
  sub("/+$", "", getOption("metacheck.crossref.api", "https://api.crossref.org"))
}

.europepmc_pr_base <- function() {
  paste0(sub("/+$", "", getOption("metacheck.europepmc.api",
                                  "https://www.ebi.ac.uk/europepmc/webservices/rest")), "/")
}

.crossref_pr_make_req <- function(url, ...) {
  .mc_request(url) |>
    httr2::req_url_query(..., mailto = email()) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_retry(max_tries = 3)
}

.crossref_pr_pair_reqs <- function(doi) {
  base <- .crossref_pr_base()
  forms <- unique(c(doi, tolower(doi), toupper(doi)))
  req_pr <- .crossref_pr_make_req(
    paste0(base, "/works"),
    filter = paste0("type:peer-review,relation.type:is-review-of,",
                    paste0("relation.object:", forms, collapse = ",")),
    rows = 100
  )
  req_art <- .crossref_pr_make_req(
    paste0(base, "/works/", utils::URLencode(doi, reserved = TRUE))
  )
  list(pr = req_pr, art = req_art)
}

.europepmc_pr_search_req <- function(doi) {
  .mc_request(paste0(.europepmc_pr_base(), "search")) |>
    httr2::req_url_query(query = paste0("DOI:", dQuote(doi, FALSE)),
                         format = "json", resultType = "lite") |>
    httr2::req_error(is_error = function(resp) FALSE)
}

.europepmc_pr_xml_req <- function(pmcid) {
  .mc_request(paste0(.europepmc_pr_base(), pmcid, "/fullTextXML")) |>
    httr2::req_error(is_error = function(resp) FALSE)
}

crossref_peer_reviews <- function(doi) {
  empty <- data.frame(article_doi = character(0), doi = character(0), review_type = character(0),
                      stage = character(0), round = integer(0), date = character(0),
                      reviewer = character(0), title = character(0), url = character(0))
  doi <- doi_clean(doi[[1]])
  if (is.na(doi) || !nzchar(doi)) return(empty)
  found <- function(resp) httr2::resp_body_json(resp)$message$items

  # Crossref's search for the reviews of an article tells capital letters
  # apart, and publishers write the article's DOI in their own way (as
  # "10.1098/RSOB.210098" for reviews on Web of Science, "10.7554/eLife.80984",
  # "10.7717/peerj.1558"). So the reviews are asked for in two ways — sent
  # concurrently in one parallel batch to halve wall-clock latency:
  # 1. the reviews of the DOI as given, in small letters and in capitals
  # 2. the reviews the article's own record lists (capitals do not matter
  #    there), for a DOI written in yet another way; a record made in the
  #    last weeks can be missing from this list, so it does not replace 1.
  reqs <- .crossref_pr_pair_reqs(doi)
  pair <- tryCatch(.http_session_perform_parallel(list(reqs$pr, reqs$art), max_active = 2L),
                   error = function(e) list(NULL, NULL))
  resp <- pair[[1L]]
  art <- pair[[2L]]
  if (is.null(resp) || httr2::resp_status(resp) != 200) return(NULL)
  items <- found(resp)
  art_ok <- !is.null(art) && httr2::resp_status(art) %in% c(200, 404)
  if (!art_ok && !length(items)) return(NULL)
  if (art_ok && httr2::resp_status(art) == 200) {
    listed <- httr2::resp_body_json(art)$message$relation$`has-review`
    listed <- unique(tolower(unlist(lapply(listed, function(x) x$id))))
    have <- tolower(vapply(items, function(it) it$DOI %||% "", character(1)))
    listed <- setdiff(listed, have)
    if (length(listed) > 0L) {
      parts <- split(listed, ceiling(seq_along(listed) / 40))
      more_reqs <- lapply(parts, function(part) {
        .crossref_pr_make_req(
          paste0(.crossref_pr_base(), "/works"),
          filter = paste0("type:peer-review,", paste0("doi:", part, collapse = ",")),
          rows = 100)
      })
      more_resps <- tryCatch(.http_session_perform_parallel(more_reqs, max_active = 3L),
                             error = function(e) vector("list", length(parts)))
      for (more in more_resps) {
        if (is.null(more) || httr2::resp_status(more) != 200) {
          if (!length(items)) return(NULL)
          break
        }
        items <- c(items, found(more))
      }
    }
  }
  if (!length(items)) return(empty)
  kind <- c("referee-report" = "referee_report", "editor-report" = "editor_report",
            "author-comment" = "author_response", "community-comment" = "other",
            "manuscript" = "other", "aggregate" = "other", "recommendation" = "editor_report")
  rows <- lapply(items, function(it) {
    people <- c(it$author, it$editor)
    names <- vapply(people, function(a) {
      n <- trimws(paste(a$given %||% "", a$family %||% a$name %||% ""))
      if (nzchar(n)) n else NA_character_
    }, character(1))
    names <- names[!is.na(names) & !grepl("^anonymous", names, ignore.case = TRUE)]
    d <- unlist(it$issued$`date-parts`[[1]] %||% it$created$`date-parts`[[1]])
    data.frame(
      article_doi = doi, doi = tolower(it$DOI %||% NA_character_),
      review_type = unname(kind[it$review$type %||% ""]) %NA% "other",
      stage = it$review$stage %||% NA_character_,
      round = suppressWarnings(as.integer(sub("^[^0-9]*", "", it$review$`revision-round` %||% NA_character_))),
      date = if (length(d)) paste(sprintf("%02d", as.integer(d)), collapse = "-") else NA_character_,
      reviewer = if (length(names)) paste(names, collapse = "; ") else NA_character_,
      title = (it$title %||% list(NA_character_))[[1]] %||% NA_character_,
      url = it$resource$primary$URL %||% NA_character_)
  })
  out <- do.call(rbind, rows)
  out <- out[!duplicated(out$doi), , drop = FALSE]
  # Crossref has one kind for what an editor writes: by its title, a decision
  # letter is told from an editor's assessment
  out$review_type[out$review_type %in% "editor_report" &
                    grepl("^decision letter", out$title, ignore.case = TRUE)] <- "decision_letter"
  out <- out[order(out$round, out$date, out$doi, na.last = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}
attr(crossref_peer_reviews, "mc_native") <- TRUE

#' The peer reviews an article's XML at Europe PMC prints
#'
#' For an article in PubMed Central whose publisher printed the peer reviews
#' with it: the reviews and their paragraphs, read from Europe PMC's XML as
#' from a publisher's XML (see `.jats_extras()`).
#'
#' @param doi the article's DOI
#' @returns a list: `review` and `review_text` (data frames as a paper's
#'   tables of those names), or NULL when the article is not in PubMed
#'   Central, prints no reviews, or Europe PMC could not be asked
#' @noRd
.europepmc_peer_reviews <- function(doi) {
  tryCatch({
    hit <- .europepmc_pr_search_req(doi) |>
      .http_session_perform() |>
      httr2::resp_body_json()
    r <- Filter(function(x) identical(tolower(x$doi %||% ""), tolower(doi)) && !is.null(x$pmcid), hit$resultList$result)
    if (!length(r)) return(NULL)
    txt <- .europepmc_pr_xml_req(r[[1]]$pmcid) |>
      .http_session_perform() |>
      httr2::resp_body_string()
    # only an XML that prints reviews is read
    if (!grepl("<sub-article", txt, fixed = TRUE)) return(NULL)
    xml <- xml2::read_xml(txt, options = "HUGE")
    xml2::xml_ns_strip(xml)
    art <- .xml_first(xml, "//article")
    ex <- .jats_extras(art, list(bib = character(0), fig = character(0), tab = character(0), foot = character(0)))
    if (!length(ex$review)) return(NULL)
    one <- function(x) if (is.null(x) || !length(x)) NA else x[[1]]
    review <- do.call(rbind, lapply(seq_along(ex$review), function(i) {
      v <- ex$review[[i]]
      data.frame(review_id = i, review_type = as.character(one(v$review_type)), title = as.character(one(v$title)),
                 round = as.integer(one(v$round)), date = as.character(one(v$date)),
                 doi = as.character(one(v$doi)), url = as.character(one(v$url)))
    }))
    review_text <- do.call(rbind, lapply(ex$review_text, function(t) {
      data.frame(review_id = t$review_id, paragraph_id = t$paragraph_id, text = t$text)
    }))
    if (is.null(review_text)) review_text <- data.frame(review_id = integer(0), paragraph_id = integer(0), text = character(0))
    list(review = review, review_text = review_text, pmcid = r[[1]]$pmcid)
  }, error = function(e) NULL)
}
attr(.europepmc_peer_reviews, "mc_native") <- TRUE

# Pre-warm Crossref, Europe PMC, and PubPeer responses for a list of papers in
# overlapped parallel waves (strictly respecting Crossref's 3-active limit via
# host_max_active), storing HTTP 200 GETs in the active run session and PubPeer
# feedback in sess$pubpeer.
.peer_review_prefetch <- function(papers, include_pubpeer = TRUE) {
  if (!.http_use_parallel() || !.session_active() ||
      isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE") ||
      !is.null(getOption("httr2_mock"))) {
    return(invisible(NULL))
  }
  do_cr <- .is_native_fn(crossref_peer_reviews)
  do_ep <- .is_native_fn(.europepmc_peer_reviews)
  do_pp <- isTRUE(include_pubpeer) && .is_native_fn(pubpeer_comments)
  if (!do_cr && !do_ep && !do_pp) return(invisible(NULL))

  raw_dois <- vapply(papers, \(p) as.character(p$info[["doi"]] %||% NA_character_)[1], character(1))
  has_texts <- vapply(papers, \(p) is.data.frame(p$review_text) && nrow(p$review_text) > 0L, logical(1))
  valid <- !is.na(raw_dois) & nzchar(raw_dois)
  if (!any(valid)) return(invisible(NULL))

  reqs <- list()
  tags <- character(0)
  meta <- list()

  add_get <- function(req, tag, m = NULL) {
    k <- .session_http_key(req)
    if (!is.null(k) && !is.null(.session_http_get(k))) return(invisible(NULL))
    reqs[[length(reqs) + 1L]] <<- req
    tags <<- c(tags, tag)
    meta[[length(meta) + 1L]] <<- list(key = k, extra = m)
  }

  cr_dois <- character(0)
  if (do_cr) {
    for (d in unique(raw_dois[valid])) {
      cd <- doi_clean(d)
      if (!is.na(cd) && nzchar(cd) && !(cd %in% cr_dois)) {
        cr_dois <- c(cr_dois, cd)
        pair <- .crossref_pr_pair_reqs(cd)
        add_get(pair$pr, "cr_pr", cd)
        add_get(pair$art, "cr_art", cd)
      }
    }
  }

  if (do_ep) {
    ep_dois <- unique(raw_dois[valid & !has_texts])
    for (d in ep_dois) {
      add_get(.europepmc_pr_search_req(d), "ep_search", d)
    }
  }

  pp_need <- character(0)
  if (do_pp) {
    uniq_pp <- unique(tolower(raw_dois[valid]))
    pp_need <- uniq_pp[vapply(uniq_pp, \(d) is.null(.session_pubpeer_get(d)), logical(1))]
    if (length(pp_need) > 0L) {
      reqs[[length(reqs) + 1L]] <- .pubpeer_request(pp_need)
      tags <- c(tags, "pubpeer")
      meta[[length(meta) + 1L]] <- list(key = NULL, extra = pp_need)
    }
  }

  if (length(reqs) == 0L) return(invisible(NULL))

  cr_host <- tolower(tryCatch(httr2::url_parse(.crossref_pr_base())$hostname, error = \(e) "") %||% "")
  ep_host <- tolower(tryCatch(httr2::url_parse(.europepmc_pr_base())$hostname, error = \(e) "") %||% "")
  host_caps <- integer(0)
  if (nzchar(cr_host)) host_caps[[cr_host]] <- 3L
  if (nzchar(ep_host) && !(ep_host %in% names(host_caps))) host_caps[[ep_host]] <- 6L
  if (length(host_caps) == 0L) host_caps <- NULL

  resps <- tryCatch(
    .http_perform_parallel(reqs, on_error = "continue", progress = FALSE,
                           max_active = 10L, host_max_active = host_caps),
    error = \(e) vector("list", length(reqs)))

  # Store Wave 1 results and queue Wave 2 (Crossref has-review follow-ups & EPMC XML)
  wave2_reqs <- list()
  cr_pr_by_doi <- list()
  cr_art_by_doi <- list()

  for (i in seq_along(reqs)) {
    r <- resps[[i]]
    if (!inherits(r, "httr2_response")) next
    tag <- tags[[i]]
    if (tag == "pubpeer") {
      parsed <- tryCatch(.pubpeer_parse_response(r, meta[[i]]$extra), error = \(e) NULL)
      if (!is.null(parsed)) .session_pubpeer_put(parsed)
    } else {
      .session_http_put(meta[[i]]$key, r)
      if (httr2::resp_status(r) == 200L) {
        if (tag == "cr_pr") cr_pr_by_doi[[meta[[i]]$extra]] <- r
        if (tag == "cr_art") cr_art_by_doi[[meta[[i]]$extra]] <- r
        if (tag == "ep_search") {
          hit <- tryCatch(httr2::resp_body_json(r), error = \(e) NULL)
          doi_i <- meta[[i]]$extra
          matched <- Filter(function(x) identical(tolower(x$doi %||% ""), tolower(doi_i)) && !is.null(x$pmcid),
                            hit$resultList$result %||% list())
          if (length(matched) > 0L) {
            wave2_reqs[[length(wave2_reqs) + 1L]] <- .europepmc_pr_xml_req(matched[[1L]]$pmcid)
          }
        }
      }
    }
  }

  for (cd in names(cr_art_by_doi)) {
    art_r <- cr_art_by_doi[[cd]]
    pr_r <- cr_pr_by_doi[[cd]]
    if (is.null(pr_r)) next
    listed <- tryCatch(httr2::resp_body_json(art_r)$message$relation$`has-review`, error = \(e) NULL)
    listed <- unique(tolower(unlist(lapply(listed, function(x) x$id))))
    items <- tryCatch(httr2::resp_body_json(pr_r)$message$items, error = \(e) list())
    have <- tolower(vapply(items, function(it) it$DOI %||% "", character(1)))
    listed <- setdiff(listed, have)
    if (length(listed) > 0L) {
      parts <- split(listed, ceiling(seq_along(listed) / 40))
      for (part in parts) {
        wave2_reqs[[length(wave2_reqs) + 1L]] <- .crossref_pr_make_req(
          paste0(.crossref_pr_base(), "/works"),
          filter = paste0("type:peer-review,", paste0("doi:", part, collapse = ",")),
          rows = 100)
      }
    }
  }

  if (length(wave2_reqs) > 0L) {
    tryCatch(
      .http_session_perform_parallel(wave2_reqs, max_active = 8L, host_max_active = host_caps),
      error = \(e) NULL)
  }
  invisible(NULL)
}
