# Internal helpers for the peer_review module (compiled into package namespace).

#' The words for a kind of peer review document
#' @noRd
.peer_review_label <- function(type) {
  labels <- c(referee_report = "Reviewer report", decision_letter = "Decision letter",
              editor_report = "Editor's report", author_response = "Author response",
              assessment = "Assessment", acceptance_letter = "Acceptance letter",
              history = "Peer review history")
  out <- unname(labels[type])
  out[is.na(out)] <- "Peer review document"
  out
}

#' The documents at one address, in words
#'
#' One document by its kind ("Reviewer report"); several counted by kind
#' ("4 reviewer reports, 4 decision letters"), in the order given.
#' @noRd
.peer_review_count <- function(type) {
  lab <- .peer_review_label(type)
  if (length(lab) == 1) return(lab)
  kinds <- unique(lab)
  n <- vapply(kinds, \(k) sum(lab == k), integer(1))
  many <- paste0(sub("y$", "ie", tolower(kinds)), "s")
  paste(sprintf("%d %s", n, ifelse(n == 1, tolower(kinds), many)), collapse = ", ")
}

#' The peer review documents of one paper
#'
#' @param p a paper object
#' @param id its paper id
#' @param lookup whether to ask Crossref, Europe PMC and PubPeer
#' @param pubpeer_all what `pubpeer_comments()` answered for the DOIs of all
#'   papers (NULL when it did not answer); when not given, PubPeer is asked
#'   for this paper
#' @returns a list: `docs` (a row per document: paper_id, review_id,
#'   review_type, stage, round, date, reviewer, title, doi, where, source,
#'   has_text), `texts` (paper_id, review_id, paragraph_id, text), `pubpeer`
#'   (n and url) and `not_asked` (the services that did not answer)
#' @noRd
.peer_review_of <- function(p, id, lookup = TRUE, pubpeer_all) {
  cols <- c("review_type", "stage", "round", "date", "reviewer", "title", "doi", "where", "source")
  docs <- data.frame(review_type = character(0), stage = character(0), round = integer(0), date = character(0),
                     reviewer = character(0), title = character(0), doi = character(0), where = character(0),
                     source = character(0), key = integer(0))
  texts <- data.frame(key = integer(0), paragraph_id = integer(0), text = character(0))
  not_asked <- character(0)
  chr <- function(x, n) if (is.null(x)) rep(NA_character_, n) else as.character(x)

  # 1. the reviews the publisher's XML prints or links to
  rv <- p$review
  if (is.data.frame(rv) && nrow(rv)) {
    n <- nrow(rv)
    ct <- p$contributor
    who <- vapply(seq_len(n), \(k) {
      cid <- unlist(rv$contributor_ids[[k]] %||% integer(0))
      if (!length(cid) || !is.data.frame(ct)) return(NA_character_)
      r <- ct[ct$contributor_id %in% cid, , drop = FALSE]
      nm <- trimws(paste(ifelse(is.na(r$given), "", r$given), ifelse(is.na(r$family), r$literal %||% "", r$family)))
      nm <- nm[nzchar(nm) & !is.na(nm)]
      if (length(nm)) paste(nm, collapse = "; ") else NA_character_
    }, character(1))
    doi <- chr(rv[["doi"]], n)
    docs <- data.frame(
      review_type = chr(rv$review_type, n), stage = "pre-publication",
      round = suppressWarnings(as.integer(rv[["round"]] %||% rep(NA, n))), date = chr(rv[["date"]], n),
      reviewer = who, title = chr(rv[["title"]], n), doi = tolower(doi),
      where = ifelse(!is.na(doi), paste0("https://doi.org/", doi), chr(rv[["url"]], n)),
      source = "xml", key = rv$review_id)
    # a link to the whole history is one document of its own kind
    docs$review_type[docs$review_type %in% "other" & is.na(docs$doi) & !is.na(docs$where)] <- "history"
    rt <- p$review_text
    if (is.data.frame(rt) && nrow(rt)) {
      texts <- data.frame(key = rt$review_id, paragraph_id = rt$paragraph_id, text = rt$text)
      docs$where[is.na(docs$where) & docs$key %in% texts$key] <- "in the article's XML"
    }
  }

  # 2. a sentence of the paper that says where the reviews are
  said <- .peer_review_sentence_links(p)
  said <- said[!tolower(sub("/+$", "", said)) %in% tolower(sub("/+$", "", stats::na.omit(docs$where)))]
  if (length(said)) {
    docs <- dplyr::bind_rows(docs, data.frame(
      review_type = "history", stage = "pre-publication", where = said, source = "text",
      key = max(c(0L, docs$key)) + seq_along(said)))
  }

  article_doi <- as.character(p$info[["doi"]] %||% NA_character_)[1]
  pubpeer <- list(n = NA_integer_, url = NA_character_)
  if (isTRUE(lookup) && !is.na(article_doi) && nzchar(article_doi)) {
    # 3. the documents Crossref registers for the article
    cr <- tryCatch(crossref_peer_reviews(article_doi), error = \(e) NULL)
    if (is.null(cr)) {
      not_asked <- c(not_asked, "Crossref")
    } else if (nrow(cr)) {
      m <- match(cr$doi, docs$doi)
      both <- which(!is.na(m))
      if (length(both)) {
        docs$source[m[both]] <- "xml, crossref"
        docs$reviewer[m[both]] <- ifelse(is.na(docs$reviewer[m[both]]), cr$reviewer[both], docs$reviewer[m[both]])
        docs$date[m[both]] <- ifelse(is.na(docs$date[m[both]]), cr$date[both], docs$date[m[both]])
        docs$round[m[both]] <- ifelse(is.na(docs$round[m[both]]), cr$round[both], docs$round[m[both]])
      }
      new <- cr[is.na(m), , drop = FALSE]
      if (nrow(new)) {
        docs <- dplyr::bind_rows(docs, data.frame(
          review_type = new$review_type, stage = new$stage, round = new$round, date = new$date,
          reviewer = new$reviewer, title = new$title, doi = new$doi,
          where = ifelse(is.na(new$url), paste0("https://doi.org/", new$doi), new$url),
          source = "crossref", key = max(c(0L, docs$key)) + seq_len(nrow(new))))
        # the link to the whole history is not a document next to the
        # documents themselves, which are on the same website
        host <- function(u) sub("^https?://(www\\.)?([^/]+).*$", "\\2", u)
        docs <- docs[!(docs$review_type %in% "history" & host(docs$where) %in% host(new$url)), , drop = FALSE]
      }
    }

    # 4. the reviews Europe PMC's XML prints, when no text is at hand
    if (!nrow(texts)) {
      ep <- .europepmc_peer_reviews(article_doi)
      if (is.null(ep)) {
        not_asked <- c(not_asked, "Europe PMC")
      } else if (nrow(ep$review)) {
        for (k in seq_len(nrow(ep$review))) {
          e <- ep$review[k, ]
          at <- if (!is.na(e$doi)) match(tolower(e$doi), docs$doi) else NA_integer_
          # without a DOI in the XML: the document of the same kind that
          # Crossref registered and that has no text yet
          if (is.na(at)) {
            same <- which(docs$review_type %in% e$review_type & !docs$key %in% texts$key)
            if (length(same)) at <- same[[1]]
          }
          if (is.na(at)) {
            docs <- dplyr::bind_rows(docs, data.frame(
              review_type = e$review_type, stage = "pre-publication", round = e$round, date = e$date,
              title = e$title, doi = tolower(e$doi),
              where = if (!is.na(e$doi)) paste0("https://doi.org/", e$doi) else
                paste0("https://europepmc.org/article/PMC/", ep$pmcid),
              source = "europepmc", key = max(c(0L, docs$key)) + 1L))
            at <- nrow(docs)
          } else {
            docs$source[at] <- paste0(docs$source[at], ", europepmc")
          }
          tk <- ep$review_text[ep$review_text$review_id %in% e$review_id, , drop = FALSE]
          if (nrow(tk)) texts <- rbind(texts, data.frame(key = docs$key[at], paragraph_id = tk$paragraph_id, text = tk$text))
        }
      }
    }

    # comments after publication, on the article itself
    pp <- if (missing(pubpeer_all)) {
      tryCatch(pubpeer_comments(article_doi), error = \(e) NULL)
    } else if (is.data.frame(pubpeer_all)) {
      pubpeer_all[tolower(pubpeer_all$doi) %in% tolower(article_doi), , drop = FALSE]
    }
    if (is.null(pp)) {
      not_asked <- c(not_asked, "PubPeer")
    } else if (nrow(pp) && "total_comments" %in% names(pp)) {
      users <- trimws(unlist(strsplit(as.character(pp$users[[1]] %||% ""), ",")))
      n_pp <- as.integer(pp$total_comments[[1]]) - ("statcheck" %in% tolower(users))
      pubpeer <- list(n = n_pp, url = if (n_pp > 0) as.character(pp[["url"]][[1]] %||% NA_character_) else NA_character_)
    } else {
      pubpeer$n <- 0L
    }
  }

  # in the order of the review: round, then date
  docs <- docs[order(docs$round, docs$date, na.last = TRUE), , drop = FALSE]
  docs$review_id <- seq_len(nrow(docs))
  docs$has_text <- docs$key %in% texts$key
  texts$review_id <- docs$review_id[match(texts$key, docs$key)]
  for (cc in setdiff(cols, names(docs))) docs[[cc]] <- rep(NA_character_, nrow(docs))
  docs <- cbind(paper_id = rep(id, nrow(docs)),
                docs[, c("review_id", cols, "has_text"), drop = FALSE])
  rownames(docs) <- NULL
  texts <- data.frame(paper_id = rep(id, nrow(texts)), review_id = texts$review_id,
                      paragraph_id = texts$paragraph_id, text = texts$text)
  list(docs = docs, texts = texts, pubpeer = pubpeer, not_asked = not_asked)
}

#' The links in sentences that say where an article's peer review can be read
#'
#' A sentence about the record of the review (its history, reports, file)
#' that holds a link; not in the reference list.
#'
#' @param p a paper object
#' @returns the links, a character vector
#' @noRd
.peer_review_sentence_links <- function(p) {
  tx <- p$text
  if (!is.data.frame(tx) || !nrow(tx) || !"text" %in% names(tx)) return(character(0))
  se <- p$section
  type <- if (is.data.frame(se) && "section_id" %in% names(tx)) {
    se$section_type[match(tx$section_id, se$section_id)]
  } else rep(NA_character_, nrow(tx))
  has <- function(pattern) grepl(pattern, tx$text, ignore.case = TRUE, perl = TRUE)
  # "peer review history", "peer review file": the record of this article.
  # Reports, comments and information count only when the sentence says where
  # they can be read: other papers write about peer review reports too
  record <- has("\\bpeer[- ]review (history|file|record)\\b")
  reports <- has(paste0(
    "\\bpeer[- ]review(ers?)?\\b[^.]{0,40}\\b(histor(y|ies)|reports?|files?|records?|comments|information)\\b|",
    "\\b(referee|reviewer)s?'? reports?\\b"))
  readable <- has(paste0("\\bavailable\\b|\\bcan be (accessed|found|read|seen|viewed)\\b|",
                         "\\bare (published |posted )?at\\b|reports?\\s*(:\\s*\\(?)?https?://"))
  hit <- which((record | (reports & readable)) & !type %in% "references")
  if (!length(hit)) return(character(0))
  u <- p$url
  linked <- if (is.data.frame(u) && nrow(u) && all(c("href", "text_id") %in% names(u))) {
    u$href[u$text_id %in% tx$text_id[hit]]
  } else character(0)
  printed <- unlist(regmatches(tx$text[hit], gregexpr("https?://[^[:space:]<>\"]+", tx$text[hit])))
  links <- unique(sub("[.,;:)]+$", "", c(linked, printed)))
  links[!is.na(links) & nzchar(links)]
}
