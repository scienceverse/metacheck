#' Peer Review
#'
#' @description
#' Find the peer review of an article: whether it is public, where it can be read, and the reviews themselves when their text is available.
#'
#' @details
#' The Peer Review module looks for the documents of an article's peer review (reviewer reports, decision letters and editors' reports, author responses) in four places:
#'
#' 1. the publisher's XML, when the paper was read from it and the publisher prints the reviews with the article (eLife, F1000, part of PLOS): these come with their text;
#' 2. Crossref, where publishers register a review as a record of its own, linked to the article (Wiley, Copernicus, the Royal Society of Chemistry, eLife, F1000, PeerJ, the Royal Society and others): what each document is, its round and date, the reviewer or editor when named, and an address; not its text (see [crossref_peer_reviews()]);
#' 3. Europe PMC's XML of the article, for an article in PubMed Central whose publisher printed the reviews, also when the paper was read from a PDF: with their text;
#' 4. the paper's own text: a sentence that says where the peer review history, reports or file can be found, with a link.
#'
#' It also asks PubPeer for comments on the article itself, as review after publication (Statcheck's automatic comments are left out).
#'
#' Crossref, Europe PMC and PubPeer are asked by the article's DOI; for a paper without a DOI only the paper itself is searched.
#'
#' A single paper's report says whether the peer review is public, lists the addresses where it can be read with the documents at each, and shows each review whose text is available in a box that folds out. For reviews on Web of Science (earlier on Publons: Wiley, the Royal Society, the Royal Society of Chemistry, SAGE, IOP and others) the address is given and the text is not shown.
#'
#' The module does not judge the paper: the traffic light is "info" when a review or a comment was found, "fail" when none was and one of these services did not answer, and "na" otherwise.
#'
#' @keywords general
#'
#' @author Daniel Lakens (\email{d.lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param lookup whether to ask Crossref, Europe PMC and PubPeer; FALSE uses only what the paper itself holds
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
#'
peer_review <- function(paper, lookup = TRUE, llm = llm_use()) {
  # nothing to check in an empty paper or list: "na"
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  ids <- paper_id(paper)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  # PubPeer takes all DOIs in one request, so it is asked once for the whole
  # list and not once per paper (each request that gets no answer waits)
  pubpeer_all <- NULL
  if (isTRUE(lookup)) {
    dois <- vapply(papers, \(p) as.character(p$info[["doi"]] %||% NA_character_)[1], character(1))
    dois <- unique(dois[!is.na(dois) & nzchar(dois)])
    if (length(dois)) pubpeer_all <- tryCatch(pubpeer_comments(dois), error = \(e) NULL)
  }
  found <- lapply(seq_along(papers), \(i) .peer_review_of(papers[[i]], ids[[i]], lookup, pubpeer_all))

  # table: one row per document ----
  table <- dplyr::bind_rows(lapply(found, `[[`, "docs"))
  texts <- dplyr::bind_rows(lapply(found, `[[`, "texts"))
  not_asked <- unique(unlist(lapply(found, `[[`, "not_asked")))
  if (length(not_asked) > 2) not_asked <- c(paste(not_asked[1:2], collapse = ", "), not_asked[-(1:2)])

  # summary_table ----
  summary_table <- dplyr::bind_rows(lapply(seq_along(found), \(i) {
    d <- found[[i]]$docs
    where <- unique(stats::na.omit(d$where))
    data.frame(
      paper_id = ids[[i]],
      peer_review_open = nrow(d) > 0,
      review_n = nrow(d),
      review_text_n = sum(d$has_text),
      peer_review_where = if (length(where)) paste(where, collapse = "; ") else NA_character_,
      pubpeer_comments = found[[i]]$pubpeer$n,
      pubpeer_url = found[[i]]$pubpeer$url)
  }))

  # traffic light ----
  any_found <- nrow(table) > 0 || any(summary_table$pubpeer_comments > 0, na.rm = TRUE)
  tl <- if (any_found) "info" else if (length(not_asked)) "fail" else "na"

  # summary_text ----
  n <- nrow(summary_table)
  n_open <- sum(summary_table$peer_review_open)
  summary_text <- if (n == 1) {
    if (n_open) {
      sprintf("The peer review of this article is public: we found %d document%s%s.", nrow(table), plural(nrow(table)),
              if (sum(table$has_text)) sprintf(", %d with %s text", sum(table$has_text),
                                              plural(sum(table$has_text), "its", "their")) else "")
    } else if (length(not_asked)) {
      sprintf("We could not ask %s, and the paper itself shows no public peer review.", paste(not_asked, collapse = " and "))
    } else if (isTRUE(lookup) && !length(dois)) {
      "The paper has no DOI, so we could not look up its peer review; the paper itself shows none."
    } else {
      "We found no public peer review for this article."
    }
  } else {
    paste0(sprintf("%d of %d papers have public peer review.", n_open, n),
           if (length(not_asked)) sprintf(
             " We could not ask %s for every paper, so reviews or comments may be missing.",
             paste(not_asked, collapse = " and ")))
  }
  pp_n <- sum(summary_table$pubpeer_comments, na.rm = TRUE)
  if (pp_n > 0) {
    summary_text <- paste(summary_text, sprintf("PubPeer has %d comment%s on %s.", pp_n, plural(pp_n),
                                                if (n == 1) "it" else "these papers"))
  }

  # report ----
  report <- NULL
  if (n == 1) {
    report <- summary_text
    if (nrow(table)) {
      # a row per address: the documents that can be read there (`table`
      # has a row per document)
      at <- ifelse(is.na(table$where), "", table$where)
      span <- function(x) {
        x <- unique(x[!is.na(x)])
        if (!length(x)) "" else if (length(x) == 1) as.character(x) else paste(min(x), "to", max(x))
      }
      shown <- do.call(rbind, lapply(unique(at), \(w) {
        d <- table[at == w, , drop = FALSE]
        data.frame(
          Documents = .peer_review_count(d$review_type),
          Round = span(d$round),
          Date = span(d$date),
          "Reviewer or editor" = paste(unique(d$reviewer[!is.na(d$reviewer)]), collapse = "; "),
          Where = if (grepl("^https?://", w)) {
            sprintf("<a href='%s' target='_blank'>%s</a>", w, sub("^https?://", "", w))
          } else w,
          check.names = FALSE)
      }))
      report <- c(report, scroll_table(shown, maxrows = 12))
      if (any(grepl("publons\\.com|webofscience\\.com", table$where))) {
        report <- c(report, paste(
          "These reviews are on Web of Science (earlier on Publons):",
          "we give their address and do not show their text."))
      }
      # each review with its text, in a box that folds out
      for (k in which(table$has_text)) {
        body <- texts$text[texts$paper_id %in% table$paper_id[k] & texts$review_id %in% table$review_id[k]]
        title <- paste0(.peer_review_label(table$review_type[k]),
                        if (!is.na(table$round[k])) sprintf(", round %d", table$round[k]) else "",
                        if (!is.na(table$reviewer[k])) sprintf(", by %s", table$reviewer[k]) else "",
                        if (!is.na(table$date[k])) sprintf(" (%s)", table$date[k]) else "")
        report <- c(report, collapse_section(body, title = title, callout = "note"))
      }
    }
    if (pp_n > 0) {
      report <- c(report, sprintf("Comments after publication: <a href='%s' target='_blank'>PubPeer</a>.",
                                  summary_table$pubpeer_url))
    }
    if (length(not_asked) && n_open) {
      report <- c(report, sprintf("We could not ask %s, so documents, their text or comments may be missing.", paste(not_asked, collapse = " and ")))
    }
  }

  # return a list ----
  list(
    table = table,
    # the paragraphs of the reviews whose text is available: paper_id,
    # review_id (as in `table`), paragraph_id and text
    review_text = texts,
    summary_table = summary_table,
    na_replace = list(peer_review_open = FALSE, review_n = 0L, review_text_n = 0L),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
