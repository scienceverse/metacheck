#' Duplicated Text and Open-Source Overlap Check
#'
#' @description
#' Detect duplicated passages within a manuscript (internal self-duplication)
#' and optionally screen distinctive phrases against Europe PMC as an
#' open-source alternative to iThenticate.
#'
#' @details
#' Addresses editorial text-overlap screening (#571):
#'
#' 1. **Internal duplication (offline, always enabled)**: compares sentences /
#'    passages of at least `min_words` words (excluding References) using
#'    overlapping word `shingle_size`-grams and flags pairs whose containment
#'    similarity (`|A ∩ B| / min(|A|, |B|)`) meets or exceeds `similarity`.
#' 2. **External open-source check (`check_online = TRUE`)**: queries the open
#'    Europe PMC REST API with up to `max_queries` distinctive phrases sampled
#'    from the manuscript, excluding any work matching the paper's own DOI or
#'    title.
#'
#' @keywords general
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#' @param min_words integer; minimum word count for a passage to be compared
#'   (default `12L`).
#' @param shingle_size integer; word n-gram size for similarity comparison
#'   (default `6L`).
#' @param similarity numeric in `(0, 1]`; containment similarity threshold for
#'   flagging internal duplicates (default `0.75`).
#' @param check_online logical; if `TRUE`, also query Europe PMC for exact
#'   external matches to sampled long phrases (default `FALSE`).
#' @param max_queries integer; maximum phrases to query on Europe PMC when
#'   `check_online = TRUE` (default `5L`).
#'
#' @returns a list
duplicate_text <- function(paper,
                           min_words = 12L,
                           shingle_size = 6L,
                           similarity = 0.75,
                           check_online = FALSE,
                           max_queries = 5L) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  min_words <- max(4L, as.integer(min_words))
  shingle_size <- max(3L, min(min_words, as.integer(shingle_size)))
  similarity <- max(0.1, min(1.0, as.numeric(similarity)))
  max_queries <- max(1L, as.integer(max_queries))

  ids <- paper_id(paper)
  tx_all <- tryCatch(paper_table(paper, "text"), error = \(e) NULL)
  sec_all <- tryCatch(paper_table(paper, "section"), error = \(e) NULL)
  info_all <- tryCatch(paper_table(paper, "info"), error = \(e) NULL)

  tokenize <- function(s) {
    s <- tolower(as.character(s))
    s <- gsub("[^a-z0-9]+", " ", s)
    w <- strsplit(trimws(s), "\\s+")[[1]]
    w[nzchar(w)]
  }

  make_shingles <- function(words, k) {
    n <- length(words)
    if (n < k) return(character(0))
    vapply(seq_len(n - k + 1L), \(i) paste(words[i:(i + k - 1L)], collapse = " "), character(1))
  }

  clean_doi <- function(x) {
    if (is.null(x) || is.na(x)) return("")
    tolower(trimws(sub("^https?://(?:dx\\.)?doi\\.org/", "", as.character(x), ignore.case = TRUE)))
  }

  rows <- list()
  sum_rows <- list()

  for (pid in ids) {
    tx_p <- if (is.data.frame(tx_all) && nrow(tx_all)) {
      if ("paper_id" %in% names(tx_all)) tx_all[tx_all$paper_id == pid, , drop = FALSE] else tx_all
    } else NULL

    # Exclude reference sections when section headers are available
    ref_sids <- character(0)
    sec_headers <- character(0)
    if (is.data.frame(sec_all) && nrow(sec_all) && all(c("section_id", "header") %in% names(sec_all))) {
      sec_p <- if ("paper_id" %in% names(sec_all)) sec_all[sec_all$paper_id == pid, , drop = FALSE] else sec_all
      is_ref <- grepl("^(?:references|bibliography|works\\s+cited)$", trimws(tolower(sec_p$header %||% "")), perl = TRUE)
      if ("section_type" %in% names(sec_p)) is_ref <- is_ref | (sec_p$section_type %in% "references")
      ref_sids <- as.character(sec_p$section_id[is_ref])
      sec_headers <- stats::setNames(as.character(sec_p$header %||% ""), as.character(sec_p$section_id))
    }

    own_doi <- ""
    own_title <- ""
    if (is.data.frame(info_all) && nrow(info_all)) {
      inf_p <- if ("paper_id" %in% names(info_all)) info_all[info_all$paper_id == pid, , drop = FALSE] else info_all
      if (nrow(inf_p)) {
        if ("doi" %in% names(inf_p)) own_doi <- clean_doi(inf_p$doi[1])
        if ("title" %in% names(inf_p) && !is.na(inf_p$title[1])) own_title <- tolower(trimws(as.character(inf_p$title[1])))
      }
    }

    passages <- list()
    if (is.data.frame(tx_p) && nrow(tx_p) && "text" %in% names(tx_p)) {
      for (idx in seq_len(nrow(tx_p))) {
        sid <- if ("section_id" %in% names(tx_p)) as.character(tx_p$section_id[idx]) else ""
        if (nzchar(sid) && sid %in% ref_sids) next
        raw <- tx_p$text[idx]
        if (is.na(raw) || !nzchar(trimws(raw))) next
        words <- tokenize(raw)
        if (length(words) < min_words) next
        sh <- unique(make_shingles(words, shingle_size))
        if (!length(sh)) next
        hdr <- if (nzchar(sid) && sid %in% names(sec_headers) && nzchar(sec_headers[[sid]])) {
          sprintf("%s (#%d)", sec_headers[[sid]], idx)
        } else {
          sprintf("passage #%d", idx)
        }
        passages[[length(passages) + 1L]] <- list(
          loc = hdr, raw = trimws(as.character(raw)), words = words, shingles = sh
        )
      }
    }

    p_rows <- list()
    n_p <- length(passages)
    if (n_p >= 2L) {
      # Inverted index from shingle -> passage indices for fast candidate lookup
      inv <- new.env(hash = TRUE, parent = emptyenv())
      for (i in seq_len(n_p)) {
        for (s in passages[[i]]$shingles) {
          inv[[s]] <- c(inv[[s]], i)
        }
      }
      checked_pairs <- new.env(hash = TRUE, parent = emptyenv())
      for (i in seq_len(n_p - 1L)) {
        cands <- unique(unlist(lapply(passages[[i]]$shingles, \(s) inv[[s]])))
        cands <- cands[cands > i]
        for (j in cands) {
          pk <- paste0(i, ":", j)
          if (!is.null(checked_pairs[[pk]])) next
          checked_pairs[[pk]] <- TRUE
          a <- passages[[i]]$shingles
          b <- passages[[j]]$shingles
          inter <- length(intersect(a, b))
          denom <- min(length(a), length(b))
          if (denom <= 0L) next
          sim <- inter / denom
          if (sim >= similarity) {
            shared_w <- length(intersect(passages[[i]]$words, passages[[j]]$words))
            p_rows[[length(p_rows) + 1L]] <- data.frame(
              paper_id = pid,
              match_type = "internal",
              source_location = passages[[i]]$loc,
              matched_location = passages[[j]]$loc,
              similarity = round(sim, 3),
              shared_words = as.integer(shared_w),
              excerpt = substr(passages[[i]]$raw, 1L, 200L),
              external_doi = NA_character_,
              external_title = NA_character_,
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }

    # Optional Europe PMC exact phrase check (open-source external overlap)
    if (isTRUE(check_online) && n_p > 0L) {
      # Sample evenly spaced passages
      pick_idx <- unique(as.integer(round(seq(1, n_p, length.out = min(n_p, max_queries)))))
      for (i in pick_idx) {
        w <- passages[[i]]$words
        q_len <- min(length(w), 12L)
        if (q_len < 8L) next
        phrase <- paste(w[seq_len(q_len)], collapse = " ")
        q_url <- paste0(
          "https://www.ebi.ac.uk/europepmc/webservices/rest/search?query=",
          utils::URLencode(paste0("\"", phrase, "\""), reserved = TRUE),
          "&format=json&pageSize=5"
        )
        resp <- tryCatch({
          httr2::request(q_url) |>
            httr2::req_timeout(12) |>
            httr2::req_error(is_error = \(r) FALSE) |>
            httr2::req_perform()
        }, error = \(e) NULL)
        if (is.null(resp) || httr2::resp_status(resp) != 200L) next
        body <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
        res_list <- body$resultList$result %||% list()
        for (hit in res_list) {
          h_doi <- clean_doi(hit$doi %||% "")
          h_title <- as.character(hit$title %||% "")
          if (nzchar(own_doi) && nzchar(h_doi) && h_doi == own_doi) next
          if (nzchar(own_title) && nzchar(h_title) && tolower(trimws(h_title)) == own_title) next
          p_rows[[length(p_rows) + 1L]] <- data.frame(
            paper_id = pid,
            match_type = "external",
            source_location = passages[[i]]$loc,
            matched_location = "Europe PMC",
            similarity = 1.0,
            shared_words = as.integer(q_len),
            excerpt = phrase,
            external_doi = if (nzchar(h_doi)) h_doi else NA_character_,
            external_title = if (nzchar(h_title)) h_title else NA_character_,
            stringsAsFactors = FALSE
          )
          break
        }
      }
    }

    p_df <- if (length(p_rows)) dplyr::bind_rows(p_rows) else NULL
    if (!is.null(p_df)) rows[[length(rows) + 1L]] <- p_df

    n_int <- if (is.null(p_df)) 0L else sum(p_df$match_type == "internal")
    n_ext <- if (is.null(p_df)) 0L else sum(p_df$match_type == "external")
    max_s <- if (is.null(p_df) || !nrow(p_df)) 0.0 else max(p_df$similarity, na.rm = TRUE)

    sum_rows[[length(sum_rows) + 1L]] <- data.frame(
      paper_id = pid,
      n_passages_checked = as.integer(n_p),
      n_internal_duplicates = as.integer(n_int),
      n_external_matches = as.integer(n_ext),
      max_similarity = as.numeric(max_s),
      stringsAsFactors = FALSE
    )
  }

  table <- if (length(rows)) {
    dplyr::bind_rows(rows)
  } else {
    data.frame(
      paper_id = character(0), match_type = character(0),
      source_location = character(0), matched_location = character(0),
      similarity = numeric(0), shared_words = integer(0),
      excerpt = character(0), external_doi = character(0), external_title = character(0),
      stringsAsFactors = FALSE
    )
  }
  summary_table <- dplyr::bind_rows(sum_rows)

  tot_p <- sum(summary_table$n_passages_checked, na.rm = TRUE)
  tot_int <- sum(summary_table$n_internal_duplicates, na.rm = TRUE)
  tot_ext <- sum(summary_table$n_external_matches, na.rm = TRUE)

  if (tot_p < 2L && !isTRUE(check_online)) {
    tl <- "na"
    summary_text <- sprintf("Fewer than 2 passages of at least %d words were available for duplication checking.", min_words)
    report <- summary_text
  } else if (tot_int == 0L && tot_ext == 0L) {
    tl <- "green"
    summary_text <- sprintf(
      "Checked %d passage%s: no duplicated text passages detected.",
      tot_p, plural(tot_p)
    )
    report <- summary_text
  } else {
    tl <- "yellow"
    bits <- character(0)
    if (tot_int > 0L) bits <- c(bits, sprintf("%d internal duplicated passage pair%s", tot_int, plural(tot_int)))
    if (tot_ext > 0L) bits <- c(bits, sprintf("%d external Europe PMC phrase match%s", tot_ext, plural(tot_ext, "", "es")))
    summary_text <- paste0("Potential text overlap detected: ", paste(bits, collapse = " and "), ".")
    report <- c(
      summary_text,
      scroll_table(table[, c("match_type", "source_location", "matched_location", "similarity", "excerpt"), drop = FALSE], maxrows = 15)
    )
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(
      n_passages_checked = 0L, n_internal_duplicates = 0L,
      n_external_matches = 0L, max_similarity = 0.0
    ),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
