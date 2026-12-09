#' Author RetractionWatch and PubPeer Screening
#'
#' @description
#' Screen the manuscript's authors (in addition to its references) for prior
#' works appearing in RetractionWatch or PubPeer, with explicit disambiguation
#' certainty flags.
#'
#' @details
#' Addresses editorial author screening (#571):
#'
#' 1. **Offline RetractionWatch table (`rw_authors`)**: if supplied as a data
#'    frame (for example, loaded from the full RetractionWatch CSV with an
#'    `Author` / `authors` column and a `doi` / `OriginalPaperDOI` column),
#'    matches manuscript authors directly against it.
#' 2. **Online work lookup (`online_lookup = TRUE`)**: queries OpenAlex for
#'    each author's prior DOIs — preferring ORCID (`match_type = "orcid"`) and
#'    falling back to name search (`match_type = "name_only"`) — excludes the
#'    manuscript's own DOI, and screens the resulting DOIs against metacheck's
#'    bundled RetractionWatch database (`rw()`) and, when `check_pubpeer = TRUE`,
#'    against PubPeer (`pubpeer_comments()`).
#'
#' **Disambiguation caveat:** Name-only matches (`match_type == "name_only"`)
#' can refer to a different researcher sharing the same name (homonym). Always
#' verify flagged records manually before taking editorial action.
#'
#' @keywords general
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#' @param rw_authors optional data frame of author-level RetractionWatch
#'   records (must contain an `author`/`authors`/`Author` column; optional
#'   `doi`/`OriginalPaperDOI`, `title`/`Title`, `notice`/`RetractionNature`/
#'   `retractionwatch`/`Reason` columns).
#' @param online_lookup logical; if `TRUE`, query OpenAlex for each author's
#'   prior DOIs and screen them against RetractionWatch (and PubPeer if
#'   `check_pubpeer = TRUE`). Defaults to `FALSE` so offline runs make no
#'   network calls.
#' @param check_pubpeer logical; if `TRUE` (default when `online_lookup = TRUE`),
#'   also check retrieved author DOIs on PubPeer.
#' @param max_works positive integer; maximum prior works per author to fetch
#'   from OpenAlex (default `50L`).
#'
#' @returns a list
author_screen <- function(paper,
                          rw_authors = NULL,
                          online_lookup = FALSE,
                          check_pubpeer = TRUE,
                          max_works = 50L) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  ids <- paper_id(paper)
  au_all <- tryCatch(paper_table(paper, "author"), error = \(e) NULL)
  info_all <- tryCatch(paper_table(paper, "info"), error = \(e) NULL)

  norm_name <- function(x) {
    x <- tolower(trimws(as.character(x)))
    x <- chartr("\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff",
                "aaaaaaceeeeiiiinoooooouuuuyy", x)
    gsub("[^a-z0-9 ]+", " ", x) |> gsub("\\s+", " ", x = _) |> trimws()
  }

  clean_orcid <- function(x) {
    if (is.null(x) || is.na(x)) return(NA_character_)
    m <- regmatches(as.character(x), regexpr("\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9X]", as.character(x), ignore.case = TRUE))
    if (length(m) && nzchar(m)) toupper(m) else NA_character_
  }

  clean_doi <- function(x) {
    if (is.null(x) || is.na(x)) return(NA_character_)
    d <- tolower(trimws(sub("^https?://(?:dx\\.)?doi\\.org/", "", as.character(x), ignore.case = TRUE)))
    if (nzchar(d)) d else NA_character_
  }

  # Fetch author works from OpenAlex
  fetch_openalex_dois <- function(display_name, orcid_id, max_n) {
    match_type <- if (!is.na(orcid_id)) "orcid" else "name_only"
    oa_author_id <- NULL
    if (is.na(orcid_id)) {
      url_a <- paste0("https://api.openalex.org/authors?search=",
                      utils::URLencode(display_name, reserved = TRUE), "&per-page=3")
      resp_a <- tryCatch({
        httr2::request(url_a) |>
          httr2::req_timeout(10) |>
          httr2::req_error(is_error = \(r) FALSE) |>
          httr2::req_perform()
      }, error = \(e) NULL)
      if (is.null(resp_a) || httr2::resp_status(resp_a) != 200L) {
        return(list(dois = character(0), titles = character(0), match_type = match_type))
      }
      body_a <- tryCatch(httr2::resp_body_json(resp_a), error = \(e) NULL)
      res_a <- body_a$results %||% list()
      target_norm <- norm_name(display_name)
      for (cand in res_a) {
        if (norm_name(cand$display_name %||% "") == target_norm) {
          oa_author_id <- cand$id
          break
        }
      }
      if (is.null(oa_author_id) && length(res_a) > 0L) oa_author_id <- res_a[[1]]$id
      if (is.null(oa_author_id)) {
        return(list(dois = character(0), titles = character(0), match_type = match_type))
      }
      short_id <- sub("^https?://openalex\\.org/", "", as.character(oa_author_id))
      filter_q <- paste0("authorships.author.id:", short_id)
    } else {
      filter_q <- paste0("authorships.author.orcid:https://orcid.org/", orcid_id)
    }

    url_w <- paste0(
      "https://api.openalex.org/works?filter=",
      utils::URLencode(filter_q, reserved = TRUE),
      "&select=doi,title&per-page=", min(200L, max(1L, as.integer(max_n)))
    )
    resp_w <- tryCatch({
      httr2::request(url_w) |>
        httr2::req_timeout(15) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform()
    }, error = \(e) NULL)
    if (is.null(resp_w) || httr2::resp_status(resp_w) != 200L) {
      return(list(dois = character(0), titles = character(0), match_type = match_type))
    }
    body_w <- tryCatch(httr2::resp_body_json(resp_w), error = \(e) NULL)
    works <- body_w$results %||% list()
    dois <- character(0)
    titles <- character(0)
    for (w in works) {
      d <- clean_doi(w$doi %||% NA_character_)
      if (!is.na(d)) {
        dois <- c(dois, d)
        titles <- c(titles, as.character(w$title %||% ""))
      }
    }
    list(dois = dois, titles = titles, match_type = match_type)
  }

  # Normalize supplied rw_authors table once
  rw_tbl <- NULL
  if (is.data.frame(rw_authors) && nrow(rw_authors) > 0L) {
    nms_low <- tolower(names(rw_authors))
    pick_col <- function(cands) {
      idx <- match(cands, nms_low)
      idx <- idx[!is.na(idx)]
      if (length(idx)) as.character(rw_authors[[idx[1]]]) else rep(NA_character_, nrow(rw_authors))
    }
    rw_tbl <- data.frame(
      authors = pick_col(c("author", "authors")),
      doi = vapply(pick_col(c("doi", "originalpaperdoi", "original_paper_doi")), clean_doi, character(1)),
      title = pick_col(c("title", "article")),
      notice = pick_col(c("notice", "retractionnature", "retractionwatch", "reason")),
      stringsAsFactors = FALSE
    )
  }

  screening_enabled <- !is.null(rw_tbl) || isTRUE(online_lookup)
  if (!screening_enabled) {
    empty_t <- data.frame(
      paper_id = character(0), author = character(0), orcid = character(0),
      source = character(0), match_type = character(0), work_doi = character(0),
      work_title = character(0), detail = character(0), stringsAsFactors = FALSE
    )
    sum_t <- data.frame(
      paper_id = ids, n_authors = rep(0L, length(ids)),
      n_flagged_authors = rep(0L, length(ids)), n_rw_hits = rep(0L, length(ids)),
      n_pubpeer_hits = rep(0L, length(ids)), n_name_only_hits = rep(0L, length(ids)),
      stringsAsFactors = FALSE
    )
    msg <- "Author screening did not run: supply `rw_authors` or set `online_lookup = TRUE` to query OpenAlex, RetractionWatch, and PubPeer."
    return(list(
      table = empty_t, summary_table = sum_t,
      na_replace = list(n_authors = 0L, n_flagged_authors = 0L, n_rw_hits = 0L, n_pubpeer_hits = 0L, n_name_only_hits = 0L),
      traffic_light = "na", summary_text = msg, report = msg
    ))
  }

  rw_db <- if (isTRUE(online_lookup)) {
    tryCatch({
      db <- rw()
      db$.doi_key <- tolower(as.character(db$doi))
      db
    }, error = \(e) NULL)
  } else NULL

  rows <- list()
  sum_rows <- list()

  for (pid in ids) {
    au_p <- if (is.data.frame(au_all) && nrow(au_all)) {
      if ("paper_id" %in% names(au_all)) au_all[au_all$paper_id == pid, , drop = FALSE] else au_all
    } else NULL

    own_doi <- NA_character_
    if (is.data.frame(info_all) && nrow(info_all) && "doi" %in% names(info_all)) {
      inf_p <- if ("paper_id" %in% names(info_all)) info_all[info_all$paper_id == pid, , drop = FALSE] else info_all
      if (nrow(inf_p)) own_doi <- clean_doi(inf_p$doi[1])
    }

    if (!is.data.frame(au_p) || !nrow(au_p)) {
      sum_rows[[length(sum_rows) + 1L]] <- data.frame(
        paper_id = pid, n_authors = 0L, n_flagged_authors = 0L,
        n_rw_hits = 0L, n_pubpeer_hits = 0L, n_name_only_hits = 0L,
        stringsAsFactors = FALSE
      )
      next
    }

    n_au <- nrow(au_p)
    fams <- if ("family" %in% names(au_p)) as.character(au_p$family) else rep(NA_character_, n_au)
    givs <- if ("given" %in% names(au_p)) as.character(au_p$given) else rep(NA_character_, n_au)
    lits <- if ("literal" %in% names(au_p)) as.character(au_p$literal) else rep(NA_character_, n_au)
    orcs <- if ("orcid" %in% names(au_p)) as.character(au_p$orcid) else rep(NA_character_, n_au)

    p_rows <- list()
    for (i in seq_len(n_au)) {
      g <- if (!is.na(givs[i])) trimws(givs[i]) else ""
      f <- if (!is.na(fams[i])) trimws(fams[i]) else ""
      l <- if (!is.na(lits[i])) trimws(lits[i]) else ""
      disp <- if (nzchar(f)) trimws(paste(g, f)) else l
      if (!nzchar(disp)) next
      disp_norm <- norm_name(disp)
      orc <- clean_orcid(orcs[i])

      # 1. Offline rw_authors match
      if (!is.null(rw_tbl)) {
        for (r in seq_len(nrow(rw_tbl))) {
          au_str <- rw_tbl$authors[r]
          if (is.na(au_str) || !nzchar(trimws(au_str))) next
          parts <- unlist(strsplit(au_str, "[;|]", perl = TRUE))
          parts_norm <- vapply(parts, norm_name, character(1))
          if (disp_norm %in% parts_norm) {
            d_hit <- rw_tbl$doi[r]
            if (!is.na(own_doi) && !is.na(d_hit) && d_hit == own_doi) next
            p_rows[[length(p_rows) + 1L]] <- data.frame(
              paper_id = pid, author = disp, orcid = orc,
              source = "retractionwatch", match_type = "name_only",
              work_doi = d_hit,
              work_title = rw_tbl$title[r] %||% NA_character_,
              detail = rw_tbl$notice[r] %||% "RetractionWatch record",
              stringsAsFactors = FALSE
            )
          }
        }
      }

      # 2. Online lookup via OpenAlex -> bundled rw() and PubPeer
      if (isTRUE(online_lookup)) {
        oa <- fetch_openalex_dois(disp, orc, max_works)
        keep <- if (!is.na(own_doi)) oa$dois != own_doi else rep(TRUE, length(oa$dois))
        dois_u <- oa$dois[keep]
        titles_u <- oa$titles[keep]
        if (length(dois_u)) {
          # RetractionWatch DOI lookup
          if (is.data.frame(rw_db) && nrow(rw_db)) {
            hits_rw <- rw_db[rw_db$.doi_key %in% dois_u, , drop = FALSE]
            if (nrow(hits_rw)) {
              for (d_k in unique(hits_rw$.doi_key)) {
                notices <- paste(unique(hits_rw$retractionwatch[hits_rw$.doi_key == d_k]), collapse = "; ")
                ti_idx <- match(d_k, dois_u)
                p_rows[[length(p_rows) + 1L]] <- data.frame(
                  paper_id = pid, author = disp, orcid = orc,
                  source = "retractionwatch", match_type = oa$match_type,
                  work_doi = d_k,
                  work_title = if (!is.na(ti_idx)) titles_u[ti_idx] else NA_character_,
                  detail = notices,
                  stringsAsFactors = FALSE
                )
              }
            }
          }
          # PubPeer DOI lookup
          if (isTRUE(check_pubpeer)) {
            pp <- tryCatch(pubpeer_comments(unique(dois_u)), error = \(e) NULL)
            if (is.data.frame(pp) && nrow(pp) && all(c("doi", "total_comments") %in% names(pp))) {
              pp_pos <- pp[!is.na(pp$total_comments) & pp$total_comments > 0, , drop = FALSE]
              for (k in seq_len(nrow(pp_pos))) {
                d_k <- clean_doi(pp_pos$doi[k])
                ti_idx <- match(d_k, dois_u)
                p_rows[[length(p_rows) + 1L]] <- data.frame(
                  paper_id = pid, author = disp, orcid = orc,
                  source = "pubpeer", match_type = oa$match_type,
                  work_doi = d_k,
                  work_title = if (!is.na(ti_idx)) titles_u[ti_idx] else NA_character_,
                  detail = sprintf("%d PubPeer comment%s", as.integer(pp_pos$total_comments[k]),
                                   plural(as.integer(pp_pos$total_comments[k]))),
                  stringsAsFactors = FALSE
                )
              }
            }
          }
        }
      }
    }

    p_df <- if (length(p_rows)) dplyr::bind_rows(p_rows) else NULL
    if (!is.null(p_df)) {
      # deduplicate (author, source, work_doi)
      key <- paste(p_df$author, p_df$source, p_df$work_doi)
      p_df <- p_df[!duplicated(key), , drop = FALSE]
      rows[[length(rows) + 1L]] <- p_df
    }

    sum_rows[[length(sum_rows) + 1L]] <- data.frame(
      paper_id = pid,
      n_authors = as.integer(n_au),
      n_flagged_authors = if (is.null(p_df)) 0L else length(unique(p_df$author)),
      n_rw_hits = if (is.null(p_df)) 0L else sum(p_df$source == "retractionwatch"),
      n_pubpeer_hits = if (is.null(p_df)) 0L else sum(p_df$source == "pubpeer"),
      n_name_only_hits = if (is.null(p_df)) 0L else sum(p_df$match_type == "name_only"),
      stringsAsFactors = FALSE
    )
  }

  table <- if (length(rows)) {
    dplyr::bind_rows(rows)
  } else {
    data.frame(
      paper_id = character(0), author = character(0), orcid = character(0),
      source = character(0), match_type = character(0), work_doi = character(0),
      work_title = character(0), detail = character(0), stringsAsFactors = FALSE
    )
  }
  summary_table <- dplyr::bind_rows(sum_rows)

  tot_au <- sum(summary_table$n_authors, na.rm = TRUE)
  tot_hits <- nrow(table)
  n_name_only <- sum(table$match_type == "name_only")

  if (tot_au == 0L) {
    tl <- "na"
    summary_text <- "No author metadata was available to screen against RetractionWatch or PubPeer."
    report <- summary_text
  } else if (tot_hits == 0L) {
    tl <- "green"
    summary_text <- sprintf(
      "Screened %d author%s: no prior RetractionWatch or PubPeer matches found.",
      tot_au, plural(tot_au)
    )
    report <- summary_text
  } else {
    tl <- "yellow"
    caveat <- if (n_name_only > 0L) {
      " Note: name-only matches may be homonyms and must be verified manually."
    } else ""
    summary_text <- sprintf(
      "Found %d RetractionWatch/PubPeer record%s across %d of %d author%s.%s",
      tot_hits, plural(tot_hits),
      length(unique(table$author)), tot_au, plural(tot_au), caveat
    )
    report <- c(
      summary_text,
      scroll_table(table[, c("author", "source", "match_type", "work_doi", "detail"), drop = FALSE], maxrows = 15)
    )
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(
      n_authors = 0L, n_flagged_authors = 0L,
      n_rw_hits = 0L, n_pubpeer_hits = 0L, n_name_only_hits = 0L
    ),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
