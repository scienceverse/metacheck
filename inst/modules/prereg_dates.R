#' Preregistration Timeline Check
#'
#' @description
#' Compare preregistration dates against reported data collection and ethics
#' approval dates to verify prospective preregistration.
#'
#' @details
#' Addresses editorial timeline screening (#571):
#'
#' 1. Reads preregistration timestamps from a preceding `prereg_check` run (via
#'    `get_prev_outputs("prereg_check", "table")`) when available, and also
#'    extracts preregistration dates reported in manuscript text.
#' 2. Extracts data collection start/end dates and ethics / IRB approval dates
#'    from manuscript text (supporting ISO `YYYY-MM-DD`, `Month DD, YYYY`,
#'    `DD Month YYYY`, and `Month YYYY` dates).
#' 3. Compares the earliest preregistration date against data collection dates
#'    (`prospective`, `retrospective_during`, `retrospective_after`,
#'    `ambiguous_same_period`, or `insufficient_dates`) and notes whether
#'    ethics approval occurred before data collection.
#'
#' @keywords method
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a list
prereg_dates <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  ids <- paper_id(paper)
  tx_all <- tryCatch(paper_table(paper, "text"), error = \(e) NULL)
  prev_prereg <- get_prev_outputs("prereg_check", "table")

  months_map <- c(
    jan = 1L, january = 1L, feb = 2L, february = 2L, mar = 3L, march = 3L,
    apr = 4L, april = 4L, may = 5L, jun = 6L, june = 6L,
    jul = 7L, july = 7L, aug = 8L, august = 8L, sep = 9L, sept = 9L, september = 9L,
    oct = 10L, october = 10L, nov = 11L, november = 11L, dec = 12L, december = 12L
  )
  month_names_rx <- paste(names(months_map), collapse = "|")

  last_day_of_month <- function(y, m) {
    nxt <- if (m == 12L) as.Date(sprintf("%04d-01-01", y + 1L)) else as.Date(sprintf("%04d-%02d-01", y, m + 1L))
    nxt - 1L
  }

  # Extract all dates in a text string as list of list(start=Date, end=Date, precision, raw, pos)
  extract_dates <- function(txt) {
    if (!nzchar(trimws(txt))) return(list())
    hits <- list()
    used <- rep(FALSE, nchar(txt))

    add_hit <- function(pos, len, d_start, d_end, prec, raw) {
      rng <- seq.int(pos, min(nchar(txt), pos + len - 1L))
      if (any(used[rng])) return(invisible(NULL))
      used[rng] <<- TRUE
      hits[[length(hits) + 1L]] <<- list(
        start = d_start, end = d_end, precision = prec, raw = raw, pos = pos
      )
    }

    # 1. ISO YYYY-MM-DD
    m1 <- gregexpr("\\b((?:19|20)\\d{2})-(0?[1-9]|1[0-2])-(0?[1-9]|[12]\\d|3[01])\\b", txt, perl = TRUE)[[1]]
    if (length(m1) >= 1L && m1[1] > 0L) {
      cs <- attr(m1, "capture.start"); cl <- attr(m1, "capture.length"); ml <- attr(m1, "match.length")
      for (k in seq_len(nrow(cs))) {
        y <- as.integer(substr(txt, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L))
        mo <- as.integer(substr(txt, cs[k, 2], cs[k, 2] + cl[k, 2] - 1L))
        da <- as.integer(substr(txt, cs[k, 3], cs[k, 3] + cl[k, 3] - 1L))
        d <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", y, mo, da)), error = \(e) as.Date(NA))
        if (!is.na(d)) add_hit(m1[k], ml[k], d, d, "day", substr(txt, m1[k], m1[k] + ml[k] - 1L))
      }
    }

    # 2. Month DD, YYYY
    rx2 <- paste0("(?i)\\b(", month_names_rx, ")\\.?\\s+(\\d{1,2})(?:st|nd|rd|th)?,?\\s+((?:19|20)\\d{2})\\b")
    m2 <- gregexpr(rx2, txt, perl = TRUE)[[1]]
    if (length(m2) >= 1L && m2[1] > 0L) {
      cs <- attr(m2, "capture.start"); cl <- attr(m2, "capture.length"); ml <- attr(m2, "match.length")
      for (k in seq_len(nrow(cs))) {
        mo <- months_map[[tolower(substr(txt, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L))]]
        da <- as.integer(substr(txt, cs[k, 2], cs[k, 2] + cl[k, 2] - 1L))
        y <- as.integer(substr(txt, cs[k, 3], cs[k, 3] + cl[k, 3] - 1L))
        d <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", y, mo, da)), error = \(e) as.Date(NA))
        if (!is.na(d)) add_hit(m2[k], ml[k], d, d, "day", substr(txt, m2[k], m2[k] + ml[k] - 1L))
      }
    }

    # 3. DD Month YYYY
    rx3 <- paste0("(?i)\\b(\\d{1,2})(?:st|nd|rd|th)?\\s+(?:of\\s+)?(", month_names_rx, ")\\.?\\s*,?\\s+((?:19|20)\\d{2})\\b")
    m3 <- gregexpr(rx3, txt, perl = TRUE)[[1]]
    if (length(m3) >= 1L && m3[1] > 0L) {
      cs <- attr(m3, "capture.start"); cl <- attr(m3, "capture.length"); ml <- attr(m3, "match.length")
      for (k in seq_len(nrow(cs))) {
        da <- as.integer(substr(txt, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L))
        mo <- months_map[[tolower(substr(txt, cs[k, 2], cs[k, 2] + cl[k, 2] - 1L))]]
        y <- as.integer(substr(txt, cs[k, 3], cs[k, 3] + cl[k, 3] - 1L))
        d <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", y, mo, da)), error = \(e) as.Date(NA))
        if (!is.na(d)) add_hit(m3[k], ml[k], d, d, "day", substr(txt, m3[k], m3[k] + ml[k] - 1L))
      }
    }

    # 4. Month YYYY
    rx4 <- paste0("(?i)\\b(", month_names_rx, ")\\.?\\s+((?:19|20)\\d{2})\\b")
    m4 <- gregexpr(rx4, txt, perl = TRUE)[[1]]
    if (length(m4) >= 1L && m4[1] > 0L) {
      cs <- attr(m4, "capture.start"); cl <- attr(m4, "capture.length"); ml <- attr(m4, "match.length")
      for (k in seq_len(nrow(cs))) {
        mo <- months_map[[tolower(substr(txt, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L))]]
        y <- as.integer(substr(txt, cs[k, 2], cs[k, 2] + cl[k, 2] - 1L))
        d_s <- tryCatch(as.Date(sprintf("%04d-%02d-01", y, mo)), error = \(e) as.Date(NA))
        d_e <- if (!is.na(d_s)) last_day_of_month(y, mo) else as.Date(NA)
        if (!is.na(d_s)) add_hit(m4[k], ml[k], d_s, d_e, "month", substr(txt, m4[k], m4[k] + ml[k] - 1L))
      }
    }

    if (length(hits)) hits <- hits[order(vapply(hits, `[[`, integer(1), "pos"))]
    hits
  }

  prereg_cue <- "(?i)\\b(?:pre-?regist(?:er(?:ed|ing)?|ration)|aspredicted|registered\\s+(?:on|at|in|via)\\s+(?:osf|aspredicted|clinicaltrials|prospero))\\b"
  data_cue <- paste0(
    "(?i)(?:\\bdata\\s+(?:were|was|collection)\\b|\\bcollected\\s+(?:between|from|in|on|during)\\b|",
    "\\bparticipants\\s+were\\s+(?:recruited|tested|sampled|enrolled)\\b|",
    "\\b(?:recruitment|data\\s+collection|testing|fieldwork)\\s+(?:took\\s+place|occurred|ran|began|started|was\\s+conducted)\\b|",
    "\\bsurvey\\s+was\\s+(?:fielded|administered|conducted)\\b)"
  )
  ethics_cue <- paste0(
    "(?i)(?:\\bethic(?:s|al)\\s+(?:approval|committee|board|clearance|review)\\b|",
    "\\b(?:IRB|institutional\\s+review\\s+board)\\b|\\bapproved\\s+by\\s+(?:the\\s+)?(?:local\\s+)?(?:ethics|irb|committee)\\b)"
  )

  rows <- list()
  sum_rows <- list()

  for (pid in ids) {
    events <- list()
    add_event <- function(ev_type, d_s, d_e, prec, src, excerpt) {
      events[[length(events) + 1L]] <<- data.frame(
        paper_id = pid,
        event_type = ev_type,
        date_start = as.character(d_s),
        date_end = as.character(d_e),
        precision = prec,
        source = src,
        excerpt = substr(trimws(excerpt), 1L, 200L),
        stringsAsFactors = FALSE
      )
    }

    # 1. Chained prereg_check dates if available
    if (is.data.frame(prev_prereg) && nrow(prev_prereg)) {
      sub <- if ("paper_id" %in% names(prev_prereg)) {
        prev_prereg[prev_prereg$paper_id == pid, , drop = FALSE]
      } else prev_prereg
      date_cols <- intersect(c("date_registered", "registered", "created", "date"), names(sub))
      for (dc in date_cols) {
        vals <- as.character(sub[[dc]])
        vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
        for (v in vals) {
          ds <- extract_dates(v)
          for (h in ds) add_event("preregistration", h$start, h$end, h$precision, "prereg_check", v)
        }
      }
    }

    # 2. Extract from manuscript text
    tx_p <- if (is.data.frame(tx_all) && nrow(tx_all)) {
      if ("paper_id" %in% names(tx_all)) tx_all[tx_all$paper_id == pid, , drop = FALSE] else tx_all
    } else NULL
    sents <- if (is.data.frame(tx_p) && nrow(tx_p) && "text" %in% names(tx_p)) {
      as.character(tx_p$text[!is.na(tx_p$text)])
    } else character(0)

    for (sent in sents) {
      ds <- extract_dates(sent)
      if (!length(ds)) next
      is_pre <- grepl(prereg_cue, sent, perl = TRUE)
      is_dat <- grepl(data_cue, sent, perl = TRUE)
      is_eth <- grepl(ethics_cue, sent, perl = TRUE)

      # If sentence mentions only one type, assign all dates in sentence to it
      n_cues <- sum(c(is_pre, is_dat, is_eth))
      if (n_cues == 0L) next
      if (n_cues == 1L) {
        ev_t <- if (is_pre) "preregistration" else if (is_dat) "data_collection" else "ethics_approval"
        if (ev_t == "data_collection" && length(ds) >= 2L) {
          add_event(ev_t, min(do.call(c, lapply(ds, `[[`, "start"))),
                    max(do.call(c, lapply(ds, `[[`, "end"))),
                    if (all(vapply(ds, `[[`, character(1), "precision") == "day")) "day" else "month",
                    "text", sent)
        } else {
          for (h in ds) add_event(ev_t, h$start, h$end, h$precision, "text", sent)
        }
      } else {
        # Mixed sentence: split on clauses (";", ", and", "while", "before", "after")
        clauses <- unlist(strsplit(sent, "(?:;|,\\s+(?:and|while|whereas|but)\\b)", perl = TRUE))
        for (cl in clauses) {
          cds <- extract_dates(cl)
          if (!length(cds)) next
          if (grepl(prereg_cue, cl, perl = TRUE)) {
            for (h in cds) add_event("preregistration", h$start, h$end, h$precision, "text", cl)
          } else if (grepl(data_cue, cl, perl = TRUE)) {
            add_event("data_collection", min(do.call(c, lapply(cds, `[[`, "start"))),
                      max(do.call(c, lapply(cds, `[[`, "end"))),
                      if (all(vapply(cds, `[[`, character(1), "precision") == "day")) "day" else "month",
                      "text", cl)
          } else if (grepl(ethics_cue, cl, perl = TRUE)) {
            for (h in cds) add_event("ethics_approval", h$start, h$end, h$precision, "text", cl)
          }
        }
      }
    }

    ev_df <- if (length(events)) dplyr::bind_rows(events) else NULL
    if (!is.null(ev_df)) rows[[length(rows) + 1L]] <- ev_df

    pre_sub <- if (!is.null(ev_df)) ev_df[ev_df$event_type == "preregistration", , drop = FALSE] else NULL
    dat_sub <- if (!is.null(ev_df)) ev_df[ev_df$event_type == "data_collection", , drop = FALSE] else NULL
    eth_sub <- if (!is.null(ev_df)) ev_df[ev_df$event_type == "ethics_approval", , drop = FALSE] else NULL

    pre_s <- if (!is.null(pre_sub) && nrow(pre_sub)) min(as.Date(pre_sub$date_start)) else as.Date(NA)
    pre_e <- if (!is.null(pre_sub) && nrow(pre_sub)) min(as.Date(pre_sub$date_end)) else as.Date(NA)
    dat_s <- if (!is.null(dat_sub) && nrow(dat_sub)) min(as.Date(dat_sub$date_start)) else as.Date(NA)
    dat_e <- if (!is.null(dat_sub) && nrow(dat_sub)) max(as.Date(dat_sub$date_end)) else as.Date(NA)
    eth_s <- if (!is.null(eth_sub) && nrow(eth_sub)) min(as.Date(eth_sub$date_start)) else as.Date(NA)

    status <- if (is.na(pre_s) || is.na(dat_s)) {
      "insufficient_dates"
    } else if (pre_e <= dat_s) {
      "prospective"
    } else if (pre_s > dat_e) {
      "retrospective_after"
    } else if (pre_s > dat_s) {
      "retrospective_during"
    } else {
      "ambiguous_same_period"
    }

    ethics_after_data <- if (!is.na(eth_s) && !is.na(dat_e)) {
      eth_s > dat_e
    } else if (!is.na(eth_s) && !is.na(dat_s)) {
      eth_s > dat_s
    } else NA

    sum_rows[[length(sum_rows) + 1L]] <- data.frame(
      paper_id = pid,
      prereg_date = if (is.na(pre_s)) NA_character_ else as.character(pre_s),
      data_collection_start = if (is.na(dat_s)) NA_character_ else as.character(dat_s),
      data_collection_end = if (is.na(dat_e)) NA_character_ else as.character(dat_e),
      ethics_date = if (is.na(eth_s)) NA_character_ else as.character(eth_s),
      timeline_status = status,
      ethics_after_data = ethics_after_data,
      stringsAsFactors = FALSE
    )
  }

  table <- if (length(rows)) {
    dplyr::bind_rows(rows)
  } else {
    data.frame(
      paper_id = character(0), event_type = character(0),
      date_start = character(0), date_end = character(0),
      precision = character(0), source = character(0), excerpt = character(0),
      stringsAsFactors = FALSE
    )
  }
  summary_table <- dplyr::bind_rows(sum_rows)

  statuses <- summary_table$timeline_status
  eth_flag <- any(summary_table$ethics_after_data %in% TRUE)

  if (any(statuses == "retrospective_after")) {
    tl <- "red"
    summary_text <- "Preregistration date is after the end of reported data collection (retrospective registration)."
  } else if (any(statuses == "retrospective_during") || eth_flag) {
    tl <- "yellow"
    bits <- character(0)
    if (any(statuses == "retrospective_during")) {
      bits <- c(bits, "preregistration date falls after the start of data collection")
    }
    if (eth_flag) {
      bits <- c(bits, "ethics approval date falls after data collection began")
    }
    summary_text <- paste0("Timeline warning: ", paste(bits, collapse = "; "), ".")
  } else if (any(statuses == "ambiguous_same_period")) {
    tl <- "yellow"
    summary_text <- "Preregistration and data collection occurred in the same month; exact day-level dates are needed to confirm prospective registration."
  } else if (any(statuses == "prospective")) {
    tl <- "green"
    summary_text <- "Preregistration date precedes reported data collection (prospective)."
  } else {
    tl <- "na"
    summary_text <- "Could not compare preregistration and data collection timelines (one or both dates were not found in the manuscript)."
  }

  report <- if (nrow(table)) {
    c(summary_text, scroll_table(table[, c("event_type", "date_start", "date_end", "precision", "source", "excerpt"), drop = FALSE], maxrows = 15))
  } else {
    summary_text
  }

  list(
    table = table,
    summary_table = summary_table,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
