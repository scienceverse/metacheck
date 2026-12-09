#' Forensic Statistical Consistency Check (GRIM, GRIMMER, DEBIT, SD Range)
#'
#' @description
#' Extract reported `(M, SD, N)` summary statistics from manuscript text and
#' test them for mathematical consistency using GRIM, GRIMMER, DEBIT, and
#' scale-range bounds.
#'
#' @details
#' Implements four classic numerical consistency tests requested for editorial
#' screening (#571):
#'
#' - **GRIM** (Brown & Heathers, 2017): tests whether a reported mean `M` is
#'   mathematically possible given integer sample size `N` and `items` per
#'   participant (applied only when `N * items <= 10^d`, where `d` is the number
#'   of decimal places of `M`). Uses tolerant `"up_or_down"` rounding bounds.
#' - **GRIMMER** (Anaya, 2016; Allard, 2018): tests whether a reported sample
#'   `SD` is mathematically possible for integer data with sum `S` and sample
#'   size `N` (integer sum-of-squares bounds, parity `sum(x^2) == sum(x) mod 2`,
#'   and minimum dispersion). Applied when `items == 1` and GRIM is testable.
#' - **DEBIT** (Heathers & Brown, 2019): tests binary (`0/1`) means and sample
#'   SDs against `sqrt(k * (N - k) / (N * (N - 1)))`. Applied when `0 <= M <= 1`
#'   and either `binary = TRUE` or the sentence describes a binary/proportion
#'   variable.
#' - **SD range**: flags impossible negative SDs and (when scale bounds
#'   `[scale_min, scale_max]` are given or stated in the sentence, e.g.,
#'   `"1-7 Likert scale"`) means outside `[min, max]` or SDs exceeding the
#'   Bhatia-Davis upper bound `sqrt((N / (N - 1)) * (max - M) * (M - min))`.
#'
#' <validation>Automated extraction from prose can occasionally pair an `M`/`SD`
#' with a study-level `N` rather than a subgroup `n`, or test continuous /
#' multi-item scores as integer items. Treat flagged inconsistencies as prompts
#' for manual verification, not proof of error.</validation>
#'
#' @keywords results
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#' @param items positive integer; number of scale items averaged per score for
#'   GRIM (default `1L`).
#' @param binary logical; if `TRUE`, apply DEBIT to every extracted tuple with
#'   `0 <= M <= 1` even without binary wording in the sentence (default `FALSE`).
#' @param scale_min optional numeric lower bound of the measurement scale for
#'   SD-range checks (default `NULL`; also auto-detected from phrases like
#'   `"1-7 scale"`).
#' @param scale_max optional numeric upper bound of the measurement scale for
#'   SD-range checks (default `NULL`).
#'
#' @returns a list
forensic_check <- function(paper,
                           items = 1L,
                           binary = FALSE,
                           scale_min = NULL,
                           scale_max = NULL) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  items <- max(1L, as.integer(items))
  ids <- paper_id(paper)
  tx_all <- tryCatch(paper_table(paper, "text"), error = \(e) NULL)

  dec_places <- function(s) {
    s <- trimws(as.character(s))
    if (!grepl("\\.", s)) return(0L)
    nchar(sub("^[^.]*\\.", "", s))
  }

  # GRIM: returns list(tested = logical, ok = logical/NA, candidate_sums = integer)
  check_grim <- function(m_val, m_dec, n_val, n_items) {
    g <- n_val * n_items
    if (is.na(m_val) || is.na(n_val) || n_val < 1L || g > 10^m_dec) {
      return(list(tested = FALSE, ok = NA, sums = integer(0)))
    }
    half <- 0.5 * 10^(-m_dec)
    eps <- 1e-12
    lo <- ceiling((m_val - half - eps) * g)
    hi <- floor((m_val + half + eps) * g)
    if (lo > hi) {
      return(list(tested = TRUE, ok = FALSE, sums = integer(0)))
    }
    ks <- seq.int(as.integer(lo), as.integer(hi))
    valid <- ks[abs(ks / g - m_val) <= half + 1e-10]
    list(tested = TRUE, ok = length(valid) > 0L, sums = valid)
  }

  # GRIMMER (Allard 2018 A-GRIMMER): integer data (items == 1)
  check_grimmer <- function(sd_val, sd_dec, n_val, grim_res, n_items) {
    if (is.na(sd_val) || is.na(n_val) || n_val < 2L || n_items != 1L || !isTRUE(grim_res$tested)) {
      return(list(tested = FALSE, ok = NA))
    }
    if (sd_val < 0) return(list(tested = TRUE, ok = FALSE))
    if (!isTRUE(grim_res$ok) || !length(grim_res$sums)) {
      return(list(tested = TRUE, ok = FALSE))
    }
    half_sd <- 0.5 * 10^(-sd_dec)
    s_lo <- max(0, sd_val - half_sd)
    s_hi <- sd_val + half_sd

    for (S in grim_res$sums) {
      q_quot <- floor(S / n_val)
      rem <- S - q_quot * n_val
      q_min <- (n_val - rem) * q_quot^2 + rem * (q_quot + 1)^2
      mean_sq_term <- (S^2) / n_val
      Q_lo <- (n_val - 1) * (s_lo^2) + mean_sq_term
      Q_hi <- (n_val - 1) * (s_hi^2) + mean_sq_term

      int_lo <- max(ceiling(Q_lo - 1e-10), q_min)
      int_hi <- floor(Q_hi + 1e-10)
      if (int_lo > int_hi) next

      # Parity requirement: Q mod 2 == S mod 2
      parity <- abs(S) %% 2L
      cand <- if ((abs(int_lo) %% 2L) == parity) int_lo else int_lo + 1
      if (cand <= int_hi) {
        # Verify at least one candidate (or endpoints) rounds to sd_val
        cand_var <- (cand - mean_sq_term) / (n_val - 1)
        if (cand_var >= -1e-12) {
          cand_sd <- sqrt(max(0, cand_var))
          if (abs(cand_sd - sd_val) <= half_sd + 1e-9) {
            return(list(tested = TRUE, ok = TRUE))
          }
        }
        # If range spans multiple parity-matching integers, check midpoint
        mid <- floor((int_lo + int_hi) / 2)
        if ((abs(mid) %% 2L) != parity) mid <- mid + 1
        if (mid >= int_lo && mid <= int_hi) {
          cand_sd <- sqrt(max(0, (mid - mean_sq_term) / (n_val - 1)))
          if (abs(cand_sd - sd_val) <= half_sd + 1e-9) {
            return(list(tested = TRUE, ok = TRUE))
          }
        }
      }
    }
    list(tested = TRUE, ok = FALSE)
  }

  # DEBIT (Heathers & Brown 2019): binary 0/1 variable
  check_debit <- function(m_val, m_dec, sd_val, sd_dec, n_val) {
    if (is.na(m_val) || is.na(sd_val) || is.na(n_val) || n_val < 2L ||
        m_val < 0 || m_val > 1 || sd_val < 0) {
      return(list(tested = FALSE, ok = NA))
    }
    half_m <- 0.5 * 10^(-m_dec)
    half_sd <- 0.5 * 10^(-sd_dec)
    k_lo <- max(0L, as.integer(ceiling((m_val - half_m - 1e-12) * n_val)))
    k_hi <- min(as.integer(n_val), as.integer(floor((m_val + half_m + 1e-12) * n_val)))
    if (k_lo > k_hi) return(list(tested = TRUE, ok = FALSE))
    for (k in seq.int(k_lo, k_hi)) {
      if (abs(k / n_val - m_val) > half_m + 1e-10) next
      sd_sample <- sqrt((k * (n_val - k)) / (n_val * (n_val - 1)))
      if (abs(sd_sample - sd_val) <= half_sd + 1e-10) {
        return(list(tested = TRUE, ok = TRUE))
      }
    }
    list(tested = TRUE, ok = FALSE)
  }

  # SD range / Bhatia-Davis bound
  check_sd_range <- function(m_val, m_dec, sd_val, sd_dec, n_val, lo, hi) {
    if (!is.na(sd_val) && sd_val < 0) {
      return(list(tested = TRUE, ok = FALSE, reason = "Negative SD is mathematically impossible"))
    }
    if (is.null(lo) || is.null(hi) || is.na(lo) || is.na(hi) || hi <= lo) {
      return(list(tested = FALSE, ok = NA, reason = ""))
    }
    half_m <- 0.5 * 10^(-m_dec)
    if (!is.na(m_val) && (m_val + half_m < lo - 1e-10 || m_val - half_m > hi + 1e-10)) {
      return(list(tested = TRUE, ok = FALSE,
                  reason = sprintf("Mean %.4g lies outside [%g, %g] scale", m_val, lo, hi)))
    }
    if (is.na(sd_val)) return(list(tested = FALSE, ok = NA, reason = ""))
    half_sd <- 0.5 * 10^(-sd_dec)
    # Maximize (hi - m)(m - lo) over [m_val - half_m, m_val + half_m] clipped to [lo, hi]
    m_lo <- max(lo, min(hi, m_val - half_m))
    m_hi <- max(lo, min(hi, m_val + half_m))
    mid <- (lo + hi) / 2
    m_star <- if (m_lo <= mid && mid <= m_hi) mid else if (abs(m_lo - mid) < abs(m_hi - mid)) m_lo else m_hi
    n_factor <- if (!is.na(n_val) && n_val >= 2L) n_val / (n_val - 1) else 1
    sd_max <- sqrt(max(0, n_factor * (hi - m_star) * (m_star - lo)))
    if (sd_val - half_sd > sd_max + 1e-9) {
      return(list(
        tested = TRUE, ok = FALSE,
        reason = sprintf("SD exceeds maximum possible (%.3f) for [%g, %g] scale", sd_max, lo, hi)
      ))
    }
    list(tested = TRUE, ok = TRUE, reason = "")
  }

  binary_cue_rx <- paste0(
    "(?i)\\b(?:binary|dichotomous|proportion|dummy|coded\\s+0|0\\s*/\\s*1|0\\s+(?:or|and)\\s+1|",
    "yes\\s*/\\s*no|pass\\s*/\\s*fail|female|male|gender|sex|accuracy|correct(?:ness)?|error\\s+rate|hit\\s+rate)\\b"
  )
  scale_rx <- "(?i)\\b(-?\\d+)\\s*(?:to|[-–—])\\s*(-?\\d+)\\s*(?:point\\s+|[-–—]\\s*point\\s+)?(?:likert\\s+|rating\\s+)?scale\\b"

  # Extract (M, SD, N) tuples from a single sentence
  extract_tuples <- function(sent) {
    out <- list()
    if (!nzchar(trimws(sent))) return(out)

    # Pattern A: M = x, SD = y (optional N nearby)
    rx_msd <- paste0(
      "(?i)(?:\\bM\\b|\\bmean\\b)\\s*=\\s*(-?\\d+(?:\\.\\d+)?)",
      "[^.;\\n]{0,30}?(?:\\bSD\\b|\\bs\\.d\\.\\b)\\s*=\\s*(-?\\d+(?:\\.\\d+)?)"
    )
    # Pattern B: mean (SD) = x (y) or x ± y
    rx_pm <- "(?i)(-?\\d+\\.\\d+)\\s*(?:\u00b1|\\+/-)\\s*(-?\\d+\\.\\d+)"

    # Helper to find nearest integer N / n = <int> in sentence
    n_matches <- gregexpr("(?i)\\b[Nn]\\s*=\\s*(\\d+)\\b", sent, perl = TRUE)[[1]]
    n_vals <- integer(0)
    n_pos <- integer(0)
    if (length(n_matches) >= 1L && n_matches[1] > 0L) {
      mlen <- attr(n_matches, "match.length")
      for (j in seq_along(n_matches)) {
        chunk <- substr(sent, n_matches[j], n_matches[j] + mlen[j] - 1L)
        val <- suppressWarnings(as.integer(sub("(?i)^[Nn]\\s*=\\s*", "", chunk, perl = TRUE)))
        if (!is.na(val) && val >= 2L) {
          n_vals <- c(n_vals, val)
          n_pos <- c(n_pos, as.integer(n_matches[j]))
        }
      }
    }
    nearest_n <- function(pos) {
      if (!length(n_vals)) return(NA_integer_)
      # Prefer an N immediately following within 40 chars, else nearest in sentence
      after <- which(n_pos >= pos & (n_pos - pos) <= 60L)
      if (length(after)) return(n_vals[after[1]])
      n_vals[which.min(abs(n_pos - pos))]
    }

    # Run Pattern A
    m_a <- gregexpr(rx_msd, sent, perl = TRUE)[[1]]
    if (length(m_a) >= 1L && m_a[1] > 0L) {
      cs <- attr(m_a, "capture.start")
      cl <- attr(m_a, "capture.length")
      for (k in seq_len(nrow(cs))) {
        m_s <- substr(sent, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L)
        sd_s <- substr(sent, cs[k, 2], cs[k, 2] + cl[k, 2] - 1L)
        out[[length(out) + 1L]] <- list(
          m_str = m_s, sd_str = sd_s, n = nearest_n(as.integer(m_a[k]))
        )
      }
    }

    # Run Pattern B if Pattern A found nothing
    if (!length(out)) {
      m_b <- gregexpr(rx_pm, sent, perl = TRUE)[[1]]
      if (length(m_b) >= 1L && m_b[1] > 0L) {
        cs <- attr(m_b, "capture.start")
        cl <- attr(m_b, "capture.length")
        for (k in seq_len(nrow(cs))) {
          m_s <- substr(sent, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L)
          sd_s <- substr(sent, cs[k, 2], cs[k, 2] + cl[k, 2] - 1L)
          out[[length(out) + 1L]] <- list(
            m_str = m_s, sd_str = sd_s, n = nearest_n(as.integer(m_b[k]))
          )
        }
      }
    }

    # Pattern C: M = x with N = n (without SD) if neither A nor B matched
    if (!length(out) && length(n_vals)) {
      rx_m <- "(?i)(?:\\bM\\b|\\bmean\\b)\\s*=\\s*(-?\\d+\\.\\d+)"
      m_c <- gregexpr(rx_m, sent, perl = TRUE)[[1]]
      if (length(m_c) >= 1L && m_c[1] > 0L) {
        cs <- attr(m_c, "capture.start")
        cl <- attr(m_c, "capture.length")
        for (k in seq_len(nrow(cs))) {
          m_s <- substr(sent, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L)
          out[[length(out) + 1L]] <- list(
            m_str = m_s, sd_str = NA_character_, n = nearest_n(as.integer(m_c[k]))
          )
        }
      }
    }
    out
  }

  rows <- list()
  sum_rows <- list()

  for (pid in ids) {
    tx_p <- if (is.data.frame(tx_all) && nrow(tx_all)) {
      if ("paper_id" %in% names(tx_all)) tx_all[tx_all$paper_id == pid, , drop = FALSE] else tx_all
    } else NULL
    sents <- if (is.data.frame(tx_p) && nrow(tx_p) && "text" %in% names(tx_p)) {
      as.character(tx_p$text[!is.na(tx_p$text)])
    } else character(0)

    p_rows <- list()
    for (sent in sents) {
      tups <- extract_tuples(sent)
      if (!length(tups)) next

      # Detect scale bounds from sentence unless overridden
      lo <- scale_min
      hi <- scale_max
      if (is.null(lo) || is.null(hi)) {
        ms <- regexec(scale_rx, sent, perl = TRUE)
        rm_s <- regmatches(sent, ms)[[1]]
        if (length(rm_s) >= 3L) {
          lo_d <- suppressWarnings(as.numeric(rm_s[2]))
          hi_d <- suppressWarnings(as.numeric(rm_s[3]))
          if (!is.na(lo_d) && !is.na(hi_d) && hi_d > lo_d) {
            lo <- lo %||% lo_d
            hi <- hi %||% hi_d
          }
        }
      }
      is_bin_sent <- isTRUE(binary) || grepl(binary_cue_rx, sent, perl = TRUE)

      for (tp in tups) {
        m_val <- suppressWarnings(as.numeric(tp$m_str))
        m_dec <- dec_places(tp$m_str)
        sd_val <- if (!is.na(tp$sd_str)) suppressWarnings(as.numeric(tp$sd_str)) else NA_real_
        sd_dec <- if (!is.na(tp$sd_str)) dec_places(tp$sd_str) else NA_integer_
        n_val <- tp$n

        g_res <- check_grim(m_val, m_dec, n_val, items)
        gr_res <- check_grimmer(sd_val, sd_dec, n_val, g_res, items)
        db_res <- if (is_bin_sent && !is.na(m_val) && m_val >= 0 && m_val <= 1 && !is.na(sd_val)) {
          check_debit(m_val, m_dec, sd_val, sd_dec, n_val)
        } else {
          list(tested = FALSE, ok = NA)
        }
        sr_res <- check_sd_range(m_val, m_dec, sd_val, sd_dec, n_val, lo, hi)

        # Skip tuples where zero tests could run
        if (!isTRUE(g_res$tested) && !isTRUE(gr_res$tested) &&
            !isTRUE(db_res$tested) && !isTRUE(sr_res$tested)) {
          next
        }

        notes <- character(0)
        if (isFALSE(g_res$ok)) notes <- c(notes, "GRIM inconsistency")
        if (isFALSE(gr_res$ok)) notes <- c(notes, "GRIMMER inconsistency")
        if (isFALSE(db_res$ok)) notes <- c(notes, "DEBIT inconsistency")
        if (isFALSE(sr_res$ok)) notes <- c(notes, sr_res$reason)
        any_inc <- length(notes) > 0L

        p_rows[[length(p_rows) + 1L]] <- data.frame(
          paper_id = pid,
          mean = m_val,
          sd = sd_val,
          n = n_val,
          mean_dec = as.integer(m_dec),
          sd_dec = as.integer(sd_dec),
          grim = g_res$ok,
          grimmer = gr_res$ok,
          debit = db_res$ok,
          sd_range = sr_res$ok,
          any_inconsistency = any_inc,
          note = if (any_inc) paste(notes, collapse = "; ") else "Consistent",
          sentence = substr(trimws(sent), 1L, 200L),
          stringsAsFactors = FALSE
        )
      }
    }

    p_df <- if (length(p_rows)) dplyr::bind_rows(p_rows) else NULL
    if (!is.null(p_df)) rows[[length(rows) + 1L]] <- p_df

    n_tup <- if (is.null(p_df)) 0L else nrow(p_df)
    sum_rows[[length(sum_rows) + 1L]] <- data.frame(
      paper_id = pid,
      n_tuples = as.integer(n_tup),
      n_grim_tested = if (n_tup) sum(!is.na(p_df$grim)) else 0L,
      n_grim_failed = if (n_tup) sum(p_df$grim %in% FALSE) else 0L,
      n_grimmer_tested = if (n_tup) sum(!is.na(p_df$grimmer)) else 0L,
      n_grimmer_failed = if (n_tup) sum(p_df$grimmer %in% FALSE) else 0L,
      n_debit_tested = if (n_tup) sum(!is.na(p_df$debit)) else 0L,
      n_debit_failed = if (n_tup) sum(p_df$debit %in% FALSE) else 0L,
      n_sd_range_failed = if (n_tup) sum(p_df$sd_range %in% FALSE) else 0L,
      n_inconsistent = if (n_tup) sum(p_df$any_inconsistency %in% TRUE) else 0L,
      stringsAsFactors = FALSE
    )
  }

  table <- if (length(rows)) {
    dplyr::bind_rows(rows)
  } else {
    data.frame(
      paper_id = character(0), mean = numeric(0), sd = numeric(0), n = integer(0),
      mean_dec = integer(0), sd_dec = integer(0),
      grim = logical(0), grimmer = logical(0), debit = logical(0), sd_range = logical(0),
      any_inconsistency = logical(0), note = character(0), sentence = character(0),
      stringsAsFactors = FALSE
    )
  }
  summary_table <- dplyr::bind_rows(sum_rows)

  n_tot <- nrow(table)
  n_inc <- sum(table$any_inconsistency %in% TRUE)

  if (n_tot == 0L) {
    tl <- "na"
    summary_text <- "No testable (M, SD, N) summary statistics were extracted for GRIM, GRIMMER, DEBIT, or SD-range checks."
    report <- summary_text
  } else if (n_inc == 0L) {
    tl <- "green"
    summary_text <- sprintf(
      "All %d testable summary statistic%s passed forensic consistency checks (GRIM/GRIMMER/DEBIT/SD range).",
      n_tot, plural(n_tot)
    )
    report <- c(summary_text, scroll_table(table[, c("mean", "sd", "n", "grim", "grimmer", "debit", "sd_range", "note"), drop = FALSE], maxrows = 15))
  } else {
    tl <- "yellow"
    summary_text <- sprintf(
      "%d of %d testable summary statistic%s showed potential numerical inconsistencies (verify sample sizes and item counts manually).",
      n_inc, n_tot, plural(n_tot)
    )
    flagged <- table[table$any_inconsistency %in% TRUE, , drop = FALSE]
    report <- c(
      summary_text,
      scroll_table(flagged[, c("mean", "sd", "n", "grim", "grimmer", "debit", "sd_range", "note", "sentence"), drop = FALSE], maxrows = 15)
    )
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(
      n_tuples = 0L, n_grim_tested = 0L, n_grim_failed = 0L,
      n_grimmer_tested = 0L, n_grimmer_failed = 0L,
      n_debit_tested = 0L, n_debit_failed = 0L,
      n_sd_range_failed = 0L, n_inconsistent = 0L
    ),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
