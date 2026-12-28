#' Effect Sizes in t-tests and F-tests
#'
#' @description
#' The Effect Size module checks if effect sizes are correctly reported in t-tests and F-tests.
#'
#' @details
#' The Effect Size check searches for regular expressions that match typical ways in which effect sizes are reported. It subsequently checks different ways in which Cohen's d, g, and ηp2 can be computed against the reported value, and the R² of a regression model against its F test. Omega squared (ω2, ωp2) is found but not checked, because it depends on the total sample size. Eta-squared that is not partial, Cohen's f, r, b and β are also found but not checked. An effect size is found only when it is in the same sentence as the test. R² (or "42% of the variance") counts as the effect size of an F test only, not of a t test in the same sentence; an adjusted R² or a change in R² ("an additional 5% of the variance") is not checked, and neither is a percentage of the variance when it is not clear which of several F tests it belongs to. An R² that fits as an adjusted R² counts as a match. An effect size belongs to the test it stands next to, after it ("t(20) = 2.3, p = .03, d = 0.5") or before it ("b = 0.19, SE = 0.06, t(166) = 3.29"). Between two tests, it is of the one that no words separate from it, or of the first one when each test of the sentence is followed by an effect size. In a row of tests, η², ω² and Cohen's f go to the F tests and d and g to the t tests, as many effect sizes as tests go by their order, and one for all of them ("all ds < 0.20") counts for each. A test without an effect size next to it is listed as having none, and one that words separate from every test counts only for a test that has no other. Partial eta-squared that does not fit an F test with a whole first and a decimal second number of degrees of freedom is not called a mismatch, because Welch's ANOVA and mixed models do not follow the formula. An effect size given as a bound ("ηp² < .05") matches when a value computed from the test is on its side of the bound. Partial eta-squared is also read when it is written with a letter that looks like η (ƞ, Ƞ, ɳ) or as "np2" or "n2p". Degrees of freedom are also read as a subscript ("F1,97 = 7.80, p = .006") or after the value ("F = 11.12, df = 1/87, p = .001"), and a t that is a time ("t = 30 min") is no test. If effect sizes are missing, or might be incorrect, the module provides a warning. The module was validated on APA reported statistical tests, and might miss effect sizes that were reported in other reporting styles. It was validated by the Metacheck team on papers published in Psychological Science.
#'
#' This module only checks statistical results reported in the running text of the manuscript. It cannot (yet) process statistics reported only in tables.
#'
#' <validation>In a sample of 161 papers with 1469 tests, this module correctly detected 1106 reported effect sizes (true positives) and correctly identified 295 cases where no effect size was present (true negatives). However, it missed 23 that were reported (false negatives), and incorrectly identified 45 effect sizes when none were reported (false positives). Among all instances detected by the module, 96% were true cases (positive predictive value). In a validation against 221 reported Cohen's d effect sizes, it correctly indicated coherence in 218 cases (99%). In a validation against 485 partial eta-squared effect sizes, it correctly indicated coherence in 480 (99%) </validation>
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
stat_effect_size <- function(paper, llm = llm_use()) {
  # paper <- psychsci[[9]] # to test

  parse_t_stats <- function(test_text) {
    if (is.na(test_text) || !nzchar(test_text)) {
      return(data.frame(match_text = character(0), t_value = numeric(0), df = numeric(0)))
    }

    patt <- "\\bt\\s*\\(\\s*([0-9]+(?:\\.[0-9]+)?)\\s*\\)\\s*=\\s*([-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][-+]?\\d+)?)"
    m <- gregexpr(patt, test_text, perl = TRUE)
    hits <- regmatches(test_text, m)[[1]]
    if (length(hits) == 0) {
      return(data.frame(match_text = character(0), t_value = numeric(0), df = numeric(0)))
    }

    vals <- lapply(hits, function(x) {
      mm <- regexec(patt, x, perl = TRUE)
      g <- regmatches(x, mm)[[1]]
      data.frame(
        match_text = g[1],
        t_value = as.numeric(g[3]),
        df = as.numeric(g[2])
      )
    })

    dplyr::bind_rows(vals)
  }

  parse_d_stats <- function(es_text) {
    if (is.na(es_text) || !nzchar(es_text)) {
      return(data.frame(label = character(0), d_value = numeric(0), d_text = character(0)))
    }

    patt <- paste0(
      "(?i)\\b",
      "(hedge(?:'|’)?s\\s+g[\\s_]*(?:av|z|rm|s)?|cohen(?:'|’)?s\\s+d[\\s_]*[zs]|cohen(?:'|’)?s\\s+d|",
      "d[\\s_]*[zs]|d|g[\\s_]*(?:av|z|rm|s)?)",
      "\\b\\s*([=≈<>≤≥]{1,3})\\s*",
      "([-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][-+]?\\d+)?)"
    )
    m <- gregexpr(patt, es_text, perl = TRUE)
    hits <- regmatches(es_text, m)[[1]]
    if (length(hits) == 0) {
      return(data.frame(label = character(0), d_value = numeric(0), d_text = character(0)))
    }

    vals <- lapply(hits, function(x) {
      mm <- regexec(patt, x, perl = TRUE)
      g <- regmatches(x, mm)[[1]]
      data.frame(
        label = tolower(trimws(g[2])),
        comp = g[3],
        d_value = as.numeric(g[4]),
        d_text = x
      )
    })

    out <- dplyr::bind_rows(vals)
    out$label <- gsub("\\s+", " ", out$label)
    out
  }

  parse_f_stats <- function(test_text) {
    if (is.na(test_text) || !nzchar(test_text)) {
      return(data.frame(match_text = character(0), f_value = numeric(0), df1 = numeric(0), df2 = numeric(0)))
    }

    patt <- "\\bF\\s*\\(\\s*([0-9]+(?:\\.[0-9]+)?)\\s*,\\s*([0-9]+(?:\\.[0-9]+)?)\\s*\\)\\s*=\\s*([-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][-+]?\\d+)?)"
    m <- gregexpr(patt, test_text, perl = TRUE)
    hits <- regmatches(test_text, m)[[1]]
    if (length(hits) == 0) {
      return(data.frame(match_text = character(0), f_value = numeric(0), df1 = numeric(0), df2 = numeric(0)))
    }

    vals <- lapply(hits, function(x) {
      mm <- regexec(patt, x, perl = TRUE)
      g <- regmatches(x, mm)[[1]]
      data.frame(
        match_text = g[1],
        f_value = as.numeric(g[4]),
        df1 = as.numeric(g[2]),
        df2 = as.numeric(g[3])
      )
    })

    dplyr::bind_rows(vals)
  }

  parse_eta_stats <- function(es_text) {
    if (is.na(es_text) || !nzchar(es_text)) {
      return(data.frame(label = character(0), eta_value = numeric(0), eta_text = character(0)))
    }

    parts <- trimws(strsplit(es_text, "\\s*;\\s*", perl = TRUE)[[1]])
    if (length(parts) == 0) {
      return(data.frame(label = character(0), eta_value = numeric(0), eta_text = character(0)))
    }

    patt <- paste0(
      "(?i)^\\s*",
      "([^=≈<>≤≥;]+?)",
      "\\s*([=≈<>≤≥]{1,3})\\s*",
      "([-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][-+]?\\d+)?)",
      "(%?)\\s*$"
    )

    vals <- lapply(parts, function(x) {
      mm <- regexec(patt, x, perl = TRUE)
      g <- regmatches(x, mm)[[1]]
      if (length(g) == 0) {
        return(NULL)
      }
      raw_label <- tolower(trimws(g[2]))
      raw_label <- gsub("\\s+", "", raw_label)
      raw_label <- gsub("²", "2", raw_label)
      label <- if (grepl("^ξ|^bf", raw_label)) {
        "non_checkable"
      } else if (grepl("^f2?$", es_name(raw_label))) {
        "cohens_f"
      } else if (grepl("ω", raw_label) || grepl("omega", raw_label)) {
        # Omega squared (partial or not) depends on the total sample size N which cannot yet be recovered. 
        "non_checkable"
      } else if (es_name(raw_label) %in% c("r2", "varianceexplained")) {
        # R-squared of a regression model, checked against its F test (#748);
        # an adjusted R-squared or a change in R-squared is not checkable
        "r_squared"
      } else if (grepl("beta|theta|zeta", raw_label) ||
                 !(grepl("\u03b7", raw_label) || grepl("eta", raw_label))) {
        # only eta labels are eta-squared: d, r, beta or R2 next to an F-test
        # was called eta-squared (U126)
        "non_checkable"
      } else if (grepl("partial", raw_label) || grepl("p", raw_label)) {
        "partial_eta_squared"
      } else {
        "eta_squared"
      }
      data.frame(
        label = label,
        comp = g[3],
        eta_value = as.numeric(g[4]) / ifelse(g[5] == "%", 100, 1),
        eta_text = x
      )
    })

    dplyr::bind_rows(vals)
  }

  # A bound ("all ds < 0.20") next to an exact effect size is mostly that of
  # other tests
  exact_first <- function(stats) {
    exact <- !grepl("[<>≤≥]", stats$comp)
    if (any(exact)) stats[exact, , drop = FALSE] else stats
  }

  # Does a reported effect size fit an implied one between `lo` and `hi`? A
  # bound fits when a value between them is on its side.
  fits <- function(comp, value, lo, hi = lo, tol) {
    any(ifelse(grepl("[<≤]", comp), lo <= value + tol,
               ifelse(grepl("[>≥]", comp), hi >= value - tol,
                      value >= lo - tol & value <= hi + tol)))
  }

  # tol = 0.01 rationale: for 2dp reporting, rounding of reported d contributes ±0.005 and
  # propagated rounding of t (dd/dt = d/t) adds at most ~0.003 at small n — combined max ~0.008.
  classify_d_coherence <- function(test, test_text, es_text, tol = 0.01) {
    out <- list(
      d_reported = NA_character_,
      d_reported_text = NA_character_,
      t_value = NA_character_,
      df = NA_character_,
      d_implied_paired_dz = NA_character_,
      d_implied_paired_drm_r05 = NA_character_,
      d_implied_indep_equal_n = NA_character_,
      d_implied_indep_unequal_min = NA_character_,
      d_implied_indep_unequal_max = NA_character_,
      d_implied_paired_gz = NA_character_,
      d_implied_indep_equal_n_g = NA_character_,
      d_implied_n = NA_character_,
      d_coherence = NA_character_,
      d_coherence_assumption = NA_character_,
      d_coherence_note = NA_character_
    )

    if (is.na(test) || test != "t-test") {
      return(out)
    }

    t_stats <- parse_t_stats(test_text)

    if (nrow(t_stats) == 0) {
      out$d_coherence <- "indeterminate"
      out$d_coherence_assumption <- "none"
      out$d_coherence_note <- "No parseable t(df)=value found."
      return(out)
    }

    d_stats <- exact_first(parse_d_stats(es_text))
    if (nrow(d_stats) == 0) {
      out$d_coherence <- "indeterminate"
      out$d_coherence_assumption <- "none"
      out$d_coherence_note <- "No parseable d effect size found."
      return(out)
    }

    t_value <- t_stats$t_value[1]
    df <- t_stats$df[1]
    out$t_value <- as.character(t_value)
    out$df <- as.character(df)

    if (is.na(df)) {
      out$d_coherence <- "indeterminate"
      out$d_coherence_assumption <- "none"
      out$d_coherence_note <- "Missing df for t-test."
      return(out)
    }

    if (abs(df - round(df)) > 1e-8) {
      out$d_coherence <- "indeterminate"
      out$d_coherence_assumption <- "none"
      out$d_coherence_note <- "Non-integer df, as in Welch's t-test (unequal variances) or a mixed-effects model; sample sizes cannot be determined."
      return(out)
    }

    abs_t <- abs(t_value)

    # Paired-samples dz
    d_paired_dz <- abs_t / sqrt(df + 1)

    # Paired-samples drm assuming r = 0.5 (and then equal to dz)
    r_assumed <- 0.5
    d_paired_drm <- d_paired_dz * sqrt(2 * (1 - r_assumed))

    # Independent-samples equal-n
    d_equal <- 2 * abs_t / sqrt(df + 2)

    out$d_implied_paired_dz <- as.character(d_paired_dz)
    out$d_implied_paired_drm_r05 <- as.character(d_paired_drm)
    out$d_implied_indep_equal_n <- as.character(d_equal)
    # Hedges' small-sample correction, J = 1 - 3 / (4 df - 1): Hedges' g_z for a
    # paired design (dz times J), g_s for independent groups (#695, point 10:
    # mp2018895 reported dz = .85, the corrected value, and got "no match")
    hedges_j <- if (is.finite(df) && df > 1) 1 - 3 / (4 * df - 1) else NA_real_
    g_paired_z <- d_paired_dz * hedges_j
    g_equal <- d_equal * hedges_j
    out$d_implied_paired_gz <- as.character(g_paired_z)
    out$d_implied_indep_equal_n_g <- as.character(g_equal)

    n_total <- df + 2
    use_unequal <- is.finite(n_total) && abs(n_total - round(n_total)) < 1e-8 && n_total >= 4
    d_unequal_min <- NA_real_
    d_unequal_max <- NA_real_
    if (use_unequal) {
      n_total <- as.integer(round(n_total))
      n1 <- 2:(n_total - 2)
      n2 <- n_total - n1
      d_vals <- abs_t * sqrt(1 / n1 + 1 / n2)
      d_unequal_min <- min(d_vals)
      d_unequal_max <- max(d_vals)
      out$d_implied_indep_unequal_min <- as.character(d_unequal_min)
      out$d_implied_indep_unequal_max <- as.character(d_unequal_max)
    }

    d_stats$abs_d <- abs(d_stats$d_value)
    out$d_reported <- as.character(d_stats$d_value[1])
    out$d_reported_text <- d_stats$d_text[1]

    # without the sign, "d < -0.80" is a d above 0.80
    d_comp <- ifelse(d_stats$d_value < 0, chartr("<>≤≥", "><≥≤", d_stats$comp), d_stats$comp)
    d_fits <- function(lo, hi = lo) fits(d_comp, d_stats$abs_d, lo, hi, tol)
    paired_match <- d_fits(d_paired_dz)
    equal_match <- d_fits(d_equal)
    unequal_match <- use_unequal && d_fits(d_unequal_min, d_unequal_max)
    # the same with Hedges' correction, tried after the uncorrected d
    paired_g_match <- !is.na(hedges_j) && d_fits(g_paired_z)
    equal_g_match <- !is.na(hedges_j) && d_fits(g_equal)
    unequal_g_match <- use_unequal && !is.na(hedges_j) &&
      d_fits(d_unequal_min * hedges_j, d_unequal_max * hedges_j)

    # two groups as equal as an odd total allows
    n_equal <- if (df %% 2 == 0) sprintf("n1 = n2 = %s", format((df + 2) / 2)) else
      sprintf("n1 = %s, n2 = %s", format((df + 1) / 2), format((df + 3) / 2))

    if (paired_match) {
      # Within-subjects design: n = df + 1. This is obvious from the df, so it
      # is recorded but not spelled out in the note.
      out$d_coherence <- "match_under_assumptions"
      out$d_coherence_assumption <- "paired_dz"
      out$d_implied_n <- sprintf("n = %d", as.integer(df + 1))
      out$d_coherence_note <- "Match under paired-samples dz assumption."
    } else if (equal_match) {
      # Two equal-sized independent groups: N = df + 2, so n1 = n2 = (df + 2) / 2.
      out$d_coherence <- "match_under_assumptions"
      out$d_coherence_assumption <- "independent_equal_n"
      out$d_implied_n <- sprintf("%s, N = %s", n_equal, format(df + 2))
      out$d_coherence_note <- sprintf(
        "Match under independent-samples equal-n assumption (%s).", out$d_implied_n)
    } else if (unequal_match) {
      # Report the single group-size split whose implied d is closest to the
      # reported d, so users can manually check the assumed sample sizes.
      out$d_coherence <- "match_under_assumptions"
      out$d_coherence_assumption <- "independent_unequal_n_range"
      matched_d <- d_stats$abs_d[
        d_stats$abs_d >= (d_unequal_min - tol) & d_stats$abs_d <= (d_unequal_max + tol)
      ][1]
      best <- which.min(abs(d_vals - matched_d))
      out$d_implied_n <- sprintf("n1 = %d, n2 = %d, N = %d", n1[best], n2[best], n_total)
      out$d_coherence_note <- sprintf(
        "Match under independent-samples unequal-n range assumption (closest split n1 = %d, n2 = %d, N = %d).",
        n1[best], n2[best], n_total
      )
    } else if (paired_g_match) {
      out$d_coherence <- "match_under_assumptions"
      out$d_coherence_assumption <- "paired_gz"
      out$d_implied_n <- sprintf("n = %d", as.integer(df + 1))
      out$d_coherence_note <- "Match under paired-samples Hedges' g_z (dz with the small-sample correction)."
    } else if (equal_g_match) {
      out$d_coherence <- "match_under_assumptions"
      out$d_coherence_assumption <- "independent_equal_n_g"
      out$d_implied_n <- sprintf("%s, N = %s", n_equal, format(df + 2))
      out$d_coherence_note <- sprintf(
        "Match under independent-samples Hedges' g_s, equal n (d with the small-sample correction; %s).",
        n_equal)
    } else if (unequal_g_match) {
      out$d_coherence <- "match_under_assumptions"
      out$d_coherence_assumption <- "independent_unequal_n_range_g"
      out$d_coherence_note <- "Match under independent-samples Hedges' g_s, unequal n range (d with the small-sample correction)."
    } else if ({
      # parse_d_stats()'s "Hedges(?:'|’)?s..." alternative only matches
      # when an apostrophe follows "Hedges" -- without one ("Hedges g av",
      # as GROBID sometimes drops it along with the subscript), the engine
      # falls through to the plain "g ..." alternative instead, but by then
      # the whole "Hedges g av" phrase has already been captured as label
      # (the first alternative's "hedge.{0,3}s\s+g..." still matches it as
      # one unit). Strip a leading Hedges'/Cohen's word either way before
      # checking the shape, so both forms are recognized consistently.
      g_label <- sub("^(hedge.{0,3}s|cohen.{0,2}s)\\s+", "", d_stats$label[1], ignore.case = TRUE, perl = TRUE)
      # Only an EXPLICITLY subscripted g (g_av/g_z/g_rm/gs), not bare "g":
      # unsubscripted "Hedges' g" is ambiguous between Cumming's g_av (not
      # recoverable from t/df, see below) and the original Hedges (1981)
      # small-sample correction of d_z/d_s (a deterministic multiplier of d,
      # just as checkable as d_z itself) -- #455's own confirmed example is
      # always explicitly subscripted, so only that narrower shape is exempt.
      # (g_z, dz with Hedges' correction, is checked above, #695 point 10)
      grepl("^(g[ _](av|rm|s)|gs)$", g_label)
    }) {
      # Hedges' g_av (Cumming, 2012's bias-corrected average-variance
      # standardizer) also depends on the individual condition SDs and the
      # true observed correlation between them -- information a bare t(df)
      # does not preserve. Unlike d_z/d_rm(r=0.5), which are fully determined
      # by t/df alone, there is no single "implied g_av" to check a reported
      # value against exactly, so a correctly-computed g_av can legitimately
      # fail every tested formula here without being wrong (#455). Labeled
      # "indeterminate" (cannot verify), not "no_match" (verified and found
      # inconsistent) -- the same distinction already made for Welch's t.
      out$d_coherence <- "indeterminate"
      out$d_coherence_assumption <- "none"
      out$d_coherence_note <- paste0(
        "Hedges' g (subscripted) reported; no match under the tested formulas. g_av depends ",
        "on the individual condition SDs and the true observed correlation, neither of which t(df) ",
        "preserves, so a correctly-computed g_av can differ from the implied d_z/d_rm/equal-n/",
        "unequal-n values without being an error."
      )
    } else {
      out$d_coherence <- "no_match"
      out$d_coherence_assumption <- "none"
      out$d_coherence_note <- paste0(
        "No match under tested assumptions (paired dz, independent equal-n, independent unequal-n range, ",
        "each also with Hedges' small-sample correction). ",
        "Tolerance = ", tol, ". A no-match can occur when fewer than 2 decimal places are reported."
      )
    }

    out
  }

  # tol = 0.01 rationale: for 2dp reporting, rounding of reported ηp² contributes ±0.005 and
  # propagated rounding of F (dη/dF = df1·df2/(df1·F+df2)²) adds at most ~0.001 — combined max ~0.006.
  classify_f_coherence <- function(test, test_text, es_text, tol = 0.01) {
    out <- list(
      f_reported = NA_character_,
      f_reported_text = NA_character_,
      df1 = NA_character_,
      df2 = NA_character_,
      eta_implied_partial = NA_character_,
      omega_implied_partial = NA_character_,
      eta_coherence = NA_character_,
      eta_coherence_assumption = NA_character_,
      eta_coherence_note = NA_character_
    )

    if (is.na(test) || test != "F-test") {
      return(out)
    }

    f_stats <- parse_f_stats(test_text)
    if (nrow(f_stats) == 0) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "none"
      out$eta_coherence_note <- "No parseable F(df1,df2)=value found."
      return(out)
    }

    f_value <- f_stats$f_value[1]
    df1 <- f_stats$df1[1]
    df2 <- f_stats$df2[1]
    out$f_reported <- as.character(f_value)
    out$f_reported_text <- f_stats$match_text[1]
    out$df1 <- as.character(df1)
    out$df2 <- as.character(df2)

    if (is.na(df1) || is.na(df2)) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "none"
      out$eta_coherence_note <- "Missing df1 or df2 for F-test."
      return(out)
    }

    eta_implied <- (df1 * abs(f_value)) / (df1 * abs(f_value) + df2)
    out$eta_implied_partial <- as.character(eta_implied)
    # F(0, 0) gives 0/0: the NaN stopped the module later (U126)
    if (!is.finite(eta_implied)) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "none"
      out$eta_coherence_note <- "The F-test's degrees of freedom do not give an eta-squared."
      return(out)
    }

    omega_implied <- (df1 * (abs(f_value) - 1)) / (df1 * abs(f_value) + df2 + 1)
    out$omega_implied_partial <- as.character(omega_implied)

    eta_stats <- parse_eta_stats(es_text)
    if (nrow(eta_stats) == 0) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "none"
      out$eta_coherence_note <- "No parseable eta-squared effect size found."
      return(out)
    }

    # Remove ES types not verifiable from F and dfs:
    # Cohen's f (ambiguous eta basis), ξ, BF, and similar
    cohens_f_present <- any(eta_stats$label == "cohens_f")
    # a change in R-squared, or an adjusted one, next to R-squared: the F
    # test is then often the test of the change, which R-squared does not
    # give (#748)
    r2_change <- any(eta_stats$label == "non_checkable" &
                       grepl("(?i)(\u0394|\u03b4|delta|adj(usted)?)\\s*r|additional variance", eta_stats$eta_text, perl = TRUE))
    eta_stats <- eta_stats[!eta_stats$label %in% c("cohens_f", "non_checkable"), , drop = FALSE]
    if (nrow(eta_stats) == 0) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "none"
      out$eta_coherence_note <- if (cohens_f_present) {
        "Cohen's f not checked: cannot determine whether based on eta squared or partial eta squared."
      } else {
        "Effect size reported but not verifiable from F and degrees of freedom alone."
      }
      return(out)
    }

    # If only eta-squared (not partial) is reported, coherence cannot be assessed
    if (all(eta_stats$label == "eta_squared")) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "eta_squared"
      out$eta_coherence_note <- "Eta-squared reported; cannot be reconstructed from F and dfs in factorial or repeated-measures designs."
      return(out)
    }

    # Evaluate coherence for partial eta squared (omega squared is labelled
    # "non_checkable" in parse_eta_stats() and was removed above)
    eta_partial <- exact_first(eta_stats[eta_stats$label == "partial_eta_squared", , drop = FALSE])
    r_sq <- exact_first(eta_stats[eta_stats$label == "r_squared", , drop = FALSE])

    # R-squared of a regression model, when no partial eta-squared is given: for the F test of the whole model it is df1 F / (df1 F + df2),
    # the formula of partial eta-squared (#748). Some authors give the adjusted
    # one without saying so, which follows from it and the degrees of freedom
    if (nrow(eta_partial) == 0 && nrow(r_sq) > 0) {
      adjusted <- 1 - (1 - eta_implied) * (df1 + df2) / df2
      out$eta_coherence_assumption <- "r_squared"
      if (fits(r_sq$comp, abs(r_sq$eta_value), eta_implied, tol = tol)) {
        out$eta_coherence <- "match_under_assumptions"
        out$eta_coherence_note <- "Match under R-squared of the whole model from F and dfs."
      } else if (isTRUE(fits(r_sq$comp, r_sq$eta_value, adjusted, tol = tol))) {
        out$eta_coherence <- "match_under_assumptions"
        out$eta_coherence_note <- "Match under adjusted R-squared of the whole model from F and dfs, although it is not called adjusted."
      } else if (any(r_sq$eta_value < 0)) {
        out$eta_coherence <- "indeterminate"
        out$eta_coherence_note <- "An R-squared below 0 is an adjusted one, which cannot be checked from F and dfs."
      } else if (r2_change) {
        out$eta_coherence <- "indeterminate"
        out$eta_coherence_note <- paste(
          "R-squared reported next to a change in R-squared or an adjusted R-squared;",
          "the F-test may test the change, which cannot be checked from F and dfs.")
      } else {
        out$eta_coherence <- "no_match"
        out$eta_coherence_note <- paste0(
          "No match under R-squared of the whole model from F and dfs. ",
          "Tolerance = ", tol, ". A no-match can occur when the R-squared belongs to another model, ",
          "or when fewer than 2 decimal places are reported.")
      }
      return(out)
    }

    if (nrow(eta_partial) == 0) {
      out$eta_coherence <- "indeterminate"
      out$eta_coherence_assumption <- "none"
      out$eta_coherence_note <- "Only eta-squared (not partial) reported; cannot test coherence."
      return(out)
    }

    # kept in front of the partial-eta result below, which overwrote it (U125)
    both_note <- NULL
    if (any(eta_stats$label == "partial_eta_squared") && any(eta_stats$label == "eta_squared")) {
      both_note <- paste(
        "Both eta-squared and partial eta-squared reported;",
        "coherence evaluated only for partial eta-squared."
      )
      out$eta_coherence_note <- both_note
    }

    # Check partial eta squared coherence
    if (nrow(eta_partial) > 0) {
      if (fits(eta_partial$comp, abs(eta_partial$eta_value), eta_implied, tol = tol)) {
        out$eta_coherence <- "match_under_assumptions"
        out$eta_coherence_assumption <- "partial_eta_squared"
        out$eta_coherence_note <- "Match under partial eta-squared formula from F and dfs."
      } else if (abs(df1 - round(df1)) < 1e-8 && abs(df2 - round(df2)) > 1e-8) {
        # a correction for sphericity gives both of them decimals and cancels
        # out of the formula
        out$eta_coherence <- "indeterminate"
        out$eta_coherence_assumption <- "none"
        out$eta_coherence_note <- paste(
          "Whole df1 and non-integer df2 indicate Welch's ANOVA or a mixed model;",
          "partial eta-squared cannot be computed from its F and dfs.")
      } else {
        out$eta_coherence <- "no_match"
        out$eta_coherence_assumption <- "partial_eta_squared"
        out$eta_coherence_note <- paste0(
          "No match under partial eta-squared formula from F and dfs. ",
          "Tolerance = ", tol, ". A no-match can occur when fewer than 2 decimal places are reported."
        )
      }
      if (!is.null(both_note))
        out$eta_coherence_note <- paste(both_note, out$eta_coherence_note)
    }

    out
  }

  # detect tests and effect sizes ----
  # extract_eq() already pulls every "name <comparator> value" out of the text,
  # so tests (t, F) and effect sizes are read from there rather than re-scanned.
  by <- c("paper_id", "section_id", "paragraph_id", "text_id")
  text_tbl <- paper |>
    text_search("[0-9]") |>
    .stat_formatted_text()
  text_tbl <- text_tbl[, c(by, "text"), drop = FALSE]

  eq <- extract_eq(paper)
  # the sentence of each equation row
  eq_text <- if (nrow(eq)) text_tbl$text[match(paste(eq$paper_id, eq$text_id),
                                               paste(text_tbl$paper_id, text_tbl$text_id))] else character(0)
  # changed as extract_eq() changes it before it reads the equations, and with
  # the minus of the values it gives: "-5.33" for "\u22125.33" and "\u20135.33"
  eq_text <- data.frame(text = eq_text) |>
    .stat_decimal_point() |> .stat_chi_join() |> .stat_eta_lookalike() |>
    dplyr::pull("text") |> .df_brackets() |>
    gsub("\u2212\\s?", "-", x = _) |>
    gsub("(?<=[=<>~\u2248\u2260\u2264\u2265\u226a\u226b])(\\s*)\u2013\\s?(?=[\\d.,])", "\\1-", x = _, perl = TRUE)
  # the names as printed, which are changed below
  eq$printed <- eq$lhs
  # "eta squared" written in words: extract_eq() names the value "squared"
  # only, so it was no effect size (mp20212803; #695, point 10). The words
  # before it are taken from the sentence ("partial eta squared").
  sq <- which(tolower(eq$lhs) %in% "squared")
  for (k in sq) {
    w <- regmatches(eq_text[k], regexpr("(?i)\\b(?:(?:partial\\s+)?(?:eta|omega)|(?:adjusted\\s+)?R)[\\s-]+squared\\b",
                                        eq_text[k] %||% "", perl = TRUE))
    if (length(w)) eq$lhs[k] <- tolower(gsub("\\s+", " ", w))
  }
  # eta written as the letter n ("np2 = .95", "n2p = 0.874", "np²", "n_p^2";
  # 24 tests in 3 articles of a sports science journal, #748) is partial
  # eta-squared. "n2" alone is not: it is the size of a second group.
  n_eta <- grepl("^n(p2|2p)$", gsub("[[:space:]_^]", "", gsub("\u00b2", "2", tolower(eq$lhs))))
  eq$lhs[n_eta] <- "\u03b7p2"
  # "partial η2 = 0.53", "adjusted R² = 0.54": extract_eq() names the
  # value by its letters only, so the word before them is taken from the
  # sentence, where it stands before this name, comparison and value, as for
  # "partial eta squared" above (#748). Without it, a partial eta-squared was
  # not checked and an adjusted R-squared, or a change in R-squared ("change in
  # R² = .05", "R² change = .05"), was checked as R-squared.
  rx_esc <- function(x) gsub("([][\\^$.|?*+(){}])", "\\\\\\1", x)
  word_before <- function(rows, word) vapply(rows, function(k) grepl(
    paste0("(?i)\\b", word, "\\s+", rx_esc(eq$lhs[k]), "\\s*", rx_esc(eq$comp[k]), "\\s*", rx_esc(eq$rhs[k])),
    eq_text[k] %||% "", perl = TRUE), logical(1))
  k <- which(grepl("^(\u03b7|eta)[-\\s^]*(2|\u00b2|squared)$", eq$lhs, ignore.case = TRUE, perl = TRUE))
  k <- k[word_before(k, "partial")]
  eq$lhs[k] <- paste("partial", eq$lhs[k])
  r2 <- "R(?:\\s*\\^?[2\u00b2]|-?sq(?:uared)?)"
  k <- which(grepl(paste0("^", r2, "$"), eq$lhs, perl = TRUE))
  change <- k[word_before(k, "(?:change|increase) in")]
  k <- k[word_before(k, "adj(?:usted|\\.)?")]
  eq$lhs[k] <- paste("adjusted", eq$lhs[k])
  k <- which(tolower(eq$lhs) %in% "change")
  change <- c(change, k[word_before(k, r2)], grep(paste0("^", r2, "[\\W_]*change$"), eq$lhs, ignore.case = TRUE, perl = TRUE))
  eq$lhs[change] <- "\u0394R\u00b2"

  # One form for the names of effect sizes: "Hedges's g" and "g", "ds" and "d",
  # "d_z" and "dz", "beta" and "β", "partial η²", "η²p" and "ηp2".
  es_name <- function(x) {
    x <- gsub("[^\\p{L}\\p{N}]", "", gsub("²", "2", tolower(x)), perl = TRUE)
    x <- sub("^(?:cohen|hedge)s{0,2}(?=[dfg])", "", x, perl = TRUE)
    x <- sub("(?<=r)sq$|squared$", "2", sub("^(partial)?eta", "\\1η", sub("^betas?$", "β", x)), perl = TRUE)
    x <- sub("^([dg]|ηp?2)s$", "\\1", x)
    sub("^(?:partialηp?2|η2p)$", "ηp2", x)
  }

  # label each equation row as a test, an effect size, or neither. The specific
  # effect-size type (d vs eta) is re-derived from the text by the coherence
  # checks below, so here we only need "test or effect size?" and the kind of
  # test an effect size is for. F-tests are only recognised with two degrees of
  # freedom, which have decimals after a correction for sphericity
  # ("F(1.80, 161.94)") or in a mixed model.
  label_lhs <- function(lhs, df) {
    name <- es_name(lhs)
    num <- "[0-9]+(?:\\.[0-9]+)?"
    dplyr::case_when(
      lhs == "t" ~ "t-test",
      lhs == "F" & grepl(paste0("^\\(\\s*", num, "\\s*,\\s*", num, "\\s*\\)$"), df) ~ "F-test",
      lhs == "F" ~ NA_character_,
      # R-squared, adjusted or its change: of an F test only (#748)
      grepl("^(adj(usted)?)?(δ|Δ|delta)?r2(adj(usted)?)?$", name) ~ "es_r2",
      # eta squared, omega squared and Cohen's f: of the F test, if there is one
      grepl("^f2?$|ω|omega|η|(?<!b|th|z)eta", name, perl = TRUE) ~ "es_eta",
      # Cohen's d and Hedges' g: of the t test, if there is one
      grepl("^[dg](z|av|rm)?$", name) ~ "es_d",
      # a regression coefficient, which often stands before its t test
      name %in% c("β", "b") ~ "es_b",
      name %in% c("ξ", "r") | grepl("beta|theta|zeta", name) |
        grepl("cohen", lhs, ignore.case = TRUE) ~ "es",
      .default = NA_character_ # p, df, and anything else: ignore
    )
  }

  # The text in front of each equation of a sentence, from the end of the
  # equation before it, without its own name and degrees of freedom. A name that
  # is no test or effect size can have a word more than extract_eq() reads:
  # "mean difference = 1.34", "standard error = 0.08", "Holm-adjusted p = .012".
  text_before <- function(rows) {
    rest <- rows$sentence[1]
    rx <- function(x) gsub("\\s+", "\\\\s+", rx_esc(x))
    eqs <- paste0(ifelse(is.na(rows$kind), "(?:[\\p{L}-]+\\s+)?", ""), rx(rows$printed),
                  "\\s*(?:\\([^)]*\\)\\s*)?", rx(rows$comp), "\\s*", rx(rows$rhs))
    vapply(eqs, function(q) {
      m <- regexpr(q, rest, perl = TRUE)
      if (is.na(m) || m < 0) return("not found")
      before <- substr(rest, 1, m - 1)
      rest <<- substring(rest, m + attr(m, "match.length"))
      before
    }, character(1), USE.NAMES = FALSE)
  }

  # Does this text hold a word of two or more letters, other than "and", "with",
  # "or", "all" and "both" and those of a result ("95% CI", "two-tailed",
  # "partial", "an effect size of")?
  has_words <- function(x) {
    x <- gsub(paste0(
      "(?i)\\b(?:and|with|or|all|both|an|of|to|ms|se|cr?i|hdi|(?:confidence|credible) intervals?|n\\.?s|",
      "(?:one|two)[- ]?(?:tailed|sided)|bonferroni|corrected|adj(?:usted)?|partial|generali[sz]ed|",
      "std|(?:un)?standardi[sz]ed|cohen|hedges?|eta|omega|squared|effect sizes?)(?!\\p{L})"),
      " ", x, perl = TRUE)
    grepl("\\p{L}{2}", x, perl = TRUE)
  }

  # The effect sizes of each test: a list with their rows for each row of the
  # sentence. An effect size belongs to the test it stands next to, after it
  # ("t(41) = 3.60, p < .001, d = 0.56") or before it ("b = 0.19, SE = 0.06,
  # t(166) = 3.29"); between two tests, to the one that no words separate from
  # it: "F(1, 49) = 41.38, p < .001, ηp² = .458, but not older adults, F(1, 49) =
  # 1.95, p = .169".
  assign_es <- function(rows) {
    kind <- rows$kind
    gap <- text_before(rows)
    name <- ifelse(startsWith(kind, "es"), es_name(rows$lhs), NA)
    own <- rep(list(integer(0)), nrow(rows))
    # Is effect size `e` separated from test `t`, by words or by an effect size
    # of the same name?
    apart <- function(e, t) {
      is.na(t) || has_words(paste(gap[(min(e, t) + 1):max(e, t)], collapse = " ")) ||
        name[e] %in% name[setdiff(e:t, e)]
    }
    # one of `a`, one of `b`, one of `a`, one of `b` and so on
    in_turn <- function(a, b) {
      length(a) == length(b) && all(a < b) && all(b[-length(b)] < a[-1])
    }
    # effect sizes in a row are of one test ("η² = .15, ηp² = .20") until a
    # name comes again ("d = .56; d = .61")
    bundles <- function(e) {
      out <- list()
      for (i in e) {
        k <- length(out)
        if (k && !name[i] %in% name[out[[k]]]) out[[k]] <- c(out[[k]], i) else out[[k + 1]] <- i
      }
      out
    }
    # tests in a row and the effect sizes that stand before and after the row
    share <- function(t, e) {
      if (!length(t) || !length(e)) return(invisible())
      f <- kind[t] == "F-test"
      if (any(f) && !all(f)) {
        # η², ω² and f are of the F tests, d, g and others of the t tests
        eta <- kind[e] == "es_eta"
        share(t[f], e[eta])
        return(share(t[!f], e[!eta]))
      }
      b <- bundles(e[e < t[1]])
      a <- bundles(e[e > t[1]])
      none <- length(t) - length(b) - length(a)
      # one for all tests: "all ds < 0.20", "both ds = 0.45"
      for_all <- length(e) == 1 &&
        (grepl("[<>\u2264\u2265]", rows$comp[e]) && grepl("s$", rows$printed[e]) ||
           grepl("(?i)\\b(all|both)\\s*$", gap[e], perl = TRUE))
      at <- if (none < 0 || for_all) {
        rep(list(e), length(t))
      } else { # by their order: "t(23) = 2.7; t(23) = 3.0, d = .56; d = .61"
        c(b, rep(list(integer(0)), none), a)
      }
      own[t] <<- Map(c, own[t], at)
    }
    for (set in list("es_r2", c("es_eta", "es_d", "es"), "es_b")) {
      # R-squared is the effect size of an F test only (#748), and a regression
      # coefficient is not that of an F test when the sentence has a t test
      of <- if (set[1] == "es_r2") "F-test" else
        if (set[1] == "es_b" && "t-test" %in% kind) "t-test" else c("t-test", "F-test")
      t <- which(kind %in% of)
      e <- which(kind %in% set)
      if (!length(t) || !length(e)) next
      # The test before and the test after each effect size. In front of the
      # first test, a p value stands for one that was cut off or is not read:
      # ") = 4.15, p < .001, d = 0.85; 330 ms: t(47) = 4.46".
      last <- function(x) c(NA, x)[findInterval(e, x) + 1]
      before <- dplyr::coalesce(last(t), last(which(tolower(rows$lhs) == "p")))
      after <- c(t, NA)[findInterval(e, t) + 1]
      far_before <- mapply(apart, e, before)
      far_after <- mapply(apart, e, after)
      to_next <- ifelse(far_before == far_after, NA, far_before)
      # When an effect size of the same name stands after each test, the words do
      # not matter. When one stands before each test, they do, because the first
      # one can be of a test that is not read.
      for (n in unique(name[e])) {
        i <- which(name[e] == n)
        if (in_turn(t, e[i])) to_next[i] <- FALSE
        if (in_turn(e[i], t)) to_next[i] <- dplyr::coalesce(to_next[i], TRUE)
      }
      # The others are as the effect size before them in the sentence (the first
      # ones as the one after them), else of the test before them, unless the
      # sentence begins with an effect size and ends with a test
      known <- which(!is.na(to_next))
      to_next <- if (length(known)) {
        to_next[known[pmax(1, findInterval(seq_along(e), known))]]
      } else {
        rep(e[1] < t[1] && max(t) > max(e), length(e))
      }
      to <- ifelse(to_next, after, before)
      # tests in a row, without an effect size between them
      for (row in split(t, findInterval(t, e))) {
        mine <- to %in% row
        # one with words on both sides is of another result, unless the tests
        # have too few without it
        take <- mine & !(far_before & far_after)
        if (length(bundles(e[take])) < length(row)) take <- mine
        share(row, e[take])
      }
    }
    lapply(own, sort)
  }

  # build one row per test from the equations in a single sentence, with its
  # effect sizes (assign_es()).
  # R-squared, and "42% of the variance" in the sentence, is the effect size
  # of an F test only: next to a t test it belongs to another result (#748).
  build_rows <- function(rows) {
    is_test <- rows$kind %in% c("t-test", "F-test")
    tests   <- rows[is_test, , drop = FALSE]
    if (nrow(tests) == 0) return(NULL)

    df_part <- ifelse(is.na(tests$df), "", tests$df)
    # without the thousands separator, as .norm_value() reads a value: "F(1,
    # 473) = 3,193" was read as F = 3 (#748)
    rhs <- gsub("(?<=\\d),(?=\\d{3}(?!\\d))", "", tests$rhs, perl = TRUE)
    test_text <- paste0(tests$lhs, df_part, " ", tests$comp, " ", rhs)
    is_f <- tests$kind %in% "F-test"

    text <- paste0(rows$lhs, " ", rows$comp, " ", rows$rhs, rows$percent)
    es_col <- vapply(assign_es(rows)[is_test], function(e) {
      if (length(e)) paste(text[e], collapse = "; ") else NA_character_
    }, character(1))
    # the share of variance a model explains, in words ("F(3, 40) = 9.83,
    # p < 0.001, accounting for 42% of the variance"). "An additional 5% of the
    # variance" and "5% of the variance above and beyond age" are a change in
    # R-squared, which is not checked
    pct <- regmatches(rows$sentence[1] %||% "", gregexpr(paste0(
      "(?i)(?:\\b(?:additional|further|extra|incremental|unique|uniquely\\s+\\w+)\\s+)?\\b\\d+(?:\\.\\d+)?\\s*%\\s+of\\s+",
      "(?:the\\s+)?(?:total\\s+)?variance\\b(?:[^.,;(]*\\b(?:above|beyond)\\b)?"),
      rows$sentence[1] %||% "", perl = TRUE))[[1]]
    if (length(pct) && any(is_f)) {
      ve <- paste0(ifelse(grepl("^\\D|above|beyond", pct, ignore.case = TRUE), "additional ", ""), "variance explained = ",
                   as.numeric(sub("^\\D*(\\d+(?:\\.\\d+)?).*$", "\\1", pct)) / 100)
      # one for each F test, in their order, or all of them for the only F test.
      # Otherwise it is not known which test each belongs to, and none is checked
      if (sum(is_f) > 1 && length(ve) != sum(is_f)) ve <- sub("explained", "explained (by one of these tests)", ve, fixed = TRUE)
      if (length(ve) != sum(is_f)) ve <- paste(ve, collapse = "; ")
      es_col[is_f] <- ifelse(is.na(es_col[is_f]), ve, paste(es_col[is_f], ve, sep = "; "))
    }

    data.frame(
      paper_id  = tests$paper_id,
      text_id   = tests$text_id,
      test      = tests$kind,
      test_text = test_text,
      es        = es_col
    )
  }

  if (nrow(eq) == 0) {
    table <- data.frame()
  } else {
    eq$kind <- label_lhs(eq$lhs, eq$df)
    # "t = 1, ..., T" counts, it reports no test: a t without degrees of
    # freedom and with a whole number, followed by a list (mp20191615; #695,
    # point 10). Nor does a time: "t = 30 min", "t = 1.0 × 10^7 generations".
    # The pattern holds the number itself, which can be a value such as
    # "[0.53-1.12]" (psyarxiv_metacheck#5).
    no_df <- eq$kind %in% "t-test" & is.na(eq$df)
    whole_t <- no_df & grepl("^\\d+$", eq$rhs)
    followed_by <- function(k, after) grepl(
      paste0("(?i)\\bt\\s*=\\s*", rx_esc(eq$rhs[k]), "\\s*(?:", after, ")"), eq_text[k] %||% "", perl = TRUE)
    for (k in which(no_df)) {
      if (whole_t[k] && followed_by(k, ",\\s*(?:\\.\\.\\.|\u2026|\\d+\\s*,)|\\.\\.\\.|\u2026|to\\s+[A-Z]\\b") ||
          followed_by(k, "(?:ms|s|secs?|seconds?|mins?|minutes?|h|hrs?|hours?|days?|weeks?|months?|years?)\\b|[\u00d7x*]\\s*10"))
        eq$kind[k] <- NA_character_
    }
    # nor is a t with a whole number, without degrees of freedom, in a
    # sentence without a p value: a time point or a count ("(t = 0)",
    # "(t = 697)", "∀t ≥ 1", "∑t = 1"; 17 tests in 8 articles,
    # #748). "t = 3, p = .01" stays a test, and so does "t < 1", the usual
    # way to report a t test that is far from significant.
    has_p <- paste(eq$paper_id, eq$text_id) %in%
      paste(eq$paper_id, eq$text_id)[tolower(eq$lhs) %in% c("p", "p-value", "pvalue")]
    eq$kind[whole_t & !has_p & !eq$comp %in% c("<", "\u2264")] <- NA_character_
    # an effect size in percent ("R² = 46%")
    eq$percent <- ""
    for (k in which(startsWith(eq$kind, "es"))) {
      if (grepl(paste0(rx_esc(eq$printed[k]), "\\s*", rx_esc(eq$comp[k]), "\\s*", rx_esc(eq$rhs[k]), "\\s?%"), eq_text[k], perl = TRUE))
        eq$percent[k] <- "%"
    }
    # the sentence, for the share of variance a model explains (build_rows())
    eq$sentence <- eq_text
    # process each sentence in turn (split preserves within-sentence row order),
    # then restore the original paper/sentence order, which extract_eq() and
    # split() would otherwise reorder by paper_id.
    paper_order <- unique(text_tbl$paper_id)
    built <- eq |>
      split(~ paper_id + text_id, drop = TRUE) |>
      lapply(build_rows) |>
      dplyr::bind_rows()
    # build_rows() returns NULL for a sentence with effect sizes but no t/F
    # test; when every sentence is NULL, bind_rows() yields a 0-column frame
    # with no join keys, so guard the join (and skip to the empty-table return
    # below) instead of erroring in left_join().
    if (nrow(built) == 0 || !all(c("paper_id", "text_id") %in% names(built))) {
      table <- data.frame()
    } else {
      table <- dplyr::left_join(built, text_tbl, by = c("paper_id", "text_id"))
      table <- table[order(match(table$paper_id, paper_order), table$text_id), , drop = FALSE]
      rownames(table) <- NULL
    }
  }


  # handle no detected t-tests or F-tests ----
  # Return early so the coherence pipeline below (which assumes coherence
  # columns exist) never runs on an empty table.
  if (nrow(table) == 0) {
    msg <- "No t-tests or F-tests were detected."
    return(list(
      table = data.frame(),
      # one row per paper with its counts as 0: a list of papers has no
      # $paper_id, so the table had no column at all
      summary_table = .per_paper_table(paper, ttests_with_es = 0L,
                                       ttests_without_es = 0L,
                                       Ftests_with_es = 0L,
                                       Ftests_without_es = 0L),
      na_replace = 0,
      traffic_light = "na",
      summary_text = msg,
      report = msg
    ))
  }

  # Coherence checks for effect sizes in t-tests and F-tests ----
  coherence <- lapply(seq_len(nrow(table)), function(i) {
    classify_d_coherence(
      test = table$test[i],
      test_text = table$test_text[i],
      es_text = table$es[i]
    )
  })

  f_coherence <- lapply(seq_len(nrow(table)), function(i) {
    classify_f_coherence(
      test = table$test[i],
      test_text = table$test_text[i],
      es_text = table$es[i]
    )
  })

  coherence <- dplyr::bind_rows(lapply(coherence, as.data.frame))
  f_coherence <- dplyr::bind_rows(lapply(f_coherence, as.data.frame))
  table <- dplyr::bind_cols(table, coherence, f_coherence)

  table_missing <- subset(table, is.na(es))

  ## summary table ----
  summary_table <- table |>
    dplyr::summarise(
      ttests_with_es = sum(test == "t-test" & !is.na(es)),
      ttests_without_es = sum(test == "t-test" & is.na(es)),
      Ftests_with_es = sum(test == "F-test" & !is.na(es)),
      Ftests_without_es = sum(test == "F-test" & is.na(es)),
      .by = "paper_id"
    )

  # coherence counts (needed for traffic light and report) ----
  count_coh <- function(col, value) {
    sum(vapply(strsplit(as.character(col), ";"),
               function(x) sum(trimws(x) == value), integer(1)), na.rm = TRUE)
  }
  t_rows <- table[table$test == "t-test" & !is.na(table$es), ]
  f_rows <- table[table$test == "F-test" & !is.na(table$es), ]
  t_nomatch <- count_coh(t_rows$d_coherence,   "no_match")
  f_nomatch <- count_coh(f_rows$eta_coherence, "no_match")
  has_nomatch <- (t_nomatch + f_nomatch) > 0

  # traffic light ----
  total_n <- nrow(table)
  noes_n <- is.na(table$es) |> sum()
  tl <- dplyr::case_when(
    total_n == 0      ~ "na",
    noes_n == total_n ~ "red",
    has_nomatch       ~ "red",
    noes_n > 0        ~ "yellow",
    .default          = "green"
  )

  # report / summary_text ----
  if (tl == "na") {
    report <- "No t-tests or F-tests were detected."
    summary_text <- report
  } else {

    t_match <- count_coh(t_rows$d_coherence,   "match_under_assumptions")
    t_indet <- count_coh(t_rows$d_coherence,   "indeterminate")
    f_match <- count_coh(f_rows$eta_coherence, "match_under_assumptions")
    f_indet <- count_coh(f_rows$eta_coherence, "indeterminate")

    format_coherence_text <- function(match, no_match, indet, test_label, es_label) {
      if (match + no_match + indet == 0) return(NULL)
      parts <- c(
        if (match    > 0) sprintf("%d match%s under assumptions", match,    if (match    == 1) "" else "es"),
        if (no_match > 0) sprintf("%d no match%s",               no_match, if (no_match == 1) "" else "es"),
        if (indet    > 0) sprintf("%d indeterminate case%s",      indet,    if (indet    == 1) "" else "s")
      )
      sprintf("For %s with a reported %s, coherence checks yielded %s.",
              test_label, es_label, paste(parts, collapse = ", "))
    }

    coherence_text   <- format_coherence_text(t_match, t_nomatch, t_indet,
                                              "t-tests", "effect size")
    f_coherence_text <- format_coherence_text(f_match, f_nomatch, f_indet,
                                              "F-tests", "effect size")

    has_missing  <- nrow(table_missing) > 0
    has_nomatch  <- (t_nomatch + f_nomatch) > 0

    guidance <- c(
      "For metascientific articles demonstrating that effect sizes are often not reported:",
      "* Peng, C.-Y. J., Chen, L.-T., Chiang, H.-M., & Chiang, Y.-C. (2013). The Impact of APA and AERA Guidelines on Effect Size Reporting. Educational Psychology Review, 25(2), 157–209. doi:[10.1007/s10648-013-9218-2](https://doi.org/10.1007/s10648-013-9218-2).",
      "For educational material on reporting effect sizes:",
      "* [Guide to Effect Sizes and Confidence Intervals](https://matthewbjane.quarto.pub/guide-to-effect-sizes-and-confidence-intervals/)"
    )

    # select cols for the report table
    cols <- c(
      "text", "es", "test_text", "test",
      "d_coherence", "d_coherence_assumption", "d_coherence_note",
      "eta_coherence", "eta_coherence_assumption", "eta_coherence_note"
    )
    report_table <- table[, cols, drop = FALSE]
    colnames(report_table) <- c(
      "Sentence", "Effect Size", "Reported Test", "Test Type",
      "d Coherence", "d Assumption", "d Coherence Note",
      "eta Coherence", "eta Assumption", "eta Coherence Note"
    )
    detail_table <- scroll_table(report_table, maxrows = 5) |>
      collapse_section("All detected and assessed stats")

    if (!has_missing && !has_nomatch) {
      summary_text <- "All detected t-tests and F-tests had an effect size reported in the same sentence."
      report <- c(
        summary_text,
        coherence_text,
        f_coherence_text,
        detail_table
      )
    } else {
      summary_text <- if (has_missing) {
        sprintf(
          "We found %1$d t-test%2$s %3$s F-test%2$s without an effect size in the same sentence. Check %4$s in the table below, and consider adding effect sizes that are not given elsewhere.",
          nrow(table_missing), ifelse(nrow(table_missing) == 1, "", "s"),
          ifelse(nrow(table_missing) == 1, "or", "and/or"),
          ifelse(nrow(table_missing) == 1, "this test", "these tests")
        ) |>
          paste0(if (has_nomatch) " Some reported effect sizes also appear inconsistent with the test statistic.")
      } else {
        "All effect sizes were reported, but some appear inconsistent with the test statistic. This can be because the effect size is not clearly labeled (e.g., d, instead of d_rm), because the effect size is not reported with enough precision (e.g., 0.3 instead of 0.32), or because the effect size is incorrectly reported."
      }

      report_text <- if (has_missing) {
        "We recommend checking the sentences below, and adding any missing effect sizes."
      } else {
        "All tests had effect sizes, but some effect sizes do not match the reported test statistic."
      }

      report <- c(
        report_text,
        coherence_text,
        f_coherence_text,
        if (has_missing) scroll_table(table_missing$text),
        collapse_section(guidance),
        detail_table
      )
    }
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
