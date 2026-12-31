#' Check Stats
#'
#' @param text the search table (or list of paper objects)
#' @param ... arguments to pass to statcheck()
#'
#' @return a table of statistics
#' @export
#'
#' @examples
#' paper <- demopaper()
#' stats(paper)
stats <- function(text, ...) {
  # An argument statcheck() does not have made every call fail, and the
  # error was swallowed, so stats() returned an empty table (U4)
  args <- list(...)
  allowed <- setdiff(names(formals(statcheck::statcheck)), c("texts", "messages"))
  bad <- setdiff(names(args) %||% rep("", length(args)), allowed)
  if (length(args) && (is.null(names(args)) || length(bad)))
    stop("stats() passes only named statcheck() arguments: ",
         paste(allowed, collapse = ", "), call. = FALSE)

  # a character vector is searched as a text table, one row per string; it
  # stopped with "argument is of length zero" (U4)
  if (is.character(text))
    text <- data.frame(text = text, text_id = seq_along(text))

  # lines with stats must have at least one number
  text <- text_search(text, "[0-9]")


  n <- nrow(text)
  if (n == 0) {
    return(data.frame())
  }

  # set up progress bar ----
  pb <- pb(n, "Checking stats [:bar] :current/:total :elapsedfull")

  subchecks <- lapply(seq_along(text$text), \(i) {
    # the numbers as extract_p_values() and the reproducibility check read them:
    # statcheck knows no decimal comma, raised decimal point or power of ten, and
    # stops at an exponent with a true minus ("p = 6.46e\u22123"), which lost every
    # other result of the sentence
    subtext <- .stat_plain_numbers(text$text[[i]])

    # statcheck uses cat() to output messages :(
    # A warning is muffled, not caught: catching it returned nothing for
    # the sentence, so one unparseable p-value ("p = .05-.10") dropped every
    # valid result next to it (U4)
    sink_output <- utils::capture.output(
      sc <- tryCatch(
        withCallingHandlers(statcheck::statcheck(subtext, messages = FALSE, ...),
                            warning = function(w) invokeRestart("muffleWarning")),
        error = function(e) {
          return(NULL)
        }
      )
    )
    if (verbose()) pb$tick()
    if (is.null(sc)) {
      return(data.frame())
    }
    sc$source <- i

    return(sc)
  })
  checks <- do.call(rbind, subchecks)

  if (nrow(checks) == 0) {
    return(checks)
  }

  # statcheck takes the rounding of a p with an exponent from its first digits
  # only, so "F(2, 16) = 24.21, p = 1.4e-5" was an error with p = 1.45e-5
  # (with AllPValues = TRUE, statcheck returns p-values without their test)
  if ("test_value" %in% names(checks)) {
    fits <- checks$error %in% TRUE & .stat_exponent_fits(checks) %in% TRUE
    checks$error[fits] <- FALSE
    checks$decision_error[fits] <- FALSE
  }

  text$source <- seq_along(text$text)

  stat_table <- dplyr::left_join(checks, text, by = "source")
  rownames(stat_table) <- NULL

  stat_table[, 2:ncol(stat_table)]
}

# Half a unit of the last digit in which statcheck's rows give the statistic and
# the p, so the values that round to them: 0.005 for "t(40) = 2.50", 0.0005 for
# "p = .028". The decimals are those of .norm_value(), which counts an exponent:
# "p = 2.0e-13" was read as a p with one decimal, so that every p below .05
# fitted it. A list with `test` and `p`, one value per row.
.stat_half_units <- function(raw) {
  raw <- as.character(raw)
  decimals <- function(s) vapply(s, \(v) as.numeric(.norm_value(v)$dec), numeric(1), USE.NAMES = FALSE)
  test_txt <- sub("^.*?[=<>]\\s*", "", sub(",\\s*[pP]\\s*[=<>].*$", "", raw), perl = TRUE)
  p_txt <- sub("^.*[pP]\\s*[=<>]\\s*", "", raw, perl = TRUE)
  list(test = 0.5 * 10^-decimals(test_txt), p = 0.5 * 10^-pmax(decimals(p_txt), 1))
}

# For statcheck's rows with an exponent in the p: whether the p fits the test,
# within the rounding of the statistic and the p. NA for the other rows, for a
# statistic that is a bound, and for a test other than t, F, z and chi-squared.
.stat_exponent_fits <- function(table) {
  half <- .stat_half_units(table$raw)
  exponent <- grepl("[pP]\\s*[=<>]\\s*[0-9.]+[eE]-?[0-9]+$", table$raw) & table$test_comp %in% "="
  exponent <- exponent & !is.na(table$test_value) & !is.na(table$reported_p)
  vapply(seq_len(nrow(table)), \(i) {
    if (!exponent[i]) return(NA)
    df1 <- table$df1[i]
    df2 <- table$df2[i]
    p_of <- switch(as.character(table$test_type[i]),
                   t = \(v) 2 * stats::pt(-v, df2),
                   F = \(v) stats::pf(v, df1, df2, lower.tail = FALSE),
                   Z = \(v) 2 * stats::pnorm(-v),
                   Chi2 = \(v) stats::pchisq(v, df1, lower.tail = FALSE))
    if (is.null(p_of)) return(NA)
    v <- abs(table$test_value[i])
    rp <- table$reported_p[i]
    lowest <- p_of(v + half$test[i])
    highest <- p_of(max(0, v - half$test[i]))
    switch(as.character(table$p_comp[i]),
           "<" = lowest < rp,
           ">" = highest > rp,
           lowest <= rp + half$p[i] && highest >= rp - half$p[i])
  }, logical(1))
}

# For statcheck's rows (t- and F-tests): whether the reported p fits when
# statcheck's reading of the test is too strict, within the rounding of the
# statistic and the p (#695, point 6):
# - a statistic written with "<" or ">" is a bound, not a value: "F(1, 104) <
#   0.01, p = .939" fits, as every F below 0.01 gives a p above .92;
# - an F-test for equal variances (a variance ratio, as R's var.test() gives it)
#   reports a two-sided p, twice statcheck's: in a sentence about equal
#   variances or a variance ratio, twice the p fits. Levene's test is an ordinary
#   F with a one-tailed p, which statcheck reads right.
# NA where neither applies.
.stat_bound_or_variance_fits <- function(table) {
  n <- nrow(table)
  out <- rep(NA, n)
  if (!n) return(out)
  half <- .stat_half_units(table$raw)
  # the p of a statistic: two-sided for t, upper tail for F
  p_of <- function(type, df1, df2, v) {
    if (type == "t") 2 * stats::pt(-abs(v), df2) else stats::pf(v, df1, df2, lower.tail = FALSE)
  }
  var_sentence <- "\\b(?:equal(?:ity)?|homogene\\w*|equality)\\s+(?:of\\s+)?variances?\\b|\\bvariances?\\s+(?:were|was|are|is)\\s+(?:not\\s+)?(?:equal|homogene)|\\bvariance\\s+ratio\\b|\\bvar\\.test\\b"
  for (i in seq_len(n)) {
    type <- table$test_type[i]
    df1 <- suppressWarnings(as.numeric(table$df1[i])); df2 <- suppressWarnings(as.numeric(table$df2[i]))
    tv <- abs(suppressWarnings(as.numeric(table$test_value[i])))
    rp <- suppressWarnings(as.numeric(table$reported_p[i]))
    if (is.na(tv) || is.na(rp) || is.na(df2) || !type %in% c("t", "F") || (type == "F" && is.na(df1))) next
    tcomp <- as.character(table$test_comp[i] %||% "=")
    bound <- tcomp %in% c("<", ">")
    variance <- type == "F" && grepl(var_sentence, as.character(table$text[i] %||% ""), ignore.case = TRUE, perl = TRUE)
    if (!bound && !variance) next
    half_t <- half$test[i]
    # the statistic's possible values
    rng <- if (identical(tcomp, "<")) c(0, tv + half_t) else if (identical(tcomp, ">")) c(max(0, tv - half_t), Inf)
           else c(max(0, tv - half_t), tv + half_t)
    p_rng <- sort(c(p_of(type, df1, df2, rng[1]), p_of(type, df1, df2, rng[2])))
    if (variance) p_rng <- pmin(1, 2 * p_rng)
    comp <- as.character(table$p_comp[i])
    out[i] <- if (identical(comp, "<")) p_rng[1] < rp
              else if (identical(comp, ">")) p_rng[2] > rp
              else {
                half_p <- half$p[i]
                p_rng[1] <= rp + half_p && p_rng[2] >= rp - half_p
              }
  }
  out
}

# Manuscript text rows excluding the reference list (section_type == "references"
# or text$kind == "reference" in bibr 13.x). Used where cited paper titles in
# the bibliography should not count as statements by the paper itself.
.non_ref_text_rows <- function(paper) {
  tx <- paper_table(paper, "text")
  if (!is.data.frame(tx) || !nrow(tx)) return(tx)
  is_ref <- rep(FALSE, nrow(tx))
  if ("kind" %in% names(tx)) {
    is_ref <- is_ref | (tolower(as.character(tx$kind)) %in% "reference")
  }
  if ("section_id" %in% names(tx)) {
    sec <- tryCatch(paper_table(paper, "section", cols = c("section_id", "section_type")),
                    error = \(e) NULL)
    if (is.data.frame(sec) && nrow(sec) &&
        all(c("section_id", "section_type") %in% names(sec))) {
      m <- match(paste(tx$paper_id, tx$section_id, sep = "\u001f"),
                 paste(sec$paper_id, sec$section_id, sep = "\u001f"))
      sec_type <- tolower(as.character(sec$section_type[m]))
      is_ref <- is_ref | (sec_type %in% "references")
    }
  }
  tx[!is_ref, , drop = FALSE]
}

# Whether a paper says its tests are one-sided, anywhere in its text (excluding
# the reference list): statcheck reads one sentence at a time, and "All tests
# were one-sided" in the Method left the results later flagged (#695, point 5).
# A named logical by paper_id.
.paper_says_one_sided <- function(paper) {
  tx <- .non_ref_text_rows(paper)
  if (!is.data.frame(tx) || !nrow(tx) || !"text" %in% names(tx)) {
    return(stats::setNames(logical(0), character(0)))
  }
  says <- grepl(paste0("\\bone[- ]?(?:tailed|sided)\\b|\\bdirectional\\s+(?:tests?|hypothes[ie]s|predictions?)\\b|",
                       "\\b(?:tests?|hypothes[ie]s)\\s+(?:were|was)\\s+directional\\b"),
                tx$text, ignore.case = TRUE, perl = TRUE)
  out <- tapply(says, tx$paper_id, any)
  stats::setNames(as.logical(out), names(out))
}

# The corrections for multiple comparisons that each paper names outside its
# reference list, in one string per paper ("Bonferroni, Tukey"); "" for a
# correction without a name ("corrected for multiple comparisons") and NA for a
# paper that names none. statcheck computes the uncorrected p, so stat_check
# tells the reader when a flagged p can be a corrected one (#992). A name counts
# only in a sentence about a test, comparison or correction ("Tukey boxplots" and
# "Holm et al." do not). A sentence that says that nothing was corrected, or
# that the alpha level was, does not count: the p is then an uncorrected one.
.paper_names_correction <- function(paper) {
  tx <- .non_ref_text_rows(paper)
  if (!is.data.frame(tx) || !nrow(tx) || !"text" %in% names(tx)) {
    return(stats::setNames(character(0), character(0)))
  }
  has <- function(rx, x = tx$text) grepl(rx, x, ignore.case = TRUE, perl = TRUE)
  methods <- c(
    "Bonferroni" = "\\bbonferroni",
    "Holm" = "\\bholm\\b(?!\\s+et\\b)",
    "Hochberg" = "(?<!benjamini)(?<!benjamini[^a-z])(?<!benjamini and )(?<!benjamini & )\\bhochberg",
    "false discovery rate" = "\\bfdr\\b|false[- ]discovery|benjamini",
    "Tukey" = "\\btukey|\\bHSD\\b",
    "Games-Howell" = "\\bgames[^a-z]{0,3}howell",
    "Dunnett" = "\\bdunnett",
    "Scheff\u00e9" = "\\bscheff[e\u00e9]",
    "\u0160id\u00e1k" = "(?<![a-z])[s\u0161]id[a\u00e1]k"
  )
  about <- has("correct|adjust|post[- ]?hoc|compar|pairwise|contrast|\\btests?\\b|\\bHSD\\b|\\bp[- ]?values?\\b|\\bp\\s*[=<>]")
  unnamed <- has(paste0(
    "\\b(?:correct|adjust)\\w*\\s+(?:\\w+\\s+){0,3}for\\s+(?:the\\s+)?(?:multiple|multiplicity|family-?wise)|",
    "\\bmultiple[- ](?:comparisons?|testing|tests?)[- ](?:correct|adjust)"))
  not_p <- has(paste0(
    "\\b(?:not|never)\\s+(?:\\w+[- ]){0,2}(?:correct|adjust)(?:ed|ing)?\\b|",
    "\\b(?:no|without)\\s+(?:\\w+[- ]){0,3}(?:correct|adjust)|",
    "\\b(?:correct|adjust)\\w*\\s+(?:the\\s+|our\\s+)?(?:alpha|\u03b1|significance\\s+(?:level|threshold|criterion)|threshold|critical)|",
    "\\b(?:alpha|\u03b1|significance\\s+(?:level|threshold|criterion))(?:\\s+\\w+){0,3}\\s+(?:correct|adjust)"))
  named <- vapply(methods, has, logical(nrow(tx)))
  named <- matrix(named, nrow = nrow(tx)) & about & !not_p
  unnamed <- unnamed & !not_p
  rows <- split(seq_len(nrow(tx)), tx$paper_id)
  vapply(rows, function(i) {
    found <- names(methods)[colSums(named[i, , drop = FALSE]) > 0]
    if (length(found)) paste(found, collapse = ", ") else if (any(unnamed[i])) "" else NA_character_
  }, character(1))
}

# For statcheck's rows (t-tests, and F-tests with one degree of freedom in the
# numerator, which are a t squared): whether the reported p fits a one-sided test
# in either direction, within the rounding of the reported statistic and p:
# half the two-sided p, or 1 minus that half for an effect against the predicted
# direction (p = .973 for t = -1.93, mp20202474; #695, point 5). No two-sided p
# can reach the second value, so it hides no reporting error. NA where it does
# not apply.
.stat_one_sided_fits <- function(table) {
  n <- nrow(table)
  out <- rep(NA, n)
  if (!n) return(out)
  half <- .stat_half_units(table$raw)
  for (i in seq_len(n)) {
    type <- table$test_type[i]
    df1 <- suppressWarnings(as.numeric(table$df1[i])); df2 <- suppressWarnings(as.numeric(table$df2[i]))
    tv <- abs(suppressWarnings(as.numeric(table$test_value[i])))
    rp <- suppressWarnings(as.numeric(table$reported_p[i]))
    if (is.na(tv) || is.na(rp) || is.na(df2) || !(type == "t" || (type == "F" && isTRUE(df1 == 1)))) next
    # the statistic's possible values, given its rounding, and the two-sided p
    lo <- max(0, tv - half$test[i]); hi <- tv + half$test[i]
    p2 <- if (type == "t") 2 * stats::pt(-c(hi, lo), df2) else
      stats::pf(c(hi, lo), 1, df2, lower.tail = FALSE)
    ranges <- list(p2 / 2, rev(1 - p2 / 2))
    comp <- as.character(table$p_comp[i])
    fits <- vapply(ranges, function(r) {
      if (identical(comp, "<")) return(r[1] < rp)
      if (identical(comp, ">")) return(r[2] > rp)
      r[1] <= rp + half$p[i] && r[2] >= rp - half$p[i]
    }, logical(1))
    out[i] <- any(fits)
  }
  out
}
