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

  # statcheck finds a test only where a number, a comma and a p-value (or "ns")
  # follow each other: its pattern, RGX_NHST, ends with this. Most sentences with
  # a number have no such place, and calling statcheck for each of them took half
  # of the time or more. It gives all p-values unless AllPValues equals FALSE
  if (isFALSE(args$AllPValues %||% FALSE)) {
    text <- text[grepl("\\d\\s?,\\s?([^a-z]n\\.?s|p\\s?[<>=])", text$text, perl = TRUE), ]
  }

  n <- nrow(text)
  if (n == 0) {
    return(data.frame())
  }

  # set up progress bar ----
  pb <- pb(n, "Checking stats [:bar] :current/:total :elapsedfull")

  subchecks <- lapply(seq_along(text$text), \(i) {
    subtext <- .statcheck_text(text$text[[i]])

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
    # the test as the paper prints it
    if (!is.null(sc$raw)) sc$raw <- .statcheck_raw(sc$raw, text$text[[i]])
    sc$source <- i

    return(sc)
  })
  checks <- do.call(rbind, subchecks)

  if (nrow(checks) == 0) {
    return(checks)
  }

  text$source <- seq_along(text$text)

  stat_table <- dplyr::left_join(checks, text, by = "source")
  rownames(stat_table) <- NULL

  stat_table[, 2:ncol(stat_table)]
}

# A sentence in the form statcheck reads:
# - the 2 of a chi-squared as a plain "2". statcheck does not know the sign for
#   it, so "\u03c7\u00b2(1) = 3.20, p = .07" was no test;
# - the p of a partial eta (or omega, or epsilon) squared before its 2.
#   statcheck takes every "p = .11" for a p-value, also the end of
#   "\u03b72 p = .11", so a sentence with one test and its effect size had two
#   p-values, and the `apa_factor` of the test was 0.5. Some papers print the
#   mathematical letter, or a Latin one that looks like eta.
.statcheck_text <- function(x) {
  if (is.na(x)) return(x)
  x |>
    gsub(paste0(.chi_letter, "(\\s?)\u00b2"), "\\1\\22", x = _, perl = TRUE) |>
    gsub(paste0("([\u03b7\u019e\u0220\u0273\U0001D702\u03c9\U0001D714\u03b5])",
                "\\s?([2\u00b2])\\s?_?[pP](?=\\s?[<>=\u2264\u2265])"), "\\1p\\2", x = _, perl = TRUE)
}
.chi_letter <- "([\u03c7\u03a7Xx\uab53\U0001D712\U0001D6D8\U0001D74C]|[Cc]hi)"

# statcheck's `raw` with the sign that the paper prints
.statcheck_raw <- function(raw, printed) {
  back <- gsub(paste0(.chi_letter, "(\\s?)2"), "\\1\\2\u00b2", raw, perl = TRUE)
  in_print <- vapply(raw, \(r) grepl(r, printed, fixed = TRUE), logical(1), USE.NAMES = FALSE)
  back_in_print <- vapply(back, \(r) grepl(r, printed, fixed = TRUE), logical(1), USE.NAMES = FALSE)
  ifelse(!in_print & back_in_print, back, raw)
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
  decimals <- function(s) {
    s <- sub("^[^0-9.]*", "", s)
    ifelse(grepl("\\.", s), nchar(sub("^[^.]*\\.", "", sub("[^0-9.].*$", "", s))), 0L)
  }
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
    raw <- as.character(table$raw[i])
    tcomp <- as.character(table$test_comp[i] %||% "=")
    bound <- tcomp %in% c("<", ">")
    variance <- type == "F" && grepl(var_sentence, as.character(table$text[i] %||% ""), ignore.case = TRUE, perl = TRUE)
    if (!bound && !variance) next
    test_txt <- sub("^.*?[=<>]\\s*", "", sub(",\\s*[pP]\\s*[=<>].*$", "", raw), perl = TRUE)
    p_txt <- sub("^.*[pP]\\s*[=<>]\\s*", "", raw, perl = TRUE)
    d_t <- decimals(test_txt); d_p <- decimals(p_txt)
    half_t <- 0.5 * 10^-d_t
    # the statistic's possible values
    rng <- if (identical(tcomp, "<")) c(0, tv + half_t) else if (identical(tcomp, ">")) c(max(0, tv - half_t), Inf)
           else c(max(0, tv - half_t), tv + half_t)
    p_rng <- sort(c(p_of(type, df1, df2, rng[1]), p_of(type, df1, df2, rng[2])))
    if (variance) p_rng <- pmin(1, 2 * p_rng)
    comp <- as.character(table$p_comp[i])
    out[i] <- if (identical(comp, "<")) p_rng[1] < rp
              else if (identical(comp, ">")) p_rng[2] > rp
              else {
                half_p <- 0.5 * 10^-max(d_p, 1)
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
  decimals <- function(s) {
    s <- sub("^[^0-9.]*", "", s)
    ifelse(grepl("\\.", s), nchar(sub("^[^.]*\\.", "", sub("[^0-9.].*$", "", s))), 0L)
  }
  for (i in seq_len(n)) {
    type <- table$test_type[i]
    df1 <- suppressWarnings(as.numeric(table$df1[i])); df2 <- suppressWarnings(as.numeric(table$df2[i]))
    tv <- abs(suppressWarnings(as.numeric(table$test_value[i])))
    rp <- suppressWarnings(as.numeric(table$reported_p[i]))
    if (is.na(tv) || is.na(rp) || is.na(df2) || !(type == "t" || (type == "F" && isTRUE(df1 == 1)))) next
    raw <- as.character(table$raw[i])
    test_txt <- sub("^.*?[=<>]\\s*", "", sub(",\\s*[pP]\\s*[=<>].*$", "", raw), perl = TRUE)
    p_txt <- sub("^.*[pP]\\s*[=<>]\\s*", "", raw, perl = TRUE)
    d_t <- decimals(test_txt); d_p <- decimals(p_txt)
    # the statistic's possible values, given its rounding, and the two-sided p
    lo <- max(0, tv - 0.5 * 10^-d_t); hi <- tv + 0.5 * 10^-d_t
    p2 <- if (type == "t") 2 * stats::pt(-c(hi, lo), df2) else
      stats::pf(c(hi, lo), 1, df2, lower.tail = FALSE)
    ranges <- list(p2 / 2, rev(1 - p2 / 2))
    comp <- as.character(table$p_comp[i])
    fits <- vapply(ranges, function(r) {
      if (identical(comp, "<")) return(r[1] < rp)
      if (identical(comp, ">")) return(r[2] > rp)
      half <- 0.5 * 10^-max(d_p, 1)
      r[1] <= rp + half && r[2] >= rp - half
    }, logical(1))
    out[i] <- any(fits)
  }
  out
}
