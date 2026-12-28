#' Check Stats
#'
#' @param text the search table (or list of paper objects)
#' @param ... arguments to pass to statcheck()
#'
#' @return a table of statistics. `raw` is the test as statcheck reads it: some tests are put into APA style first, such as "F1,97 = 7.80; P = .006" into "F(1, 97) = 7.80, p = .006"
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
  text <- .stat_formatted_text(text)

  # statcheck finds a test only where a number, a comma and a p-value (or "ns")
  # follow each other: its pattern, RGX_NHST, ends with this. Most sentences with
  # a number have no such place, and calling statcheck for each of them took half
  # of the time or more. It gives all p-values unless AllPValues equals FALSE
  subtexts <- .statcheck_text(text$text)
  if (isFALSE(args$AllPValues %||% FALSE)) {
    keep <- grepl("\\d\\s?,\\s?([^a-z]n\\.?s|p\\s?[<>=])", subtexts, perl = TRUE)
    text <- text[keep, ]
    subtexts <- subtexts[keep]
  }

  n <- nrow(text)
  if (n == 0) {
    return(data.frame())
  }

  # set up progress bar ----
  pb <- pb(n, "Checking stats [:bar] :current/:total :elapsedfull")

  subchecks <- lapply(seq_along(text$text), \(i) {
    subtext <- subtexts[[i]]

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

# Sentences in the form statcheck reads:
# - the 2 of a chi-squared as a plain "2". statcheck does not know the sign for
#   it, so "\u03c7\u00b2(1) = 3.20, p = .07" was no test;
# - Unicode "\u2264" and "\u2265" as "<" and ">", so statcheck parses them and
#   .statcheck_raw() restores the printed operator;
# - the p of a partial eta (or omega, or epsilon) squared before its 2.
#   statcheck takes every "p = .11" for a p-value, also the end of
#   "\u03b72 p = .11", so a sentence with one test and its effect size had two
#   p-values, and the `apa_factor` of the test was 0.5. Some papers print the
#   mathematical letter, or a Latin one that looks like eta. "\u03b52 p = .04"
#   with a plain 2 and a space is left: it can be the p-value of an allele of APOE;
# - the degrees of freedom in brackets (.df_brackets());
# - a small p, a comma before it, and no "MSE = 0.02" between the test and its p;
# - a decimal comma ("t(89) = 2,35, p = .021") as a point;
# - "p = 1.23e-05" as a decimal number. statcheck rounds to the digits after the
#   point, here two, and took every such p for an error.
# And a t at the end of a word is taken out of its reach: "chi-square test(4) =
# 10.2" is no t(4).
.statcheck_text <- function(x) {
  # statcheck stops at an exponent with a true minus, and every other result of
  # the sentence was lost with it
  x <- .stat_numeric_text(x) |>
    chartr("\u2264\u2265", "<>", x = _) |>
    .plain_exponent() |>
    gsub("(\\bt\\s*\\(\\s*\\d+(?:\\.\\d+)?\\s*\\)\\s*=\\s*)([\u2212-])([ \t]+)(?=\\d)",
         "\\1\\3\\2", x = _, perl = TRUE) |>
    gsub("[,;]\\s*MS[Ee]?\\s*=\\s*[\\d.,]*\\d(?=\\s*[,;])", "", x = _, perl = TRUE) |>
    .df_brackets() |>
    gsub(paste0(.chi_letter, "(\\s?)\u00b2"), "\\1\\22", x = _, perl = TRUE) |>
    gsub(paste0("([\u03b7\u019e\u0220\u0273\U0001D6C8\U0001D702\U0001D73C\U0001D776\U0001D7B0\u03c9\U0001D714]|\u03b5(?!\\s?2\\s))",
                "\\s?([2\u00b2])\\s?_?[pP](?=\\s?[<>=\u2264\u2265])"), "\\1p\\2", x = _, perl = TRUE) |>
    gsub("(?<=\\d)\\s*;\\s*(?=[pP]\\s?[<>=])", ", ", x = _, perl = TRUE) |>
    gsub("(?<![\\w.])P(?=\\s?[<>=])", "p", x = _, perl = TRUE) |>
    gsub("([=<>]\\s?[-\u2212\u2013]?\\d+),(?=\\d{1,2}\\s*,\\s*p\\s?[<>=])", "\\1.", x = _, perl = TRUE) |>
    gsub("(?<=[a-z])(?<![tT][- \u2010-\u2013][tT]es)t(?=\\s?\\()", "t:", x = _, perl = TRUE)
  i <- grep(.sci_p, x, perl = TRUE)
  if (length(i)) {
    m <- gregexpr(.sci_p, x[i], perl = TRUE)
    regmatches(x[i], m) <- lapply(regmatches(x[i], m), .sci_decimal)
  }
  x
}
# (not the x of "index\u00b2(1)")
.chi_letter <- "([\u03c7\u03a7\uab53\U0001D712\U0001D6D8\U0001D74C]|(?<![a-z])(?:[Xx]|[Cc]hi))"

# a p-value in scientific notation, after its sign
.sci_p <- paste0(
  "(?i)(?<![\\w.])[pP]\\s*[<=>\u2264\u2265]\\s*\\K[1-9](?:\\.\\d+)?\\s*",
  "(?:e|[x\u00d7*]\\s*10\\s*\\^?)\\s*[-\u2212\u2013]\\s*\\d{1,3}(?![\\da-z]|\\.\\d)"
)

# an exponent with a true minus or a dash, "6.46e\u22123", as "6.46e-3"
.plain_exponent <- function(x) {
  gsub("(?<=\\d)\\s?([eE])\\s?[\u2212\u2013\u2010\u2011]\\s?(?=\\d)", "\\1-", x, perl = TRUE)
}

# "1.20e-4" or "1.09 × 10−4" as "0.000120" / "0.000109", keeping trailing zeros
.sci_decimal <- function(p) {
  power <- suppressWarnings(as.integer(sub("^.*[-\u2212\u2013]\\s*", "", p, perl = TRUE)))
  digits <- sub("\\.", "", sub("^([1-9](?:\\.\\d+)?).*$", "\\1", p, perl = TRUE))
  use <- !is.na(power) & power >= 1L & power <= 307L
  out <- p
  if (any(use)) out[use] <- paste0("0.", strrep("0", power[use] - 1L), digits[use])
  out
}

# statcheck's `raw` with the sign, and the small p, that the paper prints
.statcheck_raw <- function(raw, printed) {
  back <- gsub(paste0(.chi_letter, "(\\s?)2"), "\\1\\2\u00b2", raw, perl = TRUE)
  in_print <- vapply(raw, \(r) grepl(r, printed, fixed = TRUE), logical(1), USE.NAMES = FALSE)
  back_in_print <- vapply(back, \(r) grepl(r, printed, fixed = TRUE), logical(1), USE.NAMES = FALSE)
  raw <- ifelse(!in_print & back_in_print, back, raw)
  printed_norm <- .plain_exponent(printed)
  sci_hits <- regmatches(printed_norm, gregexpr(.sci_p, printed_norm, perl = TRUE))[[1]]
  sci_map <- list()
  for (p in unique(sci_hits)) {
    dec <- .sci_decimal(p)
    if (!identical(dec, p)) sci_map[[dec]] <- c(sci_map[[dec]], p)
  }
  escape_re <- function(s) gsub("([][\\\\^$.|?*+(){}])", "\\\\\\1", s)
  cursor <- 0L
  for (idx in seq_along(raw)) {
    r <- raw[[idx]]
    if (is.na(r)) next
    m_dec <- regexec("^(.*[<=>\u2264\u2265]\\s*)(0\\.\\d+)$", r, perl = TRUE)
    parts <- regmatches(r, m_dec)[[1]]
    if (length(parts) == 3L && parts[[3L]] %in% names(sci_map)) {
      alts <- c(parts[[3L]], sci_map[[parts[[3L]]]])
      p_pat <- paste0("(?:", paste(vapply(alts, escape_re, ""), collapse = "|"), ")")
      prefix_esc <- escape_re(parts[[2L]])
      prefix_esc <- gsub("\\.", "[.\u00b7\u2022\u2219\u22c5]", prefix_esc, fixed = TRUE)
      prefix_esc <- sub("([=<>])\\s*([-\u2212])", "\\1\\\\s*[-\u2212]\\\\s*", prefix_esc, perl = TRUE)
      prefix_esc <- gsub("<", "[<\u2264]", prefix_esc, fixed = TRUE)
      prefix_esc <- gsub(">", "[>\u2265]", prefix_esc, fixed = TRUE)
      esc <- paste0(prefix_esc, p_pat)
    } else {
      esc <- escape_re(r)
      esc <- gsub("\\.", "[.\u00b7\u2022\u2219\u22c5]", esc, fixed = TRUE)
      esc <- sub("([=<>])\\s*([-\u2212])", "\\1\\\\s*[-\u2212]\\\\s*", esc, perl = TRUE)
      esc <- gsub("<", "[<\u2264]", esc, fixed = TRUE)
      esc <- gsub(">", "[>\u2265]", esc, fixed = TRUE)
    }
    m <- regexpr(esc, substring(printed_norm, cursor + 1L), perl = TRUE)
    if (m > 0L) {
      start <- cursor + m
      len <- attr(m, "match.length")
      raw[[idx]] <- substr(printed_norm, start, start + len - 1L)
      cursor <- start + len - 1L
    } else if (length(parts) == 3L && parts[[3L]] %in% names(sci_map)) {
      raw[[idx]] <- paste0(parts[[2L]], sci_map[[parts[[3L]]]][[1L]])
    }
  }
  raw
}

# For statcheck's rows (t- and F-tests): whether the reported p fits when
# statcheck's reading of the test is too strict, within the rounding of the
# statistic and the p (#695, point 6):
# - a statistic written with "<" or ">" is a bound, not a value: "F(1, 104) <
#   0.01, p = .939" fits, as every F below 0.01 gives a p above .92;
# - an F-test for equal variances (a variance ratio, as R's var.test() gives it)
#   reports a two-sided p, twice statcheck's: in a sentence about equal
#   variances or a variance ratio, twice the p fits, of the smaller tail when the
#   ratio is below 1. Levene's test is an ordinary F with a one-tailed p, which
#   statcheck reads right.
# NA where neither applies, and for p = .000, which is always an error.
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
    if (is.na(tv) || rp %in% c(NA, 0) || is.na(df2) || !type %in% c("t", "F") || (type == "F" && is.na(df1))) next
    raw <- .statcheck_text(as.character(table$raw[i]))
    tcomp <- as.character(table$test_comp[i] %||% "=")
    bound <- tcomp %in% c("<", ">")
    variance <- type == "F" && grepl(var_sentence, as.character(table$text[i] %||% ""), ignore.case = TRUE, perl = TRUE)
    if (!bound && !variance) next
    test_txt <- sub("^.*?[=<>]\\s*", "", sub(",\\s*[pP]\\s*[=<>].*$", "", raw), perl = TRUE)
    p_txt <- sub("^.*[pP]\\s*[=<>]\\s*", "", raw, perl = TRUE)
    d_t <- decimals(test_txt); d_p <- decimals(p_txt)
    half_t <- 0.5 * 10^-d_t
    # the statistic's possible values
    rng <- if (identical(tcomp, "<")) c(0, tv) else if (identical(tcomp, ">")) c(tv, Inf)
           else c(max(0, tv - half_t), tv + half_t)
    p_rng <- sort(c(p_of(type, df1, df2, rng[1]), p_of(type, df1, df2, rng[2])))
    if (variance) {
      two_sided <- 2 * pmin(p_rng, 1 - p_rng)
      p_rng <- c(min(two_sided), if (p_rng[1] <= .5 && p_rng[2] >= .5) 1 else max(two_sided))
    }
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

# "one-tailed", "one-sided" (with any of the hyphens that PDFs hold) or a
# directional test, but not "no one-tailed tests" or "non-directional hypotheses"
.one_sided_words <- paste0(
  "(?<!\\bno )(?<!\\bnot )(?<!\\bnon[- ])\\b(?:(?:one|1)[- \u2010-\u2013]?(?:tailed|sided)|directional\\s+(?:tests?|hypothes[ie]s|predictions?))\\b|",
  "\\b(?:tests?|hypothes[ie]s)\\s+(?:were|was)\\s+directional\\b")
.two_sided_words <- "\\b(?:two|2)[- \u2010-\u2013]?(?:tailed|sided)\\b"

# Whether a paper says its tests are one-sided, anywhere in its text (excluding
# the reference list): statcheck reads one sentence at a time, and "All tests
# were one-sided" in the Method left the results later flagged (#695, point 5).
# A named logical by paper_id.
.paper_says_one_sided <- function(paper) {
  tx <- .non_ref_text_rows(paper)
  if (!is.data.frame(tx) || !nrow(tx) || !"text" %in% names(tx)) {
    return(stats::setNames(logical(0), character(0)))
  }
  says <- grepl(.one_sided_words, tx$text, ignore.case = TRUE, perl = TRUE)
  out <- tapply(says, tx$paper_id, any)
  stats::setNames(as.logical(out), names(out))
}

# For statcheck's rows (t-tests, and F-tests with one degree of freedom in the
# numerator, which are a t squared): whether the reported p fits a one-sided test
# in either direction, within the rounding of the reported statistic and p:
# half the two-sided p, or 1 minus that half for an effect against the predicted
# direction (p = .973 for t = -1.93, mp20202474; #695, point 5). No two-sided p
# given with "=" can reach the second value, so it hides no reporting error. "p >
# .05" fits it for every t, so there it counts only if the test's own sentence
# says that it is one-sided. NA where it does not apply, and for p = .000, which
# is always an error.
.stat_one_sided_fits <- function(table) {
  n <- nrow(table)
  out <- rep(NA, n)
  if (!n) return(out)
  decimals <- function(s) {
    s <- sub("^[^0-9.]*", "", s)
    ifelse(grepl("\\.", s), nchar(sub("^[^.]*\\.", "", sub("[^0-9.].*$", "", s))), 0L)
  }
  own_words <- grepl(.one_sided_words, table$text %||% rep("", n), ignore.case = TRUE, perl = TRUE)
  for (i in seq_len(n)) {
    type <- table$test_type[i]
    df1 <- suppressWarnings(as.numeric(table$df1[i])); df2 <- suppressWarnings(as.numeric(table$df2[i]))
    tv <- abs(suppressWarnings(as.numeric(table$test_value[i])))
    rp <- suppressWarnings(as.numeric(table$reported_p[i]))
    if (is.na(tv) || rp %in% c(NA, 0) || is.na(df2) || !(type == "t" || (type == "F" && isTRUE(df1 == 1)))) next
    raw <- .statcheck_text(as.character(table$raw[i]))
    test_txt <- sub("^.*?[=<>]\\s*", "", sub(",\\s*[pP]\\s*[=<>].*$", "", raw), perl = TRUE)
    p_txt <- sub("^.*[pP]\\s*[=<>]\\s*", "", raw, perl = TRUE)
    d_t <- decimals(test_txt); d_p <- decimals(p_txt)
    # the statistic's possible values, given its rounding, and the two-sided p
    lo <- max(0, tv - 0.5 * 10^-d_t); hi <- tv + 0.5 * 10^-d_t
    p2 <- if (type == "t") 2 * stats::pt(-c(hi, lo), df2) else
      stats::pf(c(hi, lo), 1, df2, lower.tail = FALSE)
    comp <- as.character(table$p_comp[i])
    ranges <- list(p2 / 2)
    if (!identical(comp, ">") || rp >= .5 || own_words[i]) ranges <- c(ranges, list(rev(1 - p2 / 2)))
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

# The sentence of each of statcheck's rows. Its text can hold several, as a
# caption does
.stat_sentence <- function(table) {
  end <- "(?<=[.!?])(?<!\\bvs\\.|\\bcf\\.|\\bal\\.|\\bFigs?\\.|\\bExps?\\.|\\b[A-Z]\\.)\\s+(?=[A-Z])"
  vapply(seq_len(nrow(table)), function(i) {
    s <- strsplit(table$text[[i]], end, perl = TRUE)[[1]]
    own <- grepl(.statcheck_text(table$raw[[i]]), .statcheck_text(s), fixed = TRUE)
    if (any(own)) paste(s[own], collapse = " ") else table$text[[i]]
  }, character(1))
}

# A correction for sphericity. Greenhouse alone can be a gas, and Huynh another
# author
.sphericity_words <- paste0(
  "Greenhouse\\W{0,3}(?:and\\s+|&\\s+)?Geis+er|Geis+er\\W{0,3}(?:and\\s+|&\\s+)?Greenhouse|",
  "Huy(?:nh|hn)\\W{0,3}(?:and\\s+|&\\s+)?Feldt|\\bG-?G[- ]correct|",
  "\\bcorrect\\w*\\s+for\\s+(?:\\w+\\s+(?:of\\s+)?){0,2}(?:non-?)?sphericity")

# For statcheck's rows: whether the sentence of the test names a correction that
# makes the p larger than the one of the test alone, and the reported p is. For
# several tests: not "a Bonferroni-corrected alpha level", which leaves the p as
# it is, and not "p = .03, not corrected for multiple comparisons". For
# sphericity, also by its epsilon ("p = .021, \u03b5 = .78"): see .stat_sphericity_fits().
.stat_corrected_fits <- function(table) {
  sentence <- .stat_sentence(table)
  has <- function(pattern, x = sentence) grepl(pattern, x, ignore.case = TRUE, perl = TRUE)
  p_text <- gsub(paste0("(?:\\w+[- ])?(?:adjusted|corrected)\\s+(?:significance\\s+)?(?:level|threshold|criterion|alpha|\u03b1)|",
                        "(?:level|threshold|criterion|alpha|\u03b1)\\s+(?:was\\s+|were\\s+)?(?:\\w+[- ])?(?:adjusted|corrected)|",
                        "\\b(?:not|no|without)\\s+(?:any\\s+)?(?:Bonferroni[- ])?(?:adjust|correct)\\w*(?:\\s+for\\s+\\w+)?"),
                 "", sentence, ignore.case = TRUE, perl = TRUE)
  several <- has(paste0("\\b(?:Tukey|Bonferroni|Holm\\b|Hochberg|Sidak|Scheff[e\u00e9]|Games[- \u2013]Howell|Dunnett|",
                        "(?:Newman|Student)[- \u2013]+(?:Newman[- \u2013]+)?Keuls|FDR\\b|false\\s+discovery|FWER?\\b|family-?\\s?wise)|\u0160id\u00e1k|",
                        "\\b(?:adjusted|corrected)\\s+p\\b|small[- ]volume\\s+correct|",
                        "\\b(?:adjust|correct)\\w*\\s+for\\s+(?:multiplicity|\\w+\\s+(?:comparisons|tests|testing))|",
                        "\\bp\\s?[-_]?(?:adj|corr|bonf|tukey|holm)"), p_text)
  # "ns" has no value. It is as if above .05
  larger <- table$reported_p > table$computed_p | table$p_comp %in% "ns"
  sphericity <- has(.sphericity_words) | has("(?:[\u03b5\u03f5]|\\bepsilon)\\s*=")
  (several & larger) | (sphericity & .stat_sphericity_fits(table))
}

# For statcheck's rows: whether the p of an F-test can be corrected for sphericity
# (Greenhouse-Geisser, Huynh-Feldt), next to the degrees of freedom as they were
# before: it is above the p of the test alone, up to that of the strongest
# correction, which divides both of them by the first.
.stat_sphericity_fits <- function(table) {
  strongest <- suppressWarnings(stats::pf(table$test_value, 1, table$df2 / table$df1, lower.tail = FALSE))
  table$test_type %in% "F" & table$df1 > 1 & table$df1 %% 1 == 0 &
    table$reported_p > table$computed_p & table$reported_p < strongest
}
