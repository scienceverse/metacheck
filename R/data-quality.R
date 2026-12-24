# -- Data-quality checks (native, used by data_validate) -----------------------
#
# Clean-room reimplementations of common data-screening checks. Each returns a
# list(problem = <logical>, message = <chr>, values = <flagged values or NULL>),
# so callers can treat them uniformly. Deliberately dependency-free base R (the
# equivalent checks in the dataReporter package are GPL-2 and pull in
# robustbase + an S3 framework; the logic itself is small, so we own it here).

# Conventional numeric codes that disguise missingness in shared data. These are
# only ever flagged when they sit OUTSIDE the column's real data (a scale's valid
# range, or far from the bulk) -- the list nominates candidates; the "detached
# from the data" test in data_check_scale_values decides. So codes that are
# plausible real values (97 in a 0-100 score, 99 in an age) do not fire unless
# they are genuinely out of place.
#
# Three real-world families, scaled by field width:
#   - 9x-block: consecutive high codes for don't-know / refused / not-applicable
#     (memisc 97/98/99; SPSS defaults; many social-science surveys)
#   - repeated-digit 8- and 7-families (Statistics Canada, WVS: 8=DK, 7=skip)
#   - extreme repeated placeholders at wide widths
# Deliberately EXCLUDED: single digits 7/8/9 (valid Likert points -- the scale
# detector catches an out-of-range 9 in context), -1 (very often a legitimate
# score, e.g. a difference score or a bipolar scale point), and single-digit
# negatives -7/-8/-9 (legitimate values on bipolar -k..k rating scales).
# Only -99 and -999 are kept from the negative family: they are the two forms
# actually attested as common user codings (SPSS/Stata guidance); the wider and
# 9x/8x negative variants had no source and are omitted.
.data_missing_sentinels <- c(
  # 9x-block (don't know / refused / not applicable)
  97, 98, 99,
  997, 998, 999,
  9997, 9998, 9999,
  99997, 99998, 99999,
  # repeated-digit 8- and 7-families
  88, 888, 8888, 88888,
  77, 777, 7777, 77777,
  # extreme repeated placeholders at wide field widths
  999999, 888888, 777777, 99999999,
  # the two attested negative codings
  -99, -999
)

# Could an out-of-scale value `v` be a keying TYPO of an in-scale value? Returns
# the most plausible intended value (inside [lo, hi]) or NA. Covers the common
# fat-finger patterns: a repeated digit (33 -> 3, 55 -> 5), a doubled/trailing
# digit (25 -> 2 or 5), a dropped/added minus, or an extra leading digit.
.scale_typo_of <- function(v, lo, hi) {
  # (v %in% lo:hi wrote out every whole number in the range)
  if (is.na(v) || (v >= lo && v <= hi && (v - lo) == round(v - lo))) return(NA_integer_)
  cand <- integer(0)
  av <- abs(v)
  # The digit-manipulation candidates below (each single digit; drop the
  # leading/trailing digit) only make sense for an INTEGER-valued typo (a `33`
  # keyed instead of `3`) -- restricted to whole-number v, since as.character()
  # on a non-integer includes the literal decimal point ("3.5" -> "3", ".",
  # "5"), and as.integer(".") throws "NAs introduced by coercion". Confirmed as
  # a real, reachable warning: data_check_scale_values() passes every
  # out-of-range value here regardless of whether it is a whole number, so a
  # column with a stray decimal value (e.g. 3.5 on an otherwise-integer 1-7
  # scale) hit this on every run.
  if (v == round(v)) {
    # the decimal digits: as.character(1e5) is "1e+05", whose "1e+0" read as 1,
    # so 100000 was "a typo of 1" (U59)
    av_chr <- format(av, scientific = FALSE, trim = TRUE)
    ds <- strsplit(av_chr, "")[[1]]
    if (length(ds) >= 2) {
      # each single digit (33->3, 25->2 or 5, 105->1/0/5)
      cand <- c(cand, as.integer(ds))
      # drop the leading digit (25 -> 5, 105 -> 5), drop the trailing (25 -> 2)
      cand <- c(cand, as.integer(substring(av_chr, 2)),
                as.integer(substring(av_chr, 1, nchar(av_chr) - 1)))
    }
  }
  # sign flip (a -3 typed on a 1..7 scale, or a 3 that should be -3 on a bipolar)
  # -- still meaningful for a non-integer v, so not gated above.
  cand <- c(cand, -v)
  cand <- unique(cand[!is.na(cand)])
  inside <- cand[cand >= lo & cand <= hi]
  if (!length(inside)) return(NA_integer_)
  # prefer the candidate closest to v's magnitude order (single digit of v)
  inside[which.min(abs(inside - (av %% 10)))]
}

#' Flag values that fall outside a rating scale's valid range
#'
#' A rating scale (Likert / rating item) has a small set of consecutive valid
#' integer levels. Any value outside that set is a data problem, and this check
#' both flags it and, for each value, offers the most likely explanation:
#' \itemize{
#'   \item a **missing-data code** left as a number (a `-99` / `999` in the
#'     sentinel list, or a codebook-**declared** missing code) -- recode to `NA`;
#'   \item a **keying typo** of an in-scale value (a `33` for `3`, a `55` for
#'     `5`) -- the probable intended value is named;
#'   \item otherwise an **unexplained** out-of-range value to review.
#' }
#' The valid range is ground truth when `valid_values` / `valid_range` are
#' supplied (e.g. from a codebook), otherwise inferred by `.detect_likert_scale`.
#' A column that is not a rating scale (continuous, many-level, non-integer, too
#' few rows) has no fixed range and is not flagged here -- unbounded variables
#' (age, reaction time) have no principled "valid range" to violate.
#'
#' Ground truth is trusted only when it is actually PLAUSIBLE for this column's
#' data: at least `min_ground_truth_coverage` of the non-missing values must
#' already fall inside the declared range. A codebook/`.qsf` variable can be
#' mismatched to the wrong data column (a cross-study name collision, or a
#' Qualtrics timing/paradata column inheriting its question's response codes --
#' see the `.qsf` question-tag fallback in `match_column_labels()`); when that
#' happens the declared range explains almost none of the data, and trusting it
#' anyway turns nearly every real value into a false "out of range" flag. When
#' coverage is too low, ground truth is DISCARDED for this column (not merely
#' widened) and the range falls back to `.detect_likert_scale` inference, same
#' as if no ground truth had been supplied at all -- or, with `infer = FALSE`,
#' nothing is flagged for the column.
#'
#' This unifies the former `data_check_out_of_range` and
#' `data_check_miscoded_missing`: one detector run, one finding per column.
#'
#' @param x a numeric vector
#' @param sentinels candidate missing-data sentinel codes
#' @param declared optional codebook-declared missing codes (ground truth)
#' @param valid_values optional enumerated valid codes (ground truth)
#' @param valid_range optional `c(lo, hi)` valid range (ground truth)
#' @param n_max max number of values to list in the message
#' @param min_ground_truth_coverage minimum fraction of non-missing values that
#'   must already fall inside a declared `valid_values`/`valid_range` for it to
#'   be trusted; below this, ground truth is discarded in favour of inference
#' @param infer if `TRUE` (default), infer a rating-scale range from the data
#'   when no ground truth is supplied or it was discarded; if `FALSE`, flag
#'   nothing in that case. `codebook_check` uses `FALSE`: it reports only
#'   values outside a range the authors documented, never a guessed one.
#' @returns list(problem, message, values, lower, upper, classes) where `classes`
#'   labels each flagged value "missing", `"typo:<intended>"`, or "unexplained"
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' # a 7-point scale with two values outside it
#' data_check_scale_values(c(rep(1:7, 7), 99, 33))$message
data_check_scale_values <- function(x, sentinels = .data_missing_sentinels,
                                    declared = NULL, valid_values = NULL,
                                    valid_range = NULL, n_max = 10,
                                    min_ground_truth_coverage = 0.5,
                                    infer = TRUE) {
  none <- list(problem = FALSE, message = "", values = NULL,
               lower = NA_real_, upper = NA_real_, classes = character(0))
  if (!is.numeric(x)) return(none)
  xv <- x[!is.na(x) & !is.nan(x) & is.finite(x)]
  if (length(xv) == 0) return(none)
  declared_num <- if (!is.null(declared)) as.numeric(declared) else numeric(0)

  # -- Establish the valid range: ground truth, else inferred scale ------------
  interval <- FALSE   # TRUE: valid values are the interval [lo, hi]
  contiguous <- FALSE # TRUE: valid values are every whole number from lo to hi
  extra <- numeric(0) # documented codes for missing data: valid, not scale points
  if (!is.null(valid_values) && length(valid_values)) {
    vv <- sort(unique(as.numeric(valid_values)))
    vv <- vv[is.finite(vv)]
    if (length(vv) == 0) return(none)

    # A documented code for missing data (99 = "no answer") is a valid value,
    # but not a point of the scale: with it among the scale points, "1, 7, 99"
    # and "1 to 7, 99" became the scale 1-99 as soon as one value lay between
    # 7 and 99, so a 55 was not reported. Such a code is one that is declared
    # as missing or is in `sentinels`, and that does not continue the run of
    # whole numbers of the other codes (in 1 to 99, the 97 to 99 are points).
    miss_like <- vv %in% c(declared_num, sentinels)
    run <- cumsum(c(TRUE, diff(vv) != 1))
    detached <- miss_like & !(run %in% run[!miss_like])
    if (any(detached) && sum(!detached) >= 2L) {
      extra <- vv[detached]
      vv <- vv[!detached]
    }

    # Some codebooks carry only the labeled anchor points of a bounded rating
    # scale (e.g., 1/9 for a 1-9 semantic differential, or 1/5/9 when a middle
    # point is also labeled) rather than every level. If interior integer
    # values not in `vv` are actually present in the data, interpret that as a
    # contiguous scale range rather than a literal discrete code set -- otherwise
    # every unlisted interior value (2, 3, 4, 6, 7, 8) gets flagged as "outside"
    # a range whose own reported bounds (lo/hi = min/max(vv)) contain it.
    vv_int <- all(vv == round(vv))
    if (vv_int && length(vv) >= 2L && diff(range(vv)) >= 2L) {
      x_int <- sort(unique(xv[xv == round(xv)]))
      x_int <- x_int[!x_int %in% extra]
      contiguous <- any(x_int > min(vv) & x_int < max(vv) & !(x_int %in% vv))
    }
    valid_set <- vv

    lo <- min(valid_set); hi <- max(valid_set)
    if (!contiguous)
      contiguous <- all(valid_set == round(valid_set)) &&
        length(valid_set) >= 2L && all(diff(valid_set) == 1)

    # For contiguous non-negative rating scales, anchor a sparsely observed
    # floor to the natural start (0 when 0 is observed, otherwise 1).
    if (contiguous && lo >= 0) {
      x_int <- sort(unique(xv[xv == round(xv)]))
      natural_floor <- if (0 %in% x_int) 0 else 1
      if (lo > natural_floor && lo <= natural_floor + 2L) lo <- natural_floor
    }
  } else if (!is.null(valid_range) && length(valid_range) == 2 &&
             all(is.finite(valid_range))) {
    lo <- min(valid_range); hi <- max(valid_range)
    # A range with fractional bounds (1.5 to 4.5) is a continuous interval,
    # not a set of scale points: lo:hi made 1.5, 2.5, ... and the message's
    # "%d" stopped on it (U55). Whole-number bounds keep the scale points.
    interval <- lo != round(lo) || hi != round(hi)
    contiguous <- !interval
    valid_set <- c(lo, hi)
  } else {
    lo <- hi <- valid_set <- NULL   # signals "run inference below"
  }
  # the whole numbers from lo to hi are not written out: lo:hi for the codes
  # 1, 7 and 99999999 took 42 seconds
  in_scale <- function(v) {
    ok <- if (interval) v >= lo & v <= hi
          else if (contiguous) v >= lo & v <= hi & v == round(v)
          else v %in% valid_set
    ok | v %in% extra
  }

  # -- Ground truth must actually explain most of the data ---------------------
  # A declared range that covers only a small slice of the column is very likely
  # attached to the WRONG column (see the function doc), not evidence that most
  # of the data is broken. Discard it and fall back to inference rather than
  # flagging the majority of the column.
  if (!is.null(valid_set) && mean(in_scale(xv)) < min_ground_truth_coverage) {
    lo <- hi <- valid_set <- NULL
    interval <- FALSE
    extra <- numeric(0)
  }

  if (is.null(valid_set) && !isTRUE(infer)) return(none)
  if (is.null(valid_set)) {
    sc <- .detect_likert_scale(xv)
    if (is.null(sc)) return(none)          # not a scale -> no range to violate
    lo <- sc$lo; hi <- sc$hi
    contiguous <- TRUE
  }

  out <- sort(unique(xv[!in_scale(xv)]))
  if (length(out) == 0)
    return(list(problem = FALSE, message = "", values = NULL,
                lower = lo, upper = hi, classes = character(0)))

  # -- Classify each out-of-scale value ----------------------------------------
  classify <- function(v) {
    if (v %in% declared_num) return("missing")
    if (v %in% sentinels)    return("missing")
    typo <- .scale_typo_of(v, lo, hi)
    if (!is.na(typo))        return(paste0("typo:", typo))
    "unexplained"
  }
  classes <- vapply(out, classify, character(1))

  describe <- function(v, cls) {
    if (cls == "missing") sprintf("%s (looks like a missing-data code -> recode to NA)", v)
    else if (startsWith(cls, "typo:"))
      sprintf("%s (looks like a typo of %s)", v, sub("^typo:", "", cls))
    else sprintf("%s (outside the scale, cause unclear)", v)
  }
  shown_i <- seq_len(min(length(out), n_max))
  parts <- vapply(shown_i, function(i) describe(out[i], classes[i]), character(1))
  # format(), not "%d": the bounds of an interval are decimals (U55); whole
  # numbers print as before ("1-7")
  msg <- sprintf(
    "%d value%s outside the %s-%s scale: %s%s",
    length(out), plural(length(out)), format(lo), format(hi),
    paste(parts, collapse = ", "),
    if (length(out) > n_max) ", ..." else "")
  list(problem = TRUE, message = msg, values = out,
       lower = lo, upper = hi, classes = classes)
}

#' Flag Tukey (IQR) outliers in a numeric vector
#'
#' Values below Q1 - k*IQR or above Q3 + k*IQR. This is the symmetric boxplot
#' rule; a skew-aware (medcouple) variant can be added later.
#'
#' @param x a numeric vector
#' @param k IQR multiplier (default 1.5)
#' @param n_max max number of flagged values to list in the message
#' @returns list(problem, message, values, lower, upper)
#' @export
#' @keywords internal
#' @examples
#' data_check_outliers(c(10, 11, 9, 12, 10, 95))$message
data_check_outliers <- function(x, k = 1.5, n_max = 10) {
  none <- list(problem = FALSE, message = "", values = NULL,
               lower = NA_real_, upper = NA_real_)
  if (!is.numeric(x)) return(none)
  x <- x[!is.na(x) & !is.nan(x)]
  if (length(x) < 4) return(none)
  qs <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
  iqr <- qs[2] - qs[1]
  # both quartiles infinite (c(1, Inf, Inf, Inf)) gives Inf - Inf = NaN: no
  # spread, so no outliers (this stopped with "missing value where TRUE/FALSE
  # needed", U55)
  if (is.na(iqr) || iqr == 0) return(none)
  lower <- qs[1] - k * iqr
  upper <- qs[2] + k * iqr
  out <- unique(x[x < lower | x > upper])
  if (length(out) == 0)
    return(list(problem = FALSE, message = "", values = NULL,
                lower = lower, upper = upper))
  shown <- utils::head(sort(out), n_max)
  list(problem = TRUE,
       message = sprintf("%d outlier value%s outside [%.3g, %.3g]: %s%s",
                         length(out), plural(length(out)), lower, upper,
                         paste(signif(shown, 4), collapse = ", "),
                         if (length(out) > n_max) ", ..." else ""),
       values = out, lower = lower, upper = upper)
}

#' Flag a constant or near-constant column
#'
#' @param x a vector
#' @param threshold if the most common non-NA value covers at least this
#'   fraction, the column is near-constant
#' @returns list(problem, message, values)
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' data_check_constant(rep(1, 40))$message
data_check_constant <- function(x, threshold = 0.99) {
  x <- x[!is.na(x)]
  # (a level that no value has counted as a second value: "near-constant")
  if (is.factor(x)) x <- droplevels(x)
  if (length(x) == 0)
    return(list(problem = FALSE, message = "", values = NULL, near = FALSE))
  tab <- sort(table(x), decreasing = TRUE)
  top_frac <- tab[[1]] / length(x)
  if (length(tab) == 1)
    return(list(problem = TRUE,
                message = sprintf("Column is constant: every value is \"%s\".",
                                  names(tab)[1]),
                values = names(tab)[1], near = FALSE))
  if (top_frac >= threshold)
    return(list(problem = TRUE,
                message = sprintf("Near-constant: %.0f%% of values are \"%s\".",
                                 100 * top_frac, names(tab)[1]),
                values = names(tab)[1], near = TRUE))
  list(problem = FALSE, message = "", values = NULL, near = FALSE)
}

#' Flag a column with no observed values
#'
#' All values are NA (or, for text, blank/whitespace-only). Such a column
#' usually means a variable that never recorded anything or an export
#' artifact, and it is invisible to [data_check_constant()] which strips NAs.
#'
#' @param x a vector
#'   (data_check passes the values counted once by `.text_precount()`,
#'   which gives the same result)
#' @returns list(problem, message, values)
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' data_check_empty(c(NA, NA, NA))$message
data_check_empty <- function(x) {
  none <- list(problem = FALSE, message = "", values = NULL)
  # (the number of values of a column counted before, see .text_precount())
  n <- if (inherits(x, "text_counted")) x$length else length(x)
  if (n == 0) return(none)
  filled <- if (is.numeric(x)) !is.na(x) else {
    v <- .text_counts(x)$values    # each distinct value once (#554)
    !is.na(v) & nzchar(v)
  }
  if (any(filled)) return(none)
  list(problem = TRUE,
       message = sprintf("Column is empty: all %d value%s %s missing.",
                         n, plural(n), if (n == 1) "is" else "are"),
       values = NULL)
}

#' Does a column name look like an experimental design variable?
#'
#' Matches names built from design/condition tokens (condition, group,
#' treatment, arm, dose, manipulation, intervention), requiring a word
#' boundary so e.g. "charm" does not match "arm". Used to decide whether a
#' constant column is suspicious: a design variable with one value suggests
#' the file was filtered to a single condition before export.
#'
#' @param col a column name
#' @returns logical
#' @export
#' @keywords internal
#' @examples
#' data_check_design_name("condition")
#' data_check_design_name("rt")
data_check_design_name <- function(col) {
  grepl("(?i)(^|[._ -])(cond(ition)?|grp|group|treat(ment)?|arm|dose|manip(ulation)?|intervention)([._ -]|[0-9]|$)",
        col, perl = TRUE)
}

#' Flag an SPSS "Select Cases" filter variable
#'
#' SPSS's Select Cases dialog creates a 0/1 variable named `filter_$`
#' (mangled to `filter_.` or `filter_` by some importers). Its presence
#' matters to a re-user either way: if it is constant at 1 the file was
#' saved after deleting unselected cases, so the shared data are a
#' pre-filtered subset; if it varies, the reported analyses likely used only
#' the selected rows and the filter must be re-applied to reproduce them.
#'
#' @param col the column name
#' @param x the column's values
#' @returns list(problem, message, values)
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' data_check_spss_filter("filter_$", rep(1, 30))$problem
data_check_spss_filter <- function(col, x) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (!grepl("(?i)^filter_[$._]?$", col, perl = TRUE)) return(none)
  v <- suppressWarnings(as.numeric(x))
  v <- v[!is.na(v)]
  if (length(v) == 0) return(none)
  n_sel <- sum(v == 1)
  msg <- if (n_sel == length(v)) {
    "SPSS \"Select Cases\" filter variable: every row is selected (value 1), so the file appears to have been saved after deleting unselected cases -- the shared data are a pre-filtered subset of what was collected."
  } else {
    sprintf("SPSS \"Select Cases\" filter variable: %d of %d rows are selected (value 1). The reported analyses likely used only the selected rows; re-apply this filter to reproduce them.",
            n_sel, length(v))
  }
  list(problem = TRUE, message = msg,
       values = c(selected = n_sel, total = length(v)))
}

#' Flag categorical levels that differ only by letter case
#'
#' e.g. "Male" and "male" -- likely the same category entered inconsistently.
#'
#' @param x a character or factor vector
#'   (data_check passes the values counted once by `.text_precount()`,
#'   which gives the same result)
#' @returns list(problem, message, values)
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' data_check_case_issues(c("Male", "male", "Female"))$message
data_check_case_issues <- function(x) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (is.numeric(x)) return(none)
  x <- .text_counts(x, trim = FALSE)$values    # each distinct value once (#554)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x) == 0) return(none)
  lower <- tolower(x)
  dup <- lower[duplicated(lower)]
  if (length(dup) == 0) return(none)
  groups <- vapply(unique(dup), function(l)
    paste(x[lower == l], collapse = "/"), character(1))
  list(problem = TRUE,
       message = sprintf("Categories differing only by case: %s",
                         paste(groups, collapse = "; ")),
       values = groups)
}

#' Flag values with leading or trailing whitespace
#'
#' Padded values (e.g. "Male " vs "Male") silently split a category. Flags the
#' affected values in a character/factor column.
#'
#' @param x a character or factor vector
#'   (data_check passes the values counted once by `.text_precount()`,
#'   which gives the same result)
#' @returns list(problem, message, values)
#' @export
#' @keywords internal
#' @examples
#' data_check_whitespace(c("a", " b", "c "))$message
data_check_whitespace <- function(x) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (is.numeric(x)) return(none)
  x <- .text_counts(x, trim = FALSE)$values    # each distinct value once (#554)
  x <- x[!is.na(x)]
  padded <- x[x != trimws(x) & nzchar(trimws(x))]
  if (length(padded) == 0) return(none)
  list(problem = TRUE,
       message = sprintf("%d value%s with leading/trailing whitespace: %s",
                         length(padded), plural(length(padded)),
                         paste(utils::head(sprintf('"%s"', padded), 10),
                               collapse = ", ")),
       values = padded)
}

#' Flag a mostly-numeric column stored as text
#'
#' When a column read as character is mostly numbers but has a few values that
#' do not parse (e.g. "n/a", ">100", "50 approx"), those dirty cells forced the
#' whole column to text -- a data-quality problem in the source, not a read
#' error. A *fully* numeric text column is not flagged here: the file readers
#' auto-type clean numeric columns, so an all-numeric character column would
#' indicate a reader problem rather than a data problem.
#'
#' @param x a character or factor vector
#'   (data_check passes the values counted once by `.text_precount()`,
#'   which gives the same result)
#' @param threshold minimum fraction of non-empty values that must parse as
#'   numeric for the column to be considered "mostly numeric"
#' @param n_max max number of non-numeric values to list
#' @returns list(problem, message, values)
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' data_check_numeric_in_text(c("1", "2", "3", "see note", "5"))$problem
data_check_numeric_in_text <- function(x, threshold = 0.8, n_max = 10) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (is.numeric(x)) return(none)
  # each distinct value once, weighed by how often it occurs (#554)
  tc <- .text_counts(x)
  keep <- !is.na(tc$values) & nzchar(tc$values)
  x <- tc$values[keep]
  n <- tc$n[keep]
  if (sum(n) < 5) return(none)
  # Treat comma-decimals as numeric too (European formatting).
  num <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  frac_num <- sum(n[!is.na(num)]) / sum(n)
  # Mostly-but-not-fully numeric: contamination worth reporting.
  if (frac_num < threshold || frac_num >= 1) return(none)
  bad <- x[is.na(num)]
  list(problem = TRUE,
       # (rounded down: 999 numbers of 1,000 values are not "100%")
       message = sprintf("Column is %d%% numeric but %d value%s cannot be parsed: %s",
                         as.integer(floor(100 * frac_num)), length(bad), plural(length(bad)),
                         paste(utils::head(sprintf('"%s"', bad), n_max),
                               collapse = ", ")),
       values = bad)
}

#' Flag a problematic column name
#'
#' Column names travel: they become variable names in analysis scripts, chunk
#' labels and figure file names in generated codebooks, and keys in metadata
#' files. A name that contains characters that are illegal in file names
#' (`< > : " / \ | ? *`), control characters (tabs, newlines), leading/trailing
#' whitespace, or that runs to hundreds of characters cannot be used in those
#' places without modification -- tools either fail (e.g. a figure file cannot
#' be created on Windows) or silently rename the variable so it no longer
#' matches the shared data. Good practice is short names built from letters,
#' digits and underscores.
#'
#' Such names typically signal an upstream problem: a file whose header was not
#' parsed as intended (e.g. a whole header line captured as a single "name"),
#' or export settings that leaked formatting into the header.
#'
#' The length threshold is not arbitrary: 64 bytes is the maximum variable-name
#' length SPSS supports
#' (<https://www.ibm.com/docs/en/spss-statistics/32.0.0?topic=view-variable-names>),
#' and SAS and Stata cap names at 32 characters
#' (<https://www.stata.com/manuals/rlimits.pdf>), so a name over 64 characters
#' cannot be imported into any of the three major statistical packages without
#' being renamed -- after which it no longer matches the shared data or its
#' documentation. (DDI-Codebook's `var@name` documentation still notes names
#' are "usually up to eight characters, following the rules of SAS and SPSS" --
#' a legacy of those systems' old limits, not a modern recommendation, so DDI
#' imposes no constraint of its own.)
#'
#' This check only warns; nothing is renamed or dropped. (`convert_codebook()`
#' separately excludes columns whose name would push a generated figure's file
#' path past Windows' 260-character limit -- the one case where a name makes
#' rendering impossible; that budget depends on the output path, so it is
#' computed there, not here.)
#'
#' @param col_name the column name
#' @param max_chars names longer than this are flagged as excessively long;
#'   the default is SPSS's 64-byte maximum variable-name length (see Details)
#' @returns list(problem, message, values)
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' data_check_colname("this/is:an*illegal|name")$problem
#' data_check_colname("reaction_time")$problem
data_check_colname <- function(col_name, max_chars = 64L) {
  none <- list(problem = FALSE, message = "", values = NULL)
  nm <- as.character(col_name)
  if (length(nm) != 1 || is.na(nm)) return(none)

  issues <- character(0)
  # Characters that are illegal in Windows file names (and unsafe everywhere).
  illegal <- regmatches(nm, gregexpr('[<>:"/\\\\|?*]', nm))[[1]]
  # Control characters (tab, newline, carriage return, ...).
  ctrl <- regmatches(nm, gregexpr("[[:cntrl:]]", nm))[[1]]
  if (length(illegal) > 0)
    issues <- c(issues, sprintf("characters not allowed in file names (%s)",
                                paste(unique(sprintf('"%s"', illegal)),
                                      collapse = ", ")))
  if (length(ctrl) > 0)
    issues <- c(issues, sprintf("%d control character%s (tab/newline)",
                                length(ctrl), plural(length(ctrl))))
  if (nm != trimws(nm))
    issues <- c(issues, "leading/trailing whitespace")
  if (nchar(nm) > max_chars)
    issues <- c(issues, sprintf(
      "a length of %d characters (SPSS allows at most 64, SAS and Stata 32, so this name cannot be imported there without renaming)",
      nchar(nm)))
  if (length(issues) == 0) return(none)

  bad_chars <- unique(c(illegal, ctrl))
  list(problem = TRUE,
       message = sprintf(
         "Column name has %s. Such names break when reused as file names or in code; prefer short names of letters, digits and underscores.%s",
         paste(issues, collapse = "; "),
         if (length(bad_chars) > 0)
           " A name like this can also mean the file's header was not parsed as intended." else ""),
       values = if (length(bad_chars) > 0) bad_chars else NULL)
}

#' Flag column names that collide after sanitization
#'
#' Many tools replace the special characters in a variable name with `_` or
#' drop them: R's `make.names()`, SPSS/SAS/Stata on import, and generated
#' codebooks (section ids, figure file names). Two columns whose names differ
#' *only* in special characters -- e.g. the phoneme symbols `t'` and a
#' t-with-diacritic, which both sanitize to `t_` -- therefore become
#' indistinguishable the moment the data leave the original file, and links or
#' merged results silently point at the wrong variable. Identical duplicate
#' names collide trivially and are flagged too.
#'
#' The sanitization mirrored here (every character that is not a Unicode
#' letter or digit becomes `_`) is the one the codebook package uses for its
#' section ids, where collisions surface as pandoc "Duplicate identifier"
#' warnings.
#'
#' @param col_names character vector of a file's column names
#' @returns a named list mapping each colliding column name to a message
#'   (empty list when all names stay distinct)
#' @export
#' @keywords internal
#' @examples
#' # "score 1" and "score_1" both become "score_1" when special characters
#' # are replaced
#' data_check_colname_collisions(c("score 1", "score_1", "age"))
data_check_colname_collisions <- function(col_names) {
  nms <- as.character(col_names)
  key <- gsub("[^\\p{L}\\p{N}]", "_", nms, perl = TRUE)
  keys <- unique(key[duplicated(key)])
  # one text per name, not per column: a survey's loop can give the same 30
  # names to 49,000 columns (#908)
  groups <- split(nms, factor(key, keys))
  out <- lapply(seq_along(groups), function(g) {
    members <- groups[[g]]
    u <- unique(members)
    text <- lapply(u, function(nm) {
      others <- u[u != nm]
      sprintf(
        "Column name becomes \"%s\" when special characters are replaced, the same as %s: tools that sanitize names (R's make.names(), SPSS/SAS/Stata import, codebook section links) cannot tell these columns apart.",
        keys[g],
        if (length(others) == 0)
          sprintf("%d other identically named column%s",
                  length(members) - 1L,
                  plural(length(members) - 1L))
        else
          paste(sprintf('"%s"', utils::head(others, 5)), collapse = ", "))
    })
    # setNames(), not out[[name]]: a blank name "" could be stored that way
    # but never read back, so a blank column's collision was lost (U56)
    stats::setNames(text[match(members, u)], members)
  })
  as.list(unlist(out, recursive = FALSE))
}

# -- Personal / disclosure information -----------------------------------------
# These checks flag columns that may hold information that should not be shared
# openly (personally identifiable information, PII). They are intentionally
# conservative -- a hit is a "review this before sharing" prompt, not proof of a
# violation. The value regexes are standard patterns (vendored so metacheck
# takes no dependency); a matched pattern is reported, never the matching value
# itself, so the report does not itself leak the PII.

# Standard value patterns. Following the approach used by mature detectors
# (e.g. Microsoft Presidio), each pattern is classed by how specific it is:
#
#   "specific" patterns (email, IP, SSN, credit card) are distinctive enough
#   that a SINGLE valid match warrants a "review before sharing" flag -- for
#   disclosure, one real email leaking is already a problem, so requiring a
#   fraction of the column would be a dangerous false negative;
#
#   "broad" patterns would collide with ordinary data (dates, codes, long
#   integers), so they would require a FRACTION of the column plus a validation
#   step. No broad pattern is currently enabled (the former phone pattern was
#   removed for false-positives on timestamps).
#
# A raw regex match is necessary but not sufficient: patterns with a validator
# (credit card -> Luhn) must also pass it, which keeps ordinary numbers from
# tripping the flag.
.pii_value_patterns <- list(
  email = list(
    regex = "(?i)\\b[A-Z0-9._%+-]+@[A-Z0-9.-]+\\.[A-Z]{2,}\\b",
    kind  = "specific"),
  # IPv4 with each octet 0-255; see .pii_ip_ok() for what is not one. "0.0.0.0"
  # stands for no address, and is not looked at.
  ip_address = list(
    regex = "\\b(?!0\\.0\\.0\\.0\\b)(?:(?:25[0-5]|2[0-4]\\d|1?\\d?\\d)\\.){3}(?:25[0-5]|2[0-4]\\d|1?\\d?\\d)\\b",
    kind  = "specific",
    validate = ".pii_ip_ok"),
  # US SSN: 3-2-4 with separators, excluding obvious non-SSN (000/666/9xx area,
  # 00 group, 0000 serial).
  ssn = list(
    regex = "\\b(?!000|666|9\\d\\d)\\d{3}-(?!00)\\d{2}-(?!0000)\\d{4}\\b",
    kind  = "specific"),
  # Credit-card-like: 13-16 digits in even 4-digit groups (space/dash) or one
  # unbroken run, not part of a longer digit/decimal string. Must also pass
  # .pii_card_ok(): a real issuer prefix AND the Luhn checksum.
  credit_card = list(
    regex = "(?<![\\d.])(?:\\d{13,16}|\\d{4}[ -]\\d{4}[ -]\\d{4}[ -]\\d{1,4})(?![\\d.])",
    kind  = "specific", validate = ".pii_card_ok")
  # NOTE: a phone pattern was removed. It was "broad" and collided heavily with
  # date/time strings (e.g. Qualtrics StartDate/EndDate timestamps), producing
  # false positives on essentially every survey export, and modern studies
  # rarely collect phone numbers. The remaining value patterns are all
  # "specific" with validators, so a hit is almost always a real identifier.
)

# Luhn checksum: the check most card issuers use.
#
# On its own this is NOT a strong filter. Luhn is a single check digit, so a
# random digit run passes it one time in ten -- measured at 9.7-10.2% across
# random 13/14/15/16-digit strings, and the same for sequential ids, epoch
# millisecond timestamps and MTurk-style numeric ids. Since a credit-card hit
# flags the whole column on ONE match, a column of ~20 long numeric ids would
# trip it by chance alone. Both credit-card flags on a 120-file corpus were
# false positives on millisecond timestamps ("1595957929810"), with no true
# positives. Use .pii_card_ok(), which adds the issuer-prefix test.
.pii_luhn_ok <- function(s) {
  d <- as.integer(strsplit(gsub("[^0-9]", "", s), "")[[1]])
  n <- length(d)
  if (n < 13 || n > 16) return(FALSE)
  d <- rev(d)
  d[seq(2, n, by = 2)] <- d[seq(2, n, by = 2)] * 2
  d[d > 9] <- d[d > 9] - 9
  sum(d) %% 10 == 0
}

# Does this look like a real payment card? Issuer prefix (IIN) AND Luhn.
#
# Every card scheme assigns a fixed leading range, so a number that passes Luhn
# but begins 15959... is not a card whatever its checksum says. Requiring both
# means a coincidental digit run has to satisfy the 1-in-10 checksum AND land in
# one of these narrow ranges, which is what removes the timestamp/id collisions.
# Length is checked per scheme too (Amex is 15 digits, Visa 13 or 16, ...), so a
# 16-digit number starting "34" is rejected rather than counted as Amex.
.pii_card_ok <- function(s) {
  d <- gsub("[^0-9]", "", s)
  n <- nchar(d)
  if (n < 13 || n > 16) return(FALSE)
  p <- function(k) as.integer(substr(d, 1, k))
  scheme <-
    (p(1) == 4 && n %in% c(13, 16)) ||                       # Visa
    (p(2) >= 51 && p(2) <= 55 && n == 16) ||                 # Mastercard
    (p(4) >= 2221 && p(4) <= 2720 && n == 16) ||             # Mastercard (2-series)
    (p(2) %in% c(34, 37) && n == 15) ||                      # American Express
    (p(4) == 6011 && n == 16) ||                             # Discover
    (p(2) == 65 && n == 16) ||                               # Discover
    (p(3) >= 644 && p(3) <= 649 && n == 16) ||               # Discover
    (p(2) %in% c(36, 38) && n %in% c(14, 16)) ||             # Diners Club
    (p(3) >= 300 && p(3) <= 305 && n == 14) ||               # Diners Club (carte blanche)
    (p(4) >= 3528 && p(4) <= 3589 && n == 16)                # JCB
  if (!scheme) return(FALSE)
  .pii_luhn_ok(s)
}


# Column-name tokens that suggest the column identifies a person, even when the
# values look innocuous. Matched case-insensitively against normalised names.
# NOTE: the bare "name" token was removed -- it is a sub-string of many
# non-personal column names (experimentName, trial_name, fileName, videoName,
# conditionName, variable name, ...) and produced mostly false positives. The
# specific person-name compounds below (firstname/lastname/surname/fullname)
# are retained because they reliably indicate a real person's name.
.pii_name_tokens <- c(
  # -- person name --
  "firstname", "lastname", "surname", "fullname",
  # nl / de / fr / es / it / pt / nordic. "nombre" (es) is also "number" in
  # French ("nombre_enfants"), so it counts only for values with a letter
  # (see .pii_token_shape()).
  "naam", "voornaam", "achternaam", "tussenvoegsel", "geslachtsnaam",
  "vorname", "nachname", "familienname",
  "prenom", "nomdefamille",
  "nombre", "apellido",
  "cognome", "sobrenome", "nomecompleto",
  "fornavn", "etternavn", "efternavn", "fornamn", "sukunimi", "etunimi",
  # -- email / phone --
  "email", "e-mail", "phone", "mobile", "telephone", "fax",
  "phonenumber", "mobilenumber", "cellphone", "cellnumber",
  "epost", "correoelectronico",
  "telefoon", "telefon", "telefono", "telefone", "puhelin",
  "mobiel", "handynummer",
  # Compound phone-number forms. These languages join the words with no
  # separator, so the token has to be listed whole -- splitting cannot recover
  # "telefoon" + "nummer" from "telefoonnummer".
  "telefoonnummer", "mobielnummer", "gsmnummer",
  "telefonnummer", "telefonnummber", "rufnummer", "mobilnummer",
  "numerotelephone", "numerodetelephone", "numeroportable",
  "numerotelefono", "numeromovil", "telefononumero",
  "numerodetelefone", "telemovel",
  "puhelinnumero", "telefonnumer",
  # -- address / postcode --
  "address", "street", "zipcode", "zip", "postcode", "postalcode",
  "adres", "adresse", "direccion", "indirizzo", "endereco", "osoite",
  "postleitzahl", "codepostal", "codigopostal", "postnummer",
  "woonplaats", "wohnort", "straat", "strasse",
  # -- national / government id --
  "ssn", "socialsecurity", "passport", "nationalid", "taxid",
  "bsn", "rijksregisternummer", "sozialversicherungsnummer",
  "numerosecuritesociale", "securitesociale", "dni", "codicefiscale", "personnummer",
  "henkilotunnus", "paspoort", "reisepass", "passeport", "pasaporte",
  # Date of birth. HIPAA's Safe Harbor rule treats "all elements of dates
  # (except year) directly related to an individual" as an identifier, naming
  # birth date explicitly, and the statistical-disclosure-control literature
  # (sdcMicro's own guidance) lists date of birth alongside sex and postcode as
  # the classic quasi-identifier combination. Year of birth is included too:
  # Safe Harbor permits keeping the YEAR alone for people under 90, so it is
  # weaker evidence than a full date -- but the SDC literature still calls year
  # of birth highly identifying in combination, and metacheck only surfaces
  # this for review rather than asserting a breach.
  "dob", "dateofbirth", "birthdate", "birthday", "birthyear",
  "yearofbirth", "yob",
  # Non-English forms, matching the multilingual coverage the age/gender
  # patterns already carry (leeftijd/alter, geslacht).
  "geboortedatum", "geboortejaar", "geburtsdatum", "geburtsjahr",
  "datenaissance", "datedenaissance", "fechanacimiento", "fechadenacimiento",
  "datadinascita", "datanascimento", "datadenascimento",
  "fodselsdato", "fodelsedatum", "syntymaaika",
  # -- technical / financial --
  "ipaddress", "ip", "mac", "creditcard", "iban", "bankaccount",
  "kontonummer", "bankrekening", "ibannummer", "kreditkarte",
  "cartebancaire", "tarjetacredito",
  # -- location --
  "latitude", "longitude", "lat", "lon", "lng", "geolocation", "gps",
  "breitengrad", "laengengrad", "langengrad", "ortsangabe",
  # -- account / handle --
  "username", "userid", "handle", "initials",
  "gebruikersnaam", "benutzername", "initialen"
)

# Whether a value holds an IP address and not four numbers with dots that are
# something else (#648, 3 of 132 preprints): a time after a date
# ("06.04.2026 15.34.46.182"), a program's version ("Chrome 131.0.0.0",
# "Chrome/84.0.4147.89" in a browser's user agent), or part of a longer run of
# numbers with dots ("1.2.3.4.5"). Nor does one that ends in ".0.0.0": that is a
# network, not a computer, and since 2022 it is how Chrome and Edge give their
# version ("115.0.0.0" in the browser version that Qualtrics keeps, #368).
.pii_ip_ok <- function(value) {
  ip <- "(?:(?:25[0-5]|2[0-4]\\d|1?\\d?\\d)\\.){3}(?:25[0-5]|2[0-4]\\d|1?\\d?\\d)"
  m <- gregexpr(paste0("\\b", ip, "\\b"), value, perl = TRUE)[[1]]
  if (m[[1]] < 0) return(FALSE)
  for (k in seq_along(m)) {
    start <- m[[k]]; end <- start + attr(m, "match.length")[[k]] - 1L
    before <- substr(value, 1L, start - 1L)
    after <- substr(value, end + 1L, nchar(value))
    if (grepl("[0-9]\\.$", before) || grepl("^\\.[0-9]", after)) next
    if (grepl("\\.0\\.0\\.0$", substr(value, start, end))) next
    if (grepl("[0-9]{1,4}[./-][0-9]{1,2}[./-][0-9]{2,4}[ T]+$", before)) next
    if (grepl("(?i)(?:chrome|chromium|firefox|safari|edge?|opera|opr|version|ver|mozilla|applewebkit|gecko|msie|crios|fxios|android|windows nt|os|build|v)[ /]?$",
              before, perl = TRUE)) next
    return(TRUE)
  }
  FALSE
}

#' Flag values that match a personal-information pattern
#'
#' Scans a column's values for standard PII patterns (email, IP address, SSN,
#' credit-card-like). Reports which pattern matched and how many values, never
#' the matching values themselves (so the report does not leak the PII).
#'
#' All current patterns are *specific*: they flag on a single validated match,
#' also in a text column with only one or two values (a column of numbers needs
#' three), because for disclosure one real identifier is already a problem. A raw regex
#' match is necessary but not sufficient -- the credit-card pattern must also pass
#' a Luhn checksum, which keeps ordinary numbers from tripping the flag. (A
#' broad-pattern path with a per-column fraction threshold, `broad_min_frac`, is
#' retained for future patterns but is currently unused.)
#'
#' @param x a vector (coerced to character)
#'   (data_check passes the values counted once by `.text_precount()`,
#'   which gives the same result)
#' @param broad_min_frac for broad patterns, the minimum fraction of non-empty
#'   values that must match for the column to be flagged (currently unused)
#' @returns list(problem, message, values) -- `values` is the matched pattern
#'   name(s), not the data
#' @export
#' @keywords internal
#' @examples
#' data_check_pii_values(c("ann@example.org", "bob@example.org", "cy@example.org"))$values
#' data_check_pii_values(c("512", "640"))$problem
data_check_pii_values <- function(x, broad_min_frac = 0.30) {
  none <- list(problem = FALSE, message = "", values = NULL)
  # A number written as text can only match the credit card pattern, and only
  # as a whole number of at least 13 digits: an email, IP address or social
  # security number needs characters a number does not have, and the card
  # pattern does not match next to a decimal point. Others are counted, not
  # written as text (#554).
  total <- NULL
  if (.plain_number(x)) {
    total <- sum(!is.na(x) | is.nan(x))
    if (total < 3) return(none)
    x <- x[!is.na(x) & is.finite(x) & abs(x) >= 1e12 & x == trunc(x)]
    if (!length(x)) return(none)
  }
  # each distinct value once, weighed by how often it occurs (#554)
  tc <- .text_counts(x)
  keep <- !is.na(tc$values) & nzchar(tc$values)
  x <- tc$values[keep]
  n <- tc$n[keep]
  total <- total %||% sum(n)
  if (total == 0) return(none)

  hits <- character(0)
  for (nm in names(.pii_value_patterns)) {
    spec <- .pii_value_patterns[[nm]]
    m <- grepl(spec$regex, x, perl = TRUE)
    matched <- x[m]
    n_matched <- n[m]
    if (length(matched) == 0) next

    # Validate the matched values, when the pattern has a validator. Every
    # real card number passes it, while long codes pass by chance (about one
    # in ten for the checksum, fewer with the issuer's prefix): so most of
    # the values that look like one must pass. A column of clinical codes
    # (SNOMED, dm+d) had 3 to 14 such values among hundreds (#648: 6 columns
    # of OpenSAFELY codelists, 0.8% to 4% passing, the only card flags in the
    # 2,359 tabular files of 141 deposits).
    if (!is.null(spec$validate)) {
      vfun <- get(spec$validate, mode = "function")
      ok <- vapply(matched, vfun, logical(1))
      n_looked <- sum(n_matched)
      matched <- matched[ok]
      n_matched <- n_matched[ok]
      if (length(matched) == 0 || sum(n_matched) < 0.5 * n_looked) next
    }
    n_valid <- sum(n_matched)
    frac <- n_valid / total

    # Specific patterns: a single validated match is enough (a leaked email is
    # already a disclosure). Broad patterns: require a fraction of the column.
    flag <- if (identical(spec$kind, "specific")) n_valid >= 1
            else frac >= broad_min_frac
    if (flag)
      hits <- c(hits, sprintf("%s (%d value%s, %.0f%%)", nm, n_valid,
                              plural(n_valid), 100 * frac))
  }
  if (length(hits) == 0) return(none)
  list(problem = TRUE,
       message = sprintf("Values look like personal information: %s. Review before sharing.",
                         paste(hits, collapse = "; ")),
       values = sub(" .*$", "", hits))
}

# A name without its accents ("prénom" -> "prenom", "Straße" -> "Strasse"), as
# the words of .pii_name_tokens are written (#368). An accented letter counted
# as a separator before: "dirección" was read as "direcci" and "n".
.pii_plain_name <- function(x) {
  if (!isFALSE(stringi::stri_enc_isascii(x))) return(x)
  stringi::stri_trans_general(x, "Latin-ASCII")
}

# Split a column name into word tokens. This is the whole point of the PII
# name check working at all: the previous version stripped every separator
# ("phone_number" -> "phonenumber") and then substring-matched, which cannot
# tell a name that IS a token from a name that merely CONTAINS one. That is why
# "microphone", "headphones", "phoneme", "phonetic", "saxophone", "automobile"
# and "addressed" all flagged as personal information.
#
# Splits on punctuation/underscores AND camelCase, so "RecipientFirstName"
# becomes recipient/first/name and "IPAddress" becomes ip/address.
.pii_split_name <- function(x) {
  # camelCase boundary: phoneNumber -> phone Number
  a <- gsub("(?<=[a-z0-9])(?=[A-Z])", " ", .pii_plain_name(x), perl = TRUE)

  # Where a run of capitals ends is genuinely ambiguous, and no single rule gets
  # both of these right:
  #   IPAddress  -> the run ends BEFORE a capitalised word  ("IP" + "Address")
  #   ZIPcode    -> the run ends BEFORE lowercase           ("ZIP" + "code")
  # Reading either one alone mis-splits the other ("ZI"+"Pcode", "IPA"+"ddress"),
  # so both readings are produced and a token only has to appear in ONE of them.
  # The spurious single letters this leaves ("r", "ecipient") are harmless: no
  # PII token is one character long.
  s1 <- gsub("(?<=[A-Z])(?=[A-Z][a-z])", " ", a, perl = TRUE)
  s2 <- gsub("(?<=[A-Z])(?=[a-z])",      " ", a, perl = TRUE)

  p <- c(strsplit(tolower(s1), "[^a-z0-9]+")[[1]],
         strsplit(tolower(s2), "[^a-z0-9]+")[[1]])
  unique(p[nzchar(p)])
}

#' Flag a column whose name suggests personal information
#'
#' Matches a column name against tokens that typically identify a person (name,
#' email, address, date of birth, national id, ip, coordinates, ...) in English
#' and the main European languages. Complements [data_check_pii_values()]:
#' catches identifying columns whose values look ordinary (e.g. a
#' `participant_name` free-text field).
#'
#' Matching is WORD-based, not substring-based. The name is split into words on
#' separators and camelCase, and a word must EQUAL a token. Three additions keep
#' real names matching:
#'
#' * adjacent words are re-joined and tested ("first_name" -> "firstname"),
#'   because the token list holds compounds rather than the bare word "name",
#'   which would otherwise match `trial_name` / `file_name` / `condition_name`;
#' * the whole separator-free name is tested, so languages that compound without
#'   separators still match ("telefoonnummer", "geboortedatum");
#' * matching is case-insensitive throughout.
#'
#' Measured against 2113 real column names and a decoy set of ordinary research
#' vocabulary, this cut false positives from 14 to 2 while missing nothing the
#' previous substring rule caught.
#'
#' Some words name a kind of value with a shape of its own. When the column's
#' values `x` are given, such a word counts only when a value has that shape: a
#' phone number for "phone", "mobile" or "fax"; an IP address for "ip"; a MAC
#' address for "mac"; a date or a year of birth for "dob" and the like; letters
#' and no digit for "nombre" (a name in Spanish, a number in French); seven digits
#' for "dni" (an identity number in Spanish, days in Polish and Czech). A number
#' with decimals is no phone or identity number ("phone_use_hours"), and no word
#' counts for a column of `TRUE` and `FALSE` ("email_sent") or without any value.
#' Coordinates ("lat", "gps", "geolocation") are left to
#' [data_check_pii_geo()], which checks their values. Without that, "phone"
#' holding the kind of device, "hosp_ward_IP" (inpatient), "SiPhy_29way_logOdds"
#' (read as "ip"), "HLA-DOB" (a gene) and "GEO_LOCATION_VILLAGE" (village names)
#' were flagged in 19 of 132 preprints (#648, K6).
#'
#' @param col_name the column name
#' @param x optional: the column's values, to confirm a word with a value shape
#' @returns list(problem, message, values)
#' @export
#' @keywords internal
#' @examples
#' data_check_pii_name("email")$problem
#' data_check_pii_name("rt")$problem
#' data_check_pii_name("phone", c("iPhone", "Android"))$problem
data_check_pii_name <- function(col_name, x = NULL) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (is.null(col_name) || is.na(col_name) || !nzchar(col_name)) return(none)

  words <- .pii_split_name(col_name)
  norm  <- gsub("[^a-z0-9]", "", tolower(col_name))
  if (!length(words) && !nzchar(norm)) return(none)

  cand <- words
  # Adjacent joins: "first name" -> "firstname", "date of birth" ->
  # "dateofbirth". Pairs and triples cover every compound in the token list.
  if (length(words) >= 2)
    cand <- c(cand, vapply(seq_len(length(words) - 1),
                           function(i) paste0(words[i], words[i + 1]),
                           character(1)))
  if (length(words) >= 3)
    cand <- c(cand, vapply(seq_len(length(words) - 2),
                           function(i) paste0(words[i], words[i+1], words[i+2]),
                           character(1)))
  # The full name with separators removed, for no-separator compounds.
  if (nzchar(norm)) cand <- c(cand, norm)

  matched <- unique(cand[cand %in% .pii_name_tokens])
  if (!length(matched)) return(none)
  if (!is.null(x)) {
    # TRUE and FALSE ("email_sent"), or no value at all, name nobody
    if (is.logical(x) || (is.atomic(x) && all(unique(x) %in% c("", NA)))) return(none)
    shape <- .pii_token_shape(matched)
    ok <- vapply(seq_along(matched), function(i)
      is.na(shape[[i]]) || .pii_values_have_shape(x, shape[[i]]), logical(1))
    matched <- matched[ok]
    if (!length(matched)) return(none)
  }

  list(problem = TRUE,
       message = sprintf("Column name suggests personal information (matched: %s). Review before sharing.",
                         paste(matched, collapse = ", ")),
       values = matched)
}

# The kind of value a word of .pii_name_tokens names, when it has a shape of
# its own (see data_check_pii_name()): "phone", "ip", "mac", "birth", "letter",
# "dni" or "geo"; NA for a word whose values have no shape (a name, an address).
.pii_token_shape <- function(token) {
  out <- rep(NA_character_, length(token))
  out[grepl("phone|mobil|tele|fax|gsm|rufnummer|handy|puhelin|movil|portable|cell", token)] <- "phone"
  out[token %in% c("ip", "ipaddress")] <- "ip"
  out[token %in% "mac"] <- "mac"
  out[token %in% "nombre"] <- "letter"
  out[token %in% "dni"] <- "dni"
  out[grepl("dob|yob|birth|geboorte|geburts|naissance|nacimiento|nascita|nascimento|fodsels|fodelse|syntyma", token)] <- "birth"
  out[token %in% c("latitude", "longitude", "lat", "lon", "lng", "geolocation", "gps",
                   "breitengrad", "laengengrad", "langengrad", "ortsangabe")] <- "geo"
  out
}

# Whether any value of `x` has the shape of `shape` (see .pii_token_shape()).
# Coordinates are left to data_check_pii_geo(), so "geo" is FALSE here.
.pii_values_have_shape <- function(x, shape) {
  if (shape == "geo") return(FALSE)
  if (inherits(x, c("Date", "POSIXt"))) return(shape == "birth")
  v <- if (shape %in% c("phone", "dni")) .pii_text(x) else trimws(as.character(x))
  v <- v[!is.na(v) & nzchar(v)]
  if (!length(v)) return(FALSE)
  switch(shape,
    # 7 to 15 digits, written with only spaces, brackets, dots, dashes or "+"
    phone = any(grepl("^\\+?[0-9 ().-]{7,}$", v) & nchar(gsub("[^0-9]", "", v)) >= 7 &
                  nchar(gsub("[^0-9]", "", v)) <= 15),
    ip = any(grepl("^(?:[0-9]{1,3}\\.){3}[0-9]{1,3}$", v) |
               grepl("^[0-9a-f]{0,4}(?::[0-9a-f]{0,4}){2,7}$", v, ignore.case = TRUE)),
    mac = any(grepl("^(?:[0-9a-f]{2}[:-]){5}[0-9a-f]{2}$", v, ignore.case = TRUE)),
    # (a name has no digit: "4 ou plus" is a number of children)
    letter = !is.numeric(x) && any(grepl("^[^0-9]*\\p{L}[^0-9]*$", v, perl = TRUE)),
    # "12345678Z", "12.345.678-Z", "X1234567L"
    dni = any(grepl("[0-9]{7}", gsub("[ .-]", "", v))),
    # a date, however it is written: in numbers ("15/03/1985"), with a year a
    # person now alive was born in ("15-Mar-1985", "March 15, 1985", "1985"),
    # with a month's name ("15 Mar 85"), or as eight digits ("19850315");
    # not a number with decimals ("1985.34")
    birth = any(grepl("^[0-9]{1,4}[-/.][0-9]{1,2}[-/.][0-9]{1,4}$", v) |
                  grepl("(?<![0-9.,])(?:19[0-9]{2}|20[0-2][0-9]|2030)(?![0-9]|[.,][0-9])", v, perl = TRUE) |
                  grepl(paste0("(?i)(?:[0-9][ ./-]*\\b(?:jan|feb|m[a\u00e4]r|mrt|apr|ma[iy]|mei|jun|jul|aug|sep|o[ck]t|nov|de[cz])",
                               "|\\b(?:jan|feb|m[a\u00e4]r|mrt|apr|ma[iy]|mei|jun|jul|aug|sep|o[ck]t|nov|de[cz])[a-z\u00e9\u00fb]*\\.?[ ,./-]*[0-9])"),
                        v, perl = TRUE) |
                  grepl(paste0("^(?:(?:19|20)[0-9]{2}(?:0[1-9]|1[0-2])(?:0[1-9]|[12][0-9]|3[01])|",
                               "(?:0[1-9]|[12][0-9]|3[01])(?:0[1-9]|1[0-2])(?:19|20)[0-9]{2})$"), v)),
    FALSE)
}

# The different values of a column as text, without the numbers that have
# decimals ("3.6667", "0,12345"), which are no telephone, identity or postal
# number, and with whole numbers in full ("10000000", not "1e+07").
# "06.12345678" and "12345.0" are not taken for numbers with decimals.
.pii_text <- function(x) {
  if (is.numeric(x)) {
    x <- suppressWarnings(as.numeric(x))   # (a long number can be an integer64)
    return(sprintf("%.0f", unique(x[is.finite(x) & x == trunc(x)])))
  }
  v <- unique(trimws(as.character(x[!is.na(x)])))
  v[!grepl("^[+-]?(?:0|[1-9][0-9]*)?[.,][0-9]*[1-9][0-9]*$", v, perl = TRUE)]
}

#' Flag a column that holds geographic coordinates
#'
#' A precise coordinate pins a participant to a place, so it is disclosure risk
#' even when every other column is anonymous. Detected from the column NAME
#' (word-split, so `LocationLatitude` and `gps_lat` are recognised, not only a
#' bare `lat`), then confirmed two ways.
#'
#' Confirmation matters because the name alone is ambiguous: in psychology data
#' `lat` is as likely to be latency or a lateralisation index as latitude, and
#' `lon` can be a loneliness scale. Two requirements filter those out:
#'
#' * the values must lie inside the coordinate range (+/-90 for a latitude, +/-180
#'   for a longitude), which rejects a latency in milliseconds; and
#' * a matching PARTNER column must exist in the same file -- a latitude needs a
#'   longitude beside it. A real coordinate is always a pair, whereas a latency,
#'   a loneliness score or a Latin-square code never has a `lon` sibling. This
#'   is what separates them, since the coordinate ranges are so wide that almost
#'   any bounded measurement fits inside them.
#'
#' `gps`, `geolocation` and `coordinate` name a coordinate outright and need no
#' partner.
#'
#' @param col_name the column name
#' @param x optional: the column's values; when `NULL`, checks only the column
#'   name and partner column
#' @param sibling_names the other column names in the same file, used to find
#'   the partner column. When `NULL` (a caller checking one column with no file
#'   context) the partner requirement is skipped, so the check behaves as it did
#'   before -- name plus value range.
#' @returns list(problem, message, values)
#' @export
#' @keywords internal
#' @examples
#' data_check_pii_geo("latitude", c(51.44, 52.37, 50.85),
#'                    sibling_names = c("latitude", "longitude"))$problem
data_check_pii_geo <- function(col_name, x = NULL, sibling_names = NULL) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (length(col_name) != 1 || is.na(col_name)) return(none)
  # Guard against a non-UTF-8 name reaching the perl regexes below.
  if (is.na(iconv(col_name, "UTF-8", "UTF-8")))
    col_name <- iconv(col_name, "latin1", "UTF-8", sub = "")

  words <- .pii_split_name(col_name)
  if (!length(words)) return(none)

  lat_words <- c("lat", "latitude", "breitengrad")
  lon_words <- c("lon", "lng", "longitude", "laengengrad", "langengrad")
  # Named outright as a coordinate: no partner column needed.
  solo_words <- c("gps", "geolocation", "coordinate", "coordinates", "geocode")

  is_lat  <- any(words %in% lat_words)
  is_lon  <- any(words %in% lon_words)
  is_solo <- any(words %in% solo_words)
  if (!is_lat && !is_lon && !is_solo) return(none)

  # Values must be in coordinate range. A latitude is bounded tighter than a
  # longitude, so each is checked against its own limit.
  num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)))
  num <- num[!is.na(num)]
  if (length(num) >= 3) {
    lim <- if (is_lat && !is_lon) 90 else 180
    if (!all(num >= -lim & num <= lim)) return(none)
  }

  # A lat/lon column must have its partner in the same file. Skipped when the
  # caller passed no sibling names, and never required for a `gps`-style name.
  if (!is_solo && !is.null(sibling_names)) {
    sib <- unique(unlist(lapply(sibling_names, .pii_split_name)))
    want <- if (is_lat) lon_words else lat_words
    if (!any(sib %in% want)) return(none)
  }

  list(problem = TRUE,
       message = "Column name suggests geographic coordinates. Review before sharing.",
       values = "geo")
}

#' Flag a free-text column that may contain incidental personal information
#'
#' Open-ended typed responses (comments, explanations, descriptions) can contain
#' names, places, or other identifying detail, so they warrant a "review before
#' sharing" prompt. The aim is to flag genuine typed prose only -- not any long,
#' varied string. Long values that are *not* prose (numeric matrices with blank
#' headers, IDs, hashes, URLs, file paths, base64) are common in research data
#' and previously produced false positives, so a column is flagged only when its
#' typical value actually reads like written language:
#'
#' * long enough (`min_median_chars`),
#' * varied enough to be responses rather than a repeated category
#'   (`min_unique_frac`),
#' * **multi-word** -- most values contain whitespace between words,
#' * **predominantly alphabetic** -- letters, not mostly digits/punctuation,
#' * **not file paths or web addresses** (fewer than half of the values), and
#' * **written in the first person** -- at least `min_first_person_frac` of the
#'   values contain "I", "my", "we" or a like word (also in Dutch, German,
#'   French, Spanish, Italian, Portuguese, Swedish, Danish, Norwegian, Finnish,
#'   Polish, Turkish, Russian and Greek). People write about themselves in the
#'   first person, which is where personal detail comes in; a code list's terms,
#'   titles or rules are prose that describes things.
#'
#' In a comment field most people write "no" or "great study" and a few write
#' more. The values of `min_median_chars` or more are therefore looked at alone
#' when there are at least five of them, the typical shorter value has less than
#' half that length, and a shorter value occurs more than once. At least half of
#' the long values must then be in the first person. (In a list of questionnaire
#' items or variable labels, the shorter ones are longer than that, or each
#' occurs once.)
#'
#' @param x a character or factor vector
#'   (data_check passes the values counted once by `.text_precount()`,
#'   which gives the same result)
#' @param min_median_chars typical (median) length above which a column may be
#'   free text
#' @param min_unique_frac minimum fraction of distinct values (prose is rarely
#'   repeated; a coded category is)
#' @param min_multiword_frac minimum fraction of values that contain more than
#'   one word (a space between word characters)
#' @param min_alpha_frac minimum share of alphabetic characters in the typical
#'   value (screens out numeric/ID/hash/URL columns)
#' @param min_first_person_frac minimum share of values written in the first
#'   person (at least half when only the long values are looked at)
#' @returns list(problem, message, values)
#' @export
#' @keywords internal
#' @examples
#' x <- c("I found the task long and I lost focus near the end of it",
#'        "My little brother was ill so I did this at night after work",
#'        "The second block felt much harder than the first one to me",
#'        "I live close to the lab and walked over in the morning sun",
#'        "Nothing to add, everything went fine during the whole study")
#' data_check_pii_freetext(x)$problem
#' data_check_pii_freetext(c("yes", "no", "yes"))$problem
data_check_pii_freetext <- function(x, min_median_chars = 40,
                                    min_unique_frac = 0.8,
                                    min_multiword_frac = 0.6,
                                    min_alpha_frac = 0.5,
                                    min_first_person_frac = 0.1) {
  none <- list(problem = FALSE, message = "", values = NULL)
  if (is.numeric(x)) return(none)
  # each distinct value once, weighed by how often it occurs (#554)
  tc <- .text_counts(x)
  keep <- !is.na(tc$values) & nzchar(tc$values)
  x <- tc$values[keep]
  n <- tc$n[keep]
  if (sum(n) < 5) return(none)

  chars <- nchar(x)
  med <- stats::median(rep(chars, n))
  uniq_frac <- length(x) / sum(n)
  long <- chars >= min_median_chars
  of_all <- ""
  if ((med < min_median_chars || uniq_frac < min_unique_frac) &&
      sum(n[long]) >= 5 && any(n[!long] > 1) &&
      stats::median(rep(chars[!long], n[!long])) < min_median_chars / 2) {
    # A comment field that most people fill in with "no" or "great study" holds
    # long answers too, and those can hold personal detail (#368). They are
    # looked at alone. At least half must then be in the first person: the
    # labels of an interface are short text with some long values as well.
    of_all <- sprintf("%d of %d values are long: ", sum(n[long]), sum(n))
    x <- x[long]; n <- n[long]; chars <- chars[long]
    med <- stats::median(rep(chars, n))
    uniq_frac <- length(x) / sum(n)
    min_first_person_frac <- max(0.5, min_first_person_frac)
  }
  if (med < min_median_chars || uniq_frac < min_unique_frac) return(none)

  # A file path or a web address is not writing, however long and varied it is
  # and even when its folder names hold spaces (#648).
  addr <- grepl("^\\s*(?:[A-Za-z]:[\\\\/]|[/~]|[.]{1,2}[\\\\/]|https?://|www[.])", x, perl = TRUE) |
    grepl("[\\\\/][^\\\\/]*[.][A-Za-z0-9]{2,4}\\s*$", x, perl = TRUE)
  if (sum(n[addr]) > 0.5 * sum(n)) return(none)

  # Real prose is multi-word: most values have a space between word characters.
  # (*UCP): \w goes by the letters and digits of all scripts, in every locale.
  multiword_frac <- sum(n[grepl("(*UCP)\\w\\s+\\w", x, perl = TRUE)]) / sum(n)
  if (multiword_frac < min_multiword_frac) return(none)

  # And it is mostly letters, not digits/punctuation (rejects numeric matrices,
  # IDs, hashes, URLs, base64). Measured on the typical (median-length) value:
  # the first one in the column closest to the median length.
  typical <- x[which.min(abs(chars - med))]
  n_alpha <- nchar(gsub("[^\\p{L}\\p{M}]", "", typical, perl = TRUE))
  alpha_frac <- if (nchar(typical) > 0) n_alpha / nchar(typical) else 0
  if (alpha_frac < min_alpha_frac) return(none)

  # People write about themselves in the first person, and that is where names,
  # places and other personal detail come in. Text that describes things -- a
  # code list's terms, titles, rules, registry fields, notes in a table -- is
  # long, varied prose too, but rarely says "I", "my" or "we" (#648).
  fp_frac <- sum(n[grepl(.first_person_rx, x, perl = TRUE)]) / sum(n)
  if (fp_frac < min_first_person_frac) return(none)

  list(problem = TRUE,
       message = sprintf("Free-text column (%smedian %.0f characters, %.0f%% distinct, %.0f%% written in the first person) may contain names or other personal detail. Review before sharing.",
                         of_all, med, 100 * uniq_frac, 100 * fp_frac),
       values = NULL)
}

# A word of the first person (I, me, my, we, us, our and their forms) in
# English, Dutch, German, French, Spanish, Italian, Portuguese, Swedish, Danish,
# Norwegian, Finnish, Polish, Turkish, Russian and Greek. Used by
# data_check_pii_freetext(). Left out are words that are common in another
# language or as something else ("min", "mit", "ben"; "eu", which is "I" in
# Portuguese, "had" in French and europium). A word with a capital after its
# first letter is mostly an abbreviation ("US", "ME" for Maine, "NOS", "JEG-3",
# "mA") and does not count, nor does a part of a word or of a code ("Hawai'i",
# "Jag1", "I2"), "ma" and "mi" as a unit after a number ("66 Ma", "2 mi east of
# the bridge"), nor "I" in "i.e." or the name of a road ("I-95").
# (Phones and Word write the apostrophe of "J'ai" as a curly one.)
.first_person_rx <- paste0(
  "(?i)(?<![\\p{L}\\p{N}'\u2019])(?-i:(?!\\p{L}+\\p{Lu}))(?:j['\u2019](?=\\p{L})|(?:",
  "i(?![.]e|-[0-9])|(?:i|we)['\u2019](?:m|re|ve|d|ll)|me|my|mine|myself|",
  "we|us|our|ours|ourselves|(?<![0-9] )(?:ma|mi(?-i:(?= \\p{Ll})))|",
  "ik|mij|mijn|wij|ons|onze|ich|mich|mir|mein|meine|meinen|meiner|wir|uns|unser|unsere|",
  "je|moi|mon|mes|nous|notre|nos|yo|mis|nosotros|nuestro|nuestra|",
  "io|mio|mia|miei|noi|nostro|meu|meus|minha|minhas|nosso|nossa|",
  "jag|jeg|min\u00e4|minun|minua|minulla|minulle|minusta|olen|",
  "mnie|m\u00f3j|moja|moje|benim|bence|bizim|",
  # ya, menya, mne, mnoy, moy (moya, moyo, moi, ...), my, nas, nam, nash
  "\u044f|\u043c\u0435\u043d\u044f|\u043c\u043d\u0435|\u043c\u043d\u043e\u0439|",
  "\u043c\u043e(?:\u0439|\u044f|\u0451|\u0435|\u0438|\u0435\u0439|\u0435\u0433\u043e|\u044e)|",
  "\u043c\u044b|\u043d\u0430[\u0441\u043c\u0448]|",
  # ego, mou, emena, mas
  "\u03b5\u03b3\u03ce|\u03bc\u03bf\u03c5|\u03b5\u03bc\u03ad\u03bd\u03b1|\u03bc\u03b1\u03c2",
  ")(?![\\p{L}\\p{N}']|\u2019\\p{L}))")

# Whether the values of a column are not to be copied into its description (the
# most frequent value, counts, statistics, example values and recodings), which
# goes into files that are shared (#368): data_check asks to review them as
# personal information or open answers, or the column's name says so. A name
# alone is not enough for values that cannot be personal: blank or starred
# cells, numbers other than whole ones of at least five digits
# ("email_overload_1" from 1 to 5, a year of birth) and answers that have an
# order ("email_use" from never to always).
.pii_column <- function(col_name, x) {
  if (!is.atomic(x) || !is.null(dim(x))) return(FALSE)
  xt <- .text_precount(x)
  if (data_check_pii_values(xt)$problem || data_check_pii_freetext(xt)$problem) return(TRUE)
  if (!data_check_pii_name(col_name, x)$problem) return(FALSE)
  v <- .pii_text(x)
  any(grepl("\\p{L}", v, perl = TRUE) | nchar(gsub("[^0-9]", "", v)) >= 5) &&
    is.na(.col_ordered_text(v))
}

# -- Demographic-column detection ----------------------------------------------
# Detect the three demographic variables that almost every human-subjects study
# collects: age, gender/sex, and race/ethnicity. Used by data_check (to tag the
# column) and data_validate (to report which demographics a file contains).
#
# Detection requires NAME and VALUES to agree: the column NAME must look like the
# demographic, AND the VALUES must be consistent with it. Name alone is too weak
# (a column literally called "age" that holds free text is not usable age data)
# and values alone are ambiguous (a 1/2 column is as likely a condition code as
# a sex code). Requiring both keeps false positives low -- the aim is a column a
# reviewer can trust is really participant age / gender / race.

# Anchored name regexes: the token must be the whole name or a standalone word
# within it (separated by _ . - space or a case boundary), so it does not fire
# inside unrelated words.
.demographic_name_regex <- list(
  # age: exclude common false friends where "age" is a substring (percentage,
  # image, page, average, agent, storage, damage, usage, coverage, language).
  age    = "(?i)(^|[^a-z])(age|leeftijd|alter)([^a-z]|$)|(?i)age[_.-]?(years|yrs|jaren)|(?i)(years|yrs)[_.-]?age",
  gender = "(?i)(^|[^a-z])(gender|sex|geslacht)([^a-z]|$)",
  race   = "(?i)(^|[^a-z])(race|ethnicity|ethnic|hispanic|raza|etnia)([^a-z]|$)"
)

# Do a column's VALUES look like this demographic? Conservative value checks
# that CONFIRM a name match; they are not used to detect on their own.
.demographic_values_ok <- function(kind, x) {
  x_chr <- trimws(as.character(x))
  x_chr <- x_chr[!is.na(x_chr) & nzchar(x_chr)]
  if (length(x_chr) < 3) return(TRUE)   # too few values to contradict the name

  if (kind == "age") {
    # Numeric (allow comma decimals) and almost all within a human-age range.
    num <- suppressWarnings(as.numeric(gsub(",", ".", x_chr, fixed = TRUE)))
    frac_num <- mean(!is.na(num))
    if (frac_num < 0.8) return(FALSE)
    v <- num[!is.na(num)]
    # Drop common missing-data sentinels before the range test so a genuine age
    # column carrying a -99 / 999 code is not rejected by that single value.
    v <- v[!v %in% .data_missing_sentinels]
    if (length(v) == 0) return(FALSE)
    # Ages are 0-120; allow a small tail of remaining miscodes.
    mean(v >= 0 & v <= 120) >= 0.9
  } else if (kind == "gender") {
    # Either a small set of textual categories that read as sex/gender, or a
    # low-cardinality numeric coding (1/2, 0/1/2, ...).
    u <- unique(tolower(x_chr))
    gender_words <- c("m", "f", "male", "female", "man", "woman", "men",
                      "women", "boy", "girl", "nonbinary", "non-binary",
                      "nb", "other", "trans", "transgender", "genderqueer",
                      "prefer not to say", "prefernottosay", "pnts", "n/a",
                      "unknown", "d", "diverse", "man/vrouw", "vrouw", "man",
                      "intersex", "agender", "fluid", "questioning")
    hit_frac <- mean(u %in% gender_words)
    is_lowcard_numeric <- {
      num <- suppressWarnings(as.numeric(x_chr))
      all(!is.na(num)) && length(unique(num)) <= 4 &&
        all(num == round(num)) && all(num >= 0 & num <= 9)
    }
    hit_frac >= 0.6 || is_lowcard_numeric
  } else if (kind == "race") {
    # Race/ethnicity is categorical with a modest number of levels; if numeric,
    # a low-cardinality coding. Reject long free text and high-cardinality.
    x2 <- x_chr
    if (length(unique(x2)) > 30) return(FALSE)
    med_chars <- stats::median(nchar(x2))
    if (med_chars > 60) return(FALSE)   # long prose is not a race category
    num <- suppressWarnings(as.numeric(x2))
    if (all(!is.na(num)))
      return(length(unique(num)) <= 25 && all(num == round(num)))
    TRUE
  } else {
    FALSE
  }
}

#' Detect whether a column holds participant age, gender/sex, or race/ethnicity
#'
#' A content-based classifier for the three demographic variables collected by
#' almost every human-subjects study. A column is tagged only when its NAME
#' looks like the demographic AND its VALUES are consistent with it (see
#' `.demographic_values_ok`), which keeps false positives low: a `condition`
#' column coded 1/2 is not flagged as gender, and an `age` column of free text
#' is not treated as usable age data.
#'
#' Complements [data_col_type()] (which gives a structural type such as
#' continuous/categorical): this adds a *semantic* label used by `data_check`
#' (reported in the column table) and `data_validate` (which reports the
#' demographics a file contains). Detection is name-driven, so a demographic
#' under a cryptic name (e.g. `q3`) is intentionally not caught here -- that is
#' the LLM classifier's job.
#'
#' @param col_name the column's name
#' @param x optional: the column's values; when `NULL`, checks only the column
#'   name
#'
#' @returns `"age"`, `"gender"`, or `"race"` when the column matches one of
#'   them, else `NA_character_`.
#' @author Daniel Lakens and Levi Baruch
#' @export
#'
#' @examples
#' data_check_demographic("age", c(23, 45, 31, 29))
#' data_check_demographic("gender", c("Male", "Female", "Female", "Male"))
#' data_check_demographic("condition", c(1, 2, 1, 2))   # NA (name does not match)
data_check_demographic <- function(col_name, x = NULL) {
  if (is.null(col_name) || length(col_name) != 1 || is.na(col_name) ||
      !nzchar(col_name)) return(NA_character_)
  # Guard against a non-UTF-8 name reaching the perl regexes below.
  if (is.na(iconv(col_name, "UTF-8", "UTF-8")))
    col_name <- iconv(col_name, "latin1", "UTF-8", sub = "")

  for (kind in names(.demographic_name_regex)) {
    if (grepl(.demographic_name_regex[[kind]], col_name, perl = TRUE) &&
        (is.null(x) || .demographic_values_ok(kind, x)))
      return(kind)
  }
  NA_character_
}

