# -- Column-type classification (rules only) ----------------------------------

# Detect a Likert / rating scale in a numeric column and infer its valid range.
#
# A scale is a small set of CONSECUTIVE integers spanning a plausible range
# (0-based, 1-based, or symmetric bipolar). The column is expected to be
# CONTAMINATED -- the whole reason to detect the scale is to surface the weird
# values (a stray 99, a mistyped 33) as being outside the valid range. So the
# range must be inferred robustly, from the DENSE core of common consecutive
# levels, not from min()/max() (which one outlier destroys).
#
# Method (hybrid "E"): find the dense consecutive core (mode-anchored, bridging
# small interior gaps, stopping at a rare+gapped level), then anchor the FLOOR
# to the natural scale start (1, or 0 if a 0 is observed) -- reporting that
# inference -- and take the CEILING as the top core level. Everything outside the
# accepted [lo, hi] is returned as `suspects` for the out-of-range / miscoded
# checks to interpret.
#
# Returns NULL when the column is not a scale (too many levels, non-integer,
# core too short, or the core does not explain enough of the data). Otherwise a
# list: lo, hi, levels_present, coverage, suspects, floor_inferred (the
# levels we inferred below the lowest observed), note (human-readable).
#
# `min_core` = minimum consecutive core levels to count as a scale (default 3).
# `min_coverage` = the accepted range must explain at least this fraction of the
# non-missing values (default 0.90); the leftover are the suspects.
# `common_frac` = a level counts as a real (bridgeable) response level at this
# fraction of the data, absolute floor 2 (default 0.01); rarer gapped levels are
# treated as detached contaminants and left as suspects.
.detect_likert_scale <- function(x, max_levels = 23L, min_core = 3L,
                                  min_coverage = 0.90, common_frac = 0.01) {
  x <- x[!is.na(x) & !is.nan(x) & is.finite(x)]
  if (length(x) < 20) return(NULL)          # need enough data to bound a scale
  if (any(x != round(x)))  return(NULL)     # non-integer -> continuous
  x <- as.integer(round(x))
  u <- sort(unique(x))
  # A scale lives within [-11, 11]; a spread of distinct levels beyond ~23 is a
  # count/continuous column, not a rating scale.
  if (length(u) < 2L || length(u) > max_levels) return(NULL)

  tab <- table(x)
  lv  <- as.integer(names(tab))
  cnt <- as.integer(tab)
  n   <- length(x)
  mode_i <- which.max(cnt)

  # A level is "common" if it holds a non-trivial share of the data; "rare"
  # otherwise. Only used to decide whether a GAPPED level is an interior scale
  # level to bridge, or a detached contaminant (99, 33) to leave as a suspect.
  # A level counts as common at `common_frac` of the data, with an absolute
  # floor of 2 so a single stray value can never read as a real response level.
  common_floor <- max(common_frac * n, 2)
  is_common <- cnt >= common_floor

  # Grow a consecutive-integer core outward from the modal level. Bridge a single
  # missing interior level (a 1-7 scale where nobody picked 4 is still 1-7), but
  # stop when the next OCCURRING level is both rare and separated by a gap >= 2
  # (a detached contaminant), or when there is a gap of >= 3 (clearly not part of
  # the run).
  # The scale is the run of CONSECUTIVE occupied integer levels around the mode.
  # An ADJACENT occupied level (step 1) is always part of the scale, however
  # rare: a lone 6 next to a 1-5 core means the scale really goes to 6 and that
  # level was just rarely used -- it is NOT a typo. A value beyond a GAP (a 99, a
  # mistyped 33, an 8 after 1-6) cannot be a quiet extension (there would be a
  # hole), so the core stops and that value becomes a suspect.
  #
  # Small interior gaps are bridged when both sides are common levels (a 1-7
  # scale showing {1,2,5,6,7} has an empty 3-4 but is still 1-7); a gap into a
  # rare far side is treated as the boundary.
  present <- lv                       # occupied levels, sorted
  hi <- lo <- lv[mode_i]
  extend <- function(dir) {
    repeat {
      cand <- if (dir > 0) present[present > hi] else present[present < lo]
      if (length(cand) == 0) break
      nextlv <- if (dir > 0) min(cand) else max(cand)
      gap    <- abs(nextlv - if (dir > 0) hi else lo)
      ni     <- which(lv == nextlv)
      if (gap == 1L) {                       # adjacent -> always extend
        if (dir > 0) hi <<- nextlv else lo <<- nextlv
      } else if (is_common[ni] && nextlv >= -11L && nextlv <= 11L) {
        # an interior gap (empty middle levels) to a COMMON far side that is
        # still inside the scale envelope: bridge it. A 1-7 scale showing
        # {1,2,5,6,7} bridges the empty 3-4. A detached rare contaminant (99,
        # 33) is NOT common, so it is never bridged.
        if (dir > 0) hi <<- nextlv else lo <<- nextlv
      } else break                            # gap into rare/detached -> stop
    }
  }
  extend(+1); extend(-1)

  core_levels <- lo:hi
  if (length(core_levels) < min_core) return(NULL)

  # Floor anchoring: scales start at 0 or 1. Infer as little as possible, and
  # record what we infer. If the observed floor is 2 or 3, snap down to the
  # natural start -- 0 when a 0 is present anywhere, else 1 -- but never below the
  # data's actual minimum-minus-a-little (we only fill the small gap to 0/1).
  floor_inferred <- integer(0)
  natural_floor <- if (0L %in% u) 0L else 1L
  if (lo > natural_floor && lo <= natural_floor + 2L &&
      natural_floor >= -11L) {
    floor_inferred <- setdiff(natural_floor:(lo - 1L), u)
    lo <- natural_floor
  }
  # Bipolar symmetry: if the core is symmetric-ish around 0 (a -k..k scale) keep
  # it as observed; no floor anchoring applies (natural_floor logic above only
  # fires for non-negative cores because natural_floor is 0/1).

  if (lo < -11L || hi > 11L) return(NULL)    # outside the scale envelope

  accepted <- lo:hi
  in_range <- x %in% accepted
  coverage <- mean(in_range)
  if (coverage < min_coverage) return(NULL)  # core doesn't explain the column

  suspects <- sort(unique(x[!in_range]))

  note <- {
    inf <- if (length(floor_inferred))
      sprintf("; inferred the unobserved floor value%s %s to make it a %d-based scale",
              plural(length(floor_inferred)),
              paste(floor_inferred, collapse = ", "), natural_floor) else ""
    sprintf("Detected a %d-%d rating scale (levels observed: %s%s).",
            lo, hi, paste(intersect(accepted, u), collapse = ", "), inf)
  }

  list(lo = lo, hi = hi,
       levels_present = intersect(accepted, u),
       coverage = coverage, suspects = suspects,
       floor_inferred = floor_inferred, note = note)
}

# data_check column types. The LLM-only refinements (ordinal/categorical for
# ambiguous integer columns) are not produced by the rules path; ambiguous
# columns fall back to continuous (numeric) or text (character).
.data_check_col_types <- c(
  "continuous", "binary", "categorical", "ordinal", "likert", "date", "id",
  "text", "continuous_comma_decimal", "continuous_outliers_excluded",
  "empty", "constant", "unknown"
)

#' Classify a single data column by rule
#'
#' Rule order (ported from datacheck `classify_col_type_rules()`): all-NA ->
#' empty; ID name pattern -> id; 1 unique -> constant; 2 unique -> binary;
#' date-parseable -> date; long strings -> text; numeric -> continuous (or
#' ambiguous integer, flagged for LLM); comma-decimal -> continuous variants.
#'
#' @param col_name the column's name (drives the ID-pattern rule)
#' @param values the column's values (a vector)
#'
#' @returns a list with `col_type` (a value from `.data_check_col_types`, or
#'   `NA` when only the LLM could decide), `ambiguous` (whether the LLM should
#'   be consulted), `numeric_values` (numeric vector for stats, or `NULL`),
#'   `n_coerced`, and `is_numeric`.
#' @export
#' @keywords internal
#'
#' @examples
#' data_col_type("age", c(23, 45, 31, 29))
#' data_col_type("subject_id", c("s01", "s02", "s03"))
data_col_type <- function(col_name, values) {
  # Guard against a non-UTF-8 column name reaching the perl grepl below, which
  # errors (not just warns) on some code paths. data_read_head() sanitises names
  # at read time; this is belt-and-braces for direct callers.
  if (length(col_name) && !is.na(col_name) &&
      is.na(iconv(col_name, "UTF-8", "UTF-8")))
    col_name <- iconv(col_name, "latin1", "UTF-8", sub = "")

  x_noNA <- values[!is.na(values)]
  n_noNA <- length(x_noNA)

  if (n_noNA == 0)
    return(list(col_type = "empty", ambiguous = FALSE, numeric_values = NULL,
                n_coerced = NA_integer_, is_numeric = FALSE))

  n_unique <- length(unique(x_noNA))

  id_pat <- paste0(
    "(?i)(",
    "^(participant|subject|subj|respondent|pp|ppt|pid|sub)$",
    "|^id$",
    "|[_\\-\\.](id|number|num|nr|no|code)$",
    "|^(subjectid|subjectnumber|responseid|recordid|participantid|",
    "subjectno|subjectnum|subjectcode|participantno|participantnum)$",
    "|^sub[_\\-]\\d",
    "|^(participant|subject|subj|pp|sub)[_\\-]?\\d+$",
    ")"
  )
  # The words of a name are also separated by a space or by a capital letter
  # after a small letter or digit ("Response ID", "subjID", "workerId"), not
  # only by _ - or . as the pattern asks: in the 1.36 million variables of
  # 1,726 studies this adds 538 names in 375 studies, nearly all identifiers.
  id_name <- gsub("\\s+", "_", gsub("([a-z0-9])([A-Z])", "\\1_\\2", trimws(col_name)))
  if (grepl(id_pat, col_name, perl = TRUE) || grepl(id_pat, id_name, perl = TRUE))
    return(list(col_type = "id", ambiguous = FALSE, numeric_values = NULL,
                n_coerced = NA_integer_, is_numeric = FALSE))

  if (n_unique == 1)
    return(list(col_type = "constant", ambiguous = FALSE, numeric_values = NULL,
                n_coerced = NA_integer_, is_numeric = FALSE))

  if (n_unique == 2)
    return(list(col_type = "binary", ambiguous = FALSE, numeric_values = NULL,
                n_coerced = NA_integer_, is_numeric = FALSE))

  char_sample <- as.character(unique(x_noNA))[seq_len(min(20, n_unique))]
  # as.Date() reads only year-month-day and year/month/day, and stops with an
  # error on any other text, which took 2.4 ms for each numeric column: it is
  # asked only for values written that way
  date_like <- grepl("^\\s*\\d{1,4}[-/]\\d{1,2}[-/]\\d{1,2}", char_sample)
  n_date_ok <- sum(vapply(char_sample[date_like], function(v) {
    tryCatch(!is.na(as.Date(v)), warning = function(w) FALSE, error = function(e) FALSE)
  }, logical(1)))
  if (n_date_ok / length(char_sample) >= 0.70)
    return(list(col_type = "date", ambiguous = FALSE, numeric_values = NULL,
                n_coerced = NA_integer_, is_numeric = FALSE))

  # (a number written as text is never that long)
  if (!.plain_number(values) && .median_nchar(x_noNA) > 40)
    return(list(col_type = "text", ambiguous = FALSE, numeric_values = NULL,
                n_coerced = NA_integer_, is_numeric = FALSE))

  if (is.numeric(values)) {
    if (any(x_noNA != floor(x_noNA)) || n_unique > 20)
      return(list(col_type = "continuous", ambiguous = FALSE,
                  numeric_values = values, n_coerced = NA_integer_,
                  is_numeric = FALSE))
    # ambiguous integer 3-20 unique: rules can't tell ordinal/categorical/
    # continuous apart. LLM-off -> treat as continuous.
    return(list(col_type = NA_character_, ambiguous = TRUE,
                numeric_values = values, n_coerced = NA_integer_,
                is_numeric = TRUE))
  }

  # the values as numbers, worked out once
  num_vec <- .parse_comma_numeric(values)
  x_sub  <- num_vec[!is.na(values)]
  pct_ok <- sum(!is.na(x_sub)) / n_noNA
  if (pct_ok >= 0.95) {
    return(list(col_type = "continuous_comma_decimal", ambiguous = FALSE,
                numeric_values = num_vec, n_coerced = sum(is.na(x_sub)),
                is_numeric = FALSE))
  }
  if (pct_ok >= 0.80) {
    return(list(col_type = "continuous_outliers_excluded", ambiguous = FALSE,
                numeric_values = num_vec, n_coerced = sum(is.na(x_sub)),
                is_numeric = FALSE))
  }

  # remaining character columns: LLM would decide categorical/text/... -- off -> text
  list(col_type = NA_character_, ambiguous = TRUE, numeric_values = NULL,
       n_coerced = NA_integer_, is_numeric = FALSE)
}

# -- Column statistics --------------------------------------------------------

# One row of statistics as a data frame: what data.frame() gives for these
# numbers, built without its checks (data.frame() took most of the 2.5 ms
# per column, and a repository can have tens of thousands of columns).
.stats_row <- function(...) list2DF(list(...))

# The most distinct values a column may have for each value to be stored with
# its frequency (`value_counts`), and the most characters kept of a value.
# Text values that are ordered answers, told from the values alone. Two
# kinds, each needing at least three values apart from the neutral ones
# ("prefer not to say", "other", "n/a"):
#
# * ranges of numbers ("26-30", "65+", ">50", "$50,000 to $74,999", "less
#   than 5"): every value is a range or a plain number and at least two are
#   a range. This needs no list of words, so it holds in any language.
# * ordered answer words: every value belongs to one series of English
#   answers (agreement, frequency, intensity, satisfaction, likelihood,
#   quality, amount).
#
# On 91 studies with 6,559 text columns of at most 20 values, the ranges
# were found in 11 columns of 6 studies (8 of the 9 sets read were right:
# income and age groups) and the answer words in 40 columns of 2 studies.
# Ordered answers in other languages, education levels and graded phrases
# ("slightly good outcome") are not found, and stay nominal.
.ordered_neutral_re <- paste0(
  "^(neutral|neither.*|undecided|prefer not to (say|answer)|don.?t know|",
  "do not know|not sure|unsure|n/?a|none|unknown|other|not applicable|",
  "no answer|)$")
.ordered_series_re <- c(
  agreement    = "\\b(agree|disagree)\\b",
  frequency    = paste0("\\b(never|rarely|seldom|sometimes|occasionally|often|",
                        "frequently|usually|always|most of the time|every day|",
                        "daily|weekly|monthly|yearly|once|twice|",
                        "every time|each time|all the time|hardly ever|",
                        "half the time|most times|some of the time|",
                        "none of the time|constantly|regularly)\\b"),
  intensity    = paste0("\\b(not at all|a little|slightly|somewhat|moderately|",
                        "quite a bit|very much|extremely|a lot|completely)\\b"),
  satisfaction = "\\b(satisfied|dissatisfied)\\b",
  likelihood   = "\\b(likely|unlikely)\\b",
  quality      = "^(very )?(poor|fair|good|bad|excellent)$",
  amount       = "^(very )?(low|medium|moderate|high)$")

# The place of each answer word on its scale, from low to high, for the
# frequencies of an ordered text column in the order of the scale. Words of
# one place are interchangeable ("rarely", "seldom"); a column with two of
# them gets no order (.col_ordered_rank()).
.ordered_word_rank <- c(
  # frequency
  "never" = 0, "none of the time" = 0, "almost never" = 1, "hardly ever" = 1,
  "rarely" = 1, "seldom" = 1, "occasionally" = 2, "sometimes" = 2,
  "some of the time" = 2, "half the time" = 3, "often" = 4, "frequently" = 4,
  "regularly" = 4, "usually" = 5, "most of the time" = 5, "most times" = 5,
  "almost always" = 6, "always" = 7, "every time" = 7, "each time" = 7,
  "all the time" = 7, "constantly" = 7,
  # intensity
  "not at all" = 0, "a little" = 1, "a little bit" = 1, "slightly" = 1,
  "somewhat" = 2, "moderately" = 2, "quite a bit" = 3, "a lot" = 3,
  "very much" = 4, "extremely" = 4, "completely" = 4,
  # quality and amount
  "very poor" = 0, "very bad" = 0, "poor" = 1, "bad" = 1, "fair" = 2,
  "good" = 3, "very good" = 4, "excellent" = 5,
  "very low" = 0, "low" = 1, "medium" = 2, "moderate" = 2, "high" = 3,
  "very high" = 4)

#' The order of the distinct values of an ordered text column
#'
#' Ranks the values of a column that [.col_ordered_text()] found ordered,
#' from the low to the high end of the scale, so that their frequencies can
#' be given in that order. Answer words: an agreement, satisfaction or
#' likelihood answer by its direction and strength ("strongly disagree" <
#' "disagree" < "somewhat disagree" < neutral < "somewhat agree" < "agree" <
#' "strongly agree"), any other by .ordered_word_rank. Ranges of numbers by
#' their first number ("under 18" before "18-24", "65+" after "55-64").
#' A neutral answer is in the middle of a scale with two directions; the
#' others ("don't know", "n/a", "other") come after the scale.
#'
#' @param u the distinct values of the column
#' @param kind what .col_ordered_text() gave: "ordered answer words" or
#'   "ranges of numbers"
#' @returns a number per value (Inf for a value after the scale), or NULL
#'   when a value cannot be placed or two values have the same place: then
#'   no order is given
#' @noRd
.col_ordered_rank <- function(u, kind) {
  tryCatch({
    v <- tolower(trimws(gsub('^"|"$', "", trimws(as.character(u)))))
    v <- trimws(sub("[.!]+$", "", sub("^[-0-9]+[.):]?\\s+", "", v)))
    neutral <- grepl(.ordered_neutral_re, v, perl = TRUE)
    rank <- rep(NA_real_, length(v))
    if (identical(kind, "ranges of numbers")) {
      num <- "\\d[\\d,]*(\\.\\d+)?"
      first <- suppressWarnings(as.numeric(gsub(",", "", regmatches(v, regexpr(num, v, perl = TRUE)))))
      got <- grepl(num, v, perl = TRUE)
      rank[got] <- first
      below <- grepl("^(<|under|below|less than|fewer than|up to|unter|weniger als)", v[got])
      above <- grepl("^(>|over|above|more than|mehr als)|\\+|or (more|older|above|over)", v[got])
      rank[got] <- rank[got] - 0.5 * below + 0.5 * above
    } else if (identical(kind, "ordered answer words")) {
      bi <- regmatches(v, regexec(paste0(
        "^(strongly |completely |totally |very |extremely )?",
        "(somewhat |slightly |mildly |moderately |mostly |partly |a little )?",
        "(agree|disagree|satisfied|dissatisfied|likely|unlikely)$"), v))
      is_bi <- lengths(bi) == 4
      for (i in which(is_bi)) {
        m <- bi[[i]]
        pos <- m[4] %in% c("agree", "satisfied", "likely")
        step <- if (nzchar(m[2])) 3 else if (nzchar(m[3])) 1 else 2
        rank[i] <- if (pos) 3 + step else 3 - step
      }
      # "not at all satisfied", "not likely": the low end of the scale
      neg <- regmatches(v, regexec("^not (at all )?(agree|satisfied|likely|concerned|happy|important)$", v))
      for (i in which(lengths(neg) == 3 & is.na(rank))) rank[i] <- if (nzchar(neg[[i]][2])) 0 else 1
      if (any(is_bi)) rank[grepl("^(neutral|neither.*|undecided)$", v)] <- 3
      other <- is.na(rank) & !neutral
      rank[other] <- unname(.ordered_word_rank[v[other]])
      # "No, never", "Yes, always": the answer after the yes or no
      again <- is.na(rank) & !neutral
      rank[again] <- unname(.ordered_word_rank[sub("^(no|yes),?\\s+", "", v[again])])
    } else {
      return(NULL)
    }
    rank[is.na(rank) & neutral] <- Inf
    placed <- rank[is.finite(rank)]
    if (anyNA(rank) || length(placed) < 3 || anyDuplicated(placed)) return(NULL)
    rank
  }, error = function(e) NULL)
}

#' Are the distinct text values of a column ordered answers?
#'
#' @param u the distinct values of a text column
#' @returns "ranges of numbers", "ordered answer words" or NA
#' @noRd
.col_ordered_text <- function(u) {
  tryCatch({
    v <- tolower(trimws(gsub('^"|"$', "", trimws(as.character(u)))))
    v <- v[!grepl(.ordered_neutral_re, v, perl = TRUE)]
    if (length(v) < 3) return(NA_character_)
    # a number, with a currency sign before it or a unit after it
    num <- "[^\\s\\w.,<>=+-]?\\s?\\d[\\d,.]*\\s?[%k]?"
    range <- paste0(
      "^(", num, "\\s?(-|\\p{Pd}|to|bis)\\s?", num,
      "|", num, "\\s?\\+",
      "|(<|>|<=|>=|under|over|below|above|less than|more than|fewer than|",
      "at least|up to|unter|mehr als|weniger als)\\s?", num,
      "|", num, "\\s?(or|and|oder|und)\\s?(more|less|older|younger|above|",
      "below|over|under|mehr|weniger)",
      ")(\\s?[a-z.]+){0,3}$")
    is_range <- grepl(range, v, perl = TRUE)
    plain <- grepl(paste0("^", num, "(\\s?[a-z.]+){0,2}$"), v, perl = TRUE)
    # the ranges of a scale do not overlap ("18-25", "26-35"); codes written
    # as two numbers do ("1545-7885" and "1549-1676", ISSNs, were taken for
    # ranges of numbers)
    two <- regmatches(v, regexec(paste0("^\\D{0,3}(", num, ")\\s?(-|\\p{Pd}|to|bis)\\s?\\D{0,3}(", num, ")"),
                                 v, perl = TRUE))
    two <- two[lengths(two) >= 4]
    if (length(two)) {
      as_num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", x)))
      lo <- vapply(two, function(m) as_num(m[2]), numeric(1))
      hi <- vapply(two, function(m) as_num(m[length(m)]), numeric(1))
      o <- order(lo)
      if (anyNA(lo) || anyNA(hi) || any(hi < lo) ||
          (length(o) > 1 && any(hi[o][-length(o)] > lo[o][-1]))) is_range[] <- FALSE
    }
    if (sum(is_range) >= 2 && all(is_range | plain)) return("ranges of numbers")
    # (a number before the answer, "1. Agree", is not part of the answer)
    w <- sub("^[-0-9]+[.):]?\\s+", "", v)
    w <- w[!grepl(.ordered_neutral_re, w, perl = TRUE)]
    if (length(w) < 3) return(NA_character_)
    for (re in .ordered_series_re)
      if (all(grepl(re, w, perl = TRUE))) return("ordered answer words")
    NA_character_
  }, error = function(e) NA_character_)
}

# A column name that a reader gave because the file had none: readxl's
# "...4", data_check's own "col_4", "V4" for a file without a header row, and
# read.csv's "X" and "X.4".
.unnamed_col_re <- "^(\\.\\.\\.\\d+|col_\\d+|V\\d+|X(\\.\\d+)?|Unnamed.*|)$"
# The share of such columns from which a table has no column names.
.unnamed_table_share <- 0.5

.value_counts_max <- 20L
.value_counts_nchar <- 40L

# What can be said of a column's values without interpreting them: facts that
# hold whatever the column measures. `x_raw` is the column, `counts` whether
# its values may be copied (FALSE for an identifier or free text).
#   whole          every value that is a number is a whole number (NA: no numbers)
#   all_different  every value occurs once (and there are at least two)
#   equal_counts   every value occurs equally often, and more than once
#   mode, mode_n   the most frequent value and how often it occurs
#   value_counts   each value with its frequency, as JSON ("{\"1\":12,\"2\":30}"),
#                  when there are at most .value_counts_max distinct values that
#                  are not all different (DDI: category statistics, frequency)
.col_value_facts <- function(x_raw, counts = TRUE, x_for_stats = NULL) {
  none <- list(whole = NA, all_different = NA, equal_counts = NA,
               mode = NA_character_, mode_n = NA_integer_,
               value_counts = NA_character_, ordered_text = NA_character_)
  if (is.null(x_raw) || !is.null(dim(x_raw)) || !is.atomic(x_raw)) return(none)
  x <- x_raw[!is.na(x_raw)]
  n <- length(x)
  if (n == 0) return(structure(none, n_unique = 0L))
  u <- unique(x)
  k <- length(u)
  attr(none, "n_unique") <- k   # for data_col_stats(), so it is not found twice
  # (when every value differs, each occurs once: no need to count them)
  cnt <- if (k == n) rep(1L, k) else tabulate(match(x, u), k)
  # the values as numbers: the column itself, or what data_check read as
  # numbers (`x_for_stats`); text that is not numbers is not parsed again
  num <- if (.plain_number(x)) x else if (is.null(x_for_stats)) numeric(0) else
    suppressWarnings(as.numeric(x_for_stats))
  num <- num[!is.na(num) & is.finite(num)]
  out <- none
  out$whole <- if (length(num)) all(num == floor(num)) else NA
  out$all_different <- k == n && n > 1
  out$equal_counts <- k > 1 && cnt[1] > 1 && all(cnt == cnt[1])
  # the values of an identifier, of a column in which every value differs and
  # of free text are not copied (a plain number is never that long, and is not
  # turned into text to find out: see .plain_number())
  if (!isTRUE(counts) || out$all_different ||
      (!.plain_number(x) && .median_nchar(x) > .value_counts_nchar)) return(out)
  top <- which.max(cnt)
  out$mode <- substr(as.character(u[top]), 1, .value_counts_nchar)
  out$mode_n <- cnt[top]
  if (k > .value_counts_max) return(out)
  # text values that are ordered answers (see .col_ordered_text())
  if (!.plain_number(x) && k >= 3) out$ordered_text <- .col_ordered_text(u)
  # numbers in ascending order, ordered answers in the order of their scale
  # (from "never" to "every time"), other values from the most to the least
  # frequent; neutral answers after the scale, by frequency
  rank <- if (!is.na(out$ordered_text)) .col_ordered_rank(u, out$ordered_text)
  ord <- if (length(num) == n && k > 1) order(.parse_comma_numeric(u)) else
    if (!is.null(rank)) order(rank, -cnt) else order(-cnt)
  key <- substr(as.character(u[ord]), 1, .value_counts_nchar)
  key[!nzchar(key)] <- "(blank)"   # a JSON object needs a name for each value
  cnt <- cnt[ord]
  # values that are the same once shortened are counted together
  if (anyDuplicated(key)) {
    cnt <- as.integer(tapply(cnt, factor(key, levels = unique(key)), sum))
    key <- unique(key)
  }
  out$value_counts <- tryCatch(
    as.character(jsonlite::toJSON(stats::setNames(as.list(cnt), key), auto_unbox = TRUE)),
    error = function(e) NA_character_)
  out
}

#' Summary statistics for a column
#'
#' The counts and the facts about the values are given for every column; the
#' numeric statistics only when `x_for_stats` holds numbers.
#'
#' @param x_for_stats a numeric vector (may contain NA), or NULL for a column
#'   that is not numeric
#' @param x_raw the raw source column (for n / n_missing / n_unique and the
#'   facts about its values)
#' @param counts whether the column's values may be copied into the result
#'   (`mode`, `value_counts`); FALSE for an identifier or free text
#'
#' @returns a one-row data.frame of statistics: `n`, `n_missing`, `n_unique`,
#'   the numeric statistics, and the facts `whole` (only whole numbers),
#'   `all_different` (every value occurs once), `equal_counts` (every value
#'   occurs equally often), `mode` and `mode_n` (the most frequent value and
#'   its frequency) and `value_counts` (each value with its frequency, as
#'   JSON, for a column with at most 20 distinct values).
#' @export
#' @keywords internal
#' @examples
#' x <- c(1, 2, NA, 4)
#' data_col_stats(x, x)
#' data_col_stats(NULL, c("yes", "no", "yes"))$value_counts
data_col_stats <- function(x_for_stats, x_raw, counts = TRUE) {
  facts <- .col_value_facts(x_raw, counts, x_for_stats)
  # (the distinct values are found once, by .col_value_facts())
  out <- .data_col_numbers(x_for_stats, x_raw, attr(facts, "n_unique"))
  attr(facts, "n_unique") <- NULL
  # (adding the facts as columns of the one row; cbind() of two data frames
  # for every column of every file took a measurable part of a run)
  out[names(facts)] <- facts
  out
}

# The counts and numeric statistics of data_col_stats().
.data_col_numbers <- function(x_for_stats, x_raw, n_unique = NULL) {
  # A column is not always a vector. `jsonlite` turns a nested API response into
  # a data frame whose columns are THEMSELVES data frames (or matrices, or
  # lists) -- common in .RData/.rds files holding a saved API result. For those,
  # is.na() returns a MATRIX rather than a vector, so `x_raw[!is.na(x_raw)]`
  # flattens to one element per cell and n_unique below becomes one number per
  # cell instead of one number. data.frame() then recycles that into as many
  # rows as there were cells, and data_check's do.call(rbind, ...) over the
  # columns fails with "length of 'dimnames' [2] not equal to array extent".
  #
  # There are no summary statistics for such a column anyway, so report it as
  # unsummarisable: one row, counts of the values it holds, statistics NA. The
  # column is still listed and still classified; only its statistics are blank.
  if (!is.null(dim(x_raw)) || (!is.atomic(x_raw) && !is.null(x_raw))) {
    n_val <- NROW(x_raw)
    return(.stats_row(
      n = n_val, n_missing = 0L, n_unique = NA_integer_,
      mean = NA_real_, sd = NA_real_, se = NA_real_, median = NA_real_,
      min = NA_real_, max = NA_real_, range = NA_real_, p25 = NA_real_,
      p75 = NA_real_, iqr = NA_real_, skewness = NA_real_, kurtosis = NA_real_
    ))
  }

  n_unique_val <- if (is.null(n_unique)) length(unique(x_raw[!is.na(x_raw)])) else n_unique
  empty_stats <- function(n, n_miss) .stats_row(
    n = n, n_missing = n_miss, n_unique = n_unique_val,
    mean = NA_real_, sd = NA_real_, se = NA_real_, median = NA_real_,
    min = NA_real_, max = NA_real_, range = NA_real_, p25 = NA_real_,
    p75 = NA_real_, iqr = NA_real_, skewness = NA_real_, kurtosis = NA_real_
  )

  if (is.null(x_for_stats)) {
    n_miss <- sum(is.na(x_raw)); n_val <- length(x_raw) - n_miss
    return(empty_stats(n_val, n_miss))
  }

  # x_for_stats may hold non-numeric text (e.g. a coding sheet's long free-text
  # column pushed through here): as.numeric() would emit "NAs introduced by
  # coercion" -- surfaced as `In FUN(X[[i]], ...)` because this runs inside
  # data_check's per-column lapply. The NAs are expected and discarded on the
  # next line, so the warning is pure noise; suppress it, matching every other
  # coercion of raw column values in this file.
  x <- suppressWarnings(as.numeric(x_for_stats))
  x <- x[!is.na(x) & !is.nan(x)]
  n <- length(x)
  n_miss <- sum(is.na(x_for_stats))
  if (n == 0) return(empty_stats(0L, n_miss))

  mn <- mean(x)
  s  <- if (n > 1) stats::sd(x) else NA_real_
  p25 <- stats::quantile(x, 0.25, names = FALSE)
  p75 <- stats::quantile(x, 0.75, names = FALSE)
  .stats_row(
    n = n, n_missing = n_miss, n_unique = n_unique_val,
    mean = mn,
    sd = s,
    se = if (!is.na(s)) s / sqrt(n) else NA_real_,
    median = stats::median(x),
    min = min(x), max = max(x), range = max(x) - min(x),
    p25 = p25, p75 = p75, iqr = p75 - p25,
    skewness = if (n > 2 && !is.na(s) && s > 0) mean((x - mn)^3) / s^3 else NA_real_,
    kurtosis = if (n > 3 && !is.na(s) && s > 0) mean((x - mn)^4) / s^4 - 3 else NA_real_
  )
}

