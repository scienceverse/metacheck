# -- Column facets (orthogonal properties, DDI-style) --------------------------
# A data column has several INDEPENDENT properties, and collapsing them into one
# `col_type` enum (the old model) conflated things that are not alternatives:
# how the value is stored, what measurement level it is on, and what it actually
# measures. Following DDI (which separates RepresentedVariable representation,
# @classificationLevel, the Variable->Concept link, VariableRole and UnitType) we
# describe each column with orthogonal facets instead:
#
#   representation     numeric | text | datetime | code | empty
#                      (how the value is stored/represented)
#   measurement_level  nominal | ordinal | interval | ratio | continuous | NA
#                      (DDI @classificationLevel; "continuous" is interval
#                      or ratio, not known which; data_check stores NA as
#                      "unknown", see .col_shape_level())
#   concept            reaction_time | accuracy | age | gender | race | likert |
#                      condition | id | date | timestamp | NA
#                      (what the column measures; DDI Variable->Concept)
#   role               identifier | measure | condition | timestamp | measure
#                      (how it functions in the dataset; DDI VariableRole)
#   unit               seconds | milliseconds | years | NA (DDI UnitType)
#   quality            ok | empty | constant | near_constant (data state)
#   parse_note         NA | comma_decimal | mostly_numeric
#                      (a representation quirk, NOT a type -- was a fake col_type)
#
# `data_col_facets()` derives these from the existing rule primitive
# `data_col_type()` (kept internal so its battle-tested edge cases -- UTF-8
# guard, date threshold, comma-decimal, text-length -- are preserved) plus the
# concept detectors below. Rules run always; the LLM (in data_check) only fills
# facets the rules left NA.

# Concept detector: name+value agreement, same discipline as the demographic
# detector. Returns a concept code or NA. Order matters -- the first match wins,
# so specific concepts (reaction_time) are tried before generic ones.
#
# All four name checks below match against the LOWERCASED but UN-stripped
# column name, with (^|[^a-z])...([^a-z]|$) boundary anchoring -- the same
# style already used by .RT_NAME_RE/.ACC_NAME_RE/cond_name in
# .detect_task_columns() below (which .concept_is_rt/.concept_is_accuracy now
# call directly, rather than maintaining a second, divergent copy of the same
# pattern). An earlier version matched against .qualtrics_key(col_name) --
# fully alnum-stripped, which destroys every separator a real column name has
# (e.g. "response_time_break" -> "responsetimebreak"), so word-boundary
# anchoring was IMPOSSIBLE on that stripped form; bare "rt"/"time"/"condition"
# substrings matched inside ordinary words ("effort", "Thwart", "cohort",
# "Timeline", "conditions_diabetes") purely because those substrings happened
# to appear. Verified against ~40,000 real column names from the cached
# corpus: the old patterns false-matched dozens of unrelated columns per
# concept (e.g. every "*Thwart" scale item as reaction_time, a medical-history
# checklist "conditions_asthma"/"conditions_diabetes"/... as condition/group
# assignment); this fix eliminates those without losing genuine matches.

# Reaction/response time: a numeric column named rt/latency/response time whose
# values are plausible durations. We do not fix the unit here (ms vs s); that is
# the `unit` facet, inferred separately.
.concept_is_rt <- function(col_name, x) {
  if (!grepl(.RT_NAME_RE, tolower(col_name), perl = TRUE)) return(FALSE)
  num <- .parse_comma_numeric(x)   # each distinct value once
  num <- num[!is.na(num)]
  if (length(num) < 3) return(TRUE)          # name is strong enough on its own
  # Durations are non-negative; a column with many negatives is not an RT.
  mean(num >= 0) >= 0.95
}

# Accuracy/correctness: a 0/1 (or boolean, or correct/incorrect) column named
# acc/correct/hit/error.
.concept_is_accuracy <- function(col_name, x) {
  if (!grepl(.ACC_NAME_RE, tolower(col_name), perl = TRUE)) return(FALSE)
  v <- tolower(trimws(as.character(x)))
  v <- v[!is.na(v) & nzchar(v)]
  if (length(v) < 3) return(TRUE)
  u <- unique(v)
  num <- suppressWarnings(as.numeric(u))
  is01 <- all(!is.na(num)) && all(num %in% c(0, 1))
  is_bool <- all(u %in% c("true", "false", "correct", "incorrect", "hit",
                          "miss", "yes", "no", "right", "wrong"))
  is01 || is_bool
}

# Condition/group assignment: a low-cardinality column named condition/group/
# treatment/arm/cond. Kept deliberately name-driven (values look like any other
# categorical), so it never steals a genuine gender/accuracy column.
.concept_is_condition <- function(col_name) {
  grepl("(^|[^a-z])(cond|condition|group|treatment|arm|manipulation|between|within)([^a-z]|$)",
        tolower(col_name), perl = TRUE)
}

# Date/time formats seen in real psychology repositories, ordered so the
# DATETIME set is always tried first: a full timestamp also parses as a bare
# date (strptime ignores trailing text), so testing dates first would classify
# every timestamp as a date. Checked against values pulled from a cache of 849
# real OSF repositories -- the two PsychoPy/compact forms below are there
# because a plain "\\d{1,2}:\\d{2}" test misses them:
#   "2020-05-19_16h20.01.792"  PsychoPy writes the hour separator as `h`
#   "2022_Feb_08_1523"         compact, no separator between hour and minute
.DATETIME_FMTS <- c(
  "%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M",
  "%d/%m/%Y %H:%M:%S", "%m/%d/%Y %H:%M:%S", "%Y/%m/%d %H:%M:%S",
  "%d-%m-%Y %H:%M:%S", "%Y-%m-%d_%Hh%M",    "%Y_%b_%d_%H%M"
)
.DATE_FMTS <- c(
  "%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y", "%Y/%m/%d", "%d-%m-%Y",
  "%m/%d/%y", "%d/%m/%y", "%d %b %Y", "%B %d, %Y"
)

# What fraction of `v` parses under the best-fitting of `fmts`? The best SINGLE
# format is used rather than "parsed by any", because a column is written in one
# format -- allowing a mixture would let two half-matching formats add up to a
# spurious pass.
.parse_frac_sample <- 1000L
.parse_frac <- function(v, fmts) {
  # A strptime-style format (dashes, slashes, colons, or a month name) can
  # never match a bare number, so a numeric column always parses at 0 -- but
  # getting there the slow way (stringify + up to 18 as.POSIXct() passes over
  # the full column) is expensive. Confirmed live on a real 331k-row Darwin
  # Core file: a numeric "day" column (day-of-month, matched by
  # .concept_is_date()'s name regex on "day") alone cost 2.27s of an 11.3s
  # total classification pass, ~10x every other column. Skipping straight to
  # 0 for a numeric column changes no result, only the time to reach it.
  if (is.numeric(v)) return(0)
  # each distinct value once, weighed by how often it occurs (as in
  # .text_counts()): a column of 50,000 dates was parsed value by value
  if (inherits(v, "text_counted") || !is.atomic(v)) {
    tc <- .text_counts(v, trim = FALSE)
    u <- tc$values
    un <- tc$n
  } else {
    u <- unique(v)
    un <- tabulate(match(v, u), nbins = length(u))
  }
  # A column is written in one format, so the share of values that a format
  # reads is found from up to .parse_frac_sample distinct values spread over
  # the column; a column with no more distinct values is read whole, as
  # before. Each of up to 18 formats was tried on every distinct value: a
  # column of time stamps taken every few minutes over six years (several
  # hundred thousand distinct values) took more than a minute, most of it
  # turning the values into text and back into times.
  if (length(u) > .parse_frac_sample) {
    pick <- unique(round(seq(1, length(u), length.out = .parse_frac_sample)))
    u <- u[pick]
    un <- un[pick]
  }
  s <- as.character(u)
  s_u <- unique(s)
  n <- as.vector(rowsum(un, match(s, s_u)))
  keep <- !is.na(s_u) & nzchar(s_u)
  v <- s_u[keep]
  n <- n[keep]
  if (!length(v)) return(0)
  # strptime (as.POSIXct's parser) hard-errors -- rather than returning NA --
  # on an input string longer than ~1000 characters (R's internal strptime
  # buffer is fixed-size; confirmed live: 1000 chars parses, 1020+ always
  # errors "input string is too long"). A free-text column (e.g. an
  # open-ended survey response) routinely has values that long, and this
  # crashed data_check entirely -- not just this one column -- the moment
  # such a column was checked. No real date/datetime value is anywhere near
  # 200 characters, so treat an overlong value as simply unparseable (NA),
  # the same as any other value that fails to match a format.
  v[nchar(v) > 200] <- NA_character_
  best <- 0
  for (f in fmts) {
    p <- suppressWarnings(as.POSIXct(v, format = f, tz = "UTC"))
    best <- max(best, sum(n[!is.na(p)]) / sum(n))
    if (best >= 1) break
  }
  best
}

# Timestamp (a clock time / datetime the event happened) vs a plain date. Both
# have representation `datetime`; the concept distinguishes a full timestamp
# (has a time component) from a calendar date.
#
# Decided by PARSING the values, not by pattern-matching a time component. A
# bare-numeric column (likert responses, participant ids, reaction times in ms,
# ages, four-digit years) parses under none of these formats, so this cannot
# steal a non-date column -- verified against each of those cases explicitly.
.concept_is_timestamp <- function(col_name, x) {
  name_ok <- grepl("(^|[^a-z])(time|timestamp|datetime|onset|startdate|enddate|recordeddate)([^a-z]|$)",
                   tolower(col_name), perl = TRUE)
  if (!name_ok) return(FALSE)
  .parse_frac(x, .DATETIME_FMTS) >= 0.5
}

# A calendar date with no clock time (date of birth, test date, a bare
# collection date). Checked AFTER .concept_is_timestamp() in data_col_concept(),
# so a column carrying a full timestamp is never reduced to "date".
.concept_is_date <- function(col_name, x) {
  name_ok <- grepl("(^|[^a-z])(date|dob|birth|birthday|geboorte|dated)([^a-z]|$)|(^|[^a-z])(day|dag)([^a-z]|$)",
                   tolower(col_name), perl = TRUE)
  if (!name_ok) return(FALSE)
  # Must NOT look like a timestamp (that is the other concept), and must parse
  # as a date. The datetime test comes first for the same ordering reason the
  # format vectors are ordered: a timestamp satisfies both.
  if (.parse_frac(x, .DATETIME_FMTS) >= 0.5) return(FALSE)
  .parse_frac(x, .DATE_FMTS) >= 0.5
}

#' Detect the substantive concept a column measures
#'
#' A content classifier for the *concept* facet (what the column measures),
#' independent of how it is stored or its measurement level. Uses name+value
#' agreement like [data_check_demographic()], which it wraps for the demographic
#' concepts. Rules-only and deterministic; concepts under cryptic names are left
#' `NA` for the LLM tier in `data_check` to fill.
#'
#' @param col_name the column's name
#' @param x the column's values
#'
#' @returns one of `"reaction_time"`, `"accuracy"`, `"condition"`, `"age"`,
#'   `"gender"`, `"race"`, `"timestamp"`, or `NA_character_`. (`id`, `date` and
#'   `likert` concepts are assigned by [data_col_facets()] from the role /
#'   representation / measurement level, not here.)
#' @export
#' @keywords internal
#' @examples
#' data_col_concept("rt", c(512, 640, 498))
#' data_col_concept("gender", c("male", "female", "female"))
data_col_concept <- function(col_name, x) {
  if (is.null(col_name) || length(col_name) != 1 || is.na(col_name) ||
      !nzchar(col_name)) return(NA_character_)
  if (is.na(iconv(col_name, "UTF-8", "UTF-8")))
    col_name <- iconv(col_name, "latin1", "UTF-8", sub = "")

  if (.concept_is_rt(col_name, x))        return("reaction_time")
  if (.concept_is_accuracy(col_name, x))  return("accuracy")
  demo <- data_check_demographic(col_name, x)
  if (!is.na(demo))                       return(demo)
  # Timestamp before date: a full timestamp satisfies both tests, and the more
  # specific concept wins.
  if (.concept_is_timestamp(col_name, x)) return("timestamp")
  if (.concept_is_date(col_name, x))      return("date")
  if (.concept_is_condition(col_name)) return("condition")
  # NOTE: no `likert` rule here, deliberately. .is_likert_item() (used for scale
  # BLOCK detection) tests values only -- whole numbers, 3-11 distinct levels, a
  # narrow range -- which describes a rating item and a trial counter equally
  # well. Validated against 3145 real columns from 120 cached repositories: it
  # fired 389 times, and the most frequent hits were `block`, `round`,
  # `Trial Number`, PsychoPy loop indices (resp_loop.thisIndex/.thisN), stimulus
  # ids (arcade_id_L/R) and key-press codes (resp_*.keys) -- not rating scales.
  # Genuine items ("british_entitative_1_1") were a small minority. A single
  # column carries too little signal; .detect_scale_blocks() gets this right
  # because it sees a RUN of same-prefix columns sharing one response range.
  NA_character_
}

# Map the old rule primitive's col_type onto a (representation, level) pair.
# This is where the conflated enum is untangled into two orthogonal facets.
.coltype_to_facets <- function(ct) {
  switch(ct %||% "unknown",
    empty       = c(rep = "empty",    lvl = NA_character_),
    constant    = c(rep = NA_character_, lvl = NA_character_),  # rep unknown w/o values
    binary      = c(rep = NA_character_, lvl = "nominal"),
    date        = c(rep = "datetime", lvl = "interval"),
    text        = c(rep = "text",     lvl = NA_character_),
    id          = c(rep = "text",     lvl = "nominal"),
    continuous                    = c(rep = "numeric", lvl = "continuous"),
    continuous_comma_decimal      = c(rep = "numeric", lvl = "continuous"),
    continuous_outliers_excluded  = c(rep = "numeric", lvl = "continuous"),
    c(rep = NA_character_, lvl = NA_character_)
  )
}

#' Describe a data column as orthogonal facets (DDI-style)
#'
#' Replaces the single `col_type` enum with independent properties, so the
#' numeric character of a column (how it is stored, its measurement level) is
#' kept separate from what it measures (its concept) and how it functions (its
#' role). See the facet vocabulary in the "Column facets" section of this file.
#'
#' Derives representation, measurement level, role, quality and a parse note from
#' the rule primitive [data_col_type()] (preserving its edge cases), and the
#' concept from [data_col_concept()]. The `id`/`date` concepts are inferred here
#' from the role / representation, and `likert` from `in_scale_block` (see that
#' argument). `unit` is left `NA` for concepts whose unit is not implied
#' (an LLM/codebook can fill it); `reaction_time` seeds `seconds`/`milliseconds`
#' from the value magnitude.
#'
#' @param col_name the column's name
#' @param values the column's values
#' @param in_scale_block whether this column belongs to a detected scale block
#'   (a run of consecutive same-prefix columns sharing a response range -- see
#'   `.detect_scale_blocks()`), which is what makes it a `likert` item. Requires
#'   the whole data frame to determine, so the caller supplies it; `NA` (the
#'   default) means unknown and leaves the concept alone. A column's own values
#'   cannot decide this -- whole numbers over a narrow range describe a trial
#'   counter as readily as a rating item.
#'
#' @returns a list with `representation`, `measurement_level`, `concept`,
#'   `role`, `unit`, `quality`, `parse_note`, plus the numeric helpers carried
#'   over from [data_col_type()] (`numeric_values`, `n_coerced`, `is_numeric`,
#'   `ambiguous`) so `data_check` can compute statistics and target the LLM.
#' @author Daniel Lakens and Levi Baruch
#' @export
#'
#' @examples
#' data_col_facets("RT", c(543, 612, 498, 701))
#' data_col_facets("subject_id", c("s01", "s02", "s03"))
data_col_facets <- function(col_name, values, in_scale_block = NA) {
  prim <- data_col_type(col_name, values)      # the rule primitive
  ct   <- prim$col_type
  x_noNA <- values[!is.na(values)]
  n_noNA <- length(x_noNA)
  n_unique <- length(unique(x_noNA))
  # the values as numbers, worked out once: three places below need them
  num_noNA <- NULL
  as_num <- function() {
    if (is.null(num_noNA)) num_noNA <<- .parse_comma_numeric(x_noNA)
    num_noNA
  }

  # representation + measurement_level from the (untangled) col_type.
  f <- .coltype_to_facets(ct)
  representation <- unname(f["rep"])
  measurement_level <- unname(f["lvl"])

  # A constant/binary column's representation is decided by its actual storage.
  if (is.na(representation) && n_noNA > 0) {
    num <- as_num()
    representation <- if (mean(!is.na(num)) >= 0.8) "numeric" else "text"
  }

  # quality: constant/empty are a data STATE, not a type. (near_constant is a
  # data_validate finding; here we surface the exact-constant/empty case.)
  quality <- if (identical(ct, "empty") || n_noNA == 0) "empty"
             else if (identical(ct, "constant") || n_unique == 1) "constant"
             else "ok"

  # concept (rules); fall through to structural concepts.
  concept <- data_col_concept(col_name, values)

  # role: an id column is an identifier; a timestamp/date column is temporal;
  # everything else defaults to a measure. condition concept -> condition role.
  role <- if (identical(ct, "id")) "identifier"
          else if (identical(concept, "timestamp") || identical(ct, "date")) "timestamp"
          else if (identical(concept, "condition")) "condition"
          else "measure"

  # Structural concepts that follow from other facets rather than name+value:
  if (is.na(concept)) {
    if (identical(role, "identifier")) concept <- "id"
    else if (identical(ct, "date"))    concept <- "date"
    else if (identical(representation, "datetime")) concept <- "timestamp"
  }

  # Likert: decided by whether the column belongs to a detected SCALE BLOCK (a
  # run of consecutive same-prefix columns sharing a response range -- see
  # .detect_scale_blocks()), not by the column's own values.
  #
  # The values alone cannot carry this. .is_likert_item() asks whether a column
  # holds whole numbers with 3-11 distinct levels in a narrow range, which
  # describes a rating item and a trial counter equally well. Over 3145 columns
  # from 120 real repositories, using it per-column claimed 242 columns that are
  # plainly not scales -- `round`, `block`, PsychoPy loop indices
  # (resp_loop.thisIndex/.thisN/.thisTrialN), stimulus ids (arcade_id_L/R) and
  # key-press codes (resp_*.keys). Over the same corpus, block detection claimed
  # 133 columns forming 6 groups, each inspected and confirmed a real instrument
  # (UPPS-P's 50 items, three 25-item rating batteries, DotsCol1-5, IQ_short1-3).
  #
  # Not a measured error rate: there is no hand-labelled ground truth here, and
  # the corpus is one sample of 120 files. Known structural limits -- a scale
  # whose items are not CONSECUTIVE columns, one whose item names do not share a
  # prefix after stripping a trailing number (bfi_agree_1 / bfi_extra_1), or one
  # shorter than .scale_min_items -- are missed by construction.
  #
  # `in_scale_block` is therefore supplied by the caller, which has the whole
  # data frame. NA (the default, for a caller describing a single column with no
  # frame context) means "unknown" and claims nothing, rather than falling back
  # to the value-only test that was measured to be wrong.
  if (is.na(concept) && isTRUE(in_scale_block)) {
    concept <- "likert"
    measurement_level <- "ordinal"
  }

  # Concept-implied measurement level: a categorical concept is nominal even
  # when the rules could not decide the level from values alone (e.g. a gender
  # column with >2 spellings did not hit the binary rule).
  if (is.na(measurement_level) &&
      concept %in% c("gender", "race", "accuracy", "condition"))
    measurement_level <- "nominal"

  # Non-numeric values cannot be interval or ratio: those levels require a
  # meaningful distance between values, which text does not have. A column whose
  # values do not parse as numbers is therefore nominal (or ordinal, but only a
  # codebook can say which -- and where an ordering IS derivable the rules above
  # have already set `ordinal` from a scale block, so anything reaching here has
  # no evidence of order).
  #
  # This is the rule that replaced the measurement-level LLM pass: it was being
  # handed exactly these columns -- `object_label` (Wine, Hammock, Binoculars),
  # `event` (onload, subject, mouse), `ll_amt` (the literal string "NULL") --
  # under a prompt asking for the level of a NUMERIC column.
  #
  # `representation == "empty"` is excluded: an all-NA column has no values to
  # be nominal ABOUT, and gets its own stub entry downstream.
  if (is.na(measurement_level) && !isTRUE(prim$is_numeric) &&
      !identical(representation, "empty") && length(x_noNA) > 0) {
    nn <- as_num()
    # "Does not parse as numeric" is judged on the values actually present, so a
    # mostly-text column with a few stray numbers still counts as text.
    if (mean(!is.na(nn)) < 0.5) measurement_level <- "nominal"
  }

  # unit: implied by a few concepts; NA otherwise.
  unit <- NA_character_
  if (identical(concept, "reaction_time")) {
    num <- as_num()
    num <- num[!is.na(num) & num > 0]
    # Median RT above ~100 is almost certainly milliseconds; below, seconds.
    unit <- if (length(num) > 0 && stats::median(num) >= 100) "milliseconds"
            else if (length(num) > 0) "seconds" else NA_character_
    if (is.na(measurement_level) || identical(measurement_level, "continuous"))
      measurement_level <- "ratio"
  } else if (identical(concept, "age")) {
    unit <- "years"
    if (is.na(measurement_level) || identical(measurement_level, "continuous"))
      measurement_level <- "ratio"
  }

  # parse_note: the representation quirk the old fake col_types encoded.
  parse_note <- if (identical(ct, "continuous_comma_decimal")) "comma_decimal"
                else if (identical(ct, "continuous_outliers_excluded")) "mostly_numeric"
                else NA_character_

  list(
    representation    = representation,
    measurement_level = measurement_level,
    concept           = concept,
    role              = role,
    unit              = unit,
    quality           = quality,
    parse_note        = parse_note,
    # carried over for data_check's statistics + LLM targeting:
    numeric_values = prim$numeric_values,
    n_coerced      = prim$n_coerced,
    is_numeric     = prim$is_numeric,
    ambiguous      = prim$ambiguous,
    # long text (data_col_type()'s "text"), for the column's shape
    free_text      = identical(ct, "text")
  )
}

# The fewest values a column needs for its shape to be told: with fewer, two
# distinct values or a narrow range say little about the values it can take.
.shape_min_values <- 30L
# The fewest times each value must occur for a column in which every value
# occurs equally often to count as set by the design.
.design_min_each <- 4L
# The fewest neighbouring columns with the same range that count as rating items.
.scale_run_min <- 4L

#' The shape of each column's values, and the level and role that follow
#'
#' Called by data_check on its table of columns, after the statistics of
#' data_col_stats() are known. Three things are kept apart by how certain
#' they are:
#'
#' * `shape` is derived mechanically from the facts about the values (stored
#'   as number, text or date; distinct values; whole numbers; lowest and
#'   highest value), so it holds whatever the column measures: "empty",
#'   "constant", "date or time", "too few values" (fewer than 30), "all
#'   different", "free text", "two values", "few categories" and "many
#'   categories" (text with at most, or more than, 20 distinct values), "few
#'   whole numbers" (at most 20 distinct), "signed numbers" (some below zero),
#'   "whole numbers", "zero to one" and "non-negative numbers".
#' * `measurement_level` is an interpretation, set only as far as the
#'   evidence goes: the weakest level it supports, with the names of
#'   DDI-Lifecycle 3.3 ("continuous": interval or ratio, not known which),
#'   "empty" and "constant" for a column without values or with one value, and
#'   "unknown" where the values do not decide (a few whole numbers can be a
#'   rating, category codes or a count). A few whole numbers are "ordinal"
#'   when they are rating items: numbered items of one name stem
#'   (.detect_scale_blocks()) or a run of neighbouring columns with the same
#'   range. `level_source` names the evidence.
#' * `role` gains two values: "design" for a column in which every value
#'   occurs equally often (at least 4 times: a condition, block, trial or
#'   item set by the design, not measured), and "identifier" for a column in
#'   which every value differs (text, or whole numbers without gaps).
#'
#' @param cols data_check's table of columns, with the columns of
#'   data_col_facets() and data_col_stats()
#' @returns `cols` with `shape` and `level_source` added and
#'   `measurement_level`, `role` and `concept` completed; no level is NA
#' @noRd
.col_shape_level <- function(cols) {
  if (!is.data.frame(cols) || !nrow(cols)) return(cols)
  col <- function(name, default) if (name %in% names(cols)) cols[[name]] else rep(default, nrow(cols))
  n <- col("n", NA_integer_)
  k <- col("n_unique", NA_integer_)
  lo <- col("min", NA_real_)
  hi <- col("max", NA_real_)
  whole <- col("whole", NA) %in% TRUE
  all_diff <- col("all_different", NA) %in% TRUE
  free <- col("free_text", FALSE) %in% TRUE
  number <- cols$representation %in% "numeric" & !is.na(lo)

  # shape: the first rule that holds
  shape <- rep(NA_character_, nrow(cols))
  set <- function(when, value) {
    shape[is.na(shape) & when %in% TRUE] <<- value
  }
  set(col("quality", NA_character_) %in% "empty" | n %in% 0L, "empty")
  set(k == 1, "constant")
  set(cols$representation %in% "datetime", "date or time")
  set(n < .shape_min_values, "too few values")
  # every value differs: text, or whole numbers without gaps (a row or
  # participant number; other whole numbers that all differ can be a
  # measure, such as a reaction time in milliseconds)
  set(all_diff & !free & (!number | (whole & hi - lo + 1 == n)), "all different")
  set(free, "free text")
  set(k == 2, "two values")
  set(!number & k <= .value_counts_max, "few categories")
  set(!number, "many categories")
  set(number & whole & k <= .value_counts_max, "few whole numbers")
  set(number & lo < 0, "signed numbers")
  set(number & whole, "whole numbers")
  set(number & hi <= 1, "zero to one")
  set(number, "non-negative numbers")
  shape[is.na(shape)] <- "unknown"
  cols$shape <- shape

  # role: set by the design, or an identifier, when no rule gave another role
  measure <- cols$role %in% "measure" | is.na(cols$role)
  design <- measure & col("equal_counts", NA) %in% TRUE &
    !is.na(k) & k >= 2 & n / k >= .design_min_each & shape != "free text"
  identifier <- measure & shape == "all different"
  cols$role[design] <- "design"
  cols$role[identifier] <- "identifier"
  if ("concept" %in% names(cols)) cols$concept[identifier & is.na(cols$concept)] <- "id"

  # Rating items by their place in the table: a run of at least
  # .scale_run_min neighbouring columns of a few whole numbers that all have
  # the same lowest (0 or 1) and highest value (at most 10 higher). The
  # numbered items of one name stem are found by .detect_scale_blocks(); this
  # finds the items that are named by their content ("good", "moral",
  # "predictable"). On 100 studies not used to write the rule it found 1,777
  # such columns in 23 studies, and 32 of 34 runs read were rating items.
  item <- shape == "few whole numbers" & lo %in% c(0, 1) & hi - lo <= 10 &
    k >= 3 & !design & is.na(col("table_columns", NA_integer_))
  # (the same walk along neighbouring columns as .detect_scale_blocks(), with
  # the table and the range as what neighbours must share instead of the name)
  key <- ifelse(item %in% TRUE, paste(col("source_file", ""), col("sheet", ""),
                                      lo, hi, sep = "|"), NA_character_)
  in_run <- seq_len(nrow(cols)) %in%
    unlist(.item_runs(key, .scale_run_min), use.names = FALSE)

  # level: an identifier names things; what no rule decided is unknown
  level <- cols$measurement_level
  level[identifier] <- "nominal"
  # what .table_relations() found: a score of items is a measure on a scale
  # of numbers, and codes that pair with a text column are categories
  is_score <- !is.na(col("score_of", NA_character_)) & !identifier
  is_paired <- !is.na(col("labels_from", NA_character_)) & !identifier & !is_score &
    (is.na(level) | !level %in% c("ordinal", "interval", "ratio"))
  level[is_score] <- "continuous"
  level[is_paired] <- "nominal"
  if ("concept" %in% names(cols)) cols$concept[is_score & is.na(cols$concept)] <- "scale_score"
  by_run <- in_run & is.na(level)
  level[by_run] <- "ordinal"
  # text values that are ordered answers (ranges of numbers, answer words)
  ordered <- col("ordered_text", NA_character_)
  is_ordered <- !is.na(ordered) & !identifier & cols$representation %in% "text" &
    (is.na(level) | level %in% "nominal")
  level[is_ordered] <- "ordinal"
  if ("concept" %in% names(cols)) cols$concept[by_run & is.na(cols$concept)] <- "likert"
  level[is.na(level)] <- "unknown"
  # A column without values, or with one value, has no level to tell: it is
  # named for what it is. (DDI-Lifecycle 3.3 and DDI-Codebook 2.5 have no
  # term for either; the two names are metacheck's own.)
  level[shape == "empty"] <- "empty"
  level[shape == "constant"] <- "constant"
  cols$measurement_level <- level
  concept <- col("concept", NA_character_)
  answer_set <- col("answer_set", NA_integer_)
  cols$level_source <- ifelse(
    level %in% c("unknown", "empty", "constant"), "none", ifelse(
    is_score, "equals the mean or sum of items", ifelse(
    is_paired, "pairs one to one with a text column", ifelse(
    level == "interval", "stored as a date", ifelse(
    level == "ratio", "concept", ifelse(
    by_run, "neighbouring columns with the same range", ifelse(
    is_ordered, ordered, ifelse(
    level == "ordinal", "numbered items with the same range", ifelse(
    level == "continuous", "numbers with decimals or many values", ifelse(
    cols$role %in% "identifier", "identifier", ifelse(
    concept %in% c("gender", "race", "accuracy", "condition"), "concept", ifelse(
    k %in% 2L, "two values", ifelse(
    # (a battery of items whose order nothing tells: .col_answer_order())
    !is.na(answer_set), paste0("the same answers as ", answer_set, " columns, order unknown"),
    "text")))))))))))))
  cols
}

# The fewest columns of one table with the same set of answers that make a
# battery of items, and the most answers such a set may have.
.answer_set_min_cols <- 3L
.answer_set_max_values <- 10L

# Answers that are no point of a scale: a neutral answer ("Prefer not to
# answer", "Don't know", "n/a"), a blank, and a missing value written out
# ("NA", "NaN", "-99" is not one: it may be a code).
.answer_neutral <- function(v) {
  v <- tolower(trimws(v))
  grepl(.ordered_neutral_re, v, perl = TRUE) | v %in% c("(blank)", "na", "nan", "null", ".")
}

# The values of a value_counts JSON in a new order: `order` is the values in
# the order wanted; values not in it follow, as they were (by frequency).
.reorder_value_counts <- function(vc, order) {
  freq <- tryCatch(jsonlite::fromJSON(vc, simplifyVector = FALSE), error = function(e) NULL)
  if (!length(freq)) return(vc)
  keys <- names(freq)
  o <- c(intersect(order, keys), setdiff(keys, order))
  tryCatch(as.character(jsonlite::toJSON(freq[o], auto_unbox = TRUE)), error = function(e) vc)
}

# The number each answer carries ("1 = Never", "2. Sometimes", "3) Often",
# "Always (4)"), or NULL when not every answer apart from the neutral ones
# has exactly one such number, or two have the same.
.answer_numbers <- function(keys) {
  v <- trimws(keys)
  neutral <- .answer_neutral(v)
  lead <- regmatches(v, regexec("^\\(?(-?\\d+)\\s*[).:=\\p{Pd}]?\\s+\\D", v, perl = TRUE))
  trail <- regmatches(v, regexec("^\\D.*[(\\[]\\s*(-?\\d+)\\s*[)\\]]$", v, perl = TRUE))
  # (a plain number: a rating stored as text, as when "NA" is written out)
  plain <- grepl("^-?\\d+([.,]\\d+)?$", v)
  num <- vapply(seq_along(v), function(i) {
    m <- if (plain[i]) sub(",", ".", v[i]) else if (length(lead[[i]]) == 2) lead[[i]][2] else
      if (length(trail[[i]]) == 2) trail[[i]][2] else NA
    suppressWarnings(as.numeric(m))
  }, numeric(1))
  got <- num[!neutral]
  if (sum(!neutral) < 3 || anyNA(got) || anyDuplicated(got)) return(NULL)
  num[neutral] <- Inf
  num
}

#' The order of the answers of text columns, from the evidence of the table
#'
#' Text columns of at most 20 answers are counted per answer (`value_counts`).
#' `.col_ordered_rank()` puts the counts of answer words it knows in the
#' order of their scale; this step finds the order from the data themselves,
#' in any language:
#'
#' 1. the codes of a number column of the same table that pairs one to one
#'    with the column (`.table_relations()`: `labels_from`, `paired_labels`);
#' 2. numbers in the answers ("1 = Never", "2. Sometimes", "Often (3)");
#' 3. a battery of items: at least 3 columns of one table with the same set
#'    of 3 to 10 answers. An order found for one of them holds for all.
#'
#' A column of a battery with an order from 1 or 2 is ordinal (the answers
#' are the points of a rating scale, numbered or coded); `ordered_text`
#' names the evidence. A column of a battery without an order is noted in
#' `answer_set` (the number of columns with the same answers), and stays
#' nominal. The order of numbers or codes alone, outside a battery, puts the
#' counts in that order without making the column ordinal (numbered
#' categories need not be ordered).
#'
#' @param cols data_check's table of columns, with `value_counts`,
#'   `ordered_text`, `labels_from`, `paired_labels`, `source_file` and `sheet`
#' @returns `cols` with `value_counts` reordered, `ordered_text` completed,
#'   and `answer_set` and `answer_order` (the evidence of the order) added
#' @noRd
.col_answer_order <- function(cols) {
  if (!is.data.frame(cols) || !nrow(cols)) return(cols)
  col <- function(name, default) if (name %in% names(cols)) cols[[name]] else rep(default, nrow(cols))
  vc <- col("value_counts", NA_character_)
  ordered <- col("ordered_text", NA_character_)
  text <- col("representation", NA_character_) %in% "text"
  table <- paste(col("source_file", ""), col("sheet", ""), sep = "|")
  answer_set <- rep(NA_integer_, nrow(cols))
  how <- rep(NA_character_, nrow(cols))
  keys <- lapply(seq_len(nrow(cols)), function(i) {
    if (!text[i] || is.na(vc[i])) return(character(0))
    names(tryCatch(jsonlite::fromJSON(vc[i], simplifyVector = FALSE), error = function(e) list()))
  })
  # (the answers that are points of a scale: not a blank, "NA" or "Don't know")
  k <- vapply(keys, function(x) sum(!.answer_neutral(x)), integer(1))
  order_of <- vector("list", nrow(cols))

  # 1. the codes of a number column that pairs with this column
  labels_from <- col("labels_from", NA_character_)
  paired <- col("paired_labels", NA_character_)
  name <- col("column_name", NA_character_)
  for (a in which(!is.na(labels_from) & !is.na(paired))) {
    b <- which(table == table[a] & name == labels_from[a] & text)[1]
    if (is.na(b) || k[b] < 3) next
    lab <- tryCatch(jsonlite::fromJSON(paired[a], simplifyVector = FALSE), error = function(e) NULL)
    codes <- suppressWarnings(as.numeric(names(lab)))
    if (!length(lab) || anyNA(codes)) next
    order_of[[b]] <- unlist(lab, use.names = FALSE)[order(codes)]
    how[b] <- paste("the codes of column", name[a])
  }
  # 2. numbers in the answers (not ranges of numbers, which have their order)
  for (i in which(k >= 3 & is.na(how) & !ordered %in% "ranges of numbers")) {
    num <- .answer_numbers(keys[[i]])
    if (is.null(num)) next
    order_of[[i]] <- keys[[i]][order(num)]
    how[i] <- "numbers in the answers"
  }
  # the answer words .col_ordered_rank() placed are already in order
  words <- !is.na(ordered) & is.na(how) & k >= 3
  for (i in which(words)) {
    order_of[[i]] <- keys[[i]]
    how[i] <- ordered[i]
  }

  # 3. batteries: columns of one table with the same set of answers
  # (not in a table described only in outline: these are a sample of its columns)
  outlined <- !is.na(col("table_columns", NA_integer_))
  set_key <- vapply(seq_len(nrow(cols)), function(i) {
    if (outlined[i] || k[i] < 3 || k[i] > .answer_set_max_values) return(NA_character_)
    v <- tolower(trimws(keys[[i]]))
    v <- v[!.answer_neutral(v)]
    paste(c(table[i], sort(v)), collapse = "\r")
  }, character(1))
  for (s in unique(stats::na.omit(set_key))) {
    members <- which(set_key %in% s)
    if (length(members) < .answer_set_min_cols) next
    answer_set[members] <- length(members)
    known <- members[!is.na(how[members])]
    # (the same answers, perhaps in other capitals: the order by the lower case)
    if (length(known)) {
      ref <- tolower(trimws(order_of[[known[1]]]))
      for (m in setdiff(members, known)) {
        order_of[[m]] <- keys[[m]][order(match(tolower(trimws(keys[[m]])), ref))]
        how[m] <- how[known[1]]
      }
    } else {
      # no order known: one order for all the columns of the battery, by how
      # often each answer occurs in all of them, so they can be compared
      total <- list()
      for (m in members) {
        f <- jsonlite::fromJSON(vc[m], simplifyVector = FALSE)
        for (a in names(f)) {
          key <- tolower(trimws(a))
          total[[key]] <- (total[[key]] %||% 0) + f[[a]]
        }
      }
      ref <- names(total)[order(-unlist(total))]
      for (m in members)
        vc[m] <- .reorder_value_counts(vc[m], keys[[m]][order(match(tolower(trimws(keys[[m]])), ref))])
    }
    # a numbered or coded battery is a rating scale
    h <- how[members]
    rated <- members[!is.na(h) & (h == "numbers in the answers" | startsWith(h, "the codes of column"))]
    ordered[rated] <- paste0(how[rated], ", the same answers as ", length(members), " columns")
  }

  for (i in which(!is.na(how))) vc[i] <- .reorder_value_counts(vc[i], order_of[[i]])
  cols$value_counts <- vc
  cols$ordered_text <- ordered
  cols$answer_set <- answer_set
  cols$answer_order <- how
  cols
}

# The fewest values a number column and a text column must share for a
# one-to-one pairing to count: two columns of two values each pair by
# coincidence (4 of 12 pairs read in 80 studies).
.pair_min_values <- 3L
# How far a column may differ from the mean or sum of a block of items (a
# score rounded to two decimals), in what share of the rows, to be its score.
.score_tolerance <- 0.006
.score_min_share <- 0.95
# The most pairs of items whose stored score is looked for in one table.
.score_max_pairs <- 300L
# The share of distinct values from which an identifier counts as different
# in every row (a few rows entered twice do not make several rows per unit).
.unit_distinct_share <- 0.95

#' What the columns of one table say about each other
#'
#' Three relations between the columns of a table, each of which needs the
#' whole table and only the table:
#'
#' * a column of a few whole numbers that pairs one to one with a text column
#'   (`CondNR` 1 to 6 with `Condition`) holds the codes of categories: the
#'   text column is `labels_from`, and `paired_labels` gives each code's text
#'   (JSON). At least 3 values, and 30 rows with both.
#' * a number column that recodes another one to one (a reversed item, a
#'   shift, a centred column) is a copy: `copy_of` names the column it copies
#'   and `copy_how` says how (.recoded_copies()).
#' * a column that equals the mean or the sum of a block of items
#'   (.detect_scale_blocks()) in at least 95% of the rows, as stored or after
#'   the items that correlate negatively with the others were reversed, is
#'   that scale's score: `score_of` says of which items, and which were
#'   reversed.
#' * the unit of the table: the column, recognised as an identifier by its
#'   name, of which each value stands for one unit (a participant). When an
#'   identifier differs in every row, the table has "one row per unit". Else,
#'   when one repeats, the table has "several rows per unit". When more than
#'   one repeats, all that are needed to tell the rows apart are units
#'   ("participant + item"), and the table has "one row per combination of
#'   units" when they tell 95% of the rows apart. A text column of codes (no
#'   value has a space) that differs in every row comes before a repeating
#'   identifier. Without an identifier by name, such a text column
#'   that differs in every row is the unit; numbers that all differ decide
#'   nothing (a row number, or a measure). A table of fewer than 30 rows is
#'   "few rows", and one of which half or more of the columns have no name
#'   ("...4", "col_4", "V4") has "no column names": it has no relations.
#' * a table of which data_check describes only some columns, as it has more
#'   than `metacheck.data_max_cols` (`all_names`), is "outline only", unless it
#'   has "no column names", and has no relations either; `table_columns` gives
#'   the number of its columns in both cases.
#'
#' @param df the table
#' @param cls the list of data_col_facets() results, one per column
#' @param stats data_col_stats() of the columns, one row per column
#' @param blocks the item blocks of the table, as .detect_scale_blocks() gives them
#' @param all_names the names of all columns of the table, when `df` holds only some
#' @returns a data frame with one row per column: `labels_from`,
#'   `paired_labels`, `score_of`, `copy_of`, `copy_how`, and, the same in
#'   every row, `table_kind`,
#'   `unit_column`, `rows_per_unit`, `unit_evidence` and `table_columns` (NA
#'   for a table described in full)
#' @noRd
.table_relations <- function(df, cls, stats, blocks = list(), all_names = NULL) {
  p <- ncol(df)
  na <- rep(NA_character_, p)
  out <- data.frame(labels_from = na, paired_labels = na, score_of = na,
                    copy_of = na, copy_how = na,
                    table_kind = rep("unknown", p), unit_column = na,
                    rows_per_unit = rep(NA_real_, p), unit_evidence = na,
                    table_columns = rep(if (is.null(all_names)) NA_integer_ else length(all_names), p),
                    stringsAsFactors = FALSE)
  if (!p) return(out)
  # A table of which half or more of the columns have no name of their own
  # (a file without a header row, a formatted table of results with a title
  # in its first cell, a header of two rows): nothing is said of its columns,
  # as "col_3" names no variable. Such tables were found in 13 of 109 studies.
  if (mean(grepl(.unnamed_col_re, trimws(all_names %||% names(df)), perl = TRUE)) >= .unnamed_table_share) {
    out$table_kind <- "no column names"
    return(out)
  }
  if (!is.null(all_names)) {
    out$table_kind <- "outline only"
    return(out)
  }
  n_row <- nrow(df)
  if (n_row < .shape_min_values) {
    out$table_kind <- "few rows"
    return(out)
  }
  getc <- function(f) vapply(cls, function(c) as.character(c[[f]] %||% NA)[1], character(1))
  role <- getc("role")
  rep_ <- getc("representation")
  free <- vapply(cls, function(c) isTRUE(c$free_text), logical(1))
  # whose values are not to be copied (see .pii_column())
  personal <- vapply(cls, function(c) isTRUE(c$personal), logical(1))
  n <- stats$n
  k <- stats$n_unique
  # Numbers with value labels (SPSS and Stata files read by haven) are the
  # numbers they store: without this, no relation was looked for in those
  # files at all.
  df[] <- lapply(df, function(x) if (inherits(x, "haven_labelled")) as.vector(unclass(x)) else x)
  plain <- vapply(df, .plain_number, logical(1))
  whole <- stats$whole %in% TRUE
  nm <- names(df)

  # 1. a number column that pairs one to one with a text column
  # (also a column that its name makes an identifier, "cond_nr" or "CondNR":
  # with a label for each value it holds codes, and is not the table's unit)
  num_c <- which(plain & whole & !personal & k >= .pair_min_values & k <= .value_counts_max)
  txt_c <- which(!plain & rep_ %in% "text" & !free & !personal & k >= .pair_min_values &
                   k <= .value_counts_max)
  for (a in num_c) for (b in txt_c[k[txt_c] == k[a]]) {
    ok <- !is.na(df[[a]]) & !is.na(df[[b]])
    if (sum(ok) < .shape_min_values) next
    x <- df[[a]][ok]
    y <- as.character(df[[b]][ok])
    first <- !duplicated(x)
    ux <- x[first]
    uy <- y[first]
    if (length(ux) != k[a] || anyDuplicated(uy) || !all(uy[match(x, ux)] == y)) next
    o <- order(ux)
    out$labels_from[a] <- nm[b]
    out$paired_labels[a] <- tryCatch(as.character(jsonlite::toJSON(
      stats::setNames(as.list(substr(uy[o], 1, .value_counts_nchar)), ux[o]),
      auto_unbox = TRUE)), error = function(e) NA_character_)
    break
  }

  # 1b. a column that is a recoded copy of another column (a reversed item
  # 6 - x, a shift x - 1, a centred column, the answers as text beside their
  # codes, or any other one-to-one recoding): see .recoded_copies()
  cp <- .recoded_copies(df, (plain | rep_ %in% "text") & !role %in% "identifier" & !personal, k, n_row)
  out$copy_of <- cp$copy_of
  out$copy_how <- cp$copy_how

  # 2. a column that is the mean or the sum of a block of items, as stored or
  # after the items that correlate negatively with the others were reversed
  # (lowest + highest - x), as authors do before they average. The first 50
  # complete rows are compared first, so a table of many columns and rows is
  # gone through whole only for the few columns that can be a score.
  cand <- which(plain & !is.na(k) & k >= 3)
  close_to <- function(x, t) {
    ok <- !is.na(x)
    sum(ok) >= 10 && mean(abs(x[ok] - t[ok]) <= .score_tolerance) >= .score_min_share
  }
  # Pairs of items are tested too: two columns whose names differ in one
  # number (.scale_number_groups()), of few values, outside the blocks. A
  # scale of 2 items has no block (blocks need 3 items), and its stored
  # score is what shows that the authors scored the two as one. At most
  # .score_max_pairs pairs, as each is compared with every candidate column.
  in_block <- unlist(blocks, use.names = FALSE)
  pair_ok <- plain & !is.na(k) & k >= 2 & k <= .value_counts_max &
    !role %in% "identifier" & !seq_along(nm) %in% in_block
  pairs <- Filter(function(g) length(g$cols) == 2,
                  .scale_number_groups(nm[pair_ok], min_cols = 2L))
  pairs <- utils::head(lapply(pairs, function(g) match(g$cols, nm)), .score_max_pairs)
  for (b in c(blocks, pairs)) {
    if (!length(cand) || !all(plain[b])) next
    items <- as.matrix(df[b])
    rows <- which(stats::complete.cases(items))
    if (length(rows) < 20) next
    head <- rows[seq_len(min(50, length(rows)))]
    span <- paste0(nm[b[1]], if (length(b) == 2) " and " else " to ", nm[b[length(b)]])
    versions <- list(list(items = items[rows, , drop = FALSE], note = ""))
    rev <- .reversed_items(items[rows, , drop = FALSE])
    if (any(rev)) {
      flipped <- items[rows, , drop = FALSE]
      lim <- range(flipped)
      flipped[, rev] <- sum(lim) - flipped[, rev]
      versions[[2]] <- list(items = flipped, note = sprintf(
        ", %d reversed (%s)", sum(rev), paste(nm[b][rev], collapse = ", ")))
    }
    for (v in versions) for (how in c("mean", "sum")) {
      target <- if (how == "mean") rowMeans(v$items) else rowSums(v$items)
      for (j in setdiff(cand, b)) {
        if (!is.na(out$score_of[j]) || !close_to(df[[j]][head], target[seq_along(head)])) next
        x <- df[[j]][rows]
        if (sum(!is.na(x)) < 20 || !close_to(x, target) ||
            !isTRUE(stats::sd(x, na.rm = TRUE) > 0)) next
        out$score_of[j] <- sprintf("%s of %d items%s: %s", how, length(b), v$note, span)
      }
    }
  }

  # 3. the unit of the table
  # An identifier by its name that differs in every row is the unit, also
  # when another such column repeats (a code of few values, "pol_id",
  # "CounterbalancingNr": of 20 tables read in 36 studies, the 4 with the
  # wrong unit all had one that differs in every row).
  named <- role %in% "identifier" & !is.na(k) & k >= 2 & !is.na(n) & n > 0 &
    is.na(out$labels_from)
  # (a column of two values is no unit, whatever its name: "yes_no")
  repeats <- which(named & k >= 3 & k < .unit_distinct_share * n)
  # Without a name to go by, only a text column that differs in every row
  # is taken as the unit. Numbers that all differ are a row number or a
  # measure (a reaction time in milliseconds was taken as the unit in 2 of
  # 18 tables read when whole numbers counted too).
  differs <- which(stats$all_different %in% TRUE & !free & !plain & rep_ %in% "text")
  # Such a column identifies the rows also when an identifier repeats, if its
  # values are codes and not content: no value has a space, it is not a
  # timestamp, and at least half of the rows have a value. In 3 of 26 tables
  # read, a row was a participant ("label") within a group whose identifier
  # repeats, or a reference ("Covidence #") with a number most rows lack.
  # (Without a repeating identifier a name with spaces is a unit too: the
  # name of a picture, the wording of an item.)
  codes <- differs[!role[differs] %in% "timestamp" & n[differs] >= n_row / 2]
  codes <- codes[vapply(codes, function(i)
    !any(grepl("[[:space:]]", as.character(df[[i]]))), logical(1))]
  if (length(repeats) && !length(codes) &&
      !any(named & k >= .unit_distinct_share * n & n >= n_row / 2)) {
    # One repeating identifier is the unit. With more than one, none is
    # chosen over the others: in a table in which every participant answers
    # every item, a row is told apart by the two together, and both are units.
    # (Choosing the identifier within which the most columns keep one value
    # named the item instead of the participant in 5 of 22 tables read.) The
    # identifiers are added one at a time, the one with the most values first
    # and then the one that tells the most further rows apart, until they tell
    # 95% of the rows apart or the next adds less than 5%; three at most.
    code <- function(i) {
      v <- match(df[[i]], unique(df[[i]]))
      v[is.na(v)] <- 0L
      v
    }
    join <- function(g, v) {
      key <- g * (max(v) + 1) + v
      match(key, unique(key))
    }
    ord <- repeats[order(-k[repeats])]
    u <- ord[1]
    g <- code(u)
    n_g <- length(unique(g))
    while (length(u) < 3L && n_g < .unit_distinct_share * n_row) {
      rest <- setdiff(ord, u)
      if (!length(rest)) break
      told <- vapply(rest, function(i) length(unique(join(g, code(i)))), numeric(1))
      if (max(told) < 1.05 * n_g) break
      best <- rest[which.max(told)]
      g <- join(g, code(best))
      n_g <- max(told)
      u <- c(u, best)
    }
    u <- sort(u)
    out$unit_column <- paste(nm[u], collapse = " + ")
    if (length(u) == 1L) {
      out$table_kind <- "several rows per unit"
      out$rows_per_unit <- round(n[u] / k[u], 1)
      out$unit_evidence <- "identifier by its name"
    } else {
      out$table_kind <- if (n_g >= .unit_distinct_share * n_row)
        "one row per combination of units" else "several rows per unit"
      out$rows_per_unit <- round(n_row / n_g, 1)
      out$unit_evidence <- sprintf(
        "identifiers by their names; together they tell %d%% of the rows apart",
        as.integer(floor(100 * n_g / n_row)))
    }
    return(out)
  }
  # (an identifier by its name with a value in at least half of the rows
  # first, then the text column, then an identifier most rows lack)
  by_name <- which(named & k >= .unit_distinct_share * n)
  by_name <- by_name[order(n[by_name] < n_row / 2)]
  u <- c(by_name[n[by_name] >= n_row / 2], if (length(repeats)) codes else differs, by_name)[1]
  if (!is.na(u)) {
    out$table_kind <- "one row per unit"
    out$unit_column <- nm[u]
    out$rows_per_unit <- 1
    out$unit_evidence <- if (u %in% by_name) "identifier by its name" else "every value differs"
  }
  out
}

#' Columns that are recoded copies of another column
#'
#' Two columns recode each other when they split the rows into the same
#' groups: each value of one always occurs with the same value of the other
#' (a missing value counts as a value). A reversed item (6 - x), a shift
#' (x - 1), a centred column, 1/2 -> 0/1 and the answers as text beside their
#' codes ("1" with "Never") all do. Only columns with at least
#' `.pair_min_values` values, and at most half as many values as rows that
#' hold a value (at least `.shape_min_values` such rows), are compared: two
#' columns whose values nearly all differ (identifiers, times) split the rows
#' the same way by coincidence, also when both are empty in the same rows (a
#' Qualtrics page timer of a condition, empty for the other conditions, has
#' few values among all rows but a different value in every row that has
#' one). The columns are grouped by a
#' number computed from their split, so the time grows with the number of
#' columns, not with its square; columns with the same number are then
#' compared exactly.
#'
#' Of such columns a text column is the copy of a number column (it gives the
#' codes' labels); else the copy is the one whose name is the other's name
#' with a tag added ("BSCR2" of "BSC2", "rev.tight.4" of "tight.4",
#' "age_c" of "age"); without such a tag, the later column.
#'
#' @param df the table
#' @param ok which columns may be compared (numbers and text, not identifiers)
#' @param k the number of distinct values of each column
#' @param n_row the number of rows
#' @returns a data frame with one row per column: `copy_of` (the name of the
#'   column it copies) and `copy_how` ("reversed: 6 - x", "shifted: x - 1",
#'   "linear: 2 + 0.5 x", or "recoded: 1 = 0, 2 = 1, ..."), NA for the others
#' @noRd
.recoded_copies <- function(df, ok, k, n_row) {
  p <- ncol(df)
  out <- data.frame(copy_of = rep(NA_character_, p), copy_how = rep(NA_character_, p),
                    stringsAsFactors = FALSE)
  n_present <- vapply(df, function(x) sum(!is.na(x)), integer(1))
  cc <- which(ok & !is.na(k) & k >= .pair_min_values & n_present >= .shape_min_values &
                k <= n_present / 2)
  if (length(cc) < 2 || n_row < .shape_min_values) return(out)
  w <- sqrt(seq_len(n_row))
  split_of <- lapply(cc, function(j) { x <- df[[j]]; match(x, unique(x)) })
  key <- vapply(split_of, function(g) sprintf("%.12g", sum(g * w)), character(1))
  nm <- names(df)
  norm <- gsub("[^a-z0-9]", "", tolower(nm))
  # y is x's name with one tag of letters (and perhaps digits) added
  tagged <- function(y, x) {
    d <- nchar(y) - nchar(x)
    if (d < 1 || d > 10) return(FALSE)
    for (i in seq_len(nchar(x) + 1)) {
      cut <- substr(y, i, i + d - 1)
      if (grepl("[a-z]", cut) && paste0(substr(y, 1, i - 1), substr(y, i + d, nchar(y))) == x)
        return(TRUE)
    }
    FALSE
  }
  for (grp in split(seq_along(cc), key)) {
    if (length(grp) < 2) next
    # exact check: the same split, not only the same number
    same <- grp[vapply(grp, function(g) identical(split_of[[g]], split_of[[grp[1]]]), logical(1))]
    if (length(same) < 2) next
    cols <- cc[same]
    num <- vapply(cols, function(j) is.numeric(df[[j]]), logical(1))
    is_copy <- vapply(cols, function(a) any(vapply(setdiff(cols, a), function(b)
      tagged(norm[a], norm[b]), logical(1))), logical(1))
    if (any(num)) is_copy <- is_copy | !num
    orig <- if (any(!is_copy)) cols[!is_copy][1] else cols[1]
    for (j in setdiff(cols, orig)) {
      out$copy_of[j] <- nm[orig]
      out$copy_how[j] <- .copy_how(df[[orig]], df[[j]])
    }
  }
  out
}

# How column y recodes column x (see .recoded_copies())
.copy_how <- function(x, y) {
  both <- !is.na(x) & !is.na(y)
  x <- x[both]
  y <- y[both]
  fmt <- function(v) if (is.numeric(v))
    vapply(signif(v, 6), format, character(1), trim = TRUE) else
    substr(as.character(v), 1, .value_counts_nchar)
  if (!is.numeric(x) || !is.numeric(y)) {
    ux <- sort(unique(x))
    uy <- y[match(ux, x)]
    shown <- utils::head(seq_along(ux), .value_counts_max)
    return(paste0(if (is.numeric(x)) "labels: " else "recoded: ",
                  paste(fmt(ux[shown]), "=", fmt(uy[shown]), collapse = ", "),
                  if (length(ux) > length(shown)) ", ..." else ""))
  }
  s <- unique(round(x + y, 8))
  if (length(s) == 1) return(sprintf("reversed: %s - x", fmt(s)))
  d <- unique(round(y - x, 8))
  if (length(d) == 1) {
    if (d == 0) return("identical")
    return(sprintf("shifted: x %s %s", if (d < 0) "-" else "+", fmt(abs(d))))
  }
  ux <- sort(unique(x))
  uy <- y[match(ux, x)]
  b <- (uy[length(uy)] - uy[1]) / (ux[length(ux)] - ux[1])
  a <- uy[1] - b * ux[1]
  if (isTRUE(all(abs(a + b * ux - uy) < 1e-8)))
    return(sprintf("linear: %s %s %s x", fmt(a), if (b < 0) "-" else "+", fmt(abs(b))))
  shown <- utils::head(seq_along(ux), .value_counts_max)
  paste0("recoded: ", paste(fmt(ux[shown]), "=", fmt(uy[shown]), collapse = ", "),
         if (length(ux) > length(shown)) ", ..." else "")
}

# Which items of a block correlate negatively with the others: the sign of
# each item's loading on the first principal component of their correlations,
# turned so that most items load positively. A block without two items of
# varying values, or of which no item is reversed, gives all FALSE.
.reversed_items <- function(items) {
  none <- rep(FALSE, ncol(items))
  sds <- apply(items, 2, stats::sd)
  if (ncol(items) < 3 || any(!is.finite(sds)) || any(sds == 0)) return(none)
  if (ncol(items) > max(nrow(items), 500L)) {
    # The same vector without all the eigenvectors, whose time grows with the
    # cube of the number of columns (#908). Its sign can differ from eigen()'s,
    # which decides when half of the items are reversed: here the first item
    # then counts as not reversed, and shorter blocks keep eigen()'s result.
    z <- scale(items)
    if (any(!is.finite(z))) return(none)
    v <- svd(z, nu = 0L, nv = 1L)$v[, 1]
    if (v[1] < 0) v <- -v
  } else {
    r <- suppressWarnings(stats::cor(items))
    if (anyNA(r)) return(none)
    v <- eigen(r, symmetric = TRUE)$vectors[, 1]
  }
  if (sum(v > 0) < sum(v < 0)) v <- -v
  v < 0
}

# data_check describes a table with more columns than this only in outline
# (#908: two tables of 49,000 columns each took more than two hours).
# options(metacheck.data_max_cols = ) changes the number; Inf means no limit.
.data_max_cols <- function() {
  n <- getOption("metacheck.data_max_cols", 5000)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1) return(5000)
  floor(n)
}

# At most n elements of x, always the same ones: the first, the last, and one
# from each of n equal parts of x, at irregular distances. Evenly spaced columns
# can all be the same column of a block that the table repeats (one block of 6
# columns per trial).
.spread_over <- function(x, n) {
  if (length(x) <= n) return(x)
  if (n < 1) return(x[0])
  part <- floor(0:n * length(x) / n)
  at <- part[-(n + 1)] + 1 + floor((seq_len(n)^2 * 0.6180339887) %% 1 * diff(part))
  at[n] <- length(x)
  at[1] <- 1
  x[at]
}

# The columns of a wide table that are described: those found by their name
# (coordinates, Qualtrics, personal information, demographics) or by their
# values (personal information), and up to 100 others, spread over the table.
# Returns their places (`keep`), which of them are others (`other`), and the
# number of columns found (`found_n`), which can be more than are described.
.wide_table_keep_cols <- function(df, max_cols, sample_n = 100) {
  all_names <- names(df)
  u <- unique(all_names)
  named <- function(f) vapply(u, f, logical(1))
  at <- function(kind) which(all_names %in% u[kind])

  personal <- named(function(nm) {
    found <- data_check_pii_name(nm)
    found$problem && !all(.pii_token_shape(found$values) %in% "geo")
  })
  demographic <- named(function(nm) !is.na(data_check_demographic(nm)))
  qualtrics <- data_check_is_qualtrics(df) & !is.na(.qualtrics_tag_cols(u))

  # a latitude counts only next to a longitude: "lat_001" can be a latency
  geo <- named(function(nm) data_check_pii_geo(nm)$problem)
  siblings <- intersect(unlist(lapply(u[geo], .pii_split_name)), .pii_name_tokens)
  geo[geo] <- vapply(u[geo], function(nm) data_check_pii_geo(nm, sibling_names = siblings)$problem, logical(1))

  # a name can say nothing of what the values are ("contact", "Q77_TEXT")
  by_value <- mapply(function(nm, x) {
    xt <- .text_precount(x)
    data_check_pii_values(xt)$problem || data_check_pii_freetext(xt)$problem ||
      data_check_spss_filter(nm, x)$problem
  }, all_names, df, USE.NAMES = FALSE)

  # When more columns are found than max_cols: Qualtrics' own columns come
  # first, as they are recognised only together. The others share the places by
  # their names without the numbers, the rarest first (and first those found by
  # their values), so that thousands of "phone_1", "phone_2" leave room for one
  # "lastname", and of the coordinates the rarer kind is kept: a latitude counts
  # only with a longitude.
  found <- at(qualtrics)
  keep <- .spread_over(found, max_cols)
  rest <- setdiff(which(by_value | all_names %in% u[geo | personal | demographic]), found)
  sets <- split(rest, paste(!by_value, gsub("[0-9]+", "", all_names))[rest])
  sets <- sets[order(lengths(sets))]
  for (i in seq_along(sets))
    keep <- c(keep, .spread_over(sets[[i]], ceiling((max_cols - length(keep)) / (length(sets) - i + 1))))

  other <- .spread_over(setdiff(seq_along(all_names), c(found, rest)), min(sample_n, max_cols - length(keep)))
  keep <- sort(c(keep, other))
  list(keep = keep, other = keep %in% other, found_n = length(found) + length(rest))
}

# Some columns of a table, with their names as they are (also when two columns
# have the same name) and with the number of values whose encoding was repaired
.wide_table_slice <- function(df, idx) {
  out <- df[, idx, drop = FALSE]
  names(out) <- names(df)[idx]
  repaired <- attr(df, "utf8_repaired", exact = TRUE)
  if (any(names(repaired) %in% names(out)))
    attr(out, "utf8_repaired") <- repaired[names(repaired) %in% names(out)]
  out
}

# "80% numeric, 20% text"
.wide_table_types <- function(representation, is_numeric) {
  type <- ifelse(is.na(representation), ifelse(is_numeric, "numeric", "text"),
                 as.character(representation))
  n <- sort(table(type), decreasing = TRUE)
  share <- as.integer(round(100 * n / sum(n)))
  paste(sprintf("%d%% %s", share, names(n)), collapse = ", ")
}

# Thresholds for the "is this a usable rectangular dataset?" test below. Named
# so they can be tuned as the check is run on more repositories. Derived from a
# set of human-coded qualitative worksheets (prose columns ~45-50%, missingness
# ~90%+) versus their study's real dataset (~3% prose, ~2% missing).
.tabular_prose_high  <- 0.70   # overwhelmingly free-text -> not a dataset on its own
.tabular_prose_mid   <- 0.40   # the coding-sheet middle ground: both must hold
.tabular_miss_mid    <- 0.40   # (missingness only corroborates prose; never alone)

#' Is a read-in data frame a usable rectangular dataset?
#'
#' `readxl`/`read.delim` will happily read a human-formatted coding worksheet
#' (interleaved "Code N: description" free-text columns + sparse 0/1 indicators,
#' summary/legend rows at the bottom) into a data frame -- but the result is not a
#' rectangular *dataset*: most "columns" are prose annotations and most cells are
#' structurally empty. Extracting columns from such a file yields junk (the
#' "Code"-prefixed columns) and sending them to the LLM wastes calls on non-data.
#'
#' This detects that case from facets `data_check` has already computed, using
#' two signals combined with tiered rules (not a single AND-gate, so an extreme
#' value on one axis can exclude a file on its own):
#'
#' * **prose fraction** -- share of columns that are free text: `representation`
#'   is `"text"`, the `concept` is not a recognised text kind (id/date/timestamp),
#'   and the column is high-cardinality (distinct/non-missing > 0.5), i.e. a
#'   genuine free-text field, not a small set of category labels.
#' * **missingness fraction** -- share of columns that are >50% missing.
#'
#' Exclude when the file is almost entirely empty, or overwhelmingly free text,
#' or moderately both. A file with an ordinary structure (a few open-response
#' columns, or a legitimately sparse but numeric design) trips none of these.
#'
#' @param facets a list of per-column facet lists, as produced by
#'   [data_col_facets()] (one per column, in column order).
#' @param df the read-in data frame the facets describe.
#'
#' @returns a list with `usable` (logical) and, when `FALSE`, a human-readable
#'   `reason` naming the signals that fired.
#' @export
#' @keywords internal
#' @examples
#' df <- read.csv(file.path(demofile("repo"), "data", "stroop_data.csv"))
#' facets <- Map(data_col_facets, names(df), df)
#' .tabular_usable(facets, df)
.tabular_usable <- function(facets, df) {
  p <- length(facets)
  if (p == 0 || is.null(df) || nrow(df) == 0)
    return(list(usable = FALSE, reason = "the file has no data rows or columns"))

  is_prose <- vapply(seq_len(p), function(j) {
    f <- facets[[j]]
    if (!identical(f$representation, "text")) return(FALSE)
    if (isTRUE(f$concept %in% c("id", "date", "timestamp"))) return(FALSE)
    x <- df[[j]]
    nonNA <- x[!is.na(x)]
    length(nonNA) > 0 && (length(unique(nonNA)) / length(nonNA)) > 0.5
  }, logical(1))

  miss_hi <- vapply(seq_len(p), function(j) mean(is.na(df[[j]])) > 0.5, logical(1))

  prose_frac <- mean(is_prose)
  miss_frac  <- mean(miss_hi)
  pct <- function(x) sprintf("%.0f%%", 100 * x)

  # Tiered rules. NOTE: high missingness ALONE does NOT exclude. Legitimate
  # branched / planned-missing surveys (e.g. a Qualtrics export where each
  # respondent sees only their condition's questions) are 90%+ missing but are
  # real NUMERIC data -- excluding them drops the actual dataset (and its scales).
  # We exclude only when the file is overwhelmingly FREE TEXT, or moderately free
  # text AND mostly empty (the human coding-worksheet signature). Missingness is
  # corroborating, never sufficient.
  if (prose_frac >= .tabular_prose_high)
    return(list(usable = FALSE, reason = sprintf(
      "%s of columns are free text, not variables", pct(prose_frac))))
  if (prose_frac >= .tabular_prose_mid && miss_frac >= .tabular_miss_mid)
    return(list(usable = FALSE, reason = sprintf(
      "%s of columns are free text and %s are mostly empty -- this looks like a coding worksheet, not a rectangular dataset",
      pct(prose_frac), pct(miss_frac))))

  list(usable = TRUE, reason = NA_character_)
}

