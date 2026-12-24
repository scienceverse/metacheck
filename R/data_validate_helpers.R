# Helpers of the data-validation part of the data_check module (careless
# responding, Qualtrics exports, the issue cells of the report, the combined
# distribution figure, and the formatting checks of spreadsheets).
#
# They stood at the end of inst/modules/data_check.R, outside data_check().
# A module file is read anew on each run, so no test could call them; they
# are here, unchanged, so that they can have tests (DC-18). Only the
# data_check module calls them.

# the pronoun of dplyr and ggplot2, so the package check does not report it
# as an unknown variable
utils::globalVariables(".data")

# Careless screening needs MORE items than scale-block detection does. A block
# of 3-4 items is a valid scale (.scale_min_items = 3) but useless for
# straightlining: on 3 items with 8 levels, answering identically has
# probability ~0.05 under independent responding, so it happens to roughly 1 in
# 20 ordinary respondents. Measured on the cached corpus, one 3-item block
# produced 85 of 92 flags on its own; requiring 5 items removes all 85 and
# leaves the flags on the 25- and 50-item batteries untouched. At 5 items the
# same chance probability is ~0.008, and it falls away steeply after that.
.dv_careless_min_items <- 5L
.dv_careless_min_rows  <- 30L

# Scale-block detection is shared with codebook_check: see .detect_scale_blocks,
# .scale_name_prefix and .scale_block_range in R/data_check_helpers.R.

# Run careless indices on one scale block and return the respondents that look
# careless. `block` is a numeric data frame of items; `ids` is the identifier
# column aligned to its rows (or row numbers). A row whose id is missing is
# named by its row number ("row 61"): grouping by id left such a respondent
# out, and rows that share a missing id are different people (#758).
#
# ONLY straightlining flags a respondent: a run of identical consecutive
# answers covering at least 80% of the block's items. The IRV (SD of a
# respondent's answers) is computed and returned for context, but does not
# flag. Two earlier designs were measured against the cached corpus and
# rejected:
#
#   * A Tukey fence on the block's own IRV distribution. Being a within-sample
#     percentile, it removes ~2-3% of ANY block whether or not anyone responded
#     carelessly, and the careless mass shifts the fence that is meant to catch
#     it.
#   * An absolute cut at a fixed fraction of the response range. Measured
#     median IRV barely tracks scale width (0.73 on a 1-4 scale, 0.88/0.92/0.74
#     on 1-7), so a range-scaled cut over-flags wide scales badly: 0.5% of a
#     1-4 block but 12-30% of the 1-7 blocks, catching respondents at SD 0.56
#     who plainly varied their answers.
#
# What remains — IRV exactly 0 — flags the same respondents as a full identical
# run, so it is not independent evidence and adds only a second name for one
# finding. The careless literature gives no universal cutoff (Curran 2016;
# Ward & Meade 2023 both decline to give one) and recommends judging thresholds
# per dataset, which an automated report cannot do; an absolute run-length rule
# is the one threshold here that does not depend on the sample it is applied to.
#
# The 80% (rather than 100%) run requirement is deliberate: on the corpus it
# added two respondents with runs of 21/25 and 22/25 — flat apart from one or
# two stray answers — whom a perfect-run rule would clear. At 25 items and 7
# levels a run that long has probability ~2e-15 under independent responding.
.dv_careless_block <- function(block, ids, scale, prefix) {
  block <- as.data.frame(lapply(block, function(x)
    suppressWarnings(as.numeric(as.character(x)))))
  ids <- as.character(ids)
  no_id <- is.na(ids) | !nzchar(trimws(ids))
  ids[no_id] <- paste("row", which(no_id))
  # A file that repeats a person's answers on several rows (a log with one row
  # per trial, and the questionnaire on each) holds one response: each copy
  # was flagged, so one person was "flagged in 20 blocks" (#648, 5b3xh_v3:
  # 5,085 rows for 255 ids). Rows that repeat an id and its answers are left
  # out.
  again <- duplicated(data.frame(.id = as.character(ids), block))
  if (any(again)) {
    block <- block[!again, , drop = FALSE]
    ids <- ids[!again]
  }
  n_items <- ncol(block)
  ls <- .longstring(block)

  # Straightlining: same answer for >= 80% of items (and at least 5 in a row).
  # Callers gate on .dv_careless_min_items, so n_items >= 5 here and the floor
  # is never clamped below the block's own width.
  straight_cut <- max(5L, ceiling(0.8 * n_items))
  flagged <- which(!is.na(ls) & ls >= straight_cut)
  if (length(flagged) == 0) return(NULL)
  # (the IRV only of the respondents flagged: it is given for context)
  iv <- careless::irv(block[flagged, , drop = FALSE], na.rm = TRUE)
  data.frame(
    scale        = paste0(prefix, " (", scale, ", ", n_items, " items)"),
    respondent   = as.character(ids[flagged]),
    longstring   = ls[flagged],
    irv          = round(iv, 2),
    reason       = "straightlining",
    n_items      = n_items,
    straight_cut = straight_cut,
    scale_range  = scale
  )
}

# The longest run of identical consecutive answers of each row of `block` (a
# numeric data frame), as careless::longstring() gives it: a missing answer
# ends a run and is a run of one. careless::longstring() runs rle() on each
# row in turn, which took 20 seconds for 345,000 respondents; here the rows
# are compared column by column, all at once.
.longstring <- function(block) {
  m <- as.matrix(block)
  if (!nrow(m)) return(integer(0))
  run <- best <- rep(1L, nrow(m))
  for (j in seq_len(ncol(m))[-1]) {
    same <- m[, j] == m[, j - 1]
    run <- ifelse(!is.na(same) & same, run + 1L, 1L)
    best <- pmax(best, run)
  }
  best
}

# Scope caveat for the careless section. Two limits have to be stated together,
# because either alone reads as a stronger all-clear than the check supports:
#   * only files with a detectable multi-item scale block are screened at all;
#   * within those files, only the scale-block columns are screened, so single
#     items, open text, demographics and one-off questions are never examined.
# An absence of flags is therefore never evidence that a dataset is clean.
.dv_careless_coverage_text <- function(n_scored, n_skipped) {
  scope <- if (n_skipped > 0)
    sprintf("Only %d of %d data file%s could be screened: the rest had no detectable multi-item scale block, too few respondents, or no identifier column. ",
            n_scored, n_scored + n_skipped, plural(n_scored + n_skipped)) else ""
  paste0(
    "**What this does not cover.** ", scope,
    "Even in a screened file, these checks only look at multi-item rating scales \u2014 the only place where a repeated or flat answer pattern is interpretable. Single questions, open text, demographics and any item outside a detected scale block are never examined. A respondent can therefore answer most of a survey carelessly and still not be flagged here, and finding nothing is not evidence that a dataset is free of careless responding.")
}

# One-line statement of the rule a flagged respondent crossed, in the units a
# reader can check against the raw data. `row` is a single row of the
# per-(respondent x block) table. Straightlining is reported when present
# because it is the more concrete finding; otherwise the IRV rule is stated.
.dv_careless_threshold_text <- function(row) {
  if (nrow(row) == 0) return(NA_character_)
  sprintf("same answer %d times in a row, out of %d items (flagged at %d)",
          row$longstring, row$n_items, row$straight_cut)
}

# Item count of a "prefix (min-max, N items)" scale label, or NA.
.dv_scale_n_items <- function(scale_label) {
  m <- regmatches(scale_label, regexpr("([0-9]+) items", scale_label))
  suppressWarnings(as.integer(sub(" items$", "", m)))
}

# A block is "short" (straightlining is weak evidence there) when it has few
# items — a run of identical answers is common and often coherent on a short
# unidirectional scale.
.dv_short_scale_max <- 7L

# Collapse the per-(respondent x block) careless table to one row per
# respondent PER FILE. A respondent id is only unique within its own file:
# respondent 58 of Study 2 and respondent 58 of Study 4 are different people,
# and grouping by id alone reported them as one (#480, OSF sgv3m). Columns:
# respondent id, source_file, how many
# blocks flagged them and on which scales, the distinct reasons, worst
# longstring / most extreme IRV, and `short_scale_only` — TRUE when every flag
# is short-scale straightlining (likely-benign consistent answering, not clear
# carelessness). Returns a zero-row frame with the same columns when empty.
.dv_careless_by_respondent <- function(block_df) {
  cols0 <- c("respondent", "source_file", "n_blocks_flagged", "scales",
             "reasons", "max_longstring", "irv", "short_scale_only",
             "threshold")
  if (is.null(block_df) || nrow(block_df) == 0)
    return(stats::setNames(
      data.frame(matrix(nrow = 0, ncol = length(cols0))), cols0))

  block_df$.n_items   <- .dv_scale_n_items(block_df$scale)
  block_df$.is_short_straight <-
    grepl("straightlin", block_df$reason) &
    !grepl("IRV", block_df$reason) &
    !is.na(block_df$.n_items) & block_df$.n_items <= .dv_short_scale_max

  parts <- lapply(split(block_df, list(block_df$source_file, block_df$respondent),
                        drop = TRUE), function(g) {
    # Strongest single piece of evidence: the block with the longest run.
    i <- which.max(g$longstring)[1]
    data.frame(
      respondent       = g$respondent[1],
      source_file      = g$source_file[1],
      # scales, not rows: one scale flagged on two rows of a person is one
      # block (#648)
      n_blocks_flagged = length(unique(g$scale)),
      scales           = paste(sort(unique(g$scale)), collapse = "; "),
      reasons          = paste(sort(unique(g$reason)), collapse = "; "),
      max_longstring   = max(g$longstring, na.rm = TRUE),
      irv              = min(g$irv, na.rm = TRUE),
      # TRUE only if EVERY block that flagged this person is short-scale
      # straightlining — i.e. no long-scale or IRV-based flag corroborates it.
      short_scale_only = all(g$.is_short_straight),
      # What that strongest flag actually crossed, in the reader's units.
      threshold        = .dv_careless_threshold_text(g[i, , drop = FALSE]),
      stringsAsFactors = FALSE)
  })
  out <- dplyr::bind_rows(parts)
  # split() leaves out a group whose id is missing; with only such rows there
  # were no columns to order by, and data_check stopped (#758)
  if (nrow(out) == 0)
    return(stats::setNames(
      data.frame(matrix(nrow = 0, ncol = length(cols0))), cols0))
  # Most-flagged first.
  out[order(-out$n_blocks_flagged, -out$max_longstring), , drop = FALSE]
}

# ── Qualtrics metadata helpers ────────────────────────────────────────────────

# Locate a Qualtrics metadata column by its semantic tag (see
# .qualtrics_meta_cols in data_check_helpers.R); returns the column vector or
# NULL. Matching is by tag, so a renamed-but-recognised column is still found.
.dv_q_col <- function(df, tag) {
  tags <- .qualtrics_tag_cols(names(df))
  hit <- which(tags == tag)
  if (length(hit) == 0) NULL else df[[hit[1]]]
}

# Parse a Qualtrics datetime column (ISO "YYYY-MM-DD HH:MM:SS") to POSIXct.
# Returns all-NA (never errors) when the values are not datetimes: as.POSIXct
# with tryFormats *errors* rather than warns when no format matches, so we parse
# per-format and coalesce, guarded by tryCatch.
.dv_q_datetime <- function(x) {
  if (is.null(x)) return(NULL)
  xc <- as.character(x)
  out <- as.POSIXct(rep(NA_real_, length(xc)), tz = "UTC", origin = "1970-01-01")
  for (fmt in c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d")) {
    miss <- is.na(out)
    if (!any(miss)) break
    parsed <- tryCatch(
      as.POSIXct(xc[miss], tz = "UTC", format = fmt),
      error = function(e) as.POSIXct(rep(NA_real_, sum(miss)), tz = "UTC",
                                     origin = "1970-01-01"))
    out[miss] <- parsed
  }
  out
}

# Summarise one Qualtrics export's response metadata. Returns a list of the
# reliably-extractable facts (or NULL if the file carries none of them):
#   n_rows, n_drop (preview/spam/unfinished rows), median_seconds, n_fast
#   (implausibly fast completions), date_min/date_max (collection window),
#   pii_fields (which Qualtrics PII columns are present).
.dv_qualtrics_summary <- function(df) {
  n_rows <- nrow(df)

  # Rows to review/drop: Status marks previews (1) and spam (2/8); Finished == 0
  # / FALSE and Progress < 100 mark incomplete responses. Any one qualifies.
  status <- .dv_q_col(df, "qualtrics_status")
  finished <- .dv_q_col(df, "qualtrics_finished")
  progress <- .dv_q_col(df, "qualtrics_progress")
  drop <- rep(FALSE, n_rows)
  if (!is.null(status)) {
    s <- suppressWarnings(as.numeric(as.character(status)))
    st <- tolower(trimws(as.character(status)))
    # Numeric coding (0 = real IP response) or text labels ("Survey Preview").
    drop <- drop | (!is.na(s) & s %in% c(1, 2, 8)) |
      grepl("preview|spam", st)
  }
  if (!is.null(finished)) {
    f <- tolower(trimws(as.character(finished)))
    drop <- drop | f %in% c("0", "false", "no")
  }
  if (!is.null(progress)) {
    p <- suppressWarnings(as.numeric(as.character(progress)))
    drop <- drop | (!is.na(p) & p < 100)
  }
  n_drop <- sum(drop)

  # Completion time: Duration (in seconds); fall back to EndDate - StartDate.
  dur <- suppressWarnings(as.numeric(as.character(.dv_q_col(df, "qualtrics_duration"))))
  if (all(is.na(dur))) {
    sd <- .dv_q_datetime(.dv_q_col(df, "qualtrics_start"))
    ed <- .dv_q_datetime(.dv_q_col(df, "qualtrics_end"))
    if (!is.null(sd) && !is.null(ed))
      dur <- as.numeric(difftime(ed, sd, units = "secs"))
  }
  dur <- dur[!is.na(dur) & dur >= 0]
  median_seconds <- if (length(dur) > 0) stats::median(dur) else NA_real_
  # Implausibly fast: under half the median AND under 2 minutes (a heuristic
  # speeding flag; only meaningful with enough completed responses).
  n_fast <- if (length(dur) >= 10 && !is.na(median_seconds))
    sum(dur < pmin(0.5 * median_seconds, 120)) else NA_integer_

  # Collection window: prefer RecordedDate, else StartDate.
  dt <- .dv_q_datetime(.dv_q_col(df, "qualtrics_recorded"))
  if (is.null(dt) || all(is.na(dt))) dt <- .dv_q_datetime(.dv_q_col(df, "qualtrics_start"))
  date_min <- date_max <- NA_character_
  if (!is.null(dt) && any(!is.na(dt))) {
    date_min <- format(min(dt, na.rm = TRUE), "%Y-%m-%d")
    date_max <- format(max(dt, na.rm = TRUE), "%Y-%m-%d")
  }

  # Which Qualtrics PII fields are present (drives a before-sharing prompt).
  pii_tags <- c(qualtrics_ip = "IP address", qualtrics_email = "email",
                qualtrics_lat = "location", qualtrics_lon = "location",
                qualtrics_externalref = "external reference (e.g. panel ID)",
                qualtrics_recipient = "recipient name")
  present <- unique(unname(pii_tags[intersect(
    .qualtrics_tag_cols(names(df)), names(pii_tags))]))

  list(n_rows = n_rows, n_drop = n_drop, median_seconds = median_seconds,
       n_fast = n_fast, date_min = date_min, date_max = date_max,
       pii_fields = present)
}

# Build the "Qualtrics Survey Metadata" report section from the per-file
# summaries produced by .dv_qualtrics_summary().
.dv_qualtrics_report <- function(specs, n_previews) {
  fmt_dur <- function(sec) {
    if (is.na(sec)) return("\u2014")
    if (sec < 90) sprintf("%.0f s", sec)
    else if (sec < 5400) sprintf("%.1f min", sec / 60)
    else sprintf("%.1f h", sec / 3600)
  }
  rows <- lapply(specs, function(s) data.frame(
    File = s$source_file,
    Responses = s$n_rows,
    `Preview/unfinished` = s$n_drop,
    `Median time` = fmt_dur(s$median_seconds),
    `Very fast` = if (is.na(s$n_fast)) "\u2014" else as.character(s$n_fast),
    `Collected` = if (is.na(s$date_min)) "\u2014" else
      if (identical(s$date_min, s$date_max)) s$date_min else
        paste(s$date_min, "to", s$date_max),
    `PII fields` = if (length(s$pii_fields) == 0) "none" else
      paste(s$pii_fields, collapse = ", "),
    check.names = FALSE))
  tbl <- dplyr::bind_rows(rows)

  n_files <- length(specs)
  total_drop <- sum(vapply(specs, function(s) s$n_drop, integer(1)))
  intro <- sprintf(
    "%d of the %d data table%s %s a Qualtrics survey export. The table below summarises the response metadata Qualtrics records for every survey (not the substantive question columns): how many rows look like previews or unfinished responses that usually need dropping before analysis, the typical completion time (with a count of implausibly fast responses), the data-collection window, and which Qualtrics fields carry personal information to review before sharing.",
    n_files, n_previews, plural(n_previews),
    if (n_files == 1) "is" else "are")
  note <- if (total_drop > 0)
    sprintf(" Across these files, %d row%s %s flagged as a preview, spam, or unfinished response \u2014 check whether they should be excluded.",
            total_drop, plural(total_drop),
            if (total_drop == 1) "is" else "are") else ""

  c("#### Qualtrics Survey Metadata",
    paste0(intro, note),
    scroll_table(tbl, maxrows = 20))
}

# ── Issues Identified table (single-column display) ───────────────────────────

# Icon shown before each issue's short label in the "Issues Identified" table.
# "Personal info (values)" and "Personal info (column name)" are two
# independent detectors (data_check_pii_values() scans cell contents,
# data_check_pii_name() scans only the column name — a column can trip either
# without the other) but share one icon/label here: the distinction between
# "the data itself looks sensitive" and "the name suggests it might be" is not
# one a reader of this table needs, both mean the same thing — review before
# sharing. The two checks themselves are untouched; only this DISPLAY mapping
# merges them.
.dv_issue_icon <- c(
  "Values outside the scale"       = "\U0001F4C8",  # 📈 out-of-range
  "Miscoded missing"                = "\U00002753",  # ❓
  "Constant"                        = "\U0001F7F0",  # 🟰
  "Empty column"                    = "\U00002B1C",  # ⬜
  "SPSS filter variable"            = "\U0001F9EE",  # 🧮
  "Case issues"                     = "\U0001F524",  # 🔤
  "Whitespace"                      = "\U00002194\U0000FE0F",  # ↔️
  "Numeric as text"                 = "#\U0000FE0F\U000020E3",  # #️⃣
  "Problematic column name"         = "\U0001F3F7\U0000FE0F",  # 🏷️
  "Colliding column names"          = "\U0001F465",  # 👥
  "Mixed encoding"                  = "\U0001F523",  # 🔣
  "Needs an R package"              = "\U0001F4E6",  # 📦
  "Personal info (values)"          = "\U0001F512",  # 🔒
  "Personal info (column name)"     = "\U0001F512",  # 🔒
  "Geographic coordinates"          = "\U0001F30D",  # 🌍
  "Free-text (may hold PII)"        = "\U0001F512",  # 🔒
  "Not a rectangular dataset"       = "\U0001F4D0",  # 📐
  "Header not on first row"         = "\U0001F4CB",  # 📋
  "Un-inspectable (.xls)"           = "\U000026A0\U0000FE0F",  # ⚠️
  "Unreadable"                      = "\U000026A0\U0000FE0F",  # ⚠️
  "Colour coding"                   = "\U0001F3A8",  # 🎨
  "Merged cells"                    = "\U0001F517",  # 🔗
  "Empty rows"                      = "\U00002B1C",  # ⬜
  "Empty or unnamed columns"        = "\U00002B1C"   # ⬜
)

# Checks whose displayed label/icon should collapse together (PII, values vs.
# name) — every key in this vector maps to the same shown label.
.dv_issue_merge_label <- c(
  "Personal info (values)"      = "Personally Identifying Information",
  "Personal info (column name)" = "Personally Identifying Information",
  "Free-text (may hold PII)"    = "Personally Identifying Information"
)

# Build the "Issues" cell HTML for one (file, column) group: one line per
# issue (icon + short label), each wrapped in a span whose `title` attribute
# carries the full original `detail` sentence(s) for hover. Several issues on
# the same column stack as several lines in the same cell (via <br>, since
# scroll_table() replaces "\n" with "<br>" — see report-helpers.R). Checks that
# share a merged display label (the PII trio) collapse to ONE line.
.dv_issue_cell <- function(check, detail) {
  # dplyr::summarise() calls this once per (source_file, column) GROUP, with
  # `check`/`detail` as the group's vectors — build one cell string per group.
  #
  # Checks that share a merged display label (currently just the PII trio —
  # see .dv_issue_merge_label) are grouped FIRST, by that label, before
  # building any HTML: two PII detectors firing on the same column must become
  # ONE line with both details in its tooltip, not two lines that only look
  # identical by accident (their `detail` text differs even though the label
  # is shared, so de-duplicating the finished HTML strings would not catch
  # this — grouping by label upfront is what makes the merge actually happen).
  display_label <- ifelse(!is.na(.dv_issue_merge_label[check]),
                          unname(.dv_issue_merge_label[check]), check)
  groups <- split(seq_along(check), display_label)

  lines <- vapply(groups, function(idx) {
    lbl <- display_label[idx[[1]]]
    # One icon per group: the first check's icon (all PII checks share one
    # anyway; a future merge group with genuinely different icons would still
    # need a single glyph here, so "first wins" is the deliberate rule).
    icon <- .dv_issue_icon[check[idx[[1]]]]
    icon <- if (is.na(icon)) "\U00002139\U0000FE0F" else unname(icon)
    # First clause of each detail (up to the first period/semicolon), capped
    # in length, as the scannable summary; the full sentence(s) go in the
    # hover title below instead.
    short <- vapply(idx, function(i)
      sub("[.;].*$", "", detail[[i]]), character(1))
    short <- short[!is.na(short) & nzchar(trimws(short))]
    short <- unique(short)
    short <- ifelse(nchar(short) > 70, paste0(substr(short, 1, 67), "..."), short)
    short_txt <- if (length(short) > 0)
      paste0(" \u2014 ", paste(short, collapse = "; ")) else ""
    # Full sentences from every finding in the group, for the hover tooltip.
    full_detail <- paste(unique(detail[idx]), collapse = " ")
    # detail/label can echo values read from the paper's own data (a category
    # string, a file name, ...), so both are HTML-escaped before going into
    # the report: .stat_html_escape() (R/stat_helpers.R) handles &/</>; the title
    # attribute is single-quoted, so a single quote needs its own escape too.
    detail_esc <- gsub("'", "&#39;", .stat_html_escape(full_detail), fixed = TRUE)
    text_esc   <- .stat_html_escape(paste0(lbl, short_txt))
    sprintf("<span title='%s'>%s %s</span>", detail_esc, icon, text_esc)
  }, character(1))

  paste(lines, collapse = "\n")
}

# ── Module-local helper ───────────────────────────────────────────────────────

# Maximum number of numeric columns drawn in the combined distribution figure.
# Beyond this the facet grid becomes unreadable and slow, so we show the first
# `.dv_max_facets` and note how many were omitted.
.dv_max_facets <- 40L

# Build ONE faceted figure (a small histogram per numeric column; dashed lines
# only for a spec that carries lower/upper fences, which data_check no longer
# sets -- see the DISABLED outlier note) and return it as a self-contained
# base64 <img>. A single ggsave replaces the previous one-render-per-column
# tabset, which rendered hundreds of PNGs on wide files. The image is embedded
# as an inline data URI so a moved report keeps its figure (Quarto's own figure
# output links external `_files/` PNGs that the embed step does not inline).
data_validate_dist_facets <- function(plot_specs, max_facets = .dv_max_facets) {
  n_total <- length(plot_specs)
  if (n_total == 0) return(NULL)
  specs <- utils::head(plot_specs, max_facets)

  # Long data frame: one row per value, tagged by a unique per-column facet key
  # ("file: column"), plus the fences carried alongside for the rule layers.
  facet_label <- function(s) {
    lab <- if (nzchar(s$file)) paste0(s$col, "  (", s$file, ")") else s$col
    substr(lab, 1, 60)
  }
  parts <- lapply(seq_along(specs), function(i) {
    s <- specs[[i]]
    data.frame(facet = facet_label(s), v = as.numeric(s$values))
  })
  fences <- do.call(rbind, lapply(seq_along(specs), function(i) {
    s <- specs[[i]]
    if (is.na(s$lower)) NULL else
      data.frame(facet = facet_label(specs[[i]]),
                 xint = c(s$lower, s$upper))
  }))
  d <- do.call(rbind, parts)
  # Stable facet order matching plot_specs order.
  d$facet <- factor(d$facet, levels = unique(vapply(specs, facet_label, character(1))))

  uri <- tryCatch({
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$v)) +
      ggplot2::geom_histogram(bins = 30, fill = "grey70") +
      ggplot2::facet_wrap(~ facet, scales = "free", ncol = 4) +
      ggplot2::labs(x = NULL, y = NULL) +
      ggplot2::theme_minimal(base_size = 8) +
      ggplot2::theme(axis.text.y = ggplot2::element_blank())
    if (!is.null(fences)) {
      fences$facet <- factor(fences$facet, levels = levels(d$facet))
      p <- p + ggplot2::geom_vline(
        data = fences, ggplot2::aes(xintercept = .data$xint),
        linetype = "dashed", colour = "red", linewidth = 0.3)
    }
    n_facets <- nlevels(d$facet)
    nrow_facets <- ceiling(n_facets / 4)
    tmp <- tempfile(fileext = ".png")
    on.exit(unlink(tmp), add = TRUE)
    ggplot2::ggsave(tmp, p, width = 9,
                    height = max(2, nrow_facets * 1.3), dpi = 96,
                    device = "png", bg = "white", limitsize = FALSE)
    paste0("data:image/png;base64,", base64enc::base64encode(tmp))
  }, error = function(e) NA_character_)

  if (is.na(uri)) return("*Distribution figure could not be rendered.*")
  img <- sprintf("<img src=\"%s\" alt=\"Column distributions\" style=\"max-width:100%%\"/>", uri)
  note <- if (n_total > length(specs))
    sprintf(paste0("\n\n*Showing the first %d of %d numeric columns (all were ",
                   "checked; only the figure is limited). Set `max_facets = %d` ",
                   "to plot them all.*"),
            length(specs), n_total, n_total) else ""
  paste0(img, note)
}

# ── Spreadsheet formatting checks ─────────────────────────────────────────────
#
# Formerly the standalone `spreadsheet_check` module; merged into data_validate
# because both check "additional categories of things that can be wrong" with a
# data file — this half just inspects the raw workbook CONTAINER (colour, merges,
# empty rows/columns, offset headers) rather than the CONTENT data_validate's
# other checks read from data_check's already-parsed `previews`. Those file-level
# facts (e.g. a cell's fill colour) are gone by the time a file becomes a data
# frame, so this reads the raw .xlsx/.ods zip/XML directly via structure_df's
# file_location, same as before.
#
# Findings are returned in data_validate's shared findings shape (source_file,
# column, label, check, detail) — column = NA for these, since the issue is
# file/sheet-level, not about one column — so they merge into the same
# `findings_df` / "Potential Issues" reporting path as every other check here.

.dv_spreadsheet_exts <- c("xlsx", "xls", "ods", "fods")

# Flag every .csv in structure_df whose readable local copy is separated by
# spaces instead of commas (see .csv_is_space_separated()). Such a file reads
# as one column of text, so none of its columns are checked; without this
# finding the module said nothing specific and its light could stay green.
# Returns findings in the shared (source_file, column, label, check, detail)
# shape, 0 rows when there are none.
.dv_space_csv_findings <- function(structure_df) {
  empty_findings <- data.frame(source_file = character(0), column = character(0),
                               label = character(0), check = character(0),
                               detail = character(0))
  if (is.null(structure_df) || nrow(structure_df) == 0 ||
      !all(c("file_name", "file_location") %in% names(structure_df)))
    return(empty_findings)
  loc <- structure_df$file_location
  is_csv <- tolower(tools::file_ext(structure_df$file_name)) == "csv" &
    !is.na(loc) & nzchar(loc %||% "") & file.exists(loc %||% "")
  hit <- which(is_csv)[vapply(loc[is_csv], .csv_is_space_separated, logical(1))]
  if (!length(hit)) return(empty_findings)
  data.frame(
    source_file = (structure_df$source_file %||% structure_df$file_name)[hit], column = NA_character_,
    label = NA_character_, check = "Space-separated .csv",
    detail = paste(
      # No "." before the first full stop: .dv_issue_cell() shows the text up
      # to the first "." as the short description.
      "This file is separated by spaces, not commas, so it reads as a",
      "single column and its columns could not be checked. Separating values",
      "with spaces is not good practice: a value that itself contains a space",
      "cannot be told apart from the separator. Save the file as a",
      "comma-separated .csv (or a tab-separated .tsv)."))
}

# An .rds file made with save() (an R workspace) instead of saveRDS(): one
# file-level finding each, in the shared (source_file, column, label, check,
# detail) shape (Lakens/tue_datamanager_check#5, item 3).
.dv_rds_workspace_findings <- function(files) {
  files <- unique(files)
  data.frame(
    source_file = files, column = rep(NA_character_, length(files)),
    label = rep(NA_character_, length(files)),
    check = rep("R workspace named .rds", length(files)),
    detail = rep(paste(
      # No "." before the first full stop: .dv_issue_cell() shows the text up
      # to the first "." as the short description.
      "This file was saved with save(), not saveRDS(), so it is an R workspace",
      "with the extension .rds and readRDS() cannot open it. metacheck opened",
      "it with load() instead. Rename it to .RData, or save it with saveRDS();",
      "better still, share the data in an open format such as CSV."), length(files)))
}

.dv_rds_workspace_summary_text <- function(findings_df) {
  n <- length(unique(findings_df$source_file))
  sprintf("%d .rds file%s %s saved with save() instead of saveRDS(), so readRDS() cannot open %s; rename %s to .RData: %s.",
          n, plural(n), if (n == 1) "was" else "were", if (n == 1) "it" else "them",
          if (n == 1) "it" else "them", paste(unique(findings_df$source_file), collapse = ", "))
}

# What an R file's object is, for the findings of #826: "an object of class
# phyloseq from the R package phyloseq" (with ", which was not installed
# where the check ran" when it was not), "an R list", ... `k` is the
# description .r_object_info() keeps for the file.
.r_object_what <- function(k) {
  if (isTRUE(k$workspace)) return("an R workspace")
  if (!is.na(k$class))
    return(paste0("an object of class ", k$class,
                  if (!is.na(k$package)) paste0(" from the R package ", k$package,
                    if (k$package %in% k$missing) ", which was not installed where the check ran")))
  if (identical(k$kind, "matrix") && identical(k$where, "")) "a matrix" else "an R list"
}

# The R packages of `pkgs` as text: "the R package phyloseq", "the R packages
# phyloseq and ape".
.r_packages_text <- function(pkgs) {
  paste0(if (length(pkgs) == 1) "the R package " else "the R packages ",
         if (length(pkgs) <= 2) paste(pkgs, collapse = " and ")
         else paste0(paste(pkgs[-length(pkgs)], collapse = ", "), " and ", pkgs[length(pkgs)]))
}

# The packages an R file's object needs that were not installed, other than
# the one .r_object_what() names already: "; it also needs the R package
# ape, which was not installed where the check ran", or "".
.r_object_missing_text <- function(k) {
  other <- setdiff(k$missing, if (!is.na(k$class)) k$package)
  if (!length(other)) return("")
  paste0(if (!is.na(k$class) && k$package %in% k$missing) "; it also needs " else "; it needs ",
         .r_packages_text(other), ", which ", if (length(other) == 1) "was" else "were",
         " not installed where the check ran")
}

# Why an R file gave no table, for data_check's not_read_reason and so for the
# RO-Crate's metacheck:notRead (#843).
.r_object_not_read <- function(k) {
  if (length(k$missing))
    paste0("it holds ", .r_object_what(k), .r_object_missing_text(k),
           ", and no table was found inside it")
  else sprintf("it holds no table, only %s", .r_object_what(k))
}

# One finding per .rds or .RData file whose R object is not a data frame (see
# .r_object_tables(), #826): "Table inside an R object" when a table was read
# from inside it, "File needs an R package" when its object needs an R package
# that is not installed and no table was found in it. A file that holds no
# table and needs no such package (a saved model) gets the sharing
# recommendation for R workspaces instead, and no finding here. `files` is
# data_check's list source_file -> .r_object_info().
.dv_r_object_findings <- function(files) {
  rows <- lapply(names(files), function(sf) {
    k <- files[[sf]]
    miss <- .r_object_missing_text(k)
    if (is.na(k$where)) {
      if (!length(k$missing)) return(NULL)
      # No "." before the first full stop: .dv_issue_cell() shows the text up
      # to the first "." as the short description.
      return(data.frame(source_file = sf, column = NA_character_, label = NA_character_,
                        check = "File needs an R package",
                        detail = paste0(
                          "This file holds an R object that cannot be opened without an R package. ",
                          "It is ", .r_object_what(k), miss, ".",
                          " metacheck found no table inside it, so the file was not checked. ",
                          "Share the data in an open format such as CSV.")))
    }
    if (!isTRUE(k$inside)) return(NULL)
    place <- if (identical(k$where, "")) "the object itself, as a table"
             else paste0("the table at `", k$where, "`")
    data.frame(source_file = sf, column = NA_character_, label = NA_character_,
               check = "Table inside an R object",
               detail = paste0(
                 "This file holds an R object, not a table that can be read without R. ",
                 "It is ", .r_object_what(k), miss, ".",
                 " metacheck read ", place,
                 if (k$n_tables > 1) sprintf(" (one of %d tables found in the file)", k$n_tables),
                 "; nothing else in the file was checked. ",
                 "Share the data in an open format such as CSV."))
  })
  dplyr::bind_rows(data.frame(source_file = character(0), column = character(0),
                              label = character(0), check = character(0),
                              detail = character(0)), rows)
}

.dv_r_object_summary_text <- function(findings_df) {
  files <- function(check) unique(findings_df$source_file[findings_df$check == check])
  inside <- files("Table inside an R object")
  need <- files("File needs an R package")
  paste(c(
    if (length(inside)) sprintf(
      "%d R file%s %s an R object, not a table, so metacheck read a table it found inside %s; share the data as CSV: %s.",
      length(inside), plural(length(inside)), if (length(inside) == 1) "holds" else "hold",
      if (length(inside) == 1) "it" else "them", paste(inside, collapse = ", ")),
    if (length(need)) sprintf(
      "%d R file%s could not be checked, because %s an R object that needs an R package that was not installed, and no table was found inside %s: %s.",
      length(need), plural(length(need)), if (length(need) == 1) "it holds" else "they hold",
      if (length(need) == 1) "it" else "them", paste(need, collapse = ", "))),
    collapse = " ")
}

.dv_space_csv_summary_text <- function(findings_df) {
  n <- length(unique(findings_df$source_file))
  sprintf("%d .csv file%s %s separated by spaces instead of commas, so %s columns could not be checked; save %s as comma-separated .csv (or tab-separated .tsv): %s.",
          n, plural(n), if (n == 1) "is" else "are", if (n == 1) "its" else "their",
          if (n == 1) "it" else "them",
          paste(unique(findings_df$source_file), collapse = ", "))
}

# Run the spreadsheet-formatting checks over every spreadsheet file in
# structure_df (data_check's file-classification table) that has a readable
# local copy. Returns list(findings, n_files): `findings` in the shared
# (source_file, column, label, check, detail) shape (0 rows when none found or
# no spreadsheet files exist), `n_files` the count of spreadsheet files examined
# (0 when none).
.dv_spreadsheet_findings <- function(structure_df) {
  empty_findings <- data.frame(source_file = character(0), column = character(0),
                               label = character(0), check = character(0),
                               detail = character(0))

  xl_rows <- if (!is.null(structure_df) && nrow(structure_df) > 0) {
    structure_df[
      tolower(tools::file_ext(structure_df$file_name)) %in% .dv_spreadsheet_exts &
        !is.na(structure_df$file_location) &
        nzchar(structure_df$file_location) &
        file.exists(structure_df$file_location %||% ""),
      , drop = FALSE
    ]
  } else structure_df[0, , drop = FALSE]

  if (is.null(xl_rows) || nrow(xl_rows) == 0)
    return(list(findings = empty_findings, n_files = 0L))

  n_files <- nrow(xl_rows)
  findings <- list()

  for (i in seq_len(n_files)) {
    fname <- (xl_rows$source_file %||% xl_rows$file_name)[i]
    path  <- xl_rows$file_location[i]
    ext   <- tolower(tools::file_ext(xl_rows$file_name[i]))

    # data_check flagged this file as not a usable rectangular dataset (a coding
    # worksheet: mostly free text and/or almost all empty). It is still inspected
    # for formatting below; here we add the structural note so the author knows
    # the file needs restructuring, not just reformatting.
    if (isFALSE(xl_rows$tabular_usable[i])) {
      reason <- xl_rows$non_tabular_reason[i] %||% NA_character_
      findings[[length(findings) + 1L]] <- data.frame(
        source_file = fname, column = NA_character_, label = NA_character_,
        check = "Not a rectangular dataset",
        detail = sprintf(
          "This file reads as a table but is not a usable dataset%s. Store the data as a plain rectangular table (one header row, one column per variable) with a codebook.",
          if (!is.na(reason)) sprintf(" (%s)", reason) else ""))
    }

    # Offset header: a banner / blank / units row above the real column header, so
    # the file does not read as a clean table. Reported so the AUTHOR removes the
    # junk row(s) at source; metacheck also repairs it in-memory for its own checks.
    #
    # This runs for EVERY format, including .xls: it reads the first rows through
    # readxl/readODS rather than the XML, so it does not need the zipped-XML
    # structure the style-level checks below require.
    oh <- tryCatch(.dv_spreadsheet_offset_header(path, ext),
                   metacheck_out_of_memory = function(e) {
                     .warn_out_of_memory(e)   # see .run_memory_guarded()
                     NULL
                   }, error = function(e) NULL)
    if (!is.null(oh)) {
      findings[[length(findings) + 1L]] <- data.frame(
        source_file = fname, column = NA_character_, label = NA_character_,
        check = "Header not on first row",
        detail = sprintf(
          "The column header is on row %d; above it is %s. Remove the row%s above the header so the first row of the sheet is the column header \u2014 otherwise the file reads with invented column names (\u20261, \u20264) and the data mis-types.",
          oh$header_row, oh$detail, plural(oh$n_above)))
    }

    # Style-level checks (colour, merges, empty rows/columns) need the document
    # XML. .xlsx and .ods/.fods both provide it; binary .xls does not.
    if (ext == "xls") {
      findings[[length(findings) + 1L]] <- data.frame(
        source_file = fname, column = NA_character_, label = NA_character_,
        check = "Un-inspectable (.xls)",
        detail = "Legacy .xls format: colour, merged cells and empty rows/columns cannot be inspected. Convert to .xlsx or .ods for a full check.")
      next
    }

    insp <- tryCatch(
      if (ext %in% c("ods", "fods")) .dv_ods_inspect(path) else .dv_excel_inspect(path),
      error = function(e) NULL)
    if (is.null(insp)) {
      findings[[length(findings) + 1L]] <- data.frame(
        source_file = fname, column = NA_character_, label = NA_character_,
        check = "Unreadable",
        detail = sprintf("The file could not be parsed as a %s workbook.",
                         if (ext %in% c("ods", "fods")) "OpenDocument" else ".xlsx"))
      next
    }

    for (s in insp$sheets) {
      if (s$color_cells > 0) {
        findings[[length(findings) + 1L]] <- data.frame(
          source_file = fname, column = NA_character_, label = s$name,
          check = "Colour coding",
          detail = sprintf("%d cell%s %s a fill colour; if the colour carries information, it is lost on CSV export.",
                           s$color_cells, plural(s$color_cells),
                           plural(s$color_cells, "has", "have")))
      }
      if (length(s$merges) > 0) {
        findings[[length(findings) + 1L]] <- data.frame(
          source_file = fname, column = NA_character_, label = s$name,
          check = "Merged cells",
          detail = sprintf("%d merged range%s (%s) %s the rectangular grid.",
                           length(s$merges), plural(length(s$merges)),
                           paste(utils::head(s$merges, 5), collapse = ", "),
                           plural(length(s$merges), "breaks", "break")))
      }
      if (s$empty_rows > 0) {
        findings[[length(findings) + 1L]] <- data.frame(
          source_file = fname, column = NA_character_, label = s$name,
          check = "Empty rows",
          detail = sprintf("%d fully empty row%s inside the data range.",
                           s$empty_rows, plural(s$empty_rows)))
      }
      if (s$empty_cols > 0) {
        findings[[length(findings) + 1L]] <- data.frame(
          source_file = fname, column = NA_character_, label = s$name,
          check = "Empty or unnamed columns",
          detail = sprintf("%d column%s %s empty or %s a blank header.",
                           s$empty_cols, plural(s$empty_cols),
                           plural(s$empty_cols, "is", "are"),
                           plural(s$empty_cols, "has", "have")))
      }
    }
  }

  findings_df <- if (length(findings) > 0) dplyr::bind_rows(findings) else empty_findings
  list(findings = findings_df, n_files = n_files)
}

# Human-readable rollup of the spreadsheet findings, appended to data_validate's
# summary_text. Mirrors the former spreadsheet_check module's summary wording.
.dv_spreadsheet_summary_text <- function(findings_df, n_files) {
  n_flagged_files <- .dv_spreadsheet_flagged_n(findings_df)
  paste(c(
    if (n_flagged_files > 0) sprintf("%d of %d spreadsheet file%s %s at least one formatting issue (colour coding, merged cells, empty rows/columns, or an offset header).",
          n_flagged_files, n_files, plural(n_files),
          if (n_flagged_files == 1) "has" else "have"),
    .dv_spreadsheet_unseen_text(findings_df)), collapse = " ")
}

# The findings that only say that the colour, merged cells and empty rows and
# columns of a file could not be looked at: that is no formatting issue.
.dv_spreadsheet_unseen <- c("Un-inspectable (.xls)", "Unreadable")

.dv_spreadsheet_flagged_n <- function(findings_df) {
  length(unique(findings_df$source_file[!findings_df$check %in% .dv_spreadsheet_unseen]))
}

# NULL when every file could be looked at
.dv_spreadsheet_unseen_text <- function(findings_df) {
  n <- length(unique(findings_df$source_file[findings_df$check %in% .dv_spreadsheet_unseen]))
  if (n > 0) sprintf("Colour, merged cells and empty rows/columns could not be inspected in %d spreadsheet file%s (an old .xls file, or one that could not be parsed).",
                     n, plural(n))
}

# Report section for spreadsheet-formatting findings, appended after the
# per-column "Potential Issues" table.
.dv_spreadsheet_report <- function(findings_df, n_files) {
  n_flagged_files <- .dv_spreadsheet_flagged_n(findings_df)
  tbl <- findings_df |>
    dplyr::transmute(File = .data$source_file, Sheet = .data$label,
                     Issue = .data$check, Detail = .data$detail)
  c("#### Spreadsheet Formatting",
    sprintf("We examined %d spreadsheet file%s in the repository; %d %s at least one formatting issue.",
            n_files, plural(n_files), n_flagged_files,
            if (n_flagged_files == 1) "has" else "have"),
    .dv_spreadsheet_unseen_text(findings_df),
    scroll_table(tbl, maxrows = 20),
    "Spreadsheet formatting such as colour, merged cells, and blank rows/columns is not preserved when data are read programmatically or exported to CSV. Store data as a plain rectangular table (one header row, one column per variable, no colour-encoded meaning) so it is machine-readable.")
}

# Detect an OFFSET HEADER: a banner / blank / units / repeated-label row sitting
# ABOVE the real column header, so the file does not read as a clean rectangular
# table (the reader takes the junk row as the header and invents …N names, or
# spreads one label — CDA merged across 110 columns — into CDA…1 … CDA…110).
#
# Reuses the same detector as the read-time repair (data_promote_header_row /
# .detect_header_row) so the flag and the repair cannot disagree about where the
# header is. Returns NULL when the header is already row 1, else a one-line human
# description of what sits above it, for the researcher to remove at source.
.dv_spreadsheet_offset_header <- function(path, ext = tolower(tools::file_ext(path))) {
  # the first rows of the first sheet, as data_check read them
  # (.read_sheet_head()), or else read here
  raw <- .file_scan_get(path, 1L)
  if (is.null(raw)) raw <- if (ext %in% c("ods", "fods")) {
    # readODS is in Suggests: without it an .ods simply skips this check (the
    # xml2-based style checks still run), rather than erroring.
    if (!requireNamespace("readODS", quietly = TRUE)) return(NULL)
    # No `range=`: a fixed range like "A1:Z6" silently TRUNCATES the sheet to 26
    # columns, which would hide the header on a wide export (a 30-column sheet
    # reads back as 26). Read the sheet and cap the rows in R instead.
    tryCatch({
      d <- as.data.frame(suppressWarnings(.read_ods_safe(
        path, col_names = FALSE, .name_repair = "minimal")))
      utils::head(d, .header_scan_rows)
    }, error = function(e) NULL)
  } else if (.xls_readable(path)) {   # see .xls_readable() and .xlsx_safe_path()
    tryCatch(as.data.frame(suppressWarnings(.read_excel_safe(
      path, col_names = FALSE, n_max = .header_scan_rows, col_types = "text",
      .name_repair = "minimal"))),
      error = function(e) if (inherits(e, "metacheck_out_of_memory")) stop(e))
  } else NULL
  if (is.null(raw) || nrow(raw) < 2 || ncol(raw) < 2) return(NULL)
  rows <- lapply(seq_len(nrow(raw)), function(i) as.character(raw[i, , drop = TRUE]))
  det  <- .detect_header_row(rows)
  if (det$header_row <= 1L || length(det$stripped) == 0) return(NULL)

  # Describe each stripped row: a repeated banner ("CDA" × 110), a near-empty
  # spacer, or a stale placeholder header. Keep it short and concrete.
  describe <- function(v) {
    vals <- trimws(as.character(v)); nz <- vals[nzchar(vals) & !is.na(vals)]
    if (length(nz) == 0) return("an empty row")
    dup <- .row_duplication(v)
    if (dup >= 0.6 && length(unique(nz)) <= 3)
      return(sprintf("\"%s\" repeated across %d column%s",
                     paste(unique(nz), collapse = "\"/\""),
                     length(nz), plural(length(nz))))
    if (mean(.is_placeholder_name(v)) >= 0.5)
      return("a row of placeholder names from an earlier mis-read")
    sprintf("a partial label row (%s%s)",
            paste(utils::head(nz, 3), collapse = ", "),
            if (length(nz) > 3) ", \u2026" else "")
  }
  descr <- vapply(det$stripped, describe, character(1))
  list(header_row = det$header_row, n_above = length(det$stripped),
       detail = paste(descr, collapse = "; then "))
}

# Inspect one .xlsx file by reading it as a zip of XML parts. Returns a list with
# `sheets`, each a list(name, color_cells, merges, empty_rows, empty_cols), or
# NULL on failure. Uses only xml2 (no readxl/openxlsx dependency for the
# style-level checks); the empty-row/column checks read cell values from the
# sheet XML directly. Each sheet is read from the zip in pieces
# (.xlsx_inspect_sheet()), so a large sheet is inspected whole without being
# in memory whole: xml2 builds a tree of about ten times a sheet's XML, and
# four sheets of 300 MB of XML (osf.io/8fr54) took the SURF server's memory.
.dv_excel_inspect <- function(path) {
  if (!file.exists(path)) return(NULL)
  members <- tryCatch(utils::unzip(path, list = TRUE)$Name, error = function(e) NULL)
  if (is.null(members) || !any(startsWith(members, "xl/"))) return(NULL)
  tmp <- tempfile("xlsx_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  # only the workbook, its relations and the styles; not the sheets
  small <- intersect(c("xl/workbook.xml", "xl/_rels/workbook.xml.rels", "xl/styles.xml"), members)
  ok <- tryCatch({ suppressWarnings(utils::unzip(path, files = small, exdir = tmp)); TRUE },  # unzip() warns on a damaged zip
                 error = function(e) FALSE)
  if (!ok) return(NULL)
  xl <- file.path(tmp, "xl")

  # Which cell style indices (s=) reference a non-default fill colour?
  colored_styles <- .dv_excel_colored_styles(file.path(xl, "styles.xml"))

  sheet_files <- members[grepl("^xl/worksheets/sheet[0-9]+\\.xml$", members)]
  # by number: sorted as text, sheet10.xml comes before sheet2.xml, so in a
  # workbook of ten or more sheets a finding was reported under the name of
  # another sheet
  sheet_files <- sheet_files[order(as.integer(gsub("[^0-9]", "", basename(sheet_files))))]
  # the file stem, when the workbook does not give a name
  sheet_names <- tools::file_path_sans_ext(basename(sheet_files))

  # The name of each sheet: workbook.xml gives a name and a relation id for
  # each sheet, workbook.xml.rels the file of each relation id. The order of
  # the sheets in the workbook need not be the order of the file numbers.
  wb <- tryCatch(xml2::read_xml(file.path(xl, "workbook.xml")),
                 error = function(e) NULL)
  rels <- tryCatch(xml2::read_xml(file.path(xl, "_rels", "workbook.xml.rels")),
                   error = function(e) NULL)
  if (!is.null(wb) && !is.null(rels)) {
    sh <- xml2::xml_find_all(wb, ".//*[local-name()='sheet']")
    rel <- xml2::xml_find_all(rels, ".//*[local-name()='Relationship']")
    target <- basename(xml2::xml_attr(rel, "Target"))[
      match(xml2::xml_attr(sh, "id"), xml2::xml_attr(rel, "Id"))]
    nm <- xml2::xml_attr(sh, "name")[match(basename(sheet_files), target)]
    sheet_names[!is.na(nm)] <- nm[!is.na(nm)]
    # in the order of the workbook
    ord <- order(match(basename(sheet_files), target))
    sheet_files <- sheet_files[ord]
    sheet_names <- sheet_names[ord]
  }

  # a large sheet was inspected while it was split into blocks for reading
  # (.xlsx_split_sheets()); the others are inspected here
  sheets <- lapply(seq_along(sheet_files), function(j)
    .file_facts_get(path, sheet_names[[j]]) %||%
    tryCatch(.xlsx_inspect_sheet(path, sheet_files[[j]], sheet_names[[j]], colored_styles),
             error = function(e) list(name = sheet_names[[j]], color_cells = 0L,
                                      merges = character(0), empty_rows = 0L,
                                      empty_cols = 0L)))
  list(sheets = sheets)
}

# Return the 0-based cell-style indices (positions in cellXfs) whose fill is a
# non-default colour. Default fills are patternType none/gray125 or black/white
# fgColor; anything else counts as colour coding.
.dv_excel_colored_styles <- function(styles_path) {
  if (!file.exists(styles_path)) return(integer(0))
  st <- tryCatch(xml2::read_xml(styles_path), error = function(e) NULL)
  if (is.null(st)) return(integer(0))

  fills <- xml2::xml_find_all(st, ".//*[local-name()='fills']/*[local-name()='fill']")
  fill_is_color <- vapply(fills, function(fl) {
    fg <- xml2::xml_find_first(fl, ".//*[local-name()='fgColor']")
    if (inherits(fg, "xml_missing")) return(FALSE)
    rgb <- xml2::xml_attr(fg, "rgb")
    # A themed colour (no rgb) or a plain black/white fill is not "colour coding".
    !is.na(rgb) && nzchar(rgb) &&
      !toupper(rgb) %in% c("FF000000", "FFFFFFFF", "00000000")
  }, logical(1))
  colored_fill_ids <- which(fill_is_color) - 1L    # 0-based fillId

  if (length(colored_fill_ids) == 0) return(integer(0))

  xfs <- xml2::xml_find_all(st, ".//*[local-name()='cellXfs']/*[local-name()='xf']")
  xf_fill <- suppressWarnings(as.integer(xml2::xml_attr(xfs, "fillId")))
  which(xf_fill %in% colored_fill_ids) - 1L         # 0-based style index (s=)
}

# ── OpenDocument (.ods / .fods) ───────────────────────────────────────────────
#
# ODF stores the same facts as OOXML but in a structurally different way, so the
# .dv_excel_* parsers above cannot simply be pointed at it:
#
#   * ALL sheets live in one content.xml (not one sheetN.xml per sheet);
#   * cells carry NO reference attribute (no r="B12") — position is IMPLICIT in
#     document order, so row/column indices must be reconstructed by counting;
#   * blank runs are COMPRESSED: `table:number-columns-repeated="3"` stands for
#     three cells and `table:number-rows-repeated="5"` for five rows. Counting
#     elements naively would report one empty row where there are five;
#   * colour is `fo:background-color` on a named cell style, not a fillId;
#   * merges are `table:number-columns-spanned`/`-rows-spanned` on the anchor
#     cell (followed by <table:covered-table-cell> placeholders), not a
#     ready-made "A1:B1" range string — so the range label is synthesised here
#     to match the xlsx report wording.
#
# Returns the SAME shape as .dv_excel_inspect(): list(sheets = list(list(name,
# color_cells, merges, empty_rows, empty_cols))), so the module body treats the
# two formats identically.
.dv_ods_inspect <- function(path) {
  if (!file.exists(path)) return(NULL)

  # XML too large to read whole (more than .xlsx_max_sheet_bytes()): one
  # block of rows at a time (.ods_inspect_blocks())
  if (isTRUE(.ods_xml_size(path) > .xlsx_max_sheet_bytes()))
    return(tryCatch(.ods_inspect_blocks(.ods_split(path)), error = function(e) NULL))

  # .fods is a single flat XML file; .ods is a zip whose content.xml holds it.
  ext <- tolower(tools::file_ext(path))
  doc <- if (identical(ext, "fods")) {
    tryCatch(xml2::read_xml(path), error = function(e) NULL)
  } else {
    tmp <- tempfile("ods_")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    ok <- tryCatch({ suppressWarnings(utils::unzip(path, exdir = tmp)); TRUE },  # unzip() warns on a non-zip; the missing xl/ or content.xml below says so
                   error = function(e) FALSE)
    if (!ok) return(NULL)
    cx <- file.path(tmp, "content.xml")
    if (!file.exists(cx)) return(NULL)
    tryCatch(xml2::read_xml(cx), error = function(e) NULL)
  }
  if (is.null(doc)) return(NULL)

  colored <- .dv_ods_colored_styles(doc)

  # One <table:table> per sheet, in workbook order.
  tables <- xml2::xml_find_all(doc, ".//*[local-name()='table']")
  # Guard: nested tables (a table inside a cell) would double-count. Keep only
  # tables whose parent is the spreadsheet body.
  keep <- vapply(tables, function(tb) {
    p <- xml2::xml_parent(tb)
    identical(xml2::xml_name(p), "spreadsheet")
  }, logical(1))
  tables <- tables[keep]
  if (length(tables) == 0) return(list(sheets = list()))

  sheets <- lapply(seq_along(tables), function(j) {
    nm <- xml2::xml_attr(tables[[j]], "name")
    if (is.na(nm) || !nzchar(nm)) nm <- paste0("Sheet", j)
    .dv_ods_inspect_sheet(tables[[j]], nm, colored)
  })
  list(sheets = sheets)
}

# Names of cell styles whose background is a real colour. Mirrors
# .dv_excel_colored_styles(): a style counts only if it sets an explicit
# background that is not the default/neutral (transparent, white, black). Both
# the automatic styles (used by cells) and any common styles are scanned.
.dv_ods_colored_styles <- function(doc) {
  sty <- xml2::xml_find_all(
    doc, ".//*[local-name()='style'][@*[local-name()='family']='table-cell']")
  if (length(sty) == 0) return(character(0))
  nm <- xml2::xml_attr(sty, "name")
  bg <- vapply(sty, function(s) {
    p <- xml2::xml_find_first(s, ".//*[local-name()='table-cell-properties']")
    if (inherits(p, "xml_missing")) return(NA_character_)
    xml2::xml_attr(p, "background-color")
  }, character(1))
  is_col <- !is.na(bg) & nzchar(bg) &
    !tolower(bg) %in% c("transparent", "none", "#ffffff", "#fff",
                        "#000000", "#000")
  nm[is_col & !is.na(nm)]
}

# Convert a 1-based column index to spreadsheet letters (1 -> A, 27 -> AA), so
# merged ranges can be reported as "A1:B1" exactly like the xlsx path.
.dv_ods_col_letter <- function(i) {
  out <- character(length(i))
  for (k in seq_along(i)) {
    n <- i[[k]]; s <- ""
    while (n > 0) {
      r <- (n - 1L) %% 26L
      s <- paste0(LETTERS[r + 1L], s)
      n <- (n - 1L) %/% 26L
    }
    out[[k]] <- s
  }
  out
}

# Inspect one <table:table>. Takes all cells of the sheet at once, expands the
# repeat counters, and works out for each cell its (row, col) position,
# reconstructing the coordinates OOXML gives for free. The rules then match
# .xlsx_inspect_sheet() exactly.
.dv_ods_inspect_sheet <- function(tbl, name, colored) {
  .dv_ods_facts_combine(list(.dv_ods_sheet_facts(tbl, colored)), name)
}

# The facts of the rows of one <table:table> from which
# .dv_ods_facts_combine() gives the findings of a sheet: its colour-filled
# cells, merged ranges, the rows with a value (their first row and number of
# rows), the columns of the first of them and of the rows below it, and the
# last column with a value. `offset`: the rows of the sheet above these, when
# the table is one block of a sheet too large to read whole (see
# .ods_inspect_blocks()).
.dv_ods_sheet_facts <- function(tbl, colored, offset = 0) {
  none <- list(color_cells = 0, merges = character(0),
               pop = data.frame(start = numeric(0), n = numeric(0)),
               first_cols = numeric(0), first_rep = 1L, body_cols = numeric(0), max_col = 0)

  rows <- xml2::xml_find_all(tbl, "./*[local-name()='table-row']")
  if (length(rows) == 0) return(none)

  # a whole number of at least 1 from an attribute, else `default`
  int_attr <- function(nodes, a, default = 1L) {
    v <- suppressWarnings(as.integer(xml2::xml_attr(nodes, a)))
    v[is.na(v) | v < 1L] <- default
    v
  }

  # Every cell of the sheet in one query, with the row it is in. A query for
  # each row and each cell took 100 seconds for 4,000 rows of 20 columns.
  cell_xpath <- "./*[local-name()='table-cell' or local-name()='covered-table-cell']"
  n_cells <- lengths(xml2::xml_find_all(rows, cell_xpath, flatten = FALSE))
  cells <- xml2::xml_find_all(rows, cell_xpath)
  if (length(cells) == 0) return(none)
  row_i <- rep(seq_along(rows), n_cells)

  rep_r <- int_attr(rows, "number-rows-repeated")
  row_start <- offset + cumsum(rep_r) - rep_r   # sheet rows above each <table-row>

  rep_c <- int_attr(cells, "number-columns-repeated")
  # Populated = has a value type or any text content (matches the xlsx rule
  # of "<v> or <is> present").
  vt <- xml2::xml_attr(cells, "value-type")
  populated <- (!is.na(vt) & nzchar(vt)) | nzchar(trimws(xml2::xml_text(cells)))
  # A huge repeat count on an EMPTY cell is right-padding to the sheet limit;
  # it does not mean thousands of real columns.
  span_c <- ifelse(populated, rep_c, pmin(rep_c, 1024L))
  # columns left of each cell in its row
  col_start <- as.integer(stats::ave(span_c, row_i, FUN = function(z) cumsum(z) - z))

  # A colour-filled cell counts, also when it is empty.
  sn <- xml2::xml_attr(cells, "style-name")
  is_col <- !is.na(sn) & sn %in% colored
  color_cells <- sum(as.numeric(span_c[is_col]) * rep_r[row_i[is_col]])

  # Merge anchor: spans recorded on the cell that starts the range.
  sc <- suppressWarnings(as.integer(xml2::xml_attr(cells, "number-columns-spanned")))
  sr <- suppressWarnings(as.integer(xml2::xml_attr(cells, "number-rows-spanned")))
  sc[is.na(sc)] <- 1L
  sr[is.na(sr)] <- 1L
  m <- which(sc > 1L | sr > 1L)
  merges <- if (!length(m)) character(0) else sprintf(
    "%s%d:%s%d",
    .dv_ods_col_letter(col_start[m] + 1L), as.integer(row_start[row_i[m]] + 1L),
    .dv_ods_col_letter(col_start[m] + sc[m]), as.integer(row_start[row_i[m]] + sr[m]))

  out <- none
  out$color_cells <- color_cells
  out$merges <- merges
  if (any(populated)) {
    # the <table-row> elements that hold a value; each stands for rep_r rows
    pop_rows <- sort(unique(row_i[populated]))
    first <- pop_rows[1]
    cols_of <- function(k) unique(rep(col_start[k], span_c[k]) + sequence(span_c[k]))
    out$pop <- data.frame(start = row_start[pop_rows], n = rep_r[pop_rows])
    out$first_cols <- cols_of(which(populated & row_i == first))
    out$first_rep <- rep_r[first]
    out$body_cols <- cols_of(which(populated & row_i > first))
    out$max_col <- max(col_start[populated] + span_c[populated])
  }
  out
}

# The findings of a sheet from the facts of its blocks of rows, in order
# (see .dv_ods_sheet_facts()).
.dv_ods_facts_combine <- function(facts, name) {
  color_cells <- as.integer(sum(vapply(facts, function(f) f$color_cells, 0)))
  merges <- unlist(lapply(facts, `[[`, "merges")) %||% character(0)
  empty_rows <- 0L
  empty_cols <- 0L
  with <- Filter(function(f) nrow(f$pop) > 0, facts)
  if (length(with)) {
    pop <- do.call(rbind, lapply(with, `[[`, "pop"))
    # Empty rows: blank rows BETWEEN the first and last populated row.
    n_pop <- sum(pop$n)
    if (n_pop > 1)
      empty_rows <- as.integer((pop$start[nrow(pop)] + pop$n[nrow(pop)]) - pop$start[1] - n_pop)

    # Empty / unnamed columns: header is the first populated row; a column is
    # problematic if it has no header value, or a header but nothing below it.
    f1 <- with[[1]]
    hdr_cols <- f1$first_cols
    # a header <table-row> that is repeated is also the row below itself
    body_cols <- unique(c(f1$body_cols, if (f1$first_rep > 1L) f1$first_cols,
                          unlist(lapply(with[-1], function(f) c(f$first_cols, f$body_cols)))))
    # every column up to the last populated one appears in the sheet
    all_cols <- seq_len(max(vapply(with, function(f) f$max_col, 0)))
    empty_cols <- length(unique(c(setdiff(all_cols, hdr_cols), setdiff(hdr_cols, body_cols))))
  }
  list(name = name, color_cells = color_cells, merges = merges,
       empty_rows = empty_rows, empty_cols = empty_cols)
}
