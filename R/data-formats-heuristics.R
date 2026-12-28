# -- Qualtrics survey-export detection -----------------------------------------
# Qualtrics CSV/TSV exports have a fixed, distinctive shape: a set of reserved
# response-metadata columns (StartDate, Duration (in seconds), Finished, ...)
# that are the same across every survey, and -- for the "use choice text" export
# -- a multi-row header (machine names, then human question text, then an
# `ImportId` JSON row). We detect the file as Qualtrics from those metadata
# names and/or the ImportId row, strip the junk header rows so the data types
# correctly, and tag the metadata columns so data_validate can report the things
# that ARE reliably extractable from any Qualtrics file (completion time,
# preview/unfinished rows, recording window, which PII fields are present).
#
# We deliberately do NOT try to interpret the substantive question/scale columns
# here -- that is the scale-block detector's job (a different unit).

# Reserved Qualtrics metadata column names, mapped to a semantic tag. Names are
# matched case-insensitively after stripping non-alphanumerics, so "Duration (in
# seconds)" and "Duration..in.seconds." (R-mangled) both hit. The tag drives both
# reporting and the multi-row-header fix.
.qualtrics_meta_cols <- c(
  startdate            = "qualtrics_start",
  enddate              = "qualtrics_end",
  status               = "qualtrics_status",
  ipaddress            = "qualtrics_ip",
  progress             = "qualtrics_progress",
  durationinseconds    = "qualtrics_duration",
  finished             = "qualtrics_finished",
  recordeddate         = "qualtrics_recorded",
  responseid           = "qualtrics_responseid",
  recipientlastname    = "qualtrics_recipient",
  recipientfirstname   = "qualtrics_recipient",
  recipientemail       = "qualtrics_email",
  externaldatareference = "qualtrics_externalref",
  externalreference    = "qualtrics_externalref",
  locationlatitude     = "qualtrics_lat",
  locationlongitude    = "qualtrics_lon",
  distributionchannel  = "qualtrics_channel",
  userlanguage         = "qualtrics_language"
)

# Normalise a column name to its Qualtrics lookup key: lowercase, drop anything
# non-alphanumeric. "Duration (in seconds)" -> "durationinseconds".
.qualtrics_key <- function(nm) gsub("[^a-z0-9]", "", tolower(nm))

# Map each column name of a data frame to its Qualtrics metadata tag (or NA).
.qualtrics_tag_cols <- function(col_names) {
  keys <- vapply(col_names, .qualtrics_key, character(1), USE.NAMES = FALSE)
  unname(.qualtrics_meta_cols[keys])
}

# Recover the scale-block stem of a Qualtrics export column from its name alone,
# for a file that has NO .qsf. Qualtrics matrix/multi questions export as
# <stem>_<int> (TIPI_1, BSQ_10); the shared <stem> is the block. Returns the stem
# for a "<letters...>_<digits>" name whose stem starts with >= 2 letters, else NA.
# Reserved Qualtrics metadata columns (StartDate, Duration, ...) are never items.
.qualtrics_col_stem <- function(nm) {
  if (is.na(nm) || !nzchar(nm)) return(NA_character_)
  if (!is.na(.qualtrics_tag_cols(nm))) return(NA_character_)  # metadata column
  m <- regmatches(nm, regexec("^(.*[A-Za-z].*)_([0-9]+)$", nm))[[1]]
  if (length(m) != 3) return(NA_character_)
  stem <- m[2]
  if (sum(grepl("[A-Za-z]", strsplit(stem, "")[[1]])) < 2) return(NA_character_)
  stem
}

# Which columns are Qualtrics display-order (randomisation) metadata? Qualtrics
# writes one `<Question>_DO_<...>` column per question whose choices/loops were
# randomised, recording the presentation order. These are export-only: they have
# no SQ entry in the .qsf and no analytic value, so they should not be matched to
# a codebook or sent to the LLM. Matched as a delimiter-bounded `_DO_` segment so
# a substantive column that merely contains the letters "do" is never caught.
# Caller must gate on data_check_is_qualtrics() -- this is a name test only.
.qualtrics_is_display_order <- function(col_names) {
  grepl("_DO(_|$)", col_names, perl = TRUE)
}

#' Detect whether a data frame is a Qualtrics survey export
#'
#' Fires when the columns include enough of Qualtrics' reserved response-metadata
#' names (StartDate, EndDate, Progress, Duration (in seconds), Finished,
#' RecordedDate, ResponseId, DistributionChannel, ...) that the file is
#' unambiguously a Qualtrics export -- these exact names essentially never
#' co-occur outside Qualtrics. The `ResponseId` column (values like `R_xxxxx`)
#' or a leftover `ImportId` JSON header cell is treated as corroborating.
#'
#' @param df a data.frame (a read tabular file)
#' @param min_meta minimum number of distinct metadata columns required
#'
#' @returns `TRUE` when `df` looks like a Qualtrics export, else `FALSE`.
#' @export
#' @keywords internal
#' @examples
#' df <- data.frame(StartDate = "2024-01-01 10:00", EndDate = "2024-01-01 10:05",
#'                  Status = 0, IPAddress = "0.0.0.0", Progress = 100,
#'                  ResponseId = "R_1", Q1 = 3)
#' data_check_is_qualtrics(df)
#' data_check_is_qualtrics(data.frame(id = 1:3, rt = c(512, 640, 498)))
data_check_is_qualtrics <- function(df, min_meta = 4L) {
  if (is.null(df) || ncol(df) == 0) return(FALSE)
  tags <- .qualtrics_tag_cols(names(df))
  n_meta <- length(unique(stats::na.omit(tags)))
  if (n_meta >= min_meta) return(TRUE)
  # Corroboration for borderline files (a heavily-renamed export): a ResponseId
  # column whose values are Qualtrics response ids (R_ + base62), or an ImportId
  # JSON cell surviving in the first rows.
  if (n_meta >= 2L) {
    rid <- names(df)[.qualtrics_key(names(df)) == "responseid"]
    if (length(rid) > 0) {
      v <- as.character(df[[rid[1]]])
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v) > 0 && mean(grepl("^R_[A-Za-z0-9]{6,}$", v)) >= 0.5)
        return(TRUE)
    }
    # An ImportId cell survives in the first rows. read.delim strips the
    # surrounding quotes, so match the bare token, not a quoted one.
    if (any(vapply(df, function(col)
      any(grepl("ImportId", as.character(utils::head(col, 3)), fixed = TRUE)),
      logical(1)))) return(TRUE)
  }
  FALSE
}

# Is a row a Qualtrics secondary-header row (not real data)? The "use choice
# text" export writes, below the machine-name header: (row 1) the human question
# text, and (row 2) an `{"ImportId":...}` JSON blob. Read as data, these force
# every column to character. We detect such a row so data_read_head can drop it.
#
# A row is a secondary header when it carries the ImportId JSON, OR when it
# repeats the reserved metadata *labels* (e.g. a cell literally reading
# "Duration (in seconds)" or "Start Date") that Qualtrics puts in the question-
# text row for its own metadata columns.
.qualtrics_is_header_row <- function(row_vals) {
  vals <- trimws(as.character(row_vals))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) return(FALSE)
  # `ImportId` marks the JSON row. read.delim strips the JSON's quotes, so match
  # the bare token rather than the quoted `"ImportId"`.
  if (any(grepl("ImportId", vals, fixed = TRUE))) return(TRUE)
  # Question-text row: Qualtrics labels its own metadata columns with prose
  # versions of their names ("Start Date", "Response ID", "Recipient Email").
  #
  # Counted ABSOLUTELY, not as a fraction of the row. A fraction fails on
  # exactly the surveys that matter most: Qualtrics writes a FIXED ~17 metadata
  # columns however long the questionnaire is, so the longer the survey the
  # smaller that fraction gets. Measured on a real 139-column export, 13 cells
  # matched unmistakable Qualtrics labels (Start Date, Response ID, Recipient
  # Email, Distribution Channel, ...) -- a fraction of 0.094, far below the 0.3
  # this used to require. The row was therefore not recognised, the loop in
  # data_strip_qualtrics_header() stopped at row 1, and the `ImportId` row
  # BEHIND it (which this function does detect) was never reached. Both junk
  # rows survived into the data, leaving every rating column a character vector
  # of question text -- which is why a 25-item rating battery classified as
  # `ratio` text rather than an ordinal scale.
  #
  # The absolute floor mirrors data_check_is_qualtrics()'s own `min_meta = 4L`,
  # which already counts metadata columns absolutely for the same reason.
  #
  # A narrow frame cannot reach 4: a 3-column export has at most 3 metadata
  # cells, so an absolute-only rule silently never strips it. When there are
  # fewer than 4 columns, fall back to requiring that nearly all of them are
  # metadata labels -- on such a frame that is just as diagnostic, because a row
  # of genuine data would have to consist entirely of strings matching reserved
  # Qualtrics label names.
  label_keys <- .qualtrics_key(vals)
  n_meta <- sum(label_keys %in% names(.qualtrics_meta_cols))
  if (length(vals) >= 4L) n_meta >= 4L else n_meta == length(vals)
}

#' Strip Qualtrics secondary-header rows and re-type the columns
#'
#' A Qualtrics "use choice text" export has extra header rows (human question
#' text, then an `ImportId` JSON row) directly under the machine-name header.
#' `read.delim` reads the machine names as the header but keeps those two rows as
#' the first data rows, which forces every column to character. This drops any
#' leading rows that look like Qualtrics header rows (see
#' `.qualtrics_is_header_row`) and coerces columns that are now fully numeric
#' back to numeric, so the rest of `data_check` types the file correctly.
#'
#' @param df a data.frame read from a Qualtrics export (machine names as header)
#' @param max_strip maximum number of leading rows to consider stripping
#'
#' @returns the cleaned data.frame (unchanged if no header rows are found).
#' @export
#' @keywords internal
#' @examples
#' # a Qualtrics export: question text and import ids above the answers
#' df <- data.frame(
#'   StartDate = c("Start Date", '{"ImportId":"startDate"}', "2024-01-01", "2024-01-02"),
#'   EndDate = c("End Date", '{"ImportId":"endDate"}', "2024-01-01", "2024-01-02"),
#'   Progress = c("Progress", '{"ImportId":"progress"}', "100", "100"),
#'   ResponseId = c("Response ID", '{"ImportId":"_recordId"}', "R_1", "R_2"),
#'   Q1 = c("How old are you?", '{"ImportId":"QID1"}', "21", "34"))
#' data_strip_qualtrics_header(df)
data_strip_qualtrics_header <- function(df, max_strip = 2L) {
  if (is.null(df) || nrow(df) == 0) return(df)
  drop <- 0L
  for (i in seq_len(min(max_strip, nrow(df)))) {
    if (.qualtrics_is_header_row(df[i, , drop = TRUE])) drop <- i else break
  }
  if (drop == 0L) return(df)
  df <- df[-seq_len(drop), , drop = FALSE]
  rownames(df) <- NULL
  # Columns that are now fully numeric (the junk text row was what made them
  # character) get coerced back, so data_col_type / stats treat them as numeric.
  for (j in seq_along(df)) {
    if (!is.character(df[[j]])) next
    v <- trimws(df[[j]])
    nonempty <- v[!is.na(v) & nzchar(v)]
    if (length(nonempty) == 0) next
    num <- suppressWarnings(as.numeric(nonempty))
    if (all(!is.na(num))) df[[j]] <- suppressWarnings(as.numeric(v))
  }
  df
}

# -- Leading metadata-row / offset-header repair -------------------------------
# The Qualtrics strip above handles junk rows BELOW a correct header. The inverse
# defect is common too: the real header sits one or more rows DOWN because the top
# of the sheet is a banner, a blank row, or a units row. The reader then takes
# that top row as the header -- inventing placeholder names (...4, V3, Unnamed: 2)
# for its blank cells, or promoting a units row to names -- and every downstream
# check (typing, scale detection, data_validate, PII) sees a corrupted table.
#
# The CDA (contralateral delay activity) EEG files are the motivating case: the
# true header (Participant, Reject, Condition, then millisecond time points) is in
# row 2, so the reader produced CDA...4 ... CDA...113 from one stray top-row label
# spread across blank-header columns, and the wide time series was mistaken for an
# 80-item psychometric scale.

# The rows at the top of a file that are read without a header to find the
# header in: up to four rows above it, the header, rows of labels below it,
# and enough rows of data to tell whether the columns hold numbers.
.header_scan_rows <- 10L

# Coerce to numeric without erroring on invalid UTF-8 bytes. data_read_head()
# repairs UTF-8 before calling the promotion, but the helper stays self-defensive
# so it cannot error a whole read when handed unrepaired text.
.as_num_safe <- function(x) {
  suppressWarnings(as.numeric(iconv(x, to = "UTF-8", sub = "")))
}

# Column names a reader invents for BLANK/duplicate headers: readxl/tidyverse
# `...N`, base R `V1`/`X.1`/`X`, this file's own `col_N` fallback, and pandas
# `Unnamed: N`. A high share of these is the signature of a blank or partial top
# row read as the header.
.is_placeholder_name <- function(x) {
  x <- trimws(as.character(x))
  grepl("^.*\\.\\.\\.\\d+$", x) |                     # readxl `...N` (incl. STEM...N,
                                                       # where one real top-row cell
                                                       # was spread across blanks:
                                                       # CDA...4, CDA...5, ...)
    grepl("^(V\\d+|X(\\.\\d+)?|col_\\d+)$", x) |       # base R make.names / fallback
    grepl("^Unnamed:?\\.?\\s*\\d+$", x, ignore.case = TRUE) |  # pandas
    !nzchar(x)                                          # bare blank
}

# The columns at the right end of a table that have neither a name (a name the
# reader invented, see .is_placeholder_name()) nor any value are left out: a
# spreadsheet saved with every column it can hold (16,384 in Excel) gave a CSV of
# 16,383 fields, of which about 140 had a name, and data_check reported 16,296
# empty columns for that one file (#695, point 31). Only from the right end, and
# only while both hold: a column with a name or a value, and every column left
# of it, stays.
.drop_trailing_blank_cols <- function(df) {
  if (!is.data.frame(df) || ncol(df) < 2) return(df)
  blank <- function(x) {
    if (is.character(x) || is.factor(x)) {
      x <- as.character(x)
      all(is.na(x) | !nzchar(trimws(x)))
    } else all(is.na(x))
  }
  nms <- names(df)
  keep_to <- ncol(df)
  while (keep_to > 1 && .is_placeholder_name(nms[keep_to]) && blank(df[[keep_to]]))
    keep_to <- keep_to - 1L
  if (keep_to == ncol(df)) return(df)
  extra <- attributes(df)[setdiff(names(attributes(df)), c("names", "row.names", "class"))]
  out <- df[seq_len(keep_to)]
  for (a in names(extra)) attr(out, a) <- extra[[a]]
  attr(out, "blank_cols_dropped") <- ncol(df) - keep_to
  out
}

# Fraction of columns that are internally type-CONSISTENT over the given rows: a
# column counts when its non-empty cells are ALL numeric or ALL non-numeric. This
# is the core signal for locating a header. A header cell is a type-outlier at the
# top of its column (a text label above a numeric column), so a table read WITHOUT
# a header -- with the real header row still sitting in the body -- has LOW
# consistency; removing exactly the header row makes the columns consistent.
#
# We measure clean-numeric fraction specifically, because the offset defect this
# repairs (banner/units/blank row above the header) leaves the columns below as
# genuine numeric data. An all-text table (a codebook) has 0 numeric columns at
# every drop, so no drop improves it and nothing is promoted -- the correct outcome.
.numeric_col_fraction <- function(df) {
  if (is.null(df) || ncol(df) == 0 || nrow(df) == 0) return(0)
  # as.matrix() strips bit64::integer64 class, turning negative 64-bit ints
  # into NaN doubles and NA into 0 (U262); format integer64 columns as strings
  # first so their exact numeric text is preserved.
  is_i64 <- vapply(df, inherits, logical(1), "integer64")
  if (any(is_i64)) {
    df <- as.data.frame(df, stringsAsFactors = FALSE)
    for (j in which(is_i64)) df[[j]] <- as.character(df[[j]])
  }
  # all cells at once: for each column separately it took 1.2 ms per column,
  # up to five times for a file
  m <- as.matrix(df)
  v <- trimws(m)
  dim(v) <- dim(m)   # (lost when the table holds no text column)
  filled <- nzchar(v) & !is.na(v)
  is_num <- !is.na(.as_num_safe(v))
  mean(colSums(filled) > 0 & colSums(filled & !is_num) == 0)
}

# Fraction of a row's non-empty cells that repeat another cell in the same row.
# A real header is near-unique (~0); a banner row (one label written/merged across
# many columns, e.g. CDA...CDAx110) is near-1. Used only to DESCRIBE what was
# stripped, for the researcher-facing message -- not to decide the header.
.row_duplication <- function(vals) {
  v <- trimws(as.character(vals)); v <- v[nzchar(v) & !is.na(v)]
  if (length(v) == 0) return(0)
  1 - length(unique(v)) / length(v)
}

# Is a single row JUNK sitting above the real header -- a banner / blank / title /
# units row, or a stale reader-mangled header rather than a real column header? A
# header names columns: it is well filled, near-unique, and free of reader
# placeholders. Junk fails one of those in a characteristic way:
#  - near-empty: almost all cells blank (a spacer row, or a title in one cell);
#  - heavily duplicated: one label repeated across many columns (CDA...CDAx110), a
#    banner or a merged cell read unmerged;
#  - mostly placeholders: a stale mangled header baked into a converted file
#    (...1, ...2, CDA...4, CDA...5 -- a prior read's invented names saved as row 1).
# `body_numeric` is the type-consistency of the data below; a row is only junk in
# CONTEXT of a consistent body, so an all-text table (codebook) is never stripped.
.is_junk_above_header <- function(vals, body_numeric,
                                  max_filled = 0.5, min_dup = 0.6,
                                  min_placeholder = 0.5) {
  filled <- mean(nzchar(trimws(as.character(vals))) & !is.na(vals))
  dup    <- .row_duplication(vals)
  ph     <- mean(.is_placeholder_name(vals))
  # Only strip rows above a body that is itself reasonably well-typed -- otherwise
  # we have no evidence the columns below are real data (guards all-text files).
  if (body_numeric < 0.3) return(FALSE)
  filled <= max_filled || dup >= min_dup || ph >= min_placeholder
}

#' Locate the true header row of a table read WITHOUT a header
#'
#' Given the first several physical rows of a file (each a character vector, the
#' file read so that NO row was consumed as a header), find which row is the real
#' column header. Combines two signals, because no single one covers every file:
#'
#'  1. **Type-consistency of the body below.** A text/banner/units row on top of
#'     numeric columns makes them look mixed; dropping it makes them cleanly
#'     numeric (see `.numeric_col_fraction()`). Strong when the data are numeric
#'     (the CDA/behavior sheets), weak when the body is mostly text.
#'  2. **Junk rows above.** A banner (one label repeated across columns) or a
#'     near-empty spacer row is not a header (see `.is_junk_above_header()`). This
#'     carries the cases where the numeric jump is weak -- e.g. the CDA banner row
#'     of `CDA` x 110 sitting above a header that only relabels 3 of 113 columns.
#'
#'  3. **Titles.** A row with one filled cell in a table of three or more
#'     columns, or an empty row, is not a header whatever is below it. So the
#'     header of a table of text (a list of screened papers, a codebook) is
#'     found below its title too, when it holds no number and names as many
#'     columns as any row below it fills.
#'
#' The header is the SMALLEST `h` such that every row above `h` is junk, the body
#' below `h` is type-consistent, and promoting `h` does not make the typing worse.
#' When no leading row is junk, the header is row 1 (already correct).
#'
#' A header of two rows -- group labels over merged cells, and below them names
#' that repeat in each group ("M", "SD", "M", "SD") -- is read as one: the
#' header is the row of names, and the group label is put before each name
#' that occurs more than once ("Easy: M", "Hard: M"). A row of labels between
#' the header and the data (question texts, units) is left out of the data.
#'
#' On 806 tables of 120 preprints not used to write these rules, the header
#' moved in 26 tables of 6 preprints, each time to the row of the names;
#' before, all 26 were read with the title as the first column's name. (On
#' 729 tables of 100 other preprints it moved in 14, of which 2 wrongly: the
#' first line of a block of notes, after which the rule that a header names
#' every column a row below it fills was added.)
#'
#' @param rows a list of character vectors (one per physical row), all the same
#'   length; typically the first `max_scan + 1` rows of a headerless read.
#' @param max_scan how many leading rows to consider stripping as metadata.
#'
#' @returns a list: `header_row` (1-based index of the true header, 1 = already
#'   correct / no offset), `stripped` (character vectors of the metadata rows
#'   above it), and `improved` (body type-consistency gained by the promotion).
#'   When the header is not row 1 also `data_row` (the first row of data, more
#'   than one below the header when rows of labels lie between) and `names`
#'   (the column names put together from more than one row, else `NULL`).
#' @export
#' @keywords internal
#' @examples
#' rows <- list(c("Exported by lab software", ""), c("id", "rt"),
#'              c("1", "512"), c("2", "640"), c("3", "498"))
#' .detect_header_row(rows)$header_row
.detect_header_row <- function(rows, max_scan = 4L) {
  none <- list(header_row = 1L, stripped = list(), improved = 0)
  n <- length(rows)
  if (n < 2) return(none)
  ncols <- length(rows[[1]])
  if (ncols < 2) return(none)

  as_df <- function(rs) {
    m <- do.call(rbind, lapply(rs, function(r) {
      length(r) <- ncols; as.character(r)
    }))
    as.data.frame(m, stringsAsFactors = FALSE)
  }
  # body_numeric(h) = type-consistency of the rows strictly below candidate header
  # h, for h = 1..scan_n. h = 1 means "row 1 is the header".
  scan_n <- min(as.integer(max_scan) + 1L, n - 1L)
  body_numeric <- vapply(seq_len(scan_n), function(h) {
    body <- rows[(h + 1L):n]
    if (length(body) == 0) return(NA_real_)
    .numeric_col_fraction(as_df(body))
  }, numeric(1))

  # the cells of a row as text ("" for an empty cell)
  cells <- function(r) {
    v <- trimws(as.character(rows[[r]]))
    length(v) <- ncols
    v[is.na(v)] <- ""
    v
  }
  n_filled <- vapply(seq_len(n), function(r) sum(nzchar(cells(r))), numeric(1))
  # The real variable NAMES of a row -- non-empty, non-numeric, non-placeholder
  # tokens -- and its cells that are numbers. A token is textual (a real name)
  # only when it does NOT parse as a number. `.as_num_safe("NaN")` returns NaN
  # -- itself NA under is.na() -- so a numeric NaN cell must not be mistaken
  # for text; the NA-like filter drops it.
  na_like <- c("NA", "NAN", "NULL", "N/A", "INF", "-INF", ".")
  text_names <- function(r) {
    v <- cells(r)
    v <- v[nzchar(v) & !toupper(v) %in% na_like & !.is_placeholder_name(v)]
    num <- .as_num_safe(v)
    v[is.na(num) & !is.nan(num)]
  }
  n_numbers <- function(r) {
    v <- cells(r)
    sum(!is.na(.as_num_safe(v[nzchar(v)])))
  }

  # Walk down from the top: strip a leading row only while it is junk. Stop at
  # the first non-junk row -- that is the true header. A row is junk when
  #  - it is a banner, a spacer or a stale header (.is_junk_above_header()),
  #    judged against the most consistent body that begins further down: a row
  #    of labels (question texts, units) can sit between the header and the
  #    data, so the body directly below the next row is not always numbers; or
  #  - it is empty, or a title: one filled cell in a table of three or more
  #    columns. No header names one column of three, so this needs no numbers
  #    below it, and a title above a table of text is found too.
  # A row of names directly below a row of group labels is the second row of a
  # two-row header: its names repeat under each group ("M", "SD", "M", "SD"),
  # which does not make it a banner.
  is_group <- function(r) n_filled[r] >= 2 && n_filled[r] / ncols <= 0.5 &&
    length(text_names(r)) == n_filled[r]
  under_groups <- function(r) {
    above <- rev(seq_len(r - 1L))
    above <- above[n_filled[above] > 0]
    length(above) > 0 && is_group(above[1]) && n_filled[r] / ncols > 0.5 &&
      n_numbers(r) == 0 && length(text_names(r)) >= 2L
  }
  strip <- 0L
  while (strip < scan_n - 1L) {
    r <- strip + 1L
    later <- suppressWarnings(max(body_numeric[(strip + 2L):scan_n], na.rm = TRUE))
    title <- n_filled[r] == 0 || (ncols >= 3L && n_filled[r] <= 1)
    if (!title && (under_groups(r) || !.is_junk_above_header(rows[[r]], later))) break
    strip <- strip + 1L
  }
  if (strip < 1L) return(none)

  # The row we would PROMOTE must itself look like a header: it needs real
  # variable NAMES. A headerless numeric file (every row is data, e.g. 1|1|3|2
  # or a column-index row NA|1|2|3) has no such row, so stripping its first row
  # and using the next (numeric) row as names would FABRICATE a header. Refuse
  # unless the promoted row is textual.
  hdr <- strip + 1L
  if (length(text_names(hdr)) < 2L) {
    # The names of a two-row header repeat under each group label ("M", "SD",
    # "M", "SD"), so the walk took the row of names for a banner and went on
    # to the first row of data. The header is then the last row above the data
    # that is filled over more than half of the table and holds names only.
    full <- which(vapply(seq_len(strip), function(r)
      n_filled[r] / ncols > 0.5 && length(text_names(r)) >= 2L &&
        n_numbers(r) == 0, logical(1)))
    if (!length(full) || max(full) < 2L) return(none)
    hdr <- max(full)
  }
  # Above a table of text nothing but the titles shows where the header is, so
  # the header may not hold a number (a row of data often does), a row must
  # follow it, and it must name as many columns as any row below it fills (a
  # header names every column of the table; the first line of a block of notes
  # does not).
  only_titles <- all(n_filled[seq_len(hdr - 1L)] == 0 |
                       (ncols >= 3L & n_filled[seq_len(hdr - 1L)] <= 1))
  numbers_below <- any(body_numeric[hdr:scan_n] >= 0.3, na.rm = TRUE)
  if (!numbers_below &&
      (!only_titles || n_numbers(hdr) > 0 || hdr >= n || n_filled[hdr + 1L] == 0 ||
         n_filled[hdr] / ncols < 0.5 || n_filled[hdr] < max(n_filled[(hdr + 1L):n])))
    return(none)

  # Only accept if the promotion did not WORSEN typing (it may merely relabel a
  # few columns, as in CDA, so we require >= not >).
  base_numeric <- body_numeric[1]                       # body if row 1 were header
  new_numeric  <- body_numeric[hdr]                     # body below the true header
  if (is.na(new_numeric) || new_numeric < base_numeric) return(none)

  # Rows of labels between the header and the data (question texts, units): a
  # row without a number that holds text in columns of numbers, so that more
  # columns hold only numbers below it than from it on. (A row of data whose
  # numbers are all missing has no text in those columns, and stays.) Such a
  # row is left out of the data, and names a column the header leaves without
  # a name.
  data_row <- hdr + 1L
  while (data_row <= scan_n && data_row < n && n_filled[data_row] > 0 &&
         n_numbers(data_row) == 0 &&
         isTRUE(body_numeric[data_row] > body_numeric[data_row - 1L]))
    data_row <- data_row + 1L
  names_row <- cells(hdr)
  for (r in seq_len(data_row - hdr - 1L) + hdr) {
    fill <- !nzchar(names_row) & nzchar(cells(r))
    names_row[fill] <- cells(r)[fill]
  }
  # A row of group labels directly above the header (the first row of a
  # two-row header): two or more labels, over at most half of the columns. A
  # label stands over the columns up to the next label, as a merged cell does.
  # It is put before a name that occurs more than once in the header, so that
  # the columns of the groups can be told apart.
  above <- rev(seq_len(hdr - 1L))
  above <- above[n_filled[above] > 0]
  composed <- data_row > hdr + 1L
  # A header of more than two rows ("Participant" on the first row, the names
  # of the measures four rows lower): a column the header leaves without a
  # name takes the nearest label above it in its own column. A title (a row
  # with one filled cell) names no column.
  for (r in above[n_filled[above] >= 2]) {
    up <- !nzchar(names_row) & nzchar(cells(r))
    if (any(up)) {
      names_row[up] <- cells(r)[up]
      composed <- TRUE
    }
  }
  if (length(above) && is_group(above[1])) {
    group <- cells(above[1])
    spread <- group
    for (j in seq_along(spread)[-1]) if (!nzchar(spread[j])) spread[j] <- spread[j - 1L]
    twice <- nzchar(names_row) & names_row != group & nzchar(spread) &
      (duplicated(names_row) | duplicated(names_row, fromLast = TRUE))
    names_row[twice] <- paste0(spread[twice], ": ", names_row[twice])
    composed <- composed || any(twice)
  }

  list(header_row = hdr,
       stripped   = rows[seq_len(hdr - 1L)],
       improved   = new_numeric - base_numeric,
       data_row   = data_row,
       names      = if (composed) names_row else NULL)
}

#' Promote a mis-placed header row and drop leading metadata rows
#'
#' When a banner / blank / units / repeated-label row sits ABOVE the real header,
#' the reader takes that top row as the header (inventing `...N` names, or spreading
#' one label -- `CDA` merged across 110 columns -- into `CDA...1 ... CDA...110`). This
#' finds the true header among the first few rows via [.detect_header_row()],
#' promotes it to the column names, drops it and everything above, and re-types the
#' freed columns. It is the inverse of [data_strip_qualtrics_header()] (which
#' strips junk rows BELOW a correct header).
#'
#' The input must be read so that the real header is still a DATA row (i.e. read
#' headerless, or with the reader's own header as row-0 metadata). Pass the rows
#' via `raw_rows` (the file re-read headerless as character) so the detector can
#' see the row the reader swallowed as the header; without it the function falls
#' back to treating `df`'s own first rows as the scan window.
#'
#' @param df the data.frame as normally read (reader-assigned names)
#' @param raw_rows optional list of character vectors: the first rows of the file
#'   read WITHOUT a header, so the reader-swallowed header row is visible. When
#'   supplied it is the authoritative scan window.
#' @param max_scan how many leading rows to consider as metadata above the header
#'
#' @returns a list with `df` (possibly re-headed), `promoted` (1-based count of
#'   metadata rows removed above the header, 0 = unchanged), and `stripped`
#'   (character vectors of those removed rows, for reporting). When a header was
#'   promoted also `below` (the number of rows of labels left out between the
#'   header and the data) and `composed` (whether the names were put together
#'   from more than one row).
#' @export
#' @keywords internal
#' @examples
#' # a title row above the real header, read as the header
#' df <- data.frame(`Stroop study export` = c("id", "1", "2", "3"),
#'                  X = c("rt", "512", "640", "498"), check.names = FALSE)
#' res <- data_promote_header_row(df)
#' res$promoted
#' res$df
data_promote_header_row <- function(df, raw_rows = NULL, max_scan = 4L) {
  if (is.null(df) || nrow(df) < 2 || ncol(df) < 2)
    return(list(df = df, promoted = 0L, stripped = list()))

  # Scan window: the headerless rows if given (so the reader's own header row is
  # included as a candidate), else the reader-headed frame's first rows.
  if (!is.null(raw_rows) && length(raw_rows) >= 2) {
    rows <- lapply(raw_rows, as.character)
    det  <- .detect_header_row(rows, max_scan = max_scan)
    if (det$header_row <= 1L)
      return(list(df = df, promoted = 0L, stripped = list()))
    # header_row is 1-based over raw_rows; rows above it (header_row - 1) are the
    # reader-swallowed header + any metadata. The new names come from that row.
    hdr <- det$header_row
    new_names <- det$names %||% as.character(rows[[hdr]])
  } else {
    # Fallback: the reader already consumed a header, so df's row i corresponds to
    # raw row i+1. Prepend the current names as the row-0 header candidate.
    header_as_row <- as.character(names(df))
    body_rows <- lapply(seq_len(min(max_scan, nrow(df))),
                        function(i) as.character(df[i, , drop = TRUE]))
    rows <- c(list(header_as_row), body_rows)
    det  <- .detect_header_row(rows, max_scan = max_scan)
    if (det$header_row <= 1L)
      return(list(df = df, promoted = 0L, stripped = list()))
    hdr <- det$header_row
    new_names <- det$names %||% as.character(rows[[hdr]])
  }
  # the rows of labels between the header and the data are left out too
  below <- (det$data_row %||% (hdr + 1L)) - hdr - 1L
  if (hdr + below > nrow(df))
    return(list(df = df, promoted = 0L, stripped = list()))

  n_strip   <- length(det$stripped)
  new_names <- trimws(new_names)
  new_names[is.na(new_names) | !nzchar(new_names)] <- ""
  new_names <- make.unique(ifelse(nzchar(new_names),
                                  new_names, paste0("V", seq_along(new_names))))

  # Rebuild the body from the rows below the true header. Prefer the authoritative
  # raw_rows path (re-read below the header); otherwise slice df.
  if (!is.null(raw_rows) && length(raw_rows) >= 2) {
    # df was read with the WRONG header, so df row j = raw row j+1. The true
    # header is raw row `hdr`, so keep df rows from (hdr - 1) onward, dropping the
    # header row itself: df rows (hdr) .. end.
    keep_from <- hdr + below              # df index of first true data row
    candidate <- df[keep_from:nrow(df), , drop = FALSE]
  } else {
    candidate <- df[(hdr + below):nrow(df), , drop = FALSE]
  }
  if (length(new_names) == ncol(candidate)) names(candidate) <- new_names
  rownames(candidate) <- NULL

  # Re-coerce columns that are now fully numeric (the metadata rows above were what
  # forced them to character). Mirrors data_strip_qualtrics_header().
  for (j in seq_along(candidate)) {
    if (!is.character(candidate[[j]])) next
    v <- trimws(candidate[[j]]); ne <- v[!is.na(v) & nzchar(v)]
    if (length(ne) == 0) next
    if (all(!is.na(.as_num_safe(ne))))
      candidate[[j]] <- .as_num_safe(v)
  }

  list(df = candidate, promoted = n_strip, stripped = det$stripped,
       below = below, composed = !is.null(det$names))
}

# -- Trial-level (paradata) source-format detection ----------------------------
# Several data formats record per-trial PARADATA (response times, trial/stimulus
# indices) alongside each response. Detected here so codebook_check can route that
# paradata to a Behaverse `trial` document (see R/behaverse-convert.R) instead of
# mislabelling it as psychometric scales. Each detector keys on the reserved
# column vocabulary that identifies its format, mirroring data_check_is_qualtrics.

# -- Reader: E-Prime text export -----------------------------------------------
# E-Prime exports are UTF-16 (or BOM) text: a header block of `Field: value`
# lines, then repeating `Level: 3` frames (one per Trial), each a run of
# `Field: value` lines. Object timing is `<obj>.RT` (ms) or, if absent,
# `<obj>.RTTime - <obj>.OnsetTime` (absolute clock). Parses one file to a list of
# per-trial named lists, plus the header (Subject, Experiment).
# Does this file's content look like an E-Prime export? E-Prime writes a fixed
# header block whose markers are unmistakable. Content-based, because E-Prime's
# .txt extension is far too ambiguous to classify on the name alone.
.eprime_is_export <- function(path) {
  head_lines <- text_peek(path, n = 30L)
  if (!length(head_lines)) return(FALSE)
  any(grepl("^\\*\\*\\*\\s*Header Start", head_lines)) ||
    (any(grepl("^(Experiment|Subject):", head_lines)) &&
       any(grepl("^LevelName:", head_lines)))
}

# Is this file a trial-level format (Behaverse / Inquisit / E-Prime / jsPsych)?
# CHEAP: reads only the header (or the first lines for E-Prime), not the whole
# file, so screening hundreds of per-participant files is fast. Used by data_check
# to hold trial-level files OUT of the per-file tabular extractor and route them to
# the Behaverse accumulator instead -- otherwise 200 per-participant E-Prime files
# would become 200 separate "datasets" rather than one merged instrument.
# Whether each of `paths`, a delimited-text file (.txt, .csv, .tsv, .dat),
# holds JSON instead of a table: it starts, after a byte order mark and
# spaces, with an array of objects ("[{") or an object with a quoted name
# ('{"'). No table's header starts like that. Only the first 256 bytes are
# read. FALSE for any other file and for a file that cannot be read.
.text_holds_json <- function(paths) {
  ext <- tolower(tools::file_ext(paths %||% character(0)))
  out <- logical(length(paths))
  todo <- which(ext %in% c("txt", "csv", "tsv", "dat") & !is.na(paths) & file.exists(paths))
  for (i in todo) {
    b <- tryCatch(readBin(paths[[i]], "raw", 256L), error = function(e) raw(0))
    if (length(b) >= 3 && identical(b[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) b <- b[-(1:3)]
    s <- rawToChar(b[b != as.raw(0)])
    out[[i]] <- grepl("^\\s*(\\[\\s*\\{|\\{\\s*\")", s, perl = TRUE, useBytes = TRUE)
  }
  out
}

.bh_is_trial_level_file <- function(path) {
  if (length(path) != 1L || is.na(path) || !file.exists(path)) return(FALSE)
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("txt", "edat", "edat2") && .eprime_is_export(path)) return(TRUE)
  # Only DELIMITED-TEXT files can be a trial-level table, so only those are worth
  # a read.csv sniff. Reading a binary/document (.docx/.pdf/.sav/.xlsx/...) as CSV
  # produces "invalid input / embedded nulls" warnings and can return garbage, so
  # gate on the extension first. (E-Prime's own extensions were handled above.)
  # NOT ".log": a Stata plain-text log genuinely could be a trial-level table by
  # this extension alone, but no real corpus example has ever been found to
  # confirm a sniffer against, so .log is left out here and classed
  # "documentation" in .ext_registry (R/data_check_helpers.R) instead of
  # guessed at.
  .bh_sniff_exts <- c("csv", "tsv", "dat", "iqdat", "txt")
  if (!ext %in% .bh_sniff_exts || .is_one_line_text(path)) return(FALSE)
  # The detectors only read the column NAMES, so only the header line is read
  # and split. read.csv(nrows = 1) took time quadratic in the number of
  # columns when the names are long: about 1.5 hours for one 12,110-column
  # table whose column names are 250-character DNA sequences (#477); reading
  # the line takes under a second.
  # Warnings (e.g. a byte that is not valid UTF-8) are suppressed, not treated
  # as failure, as read.csv() did before.
  fields <- tryCatch(suppressWarnings({
    con <- file(path, encoding = "UTF-8-BOM")
    on.exit(close(con), add = TRUE)
    line <- .utf8_lines(readLines(con, n = 1L, warn = FALSE))
    if (!length(line)) character(0) else
      scan(text = line, what = "", sep = if (ext == "iqdat") "\t" else {
             # the separator found most often in the header line: a .tsv or a
             # semicolon-separated .csv was split at commas, into one field.
             # Counted from the match positions: regmatches() cuts out each
             # match one by one, which took 5.5 s for a 510 KB line of one
             # JSON result file written on one line, 222 times (#763)
             seps <- c(",", "\t", ";")
             seps[which.max(vapply(seps, function(s)
               sum(gregexpr(s, line, fixed = TRUE)[[1]] > 0L),
               integer(1)))]
           },
           quote = "\"", quiet = TRUE, na.strings = character(0))
  }), error = function(e) character(0))
  if (!length(fields)) return(FALSE)
  hdr <- as.data.frame(matrix(NA, nrow = 1L, ncol = length(fields),
                              dimnames = list(NULL, fields)), optional = TRUE)
  data_check_is_behaverse(hdr) || data_check_is_inquisit(hdr) ||
    data_check_is_jspsych(hdr)
}

#' Detect trial-level behavioural-data source formats
#'
#' Each function reports whether a data frame is an export from a particular
#' trial-level format, from its reserved column names. Used by codebook_check to
#' recognise paradata (response times, trial/stimulus channels) and normalise it
#' to the Behaverse `trial` schema rather than treating it as scale items.
#'
#' - `data_check_is_behaverse()` -- native Behaverse tidy long form (an
#'   `instrument_id` column plus Response channels such as `response_numeric`,
#'   `response_time`, `trial_index`).
#' - `data_check_is_inquisit()` -- Millisecond Inquisit `.iqdat` (`subject`,
#'   `blockcode`, `trialcode`, `latency`).
#' - `data_check_is_jspsych()` -- jsPsych (`trial_type`, `rt`, and `trial_index`
#'   or `time_elapsed`).
#' - `data_check_is_psychopy()` -- PsychoPy Builder (`<loop>.thisN`/`.thisRepN`
#'   loop counters, `<comp>.started`/`.stopped` timing, or `psychopyVersion` /
#'   `frameRate` / `expName`); machinery is matched by these suffixes, not a
#'   fixed column list, because PsychoPy column names are study-specific.
#'
#' E-Prime is detected from file text, not a data frame (see
#' `.bh_parse_eprime()`), because its export is a header + `Level: 3` frames
#' rather than a flat table.
#'
#' @param df a data.frame (a read tabular file)
#'
#' @returns `TRUE` when `df` matches the format, else `FALSE`.
#' @export
#' @keywords internal
#' @examples
#' df <- data.frame(trial_type = "html-keyboard-response", trial_index = 0:2,
#'                  time_elapsed = c(1200, 2500, 3900), rt = c(512, 640, 498))
#' data_check_is_jspsych(df)
#' data_check_is_psychopy(df)
#' data_check_is_inquisit(df)
#' data_check_is_behaverse(df)
data_check_is_behaverse <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(FALSE)
  nm <- names(df)
  has <- function(x) x %in% nm
  # instrument_id plus at least one Behaverse Response channel, OR the wide-pivot
  # channel suffix (<item>_response_numeric_i1) that a wide Behaverse export uses.
  channels <- c("response_numeric", "response_time", "response_validation_time",
                "trial_index", "response_option_index", "stimulus_type")
  if (has("instrument_id") && any(vapply(channels, has, logical(1))))
    return(TRUE)
  any(grepl("_response_numeric_i[0-9]+$", nm)) &&
    any(grepl("_(response_time|trial_index)_i[0-9]+$", nm))
}

#' @rdname data_check_is_behaverse
#' @export
#' @keywords internal
data_check_is_inquisit <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(FALSE)
  nm <- tolower(names(df))
  # Inquisit's fixed per-trial columns co-occur essentially only in .iqdat files.
  sum(c("subject", "blockcode", "trialcode", "latency") %in% nm) >= 3L
}

#' @rdname data_check_is_behaverse
#' @export
#' @keywords internal
data_check_is_jspsych <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(FALSE)
  nm <- names(df)
  "trial_type" %in% nm && "rt" %in% nm &&
    any(c("trial_index", "time_elapsed", "internal_node_id") %in% nm)
}

#' @rdname data_check_is_behaverse
#' @export
#' @keywords internal
data_check_is_psychopy <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(FALSE)
  nm <- names(df)
  # PsychoPy Builder output is unmistakable from its component/loop naming: a
  # loop-counter suffix (<loop>.thisN / .thisIndex / .thisRepN / .thisTrialN) or
  # a component timing suffix (<comp>.started / .stopped), or the run-metadata
  # columns PsychoPy always writes (psychopyVersion / frameRate / expName). The
  # column names are study-specific, so PsychoPy is recognised by these SUFFIXES
  # and reserved names, not a fixed column list.
  any(grepl("[.]this(N|Index|RepN|TrialN)$", nm)) ||
    any(grepl("[.](started|stopped)$", nm)) ||
    any(c("psychopyVersion", "frameRate", "expName") %in% nm)
}

# -- Likert scale-block detection ----------------------------------------------
# Shared by data_validate (careless responding) and codebook_check (LLM scale
# identification). A "scale block" is a run of adjacent Likert-type columns that
# share a variable-name prefix, i.e. one psychometric scale (PANAS_1..10).
#
# See also "Task column detection" below, which is the behavioural-task
# counterpart: tasks do not produce Likert blocks, so they are invisible here
# and need their own detector.

# Minimum items for a block to count as a scale. Set to 3 to catch genuine short
# scales (e.g. 3-item subscales) at the cost of a few more noisy small fragments;
# the dictionary/LLM naming stage filters those out (an un-nameable group stays
# unnamed rather than becoming a false scale). Shared by scale grouping and the
# careless-responding detector (.dv_careless_min_items).
.scale_min_items <- 3L

# Is a column a plausible Likert item? Integer-valued, 3-11 distinct levels (2
# is binary, not Likert), spanning a narrow range within a plausible bound.
#
# Deliberately does NOT key on the exact observed min-max: within one scale,
# different items reach different extremes, so per-column range varies (item A
# 1-4, item B 2-5) even on a shared metric. Keying on exact range would split a
# single scale into fragments; membership is decided by name prefix instead.
.is_likert_item <- function(x) {
  if (!is.numeric(x)) {
    xn <- suppressWarnings(as.numeric(as.character(x)))
    if (length(xn) == 0) return(FALSE)
    na_frac <- mean(is.na(xn))
    if (!is.finite(na_frac) || na_frac > 0.2) return(FALSE)
    x <- xn
  }
  x <- x[!is.na(x)]
  if (length(x) < 10) return(FALSE)
  if (any(x != round(x))) return(FALSE)
  u <- unique(x)
  length(u) >= 3 && length(u) <= 11 &&
    diff(range(u)) <= 12 && min(u) >= -5 && max(u) <= 100
}

# -- Task column detection (reaction time / accuracy) --------------------------
# A behavioural task does not produce a Likert block, so `.detect_scale_blocks`
# cannot see one: task data is either one row per TRIAL (subject, trial,
# condition, rt, correct) or one aggregated column per condition
# (stroop_rt_congruent). These helpers detect the two column kinds a task
# almost always yields, so codebook_check can recognise a task in the data the
# way it recognises a scale.
#
# The detection is deliberately name-AND-value based. A name alone is too weak
# ("correct" could be anything) and values alone are too weak (any positive
# continuous column resembles an RT). Both must agree.

# Name patterns. `\brt\b` needs the word boundary: "start", "sort" and "party"
# all contain "rt" as a substring.
.RT_NAME_RE  <- "(^|[^a-z])(rt|reaction[._ -]?time|response[._ -]?time|latency|resp[._ -]?time)([^a-z]|$)"
.ACC_NAME_RE <- "(^|[^a-z])(acc|accuracy|correct|iscorrect|is[._ -]?correct|error|errors|hit|hits|miss|misses)([^a-z]|$)"

# Does a column look like a REACTION TIME by its values?
# Positive, continuous-ish, right-skewed and wide -- the inverse of the Likert
# signature in `.is_likert_item`. Deliberately does not test skew directly: a
# small trial count makes skew unstable, whereas "many distinct positive values
# over a wide range" is robust.
.looks_like_rt <- function(x) {
  if (!is.numeric(x)) {
    xn <- suppressWarnings(as.numeric(as.character(x)))
    if (length(xn) == 0 || mean(is.na(xn)) > 0.2) return(FALSE)
    x <- xn
  }
  x <- x[!is.na(x) & is.finite(x)]
  if (length(x) < 10) return(FALSE)
  if (any(x < 0)) return(FALSE)                 # RTs are never negative
  u <- unique(x)
  # Many distinct values, and a spread no rating scale reaches. Accepts both
  # milliseconds (200-3000) and seconds (0.2-3.0), hence the two-armed test.
  if (length(u) < 10) return(FALSE)
  rng <- diff(range(x))
  (rng > 12 && stats::median(x) > 20) ||        # ms-like
    (any(x != round(x)) && rng > 0.05 && stats::median(x) < 60)  # s-like
}

# Does a column look like ACCURACY by its values?
# Either binary correctness (0/1, TRUE/FALSE) or a proportion in [0, 1].
.looks_like_accuracy <- function(x) {
  if (is.logical(x)) return(sum(!is.na(x)) >= 10)
  if (!is.numeric(x)) {
    xn <- suppressWarnings(as.numeric(as.character(x)))
    if (length(xn) == 0 || mean(is.na(xn)) > 0.2) return(FALSE)
    x <- xn
  }
  x <- x[!is.na(x) & is.finite(x)]
  if (length(x) < 10) return(FALSE)
  u <- unique(x)
  if (all(u %in% c(0, 1))) return(TRUE)                       # binary correct
  all(x >= 0 & x <= 1) && length(u) > 2                       # proportion
}

# Classify every column of `df` as an RT / accuracy / condition column, or not a
# task column at all. Returns a data.frame with one row per column:
#   column_name, kind ("rt" | "accuracy" | "condition" | ""), by_name, by_value
#
# `kind` is only set when the NAME and the VALUES agree, except for `condition`,
# which is name-and-shape based (a low-cardinality non-numeric column whose name
# says condition/block/trial_type).
.detect_task_columns <- function(df) {
  empty <- data.frame(column_name = character(0), kind = character(0),
                      by_name = logical(0), by_value = logical(0))
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) return(empty)
  nm  <- names(df)
  key <- tolower(nm)

  rt_name  <- grepl(.RT_NAME_RE,  key, perl = TRUE)
  acc_name <- grepl(.ACC_NAME_RE, key, perl = TRUE)
  rt_val   <- vapply(df, .looks_like_rt,       logical(1))
  acc_val  <- vapply(df, .looks_like_accuracy, logical(1))

  # A condition column: named like one, few distinct values, many rows.
  cond_name <- grepl("(^|[^a-z])(condition|cond|block|trial[._ -]?type|congruen\\w*|stimulus[._ -]?type)([^a-z]|$)",
                     key, perl = TRUE)
  cond_shape <- vapply(df, function(x) {
    v <- x[!is.na(x)]
    length(v) >= 10 && length(unique(v)) >= 2 && length(unique(v)) <= 8
  }, logical(1))

  kind <- rep("", length(nm))
  # Order matters: accuracy is tested first because an `acc` column of 0/1 also
  # passes no RT test, but an `rt` column of small seconds could look like a
  # proportion. Requiring the NAME to agree keeps the two apart.
  kind[acc_name & acc_val]  <- "accuracy"
  kind[rt_name  & rt_val]   <- "rt"
  kind[cond_name & cond_shape & kind == ""] <- "condition"

  data.frame(column_name = nm, kind = kind,
             by_name  = rt_name | acc_name | cond_name,
             by_value = rt_val | acc_val)[kind != "", , drop = FALSE]
}

# Is a column a plausible per-trial ACCURACY item -- one column per trial, scored
# right/wrong? The task analogue of `.is_likert_item`, and deliberately its
# complement: `.is_likert_item` requires >= 3 distinct values, so a binary
# column fails it and a block of them is invisible to `.detect_scale_blocks`.
# That is the gap this closes: `raven_1..18` or `iat_1..20` scored 0/1 is a real
# item battery that the scale detector cannot see.
#
# Binary only (0/1, TRUE/FALSE). A 2-level column that is not 0/1 (e.g. 1/2
# coding, or "left"/"right") is NOT accepted: it is as likely to be a group
# variable, and mistaking a condition for an accuracy item would be worse than
# missing it.
.is_accuracy_item <- function(x) {
  if (is.logical(x)) return(sum(!is.na(x)) >= 10)
  if (!is.numeric(x)) {
    xn <- suppressWarnings(as.numeric(as.character(x)))
    if (length(xn) == 0 || mean(is.na(xn)) > 0.2) return(FALSE)
    x <- xn
  }
  x <- x[!is.na(x)]
  if (length(x) < 10) return(FALSE)
  u <- sort(unique(x))
  identical(as.numeric(u), c(0, 1))
}

# Detect ACCURACY BLOCKS: maximal runs of adjacent binary columns sharing a name
# prefix (raven_1..18, iat_1..20). Mirrors `.detect_scale_blocks` exactly --
# same contiguity assumption, same prefix rule, same minimum size -- but keyed on
# `.is_accuracy_item` instead of `.is_likert_item`.
#
# A minimum of `.task_acc_min_items` (8) applies rather than `.scale_min_items`
# (3), because binary columns are common in survey data for reasons that have
# nothing to do with tasks: three adjacent yes/no demographics would otherwise
# be read as a 3-item accuracy battery. A real trial-level battery is long.
.task_acc_min_items <- 8L

# The runs of neighbouring columns with the same `key`, as a list of integer
# column-index vectors, one per run of at least `min_items` columns. `key` has
# one value per column, in the order of the table, and NA for a column that
# is not an item: an NA, or a change of key, ends a run. The key decides what
# neighbouring items must share: a name prefix in .detect_item_blocks(), the
# lowest and highest value in .col_shape_level().
.item_runs <- function(key, min_items) {
  if (!length(key)) return(list())
  run <- cumsum(c(TRUE, key[-1] != key[-length(key)] | is.na(key[-1]) |
                    is.na(key[-length(key)])))
  blocks <- split(seq_along(key), run)
  blocks <- blocks[vapply(blocks, function(b)
    !is.na(key[b[1]]) && length(b) >= min_items, logical(1))]
  unname(blocks)
}

# The runs of adjacent columns that are items by `is_item` and share a name
# prefix (see .scale_name_prefix()), as a list of integer column-index
# vectors, one per run of at least `min_items` columns. A column that is not
# an item, or a change of prefix, ends a run. For .detect_scale_blocks() and
# .detect_accuracy_blocks(), which were the same loop written twice.
.detect_item_blocks <- function(df, is_item, min_items) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0) return(list())
  ok <- vapply(df, is_item, logical(1))
  # a prefix only for item columns; a run ends where the prefix changes
  .item_runs(ifelse(ok, .scale_name_prefix(names(df)), NA_character_), min_items)
}

.detect_accuracy_blocks <- function(df, min_items = .task_acc_min_items)
  .detect_item_blocks(df, .is_accuracy_item, min_items)

# Does `df` look like task data at all? TRUE when it has an RT or accuracy
# column, or an accuracy block. Used to decide whether to run the task matcher
# on a file.
.is_task_data <- function(df) {
  tc <- .detect_task_columns(df)
  if (any(tc$kind %in% c("rt", "accuracy"))) return(TRUE)
  length(.detect_accuracy_blocks(df)) > 0
}

# Variable-name prefix: strip a trailing item number (bfi_1 -> bfi, RSE10 -> rse)
# so PANAS_1..10 and RSE_1..5 are recognised as two scales even when adjacent
# and on the same response range. A name of the form QUESTION[ITEM] is how
# LimeSurvey writes the items of one rating question (SUPPORT[UTIL01],
# SUPPORT[QUAL01]): its prefix is the question, the part before the bracket.
.scale_name_prefix <- function(nm) {
  br <- grepl("^[^[]+\\[[^]]+\\]$", nm)
  p <- ifelse(br, sub("\\[[^]]+\\]$", "", nm), sub("[._-]?[0-9]+$", "", nm))
  p <- sub("[._-]+$", "", p)
  tolower(p)
}

# Pooled response range of a set of item columns, as a "min-max" label (e.g.
# "1-7").
.scale_block_range <- function(block) {
  v <- unlist(lapply(block, function(x)
    suppressWarnings(as.numeric(as.character(x)))), use.names = FALSE)
  v <- v[!is.na(v)]
  if (length(v) == 0) return("?")
  paste0(min(v), "-", max(v))
}

# Detect Likert scale blocks in a data frame: maximal runs of adjacent Likert
# columns sharing a name prefix. Returns a list of integer column-index vectors,
# one per block of at least `min_items` items. Scales are assumed contiguous
# (holds for typical survey exports, Q1_1, Q1_2, ...); a prefix change or a
# non-Likert column breaks a run.
.detect_scale_blocks <- function(df, min_items = .scale_min_items)
  .detect_item_blocks(df, .is_likert_item, min_items)

# Is a prefix group a RATING-LIKE block, judged from data_check's per-column
# statistics (no file re-read)? This is broader than `.detect_scale_blocks`,
# which only accepts small-integer Likert items and so misses 0-100 slider /
# percentage rating scales (values like 11, 95, 71). It exists to gate what the
# OSD exporter is allowed to WRITE -- named or unnamed -- so that a coherent rating
# block is kept while genuine non-scales (probabilities, model parameters) are
# rejected.
#
# A block qualifies when, pooled across its columns:
#   * at least 60% of its columns are numeric (a scale block is numeric ratings,
#     not free text / ids);
#   * the pooled minimum is >= -1 -- rejects unbounded model parameters that go
#     negative (e.g. alpha/beta weights spanning -52 .. +10);
#   * the pooled maximum is > 1 -- rejects [0,1] quantities (probabilities,
#     posterior means) that are NOT ratings, and
#   * the pooled maximum is <= 100 -- the upper bound of a plausible rating
#     envelope (0-100 sliders, 1-7 Likert, 0-10 scales all pass; a summed total
#     or a count that runs into the hundreds does not), and
#   * fewer than half of its columns hold numbers that are not whole (data_check's
#     `whole` is FALSE) -- answers to rating questions are whole numbers, while
#     means, estimates and model parameters (drift rates of 0.9 .. 3.6) are not.
#     Columns without a verdict (two-valued, text) do not count against it. On
#     500 labelled deposits, 6 of 1,614 candidate sets with half or more such
#     columns were a labelled scale (items scored in half points, rater means).
# `cols` are the block's column names; `source_file` scopes the lookup so a
# same-named column in another file is not mixed in.
.scale_block_is_ratinglike <- function(cols, source_file, columns_df) {
  if (is.null(columns_df) || !nrow(columns_df) ||
      !all(c("source_file", "column_name", "min", "max") %in% names(columns_df)))
    return(FALSE)
  key  <- paste(columns_df$source_file, columns_df$column_name, sep = "\x01")
  want <- paste(source_file, cols, sep = "\x01")
  idx  <- which(key %in% want)
  if (length(idx) < .scale_min_items) return(FALSE)

  mn <- suppressWarnings(as.numeric(columns_df$min[idx]))
  mx <- suppressWarnings(as.numeric(columns_df$max[idx]))
  numeric_frac <- mean(is.finite(mn) & is.finite(mx))
  if (!is.finite(numeric_frac) || numeric_frac < 0.6) return(FALSE)

  lo <- suppressWarnings(min(mn, na.rm = TRUE))
  hi <- suppressWarnings(max(mx, na.rm = TRUE))
  if (!is.finite(lo) || !is.finite(hi)) return(FALSE)
  if ("whole" %in% names(columns_df) &&
      mean(columns_df$whole[idx] %in% FALSE) >= 0.5) return(FALSE)
  lo >= -1 && hi > 1 && hi <= 100
}
