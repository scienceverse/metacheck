# -- Tabular reading ----------------------------------------------------------

# Sniff the field delimiter of a delimited text file from its first
# non-blank, non-comment line.
# Reinterpret invalid-UTF-8 bytes in freshly read lines as Latin-1 (a
# conversion that cannot fail, since every byte is a valid Latin-1 character).
# The pre-read sniffers below run string ops (trimws, strsplit, gsub) on raw
# readLines() output, and any of those errors with "input string 1 is invalid
# UTF-8" when a Latin-1-encoded file has a non-ASCII byte in its first lines --
# which used to make the whole file unreadable before the readers' own
# encoding tolerance ever got a chance.
.utf8_lines <- function(x) {
  if (length(x) == 0) return(x)
  bad <- !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8")
  x
}

#' Peek at the first lines of a text file
#'
#' Reads the first `n` lines of a file as text, tolerating the encodings research
#' data actually ships in: a UTF-8/UTF-16 BOM, UTF-16 (E-Prime exports), and
#' Latin-1 bytes that would otherwise make `readLines()` output error in later
#' string operations. Intended for cheap format sniffing -- deciding *what* a file
#' is before committing to a reader -- not for reading data.
#'
#' Returns `character(0)` for a missing, empty or unreadable file rather than
#' erroring, so a caller can treat "cannot peek" as "not my format".
#'
#' @param path path to a file.
#' @param n maximum number of lines to read.
#'
#' @returns a character vector of at most `n` lines (UTF-8), or `character(0)`.
#' @export
#' @keywords internal
#'
#' @examples
#' f <- tempfile(fileext = ".txt")
#' writeLines(c("*** Header Start ***", "Experiment: naming"), f)
#' text_peek(f, n = 2)
text_peek <- function(path, n = 20L) {
  if (length(path) != 1L || is.na(path) || !file.exists(path)) return(character(0))
  if (isTRUE(file.info(path)$isdir)) return(character(0))
  size <- file.info(path)$size
  if (is.na(size) || size == 0) return(character(0))

  # Read a bounded chunk rather than the whole file when only the first n lines
  # are wanted (the sniffing case). `n = Inf` reads it all -- callers that need
  # every line (e.g. parsing a whole E-Prime export) must not be silently
  # truncated. 64 KB covers any plausible 20-line header, doubled for UTF-16.
  want <- if (is.finite(n)) min(size, 65536) else size
  raw <- tryCatch(readBin(path, "raw", n = want), error = function(e) raw(0))
  if (!length(raw)) return(character(0))

  # UTF-16 (E-Prime writes it, with a BOM): every other byte of ASCII text is a
  # NUL, which is the reliable tell. iconv converts; a failed conversion returns
  # NA and falls through to the 8-bit path.
  nul <- which(raw[seq_len(min(length(raw), 1000L))] == as.raw(0))
  has_nul <- length(nul) > 0
  txt <- NA_character_
  if (has_nul) {
    # Without a byte order mark "UTF-16" is read as big-endian, which gave
    # Chinese characters for the little-endian text that Windows writes. In
    # text of mostly English letters the empty byte is the second of each
    # pair when the text is little-endian.
    has_bom <- length(raw) >= 2 && as.integer(raw[1]) %in% c(254L, 255L) &&
      as.integer(raw[1]) + as.integer(raw[2]) == 509L
    encs <- if (has_bom) c("UTF-16", "UTF-16LE", "UTF-16BE") else
      if (mean(nul %% 2 == 0) >= 0.5) c("UTF-16LE", "UTF-16BE") else
        c("UTF-16BE", "UTF-16LE")
    for (enc in encs) {
      t <- tryCatch(iconv(list(raw), from = enc, to = "UTF-8"),
                    error = function(e) NA_character_)
      if (length(t) == 1L && !is.na(t) && nzchar(t)) { txt <- t; break }
    }
  }
  if (is.na(txt)) {
    t <- tryCatch(rawToChar(raw), error = function(e) NA_character_)
    # Only part of the file was read, so it can end inside a character of
    # more than one byte. That made the whole text invalid UTF-8, and so read
    # as Latin-1: the bytes of that last character are left out.
    if (!is.na(t) && size > length(raw) && !validUTF8(t)) {
      for (k in 1:3) {
        t2 <- rawToChar(raw[seq_len(length(raw) - k)])
        if (validUTF8(t2)) { t <- t2; break }
      }
    }
    if (!is.na(t)) txt <- t
  }
  if (is.na(txt)) return(character(0))

  # an 8-bit (Latin-1) file is converted before any string function, which
  # stopped on it ("input string 1 is invalid", U63)
  if (!validUTF8(txt)) txt <- iconv(txt, from = "latin1", to = "UTF-8")
  txt <- sub("^\ufeff", "", txt)                    # strip a BOM
  lines <- strsplit(txt, "\r\n|\n|\r")[[1]]
  utils::head(.utf8_lines(lines), n)
}

#' Classify a downloaded .txt file from its content
#'
#' A `.txt` extension says nothing about what a file holds: research repositories
#' ship experiment data (E-Prime exports, Ibex/task logs), codebooks, and plain
#' prose notes all as `.txt`. The name-based classifier
#' ([data_classify_files()]) runs on remote file names *before* download, so it
#' cannot tell these apart and settles on a conservative guess. Once the file is
#' on disk, its content can. This is the same fetch-then-reclassify pattern the
#' module already uses for zips.
#'
#' Returns the data_check type the content implies:
#' - `"data"` for an E-Prime export (its fixed `*** Header Start ***` /
#'   `LevelName:` header), or for a delimited table with a real header row;
#' - `NA_character_` when the content is not recognised, meaning "keep whatever
#'   the name-based classifier decided" -- never a downgrade on a guess.
#'
#' The file is only read, never modified or removed: the download cache is
#' persistent by design (see [repo_cache_dir()]), so classification decides how a
#' file is *used*, not whether it survives.
#'
#' @param path path to a local `.txt` file.
#'
#' @returns a single data_check type, or `NA_character_` when undecided.
#' @export
#' @keywords internal
#' @examples
#' txt <- tempfile(fileext = ".txt")
#' writeLines(c("id	rt	condition", "1	512	congruent", "2	640	incongruent",
#'              "3	498	congruent"), txt)
#' txt_classify_content(txt)
txt_classify_content <- function(path) {
  if (.is_one_line_text(path)) return(NA_character_)
  head_lines <- text_peek(path, n = 30L)
  if (!length(head_lines)) return(NA_character_)

  # E-Prime export: a fixed header block that no prose file carries.
  if (any(grepl("^\\*\\*\\*\\s*Header Start", head_lines)) ||
      (any(grepl("^(Experiment|Subject):", head_lines)) &&
         any(grepl("^LevelName:", head_lines))))
    return("data")

  # A delimited table: a consistent delimiter across the first rows AND a header
  # row. Requires >= 2 columns and >= 2 rows, so a prose file with the odd comma
  # (or a one-line note) is not mistaken for data.
  sep <- tryCatch(.sniff_delimiter(path), error = function(e) NA_character_)
  if (!is.na(sep)) {
    rows <- head_lines[nzchar(trimws(head_lines))]
    rows <- rows[!startsWith(trimws(rows), "#")]
    if (length(rows) >= 2) {
      counts <- vapply(utils::head(rows, 5), function(l)
        length(strsplit(l, sep, fixed = TRUE)[[1]]), integer(1))
      # strsplit() drops empty cells at the end of a row, so a table whose
      # rows end in empty cells had rows of different lengths and was not
      # recognised: the fields are also counted with those cells (#631, from
      # #470). Either count may be the same on every row: some files end only
      # their header, or only their rows, with a delimiter, and counting the
      # cells at the end alone lost 315 files that were recognised before.
      counts_all <- vapply(utils::head(rows, 5), .count_fields, integer(1),
                           sep = sep, USE.NAMES = FALSE)
      same <- function(k) length(unique(k)) == 1L && k[[1]] >= 2L
      # With the cells at the end, the first line must still name two columns
      # without them: else every text whose lines end in a delimiter is a
      # table of two columns (program code and SAS syntax with ";" at the end
      # of each line, a list with "," at the end of each line).
      # Or a table written with row names, whose header is one field short
      # (.row_names_header()).
      consistent <- same(counts) || (same(counts_all) && counts[[1]] >= 2L) ||
        !is.na(.row_names_header(path, sep))
      if (consistent && isTRUE(tryCatch(.detect_header(path, sep),
                                        error = function(e) FALSE)))
        return("data")
    }
  }
  # Space/whitespace-delimited data is deliberately NOT detected. It is rare in the
  # corpus (essentially one study's bespoke logs) and irregular (a metadata line,
  # then stimulus-filename rows, then numeric rows, with shifting column counts),
  # so a space-delimiter rule adds false-positive risk for little coverage. Such
  # files stay unclassified (NA) rather than being forced to "data".
  NA_character_
}

.sniff_delimiter <- function(path) {
  con  <- file(path, "r")
  on.exit(close(con))
  # the next line that is not blank or a comment, of at most 10 lines
  next_line <- function() {
    line <- character(0)
    for (i in seq_len(10)) {
      line <- .utf8_lines(readLines(con, n = 1, warn = FALSE))
      if (length(line) == 0) break
      l <- trimws(line)
      if (nchar(l) > 0 && !startsWith(l, "#")) break
    }
    line
  }
  line <- next_line()
  if (length(line) == 0) return(",")
  candidates <- c(",", ";", "\t", "|")
  # a delimiter inside a quoted value does not separate fields
  n_sep <- function(l) vapply(candidates, function(d)
    max(.count_fields(l, d) - 1L, 0L), integer(1))
  counts <- n_sep(line)
  if (max(counts) == 0) return(",")
  # a delimiter that occurs as often in the next line is preferred: a comma
  # in one column name of a tab-separated file does not make it a csv
  second <- next_line()
  if (length(second)) {
    same <- counts > 0 & n_sep(second) == counts
    if (any(same)) counts[!same] <- 0L
  }
  candidates[which.max(counts)]
}

# Does a .csv look separated by spaces rather than commas? .sniff_delimiter()
# never considers a space, so such a file is read as one column of text and
# none of its columns are checked. This only decides whether to WARN the
# author; the file is not re-read with spaces as the separator, which could
# misread a one-column file of phrases ("red house"). It is therefore strict:
# the first lines (up to 6, comments and blank lines skipped) hold none of the
# delimiters .sniff_delimiter() knows, each splits on spaces into the same
# number (>= 3) of fields, and at least one value below the first line is a
# number.
.csv_is_space_separated <- function(path) {
  # readLines() warns before it fails on a missing file
  if (is.na(path) || !file.exists(path)) return(FALSE)
  lines <- tryCatch(.utf8_lines(readLines(path, n = 20, warn = FALSE)),
                    error = function(e) character(0))
  lines <- trimws(lines)
  lines <- utils::head(lines[nzchar(lines) & !startsWith(lines, "#")], 6)
  if (length(lines) < 2 || any(grepl("[,;\t|]", lines))) return(FALSE)
  fields <- strsplit(lines, " +")
  n <- lengths(fields)
  if (n[1] < 3 || any(n != n[1])) return(FALSE)
  any(!is.na(suppressWarnings(as.numeric(unlist(fields[-1])))))
}

# Is a text file one long text instead of a table: does its beginning hold no
# line break and no comma, semicolon, tab or vertical bar? Collections of texts
# (books, transcripts) are sometimes written on one line. That line was taken
# for the header of a table with a single column, whose name was the whole text:
# up to 196 million characters in 10.1177/0956797620963619, for which every step
# that works on column names took so long that data_check did not finish in two
# hours (#908). Only the first `n` bytes are read, and a file smaller than that
# is never one: it is read fast enough. In 3,737 larger text files of other
# deposits no file was one. A null byte counts as a break, because a UTF-16 file
# has one in each of its separators.
.is_one_line_text <- function(path, n = 100000L) {
  if (length(path) != 1L || is.na(path) || !file.exists(path)) return(FALSE)
  if (!tolower(tools::file_ext(path)) %in%
      c("csv", "txt", "tsv", "dat", "tab", "table", "iqdat")) return(FALSE)
  if (!isTRUE(file.size(path) >= n)) return(FALSE)
  start <- tryCatch(readBin(path, "raw", n = n), error = function(e) raw(0))
  length(start) > 0 && !any(start %in% charToRaw("\n\r\t,;|")) && !any(start == as.raw(0))
}

# Decide whether a delimited text file has a header row. A file is treated as
# headerless when its first two non-comment rows both look all-numeric (real
# headers carry at least one textual label). With <2 readable rows we assume a
# header (safer default).
.detect_header <- function(path, sep) {
  con   <- file(path, "r")
  on.exit(close(con))
  lines <- character(0)
  while (length(lines) < 2) {
    l <- .utf8_lines(readLines(con, n = 1, warn = FALSE))
    if (length(l) == 0) break
    if (nzchar(trimws(l)) && !startsWith(trimws(l), "#")) lines <- c(lines, l)
  }
  if (length(lines) < 2) return(TRUE)
  split_row <- function(l)
    trimws(gsub('^"|"$', '', strsplit(l, sep, fixed = TRUE)[[1]]))
  is_num <- function(x) {
    if (!nzchar(x)) return(TRUE)
    if (toupper(x) %in% c("NA", "NAN", "NULL", "INF", "-INF", "+INF")) return(TRUE)
    suppressWarnings(!is.na(as.numeric(x)))
  }
  all_num <- function(toks) length(toks) > 0 && all(vapply(toks, is_num, logical(1)))
  !(all_num(split_row(lines[1])) && all_num(split_row(lines[2])))
}

# Cheaply detect a "single big field" file -- a .csv/.txt/.dat whose content is
# really one large value stuffed into a single column, not a table. This covers
# any such file, whatever the value is (a JSON blob, an XML document, a base64
# string, a serialised log, ...): the giveaway is format-independent -- the data
# is a *single column* whose rows are *huge*. A real one-column dataset has short
# rows (one value each); a blob-in-a-cell has an enormous row. Such files are
# pathologically slow to parse with read.delim and carry no tabular data, so
# data_read_head() skips them. Reads only the first two lines, so the check is
# effectively free versus the multi-second (sometimes minute-long) read.
#
# We count fields quote-aware (a delimiter inside a quoted value does not split a
# field), so a fully-quoted blob containing thousands of commas is still one
# column. The row-size threshold keeps genuinely narrow one-column CSVs safe.
.blob_row_min_bytes <- 4096L

.count_fields <- function(line, sep) {
  # Number of top-level fields: `sep` counts only outside double quotes.
  # (On the bytes of the line at once: a loop over its characters took 1.8
  # seconds for one cell of 5.8 MB.)
  b <- charToRaw(line)
  if (length(b) == 0) return(0L)
  outside <- cumsum(b == charToRaw("\"")) %% 2L == 0L
  1L + sum(b == charToRaw(sep) & outside)
}

# The number of fields of the first line that is not empty or a comment
# (0 when there is none).
.first_line_fields <- function(path, sep) {
  lines <- tryCatch(.utf8_lines(readLines(path, n = 20, warn = FALSE)),
                    error = function(e) character(0))
  lines <- lines[nzchar(trimws(lines)) & !startsWith(trimws(lines), "#")]
  if (length(lines) == 0) return(0L)
  .count_fields(lines[[1]], sep)
}

# The line number of the header of a table written with row names, NA when the
# file is not one. R's write.table() writes the row names as a first column
# without a name, so the header has exactly one field fewer than every row:
#   "site" "plot" "rich"
#   "1" 1 7 17
# Read from the first 30 lines: the first line that is not empty or a comment
# has at least two fields, at least two rows follow, and each has one field
# more. Not when every row ends in an empty cell: then the extra field is a
# delimiter at the end of the row, not a first column of row names. In the
# downloaded files of about 1,000 repositories, 18 .txt files in 11
# repositories and 4 .csv files in 4 repositories have this form (#631).
.row_names_header <- function(path, sep) {
  lines <- tryCatch(.utf8_lines(readLines(path, n = 30, warn = FALSE)),
                    error = function(e) character(0))
  keep <- which(nzchar(trimws(lines)) & !startsWith(trimws(lines), "#"))
  if (length(keep) < 3) return(NA_integer_)
  n <- vapply(lines[keep], .count_fields, integer(1), sep = sep, USE.NAMES = FALSE)
  if (n[1] < 2L || !all(n[-1] == n[1] + 1L)) return(NA_integer_)
  if (all(endsWith(trimws(lines[keep[-1]], whitespace = "[ \r]"), sep))) return(NA_integer_)
  # Not a title line with one delimiter above a table ("Table 1, results" above
  # "id,group,score"): there the second line is the real header, without a
  # number, above rows that have numbers. In a table with row names the second
  # line is a row like the others.
  has_number <- function(l) {
    cells <- trimws(gsub('^"|"$', "", strsplit(l, sep, fixed = TRUE)[[1]]))
    any(!is.na(suppressWarnings(as.numeric(cells[nzchar(cells)]))))
  }
  if (!has_number(lines[keep[2]]) && has_number(lines[keep[3]])) return(NA_integer_)
  keep[1]
}

# A table written with row names (.row_names_header()), read with its header:
# the rows are read without a header from the line after it, and get the
# header's names, with "row_names" for the first column. NULL when it could
# not be read so.
.read_row_names_table <- function(path, sep, header_line, nmax) {
  if (!requireNamespace("data.table", quietly = TRUE)) return(NULL)
  tryCatch({
    lines <- .utf8_lines(readLines(path, n = header_line, warn = FALSE))
    hdr <- suppressWarnings(data.table::fread(
      text = paste0(lines[header_line], "\n"), sep = sep, header = FALSE,
      colClasses = "character", data.table = FALSE, showProgress = FALSE))
    df <- suppressWarnings(as.data.frame(
      data.table::fread(
        path, sep = sep, header = FALSE, skip = header_line,
        nrows = if (is.finite(nmax)) nmax else -1L,
        showProgress = FALSE, data.table = FALSE,
        check.names = FALSE, encoding = "UTF-8"),
      check.names = FALSE))
    if (ncol(df) != ncol(hdr) + 1L) return(NULL)
    names(df) <- c("row_names", as.character(unlist(hdr[1, ])))
    df
  }, error = function(e) NULL)
}

.is_single_field_blob <- function(path, sep) {
  con <- file(path, "r")
  on.exit(close(con))
  first2 <- tryCatch(.utf8_lines(readLines(con, n = 2, warn = FALSE)),
                     error = function(e) character(0))
  if (length(first2) < 2) return(FALSE)
  header <- first2[[1]]
  row1   <- first2[[2]]
  # A single-column header AND an oversized first data row = one big field, not
  # a table. Field counts are quote-aware so a quoted value's inner delimiters
  # don't inflate the count.
  .count_fields(header, sep) <= 1L &&
    .count_fields(row1, sep) <= 1L &&
    nchar(row1, type = "bytes") >= .blob_row_min_bytes
}

# Read a delimited file into a data.frame. Uses data.table::fread when available
# -- orders of magnitude faster than utils::read.delim on files with large or
# awkward quoted fields (e.g. cells holding multi-line numpy-array dumps), which
# make base R's quote-scanning pathologically slow (minutes per file). Falls back
# to read.delim (with a latin1 retry for invalid UTF-8) when data.table is not
# installed. `n_rows = Inf` reads the whole file.
.read_delim_fast <- function(path, sep, header, n_rows = Inf) {
  nmax <- if (is.finite(n_rows)) n_rows else Inf
  if (requireNamespace("data.table", quietly = TRUE)) {
    # fread self-corrects quoting/field-count quirks but warns while doing so
    # (as read.delim does); suppress those, matching the read.delim path.
    df <- tryCatch(
      suppressWarnings(as.data.frame(
        data.table::fread(
          path, sep = sep, header = header,
          nrows = if (is.finite(nmax)) nmax else -1L,
          showProgress = FALSE, data.table = FALSE,
          check.names = FALSE, encoding = "UTF-8"),
        check.names = FALSE)),
      error = function(e) NULL)
    # A header with more fields than the data rows (PsychoPy writes such
    # files): with header = TRUE and no fill, fread skips the header line and
    # takes the first data row for the column names (#805). Read again with
    # fill, which keeps the header. Not always with fill: a title line above a
    # table would then become the header.
    if (!is.null(df) && isTRUE(header) && ncol(df) > 0 &&
        .first_line_fields(path, sep) > ncol(df)) {
      filled <- tryCatch(
        suppressWarnings(as.data.frame(
          data.table::fread(
            path, sep = sep, header = TRUE, fill = TRUE,
            nrows = if (is.finite(nmax)) nmax else -1L,
            showProgress = FALSE, data.table = FALSE,
            check.names = FALSE, encoding = "UTF-8"),
          check.names = FALSE)),
        error = function(e) NULL)
      if (!is.null(filled)) df <- filled
    }
    # A header with one field fewer than the rows (R's write.table() with row
    # names): fread skips the header line here too, and the first row of
    # values became the column names ("1", "1", "7", ...) (#631). Read the
    # rows on their own and give them the header's names.
    if (!is.null(df) && isTRUE(header) && ncol(df) > 1) {
      header_line <- .row_names_header(path, sep)
      if (!is.na(header_line)) {
        named <- .read_row_names_table(path, sep, header_line, nmax)
        if (!is.null(named)) df <- named
      }
    }
    if (!is.null(df)) return(df)
    # fall through to read.delim on any fread failure
  }
  df <- suppressWarnings(
    utils::read.delim(path, sep = sep, header = header, nrows = n_rows,
                      check.names = FALSE))
  has_invalid <- any(vapply(df, function(col) {
    # & !is.na(col): an NA cell is not invalid UTF-8; counting it re-read every
    # file with an "NA" cell as Latin-1, so "é" became "Ã©" (U64)
    is.character(col) && any(is.na(iconv(col, from = "UTF-8", to = "UTF-8")) & !is.na(col))
  }, logical(1)))
  if (has_invalid) {
    df <- suppressWarnings(
      utils::read.delim(path, sep = sep, header = header, nrows = n_rows,
                        check.names = FALSE, fileEncoding = "latin1"))
  }
  # read.delim() takes the first column of a table written with row names
  # (.row_names_header()) for the row names: it is kept as a column, as in
  # the fread path
  if (isTRUE(header) && !is.na(.row_names_header(path, sep)) &&
      !"row_names" %in% names(df)) {
    df <- cbind(data.frame(row_names = rownames(df), stringsAsFactors = FALSE), df)
    rownames(df) <- NULL
  }
  df
}

# Coerce a just-read data frame to valid UTF-8, names first, then values.
# A stray non-UTF-8 byte in a header (e.g. a Latin-1 or BOM byte the file's
# own read tolerated) otherwise crashes downstream `grepl(..., perl = TRUE)`
# name checks with "invalid multibyte string"; sub out invalid bytes rather
# than dropping the column. For character VALUES: fread reads with
# encoding = "UTF-8", which marks strings as UTF-8 without validating, so a
# Latin-1 byte in a nominally-UTF-8 file (a mis-encoded apostrophe,  degrees, u,
# e ...) yields strings that crash the base regex calls data_check runs on
# every column ("input string N is invalid UTF-8"). Reinterpret only the
# invalid entries as Latin-1 -- a conversion that cannot fail, since every
# byte is a valid Latin-1 character -- and leave valid values untouched.
# The per-column repair counts are recorded in the "utf8_repaired" attribute
# so data_check can carry them into its columns table and data_validate can
# warn the researcher about the file's mixed encoding (the repaired values
# themselves no longer show it). Idempotent: a second pass finds nothing
# invalid and leaves both the data and the attribute untouched.
.utf8_repair_df <- function(df) {
  if (is.null(df)) return(df)

  # Flatten columns that are not vectors, BEFORE anything else looks at them.
  #
  # A data frame's column is normally a vector, but `jsonlite` turns a nested
  # JSON response into a data frame whose columns are THEMSELVES data frames or
  # matrices (an OSF/API result saved to .RData or .rds is the common case).
  # Every per-column operation downstream assumes a vector: is.na() on such a
  # column returns a MATRIX, so subsetting flattens to one element per cell and
  # counts come back one-per-cell instead of one-per-column. That breaks
  # data_col_stats(), data_col_type(), data_col_facets() and the sample-value
  # summary alike -- four separate failures with one cause, which is why this is
  # fixed here at the single point every reader passes through rather than
  # guarded in each consumer.
  #
  # The column is rendered as text, one string per row, so it is still listed,
  # still classified, and still visible in the sample values -- rather than
  # being dropped, which would hide data the researcher did share.
  if (is.data.frame(df) && ncol(df) > 0) {
    for (j in seq_along(df)) {
      x <- .subset2(df, j)   # (df[[j]] costs a method call per column)
      if (is.null(dim(x)) && (is.atomic(x) || is.null(x))) next
      flat <- tryCatch({
        if (is.data.frame(x)) {
          # Row-wise, NOT apply(): apply() coerces to a matrix first, which
          # fails outright when the sub-columns are themselves data frames
          # (nesting more than one level deep, as an OSF API response is).
          # Each sub-column is flattened to text on its own, then pasted.
          parts <- lapply(names(x), function(k) {
            v <- x[[k]]
            v <- if (is.data.frame(v) || is.list(v))
              vapply(seq_len(NROW(v)), function(i)
                paste(utils::head(unlist(if (is.data.frame(v)) v[i, ] else v[[i]]), 10),
                      collapse = ","), character(1))
            else as.character(v)
            paste0(k, "=", v)
          })
          do.call(paste, c(parts, sep = "; "))
        } else if (is.matrix(x)) {
          apply(x, 1, function(r) paste(as.character(r), collapse = "; "))
        } else if (is.list(x)) {
          vapply(x, function(e)
            paste(utils::head(unlist(e), 20), collapse = "; "), character(1))
        } else {
          as.character(x)
        }
      }, error = function(e) rep(NA_character_, NROW(x)))
      # Only replace when the flattened form still has one value per row; a
      # mismatch would silently misalign the column against the rest of the
      # table, which is worse than leaving it out.
      df[[j]] <- if (length(flat) == NROW(df)) as.character(flat)
                 else rep(NA_character_, NROW(df))
    }
  }

  if (!is.null(names(df))) {
    nm <- names(df)
    bad <- is.na(iconv(nm, from = "UTF-8", to = "UTF-8"))
    if (any(bad)) {
      fixed <- iconv(nm[bad], from = "latin1", to = "UTF-8", sub = "")
      fixed[is.na(fixed) | !nzchar(fixed)] <- paste0("col_", which(bad))[is.na(fixed) | !nzchar(fixed)]
      nm[bad] <- fixed
      names(df) <- nm
    }
  }
  if (ncol(df) > 0) {
    repaired <- integer(0)
    for (j in seq_along(df)) {
      x <- .subset2(df, j)   # (df[[j]] costs a method call per column)
      if (is.character(x)) {
        bad <- !is.na(x) & !validUTF8(x)
        if (any(bad)) {
          x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8")
          df[[j]] <- x
          repaired[names(df)[j]] <- sum(bad)
        }
      } else if (is.factor(x)) {
        lv <- levels(x)
        bad <- !is.na(lv) & !validUTF8(lv)
        if (any(bad)) {
          lv[bad] <- iconv(lv[bad], from = "latin1", to = "UTF-8")
          levels(df[[j]]) <- lv
          repaired[names(df)[j]] <- sum(bad)
        }
      }
      # The column's variable label and value labels (haven's "label" and
      # "labels"): an older Stata file (version 13 and earlier) or SPSS file
      # stores them in its own encoding, haven gives them as stored, and
      # codebook_check searches them with text patterns, which stop on text
      # that is not valid UTF-8 ("input string 1 is invalid")
      lab <- attr(.subset2(df, j), "label", exact = TRUE)
      if (is.character(lab) && any(!validUTF8(lab)))
        attr(df[[j]], "label") <- .utf8_lines(lab)
      vl <- attr(.subset2(df, j), "labels", exact = TRUE)
      if (!is.null(vl)) {
        nms <- names(vl)
        bad_names <- !is.null(nms) && any(!validUTF8(nms))
        bad_codes <- is.character(vl) && any(!validUTF8(vl))
        if (bad_names || bad_codes) {
          if (bad_codes) vl[] <- .utf8_lines(unname(vl))
          if (bad_names) names(vl) <- .utf8_lines(nms)
          attr(df[[j]], "labels") <- vl
        }
      }
    }
    if (length(repaired) > 0) attr(df, "utf8_repaired") <- repaired
  }
  df
}

# A copy of a UTF-16 text file (one starting with a byte order mark) in UTF-8,
# in the session's temporary folder; any other file is returned as it is.
.utf16_as_utf8 <- function(path) {
  bom <- tryCatch(readBin(path, "raw", n = 2), error = function(e) raw(0))
  if (length(bom) < 2) return(path)
  enc <- if (identical(bom, as.raw(c(0xff, 0xfe)))) "UTF-16LE" else
    if (identical(bom, as.raw(c(0xfe, 0xff)))) "UTF-16BE" else return(path)
  raw <- readBin(path, "raw", n = file.size(path))[-(1:2)]
  txt <- tryCatch(iconv(list(raw), from = enc, to = "UTF-8")[[1]], error = function(e) NA)
  if (is.na(txt)) return(path)
  out <- tempfile(fileext = paste0(".", tools::file_ext(path)))
  writeBin(charToRaw(enc2utf8(txt)), out)
  out
}

# Whether readxl can open an old Excel .xls file without crashing R. Some .xls
# files (an old Mac Excel file, code page 10000) make readxl's xls library
# crash the whole R process (a segfault, which tryCatch() cannot catch), so
# the researcher got no report at all (Lakens/tue_datamanager_check#4, item
# 4). The file is first opened in a separate R process: its sheets are listed
# and a few rows of each read. If that process fails, the file counts as
# unreadable; otherwise it is read as before. Remembered per file for the
# session. Any file that is not .xls is TRUE.
.xls_readable_cache <- new.env(parent = emptyenv())
.xls_readable <- function(path) {
  if (length(path) != 1 || is.na(path) || !grepl("\\.xls$", path, ignore.case = TRUE) ||
      !file.exists(path) || !requireNamespace("callr", quietly = TRUE)) return(TRUE)
  key <- paste(normalizePath(path, winslash = "/", mustWork = FALSE), file.mtime(path))
  if (exists(key, envir = .xls_readable_cache, inherits = FALSE)) {
    ok <- get(key, envir = .xls_readable_cache, inherits = FALSE)
    if (inherits(ok, "metacheck_out_of_memory")) stop(ok)
    return(ok)
  }
  # (stopped before the computer runs out of memory, see .run_memory_guarded():
  # the reader holds the whole file even for 10 rows; that error is passed on)
  ok <- tryCatch(isTRUE(.run_memory_guarded(function(p) {
    for (sh in readxl::excel_sheets(p)) readxl::read_excel(p, sheet = sh, n_max = 10)
    TRUE
  }, list(p = path), what = basename(path))),
  error = function(e) if (inherits(e, "metacheck_out_of_memory")) e else FALSE)
  # (stopped for memory: remembered, so that it is not read again this session)
  assign(key, ok, envir = .xls_readable_cache)
  if (inherits(ok, "metacheck_out_of_memory")) stop(ok)
  ok
}

# The path from which readxl can read an .xlsx file without crashing R.
# readxl (1.5.0) crashes the whole R process (a memory error, which tryCatch()
# cannot catch) on a cell marked as an entry of the file's table of texts
# (t="s") that holds no value, only a formula or nothing: the LIONESS
# experiment software writes such a cell for each formula of its
# "paymentsMTurk" sheet, and PsyArXiv preprint mqyu2_v3 got no report. When a
# sheet has such cells, the file is read from a copy in the session's
# temporary folder in which they lose the mark, so they read as empty cells
# and every other cell as written. Any other file, a file that cannot be
# opened as a zip, or a session without the zip package gives the path as it
# is. Remembered per file for the session.
#
# A file with a sheet whose XML is larger than .xlsx_max_sheet_bytes() is
# split into copies with blocks of that sheet's rows (.xlsx_split_sheets(),
# which leaves out the same cells): the path is that of the first copy, which
# readxl opens as the file, and attribute "split" gives the copies, which
# .read_excel_safe() reads. A file that cannot be split is read as before.
.xlsx_safe_cache <- new.env(parent = emptyenv())
.xlsx_safe_path <- function(path) {
  if (length(path) != 1 || is.na(path) || !grepl("\\.xlsx$", path, ignore.case = TRUE) ||
      !file.exists(path)) return(path)
  key <- paste(normalizePath(path, winslash = "/", mustWork = FALSE), file.mtime(path),
               .xlsx_max_sheet_bytes())
  if (exists(key, envir = .xlsx_safe_cache, inherits = FALSE))
    return(get(key, envir = .xlsx_safe_cache, inherits = FALSE))
  out <- tryCatch({
    split <- .xlsx_split_sheets(path)
    if (is.null(split)) .xlsx_without_empty_text_cells(path)
    else structure(split$files[1], split = split)
  }, error = function(e) tryCatch(.xlsx_without_empty_text_cells(path), error = function(e) path))
  assign(key, out, envir = .xlsx_safe_cache)
  out
}

# A cell marked as an entry of the table of texts with no value: closed at
# once, or holding at most a formula (see .xlsx_safe_path()). The mark is the
# part between the two groups.
.xlsx_empty_text_cell <- paste0(
  '(<c\\b[^>]*?)\\st="s"',
  '([^>]*?(?:/>|>(?:<f\\b[^>]*/>|<f\\b[^>]*>[^<]*</f>)?</c>))')
# The same cell from its mark on: a sheet without it has no such cell. (The
# pattern above first tries every "<c" of the sheet, which took as long as
# half of reading a large file.)
.xlsx_empty_text_cell_mark <-
  '\\st="s"[^>]*?(?:/>|>(?:<f\\b[^>]*/>|<f\\b[^>]*>[^<]*</f>)?</c>)'

# A copy of an .xlsx file without the cells of .xlsx_empty_text_cell's
# pattern, or the path itself when no sheet has one.
.xlsx_without_empty_text_cells <- function(path) {
  members <- utils::unzip(path, list = TRUE)
  sheets <- members$Name[grepl("^xl/worksheets/[^/]+\\.xml$", members$Name)]
  read_member <- function(m) {
    con <- unz(path, m, "rb")
    on.exit(close(con))
    rawToChar(readBin(con, "raw", members$Length[members$Name == m]))
  }
  bad <- sheets[vapply(sheets, function(m) {
    x <- read_member(m)
    # the pattern of the whole cell only for a sheet that has the mark
    grepl(.xlsx_empty_text_cell_mark, x, perl = TRUE, useBytes = TRUE) &&
      grepl(.xlsx_empty_text_cell, x, perl = TRUE, useBytes = TRUE)
  }, logical(1))]
  if (!length(bad) || !requireNamespace("zip", quietly = TRUE)) return(path)
  dir <- tempfile("xlsx_repair_")
  utils::unzip(path, exdir = dir)
  for (m in bad) {
    f <- file.path(dir, m)
    x <- gsub(.xlsx_empty_text_cell, "\\1\\2", read_member(m), perl = TRUE,
              useBytes = TRUE)
    writeBin(charToRaw(x), f)
  }
  out <- tempfile("xlsx_repair_", fileext = ".xlsx")
  # the lightest compression: the copy is only read (see .xlsx_split_sheets())
  zip::zipr(out, list.files(dir, full.names = TRUE, all.files = TRUE, no.. = TRUE),
            compression_level = 1)
  unlink(dir, recursive = TRUE)
  out
}

# haven::read_sav() reads text in the encoding the file declares. A file made
# on Windows can hold CP1252 (Latin-1) text that is not valid in that
# encoding, and haven stops with "Unable to convert string to the requested
# encoding (invalid byte sequence)", so the file was not checked at all
# (#523, item 6). Such a file is read again as CP1252.
.read_sav_any <- function(path, ...) {
  tryCatch(haven::read_sav(path, ...), error = function(e) {
    if (!grepl("requested encoding", conditionMessage(e), fixed = TRUE)) stop(e)
    haven::read_sav(path, ..., encoding = "CP1252")
  })
}

#' Read the head of a data file regardless of format
#'
#' Reads the first `n_rows` of a tabular data file (csv/tsv/txt/dat/xlsx/xls/
#' ods/fods/sav/dta/sas7bdat/rds/rda/rdata). Delimiter and header presence are
#' auto-detected for delimited text; invalid UTF-8 triggers a latin1 retry.
#' Reading `.ods`/`.fods` needs the suggested `readODS` package; without it the
#' function returns `NULL` for those formats.
#'
#' @param path path to a data file
#' @param n_rows number of rows to read (`Inf` for all)
#' @param sheet for `.xlsx`/`.xls` only: sheet name or 1-based index to read.
#'   `NULL` (default) reads the workbook's first sheet, matching
#'   `readxl::read_excel()`'s own default.
#'
#' @returns a data.frame, or `NULL` on failure / unsupported format.
#' @export
#' @keywords internal
#' @examples
#' path <- file.path(demofile("repo"), "data", "stroop_data.csv")
#' data_read_head(path, n_rows = 3)
#
# The set of extensions handled by the switch below IS the package's definition
# of "tabular", exported through .readable_extensions / data_format(). Any new
# branch added here must be added there too, or the format will never be
# downloaded and this reader will never be reached.
data_read_head <- function(path, n_rows = 5, sheet = NULL) {
  .session_file_memo(
    "data_read_head", path,
    list(n_rows = n_rows, sheet = sheet),
    function() .data_read_head_impl(path, n_rows = n_rows, sheet = sheet),
    cache_null = FALSE
  )
}

.data_read_head_impl <- function(path, n_rows = 5, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (.is_one_line_text(path)) return(NULL)   # no table (#908)
  # a large file is read in a separate process that is stopped before the
  # computer runs out of memory (.run_memory_guarded())
  if (.memory_guard_needed(path)) return(tryCatch({
    df <- .run_memory_guarded(function(path, n_rows, sheet) metacheck::data_read_head(path, n_rows, sheet),
                              list(path = path, n_rows = n_rows, sheet = sheet),
                              what = basename(path), metacheck = TRUE)
    .load_haven_if_labelled(df)   # loaded in that process, not in this one (#883)
    df
  }, metacheck_out_of_memory = function(e) {
    .warn_out_of_memory(e)   # reported by data_check
    NULL
  }, error = function(e) {
    warning("Could not read ", basename(path), ": ", conditionMessage(e))
    NULL
  }))
  tryCatch({
    df <- switch(ext,
      csv = , txt = , tsv = , dat = , tab = , table = {
        # a UTF-16 file (E-Prime and other Windows exports) is read from a
        # UTF-8 copy: read as bytes, its first column was named "ÿþS" and
        # the table had no rows, so data_check called it empty (U217)
        path <- .utf16_as_utf8(path)
        sep <- if (ext == "tsv") "\t" else .sniff_delimiter(path)
        hdr <- .detect_header(path, sep)
        # Cheap bail-out for a non-tabular file disguised as .csv: one big field
        # (e.g. a JSON blob dumped under a single header). It yields a useless
        # 1-column "table" and there is nothing to extract. Detect it from the
        # first two lines only. See .is_single_field_blob().
        if (.is_single_field_blob(path, sep)) return(NULL)
        df <- .read_delim_fast(path, sep = sep, header = hdr, n_rows = n_rows)
        if (!hdr && !is.null(df) && ncol(df) > 0)
          names(df) <- paste0("col_", seq_len(ncol(df)))
        # Repair invalid UTF-8 before the Qualtrics detection below, whose
        # regex calls on names and head values would otherwise error/warn on a
        # Latin-1 byte in the first rows. (The repair after the switch is then
        # a no-op for this branch.)
        df <- .utf8_repair_df(df)
        # Qualtrics "use choice text" exports carry extra header rows (question
        # text, ImportId JSON) as the first data rows, which force every column
        # to character. Strip them and re-type so the rest of data_check works.
        if (!is.null(df) && data_check_is_qualtrics(df))
          df <- data_strip_qualtrics_header(df)
        # Promote a mis-placed header (banner / blank / units / repeated-label row
        # read as the header). The detector needs to SEE the row the reader took
        # as the header, so re-read the first few rows WITHOUT a header as the scan
        # window (raw_rows). Cheap: a handful of rows only.
        if (!is.null(df) && nrow(df) >= 1) {
          raw <- tryCatch(.utf8_repair_df(.read_delim_fast(
                   path, sep = sep, header = FALSE, n_rows = .header_scan_rows)),
                 error = function(e) NULL)
          if (!is.null(raw) && nrow(raw) >= 2) {
            raw_rows <- lapply(seq_len(nrow(raw)),
                               function(i) as.character(raw[i, , drop = TRUE]))
            df <- data_promote_header_row(df, raw_rows = raw_rows)$df
          }
        }
        df
      },
      xlsx = , xls = {
        if (!requireNamespace("readxl", quietly = TRUE))
          stop("The 'readxl' package is required to read Excel files.")
        if (!.xls_readable(path)) return(NULL)   # crashes the reader (see .xls_readable())
        # (.read_excel_safe(): without the cells that crash readxl, and a
        # sheet too large to read whole read in blocks of rows)
        .read_sheet_head(.read_excel_safe, path, n_rows, sheet, text_types = "text")
      },
      ods = , fods = {
        # OpenDocument spreadsheet -- LibreOffice/OpenOffice's native format, and
        # the default for anyone not using Excel. Structurally the same as .xlsx
        # (sheets of rows with a header row), so it is read by the same steps;
        # only the reader differs.
        #
        # readODS is in Suggests (not Imports): a missing package returns NULL
        # rather than stopping, so the file is reported as unreadable and the
        # rest of the run continues. (The xlsx branch stop()s because readxl is
        # reachable through the same optional-dependency policy but is far more
        # commonly installed; returning NULL here keeps .ods degradation soft.)
        if (!requireNamespace("readODS", quietly = TRUE)) return(NULL)
        # (.read_ods_safe(): a file too large to read whole read in blocks)
        .read_sheet_head(.read_ods_safe, path, n_rows, sheet, text_types = NA)
      },
      sav = , dta = , sas7bdat = , por = {
        if (!requireNamespace("haven", quietly = TRUE))
          stop("The 'haven' package is required to read SPSS/Stata/SAS files.")
        nmax <- if (is.finite(n_rows)) n_rows else Inf
        as.data.frame(switch(ext,
          sav      = .read_sav_any(path, n_max = nmax),
          dta      = haven::read_dta(path, n_max = nmax),
          sas7bdat = haven::read_sas(path, n_max = nmax),
          # SPSS portable format: an older, ASCII-transport variant of .sav.
          por      = haven::read_por(path, n_max = nmax)))
      },
      jasp = {
        # A .jasp bundles a labelled data frame (like SPSS): import_jasp() returns
        # the columns with haven-style label/labels attributes, so the rest of
        # data_check (and the CSV conversion in psychds-convert) treats it exactly
        # like a .sav. Both the old binary and modern SQLite formats are handled.
        df <- import_jasp(path)$data
        if (is.data.frame(df) && is.finite(n_rows)) .head_keep_attrs(df, n_rows) else df
      },
      omv = {
        # A .omv (jamovi) is the JASP counterpart -- import_omv() returns the same
        # labelled data frame, so it is treated exactly like a .jasp / .sav.
        df <- import_omv(path)$data
        if (is.data.frame(df) && is.finite(n_rows)) .head_keep_attrs(df, n_rows) else df
      },
      rds = if (.rds_is_workspace(path)) {
        # made with save(), not saveRDS(): readRDS() refuses it ("unknown
        # input format"), load() opens it (Lakens/tue_datamanager_check#5, item 3)
        .read_rdata_isolated(path, n_rows)
      } else {
        # R says which packages an object needs that are not installed
        # ("namespace 'X' is not available"); kept for data_check (#826)
        said <- character(0)
        obj <- withCallingHandlers(readRDS(path), warning = function(w) {
          if (grepl("is not available", conditionMessage(w), fixed = TRUE)) {
            said <<- c(said, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        })
        # isS4() first: is.data.frame() of an object of a package that is not
        # installed stops (#826)
        if (!isS4(obj) && is.data.frame(obj)) {
          obj <- .plain_s4_columns(.plain_table(obj))
          out <- .head_keep_attrs(obj, n_rows)
          attr(out, "s4_converted") <- attr(obj, "s4_converted")
          out
        } else {
          # a table inside another object (#826)
          obj <- .rds_object_table(obj, path, said)
          if (!is.null(obj)) {
            obj <- .plain_s4_columns(.plain_table(obj))
            out <- .head_keep_attrs(obj, n_rows)
            attr(out, "s4_converted") <- attr(obj, "s4_converted")
            out
          }
        }
      },
      rda = , rdata = {
        # An .RData/.rda workspace can hold arbitrary objects -- fitted models,
        # session state -- not just data frames. Restoring a model that
        # references an uninstalled package (e.g. robustlmm, effects) makes
        # load() print namespace/restore diagnostics at the C level (not
        # suppressible from R) and can crash. We read it in an isolated
        # subprocess (.read_rdata_isolated), which returns the largest data frame
        # or NULL, plus a "reusability" verdict for data_check's reporting.
        .read_rdata_isolated(path, n_rows)
      },
      NULL
    )
    .load_haven_if_labelled(df)
    df <- .utf8_repair_df(df)
    # only on a whole file: the first rows alone cannot show a column is empty
    if (is.data.frame(df) && !is.finite(n_rows)) df <- .drop_trailing_blank_cols(df)
    df
  }, metacheck_out_of_memory = function(e) {
    .warn_out_of_memory(e)   # reported by data_check (see .run_memory_guarded())
    NULL
  }, error = function(e) {
    if (grepl("time limit", conditionMessage(e), ignore.case = TRUE)) stop(e)
    warning("Could not read ", basename(path), ": ", conditionMessage(e))
    NULL
  })
}

# Loads haven in this R process when a table (or a list of tables) has a
# labelled column. Without haven's rules, vctrs refuses arithmetic on a
# labelled column ("<haven_labelled> - <haven_labelled> is not permitted",
# in .is_likert_item()) and as.character() on a labelled text column ("Can't
# convert `x` <haven_labelled> to <character>"), which stopped data_check.
# readRDS() and load() do not load haven (the PISA country codes of PsyArXiv
# preprint jev3u_v1), and neither does a table read in the separate process
# of .run_memory_guarded(), which loads haven there and not here (#883: the
# 76 MB gfs_all_countries_wave2.sav of PsyArXiv preprint cd2hn_v2).
.load_haven_if_labelled <- function(tables) {
  if (is.data.frame(tables)) tables <- list(tables)
  labelled <- vapply(tables, function(df)
    is.data.frame(df) && any(vapply(df, inherits, logical(1), "haven_labelled")),
    logical(1))
  if (any(labelled)) loadNamespace("haven")
  invisible(tables)
}

# The first `n_rows` rows of one sheet of a spreadsheet, for data_read_head().
# `read` is readxl::read_excel or readODS::read_ods, which take the same
# arguments; `text_types` is the `col_types` value with which that function
# reads every cell as text.
.read_sheet_head <- function(read, path, n_rows, sheet, text_types) {
  nmax <- if (is.finite(n_rows)) n_rows else Inf
  sheet <- sheet %||% 1L
  # Suppress the reader's per-cell type-guess warnings ("Expecting numeric ...
  # got a date"): a mixed column can emit one per row (hundreds on a wide
  # sheet). We re-classify column types ourselves via data_col_type(), so
  # the reader's guess is not relied upon.
  # .name_repair = "unique_quiet": blank/duplicate headers are still renamed
  # (...1, K...3, ...) -- we handle names ourselves -- but without printing
  # the "New names:" message on every such sheet.
  # A fixed `range=` is deliberately NOT used: it silently truncates wide
  # sheets to the named column bound (a 30-column sheet read with range
  # "A1:Z6" comes back with 26). `n_max` caps rows only, which is what we want.
  df <- suppressWarnings(as.data.frame(
    read(path, sheet = sheet, n_max = nmax, .name_repair = "unique_quiet")))
  if (!is.null(df) && data_check_is_qualtrics(df))
    df <- data_strip_qualtrics_header(df)
  if (is.null(df) || ncol(df) <= 1) return(df)
  # A mis-placed header (banner / blank / units / repeated-label row above the
  # real header). Read the first few rows WITHOUT a header (col_names = FALSE)
  # as the scan window so the detector sees the row the reader swallowed as
  # the header, then RE-READ the sheet with skip = k so the reader re-infers
  # column types natively rather than coercing character back to numeric.
  # Falls back to in-memory promotion if the re-read fails.
  raw <- tryCatch(.utf8_repair_df(as.data.frame(suppressWarnings(
           read(path, sheet = sheet, col_names = FALSE, n_max = .header_scan_rows,
                col_types = text_types, .name_repair = "minimal")))),
         error = function(e) NULL)
  # kept, so that data_validate's check of the header does not read them again
  if (!is.null(raw)) .file_scan_put(path, sheet, raw)
  if (is.null(raw) || nrow(raw) < 2) return(df)
  raw_rows <- lapply(seq_len(nrow(raw)),
                     function(i) as.character(raw[i, , drop = TRUE]))
  prom <- data_promote_header_row(df, raw_rows = raw_rows)
  if (prom$promoted == 0L) return(df)
  k <- prom$promoted
  # Names put together from two rows (a group label before a repeated name),
  # or rows of labels between the header and the data: read from the first
  # row of data, without a header, and give the columns those names. When the
  # reader returns another number of columns, the table repaired in memory is
  # used.
  if (isTRUE(prom$composed) || prom$below > 0L) {
    skip <- k + 1L + prom$below
    reread <- tryCatch(suppressWarnings(as.data.frame(
      read(path, sheet = sheet, skip = skip, col_names = FALSE,
           n_max = if (is.finite(nmax)) nmax else Inf,
           .name_repair = "unique_quiet"))),
      error = function(e) NULL)
    if (is.null(reread) || ncol(reread) != ncol(prom$df)) return(prom$df)
    names(reread) <- names(prom$df)
    return(reread)
  }
  reread <- tryCatch(suppressWarnings(as.data.frame(
    read(path, sheet = sheet, skip = k,
         n_max = if (is.finite(nmax)) nmax + k else Inf,
         .name_repair = "unique_quiet"))),
    error = function(e) NULL)
  if (!is.null(reread) && ncol(reread) > 0) reread else prom$df
}

# Whether an .rds file is really an R workspace, made with save() rather than
# saveRDS(): after decompressing (gzfile() also reads bzip2, xz and
# uncompressed files) it starts with "RDX" or "RDA" and a format version,
# where a saveRDS() file starts with "X\n" or "A\n"
# (Lakens/tue_datamanager_check#5, item 3).
.rds_is_workspace <- function(path) {
  magic <- tryCatch({
    con <- gzfile(path, "rb")
    on.exit(close(con))
    readBin(con, "raw", 4)
  }, error = function(e) raw(0))
  length(magic) == 4 && grepl("^RD[XAB][23]$", rawToChar(magic))
}

# A table from an .rds or .RData file as a plain data frame. These files can
# hold a table made by any R package, with that package's classes and objects
# still attached, and R functions that data_check uses later act on those
# classes: a column marked "matrix" that is a plain row of numbers made
# unique() stop in data_is_manifest() (loo's model comparison, PsyArXiv
# nm3wd_v1); a data.table date column ("IDate") stored as decimal numbers made
# the report's preview stop (v2x3b_v4); a marginaleffects table carrying its
# fitted brms model made the preview need the rstan package (c3skb_v4). The
# table keeps its columns, their names and its row names, and nothing else
# but metacheck's own note "s4_converted". Each column goes through
# .plain_column().
.plain_table <- function(df) {
  if (!is.data.frame(df)) return(df)
  # .subset2() and attr() run no method of the table's own class
  cols <- lapply(seq_along(names(df)), function(j) .plain_column(.subset2(df, j)))
  out <- structure(cols, names = names(df), row.names = attr(df, "row.names"),
                   class = "data.frame")
  attr(out, "s4_converted") <- attr(df, "s4_converted", exact = TRUE)
  out
}

# The classes of a column that data_check reads as they are: base R's
# factors, dates and times, and haven's labelled values (with the classes
# these build on).
.plain_column_classes <- c(
  "factor", "ordered", "Date", "POSIXct", "POSIXt", "difftime", "hms",
  "haven_labelled", "haven_labelled_spss", "labelled", "vctrs_vctr",
  "double", "integer", "character", "logical", "numeric")

# A column of a table from an .rds or .RData file, as values data_check can
# read (see .plain_table()). A column without a class, or with only classes of
# .plain_column_classes, is kept as it is, and so is a column of a formal (S4)
# class, which .plain_s4_columns() handles. A date or time of another
# package's class becomes R's own (data.table's IDate a Date), a table inside
# a column becomes a plain table, bit64's large whole numbers become numbers
# when bit64 is installed, and any other column becomes its plain values: a
# number, text or list, a matrix only when it has a matrix's dimensions. A
# column's label is kept.
.plain_column <- function(x) {
  cl <- oldClass(x)
  if (is.null(cl) || isS4(x) || all(cl %in% .plain_column_classes)) return(x)
  label <- attr(x, "label", exact = TRUE)
  v <- if (is.data.frame(x)) {
    .plain_table(x)
  } else if (inherits(x, "integer64")) {
    # its values are stored as the bits of a whole number, which read as
    # other numbers without bit64; left as it is when bit64 is not installed
    if (!requireNamespace("bit64", quietly = TRUE)) return(x)
    as.double(x)
  } else if (inherits(x, "POSIXlt")) {
    as.POSIXct(x)
  } else if (inherits(x, "POSIXct")) {
    structure(as.double(unclass(x)), class = c("POSIXct", "POSIXt"),
              tzone = attr(x, "tzone", exact = TRUE))
  } else if (inherits(x, "Date")) {
    structure(as.double(unclass(x)), class = "Date")
  } else if (is.factor(x)) {
    structure(as.integer(unclass(x)), levels = attr(x, "levels", exact = TRUE),
              class = if (inherits(x, "ordered")) c("ordered", "factor") else "factor")
  } else {
    p <- unclass(x)
    d <- attr(p, "dim", exact = TRUE)
    dn <- attr(p, "dimnames", exact = TRUE)
    attributes(p) <- NULL
    if (length(d) == 2) { dim(p) <- d; dimnames(p) <- dn }
    p
  }
  if (!is.null(label)) attr(v, "label") <- label
  v
}

# A column of values of a formal (S4) class, such as lubridate's periods and
# durations, cannot be used without the package that defines the class: R
# loads the file, but head() and every later step stop with "unable to load
# required package". Each such column is replaced by its plain stored values,
# and recorded in the attribute "s4_converted" (column -> "Period, from the R
# package lubridate") so data_check can warn: the file cannot be read without
# that package (Lakens/tue_datamanager_check#4, item 8a). The same steps run
# in the separate R process of .read_rdata_isolated().
.plain_s4_columns <- function(df) {
  conv <- character(0)
  for (j in seq_along(df)) {
    x <- df[[j]]
    if (!isS4(x)) next
    cl <- attr(x, "class")
    v <- unclass(x)
    attributes(v) <- NULL
    if (!is.atomic(v) || length(v) != nrow(df)) v <- rep(NA, nrow(df))
    df[[j]] <- v
    conv[names(df)[j]] <- paste0(cl[[1]], ", from the R package ",
                                 attr(cl, "package") %||% "that defines it")
  }
  if (length(conv)) attr(df, "s4_converted") <- conv
  df
}

# The tables inside an R object that is not itself a data frame (#826): a
# list of tables, or an object made by an R package, such as phyloseq's,
# which keeps a table of samples (a data frame) and a table of counts (a
# matrix) in its slots. Such a file gave no table, and data_check said
# nothing about it. When the object's package is not installed, R stops on
# nearly everything done with it ("unable to load required package
# 'phyloseq'", also is.data.frame() and length()), and prints "Failed with
# error" on the screen. R's own basic functions (typeof(), attr(),
# attributes(), .subset2(), and `attributes<-`) run no code of the object's
# class, so the object is gone through with these only: an object of a formal
# (S4) class keeps its slots as attributes, a list its elements.
#
# A table is a list with row names and names (a data frame, also one of a
# formal class built on a data frame), or a matrix of numbers, text or
# logical values. The search does not go into a table, nor into a fitted
# model (an object with a model call, or of a class of .r_model_classes): the
# table of a model holds only the variables of that model, often changed,
# and a file holding only a model is not shared data (data_check advises
# sharing the data instead). Environments, functions and calls are left out.
# It stops after `max_nodes` parts or `max_depth` levels. `top` is the level
# of the objects the file itself holds: 0 for the object of an .rds file, 1
# for the objects of a workspace, which is given as a list of them.
#
# Returns list(tables, classes, models): `tables` the tables found, best first (a
# data frame before a matrix, one the file holds itself before one inside
# another object, then the one with the most cells, then by `where`; of a
# workspace's tables the largest is read, DC-8), each
# list(value, where, kind, depth, rows, cols);
# `classes` each class met, list(class, package, where), the outer object
# first; `models` each fitted model met, list(where, depth). `where` says where in the object a part is: "@sam_data" for a slot,
# "$trials" for an element of a list, "[[2]]" for one without a name, after
# `where` of the object itself.
#
# It uses no other function of metacheck, so that .read_rdata_isolated()
# can run it in its separate R process without loading metacheck.
.r_object_tables <- function(obj, where = "", top = 0L, max_nodes = 10000L,
                             max_depth = 8L) {
  model_classes <- c("lm", "glm", "mlm", "merMod", "lmerMod", "glmerMod", "nlmerMod",
                     "brmsfit", "stanfit", "stanreg", "gam", "lavaan", "rfsrc",
                     "randomForest", "train", "nls", "coxph", "survreg", "MCMCglmm",
                     "glmmTMB", "betareg", "polr", "clm", "clmm", "htest", "aov",
                     "Arima", "mira", "mipo")
  tables <- list()
  classes <- list()
  models <- list()
  n <- 0L
  visit <- function(x, where, depth) {
    n <<- n + 1L
    if (n > max_nodes || depth > max_depth) return(invisible(NULL))
    tp <- typeof(x)
    if (tp %in% c("NULL", "environment", "closure", "builtin", "special", "symbol",
                  "language", "expression", "externalptr", "weakref", "bytecode",
                  "promise", "char", "..."))
      return(invisible(NULL))
    cl <- attr(x, "class", exact = TRUE)
    if (!is.null(cl)) {
      pkg <- attr(cl, "package", exact = TRUE)
      classes[[length(classes) + 1L]] <<- list(
        class = as.character(cl)[1], package = if (is.null(pkg)) NA_character_ else pkg,
        where = where)
    }
    att <- attributes(x)
    # a fitted model: its class, or a model call in a slot or an element
    calls <- att[tolower(names(att)) == "call"]
    if (tp == "list" && !is.null(att[["names"]])) {
      k <- which(tolower(att[["names"]]) == "call")
      if (length(k)) calls <- c(calls, list(.subset2(x, k[1])))
    }
    if (any(as.character(cl) %in% model_classes) || any(vapply(calls, is.call, logical(1)))) {
      models[[length(models) + 1L]] <<- list(where = where, depth = depth)
      return(invisible(NULL))
    }
    d <- att[["dim"]]
    if (tp == "list" && !is.null(att[["row.names"]]) && !is.null(att[["names"]]) && length(d) != 2L) {
      if (length(att[["row.names"]]) > 0 && length(att[["names"]]) > 0)
        tables[[length(tables) + 1L]] <<- list(
          value = x, where = where, kind = "data frame", depth = depth,
          rows = length(att[["row.names"]]), cols = length(att[["names"]]))
      return(invisible(NULL))
    }
    if (tp %in% c("logical", "integer", "double", "character") && length(d) == 2L) {
      if (all(d > 0))
        tables[[length(tables) + 1L]] <<- list(
          value = x, where = where, kind = "matrix", depth = depth,
          rows = d[1], cols = d[2])
      return(invisible(NULL))
    }
    if (isS4(x)) {
      # the slots (the attributes but the class)
      for (s in setdiff(names(att), "class"))
        visit(att[[s]], paste0(where, "@", s), depth + 1L)
    }
    if (tp == "list") {
      # without its attributes: length() of an object of a package that is not
      # installed stops
      y <- x
      attributes(y) <- NULL
      nm <- att[["names"]]
      for (j in seq_along(y)) {
        part <- if (!is.null(nm) && !is.na(nm[j]) && nzchar(nm[j])) paste0("$", nm[j])
                else paste0("[[", j, "]]")
        visit(y[[j]], paste0(where, part), depth + 1L)
      }
    }
    invisible(NULL)
  }
  visit(obj, where, 0L)
  if (length(tables)) {
    key <- order(vapply(tables, function(t) t$kind != "data frame", logical(1)),
                 vapply(tables, function(t) t$depth > top, logical(1)),
                 -vapply(tables, function(t) as.numeric(t$rows) * t$cols, numeric(1)),
                 vapply(tables, function(t) t$where, character(1)))
    tables <- tables[key]
  }
  list(tables = tables, classes = classes, models = models)
}

# One table found by .r_object_tables() as a plain data frame, made with R's
# basic functions only (see there): a data frame keeps its columns, names
# and row names; a matrix becomes a data frame of its columns, with its
# column names (V1, V2, ... when it has none) and row names. A column of
# another length than the table's rows is left out. NULL when nothing is
# left. Like .r_object_tables(), it uses no other function of metacheck.
.r_object_table <- function(found) {
  x <- found$value
  att <- attributes(x)
  if (found$kind == "matrix") {
    m <- x
    attributes(m) <- NULL
    dim(m) <- att[["dim"]]
    if (!is.null(att[["dimnames"]])) dimnames(m) <- att[["dimnames"]]
    return(as.data.frame(m, stringsAsFactors = FALSE))
  }
  y <- x
  attributes(y) <- NULL
  nr <- length(att[["row.names"]])
  # NROW() of a column of a formal class whose package is not installed stops
  # (Lakens/tue_datamanager_check#4, item 8a), so its rows are counted from
  # what is stored
  rows <- function(v) {
    if (!isS4(v)) return(NROW(v))
    a <- attributes(v)
    if (!is.null(a[["dim"]])) return(a[["dim"]][[1]])
    if (!is.null(a[["row.names"]])) return(length(a[["row.names"]]))
    attributes(v) <- NULL
    length(v)
  }
  keep <- vapply(y, function(v) rows(v) == nr, logical(1))
  if (!any(keep)) return(NULL)
  nm <- att[["names"]][keep]
  nm[is.na(nm) | !nzchar(nm)] <- paste0("V", which(keep))[is.na(nm) | !nzchar(nm)]
  structure(y[keep], names = nm, row.names = att[["row.names"]], class = "data.frame")
}

# What data_check needs to know about the R object of an .rds or .RData file
# that is not a data frame (#826, #843), kept for the file with
# .file_facts_put(path, "r_object", ...): the class of an .rds file's object
# and its package (`class`, `package`; NA for a workspace, and for an object
# without a class, such as a plain list), where the table that was read lies in it
# (`where`, NA when none was found; the object's name first in a workspace),
# how many tables were found (`n_tables`),
# and the R packages the object needs that are not installed (`missing`):
# those of its classes, and those R named while reading the file ("namespace
# 'glmmTMB' is not available and has been replaced by .GlobalEnv").
.r_object_info <- function(found, warnings = character(0), chosen = NULL, workspace = FALSE) {
  # the class of the object itself (an .rds file's), when it has one
  root <- Filter(function(k) identical(k$where, ""), found$classes)
  outer <- if (length(root) && !workspace) root[[1]]
           else list(class = NA_character_, package = NA_character_)
  pkgs <- vapply(found$classes, function(k) k$package, character(1))
  pkgs <- c(pkgs, regmatches(warnings, regexpr("(?<=namespace .)[A-Za-z0-9.]+(?=. is not available)",
                                               warnings, perl = TRUE)))
  pkgs <- unique(pkgs[!is.na(pkgs) & !pkgs %in% c("base", "methods", ".GlobalEnv", "")])
  missing <- pkgs[!nzchar(vapply(pkgs, function(p) system.file(package = p), character(1)))]
  # `inside`: the table read is not a data frame the file holds as it is (an
  # .rds file's object that is not a data frame, or a table inside an object
  # of a workspace, or a matrix), which data_check says
  inside <- !is.null(chosen) && (!workspace || chosen$kind == "matrix" || chosen$depth > 1L)
  list(class = outer$class, package = outer$package,
       where = if (is.null(chosen)) NA_character_ else sub("^\\$", "", chosen$where),
       kind = if (is.null(chosen)) NA_character_ else chosen$kind,
       n_tables = length(found$tables), missing = missing, inside = inside,
       workspace = workspace)
}

# The table of an .rds file whose object is not a data frame (#826): the
# best table inside it (.r_object_tables()), or NULL; what was found is kept
# for data_check with .file_facts_put(path, "r_object", ...).
.rds_object_table <- function(obj, path, warnings = character(0)) {
  found <- .r_object_tables(obj)
  chosen <- NULL
  df <- NULL
  for (t in found$tables) {
    df <- .r_object_table(t)
    if (!is.null(df)) { chosen <- t; break }
  }
  .file_facts_put(path, "r_object", .r_object_info(found, warnings, chosen))
  df
}

# The first n rows of a data frame with each column's attributes kept (all but
# its names and dimensions): head() drops the label of unclassed and factor
# columns, and a haven_labelled column keeps its labels only when vctrs is
# loaded, so variable labels from .rds/.RData files depended on the session
# (U61). A tibble kept them all, but a table from an .rds file is now a plain
# data frame (.plain_table()), and SPSS's codes for missing values
# ("na_values", "na_range") are read from these attributes.
.head_keep_attrs <- function(df, n) {
  out <- utils::head(df, n)
  for (j in seq_along(df)) {
    for (a in setdiff(names(attributes(df[[j]])), c("names", "dim", "dimnames"))) {
      v <- attr(df[[j]], a, exact = TRUE)
      # an attribute R checks against the values (a time series' "tsp") may
      # not fit the first rows: it is left out
      if (is.null(attr(out[[j]], a, exact = TRUE)))
        try(attr(out[[j]], a) <- v, silent = TRUE)
    }
  }
  out
}

# The sheets of a spreadsheet (.xlsx, .xls, .ods, .fods), or NULL for any other
# file, one that cannot be read, or an .xls that crashes the reader (see
# .xls_readable()).
.data_file_sheets <- function(path) {
  ext <- tolower(tools::file_ext(path))
  tryCatch(
    if (ext %in% c("xlsx", "xls")) {
      if (.xls_readable(path)) .excel_sheets_safe(path)
    } else if (ext %in% c("ods", "fods") && requireNamespace("readODS", quietly = TRUE)) {
      .ods_sheets_safe(path)
    },
    metacheck_out_of_memory = function(e) {
      .warn_out_of_memory(e)
      NULL
    },
    error = function(e) NULL)
}

# Whether a sheet's name says it holds notes or a codebook rather than data.
.sheet_is_notes <- function(sheet) {
  grepl("^(read ?me|notes?|legend|info(rmation)?|meta ?data|about|description|code ?book|(data )?dictionary)$",
        trimws(tolower(sheet)))
}

# Read an .RData/.rda workspace in an ISOLATED subprocess and return its
# largest data frame (head of `n_rows`), or NULL. Isolation is essential: restoring
# model/session objects that reference uninstalled packages prints C-level
# diagnostics and can crash the process -- none of which must reach the caller.
# A NULL return means the workspace holds no reusable tabular data (only models
# / session objects, or it could not be restored at all); data_check turns that
# into a sharing recommendation.
.read_rdata_isolated <- function(path, n_rows = 5) {
  out_rds <- tempfile(fileext = ".rds")
  on.exit(unlink(out_rds), add = TRUE)
  nmax <- if (is.finite(n_rows)) n_rows else Inf

  # The child loads the workspace with its message stream sunk to null, then
  # writes the best table (or NULL) and what was found to out_rds. It never
  # errors to the parent, so a model-heavy or broken workspace cannot make
  # noise or crash. The tables are looked for in every object of the
  # workspace with .r_object_tables() (#826): of a data table and a two-row
  # codebook the table with the most cells is read (DC-8), and a table inside
  # another object (a list, an object of a package) when the workspace holds
  # no data frame itself. Those two functions are written into the script,
  # because metacheck is not loaded there.
  # They are put before the text that sprintf() fills in, not into it: it
  # stops when that text is longer than 8,192 bytes, which it was when covr
  # had added its counts to the functions.
  code <- function(f) paste(deparse(f), collapse = "\n")
  functions <- paste("find_tables <-", code(.r_object_tables), "\none_table <-", code(.r_object_table))
  script <- paste(functions, sprintf(paste(
    "con <- file(nullfile(), open='wt'); sink(con, type='message')",
    "e <- new.env()",
    "ok <- tryCatch({ load(%s, envir = e); TRUE }, error = function(x) FALSE)",
    "sink(type='message'); close(con)",
    "df <- NULL; found <- list(tables = list(), classes = list()); chosen <- NULL",
    "if (ok) { objs <- as.list(e); objs <- objs[order(names(objs))]",
    "  found <- tryCatch(find_tables(objs, top = 1L), error = function(x) found)",
    "  for (t in found$tables) { d <- tryCatch(one_table(t), error = function(x) NULL)",
    "    if (!is.null(d)) { chosen <- t; break } }",
    "  if (!is.null(chosen)) { conv <- character(0)",
    # a column of a formal (S4) class: its plain values (see .plain_s4_columns())
    "    for (j in seq_along(d)) if (isS4(d[[j]])) { cl <- attr(d[[j]], 'class')",
    "      v <- unclass(d[[j]]); attributes(v) <- NULL",
    "      if (!is.atomic(v) || length(v) != nrow(d)) v <- rep(NA, nrow(d))",
    "      d[[j]] <- v; p <- attr(cl, 'package'); if (is.null(p)) p <- 'that defines it'",
    "      conv[names(d)[j]] <- paste0(cl[[1]], ', from the R package ', p) }",
    "    n <- %s",
    "    df <- if (is.finite(n)) utils::head(d, n) else d",
    # each column's attributes, as .head_keep_attrs() keeps them
    "    for (j in seq_along(d)) for (a in setdiff(names(attributes(d[[j]])), c('names', 'dim', 'dimnames'))) {",
    "      v <- attr(d[[j]], a, exact = TRUE)",
    "      if (is.null(attr(df[[j]], a, exact = TRUE))) try(attr(df[[j]], a) <- v, silent = TRUE) }",
    "    if (length(conv)) attr(df, 's4_converted') <- conv } }",
    # what was found, without the tables themselves
    "info <- list(n_tables = length(found$tables), classes = found$classes,",
    "  chosen = if (!is.null(chosen)) chosen[c('where', 'kind', 'depth')])",
    # not compressed: the file is read back at once and then removed, and
    # compressing a table of 160,000 rows took 3 to 4 of the 7 seconds
    "saveRDS(list(df = df, info = info), %s, compress = FALSE)",
    sep = "\n"),
    deparse(path), if (is.finite(nmax)) nmax else "Inf", deparse(out_rds)), sep = "\n")

  # in a separate process that is stopped before the computer runs out of
  # memory (.run_memory_guarded()), whatever the file's size: restoring a
  # workspace can crash R. (It was given 60 seconds, after which the file
  # counted as unreadable.)
  tryCatch(
    .run_memory_guarded(function(script) {
      eval(parse(text = script), envir = new.env())
      TRUE
    }, list(script = script), what = basename(path)),
    error = function(e) if (inherits(e, "metacheck_out_of_memory")) stop(e))

  if (!file.exists(out_rds)) return(NULL)
  res <- tryCatch(readRDS(out_rds), error = function(e) NULL)
  if (is.null(res)) return(NULL)
  # what was found, for data_check (#826)
  info <- res$info
  .file_facts_put(path, "r_object", .r_object_info(
    list(tables = vector("list", info$n_tables %||% 0L), classes = info$classes %||% list()),
    chosen = info$chosen, workspace = TRUE))
  # The table as a plain data frame (see .plain_table()): as.data.frame() in
  # the separate process keeps what another package attached to it
  tryCatch(.plain_table(res$df), error = function(e) NULL)
}

# Path to the Rscript executable of the current R installation.
rscript_path <- function() {
  file.path(R.home("bin"),
            if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
}

