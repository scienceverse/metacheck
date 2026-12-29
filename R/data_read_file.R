# Reading a data file once, with all its sheets.
#
# data_check reads each data file with .data_read_file(): the tables of all
# its sheets in one call. What else the reading learns about the file is kept
# for the session, so that later checks do not read the file again:
#   * the first rows of a sheet as text (.read_sheet_head() reads them to find
#     a misplaced header), which data_validate's check of the header
#     (.dv_spreadsheet_offset_header()) used to read again;
#   * the colour, merged cells and empty rows and columns of a large .xlsx
#     sheet, found while the sheet is split into blocks (.xlsx_split_sheets()),
#     which data_validate (.dv_excel_inspect()) used to find by going through
#     the sheet's XML a second time.
# A file of .memory_guard_bytes() or more is read in a separate R process
# that is stopped before the computer runs out of memory
# (.run_memory_guarded()); what that process learnt is sent back with the
# tables and kept here as well.

.file_read_cache <- new.env(parent = emptyenv())

# The key of a file in the cache: its path and when it last changed.
.file_key <- function(path) {
  paste(normalizePath(path, winslash = "/", mustWork = FALSE), file.mtime(path))
}

.file_cache_entry <- function(path) {
  key <- .file_key(path)
  if (exists(key, envir = .file_read_cache, inherits = FALSE))
    get(key, envir = .file_read_cache, inherits = FALSE)
  else list(scan = list(), facts = list())
}

.file_cache_set <- function(path, entry) assign(.file_key(path), entry, envir = .file_read_cache)

# The first rows of sheet `sheet` (a name, or 1 for the first) as text, read
# by .read_sheet_head(), or NULL.
.file_scan_put <- function(path, sheet, raw) {
  e <- .file_cache_entry(path)
  e$scan[[as.character(sheet)]] <- raw
  .file_cache_set(path, e)
}
.file_scan_get <- function(path, sheet = 1L) .file_cache_entry(path)$scan[[as.character(sheet)]]

# The findings of .xlsx_inspect_sheet() for sheet `name`, or NULL.
.file_facts_put <- function(path, name, facts) {
  e <- .file_cache_entry(path)
  e$facts[[name]] <- facts
  .file_cache_set(path, e)
}
.file_facts_get <- function(path, name) .file_cache_entry(path)$facts[[name]]

# The tables of a data file, all its sheets read once: a list with `tables`
# (the table of each sheet, or the file's one table, NULL when it cannot be
# read), `sheets` (the names of the sheets of a spreadsheet with two or more;
# else NULL) and `cache` (what is kept for the file, see above). The sheets
# are looked for only when the first table could be read, as data_check did.
.data_read_file <- function(path) {
  # (looked at here, before a large file is given to a separate process; #908)
  if (.is_one_line_text(path)) return(list(tables = list(NULL), sheets = NULL, cache = NULL))
  if (.memory_guard_needed(path)) {
    out <- tryCatch(
      # (getFromNamespace(), not `:::`, which R CMD check notes in a package's own code)
      .run_memory_guarded(function(path) utils::getFromNamespace(".data_read_file", "metacheck")(path),
                          list(path = path), what = basename(path), metacheck = TRUE),
      metacheck_out_of_memory = function(e) {
        .warn_out_of_memory(e)   # reported by data_check
        NULL
      },
      error = function(e) {
        warning("Could not read ", basename(path), ": ", conditionMessage(e))
        NULL
      })
    if (is.null(out)) return(list(tables = list(NULL), sheets = NULL, cache = NULL))
    .load_haven_if_labelled(out$tables)   # loaded in that process, not in this one (#883)
    if (!is.null(out$cache)) .file_cache_set(path, out$cache)
    return(out)
  }
  first <- data_read_head(path, n_rows = Inf)
  sheets <- if (!is.null(first) && ncol(first) > 0) .data_file_sheets(path)
  tables <- list(first)
  if (length(sheets) >= 2)
    tables <- c(tables, lapply(sheets[-1], function(sh)
      tryCatch(data_read_head(path, n_rows = Inf, sheet = sh), error = function(e) NULL)))
  list(tables = tables, sheets = if (length(sheets) >= 2) sheets,
       cache = .file_cache_entry(path))
}
