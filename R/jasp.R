# Read JASP (.jasp) data archives -------------------------------------------
#
# A .jasp file is a ZIP archive bundling a dataset, its variable metadata, the
# analyses that were run, and cached results. metacheck reads the DATA and the
# variable metadata (measurement level + value labels) so a .jasp can serve as
# both a data source and its own codebook — exactly as an SPSS .sav does.
#
# Two on-disk formats exist and both are handled:
#   * BINARY (JASP <= ~0.16): entries metadata.json + xdata.json + data.bin.
#     data.bin is COLUMN-MAJOR; each cell is a little-endian double (8 bytes) when
#     the column's measureType is "Continuous", else an int32 (4 bytes). Column
#     order/type come from metadata.json$dataSet$fields; value labels from
#     xdata.json; missing = NaN (double) / -2147483648 (int32).
#   * SQLITE (JASP >= ~0.17): a single entry internal.sqlite (a SQLite database).
#     Table `Columns` holds name/type/order; a `DataSet_<n>` table holds the
#     values as paired `Column_<id>_DBL`/`Column_<id>_INT` fields; `Labels` maps
#     integer codes to label strings. For ordinal and nominal columns the _INT
#     field holds JASP's internal label key, NOT the value in the data: the
#     value itself is in _DBL (numbers) and in Labels.originalValueJson.
#
# The reader returns columns as their raw values with haven-style attributes
# attached — attr(col, "label") = variable label, attr(col, "labels") = a named
# vector (names = label strings, values = numeric codes) — so the SAME codebook
# extractor used for haven/.sav data (`.extract_haven_labels`) consumes a .jasp
# with no special-casing.
#
# Layout verified against the JASP source: JASPImporter (tag v0.8.3.1) for the
# binary loop and CommonData/databaseinterface.cpp for the SQLite schema.
#
# This file also provides export_jasp_html(), which is unrelated to reading
# data: it re-exports the archive's OWN rendered index.html (JASP's output
# view, tables and plots) as one portable, image-inlined HTML file.

.JASP_INT_MIN <- -2147483648    # JASP's integer missing-value sentinel

#' Read a JASP (.jasp) file
#'
#' Extracts the dataset, its variable metadata (measurement level, value labels)
#' and the list of analyses stored in a `.jasp` archive. Handles both the legacy
#' binary format and the modern embedded-SQLite format.
#'
#' @param path path to a `.jasp` file
#'
#' @returns a list with `data` (a data.frame; labelled columns carry haven-style
#'   `label`/`labels` attributes), `columns` (a data.frame of `name` and `type`),
#'   `analyses` (the parsed `analyses.json`, or `NULL`), `format`
#'   (`"binary"` or `"sqlite"`), and `data_file_path` (the original source path
#'   recorded in the archive, or `NA`).
#' @export
#' @examples
#' jasp <- system.file("extdata", "sample.jasp", package = "metacheck")
#' res <- import_jasp(jasp)
#' head(res$data)
import_jasp <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path)
  if (!grepl("\\.jasp$", path, ignore.case = TRUE))
    stop("Not a .jasp file: ", path)
  tmp <- tempfile("jasp_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  # unzip() on a non-zip file raises a WARNING ("error 1 in extracting from zip
  # file"), not an error, and still returns NULL/character(0) — so both
  # conditions are caught here and folded into the same empty-result path,
  # letting the stop() below (a real error) be the one condition import_jasp()
  # actually signals to the caller.
  files <- withCallingHandlers(
    tryCatch(utils::unzip(path, exdir = tmp), error = function(e) character(0)),
    warning = function(w) invokeRestart("muffleWarning"))
  if (!length(files)) stop("Could not open '", basename(path), "' as a .jasp (zip) archive.")
  base <- basename(files)

  analyses <- NULL
  aj <- files[base == "analyses.json"]
  if (length(aj))
    analyses <- tryCatch(.read_archive_json(aj[[1]], simplifyVector = FALSE),
                         error = function(e) NULL)

  out <- if (any(base == "internal.sqlite"))
    .read_jasp_sqlite(files[base == "internal.sqlite"][[1]])
  else if (any(base == "data.bin"))
    .read_jasp_binary(files)
  else
    stop("Unrecognised .jasp: no 'data.bin' or 'internal.sqlite' entry in ",
         basename(path), ".")

  out$analyses <- analyses
  out
}

# ── Legacy binary format ─────────────────────────────────────────────────────
# A column read short of the row count (a truncated data.bin) is padded with
# missing values: as.data.frame() stopped on columns of different lengths (U145).
.pad_to <- function(v, n) if (length(v) < n) c(v, rep(NA, n - length(v))) else v

# A JSON file of a JASP or jamovi archive (a path or a connection), parsed.
# Both programs write UTF-8, but JASP can cut a long text in the middle of a
# character (a Polish label ending in the first byte of a two-byte letter),
# and jsonlite then refuses the whole file, so that none of its data could be
# read. Bytes that are not valid UTF-8 are dropped first.
.read_archive_json <- function(x, ...) {
  txt <- readLines(x, warn = FALSE, encoding = "UTF-8")
  bad <- !validUTF8(txt)
  if (any(bad)) txt[bad] <- iconv(txt[bad], "UTF-8", "UTF-8", sub = "")
  jsonlite::fromJSON(paste(txt, collapse = "\n"), ...)
}

.read_jasp_binary <- function(files) {
  base <- basename(files)
  meta <- .read_archive_json(files[base == "metadata.json"][[1]],
                             simplifyVector = FALSE)
  xdat <- if (any(base == "xdata.json"))
    .read_archive_json(files[base == "xdata.json"][[1]], simplifyVector = FALSE) else list()
  ds     <- meta$dataSet
  fields <- ds$fields
  nrow   <- ds$rowCount
  con <- file(files[base == "data.bin"][[1]], "rb")
  on.exit(close(con), add = TRUE)

  cols <- vector("list", length(fields))
  cmeta <- vector("list", length(fields))
  for (j in seq_along(fields)) {
    f  <- fields[[j]]
    mt <- f$measureType %||% "Nominal"
    is_scale <- identical(mt, "Continuous")
    if (is_scale) {
      v <- .pad_to(readBin(con, "double", n = nrow, size = 8, endian = "little"), nrow)
      v[is.nan(v)] <- NA
    } else {
      v <- .pad_to(readBin(con, "integer", n = nrow, size = 4, endian = "little"), nrow)
      v[v == .JASP_INT_MIN] <- NA
      labs <- .jasp_binary_labels(f, xdat)          # named vec: names=label, val=code
      if (length(labs)) attr(v, "labels") <- labs
    }
    if (!is.null(f$title) && nzchar(f$title) && !identical(f$title, f$name))
      attr(v, "label") <- as.character(f$title)
    cols[[j]]  <- v
    cmeta[[j]] <- data.frame(name = f$name, type = mt, stringsAsFactors = FALSE)
  }
  df <- stats::setNames(as.data.frame(cols, stringsAsFactors = FALSE),
                        vapply(fields, function(f) f$name, character(1)))
  # as.data.frame drops per-column attributes; re-attach them.
  for (j in seq_along(cols)) {
    if (!is.null(attr(cols[[j]], "labels"))) attr(df[[j]], "labels") <- attr(cols[[j]], "labels")
    if (!is.null(attr(cols[[j]], "label", exact = TRUE)))  attr(df[[j]], "label")  <- attr(cols[[j]], "label", exact = TRUE)
  }
  list(data = df, columns = do.call(rbind, cmeta), format = "binary",
       data_file_path = meta$dataFilePath %||% NA_character_)
}

# Value labels for one binary-format field, as a haven-style named vector
# (names = label strings, values = integer codes). Reads the field's own
# `labels`, falling back to xdata.json[name]$labels. Each label entry is
# [code, "label", filterAllows].
.jasp_binary_labels <- function(field, xdat) {
  lst <- field$labels
  if (is.null(lst) || !length(lst)) {
    x <- xdat[[field$name]]
    lst <- if (!is.null(x)) x$labels else NULL
  }
  if (is.null(lst) || !length(lst)) return(numeric(0))
  codes <- suppressWarnings(as.numeric(vapply(lst, function(l) as.character(l[[1]]), character(1))))
  labs  <- vapply(lst, function(l) as.character(l[[2]]), character(1))
  keep  <- !is.na(codes) & nzchar(labs)
  if (!any(keep)) return(numeric(0))
  stats::setNames(codes[keep], labs[keep])
}

# ── Modern SQLite format ─────────────────────────────────────────────────────
.read_jasp_sqlite <- function(sqlite_path) {
  if (!requireNamespace("RSQLite", quietly = TRUE) ||
      !requireNamespace("DBI", quietly = TRUE))
    stop("Reading a modern (SQLite) .jasp file needs the 'RSQLite' and 'DBI' packages.")
  con <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  cmeta <- DBI::dbGetQuery(con,
    "SELECT id, name, columnType, colIdx FROM Columns ORDER BY colIdx")
  tabs <- DBI::dbListTables(con)
  dtab <- grep("^DataSet_", tabs, value = TRUE)
  if (!length(dtab)) stop("No DataSet_* table in internal.sqlite.")
  dtab <- dtab[[1]]
  phys <- DBI::dbListFields(con, dtab)
  nrows <- DBI::dbGetQuery(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', dtab))$n
  # A field can hold numbers and text in one column (a missing value is the
  # text 'nan'; some numbers are stored as text). RSQLite gives such a column
  # one type from its first values and turns the rest into 0 or into text, so
  # numbers and text are read as two separate columns and joined here.
  read_col <- function(col) {
    if (!col %in% phys) return(NULL)
    r <- DBI::dbGetQuery(con, sprintf(paste(
      "SELECT CASE WHEN typeof(\"%1$s\") IN ('real', 'integer')",
      "THEN CAST(\"%1$s\" AS REAL) END AS n,",
      "CASE WHEN typeof(\"%1$s\") = 'text' THEN \"%1$s\" END AS t",
      "FROM \"%2$s\" ORDER BY rowNumber"), col, dtab))
    v <- suppressWarnings(as.numeric(r$n))
    txt <- !is.na(r$t)
    if (any(txt)) v[txt] <- suppressWarnings(as.numeric(as.character(r$t[txt])))
    v[is.nan(v)] <- NA
    v
  }
  has_orig <- "originalValueJson" %in%
    tryCatch(DBI::dbListFields(con, "Labels"), error = function(e) character(0))

  # One row per label of a column: `value` is JASP's internal key (what the
  # _INT field holds), `label` the label text (empty when none was given), and
  # since JASP 0.17 `originalValueJson` the value as it was in the data, a JSON
  # number or string. orig_num/orig_chr hold that value parsed.
  labels_tab <- function(cid) {
    sel <- if (has_orig) "value, label, originalValueJson AS orig" else "value, label"
    l <- tryCatch(DBI::dbGetQuery(con, sprintf(
      "SELECT %s FROM Labels WHERE columnId = %d ORDER BY ordering",
      sel, as.integer(cid))), error = function(e) NULL)
    if (is.null(l) || !nrow(l)) return(NULL)
    l$value <- suppressWarnings(as.numeric(l$value))
    l$label <- as.character(l$label)
    l$label[is.na(l$label)] <- ""
    l$orig_num <- NA_real_
    l$orig_chr <- NA_character_
    if (has_orig) {
      for (k in seq_len(nrow(l))) {
        p <- tryCatch(jsonlite::fromJSON(trimws(as.character(l$orig[k]))),
                      error = function(e) NULL)
        if (length(p) != 1 || is.na(p)) next
        if (is.numeric(p)) l$orig_num[k] <- p
        l$orig_chr[k] <- as.character(p)
      }
    }
    l
  }
  # haven-style labels keyed on the value in the data. A label that only
  # repeats its number (JASP shows "1.0" for an unlabelled 1) is no label.
  number_labels <- function(lt) {
    if (is.null(lt)) return(numeric(0))
    same <- suppressWarnings(as.numeric(lt$label)) == lt$orig_num
    keep <- !is.na(lt$orig_num) & nzchar(lt$label) & !(same %in% TRUE)
    stats::setNames(lt$orig_num[keep], lt$label[keep])
  }
  # labels keyed on JASP's internal key, for columns whose values are text:
  # the key then serves as the code (as in SPSS) and the text as its label.
  key_labels <- function(lt) {
    if (is.null(lt)) return(numeric(0))
    alt <- ifelse(is.na(lt$orig_chr), "", lt$orig_chr)
    nm <- ifelse(nzchar(lt$label), lt$label, alt)
    keep <- !is.na(lt$value) & !is.na(nm) & nzchar(nm)
    stats::setNames(lt$value[keep], nm[keep])
  }

  cols <- vector("list", nrow(cmeta))
  for (i in seq_len(nrow(cmeta))) {
    # a column without a columnType (NULL in the database) is read as nominal;
    # NA here stopped the if () below (U145)
    cid <- cmeta$id[i]; ctype <- tolower(cmeta$columnType[i])
    if (length(ctype) != 1 || is.na(ctype)) ctype <- "nominal"
    dblc <- sprintf("Column_%d_DBL", cid)
    intc <- sprintf("Column_%d_INT", cid)
    is_scale <- ctype == "scale"
    if (is_scale) {
      v <- read_col(dblc) %||% read_col(intc) %||% rep(NA_real_, nrows)
    } else {
      int <- read_col(intc)
      dbl <- read_col(dblc)
      lt <- labels_tab(cid)
      if (!is.null(int)) {
        int[int == .JASP_INT_MIN] <- NA
        # -1 in _INT means "this value has no label" (the value is in _DBL),
        # unless -1 is itself one of the column's label keys
        if (!(-1 %in% lt$value)) int[int == -1] <- NA
      }
      key_num <- if (!is.null(int) && !is.null(lt))
        lt$orig_num[match(int, lt$value)] else NULL
      if (!is.null(dbl) && any(!is.na(dbl)) &&
          (is.null(int) || !anyNA(dbl[!is.na(int)]))) {
        # every value is a number: _DBL holds it
        v <- dbl
        labs <- number_labels(lt)
      } else if (!is.null(key_num) && any(!is.na(int)) &&
                 !anyNA(key_num[!is.na(int)])) {
        # numbers recoverable only through the labels table
        v <- key_num
        labs <- number_labels(lt)
      } else {
        # text values (or no labels table): keep JASP's key as the code
        v <- int %||% dbl %||% rep(NA_real_, nrows)
        labs <- key_labels(lt)
      }
      if (length(labs)) attr(v, "labels") <- labs
    }
    if (!is.na(cmeta$name[i]) && !is.null(cmeta$name[i])) {
      ttl <- tryCatch(DBI::dbGetQuery(con, sprintf(
        "SELECT title FROM Columns WHERE id = %d", as.integer(cid)))$title, error = function(e) NULL)
      if (length(ttl) && !is.na(ttl[[1]]) && nzchar(ttl[[1]]) && !identical(ttl[[1]], cmeta$name[i]))
        attr(v, "label") <- as.character(ttl[[1]])
    }
    cols[[i]] <- v
  }
  df <- stats::setNames(as.data.frame(cols, stringsAsFactors = FALSE), cmeta$name)
  for (i in seq_along(cols)) {
    if (!is.null(attr(cols[[i]], "labels"))) attr(df[[i]], "labels") <- attr(cols[[i]], "labels")
    if (!is.null(attr(cols[[i]], "label", exact = TRUE)))  attr(df[[i]], "label")  <- attr(cols[[i]], "label", exact = TRUE)
  }

  dfp <- tryCatch(DBI::dbGetQuery(con, "SELECT dataFilePath FROM DataSets LIMIT 1")$dataFilePath,
                  error = function(e) NA_character_)
  list(data = df,
       columns = data.frame(name = cmeta$name, type = cmeta$columnType,
                            stringsAsFactors = FALSE),
       format = "sqlite",
       data_file_path = if (length(dfp)) dfp[[1]] else NA_character_)
}

# Human-readable one-line-per-analysis summary of a .jasp's analyses.json, for
# the recovered "code" artifact. Falls back to names/titles when options are
# opaque. `analyses` is the parsed analyses.json (list or list$analyses).
.jasp_analyses_summary <- function(analyses) {
  if (is.null(analyses)) return(character(0))
  al <- if (!is.null(analyses$analyses)) analyses$analyses else analyses
  if (!is.list(al) || !length(al)) return(character(0))
  vapply(seq_along(al), function(i) {
    a <- al[[i]]
    if (!is.list(a)) return(sprintf("%d. %s", i, as.character(a)))
    title  <- a$title %||% a$name %||% "analysis"
    module <- a$module %||% NA_character_
    sprintf("%d. %s%s", i, title,
            if (!is.na(module)) sprintf("  [module: %s]", module) else "")
  }, character(1))
}

#' Export a JASP (.jasp) file's own rendered output as standalone HTML
#'
#' A `.jasp` archive already bundles a fully rendered `index.html` -- JASP's
#' own output view, complete with result tables and any plots -- alongside the
#' data (see the file header). This extracts that `index.html` as-is and
#' inlines every plot it references (an `<img src="resources/.../*.png">`) as
#' a base64 `data:` URI, so the result is a single, portable, self-contained
#' file that looks exactly like JASP's own output window, with no external
#' image files to keep alongside it.
#'
#' @param path path to a `.jasp` file
#' @param out path to write the HTML file to. Without it, the file is named
#'   after `path` with the extension `.html` and written to the R session's
#'   temporary folder, which R removes when the session ends (CRAN does not
#'   allow writing elsewhere unless you ask for it); a message says where.
#'
#' @returns the path written to, invisibly
#' @export
#' @examples
#' jasp <- system.file("extdata", "sample.jasp", package = "metacheck")
#' html <- export_jasp_html(jasp, file.path(tempdir(), "sample_jasp.html"))
#' file.exists(html)
export_jasp_html <- function(path, out = NULL) {
  if (!file.exists(path)) stop("File not found: ", path)
  if (!grepl("\\.jasp$", path, ignore.case = TRUE))
    stop("Not a .jasp file: ", path)
  if (is.null(out)) {
    out <- file.path(tempdir(), sub("\\.jasp$", ".html", basename(path), ignore.case = TRUE))
    message("Written to the temporary folder, which R removes when it closes: ", out)
  }

  tmp <- tempfile("jaspexport_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  files <- withCallingHandlers(
    tryCatch(utils::unzip(path, exdir = tmp), error = function(e) character(0)),
    warning = function(w) invokeRestart("muffleWarning"))
  if (!length(files)) stop("Could not open '", basename(path), "' as a .jasp (zip) archive.")
  base <- basename(files)

  hp <- files[base == "index.html"]
  if (!length(hp)) stop("No 'index.html' in ", basename(path), "; nothing to export.")

  html <- readChar(hp[[1]], file.info(hp[[1]])$size, useBytes = TRUE)
  writeLines(.html_inline_images(html, tmp), out, useBytes = TRUE)
  invisible(out)
}

# .html_inline_images() is defined in R/omv.R (one copy only, #482).
