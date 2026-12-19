# Reading large spreadsheets in blocks of rows
#
# readxl reads the whole XML of an .xlsx sheet into memory before it returns a
# single row, also with `n_max` or `range`, and needs about 12 times the XML's
# size. On 9 December 2026 data_check read four .xlsx files of an OSF project
# (osf.io/8fr54), each with a sheet of 1,006 rows of 4,908 formula cells (300
# MB of XML, 3.7 GB to read), and took the 31 GB of the SURF server, which
# stopped every other job and the language model. xml2, with which
# data_validate inspects a sheet's colours, builds the same tree.
#
# A sheet whose XML is larger than `.xlsx_max_sheet_bytes()` is therefore
# never read whole. Its XML is read from the zip in pieces of 1 MB and written
# into blocks of rows of about that size, each in a copy of the workbook
# (.xlsx_split_sheets()). The table is read block by block with readxl and put
# together as readxl gives it from the whole sheet (.xlsx_read_blocks()): the
# same rows, columns, names and column types. data_validate's inspection of
# colours, merged cells and empty rows and columns reads the same pieces
# (.xlsx_inspect_sheet()), so it sees every row as well.

# The size of a sheet's XML from which it is read in blocks: option
# `metacheck.xlsx_max_sheet_mb`, 25 MB by default (about 300 MB in memory for
# readxl).
.xlsx_max_sheet_bytes <- function() {
  mb <- suppressWarnings(as.numeric(getOption("metacheck.xlsx_max_sheet_mb", 25)))
  if (length(mb) != 1 || is.na(mb) || mb <= 0) mb <- 25
  mb * 1024^2
}

# The pieces in which a sheet's XML is read: 1 MB, or a quarter of a block
# when the blocks are smaller than 4 MB.
.xlsx_piece_bytes <- function(max_bytes) max(1024, min(1024^2, max_bytes %/% 4))

# Column letters to numbers ("A" -> 1, "AB" -> 28).
.xlsx_col_num <- function(letters) {
  x <- toupper(letters)
  n <- nchar(x)
  n[is.na(n)] <- 0L
  out <- numeric(length(x))
  for (i in seq_len(max(c(0L, n)))) {
    has <- n >= i
    out[has] <- out[has] * 26 + match(substr(x[has], i, i), LETTERS)
  }
  out
}

# The names of an .xlsx file's sheets by the file inside it that holds each
# ("xl/worksheets/sheet2.xml" -> "Data"), from the workbook and its relations;
# empty when they cannot be read.
.xlsx_sheet_files <- function(path) {
  read_small <- function(m) {
    con <- unz(path, m, "rb")
    on.exit(close(con))
    rawToChar(readBin(con, "raw", 50 * 1024^2))
  }
  tryCatch({
    attr_of <- function(tags, a) {
      m <- regmatches(tags, regexec(paste0("\\b", a, "=\"([^\"]*)\""), tags))
      vapply(m, function(x) if (length(x) == 2) x[2] else NA_character_, "")
    }
    wb <- read_small("xl/workbook.xml")
    sheets <- regmatches(wb, gregexpr("<([A-Za-z0-9_]+:)?sheet\\b[^>]*>", wb))[[1]]
    rels <- read_small("xl/_rels/workbook.xml.rels")
    rel <- regmatches(rels, gregexpr("<Relationship\\b[^>]*>", rels))[[1]]
    target <- attr_of(rel, "Target")
    target <- ifelse(startsWith(target, "/"), sub("^/", "", target), paste0("xl/", target))
    files <- target[match(attr_of(sheets, "r:id"), attr_of(rel, "Id"))]
    stats::setNames(attr_of(sheets, "name"), files)[!is.na(files)]
  }, error = function(e) character(0))
}

# Reads the XML of the sheet `member` of the .xlsx `zipfile` in pieces of
# `piece` bytes and calls `on_rows(text, rows)` with each run of whole rows
# (`rows`: the number of each of its rows), so the sheet is never in memory
# whole. A row without its number (r="...") gets it, as readxl counts it.
# Returns the text before the rows (to and with <sheetData>), the
# <worksheet> tag, the namespace prefix of the elements ("" or "x:") and, with
# `keep_suffix`, the text after the rows (merged cells and so on).
.xlsx_stream_sheet <- function(zipfile, member, on_rows, piece = 1024^2,
                               keep_suffix = FALSE) {
  con <- unz(zipfile, member, "rb")
  on.exit(close(con), add = TRUE)
  buf <- raw(0)
  prefix <- NULL
  ns <- ""
  suffix <- list()
  state <- "prefix"
  last_row <- 0
  # every row tag with its number, as the rows are counted
  # The tags are found and cut out by byte (useBytes): by character, R counts
  # the characters of the text from its start for every tag, which in a piece
  # with accented letters took time with the square of its length (a sheet of
  # 97 MB, p6buw_v2, took more than 25 minutes). The text with tags put in is
  # given back with its encoding as rawToChar() gave it.
  number_rows <- function(text) {
    m <- gregexpr(paste0("<", ns, "row\\b[^>]*>"), text, perl = TRUE, useBytes = TRUE)
    tags <- regmatches(text, m)[[1]]
    if (!length(tags)) return(list(text = text, rows = numeric(0)))
    r <- suppressWarnings(as.numeric(sub('^.*\\sr="([0-9]+)".*$', "\\1", tags, useBytes = TRUE)))
    if (anyNA(r)) {
      for (i in seq_along(r)) {
        if (is.na(r[i])) {
          r[i] <- last_row + 1
          tags[i] <- sub(paste0("^<", ns, "row"), sprintf('<%srow r="%d"', ns, r[i]), tags[i],
                         useBytes = TRUE)
        }
        last_row <<- r[i]
      }
      enc <- Encoding(text)
      regmatches(text, m) <- list(tags)
      Encoding(text) <- enc
    }
    last_row <<- r[length(r)]
    list(text = text, rows = r)
  }
  emit <- function(bytes) {
    x <- number_rows(rawToChar(bytes))
    on_rows(x$text, x$rows)
  }
  repeat {
    chunk <- readBin(con, "raw", piece)
    eof <- length(chunk) == 0
    buf <- c(buf, chunk)
    if (state == "prefix") {
      head <- rawToChar(buf[seq_len(min(length(buf), 4 * piece))])
      m <- regexpr("<([A-Za-z0-9_]+:)?sheetData\\b[^>]*>", head, perl = TRUE, useBytes = TRUE)
      if (m > 0) {
        tag <- regmatches(head, m)
        ns <- sub("^<([A-Za-z0-9_]+:)?sheetData.*$", "\\1", tag)
        end <- m + attr(m, "match.length") - 1
        prefix <- rawToChar(buf[seq_len(end)])
        buf <- buf[-seq_len(end)]
        if (endsWith(tag, "/>")) {
          # no rows at all
          prefix <- sub("<([A-Za-z0-9_]+:)?sheetData\\s*/>$", paste0("<", ns, "sheetData>"), prefix)
          state <- "suffix"
        } else {
          state <- "rows"
        }
      } else if (eof) {
        stop("no rows (<sheetData>) in ", member)
      }
    }
    if (state == "rows") {
      close_tag <- charToRaw(paste0("</", ns, "sheetData>"))
      end <- grepRaw(close_tag, buf, fixed = TRUE)
      if (length(end)) {
        if (end > 1) emit(buf[seq_len(end - 1)])
        buf <- buf[-seq_len(end + length(close_tag) - 1)]
        state <- "suffix"
      } else {
        ends <- grepRaw(paste0("</", ns, "row>"), buf, fixed = TRUE, all = TRUE)
        if (length(ends)) {
          cut <- ends[length(ends)] + nchar(paste0("</", ns, "row>")) - 1
          emit(buf[seq_len(cut)])
          buf <- buf[-seq_len(cut)]
        }
        if (eof) stop("the rows of ", member, " do not end")
      }
    }
    if (state == "suffix") {
      if (!keep_suffix) break
      suffix[[length(suffix) + 1]] <- buf
      buf <- raw(0)
    }
    if (eof) break
  }
  root <- regmatches(prefix, regexpr("<([A-Za-z0-9_]+:)?worksheet\\b[^>]*>", prefix, perl = TRUE))
  list(prefix = prefix, root = root, ns = ns,
       suffix = if (keep_suffix) rawToChar(unlist(suffix)) else NULL)
}

# The cells of a run of whole rows of a sheet (`text`, from
# .xlsx_stream_sheet(); `ns` the elements' namespace prefix): the row and
# column of each cell, whether it holds a value (as readxl counts one: a <v>
# that is not empty or an inline string) and its style (s="..."). Read from
# the cells' tags with regular expressions, which took 8 microseconds a cell
# where xml2 took 53 (600,000 cells of 30 columns, the same results); cells
# without their reference (r="...") are left to xml2
# (.xlsx_rows_cells_xml()), which counts their place in the row.
#
# Only the attributes of each cell's tag are copied out of the text (the
# first group of the pattern), not the cells themselves; whether a cell holds
# a value is found from where "<v>" followed by a character, or "<is", stands
# in the text: inside a cell's span. This gives the same cells as copying out
# each cell and searching it, in two thirds of the time (7.5 million cells
# of 59 workbooks: the same cells, in 17 s against 26).
.xlsx_rows_cells <- function(text, root, ns) {
  m <- gregexpr(paste0("<", ns, "c\\b([^>]*?)(?:/>|>.*?</", ns, "c>)"),
                text, perl = TRUE, useBytes = TRUE)[[1]]
  if (m[1] == -1) {
    return(data.frame(row = numeric(0), col = numeric(0), value = logical(0), s = integer(0)))
  }
  # positions are bytes: cut by byte
  tb <- text
  Encoding(tb) <- "bytes"
  start <- as.integer(m)
  end <- start + attr(m, "match.length") - 1L
  a_start <- attr(m, "capture.start")[, 1]
  attrs <- substring(tb, a_start, a_start + attr(m, "capture.length")[, 1] - 1L)
  ref <- regexpr('\\sr="([A-Za-z]+)([0-9]+)"', attrs, perl = TRUE, useBytes = TRUE)
  if (any(ref == -1)) return(.xlsx_rows_cells_xml(text, root, ns))
  r_start <- attr(ref, "capture.start")
  r_len <- attr(ref, "capture.length")
  has_s <- regexpr('\\ss="([0-9]+)"', attrs, perl = TRUE, useBytes = TRUE)
  s <- rep(NA_integer_, length(attrs))
  if (any(has_s > 0)) {
    s_start <- attr(has_s, "capture.start")[has_s > 0, 1]
    s[has_s > 0] <- as.integer(substring(attrs[has_s > 0], s_start,
                                         s_start + attr(has_s, "capture.length")[has_s > 0, 1] - 1L))
  }
  value <- logical(length(attrs))
  v <- gregexpr(paste0("<", ns, "v>[^<]|<", ns, "is\\b"), text, perl = TRUE, useBytes = TRUE)[[1]]
  if (v[1] != -1) {
    at <- findInterval(as.integer(v), start)
    inside <- at > 0
    inside[inside] <- as.integer(v)[inside] + attr(v, "match.length")[inside] - 1L <= end[at[inside]]
    value[at[inside]] <- TRUE
  }
  data.frame(row = as.numeric(substring(attrs, r_start[, 2], r_start[, 2] + r_len[, 2] - 1L)),
             col = .xlsx_col_num(substring(attrs, r_start[, 1], r_start[, 1] + r_len[, 1] - 1L)),
             value = value, s = s)
}

# .xlsx_rows_cells() with xml2, inside the sheet's own <worksheet> tag
# (`root`) so its namespaces are known; also for cells without a reference.
.xlsx_rows_cells_xml <- function(text, root, ns) {
  doc <- xml2::read_xml(paste0(root, "<", ns, "sheetData>", text, "</", ns,
                               "sheetData></", ns, "worksheet>"),
                        options = c("HUGE", "NOBLANKS"))
  cells <- xml2::xml_find_all(doc, "//*[local-name()='c']")
  if (!length(cells)) {
    return(data.frame(row = numeric(0), col = numeric(0), value = logical(0), s = integer(0)))
  }
  ref <- xml2::xml_attr(cells, "r")
  value <- xml2::xml_find_num(cells,
    "count(*[local-name()='is']) + string-length(*[local-name()='v'])") > 0
  s <- suppressWarnings(as.integer(xml2::xml_attr(cells, "s")))
  if (!anyNA(ref)) {
    row <- as.numeric(sub("^[A-Za-z]+", "", ref))
    col <- .xlsx_col_num(sub("[0-9]+$", "", ref))
  } else {
    # cells without their reference: their place in the row, as readxl counts
    rows <- xml2::xml_find_all(doc, "//*[local-name()='row']")
    n <- xml2::xml_find_num(rows, "count(*[local-name()='c'])")
    row <- rep(as.numeric(xml2::xml_attr(rows, "r")), n)
    col <- numeric(length(cells))
    given <- .xlsx_col_num(sub("[0-9]+$", "", ref))
    for (i in seq_along(cells)) {
      col[i] <- if (!is.na(ref[i])) given[i]
                else if (i > 1 && row[i] == row[i - 1]) col[i - 1] + 1 else 1
    }
  }
  data.frame(row = row, col = col, value = value, s = s)
}

# Splits each sheet of the .xlsx `path` whose XML is larger than `max_bytes`
# into blocks of whole rows of about `max_bytes`, read in pieces (see
# .xlsx_stream_sheet()). Block k of every such sheet is in copy k of the
# workbook (another sheet with fewer blocks is empty there), so readxl opens
# each copy as it opens the file. The other sheets are as in the file,
# without the cells that crash readxl (.xlsx_empty_text_cell); the list of
# the formulas' order (calcChain.xml, which readxl does not read and which was
# 101 MB in osf.io/8fr54) is left out. NULL when no sheet is that large.
# Returns the copies (`files`) and for each sheet split, by its name, the
# rows in each block (`blocks`: block, first and last row) and the first and
# last column with a value in each row that has one (`extent`).
.xlsx_split_sheets <- function(path, max_bytes = .xlsx_max_sheet_bytes()) {
  members <- utils::unzip(path, list = TRUE)
  sheets <- members$Name[grepl("^xl/worksheets/[^/]+\\.xml$", members$Name)]
  big <- sheets[members$Length[match(sheets, members$Name)] > max_bytes]
  if (!length(big)) return(NULL)
  if (!requireNamespace("zip", quietly = TRUE)) stop("the zip package is needed")
  work <- tempfile("xlsx_blocks_")
  base <- file.path(work, "base")
  dir.create(base, recursive = TRUE)
  utils::unzip(path, files = setdiff(members$Name, c(big, "xl/calcChain.xml")), exdir = base)
  for (m in setdiff(sheets, big)) {
    f <- file.path(base, m)
    x <- rawToChar(readBin(f, "raw", file.size(f)))
    if (grepl(.xlsx_empty_text_cell_mark, x, perl = TRUE, useBytes = TRUE))
      writeBin(charToRaw(gsub(.xlsx_empty_text_cell, "\\1\\2", x, perl = TRUE, useBytes = TRUE)), f)
  }
  # the sheet's findings for data_validate are gathered in the same pass
  # (.xlsx_inspector()), and kept for .dv_excel_inspect() (.file_facts_put())
  colored <- .dv_excel_colored_styles(file.path(base, "xl", "styles.xml"))
  parts <- lapply(seq_along(big), function(j)
    .xlsx_split_sheet_xml(path, big[j], file.path(work, paste0("sheet", j)), max_bytes,
                          colored_styles = colored))
  n_blocks <- max(vapply(parts, function(p) length(p$files), 1L))
  files <- character(n_blocks)
  for (k in seq_len(n_blocks)) {
    for (j in seq_along(big)) {
      src <- if (k <= length(parts[[j]]$files)) parts[[j]]$files[k] else parts[[j]]$empty
      dest <- file.path(base, big[j])
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      file.copy(src, dest, overwrite = TRUE)
    }
    files[k] <- file.path(work, sprintf("block%d.xlsx", k))
    # the lightest compression: a copy is read once, and zip's default level
    # (9) took a third of the time of reading a sheet of 61 MB (ds_popdata_sex)
    zip::zipr(files[k], list.files(base, full.names = TRUE, all.files = TRUE, no.. = TRUE),
              compression_level = 1)
  }
  unlink(c(base, file.path(work, paste0("sheet", seq_along(big)))), recursive = TRUE)
  names_of <- .xlsx_sheet_files(path)
  nm <- unname(names_of[big])
  nm[is.na(nm)] <- tools::file_path_sans_ext(basename(big))[is.na(nm)]
  for (j in seq_along(big)) {
    facts <- parts[[j]]$facts
    facts$name <- nm[j]
    .file_facts_put(path, nm[j], facts)
  }
  list(files = files,
       sheets = stats::setNames(lapply(parts, `[`, c("blocks", "extent")), nm))
}

# Writes the rows of the sheet `member` of `zipfile` into files of whole rows
# of about `max_bytes` in `dir`, each a complete sheet, and a sheet without
# rows (`empty`). See .xlsx_split_sheets().
.xlsx_split_sheet_xml <- function(zipfile, member, dir, max_bytes, piece = .xlsx_piece_bytes(max_bytes),
                                  colored_styles = integer(0)) {
  ins <- .xlsx_inspector(colored_styles)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  files <- character(0)
  blocks <- list()
  extent <- list()
  out <- NULL
  size <- 0
  first <- NA_real_
  last <- 0
  prefix <- NULL
  ns <- ""
  root <- NULL
  close_block <- function() {
    writeBin(charToRaw(paste0("</", ns, "sheetData></", ns, "worksheet>")), out)
    close(out)
    out <<- NULL
    blocks[[length(blocks) + 1]] <<- data.frame(block = length(files), first = first, last = last)
  }
  on_rows <- function(text, rows) {
    if (is.null(prefix)) {
      # the text before the rows is known once the first rows come: read it
      # again from the start (it is small)
      head <- .xlsx_sheet_head(zipfile, member)
      prefix <<- head$prefix; ns <<- head$ns; root <<- head$root
    }
    if (grepl(.xlsx_empty_text_cell_mark, text, perl = TRUE, useBytes = TRUE))
      text <- gsub(.xlsx_empty_text_cell, "\\1\\2", text, perl = TRUE, useBytes = TRUE)
    cells <- .xlsx_rows_cells(text, root, ns)
    ins$add(cells)
    cells <- cells[cells$value, , drop = FALSE]
    if (nrow(cells)) {
      # the first and last column of each row, rows in order: sorted by row
      # and column, the first and last cell of each row (tapply() took a
      # tenth of the time of reading a large sheet)
      o <- order(cells$row, cells$col)
      r <- cells$row[o]
      cl <- as.numeric(cells$col[o])
      extent[[length(extent) + 1]] <<- data.frame(
        row = r[!duplicated(r)],
        min_col = cl[!duplicated(r)],
        max_col = cl[!duplicated(r, fromLast = TRUE)])
    }
    if (is.null(out)) {
      files[length(files) + 1] <<- file.path(dir, sprintf("block%d.xml", length(files) + 1))
      out <<- file(files[length(files)], "wb")
      writeBin(charToRaw(prefix), out)
      size <<- 0
      first <<- last + 1
    }
    writeBin(charToRaw(text), out)
    size <<- size + nchar(text, type = "bytes")
    if (length(rows)) last <<- max(rows)
    if (size >= max_bytes) close_block()
  }
  on.exit(if (!is.null(out)) close(out), add = TRUE)
  head <- .xlsx_stream_sheet(zipfile, member, on_rows, piece = piece, keep_suffix = TRUE)
  if (!is.null(out)) close_block()
  prefix <- prefix %||% head$prefix
  ns <- head$ns
  empty <- file.path(dir, "empty.xml")
  writeBin(charToRaw(paste0(prefix, "</", ns, "sheetData></", ns, "worksheet>")), empty)
  if (!length(files)) files <- empty
  list(files = files, empty = empty,
       blocks = if (length(blocks)) do.call(rbind, blocks)
                else data.frame(block = 1L, first = 1, last = 0),
       extent = if (length(extent)) do.call(rbind, extent)
                else data.frame(row = numeric(0), min_col = numeric(0), max_col = numeric(0)),
       # what .xlsx_inspect_sheet() finds, without the sheet's name
       facts = ins$result(NA_character_, head$suffix %||% ""))
}

# The text of a sheet before its rows, its <worksheet> tag and namespace
# prefix, read from the start of its XML only.
.xlsx_sheet_head <- function(zipfile, member) {
  con <- unz(zipfile, member, "rb")
  on.exit(close(con))
  buf <- raw(0)
  repeat {
    chunk <- readBin(con, "raw", 1024^2)
    buf <- c(buf, chunk)
    text <- rawToChar(buf)
    m <- regexpr("<([A-Za-z0-9_]+:)?sheetData\\b[^>]*>", text, perl = TRUE, useBytes = TRUE)
    if (m > 0 || !length(chunk)) break
  }
  if (m < 0) stop("no rows (<sheetData>) in ", member)
  tag <- regmatches(text, m)
  ns <- sub("^<([A-Za-z0-9_]+:)?sheetData.*$", "\\1", tag)
  prefix <- rawToChar(buf[seq_len(m + attr(m, "match.length") - 1)])
  prefix <- sub("<([A-Za-z0-9_]+:)?sheetData\\s*/>$", paste0("<", ns, "sheetData>"), prefix)
  root <- regmatches(prefix, regexpr("<([A-Za-z0-9_]+:)?worksheet\\b[^>]*>", prefix, perl = TRUE))
  list(prefix = prefix, root = root, ns = ns)
}

# The range of rows `r1` to `r2` and columns `c1` to `c2`, for readxl. Given
# as numbers (readxl::cell_limits()), not in A1 notation: readxl parses
# "A66076:H128150" with cellranger, which takes no row number of more than 5
# digits, so every sheet read in blocks failed from row 100,000 on (p6buw_v2).
.xlsx_range <- function(r1, c1, r2, c2) {
  readxl::cell_limits(c(r1, c1), c(r2, c2))
}

# readxl's type of a column it guessed, as the rank readxl uses to combine
# the types of the cells of a column (a blank column is guessed "logical").
.xlsx_type_ranks <- c(blank = 0, logical = 1, date = 2, numeric = 3, text = 4, list = 5)
.xlsx_col_rank <- function(x) {
  type <- if (is.list(x)) "list"
          else if (inherits(x, "POSIXct")) "date"
          else if (is.character(x)) "text"
          else if (is.numeric(x)) "numeric"
          else if (all(is.na(x))) "blank"
          else "logical"
  .xlsx_type_ranks[[type]]
}

# A column of `n` missing values of readxl's type `type`.
.xlsx_na_col <- function(type, n) {
  switch(type,
    logical = rep(NA, n),
    numeric = rep(NA_real_, n),
    text = rep(NA_character_, n),
    date = as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC"),
    list = as.list(rep(NA, n)))
}

# A sheet split by .xlsx_split_sheets() (`split`, the sheet `sheet`) read as
# readxl::read_excel() reads the whole sheet with these arguments: the same
# rows (the first row with a value from `skip` on, without the empty rows at
# the end), columns (the first to the last with a value in those rows), names
# and column types (guessed from the first `guess_max` rows of data). Every
# block is read with readxl over its own rows of that range; a block whose
# guessed types differ from those of the whole is read again with them.
.xlsx_read_blocks <- function(split, sheet, col_names = TRUE, col_types = NULL,
                              skip = 0, n_max = Inf, guess_max = min(1000, n_max),
                              .name_repair = "unique", ...) {
  s <- split$sheets[[sheet]]
  ext <- s$extent
  read <- function(k, r1, r2, c1, c2, types, guess = 1000) {
    as.data.frame(readxl::read_excel(
      split$files[k], sheet = sheet, range = .xlsx_range(r1, c1, r2, c2),
      col_names = FALSE, col_types = types, guess_max = guess,
      .name_repair = "minimal", ...))
  }
  # the rows of the blocks that hold rows `r1` to `r2`
  pieces <- function(r1, r2) {
    b <- s$blocks[s$blocks$last >= r1 & s$blocks$first <= r2, , drop = FALSE]
    data.frame(block = b$block, from = pmax(b$first, r1), to = pmin(b$last, r2))
  }
  ext <- ext[order(ext$row), , drop = FALSE]
  header <- isTRUE(col_names)
  # readxl's rows: it skips `skip` rows, and the empty rows above the sheet's
  # first value, and then reads `n_max` rows of data after the header
  # (whether they hold a value or not); the header is the first row with a
  # value among them
  skipped <- max(skip, if (nrow(ext)) ext$row[1] - 1 else skip)
  limit <- if (is.finite(n_max)) skipped + n_max + header else Inf
  h <- ext$row[ext$row > skipped & ext$row <= limit][1]
  if (is.na(h)) {
    # no value in those rows: readxl's own empty table
    return(readxl::read_excel(split$files[1], sheet = sheet, col_names = col_names,
                              col_types = col_types, skip = skip, n_max = n_max,
                              .name_repair = .name_repair, ...))
  }
  first <- if (header) h + 1 else h
  # without the empty rows at the end
  in_rows <- ext$row >= h & ext$row <= limit
  last <- max(ext$row[in_rows])
  c1 <- min(ext$min_col[in_rows])
  c2 <- max(ext$max_col[in_rows])
  # the names as readxl gives them: from the header row, or its own
  names <- names(readxl::read_excel(
    split$files[pieces(h, h)$block[1]], sheet = sheet, range = .xlsx_range(h, c1, h, c2),
    col_names = col_names, col_types = "text", .name_repair = .name_repair, ...))
  if (last < first) {
    # a header and no data
    out <- readxl::read_excel(split$files[pieces(h, h)$block[1]], sheet = sheet,
                              range = .xlsx_range(h, c1, h, c2), col_names = col_names,
                              col_types = col_types, .name_repair = .name_repair, ...)
    return(out)
  }
  p <- pieces(first, last)
  if (!is.null(col_types)) {
    data <- lapply(seq_len(nrow(p)), function(i)
      read(p$block[i], p$from[i], p$to[i], c1, c2, col_types))
  } else {
    # the rows readxl guesses the types from, then the rest, each piece read
    # with its own guess
    guess_to <- min(last, first + guess_max - 1)
    p <- rbind(transform(pieces(first, guess_to), guess = TRUE),
               if (guess_to < last) transform(pieces(guess_to + 1, last), guess = FALSE))
    data <- lapply(seq_len(nrow(p)), function(i)
      read(p$block[i], p$from[i], p$to[i], c1, c2, NULL, guess = p$to[i] - p$from[i] + 1))
    ranks <- do.call(rbind, lapply(data[p$guess], function(d) vapply(d, .xlsx_col_rank, 0)))
    rank <- apply(ranks, 2, max)
    types <- names(.xlsx_type_ranks)[match(rank, .xlsx_type_ranks)]
    types[types == "blank"] <- "logical"
    for (i in seq_along(data)) {
      d <- data[[i]]
      own <- vapply(d, .xlsx_col_rank, 0)
      differ <- own != rank
      if (!any(differ)) next
      if (all(own[differ] == 0)) {
        # columns without a value in this piece: missing values of the type
        for (j in which(differ)) d[[j]] <- .xlsx_na_col(types[j], nrow(d))
        data[[i]] <- d
      } else {
        data[[i]] <- read(p$block[i], p$from[i], p$to[i], c1, c2, types)
      }
    }
  }
  data <- lapply(data, function(d) stats::setNames(d, paste0("V", seq_along(d))))
  out <- do.call(rbind, data)
  rownames(out) <- NULL
  names(out) <- names
  dplyr::as_tibble(out, .name_repair = "minimal")
}

# readxl::read_excel() for any .xlsx or .xls file: the file read from
# .xlsx_safe_path(), and a sheet too large to read whole read in blocks
# (.xlsx_read_blocks()), so that readxl never holds more than a block's XML.
# `sheet` is a name or number, the first sheet by default.
.read_excel_safe <- function(path, sheet = NULL, ...) {
  # an old binary .xls can only be read whole: a large one is read in a
  # separate process that is stopped before the computer runs out of memory
  # (.run_memory_guarded())
  if (grepl("\\.xls$", path, ignore.case = TRUE) && .memory_guard_needed(path))
    return(.run_memory_guarded(function(p, sheet, ...) readxl::read_excel(p, sheet = sheet, ...),
                               list(p = path, sheet = sheet, ...), what = basename(path)))
  safe <- .xlsx_safe_path(path)
  split <- attr(safe, "split")
  if (is.null(split)) return(readxl::read_excel(safe, sheet = sheet, ...))
  name <- if (is.null(sheet)) 1L else sheet
  if (is.numeric(name)) name <- readxl::excel_sheets(safe)[name]
  if (!name %in% names(split$sheets)) return(readxl::read_excel(safe, sheet = sheet, ...))
  .xlsx_read_blocks(split, name, ...)
}

# readxl::excel_sheets() for any .xlsx or .xls file: a large .xls in a
# separate process that is stopped before the computer runs out of memory
# (the reader holds the whole file, see .run_memory_guarded()), an .xlsx from
# .xlsx_safe_path().
.excel_sheets_safe <- function(path) {
  if (grepl("\\.xls$", path, ignore.case = TRUE) && .memory_guard_needed(path))
    return(.run_memory_guarded(function(p) readxl::excel_sheets(p), list(p = path),
                               what = basename(path)))
  readxl::excel_sheets(.xlsx_safe_path(path))
}

# Inspects one sheet of an .xlsx file for data_validate: the cells with a
# colour fill (a style in `colored_styles`), the merged ranges, the empty rows
# inside the data and the columns with a blank header or nothing below it.
# The sheet's XML is read in pieces (.xlsx_stream_sheet()), so the whole sheet
# is seen without being in memory at once (in pieces of 1 MB, smaller with a
# smaller `metacheck.xlsx_max_sheet_mb`, see .xlsx_piece_bytes()).
.xlsx_inspect_sheet <- function(zipfile, member, name, colored_styles,
                                piece = .xlsx_piece_bytes(.xlsx_max_sheet_bytes())) {
  ins <- .xlsx_inspector(colored_styles)
  root <- NULL
  ns <- ""
  on_rows <- function(text, rows) {
    if (is.null(root)) {
      head <- .xlsx_sheet_head(zipfile, member)
      root <<- head$root; ns <<- head$ns
    }
    ins$add(.xlsx_rows_cells(text, root, ns))
  }
  res <- .xlsx_stream_sheet(zipfile, member, on_rows, piece = piece, keep_suffix = TRUE)
  ins$result(name, res$suffix)
}

# What .xlsx_inspect_sheet() finds, gathered from the cells of a sheet as
# they come, piece by piece: `add(cells)` takes the cells of some rows (from
# .xlsx_rows_cells()), `result(name, suffix)` gives the findings, with the
# merged ranges from `suffix`, the text after the rows. Also used while a
# large sheet is split into blocks (.xlsx_split_sheet_xml()), so that its XML
# is gone through once for both.
.xlsx_inspector <- function(colored_styles) {
  color_cells <- 0L
  value_rows <- numeric(0)
  all_cols <- numeric(0)
  hdr_row <- NA_real_
  hdr_cols <- numeric(0)
  body_cols <- numeric(0)
  add <- function(cells) {
    if (!nrow(cells)) return(invisible())
    color_cells <<- color_cells + sum(cells$s %in% colored_styles)
    all_cols <<- union(all_cols, cells$col)
    v <- cells[cells$value, , drop = FALSE]
    if (!nrow(v)) return(invisible())
    value_rows <<- union(value_rows, v$row)
    if (is.na(hdr_row)) {
      hdr_row <<- min(v$row)
      hdr_cols <<- unique(v$col[v$row == hdr_row])
    }
    body_cols <<- union(body_cols, v$col[v$row > hdr_row])
    invisible()
  }
  result <- function(name, suffix) {
    merges <- regmatches(suffix, gregexpr("<([A-Za-z0-9_]+:)?mergeCell\\b[^>]*>", suffix))[[1]]
    merges <- sub('^.*\\sref="([^"]*)".*$', "\\1", merges[grepl('\\sref="', merges)])
    empty_rows <- 0L
    if (length(value_rows) > 1)
      empty_rows <- as.integer((max(value_rows) - min(value_rows) + 1) - length(value_rows))
    empty_cols <- 0L
    if (!is.na(hdr_row)) {
      blank_header <- setdiff(all_cols, hdr_cols)
      header_no_body <- setdiff(hdr_cols, body_cols)
      empty_cols <- length(unique(c(blank_header, header_no_body)))
    }
    list(name = name, color_cells = as.integer(color_cells), merges = merges,
         empty_rows = empty_rows, empty_cols = empty_cols)
  }
  list(add = add, result = result)
}

# ── OpenDocument (.ods / .fods) ───────────────────────────────────────────────
#
# readODS reads the whole content.xml of an .ods (all its sheets) before it
# returns a row, and xml2 builds a tree of about 16 times its size: an .ods of
# 18 MB (20,000 rows of 250 columns, 583 MB of XML) took 3.4 GB to read 10
# rows and 9.3 GB to inspect (SURF server, 9 December 2026). An .ods
# compresses its XML some 30 times, so a small file is already a large one.
# When content.xml (or a .fods file) is larger than .xlsx_max_sheet_bytes(),
# each sheet is written into blocks of rows of about that size, each block a
# small .ods (or .fods) of that one sheet (.ods_split_tables()), and is read
# block by block (.ods_read_blocks()) and inspected block by block.

# The connection to an OpenDocument spreadsheet's XML.
.ods_xml_con <- function(path) {
  if (identical(tolower(tools::file_ext(path)), "fods")) file(path, "rb")
  else unz(path, "content.xml", "rb")
}

# The size of an OpenDocument spreadsheet's XML, NA when it cannot be read.
.ods_xml_size <- function(path) {
  if (identical(tolower(tools::file_ext(path)), "fods")) return(file.size(path))
  m <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL)
  if (is.null(m) || !"content.xml" %in% m$Name) return(NA_real_)
  m$Length[m$Name == "content.xml"]
}

# XML text with its entities read (`&amp;` -> `&`), for a sheet's name.
.xml_unescape <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

# Splits every sheet (<table:table>) of the OpenDocument spreadsheet `path`
# into blocks of whole rows of about `max_bytes` of XML, reading the XML in
# pieces of `piece` bytes. Each block is a small file of the same format with
# that one sheet: the text before the sheets (the styles), the sheet's own
# text before its rows (its columns), the block's rows. The groups that hold
# rows (<table:table-row-group>, <table:table-header-rows>) are left out
# around them, so a block can end in any group. Returns for each sheet, in
# the order of the file, its name and a table of its blocks: the file, the
# XML (for the inspection) and the number of rows in it (with
# table:number-rows-repeated).
.ods_split_tables <- function(path, max_bytes = .xlsx_max_sheet_bytes(), piece = .xlsx_piece_bytes(max_bytes)) {
  fods <- identical(tolower(tools::file_ext(path)), "fods")
  work <- tempfile("ods_blocks_")
  dir.create(work)
  if (!fods) {
    pack <- file.path(work, "pack")
    keep <- intersect(c("mimetype", "META-INF/manifest.xml"), utils::unzip(path, list = TRUE)$Name)
    utils::unzip(path, files = keep, exdir = pack)
  }
  con <- .ods_xml_con(path)
  on.exit(close(con), add = TRUE)
  row_tag <- "<table:table-row[\\s>/][^>]*>"
  groups <- "</?table:table-(?:row-group|header-rows|rows)\\b[^>]*>"
  doc_head <- NULL
  closing <- NULL
  tables <- list()
  buf <- raw(0)
  state <- "head"
  tb <- NULL      # the sheet being split
  out <- NULL     # its block being written
  size <- 0
  start_block <- function() {
    k <- nrow(tb$blocks) + 1
    xml <- file.path(work, sprintf("t%d_b%d.xml", length(tables) + 1, k))
    out <<- file(xml, "wb")
    writeBin(charToRaw(paste0(doc_head, tb$head)), out)
    size <<- 0
    tb$blocks <<- rbind(tb$blocks, data.frame(file = NA_character_, xml = xml, rows = 0))
  }
  end_block <- function() {
    writeBin(charToRaw(paste0("</table:table>", closing)), out)
    close(out)
    out <<- NULL
    k <- nrow(tb$blocks)
    xml <- tb$blocks$xml[k]
    file <- if (fods) {
      sub("\\.xml$", ".fods", xml)
    } else {
      f <- sub("\\.xml$", ".ods", xml)
      file.copy(xml, file.path(pack, "content.xml"), overwrite = TRUE)
      zip::zipr(f, list.files(pack, full.names = TRUE, all.files = TRUE, no.. = TRUE))
      f
    }
    if (fods) file.copy(xml, file)
    tb$blocks$file[k] <<- file
  }
  emit <- function(text) {
    text <- gsub(groups, "", text, perl = TRUE, useBytes = TRUE)
    if (!nzchar(text)) return(invisible())
    tags <- regmatches(text, gregexpr(row_tag, text, perl = TRUE, useBytes = TRUE))[[1]]
    rep <- suppressWarnings(as.numeric(sub('^.*table:number-rows-repeated="([0-9]+)".*$', "\\1", tags)))
    rep[is.na(rep)] <- 1
    if (is.null(out)) start_block()
    writeBin(charToRaw(text), out)
    size <<- size + nchar(text, type = "bytes")
    k <- nrow(tb$blocks)
    tb$blocks$rows[k] <<- tb$blocks$rows[k] + sum(rep)
    if (size >= max_bytes) end_block()
  }
  finish_table <- function() {
    if (!is.null(out)) end_block()
    if (!nrow(tb$blocks)) {   # a sheet without rows
      start_block()
      end_block()
    }
    tables[[length(tables) + 1]] <<- tb[c("name", "blocks")]
    tb <<- NULL
  }
  # The XML is kept as bytes, so a piece may end inside a character; the
  # first of some fixed texts in it, as a position (0 when none is there).
  first_of <- function(texts) {
    at <- unlist(lapply(texts, function(t) grepRaw(t, buf, fixed = TRUE)))
    if (length(at)) min(at) else 0L
  }
  text_of <- function(from, to) if (to >= from) rawToChar(buf[from:to]) else ""
  drop_to <- function(at) buf <<- if (at <= length(buf)) buf[at:length(buf)] else raw(0)
  repeat {
    chunk <- readBin(con, "raw", piece)
    eof <- length(chunk) == 0
    buf <- c(buf, chunk)
    again <- TRUE
    while (again) {
      again <- FALSE
      if (state %in% c("head", "between")) {
        m <- first_of(c("<table:table ", "<table:table>"))
        if (m > 0) {
          if (state == "head") {
            doc_head <- text_of(1, m - 1)
            root <- regmatches(doc_head, regexpr("<office:document(-content)?\\b", doc_head, useBytes = TRUE))
            closing <- paste0("</office:spreadsheet></office:body></", sub("^<", "", root), ">")
          }
          drop_to(m)
          state <- "table_head"
        } else if (state == "between") {
          # only what follows the sheets is left
          if (length(grepRaw("</office:spreadsheet>", buf, fixed = TRUE)) || eof) {
            state <- "done"
            break
          }
          drop_to(max(1, length(buf) - 64))
        }
      }
      if (state == "table_head") {
        m <- first_of(c("<table:table-row ", "<table:table-row>", "<table:table-row/",
                        "<table:table-row-group", "<table:table-header-rows",
                        "<table:table-rows", "</table:table>"))
        if (m > 0) {
          head <- text_of(1, m - 1)
          open <- regmatches(head, regexpr("^<table:table\\b[^>]*>", head, perl = TRUE, useBytes = TRUE))
          name <- sub('^.*\\stable:name="([^"]*)".*$', "\\1", open, useBytes = TRUE)
          Encoding(name) <- "UTF-8"
          tb <- list(name = .xml_unescape(name), head = head,
                     blocks = data.frame(file = character(0), xml = character(0), rows = numeric(0)))
          drop_to(m)
          state <- "rows"
        }
      }
      if (state == "rows") {
        end <- grepRaw("</table:table>", buf, fixed = TRUE)
        if (length(end)) {
          emit(text_of(1, end - 1))
          finish_table()
          drop_to(end + nchar("</table:table>"))
          state <- "between"
          again <- TRUE
        } else {
          ends <- grepRaw("</table:table-row>", buf, fixed = TRUE, all = TRUE)
          if (length(ends)) {
            cut <- ends[length(ends)] + nchar("</table:table-row>") - 1
            emit(text_of(1, cut))
            drop_to(cut + 1)
          }
        }
      }
    }
    if (eof || state == "done") break
  }
  if (!is.null(tb)) stop("the sheet ", tb$name, " does not end")
  stats::setNames(lapply(tables, `[[`, "blocks"), vapply(tables, `[[`, "", "name"))
}

# The blocks of an OpenDocument spreadsheet too large to read whole, made once
# per file and session (see .ods_split_tables()); NULL when its XML is not
# larger than .xlsx_max_sheet_bytes() or cannot be split.
.ods_split_cache <- new.env(parent = emptyenv())
.ods_split <- function(path) {
  size <- .ods_xml_size(path)
  if (is.na(size) || size <= .xlsx_max_sheet_bytes()) return(NULL)
  key <- paste(normalizePath(path, winslash = "/", mustWork = FALSE), file.mtime(path),
               .xlsx_max_sheet_bytes())
  if (exists(key, envir = .ods_split_cache, inherits = FALSE))
    return(get(key, envir = .ods_split_cache, inherits = FALSE))
  out <- .ods_split_tables(path)
  assign(key, out, envir = .ods_split_cache)
  out
}

# The names of an OpenDocument spreadsheet's sheets, also of one too large to
# read whole.
.ods_sheets_safe <- function(path) {
  split <- .ods_split(path)
  if (!is.null(split)) return(names(split))
  readODS::list_ods_sheets(path)
}

# readODS::read_ods() for any .ods or .fods file: a file whose XML is too large
# to read whole is read in blocks (.ods_read_blocks()).
.read_ods_safe <- function(path, sheet = 1, ...) {
  split <- .ods_split(path)
  if (is.null(split)) return(readODS::read_ods(path, sheet = sheet, ...))
  i <- if (is.numeric(sheet)) sheet else match(sheet, names(split))
  if (is.na(i) || i > length(split)) stop("no sheet ", sheet, " in ", basename(path))
  .ods_read_blocks(split[[i]], ...)
}

# A sheet of an OpenDocument spreadsheet split into blocks (`blocks`, see
# .ods_split_tables()) read as readODS::read_ods() reads the whole sheet: the
# text of its rows `skip + 1` to `n_max + 1` (readODS counts both from the
# first row), from the first column to the last with a text, without the
# empty rows at the end; the first row as the names; the types guessed by
# minty::type_convert() from the first `guess_max` rows, as readODS does.
.ods_read_blocks <- function(blocks, col_names = TRUE, col_types = NULL, na = "",
                             skip = 0, n_max = Inf, guess_max = min(1000, n_max),
                             trim_ws = TRUE, .name_repair = "unique", ...) {
  min_row <- skip + 1
  max_row <- if (is.finite(n_max)) n_max + 1 else Inf
  ends <- cumsum(blocks$rows)
  starts <- ends - blocks$rows + 1
  use <- which(ends >= min_row & starts <= max_row)
  parts <- lapply(use, function(k) {
    from <- max(min_row, starts[k]) - starts[k] + 1
    to <- min(max_row, ends[k]) - starts[k] + 1
    d <- readODS::read_ods(blocks$file[k], sheet = 1, col_names = FALSE, col_types = NA,
                           skip = from - 1, n_max = if (is.finite(to)) to - 1 else Inf,
                           .name_repair = "minimal")
    list(d = as.matrix(as.data.frame(d)), rows = to - from + 1)
  })
  # the rows of each block, also its empty rows at the end, up to the last
  # block with a text
  has <- vapply(parts, function(p) nrow(p$d) > 0 && ncol(p$d) > 0, TRUE)
  if (!any(has)) return(dplyr::as_tibble(data.frame()))
  parts <- parts[seq_len(max(which(has)))]
  ncols <- max(vapply(parts, function(p) if (nrow(p$d)) ncol(p$d) else 0L, 0L))
  pad <- function(m, nrow) {
    out <- matrix("", nrow = nrow, ncol = ncols)
    if (nrow(m) && ncol(m)) out[seq_len(nrow(m)), seq_len(ncol(m))] <- m
    out
  }
  last <- length(parts)
  strings <- do.call(rbind, lapply(seq_along(parts), function(i)
    pad(parts[[i]]$d, if (i < last) parts[[i]]$rows else nrow(parts[[i]]$d))))
  # (the columns: each block's read has readODS's columns of its rows, up to
  # the last cell with a value, also an empty text; so has their widest)
  res <- as.data.frame(strings)
  repair <- function(nm, how) {
    names(dplyr::as_tibble(stats::setNames(rep(list(logical(0)), length(nm)), nm),
                           .name_repair = how))
  }
  if (nrow(res) == 1 && isTRUE(col_names)) {
    nm <- repair(as.character(res[1, ]), .name_repair)
    res <- as.data.frame(matrix(NA_character_, nrow = 0, ncol = length(nm)))
    colnames(res) <- nm
  } else {
    nm <- if (isTRUE(col_names)) as.character(res[1, ]) else rep("", ncol(res))
    if (isTRUE(col_names)) res <- res[-1, , drop = FALSE]
    rownames(res) <- NULL
    colnames(res) <- repair(nm, .name_repair)
    if (!isTRUE(is.na(col_types)) && nrow(res) > 0) {
      # readODS's own type guesser (minty, which readODS imports)
      type_convert <- getExportedValue("minty", "type_convert")
      res <- type_convert(df = res, col_types = col_types, verbose = FALSE, na = na,
                          trim_ws = trim_ws, guess_max = guess_max)
    }
  }
  if (trim_ws && ncol(res) >= 1) colnames(res) <- trimws(colnames(res), whitespace = "[\\h\\v]")
  dplyr::as_tibble(res, .name_repair = .name_repair)
}

# Inspects the sheets of an OpenDocument spreadsheet too large to read whole
# (see .ods_split()) block by block: the same facts as .dv_ods_inspect(), from
# trees of one block at a time.
.ods_inspect_blocks <- function(split) {
  colored <- NULL
  sheets <- lapply(names(split), function(nm) {
    b <- split[[nm]]
    offset <- 0
    facts <- lapply(seq_len(nrow(b)), function(k) {
      doc <- xml2::read_xml(b$xml[k], options = "HUGE")
      if (is.null(colored)) colored <<- .dv_ods_colored_styles(doc)
      tbl <- xml2::xml_find_first(doc, "//*[local-name()='spreadsheet']/*[local-name()='table']")
      f <- .dv_ods_sheet_facts(tbl, colored, offset)
      offset <<- offset + b$rows[k]
      rm(doc)
      f
    })
    .dv_ods_facts_combine(facts, nm)
  })
  list(sheets = sheets)
}
