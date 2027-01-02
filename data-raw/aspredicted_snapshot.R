# A snapshot of public AsPredicted preregistrations, made from their PDF files
# (https://aspredicted.org/<code>.pdf), so metacheck can look preregistrations
# up without asking AsPredicted or ResearchBox each time. AsPredicted has no
# list or bulk download; 6,070 PDFs were downloaded in July 2024, the others
# come from the Internet Archive and aspredicted.org (steps list, targets,
# download). The other steps make no request to any website; api_check is
# only run by hand (see there).
#
#   Rscript data-raw/aspredicted_snapshot.R read [folder]  # the text of each PDF (~20 min; resumes)
#   Rscript data-raw/aspredicted_snapshot.R parse          # one row per preregistration, one per question
#   Rscript data-raw/aspredicted_snapshot.R check          # how complete and correct the reading is
#   Rscript data-raw/aspredicted_snapshot.R sample [n]     # files to check by hand (n per stratum)
#   Rscript data-raw/aspredicted_snapshot.R compare <aspredicted.RData>  # against the 2024 table
#   Rscript data-raw/aspredicted_snapshot.R build          # the public and the private tables
#   Rscript data-raw/aspredicted_snapshot.R api_check [n]  # compare n records with ResearchBox's API
#   Rscript data-raw/aspredicted_snapshot.R list [day]     # the Internet Archive's index of addresses (since a day)
#   Rscript data-raw/aspredicted_snapshot.R targets        # the PDF addresses not read yet
#   Rscript data-raw/aspredicted_snapshot.R download archive|aspredicted|backup|backup2 [n]  # the PDFs, one source per run
#   Rscript data-raw/aspredicted_snapshot.R process [once] # read, parse and check PDFs as they arrive; then delete them
#   Rscript data-raw/aspredicted_snapshot.R update [n]     # the new preregistrations: ResearchBox's API, else their PDF (daily)
#
# After the first build, the update step adds what AsPredicted adds to its
# backup at the Internet Archive: it downloads each PDF of the backup it has
# not seen, reads its AsPredicted number and code, and asks ResearchBox's API
# for those whose number is not in the table (at most n a day), or reads them
# from their PDF when the API cannot be used. The snapshots' update.sh runs it
# every day on the EOSC computer.
#
# A first build: list, targets, then two download runs (one per source) and
# a process run at the same time, then build. The PDFs are not kept: parts/
# holds all that parsing needs. A record with a clear mistake (check_record())
# is left out of the tables, and its PDF kept in review/.
#
# How a PDF is read. Every PDF was made by AsPredicted with tFPDF 1.24, which
# writes each line of text as one string in UTF-16, with its font and
# position. The read step takes these strings straight from the PDF's page
# contents, so the text is exactly the characters AsPredicted wrote, with
# every space, also characters the embedded font cannot show; poppler's text
# (pdftools::pdf_text()) is kept beside it, only to check that nothing is
# lost. Bold lines are the form's own words (the questions, "Author(s)"),
# regular lines the authors' answers; the line at the foot of each page (the
# form version and the PDF's address) and the time of creation and of making
# public (right column) are taken apart. The lines of an answer are joined as
# tFPDF broke them: a line that ended because the next word did not fit is
# joined with a space; a line that ended earlier ended at a line break the
# author typed ("\n"), and an empty line between lines (a jump of two line
# heights or more) is an empty line the author typed. A break the author typed
# where the next word would not have fit anyway cannot be told apart from an
# automatic one, and becomes a space.
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under
# aspredicted/:
#   parts/part_<n>.rds   the text strings of 200 PDFs each (read; a stopped
#                        run goes on with the PDFs not yet read)
#   parsed.rds           records, questions, authors and layout (parse)
#   check/               accuracy tables and summary.txt (check)
#   handcheck/           for each sampled PDF, poppler's text beside the
#                        fields read (sample)
#   compare/             the comparison with the 2024 table (compare)
#   aspredicted.rds, .tsv.gz, .parquet           the public table (build)
#   aspredicted_questions.rds, .parquet           every question and answer (build)
#   private/aspredicted_private.rds, .parquet    authors' names and e-mail
#                        addresses, and the text of public columns before
#                        e-mail addresses were removed; never published
#   private/aspredicted_authors.rds              one row per author
#
# The public table has the columns of metacheck's aspredicted_info(), except
# AP_authors (names, universities and e-mail addresses), which is in the
# private table, as registries/private.R of the snapshots does for other
# registries: personal contact information is kept apart, and e-mail
# addresses in other text are replaced by "[e-mail address removed]".

args <- commandArgs(TRUE)
step <- if (length(args)) args[1] else "parse"
# (step "none" defines the functions and runs no step, to use them elsewhere)
dir <- Sys.getenv("METACHECK_SNAPSHOT_DIR", getOption("metacheck.snapshot.dir", "~/metacheck_snapshots"))
dir <- file.path(path.expand(trimws(dir)), "aspredicted")
dir.create(file.path(dir, "parts"), recursive = TRUE, showWarnings = FALSE)
log_line <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n")
# metacheck's own reading of AsPredicted (R/archive-aspredicted.R): the words that
# identify each question, and its way of writing times and dates
use_metacheck <- function() {
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  for (f in c(".ap_questions", ".ap_api_time", ".ap_iso_date")) assign(f, getFromNamespace(f, "metacheck"), globalenv())
}
# the wording of two questions in the forms of November 2015 (versions 1.01
# to 1.03), which metacheck's words do not match
ap_questions_2015 <- c(AP_hypotheses = "main hypothesis tested", AP_analyses = "specify the analyses to be used")
# the field of a question, from its wording (NA when not recognised)
question_field <- function(qtext) {
  words <- c(.ap_questions, ap_questions_2015)
  hit <- names(words)[vapply(words, grepl, logical(1), x = tolower(qtext), fixed = TRUE)]
  if (length(hit)) hit[1] else NA_character_
}

# the folder of the PDFs, named <code>.pdf, read and never changed
pdf_dir <- Sys.getenv("ASPREDICTED_PDF_DIR", "P:/as_predicted_preregistrations")

# ---------------------------------------------------------------------------
# Reading a PDF made with tFPDF: objects, fonts and the text strings
# ---------------------------------------------------------------------------

raw_text <- function(b) {
  b[b == as.raw(0) | b > as.raw(126)] <- charToRaw("?")
  rawToChar(b)
}

# The byte offset of each object, from the cross-reference table
pdf_offsets <- function(raw) {
  n <- length(raw)
  tail_txt <- raw_text(raw[max(1, n - 100):n])
  sx <- suppressWarnings(as.numeric(sub("(?s).*startxref\\s+([0-9]+)\\s+%%EOF.*", "\\1", tail_txt, perl = TRUE)))
  if (is.na(sx) || sx >= n) stop("no cross-reference table")
  xr <- raw_text(raw[(sx + 1):n])
  if (!startsWith(xr, "xref")) stop("no cross-reference table at startxref")
  lines <- trimws(strsplit(sub("(?s)trailer.*", "", xr, perl = TRUE), "\r\n|\r|\n")[[1]])
  out <- numeric(0)
  h <- 2
  while (h <= length(lines)) {
    p <- suppressWarnings(as.integer(strsplit(lines[h], " ")[[1]]))
    if (length(p) != 2 || anyNA(p)) break
    ent <- lines[h + seq_len(p[2])]
    use <- grepl(" n$", ent)
    out[as.character(p[1] + seq_len(p[2])[use] - 1)] <- as.numeric(substr(ent[use], 1, 10))
    h <- h + p[2] + 1
  }
  out
}

# One object: its dictionary as text and its stream, decompressed
pdf_object <- function(raw, offsets, num) {
  off <- offsets[as.character(num)]
  if (is.na(off)) stop("object ", num, " not found")
  seg <- raw[(off + 1):min(length(raw), off + 6000)]
  st <- grepRaw("stream\r?\n", seg)
  eo <- grepRaw("endobj", seg)
  has_stream <- length(st) && (!length(eo) || st < eo)
  cut <- if (has_stream) st - 1 else if (length(eo)) eo - 1 else length(seg)
  dict <- raw_text(seg[seq_len(cut)])
  stream <- NULL
  if (has_stream) {
    len <- as.numeric(sub("(?s).*/Length ([0-9]+).*", "\\1", dict, perl = TRUE))
    nl <- grepRaw("\n", seg[st:(st + 10)])[1] + st - 1
    from <- off + nl + 1
    stream <- raw[from:(from + len - 1)]
    if (grepl("/FlateDecode", dict, fixed = TRUE)) stream <- memDecompress(stream, type = "gzip")
  }
  list(dict = dict, stream = stream)
}

ref <- function(dict, key) {
  m <- regmatches(dict, regexpr(paste0("/", key, "\\s*\\[?\\s*([0-9]+) 0 R"), dict))
  if (!length(m)) return(NA_integer_)
  as.integer(sub(".*?([0-9]+) 0 R$", "\\1", m))
}

# The widths of the characters of a CID font (/W, and /DW for the others),
# in thousandths of the font size, by character code
cid_widths <- function(dict) {
  dw <- suppressWarnings(as.numeric(sub("(?s).*/DW ([0-9.]+).*", "\\1", dict, perl = TRUE)))
  if (is.na(dw)) dw <- 1000
  w <- numeric(0)
  wtxt <- sub("(?s).*/W\\s*\\[(.*)\\]\\s*/CIDToGIDMap.*", "\\1", dict, perl = TRUE)
  if (!identical(wtxt, dict)) {
    tok <- regmatches(wtxt, gregexpr("\\[|\\]|[0-9.]+", wtxt))[[1]]
    i <- 1
    while (i < length(tok)) {
      c1 <- as.numeric(tok[i])
      if (tok[i + 1] == "[") {
        j <- i + 2
        k <- 0
        while (tok[j] != "]") {
          w[as.character(c1 + k)] <- as.numeric(tok[j])
          k <- k + 1
          j <- j + 1
        }
        i <- j + 1
      } else {
        w[as.character(as.numeric(tok[i]):as.numeric(tok[i + 1]))] <- as.numeric(tok[i + 2])
        i <- i + 3
      }
    }
  }
  list(w = w, dw = dw)
}

# The bytes of a PDF string without its escapes (\\ \( \) \r \n \t \b \f \ddd)
unescape_literal <- function(b) {
  v <- as.integer(b)
  if (!any(v == 92L)) return(b)
  out <- integer(length(v))
  n <- 0L
  i <- 1L
  while (i <= length(v)) {
    if (v[i] != 92L || i == length(v)) { n <- n + 1L; out[n] <- v[i]; i <- i + 1L; next }
    nx <- v[i + 1L]
    if (nx >= 48L && nx <= 55L) {
      j <- i + 1L
      val <- 0L
      while (j <= length(v) && j <= i + 3L && v[j] >= 48L && v[j] <= 55L) { val <- val * 8L + v[j] - 48L; j <- j + 1L }
      n <- n + 1L; out[n] <- val %% 256L
      i <- j
      next
    }
    n <- n + 1L
    out[n] <- switch(as.character(nx), "110" = 10L, "114" = 13L, "116" = 9L, "98" = 8L, "102" = 12L, nx)
    i <- i + 2L
  }
  as.raw(out[seq_len(n)])
}

# The fonts of a page's resources: base font, whether two-byte (Type0), widths
pdf_fonts <- function(raw, offsets, res_dict) {
  fd <- sub("(?s).*/Font\\s*<<(.*?)>>.*", "\\1", res_dict, perl = TRUE)
  if (identical(fd, res_dict)) return(list())
  m <- regmatches(fd, gregexpr("/([A-Za-z0-9_.+-]+)\\s+([0-9]+) 0 R", fd))[[1]]
  out <- list()
  for (x in m) {
    fo <- pdf_object(raw, offsets, as.integer(sub(".*\\s([0-9]+) 0 R$", "\\1", x)))
    type0 <- grepl("/Subtype\\s*/Type0", fo$dict)
    widths <- list(w = numeric(0), dw = 500)
    if (type0) {
      d <- ref(fo$dict, "DescendantFonts")
      if (!is.na(d)) widths <- cid_widths(pdf_object(raw, offsets, d)$dict)
    } else {
      fc <- suppressWarnings(as.numeric(sub("(?s).*/FirstChar ([0-9]+).*", "\\1", fo$dict, perl = TRUE)))
      wt <- sub("(?s).*/Widths\\s*\\[([^]]*)\\].*", "\\1", fo$dict, perl = TRUE)
      if (!is.na(fc) && !identical(wt, fo$dict)) {
        wv <- as.numeric(strsplit(trimws(wt), "\\s+")[[1]])
        widths <- list(w = stats::setNames(wv, fc + seq_along(wv) - 1), dw = 0)
      }
    }
    out[[sub("^/([^ ]+)\\s.*", "\\1", x)]] <- list(
      base = sub("(?s).*/BaseFont\\s*/([^ /\n\r>]+).*", "\\1", fo$dict, perl = TRUE),
      type0 = type0, w = widths$w, dw = widths$dw)
  }
  out
}

# The character codes of a text in a font: UTF-16 code units for a two-byte
# font, else single bytes of Windows-1252
text_codes <- function(text, type0) {
  r <- iconv(text, "UTF-8", if (type0) "UTF-16BE" else "CP1252", toRaw = TRUE)[[1]]
  if (is.null(r)) return(utf8ToInt(text))
  if (type0) as.integer(r[c(TRUE, FALSE)]) * 256L + as.integer(r[c(FALSE, TRUE)]) else as.integer(r)
}

# The width of a text as tFPDF measured it to break lines: a character the
# font does not have (a tab, U+2028, a sign from another script; listed
# without a width in the PDF, which shows it with the default width) counts
# as nothing, as tFPDF's table of widths holds 0 for it. Measured so, no line
# of the 6,070 PDFs is wider than tFPDF's limit; with the default width, 148
# were.
text_width <- function(text, font, size) {
  if (is.null(font) || !nzchar(text)) return(0)
  w <- font$w[as.character(text_codes(text, font$type0))]
  w[is.na(w)] <- if (font$type0) 0 else font$dw
  sum(w) * size / 1000
}

# The text a page's content shows, one row per string (or per TJ array):
# position, font, size and text
content_items <- function(cs, fonts) {
  sp <- which(cs == as.raw(0x28) | cs == as.raw(0x29) | cs == as.raw(0x5c))
  starts <- integer(0)
  ends <- integer(0)
  inside <- FALSE
  depth <- 0
  skip <- -1
  s <- 0
  for (p in sp) {
    if (p == skip) next
    b <- cs[p]
    if (!inside) {
      if (b == as.raw(0x28)) { inside <- TRUE; depth <- 1; s <- p }
      next
    }
    if (b == as.raw(0x5c)) { skip <- p + 1; next }
    if (b == as.raw(0x28)) depth <- depth + 1 else {
      depth <- depth - 1
      if (depth == 0) { starts <- c(starts, s); ends <- c(ends, p); inside <- FALSE }
    }
  }
  if (inside) stop("a string in the page content does not end")
  n <- length(starts)
  segs <- character(n + 1)
  prev <- 0
  for (k in seq_len(n)) {
    segs[k] <- if (starts[k] - 1 >= prev + 1) raw_text(cs[(prev + 1):(starts[k] - 1)]) else ""
    prev <- ends[k]
  }
  segs[n + 1] <- if (length(cs) >= prev + 1) raw_text(cs[(prev + 1):length(cs)]) else ""
  num <- "(-?[0-9.]+)"
  font <- NA_character_
  size <- NA_real_
  x <- NA_real_
  y <- NA_real_
  in_array <- FALSE
  rows <- list()
  cur <- NULL
  for (k in seq_len(n)) {
    o <- segs[k]
    tf <- regmatches(o, gregexpr(paste0("/([A-Za-z0-9_.+-]+)\\s+", num, "\\s+Tf"), o))[[1]]
    if (length(tf)) {
      last <- tail(tf, 1)
      font <- sub("^/([^ ]+)\\s.*", "\\1", last)
      size <- as.numeric(sub(paste0(".*\\s", num, "\\s+Tf$"), "\\1", last))
    }
    td <- regmatches(o, gregexpr(paste0(num, "\\s+", num, "\\s+Td"), o))[[1]]
    if (length(td)) {
      v <- as.numeric(strsplit(sub("\\s*Td$", "", tail(td, 1)), "\\s+")[[1]])
      x <- v[1]
      y <- v[2]
    }
    if (grepl("\\[[^]]*$", o)) in_array <- TRUE
    fi <- fonts[[font]]
    len <- ends[k] - starts[k] - 1
    b <- if (len > 0) unescape_literal(cs[(starts[k] + 1):(ends[k] - 1)]) else raw(0)
    if (isTRUE(fi$type0)) {
      if (length(b) %% 2 == 1) b <- c(b, as.raw(0))
      txt <- iconv(list(b), "UTF-16BE", "UTF-8")
      if (is.na(txt)) txt <- intToUtf8(as.integer(b[c(TRUE, FALSE)]) * 256L + as.integer(b[c(FALSE, TRUE)]))
    } else {
      txt <- iconv(list(b), "CP1252", "UTF-8")
      if (is.na(txt)) txt <- iconv(list(b), "latin1", "UTF-8")
    }
    if (in_array && !is.null(cur)) {
      cur$text <- paste0(cur$text, txt)
    } else {
      cur <- list(x = x, y = y, font = font, size = size, text = txt)
    }
    if (in_array && grepl("^[^[]*\\]\\s*TJ", segs[k + 1])) in_array <- FALSE
    if (!in_array) {
      rows[[length(rows) + 1]] <- cur
      cur <- NULL
    }
  }
  if (!length(rows)) return(NULL)
  data.frame(x = vapply(rows, `[[`, 0, "x"), y = vapply(rows, `[[`, 0, "y"),
             font = vapply(rows, `[[`, "", "font"), size = vapply(rows, `[[`, 0, "size"),
             text = vapply(rows, `[[`, "", "text"))
}

# Every text string of a PDF, page by page, with its fonts, the document
# information, and the number of images on each page
pdf_items <- function(file) {
  raw <- readBin(file, "raw", file.size(file))
  offsets <- pdf_offsets(raw)
  trailer <- raw_text(raw[max(1, length(raw) - 400):length(raw)])
  root <- as.integer(sub("(?s).*/Root ([0-9]+) 0 R.*", "\\1", trailer, perl = TRUE))
  info_num <- suppressWarnings(as.integer(sub("(?s).*/Info ([0-9]+) 0 R.*", "\\1", trailer, perl = TRUE)))
  pages_d <- pdf_object(raw, offsets, ref(pdf_object(raw, offsets, root)$dict, "Pages"))$dict
  kids_txt <- sub("(?s).*/Kids\\s*\\[(.*?)\\].*", "\\1", pages_d, perl = TRUE)
  kids <- as.integer(sub(" 0 R", "", regmatches(kids_txt, gregexpr("[0-9]+ 0 R", kids_txt))[[1]]))
  mb <- as.numeric(strsplit(trimws(sub("(?s).*/MediaBox\\s*\\[([^]]*)\\].*", "\\1", pages_d, perl = TRUE)), "\\s+")[[1]])
  all <- list()
  fonts_all <- list()
  images <- integer(length(kids))
  for (pg in seq_along(kids)) {
    pd <- pdf_object(raw, offsets, kids[pg])$dict
    rnum <- ref(pd, "Resources")
    rd <- if (!is.na(rnum)) pdf_object(raw, offsets, rnum)$dict else pd
    fonts <- pdf_fonts(raw, offsets, rd)
    for (nm in names(fonts)) fonts_all[[nm]] <- fonts[[nm]]
    ctxt <- regmatches(pd, regexpr("/Contents\\s*(\\[[^]]*\\]|[0-9]+ 0 R)", pd))
    cnums <- as.integer(sub(" 0 R", "", regmatches(ctxt, gregexpr("[0-9]+ 0 R", ctxt))[[1]]))
    cs <- do.call(c, lapply(cnums, \(cn) c(pdf_object(raw, offsets, cn)$stream, as.raw(10))))
    images[pg] <- length(regmatches(raw_text(cs), gregexpr("/[A-Za-z0-9]+ Do\\b", raw_text(cs)))[[1]])
    it <- content_items(cs, fonts)
    if (!is.null(it)) {
      it$page <- pg
      all[[length(all) + 1]] <- it
    }
  }
  items <- do.call(rbind, all)
  if (!is.null(items)) items$base <- vapply(items$font, \(f) fonts_all[[f]]$base %||% NA_character_, "")
  list(items = items, fonts = fonts_all, pages = length(kids), mediabox = mb, images = images,
       info = if (!is.na(info_num)) pdf_object(raw, offsets, info_num)$dict else NA_character_)
}

# ---------------------------------------------------------------------------
# 1. read: the strings of each PDF and poppler's text, 200 PDFs a part
# ---------------------------------------------------------------------------
if (step == "read") {
  if (length(args) > 1) pdf_dir <- args[2]
  files <- sort(list.files(pdf_dir, "\\.pdf$", full.names = TRUE))
  codes <- sub("\\.pdf$", "", basename(files))
  done_files <- list.files(file.path(dir, "parts"), "^part_\\d+\\.txt$", full.names = TRUE)
  done <- unlist(lapply(done_files, readLines, warn = FALSE))
  todo <- which(!codes %in% done)
  log_line(length(files), "PDFs in", pdf_dir, "-", length(done), "read before,", length(todo), "to read")
  n_part <- length(done_files)
  t0 <- Sys.time()
  for (start in seq(1, length(todo), by = 200)) {
    if (!length(todo)) break
    idx <- todo[start:min(length(todo), start + 199)]
    part <- lapply(idx, \(i) {
      f <- files[i]
      r <- tryCatch(pdf_items(f), error = \(e) list(error = conditionMessage(e)))
      r$code <- codes[i]
      r$file <- f
      r$file_size <- file.size(f)
      r$file_mtime <- format(file.mtime(f), "%Y-%m-%d %H:%M:%S")
      r$poppler <- tryCatch(pdftools::pdf_text(f), error = \(e) NA_character_)
      r$poppler_info <- tryCatch(pdftools::pdf_info(f)[c("pages", "created", "keys")], error = \(e) NULL)
      r
    })
    names(part) <- codes[idx]
    n_part <- n_part + 1
    path <- file.path(dir, "parts", sprintf("part_%04d", n_part))
    saveRDS(part, paste0(path, ".rds"))
    # the list of codes is written after the part, so a stop in between reads
    # those PDFs again (the old part is then replaced by a later number)
    writeLines(codes[idx], paste0(path, ".txt"))
    log_line("part", n_part, "-", start + length(idx) - 1, "of", length(todo), "-",
             format(round(difftime(Sys.time(), t0, units = "mins"), 1)))
  }
  log_line("done")
}

# ---------------------------------------------------------------------------
# 2. parse: the fields of each preregistration
# ---------------------------------------------------------------------------

load_parts <- function() {
  txt <- sort(list.files(file.path(dir, "parts"), "^part_\\d+\\.txt$", full.names = TRUE))
  parts <- lapply(sub("\\.txt$", ".rds", txt), readRDS)
  x <- do.call(c, parts)
  x[!duplicated(names(x), fromLast = TRUE)]
}

# the heading of the authors: "Author(s)", and in the form of 2026 "Author" or
# "Authors"
author_heads <- c("Author(s)", "Authors", "Author")

footer_rx <- "^(Version of AsPredicted Questions:|Available at |\\(Permanently +archived at |https?://\\S*aspredicted\\.org/)"

# The lines of a PDF: footer, title and right column taken apart; the body as
# lines (page, y, bold or not, text, width)
pdf_lines <- function(r) {
  it <- r$items
  it$bold <- grepl("bold", it$base, ignore.case = TRUE)
  it$width <- mapply(\(t, f, s) text_width(t, r$fonts[[f]], s), it$text, it$font, it$size)
  it$footer <- it$y < 30 & (grepl(footer_rx, it$text, ignore.case = TRUE) | it$size < 8)
  body_size <- 8
  it$title <- it$page == 1 & it$size > body_size
  it$right <- it$page == 1 & !it$footer & !it$title & it$x > r$mediabox[3] / 2
  it
}

# How the lines of a block are joined (see the top of the script): lines is a
# data frame of page, y, text, width, font, size in reading order
join_lines <- function(lines, fonts, lay) {
  if (!nrow(lines)) return(list(text = NA_character_, breaks = character(0), margin = numeric(0), detail = NULL))
  out <- lines$text[1]
  kinds <- character(0)
  margin <- numeric(0)
  prev_end <- character(0)
  next_start <- character(0)
  for (i in seq_len(nrow(lines))[-1]) {
    p <- lines[i - 1, ]
    q <- lines[i, ]
    if (p$page == q$page) {
      blanks <- round((p$y - q$y) / lay$h) - 1
    } else {
      blanks <- floor((p$y - lay$ylow) / lay$h + 1e-6) + round((lay$ytop - q$y) / lay$h)
    }
    f <- fonts[[q$font]]
    first <- sub(" .*", "", q$text)
    need <- p$width + text_width(" ", f, q$size) + text_width(first, f, q$size)
    if (blanks > 0) {
      sep <- strrep("\n", blanks + 1)
      kind <- "empty line"
    } else if (blanks < 0) {
      sep <- "\n"
      kind <- "overlap"
    } else if (!grepl(" ", p$text, fixed = TRUE) && !startsWith(q$text, " ") &&
               p$width + text_width(substr(q$text, 1, 1), f, q$size) > lay$wmax) {
      # a line without a space that tFPDF cut inside a word (a long link)
      sep <- ""
      kind <- "word cut"
    } else if (need > lay$wmax && grepl(" $", p$text)) {
      # tFPDF drops the space where it wraps, so a wrapped line ends in a
      # space only where the author typed two spaces (0.1% of the spaces
      # between words); a line break typed after a space is far more common
      # (a tenth of all line breaks), so the line is taken to end there
      sep <- "\n"
      kind <- "line break after a space"
    } else if (need > lay$wmax) {
      sep <- " "
      kind <- "wrap"
    } else {
      sep <- "\n"
      kind <- "line break"
    }
    kinds <- c(kinds, kind)
    margin <- c(margin, need - lay$wmax)
    prev_end <- c(prev_end, substring(p$text, nchar(p$text) - 19))
    next_start <- c(next_start, substr(q$text, 1, 20))
    out <- paste0(out, sep, q$text)
  }
  detail <- if (length(kinds)) data.frame(kind = kinds, margin = margin, prev_end = prev_end, next_start = next_start)
  list(text = out, breaks = kinds, margin = margin, detail = detail)
}

# AsPredicted's "07/15/2021 10:18 AM (PT)", "2025/06/06 - 08:08 PM (PT)" (PDFs
# since late 2024) or "03/01/2016" as metacheck writes it ("2021/07/15 10:18
# (PT)", "2016/03/01")
ap_time <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NA_character_)
  x <- trimws(x)
  m <- regmatches(x, regexec("^([0-9]{4})/([0-9]{2})/([0-9]{2}) - ([0-9]{1,2}):([0-9]{2}) ([AP]M)( \\(PT\\))?$", x))[[1]]
  if (length(m) == 8) {
    hour <- as.integer(m[5]) %% 12 + if (m[7] == "PM") 12 else 0
    return(sprintf("%s/%s/%s %02d:%s (PT)", m[2], m[3], m[4], hour, m[6]))
  }
  t <- .ap_api_time(trimws(sub("\\(PT\\)$", "", x)))
  if (!identical(t, trimws(sub("\\(PT\\)$", "", x)))) return(t)
  m <- regmatches(x, regexec("^([0-9]{2})/([0-9]{2})/([0-9]{4})$", x))[[1]]
  if (length(m) == 4) return(paste(m[4], m[2], m[3], sep = "/"))
  x
}

# One author line, "Name (University) - e-mail", in its parts
split_author <- function(line) {
  email <- NA_character_
  rest <- line
  m <- regmatches(line, regexec("^(.*) - ([^ ]+@[^ ]+)$", line))[[1]]
  if (length(m) == 3) { rest <- m[2]; email <- m[3] }
  name <- rest
  aff <- NA_character_
  if (grepl("\\)$", rest)) {
    # the last group in brackets, counting nested brackets back from the end
    ch <- strsplit(rest, "")[[1]]
    depth <- 0
    for (k in rev(seq_along(ch))) {
      if (ch[k] == ")") depth <- depth + 1
      if (ch[k] == "(") depth <- depth - 1
      if (depth == 0) break
    }
    if (depth == 0 && k > 1) {
      name <- trimws(paste(ch[seq_len(k - 1)], collapse = ""))
      aff <- paste(ch[(k + 1):(length(ch) - 1)], collapse = "")
    }
  }
  data.frame(name = name, affiliation = aff, email = email, line = line)
}

parse_one <- function(r, lay_all) {
  code <- r$code
  rec <- list(id = code)
  problems <- character(0)
  if (!is.null(r$error) || is.null(r$items)) {
    rec$problems <- paste("not read:", r$error %||% "no text")
    return(list(record = rec))
  }
  it <- pdf_lines(r)
  # the foot of each page
  foot <- it[it$footer, ]
  foot <- foot[order(foot$page, -foot$y, foot$x), ]
  foot_pages <- split(foot, foot$page)
  foot_txt <- vapply(foot_pages, \(f) paste(vapply(split(f, -f$y), \(l) paste(l$text[order(l$x)], collapse = ""), ""),
                                           collapse = "\n"), "")
  rec$footer_text <- unname(foot_txt[1])
  if (length(unique(gsub("[0-9]", "", foot_txt))) > 1) problems <- c(problems, "footer differs between pages")
  v <- regmatches(foot_txt, regexpr("Version of AsPredicted Questions: *[0-9.]+", foot_txt))
  rec$AP_version <- if (length(v)) unname(sub(".*: *", "", v[1])) else NA_character_
  if (length(unique(v)) > 1) problems <- c(problems, "form version differs between pages")
  if (length(v) < length(foot_txt)) problems <- c(problems, "a page without the form version")
  u <- regmatches(foot_txt[1], regexpr("Available at +\\S+", foot_txt[1]))
  rec$footer_url <- if (length(u)) unname(sub("^Available at +", "", u)) else NA_character_
  a <- regmatches(foot_txt[1], regexpr("archived at +\\S+?\\)", foot_txt[1]))
  rec$footer_archive_url <- if (length(a)) unname(sub("\\)$", "", sub("^archived at +", "", a))) else NA_character_
  if (!is.na(rec$footer_url) && tolower(sub("\\.pdf$", "", basename(rec$footer_url))) != tolower(code))
    problems <- c(problems, "the PDF's own address names another code")
  # the title (larger letters; a long title takes two lines or more)
  tl <- it[it$title, ]
  tl <- tl[order(-tl$y, tl$x), ]
  title_raw <- if (nrow(tl)) paste(vapply(split(tl, -tl$y), \(l) paste(l$text[order(l$x)], collapse = ""), ""),
                                   collapse = " ") else NA_character_
  rec$title_lines <- length(unique(tl$y))
  num <- regmatches(title_raw, regexpr("\\(#[0-9]+\\)\\s*$", title_raw))
  rec$AP_number <- if (length(num)) gsub("[^0-9]", "", num) else NA_character_
  rec$title <- trimws(sub("\\s*\\(#[0-9]+\\)\\s*$", "", title_raw))
  rec$AP_title <- rec$title
  if (is.na(rec$AP_number)) problems <- c(problems, "no AsPredicted number after the title")
  # the right column: "Created:", "Public:" or "Made public:" and their times
  rc <- it[it$right, ]
  labels <- rc[rc$bold, ]
  values <- list()
  for (k in seq_len(nrow(labels))) {
    lab <- trimws(labels$text[k])
    val <- rc[!rc$bold & abs(rc$y - labels$y[k]) < 0.5 & rc$x > labels$x[k], ]
    values[[lab]] <- paste(val$text[order(val$x)], collapse = " ")
  }
  if (any(!rc$bold & !vapply(seq_len(nrow(rc)), \(k) any(abs(labels$y - rc$y[k]) < 0.5), TRUE)))
    problems <- c(problems, "text in the right column without a label")
  rec$right_labels <- paste(names(values), collapse = " | ")
  # PDFs made since late 2024 have "Pre-registered on:" and no public date
  created_raw <- values[["Created:"]] %||% values[["Pre-registered on:"]] %||% NA_character_
  public_label <- intersect(c("Public:", "Made public:"), names(values))
  public_raw <- if (length(public_label)) values[[public_label[1]]] else NA_character_
  other_labels <- setdiff(names(values), c("Created:", "Pre-registered on:", "Public:", "Made public:"))
  if (length(other_labels)) problems <- c(problems, paste("other label:", paste(other_labels, collapse = ", ")))
  rec$created_raw <- trimws(created_raw)
  rec$public_raw <- trimws(public_raw)
  rec$public_label <- if (length(public_label)) public_label[1] else NA_character_
  rec$AP_created <- ap_time(rec$created_raw)
  rec$AP_registered <- .ap_iso_date(rec$AP_created)
  rec$AP_public <- ap_time(rec$public_raw)
  rec$public_date <- .ap_iso_date(rec$AP_public)
  if (is.na(rec$AP_registered)) problems <- c(problems, "no date of creation")
  # the body: lines in reading order
  b <- it[!it$footer & !it$title & !it$right, ]
  b <- b[order(b$page, -b$y, b$x), ]
  key <- paste(b$page, b$y)
  lines <- do.call(rbind, lapply(split(b, factor(key, unique(key))), \(l) {
    l <- l[order(l$x), ]
    data.frame(page = l$page[1], y = l$y[1], x = l$x[1], bold = all(l$bold), mixed = length(unique(l$bold)) > 1,
               text = paste(l$text, collapse = ""), width = sum(l$width), font = l$font[1], size = l$size[1],
               n = nrow(l))
  }))
  rownames(lines) <- NULL
  if (any(lines$mixed)) problems <- c(problems, "bold and regular text on one line")
  if (any(lines$n > 1)) problems <- c(problems, "two strings on one line")
  lay_key <- paste(round(lines$x[!lines$bold][1] %||% NA, 2), lines$size[!lines$bold][1] %||% NA)
  lay <- lay_all[[lay_key]] %||% lay_all[[1]]
  if (is.null(lay_all[[lay_key]])) problems <- c(problems, paste("layout not measured:", lay_key))
  # blocks: a bold line that starts with "1) " ... or is "Author(s)" starts a
  # heading; other bold lines go on with the heading (a heading can run onto
  # two lines, and across a page); regular lines are the answer to it
  lines$head <- NA_integer_
  h <- 0
  prev_bold <- FALSE
  for (i in seq_len(nrow(lines))) {
    if (lines$bold[i] && (!prev_bold || grepl("^[0-9]{1,2}\\) ", lines$text[i]) || lines$text[i] %in% author_heads)) h <- h + 1
    lines$head[i] <- h
    prev_bold <- lines$bold[i]
  }
  if (nrow(lines) && !lines$bold[1]) problems <- c(problems, "text before the first heading")
  blocks <- split(lines, lines$head)
  heads <- list()
  for (bl in blocks) {
    hd <- bl[bl$bold, ]
    an <- bl[!bl$bold, ]
    heading <- paste(hd$text, collapse = " ")
    j <- join_lines(an, r$fonts, lay)
    heads[[length(heads) + 1]] <- list(heading = heading, answer = j$text, breaks = j$breaks, margin = j$margin,
                                       detail = j$detail,
                                       n_lines = nrow(an), first_page = bl$page[1])
  }
  headings <- vapply(heads, `[[`, "", "heading")
  # the authors
  ai <- which(headings %in% author_heads)
  rec$authors_heading <- if (length(ai)) headings[ai[1]] else NA_character_
  rec$AP_authors <- if (length(ai)) heads[[ai[1]]]$answer else NA_character_
  if (!length(ai)) problems <- c(problems, "no Author(s) heading")
  rec$AP_anonymous <- !is.na(rec$AP_authors) && grepl("currently anonymous", rec$AP_authors, fixed = TRUE)
  authors <- NULL
  if (!is.na(rec$AP_authors)) {
    if (rec$AP_anonymous) {
      n <- regmatches(rec$AP_authors, regexpr("It has [^ ]+ authors?", rec$AP_authors))
      word <- sub("It has ([^ ]+) .*", "\\1", n)
      rec$AP_authors_count <- if (!length(n)) NA_integer_ else if (word == "one") 1L else suppressWarnings(as.integer(word))
    } else {
      al <- strsplit(rec$AP_authors, "\n", fixed = TRUE)[[1]]
      al <- al[nzchar(trimws(al))]
      authors <- do.call(rbind, lapply(al, split_author))
      authors$author_order <- seq_len(nrow(authors))
      authors$id <- code
      rec$AP_authors_count <- nrow(authors)
      if (any(is.na(authors$email))) problems <- c(problems, "an author line without an e-mail address")
    }
  } else rec$AP_authors_count <- NA_integer_
  # the questions
  qi <- setdiff(seq_along(heads), ai)
  q_rows <- lapply(seq_along(qi), \(k) {
    hh <- heads[[qi[k]]]
    qnum <- suppressWarnings(as.integer(sub("^([0-9]{1,2})\\) .*", "\\1", hh$heading)))
    qtext <- sub("^[0-9]{1,2}\\) ", "", hh$heading)
    data.frame(id = code, q_order = k, q_number = qnum, question = qtext,
               field = question_field(qtext),
               answer = hh$answer, answer_lines = hh$n_lines, page = hh$first_page,
               breaks_wrap = sum(hh$breaks == "wrap"), breaks_line = sum(hh$breaks == "line break"),
               breaks_line_space = sum(hh$breaks == "line break after a space"),
               breaks_empty = sum(hh$breaks == "empty line"), breaks_cut = sum(hh$breaks == "word cut"),
               breaks_overlap = sum(hh$breaks == "overlap"),
               breaks_close = sum(abs(hh$margin) < 1 & hh$breaks %in% c("wrap", "line break")))
  })
  qs <- do.call(rbind, q_rows)
  fields <- names(.ap_questions)
  for (f in fields) rec[[f]] <- NA_character_
  other <- character(0)
  if (!is.null(qs)) {
    for (k in seq_len(nrow(qs))) {
      a <- qs$answer[k]
      if (is.na(qs$field[k])) {
        other <- c(other, paste0(qs$question[k], "\n", if (is.na(a)) "" else a))
      } else if (is.na(rec[[qs$field[k]]])) {
        rec[[qs$field[k]]] <- a
      } else {
        rec[[qs$field[k]]] <- paste(rec[[qs$field[k]]], a, sep = "\n\n")
        problems <- c(problems, paste("question asked twice:", qs$field[k]))
      }
    }
    if (any(is.na(qs$q_number))) problems <- c(problems, "a heading without a number")
    if (!identical(qs$q_number, seq_len(nrow(qs)))) problems <- c(problems, "questions not numbered 1, 2, 3, ...")
    if (any(is.na(qs$field))) problems <- c(problems, "a question not recognised")
  }
  rec$other_questions <- if (length(other)) paste(other, collapse = "\n\n") else NA_character_
  if (length(other)) rec$AP_anything_else <- paste(c(rec$AP_anything_else[!is.na(rec$AP_anything_else)], other),
                                                   collapse = "\n\n")
  rec$n_questions <- if (is.null(qs)) 0L else nrow(qs)
  rec$form <- if (is.null(qs)) NA_character_ else paste(sub("^AP_", "", ifelse(is.na(qs$field), "?", qs$field)), collapse = ",")
  rec$pages <- r$pages
  rec$images <- sum(r$images)
  rec$pdf_producer <- sub("(?s).*/Producer \\(([^)]*)\\).*", "\\1", r$info, perl = TRUE)
  cd <- sub("(?s).*/CreationDate \\(D:([0-9]{14})[^)]*\\).*", "\\1", r$info, perl = TRUE)
  rec$pdf_created <- if (grepl("^[0-9]{14}$", cd)) format(as.POSIXct(cd, format = "%Y%m%d%H%M%S", tz = "UTC"), "%Y-%m-%d %H:%M:%S") else NA_character_
  rec$file_size <- r$file_size
  rec$AP_status <- NA_character_
  rec$AP_bundle <- NA_character_
  rec$problems <- if (length(problems)) paste(unique(problems), collapse = "; ") else NA_character_
  # each line end inside an answer, and how it was read
  brk <- do.call(rbind, lapply(seq_along(qi), \(k) {
    d <- heads[[qi[k]]]$detail
    if (is.null(d)) return(NULL)
    cbind(id = code, q_order = k, d)
  }))
  list(record = rec, questions = qs, authors = authors, lines = lines, breaks = brk)
}

# The layout of each kind of page, measured over all PDFs: the line height,
# the widest line (tFPDF breaks a line before it gets wider), and the
# highest and lowest line of the body
measure_layout <- function(x) {
  geo <- do.call(rbind, lapply(x, \(r) {
    if (!is.null(r$error) || is.null(r$items)) return(NULL)
    it <- pdf_lines(r)
    b <- it[!it$footer & !it$title & !it$right, ]
    if (!nrow(b)) return(NULL)
    reg <- b[!b$bold, ]
    if (!nrow(reg)) return(NULL)
    data.frame(id = r$code, key = paste(round(reg$x[1], 2), reg$size[1]), x = reg$x[1], page_width = r$mediabox[3],
               page = b$page, y = b$y, bold = b$bold, width = b$width)
  }))
  lapply(split(geo, geo$key), \(g) {
    g <- g[order(g$id, g$page, -g$y), ]
    same <- c(FALSE, g$id[-1] == g$id[-nrow(g)] & g$page[-1] == g$page[-nrow(g)] & !g$bold[-1] & !g$bold[-nrow(g)])
    dy <- round(c(NA, g$y[-nrow(g)] - g$y[-1])[same], 2)
    h <- as.numeric(names(sort(table(dy), decreasing = TRUE))[1])
    # tFPDF's limit is the page width less the margins: with the right margin
    # as wide as the left one, the page width less twice the left edge of the
    # text (written to 2 decimals, so up to 0.01 more); the widest line is
    # taken if it is wider
    widest <- max(g$width[!g$bold])
    list(key = g$key[1], files = length(unique(g$id)), h = h, widest = widest,
         wmax = max(widest, g$page_width[1] - 2 * g$x[1] + 0.01),
         ytop = max(g$y[g$page > 1], -Inf), ylow = min(g$y))
  })
}

# ---------------------------------------------------------------------------
# Reading a PDF of AsPredicted's backup (mPDF)
# ---------------------------------------------------------------------------
# The backup at the Internet Archive has every preregistration made again
# with mPDF 8.2.6. Its fonts (DejaVu) are embedded with glyph numbers and a
# map to characters, which poppler reads, so the words, with position, font
# and size, come from pdftools::pdf_data(); positions are in whole points.
# Page 1 has the title (12 pt bold, ending in "(#<number>)"), "Author(s)" at
# the left and "Pre-registered on:" at the right with the authors and the
# time below them; then the questions in bold and the answers in regular type
# (8 pt). The foot of each page (in a serif font) has the form version, the
# address at aspredicted.org, the page number, the day the PDF was made and
# its address in the backup. mPDF puts a word on the next line when it would
# pass the right edge, so a line that ended while the next word would have
# fit ended at a line break the author typed; a line ending within 2 points of
# that limit is counted as close (rounding can decide it either way). mPDF
# also writes ligatures (fi, fl, ...) as one character, which are written
# out again.

# (a few PDFs of the backup are made with TCPDF, in the same layout: read
# the same way)
word_producers <- "^(mPDF|TCPDF)"
is_mpdf <- function(r) isTRUE(grepl(word_producers, r$producer %||% ""))

ligatures <- c("\ufb00" = "ff", "\ufb01" = "fi", "\ufb02" = "fl", "\ufb03" = "ffi", "\ufb04" = "ffl",
               "\ufb05" = "st", "\ufb06" = "st")
unligature <- function(x) {
  for (k in names(ligatures)) x <- gsub(k, ligatures[[k]], x, fixed = TRUE)
  x
}

# The words of an mPDF PDF and its document information, as read_pdf() keeps them
mpdf_words <- function(f) {
  w <- pdftools::pdf_data(f, font_info = TRUE)
  for (p in seq_along(w)) w[[p]]$page <- rep(p, nrow(w[[p]]))
  w <- do.call(rbind, w)
  if (is.null(w) || !nrow(w)) stop("poppler found no words")
  w
}

# Words to lines: words of a page less than 3 points apart in height (smaller
# type, such as an author's "(approved: ...)", sits a point lower; lines are
# 10 to 11 points apart), left to right, joined with a space where poppler
# saw one
mpdf_lines <- function(w) {
  if (is.null(w) || !nrow(w)) return(NULL)
  w <- w[order(w$page, w$y, w$x), ]
  line <- integer(nrow(w))
  n <- 0
  start <- -Inf
  for (i in seq_len(nrow(w))) {
    if (i == 1 || w$page[i] != w$page[i - 1] || w$y[i] - start > 2) { n <- n + 1; start <- w$y[i] }
    line[i] <- n
  }
  w$y <- ave(w$y, line, FUN = min)
  w <- w[order(line, w$x), ]
  key <- paste(w$page, w$y)
  do.call(rbind, lapply(split(w, factor(key, unique(key))), \(l) {
    # (a space also where words stand apart that poppler did not join with
    # one, such as the parts of the foot of a page)
    gap_next <- l$x[-1] - (l$x + l$width)[-nrow(l)]
    sp <- ifelse(l$space[-nrow(l)] | gap_next > 1.5, " ", "")
    data.frame(page = l$page[1], y = l$y[1], x = l$x[1], xend = max(l$x + l$width),
               first_width = l$width[1], last_word = l$text[nrow(l)], n_words = nrow(l),
               bold = all(l$bold), mixed = length(unique(l$bold)) > 1, size = max(l$font_size),
               text = paste0(paste0(l$text[-nrow(l)], sp, collapse = ""), l$text[nrow(l)]))
  }))
}

parse_mpdf <- function(r) {
  rec <- list(id = NA_character_, backup_name = r$code)
  problems <- character(0)
  if (!is.null(r$error) || is.null(r$words)) {
    rec$id <- r$code
    rec$problems <- paste("not read:", r$error %||% "no text")
    return(list(record = rec))
  }
  w <- r$words
  w$text <- unligature(w$text)
  w$bold <- grepl("Bold", w$font_name)
  w$serif <- grepl("Serif", w$font_name)
  W <- r$pagesize[["width"]]
  H <- r$pagesize[["height"]]
  # the foot of each page: from the first line in the lower half in the serif
  # font or in letters smaller than the body's 8 points (the PDFs made since
  # December 2026 set it in the sans font, at 5 to 7.99 points)
  foot_top <- tapply(ifelse((w$serif | w$font_size < 7.995) & w$y > H / 2, w$y, Inf), w$page, min)
  w$footer <- w$y >= foot_top[as.character(w$page)] - 2
  foot <- mpdf_lines(w[w$footer, ])
  if (is.null(foot)) foot <- data.frame(text = NA_character_, page = 1L)
  foot_txt <- vapply(split(foot$text, foot$page), paste, "", collapse = "\n")
  rec$footer_text <- unname(foot_txt[1])
  if (length(unique(gsub("[0-9]", "", foot_txt))) > 1) problems <- c(problems, "footer differs between pages")
  pick <- \(rx, x = foot_txt[1]) { m <- regmatches(x, regexec(rx, x))[[1]]; if (length(m) > 1) m[2] else NA_character_ }
  v <- vapply(foot_txt, \(x) pick("Version of AsPredicted Questions: *([0-9.]+)", x), "")
  rec$AP_version <- unname(v[1])
  if (length(unique(v)) > 1) problems <- c(problems, "form version differs between pages")
  if (any(is.na(v))) problems <- c(problems, "a page without the form version")
  rec$footer_url <- pick("Available at +(\\S+)")
  rec$footer_archive_url <- pick("\\(Archived: *(\\S+?)\\)")
  rec$pdf_generated <- pick("PDF generated: *([^\n(]*\\(PT\\))")
  code <- if (!is.na(rec$footer_url)) tolower(sub("\\.pdf$", "", basename(rec$footer_url))) else NA_character_
  if (is.na(code)) {
    problems <- c(problems, "no address at aspredicted.org")
    code <- r$code
  }
  rec$id <- code
  # (PDFs made since about March 2026 leave out their address in the backup;
  # a file named by number gives the address named by its code)
  if (!is.na(rec$footer_archive_url) &&
      !tolower(sub("\\.pdf$", "", basename(rec$footer_archive_url))) %in% tolower(c(r$code, code)))
    problems <- c(problems, "the PDF's address in the backup is neither its file name nor its code")
  b <- w[!w$footer, ]
  # the title: page 1, larger letters (a long title takes two lines or more)
  b$title <- b$page == 1 & b$font_size > 10
  tl <- mpdf_lines(b[b$title, ])
  title_raw <- if (!is.null(tl)) paste(tl$text, collapse = " ") else NA_character_
  rec$title_lines <- if (is.null(tl)) 0L else nrow(tl)
  num <- regmatches(title_raw, regexpr("\\(#[0-9]+\\)\\s*$", title_raw))
  rec$AP_number <- if (length(num)) gsub("[^0-9]", "", num) else NA_character_
  rec$title <- trimws(sub("\\s*\\(#[0-9]+\\)\\s*$", "", title_raw))
  rec$AP_title <- rec$title
  if (is.na(rec$AP_number)) problems <- c(problems, "no AsPredicted number after the title")
  b <- b[!b$title, ]
  # the head of page 1, above question 1: the right column holds the words in
  # the right part of the page that follow a wide gap (or start their line)
  lines_all <- mpdf_lines(b)
  q1 <- lines_all[lines_all$bold & grepl("^1\\) ", lines_all$text), ]
  head_end <- if (nrow(q1)) q1$y[q1$page == min(q1$page)][1] else Inf
  b$head <- b$page == 1 & b$y < head_end
  b <- b[order(b$page, b$y, b$x), ]
  prev_end <- c(-Inf, (b$x + b$width)[-nrow(b)])
  same_line <- c(FALSE, b$page[-1] == b$page[-nrow(b)] & b$y[-1] == b$y[-nrow(b)])
  b$right <- b$head & b$x > W * 0.6 & (!same_line | b$x - prev_end > 20)
  # a right-column word carries the column on to the end of its line
  for (i in seq_len(nrow(b))[-1]) if (same_line[i] && b$right[i - 1] && b$head[i]) b$right[i] <- TRUE
  rc <- mpdf_lines(b[b$head & b$right, ])
  values <- list()
  if (!is.null(rc)) {
    for (k in which(rc$bold)) {
      val <- rc[!rc$bold & rc$y > rc$y[k], ]
      nxt <- rc$y[rc$bold & rc$y > rc$y[k]]
      if (length(nxt)) val <- val[val$y < min(nxt), ]
      values[[trimws(rc$text[k])]] <- paste(val$text, collapse = " ")
    }
    if (!any(rc$bold) || rc$bold[1] == FALSE) problems <- c(problems, "text in the right column without a label")
  }
  rec$right_labels <- paste(names(values), collapse = " | ")
  other_labels <- setdiff(names(values), c("Created:", "Pre-registered on:", "Public:", "Made public:"))
  if (length(other_labels)) problems <- c(problems, paste("other label:", paste(other_labels, collapse = ", ")))
  rec$created_raw <- trimws(values[["Created:"]] %||% values[["Pre-registered on:"]] %||% NA_character_)
  public_label <- intersect(c("Public:", "Made public:"), names(values))
  rec$public_raw <- if (length(public_label)) trimws(values[[public_label[1]]]) else NA_character_
  rec$public_label <- if (length(public_label)) public_label[1] else NA_character_
  rec$AP_created <- ap_time(rec$created_raw)
  rec$AP_registered <- .ap_iso_date(rec$AP_created)
  rec$AP_public <- ap_time(rec$public_raw)
  rec$public_date <- .ap_iso_date(rec$AP_public)
  if (is.na(rec$AP_registered)) problems <- c(problems, "no date of creation")
  # the body, with the authors' block of the head
  lines <- mpdf_lines(b[!b$right, ])
  rownames(lines) <- NULL
  if (any(lines$mixed)) problems <- c(problems, "bold and regular text on one line")
  reg <- lines[!lines$bold, ]
  same <- c(FALSE, reg$page[-1] == reg$page[-nrow(reg)])
  dy <- c(NA, diff(reg$y))[same]
  h <- stats::median(dy[dy > 0 & dy < 15])
  if (is.na(h)) h <- 11
  left <- min(lines$x)
  # mPDF's right edge is as far from the page's edge as the left one; with
  # positions in whole points the edge is taken 2 points in: no line of 203
  # PDFs ends past it, and against AsPredicted's own PDFs of the same
  # preregistrations this limit read the most answers alike (1, 1.5, 2, 2.5,
  # 3 and 4 points tried)
  limit <- W - left - 2
  # the space between words, as poppler places them
  gaps <- (b$x - prev_end)[same_line & c(FALSE, b$space[-nrow(b)])]
  gap <- stats::median(gaps[gaps > 0 & gaps < 6])
  if (is.na(gap)) gap <- 2.3
  # blocks, as in parse_one(): a bold line that starts with "1) " ... or is
  # "Author(s)" starts a heading, other bold lines go on with it
  lines$head <- NA_integer_
  hh <- 0
  prev_bold <- FALSE
  for (i in seq_len(nrow(lines))) {
    if (lines$bold[i] && (!prev_bold || grepl("^[0-9]{1,2}\\) ", lines$text[i]) || lines$text[i] %in% author_heads)) hh <- hh + 1
    lines$head[i] <- hh
    prev_bold <- lines$bold[i]
  }
  if (nrow(lines) && !lines$bold[1]) problems <- c(problems, "text before the first heading")
  join <- function(an) {
    if (!nrow(an)) return(list(text = NA_character_, breaks = character(0), margin = numeric(0), detail = NULL))
    out <- an$text[1]
    kinds <- character(0)
    margin <- numeric(0)
    for (i in seq_len(nrow(an))[-1]) {
      p <- an[i - 1, ]
      q <- an[i, ]
      # an answer that goes on on the next page: the last line of a full page
      # is at 721 to 736 points from the top; a page that ended higher (above
      # 718) had room for one more line, so an empty line the author typed
      # ended it (in 203 PDFs: 3 of 3 such pages, and 2 of 29 full pages)
      if (p$page == q$page) blanks <- round((q$y - p$y) / h) - 1 else
        blanks <- if (p$y < 718) 1 else 0
      need <- p$xend + gap + q$first_width
      if (blanks > 0) {
        sep <- strrep("\n", blanks + 1); kind <- "empty line"
      } else if (p$n_words == 1 && p$xend >= limit - 3) {
        sep <- ""; kind <- "word cut"
      } else if (grepl(".-$", p$last_word) && p$xend + q$first_width > limit) {
        sep <- ""; kind <- "hyphen"
      } else if (need > limit) {
        sep <- " "; kind <- "wrap"
      } else {
        sep <- "\n"; kind <- "line break"
      }
      kinds <- c(kinds, kind)
      margin <- c(margin, need - limit)
      out <- paste0(out, sep, q$text)
    }
    detail <- if (length(kinds)) data.frame(kind = kinds, margin = margin)
    list(text = out, breaks = kinds, margin = margin, detail = detail)
  }
  heads <- lapply(split(lines, lines$head), \(bl) {
    j <- join(bl[!bl$bold, ])
    list(heading = paste(bl$text[bl$bold], collapse = " "), answer = j$text, breaks = j$breaks, margin = j$margin,
         detail = j$detail, n_lines = sum(!bl$bold), first_page = bl$page[1])
  })
  headings <- vapply(heads, `[[`, "", "heading")
  # the authors: one line each, "Name (University) - e-mail"; a line that
  # does not end in a whole e-mail address (one ending in a domain such as
  # ".de") goes on in the next line, without a space after a hyphen (mPDF
  # breaks a long line after a hyphen, also inside an address)
  ai <- which(headings %in% author_heads)
  rec$authors_heading <- if (length(ai)) headings[ai[1]] else NA_character_
  if (!length(ai)) problems <- c(problems, "no Author(s) heading")
  al <- if (length(ai)) { bl <- lines[lines$head == as.integer(names(heads)[ai[1]]) & !lines$bold, ]; bl$text } else character(0)
  rec$AP_anonymous <- length(al) > 0 && any(grepl("currently anonymous", al, fixed = TRUE))
  authors <- NULL
  if (!length(al)) {
    rec$AP_authors <- NA_character_
    rec$AP_authors_count <- NA_integer_
  } else if (rec$AP_anonymous) {
    rec$AP_authors <- heads[[ai[1]]]$answer
    n <- regmatches(rec$AP_authors, regexpr("It has [^ ]+ authors?", rec$AP_authors))
    word <- sub("It has ([^ ]+) .*", "\\1", n)
    rec$AP_authors_count <- if (!length(n)) NA_integer_ else if (word == "one") 1L else suppressWarnings(as.integer(word))
  } else {
    ent <- character(0)
    cur <- ""
    # (the form of 2026 adds "(approved: <day>)", or "(not yet approved)",
    # after each address, which can also start the next line)
    approved_rx <- " \\((approved: [^)]*|not yet approved)\\)$"
    for (l in al) {
      if (!nzchar(cur) && length(ent) && grepl("^\\((approved:|not yet approved)", l)) { cur <- ent[length(ent)]; ent <- ent[-length(ent)] }
      # (a dash on its own, " -", was followed by a space: the line broke there)
      cur <- if (!nzchar(cur)) l else if (grepl("\\S-$", cur)) paste0(cur, l) else paste(cur, l)
      if (grepl(paste0(" - [^ ]+@[^ ]+\\.[A-Za-z]{2,}(", approved_rx, "|$)"), cur)) { ent <- c(ent, cur); cur <- "" }
    }
    if (nzchar(cur)) { ent <- c(ent, cur); problems <- c(problems, "an author line without an e-mail address") }
    rec$AP_authors <- paste(ent, collapse = "\n")
    authors <- do.call(rbind, lapply(ent, \(e) {
      a <- split_author(sub(approved_rx, "", e))
      # the day of approval (NA when not given or not yet approved)
      a$approved <- if (grepl(" \\(approved: [^)]*\\)$", e)) sub(".* \\(approved: ([^)]*)\\)$", "\\1", e) else NA_character_
      a$line <- e
      a
    }))
    authors$author_order <- seq_len(nrow(authors))
    authors$id <- code
    rec$AP_authors_count <- nrow(authors)
  }
  # a preregistration of a bundle ends with a bold "BUNDLE" and the list of
  # the bundle (metacheck's AP_bundle)
  bi <- which(headings == "BUNDLE")
  bundle <- if (length(bi)) heads[[bi[1]]]$answer else NA_character_
  # the questions, as in parse_one()
  qi <- setdiff(seq_along(heads), c(ai, bi))
  qs <- do.call(rbind, lapply(seq_along(qi), \(k) {
    hd <- heads[[qi[k]]]
    qnum <- suppressWarnings(as.integer(sub("^([0-9]{1,2})\\) .*", "\\1", hd$heading)))
    qtext <- sub("^[0-9]{1,2}\\) ", "", hd$heading)
    data.frame(id = code, q_order = k, q_number = qnum, question = qtext,
               field = question_field(qtext),
               answer = hd$answer, answer_lines = hd$n_lines, page = hd$first_page,
               breaks_wrap = sum(hd$breaks == "wrap"), breaks_line = sum(hd$breaks == "line break"),
               breaks_line_space = 0L, breaks_empty = sum(hd$breaks == "empty line"),
               breaks_cut = sum(hd$breaks %in% c("word cut", "hyphen")), breaks_overlap = 0L,
               breaks_close = sum(abs(hd$margin) <= 2 & hd$breaks %in% c("wrap", "line break")))
  }))
  for (f in names(.ap_questions)) rec[[f]] <- NA_character_
  other <- character(0)
  if (!is.null(qs)) {
    for (k in seq_len(nrow(qs))) {
      a <- qs$answer[k]
      if (is.na(qs$field[k])) other <- c(other, paste0(qs$question[k], "\n", if (is.na(a)) "" else a)) else
        if (is.na(rec[[qs$field[k]]])) rec[[qs$field[k]]] <- a else {
          rec[[qs$field[k]]] <- paste(rec[[qs$field[k]]], a, sep = "\n\n")
          problems <- c(problems, paste("question asked twice:", qs$field[k]))
        }
    }
    if (any(is.na(qs$q_number))) problems <- c(problems, "a heading without a number")
    if (!identical(qs$q_number, seq_len(nrow(qs)))) problems <- c(problems, "questions not numbered 1, 2, 3, ...")
    if (any(is.na(qs$field))) problems <- c(problems, "a question not recognised")
  }
  rec$other_questions <- if (length(other)) paste(other, collapse = "\n\n") else NA_character_
  if (length(other)) rec$AP_anything_else <- paste(c(rec$AP_anything_else[!is.na(rec$AP_anything_else)], other),
                                                   collapse = "\n\n")
  rec$n_questions <- if (is.null(qs)) 0L else nrow(qs)
  rec$form <- if (is.null(qs)) NA_character_ else paste(sub("^AP_", "", ifelse(is.na(qs$field), "?", qs$field)), collapse = ",")
  rec$pages <- r$pages
  rec$images <- NA_integer_
  rec$pdf_producer <- r$producer
  rec$pdf_created <- r$pdf_created
  rec$file_size <- r$file_size
  rec$AP_status <- NA_character_
  rec$AP_bundle <- bundle
  rec$problems <- if (length(problems)) paste(unique(problems), collapse = "; ") else NA_character_
  brk <- do.call(rbind, lapply(seq_along(qi), \(k) {
    d <- heads[[qi[k]]]$detail
    if (is.null(d)) return(NULL)
    cbind(id = code, q_order = k, d)
  }))
  list(record = rec, questions = qs, authors = authors, lines = lines, breaks = brk)
}

# Either reader, by the program that made the PDF. The backup also holds PDFs
# made with tFPDF, named by code or by AsPredicted number (or by another
# address): its code is then the one in the PDF's own address, and a file
# named by a number must have that number.
parse_any <- function(r, lay) {
  res <- tryCatch(if (is_mpdf(r)) parse_mpdf(r) else parse_one(r, lay),
                  error = \(e) list(record = list(id = r$code, problems = paste("parse failed:", conditionMessage(e)))))
  rec <- res$record
  fc <- tolower(sub("\\.pdf$", "", basename(rec$footer_url %||% NA_character_)))
  if (!is_mpdf(r) && !is.na(fc) && fc != tolower(r$code)) {
    rec$backup_name <- r$code
    rec$id <- fc
    pr <- setdiff(strsplit(rec$problems %||% "", "; ", fixed = TRUE)[[1]], "the PDF's own address names another code")
    rec$problems <- if (length(pr)) paste(pr, collapse = "; ") else NA_character_
    for (k in c("questions", "authors", "breaks")) if (!is.null(res[[k]]) && nrow(res[[k]])) res[[k]]$id <- fc
  }
  # (a file named by its code, a code of digits only as in 2015 and 2016, is
  # named by the code in the PDF's own address)
  if (grepl("^[0-9]+$", r$code) && !identical(rec$AP_number, r$code) && !identical(tolower(rec$id %||% ""), tolower(r$code))) {
    rec$problems <- paste(c(rec$problems[!is.na(rec$problems)], "the file is named by another AsPredicted number"), collapse = "; ")
  }
  res$record <- rec
  res
}

if (step == "parse") {
  use_metacheck()
  t0 <- Sys.time()
  x <- load_parts()
  log_line(length(x), "PDFs read")
  lay <- measure_layout(x)
  for (l in lay) log_line("layout", l$key, "-", l$files, "PDFs, line height", l$h, ", widest line", round(l$widest, 3),
                          ", limit", round(l$wmax, 3), ", body from", l$ytop, "to", l$ylow)
  res <- lapply(x, \(r) tryCatch(parse_one(r, lay), error = \(e) list(record = list(id = r$code, problems = paste("parse failed:", conditionMessage(e))))))
  records <- dplyr::bind_rows(lapply(res, `[[`, "record"))
  questions <- dplyr::bind_rows(lapply(res, `[[`, "questions"))
  breaks <- dplyr::bind_rows(lapply(res, `[[`, "breaks"))
  authors <- dplyr::bind_rows(lapply(res, `[[`, "authors"))
  saveRDS(list(records = records, questions = questions, authors = authors, layout = lay, breaks = breaks,
               lines = lapply(res, `[[`, "lines")), file.path(dir, "parsed.rds"))
  log_line(nrow(records), "records,", nrow(questions), "questions,", nrow(authors), "authors -",
           format(round(difftime(Sys.time(), t0, units = "mins"), 1)))
}

# ---------------------------------------------------------------------------
# 3. check: how complete and correct the reading is
# ---------------------------------------------------------------------------

# The fixed wording of the form: question headings (as found in the PDFs),
# labels and the foot of the page; poppler's text without them should hold
# exactly the characters of the fields read
no_space <- function(x) gsub("[[:space:]\u00a0]+", "", x)

poppler_body <- function(pages) {
  pages <- vapply(pages, \(p) {
    l <- strsplit(p, "\n", fixed = TRUE)[[1]]
    # (the backup's PDFs also have "PDF generated: ... (Archived: ...)" and
    # the page number, as "1/2", beside the address)
    l <- l[!grepl("^\\s*(Version of AsPredicted Questions:|Available at https?://|\\(Permanently +archived at |PDF generated:|\\(Archived:)", l, ignore.case = TRUE)]
    l <- l[!grepl("^\\s*[0-9]+/[0-9]+\\s*$", l)]
    paste(l, collapse = "\n")
  }, "")
  paste(pages, collapse = "\n")
}

# The characters (spaces left out) of poppler's text of a PDF, without the
# form's fixed wording, against those of the fields read from it (`rr` its
# record, `q` its questions, `r` what the read step kept): how many each has,
# and the characters only one of them has; NULL when poppler gave no text
char_diff <- function(rr, q, r) {
  if (is.null(r) || (is.null(r$items) && is.null(r$words)) || all(is.na(r$poppler))) return(NULL)
  pb <- no_space(unligature(poppler_body(r$poppler)))
  some <- \(v) paste(v[!is.na(v)], collapse = "")
  ours <- no_space(paste0(
    paste0(rr$title, if (!is.na(rr$AP_number)) paste0("(#", rr$AP_number, ")")),
    some(c(rr$created_raw, rr$public_raw, rr$AP_authors)),
    # (the backup's PDFs: a bold "BUNDLE" and the list of the bundle)
    if (!is.null(rr$AP_bundle) && !is.na(rr$AP_bundle)) paste0("BUNDLE", rr$AP_bundle) else "",
    paste0(q$q_number, ")", q$question, ifelse(is.na(q$answer), "", q$answer), collapse = ""),
    if (!is.na(rr$right_labels)) gsub(" \\| ", "", rr$right_labels) else "",
    if (is.null(rr$authors_heading) || is.na(rr$authors_heading)) "Author(s)" else rr$authors_heading))
  pa <- strsplit(pb, "")[[1]]
  oa <- strsplit(ours, "")[[1]]
  tp <- table(pa)
  to <- table(oa)
  ch <- union(names(tp), names(to))
  d <- ifelse(is.na(tp[ch]), 0, tp[ch]) - ifelse(is.na(to[ch]), 0, to[ch])
  found_in <- vapply(q$answer, \(a) is.na(a) || grepl(no_space(a), pb, fixed = TRUE), TRUE)
  data.frame(chars_poppler = length(pa), chars_read = length(oa), same_characters = all(d == 0),
             only_poppler = paste(rep(ch[d > 0], d[d > 0]), collapse = ""),
             only_read = paste(rep(ch[d < 0], -d[d < 0]), collapse = ""),
             answers = nrow(q), answers_in_poppler_order = sum(found_in))
}

if (step == "check") {
  use_metacheck()
  out <- file.path(dir, "check")
  dir.create(out, showWarnings = FALSE)
  p <- readRDS(file.path(dir, "parsed.rds"))
  rec <- p$records
  qs <- p$questions
  x <- load_parts()
  say <- character(0)
  add <- function(...) { line <- paste0(...); say <<- c(say, line); cat(line, "\n") }
  rec$year <- substr(rec$AP_registered, 1, 4)
  add("PDFs: ", nrow(rec), "; not read: ", sum(grepl("^not read|^parse failed", rec$problems)))
  add("Form versions: ", paste(names(table(rec$AP_version, useNA = "ifany")), table(rec$AP_version, useNA = "ifany"),
                              sep = " = ", collapse = ", "))
  # the form variants: the order of the questions, and their wording
  forms <- as.data.frame(table(version = rec$AP_version, form = rec$form, useNA = "ifany"))
  forms <- forms[forms$Freq > 0, ]
  utils::write.csv(forms, file.path(out, "form_variants.csv"), row.names = FALSE)
  wording <- as.data.frame(table(version = rec$AP_version[match(qs$id, rec$id)], q_number = qs$q_number,
                                 field = qs$field, question = qs$question, useNA = "ifany"))
  wording <- wording[wording$Freq > 0, ]
  wording <- wording[order(wording$version, wording$q_number, -wording$Freq), ]
  utils::write.csv(wording, file.path(out, "question_wording.csv"), row.names = FALSE)
  add("Form variants (version: question order = PDFs):")
  for (k in seq_len(nrow(forms))) add("  ", forms$version[k], ": ", forms$form[k], " = ", forms$Freq[k])
  add("Distinct question wordings: ", nrow(wording), " (see question_wording.csv)")
  # 1. each field found, by form version
  fields <- c("title", "AP_number", "AP_created", "AP_public", "AP_authors", "AP_authors_count",
              names(.ap_questions), "AP_version")
  found <- do.call(rbind, lapply(split(rec, rec$AP_version), \(r) {
    data.frame(version = r$AP_version[1], n = nrow(r),
               t(vapply(fields, \(f) round(100 * mean(!is.na(r[[f]]) & nzchar(as.character(r[[f]]))), 1), 0)))
  }))
  utils::write.csv(found, file.path(out, "fields_found_by_version.csv"), row.names = FALSE)
  add("Fields found (% of PDFs), by version:")
  for (k in seq_len(nrow(found))) add("  ", paste(names(found), found[k, ], sep = "=", collapse = " "))
  empty <- qs[is.na(qs$answer) | !nzchar(qs$answer), ]
  add("Questions with an empty answer: ", nrow(empty), if (nrow(empty)) paste0(" (", paste(names(table(empty$field)), table(empty$field), sep = " = ", collapse = ", "), ")"))
  # 2a. headings in the expected order
  add("Problems noted while reading (PDFs):")
  pr <- unlist(strsplit(rec$problems[!is.na(rec$problems)], "; ", fixed = TRUE))
  pt <- sort(table(pr), decreasing = TRUE)
  for (k in seq_along(pt)) add("  ", names(pt)[k], ": ", pt[k], " (e.g. ",
                               paste(head(rec$id[grepl(names(pt)[k], rec$problems, fixed = TRUE)], 5), collapse = ", "), ")")
  if (!length(pt)) add("  none")
  ok_order <- vapply(split(qs$q_number, qs$id), \(n) identical(n, seq_along(n)) && length(n) == 8, TRUE)
  add("PDFs with 8 questions numbered 1-8 in order: ", sum(ok_order), " of ", nrow(rec))
  add("Questions recognised: ", sum(!is.na(qs$field)), " of ", nrow(qs))
  # 2b. no text lost: poppler's text without the form wording against the
  # fields read, character by character (spaces left out)
  form_words <- unique(c(qs$question, author_heads, "Created:", "Pre-registered on:", "Public:", "Made public:"))
  acc <- do.call(rbind, lapply(rec$id, \(id) {
    d <- char_diff(rec[rec$id == id, ], qs[qs$id == id, ], x[[id]])
    if (is.null(d)) NULL else cbind(id = id, d)
  }))
  utils::write.csv(acc, file.path(out, "characters_vs_poppler.csv"), row.names = FALSE)
  add("Characters (spaces left out) of the fields read = poppler's text without the form wording: ",
      sum(acc$same_characters), " of ", nrow(acc), " PDFs; total characters poppler ", sum(acc$chars_poppler),
      ", read ", sum(acc$chars_read))
  bad <- acc[!acc$same_characters, ]
  if (nrow(bad)) for (k in seq_len(min(20, nrow(bad)))) add("  ", bad$id[k], ": only in poppler '", bad$only_poppler[k],
                                                          "', only read '", bad$only_read[k], "'")
  add("Answers found as one piece in poppler's text (spaces left out): ", sum(acc$answers_in_poppler_order),
      " of ", sum(acc$answers))
  # 2c. no form wording in the answers
  leak_rx <- paste0("(", paste(c("Version of AsPredicted Questions", "Available at https?://aspredicted",
                                  "Permanently +archived at", "Have any data been collected for this study already\\?",
                                  "What's the main question being asked or hypothesis being tested",
                                  "Describe the key dependent variable\\(s\\) specifying",
                                  "How many and which conditions will participants be assigned",
                                  "Specify exactly which analyses you will conduct",
                                  "Describe exactly how outliers will be defined",
                                  "How many observations will be collected or what will determine",
                                  "Anything else you would like to pre-register\\?"), collapse = "|"), ")")
  leak <- qs[!is.na(qs$answer) & grepl(leak_rx, qs$answer, ignore.case = TRUE), ]
  utils::write.csv(leak[, c("id", "q_number", "field", "answer")], file.path(out, "form_wording_in_answers.csv"), row.names = FALSE)
  add("Answers that contain the form's own wording: ", nrow(leak), if (nrow(leak)) paste0(" (", paste(head(unique(leak$id), 10), collapse = ", "), ")"))
  # 2d. how the lines were joined
  b <- colSums(qs[, c("breaks_wrap", "breaks_line", "breaks_line_space", "breaks_empty", "breaks_cut", "breaks_overlap",
                      "breaks_close")])
  add("Line ends in answers: ", paste(sub("breaks_", "", names(b)), b, sep = " = ", collapse = ", "),
      " (close = the next word missed fitting by less than 1 point either way)")
  br <- p$breaks
  if (!is.null(br) && nrow(br)) {
    # tFPDF drops the space where it wraps a line, so a wrapped line ends in a
    # space only where the author typed two; a line that ends in a space and
    # was taken as wrapped may instead have ended at a line break the author
    # typed after a space
    tr <- grepl(" $", br$prev_end)
    wraps <- sum(br$kind %in% c("wrap", "line break after a space"))
    add("Lines that end in a space although the next word did not fit (taken as typed line breaks): ",
        sum(br$kind == "line break after a space"), " of ", wraps, "; lines that end in a space where the next word ",
        "did fit: ", sum(tr & br$kind == "line break"), " of ", sum(br$kind == "line break"), " line breaks (",
        round(100 * mean(tr[br$kind == "line break"]), 1), "%)")
    # how often authors put two spaces between words, inside a line: the
    # number of wraps after a line ending in a space that two spaces explain
    reg <- unlist(lapply(p$lines, \(l) if (is.null(l)) NULL else l$text[!l$bold]))
    gaps <- sum(lengths(regmatches(reg, gregexpr("[^ ] +[^ ]", reg))))
    two <- sum(lengths(regmatches(reg, gregexpr("[^ ]  +[^ ]", reg))))
    add("Inside lines, ", two, " of ", gaps, " spaces between words are two spaces or more (",
        signif(100 * two / gaps, 2), "%); expected wraps at two spaces: ", round(two / gaps * wraps),
        "; estimated typed line breaks read as wraps, as the next word did not fit: ",
        round(max(0, sum(br$kind == "line break after a space") - two / gaps * wraps) /
                mean(tr[br$kind == "line break"]) * (1 - mean(tr[br$kind == "line break"]))))
  }
  # 2e. dates
  add("Created before or on the day made public: ", sum(rec$AP_registered <= rec$public_date, na.rm = TRUE), " of ",
      sum(!is.na(rec$AP_registered) & !is.na(rec$public_date)))
  same_min <- substr(gsub("[^0-9]", "", rec$AP_public), 1, 12) == substr(gsub("[^0-9]", "", rec$pdf_created), 1, 12)
  add("The PDF was made in the minute it was made public: ", sum(same_min, na.rm = TRUE), " of ", sum(!is.na(same_min)),
      " (dates without a time: ", sum(nchar(rec$AP_public) == 10, na.rm = TRUE), ")")
  add("Anonymous: ", sum(rec$AP_anonymous, na.rm = TRUE), "; authors: ", nrow(p$authors), ", of them without an e-mail address: ",
      sum(is.na(p$authors$email)), ", without a university in brackets: ", sum(is.na(p$authors$affiliation)))
  writeLines(say, file.path(out, "summary.txt"), useBytes = TRUE)
}

# ---------------------------------------------------------------------------
# 4. sample: PDFs to check by hand, by form version and year
# ---------------------------------------------------------------------------
if (step == "sample") {
  per <- if (length(args) > 1) as.integer(args[2]) else 3
  out <- file.path(dir, "handcheck")
  dir.create(out, showWarnings = FALSE)
  p <- readRDS(file.path(dir, "parsed.rds"))
  rec <- p$records
  rec$year <- substr(rec$AP_registered, 1, 4)
  # the years of the older versions in groups, as they are few
  rec$stratum <- paste(rec$AP_version, ifelse(rec$AP_version == "2.00", rec$year,
                                              ifelse(rec$year %in% c("2016", "2017"), rec$year, "2018+")))
  set.seed(20261220)
  pick <- unlist(lapply(split(rec$id, rec$stratum), \(ids) if (length(ids) <= per) ids else sample(ids, per)))
  x <- load_parts()
  for (id in pick) {
    r <- x[[id]]
    rr <- as.list(rec[rec$id == id, ])
    q <- p$questions[p$questions$id == id, ]
    txt <- c(paste0("==== ", id, " (", rr$stratum, ")"), "", "---- poppler's text of the PDF ----", r$poppler, "",
             "---- fields read ----",
             unlist(lapply(c("title", "AP_number", "AP_created", "AP_public", "public_label", "AP_authors",
                             "AP_authors_count", "AP_anonymous", "AP_version", "footer_url", "problems"),
                           \(f) paste0("[", f, "] ", rr[[f]]))), "",
             unlist(lapply(seq_len(nrow(q)), \(k) c(paste0("[", q$q_number[k], ") ", q$field[k], "] ", q$question[k]),
                                                   q$answer[k], ""))))
    writeLines(enc2utf8(txt), file.path(out, paste0(id, ".txt")), useBytes = TRUE)
  }
  utils::write.csv(rec[rec$id %in% pick, c("id", "stratum", "AP_version", "year", "pages")],
                   file.path(out, "sample.csv"), row.names = FALSE)
  log_line(length(pick), "PDFs in", out)
}

# ---------------------------------------------------------------------------
# 4b. sample_backup: records read from the backup's PDFs (process step), to
# check by hand on one HTML page: poppler's text of each PDF beside the
# fields read, with a link to the PDF in the Internet Archive.
# Usage: sample_backup [number, default 50]
# ---------------------------------------------------------------------------

# The records the process step read (records/batch_*.rds), newest batch first,
# each record once
load_batches <- function() {
  bfiles <- rev(sort(list.files(file.path(dir, "records"), "^batch_\\d+\\.rds$", full.names = TRUE)))
  out <- list(records = NULL, questions = NULL)
  taken <- character(0)
  for (f in bfiles) {
    z <- readRDS(f)
    ids <- setdiff(unique(z$records$id), taken)
    if (!length(ids)) next
    for (part in names(out)) out[[part]] <- dplyr::bind_rows(out[[part]], z[[part]][z[[part]]$id %in% ids, , drop = FALSE])
    taken <- c(taken, ids)
  }
  out
}

if (step == "sample_backup") {
  n <- if (length(args) > 1) as.integer(args[2]) else 50L
  out <- file.path(dir, "handcheck")
  dir.create(out, showWarnings = FALSE)
  b <- load_batches()
  rec <- b$records[b$records$source %in% "backup" & !nzchar(b$records$mistakes %||% ""), ]
  rec$year <- substr(rec$AP_registered, 1, 4)
  rec$stratum <- paste(rec$AP_version, rec$year)
  # the same number from each form version and year, the rest at random
  set.seed(20261220)
  strata <- split(rec$id, rec$stratum)
  per <- max(1L, n %/% length(strata))
  pick <- unlist(lapply(strata, \(ids) if (length(ids) <= per) ids else sample(ids, per)), use.names = FALSE)
  if (length(pick) < n) pick <- c(pick, sample(setdiff(rec$id, pick), n - length(pick)))
  pick <- pick[seq_len(min(n, length(pick)))]
  rec <- rec[match(pick, rec$id), ]
  rec <- rec[order(rec$AP_version, rec$AP_registered), ]
  x <- load_parts()
  esc <- \(s) { s <- as.character(s %||% ""); s[is.na(s)] <- ""; s <- gsub("&", "&amp;", s, fixed = TRUE)
                gsub(">", "&gt;", gsub("<", "&lt;", s, fixed = TRUE), fixed = TRUE) }
  row <- \(k, v) paste0("<tr><th>", esc(k), "</th><td>", esc(v), "</td></tr>")
  body <- unlist(lapply(seq_len(nrow(rec)), \(i) {
    rr <- as.list(rec[i, ])
    # the file name in the backup (records of the first batches have none: there it is the code)
    key <- if (is.null(rr$backup_name) || is.na(rr$backup_name)) rr$id else rr$backup_name
    r <- x[[key]]
    q <- b$questions[b$questions$id == rr$id, ]
    q <- q[order(q$q_order), ]
    pdf <- paste0("https://archive.org/download/aspredicted/", key, ".pdf")
    c(paste0("<section id='", esc(rr$id), "'><h2>", i, ". ", esc(rr$id), " <small>form ", esc(rr$AP_version), ", ",
             esc(rr$year), " &middot; <a href='", pdf, "'>PDF</a></small></h2><div class='two'>"),
      # poppler's text is kept one page per element
      paste0("<pre class='pdf'>", paste(esc(r$poppler %||% "(no text kept)"), collapse = "\n<hr>"), "</pre>"),
      "<div class='fields'><table>",
      row("title", rr$title), row("AsPredicted number", rr$AP_number), row("created", rr$AP_created),
      row("made public", rr$AP_public), row("anonymous", rr$AP_anonymous), row("authors", rr$AP_authors),
      row("number of authors", rr$AP_authors_count), row("form version", rr$AP_version),
      row("address in the PDF", rr$footer_url), row("pages", rr$pages), "</table>",
      unlist(lapply(seq_len(nrow(q)), \(k) paste0("<h3>", q$q_number[k], ") ", esc(q$question[k]),
                                                 " <small>(", esc(q$field[k]), ")</small></h3><p class='ans'>",
                                                 esc(q$answer[k]), "</p>"))),
      "</div></div></section>")
  }))
  css <- paste("body{font-family:system-ui,sans-serif;margin:1.5em;max-width:110em}",
               ".two{display:grid;grid-template-columns:1fr 1fr;gap:1.5em;align-items:start}",
               "pre.pdf{white-space:pre-wrap;font-size:12px;background:#f6f6f6;padding:.8em;margin:0}",
               "table{border-collapse:collapse;font-size:14px}th{text-align:left;padding-right:1em;vertical-align:top;color:#555}",
               "h3{font-size:14px;margin:.9em 0 .2em}h3 small,h2 small{color:#666;font-weight:normal}",
               "p.ans{white-space:pre-wrap;font-size:14px;margin:0}section{border-top:2px solid #333;margin-top:2em}")
  html <- c("<!DOCTYPE html><html><head><meta charset='utf-8'><title>AsPredicted: hand check of records read from the backup</title>",
            paste0("<style>", css, "</style></head><body>"),
            paste0("<h1>AsPredicted: hand check of ", nrow(rec), " records read from the backup</h1>"),
            paste0("<p>Left: the text of the PDF as poppler gives it. Right: the fields read. Chosen at random, ",
                   per, " from each form version and year (", length(strata), " groups), from ",
                   nrow(b$records), " records read; made ", format(Sys.time(), "%Y-%m-%d %H:%M"), ".</p>"),
            body, "</body></html>")
  writeLines(enc2utf8(html), file.path(out, "backup_sample.html"), useBytes = TRUE)
  utils::write.csv(rec[, c("id", "backup_name", "stratum", "AP_version", "year", "pages")],
                   file.path(out, "backup_sample.csv"), row.names = FALSE)
  log_line(nrow(rec), "records in", file.path(out, "backup_sample.html"))
}

# ---------------------------------------------------------------------------
# 5. compare: against the table made in 2024 with tm::readPDF
# ---------------------------------------------------------------------------
if (step == "compare") {
  out <- file.path(dir, "compare")
  dir.create(out, showWarnings = FALSE)
  e <- new.env()
  load(if (length(args) > 1) args[2] else file.path(pdf_dir, "aspredicted.RData"), envir = e)
  old <- as.data.frame(e$aspredicted)
  old$id <- tolower(sub("\\.pdf$", "", basename(old$as_predicted_link)))
  p <- readRDS(file.path(dir, "parsed.rds"))
  rec <- p$records
  rec$id_l <- tolower(rec$id)
  norm <- \(s) trimws(gsub("[[:space:]\u00a0]+", " ", s))
  pairs <- list(title = c("title", "title_full"), created = c("created", "created_full"), authors = c("authors", "AP_authors"),
                Q1 = c("Q1", "AP_data"), Q2 = c("Q2", "AP_hypotheses"), Q3 = c("Q3", "AP_key_dv"),
                Q4 = c("Q4", "AP_conditions"), Q5 = c("Q5", "AP_analyses"), Q6 = c("Q6", "Q6_new"),
                Q7 = c("Q7", "AP_sample_size"), Q8 = c("Q8", "AP_anything_else"))
  rec$title_full <- ifelse(is.na(rec$AP_number), rec$title, paste0(rec$title, " (#", rec$AP_number, ")"))
  rec$created_full <- paste("Created:", rec$created_raw)
  rec$Q6_new <- dplyr::coalesce(rec$AP_outliers, rec$AP_secondary)
  # an answer to a question not recognised is not added to Q8 for this comparison
  rec$AP_anything_else <- p$questions$answer[p$questions$field %in% "AP_anything_else"][
    match(rec$id, p$questions$id[p$questions$field %in% "AP_anything_else"])]
  m <- match(old$id, rec$id_l)
  add <- function(...) { line <- paste0(...); cat(line, "\n"); line }
  say <- add("2024 rows: ", nrow(old), " (", length(unique(old$id)), " addresses); with a PDF read now: ", sum(!is.na(m)),
             "; 2024 rows without a PDF: ", sum(is.na(m)))
  old <- old[!is.na(m), ]
  new <- rec[m[!is.na(m)], ]
  res <- do.call(rbind, lapply(names(pairs), \(nm) {
    a <- norm(old[[pairs[[nm]][1]]])
    b <- norm(new[[pairs[[nm]][2]]])
    a_na <- is.na(a) | a == "" | a == "NA"
    b_na <- is.na(b) | b == ""
    same <- !a_na & !b_na & a == b
    kind <- ifelse(a_na & b_na, "both empty", ifelse(same, "same", ifelse(a_na, "only now", ifelse(b_na, "only 2024",
      ifelse(mapply(\(x, y) grepl(y, x, fixed = TRUE), a, b), "2024 has more text",
      ifelse(mapply(\(x, y) grepl(x, y, fixed = TRUE), a, b), "2024 has less text", "different"))))))
    data.frame(field = nm, id = old$id, version = new$AP_version, kind = kind, old = a, new = b)
  }))
  tab <- as.data.frame.matrix(table(res$field, res$kind))
  tab <- cbind(field = rownames(tab), tab)
  utils::write.csv(tab, file.path(out, "agreement.csv"), row.names = FALSE)
  # Why the two readings differ, from where they first part. Each reason is a
  # kind of mistake of the 2024 reading (text that is not the answer, or
  # text of the answer left out), or a difference in spaces or symbols only;
  # "other" is left for reading by hand.
  nows <- \(s) gsub("[[:space:]\u00a0\u200b]+", "", s)
  first_diff <- function(a, b) {
    a <- strsplit(a, "")[[1]]; b <- strsplit(b, "")[[1]]
    n <- min(length(a), length(b))
    i <- which(a[seq_len(n)] != b[seq_len(n)])[1]
    if (is.na(i)) n + 1 else i
  }
  why_differ <- function(field, kind, a, b) {
    if (kind %in% c("same", "both empty")) return(kind)
    if (kind == "only now") return(if (identical(b, "NA")) "the answer is the text 'NA', which 2024 took as empty" else "other")
    if (kind == "only 2024") return(if (grepl("^(Version of AsPredicted Questions: [0-9.]+ )?[0-9]\\) ", a)) "2024: the question as the answer of an empty question" else "other")
    if (nows(a) == nows(b)) return("spaces only")
    rest <- substr(a, first_diff(a, b), nchar(a))
    if (grepl("^ ?Version of AsPredicted Questions", rest)) return("2024: page footer inside the answer")
    if (grepl("^ ?(Made )?[Pp]ublic: ", rest) || (grepl("[Pp]ublic: [0-9]{2}/", a) && !grepl("[Pp]ublic: [0-9]{2}/", b)))
      return("2024: the 'Public:' line inside the answer")
    if (grepl("^ ?[0-9]\\) [A-Z]", rest)) return("2024: the next question inside the answer")
    if (field == "Q7" && startsWith(a, "number will be determined.")) return("2024: the end of the question inside the answer")
    if (startsWith(nows(b), nows(a))) return("2024: the end of the answer left out")
    if (field == "title" && kind == "2024 has less text") return("2024: the start of the title left out")
    if (nows(gsub("[^[:alnum:]]", "", a)) == nows(gsub("[^[:alnum:]]", "", b))) return("symbols only")
    "other"
  }
  res$why <- mapply(why_differ, res$field, res$kind, res$old, res$new, USE.NAMES = FALSE)
  why <- as.data.frame(table(why = res$why[!res$why %in% c("same", "both empty")]))
  why <- why[order(-why$Freq), ]
  utils::write.csv(why, file.path(out, "why_different.csv"), row.names = FALSE)
  print(why, row.names = FALSE)
  saveRDS(res, file.path(out, "pairs.rds"))
  print(tab)
  writeLines(c(say, utils::capture.output(print(tab)), "", utils::capture.output(print(why, row.names = FALSE))),
             file.path(out, "summary.txt"))
}

# ---------------------------------------------------------------------------
# Clear mistakes: a record is kept out of the tables (and its PDF kept in
# review/) when any of these holds. Each is a fact every correctly read
# AsPredicted PDF has, not a guess about its content.
# ---------------------------------------------------------------------------
known_versions <- c("1.01", "1.02", "1.03", "1.04", "1.05", "1.10", "2.00")
# characters poppler may give that are not text: the mark for a character its
# font cannot show, and the marks of writing direction it adds
ignorable_chars <- "[\ufffd\u200e\u200f\u202a-\u202e\u2066-\u2069]"

# The clear mistakes in what parse_one() gave for a PDF (`res`) and what the
# read step kept of it (`r`), as one text ("" when there are none)
check_record <- function(res, r) {
  rec <- res$record
  q <- res$questions
  p <- character(0)
  if (!is.null(r$error)) p <- c(p, paste("not read:", r$error))
  if (!is.null(rec$problems) && !is.na(rec$problems)) p <- c(p, rec$problems)
  if (is.null(q) || !nrow(q)) return(paste(c(p, "no questions"), collapse = "; "))
  if (nrow(q) != 8 || !identical(as.integer(q$q_number), seq_len(nrow(q)))) p <- c(p, "the questions are not 1 to 8")
  if (any(is.na(q$field))) p <- c(p, "a question is not one of AsPredicted's")
  if (!isTRUE(rec$AP_version %in% known_versions)) p <- c(p, paste("form version", rec$AP_version %||% NA, "is not known"))
  if (!isTRUE(grepl("^(tFPDF|mPDF|TCPDF)", rec$pdf_producer))) p <- c(p, paste("made by", rec$pdf_producer %||% NA, "not tFPDF, mPDF or TCPDF"))
  # (a PDF of the backup takes its code from this address, and parse_mpdf()
  # checks its address in the backup against its file name)
  addr <- \(u) tolower(sub("^https?://(www\\.)?", "", u %||% NA_character_))
  if (!identical(addr(rec$footer_url), addr(paste0("https://aspredicted.org/", rec$id, ".pdf"))))
    p <- c(p, paste("the PDF gives the address", rec$footer_url %||% NA))
  # (a title line with only the number is a preregistration registered without
  # a title: the number is read from that line)
  if ((is.na(rec$title %||% NA) || !nzchar(trimws(rec$title))) && !grepl("^[0-9]+$", rec$AP_number %||% "")) p <- c(p, "no title")
  if (!grepl("^[0-9]+$", rec$AP_number %||% "")) p <- c(p, "no AsPredicted number")
  made <- suppressWarnings(as.Date(rec$AP_registered %||% NA))
  if (is.na(made) || made < as.Date("2015-01-01") || made > Sys.Date()) p <- c(p, "the date of creation is missing or impossible")
  public <- suppressWarnings(as.Date(rec$public_date %||% NA))
  if (!is.na(public) && !is.na(made) && public < made) p <- c(p, "made public before it was created")
  if (!isTRUE(rec$AP_anonymous) && !isTRUE(rec$AP_authors_count >= 1)) p <- c(p, "no authors")
  # text the PDF has that was not read (poppler having less is poppler's loss)
  d <- tryCatch(char_diff(rec, q, r), error = \(e) NULL)
  if (is.null(d)) p <- c(p, "poppler gave no text to compare with") else {
    lost <- gsub(ignorable_chars, "", d$only_poppler)
    if (nzchar(lost)) p <- c(p, paste0("characters in the PDF that were not read: '", substr(lost, 1, 40), "'"))
  }
  paste(unique(p), collapse = "; ")
}

# The codes already read: in parts/ (the read and process steps)
codes_read <- function() {
  f <- list.files(file.path(dir, "parts"), "^part_\\d+\\.txt$", full.names = TRUE)
  unique(unlist(lapply(f, readLines, warn = FALSE)))
}

# The strings of one PDF and poppler's text, as the read step keeps them
read_pdf <- function(f) {
  info <- tryCatch(pdftools::pdf_info(f), error = \(e) NULL)
  producer <- info$keys$Producer %||% NA_character_
  if (grepl(word_producers, producer)) {
    # the backup's PDFs: the words as poppler reads them (see parse_mpdf())
    r <- tryCatch(list(words = mpdf_words(f)), error = \(e) list(error = conditionMessage(e)))
    r$pagesize <- unlist(pdftools::pdf_pagesize(f)[1, c("width", "height")])
    r$pages <- info$pages
    r$pdf_created <- if (!is.null(info$created)) format(info$created, "%Y-%m-%d %H:%M:%S", tz = "UTC") else NA_character_
  } else {
    r <- tryCatch(pdf_items(f), error = \(e) list(error = conditionMessage(e)))
  }
  r$producer <- producer
  r$code <- sub("\\.pdf$", "", basename(f))
  r$file <- f
  r$file_size <- file.size(f)
  r$file_mtime <- format(file.mtime(f), "%Y-%m-%d %H:%M:%S")
  r$poppler <- tryCatch(pdftools::pdf_text(f), error = \(e) NA_character_)
  r$poppler_info <- tryCatch(pdftools::pdf_info(f)[c("pages", "created", "keys")], error = \(e) NULL)
  r
}

ua <- "metacheck (https://www.scienceverse.org/metacheck/)"

# ---------------------------------------------------------------------------
# 8. list: the Internet Archive's index of aspredicted.org addresses (the
# first capture of each), one index page every 30 seconds, each page kept as
# it arrives. With a day (list 20261201), only addresses captured since then,
# into archive_index/since_<day>/: the weekly look for new preregistrations.
# AsPredicted has every PDF archived when it is made public.
# ---------------------------------------------------------------------------
if (step == "list") {
  since <- if (length(args) > 1) args[2] else NA
  out <- file.path(dir, "archive_index", if (!is.na(since)) paste0("since_", since) else "")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  q <- paste0("https://web.archive.org/cdx/search/cdx?url=aspredicted.org/&matchType=prefix&collapse=urlkey",
              if (!is.na(since)) paste0("&from=", since) else "")
  get <- function(url) {
    for (try in 1:6) {
      r <- tryCatch(httr2::request(url) |> httr2::req_user_agent(ua) |> httr2::req_timeout(300) |>
                      httr2::req_error(is_error = \(r) FALSE) |> httr2::req_perform(), error = \(e) NULL)
      if (!is.null(r) && httr2::resp_status(r) == 200) return(httr2::resp_body_string(r))
      log_line("status", if (is.null(r)) "no answer" else httr2::resp_status(r), "; waiting", 60 * try, "s")
      Sys.sleep(60 * try)
    }
    stop("the Archive did not answer: ", url)
  }
  pages_file <- file.path(out, "num_pages.txt")
  n <- if (file.exists(pages_file)) suppressWarnings(as.integer(readLines(pages_file)[1])) else NA
  if (is.na(n)) {
    # (the number of pages is given only without fl=)
    n <- as.integer(trimws(get(paste0(q, "&showNumPages=true"))))
    if (is.na(n)) stop("the Archive gave no number of pages")
    writeLines(as.character(n), pages_file)
  }
  for (pg in seq_len(n) - 1) {
    f <- file.path(out, sprintf("page_%02d.txt", pg))
    if (file.exists(f)) next
    Sys.sleep(30)
    txt <- get(paste0(q, "&fl=original,timestamp,mimetype,statuscode&page=", pg))
    writeLines(txt, f, useBytes = TRUE)
    log_line("page", pg + 1, "of", n, "-", length(strsplit(txt, "\n")[[1]]), "addresses")
  }
}

# ---------------------------------------------------------------------------
# 9. targets: the PDF addresses in the index pages that are not read yet,
# with the first capture (time and type) of each, in targets.rds. Since late
# 2024, aspredicted.org/<code>.pdf gives a web page with the preregistration
# and a "Download PDF" link, so the Archive has a PDF only of codes first
# captured before then (type application/pdf).
# ---------------------------------------------------------------------------
if (step == "targets") {
  pages <- list.files(file.path(dir, "archive_index"), "^page_\\d+\\.txt$", recursive = TRUE, full.names = TRUE)
  lines <- unlist(lapply(pages, readLines, warn = FALSE))
  lines <- lines[nzchar(lines)]
  x <- do.call(rbind, lapply(strsplit(lines, " ", fixed = TRUE), \(v) v[1:4]))
  idx <- data.frame(original = x[, 1], timestamp = x[, 2], mime = x[, 3], status = x[, 4])
  path <- sub("^https?://(www\\.)?aspredicted\\.org(:\\d+)?/?", "", idx$original, ignore.case = TRUE)
  idx <- idx[grepl("^[A-Za-z0-9_-]+\\.pdf$", path) & idx$status == "200", ]
  idx$code <- tolower(sub("\\.pdf$", "", sub("^https?://[^/]+/", "", idx$original), ignore.case = TRUE))
  # each code once: its first capture as a PDF if there is one
  idx <- idx[order(idx$code, idx$mime != "application/pdf", idx$timestamp), ]
  idx <- idx[!duplicated(idx$code), ]
  read <- codes_read()
  t <- idx[!idx$code %in% read, c("code", "original", "timestamp", "mime")]
  saveRDS(t, file.path(dir, "targets.rds"))
  log_line(nrow(idx), "PDF addresses in the index,", sum(idx$code %in% read), "read before,", nrow(t), "to download:",
           sum(t$mime == "application/pdf"), "captured as PDF by the Archive,", sum(t$mime != "application/pdf"), "only as a web page")
}

# ---------------------------------------------------------------------------
# 10. download <archive|aspredicted> [n]: the PDFs of targets.rds into
# download/, one at a time, ASPREDICTED_WAIT seconds apart (default 5). Two
# runs share the work, one for each source: the Archive's copies of codes it
# captured as PDF, from the oldest; and aspredicted.org (its page, then the
# PDF behind its "Download PDF" link, 1 second later), from the newest. Each
# skips what is read or downloaded, by either, so they meet in between, and a
# code one source cannot give is left to the other. A PDF is written as
# <code>.pdf.tmp and then renamed, so the process step never reads half a
# file. After a refusal (429, 403, 503, no answer) a run waits 1, 2, 4, 8, 16
# minutes and stops at the sixth in a row. Every request is logged in
# download/log_<source>.tsv. With n, at most n PDFs.
# ---------------------------------------------------------------------------
#
# download backup [n]: the PDFs of AsPredicted's own backup at the Internet
# Archive (https://archive.org/details/aspredicted, uploaded by AsPredicted
# since November 2025: every public preregistration, made again with mPDF and
# named by code or AsPredicted number), from the list in
# archive_item/metadata.json (https://archive.org/metadata/aspredicted). Left
# out: the files its torrent holds (archive_item/torrent_files.txt, aria2c
# --show-files of aspredicted_archive.torrent; the torrent brings those), and
# the codes already read from AsPredicted's own PDFs (which also give the date
# a preregistration was made public). The files keep the backup's names.
# ASPREDICTED_DOWNLOAD_DIR sets the folder (default download/).
# ---------------------------------------------------------------------------
if (step == "download") {
  src <- args[2]
  if (!isTRUE(src %in% c("archive", "aspredicted", "backup", "backup2"))) stop("download archive, aspredicted, backup or backup2")
  limit <- if (length(args) > 2) as.integer(args[3]) else Inf
  wait <- as.numeric(Sys.getenv("ASPREDICTED_WAIT", "5"))
  dl <- Sys.getenv("ASPREDICTED_DOWNLOAD_DIR", file.path(dir, "download"))
  dir.create(dl, recursive = TRUE, showWarnings = FALSE)
  if (src %in% c("backup", "backup2")) {
    m <- jsonlite::fromJSON(file.path(dir, "archive_item", "metadata.json"))
    name <- sub("\\.pdf$", "", m$files$name[grepl("^[^/]+\\.pdf$", m$files$name)])
    tf <- file.path(dir, "archive_item", "torrent_files.txt")
    in_torrent <- if (file.exists(tf)) sub("^.*/aspredicted/(.*)\\.pdf$", "\\1",
                                           grep("/aspredicted/[^/]+\\.pdf$", readLines(tf, warn = FALSE), value = TRUE)) else character(0)
    # (archive_item/torrent_skip.txt: files of the torrent whose size at the
    # Archive is no longer the torrent's, so the torrent cannot give them)
    sk <- file.path(dir, "archive_item", "torrent_skip.txt")
    if (file.exists(sk)) in_torrent <- setdiff(in_torrent, readLines(sk, warn = FALSE))
    name <- name[!name %in% in_torrent & !gsub("_", "-", tolower(name)) %in% codes_read()]
    t <- data.frame(code = name, timestamp = "", original = paste0("https://archive.org/download/aspredicted/", name, ".pdf"))
    # backup2 goes through the list from the end, so two runs into the same
    # folder share the work and meet in between
    if (src == "backup2") t <- t[rev(seq_len(nrow(t))), ]
    log_line(length(in_torrent), "files in the torrent;", nrow(t), "other files of the backup to download")
  } else {
    t <- readRDS(file.path(dir, "targets.rds"))
    t <- if (src == "archive") t[t$mime == "application/pdf", ][order(t$timestamp[t$mime == "application/pdf"]), ] else
      t[order(t$timestamp, decreasing = TRUE), ]
  }
  logf <- file.path(dl, paste0("log_", src, ".tsv"))
  if (!file.exists(logf)) cat("time\tcode\tstatus\tbytes\tseconds\tresult\n", file = logf)
  tried <- utils::read.delim(logf, colClasses = "character")$code
  request <- function(url, referer = NULL) {
    req <- httr2::request(url) |> httr2::req_user_agent(ua) |> httr2::req_timeout(120) |>
      httr2::req_headers(`Accept-Encoding` = "gzip, deflate") |> httr2::req_error(is_error = \(r) FALSE)
    if (!is.null(referer)) req <- httr2::req_headers(req, Referer = referer)
    tryCatch(httr2::req_perform(req), error = \(e) conditionMessage(e))
  }
  # one PDF: list(status, body = the PDF or NULL, result)
  fetch <- function(row) {
    if (src %in% c("backup", "backup2")) {
      r <- request(row$original)
    } else if (src == "archive") {
      r <- request(paste0("https://web.archive.org/web/", row$timestamp, "id_/", row$original))
    } else {
      page <- paste0("https://aspredicted.org/", row$code, ".pdf")
      r <- request(page)
      if (!is.character(r) && httr2::resp_status(r) == 200) {
        h <- tryCatch(xml2::read_html(httr2::resp_body_string(r, encoding = "UTF-8")), error = \(e) NULL)
        href <- if (is.null(h)) NA else xml2::xml_attr(xml2::xml_find_first(h, "//a[contains(., 'Download PDF')]"), "href")
        if (is.na(href)) return(list(status = 200, body = NULL, result = "page without a Download PDF link"))
        Sys.sleep(1)
        r <- request(xml2::url_absolute(href, "https://aspredicted.org/"), referer = page)
      }
    }
    if (is.character(r)) return(list(status = NA, body = NULL, result = paste("no answer:", substr(r, 1, 80))))
    s <- httr2::resp_status(r)
    if (s != 200) return(list(status = s, body = NULL, result = "not 200"))
    b <- httr2::resp_body_raw(r)
    if (length(b) < 1000 || rawToChar(b[1:5]) != "%PDF-") return(list(status = s, body = NULL, result = "not a PDF"))
    list(status = s, body = b, result = "PDF")
  }
  read <- codes_read()
  refused <- 0
  got <- 0
  k <- 1
  while (k <= nrow(t) && got < limit) {
    code <- t$code[k]
    if (k %% 100 == 0) read <- codes_read()
    have <- c(read, sub("\\.pdf$", "", list.files(dl, "\\.pdf$")), sub("\\.pdf$", "", list.files(file.path(dir, "review"), "\\.pdf$")))
    if (code %in% c(have, tried)) { k <- k + 1; next }
    t0 <- Sys.time()
    a <- fetch(t[k, ])
    secs <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
    cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), code, a$status %||% NA, length(a$body), secs, a$result, sep = "\t", file = logf, append = TRUE)
    cat("\n", file = logf, append = TRUE)
    if (is.na(a$status) || a$status %in% c(403, 429, 503)) {
      refused <- refused + 1
      if (refused >= 6) { log_line(src, "- refused 6 times in a row: stopped"); quit(save = "no", status = 1) }
      log_line(src, "-", code, a$status, a$result, "- waiting", 2^(refused - 1), "minutes")
      Sys.sleep(60 * 2^(refused - 1))
      # the backup has a few files closed to the public (403 for that file
      # while the others come): such a file is left and the next one asked;
      # when the next ones are refused too, the waits grow and the run stops
      if (src %in% c("backup", "backup2") && identical(a$status, 403L)) { tried <- c(tried, code); k <- k + 1 }
      next
    }
    refused <- 0
    if (!is.null(a$body)) {
      tmp <- file.path(dl, paste0(code, ".pdf.tmp"))
      writeBin(a$body, tmp)
      file.rename(tmp, file.path(dl, paste0(code, ".pdf")))
      got <- got + 1
    }
    tried <- c(tried, code)
    if (got %% 50 == 0 && !is.null(a$body)) log_line(src, "-", got, "PDFs")
    k <- k + 1
    Sys.sleep(wait)
  }
  writeLines(format(Sys.time()), file.path(dl, paste0("finished_", src, ".txt")))
  log_line(src, "-", got, "PDFs downloaded; finished")
}

# ---------------------------------------------------------------------------
# 11. process [once]: reads the PDFs in download/ as they arrive, up to 200 at
# a time, into parts/ (as the read step), parses them, and checks each record
# for clear mistakes (check_record()). The records go to records/batch_<n>.rds
# with their mistakes, if any; a PDF without mistakes is deleted (parts/ keeps
# all that parsing needs), one with mistakes moves to review/. Waits for new
# PDFs until every download run that wrote to the folder (log_<source>.tsv)
# has finished (finished_<source>.txt), or, with `once`, stops when the folder
# is empty. The folder is ASPREDICTED_DOWNLOAD_DIR (default download/), as for
# the download step; PDFs of AsPredicted's backup are read with parse_mpdf().
# ASPREDICTED_SOURCE names where the PDFs came from ("backup" for the backup).
# ---------------------------------------------------------------------------
if (step == "process") {
  use_metacheck()
  once <- identical(args[2], "once")
  dl <- Sys.getenv("ASPREDICTED_DOWNLOAD_DIR", file.path(dir, "download"))
  rv <- file.path(dir, "review")
  bt <- file.path(dir, "records")
  for (d in c(dl, rv, bt)) dir.create(d, showWarnings = FALSE)
  lay_stored <- if (file.exists(file.path(dir, "parsed.rds"))) readRDS(file.path(dir, "parsed.rds"))$layout else list()
  repeat {
    files <- sort(list.files(dl, "\\.pdf$", full.names = TRUE))
    if (!length(files)) {
      runs <- sub("^log_(.*)\\.tsv$", "\\1", list.files(dl, "^log_.*\\.tsv$"))
      if (once || all(file.exists(file.path(dl, paste0("finished_", runs, ".txt"))))) break
      Sys.sleep(30)
      next
    }
    files <- files[seq_len(min(200, length(files)))]
    xb <- lapply(files, read_pdf)
    names(xb) <- vapply(xb, \(r) r$code, "")
    # ASPREDICTED_PART: a fixed part number, for a one-off run (such as PDFs of
    # review/ read again) beside a running one, whose numbers it must not take
    n_part <- suppressWarnings(as.integer(Sys.getenv("ASPREDICTED_PART")))
    if (is.na(n_part)) n_part <- length(list.files(file.path(dir, "parts"), "^part_\\d+\\.txt$")) + 1
    path <- file.path(dir, "parts", sprintf("part_%04d", n_part))
    saveRDS(xb, paste0(path, ".rds"))
    writeLines(names(xb), paste0(path, ".txt"))
    # the layout measured over all PDFs, and over these for a kind of page not seen before
    lay <- lay_stored
    new <- tryCatch(measure_layout(xb), error = \(e) list())
    for (key in setdiff(names(new), names(lay))) lay[[key]] <- new[[key]]
    res <- lapply(xb, parse_any, lay = lay)
    mistakes <- vapply(names(res), \(id) check_record(res[[id]], xb[[id]]), "")
    # one record per PDF, in the order of the files (a PDF of the backup is
    # named by AsPredicted number or by another address, not always its code)
    records <- dplyr::bind_rows(lapply(res, `[[`, "record"))
    records$mistakes <- unname(mistakes)
    # where the PDFs came from: ASPREDICTED_SOURCE, "backup" for the backup
    # at the Internet Archive (default "pdf", AsPredicted's own PDFs)
    records$source <- Sys.getenv("ASPREDICTED_SOURCE", "pdf")
    saveRDS(list(records = records, questions = dplyr::bind_rows(lapply(res, `[[`, "questions")),
                 authors = dplyr::bind_rows(lapply(res, `[[`, "authors")),
                 breaks = dplyr::bind_rows(lapply(res, `[[`, "breaks")), lines = lapply(res, `[[`, "lines")),
            file.path(bt, sprintf("batch_%04d.rds", n_part)))
    bad <- names(mistakes)[nzchar(mistakes)]
    for (id in bad) {
      file.rename(file.path(dl, paste0(id, ".pdf")), file.path(rv, paste0(id, ".pdf")))
      cat(id, "\t", mistakes[[id]], "\n", sep = "", file = file.path(rv, "review.tsv"), append = TRUE)
    }
    unlink(file.path(dl, paste0(setdiff(names(xb), bad), ".pdf")))
    log_line("part", n_part, "-", length(xb), "PDFs read,", length(bad), "with clear mistakes (in review/)")
  }
  log_line("processing finished")
}

# ---------------------------------------------------------------------------
# 12. backup_check <folder> [n]: how well parse_mpdf() reads the backup's PDFs,
# against AsPredicted's own PDFs of the same preregistrations read with
# parse_one() (parsed.rds), for up to n PDFs of the folder (named by code) that
# parsed.rds also has. Each field is identical, the same but for spaces and
# line breaks (either reader can misjudge a line end), or different. Writes
# check/backup_check.txt and check/backup_pairs.rds; changes no file.
# ---------------------------------------------------------------------------
if (step == "backup_check") {
  use_metacheck()
  folder <- args[2]
  n <- if (length(args) > 2) as.integer(args[3]) else Inf
  p <- readRDS(file.path(dir, "parsed.rds"))
  truth <- p$records
  truth$code <- tolower(sub("\\.pdf$", "", basename(truth$footer_url)))
  files <- list.files(folder, "\\.pdf$", full.names = TRUE)
  files <- files[file.size(files) > 1000 & tolower(sub("\\.pdf$", "", basename(files))) %in% truth$code]
  set.seed(1)
  if (length(files) > n) files <- sample(files, n)
  log_line(length(files), "PDFs of the backup that AsPredicted's own PDFs also give")
  fields <- c("title", "AP_number", "AP_version", "AP_created", "AP_anonymous", "AP_authors_count", "AP_authors",
              names(.ap_questions))
  rows <- list()
  for (f in files) {
    r <- read_pdf(f)
    res <- parse_any(r, p$layout)
    rec <- res$record
    tr <- truth[match(rec$id, truth$code), ]
    mist <- check_record(res, r)
    for (fl in fields) {
      a <- as.character(rec[[fl]] %||% NA)
      b <- as.character(tr[[fl]])
      kind <- if (identical(a, b)) "identical" else if (is.na(a) || is.na(b)) "missing in one" else
        if (gsub("\\s+", " ", trimws(a)) == gsub("\\s+", " ", trimws(b))) "spaces or line breaks" else "different"
      rows[[length(rows) + 1]] <- data.frame(file = basename(f), id = rec$id, field = fl, kind = kind,
                                             backup = a, original = b, mistakes = mist)
    }
  }
  res <- do.call(rbind, rows)
  tab <- as.data.frame.matrix(table(res$field, res$kind))
  out <- file.path(dir, "check")
  dir.create(out, showWarnings = FALSE)
  saveRDS(res, file.path(out, "backup_pairs.rds"))
  recs <- res[!duplicated(res$file), ]
  say <- c(paste(length(files), "PDFs;", sum(nzchar(recs$mistakes)), "with clear mistakes"),
           utils::capture.output(print(tab)),
           "clear mistakes:", utils::capture.output(print(sort(table(unlist(strsplit(recs$mistakes[nzchar(recs$mistakes)], "; "))), decreasing = TRUE))))
  writeLines(say, file.path(out, "backup_check.txt"))
  cat(say, sep = "\n")
}

# ---------------------------------------------------------------------------
# 6. build: the public and the private tables
# ---------------------------------------------------------------------------

# as registries/private.R of the snapshots
email_pattern <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(\\.[A-Za-z0-9-]+)*\\.[A-Za-z]{2,}"
email_mask <- "[e-mail address removed]"

if (step == "build") {
  use_metacheck()
  p <- readRDS(file.path(dir, "parsed.rds"))
  x <- load_parts()
  # the records the process step read since the parse step
  bfiles <- sort(list.files(file.path(dir, "records"), "^batch_\\d+\\.rds$", full.names = TRUE))
  if (length(bfiles)) {
    # newest batch first: a PDF read again (after a fix) replaces what an
    # earlier batch had; a record of AsPredicted's own PDFs (parse step) is
    # kept before one of the backup, as it has the day it was made public and
    # the e-mail addresses given when it was registered
    b <- lapply(rev(bfiles), readRDS)
    n0 <- nrow(p$records)
    taken <- p$records$id
    for (z in b) {
      ids <- setdiff(unique(z$records$id), taken)
      if (!length(ids)) next
      for (part in c("records", "questions", "authors"))
        if (!is.null(z[[part]]) && "id" %in% names(z[[part]]))
          p[[part]] <- dplyr::bind_rows(p[[part]], z[[part]][z[[part]]$id %in% ids, , drop = FALSE])
      taken <- c(taken, ids)
    }
    log_line(nrow(p$records) - n0, "records from the process step added to the", n0, "of the parse step")
  }
  # the backup holds some PDFs under two names (by code and by AsPredicted
  # number): one record of each is kept
  twice <- sum(duplicated(p$records$id))
  if (twice) log_line(twice, "records left out that another file name of the same PDF also gave")
  p$records <- p$records[!duplicated(p$records$id), , drop = FALSE]
  p$questions <- p$questions[!duplicated(p$questions[, c("id", "q_order")]), , drop = FALSE]
  p$authors <- p$authors[!duplicated(p$authors[, c("id", "author_order")]), , drop = FALSE]
  # a PDF of the backup is kept in parts/ under its file name
  key <- if ("backup_name" %in% names(p$records)) ifelse(is.na(p$records$backup_name), p$records$id, p$records$backup_name) else p$records$id
  # clear mistakes (check_record()), for the records not checked when they were read
  if (!"mistakes" %in% names(p$records)) p$records$mistakes <- NA_character_
  todo <- which(is.na(p$records$mistakes))
  p$records$mistakes[todo] <- vapply(todo, \(i) {
    id <- p$records$id[i]
    check_record(list(record = as.list(p$records[i, ]), questions = p$questions[p$questions$id == id, ]), x[[key[i]]])
  }, "")
  names(key) <- p$records$id
  bad <- p$records[nzchar(p$records$mistakes), c("id", "mistakes")]
  dir.create(file.path(dir, "review"), showWarnings = FALSE)
  utils::write.table(bad, file.path(dir, "review", "left_out.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
  log_line(nrow(bad), "of", nrow(p$records), "records left out for clear mistakes (review/left_out.tsv)")
  rec <- p$records[!nzchar(p$records$mistakes), ]
  qs <- p$questions[p$questions$id %in% rec$id, ]
  p$authors <- p$authors[p$authors$id %in% rec$id, ]
  rec$url <- paste0("https://aspredicted.org/", rec$id, ".pdf")
  # the day the PDF was downloaded: its file's date
  rec$snapshot_date <- substr(vapply(rec$id, \(id) x[[key[[id]]]]$file_mtime %||% NA_character_, ""), 1, 10)
  # "pdf": AsPredicted's own PDF; "backup": its backup at the Internet
  # Archive (the process step writes the source of what it read)
  if (!"source" %in% names(rec)) rec$source <- NA_character_
  rec$source[is.na(rec$source)] <- "pdf"
  info_cols <- c("title", "AP_title", "AP_created", "AP_data", "AP_hypotheses", "AP_key_dv", "AP_conditions",
                 "AP_analyses", "AP_outliers", "AP_secondary", "AP_sample_size", "AP_anything_else", "AP_version",
                 "AP_registered", "AP_anonymous", "AP_number", "AP_status", "AP_authors_count", "AP_bundle")
  extra <- c("AP_public", "public_date", "public_label", "created_raw", "public_raw", "n_questions", "form",
             "other_questions", "pages", "title_lines", "footer_text", "footer_url", "footer_archive_url",
             "pdf_producer", "pdf_created", "file_size", "problems", "snapshot_date", "source",
             "pdf_generated", "backup_name", "authors_heading")
  for (cc in setdiff(c(info_cols, extra), names(rec))) rec[[cc]] <- NA
  public <- as.data.frame(rec[, c("id", "url", info_cols, extra)])
  private <- data.frame(id = rec$id, AP_authors = rec$AP_authors)
  # e-mail addresses in public text are replaced; the text as it was is kept
  # in the private table, in a column of the same name
  for (col in setdiff(names(public)[vapply(public, is.character, TRUE)], c("id", "url"))) {
    i <- which(grepl(email_pattern, public[[col]], perl = TRUE))
    if (!length(i)) next
    orig <- rep(NA_character_, nrow(public))
    orig[i] <- public[[col]][i]
    private[[col]] <- orig
    public[[col]][i] <- gsub(email_pattern, email_mask, public[[col]][i], perl = TRUE)
    log_line(length(i), "e-mail addresses removed from", col)
  }
  qpub <- as.data.frame(qs[, c("id", "q_order", "q_number", "field", "question", "answer")])
  qi <- which(grepl(email_pattern, qpub$answer, perl = TRUE))
  qpriv <- qpub[qi, c("id", "q_order", "answer")]
  qpub$answer[qi] <- gsub(email_pattern, email_mask, qpub$answer[qi], perl = TRUE)
  left <- c(names(public)[vapply(public, \(v) is.character(v) && any(grepl(email_pattern, v, perl = TRUE)), TRUE)],
            if (any(grepl(email_pattern, qpub$answer, perl = TRUE))) "questions")
  if (length(left)) stop("e-mail addresses left in public columns: ", paste(left, collapse = ", "))
  public <- public[order(public$id, method = "radix"), ]
  saveRDS(public, file.path(dir, "aspredicted.rds"))
  con <- gzfile(file.path(dir, "aspredicted.tsv.gz"), "w", encoding = "UTF-8")
  utils::write.table(public, con, sep = "\t", quote = TRUE, row.names = FALSE, na = "")
  close(con)
  arrow::write_parquet(public, file.path(dir, "aspredicted.parquet"), compression = "zstd")
  saveRDS(qpub, file.path(dir, "aspredicted_questions.rds"))
  arrow::write_parquet(qpub, file.path(dir, "aspredicted_questions.parquet"), compression = "zstd")
  dir.create(file.path(dir, "private"), showWarnings = FALSE)
  saveRDS(private, file.path(dir, "private", "aspredicted_private.rds"))
  arrow::write_parquet(private, file.path(dir, "private", "aspredicted_private.parquet"), compression = "zstd")
  saveRDS(qpriv, file.path(dir, "private", "aspredicted_questions_private.rds"))
  authors <- as.data.frame(p$authors[, c("id", "author_order", "name", "affiliation", "email", "line")])
  saveRDS(authors, file.path(dir, "private", "aspredicted_authors.rds"))
  log_line(nrow(public), "preregistrations,", nrow(qpub), "questions,", nrow(authors), "authors written to", dir)
}

# ---------------------------------------------------------------------------
# 7. api_check: the same preregistrations from ResearchBox's API, field by
# field. NOT RUN by this script's other steps, and only with
# ASPREDICTED_API_CHECK=yes: ResearchBox allows one request at a time, at
# least 5 seconds apart, at most 200 a day, and blocks the key after 5
# identifiers in 24 hours that it cannot find or that are not public. Each
# request is spaced by 10 seconds; the step stops at the first identifier the
# API does not find (metacheck's own count of those stops it at 4 anyway),
# and answers are kept in api_check/<id>.rds, so a restart asks only the rest.
# Needs RESEARCHBOX_API_KEY (rbox_token()).
# ---------------------------------------------------------------------------
if (step == "api_check") {
  if (!identical(Sys.getenv("ASPREDICTED_API_CHECK"), "yes")) stop("set ASPREDICTED_API_CHECK=yes to ask ResearchBox's API")
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  n <- if (length(args) > 1) as.integer(args[2]) else 40
  out <- file.path(dir, "api_check")
  dir.create(out, showWarnings = FALSE)
  p <- readRDS(file.path(dir, "parsed.rds"))
  # the records of AsPredicted's own PDFs (parse step) and of the backup's
  # (process step), each compared with the API on its own
  b <- load_batches()
  rec <- dplyr::bind_rows(dplyr::mutate(p$records, source = "own"),
                          b$records[b$records$source %in% "backup" & !nzchar(b$records$mistakes %||% ""), ])
  rec$stratum <- paste(rec$source, rec$AP_version, substr(rec$AP_registered, 1, 4))
  # the PDFs read without any problem, spread over source, versions and years,
  # and those of the parse step with the most line ends that could have gone
  # either way. Codes of digits only (the oldest form) are left out: the API
  # may not know them, and ResearchBox blocks a key that asks for 5 unknown
  # codes in a day.
  set.seed(1)
  ok <- rec[is.na(rec$problems) & !grepl("^[0-9]+$", rec$id), ]
  per <- max(1L, (n - 10L) %/% length(unique(ok$stratum)))
  key <- \(src, id) paste(src, id)
  pick <- unique(c(unlist(lapply(split(key(ok$source, ok$id), ok$stratum), \(i) head(sample(i), per))),
                   key("own", head(p$questions$id[order(-p$questions$breaks_close)], 10))))
  pick <- head(pick, n)
  for (k in pick) {
    src <- sub(" .*", "", k)
    id <- sub("^[a-z]+ ", "", k)
    # a code is asked once: the answer is kept for both sources
    path <- file.path(out, paste0(id, ".rds"))
    if (!file.exists(path)) {
      a <- metacheck:::.aspredicted_info_api(paste0("https://aspredicted.org/", id, ".pdf"))
      if (!is.null(a$error)) { log_line(id, "-", a$error, "- stopped"); break }
      saveRDS(a, path)
      log_line(id, "read")
      Sys.sleep(10)
    }
  }
  # every source a code was picked for (and earlier picks of the parse step)
  picked <- data.frame(source = sub(" .*", "", pick), id = sub("^[a-z]+ ", "", pick))
  got <- list.files(out, "\\.rds$", full.names = TRUE)
  got <- got[basename(got) != "comparison.rds"]
  if (!length(got)) stop("no answer of the API kept yet in ", out)
  api <- dplyr::bind_rows(lapply(got, readRDS))
  api$id <- sub("\\.pdf$", "", basename(api$ap_url))
  extra <- data.frame(source = "own", id = setdiff(api$id[api$id %in% rec$id[rec$source == "own"]], picked$id))
  picked <- unique(rbind(picked, extra))
  picked <- picked[picked$id %in% api$id, ]
  api <- api[match(picked$id, api$id), ]
  api$source <- picked$source
  cols <- c("title", "AP_created", names(metacheck:::.ap_questions), "AP_version", "AP_number", "AP_authors_count")
  norm_nl <- \(s) trimws(gsub("[ \t]+\n", "\n", gsub("\r\n?", "\n", s)))
  cmp <- do.call(rbind, lapply(cols, \(f) {
    a <- norm_nl(as.character(api[[f]]))
    b <- norm_nl(as.character(rec[[f]][match(key(api$source, api$id), key(rec$source, rec$id))]))
    data.frame(field = f, source = api$source, id = api$id, exact = (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b),
               same_words = (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & gsub("\\s+", " ", a) == gsub("\\s+", " ", b)),
               api = a, pdf = b)
  }))
  saveRDS(cmp, file.path(out, "comparison.rds"))
  agg <- stats::aggregate(cbind(exact, same_words) ~ source + field, cmp, \(v) round(100 * mean(v), 1))
  utils::write.csv(agg, file.path(out, "agreement.csv"), row.names = FALSE)
  print(table(source = api$source))
  print(agg)
}

# ---------------------------------------------------------------------------
# 13. update [n]: the preregistrations AsPredicted added to its backup at the
# Internet Archive (item "aspredicted") since the tables were built, added to
# the public and the private table in this folder (aspredicted.parquet,
# private/aspredicted_private.parquet). Run every day on the EOSC computer by
# the snapshots' update.sh aspredicted, which then publishes the tables.
#
# 1. The list of the backup's files; the PDFs whose name is neither a code, an
#    AsPredicted number or a file name of the table, nor one this step looked
#    at before (update/files.tsv), are new to it.
# 2. Each such PDF is downloaded from the Internet Archive (no limit there;
#    one every ASPREDICTED_WAIT seconds, default 2), and its AsPredicted
#    number ("(#77009)" after the title) and its code (the address it gives,
#    "Available at https://aspredicted.org/<code>.pdf") are read from its
#    text. Many are a second name of a preregistration already in the table
#    (a share code such as 116_HLW): those are "known", and their PDF is
#    deleted. The PDF of a preregistration not in the table is kept, as
#    update/pdf/<code>.pdf, until it is added. ASPREDICTED_DOWNLOADS limits
#    how many are downloaded in one run (update.sh: 600); the rest wait.
# 3. ResearchBox's API is asked for the preregistrations not in the table, by
#    the code in their own PDF: each exists and is public, as AsPredicted's
#    backup holds only public preregistrations. ResearchBox allows one request
#    at a time, at least 5 seconds apart, 200 a day, and blocks the key after
#    5 identifiers in 24 hours that it cannot find or that are not public:
#    requests are 10 seconds apart, at most n a run (default 150, leaving
#    room for other use of the key), and the run stops asking at the first
#    answer that is not this preregistration. A code ResearchBox does not
#    find, or that gives another number, is not asked again and not added.
#    Each answer is kept in update/api/<code>.rds. ResearchBox blocks a key
#    easily, so the API is used only with ASPREDICTED_API=yes, and any
#    problem with it (a refused key, a limit, an identifier it does not find,
#    another number) writes update/api_stopped.txt: while that file is there,
#    the API is not used again, until a person has looked and removed it.
# 4. When the API cannot be used (no key, a refused key, a limit, or skipped),
#    the preregistrations left are read from their PDF, as the process step
#    reads the backup's PDFs (parse_any(), check_record()). On 2026-12-23
#    ResearchBox refused the key from the EOSC computer while it accepted it
#    elsewhere, so this is how they are read there until it accepts it. A
#    record with a clear mistake is not added; its PDF goes to update/review/.
# 5. The answers and the records read become rows of the tables (source "api"
#    or "backup", the day of the request or the download as snapshot_date);
#    the authors go to the private table, and e-mail addresses in other text
#    are replaced, as in the build step. The tables as they were are kept as
#    <file>.before_update.
#
# Exit status: 0 when it ended as planned (also with nothing new, and when the
# API could not be used and the PDFs were read instead), 1 for anything else.
# update/last.txt has the run's numbers, update/api_note.txt why the API was
# not used (when it was not).
# ---------------------------------------------------------------------------
if (step == "update") {
  use_metacheck()
  n_api <- if (length(args) > 1) as.integer(args[2]) else 150L
  wait <- as.numeric(Sys.getenv("ASPREDICTED_WAIT", "2"))
  up <- file.path(dir, "update")
  for (d in c("api", "pdf", "review")) dir.create(file.path(up, d), recursive = TRUE, showWarnings = FALSE)
  unlink(file.path(up, "api_note.txt"))
  pub_path <- file.path(dir, "aspredicted.parquet")
  priv_path <- file.path(dir, "private", "aspredicted_private.parquet")
  if (!file.exists(pub_path) || !file.exists(priv_path)) stop("no tables in ", dir, ": build them first")
  public <- as.data.frame(arrow::read_parquet(pub_path))
  private <- as.data.frame(arrow::read_parquet(priv_path))

  # what was done with each file of the backup: "known", "new", "added", or
  # why it was left ("download: 403", "number or code not read", "api: ...",
  # "pdf: ...")
  state_path <- file.path(up, "files.tsv")
  state_cols <- c("name", "mtime", "ap_number", "code", "result", "time")
  state <- if (file.exists(state_path)) utils::read.delim(state_path, colClasses = "character", na.strings = "", quote = "") else
    as.data.frame(stats::setNames(replicate(length(state_cols), character(0), simplify = FALSE), state_cols))
  save_state <- function() {
    utils::write.table(state, paste0(state_path, ".tmp"), sep = "\t", quote = FALSE, row.names = FALSE, na = "")
    file.rename(paste0(state_path, ".tmp"), state_path)
  }
  note <- function(name, mtime, ap_number, code, result) {
    row <- data.frame(name = name, mtime = mtime, ap_number = ap_number %||% NA_character_,
                      code = code %||% NA_character_, result = result, time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
    state <<- rbind(state[state$name != name, , drop = FALSE], row)
  }
  set_result <- function(codes, result) state$result[state$code %in% codes & state$result %in% "new"] <<- result
  in_table <- function(code, number) code %in% public$id | number %in% public$AP_number

  # 1. the backup's PDFs not looked at before, oldest first
  # (the list is over 15 MB and often takes more than a minute to arrive)
  m <- tryCatch(httr2::request("https://archive.org/metadata/aspredicted") |>
                  httr2::req_user_agent(ua) |> httr2::req_timeout(900) |>
                  httr2::req_retry(max_tries = 4, retry_on_failure = TRUE, backoff = \(i) 60 * i,
                                   is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
                  httr2::req_perform() |> httr2::resp_body_string() |> jsonlite::fromJSON(),
                error = \(e) { log_line("the Internet Archive's list:", conditionMessage(e)); NULL })
  if (!is.data.frame(m$files)) stop("the Internet Archive gave no list of the backup's files")
  files <- m$files[grepl("^[^/]+\\.pdf$", m$files$name), c("name", "mtime")]
  files$stem <- sub("\\.pdf$", "", files$name)
  files <- files[!files$stem %in% c(public$id, public$AP_number, public$backup_name, state$name), ]
  files <- files[order(as.numeric(files$mtime)), ]
  max_dl <- suppressWarnings(as.numeric(Sys.getenv("ASPREDICTED_DOWNLOADS", "Inf")))
  files <- utils::head(files, if (is.na(max_dl)) Inf else max_dl)
  log_line(sum(grepl("\\.pdf$", m$files$name)), "PDFs in the backup,", nrow(files), "to look at")

  # 2. the number and the code of each, from the PDF's text
  read_ids <- function(pdf) {
    t <- tryCatch(paste(pdftools::pdf_text(pdf), collapse = "\n"), error = \(e) NA_character_)
    num <- regmatches(t, regexec("\\(#([0-9]+)\\)", t))[[1]][2]
    code <- regmatches(t, regexec("Available at https?://(?:www\\.)?aspredicted\\.org/([A-Za-z0-9_-]+)\\.pdf", t, perl = TRUE))[[1]][2]
    list(number = num, code = if (!is.na(code)) tolower(code) else NA_character_)
  }
  pdf <- file.path(up, "download.pdf")
  refused <- 0
  looked <- 0
  for (k in seq_len(nrow(files))) {
    name <- files$stem[k]
    mt <- as.character(files$mtime[k])
    unlink(pdf)
    r <- tryCatch(httr2::request(paste0("https://archive.org/download/aspredicted/", utils::URLencode(files$name[k], reserved = TRUE))) |>
                    httr2::req_user_agent(ua) |> httr2::req_timeout(120) |> httr2::req_error(is_error = \(r) FALSE) |>
                    httr2::req_perform(path = pdf),
                  error = \(e) conditionMessage(e))
    status <- if (is.character(r)) NA_integer_ else httr2::resp_status(r)
    if (is.na(status) || status %in% c(429L, 500L, 502L, 503L, 504L)) {
      # a refusal or no answer: waits that grow; the file is asked again next run
      refused <- refused + 1
      if (refused >= 6) { log_line("the Internet Archive refused or did not answer 6 times in a row: no more downloads in this run"); break }
      log_line(name, "-", if (is.na(status)) substr(r, 1, 80) else status, "- waiting", 2^(refused - 1), "minutes")
      Sys.sleep(60 * 2^(refused - 1))
      next
    }
    refused <- 0
    if (status != 200L) {
      note(name, mt, NA, NA, paste("download:", status))
    } else {
      ids <- read_ids(pdf)
      if (is.na(ids$number) || is.na(ids$code)) {
        note(name, mt, ids$number, ids$code, "number or code not read")
      } else if (in_table(ids$code, ids$number) || ids$number %in% state$ap_number[state$result %in% "new"]) {
        note(name, mt, ids$number, ids$code, "known")
      } else {
        note(name, mt, ids$number, ids$code, "new")
        file.rename(pdf, file.path(up, "pdf", paste0(ids$code, ".pdf")))
      }
    }
    looked <- looked + 1
    if (looked %% 100 == 0) { save_state(); log_line(looked, "of", nrow(files), "PDFs looked at") }
    Sys.sleep(wait)
  }
  unlink(pdf)
  save_state()

  # 3. ResearchBox's API, for each new preregistration once, by its own code
  todo <- state[state$result %in% "new" & !in_table(state$code, state$ap_number), ]
  todo <- todo[!duplicated(todo$ap_number), ]
  log_line(nrow(todo), "preregistrations not in the table")
  stop_file <- file.path(up, "api_stopped.txt")
  api_note <- if (!identical(Sys.getenv("ASPREDICTED_API"), "yes")) "not used (ASPREDICTED_API is not yes)" else
    if (file.exists(stop_file)) paste("stopped:", paste(readLines(stop_file, warn = FALSE), collapse = " "), "(remove update/api_stopped.txt to use it again)") else
    if (!nzchar(Sys.getenv("RESEARCHBOX_API_KEY"))) "no RESEARCHBOX_API_KEY"
  asked <- 0
  api_trouble <- NULL
  for (k in seq_len(nrow(todo))) {
    if (!is.null(api_note)) break
    code <- todo$code[k]
    if (file.exists(file.path(up, "api", paste0(code, ".rds")))) next
    if (asked >= n_api) break
    a <- metacheck:::.aspredicted_info_api(paste0("https://aspredicted.org/", code, ".pdf"))
    asked <- asked + 1
    if (!is.null(a$error) && !is.na(a$error[1])) {
      if (identical(a$error[1], "unfound")) {
        # not found or not public: not asked again, not added
        set_result(code, "api: unfound")
        api_trouble <- paste(code, "(#", todo$ap_number[k], ") not found by ResearchBox")
        unlink(file.path(up, "pdf", paste0(code, ".pdf")))
        log_line(code, "- ResearchBox does not find it; no more requests in this run")
      } else {
        api_note <- a$error[1]
      }
      break
    }
    if (!identical(as.character(a$AP_number), todo$ap_number[k])) {
      set_result(code, paste("api: number", a$AP_number, "for", todo$ap_number[k]))
      api_trouble <- paste(code, "gave number", a$AP_number, "for", todo$ap_number[k])
      log_line(code, "- the API gave number", a$AP_number, "for", todo$ap_number[k], "; no more requests in this run")
      break
    }
    saveRDS(a, file.path(up, "api", paste0(code, ".rds")))
    Sys.sleep(10)
  }
  # any problem with the API stops its use until a person removes the file
  api_problem <- api_note %||% api_trouble
  if (asked > 0 && !is.null(api_problem) && !file.exists(stop_file))
    writeLines(paste(format(Sys.time(), "%Y-%m-%d %H:%M"), api_problem), stop_file)
  if (!is.null(api_note)) {
    writeLines(api_note, file.path(up, "api_note.txt"))
    log_line("ResearchBox's API not used:", api_note)
  }
  save_state()

  # 4. without the API, the preregistrations left from their PDF
  read_from_pdf <- 0
  left_out <- 0
  pdf_rows <- list()
  if (!is.null(api_note)) {
    todo <- state[state$result %in% "new" & !in_table(state$code, state$ap_number), ]
    todo <- todo[!duplicated(todo$ap_number) & !file.exists(file.path(up, "api", paste0(todo$code, ".rds"))), ]
    pdfs <- file.path(up, "pdf", paste0(todo$code, ".pdf"))
    pdfs <- pdfs[file.exists(pdfs)]
    if (length(pdfs)) {
      xb <- lapply(pdfs, read_pdf)
      names(xb) <- vapply(xb, \(r) r$code, "")
      lay <- tryCatch(measure_layout(xb), error = \(e) list())
      res <- lapply(xb, parse_any, lay = lay)
      for (code in names(res)) {
        mistakes <- check_record(res[[code]], xb[[code]])
        rec <- res[[code]]$record
        if (nzchar(mistakes) || !identical(as.character(rec$AP_number), todo$ap_number[match(code, todo$code)])) {
          if (!nzchar(mistakes)) mistakes <- paste("number", rec$AP_number %||% NA, "read, not", todo$ap_number[match(code, todo$code)])
          set_result(code, paste("pdf:", mistakes))
          file.rename(file.path(up, "pdf", paste0(code, ".pdf")), file.path(up, "review", paste0(code, ".pdf")))
          cat(code, "\t", mistakes, "\n", sep = "", file = file.path(up, "review", "review.tsv"), append = TRUE)
          left_out <- left_out + 1
          next
        }
        rec$source <- "backup"
        # the name of its file in the backup (a share code, "blind.php_...")
        rec$backup_name <- state$name[state$code %in% code & state$result %in% "new"][1]
        rec$snapshot_date <- substr(xb[[code]]$file_mtime, 1, 10)
        pdf_rows[[code]] <- rec
        read_from_pdf <- read_from_pdf + 1
      }
    }
    log_line(read_from_pdf, "read from their PDF,", left_out, "left out for clear mistakes (update/review/)")
  }

  # 5. the answers and the records not in the table yet, as rows of both tables
  kept <- list.files(file.path(up, "api"), "\\.rds$", full.names = TRUE)
  api <- dplyr::bind_rows(lapply(kept, readRDS))
  if (nrow(api)) {
    api$id <- sub("\\.pdf$", "", basename(api$ap_url))
    api$created_raw <- api$AP_created
    api$source <- "api"
    api$snapshot_date <- format(as.Date(file.mtime(file.path(up, "api", paste0(api$id, ".rds")))))
  }
  new <- dplyr::bind_rows(api, dplyr::bind_rows(pdf_rows))
  added <- 0
  if (nrow(new)) new <- new[!in_table(new$id, new$AP_number) & !duplicated(new$AP_number), , drop = FALSE]
  if (nrow(new)) {
    rec <- data.frame(id = new$id, url = paste0("https://aspredicted.org/", new$id, ".pdf"))
    for (cc in setdiff(names(public), names(rec))) rec[[cc]] <- if (cc %in% names(new)) new[[cc]] else NA
    priv <- data.frame(id = new$id, AP_authors = new$AP_authors)
    # e-mail addresses in public text are replaced; the text as it was goes to
    # the private table, as in the build step
    for (col in setdiff(names(rec)[vapply(rec, is.character, TRUE)], c("id", "url"))) {
      i <- which(grepl(email_pattern, rec[[col]], perl = TRUE))
      if (!length(i)) next
      orig <- rep(NA_character_, nrow(rec))
      orig[i] <- rec[[col]][i]
      priv[[col]] <- orig
      rec[[col]][i] <- gsub(email_pattern, email_mask, rec[[col]][i], perl = TRUE)
    }
    left <- names(rec)[vapply(rec, \(v) is.character(v) && any(grepl(email_pattern, v, perl = TRUE)), TRUE)]
    if (length(left)) stop("e-mail addresses left in public columns: ", paste(left, collapse = ", "))
    # each column of the type the table has
    for (cc in names(public)) {
      if (!identical(class(rec[[cc]]), class(public[[cc]]))) rec[[cc]] <- methods::as(rec[[cc]], class(public[[cc]])[1])
    }
    public <- rbind(public, rec[, names(public)])
    public <- public[order(public$id, method = "radix"), ]
    private <- dplyr::bind_rows(private, priv)
    for (f in c(pub_path, priv_path)) file.copy(f, paste0(f, ".before_update"), overwrite = TRUE)
    arrow::write_parquet(public, paste0(pub_path, ".tmp"), compression = "zstd")
    arrow::write_parquet(private, paste0(priv_path, ".tmp"), compression = "zstd")
    file.rename(paste0(priv_path, ".tmp"), priv_path)
    file.rename(paste0(pub_path, ".tmp"), pub_path)
    set_result(new$id, "added")
    unlink(file.path(up, "pdf", paste0(new$id, ".pdf")))
    added <- nrow(new)
  }
  # a second name of what was just added is known now
  state$result[state$result %in% "new" & in_table(state$code, state$ap_number)] <- "known"
  save_state()
  waiting <- sum(state$result %in% "new")
  summary <- sprintf("%s: %d PDFs looked at, %d asked of the API, %d read from their PDF (%d left out), %d preregistrations added (%d in the table), %d waiting",
                     format(Sys.time(), "%Y-%m-%d %H:%M"), looked, asked, read_from_pdf, left_out, added, nrow(public), waiting)
  writeLines(summary, file.path(up, "last.txt"))
  log_line(summary)
}
