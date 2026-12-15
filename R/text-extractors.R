#' Extract URLs
#'
#' Get a table of URLs from a paper or paperlist. Matches urls that start with http or doi:
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table
#' @export
#'
#' @examples
#' paper <- demopaper()
#' urls <- extract_urls(paper)
extract_urls <- function(paper) {
  pattern <- "\\b((?:doi:)?(?:https?://)?(?:(?:www\\.)?(?:[\\da-z\\.-]+)\\.(?:[a-z]{2,6})|(?:(?:25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)\\.){3}(?:25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)|(?:(?:[0-9a-fA-F]{1,4}:){7,7}[0-9a-fA-F]{1,4}|(?:[0-9a-fA-F]{1,4}:){1,7}:|(?:[0-9a-fA-F]{1,4}:){1,6}:[0-9a-fA-F]{1,4}|(?:[0-9a-fA-F]{1,4}:){1,5}(?::[0-9a-fA-F]{1,4}){1,2}|(?:[0-9a-fA-F]{1,4}:){1,4}(?::[0-9a-fA-F]{1,4}){1,3}|(?:[0-9a-fA-F]{1,4}:){1,3}(?::[0-9a-fA-F]{1,4}){1,4}|(?:[0-9a-fA-F]{1,4}:){1,2}(?::[0-9a-fA-F]{1,4}){1,5}|[0-9a-fA-F]{1,4}:(?:(?::[0-9a-fA-F]{1,4}){1,6})|:(?:(?::[0-9a-fA-F]{1,4}){1,7}|:)|fe80:(?::[0-9a-fA-F]{0,4}){0,4}%[0-9a-zA-Z]{1,}|::(?:ffff(?::0{1,4}){0,1}:){0,1}(?:(?:25[0-5]|(?:2[0-4]|1{0,1}[0-9]){0,1}[0-9])\\.){3,3}(?:25[0-5]|(?:2[0-4]|1{0,1}[0-9]){0,1}[0-9])|(?:[0-9a-fA-F]{1,4}:){1,4}:(?:(?:25[0-5]|(?:2[0-4]|1{0,1}[0-9]){0,1}[0-9])\\.){3,3}(?:25[0-5]|(?:2[0-4]|1{0,1}[0-9]){0,1}[0-9])))(?::[0-9]{1,4}|[1-5][0-9]{4}|6[0-4][0-9]{3}|65[0-4][0-9]{2}|655[0-2][0-9]|6553[0-5])?(?:/[\\w\\.-]*)*/?)\\b"
  # simplified version without strict IPv4 validation or IPv6 support
  # these are very unlikely to be in papers
  pattern <- "\\b((doi:)?(https?://)?(([\\w.-]+\\.[a-z]{2,})|(\\d{1,3}(\\.\\d{1,3}){3}))(:\\d+)?(/[^\\s]*)?)\\b"
  # An e-mail address is matched whole and skipped, so neither its local
  # part nor its domain is listed as a URL (U206); a host name right after
  # "et " is "et al." glued to the next word ("et al.Inhibitory"; U158).
  pattern <- paste0("[\\w.+-]+@[\\w-]+(?:\\.[\\w-]+)+(*SKIP)(*FAIL)|(?<!\\bet\\s)",
                    pattern)
  table <- text_search(paper, pattern, return = "match", "perl" = TRUE)

  return(table)
}


# Eta, or a Latin letter that looks like it (U+019E, U+0220, U+0273; #748),
# with an optional squared sign: before a p, it is partial eta squared
# written with its subscript after it ("eta-squared p = .06"), which
# extract_p_values() and extract_eq() do not read as a p-value (#336)
.eta_p_prefix <- "[\u03b7\u019e\u0220\u0273]\\s*[\u00b22\u2082]?\\s*"

# Names written after p, glued or after a space, hyphen or underscore, that
# make it a corrected or otherwise named p-value ("pFWE = .006", "p adj =
# .034", "P MCMC = 0.27", "p interaction = 0.003", "pMantel < .01"):
# correction methods, names of p-values and names of tests. A fixed list,
# so that "PSA (ng/ml) = 0.5" or "SD = 0" are not read as p-values (#21,
# #642). Not GLM: "p GLM < 7.1" lost its exponent.
.p_subscripts <- paste0(
  "(?i:adj(?:usted)?|corr(?:ected)?|uncorr(?:ected)?|unc|fwer?|fdr|",
  "bonf(?:erroni)?|holm|tukey|perm(?:uted|utation)?|boot|mcmc|",
  "int(?:eraction)?|trend|het(?:erogeneity)?|cluster|svc|",
  # tests
  "anova|mantel|wilcox(?:on)?|mann.?whitney|mwu?|kruskal(?:.?wallis)?|kw|",
  "kolmogorov(?:.?smirnov)?|ks|fisher|binom(?:ial)?|chi.?(?:2|sq(?:uared?)?)|",
  "\u03c7\u00b2?2?|lrt|wald|log.?rank|t.?test|welch|dunn|games.?howell|",
  "spearman|pearson)(?![\\w])")

# The sides of a test, written after the p, in brackets or not: "p one-sided
# = .014", "p (two-tailed) = .048" (#695). extract_p_values() gave no row for
# them, and the statistics reader took "one-sided = .014" for a statistic.
.p_sides <- "(?:\\(?\\s*(?i:one|two|1|2)[\\s-]?(?i:sided|tailed)\\s*\\)?\\s*)"

# The correction or test name after the p of each p-value, as
# extract_p_values() matched it ("FWE" in "pFWE < .05", "adj" in "p adj =
# .03"); NA for a plain p (#642)
.p_name <- function(text) {
  re <- paste0("^[pP](?:-?values?|s|['\u2019]s)?[\\s_-]?(", .p_subscripts, ").*$")
  text <- trimws(text)
  out <- rep(NA_character_, length(text))
  named <- grepl(re, text, perl = TRUE)
  out[named] <- sub(re, "\\1", text[named], perl = TRUE)
  out
}

#' Extract P-Values
#'
#' List all p-values in the text, returning the matched text (e.g., 'p = 0.04') and document location in a table.
#'
#' @details
#' Note that this will not catch p-values reported like "the p-value is 0.03" because that results in a ton of false positives when papers discuss p-value thresholds. If you need to detect text like that, use the `text_search()` function and a custom pattern.
#'
#' This will catch most comparators like =<>~ and most versions of scientific notation like 5.0 x 10^-2, 5.0e-2, 5E-2, 1e-10 and 10^-15 written as "10 -15". If you find any formats that are not correctly handled by this function, please contact the author.
#'
#' A p may carry the name of a correction, of the kind of p-value or of a test, glued to it or after a space ("pFWE = .006", "p adj = .034", "p Bonferroni < .05", "P MCMC = 0.27", "p interaction = .003", "pMantel < .01", "p Wilcoxon = .021"). The column `p_name` holds that name as written ("FWE", "adj"), and is NA for a plain p, so that a raw and a corrected p-value of the same test can be told apart.
#'
#' A p-value written as a whole 0 or 1 ("p = 1", "p = 0") is found only after "=", "~" or the approximately-equal sign, when a bracket, a semicolon or a comma follows it (after 1 also a full stop), and when its sentence reports a test: a test statistic ("t(20) = 0.3"), another p-value with a decimal point or an exponent, or a word that names a test or its outcome ("Fisher's exact test", "not significant", "did not differ"). Otherwise "p = 1" is often a probability or a model parameter, and "p < 0." is a p-value whose digits were lost when the PDF was read.
#'
#' A "p" that is the subscript of another symbol is not a p-value: after a standing r or R, or a Greek letter, with "=" ("r p = .64" for a correlation, "R p = 3.83%", "alpha p = .95"), and written against a superscript 2 or a Delta with any comparison ("2p = .02" for partial eta squared whose eta was lost, "Delta p = .33" for a contingency). With "<" or ">" such a letter marks a significance level in a note ("a p < 0.05", "alpha p < 0.05"), and the p-value is kept. A value below 0 or above 1 is not a p-value when a unit follows it ("P = 2.9 um", "P = 6.02 MPa"), a logarithm comes before it ("-log10 P = 7.5") or the p is part of a ratio or a formula ("Ca/P = 1.67", "1-p").
#'
#' A p-value written with a minus ("p = -.22") is not returned: no p-value is negative. `stat_p_exact` lists those as impossible.
#'
#' @param paper a paper object or paperlist object
#'
#' A p-value in a figure caption, a table caption or a table note is read like one in the body; the column `place` says where each stands ("body", "figure_caption", "table_note", "table_cell"), so a check can treat them apart. The cells of a table are read too: a p-value written out in a cell, and the value in a column whose header names a p-value ("p", "p value"), written as "p = .03" or "p < .001" with the cell's own comparison. A cell's row stands at its table's line in the text (its caption).
#'
#' @returns a table with one row per p-value: the matched text (`text`), its location, where it stands (`place`), the comparison (`p_comp`), the value (`p_value`) and the name after the p (`p_name`, NA for a plain p)
#' @export
#'
#' @examples
#' paper <- demopaper()
#' p_values <- extract_p_values(paper)
extract_p_values <- function(paper) {
  .p_extract(paper)
}

# A symbol standing right before a p (#351): a standing r or R, a Greek
# letter, a superscript 2, or a Delta. With "=" the p is that symbol's
# subscript, not a p-value: a correlation ("r p = .64"), a reliability factor
# ("R p = 3.83%"), Cronbach's alpha or a model parameter ("\u03B1 p = .95"). With
# "<" or ">" the symbol marks a significance level in a note ("a p < 0.05",
# "\u03B1 p < 0.05", "\u0394\u0394 p < 0.01"), and the p is a p-value. Written
# against the p, a superscript 2 is partial eta squared whose eta was lost
# ("\u00B2p = 0.02"), and a Delta a change in p or a contingency ("\u0394p = .33"),
# whatever the comparison. In 18 corpora (16,847 papers), r and R gave 53 of
# 55 subscripts, a Greek letter with "=" 10 of 10 and with "<" none of 4, the
# superscript 2 16 of 16, and the Delta written against the p 11 of 13.
.p_symbol_prefix <- paste0(
  "(?<![\\w.'\u2019-])[rR\u0391-\u03A9\u03B1-\u03C9]\\s+",  # a standing letter
  "|\u00B2\\s*|[\u0394\u2206]")                               # against the p

# Where each p-value stands (#736): "body", "figure_caption", "table_note"
# (a table's caption and notes, one line of the text) or "table_cell". A
# figure's or table's line is its `text_id`; a paper read before 12.x (an
# older bibr file) has only its `section_id`. A text table or a character
# vector has no figures or tables: every p-value is in the body.
.p_place <- function(p, paper) {
  place <- rep("body", nrow(p))
  if (!nrow(p) || !(.is_paper(paper) || .is_paper_list(paper))) return(place)
  col <- function(rows, name) if (name %in% names(rows)) rows[[name]] else rep(NA_integer_, nrow(rows))
  # In bibr 12+/13+ exports, a captionless table/figure (text_id = NA) carries the
  # enclosing prose section's section_id (e.g. "results"); never let the pre-12.x
  # section_id fallback relabel body prose sections as table_note / figure_caption.
  secs <- paper_table(paper, "section")
  non_float_sec <- character(0)
  if (nrow(secs) && all(c("paper_id", "section_id", "section_type") %in% names(secs))) {
    st <- tolower(trimws(as.character(secs$section_type)))
    is_prose <- !is.na(secs$section_id) & !is.na(secs$section_type) &
      !(st %in% c("table", "figure", "foot", "footnote"))
    if (any(is_prose)) {
      non_float_sec <- paste(secs$paper_id[is_prose], secs$section_id[is_prose])
    }
  }
  mark <- function(rows, label) {
    if (!nrow(rows)) return()
    tid <- col(rows, "text_id")
    sid <- col(rows, "section_id")
    by_text <- !is.na(tid)
    at <- paste(p$paper_id, p$text_id) %in% paste(rows$paper_id[by_text], tid[by_text])
    if (any(!by_text & !is.na(sid)) && "section_id" %in% names(p)) {
      sec_keys <- paste(rows$paper_id[!by_text], sid[!by_text])
      if (length(non_float_sec)) {
        sec_keys <- setdiff(sec_keys, non_float_sec)
      }
      if (length(sec_keys)) {
        at <- at | paste(p$paper_id, p$section_id) %in% sec_keys
      }
    }
    place[at & place == "body"] <<- label
  }
  mark(paper_table(paper, "table"), "table_note")
  mark(paper_table(paper, "figure"), "figure_caption")
  place
}

.schema_ge_126 <- function(p) {
  sv <- p$info$schema_version[1L]
  if (is.null(sv) || length(sv) == 0L || is.na(sv)) return(FALSE)
  s <- trimws(as.character(sv))
  m <- regexec("^([0-9]+)(?:\\.([0-9]+))?", s, perl = TRUE)
  parts <- regmatches(s, m)[[1L]]
  if (length(parts) < 2L) return(FALSE)
  major <- suppressWarnings(as.integer(parts[[2L]]))
  minor <- if (length(parts) >= 3L && nzchar(parts[[3L]])) {
    suppressWarnings(as.integer(parts[[3L]]))
  } else {
    0L
  }
  if (is.na(major) || is.na(minor)) return(FALSE)
  major > 12L || (major == 12L && minor >= 6L)
}

.row_effective_header_depth <- function(content, depth, html, schema_flattened) {
  n_rows <- if (is.list(content)) length(content) else 0L
  raw_h <- suppressWarnings(as.integer(depth[[1L]]))
  if (length(raw_h) == 0L || is.na(raw_h) || raw_h < 1L) raw_h <- NA_integer_

  html_thead_h <- NA_integer_
  n_tr <- 0L
  if (is.character(html) && length(html) == 1L && !is.na(html) &&
      grepl("<tr\\b", html, ignore.case = TRUE, perl = TRUE)) {
    tr_m <- gregexpr("<tr\\b", html, ignore.case = TRUE, perl = TRUE)[[1L]]
    if (length(tr_m) && tr_m[[1L]] > 0L) n_tr <- length(tr_m)
    th_m <- regexec("<thead\\b[^>]*>([\\s\\S]*?)</thead>", html, ignore.case = TRUE, perl = TRUE)
    th_parts <- regmatches(html, th_m)[[1L]]
    if (length(th_parts) >= 2L) {
      th_tr <- gregexpr("<tr\\b", th_parts[[2L]], ignore.case = TRUE, perl = TRUE)[[1L]]
      if (length(th_tr) && th_tr[[1L]] > 0L) html_thead_h <- length(th_tr)
    }
  }

  effective_raw <- if (!is.na(raw_h)) raw_h else if (!is.na(html_thead_h)) html_thead_h else 1L
  if (effective_raw <= 1L) return(if (!is.na(raw_h) && raw_h == 1L) 1L else depth)

  if (n_tr > 0L && n_rows > 0L) {
    if (n_rows == n_tr) return(effective_raw)
    if (n_rows <= n_tr - effective_raw + 1L) return(1L)
  }

  if (isTRUE(schema_flattened)) 1L else effective_raw
}

# Effective header depth per row of `tables`, aligned by position.
# Uses HTML <tr> counts to detect flattened contents directly (covering
# bibr 12.0+ and protecting JATS-extras unflattened fallbacks) and falls
# back to numeric schema_version >= 12.6 when HTML is absent.
.contents_header_rows <- function(paper, tables) {
  n <- nrow(tables)
  if (!n) return(integer(0))
  depths <- if ("header_rows" %in% names(tables)) tables$header_rows else rep(NA_integer_, n)
  contents <- if ("contents" %in% names(tables)) tables$contents else rep(list(NULL), n)
  htmls <- if ("html" %in% names(tables)) tables$html else rep(NA_character_, n)

  if (.is_paper(paper)) {
    schema_flags <- rep(.schema_ge_126(paper), n)
  } else {
    pos_flags <- logical(0)
    for (p in paper) {
      pt <- p$table
      cnt <- if (is.data.frame(pt)) nrow(pt) else 0L
      if (cnt > 0L) pos_flags <- c(pos_flags, rep(.schema_ge_126(p), cnt))
    }
    if (length(pos_flags) == n) {
      schema_flags <- pos_flags
    } else {
      ids <- vapply(paper, function(p) as.character(p$paper_id), character(1))
      fl <- vapply(paper, .schema_ge_126, logical(1))
      idx <- match(as.character(tables$paper_id), ids)
      schema_flags <- ifelse(is.na(idx), FALSE, fl[idx])
    }
  }

  vapply(seq_len(n), function(i) {
    as.integer(.row_effective_header_depth(contents[[i]], depths[[i]], htmls[[i]], schema_flags[[i]]))
  }, integer(1))
}

# Split a grid using its effective header depth.
.table_split_header <- function(content, header_rows = NA_integer_) {
  if (!is.list(content) || length(content) < 2L) return(NULL)
  h <- suppressWarnings(as.integer(header_rows[[1L]]))
  if (is.na(h) || h < 1L) h <- 1L
  if (h >= length(content)) h <- 1L
  if (h == 1L) {
    return(list(header = as.character(content[[1L]]), data = content[-1L]))
  }
  hdr_rows <- content[seq_len(h)]
  ncols <- max(lengths(hdr_rows))
  header <- vapply(seq_len(ncols), function(k) {
    parts <- vapply(hdr_rows, function(r) {
      if (k <= length(r) && !is.na(r[[k]])) trimws(as.character(r[[k]])) else ""
    }, character(1))
    parts <- parts[nzchar(parts)]
    # drop consecutive duplicate spanned super-headers
    if (length(parts) > 1L) {
      parts <- parts[c(TRUE, parts[-1L] != parts[-length(parts)])]
    }
    paste(parts, collapse = " / ")
  }, character(1))
  list(header = header, data = content[seq.int(h + 1L, length(content))])
}

# The p-values in the cells of a paper's tables (#736): a p-value written
# out ("p = .03"), found with `pattern`, and the value in a column whose
# header names a p-value (typed "p" by .stat_family(), as the table reader of
# reproducibility_check types it), written as "p = .03" or "p < .001" with
# the cell's own comparison. A bare 0 or 1 is left out: in a p column it is
# as often a count. Each row stands at its table's line in the text
# (`text_id`, the caption) with place "table_cell".
.p_table_cells <- function(paper, pattern) {
  if (!(.is_paper(paper) || .is_paper_list(paper))) return(NULL)
  tb <- paper_table(paper, "table")
  # (a paper read before 12.x has no contents or no line for its tables)
  if (!nrow(tb) || !all(c("contents", "text_id") %in% names(tb))) return(NULL)
  comp <- "[<>=~\u2248\u2264\u2265]{1,2}"
  number <- paste0("(?:0?\\.\\d+|1\\.0+|\\d\\.?\\d*\\s*(?:[eE]\\s*-\\s*\\d+|[x\u00d7]\\s*10\\s*\\^?\\s*-\\s*\\d+)|",
                   "(?i:n\\.?s\\.?))")
  cell_value <- paste0("^\\s*(", comp, ")?\\s*(", number, ")\\s*[*\u2217\u2020\u2021\u00a7a-z]*\\s*$")
  depths <- .contents_header_rows(paper, tb)
  out <- list()
  for (i in seq_len(nrow(tb))) {
    ct <- tb$contents[[i]]
    if (!is.list(ct) || length(ct) < 2 || is.na(tb$text_id[[i]])) next
    split_tbl <- .table_split_header(ct, depths[[i]])
    if (is.null(split_tbl)) next
    header <- sub("^.* / ", "", split_tbl$header)
    p_col <- which(.stat_family(header) %in% "p")
    found <- character(0)
    for (row in split_tbl$data) {
      for (k in seq_along(row)) {
        cell <- trimws(row[[k]] %NA% "")
        if (!nzchar(cell)) next
        if (k %in% p_col && grepl(cell_value, cell, perl = TRUE)) {
          m <- regmatches(cell, regexec(cell_value, cell, perl = TRUE))[[1]]
          found <- c(found, paste0("p ", if (nzchar(m[[2]])) m[[2]] else "=", " ", m[[3]]))
        } else {
          hit <- regmatches(cell, gregexpr(pattern, cell, perl = TRUE))[[1]]
          found <- c(found, hit)
        }
      }
    }
    if (!length(found)) next
    out[[length(out) + 1L]] <- data.frame(
      paper_id = tb$paper_id[[i]], section_id = tb$section_id[[i]], text_id = tb$text_id[[i]],
      text = found, place = "table_cell")
  }
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}

# The p-values of a paper, as extract_p_values() returns them; with
# `negative` TRUE, only the p-values written with a minus ("p = -.22"), which
# no p-value can be: the minus of a statistic copied into it, or a typing
# error (#351). These have the value of the number with its minus, and only
# those from -1 to 0 are kept, the numbers that are a p-value without it.
.p_extract <- function(paper, negative = FALSE) {
  # a character vector is searched as a text table, one row per string:
  # text_search() returns plain matches for one, and p$text stopped with "$
  # operator is invalid for atomic vectors" (U150)
  if (is.character(paper))
    paper <- data.frame(text = paper, text_id = seq_along(paper))
  # repair statistical superscripts/subscripts from bibr's text$formatted when present
  paper <- .stat_formatted_text(paper)
  # "p = 0\u00B70079" in the style of The Lancet (#648)
  paper <- .stat_decimal_point(paper)

  # set up pattern
  operators <- c(
    "=", "<", ">", "~",
    "\u2248", # ~~
    "\u2260", # !=
    "\u2264", # <=
    "\u2265", # >=
    "\u226A", # <<
    "\u226B" # >>
  ) |> paste(collapse = "")

  # p may be written "ps", "p's" or "p-values", and scientific notation may
  # use the multiplication sign, leave out "^" and use the Unicode minus:
  # "ps < .05" gave no row, and "p = 1.8 \u00d7 10 -6" was read as 1.8
  # (U204, U205)
  # A p right after eta (or the Latin letter that looks like it), with or
  # without a squared sign, is partial eta squared written with its subscript
  # after it ("\u03b7\u00b2 p = .06", "\u019e\u00b2p = .95"), not a p-value: the
  # pattern takes the eta into the match, and those matches are left out
  # (#336; 2,026 sentences in 240 of 13,706 papers)
  #
  # Numbers without a decimal point (#642): a whole first number before
  # scientific notation ("p < 1e-10", "p = 5 x 10 -8"), a capital E
  # ("p = 2.4E-08" was read as 2.4), 10 to a power with nothing before it
  # ("p < 10 -15"), and a whole 0 or 1 ("p = 1"). GROBID reads the minus
  # sign as A with a grave accent and the multiplication sign as A with a
  # circumflex or a tilde in some PDFs ("p<2.2\u00c210 \u00c016" was read as 2.2).
  # The minus of the exponent may also be an en or em dash (SAGE's XML writes
  # "p = 1.5e\u20135", "p < 10\u20134": 28 p-values in 9 Psychological Science
  # papers were read above 1 or not at all) or the superscript minus, and the
  # digits of the power may be superscript digits ("10\u207b\u00b9\u2075\u00b9") (#647)
  minus <- "[-\u2212\u2013\u2014\u00c0\u207b]"
  digits <- "[\\d\u2070\u00b9\u00b2\u00b3\u2074-\u2079]+"
  sci_e <- paste0("[eE]\\s*", minus, digits)
  sci_x <- paste0("[x\\*\u00d7\u00c2\u00c3]\\s*10\\s*\\^?\\s*", minus, "\\s*", digits)
  # what may follow a whole 0 or 1: a bracket, a semicolon, or a comma with
  # no digit after it, unless the digits are a percentage ("p = 1, 95% CI";
  # #647); after 1 also a full stop or the end of the text. Not "p < 0." (the
  # digits of "p < 0.05" were lost), "p = 1/6" or "P = 1 bar".
  # "p = 0\u00b705", in the style of The Lancet, is read as 0.05: the text is
  # changed first (.stat_decimal_point(); #648)
  end01 <- "\\s*(?:[)\\];]|,(?!\\s*\\d(?!\\d*\\s*%)))"
  number <- paste0(
    "n\\.?s\\.?",                                   # ns
    "|\\d?\\.\\d+",                                 # a number with a decimal point
    "|[1-9](?=\\s*(?:", sci_e, "|", sci_x, "))",    # 1e-10, 5 x 10^-8
    "|10\\s*\\^?\\s*", minus, "\\s*", digits,      # 10^-15, written "10 -15"
    # a decimal comma, only after a 0 and with no second comma glued to the
    # digits: "p = 0,037", not "p = 1,000 permutations" or "p = 0,1,2" (#647)
    "|0,\\d+(?!\\d*,\\d)",
    "|0(?=", end01, ")",                            # p = 0
    "|1(?=", end01, "|\\s*\\.(?!\\s*\\d)|\\s*$)"    # p = 1
  )
  # a p-value with a minus: the minus (also an en dash, or GROBID's A with a
  # grave accent) and a number with a decimal point (#351)
  sign <- "[-\u2212\u2013\u00c0]"
  if (negative) number <- paste0(sign, "\\s*\\d?\\.\\d+")
  pattern <- paste0(
    "(?:", .eta_p_prefix, "|", .p_symbol_prefix, ")?",
    "\\b[pP](?:-?values?|s|['\u2019]s)?", # ways to write p (or P)
    "(?:[\\s_-]?", .p_subscripts, ")?\\s*", # pFWE, p adj
    .p_sides, "?", # "p one-sided", "p (two-tailed)" (#695)
    "[", operators, "]{1,2}\\s*", # 1-2 operators
    "(", number, ")", # ns or valid numbers
    if (!negative) paste0(
      "\\s*(", sci_e, ")?", # also match scientific notation
      "(\\s*", sci_x, ")?")
  )

  p_pattern <- pattern
  p <- text_search(paper, pattern,
    return = "match",
    perl = TRUE, ignore.case = FALSE
  )
  p <- p[!grepl("^[\u03b7\u019e\u0220\u0273]", p$text), , drop = FALSE]

  # where each p-value stands, and the p-values in the cells of the tables,
  # which are no sentence of the text (#736)
  p$place <- .p_place(p, paper)
  if (!negative) {
    cells <- .p_table_cells(paper, pattern)
    if (!is.null(cells)) p <- dplyr::bind_rows(p, cells)
  }

  # get operator
  op_pattern <- paste0("[", operators, "]{1,2}")
  matches <- gregexpr(op_pattern, p$text, perl = TRUE)
  # vapply: with no match, sapply() gave a list, which a table of p-values
  # could not be joined to (#351)
  p$p_comp <- vapply(regmatches(p$text, matches), `[[`, "", 1)

  # a symbol before the p: its subscript with "=", or a note's marker (see
  # .p_symbol_prefix); a marker leaves the match (#351)
  sym <- regmatches(p$text, regexpr(paste0("^(?:", .p_symbol_prefix, ")"), p$text, perl = TRUE))
  has_sym <- grepl(paste0("^(?:", .p_symbol_prefix, ")"), p$text, perl = TRUE)
  if (any(has_sym)) {
    against <- grepl("^(?:\u00b2|[\u0394\u2206](?!\\s))", p$text[has_sym], perl = TRUE)
    subscript <- against | p$p_comp[has_sym] %in% c("=", "==", "\u2248", "~")
    p$text[has_sym] <- substring(p$text[has_sym], nchar(sym) + 1L)
    drop <- has_sym
    drop[has_sym] <- subscript
    p <- p[!drop, , drop = FALSE]
  }

  # get value
  s <- strsplit(p$text, paste0("\\s*[", operators, "]{1,2}\\s*"))
  pvals <- vapply(s, \(x) x[[2]], "")
  if (negative) {
    p$p_value <- -suppressWarnings(as.numeric(sub(paste0("^", sign, "\\s*"), "", pvals)))
  } else {
    # the one reader of written scientific notation, shared with the matcher's
    # .norm_value() (R/stat_helpers.R) (#642)
    # a decimal comma is a decimal point (#647); trim trailing space first (U268)
    p$p_value <- suppressWarnings(as.numeric(.sci_text(sub("^0,(\\d+)$", "0.\\1", trimws(pvals)), ten_power = TRUE)))
  }
  # the name after the p: a raw and a corrected p-value of one test are two
  # rows, which this tells apart (#642)
  p$p_name <- .p_name(p$text)

  # the sentence of each row in `rows`, from the sentences with a match:
  # text_expand() rebuilt the text table of a whole paper list for a few
  # sentences, and took 13 of 14 seconds for 1,000 papers
  sentence_of <- function(rows) {
    sent <- text_search(paper, p_pattern, return = "sentence",
                        perl = TRUE, ignore.case = FALSE)
    by <- intersect(c("paper_id", "section_id", "paragraph_id", "text_id"),
                    intersect(names(p), names(sent)))
    at <- match(do.call(paste, c(as.list(p[rows, by, drop = FALSE]), sep = "\r")),
                do.call(paste, c(as.list(sent[, by, drop = FALSE]), sep = "\r")))
    sent$text[at]
  }

  # A value below 0 or above 1 is not a p-value when a unit follows it, a
  # logarithm comes before it, or the p is part of a name or a formula
  # ("P = 2.9 \u00b5m", "-log10 P = 7.5", "Ca/P = 1.67"; .p_not_a_value(); #351)
  # (a table cell has no sentence: its value stands as written)
  odd <- !is.na(p$p_value) & (p$p_value < 0 | p$p_value > 1) & p$place != "table_cell"
  if (any(odd)) {
    # every p-value of those sentences, so .p_clause() counts their places
    key <- paste(p$paper_id, p$text_id, sep = "\r")
    in_sent <- key %in% key[odd]
    q <- p[in_sent, , drop = FALSE]
    q$expanded <- sentence_of(which(in_sent))
    cl <- .p_clause(q)
    not_p <- !is.na(.p_not_a_value(cl$before, cl$after)) & odd[in_sent]
    drop <- in_sent
    drop[in_sent] <- not_p
    p <- p[!drop, , drop = FALSE]
  }
  if (negative) {
    p <- p[!is.na(p$p_value) & p$p_value >= -1, , drop = FALSE]
    return(p)
  }

  # A whole 0 or 1 is a p-value only after "=", "\u2248" or "~" ("0 < p < 1"
  # bounds a probability, and "p < 1" says nothing), and only when its
  # sentence reports a test: "p = 1" is otherwise often a probability or a
  # model parameter ("with p = 1", "ARIMA values p = 0"). In 6,280 papers no
  # rule was written from, 26 of 114 were not p-values without that, and 11
  # of 93 with it, which kept 82 of the 88 p-values (#642)
  whole <- grepl(paste0("[", operators, "]\\s*[01]$"), trimws(p$text)) & p$place != "table_cell"
  if (any(whole)) {
    ok <- p$p_comp[whole] %in% c("=", "==", "\u2248", "~")
    sentence <- sentence_of(which(whole))
    ok <- ok & .reports_test(sentence, nonzero = p$p_value[whole] == 0)
    whole[whole] <- !ok
    p <- p[!whole, , drop = FALSE]
  }

  return(p)
}


#' Extract Equations
#'
#' List all equations in the text, returning the matched text (e.g., 't(28) = 2.4', 'p = 0.04') and document location in a table. This is the canonical extractor for reported statistics and effect sizes; modules that need statistics should read from this table rather than re-scanning the text.
#'
#' @details
#' This will catch most comparators like =<>~and most versions of scientific notation like 5.0 x 10^-2 or 5.0e-2. If you find any formats that are not correctly handled by this function, please contact the author.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a data frame with one row per equation and the columns `lhs` (the statistic name, e.g. "t", "F", "p"), `df` (parenthetical degrees of freedom such as "(28)" or "(2, 57)", otherwise NA), `comp` (the comparator, e.g. "="), `rhs` (the reported value as text), `grp_id` (groups equations in the same sentence), `text_id`, and `paper_id`.
#' @export
#'
#' @examples
#' paper <- demopaper()
#' equations <- extract_eq(paper)
extract_eq <- function(paper) {
  paper_id <- text_id <- grp_id <- NULL # CMD-check :(
  # a character vector is searched as a text table, one row per string:
  # text_search() returns plain matches for one, which stopped bind_rows()
  # below (U150)
  if (is.character(paper))
    paper <- data.frame(text = paper, text_id = seq_along(paper))
  # repair statistical superscripts/subscripts from bibr's text$formatted when present
  paper <- .stat_formatted_text(paper)
  # "p = 0\u00B70079" in the style of The Lancet (#648)
  paper <- .stat_decimal_point(paper)
  # "\u03C7 2 (10) = 9.61": the chi joined to its 2 (#351)
  paper <- .stat_chi_join(paper)
  # "\u019ep2 = .03": a letter that looks like eta read as eta (#748)
  paper <- .stat_eta_lookalike(paper)

  # set up pattern
  operators <- c(
    "=", "<", ">", "~",
    "\u2248", # ~~
    "\u2260", # !=
    "\u2264", # <=
    "\u2265", # >=
    "\u226A", # <<
    "\u226B" # >>
  )
  greek <- c(
    beta  = "\u03B2",  # regression coefficient
    eta   = "\u03B7",  # effect size (\u03b7\u00b2)
    alpha = "\u03B1",  # significance level
    delta = "\u03B4",  # small delta
    Delta = "\u0394",  # big delta
    chi   = "\u03C7",  # chi
    mu    = "\u03BC",  # population mean
    sigma = "\u03C3",  # population SD
    rho   = "\u03C1",  # population correlation
    theta = "\u03B8",  # generic parameter
    lambda= "\u03BB",  # rate (e.g., Poisson)
    gamma = "\u03B3",  # shape/scale parameter
    tau   = "\u03C4",  # precision (1/variance)
    pi    = "\u03C0"   # proportion
  )

  op <- operators |> paste(collapse = "")
  gr <- "\u0370-\u03FF" # greek |> paste(collapse = "")
  # A real df-parenthetical is built from digits/commas/periods/whitespace,
  # optionally interleaved with an "N = <number>" / "n = <number>" qualifier
  # (as in "chi2(1, N = 200)") -- in EITHER order relative to the bare
  # digits. What must NEVER appear inside is a DIFFERENT statistic's own
  # name followed by its own operator (e.g. "beta = 0.74" or "t(260) ="),
  # which is what an adjacent, unrelated clause parenthesised alongside this
  # one looks like -- confirmed as a real bug: "significant (beta = 0.74,
  # t(260) = 11.32)" matched the OLD unconstrained "(?:\\([^)]*\\))?" (any
  # text up to the first literal ")", which is t(260)'s own close-paren, not
  # the outer one) as if it were ONE statistic's df, fusing "significant",
  # "beta = 0.74" and "t(260) =" into a single garbled, unrecognisable lhs
  # and losing both real statistics entirely. Scoped narrowly (digits/N=
  # only) so the still-common "chi2(1, N = 200)" shape keeps matching as one
  # fragment exactly as before.
  # One character at a time, not "[0-9,\\.\\s]+" repeated: a part that can
  # repeat inside a repeated group let the engine try every way of dividing a
  # bracket of numbers ("(n = 308, 1,168, 564, 654, 1,492)") and stop at its
  # step limit, which emptied the search of the whole paper list (#645). The
  # same texts match.
  df_inner <- "(?:[0-9,.\\s]|[nN]\\s*=\\s*[0-9]+)*"
  # A bare "g"/"d" immediately followed by one of its own known subscript
  # words ("av", "z", "rm", "s") -- catches a subscript GROBID collapsed to
  # plain space with no "Hedges'"/"Cohen's" prefix word before it (e.g. a
  # table cell or a second mention: "g av = 0.43"). Scoped to exactly these
  # letter+word pairs, not "one extra word after any statistic name", because
  # the latter would also fuse unrelated adjacent words that happen to
  # precede a number ("sample size n = 40" -> "size n", "mean age years = 25"
  # -> "age years" -- confirmed these are what the engine already backtracks
  # to for the bare, unscoped case).
  # \\b: the g or d is a word of its own, else "and z = 3.1" was "d z" (U218)
  bare_subscript <- paste0("\\b[gd]\\s+(?:av|z|rm|s)(?=\\s*[", op, "])")
  # the minus of an exponent and its digits, as .p_extract() reads them (#647)
  eq_minus <- "[-\u2212\u2013\u2014\u00c0\u207b]"
  eq_digits <- "[\\d\u2070\u00b9\u00b2\u00b3\u2074-\u2079]+"
  # partial eta squared with its subscript after it, "eta-squared p = .06",
  # is one statistic, not "p = .06" (#336)
  bare_subscript <- paste0(bare_subscript, "|", .eta_p_prefix, "[pP](?=\\s*[", op, "])")
  # a p with a correction or test name after a space, "p adj = .034", is one
  # statistic: the name was "adj" (#642)
  bare_subscript <- paste0(bare_subscript, "|\\b[pP]s?[\\s_-]", .p_subscripts,
                           "(?=\\s*[", op, "])")
  # and a p with the sides of its test, "p one-sided = .014" (#695)
  bare_subscript <- paste0(bare_subscript, "|\\b[pP]s?\\s*", .p_sides,
                           "(?=[", op, "])")
  pattern <- paste0(
    "(?:(Hedge.{0,3}|Cronbach.{0,2}|Cohen.{0,2}|\\d{1,2}%)\\s+)?", # common prefix
    "(?:", bare_subscript, "|",
    "[", gr, "\u00B2a-zA-Z-_\\.0-9\\{\\}\\^\\\\]+", # statistic name
    # one extra short all-letter word, catching a subscript GROBID collapsed
    # to plain space ("Hedges' g av" -> "g" + "av"), ONLY when the Hedges'/
    # Cohen's prefix above actually matched -- otherwise "beta = 0.74, t(260)"
    # style adjacent clauses would start swallowing the next word as if it
    # were part of this statistic's own name (see the df_inner note above for
    # the matching concern with parenthetical df).
    "(?(1)(?:\\s+[a-zA-Z]{1,3}(?=\\s*[", op, "]))?)",
    ")",
    "\\s*", # statistic name
    "(?:\\(", df_inner, "\\))?\\s*", # optional df-shaped parentheses
    "[", op , "]{1,3}\\s*", # 1-3 operators
    # valid numbers or anything in [] or NS; a number may have the Unicode
    # minus, a leading one with a space after it ("r = \u2212 0.12"): those
    # statistics were lost (U205)
    "((?:\u2212\\s?)?[0-9\\.,+\u2212-]*[0-9]|\\[[^\\]]+\\]|n\\.?\\s*s\\.?)",
    # 10 to a power with nothing before it, "p < 10 -15", was "10": kept
    # below only for a p-value, as elsewhere "10 -15" can be a range (#642)
    "((?<=(?<![\\d.])10)\\s*\\^?\\s*", eq_minus, "\\s*", eq_digits, ")?",
    # also match scientific notation, with GROBID's A-accent readings of
    # the minus and multiplication signs ("2.2\u00c210 \u00c016"; #642), an en
    # or em dash or the superscript minus, and superscript digits (#647)
    "\\s*(e\\s*", eq_minus, eq_digits, ")?",
    "(\\s*[x\\*\u00d7\u00c2\u00c3]\\s*10\\s*\\^?\\s*", eq_minus, "\\s*", eq_digits, ")?"
  )

  eq <- paper |>
    text_search(paste0("[", op, "]")) |>
    text_search(pattern,
                return = "match",
                perl = TRUE,
                ignore.case = TRUE)

  if (nrow(eq) == 0) {
    return(data.frame(
      text_id = integer(0),
      grp_id = integer(0),
      lhs = character(0),
      df = character(0),
      comp = character(0),
      rhs = character(0),
      paper_id = character(0)
    ))
  }

  # get df
  pattern <- "(?:\\([^)]*\\))"
  matches <- gregexpr(pattern, eq$text, perl = TRUE)
  df <- regmatches(eq$text, matches)
  eq$df <- NA_character_
  for (i in seq_along(df)) {
    if (length(df[[i]]) > 0) {
      eq$df[[i]] <- df[[i]][[1]]
      eq$text[[i]] <- eq$text[[i]] |>
        sub(df[[i]][[1]], "", x = _, fixed = TRUE) |>
        gsub("\\s+", " ", x = _)
    }
  }

  # get operator
  pattern <- paste0("[", op, "]{1,2}")
  matches <- gregexpr(pattern, eq$text, perl = TRUE)
  eq$comp <- regmatches(eq$text, matches) |> sapply(`[[`, 1)

  # get lhs & rhs
  s <- strsplit(eq$text, paste0("\\s*[", op, "]{1,2}\\s*"))
  eq$lhs <- sapply(s, \(x) x[[1]]) |> trimws()

  # the Unicode minus as "-" ("\u2212 0.12" gives "-0.12"; U205)
  eq$rhs <- sapply(s, \(x) x[[2]]) |> trimws() |>
    gsub("\u2212\\s?", "-", x = _)
  # "10 -15" is 10 to a power only for a p-value; for another statistic the
  # value stays "10", as before (#642)
  is_p <- grepl(paste0("^[pP](?:s|-?values?|['\u2019]s)?(?:[\\s_-]?", .p_subscripts, ")?$"),
                eq$lhs, perl = TRUE)
  eq$rhs[!is_p] <- sub(paste0("^10(?=\\s|\\^|[\u2212\u2013\u2014\u00c0\u207b])\\s*\\^?\\s*", eq_minus, "\\s*", eq_digits, "$"), "10",
                       eq$rhs[!is_p], perl = TRUE)
  #   gsub("\\s", "", x = _) |>
  #   gsub("[x*]10\\^", "e", x = _)
  # eq$rhs <- suppressWarnings(as.numeric(rhs))

  # set group equal to sentence for now
  # identical(), not != / ==: a text table without a paper_id (or text_id)
  # has NA there, and NA != NA stopped with "missing value where TRUE/FALSE
  # needed" (U150)
  # Each sentence numbered within its own paper, in text order: counted in
  # search order, the count restarted whenever the search moved to another
  # paper, so sentences of a paper in a list shared grp_ids (U10)
  pkey <- paste(eq$paper_id)
  eq$grp_id <- NA_real_
  for (k in unique(pkey)) {
    r <- which(pkey == k)
    tid <- eq$text_id[r]
    eq$grp_id[r] <- match(tid, unique(tid[order(tid)]))
  }

  cols <- c("text_id", "grp_id", "lhs", "df", "comp", "rhs", "paper_id")
  numeric_lhs <- grepl("^[0-9]$", eq$lhs)

  eq <- eq[!numeric_lhs, cols] |>
    dplyr::arrange(paper_id, text_id, grp_id)

  return(eq)
}
