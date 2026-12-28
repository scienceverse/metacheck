#' Extract URLs
#'
#' Get a table of URLs from a paper or paperlist. Matches text that has the form of a web address, with or without http ("osf.io/48ncu"), so other names with a dot, such as "data.csv", are matched too. A DOI is also matched without "https://doi.org/" ("doi:10.5281/zenodo.123"), but not the paper's own. The reference list is not searched.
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
  # A bracket in the path belongs to the address only as a pair, which may hold
  # another ("wiki/Bias_(statistics)", not "(https://osf.io/48ncu)"). Some publishers
  # print a hyphen in a host name as U+2010 or U+2011. A DOI also counts
  # without "https://doi.org/" ("DOI: 10.5281/zenodo.123"), but not one that a
  # space cuts before the number of its record ("10.5061/dryad. 7r7812c").
  path <- "/(?:[^\\s()]|\\((?:[^\\s()]|\\([^\\s()]*\\))*\\))*"
  cut <- "(?:m9(?:\\.figshare)?|zenodo|dryad|osf(?:\\.io)?|dvn|pangaea|kaggle)[^\\w\\s]*(?:\\s|$)"
  pattern <- paste0(
    "\\b((doi:)?(https?://)?(([\\w.\u2010\u2011-]+\\.[a-z]{2,})|(\\d{1,3}(\\.\\d{1,3}){3}))(:\\d+)?(", path, ")?",
    "|(?<![\\w/.])(doi:)?10\\.\\d{4,9}(?!/", cut, ")", path, ")(?:\\b|(?<=\\)))")
  # An e-mail address is matched whole and skipped, so neither its local
  # part nor its domain is listed as a URL (U206); a host name right after
  # "et " is "et al." glued to the next word ("et al.Inhibitory"; U158).
  # (looked for from its first letter only: without that, 100,000 letters
  # without a space take 10 seconds)
  pattern <- paste0("(?<![\\w.+-])[\\w.+-]+@[\\w-]+(?:\\.[\\w-]+)+(*SKIP)(*FAIL)|(?<!\\bet\\s)",
                    pattern)
  table <- text_search(paper, pattern, return = "match", "perl" = TRUE)

  # The paper's own DOI, which journals print on each page and under figures
  # ("doi:10.1371/journal.pone.0012345.g001"), is no link in the paper. It
  # stays where it is written as a web address.
  if (.is_paper(paper) || .is_paper_list(paper)) {
    info <- paper_table(paper, "info", "doi")
    own <- (info[["doi"]] %||% NA_character_)[match(table$paper_id, info$paper_id)]
    own <- tolower(doi_clean(as.character(own)))
    doi <- sub("^doi:", "", tolower(table$text))
    # (also cut at a space after a full stop: "DOI: 10.5334/joc. 249")
    is_own <- nzchar(own) & grepl("^10\\.", doi) &
      ((startsWith(doi, own) & !grepl("^[0-9]", substring(doi, nchar(own) + 1))) |
         (startsWith(own, doi) & grepl("^[^a-z0-9]", substring(own, nchar(doi) + 1))))
    table <- table[!is_own %in% TRUE, , drop = FALSE]
  }

  return(table)
}


# Eta, or a Latin letter that looks like it (U+019E, U+0220, U+0273; #748),
# with an optional squared sign: before a p, it is partial eta squared
# written with its subscript after it ("eta-squared p = .06"), which
# extract_p_values() and extract_eq() do not read as a p-value (#336)
# Mathematical bold, italic and sans-serif eta occur in both PDF and XML.
.eta_variants <- "\u019e\u0220\u0273\U0001d6c8\U0001d702\U0001d73c\U0001d776\U0001d7b0"
.eta_letter <- paste0("[\u03b7", .eta_variants, "]")
.eta_p_prefix <- paste0(.eta_letter, "\\s*[\u00b22\u2082]?\\s*")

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

# The ways to write p: "p", "ps", "p's", "p-value", "p values", "P-Value"
.p_word <- "[pP](?:[-\u2010\u2011\\s]?(?i:values?)|s|['\u2019]s)?"

# The sides of a test, written after the p, in brackets or not: "p one-sided
# = .014", "p (two-tailed) = .048" (#695). extract_p_values() gave no row for
# them, and the statistics reader took "one-sided = .014" for a statistic.
.p_sides <- "(?:\\(?\\s*(?i:one|two|1|2)[\\s-]?(?i:sided|tailed)\\s*\\)?\\s*)"

# The correction or test name after the p of each p-value, as
# extract_p_values() matched it ("FWE" in "pFWE < .05", "adj" in "p adj =
# .03"); NA for a plain p (#642)
.p_name <- function(text) {
  re <- paste0("^", .p_word, "[\\s_-]?(", .p_subscripts, ").*$")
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
#' A p-value given in words is read too ("the p-value was 0.14", "a p value of .077"), unless it can be a level: not after words such as "critical" or "corrected" ("a critical p value of .017"), not before words such as "or smaller", "considered" or "was used", and not .05, .01, .001, .10, .15, .20 or .25. Each p-value of a list is read ("p = .88, .37 and .54"). Both are returned written with their sign ("p-value = 0.14", "p = .37").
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
#' A p-value in a figure caption, a table caption or a table note is read like one in the body; the column `place` says where each stands ("body", "figure_caption", "table_note", "footnote", "table_cell"), so a check can treat them apart. The notes below a table are often read as footnotes. The cells of a table are read too: a p-value written out in a cell, and the value in a column or row whose name is that of a p-value ("p", "p value", "Holm-adjusted p"), written as "p = .03" or "p < .001" with the cell's own comparison. A cell over several columns or rows counts once. A cell's row stands at its table's line in the text (its caption).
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
# (a table's caption and notes, one line of the text), "footnote" or
# "table_cell". A figure's or table's line is its `text_id`; a paper read
# before 12.x (an older bibr file) has only its `section_id`. A text table or a
# character vector has no figures or tables: every p-value is in the body.
.p_place <- function(p, paper) {
  place <- rep("body", nrow(p))
  if (!nrow(p) || !(.is_paper(paper) || .is_paper_list(paper))) return(place)
  col <- function(rows, name) if (name %in% names(rows)) rows[[name]] else rep(NA_integer_, nrow(rows))
  # A table or figure for which bibr found no caption has no `text_id` either,
  # and its `section_id` is the section it stands in: every p-value of the
  # Results then stood in a table note. Only a section of its own is a float's.
  sec <- paper_table(paper, "section")
  prose <- if (nrow(sec) && all(c("section_id", "section_type") %in% names(sec))) {
    own <- is.na(sec$section_type) | tolower(sec$section_type) %in% c("table", "figure", "foot", "footnote")
    paste(sec$paper_id, sec$section_id)[!own]
  }
  mark <- function(rows, label) {
    if (!nrow(rows)) return()
    tid <- col(rows, "text_id")
    sid <- col(rows, "section_id")
    by_text <- !is.na(tid)
    at <- paste(p$paper_id, p$text_id) %in% paste(rows$paper_id[by_text], tid[by_text])
    if (any(!by_text & !is.na(sid)) && "section_id" %in% names(p)) {
      sections <- setdiff(paste(rows$paper_id[!by_text], sid[!by_text]), prose)
      at <- at | paste(p$paper_id, p$section_id) %in% sections
    }
    place[at & place == "body"] <<- label
  }
  mark(paper_table(paper, "table"), "table_note")
  mark(paper_table(paper, "figure"), "figure_caption")
  # the notes below a table are often read as footnotes
  mark(paper_table(paper, "footnote"), "footnote")
  place
}

# How many rows of each table's `contents` are its header, in the order of
# paper_table(). Since export schema 12.7, bibr joins the header rows in the
# first row of `contents` ("Unadjusted / p"), and `header_rows` counts the rows
# they take in `html`. In older files it counts rows of `contents`. Each paper
# of a list goes by its own schema version.
.table_contents_depths <- function(paper) {
  if (.is_paper_list(paper)) {
    return(unlist(lapply(paper, .table_contents_depths), use.names = FALSE))
  }
  tb <- paper$table
  version <- numeric_version(as.character(paper$info$schema_version[1L]), strict = FALSE)
  if (isTRUE(version < "12.7") && "header_rows" %in% names(tb)) return(tb$header_rows)
  rep(1L, NROW(tb))
}

# Split a table's contents (list of row character vectors) into a combined
# header vector and remaining data rows. `header_rows` is how many rows of
# `content` are the header (.table_contents_depths()); for NA / 1L, returns row
# 1 and rows 2..N unchanged.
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

# Whether the name of a column or row that .table_header_family() does not know
# ends in a p that stands for p-values: a small p after a word or a number
# ("Holm-adjusted p", "Model 1 p"), not after a symbol ("r p", "\u03b72 p") or a
# word for another quantity ("log10 p", "Item difficulty p"). A capital P is
# also phosphorus or a precision ("Soil P", "Macro-P"), so it counts only after
# the name of a test or a correction ("Raw P", "BLRT P").
.p_ends_name <- function(name) {
  # the last part of a header of several rows, "title / name"; and "Holm-ad-
  # justed P", a word cut at the end of a line
  name <- gsub("(?<=[a-z])- (?=[a-z])", "", sub("^.* / ", "", name), perl = TRUE)
  test <- paste0("(?:^|[\\s-])(?:(?i:raw|exact|unadjusted|b?lrt)|", .p_subscripts, ")[\\s-]*[pP]$")
  other <- "\\b(?:log(?:10|2)?|eta|omega|epsilon|difficulty|proportion)\\b"
  # "Grou p", "Relationshi p": a word that lost its p when the PDF was read
  cut <- "(?:grou|shi|ste)\\s+p$"
  grepl(paste0("[A-Za-z]{2}[.)]?\\s+(?:\\d+\\s+)?p$|", test), name, perl = TRUE) &
    !grepl(paste0(other, "|", cut), name, ignore.case = TRUE, perl = TRUE)
}

# The p-values in the cells of a paper's tables (#736): a p-value written
# out ("p = .03"), found with `pattern`, and the value in a column whose
# header names a p-value (typed "p" by .stat_family(), as the table reader of
# reproducibility_check types it, or .p_ends_name()), or in a row with such a
# name in its first or second cell, written as "p = .03" or "p < .001" with the
# cell's own comparison. A bare 0 or 1 is left out: in a p column it is as often a count.
# Each row stands at its table's line in the text (its caption) with place
# "table_cell".
.p_table_cells <- function(paper, pattern) {
  if (!(.is_paper(paper) || .is_paper_list(paper))) return(NULL)
  tb <- paper_table(paper, "table")
  # (a paper read before 12.x has no contents/html or no line for its tables)
  if (!nrow(tb) || !"text_id" %in% names(tb) || !any(c("contents", "html") %in% names(tb))) return(NULL)
  comp <- "[<>=~\u2248\u2264\u2265]{1,2}"
  # the exponents and the decimal comma that .p_extract() reads
  power <- "\\s*[-\u2212\u2013\u2014\u00c0\u207b]\\s*[\\d\u2070\u00b9\u00b2\u00b3\u2074-\u2079]+"
  number <- paste0("(?:0?\\.\\d+|0,\\d+|1\\.0+|\\d\\.?\\d*\\s*(?:[eE]", power, "|[x\u00d7]\\s*10\\s*\\^?", power, ")|",
                   "10\\s*\\^?", power, "|(?i:n\\.?s\\.?))")
  cell_value <- paste0("^\\s*(", comp, ")?\\s*(", number, ")\\s*[*\u2217\u2020\u2021\u00a7a-z\\p{Lm}]*\\s*$")
  named <- "(?i)^(?:adjusted\\s+)?p\\s*[-\u2010\u2011\u2013\u2212]?\\s*values?\\b"
  trailing <- "(?:^|\\s)[<>\u2264\u2265]$"
  # a number that no p-value can be; the number of a heading between the rows
  # ("Study 2") does not count
  no_p <- function(cells) {
    cells <- cells[!grepl(paste0(cell_value, "|^[A-Za-z]{2}"), cells, perl = TRUE)]
    x <- gsub("[^\\d.,eE\u2212\u2013-]", "", cells, perl = TRUE)
    x <- suppressWarnings(as.numeric(gsub(",", ".", gsub("[\u2212\u2013]", "-", x), fixed = TRUE)))
    any(x < 0 | x > 1, na.rm = TRUE)
  }
  names_p <- \(name) .table_header_family(name) %in% "p" | .p_ends_name(name)
  depths <- .table_contents_depths(paper)
  tx <- paper_table(paper, "text")
  line <- match(paste(tb$paper_id, tb$text_id), paste(tx$paper_id, tx$text_id))
  out <- list()
  for (i in seq_len(nrow(tb))) {
    eff <- .table_effective_contents(tb, i, default_depth = depths[[i]])
    if (is.null(eff)) next
    split_tbl <- .table_split_header(eff$contents, eff$header_rows)
    if (is.null(split_tbl)) next
    # "0\u00b70079", in the style of The Lancet (#648), plus fullwidth/small
    # comparators and raised-dot powers of ten
    rows <- lapply(split_tbl$data, \(row) {
      row <- vapply(row, \(v) as.character(v %NA% ""), "", USE.NAMES = FALSE)
      .stat_numeric_text(chartr("\ufe64\ufe65\uff1c\uff1e", "<><>", trimws(row)))
    })
    # A PDF can break the heading at the hyphen ("P- value"). Without a
    # caption, require an explicit p-value heading, since a bare "p" can also
    # label a probability. Leave the absent text_id missing.
    no_caption <- is.na(tb$text_id[[i]])
    last_hdr <- sub("^.* / ", "", split_tbl$header)
    p_named <- grep(named, last_hdr, perl = TRUE)
    if (no_caption) {
      p_col <- p_named
    } else {
      fam <- .table_header_family(split_tbl$header)
      ends_p <- which(is.na(fam) & .p_ends_name(split_tbl$header))
      column <- \(k) vapply(rows, \(row) if (k <= length(row)) row[[k]] else "", "")
      p_col <- union(p_named, c(which(fam %in% "p"), Filter(\(k) !no_p(column(k)), ends_p)))
    }
    found <- character(0)
    above <- character(0)
    previous <- rep("=", length(split_tbl$header))
    for (row in rows) {
      pending <- rep("=", length(split_tbl$header))
      # "p | .92 | .80 | .41", "Anxiety | Sig. | .02 | .31": the row holds the
      # p-values of its columns. Not with "P" alone, which is phosphorus as
      # well, nor with "p" and words after it ("p | Dropout rate | 0.3")
      label <- row[seq_len(min(2, length(row)))]
      at_lbl <- which(label != "P" & names_p(label))[1]
      p_row <- !no_caption && !is.na(at_lbl) && !no_p(row[-seq_len(at_lbl)]) &&
        !(label[[at_lbl]] == "p" && any(grepl("[A-Za-z]{3}", row[-seq_len(at_lbl)])))
      for (k in which(nzchar(row))) {
        if (no_caption && !k %in% p_col) next
        cell <- row[[k]]
        # A cell over several columns or rows stands in the export once for
        # each: a p-value that repeats the row above from its first cell on, a
        # text that repeats the cell to its left or above it
        same_row <- k > 1 && k <= length(above) && any(nzchar(row[seq_len(k - 1)])) &&
          identical(row[seq_len(k)], above[seq_len(k)])
        if (same_row) next
        if (k %in% p_col && grepl(trailing, cell, perl = TRUE)) {
          # A comparison may wrap above its value in a narrow column.
          # Only carry it to the very next row of that column.
          pending[k] <- substring(cell, nchar(cell))
          cell <- trimws(sub(trailing, "", cell, perl = TRUE))
          if (!nzchar(cell)) next
        }
        if ((k %in% p_col || (p_row && k > at_lbl)) && grepl(cell_value, cell, perl = TRUE)) {
          m <- regmatches(cell, regexec(cell_value, cell, perl = TRUE))[[1]]
          op <- if (nzchar(m[[2]])) m[[2]] else if (grepl("^[nN]", m[[3]])) "=" else if (k %in% p_col) previous[k] else "="
          found <- c(found, paste0("p ", op, " ", m[[3]]))
        } else if (!no_caption) {
          hit <- regmatches(cell, gregexpr(pattern, cell, perl = TRUE))[[1]]
          repeated <- cell %in% c(if (k > 1) row[[k - 1]], if (k <= length(above)) above[[k]])
          if (length(hit) && repeated && nchar(cell) > nchar(hit[[1]]) + 10) next
          found <- c(found, hit)
        }
      }
      above <- row
      previous <- pending
    }
    if (!length(found)) next
    at <- line[[i]]
    sec_id <- if (!is.na(at)) tx[["section_id"]][at] else if ("section_id" %in% names(tb)) tb$section_id[[i]] else NA_integer_
    para_id <- if (!is.na(at)) tx[["paragraph_id"]][at] else NA_integer_
    out[[length(out) + 1L]] <- data.frame(
      paper_id = tb$paper_id[[i]], section_id = sec_id, paragraph_id = para_id,
      text_id = tb$text_id[[i]], text = found, place = "table_cell")
  }
  if (!length(out)) return(NULL)
  do.call(rbind, out)
}

# A p-value given in words, "the p-value was 0.14" or "a p value of .077",
# written with "=", so that it is found. Such words often name a level instead,
# so the usual levels (.05, .01, .001, .10, ...) are left as they are, and so is
# a number after or before words that state a level ("a critical p value of
# .017", "a p value of .0125 or smaller", "a p-value of .008 was used", "a p
# value of .017 (.05/3)")
.p_in_words <- function(x) {
  p <- "[pP][-\u2010\u2011\\s]?(?i:values?)"
  gsub(paste0(
    "\\b(?i:critical|threshold|corrected|set|us(?:e|ed|ing)|adopt(?:ed|ing)|appl(?:ied|ying)|requir(?:ed|es|ing))\\s+",
    "(?:(?:an?|the|our|\\w+ed)\\s+){0,3}", p, "(*SKIP)(*FAIL)|",
    "(?<![\\w.'\u2019/-])(", p, ")\\s+(?:(?:(?:was|is|were|are)\\s+)?equal\\s+to|equals|was|is|were|are|of)\\s+",
    "(?!0?\\.(?:0*10*|0+50*|0*250*|150*|20*)(?!\\d))(0?\\.\\d+)(?!\\d|\\s*[%/]|\\s*\\(\\s*0?\\.05\\s*/)",
    "(?!(?:[^.;]|\\.\\d){0,60}?\\b(?:or\\s+(?:smaller|less|lower|below)|considered|regarded|",
    "level|threshold|cut-?off|criterion|as\\s+(?:statistically\\s+)?significant|",
    "(?:was|were|is|are)\\s+(?:used|applied|adopted|set|chosen|required|needed))\\b)"),
    "\\1 = \\2", x, perl = TRUE)
}

# A list of p-values, "p = .88, .37 and .54", with "p =" before each. The list
# ends at a bracket, a comma, "respectively" or the like, not at a unit or a
# word ("p = .03 and .45 of the variance"). A comma and "and" after one value
# can start another statistic ("p = .04, and .13, SE = .05"), and so can a
# further number without "and" ("p = .105, .06", "b = .21, p = .003, .08, .34"):
# that needs "respectively", or three numbers in brackets that hold no other
# statistic
.p_lists <- function(x) {
  value <- "0?\\.\\d+"
  first <- paste0("(?<![\\w.])", .p_word, "\\s*=\\s*", value)
  more <- paste0("(?:\\s*,\\s*", value, "(?!\\d))")
  pattern <- paste0(
    first, "(?:", more, "+\\s*,?)?\\s+and\\s+", value,
    "(?=\\s*(?:[);]|,(?!\\s*[pP]\\b)|\\.(?!\\d)|$|(?:respectively|in|for|at)\\b))|",
    first, "(?:\\s*,\\s*(?:and\\s+)?", value, ")+(?=\\s*\\)?\\s*,?\\s*respectively\\b)|",
    "[(\\[][^()\\[\\]=<>\u2264\u2265]*", first, more, "{2,}(?=\\s*[);\\]])")
  at <- grep(pattern, x, perl = TRUE)
  if (!length(at)) return(x)
  hits <- gregexpr(pattern, x[at], perl = TRUE)
  regmatches(x[at], hits) <- lapply(regmatches(x[at], hits), \(h) {
    gsub(paste0("(,\\s*|\\band\\s+)(", value, ")"), "\\1p = \\2", h, perl = TRUE)
  })
  x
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
  # repair bibr text$formatted superscripts/subscripts before reading statistics
  paper <- .stat_formatted_text(paper)
  # "p = 0\u00B70079" in the style of The Lancet (#648)
  paper <- .stat_decimal_point(paper)
  # "the p-value was 0.14", "p = .88, .37 and .54"
  if (!negative) paper <- .stat_text_apply(paper, \(x) .p_lists(.p_in_words(x)))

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
    "[nN]\\.?[sS]\\.?(?!\\w)",                       # ns, NS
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
    "\\b", .p_word,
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

  # where each p-value stands, and the p-values in the cells of the tables,
  # which are no sentence of the text (#736)
  p$place <- .p_place(p, paper)
  if (!negative) {
    cells <- .p_table_cells(paper, pattern)
    if (!is.null(cells)) p <- dplyr::bind_rows(p, cells)
  }
  # In sentences and table cells the p in "𝜂2 p = .06" belongs to eta (#336).
  p <- p[!grepl(paste0("^", .eta_letter), p$text), , drop = FALSE]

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
#' @returns a data frame with one row per equation and the columns `lhs` (the statistic name, e.g. "t", "F", "p"), `df` (parenthetical degrees of freedom such as "(28)" or "(2, 57)", also where the paper writes "F2,57" or "t[28]", otherwise NA), `comp` (the comparator, e.g. "="), `rhs` (the reported value as text), `grp_id` (groups equations in the same sentence), `text_id`, and `paper_id`.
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
  # repair bibr text$formatted superscripts/subscripts before reading statistics
  paper <- .stat_formatted_text(paper)
  # "p = 0\u00B70079" in the style of The Lancet (#648)
  paper <- .stat_decimal_point(paper)
  # "\u03C7 2 (10) = 9.61": the chi joined to its 2 (#351)
  paper <- .stat_chi_join(paper)
  # "\u019ep2 = .03": a letter that looks like eta read as eta (#748)
  paper <- .stat_eta_lookalike(paper)
  # "F1,97 = 393.17" read as "F(1, 97) = 393.17" (#569)
  paper <- .stat_text_apply(paper, .df_brackets)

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
    # statistics were lost (U205). A leading en dash is a minus too: the Journal
    # of Cognition prints "t(92) = \u20135.33", and bibr keeps the sign
    "((?:[\u2212\u2013]\\s?)?[0-9\\.,+\u2212-]*[0-9]|\\[[^\\]]+\\]|n\\.?\\s*s\\.?)",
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

  # the Unicode minus, and a leading en dash, as "-" ("\u2212 0.12" gives "-0.12"; U205)
  eq$rhs <- sapply(s, \(x) x[[2]]) |> trimws() |>
    gsub("\u2212\\s?", "-", x = _) |>
    sub("^\u2013\\s?", "-", x = _)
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
