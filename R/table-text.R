# The contents of a paper's tables as text.
#
# The text of a paper (paper$text) holds each table's caption and notes, but
# not its cells: those stand in paper$table$contents, a list of rows. This
# file is the one place where the cells are read, so that every check sees a
# table the same way:
#   * .table_cells(): one row per cell, with the heading of its column and
#     the kind of statistic that heading names;
#   * .table_lines(): one line of text per table row, in the form of the text
#     table, which text_search() searches with `tables = TRUE`.

# The cells of the tables of a paper or a list of papers, one row per cell
# that is not empty. `row` counts the rows below the header and `col` the
# columns; `header` is the heading of the column (the parts of a heading of
# several rows joined with " / ", see .table_split_header()) and `family` the
# kind of statistic it names (.table_header_family()), NA for a column of
# labels. `text_id` is the line of the table in the text, its caption. A table
# without contents, or with a header only, has no rows here.
.table_cells <- function(paper) {
  empty <- data.frame(paper_id = character(0), table_id = integer(0),
                      text_id = integer(0), section_id = integer(0),
                      row = integer(0), col = integer(0),
                      header = character(0), family = character(0),
                      cell = character(0))
  if (!(.is_paper(paper) || .is_paper_list(paper))) return(empty)
  tb <- paper_table(paper, "table")
  # (a paper read before 12.x has no contents for its tables)
  if (!nrow(tb) || !"contents" %in% names(tb)) return(empty)
  col_or_na <- function(name) if (name %in% names(tb)) tb[[name]] else rep(NA_integer_, nrow(tb))
  table_id <- col_or_na("table_id")
  text_id <- col_or_na("text_id")
  section_id <- col_or_na("section_id")
  depths <- .table_contents_depths(paper)
  out <- vector("list", nrow(tb))
  for (i in seq_len(nrow(tb))) {
    ct <- tb$contents[[i]]
    if (!is.list(ct) || length(ct) < 2) next
    split_tbl <- .table_split_header(ct, depths[[i]])
    if (is.null(split_tbl)) next
    header <- split_tbl$header
    n <- lengths(split_tbl$data)
    if (!sum(n)) next
    cell <- trimws(as.character(unlist(split_tbl$data, use.names = FALSE)))
    # a raised dot between two digits is a decimal point (.stat_decimal_point())
    cell <- gsub("(?<=\\d)[\u00b7\u2022\u2219](?=\\d)", ".", cell, perl = TRUE)
    row <- rep(seq_along(n), n)
    col <- sequence(n)
    keep <- !is.na(cell) & nzchar(cell)
    if (!any(keep)) next
    out[[i]] <- data.frame(
      paper_id = tb$paper_id[[i]], table_id = table_id[[i]],
      text_id = text_id[[i]], section_id = section_id[[i]],
      row = row[keep], col = col[keep],
      header = header[col[keep]], family = NA_character_,
      cell = cell[keep])
  }
  out <- out[!vapply(out, is.null, logical(1))]
  if (!length(out)) return(empty)
  out <- do.call(rbind, out)
  # each heading is classified once, however many tables and papers have it:
  # classifying the headings table by table took 85% of the time
  headers <- unique(out$header)
  out$family <- .table_heading_family(headers)[match(out$header, headers)]
  out
}

# A heading that gives a test statistic with its degrees of freedom, "t(48)"
# or "F(1, 30)": .table_header_family() takes it for no statistic, and the
# values below it would be left as bare numbers.
.table_df_heading_rx <- paste0(
  "^\\s*(t|F|r|z|Z|[\u03c7X]\\s*[2\u00b2])\\s*",
  "\\(\\s*[0-9][0-9.,;\\s]*\\)\\s*$")

# The kind of statistic each heading names: .table_header_family(), and the
# test statistic of a heading that carries its degrees of freedom.
.table_heading_family <- function(header) {
  family <- .table_header_family(header)
  last <- trimws(sub("^.* / ", "", header))
  with_df <- is.na(family) & grepl(.table_df_heading_rx, last, perl = TRUE)
  if (any(with_df)) {
    stat <- sub(.table_df_heading_rx, "\\1", last[with_df], perl = TRUE)
    family[with_df] <- ifelse(stat %in% c("t", "F", "r"), stat,
                              ifelse(stat %in% c("z", "Z"), "z", "chisq"))
  }
  family
}

# How a test statistic is written in a sentence, by the kind of statistic of
# its column. A heading in words ("t-value", "F ratio", "Z score",
# "Chi-square") is replaced by it, as the functions that read statistics from
# sentences read "t = 5.25" and not "t-value = 5.25".
.table_stat_symbol <- c(t = "t", F = "F", z = "z", r = "r", chisq = "\u03c72")

# A cell that holds one value and nothing else, as a column of statistics
# has them: a number, with a comparison before it ("< .001") and a marker
# after it ("0.29**", ".03a").
.table_value_comp <- "[<>=~\u2248\u2264\u2265]{1,2}"
# (U+204E is the star of Elsevier's tables, "5.25 \u204e\u204e")
.table_value_marks <- "[*\u2217\u204e\u2020\u2021\u00a7a-z]*"
.table_value_rx <- paste0(
  "^\\s*(", .table_value_comp, ")?\\s*(",
  "[-+\u2212\u2013]?\\s*(?:\\d+\\.?\\d*|\\.\\d+)",
  "(?:\\s*(?:[eE]\\s*[-+\u2212]?\\s*\\d+|[x\u00d7]\\s*10\\s*\\^?\\s*[-\u2212]?\\s*\\d+))?",
  ")\\s*", .table_value_marks, "\\s*$")
# The value of a cell in a column of p-values: a bare 0 or 1 is left out, as
# in such a column it is as often a count, and "n.s." is a p-value without a
# value (#736, #949).
.table_p_value_rx <- paste0(
  "^\\s*(", .table_value_comp, ")?\\s*(",
  "(?:0?\\.\\d+|1\\.0+|\\d\\.?\\d*\\s*(?:[eE]\\s*-\\s*\\d+|[x\u00d7]\\s*10\\s*\\^?\\s*-\\s*\\d+)|",
  "(?i:n\\.?s\\.?))",
  ")\\s*", .table_value_marks, "\\s*$")

# Each cell as it is written in a line of text. A cell that holds one value,
# in a column whose heading names a statistic, is written as that statistic
# is written in a sentence: "p < .001" in a column headed "p", "\u03b2 = 0.29"
# in a column headed "\u03b2". The name is the last part of the heading, the
# column's own name; a column of p-values is named "p" whatever its heading
# ("Sig.", "P-value"), and a column of a test statistic headed in words by
# its symbol (.table_stat_symbol). A heading with degrees of freedom is kept
# ("t(48) = 5.25"). Every other cell is written as it stands.
.table_cell_text <- function(cells) {
  text <- cells$cell
  typed <- !is.na(cells$family)
  if (!any(typed)) return(text)
  name <- trimws(sub("^.* / ", "", cells$header))
  symbol <- unname(.table_stat_symbol[cells$family])
  in_words <- !is.na(symbol) & grepl("[[:alpha:]]{3,}|[- ]", name) &
    !grepl(.table_df_heading_rx, name, perl = TRUE)
  name[in_words] <- symbol[in_words]
  is_p <- typed & cells$family %in% "p"
  write <- function(rows, rx, names) {
    hit <- rows & grepl(rx, cells$cell, perl = TRUE)
    if (!any(hit)) return()
    m <- regmatches(cells$cell[hit], regexec(rx, cells$cell[hit], perl = TRUE))
    comp <- vapply(m, `[[`, "", 2L)
    value <- vapply(m, `[[`, "", 3L)
    text[hit] <<- paste(names[hit], ifelse(nzchar(comp), comp, "="), value)
  }
  write(is_p, .table_p_value_rx, rep("p", nrow(cells)))
  write(typed & !is_p & nzchar(name), .table_value_rx, name)
  # a value with its degrees of freedom in brackets, below a heading that says
  # so ("t (df)", "F (df1, df2)"): "5.25 (48)" is written "t(48) = 5.25"
  with_df <- !is.na(symbol) & grepl(.table_heading_names_df_rx, cells$header, perl = TRUE) &
    grepl(.table_value_df_rx, cells$cell, perl = TRUE)
  if (any(with_df)) {
    m <- regmatches(cells$cell[with_df], regexec(.table_value_df_rx, cells$cell[with_df], perl = TRUE))
    text[with_df] <- paste0(symbol[with_df], "(", gsub("\\s*[,;]\\s*", ", ", vapply(m, `[[`, "", 3L)),
                            ") = ", vapply(m, `[[`, "", 2L))
  }
  text
}

# A heading that says its values come with degrees of freedom in brackets,
# and such a value: "5.25 (48)", "4.20 (1, 30)".
.table_heading_names_df_rx <- "(?i)[(\\[]\\s*d\\.?f\\.?s?\\b[^)\\]]*[)\\]]\\s*$"
.table_value_df_rx <- paste0(
  "^\\s*([-+\u2212\u2013]?\\s*(?:\\d+\\.?\\d*|\\.\\d+))\\s*",
  "[(\\[]\\s*(\\d+\\.?\\d*(?:\\s*[,;]\\s*\\d+\\.?\\d*)?)\\s*[)\\]]\\s*", .table_value_marks, "\\s*$")

# The degrees of freedom of a test that stand in a cell of their own, in the
# row of the test, joined to it: "t = 0.70" and "df = 262.99" are written
# "t(262.99) = 0.70", and the cell of the degrees of freedom is left out of
# the line (`leave_out`). A test is joined only when the row leaves no doubt:
#   * a t or chi-squared test takes one value, an F test two: a cell with a
#     pair ("1, 30"), two cells, or one cell and the degrees of freedom of the
#     "Error" (or "Residuals", "Within") row below it in the same column;
#   * one test in the row takes the cells of the row; several tests take them
#     in the order of the columns, when there is one cell for each test.
# Every other row is left as it is.
.table_join_df <- function(cells) {
  cells$leave_out <- rep(FALSE, nrow(cells))
  last <- trimws(sub("^.* / ", "", cells$header))
  is_test <- cells$family %in% c("t", "F", "chisq") &
    grepl(.table_value_rx, cells$cell, perl = TRUE) &
    !grepl(.table_df_heading_rx, last, perl = TRUE) &
    grepl("^\\S+ [<>=~\u2248\u2264\u2265]{1,2} ", cells$text)
  is_df <- cells$family %in% c("df", "df1", "df2")
  if (!any(is_test) || !any(is_df)) return(cells)
  one_rx <- "^\\s*(\\d+\\.?\\d*)\\s*$"
  pair_rx <- "^\\s*(\\d+\\.?\\d*)\\s*[,;/]\\s*(\\d+\\.?\\d*)\\s*$"
  tk <- paste(cells$paper_id, cells$table_id, sep = "\r")
  rk <- paste(tk, cells$row, sep = "\r")
  # the "Error" rows of each table: their degrees of freedom, by column
  err <- which(is_df & grepl(one_rx, cells$cell, perl = TRUE) & rk %in%
                 rk[cells$col == 1L & grepl("^(error|residuals?|within)\\b", cells$cell, ignore.case = TRUE)])
  error_df <- function(i) {
    e <- err[tk[err] == tk[[i]] & cells$col[err] == cells$col[[i]] & cells$row[err] > cells$row[[i]]]
    if (length(e)) trimws(cells$cell[[e[[which.min(cells$row[e])]]]]) else NA_character_
  }
  with_df <- function(i, df) sub("^(\\S+) ", paste0("\\1(", df, ") "), cells$text[[i]])
  rows <- split(which(is_test | is_df), rk[is_test | is_df])
  for (idx in rows) {
    tests <- idx[is_test[idx]]; dfs <- idx[is_df[idx]]
    if (!length(tests) || !length(dfs)) next
    tests <- tests[order(cells$col[tests])]; dfs <- dfs[order(cells$col[dfs])]
    single <- grepl(one_rx, cells$cell[dfs], perl = TRUE)
    pair <- grepl(pair_rx, cells$cell[dfs], perl = TRUE)
    if (!all(single | pair)) next
    value <- trimws(cells$cell[dfs])
    value[pair] <- sub(pair_rx, "\\1, \\2", value[pair], perl = TRUE)
    is_F <- cells$family[tests] == "F"
    joined <- NULL
    if (length(tests) == length(dfs) && (all(!is_F & single) || all(is_F & pair))) {
      # one cell for each test
      joined <- value
    } else if (length(tests) == 1L && is_F && length(dfs) == 2L && all(single)) {
      # numerator and denominator in two cells; "df2" before "df1" is turned
      if (identical(cells$family[dfs], c("df2", "df1"))) value <- rev(value)
      joined <- paste(value, collapse = ", ")
    } else if (length(tests) == 1L && is_F && length(dfs) == 1L && single) {
      below <- error_df(dfs)
      if (!is.na(below)) joined <- paste0(value, ", ", below)
    }
    if (is.null(joined)) next
    for (k in seq_along(tests)) cells$text[[tests[[k]]]] <- with_df(tests[[k]], joined[[k]])
    cells$leave_out[dfs] <- TRUE
  }
  cells
}

# The tables of a paper or a list of papers as lines of text, one line per
# table row below the header, with the columns of the text table that
# text_search() searches. The cells of a row are joined with ", ", each
# written by .table_cell_text() and degrees of freedom in a cell of their own
# joined to their test (.table_join_df()), so that a row reads as a sentence reports
# its statistics ("Conflict, \u03b2 = 0.29, t = 5.25, p < .001") and the
# functions that read statistics from sentences read them from a row.
#   * `text_id` is a number that no line of the text has, one per table row:
#     1,000,000,000 + table_id * 10,000 + row. It is above every line of the
#     text, so that the rows of the tables come after the text, in their own
#     order, wherever a result is sorted by `text_id` (.is_table_line()).
#     Rows after the 9,999th of a table are left out: they would get the
#     number of a row of the next table.
#   * `paragraph_id` is the same number: a table row is a paragraph of its
#     own, so that a search that returns paragraphs returns the row and not
#     the whole table.
#   * `section_id` is the section the table is printed in, where the paper
#     gives one.
#   * `place` is "table_cell", `table_id` the table, `table_row` the row,
#     `table_text_id` the line of its caption in the text, and `cells` the row
#     as it stands in the table, its cells joined with " | ".
.table_lines <- function(paper) {
  cells <- .table_cells(paper)
  empty <- data.frame(text = character(0), text_id = integer(0),
                      paragraph_id = integer(0), section_id = integer(0),
                      paper_id = character(0), place = character(0),
                      table_id = integer(0), table_row = integer(0),
                      table_text_id = integer(0), cells = character(0))
  cells <- cells[!is.na(cells$table_id) & cells$row < 10000L, , drop = FALSE]
  if (!nrow(cells)) return(empty)
  cells$text <- .table_cell_text(cells)
  cells <- .table_join_df(cells)
  # one line per table row, in the order of the tables and their rows
  key <- paste(cells$paper_id, cells$table_id, cells$row, sep = "\r")
  first <- !duplicated(key)
  group <- match(key, key[first])
  # a heading across the table ("Between-subjects effects") stands in every
  # cell of its row: it is written once
  same <- tapply(cells$cell, group, function(v) length(v) > 1L && length(unique(v)) == 1L)
  across <- same[group] & grepl("[[:alpha:]]", cells$cell) & !grepl(.table_value_rx, cells$cell, perl = TRUE)
  cells$leave_out[across & !first] <- TRUE
  join <- function(x, sep, keep = rep(TRUE, length(x))) {
    unname(vapply(split(x[keep], factor(group[keep], levels = seq_len(sum(first)))),
                  paste, character(1), collapse = sep))
  }
  lines <- cells[first, c("paper_id", "table_id", "section_id", "row"), drop = FALSE]
  data.frame(
    text = join(cells$text, ", ", !cells$leave_out),
    text_id = .table_line_base + as.integer(lines$table_id) * 10000L + lines$row,
    paragraph_id = .table_line_base + as.integer(lines$table_id) * 10000L + lines$row,
    section_id = lines$section_id,
    paper_id = lines$paper_id,
    place = "table_cell",
    table_id = lines$table_id,
    table_row = lines$row,
    table_text_id = cells$text_id[first],
    cells = join(cells$cell, " | "))
}

# The numbers of the table rows start here (.table_lines()).
.table_line_base <- 1000000000L

# Whether a `text_id` is that of a table row (.table_lines()), not of a line
# of the text.
.is_table_line <- function(text_id) !is.na(text_id) & text_id >= .table_line_base
