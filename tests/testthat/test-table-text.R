# The cells of a paper's tables as text (R/table-text.R): .table_cells(),
# .table_lines(), and the `tables` argument of text_search(), extract_eq() and
# extract_tests().

table_paper <- function(rows, text = c("Results of the study.", "Table 1. Models."), table_id = 1L) {
  p <- test_paper(text)
  p$table <- data.frame(table_id = table_id, section_id = 1L, text_id = length(text),
                        header_rows = 1L, html = NA_character_, caption = "Models")
  p$table$contents <- list(rows)
  p
}
regression_rows <- list(c("Predictor", "b (SE)", "\u03b2", "t", "p"),
                        c("Conflict", "0.41 (0.08)", "0.29", "5.25", "< .001"),
                        c("Negative events", "0.01 (0.09)", "0.01", "0.11", ".91"))
written_rows <- list(c("Measure", "Group A", "Group B", "Difference"),
                     c("Accuracy", "0.81", "0.74", "t(21) = 2.28, p = .025, d = 0.48"),
                     c("Speed", "512", "530", "t(21) = 0.40, p = .69"))

test_that("each cell is listed with the heading of its column", {
  cells <- .table_cells(table_paper(regression_rows))
  expect_equal(nrow(cells), 10L)
  expect_equal(cells$row, rep(1:2, each = 5L))
  expect_equal(cells$col, rep(1:5, 2L))
  expect_equal(cells$header[1:5], regression_rows[[1L]])
  expect_equal(cells$family[cells$col == 5L], c("p", "p"))
  expect_true(all(is.na(cells$family[cells$col == 1L])))
  expect_equal(unique(cells$text_id), 2L)
})

test_that("an empty cell is left out, and a table with only a header has no cells", {
  rows <- list(c("Predictor", "t", "p"), c("Conflict", "", "< .001"))
  expect_equal(.table_cells(table_paper(rows))$cell, c("Conflict", "< .001"))
  expect_equal(nrow(.table_cells(table_paper(rows[1L]))), 0L)
  expect_equal(nrow(.table_lines(table_paper(rows[1L]))), 0L)
})

test_that("a paper without tables, or a text, has no cells and no lines", {
  none <- test_paper("A paper without a table.")
  none["table"] <- list(NULL)
  expect_equal(nrow(.table_cells(none)), 0L)
  expect_equal(nrow(.table_lines(none)), 0L)
  expect_equal(nrow(.table_cells("text")), 0L)
  expect_error(.table_cells(bad_arg))
})

test_that("a row is one line, and a value below a statistic is written as in a sentence", {
  lines <- .table_lines(table_paper(regression_rows))
  expect_equal(lines$text, c("Conflict, 0.41 (0.08), \u03b2 = 0.29, t = 5.25, p < .001",
                             "Negative events, 0.01 (0.09), \u03b2 = 0.01, t = 0.11, p = .91"))
  expect_equal(lines$cells[1L], "Conflict | 0.41 (0.08) | 0.29 | 5.25 | < .001")
  expect_equal(lines$text_id, c(1000010001L, 1000010002L))
  expect_equal(lines$paragraph_id, lines$text_id)
  expect_equal(.is_table_line(c(lines$text_id, 2L, NA)), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(unique(lines$place), "table_cell")
  expect_equal(unique(lines$table_text_id), 2L)
})

test_that("a cell with more than one value, a marker or a count is written as it stands or without its marker", {
  rows <- list(c("Item", "p", "d", "Sig."), c("A", "0", "0.52**", "n.s."), c("B", "see note", "0.18a", ".03"))
  expect_equal(.table_lines(table_paper(rows))$text,
               c("A, 0, d = 0.52, p = n.s.", "B, see note, d = 0.18, p = .03"))
})

test_that("the lines of a list of papers keep their own paper", {
  a <- table_paper(regression_rows)
  b <- table_paper(written_rows)
  a$paper_id <- "a"
  b$paper_id <- "b"
  lines <- .table_lines(list(a, b))
  expect_equal(lines$paper_id, c("a", "a", "b", "b"))
  expect_equal(lines$text[3L], "Accuracy, 0.81, 0.74, t(21) = 2.28, p = .025, d = 0.48")
})

test_that("text_search() searches the rows of the tables unless tables = FALSE", {
  p <- table_paper(regression_rows)
  found <- text_search(p, "Conflict")
  expect_equal(found$text, "Conflict, 0.41 (0.08), \u03b2 = 0.29, t = 5.25, p < .001")
  expect_equal(found$place, "table_cell")
  expect_equal(found$table_id, 1L)
  expect_equal(found$text_id, 1000010001L)
  expect_equal(nrow(text_search(p, "Conflict", tables = FALSE)), 0L)
  expect_false("place" %in% names(text_search(p, "Results", tables = FALSE)))

  all_text <- text_search(p)
  expect_equal(all_text$place, c("body", "table_note", "table_cell", "table_cell"))
  expect_equal(text_search(p, "t = [0-9.]+", return = "match")$text, c("t = 5.25", "t = 0.11"))
  # a table row is a paragraph of its own
  expect_equal(nrow(text_search(p, "events", return = "paragraph")), 1L)
  expect_match(text_search(p, "events", return = "paragraph")$text, "^Negative events")
})

test_that("a text table or a character vector is searched as before", {
  expect_equal(text_search(c("one test", "two"), "test"), "one test")
  tbl <- data.frame(text = c("one test", "two"), text_id = 1:2)
  expect_equal(text_search(tbl, "test")$text, "one test")
  expect_false("place" %in% names(text_search(tbl, "test")))
})

test_that("text_expand() gives the row, also as its paragraph", {
  p <- table_paper(regression_rows)
  found <- text_search(p, "Negative events")
  expect_equal(text_expand(found, p)$expanded, found$text)
  expect_equal(text_expand(found, p, expand_to = "paragraph")$expanded, found$text)
})

test_that("extract_eq() and extract_tests() read the rows of the tables", {
  p <- table_paper(written_rows)
  eq <- extract_eq(p)
  expect_equal(eq$lhs, c("t", "p", "d", "t", "p"))
  expect_equal(unique(eq$text_id), c(1000010001L, 1000010002L))
  expect_equal(nrow(extract_eq(p, tables = FALSE)), 0L)

  tests <- extract_tests(p)
  expect_equal(tests$reported, c("t(21) = 2.28, p = .025, d = 0.48", "t(21) = 0.40, p = .69"))
  expect_equal(tests$sentence[1L], "Accuracy, 0.81, 0.74, t(21) = 2.28, p = .025, d = 0.48")
  expect_equal(nrow(extract_tests(p, tables = FALSE)), 0L)
})

test_that("extract_p_values() lists a p-value in a table once", {
  values <- extract_p_values(table_paper(written_rows))
  expect_equal(values$p_value, c(.025, .69))
  expect_equal(unique(values$place), "table_cell")
  expect_equal(unique(values$text_id), 2L)
})

test_that("stat_effect_size and stat_check read tests written in the cells of a table", {
  p <- table_paper(written_rows)
  es <- module_run(p, "stat_effect_size")
  expect_equal(es$table$test_text, c("t(21) = 2.28", "t(21) = 0.40"))
  expect_equal(es$table$es, c("d = 0.48", NA))
  expect_equal(es$summary_table$ttests_with_es, 1L)
  expect_equal(es$summary_table$ttests_without_es, 1L)

  sc <- module_run(p, "stat_check")
  expect_equal(nrow(sc$table), 2L)
})

test_that("b or beta in the same row is the effect size of a test in that row", {
  es <- module_run(table_paper(regression_rows), "stat_effect_size")
  expect_equal(es$table$test_text, c("t = 5.25", "t = 0.11"))
  expect_equal(es$table$es, c("\u03b2 = 0.29", "\u03b2 = 0.01"))
})

test_that("a table row that extract_tests() read is matched once", {
  p <- table_paper(written_rows)
  out <- data.frame(source_file = "analysis.R", analysis = "t.test", result_id = "r1",
                    name = c("t", "df", "p"), value = c("2.28", "21", "0.025"))
  res <- match_reported_output(p, out, include_tables = TRUE)
  expect_equal(sum(res$text_id == -1000001), 1L)
  expect_true(all(res$text_id < 0))
  expect_equal(nrow(match_reported_output(p, out, include_tables = FALSE)), 0L)
})

test_that("a test statistic headed in words is written with its symbol", {
  rows <- list(c("Effect", "t-value", "F ratio", "Z score", "Chi-square", "Sig."),
               c("Conflict", "5.25", "27.56", "2.10", "4.41", ".03"))
  p <- table_paper(rows)
  expect_equal(.table_lines(p)$text,
               "Conflict, t = 5.25, F = 27.56, z = 2.10, \u03c72 = 4.41, p = .03")
  # a heading that is the symbol, or a statistic without a symbol here, is kept
  rows <- list(c("Effect", "t", "Cohen's d"), c("Conflict", "5.25", "0.76"))
  expect_equal(.table_lines(table_paper(rows))$text, "Conflict, t = 5.25, Cohen's d = 0.76")
})

test_that("a heading with degrees of freedom gives the test with them", {
  rows <- list(c("Effect", "t(48)", "F(1, 30)", "p"), c("Conflict", "5.25", "4.20", ".001"))
  p <- table_paper(rows)
  cells <- .table_cells(p)
  expect_equal(cells$family, c(NA, "t", "F", "p"))
  expect_equal(.table_lines(p)$text, "Conflict, t(48) = 5.25, F(1, 30) = 4.20, p = .001")
  tests <- extract_tests(p)
  expect_true(any(grepl("t(48) = 5.25", tests$reported, fixed = TRUE)))
  # a heading with brackets that is no test statistic is left alone
  rows <- list(c("Effect", "M (SD)", "n (%)"), c("Conflict", "5.25", "12"))
  expect_true(all(is.na(.table_cells(table_paper(rows))$family[2:3]) |
                    !.table_cells(table_paper(rows))$family[2:3] %in% c("t", "F", "r", "z", "chisq")))
})

test_that("a search that returns paragraphs returns the table row, not the table", {
  p <- table_paper(regression_rows)
  found <- text_search(p, "Conflict", return = "paragraph")
  expect_equal(nrow(found), 1L)
  expect_false(grepl("Negative events", found$text))
  expect_equal(found$paragraph_id, 1000010001L)
})

test_that("degrees of freedom in a cell of their own are joined to the test of the row", {
  line <- function(...) .table_lines(table_paper(list(...)))$text
  expect_equal(line(c("Effect", "t", "df", "p"), c("Conflict", "0.70", "262.99", ".48")),
               "Conflict, t(262.99) = 0.70, p = .48")
  expect_equal(line(c("Effect", "Chi-square", "df", "Sig."), c("Model", "9.61", "2", ".008")),
               "Model, \u03c72(2) = 9.61, p = .008")
  # an F test takes two values: a pair in one cell, or two cells
  expect_equal(line(c("Effect", "F", "df", "p"), c("Group", "4.20", "1, 30", ".049")),
               "Group, F(1, 30) = 4.20, p = .049")
  expect_equal(line(c("Effect", "NumDF", "DenDF", "F"), c("Group", "1", "30", "4.20")),
               "Group, F(1, 30) = 4.20")
  # with one value only, it is left as it stands
  expect_equal(line(c("Effect", "F", "df", "p"), c("Group", "4.20", "1", ".049")),
               "Group, F = 4.20, df = 1, p = .049")
  # several tests in a row, one cell for each, in the order of the columns
  expect_equal(line(c("Effect", "A / t", "A / df", "B / t", "B / df"), c("Conflict", "2.10", "48", "3.00", "47")),
               "Conflict, t(48) = 2.10, t(47) = 3.00")
  # two tests and one cell: no telling whose it is
  expect_equal(line(c("Effect", "A / t", "B / t", "df"), c("Conflict", "2.10", "3.00", "47")),
               "Conflict, t = 2.10, t = 3.00, df = 47")
  # the row as it stands in the table keeps the cell
  expect_equal(.table_lines(table_paper(list(c("Effect", "t", "df"), c("Conflict", "0.70", "26"))))$cells,
               "Conflict | 0.70 | 26")
  tests <- extract_tests(table_paper(list(c("Effect", "t", "df", "p"), c("Conflict", "0.70", "262.99", ".48"))))
  expect_equal(tests$reported, "t(262.99) = 0.70, p = .48")
})

test_that("an F test takes its second degrees of freedom from the Error row below it", {
  p <- table_paper(list(c("Effect", "df", "MS", "F", "p"),
                        c("Group", "1", "3.2", "4.20", ".049"),
                        c("Error", "30", "0.8", "", ""),
                        c("Time", "2", "1.2", "3.10", ".05"),
                        c("Residuals", "60", "0.4", "", "")))
  expect_equal(.table_lines(p)$text[c(1L, 3L)],
               c("Group, 3.2, F(1, 30) = 4.20, p = .049", "Time, 1.2, F(2, 60) = 3.10, p = .05"))
})

test_that("a value with its degrees of freedom in brackets is read below a heading that says so", {
  line <- function(...) .table_lines(table_paper(list(...)))$text
  expect_equal(line(c("Effect", "t (df)", "F (df)"), c("Conflict", "5.25 (48)", "4.20 (1, 30)")),
               "Conflict, t(48) = 5.25, F(1, 30) = 4.20")
  # below a heading that does not, the bracket may hold anything
  expect_equal(line(c("Effect", "t"), c("Conflict", "5.25 (48)")), "Conflict, 5.25 (48)")
})

test_that("a heading across the table is written once", {
  rows <- list(c("Effect", "t", "p"), rep("Between-subjects effects", 3L), c("Conflict", "5.25", ".003"),
               c("12", "12", "12"))
  lines <- .table_lines(table_paper(rows))
  expect_equal(lines$text[[1L]], "Between-subjects effects")
  expect_equal(lines$cells[[1L]], paste(rep("Between-subjects effects", 3L), collapse = " | "))
  # a row of equal numbers is no heading
  expect_equal(lines$text[[3L]], "12, t = 12, 12")
})

test_that("Elsevier's star and a raised dot as decimal point are read in a cell", {
  rows <- list(c("Effect", "t", "p"), c("Conflict", "5.25 \u204e\u204e", ".003 \u204e"), c("Other", "2\u00b710", "0\u00b704"))
  p <- table_paper(rows)
  expect_equal(.table_lines(p)$text, c("Conflict, t = 5.25, p = .003", "Other, t = 2.10, p = 0.04"))
  expect_equal(extract_p_values(p)$p_value, c(.003, .04))
})

test_that("headings of tables in papers are read as their statistic", {
  h <- c("OR", "aOR", "z-value", "Z score", "Wald z", "r 2", "Cohen\u2019s d", "Est.", "Coeff.", "\u00df")
  expect_equal(.table_header_family(h), c("or", "or", "z", "z", "z", "rsq", "d", "b", "b", "beta"))
  expect_true(is.na(.table_header_family("or more")))
})
