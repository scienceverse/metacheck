header_paper <- function(rows, depth, html = NA_character_, version = "13.0") {
  p <- test_paper(c("Results.", "Table 2. Comparisons."))
  p$info$schema_version <- version
  p$table <- data.frame(table_id = 2L, section_id = 1L, text_id = 2L,
                        header_rows = depth, html = html, caption = "Comparisons")
  p$table$contents <- list(rows)
  p
}

test_that("a folded Bibr header and a raw grid give the same cells and printed names", {
  label <- "DIF test P\u2010value"
  html <- paste0(
    "<table><thead><tr><th>Item</th><th colspan='2'>DIF test P\u2010value</th>",
    "<th colspan='2'>Model</th></tr><tr><th>Item</th><th>Age group</th>",
    "<th>Education group</th><th>Odds ratio</th><th>Valor P</th></tr></thead>",
    "<tbody><tr><td>A</td><td>.32</td><td>.32</td><td>.64</td><td>&lt;.01</td></tr>",
    "<tr><td>B</td><td>.08</td><td>.43</td><td>.22</td><td>.15</td></tr></tbody></table>"
  )
  heading <- c("Item", paste(label, "/ Age group"), paste(label, "/ Education group"),
               "Model / Odds ratio", "Model / Valor P")
  raw <- list(c("Item", label, label, "Model", "Model"),
              c("Item", "Age group", "Education group", "Odds ratio", "Valor P"))
  for (headers in list(list(heading), raw)) {
    rows <- c(headers, list(c("A", ".32", ".32", ".64", "<.01"),
                            c("B", ".08", ".43", ".22", ".15")))
    p <- header_paper(rows, 2L, html)
    values <- extract_p_values(p)
    expect_equal(values$p_value, c(.32, .32, .01, .08, .43, .15))
    expect_equal(values$p_comp, c("=", "=", "<", "=", "=", "="))
    expect_equal(unique(values$place), "table_cell")
    expect_equal(unique(values$text_id), 2L)
    tests <- .table_tests(p)
    expect_equal(vapply(tests, "[[", numeric(1), "text_id"), c(-2000001, -2000002))
    for (row in tests) {
      expect_equal(vapply(row$components, "[[", "", "family"), c("p", "p", "or", "p"))
      expect_equal(vapply(row$components, "[[", "", "name"), heading[-1L])
    }
    expect_identical(p$table$contents[[1L]], rows)
    expect_identical(p$table$header_rows, 2L)
  }
})

test_that("ordinary groups, prose and named statistics never inherit a p label", {
  header <- c(
    "Age group", "Education group", "Model / Age group", "Model / Education group",
    "P-value / OR", "P-value / F", "P-value / 95% CI", "P-value / 1", "P-value / -",
    "P-value / Age group", "Other test P-value / Education group",
    "Difference in p-values / Age group", "Difference in p-values / Education group",
    "w- value", "valor pre", "Mean valor p", "p- value", "valor\u00a0P", "F"
  )
  p <- header_paper(list(header, c(rep(".65", 16L), ".12", ".21", "p = .38")), 1L)
  expect_equal(extract_p_values(p)$p_value, c(.12, .21, .38))
  cells <- .table_tests(p)[[1L]]$components
  expect_equal(vapply(Filter(function(x) x$family == "p", cells), "[[", "", "name"),
               header[17:18])
})

test_that("group columns share the complete parent and respect boundaries", {
  header <- c("A / P-values / Group 1", "A / P-values / Group 2", "A / P-values / Group 3",
              "A / P-values / F", "A / P-values / Group 4", "B / P-values / Group 5", "",
              "P-value / Control group", "P-value / Control group")
  p <- header_paper(list(header, c(".2", ".3", ".4", ".5", ".6", ".7", ".8", ".9", ".1")), 1L)
  expect_equal(extract_p_values(p)$p_value, c(.2, .3, .4))
  cells <- .table_tests(p)[[1L]]$components
  expect_equal(vapply(cells, "[[", "", "name"), header[1:4])
  expect_equal(vapply(cells, "[[", "", "family"), c("p", "p", "p", "F"))
})

test_that("fallback header depth follows each paper even when identifiers repeat", {
  combined <- list(c("Item", "Model / p"), c("a", ".13"), c("b", ".29"))
  raw <- list(c("Item", "Model"), c("Item", "p"), c("a", ".48"))
  old <- header_paper(raw, 2L, version = "12.5")
  for (v in c("12.6", "12.10", "13", "13.0")) {
    recent <- header_paper(combined, 2L, version = v)
    recent$paper_id <- old$paper_id
    expect_equal(extract_p_values(list(old, recent))$p_value, c(.48, .13, .29))
    expect_length(.table_tests(recent), 2L)
  }
  html <- "<TABLE><THEAD><TR></TR><TR></TR></THEAD><TR></TR><TR></TR></TABLE>"
  expect_equal(extract_p_values(header_paper(combined, 2L, html, "12.0"))$p_value,
               c(.13, .29))
  expect_equal(extract_p_values(header_paper(raw, NA_integer_,
    "<table><thead><tr></tr><tr></tr></thead><tr></tr></table>"))$p_value, .48)
})

test_that("adjusted p columns stay distinct from estimates and notes", {
  header <- c("Model / Adj.p", "Adj.\u00a0P", "Adjusted P", "Adjusted p\u2011value",
              "p.adj", "Adj. odds ratio", "Adj. R\u00b2", "Adjusted coefficient",
              "Adjusted probability", "Threshold for Adj.p", "Adj.p for comparison",
              "FDR adjustment", "95% CI")
  p <- header_paper(list(header, c(".14", "<.01", ">.05", ".14", ".23", rep(".66", 8L))), 1L)
  values <- extract_p_values(p)
  expect_equal(values$p_value, c(.14, .01, .05, .14, .23))
  expect_equal(values$p_comp, c("=", "<", ">", "=", "="))
  cells <- .table_tests(p)[[1L]]$components
  expect_equal(vapply(Filter(function(x) x$family == "p", cells), "[[", "", "name"),
               header[1:5])
})

test_that("merged intervals require both labels and three separate values", {
  header <- c("A / 95% CI Adj.p", "B / CI Adjusted P", "C / 95% CI", "D / Odds ratio")
  rows <- list(header,
    c(".13\u2013.52 .74", "-2.52 \u2013 -1.60 < .01*", ".21\u2013.45 .81", ".24"),
    c(".50\u2013.36 .92", ".45 .88", ".12", ".17"),
    c(".21\u2013.47", ".22\u2013.77.82", "", ""),
    c(".25\u2013.81 2.24", ".21\u2013.72 .86 .37", "", ""),
    c(".26\u2013.73", "0.61", "", ""),
    c(".10\u2013.31 .74", ".20\u2013.71 >.05", "", ""))
  p <- header_paper(rows, 1L)
  values <- extract_p_values(p)
  expect_equal(values$p_value, c(.74, .01, .74, .05))
  expect_equal(values$p_comp, c("=", "<", "=", ">"))
  cells <- .table_tests(p)[[1L]]$components
  expect_equal(vapply(cells[1:6], "[[", "", "family"), rep(c("ci_lower", "ci_upper", "p"), 2L))
  expect_equal(vapply(cells[1:6], "[[", numeric(1), "value"), c(.13, .52, .74, -2.52, -1.60, .01))
  expect_equal(vapply(cells[c(3L, 6L)], "[[", "", "name"), header[1:2])
  expect_equal(cells[[6L]]$censored, "<")
  expect_identical(p$table$contents[[1L]], rows)
})

test_that("repeated panel headings keep duplicate values and row positions", {
  rows <- list(c("Effect", "A / F", "A / Adj.p", "B / F", "B / Adj.p"),
               c("X", ".31", ".43", ".52", ".43"),
               c("Panel 2", "C", "C", "D", "D"),
               c("Effect", "Adj.p", "F", "Adj.p", "F"),
               c("Y", ".43", ".34", ">.05", ".51"))
  p <- header_paper(rows, 1L)
  expect_equal(extract_p_values(p)$p_value, c(.43, .43, .43, .05))
  tests <- .table_tests(p)
  expect_equal(vapply(tests, "[[", numeric(1), "text_id"), c(-2000001, -2000004))
  cells <- tests[[2L]]$components
  expect_equal(vapply(cells, "[[", "", "name"), c("C / Adj.p", "C / F", "D / Adj.p", "D / F"))
  expect_equal(vapply(cells, "[[", "", "family"), c("p", "F", "p", "F"))
  expect_identical(p$table$contents[[1L]], rows)
})

test_that("partial and numeric panel headings cannot switch columns", {
  rows <- list(c("Effect", "A / F", "A / p", "B / F", "B / p"),
               c("X", ".31", ".43", ".52", ".43"),
               c("Note", "C", "C", "D", "D"),
               c("Reminder", "p", "F", "p", ""),
               c("Y", ".34", ".17", ".51", ".18"),
               c("Z", ".21", ".21", ".23", ".23"),
               c("Note", "p", "F", "p", "F"),
               c("W", ".24", ".19", ".56", ".29"))
  expect_equal(extract_p_values(header_paper(rows, 1L))$p_value,
               c(.43, .43, .17, .18, .21, .23, .19, .29))
})
