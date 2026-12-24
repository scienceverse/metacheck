# Tables with several header rows. Since export schema 12.7, bibr joins these
# rows in the first row of `contents`, and `header_rows` counts the rows they
# take in `html`; in older files it counts rows of `contents`.

header_paper <- function(rows, header_rows, version = "13.0", html = NA_character_) {
  p <- test_paper(c("Results.", "Table 2. Comparisons."))
  p$info$schema_version <- version
  p$table <- data.frame(table_id = 2L, section_id = 1L, text_id = 2L,
                        header_rows = header_rows, html = html, caption = "Comparisons")
  p$table$contents <- list(rows)
  p
}
header_joined <- list(c("Item", "Unadjusted / b", "Unadjusted / p", "Adjusted / b", "Adjusted / p"))
header_printed <- list(c("Item", "Unadjusted", "Unadjusted", "Adjusted", "Adjusted"),
                       c("Item", "b", "p", "b", "p"))
header_results <- list(c("A", "0.64", "<.001", "0.52", ".032"),
                       c("B", "0.22", ".150", "0.18", ".210"))

test_that("a joined header and a grid with every header row give the same cells", {
  for (p in list(header_paper(c(header_joined, header_results), 2L),
                 header_paper(c(header_printed, header_results), 2L, "12.6"))) {
    values <- extract_p_values(p)
    expect_equal(values$p_value, c(.001, .032, .15, .21))
    expect_equal(values$p_comp, c("<", "=", "=", "="))
    expect_equal(unique(values$place), "table_cell")

    tests <- .table_tests(p)
    expect_equal(vapply(tests, `[[`, numeric(1), "text_id"), c(-2000001, -2000002))
    for (row in tests) {
      expect_equal(vapply(row$components, `[[`, "", "family"), c("b", "p", "b", "p"))
      expect_equal(vapply(row$components, `[[`, "", "name"), header_joined[[1L]][-1L])
    }
  }
})

test_that("each paper of a list goes by its own schema version, also under the same id", {
  old <- header_paper(c(header_printed, header_results[1L]), 2L, "12.6")
  none <- test_paper("A paper without a table.")
  none["table"] <- list(NULL)
  for (version in c("12.7", "12.10", "13.0")) {
    new <- header_paper(c(header_joined, header_results), 2L, version)
    none$paper_id <- new$paper_id <- old$paper_id
    expect_equal(extract_p_values(list(old, none, new))$p_value,
                 c(.001, .032, .001, .032, .15, .21))
    expect_equal(extract_p_values(list(new, old))$p_value,
                 c(.001, .032, .15, .21, .001, .032))
  }
})

test_that("the columns below the title P-value hold p-values", {
  p <- header_paper(c(list(c("Item", "Cutting height / 1", "Cutting height / 2", "P-value / Cut", "P-value / Linear")),
                      list(c("Dry matter", "249.3", "238.4", "0.017", "<0.001"),
                           c("Protein", "89.6", "68.6", "0.405", "0.003"))), 2L)
  expect_equal(extract_p_values(p)$p_value, c(.017, .001, .405, .003))
  expect_equal(extract_p_values(p)$p_comp, c("=", "<", "=", "="))
  expect_length(.table_tests(p), 2L)
})

test_that("a joined header is one row, also when html has as many rows as contents", {
  # bibr reads a row whose <tr> the text recognition left out
  html <- paste0("<table><tr><td rowspan=\"2\">Item</td><td colspan=\"2\">Unadjusted</td>",
                 "<td colspan=\"2\">Adjusted</td></tr><tr><td>b</td><td>p</td><td>b</td><td>p</td></tr>",
                 "<tr><td>A</td><td>0.64</td><td>&lt;.001</td><td>0.52</td><td>.032</td></tr>",
                 "<td>B</td><td>0.22</td><td>.150</td><td>0.18</td><td>.210</td></tr></table>")
  p <- header_paper(c(header_joined, header_results), 2L, html = html)
  expect_equal(extract_p_values(p)$p_value, c(.001, .032, .15, .21))
  expect_length(.table_tests(p), 2L)
})

test_that("bibr's 12.6 example keeps its two header rows", {
  p <- read(test_path("fixtures", "bibr12", "publisher_xml_full_12_6.json"))
  table <- .table_split_header(p$table$contents[[1L]], .table_contents_depths(p))
  expect_equal(table$header, c("Group", "M / (SD)"))
  expect_equal(table$data, list(c("A", "3.1")))
})

# bibr's example export for programs that read its files, and what they should
# get from it: copies of valid/reader_contract.json and
# expected/reader_contract.json in bibr's tests/fixtures/schema_conformance
# (scienceverse/bibr#363)
test_that("bibr's example export gives the tables and p-values bibr expects", {
  p <- read(test_path("fixtures", "bibr12", "reader_contract.json"))
  expected <- jsonlite::read_json(test_path("fixtures", "bibr12", "reader_contract_expected.json"))
  expect_p_values <- function(found, wanted) {
    expect_equal(found$p_comp, vapply(wanted, `[[`, "", "comparison"))
    expect_equal(found$p_value, vapply(wanted, `[[`, numeric(1), "value"))
  }

  expect_equal(p$table$table_id, vapply(expected$tables, `[[`, integer(1), "table_id"))
  values <- extract_p_values(p)
  cells <- values[values$place == "table_cell", ]
  for (i in seq_along(expected$tables)) {
    wanted <- expected$tables[[i]]
    expect_p_values(cells[cells$text_id == p$table$text_id[[i]], ], wanted$p_values)
    table <- .table_split_header(p$table$contents[[i]], .table_contents_depths(p)[[i]])
    expect_equal(table$header, unlist(wanted$header))
    expect_length(table$data, wanted$data_rows)
  }
  expect_p_values(values[values$place != "table_cell", ], expected$text_p_values)
  # every row of these tables has a statistic
  expect_length(.table_tests(p), sum(vapply(expected$tables, `[[`, integer(1), "data_rows")))
})

# the p-values of a table with the column names "header"
cell_values <- function(header, ...) extract_p_values(header_paper(list(header, ...), 1L))

test_that("a p-value in a cell stands in the section and paragraph of the caption", {
  p <- header_paper(c(header_joined, header_results), 2L)
  found <- extract_p_values(p)
  caption <- p$text[p$text$text_id == 2, ]
  expect_equal(unique(found$paragraph_id), caption$paragraph_id)
  expect_equal(unique(found$section_id), caption$section_id)
  for (module in c("all_p_values", "stat_p_nonsig"))
    expect_true(any(grepl("Table 2. Comparisons.", module_run(p, module)$report, fixed = TRUE)))
})

test_that("a p-value in a cell is read as in the text", {
  cells <- c("0\u00b70079", "<0\u00b70001", "0,037", "1.2 \u00d7 10\u22125", "1.2 \u00d7 10\u207b\u2075", "10\u22124", "1.2E-05")
  found <- do.call(cell_values, c(list(c("Item", "p")), lapply(seq_along(cells), \(i) c(letters[i], cells[i]))))
  expect_equal(found$p_value, c(.0079, .0001, .037, 1.2e-5, 1.2e-5, 1e-4, 1.2e-5))
  expect_equal(nrow(cell_values(c("Item", "p"), c("a", "1,000"), c("b", "3-4"))), 0)
})

test_that("more names of a column of p-values are known", {
  for (name in c("P-value2 / Treat", "Holm-ad- justed P", "Raw P", "BLRTp", "BLRT p", "Model 1 p", "Fisher's exact p",
                 "Logistic model p", "p\uFFFEvalue"))
    expect_equal(cell_values(c("Item", "b", name), c("a", "1.2", ".04"))$p_value, .04, info = name)
  for (name in c("Soil P", "Macro-P", "Cp", "\u03b72 p", "R2 p", "Emotion u/p", "log10 p", "Partial eta p",
                 "Item difficulty p", "Grou p"))
    expect_equal(nrow(cell_values(c("Item", "b", name), c("a", "1.2", ".04"))), 0, info = name)
  # a column with a number that no p-value can be
  expect_equal(nrow(cell_values(c("Item", "Model 1 p"), c("a", ".04"), c("b", "3.1"))), 0)
  for (minus in c("-", "\u2212", "\u2013"))
    expect_equal(nrow(cell_values(c("Item", "Model 1 p"), c("a", ".04"), c("b", paste0(minus, ".31")))), 0, info = minus)
  # but not a power of ten, a decimal comma or the number of a heading
  expect_equal(cell_values(c("Item", "Model 1 p"), c("Study 2", "Study 2"), c("a", "0,037"), c("b", "10\u207b\u2075"))$p_value,
               c(.037, 1e-5))
})

test_that("a row of p-values is read", {
  header <- c("Item", "Cut 1", "Cut 2", "Cut 3")
  found <- cell_values(header, c("Mean", "3.1", "2.0", ".62"), c("P-value", ".92", "<.001", "0.41"))
  expect_equal(found$p_value, c(.92, .001, .41))
  expect_equal(found$p_comp, c("=", "<", "="))
  expect_equal(cell_values(header, c("", "p", ".02", ".03"))$p_value, c(.02, .03))
  expect_equal(cell_values(header, c("Anxiety", "Sig.", ".02", ".03"))$p_value, c(.02, .03))
  # phosphorus, and a row with a number that no p-value can be
  expect_equal(nrow(cell_values(header, c("P", ".92", ".80", ".41"))), 0)
  expect_equal(nrow(cell_values(header, c("p", ".92", "8.0", ".41"))), 0)
  expect_equal(cell_values(header, c("p", "0,92", "1.2 \u00d7 10\u207b\u2075", ".41"))$p_value, c(.92, 1.2e-5, .41))
  # a list of the parameters of a model
  expect_equal(nrow(cell_values(header, c("p", "Dropout rate", "0.3", "0.1"))), 0)
})

test_that("a cell over several columns or rows counts once", {
  note <- "Main effect of group: F(1, 20) = 5.1, p = .03"
  expect_equal(cell_values(c("Item", "b", "SE"), c(note, note, note), c("a", "1.2", "0.3"))$p_value, .03)
  expect_equal(cell_values(c("Item", "p", "Level"), c("Age", ".03", "low"), c("Age", ".03", "high"))$p_value, .03)
  # two results that are the same
  expect_equal(cell_values(c("Item", "p"), c("Age", ".03"), c("Sex", ".03"))$p_value, c(.03, .03))
  expect_equal(cell_values(c("Item", "A", "B"), c("Age", "p = .03", "p = .03"))$p_value, c(.03, .03))
})
