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
