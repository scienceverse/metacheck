# Tables as searchable text

Branch `table_tests`, made from `origin/dev` (0.6.2.15, 0699ce69).

## What was and was not changed

| File | Change |
|---|---|
| `R/table-text.R` | New: `.table_cells()` (one row per cell, with the heading of its column and the kind of statistic it names), `.table_cell_text()`, `.table_lines()` (one line of text per table row), `.is_table_line()` |
| `R/text_search.R` | `text_search(tables = TRUE)`: the rows of the tables are searched as lines of text; new columns `place` and `table_id` in the result |
| `R/text-extractors.R` | `extract_eq(tables = TRUE)`; `extract_p_values()` searches the text without the table rows and reads the cells with `.p_table_cells()`, which is now built on `.table_cells()` |
| `R/extract-tests.R` | `extract_tests(tables = TRUE)`: the tests in table rows are added to those of the text |
| `R/match-reported.R` | `match_reported_output()`: a table row is matched once, as `extract_tests()` or as `.table_tests()` read it |
| `R/text_expand.R` | A table row is expanded to its table |
| `inst/modules/stat_effect_size.R`, `inst/modules/stat_check.R` | Only the description: both now read tests in tables, through `text_search()` |
| `tests/testthat/test-table-text.R` | New tests |
| `NEWS.md`, `DESCRIPTION` | News line, 0.6.2.16 |
| `.table_tests()` (`R/match-table.R`) | Not changed |
| The p-values that `extract_p_values()` returns | Not changed (the same 52,152 in 1,843 articles of Psychological Science) |
| The validation texts of the modules | Not changed: they describe results without tables |

## Decisions

- With Daniel (29 December 2026): one general solution for all checks. Every check searches the paper through `text_search()`, so the table rows are added there.
- With Daniel: tables are searched by default, for every check. The validation of each check has to be repeated.
- With Daniel: b or β in the same row counts as the effect size of a test in that row.
- A table row is one line of text. A cell that holds one value, below a heading that names a statistic (`.table_header_family()`), is written as in a sentence ("β = 0.29", "p < .001"); every other cell as it stands. The cells are joined with ", ".
- A table row has `text_id` 1,000,000,000 + table_id * 10,000 + row and the same number as `paragraph_id` (a row is a paragraph of its own; the whole table as one paragraph was tried first, and a search that returns paragraphs then returned whole tables). Numbers below zero, as `.table_tests()` uses, were tried first: 16 places sort a result by `text_id`, which put the table rows before the text and in reverse order.
- `extract_p_values()` keeps its own reading of the cells (each p-value at the line of the table's caption, `place` "table_cell"), so that its results stay as they were validated and no p-value is listed twice.

## Measured

- Psychological Science, 1,843 articles read from the publisher's XML: 32,428 table rows in 1,076 articles. `stat_effect_size`: 19,032 tests without tables, 22,035 with (3,003 in the tables of 162 articles, of which 1,585 are t values without degrees of freedom, from a column headed "t").
- The same articles read from the PDFs (GROBID 0.9.1): 24,911 table rows in 939 articles. `stat_effect_size`: 19,237 without tables, 21,029 with (1,792 in the tables of 125 articles).
- A test in a table whose same test also stands in the text of the article: 102 (XML), 80 (PDF).

## Open

- Degrees of freedom in their own column or row are not joined to the test ("t = 0.70, df = 262.99").
- `.table_tests()` still reads the cells in its own way; it takes group headings for statistics and leaves degrees of freedom of another row as a test of their own.
- The sentence-based checks now read table rows too. Tables in reviews list other studies' registrations, ethics approvals and funding.

## Found by the full test run

- `all_urls` with `use_bibr = TRUE` listed a link in a table cell twice: once from `paper$url` (at the caption of the table) and once from the row of the table that `text_search()` now reads. `.all_urls_merge()` now compares a URL found in a table row with the stored links of that table (`R/mod-all_urls.R`), and keeps one row, moved to the table row; a link whose URL is not written in a cell stays at the caption.
- `test-perf-work-counts.R` counted two readings of the paper's tables for one search; with table rows there are five, whatever the number of patterns. The test now allows five.

## Repairs after a critical reading of the change

- A test statistic headed in words ("t-value", "F ratio", "Z score", "Chi-square") was written with those words, and the functions that read statistics did not read it. It is now written with its symbol (`.table_stat_symbol`: t, F, z, r, χ2).
- A heading with degrees of freedom ("t(48)", "F(1, 30)"; 131 distinct headings in the 1,843 Psychological Science articles) was no statistic for `.table_header_family()`. `.table_heading_family()` in `R/table-text.R` reads it, and the cell is written "t(48) = 5.25".
- A table row is a paragraph of its own (see above).
- `.table_header_family()` (`R/stat_helpers.R`) called `.stat_family()` once per heading; it now passes all headings in one call, and `.table_cells()` classifies each distinct heading once. Result identical for the 10,015 distinct headings of the 1,843 articles; reading their tables takes 5.5 s instead of 15.8 s. `extract_p_values()` still gives the same 52,152 values.

## Split tables

Counted first on all 27 collections read from XML (39,799 articles, 1,293,700 table rows; 93,886 rows with a t or F value): the degrees of freedom stand in a cell of their own in the row in 20,625 rows, in the heading in 4,918, in the caption or note in 3,514, on another row in 269, and nowhere in the table in 60,181.

- `.table_join_df()` (`R/table-text.R`): degrees of freedom in a cell of their own are joined to the test of their row ("t(262.99) = 0.70"), and their cell is left out of the line. A t or chi-squared test takes one value; an F test two: a pair in one cell ("1, 30"), two cells, or one cell and the value of the "Error" / "Residuals" / "Within" row below it. Several tests in a row are joined when there is one cell for each. Every other row is left as it was.
- A value with its degrees of freedom in brackets ("5.25 (48)") is read below a heading that says so ("t (df)").
- A heading across the table, stored in every cell of its row, is written once (52,328 rows in 8,448 articles).
- A cell may carry Elsevier's star (U+204E), and a raised dot between two digits is a decimal point. Both also hold for the p-values `extract_p_values()` reads from cells.
- Headings now read as their statistic (`R/stato-map.R`, `.stat_family()`): OR, aOR, z-value, z score, Wald z, "r 2", Est., Coeff., ß for beta, Δdf, and a typeset apostrophe ("Cohen’s d"). These names are shared with the reproducibility check, which reads the same list.
- Not built: degrees of freedom in a sentence of the caption; rows whose tests and p-values are not in the order test, p, test, p (904 rows in 71 articles); bare "Wald" (a z or a chi-squared); HR (no family for it).
- After these repairs `stat_effect_size` lists 23,158 tests in the 1,843 Psychological Science articles (XML): 4,126 in the tables of 214 articles (3,272 t-tests, 854 F-tests). Before the repairs: 22,035, with 3,003 in the tables of 162 articles.
