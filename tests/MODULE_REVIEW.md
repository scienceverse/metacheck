# How the pending changes affect R checks

**21 December 2026 · Development review.** Keep the table changes out of a
release until the team has resolved cell identity, header depth and evidence
for matching. A single number can currently satisfy two reported results.
The replay also found a change from no assessment to a red precision flag.

## From the input to a module decision

| Change | Affected checks | What the change can do |
|---|---|---|
| [Header depth and table extraction](../R/text-extractors.R) | [all_p_values](../inst/modules/all_p_values.R), [stat_p_exact](../inst/modules/stat_p_exact.R), [stat_p_nonsig](../inst/modules/stat_p_nonsig.R) | R can retain the first data row when the grid already combines several header rows. New headings turn bare numbers into p-values. Cell results point to a caption. An adjusted column can lose its name in `p_name`, so the rule for named corrections can behave differently from prose. |
| [Table test construction](../R/match-table.R) | [match_reported_output](../R/match-reported.R) with tables enabled and [reproducibility_check](../inst/modules/reproducibility_check.R) | The same depth decision can change every statistic in a row. A combined cell can add two confidence limits and a p-value. Typed components retain the printed p heading in `name`, but share family `p`. A row can contain several analyses. The report counts full and partial matches. |
| [Data source](../R/data-source.R) | [ethics_check](../inst/modules/ethics_check.R) | Evidence of results includes `p_n > 0`, using a prior `stat_p_exact` table when available. In a sparse synthetic paper with one adjusted p-value the indicator went from `na` to yellow and the data source became uncertain. |
| [Prefix search](../R/mod-codebook_check.R) | [codebook_check](../inst/modules/codebook_check.R) | Prefix groups still form. Only preparation of the model prompt moved behind the discovery switch and request limit. Parsing, column matching and naming scales have separate paths. |
| [Server configuration](../inst/plumber/utils/helpers.R) | [power](../R/mod-power.R), codebook and other enabled model paths | An explicit local model can now enable calls at startup without a cloud key. The rules, classification labels and completeness criteria for power have no change in this patch. Model availability, errors and fallback can change what a user sees. |

## Development replay

The same 51 papers were read as Bibr dev exports and publisher XML in
isolated builds of R Metacheck `163b0a4f`. Only the two table files were
patched. Bibr was fixed at `68a1c9e9` with schema 13.0. Generation was off.
The first patch changed effective header depth and recognition of shared,
translated and hyphenated p labels. The second added adjusted headings,
combined cells and repeated panels. Totals include 20 pilot, 12 replication,
16 stratified and three XML-targeted papers. Selection and prior inspection
limit these results to development.

| R output over 51 papers | Bibr base → first → current | Publisher XML base → first → current |
|---|---:|---:|
| Table rows in each of `all_p_values` and `stat_p_exact` | 230 → 556 → 616 | 523 → 612 → 672 |
| Table rows retained by `stat_p_nonsig` | 110 → 248 → 302 | 214 → 251 → 305 |
| Papers with a yellow `stat_p_nonsig` result, all locations | 23 → 29 → 29 | 29 → 30 → 30 |
| Candidate table tests for matching | 686 → 988 → 998 | 880 → 898 → 908 |

On Bibr, the first patch moved two `all_p_values` results from `na` to
info. For `stat_p_exact`, one went from `na` to green and one to red.
The five additional imprecision flags came from one table with five printed
`> .99` values inspected by an assistant. Zero and impossible counts
were unchanged. Six `stat_p_nonsig` results moved from `na` to yellow.
On XML, only one nonsignificance indicator changed. The second patch added
60 p rows and 54 nonsignificance candidates, all in one previously inspected
paper, with no further changes in these indicators. A yellow result invites
review. The screen can retain bounds such as `p < .10` and `p > .01` that
leave the side of .05 unresolved.

There were no measured changes to the data source, need for approval,
approval result or ethics indicator, alone or after `stat_p_exact`. The
typed table inputs for matching changed in 22 of 51 Bibr papers, including
changes outside the p family. We did not match real analysis outputs.
None of these counts establishes accuracy or reproduces older validation
percentages for the modified readers.

## Run the two-cell example

With a checkout installed locally, run in a fresh R session.

```r
suppressPackageStartupMessages(library(metacheck))
llm_use(FALSE)
p <- test_paper(c("Results.", "Table 2. Comparisons."))
p$info$schema_version <- "13.0"
p$table <- data.frame(table_id = 2L, section_id = 1L, text_id = 2L,
                      header_rows = 1L, html = NA_character_, caption = "Comparisons")
p$table$contents <- list(list(c("Outcome", "p", "Adj.p"),
                              c("Result", ".237", ".237")))
out <- data.frame(test_id = "a", statistic = "p", value = "0.237")
m <- match_reported_output(p, out, include_tables = TRUE)
print(m[, c("reported", "n_matched", "confidence")])
```

The base returns one component. The proposed version reports
`n_matched = 2` and `confidence = "full"`. One unqualified output cannot
demonstrate both the raw and adjusted result. A second example pools F 2.718
and adjusted p .432 in group A with F 1.789 and adjusted p .237 in group B.
One output site with F 2.718 and p .237 earns a partial match across groups.
Require a common analysis and preserve the distinction between two printed
cells and one cell spanning two rows.

## What to add to the existing tests

Start from [the table fixtures](testthat/test-table-p-headers.R). The
following review probes expose cases outside their coverage.

- Count physical cells. In a development table with 15 printed p entries
  spanning two rows each, both engines returned 30 XML entries and 20 Bibr
  entries. All 15 were below .05. Count real repeated values separately.
- A raw 12.0 grid with two header rows, one data row and an extra HTML
  `tfoot` absent from the grid loses a previously detected .04 in R.
  The row count alone cannot identify a folded header.
- With two groups whose columns switch from F then `Adj.p` to `Adj.p`
  then F, a trailing nonbreaking space in the first repeated `Adj.p`
  made R keep old positions. It returned .64 and .73 instead of .12 and
  .28. The same whitespace between an interval and the p-value can lose
  the latter. Verify nonbreaking spaces under different locales.
- Test partial labels, changed statistics, repeated combined headings,
  group headings that now refer to means, and p-values in keys. Both
  checkers can apply stale labels or drop results. Negative numbers in a
  p column can reach the Python impossible-value check while R misses them.

Two further examples predate the proposed changes. Both engines can read
`η² p = .06` in a table cell as a p-value. That string could be a damaged
rendering of partial eta squared. With two blank numeric headings and a
caption naming correlations, R builds a test with two correlations and
Python builds none. Include these controls when assessing broader changes.

## Model and performance limits

[The prefix test](testthat/test-module-codebook_check.R) protects grouping
when discovery is disabled. A prior isolated experiment on 41 synthetic
previews reduced manuscript searches from 82 to zero with the same groups
and zero model calls. Discovery is disabled by `.scale_llm_find()`.
Before enabling it, compare prompts, group membership, file names and
behavior at the request limit. Profile the full model-off deposit in
[issue 908](https://github.com/scienceverse/metacheck/issues/908) before
claiming a runtime improvement there.

Use [the Plumber precautions](../inst/plumber/README.md#llm-configuration)
and [helper tests](testthat/test-plumber-helpers.R). Check the resolved
endpoint and model and isolate the cache. With a dummy Gemini key a
malformed `ollama/` setting still enabled calls. Clearing the environment
in a running process left the previous model active. A zero request limit
left the previous positive limit in place. The 2B setup example checks
connectivity. In a separate Python pilot neither schema recovered all
expected fields on any of five positive probes with that model. A release
case needs measured R behavior, including failed and skipped calls, and
independent reference labels on unseen papers.
