# Tables inside R objects (#826, #843): change log

Branch `fix_rds_missing_package`, made from `origin/dev` at 0.6.0.32 (698349ce) on 2026-12-19; the version here is 0.6.0.33.

The task (Daniel, 2026-12-19): an `.rds` file whose object needs an R package that is not installed was passed over by data_check without a word (#826), and the RO-Crate listed it as if it had been read (#843). Installing every package is not possible, but for many objects the place of the data inside them can be found, so a rule was made that finds the tables inside an R object.

## Preexisting faults fixed

1. **data_check said nothing about an `.rds` that holds anything but a data frame** (`.data_read_head_impl`, rds branch, `R/data-read.R`). `readRDS()` gave an object, `is.data.frame()` was FALSE (or stopped, for an object of a package that is not installed, after printing "Loading required namespace ... Failed with error"), and the file gave no table, no finding and no reason. #826.
2. **The RO-Crate listed such a file without `metacheck:notRead`** (#843), because data_check set no `not_read_reason` for it.
3. **`FAIR_repo()` stopped on an `.rds` whose object needs a package that is not installed** (`.FAIR_repo_r_data_kind()`, `R/fair-repo.R`; commit d1e2a8e9, Daniel Lakens, 2026-10-30): `inherits()`, `is.list()` and `is.data.frame()` stop on such an object. Found while testing this change.

## The rule

- R's basic functions `typeof()`, `attr()`, `attributes()`, `.subset2()` and `attributes(y) <- NULL` run no code of the object's class, so they work without its package. An object of a formal (S4) class keeps its slots as attributes; a list keeps its elements. `.r_object_tables()` goes through an object with these only.
- A table is a list with row names and names (a data frame, also an S4 class built on one), or a matrix of numbers, text or logical values.
- A fitted model (a class of the list of model classes, or an object with a model call) is recorded but not searched. Why: its table holds only the model's variables, often changed, and the existing tests say that a file holding only a model is not reusable data (data_check advises sharing the data).
- Environments, functions and calls are left out; the search stops after 10,000 parts or 8 levels.
- Order: a data frame before a matrix; one the file holds itself before one inside another object; then the most cells (as decision DC-8 for workspaces, commit a8f3b997); then by place.
- What was found travels to data_check through the per-file facts (`.file_facts_put(path, "r_object", ...)`), also from the separate reading process.
- An `.RData` workspace is searched the same way in its separate process; the two functions are written into the script there, because metacheck is not loaded in it.

## What was and was not changed

| Part | Changed? | What |
|---|---|---|
| `R/data-read.R` | yes | rds branch: warnings "namespace ... is not available" kept; `isS4()` before `is.data.frame()`; new `.r_object_tables()`, `.r_object_table()`, `.r_object_info()`, `.rds_object_table()`; `.read_rdata_isolated()` uses the same search and returns what it found |
| `R/data_validate_helpers.R` | yes | new `.dv_r_object_findings()`, `.dv_r_object_summary_text()`, `.r_object_not_read()` and text helpers |
| `inst/modules/data_check.R` | yes | records R files, two new findings ("Table inside an R object", "File needs an R package"), report section, yellow light, summary sentence, `not_read_reason` |
| `R/fair-repo.R` | yes | `.FAIR_repo_r_data_kind()` uses `.r_object_tables()` |
| `R/repo-file-metadata.R` | no | `metacheck:notRead` already came from `not_read_reason` |
| Lisa's core files | no | |

## Tests

- `test-data-read.R`: four new tests (object of a missing package with a table in a slot, and without one; list, matrix and model; ranking, limits and models of `.r_object_tables()`; workspace).
- `test-data-checks.R`: one new test of data_check on four files.
- `test-fair-repo.R`: one new test of `.FAIR_repo_r_data_kind()`.
- Fault found by the existing test of item 8a (Lakens/tue_datamanager_check#4): `NROW()` of a column of a class whose package is not installed stops, so the workspace case gave no table. `.r_object_table()` now counts such a column's rows from what is stored.
- 2026-12-19, laptop TUE051134: data-read, fair-repo, data-checks, similar-files, repo-file-metadata, psychds, data-manifest, data-validate-helpers, module-repo_check, module-reproducibility_check, metadata-cache, app-report, report-checklist: no failures. data-checks needed `options(metacheck.memory_reserve_gb = 1)`, because the laptop had 4.8 GB of 31.6 GB free and the memory guard stopped an .xls test that this change does not touch.
- 2026-12-19, laptop TUE051134, whole suite (with the 1 GB reserve): 164 files, 2,953 tests, 1 failure, in a test of the default memory reserve that the 1 GB setting itself changes; that file passes without the setting (18 tests, no failures).
- 2026-12-19, real files from github.com/mskelly7/SARS2_Challenge (medRxiv 2026.11.16.26368138v1), phyloseq and mixOmics not installed: the two phyloseq files give their sample table from `@sam_data` (33 and 37 columns), where before they gave nothing; the two mixOmics model files and a list of gene names get the workspace sentence.

## Not done

- The RO-Crate does not say where inside the object the table was read (a possible later key).
