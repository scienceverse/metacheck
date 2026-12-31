# Tables in the OASIS (CALS) model in JATS files

Branch `jats_oasis_tables`, started 2026-12-31 from `dev` (0.6.2.24).

## What was and was not changed

| File | Change |
|---|---|
| `R/import-jats.R` | New `.jats_cals_tables()`, called at the start of `.jats_to_bibr12()` |
| `tests/testthat/test-import-jats.R` | One new test |
| `NEWS.md`, `DESCRIPTION` | Entry; version 0.6.2.27 (0.6.2.25 and 0.6.2.26 are used by other open branches) |
| `R/import-elsevier.R`, `R/import-wiley.R` | Not changed; their `.els_cals_to_xhtml()` is used |

## Preexisting bug fixed

Taylor & Francis writes tables as `oasis:table/oasis:tgroup/oasis:row/oasis:entry`. The JATS reader reads cells from `tr` and `td` only, so every table of such a file had a caption and no cells (Journal of Sports Sciences collection: 768 of 820 articles have tables, none had cells). Not introduced by one commit: the JATS reader never read this model.

## How

Each `tgroup` inside a `table-wrap` is written out, its element prefixes are removed, the document's namespaces are declared on it (so `xlink:href` in a cell stays readable), it is made an XHTML table by `.els_cals_to_xhtml()` (already used for Elsevier and Wiley), and put back in place of the `tgroup`. A file without such a table is not changed.
