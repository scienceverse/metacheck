# sample_size as text and as a number (#889): change log

Branch `fix_889_sample_size`, made from `origin/dev` at 0.6.0.33 (7e7620ef) on 2026-12-19; the version here is 0.6.0.34.

## The problem

`sample_size` was the answer as text for OSF and AsPredicted registrations ("Our target sample size is 24 teams with 3 team members each (N = 72).") and a whole number for the other registries (ClinicalTrials.gov, ISRCTN, DRKS, EudraCT, CTIS, AEA, PreclinicalTrials.eu, ICTRP). `dplyr::bind_rows()` stops on such tables, and anyone using the field had to know the source first.

## What was changed

| Part | Changed? | What |
|---|---|---|
| `R/mod-prereg_check.R` | yes | new `.prereg_sample_count()` (the snapshot script's rule: digits only, or groups of three with a comma, full stop or space, up to 7 digits) and `.prereg_split_sample_size()`; `osf_prereg_extract()` (also the van 't Veer extractor) and `ap_schema()` give `sample_size_text` and `sample_size`; `prereg_schema` lists both |
| `inst/modules/prereg_check.R` | yes | after the rows are combined as text, `sample_size` is made a number again from `sample_size_text`; the report's sample size table shows `sample_size_text`; one sentence of documentation |
| `R/fair-repo-metadata.R` | yes | `targetSampleSize` from `sample_size_text`, or `sample_size` in a result made before this change |
| `data-raw/osf_snapshot.R` | yes | no longer moves `sample_size` to `sample_size_text` itself (the extractor does); its `sample_count()` calls `.prereg_sample_count()` |
| `data-raw/prereg_registry_fields.R`, `inst/extdata/prereg_registry_fields.tsv` | yes | a `sample_size_text` row (character, same item) for PreclinicalTrials.eu and ICTRP |
| `R/prereg-readers.R`, `R/prereg-ictrp.R` | no | pull request #900 rewrites them; the fields table is enough |
| Lisa's core files | no | |

## Decisions

- For ICTRP and PreclinicalTrials.eu `sample_size` stays the first number of the answer: those registries give the target size in an item meant for a number, and the answer beside it now shows when the first number is wrong. For OSF and AsPredicted the question is open, so only a whole-number answer gives a number.
- The number is made in two places for one reason: the module turns every field into text when it combines registrations (`collapse_field`), so the number is made again from `sample_size_text` afterwards.

## Tests

- `test-module-prereg.R`: four tests changed to the two fields; one new test (the rule, the split, the van 't Veer extractor, a table of four AsPredicted answers combined with a registry's table, the report).
- `test-prereg-osf-snapshot.R`: one expectation changed.
- 2026-12-19, laptop TUE051134: prereg (97 tests), module-prereg, prereg-osf-snapshot, fair-repo, module-reg_check, archive-aspredicted, archive-osf, report-checklist, app-report: no failures.

## Not done

- scienceverse/snapshots: `sample_size_text` in the columns all registries share (`registries/publish.R`) and in the README; ICTRP's answer kept there beside its number.
- The manual's prereg_check chapter shows `sample_size` in three examples; they should show `sample_size_text`.
