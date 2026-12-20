# Checks of large deposits stopped by the server's time limit: change log

Branch `fix_preprint_crashes`, made from `origin/dev` at 0.6.0.28 (f851bc90) on 2026-12-18. `dev` with pull request 895 (the per-module `llm` argument, 0.6.0.29) was merged into it on 2026-12-19; the version here is 0.6.0.30.

The task: fix the crashes named in the open issues of the seven preprint report sites (`Lakens/{psyarxiv,medrxiv,socarxiv,edarxiv,ecoevorxiv,metaarxiv,sportrxiv}_metacheck`). Nearly all of them are one kind: "The job took longer than 70 minutes and was stopped" (metacheck issues #839, #890, #828).

## Preexisting faults fixed

Each was found by running the checks on the real repository of a stopped preprint with a timing record (Rprof) per check.

1. **`.repo_budget()` worked out the place on disk of every chosen file of a repository in every call of `download_repo_files()`** (`R/repo-download.R`; the budget is from #699, Daniel Lakens, 2026-11). For github.com/JClingo/decanalization (10,726 files, preprint y4x29) one call took 29 to 37 seconds. data_check downloads a sample of each group of similar files with a call of its own (#864), so its sampling step alone ran for more than 40 minutes. Now: the places are kept for the run (`.budget_place()`), the sizes of all chosen files are asked of the disk in one question, and the budget is not worked out at all when every file asked for is already on disk. One call for files on disk: 0.3 seconds.
2. **data_check counted the bytes of the repository's whole download folder again after unpacking each archive** (`inst/modules/data_check.R`, two places; #699). With 9,072 `.json.gz` files beside 7,000 others (y4x29) that was 83% of the check's time after fault 1 was fixed. Now: what the unpacking adds is counted in the archive's own folder (`.archive_dest()`).
3. **`.code_score_statements()` read every code file statement by statement with all questions asked one statement at a time, and read identical copies again** (`R/scale-evidence.R`; scale evidence, Daniel Lakens, 2026-12). osf.io/as2tq (preprint r8swx, stopped on 2026-12-18 in "Codebook Check (step 15 of 17)") holds a generated experiment script of 1.6 MB (32,086 lines) in 24 folders; one copy took 45 seconds, and codebook_check asked for the statements twice. Now: one copy takes 6 seconds with an identical result (`identical()` on the stored result before and after), copies are read once (`.same_file_before()`), and each file is read once per run (`.session_file_memo()`).
4. **codebook_check and scale_check searched the whole text of all code for every column of every candidate scale** (`.scale_candidate_properties()` in `R/scale-candidates.R`; Daniel Lakens, 2026-12). After fault 3 was fixed this was 96% of codebook_check's time on osf.io/as2tq. Now: the names the code uses are collected once (`.code_name_index()`) and looked up (`.code_uses_name()`); a name with other characters than letters, digits, `_` and `.` is still searched for as before. Same answers on the 2,149 names of that deposit. Copies of a code file are also read once here.
5. **A GitHub or GitLab repository of which hundreds of files were wanted was fetched one request per file when the archive held much else** (`few_wanted()` in `download_repo_files()`, #675/#679). 7,243 files of a repository of 700 MB were not fetched in 70 minutes (#890). Now: more than 500 wanted files take the archive (still refused above twice the budget).

## New limits on time

Thousands of small files fit any budget in bytes. Two limits on time were added, so that a check goes on with what it has and says what was left out:

- `options(metacheck.max_download_time = 15)` (minutes; `Inf` for none): the time the requests for the files of one repository may take within one run, shared by the checks of the run (`.download_time_limit()`, `.download_clock()`). Files not fetched by then are left out with a reason (`limit_refused`, one message per repository in `gated`), as files over the byte budget are; they are not recorded as failed downloads. `.zip_fetch_members()` has a `deadline` for members fetched by byte range.
- The members of a zip fetched by byte range are asked for in order of use as well (`priority` argument of `.zip_fetch_members()`): the byte ranges are put in order inside one call. A first design with one call per kind of file was dropped, because it stopped neighbouring members from sharing a request: the code check of osf.io/as2tq took 15.8 minutes with it and 3.8 without.
- `.code_score_statements()` reads at most 20 MB of code in all (`max_total`), the smallest files first when there is more, because a megabyte of generated code takes 4 seconds.
- With more than 100 files to fetch one by one, code, readmes and codebooks are asked for first, then tables of data, then the rest (`.download_priority()`), and files that hosts allow several at once are fetched in groups of 50 so the time can be looked at between groups.
- `options(metacheck.max_read_time = 15)` (minutes; `Inf` for none): the time data_check may spend reading the data files of one paper. Files not read by then get `structure$not_read_reason` and one sentence in the report.

## What was and was not changed

| Part | Changed? | What |
|---|---|---|
| `R/repo-download.R` | yes | time limit, fetch order, archive rule for more than 500 files, `.budget_place()`, budget worked out only when a file is missing |
| `R/zip-peek.R` | yes, small | `deadline` and `priority` arguments of `.zip_fetch_members()` |
| `R/scale-candidates.R` | yes | `.code_name_index()`, `.code_uses_name()`; `parts_of()` leaves out copies of code files |
| `inst/modules/data_check.R` | yes | reading time limit; bytes added by unpacking counted in the archive's folder |
| `R/scale-evidence.R` | yes | faster `.code_statements_of()` and `.code_score_statements()` with identical results; `.same_file_before()`; `.code_file_statements()` kept per run |
| `R/module.R`, `R/paper.R`, `R/report.R`, `R/session.R` (Lisa's files) | no | the run's memory (`.mc_session_env$current`) is used as it is |
| `filetype()`, `data_classify_files()` | no | classifying one file name takes 8 milliseconds; a faster `filetype()` was tried (same results on 11,707 names) and left out, as it saves little |
| reproducibility_check | no | see below |
| SURF server (`surf-research-cloud`), the site scripts | no | other repositories |

## Notes

- `R/scale-evidence.R`: pull request 895 added a guard for a notebook without code cells (#891) in the loop that this branch moved into `.code_file_statements()`. In the merge this branch's version was kept; it has the same guard, and the test of #891 passes.
- reproducibility_check was not changed: it already keeps a clock time for the whole run (`total_timeout`, which the server sets to its job limit less 10 minutes) and cuts each script's time to what is left. The stops "in Reproducibility Check (step 16 of 16)" in the issues are from 7 to 11 December, before that was in place. Checked on preprint 8qrht_v2 (github.com/RealityBending/InteroceptionScale) with a job limit of 40 minutes: the whole run took 17.7 minutes and ended 12 minutes before the code deadline.
- The crash of preprint vbkfg_v1 ("Can't convert `haven_labelled` to character") is metacheck #883, already fixed in dev; verified with the real file, no new code.

## Measurements (one laptop, 2026-12-19; repo_check, code_check, data_check, codebook_check and scale_check as the server runs them)

| Repository (preprint) | Before | After |
|---|---|---|
| github.com/JClingo/decanalization, 10,726 files (y4x29) | data_check not finished after 40 minutes | 19.6 minutes in all (measured before faults 3 and 4 were fixed) |
| osf.io/as2tq, 11,531 files (r8swx) | codebook_check not finished after 67 minutes | 16.5 minutes in all: code_check 3.8, data_check 5.8, codebook_check 6.2 |
| osf.io/vd2jm, 49,675 files in zips (t4uf3) | 87 minutes of byte-range requests on the server | 21.3 minutes in all; downloading stopped at the 15-minute limit with 16,113 files left out and named in the report |

## Not faults of metacheck (not changed)

GROBID not running on the server (PsyArXiv issue 27), a PDF without text (SocArXiv 2), HTTP 403 from medRxiv (medRxiv 16), OSF or GitLab not answering (PsyArXiv 28), a result file over 100 MB that GitHub refuses (PsyArXiv 30, the site's script).

## A test of dev that failed before this work

`test-module-code_check.R`, "parse errors": code_check's table has the column `group_by_repo` since 0.6.0.12 (commit 6f6120bc, Lukas Wallrich, 2026-12-12), and the test's expected table did not. The column was added to the expected table.
