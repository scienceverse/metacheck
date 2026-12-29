# RegCheck: current version

Branch `fix_regcheck`, made from `origin/dev` (0.6.2.18, d99c3138).

## What was and was not changed

| File | Change |
|---|---|
| `inst/regcheck/backend/` | Replaced by RegCheck's own files, commit e1c7ec28 (4 December 2026), byte for byte |
| `inst/regcheck/local_server.py` | New: the local server, with the addresses of the public one |
| `inst/regcheck/Dockerfile`, `docker-compose.yml`, `requirements.txt` | Adapted; the server can only be reached from the computer itself |
| `data-raw/regcheck.R` | New: copies RegCheck's files |
| `R/db-regcheck.R` | `regcheck_compare()` uses `/api/v1/compare`, `/status` and `/reports`; `.regcheck_sanitize()` and `.regcheck_submit_multipart()` removed (RegCheck reads all characters now) |
| `R/regcheck-local.R` | Checks the models in Ollama; `embedding_model`; `OLLAMA_BASE_URL`; log file; Python version |
| `R/mod-prereg_check.R` | New: `.regcheck_paper_text()` |
| `inst/modules/reg_check.R` | `dimension_set`; failed judgements; RegCheck's warnings |
| `prereg_check` | Not changed |

## Preexisting bugs fixed

- The local server read the text of the paper from the code of a PDF file (since 14 June 2026, 02265a4f).
- `regcheck_start_local()` passed `REGCHECK_API_TOKEN` twice; on Windows the server got the user's own key and refused metacheck's token.
- When the model failed on every dimension, `reg_check` reported zero deviations.
- The local server wrote its messages to a pipe that was never read.

## Tests with real models (29 December 2026)

- Invented texts, 9 dimensions: public server ("openai", gpt-6.1-terra) 38 and 44 s, about $0.05; gpt-oss:120b-capped on SURF 54 s. Both found the planted deviation in the sample size. SURF also called two details that the registration does not mention deviations (data source, inclusion criteria).
- One Collabra article (50,000 characters) with its OSF registration (64,000 characters), on SURF only: 373 s, 29 calls, 23,000 tokens per question on average. Checked by hand: the different outlier rule (1.5 against 3 times the interquartile range), and the Bonferroni correction and hierarchical regressions missing from the paper, are correct.
- No validation of the judgements on a set of papers was done.
