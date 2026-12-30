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

## Validation (29 and 30 December 2026)

RegCheck ran on 50 papers, each with one structured registration made before data collection (no Registered Reports), with gpt-oss:120b-capped on SURF: 450 judgements, of which one gave no answer. The judgements on the first 10 papers (90) were compared with the paper and the registration by Claude (an AI model), not by a person.

- With the settings metacheck sends now, 48 of 90 judgements were correct. Of the 26 real deviations 21 were found; of the 8 substantial ones 3. A deviation was reported for 31 of the 64 topics without a real one.
- Of the 42 errors, 14 came from comparing the registration with a study in the paper that was not the registered one.
- Test of other settings on the same 10 papers, run twice: the registered study named, high reasoning effort, every topic asked separately. Correct: 50 and 52 of 90; real deviations found 25 and 24 of 26; substantial ones 8 and 7 of 8; wrongly reported 26 and 26 of 64. The two runs gave the same judgement for 64 of 90.
- Limits: 10 papers, no person checked the grades, Claude saw the output of the current settings while grading, and the settings were changed together.

So a reported deviation is a passage to read, not a finding.

## Not done

- The better settings are not built in. metacheck always sends `multiple_experiments = "no"` and `append_previous_output = "yes"`, and has no argument to name the registered study.
- The `reasoning_effort` metacheck sends does not reach a model on SURF; RegCheck reads `GPUSTACK_REASONING_EFFORT` for that.
