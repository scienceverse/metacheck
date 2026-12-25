# Language model check in stat_p_nonsig

Branch `p_nonsig_llm`, made from `origin/dev` (0.6.1.30, 1076bb29).

## What was and was not changed

| File | Change |
|---|---|
| `R/mod-stat_p_nonsig.R` | New: the prompt, the input, the call, the verdict rules and the report table |
| `inst/modules/stat_p_nonsig.R` | Uses these when a language model is on; argument `seed`; documentation |
| `tests/testthat/test-module-stat_p_nonsig.R` | New |
| `NEWS.md`, `DESCRIPTION` | News line, 0.6.1.31 |
| Which p-values the module finds | Not changed |
| Result without a language model | Not changed, except one sentence of the report |

## Decisions

- The prompt and rules are version 5w of `Lakens/llm_p_ci_interpretation`, copied by a script. With the same answers for 2,273 sentences the verdicts, types and feedback are identical to the validated code (six comparisons).
- Labels "[significant]" and "[nonsignificant]" come from `extract_p_values()`. In the validation sentences they equal the earlier labels for all 4,021 labelled values; 84 values without a label (such as 1.93e-17) now have one.
- The earlier repair of sentences cut at "vs." is left out, because papers are now read without these cuts (#948): 4 of 1,212 sentences would still be joined.
- P-values in table cells are listed but not judged.
- The check of confidence intervals and of definitions of p-values is left out: it was not validated.

## Preexisting bugs fixed

None.
