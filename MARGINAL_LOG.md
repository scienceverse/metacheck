# Marginal significance check

Branch `marginal_wording`, made from `origin/dev` (0.6.1.36, d3d58bc9).

## What was and was not changed

| File | Change |
|---|---|
| `R/mod-marginal.R` | New: the terms, the rule for the p-value after a term, the rule for denials |
| `inst/modules/marginal.R` | Uses these; new details and validation text |
| `tests/testthat/test-module-stat.R` | Tests of the new terms, the p-values and the denials |
| `NEWS.md`, `DESCRIPTION` | News line, 0.6.1.38 (0.6.1.37 is used by PR #958) |
| Columns of the table, report and traffic light | Not changed |

## Decisions

- With Daniel (25 December 2026): "fell short of significance" is left out, because it reports a non-significant result as such; "non-significant trend" is included; "tended to" is included when p is from .05 to .10.
- Terms with other meanings ("marginal effect", "trend towards") need a p-value from .05 to .10 as the first one after them.
- A sentence is left out only when every term in it is denied.
- After the first version, sentences were read in four rounds (13,463 sentences) and the rules were changed after each round, only when a rule holds in general:
  - Round 1: "approached, but did not reach, significance", "non-significant tendency", "marginal interaction", "the effect was marginal", "trending"; not "their tendency to share" (what was measured) and not "marginal estimated means"; words before a bracket do not deny a term inside it.
  - Round 2: "neared significance", "just not significant", "marginally associated/predicted", any "trend" with p from .05 to .10 except a tested trend; a p-value after a symbol ("* p < .10") does not count; "no" in the name of a condition is no denial.
  - Round 3: the p-value has to be in the same sentence as the term; "without" denies only the next words; "or not" and "not merely" are no denial.
  - Round 4: "no effects other than a nearly significant one" is no denial, "no significant (or near-significant) effect" is one. This changed 2 sentences in all papers, so the rounds stopped here.
- Right among the listed sentences with new terms, by round: 97%, 97%, 96%, 96%; with the old terms 91%, 92%, 93%, 92%.
- The share that is found was first estimated from samples that left out sentences already read, which are mostly sentences the module lists. Those figures were wrong and are not used. A new sample of 600 papers with nothing left out gives 231 of 240 (96%); the old version finds 115 (48%).
- With Daniel, after the rounds: "tended to" and "tendency" are not listed when the same sentence says that this result was not significant, because the words can then describe the means. This removed 66 sentences, which were all read.
- The complete validation is in the repository `scienceverse/validation`, folder `marginal/v-0.6.1.38`.
- Not included: "trend" without a p-value (mostly a pattern in the data), "barely significant" (usually p just below .05), a rule for results of other papers (it would change 14 sentences).
- Non-significant results that are presented as an effect without such a term are not found; no list of terms can find these.

## Preexisting bugs fixed

None.
