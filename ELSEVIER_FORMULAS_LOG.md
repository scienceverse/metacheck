# Formulas straight in the text of Elsevier's XML

Branch `elsevier_formulas`, started 2026-12-31 from `dev` (0.6.2.29).

## What was and was not changed

| File | Change |
|---|---|
| `R/import-jats.R` | `.jats_inline()` reads a `math` element that stands straight in the text with `.jats_math_text()`; `.jats_math_text()` keeps the text of a `math` element that holds running text and no MathML |
| `R/stato-map.R` | The pattern for p-value columns allows a space ("Pr( > \|t\|)") and the short form "p(>\|t\|)"; not "P(>0)", a posterior probability |
| `tests/testthat/test-import-jats.R`, `test-stat-tables.R` | Two new tests; two new expectations |
| `tests/testthat/fixtures/formats/stat_family_reference.csv` | "P(>\|z\|)" (lavaan's p-value column) is now a p-value; it had no family |
| `NEWS.md`, `DESCRIPTION` | Entry; version 0.6.2.30 |
| `extract_p_values()`, `stats()`, `R/import-elsevier.R`, `R/import-wiley.R` | Not changed |

## Preexisting bugs fixed

1. Elsevier puts MathML straight in the text, without an element around it, and prints its parts on lines of their own. `.jats_inline()` had no case for it and took its raw text: "p < . 001". Present since the XML readers were added (54d7babd, Lakens, 2026-11-28). The Wiley reader puts an `inline-formula` around such MathML itself.
2. Elsevier's articles of about 2002 to 2004 have a `math` element of their own with running text ("F(2,84)=9.40"). Inside a `formula` element it was read as MathML, which gave nothing (same commit).
3. "Pr( > |t|)", as a formula is read, was not recognised as a p-value column (3f445ec8, Lakens, 2026-12-05).

## Validation

All 3,072 files with such formulas in 44 archives of original XML, and 410 files without them (10 per archive), read with 0.6.2.29 and with this branch.

| | Before | After |
|---|---|---|
| p-values found (3,072 files) | 83,990 | 89,848 |
| Tests found by `stats()` | 32,914 | 36,399 |
| Numbers with a space inside | 7,254 | 48 |

- 311 files gained p-values; 96 of them had none before. One gained value from each of 30 random papers was checked by hand: 26 in their sentence, 4 in their table; all are p-values.
- 18 files lost values. Nearly all were no p-values (posterior or model probabilities in tables, "P(b > 0)", "p(u|c,A)"), or a value that is now read whole ("p = 9.9" is now "p = 9.9e-6").
- Real losses: 2 p-values written "p = <.001" in one paper; 12 tests in 3 papers whose chi-square, G-square or r carries a subscript ("χMWW2(3) = 25.01") and had been read only because of the loose spaces. The p-values of these tests are still found.
- The 48 numbers left with a space: those looked at are written so by the publisher ("p <. 0001"), or stand in mathematical text.
- The 410 files without such formulas: nothing changed.
