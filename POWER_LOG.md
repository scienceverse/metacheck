# Power module: search by word combinations, values read by rules

Branch `power_rules`, made from `origin/dev` (0.6.2.3, c8980385).

## What was and was not changed

| File | Change |
|---|---|
| `R/mod-power.R` | New: the wide search, the signs and their points, the rules for alpha, power, sample size, type and software, the combination of rules and model answers; new question to the model and new field `sample_size_is`; three software names and a wider G*Power pattern |
| `inst/modules/power.R` | Search by points; rules before the model; paragraphs with 8 points or more kept when the model finds nothing; new feedback texts; new details and validation text |
| `tests/testthat/test-module-power.R` | Existing tests brought in line (see below); new tests for the points, the rules and the feedback |
| `NEWS.md`, `DESCRIPTION` | News line, 0.6.2.4 |
| Fallback question (`.power_schema`, used when a provider refuses structured output) | Not changed; the rules are applied to its answers as well |
| `inst/schema/power_array.json` | Not changed |
| Traffic light | Still green or yellow only (#695) |

## Decisions

- With Daniel (26 December 2026): power for a fixed sample and an assumed effect is a sensitivity analysis, like the smallest detectable effect; only power for the study's own observed effect is post-hoc.
- With Daniel: a statement that gives a sample size and the power it provides, and nothing about which came first, cannot be classified; it is yellow with a request to state the type. In the hand-coded paragraphs there were 16 of these, and the readers split 9 a-priori, 6 sensitivity, 1 unknown, so the wording holds no further information.
- With Daniel: when it is not clear whether a sample size is the total or per group, the report says so and asks to clarify.
- With Daniel: telling a sensitivity analysis for a smallest effect size of interest from one without was tried and is not possible from the wording (12 of 346 paragraphs, half of them something else); every sensitivity analysis gets the advice instead.
- With Daniel: the model stays, because rules do not read effect sizes (right in 187 of 427) and sample sizes (124 of 438) often enough.
- Points: the rounded weights of a weighted regression on 1,427 hand-coded paragraphs. Tested on Cristian Mesquida's 558 paragraphs, which were not used for the points: 8 points or more keeps 190 of 220 real power analyses and 21 of 338 others (the model in the stored results: 183 and 23).
- Tried and not better than the points: counts per paper, the section of the paper, pairs of signs, counting elements within one sentence.
- The question to the model: four wordings were tested on 401 hand-coded paragraphs with gpt-oss:120b (reasoning low). One opening sentence made the model repeat itself until the server stopped it (39 of 51 paragraphs), so a change of wording needs a test. Worked examples for the type did not improve the type.
- Software is read from the text. The model is still asked for it, only to tell which of several names in one paragraph belongs to which analysis.

## Existing tests that were changed

- "power, no LLM": a paragraph with an a-priori and a sensitivity analysis is now "unknown" (was "apriori", the first word in a fixed order); "Our 12 participants have a lot of power to detect a moth" is no longer reported without a model.
- Missing alpha levels are numeric `NA` (were logical).
- "#894": without a model the table has a `sample_size` column; the test now checks that completeness is not judged.

## Second round (26 December 2026, night): classification by the model, studies, "no power analysis"

The figures and the question of the first round rested on labels made with a definition of a power analysis that Daniel rejected. His definition: only the place where the authors SET OUT a power analysis for THEIR OWN study counts. All paragraphs were judged again (Daniel coded 243 himself; `recode4/standard.rds`), and the model's part of the module was rebuilt.

| File | Change |
|---|---|
| `R/mod-power.R` | New section "classification": `.power_classify_prompt` (the question, in the form of the module for non-significant p-values), `.power_classify_type()`, `.power_classify()`, `.power_verdict()`, `.power_is_caption()`, `.power_is_clear()`, `.power_facts()`, `.power_paper_facts()`, `.power_fact_patterns()`. New section "no power analysis": `.power_none_pattern()`, `.power_none_stated()` |
| `inst/modules/power.R` | With a model the module asks twice: first the classification of every paragraph with 3 points or more, then the values of the paragraphs that report a power analysis. Captions are never candidates. New outcome when the paper states that no power analysis was done. New columns `study`, `whose_study`, `role`, `quote`, `explanation`, `verdict` in the table and `power_none_stated` in the summary table |
| `R/study-sections.R` (new) | `study_sections()` and `study_paragraphs()`: which study of a paper each section and paragraph belongs to. Exported, `@keywords internal` |
| `tests/testthat/test-module-power.R` | The mocked model now answers two kinds of calls (helper `.classified()`); new tests for the verdict, the facts, captions, the clear class, unclassified paragraphs and the "no power analysis" outcome |
| `tests/testthat/test-study-sections.R` (new) | Tests for the two study functions |

### Decisions of the second round

- The model does not answer "is this a power analysis". It quotes the deciding sentence and fills two fields: whose study (own, other studies, methods paper or example, none) and role (sets out, refers back, remark, none). Reported: own study AND sets out. Daniel asked for this form because it worked for `stat_p_nonsig`.
- The model reads facts about the whole manuscript before the paragraph (title, counts of p-values, test results, mentions of participants and of simulation, number of separate studies, the study the paragraph is in). Rules on these facts could not drop paragraphs safely; given to the model they removed errors on methods papers and found 8 more power analyses in 500 unseen paragraphs.
- Clear class: a paragraph in the Method section with 10 points or more, a type the rules can read, a power value next to "power" or the words "power analysis", two or more components, and no sign of a replication or other studies is reported whatever the model answers (113 of 113 right on the unseen paragraphs).
- A second, narrow question for short statements ("the sample size was determined by a power analysis of a pilot study") was tried and rejected: 2 to 4 more found per set, 4 to 5 more wrong.
- A paragraph that the model could not classify is kept only with 8 points or more, and is counted in `power_unchecked`. The rule "8 points or more is kept when the model finds nothing" is gone: the clear class replaces it.
- "No power analysis was done" is its own outcome (Daniel), found by rule, only when the paper reports no power analysis. Traffic light "info" and the feedback text are a draft for Daniel's review.

- A section whose first sentence opens with the next numbered study ("In Experiment 2, ...") starts that study when no heading does (`.study_opening_code()`).
- In a paper with two or more numbered studies and at least one reported power analysis, the report names the studies in whose text none was found (`.power_per_study()`, `.power_per_study_text()`; summary columns `power_studies`, `power_studies_without`). Automated readers who did not see the module's result agreed on 226 of 241 studies (75 papers); of 116 studies in which the module found none, the readers found none in 109. A study with parts ("Study 3" with "Study 3a" and "Study 3b") is not counted next to its parts.

### Existing tests that were changed in the second round

- Every test with a mocked model wraps its mock in `.classified()`, which answers the classification call; the expectations are unchanged.
- "the model finds no power analysis in a paragraph whose wording leaves no doubt": the paragraph is now kept only in the Method section (clear class); outside it the model decides.

## Third round (27 December 2026): the values checked on 500 reported paragraphs

- The module with the model ran on whole papers that hold no development paragraph; 500 reported paragraphs; two automated readers wrote down the values (`E:/power_review/values/`). The readers gave the same type in 386 of 394 paragraphs.
- Before the changes below, the module gave the same type as reader 1 in 310 of 367 paragraphs with one power analysis, a listed test in 49 of 94, and the same programs in 213 of 227.
- `.power_rule_type()`: more wordings for "the analysis gave the sample size" ("we estimated that N ...", "a minimum of N", "a sample size of N was determined") and for "the sample was there first" ("this sample size is sufficient to detect", "the study had X% power to detect", "the final sample size was N, yielding"); an analysis called post hoc that is about the effects that can be detected is a sensitivity analysis. On the two older coded sets: 387 of 429 named types right became 401 of 441, and 100 of 122 became 104 of 123. On the half of the 500 that was not read while writing the rules, the type with the model stayed at 157 of 183: the new rules did not carry over.
- `.power_canonical()`: typographic hyphens and narrow spaces in an answer are replaced before matching; "within-between interaction" is a 2-way ANOVA. Listed test right: 49 to 56 of 94 (untouched half 21 to 23 of 43).
- `.power_rule_software()`: a general statistics program counts only in a sentence about power or sample size; MorePower only as the program's name is written; new names DeclareDesign, semTools, multiTree, statsmodels. Same programs: 213 to 219 of 227 (the names came from all 500 paragraphs, so this is not a test on unseen text).
- After the changes: type 323 of 367 (88%), alpha 180 of 182, power 304 of 307, effect size 256 of 274, sample size 272 of 291, listed test 56 of 94.
- Existing test changed: "We used TOSTER and Minitab." now reads "... for the power analysis.", because Minitab alone in a sentence without power or sample size no longer counts.
## Fourth round (27 December 2026): more values without a model

- Asked for: improve every point where the tables showed room. Rules were written from the work half of the papers only; the test half was scored once.
- `.power_rule_n()` rewritten; it returns `value`, `status` and `per_group`. A required, needed, planned or target number counts in any sentence; a number of people who were there ("with 200 participants", "N = 244 provided") counts only in a sentence about power; one number per group is given as such when no total is written.
- `.power_rule_alpha()` and `.power_rule_power()`: more wordings ("α error of 5%", ".05 criterion for significance", ".80 power", "power (80%)").
- New `.power_rule_es()` (value and measure; a value only when the paragraph has one distinct effect size) and `.power_rule_test()` (one listed test; silent when two kinds of test are named; the bare word "correlation" does not count).
- `.power_rules_table()` (no model) now fills effect size, measure and test. `.power_apply_rules()` (with model) fills these three only where the model gave none.
- `.power_test_rules()`: four or more factors is none of the listed tests; `.power_es_rules()`: "η² p" is partial eta squared; `.power_canonical()`: "2 (group) x 3 (time)" is read as 2 x 3.
- Rules alone, same value as reader 1, work half (184 paragraphs) then test half (183): alpha 86 of 89, 75 of 93; power 141 of 153, 136 of 154; sample size 96 of 145, 74 of 146; effect size 82 of 139, 98 of 135; measure 48 of 77, 64 of 90; test 29 of 51, 15 of 43. Other value than the reader: work 2 effect sizes; test 1 alpha, 3 sample sizes.
- All 367 paragraphs, rules alone before and after: alpha 153 to 161 of 182, power 254 to 277 of 307, sample size 99 to 170 of 291, effect size 0 to 180 of 274, measure 0 to 112 of 167, test 0 to 44 of 94.
- With the model, before and after: effect size 256 to 258, sample size 272 to 273, test 56 to 59 of 94; type 323 of 367 unchanged. The tests still missing are mostly ones the paragraph does not name (the reader inferred "correlation" or "regression" from the hypothesis).
- Tests changed: `.power_rule_n()` returns three parts; without the model "15 in each group" now gives 15, per group; a paragraph whose call to the model failed now gets its test from the rules.
- Not done: a change to the question to the model for the type (it calls some sensitivity analyses a priori).


## Fifth round (27 December 2026): decisions by Daniel on the values without a model

- **Tests count only when the paragraph names them** (Daniel: authors should name the test in the power analysis; a test inferred from the hypothesis is not a stated test). Four automated readers judged the 196 paragraphs in which the first reader gave a test (`E:/power_review/values/named/`): named in 142, a listed test in 78. All test figures use these 78.
- **Alpha level**: more wordings (number before the words, "alpha error probability", "false positive rate", "Type I error probability ..., 0.05", a few words between alpha and the number, the Latin letter that looks like alpha; not Cronbach's alpha). Rules alone 173 of 182. Daniel: the rest are cases we do not want to read (a corrected and an uncorrected level, a level worked out from a confidence level, an error in the paper).
- **The alpha level always comes from the rule**, also with the model and in paragraphs with several analyses (each gets the one level of the paragraph). The field stays in the question to the model and its answer is not used: with the field removed the model repeated itself until the server stopped it in 30 of 500 paragraphs, and the sample size was right in 258 instead of 272.
- **Effect size rule**: the symbol in parentheses with the value later in the sentence, effect sizes of earlier studies set aside, a sentence about power that points back to the one effect size of the paragraph, the first of two equivalent effect sizes, an r next to an effect size of an analysis of variance is the correlation among repeated measures. A fault found on the way: "was 119" was read as the effect size w.
- **Test rule**: G*Power's names ("difference between two independent means"), "within-between interaction", MANOVA, "Pearson product-moment correlation", "a correlation between ...". Rules alone 57 of 78, none wrong.
- **Software**: PASS by its full name, MATLAB, a Shiny app and "a calculator" (the last three only in a sentence about power or sample size, and only when no named program is found). Same programs in 224 of 227.
- **Several power analyses in one paragraph without the model**: `.power_split()` parts a paragraph at sentence boundaries. Of 67 paragraphs with several analyses it parts 13, of 396 with one it parts 2. Tried and dropped: a new part at every other effect size (parts lists of scenarios) and the type of a sentence that does not name it (13 wrong parts).
- **Several values in one cell** (Daniel: all in the column of the single value, no extra columns): `sample_size`, `alpha_level`, `power`, `effect_size` are text; several values as "0.78, 0.75, 0.69". No other module calculates with these columns. A list after the word power ("a power of .78 for Study 1, .75 for Study 2") is read as several values; before, only the first was read.
- Figures after this round, 367 paragraphs with one analysis, without and with the model: type 298 and 323 of 367; alpha 173 and 175 of 182; power 275 and 304 of 307; sample size 172 and 272 of 291; effect size 217 and 259 of 274; measure 139 and 162 of 167; named test 57 and 61 of 78.
- Effect size, later the same day (Daniel chose 17 of the missed wordings from a list of 22): the symbol in parentheses after the word ("effects (fs) greater than .09", "a small correlation (r) of 0.15"), words without a symbol ("a correlation of roughly .30", "a medium-size effect of 0.3", "standardized mean differences of 0.31"), regression weights (beta, b'; not after "1 -", alpha or power), both ends of a range, the typographic minus sign. Not read, by decision: raw differences, reliabilities, fit measures. Rules alone 202 to 217 of 274 (1 other value); with the model 258 to 259. These wordings came from both halves, so neither half is unseen for the effect size either.
- For the alpha level and the test, the wordings missed in the test half were read too, so neither half is unseen for these two.
- Tests changed: expected values of the four columns are text; the paragraph with an a priori and a sensitivity analysis gives two rows without the model; with the model both analyses of the example paragraph get the paragraph's alpha level.

## Sixth round (27 December 2026): two new batches of papers

Daniel asked for a test on a new batch, to see whether the rules were fitted to the papers they were written from.

- **Batch 1** (`E:/power_review/fresh`): 1,050 papers never used before, 150 per collection; 232 reported paragraphs, one reader each, 184 with one power analysis. Unchanged module, without / with the model: type 71% / 80%, alpha 87% / 87%, power 85% / 100%, sample size 54% / 88%, effect size 73% / 95%, measure 77% / 96%, named test 67% / 84%; software 110 of 126. On the earlier 367 paragraphs these were 81 / 88, 95 / 96, 90 / 99, 59 / 93, 79 / 95, 83 / 97, 73 / 78. So the rules were fitted by 5 to 10 points.
- **Decision (Daniel):** validation is done in repeated rounds on new papers from different kinds of journals; misses on a new batch are mostly wordings never met before and are added when they hold in general. Software: keep adding names; later a search over all papers will give a complete list.
- **Added** (only wordings that hold in general): `.power_plain()` (letters of mathematical type, long dash and typographic minus made plain) and `.power_sentences()` ("et al.", "e.g.", "i.e.", "vs.", "cf." do not end a sentence); alpha ("significance value of", "type I (0.05)", "5 % type I error rate", "at a p level of .05", a p next to the power in a list of values); power ("power value of", "(80%) power", "powered (80%)", "equal to", "was set to", 100% and 1.0, "power (beta = 0.90)"); sample size (the analysis "suggested/indicated/yielded" a sample of N, "estimated in 44 players", "sample size required = 10", "an N of 809 would be required", "had to be tested", "the study required N", N in a list of values, "total sample size of N", "sought/attempted to recruit N", "100 participants (50 per group)" is a total); effect size ("r = ~.4", "effect sizes (ds) as small as", "correlation greater than |.17|", "effect size (>= 0.50)", "(ES = 0.38)", an expected effect in a sentence without the word power, the measure when several values share it); test ("within-between interaction" with a long dash or spaces, "correlation test", "detect any correlation"; an assumed correlation among measures is not the test); type ("determined the number of participants", "indicated a sample of N", "planned our sample size", "on the basis of the power analysis ... recruit", "chose this sample size to yield", "had to be tested", "instead of an a priori", "allowed us to detect", "observed statistical power"); software (PowerAnalysisIL, MedPower, APIMPower, conflictPower, mc_power_med, PowerUp, StatsDirect, Mplus in a sentence about power).
- **Batch 1 after the additions (now seen):** without / with the model: type 83 / 88, alpha 93 / 93, power 95 / 100, sample size 71 / 88, effect size 80 / 96, measure 86 / 96, test 82 / 84. The earlier 367 paragraphs stayed the same within a few paragraphs.
- **Batch 2** (`E:/power_review/fresh2`, unseen): 795 papers (the two smallest collections had 45 unused papers left), 224 reported paragraphs, 170 with one power analysis. Without / with the model: type 76% / 84%, alpha 93% / 93%, power 88% / 99%, sample size 57% / 91%, effect size 70% / 93%, measure 86% / 93%, named test 56% / 79% (39 paragraphs); software 99 of 103. Other value than the reader without the model: 5 types, 1 alpha, 3 sample sizes, 3 effect sizes, 1 measure. In 2 paragraphs the model repeated itself.
- Tests: new block "power: wordings met in a new batch of papers" (invented sentences). The validation text of the module now gives the figures of batch 2. The validation document has two new sections (the batches; how far the module was from finished when a pull request was first proposed).

## Seventh round (27 December 2026): wordings from batch 2, tested on a third batch

Daniel's four decisions: a type II error next to alpha is read as one minus the power ("beta = 0.20" is a power of .80; "beta = .80" next to alpha is a power of .80); "this sample size" or "our sample size" is connected to the one number of participants that the paragraph states; a mixed ANOVA (one between and one within factor) is a "2-way ANOVA"; odds ratios, hazard ratios, log odds and unstandardised coefficients are returned as effect sizes, with the name of the measure in `effect_size_metric_other` (unstandardised is a known measure).

Added to the rules (`R/mod-power.R`), all general wordings read in the misses of batch 2:

- `.power_number_words()`: numbers from four to 999 written as words become digits in the sample size rule.
- Sample size: "which required a minimum of 15 participants", "requires a sample of N = 351", "a requirement of 45", "the sample size needed to ... was approximately 24", "the sample should include 34", "our target, ..., was 35", "target number (160)", "found to be the minimum", "a sample of 160 would be adequate", "a sample size of 35 could detect", "given the sample size (N = 152)", "sample size = 505"; more units (samples, completers, runners, undergraduates and others); "this study (N = 300)" is not taken as the outcome of the analysis.
- Power: "observed power for ... was .98", "power at the recommended .80 level", "power at the level of .90", "82% (95% CI ...) power", "1 - beta err prob = 0.8", and the type II error readings above.
- Effect size: "ES of 0.50", "a correlation (i.e., 0.40)", "|rho| = .20", "b = 0.12", "coefficient of 0.15", hazard ratio, log odds; a number of participants after "effect size was" is not an effect size; the first of two values when the sentence says the estimate is based on an earlier finding.
- Test: mixed ANOVA and ANOVA with a between and a within factor; "two-tailed correlations", "bivariate normal model correlation", "point-biserial r", "pwr.t.test".
- Type: "targeted recruitment ... so that the study would have 80% power", "a power analysis was conducted prior to data collection", "based on a power analysis ..., we recruited" over a longer distance, "the number of required participants", "selected based on the ability to detect"; "the current sample size is sufficient" is no longer a sign of an a priori analysis; "a priori based on available funding" is not an a priori power analysis.

Tried and removed because they gave wrong values on the earlier paragraphs: reading the test from the sentences that are not about power (it named the tests of the results: 14 wrong against 6 right); connecting a number of participants whenever the paragraph says "based on a power analysis" or "the sample size was determined"; "<" as a sign before an effect size; "labs" as a unit.

Without the model, on the paragraphs with one power analysis (before -> after this round):

| | batch 2 (170, the wordings came from here) | batch 1 (184) | earlier 367 | batch 3 (169, unseen) |
|---|---|---|---|---|
| type | 123 -> 135 of 161 | 150 -> 150 of 180 | 280 -> 280 of 348 | 121 -> 122 of 161 |
| alpha | 75 -> 75 of 81 | 94 -> 94 of 101 | 172 -> 172 of 182 | 83 -> 83 of 93 |
| power | 120 -> 133 of 137 | 142 -> 143 of 149 | 276 -> 278 of 307 | 125 -> 125 of 148 |
| sample size | 78 -> 114 of 138 | 111 -> 112 of 156 | 169 -> 174 of 291 | 82 -> 86 of 148 |
| effect size | 84 -> 93 of 120 | 107 -> 108 of 133 | 215 -> 215 of 274 | 95 -> 95 of 128 |
| measure | 65 -> 65 of 76 | 59 -> 59 of 69 | 143 -> 143 of 167 | 61 -> 61 of 76 |
| named test | 22 -> 31 of 39 | 45 -> 45 of 55 | 57 -> 57 of 78 | 37 -> 39 of 51 |

Batch 3: 745 unused papers (Collabra 145, Glasgow 150, Journal of Sports Sciences 150, PsyArXiv 150, Psychological Science 150), 230 reported paragraphs in 182 papers, 169 with one power analysis by reader and module; the run had no errors. With the model on batch 3: type 130 of 161, alpha 84 of 93, power 144 of 148, sample size 134 of 148, effect size 124 of 128, measure 75 of 76, named test 46 of 51, software 105 of 111. Values other than the reader's without the model: 16 types, 1 alpha, 1 power, 4 sample sizes, 3 effect sizes, 1 measure, 1 test.

Conclusion: the wordings read from one batch raise the figures on that batch a great deal and on unseen papers hardly at all (sample size 82 -> 86 of 148). Three unseen batches in a row gave 54%, 57% and 58% for the sample size without the model. The ways of writing a sample size do not repeat enough between papers for a list of wordings to close the gap; the model does (91%).

Files: `E:/power_review/fresh3/` (scripts, sheets, readers' output, `scored.rds`, `split4_out.txt`, `mod-power_before_round7.R`, `now.R`, `old.R`, `diff.R`).

## Eighth round (27 December 2026): recurring wordings from all sets, tested on a fourth batch

Daniel: "there are many ways to say things. But we can also cover many ways of saying things, so let's keep going."

This round every sample size the rules still missed was read in all four sets together (247 paragraphs: batch 3 62, batch 2 24, batch 1 44, earlier set 117), and only wordings that recur were added.

- Sample size, stated as needed: "we needed a sample size of 90 participants", "we would need to recruit 273", "we should recruit 310", "the total sample size suggested was n = 115", "requiring 64 participants", "the required sample size to achieve ... is 267", "a total sample size of 236 would be required", "was deemed sufficient/appropriate", "was predetermined", "gave as output a sample size of 15", "at least 265 data sets must be collected", "an analysis sample of 545, which offered", "when N = 600", "(..., and N = 162)". The second number of a range ("between 160-200") is not taken.
- Sample size, when no number is said to be needed (in this order): (1) the planned sample in a sentence that names the analysis as its basis ("on the basis of this analysis, we aimed to collect data from 800 participants", "was set at 360 participants based on power analyses"); (2) the recruited sample in such a sentence, or after "therefore/thus" ("based on the power analysis, we recruited 1700 respondents", "we therefore recruited 104 participants"); (3) for a paragraph the type rule calls sensitivity or post hoc: the final sample, or else the one number of participants the paragraph states.
- Power: "an 80% chance of detecting", "powered at 80%", "a .90 level of power", "a power and an alpha level of 0.80 and 0.05, respectively", "power (around 80 %)", "power of only about 36%", "an alpha level of 0.05 and a beta level of 0.2", "an alpha-rate of 5% and a beta-rate of 20%".
- Type: a paragraph that says no a priori analysis was done and gives the power of the sample is a sensitivity analysis; "based on our sample size", "a sample of this size", "powered at 80% to detect" are signs that the sample was there first; "would be able to detect" and "so that we could detect" are not; resource limits next to an analysis that gave a sample size are a remark, not a second analysis; "aimed for ... based on power estimates", "set at ... based on power analyses", "determined so that" are a priori.
- The numbers in the sample size rule are now taken from the captured part of the match (needed for patterns that look ahead).

Tried and removed (wrong values on the earlier sets): the planned sample ("we aimed to recruit N") from any sentence, without the analysis named as its basis in the same sentence: 17 wrong.

Without the model, same value as the reader (before round 7 -> before round 8 -> now):

| | batch 4 (106, unseen) | batch 3 (169) | batch 2 (170) | batch 1 (184) | earlier 367 |
|---|---|---|---|---|---|
| type | 70 -> 70 -> 70 of 100 | 121 -> 122 -> 128 of 161 | 123 -> 135 -> 137 of 161 | 150 -> 150 -> 152 of 180 | 280 -> 280 -> 281 of 348 |
| alpha | 53 -> 53 -> 53 of 57 | 83 of 93 | 75 of 81 | 94 of 101 | 172 of 182 |
| power | 77 -> 77 -> 78 of 91 | 125 -> 125 -> 134 of 148 | 120 -> 133 -> 133 of 137 | 142 -> 143 -> 144 of 149 | 276 -> 278 -> 279 of 307 |
| sample size | 51 -> 55 -> 57 of 89 | 82 -> 86 -> 107 of 148 | 78 -> 114 -> 116 of 138 | 111 -> 112 -> 116 of 156 | 169 -> 174 -> 212 of 291 |
| effect size | 50 -> 51 -> 51 of 70 | 95 of 128 | 84 -> 93 -> 93 of 120 | 107 -> 108 -> 108 of 133 | 215 of 274 |
| measure | 32 of 41 | 61 of 76 | 65 of 76 | 59 of 69 | 143 of 167 |
| named test | 14 -> 16 -> 16 of 20 | 37 -> 39 -> 39 of 51 | 22 -> 31 -> 31 of 39 | 45 of 55 | 57 of 78 |

Batch 4: 600 unused papers (Glasgow, Journal of Sports Sciences, PsyArXiv, Psychological Science, 150 each; Collabra, Animal Cognition and Open Mind have no unused papers left), 143 reported paragraphs in 120 papers, 106 with one power analysis by reader and module; the run had no errors and no repeated answers. With the model on batch 4: type 80 of 100, alpha 54 of 57, power 89 of 91, sample size 82 of 89, effect size 67 of 70, measure 40 of 41, named test 19 of 20, software 64 of 66. Values other than the reader's without the model: 8 types, 1 power, 3 sample sizes, 1 effect size.

Reading: on unseen papers the sample size without the model went from 57% (rules before round 7) to 64% (now) in two rounds, with no rise in wrong values (4 -> 3). Each round adds a few points on unseen papers and many more on the papers it was written from.

Files: `E:/power_review/fresh4/` (as fresh3), `E:/power_review/fresh3/ssmiss.txt` (the 247 missed sample sizes), `mod-power_before_round8.R`.

## Ninth round (27 December 2026): one mechanism for alpha, power and effect size

- Daniel judged 114 of the 130 values that the module got wrong in batch 4 (stored in `scienceverse/validation`, `power/human_codes/errors_round/`). A first set of changes, one per judged case, raised batch 4 only and left the four other sets unchanged; Daniel: "You are making too specific fixes. Fix the general pattern". Those changes were taken out.
- New: `.power_label_values()` and the functions `.power_label_*()`. Every number in the sentences about the power analysis gets one label (alpha, power, type II error, beta, p value, effect size, sample size, other) from the kind of number (decimal, percentage, whole number) and the nearest word or symbol: first a word directly before the number, then what follows it ("80% power", "34 participants", "3 groups"), then a word further back within its reach. Years of citations, versions of software, numbers of studies and tables, designs ("2 x 2") and confidence levels are covered before the labelling. `.power_rule_alpha()`, `.power_rule_power()` and `.power_rule_es()` are now short functions that take their values from these labels. The sample size, the type and the test keep their rules (Daniel: the sample size is too complex to optimise without a model).
- Effect size: conventions ("f = .25 is a medium effect"), values restated in another measure, effect sizes of earlier studies (when the paragraph gives another one) and the correlation among repeated measures next to an f or eta squared are set aside.
- The alpha level comes from the model again when a model is used (Daniel, 27 December: it is in the same answer anyway); the rule fills in where the model gave none. This reverses the decision of the fifth round.
- Tried and not built in: the largest number when several sample sizes remain (26 right, 71 wrong); the first effect size when several remain (618 right, 34 wrong).
- Rules alone, same value as the reader, all five sets (996 paragraphs; the mechanism was written on these sets, so none is unseen), before -> now: alpha 477 -> 490 of 514 (other value 4 -> 1), power 768 -> 784 of 832 (2 -> 1), effect size 562 -> 597 of 725 (8 -> 6), measure 360 -> 369 of 429, type 768 -> 771 of 950; sample size (608 of 822) and test (188 of 243) unchanged.
- Time: the rules take about 0.2 seconds per paragraph with a power analysis (0.1 to 0.5 seconds per paper on average in the journal collections).
- After the runs on whole collections (28 December; 2,575 paragraphs with one power analysis in both versions): the measure is also read when its name stands before the words ("a Cohen's d effect size of 0.16"), in parentheses after the value ("0.40 (Cohen's f)"), between bars or asterisks ("(|dz|)", "*f*2"), with another character for eta, and for Cramer's V and the standardised mean difference (measure 369 -> 373 of 429 on the five sets). The first of several power values in different sentences was built and taken out again (Daniel, 28 December): it gained 6 right values and added 3 wrong ones on the five sets; several values stay listed. Software added (not powerAnalysis, which Daniel judged too close to the words "power analysis"): pwr2, rpact, gsDesign, GroupSeq, powerly, sjstats, MRTSampleSizeBinary, StatistikGuru.
- Explored and not built (risk of overfitting): more rules for the type (the best general sign, a needed sample size without a sensitivity or post hoc word, was right 30 times and wrong 16 times where the rules give no type) and for the test (a correlation as effect size: 6 right, 44 where the readers name no test; "regression": 5 and 16; "interaction": 9 and 95).
- Runs of this version on whole collections, without and with gpt-oss:120b: `E:/power_review/corpus/`, scripts in `git_repos/validation_tools/power/corpus_run/`.

## Tenth round (28 December 2026): lights and texts of the report

Decisions by Daniel on 28 December 2026.

- Each power analysis is judged on its own (`.power_judge()`), and the paper gets the most serious light. New columns `light` and `described` ("clear" when `.power_is_clear()` holds, else "brief").
- Red: a clear power analysis that does not state the alpha level, the power or the effect size. Reason: with the model a value called missing was truly missing in 99% (alpha level), 98% (power) and 94% (effect size) of 995 read paragraphs. Without the model only a missing alpha level is red (96%); power (76%) and effect size (78%) are yellow there, with a text that says the rules do not read every wording. Rows that the model did not read (kept on their wording) are treated as read by the rules.
- Red, new: a power analysis classified as post-hoc. The text gives the accuracy of this classification (with the model 24 of 40, without 20 of 29; most others are sensitivity analyses) and says that this part makes more mistakes, and is flagged because the mistake is difficult to detect and important to prevent. Nothing else is asked of a post-hoc power analysis.
- Yellow: a briefly described power analysis without one of the three values, a sample size that was not found or is unclear, an effect size without its measure, a type that cannot be told.
- No effect on the light: statistical test, software, and the advice for a sensitivity power analysis.
- Green is possible without the model; the text then says that rules read a value wrongly in about 1 of 100 cases.
- The texts about findings only name what is missing. Why the values matter is said once, in the guidance at the end, which is no longer folded and is followed by wordings that the check reads (each tested with the rules).
- `complete` / `power_complete` now mean: alpha level, power and effect size all found (before: all eight items, and only with the model).
- Summary line: "We found 3 power analyses. 1 does not state the alpha level, the power or the effect size. For 1 we recommend additions."
- Own choices (shown to Daniel): a missing sample size is yellow; the sensitivity advice no longer makes a paper yellow.

## Open

- The validation text in the module gives the figures of the reading sample; the full validation document for `scienceverse/validation` is not written yet.
- The mock answers in the older tests still use the earlier meaning of `sample_size` (the total, computed by the model); the new question asks for the number as written.
