# Column-header -> ontology IRI mapping for statistical result tables extracted
# from JASP (.jasp), jamovi (.omv) and executed R output.
#
# FOUR-TIER typing (see stato_type_column):
#   1. a column name -> a verified STATO class IRI (a key of the table
#      .STAT_VOCAB with a "STATO:" identifier + .STATO_LABELS);
#   2. a column name -> a metacheck-minted term (a key of .STAT_VOCAB with a
#      "mcSTAT:" identifier + .MC_STAT_LABELS) for statistics STATO has no
#      class for;
#   3. the same, after stripping a trailing variant/correction suffix
#      (f[gg], p[hf], stat[stud]) -- see .stato_strip_variant();
#   4. FALLBACK: no class at all -> the column's own header text is the type
#      (annotationValue = header, no termAccession). Nothing is ever dropped.
#
# The jamovi titles come from the 28 `.r.yaml` results-definitions in the jmv
# package (github.com/jamovi/jmv); the full title list is bundled at
# inst/schema/stato/jamovi-column-titles.txt.
#
# EVERY STATO IRI here was verified via the EBI OLS4 API
# (https://www.ebi.ac.uk/ols4) against the `stato` ontology -- they are NOT
# guessed. Verify with the TERM endpoint, not search: OLS4's search index
# returns ids (e.g. STATO:0000669 "sum") whose term lookup 404s, and a
# plausible-looking id can belong to something else entirely -- STATO:0000505 and
# STATO:0000506 look like they should be sum-of-squares and mean-square but are
# actually "quadrat sampling" and "cluster sampling". Check with:
#   curl "https://www.ebi.ac.uk/ols4/api/ontologies/stato/terms?iri=\
#   http%3A%2F%2Fpurl.obolibrary.org%2Fobo%2FSTATO_0000033"

# The STATO accession -> canonical label, for the ones we type. Keeping the label
# lets the ISA OntologyAnnotation carry a human-readable annotationValue too.
.STATO_LABELS <- c(
  "STATO:0000176" = "t-statistic",
  "STATO:0000282" = "F-statistic",
  "STATO:0000030" = "Chi-Squared statistic",
  "STATO:0000376" = "Z-statistic",
  "STATO:0000700" = "p-value",
  "STATO:0000069" = "number of degrees of freedom",
  "STATO:0000498" = "numerator degrees of freedom",
  "STATO:0000527" = "denominator degrees of freedom",
  "STATO:0000618" = "Cohen's d",
  "STATO:0000319" = "Hedges's g",
  "STATO:0000320" = "Glass's delta",
  "STATO:0000317" = "eta-squared",
  "STATO:0000318" = "omega-squared",
  "STATO:0000182" = "odds ratio",
  "STATO:0000280" = "Pearson's correlation coefficient",
  "STATO:0000266" = "Bayes factor",
  "STATO:0000401" = "sample mean",
  "STATO:0000684" = "standard deviation for sample",
  "STATO:0000643" = "variance for sample",
  "STATO:0000037" = "standard error of the mean",
  "STATO:0000196" = "confidence interval",
  "STATO:0000088" = "study group population size",
  "STATO:0000047" = "count",
  "STATO:0000639" = "percentage",
  "STATO:0000565" = "regression coefficient",
  "STATO:0000471" = "estimate",
  "STATO:0000656" = "slope",
  "STATO:0000657" = "intercept",
  "STATO:0000562" = "standard error of estimate",
  "STATO:0000033" = "mode",
  "STATO:0000035" = "range",
  "STATO:0000068" = "skewness",
  "STATO:0000178" = "kurtosis",
  "STATO:0000150" = "minimum observed value",
  "STATO:0000151" = "maximum observed value",
  "STATO:0000164" = "inter quartile range",
  "STATO:0000564" = "coefficient of determination",
  "STATO:0000409" = "likelihood ratio",
  "STATO:0000085" = "effect size estimate",
  "STATO:0000648" = "standard error of the difference between independent means",
  "STATO:0000703" = "posterior probability",
  "STATO:0000377" = "deviance",
  "STATO:0000375" = "residual mean square",
  "STATO:0000236" = "coefficient of variation",
  "STATO:0000325" = "Akaike information criterion",
  "STATO:0000327" = "Bayesian information criterion",
  "STATO:0000702" = "prior probability",
  "STATO:0000201" = "Spearman's rank correlation coefficient",
  # Verified via the OLS4 TERM endpoint (not just search) 2026-07-30: SPSS's
  # GLM "Observed Power" column, e.g. in a Tests of Within-Subjects Effects
  # table.
  "STATO:0000200" = "statistical test power",
  # Verified via OLS4 2026-07-30, for typing SPSS (.spv) row labels (see
  # .spv_stato_type_label()): SPSS's logistic-regression "Wald Chi-Square"
  # column.
  "STATO:0000584" = "Wald statistic",
  # SPSS's "Model Fitting Criterion / -2 Log Likelihood". The underlying
  # quantity IS the log-likelihood; the "-2" is a display/reporting
  # convention (deviance-scaled), not a different statistic. (Also the label
  # of the plain "log-likelihood" key.)
  "STATO:0000550" = "log likelihood",
  # SPSS's Factor Analysis "% of Variance" column.
  "STATO:0000587" = "percentage of variance",
  # SPSS's Paired Samples Correlations "Correlation" column and Reliability
  # Analysis's "Corrected/Correlated Item-Total Correlation" -- both are
  # ordinary correlation coefficients (the latter specifically a Pearson
  # correlation between one item and the sum of the rest), so the GENERIC
  # correlation class is the right specificity rather than minting a
  # narrower one.
  "STATO:0000142" = "correlation coefficient",
  # SPSS Factor Analysis / PCA's "Eigenvalue" column (Total Variance
  # Explained table). Verified via OLS4 term endpoint 2026-07-30.
  "STATO:0000566" = "eigen value",
  # SPSS Explore's "5% Trimmed Mean". Verified via OLS4 term endpoint
  # 2026-07-30.
  "STATO:0000163" = "trimmed mean",
  # SPSS's GENLIN/GEE "Score" statistic (a likelihood-ratio-test family
  # member alongside Wald). Verified via OLS4 term endpoint 2026-07-30.
  "STATO:0000560" = "Rao's score"
)

# -- metacheck-minted statistic terms -----------------------------------------
# Statistics that JASP/jamovi/R report routinely but for which the STATO release
# served by OLS4 has NO class. Each was searched for on OLS4 before being minted
# here; the note on each records what was checked and why the nearest STATO term
# does not fit. These carry the metacheck namespace, exactly as the open-science
# booleans in the RO-Crate output do (metacheck:hasSharedData etc.) -- they are
# metacheck's own vocabulary, NOT a claim about STATO, and a consumer can tell
# the difference from the IRI alone.
#
# These are all standard statistics whose absence looks like a genuine gap
# rather than a deliberate exclusion, so they are reasonable candidates to
# propose upstream (https://github.com/ISA-tools/STATO). Until/unless STATO
# adopts them, the metacheck IRI is what travels with the data; if STATO later
# mints an equivalent, move the entry to .STATO_MAP and the change is invisible
# to everything downstream.
.MC_STAT_NS <- "https://scienceverse.org/schema/metacheck/statistics/"

.MC_STAT_LABELS <- c(
  # OLS4 has only "residual mean square" (STATO:0000375), which is the residual
  # row specifically and is wrong for a between-groups/effect row.
  "sumOfSquares"           = "sum of squares",
  "meanSquare"             = "mean square",
  # OLS4 returns nothing for either; both are distinct quantities from
  # eta-squared (STATO:0000317) and must not be collapsed into it.
  "partialEtaSquared"      = "partial eta-squared",
  "generalizedEtaSquared"  = "generalized eta-squared",
  # OLS4 has "median difference" (STATO:0000617) but no plain mean difference.
  "meanDifference"         = "mean difference",
  # STATO has no plain "median": searching returns only compounds (median
  # difference, median time-to-event, median of the ratios corrected count).
  "median"                 = "median",
  # Only "inter quartile range" (STATO:0000164) exists -- not the quantile
  # values themselves, which jamovi reports as quart1-3 / quant1-3.
  "quantile"               = "quantile",
  # Distinct from a count of observations (STATO:0000047): this counts the
  # cases that were ABSENT, which is a data-quality quantity.
  "missingCount"           = "number of missing values",
  # STATO:0000077 is the Shapiro-Wilk TEST, not its W statistic; typing a value
  # with a test class is the same category error ISA made calling a t-test a
  # "Material".
  "shapiroWilkW"           = "Shapiro-Wilk W statistic",
  # STATO:0000070 is Yate's corrected chi-squared TEST, not the corrected
  # statistic value.
  "correctedChiSquared"    = "continuity-corrected Chi-Squared statistic",
  # Adjusted R2 is a different quantity from R2 (STATO:0000564) -- it penalises
  # for the number of predictors -- and OLS4 has no class for it.
  "adjustedRSquared"       = "adjusted coefficient of determination",
  # A contingency table's EXPECTED cell frequency (what the null model predicts)
  # is a different quantity from the observed count (STATO:0000047). OLS4 has no
  # class for it: searching "expected frequency" returns only the
  # Cochran-Armitage trend statistic.
  "expectedCount"          = "expected cell frequency",
  # STATO:0000199 is Mauchly's TEST for sphericity, not the W statistic it
  # yields -- the same test-vs-statistic distinction as Shapiro-Wilk above.
  "mauchlyW"               = "Mauchly's W statistic",
  # The Greenhouse-Geisser / Huynh-Feldt sphericity-correction epsilons, as
  # reported in a "Tests of Sphericity" table. These are the CORRECTION FACTORS
  # themselves (a value near 1 means sphericity holds), distinct from the
  # corrected statistics they are applied to. OLS4 has no class for either.
  "greenhouseGeisserEpsilon" = "Greenhouse-Geisser epsilon",
  "huynhFeldtEpsilon"        = "Huynh-Feldt epsilon",
  # OLS4 returns no match for "intraclass correlation".
  "intraclassCorrelation"  = "intraclass correlation coefficient",
  # STATO's search index lists STATO:0000669 "sum", but its term endpoint 404s,
  # so that id cannot be verified and must not be emitted (checked again when
  # this entry was added). The nearest resolvable classes are all specialised
  # (sum contrast, rank sums), none of which is the plain sum of a variable's
  # values that a Descriptives table reports.
  "sum"                    = "sum of values",
  # Test statistics R prints as a bare letter, resolved from the producing call
  # (see .STATO_BY_CALL). STATO has the corresponding TESTS but not the
  # statistics they yield, the same gap as Shapiro-Wilk/Mauchly above.
  "wilcoxonW"              = "Wilcoxon rank sum statistic",
  "wilcoxonV"              = "Wilcoxon signed rank statistic",
  "spearmanS"              = "Spearman's S statistic",
  "kolmogorovSmirnovD"     = "Kolmogorov-Smirnov D statistic",
  # Same gap, for scipy.stats' printed result objects (see .STATO_BY_CALL's
  # "mannwhitneyuresult"/"kruskalresult" entries): OLS4 has "Mann-Whitney
  # U-test" (STATO:0000076) and "Kruskal Wallis test" (STATO:0000094), the
  # TESTS, but no class for the U or H statistic VALUES themselves -- verified
  # directly against OLS4's search (no result for "U statistic"/"H statistic"
  # beyond the test classes already found). Observed in a real ~220-notebook
  # Zenodo sample of scipy.stats/statsmodels/pingouin-using papers.
  "mannWhitneyU"           = "Mann-Whitney U statistic",
  "kruskalWallisH"         = "Kruskal-Wallis H statistic",
  # JASP reports "error %" beside a Bayes factor: the proportional error of the
  # numerical/Monte-Carlo integration used to compute it, i.e. how precisely the
  # BF itself is known. OLS4 has no class for it ("Monte Carlo error" returns
  # nothing); it is not a measurement error in the STATO:0000705 sense.
  "bayesFactorError"       = "Bayes factor proportional error",
  # OLS4 has Pearson's r (STATO:0000280) and Spearman's rho (STATO:0000201) but
  # returns no match for Kendall's tau, which is a distinct coefficient.
  "kendallTau"             = "Kendall's tau correlation coefficient",
  # SPSS's GLM "Noncent. Parameter" (Tests of Within/Between-Subjects
  # Effects). OLS4 has no match for "noncentrality parameter" or bare
  # "noncentrality" (checked 2026-07-30); it is a distinct quantity from the
  # test statistic itself (the noncentral F/chi-squared distribution's shape
  # parameter, used to compute observed power), not a synonym for F or df.
  "noncentralityParameter" = "noncentrality parameter",
  # Logistic regression pseudo-R2 statistics: OLS4 has no match for either
  # (checked 2026-07-30). Distinct FORMULAS from each other and from the
  # ordinary/adjusted R2 (STATO:0000564 / metacheck:adjustedRSquared) used
  # for linear models, so neither is folded into those.
  "nagelkerkeRSquared"     = "Nagelkerke pseudo R-squared",
  "coxSnellRSquared"       = "Cox and Snell pseudo R-squared",
  # SPSS Reliability Analysis reports Cronbach's alpha and per-item diagnostics
  # (Scale Variance/Mean if Item Deleted). OLS4 has no match for "Cronbach's
  # alpha" or "reliability coefficient" (checked 2026-07-30).
  "cronbachsAlpha"         = "Cronbach's alpha",
  # McDonald's omega: a distinct, increasingly-preferred reliability
  # coefficient, NOT interchangeable with Cronbach's alpha (different
  # assumptions/formula). OLS4 has no match (checked 2026-07-30).
  "mcdonaldsOmega"         = "McDonald's omega",
  # A bootstrap estimate's bias (observed - resampled mean). OLS4 has no
  # class for "bias" as a statistical quantity (checked 2026-07-30) -- its
  # hits are all unrelated (funnel plot, imputation, group randomization).
  "bootstrapBias"          = "bootstrap bias",
  "scaleVarianceIfDeleted" = "scale variance if item deleted",
  "scaleMeanIfDeleted"     = "scale mean if item deleted",
  # SPSS GEE model-fit criteria (Quasi Likelihood under Independence Model
  # Criterion, QIC/QICC/corrected QIC) -- distinct quantities from AIC/BIC
  # (already-typed STATO classes), specific to GEE. OLS4 has no match for
  # "quasi likelihood" or "QIC" (checked 2026-07-30).
  "qic"                    = "Quasi Likelihood under Independence Model Criterion",
  # Regression collinearity diagnostics (a Coefficients table's "Collinearity
  # Statistics / Tolerance" and "/ VIF" columns). OLS4 has no match for
  # either (checked 2026-07-30).
  "tolerance"              = "tolerance (collinearity diagnostic)",
  "vif"                    = "variance inflation factor",
  # Rarer model-selection information criteria (seen in a GENLIN distribution-
  # comparison table). OLS4 has AIC/BIC/AICC/DIC (already mapped) but no
  # match for either (checked 2026-07-30); both are AIC-family variants with
  # a different penalty term, distinct enough from plain AIC/BIC to keep
  # separate rather than collapsing into those classes.
  "bozdoganIC"             = "Bozdogan information criterion",
  "hurvichTsaiIC"          = "Hurvich-Tsai information criterion"
)

# -- the one table of statistic names (.STAT_VOCAB) -----------------------------
# What a statistic's name stands for is written down here, in one table, for
# both of its uses:
#   * the TYPE of an output value: its identifier and label, read by
#     stato_type_column() and .spv_stato_type_label();
#   * its FAMILY (t, F, chisq, p, df, mean, meandiff, sd, ci_lower, ...): a
#     reported statistic is compared only with output values of its own
#     family, read by .stat_family() (R/match-reported.R).
# Before, the family was decided by a set of patterns in .stat_family() alone,
# a second vocabulary beside the keys below, and the two disagreed (S-3, S-13).
#
# The table has two kinds of rows, written in the two listings below and put
# together in .STAT_VOCAB:
#   1. KEY rows (.STAT_VOCAB_KEY_ROWS): a label exactly as a result table
#      prints it (lower-cased), the identifier of the statistic it names, and
#      its family.
#   2. PATTERN rows (.STAT_VOCAB_PATTERN_ROWS): a regular expression and the
#      family of a name it fits, for the names no list of keys can hold: what
#      a paper writes ("Cohen's d", "95% CI", "t-test") and headers a reader
#      has not met before.
# .stat_family() documents the order in which the rows are tried.

# KEY rows: three texts per row.
#   key         the label, lower-cased, as stato_type_column() looks it up.
#               Multiple spellings can name the same statistic ("sd", "std.
#               deviation").
#   identifier  "STATO:<number>", a class of STATO (its label is in
#               .STATO_LABELS), or "mcSTAT:<term>", a term minted by metacheck
#               (its label is in .MC_STAT_LABELS). A key has one identifier.
#   family      the family of a value with this label, or NA when it has
#               none. The families are those the patterns gave each key when
#               the table was made (S-13), but for the keys whose family was
#               decided anew (S-17): the keys that had a wrong one from a wide
#               pattern, the spellings of a statistic that had none while
#               other spellings of it had one ("r square" beside "r2", "std
#               err" beside "se"), and the keys that had a family only through
#               the label of their type ("sig.", "num df", "pholm"), so that a
#               header "Sig." of a table in a paper is read as a p-value too.
#               121 of the 344 keys have none.
.STAT_VOCAB_KEY_ROWS <- c(
  # ---- keys of a STATO class --------------------------------------------------
  # test statistics
  "t", "STATO:0000176", "t",
  "f", "STATO:0000282", "F",
  "\u03c7\u00b2", "STATO:0000030", "chisq",   # chi-square symbol
  "chi-squared", "STATO:0000030", "chisq",
  "chi-square", "STATO:0000030", "chisq",
  "z", "STATO:0000376", "z",
  # p-values
  "p", "STATO:0000700", "p",
  "p-value", "STATO:0000700", "p",
  # degrees of freedom
  "df", "STATO:0000069", "df",
  "hypothesis df", "STATO:0000069", "df",   # SPSS GLM Multivariate Tests
  "error df", "STATO:0000069", "df",
  "\u03b4df", "STATO:0000069", "df",   # "\u0394df" beside "\u0394\u03c72", the difference of two models
  "\u03b4 df", "STATO:0000069", "df",
  "df1", "STATO:0000498", "df1",
  "df2", "STATO:0000527", "df2",
  "num df", "STATO:0000498", "df1",
  "den df", "STATO:0000527", "df2",
  # oneway.test()'s Welch one-way test prints its own denominator df header as
  # "denom df", not "den df" -- a distinct literal string from the other df
  # keys above (stato_type_column() looks up an exact, case-folded key with no
  # fuzzy matching), so it needs its own entry rather than relying on "den df".
  "denom df", "STATO:0000527", "df2",
  # effect sizes
  "cohen's d", "STATO:0000618", "d",
  "hedges' g", "STATO:0000319", "g",
  "hedges's g", "STATO:0000319", "g",
  "glass' delta", "STATO:0000320", NA,
  "\u03b7\u00b2", "STATO:0000317", "eta2",   # eta-squared
  "\u03c9\u00b2", "STATO:0000318", "omega2",   # omega-squared
  "odds ratio", "STATO:0000182", "or",
  "or", "STATO:0000182", "or",   # heading of a table in a paper
  "aor", "STATO:0000182", "or",   # adjusted odds ratio
  "exp(b)", "STATO:0000182", "or",   # SPSS logistic regression's own label
  # descriptives / dispersion
  "mean", "STATO:0000401", "mean",
  "sd", "STATO:0000684", "sd",
  "std. deviation", "STATO:0000684", "sd",
  "standard deviation", "STATO:0000684", "sd",
  "variance", "STATO:0000643", NA,
  "se", "STATO:0000037", "se",
  "standard error", "STATO:0000037", "se",
  "std. error", "STATO:0000037", "se",
  "n", "STATO:0000088", "n",
  "n / valid", "STATO:0000088", "n",   # SPSS Frequencies' own compound label
  "n / missing", "STATO:0000047", NA,   # a count of ABSENT cases, not sample size
  # correlation
  "r", "STATO:0000280", "r",
  "pearson's r", "STATO:0000280", "r",
  "pearson correlation", "STATO:0000280", "r",   # SPSS Correlations table's own label
  "correlation", "STATO:0000142", "r",   # Paired Samples Correlations' own label
  "correlation coefficient", "STATO:0000142", "r",
  "correlated item-total correlation", "STATO:0000142", "r",   # reliability analysis
  "corrected item-total correlation", "STATO:0000142", "r",
  # scipy.stats.linregress()'s printed field names (a LinregressResult repr,
  # read via .ipynb_stat_line() in R/stat-tables.R): "rvalue" is the same
  # Pearson's r the "r"/"pearson's r" keys above already map, just under
  # scipy's own field name. "slope"/"intercept" are verified STATO classes in
  # their own right (OLS4 search: "slope" -> STATO:0000656, "intercept" ->
  # STATO:0000657 -- general graph/line-fit quantities, not regression-specific
  # classes, but a semantic match for a fitted line's own slope/intercept).
  # "stderr" is linregress's name for the slope estimate's standard error --
  # distinct from the SAMPLE-MEAN standard error "se"/"standard error" already
  # map to (STATO:0000037) above, so it cannot reuse that key without a
  # category mismatch; OLS4 has no regression-slope-specific SE class, so this
  # uses the general "standard error of estimate" (STATO:0000562), verified as
  # the closest class whose own definition is explicitly quantity-agnostic
  # ("uncertainty associated with the estimate", not tied to a sample mean).
  "rvalue", "STATO:0000280", "r",
  "slope", "STATO:0000656", NA,
  "intercept", "STATO:0000657", NA,
  "stderr", "STATO:0000562", "se",
  # bayesian
  "bf\u2081\u2080", "STATO:0000266", "bf",   # BF10
  "bf\u2080\u2081", "STATO:0000266", "bf",   # BF01
  "bayes factor", "STATO:0000266", "bf",
  # R console-output spellings (summary(lm)/aov/anova/t.test/cor.test), so the
  # captured-R-output path types the same statistics as the JASP/jamovi path.
  "t value", "STATO:0000176", "t",   # lm/anova t column
  "z value", "STATO:0000376", "z",   # glm z column
  "f value", "STATO:0000282", "F",   # aov/anova F column
  "pr(>|t|)", "STATO:0000700", "p",   # lm p column
  "pr(>|z|)", "STATO:0000700", "p",   # glm p column
  # statsmodels' OLSResults/Logit/GLM .summary() printed text (parsed via the
  # shared .r_output_tables() fixed-width parser, R/r-output.R, reused as-is
  # for this Python output the same way .r_output_oneline() is reused for
  # bare scipy Result reprs) -- its OWN column spellings, different from R's
  # equivalent lm/glm output above ("coef" not "estimate", "std err" not
  # "std. error", bare "t"/"p>|t|" not "t value"/"pr(>|t|)"). Confirmed real
  # via a Zenodo-sampled notebook's OLS Regression Results table.
  "coef", "STATO:0000471", "b",   # generic estimate, same as R's "estimate"
  "std err", "STATO:0000037", "se",
  "p>|t|", "STATO:0000700", "p",   # OLS/WLS/GLS t-based p column
  "p>|z|", "STATO:0000700", "p",   # Logit/GLM z-based p column
  # statsmodels' .summary() KEY-VALUE header block (parsed by .ipynb_stat_kv(),
  # R/stat-tables.R -- a two-"Label: value"-pairs-per-line shape neither
  # .r_output_tables() nor .r_output_oneline() can parse, so it needs its own
  # extractor; see that function's own comment). Manuscript-reportable
  # model-fit statistics ("the model explained significant variance, R2 =
  # .84, F(6, 93) = 84.18, p < .001") that were previously not extracted at
  # all. Confirmed real and stable across two independently-sampled Zenodo
  # notebooks' OLS output.
  "r-squared", "STATO:0000564", "rsq",
  "f-statistic", "STATO:0000282", "F",
  "prob (f-statistic)", "STATO:0000700", "p",
  "log-likelihood", "STATO:0000550", NA,
  "no. observations", "STATO:0000088", "n",
  "df residuals", "STATO:0000069", "df",
  # "adj. r-squared" is METACHECK-minted (.MC_STAT_MAP's "adjustedRSquared" --
  # see .MC_STAT_LABELS's own comment on why OLS4 has no adjusted-R2 class),
  # not listed here; "df model" and "covariance type" have no verified STATO/
  # metacheck term and stay untyped nominal labels (df model is a model-level
  # PREDICTOR COUNT, not a test's own degrees of freedom -- reusing STATO:0000069
  # for it would be the same category error the file header warns against;
  # covariance type, e.g. "nonrobust"/"cluster"/"HC1", is a categorical
  # setting, not a statistic at all).
  "pr(>f)", "STATO:0000700", "p",   # aov/anova p column
  "pr(>chi)", "STATO:0000700", "p",
  "pr(>chisq)", "STATO:0000700", "p",
  "p value", "STATO:0000700", "p",
  # More R console-output spellings, from anova()/glm()/htest printouts.
  "deviance", "STATO:0000377", NA,
  "resid. dev", "STATO:0000377", NA,
  "resid. df", "STATO:0000069", "df",
  "res.df", "STATO:0000069", "df",
  "x-squared", "STATO:0000030", "chisq",
  # NOTE: R's htest objects print a bare "W", "S", "V" or "U" for the test
  # statistic, and which quantity that is depends entirely on the test that
  # produced it (W = Shapiro-Wilk's W after shapiro.test, but the rank sum after
  # wilcox.test). The header alone cannot disambiguate them, so they are NOT in
  # this table; they are resolved from the producing CALL instead, via
  # .STATO_BY_CALL below -- and stay tier-4 nominal when no call is known.
  # -- jamovi / JASP MACHINE column names --------------------------------------
  # The structured readers (.jasp_structured_tables / .jmv_structured_tables in
  # R/stat-tables.R) key columns on the format's own machine `name`, not the
  # rendered display title, because a title is often blank or cosmetic. Those
  # names are a different vocabulary from the titles mapped above ("se" not
  # "SE", "md" not "Mean Difference"), so they need their own entries or the
  # structured path would type far less than the HTML path did.
  # NOT typed at all, deliberately: `stat` is jamovi's generic test-statistic
  # column whose meaning changes per row (a t here, a U there), so ANY class --
  # STATO or metacheck -- would assert something the data does not support. It
  # stays tier-4 nominal. (`md`, `ss`, `ms` were previously untyped for want of
  # a STATO class; they are now metacheck-minted in .MC_STAT_MAP.)
  # ("se" is already mapped above, in the display-title block -- the lower-cased
  # lookup key is identical for both vocabularies, so it is not repeated here.)
  "num", "STATO:0000088", "n",   # N, jamovi descriptives
  # Adjusted p-values: all are p-values (the adjustment is a property of how it
  # was computed, not a different quantity), so all map to the p-value class.
  "pbonferroni", "STATO:0000700", "p",
  "pholm", "STATO:0000700", "p",
  "ptukey", "STATO:0000700", "p",
  "pscheffe", "STATO:0000700", "p",
  "pnone", "STATO:0000700", "p",
  "pvalue", "STATO:0000700", "p",
  "p.value", "STATO:0000700", "p",
  "pearson_p.value", "STATO:0000700", "p",
  "spearman_p.value", "STATO:0000700", "p",
  "pearson_estimate", "STATO:0000280", "r",   # Pearson's r
  "sample.size", "STATO:0000088", "n",
  # jamovi's ANOVA effect-size columns are named for the Greek letter alone;
  # `eta` there is eta-squared and `omega` is omega-squared (the un-squared
  # forms are not what jamovi reports). Generalized (`ges`) and PARTIAL
  # (`parteta`) eta-squared are DISTINCT quantities and are never folded in
  # here -- they get their own metacheck terms in .MC_STAT_MAP.
  "eta", "STATO:0000317", "eta2",
  "etasq", "STATO:0000317", "eta2",
  "omega", "STATO:0000318", "omega2",
  "omegasq", "STATO:0000318", "omega2",
  "lower", "STATO:0000196", "ci_lower",   # CI bound
  "upper", "STATO:0000196", "ci_upper",
  "cilower", "STATO:0000196", "ci_lower",
  "ciupper", "STATO:0000196", "ci_upper",
  "cilow", "STATO:0000196", "ci_lower",
  "cihig", "STATO:0000196", "ci_upper",
  "lower bound", "STATO:0000196", "ci_lower",
  "upper bound", "STATO:0000196", "ci_upper",
  "counts", "STATO:0000047", NA,
  "count", "STATO:0000047", NA,
  # jamovi anovaRM's Group Summary reports `n` (cases per group) beside `ex`,
  # the number of cases EXCLUDED from that group -- a count, so it takes the
  # count class. (Not the same as `missing`, which counts absent values within
  # a variable and is minted separately as metacheck:missingCount.)
  "ex", "STATO:0000047", NA,
  "pc", "STATO:0000639", NA,   # jamovi: percentage
  "cumpc", "STATO:0000639", NA,   # cumulative percentage
  "percent", "STATO:0000639", NA,   # SPSS Frequencies table
  "valid percent", "STATO:0000639", NA,
  "cumulative percent", "STATO:0000639", NA,
  "cumulative %", "STATO:0000639", NA,
  "marginal percentage", "STATO:0000639", NA,
  "frequency", "STATO:0000047", NA,   # SPSS Frequencies table's own count
  "total", "STATO:0000047", NA,   # a Frequencies table's own row total
  "total cases", "STATO:0000047", NA,
  "excluded cases", "STATO:0000047", NA,
  "forecasted cases", "STATO:0000047", NA,
  "newly created cases", "STATO:0000047", NA,
  "observed n", "STATO:0000047", NA,
  "expected n", "STATO:0000047", NA,
  "number of subjects", "STATO:0000047", NA,
  "number of positive values", "STATO:0000047", NA,
  "number of negative values", "STATO:0000047", NA,
  "number of zeros", "STATO:0000047", NA,
  "n of items", "STATO:0000047", NA,   # reliability analysis
  "numerator df", "STATO:0000498", "df1",
  "denominator df", "STATO:0000527", "df2",
  # -- SPSS (.spv) row-label spellings ----------------------------------------
  # A .spv table's statistic identity is a CELL VALUE in a "Statistics"-type
  # dimension column (e.g. a row with Statistics="Sig. (2-tailed)"), not a
  # column header the way JASP/jamovi/R report it -- see .spv_stato_type_row()
  # in R/stat-output.R, which looks these same maps up keyed on that cell
  # value instead of a header. SPSS's own phrasing rarely matches the header
  # spellings above verbatim, so its synonyms are collected here rather than
  # scattered across the file.
  "sig.", "STATO:0000700", "p",   # SPSS's own p-value label
  "sig. (2-tailed)", "STATO:0000700", "p",
  "sig. (1-tailed)", "STATO:0000700", "p",
  "sig(2-tailed)", "STATO:0000700", "p",   # truncated label with "..." stripped, real files
  "significance", "STATO:0000700", "p",
  "significance (2-tailed)", "STATO:0000700", "p",
  "significance(2-tailed)", "STATO:0000700", "p",
  "asymp. sig.", "STATO:0000700", "p",
  "asymp. sig. (2-sided)", "STATO:0000700", "p",
  "approx. sig.", "STATO:0000700", "p",   # nonparametric tests
  "sig. of change", "STATO:0000700", "p",   # stepwise regression's own p
  "hypothesis test / wald chi-square", "STATO:0000584", "chisq",
  "wald chi-square", "STATO:0000584", "chisq",
  "std. error mean", "STATO:0000037", "se",   # one-sample statistics table
  "std error mean", "STATO:0000037", "se",   # UCLA-documented no-period variant
  "std. error of mean", "STATO:0000037", "se",
  "std. error of skewness", "STATO:0000037", "se",
  "std. error of kurtosis", "STATO:0000037", "se",
  "std. error difference", "STATO:0000648", "se",
  "std error difference", "STATO:0000648", "se",
  "std. error diff", "STATO:0000648", "se",   # truncated column heading, real files
  "std. error of the estimate", "STATO:0000037", "se",
  "standard error of predicted value", "STATO:0000037", "se",
  "covpar standard error", "STATO:0000037", "se",   # mixed-model covariance param SE
  "observed power", "STATO:0000200", NA,
  "eta squared", "STATO:0000317", "eta2",
  "approx. chi-square", "STATO:0000030", "chisq",
  "approximate chi-square", "STATO:0000030", "chisq",
  "degrees of freedom", "STATO:0000069", "df",   # spelled-out df, several real files
  "asymptotic significance", "STATO:0000700", "p",
  "r square", "STATO:0000564", "rsq",
  "r square change", "STATO:0000564", "rsq",   # hierarchical regression's own step-change R2
  "squared multiple correlation", "STATO:0000564", "rsq",   # reliability analysis
  "-2 log likelihood", "STATO:0000550", NA,
  "-2 restricted log likelihood", "STATO:0000550", NA,
  "akaike ic", "STATO:0000325", NA,   # a shorter real-file spelling
  "bayesian ic", "STATO:0000327", NA,
  "f change", "STATO:0000282", "F",   # hierarchical regression's own step-change F
  "one-sided p", "STATO:0000700", "p",
  "two-sided p", "STATO:0000700", "p",
  "significance f change", "STATO:0000700", "p",
  "levene statistic", "STATO:0000282", "F",   # Levene's test is itself an F-test
  "t statistic", "STATO:0000176", "t",
  "% of variance", "STATO:0000587", NA,
  # Contingency-table cells, surfaced by the wide->long pivot. The row/column/
  # total percentages differ only in their DENOMINATOR, which the row label
  # ("% within row" etc.) already records, so all three take the percentage
  # class rather than three near-identical minted terms.
  "pcrow", "STATO:0000639", NA,
  "pccol", "STATO:0000639", NA,
  "pctot", "STATO:0000639", NA,
  "coefficient", "STATO:0000565", "b",
  "b", "STATO:0000565", "b",   # SPSS regression Coefficients table
  "estimate", "STATO:0000471", "b",
  "est", "STATO:0000471", "b",
  # Descriptives, as jamovi's Descriptives table names them (surfaced by the
  # wide->long pivot in .jmv_pivot_wide_descriptives()).
  "mode", "STATO:0000033", NA,
  "range", "STATO:0000035", NA,
  "skew", "STATO:0000068", NA,
  "skewness", "STATO:0000068", NA,
  "kurt", "STATO:0000178", NA,
  "kurtosis", "STATO:0000178", NA,
  "min", "STATO:0000150", NA,
  "minimum", "STATO:0000150", NA,
  "max", "STATO:0000151", NA,
  "maximum", "STATO:0000151", NA,
  "iqr", "STATO:0000164", NA,
  "interquartile range", "STATO:0000164", NA,   # SPSS's own spelled-out label
  "eigenvalue", "STATO:0000566", NA,
  "s.e.", "STATO:0000037", "se",   # SPSS's abbreviated standard error
  "5% trimmed mean", "STATO:0000163", NA,
  "score", "STATO:0000560", NA,
  "wald", "STATO:0000584", NA,   # bare form, alongside "wald chi-square"
  # seSkew / seKurt are standard ERRORS of those statistics, so they take the
  # standard-error class rather than the skewness/kurtosis class.
  "seskew", "STATO:0000037", "se",
  "sekurt", "STATO:0000037", "se",
  # R-squared aliases. Adjusted R2 is a DIFFERENT quantity and has no STATO
  # class; it is minted as metacheck:adjustedRSquared in .MC_STAT_MAP instead.
  "r2", "STATO:0000564", "rsq",
  "r\u00b2", "STATO:0000564", "rsq",
  "rsq", "STATO:0000564", "rsq",
  # Aliases of already-verified classes -- no new terms needed, these are just
  # the other spellings JASP/jamovi/R emit for the same quantity.
  "pval", "STATO:0000700", "p",
  "p_value", "STATO:0000700", "p",
  "cil", "STATO:0000196", "ci_lower",
  "ciu", "STATO:0000196", "ci_upper",
  "ci.lower", "STATO:0000196", "ci_lower",
  "ci.upper", "STATO:0000196", "ci_upper",
  "ciles", "STATO:0000196", "ci_lower",
  "ciues", "STATO:0000196", "ci_upper",
  "lower.cl", "STATO:0000196", "ci_lower",
  "upper.cl", "STATO:0000196", "ci_upper",
  # Emitted by the object-capture path (R/r-capture.R) for an htest's conf.int.
  "conf.low", "STATO:0000196", "ci_lower",
  "conf.high", "STATO:0000196", "ci_upper",
  # cor.test's `estimate` is named for the coefficient it computed: "cor" for
  # Pearson, "rho" for Spearman, "tau" for Kendall. The first two have their own
  # STATO classes; Kendall's tau has none (OLS4 returns no match) and is minted.
  "cor", "STATO:0000280", "r",
  "rho", "STATO:0000201", "rho",
  "spearman_estimate", "STATO:0000201", "rho",
  # prop.test names its estimates "prop 1", "prop 2", ...; each is a proportion,
  # which is a percentage on a 0-1 scale.
  "prop 1", "STATO:0000639", NA,
  "prop 2", "STATO:0000639", NA,
  "d", "STATO:0000618", "d",
  "cohen d", "STATO:0000618", "d",
  "beta", "STATO:0000565", "beta",
  "std.all", "STATO:0000565", "beta",
  "standardized coefficient", "STATO:0000565", "beta",
  "stdcoef", "STATO:0000565", "beta",   # stdCoef.merMod()'s column name
  "chisq", "STATO:0000030", "chisq",
  "x2", "STATO:0000030", "chisq",
  "bf01", "STATO:0000266", "bf",
  "var", "STATO:0000643", NA,
  "std", "STATO:0000684", "sd",
  "stdev", "STATO:0000684", "sd",
  "n_obs", "STATO:0000088", "n",
  "nobs", "STATO:0000088", "n",
  # `length` as an aggregating FUN (aggregate(y ~ g, d, length)) counts the
  # cases per group, i.e. a group N.
  "length", "STATO:0000088", "n",
  # These three DO have STATO classes (verified), so they are typed here rather
  # than minted in .MC_STAT_MAP below.
  "likerat", "STATO:0000409", NA,
  "likelihood ratio", "STATO:0000409", NA,
  "es", "STATO:0000085", "d",
  "effect size", "STATO:0000085", "d",
  # jamovi's `sed` in a t-test table is the SE of the difference between two
  # independent means, which is exactly STATO:0000648 (the narrower
  # "between independent proportions" class, 0000649, does not apply here).
  "sed", "STATO:0000648", "se",
  # jamovi Bayesian tables: BFM is a Bayes factor like the BF10/BF01 subscripted
  # forms already mapped above (the subscript names which hypothesis pair is
  # being compared, not a different quantity).
  "bfm", "STATO:0000266", "bf",
  "bf10", "STATO:0000266", "bf",
  # Model / inclusion probabilities in a Bayesian model comparison. The
  # conditioned-on-data forms are POSTERIOR probabilities; the unconditioned
  # P(M) / P(incl) / P(excl) are the PRIORS the analysis started from, which is
  # a different quantity and takes the prior-probability class.
  "p(m|data)", "STATO:0000703", NA,
  "p(incl|data)", "STATO:0000703", NA,
  "p(excl|data)", "STATO:0000703", NA,
  "posterior odds", "STATO:0000703", NA,
  "p(m)", "STATO:0000702", NA,
  "p(incl)", "STATO:0000702", NA,
  "p(excl)", "STATO:0000702", NA,
  "prior odds", "STATO:0000702", NA,
  # -- JASP machine/column names ---------------------------------------------
  # JASP's structured analyses.json uses its own column names, a third
  # vocabulary alongside the display titles and jamovi's machine names.
  "bf", "STATO:0000266", "bf",
  "bfinclusion", "STATO:0000266", "bf",
  "bf<sub>inclusion</sub>", "STATO:0000266", "bf",
  "dof", "STATO:0000069", "df",
  "dfone", "STATO:0000498", "df1",
  "dftwo", "STATO:0000527", "df2",
  "fstat", "STATO:0000282", "F",
  "chi", "STATO:0000030", "chisq",
  "qstat", "STATO:0000030", "chisq",
  "pvl", "STATO:0000700", "p",
  "tukey", "STATO:0000700", "p",   # JASP post-hoc: Tukey-adjusted p
  "t.ratio", "STATO:0000176", "t",
  "etapart", "STATO:0000317", "eta2",
  "valid", "STATO:0000088", "n",   # JASP Descriptives: N valid
  "coefofvariation", "STATO:0000236", NA,
  "aic", "STATO:0000325", NA,
  "bic", "STATO:0000327", NA,
  "dev", "STATO:0000377", NA,
  # CI bounds, in JASP's several spellings.
  "lowerci", "STATO:0000196", "ci_lower",
  "upperci", "STATO:0000196", "ci_upper",
  "lowercilocationparameter", "STATO:0000196", "ci_lower",
  "uppercilocationparameter", "STATO:0000196", "ci_upper",
  "ciupp", "STATO:0000196", "ci_upper",   # ("cilow" already mapped above)
  "lb", "STATO:0000196", "ci_lower",
  "ub", "STATO:0000196", "ci_upper",
  # CI bounds, psychometric::CI.Rsq()'s spelling ("LCL"/"UCL" columns).
  "lcl", "STATO:0000196", "ci_lower",
  "ucl", "STATO:0000196", "ci_upper",
  # "stdse"/"SErsq": the standard error of a STANDARDISED coefficient (the
  # widely copied stdCoef.merMod() lme4 helper's column name) and of an R2
  # estimate (psychometric::CI.Rsq()'s column name) -- both are still a
  # standard error, the same quantity "se"/"standard error" above already
  # name; these are just the literal headers those two specific functions
  # print, which do not contain either recognised substring.
  "stdse", "STATO:0000037", "se",
  "sersq", "STATO:0000037", "se",
  # ---- keys of a metacheck-minted term (see .MC_STAT_LABELS) ------------------
  "ss", "mcSTAT:sumOfSquares", NA,
  "sum of squares", "mcSTAT:sumOfSquares", NA,
  "sum sq", "mcSTAT:sumOfSquares", NA,
  "sumsq", "mcSTAT:sumOfSquares", NA,
  # R's anova() spellings for the same quantity.
  "rss", "mcSTAT:sumOfSquares", NA,
  "sum of sq", "mcSTAT:sumOfSquares", NA,
  "ms", "mcSTAT:meanSquare", NA,
  "mean square", "mcSTAT:meanSquare", NA,
  "mean sq", "mcSTAT:meanSquare", NA,
  "meansq", "mcSTAT:meanSquare", NA,
  "parteta", "mcSTAT:partialEtaSquared", "eta2",
  "partialeta", "mcSTAT:partialEtaSquared", "eta2",
  "partial eta squared", "mcSTAT:partialEtaSquared", "eta2",   # SPSS's own spelling
  "etasqp", "mcSTAT:partialEtaSquared", "eta2",
  "ges", "mcSTAT:generalizedEtaSquared", "eta2",
  "etasqg", "mcSTAT:generalizedEtaSquared", "eta2",
  "md", "mcSTAT:meanDifference", "meandiff",
  "mean difference", "mcSTAT:meanDifference", "meandiff",
  "meandiff", "mcSTAT:meanDifference", "meandiff",
  # The "Mean" under "Paired Differences" in the paired t-test table of SPSS
  # is the mean of the differences, not the mean of a group, which its last
  # part alone would say.
  "paired differences / mean", "mcSTAT:meanDifference", "meandiff",
  "median", "mcSTAT:median", "median",
  "med", "mcSTAT:median", "median",
  "quart1", "mcSTAT:quantile", NA,
  "quart2", "mcSTAT:quantile", NA,
  "quart3", "mcSTAT:quantile", NA,
  "quant1", "mcSTAT:quantile", NA,
  "quant2", "mcSTAT:quantile", NA,
  "quant3", "mcSTAT:quantile", NA,
  "quantile", "mcSTAT:quantile", NA,
  "missing", "mcSTAT:missingCount", NA,
  "n_missing", "mcSTAT:missingCount", NA,
  "system-missing", "mcSTAT:missingCount", NA,   # SPSS's own qualifier for the same count
  "user-missing", "mcSTAT:missingCount", NA,
  "sw", "mcSTAT:shapiroWilkW", NA,
  "shapiro-wilk w", "mcSTAT:shapiroWilkW", NA,
  "chisqcorr", "mcSTAT:correctedChiSquared", "chisq",
  "ar2", "mcSTAT:adjustedRSquared", "rsq",
  "adj. r\u00b2", "mcSTAT:adjustedRSquared", "rsq",
  "adjusted r\u00b2", "mcSTAT:adjustedRSquared", "rsq",
  "adjusted r square", "mcSTAT:adjustedRSquared", "rsq",   # SPSS's own spelling
  "adj. r-squared", "mcSTAT:adjustedRSquared", "rsq",   # statsmodels' .summary() spelling
  "noncent. parameter", "mcSTAT:noncentralityParameter", NA,
  "nagelkerke r square", "mcSTAT:nagelkerkeRSquared", NA,
  "cox & snell r square", "mcSTAT:coxSnellRSquared", NA,
  "cronbach's alpha", "mcSTAT:cronbachsAlpha", "alpha",
  "cronbachs alpha", "mcSTAT:cronbachsAlpha", "alpha",   # no-apostrophe real-file spelling
  "cronbachs alpha if item deleted", "mcSTAT:cronbachsAlpha", "alpha",
  "mcdonald omega", "mcSTAT:mcdonaldsOmega", NA,
  "mcdonald omega if item deleted", "mcSTAT:mcdonaldsOmega", NA,
  "scale variance if item deleted", "mcSTAT:scaleVarianceIfDeleted", NA,
  "scale mean if item deleted", "mcSTAT:scaleMeanIfDeleted", NA,
  "quasi likelihood under independence model criterion (qic)", "mcSTAT:qic", NA,
  "corrected quasi likelihood under independence model criterion (qicc)", "mcSTAT:qic", NA,
  "bias", "mcSTAT:bootstrapBias", NA,   # already Bootstrap-prefix-stripped
  "tolerance", "mcSTAT:tolerance", NA,
  "vif", "mcSTAT:vif", NA,
  "bozdogan ic", "mcSTAT:bozdoganIC", NA,
  "hurvich tsai ic", "mcSTAT:hurvichTsaiIC", NA,
  "expected", "mcSTAT:expectedCount", NA,
  "expected count", "mcSTAT:expectedCount", NA,
  "mauch", "mcSTAT:mauchlyW", NA,
  "mauchly's w", "mcSTAT:mauchlyW", NA,
  # NOTE: these two keys are only the EPSILON when they stand alone (a Tests of
  # Sphericity column). As a bracket suffix -- ss[gg], p[hf] -- they name the
  # correction applied to another statistic, and .stato_strip_variant() strips
  # them before lookup, so that case never reaches here.
  "gg", "mcSTAT:greenhouseGeisserEpsilon", NA,
  "hf", "mcSTAT:huynhFeldtEpsilon", NA,
  "icc", "mcSTAT:intraclassCorrelation", NA,
  "intraclass correlation", "mcSTAT:intraclassCorrelation", NA,   # SPSS's own spelled-out label
  "sum", "mcSTAT:sum", NA,
  # Only the explicit "error %" spelling: a bare "err"/"error" also appears in
  # jamovi's t-test tables, where it is not this quantity.
  "error %", "mcSTAT:bayesFactorError", NA,
  "tau", "mcSTAT:kendallTau", NA
)

# PATTERN rows: three texts per row.
#   pattern   a regular expression, tried on the lower-cased name
#   family    the family of a name the pattern fits; NA says that such a name
#             has no family, and stands above a wider pattern that would give
#             it a wrong one ("Schwarz's Bayesian Criterion (BIC)" is not a
#             Bayes factor)
#   tried on  "as written": the name with its jamovi bracket (stat[stud]);
#             "without bracket": the name after .stato_strip_variant() took a
#             trailing [..] off (p[hf] -> p, df[stud] -> df, es[stud] -> es),
#             since every such bracket but the one of "stat" names a
#             correction or variant of the SAME quantity.
# The ORDER of the rows matters: the first pattern that fits decides, so a
# narrow pattern stands above a wide one that would also fit ("pr(>f)" is a
# p-value and must be seen before the F row; "std. error" before "mean").
.STAT_VOCAB_PATTERN_ROWS <- c(
  # jamovi's t-test tables name their primary test-statistic column literally
  # "stat", with the bracket naming WHICH test produced it (not a correction
  # of the same quantity) -- see stato_type_column()'s identical handling for
  # the full justification. These two rows are tried on the name as written,
  # BEFORE the bracket is taken off, which would otherwise reduce "stat[stud]"
  # to the unmapped bare "stat" and lose the one thing that says what it is.
  "^stat\\[(stud|welc)\\]$", "t", "as written",
  "^stat\\[mann\\]$", "W", "as written",
  # The effect size jamovi gives with a Mann-Whitney test is the rank-biserial
  # correlation, not the Cohen's d that "es" is with its other brackets.
  "^es\\[mann\\]$", NA, "as written",
  # Stata heads the two columns of an interval "[95% conf. interval]": the
  # whole name is in a bracket, which would be taken off as a jamovi variant
  # and leave nothing.
  "^\\[[0-9.]+ ?% conf\\. interval\\]$", "ci", "as written",
  # Pr(>F) / Pr(>|t|) / Pr(>|z|) / Pr(>Chi) are ALWAYS a p-value column --
  # R's anova()/aov()/summary() print the test statistic the p-value belongs
  # to inside the parens (">F" for an F-test row, ">|t|" for a coefficient
  # row, ...), but that names which test the p-value IS FOR, not the
  # p-value's own type. This must be checked BEFORE the F/t/chisq anchor
  # rows below, or "Pr(>F)" is claimed by the F row and typed family "F" --
  # which silently blocks the reported p from ever matching it (val_in()'s
  # type-gate requires a "p"-family cell), even though the exact right value
  # sits at the exact right site. Confirmed against a real corpus paper: an
  # aov() table's own "F value"/"Pr(>F)" pair at one test_id, where F matched
  # but p never could, until p-value recognition moved first.
  # "pval" is metafor::rma()'s own column name (its "Model Results" table
  # header), confirmed by reproducing rma()'s real print output -- no space,
  # hyphen, or "Pr(>" wrapper.
  # "p.value", "p_value" and "pvalue" are the names broom, JASP and scipy
  # give a p-value; JASP's "pearson_p.value" is the p-value of a
  # correlation, and was taken for the correlation itself by the "pearson"
  # row further down.
  # "Prob > chi2" is the p-value Stata prints beside a chi-squared statistic;
  # it was taken for the statistic itself by the "chi" row further down.
  # "Prob > F" and "P>t" are Stata's too; "p.adj", "p adj" and "padj" are
  # the adjusted p-values of rstatix, TukeyHSD() and DESeq2, "p-val" and
  # "p-unc" those of pingouin. "Sig." is the p-value of SPSS in all its
  # labels ("Exact Sig. (2-sided)", "Asymp. Sig. (2-tailed)", "Sig. F
  # Change"), of which only some are keys.
  # A heading read from a formula has spaces around its sign ("Pr( > |t|)"),
  # and some papers shorten it to "p(>|t|)"; "P(>0)" is a posterior
  # probability and is left out.
  paste0("^p$|^pval$|p-value|p value|p[._]value$|^pvalue$|pr ?\\( ?>",
         "|^p ?\\( ?> ?(\\||[tzf] ?\\)|chi|\u03c7)",
         "|^p(rob)? ?> ?(\\|?[tz]\\|?|f|chi2?)($|[^a-z])",
         "|^p[. _-]?adj$|^p-val$|^p-unc$|(^|[^a-z])sig\\."), "p", "without bracket",
  # A standalone reported "df = X" (extract-tests.R's own .TEST_SATELLITES
  # lists "df" as valid outside the t(df)/F(df1,df2) parenthetical form), and
  # jamovi's df[stud] once its bracket is off.
  # "df1"/"df2" are the anchor's OWN parenthetical df, once split by
  # .norm_df() (an F-test's "F(2, 2159)" -> numerator/denominator) -- kept
  # as a SEPARATE, narrower family from generic "df" because the output
  # side genuinely distinguishes them too (df1 -> STATO:0000498 "numerator
  # degrees of freedom", df2 -> STATO:0000527 "denominator", both distinct
  # STATO classes from the generic df/STATO:0000069): a numerator df of 2
  # must never be allowed to match a denominator-df cell that also happens
  # to equal 2.
  # "NumDF"/"DenDF" (lmerTest) and "numDF"/"denDF" (nlme) are the two
  # degrees of freedom of an F-test in R's anova() of a mixed model.
  "^df1$|^numdf$", "df1", "without bracket",
  "^df2$|^dendf$", "df2", "without bracket",
  # "Chi Df" is the degrees of freedom of the chi-squared test in R's
  # anova() of two mixed models, and was a chi-squared statistic by the "chi"
  # row further down.
  "^df$|^chi[ .]df$", "df", "without bracket",
  # "tval" and "zval" are metafor::rma()'s (#648)
  "^t($| |-|value|stat)|^tval$", "t", "without bracket",
  "^student's t$", "t", "without bracket",
  "t-?test|student'?s t", "t", "without bracket",
  "^f($| |-|value| change)", "F", "without bracket",
  "\\banova\\b|f-?test", "F", "without bracket",
  "chi|\u03c7|x-squared|x\u00b2|goodness of fit", "chisq", "without bracket",
  # "Est./S.E." is the column of Mplus that holds the z of each estimate.
  "^z($|[ -]?(value|score|statistic)| )|^zval$|^wald z$|^est\\./s\\.e\\.$", "z", "without bracket",
  # The W that R's wilcox.test() prints for two independent samples is the U
  # of the Mann-Whitney test, which is what SPSS ("Mann-Whitney U"), jamovi
  # (stat[mann]) and most papers ("U = 312") call it. They are one family,
  # named "W", so that a reported U can be found in any of these outputs; as
  # a family of its own, "U" fitted no output value at all.
  "^w$|^u$|wilcoxon|mann-whitney", "W", "without bracket",
  "^q$", "Q", "without bracket",
  # "es" bare is jamovi's own t-test "Effect Size" column name (its own
  # bracket-tag, e.g. es[stud], is taken off like every other jamovi
  # variant suffix) -- jamovi's effect-size column defaults to Cohen's d and
  # the key "es" above is an effect size estimate unconditionally, so typing
  # it "d" for matching is the same assumption already made on the
  # display-typing side, not a new one. Confirmed against a real corpus
  # paper: a ttestOneS table's es[stud] value rounded exactly to the
  # manuscript's own reported Cohen's d.
  # JASP heads the standard error and the confidence interval of Cohen's d
  # "SE Cohen's d" and "95% CI for Cohen's d"; neither is the d itself.
  "^se cohen'?s d$", "se", "without bracket",
  "^[0-9.]+ ?% ci for cohen'?s d$", "ci", "without bracket",
  # "Cohens_d" (effectsize), "cohen-d" (pingouin) and "Cohen d" are Cohen's
  # d without the apostrophe or with another sign between the words.
  "cohen'?s?[ _-]d|^d$|^ds$|^es$|effect size", "d", "without bracket",
  # A paper writes Hedges' g as "g = 0.41".
  "hedge|^g$", "g", "without bracket",
  # "mean of the differences" is what R's paired t-test prints: a mean
  # difference, which the paper reports as one, not a group mean
  "mean difference|^mean of the differences$|^md$", "meandiff", "without bracket",
  "^median|^med$", "median", "without bracket",
  # "(^|[^a-z])eta": an unanchored "eta" wrongly matched INSIDE "beta" (b-ETA)
  # and "meta", so every reported beta was mistyped as eta-squared and could
  # never match a real beta cell. Requiring the character before "eta" to be
  # either the string start or a non-letter excludes both without needing a
  # regex word-boundary (which "beta" would still satisfy, since b is itself
  # a word character adjacent to "eta" with no boundary between them).
  "\u03b7|\u03b7p\u00b2|(^|[^a-z])eta", "eta2", "without bracket",
  # McDonald's omega is a reliability coefficient, not omega-squared.
  "mcdonald", NA, "without bracket",
  "\u03c9|omega", "omega2", "without bracket",
  "odds", "or", "without bracket",
  "^rb$|rank.?biserial|biserial", "rb", "without bracket",
  # The Bayesian information criterion ("Bayesian (BIC)", "Schwarz's Bayesian
  # Criterion (BIC)") is not a Bayes factor.
  "(^|[^a-z])bic([^a-z]|$)|bayesian (information )?criterion", NA, "without bracket",
  "bf|bayes", "bf", "without bracket",
  # An intraclass correlation is not Pearson's r.
  "intraclass", NA, "without bracket",
  "^r$|correlation|pearson|^rs$", "r", "without bracket",
  "^rho|^\u03c1|spearman", "rho", "without bracket",
  # "stdcoef" is the common column name a hand-written standardisation helper
  # gives a standardised coefficient (e.g. the widely copied stdCoef.merMod()
  # snippet for lme4 models, which has no built-in standardised-beta output);
  # it names the same quantity as "beta"/"standardized" without either word
  # in it, so it needs its own case rather than relying on the substring
  # checks to catch it.
  # The standard error stands above the three coefficient rows: "Std. Error
  # of the Estimate" and "Coefficients Std. Error" name a standard error, and
  # were an estimate by the words "estimate" and "standardi" in them.
  # "Std. err." (Stata), "Std.Err" (lavaan) and "std.error" (broom) are the
  # same two words with other points and spaces.
  "^se$|std\\. error|standard error|^std\\.? ?err(or)?\\.?$", "se", "without bracket",
  # "unstandardi" is tried before "standardi", which is part of it: an
  # "Unstandardized B" was a standardised coefficient.
  "unstandardi", "b", "without bracket",
  # (\u00df, the German sharp s, is typed for beta in 89 table columns)
  "^[\u03b2\u00df]|beta|standardi|^std\\.?coef$", "beta", "without bracket",
  # "Coef." is Stata's heading of the coefficients (the key "coef" with a
  # point).
  "^b$|estimate|^est\\.$|^coeff?\\.?$|^coefficients$", "b", "without bracket",
  # "mean of x" and "mean in group a" are the estimates t.test() prints
  "^m$|^mean$|^mean (of|in group) ", "mean", "without bracket",
  "^sd$|std\\. dev", "sd", "without bracket",
  "^n$|^ns$|sample size", "n", "without bracket",
  "^\u03b1|alpha|cronbach", "alpha", "without bracket",
  # R-squared / marginal-conditional R2 (MuMIn::r.squaredGLMM() prints
  # "R2m"/"R2c"; psychometric::CI.Rsq() prints "Rsq" for the point estimate).
  "^r ?2m?c?$|^rsq$|r-?squared|r sq(uared)?$", "rsq", "without bracket",
  # CI bounds: the reporting side writes "95% CI"/"lower"/"upper"/"interval";
  # the output side (psychometric::CI.Rsq() and similar) prints the bound
  # names "LCL"/"UCL" bare, with no "lower"/"upper" substring, so those are
  # matched explicitly. ci_lower/ci_upper are .norm_interval()'s own component
  # names for a reported bracketed CI ("[.16, .29]") split into two bounds.
  # "conf.low"/"conf.high" are broom::tidy()'s (and broom.mixed's) own bound
  # names -- extremely common in modern tidyverse-style R analysis code -- and
  # neither contains "lower"/"upper"/"ci"/"interval", so without this explicit
  # case every broom-derived CI bound had no family and could never match,
  # confirmed against a real corpus paper whose Experiment2.R output carried
  # conf.low/conf.high at the exact site its reported CI should have matched.
  # "ci.lb"/"ci.ub" are metafor::rma()'s own bound names (its "Model Results"
  # table header), confirmed by reproducing rma()'s real print output.
  # "cilow"/"cihig" are jamovi's OWN bound names (no separator at all between
  # "ci" and "low"/"hig") -- confirmed against a real corpus paper's .omv
  # t-test output. None of these contain "lower"/"upper"/"ci_"/"conf" with a
  # separator, so without these explicit cases each fell through to the
  # GENERIC "ci" row at the end (since "ci.lb"/"cilow" both still contain
  # the substring "ci") -- and a generic "ci"-typed output cell can NEVER
  # match a reported CI bound, because .norm_interval() (the reporting side)
  # always splits a bracketed CI into the SPECIFIC ci_lower/ci_upper
  # families, never the generic "ci"; the strict type-gate in
  # match_reported_output()'s val_in() requires an EXACT family match, so a
  # bound typed only "ci" was invisible to every reported CI regardless of
  # its actual value.
  # "cil"/"ciu"/"ciles"/"ciues" are jamovi's OWN bound names once the bracket
  # is off (cil[stud] -> "cil", ciles[stud] -> "ciles") -- jamovi's t-test
  # table can report a CI on BOTH the mean difference (cil/ciu) AND the effect
  # size (ciles/ciues: "ci [for the] es") as two DIFFERENT intervals in the
  # same table, confirmed against a real corpus paper's ttestOneS output
  # (cil/ciu = [0.34, 0.56] around md=0.45; ciles/ciues = [0.35, 0.59] around
  # es=0.47 -- visibly not the same interval). A manuscript's single reported
  # "95% CI = [x, y]" gives no way to tell which of the two it names, so both
  # map to the same ci_lower/ci_upper family and val_in() tries either
  # candidate -- matching whichever one the reported bound actually equals,
  # rather than silently picking one and missing the CI whenever it was the
  # other.
  # "lower"/"upper" (effsize::cohen.d(), JASP), "Lower Bound"/"Upper Bound"
  # (SPSS), "ci.lower"/"ci.upper" (lavaan), "lower.CL"/"upper.CL" (emmeans),
  # "lb"/"ub", "lowerCI..."/"upperCI..." and "ciupp" (JASP) name a bound in
  # full, and went to the general "ci" family below, which never matches.
  # A bound written with the level or the words of the interval beside it
  # ("95% CI Lower", "Lower 95% CI", "95% Confidence Interval Upper", "Lower
  # 2.5%") and effectsize's "CI_low"/"CI_high" went to the general "ci"
  # family for the same reason.
  # "lwr"/"upr" (predict(), TukeyHSD()), "2.5 %"/"97.5 %" (confint()) and
  # "asymp.LCL"/"asymp.UCL" (emmeans) had no family at all.
  paste0("^lcl$|^ci_?lower$|^conf\\.?low$|^ci\\.lb$|^cilow$|^cil$|^ciles$",
         "|^lower([ .]?(bound|ci|cl))?$|^ci\\.lower$|^lb$|^lowerci",
         "|^ci[ _.]low$|^ci lower$|^[0-9.]+ ?% (ci|confidence interval) lower( bound)?$",
         "|^lower [0-9.]+ ?%( ?(ci|confidence interval))?$",
         "|^lwr$|^2\\.5 ?%$|^asymp\\.lcl$"), "ci_lower", "without bracket",
  paste0("^ucl$|^ci_?upper$|^conf\\.?high$|^ci\\.ub$|^cihig?h?$|^ciu$|^ciues$",
         "|^upper([ .]?(bound|ci|cl))?$|^ci\\.upper$|^ub$|^upperci|^ciupp$",
         "|^ci[ _.]high$|^ci upper$|^[0-9.]+ ?% (ci|confidence interval) upper( bound)?$",
         "|^upper [0-9.]+ ?%( ?(ci|confidence interval))?$",
         "|^upr$|^97\\.5 ?%$|^asymp\\.ucl$"), "ci_upper", "without bracket",
  # "ci" as a word of its own ("95% CI", "CI95%", "CIs"), not the two letters
  # inside another word: "coefficient of variation", "specificity" and
  # "precision" were confidence intervals.
  "(^|[^a-z])cis?([^a-z]|$)|lower|upper|interval", "ci", "without bracket"
)

# The table: one row per key or pattern, with the columns
#   key       the label key (NA in a pattern row)
#   pattern   the regular expression (NA in a key row)
#   tried_on  what a pattern is tried on (NA in a key row)
#   id        the identifier of the statistic (NA in a pattern row)
#   label     the label of that identifier, from .STATO_LABELS / .MC_STAT_LABELS
#   family    the family, or NA
.STAT_VOCAB <- local({
  keys <- matrix(.STAT_VOCAB_KEY_ROWS, ncol = 3, byrow = TRUE)
  patterns <- matrix(.STAT_VOCAB_PATTERN_ROWS, ncol = 3, byrow = TRUE)
  id <- keys[, 2]
  minted <- startsWith(id, "mcSTAT:")
  label <- unname(.STATO_LABELS[id])
  label[minted] <- unname(.MC_STAT_LABELS[sub("^mcSTAT:", "", id[minted])])
  rbind(
    data.frame(key = keys[, 1], pattern = NA_character_, tried_on = NA_character_,
               id = id, label = label, family = keys[, 3]),
    data.frame(key = NA_character_, pattern = patterns[, 1], tried_on = patterns[, 3],
               id = NA_character_, label = NA_character_, family = patterns[, 2]))
})

# The keys as two named vectors, key -> identifier, one per vocabulary. The R
# session of a run gets a copy of them (R/r-capture.R, .r_capture_helpers()),
# so they are kept under these names; they hold nothing the table does not.
.STATO_MAP <- local({
  rows <- .STAT_VOCAB[!is.na(.STAT_VOCAB$key) & startsWith(.STAT_VOCAB$id, "STATO:"), ]
  stats::setNames(rows$id, rows$key)
})
.MC_STAT_MAP <- local({
  rows <- .STAT_VOCAB[!is.na(.STAT_VOCAB$key) & startsWith(.STAT_VOCAB$id, "mcSTAT:"), ]
  stats::setNames(sub("^mcSTAT:", "", rows$id), rows$key)
})

# Statistic family for an output value's STATO type label (stat_results_long()'s
# `stato_label`), used by match_reported_output() only when .stat_family()
# does not recognise the value's own name: a name typed from the call that
# produced it (the "statistic" of a printed scipy result, which says nothing
# by itself). The keys of the table that had their family only from here
# ("sig. (2-tailed)", "num df", "pholm") now state it in their own row (S-17).
# An exact list of unambiguous types, not .stat_family() run on the label,
# since a label is written for a reader and not all of its words name the
# statistic. It is the one other place where a family is decided, and stands
# here so that both are in one file.
.stato_label_family <- c(
  "t-statistic"                       = "t",
  "p-value"                           = "p",
  "number of degrees of freedom"      = "df",
  "numerator degrees of freedom"      = "df1",
  "denominator degrees of freedom"    = "df2",
  "F-statistic"                       = "F",
  "Chi-Squared statistic"             = "chisq",
  "Z-statistic"                       = "z",
  "Pearson's correlation coefficient" = "r",
  "Spearman's rank correlation coefficient" = "rho",
  "Cohen's d"                         = "d"
)

# .stato_strip_variant() is defined in R/stat_helpers.R (one copy only, #482).

# A name without the variable it was computed on. The call-based capture path
# (R/r-capture.R) keys a multi-column aggregate as "<fun> (<variable>)" --
# e.g. "mean (y)" -- so several aggregated variables stay distinct in one
# table. The STATISTIC is the function; the parenthesised variable is which
# column it was computed on, and is recorded in the label. The type
# (stato_type_column()) and the family (.stat_family()) are both read from the
# name without it, so that the two agree.
# Left as it is when the FULL name is a key of the table ("prob
# (f-statistic)": that parenthetical names WHICH quantity's p-value this is,
# and without it a bare "prob" has no entry at all), and when the bracket
# holds no variable: a second statistic ("Mean (SD)", "M (SE)", "Median
# (IQR)", "n (%)": a cell of two values, which is neither a mean nor a
# standard deviation), or the short name of what stands before it (lavaan's
# "Bayesian (BIC)" and "Akaike (AIC)").
.stat_strip_variable <- function(key) {
  shape <- grepl("^[a-z._]+ \\([^)]+\\)$", key) & !key %in% .STAT_VOCAB$key
  no_variable <- "sd|s\\.d\\.|se|s\\.e\\.|sem|std|iqr|range|ci|[0-9.]+ ?% ?ci|%|aic|bic"
  variable <- shape & !grepl(paste0(" \\((", no_variable, ")\\)$"), key)
  key[variable] <- sub(" \\(.*$", "", key[variable])
  key
}

# ── call-aware disambiguation (R output) ─────────────────────────────────────
# For executed R code we know EXACTLY which function produced each printed
# block (read_r_output() carries it as `call_fn`, recovered from the echoed
# statement). That resolves the statistic letters an htest printout leaves
# ambiguous: the same "W" is Shapiro-Wilk's W after shapiro.test() and the rank
# sum after wilcox.test(). Keyed by function, then by the printed header.
# Only pairs whose identity is unambiguous GIVEN the call are listed; anything
# absent falls through to the header-only tables.
# A "statistic" key is added below for the tests whose result has exactly ONE
# possible statistic type -- rstatix's t_test()/chisq_test()/etc. print their
# tidy tibble's generic value column as literally "statistic" rather than the
# base test's own letter (t.test()'s bare "t", chisq.test()'s "X-squared"),
# so the base-R keys above never match rstatix's column header. Left OFF
# wilcox.test/cor.test: each covers more than one possible statistic (W or V;
# S, t, or z depending on the method actually used), so "statistic" there
# would be a guess this table refuses to make -- see the file header comment.
.STATO_BY_CALL <- list(
  "shapiro.test"  = c(w = "mcSTAT:shapiroWilkW", statistic = "mcSTAT:shapiroWilkW"),
  "wilcox.test"   = c(w = "mcSTAT:wilcoxonW", v = "mcSTAT:wilcoxonV"),
  "kruskal.test"  = c(`kruskal-wallis chi-squared` = "STATO:0000030",
                      `chi-squared` = "STATO:0000030", statistic = "STATO:0000030"),
  "bartlett.test" = c(`bartlett's k-squared` = "STATO:0000030",
                      statistic = "STATO:0000030"),
  "friedman.test" = c(`friedman chi-squared` = "STATO:0000030",
                      statistic = "STATO:0000030"),
  "chisq.test"    = c(`x-squared` = "STATO:0000030", statistic = "STATO:0000030"),
  "prop.test"     = c(`x-squared` = "STATO:0000030", statistic = "STATO:0000030"),
  "mcnemar.test"  = c(`mcnemar's chi-squared` = "STATO:0000030",
                      statistic = "STATO:0000030"),
  "cor.test"      = c(s = "mcSTAT:spearmanS", t = "STATO:0000176",
                      z = "STATO:0000376"),
  "var.test"      = c(f = "STATO:0000282", statistic = "STATO:0000282"),
  "t.test"        = c(t = "STATO:0000176", statistic = "STATO:0000176"),
  "ks.test"       = c(d = "mcSTAT:kolmogorovSmirnovD", statistic = "mcSTAT:kolmogorovSmirnovD"),
  # effsize::cohen.d()'s printed "d estimate" -- see .r_output_cohend()
  # (R/r-output.R), which names its recovered column plainly "d". Without this,
  # bare "d" is ambiguous with ks.test()'s Kolmogorov-Smirnov D above.
  "cohen.d"       = c(d = "STATO:0000618"),
  # effectsize::cohens_d()/repeated_measures_d() -- see .r_output_effectsize_d()
  # (R/r-output.R), a different package's different print shape for the same
  # Cohen's d statistic, also named plainly "d" and so needing the same
  # disambiguation from ks.test()'s D.
  "cohens_d"            = c(d = "STATO:0000618"),
  "repeated_measures_d" = c(d = "STATO:0000618"),
  # -- scipy.stats' printed repr (Python, not R) ------------------------------
  # A notebook's saved cell output prints e.g. "TtestResult(statistic=23.06,
  # pvalue=1.2e-28, df=51)" -- read by .ipynb_read_tables() (R/stat-tables.R),
  # which parses this same "name=value" fragment shape via the shared
  # .r_output_oneline() (R/r-output.R). The class name IS the call, unlike R's
  # echoed statement text, so it is matched literally (.ipynb_result_class())
  # rather than recovered from a preceding call. Every class below was
  # confirmed to actually occur across two independent Zenodo samples (170 +
  # 51 real notebooks, from a generic search and a scipy.stats/statsmodels/
  # pingouin-targeted search respectively) -- not a guess at scipy's full API
  # surface; expand further only as more classes are actually observed.
  # ttest_1samp()/ttest_ind()/ttest_rel() all return a TtestResult/
  # Ttest_indResult, all Student's t -- unambiguous, same reasoning as R's own
  # "t.test" entry above.
  "ttestresult"        = c(statistic = "STATO:0000176"),
  "ttest_indresult"    = c(statistic = "STATO:0000176"),
  # linregress()'s rvalue/slope/intercept/stderr are typed directly by their
  # OWN header text in .STATO_MAP (no call-based disambiguation needed -- none
  # of those names collides with another statistic family the way bare "W" or
  # "statistic" do), so no entry is needed here for them; only "pvalue" is
  # generic enough to need no call either (already typed via .STATO_MAP's
  # "pvalue" key). Listed here only for discoverability -- linregressresult
  # itself needs NO entry.
  #
  # mannwhitneyu()'s statistic is the rank-sum U (independent samples) -- the
  # same family R's wilcox.test() calls "W" for two independent samples
  # (mcSTAT:wilcoxonW; see wilcox.test's entry above and its own header
  # comment on why "statistic" is deliberately absent there -- R's wilcox.test
  # is ambiguous between W and V depending on design, but scipy splits that
  # into two separate, unambiguous functions/classes instead).
  "mannwhitneyuresult" = c(statistic = "mcSTAT:mannWhitneyU"),
  # wilcoxon()'s statistic is the signed-rank statistic (paired/one-sample) --
  # confirmed directly against scipy's own docs: "the sum of the ranks of the
  # differences", the same quantity R's wilcox.test calls "V" in that design.
  "wilcoxonresult"     = c(statistic = "mcSTAT:wilcoxonV"),
  # kruskal()'s statistic is the H statistic. OLS4 has "Kruskal Wallis test"
  # (STATO:0000094, the TEST) but no class for the H value itself -- verified
  # directly against OLS4's search, the same test-vs-statistic gap R's own
  # kruskal.test() entry above already works around with a metacheck term
  # (there STATO:0000030, chi-squared, since R prints it AS a chi-squared
  # statistic; scipy's own H is the more standard name for the same quantity).
  "kruskalresult"      = c(statistic = "mcSTAT:kruskalWallisH"),
  # kstest()'s statistic is the same Kolmogorov-Smirnov D that R's ks.test()
  # entry above already resolves; scipy additionally returns
  # statistic_location/statistic_sign (newer scipy versions), for which no
  # verified STATO/metacheck term exists yet and which stay untyped nominal
  # labels (the guaranteed stato_type_column() fallback) rather than guessed.
  "kstestresult"       = c(statistic = "mcSTAT:kolmogorovSmirnovD"),
  # Not seen in those two samples, but each class has one fixed meaning for
  # "statistic" in scipy's own documentation, so a Python script that prints
  # one (reproducibility_check runs Python code and reads its printed output
  # with the same parser) is typed and can be compared with the paper:
  # f_oneway() returns the one-way ANOVA F, pearsonr() Pearson's r, and
  # chi2_contingency() the chi-squared statistic with its degrees of freedom
  # as "dof". spearmanr() and kendalltau() are deliberately NOT listed: both
  # return the same SignificanceResult class, so the class does not say which
  # coefficient "statistic" is.
  "f_onewayresult"        = c(statistic = "STATO:0000282"),
  "pearsonrresult"        = c(statistic = "STATO:0000280"),
  "chi2contingencyresult" = c(statistic = "STATO:0000030", dof = "STATO:0000069")
)

# Resolve a header GIVEN the producing call. Returns a "STATO:..." id, a
# "mcSTAT:<term>" reference into .MC_STAT_LABELS, or NA when the pair is not
# listed.
.stato_by_call <- function(key, call_fn) {
  if (is.null(call_fn) || !nzchar(call_fn)) return(NA_character_)
  tbl <- .STATO_BY_CALL[[tolower(call_fn)]]
  if (is.null(tbl)) return(NA_character_)
  # `tbl` is a named CHARACTER vector: `[[` on an absent name errors rather
  # than returning NULL, so match by name explicitly.
  i <- match(key, names(tbl))
  if (is.na(i)) NA_character_ else unname(tbl[[i]])
}

# The identifier of a label key in the table of statistic names, NA when the
# table has no such key (the pattern rows of the table have no key, and a
# missing name is not looked up among them).
.stat_key_id <- function(key) {
  .STAT_VOCAB$id[match(key, .STAT_VOCAB$key, incomparables = NA)]
}

# The type of an identifier ("STATO:<number>" or "mcSTAT:<term>") in the form
# stato_type_column() returns. This list was written out five times, once for
# each place an identifier was found.
.stato_term <- function(id) {
  if (startsWith(id, "mcSTAT:")) {
    term <- sub("^mcSTAT:", "", id)
    return(list(annotationValue = unname(.MC_STAT_LABELS[[term]]),
                termSource = "metacheck",
                termAccession = paste0(.MC_STAT_NS, term)))
  }
  list(annotationValue = unname(.STATO_LABELS[[id]]),
       termSource = "STATO",
       termAccession = paste0("http://purl.obolibrary.org/obo/", sub(":", "_", id)))
}

#' Type a result-table column by its header, with a guaranteed fallback
#'
#' Maps a JASP/jamovi/R result-table column header to a STATO ontology class
#' when one exists, then to a metacheck-minted statistic term for the standard
#' statistics STATO has no class for, and otherwise falls back to the header
#' text itself as an untyped label. Every column therefore gets a type, so no
#' column is ever dropped from the statistical-output export.
#'
#' `termSource` says which vocabulary answered: `"STATO"` for a verified STATO
#' class, `"metacheck"` for a minted term (see `.MC_STAT_LABELS` for what each
#' one means and why STATO has no equivalent), or `""` when the header could
#' not be typed at all.
#'
#' @param header the column header string as rendered in the result table
#' @param call_fn optional name of the R function that produced this result
#'   (e.g. `"shapiro.test"`), as carried by [read_r_output()]. When supplied it
#'   disambiguates headers that name different quantities in different tests --
#'   R prints a bare `W` for both Shapiro-Wilk's W and the Wilcoxon rank sum --
#'   which no header-only lookup can resolve. Ignored for GUI formats, which
#'   have no call.
#'
#' @returns a list with `annotationValue` (the canonical label, or the header
#'   text when unmapped), `termSource` (`"STATO"`, `"metacheck"`, or `""`), and
#'   `termAccession` (the term IRI, or `""`).
#' @export
#' @examples
#' stato_type_column("t")$annotationValue
#' stato_type_column("p")$termAccession
stato_type_column <- function(header, call_fn = NULL) {
  key <- tolower(trimws(header %||% ""))
  # R's t.test prints its group means as "mean in group <level>" (and a paired
  # test as "mean difference"), so the LEVEL is baked into the header and no
  # fixed key can match. The quantity is the same sample mean regardless of
  # which group it belongs to -- the group is recorded in the row label -- so the
  # prefix is normalised away before lookup.
  if (grepl("^mean in group ", key)) key <- "mean"
  # ... but for the paired test, whose "mean of the differences" is a mean
  # difference, as its family says.
  if (identical(key, "mean of the differences")) key <- "mean difference"
  if (grepl("^mean of ", key)) key <- "mean"
  # A wide table repeating the same column per variable-pair (a JASP correlation
  # matrix: sample.size, pearson_estimate, ... once per pair) is uniquified by
  # make.unique() into sample.size.1, pearson_estimate.2, ... The trailing index
  # is a disambiguator, not part of the quantity's name, so it is stripped for
  # typing. Guarded to a PURE numeric suffix on a name that has other content,
  # so a genuine key ending in a number (df1, df2, quart1, bf10) is untouched:
  # those have no dot before the digits.
  if (grepl("^.+[a-z_)]\\.[0-9]+$", key)) key <- sub("\\.[0-9]+$", "", key)
  # "mean (y)", a statistic with the variable it was computed on, is typed as
  # the statistic -- see .stat_strip_variable().
  key <- .stat_strip_variable(key)
  if (!nzchar(key))
    return(list(annotationValue = "", termSource = "", termAccession = ""))

  # The producing CALL wins when it resolves this header: it is strictly more
  # information than the header alone (we know shapiro.test's W IS Shapiro-
  # Wilk's W), so it settles cases the header-only tables must leave untyped.
  hit <- .stato_by_call(key, call_fn)
  if (!is.na(hit)) return(.stato_term(hit))

  # jamovi's t-test tables (ttestOneS/ttestIS/ttestPS) name their primary
  # test-statistic column literally "stat", with the bracket naming WHICH
  # test produced it. Unlike f[gg]/p[hf]/df[stud]/md[stud]/es[stud] -- where
  # the bracket names a correction/variant of the SAME quantity, so stripping
  # it and looking up the bare key is correct -- here the bracket changes what
  # the quantity IS, so it must be resolved before the generic strip-and-
  # lookup below discards it (a bare "stat" has no entry in either vocabulary
  # at all). Tags confirmed against a real corpus paper's ttestOneS/ttestIS
  # output (stat[stud], stat[welc]) and this codebase's own note on the third
  # jamovi variant (R/stat-tables.R's "stud/welc/mann/bf" comment): stud/welc
  # are both Student's/Welch's t; mann is Mann-Whitney's U, for which STATO
  # has only the TEST class (STATO:0000076) and no statistic class -- the same
  # gap already documented above for wilcox.test(), so it reuses that same
  # minted term (mcSTAT:wilcoxonW -- R's wilcox.test() prints the identical
  # rank-sum statistic for two independent samples).
  if (grepl("^stat\\[(stud|welc)\\]$", key)) return(.stato_term("STATO:0000176"))
  if (identical(key, "stat[mann]")) return(.stato_term("mcSTAT:wilcoxonW"))

  # Candidate keys: the header as written, then the same with a trailing
  # variant/correction suffix removed (f[gg], p[hf]) -- see
  # .stato_strip_variant(). A key names one statistic, of STATO or minted by
  # metacheck (see .STAT_VOCAB).
  keys <- unique(c(key, .stato_strip_variant(key)))

  for (k in keys) {
    id <- .stat_key_id(k)
    if (!is.na(id)) return(.stato_term(id))
  }

  # No class in either vocabulary -- keep the header as a nominal label.
  list(annotationValue = trimws(header), termSource = "", termAccession = "")
}

#' Type a .spv result row by its statistic-name CELL VALUE, not a header
#'
#' JASP/jamovi/R result tables are WIDE: one row per test, one column per
#' statistic (`t`, `df`, `p`), so [stato_type_column()] types a column by its
#' header. `.spv` tables decode LONG/tidy instead (see R/spv.R): one row
#' per cell, with the statistic's own NAME sitting as a value inside a
#' dimension column (e.g. a row where the "Statistics" column reads
#' `"Sig. (2-tailed)"` and `value` is `0.037`) -- there is no header to type at
#' all. This types that row from its OWN category value instead, reusing the
#' SAME keys of the table `.STAT_VOCAB` that `stato_type_column()` draws
#' on (SPSS's row labels and JASP/jamovi's column headers name the same
#' statistics, just positioned differently in the table), plus SPSS-specific
#' normalisation `stato_type_column()` has no reason to apply (stripping a
#' leading "Type III "/"Type I "/"Type II " sum-of-squares qualifier, and a
#' `[%1:*...]1`-style templated placeholder SPSS sometimes leaves unresolved
#' in a repeated-measures error-term label).
#'
#' @param label the row's own statistic-name cell value (e.g. from a
#'   `"Statistics"`-labelled dimension column).
#' @return the same shape [stato_type_column()] returns:
#'   `list(annotationValue, termSource, termAccession)`.
#' @keywords internal
.spv_stato_type_label <- function(label) {
  key <- tolower(trimws(label %||% ""))
  if (!nzchar(key)) return(list(annotationValue = "", termSource = "", termAccession = ""))

  # ANOVA/GLM row labels prefix the sum-of-squares TYPE ("Type III Sum of
  # Squares", occasionally "Type I"/"Type II") -- the type is a property of
  # HOW it was computed, not a different quantity, so it is stripped before
  # lookup; the type itself is not lost, since it stays in the table's own
  # SPSS syntax (recorded separately, see R/spv.R's `syntax` field).
  key <- sub("^type\\s+(i|ii|iii)\\s+", "", key)

  # A GENLIN/model-comparison table appends " Reduced" to a Model Fitting
  # Criterion row to mark the reduced-model estimate (vs. the full model's
  # own unsuffixed row) -- WHICH model it belongs to, not a different
  # quantity, so it is stripped for typing (the row still keeps its own
  # untouched original label as `statistic` in stat_results_long()'s output,
  # so "which model" is not actually lost from the data, only from typing).
  key <- sub("\\s+reduced$", "", key)

  # A bootstrap-derived estimate is reported as "Bootstrap / <quantity>"
  # (e.g. "Bootstrap / Std. Error", "Bootstrap / BCa 95% Confidence Interval
  # / Lower") -- "Bootstrap" and the CI's own confidence level/method (BCa)
  # describe HOW the quantity was computed, not a different quantity, so
  # both are stripped before lookup (the method itself is not lost -- the
  # table's own $syntax field records the BOOTSTRAP command that produced
  # it). The bare CI-bound keys ("lower"/"upper") already exist in
  # .STATO_MAP, so the qualifier collapses straight to those rather than a
  # separate "confidence interval / lower" entry.
  key <- sub("^bootstrap\\s*/\\s*", "", key)
  key <- sub("^bca\\s+[0-9]+%\\s+confidence interval\\s*/\\s*(lower|upper).*$", "\\1", key)

  # SPSS truncates an over-wide column HEADING with "..." when the label
  # doesn't fit the printed column width (e.g. "t-test for Equality... /
  # Std. Error Diff...", "Sig(2-tailed)..."), confirmed in real files -- the
  # ellipsis is a DISPLAY artifact, not part of the quantity's name.
  key <- sub("\\.\\.\\.$", "", key)

  # GENERAL RULE: a "/"-joined compound label's LAST segment is the actual
  # quantity; everything before it is a GROUPING label -- which test/
  # statistic family it belongs to ("t-test for Equality of Means",
  # "Change Statistics", "Collinearity Statistics", "Unstandardized
  # Coefficients", "Paired Differences", "95% Confidence Interval for B"),
  # not a different quantity. Confirmed against this corpus's real label
  # variety (osf.io_xzke7 and others): "t-test for Equality... / Std. Error
  # Diff...", "Change Statistics / F Change", "95% Confidence Interval for
  # Exp(B) / Lower Bound" all follow this shape, and none of the prefixes
  # themselves are quantities a stato_type_column()-style header lookup
  # would ever see (they are compound/truncated SPSS super-headers, not
  # column names). Tried ONLY after the exact full key and the two specific
  # strips above fail, so a full-string match (e.g. "sig. (2-tailed)", which
  # has no "/") always wins first.
  if (grepl(" / ", key) && is.na(.stat_key_id(key))) {
    key <- trimws(sub("^.*/\\s*", "", key))
  }

  # A repeated-measures error-term row is labelled with an unresolved
  # template placeholder when the corresponding factor combination has no
  # simple name, e.g. "Error([%1:*NRHand, posture:]1)" -- confirmed against
  # real files in this corpus (osf.io_xzke7's ANOVA outputs). This is a ROW
  # LABEL (which error term), not a statistic name, and stato_type_column()
  # would never see it (it has no header equivalent); typed as untyped
  # nominal rather than attempting to resolve the bracketed template, since
  # the template resolver in R/spv.R already tried and failed
  # (this string reaching here means it was genuinely unresolvable).
  if (grepl("^error(\\(|$)", key))
    return(list(annotationValue = trimws(label), termSource = "", termAccession = ""))

  id <- .stat_key_id(key)
  if (is.na(id)) return(list(annotationValue = trimws(label), termSource = "", termAccession = ""))
  .stato_term(id)
}
