# Internal helpers for the power module (compiled into package namespace).

# LLM extraction ----

# ellmer type spec for structured extraction, built by hand rather than via
# ellmer::type_from_schema(path = ".../power_array.json"): that shipped schema
# (like power.json below) uses union types ("type": ["string", "null"]) and
# null-inclusive enums, which some providers' structured-output validators
# reject outright (confirmed: Groq's openai/gpt-oss-20b returns HTTP 400 on
# power_array.json, Mistral accepts it -- see issue #323).
#
# For an optional (required = FALSE) field, ellmer's ProviderOpenAICompatible
# (which Groq uses) still lists the field in the compiled schema's "required"
# array and adds "null" to its type -- OpenAI's strict-mode convention, not
# something `required = FALSE` on its own avoids (confirmed live and via
# ellmer:::as_json source against ellmer 0.4.2 -- see issue #365). For a plain
# type (number/string) that is harmless: Groq accepts a null response for a
# field with no enum constraint. But for type_enum(), ellmer's compiled
# schema adds "null" to the field's `type` while leaving `enum` untouched --
# a field that is simultaneously typed to allow null and constrained by an
# enum that does not list null among its allowed values. Groq's request-side
# validator accepts that schema, but its response-side validator then rejects
# a genuinely null response against it (confirmed live, HTTP 400: "expected
# string, but got null"). The fix is to include NA in the enum's own value
# vector (matching power.json's null-inclusive enums below) for every
# optional type_enum() field, so `enum` and `type` agree that null is
# allowed. Confirmed live end-to-end: ellmer returns the field as NA in the
# resulting tibble, same as a provider that omits the key entirely.
#
# Wrapped in a single-field object (power_analyses: array), not a bare
# top-level array: codebook_check.R's own type spec notes Groq's gpt-oss-20b
# 400s on a bare top-level array schema. llm()'s .unnest_result() unwraps a
# single-field wrapper object back into one row per array item automatically.
#
# The four category fields are free strings, not type_enum() (#475). Groq
# validates the answer against the schema, so a value outside an enum failed
# the WHOLE call: two genuine power analyses done with POWSIM were lost that
# way, deterministically (temperature 0), with nothing reported. The
# descriptions list the values to prefer, and .power_canonicalise() maps
# each answer onto them afterwards, so a new tool or test name can never
# invalidate a call. That also makes the NA-in-enum workaround above
# unnecessary.
.power_type_spec <- function() {
  ellmer::type_object(
    power_analyses = ellmer::type_array(
      description = "The power analyses of the authors' own study that the paragraph reports. Empty array if none.",
      ellmer::type_object(
        power_type = ellmer::type_string(
          "The type of power analysis: 'apriori', 'sensitivity', 'posthoc' or 'unknown'. 'apriori': the analysis was used to decide the sample size (the text says how many participants are needed or required, or that the sample size was determined, planned or based on the analysis). 'sensitivity': the sample size was already fixed or collected, and the text says which effect size can be detected with that sample, or how much power that sample gives for an assumed effect size. 'posthoc': the power was computed from the effect size that was observed in this same study's data (observed, achieved or retrospective power). 'unknown': the text gives a sample size and the power it provides, and does not say whether the sample size came from the analysis or was fixed before it. The words 'a priori' alone do not make an analysis 'apriori' when the sample was already fixed."
        ),
        statistical_test = ellmer::type_string(
          "The statistical test of the power analysis: one of 'paired t-test', 'unpaired t-test', 'one-sample t-test', '1-way ANOVA', '2-way ANOVA', '3-way ANOVA', 'MANOVA', 'regression', 'chi-square', 'correlation', or else the test's name as written in the text.",
          required = FALSE
        ),
        sample_size = ellmer::type_number(
          "The sample size that the power analysis gave or used, as the number written in the text. Do not multiply or add numbers.",
          required = FALSE
        ),
        sample_size_is = ellmer::type_string(
          "What the sample_size number is: 'total' (the whole sample), 'per group' (per group, condition, cell or arm) or 'unclear' (the text does not say).",
          required = FALSE
        ),
        # without this field the model repeated itself until the server
        # stopped it, in 30 of 500 paragraphs
        alpha_level = ellmer::type_number(
          "The alpha level of the power analysis, as a number between 0 and 1.",
          required = FALSE
        ),
        power = ellmer::type_number(
          "The statistical power, as a number between 0 and 1 (80% is 0.8).",
          required = FALSE
        ),
        effect_size = ellmer::type_number(
          "The effect size used in or found by the power analysis, as the number written in the text.",
          required = FALSE
        ),
        effect_size_metric = ellmer::type_string(
          "The effect size metric: one of 'Cohen's d', 'Hedges' g', 'Cohen's f', 'partial eta squared', 'eta squared', 'unstandardised' (for raw effects), or else the metric as written in the text.",
          required = FALSE
        ),
        # The software is read from the text itself (.power_rule_software()),
        # which was right more often than the model (261 against 194 of 270).
        # The model's answer is only used to tell which of several names in
        # one paragraph belongs to which power analysis.
        software = ellmer::type_string(
          "The software used to conduct the power analysis, as named in the text (e.g. 'G*Power', 'pwr', 'simr', 'Superpower', 'PASS', 'POWSIM'), or 'simulation' for a simulation without named software.",
          required = FALSE
        )
      )
    )
  )
}

# The question to the model. It says what does not count as a power analysis
# of the authors' own study, because that is where the earlier question went
# wrong: of 164 paragraphs that it wrongly called a power analysis, 119 were
# general remarks about power, 24 mentions of an analysis reported elsewhere
# and 20 sample sizes justified in another way. Tested on 401 hand-coded
# paragraphs with gpt-oss:120b: the earlier question called 130 of 236 other
# paragraphs a power analysis and found 151 of 160 real ones, this one 57 of
# 238 and 140 of 161. The wording is fragile: with another opening sentence
# ("... carried out to plan or to evaluate the sample size of their own
# empirical study") the model repeated itself until the server stopped it in
# 39 of 51 paragraphs, so test a change of wording before using it.
.power_question <- function() {
  "You read one paragraph of a scientific manuscript and report the power analyses that the authors carried out for their own study. A power analysis is a calculation or simulation that relates the sample size of the authors' own study to an effect size, an alpha level and statistical power, and that the paragraph reports with at least one of its numbers or its outcome. Return an empty array when the paragraph has none. These are NOT power analyses of the authors' own study: (1) general remarks about power without a calculation (the study was underpowered, had low or sufficient power, a larger sample would increase power); (2) the power of other studies: an original study that is being replicated, earlier studies, the studies in a review, meta-analysis, survey or replication project, even when numbers are given; (3) papers about statistical methods: simulation studies and method comparisons that report the power or error rates of tests, models or procedures, power curves, and captions of such figures and tables; (4) teaching material, worked or hypothetical examples ('imagine', 'suppose', 'you') and general advice about power analysis; (5) a remark that a power analysis was done or is reported elsewhere, or that none was done, without any of its numbers; (6) a sample size that is justified in another way: a rule of thumb, the sample sizes of earlier studies, the available resources, or a stopping rule without a power calculation; (7) power in another sense: physical power, power output, spectral power, social or political power. Return one entry per power analysis that is reported. Use null for a field that the paragraph does not state; never guess or compute a value."
}

# Extract power-analysis fields via LLM, preferring provider-enforced
# structured output (the provider constrains generation to the type spec
# above) with automatic fallback to the original prompt-instructed +
# json_expand() approach when a provider rejects structured output outright
# (see issue #323). Returns list(table, model, structured): `table` always has
# one row per detected power analysis (rows with no power analysis found are
# already dropped, and `power_type` is never "none"/NA), with `complete`
# marking whether every llm_cols field was extracted.
.power_llm_extract <- function(potential_power, seed) {
  llm_cols <- c(
    "power_type", "statistical_test", "sample_size", "alpha_level",
    "power", "effect_size", "effect_size_metric", "software"
  )

  structured_prompt <- .power_question()

  structured_result <- tryCatch(
    llm(
      text = potential_power,
      system_prompt = structured_prompt,
      type = .power_type_spec(),
      text_col = "text",
      model = llm_model(),
      params = list(seed = seed),
      # every text field is a name or a category: without a limit the model
      # sometimes repeated a software name thousands of times (#956)
      max_chars = 100
    ),
    error = function(e) NULL
  )
  # ellmer's chat_structured() returns the array field as an already-built
  # data frame/tibble, not a plain nested list -- confirmed live against
  # Groq, not just via a hand-built mock. .unnest_result()'s "unwrap a
  # single-field array" fast path only fires for is.list(inner) &&
  # !is.data.frame(inner), so a data-frame inner value falls through to
  # as.data.frame(result) instead, which R flattens into dotted
  # "power_analyses.field" names rather than unprefixed ones. Strip that
  # prefix the same way codebook_check.R does for its own wrapped arrays.
  structured_result <- .strip_llm_wrapper(structured_result, "power_analyses")

  # A systemic rejection (e.g. Groq 400ing the schema, or the call erroring
  # outright) means every row failed, not just an isolated flaky one -- llm()
  # already retries transient structured-JSON failures internally (see
  # .llm_json_retryable()), so a failure that survives that retry and hits
  # every row is the provider rejecting structured output for this call, not
  # noise. Anything less than "every row" is left as-is: rows come back with
  # power_type NA the same as a genuine empty array, which the caller already
  # treats as "no power analysis found" -- no different from a model that
  # legitimately found nothing there.
  all_failed <- is.null(structured_result) ||
    (".error" %in% names(structured_result) &&
       all(vapply(structured_result$.error, isTRUE, logical(1))))

  if (!all_failed) {
    table <- structured_result
    # Map the free-text category answers onto the known values (see
    # .power_type_spec()).
    table <- .power_canonicalise(table)
    # A row that failed structured extraction (but not every row -- see
    # all_failed above) has power_type NA and is dropped just below like an
    # empty result. It is counted first (#475): a paragraph the LLM never
    # checked is not a paragraph without a power analysis, and dropping it
    # without a word made the counts silently too low.
    row_failed <- if (".error" %in% names(table)) table$.error %in% TRUE else
      rep(FALSE, nrow(table))
    unchecked <- .power_unchecked(table, row_failed)
    failed_text <- .power_key(table)[row_failed]
    table$.error <- NULL
    table$.error_msg <- NULL
    # `text` collides between the input paragraph column and the schema's
    # extracted "text" field (dropped from the type spec above for exactly
    # this reason -- llm() would otherwise suffix one of them ".extracted");
    # `power_analyses` rows with nothing found come back as power_type = NA,
    # the structured equivalent of the fallback path's power_type == "none".
    if ("power_type" %in% names(table)) {
      table <- dplyr::filter(table, !is.na(.data$power_type))
    } else {
      # No input row's power_analyses ever produced ANY object (every call
      # returned an empty array), so llm()'s join never added a power_type
      # column at all -- table is still one stub row per input paragraph.
      # Drop them all rather than assigning a 0-length column onto >0 rows.
      table <- table[0, , drop = FALSE]
      table$power_type <- character(0)
    }
    # A provider may omit an optional (required = FALSE) field's key entirely
    # rather than emitting it as null -- ellmer's schema only lists required
    # fields, so this is a legal response, not a malformed one. If EVERY
    # returned power_analyses object across every call omits the same key
    # (e.g. no paragraph ever got an alpha_level filled in), that column never
    # appears in `table` at all. dplyr::any_of() below silently skips a column
    # that does not exist rather than counting it as unextracted, which would
    # make `complete` wrongly TRUE. Guarantee every llm_cols column exists
    # (NA where absent) before computing `complete`.
    for (col in setdiff(llm_cols, names(table))) table[[col]] <- rep(NA, nrow(table))
    table <- table |>
      dplyr::rowwise() |>
      dplyr::mutate(complete = !any(dplyr::across(dplyr::all_of(llm_cols), is.na))) |>
      dplyr::ungroup()

    return(list(
      table = table,
      model = attr(structured_result, "llm")$model,
      structured = TRUE,
      failed = FALSE, # reaching here means at least one row succeeded
      unchecked = unchecked,
      failed_text = failed_text
    ))
  }

  ## fallback: prompt-instructed JSON + json_expand ----
  preface <- "Identify and classify power analyses from exerpts of scientific manuscripts. Use null when information is missing, do not invent values. Only use 'other' if a value not in the enumerated options can be identified. There may be no power analysis in the text, or more than one. If the paragraph only references a power analysis implied to be presented elsewhere in the paper, or explicitly states that no power analysis was run, classify power_type as 'none'. Return an array of objects, as defined by the JSON schema below, in the same order as in the paragraphs, bracketed by ```json and ```."
  # the schema defined below, not a download from scienceverse.org: offline
  # the fallback failed ("cannot open the connection", U108)
  system_prompt <- paste(preface, .power_schema, sep = "\n\n")

  llm_results <- llm(
    text = potential_power,
    system_prompt = system_prompt,
    text_col = "text",
    model = llm_model(),
    params = list(seed = seed)
  )

  table <- llm_results |>
    json_expand(suffix = c("", ".power"))
  # a field missing from every answer is missing information, not complete:
  # any_of() skipped it, which could give a wrong green (U108)
  for (col in setdiff(llm_cols, names(table))) table[[col]] <- rep(NA, nrow(table))
  table <- table |>
    dplyr::rowwise() |>
    dplyr::mutate(complete = !any(dplyr::across(dplyr::any_of(llm_cols), is.na))) |>
    dplyr::ungroup()

  # A row whose call errored outright (llm() sets answer = NA) or whose
  # answer json_expand() could not parse gets its own error column set (e.g.
  # "parsing error") -- that is neither "found nothing" (power_type == "none")
  # nor a real extraction, so drop it the same way, instead of leaving a
  # phantom power_type == "unknown" row nothing downstream ever filters out.
  row_failed <- if ("error" %in% names(table)) !is.na(table$error) else
    rep(FALSE, nrow(table))
  unchecked <- .power_unchecked(table, row_failed)
  failed_text <- .power_key(table)[row_failed]

  if ("power_type" %in% names(table)) {
    # "none" is this schema's "no power analysis here"; mapped onto the known
    # values like the structured path's answers, it becomes NA.
    table <- .power_canonicalise(table)
    table <- dplyr::filter(table, !is.na(.data$power_type) & !row_failed)
  } else {
    table <- table[0, , drop = FALSE]
  }

  list(
    table = table,
    model = attr(llm_results, "llm")$model,
    structured = FALSE,
    # every row of this call failed (not just "nothing found") -- used by the
    # caller to tell a real check failure apart from a genuine negative result
    failed = nrow(potential_power) > 0 && nrow(table) == 0 && all(row_failed),
    unchecked = unchecked,
    failed_text = failed_text
  )
}

# Paragraphs the LLM could not check, per paper (#475): a data frame of
# paper_id and power_unchecked, one row per paper with at least one such
# paragraph. `table` is llm()'s result (one row per checked paragraph when a
# call failed) and `row_failed` marks those rows.
# what tells one paragraph of one paper from another
.power_key <- function(table) {
  ids <- if ("paper_id" %in% names(table)) table$paper_id else
    rep(NA_character_, nrow(table))
  text <- if ("text" %in% names(table)) table$text else
    rep(NA_character_, nrow(table))
  paste(ids, text)
}

.power_unchecked <- function(table, row_failed) {
  ids <- if ("paper_id" %in% names(table)) table$paper_id else
    rep(NA_character_, nrow(table))
  ids <- ids[row_failed]
  if (length(ids) == 0)
    return(data.frame(paper_id = character(0), power_unchecked = integer(0)))
  counts <- table(ids)
  data.frame(paper_id = names(counts), power_unchecked = as.integer(counts))
}

# known values ----
# The LLM answers the four category fields in free text (see
# .power_type_spec()); these rules map each answer onto the values the module
# reports. Each rule is a perl regular expression matched against the
# lower-cased answer; the FIRST rule that matches decides, so a more specific
# rule comes before a more general one (unpaired before paired, MANOVA before
# ANOVA, partial eta squared before eta squared). An answer no rule matches
# becomes "other" (power_type: "unknown"), with the answer kept in the
# column's *_other companion; "none", "null" and "n/a" count as missing.

.power_type_rules <- function() c(
  apriori     = "a[- ]?priori|prospective",
  sensitivity = "sensitivity|minim(al|um) detectable|smallest detectable",
  posthoc     = "post[- ]?hoc|observed|retrospective|a[- ]?posteriori|achieved"
)

.power_test_rules <- function() {
  t <- "(?=.*\\bt(?:[- ]?tests?)?\\b)"           # the answer names a t test
  anova <- "(?=.*(anova|analysis of variance))"
  # four or more factors is none of the listed tests
  four <- "(?!.*\\d\\s*[x\u00d7]\\s*\\d\\s*[x\u00d7]\\s*\\d\\s*[x\u00d7]\\s*\\d)"
  c(
    "unpaired t-test"   = paste0(t, "(?=.*(unpaired|independent|two[- ]?samples?|between[- ]?(subjects?|groups?)|welch))"),
    "one-sample t-test" = paste0(t, "(?=.*(one|1|single)[- ]?sample)"),
    "paired t-test"     = paste0(t, "(?=.*(paired|dependent|within[- ]?subjects?|repeated[- ]?measures?|matched))"),
    "MANOVA"            = "\\bmanova\\b|multivariate analysis of variance",
    "3-way ANOVA"       = paste0("^", anova, four, "(?=.*((3|three)[- ]?way|\\d+\\s*[x\u00d7]\\s*\\d+\\s*[x\u00d7]\\s*\\d+))"),
    "2-way ANOVA"       = paste0("^", anova, four, "(?=.*((2|two)[- ]?way|\\d+\\s*[x\u00d7]\\s*\\d+|\\bmixed\\b|within.*between|between.*within))"),
    "1-way ANOVA"       = paste0(anova, "(?=.*(1|one)[- ]?(way|factor))"),
    "regression"        = "regression",
    "chi-square"        = "chi[- ]?sq|\u03c7",
    "correlation"       = "correlat|pearson|spearman|kendall"
  )
}

.power_es_rules <- function() c(
  "partial eta squared" = "partial\\s*(eta|\u03b7)|\u03b7\\s*(2|\u00b2)?\\s*_?\\s*p\\b|\\beta[ _-]?p(\\b|[ _-]?sq)",
  "eta squared"         = "\\beta[ _-]?(sq|\\^?2)|\u03b7",
  "unstandardised"      = "unstandardi[sz]ed|\\braw\\b",
  "Hedges' g"           = "hedges|^g$",
  # The apostrophe may be the typographic one a PDF gives. d_z, d_av and d_rm
  # are forms of Cohen's d. A "standardized mean difference" is not mapped:
  # Hedges' g is one too, so it stays "other".
  "Cohen's d"           = "cohen['\u2019]?s?\\s*d([ _]?(z|av|rm))?(?![a-z])|^d([ _]?(z|av|rm))?$",
  # Cohen's f squared is a different metric, so it stays "other"
  "Cohen's f"           = "cohen['\u2019]?s?\\s*f(?![a-z])(?!\\s*(\\^?2|\u00b2|sq))|^f$",
  # a plain mean difference is raw, a standardized one is not
  "unstandardised"      = "(?<!standardized |standardised )mean difference"
)

# Power analysis software. The R packages are those on CRAN whose title is
# about power analysis or sample size (tools::CRAN_package_db(), 2026-10-17:
# 121 packages, less five whose name is a common abbreviation or that are not
# about planning studies: CP, RCT, abima, CAISEr, TrendInTrend), plus
# widely-used packages whose title does not say so (MBESS, faux, simglm,
# paramtest, BUCSS, pmsampsize, simsem, SampleSizeProportions, pwrFDR, ssanv)
# and ones no longer on CRAN or from Bioconductor that papers still cite
# (PowerUpR, powerlmm, mixedpower, powsimR, PROPER, RNASeqPower). Matched by
# whole name, longest name first, so "pwrss" is not read as "pwr" and
# "pass.lme" not as PASS.
.power_software_packages <- function() c(
  "anomo", "anovapowersim", "bayescount", "BayesianPower", "BayesPower", "BBMBC",
  "BetaPASS", "bfpwr", "cochranSize", "CoRpower", "CRTSize", "DelayedEffect.Design",
  "depower", "designsize", "easypower", "EBASS", "extraSuperpower", "FDRsamplesize2",
  "findn", "fPASS", "GenTwoArmsTrialSize", "ggpower", "H2x2Factorial",
  "ICC.Sample.Size", "InteractionPoweR", "intrinsicKappa", "irtpwr", "JMdesign",
  "kappaSize", "longpower", "lrstat", "MedianaDesigner", "metapower", "MetSizeR",
  "MIDN", "mixpower", "MKpower", "mlmpower", "mlpwr", "mpower", "MRMCsamplesize",
  "mthapower", "NPHMC", "nphPower", "npsurvSS", "odr", "pamm", "pass.lme", "PASSED",
  "peppwR", "phylosamp", "PICOTsize", "pmsesampling", "POSSA", "power.nb",
  "power4mome", "powerbrmsINLA", "powerCompRisk", "powerEQTL", "powergrid",
  "powerGWASinteraction", "powerHE", "powerLATE", "powerMediation", "powerNLSEM",
  "powerpkg", "powerPLS", "powerSurvEpi", "powertools", "PowerTOST", "powRICLPM",
  "PowRPriori", "presize", "PSpower", "pwr", "pwr2ppl", "pwr4exp", "pwrAB",
  "pwranova", "pwrRasch", "pwrss", "rashnu", "RCMsize", "RDSsamplesize",
  "rerandPower", "RMSTpowerBoost", "samplesize", "SampleSize4ClinicalTrials",
  "samplesize4surveys", "samplesizeCMH", "samplesizelogisticcasecontrol",
  "SampleSizeMeans", "SampleSizeR", "samplex", "semPower", "simpowa",
  "simpr.interaction", "simr", "SimTOST", "smartsizer", "sparrpowR", "Spower",
  "ssize.fdr", "ssizeRNA", "ssPilot", "SSRMST", "ssutil", "SteppedPower",
  "stepwedgepower", "Superpower", "survSNP", "swdpwr", "TrialSize",
  "twoCoprimary", "WebPower", "WMWssp",
  # widely used, title does not mention power or sample size
  "MBESS", "faux", "simglm", "paramtest", "BUCSS", "pmsampsize", "simsem",
  "SampleSizeProportions", "pwrFDR", "ssanv",
  # no longer on CRAN, or on Bioconductor, still cited
  "PowerUpR", "powerlmm", "mixedpower", "powsimR", "PROPER", "RNASeqPower",
  # named in hand-coded power analyses and in none of the groups above
  "TOSTER", "pwrSEM", "EMAtools", "DeclareDesign", "semTools",
  "PowerAnalysisIL", "MedPower", "APIMPower", "conflictPower",
  # met in the reports of whole collections (seven collections, December 2026)
  "pwr2", "rpact", "gsDesign", "GroupSeq", "powerly", "sjstats",
  "MRTSampleSizeBinary"
)

.power_software_rules <- function() {
  pkgs <- .power_software_packages()
  pkgs <- pkgs[order(-nchar(pkgs))]
  by_name <- stats::setNames(
    paste0("(?<![a-z0-9.])", gsub(".", "\\.", tolower(pkgs), fixed = TRUE),
           "(?![a-z0-9])"),
    pkgs)
  c(
    by_name,
    # software that is not an R package, or written in other ways
    # "G*Power3" and "G \u2217 Power" as well
    "G*Power"        = "\\bg\\s*[*\u2217-]?\\s*power(?![a-z])",
    "Superpower"     = "\\bsuper\\s+power\\b",
    "Morepower"      = "\\bmore[\\s-]*power\\b",
    "Pangea"         = "\\bpangea\\b",
    "POWSIM"         = "\\bpowsim\\b",
    "PASS"           = "\\bpass\\b|\\bncss\\b|power\\s+analysis\\s+and\\s+sample\\s+size\\s+software",
    "MATLAB"         = "\\bmatlab\\b|\\bsampsizepwr\\b",
    "Shiny app"      = "\\bshiny\\s*app(?:lication)?s?\\b",
    "calculator"     = "\\bcalculator\\b",
    "nQuery"         = "\\bnquery\\b",
    "Optimal Design" = "\\boptimal\\s*design\\b",
    "GLIMMPSE"       = "\\bglimmpse\\b",
    "MLPowSim"       = "\\bmlpowsim\\b",
    "PINT"           = "\\bpint\\b",
    "jpower"         = "\\bjpower\\b",
    "jamovi"         = "\\bjamovi\\b",
    "JASP"           = "\\bjasp\\b",
    "SAS"            = "\\bsas\\b|proc\\s+power",
    "Stata"          = "\\bstata\\b",
    "SPSS"           = "\\bspss\\b",
    "Minitab"        = "\\bminitab\\b",
    "Statistica"     = "\\bstatistica\\b",
    "MedCalc"        = "\\bmedcalc\\b",
    "Epi Info"       = "\\bepi\\s*info\\b",
    "power1d"        = "\\bpower1d\\b",
    "StatistikGuru"  = "\\bstatistikguru\\b",
    "mc_power_med"   = "\\bmc_power_med\\b",
    "PowerUp"        = "\\bpowerup(?![a-z0-9])",
    "StatsDirect"    = "\\bstatsdirect\\b",
    "Mplus"          = "\\bmplus\\b",
    "multiTree"      = "\\bmultitree\\b",
    "statsmodels"    = "\\bstatsmodels\\b",
    "stats"          = "\\bpower\\.(t|prop|anova)\\.test\\b",
    # last: any named tool above is more specific than "a simulation"
    "simulation"     = "simulat|monte\\s*carlo"
  )
}

# The known value for each answer in `x`: the name of the first rule in
# `rules` whose pattern matches, `other` for an answer no rule matches, NA
# for a missing one.
.power_canonical <- function(x, rules, other = "other") {
  lc <- tolower(trimws(as.character(x)))
  # a model often writes typographic hyphens and narrow spaces ("two\u2011sample
  # t\u2011test"), which the patterns do not expect
  lc <- gsub("[\u2010-\u2015\u2212]", "-", lc)
  lc <- gsub("[\u00a0\u2000-\u200a\u202f]", " ", lc)
  # "2 (group) x 3 (time) ANOVA" is a 2 x 3 ANOVA
  lc <- gsub("(\\d)\\s*\\([^)]*\\)\\s*(?=[x\u00d7]|\\w)", "\\1 ", lc, perl = TRUE)
  out <- rep(NA_character_, length(lc))
  given <- !is.na(lc) & nzchar(lc) & !lc %in% c("none", "null", "na", "n/a")
  out[given] <- other
  todo <- given
  for (i in seq_along(rules)) {
    hit <- todo & grepl(rules[[i]], lc, perl = TRUE)
    out[hit] <- names(rules)[[i]]
    todo <- todo & !hit
  }
  out
}

# Map a power table's category columns onto the known values (see above).
# For statistical_test, effect_size_metric and software, an answer that
# became "other" is kept in the *_other column, so nothing the model wrote is
# lost (the prompt-based path may already have filled *_other itself).
.power_canonicalise <- function(table) {
  fields <- list(
    power_type         = list(rules = .power_type_rules(), other = "unknown"),
    statistical_test   = list(rules = .power_test_rules(), other = "other"),
    effect_size_metric = list(rules = .power_es_rules(), other = "other"),
    software           = list(rules = .power_software_rules(), other = "other")
  )
  for (col in intersect(names(fields), names(table))) {
    raw <- as.character(table[[col]])
    canon <- .power_canonical(raw, fields[[col]]$rules, fields[[col]]$other)
    if (col != "power_type") {
      other_col <- paste0(col, "_other")
      given <- if (other_col %in% names(table)) as.character(table[[other_col]]) else
        rep(NA_character_, length(raw))
      raw[tolower(trimws(raw)) %in% "other"] <- NA
      table[[other_col]] <- ifelse(canon %in% "other", dplyr::coalesce(given, raw),
                                   NA_character_)
    }
    table[[col]] <- canon
  }
  table
}

# schema ----

.power_schema <- r"({
  "$schema": "https://json-schema.org/draft/2020-12/schema",
  "$id": "https://scienceverse.org/schema/power.json",
  "title": "Power Analyses",
  "description": "A power analysis.",
  "type": "object",
  "properties": {
    "text": {
      "description": "The specific text that contains all of the information used to determine this object's properties.",
      "type": ["string", "null"]
    },

    "power_type": {
      "description": "The type of power analysis. An 'apriori' power analysis is used to calculate the required sample size to achieve a desired level of statistical power given an effect size, statistical test, and alpha level. A 'sensitivity' analysis is used to estimate, given a sample size, which effect sizes a design has sufficient power (e.g., 80% or 90%) to detect, given a statistical test and alpha level. A 'posthoc' power analysis (also referred to as observed power, or retrospective power) uses an empirically observed effect size, and computes the achieved power for that empirically observed effect size, given a statistical test and alpha level.",
      "type": ["string", "null"],
      "enum": ["apriori", "sensitivity", "posthoc", "unknown", "none", null]
    },

    "statistical_test": {
      "description": "The statistical test used. Use null if unclear.",
      "type": ["string", "null"],
      "enum": [
        "paired t-test",
        "unpaired t-test",
        "one-sample t-test",
        "1-way ANOVA",
        "2-way ANOVA",
        "3-way ANOVA",
        "MANOVA",
        "regression",
        "chi-square",
        "correlation",
        "other",
        null
      ]
    },

    "statistical_test_other": {
      "description": "Free-text description if statistical_test is 'other', otherwise null.",
      "type": ["string", "null"]
    },

    "sample_size": {
      "description": "The sample size determined by or used in the power analysis. Give the total number if this is expressed as number per group.",
      "type": ["number", "null"],
      "minimum": 0
    },

    "alpha_level": {
      "description": "The alpha threshold used to determine significance.",
      "type": ["number", "null"],
      "exclusiveMinimum": 0,
      "maximum": 1
    },

    "power": {
      "description" : "The statistical power, expressed as a number between 0 and 1.",
      "type": ["number", "null"],
      "minimum": 0,
      "maximum": 1
    },

    "effect_size": {
      "description": "The numeric effect size used in or determined from the power analysis.",
      "type": ["number", "null"]
    },

    "effect_size_metric": {
      "description": "The effect size metric. Use 'unstandardised' for raw/non-standardized effects.",
      "type": ["string", "null"],
      "enum": [
        "Cohen's d",
        "Hedges' g",
        "Cohen's f",
        "partial eta squared",
        "eta squared",
        "unstandardised",
        "other",
        null
      ]
    },

    "effect_size_metric_other": {
      "description": "Free-text description if effect_size_metric is 'other', otherwise null.",
      "type": ["string", "null"]
    },

    "software": {
      "description": "The software used to conduct the power analysis.",
      "type": ["string", "null"],
      "enum": [
        "G*Power",
        "Superpower",
        "Pangea",
        "Morepower",
        "PASS",
        "pwr",
        "simr",
        "PowerUpR",
        "simulation",
        "InteractionPoweR",
        "pwrss",
        "other",
        null
      ]
    }
  },

  "required": [
    "power_type",
    "statistical_test",
    "statistical_test_other",
    "sample_size",
    "alpha_level",
    "power",
    "effect_size",
    "effect_size_metric",
    "effect_size_metric_other",
    "software"
  ],

  "additionalProperties": false
})"

# Rules that read the text ----
#
# The search for paragraphs and the values that can be read from the wording
# itself. Measured on 1,427 paragraphs that were read and coded by hand, and
# on 558 paragraphs coded by Cristian Mesquida (see the validation of the
# power module).

.power_has <- function(pattern, text) {
  grepl(pattern, text, perl = TRUE, ignore.case = TRUE)
}

# every match of `pattern` in one text, reduced to its first group, as numbers
.power_numbers <- function(pattern, text) {
  m <- regmatches(text, gregexpr(pattern, text, perl = TRUE, ignore.case = TRUE))[[1]]
  if (length(m) == 0) return(numeric())
  v <- sub(pattern, "\\1", m, perl = TRUE, ignore.case = TRUE)
  v <- suppressWarnings(as.numeric(gsub(",", "", v)))
  unique(v[!is.na(v)])
}

# Paragraphs that may be about a power analysis: wider than the word "power",
# so that "a 95% chance of detecting an effect" is found as well. The points
# below decide which of these are kept.
.power_wide_pattern <- function() paste(c(
  "power",
  "sample[- ]sizes?\\s+(?:\\w+\\s+){0,4}(?:calculat|determin|estimat|justif|plann|chosen|based|requir|need|rationale)",
  "(?:calculat|determin|estimat|justif|plann|requir|need)\\w*\\s+(?:\\w+\\s+){0,4}sample[- ]sizes?",
  "number\\s+of\\s+(?:participants|subjects|patients|observations)\\s+(?:\\w+\\s+){0,4}(?:requir|need|determin|calculat|based)",
  "1\\s*[-\u2212\u2013]\\s*(?:\u03b2|beta)",
  "\\b(?:\u03b2|beta)\\s*=\\s*0?\\.[0-9]",
  "type\\s+(?:ii|2)\\s+error",
  "(?:chance|probability|likelihood)\\s+(?:of|to)\\s+detect",
  "minim\\w+\\s+detectable",
  "smallest\\s+effect\\s+size\\s+of\\s+interest",
  "\\bsesoi\\b",
  "simulation[- ]based\\s+(?:sample|design)"
), collapse = "|")

# A power value printed with the result of a test, as statistics programs do
# ("F(2, 8) = 10.73, p = .010, partial eta squared = .573, power = .831"): observed, and so
# post hoc, power. A p value after a test statistic, or before an eta squared,
# must come first, so that "alpha = .05, power = .80" of an a priori analysis is
# not read as one.
.power_with_result_pattern <- function() paste0(
  "(?:\\b[Ft]\\w{0,3}\\s?\\([\\d., ]+\\)\\s?=[^()]{0,25}?\\bp\\s?[<=>]\\s?0?\\.\\d+|\\bp\\s?[<=>]\\s?0?\\.\\d+\\s?,\\s?(?:partial\\s+)?(?:\u03b7|eta))",
  "[^()]{0,40}?\\bpower\\s*(?:=|:|reached|was|of)\\s*(?:0?\\.\\d+|\\d{2}(?:\\.\\d+)?\\s?%)")

# The signs of a reported power analysis, each with its points. A paragraph's
# points are the sum over the signs it shows. The points are the rounded
# weights of a regression on the hand-coded paragraphs.
.power_signs <- function() {
  num <- "(?:0?\\.\\d+|\\d+(?:\\.\\d+)?)"
  list(
    # a power value close to the word power: "80% power", "power of .95"
    # (any value: post-hoc and sensitivity statements often report low power)
    power_value_near = list(points = 4, pattern = paste0(
      "\\bpower(?:ed)?\\b[^.;]{0,45}?(?:\\(|:|=|\\bof\\b|\\bwas\\b|\\bis\\b|\\bat\\b|>|\u2265|~|\u2248|\\breached\\b|\\bremained\\b|\\bexceed\\w*|\\babove\\b|\\bhas\\b|\\bhad\\b)",
      "\\s*(?:\\w+\\s+){0,2}?[(>~\u2248\u2265]?\\s*(?:0?\\.\\d+(?!\\d*\\s*%)|\\d{1,3}(?:\\.\\d+)?\\s*(?:%|per\\s?cent))",
      "|\\d{1,3}(?:\\.\\d+)?\\s*(?:%|per\\s?cent)\\s*(?:\\w+\\s+){0,2}?(?:power|chance\\s+(?:of|to)|probability\\s+(?:of|to)|likelihood\\s+(?:of|to))")),
    sensitivity = list(points = 3, pattern =
      "sensitivity\\s+(?:power\\s+)?analys|sensitivity\\s+power|minim\\w+\\s+detectable|smallest\\s+(?:detectable\\s+)?effect"),
    power_analysis = list(points = 3, pattern =
      "power[- ](?:analys[ie]s|calculations?|computations?|estimat\\w+|simulations?|considerations?)|\\bpower\\s+was\\s+(?:calculated|computed|estimated|determined)"),
    posthoc = list(points = 3, pattern =
      "post[- ]?hoc\\s+power|observed\\s+power|achieved\\s+power|retrospective\\s+power"),
    power_with_result = list(points = 4, pattern = .power_with_result_pattern()),
    power_value = list(points = 2, pattern = paste0(
      "\\d{2}(?:\\.\\d+)?\\s*%\\s*(?:statistical\\s+)?(?:power|chance\\s+(?:of|to)\\s+detect|probability\\s+(?:of|to)\\s+detect)",
      "|power\\s*(?:\\([^)]{0,12}\\)\\s*)?(?:level\\s*)?(?:=|of|was|at|is|to|set\\s+(?:at|to)|:|>|\u2265|above|greater\\s+than|exceed\\w*)\\s*(?:at\\s+least\\s+|approximately\\s+|about\\s+)?(?:0?\\.\\d+|\\d{2}(?:\\.\\d+)?\\s*%)",
      "|1\\s*[-\u2212\u2013]\\s*(?:\u03b2|beta)")),
    detect = list(points = 2, pattern =
      "to\\s+detect|detecting|detectable|detection\\s+of\\s+(?:an?|the)\\s+effect"),
    carried_out = list(points = 2, pattern = paste0(
      "(?:conducted|performed|ran|run|carried\\s+out|computed|calculated|used|using)\\s+(?:\\w+\\s+){0,4}?(?:power|sample[- ]size|simulation)",
      "|(?:power|sample[- ]size)\\s+(?:analys[ie]s|calculations?)\\s+(?:\\([^)]*\\)\\s+)?(?:was|were)\\s+(?:conducted|performed|run|carried|used|based)",
      "|(?:analys[ie]s|calculations?|simulations?)\\s+(?:\\w+\\s+){0,3}?(?:indicated|showed|revealed|suggested|determined|yielded)")),
    sample_value = list(points = 2, pattern =
      "\\bN\\s*=\\s*\\d|\\bn\\s*=\\s*\\d|\\d[\\d,]*\\s+(?:\\w+[- ]){0,2}?(?:participants?|subjects?|children|students?|adults?|patients?|respondents?|individuals?|observations|dyads|pairs|athletes|players|dogs|animals)"),
    software = list(points = 2, pattern =
      "\\bg\\s?[*\u2217-]?\\s?power|\\bpwr\\b|\\bsimr\\b|superpower|webpower|\\bpangea\\b|sempower|mixedpower|morepower|\\bfaux\\b|\\bPASS\\s+\\d|nquery|glimmpse|powerlmm|longpower|\\bsimglm\\b|pwrss|\\bpower\\.t\\.test"),
    software_authors = list(points = 2, pattern =
      "faul\\s|erdfelder|champely|green\\s*(?:&|and)\\s*macleod|lakens\\s*(?:&|and)\\s*caldwell|westfall"),
    effect_words = list(points = 1, pattern =
      "effect\\s+sizes?|(?:small|medium|moderate|large)(?:[- ]to[- ](?:medium|moderate|large))?[- ](?:sized\\s+)?effects?|sized?\\s+effects?|cohen"),
    effect_value = list(points = 1, pattern = paste0(
      "(?:\\bd[zs]?|\\bf\\s?(?:2|\u00b2)?|\\bg|\\br|\u03c1|\u03b7\\s?p?\\s?(?:2|\u00b2)?|\\bR\\s?(?:2|\u00b2)|\\bOR|\\bHR|\u03c9\\s?(?:2|\u00b2)?|\u03b4)\\s*(?:=|of|>|\u2265)\\s*[-\u2212]?\\s?", num)),
    alpha = list(points = 1, pattern = paste0(
      "(?:\\balpha|\u03b1|significance\\s+level|type\\s+I\\s+error)\\s*(?:level|error|rate)?\\s*(?:\\(\u03b1\\)\\s*)?(?:(?:is|was|were)\\s+)?(?:=|of|at|set\\s+(?:at|to)|:)?\\s*", num)),
    sample_needed = list(points = 1, pattern = paste0(
      "(?:required|needed|necessary|minimum|minimal|sufficient|adequate|target(?:ed)?|planned)\\s+(?:\\w+\\s+){0,2}?(?:sample|\\bN\\b|number\\s+of|participants)",
      "|(?:participants?|subjects?|sample\\s+size|observations)\\s+(?:\\w+\\s+){0,3}?(?:(?:was|were|is|are|would\\s+be)\\s+)?(?:required|needed|necessary|sufficient)",
      "|(?:would|will)\\s+(?:need|require)|we\\s+(?:needed|required|aimed|planned)")),
    assumption = list(points = 1, pattern =
      "given\\s+(?:our|the|this|an?)|assuming|based\\s+on\\s+(?:an?|the|our|previous|prior|pilot)|expected\\s+effect|pilot"),
    # signs against: text about power that is not the study's own analysis
    teaching = list(points = -1, pattern =
      "\\byou(?:r)?\\b|imagine|suppose|for\\s+example|for\\s+instance|researchers?\\b|respondents?\\s+(?:indicated|reported|said)|rule[s]?\\s+of\\s+thumb|guidelines?\\s+suggest|in\\s+general|typical(?:ly)?\\b|\\bstudies\\b|\\bpapers\\b|\\bfield\\b"),
    other_studies = list(points = -1, pattern = paste0(
      "(?:original|previous|prior|earlier|past|published|many|most|these|those|included|primary)\\s+(?:stud(?:y|ies)|research|work|experiments?|findings)\\s+(?:\\w+\\s+){0,4}?(?:power|underpower|sample)",
      "|replications?\\s+(?:had|have|were)|median\\s+power|average\\s+power|power\\s+of\\s+(?:the\\s+)?(?:original|previous|prior|included|primary|published)|literature|meta[- ]analy")),
    other_power = list(points = -2, pattern = paste0(
      "power\\s+output|peak\\s+power|mean\\s+power|muscle|\\bwatts?\\b|\\d\\s?W\\b|\\bHz\\b|spectral|band\\s+power|theta|gamma|\\beeg\\b|oscillat|power\\s+spectr|jump|sprint|cycling|torque",
      "|power\\s+law|explanatory\\s+power|predictive\\s+power|discriminat\\w+\\s+power|purchasing\\s+power|computing\\s+power|processing\\s+power|social\\s+power|sense\\s+of\\s+power",
      "|power\\s+(?:pos|condition|prime|manipulation|holders?|differen|relation|dynamic|distance|structure)|(?:high|low)[- ]power\\s+(?:participants|condition|group|individuals|role)|powerful|powerless|political\\s+power|in\\s+power\\b")),
    replication = list(points = -2, pattern =
      "original\\s+(?:stud(?:y|ies)|effects?|authors?|findings?|experiments?|samples?|results?|analys[ie]s)|small[- ]telescopes?|33\\s?%\\s+power|replication\\s+(?:stud(?:y|ies)|attempts?|projects?|success|rates?)|replications\\b|replicab")
  )
}

# signs in the heading of the paragraph's section
.power_header_signs <- function() list(
  list(points = 1, pattern = "power|sample\\s+size|participants|sampling|sample$|subjects"),
  list(points = 1, pattern = "method|participant|sample|design|procedure|subject|power|statistic|analys|material|data")
)

# The points of each paragraph: how strongly its wording says that it reports
# a power analysis of the study itself.
.power_points <- function(text, header = NULL) {
  text <- gsub("\\s+", " ", text)
  points <- rep(0, length(text))
  for (sign in .power_signs()) {
    points <- points + sign$points * .power_has(sign$pattern, text)
  }
  if (!is.null(header)) {
    header[is.na(header)] <- ""
    for (sign in .power_header_signs()) {
      points <- points + sign$points * .power_has(sign$pattern, header)
    }
  }
  points
}

# Letters of mathematical type (the italic d, z, alpha and beta that some
# publishers use in formulas) as plain letters, and the dashes and the
# typographic minus sign as a hyphen, so that one pattern reads all of them.
.power_plain <- function(text) {
  from <- c(0x1D434:0x1D44D, 0x1D44E:0x1D454, 0x1D456:0x1D467, 0x1D6FC, 0x1D6FD, 0x1D6FF, 0x1D702, 0x1D70C)
  to <- c(LETTERS, letters[1:7], letters[9:26], "\u03b1", "\u03b2", "\u03b4", "\u03b7", "\u03c1")
  text <- enc2utf8(text)
  for (k in which(grepl("[\U0001D400-\U0001D7FF]", text, perl = TRUE))) {
    for (j in seq_along(from)) text[k] <- gsub(intToUtf8(from[j]), to[j], text[k], fixed = TRUE)
  }
  # the German sharp s, printed for beta: "1 - \u00df = 0.8"
  text <- gsub("(?<![A-Za-z\u00c0-\u024f])\u00df(?![A-Za-z\u00c0-\u024f])", "\u03b2", text, perl = TRUE)
  # letters that look like eta and are printed for it
  text <- gsub("[\u019e\u0273\u014b]", "\u03b7", text, perl = TRUE)
  gsub("[\u2212\u2013]", "-", text)
}

# The sentences of a paragraph. The full stop of "et al.", "e.g.", "i.e.",
# "vs." and "cf." does not end a sentence.
.power_sentences <- function(text) {
  trimws(unlist(strsplit(text, "(?<=[.!?])(?<!et al\\.)(?<!e\\.g\\.)(?<!i\\.e\\.)(?<!vs\\.)(?<!cf\\.)\\s+(?=[A-Z(])", perl = TRUE)))
}

# Whole numbers written as words, from four to nine hundred ninety-nine, as
# digits: "twenty-four participants", "one hundred thirty-nine students".
# "one", "two" and "three" stay words ("one-tailed", "two groups").
.power_number_words <- function(text) {
  ones <- c(one = 1, two = 2, three = 3, four = 4, five = 5, six = 6, seven = 7, eight = 8, nine = 9,
            ten = 10, eleven = 11, twelve = 12, thirteen = 13, fourteen = 14, fifteen = 15,
            sixteen = 16, seventeen = 17, eighteen = 18, nineteen = 19)
  tens <- c(twenty = 20, thirty = 30, forty = 40, fifty = 50, sixty = 60, seventy = 70, eighty = 80, ninety = 90)
  digit <- paste(names(ones)[1:9], collapse = "|")
  small <- paste0("(?:(?:", paste(names(tens), collapse = "|"), ")(?:[- ](?:", digit, "))?|", paste(rev(names(ones)), collapse = "|"), ")")
  pattern <- paste0("\\b(?:(?:", digit, "|a)\\s+hundred(?:\\s+(?:and\\s+)?", small, ")?|", small, ")\\b")
  value <- function(word) {
    total <- 0
    for (w in strsplit(tolower(word), "[- ]+")[[1]]) {
      if (w == "hundred") total <- max(total, 1) * 100
      else if (w %in% names(ones)) total <- total + ones[[w]]
      else if (w %in% names(tens)) total <- total + tens[[w]]
    }
    if (total >= 4) as.character(total) else word
  }
  m <- gregexpr(pattern, text, perl = TRUE, ignore.case = TRUE)
  regmatches(text, m) <- lapply(regmatches(text, m), \(w) vapply(w, value, "", USE.NAMES = FALSE))
  text
}

# one value, or NA when the text gives none or more than one
.power_one <- function(v) if (length(v) == 1) v else NA_real_

# Reading alpha, power and effect size: one mechanism. Every number in the
# sentences about the power analysis gets one label (alpha, power, type II
# error, effect size, sample size, or something else), from the kind of
# number it is (a decimal below 1, a percentage, a whole number) and from the
# nearest word or symbol that says what it is: first one standing directly
# before the number, then what follows the number, then a word further back
# in the same part of the sentence. A number has one label only, so the power
# is never also read as the effect size. Years of citations, versions of
# software, numbers of studies and tables, and counts of groups, trials or
# simulations are set aside. Sentences that report the result of a test and
# do not speak of power are left out.

.power_label_person <- function() "(?:participants?|subjects?|people|persons?|individuals?|children|students?|adults?|patients?|respondents?|infants?|volunteers?|athletes?|players?|dyads?|pairs?|couples?|animals?|mice|rats|dogs|women|men|workers|users|teachers|employees|completers?|runners?|undergraduates?|adolescents?|girls|boys|speakers?|raters?|learners?|caregivers?|parents?|families|twins|females|males|controls|carriers|recruits|members|listeners?|readers?|drivers?|nurses?|clients?|veterans?|smokers?|pupils?|applicants?|mothers?|fathers?|consumers?|voters?|residents?|physicians?|managers?|customers?|observations?|cases|data\\s?sets|swimmers?|cyclists?|sprinters?|footballers?|soldiers?|officers?|musicians?|dancers?|toddlers?|babies|youths?|seniors?|elders|survivors?|donors?|twins|siblings|teams?|responses)"
.power_label_counted <- function() "(?:groups?|measurements?|predictors?|covariates?|levels?|conditions?|factors?|variables?|items|trials|sessions|blocks|studies|experiments?|repetitions|time\\s?points|measures|waves|classes|sites|labs|simulations|iterations|replications|runs|years|months|weeks|days|hours|minutes|min|ms|s|seconds|points?|degrees|tests|comparisons|cells|arms|clusters|schools|stimuli|words|pictures|images|scenes|sets|times|df|kg|cm|mm|m|ml|mg|Hz|SDs?|standard\\s+deviations?|percentage)"
# the symbols and names of effect sizes, with the name of the measure
.power_label_symbols <- function() c(
  "partial eta squared" = "(?:partial\\s+(?:eta|\u03b7)[- ]?(?:squared|2|\u00b2)?|\u03b7\\s*(?:2|\u00b2)?\\s*_?\\s*p\\s*(?:2|\u00b2)?|\u03b7\\s*p\\s*(?:2|\u00b2))",
  "eta squared" = "(?:eta[- ]squared|\u03b7\\s*(?:2|\u00b2)?)",
  "Hedges' g" = "(?:hedges['\u2019]?s?\\s*g|(?-i:\\bg))",
  "Cohen's d" = "(?:cohen['\u2019]?s?\\s*d(?:[ _]?(?:z|av|rm|s))?|(?-i:\\bd)(?:[ _]?(?:z|av|rm))?)",
  "f2" = "(?:cohen['\u2019]?s?\\s*f|(?-i:\\bf))\\s*(?:\\^?2|\u00b2)",
  "Cohen's f" = "(?:cohen['\u2019]?s?\\s*f|(?-i:\\bf))",
  "r" = "(?:\\|?(?-i:\\br|\u03c1)\\|?|\\brho)",
  "odds ratio" = "(?:odds\\s+ratio(?:\\s*\\(OR\\))?|(?-i:\\bOR\\b))",
  "hazard ratio" = "(?:hazard\\s+ratio(?:\\s*\\(HR\\))?|(?-i:\\bHR\\b))",
  "log odds" = "log[- ]odds(?:\\s+ratio)?",
  "unstandardised" = "(?:unstandardi[sz]ed\\s+(?:regression\\s+)?(?:coefficient|effect|estimate|slope)s?|(?-i:\\bb)(?!['\u2032\u2019]))",
  "w" = "(?:cohen['\u2019]?s?\\s*w|(?-i:\\bw)|\u03c9|\\bomega)",
  "phi" = "(?:\u03c6|\u03d5|\\bphi\\b)",
  "Cramer's V" = "cram[e\u00e9]r['\u2019]?s?\\s*V",
  "standardised mean difference" = "(?:standardi[sz]ed\\s+mean\\s+differences?|(?-i:\\bSMD\\b))",
  "RMSEA" = "(?-i:\\bRMSEA\\b)",
  "R2" = "(?-i:\\bR)\\s*(?:2|\u00b2)",
  "delta" = "\u03b4",
  "beta weight" = "(?:(?-i:\\bb)['\u2032\u2019]|standardi[sz]ed\\s+(?:regression\\s+)?(?:coefficient|beta|\u03b2)|(?:detect\\w*|effects?(?:\\s+sizes?)?|SESOI(?:\\s+values?)?|coefficients?|slopes?|paths?|weights?|\u0394)\\s*(?:\\(\\s*)?(?:(?!power|alpha)[\\w-]+\\s+){0,3}?\\|?(?:\u03b2|beta\\b)\\|?)")
# class, pattern, largest distance to the number
.power_label_keys <- function() list(
  c("type2", "(?:\u03b2|\\bbeta|type\\s+(?:II|2|two))[\\s-]*err(?:or)?\\.?(?:\\s+(?:prob\\w*\\.?|rate))?|type\\s+(?:II|2|two)\\b", 30),
  c("power", "\\bPWR\\b|\\bpower(?:ed)?\\b|chance\\s+(?:of|to)\\s+(?:correctly\\s+)?(?:detect|reject|find|observ)\\w*|probability\\s+(?:of|to)\\s+(?:detect|identify|find|observ)\\w*", 32),
  c("alpha", "\\balpha\\b|\u03b1|\u0251|significance(?:\\s+(?:level|threshold|criterion|value))?|type\\s+(?:I|1|one)\\b(?:\\s+error(?:\\s+(?:rate|probability))?)?|false[- ]positive(?:\\s+rate)?|\\berror(?:\\s+rate)?\\s+prob\\w*\\.?|\\balpha\\s+risk|(?-i:\\bp)[- ]levels?", 40),
  c("beta", "\u03b2|\\bbeta\\b", 14),
  c("pval", "(?-i:\\bp)(?:[- ]values?)?(?=\\s*[<=\u2264>])", 4),
  c("other", "\\bdf\\b|degrees\\s+of\\s+freedom|(?-i:\\b(?:M|SD|SE|SEM|Mdn|BF|BFs|CI|ICC|AUC|Mz|SDz|MSE)\\b)|(?-i:\\b[tFzZ])\\s*(?:\\([^)]*\\))?(?=\\s*[=<>])|\u03c7\\s*(?:2|\u00b2)?(?:\\s*\\([^)]*\\))?|bayes\\s+factors?|\u03bb|lambda|non-?centrality|critical\\s+(?:F|t|z|values?)\\b|\\bage[sd]?\\b|intraclass|reliab\\w+|cronbach\\S*(?:\\s+(?:alpha|\u03b1))?|non-?sphericity(?:\\s+correction)?|\u03b5|epsilon|attrition|drop-?outs?|exclu\\w+|missing|response\\s+rate|confidence|interval|bounds?|range[sd]?|standard\\s+deviation|variance|\\bmeans?\\b|allocation\\s+ratio|number\\s+of\\s+(?:groups|measurements|predictors|covariates|tests|comparisons|simulations|iterations|samples|levels|conditions|trials|items|studies)|correlations?\\s+(?:among|between|across)\\b|\u03c3\\w*|\u03bc\\w*|\\bversion\\b|\\bk\\b(?=\\s*=)", 30),
  c("n", "(?<![\\w])N(?:\\s+(?:required|needed))?(?=\\s*(?:=|of\\b|>|\u2265))|\\bsample\\s+sizes?\\b|\\bsample\\b|\\btotal\\s+of\\b|\\bminimum\\s+of\\b", 40),
  c("es", "effect\\s+sizes?(?:\\s*\\(\\s*(?-i:F)(?=\\s*=))?|\\bES\\b|SESOI|smallest\\s+effect(?:\\s+sizes?)?(?:\\s+of\\s+interest)?", 26),
  c("esweak", "\\beffects?\\b|\\bdifferences?\\b|\\bcoefficients?\\b|\\bestimates?\\b", 20),
  c("corr", "\\bcorrelations?(?:\\s+coefficients?)?\\b", 20))
.power_label_is_result <- function(s) .power_has("\\b(?:[tFzr]|\u03c7\\s*(?:2|\u00b2)?)\\s*\\(\\s*\\d[^)]{0,14}\\)\\s*[=<>]", s) & !.power_has("power", s)
.power_label_blank <- function(pattern, x) { m <- gregexpr(pattern, x, perl = TRUE, ignore.case = TRUE); regmatches(x, m) <- lapply(regmatches(x, m), \(h) strrep("#", nchar(h))); x }
# what is no value of the analysis: years of citations, versions of software, numbers of studies and tables
.power_label_mask <- function(x) {
  # a symbol between asterisks or bars: "*f*2 = 0.25", "(|dz|) of 0.23"
  x <- gsub("\\*([A-Za-z\u03b1-\u03c9]{1,2})\\*", " \\1 ", x, perl = TRUE)
  x <- gsub("\\|([A-Za-z\u03b1-\u03c9][a-z]{0,2})\\|", " \\1 ", x, perl = TRUE)
  x <- gsub("\\(?\\s*1\\s*-?\\s*(?:\u03b2|beta|(?-i:b)\\b)(?:\\s+err(?:or)?\\.?\\s+prob(?:ability)?\\.?)?\\s*\\)?", " PWR ", x, perl = TRUE, ignore.case = TRUE)
  x <- .power_label_blank("G\\s?[*-]?\\s?Power(?:\\s*\\(?(?:version\\s*)?\\d+(?:\\.\\d+)*)?|\\b(?:version|v\\.|ver\\.)\\s*\\d+(?:\\.\\d+)*|\\d+(?:\\.\\d+){2,}", x)
  x <- .power_label_blank("(?<!=\\s)(?<!=)\\b(?:19|20)\\d{2}[a-z]?\\b(?!\\s+(?:[\\w-]+\\s+){0,2}?(?:participants|subjects|people|individuals|respondents|students|adults|children|patients))", x)
  x <- .power_label_blank("\\[\\d+(?:\\s*[,\u2013-]\\s*\\d+)*\\]|\\b(?:Stud(?:y|ies)|Experiments?|Exp\\.|Tables?|Figures?|Fig\\.|Hypothes[ie]s|Models?|Equations?|Box|Steps?|Phases?|Sections?|Appendix|Wave|Sample|Aim)\\s+\\d+[a-z]?(?:\\s*(?:and|&|,|-|\u2013|to)\\s*\\d+[a-z]?)*|\\bH\\d+[a-z]?\\b|\\d+\\s*(?:\\([^)]*\\)\\s*)?[x\u00d7]\\s*\\d+(?:\\s*[x\u00d7]\\s*\\d+)*|\\d+(?:\\.\\d+)?\\s*%\\s*(?:CIs?|confidence|credib)", x)
  x
}
.power_label_find <- function(x) {
  m <- gregexpr("(?<![\\w.,/#])-?(?:\\d{1,3}(?:,\\d{3})+|\\d*\\.\\d+|\\d+)(?![\\w#]|,\\d|\\.\\d{2}|\\s*/\\s*\\d|\\s*:\\s*\\d)", x, perl = TRUE)[[1]]
  if (m[1] < 0) return(NULL)
  d <- data.frame(at = as.integer(m), end = as.integer(m) + attr(m, "match.length") - 1L)
  d$txt <- substring(x, d$at, d$end); d$pct <- grepl("^\\s*%", substring(x, d$end + 1, d$end + 3))
  d$value <- abs(as.numeric(gsub(",", "", d$txt))); d$int <- !grepl("\\.", d$txt) & !d$pct; d
}
.power_label_keywords <- function(x) {
  out <- NULL
  add <- function(class, pattern, far, name = NA) {
    m <- gregexpr(pattern, x, perl = TRUE, ignore.case = TRUE)[[1]]
    if (m[1] > 0) out <<- rbind(out, data.frame(at = as.integer(m), end = as.integer(m) + attr(m, "match.length") - 1L, class = class, far = as.numeric(far), name = name))
  }
  for (k in .power_label_keys()) add(k[1], k[2], k[3])
  for (nm in names(.power_label_symbols())) add("symbol", paste0("(?<![\\w\u03b7])", .power_label_symbols()[[nm]], "s?(?![A-Za-z])(?=\\s*(?:\\([^)]{0,12}\\)\\s*)?\\)?\\s*(?:=|\u2248|\u2245|~|\u2265|>|<|\u2264|of\\b|at\\b|was\\b|is\\b|equal|greater|larger|above|as\\s+(?:small|low)|between|from|,\\s+of))"), 22, nm)
  if (is.null(out)) return(out)
  # a longer keyword goes before a shorter one that lies inside it; the order above settles ties
  out <- out[order(out$at, -(out$end - out$at)), ]
  keep <- rep(TRUE, nrow(out))
  for (i in seq_len(nrow(out))) if (keep[i]) keep[seq_len(nrow(out)) > i & out$at <= out$end[i] & out$end <= out$end[i] & !(out$class == "symbol" & out$class[i] %in% c("es", "esweak", "corr", "other"))] <- FALSE
  out[keep, ]
}
.power_label_fits <- function(class, n) switch(class,
  alpha = (!n$pct && !n$int && n$value > 0 && n$value <= .2) || (n$pct && n$value > 0 && n$value <= 20),
  pval = !n$pct && !n$int && n$value <= .2,
  power = (!n$pct && !n$int && n$value > .05 && n$value <= 1) || (n$pct && n$value > 5 && n$value <= 100),
  beta = , type2 = (!n$pct && !n$int && n$value < 1) || (n$pct && n$value < 100),
  n = n$int && n$value >= 4,
  symbol = , es = , esweak = !n$pct || TRUE, other = TRUE, FALSE)
# the label of every number of one sentence
.power_label_kind <- function() "(?:statistical\\s+|a\\s+priori\\s+|two-tailed\\s+|one-tailed\\s+|observed\\s+|achieved\\s+|actual\\s+|estimated\\s+|post[- ]hoc\\s+|level\\s+of\\s+)*"
.power_label_tight <- function() "^\\s*(?:\\([^)]{0,40}\\)\\s*)?\\)?\\s*(?:(?:ha[sd]\\s+|with\\s+)?(?:an?\\s+)?(?:levels?|values?|rates?)\\s+)?(?:(?:=|:|of|at|to|was|is|were|equal(?:s|\\s+to)?|(?:was\\s+|is\\s+|were\\s+)?(?:set|fixed)\\s+(?:at|to)|\u2265|>=?|<=?|\u2264|~|\u2248|,|as\\s+(?:small|low|large|high)\\s+as|(?:greater|larger|smaller|less)\\s+than|above|below|between|from|around)\\s*){0,2}(?:about\\s+|approximately\\s+|at\\s+least\\s+|around\\s+|roughly\\s+|a\\s+minimum\\s+of\\s+)?[(\\[|~\u2248>\u2265<\u2264]?\\s*(?:i\\.e\\.,?\\s*)?$"
.power_label_copula <- function() "(?:\\bwas|\\bis|\\bare|\\bwere|\\bbe|\\bequals?|\\bequal\\s+to|\\bto\\s+equal|\\babout|\\bapproximately|\\bthan|\\bat|\\bof|:|=|>|\u2265|~)\\s*(?:about\\s+|approximately\\s+|only\\s+|at\\s+least\\s+)?[(~]?\\s*$"
.power_label_sentence <- function(x) {
  y <- .power_label_mask(x); n <- .power_label_find(y); if (is.null(n)) return(NULL)
  k <- .power_label_keywords(y)
  if (!is.null(k)) n <- n[!vapply(seq_len(nrow(n)), \(i) any(k$at <= n$at[i] & k$end >= n$end[i]), TRUE), , drop = FALSE]
  if (!nrow(n)) return(NULL)
  n$label <- NA_character_; n$name <- NA_character_; n$per <- FALSE; n$sentence <- x; n$masked <- y; n$how <- ""
  for (i in seq_len(nrow(n))) {
    after <- substr(y, n$end[i] + 1, n$end[i] + 60)
    left_edge <- max(c(0L, n$end[seq_len(i - 1)], unlist(gregexpr(";", substr(y, 1, n$at[i]), fixed = TRUE))))
    between <- substr(y, left_edge + 1, n$at[i] - 1)
    one <- n[i, ]
    set <- function(lab, how, nm = NA_character_) { n$label[i] <<- lab; n$name[i] <<- nm; n$how[i] <<- how }
    n$per[i] <- one$int && .power_has("^\\s*(?:[\\w-]+\\s+){0,3}?(?:per|in\\s+each|for\\s+each|each)\\b|^\\s*/\\s?group", after)
    # a range or a list: the label of the number before
    if (i > 1 && grepl("^\\s*%?\\s*(?:-|\u2013|to|and|or)\\s*$", between, perl = TRUE) && !is.na(n$label[i - 1]) && n$label[i - 1] %in% c("symbol", "es", "esweak", "other") && n$pct[i] == n$pct[i - 1] && n$int[i] == n$int[i - 1]) { set(n$label[i - 1], "list", n$name[i - 1]); next }
    # a whole number that counts something
    if (one$int && one$value >= 4 && .power_has(paste0("^\\s*(?:(?!per\\b|each\\b|of\\b|to\\b|and\\b|or\\b)[\\w-]+\\s+){0,2}?", .power_label_person(), "\\b"), after)) { set("n", "unit"); next }
    if (one$int && .power_has(paste0("^\\s*-?(?:(?!per\\b|each\\b|of\\b|to\\b|and\\b|or\\b)[\\w-]+\\s+){0,1}?", .power_label_counted(), "\\b"), after)) { set("other", "unit"); next }
    # the nearest word or symbol before the number, within its reach
    found <- NULL
    if (!is.null(k)) {
      c0 <- k[k$end < n$at[i] & k$end > left_edge & (n$at[i] - k$end - 1) <= k$far, , drop = FALSE]
      c0 <- c0[order(-c0$end), , drop = FALSE]
      for (j in seq_len(nrow(c0))) {
        gap <- substr(y, c0$end[j] + 1, n$at[i] - 1); cl <- c0$class[j]
        if (cl == "corr") { cl <- "esweak"; c0$name[j] <- "r" }
        near <- grepl(.power_label_tight(), gap, perl = TRUE, ignore.case = TRUE)
        if (!.power_label_fits(cl, one)) next
        if (cl != "symbol" && grepl("(?<![A-Za-z])[A-Za-z]{1,2}\\s*=\\s*$", gap, perl = TRUE) && !grepl("(?<![A-Za-z])(?:[Nn]|of|is|at|to)\\s*=\\s*$", gap, perl = TRUE)) next
        if (cl %in% c("symbol", "es", "esweak") && one$int && (!near || one$value > 5)) next
        if (cl == "other" && !near && nchar(gap) > 14) next
        if (cl == "power" && .power_has("detect|effect|differen|correl|alpha|\u03b1|sample|signific|analys|calculat", gap)) next
        if (cl %in% c("alpha", "n") && .power_has("power|effect|\u03b2|beta", gap)) next
        if (cl == "n" && .power_has("\\b(?:in|from|with|and|for|the)\\s*$", gap) && !.power_has("sample\\s+sizes?\\s+for", substr(y, c0$at[j], n$at[i]))) next
        if (cl == "esweak" && !near) next
        if (cl == "esweak" && one$pct) {
          pk <- k[k$class == "power" & k$end < c0$at[j] & k$end > left_edge, , drop = FALSE]
          if (nrow(pk) && .power_has("^\\s*(?:for|of|to\\s+detect)\\s+(?:th\\w+|an?|each|our)\\s+(?:[\\w-]+\\s+){0,3}$", substr(y, max(pk$end) + 1, c0$at[j] - 1))) next
        }
        # the symbol in parentheses after the words: "the smallest effect size (f) that ... was .12"
        if (cl %in% c("es", "esweak") && is.na(c0$name[j])) c0$name[j] <- .power_label_in_parentheses(substr(y, c0$end[j] + 1, c0$end[j] + 30))
        # the name before the words ("a Cohen's d effect size of 0.16") or in parentheses after the value ("an effect size of 0.40 (Cohen's f)")
        if (cl == "es" && is.na(c0$name[j])) c0$name[j] <- .power_label_before(substr(y, max(1, c0$at[j] - 30), c0$at[j] - 1))
        if (cl %in% c("es", "esweak") && is.na(c0$name[j])) c0$name[j] <- .power_label_in_parentheses(sub("^\\s*%?", "", after))
        if (cl == "pval" && grepl("\\d\\s*\\]?\\)?\\s*,\\s*$", substr(y, max(1, c0$at[j] - 6), c0$at[j] - 1), perl = TRUE)) { cl <- "other" }
        found <- list(class = cl, name = c0$name[j], near = near); break
      }
    }
    if (!is.null(found) && found$near) { set(found$class, "near", found$name); next }
    # what stands just after the number
    if (.power_has(paste0("^\\s*%?\\s*\\)?\\s*(?:\\([^)]{0,60}\\)\\s*)?", .power_label_kind(), "(?:power\\b|chance\\s+(?:of|to)\\s+(?:correctly\\s+)?(?:detect|reject|find|observ|identif)|probability\\s+(?:of|to)\\s+(?:detect|identif|find|observ))"), after) && .power_label_fits("power", one)) { set("power", "after"); next }
    if (.power_has("^\\s*%?\\s*(?:\\(\\s*)?(?:two-(?:sided|tailed)\\s+|one-(?:sided|tailed)\\s+)?(?:alpha\\b|\u03b1|significance\\b|criterion\\s+(?:of|for)\\s+(?:statistical\\s+)?significance|type\\s+I\\b|level\\s+of\\s+significance)", after) && .power_label_fits("alpha", one)) { set("alpha", "after"); next }
    if (.power_has("^\\s*%?\\s*(?:for\\s+(?:the\\s+)?)?(?:correlations?\\s+(?:among|between|across)|of\\s+(?:the\\s+)?variance|SDs?\\b|standard\\s+deviations?|attrition|drop|more\\b|response)", after)) { set("other", "after"); next }
    if (!is.null(found)) { set(found$class, "far", found$name); next }
    if (one$int && n$per[i] && one$value >= 4) { set("n", "per"); next }
    if (one$int && one$value >= 4 && .power_has("^\\s*(?:\\w+\\s+)?(?:(?:was|were|is|are|would\\s+be|will\\s+be)\\s+)?(?:needed|required|necessary|sufficient)\\b", after)) { set("n", "after"); next }
  }
  # a range of sample sizes ("41 to 67 subjects", "between 25 and 30 participants"): its start counts
  for (i in seq_len(nrow(n))[-1]) if (n$int[i] && n$int[i - 1] && n$label[i] %in% "n" && (is.na(n$label[i - 1]) || n$label[i - 1] %in% "n") && n$value[i - 1] >= 4 && n$value[i - 1] < n$value[i]) {
    b <- substr(y, n$end[i - 1] + 1, n$at[i] - 1)
    if (grepl("^\\s*(?:-|\u2013|to)\\s*$", b, perl = TRUE) || (grepl("^\\s*and\\s*$", b, perl = TRUE) && grepl("between\\s+(?:N\\s*=\\s*)?$", substr(y, 1, n$at[i - 1] - 1), perl = TRUE, ignore.case = TRUE))) {
      n$label[i - 1] <- "n"; n$per[i - 1] <- n$per[i]; n$label[i] <- "other"; n$how[i] <- "range end" }
  }
  # "a power and an alpha level of 0.80 and 0.05, respectively": the words in their order
  for (i in seq_len(nrow(n))[-1]) if (grepl("^\\s*%?\\s*\\)?,?\\s*respectively", substr(y, n$end[i] + 1, n$end[i] + 20), perl = TRUE) && grepl("^\\s*%?\\s*,?\\s*and\\s*$", substr(y, n$end[i - 1] + 1, n$at[i] - 1), perl = TRUE) && !is.null(k)) {
    kk <- k[k$end < n$at[i - 1] & k$class %in% c("power", "alpha", "symbol", "es", "n"), , drop = FALSE]; kk <- utils::tail(kk[order(kk$at), ], 2)
    if (nrow(kk) == 2) for (j in 1:2) if (.power_label_fits(kk$class[j], n[i - 2 + j, ])) { n$label[i - 2 + j] <- kk$class[j]; n$name[i - 2 + j] <- kk$name[j]; n$how[i - 2 + j] <- "list" }
  }
  # values set side by side: "a power of .78 for Study 1, .75 for Study 2, and .69 for Study 3"
  for (i in seq_len(nrow(n))[-1]) if (is.na(n$label[i]) && n$label[i - 1] %in% c("power", "alpha", "symbol", "es") && n$pct[i] == n$pct[i - 1] && n$int[i] == n$int[i - 1] && .power_label_fits(n$label[i - 1], n[i, ])) {
    b <- regmatches(substr(y, n$end[i - 1] + 1, n$at[i] - 1), regexec("^\\s*%?\\s*(for|in|at|with|when)\\b[^;]{1,40}?,\\s*(?:and\\s+)?$", substr(y, n$end[i - 1] + 1, n$at[i] - 1), perl = TRUE))[[1]]
    if (length(b) == 2 && grepl(paste0("^\\s*%?\\s*", b[2], "\\b"), substr(y, n$end[i] + 1, n$end[i] + 12), perl = TRUE)) { n$label[i] <- n$label[i - 1]; n$name[i] <- n$name[i - 1]; n$how[i] <- "side by side" }
  }
  # what is left: "Observed power for the analysis was .98", "the required sample size to ... would be 202"
  for (cl in c("power", "n", "es")) if ((cl == "n" || !any(n$label %in% c(cl, if (cl == "es") c("symbol", "esweak")))) && !is.null(k) && any(k$class %in% c(cl, if (cl == "es") "symbol"))) {
    start <- min(k$end[k$class %in% c(cl, if (cl == "es") "symbol")])
    for (i in which(is.na(n$label) & n$at > start)) {
      left_edge <- max(c(start, n$end[seq_len(i - 1)])); between <- substr(y, left_edge + 1, n$at[i] - 1)
      if (!.power_label_fits(cl, n[i, ]) || !grepl(.power_label_copula(), between, perl = TRUE, ignore.case = TRUE)) next
      if (cl == "n" && n$value[i] < 4) next
      if (any(k$class %in% c("alpha", "other", "type2", "beta", if (cl != "es") "symbol", if (cl != "power") "power", if (cl == "power") "n") & k$at > left_edge & k$end < n$at[i])) next
      if (cl == "es") n$name[i] <- utils::tail(k$name[k$class == "symbol" & k$end <= left_edge + 0 | k$class == "symbol" & k$end < n$at[i]], 1)[1]
      if (cl == "es" && is.na(n$name[i])) n$name[i] <- .power_label_in_parentheses(substr(y, start + 1, start + 30))
      n$label[i] <- cl; n$how[i] <- "left over"; break
    }
  }
  n
}
# the symbol of an effect size in parentheses at the start of `x`: "(f) that could be detected"
.power_label_in_parentheses <- function(x) {
  sy <- .power_label_symbols()
  for (nm in names(sy)) if (grepl(paste0("^\\s*\\(\\s*", sy[[nm]], "s?\\s*\\)"), x, perl = TRUE, ignore.case = TRUE)) return(nm)
  NA_character_
}
# the name or symbol of an effect size at the end of `x`: "a Cohen's d" before "effect size"
.power_label_before <- function(x) {
  sy <- .power_label_symbols()
  for (nm in names(sy)) if (grepl(paste0("(?<![\\w\u03b7])", sy[[nm]], "\\s*$"), x, perl = TRUE, ignore.case = TRUE)) return(nm)
  NA_character_
}
.power_labelled <- function(text) {
  s <- .power_number_words(.power_sentences(.power_plain(gsub("[\u200b-\u200d\u2060\ufeff]", "", text))))
  s <- s[!.power_label_is_result(s)]
  about <- .power_has("power|detect|sensitiv|sample[- ]sizes?|a[- ]?priori|requir|needed|effect\\s+sizes?|alpha|\u03b1|1\\s*-\\s*(?:\u03b2|beta)|SESOI|smallest\\s+effect|(?:anticipat|expect|assum)\\w+\\s+(?:an?\\s+)?(?:\\w+[- ]){0,6}?effect|significance\\s+(?:level|threshold|criterion)|level\\s+of\\s+significance|type\\s+(?:I|1|one|II|2|two)\\s+(?:\\([^)]*\\)\\s+)?(?:and\\s+type\\s+\\w+\\s+(?:\\([^)]*\\)\\s+)?)?error", s)
  # a sentence that the next one points back to ("to detect such an effect", "assuming this effect size")
  back <- .power_has("\\b(?:this|these|that|those|such(?:\\s+an?)?)\\s+(?:[\\w-]+\\s+)?(?:effects?|values?|estimates?|correlations?|differences?)\\b", s) & about
  s <- s[about | c(back[-1], FALSE)]
  out <- do.call(rbind, lapply(seq_along(s), \(i) { d <- .power_label_sentence(s[i]); if (!is.null(d)) d$s <- i; d }))
  if (is.null(out)) return(NULL)
  out$num <- ifelse(out$pct, out$value / 100, out$value); out
}
.power_label_values <- function(text) {
  d <- .power_labelled(text); u <- function(v) unique(round(v, 6))
  res <- list(alpha = numeric(), power = numeric(), es = numeric(), metric = character(), es_first = NA_real_, power_first = NA_real_)
  if (is.null(d)) return(res)
  res$alpha <- u(d$num[d$label %in% "alpha"])
  # without a named alpha level, a p value in a sentence about the planning ("to detect d = 0.5 at p < .05"), and not one of a result ("was significant, p < .05")
  if (!length(res$alpha)) {
    p <- d[d$label %in% "pval" & .power_has("power|detect|requir|needed|sample[- ]sizes?", d$sentence) & round(d$num, 6) %in% c(.05, .01, .005, .001), ]
    p <- p[!.power_has("signific\\w*\\s*[,;(]?\\s*\\(?\\s*p\\s*[<=\u2264]\\s*$", substr(p$masked, pmax(1, p$at - 40), p$at - 1)), ]
    res$alpha <- u(p$num)
  }
  with_alpha <- grepl("alpha|\u03b1|\u0251|type\\s+I\\b", d$sentence, ignore.case = TRUE)
  pw <- ifelse(d$label %in% "power", d$num, ifelse(d$label %in% "type2" & d$num < .5, 1 - d$num, ifelse(d$label %in% "beta" & d$num < .5 & with_alpha, 1 - d$num,
    ifelse(d$label %in% "beta" & d$num >= .5 & (with_alpha | round(d$num, 2) %in% c(.8, .85, .9, .95, .99)), d$num, NA))))
  res$power <- u(pw[!is.na(pw)]); res$power_first <- if (any(!is.na(pw))) pw[!is.na(pw)][1] else NA_real_

  # a beta that is not the power or the type II error is a regression weight
  d$name[d$label %in% "beta" & is.na(pw)] <- "beta weight"
  e <- d[d$label %in% c("symbol", "es", "esweak") | (d$label %in% "beta" & is.na(pw)), ]
  # conventions ("f = .25 is a medium effect by Cohen's rule of thumb") are not the effect size of the analysis
  e <- e[!.power_has("rule[- ]of[- ]thumb|convention(?!al\\s+(?:level|alpha|power))|classified|benchmarks?|=\\s*(?:small|medium|large)\\b|(?:is|as)\\s+(?:a\\s+)?(?:small|medium|large|trivial)\\b", e$sentence) | .power_has("detect|requir|needed|\\d\\s*%\\s+power|power\\s+(?:of|=)", e$sentence), ]
  # a second value that restates the first in another measure: "f = .31, which is equivalent to eta squared = .09"
  if (nrow(e) > 1) {
    restated <- c(FALSE, vapply(2:nrow(e), \(i) e$s[i] == e$s[i - 1] && .power_has("equivalent|correspond|convert|i\\.e\\.|which\\s+is|that\\s+is|\\bor\\b|derived|based\\s+on|^\\s*[,;]?\\s*\\(?\\s*$", substr(e$sentence[i], e$end[i - 1] + 1, e$at[i] - 1)) && !identical(e$name[i], e$name[i - 1]), TRUE))
    e <- e[!restated, ]
  }
  # effect sizes that earlier studies found are set aside when the paragraph gives another one
  earlier <- .power_has("\\b(?:reported|found|obtained|observed|rang(?:ed|ing)|meta-?analy\\w+|original|previous|prior|earlier|pilot)\\b|et\\s+al\\.", e$sentence) & !.power_has("detect|sensitiv|\\d\\s*%\\s+power|power\\s+(?:of|=)", e$sentence)
  if (any(earlier) && !all(earlier)) e <- e[!earlier, ]
  # next to an effect size for an analysis of variance, an r is the correlation among the repeated measures
  if (any(e$name %in% c("Cohen's f", "f2", "partial eta squared", "eta squared")) && any(e$name %in% "r")) e <- e[!e$name %in% "r", ]
  res$es <- u(e$num); res$metric <- unique(stats::na.omit(e$name))
  res$unnamed <- anyNA(e$name)
  res$es_signed <- suppressWarnings(as.numeric(gsub(",", "", e$txt)))[!duplicated(round(e$num, 6))]
  res
}

# The alpha level stated in one paragraph (NA when none, or more than one).
.power_rule_alpha <- function(text, all = FALSE) {
  v <- .power_label_values(text)$alpha
  if (all) return(v)
  .power_one(v)
}

# The power stated in one paragraph, between 0 and 1.
.power_rule_power <- function(text, all = FALSE) {
  v <- round(.power_label_values(text)$power, 4)
  if (all) return(v)
  .power_one(v)
}

# The sample size of the power analysis in one paragraph. Returns
# list(value, status, per_group): status "value" (one total sample size, in
# `value`), "per_group" (only a number per group, condition or cell, in
# `per_group` when there is one), "several" (more than one candidate) or
# "none". A number counts when it is said to be needed, or to be the sample
# size that the analysis gave, in any sentence of the paragraph; a number
# that is said to give the power counts only in a sentence about power.
.power_rule_n <- function(text, all = FALSE) {
  text <- .power_plain(text)
  s <- .power_number_words(.power_sentences(text))
  text <- paste(s, collapse = " ")
  none <- list(value = NA_real_, status = "none", per_group = NA_real_)
  if (length(s) == 0) return(none)

  unit <- "(?:participants?|subjects?|people|persons?|individuals?|children|students?|adults?|patients?|respondents?|observations?|infants?|volunteers?|athletes?|players?|dyads?|pairs?|couples?|cases?|animals?|mice|rats|dogs|women|men|workers|users|teachers|employees|trials|data\\s?points|samples|completers?|data\\s?sets|responses|surveys|runners?|undergraduates?|adolescents?|girls|boys|speakers?|raters?|learners?|caregivers?|parents?|families|twins|females|males|controls|carriers|recruits|members|listeners?|readers?|drivers?|nurses?|clients?|veterans?|smokers?|pupils?)"
  int <- "(\\d{1,3}(?:,\\d{3})+|\\d{1,6})(?![\\d.,]*\\d|\\s*%)"
  per <- "(?:per|in\\s+each|for\\s+each|each)\\s+(?:\\w+[- ]){0,2}?(?:group|condition|cell|arm|sample|experiment|study|cohort|block|sex|gender|site|country|lab|class|level|age)|per\\s+(?:group|condition|cell|arm)|/\\s?group|\\bn\\s*=\\s*\\d+\\s+(?:per|each)|\\beach\\s+group"
  # "26 individuals per between-subjects cell would be sufficient"
  per_unit <- "(?:\\s+(?:per|in\\s+each|for\\s+each)\\s+[\\w-]+(?:\\s+[\\w-]+)?)?"
  about <- "(?:at\\s+least\\s+|approximately\\s+|about\\s+|around\\s+|roughly\\s+|a\\s+minimum\\s+(?:number\\s+|sample\\s+)?of\\s+|a\\s+total\\s+(?:number\\s+)?of\\s+|only\\s+|minimally\\s+|~\\s*)?"
  # a number of extra, recruited or excluded participants is not the sample size
  skip <- "(?:additional|another|extra|more|further|recruited|excluded|oversampl\\w+|dropped|removed|invited|enrolled)\\s+(?:\\w+\\s+){0,2}?$"
  gives <- "(?:(?:would|will|was|were|are|is|to)\\s+(?:be\\s+)?(?:required|needed|necessary|sufficient|enough|provide|give|yield|achieve|have|allow|afford|permit|enable|offer|ensure)|(?:provide[sd]?|gives?|gave|yield(?:s|ed)?|afford(?:s|ed)?|ha[sd]|allow(?:s|ed)?|permit(?:s|ted)?|enable[sd]?|achieve[sd]?|offer(?:s|ed)?|ensure[sd]?)\\s)"
  gives2 <- sub("|ha[sd]", "", gives, fixed = TRUE)
  # "participants were required to complete two sessions" is not a sample size
  needed <- "(?:(?:would|will)\\s+(?:be\\s+)?(?:considered\\s+)?(?:required|needed|necessary|sufficient|enough|suffice)|(?:had\\s+to|must|should)\\s+be\\s+(?:tested|recruited|included|collected)|(?:was|were)\\s+(?:determined|deemed|considered)\\s+(?:to\\s+be\\s+)?(?:needed|required|necessary|sufficient|adequate|appropriate)|(?:was|were|are|is)\\s+(?:required|needed|necessary|sufficient|essential|estimated)(?!\\s+to\\s+(?!detect|achieve|reach|obtain|have|ensure|provide|yield|find|observe|test|power)\\w))"
  kind <- "(?:required|needed|necessary|minimum|minimal|estimated|projected|calculated|target(?:ed)?|planned|suggested|recommended)"
  strong <- c(
    paste0(kind, "\\s+(?:total\\s+|final\\s+|required\\s+|minimum\\s+)?(?:sample\\s+size|sample|size|N\\b|number\\s+of\\s+", unit, ")\\s*(?:[\\w.%]+\\s+){0,8}?(?:of|=|was|is|:|would\\s+be|to\\s+be|equal\\s+to|\\()\\s*(?:(?:therefore\\s+|thus\\s+)?(?:estimated|calculated|computed|determined)\\s+(?:in|as|at|to\\s+be)\\s+)?", about, "(?:N\\s*[=>\u2265]\\s*)?", int),
    # "sample size required = 10", "an N of 809 would be required"
    # and with what it is needed for in between: "the sample size needed to
    # achieve the predicted effect was approximately 24"
    paste0("sample\\s+size\\s+(?:required|needed)(?:\\s+(?:to|for)\\s+(?:[^.;]|\\.\\d){1,120}?)?\\s*(?:=|:|was|is|would\\s+be)\\s*", about, "(?:N\\s*=\\s*)?", int),
    # "which required a minimum of 15 participants", "requires a sample of
    # N = 351", "indicated a requirement of 45 participants"
    paste0("\\brequir(?:e|es|ed|ing)\\s+(?:an?\\s+|the\\s+)?(?:total\\s+|minimum\\s+|minimal\\s+)?sample(?:\\s+size)?\\s+of\\s+", about, "(?:N\\s*=\\s*)?", int),
    paste0("(?:which|this|that|it|calculation|analys[ie]s|test|effect)\\s+(?:would\\s+|will\\s+)?requir(?:e|es|ed)\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("requirement\\s+of\\s+", about, int),
    # "we needed a sample size of 90 participants", "we would need to recruit
    # 273 participants", "we should recruit 310 participants"
    paste0("\\b(?:we|one)\\s+(?:would\\s+|will\\s+|should\\s+)?need(?:ed)?\\s+(?:to\\s+(?:collect|recruit|test|include)\\s+)?(?:a\\s+(?:total\\s+|minimum\\s+)?sample\\s+(?:size\\s+)?of\\s+)?", about, "(?:N\\s*=\\s*)?", int, "(?=\\s+(?:(?:\\w+[- ]){0,2}?", unit, "|per\\b|in\\s+each|to\\b|for\\b)|\\s*[.,;(])"),
    paste0("\\bwe\\s+should\\s+(?:recruit|collect|test|include)\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    # "the total sample size suggested was n = 115", "requiring 64
    # participants", "the analysis gave as output a sample size of 15"
    paste0("sample\\s+size\\s+(?:suggested|estimated|calculated|recommended|indicated)\\s+(?:was|is)\\s+", about, "(?:N\\s*=\\s*)?", int),
    paste0("\\brequiring\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("(?:gave|returned|produced)\\s+(?:as\\s+(?:an?\\s+)?(?:output|result)\\s+)?a\\s+(?:\\w+\\s+){0,2}?sample(?:\\s+size)?\\s+of\\s+", about, "(?:N\\s*=\\s*)?", int),
    paste0("calculated?\\s+(?:the|a)\\s+sample\\s+size\\s+of\\s+", about, int),
    # what it is needed for stands between: "the required sample size to
    # achieve 90% power with equivalence bounds of -.20 and .20 is 267"
    paste0(kind, "\\s+(?:total\\s+|required\\s+|minimum\\s+)?(?:sub)?sample\\s+size\\s+(?:to|for)\\s+(?:[^.;]|\\.\\d){1,160}?\\s(?:was|is|would\\s+be)\\s+", about, "(?:N\\s*=\\s*)?", int, "(?=\\s*(?:[.,;(]|$)|\\s+", unit, ")"),
    # "a total sample size of 236 would be required", "a sample size of 19
    # participants was deemed appropriate"
    paste0("sample\\s+(?:size\\s+)?of\\s+", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:(?:\\w+[- ]){0,2}?", unit, per_unit, "\\s+)?(?:\\([^)]*\\)\\s+)?", needed),
    # "our target, based on a priori power analyses, was 35", "until the
    # target number (160) was reached", "the sample should include
    # approximately 34 participants"
    paste0("\\btarget(?:\\s+sample(?:\\s+size)?)?,[^.;]{0,60}?,\\s+(?:was|is)\\s+", about, int),
    paste0("(?:target|required|planned)\\s+number\\s*\\(\\s*", int, "\\s*\\)"),
    paste0("sample\\s+(?:size\\s+)?(?:\\([^)]*\\)\\s+)?(?:should|must|needed\\s+to|had\\s+to|would\\s+need\\s+to)\\s+(?:include|comprise|consist\\s+of|contain|be)\\s+", about, "(?:N\\s*=\\s*)?", int),
    paste0("\\ban?\\s+N\\s+of\\s+", int, "\\s+", needed),
    # the analysis gave the number: "which suggested the total sample size of
    # 1046", "indicated a sample of 64", "resulting in a total sample size of
    # 172", "indicating 28 participants", "yielding n = 34"
    paste0("(?:indicat|suggest|reveal|recommend|yield|result)(?:ed|ing|s)\\s+(?:in\\s+|to\\s+)?(?:that\\s+)?(?:an?\\s+|the\\s+)?(?:\\w+\\s+){0,2}?sample(?:\\s+size)?\\s+of\\s+", about, "(?:N\\s*=\\s*)?", int),
    paste0("(?:indicat|suggest|reveal|recommend|yield)ing\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("(?:yield(?:ed|ing|s)|result(?:ed|ing|s)\\s+in)\\s+(?:to\\s+)?(?:an?\\s+)?N\\s*=\\s*", int),
    paste0("\\bwe\\s+needed\\s+(?:to\\s+(?:collect|recruit|test|include)\\s+)?", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("\\b(?:study|analysis|design|experiment)\\s+required\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("(?:indicated|suggested|showed|revealed|determined|estimated|recommended|yielded|calculated)\\s+(?:that\\s+)?(?:we\\s+(?:would\\s+)?(?:need(?:ed)?|required?)\\s+(?:to\\s+(?:collect|recruit|test|include)\\s+)?)?", about, "(?:a\\s+(?:total\\s+|minimum\\s+|target\\s+)?(?:sample\\s+(?:size\\s+)?)?of\\s+)?", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("sample\\s+(?:size\\s+)?of\\s+", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:(?:\\w+[- ]){0,2}?", unit, per_unit, "\\s+)?(?:\\([^)]*\\)\\s+)?(?:was|is|were)\\s+(?:suggested|determined|required|needed|calculated|selected|chosen|estimated|recommended|sufficient|adequate|considered\\s+(?:adequate|sufficient)|found\\s+to\\s+be|predetermined)"),
    paste0("\\b", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit, per_unit, "\\s+(?:\\([^)]*\\)\\s+)?", needed),
    paste0("(?:would|will)\\s+(?:require|need)\\s+(?:a\\s+(?:total\\s+|minimum\\s+)?sample\\s+(?:size\\s+)?of\\s+)?", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0("(?:indicated|suggested|showed|revealed|determined|estimated|recommended|yielded|calculated)\\s+(?:that\\s+)?an?\\s+(?:\\w+\\s+){0,2}?sample(?:\\s+size)?\\s+of\\s+", about, "(?:N\\s*=\\s*)?", int)
  )
  weak <- c(
    # "with the final sample size of 17, the study could detect ..."
    paste0("(?:final|given|current|obtained|actual|achieved|available|analysis|analytic|effective|proposed|planned)\\s+(?:effective\\s+|analysis\\s+)?(?:sample(?:\\s+size)?|(?<=proposed\\s|planned\\s)N\\b)\\s*(?:of|was|=|:)?\\s*\\(?(?:N\\s*=\\s*)?", int, "(?![\\d.,]*\\d)(?!\\s*%)"),
    # "a sample size of 40 in each group would enable us to", "is about 0.88
    # when N = 600", "(based on alpha = .05, df = 34, and N = 162)"
    paste0("sample\\s+(?:size\\s+)?of\\s+", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:per|in\\s+each)\\s+\\w+\\s+", gives),
    paste0("\\b(?:when|at|given)\\s+N\\s*=\\s*", int),
    paste0("\\((?:[^()]{0,80}?(?:alpha|\u03b1|power|\u03b2)[^()]{0,80}[,;]\\s*)and\\s+N\\s*=\\s*", int, "\\s*\\)"),
    paste0("sample\\s+(?:size\\s+)?of\\s+", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:\\w+[- ]){0,2}?(?:", unit, "\\s+)?(?:\\([^)]*\\)\\s+)?", sub("|are", "", gives, fixed = TRUE)),
    paste0("\\b", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit, per_unit, "\\s+(?:\\([^)]*\\)\\s+)?", gives2),
    paste0("\\bN\\s*=\\s*", int, "\\s*,?\\s+(?:\\w+\\s+){0,1}?", gives2),
    paste0("\\bwith\\s+(?:a\\s+(?:total\\s+)?sample\\s+(?:size\\s+)?of\\s+|N\\s*=\\s*)", int),
    # "given a power of .80, a total sample size of 382 students, and ..."
    paste0("\\btotal\\s+sample(?:\\s+size)?\\s+of\\s+", about, "(?:N\\s*=\\s*)?", int),
    # in a list of the values of the analysis: "(n = 324, alpha = .05, 1 - beta = 0.90)"
    paste0("\\((?:[^()]{0,60}[,;]\\s*)?N\\s*=\\s*", int, "\\s*[,;][^()]{0,60}?(?:alpha|\u03b1|power|\u03b2)"),
    paste0("\\((?:[^()]{0,60}?(?:alpha|\u03b1|power|\u03b2)[^()]{0,60}[,;]\\s*)N\\s*=\\s*", int, "\\s*[,;)]"),
    paste0("\\bwith\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    # "sample size = 505", "a sample size of 35 could detect the effects",
    # "given the sample size (N = 152)"
    paste0("sample\\s+size\\s*=\\s*", int),
    paste0("sample\\s+(?:size\\s+)?of\\s+", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:(?:\\w+[- ]){0,2}?", unit, "\\s+)?(?:could|can|would|will)\\s+(?:reliably\\s+)?detect"),
    paste0("(?:given|with)\\s+(?:the|our|this|a)\\s+(?:\\w+\\s+){0,2}?sample\\s+sizes?\\s+(?:of\\s+(?:\\w+\\s+){1,3}?)?\\(\\s*N\\s*=\\s*", int),
    paste0("(?:aimed|planned|intended|preregistered|pre-registered|goal\\s+was|aim\\s+was(?:\\s+set)?|sought|attempted|decided|targeted)\\s+(?:to\\s+(?:recruit|collect|test|achieve|enrol+|include|sample)\\s+|for\\s+)?(?:data\\s+from\\s+)?(?:an?\\s+)?(?:\\w+\\s+){0,2}?(?:sample\\s+(?:size\\s+)?of\\s+|target\\s+of\\s+)?", about, "(?:N\\s*=\\s*)?", int, "(?:\\s+(?:\\w+[- ]){0,2}?", unit, "|\\s+(?:in\\s+order\\s+)?to\\s+detect)")
  )
  total_patterns <- c(
    paste0("\\(", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:in\\s+)?total\\)"),
    paste0("total\\s+(?:of|sample\\s+(?:size\\s+)?(?:of|=))\\s*", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:\\w+[- ]){0,2}?", unit),
    paste0(int, "\\s+", unit, "\\s+(?:in\\s+)?total\\b"),
    paste0("total\\s+N\\s*=\\s*", int),
    # "a minimum of 100 participants (50 per group)"
    paste0(int, "\\s+(?:\\w+[- ]){0,2}?", unit, "\\s+\\(\\s*(?:i\\.e\\.,?\\s*)?(?:n\\s*=\\s*)?\\d+\\s+(?:per|in\\s+each|each)\\b"),
    paste0("\\((?:total\\s+)?N\\s*=\\s*", int, "\\)"),
    paste0("yielding\\s+a\\s+total\\s+sample(?:\\s+size)?\\s+of\\s+", int),
    paste0("\\(total\\s+(?:of\\s+)?", int, "(?:\\s+", unit, ")?\\)")
  )

  total <- per_group <- explicit <- numeric()
  for (x in s) {
    about_power <- .power_has("power|detect|sensitiv", x)
    v <- numeric()
    for (p in if (about_power) c(strong, weak) else strong) {
      m <- gregexpr(p, x, perl = TRUE, ignore.case = TRUE)[[1]]
      if (m[1] < 0) next
      for (j in seq_along(m)) {
        before <- substr(x, max(1, m[j] - 40), m[j] - 1)
        start <- substr(x, m[j], m[j] + 10)
        if (.power_has(skip, before) &&
            !.power_has("^(?:required|needed|with|sample|N)", start)) next
        # the number is the one captured part of every pattern
        from <- attr(m, "capture.start")[j, 1]
        # the second number of a range ("between 160-200 individuals") is not one sample size
        if (.power_has("\\d\\s?-$", substr(x, max(1, from - 3), from - 1))) next
        v <- c(v, as.numeric(gsub(",", "", substr(x, from, from + attr(m, "capture.length")[j, 1] - 1))))
      }
    }
    v <- unique(v[v >= 4])
    if (length(v) == 0) next
    # "this study (N = 300) was sufficiently powered" is the sample that was
    # collected, not the outcome of the analysis
    x_total <- gsub("(?:this|our|the\\s+(?:present|current))\\s+(?:study|sample|experiment)\\s*\\(N\\s*=\\s*[\\d,]+\\)", " ", x, perl = TRUE, ignore.case = TRUE)
    e <- unlist(lapply(total_patterns, .power_numbers, text = x_total))
    explicit <- c(explicit, e[e >= 4])
    if (.power_has(per, x)) per_group <- c(per_group, setdiff(v, e)) else total <- c(total, v)
  }
  total <- unique(total)
  per_group <- unique(per_group)
  explicit <- unique(explicit)
  if (all) return(unique(c(explicit, total, per_group)))

  if (length(explicit) == 1) return(list(value = explicit, status = "value", per_group = NA_real_))
  if (length(total) == 1 && length(per_group) == 0 && length(explicit) == 0)
    return(list(value = total, status = "value", per_group = NA_real_))
  if (length(total) == 0 && length(per_group) == 0 && length(explicit) == 0) {
    # a sentence about the power of "this sample" or "our final sample", and
    # one final sample in the paragraph: that sample
    refers <- .power_has("(?:this|our|the\\s+final|the\\s+current|the\\s+present)\\s+(?:final\\s+)?sample(?:\\s+size)?\\s+(?:\\w+\\s+){0,3}?(?:[\\w%.>~-]+\\s+){0,5}?(?:power|detect|sensitiv)|sensitivity\\s+(?:power\\s+)?analys[ie]s\\s+(?:\\([^)]*\\)\\s+)?(?:\\w+\\s+){0,6}?(?:this|our|the\\s+final)\\s+sample", text)
    final <- unique(.power_numbers(paste0("final\\s+(?:\\w+\\s+){0,3}?(?:sample|data\\s?set)\\s+(?:\\w+\\s+){0,4}?(?:of|was|=|\\()\\s*(?:N\\s*=\\s*)?", int), text))
    if (refers && length(final) == 1 && final >= 4) return(list(value = final, status = "value", per_group = NA_real_))
    # the power analysis is about "this sample size" or "this number", or the
    # sample is said to follow from a power analysis, and the paragraph states
    # one number of participants: that number
    refers <- refers || .power_has(paste0(
      "(?:this|our)\\s+(?:sample\\s+size|number|sample)\\s+(?:\\([^)]*\\)\\s+)?(?:\\w+\\s+){0,4}?(?:(?:was|were|is)\\s+(?:determined|defined|chosen|selected|based|calculated|decided|set)|", gives2, ")",
      "|which\\s+(?:gave|gives|provided|yielded|afforded)\\s+(?:us\\s+)?[\\w%.]+\\s+(?:\\w+\\s+)?power",
      "|sufficient\\s+sample\\s+size\\s+to\\s+achieve\\s+(?:a\\s+)?power"), text)
    stated <- unique(c(
      .power_numbers(paste0("(?:recruited|analy[sz]ed|tested|collected\\s+data\\s+from|sampled|enrolled)\\s+(?:data\\s+from\\s+)?(?:a\\s+total\\s+of\\s+)?", int, "\\s+(?:[\\w-]+,?\\s+){0,4}?", unit), text),
      .power_numbers(paste0("(?:^|[.!?]\\s+|\\ba\\s+total\\s+of\\s+|\\ba\\s+group\\s+of\\s+)(?:N\\s*=\\s*)?", int, "\\s+(?:[\\w-]+,?\\s+){0,4}?", unit, "\\s+(?:\\([^)]*\\)\\s+)?(?:[\\w-]+\\s+){0,6}?(?:participated|were\\s+(?:tested|recruited|included|enrolled)|took\\s+part|completed|volunteered)"), text),
      final))
    stated <- stated[stated >= 4]
    if (refers && length(stated) == 1) return(list(value = stated, status = "value", per_group = NA_real_))
    one <- function(v) {
      v <- unique(v[v >= 4])
      if (length(v) == 1) list(value = v, status = "value", per_group = NA_real_) else NULL
    }
    every <- function(patterns, x = s) unlist(lapply(patterns, \(p) unlist(lapply(x, \(y) .power_numbers(p, y)))))
    # the sample is said, in the same sentence, to follow from the analysis:
    # "on the basis of this analysis, we aimed to collect data from 800
    # participants", "the sample size was set at 360 participants based on
    # power analyses", "based on the power analysis, we recruited 1700
    # respondents"
    basis <- "(?:based\\s+on|on\\s+the\\s+basis\\s+of|according\\s+to|following)\\s+(?:an?\\s+|the\\s+|our\\s+)?(?:\\w+\\s+){0,3}?(?:power\\s+analys[ie]s|power\\s+calculations?|sample\\s+size\\s+calculations?|th(?:is|ese)\\s+(?:analys[ie]s|calculations?)|simulations?)"
    planned <- one(every(c(
      paste0("(?:aimed|planned|intended|preregistered|pre-registered|goal\\s+was|aim\\s+was(?:\\s+set)?|sought|decided|targeted)\\s+(?:to\\s+(?:recruit|collect|test|achieve|enrol+|include|sample|run|have)\\s+|for\\s+)?(?:data\\s+from\\s+)?(?:an?\\s+)?(?:\\w+\\s+){0,2}?(?:sample\\s+(?:size\\s+)?of\\s+|target\\s+of\\s+)?", about, "(?:N\\s*=\\s*)?", int, "\\s+(?:\\w+[- ]){0,2}?", unit),
      paste0("\\bwe\\s+will\\s+(?:recruit|collect|test|include|enrol+)\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit),
      paste0("(?:set|chose|decided\\s+on|settled\\s+on)\\s+(?:the\\s+|a\\s+|our\\s+)?(?:target\\s+)?sample\\s+size\\s+(?:at|of|to|as)\\s+", about, "(?:N\\s*=\\s*)?", int),
      paste0("sample\\s+size[^.;]{0,120}?\\b(?:was|were)\\s+(?:set|fixed|chosen)\\s+(?:at|to\\s+be|to|as)\\s+", about, "(?:N\\s*=\\s*)?", int),
      paste0("\\btarget\\s+(?:minimum\\s+)?(?:of|to|was)\\s+", about, int, "\\s+(?:\\w+[- ]){0,2}?", unit)), s[.power_has(basis, s)]))
    if (!is.null(planned)) return(planned)
    # also "we therefore recruited 104 participants"
    follows <- .power_has(paste0(basis, "|^(?:we\\s+)?(?:therefore|thus|accordingly|hence|consequently)\\b|\\bwe\\s+(?:therefore|thus)\\b"), s)
    recruit <- c(
      paste0("(?:recruited|collected|tested|included|enrolled)\\s+(?:data\\s+from\\s+)?(?:a\\s+total\\s+of\\s+)?", int, "\\s+(?:[\\w-]+,?\\s+){0,4}?", unit),
      paste0("\\b", int, "\\s+(?:[\\w-]+,?\\s+){0,4}?", unit, "\\s+(?:\\([^)]*\\)\\s+)?were\\s+(?:recruited|tested|included|enrolled)"))
    recruited <- one(every(recruit, s[follows]))
    if (!is.null(recruited)) return(recruited)
    # a sensitivity or post hoc analysis is about the sample that was
    # collected: the final sample when the paragraph states one, or else the
    # one number of participants it states
    if (.power_rule_type(text) %in% c("sensitivity", "posthoc")) {
      last <- one(c(final, every(c(
        paste0("(?:left|leaving|resulting\\s+in|yielding)\\s+(?:us\\s+with\\s+)?(?:an?\\s+)?(?:total\\s+|final\\s+)?(?:\\w+\\s+){0,2}?(?:sample\\s+|data\\s?set\\s+)?(?:of\\s+)?", int, "\\s+(?:\\w+[- ]){0,2}?", unit),
        paste0("(?:on|of)\\s+the\\s+remaining\\s+", int, "\\s+", unit),
        paste0("sample\\s+(?:\\w+\\s+)?(?:consisted\\s+of|comprised|included|contained)\\s+(?:data\\s+(?:of|from)\\s+)?", int, "\\s+(?:[\\w-]+,?\\s+){0,4}?", unit)))))
      if (!is.null(last)) return(last)
      all_stated <- one(c(stated, every(c(recruit,
        paste0("\\b(?:participants|subjects)\\s+were\\s+", int, "\\s+(?:[\\w-]+,?\\s+){0,4}?", unit),
        paste0("\\b(?:participants|subjects)\\s+\\(N\\s*=\\s*", int)))))
      if (!is.null(all_stated)) return(all_stated)
    }
    return(none)
  }
  if (length(per_group) > 0 && length(total) == 0)
    return(list(value = NA_real_, status = "per_group", per_group = .power_one(per_group)))
  list(value = NA_real_, status = "several", per_group = NA_real_)
}

# The effect size of the power analysis in one paragraph: list(value,
# metric, name). A value counts when it is written with its symbol or name
# ("d = 0.5", "Cohen's f of .25", "an effect size of 0.3"). NA when the
# paragraph gives none or more than one value; `name` is the measure as the
# rule knows it, `metric` one of the known measures, "other" for a measure
# outside them, or NA when no symbol is written. With `all`, every value.
.power_rule_es <- function(text, all = FALSE) {
  none <- list(value = NA_real_, metric = NA_character_, name = NA_character_)
  known <- c("partial eta squared", "eta squared", "Hedges' g", "Cohen's d", "Cohen's f", "unstandardised")
  v <- .power_label_values(text)
  if (length(v$es) == 0) return(none)
  if (all) return(v$es_signed)
  name <- if (length(v$metric) == 1 && !(length(v$es) > 1 && v$unnamed)) v$metric else NA_character_
  list(
    # several values of one measure ("dz = 0.35-0.45"): no single value, but the measure is known
    value = if (length(v$es) == 1) v$es_signed[1] else NA_real_,
    metric = if (is.na(name)) NA_character_ else if (name %in% known) name else "other",
    name = name
  )
}


# The statistical test of the power analysis in one paragraph: the one known
# test that is named in the sentences about power or sample size. NA when
# none or more than one is named there.
.power_rule_test <- function(text) {
  every <- .power_sentences(text)
  about <- .power_has("power|detect|sample[- ]size|sensitiv", every)
  if (!any(about)) return(NA_character_)
  clean <- function(s) {
    s <- .power_plain(gsub("[\u00a0\u2000-\u200a\u202f]", " ", s))
    # "assuming a default correlation of r = .05 among the measures" is an input, not the test
    gsub("assum\\w+\\s+(?:an?\\s+)?(?:\\w+\\s+){0,2}?correlations?", "assumed", s, perl = TRUE, ignore.case = TRUE)
  }
  s <- clean(every[about])
  phrases <- c(
    "(?:[\\w-]+\\s+){0,3}t[- ]?tests?(?:\\s+for\\s+(?:in)?dependent\\s+(?:samples|means)|[^.;]{0,30}?two\\s+(?:in)?dependent\\s+means)?|\\btwo\\s+(?:in)?dependent\\s+means\\b|(?:[\\w-]+\\s+){0,3}\\(?(?:pwr|power)\\.t\\.test",
    "(?:[\\w-]+,?\\s+|\\d\\s*(?:\\([^)]*\\)\\s*)?[x\u00d7]\\s*|\\d\\s*\\([^)]*\\)\\s*|\\([^)]{0,40}\\)\\s*){0,6}(?:M?ANOVA|analysis\\s+of\\s+variance)(?:\\s*\\(ANOVA\\))?(?:[^.;]{0,40}?within\\s*-?\\s*between\\s+interactions?|\\s+\\([^)]{0,30}between[- ]subjects?[^)]{0,60}within[- ]subjects?[^)]{0,30}\\)|\\s+with\\s+[^.;]{0,60}?between[- ]subjects?\\s+factor[^.;]{0,60}?within[- ]subjects?\\s+factor)?|within\\s*-?\\s*between\\s+interactions?[^.;]{0,80}?(?:ANOVA|analysis\\s+of\\s+variance)",
    "(?:[\\w-]+\\s+){0,2}regressions?", "chi[- ]?squared?|\u03c7\\s*(?:2|\u00b2)",
    # the word alone is too common ("intraclass correlation", "the correlation among repeated measures")
    "(?:pearson|spearman|bivariate|point[- ]biserial)(?:['\u2019]s)?\\s+(?:product[- ]moment\\s+)?correlations?|\\bcorrelation\\s+analys[ie]s|(?:detect|power\\s+analysis\\s+for)[^.;]{0,150}?\\ba\\s+correlation\\s+(?:between|of)\\b|(?<!difference\\sin\\s)(?<!between\\s)correlations?\\s+(?:coefficients?\\s+)?(?:of\\s+)?(?:\\|?r\\|?|\u03c1)\\s*(?:=|>|\u2265)|detect\\s+(?:an?\\s+|any\\s+)?(?:\\w+\\s+){0,2}?correlations?\\b|\\bcorrelation\\s+tests?\\b|(?:one|two)[- ](?:tailed|sided)\\s+(?:\\w+\\s+){0,3}?correlations?|point[- ]biserial\\s+r\\b"
  )
  find <- function(s) lapply(phrases, \(p) unlist(regmatches(s, gregexpr(p, s, perl = TRUE, ignore.case = TRUE))))
  found <- find(s)
  hits <- unlist(found)
  if (length(hits) == 0) return(NA_character_)
  # two kinds of test named (a t test and a regression): which one the power
  # analysis is for cannot be told
  if (sum(lengths(found[1:4]) > 0) > 1) return(NA_character_)
  # "the difference between two dependent means" is G*Power's name of a t test
  hits <- sub("^(two\\s)", "t-test \\1", hits, ignore.case = TRUE)
  hits <- sub("(?:pwr|power)\\.t\\.test", "t-test", hits, ignore.case = TRUE)
  hits <- sub("point[- ]biserial\\s+r$", "point-biserial correlation", hits, ignore.case = TRUE)
  test <- unique(.power_canonical(hits, .power_test_rules()))
  test <- setdiff(test, c("other", NA))
  # "the correlation among repeated measures" next to an ANOVA or t test is
  # an input of the analysis, not its test
  if (length(test) > 1) test <- setdiff(test, "correlation")
  if (length(test) == 1) test else NA_character_
}

# The type of the power analysis in one paragraph, from its wording:
# "apriori" (the analysis gave the sample size), "sensitivity" (the sample was
# there first: which effect can it detect, or how much power does it give for
# an assumed effect), "posthoc" (power for the effect the study itself
# observed), "unclear" (a sample size and the power it gives, and nothing that
# says which came first), "several" (signs of more than one type) or "none".
.power_rule_type <- function(text) {
  text <- .power_plain(text)
  text <- gsub("sample-size", "sample size", text, ignore.case = TRUE)
  # "a minimum of twelve participants"
  text <- .power_number_words(text)
  # a pointer to something reported elsewhere: "(see OSF for the sensitivity power analysis)"
  text <- gsub("\\(\\s*see\\s+[^()]*\\)", " ", text, perl = TRUE, ignore.case = TRUE)
  has <- function(pattern) .power_has(pattern, text)
  have <- "(?:provide[sd]?|gave|gives?|yield(?:s|ed)?|afford(?:s|ed)?|ha[sd]|have|offer(?:s|ed)?|allow(?:s|ed|ing)?|giving|providing|yielding|achieve[sd]?|ensure[sd]?|result(?:s|ed)?\\s+in)"
  people <- "(?:participants?|subjects?|children|observers?|students?|people|adults?|patients?|respondents?|individuals?|infants?|dyads?|pairs?|cases|animals?|mice|rats|dogs)"
  analysis <- "(?:power\\s+(?:analys[ie]s|calculations?|simulations?|estimations?)|sample[- ]size\\s+(?:calculations?|estimations?|analys[ie]s|determination)|simulations?|g\\s?\\*?\\s?power)"

  # the analysis is named
  named_sensitivity <- has(paste0(
    "sensitivity\\s+(?:power\\s+)?analys|sensitivity\\s+power|power\\s+sensitivity|minim\\w+\\s+detectable",
    "|smallest\\s+(?:detectable\\s+)?effect(?:\\s+sizes?)?\\s+(?:\\w+\\s+){0,4}?(?:could|can|detect)|smallest\\s+effect\\s+(?:size\\s+)?(?:we|that)\\s+(?:could|can)",
    "|minim\\w+\\s+effect\\s+sizes?\\s+(?!of\\s+interest)(?:required|needed|that|we|detectable)|power\\s+only\\s+(?:near|for|to|when|if|at)"))
  # "not determined a priori" is not a sign of an a priori analysis
  not_negated <- gsub("(?:\\bnot?|\\bnever|\\bwithout|n't|\\binstead\\s+of|\\brather\\s+than)\\s+(?:[\\w-]+,?\\s+){0,10}?a[- ]?priori", " ",
                      text, perl = TRUE, ignore.case = TRUE)
  # "an a priori sample size estimation could not be performed", "an a priori
  # power calculation was not performed"
  not_negated <- gsub("a[- ]?priori\\s+(?:[\\w-]+\\s+){0,8}?(?:(?:could|can|did|was|were|had|has|have)\\s+not|couldn['\u2019]t|wasn['\u2019]t)\\b", " ",
                      not_negated, perl = TRUE, ignore.case = TRUE)
  # "determined a priori based on available funding" is not a power analysis
  not_negated <- gsub("a[- ]?priori,?\\s+(?:based\\s+on|by|according\\s+to|given)\\s+(?:\\w+\\s+){0,3}?(?:funding|resources?|budget|feasib\\w+|availab\\w+|practical\\w*|convenience)", " ",
                      not_negated, perl = TRUE, ignore.case = TRUE)
  # the paragraph says that no a priori analysis was done
  denied <- !identical(not_negated, text)
  named_apriori <- .power_has("a[- ]?priori", not_negated)
  # "the current sample size is sufficient to detect" says what the sample
  # that is there can do, not that the analysis gave the sample size
  derived_text <- gsub("(?:this|our|the|current|present|final|obtained)\\s+(?:\\w+\\s+){0,2}?sample(?:\\s+sizes?)?\\s+(?:is|was|were|would\\s+be)\\s+(?:sufficient|adequate|large\\s+enough)", " ",
                       text, perl = TRUE, ignore.case = TRUE)
  # the analysis gave the sample size
  derived <- .power_has(paste0(
    analysis, "\\s+(?:\\([^)]*\\)\\s+)?(?:\\w+\\s+){0,6}?(?:indicated|showed|revealed|suggested|determined|recommended|yielded|estimated)\\s+(?:that\\s+)?(?:\\w+\\s+){0,8}?(?:need|requir|necessary|suffic|minimum|would\\s+(?:yield|provide|give|have|allow|afford|achieve|be\\s+(?:enough|adequate)))",
    "|sample\\s+sizes?\\s+(?:of\\s+\\S+\\s+(?:\\w+\\s+){0,4}?|(?:\\w+\\s+){0,2}?)(?:was|were|is)\\s+(?:\\w+\\s+)?(?:determined|pre-?determined|selected|calculated|computed|estimated|chosen|planned|justified|derived|based)\\s+(?:\\w+\\s+){0,6}?(?:power|simulation|g\\s?\\*?\\s?power|(?:ability\\s+)?to\\s+detect)",
    "|(?:determine|calculate|compute|estimate|plan(?:ne)?|justify|justifie)d?\\s+(?:the\\s+|our\\s+|a\\s+)?(?:\\w+\\s+){0,2}?sample\\s+sizes?|(?:required|needed|necessary|minimum|minimal)\\s+(?:total\\s+)?(?:sample|N\\b|number\\s+of)",
    "|(?:were|was|are|is|would\\s+be|will\\s+be)\\s+(?:needed|required|necessary)|(?:would|will)\\s+(?:need|require)|we\\s+(?:needed|required)|to\\s+power\\s+(?:this|the|our)",
    "|\\bwe\\s+(?:estimated|calculated|determined)\\s+that\\s+(?:with\\s+)?(?:a\\s+)?(?:\\w+\\s+){0,4}?\\d|minimum\\s+of\\s+\\d",
    # "we determined the ideal number of participants", "a power analysis
    # ... indicated a sample of 64", "which suggested the total sample size of
    # 1046", "yielding n = 34", "52 participants had to be tested"
    "|(?:determine|calculate|estimate)[ds]?\\s+(?:the\\s+)?(?:\\w+\\s+){0,2}?number\\s+of\\s+(?:\\w+\\s+)?", people,
    "|(?:indicat|suggest|recommend|yield)(?:ed|ing|s)\\s+(?:to\\s+)?(?:an?\\s+|the\\s+)?(?:total\\s+|minimum\\s+|required\\s+)?(?:sample(?:\\s+size)?\\s+of|N\\s*=)\\s*\\d",
    "|had\\s+to\\s+be\\s+(?:tested|recruited|included)|sample\\s+sizes?\\s+(?:was|were)\\s+(?:calculated|estimated|computed)|(?:was|were|is)\\s+essential\\s+to",
    # the sample follows from a power analysis: "on the basis of the same
    # power analysis ..., we sought to recruit", "was chosen on the basis of
    # a power analysis", "we chose this sample size to yield 80% power"
    "|(?:on\\s+the\\s+basis\\s+of|based\\s+on)\\s+(?:\\w+\\s+){0,4}?(?:power\\s+(?:analys[ie]s|calculations?)|sample\\s+size\\s+(?:calculations?|estimations?))[^.;]{0,160}?(?:recruit|sample|collect|test|includ|aimed)",
    # "we targeted recruitment of approximately 150 participants so that the
    # study would have 80% power", "the number of required participants",
    # "a power analysis was conducted prior to data collection", "the sample
    # sizes were based on previous studies and on a power analysis"
    "|so\\s+that\\s+(?:the\\s+study|we|it)\\s+would\\s+have\\s+(?:[\\w%.]+\\s+){0,3}?power|targeted\\s+(?:a\\s+|the\\s+)?recruitment",
    "|number\\s+of\\s+(?:required|needed|necessary)\\s+", people,
    "|power\\s+analys[ie]s\\s+(?:was|were)\\s+(?:conducted|performed|run|carried\\s+out|done)\\s+(?:prior\\s+to|before)\\s+(?:data\\s+collection|recruit\\w*|the\\s+study|collecting|testing)",
    "|sample\\s+sizes?\\s+(?:was|were|is)\\s+(?:\\([^)]*\\)|[^.;(]){0,160}?based\\s+on\\s+(?:an?\\s+|the\\s+)?(?:\\w+\\s+){0,2}?power\\s+analys",
    # "we aimed for a minimum of 28 participants per group based on rough
    # power estimates", "was set at 360 participants based on power
    # analyses", "was determined so that there was an 80% chance of detecting"
    "|aimed\\s+(?:for|to\\s+\\w+)\\s+[^.;]{0,80}?based\\s+on\\s+(?:\\w+\\s+){0,3}?power|(?:set|fixed|chosen|determined)\\s+(?:at|to|as)\\s+[\\w,]+\\s+(?:\\w+\\s+)?based\\s+on\\s+(?:\\w+\\s+){0,3}?power\\s+analys",
    "|sample\\s+sizes?\\s+(?:was|were|is)\\s+(?:determined|chosen|selected|set|calculated)\\s+so\\s+that",
    "|(?:chosen|selected|recruited|determined)\\s+(?:on\\s+the\\s+basis\\s+of|based\\s+on)\\s+(?:\\w+\\s+){0,3}?power\\s+(?:analys|calculation)",
    "|(?:chose|selected)\\s+(?:this|our|the|a)\\s+sample\\s+sizes?",
    "|sample\\s+sizes?\\s+of\\s+\\S+\\s+(?:\\w+\\s+){0,2}?(?:was|were|is)\\s+(?:determined|calculated|estimated|required|needed)(?!\\s+(?:by|based|on|from|according|in|as))|sample\\s+sizes?\\s+(?:sufficient|needed|required|necessary)\\s+(?:for|to)\\b"), derived_text)
  # the sample was there first. A sample that was chosen or planned to give
  # the power is not a sample that was there first.
  planned <- gsub("(?:chose|selected|planned|determined|set)\\s+(?:this|our|the)\\s+sample\\s+sizes?\\s+(?:\\w+\\s+){0,3}?to\\b|to\\s+be\\s+able\\s+to\\s+detect|would\\s+be\\s+able\\s+to\\s+detect|so\\s+that\\s+we\\s+(?:could|can)\\s+detect|(?:target(?:ed)?|planned|required|estimated)\\s+sample", " ", text, perl = TRUE, ignore.case = TRUE)
  fixed <- .power_has(paste0(
    "(?:this|our|the\\s+(?:final|current|present|resulting|obtained|achieved|available|actual|analy[sz]ed)|current|final|achieved|present)\\s+(?:\\w+\\s+){0,2}?(?:sample(?:\\s+sizes?)?|N\\b|data\\s?set)\\s+(?:\\([^)]*\\)\\s+)?(?:\\w+\\s+){0,3}?", have, "\\s+(?:[\\w%.>~]+\\s+){0,6}?(?:power|sensitiv|detect)",
    "|given\\s+(?:our|the|this)\\s+(?:\\w+\\s+){0,2}?sample|(?:with|for)\\s+(?:our|this|the\\s+(?:final|current|present|obtained|achieved|available))\\s+(?:\\w+\\s+){0,2}?sample|\\bwe\\s+(?:had|have|achieved)\\s+(?:\\w+\\s+){0,6}?power\\s+to\\s+detect",
    "|(?:study|design|sample|analysis|we)\\s+(?:was|were|is|are)\\s+(?:\\w+\\s+){0,2}?powered\\s+(?:at\\s+[\\w.%]+\\s+)?to\\s+detect|(?:effects?|differences?|correlations?)\\s+(?:sizes?\\s+)?as\\s+small\\s+as|(?:could|can|able\\s+to)\\s+(?:reliably\\s+)?detect",
    "|based\\s+on\\s+(?:our|the\\s+(?:final|current|available))\\s+sample(?:\\s+size)?\\b|(?:a\\s+)?sample\\s+of\\s+this\\s+size",
    "|(?:this|our|the\\s+(?:final|current|present|resulting|obtained|achieved|available|actual|analy[sz]ed))\\s+(?:\\w+\\s+){0,2}?sample(?:\\s+sizes?)?\\s+(?:\\w+\\s+){0,4}?(?:is|was|were)\\s+(?:sufficient(?:ly\\s+(?:large|powered))?|large\\s+enough|adequate(?:ly\\s+powered)?|well\\s+powered)\\s+to\\s+detect",
    "|(?<!that the )(?<!that our )(?:study|design|experiment|sample|analys[ie]s|\\bit)\\s+(?:had|has|have|retained|detects?)\\s+(?:[\\w%.>~()-]+\\s+){0,6}?(?:power|sensitivity)\\s+to\\s+detect|design\\s+detects\\s+effects",
    "|(?:study|design|sample|analysis|we)\\s+(?:was|were|is|are)\\s+(?:\\w+\\s+){0,2}?powered\\s+to\\s+(?:find|observe)|with\\s+the\\s+observed\\s+sample\\s+size",
    "|(?:final|current|present|resulting|obtained|achieved|available|actual|analy[sz]ed)\\s+(?:\\w+\\s+){0,2}?sample\\s+sizes?\\s+(?:was|of|=)\\s*[\\d,]+,?\\s+", have, "\\s+(?:[\\w%.>~-]+\\s+){0,6}?power",
    "|allowed\\s+us\\s+to\\s+detect"), planned)
  # the sample was set by what was at hand; next to an analysis that gave a
  # sample size this is a remark, not a second analysis
  constraint <- has("(?:limited|determined|constrained|dictated|set)\\s+by\\s+(?:\\w+\\s+){0,4}?(?:resources?|budget|funding|time|availab\\w+|feasib\\w+|practical\\w*|pool)|as\\s+many\\s+(?:\\w+\\s+){0,2}?as\\s+(?:possible|we\\s+could)|resource\\s+constraints?|rule\\s+of\\s+thumb")
  fixed <- fixed || (constraint && !derived)
  post <- has(paste0(
    "post[- ]?hoc\\s+(?:statistical\\s+)?power|observed\\s+(?:statistical\\s+)?power|achieved\\s+power|retrospective\\s+power|a\\s+posteriori\\s+power|\\bpower\\s*=\\s*0?\\.\\d+\\s*[,;)\\]]",
    "|power\\s+to\\s+detect\\s+(?:the|an?)\\s+(?:\\w+\\s+){0,3}?(?:observed|obtained)\\s+effect|of\\s+the\\s+observed\\s+(?:magnitude|size)"))
  with_result <- has(.power_with_result_pattern())
  post_named <- has("observed\\s+(?:statistical\\s+)?power|observed\\s+(?:magnitude|size|effect)|post[- ]?hoc\\s+(?:statistical\\s+)?power|achieved\\s+power|retrospective")
  # a sample size, and the power it gives
  gives_power <- has(paste0(
    "(?:sample\\s+sizes?(?:\\s+of\\s+\\S+)?|\\bN\\s*=\\s*\\d[\\d,]*|\\d[\\d,]*\\s+(?:\\w+[- ]){0,2}?", people, "(?:\\s+(?:per|in\\s+each)\\s+\\w+)?)\\s*(?:\\([^)]*\\))?,?\\s+(?:which\\s+|that\\s+|this\\s+)?(?:would\\s+|will\\s+|should\\s+)?",
    have, "\\s+(?:us\\s+)?(?:\\w+\\s+){0,6}?(?:(?:\\d+(?:\\.\\d+)?\\s*%|0?\\.\\d+|sufficient|adequate|enough|high|good)\\s+){0,2}(?:statistical\\s+)?(?:power|chance)"))
  aimed <- has("(?:in\\s+order\\s+)?to\\s+(?:achieve|obtain|reach|attain|ensure)\\s+(?:\\w+\\s+){0,3}?(?:\\d+(?:\\.\\d+)?\\s*%|0?\\.\\d+)?\\s*(?:statistical\\s+)?power|aimed\\s+(?:for|to)|target(?:ed|ing)?\\s+(?:an?\\s+)?(?:total\\s+|final\\s+|minimum\\s+)?(?:sample|N\\b)|planned\\s+(?:sample|N\\b)|stopping\\s+rule|preregistered\\s+(?:sample|power|target)|planned\\s+to\\s+(?:recruit|collect|test)|(?:our\\s+)?goal\\s+was\\s+to\\s+(?:achieve|recruit|collect|reach|obtain|have|attain)|\\baim\\s+was\\s+(?:set\\s+)?to\\s+(?:achieve|recruit|collect|reach|obtain|have|attain)")

  # called post hoc, but about the effects that can be detected and not the
  # effect that was observed: by what was done, a sensitivity analysis
  post_detect <- has("post[- ]?hoc\\s+(?:statistical\\s+)?power") && has("to\\s+detect\\s+(?:(?:an?\\s+)?(?:small|medium|moderate|large|minim)[\\w-]*\\s+(?:\\w+\\s+){0,2}?effects?|effects\\b|an?\\s+effect\\s+(?:size\\s+)?(?:of|as)\\b)") &&
    !has("observed\\s+(?:power|magnitude|size|effect)|achieved\\s+power|retrospective") && !with_result
  if (post_detect && !named_apriori && !derived) return("sensitivity")
  if ((post && post_named || with_result) && !named_apriori && !derived && !named_sensitivity) return("posthoc")
  apriori <- named_apriori || derived
  sensitivity <- named_sensitivity || fixed
  # no a priori analysis was done, says the paragraph, and it gives the power
  # of the sample: a sensitivity analysis
  if (denied && !apriori && (sensitivity || gives_power)) return("sensitivity")
  # both types are named, and not as one analysis ("an a priori sensitivity
  # analysis"): the paragraph reports more than one
  if (named_apriori && named_sensitivity && !derived &&
      !has("a[- ]?priori\\s+(?:power\\s+)?sensitivity") &&
      has("sensitivity\\s+(?:power\\s+)?analys|sensitivity\\s+power|power\\s+sensitivity")) return("several")
  if (apriori && sensitivity) {
    if (named_sensitivity && !derived) return("sensitivity")
    if (derived && !named_sensitivity && !fixed) return("apriori")
    return("several")
  }
  if (apriori) return("apriori")
  if (sensitivity) return("sensitivity")
  if (gives_power) return("unclear")
  if (post) return("posthoc")
  if (aimed) return("apriori")
  "none"
}

# The software of the power analysis named in one paragraph: the names of
# .power_software_rules() found in the text itself. A name that is also an
# ordinary word ("PASS", "SAS", "PROPER", "odr") counts only as it is written
# there. A named tool goes before "simulation", and G*Power before a general
# statistics program named next to it. NA when no name is found, the names
# joined by ", " when there is more than one.
.power_rule_software <- function(text) {
  rules <- .power_software_rules()
  as_written <- c(
    PASS = "\\bPASS\\b|\\bNCSS\\b|[Pp]ower\\s+[Aa]nalysis\\s+and\\s+[Ss]ample\\s+[Ss]ize\\s+software", SAS = "\\bSAS\\b|PROC\\s+POWER", PINT = "\\bPINT\\b|\\bPinT\\b",
    PROPER = "\\bPROPER\\b", PASSED = "\\bPASSED\\b", odr = "\\bodr\\b", pamm = "\\bpamm\\b",
    samplesize = "\\bsamplesize\\b", findn = "\\bfindn\\b", samplex = "\\bsamplex\\b",
    mpower = "\\bmpower\\b", Spower = "\\bSpower\\b", depower = "\\bdepower\\b",
    Morepower = "\\bMore[- ]?Power\\b|\\bMOREpower\\b|\\bMorepower\\b"
  )
  # a general statistics program counts only in a sentence about power or
  # sample size, not where it is named for the analysis of the data
  # (the same holds for MATLAB, a Shiny app and "a calculator")
  general <- c("SPSS", "jamovi", "JASP", "Stata", "SAS", "Minitab", "Statistica", "MedCalc", "Epi Info",
               "MATLAB", "Shiny app", "calculator", "Mplus")
  sentences <- unlist(strsplit(text, "(?<=[.?!])\\s+", perl = TRUE))
  about_power <- sentences[grepl("power|sample[- ]sizes?", sentences, ignore.case = TRUE)]
  lower <- tolower(text)
  found <- character()
  for (name in names(rules)) {
    hit <- if (name %in% general) {
      any(grepl(if (name == "SAS") as_written[[name]] else rules[[name]], if (name == "SAS") about_power else tolower(about_power), perl = TRUE))
    } else if (name %in% names(as_written)) {
      grepl(as_written[[name]], text, perl = TRUE)
    } else {
      grepl(rules[[name]], lower, perl = TRUE)
    }
    if (hit) found <- c(found, name)
  }
  # a named program says more than "a calculator" or "a simulation"
  if (length(found) > 1) found <- setdiff(found, "simulation")
  if (length(setdiff(found, c("calculator", "Shiny app"))) > 0) found <- setdiff(found, c("calculator", "Shiny app"))
  if ("G*Power" %in% found) found <- setdiff(found, c("SPSS", "jamovi", "JASP", "Stata", "SAS"))
  if (length(found) == 0) return(NA_character_)
  paste(found, collapse = ", ")
}


# What the rules read in each paragraph: one row per text, with the type, the
# alpha level, the power, the sample size (and what kind of number it is) and
# the software.
.power_rules_read <- function(text) {
  n <- lapply(text, .power_rule_n)
  es <- lapply(text, .power_rule_es)
  several <- lapply(text, .power_rule_several)
  data.frame(
    text = text,
    rule_type = vapply(text, .power_rule_type, "", USE.NAMES = FALSE),
    rule_alpha = vapply(text, .power_rule_alpha, 1, USE.NAMES = FALSE),
    rule_power = vapply(text, .power_rule_power, 1, USE.NAMES = FALSE),
    rule_n = vapply(n, \(x) x$value, 1),
    rule_n_status = vapply(n, \(x) x$status, ""),
    rule_n_per_group = vapply(n, \(x) x$per_group, 1),
    rule_software = vapply(text, .power_rule_software, "", USE.NAMES = FALSE),
    rule_es = vapply(es, \(x) x$value, 1),
    rule_metric = vapply(es, \(x) x$metric, ""),
    rule_metric_name = vapply(es, \(x) x$name, ""),
    rule_test = vapply(text, .power_rule_test, "", USE.NAMES = FALSE),
    rule_n_all = vapply(several, \(x) x$sample_size, ""),
    rule_alpha_all = vapply(several, \(x) x$alpha_level, ""),
    rule_power_all = vapply(several, \(x) x$power, ""),
    rule_es_all = vapply(several, \(x) x$effect_size, "")
  )
}

# The values of which one paragraph (or one part of it) gives more than one,
# so that the rules cannot give "the" value, as text in the order of the
# paragraph: "0.78, 0.75, 0.69". They are reported, not missing. One entry
# for each of the four values, NA where the text does not give several.
.power_rule_several <- function(text) {
  values <- list(
    sample_size = .power_rule_n(text, all = TRUE),
    alpha_level = .power_rule_alpha(text, all = TRUE),
    power = .power_rule_power(text, all = TRUE),
    effect_size = .power_rule_es(text, all = TRUE)
  )
  lapply(values, \(v) {
    if (!is.numeric(v) || length(unique(abs(v))) < 2) return(NA_character_)
    paste(.power_number_text(v), collapse = ", ")
  })
}

# A number as it is written in the table: "0.8", "128", "0.0125"
.power_number_text <- function(v) {
  out <- rep(NA_character_, length(v))
  ok <- !is.na(v)
  out[ok] <- vapply(v[ok], \(x) format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE), "")
  out
}

# One value of the table as text: the one number, or, where the text gives
# several and no single one can be told, all of them ("0.78, 0.75, 0.69").
# The four values (sample size, alpha level, power, effect size) are text
# for that reason; as.numeric() gives the number of a single value.
.power_value_text <- function(value, several = NA_character_) {
  value <- if (is.character(value)) value else .power_number_text(value)
  # as.character(): ifelse() gives a logical vector for a table without rows
  as.character(ifelse(is.na(value), several, value))
}

# The parts of one paragraph that each set out a power analysis of their own,
# cut at sentence boundaries. A new part starts at a sentence that
# - names a type that differs from the type of the part so far, or gives the
#   sample that was obtained ("An
#   a priori power analysis gave N = 28. With the given sample of 17, the
#   study could detect ..."), or
# - announces a further power analysis ("a second power analysis").
# (Tried and dropped: a new part at another effect size. Authors often list
# scenarios of one analysis that way.)
# Power analyses that are listed inside one sentence ("78% for Study 1, 75%
# for Study 2") are not parted: the paragraph then gives several values.
.power_split <- function(text) {
  # a footnote number may stand before the sentence: "... design. 2 Post-hoc power ..."
  s <- trimws(unlist(strsplit(text, "(?<=[.!?])\\s+(?=[A-Z(]|\\d{1,2}\\s[A-Z])", perl = TRUE)))
  s <- s[nzchar(s)]
  if (length(s) < 2) return(text)
  known <- c("apriori", "sensitivity", "posthoc")
  about_power <- .power_has("power|detect|sensitiv", s)
  further <- "\\b(?:second|another|additional|further|separate)\\s+(?:\\w+[- ]?){0,3}?(?:power|sensitivity)\\s+(?:analys[ie]s|calculations?|simulations?)|sensitivity\\s+(?:power\\s+)?analys[ie]s\\s+(?:\\w+\\s+){0,6}?further\\b|\\b(?:also|additionally)\\s+(?:conducted|ran|performed|computed|calculated|carried\\s+out)\\s+an?\\s+(?:\\w+[- ]?){0,4}?power\\s+(?:analys[ie]s|calculation|simulation)"
  given <- "^(?:\\d{1,2}\\s)?with\\s+(?:(?:the|a|our|this)\\s+)?(?:(?:given|final|current|actual|obtained|achieved|available)\\s+)?(?:sample(?:\\s+size)?\\s+(?:of\\s+)?)?(?:n\\s*=\\s*)?\\d+"
  named <- "a[- ]?priori|sensitivity\\s+(?:power\\s+)?analys|post[- ]?hoc|(?:observed|achieved|retrospective)\\s+power"
  part <- integer(length(s))
  now <- 1L
  first <- 1L
  for (i in seq_along(s)) {
    if (i > first) {
      so_far <- paste(s[first:(i - 1)], collapse = " ")
      # the part so far must itself give a value of a power analysis
      has_analysis <- length(.power_rule_power(so_far, all = TRUE)) > 0 || length(.power_rule_n(so_far, all = TRUE)) > 0 ||
        is.numeric(.power_rule_es(so_far, all = TRUE))
      start <- FALSE
      if (has_analysis && about_power[i]) {
        # the type of one sentence counts only when the sentence names it
        type_here <- if (.power_has(named, s[i])) .power_rule_type(s[i]) else "none"
        type_before <- .power_rule_type(so_far)
        # a sentence with numbers of its own
        own <- length(.power_rule_power(s[i], all = TRUE)) > 0 || length(.power_rule_n(s[i], all = TRUE)) > 0 ||
          is.numeric(.power_rule_es(s[i], all = TRUE))
        start <- (type_here %in% known && type_before %in% known && type_here != type_before) ||
          # a sensitivity or post hoc analysis with its own numbers, after an
          # analysis whose type the rules cannot tell
          (type_here %in% c("sensitivity", "posthoc") && !type_before %in% known && own) ||
          .power_has(further, s[i]) ||
          (.power_has(given, s[i]) && length(.power_rule_n(so_far, all = TRUE)) > 0)
      }
      if (start) {
        now <- now + 1L
        first <- i
      }
    }
    part[i] <- now
  }
  if (now == 1L) return(text)
  unname(vapply(split(s, part), paste, "", collapse = " "))
}

# The table of power analyses when no language model is used: one row per
# paragraph, with what the rules read. The statistical test and the effect
# size are not read by rules.
.power_rules_table <- function(potential_power) {
  # one row per part of the paragraph that sets out its own power analysis;
  # `text` stays the whole paragraph
  parts <- lapply(potential_power$text, .power_split)
  table <- potential_power[rep(seq_len(nrow(potential_power)), lengths(parts)), , drop = FALSE]
  rownames(table) <- NULL
  read <- .power_rules_read(unlist(parts))
  if (any(lengths(parts) > 1)) {
    # a part without an alpha level or software of its own gets that of the
    # paragraph, when the paragraph gives one
    whole <- .power_rules_read(potential_power$text)[rep(seq_len(nrow(potential_power)), lengths(parts)), ]
    for (col in c("rule_alpha", "rule_software")) {
      fill <- is.na(read[[col]])
      read[[col]][fill] <- whole[[col]][fill]
    }
  }
  known <- read$rule_type %in% c("apriori", "sensitivity", "posthoc")
  table$power_type <- ifelse(known, read$rule_type, "unknown")
  # a sample size and the power it gives, and nothing that says which came first
  table$type_unclear <- read$rule_type == "unclear"
  table$statistical_test <- read$rule_test
  # only a number per group: that number, marked "per group"
  n <- ifelse(read$rule_n_status == "per_group", read$rule_n_per_group, read$rule_n)
  table$sample_size_is <- .power_n_is(read$rule_n_status, rep(NA_character_, nrow(read)))
  table$sample_size_is[is.na(n)] <- NA_character_
  # the four values are text: where the part gives several values of one kind
  # and no single one can be told, all of them are given, not none
  table$sample_size <- .power_value_text(n, read$rule_n_all)
  table$alpha_level <- .power_value_text(read$rule_alpha, read$rule_alpha_all)
  table$power <- .power_value_text(read$rule_power, read$rule_power_all)
  table$effect_size <- .power_value_text(read$rule_es, read$rule_es_all)
  table$effect_size_metric <- read$rule_metric
  # a measure outside the known ones keeps its name ("odds ratio", "hazard ratio")
  table$effect_size_metric_other <- ifelse(read$rule_metric %in% "other", read$rule_metric_name, NA_character_)
  table$software <- read$rule_software
  table$complete <- NA
  table
}

# What kind of number the sample size is: "total", "per group" or "unclear",
# from the rule's outcome and, where the rule is silent, the model's answer.
.power_n_is <- function(rule_status, model_says) {
  model_says <- tolower(as.character(model_says))
  from_model <- ifelse(grepl("per|each|cell|condition|arm", model_says), "per group",
                       ifelse(grepl("unclear|unknown", model_says), "unclear",
                              ifelse(is.na(model_says) | model_says == "", NA_character_, "total")))
  # the rule's total first, then what the model says about its own number,
  # then the rule's "only a number per group"
  ifelse(rule_status == "value", "total",
         ifelse(!is.na(from_model), from_model,
                ifelse(rule_status == "per_group", "per group", NA_character_)))
}

# Put what the rules read into the model's table. In a paragraph with one
# power analysis the rule's answer replaces the model's wherever the rule
# gives one: there the rules were right more often than the model (type: 383
# of 425 against 305; sample size: 124 of 126 against 119). In a paragraph
# with several power analyses the rules cannot tell which value belongs to
# which analysis, so the model's answers stay. The software is read from the
# text.
.power_apply_rules <- function(table) {
  if (nrow(table) == 0) {
    table$sample_size_is <- character(0)
    table$type_unclear <- logical(0)
    # text, as in a table with rows, so that the two can be joined
    for (col in c("sample_size", "alpha_level", "power", "effect_size")) table[[col]] <- character(0)
    return(table)
  }
  read <- .power_rules_read(unique(table$text))
  read <- read[match(table$text, read$text), ]
  key <- paste(table$paper_id, table$text)
  single <- !key %in% key[duplicated(key)]

  type <- single & read$rule_type %in% c("apriori", "sensitivity", "posthoc")
  table$power_type[type] <- read$rule_type[type]
  # a sample size and the power it gives, and nothing that says which came first
  table$type_unclear <- single & read$rule_type == "unclear"
  table$power_type[table$type_unclear] <- "unknown"

  # the alpha level: the model's answer stays, and the rule's answer fills in
  # where the model gave none, also in a paragraph with several power
  # analyses, where the one alpha level of the paragraph (none when the
  # paragraph gives two) holds for each analysis
  if (!"alpha_level" %in% names(table)) table$alpha_level <- rep(NA_real_, nrow(table))
  table$alpha_level <- suppressWarnings(as.numeric(table$alpha_level))
  alpha <- is.na(table$alpha_level) & !is.na(read$rule_alpha)
  table$alpha_level[alpha] <- read$rule_alpha[alpha]
  power <- single & !is.na(read$rule_power)
  table$power[power] <- read$rule_power[power]

  # effect size, its measure and the test: the model's answer stays, and the
  # rule's answer fills in where the model gave none
  for (col in c("effect_size", "effect_size_metric", "statistical_test")) {
    if (!col %in% names(table)) table[[col]] <- rep(NA, nrow(table))
  }
  es <- single & is.na(table$effect_size) & !is.na(read$rule_es)
  if (any(es)) table$effect_size[es] <- read$rule_es[es]
  metric <- single & is.na(table$effect_size_metric) & !is.na(read$rule_metric) &
    !is.na(table$effect_size) & !is.na(read$rule_es) & abs(abs(table$effect_size) - abs(read$rule_es)) < 1e-6
  if (any(metric)) table$effect_size_metric[metric] <- read$rule_metric[metric]
  other <- metric & read$rule_metric %in% "other"
  if (any(other) && "effect_size_metric_other" %in% names(table)) {
    table$effect_size_metric_other[other] <- read$rule_metric_name[other]
  }
  test <- single & is.na(table$statistical_test) & !is.na(read$rule_test)
  if (any(test)) table$statistical_test[test] <- read$rule_test[test]

  status <- ifelse(single, read$rule_n_status, "none")
  n <- status == "value"
  table$sample_size[n] <- read$rule_n[n]
  # the model gave no number and the text has one number per group
  fill <- status == "per_group" & is.na(table$sample_size) & !is.na(read$rule_n_per_group)
  table$sample_size[fill] <- read$rule_n_per_group[fill]
  model_says <- if ("sample_size_is" %in% names(table)) table$sample_size_is else
    rep(NA_character_, nrow(table))
  table$sample_size_is <- .power_n_is(status, model_says)
  # a number is given, the model did not say what it is: taken as the total
  table$sample_size_is[is.na(table$sample_size_is) & !is.na(table$sample_size)] <- "total"
  # no number: nothing to say about it
  table$sample_size_is[is.na(table$sample_size)] <- NA_character_

  # software: the names in the text. When a paragraph with several power
  # analyses names several, the model's answer says which belongs to which.
  model_software <- if ("software" %in% names(table)) as.character(table$software) else
    rep(NA_character_, nrow(table))
  several <- grepl(", ", read$rule_software, fixed = TRUE)
  named <- unname(mapply(\(m, r) !is.na(m) && m %in% strsplit(r, ", ", fixed = TRUE)[[1]],
                         model_software, read$rule_software))
  table$software <- ifelse(several & named, model_software, read$rule_software)
  table$software_other <- NULL

  # the four values as text (see .power_value_text()). In a paragraph with
  # one power analysis, a value that neither the model nor the rule could
  # give as one number is given as all the values the rules read.
  for (col in c("sample_size", "alpha_level", "power", "effect_size")) {
    if (!col %in% names(table)) table[[col]] <- rep(NA_real_, nrow(table))
  }
  none <- rep(NA_character_, nrow(table))
  table$sample_size <- .power_value_text(table$sample_size, ifelse(single, read$rule_n_all, none))
  table$alpha_level <- .power_value_text(table$alpha_level, ifelse(single, read$rule_alpha_all, none))
  table$power <- .power_value_text(table$power, ifelse(single, read$rule_power_all, none))
  table$effect_size <- .power_value_text(table$effect_size, ifelse(single, read$rule_es_all, none))
  table
}

# classification ----
# With a language model, a paragraph is first classified, and only then are
# its values read (.power_llm_extract()). The model does not say "this is a
# power analysis": it quotes the deciding sentence and answers two fields,
# whose study the power is about and what the paragraph does with it, and the
# verdict follows by rule (.power_verdict()), in the way of the module for
# non-significant p-values. Before the paragraph the model gets facts about
# the whole manuscript that are counted by rules (.power_facts()), which lets
# it tell a methods paper from an empirical one.

# The fields of the classification.
.power_classify_type <- function() {
  ellmer::type_object(
    quote = ellmer::type_string("The exact words of the one sentence that most clearly describes a calculation or simulation of statistical power, or an empty string if the paragraph has none."),
    whose_study = ellmer::type_enum(c("own_study", "other_studies", "methods_or_example", "none"), description = "own_study: the empirical study whose data the authors collect or analyse in this manuscript; other_studies: other people's studies, a study that is replicated, the studies of a review, or a future study; methods_or_example: the manuscript studies the power of methods or designs, or is teaching text or a hypothetical example; none: no calculation or simulation of power."),
    role = ellmer::type_enum(c("set_out", "refers_back", "remark", "none"), description = "set_out: this paragraph is where the power analysis is described; refers_back: it only mentions, comments on or uses a power analysis described elsewhere, or is a caption, table note or computer code; remark: a remark about power without a calculation; none: nothing about statistical power."),
    explanation = ellmer::type_string("One sentence on why.")
  )
}

# The question that classifies a paragraph. The examples are invented. Tested
# with gpt-oss:120b on 500 hand-coded paragraphs that were not used to write
# it; see the validation in inst/modules/power.R.
.power_classify_prompt <- r"---(<task>
You check one paragraph of a scientific manuscript for a power analysis that the authors report for their own study. You quote the deciding sentence and classify it in two fields; whether the paragraph counts as a power analysis follows from your answers.
</task>

<input>
The input starts with facts about the whole manuscript that were counted by rules (its title; how many p-values and test results it reports; how often it speaks of participants and of simulations; how many separate studies its headings name; which study the paragraph is in). Then follows the heading of the section and one paragraph. The paragraph can contain minor typos and can be cut off.
</input>

<definition>
A power analysis is a calculation or simulation about the statistical power of hypothesis tests. There are three kinds. A priori: the sample size needed for a wanted power. Sensitivity: the power, or the smallest detectable effect size, for a sample size that is given. Post hoc: the power computed from the effect size that was observed, including 'observed power' or 'power = .83' printed next to a test result.
Any part can be missing: the sample size, the effect size, the alpha level, the power, the test, the software. The numbers can also be somewhere else (a supplement, an appendix, a table, a preregistration, a linked file, an earlier study of the same manuscript).
</definition>

<whose_study>
own_study: the power analysis is about the empirical study whose data the authors collect or analyse in this manuscript, including each of several studies or experiments in it, and a planned study in a preregistered plan or registered report.
other_studies: the power of other people's studies; of an original study that the authors replicate; of the studies in a review, meta-analysis, survey or replication project; or of a study that is only proposed for the future. Also when the authors computed it themselves: the power of the replications in a replication project, the power that a p-curve or meta-analysis estimates for a set of studies, the median power of a literature, the sample size a future study would need.
methods_or_example: the manuscript itself studies the power or error rates of statistical methods, tests, models or designs (by simulation or otherwise), or the text is teaching material, general advice, or a worked or hypothetical example ('imagine', 'suppose', 'Researcher A'). Signs of this: the power of a method, estimator, model, test, index or measure is reported, not that of the study's hypothesis test; power is compared across simulated conditions, sample sizes, numbers of items, waves or clusters ('power rose from .50 at N = 50 to .99 at N = 200'); the text speaks of 'the simulations', 'scenarios' or 'true effects'. A simulation that the authors of an empirical study run to choose or to judge the sample size of that study is own_study.
none: the paragraph has no calculation or simulation of statistical power: power in another sense (physical power, spectral power, social power, explanatory power), a sample size justified without any statement about power, or nothing about power.
</whose_study>

<role>
set_out: this paragraph is the place where the authors describe the power analysis: what was calculated or simulated, or its kind, its software or method, one of its inputs, or the sample size that came out of it or was recruited because of it. This is usually in the Method section (Participants, Sample size, Design, Analysis), in a plan, or in a supplement section about power. A post hoc or sensitivity analysis that the authors carry out and describe in the Results or Discussion is also set_out. It is set_out when the numbers are elsewhere but the paragraph tells one of these things: 'Informed by a simulation-based power analysis (see preregistration), we recruited 26 participants'; 'We used the same power analysis as in Experiment 1, leading to N = 100'; 'An a priori power analysis in G*Power determined the sample size; details are in the supplement'. A short statement is set_out too when it gives the sample size that was chosen and says it was chosen for power ('we set the sample at 150 participants to achieve adequate power', 'we planned to recruit 400 participants, providing adequate power to detect a medium-sized effect'), or when it names the software or kind of the analysis ('Power calculations were performed using G*Power 3', 'A sensitivity power analysis was conducted'). A sample size taken from a rule of thumb or from earlier studies is set_out only when the authors say they chose it for the power it gives.
refers_back: the paragraph only mentions, comments on or uses a number of a power analysis that is described elsewhere. Examples: a Discussion or Limitations paragraph ('the effect was smaller than the effect size assumed in our power analysis', 'although the sample size was determined a priori with G*Power, ...', 'the difference was below the smallest effect we had 80% power to detect'); a deviation ('the final sample was smaller than the a priori power analysis required'); the caption, title or note of a table or figure, also when the table shows the power of the study; computer code; an item in a list of analyses, deviations or supplementary files.
remark: a remark about power without a calculation: 'the study may have been underpowered', 'given the high statistical power of our sample', 'a larger sample would increase power', 'we aimed to power our studies for small-to-medium effects', 'future studies need more participants', a bare 'a power analysis was conducted' or 'the sample size was based on a power analysis' with no kind, software, input or number, or a statement that no power analysis was done.
none: nothing about statistical power.
</role>

<examples>
Heading 'Participants': 'An a priori power analysis in G*Power (d = 0.5, alpha = .05, power = .80) indicated that 128 participants were needed.' -> own_study, set_out
Heading 'Participants': 'With 60 participants we had 80% power to detect effects of dz = 0.37.' -> own_study, set_out
Heading 'Method': 'The sample size was based on a power analysis reported in the preregistration (https://osf.io/abcde), which indicated 90 participants.' -> own_study, set_out
Heading 'Experiment 2, Participants': 'As in Experiment 1, the power analysis called for 80 participants.' -> own_study, set_out
Heading 'Results': 'The interaction was significant, F(1, 38) = 5.2, p = .028, partial eta squared = .12, observed power = .61.' -> own_study, set_out
Heading 'Results': 'A sensitivity analysis showed that our sample of 210 could detect correlations of r = .19 with 80% power.' -> own_study, set_out
Heading 'Participants': 'We tested 20 participants per group, as earlier work in our lab showed that this gives sufficient power.' -> own_study, set_out
Heading 'Participants': 'We tested 20 participants per group, as in earlier work in our lab.' -> none, none
Heading 'Participants': 'The sample size was determined by a power analysis.' -> own_study, remark
Heading 'Participants': 'No power analysis was conducted; we recruited as many participants as possible.' -> own_study, remark
Heading 'Limitations': 'Our sample was smaller than the 128 participants required by the a priori power analysis, so the study may be underpowered.' -> own_study, refers_back
Heading 'Discussion': 'The observed effect (d = 0.17) was smaller than the smallest effect size of interest defined in our power analysis.' -> own_study, refers_back
Heading 'Table 3': 'Power of the primary test for each scenario, from 200 simulated data sets per scenario.' -> own_study, refers_back
Heading 'Deviations from the preregistration': 'The power analysis assumed a Poisson distribution, but the model was fitted with a negative binomial distribution.' -> own_study, refers_back
Heading 'Introduction': 'The original study (N = 40) had only 35% power to detect the effect it reported.' -> other_studies, set_out
Heading 'Results': 'The replications had on average 92% power to detect the original effect sizes.' -> other_studies, set_out
Heading 'Simulation study': 'With 50 clusters, the likelihood-ratio test reached 80% power for a slope of 0.3, against 62% for the Wald test.' -> methods_or_example, set_out
Heading 'Sample size planning': 'Imagine a researcher who expects d = 0.4; she would need 100 participants per group for 80% power.' -> methods_or_example, set_out
Heading 'Results': 'For the two largest coefficients, power increased from .50 at N = 50 to .99 at N = 200 across the simulated conditions.' -> methods_or_example, set_out
Heading 'Figure 5': 'Power of the difference test computed with the new function for a sample of 40 participants and 100 trials.' -> methods_or_example, refers_back
Heading 'Participants': 'We set the sample at 150 participants to achieve adequate power.' -> own_study, set_out
Heading 'Statistical analysis': 'Power calculations were performed using G*Power 3.' -> own_study, set_out
Heading 'EEG analysis': 'Alpha power (8-12 Hz) was computed over posterior electrodes.' -> none, none
</examples>

<manuscript_facts>
Use the facts about the manuscript only for the field whose_study. A manuscript that reports no p-values and no test results of its own, and that speaks of simulations often or is about a statistical method, a tool, sample size planning or research practices, is most likely a methods paper: power in it is 'methods_or_example', unless the paragraph plainly describes the authors' own collection of data from participants. A manuscript with many test results and participants is an empirical paper: a power analysis for its sample is 'own_study'. The facts never decide the role, and they are counts by rules that can be wrong: when the paragraph itself is clear, the paragraph wins.
</manuscript_facts>

<steps>
Work in this order. 1. Look for a sentence about a calculation or simulation of statistical power, or about a sample size chosen for power; quote the one that says most. If there is none, answer an empty quote, 'none' and 'none'. 2. Decide whose study it concerns. 3. Decide what the paragraph does: set_out, refers_back or remark. Use the heading: the same words can be set_out under 'Participants' and refers_back under 'Discussion' or 'Limitations'.
</steps>

<answer>
Answer each field, in this order: quote, whose_study, role, explanation (one sentence).
</answer>)---"

# A caption or a note of a table or figure never sets out a power analysis,
# also when the table shows the power of the study: a paragraph that starts
# with the number of a table or figure, or whose heading is only that.
.power_is_caption <- function(text, header) {
  header[is.na(header)] <- ""
  grepl("^\\s*(Table|Fig(ure)?\\.?|Supplementary (Table|Figure))\\s*[A-Z]?\\d", text) |
    grepl("^\\s*(Table|Fig(ure)?\\.?)\\s*[A-Z]?\\d+\\.?\\s*$", header)
}

# Paragraphs whose wording leaves no doubt that they set out a power analysis
# of the study itself, so that the model's judgement is not needed: in the
# Method section, 10 points or more, a type that the rules can read, a power
# value next to the word power or the words 'power analysis', two or more of
# the components (power, sample size, software, effect size, alpha level), and
# no sign of a replication or of other studies. On 500 hand-coded paragraphs
# that were not used to write this rule, it accepted 113 paragraphs and all
# 113 were power analyses.
.power_is_clear <- function(text, header, section_type) {
  text <- gsub("\\s+", " ", text)
  signs <- .power_signs()
  has <- function(sign) .power_has(signs[[sign]]$pattern, text)
  components <- has("power_value_near") + has("sample_value") + has("software") +
    has("effect_value") + has("alpha")
  type <- vapply(text, .power_rule_type, "", USE.NAMES = FALSE)
  .power_points(text, header) >= 10 &
    type %in% c("apriori", "sensitivity", "several", "posthoc") &
    section_type %in% "method" &
    (has("power_value_near") | has("power_analysis")) &
    components >= 2 &
    !has("replication") & !has("other_studies") &
    !.power_is_caption(text, header)
}

# What is counted in a manuscript for the model: p-values, test results,
# mentions of participants and mentions of simulation.
.power_fact_patterns <- function() list(
  p = "\\bp\\s*[<=>\u2264]\\s*0?\\.\\d+|\\bp\\s*s?\\s*<\\s*\\.0",
  tests = "\\b[tFrzQ]\\s*\\(\\s*\\d[\\d,. ]*\\)\\s*[=<>]|\u03c7\\s*2?\\s*\\(|chi-?square|\\bBF\\s*(?:10|01)?\\s*[=<>]|\\b95\\s?%\\s*C[Ir]",
  participants = "\\bparticipants?\\b|\\bsubjects?\\b|\\bpatients?\\b|\\brespondents?\\b|\\bstudents\\b|\\bchildren\\b|\\binfants\\b|\\bathletes\\b|\\bvolunteers\\b|\\bplayers\\b",
  simulation = "\\bsimulat\\w+|monte\\s?carlo|data[- ]generating|\\breplications\\s+per|\\bper\\s+cell\\b|true\\s+(?:effect|parameter|value)|type\\s+I\\s+error\\s+rate"
)

# The facts about one manuscript: its title, the counts of
# .power_fact_patterns() in its body text (not the reference list and the
# statements after it), the number of separate studies that its headings name,
# and the study of each paragraph (study_paragraphs()).
.power_paper_facts <- function(paper) {
  text <- paper$text
  text <- text[!is.na(text$text), , drop = FALSE]
  type <- paper$section$section_type[match(text$section_id, paper$section$section_id)]
  body <- is.na(type) | !type %in% c("references", "acknowledgment", "funding",
                                     "author_contributions", "data_availability", "coi")
  key <- paste(text$section_id, text$paragraph_id)[body]
  paragraphs <- tapply(text$text[body], factor(key, unique(key)), paste, collapse = " ")
  count <- function(pattern) {
    sum(lengths(regmatches(paragraphs, gregexpr(pattern, paragraphs, perl = TRUE, ignore.case = TRUE))))
  }
  counts <- lapply(.power_fact_patterns(), count)
  studies <- study_paragraphs(paper)
  named <- unique(unlist(strsplit(studies$study[!is.na(studies$study)], "+", fixed = TRUE)))
  list(
    title = substr(trimws(paste(c(paper$info$title, ""), collapse = " ")), 1, 120),
    counts = counts,
    n_studies = length(named),
    key = paste(studies$section_id, studies$paragraph_id),
    study = studies$study
  )
}

# For each paragraph, the facts about its manuscript in the words that the
# model reads, and the study the paragraph belongs to (NA when the manuscript
# names no separate studies, or the paragraph belongs to no single one).
# Returns list(facts, study, n_studies), each with one value per paragraph.
.power_facts <- function(paper, potential_power) {
  n <- nrow(potential_power)
  out <- list(facts = rep("Facts about the manuscript: not available.", n),
              study = rep(NA_character_, n),
              n_studies = rep(NA_integer_, n))
  papers <- if (.is_paper_list(paper)) unclass(paper) else list(paper)
  for (one in papers) {
    rows <- which(potential_power$paper_id %in% one$paper_id)
    if (length(rows) == 0) next
    known <- tryCatch(.power_paper_facts(one), error = function(e) NULL)
    if (is.null(known)) next
    study <- known$study[match(paste(potential_power$section_id[rows],
                                     potential_power$paragraph_id[rows]), known$key)]
    place <- ifelse(is.na(study),
                    if (known$n_studies > 1) "a section that belongs to no single study" else "the only study or no study",
                    paste("study", study))
    out$facts[rows] <- sprintf(
      "Facts about the manuscript. Title: %s. p-values: %d. Test results: %d. Mentions of participants: %d. Mentions of simulation: %d. Separate studies named in headings: %d. The paragraph is in: %s.",
      known$title, known$counts$p, known$counts$tests, known$counts$participants,
      known$counts$simulation, known$n_studies, place)
    out$study[rows] <- study
    out$n_studies[rows] <- known$n_studies
  }
  out
}

# Asks the model to classify each paragraph. Returns list(table, model,
# structured), with in `table` the paragraphs and the fields whose_study, role,
# quote and explanation, and `unanswered` for a paragraph without a usable
# answer; or NULL when no paragraph got an answer. Structured output first,
# and prompt-instructed JSON when the provider rejects it, as .ethics_ask().
.power_classify <- function(potential_power, facts, seed) {
  type <- .power_classify_type()
  fields <- names(type@properties)
  header <- potential_power$header
  header[is.na(header) | !nzchar(header)] <- "(none)"
  questions <- potential_power
  # a longer paragraph is cut: the model's answers were tested on that length
  questions$input <- paste0(facts, "\n\nSection heading: ", header, "\n\n",
                            substr(potential_power$text, 1, 6000))
  # a failed call is marked in `.error` (structured) or `error` (not structured)
  all_failed <- function(x) {
    is.null(x) || nrow(x) != nrow(questions) ||
      (".error" %in% names(x) && all(x$.error %in% TRUE)) ||
      ("error" %in% names(x) && all(x$error %in% TRUE))
  }
  ask <- function(system_prompt, type = NULL) {
    tryCatch(
      llm(
        text = questions,
        system_prompt = system_prompt,
        type = type,
        text_col = "input",
        model = llm_model(),
        params = list(seed = seed),
        phase = "Classifying paragraphs about power"
      ),
      error = function(e) NULL
    )
  }

  result <- ask(.power_classify_prompt, type)
  structured <- !all_failed(result)
  if (!structured) {
    result <- ask(paste0(
      .power_classify_prompt, "\n\nReturn a JSON object with the keys ",
      paste(sprintf('"%s"', fields), collapse = ", "),
      ", bracketed by ```json and ```."
    ))
    if (all_failed(result)) return(NULL)
  }
  model <- attr(result, "llm")$model
  if (!structured) {
    result <- json_expand(result)
    if (nrow(result) != nrow(questions)) return(NULL)
  }

  for (field in setdiff(fields, names(result))) result[[field]] <- rep(NA, nrow(result))
  as_choice <- function(x, choices) {
    x <- tolower(trimws(as.character(x)))
    ifelse(x %in% choices, x, NA_character_)
  }
  table <- potential_power
  table$whose_study <- as_choice(result$whose_study, type@properties$whose_study@values)
  table$role <- as_choice(result$role, type@properties$role@values)
  table$quote <- as.character(result$quote)
  table$explanation <- as.character(result$explanation)
  table$unanswered <- is.na(table$whose_study) | is.na(table$role)
  list(table = table, model = model, structured = structured)
}

# The verdict on each classified paragraph:
# - "clear": the wording leaves no doubt (.power_is_clear()), whatever the
#   model answered
# - "set_out": the model says that the paragraph sets out a power analysis of
#   the authors' own study, and it is no caption
# - "unchecked": the model gave no usable answer, and the wording alone says
#   that the paragraph reports a power analysis (`points_sure` or more)
# - NA: no power analysis is reported
.power_verdict <- function(table, points_sure) {
  caption <- .power_is_caption(table$text, table$header)
  clear <- .power_is_clear(table$text, table$header, table$section_type)
  set_out <- table$whose_study %in% "own_study" & table$role %in% "set_out" & !caption
  unchecked <- table$unanswered & table$points >= points_sure & !caption
  ifelse(clear, "clear",
         ifelse(set_out, "set_out",
                ifelse(unchecked, "unchecked", NA_character_)))
}

# per study ----

# For each paper whose headings name two or more numbered studies and in
# which at least one power analysis is reported: the studies with a power
# analysis in their own text, and the studies without one. `table` is the
# table of reported power analyses, with the column `study` (.power_facts()).
# A power analysis in a part of the paper that belongs to no single study
# (`general`) may cover several studies. Returns one row per such paper.
#
# Checked on 241 studies of 75 papers, read by automated readers who did not
# see the module's result: the readers agreed on 226 studies, and of the 116
# studies in which the module found no power analysis, they found none in 109.
.power_per_study <- function(paper, table) {
  out <- data.frame(paper_id = character(0), power_studies = integer(0),
                    power_studies_without = integer(0), with = character(0),
                    without = character(0), general = integer(0))
  if (is.null(table) || !nrow(table) || !"study" %in% names(table)) return(out)
  split_codes <- function(x) unique(unlist(strsplit(x[!is.na(x)], "+", fixed = TRUE)))
  papers <- if (.is_paper_list(paper)) unclass(paper) else list(paper)
  for (one in papers) {
    rows <- table[table$paper_id %in% one$paper_id, , drop = FALSE]
    if (nrow(rows) == 0) next
    sections <- tryCatch(study_sections(one), error = function(e) NULL)
    if (is.null(sections)) next
    named <- grep("^ex", split_codes(sections$study), value = TRUE)
    if (length(named) < 2) next
    has <- split_codes(rows$study)
    # "Study 3" with parts "Study 3a" and "Study 3b" is not a study next to
    # its parts: a power analysis in its own text holds for each part
    parent <- named[vapply(named, function(x) any(grepl(paste0("^", x, "[a-z]$"), named)), logical(1))]
    for (x in intersect(parent, has)) has <- c(has, grep(paste0("^", x, "[a-z]$"), named, value = TRUE))
    named <- setdiff(named, parent)
    if (length(named) < 2) next
    out <- rbind(out, data.frame(
      paper_id = one$paper_id,
      power_studies = length(named),
      power_studies_without = sum(!named %in% has),
      with = .power_and(.study_label(named[named %in% has])),
      without = .power_and(.study_label(named[!named %in% has])),
      general = sum(is.na(rows$study))
    ))
  }
  out
}

# "a", "a and b", "a, b and c"
.power_and <- function(x) {
  if (length(x) < 2) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

# What the report says about the studies of one paper (a row of
# .power_per_study()), or NULL when every study has a power analysis.
.power_per_study_text <- function(per) {
  if (nrow(per) != 1 || per$power_studies_without == 0) return(NULL)
  text <- sprintf(
    "The headings of the manuscript name %d separate studies. %s",
    per$power_studies,
    if (nzchar(per$with)) {
      sprintf("We found a power analysis in the text of %s, and none in the text of %s.",
              per$with, per$without)
    } else {
      sprintf("We found no power analysis in the text of %s.", per$without)
    })
  if (per$general > 0) {
    text <- paste(text, sprintf(
      "%d power %s reported in a part of the manuscript that belongs to no single study; if %s several studies, state which.",
      per$general, if (per$general == 1) "analysis is" else "analyses are",
      if (per$general == 1) "it covers" else "they cover"))
  }
  paste(text, "For each study, readers need to know how its sample size was decided. If a power analysis of an earlier study also holds for a later one, say so where the later study is described; if the sample size was decided in another way, explain how.")
}

# no power analysis ----

# Wording that says that no power analysis was carried out for the study:
# "no (a priori) power analysis was conducted", "we did not conduct a power
# analysis", "a power analysis was not performed", "the sample size was
# determined by feasibility rather than by a power analysis", "we had no basis
# for a power analysis". The same for a sample size calculation.
.power_none_pattern <- function() {
  what <- "(?:power[- ](?:analys[ie]s|calculations?|computations?|estimations?)|sample[- ]size\\s+(?:calculations?|estimations?|planning))"
  done <- "(?:conducted|performed|carried|run|done|undertaken|made|used|calculated|computed)"
  paste0(
    "\\bno\\s+(?:formal\\s+|a[- ]?priori\\s+|prior\\s+|explicit\\s+|new\\s+|statistical\\s+)*", what, "\\b",
    "|\\b(?:did|do|could|was|were)\\s*(?:not|n't)\\s+(?:\\w+\\s+){0,3}?(?:conduct|perform|carry\\s+out|run|do|use|undertake|calculate|compute|make|able\\s+to\\s+(?:conduct|perform|run))\\s+(?:\\w+[- ]){0,5}?", what,
    "|", what, "\\s+(?:\\([^)]*\\)\\s+)?(?:was|were|has\\s+been|had\\s+been)\\s+not\\s+(?:\\w+\\s+){0,2}?(?:", done, "|possible|feasible)",
    "|\\bwithout\\s+(?:an?\\s+)?(?:\\w+[- ]){0,2}?", what,
    "|\\brather\\s+than\\s+(?:by\\s+|on\\s+|from\\s+)?(?:an?\\s+)?(?:\\w+[- ]){0,2}?", what,
    "|\\bnot\\s+(?:base|determine)\\w*\\s+(?:\\w+\\s+){0,5}?(?:on|by|through|using|via)\\s+(?:an?\\s+)?(?:\\w+[- ]){0,3}?", what,
    "|\\bno\\s+basis\\s+for\\s+(?:an?\\s+)?(?:\\w+[- ]){0,2}?", what,
    "|\\bsample\\s+size\\s+was\\s+not\\s+(?:determined|planned|calculated)\\s+(?:a[- ]?priori|in\\s+advance|beforehand)",
    "|\\bno\\s+statistical\\s+methods\\s+were\\s+used\\s+to\\s+pre-?determine")
}

# Whether a paragraph says that no power analysis was carried out. Not text
# that speaks to the reader or about researchers in general, which is advice
# ("if you did not perform an a priori power analysis, ...").
.power_none_stated <- function(text) {
  .power_has(.power_none_pattern(), text) &
    !.power_has("\\byou(?:r)?\\b|\\bresearchers\\b|\\brespondents\\b|\\bstudies\\s+(?:that|which|in)\\b", text)
}


# The light of each power analysis and the texts of the report --------------
#
# Each power analysis is judged on its own (Daniel Lakens, 28 December 2026):
# - red: a clear power analysis (.power_is_clear()) that does not state the
#   alpha level, the power or the effect size, and a power analysis classified
#   as post-hoc. A missing power or effect size is red only when the values
#   were read with the model: on 995 read paragraphs a value that the module
#   with the model called missing was missing in 99% (alpha level), 98%
#   (power) and 94% (effect size); for the rules alone in 96%, 76% and 78%.
# - yellow: what is recommended and not held against the authors, and what
#   the rules alone could not find.
# - green: none of these.
# The statistical test and the software never change the light.
# `read_by` says how the values of a row were read ("model" or "rules").
.power_judge <- function(table) {
  none <- function(col) {
    if (!col %in% names(table)) return(rep(TRUE, nrow(table)))
    is.na(table[[col]]) | table[[col]] %in% c("", "unknown")
  }
  by_model <- table$read_by %in% "model"
  clear <- .power_is_clear(table$text, table$header, table$section_type)
  core <- cbind("the alpha level" = none("alpha_level"), "the power" = none("power"),
                "the effect size" = none("effect_size"))
  listed <- function(m) apply(m, 1, \(x) .power_and(colnames(m)[x]))
  # missing and held against the authors
  missing <- core & clear
  missing[!by_model, c("the power", "the effect size")] <- FALSE
  # not found by the rules alone in a clear power analysis
  not_found <- core & clear & !missing
  # a briefly described power analysis without one of the three
  brief <- core & !clear
  posthoc <- table$power_type %in% "posthoc"
  # for a post-hoc power analysis nothing else is asked: adding values to it
  # does not make it useful
  missing[posthoc, ] <- FALSE
  not_found[posthoc, ] <- FALSE
  brief[posthoc, ] <- FALSE
  asked <- !posthoc
  type_grey <- table$type_unclear %in% TRUE
  type_unknown <- none("power_type") & !type_grey
  n_none <- none("sample_size") & asked
  n_unclear <- table$sample_size_is %in% "unclear" & asked
  no_measure <- !none("effect_size") & none("effect_size_metric") & asked
  red <- rowSums(missing) > 0 | posthoc
  yellow <- rowSums(not_found) > 0 | rowSums(brief) > 0 | type_grey | type_unknown |
    n_none | n_unclear | no_measure
  data.frame(
    described = ifelse(clear, "clear", "brief"),
    light = ifelse(red, "red", ifelse(yellow, "yellow", "green")),
    missing = listed(missing), not_found = listed(not_found), brief = listed(brief),
    posthoc = posthoc, type_grey = type_grey, type_unknown = type_unknown,
    n_none = n_none, n_unclear = n_unclear, no_measure = no_measure,
    no_test = none("statistical_test") & asked, no_software = none("software") & asked,
    sensitivity = table$power_type %in% "sensitivity",
    complete = rowSums(core) == 0
  )
}

# "a", "a and b", "a, b and c"
.power_and <- function(x) {
  if (length(x) < 2) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

# The findings as text: list(red, yellow, recommend), one sentence per finding.
# `llm`: whether the check ran with the model.
.power_judge_text <- function(judged, llm) {
  n <- nrow(judged)
  who <- function(i) if (n == 1) "The power analysis" else sprintf("Power analysis %d", i)
  whose <- function(i) if (n == 1) "the power analysis" else sprintf("power analysis %d", i)
  each <- function(keep, fun) unlist(lapply(which(keep), fun))
  count <- function(keep, text) {
    k <- sum(keep)
    if (k == 0) return(NULL)
    sprintf(text, k, plural(k, "analysis", "analyses"))
  }
  several <- function(x) grepl(" and ", x, fixed = TRUE)
  red <- c(
    each(judged$missing != "", \(i) sprintf("%s does not state %s.", who(i), judged$missing[i])),
    each(judged$posthoc, \(i) sprintf(
      "%s has been classified as a post-hoc power analysis: the power for the effect size that was observed. Calculating observed power is [almost never useful](https://lakens.github.io/statistical_inferences/08-samplesizejustification.html#sec-posthocpower). This part of the check makes more mistakes than the rest: in our validation %s of the power analyses that it classified as post-hoc were post-hoc according to independent readers, and most of the others were sensitivity power analyses. We flag it nevertheless, because this mistake is difficult to detect and important to prevent. If you performed a sensitivity power analysis, label it as such explicitly.",
      who(i), if (llm) "24 of 40 (60%)" else "20 of 29 (69%)"))
  )
  yellow <- c(
    each(judged$not_found != "", \(i) sprintf(
      "We could not find %s of %s. The rules do not read every wording, so please check that %s stated.",
      judged$not_found[i], whose(i), if (several(judged$not_found[i])) "they are" else "it is")),
    each(judged$brief != "", \(i) sprintf(
      "%s is described briefly, and we found no %s. If %s reported elsewhere (a preregistration, a supplement, an earlier study), say where. Otherwise, please add %s.",
      who(i), sub(" and ", " or ", gsub("the ", "", judged$brief[i], fixed = TRUE), fixed = TRUE),
      if (several(judged$brief[i])) "these values are" else "this value is",
      if (several(judged$brief[i])) "them" else "it")),
    each(judged$n_none, \(i) sprintf(
      "We could not find the sample size of %s. Please check that the sample size that the power analysis gave, or the sample size it was computed for, is stated.", whose(i))),
    count(judged$n_unclear, "For %d power %s we could not tell whether the sample size is the total sample size or the sample size per group. Please clarify this."),
    each(judged$no_measure, \(i) sprintf(
      "For %s the effect size is given without its measure (for example Cohen's d, Cohen's f or a correlation). Please name the measure.", whose(i))),
    count(judged$type_grey, "For %d power %s we could not tell the type: the statement gives a sample size and the power it provides, but not whether the sample size was derived from the power analysis (a-priori) or was already fixed when the power was computed (sensitivity). Please state which of the two it is."),
    count(judged$type_unknown, "For %d power %s we could not tell the type. This is easily solved by stating explicitly whether the power analysis is 'a-priori' or a 'sensitivity' analysis.")
  )
  recommend <- c(
    each(judged$no_test, \(i) sprintf(
      "The statistical test is not named for %s. Naming the test that the power analysis was computed for (for example \"an independent samples t-test\") lets readers repeat the calculation.", whose(i))),
    each(judged$no_software, \(i) sprintf(
      "The software used for %s is not named. Naming the program or package, with its version, lets readers repeat the calculation.", whose(i))),
    if (any(judged$sensitivity)) "You reported a sensitivity power analysis. The effect size that a study can detect is most informative when it is compared with a [smallest effect size of interest](https://lakens.github.io/statistical_inferences/09-equivalencetest.html#sec-sesoi): explain which effect sizes would be large enough to matter, and whether the study could detect them."
  )
  list(red = red, yellow = yellow, recommend = recommend)
}

# The line that sums up the findings of one or more papers.
.power_judge_summary <- function(judged) {
  n <- nrow(judged)
  text <- sprintf("We found %d power %s.", n, plural(n, "analysis", "analyses"))
  k_missing <- sum(judged$missing != "")
  k_posthoc <- sum(judged$posthoc)
  k_yellow <- sum(judged$light == "yellow")
  if (n == 1) {
    text <- c(text,
              if (k_missing > 0) sprintf("It does not state %s.", judged$missing),
              if (k_posthoc > 0) "It was classified as post-hoc.",
              if (k_yellow > 0) "We recommend additions.",
              if (judged$light == "green") "It states the alpha level, the power and the effect size.")
    return(paste(text, collapse = " "))
  }
  if (k_missing > 0) {
    text <- c(text, sprintf("%d %s not state the alpha level, the power or the effect size.",
                            k_missing, plural(k_missing, "does", "do")))
  }
  if (k_posthoc > 0) {
    text <- c(text, sprintf("%d %s classified as post-hoc.", k_posthoc, plural(k_posthoc, "was", "were")))
  }
  if (k_yellow > 0) text <- c(text, sprintf("For %d we recommend additions.", k_yellow))
  if (all(judged$light == "green")) {
    text <- c(text, "All state the alpha level, the power and the effect size.")
  }
  paste(text, collapse = " ")
}

# What a power analysis must and should state, and wordings that the check
# reads (each was tested with the rules).
.power_guidance <- function(llm) c(
  "A power analysis can only be interpreted and repeated when it states the alpha level, the power and the effect size. We also recommend stating the type of power analysis, the sample size and whether it is the total or the number per group, the measure of the effect size, the statistical test and the software. In addition, it is recommended to make the power analysis reproducible (by sharing the code, or a screenshot, of the power analysis), and to give good arguments for why the study was designed to detect an effect of this size.",
  if (llm) "This check reads the values with a language model and fixed rules, which cannot detect every wording. Reporting each value unambiguously helps the check, and your readers, to find all important information. Wordings that are read reliably:" else
    "This check reads the values by fixed rules, and the rules cannot detect every wording. Reporting each value unambiguously helps the rules, and your readers, to find all important information. Wordings that the rules read:",
  paste(c(
    "- **Type:** \"An a priori power analysis was performed.\" or \"A sensitivity power analysis was performed.\"",
    "- **Alpha level:** \"We used an alpha level of 0.05.\"",
    "- **Power:** \"The desired power was 80%.\"",
    "- **Effect size and its measure:** \"The effect size was Cohen's d = 0.5.\"",
    "- **Sample size:** \"The required total sample size was 128 participants (64 per group).\"",
    "- **Statistical test:** \"The power analysis was computed for an independent samples t-test.\"",
    "- **Software:** \"The power analysis was performed in G*Power 3.1.\""), collapse = "\n"),
  "In one sentence, for an a priori power analysis:",
  "> An a priori power analysis for an independent samples t-test, conducted in G*Power 3.1, indicated that a total sample size of 128 participants (64 per group) is required to detect an effect size of Cohen's d = 0.5 with 80% power at an alpha level of 0.05.",
  "And for a sensitivity power analysis:",
  "> A sensitivity power analysis for a paired t-test, conducted with the pwr package in R, indicated that with a total sample size of 90 participants and an alpha level of 0.05, the study had 80% power to detect an effect size of Cohen's d = 0.3."
)
