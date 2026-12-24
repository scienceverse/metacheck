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
      description = "Power analyses found in the text. Empty array if none.",
      ellmer::type_object(
        power_type = ellmer::type_string(
          "The type of power analysis, one of 'apriori', 'sensitivity', 'posthoc' or 'unknown'. 'apriori' calculates the required sample size to achieve a desired power given an effect size, statistical test, and alpha level. 'sensitivity' estimates, given a sample size, which effect sizes a design has sufficient power to detect. 'posthoc' (observed/retrospective power) computes achieved power for an empirically observed effect size. Use 'unknown' if a power analysis is present but its type cannot be determined."
        ),
        statistical_test = ellmer::type_string(
          "The statistical test used: one of 'paired t-test', 'unpaired t-test', 'one-sample t-test', '1-way ANOVA', '2-way ANOVA', '3-way ANOVA', 'MANOVA', 'regression', 'chi-square', 'correlation', or else the test's name as written in the text.",
          required = FALSE
        ),
        sample_size = ellmer::type_number(
          "The sample size determined by or used in the power analysis. Give the total number if this is expressed as number per group.",
          required = FALSE
        ),
        alpha_level = ellmer::type_number(
          "The alpha threshold used to determine significance.",
          required = FALSE
        ),
        power = ellmer::type_number(
          "The statistical power, expressed as a number between 0 and 1.",
          required = FALSE
        ),
        effect_size = ellmer::type_number(
          "The numeric effect size used in or determined from the power analysis.",
          required = FALSE
        ),
        effect_size_metric = ellmer::type_string(
          "The effect size metric: one of 'Cohen's d', 'Hedges' g', 'Cohen's f', 'partial eta squared', 'eta squared', 'unstandardised' (for raw/non-standardized effects), or else the metric as written in the text.",
          required = FALSE
        ),
        software = ellmer::type_string(
          "The software used to conduct the power analysis, as named in the text (e.g. 'G*Power', 'pwr', 'simr', 'Superpower', 'PASS', 'POWSIM'), or 'simulation' for a simulation without named software.",
          required = FALSE
        )
      )
    )
  )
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

  structured_prompt <- "Identify power analyses from excerpts of scientific manuscripts. Use null/omit a field when information is missing, do not invent values. For the statistical test, effect size metric and software, use one of the suggested values when it fits, and otherwise give the name as written in the text. A paragraph may contain no power analysis, or more than one -- return one entry in power_analyses per power analysis actually described, and an empty array if the paragraph only references a power analysis presented elsewhere, or explicitly states that no power analysis was run."

  structured_result <- tryCatch(
    llm(
      text = potential_power,
      system_prompt = structured_prompt,
      type = .power_type_spec(),
      text_col = "text",
      model = llm_model(),
      params = list(seed = seed)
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
    # (NA where absent) before computing `complete`. An analysis of unknown
    # type is not complete either.
    for (col in setdiff(llm_cols, names(table))) table[[col]] <- rep(NA, nrow(table))
    table <- table |>
      dplyr::rowwise() |>
      dplyr::mutate(complete = !any(dplyr::across(dplyr::all_of(llm_cols), is.na)) &
                      !.data$power_type %in% "unknown") |>
      dplyr::ungroup()

    return(list(
      table = table,
      model = attr(structured_result, "llm")$model,
      structured = TRUE,
      failed = FALSE, # reaching here means at least one row succeeded
      unchecked = unchecked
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
  # before `complete`: an answer such as "null" or "not specified" is missing
  table <- .power_canonicalise(table)
  table <- table |>
    dplyr::rowwise() |>
    dplyr::mutate(complete = !any(dplyr::across(dplyr::any_of(llm_cols), is.na)) &
                    !.data$power_type %in% "unknown") |>
    dplyr::ungroup()

  # A row whose call errored outright (llm() sets answer = NA) or whose
  # answer json_expand() could not parse gets its own error column set (e.g.
  # "parsing error") -- that is neither "found nothing" (power_type == "none")
  # nor a real extraction, so drop it the same way, instead of leaving a
  # phantom power_type == "unknown" row nothing downstream ever filters out.
  row_failed <- if ("error" %in% names(table)) !is.na(table$error) else
    rep(FALSE, nrow(table))
  unchecked <- .power_unchecked(table, row_failed)

  if ("power_type" %in% names(table)) {
    # "none" is this schema's "no power analysis here"; mapped onto the known
    # values like the structured path's answers, it became NA.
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
    unchecked = unchecked
  )
}

# Paragraphs the LLM could not check, per paper (#475): a data frame of
# paper_id and power_unchecked, one row per paper with at least one such
# paragraph. `table` is llm()'s result (one row per checked paragraph when a
# call failed) and `row_failed` marks those rows.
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
  posthoc     = "post[- ]?hoc|observed|retrospective|a[- ]?posteriori|achieved",
  # last: "sample size calculation" and the like name no type, but an analysis
  # whose result is the sample size is a priori (#715). Only at the start: in
  # "power for the given sample size" the sample size is not the result
  apriori     = "^(required[-_ ]|minimum[-_ ])?sample[-_ ]?size"
)

.power_test_rules <- function() {
  t <- "(?=.*\\bt(?:[- ]?tests?)?\\b)"           # the answer names a t test
  anova <- "(?=.*(anova|analysis of variance))"
  c(
    "unpaired t-test"   = paste0(t, "(?=.*(unpaired|independent|two[- ]?samples?|between[- ]?(subjects?|groups?)|welch))"),
    "one-sample t-test" = paste0(t, "(?=.*(one|1|single)[- ]?sample)"),
    "paired t-test"     = paste0(t, "(?=.*(paired|dependent|correlated|within[- ]?subjects?|repeated[- ]?measures?|matched))"),
    "MANOVA"            = "\\bmanova\\b|multivariate analysis of variance",
    "3-way ANOVA"       = paste0(anova, "(?=.*((3|three)[- ]?way|\\d+\\s*[x\u00d7]\\s*\\d+\\s*[x\u00d7]\\s*\\d+))"),
    "2-way ANOVA"       = paste0(anova, "(?=.*((2|two)[- ]?way|\\d+\\s*[x\u00d7]\\s*\\d+))"),
    "1-way ANOVA"       = paste0(anova, "(?=.*(1|one)[- ]?(way|factor))"),
    "regression"        = "regression",
    "chi-square"        = "chi[- ]?sq|\u03c7",
    "correlation"       = "correlat|pearson|spearman|kendall"
  )
}

.power_es_rules <- function() c(
  "partial eta squared" = "partial\\s*(eta|\u03b7)|\u03b7\\s*_?\\s*p\\b|\\beta[ _-]?p(\\b|[ _-]?sq)",
  # generalized eta squared is a different metric, so it stays "other"
  "eta squared"         = "^(?!.*generali[sz]ed).*(\\beta[ _-]?(sq|\\^?2)|\u03b7)",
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
# paramtest, BUCSS, pmsampsize, simsem, SampleSizeProportions, pwrFDR, ssanv,
# TOSTER) and ones no longer on CRAN or from Bioconductor that papers still cite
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
  "SampleSizeProportions", "pwrFDR", "ssanv", "TOSTER",
  # no longer on CRAN, or on Bioconductor, still cited
  "PowerUpR", "powerlmm", "mixedpower", "powsimR", "PROPER", "RNASeqPower"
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
    # also "G*Power3" and with the star of a formula ("G\u2217Power")
    "G*Power"        = "\\bg\\s*[*\u2217\u204e-]?\\s*power(?![a-z])",
    "Superpower"     = "\\bsuper\\s+power\\b",
    "Morepower"      = "\\bmore\\s*power\\b",
    "Pangea"         = "\\bpangea\\b",
    "POWSIM"         = "\\bpowsim\\b",
    "PASS"           = "\\bpass\\b|\\bncss\\b",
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
    # "not specified" is a missing value (#715), but a power analysis whose type
    # is not specified is one of unknown type
    if (col != "power_type") {
      raw[grepl("^(un|not[ _])(specified|stated|reported)$", tolower(trimws(raw)))] <- NA
    }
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
  # "80% power" answered as 80 is the proportion .8 the schema asks for (#715).
  # A power of 1 can be a proportion, an alpha of 1 can only be 1%
  for (col in intersect(c("power", "alpha_level"), names(table))) {
    x <- table[[col]]
    if (!is.numeric(x)) next
    pct <- which((if (col == "power") x > 1 else x >= 1) & x <= 100)
    table[[col]][pct] <- x[pct] / 100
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
