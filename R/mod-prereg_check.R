# Internal helpers for the prereg_check and reg_check modules (compiled into package namespace).

#' What the article says about preregistration
#'
#' From the sentences that hold "regist": whether one says, without denying
#' it, that the study was preregistered; the sentence that says it was not;
#' and which sentences say something was registered (for the link a sentence
#' holds). A Registered Report is known by the article type a publisher's
#' XML declares, or by its title.
#'
#' @param paper a paper object or paperlist object
#' @returns a list: `paper_id`, `prereg_claim` (logical), `not_preregistered`
#'   (the sentence, or NA) and `registered_report` (logical), one value per
#'   paper; `claim_sentences`, "paper_id text_id" of each sentence that says
#'   something was registered, and `claim_text`, the sentence
#' @noRd
.prereg_statements <- function(paper) {
  ids <- paper_id(paper) %||% character(0)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  sent <- text_search(paper, "regist")
  text <- sent$text %||% character(0)
  # A denial of the registering itself: the word of denial stands at the
  # verb ("was not preregistered", "did not want to preregister", "none of
  # the experiments was preregistered"), at the noun ("no preregistration"),
  # or in the word ("non-preregistered"). A denial of something else in the
  # sentence is none: "there were no deviations from the preregistration",
  # "none met the pre-registered exclusion criteria", "not confirmed by our
  # preregistered analyses".
  denied <- grepl(paste0(
    "\\b(not|never)\\s+(\\w+\\s+){0,2}?(pre-?)?regist(er|ered)\\b",
    # "wasn't", also with the typographic apostrophe (U+2019)
    "|n['", intToUtf8(0x2019), "]t\\s+(\\w+\\s+){0,2}?(pre-?)?regist(er|ered)\\b",
    "|\\b(none|neither)\\s+of\\b[^.;]{0,60}\\b(was|were)\\s+(pre-?)?registered\\b",
    "|\\b(no|without)\\s+(prior\\s+|formal\\s+)?(pre-?)?registration\\b",
    "|\\bnon-?(pre-?)?regist|\\bun(pre-?)?registered\\b"),
    text, ignore.case = TRUE, perl = TRUE)
  prereg <- grepl("pre-?regist", text, ignore.case = TRUE)
  # "was not preregistered"; "not registered" only of a study, review,
  # protocol, trial, analysis or hypothesis
  not_prereg <- denied & (prereg | grepl(paste0(
    "\\b(study|studies|review|protocol|trial|experiments?|analys[ei]s|hypothes[ei]s)\\b",
    "[^.;]{0,60}\\b(not|never)\\s+(been\\s+)?(prospectively\\s+)?registered"),
    text, ignore.case = TRUE))
  # a sentence about the registered study, not about people ("registered
  # nurses", "registered users")
  claim <- !denied & (prereg | grepl(
    "\\bregistered\\s+(on|at|with|in|under|via|through|prospectively|online|prior|before|a\\s+priori)\\b|\\b(was|were|been|is|are)\\s+(prospectively\\s+|pre-?)?registered\\b|\\bregistration\\b",
    text, ignore.case = TRUE))
  by_paper <- function(which, value) {
    vapply(ids, \(id) value(sent[which & sent$paper_id %in% id, , drop = FALSE]), value(sent[0, , drop = FALSE]))
  }
  registered_report <- vapply(papers, \(p) {
    type <- as.character(p$info[["article_type"]] %||% NA_character_)[1]
    title <- as.character(p$info[["title"]] %||% NA_character_)[1]
    grepl("registered report", paste(type, title), ignore.case = TRUE)
  }, logical(1))
  prereg_claim <- unname(by_paper(prereg & !denied, \(x) nrow(x) > 0))
  # "These analyses were not preregistered" in an article that elsewhere
  # says the study was preregistered denies a part, not the study: the
  # statement is kept only for an article that nowhere says it was
  not_preregistered <- unname(by_paper(not_prereg, \(x) if (nrow(x)) x$text[[1]] else NA_character_))
  not_preregistered[prereg_claim] <- NA_character_
  list(
    paper_id = ids,
    prereg_claim = prereg_claim,
    not_preregistered = not_preregistered,
    registered_report = unname(registered_report[seq_along(ids)]),
    claim_sentences = paste(sent$paper_id, sent$text_id)[claim],
    claim_text = text[claim]
  )
}

# references

vandenAkker2024 <- utils::bibentry(
  bibtype = "Article",
  title = "The potential of preregistration in psychology: Assessing preregistration producibility and preregistration-study consistency",
  author = c(
    utils::person("O. R.", "van den Akker"),
    utils::person("M.", "Bakker"),
    utils::person("M. A. L. M.", "van Assen"),
    utils::person("C. R.", "Pennington"),
    utils::person("L.", "Verweij"),
    utils::person("M. M.", "Elsherif"),
    utils::person("A.", "Claesen"),
    utils::person("S. D. M.", "Gaillard"),
    utils::person("S. K.", "Yeung"),
    utils::person("J.-L.", "Frankenberger"),
    utils::person("K.", "Krautter"),
    utils::person("J. P.", "Cockcroft"),
    utils::person("K. S.", "Kreuer"),
    utils::person("T. R.", "Evans"),
    utils::person("F. M.", "Heppel"),
    utils::person("S. F.", "Schoch"),
    utils::person("M.", "Korbmacher"),
    utils::person("Y.", "Yamada"),
    utils::person("N.", "Albayrak-Aydemir"),
    utils::person("S.", "Alzahawi"),
    utils::person("A.", "Sarafoglou"),
    utils::person("M. M.", "Sitnikov"),
    utils::person("F.", "D\u011bcht\u011brenko"),
    utils::person("S.", "Wingen"),
    utils::person("S.", "Grinschgl"),
    utils::person("H.", "Hartmann"),
    utils::person("S. L. K.", "Stewart"),
    utils::person("C. M. F.", "de Oliveira"),
    utils::person("S.", "Ashcroft-Jones"),
    utils::person("B. J.", "Baker"),
    utils::person("J. M.", "Wicherts")
  ),
  journal = "Psychological Methods",
  year = 2026,
  volume = 31,
  number = 6,
  pages = "1392-1407",
  doi = "10.1037/met0000687"
)

Claesen2021 <- utils::bibentry(
  bibtype = "Article",
  title = "Comparing dream to reality: an assessment of adherence of the first generation of preregistered studies",
  author = c(
    utils::person("A.", "Claesen"),
    utils::person("S.", "Gomes"),
    utils::person("F.", "Tuerlinckx"),
    utils::person("W.", "Vanpaemel")
  ),
  journal = "Royal Society Open Science",
  year = 2021,
  volume = 8,
  number = 10,
  pages = "211037",
  doi = "10.1098/rsos.211037"
)

Lakens2024 <- utils::bibentry(
  bibtype = "Article",
  author  = "Lakens, Dani\u00ebl",
  year    = 2024,
  title   = "When and How to Deviate From a Preregistration",
  journal = "Collabra: Psychology",
  volume  = 10,
  number  = 1,
  pages   = "117094",
  doi     = "10.1525/collabra.117094"
)

# helper functions ----

## OSF preregistration dispatch ----

# Identify a registration by its schema_id, then extract its responses. Each OSF
# registration template has a permanent schema_id
# (info$relationships$registration_schema$data$id). The schema *name*
# (registration_supplement) is not a reliable key because the OSF revises
# templates under the same name with incompatible response-key formats.
#
# Almost all templates are handled by one generic, schema-driven extractor
# (osf_pr_schema), which reads each field's human-readable label from the schema
# and maps it to a canonical field. This works for both schema formats:
# - "blocks" (modern): responses keyed by block position ("344-2"); label is the
#   question-label display_text.
# - "pages" (legacy): responses keyed by qid ("q19"); label is the question title.
# The only exceptions are schemas whose answers are nested too deeply to carry a
# usable label at the response-key level (see osf_special_handlers).
osf_prereg_extract <- function(info) {
  if (isTRUE(info$attributes$withdrawn)) {
    return(withdrawn(info))
  }

  schema_id <- info$relationships$registration_schema$data$id %||% NA_character_

  # A few schemas store answers under deeply nested, section-relative keys with
  # no usable field label at the response-key level (e.g. the original pages
  # version of the van 't Veer template). These need dedicated extractors.
  handler <- osf_special_handlers()[[schema_id]]
  if (!is.null(handler)) {
    return(.prereg_split_sample_size(handler(info)))
  }

  # Everything else is read generically from the schema's field labels, which
  # works for both blocks-format and flat pages-format schemas (old and new).
  .prereg_split_sample_size(osf_pr_schema(info))
}

# The sample size as a number, when the whole answer is one count: digits
# only, or digits in groups of three with a comma, full stop or space between
# them (a count has no decimals, so such a mark separates thousands), with or
# without a full stop at the end. Up to 7 digits; anything else is NA, so
# "14 people" and "24 teams of 3 (N = 72)" give no number (#889). Also used
# by data-raw/osf_snapshot.R.
.prereg_sample_count <- function(text) {
  t <- trimws(sub("\\.$", "", trimws(as.character(text))))
  grouped <- grepl("^[1-9][0-9]{0,2}([,. ][0-9]{3})+$", t)
  t[grouped] <- gsub("[,. ]", "", t[grouped])
  out <- rep(NA_integer_, length(t))
  whole <- grepl("^[0-9]{1,7}$", t)
  out[whole] <- as.integer(t[whole])
  out
}

# The sample size of an OSF or AsPredicted registration (`x`, a list or a
# data frame) as the other registries give it (#889): `sample_size_text` the
# answer as it was written, `sample_size` a whole number only when the whole
# answer is one (.prereg_sample_count()). Before, `sample_size` was the
# answer, text, while the other registries' is a number, so the tables could
# not be combined.
.prereg_split_sample_size <- function(x) {
  if (is.null(x[["sample_size"]]) || !is.null(x[["sample_size_text"]])) return(x)
  x[["sample_size_text"]] <- as.character(x[["sample_size"]])
  x[["sample_size"]] <- .prereg_sample_count(x[["sample_size_text"]])
  x
}

# map of schema_id -> dedicated extractor, for schemas the generic, label-driven
# extractor cannot handle (deeply nested, unlabelled-at-key-level). Wrapped in a
# function so it is evaluated at dispatch time, after the extractors are defined.
osf_special_handlers <- function() {
  list(
    # Pre-Registration in Social Psychology (van 't Veer & Giner-Sorolla, 2016)
    "5730e99a9ad5a102c5745a8a" = prsp  # original pages version (deeply nested)
  )
}

## Generic schema-driven extractor ----

# Extract responses from any registration whose schema carries human-readable
# field labels, for both schema formats:
# - blocks: response key "<grp>-<pos>"; label = the question-label display_text
#   preceding the input block at position <pos>.
# - pages (flat): response key is the question qid (possibly with a ".question"
#   /".uploader" sub-key); label = that question's title.
# Labels are mapped to canonical prereg_schema fields via osf_label_to_field().
# Deeply nested pages schemas (e.g. old van 't Veer) have no usable label at the
# response-key level and are handled by dedicated functions instead.
osf_pr_schema <- function(info) {
  common <- common_osf(info)

  responses <- info$attributes$registration_responses
  if (length(responses) == 0) {
    return(common)
  }

  # response key -> human-readable label, from the schema
  key_labels <- osf_schema_labels(info)
  if (length(key_labels) == 0) {
    return(common) # couldn't fetch schema; return common info only
  }

  keys <- names(responses)

  # reserved names set by common_osf() take precedence over schema fields, so a
  # schema field labelled e.g. "Title" cannot collide with the registration's
  # own title (which would create a duplicate column downstream).
  reserved <- names(common)

  extra <- list()
  for (i in seq_along(keys)) {
    # pages keys match directly; blocks keys ("<grp>-<pos>") match on position
    lookup <- function(k) if (k %in% names(key_labels)) key_labels[[k]] else NULL
    label <- lookup(keys[i])
    if (is.null(label)) {
      label <- lookup(sub("^.*-", "", keys[i]))
    }
    if (is.null(label) || is.na(label) || !nzchar(label)) next

    field <- osf_label_to_field(label)
    if (field %in% reserved) next

    value <- responses[[keys[i]]]
    value <- paste(unlist(value), collapse = " ") |> trimws()
    if (!nzchar(value)) next

    # if several labels map to the same canonical field, join them
    if (is.null(extra[[field]])) {
      extra[[field]] <- value
    } else {
      extra[[field]] <- paste(extra[[field]], value, sep = " ")
    }
  }

  c(common, extra)
}

# Fetch a registration's schema and return a named character vector mapping each
# possible response key to its human-readable field label. Handles both schema
# formats (blocks via display_text, pages via question titles).
osf_schema_labels <- function(info) {
  schema_url <- info$relationships$registration_schema$links$related$href
  if (is.null(schema_url)) return(character(0))
  # a template's labels do not change, so they are asked once per session
  # and not once per registration (.osf_schema_cache, osf_cache_clear())
  use_cache <- isTRUE(getOption("metacheck.osf.cache", TRUE))
  if (use_cache && exists(schema_url, envir = .osf_schema_cache, inherits = FALSE)) {
    return(get(schema_url, envir = .osf_schema_cache))
  }
  keep <- function(labels) {
    if (use_cache && length(labels) > 0) assign(schema_url, labels, envir = .osf_schema_cache)
    labels
  }

  # the template as the online snapshot of the OSF's registrations has it;
  # the OSF is asked for a template that is not there
  schema <- .osf_snapshot_schema(info$relationships$registration_schema$data$id)
  if (!is.null(schema$blocks)) {
    return(keep(osf_blocks_labels(schema$blocks)))
  }
  if (!is.null(schema$pages)) {
    return(keep(osf_pages_labels(schema$pages)))
  }

  schema <- tryCatch(
    .mc_request(schema_url) |>
      .osf_headers() |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_retry(
        max_tries = 3,
        is_transient = \(resp) httr2::resp_status(resp) == 429
      ) |>
      httr2::req_perform() |>
      httr2::resp_body_json(simplifyVector = FALSE),
    error = \(e) NULL
  )
  schema <- schema$data$attributes$schema

  if (!is.null(schema$blocks)) {
    return(keep(osf_blocks_labels(schema$blocks)))
  }
  if (!is.null(schema$pages)) {
    return(keep(osf_pages_labels(schema$pages)))
  }
  character(0)
}

# blocks format: key = "<grp>-<pos>" -> the question-label display_text that
# precedes the input block at 0-indexed position <pos>. Keyed by position
# (the "<grp>-" prefix is constant within a registration), with a duplicate
# entry under the bare position so either form resolves.
osf_blocks_labels <- function(blocks) {
  input_types <- c(
    "long-text-input", "short-text-input", "single-select-input",
    "multi-select-input", "file-input", "contributors-input"
  )

  labels <- character(0)
  last_label <- NA_character_
  for (i in seq_along(blocks)) {
    bt <- blocks[[i]]$block_type %||% NA_character_
    if (isTRUE(bt == "question-label")) {
      last_label <- blocks[[i]]$display_text %||% NA_character_
    }
    if (bt %in% input_types) {
      labels[[as.character(i - 1L)]] <- last_label
    }
  }
  labels
}

# pages format: key = question qid -> a usable field label. The schema title is
# preferred, but some templates (e.g. AsPredicted) use long full-sentence titles
# as prompts while giving the qid a clean semantic name ("sample", "analyses");
# in that case the qid is the better label. Object-type questions store answers
# under "<qid>.question"/"<qid>.uploader" sub-keys, so map those too.
osf_pages_labels <- function(pages) {
  labels <- character(0)
  for (p in pages) {
    for (q in p$questions) {
      qid <- q$qid %||% NA_character_
      if (is.na(qid)) next
      title <- q$title %||% NA_character_

      # prefer a short title; fall back to the qid when the title is missing or
      # is a long sentence (a prompt rather than a field name)
      title_is_label <- !is.na(title) && nzchar(title) &&
        nchar(title) <= 40 && !grepl("[?]", title)
      label <- if (title_is_label) title else qid

      labels[[qid]] <- label
      labels[[paste0(qid, ".question")]] <- label
      labels[[paste0(qid, ".uploader")]] <- label
    }
  }
  labels
}

# Map a schema field label (display_text) to a canonical prereg_schema field.
# Research-core labels (in their various OSF casings) map to shared canonical
# names so the same concept lines up across templates; unmapped labels fall
# back to a slugified version so no information is dropped.
osf_label_to_field <- function(label) {
  # U+FFFE/U+FFFF (non-characters) made tolower() stop the module (U111)
  key <- tolower(trimws(gsub("\uFFFE|\uFFFF", "", label)))
  if (key %in% names(osf_label_field)) {
    return(unname(osf_label_field[[key]]))
  }

  # slug fallback: lowercase, non-alphanumerics -> "_", trim repeats
  slug <- gsub("[^a-z0-9]+", "_", key)
  slug <- gsub("^_+|_+$", "", slug)
  if (!nzchar(slug)) "field" else slug
}

# Dictionary of research-core field labels -> canonical prereg_schema fields.
# Keys are lowercased display_text; multiple labels (and casings) intentionally
# collapse onto the same canonical field.
osf_label_field <- c(
  # research questions / hypotheses
  "research question"                  = "research_questions",
  "research questions"                 = "research_questions",
  "research question(s)"               = "research_questions",
  "primary research question(s)"       = "research_questions",
  "research questions or hypotheses"   = "research_questions",
  "research questions or hypothesis"   = "research_questions",
  "hypothesis"                         = "research_questions",
  "hypotheses"                         = "research_questions",
  "expectations / hypotheses"          = "research_questions",
  # description / background
  "description"                        = "description",
  "study description"                  = "description",
  "background"                         = "description",
  "summary"                            = "description",
  # study design / type
  "study design"                       = "study_design_overview",
  "study type"                         = "study_type",
  "number of conditions"               = "study_design_overview",
  "conditions"                         = "study_design_overview",
  # variables
  "manipulated variables"              = "manipulated_variables",
  "measured variables"                 = "measured_variables",
  "independent variables"              = "design_independent_variables",
  "dependent variables"                = "design_dependent_variables",
  "dependent variable"                 = "design_dependent_variables",
  "dependent"                          = "design_dependent_variables",
  "indices"                            = "indices",
  # blinding / randomisation
  "blinding of experimental treatments" = "blinding",
  "randomization"                      = "randomization",
  # data
  "existing data"                      = "existing_data",
  "explanation of existing data"       = "existing_data_explanation",
  "data collection procedures"         = "data_collection_procedures",
  "data collection"                    = "data_collection_started",
  "data"                               = "data_collection_started",
  # sample size
  "sample size"                        = "sample_size",
  "sample size rationale"              = "sample_size_rationale",
  "sampling and sample size"           = "sample_size",
  "my target sample size is"           = "sample_size",
  "the rationale for my sample size is" = "sample_size_rationale",
  "sample"                             = "sample_size",
  "stopping rule"                      = "stopping_rule",
  "stopping criteria"                  = "stopping_rule",
  "starting and stopping rules"        = "stopping_rule",
  # analysis
  "statistical models"                 = "statistical_tests",
  "statistical technique"              = "statistical_tests",
  "analyses"                           = "statistical_tests",
  "analyses2"                          = "additional_analyses",
  "transformations"                    = "transformations",
  "data transformations"               = "transformations",
  "planned data transformations"       = "transformations",
  "inference criteria"                 = "inference_criteria",
  "method of correction"               = "multiple_testing_correction",
  "reliability criteria"               = "reliability_criteria",
  "exploratory analysis"               = "exploratory_analyses",
  "other planned analysis"             = "exploratory_analyses",
  # exclusions / missing data / outliers
  "data exclusion"                     = "data_exclusion_criteria",
  "data inclusion and exclusion"       = "data_exclusion_criteria",
  "inclusion and exclusion criteria"   = "data_exclusion_criteria",
  "specific exclusion criteria"        = "data_exclusion_criteria",
  "outliers"                           = "outliers_and_exclusions",
  "outliers and exclusions"            = "outliers_and_exclusions",
  "missing data"                       = "missing_data_handling",
  # replication
  "replication importance"             = "replication_importance",
  # other
  "other"                              = "additional_comments",
  "additional information"             = "additional_comments",
  "context and additional information" = "additional_comments"
)

## AsPredicted Schema

ap_schema <- function(table_ap) {
  if (nrow(table_ap) == 0) {
    return(data.frame())
  }

  ap_id <- .ap_path(table_ap$ap_url) |>
    sub("\\.pdf.*", "", x = _) |>
    sub("blind\\.php\\?x\\=", "", x = _)

  # a column aspredicted_info() did not give (an older cached result) is NA
  col <- \(name) if (name %in% names(table_ap)) table_ap[[name]] else NA_character_

  out <- data.frame(
    template_name = "AsPredicted",
    id = ap_id,
    link = table_ap$ap_url,
    # (`AP_title` in a result of before the column was called `title`)
    title = dplyr::coalesce(col("title"), col("AP_title")),
    date_created = col("AP_created"),
    date_registered = col("AP_registered"),
    existing_data_explanation = col("AP_data"),
    research_questions = col("AP_hypotheses"),
    design_dependent_variables = col("AP_key_dv"),
    study_design_overview = col("AP_conditions"),
    statistical_tests = col("AP_analyses"),
    outliers_and_exclusions = col("AP_outliers"),
    # version 1.05 of AsPredicted's questions asks about secondary analyses
    # where version 2.00 asks about outliers
    exploratory_analyses = col("AP_secondary"),
    sample_size = col("AP_sample_size"),
    additional_comments = col("AP_anything_else")
  )
  .prereg_split_sample_size(out)
}

## Common OSF
common_osf <- function(info) {
  ra <- info$attributes

  list(
    template_name = ra$registration_supplement,
    title = ra$title,
    id = info$id,
    link = paste0("https://osf.io/", info$id),
    date_created = ra$date_created,
    date_modified = ra$date_modified,
    date_registered = ra$date_registered,
    embargo_end_date = ra$embargo_end_date,
    ia_url = ra$ia_url
  )
}


## Withdrawn ----
withdrawn <- function(info) {
  ra <- info$attributes

  common <- common_osf(info)
  extra <- list(
    description = "WITHDRAWN"
  )

  c(common, extra)
}

## Pre-Registration in Social Psychology (van 't Veer & Giner-Sorolla, 2016): Pre-Registration ----
prsp <- function(info) {
  ra <- info$attributes
  # read through an environment, where `$` matches a key exactly: on the list
  # it matched partially, so a missing "84-5" returned "84-56" (U111)
  rr <- ra$registration_responses
  if (!is.list(rr) || is.null(names(rr))) rr <- list()
  prereg_answers <- list2env(rr[nzchar(names(rr))], parent = emptyenv())

  common <- common_osf(info)

  extra <- list(
    research_questions =
      paste(c(
        prereg_answers$`description-hypothesis.question1a`,
        prereg_answers$`84-5`
      ), collapse = " "),
    hypotheses_interactions =
      paste(c(
        prereg_answers$`description-hypothesis.question2a`,
        prereg_answers$`84-7`
      ), collapse = " "),
    manipulation_checks =
      paste(c(
        prereg_answers$`description-hypothesis.question3a`,
        prereg_answers$`84-9`
      ), collapse = " "),
    theoretical_rationale =
      paste(c(
        prereg_answers$`recommended-hypothesis.question5a`,
        prereg_answers$`recommended-hypothesis.question6a`,
        prereg_answers$`84-14`, prereg_answers$`84-16`
      ), collapse = " "),
    design_independent_variables =
      paste(c(
        prereg_answers$`description-methods.design.question2a`,
        prereg_answers$`84-23`
      ), collapse = " "),
    design_dependent_variables =
      paste(c(
        prereg_answers$`description-methods.design.question2b`,
        prereg_answers$`84-25`
      ), collapse = " "),
    design_covariates_moderators =
      prereg_answers$`description-methods.design.question3b`,
    data_exclusion_criteria =
      paste(c(
        prereg_answers$`description-methods.planned-sample.question4b`,
        prereg_answers$`84-30`
      ), collapse = " "),
    data_collection_procedures =
      paste(
        c(
          prereg_answers$`description-methods.planned-sample.question5b`,
          prereg_answers$`description-methods.procedure.question10b`,
          prereg_answers$`84-32`, prereg_answers$`84-44`,
          prereg_answers$`84-47`, prereg_answers$`84-49`
        ),
        collapse = " "
      ),
    sample_size =
      paste(c(
        prereg_answers$`description-methods.planned-sample.question6b`,
        prereg_answers$`84-34`, prereg_answers$`84-36`
      ), collapse = " "),
    stopping_rule =
      paste(c(
        prereg_answers$`description-methods.planned-sample.question7b`,
        prereg_answers$`84-38`
      ), collapse = " "),
    outliers_and_exclusions =
      paste(c(
        prereg_answers$`description-methods.exclusion-criteria.question8b`,
        prereg_answers$`84-41`
      ), collapse = " "),
    fail_safe_exclusion_levels = prereg_answers$`recommended-methods.procedure.question9b`,
    indices =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question1c`,
        prereg_answers$`confirmatory-analyses-second.second.question1c`,
        prereg_answers$`confirmatory-analyses-third.third.question1c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question1c`,
        prereg_answers$`confirmatory-analyses-further.further.question1c`,
        prereg_answers$`84-56`, prereg_answers$`84-68`,
        prereg_answers$`84-80`, prereg_answers$`84-92`
      ), collapse = " "),
    statistical_tests =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question2c`,
        prereg_answers$`confirmatory-analyses-second.second.question2c`,
        prereg_answers$`confirmatory-analyses-third.third.question2c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question2c`,
        prereg_answers$`confirmatory-analyses-further.further.question2c`,
        prereg_answers$`84-58`, prereg_answers$`84-70`,
        prereg_answers$`84-82`, prereg_answers$`84-94`,
        prereg_answers$`84-126`
      ), collapse = " "),
    rationale_covariate =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question3c`,
        prereg_answers$`confirmatory-analyses-second.second.question3c`,
        prereg_answers$`confirmatory-analyses-third.third.question3c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question3c`,
        prereg_answers$`confirmatory-analyses-further.further.question3c`,
        prereg_answers$`84-62`, prereg_answers$`84-74`,
        prereg_answers$`84-84`, prereg_answers$`84-96`
      ), collapse = " "),
    variables_roles_in_analyses =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question4c`,
        prereg_answers$`confirmatory-analyses-second.second.question4c`,
        prereg_answers$`confirmatory-analyses-third.third.question4c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question4c`,
        prereg_answers$`confirmatory-analyses-further.further.question4c`,
        prereg_answers$`84-60`, prereg_answers$`84-72`,
        prereg_answers$`84-86`, prereg_answers$`84-98`
      ), collapse = " "),
    inference_criteria =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question5c`,
        prereg_answers$`confirmatory-analyses-second.second.question5c`,
        prereg_answers$`confirmatory-analyses-third.third.question5c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question5c`,
        prereg_answers$`confirmatory-analyses-further.further.question5c`,
        prereg_answers$`84-64`, prereg_answers$`84-76`,
        prereg_answers$`84-88`, prereg_answers$`84-100`
      ), collapse = " "),
    multiple_testing_correction =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question6c`,
        prereg_answers$`84-116`
      ), collapse = " "),
    missing_data_handling =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question7c`,
        prereg_answers$`84-118`
      ), collapse = " "),
    reliability_criteria =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question8c`,
        prereg_answers$`84-120`
      ), collapse = " "),
    transformations =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question9c`,
        prereg_answers$`84-122`
      ), collapse = " "),
    assumptions_and_contingencies =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question10c`,
        prereg_answers$`84-124`
      ), collapse = " "),
    data_collection_started =
      paste(c(
        prereg_answers$`datacompletion`,
        prereg_answers$`84-130`
      ), collapse = " "),
    data_looked =
      paste(c(
        prereg_answers$`looked`,
        prereg_answers$`84-134`
      ), collapse = " "),
    project_dates_start_end =
      paste(c(
        prereg_answers$`dataCollectionDates`,
        prereg_answers$`84-138`
      ), collapse = " "),
    additional_comments =
      paste(c(
        prereg_answers$`additionalComments`,
        prereg_answers$`84-140`
      ), collapse = " ")
  )

  c(common, extra)
}

# prereg schema ----
prereg_schema <- data.frame(
  id = NA_character_,
  date_created = NA_character_,
  template_name = NA_character_,
  registration_narrative_summary = NA_character_,
  title = NA_character_,
  authors = NA_character_,
  description = NA_character_,
  research_questions = NA_character_,
  hypotheses_main = NA_character_,
  hypotheses_interactions = NA_character_,
  manipulation_checks = NA_character_,
  theoretical_rationale = NA_character_,
  additional_comments = NA_character_,
  project_dates_start_end = NA_character_,
  study_type = NA_character_,
  study_design_overview = NA_character_,
  design_independent_variables = NA_character_,
  design_dependent_variables = NA_character_,
  design_covariates_moderators = NA_character_,
  blinding = NA_character_,
  randomization = NA_character_,
  manipulated_variables = NA_character_,
  measured_variables = NA_character_,
  indices = NA_character_,
  existing_data = NA_character_,
  existing_data_explanation = NA_character_,
  data_collection_procedures = NA_character_,
  data_collection_location = NA_character_,
  data_collection_started = NA_character_,
  data_looked = NA_character_,
  # a whole number only when the whole answer is one; the answer itself is
  # in sample_size_text (#889)
  sample_size = NA_integer_,
  sample_size_text = NA_character_,
  sample_size_rationale = NA_character_,
  stopping_rule = NA_character_,
  fail_safe_exclusion_levels = NA_character_,
  statistical_tests = NA_character_,
  additional_analyses = NA_character_,
  transformations = NA_character_,
  inference_criteria = NA_character_,
  multiple_testing_correction = NA_character_,
  assumptions_and_contingencies = NA_character_,
  variables_roles_in_analyses = NA_character_,
  rationale_covariate = NA_character_,
  reliability_criteria = NA_character_,
  data_exclusion_criteria = NA_character_,
  outliers_and_exclusions = NA_character_,
  missing_data_handling = NA_character_,
  exploratory_analyses = NA_character_,
  replication_description = NA_character_,
  replication_importance = NA_character_,
  effect_size_original = NA_character_,
  confidence_interval_original = NA_character_,
  original_study_conducted = NA_character_,
  region = NA_character_,
  original_sample_size = NA_character_,
  original_population = NA_character_,
  original_data_collection = NA_character_,
  original_materials_available = NA_character_,
  instruction_similarities = NA_character_,
  measure_similarities = NA_character_,
  stimuli_similarities = NA_character_,
  procedure_similarities = NA_character_,
  location_similarities = NA_character_,
  remuneration_similarities = NA_character_,
  participant_similarities = NA_character_,
  differences_influencing_effects = NA_character_,
  date_modified = NA_character_,
  date_registered = NA_character_,
  embargo_end_date = NA_character_,
  ia_url = NA_character_
)


## Flatten a prereg_info row to text for RegCheck ----
# one "field_name\nvalue" block per non-empty schema field, so RegCheck
# receives the full structured content of the preregistration
prereg_row_text <- function(row) {
  skip <- c("paper_id", "link", "ia_url", "via_project", "counted")
  out <- character(0)
  for (nm in setdiff(names(row), skip)) {
    val <- row[[nm]]
    if (is.null(val) || length(val) == 0) next
    val <- as.character(val)[[1]]
    if (is.na(val) || !nzchar(trimws(val))) next
    out <- c(out, paste0(nm, "\n", val))
  }
  paste(out, collapse = "\n\n")
}

# whether a prereg_info row has any answer, besides the title, template and
# dates that every registration has (not when the plan is in an attached
# document)
prereg_row_has_answers <- function(row) {
  about <- c("id", "title", "template_name", "date_created", "date_modified",
             "date_registered", "embargo_end_date")
  nzchar(prereg_row_text(row[setdiff(names(row), about)]))
}
