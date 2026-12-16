# Writes inst/extdata/prereg_registry_fields.tsv: the items of each study
# registry's records, and the field metacheck gives each of them, so the
# records of different registries can be read into the same columns. Run from
# the package folder:
#   Rscript data-raw/prereg_registry_fields.R
#
# One row per item of a registry's record. The field names follow those the
# OSF templates are read into (osf_label_field: description, study_type,
# sample_size, randomization, blinding, ...), with fields of their own for
# the items of clinical registries (primary_outcomes, interventions,
# eligibility_criteria, date_start, ...). An item the registry has no place
# for, or does not make public, has a row without a path, so what can and
# cannot be read from a registry is kept here too.
#
# Columns:
#   registry  the registry's key in prereg_registries.tsv
#   format    the form of the record this row describes, with the dates it
#             was in use
#   path      where the item is in the record: for an API's JSON the names
#             from the top, joined by ".", with "[]" after a name that holds
#             a list (every element is read); NA when the record has no such
#             item
#   label     the item's name in the registry's own documentation
#   field     the field metacheck reads it into
#   type      character, integer or logical
#   notes     what to know when comparing it with the article
#
# ClinicalTrials.gov: API v2 (https://clinicaltrials.gov/data-api/api), which
# serves every record, also those from before 2024, in one form; the labels
# are those of the Protocol Registration Data Element Definitions. Items the
# Final Rule (42 CFR 11) made required are often empty in records of studies
# that started before 18 January 2017. The API gives the current version of
# a record only.

ctgov <- "ClinicalTrials.gov API v2 (2024-)"

fields <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "ctgov", ctgov, "protocolSection.identificationModule.nctId", "NCT Number", "id", "character", NA,
  "ctgov", ctgov, "protocolSection.identificationModule.briefTitle", "Brief Title", "title", "character", NA,
  "ctgov", ctgov, "protocolSection.identificationModule.officialTitle", "Official Title", "official_title", "character", "required for studies starting from 18 January 2017",
  "ctgov", ctgov, "protocolSection.identificationModule.acronym", "Acronym", "acronym", "character", NA,
  "ctgov", ctgov, "protocolSection.identificationModule.secondaryIdInfos[].id", "Secondary IDs", "secondary_ids", "character", "other numbers of the study, such as its EudraCT, CTIS or ISRCTN number",
  "ctgov", ctgov, "protocolSection.sponsorCollaboratorsModule.leadSponsor.name", "Sponsor", "sponsor", "character", NA,
  "ctgov", ctgov, "protocolSection.statusModule.overallStatus", "Overall Recruitment Status", "status", "character", NA,
  "ctgov", ctgov, "protocolSection.statusModule.studyFirstSubmitDate", "Study First Submitted Date", "date_registered", "character", "the date the registration was first submitted",
  "ctgov", ctgov, "protocolSection.statusModule.studyFirstPostDateStruct.date", "First Posted", "date_first_posted", "character", "the date the registration was first public, after ClinicalTrials.gov's review",
  "ctgov", ctgov, "protocolSection.statusModule.startDateStruct.date", "Study Start Date", "date_start", "character", "the date the first participant was enrolled; often a month only (2019-02)",
  "ctgov", ctgov, "protocolSection.statusModule.startDateStruct.type", "Study Start Date type", "date_start_type", "character", "ACTUAL, or ESTIMATED for a study that had not started when the record was last updated",
  "ctgov", ctgov, "protocolSection.statusModule.primaryCompletionDateStruct.date", "Primary Completion Date", "date_primary_completion", "character", NA,
  "ctgov", ctgov, "protocolSection.statusModule.completionDateStruct.date", "Study Completion Date", "date_completion", "character", NA,
  "ctgov", ctgov, "protocolSection.statusModule.lastUpdateSubmitDate", "Last Update Submitted Date", "date_last_update", "character", "a record changed after the study started may differ from what was registered",
  "ctgov", ctgov, "protocolSection.descriptionModule.briefSummary", "Brief Summary", "description", "character", "asked to include a brief statement of the study's hypothesis",
  "ctgov", ctgov, "protocolSection.descriptionModule.detailedDescription", "Detailed Description", "description_detailed", "character", NA,
  "ctgov", ctgov, NA, "(no item)", "research_questions", "character", "ClinicalTrials.gov has no item for the hypothesis; the brief summary may state it",
  "ctgov", ctgov, "protocolSection.conditionsModule.conditions[]", "Conditions", "conditions", "character", NA,
  "ctgov", ctgov, "protocolSection.conditionsModule.keywords[]", "Keywords", "keywords", "character", NA,
  "ctgov", ctgov, "protocolSection.designModule.studyType", "Study Type", "study_type", "character", "INTERVENTIONAL, OBSERVATIONAL or EXPANDED_ACCESS",
  "ctgov", ctgov, "protocolSection.designModule.phases[]", "Study Phase", "phases", "character", NA,
  "ctgov", ctgov, "protocolSection.designModule.designInfo.primaryPurpose", "Primary Purpose", "primary_purpose", "character", NA,
  "ctgov", ctgov, "protocolSection.designModule.designInfo.allocation", "Allocation", "randomization", "character", "RANDOMIZED, NON_RANDOMIZED or NA",
  "ctgov", ctgov, "protocolSection.designModule.designInfo.interventionModel", "Interventional Study Model", "design_model", "character", "PARALLEL, CROSSOVER, FACTORIAL, ...",
  "ctgov", ctgov, "protocolSection.designModule.designInfo.observationalModel", "Observational Study Model", "design_model_observational", "character", NA,
  "ctgov", ctgov, "protocolSection.designModule.designInfo.maskingInfo.masking", "Masking", "blinding", "character", "NONE, SINGLE, DOUBLE, TRIPLE or QUADRUPLE",
  "ctgov", ctgov, "protocolSection.designModule.designInfo.maskingInfo.whoMasked[]", "Masking roles", "blinding_who", "character", NA,
  "ctgov", ctgov, "protocolSection.designModule.enrollmentInfo.count", "Enrollment", "sample_size", "integer", "the planned number while sample_size_type is ESTIMATED, the number enrolled once it is ACTUAL",
  "ctgov", ctgov, "protocolSection.designModule.enrollmentInfo.type", "Enrollment type", "sample_size_type", "character", "ESTIMATED (earlier: Anticipated) or ACTUAL",
  "ctgov", ctgov, NA, "(no item)", "sample_size_rationale", "character", "no item; may be in the protocol or statistical analysis plan",
  "ctgov", ctgov, "protocolSection.armsInterventionsModule.armGroups[].label", "Arm Title", "arms", "character", NA,
  "ctgov", ctgov, "protocolSection.armsInterventionsModule.interventions[].name", "Intervention Name", "interventions", "character", NA,
  "ctgov", ctgov, "protocolSection.armsInterventionsModule.interventions[].type", "Intervention Type", "intervention_types", "character", NA,
  "ctgov", ctgov, "protocolSection.outcomesModule.primaryOutcomes[].measure", "Primary Outcome Measure: Title", "primary_outcomes", "character", "one line per outcome",
  "ctgov", ctgov, "protocolSection.outcomesModule.primaryOutcomes[].timeFrame", "Primary Outcome Measure: Time Frame", "primary_outcomes_time_frame", "character", "one line per outcome; a time frame left empty gives no line",
  "ctgov", ctgov, "protocolSection.outcomesModule.primaryOutcomes[].description", "Primary Outcome Measure: Description", "primary_outcomes_description", "character", "one line per outcome; a description left empty gives no line",
  "ctgov", ctgov, "protocolSection.outcomesModule.secondaryOutcomes[].measure", "Secondary Outcome Measure: Title", "secondary_outcomes", "character", "one line per outcome",
  "ctgov", ctgov, "protocolSection.outcomesModule.secondaryOutcomes[].timeFrame", "Secondary Outcome Measure: Time Frame", "secondary_outcomes_time_frame", "character", NA,
  "ctgov", ctgov, "protocolSection.outcomesModule.otherOutcomes[].measure", "Other Pre-specified Outcome Measures", "other_outcomes", "character", NA,
  "ctgov", ctgov, "protocolSection.eligibilityModule.eligibilityCriteria", "Eligibility Criteria", "eligibility_criteria", "character", "the inclusion and exclusion criteria for participants (not for data)",
  "ctgov", ctgov, "protocolSection.eligibilityModule.sex", "Sex", "eligibility_sex", "character", NA,
  "ctgov", ctgov, "protocolSection.eligibilityModule.minimumAge", "Minimum Age", "eligibility_minimum_age", "character", NA,
  "ctgov", ctgov, "protocolSection.eligibilityModule.maximumAge", "Maximum Age", "eligibility_maximum_age", "character", NA,
  "ctgov", ctgov, "protocolSection.eligibilityModule.healthyVolunteers", "Accepts Healthy Volunteers", "eligibility_healthy_volunteers", "logical", NA,
  "ctgov", ctgov, NA, "(no item)", "statistical_tests", "character", "no item; the analysis plan is in the protocol or statistical analysis plan, when uploaded (documents)",
  "ctgov", ctgov, "documentSection.largeDocumentModule.largeDocs[].label", "Document Upload", "documents", "character", "uploaded protocol, statistical analysis plan or consent form",
  "ctgov", ctgov, "protocolSection.ipdSharingStatementModule.ipdSharing", "Plan to Share IPD", "data_sharing", "character", "YES, NO or UNDECIDED",
  "ctgov", ctgov, "protocolSection.ipdSharingStatementModule.description", "IPD Sharing Plan Description", "data_sharing_description", "character", NA,
  "ctgov", ctgov, NA, "Human Subjects Review", "ethics_approval", "character", "entered in the registration, but not made public",
  "ctgov", ctgov, "hasResults", "(results posted)", "has_results", "logical", NA
)

# checks
stopifnot(!anyDuplicated(paste(fields$registry, fields$format, fields$field)))
stopifnot(all(fields$type %in% c("character", "integer", "logical")))
reg <- utils::read.delim("inst/extdata/prereg_registries.tsv", na.strings = "")
stopifnot(all(fields$registry %in% reg$registry))

out <- "inst/extdata/prereg_registry_fields.tsv"
utils::write.table(fields, out, sep = "\t", quote = FALSE, row.names = FALSE, na = "", fileEncoding = "UTF-8")
message(sprintf("%d items of %d registr%s", nrow(fields), length(unique(fields$registry)),
                ifelse(length(unique(fields$registry)) == 1, "y", "ies")))
