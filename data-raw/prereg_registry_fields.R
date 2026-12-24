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

# PROSPERO: the record as its public page reads it from PROSPERO's API
# (https://www.crd.york.ac.uk/PROSPERO/api/view/{id}/0/0), used with CRD's
# consent for good-faith use. Every record, also those registered from 2011,
# is in one template; a section's path is its TemplateSection, and a path
# starting with "record." is an item of the record itself. Each section holds
# the text of every version, so prospero_info() also gives what was
# registered first.
prospero <- "PROSPERO record (2025-)"

fields_prospero <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "prospero", prospero, "TemplateTitle", "Review title", "title", "character", NA,
  "prospero", prospero, "record.TemplateVariantCaption", "Review type", "study_type", "character", "systematic review of interventions, of diagnostic accuracy, ...",
  "prospero", prospero, "TemplateReviewQuestion", "Review objectives", "research_questions", "character", NA,
  "prospero", prospero, "TemplateKeywords", "Keywords", "keywords", "character", NA,
  "prospero", prospero, "TemplateSearches", "Searches", "searches", "character", "the sources searched and the dates",
  "prospero", prospero, "TemplateStudyDesign", "Study design", "eligibility_study_designs", "character", "the designs of the studies included",
  "prospero", prospero, "TemplateCondition", "Condition or domain being studied", "conditions", "character", NA,
  "prospero", prospero, "TemplatePopulation", "Population", "eligibility_population", "character", NA,
  "prospero", prospero, "TemplateIntervention", "Intervention(s) or exposure(s)", "interventions", "character", NA,
  "prospero", prospero, "TemplateComparator", "Comparator(s) or control(s)", "comparators", "character", NA,
  "prospero", prospero, "TemplateContext", "Context", "eligibility_context", "character", NA,
  "prospero", prospero, "TemplateOutcomesMain", "Main outcomes", "primary_outcomes", "character", NA,
  "prospero", prospero, "TemplateOutcomesAdditional", "Additional outcomes", "secondary_outcomes", "character", NA,
  "prospero", prospero, "TemplateDataExtractionLegacy", "Data extraction (selection and coding)", "data_extraction", "character", NA,
  "prospero", prospero, "TemplateRiskOfBiasLegacy", "Risk of bias (quality) assessment", "risk_of_bias", "character", NA,
  "prospero", prospero, "TemplateDataSynthesisLegacy", "Strategy for data synthesis", "statistical_tests", "character", "the planned synthesis (meta-analysis model, heterogeneity, ...)",
  "prospero", prospero, "TemplateSubgroups", "Analysis of subgroups or subsets", "subgroup_analyses", "character", NA,
  "prospero", prospero, "TemplateFunding", "Funding source", "funding", "character", NA,
  "prospero", prospero, "TemplateConflict", "Review conflict of interest", "conflicts_of_interest", "character", NA,
  "prospero", prospero, "TemplateCountry", "Country", "country", "character", NA,
  "prospero", prospero, "TemplateReviewTimeline", "Review timeline", "review_timeline", "character", "\"Start date: 02 May 2016. End date: 31 August 2018\"; read into date_start and date_end",
  "prospero", prospero, "TemplateFirstSubmitted", "Date of first submission to PROSPERO", "date_registered", "character", "read as a date (2018-02-12); in some older records it is later than the date of registration, or not shown (\"The record has not been submitted\"), or before PROSPERO opened (01 January 1900); the date of registration is then taken",
  "prospero", prospero, "TemplateFirstPublished", "Date of registration in PROSPERO", "date_first_posted", "character", "read as a date (2018-02-14)",
  "prospero", prospero, "TemplateReviewStage", "Stage of the review at this submission", "review_stage", "character", "which stages had started or were completed when the version was submitted",
  "prospero", prospero, "TemplateReviewPublication", "Publication of review results", "review_publication", "character", NA,
  "prospero", prospero, "TemplateRevisionNote", "Revision note", "revision_note", "character", "why the record was changed",
  "prospero", prospero, "TemplateOtherRegDetails", "Other registration details", "other_registration", "character", NA,
  "prospero", prospero, "TemplateMeSH", "Medical Subject Headings", "mesh", "character", NA,
  "prospero", prospero, "TemplateReviewTeam", "Review team members", "review_team", "character", "one line per member, with affiliation",
  "prospero", prospero, "TemplateNamedContact", "Named contact", "contact", "character", "name, affiliation and e-mail address of the review's contact",
  "prospero", prospero, NA, "(no item)", "sample_size", "character", "no item; the number of studies is not planned"
)
fields <- rbind(fields, fields_prospero)

# ISRCTN: the API's "default" XML (https://www.isrctn.com/api/), one request
# for up to 40 trials. A path is an XPath from a trial's fullTrial element,
# without namespaces; "a | b" reads both (the structured outcomes and design
# of the registration form of November 2025, and the free text before it).
# ISRCTN keeps a record's history in its text ("Current primary outcome
# measure as of 30/04/2024: ... Previous primary outcome measure: ..."):
# isrctn_info() gives the current text, and the first one as registered.
isrctn <- "ISRCTN API, default format (2022-)"

fields_isrctn <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "isrctn", isrctn, "trial/trialDescription/scientificTitle", "Scientific title", "title", "character", NA,
  "isrctn", isrctn, "trial/trialDescription/title", "Public title", "public_title", "character", NA,
  "isrctn", isrctn, "trial/trialDescription/acronym", "Acronym", "acronym", "character", NA,
  "isrctn", isrctn, "trial/externalRefs/eudraCTNumber | trial/externalRefs/clinicalTrialsGovNumber | trial/externalRefs/irasNumber | trial/externalRefs/protocolSerialNumber", "Secondary identifying numbers", "secondary_ids", "character", NA,
  "isrctn", isrctn, "sponsor/organisation", "Sponsor", "sponsor", "character", NA,
  "isrctn", isrctn, "funder/name", "Funder", "funding", "character", NA,
  "isrctn", isrctn, "trial/isrctn/@dateAssigned", "Date assigned", "date_registered", "character", "the date the ISRCTN was assigned",
  "isrctn", isrctn, "trial/participants/recruitmentStart", "Recruitment start date (Date of first enrolment)", "date_start", "character", "ISRCTN's start of the study for its \"prospectively registered\" label; the record has no other start date",
  "isrctn", isrctn, "trial/participants/recruitmentEnd", "Recruitment end date", "date_recruitment_end", "character", NA,
  "isrctn", isrctn, "trial/trialDesign/overallEndDate", "Overall study end date", "date_completion", "character", NA,
  "isrctn", isrctn, "trial/@lastUpdated", "(last edited)", "date_last_update", "character", NA,
  "isrctn", isrctn, "trial/@version", "(edit counter)", "record_version", "character", "rises with every edit; earlier versions are not kept apart",
  "isrctn", isrctn, "trial/trialDescription/plainEnglishSummary", "Plain English summary", "description", "character", NA,
  "isrctn", isrctn, "trial/trialDescription/studyHypothesis", "Study hypothesis / Study objectives", "research_questions", "character", "current text; the registered text is in research_questions_registered",
  "isrctn", isrctn, "trial/conditions/condition/description", "Condition", "conditions", "character", NA,
  "isrctn", isrctn, "trial/trialDesign/primaryStudyDesign", "Primary study design", "study_type", "character", "Interventional or Observational",
  "isrctn", isrctn, "trial/trialDesign/studyDesign", "Study design", "study_design_overview", "character", NA,
  "isrctn", isrctn, "trial/trialDesign/interventionalTrialDesign/allocation | trial/trialDesign/secondaryStudyDesign", "Allocation / Secondary study design", "randomization", "character", NA,
  "isrctn", isrctn, "trial/trialDesign/interventionalTrialDesign/masking", "Masking", "blinding", "character", "from the November 2025 form",
  "isrctn", isrctn, "trial/interventions/intervention/description", "Intervention", "interventions", "character", NA,
  "isrctn", isrctn, "trial/interventions/intervention/interventionType", "Intervention type", "intervention_types", "character", NA,
  "isrctn", isrctn, "trial/interventions/intervention/phase", "Phase", "phases", "character", NA,
  "isrctn", isrctn, "trial/trialDescription/primaryOutcome | trial/trialDescription/primaryOutcomes/outcomeMeasure/variable", "Primary outcome measure", "primary_outcomes", "character", "current text; the registered text is in primary_outcomes_registered",
  "isrctn", isrctn, "trial/trialDescription/primaryOutcomes/outcomeMeasure/timepoints", "Primary outcome: timepoint(s)", "primary_outcomes_time_frame", "character", "from the November 2025 form",
  "isrctn", isrctn, "trial/trialDescription/secondaryOutcome | trial/trialDescription/secondaryOutcomes/outcomeMeasure/variable", "Secondary outcome measures", "secondary_outcomes", "character", NA,
  "isrctn", isrctn, "trial/participants/inclusion", "Participant inclusion criteria", "eligibility_inclusion", "character", NA,
  "isrctn", isrctn, "trial/participants/exclusion", "Participant exclusion criteria", "eligibility_exclusion", "character", NA,
  "isrctn", isrctn, "trial/participants/gender", "Sex", "eligibility_sex", "character", NA,
  "isrctn", isrctn, "trial/participants/ageRange", "Age group", "eligibility_age", "character", NA,
  "isrctn", isrctn, "trial/participants/targetEnrolment", "Target number of participants", "sample_size", "integer", "the planned number: the first number of the text",
  "isrctn", isrctn, "trial/participants/targetEnrolment", "Target number of participants", "sample_size_text", "character", "the answer as written: sample_size, its first number, may be another number (#889)",
  "isrctn", isrctn, "trial/participants/totalFinalEnrolment", "Total final enrolment", "sample_size_actual", "integer", NA,
  "isrctn", isrctn, "trial/trialDescription/ethicsApproval | trial/trialDescription/ethicsCommittees/ethicsCommittee/committeeName", "Ethics approval", "ethics_approval", "character", "free text before 2022-23, the committees after",
  "isrctn", isrctn, "trial/miscellaneous/ipdSharingPlan", "IPD sharing plan", "data_sharing", "character", NA,
  "isrctn", isrctn, "trial/results/ipdSharingStatement", "IPD sharing statement", "data_sharing_description", "character", NA,
  "isrctn", isrctn, "trial/attachedFiles/attachedFile/name", "Attached files", "documents", "character", "such as the protocol",
  "isrctn", isrctn, "contact", "Contact", "contact", "character", "name, role and e-mail address of each public contact",
  "isrctn", isrctn, NA, "(no item)", "statistical_tests", "character", "no item; may be in an attached protocol"
)
fields <- rbind(fields, fields_isrctn)

# DRKS: the public page of a trial's current version
# (https://drks.de/search/en/trial/{id}), one request every 10 seconds, as
# DRKS's robots.txt asks. A path is an XPath on the page: dd("Label:") is the
# value after a label, sec("Heading") the text after a heading. DRKS keeps
# earlier versions (the page's "Version History"); they are not read.
drks <- "DRKS trial page (2023-)"
dd <- function(label) sprintf("//dt[normalize-space()='%s']/following-sibling::dd[1]", label)
sec <- function(heading) sprintf("//*[self::h3 or self::h4][normalize-space()='%s']/following::p[1]", heading)
card <- function(heading) sprintf("//h4[normalize-space()='%s']/ancestor::div[contains(concat(' ', @class, ' '), ' card ')][1]//dd[1]/div", heading)

fields_drks <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "drks", drks, dd("DRKS-ID:"), "DRKS-ID", "id", "character", NA,
  "drks", drks, "//h2[contains(@class, 'title-bold')]", "Title", "title", "character", NA,
  "drks", drks, sec("Acronym/abbreviation of the study"), "Acronym/abbreviation of the study", "acronym", "character", NA,
  "drks", drks, dd("Date of registration in DRKS:"), "Date of registration in DRKS", "date_registered", "character", NA,
  "drks", drks, dd("Last update in DRKS:"), "Last update in DRKS", "date_last_update", "character", NA,
  "drks", drks, dd("Registration type:"), "Registration type", "registration_type", "character", "DRKS's own label: Prospective or Retrospective",
  "drks", drks, dd("Actual study start date:"), "Actual study start date", "date_start", "character", "the planned start date when there is no actual one",
  "drks", drks, dd("Planned study start date:"), "Planned study start date", "date_start_planned", "character", NA,
  "drks", drks, dd("Actual Study Completion Date:"), "Actual Study Completion Date", "date_completion", "character", NA,
  "drks", drks, paste0("(", dd("Recruitment Status:"), ")[1]"), "Recruitment Status", "status", "character", NA,
  "drks", drks, sec("Brief summary in lay language"), "Brief summary in lay language", "description", "character", NA,
  "drks", drks, sec("Brief summary in scientific language"), "Brief summary in scientific language", "description_scientific", "character", NA,
  "drks", drks, "//dt[normalize-space()='Free text:' or starts-with(normalize-space(), 'ICD-10')]/following-sibling::dd[1]", "Health condition or problem studied (free text, ICD-10)", "conditions", "character", NA,
  "drks", drks, "//dt[starts-with(normalize-space(), 'Arm ')]/following-sibling::dd[1]", "Interventions, Observational Groups (Arm 1, Arm 2, ...)", "interventions", "character", NA,
  "drks", drks, dd("Primary outcome:"), "Primary outcome", "primary_outcomes", "character", NA,
  "drks", drks, dd("Secondary outcome:"), "Secondary outcome", "secondary_outcomes", "character", NA,
  "drks", drks, dd("Purpose:"), "Purpose", "purpose", "character", NA,
  "drks", drks, dd("Study type:"), "Study type", "study_type", "character", NA,
  "drks", drks, dd("Allocation:"), "Allocation", "randomization", "character", NA,
  "drks", drks, dd("Control:"), "Control", "control", "character", NA,
  "drks", drks, dd("Blinding:"), "Blinding", "blinding", "character", NA,
  "drks", drks, dd("Who is blinded:"), "Who is blinded", "blinding_who", "character", NA,
  "drks", drks, dd("Assignment:"), "Assignment", "assignment", "character", NA,
  "drks", drks, dd("Phase:"), "Phase", "phases", "character", NA,
  "drks", drks, dd("Target Sample Size:"), "Target Sample Size", "sample_size", "integer", "the planned number",
  "drks", drks, dd("Final Sample Size:"), "Final Sample Size", "sample_size_actual", "integer", NA,
  "drks", drks, dd("Sex:"), "Sex", "eligibility_sex", "character", NA,
  "drks", drks, dd("Minimum Age:"), "Minimum Age", "eligibility_minimum_age", "character", NA,
  "drks", drks, dd("Maximum Age:"), "Maximum Age", "eligibility_maximum_age", "character", NA,
  "drks", drks, dd("Additional Inclusion Criteria:"), "Additional Inclusion Criteria", "eligibility_inclusion", "character", NA,
  "drks", drks, sec("Exclusion Criteria"), "Exclusion Criteria", "eligibility_exclusion", "character", NA,
  "drks", drks, card("Primary Sponsor"), "Primary Sponsor", "sponsor", "character", NA,
  "drks", drks, card("Contact for Scientific Queries"), "Contact for Scientific Queries", "contact", "character", "name and address; DRKS shows no e-mail address, only a contact form",
  "drks", drks, dd("Vote of the Ethics Committee:"), "Vote of the Ethics Committee", "ethics_approval", "character", NA,
  "drks", drks, dd("EudraCT Number:") , "EudraCT Number", "secondary_ids", "character", NA,
  "drks", drks, dd("Do you plan to make participant-related data (IPD) available to other researchers in an anonymized form?:"), "IPD available to other researchers", "data_sharing", "character", NA,
  "drks", drks, dd("IPD Sharing Plan:"), "IPD Sharing Plan", "data_sharing_description", "character", NA,
  "drks", drks, dd("Study protocols:"), "Study protocols", "documents", "character", NA,
  "drks", drks, NA, "(no item)", "statistical_tests", "character", "no item; may be in a study protocol"
)
fields <- rbind(fields, fields_drks)

# EU Clinical Trials Register (EudraCT): the full text download of a search
# (https://www.clinicaltrialsregister.eu/ctr-search/rest/download/full),
# which gives the protocol of a trial once for each member state it was
# submitted to, with "code label: value" items; a path is the code and label
# of an item. The fields are read from the protocol submitted first; the
# register has no start date of the trial.
euctr <- "EudraCT protocol, full text download (2004-2023)"

fields_euctr <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "euctr", euctr, "A.2 EudraCT number", "A.2 EudraCT number", "id", "character", NA,
  "euctr", euctr, "A.3 Full title of the trial", "A.3 Full title of the trial", "title", "character", NA,
  "euctr", euctr, "A.3.1 Title of the trial for lay people, in easily understood, i.e. non-technical, language", "A.3.1 Title for lay people", "public_title", "character", NA,
  "euctr", euctr, "A.3.2 Name or abbreviated title of the trial where available", "A.3.2 Abbreviated title", "acronym", "character", NA,
  "euctr", euctr, "A.4.1 Sponsor's protocol code number", "A.4.1 Sponsor's protocol code number", "secondary_ids", "character", NA,
  "euctr", euctr, "B.1.1 Name of Sponsor", "B.1.1 Name of Sponsor", "sponsor", "character", NA,
  "euctr", euctr, "B.4.1 Name of organisation providing support", "B.4.1 Source of monetary or material support", "funding", "character", NA,
  "euctr", euctr, "Date on which this record was first entered in the EudraCT database", "Date on which this record was first entered in the EudraCT database", "date_registered", "character", "the earliest of the member states",
  "euctr", euctr, "Trial Status", "Trial Status", "status", "character", NA,
  "euctr", euctr, "P. Date of the global end of the trial", "P. Date of the global end of the trial", "date_completion", "character", NA,
  "euctr", euctr, "E.1.1 Medical condition(s) being investigated", "E.1.1 Medical condition(s) being investigated", "conditions", "character", NA,
  "euctr", euctr, "E.2.1 Main objective of the trial", "E.2.1 Main objective of the trial", "research_questions", "character", NA,
  "euctr", euctr, "E.2.2 Secondary objectives of the trial", "E.2.2 Secondary objectives of the trial", "research_questions_secondary", "character", NA,
  "euctr", euctr, "E.3 Principal inclusion criteria", "E.3 Principal inclusion criteria", "eligibility_inclusion", "character", NA,
  "euctr", euctr, "E.4 Principal exclusion criteria", "E.4 Principal exclusion criteria", "eligibility_exclusion", "character", NA,
  "euctr", euctr, "E.5.1 Primary end point(s)", "E.5.1 Primary end point(s)", "primary_outcomes", "character", NA,
  "euctr", euctr, "E.5.1.1 Timepoint(s) of evaluation of this end point", "E.5.1.1 Timepoint(s) of evaluation of this end point", "primary_outcomes_time_frame", "character", NA,
  "euctr", euctr, "E.5.2 Secondary end point(s)", "E.5.2 Secondary end point(s)", "secondary_outcomes", "character", NA,
  "euctr", euctr, "E.8.1.1 Randomised", "E.8.1.1 Randomised", "randomization", "character", "Yes or No",
  "euctr", euctr, "E.8.1.2 Open", "E.8.1.2 Open", "blinding_open", "character", NA,
  "euctr", euctr, "E.8.1.3 Single blind", "E.8.1.3 Single blind", "blinding_single", "character", NA,
  "euctr", euctr, "E.8.1.4 Double blind", "E.8.1.4 Double blind", "blinding_double", "character", NA,
  "euctr", euctr, "E.8.2.2 Placebo", "E.8.2.2 Placebo", "placebo", "character", NA,
  "euctr", euctr, "E.7.1 Human pharmacology (Phase I) | E.7.2 Therapeutic exploratory (Phase II) | E.7.3 Therapeutic confirmatory (Phase III) | E.7.4 Therapeutic use (Phase IV)", "E.7 Trial type and phase", "phases", "character", "the phases answered Yes",
  "euctr", euctr, "D.3.1 Product name", "D.3.1 Product name", "interventions", "character", "the investigational medicinal products",
  "euctr", euctr, "F.4.2.2 In the whole clinical trial | F.4.2.1 In the EEA | F.4.1 In the member state", "F.4 Planned number of subjects to be included", "sample_size", "integer", "in the whole trial, else in the EEA, else in the member state",
  "euctr", euctr, "N. Ethics Committee Opinion of the trial application", "N. Ethics Committee Opinion", "ethics_approval", "character", NA,
  "euctr", euctr, "B.5.6 E-mail", "B.5 Contact point designated by the sponsor", "contact", "character", "organisation, contact point and e-mail address",
  "euctr", euctr, NA, "(no item)", "date_start", "character", "no item; the register gives the dates of the authorities' decisions, not the start of the trial",
  "euctr", euctr, NA, "(no item)", "statistical_tests", "character", "no item"
)
fields <- rbind(fields, fields_euctr)

# CTIS, the EU's Clinical Trials Information System (trials under the
# Clinical Trials Regulation, from 2023): its public API
# (https://euclinicaltrials.eu/ctis-public-api/retrieve/{EU CT number}), one
# request per trial. A path is a path in the JSON, as for ClinicalTrials.gov.
# For a trial moved from EudraCT ("transitioned"), the first submission to
# CTIS is the date of the move, not of the registration. CTIS publishes the
# objectives and end points of a phase I trial only 30 months after it ends.
ctis <- "CTIS public API (2023-)"
p1 <- "authorizedApplication.authorizedPartI."
ti <- paste0(p1, "trialDetails.trialInformation.")

fields_ctis <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "ctis", ctis, "ctNumber", "EU CT number", "id", "character", NA,
  "ctis", ctis, paste0(p1, "trialDetails.clinicalTrialIdentifiers.fullTitle"), "Full title", "title", "character", NA,
  "ctis", ctis, paste0(p1, "trialDetails.clinicalTrialIdentifiers.publicTitle"), "Public title", "public_title", "character", NA,
  "ctis", ctis, paste0(p1, "trialDetails.clinicalTrialIdentifiers.shortTitle"), "Short title / acronym", "acronym", "character", NA,
  "ctis", ctis, "authorizedApplication.eudraCt.eudraCtCode", "EudraCT number", "eudract_number", "character", "for a trial moved from EudraCT",
  "ctis", ctis, paste0(p1, "trialDetails.clinicalTrialIdentifiers.secondaryIdentifyingNumbers.nctNumber.number"), "NCT number", "secondary_ids", "character", NA,
  "ctis", ctis, paste0(p1, "sponsors[].organisation.name"), "Sponsor", "sponsor", "character", NA,
  "ctis", ctis, "authorizedApplication.applicationInfo[].submissionDate", "Submission date (initial application)", "date_registered", "character", "the first submission; for a trial moved from EudraCT, the date of the move",
  "ctis", ctis, "startDateEU", "Start of the trial in the EU/EEA", "date_start", "character", NA,
  "ctis", ctis, paste0(ti, "trialDuration.estimatedRecruitmentStartDate"), "Estimated recruitment start date", "date_start_planned", "character", NA,
  "ctis", ctis, "endDateEU", "End of the trial in the EU/EEA", "date_completion", "character", NA,
  "ctis", ctis, "decisionDate", "Decision date", "date_authorised", "character", NA,
  "ctis", ctis, "ctStatus", "Overall trial status", "status", "character", NA,
  "ctis", ctis, paste0(ti, "medicalCondition.partIMedicalConditions[].medicalCondition"), "Medical condition(s)", "conditions", "character", NA,
  "ctis", ctis, paste0(ti, "trialObjective.mainObjective"), "Main objective", "research_questions", "character", "not public for a phase I trial until 30 months after its end",
  "ctis", ctis, paste0(ti, "trialObjective.secondaryObjectives[].secondaryObjective"), "Secondary objectives", "research_questions_secondary", "character", NA,
  "ctis", ctis, paste0(ti, "eligibilityCriteria.principalInclusionCriteria[].principalInclusionCriteria"), "Principal inclusion criteria", "eligibility_inclusion", "character", NA,
  "ctis", ctis, paste0(ti, "eligibilityCriteria.principalExclusionCriteria[].principalExclusionCriteria"), "Principal exclusion criteria", "eligibility_exclusion", "character", NA,
  "ctis", ctis, paste0(ti, "endPoint.primaryEndPoints[].endPoint"), "Primary end points", "primary_outcomes", "character", "not public for a phase I trial until 30 months after its end",
  "ctis", ctis, paste0(ti, "endPoint.secondaryEndPoints[].endPoint"), "Secondary end points", "secondary_outcomes", "character", NA,
  "ctis", ctis, paste0(ti, "trialCategory.justificationForTrialCategory"), "Trial category (justification)", "study_design_overview", "character", NA,
  "ctis", ctis, paste0(p1, "products[].productName"), "Investigational medicinal products", "interventions", "character", NA,
  "ctis", ctis, "authorizedApplication.authorizedPartsII[].recruitmentSubjectCount", "Number of subjects (per member state)", "sample_size", "integer", "the sum over the member states",
  "ctis", ctis, paste0(ti, "individualParticipantData.planDescription"), "Plan to share individual participant data", "data_sharing_description", "character", NA,
  "ctis", ctis, "documents[].title", "Documents", "documents", "character", "such as the protocol",
  "ctis", ctis, paste0(p1, "sponsors[].scientificContacts[].functionalName"), "Scientific contact", "contact", "character", "name and, when public, e-mail address",
  "ctis", ctis, NA, "(no item)", "statistical_tests", "character", "no item; may be in the protocol"
)
fields <- rbind(fields, fields_ctis)

# The AEA RCT Registry: the public page of a trial's current version
# (https://www.socialscienceregistry.org/trials/{number}). A path is an XPath
# on the page; lab("Label") is the value after a label (the first, where the
# page repeats a label for a paper). The registry keeps earlier versions
# (the page's history); they are not read.
aea <- "AEA RCT Registry trial page (2013-)"
lab <- function(label, first = FALSE) {
  x <- sprintf("//div[@class='field-label'][normalize-space()='%s']/following-sibling::div[@class='field'][1]", label)
  if (first) paste0("(", x, ")[1]") else x
}

fields_aea <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "aea", aea, lab("RCT ID"), "RCT ID", "id", "character", NA,
  "aea", aea, lab("Title", TRUE), "Title", "title", "character", NA,
  "aea", aea, lab("Initial registration date"), "Initial registration date", "date_registered", "character", "when the registration was submitted",
  "aea", aea, lab("First published"), "First published", "date_first_posted", "character", NA,
  "aea", aea, lab("Start date"), "Start date", "date_start", "character", "the start of the trial",
  "aea", aea, lab("End date"), "End date", "date_completion", "character", NA,
  "aea", aea, lab("Intervention Start Date"), "Intervention Start Date", "date_intervention_start", "character", NA,
  "aea", aea, lab("Status"), "Status", "status", "character", NA,
  "aea", aea, lab("Country"), "Country", "countries", "character", NA,
  "aea", aea, lab("Keywords"), "Keywords", "conditions", "character", "the topic",
  "aea", aea, lab("Secondary IDs"), "Secondary IDs", "secondary_ids", "character", NA,
  "aea", aea, lab("Abstract", TRUE), "Abstract", "description", "character", NA,
  "aea", aea, lab("Intervention(s)"), "Intervention(s)", "interventions", "character", NA,
  "aea", aea, lab("Primary Outcomes (end points)"), "Primary Outcomes (end points)", "primary_outcomes", "character", NA,
  "aea", aea, lab("Primary Outcomes (explanation)"), "Primary Outcomes (explanation)", "primary_outcomes_description", "character", NA,
  "aea", aea, lab("Secondary Outcomes (end points)"), "Secondary Outcomes (end points)", "secondary_outcomes", "character", NA,
  "aea", aea, lab("Experimental Design"), "Experimental Design", "study_design_overview", "character", NA,
  "aea", aea, lab("Randomization Method"), "Randomization Method", "randomization", "character", NA,
  "aea", aea, lab("Randomization Unit"), "Randomization Unit", "randomization_unit", "character", NA,
  "aea", aea, lab("Was the treatment clustered?"), "Was the treatment clustered?", "clustered", "character", NA,
  "aea", aea, lab("Sample size: planned number of observations"), "Sample size: planned number of observations", "sample_size", "integer", "the planned number: the first number of the text",
  "aea", aea, lab("Sample size: planned number of observations"), "Sample size: planned number of observations", "sample_size_text", "character", "the answer as written: sample_size, its first number, may be another number (#889)",
  "aea", aea, lab("Sample size (or number of clusters) by treatment arms"), "Sample size by treatment arms", "sample_size_arms", "character", NA,
  "aea", aea, "//div[@class='field-label'][starts-with(normalize-space(), 'Minimum detectable effect size')]/following-sibling::div[@class='field'][1]", "Minimum detectable effect size for main outcomes", "power_analysis", "character", NA,
  "aea", aea, lab("Final Sample Size: Total Number of Observations"), "Final Sample Size: Total Number of Observations", "sample_size_actual", "integer", NA,
  "aea", aea, lab("IRB Name"), "IRB Name", "ethics_approval", "character", "each IRB",
  "aea", aea, "//div[@id='analysis_plan']/div[@class='accordion-inner']", "Analysis Plan", "statistical_tests", "character", "the pre-analysis plan's documents, when they are public",
  "aea", aea, lab("Is public data available?"), "Is public data available?", "data_sharing", "character", NA,
  "aea", aea, lab("Public Data URL"), "Public Data URL", "data_sharing_description", "character", NA,
  "aea", aea, "//h3[normalize-space()='Primary Investigator']/following::div[@class='field'][position() <= 2]", "Primary Investigator (name, affiliation)", "contact", "character", "the registry shows no e-mail address"
)
fields <- rbind(fields, fields_aea)

# PreclinicalTrials.eu: its API gives all published protocols in one
# request (https://preclinicaltrials.eu/api/protocols), each with its
# revisions (the old and new value of each item changed). A path is the key
# of an item of a protocol's details; "record." is an item of the protocol
# itself.
pcte <- "PreclinicalTrials.eu API (2018-)"

fields_pcte <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "pcte", pcte, "record.pct_id", "PCT ID", "id", "character", NA,
  "pcte", pcte, "title", "Title", "title", "character", NA,
  "pcte", pcte, "short_title", "Short title", "acronym", "character", NA,
  "pcte", pcte, "record.registration_date", "Registration date", "date_registered", "character", NA,
  "pcte", pcte, "start_date", "Start date", "date_start", "character", "current; the registered one is in date_start_registered",
  "pcte", pcte, "end_date", "End date", "date_completion", "character", NA,
  "pcte", pcte, "study_status", "Study status", "status", "character", NA,
  "pcte", pcte, "study_stage", "Study stage", "study_stage", "character", NA,
  "pcte", pcte, "research_field", "Research field", "conditions", "character", NA,
  "pcte", pcte, "hypothesis", "Hypothesis", "research_questions", "character", "current; the registered text is in research_questions_registered",
  "pcte", pcte, "species", "Species", "species", "character", NA,
  "pcte", pcte, "strain", "Strain", "strain", "character", NA,
  "pcte", pcte, "sex", "Sex", "eligibility_sex", "character", NA,
  "pcte", pcte, "intervention_type", "Intervention type", "intervention_types", "character", NA,
  "pcte", pcte, "study_arms", "Study arms (type, number, intervention)", "interventions", "character", NA,
  "pcte", pcte, "placebo_controlled", "Placebo controlled", "placebo", "character", NA,
  "pcte", pcte, "primary_readout_parameter", "Primary readout parameter", "primary_outcomes", "character", "current; the registered text is in primary_outcomes_registered",
  "pcte", pcte, "secondary_readout_parameter", "Secondary readout parameter", "secondary_outcomes", "character", NA,
  "pcte", pcte, "experimental_design", "Experimental design", "study_design_overview", "character", NA,
  "pcte", pcte, "sample_size_calculation_details", "Sample size calculation", "power_analysis", "character", NA,
  "pcte", pcte, "sum_of_animals", "Sum of animals", "sample_size", "integer", "the first number of the text",
  "pcte", pcte, "sum_of_animals", "Sum of animals", "sample_size_text", "character", "the answer as written: sample_size, its first number, may be another number (#889)",
  "pcte", pcte, "randomisation", "Randomisation", "randomization", "character", NA,
  "pcte", pcte, "randomisation_method_used", "Randomisation method", "randomization_method", "character", NA,
  "pcte", pcte, "investigators_blinded_intervention", "Investigators blinded (intervention)", "blinding", "character", NA,
  "pcte", pcte, "investigators_blinded_assessment", "Investigators blinded (assessment)", "blinding_assessment", "character", NA,
  "pcte", pcte, "original_animal_ethics_committee_application", "Animal ethics committee application", "ethics_approval", "character", NA,
  "pcte", pcte, "study_centre", "Study centre", "sponsor", "character", NA,
  "pcte", pcte, "financial_support", "Financial support", "funding", "character", NA,
  "pcte", pcte, "link_to_data", "Link to data", "data_sharing_description", "character", NA,
  "pcte", pcte, "link_to_publication", "Link to publication", "documents", "character", NA,
  "pcte", pcte, NA, "(no item)", "contact", "character", "no public item",
  "pcte", pcte, NA, "(no item)", "statistical_tests", "character", "no item; the experimental design may name the analysis"
)
fields <- rbind(fields, fields_pcte)

# Animal Study Registry: the DataCite metadata of a registration's DOI
# (https://api.datacite.org/dois), many in one request. A path is a path in
# a DOI's attributes. The registration itself is a PDF on the registry's
# site, which is not read.
asr <- "DataCite metadata of Animal Study Registry DOIs"

fields_asr <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "asr", asr, "doi", "DOI", "id", "character", NA,
  "asr", asr, "titles[].title", "Title", "title", "character", NA,
  "asr", asr, "descriptions[].description", "Abstract", "description", "character", NA,
  "asr", asr, "subjects[].subject", "Keywords", "conditions", "character", NA,
  "asr", asr, "publicationYear", "Publication year", "year_registered", "character", NA,
  "asr", asr, "version", "Version", "record_version", "character", NA,
  "asr", asr, "creators[].familyName", "Creator", "contact", "character", "the creator's name and organisation",
  "asr", asr, "dates[].date", "Created", "date_registered", "character", "the date the DOI's record was created",
  "asr", asr, NA, "(no item)", "primary_outcomes", "character", "in the registration's PDF, not in the metadata",
  "asr", asr, NA, "(no item)", "date_start", "character", "in the registration's PDF, not in the metadata"
)
fields <- rbind(fields, fields_asr)

# INPLASY: the protocol's PDF, linked from the record's page
# (https://inplasy.com/inplasy-{year}-{month}-{number}/). A path is the
# label of a section of the protocol ("Main outcome(s)"); the text is read
# with pdftools.
inplasy <- "INPLASY protocol PDF (2020-)"

fields_inplasy <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "inplasy", inplasy, "title", "Title", "title", "character", "the record page's heading",
  "inplasy", inplasy, "Received", "Received", "date_registered", "character", "the date the protocol was submitted",
  "inplasy", inplasy, "Published", "Published", "date_first_posted", "character", NA,
  "inplasy", inplasy, "Review question / Objective", "Review question / Objective", "research_questions", "character", NA,
  "inplasy", inplasy, "Rationale", "Rationale", "rationale", "character", NA,
  "inplasy", inplasy, "Condition being studied", "Condition being studied", "conditions", "character", NA,
  "inplasy", inplasy, "Participant or population", "Participant or population", "eligibility_population", "character", NA,
  "inplasy", inplasy, "Intervention", "Intervention", "interventions", "character", NA,
  "inplasy", inplasy, "Comparator", "Comparator", "comparators", "character", NA,
  "inplasy", inplasy, "Study designs to be included", "Study designs to be included", "study_type", "character", NA,
  "inplasy", inplasy, "Eligibility criteria", "Eligibility criteria", "eligibility_criteria", "character", NA,
  "inplasy", inplasy, "Information sources | Search strategy", "Information sources", "searches", "character", NA,
  "inplasy", inplasy, "Main outcome(s)", "Main outcome(s)", "primary_outcomes", "character", NA,
  "inplasy", inplasy, "Additional outcome(s)", "Additional outcome(s)", "secondary_outcomes", "character", NA,
  "inplasy", inplasy, "Data management", "Data management", "data_management", "character", NA,
  "inplasy", inplasy, "Quality assessment / Risk of bias analysis", "Quality assessment / Risk of bias analysis", "risk_of_bias", "character", NA,
  "inplasy", inplasy, "Strategy of data synthesis", "Strategy of data synthesis", "statistical_tests", "character", NA,
  "inplasy", inplasy, "Subgroup analysis", "Subgroup analysis", "subgroup_analyses", "character", NA,
  "inplasy", inplasy, "Sensitivity analysis | Sensibility analysis", "Sensitivity analysis", "sensitivity_analyses", "character", NA,
  "inplasy", inplasy, "Language restriction | Language", "Language restriction", "language_restriction", "character", NA,
  "inplasy", inplasy, "Country(ies) involved", "Country(ies) involved", "countries", "character", NA,
  "inplasy", inplasy, "Keywords", "Keywords", "keywords", "character", NA,
  "inplasy", inplasy, "Dissemination plans", "Dissemination plans", "dissemination", "character", NA,
  "inplasy", inplasy, "Review Stage at time of this submission", "Review Stage at time of this submission", "review_stage", "character", NA,
  "inplasy", inplasy, "Support", "Support", "funding", "character", NA,
  "inplasy", inplasy, "Conflicts of interest | Con icts of interest", "Conflicts of interest", "conflicts_of_interest", "character", NA,
  "inplasy", inplasy, "Corresponding author", "Corresponding author", "contact", "character", "name and e-mail address",
  "inplasy", inplasy, NA, "(no item)", "date_start", "character", "no item; review_stage says how far the review was"
)
fields <- rbind(fields, fields_inplasy)

# WHO ICTRP: the trials of the registries in the WHO network, in the 24
# items of the WHO Trial Registration Data Set, as the search portal's XML
# export gives them (read from a snapshot made by data-raw/ictrp_snapshot.R;
# https://trialsearch.who.int/). A path is the name of an element of a
# <Trial>.
ictrp <- "WHO ICTRP XML export (Trial Registration Data Set)"

fields_ictrp <- tibble::tribble(
  ~registry, ~format, ~path, ~label, ~field, ~type, ~notes,
  "ictrp", ictrp, "TrialID", "Main ID", "id", "character", "the id in ICTRP's form (JPRN-UMIN000012345)",
  "ictrp", ictrp, "Source_Register", "Source register", "source_register", "character", NA,
  "ictrp", ictrp, "web_address", "Web address", "registry_url", "character", "the record on the registry's own site",
  "ictrp", ictrp, "Public_title", "Public title", "title", "character", NA,
  "ictrp", ictrp, "Scientific_title", "Scientific title", "scientific_title", "character", NA,
  "ictrp", ictrp, "Acronym", "Acronym", "acronym", "character", NA,
  "ictrp", ictrp, "Date_registration3", "Date of registration", "date_registered", "character", "yyyymmdd; Date_registration in the registry's own form",
  "ictrp", ictrp, "Date_enrollement", "Date of first enrolment", "date_start", "character", "in the registry's own form (five forms of date)",
  "ictrp", ictrp, "Prospective_registration", "Prospective registration", "prospective_who", "character", "WHO's own judgement (Yes/No)",
  "ictrp", ictrp, "Recruitment_Status", "Recruitment status", "status", "character", NA,
  "ictrp", ictrp, "Primary_sponsor", "Primary sponsor", "sponsor", "character", NA,
  "ictrp", ictrp, "Source_Support", "Source(s) of monetary support", "funding", "character", NA,
  "ictrp", ictrp, "Secondary_ID", "Secondary ID(s)", "secondary_ids", "character", "ids of the same trial in other registries",
  "ictrp", ictrp, "Target_size", "Target sample size", "sample_size", "integer", "the first number",
  "ictrp", ictrp, "Target_size", "Target sample size", "sample_size_text", "character", "the answer as written: sample_size, its first number, may be another number (#889)",
  "ictrp", ictrp, "Study_type", "Study type", "study_type", "character", NA,
  "ictrp", ictrp, "Study_design", "Study design", "design", "character", NA,
  "ictrp", ictrp, "Phase", "Phase", "phase", "character", NA,
  "ictrp", ictrp, "Countries", "Countries of recruitment", "countries", "character", NA,
  "ictrp", ictrp, "Condition", "Health condition(s) or problem(s) studied", "conditions", "character", NA,
  "ictrp", ictrp, "Intervention", "Intervention(s)", "interventions", "character", NA,
  "ictrp", ictrp, "Inclusion_Criteria", "Inclusion criteria", "eligibility_criteria", "character", NA,
  "ictrp", ictrp, "Exclusion_Criteria", "Exclusion criteria", "exclusion_criteria", "character", NA,
  "ictrp", ictrp, "Primary_outcome", "Primary outcome(s)", "primary_outcomes", "character", NA,
  "ictrp", ictrp, "Secondary_outcome", "Key secondary outcomes", "secondary_outcomes", "character", NA,
  "ictrp", ictrp, "Contact_Firstname", "Contact for scientific queries", "contact", "character", "first and last name, affiliation, e-mail",
  "ictrp", ictrp, "Ethics_review_status", "Ethics review", "ethics_approval", "character", NA,
  "ictrp", ictrp, "Ethics_review_approval_date", "Ethics approval date", "ethics_approval_date", "character", NA,
  "ictrp", ictrp, "Last_Refreshed_on", "Last refreshed on", "date_last_update", "character", "when ICTRP last read the registry's record",
  "ictrp", ictrp, "Export_date", "Export date", "date_processed", "character", "when the snapshot was exported (WHO's terms ask to show it)",
  "ictrp", ictrp, NA, "(no item)", "changed_since_registration", "character", "ICTRP gives the current version only"
)
fields <- rbind(fields, fields_ictrp)

# checks
stopifnot(!anyDuplicated(paste(fields$registry, fields$format, fields$field)))
stopifnot(all(fields$type %in% c("character", "integer", "logical")))
reg <- utils::read.delim("inst/extdata/prereg_registries.tsv", na.strings = "")
stopifnot(all(fields$registry %in% c(reg$registry, reg$read_via)))

out <- "inst/extdata/prereg_registry_fields.tsv"
utils::write.table(fields, out, sep = "\t", quote = FALSE, row.names = FALSE, na = "", fileEncoding = "UTF-8")
message(sprintf("%d items of %d registr%s", nrow(fields), length(unique(fields$registry)),
                ifelse(length(unique(fields$registry)) == 1, "y", "ies")))
