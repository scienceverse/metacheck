# ro-crate-metadata.json as FAIR_repo() and repo_file_metadata() both write
# it: one RO-Crate (version 1.3), built in layers.
#
# * The inventory, always: every file with its path, size, format, SHA-256
#   hash and kind of file, and for a data table its number of rows and its
#   variables, named with DDI-Lifecycle terms (.rocrate_variables()).
# * The paper, when one is given: its title, abstract and keywords, the paper
#   itself as the citation, its authors with their CRediT roles, the contact,
#   the funding (.rocrate_paper()), and the works the paper cites
#   (.rocrate_references()). Without a paper the authors are "unknown".
# * How the study was run, always: the study design and when and how the data
#   were collected and processed (.rocrate_study()). metacheck can rarely
#   find these, so they mostly say "unknown", for the authors to fill in.
#
# FAIR_repo() adds what its own checks and its new layout give: the software
# the code needs, which files each script reads and writes, the studies, and
# the files left out of the copy. repo_file_metadata() adds what a compact
# archive knows: whether each file is stored, and why not.
#
# A variable can also be written to a Psych-DS dataset_description.json
# (`psychds = TRUE`), whose @context is schema.org alone: there it keeps the
# names .FAIR_repo_variable_measured() gives it (schema.org, else metacheck's
# prefix), as DDI's names would be read as schema.org terms that do not exist.

# The DDI-Lifecycle 3.3 terms of how a study was run (see
# .FAIR_repo_study_design_entity() and .FAIR_repo_lifecycle_entities()), by
# the name they have in the file.
.rocrate_study_terms <- c(
  populationOfConcern       = "ddi:PopulationOfConcern",
  targetSampleSize          = "ddi:OverallTargetSampleSize",
  obtainedDate              = "ddi:DataCollectionDate",
  eventType                 = "ddi:EventType",
  dataCollectionMethodology = "ddi:DataCollectionMethodology",
  purpose                   = "ddi:Purpose")

# The @context of every RO-Crate metacheck writes: RO-Crate's own, and the
# metacheck and DDI terms (the variables' terms are .repo_metadata_ddi_terms).
.rocrate_context <- function() {
  list("https://w3id.org/ro/crate/1.3/context",
       c(list(metacheck = "https://scienceverse.org/schema/metacheck/terms/",
              ddi       = "https://ddialliance.org/Specification/DDI-Lifecycle/3.3/"),
         as.list(.repo_metadata_ddi_terms), as.list(.rocrate_study_terms)))
}

.rocrate_ref <- function(ids) lapply(unname(ids), function(x) list(`@id` = x))

.rocrate_descriptor <- function() list(
  `@id`      = "ro-crate-metadata.json",
  `@type`    = "CreativeWork",
  conformsTo = list(`@id` = "https://w3id.org/ro/crate/1.3"),
  about      = list(`@id` = "./"))

# The variables, as .repo_metadata_variables() gives them (each with the path
# of its file as "metacheck:sourceFile"), as entities "#variable-<n>" that
# link to their file by its @id. With `file_ids`, a variable whose file is
# not among them is left out (a file FAIR_repo() did not copy). Returns the
# entities (`entities`), their ids (`ids`) and their files' @ids (`file`).
# The columns of a table without column names (data_check's table_kind "no
# column names": "col_3" names no variable) are not written as variables;
# `unnamed` gives, by the file's @id, how many columns such a file has.
.rocrate_variables <- function(variables, file_ids = NULL) {
  file <- vapply(variables, function(v) .repo_metadata_id(v[["metacheck:sourceFile"]] %||% NA_character_),
                 character(1))
  if (!is.null(file_ids)) {
    keep <- file %in% file_ids
    variables <- variables[keep]
    file <- file[keep]
  }
  no_names <- vapply(variables, function(v)
    identical(v[["metacheck:table"]][["metacheck:tableKind"]], "no column names"), logical(1))
  sheet <- vapply(variables, function(v) v[["metacheck:sheet"]] %||% "", character(1))
  tables <- split(which(no_names & !is.na(file)), paste(file, sheet, sep = "\r")[no_names & !is.na(file)])
  # (of a table described only in outline, the number of all its columns)
  n_cols <- vapply(tables, function(i)
    as.integer(variables[[i[1]]][["metacheck:table"]][["metacheck:columnCount"]] %||% length(i)), integer(1))
  unnamed <- tapply(n_cols, sub("\r.*$", "", names(tables)), sum)
  variables <- variables[!no_names]
  file <- file[!no_names]
  # Empty variables: paste0("#variable-", integer(0)) would recycle to "#variable-" (U271)
  ids <- if (length(variables)) paste0("#variable-", seq_along(variables)) else character(0)
  entities <- lapply(seq_along(variables), function(i) {
    v <- variables[[i]]
    v[["metacheck:table"]] <- NULL   # said of the file, see .rocrate_table_fields()
    v[["metacheck:sourceFile"]] <- if (!is.na(file[i])) list(`@id` = file[i])
    c(list(`@id` = ids[i]), v)
  })
  list(entities = entities, ids = ids, file = file, sheet = sheet[!no_names],
       table = lapply(variables, function(v) v[["metacheck:table"]]),
       unnamed = unnamed)
}

# The scales found in the data files (.repo_metadata_scales()) as entities
# "#scale-<n>" of type metacheck:Scale, each linking to its file and to the
# variables that are its items; `unassigned` gives, by file path, the rating
# columns in no scale. `vars` as .rocrate_variables() gives them. Returns
# the scale entities (`entities`), the variable entities with
# "metacheck:inScale" added to each item (`variables`), and by file @id the
# @ids of its scales (`by_file`) and of its rating columns in no scale
# (`free`). An item without a variable (a column not written) is named in
# metacheck:itemNames only. A scale also in copies of its data file links
# to them as metacheck:sameDataIn; its items link to the variables of its
# own file only.
# Each scale's OpenScales record (`.osd` of a scale) is a file of the crate,
# "openscales/<code>/<code>.osd" as the OpenScales specification lays its
# scales out, under a folder of its own so that it cannot be taken for a
# folder of the repository. The scale points to it (subjectOf) and the file
# to the scales it defines (about); the records of one scale in several data
# files are one file. A code already used, or whose path is one of `taken`
# (the paths of the repository's files), gets "-2", "-3", ..., also as the
# record's scale_info$code; codes are compared without regard to case, as
# Windows and pCloud store "SWLS" and "swls" in one folder, and a name
# Windows reserves for a device (con, nul, com1, ...) gets "_". Also returned: the File entities (`osd_entities`)
# and, by path, the records to write (`osd_files`).
.rocrate_scales <- function(scales, unassigned, vars, taken = character(0)) {
  entities <- list(); by_file <- list(); free <- list()
  osd_files <- list(); osd_about <- list(); osd_seen <- list()
  variables <- vars$entities
  vname <- vapply(variables, function(v) as.character(v$name %||% NA_character_), character(1))
  key <- paste(vars$file, vname, sep = "\x01")
  in_scale <- vector("list", length(variables))
  for (k in seq_along(scales)) {
    s <- scales[[k]]
    fid <- .repo_metadata_id(s[["file"]])
    id <- paste0("#scale-", k)
    at <- match(paste(fid, s[["items"]], sep = "\x01"), key)
    for (j in at[!is.na(at)]) in_scale[[j]] <- c(in_scale[[j]], id)
    by_file[[fid]] <- c(by_file[[fid]], id)
    rel <- s[["reliability"]]
    ren <- c(n_complete = "nComplete", alpha = "alpha", alpha_standardized = "alphaStandardized",
             omega_total = "omegaTotal", mean_r = "meanInterItemCorrelation",
             alpha_as_stored = "alphaAsStored", item_rest_r = "itemRestCorrelation")
    if (length(rel)) names(rel) <- ren[names(rel)]
    osd_id <- NULL
    o <- s[[".osd"]]
    if (is.list(o) && length(o)) {
      seen <- which(vapply(osd_seen, identical, logical(1), o))
      if (length(seen)) {
        osd_id <- names(osd_files)[seen[1]]
      } else {
        code <- gsub("[^A-Za-z0-9_-]+", "_", as.character(o$definition$scale_info$code %||% ""))
        if (!nzchar(code)) code <- "scale"
        # a name Windows reserves for a device (CON, NUL, COM1, ...) cannot be
        # a file or folder there, also with an extension: "con" becomes "con_"
        if (grepl("^(con|prn|aux|nul|com[0-9]|lpt[0-9])$", code, ignore.case = TRUE))
          code <- paste0(code, "_")
        path <- function(cd) paste0("openscales/", cd, "/", cd, ".osd")
        stem <- code
        i <- 1L
        # compared without regard to case: on Windows and pCloud "SWLS" and
        # "swls" are one folder, so the second would overwrite the first
        while (tolower(path(code)) %in% tolower(c(names(osd_files), taken))) {
          i <- i + 1L
          code <- paste0(stem, "-", i)
        }
        osd_seen[[length(osd_seen) + 1L]] <- o
        o$definition$scale_info$code <- code
        osd_id <- path(code)
        osd_files[[osd_id]] <- o
      }
      osd_about[[osd_id]] <- c(osd_about[[osd_id]], id)
    }
    entities[[k]] <- Filter(Negate(is.null), list(
      `@id` = id,
      `@type` = "metacheck:Scale",
      name = s[["name"]],
      subjectOf = if (!is.null(osd_id)) list(`@id` = osd_id),
      `metacheck:sourceFile` = list(`@id` = fid),
      `metacheck:sameDataIn` = if (length(s[["same_data"]]))
        lapply(s[["same_data"]], function(f) list(`@id` = .repo_metadata_id(f))),
      `metacheck:instrumentCode` = s[["code"]],
      `metacheck:abbreviation` = s[["abbreviation"]],
      `metacheck:nameSource` = s[["name_source"]],
      `metacheck:nameConfidence` = s[["confidence"]],
      `metacheck:occasion` = s[["occasion"]],
      `metacheck:numberOfItems` = length(s[["items"]]),
      `metacheck:items` = if (any(!is.na(at))) .rocrate_ref(vars$ids[at[!is.na(at)]]),
      `metacheck:itemNames` = as.list(s[["items"]]),
      `metacheck:referenceItemCount` = s[["reference_items"]],
      `metacheck:responseOptions` = s[["response"]],
      `metacheck:itemScoring` = if (identical(s[["item_scoring"]], "correct_incorrect"))
        "correct (1) or incorrect (0)",
      `metacheck:totalOnly` = if (isTRUE(s[["total_only"]])) TRUE,
      `metacheck:reliability` = rel,
      `metacheck:reversedItems` = if (length(s[["reversed"]])) as.list(s[["reversed"]]),
      `metacheck:evidence` = if (length(s[["evidence"]])) s[["evidence"]],
      `metacheck:selectionProbability` = s[["rule_p"]],
      `metacheck:proposedBy` = s[["rule_sources"]],
      `metacheck:scoredAs` = s[["scored_as"]]))
  }
  for (f in names(unassigned)) {
    fid <- .repo_metadata_id(f)
    at <- match(paste(fid, unassigned[[f]], sep = "\x01"), key)
    free[[fid]] <- unique(c(free[[fid]], vars$ids[at[!is.na(at)]]))
  }
  for (j in which(lengths(in_scale) > 0))
    variables[[j]][["metacheck:inScale"]] <- .rocrate_ref(unique(in_scale[[j]]))
  osd_entities <- lapply(names(osd_files), function(p) list(
    `@id` = p,
    `@type` = "File",
    name = basename(p),
    description = "The scale's definition in the OpenScales format (OSD 1.1.0).",
    encodingFormat = "application/json",
    conformsTo = list(`@id` = .rocrate_osd_spec),
    about = .rocrate_ref(osd_about[[p]])))
  list(entities = entities, variables = variables, by_file = by_file, free = free,
       osd_entities = osd_entities, osd_files = osd_files)
}

# The tasks a paper names (.task_paper_tasks()) for the description of the
# study: the names of the dictionary of tasks, and the paper's own names that
# stand in at least `min_n` sentences, at most `max` of them. Each with the
# number of sentences that have it and, for a name of the dictionary, its
# page there. NULL when there are none.
.rocrate_paper_tasks <- function(paper_tasks, min_n = 2, max = 20) {
  if (!is.data.frame(paper_tasks) || !nrow(paper_tasks)) return(NULL)
  keep <- utils::head(paper_tasks[paper_tasks$listed | paper_tasks$n >= min_n, ], max)
  if (!nrow(keep)) return(NULL)
  dict <- .task_dictionary()
  lapply(seq_len(nrow(keep)), function(k) Filter(Negate(is.null), list(
    name = keep$name[k],
    `metacheck:inTaskList` = keep$listed[k],
    sameAs = if (keep$listed[k] && isTRUE(nzchar(dict$url[keep$i[k]]))) dict$url[keep$i[k]],
    `metacheck:sentences` = keep$n[k])))
}

# The experimental tasks found in the trial-level data files
# (.repo_metadata_tasks()) as entities "#task-<n>" of type metacheck:Task,
# each linking to its files: what .rocrate_scales() does for scales. A task
# mostly has one file per participant, so it links to all of them
# (metacheck:sourceFiles); a file that is not among `file_ids`, the @ids of
# the crate's files, is left out. Returns the task entities (`entities`) and,
# by the @id of a file, the @ids of its tasks (`by_file`).
.rocrate_tasks <- function(tasks, file_ids) {
  by_file <- list()
  entities <- lapply(seq_along(tasks), function(k) {
    t <- tasks[[k]]
    id <- paste0("#task-", k)
    fids <- intersect(.repo_metadata_id(t[["files"]]), file_ids)
    for (f in fids) by_file[[f]] <<- c(by_file[[f]], id)
    stat <- function(x, extra = NULL) if (length(x)) Filter(Negate(is.null), c(list(
      mean = x[["mean"]], sd = x[["sd"]], n = x[["n"]]), extra))
    rel <- t[["reliability"]]
    half <- function(x) if (length(x)) list(coefficient = x[["coefficient"]], n = x[["n"]])
    diff <- rel[["condition_difference"]]
    Filter(Negate(is.null), list(
      `@id` = id,
      `@type` = "metacheck:Task",
      name = t[["name"]],
      `metacheck:nameSource` = t[["name_source"]],
      # the task's name in the dictionary of tasks, with its page there
      `metacheck:standardName` = t[["standard_name"]],
      `metacheck:nameConfidence` = t[["standard_name_confidence"]],
      sameAs = t[["standard_name_url"]],
      # the one task the paper names, for a task whose files give no name
      `metacheck:nameInPaper` = t[["name_in_paper"]],
      `metacheck:software` = t[["software"]],
      # the program that wrote the task's files, when it is among the crate's files
      `metacheck:program` = if (!is.null(t[["program"]]) && .repo_metadata_id(t[["program"]]) %in% file_ids)
        list(`@id` = .repo_metadata_id(t[["program"]])),
      `metacheck:sourceFiles` = if (length(fids)) .rocrate_ref(fids),
      `metacheck:numberOfFiles` = length(t[["files"]]),
      # the files with the same trials in another version (a processed table,
      # a table after exclusions), which the task is not described from
      `metacheck:versionFiles` = if (length(intersect(.repo_metadata_id(t[["versions"]]), file_ids)))
        .rocrate_ref(intersect(.repo_metadata_id(t[["versions"]]), file_ids)),
      # the phases of the task that a column of its files names (learning, test)
      `metacheck:phases` = if (length(t[["phases"]])) as.list(t[["phases"]]),
      # (only when a task was described from a part of its files)
      `metacheck:numberOfFilesRead` = t[["files_read"]],
      `metacheck:numberOfParticipants` = t[["participants"]],
      `metacheck:participantVariable` = t[["participant_column"]],
      `metacheck:trialsPerParticipant` = t[["trials"]],
      `metacheck:practiceTrialsPerParticipant` = t[["practice_trials"]],
      `metacheck:numberOfBlocks` = t[["blocks"]],
      `metacheck:numberOfStimuli` = t[["stimuli"]],
      `metacheck:numberOfResponseOptions` = t[["response_options"]],
      `metacheck:responseTimeVariable` = t[["response_time_column"]],
      `metacheck:accuracyVariable` = t[["accuracy_column"]],
      `metacheck:conditionVariable` = t[["condition_column"]],
      `metacheck:conditions` = if (length(t[["conditions"]])) lapply(t[["conditions"]], function(cd)
        Filter(Negate(is.null), list(
          name = cd[["name"]],
          `metacheck:trialsPerParticipant` = cd[["trials_per_participant"]],
          `metacheck:responseTime` = stat(cd[["response_time"]]),
          `metacheck:accuracy` = stat(cd[["accuracy"]])))),
      `metacheck:responseTime` = stat(t[["response_time"]], list(
        unit = t[["response_time"]][["unit"]],
        `metacheck:recordedUnit` = t[["response_time"]][["recorded_unit"]],
        `metacheck:trials` = t[["response_time"]][["trials"]])),
      `metacheck:accuracy` = stat(t[["accuracy"]], list(
        `metacheck:chance` = t[["accuracy"]][["chance"]],
        `metacheck:nearChance` = t[["accuracy"]][["near_chance"]])),
      `metacheck:reliability` = if (length(rel)) Filter(Negate(is.null), list(
        `metacheck:method` = rel[["method"]],
        `metacheck:responseTime` = half(rel[["response_time"]]),
        `metacheck:accuracy` = half(rel[["accuracy"]]),
        `metacheck:conditionDifference` = if (length(diff)) Filter(Negate(is.null), list(
          name = diff[["contrast"]],
          `metacheck:responseTime` = stat(diff[["response_time"]]),
          coefficient = diff[["coefficient"]], n = if (!is.null(diff[["coefficient"]])) diff[["n"]])))),
      `metacheck:trialsWithoutResponse` = t[["quality"]][["no_response"]],
      `metacheck:responsesFasterThan200ms` = t[["quality"]][["faster_than_200_ms"]],
      # the columns of the deposit's other tables that hold the participants'
      # averages of this task (.task_summaries())
      `metacheck:summaryColumns` = if (length(t[["summaries"]])) lapply(t[["summaries"]], function(sm) {
        sid <- .repo_metadata_id(sm[["file"]])
        Filter(Negate(is.null), list(
          `metacheck:sourceFile` = if (sid %in% file_ids) list(`@id` = sid) else sm[["file"]],
          name = sm[["column"]],
          `metacheck:rowFilter` = sm[["row_filter"]],
          `metacheck:participantVariable` = sm[["participant_column"]],
          `metacheck:measure` = sm[["measure"]],
          `metacheck:statistic` = sm[["statistic"]],
          `metacheck:trials` = sm[["trials"]],
          `metacheck:condition` = sm[["condition"]],
          `metacheck:conditionDifference` = sm[["difference"]],
          `metacheck:form` = sm[["form"]],
          `metacheck:trialExclusion` = sm[["exclusion"]],
          `metacheck:exclusionInCode` = if (length(sm[["code"]])) as.list(sm[["code"]]),
          `metacheck:agreement` = sm[["agreement"]],
          `metacheck:numberOfParticipants` = sm[["participants"]],
          `metacheck:correlation` = sm[["correlation"]]))
      })))
  })
  list(entities = entities, by_file = by_file)
}

# The OpenScales specification the scales' .osd files follow
.rocrate_osd_spec <- "https://github.com/stmueller/OpenScales/blob/main/documentation/SPECIFICATION.md"

# What a data table's File entity says of its rows and variables: `vars` as
# .rocrate_variables() gives them, `rows_of` the number of rows of each
# table, named by its @id.
.rocrate_table_fields <- function(id, vars, rows_of) {
  mine <- vars$ids[vars$file %in% id]
  # the kind of table and its unit (data_check's .table_relations()), when
  # the file is one table: the sheets of a spreadsheet each have their own
  table <- unique(vars$table[vars$file %in% id])
  table <- if (length(table) == 1) table[[1]]
  # (a number of columns is that of one table, not of a file with several)
  if (length(unique(vars$sheet[vars$file %in% id])) > 1 || id %in% names(vars$unnamed))
    table[["metacheck:columnCount"]] <- NULL
  # a file whose columns have no names: said of the file, with their number
  if (!length(mine) && id %in% names(vars$unnamed))
    table <- list(`metacheck:tableKind` = "no column names",
                  `metacheck:columnCount` = as.integer(vars$unnamed[[id]]))
  c(Filter(Negate(is.null), list(
      caseQuantity              = if (id %in% names(rows_of)) unname(rows_of[id]),
      `metacheck:variableCount` = if (length(mine)) length(mine))),
    table,
    Filter(Negate(is.null), list(
      `metacheck:variables`   = if (length(mine)) .rocrate_ref(mine))))
}

# The number of rows of each data table, named by its path: the most values
# (observed and missing) of any of its columns. `path_of` gives the path for
# a data_check source_file.
.rocrate_rows <- function(cols, path_of) {
  if (!is.data.frame(cols) || !nrow(cols) || !all(c("n", "n_missing") %in% names(cols)))
    return(numeric(0))
  src <- ifelse(cols$source_file %in% names(path_of), path_of[cols$source_file], cols$source_file)
  n <- suppressWarnings(as.numeric(cols$n) + as.numeric(cols$n_missing))
  if (!any(!is.na(n))) return(numeric(0))
  rows <- tapply(n[!is.na(n)], src[!is.na(n)], max)
  stats::setNames(as.numeric(rows), names(rows))
}

# What a paper tells about the data, as RO-Crate entities: the paper itself
# (`paper_entity`, cited by the root), the authors (`author_entities`, with
# their email, and `contacts`, the corresponding authors), their CRediT roles
# (`credit`) and the funding (`grant` and `funders`); and the root's fields
# `citation`, `author` ("unknown" without authors, for the authors to fill
# in) and `funding`. `authors` is .FAIR_repo_authors(), `doi_url`
# .FAIR_repo_doi_url(), `funding` .FAIR_repo_funding() of the paper, and
# `references` .rocrate_references() of it: the paper cites them
# (schema.org's citation), and they are among `reference_entities`. A paper
# with references but no DOI is the entity "#paper".
.rocrate_paper <- function(authors, doi_url, title, funding, references = NULL) {
  au <- authors
  ref <- .rocrate_ref
  refs <- references %||% list(entities = list(), ids = character(0), journals = list())
  paper_id <- doi_url %||% if (length(refs$ids)) "#paper"
  author_entities <- lapply(seq_len(nrow(au)), function(i) Filter(Negate(is.null), list(
    `@id` = au$id[i], `@type` = "Person", name = au$name[i],
    affiliation  = if (!is.na(au$affiliation[i])) au$affiliation[i],
    email        = if (!is.na(au$email[i])) au$email[i],
    contactPoint = if (au$corresponding[i] && !is.na(au$email[i]))
      list(`@id` = paste0("mailto:", au$email[i])))))
  contacts <- lapply(which(au$corresponding & !is.na(au$email)), function(i) list(
    `@id` = paste0("mailto:", au$email[i]), `@type` = "ContactPoint",
    contactType = "corresponding author", email = au$email[i], name = au$name[i]))
  credit <- .FAIR_repo_credit_entities(au)
  paper_entity <- if (!is.null(paper_id)) list(Filter(Negate(is.null), list(
    `@id` = paper_id, `@type` = "ScholarlyArticle", name = title,
    citation = if (length(refs$ids)) ref(refs$ids))))
  fu <- funding
  funders <- if (!is.null(fu)) lapply(seq_along(fu$funders), function(k) list(
    `@id` = paste0("#funder-", k), `@type` = "Organization", name = fu$funders[k]))
  grant <- if (!is.null(fu)) list(Filter(Negate(is.null), list(
    `@id` = "#funding", `@type` = "Grant", name = "Funding",
    description = fu$statement,
    identifier = if (length(fu$awards)) as.list(fu$awards),
    funder = if (length(funders)) ref(paste0("#funder-", seq_along(fu$funders))))))
  list(
    paper_entity = paper_entity, author_entities = author_entities, contacts = contacts,
    credit = credit, grant = grant, funders = funders,
    reference_entities = c(refs$entities, refs$journals),
    citation = if (!is.null(paper_id)) list(`@id` = paper_id),
    author   = if (nrow(au)) ref(au$id) else .FAIR_repo_unknown,
    funding  = if (!is.null(grant)) list(`@id` = "#funding"))
}

# The works a paper cites, as RO-Crate entities (`entities`, their @ids in
# `ids`, and the journals they appeared in as Periodical entities in
# `journals`), from its reference list (paper$bib, as read from the paper)
# and the matches found for it in Crossref (paper$bib_match,
# add_bib_match()), which ref_table() also prefers. A reference that was
# matched is described as Crossref gives it, else as read from the paper,
# which "metacheck:referenceSource" says; "metacheck:referenceText" keeps the
# reference as the paper prints it, so either can be checked against it. A
# reference with a DOI has its DOI address as @id, so a work has the same id
# in the RO-Crate of every study that cites it; else "#reference-<bib_id>".
# A work the reference list gives twice is described once, and the paper's
# citation of itself is left out.
.rocrate_reference_types <- c(
  article = "ScholarlyArticle", journal_article = "ScholarlyArticle",
  book = "Book", incollection = "Chapter", inbook = "Chapter", chapter = "Chapter",
  phdthesis = "Thesis", mastersthesis = "Thesis", thesis = "Thesis",
  techreport = "Report", report = "Report", software = "SoftwareSourceCode",
  dataset = "Dataset")

.rocrate_references <- function(paper, own_doi = NULL) {
  none <- list(entities = list(), ids = character(0), journals = list())
  bib <- if (is.list(paper)) paper$bib
  if (!is.data.frame(bib) || !nrow(bib) || is.null(bib$bib_id)) return(none)
  match <- paper$bib_match
  if (!is.data.frame(match) || !nrow(match) || is.null(match$bib_id)) match <- NULL
  texts <- paper$text
  text_of <- if (is.data.frame(texts) && all(c("text_id", "text") %in% names(texts)))
    stats::setNames(as.character(texts$text), texts$text_id) else character(0)
  has <- function(x) length(x) == 1 && !is.na(x) && nzchar(trimws(as.character(x)))
  val <- function(df, i, f) if (!is.null(df) && f %in% names(df)) df[[f]][[i]] else NA
  clean_doi <- function(d) if (has(d)) tolower(sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", trimws(d))) else NA
  own <- clean_doi(own_doi)
  slug <- function(x) gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", tolower(x)))

  entities <- list(); ids <- character(0); journals <- list()
  for (i in seq_len(nrow(bib))) {
    m <- if (!is.null(match)) match(bib$bib_id[i], match$bib_id) else NA
    src <- if (!is.na(m)) match else bib
    k <- if (!is.na(m)) m else i
    doi <- clean_doi(val(src, k, "doi"))
    if (is.na(doi) && !is.na(m)) doi <- clean_doi(val(bib, i, "doi"))
    if (!is.na(doi) && !is.na(own) && doi == own) next
    id <- if (!is.na(doi)) paste0("https://doi.org/", doi) else paste0("#reference-", bib$bib_id[i])
    if (id %in% ids) next
    # the authors: Crossref's given and family names, or the paper's list
    # ("Bates, D; Maechler, M")
    au <- val(src, k, "authors")
    names_ <- if (is.data.frame(au) && nrow(au)) {
      trimws(paste0(au$family %||% "", ifelse(is.na(au$given %||% NA) | !nzchar(au$given %||% ""), "", paste0(", ", au$given))))
    } else if (has(au)) trimws(strsplit(as.character(au), ";", fixed = TRUE)[[1]]) else character(0)
    names_ <- names_[nzchar(names_) & names_ != ","]
    type <- as.character(val(src, k, "bib_type"))
    journal <- val(src, k, "container")
    jid <- NULL
    if (has(journal)) {
      jid <- paste0("#journal-", slug(journal))
      if (!jid %in% vapply(journals, `[[`, "", "@id"))
        journals[[length(journals) + 1]] <- list(`@id` = jid, `@type` = "Periodical", name = as.character(journal))
    }
    first <- val(src, k, "first_page"); last <- val(src, k, "last_page")
    pages <- if (has(first) && has(last)) paste0(first, "-", last) else if (has(first)) as.character(first)
    year <- val(src, k, "year")
    url <- val(src, k, "url")
    raw <- text_of[as.character(val(bib, i, "text_id"))]
    entities[[length(entities) + 1]] <- Filter(Negate(is.null), list(
      `@id`         = id,
      `@type`       = if (has(type) && type %in% names(.rocrate_reference_types))
                        unname(.rocrate_reference_types[type]) else "CreativeWork",
      name          = if (has(val(src, k, "title"))) as.character(val(src, k, "title")),
      author        = if (length(names_)) as.list(names_),
      datePublished = if (has(year)) as.character(year),
      isPartOf      = if (!is.null(jid)) list(`@id` = jid),
      pagination    = pages,
      `metacheck:volume` = if (has(val(src, k, "volume"))) as.character(val(src, k, "volume")),
      `metacheck:issue`  = if (has(val(src, k, "issue"))) as.character(val(src, k, "issue")),
      url           = if (is.na(doi) && has(url)) as.character(url),
      `metacheck:referenceSource` = if (!is.na(m)) "Crossref" else "the paper",
      `metacheck:referenceText`   = if (length(raw) == 1 && has(raw)) unname(raw)))
    ids <- c(ids, id)
  }
  list(entities = entities, ids = ids, journals = journals)
}

# How the study was run, for a folder of one study: its design
# (.FAIR_repo_study_design_entity(), from a linked preregistration when
# prereg_check was run) and when and how the data were collected and
# processed (.FAIR_repo_lifecycle_entities(), "unknown" for the authors to
# fill in). `about` refers to them from the root.
.rocrate_study <- function(ops, pid) {
  design <- list(.FAIR_repo_study_design_entity(ops, pid))
  lifecycle <- .FAIR_repo_lifecycle_entities()
  list(design = design, lifecycle = lifecycle,
       about = c(.rocrate_ref("#study-design"),
                 .rocrate_ref(paste0("#lifecycle-", .FAIR_repo_lifecycle_ids))))
}

# The same `graph` with every @id that is one of the file paths `paths`
# written as the @id of a file (.repo_metadata_id()): relative, with "/"
# between folders and percent-encoded, as a URI must be. FAIR_repo() names
# its files by their plain paths while it builds the graph.
.rocrate_encode_ids <- function(graph, paths) {
  paths <- unique(paths[!is.na(paths) & nzchar(paths)])
  enc <- stats::setNames(.repo_metadata_id(paths), paths)
  enc <- enc[enc != names(enc)]
  if (!length(enc)) return(graph)
  walk <- function(x) {
    if (!is.list(x)) return(x)
    if (is.character(x[["@id"]]) && length(x[["@id"]]) == 1 && x[["@id"]] %in% names(enc))
      x[["@id"]] <- unname(enc[x[["@id"]]])
    for (k in seq_along(x)) if (is.list(x[[k]])) x[[k]] <- walk(x[[k]])
    x
  }
  lapply(graph, walk)
}
