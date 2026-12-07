# ro-crate-metadata.json as FAIR_repo() and repo_file_metadata() both write
# it: one RO-Crate (version 1.3), built in layers.
#
# * The inventory, always: every file with its path, size, format, SHA-256
#   hash and kind of file, and for a data table its number of rows and its
#   variables, named with DDI-Lifecycle terms (.rocrate_variables()).
# * The paper, when one is given: its title, abstract and keywords, the paper
#   itself as the citation, its authors with their CRediT roles, the contact
#   and the funding (.rocrate_paper()). Without a paper the authors are
#   "unknown".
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
.rocrate_variables <- function(variables, file_ids = NULL) {
  file <- vapply(variables, function(v) .repo_metadata_id(v[["metacheck:sourceFile"]] %||% NA_character_),
                 character(1))
  if (!is.null(file_ids)) {
    keep <- file %in% file_ids
    variables <- variables[keep]
    file <- file[keep]
  }
  ids <- paste0("#variable-", seq_along(variables))
  entities <- lapply(seq_along(variables), function(i) {
    v <- variables[[i]]
    v[["metacheck:sourceFile"]] <- if (!is.na(file[i])) list(`@id` = file[i])
    c(list(`@id` = ids[i]), v)
  })
  list(entities = entities, ids = ids, file = file)
}

# What a data table's File entity says of its rows and variables: `vars` as
# .rocrate_variables() gives them, `rows_of` the number of rows of each
# table, named by its @id.
.rocrate_table_fields <- function(id, vars, rows_of) {
  mine <- vars$ids[vars$file %in% id]
  Filter(Negate(is.null), list(
    caseQuantity              = if (id %in% names(rows_of)) unname(rows_of[id]),
    `metacheck:variableCount` = if (length(mine)) length(mine),
    `metacheck:variables`     = if (length(mine)) .rocrate_ref(mine)))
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
# .FAIR_repo_doi_url(), `funding` .FAIR_repo_funding() of the paper.
.rocrate_paper <- function(authors, doi_url, title, funding) {
  au <- authors
  ref <- .rocrate_ref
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
  paper_entity <- if (!is.null(doi_url)) list(list(
    `@id` = doi_url, `@type` = "ScholarlyArticle", name = title))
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
    citation = if (!is.null(doi_url)) list(`@id` = doi_url),
    author   = if (nrow(au)) ref(au$id) else .FAIR_repo_unknown,
    funding  = if (!is.null(grant)) list(`@id` = "#funding"))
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
