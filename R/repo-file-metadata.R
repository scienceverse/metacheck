# A description of every file of a downloaded repository, written as an
# RO-Crate (ro-crate-metadata.json, RO-Crate 1.3). It records what is needed to
# find, check and reuse a file also when the file itself is not kept: its
# path, size, format, SHA-256 hash, where it was downloaded from and what kind
# of file it is; and for a data table its number of rows and, per variable,
# its type, level of measurement, value labels, missing-value codes, summary
# statistics, example values and the label a codebook gives it.
#
# Nothing here describes a variable by itself. The repository is read as
# report_repository() and FAIR_repo() read one: repo_check, data_check and
# codebook_check run on the folder with an empty stand-in paper, and their
# tables go through .FAIR_repo_variable_measured(), so a variable is described
# in the same way as in the metadata FAIR_repo() writes.
#
# Every field is a schema.org property where one exists, as RO-Crate asks.
# What schema.org has no property for is named with a term of DDI-Lifecycle
# 3.3 (see .repo_metadata_ddi_terms), and only what neither has keeps
# metacheck's own prefix.

# The terms of DDI-Lifecycle 3.3 used in the file, by the name they have in
# the file. Each was checked against the DDI-Lifecycle 3.3 model
# (https://docs.ddialliance.org/DDI-Lifecycle/3.3/model/):
#   CaseQuantity         GrossFileStructure: number of cases in the data file
#   ClassificationLevel  Representation: nominal, ordinal, interval, ratio
#   MissingValue         Representation: the values that mean "missing"
#   SummaryStatistic     VariableStatistics: a summary statistic of a variable
#   CodeList, Concept, QuestionText: the items of those names
.repo_metadata_ddi_terms <- c(
  caseQuantity        = "ddi:CaseQuantity",
  classificationLevel = "ddi:ClassificationLevel",
  missingValue        = "ddi:MissingValue",
  summaryStatistic    = "ddi:SummaryStatistic",
  codeList            = "ddi:CodeList",
  concept             = "ddi:Concept",
  questionText        = "ddi:QuestionText")

# The fields .FAIR_repo_variable_measured() writes under metacheck's prefix
# that have a DDI term, and the name of that term in the file.
.repo_metadata_ddi_rename <- c(
  "metacheck:measurementLevel" = "classificationLevel",
  "metacheck:missingValues"    = "missingValue",
  "metacheck:statistics"       = "summaryStatistic",
  "metacheck:codeList"         = "codeList",
  "metacheck:concept"          = "concept",
  "metacheck:question"         = "questionText")

# Run repo_check, data_check and codebook_check on the folder `path`, as
# report_repository() does, but data_check only as far as it describes the
# files and their columns (describe_only): its report and data validation add
# nothing to the description. A check that stops with an error gives no result
# for itself and the checks after it; the file is then written without what
# that check would have added.
.repo_metadata_run_checks <- function(path) {
  args <- list(repo_check = list(local_path = path, local_only = TRUE),
               data_check = list(local_only = TRUE, describe_only = TRUE),
               codebook_check = list(local_only = TRUE))
  tryCatch(report_module_run(test_paper(), names(args), args = args),
           error = function(e) list())
}

# A path as the @id of a file in an RO-Crate: relative to the top of the
# repository, with "/" between folders and with the characters a URI cannot
# hold (a space, for one) percent-encoded.
.repo_metadata_id <- function(path) {
  vapply(gsub("[\\\\]", "/", path), function(p) utils::URLencode(enc2utf8(p)), character(1),
         USE.NAMES = FALSE)
}

# The variables of the data files: the PropertyValue objects of
# .FAIR_repo_variable_measured(), each with the DDI name for every field that
# has one (see .repo_metadata_ddi_rename), the example values data_check found
# and, as "metacheck:sourceFile", the path of its file (with, for a sheet of a
# spreadsheet with several tables, the sheet as "metacheck:sheet"). `cols`
# and `labels` are the tables of data_check and codebook_check; `path_of`
# gives the path in the repository for a data_check source_file.
.repo_metadata_variables <- function(cols, labels, path_of) {
  if (!is.data.frame(cols) || !nrow(cols)) return(list())
  vars <- .FAIR_repo_variable_measured(cols, labels, path_of)
  src <- ifelse(cols$source_file %in% names(path_of), path_of[cols$source_file], cols$source_file)
  samples <- stats::setNames(cols$sample_values %||% rep(NA_character_, nrow(cols)),
                             paste(src, cols$column_name, sep = "\r"))
  sheets <- .repo_metadata_sheets(cols, path_of)
  lapply(seq_along(vars), function(i) {
    v <- vars[[i]]
    file <- v[["metacheck:sourceFile"]] %||% NA_character_
    hit <- names(v) %in% names(.repo_metadata_ddi_rename)
    names(v)[hit] <- .repo_metadata_ddi_rename[names(v)[hit]]
    v[["metacheck:valueLabels"]] <- NULL   # the same labels as codeList, as one text
    v[["metacheck:sourceFile"]] <- NULL
    # (by the table's own name: two sheets can have a column of one name)
    sample <- samples[paste(file, v$name, sep = "\r")]
    sheet <- NULL
    s <- match(file, sheets$key)
    if (!is.na(s)) {
      sheet <- list(`metacheck:sheet` = sheets$sheet[s])
      file <- sheets$path[s]
    }
    c(v,
      if (length(sample) == 1 && !is.na(sample) && nzchar(sample)) list(`metacheck:sampleValues` = unname(sample)),
      sheet,
      list(`metacheck:sourceFile` = file))
  })
}

# The tables of data_check that are a sheet of a spreadsheet with several
# tables, which data_check names "file [sheet]" (#789): `key`, that name,
# `path`, the path of the spreadsheet in the repository (from `path_of`, by
# data_check's name for the file), and `sheet`. A variable of such a sheet
# names the spreadsheet as its file, so the file lists it.
.repo_metadata_sheets <- function(cols, path_of) {
  none <- data.frame(key = character(0), path = character(0), sheet = character(0),
                     stringsAsFactors = FALSE)
  if (!is.data.frame(cols) || !nrow(cols) || is.null(cols$sheet)) return(none)
  t <- unique(data.frame(key = as.character(cols$source_file), sheet = as.character(cols$sheet),
                         stringsAsFactors = FALSE))
  suffix <- paste0(" [", t$sheet, "]")
  ok <- !is.na(t$key) & !is.na(t$sheet) & nzchar(t$sheet) & !t$key %in% names(path_of) &
    endsWith(t$key, suffix) & nchar(t$key) > nchar(suffix)
  t <- t[ok, , drop = FALSE]
  if (!nrow(t)) return(none)
  file <- substr(t$key, 1, nchar(t$key) - nchar(suffix[ok]))
  t$path <- ifelse(file %in% names(path_of), path_of[file], file)
  t[, c("key", "path", "sheet")]
}

# The variables and the number of rows of the data tables, from the tables of
# data_check (`cols`, and `structure_df`, which gives the path in the
# repository for a source_file) and codebook_check (`labels`): `variables`
# (see .repo_metadata_variables()) and `rows`, named by the path of the table.
.repo_metadata_tables <- function(cols, structure_df, labels) {
  path_of <- character(0)
  if (is.data.frame(structure_df) && all(c("source_file", "file_path") %in% names(structure_df))) {
    ok <- !is.na(structure_df$source_file) & !is.na(structure_df$file_path)
    path_of <- stats::setNames(structure_df$file_path[ok], structure_df$source_file[ok])
    path_of <- path_of[!duplicated(names(path_of))]
  }
  rows <- numeric(0)
  if (is.data.frame(cols) && nrow(cols) && all(c("n", "n_missing") %in% names(cols))) {
    src <- ifelse(cols$source_file %in% names(path_of), path_of[cols$source_file], cols$source_file)
    n <- suppressWarnings(as.numeric(cols$n) + as.numeric(cols$n_missing))
    if (any(!is.na(n))) {
      rows <- tapply(n[!is.na(n)], src[!is.na(n)], max)
      rows <- stats::setNames(as.numeric(rows), names(rows))
    }
  }
  list(variables = .repo_metadata_variables(cols, labels, path_of), rows = rows)
}

# The folders of a cache folder the checks are run on, relative to it: the
# folder itself ("") and the unpacked contents of each downloaded archive
# (".archive_members/<name>.contents"). repo_check does not look inside a
# folder whose name starts with a dot, so without these the files of a
# repository that was downloaded as one archive would get no description.
.repo_metadata_roots <- function(full) {
  members <- file.path(full, ".archive_members")
  inside <- if (dir.exists(members)) list.dirs(members, full.names = FALSE, recursive = FALSE) else character(0)
  c("", file.path(".archive_members", inside[grepl("[.]contents$", inside)]))
}

# What the checks say about the folder `root` of the repository folder
# `full`, with every path given from the top of the repository: `known`
# (repo_check's file table), `variables` (see .repo_metadata_variables()),
# `rows` (the number of rows of each data table, named by its path) and
# `licence`.
.repo_metadata_describe <- function(full, root) {
  ops <- suppressMessages(.repo_metadata_run_checks(if (nzchar(root)) file.path(full, root) else full))
  top <- function(path) if (nzchar(root)) paste(root, path, sep = "/") else path
  known <- ops[["repo_check"]]$table
  known <- if (is.data.frame(known) && nrow(known))
    data.frame(path = top(known$file_path), type = known$data_type, url = known$file_url,
               stringsAsFactors = FALSE)
  described <- .repo_metadata_tables(ops[["data_check"]]$table, ops[["data_check"]]$structure,
                                     ops[["codebook_check"]]$table)
  variables <- lapply(described$variables, function(v) {
    if (!is.na(v[["metacheck:sourceFile"]])) v[["metacheck:sourceFile"]] <- top(v[["metacheck:sourceFile"]])
    v
  })
  rows <- described$rows
  if (length(rows)) names(rows) <- top(names(rows))
  licence <- ops[["repo_check"]]$repo_metadata$license
  list(known = known, variables = variables, rows = rows,
       licence = licence[!is.na(licence) & nzchar(licence)])
}

# Write ro-crate-metadata.json into `output_dir`. `files` has one row per
# file: `path` (from the top of the repository), `size`, `sha256`, `type`,
# `url`, `stored` and `reason`, of which all but the path may be NA.
# `variables` are those of .repo_metadata_variables(), `rows` the number of
# rows of each data table, named by its path, `licence` what is known of the
# licence. Returns the path of the file.
.repo_metadata_write <- function(output_dir, name, url, files, variables, rows, licence) {
  var_id <- paste0("#variable-", seq_along(variables))
  var_file <- vapply(variables, function(v) .repo_metadata_id(v[["metacheck:sourceFile"]]), character(1))
  variables <- lapply(seq_along(variables), function(i) {
    v <- variables[[i]]
    v[["metacheck:sourceFile"]] <- if (!is.na(var_file[i])) list(`@id` = var_file[i])
    c(list(`@id` = var_id[i]), v)
  })
  rows_of <- rows
  if (length(rows_of)) names(rows_of) <- .repo_metadata_id(names(rows_of))

  ref <- function(ids) lapply(unname(ids), function(x) list(`@id` = x))
  ids <- .repo_metadata_id(files$path)
  file_entities <- lapply(seq_len(nrow(files)), function(i) {
    mine <- var_id[var_file %in% ids[i]]
    Filter(Negate(is.null), list(
      `@id`          = ids[i],
      `@type`        = "File",
      name           = basename(files$path[i]),
      encodingFormat = .FAIR_repo_encoding_format(files$path[i]),
      contentSize    = if (!is.na(files$size[i])) format(files$size[i], scientific = FALSE, trim = TRUE),
      sha256         = if (!is.na(files$sha256[i])) files$sha256[i],
      contentUrl     = if (!is.na(files$url[i]) && nzchar(files$url[i])) files$url[i],
      `metacheck:dataType` = if (!is.na(files$type[i])) files$type[i],
      caseQuantity   = if (ids[i] %in% names(rows_of)) unname(rows_of[ids[i]]),
      `metacheck:variableCount` = if (length(mine)) length(mine),
      `metacheck:variables`     = if (length(mine)) ref(mine),
      `metacheck:stored`        = if (!is.na(files$stored[i])) files$stored[i],
      `metacheck:notStoredReason` = if (!is.na(files$reason[i])) files$reason[i]))
  })

  root <- Filter(Negate(is.null), list(
    `@id`         = "./",
    `@type`       = "Dataset",
    name          = name,
    description   = paste0("The files of the repository ", name, if (!is.null(url)) paste0(" (", url, ")"),
                           ", as downloaded and described by metacheck ",
                           as.character(utils::packageVersion("metacheck")), "."),
    datePublished = format(Sys.Date(), "%Y-%m-%d"),
    license       = if (length(licence)) licence[1] else .FAIR_repo_unknown,
    url           = url,
    hasPart       = ref(ids),
    variableMeasured = if (length(var_id)) ref(var_id)))
  descriptor <- list(
    `@id`      = "ro-crate-metadata.json",
    `@type`    = "CreativeWork",
    conformsTo = list(`@id` = "https://w3id.org/ro/crate/1.3"),
    about      = list(`@id` = "./"))
  crate <- list(
    `@context` = list(
      "https://w3id.org/ro/crate/1.3/context",
      c(list(metacheck = "https://scienceverse.org/schema/metacheck/terms/",
             ddi       = "https://ddialliance.org/Specification/DDI-Lifecycle/3.3/"),
        as.list(.repo_metadata_ddi_terms))),
    `@graph` = c(list(descriptor, root), file_entities, variables))

  path <- file.path(output_dir, "ro-crate-metadata.json")
  .FAIR_repo_write_json(crate, path)
  path
}

#' Describe the files of a downloaded repository
#'
#' Writes `ro-crate-metadata.json`, an RO-Crate (version 1.3) that describes
#' every file in a repository folder: its path, size, format, SHA-256 hash,
#' where it was downloaded from and its class (data, code, and so on). A data
#' table also gets its number of rows and a description of each variable: its
#' type, level of measurement, value labels, missing-value codes, summary
#' statistics, example values and the label a codebook in the repository
#' gives it. The variables of a spreadsheet with several tables are listed
#' with that file, each with its sheet; such a file gets no number of rows,
#' as its sheets each have their own. The description is small, so it can be kept when a file itself
#' is too large to keep, and it tells what the file was and where to get it.
#'
#' The folder is read as [report_repository()] reads it: `repo_check`,
#' `data_check` and `codebook_check` run on the folder (and on the unpacked
#' contents of each downloaded archive in it), nothing is downloaded,
#' and whether a language model is used is decided by [llm_use()]. Each field
#' is a schema.org property where one exists, as RO-Crate asks, and else a
#' term of DDI-Lifecycle 3.3 (number of cases, level of measurement, missing
#' values, summary statistics, code list, concept, question text); what
#' neither standard has a name for is written with the prefix `metacheck:`.
#'
#' The file belongs at the top of the repository folder: the paths in it are
#' relative to that folder. It is written to `output_dir`, which may be
#' another folder, so that a cache folder the modules read is not changed.
#'
#' @param repo_dir a repository folder, such as a folder in [repo_cache_dir()]
#' @param output_dir the folder to write `ro-crate-metadata.json` to
#' @param url the address the repository was downloaded from, if known
#' @param contents the list of contents [repo_archive_pack()] returns for the
#'   same folder, if a compact archive was made of it. Each file is then
#'   marked as stored in the archive or not, with the reason, and a file that
#'   was inside a downloaded archive is described too.
#' @param quiet if `FALSE` (default), report what was written
#'
#' @return the path of the file written, invisibly
#' @seealso [repo_archive_pack()], [FAIR_repo()]
#' @export
#' @keywords internal
#' @examples
#' \donttest{
#' out <- file.path(tempdir(), "stroop_metadata")
#' repo_file_metadata(demofile("repo"), out)
#' }
repo_file_metadata <- function(repo_dir, output_dir, url = NULL, contents = NULL,
                               quiet = FALSE) {
  if (!is.character(repo_dir) || length(repo_dir) != 1 || !dir.exists(repo_dir))
    stop("`repo_dir` is not a folder: ", repo_dir, call. = FALSE)
  full <- normalizePath(repo_dir, winslash = "/", mustWork = TRUE)
  step <- function(what, expr) {
    t0 <- Sys.time()
    out <- expr
    if (!quiet) message(sprintf("%s: %.1f s", what, as.numeric(Sys.time() - t0, units = "secs")))
    out
  }
  found <- lapply(.repo_metadata_roots(full), function(root)
    step(paste0("checks on ", if (nzchar(root)) root else "the folder"), .repo_metadata_describe(full, root)))

  # every file, with what repo_check knows about it. With the list of
  # contents of a compact archive, the files are those it lists (also the
  # files that were inside a downloaded archive, which the folder itself does
  # not hold), with the hash it computed for each stored file; a file it left
  # out as installed software or a system file is not hashed either (#763:
  # 32,227 files of one box were listed and hashed for 256 stored)
  if (is.data.frame(contents) && nrow(contents)) {
    files <- data.frame(path = contents$path, size = contents$size,
                        sha256 = as.character(contents$sha256 %||% rep(NA_character_, nrow(contents))))
    own <- !grepl("^(installed software|not for a repository|archive: its files|changed while)", contents$reason %||% "")
    need <- is.na(files$sha256) & own & file.exists(file.path(full, files$path))
    files$sha256[need] <- step("hashes of the files not stored", .sha256_file(file.path(full, files$path[need])))
    files$type <- as.character(contents$type %||% rep(NA_character_, nrow(contents)))
  } else {
    rel <- list.files(full, recursive = TRUE, all.files = TRUE, no.. = TRUE)
    files <- data.frame(path = rel, size = file.size(file.path(full, rel)),
                        sha256 = step("hashes", .sha256_file(file.path(full, rel))),
                        type = NA_character_)
  }
  known <- do.call(rbind, lapply(found, `[[`, "known"))
  at <- if (is.data.frame(known)) match(files$path, known$path) else rep(NA_integer_, nrow(files))
  if (is.data.frame(known)) files$type <- ifelse(is.na(known$type[at]), files$type, known$type[at])
  files$url <- if (is.data.frame(known)) known$url[at] else NA_character_
  no_type <- is.na(files$type)
  if (any(no_type))
    files$type[no_type] <- data_classify_files(basename(files$path[no_type]), file_path = files$path[no_type])

  # whether a compact archive holds the file
  files$stored <- NA
  files$reason <- NA_character_
  if (is.data.frame(contents) && nrow(contents)) {
    form <- contents$form %||% rep(NA_character_, nrow(contents))
    files$stored <- contents$keep & !(form %in% "unreadable")
    files$reason <- contents$reason
  }
  files$reason[is.na(files$reason) | !nzchar(files$reason)] <- NA_character_

  variables <- unlist(lapply(found, `[[`, "variables"), recursive = FALSE) %||% list()
  path <- .repo_metadata_write(output_dir, basename(full), url, files, variables,
                               rows = unlist(lapply(found, `[[`, "rows")),
                               licence = unlist(lapply(found, `[[`, "licence")))
  if (!quiet) message("Described ", nrow(files), " files and ", length(variables), " variables in ", path)
  invisible(path)
}
