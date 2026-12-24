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
#   ClassificationLevel  Representation: nominal, ordinal, interval, ratio,
#                        continuous (interval or ratio, not known which)
#   CategoryStatistic    VariableStatistics: a statistic of one value of a
#                        variable; here how often the value occurs
#   MissingValue         Representation: the values that mean "missing"
#   SummaryStatistic     VariableStatistics: a summary statistic of a variable
#   CodeList, Concept, QuestionText: the items of those names
.repo_metadata_ddi_terms <- c(
  caseQuantity        = "ddi:CaseQuantity",
  classificationLevel = "ddi:ClassificationLevel",
  missingValue        = "ddi:MissingValue",
  summaryStatistic    = "ddi:SummaryStatistic",
  categoryStatistic   = "ddi:CategoryStatistic",
  codeList            = "ddi:CodeList",
  concept             = "ddi:Concept",
  questionText        = "ddi:QuestionText")

# The fields .FAIR_repo_variable_measured() writes under metacheck's prefix
# that have a DDI term, and the name of that term in the file.
.repo_metadata_ddi_rename <- c(
  "metacheck:measurementLevel" = "classificationLevel",
  "metacheck:missingValues"    = "missingValue",
  "metacheck:statistics"       = "summaryStatistic",
  "metacheck:categoryStatistics" = "categoryStatistic",
  "metacheck:codeList"         = "codeList",
  "metacheck:concept"          = "concept",
  "metacheck:question"         = "questionText")

# Run repo_check, data_check and codebook_check on the folder `path`, as
# report_repository() does, but data_check only as far as it describes the
# files and their columns (describe_only): its report and data validation add
# nothing to the description. A check that stops with an error gives no result
# for itself and the checks after it; the file is then written without what
# that check would have added. `deposit_files` are the names of the files of
# the repositories as their list of files gives them: the folder holds only
# the files that were downloaded, and the scale steps also weigh the names of
# the others (codebook_check's `deposit_files`).
.repo_metadata_run_checks <- function(path, paper = NULL, scales = FALSE, deposit_files = NULL) {
  # with `scales`, codebook_check also finds the scales in the data
  # (extract_scales), and the paper's text helps to name them; without, the
  # checks run as before, without the paper
  args <- list(repo_check = list(local_path = path, local_only = TRUE),
               data_check = list(local_only = TRUE, describe_only = TRUE),
               # (the tasks of the RO-Crate are found by repo_file_metadata()
               # itself, in every file of the folder: not here a second time)
               codebook_check = list(local_only = TRUE, extract_scales = isTRUE(scales),
                                     extract_tasks = FALSE, deposit_files = deposit_files))
  tryCatch(report_module_run(if (isTRUE(scales)) paper %||% test_paper() else test_paper(),
                             names(args), args = args),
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
# gives the path in the repository for a data_check source_file. The same
# variables with the names a Psych-DS dataset_description.json uses (those
# of .FAIR_repo_variable_measured(), with the same file and sheet) are the
# attribute "psychds".
.repo_metadata_variables <- function(cols, labels, path_of) {
  if (!is.data.frame(cols) || !nrow(cols)) return(structure(list(), psychds = list()))
  vars <- .FAIR_repo_variable_measured(cols, labels, path_of)
  src <- ifelse(cols$source_file %in% names(path_of), path_of[cols$source_file], cols$source_file)
  samples <- stats::setNames(cols$sample_values %||% rep(NA_character_, nrow(cols)),
                             paste(src, cols$column_name, sep = "\r"))
  # Two columns of a table with the same name get none: looked up by name, both
  # got those of the first.
  samples[names(samples) %in% names(samples)[duplicated(names(samples))]] <- NA
  sheets <- .repo_metadata_sheets(cols, path_of)
  # what data_check says of the table a column is in (see .table_relations()),
  # which .rocrate_variables() moves from the variables to their file
  table_fields <- c(table_kind = "metacheck:tableKind", unit_column = "metacheck:unitVariable",
                    rows_per_unit = "metacheck:rowsPerUnit", unit_evidence = "metacheck:unitEvidence")
  has_kind <- all(names(table_fields) %in% names(cols))
  # (the number of columns of a table described only in outline)
  if ("table_columns" %in% names(cols)) table_fields <- c(table_fields, table_columns = "metacheck:columnCount")
  row_of <- stats::setNames(seq_len(nrow(cols)), paste(src, cols$column_name, sep = "\r"))
  both <- lapply(seq_along(vars), function(i) {
    v <- vars[[i]]
    file <- v[["metacheck:sourceFile"]] %||% NA_character_
    # (by the table's own name: two sheets can have a column of one name)
    sample <- samples[paste(file, v$name, sep = "\r")]
    table <- NULL
    r <- row_of[paste(file, v$name, sep = "\r")]
    if (has_kind && !is.na(r)) {
      table <- lapply(names(table_fields), function(f) cols[[f]][r])
      names(table) <- table_fields
      table <- table[!vapply(table, is.na, logical(1))]
    }
    sheet <- NULL
    s <- match(file, sheets$key)
    if (!is.na(s)) {
      sheet <- list(`metacheck:sheet` = sheets$sheet[s])
      file <- sheets$path[s]
    }
    psychds <- v
    psychds[["metacheck:sourceFile"]] <- NULL
    psychds <- c(psychds, sheet, if (!is.na(file)) list(`metacheck:sourceFile` = file))
    hit <- names(v) %in% names(.repo_metadata_ddi_rename)
    names(v)[hit] <- .repo_metadata_ddi_rename[names(v)[hit]]
    v[["metacheck:valueLabels"]] <- NULL   # the same labels as codeList, as one text
    v[["metacheck:sourceFile"]] <- NULL
    # Example values: the distinct ones among the first five values. None
    # where every value is already listed with its count, and none for an
    # identifier, free text or a column in which every value differs, whose
    # values are not copied into the file.
    private <- identical(v[["metacheck:role"]], "identifier") ||
      isTRUE(v[["metacheck:shape"]] %in% c("all different", "free text"))
    if (length(sample) == 1 && !is.na(sample) && nzchar(sample) && !private &&
        is.null(v[["categoryStatistic"]])) {
      sample <- paste(unique(strsplit(sample, " | ", fixed = TRUE)[[1]]), collapse = " | ")
    } else sample <- NA_character_
    list(ddi = c(v,
      if (!is.na(sample) && nzchar(sample)) list(`metacheck:sampleValues` = unname(sample)),
      sheet,
      if (length(table)) list(`metacheck:table` = table),
      list(`metacheck:sourceFile` = file)), psychds = psychds)
  })
  structure(lapply(both, `[[`, "ddi"), psychds = lapply(both, `[[`, "psychds"))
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
  list(variables = .repo_metadata_variables(cols, labels, path_of), rows = .rocrate_rows(cols, path_of))
}

# The folders of a cache folder the checks are run on, relative to it: the
# folder itself ("") and the unpacked contents of each downloaded archive
# ("<folder>/.archive_members/<name>.contents"). repo_check does not look
# inside a folder whose name starts with a dot, so without these the files of
# a repository that was downloaded as one archive would get no description.
# The ".archive_members" folder is at the top of the folder of one
# repository, and in the folder of each repository in a folder of downloads
# for a paper (download_repo_files()); it was looked for only at the top, so
# the files of every archive of a paper's downloads went undescribed (in
# December 2026, 3% of the CSV files from archives in the preprint crates
# had their variables described, against 72% of the other CSV files).
.repo_metadata_roots <- function(full) {
  dirs <- list.dirs(full, full.names = FALSE, recursive = TRUE)
  inside <- dirs[basename(dirname(dirs)) == ".archive_members" & grepl("[.]contents$", dirs)]
  c("", sort(inside))
}

# Run the checks on the folder `root` of the repository folder `full` and
# give, per check, what the RO-Crate is written from, as the parts of the
# crate keep it (see rocrate-parts.R): repo_check's table of files and the
# licences it found, data_check's tables of the columns and of the files, and
# codebook_check's table of labels and the scales it found (with `scales`).
# Each is a list that begins with `root`, so that the parts of one folder are
# found again, and has `failed` TRUE when the check failed (it gave no result,
# or the result of a module that stopped with an error), so that a crate
# does not take a failed check for one that found nothing.
.repo_metadata_checked <- function(full, root, paper = NULL, scales = FALSE, deposit_files = NULL) {
  ops <- suppressMessages(.repo_metadata_run_checks(if (nzchar(root)) file.path(full, root) else full,
                                                    paper, scales, deposit_files))
  failed <- function(check) is.null(ops[[check]]) || identical(ops[[check]]$traffic_light, "fail")
  list(repo_check = list(root = root, table = ops[["repo_check"]]$table,
                         licence = ops[["repo_check"]]$repo_metadata$license,
                         failed = failed("repo_check")),
       data_check = list(root = root, table = ops[["data_check"]]$table,
                         structure = ops[["data_check"]]$structure, failed = failed("data_check")),
       codebook_check = list(root = root, table = ops[["codebook_check"]]$table,
                             scales_osd = ops[["codebook_check"]]$scales_osd,
                             scales = isTRUE(scales), failed = failed("codebook_check")))
}

# The same, from checks that have already run on a paper (`results`, what
# report_module_run() or report() returned), so that the data files are not
# read a second time for the description. Those checks name a file by its
# repository and its path in it; here every path is given from the top of
# `full`, the folder of downloads, which has one folder per repository: where
# the file was read from (`file_location`), else where download_repo_files()
# stores it (.repo_cache_rel(); a file from an archive in the folder its
# archive was unpacked in, .archive_member_paths()). Each licence is named by
# the address of its repository.
.repo_metadata_from_results <- function(results, full) {
  tidy <- function(p) gsub("^/+", "", gsub("[\\]", "/", p))
  top <- paste0(tolower(full), "/")
  placed <- function(tbl) {
    if (!is.data.frame(tbl) || !nrow(tbl) || !all(c("repo_url", "file_path") %in% names(tbl))) return(tbl)
    col <- function(name) if (name %in% names(tbl)) as.character(tbl[[name]]) else rep(NA_character_, nrow(tbl))
    repo <- col("repo_url")
    rel <- ifelse(is.na(col("file_path")), col("file_name"), col("file_path"))
    path <- rel
    folder <- function(r) vapply(r, function(x) dirname(.repo_cache_rel(x, "x")), character(1), USE.NAMES = FALSE)
    member <- !is.na(repo) & !is.na(col("archive_member"))
    own <- !is.na(repo) & !is.na(rel) & !member & .FAIR_repo_is_web(repo)
    if (any(own)) {
      renamed <- .case_clash_rename(repo[own], rel[own])
      path[own] <- as.character(mapply(.repo_cache_rel, repo[own], renamed, col("provider")[own], USE.NAMES = FALSE))
    }
    if (any(member)) {
      arc <- ifelse(is.na(col("archive_url")), col("file_url"), col("archive_url"))[member]
      key <- gsub("[^A-Za-z0-9._-]+", "_", gsub("^https?://", "", arc))
      path[member] <- file.path(folder(repo[member]), ".archive_members", paste0(key, ".contents"),
                                col("archive_member")[member])
    }
    # where the file was read from, when that is in the folder
    loc <- col("file_location")
    loc[!is.na(loc)] <- normalizePath(loc[!is.na(loc)], winslash = "/", mustWork = FALSE)
    read_from <- !is.na(loc) & startsWith(tolower(loc), top)
    path[read_from] <- substring(loc[read_from], nchar(top) + 1)
    tbl$file_path <- tidy(path)
    tbl
  }
  meta <- results[["repo_check"]]$repo_metadata
  licence <- if (is.data.frame(meta) && all(c("repo_url", "license") %in% names(meta)))
    stats::setNames(as.character(meta$license), meta$repo_url)
  # (the scale_check module returns the scales codebook_check found)
  osd <- results[["scale_check"]]$scales_osd %||% results[["codebook_check"]]$scales_osd
  # the columns in the order of their files' paths, as a check of the folder
  # lists them (a check of a paper lists the files in the repository's order),
  # so that both give the variables the same numbers
  structure_df <- placed(results[["data_check"]]$structure)
  cols <- results[["data_check"]]$table
  if (is.data.frame(cols) && nrow(cols) && is.data.frame(structure_df) &&
      all(c("source_file", "file_path") %in% names(structure_df)) && "source_file" %in% names(cols)) {
    path <- structure_df$file_path[match(cols$source_file, structure_df$source_file)]
    path <- ifelse(is.na(path), cols$source_file, path)
    cols <- cols[order(match(path, sort(unique(path))), seq_len(nrow(cols))), , drop = FALSE]
    rownames(cols) <- NULL
  }
  # (a check that did not run at all did not fail)
  failed <- function(check) identical(results[[check]]$traffic_light, "fail")
  list(repo_check = list(root = "", table = placed(results[["repo_check"]]$table), licence = licence,
                         failed = failed("repo_check")),
       data_check = list(root = "", table = cols, structure = structure_df, failed = failed("data_check")),
       codebook_check = list(root = "", table = results[["codebook_check"]]$table,
                             scales_osd = osd, scales = !is.null(osd),
                             failed = failed("codebook_check")),
       downloads = .repo_metadata_downloads(results))
}

# What a run of the checks on a paper says is missing from the files it
# downloaded, for the RO-Crate: `incomplete`, the repositories whose list of
# files is not complete (repo_check's partial_repos: repo_url, files_listed,
# reason), and `missing`, the files that were listed but not downloaded
# (repo_url, file_name, reason): those whose download failed (data_check's and
# code_check's download_failed) and those left out as too large (data_check's
# download_oversize). NULL when nothing is missing. Only such a run knows
# this; a check of the downloaded folder cannot.
.repo_metadata_downloads <- function(results) {
  rows <- function(x, cols) if (is.data.frame(x) && nrow(x) && all(cols %in% names(x))) x
  partial <- rows(results[["repo_check"]]$partial_repos, c("repo_url", "reason"))
  incomplete <- if (!is.null(partial)) {
    p <- data.frame(repo_url = as.character(partial$repo_url),
                    files_listed = as.integer(partial$files_listed %||% rep(NA_integer_, nrow(partial))),
                    reason = as.character(partial$reason))
    p[!duplicated(p$repo_url), , drop = FALSE]
  }
  missing <- do.call(rbind, c(
    lapply(c("data_check", "code_check"), function(check) {
      f <- rows(results[[check]]$download_failed, c("repo_url", "file_name"))
      if (!is.null(f)) data.frame(repo_url = as.character(f$repo_url), file_name = as.character(f$file_name),
                                  reason = paste0("download failed: ", .download_failed_reason(
                                    f$error %||% rep(NA_character_, nrow(f)))))
    }),
    list({
      o <- rows(results[["data_check"]]$download_oversize, c("repo_url", "file_name"))
      if (!is.null(o)) data.frame(repo_url = as.character(o$repo_url), file_name = as.character(o$file_name),
                                  reason = "larger than the size limit for downloads")
    })))
  if (is.data.frame(missing)) {
    missing <- missing[!duplicated(paste(missing$repo_url, missing$file_name)), , drop = FALSE]
    missing <- missing[order(missing$repo_url, missing$file_name), , drop = FALSE]
    rownames(missing) <- NULL
  }
  if (is.null(incomplete) && !is.data.frame(missing)) return(NULL)
  list(incomplete = incomplete, missing = if (is.data.frame(missing)) missing)
}

# What the checks say about the folder `root` of a repository folder, with
# every path given from the top of the repository: `known` (repo_check's file
# table), `variables` (see .repo_metadata_variables()), `psychds` (the same
# variables with Psych-DS's names), `rows` (the number of rows of each data
# table, named by its path), `not_read` (why a data file gave no columns,
# named by its path: data_check's not_read_reason) and `licence`. `repo`,
# `data` and `codebook` are
# what .repo_metadata_checked() gave for that folder (NULL for a check
# without a result).
.repo_metadata_describe <- function(root, repo = NULL, data = NULL, codebook = NULL) {
  ops <- list(repo_check = list(table = repo$table, repo_metadata = list(license = repo$licence)),
              data_check = list(table = data$table, structure = data$structure),
              codebook_check = list(table = codebook$table, scales_osd = codebook$scales_osd))
  scales <- isTRUE(codebook$scales)
  top <- function(path) if (nzchar(root)) paste(root, path, sep = "/") else path
  known <- ops[["repo_check"]]$table
  known <- if (is.data.frame(known) && nrow(known))
    data.frame(path = top(known$file_path), type = known$data_type, url = known$file_url,
               stringsAsFactors = FALSE)
  described <- .repo_metadata_tables(ops[["data_check"]]$table, ops[["data_check"]]$structure,
                                     ops[["codebook_check"]]$table)
  at_top <- function(vs) lapply(vs, function(v) {
    f <- v[["metacheck:sourceFile"]]
    if (!is.null(f) && !is.na(f)) v[["metacheck:sourceFile"]] <- top(f)
    v
  })
  variables <- at_top(described$variables)
  psychds <- at_top(attr(described$variables, "psychds") %||% list())
  rows <- described$rows
  if (length(rows)) names(rows) <- top(names(rows))
  st <- ops[["data_check"]]$structure
  not_read <- character(0)
  if (is.data.frame(st) && all(c("file_path", "not_read_reason") %in% names(st))) {
    why <- !is.na(st$not_read_reason) & !is.na(st$file_path)
    # (top() of no paths gives one path in a folder of an archive)
    if (any(why)) not_read <- stats::setNames(as.character(st$not_read_reason[why]), top(st$file_path[why]))
  }
  licence <- ops[["repo_check"]]$repo_metadata$license
  sc <- if (isTRUE(scales)) .repo_metadata_scales(ops[["codebook_check"]]$scales_osd, ops[["data_check"]]$table,
                                                 ops[["data_check"]]$structure, ops[["codebook_check"]]$table) else
    list(scales = list(), unassigned = list())
  for (i in seq_along(sc$scales)) sc$scales[[i]]$file <- top(sc$scales[[i]]$file)
  # the scales in the order of their files' paths, whatever order the check
  # took the files in, so that a scale has the same number however the
  # checks were run
  if (length(sc$scales) > 1) {
    of_file <- vapply(sc$scales, function(x) as.character(x$file %||% NA_character_)[1], character(1))
    sc$scales <- sc$scales[order(match(of_file, sort(unique(of_file))), seq_along(of_file))]
  }
  if (length(sc$unassigned)) names(sc$unassigned) <- top(names(sc$unassigned))
  list(known = known, variables = variables, psychds = psychds, rows = rows, not_read = not_read,
       licence = licence[!is.na(licence) & nzchar(licence)],
       scales = sc$scales, unassigned = sc$unassigned)
}

# The scales codebook_check found (its scales_osd), one record per scale and
# data file, for the RO-Crate: the file (its path in the repository), the
# name and where it came from, the instrument's code, the items, the answer
# options, the reliability in that file, the reversed items, what the
# scripts and stored score columns say, the selection rule's probability,
# and whether its items were summed or averaged (.repo_metadata_scoring()).
# A data file stored twice (in two folders, or as .sav and .csv) gives the
# same scale twice: records with the same items whose items have the same
# number of values, of missing values, mean and standard deviation in each
# file (data_check's statistics, to 6 significant digits) are one record,
# of the first file (of the first that has a name, when only some have
# one), with the others' paths as `same_data`. Each record keeps the scale's
# OpenScales record as `.osd` (the records of one scale in several files
# share it), which the crate writes as a file of its own (.rocrate_scales()).
# Also, by file path, the columns data_check judged rating answers that are
# in no scale (.scale_unassigned_items(), from one column). `cols` and
# `structure_df` are data_check's tables, `labels` codebook_check's.
.repo_metadata_scales <- function(osd, cols, structure_df, labels = NULL) {
  none <- list(scales = list(), unassigned = list())
  if (!is.data.frame(cols) || !nrow(cols)) return(none)
  path_of <- character(0)
  if (is.data.frame(structure_df) && all(c("source_file", "file_path") %in% names(structure_df))) {
    ok <- !is.na(structure_df$source_file) & !is.na(structure_df$file_path)
    path_of <- stats::setNames(structure_df$file_path[ok], structure_df$source_file[ok])
    path_of <- path_of[!duplicated(names(path_of))]
  }
  path <- function(f) ifelse(f %in% names(path_of), path_of[f], f)
  num <- function(x) if (is.null(x) || !length(x) || is.na(x[[1]])) NULL else unname(x[[1]])
  scales <- list()
  groups <- list()
  # (a scale measured on several occasions: one record per occasion, each
  # with its own columns, all pointing to the scale's one record)
  for (o in .osd_occasion_views(osd)) {
    d <- o$definition
    mc <- o[["_metacheck"]] %||% list()
    items <- vapply(d$items %||% list(), function(it) as.character(it$id %||% NA_character_), character(1))
    items <- items[!is.na(items)]
    if (length(items) < 2) next
    rel <- mc$reliability
    for (f in unique(unlist(mc$source_files))) {
      groups[[length(groups) + 1L]] <- list(source_file = f, columns = items)
      r <- mc$reliability_by_file[[f]] %||% (if (!is.null(rel) && identical(rel$file, f)) rel)
      name <- d$scale_info$name
      lik <- d$likert_options
      scales[[length(scales) + 1L]] <- Filter(Negate(is.null), list(
        .source = f,
        file = unname(path(f)),
        name = if (length(name) && nzchar(name)) name,
        code = if (length(name) && nzchar(name)) d$scale_info$code,
        abbreviation = d$scale_info$abbreviation,
        name_source = mc$scale_source,
        confidence = mc$confidence,
        items = items,
        reference_items = num(mc$reference$n_items),
        response = if (length(lik)) Filter(Negate(is.null), list(
          points = num(lik$points), min = num(lik$min), max = num(lik$max), source = mc$response_source)),
        item_scoring = mc$item_scoring,
        # a score without its items: a set of scores, not of items (#850)
        total_only = if (identical(mc$kind, "scale_total_only")) TRUE,
        reliability = if (length(r)) Filter(Negate(is.null), list(
          n_complete = num(r$n_complete), alpha = num(r$alpha),
          alpha_standardized = num(r$alpha_standardized), omega_total = num(r$omega_total),
          mean_r = num(r$mean_r), alpha_as_stored = num(r$alpha_as_stored),
          item_rest_r = if (length(r$item_rest_r)) r$item_rest_r)),
        reversed = if (length(r$reversed)) unlist(r$reversed),
        evidence = mc$evidence,
        rule_p = num(mc$rule_p),
        rule_sources = mc$rule_sources,
        scored_as = .repo_metadata_scoring(mc$evidence),
        occasion = attr(o, "occasion"),
        .osd = attr(o, "osd") %||% o))
    }
  }
  scales <- .repo_metadata_same_data(scales, cols)
  sg <- if (length(groups)) {
    g <- data.frame(source_file = vapply(groups, `[[`, "", "source_file"))
    g$columns <- I(lapply(groups, `[[`, "columns"))
    g
  }
  u <- .scale_unassigned_items(sg, cols, min_cols = 1L, labels_df = labels)
  unassigned <- stats::setNames(lapply(u$columns, as.character), unname(path(u$source_file)))
  list(scales = scales, unassigned = unassigned)
}

# One record for a scale found in copies of a data file (see
# .repo_metadata_scales()): `scales` are its records, each with .source,
# the data file as data_check names it; `cols` is data_check's table.
# Records are copies when they have the same items with the same number of
# answers and of missing answers, and, for each item, the same mean and sd
# or, for items of text answers (which have no mean), the same count of each
# answer (value_counts). An item with neither cannot show that two files
# hold the same data, and its scale is not merged.
.repo_metadata_same_data <- function(scales, cols) {
  if (length(scales) < 2) return(lapply(scales, function(s) { s$.source <- NULL; s }))
  stat <- c("n", "n_missing", "mean", "sd")
  sig <- vapply(scales, function(s) {
    h <- cols[cols$source_file %in% s$.source, , drop = FALSE]
    i <- match(s$items, h$column_name)
    if (anyNA(i) || !all(stat %in% names(h))) return(NA_character_)
    v <- lapply(stat, function(k) signif(suppressWarnings(as.numeric(h[[k]][i])), 6))
    vc <- if ("value_counts" %in% names(h)) as.character(h$value_counts[i]) else rep(NA_character_, length(i))
    described <- (!is.na(v[[3]]) & !is.na(v[[4]])) | !is.na(vc)
    if (anyNA(v[[1]]) || anyNA(v[[2]]) || !any(v[[1]] > 0) || !all(described))
      return(NA_character_)
    paste(c(paste(s$items, collapse = "\x01"), vapply(v, paste, "", collapse = ","),
            paste(vc, collapse = "\x01")), collapse = "\x02")
  }, character(1))
  drop <- logical(length(scales))
  for (k in unique(sig[!is.na(sig)])) {
    at <- which(sig %in% k)
    if (length(at) < 2) next
    named <- at[vapply(scales[at], function(s) length(s$name) > 0, logical(1))]
    keep <- if (length(named)) named[1] else at[1]
    others <- setdiff(at, keep)
    scales[[keep]]$same_data <- unique(vapply(scales[others], function(s) s$file, ""))
    drop[others] <- TRUE
  }
  lapply(scales[!drop], function(s) { s$.source <- NULL; s })
}

# How a scale's items were made into a score, by the scripts or a stored
# score column (the evidence of the scale's record, without the statements
# that only compute a reliability): "mean", "sum", "mean or sum" when both
# are found, and NULL when neither is.
.repo_metadata_scoring <- function(evidence) {
  how <- character(0)
  for (e in evidence %||% list()) {
    t <- tolower(paste(e$text %||% "", collapse = " "))
    if (identical(e$kind, "reliability")) next
    if (grepl("mean|average|avg", t)) how <- c(how, "mean")
    else if (grepl("sum|total", t)) how <- c(how, "sum")
  }
  how <- unique(how)
  if (length(how) == 1) how else if (length(how) > 1) "mean or sum"
}

# Where each file of a repository folder (`paths`, from the top of the
# folder) can be got: `file` (the address of the file itself), `repo` (the
# address of its repository) and `archive` (for a file that was unpacked from
# a downloaded archive, the address of that archive), each NA when not known.
# `listing` is the table of files of the repositories (repo_check's table, or
# a platform's list of files): `file_path` (else `file_name`), and any of
# `repo_url`, `file_url`, `archive_url` and `provider`. `url` is the address
# of the repository when the folder holds one repository. A file is found in
# the listing by the place download_repo_files() stores it at (the folder of
# its repository and its path, or its path alone in the folder of one
# repository); a file from an archive by the folder its archive was unpacked
# in (.archive_member_paths()); any other file gets the repository whose
# folder it is in. An address that is not a web address (a path on the
# computer) is left out. Two attributes say how the folder and the listing
# differ: `listed`, for each file, whether the listing has it (or the archive
# it was unpacked from); and `not_downloaded`, the files of the listing that
# are not in the folder (path, name, size, type, url, repo, and `unpacked`:
# an archive whose files are in the folder), NULL when there are none.
.repo_metadata_addresses <- function(paths, listing = NULL, url = NULL) {
  n <- length(paths)
  one <- if (length(url) == 1 && !is.na(url) && nzchar(url)) as.character(url) else NA_character_
  out <- data.frame(file = rep(NA_character_, n), repo = rep(one, n),
                    archive = rep(NA_character_, n), stringsAsFactors = FALSE)
  if (!is.data.frame(listing) || !nrow(listing) || !n) return(out)
  col <- function(name) if (name %in% names(listing)) as.character(listing[[name]]) else
    rep(NA_character_, nrow(listing))
  web <- function(x) ifelse(grepl("^https?://", x), x, NA_character_)
  tidy <- function(p) gsub("^/+", "", gsub("[\\]", "/", p))
  # (.repo_cache_rel() takes one repository at a time)
  place <- function(repo, rel, storage = NA_character_)
    tidy(as.character(mapply(.repo_cache_rel, repo, rel, storage, USE.NAMES = FALSE)))
  # (a repository's address may be listed without "https://": "osf.io/abcde")
  repo <- col("repo_url")
  bare <- !is.na(repo) & grepl("^[A-Za-z0-9-]+([.][A-Za-z0-9-]+)+/", repo)
  repo[bare] <- paste0("https://", repo[bare])
  repo <- web(repo)
  repo[is.na(repo)] <- one
  rel <- ifelse(is.na(col("file_path")), col("file_name"), col("file_path"))
  file_url <- web(col("file_url"))
  archive_url <- web(col("archive_url"))
  paths <- tidy(paths)

  # a file of the listing, at the place it was downloaded to
  own <- !is.na(rel) & is.na(col("archive_member"))
  rel[own] <- .case_clash_rename(repo[own], rel[own])
  in_repo <- ifelse(own & !is.na(repo), place(repo, rel, col("provider")), NA_character_)
  at <- match(paths, in_repo)
  at[is.na(at)] <- match(paths[is.na(at)], ifelse(own, tidy(rel), NA_character_))
  out$file <- file_url[at]
  out$repo[!is.na(at)] <- repo[at[!is.na(at)]]

  # a file from an archive: the address of the archive it was unpacked from
  folder <- regmatches(paths, regexec("(^|/)[.]archive_members/(.+?)[.]contents/", paths))
  folder <- vapply(folder, function(m) if (length(m) == 3) m[3] else NA_character_, character(1))
  archives <- unique(stats::na.omit(c(file_url, archive_url)))
  keys <- gsub("[^A-Za-z0-9._-]+", "_", gsub("^https?://", "", archives))
  out$archive <- archives[match(folder, keys)]

  # any other file: the repository whose folder it is in
  repos <- unique(stats::na.omit(repo))
  top <- sub("/.*$", "", paths)
  by_folder <- repos[match(top, dirname(place(repos, "x")))]
  fill <- is.na(at) & grepl("/", paths) & !is.na(by_folder)
  out$repo[fill] <- by_folder[fill]

  attr(out, "listed") <- !is.na(at) | !is.na(folder)
  # the listing's files that are not in the folder, at the place they would
  # have been downloaded to (in a folder of one repository, their own path)
  plain <- tidy(rel)
  in_folders <- any(paths %in% in_repo) || !any(paths %in% plain)
  would_be <- ifelse(in_folders & !is.na(in_repo), in_repo, plain)
  absent <- own & !is.na(would_be) & !(in_repo %in% paths) & !(plain %in% paths) & !duplicated(would_be)
  if (any(absent)) {
    key_of <- function(u) gsub("[^A-Za-z0-9._-]+", "_", gsub("^https?://", "", u))
    attr(out, "not_downloaded") <- data.frame(
      path = would_be[absent], name = basename(plain[absent]),
      size = suppressWarnings(as.numeric(col("file_size")))[absent],
      type = col("data_type")[absent], url = file_url[absent], repo = repo[absent],
      unpacked = !is.na(file_url[absent]) & key_of(file_url[absent]) %in% stats::na.omit(folder))
  }
  out
}

# The licence field of the RO-Crate: the licence of each repository in the
# folder. `licence` is what is known from elsewhere: a licence the
# repository states (Zenodo's "cc-by-4.0", GitHub's "MIT"), named by the
# address of its repository, or without a name for the whole folder. A
# repository without one has the licence of its LICENSE (or LICENCE,
# COPYING) file at its top, as FAIR_repo() gives it: the top of the folder,
# or, in a folder with one folder per repository, the top of the
# repository's own folder (before, only the top of the folder counted, so in
# such a folder a repository's LICENSE was never found). One licence is
# written as it is, several as a list; none gives "unknown". `files` has
# the paths and the address of each file's repository (`repo`), `ids` the
# files' @ids.
.repo_metadata_licence <- function(files, ids, licence = NULL) {
  # (no licence known from elsewhere: NULL, which cannot be given names below)
  licence <- licence %||% character(0)
  licence <- licence[!is.na(licence) & nzchar(licence)]
  key <- function(u) tolower(sub("/+$", "", sub("^https?://(www[.])?", "", u)))
  named <- if (length(names(licence))) nzchar(names(licence)) else rep(FALSE, length(licence))
  whole <- unname(licence[!named])
  stated <- stats::setNames(unname(licence[named]), key(names(licence)[named]))
  repo <- files$repo %||% rep(NA_character_, nrow(files))

  is_file <- grepl("^(LICEN[CS]E|COPYING)([.][A-Za-z]+)?$", basename(files$path), ignore.case = TRUE)
  depth <- lengths(regmatches(files$path, gregexpr("/", files$path)))
  # the folder of the file's repository in a folder with one folder per repository
  repo_folder <- rep(NA_character_, nrow(files))
  known <- !is.na(repo)
  repo_folder[known] <- vapply(repo[known], function(r) dirname(.repo_cache_rel(r, "x")), "")
  at_top <- is_file & (depth == 0 | (depth == 1 & !is.na(repo_folder) &
                                       sub("/.*$", "", files$path) == repo_folder))

  out <- list()
  if (length(whole)) out <- as.list(unique(whole))
  # each repository: the licence it states, else its LICENSE file
  for (r in unique(repo[known])) {
    if (!is.na(stated[key(r)])) {
      out <- c(out, list(unname(stated[key(r)])))
    } else if (!length(whole)) {
      f <- ids[at_top & depth == 1 & repo %in% r]
      if (length(f)) out <- c(out, list(list(`@id` = f[1])))
    }
  }
  # a LICENSE at the top of the whole folder, when nothing else is known
  if (!length(out) && any(at_top & depth == 0))
    out <- list(list(`@id` = ids[at_top & depth == 0][1]))
  # one licence that two platforms spell differently (GitHub's "MIT" and
  # Zenodo's "mit-license", "CC-BY-4.0" and "cc-by-4.0") is written once,
  # as it was found first: names are compared in small letters, without a
  # last word "license" and without spaces, dashes and underscores
  same <- function(x) if (is.character(x))
    gsub("[ _-]", "", sub("[ _-]*licen[cs]e$", "", tolower(x))) else x
  out <- out[!duplicated(lapply(out, same))]
  if (!length(out)) .FAIR_repo_unknown else if (length(out) == 1) out[[1]] else out
}

# Write ro-crate-metadata.json into `output_dir`. `files` has one row per
# file: `path` (from the top of the repository), `size`, `sha256`, `type`,
# `url`, `stored` and `reason`, of which all but the path may be NA, and
# may have `repo` (the address of the file's repository), `archive` (the
# address of the archive it was unpacked from), `downloaded` (FALSE for a
# file the repository lists that is not in the folder, with `why`) and
# `unlisted` (TRUE for a file in the folder that the repository's list does
# not have) and `not_read` (why a data file gave no columns, or NA).
# `variables` are those of .repo_metadata_variables(), `rows` the number of
# rows of each data table, named by its path, `licence` what is known of the
# licence, `paper` the paper the files belong to (or NULL) and `funding`
# .FAIR_repo_funding() of it. `downloads` (.repo_metadata_downloads(), or
# NULL) is what was missing from the files downloaded: the crate then names
# the repositories whose list of files is incomplete
# (metacheck:repositoriesIncomplete) and the files that were not downloaded
# (metacheck:filesNotDownloaded), each with the reason. `failed` names the
# checks that failed (metacheck:checksFailed), so that what they would have
# described is not taken to be absent. `paper_tasks` are the tasks the paper
# names (.task_paper_tasks(), or NULL when the tasks were not looked for):
# the study as a whole lists them (metacheck:tasksNamedInPaper), also the
# ones that no file could be tied to. Returns the path of the file.
.repo_metadata_write <- function(output_dir, name, url, files, variables, rows, licence,
                                 paper = NULL, funding = NULL, scales = list(),
                                 unassigned = list(), downloads = NULL, failed = character(0),
                                 tasks = list(), paper_tasks = NULL) {
  ids <- .repo_metadata_id(files$path)
  vars <- .rocrate_variables(variables)
  sc <- .rocrate_scales(scales, unassigned, vars, taken = ids)
  # the experimental tasks in the trial-level files (.repo_metadata_tasks())
  tk <- .rocrate_tasks(tasks, ids)
  vars$entities <- sc$variables
  rows_of <- rows
  if (length(rows_of)) names(rows_of) <- .repo_metadata_id(names(rows_of))
  # each scale's definition in the OpenScales format, as a file beside the crate
  for (p in names(sc$osd_files)) .FAIR_repo_write_json(sc$osd_files[[p]], file.path(output_dir, p))

  ref <- .rocrate_ref
  has <- function(x) !is.null(x) && !is.na(x) && nzchar(x)
  file_entities <- lapply(seq_len(nrow(files)), function(i) {
    c(Filter(Negate(is.null), list(
      `@id`          = ids[i],
      `@type`        = "File",
      name           = basename(files$path[i]),
      encodingFormat = .FAIR_repo_encoding_format(files$path[i]),
      contentSize    = if (!is.na(files$size[i])) format(files$size[i], scientific = FALSE, trim = TRUE),
      sha256         = if (!is.na(files$sha256[i])) files$sha256[i],
      contentUrl     = if (has(files$url[i])) files$url[i],
      url            = if (has(files$repo[i])) files$repo[i],
      `metacheck:archiveUrl` = if (has(files$archive[i])) files$archive[i],
      `metacheck:dataType` = if (!is.na(files$type[i])) files$type[i])),
      .rocrate_table_fields(ids[i], vars, rows_of),
      Filter(Negate(is.null), list(
        `metacheck:scales` = if (length(sc$by_file[[ids[i]]])) .rocrate_ref(sc$by_file[[ids[i]]]),
        `metacheck:ratingColumnsNotInScale` = if (length(sc$free[[ids[i]]])) .rocrate_ref(sc$free[[ids[i]]]),
        `metacheck:tasks` = if (length(tk$by_file[[ids[i]]])) .rocrate_ref(tk$by_file[[ids[i]]]),
        `metacheck:stored`        = if (!is.na(files$stored[i])) files$stored[i],
        `metacheck:notStoredReason` = if (!is.na(files$reason[i])) files$reason[i],
        # a file the repository lists that was not downloaded, and a file in
        # the folder of a repository whose list does not have it
        `metacheck:downloaded`    = if (isFALSE(files$downloaded[i])) FALSE,
        `metacheck:notDownloadedReason` = if (isFALSE(files$downloaded[i]) && !is.na(files$why[i])) files$why[i],
        `metacheck:inRepositoryList` = if (isTRUE(files$unlisted[i])) FALSE,
        # a data file that gave no columns, and why (data_check's not_read_reason)
        `metacheck:notRead` = if (!is.null(files$not_read) && !is.na(files$not_read[i])) files$not_read[i])))
  })

  # the paper, when there is one, and how the study was run (mostly
  # "unknown", for the authors to fill in), as FAIR_repo() writes them
  title <- .FAIR_repo_info(paper, "title")
  doi_url <- .FAIR_repo_doi_url(paper)
  # (and the works the paper cites)
  pl <- .rocrate_paper(.FAIR_repo_authors(paper), doi_url, title, funding,
                       references = .rocrate_references(paper, doi_url))
  study <- .rocrate_study(list(), if (!is.null(paper)) paper$id else NA_character_)
  # the licence of each repository, else "unknown", for the authors to fill in
  licence_field <- .repo_metadata_licence(files, ids, licence)

  root <- Filter(Negate(is.null), list(
    `@id`         = "./",
    `@type`       = "Dataset",
    name          = title %||% name,
    description   = paste0("The files of the repository ", name, if (!is.null(url)) paste0(" (", url, ")"),
                           ", as downloaded and described by metacheck ",
                           as.character(utils::packageVersion("metacheck")), "."),
    keywords      = .FAIR_repo_keywords(.FAIR_repo_info(paper, "keywords")),
    citation      = pl$citation,
    datePublished = format(Sys.Date(), "%Y-%m-%d"),
    # the time it was written, to the second: a crate written again is never
    # byte for byte the same file, so a storage service that keeps one copy
    # of each content (pCloud does) stores it anew, and a damaged stored copy
    # is repaired by writing the crate again
    dateModified  = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    author        = pl$author,
    license       = licence_field,
    funding       = pl$funding,
    url           = url,
    hasPart       = ref(c(ids, names(sc$osd_files))),
    `metacheck:repositoriesIncomplete` = if (is.data.frame(downloads$incomplete) && nrow(downloads$incomplete))
      lapply(seq_len(nrow(downloads$incomplete)), function(i) Filter(Negate(is.null), list(
        url = downloads$incomplete$repo_url[i],
        `metacheck:filesListed` = if (!is.na(downloads$incomplete$files_listed[i])) downloads$incomplete$files_listed[i],
        `metacheck:reason` = downloads$incomplete$reason[i]))),
    `metacheck:filesNotDownloaded` = if (is.data.frame(downloads$missing) && nrow(downloads$missing))
      lapply(seq_len(nrow(downloads$missing)), function(i) list(
        name = downloads$missing$file_name[i],
        url = downloads$missing$repo_url[i],
        `metacheck:reason` = downloads$missing$reason[i])),
    `metacheck:checksFailed` = if (length(failed)) as.list(sort(unique(failed))),
    `metacheck:tasksNamedInPaper` = .rocrate_paper_tasks(paper_tasks),
    variableMeasured = if (length(vars$ids)) ref(vars$ids),
    about         = c(study$about, ref(vapply(pl$credit, `[[`, character(1), "@id")))))
  crate <- list(
    `@context` = .rocrate_context(),
    `@graph` = c(list(.rocrate_descriptor(), root), file_entities, sc$osd_entities, vars$entities, sc$entities,
                 tk$entities,
                 pl$paper_entity, pl$grant, pl$funders, study$design, study$lifecycle,
                 pl$credit, pl$author_entities, pl$contacts, pl$reference_entities))

  path <- file.path(output_dir, "ro-crate-metadata.json")
  .FAIR_repo_write_json(crate, path)
  path
}

# Write the variables `psychds` (with the names .FAIR_repo_variable_measured()
# gives them) as a Psych-DS dataset_description.json into `output_dir`, for
# the folder `name` and the paper `paper` (or NULL). The repository's own
# dataset_description.json at its top (`own`, a path), when it has one, is
# completed as FAIR_repo() completes it (.FAIR_repo_merge_description()).
# Returns its path.
.repo_metadata_write_psychds <- function(output_dir, name, psychds, paper = NULL, own = NULL) {
  title <- .FAIR_repo_info(paper, "title") %||% name
  desc <- .FAIR_repo_dataset_description(paper, title, "", psychds)
  theirs <- if (!is.null(own) && file.exists(own))
    tryCatch(jsonlite::fromJSON(own, simplifyVector = FALSE), error = function(e) NULL)
  if (is.list(theirs) && !is.null(names(theirs))) desc <- .FAIR_repo_merge_description(theirs, desc)
  path <- file.path(output_dir, "dataset_description.json")
  .FAIR_repo_write_json(desc, path)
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
#' With `scales = TRUE`, the scales codebook_check finds in the data tables
#' (`extract_scales`, chosen with its selection rule) are described too, each
#' as an entity of
#' type `metacheck:Scale`: its file, its items (the variables), its name and
#' where the name came from (the paper, metacheck's list of instruments),
#' the answer options (and, for a test, that each answer is scored correct
#' (1) or incorrect (0): `metacheck:itemScoring`), Cronbach's alpha and
#' omega in that file, the items
#' that are reversed, what the scripts and stored score columns say about
#' how the items were scored (and from these whether they were summed or
#' averaged: `metacheck:scoredAs`), and the selection rule's probability. A scale found in copies of one data file (stored
#' in two folders, or as .sav and .csv: its items have the same number of
#' values, of missing values, mean and standard deviation in each) is
#' described once, with the other files as `metacheck:sameDataIn`. Each
#' data table lists its scales (`metacheck:scales`) and the columns of rating answers that are in no
#' scale (`metacheck:ratingColumnsNotInScale`; columns codebook_check
#' labels as export machinery, such as PsychoPy's loop counters, are left
#' out), and each item names its
#' scale (`metacheck:inScale`). With `paper`, the checks then read the
#' paper's text, which helps to name the scales. Each scale's definition is
#' also written in the OpenScales format (OSD 1.1.0: its items, answer
#' options and scoring, with metacheck's findings in `_metacheck`), as
#' `openscales/<code>/<code>.osd` in `output_dir`. That file is part of the
#' crate (`conformsTo` the OpenScales specification) and the scale points to
#' it (`subjectOf`).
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
#' It is the RO-Crate [FAIR_repo()] writes, for the folder as it is instead
#' of a reorganised copy, and without what only `FAIR_repo()`'s further checks
#' find (the software the code needs, which files each script reads and
#' writes). Like `FAIR_repo()`, it gives the paper, its authors with their
#' CRediT roles, the contact, the funding and the works the paper cites when
#' `paper` is given (each cited work as Crossref matched it, see
#' [add_bib_match()], else as read from the paper, with the reference as the
#' paper prints it), and the
#' fields metacheck cannot fill in, for the authors to complete: the authors
#' ("unknown" without a paper), the licence when the folder has none, the
#' study design, and when and how the data were collected and processed.
#'
#' @param repo_dir a repository folder, such as a folder in [repo_cache_dir()].
#'   Not needed with `checks = FALSE`.
#' @param output_dir the folder to write `ro-crate-metadata.json` to
#' @param url the address the repository was downloaded from, if known
#' @param contents the list of contents [repo_archive_pack()] returns for the
#'   same folder, if a compact archive was made of it. Each file is then
#'   marked as stored in the archive or not, with the reason, and a file that
#'   was inside a downloaded archive is described too.
#' @param paper the paper the files belong to (a paper object, as [read()]
#'   gives), if known: its title, authors, citation and funding are added.
#' @param psychds if `TRUE`, also write the variables to a Psych-DS
#'   `dataset_description.json` in `output_dir`, with the names Psych-DS
#'   uses (schema.org's, and else metacheck's own). In
#'   `ro-crate-metadata.json` they always have the names of DDI-Lifecycle;
#'   one file cannot have both, as a Psych-DS file may only use schema.org's.
#'   A `dataset_description.json` the repository has at its top is completed,
#'   as [FAIR_repo()] completes it: what its authors wrote is kept, and the
#'   fields and variables they did not give are added.
#' @param scales if `TRUE`, find the scales in the data tables and describe
#'   them (see Details); this runs codebook_check's scale detection, which is
#'   still being validated and takes longer. Default `FALSE`.
#' @param quiet if `FALSE` (default), report what was written
#' @param listing the table of files of the repositories the folder was
#'   downloaded from, if known: `repo_check`'s table, or any table with
#'   `file_path` and one or more of `repo_url`, `file_url` and `archive_url`.
#'   Each file then gets the address it can be downloaded from
#'   (`contentUrl`), the address of its repository (`url`) and, when it was
#'   unpacked from a downloaded archive, the address of that archive
#'   (`metacheck:archiveUrl`). `repo_dir` may be the folder of one
#'   repository or a folder with one folder per repository, as
#'   [repo_cache_dir()] is. Without it, each file gets the address `url`.
#' @param licence the licence the repositories state, if known (as Zenodo,
#'   GitHub or OSF give it, such as "cc-by-4.0" or "MIT"): one value for the
#'   whole folder, or values named by the address of each repository (as in
#'   `listing`'s `repo_url`, or `url`). The checks on the folder download
#'   nothing, so they cannot know it. A repository without a stated licence
#'   gets the LICENSE file at its top, when it has one; a folder with several
#'   repositories gets the licence of each, as a list.
#' @param parts the path of a file to keep the parts of the description in
#'   (an .rds file), or `NULL` (default) to keep none. The description is
#'   written from parts: what each of the three checks found, the list of
#'   files with their hashes, and what is known from elsewhere (`url`,
#'   `listing`, `licence`, `paper` and the paper's funding). Each part is kept
#'   with the version of metacheck that made it and the time. See Details.
#' @param checks if `TRUE` (default), run the checks on the folder and hash
#'   its files. If `FALSE`, run nothing and read no file of the repository:
#'   the description is written again from the file `parts` an earlier call
#'   wrote, with `url`, `listing`, `licence` and `paper` replacing what it
#'   holds when they are given. `contents` and `scales` are then not used.
#' @param results the results of `repo_check`, `data_check` and
#'   `codebook_check` when they have already run on the paper, as
#'   [report_module_run()] or [report()] return them, or `NULL` (default).
#'   The checks are then not run again: the description is written from
#'   these results, and `repo_dir` is the folder the checks downloaded the
#'   files to, with one folder per repository ([repo_cache_dir()], or the
#'   session's folder of downloads). `listing` is then `repo_check`'s table
#'   unless given, and the scales are described when `codebook_check` ran
#'   with `extract_scales = TRUE`.
#'   The description then also says what was missing from the downloads,
#'   which only such a run knows: the repositories whose list of files is
#'   incomplete (`metacheck:repositoriesIncomplete`, from `repo_check`) and
#'   the files that were listed but not downloaded, because the download
#'   failed or the file was too large (`metacheck:filesNotDownloaded`, from
#'   `data_check` and `code_check`), each with the reason. With `parts`, this
#'   is kept as the part `downloads`, also when the folder is checked again
#'   later without `results`.
#' @param name the name the description gives the repository when no paper
#'   gives a title, and in its description; default the name of the folder
#'   `repo_dir`. Give it when the folder's name says nothing, as that of a
#'   folder of downloads.
#' @param tasks if `TRUE`, find the experimental tasks (a Stroop task, a
#'   go/no-go task) in the trial-by-trial files that jsPsych, Inquisit,
#'   E-Prime and Behaverse write, and describe each as a `metacheck:Task`:
#'   its files, the number of participants and of trials, the columns of the
#'   response time, the accuracy and the condition, the mean and standard
#'   deviation of the participants' response times and accuracy (overall and
#'   per condition), and their split-half reliability. It reads every such
#'   file in full. The columns of the folder's other tables that hold the
#'   participants' averages of a task (a mean response time per condition,
#'   a percentage of errors) are listed as its `metacheck:summaryColumns`:
#'   each is compared with the averages of the trials under rules for
#'   excluding outlying trials (bounds and standard deviations, also those
#'   the scripts state), and listed when at least 70% of the participants
#'   agree and the correlation is at least .9, with the rule that agrees
#'   best (`metacheck:trialExclusion`). A task whose name, files or folders
#'   carry the name of a task in the dictionary of tasks (the Cognitive
#'   Atlas, with tasks added by hand) also gets that name as
#'   `metacheck:standardName`, with the task's page in the Atlas when it
#'   has one (`sameAs`) and `metacheck:nameConfidence` ("high" when
#'   `paper` has the full name, else "medium"). A task whose columns fit
#'   certain tasks (a condition "congruent" fits a Stroop, a Simon and a
#'   flanker task) gets the fitting name that `paper` uses in at least two
#'   sentences. The files PsychoPy saves of one session (a file with every
#'   trial, a workbook and a file per loop) count once, and a task links
#'   to the PsychoPy program that wrote it (`metacheck:program`) when the
#'   deposit holds it.
#'
#' @details
#' ## Writing the description again from its parts
#'
#' Reading every data file takes most of the time. With `parts`, what was
#' found is kept, so a later change that does not need the files (the
#' paper's references, the licences, the addresses of the files, how the
#' file is laid out) takes seconds:
#'
#' ```
#' repo_file_metadata(repo, out, paper = paper, parts = "crate-parts.rds")
#' # later, without the repository's files:
#' repo_file_metadata(output_dir = out, paper = newer_paper,
#'                    parts = "crate-parts.rds", checks = FALSE)
#' ```
#'
#' The scales are found from the data itself, so a change to how they are
#' found needs the checks, and the files, again. The tasks can be added on
#' their own: with `checks = FALSE` and `tasks = TRUE`, only the tasks are
#' found in the files of `repo_dir` (the files the parts list), and the rest
#' of the description is kept as the parts hold it. The tasks are named
#' from `paper` when it is given, else from the paper the parts hold:
#'
#' ```
#' repo_file_metadata(repo, out, parts = "crate-parts.rds", checks = FALSE,
#'                    tasks = TRUE)
#' ```
#'
#' A check that failed (it stopped with an error, or ran out of time) is
#' named in the description (`metacheck:checksFailed`), and the parts note
#' it, so that what it would have described is not taken to be absent and
#' the check can be run again on the files.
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
repo_file_metadata <- function(repo_dir = NULL, output_dir, url = NULL, contents = NULL,
                               paper = NULL, psychds = FALSE, quiet = FALSE,
                               listing = NULL, licence = NULL, scales = FALSE,
                               parts = NULL, checks = TRUE, results = NULL, name = NULL,
                               tasks = FALSE) {
  if (!is.null(licence) && !is.character(licence))
    stop("`licence` must be a character vector", call. = FALSE)
  if (!is.null(parts) && (!is.character(parts) || length(parts) != 1 || is.na(parts)))
    stop("`parts` must be the path of one file", call. = FALSE)
  if (!is.null(paper) && !.is_paper(paper))
    stop("`paper` must be a single paper object (see read())", call. = FALSE)
  if (!is.null(name) && (!is.character(name) || length(name) != 1 || is.na(name)))
    stop("`name` must be one name", call. = FALSE)
  if (!is.null(results) && !(is.list(results) && any(c("repo_check", "data_check") %in% names(results))))
    stop("`results` must be the results of repo_check and data_check, as report_module_run() returns them",
         call. = FALSE)
  # one session for the checks and the search for tasks, so that the tasks
  # are found in the tables the data checks read, where they read them in
  # full (.task_read_table()), and those files are not read twice
  if (isTRUE(tasks) && isTRUE(checks)) {
    session_owned <- .session_enter()
    on.exit(.session_exit(session_owned), add = TRUE)
  }
  step <- function(what, expr) {
    t0 <- Sys.time()
    out <- expr
    if (!quiet) message(sprintf("%s: %.1f s", what, as.numeric(Sys.time() - t0, units = "secs")))
    out
  }
  # the repository's own dataset_description.json, which psychds completes
  own <- NULL
  if (isTRUE(checks)) {
    if (!is.character(repo_dir) || length(repo_dir) != 1 || !dir.exists(repo_dir))
      stop("`repo_dir` is not a folder: ", repo_dir, call. = FALSE)
    full <- normalizePath(repo_dir, winslash = "/", mustWork = TRUE)
    own <- file.path(full, "dataset_description.json")
    # the parts the file already holds that are not made here are kept
    p <- .rocrate_parts_read(parts) %||% .rocrate_parts_new()
    p$name <- name %||% basename(full)
    # the names of the repositories' files, also of those not downloaded
    deposit_files <- if (is.data.frame(listing) && nrow(listing)) {
      named <- as.character(listing$file_name %||% rep(NA_character_, nrow(listing)))
      pathed <- as.character(listing$file_path %||% rep(NA_character_, nrow(listing)))
      unique(stats::na.omit(basename(ifelse(is.na(named), pathed, named))))
    }
    checked <- if (!is.null(results)) {
      # the checks ran already; the table of files is repo_check's
      if (is.null(listing)) listing <- results[["repo_check"]]$table
      list(.repo_metadata_from_results(results, full))
    } else {
      lapply(.repo_metadata_roots(full), function(root)
        step(paste0("checks on ", if (nzchar(root)) root else "the folder"),
             .repo_metadata_checked(full, root, paper, scales, deposit_files)))
    }
    for (check in c("repo_check", "data_check", "codebook_check"))
      p <- .rocrate_part_set(p, check, lapply(checked, `[[`, check))
    # what was missing from the downloads: only a run of the checks on a
    # paper knows it, so a check of the folder keeps what the parts hold
    if (!is.null(results)) p <- .rocrate_part_set(p, "downloads", checked[[1]]$downloads)

    # every file. With the list of contents of a compact archive, the files
    # are those it lists (also the files that were inside a downloaded
    # archive, which the folder itself does not hold), with the hash it
    # computed for each stored file; a file it left out as installed software
    # or a system file is not hashed either (#763: 32,227 files of one box
    # were listed and hashed for 256 stored)
    if (is.data.frame(contents) && nrow(contents)) {
      files <- data.frame(path = contents$path, size = contents$size,
                          sha256 = as.character(contents$sha256 %||% rep(NA_character_, nrow(contents))))
      mine <- !grepl("^(installed software|not for a repository|archive: its files|changed while)", contents$reason %||% "")
      need <- is.na(files$sha256) & mine & file.exists(file.path(full, files$path))
      files$sha256[need] <- step("hashes of the files not stored", .sha256_file(file.path(full, files$path[need])))
      files$type <- as.character(contents$type %||% rep(NA_character_, nrow(contents)))
      # whether a compact archive holds the file
      form <- contents$form %||% rep(NA_character_, nrow(contents))
      files$stored <- contents$keep & !(form %in% "unreadable")
      files$reason <- contents$reason
    } else {
      rel <- list.files(full, recursive = TRUE, all.files = TRUE, no.. = TRUE)
      files <- data.frame(path = rel, size = file.size(file.path(full, rel)),
                          sha256 = step("hashes", .sha256_file(file.path(full, rel))),
                          type = rep(NA_character_, length(rel)))
      files$stored <- rep(NA, nrow(files))
      files$reason <- rep(NA_character_, nrow(files))
    }
    files$reason[is.na(files$reason) | !nzchar(files$reason)] <- NA_character_
    p <- .rocrate_part_set(p, "files", files)
    # the experimental tasks in the trial-level files of the folder
    p <- .rocrate_part_set(p, "tasks", if (isTRUE(tasks))
      step("tasks in the trial-level files", .task_standard_names(.repo_metadata_tasks(full, files$path), paper)))
    # what is known from elsewhere is as given now, also when not given
    for (given in c("url", "listing", "licence", "paper"))
      p <- .rocrate_part_set(p, given, get(given))
  } else {
    p <- .rocrate_parts_read(parts)
    if (is.null(p) || is.null(.rocrate_part(p, "files")))
      stop("With `checks = FALSE`, `parts` must be the file of parts an earlier call wrote", call. = FALSE)
    if (is.character(repo_dir) && length(repo_dir) == 1 && dir.exists(repo_dir))
      own <- file.path(normalizePath(repo_dir, winslash = "/", mustWork = TRUE), "dataset_description.json")
    # what is given now replaces what the parts hold; the rest stays
    for (given in c("url", "listing", "licence", "paper"))
      if (!is.null(get(given))) p <- .rocrate_part_set(p, given, get(given))
    if (!is.null(name)) p$name <- name
    # the tasks alone, found in the files of the folder that the parts list:
    # a description made without them gets them without running the checks
    if (isTRUE(tasks)) {
      if (!is.character(repo_dir) || length(repo_dir) != 1 || !dir.exists(repo_dir))
        stop("With `checks = FALSE`, `tasks = TRUE` needs `repo_dir`, the folder of the repository's files",
             call. = FALSE)
      full <- normalizePath(repo_dir, winslash = "/", mustWork = TRUE)
      # the paper the tasks are named from: the one given now, else the one
      # the parts hold (a crate written again from its parts is mostly given
      # no paper), so that a name the paper uses is not lost
      p <- .rocrate_part_set(p, "tasks", step("tasks in the trial-level files",
        .task_standard_names(.repo_metadata_tasks(full, .rocrate_part(p, "files")$path),
                             .rocrate_part(p, "paper"))))
    }
  }

  # the funding the paper states, as FAIR_repo() finds it
  if (!is.null(paper)) {
    fc <- tryCatch(suppressMessages(module_run(paper, "funding_check")), error = function(e) NULL)
    p <- .rocrate_part_set(p, "funding", .FAIR_repo_funding(paper, list(funding_check = fc)))
  } else if (isTRUE(checks)) {
    p <- .rocrate_part_set(p, "funding", NULL)
  }

  path <- .repo_metadata_from_parts(p, output_dir, psychds = psychds, own = own, quiet = quiet)
  if (!is.null(parts)) .rocrate_parts_save(p, parts)
  invisible(path)
}

# Write ro-crate-metadata.json into `output_dir` from the parts of the crate
# of a repository folder (see rocrate-parts.R), and return its path. Nothing
# is read from the repository's files here. The parts are
#   repo_check, data_check, codebook_check   what each check gave, per folder
#            the checks ran on (.repo_metadata_checked())
#   files    one row per file: `path` (from the top of the repository),
#            `size`, `sha256`, and, from the list of contents of a compact
#            archive, `type`, `stored` and `reason`
#   url      the address the repository was downloaded from
#   listing  the table of files of the repositories (see
#            .repo_metadata_addresses())
#   licence  the licences the repositories state
#   paper    the paper the files belong to
#   funding  the funding the paper states (.FAIR_repo_funding())
#   tasks    the experimental tasks in the trial-level files
#            (.repo_metadata_tasks())
# of which only `files` must be there. With `psychds`, the variables are also
# written with Psych-DS's names, completing the repository's own
# dataset_description.json `own` (a path) when there is one.
.repo_metadata_from_parts <- function(parts, output_dir, psychds = FALSE, own = NULL, quiet = TRUE) {
  part <- function(name) .rocrate_part(parts, name)
  # the result of one check for one folder
  of_root <- function(check, root) {
    for (k in part(check) %||% list()) if (identical(k$root, root)) return(k)
    NULL
  }
  roots <- unique(unlist(lapply(c("repo_check", "data_check", "codebook_check"), function(check)
    vapply(part(check) %||% list(), function(k) k$root %||% "", character(1)))))
  found <- lapply(roots, function(root)
    .repo_metadata_describe(root, of_root("repo_check", root), of_root("data_check", root),
                            of_root("codebook_check", root)))

  # every file, with what repo_check knows about it
  files <- part("files")
  url <- part("url")
  paper <- part("paper")
  known <- do.call(rbind, lapply(found, `[[`, "known"))
  at <- if (is.data.frame(known)) match(files$path, known$path) else rep(NA_integer_, nrow(files))
  if (is.data.frame(known)) files$type <- ifelse(is.na(known$type[at]), files$type, known$type[at])
  # (rep(): a folder without files has no rows to give one value to)
  files$url <- if (is.data.frame(known)) known$url[at] else rep(NA_character_, nrow(files))
  # where each file can be got: its own address, its repository's and, for a
  # file from an archive, the archive's (a compact archive lists such a file
  # at "<archive>.contents/<file>", the folder it was unpacked in)
  where <- .repo_metadata_addresses(files$path, part("listing"), url)
  files$url <- ifelse(is.na(where$file), files$url, where$file)
  files$repo <- where$repo
  files$archive <- where$archive
  downloads <- part("downloads")
  # a file in the folder that its repository's list of files does not have
  # (left from an earlier check of a repository that has changed since): said
  # so. It keeps the address of the repository whose folder it is in. Not
  # for a repository whose list is known to be incomplete.
  listed <- attr(where, "listed")
  files$unlisted <- rep(FALSE, nrow(files))
  if (is.logical(listed) && length(listed) == nrow(files)) {
    part_listed <- as.character(downloads$incomplete$repo_url)
    files$unlisted <- !listed & !is.na(files$repo) & !(files$repo %in% part_listed)
  }
  # the files the repositories list that were not downloaded: described from
  # the list alone (no hash), with the reason
  files$downloaded <- rep(NA, nrow(files))
  files$why <- rep(NA_character_, nrow(files))
  extra <- attr(where, "not_downloaded")
  if (is.data.frame(extra) && nrow(extra)) {
    missing <- downloads$missing
    known_why <- if (is.data.frame(missing) && nrow(missing))
      missing$reason[match(paste(extra$repo, extra$name), paste(missing$repo_url, missing$file_name))] else
        rep(NA_character_, nrow(extra))
    why <- ifelse(extra$unpacked, "an archive: its files were unpacked and are described, the archive itself was not kept",
                  ifelse(is.na(known_why), "not downloaded for the checks", known_why))
    extra <- extra[order(extra$path), , drop = FALSE]
    why <- why[order(attr(where, "not_downloaded")$path)]
    files <- rbind(files, data.frame(
      path = extra$path, size = extra$size, sha256 = NA_character_, type = extra$type,
      stored = NA, reason = NA_character_, url = extra$url, repo = extra$repo, archive = NA_character_,
      unlisted = FALSE, downloaded = FALSE, why = why)[names(files)])
  }
  no_type <- is.na(files$type)
  if (any(no_type))
    files$type[no_type] <- data_classify_files(basename(files$path[no_type]), file_path = files$path[no_type])
  # why a data file the checks were given gave no columns
  not_read <- unlist(lapply(found, `[[`, "not_read")) %||% character(0)
  files$not_read <- unname(not_read[files$path])

  variables <- unlist(lapply(found, `[[`, "variables"), recursive = FALSE) %||% list()
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  path <- .repo_metadata_write(output_dir, parts$name, url, files, variables,
                               rows = unlist(lapply(found, `[[`, "rows")),
                               licence = c(part("licence"), unlist(lapply(found, `[[`, "licence"))),
                               paper = paper, funding = part("funding"),
                               scales = unlist(lapply(found, `[[`, "scales"), recursive = FALSE) %||% list(),
                               unassigned = unlist(lapply(found, `[[`, "unassigned"), recursive = FALSE) %||% list(),
                               downloads = downloads,
                               tasks = part("tasks") %||% list(),
                               # (only when the tasks were looked for)
                               paper_tasks = if (!is.null(part("tasks")) && .is_paper(paper))
                                 tryCatch(.task_paper_tasks(paper), error = function(e) NULL),
                               failed = Filter(function(check)
                                 any(vapply(part(check) %||% list(), function(k) isTRUE(k$failed), logical(1))),
                                 c("repo_check", "data_check", "codebook_check")))
  if (isTRUE(psychds)) {
    pd <- .repo_metadata_write_psychds(output_dir, parts$name,
                                       unlist(lapply(found, `[[`, "psychds"), recursive = FALSE) %||% list(),
                                       paper, own = own)
    if (!quiet) message("Wrote the variables with Psych-DS's names to ", pd)
  }
  if (!quiet) message("Described ", nrow(files), " files and ", length(variables), " variables in ", path)
  path
}
