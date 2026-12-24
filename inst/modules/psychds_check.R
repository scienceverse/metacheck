#' Psych-DS Check
#'
#' @description
#' This module checks how close a repository is to the
#' [Psych-DS](https://psych-ds.github.io/) machine-readable dataset standard. It
#' reports which required files are missing, which existing files are in the
#' wrong place, shows the file tree the repository *should* have (with missing
#' items highlighted), and gives concrete suggestions for reaching compliance.
#'
#' @details
#' Psych-DS 1.5 expects, at minimum, a root `dataset_description.json` metadata
#' file, a `data/` directory, and at least one `*_data.csv` file; it recommends
#' a `README`, a `CHANGES` file, and conventional subdirectories (`analysis/`,
#' `results/`, `materials/`, `documentation/`). This module
#' compares those
#' expectations against the repository's actual files, using the classification
#' and columns from `data_check` and, when `codebook_check` ran before it, the
#' variable documentation from `codebook_check`. The light is green when every
#' study with data has them under `data/` in a folder that holds a
#' `dataset_description.json` and a data file with a Psych-DS name, such as
#' `data/study-1_data.csv`.
#'
#' Each repository file is mapped to its Psych-DS destination by type: data →
#' `data/`, code → `analysis/`, materials → `materials/`, documentation →
#' `documentation/`, output → `results/`; a file `data_check` could not
#' classify stays where it is (rename it to include a
#' data/code/materials/output/documentation keyword to get it classified); the
#' root readme (`doc_role == "readme"`) → root
#' `README`. The module then
#' renders the target tree, marking files that are **present**, **missing**
#' (absent — shown in red; `dataset_description.json` is required, `README` and
#' `CHANGES` are recommended), or **misplaced** (present but at the
#' wrong path — shown at the target location annotated with their current
#' location).
#'
#' `data_check` assigns files to studies by rules: the path that names a study,
#' the repository when a paper has several, and the scripts that read or write
#' the file. A data, code, materials or documentation file that no rule places
#' goes to the first study found, or to `ex1` (a file unpacked from an archive
#' can stay without a study). An output file or a file of unknown type gets a
#' study only from its repository or a script, and the root README, licence,
#' `dataset_description.json` and `ro-crate-metadata.json` get none. The
#' language model step for the other files is blocked for now. A multi-study
#' repository is modelled with a `study-<group>/` directory per study (each a
#' complete Psych-DS dataset); files without a study stay outside these
#' folders. When no path or repository split names a study, a single-rooted
#' tree is shown together with a note that subgrouping could not be detected. A materials or
#' documentation file genuinely reused across studies is still owned by
#' exactly one study; a future converter could write the others a reference
#' to it (not a copy) instead of duplicating it.
#'
#' This module only *checks* compliance; it does not modify the repository.
#' `FAIR_repo()` writes a copy of a local folder in the Psych-DS layout, with a
#' `dataset_description.json`.
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object, or NULL to check local
#'   files only (see [test_paper()])
#' @param local_path optional path to a local directory, passed through to
#'   `data_check` / `repo_check` when their output is not already available
#' @param local_only if TRUE, skip online repository lookups (see `repo_check`)
#' @param model the LLM model name (see `llm_model_list()`) used only when
#'   `llm_use(TRUE)`; unused while the language model steps of `data_check`
#'   are blocked
#' @param params a named list passed to `llm()`, used only when `llm_use(TRUE)`;
#'   unused while these steps are blocked
#' @param cache if TRUE, keep downloaded files in a persistent on-disk cache;
#'   passed through to `data_check` when its output is not already available
#' @param skip_on_api_limit if TRUE, skip a file when the host's request limit
#'   is used up instead of waiting for the reset; passed through to `data_check`
#'   in the same case
#' @param llm whether this check may use the language model (TRUE or FALSE). The default copies the global setting `llm_use()`; give TRUE or FALSE to set it for this check only. A check that this check starts itself gets the same value
#'
#' @returns a list
psychds_check <- function(paper, local_path = NULL, local_only = FALSE,
                          model = llm_model(),
                          params = list(),
                          cache = FALSE,
                          skip_on_api_limit = FALSE,
                          llm = llm_use()) {

  .pid <- function(...) .first_paper_id(paper, ...)

  # ── 1. Inputs from data_check (+ codebook_check for documentation) ───────────
  structure_df <- get_prev_outputs("data_check", "structure")
  columns_df   <- get_prev_outputs("data_check", "table")
  group_no_evidence <- get_prev_outputs("data_check", "group_no_evidence")
  if (is.null(structure_df)) {
    # cache/skip_on_api_limit forwarded from this call's own arguments:
    # get_prev_outputs("data_check", ...) is only populated when this module
    # runs as part of the SAME report() chain that already ran data_check --
    # a caller like reproducibility_check() that invokes each module via its
    # own separate module_run() call (no chained pipeline object) always
    # finds this NULL, so this fallback re-fetches the file listing/downloads
    # from scratch on every call. Without forwarding, that redundant fetch
    # silently ignored whatever cache/skip_on_api_limit the caller asked for
    # (confirmed live: this is what still queried Dryad uncached, and waited
    # out its rate limit instead of skipping, even after reproducibility_check
    # -> data_check's OWN direct call was correctly configured).
    mo <- if (!is.null(local_path)) {
      module_run(paper, "data_check", local_path = local_path,
                 local_only = local_only, model = model, params = params,
                 cache = cache, skip_on_api_limit = skip_on_api_limit,
                 llm = llm)
    } else {
      module_run(paper, "data_check", local_only = local_only,
                 model = model, params = params,
                 cache = cache, skip_on_api_limit = skip_on_api_limit,
                 llm = llm)
    }
    structure_df <- mo$structure
    columns_df   <- mo$table
    group_no_evidence <- mo$group_no_evidence
  }
  group_no_evidence <- isTRUE(group_no_evidence)
  labels_df <- get_prev_outputs("codebook_check", "table")
  labels_known <- !is.null(labels_df)

  # repositories data_check refused for their number of files (#706)
  count_refused <- get_prev_outputs("data_check", "count_refused") %||%
    if (exists("mo", inherits = FALSE)) mo$count_refused
  # repositories repo_check could not list in full (#681)
  listing_partial <- get_prev_outputs("repo_check", "partial_repos") %||%
    if (exists("mo", inherits = FALSE)) mo$partial_repos
  listing_gated <- get_prev_outputs("repo_check", "gated_repos") %||%
    if (exists("mo", inherits = FALSE)) mo$gated_repos
  empty <- function(text, pid = .pid(structure_df, columns_df), refused = count_refused,
                    partial = listing_partial, gated = listing_gated) {
    unseen <- c(.repos_not_listed_text(partial, gated, NULL)$summary, refused$message)
    list(
      table = data.frame(),
      summary_table = data.frame(
        paper_id = pid,
        required_met = 0L, required_missing = 0L,
        recommended_met = 0L, recommended_missing = 0L,
        misplaced_n = 0L
      ),
      na_replace = c(required_met = 0, required_missing = 0,
                     recommended_met = 0, recommended_missing = 0,
                     misplaced_n = 0),
      traffic_light = if (length(unseen)) "yellow" else "na",
      summary_text = if (length(unseen)) paste("\n- ", c(text, unseen), collapse = "") else text
    )
  }

  if (is.null(structure_df) || nrow(structure_df) == 0)
    return(empty("We found no repository files to check for Psych-DS compliance."))

  # One paper's files are checked by check_one(); a paper list is checked
  # paper by paper below. Checked together, a list got one summary row for the
  # first paper and 0 for the others (U113).
  check_one <- function(structure_df, columns_df, labels_df, group_no_evidence, pid,
                        partial = listing_partial, gated = listing_gated) {
  # ── 2. File-to-target-path plan (the file/folder organisation logic lives in
  # psychds_file_plan(), shared with reproducibility_check) ────────────────────
  plan <- psychds_file_plan(structure_df, group_no_evidence)
  plan_table <- plan$table
  group_no_evidence <- isTRUE(plan$group_no_evidence)

  if (nrow(plan_table) == 0)
    return(empty("We found no repository files to check for Psych-DS compliance.", pid))

  current_path <- plan_table$current_path
  target_path  <- plan_table$target_path
  # Psych-DS recommends results/ for output, and lets a file it has no folder for
  # lie anywhere (the plan's outputs/ and unknown/ are FAIR_repo()'s)
  target_path <- sub("^((study-[^/]+/)?)outputs/", "\\1results/", target_path)
  stays <- plan_table$data_type %in% c("unknown", NA) |
    (startsWith(target_path, "results/") & grepl("^results/", current_path, ignore.case = TRUE))
  stays <- stays & !is.na(target_path)
  target_path[stays] <- current_path[stays]
  # Two files with one target ("results.csv" and "results.xlsx"): the second
  # would replace the first, so it gets a number. A file in its place keeps its
  # name, and a second file for the top, such as the licence of other people's
  # code, stays in its folder.
  key <- paste(current_path, target_path)
  at <- which(!is.na(target_path) & !duplicated(key))
  at <- at[order(current_path[at] != target_path[at])]
  stem <- sub("(_data)?(\\.[^./]*)?$", "", target_path[at])
  tail <- substring(target_path[at], nchar(stem) + 1L)
  numbered <- paste0(
    substring(make.unique(paste0(tail, "|", stem), sep = ""), nchar(tail) + 2L), tail)
  for_top <- grepl("^(study-[^/]+/)?[^/]+$", target_path[at])
  target_path[at] <- ifelse(numbered != target_path[at] & for_top, current_path[at], numbered)
  target_path <- target_path[match(key, key)]
  misplaced <- current_path != target_path &
    (plan_table$status == "move" | target_path != plan_table$target_path)
  misplaced <- misplaced %in% TRUE
  doc_role <- if ("doc_role" %in% names(structure_df))
    structure_df$doc_role else rep(NA_character_, nrow(structure_df))
  groups   <- plan_table$group
  study_groups <- unique(groups[!is.na(groups)])
  have_groups  <- length(study_groups) > 0
  multi_study  <- length(study_groups) > 1
  n_files <- nrow(plan_table)
  is_data <- !is.na(plan_table$data_type) & plan_table$data_type == "data"

  # ── 3. Required / recommended compliance items ───────────────────────────────
  file_names_lc <- tolower(basename(current_path))
  has_data_files   <- any(is_data)
  # The standard's data/ folder: a data file under "data/" at the top of the
  # dataset, which may sit in one folder (a study's folder, or the folder a zip
  # of the deposit unpacks into). Any data file anywhere met it, so 56 of 64
  # Meta-Psychology papers with data files met it with none under data/ (#695,
  # point 33). A path inside an archive is read without the archive's name,
  # unless the archive itself lies in data/.
  full_lc <- tolower(gsub("\\\\", "/", current_path %||% ""))
  in_archive <- substr(full_lc, 1, nchar(full_lc) - nchar(.plan_strip_archive(full_lc)))
  in_archive[grepl("^(?:[^/]+/)?data/", in_archive)] <- ""
  path_lc <- substring(full_lc, nchar(in_archive) + 1L)
  in_data_dir <- grepl("^(?:[^/]+/)?data/", path_lc)
  has_data_dir     <- any(is_data & in_data_dir)
  # The top of a dataset is the top of the repository, the folder data/ is in, or
  # where the plan puts a file: a dataset_description.json (BIDS has one too) or
  # README elsewhere is not the dataset's own. Folders are compared within one
  # repository and one archive.
  place <- paste(structure_df$repo_url %||% rep("", n_files), in_archive)
  own_folder <- paste(place, sub("[^/]*$", "", path_lc))
  data_top <- paste(place, sub("^((?:[^/]+/)??)data/.*$", "\\1", path_lc, perl = TRUE))
  at_top <- !grepl("/", .plan_relative_paths(current_path), fixed = TRUE) |
    grepl("^(study-[^/]+/)?[^/]+$", target_path) |
    own_folder %in% data_top[is_data & in_data_dir]
  is_desc <- at_top & file_names_lc %in% "dataset_description.json"
  has_dataset_desc <- any(is_desc)
  has_readme       <- any(at_top & doc_role %in% "readme" &
    !file_names_lc %in% c("dataset_description.json", "ro-crate-metadata.json"))
  has_changes      <- any(grepl("^changes(\\.|$)", file_names_lc))

  # Are the data columns describable (so a valid variableMeasured could exist)?
  n_columns   <- if (!is.null(columns_df)) nrow(columns_df) else 0L
  describable <- n_columns > 0
  # no columns, but data files that were not downloaded: they may have them
  n_not_read <- if (describable) 0L else sum(is.na(structure_df$file_location[is_data]))
  not_read <- n_not_read > 0

  # Documentation coverage from codebook_check, if available. As there, a column
  # that survey or experiment software probably added is not counted.
  n_software <- sum(labels_df$label_method %in% "paradata_rule")
  n_counted <- n_columns - n_software
  n_documented <- if (!is.null(labels_df) && "label_status" %in% names(labels_df))
    sum(labels_df$label_status %in% c("labelled", "llm")) - n_software else 0L

  required <- list(
    c(item = "dataset_description.json",
      met = has_dataset_desc,
      detail = "Root metadata file describing the dataset (required)."),
    c(item = "data/ directory with data files",
      met = has_data_dir,
      detail = "At least one machine-readable data file under data/ (required)."),
    c(item = "describable variables (variableMeasured)",
      met = describable,
      detail = "Data files must have columns that can be read, so that variableMeasured can list them (required). This check does not read dataset_description.json, so it cannot say whether they are listed there.")
  )
  recommended <- list(
    c(item = "README", met = has_readme,
      detail = "A README at the repository root (recommended)."),
    c(item = "CHANGES", met = has_changes,
      detail = "A CHANGES file logging dataset versions (recommended)."),
    if (labels_known) c(item = "variable descriptions", met = n_documented > 0,
      detail = "Codebook descriptions for variables improve reuse (recommended; see codebook_check).")
  )
  recommended <- recommended[lengths(recommended) > 0]

  req_met  <- vapply(required,    function(x) isTRUE(as.logical(x[["met"]])), logical(1))
  rec_met  <- vapply(recommended, function(x) isTRUE(as.logical(x[["met"]])), logical(1))
  req_status <- ifelse(req_met, "present", "missing")
  if (not_read) req_status[3] <- "not checked"
  n_req_missing <- sum(req_status == "missing")
  n_rec_missing <- sum(!rec_met)
  n_misplaced   <- sum(misplaced)

  # ── 5. Traffic light ─────────────────────────────────────────────────────────
  # A complete dataset has, in one folder, a dataset_description.json and a data/
  # folder with a data file whose name Psych-DS accepts (not one inside an archive
  # in data/). One dataset may hold several studies, but every study with data
  # must have some in a complete one.
  valid <- is_data & in_data_dir & data_top %in% own_folder[is_desc] &
    path_lc == .plan_strip_archive(path_lc) &
    grepl("^([a-z]+-[a-zA-Z0-9]+_)+data\\.(csv|tsv)$", basename(current_path))
  in_complete <- is_data & in_data_dir & data_top %in% data_top[valid]
  with_data <- if (multi_study) stats::na.omit(groups[is_data])
  compliant <- all(req_met) && any(valid) && all(with_data %in% groups[in_complete])
  not_listed <- .repos_not_listed_text(partial, gated, structure_df$repo_url)
  tl <- if (!is.null(not_listed$summary)) "yellow"              # files went unseen (#681)
        else if (compliant) "green"                             # already compliant
        else if (has_data_files && (describable || not_read)) "yellow"  # convertible
        else "red"                                              # not convertible yet

  # ── 6. Build the required-vs-present tree ────────────────────────────────────
  # a file whose table is to be saved as CSV, with the original kept beside it:
  # moving it to a name that ends in .csv would give a broken CSV file
  to_csv <- plan_table$convert %in% TRUE & grepl("\\.csv$", target_path)
  # Each node carries a status used for colour: present / missing / move.
  present_nodes <- data.frame(
    path    = target_path,
    status  = ifelse(misplaced, "move", "present"),
    note    = ifelse(misplaced, paste0(ifelse(to_csv, "save as CSV from ", "move from "), current_path), ""),
    stringsAsFactors = FALSE
  )

  # Required scaffolding that must appear even if absent. `is_dataset` marks a
  # root that is a real Psych-DS dataset (needs dataset_description.json); the
  # collection root of a multi-study repository is NOT a dataset, so it gets only
  # the BIDS-style root README/CHANGES, no dataset_description.json.
  # With several studies, a study lacks the file when none is in its folder or in
  # the folder that holds its data/.
  lacks_desc <- function(prefix) {
    own <- paste0("study-", groups, "/") %in% prefix
    !any(is_desc & (own | own_folder %in% data_top[is_data & in_data_dir & own]))
  }
  scaffold <- function(prefix = "", is_dataset = TRUE) {
    rows <- list(
      c(path = paste0(prefix, "README"),  req = !has_readme),
      c(path = paste0(prefix, "CHANGES"), req = !has_changes)
    )
    if (is_dataset)
      rows <- c(list(c(path = paste0(prefix, "dataset_description.json"),
                       req = if (multi_study) lacks_desc(prefix) else !has_dataset_desc)), rows)
    do.call(rbind, lapply(rows, function(r) data.frame(
      path = r[["path"]],
      status = if (isTRUE(as.logical(r[["req"]]))) "missing" else "present-scaffold",
      note = "", stringsAsFactors = FALSE)))
  }
  # Scaffolding: in a multi-study repo, each study-<group>/ is a full dataset,
  # and the collection root gets README/CHANGES only (no dataset_description.json,
  # since the root is a collection of datasets, not itself one — see Option A in
  # convert_psychds). A single study is one flat dataset at the root.
  scaffold_nodes <- if (multi_study)
    rbind(do.call(rbind, lapply(paste0("study-", study_groups, "/"), scaffold)),
          scaffold("", is_dataset = FALSE))
  else scaffold("")
  # Only show missing scaffolding (present README/desc already appear as files).
  scaffold_nodes <- scaffold_nodes[scaffold_nodes$status == "missing", , drop = FALSE]

  tree_nodes <- rbind(present_nodes, scaffold_nodes)
  tree_html  <- psychds_tree_html(tree_nodes)

  # ── 7. Suggestions ───────────────────────────────────────────────────────────
  suggestions <- character(0)
  for (r in required[req_status == "missing"])
    suggestions <- c(suggestions, paste0("**Add** ", r[["item"]], " — ", r[["detail"]]))
  if (n_misplaced > 0) {
    mv <- which(misplaced)
    ex <- utils::head(mv, 5)
    for (i in ex)
      suggestions <- c(suggestions,
        if (to_csv[i])
          sprintf("**Save** the table in `%s` as a CSV file, `%s`, and keep the original next to it.",
                  current_path[i], target_path[i])
        else sprintf("**Move** `%s` → `%s`.", current_path[i], target_path[i]))
    if (length(mv) > 5)
      suggestions <- c(suggestions,
        sprintf("...and %d more file%s to relocate.", length(mv) - 5,
                plural(length(mv) - 5)))
  }
  if (labels_known && describable && n_documented < n_counted)
    suggestions <- c(suggestions, sprintf(
      "**Document** the %d of %d data column%s without a codebook description (see codebook_check).",
      n_counted - n_documented, n_counted, plural(n_counted)))
  for (r in recommended) if (!isTRUE(as.logical(r[["met"]])))
    suggestions <- c(suggestions, paste0("**Add** ", r[["item"]], " — ", r[["detail"]]))

  # ── 8. Report ────────────────────────────────────────────────────────────────
  summary_text <- if (compliant) {
    "This repository already contains the files required for a Psych-DS dataset."
  } else {
    c(
      sprintf("%d of %d required Psych-DS item%s present; %d missing.",
              sum(req_met), length(req_met), plural(length(req_met)), n_req_missing),
      if (all(req_met)) paste(
        if (any(valid)) "Not every study has its data under `data/` in a folder with" else "No folder has",
        "both a `dataset_description.json` and a data file with a Psych-DS name, such as `data/study-1_data.csv`."),
      if (not_read) sprintf(
        "%d of %d data file%s %s not downloaded, so we could not check that the data have columns. Run the check on a local copy of the repository (`local_path`).",
        n_not_read, sum(is_data), plural(sum(is_data)), plural(n_not_read, "was", "were")),
      if (n_misplaced > 0) sprintf(
        "%d file%s %s not where the suggested Psych-DS layout puts %s.",
        n_misplaced, plural(n_misplaced), plural(n_misplaced, "is", "are"),
        plural(n_misplaced, "it", "them")),
      if (n_rec_missing > 0) sprintf(
        "%d recommended item%s missing.", n_rec_missing, plural(n_rec_missing))
    ) |> paste("\n- ", x = _, collapse = "")
  }

  report <- c(sprintf(
    "This module checks the repository against the Psych-DS dataset standard. We examined %d file%s%s.",
    n_files, plural(n_files),
    if (have_groups) sprintf(" across %d study group%s", length(study_groups),
                             plural(length(study_groups))) else ""
  ))
  if (!is.null(not_listed$summary)) {
    summary_text <- paste0("\n- ", not_listed$summary, if (compliant) "\n- ", summary_text)
    report <- c(report, not_listed$report)
  }

  # Compliance checklist table.
  checklist <- data.frame(
    Requirement = c(vapply(required, `[[`, character(1), "item"),
                    vapply(recommended, `[[`, character(1), "item")),
    Level  = c(rep("required", length(required)),
               rep("recommended", length(recommended))),
    Status = c(req_status,
               ifelse(rec_met, "present", "missing")),
    Detail = c(vapply(required, `[[`, character(1), "detail"),
               vapply(recommended, `[[`, character(1), "detail"))
  )
  report <- c(report, "#### Compliance Checklist",
              scroll_table(checklist, maxrows = 10))

  # Target tree.
  report <- c(report, "#### Target Psych-DS Structure",
              "The tree below shows the Psych-DS layout this repository should have. Files in <span style=\"color:#c0392b\">red</span> are missing (`dataset_description.json` is required, `README` and `CHANGES` are recommended); files annotated *(move from ...)* or *(save as CSV from ...)* exist but are in another place or format.",
              tree_html)
  if (group_no_evidence) {
    # Every file always resolves to a real study group now (there is no
    # "shared"/ungrouped state), so this can no longer mean "grouping failed" —
    # it means grouping succeeded only via the blanket "ex1" default: no file
    # path, repository split, code reference, or LLM answer named a study
    # anywhere in this repository. Worth flagging distinctly from a genuinely
    # detected single study, since the layout below is a guess, not evidence.
    report <- c(report,
      paste0("*Study subgrouping could not be detected: no file path or ",
             "repository split names a study",
             # (neither LLM remark while data_check's LLM study grouping is
             # blocked, see .data_llm_classify(), #893)
             if (.data_llm_classify() && !llm_use()) ", and no LLM was used" else "",
             ". Every file was placed in a single default study (`ex1`) rather ",
             "than from real evidence. If this repository contains multiple ",
             "studies, name the study in the file or folder names ",
             "(`study1/`, `study-2_data.csv`)",
             if (.data_llm_classify() && !llm_use()) " or run with `llm_use(TRUE)`" else "",
             " so a multi-study Psych-DS layout can be modelled.*"))
  }

  # Suggestions.
  if (length(suggestions) > 0) {
    report <- c(report, "#### Suggestions",
                paste0("- ", suggestions, collapse = "\n"))
  }

  # ── 9. Summary table + return ────────────────────────────────────────────────
  summary_table <- data.frame(
    paper_id            = pid,
    required_met        = sum(req_met),
    required_missing    = n_req_missing,
    recommended_met     = sum(rec_met),
    recommended_missing = n_rec_missing,
    misplaced_n         = n_misplaced
  )

  # The table is the plan as psychds_file_plan() gave it (plan_table, above),
  # with its `referenced_by` column: which OTHER studies reuse a file, so that
  # convert_psychds() can write a reference into each of those studies' own
  # metadata instead of copying the file. It was built a second time here,
  # column for column, which undid the plan's repair of a missing file name.
  list(
    table = plan_table,
    summary_table = summary_table,
    na_replace = c(required_met = 0, required_missing = 0,
                   recommended_met = 0, recommended_missing = 0,
                   misplaced_n = 0),
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
  }

  all_ids <- if (.is_paper_list(paper)) paper_id(paper) else character(0)
  by_paper <- length(all_ids) > 1 && "paper_id" %in% names(structure_df) &&
    any(structure_df$paper_id %in% all_ids)
  if (!by_paper)
    return(check_one(structure_df, columns_df, labels_df, group_no_evidence,
                     .pid(structure_df, columns_df)))

  # each paper from its own files, codebook columns and labels
  own_rows <- function(df, id) {
    if (is.null(df) || !"paper_id" %in% names(df)) return(df)
    df[df$paper_id %in% id, , drop = FALSE]
  }
  per <- lapply(all_ids, function(id) {
    s <- own_rows(structure_df, id)
    partial <- own_rows(listing_partial, id)
    gated <- own_rows(listing_gated, id)
    if (!nrow(s)) return(empty("We found no repository files to check for Psych-DS compliance.", id, NULL,
                               partial, gated))
    check_one(s, own_rows(columns_df, id), own_rows(labels_df, id), group_no_evidence, id, partial, gated)
  })
  # papers with a repository that was not listed in full: yellow, but what was
  # seen does not say whether they could be converted
  partly <- vapply(all_ids, function(id) !is.null(.repos_not_listed_text(
    own_rows(listing_partial, id), own_rows(listing_gated, id), own_rows(structure_df, id)$repo_url)$summary),
    logical(1))

  table <- dplyr::bind_rows(lapply(seq_along(per), function(k) {
    tb <- per[[k]]$table
    if (nrow(tb)) tb$paper_id <- all_ids[k]
    tb
  }))
  summary_table <- dplyr::bind_rows(lapply(per, `[[`, "summary_table"))
  lights <- vapply(per, `[[`, character(1), "traffic_light")
  summary_text <- sprintf(
    "Of %d papers, %d already contain%s the files required for a Psych-DS dataset, %d could be converted, %d could not be converted yet, and %d had no repository files to check.",
    length(per), sum(lights == "green"), plural(sum(lights == "green"), "s", ""),
    sum(lights == "yellow" & !partly), sum(lights == "red"), sum(lights == "na"))
  if (any(partly)) summary_text <- sprintf(
    "%s For %d paper%s, not every file of the repositories could be listed.",
    summary_text, sum(partly), plural(sum(partly)))
  # named once: a refused repository's record does not say which paper has it
  summary_text <- .count_refused_note(summary_text, count_refused)$summary_text %||% summary_text
  # one section per paper; its own headings one level down
  report <- unlist(lapply(seq_along(per), function(k) {
    r <- per[[k]]$report %||% per[[k]]$summary_text
    c(sprintf("#### Paper %s", all_ids[k]), sub("^#### ", "##### ", r))
  }))

  list(
    table = table,
    summary_table = summary_table,
    na_replace = c(required_met = 0, required_missing = 0,
                   recommended_met = 0, recommended_missing = 0,
                   misplaced_n = 0),
    traffic_light = "info",
    report = report,
    summary_text = summary_text
  )
}

# ── Module-local helper ───────────────────────────────────────────────────────

# Render a set of target paths as an HTML <pre> tree. `nodes` is a data.frame
# with `path`, `status` ("present" | "move" | "missing" | "present-scaffold"),
# and `note`. Missing leaves are shown in red; move leaves carry their note.
psychds_tree_html <- function(nodes) {
  # a file with neither name nor path has no place in the tree
  if (!is.null(nodes)) nodes <- nodes[!is.na(nodes$path) & nzchar(nodes$path), , drop = FALSE]
  if (is.null(nodes) || nrow(nodes) == 0) return("")
  nodes <- nodes[!duplicated(nodes$path), , drop = FALSE]
  norm  <- gsub("\\\\", "/", nodes$path)
  status_of <- setNames(nodes$status, norm)
  note_of   <- setNames(nodes$note %||% rep("", nrow(nodes)), norm)

  parts_list <- lapply(strsplit(norm, "/", fixed = TRUE),
                       function(x) x[nzchar(x)])

  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }

  lines <- character(0)
  # `parents` is the accumulated path to the current subset's parent.
  walk <- function(subset, parents, prefix = "") {
    heads <- vapply(subset, function(x) x[[1]], character(1))
    order_heads <- unique(heads)
    has_child <- vapply(order_heads, function(h)
      any(vapply(subset[heads == h], length, integer(1)) > 1), logical(1))
    order_heads <- order_heads[order(!has_child, tolower(order_heads))]

    for (i in seq_along(order_heads)) {
      h    <- order_heads[[i]]
      idx  <- heads == h
      tails <- lapply(subset[idx], function(x) x[-1])
      is_last <- i == length(order_heads)
      child_exists <- any(vapply(tails, length, integer(1)) > 0)
      branch <- if (is_last) "└── " else "├── "
      next_prefix <- paste0(prefix, if (is_last) "    " else "│   ")

      full  <- if (nzchar(parents)) paste0(parents, "/", h) else h
      label <- paste0(h, if (child_exists) "/" else "")
      # Safe lookup: intermediate directories are not keys in status_of/note_of.
      st    <- if (full %in% names(status_of)) status_of[[full]] else ""
      note  <- if (full %in% names(note_of))   note_of[[full]]   else ""

      styled <- if (identical(st, "missing")) {
        sprintf("<span style=\"color:#c0392b\">%s  ← missing</span>", esc(label))
      } else if (identical(st, "move") && nzchar(note)) {
        sprintf("%s <span style=\"color:#b9770e\">(%s)</span>", esc(label), esc(note))
      } else esc(label)

      lines <<- c(lines, paste0(esc(prefix), branch, styled))
      keep <- vapply(tails, length, integer(1)) > 0
      if (any(keep)) walk(tails[keep], full, next_prefix)
    }
  }
  walk(parts_list, "")

  paste0("<pre style=\"line-height:1.4\">\n",
         paste(lines, collapse = "\n"), "\n</pre>")
}
