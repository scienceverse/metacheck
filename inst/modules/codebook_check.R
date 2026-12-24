#' Codebook Check
#'
#' @description
#' This module checks whether the data columns in a repository are documented in
#' a codebook or README. It locates codebook/readme files, extracts the variable
#' definitions they contain, matches those definitions against the data columns
#' extracted by `data_check`, and reports documentation coverage: how many data
#' columns are documented, and which documented variables are never used.
#'
#' @details
#' The Codebook Check module consumes the columns and file classification
#' produced by `data_check` (and, transitively, `repo_check`). Files classified
#' as `codebook` or `readme` are parsed with `parse_codebook()`, which reads
#' structured tables (CSV/TSV/Excel/ODS, or a table in a Markdown file, with a
#' variable-name column and a label column), JSON files that give each variable
#' a name and a label, embedded labels in SPSS, Stata, SAS, JASP and jamovi
#' files, and Qualtrics (.qsf) and LimeSurvey (.lss) survey files. Plain text
#' (txt/docx/pdf/rtf/odt) gives definitions only with `llm_use(TRUE)`. Embedded haven labels from data files
#' are also harvested directly.
#'
#' Each data column is then matched against the parsed variable definitions with
#' `match_column_labels()`, using normalised-name matching with experiment-group
#' scoping, haven-label priority, and rule-based label-equivalence merging.
#' Columns that survey or experiment software probably added, such as
#' `StartDate`, and that no codebook describes are not counted.
#'
#' Beyond the variable label, the module harvests the DDI-style per-variable
#' properties a source supplies: the **value labels / code list** (the
#' 1="Strongly disagree"…5="Strongly agree" mapping — from SPSS/Stata value
#' labels and from a codebook "values"/"coding" column), the **missing-value
#' scheme** (which codes denote missingness, from haven declared missings and
#' labels that read as "refused"/"n/a"), and **question text**
#' when present. These are carried onto the matched
#' data columns and exported into the Psych-DS `variableMeasured` (as a
#' schema.org code list plus namespaced `metacheck:` fields).
#'
#' The module defaults to **rules-only** when `llm_use(FALSE)`. When
#' `llm_use(TRUE)`, three optional LLM tiers run: parsing unstructured codebook
#' text that the rules could not handle, fuzzy-matching still-unlabelled columns
#' to still-unmatched codebook variables, and merging conflicting label
#' definitions into a single canonical label.
#'
#' The language model steps that FIND scales (the instruments the paper names,
#' matching groups of columns to them, and scales the model makes up from the
#' columns) are blocked for now, whatever `llm_use()` or the `llm` argument
#' says: measured on 2026-12-13, the model found scales no better than the
#' rules. Naming the scales the rules found still uses the model, with
#' `llm_use(TRUE)`, `llm = TRUE` or `llm_scale_names = TRUE`.
#'
#' **Finding and naming scales: what works.** What authors can do so that
#' the scales in their data are found and named (`extract_scales = TRUE`),
#' with how often each worked on 1,361 scales labelled by hand in 303 shared
#' data files (measured 2026-12-13 with `scale_method = "rule"` and no LLM;
#' the selection rule's weights were fitted on these files, so the rates are
#' somewhat optimistic; scienceverse-database,
#' work/scale_eval/35_best_practices.R):
#'
#' - Name the item columns of a scale with one shared start and the item
#'   number (`DASS_1` to `DASS_21`, `pi1` to `pi7`). Such scales were found
#'   84% of the time, other scales 43%.
#' - Give the wording of each item: as variable labels in the data file
#'   (SPSS .sav, Stata .dta, jamovi .omv, JASP .jasp), in a codebook, or in
#'   the Qualtrics .qsf file. With numbered columns, 94% of the scales were
#'   found, against 78% without the wording.
#' - Define the instrument in the paper with its abbreviation ("the
#'   Depression Anxiety Stress Scales (DASS-21)"), and begin the item columns
#'   with that same abbreviation. This is the surest way to have metacheck
#'   name a scale without an LLM: 81% of such scales with numbered columns were found and
#'   named correctly, 25% of those without numbered columns (16 scales), and
#'   1% or less of the scales the paper gives no abbreviation for. With the
#'   item wording as well, 10 of 10 scales (in 4 data files) were found and
#'   named, too few to promise it.
#' - A subscale's columns can add its name after the abbreviation
#'   (`DASS_Stress_1`): an English word there is added to the scale's name
#'   ("Depression Anxiety Stress Scales: Stress"). Not measured yet.
#' - Without the paper's abbreviation, a scale is named, with low confidence,
#'   by the English words its column names begin with
#'   (`National_Identification_1`: "National Identification"); 9% of all
#'   scales were found and named correctly that way.
#'
#' <validation>This module has not been validated. All checks in the codebook_check module have unknown error rates. Carefully evaluate the output of this module. You can help improve this module by reporting an issue on GitHub.</validation>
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
#' @param extract_scales if TRUE, also identify psychometric scales and
#'   behavioural tasks represented in the data (column-prefix grouping,
#'   dictionary/manuscript matching; with `llm_use(TRUE)` the LLM only names
#'   the scales found), and report them in a "Scales"/"Tasks"
#'   section. This part of the module is experimental and has not been
#'   validated, so it defaults to FALSE; set TRUE to opt in.
#' @param extract_tasks if TRUE, also find the experimental tasks in the
#'   trial-level data files (one row per trial, with a response time or an
#'   accuracy column), as [repo_file_metadata()] does for the RO-Crate, name
#'   them from the names of their files and from the paper, and report them
#'   in the "Tasks" section with feedback on how the files are named: files
#'   that do not say which task they hold, files of one folder that their
#'   names keep apart, files with the same trials as another, and files in
#'   which only a column tells tasks apart. Only the files that `data_check`
#'   has on disk are read, so the report gives no numbers of participants or
#'   trials. Experimental and not validated, as `extract_scales`, whose value
#'   is the default.
#' @param scale_method how the groups of columns that are scales are chosen
#'   (only relevant when `extract_scales = TRUE`): "rule" (the default) judges
#'   every set of columns that the names, answers, labels, scripts, jamovi
#'   files and stored scores propose with weights fitted on 500 labelled data
#'   files, and keeps the likely scales that do not overlap; "groups" keeps
#'   the groups by name prefix and the scripts, without those that have too
#'   few complete rows or an alpha below .3.
#' @param codebook_max_calls the maximum number of LLM calls a single tier will
#'   make (default 40): the number of 100-line text blocks per unstructured
#'   codebook file, and the number of requests that match unlabelled columns to
#'   codebook variables (one per 50 columns by 50 variables) or merge
#'   conflicting labels. This is an upfront gate: a codebook file or a tier
#'   that would need more calls than this is skipped (not truncated) with a
#'   message naming `codebook_max_calls` and the number needed. Naming the
#'   scales with the LLM (one call per data file with scales to name, only when
#'   `extract_scales = TRUE`) is different: it stops after this many data
#'   files, without a message.
#' @param model the LLM model name (see `llm_model_list()`) used only when
#'   `llm_use(TRUE)` or `llm_scale_names = TRUE`
#' @param params a named list passed to `llm()`, used only when `llm_use(TRUE)`
#'   or `llm_scale_names = TRUE`
#' @param llm_scale_names use the LLM to name the scales found (from the
#'   paper, the item wording and the column names) also when `llm_use()` is
#'   FALSE, so that this is the only step of this and the other checks that
#'   uses it (default FALSE; with `llm_use(TRUE)` the scales are named with
#'   it anyway). The default is taken from
#'   `options(metacheck.llm.scale_names = )`, so that a run of several checks
#'   (repo_file_metadata(), for one) can set it.
#' @param deposit_files names (or paths) of files of the deposit that are
#'   known from elsewhere and are not among the files checked: a
#'   repository's full list of files, when only the files that were
#'   downloaded are checked (as [repo_file_metadata()] does). Only the names
#'   are used, by the scale steps (`extract_scales = TRUE`): whether the
#'   deposit has a document whose name suggests a questionnaire, materials or
#'   a codebook is one of the signs the selection rule weighs. Default NULL.
#' @param scale_report if FALSE, the scales found (`extract_scales = TRUE`)
#'   are returned but the sections about them are left out of this module's
#'   report: the `scale_check` module, which reports them, asks for that.
#'   Default TRUE.
#' @param llm whether this check may use the language model (TRUE or FALSE). The default copies the global setting `llm_use()`; give TRUE or FALSE to set it for this check only. A check that this check starts itself gets the same value
#'
#' @returns a list
codebook_check <- function(paper, local_path = NULL, local_only = FALSE,
                           extract_scales = FALSE,
                           extract_tasks = extract_scales,
                           scale_method = c("rule", "groups"),
                           codebook_max_calls = 40L,
                           model = llm_model(),
                           params = list(),
                           llm_scale_names = getOption("metacheck.llm.scale_names", FALSE),
                           deposit_files = NULL,
                           scale_report = TRUE,
                           llm = llm_use()) {
  scale_method <- match.arg(scale_method)
  llm_naming <- llm_use() || isTRUE(llm_scale_names)

  # Documentation ROLES (not data_type values — codebook/readme are no longer
  # top-level data_check types, see .data_doc_role()) that carry codebook-like
  # content worth parsing.
  .codebook_roles <- c("codebook", "readme")
  # Data formats that carry embedded variable/value labels we can harvest as a
  # codebook. SPSS/Stata/SAS expose them via haven; JASP (.jasp) and jamovi
  # (.omv) carry the same haven-style label/labels attributes, exposed by
  # import_jasp()/import_omv(), so the SAME .extract_haven_labels() consumes them.
  .haven_exts     <- c("sav", "dta", "sas7bdat")
  .labelled_exts  <- c(.haven_exts, "jasp", "omv")
  max_llm_chunks  <- codebook_max_calls   # per unstructured codebook file
  gate_msgs       <- character(0)          # cap refusals to surface in the report

  # Resolve a usable paper_id from whatever tables we have.
  .pid <- function(...) .first_paper_id(paper, ...)

  # ── 1. Get columns + file classification from data_check ─────────────────────
  columns_df <- get_prev_outputs("data_check", "table")
  structure_df <- get_prev_outputs("data_check", "structure")
  previews   <- get_prev_outputs("data_check", "previews")
  doc_sheets <- get_prev_outputs("data_check", "doc_sheets")
  outlined_tables <- get_prev_outputs("data_check", "outlined_tables")
  if (is.null(columns_df) || is.null(structure_df)) {
    mo <- if (!is.null(local_path)) {
      module_run(paper, "data_check", local_path = local_path,
                 local_only = local_only, llm = llm)
    } else {
      module_run(paper, "data_check", local_only = local_only, llm = llm)
    }
    columns_df   <- mo$table
    structure_df <- mo$structure
    previews     <- mo$previews
    doc_sheets   <- mo$doc_sheets
    outlined_tables <- mo$outlined_tables
  }

  # What the scale steps know of the deposit's files besides the data: where
  # the authors' scripts are on disk, also when only code_check downloaded
  # them, and the names of the files that were not checked
  # (.scale_structure()). data_check's own table is left as it is.
  scale_structure_df <- .scale_structure(structure_df, get_prev_outputs("code_check", "table"),
                                         deposit_files)

  # repositories data_check refused for their number of files (#706)
  count_refused <- get_prev_outputs("data_check", "count_refused") %||%
    if (exists("mo", inherits = FALSE)) mo$count_refused
  empty_summary <- function(text) {
    refused_note <- .count_refused_note(text, count_refused)
    # One row per paper still in play (from structure_df, since columns_df is
    # what's empty here) -- .pid()'s single collapsed id would under-report a
    # corpus where every paper genuinely has zero tabular data, showing one
    # row instead of one all-zero row per paper. structure_df can itself now
    # be a real but ZERO-ROW data frame (data_check()'s own empty-result path
    # returns a properly-typed empty table rather than NULL) -- in that case
    # unique(structure_df$paper_id) is character(0), not "no paper_id column
    # at all", so it must fall through to .pid() too, or the mismatched
    # length(0) vs length-1 scalar columns below error with "arguments imply
    # differing number of rows".
    struct_pids <- if (!is.null(structure_df) && "paper_id" %in% names(structure_df))
      unique(structure_df$paper_id) else character(0)
    empty_pids <- if (length(struct_pids) > 0) struct_pids else .pid(columns_df, structure_df)
    list(
      # columns_df (zero rows here) rather than a shapeless data.frame():
      # it already carries the real base columns (paper_id, source_file,
      # column_name, ...) that the normal path's `table = labels_df` would
      # also have, even though it lacks labels_df's own added
      # label/label_status/codebook_variable columns -- keeping SOME of the
      # real schema means bind_rows() across a corpus/batch does not drop
      # every column down to nothing the way a bare data.frame() would (the
      # same class of bug found and fixed in code_check.R's equivalent
      # empty-result path).
      table = columns_df %||% data.frame(),
      summary_table = data.frame(
        paper_id = empty_pids,
        column_n = 0, matched_n = 0, unmatched_n = 0, clean_n = 0,
        conflicted_n = 0, codebook_var_n = 0, unused_var_n = 0
      ),
      na_replace = c(column_n = 0, matched_n = 0, unmatched_n = 0, clean_n = 0,
                     conflicted_n = 0, codebook_var_n = 0, unused_var_n = 0),
      traffic_light = refused_note$traffic_light %||% "na",
      summary_text = refused_note$summary_text %||% text,
      # (for the scale_check module: the scale steps had nothing to work on)
      scales_extracted = isTRUE(extract_scales),
      report = character(0)
    )
  }

  # With no shared data there is nothing to match a scale against, and we do NOT
  # archive scales inferred from prose alone. Return before naming scales from the
  # manuscript so the LLM is not called on a paper with no data file.
  if (is.null(columns_df) || nrow(columns_df) == 0)
    return(empty_summary("We found no extracted data columns to check against a codebook."))

  # ── 1b. Scales named in the MANUSCRIPT ───────────────────────────────────────
  # Runs only once we know data columns exist (above). It reads the paper text to
  # name instruments the authors describe, so the report can flag scales whose
  # item-level data was not shared alongside the data that WAS. Gated on
  # extract_scales (see its own roxygen docs): this part of the module is
  # experimental and off by default.
  text_scales <- if (isTRUE(extract_scales))
    .identify_scales_text_llm(paper, model, params) else NULL

  # ── 2. Locate codebook/readme files with a local copy ────────────────────────
  cb_rows <- if (!is.null(structure_df) && nrow(structure_df) > 0 &&
                 "doc_role" %in% names(structure_df)) {
    structure_df[
      !is.na(structure_df$doc_role) & structure_df$doc_role %in% .codebook_roles &
        !is.na(structure_df$file_location) &
        nzchar(structure_df$file_location) &
        file.exists(structure_df$file_location %||% ""),
      , drop = FALSE
    ]
  } else structure_df[0, , drop = FALSE]

  # Data files carrying embedded variable/value labels (SPSS/Stata/SAS via
  # haven, plus JASP/jamovi via import_jasp()/import_omv()).
  haven_rows <- if (!is.null(structure_df) && nrow(structure_df) > 0) {
    structure_df[
      !is.na(structure_df$data_type) & structure_df$data_type == "data" &
        tolower(tools::file_ext(structure_df$file_name)) %in% .labelled_exts &
        !is.na(structure_df$file_location) &
        file.exists(structure_df$file_location %||% ""),
      , drop = FALSE
    ]
  } else structure_df[0, , drop = FALSE]

  # ── 3. Parse codebook files (rules, then optional LLM) ───────────────────────
  llm_model_used  <- NA_character_
  llm_parse_files <- 0L
  llm_match_cols  <- 0L
  llm_merge_cols  <- 0L

  parsed_list <- list()
  if (nrow(cb_rows) > 0) {
    for (i in seq_len(nrow(cb_rows))) {
      p <- cb_rows$file_location[i]
      # Scope this codebook file's definitions to its OWN study group (data_check's
      # per-file assignment), not paper-wide — same reasoning as haven_rows$group
      # below: stops one study's codebook (e.g. condition coded 1-4) leaking onto
      # a same-named column documented differently in another study's codebook.
      cb_group <- if ("group" %in% names(cb_rows)) cb_rows$group[i] else NA_character_
      pv <- parse_codebook(p, group = cb_group)
      if (is.data.frame(pv) && nrow(pv) > 0) {
        # Attach this file's own paper_id so codebook_vars_df (built below from
        # parsed_list) can be grouped per paper -- parse_codebook() itself has
        # no notion of which paper a codebook file belongs to, so this is
        # stamped on here from cb_rows, the same per-row source cb_group above
        # already reads from.
        pv$paper_id <- cb_rows$paper_id[i]
        parsed_list[[length(parsed_list) + 1L]] <- pv
      } else if (is.character(pv) && length(pv) > 0 && llm_use()) {
        # Unstructured text: send to the LLM in 100-line chunks. Upfront gate —
        # if this file needs more chunks (calls) than the cap allows, skip its
        # LLM parse entirely rather than silently truncating to the first N.
        n_chunks <- ceiling(length(pv) / 100)
        gate <- cap_gate_count(n_chunks, "codebook_max_calls", max_llm_chunks,
                               "text block", context = basename(p),
                               action = "parse")
        # Over the budget → report and skip this file's LLM parse.
        if (!is.null(gate)) {
          .cap_report(gate)
          gate_msgs <- c(gate_msgs, gate)
        } else {
          llm_out <- codebook_parse_llm(pv, basename(p), model, params,
                                        max_chunks = max_llm_chunks)
          if (!is.null(llm_out) && nrow(llm_out) > 0) {
            llm_out$paper_id <- cb_rows$paper_id[i]
            parsed_list[[length(parsed_list) + 1L]] <- llm_out
            llm_parse_files <- llm_parse_files + 1L
            if (is.na(llm_model_used))
              llm_model_used <- attr(llm_out, "llm_model") %||% NA_character_
          }
        }
      }
    }
  }

  # A codebook sheet inside a data spreadsheet (a "Data_Dictionary" sheet
  # beside the data): data_check reads the data sheet as the table and sets
  # the other aside as documentation, but the file is data, not a codebook,
  # so it was never parsed, and the module said there was no codebook
  # (#651). Only the sheets set aside are read, as the positional fallback
  # would make definitions of a data sheet's rows.
  n_doc_sheet_files <- 0L
  if (is.data.frame(doc_sheets) && nrow(doc_sheets) > 0) {
    ds <- doc_sheets[!is.na(doc_sheets$file_location) & file.exists(doc_sheets$file_location) &
                       !doc_sheets$file_location %in% cb_rows$file_location, , drop = FALSE]
    # counted with the codebook sources the report says were examined
    n_doc_sheet_files <- length(unique(ds$file_location))
    for (loc in unique(ds$file_location)) {
      rows <- ds[ds$file_location == loc, , drop = FALSE]
      pv <- parse_codebook(loc, group = rows$group[1], sheets = rows$sheet)
      if (is.data.frame(pv) && nrow(pv) > 0) {
        pv$paper_id <- rows$paper_id[1]
        parsed_list[[length(parsed_list) + 1L]] <- pv
      }
    }
  }

  # Harvest embedded labels directly from data files. haven files (sav/dta/
  # sas7bdat) are read labels-only (n_max = 0L) and need the haven package;
  # .jasp/.omv carry the same haven-style attributes but are decoded by their
  # own readers (no labels-only mode, so the full data is read) and need no
  # haven. All feed the SAME .extract_haven_labels() extractor.
  if (nrow(haven_rows) > 0) {
    have_haven <- requireNamespace("haven", quietly = TRUE)
    for (i in seq_len(nrow(haven_rows))) {
      p <- haven_rows$file_location[i]
      # Scope these embedded labels to the file's OWN study group (data_check's
      # per-file assignment), not paper-wide — see .extract_haven_labels()'s
      # `group` argument for why this matters (stops one file's anomalous
      # embedded labels leaking onto same-named columns in a different study).
      file_group <- if ("group" %in% names(haven_rows)) haven_rows$group[i] else NA_character_
      ext <- tolower(tools::file_ext(p))
      df <- tryCatch(switch(ext,
        sav      = if (have_haven) as.data.frame(.read_sav_any(p, n_max = 0L)),
        dta      = if (have_haven) as.data.frame(haven::read_dta(p, n_max = 0L)),
        sas7bdat = if (have_haven) as.data.frame(haven::read_sas(p, n_max = 0L)),
        jasp     = import_jasp(p)$data,
        omv      = import_omv(p)$data
      ), error = function(e) NULL)
      if (is.null(df)) next
      # named like data_check's tables (`source_file`: the file name, or its
      # path where several files share a name)
      src <- if ("source_file" %in% names(haven_rows)) haven_rows$source_file[i] else basename(p)
      # labels in another encoding (an older Stata or SPSS file) repaired
      # first: the extractor's text patterns stop on them (.utf8_repair_df())
      res <- .extract_haven_labels(.utf8_repair_df(df), src, group = file_group)
      if (is.null(res)) next
      # parse_method = "haven" for ALL embedded data-file labels (sav/dta/sas AND
      # jasp/omv). These labels live inside the data file, so downstream logic
      # that treats an embedded label as authoritative — e.g. the "haven_priority"
      # tie-breaker in match_column_labels() that lets an embedded label win a
      # label conflict — must apply to jasp/omv equally. Keying them all as
      # "haven" (the codebase's name for an embedded data-file label) gives them
      # that shared authority without touching every haven-keyed call site.
      res$parse_method <- "haven"
      res$paper_id <- haven_rows$paper_id[i]
      parsed_list[[length(parsed_list) + 1L]] <- res
    }
  }

  codebook_vars_df <- if (length(parsed_list) > 0) {
    v <- dplyr::bind_rows(parsed_list)
    # Drop exact duplicate definitions (same normalised name + label + group),
    # within a paper: across papers, another paper's identical definition was
    # dropped, so that column was reported as undocumented (U91).
    dup_key <- paste(normalize_varname(v$codebook_variable), v$label,
                     ifelse(is.na(v$group), "", v$group),
                     if ("paper_id" %in% names(v)) v$paper_id else "", sep = "\x01")
    v[!duplicated(dup_key), , drop = FALSE]
  } else {
    .empty_codebook_vars()
  }

  # ── 4. Match columns against codebook variables (rules, then optional LLM) ───
  # (a row for a range, "V1-V10", counts as ten variables, each used or not)
  codebook_vars_df <- .expand_variable_ranges(codebook_vars_df, columns_df$column_name)
  labels_df <- match_column_labels(columns_df, codebook_vars_df)

  # Self-label export MACHINERY columns (paradata channels, survey-platform
  # metadata, display-order, trial-level task housekeeping) so they are NOT sent
  # to the codebook-matching LLM. A machinery column matches no codebook variable
  # and would otherwise stay `unlabelled` and pour into codebook_match_llm's
  # fuzzy-match tier — the wide-export fan-out this whole path guards against.
  # Marking them `labelled` with a deterministic, rule-assigned label keeps them
  # OUT of the LLM while still giving each a real variableMeasured description, so
  # Psych-DS compliance (every column described) is preserved. Only touches
  # columns still `unlabelled` — a machinery column the codebook DID document
  # keeps its real label. Uses the per-file preview so platform detection
  # (jsPsych/Inquisit/Behaverse) and Qualtrics/paradata name rules apply exactly
  # as in scale detection.
  labels_df <- .codebook_label_machinery(labels_df, previews)

  # Of a table described only in outline (#908), data_check's table has some of
  # the columns: a codebook variable with the name of any other is matched too.
  names_outlined <- rep(FALSE, nrow(codebook_vars_df))
  for (i in seq_len(NROW(outlined_tables))) names_outlined <- names_outlined |
    (codebook_vars_df$paper_id %in% outlined_tables$paper_id[i] &
       normalize_varname(codebook_vars_df$codebook_variable) %in%
         normalize_varname(outlined_tables$column_names[[i]]))

  if (llm_use() && nrow(codebook_vars_df) > 0) {
    merged <- codebook_match_llm(labels_df, columns_df, codebook_vars_df[!names_outlined, , drop = FALSE],
                                 model, params, max_calls = codebook_max_calls)
    for (g in merged$gates) .cap_report(g)
    gate_msgs      <- c(gate_msgs, merged$gates)
    labels_df      <- merged$labels_df
    llm_match_cols <- merged$n_matched
    llm_merge_cols <- merged$n_merged
    if (is.na(llm_model_used)) llm_model_used <- merged$model %||% NA_character_
  }

  # ── 4b. Identify psychometric scales (manuscript-first) ──────────────────────
  # The dataset's own column names are the primary signal: columns sharing a
  # leading abbreviation (BSQ_*, MBSC_*, DEM_*) are almost always one instrument,
  # and the paper text names what the abbreviation stands for. Stages:
  #   1. Prefix-group + one-call LLM matcher (primary): group columns by
  #      abbreviation, retrieve paper sentences mentioning them, and ask the LLM
  #      (ONE call per file) to name each group FROM THE TEXT. scale_source =
  #      "manuscript". Every group is kept — unmatched ones stay unnamed.
  #   2. Dictionary rules matcher (fallback, incl. llm_use(FALSE)): for still-
  #      unnamed blocks, match a block prefix to the `scales` dictionary and
  #      confirm the FULL NAME in the text (never a bare acronym). scale_source =
  #      "matched".
  #   3. LLM self-generated fallback: coherent blocks matching no instrument get
  #      a construct label from the item/paper wording. scale_source =
  #      "self_generated".
  #   4. Prefix propagation to same-prefix sibling columns.
  # The full per-group inventory (named + unnamed) is also exported in the
  # OpenScales OSD JSON structure (`scales_osd`).
  labels_df$scale            <- NA_character_
  labels_df$scale_confidence <- NA_character_
  labels_df$scale_source     <- NA_character_
  # Computed unconditionally (all FALSE when extract_scales = FALSE, since
  # labels_df$scale is then never filled in) so the report section below can
  # reference it regardless of whether scale identification ran.
  named <- !is.na(labels_df$scale) & nzchar(labels_df$scale)
  n_scales_found     <- 0L
  n_scale_files      <- 0L
  n_scale_unnamed    <- 0L
  n_scale_selfgen    <- 0L
  n_tasks_found      <- 0L     # behavioural tasks named from the data
  n_task_files       <- 0L     # files whose columns look task-like (rt/accuracy)
  trial_tasks        <- list() # the tasks in the trial-level files (.task_check_find())
  scale_groups       <- NULL   # per-group inventory (for OSD + report)
  tasks_paper_only   <- character(0)
  n_tasks_paper_only <- 0L
  scales_osd         <- list()
  scale_groups_dropped <- NULL  # groups removed as not scales (.scale_groups_filter())
  scale_unassigned <- .scale_unassigned_items(NULL, NULL)  # rating columns in no scale
  # Scale/task identification is experimental and off by default (see
  # extract_scales's own roxygen docs) -- skip the whole stage-1..4 pipeline
  # below when not opted into, leaving labels_df$scale/scale_confidence/
  # scale_source all NA and every count above at its zero default.
  have_previews <- isTRUE(extract_scales) &&
    !is.null(previews) && length(previews) > 0
  # Columns derived from other columns are not items: a recoded copy of an
  # item (a reversed item stored beside the raw one) and the score of a block
  # (data_check's copy_of and score_of, see .table_relations()). They stay in
  # data_check's table, with what they copy or score; the scale stages below
  # see the tables without them (scale_previews; the checks further down
  # still see every column). On 50 labelled data files, 233 of 238
  # recoded copies were such columns, and 18 of 85 false scales were made of
  # copies or scores.
  # Rating answers stored as text with their numbers ("1 (Not at all)") are
  # read as those numbers by the scale stages (.scale_numbers_from_answers());
  # scale_columns_df is data_check's table with the statistics of the numbers.
  # The tasks in the files of trials themselves (extract_tasks) are found
  # first: read in full and put together over files, as for the RO-Crate. A
  # file they hold is theirs, and the scale stages and the matcher of column
  # names (Stage 2b), which see one file at a time, read only the other
  # tables (trial_keys: the tables of the trial files among the previews).
  # A table of trials with 3 or more columns of rating answers (data_check's
  # concept "likert") stays in the search for scales: a study that asked its
  # participants the same questions many times (experience sampling) has a
  # row per occasion with a response time, and held 86 scales in the files
  # of PsyArXiv preprint svx6u_v1.
  # Nor is a table that data_check described only in outline (#908): the
  # columns it has are a sample.
  outlined_files <- unique(outlined_tables$source_file)
  if (isTRUE(extract_tasks))
    trial_tasks <- tryCatch(.task_check_find(structure_df, paper), error = function(e) list())
  trial_keys <- .task_check_tables(trial_tasks, structure_df, names(previews))
  if (length(trial_keys) && is.data.frame(columns_df) && all(c("source_file", "concept") %in% names(columns_df))) {
    n_rating <- table(columns_df$source_file[columns_df$concept %in% "likert"])
    trial_keys <- setdiff(trial_keys, names(n_rating)[n_rating >= 3])
  }
  not_scales <- c(trial_keys, outlined_files)
  others <- function(d) d[!d$source_file %in% not_scales, , drop = FALSE]
  scale_input <- if (have_previews)
    .scale_numbers_from_answers(previews[!names(previews) %in% not_scales],
                                if (is.data.frame(columns_df)) others(columns_df) else columns_df) else
    list(previews = previews, columns = columns_df)
  scale_columns_df <- scale_input$columns
  scale_previews <- if (have_previews) .drop_derived_columns(scale_input$previews, columns_df) else previews

  apply_scale <- function(sc, source = "matched") {
    # Fill scale/confidence/source from a PER-COLUMN result, without overwriting
    # a scale already set (earlier stages win; later only fill gaps).
    if (is.null(sc) || !nrow(sc)) return(invisible())
    key    <- paste(labels_df$source_file, labels_df$column_name, sep = "\x01")
    sc_key <- paste(sc$source_file, sc$column_name, sep = "\x01")
    m      <- match(key, sc_key)
    fill   <- !is.na(m) & (is.na(labels_df$scale) | !nzchar(labels_df$scale))
    src    <- if ("scale_source" %in% names(sc)) sc$scale_source[m[fill]] else source
    labels_df$scale[fill]            <<- sc$scale[m[fill]]
    labels_df$scale_confidence[fill] <<- sc$confidence[m[fill]]
    labels_df$scale_source[fill]     <<- src
  }

  # Stage 1: prefix-group + one-call LLM matcher (the primary namer).
  if (have_previews) {
    scale_groups <- .identify_scales_prefix_llm(
      scale_previews, labels_df, paper, model, params, max_calls = codebook_max_calls)
    if (!is.null(scale_groups) && nrow(scale_groups) > 0) {
      n_scale_files <- length(unique(scale_groups$source_file))
      # Expand named groups to per-column rows for apply_scale.
      named_grp <- scale_groups[!is.na(scale_groups$scale) &
                                nzchar(scale_groups$scale), , drop = FALSE]
      if (nrow(named_grp) > 0) {
        per_col <- do.call(rbind, lapply(seq_len(nrow(named_grp)), function(i) {
          r <- named_grp[i, ]; cols <- r$columns[[1]]
          data.frame(source_file = r$source_file, column_name = cols,
                     scale = r$scale, confidence = r$confidence,
                     scale_source = "manuscript", stringsAsFactors = FALSE)
        }))
        apply_scale(per_col)
      }
      if (is.na(llm_model_used))
        llm_model_used <- attr(scale_groups, "llm_model") %||% NA_character_
    }
  }

  # Stage 2: dictionary rules matcher (fallback; also the only namer w/o an LLM).
  if (have_previews) {
    scr <- .identify_scales_rules(scale_previews, labels_df, paper)
    if (!is.null(attr(scr, "n_detected")))
      n_scale_files <- max(n_scale_files, attr(scr, "n_detected"))
    apply_scale(scr, source = "matched")
  }

  # Stage 2b: task matcher. Runs on the same previews but detects the OTHER
  # shape of instrument — a behavioural task (Stroop, IAT, n-back), whose data
  # is trial-level rt/accuracy rather than a Likert block, so Stage 2 cannot
  # see it. Deliberately after Stage 2: apply_scale() never overwrites a name an
  # earlier stage set, so a file holding both a questionnaire and a task keeps
  # the questionnaire's naming for its Likert columns.
  # It names tasks only in the tables that are not files of trials (a table
  # with one column per condition, "stroop_rt_congruent"), see trial_keys.
  if (have_previews) {
    tkr <- .identify_tasks_rules(scale_previews, labels_df, paper)
    if (nrow(tkr) > 0) {
      apply_scale(tkr, source = "task_matched")
      n_tasks_found <- length(unique(tkr$scale))
    }
    n_task_files <- attr(tkr, "n_detected") %||% 0L
  }
  n_task_files <- n_task_files + length(unique(sub(" \\[[^]]*\\]$", "", trial_keys)))

  # Stage 3: LLM self-generated fallback.
  # BLOCKED: the LLM steps that find scales do not add enough to run them
  # currently, see .scale_llm_find() (also Stage 1's model call and the
  # reading of the manuscript for 1b, which are blocked inside their functions)
  if (.scale_llm_find() && have_previews) {
    sg <- .identify_scales_selfgen(scale_previews, labels_df, paper, model, params,
                                   columns_df = scale_columns_df,
                                   text_scales = text_scales,
                                   max_calls = codebook_max_calls)
    if (!is.null(sg) && nrow(sg) > 0) {
      apply_scale(sg, source = "self_generated")
      n_scale_selfgen <- length(unique(paste(sg$source_file, sg$scale)))
      if (is.na(llm_model_used))
        llm_model_used <- attr(sg, "llm_model") %||% NA_character_
    }
  }

  if (isTRUE(extract_scales)) {
    # Stage 4: propagate to same-prefix siblings.
    labels_df <- .propagate_scale_by_prefix(labels_df)

    # Backfill scale_groups$scale from the FINAL labels_df. scale_groups was set by
    # Stage 1 (manuscript LLM) only; the dictionary (Stage 2) and self-generated
    # (Stage 3) tiers write their names into labels_df, NOT scale_groups. Without
    # this, a block named by the dictionary or self-gen tier counts as named
    # (scale_named_n) but its OSD entry keeps write = FALSE, so no .osd file is
    # written. Copy each group's column-level name (and its source) back so
    # .scales_to_osd() sees every named block.
    if (!is.null(scale_groups) && nrow(scale_groups) > 0 &&
        !is.null(labels_df) && nrow(labels_df) > 0) {
      lk <- paste(labels_df$source_file, labels_df$column_name, sep = "\x01")
      for (i in seq_len(nrow(scale_groups))) {
        cur <- scale_groups$scale[i]
        if (!is.na(cur) && nzchar(cur)) next          # Stage 1 already named it
        cols <- scale_groups$columns[[i]]
        idx  <- match(paste(scale_groups$source_file[i], cols, sep = "\x01"), lk)
        idx  <- idx[!is.na(idx)]
        nm   <- labels_df$scale[idx]
        nm   <- nm[!is.na(nm) & nzchar(nm)]
        if (length(nm)) {
          scale_groups$scale[i] <- nm[[1]]
          if ("scale_source" %in% names(labels_df)) {
            ss <- labels_df$scale_source[idx]
            ss <- ss[!is.na(ss) & nzchar(ss)]
            if (length(ss)) scale_groups$scale_source[i] <- ss[[1]]
          }
          # Confidence must ride along with the name. Without this a scale named
          # by the dictionary or self-gen tier reached the report with an EMPTY
          # confidence: it showed as blank in the inventory table, and — because
          # the guidance block counts `confidence %in% c("medium","low")` — a
          # medium-confidence match silently suppressed the "how to make this
          # high confidence" advice that the match was supposed to trigger.
          if ("scale_confidence" %in% names(labels_df) &&
              "confidence" %in% names(scale_groups)) {
            cf <- labels_df$scale_confidence[idx]
            cf <- cf[!is.na(cf) & nzchar(cf)]
            if (length(cf)) scale_groups$confidence[i] <- cf[[1]]
          }
        }
      }
    }

    # What the authors' scripts and the stored score columns say about which
    # columns were scored as one (.scale_groups_add_evidence()): it is added
    # to a group, splits a group, or makes a new group (also of 2 columns).
    if (have_previews) {
      code_files <- if (!is.null(scale_structure_df) && nrow(scale_structure_df) &&
                        all(c("data_type", "file_location") %in% names(scale_structure_df))) {
        cf <- scale_structure_df[scale_structure_df$data_type %in% "code" &
                                   !is.na(scale_structure_df$file_location), , drop = FALSE]
        data.frame(paper_id = cf$paper_id %||% rep(NA_character_, nrow(cf)),
                   path = cf$file_location)
      }
      scale_groups <- .scale_groups_add_evidence(scale_groups, scale_previews,
                                                 scale_columns_df, code_files)
    }

    # Groups whose answers show they are not scales are removed: too few
    # complete rows (unless the items are parallel versions), or alpha below
    # .3; a group named from the paper or the codebook stays
    # (.scale_groups_filter()). A name a removed group's columns got from a
    # later stage is removed with it.
    scale_groups_all <- scale_groups
    scale_groups <- .scale_groups_filter(scale_groups, scale_previews)
    # With scale_method "rule", the sets of columns that are scales are
    # chosen by the selection rule (.scale_groups_by_rule()), the groups kept
    # and dropped above being two of the sources of sets it judges.
    if (have_previews && scale_method == "rule")
      scale_groups <- .scale_groups_by_rule(scale_groups_all, scale_groups,
                                            scale_input$previews, scale_columns_df,
                                            labels_df, scale_structure_df, paper)
    scale_groups_dropped <- attr(scale_groups, "dropped")
    # A chosen set whose columns mostly look like totals or means on their own
    # values is a set of scores, not the items of one scale: it is marked as
    # only totals, and written as a score without its items
    # (.scale_groups_mark_totals(), #850).
    if (have_previews) {
      scale_groups <- .scale_groups_mark_totals(scale_groups, scale_input$previews)
      attr(scale_groups, "dropped") <- scale_groups_dropped
    }
    # Chosen sets still without a name take the name the paper defines for
    # the abbreviation their columns begin with (.scale_names_from_text()),
    # then, with the language model on, the name it gives from the paper, the
    # item wording and the column names (.scale_names_llm()), else the words
    # their column names begin with (.scale_names_from_columns()). Which sets
    # are scales is not changed.
    if (have_previews) {
      scale_groups <- .scale_names_from_text(scale_groups, columns_df, paper)
      # a name from the paper that names what is measured, not an
      # instrument, is a topic (.scale_source_topics(), #850); the language
      # model may still give the instrument's name
      if (!is.null(scale_groups) && nrow(scale_groups) && "scale_source" %in% names(scale_groups))
        scale_groups$scale_source <- .scale_source_topics(scale_groups$scale, scale_groups$scale_source)
      if (llm_naming) {
        # (llm_use() is TRUE only while the scales are named, with
        # llm_scale_names alone)
        naming_llm_use <- options(metacheck.llm.use = TRUE)
        scale_groups <- tryCatch(.scale_names_llm(scale_groups, columns_df, labels_df, paper,
                                                  model, params, max_calls = codebook_max_calls),
                                 finally = options(naming_llm_use))
      }
      scale_groups <- .scale_names_from_columns(scale_groups)
    }
    if (!is.null(scale_groups_dropped) && nrow(scale_groups_dropped)) {
      for (i in seq_len(nrow(scale_groups_dropped))) {
        nm <- scale_groups_dropped$scale[i]
        if (is.na(nm) || !nzchar(nm)) next
        clear <- labels_df$source_file == scale_groups_dropped$source_file[i] &
          labels_df$column_name %in% scale_groups_dropped$columns[[i]] &
          labels_df$scale %in% nm
        labels_df$scale[clear] <- NA_character_
        labels_df$scale_confidence[clear] <- NA_character_
        labels_df$scale_source[clear] <- NA_character_
      }
    }
    # A name that is an instrument or task of metacheck's lists apart from
    # capitals, punctuation, a plural s and the word "version" takes the
    # list's spelling, in the sets and in the columns, so that the table, the
    # report and the .osd files give one name (.scale_standard_names(), #850).
    # Then a name from the paper or the language model that names what is
    # measured, not an instrument, is recorded as a topic
    # (.scale_source_topics(), #850).
    if (!is.null(scale_groups) && nrow(scale_groups) && "scale" %in% names(scale_groups)) {
      scale_groups$scale <- .scale_standard_names(scale_groups$scale)
      if ("scale_source" %in% names(scale_groups))
        scale_groups$scale_source <- .scale_source_topics(scale_groups$scale, scale_groups$scale_source)
    }
    if (!is.null(labels_df) && nrow(labels_df) && "scale" %in% names(labels_df)) {
      labels_df$scale <- .scale_standard_names(labels_df$scale)
      if ("scale_source" %in% names(labels_df))
        labels_df$scale_source <- .scale_source_topics(labels_df$scale, labels_df$scale_source)
    }

    # OSD export of the full per-group inventory (named + unmatched groups kept).
    # Response scale lets the codebook lead (columns_df = data_check stats fallback,
    # labels_df = codebook value labels + item wording).
    scales_osd <- if (!is.null(scale_groups) && nrow(scale_groups) > 0)
      .scales_to_osd(scale_groups, scale_columns_df, labels_df) else list()
    # the reliability of each scale's items: Cronbach's alpha, omega total,
    # the mean correlation between items, and each item's correlation with
    # the rest (.scale_reliability())
    scales_osd <- .osd_add_reliability(scales_osd, scale_input$previews)
    # the occasions of one scale (the same items at waves, time points,
    # rounds, ...) as one record that lists them (.osd_merge_occasions())
    scales_osd <- .osd_merge_occasions(scales_osd)
    # files with many rating columns that are in no scale: items of a scale
    # that was not found (.scale_unassigned_items())
    if (have_previews)
      scale_unassigned <- .scale_unassigned_items(scale_groups, scale_columns_df, labels_df = labels_df)

    named <- !is.na(labels_df$scale) & nzchar(labels_df$scale)
    n_scales_found <- length(unique(labels_df$scale[named]))
    files_named    <- unique(labels_df$source_file[named])
    n_scale_unnamed <- max(0L, n_scale_files - length(files_named))

    # Tasks named in the manuscript but absent from the data. A task is often
    # described in the methods and its trial-level data never shared, so this is
    # the "measured but not shared" signal — the task counterpart of an orphan
    # total. Reported, never treated as an error: a task may legitimately live in
    # a file we could not read, and not finding a task in the data is common.
    # (in the spelling the names in the data were given above)
    tasks_in_paper <- unique(.scale_standard_names(.scan_paper_for_tasks(paper)))
    tasks_in_data  <- unique(c(labels_df$scale[named & labels_df$scale_source %in% "task_matched"],
                               .scale_standard_names(unlist(lapply(trial_tasks, function(t)
                                 c(t$standard_name, t$name_in_paper))))))
    tasks_paper_only <- tasks_in_paper[!tolower(tasks_in_paper) %in% tolower(tasks_in_data)]
    n_tasks_paper_only <- length(tasks_paper_only)
  }

  # ── 4c. Data values the codebook does not allow ──────────────────────────────
  # "The codebook says this variable takes 1-5, but the column contains a 6."
  # Only a DOCUMENTED range is used: no inference, no fallback. A value outside
  # a range the authors themselves declared is a concrete, checkable
  # discrepancy; a value outside a range metacheck guessed is not. When the
  # documented codes explain less than half of a column's values, they are
  # probably attached to the wrong column, and the column is skipped.
  #
  # This ran in data_check until it moved here, where the codebook is actually
  # available. There it fetched the codebook via
  # get_prev_outputs("codebook_check", "table") — but codebook_check reads
  # data_check's output, so in pipeline order that always returned NULL and the
  # check silently fell back to a range INFERRED from the data. Over 1286 real
  # numeric columns that fallback fired once, so nothing of value is lost by
  # requiring documentation.
  #
  # Values are classified so a reader can tell the kinds apart: a declared or
  # conventional missing code (-99, 999), a keying typo (55 on a 1-5 scale), or
  # unexplained.
  scale_violations <- list()
  if (!is.null(previews) && nrow(labels_df) > 0 &&
      all(c("source_file", "column_name") %in% names(labels_df)) &&
      "value_labels" %in% names(labels_df)) {
    for (i in seq_len(nrow(labels_df))) {
      f <- labels_df$source_file[i]; cn <- labels_df$column_name[i]
      if (is.na(f) || is.na(cn) || is.null(previews[[f]])) next
      df_i <- previews[[f]]
      if (!cn %in% names(df_i)) next
      codes <- .decode_value_labels(labels_df$value_labels[i])
      valid <- suppressWarnings(as.numeric(names(codes) %||% codes))
      valid <- valid[!is.na(valid)]
      if (length(valid) < 2) next          # no documented range to violate

      # after the test above: turning every value of a large column into text
      # and back took 39 s for columns without documented codes (#554)
      x <- suppressWarnings(as.numeric(as.character(df_i[[cn]])))
      if (all(is.na(x))) next

      miss <- .decode_value_labels(labels_df$missing_values[i] %||% NA_character_)
      declared <- suppressWarnings(as.numeric(names(miss) %||% miss))
      declared <- declared[!is.na(declared)]

      # infer = FALSE: when the documented codes explain less than half of
      # the values (probably codes attached to the wrong column), the column
      # is skipped rather than checked against a range guessed from the data
      # (#480).
      # A missing code that the codebook declares is a value it lists, but no
      # point of the scale.
      sv <- data_check_scale_values(x[!x %in% declared], declared = declared, valid_values = valid,
                                    infer = FALSE)
      if (!isTRUE(sv$problem)) next
      scale_violations[[length(scale_violations) + 1L]] <- data.frame(
        source_file = f, column = cn,
        documented = sprintf("[%g, %g]", sv$lower, sv$upper),
        n_values = length(sv$values),
        values = paste(utils::head(signif(sv$values, 4), 8), collapse = ", "),
        kinds = paste(unique(sv$classes), collapse = ", "),
        stringsAsFactors = FALSE)
    }
  }
  scale_violation_df <- if (length(scale_violations) > 0)
    dplyr::bind_rows(scale_violations) else
    data.frame(source_file = character(0), column = character(0),
               documented = character(0), n_values = integer(0),
               values = character(0), kinds = character(0),
               stringsAsFactors = FALSE)

  # ── 5. Coverage tallies ──────────────────────────────────────────────────────
  # Two distinct questions, kept separate:
  #   matched  — did the column match a codebook entry by name? (data coverage)
  #   clean    — did the column also get a single usable label? (label quality)
  # A conflicting/ambiguous column IS matched (it appears in the codebook) but
  # its label needs resolution, so it counts toward coverage but not clean.
  # A column that only .codebook_label_machinery() labelled is in no codebook:
  # it counts neither as documented nor as undocumented.
  software   <- labels_df$label_method %in% "paradata_rule"
  clean      <- labels_df$label_status %in% c("labelled", "llm") & !software
  conflicted <- labels_df$label_status %in% c("conflicting_definition",
                                              "ambiguous_experiment")
  matched    <- clean | conflicted

  n_columns    <- nrow(labels_df)
  n_software   <- sum(software)
  n_counted    <- n_columns - n_software
  n_matched    <- sum(matched)
  n_unmatched  <- n_counted - n_matched
  n_clean      <- sum(clean)
  n_conflicted <- sum(conflicted)

  # Per-paper versions of the five counts above, for summary_table below (one
  # row per paper) -- labels_df carries its own paper_id per row (inherited
  # from columns_df via match_column_labels()), so this is a plain groupby
  # rather than a corpus-wide scalar repeated on every paper's row.
  coverage_by_paper <- data.frame(
    paper_id = labels_df$paper_id, matched = matched, clean = clean,
    conflicted = conflicted, software = software
  ) |>
    dplyr::summarise(
      column_n = dplyr::n(),
      matched_n = sum(matched),
      unmatched_n = sum(!matched & !software),
      clean_n = sum(clean),
      conflicted_n = sum(conflicted),
      .by = paper_id
    )

  # A codebook variable is "used" if any data column matched its name — whether
  # or not the resulting label was clean, or there was a label at all (an SPSS
  # variable can have value labels only). This keeps a conflicted-but-present
  # variable out of the "unused" list. Conflicting/ambiguous rows can list
  # several codebook variables (" | "-joined), so split before normalising.
  #
  # matched_norm/used_var are scoped PER PAPER (via paper_id, present on both
  # labels_df and codebook_vars_df) rather than computed once across every
  # paper in a paperlist run: a corpus-wide match set would mark a codebook
  # variable "used" whenever ANY paper's data happened to share its (very
  # common, e.g. "age"/"id"/"condition") normalised name, even if that
  # specific paper's own data never matched it.
  # a local folder checked without a paper has paper_id NA (#651): split()
  # drops the NA group and a list has no element named NA, so NA gets a key
  pid_key <- function(x) ifelse(is.na(x), "_NA", as.character(x))
  has_var <- matched & !is.na(labels_df$codebook_variable)
  matched_by_paper <- split(
    c(labels_df$codebook_variable[has_var], labels_df$column_name),
    pid_key(c(labels_df$paper_id[has_var], labels_df$paper_id)))
  matched_norm_by_paper <- lapply(matched_by_paper, function(x)
    unique(normalize_varname(unlist(strsplit(x, " | ", fixed = TRUE)))))

  n_codebook_vars <- nrow(codebook_vars_df)
  used_var <- if (n_codebook_vars > 0) {
    mn <- matched_norm_by_paper[pid_key(codebook_vars_df$paper_id)]
    # USE.NAMES = FALSE: the names would become the row names of the
    # data.frame() below, which stops on a variable whose normalised name is
    # NA ("row names contain missing values", #523, item 1)
    names_outlined | mapply(function(varname, mn_set) varname %in% (mn_set %||% character(0)),
           normalize_varname(codebook_vars_df$codebook_variable), mn,
           USE.NAMES = FALSE)
  } else {
    logical(0)
  }
  n_unused <- sum(!used_var)

  n_codebook_vars_by_paper <- if (n_codebook_vars > 0) {
    codebook_vars_df |> dplyr::summarise(codebook_var_n = dplyr::n(), .by = paper_id)
  } else {
    data.frame(paper_id = character(0), codebook_var_n = integer(0))
  }
  n_unused_by_paper <- if (n_codebook_vars > 0) {
    data.frame(paper_id = codebook_vars_df$paper_id, used_var = used_var) |>
      dplyr::summarise(unused_var_n = sum(!used_var), .by = paper_id)
  } else {
    data.frame(paper_id = character(0), unused_var_n = integer(0))
  }

  pct_matched <- if (n_counted > 0)
    round(100 * n_matched / n_counted) else 0L

  # A codebook that WAS parsed but almost none of whose variables line up with
  # the data columns: the documentation exists but cannot be linked automatically
  # (e.g. the data holds computed scores like `neoImagination` while the codebook
  # documents the underlying items `neo1`…`neo120`, or the names simply differ).
  # Flag it so the author knows their codebook was found but not usable as-is, and
  # how to organise it so it can be. Require a codebook of real size and a very
  # low match rate, so an ordinary partial-coverage codebook is not flagged.
  codebook_misaligned <- n_codebook_vars >= 5L && n_counted > 0 &&
    pct_matched < 20 && n_unused >= 0.8 * n_codebook_vars
  misalign_msg <- if (isTRUE(codebook_misaligned)) {
    ex_cb  <- utils::head(codebook_vars_df$codebook_variable[!used_var], 3)
    ex_col <- utils::head(labels_df$column_name[!matched & !software], 3)
    sprintf(paste0(
      "A codebook was found and parsed (%d variable definition%s), but its ",
      "variable names do not match the data columns, so the documentation could ",
      "not be linked automatically (only %d%% of columns matched). For example, ",
      "the codebook documents %s while the data has %s. This often means the data ",
      "holds computed scores or subscales while the codebook lists the underlying ",
      "items. To make the codebook usable automatically, document variables under ",
      "the exact names used in the data file (one row per data column), with a ",
      "label and, for rating items, the response scale."),
      n_codebook_vars, plural(n_codebook_vars), pct_matched,
      paste(sprintf("`%s`", ex_cb), collapse = ", "),
      paste(sprintf("`%s`", ex_col), collapse = ", "))
  } else NULL

  # ── 6. Traffic light ─────────────────────────────────────────────────────────
  # Coverage (unmatched columns) and label quality (conflicts) are separate
  # concerns; either can lower the light.
  # yellow, not red, until a validation shows people agree with most of its red findings (#695, point 2)
  tl <- if (n_codebook_vars == 0) "yellow"        # no codebook at all
        else if (n_unmatched == 0 && n_conflicted == 0) "green"  # all matched, all clean
        else "yellow"                             # coverage gaps or conflicts
  # A value the codebook itself does not allow is a documented-vs-actual
  # discrepancy, so a repository with a complete, cleanly-matched codebook is
  # not "green" while its data contradicts that codebook.
  if (nrow(scale_violation_df) > 0 && tl == "green") tl <- "yellow"
  # Nor is one with columns that no codebook describes in a table that
  # data_check described only in outline (#908).
  n_other_unmatched <- if (n_codebook_vars > 0)
    .codebook_other_unmatched(outlined_tables, columns_df, codebook_vars_df) else 0L
  if (n_other_unmatched > 0 && tl == "green") tl <- "yellow"

  n_outlined <- length(outlined_files)
  outlined_note <- if (n_outlined > 0) paste0(sprintf(
    "%s %s very many columns, of which `data_check` described only some (`options(metacheck.data_max_cols = )`): only these are counted here as data columns, and %s not searched for scales or experimental tasks.",
    paste(outlined_files, collapse = ", "), plural(n_outlined, "has", "have"),
    plural(n_outlined, "it was", "they were")),
    if (n_other_unmatched > 0) sprintf(" No codebook describes %s of the other columns.", .cap_num(n_other_unmatched))
    else if (n_codebook_vars > 0) " A codebook describes the other columns as well.")

  # ── 7. Report ────────────────────────────────────────────────────────────────
  # codebook and README files found, also those no definitions could be read from
  n_doc_files <- sum(structure_df$doc_role %in% .codebook_roles) + n_doc_sheet_files
  if (n_codebook_vars == 0 && n_doc_files > 0) {
    summary_text <- sprintf(
      "We found %d codebook or README file%s, but could not read variable definitions from %s for the %d extracted data column%s.",
      n_doc_files, plural(n_doc_files), plural(n_doc_files, "it", "them"),
      n_columns, plural(n_columns)
    )
  } else if (n_codebook_vars == 0) {
    summary_text <- sprintf(
      "We found no codebook or README documentation for the %d extracted data column%s.",
      n_columns, plural(n_columns)
    )
    if (!is.null(outlined_note)) summary_text <- paste(summary_text, outlined_note)
  } else {
    summary_text <- c(
      sprintf("We read %d variable definition%s from codebook files, README files or the labels in the data files.",
              n_codebook_vars, plural(n_codebook_vars)),
      if (n_counted > 0) sprintf(
        "%d of %d data column%s (%d%%) %s documented in a codebook; %d %s not.",
        n_matched, n_counted, plural(n_counted), pct_matched,
        if (n_matched == 1) "is" else "are",
        n_unmatched, if (n_unmatched == 1) "is" else "are"),
      if (n_software > 0) sprintf(
        "%d column%s that survey or experiment software probably added %s not counted.",
        n_software, plural(n_software), if (n_software == 1) "is" else "are"),
      if (n_conflicted > 0) sprintf(
        "%d matched column%s %s a conflicting or ambiguous label that needs resolution.",
        n_conflicted, plural(n_conflicted), if (n_conflicted == 1) "has" else "have"),
      # n_unused's own headline count ("4 documented variables never appear
      # in the data.") is left out here, per the user's own request: it is
      # redundant with the brief report's per-variable to-do bullet
      # (.report_module_bullets$codebook_check, report-helpers.R), which
      # already names every one of those variables individually right below
      # this summary.
      misalign_msg,
      outlined_note
    ) |> paste("\n- ", x = _, collapse = "")
  }

  report <- c(
    "This module checks whether each extracted data column is documented in a codebook or README, and flags documented variables that never appear in the data."
  )

  n_cb_files <- nrow(cb_rows) + nrow(haven_rows) + n_doc_sheet_files
  report <- c(report, sprintf(
    "We examined %d codebook/README/label source%s and %d data column%s across %d file%s.",
    n_cb_files, plural(n_cb_files),
    n_columns, plural(n_columns),
    length(unique(labels_df$source_file)), plural(length(unique(labels_df$source_file)))
  ), outlined_note)

  if (n_codebook_vars == 0) {
    report <- c(report, if (n_doc_files > 0)
      "No variable definitions could be read from the codebook or README files, so no data columns could be matched. The files may still describe the variables: without a language model, metacheck reads a table with a column of variable names and a column of labels (for example a .csv file), but no running text and no .txt, PDF or Word files." else
      "No codebook or README documentation was found, so no data columns could be matched to variable definitions.")
  } else {
    if (!is.null(misalign_msg))
      report <- c(report, paste0("**", misalign_msg, "**"))
    # Coverage table, one tab per data file. Documented is "yes" (clean label),
    # "conflict" (matched but unresolved), "no" (unmatched), or "not counted"
    # (a column that the software probably added).
    doc_state <- ifelse(clean, "yes", ifelse(conflicted, "conflict", ifelse(software, "not counted", "no")))
    label_tbl <- labels_df |>
      dplyr::mutate(Documented = doc_state) |>
      dplyr::transmute(
        .data$source_file,
        Column      = .data$column_name,
        Documented  = .data$Documented,
        Label       = .data$label,
        `Codebook Variable` = .data$codebook_variable,
        Source      = .data$label_source,
        Status      = .data$label_status
      ) |>
      dplyr::arrange(.data$Documented, .data$Column)

    report <- c(
      report,
      "#### Column Documentation",
      codebook_file_tabset(label_tbl)
    )

    # Conflicting / ambiguous definitions — matched, but the label is not usable
    # as-is. Surface these explicitly so a label typo across codebooks is not
    # buried in the undocumented count. (With llm_use(TRUE) the merge tier
    # resolves most of these before this point.)
    if (n_conflicted > 0) {
      conflict_tbl <- labels_df[conflicted, , drop = FALSE] |>
        dplyr::transmute(
          File     = .data$source_file,
          Column   = .data$column_name,
          `Conflicting Labels` = .data$label,
          Sources  = .data$label_source,
          Issue    = .data$label_status
        )
      report <- c(
        report,
        sprintf("#### Conflicting or Ambiguous Definitions\n\n%d matched column%s %s more than one codebook definition, or a definition scoped to a different experiment. Each is matched to a codebook but needs manual resolution before its label can be trusted.",
                n_conflicted, plural(n_conflicted),
                if (n_conflicted == 1) "has" else "have"),
        scroll_table(conflict_tbl, maxrows = 15)
      )
    }

    # Unused codebook variables.
    if (n_unused > 0) {
      unused_tbl <- codebook_vars_df[!used_var, , drop = FALSE] |>
        dplyr::transmute(
          Variable = .data$codebook_variable,
          Label    = .data$label,
          Source   = .data$codebook_source
        )
      report <- c(
        report,
        sprintf("#### Documented but Unused Variables\n\n%d documented variable%s %s not matched to any data column.",
                n_unused, plural(n_unused), if (n_unused == 1) "was" else "were"),
        scroll_table(unused_tbl, maxrows = 15)
      )
    }
  }

  # ── Values the codebook does not allow ───────────────────────────────────────
  if (nrow(scale_violation_df) > 0) {
    sv_tbl <- scale_violation_df |>
      dplyr::arrange(dplyr::desc(.data$n_values)) |>
      dplyr::transmute(
        File = .data$source_file, Column = .data$column,
        `Codebook range` = .data$documented,
        `N values` = .data$n_values,
        `Values found` = .data$values,
        Kind = .data$kinds)
    n_sv_cols <- nrow(scale_violation_df)
    n_sv_vals <- sum(scale_violation_df$n_values)
    report <- c(report,
      "#### Values Outside the Documented Range",
      sprintf(paste0(
        "%d column%s %s %d value%s the codebook does not list. The `Kind` column ",
        "gives the likely causes: a missing code that was not recoded (a stray -99 ",
        "or 999), a keying error (`typo:5`: a 55 where 5 may have been meant), or ",
        "unexplained. A value can also be an answer that the codebook leaves out. Only ",
        "columns whose codebook documents a value range are checked, so every ",
        "row here is a discrepancy between what the authors declared and what ",
        "the data contains."),
        n_sv_cols, plural(n_sv_cols),
        if (n_sv_cols == 1) "contains" else "contain",
        n_sv_vals, plural(n_sv_vals)),
      scroll_table(sv_tbl, maxrows = 20))
  }

  # ── Scales / Tasks ───────────────────────────────────────────────────────────
  # Both sections are gated on extract_scales (off by default, see its roxygen
  # docs): with it FALSE, none of the stage 1..4 detection above ran, so there
  # is nothing real to report here. What is said about the scales is
  # gathered apart (scale_lines), returned as `scale_report` for the
  # scale_check module, and put in this report unless `scale_report` is FALSE.
  scale_lines <- character(0)
  if (isTRUE(extract_scales)) {
    report_so_far <- report
    report <- character(0)
    # Report the scale-group inventory: every column group detected by its shared
    # abbreviation, with the instrument it was matched to (from the manuscript /
    # dictionary) or "not matched" when the text did not name it. Unmatched groups
    # are shown too — a real column family we saw but could not name.
    if (!is.null(scale_groups) && nrow(scale_groups) > 0) {
      sg <- scale_groups
      sg$Matched <- ifelse(!is.na(sg$scale) & nzchar(sg$scale),
                           sg$scale, "— not matched to a named scale —")
      inv_tbl <- data.frame(
        File        = sg$source_file,
        Abbrev      = sg$prefix,
        Columns     = sg$n_columns,
        `Max item`  = ifelse(is.na(sg$max_item), "?", as.character(sg$max_item)),
        Scale       = sg$Matched,
        Confidence  = ifelse(is.na(sg$confidence), "", sg$confidence),
        Source      = ifelse(is.na(sg$scale_source), "", sg$scale_source),
        check.names = FALSE, stringsAsFactors = FALSE)
      n_grp   <- nrow(sg)
      n_named <- sum(!is.na(sg$scale) & nzchar(sg$scale))
      # matched to a named instrument: a name from the paper or the
      # dictionary, not one made from the column names or by the LLM (#859)
      n_matched <- sum(!is.na(sg$scale) & nzchar(sg$scale) &
                         (sg$scale_source %||% rep(NA_character_, nrow(sg))) %in%
                         c("dictionary", "matched", "task_matched", "manuscript"))
      report <- c(report, "#### Scales",
        sprintf("We detected %d column group%s (%s) that %s; %d %s matched to a named instrument from the paper text or dictionary. Groups we could not name are listed too: we could not link them to an instrument named in the paper or in the dictionary. Identified scales are exported in the OpenScales OSD structure.",
                n_grp, plural(n_grp),
                if (scale_method == "rule") "judged from their names, answers, labels and the authors' scripts" else "by shared abbreviation",
                if (n_grp == 1) "looks like a scale" else "look like scales",
                n_matched, if (n_matched == 1) "was" else "were"),
        scroll_table(inv_tbl, maxrows = 40))
      # Orphan totals: a totals-only block whose scale has no genuine item block
      # anywhere (matched by name). Warn — we found the score but not the items.
      if ("totals_only" %in% names(sg)) {
        tot <- !is.na(sg$totals_only) & sg$totals_only &
               !is.na(sg$scale) & nzchar(sg$scale)
        have_items <- unique(tolower(sg$scale[!tot & !is.na(sg$scale) &
                                              nzchar(sg$scale)]))
        orphan <- tot & !(tolower(sg$scale) %in% have_items)
        if (any(orphan)) {
          ot <- sg[orphan, , drop = FALSE]
          lines <- vapply(seq_len(nrow(ot)), function(j)
            sprintf("- **%s** (columns `%s` in %s)", ot$scale[j],
                    paste(utils::head(ot$columns[[j]], 6), collapse = "`, `"),
                    ot$source_file[j]), character(1))
          report <- c(report, paste0(
            "**Scale totals without item-level data.** For the following, we ",
            "identified what looks like the total or average score, but found ",
            "**no individual item columns**. The items may not be shared, or are ",
            "labelled differently. Consider sharing the item-level data, or ",
            "labelling items clearly, so the scale can be verified:"),
            lines)
        }
      }

      # Guidance when some groups are unnamed or only tentatively named.
      n_unnamed <- n_grp - n_named
      n_low <- sum(sg$confidence %in% c("medium","low"))
      # named after what is measured, not an instrument (#850)
      n_topic <- sum((sg$scale_source %||% rep(NA_character_, nrow(sg))) %in% "topic")
      if (n_unnamed > 0 || n_low > 0 || n_topic > 0)
        # What helps metacheck find and name a scale without an LLM, with the
        # rates measured on 1,361 scales labelled by hand in 303 data files
        # (see the module's documentation, "Finding and naming scales: what
        # works"). A stated number of items is not among them: only the LLM
        # namers use it.
        report <- c(report, paste(
          "To let metacheck (and anyone reusing the data) find and name these scales:",
          "\n- **Number the items, with one shared start**, and keep a scale's columns next to each other: `DASS_1`, `DASS_2`, ... `DASS_21`. Scales named this way were found 84% of the time, other scales 43%.",
          "\n- **Define the instrument in the paper with its abbreviation, and begin the column names with it**: \"the Depression Anxiety Stress Scales (DASS-21)\" with columns `DASS_1`, `DASS_2`, .... Scales whose abbreviation the paper does not define were named correctly 1% of the time or less.",
          "\n- **Give the wording of each item**: as variable labels in an SPSS, Stata, jamovi or JASP file, in a codebook table with a column of variable names and a column of labels, or in the Qualtrics (.qsf) or LimeSurvey (.lss) survey file.",
          "\n- **Share the script that scores the scales.** metacheck reads R, R Markdown, Quarto, Python, SPSS and Stata scripts in the deposit. A line that averages or sums columns (`rowMeans()` or `rowSums()` in R, `COMPUTE ... = MEAN(...)` in SPSS, `egen ... = rowmean()` in Stata, `.mean(axis=1)` in pandas), a reliability test (`alpha()`, `omega()`, SPSS `RELIABILITY`) or a factor model (`F =~ a + b + c` in lavaan) tells it that those columns are the items of one scale. The columns can be named one by one, as a range (`a:b`, `a TO b`) or with `starts_with()`. A mean or sum that only compares or counts, such as `mean(x == 1)`, is not taken as a score. The line also tells metacheck whether the scale is scored as a mean or a sum. In a jamovi (.omv) file, the columns a computed variable's formula uses (`MEAN(a, b, c)`) count in the same way.",
          "\n- **Or store each scale score in the data**, as the exact mean or sum of its items: a column that equals the mean or sum of other columns in at least 95% of the complete rows tells metacheck that those columns are its items, also when some items are reversed.",
          "\n- **Mark measurement occasions in the column names**, with T and a number (`T1_anx_1`, `T2_anx_1`), with wave or session and a number (`wave1_anx_1`), or with pre, post or baseline (`anx_1_pre`, `anx_1_post`). metacheck then knows these are one scale answered at several times, not two scales. A bare number (`anx1_1`, `anx2_1`) can as well number different questions, so it is not read as a time.",
          sep = ""))
    } else if (!llm_naming && !is.null(previews) && length(previews) > 0) {
      report <- c(report, "#### Scales",
        "No set of columns in the data files was recognised as a scale.")
    }

    # Rating columns in no scale: the authors can make the scales findable.
    if (nrow(scale_unassigned)) {
      lines <- vapply(seq_len(nrow(scale_unassigned)), function(j) {
        cols <- scale_unassigned$columns[[j]]
        sprintf("- %s: %d columns (`%s`%s)", scale_unassigned$source_file[j],
                scale_unassigned$n[j], paste(utils::head(cols, 6), collapse = "`, `"),
                if (length(cols) > 6) ", ..." else "")
      }, character(1))
      report <- c(report, paste0(
        "**Rating columns in no scale.** Each file below holds five or more ",
        "columns of ratings that we could not place in a scale. If they are the items ",
        "of scales, name each item with the scale's abbreviation and its ",
        "number (for example `bfi_1`, `bfi_2`), or add a codebook that lists ",
        "the items of each scale:"), lines)
    }

    # Instruments the manuscript describes but the shared data does not carry.
    # `.scale_prefix_groups()` only sees column families with a shared leading
    # abbreviation, so scales whose columns are item-content words are invisible to
    # every stage above no matter how well the data is documented.
    report <- c(report,
                if (n_outlined > 0) sprintf(
                  "Not searched for scales or experimental tasks, because `data_check` described only some of the columns: %s.",
                  paste(outlined_files, collapse = ", ")),
                .scale_text_report(text_scales,
                                   matched = unique(labels_df$scale[named])))
    scale_lines <- report
    report <- c(report_so_far, if (isTRUE(scale_report)) scale_lines)

    # Reported separately from scales because the evidence is different: a task is
    # recognised from rt/accuracy columns rather than a Likert block, and a task
    # named in the paper with no data behind it is a routine, reportable state
    # rather than a fault. (With extract_tasks the tasks are reported below.)
    if (!isTRUE(extract_tasks) && (n_task_files > 0 || n_tasks_paper_only > 0)) {
      task_lines <- character(0)
      if (n_task_files > 0)
        task_lines <- c(task_lines, sprintf(
          "%d data file%s contain%s columns that look like a behavioural task (reaction times, accuracy, or a block of correct/incorrect items). %s matched to a known task.",
          n_task_files, plural(n_task_files),
          if (n_task_files == 1) "s" else "",
          if (n_tasks_found > 0)
            sprintf("%d distinct task%s %s", n_tasks_found, plural(n_tasks_found),
                    if (n_tasks_found == 1) "was" else "were")
          else "None could be"))
      if (n_tasks_paper_only > 0)
        task_lines <- c(task_lines, paste0(
          sprintf("**%d task%s named in the manuscript %s no matching data.** ",
                  n_tasks_paper_only, plural(n_tasks_paper_only),
                  if (n_tasks_paper_only == 1) "has" else "have"),
          "The paper may only mention the task, or the trial-level data may not ",
          "be shared, may live in a file we could not read, or may use column ",
          "names we did not recognise. Sharing ",
          "trial-level data (one row per trial, with condition, response time ",
          "and accuracy) would let the task be verified:"),
          paste0("- ", tasks_paper_only))
      if (length(task_lines))
        report <- c(report, "#### Tasks", task_lines)
    }
  }

  # The tasks in the trial-level files (extract_tasks), with the feedback on
  # the names of their files (.task_check_report()), the tasks that the
  # names of columns give in the other data files, and the tasks the paper
  # names without data. Gathered apart (task_lines) and returned as
  # `task_report` for the scale_check module, as the scales are.
  task_lines <- character(0)
  task_found <- .task_check_report(list())
  if (isTRUE(extract_tasks)) {
    task_found <- .task_check_report(trial_tasks, tasks_paper_only)
    task_lines <- task_found$lines
    # (the tasks the names of columns give in the other tables are said only
    # when the files of trials gave none: for one study the matcher of
    # column names counted 600, one per file and name)
    if (n_tasks_found > 0 && !length(trial_tasks))
      task_lines <- c("#### Tasks", sprintf(
        "The names of the columns in the data files name %d task%s.", n_tasks_found, plural(n_tasks_found)),
        setdiff(task_lines, "#### Tasks"))
    if (isTRUE(scale_report)) report <- c(report, task_lines)
  }

  # only when a model answered: the setting alone does not say that it did
  if (llm_use() && (!is.na(llm_model_used) ||
                    llm_parse_files + llm_match_cols + llm_merge_cols > 0)) {
    llm_text <- sprintf(
      "%sreviewed ambiguous cases (parsed %d file%s, matched %d column%s, merged %d label%s).",
      if (!is.na(llm_model_used)) sprintf("LLM model '%s' ", llm_model_used) else "LLM ",
      llm_parse_files, plural(llm_parse_files),
      llm_match_cols, plural(llm_match_cols),
      llm_merge_cols, plural(llm_merge_cols)
    )
    report <- c(report, llm_text)
  }

  # Data-quality warning: files whose column names are duplicated (a survey
  # loop/merge export that did not number its repeated blocks). Surfaced per file
  # so authors can re-export; never a hard failure. (The preview of a table that
  # data_check described only in outline has some of its columns: all names.)
  dup_warnings <- .codebook_duplicate_name_warnings(
    replace(previews, outlined_tables$source_file, outlined_tables$column_names))
  if (length(dup_warnings) > 0)
    report <- c(report, "#### Duplicated Column Names",
                paste0("- ", dup_warnings))

  # Tiers refused by the LLM call budget: name the parameter and the value to
  # lift it (upfront gate — the tier was skipped, not partially processed).
  if (length(gate_msgs) > 0)
    report <- c(report, paste0("- ", gate_msgs))

  # ── 8. Summary table + return ────────────────────────────────────────────────
  # One row per paper (see coverage_by_paper / n_codebook_vars_by_paper /
  # n_unused_by_paper built earlier), not .pid(...)'s single collapsed id --
  # that always returns just the FIRST paper's id on a paperlist, the same bug
  # already fixed for repo_check.R and data_check.R's summary_table.
  #
  # scale_blocks_n/scale_named_n/scale_unnamed_n/task_files_n/task_named_n/
  # task_paper_only_n remain corpus-wide scalars (repeated on every paper's
  # row below) rather than true per-paper counts: unlike the coverage/codebook
  # counts above, these come from scale_groups and the scan_paper_for_*()
  # dictionary scans, which are built once across the whole run and would need
  # a larger restructuring (making scale_groups itself paper_id-aware) to
  # split correctly per paper. Tracked as a known remaining gap, not silently
  # different from this module's behaviour before this fix.
  summary_table <- data.frame(paper_id = unique(labels_df$paper_id) %empty_or% .pid(labels_df, columns_df, structure_df)) |>
    dplyr::left_join(coverage_by_paper, by = "paper_id") |>
    dplyr::left_join(n_codebook_vars_by_paper, by = "paper_id") |>
    dplyr::left_join(n_unused_by_paper, by = "paper_id")
  for (col in c("column_n", "matched_n", "unmatched_n", "clean_n", "conflicted_n",
                "codebook_var_n", "unused_var_n")) {
    summary_table[[col]][is.na(summary_table[[col]])] <- 0L
  }
  # The column groups the report counts ("We detected 3 column groups"), and
  # those of them without a name. These two counted files: three scales in one
  # file gave scale_blocks_n 1 and scale_unnamed_n 0 beside a report of 3
  # groups, 2 of them not named (K-15). Without the inventory of groups (no
  # previews) the count of files is all there is.
  has_groups <- exists("scale_groups", inherits = FALSE) && !is.null(scale_groups) && nrow(scale_groups) > 0
  summary_table$scale_blocks_n   <- if (has_groups) nrow(scale_groups) else n_scale_files
  summary_table$scale_named_n    <- n_scales_found
  summary_table$scale_unnamed_n  <- if (has_groups)
    sum(is.na(scale_groups$scale) | !nzchar(scale_groups$scale)) else n_scale_unnamed
  summary_table$task_files_n     <- n_task_files
  summary_table$task_named_n     <- n_tasks_found
  summary_table$task_paper_only_n <- n_tasks_paper_only
  # the tasks in the trial-level files, and those of them that their files do
  # not name (per run, as the counts above)
  summary_table$trial_tasks_n <- length(trial_tasks)
  summary_table$trial_tasks_unnamed_n <- sum(!task_found$table$named)

  list(
    table = labels_df,
    codebook_vars = codebook_vars_df,
    # One row per column holding values its own codebook does not list.
    scale_violations = scale_violation_df,
    scales_osd = scales_osd,           # per-group inventory in OpenScales OSD form
    # for the scale_check module: whether the scale steps ran, the groups of
    # columns kept as scales, and what the report says about them
    scales_extracted = isTRUE(extract_scales),
    scale_groups = if (exists("scale_groups", inherits = FALSE)) scale_groups,
    scale_report = scale_lines,
    # the tables not searched for scales or tasks (outlined by data_check, #908)
    outlined_files = outlined_files,
    # groups of columns removed because their answers show they are not scales
    scale_groups_dropped = scale_groups_dropped,
    # per data file, the rating columns that are in no scale (5 or more)
    scale_unassigned = scale_unassigned,
    # for the scale_check module: the files with the columns of a task
    task_files_n = n_task_files,
    # the tasks in the trial-level files (extract_tasks): one row per task,
    # the findings on the names of their files, what the report says about
    # them, and how many findings the authors can act on
    tasks_extracted = isTRUE(extract_tasks),
    tasks = task_found$table,
    task_feedback = task_found$feedback,
    task_report = task_lines,
    task_problems_n = task_found$problems,
    summary_table = summary_table,
    na_replace = c(column_n = 0, matched_n = 0, unmatched_n = 0, clean_n = 0,
                   conflicted_n = 0, codebook_var_n = 0, unused_var_n = 0,
                   scale_blocks_n = 0, scale_named_n = 0, scale_unnamed_n = 0,
                   task_files_n = 0, task_named_n = 0, task_paper_only_n = 0,
                   trial_tasks_n = 0, trial_tasks_unnamed_n = 0),
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
