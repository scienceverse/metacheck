#' Data Check
#'
#' @description
#' This module classifies the files in a repository into semantic types
#' (data, code, documentation, materials, output, unknown) and, for tabular data files, extracts each column's type and summary
#' statistics.
#'
#' @details
#' The Data Check module consumes the file list produced by `repo_check` (or
#' any files added via `local_path`). Each file is classified with rule-based
#' heuristics layered over metacheck's `file_category()` and `file_types`: a
#' fixed extension (such as `.sav` or `.R`) wins first, then a README /
#' codebook file name, then any other data or code extension (such as `.csv`),
#' then a word in the name or folder (such as `Materials/`), then an extension
#' crosswalk. For every file classified
#' as tabular `data` that is available locally, the module reads the whole file,
#' describes each column with `data_col_facets()` and computes summary statistics
#' for numeric columns. Every sheet of a spreadsheet that holds a table is read:
#' a file with several such sheets has its columns under `source_file =
#' "file.xlsx [sheet]"`, and the `sheet` column names the sheet of any
#' spreadsheet with several sheets; a sheet of notes or a codebook is treated
#' as documentation when the file has another table. A column whose name or
#' values point to personal information (coordinates aside) or open answers is
#' described and counted, but the table holds no values or statistics of it.
#' Following DDI, a column is described by orthogonal facets
#' rather than a single type: `representation` (numeric/text/datetime/code/empty — how
#' it is stored), `measurement_level` (nominal/ordinal/interval/ratio, "continuous" for interval or ratio, "empty", "constant" and "unknown"),
#' `concept` (what it measures: reaction_time/age/gender/likert/id/…), `role`
#' (identifier/measure/condition/timestamp/design), `unit`, and a `quality` state
#' (ok/empty/constant). Concepts are detected by name+value rules (the demographic
#' concepts via `data_check_demographic()`); when `llm_use(TRUE)` the model fills
#' concepts and measurement levels the rules left blank. Qualtrics
#' survey exports are recognised (`data_check_is_qualtrics()`): their extra
#' header rows are stripped so columns type correctly, and the reserved
#' response-metadata columns (StartDate, Duration, Finished, ...) are tagged.
#'
#' The module's language model steps (file types, column concepts and
#' measurement levels, study groups) are blocked for now, whatever `llm_use()`
#' or the `llm` argument says: they do not add enough to run them currently
#' (#893), so everything described below as done with `llm_use(TRUE)` is done
#' by the rules alone.
#'
#' The module defaults to **rules-only** when `llm_use(FALSE)`: a column
#' whose level the rules cannot tell (a few whole numbers, say, which can be a
#' rating, a category code or a count) has `measurement_level` `unknown`. When
#' `llm_use(TRUE)`, ambiguous columns and unresolved file types (`unknown`) are
#' sent to `llm()` for optional refinement. Data, code, documentation and
#' materials files are assigned a study group (`ex1`, `pilot2`, ...), also
#' without an LLM, so that multi-study repositories can be recognised (used by
#' `psychds_check`); a README or licence for the whole repository has none
#' (`NA`), and an output or a file of unknown type may have none.
#'
#' Column extraction requires files to be readable from disk. Data files
#' that `repo_check` lists on OSF/GitHub/etc. are downloaded first (see
#' `download`). A file that was not downloaded (`file_location` is `NA`) is
#' classified but not column-extracted; pass `local_path` to point at a
#' downloaded copy of the repository.
#'
#' For a paper whose repository is on Dryad, this means column extraction
#' never happens unless a Dryad API key is set: Dryad requires one to
#' download file bytes, even from a fully public dataset (dataset listing
#' and metadata do not need one). Without a key, every Dryad file stays
#' classified but un-downloaded, column_n is 0, and a warning naming Dryad
#' and `?dryad_pat`/`?dryad_auth` is included among the download failures.
#' A one-time session message is also shown (see repo_check) the first time
#' a Dryad dataset is encountered with no key set.
#'
#' Every downloaded text file the authors wrote (code, settings, survey
#' definitions such as Qualtrics `.qsf` files, documentation, outputs) is
#' searched for keys: API keys, access tokens and private keys, which let
#' anyone who downloads the file use a paid service at the authors' cost. Of a
#' tabular data file only the column names and first 3 rows of the table as
#' read are searched: its values come from participants, but a key the authors
#' set for a whole survey (as embedded data in a Qualtrics survey flow) is
#' exported in every response. The search
#' uses the rules of the secret scanner betterleaks
#' (https://github.com/betterleaks/betterleaks, MIT licence) of high and medium
#' confidence. A key found turns the traffic light red; the report and the
#' `keys` table give its file, line and type, and only its beginning. Other
#' files over 25 MB and binary files are not searched. A key is never tested
#' with its provider. Every module's result has any whole key replaced by
#' "\[key removed\]" (see `module_run()`).
#'

#' <validation>This module has not been validated. All checks in the data_check module have unknown error rates. Carefully evaluate the output of this module. You can help improve this module by reporting an issue on GitHub.</validation>
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Levi Baruch
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object, or NULL to check local
#'   files only (see [test_paper()])
#' @param local_path optional path to a local directory. When provided, all
#'   files in it (recursively) are added to the file list alongside any files
#'   found via `repo_check`, and give the module local copies to column-extract.
#' @param local_only if TRUE, skip online repository lookups (see `repo_check`)
#' @param download what to download from online repositories (OSF/GitHub/Zenodo)
#'   into a temporary folder, or the lasting cache with `cache = TRUE`:
#'   * `"data"` (the default) fetches only the machine-readable files the checks
#'     analyse — tabular data, codebook/README files, `.txt` and `.iqdat`
#'     files, and archives that may hold these.
#'   * `"all"` fetches the files of every type not in `skip_types`, which by
#'     default leaves out materials and files of unknown type. For a local
#'     mirror of the repository, also set `skip_types = character(0)` and
#'     `options(metacheck.sample_similar = FALSE)` (see `peek_zips`). Files of
#'     installed software are never fetched. Still subject to the size caps
#'     below.
#'   * `FALSE` (or `"none"`) downloads nothing — files are only classified by
#'     name. `TRUE` is accepted as a synonym for `"data"`.
#'   Downloads are reused later in the same R session, and in later sessions
#'   with `cache = TRUE`.
#' @param skip_types an optional character vector of `data_type`s never to
#'   download even under `download = "all"` — e.g. `"materials"` for stimuli/
#'   media a release links to rather than mirrors. When `NULL` (the default),
#'   `"materials"` and `"unknown"` are skipped (stimuli/software, and the
#'   classifier's junk drawer of manuscripts / logs / unrecognised content,
#'   which would only inflate an archive); pass an explicit vector to override
#'   this, or `character(0)` to download every type. Skipped files are still
#'   listed (with a reason) in the manifest. Types: `"data"`, `"code"`,
#'   `"documentation"`, `"materials"`, `"output"`, `"unknown"`.
#' @param peek_zips if TRUE, look inside each `.zip` (via an HTTP range request,
#'   without downloading it — see [zip_peek()]) and only fetch zips that contain
#'   actual data or a codebook. A zip of only stimuli/materials is left for the
#'   release to link to rather than mirror. Zips whose contents cannot be peeked
#'   are downloaded as usual. A downloaded zip is also unpacked, and its files
#'   are classified and listed as their own rows. On by default (with it off,
#'   data inside zip archives was never found, see issue #424). Of 10 or more
#'   data files from a repository of the same kind and similar size in one
#'   folder (one per participant, say), only 3 are downloaded and read first
#'   (and the first file of up to 10 of its subfolders, if it has any);
#'   when these have the same columns, the others are taken to have the same
#'   and are neither downloaded nor read (`similar_to` in `structure` names
#'   the first file read). Of the data files that are on disk (a local
#'   folder, or the files unpacked from a downloaded zip) the first rows of
#'   each are read, and of 10 or more with the same columns, sheets and a
#'   similar size, wherever they lie, only 3 are read in full and
#'   described. Likewise, of 10 or more such zips that repo_check
#'   did not open, and of 10 or more such single compressed files (.gz, .bz2,
#'   .xz), 3 are downloaded and unpacked first, and when these hold the same
#'   (tables with the same columns, other files of the same kind) the others
#'   are not downloaded. A zip repo_check did not open is not downloaded when
#'   the zip opened in its place holds no file the checks read.
#'   `options(metacheck.sample_similar = FALSE)` reads every file.
#' @param max_file_size largest single file to download, in MB (default 100).
#'   A file over this is skipped on its own; the rest of the repository is
#'   still downloaded. Set `Inf` for no cap.
#' @param max_download_size largest total download per repository, in MB
#'   (default 500), used as a budget: files already in the cache count first,
#'   then missing files are added until the next one would not fit: code,
#'   readmes and codebooks of up to 5 MB each first, then the smallest of the
#'   other files. A file whose size cannot be found out is downloaded only up to
#'   `max_file_size` or what is left of the budget, whichever is smaller, and
#'   left out if it is larger. The
#'   summary text says how many files the budget left out and which limit to
#'   raise; files over `max_file_size` are listed in `download_oversize` (when
#'   at least one data file was read). Set
#'   `Inf` for no cap. Time is limited too: downloading the files of one
#'   repository may take 15 minutes (`options(metacheck.max_download_time = )`,
#'   in minutes), and reading the data files of one paper 15 minutes
#'   (`options(metacheck.max_read_time = )`); `Inf` lifts either. The report
#'   says how many files were not downloaded or not read by then (a file not
#'   read has the reason in `structure$not_read_reason`), and the check goes
#'   on with the others.
#' @param max_files_per_repo largest file COUNT a single repository may have
#'   before it is refused outright (default 100,000; `Inf` for no cap),
#'   before data_check looks at its files one by one (#702). Unlike the size
#'   caps above, this catches a repo whose sheer file COUNT (not byte size)
#'   makes per-file classification and full-content reading impractical for
#'   one paper's repository -- confirmed live 2026-09-07 against a real
#'   Zenodo record (SAPFLUXNET, ~4000 files) that took hours and multiple GB
#'   of memory. See [download_repo_files()]'s own parameter of the same name.
#' @param max_previews_size largest total size in memory, in MB, of the tables
#'   data_check keeps after reading them (default 1000), for its data-quality
#'   checks, the report's data preview and later modules (returned as
#'   `previews`). Each file is still read whole and its columns are described
#'   from all its rows; a table that would take the kept tables over this size
#'   is kept with its first 1000 rows only, and is listed in `previews_partial`.
#'   (An .xlsx or .ods sheet too large to read whole is read in blocks of
#'   rows, see option `metacheck.xlsx_max_sheet_mb`. A file of 50 MB or more,
#'   option `metacheck.memory_guard_mb`, is read in a separate R process that
#'   is stopped when less memory than option `metacheck.memory_reserve_gb` is
#'   left free (by default 10 percent of the memory, of the computer or of a
#'   container's limit, at least 2 GB but at most a quarter of it); the file is
#'   then named in the report and listed in `memory_stopped`.)
#'   The checks that read the kept tables (empty columns, numbers stored as
#'   text, personal information, careless responding, codebook_check's
#'   scales, ...) then see only those rows of it. Without a limit, the 147 eBird tables of
#'   one Dryad deposit (10.5061/dryad.hmgqnk9f3) filled the memory of a 32 GB
#'   computer. Set `Inf` for no limit.
#'   A table with more than 5,000 columns (option `metacheck.data_max_cols`,
#'   `Inf` for no limit) is described only in outline: the columns whose names
#'   or values point to personal information, or whose names point to
#'   coordinates or demographics, and up to 100 others. `outlined_tables`
#'   lists it with the names of all its columns.
#' @param osf_max_requests the largest number of requests to the OSF for
#'   listing one OSF project, passed to `repo_check()` when this module runs it
#'   (default 50; `Inf` for no limit). A project listed only in part is named
#'   in a warning before anything is downloaded, because files in folders not
#'   yet opened are not downloaded either.
#' @param cache if `TRUE`, keep downloaded files in a persistent on-disk cache
#'   (see [repo_cache_dir()]) so they are reused on later runs. If `FALSE` (the
#'   default), download to a temporary directory that is discarded when the R
#'   session ends — nothing accumulates on disk. Use `cache = TRUE` when
#'   repeatedly checking the same repositories or building an archive across
#'   runs; clear the cache with [repo_cache_clear()].
#' @param skip_on_api_limit if `TRUE`, a 429 that carries a confirmed
#'   rate-limit-exhausted signal (e.g. Dryad's per-day quota) skips that file
#'   instead of waiting out the host's own reset. Default `FALSE` (always
#'   wait for a confirmed reset) -- see [download_repo_files()]'s own
#'   parameter of the same name. Also forwarded to `repo_check()` and to the
#'   zip-peeking step below (`peek_zips`, [zip_peek()]), both of which make
#'   the same kind of request and can hit the same rate limit.
#' @param manifest optional path to write a per-paper file manifest as JSON: the
#'   full list of repository files with their download URL, size, type, Psych-DS
#'   target path, and whether each was downloaded (and if not, why). A directory
#'   path writes `<paper_id>.manifest.json` inside it; a path ending in `.json`
#'   is used verbatim. `NULL` (the default) writes nothing. `"."` writes to the working folder. Useful for auditing a
#'   corpus (what exists, what was fetched) and for building a data archive.
#' @param plot_distributions if TRUE, draw a distribution plot for each numeric
#'   column and embed it in the report. Off by default because it is the only
#'   part of this module that renders images, and a wide repository produces a
#'   great many of them.
#' @param max_facets the most distribution panels to draw in one plot when
#'   `plot_distributions = TRUE`; columns beyond this are not plotted.
#' @param careless if TRUE, respondents of survey data are screened for
#'   careless responding (straightlining in a block of rating items, in files
#'   with an identifier), and listed in `careless`. FALSE (default): not
#'   screened, as it takes long on large files and tells little.
#' @param describe_only if TRUE, return only what describes the files and
#'   their columns (`table`, `structure`, `previews`, `doc_sheets`, ...),
#'   without the report, the search for keys and the data validation
#'   (findings, spreadsheet formatting, careless responding). Used by
#'   [repo_file_metadata()]; FALSE (default) runs the whole module.
#' @param model the LLM model name (see `llm_model_list()`) used only when
#'   `llm_use(TRUE)`; unused while the module's language model steps are blocked
#' @param params a named list passed to `llm()` (e.g., `list(seed = 123)`),
#'   used only when `llm_use(TRUE)`
#' @param llm whether this check may use the language model (TRUE or FALSE). The default copies the global setting `llm_use()`; give TRUE or FALSE to set it for this check only. A check that this check starts itself gets the same value
#'
#' @returns a list
data_check <- function(paper, local_path = NULL, local_only = FALSE,
                       download = "data",
                       skip_types = NULL,
                       peek_zips = TRUE,
                       max_file_size = 100,
                       max_download_size = 500,
                       max_files_per_repo = 100000,
                       max_previews_size = 1000,
                       osf_max_requests = 50,
                       cache = FALSE,
                       skip_on_api_limit = FALSE,
                       manifest = NULL,
                       plot_distributions = FALSE,
                       max_facets = .dv_max_facets,
                       careless = FALSE,
                       describe_only = FALSE,
                       model = llm_model(),
                       params = list(),
                       llm = llm_use()) {

  # Normalise `download` to one of "none" / "data" / "all". Accept the legacy
  # logical form (TRUE = "data", FALSE = "none").
  download <- if (isTRUE(download)) "data"
              else if (isFALSE(download)) "none"
              else match.arg(as.character(download), c("data", "all", "none"))
  max_cols <- .data_max_cols()

  # The file tree ("#### Data Tree") is drawn by .file_tree_block() in
  # R/file-tree.R, which the repository apps and external modules use too.

  # Wrap a list of (filename -> table) into a Quarto tabset, one tab per file
  # with the filename as the tab label. Using Quarto's native `.panel-tabset`
  # lets the framework handle tab switching and widget sizing, rather than
  # hand-rolled show/hide JS. Tab-heading level (##) becomes a tab label and is
  # not added to the report TOC.
  # At most .report_file_tabs() files get a table (R/report-helpers.R), with a
  # note when there are more, so the report stays small for large deposits.
  file_tabset <- function(files, table_fun) {
    if (length(files) == 0) return(NULL)
    files <- .report_file_tabs(files)
    note <- attr(files, "note")
    # Always emit a canonical Quarto `.panel-tabset` (D132); static and
    # checklist reports rewrite tabsets to stacked `#####` headings at render
    # time so module outputs are independent of report_type().
    # Each tab heading and its body are separate blocks joined by a blank line:
    # Pandoc only parses a `## heading` when a blank line precedes it, so a
    # single newline can let the heading be swallowed into the previous block
    # (collapsing the tabset to one tab with a literal "## file" showing).
    tabs <- vapply(files, function(f) {
      paste(c(paste0("## ", f), table_fun(f)), collapse = "\n\n")
    }, character(1))
    paste(c(note, "::: {.panel-tabset}", tabs, ":::"), collapse = "\n\n")
  }

  # One descriptives table per source file. `desc` must include a `source_file`
  # column; the remaining columns are shown in each per-file table.
  desc_file_tabset <- function(desc) {
    file_tabset(unique(desc$source_file), function(f) {
      tbl <- desc[desc$source_file == f, setdiff(names(desc), "source_file"),
                  drop = FALSE]
      scroll_table(tbl, maxrows = 25)
    })
  }

  # One raw-data preview per file, showing the actual rows and columns. Previews
  # are capped at `preview_rows` to keep the report light; a note is added when
  # a file is truncated.
  data_file_tabset <- function(previews, preview_rows = 100L) {
    file_tabset(names(previews), function(f) {
      df <- previews[[f]]
      # a table kept with its first rows only (max_previews_size) has more rows
      n_full <- c(previews_partial$n_rows[previews_partial$source_file == f], nrow(df))[1]
      shown  <- utils::head(df, preview_rows)
      c(
        scroll_table(shown, maxrows = 10),
        if (n_full > preview_rows)
          sprintf("*Showing the first %d of %d rows.*", preview_rows, n_full)
      )
    })
  }

  # Resolve a usable paper_id: the info table (used by paper_id()) may be empty
  # for papers built without full metadata, so fall back to the files table's
  # paper_id and then the paper object's own id. Returns every paper's id (a
  # paperlist batch has more than one) -- used where `files` cannot say which
  # papers it covers (the zero-files manifest below), so a manifest still gets
  # written for every paper, not just paper_id[[1]].
  .pids_all <- function(files = NULL) {
    id <- paper_id(paper)
    if (length(id) == 0 && !is.null(files) && "paper_id" %in% names(files))
      id <- unique(files$paper_id)
    if (length(id) == 0) id <- paper$paper_id %||% NA_character_
    id
  }
  # The same, collapsed to the first paper's id.
  .pid <- function(files = NULL) .pids_all(files)[[1]]

  # ── 1. Get the file list from repo_check ────────────────────────────────────
  all_files <- get_prev_outputs("repo_check", "table")
  # Repositories found but not listable (size-gated GitHub, private OSF, ...);
  # kept so a downstream converter can explain why a paper yielded no files.
  listing_gated <- get_prev_outputs("repo_check", "gated_repos")
  # Per-file naming problems (spaces, special characters, unclassifiable, ...),
  # for the "Naming issue" column in the file tree below. repo_check computes
  # these from file_name/file_path/data_type, so re-fetch rather than recompute.
  tree_naming_issues <- get_prev_outputs("repo_check", "naming_issues")
  # Files that do not belong in a repository, which repo_check leaves out of
  # its table; the file tree marks them (junk: remove / keep only on purpose).
  tree_useless <- get_prev_outputs("repo_check", "useless_files")
  # OSF projects repo_check listed only in part (`osf_max_requests`); warned
  # about below, before anything is downloaded
  listing_partial <- get_prev_outputs("repo_check", "partial_repos")
  if (is.null(all_files)) {
    # cache forwarded from this call's own `cache` argument: without it,
    # repo_check() falls back to its own default (cache = FALSE) regardless
    # of what the caller asked for, and every repo listing (Dryad/Zenodo/OSF/
    # ...) is re-queried from scratch on every restart -- exactly the
    # repeated-listing quota exhaustion R/repo-info-cache.R / cache.R's own docs
    # describe (confirmed live again 2026-09-13: batch 1 of a fresh corpus
    # rerun hit Dryad's 100/day zip quota despite cache = TRUE requested
    # throughout the reproducibility_check -> data_check chain).
    # skip_on_api_limit forwarded the same way: repo_check()'s own peek_zips
    # step (zip_peek(), R/zip-peek.R) can now hit and wait out the same
    # confirmed rate limit data_check()'s own downloads do, so a caller who
    # asked not to wait for THOSE must not silently still wait here (issue #427).
    if (!is.null(local_path)) {
      mo <- module_run(paper, "repo_check", local_path = local_path,
                       local_only = local_only, cache = cache,
                       osf_max_requests = osf_max_requests,
                       skip_on_api_limit = skip_on_api_limit,
                       max_file_size = max_file_size,
                       max_download_size = max_download_size,
                       llm = llm)
    } else {
      mo <- module_run(paper, "repo_check", local_only = local_only, cache = cache,
                       osf_max_requests = osf_max_requests,
                       skip_on_api_limit = skip_on_api_limit,
                       max_file_size = max_file_size,
                       max_download_size = max_download_size,
                       llm = llm)
    }
    all_files <- mo$table %||% data.frame(
      file_name = character(0), repo_url = character(0),
      file_location = character(0)
    )
    listing_gated <- mo$gated_repos
    tree_naming_issues <- mo$naming_issues
    tree_useless <- mo$useless_files
    listing_partial <- mo$partial_repos
  }
  # Repositories with more files than max_files_per_repo are refused here,
  # before the steps below that take time for every file (#702)
  count_refused <- .repos_over_count(all_files, max_files_per_repo)
  if (nrow(count_refused)) {
    for (m in count_refused$message) .cap_report(m)
    all_files <- all_files[!all_files$repo_url %in% count_refused$repo_url, , drop = FALSE]
  }
  if (download != "none" && nrow(all_files) > 0)
    .cap_report_partial(listing_partial, all_files$repo_url)
  # repositories listed only in part or not at all: the checks below do not
  # see all their files, which the report and summary say (#681)
  not_listed <- .repos_not_listed_text(listing_partial, listing_gated, all_files$repo_url)

  # ── 2. Classify every file into a data_check semantic type ───────────────────
  if (nrow(all_files) == 0) {
    # Still write an (empty) manifest when one was requested, so every paper —
    # including those with no accessible repository — has a manifest entry and a
    # corpus audit can tell "no repo" apart from "not yet processed".
    if (!is.null(manifest)) {
      empty_files <- data.frame(
        file_name = character(0), file_path = character(0),
        repo_url = character(0), file_url = character(0),
        file_size = numeric(0), data_type = character(0),
        data_format = character(0), file_location = character(0),
        stringsAsFactors = FALSE)
      manifest_path <- .data_check_write_manifest(
        manifest, empty_files, logical(0), NULL,
        paper_id = .pids_all(all_files), download = download,
        max_file_size = max_file_size, max_download_size = max_download_size,
        skip_types = skip_types)
    }
    return(list(
      # all_files here is already the real, correctly-typed base frame
      # (paper_id, file_name, file_location, ...), just zero rows -- return
      # it for BOTH table and structure (module_run() sets each to NULL
      # otherwise) so bind_rows() across a corpus/batch does not drop these
      # columns to nothing for every paper when even one paper's repo_check
      # found no files at all (the same class of bug found and fixed in
      # code_check.R's and codebook_check.R's equivalent empty-result paths).
      table = all_files,
      structure = all_files,
      # yellow when a repository was not listed in full: its data may exist
      # unseen (#681)
      # (and when a repository was refused for its number of files, #702)
      traffic_light = if (is.null(not_listed$summary) && !nrow(count_refused)) "na" else "yellow",
      summary_text = if (is.null(not_listed$summary) && !nrow(count_refused))
        "We found no files to analyse." else
        paste("\n- ", c("We found no files to analyse.", not_listed$summary,
                        count_refused$message), collapse = ""),
      report = not_listed$report,
      gated_repos = listing_gated,
      partial_repos = listing_partial,
      count_refused = count_refused,
      manifest_path = if (!is.null(manifest)) manifest_path else NULL,
      summary_table = data.frame(
        paper_id = .pid(all_files),
        data_file_n = 0, column_n = 0
      )
    ))
  }

  rc_type <- all_files$data_type
  all_files$data_type <- data_classify_files(all_files$file_name, all_files$file_path,
                                             group = all_files$repo_url)
  # A zip repo_check did not open because a sample of its group was
  # (`similar_to`, #864) keeps the type repo_check gave it, that of the
  # sample's files; by its name alone it is "unknown" (an archive not yet
  # opened), so 714 zips of data in 9msby_v3 were counted as unknown files.
  sim_zip <- !is.na(all_files$similar_to %||% rep(NA_character_, nrow(all_files))) &
    .is_zip(all_files$file_name)
  if (any(sim_zip) && !is.null(rc_type)) {
    keep_rc <- sim_zip & !is.na(rc_type)
    all_files$data_type[keep_rc] <- rc_type[keep_rc]
  }
  # A file in a folder of installed software (node_modules, site-packages,
  # renv/library; .in_installed_software_folder()) is the software's own,
  # never the authors' data or documentation, also when it reads as such (a
  # package's package.json, README or test .csv): materials, which are not
  # downloaded. One repository with a committed node_modules folder (19,426
  # of its 24,021 files) spent data_check's 15 minutes of downloading on it
  # (#920). A local folder and an unpacked archive leave such folders out
  # already (archive-local.R, .archive_keep()).
  installed_sw <- .in_installed_software_rows(all_files)
  all_files$data_type[installed_sw] <- "materials"
  # Fine-grained documentation role (readme / codebook / supplemental), NA for
  # non-documentation rows. Drives root-vs-per-study placement (readme is
  # collection-level) and which files codebook_check parses.
  all_files$doc_role <- .data_doc_role(all_files$file_name, all_files$data_type)
  ext <- tolower(tools::file_ext(all_files$file_name))
  all_files$data_format <- ifelse(all_files$data_type == "data",
                                  data_format(ext), NA_character_)
  # (the format of such a zip is that of the files in it, not known here)
  all_files$data_format[sim_zip] <- NA_character_
  # Study-group assignment (ex1 / pilot2) is only attempted with an LLM for the
  # residual cases the deterministic passes leave unresolved; without an LLM it
  # is still fully deterministic (see data_group_llm()). The root readme and
  # root ro-crate-metadata.json are collection-level and are never assigned a
  # group at all (see the exclusion below) — every OTHER file always resolves
  # to a real study code, never NA and never a "shared" placeholder.
  all_files$group <- NA_character_
  all_files$referenced_by <- vector("list", nrow(all_files))

  llm_file_updates <- 0L
  llm_col_updates <- 0L
  # files and columns the model gave no usable answer for, also when asked
  # again (#673): the paper each belongs to, for the report and summary_table
  llm_file_unanswered <- character(0)
  llm_col_unanswered  <- character(0)
  llm_group_updates <- 0L
  roster_check      <- NULL
  group_unresolved  <- character(0)
  llm_model_used <- NA_character_

  # Optional LLM pass for files still unresolved after rules.
  # BLOCKED: this LLM classification does not add enough to run it currently,
  # see .data_llm_classify() (#893).
  if (.data_llm_classify()) {
    amb_files <- which(all_files$data_type == "unknown")
    if (length(amb_files) > 0) {
      file_text <- vapply(amb_files, function(i) {
        fname <- all_files$file_name[[i]] %||% ""
        ext_i <- tolower(tools::file_ext(fname))
        sprintf("file_name: %s\nextension: %s", fname, ifelse(nzchar(ext_i), ext_i, "none"))
      }, character(1))

      file_prompt <- paste(
        "Classify each file into one type:",
        "documentation, materials, output, unknown.",
        "Return one result per numbered input line, echoing its index and the",
        "best single type as `value`. Use 'unknown' when uncertain."
      )

      file_levels <- c("documentation", "materials", "output", "unknown")
      pred <- .llm_classify_batched(file_text, file_prompt,
                                    value_desc = "Best single semantic file type",
                                    valid = file_levels,
                                    model = model, params = params,
                                    phase = "Classifying file types")
      if (is.na(llm_model_used))
        llm_model_used <- attr(pred, "llm_model") %||% NA_character_
      llm_file_unanswered <- as.character(
        (all_files$paper_id %||% rep(NA_character_, nrow(all_files)))[
          amb_files[attr(pred, "llm_unanswered")]])

      ok <- !is.na(pred)
      if (any(ok)) {
        all_files$data_type[amb_files[ok]] <- pred[ok]
        llm_file_updates <- sum(ok)
      }
    }

  }

  # ── 2b. Study groups ─────────────────────────────────────────────────────────
  # Classify each analysable file into a study group. This is DETERMINISTIC where
  # the evidence allows — the source repository, a path that names its study, the
  # data a script reads/writes, and the studies the manuscript names — so it runs
  # whether or not an LLM is enabled. data_group_llm() falls back to the model
  # only for files none of that evidence can place (and only when llm_use(TRUE)).
  #
  # The root readme and root ro-crate-metadata.json are collection-level: they
  # are never assigned a study, so they must never be sent to data_group_llm()
  # at all (it treats every input row as needing exactly one study code). A
  # readme is "root" here when nothing else already ties it to one specific
  # study: its own path names no study, AND it is not inside a directory that
  # (by name) already reads as a per-study folder. A repo with a genuine
  # per-study README (e.g. study1/README.md) keeps that file grouped normally;
  # only the true collection-wide readme is excluded.
  # path_for_group is coalesced PER ELEMENT (not just when the whole column is
  # NULL, which %||% alone would miss): a mixed multi-source file list can have
  # individual rows where file_path is NA even though the column exists, which
  # would otherwise make is_root_readme itself NA for that row.
  path_for_group <- ifelse(
    is.na(all_files$file_path) | !nzchar(all_files$file_path %||% ""),
    all_files$file_name, all_files$file_path)
  # A LICENSE is collection-level exactly like the readme (one licence for the
  # whole deposit, never one per study), so it is excluded from per-study
  # grouping the same way — see the "license" doc_role in .data_doc_role() and
  # its root placement in psychds_check.R's target_of().
  # (the path is read only for the readme and licence rows: for every file it
  # took 14 minutes in a repository of 369,548 files, #702)
  is_root_readme <- !is.na(all_files$doc_role) &
    all_files$doc_role %in% c("readme", "license")
  is_root_readme[is_root_readme] <-
    is.na(.data_group_from_path(path_for_group[is_root_readme])) &
    !grepl("study[-_]?[0-9]|/ex[0-9]|/pilot[0-9]", tolower(path_for_group[is_root_readme]))
  is_root_readme[is.na(is_root_readme)] <- FALSE

  grp <- data_group_llm(all_files[!is_root_readme, , drop = FALSE],
                        model = model, params = params, paper = paper)
  group_no_evidence <- FALSE
  if (!is.null(grp)) {
    all_files$group[!is_root_readme] <- grp$group
    all_files$referenced_by[!is_root_readme] <- grp$referenced_by
    all_files$group_by_repo <- FALSE
    all_files$group_by_repo[!is_root_readme] <- grp$by_repo
    llm_group_updates <- sum(!is.na(grp$group))
    # an attribute, not a column: grp$model was always NULL, so the
    # study-group model was never reported (U99)
    if (is.na(llm_model_used)) llm_model_used <- attr(grp, "model") %||% NA_character_
    roster_check <- attr(grp, "roster_check")
    group_unresolved <- attr(grp, "unresolved") %||% character(0)
    group_no_evidence <- isTRUE(attr(grp, "no_evidence"))
  }

  # ── 2c. Download the files this module (and codebook_check) will read ─────────
  # repo_check lists OSF/GitHub/Zenodo files without fetching them. With
  # download = "data" (default) fetch only the readable subset the checks analyse
  # (tabular data + codebook/readme); with download = "all" fetch every file, for
  # building a complete data archive. The size caps skip files one by one (over
  # max_file_size, or of unknown size), and fill max_download_size as a
  # budget, code and documentation first, then the smallest files (see
  # download_repo_files()).
  # (the repositories refused above for their number of files first)
  gated_repos <- if (nrow(count_refused)) count_refused[c("repo_url", "message")]
  oversize_files <- NULL
  failed_files   <- NULL
  # members of zips that could not be unpacked (.expand_zip(), #680)
  unpack_failed  <- NULL
  # Which files this run WANTS to download (kept in scope for the manifest).
  want <- if (download == "all") {
    rep(TRUE, nrow(all_files))
  } else if (download == "data") {
    # Always fetch .txt and .iqdat, whatever the name-based classifier guessed,
    # and whatever data_format() said. Both carry TRIAL-LEVEL data that is read
    # by the Behaverse path (.bh_read_file), NOT by data_read_head — so neither
    # is "tabular" in the sense the first clause tests, and gating them on it
    # would mean never fetching them.
    #   * .txt is ambiguous: it can hold experiment data (E-Prime exports, task
    #     logs), a codebook, or plain prose, and the classifier only sees the
    #     remote FILE NAME. Fetching them all and reclassifying from content
    #     afterwards (see .txt_reclassify below) is the only way to find
    #     trial-level data published as .txt.
    #   * .iqdat is unambiguous (Inquisit output) but has no data_read_head()
    #     branch, so data_format() correctly calls it "raw". It must still be on
    #     disk for .bh_is_trial_level_file() to screen it and for the psychds
    #     release to carry it into data/, where .bh_data_files() finds it.
    # Both are cheap tab/comma-delimited text: ~169 KB mean for .txt across the
    # corpus cache, and the per-file / per-repo size caps still apply. Note a
    # study can publish one .iqdat PER PARTICIPANT per block (439 in one corpus
    # study for a single task), which the caps are there to bound.
    (all_files$data_type == "data" &
       !is.na(all_files$data_format) & all_files$data_format == "tabular") |
      (all_files$data_type == "documentation" &
         !is.na(all_files$doc_role) & all_files$doc_role %in% c("codebook", "readme")) |
      grepl("[.](txt|iqdat)$", all_files$file_name, ignore.case = TRUE)
  } else {
    rep(FALSE, nrow(all_files))   # download = "none"
  }
  # Never fetch excluded types. When the caller does not pass `skip_types`, two
  # types are excluded BY DEFAULT even under download = "all": `materials`
  # (stimuli/software a release links to rather than mirrors) and `unknown`
  # (the classifier's junk drawer — manuscripts, logs, unrecognised content,
  # with no analytic value that would inflate an archive). Files worth keeping
  # are rescued OUT of `unknown` upstream, before this gate: by the name rules
  # in data_classify_files() (prereg/readme/codebook) and by the LLM file-type
  # pass above. A caller who really wants everything can pass
  # skip_types = character(0).
  never_fetch <- if (is.null(skip_types)) c("materials", "unknown") else skip_types
  if (length(never_fetch) > 0) {
    # A readable archive (.zip / tar family / single-file .gz|.bz2|.xz) is not
    # itself a content type (an archive crosswalks to `unknown` only because it
    # hasn't been opened yet), but its CONTENTS may be data/documentation — the
    # whole point of the peek/expand machinery is to open it and keep the inner
    # data. So the `unknown` exclusion must NOT strip a container we can open,
    # or we would silently drop every zipped/tarred dataset. Archives base R
    # CANNOT open (.7z/.rar/...) are not carved out: they stay excluded and
    # repo_check warns the author to re-upload as .zip.
    # A freshly-discovered archive is typed "unknown" (the archive -> "unknown"
    # crosswalk rule), so `want` is already FALSE for it before this line ever
    # runs: `keep_archive` must PROMOTE that FALSE to TRUE, not just survive an
    # AND against an already-TRUE `want` (an AND alone can never turn FALSE into
    # TRUE, which made this rescue a no-op for every unopened archive) (#456).
    # (not one in a renv folder: the source of an R package, not data, which
    # the budget's choice of files leaves out as well, see .budget_counted())
    keep_archive <- .is_readable_archive(all_files$file_name) & !.in_renv_folder(all_files)
    want <- (want & !(all_files$data_type %in% never_fetch)) | keep_archive
  }
  # not the files of installed software, also with download = "all" or
  # skip_types = character(0) (see installed_sw above, #920)
  want[installed_sw] <- FALSE
  # A zip repo_check did not open because a sample of its group was
  # (`similar_to`, #864) is downloaded only when that sample holds a file the
  # checks read. Without sampling, repo_check opens every zip and each of its
  # files is fetched or not on its own; a zip that cannot be seen into is
  # always downloaded, so the 714 zips of eye-tracking recordings in
  # 9msby_v3 (.asc and .edf, which nothing reads) filled the download limit
  # and left 2 tables unread.
  zip_peek_reason <- rep(NA_character_, nrow(all_files))
  # archives a sample stands for (#864, below), which are not unpacked either
  sampled_out <- rep(FALSE, nrow(all_files))
  sim_zip_want <- want & .is_zip(all_files$file_name) &
    !is.na(all_files$similar_to %||% rep(NA_character_, nrow(all_files)))
  for (src in unique(all_files$similar_to[sim_zip_want])) {
    mem <- which(all_files$archive_url %in% src &
                   !is.na(all_files$archive_member %||% rep(NA_character_, nrow(all_files))))
    if (!any(want[mem])) {
      rows <- which(sim_zip_want & all_files$similar_to %in% src)
      want[rows] <- FALSE
      zip_peek_reason[rows] <- paste0("zip skipped: like the zip sampled from its group, ",
                                      "which holds no file the checks read (#864)")
    }
  }
  # Many data files of one kind in one folder (one per participant, say): a
  # sample of each group is downloaded and read first, and when the sampled
  # files have the same columns the others are taken to be the same and are
  # neither downloaded nor read (#864, .data_sample_similar(),
  # R/similar-files.R). Only files from a repository: the files on disk are
  # sampled by their own columns in section 3 (.data_similar_on_disk()). A
  # zip repo_check did not open (`similar_to` already set) is decided further
  # below.
  # (options(metacheck.sample_similar = FALSE) reads every file)
  similar_to <- all_files$similar_to %||% rep(NA_character_, nrow(all_files))
  # downloads the rows idx of all_files for a sample (a file already on disk
  # is not downloaded again); their file_location, NA where it failed
  fetch_sample <- function(idx) {
    loc <- all_files$file_location[idx]
    need <- is.na(loc) | !nzchar(loc %||% "") | !file.exists(loc %||% "")
    if (any(need)) {
      dl <- suppressMessages(download_repo_files(
        all_files[idx[need], , drop = FALSE],
        max_file_size = max_file_size, max_download_size = max_download_size,
        max_files_per_repo = max_files_per_repo, repo_listing = all_files,
        cache = cache, skip_on_api_limit = skip_on_api_limit))
      loc[need] <- dl$file_location
    }
    loc
  }
  if (download != "none" && .sample_similar_on() && nrow(all_files)) {
    remote <- (!is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")) |
      (!is.na(all_files$archive_url %||% NA_character_) &
         !is.na(all_files$archive_member %||% NA_character_))
    is_data_file <- (all_files$data_type == "data" & !is.na(all_files$data_format) &
                       all_files$data_format == "tabular") |
      grepl("[.](txt|iqdat)$", all_files$file_name, ignore.case = TRUE)
    cand <- which(want & remote & is_data_file & is.na(similar_to) &
                    !.is_readable_archive(all_files$file_name))
    if (length(cand) >= 10L) {
      sim <- .data_sample_similar(all_files, cand, fetch_sample)
      got <- !is.na(sim$location)
      all_files$file_location[got] <- sim$location[got]
      skip <- !is.na(sim$similar_to)
      similar_to[skip] <- sim$similar_to[skip]
      want[skip] <- FALSE
    }
  }
  if (any(!is.na(similar_to))) all_files$similar_to <- similar_to
  # When the code will run, every file the run could need is fetched too (see
  # .download_for_run()); code_check, which runs first in a chain, has usually
  # fetched them already, and download_repo_files() then finds them on disk.
  if (download != "none" && .download_for_run()) want <- want | .run_download_want(all_files, max_download_size)

  # Peek inside zips (HTTP range request, no full download) and only keep those
  # that hold actual data/documentation content; a zip of only materials is
  # left to be linked, not mirrored. Zips we cannot peek are kept (downloaded
  # as usual).
  if (isTRUE(peek_zips) && download != "none") {
    is_zip <- want & grepl("[.]zip$", all_files$file_name, ignore.case = TRUE) &
      !is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")
    if (any(is_zip)) {
      zpb <- pb(sum(is_zip), "Peeking into zips [:bar] :current/:total")
      on.exit(zpb$terminate(), add = TRUE)
      # A zip already on disk (e.g. inside a ResearchBox, whose file_url is the
      # box's web page) is read from the file rather than peeked at its URL,
      # and a size the listing already gave saves the peek a HEAD request (see
      # .zip_local_source() and zip_peek()'s `size`).
      zip_src <- .zip_local_source(all_files)
      # A zip repo_check did not open because a sample of its group was
      # (`similar_to`, #864) is decided by that sampled zip, whose listing
      # zip_peek() keeps in memory: one request per group at most, not one
      # per zip. Its size is the sampled zip's (archive_size of its members).
      # (`similar_to` as set above)
      for (i in which(is_zip)) {
        src <- if (!is.na(zip_src[i])) zip_src[i] else all_files$file_url[i]
        src_size <- all_files$file_size[i] %||% NULL
        if (!is.na(similar_to[i])) {
          src <- similar_to[i]
          src_size <- all_files$archive_size[match(src, all_files$archive_url)] %||% NULL
        }
        d <- zip_decision(src, skip_types = skip_types %||% "materials",
                         cache = cache, skip_on_api_limit = skip_on_api_limit,
                         size = src_size)
        if (isFALSE(d$worth)) {
          want[i] <- FALSE
          zip_peek_reason[i] <- paste0("zip skipped: ", d$reason)
        }
        zpb$tick()
      }
    }
  }
  # Archives that data_check would download one by one to unpack them, of
  # which a sample is downloaded and unpacked first; when the sampled archives
  # hold the same (tables with the same columns, other files of the same
  # extension and type), the others are not downloaded (#864,
  # .archive_data_signature()). These are the zips repo_check took from a
  # sample (`similar_to`) whose sample holds a table (one zip of tables per
  # participant), and single compressed files (.gz, .bz2, .xz; y4x29_v3: 9,072
  # .json.gz files, 750 to a folder). An archive already on disk (from an
  # earlier run, or fetched for running the code) is sampled too, and one the
  # sample stands for is not unpacked (`sampled_out`), as a data file taken to
  # be like a sampled one is not read when it is on disk.
  n_zip_similar <- 0L
  n_zip_similar_groups <- 0L
  n_gz_similar <- 0L
  n_gz_similar_groups <- 0L
  if (download != "none" && .sample_similar_on() && nrow(all_files)) {
    has_url0 <- !is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")
    mfs0 <- max_file_size %||% Inf
    zbudgets <- new.env(parent = emptyenv())
    archive_sigs <- function(idx) {
      loc <- fetch_sample(idx)
      all_files$file_location[idx] <<- loc
      vapply(seq_along(idx), function(j) {
        row1 <- all_files[idx[j], , drop = FALSE]
        repo <- row1$repo_url
        left <- Inf
        # the same budget as the unpacking below
        counted <- !is.na(loc[j]) && .in_download_folder(loc[j]) && !is.na(repo)
        if (counted) {
          if (is.null(zbudgets[[repo]]))
            zbudgets[[repo]] <- .repo_budget(repo, all_files, cache = cache,
                                             max_file_size = mfs0,
                                             max_download_size = max_download_size %||% Inf)
          left <- .budget_free(zbudgets[[repo]])
        }
        # What the unpacking adds is counted in the archive's own folder
        # (.archive_dest()), not by counting the repository's whole folder
        # again after each archive: with 9,072 .json.gz files beside 7,000
        # others (y4x29_v3) that count took most of the check's time (#839).
        held <- if (counted) .repo_disk_bytes(.archive_dest(loc[j]))
        s <- .archive_data_signature(loc[j], row1, skip_types = skip_types %||% "materials",
                                     max_bytes = if (is.finite(mfs0)) mfs0 * 1024 * 1024 else Inf,
                                     max_total = left)
        if (counted)
          zbudgets[[repo]]$disk <- zbudgets[[repo]]$disk +
            .repo_disk_bytes(.archive_dest(loc[j])) - held
        s
      }, character(1))
    }
    zcand <- if (isTRUE(peek_zips))
      which(want & !is.na(similar_to) & .is_zip(all_files$file_name) & has_url0)
      else integer(0)
    if (length(zcand) >= 10L) {
      like <- .similar_plan(all_files, zcand, archive_sigs)
      zskip <- !is.na(like)
      want[zskip] <- FALSE
      sampled_out[zskip] <- TRUE
      zip_peek_reason[zskip] <- paste0("zip skipped: like the zips sampled from its group, ",
                                       "which hold the same (#864)")
      n_zip_similar <- sum(zskip)
      n_zip_similar_groups <- length(unique(like[zskip]))
    }
    # (also one inside a zip repo_check listed file by file, fetched on its
    # own: y4x29_v3 has 3,024 .json.gz files in one zip)
    remote0 <- has_url0 | (!is.na(all_files$archive_url %||% NA_character_) &
                             !is.na(all_files$archive_member %||% NA_character_))
    gcand <- which(want & is.na(similar_to) & .is_single_compress(all_files$file_name) &
                     !.in_renv_folder(all_files) & remote0)
    if (length(gcand) >= 10L) {
      like <- .similar_plan(all_files, gcand, archive_sigs)
      gskip <- !is.na(like)
      want[gskip] <- FALSE
      addr0 <- dplyr::coalesce(as.character(all_files$file_url),
                               as.character(all_files$file_path), all_files$file_name)
      similar_to[gskip] <- addr0[like[gskip]]
      sampled_out[gskip] <- TRUE
      zip_peek_reason[gskip] <- paste0("compressed file skipped: like the files sampled from ",
                                       "its group, which hold the same (#864)")
      n_gz_similar <- sum(gskip)
      n_gz_similar_groups <- length(unique(like[gskip]))
      all_files$similar_to <- similar_to
    }
  }
  if (download != "none") {
    # A row has a real file_url (a plain download target) OR, for a member of
    # a zip repo_check's own peek already expanded (see "look inside .zip
    # archives", inst/modules/repo_check.R), an archive_url + archive_member
    # pair instead -- download_repo_files() fetches that member on its own via
    # a byte-range request against archive_url, without downloading the rest
    # of the archive (see its own "Archive members" section, R/repo-download.R).
    has_target <- (!is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")) |
      (!is.na(all_files$archive_url %||% NA_character_) &
         nzchar(all_files$archive_url %||% "") &
         !is.na(all_files$archive_member %||% NA_character_))
    need_dl <- want &
      (is.na(all_files$file_location) | !nzchar(all_files$file_location %||% "")) &
      has_target
    if (any(need_dl)) {
      # The FULL listing (its file count per repository), not just the need_dl
      # subset passed below -- download_repo_files()'s max_files_per_repo
      # gate needs this to catch an oversized repo whose still-needed rows
      # happen to fall under the cap even though its real size does not (see
      # download_repo_files()'s own repo_file_counts roxygen, now worked out from repo_listing, for the live
      # incident this closes).
      # The same listing also gives the choice of files for the budget, the
      # same choice code_check makes (#699).
      dl <- download_repo_files(all_files[need_dl, , drop = FALSE],
                                max_file_size = max_file_size,
                                max_download_size = max_download_size,
                                max_files_per_repo = max_files_per_repo,
                                repo_listing = all_files,
                                cache = cache,
                                skip_on_api_limit = skip_on_api_limit)
      all_files$file_location[need_dl] <- dl$file_location
      # Files in a gated repo keep file_location = NA, so they fall out of the
      # has_local extraction filter naturally. The refusal was already reported
      # inline (and warned) by .cap_report inside download_repo_files.
      gated_repos <- rbind(gated_repos, attr(dl, "gated"))
      # Kept for the manifest: which files the per-file cap skipped
      # (intentional) and which downloads failed after retries (unintentional —
      # the re-run signal).
      oversize_files <- attr(dl, "oversize_skipped")
      failed_files   <- attr(dl, "failed")
    }

    # Unlike .spv/.smcl (unambiguously SPSS/Stata-specific), ".out" is a
    # generic extension also used for compiled Unix binaries and unrelated
    # tool logs, so classifying it "output" by extension alone (needed to
    # get it downloaded in the first place) can be a false positive.
    # Content can only be checked once the file is actually on disk, so
    # reclassify any downloaded .out that fails the real Mplus-version-banner
    # check (.mplus_is_genuine_output(), R/mplus.R) back to "unknown" here.
    is_out <- all_files$data_type == "output" &
      grepl("\\.out$", all_files$file_name, ignore.case = TRUE) &
      !is.na(all_files$file_location) & nzchar(all_files$file_location %||% "") &
      file.exists(all_files$file_location %||% "")
    if (any(is_out)) {
      not_mplus <- vapply(all_files$file_location[is_out], function(p)
        !.mplus_is_genuine_output(p), logical(1))
      all_files$data_type[which(is_out)[not_mplus]] <- "unknown"
    }

    # Expand downloaded archives we can OPEN with base R (zip, tar family, and
    # single-file .gz/.bz2/.xz): unpack, classify the inner files, add the
    # data/documentation ones to the file list (dropping inner materials), and
    # DROP the archive's own row entirely — a zip/tar/gz is never itself a
    # content type (only its contents are; a .csv.gz is, for every purpose, a
    # .csv), so once its contents have been extracted and added as their own
    # classified rows, the container row has served its purpose and is removed
    # rather than kept around under some placeholder type. The original archive
    # stays the "link" for any inner materials left un-extracted. An archive of
    # only materials contributes no rows, i.e. it is dropped as if it had not
    # been downloaded.
    #
    # Zip expansion is gated on peek_zips (its pre-download peek is the paired
    # optimisation); tar/gz have no peek, so they always expand when downloaded.
    # .7z/.rar are NOT here — base R cannot read them (repo_check warns instead).
    # Archives inside an unpacked archive are opened in turn, up to three
    # levels deep, within the same limits: zips inside zips were not
    # opened (#700). Each pass opens only the archives the pass before
    # unpacked, as the archives it opens leave the file list.
    for (archive_level in 1:3) {
      on_disk <- !is.na(all_files$file_location) &
        nzchar(all_files$file_location %||% "") &
        file.exists(all_files$file_location %||% "")
      # An archive in a renv folder is the source of an R package renv keeps,
      # not data, and is not unpacked: mp20233958's renv_0.17.3.tar.gz, in
      # renv/library/ inside a Zenodo zip, failed to unpack because its path
      # passed the Windows limit of 260 characters.
      on_disk <- on_disk & !.in_renv_folder(all_files)
      # nor an archive a sample stands for that is on disk from an earlier
      # run (#864)
      on_disk <- on_disk & !sampled_out
      da_zip <- if (isTRUE(peek_zips))
        which(on_disk & .is_zip(all_files$file_name)) else integer(0)
      da_tar <- which(on_disk & .is_tar_archive(all_files$file_name))
      da_gz  <- which(on_disk & .is_single_compress(all_files$file_name))
      da <- c(da_zip, da_tar, da_gz)
      if (!length(da)) break
      if (length(da) > 0) {
        extracted <- list()
        # The per-file limit also holds for a file inside an archive (#472):
        # the download limits saw only the archive's own, compressed size, so a
        # 74 MB .gz could become a 1.2 GB copy in the cache. An inner file over
        # the limit is not unpacked, and is listed with the files too large to
        # download.
        mfs <- max_file_size %||% Inf
        max_bytes <- if (is.finite(mfs)) mfs * 1024 * 1024 else Inf
        # The files unpacked into a repository's download folder count for its
        # budget too (#699): the budget saw only the archive's packed size, and
        # osf.io/nugzb held 61 MB under a 50 MB budget. Each archive may use what
        # is left after the repository's choice of files (.repo_budget()), the
        # same choice download_repo_files() made above, so the files code_check
        # still has to download keep their room. An archive of the user's own
        # (not in a download folder) is unpacked elsewhere and not limited.
        budgets <- new.env(parent = emptyenv())
        for (i in da) {
          row1 <- all_files[i, , drop = FALSE]
          loc  <- all_files$file_location[i]
          st   <- skip_types %||% "materials"
          repo <- row1$repo_url
          bud <- NULL
          if (.in_download_folder(loc) && !is.na(repo)) {
            if (is.null(budgets[[repo]]))
              budgets[[repo]] <- .repo_budget(repo, all_files, cache = cache,
                                              max_file_size = mfs,
                                              max_download_size = max_download_size %||% Inf)
            bud <- budgets[[repo]]
          }
          left <- if (is.null(bud)) Inf else .budget_free(bud)
          # what the unpacking adds is counted in the archive's own folder,
          # as for the sampled archives above (#839)
          held <- if (!is.null(bud)) .repo_disk_bytes(.archive_dest(loc))
          rows <- if (i %in% da_zip) .expand_zip(loc, row1, skip_types = st, max_bytes = max_bytes,
                                                 max_total = left)
                  else if (i %in% da_tar) .expand_tar(loc, row1, skip_types = st, max_bytes = max_bytes,
                                                      max_total = left)
                  else .expand_compressed(loc, row1, skip_types = st, max_bytes = max_bytes,
                                          max_total = left)
          if (!is.null(bud)) bud$disk <- bud$disk + .repo_disk_bytes(.archive_dest(loc)) - held
          nb <- attr(rows, "over_budget")
          if (!is.null(nb) && nrow(nb) > 0) {
            msg <- sprintf(
              paste0("Repository %s exceeds the %s MB per-repository budget: ",
                     "unpacked the smallest files from %s up to the cap, %d file%s ",
                     "omitted. Raise `max_download_size` to include more."),
              repo, .cap_num(max_download_size), row1$file_name, nrow(nb), plural(nrow(nb)))
            .cap_report(msg)
            gated_repos <- rbind(gated_repos, data.frame(repo_url = repo, message = msg,
                                                         stringsAsFactors = FALSE))
          }
          ov <- attr(rows, "oversize")
          if (!is.null(ov) && nrow(ov) > 0)
            oversize_files <- rbind(oversize_files, data.frame(
              repo_url = row1$repo_url, file_name = ov$file_name, file_size = ov$file_size))
          uf <- attr(rows, "unpack_failed")
          if (!is.null(uf) && nrow(uf) > 0) unpack_failed <- rbind(unpack_failed, uf)
          if (nrow(rows) > 0) extracted[[length(extracted) + 1L]] <- rows
        }
        # Drop the consumed container rows (see comment above); `want` is kept
        # aligned by dropping the same positions.
        all_files <- all_files[-da, , drop = FALSE]
        want <- want[-da]
        # the zip-peek reasons follow the rows too: left as they were, the
        # manifest gave reasons to the wrong files (U99)
        zip_peek_reason <- zip_peek_reason[-da]
        sampled_out <- sampled_out[-da]
        if (length(extracted) > 0) {
          added <- dplyr::bind_rows(extracted)
          # The rows of an archive's files are copies of the archive's row: a
          # zip repo_check took from a sample (`similar_to`, #864) that is
          # downloaded after all has its files read like any other.
          if ("similar_to" %in% names(added)) added$similar_to <- NA_character_
          all_files <- dplyr::bind_rows(all_files, added)
          # Keep `want` aligned with `all_files`: inner files from accepted archives
          # are part of the mirrored data/documentation payload.
          want <- c(want, rep(TRUE, nrow(added)))
          zip_peek_reason <- c(zip_peek_reason, rep(NA_character_, nrow(added)))
          sampled_out <- c(sampled_out, rep(FALSE, nrow(added)))
        }
        # Files that do not belong in a repository (__MACOSX/, "._" files,
        # .DS_Store, .Rproj.user/, ...; see .useless_file_kind()) are left out,
        # as repo_check does for the zips it opens: a "._" copy of a .csv would
        # otherwise be read as data.
        sys <- .is_useless_file(dplyr::coalesce(all_files$file_path %||% all_files$file_name,
                                                all_files$file_name))
        if (any(sys)) {
          all_files <- all_files[!sys, , drop = FALSE]
          want <- want[!sys]
          zip_peek_reason <- zip_peek_reason[!sys]
          sampled_out <- sampled_out[!sys]
        }
      }
    }
    # Reclassify downloaded .txt files from their CONTENT. The name-based
    # classifier ran on remote file names, where a .txt is ambiguous — an E-Prime
    # export, a task log, a codebook and a prose note are indistinguishable. Now
    # that the bytes are local, txt_classify_content() can tell data from prose,
    # so trial-level data published as .txt is found instead of being filed as
    # supplemental. Only ever an UPGRADE to "data": an unrecognised .txt keeps
    # whatever the name implied, so prose is never mistaken for data. The file
    # itself is untouched — the cache is persistent by design, and classification
    # decides how a file is USED, not whether it is kept.
    # A name-based readme/codebook verdict is authoritative and is never
    # overridden: "README.txt" is a readme even if it holds a delimiter-rich
    # table, and a codebook stays a codebook (codebook_check parses it). Only the
    # ambiguous leftovers ("unknown", or documentation with doc_role
    # "supplemental") are eligible for the upgrade.
    is_txt <- grepl("[.]txt$", all_files$file_name, ignore.case = TRUE) &
      (all_files$data_type == "unknown" |
         (all_files$data_type == "documentation" &
            !is.na(all_files$doc_role) & all_files$doc_role == "supplemental")) &
      !is.na(all_files$file_location) & nzchar(all_files$file_location %||% "") &
      file.exists(all_files$file_location %||% "")
    if (any(is_txt)) {
      for (i in which(is_txt)) {
        ct <- tryCatch(txt_classify_content(all_files$file_location[i]),
                       error = function(e) NA_character_)
        if (identical(ct, "data")) {
          all_files$data_type[i]   <- "data"
          all_files$data_format[i] <- data_format("txt")
        }
      }
    }
  }

  # Every table, column and finding below is kept under `source_file`, a name
  # unique within this run: the file name, or its path where several files
  # share a name (a log.csv in every scan folder), so no same-named file is
  # silently dropped (see .data_source_keys()).
  all_files$source_file <- .data_source_keys(
    all_files$file_name, all_files$file_path,
    all_files$repo_name %||% all_files$repo_url)

  # ── 3. Select tabular data files that are available locally ──────────────────
  is_tabular_data <- all_files$data_type == "data" &
    !is.na(all_files$data_format) & all_files$data_format == "tabular"
  has_local <- !is.na(all_files$file_location) &
    nzchar(all_files$file_location) &
    file.exists(all_files$file_location %||% "")
  # A Git LFS pointer stands in for a file that was not deposited: it is not
  # read as data (a 134-byte text read as the CSV it names), and the report
  # names it (#700)
  lfs_size <- rep(NA_real_, nrow(all_files))
  lfs_size[has_local] <- .lfs_pointer_size(all_files$file_location[has_local])
  is_lfs <- !is.na(lfs_size)
  has_local <- has_local & !is_lfs
  lfs_text <- .lfs_pointer_text(
    dplyr::coalesce(all_files$file_path %||% all_files$file_name, all_files$file_name)[is_lfs], lfs_size[is_lfs])

  # Hold trial-level files (E-Prime / Inquisit / jsPsych / native Behaverse) OUT
  # of the per-file tabular extractor. These formats publish one file PER
  # PARTICIPANT per block, so treating each as its own dataset would produce
  # hundreds of fragmented "datasets" for what is one instrument. They are instead
  # normalised and MERGED per instrument into Behaverse paradata/<instrument>.json
  # by convert_psychds() (.osd_write_paradata). Detection is header-only (cheap),
  # so screening many files is fast. They are recorded for the manifest and never
  # deleted — only routed away from the tabular path.
  #
  # NOT gated on is_tabular_data: these files are read by .bh_read_file(), a
  # reader separate from data_read_head(), so "can data_read_head() parse it" is
  # the wrong question here. .iqdat has no data_read_head() branch, so
  # data_format() correctly returns "raw" for it — gating this screen on
  # is_tabular_data would mean an .iqdat downloaded via the rescue above (gate 1)
  # is then never screened here (gate 2), landing nowhere: not in the tabular
  # path, not in the Behaverse path.
  # A delimited-text file (.txt, .csv, ...) that holds JSON, such as a jsPsych
  # result saved as .txt, is no table: read as one, its single line of half a
  # megabyte was split at every comma into a one-row table of thousands of
  # columns, which every column check then went through and which was set
  # aside as not usable in the end (ResearchBox 7922: 222 such files). It is
  # neither screened nor read as a table.
  is_json_text <- has_local & .text_holds_json(all_files$file_location)
  is_trial_level <- has_local & !is_json_text &
    vapply(all_files$file_location, function(p)
      isTRUE(tryCatch(.bh_is_trial_level_file(p), error = function(e) FALSE)),
      logical(1))
  trial_level_files <- all_files$file_name[is_trial_level]
  # The functions named above (convert_psychds(), .bh_read_file()) are not in
  # the package, so a file held out here was read by nothing: a jsPsych file
  # with a column of e-mail addresses was absent from every check. Until a
  # reader for these formats exists, a trial-level file that data_read_head()
  # can read gets the checks of any other data file (DC-3). The label
  # "trial_level" is kept only for a file that is not read as a table (an
  # .iqdat): the manifest then says what it is, where it said "raw".
  all_files$data_format[is_trial_level & !is_tabular_data] <- "trial_level"

  # Many data files with the same columns that are on disk already (a folder
  # of the user's own, the files unpacked from a downloaded zip) are not all
  # read in full and described: reading and describing each of the 996
  # tables of ResearchBox 7299, some per participant and session, took 4
  # minutes. The first rows of each are read, and of 10 or more with the
  # same columns 3 are read in full (.data_similar_on_disk(),
  # R/similar-files.R).
  if (.sample_similar_on() && nrow(all_files)) {
    similar_to <- all_files$similar_to %||% rep(NA_character_, nrow(all_files))
    cand <- which(is_tabular_data & has_local & !is_json_text & is.na(similar_to))
    like <- .data_similar_on_disk(all_files, cand)
    if (any(!is.na(like))) {
      similar_to[!is.na(like)] <- like[!is.na(like)]
      all_files$similar_to <- similar_to
    }
  }

  # A file taken to be like a sampled one (`similar_to`, #864, see 2c) is not
  # read, also when it is on disk (fetched for running the code), and is not
  # counted as a file that could not be read.
  is_similar <- !is.na(all_files$similar_to %||% rep(NA_character_, nrow(all_files)))
  data_files <- all_files[is_tabular_data & has_local & !is_json_text & !is_similar, , drop = FALSE]

  n_tabular_all <- sum(is_tabular_data)
  n_no_local <- sum(is_tabular_data & !has_local & !is_lfs & !is_similar)

  # File names detected as manifests (a table-of-contents listing other repo
  # files) rather than real data; demoted to documentation (doc_role
  # "supplemental") after extraction.
  manifest_files <- character(0)
  # Sheets of notes or a codebook that a data spreadsheet holds beside its
  # data, set aside below as documentation: one row per sheet. Returned as
  # `doc_sheets`, so codebook_check reads them (#651).
  doc_sheets <- data.frame(paper_id = character(0), source_file = character(0),
                           file_location = character(0), sheet = character(0),
                           group = character(0))
  # .RData/.rda workspaces that held no reusable tabular data (only fitted
  # models / session objects, or could not be restored). Flagged as a
  # data-sharing recommendation: share the underlying data as CSV + codebook.
  workspace_files <- character(0)
  # .rds files that are R workspaces, made with save() rather than saveRDS():
  # readRDS() cannot open them (Lakens/tue_datamanager_check#5, item 3).
  rds_workspace_files <- character(0)
  # .rds and .RData files whose R object is not a data frame (#826, #843):
  # what the reader found in it (.r_object_info()), for the files whose table
  # lies inside another object, whose object needs an R package that is not
  # installed, or that hold no table. source_file -> that description.
  r_object_files <- list()
  # Files that read as a data frame but are not a usable rectangular dataset
  # (human-formatted coding worksheets: mostly free-text columns and/or almost
  # entirely empty; see .tabular_usable()). Columns are NOT extracted from these
  # and they are NOT sent to the LLM, but they stay in the file classification so
  # data_validate's spreadsheet-formatting checks still inspect them. name -> reason.
  non_tabular_files <- character(0)

  # ── 4. Extract columns + stats from each local tabular data file ─────────────
  columns_df <- NULL
  # Keep each read data frame so the report can preview the raw data without
  # re-reading. Keyed by `source_file` (the file name, or its path where
  # several files share a name).
  file_previews <- list()
  # The size in memory of the tables kept so far, in MB, and the tables kept
  # with their first rows only once they would exceed `max_previews_size` (#733)
  previews_mb <- 0
  previews_partial <- data.frame(paper_id = character(0), source_file = character(0),
                                 n_rows = integer(0), kept_rows = integer(0))
  # tables with more columns than metacheck.data_max_cols, described only in
  # outline (#908), with the names of all their columns and the number of
  # columns found by their name or values (.wide_table_keep_cols())
  outlined_tables <- data.frame(paper_id = character(0), source_file = character(0),
                                n_rows = integer(0), n_cols = integer(0),
                                found_cols = integer(0),
                                described_cols = integer(0),
                                column_types = character(0),
                                column_names = I(list()))
  # what the checks below need of these tables besides: the first rows with all
  # columns, and the names of the columns that stand for those not described
  outline_top <- list()
  outline_other <- list()
  # files whose reading was stopped before the computer ran out of memory (a
  # file that can only be read whole, see .run_memory_guarded())
  memory_stopped <- data.frame(paper_id = character(0), source_file = character(0),
                               reason = character(0))
  # files not read because the time for reading one paper's data files was
  # used up (.read_time_limit(), #839), and the seconds spent per paper
  time_stopped <- character(0)
  read_limit <- .read_time_limit()
  read_spent <- list()
  if (nrow(data_files) > 0) {
    pb_cols <- pb(nrow(data_files), ":what [:bar] :current/:total")
    pb_cols$tick(0, list(what = ""))
    on.exit(pb_cols$terminate(), add = TRUE)

    reading <- NULL
    per_file <- withCallingHandlers(lapply(seq_len(nrow(data_files)), function(i) {
      f <- data_files[i, ]
      reading <<- f
      pb_cols$tick(1, list(what = f$file_name))
      # no time left for this paper's files (#839)
      read_key <- paste0("paper:", as.character(f$paper_id %||% NA_character_)[1])
      if (is.finite(read_limit) && isTRUE((read_spent[[read_key]] %||% 0) > read_limit)) {
        time_stopped <<- c(time_stopped, f$source_file)
        return(NULL)
      }
      read_t0 <- Sys.time()
      on.exit(read_spent[[read_key]] <<- (read_spent[[read_key]] %||% 0) +
                as.numeric(difftime(Sys.time(), read_t0, units = "secs")), add = TRUE)
      # the file, all its sheets, read once (.data_read_file())
      read <- .data_read_file(f$file_location)
      df <- read$tables[[1]]
      # columns data_read_head could only read as their plain stored values,
      # because their values need an R package (see .plain_s4_columns())
      s4_conv <- attr(df, "s4_converted") %||% character(0)
      f_ext <- tolower(tools::file_ext(f$file_name))
      rds_ws <- f_ext == "rds" && .rds_is_workspace(f$file_location)
      if (rds_ws) rds_workspace_files <<- c(rds_workspace_files, f$source_file)
      # what the reader found in an R object that is not a data frame (#826):
      # kept for the file by .rds_object_table() or .read_rdata_isolated(),
      # also when the file was read in a separate process
      robj <- if (f_ext %in% c("rds", "rdata", "rda"))
        .file_facts_get(f$file_location, "r_object")
      if (!is.null(robj) && (isTRUE(robj$inside) || length(robj$missing) || is.na(robj$where)))
        r_object_files[[f$source_file]] <<- robj
      if (is.null(df) || ncol(df) == 0) {
        # An R file that yielded no table is an analysis workspace or a saved
        # model, not reusable shared data — record it for a sharing
        # recommendation; one whose object needs a package that is not
        # installed is reported as that instead (#826), and of one that could
        # not be opened (no robj) nothing is said about what it holds
        if (!is.null(robj) && !length(robj$missing))
          workspace_files <<- c(workspace_files, f$source_file)
        return(NULL)
      }

      # Skip a file manifest / table-of-contents disguised as tabular data:
      # its cells name other files in the repository (see data_is_manifest()).
      # Compare against every other file in the repo, not itself.
      other_files <- all_files$file_name[all_files$source_file != f$source_file]

      # What one table (a file, or one sheet of a spreadsheet) is, before its
      # columns are extracted.
      prepare_table <- function(df) {
        if (ncol(df) <= max_cols && data_is_manifest(df, other_files))
          return(list(manifest = TRUE))

        # Qualtrics writes TWO extra rows under the header — the full question
        # text, then a {"ImportId":...} JSON row — before any real response. Left
        # in place they make every column a character vector of prose, so a
        # rating item types as text rather than an ordinal scale. Strip them
        # before anything reads the values. Verified on a real 139-column export:
        # without this a 25-item rating battery (british_ratings_1..25) typed as
        # `ratio` with concept NA; with it, `ordinal` / `likert`.
        if (data_check_is_qualtrics(df)) df <- data_strip_qualtrics_header(df)

        # A table without rows has nothing to describe, and is not usable
        # (.tabular_usable()): it is set aside before its columns are
        # described. A file of JSON read as a table has no rows and a column
        # per field (#756: 222 jsPsych result files in one box, each 0 rows
        # by about 12,000 columns, took 6 seconds each to describe, only to
        # be set aside afterwards).
        if (nrow(df) == 0)
          return(list(manifest = FALSE, df = df, cls = list(), usable = .tabular_usable(list(), df)))

        # Of a table with a great many columns only some are described (#908).
        # They are a sample, so they are not searched for rating scales. Partly
        # they are chosen for their names or values, so whether the table is a
        # dataset is judged by other columns, spread over all of it.
        all_names <- outline <- NULL
        if (ncol(df) > max_cols) {
          all_names <- names(df)
          spread <- .wide_table_slice(df, .spread_over(seq_along(df), 200))
          usable <- .tabular_usable(Map(data_col_facets, names(spread), spread), spread)
          outline <- .wide_table_keep_cols(df, max_cols)
          outline$top <- utils::head(df, .key_table_rows)
          df <- .wide_table_slice(df, outline$keep)
        }

        # Which columns form a rating-scale block (a run of consecutive
        # same-prefix columns sharing a response range)? Computed once per table
        # here, because it needs the whole data frame — a single column cannot
        # tell a rating item from a trial counter. This is what makes a column
        # `likert` in data_col_facets() below.
        blocks <- if (is.null(all_names)) .detect_scale_blocks(df) else list()
        scale_cols <- names(df)[unlist(blocks, use.names = FALSE)]

        # Describe each column as orthogonal facets (DDI-style) instead of a single
        # col_type: how it is stored (representation), its measurement level, what
        # it measures (concept), how it functions (role), its unit and data-quality
        # state. See data_col_facets() in data_check_helpers.R.
        cls <- lapply(seq_along(df), function(j)
          data_col_facets(names(df)[j], df[[j]],
                          in_scale_block = names(df)[j] %in% scale_cols))

        # A table that read as a data frame but is not a usable rectangular
        # dataset (a human coding worksheet: mostly free text and/or almost all
        # empty) gives no columns and nothing is sent to the LLM, but the file
        # stays classified as data so data_validate's spreadsheet-formatting
        # checks still check its formatting.
        list(manifest = FALSE, df = df, cls = cls, blocks = blocks,
             usable = if (is.null(all_names)) .tabular_usable(cls, df) else usable,
             all_names = all_names, outline = outline)
      }

      first <- prepare_table(df)
      sheets <- read$sheets
      if (length(sheets) < 2) {
        # Skip a file manifest / table-of-contents (see above), or a file that
        # holds no usable table.
        if (first$manifest) {
          manifest_files <<- c(manifest_files, f$source_file)
          return(NULL)
        }
        if (!isTRUE(first$usable$usable)) {
          non_tabular_files[[f$source_file]] <<- first$usable$reason
          return(NULL)
        }
        tables <- list(first)
        table_sheets <- NA_character_
      } else {
        # Every sheet of a spreadsheet is read, not just the first (#555): other
        # sheets were not checked, described or counted, and a README on the
        # first sheet was reported as the table when it passed as one. A sheet
        # of notes or a codebook is documentation: it counts as a table only
        # when the file holds no other (#379 looked further only when the first
        # sheet failed).
        prepared <- c(list(first), lapply(read$tables[-1], function(d) {
          if (is.null(d) || ncol(d) == 0) return(list(manifest = FALSE))
          prepare_table(d)
        }))
        is_table <- vapply(prepared, function(p) isTRUE(p$usable$usable), logical(1))
        is_doc <- .sheet_is_notes(sheets) | vapply(prepared, function(p)
          !is.null(p$df) && !is.null(.find_codebook_cols(names(p$df))), logical(1))
        keep <- which(is_table & !is_doc)
        if (!length(keep)) keep <- utils::head(which(is_table), 1)
        set_aside <- setdiff(which(is_doc), keep)
        if (length(set_aside) && length(keep)) {
          doc_sheets <<- rbind(doc_sheets, data.frame(
            paper_id = as.character(f$paper_id %||% NA_character_),
            source_file = f$source_file, file_location = f$file_location,
            sheet = sheets[set_aside],
            group = as.character(f$group %||% NA_character_)))
        }
        if (!length(keep)) {
          if (first$manifest) {
            manifest_files <<- c(manifest_files, f$source_file)
          } else {
            non_tabular_files[[f$source_file]] <<-
              first$usable$reason %||% "the file has no data rows or columns"
          }
          return(NULL)
        }
        tables <- prepared[keep]
        table_sheets <- sheets[keep]
      }

      # A file with one table keeps its own name; each table of a file with
      # several is named "file [sheet]", as the codebook sheets of a spreadsheet
      # are, so columns with one name on two sheets stay apart.
      table_keys <- if (length(tables) > 1)
        paste0(f$source_file, " [", table_sheets, "]") else f$source_file

      dplyr::bind_rows(lapply(seq_along(tables), function(tb) {
      df <- tables[[tb]]$df
      cls <- tables[[tb]]$cls
      all_names <- tables[[tb]]$all_names
      # Every table kept whole stayed in memory until the module ended, so a
      # deposit of many large tables ran out of memory (#733). The columns below
      # are still described from the whole table.
      kept <- df
      df_mb <- as.numeric(utils::object.size(df)) / 1e6
      if (previews_mb + df_mb > max_previews_size && nrow(df) > 1000) {
        kept <- .head_keep_attrs(df, 1000)
        previews_partial <<- dplyr::bind_rows(previews_partial, data.frame(
          paper_id = as.character(f$paper_id %||% .pid(all_files)),
          source_file = table_keys[tb], n_rows = nrow(df), kept_rows = nrow(kept)))
        df_mb <- as.numeric(utils::object.size(kept)) / 1e6
      }
      previews_mb <<- previews_mb + df_mb
      file_previews[[table_keys[tb]]] <<- kept

      getf <- function(field) vapply(cls, function(c) {
        v <- c[[field]]; if (is.null(v) || is.na(v)) NA_character_ else v
      }, character(1))
      is_numeric <- vapply(cls, function(c) isTRUE(c$is_numeric), logical(1))

      # Qualtrics response-metadata columns get a concept tag from the export's
      # reserved names (StartDate, Duration, Finished, ...), which is a stronger
      # signal than the value-based rules for those columns.
      concept <- getf("concept")
      file_is_qualtrics <- data_check_is_qualtrics(df)
      if (file_is_qualtrics) {
        qtags <- .qualtrics_tag_cols(names(df))
        concept[!is.na(qtags)] <- qtags[!is.na(qtags)]
      }
      # Qualtrics display-order (`<Q>_DO_<...>`) columns are export-only
      # randomisation metadata with no entry in the .qsf and no analytic value.
      # Marked here (only for genuine Qualtrics exports) so codebook_check can
      # exclude them from name-matching and from the LLM instead of treating
      # each as an unlabelled column. Non-Qualtrics files are never marked.
      qualtrics_display_order <- file_is_qualtrics &
        .qualtrics_is_display_order(names(df))

      # (.table_relations() reads it too)
      for (j in seq_along(df)) cls[[j]]$personal <- .pii_column(names(df)[j], df[[j]])
      personal <- vapply(cls, function(c) c$personal, logical(1))

      stats_mat <- do.call(rbind, lapply(seq_along(df), function(j) {
        c <- cls[[j]]
        x_for_stats <- c$numeric_values
        if (is.null(x_for_stats) && isTRUE(c$ambiguous) && isTRUE(c$is_numeric))
          x_for_stats <- df[[j]]
        # A number column with one or two distinct values has statistics too
        # (the mean of a 0/1 column is the proportion of ones); an identifier
        # has none, and its values are not copied.
        identifier <- identical(c$role, "identifier")
        if (is.null(x_for_stats) && !identifier && .plain_number(df[[j]]))
          x_for_stats <- df[[j]]
        data_col_stats(x_for_stats, df[[j]], counts = !identifier && !personal[j])
      }))

      # (only the five values shown are turned into text, not the whole column)
      sample_vals <- vapply(df, function(col) {
        v <- as.character(utils::head(col[!is.na(col)], 5))
        if (length(v) == 0) "" else paste(v, collapse = " | ")
      }, character(1))
      sample_vals[personal] <- ""

      # Values data_read_head had to re-interpret as Latin-1 because their
      # bytes were not valid UTF-8 (see the "utf8_repaired" attribute): the
      # count per column, 0 when the column needed no repair. data_validate
      # turns nonzero counts into an encoding warning.
      rep_counts <- attr(df, "utf8_repaired") %||% integer(0)
      utf8_fixed <- ifelse(names(df) %in% names(rep_counts),
                           as.integer(rep_counts[names(df)]), 0L)

      if (!is.null(all_names)) {
        outline <- tables[[tb]]$outline
        outline_top[[table_keys[tb]]] <<- outline$top
        outline_other[[table_keys[tb]]] <<- names(df)[outline$other]
        outlined_tables <<- rbind(outlined_tables, data.frame(
          paper_id = as.character(f$paper_id %||% .pid(all_files)),
          source_file = table_keys[tb],
          n_rows = nrow(df), n_cols = length(all_names),
          found_cols = outline$found_n, described_cols = ncol(df),
          column_types = .wide_table_types(getf("representation"), is_numeric),
          column_names = I(list(all_names))))
      }

      data.frame(
        paper_id          = f$paper_id %||% .pid(all_files),
        repo_url          = f$repo_url,
        source_file       = table_keys[tb],
        sheet             = table_sheets[tb],
        group             = f$group %||% NA_character_,
        column_name       = names(df),
        representation    = getf("representation"),
        measurement_level = getf("measurement_level"),
        concept           = concept,
        role              = getf("role"),
        unit              = getf("unit"),
        quality           = getf("quality"),
        parse_note        = getf("parse_note"),
        ambiguous         = vapply(cls, function(c) isTRUE(c$ambiguous), logical(1)),
        free_text         = vapply(cls, function(c) isTRUE(c$free_text), logical(1)),
        is_numeric        = is_numeric,
        personal          = personal,
        is_qualtrics      = file_is_qualtrics,
        qualtrics_display_order = qualtrics_display_order,
        sample_values     = sample_vals,
        utf8_repaired     = utf8_fixed,
        needs_package     = ifelse(names(df) %in% names(s4_conv),
                                   unname(s4_conv[names(df)]), ""),
        stats_mat,
        # what the columns say about each other: codes that pair with a text
        # column, scores of item blocks, and the unit of the table
        .table_relations(df, cls, stats_mat, tables[[tb]]$blocks %||% list(),
                         all_names = all_names)
      )
      }))
    }), metacheck_out_of_memory = function(w) {
      if (!reading$source_file %in% memory_stopped$source_file)
        memory_stopped <<- rbind(memory_stopped, data.frame(
          paper_id = as.character(reading$paper_id %||% NA_character_),
          source_file = reading$source_file, reason = conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
    n_files_read <- sum(lengths(per_file) > 0)
    columns_df <- dplyr::bind_rows(Filter(Negate(is.null), per_file))

    # Header signature per source file: the sorted set of its column names. Files
    # that share a signature have the same schema (e.g. pp1.csv … pp30.csv), so a
    # column's LLM-derived concept/level is identical across them and need be
    # classified only once. A file with a different header (one_summary.csv) gets
    # its own signature and is classified on its own. Broadcasting per signature
    # collapses the repeated LLM questions in same-schema repositories.
    if (!is.null(columns_df) && nrow(columns_df) > 0) {
      sig_by_file <- vapply(
        split(columns_df$column_name, columns_df$source_file),
        function(cols) paste(sort(unique(cols)), collapse = "\r"),
        character(1))
      columns_df$header_sig <- unname(sig_by_file[columns_df$source_file])
    }

    # Demote any detected manifests to documentation (doc_role "supplemental")
    # and refresh the tabular flags/counts so they are reported as
    # documentation, not data.
    if (length(manifest_files) > 0) {
      mrows <- all_files$source_file %in% manifest_files
      all_files$data_type[mrows]   <- "documentation"
      all_files$doc_role[mrows]    <- "supplemental"
      all_files$data_format[mrows] <- NA_character_
      is_tabular_data <- all_files$data_type == "data" &
        !is.na(all_files$data_format) & all_files$data_format == "tabular"
      n_tabular_all <- sum(is_tabular_data)
      # (not a Git LFS pointer, which has its own line in the summary)
      n_no_local    <- sum(is_tabular_data & !has_local & !is_lfs & !is_similar)
    }

    # LLM tier (rules-first, LLM fills gaps): for columns whose *concept* the
    # rules left NA, ask the model what the column measures. Concepts under
    # cryptic names (q3 = a reaction time) are exactly what the rules cannot get.
    # The LLM also gives a measurement level, used only to fill an NA level.
    # BLOCKED: this LLM classification does not add enough to run it
    # currently, see .data_llm_classify() (#893).
    if (!is.null(columns_df) && nrow(columns_df) > 0 && .data_llm_classify()) {
      # Header-signature dedup: classify only the FIRST file of each schema
      # group (the representative) and broadcast its concept/level to the
      # identical-header files afterwards. In a repo of pp1.csv … pp30.csv this
      # turns 30 repeated LLM questions per ambiguous column into one.
      rep_file <- if ("header_sig" %in% names(columns_df)) {
        first_file <- tapply(columns_df$source_file, columns_df$header_sig,
                             function(x) x[[1]])
        columns_df$source_file == first_file[columns_df$header_sig]
      } else rep(TRUE, nrow(columns_df))

      gap_idx <- which((is.na(columns_df$concept) |
                          columns_df$ambiguous %in% TRUE) & rep_file)
      if (length(gap_idx) > 0) {
        col_text <- vapply(gap_idx, function(i) sprintf(
          "column_name: %s\nsample_values: %s\nis_numeric: %s",
          columns_df$column_name[[i]] %||% "",
          columns_df$sample_values[[i]] %||% "",
          ifelse(isTRUE(columns_df$is_numeric[[i]]), "TRUE", "FALSE")),
          character(1))

        # Concept classification.
        concept_levels <- c("reaction_time", "accuracy", "age", "gender",
                            "race", "likert", "condition", "id", "date",
                            "timestamp", "measure", "other")
        concept_prompt <- paste(
          "Each line describes one column of a psychology dataset. Say what the",
          "column MEASURES (its concept), independent of how it is stored. Use",
          "exactly one of:",
          paste(concept_levels, collapse = ", "), ".",
          "'likert' = a rating-scale item; 'measure' = a substantive numeric",
          "measurement with no more specific concept; 'other' when unsure.",
          "Return one {index, value} per numbered line, echoing its index."
        )
        pred_concept <- .llm_classify_batched(
          col_text, concept_prompt, value_desc = "Best single concept",
          valid = concept_levels, model = model, params = params,
          phase = "Classifying column concepts")
        if (is.na(llm_model_used))
          llm_model_used <- attr(pred_concept, "llm_model") %||% NA_character_
        un_cols <- gap_idx[attr(pred_concept, "llm_unanswered")]
        llm_col_unanswered <- as.character(
          (columns_df$paper_id %||% rep(NA_character_, nrow(columns_df)))[un_cols])
        # 'measure'/'other' are non-informative concepts → leave NA.
        fill <- !is.na(pred_concept) & !pred_concept %in% c("measure", "other") &
          is.na(columns_df$concept[gap_idx])
        if (any(fill)) {
          columns_df$concept[gap_idx[fill]] <- pred_concept[fill]
          llm_col_updates <- sum(fill)
        }

        # NOTE: measurement level is NOT sent to the LLM. It used to be, for
        # every column flagged `ambiguous` with no level — 935 of 3176 columns
        # (29%) on a 120-file sample, the largest LLM pass in this module. Two
        # reasons it went:
        #
        #   * `ambiguous` does not mean "numeric but unclear level", so the
        #     prompt ("give the measurement level of each NUMERIC column") was
        #     being handed columns like `object_label` (Wine, Hammock,
        #     Binoculars), `event` (onload, subject, mouse) and `ll_amt` (the
        #     literal string "NULL") — none of which parse as numbers at all.
        #   * Its only consumer is convert_psychds(), which writes
        #     `metacheck:measurementLevel` — a metacheck namespace EXTENSION,
        #     not a Psych-DS field — guarded by `if (!is.na(lvl))`. An unknown
        #     level simply omits the property. No check reads it, no report
        #     shows it, no validator requires it.
        #
        # The rules set a level for the columns where one is actually
        # determinable (see .coltype_to_facets() and the concept-implied and
        # non-numeric rules in data_col_facets()); the rest stay NA, which the
        # converter already handles.

        # Broadcast the representative's concept (LLM-filled) and level
        # (rule-derived) to the other
        # files that share its header signature. Match on (header_sig,
        # column_name); a column keeps its own value when the rules already set
        # it (only NA cells are filled), so a file whose rules resolved a column
        # differently is never overwritten.
        if ("header_sig" %in% names(columns_df) && any(!rep_file)) {
          key <- paste(columns_df$header_sig, columns_df$column_name, sep = "\r")
          rep_key <- key[rep_file]
          for (facet in c("concept", "measurement_level")) {
            rep_val  <- columns_df[[facet]][rep_file]
            donor    <- rep_val[match(key, rep_key)]  # value from the rep file
            fill_row <- !rep_file & is.na(columns_df[[facet]]) & !is.na(donor)
            if (any(fill_row))
              columns_df[[facet]][fill_row] <- donor[fill_row]
          }
        }
      }
    }

    # Rules-only fallbacks for facets the rules could not resolve. Missing
    # representation → decide from is_numeric. The shape of the values, and
    # the level and role that follow from it, are added by .col_shape_level():
    # a level no rule decided is "unknown" (it was "ratio" for every number,
    # which a rating, a category code and a count are not). Concept
    # legitimately stays NA (not every column has a named one).
    if (!is.null(columns_df) && nrow(columns_df) > 0) {
      rep_na <- is.na(columns_df$representation)
      columns_df$representation[rep_na & columns_df$is_numeric]  <- "numeric"
      columns_df$representation[rep_na & !columns_df$is_numeric] <- "text"
      columns_df$representation[is.na(columns_df$representation)] <- "text"
      # the order of the answers of text columns, from the table itself
      # (codes, numbers in the answers, batteries of items), before the level
      columns_df <- .col_answer_order(columns_df)
      columns_df <- .col_shape_level(columns_df)
      # The statistics of personal values tell their shape and are then left out:
      # the lowest and the highest of a column of telephone numbers are two of
      # the numbers.
      columns_df[columns_df$personal, c("mean", "sd", "se", "median", "min", "max", "range",
                                        "p25", "p75", "iqr", "skewness", "kurtosis")] <- NA_real_
      columns_df$personal <- NULL
      columns_df$free_text <- NULL
      columns_df$ambiguous <- NULL
      columns_df$is_numeric <- NULL
      columns_df$header_sig <- NULL   # internal dedup key, not part of output
    }
  }

  n_columns <- if (!is.null(columns_df)) nrow(columns_df) else 0L

  # Carry the non-tabular verdict into the file classification so downstream
  # modules can react: data_validate's spreadsheet-formatting checks still
  # inspect these for formatting but add a "not a rectangular dataset" note.
  # The column always exists (default TRUE) so consumers can rely on it.
  # non_tabular_files is source_file -> reason.
  # rep(): the table has no rows when every file was an archive that could not
  # be opened, and a single value cannot be assigned to it (#703)
  all_files$tabular_usable <- rep(TRUE, nrow(all_files))
  all_files$non_tabular_reason <- rep(NA_character_, nrow(all_files))
  if (length(non_tabular_files) > 0) {
    nt <- all_files$source_file %in% names(non_tabular_files)
    all_files$tabular_usable[nt] <- FALSE
    all_files$non_tabular_reason[nt] <-
      unlist(non_tabular_files[all_files$source_file[nt]], use.names = FALSE)
  }
  # Why a data file gave no columns, for the RO-Crate (metacheck:notRead,
  # repo_file_metadata()): its reading was stopped before the computer ran out
  # of memory (.run_memory_guarded()). The column always exists.
  all_files$not_read_reason <- rep(NA_character_, nrow(all_files))
  all_files$not_read_reason[all_files$source_file %in% memory_stopped$source_file] <-
    "reading it was stopped because the computer that ran the check had too little free memory"
  all_files$not_read_reason[all_files$source_file %in% time_stopped] <- sprintf(
    "it was not read, because the %s minutes for reading the data files of one paper were used up (options(metacheck.max_read_time))",
    .cap_num(round(read_limit / 60, 1)))
  # an R file that holds no table: one whose object needs an R package that
  # was not installed, or only models and other R objects (#843; the crate
  # otherwise lists it as if it had been read and held nothing)
  for (sf in names(r_object_files)) {
    k <- r_object_files[[sf]]
    if (!is.na(k$where)) next
    all_files$not_read_reason[all_files$source_file == sf] <- .r_object_not_read(k)
  }

  # Only the description of the files and their columns (repo_file_metadata()):
  # nothing below changes `columns_df`, `all_files`, the previews or the
  # documentation sheets, so they are returned as they are, without the
  # report, the keys search and the data validation, which read every file
  # again (the spreadsheet formatting checks parse every sheet's XML: 60% of
  # the time for a repository with one 65 MB .xlsx).
  if (isTRUE(describe_only)) {
    return(list(
      table = columns_df %||% data.frame(),
      structure = all_files,
      previews = file_previews,
      previews_partial = previews_partial,
      outlined_tables = outlined_tables,
      memory_stopped = memory_stopped,
      gated_repos = listing_gated,
      partial_repos = listing_partial,
      count_refused = count_refused,
      group_no_evidence = group_no_evidence,
      doc_sheets = doc_sheets,
      traffic_light = "na",
      report = character(0),
      summary_text = "Files and columns described only (describe_only = TRUE).",
      summary_table = data.frame(paper_id = .pid(all_files), data_file_n = get0("n_files_read", inherits = FALSE) %||% 0,
                                 column_n = n_columns)
    ))
  }

  # ── 5. Reporting ─────────────────────────────────────────────────────────────
  type_counts <- table(factor(all_files$data_type, levels = .data_check_types))

  # no files left: every file was an archive that could not be opened (#703)
  summary_files <- if (!nrow(all_files)) "We found no files to analyse." else sprintf(
    "We classified %d file%s: %s.",
    nrow(all_files), plural(nrow(all_files)),
    paste(sprintf("%d %s", type_counts[type_counts > 0],
                  names(type_counts)[type_counts > 0]), collapse = ", ")
  )

  # the files columns were read from: .RData files and unreadable files were
  # counted too ("extracted 2 columns from 3 of them") (U99); a file with
  # several sheets counts once
  n_extracted <- if (!is.null(columns_df) && "source_file" %in% names(columns_df))
    n_files_read else
    nrow(data_files) - length(manifest_files) - length(non_tabular_files)
  summary_data <- if (nrow(all_files)) sprintf(
    "We found %d tabular data file%s and extracted %d column%s from %d of them.",
    n_tabular_all, plural(n_tabular_all),
    n_columns, plural(n_columns), n_extracted
  )

  # Study grouping, when the files split into studies. Purely descriptive: how
  # many studies the files fall into and what they are called. Every file
  # except the collection-level root README/ro-crate-metadata.json resolves to
  # exactly one study — there is no "shared" bucket — so files reused across
  # studies are reported separately, via referenced_by, rather than as a count
  # of ungrouped files.
  study_grp <- if ("group" %in% names(all_files))
    all_files$group else rep(NA_character_, nrow(all_files))
  studies <- unique(study_grp[!is.na(study_grp)])
  n_root <- sum(is.na(study_grp) & !is.na(all_files$doc_role) &
                 all_files$doc_role == "readme")
  n_reused <- if ("referenced_by" %in% names(all_files))
    sum(lengths(all_files$referenced_by) > 0) else 0L
  summary_studies <- if (length(studies) > 0) {
    sprintf(
      "We grouped the files into %d study group%s (%s)%s%s.",
      length(studies), plural(length(studies)),
      paste(sort(studies), collapse = ", "),
      if (n_root > 0) sprintf(", plus %d collection-level file%s (README/ro-crate metadata)",
                              n_root, plural(n_root)) else "",
      if (n_reused > 0) sprintf(", and %d file%s reused across studies (referenced, not duplicated)",
                                n_reused, plural(n_reused)) else ""
    )
  } else character(0)

  # Files the study-group model never answered for, even after retrying in
  # smaller batches — an intermittent provider failure, not a real verdict. Say
  # so, so a silently degraded grouping cannot be mistaken for a confident one.
  summary_ungrouped <- if (length(group_unresolved) > 0) {
    sprintf(paste0("The study-group step did not get an answer for %d file%s ",
                   "(the model request failed); %s grouped by the fallback rules ",
                   "instead."),
            length(group_unresolved), plural(length(group_unresolved)),
            if (length(group_unresolved) == 1) "it was" else "they were")
  } else character(0)

  # Repositories refused by the download size caps. Each message already names
  # the parameter and the value to lift it, so we surface them verbatim.
  gate_msgs <- if (!is.null(gated_repos)) gated_repos$message else character(0)
  summary_omitted <- if (length(gate_msgs) > 0)
    paste(gate_msgs, collapse = "\n\n") else NULL

  # Tabular data files with no readable copy (download off, no URL, or fetch
  # failed). These are counted but not column-extracted.
  # Data files taken to be like a sampled one (#864, see 2c)
  sim_rows <- !is.na(all_files$similar_to %||% rep(NA_character_, nrow(all_files))) &
    all_files$data_type %in% "data" & !.is_readable_archive(all_files$file_name)
  n_similar <- sum(sim_rows)
  n_similar_groups <- length(unique(all_files$similar_to[sim_rows]))
  summary_similar <- if (n_similar > 0) sprintf(
    paste0("%d data file%s %s not read in full. %s to %s of many data files of the ",
           "same kind and similar size; we read at least 3 of each group in full, ",
           "and as the files we compared had the same columns, we took the others ",
           "to be like them."),
    n_similar, plural(n_similar), if (n_similar == 1) "was" else "were",
    if (n_similar == 1) "It belongs" else "They belong",
    if (n_similar_groups == 1) "a group" else sprintf("%d groups", n_similar_groups)
  ) else NULL
  if (n_zip_similar > 0) summary_similar <- c(summary_similar, sprintf(
    paste0("%d ZIP file%s %s not downloaded. %s to %s of many ZIP files of the same ",
           "kind and similar size; we downloaded at least 3 of each group, and as ",
           "these held the same (tables with the same columns, other files of the same ",
           "kind), we took the others to hold the same."),
    n_zip_similar, plural(n_zip_similar), if (n_zip_similar == 1) "was" else "were",
    if (n_zip_similar == 1) "It belongs" else "They belong",
    if (n_zip_similar_groups == 1) "a group" else sprintf("%d groups", n_zip_similar_groups)))
  if (n_gz_similar > 0) summary_similar <- c(summary_similar, sprintf(
    paste0("%d compressed file%s (.gz, .bz2 or .xz) %s not downloaded. %s to %s of many ",
           "compressed files of the same kind and similar size; we downloaded and ",
           "unpacked at least 3 of each group, and as these held the same (a table ",
           "with the same columns, or another file of the same kind), we took the others ",
           "to hold the same."),
    n_gz_similar, plural(n_gz_similar), if (n_gz_similar == 1) "was" else "were",
    if (n_gz_similar == 1) "It belongs" else "They belong",
    if (n_gz_similar_groups == 1) "a group" else sprintf("%d groups", n_gz_similar_groups)))

  n_outlined <- nrow(outlined_tables)
  summary_outlined <- if (n_outlined > 0) sprintf(
    "%d table%s more than %s columns and %s described only in outline: %s.",
    n_outlined, plural(n_outlined, " has", "s have"), .cap_num(max_cols),
    plural(n_outlined, "was", "were"),
    paste(outlined_tables$source_file, collapse = ", "))

  summary_nolocal <- if (n_no_local > 0) sprintf(
    paste0("%d tabular data file%s could not be read because %s not downloaded. ",
           "%s"),
    n_no_local, plural(n_no_local),
    if (n_no_local == 1) "it was" else "they were",
    if (download != "none")
      "This can happen for private repositories, failed downloads or files over the size limits (`max_file_size`, `max_download_size`); you can also pass `local_path` to point at a local copy."
    else
      "Set `download = \"data\"`, or pass `local_path` to point at a local copy, to analyse them."
  ) else NULL

  # .RData/.rda workspaces with no reusable data: a sharing recommendation.
  n_workspace <- length(unique(workspace_files))
  summary_workspace <- if (n_workspace > 0) sprintf(
    paste0("%d R workspace file%s (`.RData`/`.rda`/`.rds`) contain%s no reusable ",
           "tabular data — only fitted models or saved session objects. Opening ",
           "such files usually needs R, and often the packages that made the ",
           "objects. Share the underlying data as CSV (or a documented ",
           "`.sav`/`.dta`) with a codebook so it can be reused without R: %s."),
    n_workspace, plural(n_workspace),
    if (n_workspace == 1) "s" else "",
    paste(unique(workspace_files), collapse = ", ")
  ) else NULL

  # Files that read as a table but are not usable rectangular datasets (coding
  # worksheets: mostly free text and/or almost all empty). Columns were not
  # extracted; recommend sharing the real data as CSV + codebook. The file's
  # own reason is quoted so the author sees which signal fired.
  n_nontab <- length(non_tabular_files)
  summary_nontabular <- if (n_nontab > 0) sprintf(
    paste0("%d file%s read as a table but %s not a usable rectangular dataset ",
           "(%s). No columns were extracted. ",
           "Share the underlying data as a plain rectangular table (one header ",
           "row, one column per variable) with a codebook: %s."),
    n_nontab, plural(n_nontab),
    if (n_nontab == 1) "is" else "are",
    paste(sprintf("%s: %s", names(non_tabular_files),
                  unlist(non_tabular_files, use.names = FALSE)),
          collapse = "; "),
    paste(names(non_tabular_files), collapse = ", ")
  ) else NULL

  # Trial-level files (E-Prime / Inquisit / jsPsych / Behaverse) are named in
  # the summary: they are per-participant records of a task, which explains a
  # deposit with many small data files. They are checked like other data
  # files (DC-3); one that is not read as a table is said to be unchecked.
  n_trial_level <- length(unique(trial_level_files))
  n_trial_unread <- length(unique(all_files$file_name[is_trial_level & !is_tabular_data]))
  summary_trial_level <- if (n_trial_level > 0) paste0(sprintf(
    paste0("%d trial-level data file%s (E-Prime / Inquisit / jsPsych / Behaverse) ",
           "%s recognised. These are per-participant records of a behavioural task; ",
           "they are checked like other data files when we can read them as a table."),
    n_trial_level, plural(n_trial_level),
    if (n_trial_level == 1) "was" else "were"),
    if (n_trial_unread > 0) sprintf(
      " %d of them %s in a format we cannot read as a table, so %s not checked.",
      n_trial_unread, plural(n_trial_unread, "is", "are"),
      plural(n_trial_unread, "it was", "they were")) else ""
  ) else NULL

  report <- c(
    "This module classifies repository files and, for tabular data files available locally, extracts each column's type and summary statistics."
  )
  # files whose download failed: the checks below did not see them (#667)
  failed_text <- .download_failed_text(failed_files)
  report <- c(report, failed_text$report, not_listed$report)
  unpack_text <- .unzip_failed_text(unpack_failed)
  report <- c(report, unpack_text$report, lfs_text$report)

  # The data tree replaces the former "File Types" count table: it lists every
  # file with the same classification, so a separate per-type tally was a less
  # informative view of information already shown here.
  tree_block <- .file_tree_block(all_files, tree_naming_issues, tree_useless)
  if (!is.null(tree_block)) {
    report <- c(report, tree_block)
  }

  # Raw data preview, one tab per tabular data file.
  if (length(file_previews) > 0) {
    report <- c(
      report,
      "#### Data Files",
      data_file_tabset(file_previews)
    )
    if (nrow(previews_partial) > 0) {
      n_part <- nrow(previews_partial)
      report <- c(report, sprintf(
        "%d table%s could not be kept whole in memory, where all kept tables together may take %s MB (`max_previews_size`): %s. The columns are described from all rows, but the data-quality checks below, and later modules, saw only the first 1000 rows of %s.",
        n_part, plural(n_part), .cap_num(max_previews_size),
        paste(previews_partial$source_file, collapse = ", "),
        plural(n_part, "this table", "these tables")))
    }
    if (n_outlined > 0) {
      report <- c(report, sprintf(
        "%d table%s more than %s columns (`options(metacheck.data_max_cols = )`) and %s described only in outline. In every column we looked for personal information, by its name and its values, and for a name that points to coordinates, demographics or Qualtrics. The columns found this way are described, as far as the limit allows, and up to 100 others.",
        n_outlined, plural(n_outlined, " has", "s have"), .cap_num(max_cols),
        plural(n_outlined, "was", "were")),
        sprintf("- %s: %s columns (%s to %s), %s rows; %s column%s found this way%s; of the %d columns described, %s",
                outlined_tables$source_file,
                vapply(outlined_tables$n_cols, .cap_num, ""),
                vapply(outlined_tables$column_names, utils::head, "", 1),
                vapply(outlined_tables$column_names, utils::tail, "", 1),
                vapply(outlined_tables$n_rows, .cap_num, ""),
                vapply(outlined_tables$found_cols, .cap_num, ""),
                plural(outlined_tables$found_cols, " was", "s were"),
                ifelse(outlined_tables$found_cols > outlined_tables$described_cols,
                       sprintf(", %d of them described", outlined_tables$described_cols),
                       ifelse(outlined_tables$found_cols > 0, ", all of them described", "")),
                outlined_tables$described_cols, outlined_tables$column_types))
    }
  }
  if (length(time_stopped) > 0) {
    n_late <- length(time_stopped)
    report <- c(report, sprintf(
      "%d data file%s not read, because the %s minutes for reading the data files of one paper were used up: the columns and the data-quality checks below describe the files read before that. Raise `options(metacheck.max_read_time = )` to read more.",
      n_late, plural(n_late, " was", "s were"), .cap_num(round(read_limit / 60, 1))))
  }
  if (nrow(memory_stopped) > 0) {
    n_stop <- nrow(memory_stopped)
    report <- c(report, sprintf(
      "%d file%s could not be checked, because reading %s was stopped before the computer ran out of memory. Check %s on a computer with more memory, or share the data in smaller files (an old .xls file is read whole; the sheets of an .xlsx or .ods file are read in blocks of rows).",
      n_stop, plural(n_stop), plural(n_stop, "it", "them"), plural(n_stop, "it", "them")),
      paste0("- ", memory_stopped$source_file, ": ", memory_stopped$reason))
  }

  if (n_columns > 0) {
    # Descriptives overview, one table per source file. columns_df already
    # carries source_file, so split there.
    desc_all <- columns_df |>
      dplyr::transmute(
        .data$source_file,
        Column = .data$column_name,
        Representation = .data$representation,
        Level = dplyr::coalesce(.data$measurement_level, ""),
        Concept = dplyr::coalesce(.data$concept, ""),
        Role = dplyr::coalesce(.data$role, ""),
        Unit = dplyr::coalesce(.data$unit, ""),
        Rows = .data$n + .data$n_missing,
        `% Missing` = dplyr::if_else(
          (.data$n + .data$n_missing) > 0,
          round(100 * .data$n_missing / (.data$n + .data$n_missing), 1),
          NA_real_
        ),
        `N Unique` = .data$n_unique,
        Mean = round(.data$mean, 3),
        SD = round(.data$sd, 3),
        Min = round(.data$min, 3),
        Max = round(.data$max, 3)
      ) |>
      dplyr::arrange(dplyr::desc(.data$`% Missing`), .data$Column)

    n_missing_cols <- sum(!is.na(columns_df$n_missing) & columns_df$n_missing > 0)
    # Fully empty (all-NA) columns: no observed values at all. Flagged like
    # data_validate's spreadsheet "empty columns" check — they carry no
    # information, do not survive a meaningful analysis, and are documented
    # (but marked empty) in a Psych-DS export rather than silently dropped.
    empty_cols <- if ("quality" %in% names(columns_df))
      sum(tolower(columns_df$quality %||% "") == "empty", na.rm = TRUE) else 0L
    empty_note <- if (empty_cols > 0)
      sprintf(" %d column%s %s empty (no values in any row); store data without empty columns.",
              empty_cols, plural(empty_cols),
              if (empty_cols == 1) "is" else "are")
    else ""
    report <- c(
      report,
      sprintf(
        "#### Descriptives Overview\n\nWe found %d column%s with at least one missing value.%s",
        n_missing_cols, plural(n_missing_cols), empty_note
      ),
      desc_file_tabset(desc_all)
    )

  }

  # (no sentence while the LLM classifications are blocked, see
  # .data_llm_classify(), #893)
  if (.data_llm_classify()) {
    n_groups <- length(unique(stats::na.omit(all_files$group)))
    llm_text <- sprintf(
      "%sreviewed ambiguous cases (%d file%s, %d column%s) and assigned study groups (%d study group%s detected).",
      if (!is.na(llm_model_used)) sprintf("LLM model '%s' ", llm_model_used) else "LLM ",
      llm_file_updates, plural(llm_file_updates),
      llm_col_updates, plural(llm_col_updates),
      n_groups, plural(n_groups)
    )
    # items the model gave no usable answer for, also when asked again (#673)
    n_un_cols <- length(llm_col_unanswered)
    n_un_files <- length(llm_file_unanswered)
    if (n_un_cols + n_un_files > 0)
      llm_text <- paste(llm_text, sprintf(
        "The model gave no usable answer for %s, also when asked again in smaller batches; the rules alone classified %s.",
        paste(c(if (n_un_cols) sprintf("%d column%s", n_un_cols, plural(n_un_cols)),
                if (n_un_files) sprintf("%d file%s", n_un_files, plural(n_un_files))),
              collapse = " and "),
        if (n_un_cols + n_un_files == 1) "it" else "them"))
    report <- c(report, llm_text)
  }

  # ── 5c. Keys in the files (#607) ─────────────────────────────────────────────
  # Every file on disk is searched for a key (an API key, an access token, a
  # private key): anyone who downloads it can use the service at the authors'
  # cost. code_check's downloads are searched too, as they are kept in the same
  # place. The report shows only the beginning of a key (.key_scan_files()),
  # and module_run() removes any whole key from every module's result.
  # Of a tabular data file, only the column names and first rows of the table
  # as read (see .key_table_rows): a key the authors set for a whole survey is
  # in every response, a key a participant typed is not looked for.
  key_seen <- new.env()
  key_found <- .key_scan_repo_files(all_files, cache = cache, seen = key_seen)
  key_not_searched <- attr(key_found, "not_searched")
  attr(key_found, "not_searched") <- NULL
  key_found$row <- rep(NA_integer_, nrow(key_found))
  # (with all columns, also of a table described only in outline)
  key_tab <- .key_scan_tables(replace(file_previews, names(outline_top), outline_top), seen = key_seen)
  if (nrow(key_tab)) {
    src <- all_files$source_file %||% all_files$file_name
    at <- match(sub(" \\[[^]]*\\]$", "", key_tab$table), src)
    key_found <- rbind(key_found, data.frame(
      paper_id = all_files$paper_id[at] %||% NA_character_, repo_url = all_files$repo_url[at] %||% NA_character_,
      file = key_tab$table, line = NA_integer_, key = key_tab$key, rule = key_tab$rule,
      shown = key_tab$shown, row = key_tab$row, stringsAsFactors = FALSE))
  }
  n_key <- nrow(key_found)
  summary_keys <- NULL
  if (n_key > 0) {
    # n_key counts places; a key repeated in a file or in several files (a
    # survey's key in every response) is one key
    n_keys <- length(unique(key_found$key))
    n_key_files <- nrow(unique(key_found[c("repo_url", "file")]))
    summary_keys <- sprintf(
      "**We found %d key%s** (such as an API key or an access token) in %d file%s. Anyone who downloads %s may be able to use the service at the authors' cost.",
      n_keys, plural(n_keys), n_key_files, plural(n_key_files),
      if (n_key_files == 1) "this file" else "these files")
    # one row per key and file, with the lines it is on
    by_file <- split(key_found, list(key_found$key, ifelse(is.na(key_found$repo_url), "", key_found$repo_url),
                                     key_found$file), drop = TRUE)
    key_tbl <- do.call(rbind, lapply(by_file, function(g) {
      # a file's lines, or a data table's rows (0: its column names)
      where <- if (all(is.na(g$line))) {
        r <- sort(unique(g$row))
        ifelse(r == 0, "column names", paste("row", r))
      } else paste("line", sort(unique(g$line)))
      data.frame(File = g$file[[1]],
                 Where = paste0(paste(utils::head(where, 5), collapse = ", "), if (length(where) > 5) ", ..." else ""),
                 Key = g$key[[1]], `Type of key` = g$rule[[1]], Beginning = g$shown[[1]],
                 check.names = FALSE)
    }))
    key_tbl <- key_tbl[order(key_tbl$Key, key_tbl$File), , drop = FALSE]
    rownames(key_tbl) <- NULL
    report <- append(report, c(
      "#### Keys in the repository",
      summary_keys,
      scroll_table(key_tbl),
      paste("Revoke each key with its provider and make a new one, then remove it from the files.",
            "Deleting the file or the line does not remove the key: GitHub keeps every earlier",
            "version of a repository, and the OSF keeps earlier versions of a file.",
            "Metacheck shows only the beginning of each key, and does not test whether it still works."),
      if (nrow(key_not_searched)) sprintf(
        "%d file%s over %d MB %s not searched for keys.", nrow(key_not_searched),
        plural(nrow(key_not_searched)), round(.key_max_bytes / 1024^2),
        plural(nrow(key_not_searched), "was", "were"))
    ), after = 1)
  }

  # ── 6. traffic light + summary table ─────────────────────────────────────────
  tl <- if (n_tabular_all == 0) "na"
        else if (n_no_local > 0) "yellow"
        else "green"
  # a key in the files is worse than anything about the data
  if (n_key > 0) tl <- "red"

  # per-paper representation counts (wide). Representation is the primary
  # structural facet; concept/level are reported in the descriptives table.
  coltype_wide <- if (n_columns > 0) {
    columns_df |>
      dplyr::count(paper_id, representation) |>
      tidyr::pivot_wider(names_from = representation, values_from = n,
                         names_prefix = "col_", values_fill = 0)
  } else {
    data.frame(paper_id = .pid(all_files))
  }

  empty_col_n <- if (n_columns > 0 && "quality" %in% names(columns_df))
    sum(tolower(columns_df$quality %||% "") == "empty", na.rm = TRUE) else 0L

  # summary_table is one row per paper, but n_tabular_all/n_columns/empty_col_n
  # above are corpus-wide totals (used elsewhere for the single narrative
  # report/traffic_light of this module call) -- re-aggregate per paper_id
  # here so a multi-paper run doesn't tag every paper with the same combined
  # total, or (worse) collapse to a single row via .pid(all_files), which
  # always returns just the first paper's id on a paperlist.
  data_file_n_by_paper <- if (nrow(all_files) > 0) {
    all_files |>
      dplyr::mutate(.__is_tab = is_tabular_data) |>
      dplyr::summarise(data_file_n = sum(.__is_tab), .by = paper_id)
  } else {
    data.frame(paper_id = character(0), data_file_n = integer(0))
  }
  column_n_by_paper <- if (n_columns > 0) {
    columns_df |> dplyr::summarise(column_n = dplyr::n(), .by = paper_id)
  } else {
    data.frame(paper_id = character(0), column_n = integer(0))
  }
  empty_col_n_by_paper <- if (n_columns > 0 && "quality" %in% names(columns_df)) {
    columns_df |>
      dplyr::summarise(
        empty_col_n = sum(tolower(quality %||% "") == "empty", na.rm = TRUE),
        .by = paper_id
      )
  } else {
    data.frame(paper_id = character(0), empty_col_n = integer(0))
  }

  summary_table <- data.frame(paper_id = unique(all_files$paper_id) %empty_or% .pids_all(all_files)) |>
    dplyr::left_join(data_file_n_by_paper, by = "paper_id") |>
    dplyr::left_join(column_n_by_paper, by = "paper_id") |>
    dplyr::left_join(empty_col_n_by_paper, by = "paper_id") |>
    dplyr::left_join(coltype_wide, by = "paper_id")
  summary_table$data_file_n[is.na(summary_table$data_file_n)] <- 0L
  summary_table$column_n[is.na(summary_table$column_n)] <- 0L
  summary_table$empty_col_n[is.na(summary_table$empty_col_n)] <- 0L
  # distinct keys per paper (a key in several places counts once)
  key_pairs <- unique(key_found[c("paper_id", "key")])
  key_n_by_paper <- table(factor(key_pairs$paper_id, levels = summary_table$paper_id))
  summary_table$key_n <- as.integer(key_n_by_paper[summary_table$paper_id])
  summary_table$key_n[is.na(summary_table$key_n)] <- 0L
  # one paper whose id is unknown (local files only) has all the keys found
  if (nrow(summary_table) == 1) summary_table$key_n <- length(unique(key_found$key))
  # files whose download failed, per paper (#667)
  ff <- if (is.data.frame(failed_files) && nrow(failed_files))
    failed_files[!duplicated(paste(failed_files$repo_url, failed_files$file_name)), , drop = FALSE] else NULL
  summary_table$files_failed <- if (is.null(ff)) 0L else if (nrow(summary_table) == 1) nrow(ff) else
    vapply(summary_table$paper_id, \(id) sum(ff$paper_id %in% id), integer(1), USE.NAMES = FALSE)
  # columns and files the model gave no usable answer for, per paper (#673);
  # NA when the model was not used, so a run without it does not read as one
  # without failures
  # (always NA while the LLM classifications are blocked, see
  # .data_llm_classify(), #893)
  count_by_paper <- function(pids) if (!.data_llm_classify()) NA_integer_ else
    if (nrow(summary_table) == 1) length(pids) else
    vapply(summary_table$paper_id, \(id) sum(pids %in% id), integer(1), USE.NAMES = FALSE)
  summary_table$llm_cols_unanswered <- count_by_paper(llm_col_unanswered)
  summary_table$llm_files_unanswered <- count_by_paper(llm_file_unanswered)

  # Keep summary_text report_type()-independent (D128): brief reports drop the
  # non-actionable study-group and fallback sentences at render time via
  # .report_brief_summary_text().
  summary_text <- c(failed_text$summary, not_listed$summary, unpack_text$summary, lfs_text$summary,
                    summary_keys, summary_files,
                     summary_data, summary_similar, summary_outlined, summary_studies,
                     summary_ungrouped, summary_nolocal, summary_omitted,
                     summary_workspace, summary_nontabular, summary_trial_level) |>
    paste("\n- ", x = _, collapse = "")

  # ── 6b. Optional file manifest ───────────────────────────────────────────────
  # Persist the full file list (URLs, sizes, types) with the download outcome per
  # file, so a corpus can be audited (what exists vs what was fetched) and a data
  # archive rebuilt without re-querying every repository.
  manifest_path <- NULL
  if (!is.null(manifest)) {
    manifest_path <- .data_check_write_manifest(
      manifest, all_files, want, gated_repos,
      paper_id = .pid(all_files), download = download,
      max_file_size = max_file_size, max_download_size = max_download_size,
      skip_types = skip_types,
      oversize = oversize_files, failed = failed_files,
      zip_peek = zip_peek_reason, model = model)
  }


  # ══ DATA VALIDATION ══════════════════════════════════════════════════════════
  # Everything below was the `data_validate` module. It is here rather than in a
  # separate module because it never opened a file of its own: it worked entirely
  # on the `previews` this function had already read, so the split was a module
  # boundary with no work behind it. `columns_df`, `previews` and `structure_df`
  # are the same objects the separate module used to re-fetch via
  # get_prev_outputs("data_check", ...).
  previews     <- file_previews
  structure_df <- all_files
  # Codebook output, used ONLY for cosmetic enrichment below: a documented
  # column label in the findings table, and a named scale ("PANAS" rather than
  # the bare variable prefix) on a careless-responding block. Both fall back
  # cleanly when it is absent.
  #
  # It is normally absent. codebook_check reads THIS module's output, so in the
  # pipeline order (repo_check -> data_check -> codebook_check) this fetch
  # returns NULL and the fallbacks are what run. Nothing here depends on it,
  # which is why that is acceptable — but no CHECK may be built on it. The
  # out-of-range check that used to be here was: it silently ran against an
  # inferred range instead of the documented one, so it has moved to
  # codebook_check, where the codebook is actually available.
  labels_df <- get_prev_outputs("codebook_check", "table")

  # ── 1b. Spreadsheet formatting checks (.xlsx/.xls/.ods/.fods) ──────────────
  # Runs on the RAW workbook file via structure_df$file_location, independently
  # of whether data_check could extract a clean `preview` from it: a merged
  # banner cell or an offset header is often exactly why extraction failed, so
  # this must not depend on previews existing. See .dv_spreadsheet_findings()
  # below (ported from the former spreadsheet_check module) for what each check
  # covers (colour coding, merged cells, empty rows/columns, offset header,
  # non-rectangular data, un-inspectable legacy .xls).
  spreadsheet_result <- .dv_spreadsheet_findings(structure_df)
  spreadsheet_findings_df <- spreadsheet_result$findings
  n_spreadsheet_files <- spreadsheet_result$n_files
  # ── 1c. Space-separated .csv files ─────────────────────────────────────────
  # File-level, like the spreadsheet findings above, and run on the raw file
  # for the same reason: such a file reads as one column of text, so it never
  # yields a usable preview to check (see .dv_space_csv_findings() below).
  space_csv_findings_df <- .dv_space_csv_findings(structure_df)
  rds_ws_findings_df <- .dv_rds_workspace_findings(rds_workspace_files)
  r_object_findings_df <- .dv_r_object_findings(r_object_files)

  # Per-paper spreadsheet counts, for both the early return (empty(), below)
  # and the main return's dv_summary_table.
  spreadsheet_file_to_paper <- if (!is.null(structure_df) && nrow(structure_df) > 0) {
    stats::setNames(structure_df$paper_id, structure_df$source_file %||% structure_df$file_name)
  } else {
    character(0)
  }

  # spreadsheet_result$n_files counts XLSX/XLS/ODS/FODS files examined (whether
  # or not any of them triggered a finding); recompute that same per-file count
  # grouped by paper_id from structure_df directly, rather than from
  # spreadsheet_findings_df (which only has rows for files that actually raised
  # a finding, and would undercount clean spreadsheets).
  n_spreadsheet_files_by_paper <- {
    xl_rows <- if (!is.null(structure_df) && nrow(structure_df) > 0) {
      structure_df[
        tolower(tools::file_ext(structure_df$file_name)) %in% .dv_spreadsheet_exts &
          !is.na(structure_df$file_location) &
          nzchar(structure_df$file_location) &
          file.exists(structure_df$file_location %||% ""),
        , drop = FALSE]
    } else {
      structure_df[0, , drop = FALSE]
    }
    if (!is.null(xl_rows) && nrow(xl_rows) > 0) {
      xl_rows |> dplyr::summarise(spreadsheet_file_n = dplyr::n(), .by = paper_id)
    } else {
      data.frame(paper_id = character(0), spreadsheet_file_n = integer(0))
    }
  }
  n_flagged_files_spreadsheet_by_paper <- if (nrow(spreadsheet_findings_df) > 0) {
    data.frame(
      paper_id = unname(spreadsheet_file_to_paper[spreadsheet_findings_df$source_file]),
      source_file = spreadsheet_findings_df$source_file
    ) |>
      dplyr::summarise(spreadsheet_flagged_file_n = length(unique(source_file)),
                       .by = paper_id)
  } else {
    data.frame(paper_id = character(0), spreadsheet_flagged_file_n = integer(0))
  }

  # The early return for a repository with no readable tabular data (all
  # code/PDFs/images, or every data file unreadable or not a usable table).
  # It skips the data-quality checks, but returns the same shape as the main
  # return below: the file classification's own summary sentences, report and
  # traffic light (computed above, whether or not any file could be read),
  # combined with the file-level findings (spreadsheet formatting,
  # space-separated .csv). It once returned only the findings -- as `table`,
  # where codebook_check and psychds_check expect the column table -- so such
  # a paper's whole data_check summary and report were lost.
  empty <- function(text) {
    file_findings_df <- dplyr::bind_rows(spreadsheet_findings_df, space_csv_findings_df,
                                         rds_ws_findings_df, r_object_findings_df)
    if (nrow(spreadsheet_findings_df) > 0)
      text <- paste(text, .dv_spreadsheet_summary_text(spreadsheet_findings_df,
                                                       n_spreadsheet_files))
    if (nrow(space_csv_findings_df) > 0)
      text <- paste(text, .dv_space_csv_summary_text(space_csv_findings_df))
    if (nrow(rds_ws_findings_df) > 0)
      text <- paste(text, .dv_rds_workspace_summary_text(rds_ws_findings_df))
    if (nrow(r_object_findings_df) > 0)
      text <- paste(text, .dv_r_object_summary_text(r_object_findings_df))
    dv_report <- c(
      if (nrow(spreadsheet_findings_df) > 0)
        .dv_spreadsheet_report(spreadsheet_findings_df, n_spreadsheet_files),
      if (nrow(space_csv_findings_df) > 0)
        c("#### Space-separated .csv files",
          .dv_space_csv_summary_text(space_csv_findings_df)),
      if (nrow(r_object_findings_df) > 0)
        c("#### R files that are not tables",
          .dv_r_object_summary_text(r_object_findings_df)))
    # Same "worst of the two halves" rule as the main return's light.
    rank <- c(na = 0L, green = 1L, yellow = 2L, red = 3L)
    # Yellow also when tabular data files were found but none could be read:
    # not one column was checked, so green (the light for having found and
    # fetched the files) would read as "the data passed" (#480). With no data
    # files at all there is nothing to check, and the light stays as it is.
    dv_tl <- if (nrow(file_findings_df) > 0 || n_tabular_all > 0) "yellow" else "na"
    both <- c(tl, dv_tl)
    both <- both[both %in% names(rank)]
    empty_tl <- if (!length(both)) "na" else
      names(rank)[which(rank == max(rank[both]))[1]]
    # at least yellow when a repository was listed only in part or not at all:
    # files went unchecked, so neither "no issues" nor "nothing to check" holds
    # (#681); also when an archive, or files in one, could not be unpacked (#703), or a file is a Git LFS pointer (#700)
    if ((!is.null(not_listed$summary) || !is.null(unpack_text$summary) ||
       !is.null(lfs_text$summary)) &&
        empty_tl %in% c("na", "green")) empty_tl <- "yellow"
    dv_summary_table <- summary_table["paper_id"] |>
      dplyr::left_join(n_spreadsheet_files_by_paper, by = "paper_id") |>
      dplyr::left_join(n_flagged_files_spreadsheet_by_paper, by = "paper_id")
    dv_summary_table$flagged_n <- 0L
    for (col in c("spreadsheet_file_n", "spreadsheet_flagged_file_n"))
      dv_summary_table[[col]][is.na(dv_summary_table[[col]])] <- 0L
    list(
      table = columns_df %||% data.frame(),
      findings = file_findings_df,
      summary_table = merge(summary_table, dv_summary_table, by = "paper_id",
                            all = TRUE, sort = FALSE),
      na_replace = c(data_file_n = 0, column_n = 0, empty_col_n = 0,
                     flagged_n = 0, spreadsheet_file_n = 0,
                     spreadsheet_flagged_file_n = 0, key_n = 0),
      traffic_light = empty_tl,
      report = c(report, dv_report),
      summary_text = paste(summary_text, text),
      keys = key_found,
      doc_sheets = doc_sheets,
      structure = all_files,
      previews = file_previews,
      previews_partial = previews_partial,
      outlined_tables = outlined_tables,
      memory_stopped = memory_stopped,
      gated_repos = listing_gated,
      partial_repos = listing_partial,
      count_refused = count_refused,
      download_failed = failed_files,
      download_oversize = oversize_files,
      manifest_path = manifest_path,
      group_no_evidence = group_no_evidence
    )
  }

  if (is.null(previews) || length(previews) == 0)
    return(empty("We found no readable tabular data files to validate."))

  # Label lookup (source_file + column_name → documented label).
  label_of <- function(file, col) {
    if (is.null(labels_df) || !all(c("source_file", "column_name", "label")
                                   %in% names(labels_df))) return(NA_character_)
    hit <- labels_df$source_file == file & labels_df$column_name == col &
      labels_df$label_status %in% c("labelled", "llm")
    if (any(hit)) labels_df$label[which(hit)[1]] else NA_character_
  }

  # The rows of `columns_df` that describe the columns of one table, in the
  # order of that table's columns. They are looked up once for a table and
  # then used by position, so that two columns with one name each get their
  # own row (by name, the second column got the row of the first).
  cols_of_table <- function(file, df) {
    if (is.null(columns_df)) return(NULL)
    rows <- columns_df[columns_df$source_file == file, , drop = FALSE]
    if (identical(as.character(rows$column_name), names(df))) return(rows)
    # not one row per column in the same order: the first row of each name
    rows[match(names(df), rows$column_name), , drop = FALSE]
  }

  # ── 2. Run checks per column ─────────────────────────────────────────────────
  findings <- list()
  plot_specs    <- list()   # per numeric column: values + bounds for the distribution facet
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) == 0) next
    # Names that become identical once special characters are sanitized away
    # (computed per file: collisions are between sibling columns, also those
    # of a table described only in outline that are not in df).
    outlined <- match(file, outlined_tables$source_file)
    all_names <- if (is.na(outlined)) names(df) else outlined_tables$column_names[[outlined]]
    coll <- data_check_colname_collisions(all_names)
    # The words in these names that can make a column the partner of a latitude
    # or longitude: once per table, as splitting all names again for each of
    # 1,000 coordinates took most of a minute.
    geo_words <- intersect(.pii_split_name(paste(all_names, collapse = " ")), .pii_name_tokens)
    file_cols <- cols_of_table(file, df)
    # by position: df[[name]] is the first column of that name, so the second
    # of two columns with one name was never checked
    for (j in seq_along(df)) {
      col <- names(df)[j]
      x <- df[[j]]
      # the distinct values of a text column, counted once for the checks
      # below that work on them
      xt <- .text_precount(x)
      lbl <- label_of(file, col)
      col_finds <- list()

      if (is.numeric(x)) {
        # Normalize numeric vectors to base doubles so integer64 columns from
        # fread/readxl do not cause type conflicts in downstream bind_rows().
        x_num <- suppressWarnings(as.numeric(x))
        # MOVED to codebook_check: "values outside the valid range" is a
        # codebook-vs-data comparison ("the codebook says 1-5, but the column
        # contains a 6"), so it belongs where the codebook is read.
        #
        # It used to run here against codebook ground truth fetched with
        # get_prev_outputs("codebook_check", "table") — but codebook_check reads
        # data_check's own output, so in the normal pipeline order that fetch
        # always returned NULL and the ground truth was never available. What
        # actually ran was the INFERRED-scale fallback, which guesses a column's
        # range from its own values. Measured over 1286 real numeric columns
        # that fallback fired once, so little is lost by removing it — and what
        # remains in codebook_check is a check that can state its evidence:
        # a documented range, and the values that violate it.
        # DISABLED: the distribution figure used to carry dashed Tukey fence
        # lines as visual context. They are not drawn, because a fence line
        # implies the values beyond it are suspect, and on most real numeric
        # columns that implication is wrong.
        #
        # Measured over 1276 numeric columns from 120 cached repositories: the
        # fence puts 25.7% of columns outside it somewhere, and 144 columns have
        # more than 5% of their values beyond it (up to 25%). Median absolute
        # skewness is 1.44 among those columns versus 0.08 among the rest — the
        # fence tracks SKEW, not anomalies. The recurring cases are reaction
        # times (`rt`, `startRT`, `resp_*.rt`, `time`), which are lognormal so
        # the long right tail is the expected shape; identifiers (`ID#`: 157
        # distinct values, 37 beyond the fence), which are not measurements at
        # all; and MCMC posterior draws, where the tails are the result.
        #
        # data_check_outliers() is correct Tukey and is KEPT as an exported
        # function; nothing in data_check calls it any more (the careless-
        # responding screen flags only exact straightlining, see
        # .dv_careless_block()). What does not work is applying it blind to any
        # numeric column. Restore only with a gate on `role`/`concept` (never
        # for role == "identifier"; log-transform or skip concept ==
        # "reaction_time").
        #
        # Out-of-range values on a bounded rating scale are checked by
        # codebook_check, against the range the codebook documents
        # (data_check_scale_values()); data_check no longer checks them.
        # o <- data_check_outliers(x_num, k = outlier_k)
        v <- x_num[!is.na(x_num) & !is.nan(x_num)]
        if (length(v) >= 4 && length(unique(v)) > 1) {
          plot_specs[[length(plot_specs) + 1L]] <- list(
            file = file, col = col, values = utils::head(v, 5000),
            lower = NA_real_, upper = NA_real_)
        }
      } else {
        # A mostly-numeric column stored as text is really a contaminated
        # numeric column, not a genuine categorical — so if that fires, skip
        # the case check, which would treat every distinct number as a
        # spurious "level".
        nt <- data_check_numeric_in_text(xt)
        if (nt$problem) {
          col_finds[["Numeric as text"]] <- nt$message
        } else {
          cc <- data_check_case_issues(xt)
          if (cc$problem) col_finds[["Case issues"]] <- cc$message
        }
        ws <- data_check_whitespace(xt)
        if (ws$problem) col_finds[["Whitespace"]] <- ws$message
      }
      # An all-missing column (a variable that never recorded anything) is
      # always flagged — that is unambiguous.
      #
      # CONSTANT columns are DISABLED. Measured over 3112 real columns from 120
      # cached repositories, data_check_constant() fired on 20.1% (487 exactly
      # constant, 138 near-constant), and the flags are dominated by columns
      # that are constant BY DESIGN:
      #
      #   * per-participant trial files — one file per person, one row per
      #     trial, so `subject_ID`, `Age`, `Gender`, `Nationality` are constant
      #     because they describe the one participant the file is about. This
      #     is the largest group: 36 of 120 files had more than 30% of their
      #     columns flagged, the worst 81 of 133. Flagging `Age` in a file that
      #     is definitionally one person's data is simply wrong.
      #   * run machinery — `test_loop.thisRepN`, `resp_loop.ran`, `expName`,
      #     `task_version`, `key_press`, `success`.
      #   * placeholders — `undefined`, `NULL`, `Anonymized`.
      #
      # Only the third group is arguably worth reporting (a column that is
      # entirely "undefined" carries no data), and the tiering below could not
      # separate it: whether a constant column is a problem depends on the
      # FILE (is it one participant's trials?), not on the column. data_check
      # already knows that — it marks such files `data_format = "trial_level"`
      # — so a future version could skip those and keep the check elsewhere,
      # or report only placeholder-valued columns.
      #
      # data_check_constant() itself is correct and is KEPT as an exported
      # function.
      emp <- data_check_empty(xt)
      if (emp$problem) {
        col_finds[["Empty column"]] <- emp$message
      }
      # cst <- data_check_constant(x)
      # if (cst$problem) {
      #   if (data_check_design_name(col)) {
      #     col_finds[["Constant"]] <- paste(cst$message,
      #       "The name suggests a design/condition variable; if the study had more than one condition, the file may have been filtered before export.")
      #   } else if (!cst$near && is.numeric(x)) {
      #     col_finds[["Constant"]] <- cst$message
      #   } else if (!cst$near) {
      #     meta_const_specs[[length(meta_const_specs) + 1L]] <- data.frame(
      #       source_file = file, column = col, value = cst$values[[1]])
      #   }
      # }
      # An SPSS "Select Cases" filter variable matters whether or not it is
      # constant: constant-1 means the file is a pre-filtered subset; varying
      # means analyses likely used only the selected rows.
      fl <- data_check_spss_filter(col, x)
      if (fl$problem) col_finds[["SPSS filter variable"]] <- fl$message

      # Column-name quality: names with file-illegal characters, control
      # characters, padding, or excessive length break downstream reuse (figure
      # file names, scripts, metadata keys) and often signal a misparsed header.
      cn <- data_check_colname(col)
      if (cn$problem) col_finds[["Problematic column name"]] <- cn$message
      # by name comparison, which also finds a blank name (U56)
      coll_hit <- coll[names(coll) %in% col]
      if (length(coll_hit))
        col_finds[["Colliding column names"]] <- coll_hit[[1]]

      # Mixed / legacy encoding: values whose bytes were not valid UTF-8 at
      # read time. metacheck re-interpreted them as Latin-1 to continue, but
      # on other systems these characters silently corrupt (é becomes "Ã©" or
      # "�"), so the researcher should re-save the file as UTF-8.
      # Values that need an R package to be read: anyone without that package
      # cannot use the file, so it is a reproducibility problem
      # (Lakens/tue_datamanager_check#4, item 8a).
      # (recorded for each column when the file was read; "" when none)
      pkg_need <- file_cols$needs_package[j] %||% ""
      if (!is.na(pkg_need) && nzchar(pkg_need)) {
        col_finds[["Needs an R package"]] <- sprintf(
          "This column holds values of type %s, so the file cannot be read without that package. metacheck read the plain stored numbers to continue. Share the data in an open format such as CSV, with this column as plain numbers or text.",
          pkg_need)
      }

      # (the number of repaired values, recorded when the file was read)
      n_enc <- file_cols$utf8_repaired[j] %||% 0L
      if (!is.na(n_enc) && n_enc > 0) {
        col_finds[["Mixed encoding"]] <- sprintf(
          "%d value%s %s not valid UTF-8 (bytes from a legacy encoding such as Latin-1/Windows-1252, e.g. a mis-encoded accent or apostrophe); metacheck re-interpreted %s as Latin-1 to continue. Such characters corrupt silently when the file is opened on another system. Re-save the file with UTF-8 encoding: in Excel use 'Save As > CSV UTF-8 (Comma delimited)'; in R, write.csv(..., fileEncoding = \"UTF-8\"); in SPSS, 'Save as type: CSV' with Encoding 'UTF-8'.",
          n_enc, plural(n_enc), if (n_enc == 1) "is" else "are",
          if (n_enc == 1) "it" else "them")
      }

      # Personal / disclosure information (PII): flag columns that may hold
      # data that should not be shared openly. Reported as "review before
      # sharing" prompts, never echoing the matching value.
      pv <- data_check_pii_values(xt)
      if (pv$problem) col_finds[["Personal info (values)"]] <- pv$message
      # with the values, which confirm a word such as "phone" or "ip" (#648)
      pn <- data_check_pii_name(col, x)
      if (pn$problem) col_finds[["Personal info (column name)"]] <- pn$message
      # sibling_names lets the geo check require a partner column: a latitude is
      # only a coordinate when a longitude sits beside it, which is what tells a
      # real `lat` apart from latency or a lateralisation index.
      pg <- data_check_pii_geo(col, x, sibling_names = geo_words)
      if (pg$problem) col_finds[["Geographic coordinates"]] <- pg$message
      if (!is.numeric(x)) {
        pf <- data_check_pii_freetext(xt)
        if (pf$problem) col_finds[["Free-text (may hold PII)"]] <- pf$message
      }
      # what is wrong with the values of a personal column is said without them
      quoted <- intersect(names(col_finds), c("Numeric as text", "Case issues", "Whitespace"))
      if (length(quoted) && .pii_column(col, x))
        col_finds[quoted] <- sub(":.*", " (not shown, as they can be personal)", unlist(col_finds[quoted]))

      for (chk in names(col_finds)) {
        findings[[length(findings) + 1L]] <- data.frame(
          source_file = file, column = col,
          label = lbl, check = chk, detail = col_finds[[chk]]
        )
      }
    }
  }
  # ── 2a. Demographic columns (age / gender / race) ───────────────────────────
  # Report which files contain the demographic variables almost every study
  # collects. Prefer data_check's precomputed `concept` facet (name+value
  # agreement); fall back to computing it here from the previews so this works
  # even against an older data_check run whose table predates the facet.
  demo_specs <- list()
  demo_tagged <- !is.null(columns_df) &&
    all(c("source_file", "column_name", "concept") %in% names(columns_df))
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) == 0) next
    file_cols <- if (demo_tagged) cols_of_table(file, df)
    for (j in seq_along(df)) {
      col <- names(df)[j]
      kind <- if (demo_tagged) {
        v <- file_cols$concept[j]
        if (is.na(v) || !nzchar(v)) NA_character_ else v
      } else {
        data_check_demographic(col, df[[j]])
      }
      # The `concept` facet also carries non-demographic concepts (reaction_time,
      # likert, Qualtrics tags, ...); keep only the demographic ones here.
      if (!is.na(kind) && !kind %in% c("age", "gender", "race"))
        kind <- NA_character_
      if (!is.na(kind))
        demo_specs[[length(demo_specs) + 1L]] <- data.frame(
          source_file = file, column = col, demographic = kind)
    }
  }
  demo_df <- if (length(demo_specs) > 0) dplyr::bind_rows(demo_specs) else
    data.frame(source_file = character(0), column = character(0),
               demographic = character(0))

  # ── 2a2. Qualtrics survey metadata ──────────────────────────────────────────
  # For each file that is a Qualtrics export, summarise the things reliably
  # extractable from its response-metadata columns: how many rows are previews /
  # unfinished (and should likely be dropped), the completion-time distribution
  # (with implausibly fast responses), the data-collection window, and which
  # Qualtrics PII fields are present. Nothing here interprets the substantive
  # question columns — that is out of scope.
  qualtrics_specs <- list()
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) == 0) next
    if (!data_check_is_qualtrics(df)) next
    s <- .dv_qualtrics_summary(df)
    if (!is.null(s)) {
      s$source_file <- file
      qualtrics_specs[[length(qualtrics_specs) + 1L]] <- s
    }
  }

  # ── 2b. Careless responding (survey data only) ──────────────────────────────
  # For files that contain a block of Likert-type items AND an identifier column,
  # run careless-response indices (longstring + IRV) per scale block and flag the
  # respondents that look careless. Needs the `careless` package; skipped (with a
  # note) when it is not installed. Findings feed the same per-column tally as a
  # "Careless responding" check, one row per (file, flagged respondent).
  # Only with `careless = TRUE`: off by default, as it takes long on large
  # files and tells little.
  careless_specs <- list()   # per flagged respondent, for the dv_report table
  careless_note  <- NULL
  careless_avail <- requireNamespace("careless", quietly = TRUE)
  n_careless_files <- 0L
  # Files actually screened vs. passed over (too few rows/columns, no scale
  # block, or no identifier). Reported so that "nothing flagged" is not read as
  # "nothing there" — see .dv_careless_coverage_text().
  careless_scored  <- 0L
  careless_skipped <- 0L
  for (file in if (isTRUE(careless)) names(previews) else character(0)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) < .dv_careless_min_items ||
        nrow(df) < .dv_careless_min_rows ||
        file %in% outlined_tables$source_file) {
      careless_skipped <- careless_skipped + 1L; next
    }
    # Only blocks of at least .dv_careless_min_items items can flag anyone
    # (the straightlining floor is that many items -- see .dv_careless_block()),
    # so the minimum applies to each BLOCK; a file whose blocks are all
    # shorter is not counted as screened (#480).
    blocks <- Filter(function(cols) length(cols) >= .dv_careless_min_items,
                     .detect_scale_blocks(df))
    if (length(blocks) == 0) { careless_skipped <- careless_skipped + 1L; next }

    # An identifier column: prefer data_check's `identifier` role for this
    # file; fall back to a name-pattern match; else use row numbers.
    id_col <- NULL
    if (!is.null(columns_df) &&
        all(c("source_file", "column_name", "role") %in% names(columns_df))) {
      idc <- columns_df$column_name[columns_df$source_file == file &
                                      columns_df$role %in% "identifier"]
      idc <- idc[idc %in% names(df)]
      if (length(idc) > 0) id_col <- idc[[1]]
    }
    if (is.null(id_col)) {
      # Word-boundary anchored: an unanchored "subject"/"participant" substring
      # match hit real response columns whose names happen to start with that
      # stem — "SubjectiveSES", "subjective_aware", "subject_cond",
      # "subject_parity" are Likert/condition items about a participant's
      # subjective state, not identifier columns — verified against the
      # cached corpus, same bug class as .concept_is_rt/.missing_label_re.
      hit <- grep("(?i)(^id$|\\bparticipant|\\bsubject\\b|\\brespond|_id$|\\bprolific|\\bmturk|\\bworker)",
                  names(df), perl = TRUE)
      if (length(hit) > 0) id_col <- names(df)[hit[[1]]]
    }
    has_id <- !is.null(id_col)
    if (!has_id) {               # careless findings are only actionable with an ID
      careless_skipped <- careless_skipped + 1L; next
    }
    n_careless_files <- n_careless_files + 1L
    if (!careless_avail) {       # count the opportunity, but cannot compute
      careless_skipped <- careless_skipped + 1L; next
    }
    careless_scored <- careless_scored + 1L

    ids <- as.character(df[[id_col]])
    for (cols in blocks) {
      scale  <- .scale_block_range(df[, cols, drop = FALSE])
      # Prefer a named scale identified by codebook_check (e.g. "PANAS") over the
      # bare variable-name prefix, when available for these columns.
      prefix <- .scale_name_prefix(names(df)[cols[[1]]])
      if (!is.null(labels_df) && all(c("source_file", "column_name", "scale")
                                     %in% names(labels_df))) {
        hit <- labels_df$source_file == file &
          labels_df$column_name %in% names(df)[cols] &
          !is.na(labels_df$scale) & nzchar(labels_df$scale %||% "")
        if (any(hit)) prefix <- labels_df$scale[which(hit)[1]]
      }
      res <- tryCatch(.dv_careless_block(df[, cols, drop = FALSE], ids, scale, prefix),
                      error = function(e) NULL)
      if (!is.null(res) && nrow(res) > 0) {
        res$source_file <- file
        careless_specs[[length(careless_specs) + 1L]] <- res
      }
    }
  }
  if (n_careless_files > 0 && !careless_avail)
    careless_note <- sprintf(
      "%d file%s contain%s survey data with an identifier, but careless-response checks were skipped because the `careless` package is not installed. Install it with `install.packages(\"careless\")` to screen for straightlining and other careless responding.",
      n_careless_files, plural(n_careless_files),
      plural(n_careless_files, "s", ""))   # "1 file contain" (U82)

  careless_block_df <- if (length(careless_specs) > 0) dplyr::bind_rows(careless_specs) else
    data.frame(source_file = character(0), scale = character(0),
               respondent = character(0), longstring = integer(0),
               irv = numeric(0), reason = character(0),
               n_items = integer(0), straight_cut = integer(0),
               scale_range = character(0))

  # Aggregate to ONE ROW PER RESPONDENT (the per-block table double-counts a
  # person flagged in several scale blocks). For each respondent we record how
  # many blocks flagged them out of how many they appear in, the flag reasons,
  # and whether every flag is short-scale straightlining — which on a short,
  # unidirectional scale is often normal, coherent answering rather than
  # carelessness, so those respondents should be read with caution.
  careless_df <- .dv_careless_by_respondent(careless_block_df)

  findings_df <- if (length(findings) > 0) dplyr::bind_rows(findings) else
    data.frame(source_file = character(0), column = character(0),
               label = character(0), check = character(0), detail = character(0))
  # Spreadsheet-formatting findings (file/sheet-level: colour, merges, empty
  # rows/columns, offset header, ...) join the same table. They carry
  # column = NA (the issue is not about one column), so they show up in the
  # "Potential Issues" table but are excluded from n_flagged/check_counts
  # below, which are column-level tallies.
  findings_df <- dplyr::bind_rows(findings_df, spreadsheet_findings_df,
                                  space_csv_findings_df, rds_ws_findings_df,
                                  r_object_findings_df)



  n_columns <- if (!is.null(columns_df)) nrow(columns_df) else
    sum(vapply(previews, ncol, integer(1)))
  # Column-level findings only (spreadsheet findings carry column = NA and are
  # a file/sheet-level concern, not a column one — tallied separately below).
  column_findings_df <- findings_df[!is.na(findings_df$column), , drop = FALSE]
  n_flagged <- length(unique(paste(column_findings_df$source_file,
                                   column_findings_df$column)))
  n_flagged_files_spreadsheet <- length(unique(spreadsheet_findings_df$source_file))

  # Per-paper versions of the four counts above, for dv_summary_table below.
  # Neither columns_df's per-column findings nor spreadsheet_findings_df carry
  # paper_id directly (both are keyed by source_file only), so look it up via
  # columns_df (source_file -> paper_id, one row per column) and structure_df
  # (file_name -> paper_id, one row per file) respectively -- both already
  # carry a real per-row paper_id, unlike the single scalar .pid() collapses
  # a whole paperlist down to.
  file_to_paper <- if (!is.null(columns_df) && nrow(columns_df) > 0) {
    stats::setNames(columns_df$paper_id, columns_df$source_file)
  } else {
    character(0)
  }
  column_n_dv_by_paper <- if (n_columns > 0 && !is.null(columns_df)) {
    columns_df |> dplyr::summarise(column_n = dplyr::n(), .by = paper_id)
  } else {
    data.frame(paper_id = character(0), column_n = integer(0))
  }
  n_flagged_by_paper <- if (nrow(column_findings_df) > 0) {
    data.frame(
      paper_id = unname(file_to_paper[column_findings_df$source_file]),
      key = paste(column_findings_df$source_file, column_findings_df$column)
    ) |>
      dplyr::summarise(flagged_n = length(unique(key)), .by = paper_id)
  } else {
    data.frame(paper_id = character(0), flagged_n = integer(0))
  }
  # Per-check tally: how many distinct columns each check flagged (a column can
  # be flagged by several checks, so these overlap and need not sum to n_flagged).
  check_counts <- if (nrow(column_findings_df) > 0) {
    column_findings_df |>
      dplyr::distinct(.data$source_file, .data$column, .data$check) |>
      dplyr::count(.data$check, name = "columns", sort = TRUE)
  } else {
    data.frame(check = character(0), columns = integer(0))
  }
  # Human-readable phrasing for each check. Noun phrases ("... with potential
  # outliers") so they read correctly after any count, singular or plural.
  check_phrase <- c(
    "Out-of-range values" = "with values outside the column's apparent range (likely data-entry errors)",
    "Miscoded missing"  = "with miscoded missing values",
    Constant            = "with a single constant value",
    "Empty column"      = "with no observed values (entirely empty)",
    "SPSS filter variable" = "holding an SPSS \"Select Cases\" filter (analyses may have used only a subset of rows)",
    "Case issues"       = "with inconsistent category casing",
    Whitespace          = "with leading/trailing whitespace",
    "Numeric as text"   = "with numeric values stored as text",
    "Problematic column name" = "whose name contains file-illegal characters or is excessively long",
    "Colliding column names" = "whose names become identical when special characters are removed",
    "Mixed encoding"    = "with values in a legacy (non-UTF-8) encoding",
    "Needs an R package" = "whose values cannot be read without a particular R package",
    "Personal info (values)"      = "whose values look like personal information",
    "Personal info (column name)" = "whose name suggests personal information",
    "Geographic coordinates"      = "that look like geographic coordinates",
    "Free-text (may hold PII)"    = "of free text that may contain personal detail"
  )

  # ── 3. Traffic light ─────────────────────────────────────────────────────────
  # (of all columns. Those of an outlined table that are not described are taken
  # to have a problem as often as those described that were not chosen for their
  # name or values. When all were chosen for these, only the columns found but
  # not described are, and nothing is assumed of the rest. A name that several
  # columns share counts once, as in n_flagged.)
  n_flagged_all <- n_flagged
  for (i in seq_len(n_outlined)) {
    tab <- outlined_tables[i, ]
    shown <- columns_df$column_name[columns_df$source_file %in% tab$source_file]
    flagged <- column_findings_df$column[column_findings_df$source_file %in% tab$source_file]
    like <- outline_other[[tab$source_file]]
    n_left <- length(setdiff(tab$column_names[[1]], shown))
    if (!length(like)) {
      like <- shown
      n_left <- min(n_left, tab$found_cols - tab$described_cols)
    }
    n_flagged_all <- n_flagged_all + n_left * mean(like %in% flagged)
  }
  frac_flagged <- if (n_columns > 0)
    n_flagged_all / (n_columns + sum(outlined_tables$n_cols - outlined_tables$described_cols)) else 0
  dv_tl <- if (n_flagged == 0) "green"
        else if (frac_flagged < 0.25) "yellow"
        else "red"
  # Careless-responding findings are respondent-level (not counted in the column
  # tally); if any were found, the result is at least yellow.
  if (nrow(careless_df) > 0 && dv_tl == "green") dv_tl <- "yellow"
  # Spreadsheet-formatting findings are file-level (not counted in the column
  # tally either); if any were found, the result is at least yellow (matches
  # the former spreadsheet_check module, which never went red on its own).
  if (nrow(spreadsheet_findings_df) > 0 && dv_tl == "green") dv_tl <- "yellow"
  # Same for a .csv separated by spaces, whose columns could not be checked.
  if (nrow(space_csv_findings_df) > 0 && dv_tl == "green") dv_tl <- "yellow"
  # And for an .rds file that readRDS() cannot open.
  if (nrow(rds_ws_findings_df) > 0 && dv_tl == "green") dv_tl <- "yellow"
  # And for an R file whose table lies inside another object, or that needs
  # an R package that is not installed (#826).
  if (nrow(r_object_findings_df) > 0 && dv_tl == "green") dv_tl <- "yellow"

  # ── 4. Report ────────────────────────────────────────────────────────────────
  dv_summary_text <- if (n_flagged == 0) {
    sprintf("We ran automated data-quality checks on %d column%s and found no issues.",
            n_columns, plural(n_columns))
  } else {
    # Append a per-check breakdown so reviewers see what dominates without
    # scrolling every column, e.g. "42 contain potential outliers; 18 have ...".
    parts <- vapply(seq_len(nrow(check_counts)), function(i) {
      chk <- check_counts$check[i]
      phrase <- if (chk %in% names(check_phrase)) check_phrase[[chk]] else
        sprintf("flagged by %s", tolower(chk))
      n <- check_counts$columns[i]
      sprintf("%d column%s %s", n, plural(n), phrase)
    }, character(1))
    sprintf("We ran automated data-quality checks on %d column%s; %d column%s %s at least one potential issue (%s).",
            n_columns, plural(n_columns), n_flagged, plural(n_flagged),
            if (n_flagged == 1) "has" else "have",
            paste(parts, collapse = "; "))
  }
  if (nrow(careless_df) > 0) {
    n_car   <- nrow(careless_df)                 # distinct respondents (per file)
    n_short <- sum(careless_df$short_scale_only %in% TRUE)
    dv_summary_text <- paste0(dv_summary_text,
      sprintf(" %d survey respondent%s %s flagged for possible careless responding%s.",
              n_car, plural(n_car), if (n_car == 1) "was" else "were",
              if (n_short > 0) sprintf(
                " (%d of them only via short-scale straightlining, which can be normal answering)",
                n_short) else ""))
  }
  # Keep summary_text report_type()-independent (D128): brief reports strip the
  # demographic-column sentence at render time via .report_brief_summary_text().
  if (nrow(demo_df) > 0) {
    kinds <- sort(unique(demo_df$demographic))
    dv_summary_text <- paste0(dv_summary_text,
      sprintf(" We detected demographic column%s for %s.",
              plural(length(kinds)),
              paste(tools::toTitleCase(kinds), collapse = ", ")))
  }
  if (length(qualtrics_specs) > 0) {
    n_drop <- sum(vapply(qualtrics_specs, function(s) s$n_drop %||% 0L, integer(1)))
    dv_summary_text <- paste0(dv_summary_text,
      sprintf(" %d file%s %s a Qualtrics survey export%s.",
              length(qualtrics_specs), plural(length(qualtrics_specs)),
              if (length(qualtrics_specs) == 1) "is" else "are",
              if (n_drop > 0)
                sprintf(" (%d row%s %s to review)", n_drop, plural(n_drop),
                        plural(n_drop, "looks like a preview or unfinished response",
                               "look like previews or unfinished responses")) else ""))
  }
  if (nrow(spreadsheet_findings_df) > 0) {
    dv_summary_text <- paste(dv_summary_text,
      .dv_spreadsheet_summary_text(spreadsheet_findings_df, n_spreadsheet_files))
  }
  if (nrow(space_csv_findings_df) > 0)
    dv_summary_text <- paste(dv_summary_text,
                             .dv_space_csv_summary_text(space_csv_findings_df))
  if (nrow(rds_ws_findings_df) > 0)
    dv_summary_text <- paste(dv_summary_text,
                             .dv_rds_workspace_summary_text(rds_ws_findings_df))
  if (nrow(r_object_findings_df) > 0)
    dv_summary_text <- paste(dv_summary_text,
                             .dv_r_object_summary_text(r_object_findings_df))

  dv_report <- c(
    sprintf("This module runs automated data-quality checks (empty columns, SPSS filter variables, category casing, stray whitespace, numbers stored as text, problematic and colliding column names, mixed text encodings, personal information, %s) on the extracted data files.",
            if (isTRUE(careless)) "spreadsheet formatting, and careless responding" else "and spreadsheet formatting"),
    sprintf("We examined %d column%s across %d data table%s.",
            n_columns, plural(n_columns),
            length(previews), plural(length(previews)))
  )
  # Say plainly that the results rest on a sample when files of a group were
  # not opened (#864, see 2c); the summary gives the counts per kind.
  n_sampled_out <- n_similar + n_zip_similar + n_gz_similar
  if (n_sampled_out > 0) dv_report <- c(dv_report, sprintf(
    paste0("Not every file was read in full: %d file%s belong%s to groups of many ",
           "similar files, and reading all of them would take too long. We read a ",
           "sample of each group; the column counts and the traffic light are ",
           "based on the files read."),
    n_sampled_out, plural(n_sampled_out), if (n_sampled_out == 1) "s" else ""))
  if (n_outlined > 0) dv_report <- c(dv_report, sprintf(
    "Not every column was checked in full: of %s, only the columns described above. For the traffic light, the others are taken to have a problem as often as these.",
    paste(outlined_tables$source_file, collapse = ", ")))

  # Single "Issues identified" table: one row per (file, column) that has at
  # least one issue, one cell listing every issue found for it (icon + short
  # label, hover for the full detail sentence). PII findings — "Personal info
  # (values)" and "Personal info (column name)" are two independent detectors
  # (one scans cell contents, one scans the column name) but are merged to a
  # single displayed "Personally Identifying Information" label here, since the
  # distinction is not one readers need — see .dv_issue_cell().
  # Spreadsheet-formatting findings (column = NA) join the same table: their
  # "column" cell shows the sheet name instead. A space-separated .csv has
  # neither a column nor a sheet, so its cell reads "(whole file)".
  all_issue_findings <- dplyr::bind_rows(column_findings_df, spreadsheet_findings_df,
                                         space_csv_findings_df)
  if (nrow(all_issue_findings) > 0) {
    issues_tbl <- all_issue_findings |>
      dplyr::mutate(.col_display = dplyr::coalesce(.data$column, .data$label,
                                                   "(whole file)")) |>
      dplyr::arrange(.data$source_file, .data$.col_display) |>
      dplyr::summarise(
        Issues = .dv_issue_cell(.data$check, .data$detail),
        .by = c(source_file, .col_display)
      ) |>
      dplyr::transmute(File = .data$source_file, Column = .data$.col_display,
                       Issues = .data$Issues)
    # When any PII finding is present, say plainly how these detectors work and
    # why a flag is not a verdict. They are deliberately cautious — a missed
    # identifier is a disclosure, a false alarm costs a glance — so the report
    # should not read as an accusation that data was leaked.
    pii_checks <- c("Personal info (values)", "Personal info (column name)",
                    "Free-text (may hold PII)")
    pii_note <- if (any(all_issue_findings$check %in% pii_checks)) (
      paste0(
        "\n\n**About the personal-information flags.** These are pattern ",
        "matches, not confirmed disclosures, and they are tuned to over-report ",
        "rather than miss something. Expect false positives:\n\n",
        "- **Column names** are matched against identifying words in English ",
        "and other European languages (`email`, `telefoonnummer`, ",
        "`geboortedatum`, ...). A column called `email` or `surname` flags ",
        "whatever it holds, also when it is empty or already anonymised; a word ",
        "for a phone number, an IP address or a date of birth flags only when a ",
        "value looks like one.\n",
        "- **Values** are matched against the shape of an identifier. An IP ",
        "address pattern also matches a version string or a dotted numeric ",
        "code; a card-number pattern requires both a real issuer prefix and a ",
        "checksum, but a long numeric ID can still coincide.\n",
        "- **Free text** is flagged when a column holds long, mostly-distinct ",
        "prose and at least 10% of its values are in the first person — the ",
        "shape open-ended answers take — or at least five such answers stand ",
        "among short ones like \"no\", half of them in the first person. Most ",
        "such columns contain no names at all.\n\n",
        "A flag means *look at this column*. Where the data is already ",
        "de-identified (an `email` or `surname` column reading `Anonymized`), ",
        "no action is needed.")
    ) else NULL

    dv_report <- c(dv_report, "#### Issues Identified",
                paste0(
                  sprintf("%d file/column combination%s %s at least one issue.",
                          nrow(issues_tbl), plural(nrow(issues_tbl)),
                          if (nrow(issues_tbl) == 1) "has" else "have"),
                  pii_note %||% ""),
                scroll_table(issues_tbl, maxrows = 20, escape = FALSE))
  }



  # Distributions: a single faceted figure with one small histogram per numeric
  # column (no outlier fences any more, see the DISABLED note where plot_specs
  # is built), instead of a separate plot
  # per column. One render call keeps wide files fast; the facet count is capped
  # so the figure stays legible.
  if (length(plot_specs) > 0 && requireNamespace("ggplot2", quietly = TRUE) && plot_distributions == TRUE) {
    dv_report <- c(dv_report, "#### Distributions",
                data_validate_dist_facets(plot_specs, max_facets = max_facets))
  } else if (length(plot_specs) > 0 && plot_distributions == TRUE) {
    dv_report <- c(dv_report,
      "*Install the `ggplot2` package to see the distribution histograms.*")
  }

  # Qualtrics survey metadata: for each detected Qualtrics export, a summary of
  # the reliably-extractable response metadata — preview/unfinished rows to drop,
  # completion-time distribution, data-collection window, and PII fields present.
  if (length(qualtrics_specs) > 0) {
    dv_report <- c(dv_report, .dv_qualtrics_report(qualtrics_specs, length(previews)))
  }

  # Spreadsheet formatting (colour coding, merged cells, empty rows/columns,
  # offset headers). These findings are file/sheet-level, so they are reported
  # in their own section rather than in the per-column "Issues Identified"
  # table. Only the `empty()` early-return rendered this section before, so a
  # repository whose data files DID read left its spreadsheet findings in the
  # findings table and the summary counts but showed no section in the report.
  if (nrow(spreadsheet_findings_df) > 0) {
    dv_report <- c(dv_report,
      .dv_spreadsheet_report(spreadsheet_findings_df, n_spreadsheet_files))
  }

  # Demographic columns (age/gender/race) are still computed into `demo_df`
  # and returned via the `demographics` field for programmatic consumers, but
  # are no longer rendered as their own dv_report section — they are informational
  # rather than an issue, and do not belong in the "Issues Identified" table.

  # Careless responding: respondents flagged by longstring / IRV on a survey
  # scale block. Reported per respondent (with the scale and reason), so a
  # reviewer can inspect those rows in the raw data.
  if (nrow(careless_df) > 0) {
    car_tbl <- careless_df |>
      dplyr::transmute(
        Respondent = .data$respondent,
        `Blocks flagged` = .data$n_blocks_flagged,
        Scales = .data$scales,
        `Longest run` = .data$threshold,
        `Short-scale only` = ifelse(.data$short_scale_only %in% TRUE,
                                    "yes", "no"))
    n_car   <- nrow(careless_df)
    n_short <- sum(careless_df$short_scale_only %in% TRUE)
    dv_report <- c(dv_report,
      "#### Careless Responding",
      sprintf("%d distinct respondent%s %s flagged for **straightlining**: giving the same answer for at least 80%% of the items in a multi-item scale of %d items or more. One respondent can be flagged in several scales; the table below is **one row per person**, and the *Longest run* column gives the run that triggered the strongest flag, so you can check it against the raw data.",
              n_car, plural(n_car), plural(n_car, "was", "were"),   # "1 respondent were" (U82)
              .dv_careless_min_items),
      if (n_short > 0) sprintf(
        "Of these, **%d %s flagged *only* by short-scale straightlining** (a run of identical answers on a scale of %d items or fewer). On a short, one-directional scale, answering consistently is often normal, coherent responding rather than carelessness — treat these as weak signals and inspect the actual responses before excluding anyone.",
        n_short, plural(n_short, "was", "were"), .dv_short_scale_max) else NULL,
      "These are prompts to inspect those rows, not definitive judgements.",
      scroll_table(car_tbl, maxrows = 20),
      .dv_careless_coverage_text(careless_scored, careless_skipped))
  } else if (!is.null(careless_note)) {
    dv_report <- c(dv_report, "#### Careless Responding", careless_note)
  } else if (careless_scored > 0 || careless_skipped > 0) {
    dv_report <- c(dv_report, "#### Careless Responding",
      if (careless_scored > 0) sprintf(
        "No respondent was flagged for straightlining in the %d file%s that could be screened.",
        careless_scored, plural(careless_scored)) else
        "No file could be screened for careless responding.",
      .dv_careless_coverage_text(careless_scored, careless_skipped))
  }

  # ── 5. Summary table + return ────────────────────────────────────────────────
  # One row per paper (see the per-paper *_by_paper frames built above) rather
  # than one row for the whole run tagged with .pid(columns_df) -- which always
  # returns just the FIRST paper's id when this module runs on a paperlist, the
  # same bug already fixed above for the main summary_table.
  dv_paper_ids <- data.frame(
    paper_id = unique(c(column_n_dv_by_paper$paper_id,
                        n_spreadsheet_files_by_paper$paper_id)) %empty_or%
      .pid(columns_df))
  dv_summary_table <- dv_paper_ids |>
    dplyr::left_join(column_n_dv_by_paper, by = "paper_id") |>
    dplyr::left_join(n_flagged_by_paper, by = "paper_id") |>
    dplyr::left_join(n_spreadsheet_files_by_paper, by = "paper_id") |>
    dplyr::left_join(n_flagged_files_spreadsheet_by_paper, by = "paper_id")
  for (col in c("column_n", "flagged_n", "spreadsheet_file_n", "spreadsheet_flagged_file_n")) {
    dv_summary_table[[col]][is.na(dv_summary_table[[col]])] <- 0L
  }

  qualtrics_df <- if (length(qualtrics_specs) > 0)
    dplyr::bind_rows(lapply(qualtrics_specs, function(s) data.frame(
      source_file = s$source_file, n_rows = s$n_rows,
      n_drop = s$n_drop, median_seconds = s$median_seconds,
      n_fast = s$n_fast, date_min = s$date_min, date_max = s$date_max,
      pii_fields = paste(s$pii_fields, collapse = ", ")))) else
    data.frame()


  # ── 8. Return ────────────────────────────────────────────────────────────────
  # Traffic light is the WORST of the two halves: a data-quality problem must
  # never be hidden behind a successful extraction, and an extraction failure
  # must not be masked by a clean bill of health on the columns that did load.
  tl <- {
    rank <- c(na = 0L, green = 1L, yellow = 2L, red = 3L)
    both <- c(tl, dv_tl)
    both <- both[both %in% names(rank)]
    # Index by VALUE, not by the max value used as a position: `rank` starts at
    # na = 0, so its names are offset by one from the ranks they carry and
    # `names(rank)[max(rank[both])]` silently returned the light one step too
    # low (green+yellow -> "green", yellow+red -> "yellow").
    if (!length(both)) "na" else names(rank)[which(rank == max(rank[both]))[1]]
  }
  # at least yellow when a repository was listed only in part or not at all:
  # files went unchecked, so neither "no issues" nor "nothing to check" holds
  # (#681); also when an archive, or files in one, could not be unpacked (#703), or a file is a Git LFS pointer (#700)
  if ((!is.null(not_listed$summary) || !is.null(unpack_text$summary) ||
       !is.null(lfs_text$summary)) &&
      tl %in% c("na", "green")) tl <- "yellow"

  list(
    # One row per COLUMN: what each column is (representation, level, concept,
    # role, unit, quality). Read by codebook_check and psychds_check.
    table = columns_df %||% data.frame(),
    # the files whose download failed (repo_url, file_name, error) and those
    # left out as too large (repo_url, file_name, file_size), which the report
    # names; for the RO-Crate (repo_file_metadata(results = ))
    download_failed = failed_files,
    download_oversize = oversize_files,
    # One row per FINDING: what is wrong with a column, a sheet or a respondent.
    # A different grain from `table` on purpose -- one column can raise several
    # findings, and a spreadsheet-formatting or careless-responding finding has
    # no column to attach to at all.
    findings = findings_df,
    careless = careless_df,
    demographics = demo_df,
    qualtrics = qualtrics_df,
    structure = all_files,          # per-file classification, for codebook_check
    previews = file_previews,       # full read data frames
    # tables kept with their first rows only (max_previews_size, #733)
    previews_partial = previews_partial,
    outlined_tables = outlined_tables,
    # files whose reading was stopped before the computer ran out of memory
    memory_stopped = memory_stopped,
    gated_repos = listing_gated,    # repos found but not listable (size gate, ...)
    partial_repos = listing_partial,
    # repos refused for their number of files (max_files_per_repo), whose rows
    # `structure` no longer has: the later checks name them (#706)
    count_refused = count_refused,
    manifest_path = manifest_path,  # full manifest path, when one was written
    # TRUE when no file's path/repository/code-reference/LLM evidence named a
    # real study anywhere in this repository — every group came from the
    # blanket "ex1" default rather than actual evidence. psychds_check surfaces
    # this as a warning instead of implying real structure was detected.
    group_no_evidence = group_no_evidence,
    # column_n already exists in summary_table (same concept, same value,
    # computed once above) -- drop it from dv_summary_table before merging so
    # the two tables don't collide into column_n.x/column_n.y.
    summary_table = merge(summary_table, dv_summary_table[setdiff(names(dv_summary_table), "column_n")],
                          by = "paper_id", all = TRUE, sort = FALSE),
    na_replace = c(data_file_n = 0, column_n = 0, empty_col_n = 0,
                   flagged_n = 0, spreadsheet_file_n = 0,
                   spreadsheet_flagged_file_n = 0, key_n = 0),
    # One row per KEY found in the repository's files (#607): file, line,
    # type and only the beginning of the key.
    keys = key_found,
    # Sheets of notes or a codebook beside the data in a spreadsheet, which
    # codebook_check reads (#651).
    doc_sheets = doc_sheets,
    traffic_light = tl,
    report = c(report, dv_report),
    summary_text = paste(summary_text, dv_summary_text)
  )
}
