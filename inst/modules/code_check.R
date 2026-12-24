#' Code Check
#'
#' @description
#' This module retrieves information from repositories checked by repo_check about code files (R, Python, SAS, SPSS, Stata, Mplus, MATLAB).
#'
#' @details
#' The Code Check module checks R (also R Markdown and Quarto), Python (also Jupyter notebooks), SAS, SPSS, Stata, Mplus, and MATLAB files, using regular expressions to check the code; JASP files are listed but not read. The language of a Quarto document or a notebook is read from the downloaded file (its engine or kernel), not from its extension; with `download = FALSE`, an online notebook counts as Python and an online Quarto document as R. The regular expression search will detect the number of comments, the lines at which libraries/imports are loaded, attempts to detect absolute paths to files, `setwd()` and `install.packages()` calls, and lists files that are loaded, and checks if these files are in the repository; R code is also parsed. The module will return suggestions to improve the code if there are no comments, if libraries/imports are loaded with more than 3 lines between them, if files that are loaded are not in the repository, if absolute file paths, `setwd()` or `install.packages()` are found, and if R code cannot be parsed.
#'
#' The regular expressions can miss information in code files, or falsely detect parts of the code as a fixed file path. Libraries/imports might be loaded in one block, even if there are more than 3 intermittent lines. The module was tried out internally on papers published in Psychological Science, but has not been formally validated. There might be valid reasons why some loaded files can’t be shared, but the module can’t evaluate these reasons, and always gives a warning.
#'
#' The module also checks whether the repository pins the R/package versions the analysis actually depended on: an `renv.lock` file (parsed for the R version and every locked package + its version/source), a `sessionInfo()`/`sessioninfo::session_info()` text dump (matched by filename — `sessionInfo.txt`/`session_info.txt` and similar, or embedded in a README or an R script), or a `groundhog::groundhog.library()`/`checkpoint::checkpoint()` date-pin call in the code (a bare `library(groundhog)`/`library(checkpoint)` does not count — the pinning call itself must be present). For Python code, it looks for a list of packages by file name (such as `requirements.txt`, `environment.yml`, `Pipfile.lock`, `poetry.lock`, `uv.lock` or `pyproject.toml`). When R or Python code has no such record, the report flags it as a reproducibility gap: package versions may drift between when the analysis was run and any later reproduction attempt. For code in other languages, the report asks to state the software version in the README.
#'
#' If you want to extend the package to perform additional checks on code files, or make the checks work on other types of code files, reach out to the Metacheck development team.
#'
#' Checking code requires downloading its file contents. For a paper whose
#' repository is on Dryad, this never succeeds unless a Dryad API key is
#' set: Dryad requires one to download file bytes, even from a fully public
#' dataset (listing the repository's files does not need one). Without a
#' key, every Dryad-hosted code file is listed but unchecked, and the
#' reason, which names Dryad and `?dryad_pat`, is given in the report and, with
#' `manifest`, among the download failures recorded there.
#'
#' <validation>This module has not been validated. All checks in the code_check module have unknown error rates. Carefully evaluate the output of this module. You can help improve this module by reporting an issue on GitHub.</validation>
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Raphael Merz (\email{r.t.p.merz@tue.nl})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object, or NULL to check local files only (see [test_paper()])
#' @param local_path optional path to a local directory. When provided, all files in that directory (recursively) are added to the file list alongside any files found via `repo_check`.
#' @param local_only if TRUE, skip online repository lookups (see `repo_check`)
#' @param download if TRUE (default), download the code files to be checked from online repositories so they are read locally. Set FALSE to stream each file from its URL instead.
#' @param max_file_size largest single file to download, in MB (default 100). A file over this is skipped on its own; the rest of the repository is still downloaded. Set `Inf` for no cap.
#' @param max_download_size largest total download per repository, in MB (default 500), used as a budget: files already in the cache count first, then missing files are added until the next one would not fit: code, readmes and codebooks of up to 5 MB each first, then the smallest of the other files. A file whose size cannot be found out is downloaded only up to `max_file_size` or what is left of the budget, whichever is smaller, and left out if it is larger. Set `Inf` for no cap.
#' @param max_files_per_repo largest file COUNT a single repository may have before it is refused outright (default 100,000; `Inf` for no cap). Such a repository is refused before code_check looks at its files one by one (#702). See [download_repo_files()]'s own parameter of the same name.
#' @param max_code_size largest code file to analyse, in MB (default 5). A larger file is listed with the reason but not read: a script of 800,000 lines kept code_check busy for 16 minutes (#700). Set `Inf` for no limit.
#' @param osf_max_requests the largest number of requests to the OSF for listing one OSF project, passed to `repo_check()` when this module runs it (default 50; `Inf` for no limit). A project listed only in part is named in a warning before anything is downloaded, because files in folders not yet opened are not downloaded either.
#' @param cache if TRUE, keep downloaded files in a persistent on-disk cache (see [repo_cache_dir()]) so they are reused on later runs. If FALSE (the default), download to a temporary directory discarded when the session ends. Clear the cache with [repo_cache_clear()].
#' @param skip_on_api_limit if TRUE, a 429 that carries a confirmed rate-limit-exhausted signal (e.g. Dryad's per-day quota) skips that file instead of waiting out the host's own reset. Default FALSE (always wait for a confirmed reset) -- see [download_repo_files()]'s own parameter of the same name. Also forwarded to `repo_check()` and to `.code_expand_zip()`'s own zip-peeking step, both of which make the same kind of request and can hit the same rate limit.
#' @param manifest optional path to a metacheck manifest directory or `*.manifest.json` file. When given, the distinct packages loaded across the paper's code are merged into the manifest's `code$packages` section, and any code file this module tried and failed to download (after retries) is recorded in `code$files_failed` (`file_name`, `repo_url`, `file_url`, `error` per file -- the `file_url` is a direct link to fetch it manually) (see [manifest_merge()]), preserving any `files`/`provenance` written by `data_check`. A directory resolves to `<paper_id>.manifest.json` inside it; the manifest is created if it does not yet exist.
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
code_check <- function(paper, local_path = NULL,
                        local_only = FALSE, download = TRUE,
                        max_file_size = 100, max_download_size = 500,
                        max_files_per_repo = 100000,
                        max_code_size = 5,
                        osf_max_requests = 50,
                        cache = FALSE, skip_on_api_limit = FALSE,
                        manifest = NULL,
                       llm = llm_use()) {
  # example with osf Rmd files and github files: paper <- psychsci[[203]]
  # example with missing data files: paper <- psychsci[[221]]
  # Many R files, some with library in different places. paper <- psychsci[[225]]
  # Best example, with many issues, for paper: paper <- psychsci[[233]]
  # ResearchBox and GitHub example (in full xml): paper <- xml[["09567976251333666"]]

  # A cached repo_check output (from an earlier module_run() in the same
  # pipeline) never encodes which local_path, if any, it was called with. If
  # local_path is given here, a cached result from a run without it (or with
  # a different one) would silently omit those local files, so local_path
  # forces a fresh repo_check call rather than trusting the cache.
  #
  # Prefer data_check's "structure" over repo_check's raw "table" when both
  # are available in the same module_run() chain: data_check's own all_files
  # starts from repo_check's table and only ever REPLACES a zip/tar/gz
  # archive's one row with its expanded member rows (see data_check.R's
  # zip/tar/gz expansion) -- it never drops a non-archive row repo_check
  # found, except the rows of a repository it refused for its number of files
  # (#702), which its `count_refused` names (#706). So it is a superset for code_check's purposes, and it is
  # the only place a code file bundled inside a zip data_check already
  # downloaded and expanded is visible at all (repo_check's own listing still
  # shows that zip as one opaque row when repo_check's peek_zips = FALSE, or
  # when the peek genuinely could not read the archive). Mirrors the pattern
  # codebook_check already uses for the same output. See issue #383 (Gap 1).
  all_files <- if (is.null(local_path))
    get_prev_outputs("data_check", "structure") %||%
      get_prev_outputs("repo_check", "table") else NULL
  # OSF projects repo_check listed only in part (`osf_max_requests`); warned
  # about below, before anything is downloaded
  listing_partial <- if (is.null(local_path))
    get_prev_outputs("repo_check", "partial_repos") else NULL
  # repositories repo_check found but could not list (#501); named in the
  # report with the ones above (#681)
  listing_gated <- if (is.null(local_path))
    get_prev_outputs("repo_check", "gated_repos") else NULL
  # the authors' own deposits in sequence and expression archives (#660)
  archive_deposits <- if (is.null(local_path))
    get_prev_outputs("repo_check", "archive_deposits") else NULL
  if (is.null(all_files)) {
    # cache forwarded from this call's own `cache` argument: without it,
    # repo_check() falls back to its own default (cache = FALSE) regardless
    # of what the caller asked for, and every repo listing (Dryad/Zenodo/OSF/
    # ...) is re-queried from scratch on every restart -- exactly the
    # repeated-listing quota exhaustion R/repo-info-cache.R / cache.R's own docs
    # describe (see metacheck#402-adjacent finding, same corpus rerun).
    # skip_on_api_limit forwarded too: repo_check()'s own peek_zips step can
    # now wait out a confirmed rate limit the same way a download does (see
    # the same forwarding fix in data_check.R, issue #427).
    if (!is.null(local_path)) {
      mo <- module_run(paper, "repo_check", local_path = local_path, local_only = local_only,
                       cache = cache, osf_max_requests = osf_max_requests,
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
    all_files <- mo$table %||% data.frame(file_name = character(0), repo_url = character(0))
    listing_partial <- mo$partial_repos
    listing_gated <- mo$gated_repos
    archive_deposits <- mo$archive_deposits
  }
  # Repositories with more files than max_files_per_repo are refused here,
  # before the steps below that take time for every file (#702)
  count_refused <- .repos_over_count(all_files, max_files_per_repo)
  for (m in count_refused$message) .cap_report(m)
  # data_check's `structure` no longer has the rows of a repository it refused,
  # so the count above cannot see it: its refusal is taken over, without a
  # second warning (#706)
  count_refused <- .count_refused_add(count_refused,
                                      if (is.null(local_path)) get_prev_outputs("data_check", "count_refused"))
  if (nrow(count_refused)) {
    all_files <- all_files[!all_files$repo_url %in% count_refused$repo_url, , drop = FALSE]
  }
  if (isTRUE(download) && nrow(all_files) > 0)
    .cap_report_partial(listing_partial, all_files$repo_url)
  # repositories listed only in part or not at all: the checks below do not
  # see all their files, which the report and summary say (#681)
  not_listed <- .repos_not_listed_text(listing_partial, listing_gated, all_files$repo_url)
  all_files$language <- code_lang(all_files$file_name)

  # Download every file the steps below might need (spv/smcl/mplus/html
  # candidates, plus every checked-language file) in ONE call, instead of
  # each step downloading its own subset separately -- see .code_predownload()
  # for why. Each step's own need_dl check afterwards then finds file_location
  # already populated and is a no-op.
  # (the repositories refused above for their number of files first)
  predl_gated <- if (nrow(count_refused)) count_refused[c("repo_url", "message")]
  code_failed_files <- NULL
  # each repository's whole listing, before the expand steps below add
  # archive members: the catch-up download counts with it too, and makes its
  # choice of files for the budget from it (#699)
  listing <- all_files
  if (isTRUE(download)) {
    all_files <- .code_predownload(all_files, max_file_size, max_download_size,
                                   cache, skip_on_api_limit, max_files_per_repo)
    predl_gated <- dplyr::bind_rows(predl_gated, attr(all_files, "gated"))
    code_failed_files <- attr(all_files, "failed")
  }

  # An .spv is SPSS's rendered OUTPUT (never itself checked as code), but its
  # structure XML embeds the exact SPSS syntax that produced each result.
  # Recover that syntax as a real .sps sibling file (written into a `code`
  # subfolder next to the .spv) and add it to the file list so it is checked
  # like any other .sps file below -- see .code_expand_spv() and
  # .spv_export_syntax() (R/spv.R). Downloads .spv files that aren't
  # already local using the same options this function already passes to
  # download_repo_files() further down.
  if (any(grepl("\\.spv$", all_files$file_name, ignore.case = TRUE))) {
    all_files <- .code_expand_spv(all_files, max_file_size, max_download_size,
                                  cache, skip_on_api_limit, max_files_per_repo)
    all_files$language <- code_lang(all_files$file_name)
  }

  # A .smcl is Stata's rendered OUTPUT log (never itself checked as code),
  # but every command it ran is echoed verbatim -- unlike .spv, this IS
  # already the exact syntax with no separate structure to recover it from.
  # Recover it as a real .do sibling file the same way .spv's syntax becomes
  # a .sps file -- see .code_expand_smcl() and .smcl_export_syntax()
  # (R/stata.R).
  if (any(grepl("\\.smcl$", all_files$file_name, ignore.case = TRUE))) {
    all_files <- .code_expand_smcl(all_files, max_file_size, max_download_size,
                                   cache, skip_on_api_limit, max_files_per_repo)
    all_files$language <- code_lang(all_files$file_name)
  }

  # A .out is Mplus's rendered OUTPUT (never itself checked as code), but
  # (like .smcl, and unlike .spv) its own "INPUT INSTRUCTIONS" section
  # already holds the exact verbatim syntax that produced it, with no
  # separate structure to decode it from. Recover it as a real .inp sibling
  # file the same way .smcl's echoed commands become a .do file -- see
  # .code_expand_mplus() and .mplus_export_syntax() (R/mplus.R).
  if (any(grepl("\\.out$", all_files$file_name, ignore.case = TRUE))) {
    all_files <- .code_expand_mplus(all_files, max_file_size, max_download_size,
                                    cache, skip_on_api_limit, max_files_per_repo)
    all_files$language <- code_lang(all_files$file_name)
  }

  # A ".html" carries no format-locked signal from its extension alone (unlike
  # .spv/.smcl/.out) -- it needs downloading and content-sniffing to tell
  # rendered R Markdown/Quarto analysis output apart from a task-runner page
  # or documentation site. See .code_expand_html() and .html_sniff_kind()/
  # .html_export_r_source() (R/html-output.R) for the full rationale.
  if (any(grepl("\\.html?$", all_files$file_name, ignore.case = TRUE))) {
    all_files <- .code_expand_html(all_files, max_file_size, max_download_size,
                                   cache, skip_on_api_limit, max_files_per_repo)
    all_files$language <- code_lang(all_files$file_name)
  }

  # A ".zip" row still unexpanded at this point (data_check did not run
  # first, or repo_check's own peek_zips = FALSE, so no per-member rows
  # exist yet) hides any code files bundled inside it -- code_lang(".zip") is
  # NA, so the archive itself is never checked, and nothing else here can see
  # what is inside it. Peek the archive's central directory and fetch only
  # its code-classified members via range requests (no full download). See
  # .code_expand_zip() and issue #383 (Gap 2).
  if (any(grepl("\\.zip$", all_files$file_name, ignore.case = TRUE))) {
    all_files <- .code_expand_zip(all_files, skip_on_api_limit, cache,
                                  max_download_size = max_download_size,
                                  max_file_size = max_file_size,
                                  max_files_per_repo = max_files_per_repo)
    all_files$language <- code_lang(all_files$file_name)
  }

  # A notebook (.ipynb) or Quarto document (.qmd) declares its language INSIDE
  # the file, which code_lang() above could not read from the bare file name:
  # every notebook came out "Python" and every Quarto document "R", R
  # notebooks and Python/Julia documents included. Read it again from the
  # downloaded copy, so an R notebook is checked as R and a Julia notebook is
  # not checked (or run by reproducibility_check) as Python (#480).
  loc <- all_files$file_location %||% rep(NA_character_, nrow(all_files))
  redo <- grepl("\\.(ipynb|qmd)$", all_files$file_name, ignore.case = TRUE) &
    !is.na(loc) & nzchar(loc) & file.exists(loc)
  if (any(redo)) all_files$language[redo] <- unname(code_lang(loc[redo]))

  ## find relevant code files ----
  # JASP files are counted and listed, but not analysed: a .jasp is a binary
  # (zip) archive, so the text-based checks below (comments, absolute paths,
  # library lines) cannot read it. MATLAB (.m) is plain text, so unlike JASP it
  # IS checked here (comments, absolute paths, addpath()/import() "library"
  # lines, referenced files) -- only ACTUALLY RUNNING the code stays out of
  # scope, in reproducibility_check.
  #
  # Python (.py and .ipynb) is checked on the same terms as MATLAB: it is text
  # (a .ipynb is JSON, whose code cells are recovered as text by
  # code_extract_py() below, exactly as .Rmd/.qmd are purled by
  # code_extract_r()), so every text-based check applies. RUNNING it is done
  # by reproducibility_check, which runs R and Python code.
  listed_langs <- c("R", "Python", "SAS", "SPSS", "Stata", "Mplus", "MATLAB", "JASP")
  checked_langs <- setdiff(listed_langs, "JASP")

  # renv's own files (renv/activate.R, renv/library/) are not the paper's
  # code; see .in_renv_folder(); nor is code by others the deposit bundles,
  # such as Stata packages in extra_ados/ (#648; see .is_others_code_path())
  relevant <- all_files$language %in% listed_langs & !.in_renv_folder(all_files) &
    !.in_others_code_folder(all_files)
  code_files <- all_files[relevant, , drop = FALSE]

  lang_counts <- sapply(listed_langs, \(l) sum(code_files$language == l))
  lang_parts <- sprintf("%d %s", lang_counts, names(lang_counts))
  summary_code <- sprintf(
    "We found %s code file%s.",
    paste0(paste(lang_parts[-length(lang_parts)], collapse = ", "),
           ", and ", lang_parts[length(lang_parts)]),
    plural(nrow(code_files))
  )

  checked_files <- code_files[code_files$language %in% checked_langs, , drop = FALSE]
  # code in a language metacheck recognises but does not check (Julia, NetLogo)
  other_lang <- all_files[!is.na(all_files$language) & !all_files$language %in% listed_langs &
                            !.in_renv_folder(all_files) & !.in_others_code_folder(all_files), , drop = FALSE]

  # no relevant code files found ----
  if (nrow(code_files) == 0) {
    # named here too, or a deposit with only such code reads as one without code
    if (nrow(other_lang)) summary_code <- paste(summary_code, sprintf(
      "%d file%s of a kind this check does not read (%s): %s.", nrow(other_lang), plural(nrow(other_lang)),
      paste(unique(other_lang$language), collapse = ", "),
      paste0(paste(utils::head(other_lang$file_name, 10), collapse = ", "),
             if (nrow(other_lang) > 10) sprintf(", and %d more", nrow(other_lang) - 10) else "")))
    info <- list(
      # code_files here is all_files filtered down to zero rows -- returning
      # it (rather than omitting `table`) keeps the real base columns
      # (paper_id, file_location, file_type, ...) in the schema even when
      # empty. Without this, module_run() set `table` to NULL for this
      # paper, and a corpus batch with even ONE paper hitting this branch
      # made bind_rows() across the batch either drop columns entirely (a
      # zero-column data.frame in the mix) or silently fill them with NA for
      # every OTHER paper in that batch too -- confirmed on a real 2-paper
      # batch where neither paper had any code file.
      table = code_files,
      # yellow when a repository was not listed in full: its code may exist
      # unseen (#681); also when one was refused for its number of files
      # (#702), which is said here too, as on the path below
      traffic_light = if (is.null(not_listed$summary) && !nrow(count_refused)) "na" else "yellow",
      summary_text = if (is.null(not_listed$summary) && !nrow(count_refused)) summary_code else
        paste("\n- ", c(summary_code, not_listed$summary, count_refused$message),
              collapse = ""),
      report = not_listed$report,
      # code_n (not code_file_n): must match the normal-path summary_table's
      # column name below, or a corpus batch mixing papers with and without
      # code files ends up with two disjoint, sparsely-populated columns
      # after being combined across papers (e.g. by capture_check_results()/
      # collect_checks_csv()-style aggregation) instead of one code_n column.
      # na_replace backfills the other normal-path count columns to 0 the
      # same way it already does for a paper with code_n = 0 sitting inside
      # a mixed paperlist that takes the normal path.
      summary_table = .per_paper_table(paper,
                code_n = 0
      ),
      na_replace = c(code_n = 0),
      # for reproducibility_check, which names them too (#706)
      count_refused = count_refused
    )

    return(info)
  }

  # Download any remaining code files into the shared cache so their contents
  # are read locally (and reused on later runs) rather than streamed from the
  # repository URL each time. .code_predownload() above already fetched every
  # checked-language file it could; this only catches rows that weren't yet
  # classified (and so weren't in its candidate set) when it ran -- e.g. new
  # rows appended by the expand steps between here and there. Files without a
  # local copy fall back to streaming from file_url below.
  # Why a row was left out by a download limit (NA for the others), from the
  # download below: such a file is not read from the web instead (#699).
  limit_refused <- rep(NA_character_, nrow(checked_files))
  if (isTRUE(download) && "file_url" %in% names(checked_files)) {
    # A row has a real file_url, OR (for a member of a zip repo_check's own
    # peek already expanded) an archive_url + archive_member pair instead --
    # see .code_predownload()'s identical has_target (R/code_check.R) for the
    # full rationale.
    has_target <- (!is.na(checked_files$file_url) & nzchar(checked_files$file_url %||% "")) |
      (!is.na(checked_files$archive_url %||% NA_character_) &
         nzchar(checked_files$archive_url %||% "") &
         !is.na(checked_files$archive_member %||% NA_character_))
    need_dl <- (is.na(checked_files$file_location) |
                  !nzchar(checked_files$file_location %||% "")) &
      has_target
    if (any(need_dl)) {
      # The FULL listing (its file count per repository), not just the need_dl
      # subset passed below -- see download_repo_files()'s own
      # repo_file_counts roxygen, now worked out from repo_listing, (and data_check.R's identical wiring) for
      # why this matters: a filtered subset can undercount an oversized repo.
      # It counted the code files only, so a refused repository was reported
      # twice, with two counts (U88).
      dl <- download_repo_files(checked_files[need_dl, , drop = FALSE],
                                max_file_size = max_file_size,
                                max_download_size = max_download_size,
                                max_files_per_repo = max_files_per_repo,
                                repo_listing = listing,
                                cache = cache,
                                skip_on_api_limit = skip_on_api_limit)
      checked_files$file_location[need_dl] <- dl$file_location
      limit_refused[need_dl] <- attr(dl, "limit_refused") %||% NA_character_
      predl_gated <- dplyr::bind_rows(predl_gated, attr(dl, "gated"))
      code_failed_files <- dplyr::bind_rows(code_failed_files, attr(dl, "failed"))
    }
  }
  # Repositories refused by the size caps (from the pre-pass and/or the
  # catch-up download above): surface each refusal once.
  if (!is.null(predl_gated) && nrow(predl_gated) > 0) {
    for (m in unique(predl_gated$message)) {
      summary_code <- paste(summary_code, m)
      # the ones refused before the downloads were warned about there
      if (!m %in% count_refused$message) warning(m, call. = FALSE)
    }
  }

  # Check code ----

  # Create list of all file names in repository
  # TODO: iterate this by repo so file names don't bleed over

  # --- Process each code file ---
  if (nrow(checked_files) > 0) {
    pb_code <- pb(nrow(checked_files), ":what [:bar] :current/:total")
    pb_code$tick(0, list(what = ""))
    on.exit(pb_code$terminate())
  }

  # R file text, keyed by paper_id then file_name -- collected as a side
  # effect of the loop below so .code_version_pin_check()'s groundhog/
  # checkpoint scan can reuse it afterwards without re-reading every file.
  # Nested by paper_id (not a single flat list) because file_name can repeat
  # ACROSS papers in a paperlist (two papers can each have "analysis.R"), and
  # the per-paper summary_table split below must not let one paper's
  # groundhog/checkpoint call count toward another's.
  r_text_by_paper <- list()

  collected <- lapply(seq_along(checked_files$file_location), \(i) {
    the_file <- checked_files[i, ]
    the_file$checked <- TRUE
    pb_code$tick(1, list(what = the_file$file_name))

    tryCatch({
      # A file left out by a download limit is not read from the web instead
      # (#699); the reason becomes its error
      if (!is.na(limit_refused[i])) stop(limit_refused[i], call. = FALSE)
      # access via URL if not local: fetched into a temporary file that stops
      # at max_file_size (#699)
      fetched_copy <- is.na(the_file$file_location)
      if (!fetched_copy) {
        file_path <- the_file$file_location
      } else {
        file_path <- .code_fetch_capped(the_file$file_url, the_file$file_name,
                                        max_file_size = max_file_size,
                                        skip_on_api_limit = skip_on_api_limit)
        fetched_copy <- !identical(file_path, the_file$file_url)
      }
      # a file over max_code_size is listed with the reason, not read (#700)
      code_bytes <- suppressWarnings(file.size(file_path))
      if (isTRUE(code_bytes > max_code_size * 1024^2)) {
        if (fetched_copy) unlink(file_path)
        stop(sprintf("it was not checked, because it is %s, more than max_code_size (%s MB)",
                     .cap_size_str(code_bytes), .cap_num(max_code_size)), call. = FALSE)
      }
      # nor is a file whose content is no code: binary, compressed, an image,
      # an HTML page (#700). A .jasp or notebook is not tested here: a .jasp
      # is not read at all, and a notebook is read as JSON.
      if (!is.na(.lfs_pointer_size(file_path))) {
        if (fetched_copy) unlink(file_path)
        stop(paste("it was not checked, because it is a Git LFS pointer: the repository holds a",
                   "small text file in place of the file itself, which was not deposited"), call. = FALSE)
      }
      if (!grepl("\\.ipynb$", the_file$file_name, ignore.case = TRUE)) {
        not_text <- .code_not_text(file_path)
        if (!is.na(not_text)) {
          if (fetched_copy) unlink(file_path)
          stop(sprintf("it was not checked, because %s", not_text), call. = FALSE)
        }
      }

      # read in files
      is_rmd <- grepl("\\.rmd$", the_file$file_name, ignore.case = TRUE)
      # .qmd is Quarto, and (unlike .Rmd) explicitly polyglot: code_lang()'s
      # .qmd_lang() has already read its declared/inferred engine (issue
      # #180), so which extractor runs here follows THAT, not the extension --
      # a Python-engine .qmd purled with code_extract_r()/knitr::purl() would
      # silently yield nothing, since purl() only recovers ```{r} chunks.
      is_qmd <- grepl("\\.qmd$", the_file$file_name, ignore.case = TRUE)
      is_qmd_py <- is_qmd && identical(the_file$language, "Python")
      # A .ipynb is JSON, not a text script: its source lives in the `source`
      # array of each code cell, so it needs extracting before any text-based
      # check can read it -- the same treatment .Rmd/.qmd get above. This
      # holds whatever kernel the notebook declares (code_lang() has already
      # read that from the file), so an R notebook is extracted here and then
      # checked as R. (The OUTPUTS a notebook also stores are read separately,
      # by read_stat_tables() in reproducibility_check.)
      is_ipynb <- grepl("\\.ipynb$", the_file$file_name, ignore.case = TRUE)
      if (is_rmd || (is_qmd && !is_qmd_py)) {
        file_lines <- code_extract_r(file_path)
      } else if (is_qmd_py) {
        file_lines <- code_extract_qmd_py(file_path)
      } else if (is_ipynb) {
        file_lines <- code_extract_py(file_path)
      } else {
        file_lines <- code_read(file_path)
      }
      if (fetched_copy) unlink(file_path)
      # A JAGS or BUGS model saved with an .R ending ("model {" first, as
      # .repro_is_jags_model() reads it) is no R code: it was reported as R that
      # does not parse (mp2017840's bglmm.R, #695 point 29)
      if (identical(the_file$language, "R") && !is_rmd && !is_qmd &&
          .repro_is_jags_model(file_lines, the_file$file_name))
        stop(paste("it was not checked, because it is a JAGS or BUGS model saved with an .R",
                   "ending, not R code"), call. = FALSE)

      # Side-collect R text for the version-pinning scan after this loop
      # (.code_version_pin_check()'s groundhog/checkpoint detection), keyed
      # by paper_id first so file_name collisions across papers in a
      # paperlist cannot leak one paper's pin into another's. <<- since this
      # is inside lapply()'s own function scope.
      # Appended, not set by file name: of two same-named R files only the
      # last was kept, and a missing paper id (NA) was never found again, so
      # only the last such file was scanned (U89).
      if (the_file$language == "R") {
        pid_here <- if ("paper_id" %in% names(the_file))
          as.character(the_file$paper_id) else "_all"
        if (is.na(pid_here)) pid_here <- "_NA"
        lst <- r_text_by_paper[[pid_here]] %||% list()
        lst[[length(lst) + 1L]] <- file_lines
        names(lst)[length(lst)] <- the_file$file_name
        r_text_by_paper[[pid_here]] <<- lst
      }

      # try to parse R-type code; NA (not assessed) for other languages
      the_file$parse_error <- NA
      the_file$parse_error_msg <- NA_character_
      if (the_file$language == "R") {
        parse_check <- code_parse_r(text = file_lines)
        the_file$parse_error <- parse_check$error
        the_file$parse_error_msg <- parse_check$msg
      }

      # Create a comment-less version, per language
      file_nc <- code_remove_comments(file_lines, the_file$language)

      # get absolute paths based on grepl (on non-comment lines)
      absolute_paths <- code_abs_path(file_nc)
      the_file$code_abs_path <- nrow(absolute_paths)
      # Join with " | " (not "\n"): a path can contain spaces, and a newline
      # separator is collapsed to a space downstream (in reports / CSVs), which
      # would fragment a space-containing path into unreadable pieces. " | " is
      # an unambiguous, single-line-safe delimiter.
      the_file$absolute_paths <- paste(absolute_paths$abs_path,
                                       collapse = " | ")

      # get setwd() calls (R only; the construct is R's). Same " | " delimiter
      # as absolute_paths above, for the same single-line-safe reason.
      setwd_calls <- if (the_file$language == "R")
        code_setwd(file_nc) else
        data.frame(setwd_call = character(0), line = integer(0))
      the_file$code_setwd <- nrow(setwd_calls)
      the_file$setwd_calls <- paste(setwd_calls$setwd_call, collapse = " | ")

      # get install.packages() calls (R only; same reasoning/delimiter as
      # setwd() above -- see code_install_packages()).
      install_packages_calls <- if (the_file$language == "R")
        code_install_packages(file_nc) else
        data.frame(install_packages_call = character(0), line = integer(0))
      the_file$code_install_packages <- nrow(install_packages_calls)
      the_file$install_packages_calls <-
        paste(install_packages_calls$install_packages_call, collapse = " | ")

      # Find lines where libraries/imports/includes are loaded
      library_lines <- code_library_lines(file_nc, the_file$language, comments_removed = TRUE)

      # If at most 3 lines are between the import statements, we consider it OK
      the_file$library_lines <- nrow(library_lines)
      if (nrow(library_lines) > 1) {
        # the lines over which a call in brackets goes on belong to it
        # (Python's `from x import (`, R's `p_load(`); none goes on past the next
        open_call <- switch(the_file$language,
          R = "\\b(library|require|p_load)\\s*\\(",
          Python = "^\\s*from\\s+[A-Za-z_][A-Za-z0-9_.]*\\s+import\\s*\\(", "(?!)")
        parts <- split(seq_along(file_nc), cumsum(grepl(open_call, file_nc, perl = TRUE)))
        open_lines <- unlist(lapply(parts, \(i)
          i[.code_open_calls(file_nc[i], open_call, max_lines = 100L)$lines]))
        the_file$library_max_between <-
          max(diff(sort(union(library_lines$line, open_lines)))) - 1L
      } else {
        the_file$library_max_between <- NA_integer_
      }

      # Names of the packages/libraries loaded, for cataloguing and for a
      # requirements.txt. Stored comma-joined (like absolute_paths above);
      # non-R languages return none. Sorted + de-duplicated per file.
      pkgs <- code_library_names(file_nc, the_file$language, comments_removed = TRUE)$package |>
        unique() |> sort()
      the_file$packages_n <- length(pkgs)
      the_file$packages <- paste(pkgs, collapse = ", ")

      # Get statistics about lines of code and comments
      line_stats <- code_line_stats(file_lines, the_file$language)
      the_file$comment_lines <- line_stats$comment_lines
      the_file$code_lines <- line_stats$code_lines
      the_file$percentage_comment <- line_stats$percent_comments
      the_file$has_docstring <- line_stats$has_docstring

      # the files the code reads, and those it writes or downloads; which
      # of the files it reads are missing is decided after every script is
      # read (.code_missing_files()), as another script may make them (#648)
      the_file$loaded_refs <- paste(code_file_refs(file_nc, the_file$language, comments_removed = TRUE),
                                    collapse = "\u001f")
      the_file$files_written <- paste(unique(code_file_refs(file_nc, the_file$language, writes_only = TRUE,
                                                            comments_removed = TRUE)),
                                      collapse = ", ")
      # downloads or unpacks files it does not name (#648)
      the_file$fetches_unnamed <- .code_fetches_unnamed(file_nc, the_file$language)

      return(the_file)
    },
    error = \(e) {
      the_file$error = e$message
      return(the_file)
    })
  }) # end of loop over code files

  collected_df <- dplyr::bind_rows(collected)
  # When every repository was gated (nothing analysed), `collected` is empty and
  # `collected_df` has no columns to join on. Seed the per-file analysis columns as
  # NA so the reporting below still finds them; all files are simply unchecked.
  if (ncol(collected_df) == 0) {
    analysis_cols <- c("checked", "parse_error", "parse_error_msg",
                       "code_abs_path", "absolute_paths",
                       "code_setwd", "setwd_calls",
                       "code_install_packages", "install_packages_calls",
                       "library_lines",
                       "library_max_between", "packages_n", "packages",
                       "comment_lines", "code_lines",
                       "percentage_comment", "has_docstring",
                       "loaded_refs", "files_written", "fetches_unnamed",
                       "loaded_files_missing",
                       "loaded_files_missing_names", "loaded_files_fetched_names", "error")
    for (col in analysis_cols)
      if (!col %in% names(code_files)) code_files[[col]] <- NA
  } else {
    # `collected` holds one row per checked file (the error path returns its
    # row too), so `collected_df` already is checked_files plus the analysis
    # columns. Do NOT left_join it back onto code_files by the original
    # columns: the download step above updates file_location in
    # checked_files, so every downloaded file would mismatch on that key and
    # get all-NA analysis columns (absolute paths and missing files then
    # vanish from the report).
    #
    # Listed-but-unanalysed files (JASP) are not in `collected`, so append them
    # back: bind_rows fills their analysis columns with NA, and `checked` is
    # set FALSE below. Without this they would vanish from the file listing.
    unchecked <- code_files[!code_files$language %in% checked_langs, , drop = FALSE]
    code_files <- dplyr::bind_rows(collected_df, unchecked)
  }
  code_files <- .code_missing_files(code_files, all_files)
  code_files$checked[is.na(code_files$checked)] <- FALSE

  ## code files not checked, each with the reason (#700) ----
  # Before, such a file was in the table with empty cells, or not at all: a
  # file over a limit, one that could not be read or is no code, a JASP file,
  # and code in a language metacheck recognises but does not check (Julia,
  # jamovi, NetLogo).
  shown_path <- function(df) {
    p <- df$file_path %||% df$file_name
    ifelse(is.na(p) | !nzchar(p), df$file_name, p)
  }
  err <- code_files$error %||% rep(NA_character_, nrow(code_files))
  nc_reason <- ifelse(!is.na(err), err,
                      ifelse(code_files$language %in% "JASP",
                             "JASP files are listed, not checked: a .jasp file is a binary archive",
                             NA_character_))
  not_checked <- data.frame(
    File = c(shown_path(code_files)[!is.na(nc_reason)], shown_path(other_lang)),
    Reason = c(nc_reason[!is.na(nc_reason)],
               sprintf("%s code is recognised, but not checked", other_lang$language)))
  not_checked <- not_checked[!duplicated(not_checked), , drop = FALSE]
  n_nc <- nrow(not_checked)
  summary_not_checked <- if (n_nc) sprintf(
    "%d code file%s %s not checked; the report names %s and says why.",
    n_nc, plural(n_nc), plural(n_nc, "was", "were"), plural(n_nc, "it", "them"))
  report_not_checked <- if (n_nc) c(
    "#### Code files not checked",
    sprintf("We did not check %d code file%s, for the reason given with each:", n_nc, plural(n_nc)),
    scroll_table(not_checked, maxrows = 5))

  # Reporting ----

  # A file that was not read supports no "none were found": say how many were
  # read, as for the missing files below (#648)
  n_code <- nrow(code_files)
  n_ok <- sum(is.na(nc_reason))
  none_found <- function(all_read, some_read) {
    if (n_ok == n_code) return(all_read)
    if (n_ok == 0) return("None of the code files could be read, so this was not checked.")
    if (!grepl("%", some_read, fixed = TRUE)) return(some_read)
    sprintf(some_read, n_ok, n_code)
  }

  ## library ----
  # vapply(), not sapply(): sapply() on a zero-length input (every checked
  # file errored before ever setting library_max_between -- e.g. every
  # download in the batch failed, confirmed live 2026-08-31 against a real
  # corpus run hitting a genuinely exhausted Dryad rate limit) silently
  # returns list() instead of logical(0), and code_files$file_name[list()]
  # then throws "invalid subscript type 'list'" -- a real crash that took
  # down an entire batch of an unattended corpus run. vapply()'s explicit
  # FUN.VALUE always returns the declared type, empty input included.
  library_sep <- vapply(code_files$library_max_between > 3, isTRUE, logical(1))
  library_issue <- code_files$file_name[library_sep]
  if (length(library_issue) == 0) {
    report_library <- paste(
      "Best programming practice is to load all required libraries/imports in one block near the top of the code.",
      none_found("In all code files, libraries/imports were loaded in one block.",
                 "In the %d of %d code files we could read, libraries/imports were loaded in one block."))
    summary_library <- if (n_ok > 0 || n_code == 0) none_found(
      "All libraries/imports were loaded in one block.",
      "In the %d of %d code files we could read, libraries/imports were loaded in one block.")
    report_table_library <- NULL
  } else {
    report_library <- sprintf(
      "Best programming practice is to load all required libraries/imports in one block near the top of the code. In %d code file%s, libraries/imports were at multiple places (i.e., with more than 3 non-comment lines in between).",
      length(library_issue), plural(length(library_issue))   # "1 code files" (U82)
    )
    summary_library <- sprintf(
      "Libraries/imports were loaded in multiple places in %s.",
      paste(library_issue, collapse = ", ")
    )
  }

  ## absolute paths ----
  # which() throughout: an unchecked/errored file has NA analysis values, and
  # indexing by `NA > 0` would inject phantom NA entries into the issue lists
  # (inflating their length and filling the report tables with NA rows).
  absolute_issues <- code_files$file_name[which(code_files$code_abs_path > 0)]
  if (length(absolute_issues) == 0) {
    report_absolute <- paste(
      "Best programming practice is to use relative file paths (e.g., './files') instead of absolute file paths (e.g., 'C://Lakens/project_dir/files') as these folder names do not exist on other computers.",
      none_found("No absolute file paths were found in any of the code files.",
                 "No absolute file paths were found in the %d of %d code files we could read."))
    summary_absolute <- "No absolute file paths were found."
    report_table_absolute <- NULL
  } else {
    report_absolute <- sprintf(
      "Best programming practice is to use relative file paths (e.g., './files') instead of absolute file paths (e.g., 'C://Lakens/project_dir/files') as these folder names do not exist on other computers. The following absolute file paths were found in %d code file%s. However, some of these may be false positives, such as a path inside a Docker container, or a piece of a path that the code adds to a folder. ",
      length(absolute_issues),
      plural(length(absolute_issues))
    )
    summary_absolute <- "Absolute file paths were found."
    cols <- c("file_name", "absolute_paths")
    report_table_absolute <- code_files[which(code_files$code_abs_path > 0), cols]
    colnames(report_table_absolute) <- c("File name", "Absolute paths found")
  }

  ## setwd() ----
  # which() (not logical indexing) for the same NA-safety reason as above.
  setwd_issues <- if ("code_setwd" %in% names(code_files))
    code_files$file_name[which(code_files$code_setwd > 0)] else character(0)
  if (length(setwd_issues) == 0) {
    report_setwd <- paste(
      "Best programming practice is to avoid `setwd()` in analysis code: it hardcodes an assumption about the working directory (often an absolute path on the author's own machine), so the code can break when run anywhere else. Keep the working directory as the caller sets it and use relative paths.",
      none_found("No `setwd()` calls were found in any of the code files.",
                 "No `setwd()` calls were found in the %d of %d code files we could read."))
    summary_setwd <- "No setwd() calls were found."
    report_table_setwd <- NULL
  } else {
    report_setwd <- sprintf(
      "Best programming practice is to avoid `setwd()` in analysis code: it hardcodes an assumption about the working directory (often an absolute path on the author's own machine), so the code can break when run anywhere else. Keep the working directory as the caller sets it and use relative paths. `setwd()` calls were found in %d code file%s.",
      length(setwd_issues),
      plural(length(setwd_issues))
    )
    summary_setwd <- "setwd() calls were found."
    cols <- c("file_name", "setwd_calls")
    report_table_setwd <- code_files[which(code_files$code_setwd > 0), cols]
    colnames(report_table_setwd) <- c("File name", "setwd() calls found")
  }

  ## install.packages() ----
  # which() (not logical indexing) for the same NA-safety reason as above.
  install_packages_issues <- if ("code_install_packages" %in% names(code_files))
    code_files$file_name[which(code_files$code_install_packages > 0)] else character(0)
  if (length(install_packages_issues) == 0) {
    report_install_packages <- paste(
      "Best programming practice is to avoid `install.packages()` in analysis code: it installs software on whoever runs the script without asking, which is at minimum disruptive (an unexpected install, network access, a package version the author never tested against) and at worst a security risk if it points at an untrusted repository. Document required packages instead (a README, or a list of them: an `renv.lock`/`DESCRIPTION` for R, a `requirements.txt` for Python).",
      none_found("No `install.packages()` calls were found in any of the code files.",
                 "No `install.packages()` calls were found in the %d of %d code files we could read."))
    summary_install_packages <- "No install.packages() calls were found."
    report_table_install_packages <- NULL
  } else {
    report_install_packages <- sprintf(
      "Best programming practice is to avoid `install.packages()` in analysis code: it installs software on whoever runs the script without asking, which is at minimum disruptive (an unexpected install, network access, a package version the author never tested against) and at worst a security risk if it points at an untrusted repository. Document required packages instead (a README, or a list of them: an `renv.lock`/`DESCRIPTION` for R, a `requirements.txt` for Python). `install.packages()` calls were found in %d code file%s.",
      length(install_packages_issues),
      plural(length(install_packages_issues))
    )
    summary_install_packages <- "install.packages() calls were found."
    cols <- c("file_name", "install_packages_calls")
    report_table_install_packages <- code_files[which(code_files$code_install_packages > 0), cols]
    colnames(report_table_install_packages) <- c("File name", "install.packages() calls found")
  }

  ## Comments ----
  # Only files we actually read can support a claim about comments. A paper with
  # only listed-but-unanalysed files (JASP) would otherwise be told "all your
  # code files had comments" about files that were never opened.
  n_analysed <- sum(!is.na(code_files$percentage_comment))
  comment_issue <- code_files$file_name[which(code_files$percentage_comment == 0)]
  # Of the zero-comment files, how many are Python files that DO carry a
  # docstring? code_remove_comments()'s Python branch deliberately never
  # strips a triple-quoted string as a comment (see that function's own
  # comment, and .code_has_docstring()'s), so a Python file documented ONLY
  # via docstrings still reads 0% comments here -- confirmed against a real
  # corpus: 71.4% of zero-comment-flagged Python files there had a docstring.
  # This does not change percentage_comment itself, only the wording of the
  # report so a reader does not conclude such a file "has no documentation."
  zero_rows <- which(code_files$percentage_comment == 0)
  n_docstring_only <- if ("has_docstring" %in% names(code_files)) sum(
    code_files$language[zero_rows] == "Python" &
      !is.na(code_files$has_docstring[zero_rows]) &
      code_files$has_docstring[zero_rows], na.rm = TRUE) else 0L
  if (n_analysed == 0) {
    report_comments <- "Best programming practice is to add comments to code, to explain what the code does (to yourself in the future, or peers who want to re-use your code). None of the files found could be checked for comments."
    summary_comments <- "No code files could be checked for comments."
  } else if (length(comment_issue) == 0) {
    summary_comments <- none_found("All your code files had comments.",
                                   "The %d of %d code files we could read had comments.")
    report_comments <- paste("Best programming practice is to add comments to code, to explain what the code does (to yourself in the future, or peers who want to re-use your code).", summary_comments)
  } else {
    docstring_note <- if (n_docstring_only > 0) sprintf(
      " Note: in Python code, only `#` comments are counted. Of these files, %d Python file%s %s text in triple quotes (`\"\"\"...\"\"\"`), such as a docstring, which is not counted.",
      n_docstring_only, plural(n_docstring_only), plural(n_docstring_only, "has", "have")
    ) else ""
    # the text around the code is not read, so it cannot count as comments
    document_note <- if (any(grepl("\\.(rmd|qmd|ipynb)$", comment_issue, ignore.case = TRUE)))
      " In R Markdown, Quarto and notebook files, only comments inside the code are counted, not the text around it." else ""
    report_comments <- paste0(
      "Best programming practice is to add comments to code, to explain what the code does (to yourself in the future, or peers who want to re-use your code).",
      sprintf(" %d code file%s had no comments: %s.", length(comment_issue), plural(length(comment_issue)),
              paste(comment_issue, collapse = ", ")),
      docstring_note, document_note)
    summary_comments <- sprintf(
      "%d code file%s (%s) had no comments.",
      length(comment_issue),
      plural(length(comment_issue)),
      paste(comment_issue, collapse = ", ")
    )
  }

  ## Missing files ----
  missingfiles_issue <- code_files$file_name[which(code_files$loaded_files_missing > 0)]
  # Only the code files that were read count for "all present": a file that
  # did not parse or was not downloaded was not looked at (#648, "all files
  # present" for code the check could not look at, 7 preprints)
  n_read <- sum(!is.na(code_files$loaded_files_missing %||% NA))
  if (length(missingfiles_issue) == 0) {
    summary_missingfiles <- if (n_read == 0) NULL else if (n_read == n_code)
      "All files that the code loads by name (web addresses left out) were present in the repository." else
      sprintf("All files loaded by name (web addresses left out) in the %d of %d code files we could read were present in the repository.",
              n_read, n_code)
    report_missingfiles <- summary_missingfiles %||%
      "We could not read any code file, so we could not check which files the code loads."
    report_table_files_missing <- NULL
  } else {
    # a file that several scripts of a paper load is one missing file (known by
    # its name alone, as in the table below)
    n_missing <- sum(vapply(split(code_files$loaded_files_missing_names, paste(code_files$paper_id)), \(x)
      length(unique(tolower(unlist(strsplit(x[!is.na(x)], ", ", fixed = TRUE))))), integer(1)))
    summary_missingfiles <- sprintf(
      "%d file%s loaded in the code %s missing in the repository.",
      n_missing, plural(n_missing), plural(n_missing, "was", "were")
    )

    report_missingfiles <- sprintf(
      "The scripts load files, but %d script%s loaded %d file%s that could not be automatically identified in the same repository as the script (a file you share in another repository is listed here too).%s Check whether the following files are available, so that others can run your code:",
      length(missingfiles_issue),
      plural(length(missingfiles_issue)),
      n_missing,
      plural(n_missing),
      # a file may be in a folder that was not listed (#681)
      if (is.null(not_listed$report)) "" else
        " This may be because a repository was listed only in part or not at all (see Repositories not listed in full above)."
    )

    rows <- which(code_files$loaded_files_missing > 0)
    cols <- c("file_name", "loaded_files_missing_names")
    report_table_files_missing <- code_files[rows, cols]
    colnames(report_table_files_missing) <- c("File name", "Missing Files")
  }
  # files not in the deposit that code of the paper may download or unpack
  fetched <- code_files$loaded_files_fetched_names %||% rep(NA_character_, n_code)
  fetched <- unique(unlist(strsplit(fetched[!is.na(fetched) & nzchar(fetched)], ",\\s*")))
  if (length(fetched)) {
    fetched_text <- sprintf(paste(
      "%d file%s the code reads %s not in the repository, but the code downloads or unpacks files",
      "without naming them (such as <code>osf_download()</code> or <code>unzip()</code>), so %s may be",
      "made by it and %s not counted as missing: %s."),
      length(fetched), plural(length(fetched)), plural(length(fetched), "is", "are"),
      plural(length(fetched), "it", "they"), plural(length(fetched), "is", "are"),
      paste0(paste(utils::head(fetched, 10), collapse = ", "),
             if (length(fetched) > 10) sprintf(", and %d more", length(fetched) - 10) else ""))
    if (!length(missingfiles_issue)) {
      summary_missingfiles <- sub("^All files", "All other files", summary_missingfiles)
      report_missingfiles <- sub("^All files", "All other files", report_missingfiles)
    }
    summary_missingfiles <- c(summary_missingfiles, fetched_text)
    report_missingfiles <- paste(c(report_missingfiles, fetched_text), collapse = " ")
  }
  # Files the code reads are missing, and the authors deposited raw data in a
  # sequence or expression archive (#660): in 16 papers (13 BES, 3 medRxiv)
  # the missing files were never the archive's own files, and in 11 they
  # included tables a processing pipeline makes from them (OTU, ASV and count
  # tables, alignments, genotype files). File names cannot tell which ones,
  # so the sentence is conditional.
  if (length(missingfiles_issue) && is.data.frame(archive_deposits) && nrow(archive_deposits)) {
    ids <- unique(code_files$paper_id[which(code_files$loaded_files_missing > 0)] %||% character(0))
    ad <- archive_deposits[archive_deposits$paper_id %in% ids | !length(ids), , drop = FALSE]
    if (nrow(ad)) {
      lead <- if (isTRUE(attr(archive_deposits, "standalone"))) {
        "This check includes raw data in %s."
      } else {
        "The paper deposited raw data in %s."
      }
      arch_txt <- sprintf(paste(
        lead,
        "If some of these files were made from those raw data by a processing",
        "pipeline (for example OTU, ASV or count tables, alignments, or genotype files), deposit them as well, so the",
        "analysis can be rerun without the pipeline."),
        paste(sprintf("%s: %s", ad$archive, ad$accession), collapse = "; "))
      summary_missingfiles <- c(summary_missingfiles, arch_txt)
      report_missingfiles <- paste(c(report_missingfiles, arch_txt), collapse = " ")
    }
  }

  ## set up table of code file links ----
  # Named vector, not a positional c(...) assignment: if a checked language
  # errors on every one of its files (e.g. all unreadable/undecodable), the
  # analysis columns below can be genuinely absent from code_files rather than
  # just NA-filled, and a positional names() assignment would then mismatch
  # length and error. Labelling only the columns actually present keeps this
  # safe regardless of which analysis columns survived.
  col_labels <- c(
    file_name             = "File Name",
    percentage_comment    = "% Comments",
    loaded_files_missing  = "Missing Files",
    code_abs_path         = "Absolute Paths",
    library_max_between   = "Code Between Libraries"
  )
  cols <- c(names(col_labels), "file_url", "file_path") |> intersect(names(code_files))
  # drop = FALSE: with file_name as the only column left, the selection became
  # a vector and `$` below stopped (#759)
  report_table <- unique(code_files[, cols, drop = FALSE])
  # A file without a web address (a local folder) is shown by its path in the
  # folder: link() gives NA without an address, which left the column empty,
  # and a path tells apart same-named files (__init__.py in every package).
  shown <- report_table$file_path %||% report_table$file_name
  shown[is.na(shown) | !nzchar(shown)] <- report_table$file_name[is.na(shown) | !nzchar(shown)]
  url <- report_table$file_url %||% rep(NA_character_, nrow(report_table))
  report_table$file_name <- dplyr::coalesce(link(url, report_table$file_name), shown)
  report_table$file_url <- NULL
  report_table$file_path <- NULL
  # Unanalysed files (JASP) have no comment percentage; sprintf() would print a
  # literal "NA%" for them, so show an empty cell instead.
  if ("percentage_comment" %in% names(report_table)) {
    report_table$percentage_comment <- ifelse(
      is.na(report_table$percentage_comment), "",
      sprintf("%.0f%%", report_table$percentage_comment * 100)
    )
  }
  names(report_table) <- col_labels[names(report_table)]

  ## Parsable Code ----
  parse_issues <- sum(code_files$parse_error, na.rm = TRUE)
  if (parse_issues == 0) {
    report_parse <- none_found(
      "All R-type code files (.R, .Rmd, .qmd) could be read in. There were no parsing issues.",
      "No parsing issues were found in the R-type code files we could read.")
    summary_parse <- "No parsing issues of R-type files were found."
    report_table_parse <- NULL
  } else {
    report_parse <- sprintf(
      "We encountered parsing issues when trying to read in R-type code files. The following errors were found in %d code file%s (for .Rmd, .qmd and notebook files, the line number counts the lines of R code taken out of the file, not the lines of the file itself):",
      parse_issues,
      plural(parse_issues)
    )
    summary_parse <- "Parsing issues of R-type files were found."
    cols <- c("file_name", "parse_error_msg")
    report_table_parse <- code_files[code_files$parse_error %in% TRUE, cols]
    colnames(report_table_parse) <- c("File name", "Error Message")
  }

  ## Packages / dependencies ----
  # The sorted, de-duplicated union of the packages loaded by a set of files,
  # via the shared code_packages() helper (also used by convert_psychds()).
  pkg_union <- function(rows) code_packages(code_files$packages[rows])

  all_packages <- pkg_union(seq_len(nrow(code_files)))
  # JASP files get no section on the environment, so no text points to it
  jasp_only <- all(code_files$language %in% "JASP")
  if (length(all_packages) == 0) {
    report_packages <- paste0(
      "No packages/libraries were detected as loaded in the code files. (This check reads R and Python imports; other languages are not scanned for packages.)",
      if (!jasp_only) " Even when no imports are detected, it is good practice to record the exact package versions the analysis depended on — see \"Reproducible Environment\" below.")
    summary_packages <- "No packages/libraries were detected in the code."
  } else {
    report_packages <- sprintf(
      "The code files load %d distinct package%s/librar%s: %s. These are the names found in the source (no version information is available from static analysis).",
      length(all_packages), plural(length(all_packages)),
      if (length(all_packages) == 1) "y" else "ies",
      paste(all_packages, collapse = ", ")
    )
    summary_packages <- sprintf(
      "The code loaded %d distinct package%s.",
      length(all_packages), plural(length(all_packages))
    )
  }

  ## Reproducible environment (version pinning) ----
  # Was the R version / package set actually PINNED anywhere (renv.lock,
  # a sessionInfo() dump, or a groundhog/checkpoint date-pin call)? Static
  # analysis only -- see .code_version_pin_check()'s own roxygen for what
  # each mechanism does and does not establish.
  version_pin <- .code_version_pin_check(
    # unname(): the names of the list must stay the file names
    all_files, code_text_list = unlist(unname(r_text_by_paper), recursive = FALSE),
    max_file_size = max_file_size, max_download_size = max_download_size,
    cache = cache, skip_on_api_limit = skip_on_api_limit,
    max_files_per_repo = max_files_per_repo)
  # Splice resolved locations back into all_files so the per-paper re-check
  # below (summary_table$code_version_pinned) finds every candidate file
  # already local and downloads nothing a second time.
  # Each location goes to its own row, in order: match() by file name gave
  # every same-named file's location to the first row only (U89).
  if (length(version_pin$file_location) > 0) {
    loc_names <- names(version_pin$file_location)
    for (nm in unique(loc_names)) {
      rows <- which(all_files$file_name == nm)
      locs <- version_pin$file_location[loc_names == nm]
      k <- seq_len(min(length(rows), length(locs)))
      ok <- !is.na(locs[k]) & nzchar(locs[k])
      all_files$file_location[rows[k][ok]] <- locs[k][ok]
    }
  }

  # R advice for R code, Python advice for Python code. The R part was also
  # shown for code in neither language, so a deposit of SAS, MATLAB or SPSS
  # code was told to add an renv.lock (#648, K2c); it gets a note on its own
  # software instead (below).
  code_langs <- code_files$language
  show_r <- "R" %in% code_langs
  other_langs <- setdiff(unique(code_langs[!is.na(code_langs)]), c("R", "Python", "JASP"))
  if (!version_pin$pinned) {
    report_version_pin <- "No `renv.lock` file, `sessionInfo()`/`session_info()` record, or `groundhog`/`checkpoint` date-pin call was found anywhere in the repository. Without one of these, the exact R and package versions used for the analysis may not be recoverable, and package versions may drift between when this analysis was run and any later reproduction attempt. Consider depositing an `renv.lock` (via the `renv` package), a `sessionInfo()` text dump, or a `groundhog` date-pin alongside the code."
    summary_version_pin <- "No pinned R/package environment (renv.lock, sessionInfo(), or groundhog/checkpoint) was found. Consider adding a solution to improve computational reproducibility."
    report_table_version_pin <- NULL
  } else {
    # a README or session file that names the R version, but lists no packages
    si_files <- unique(version_pin$sessioninfo_files)
    r_only <- nrow(version_pin$session_packages) == 0 && length(si_files) > 0
    mech_labels <- c(renv.lock = "an `renv.lock` file",
                     sessionInfo = if (!r_only) "a `sessionInfo()` record" else sprintf(
                       "the R version named in `%s` (no package versions are listed there)",
                       paste(basename(si_files), collapse = "`, `")),
                     groundhog = "a `groundhog` date-pin", checkpoint = "a `checkpoint` date-pin")
    found_txt <- paste(mech_labels[version_pin$mechanisms], collapse = ", ")
    rv_txt <- if (length(version_pin$r_versions) > 0)
      sprintf(" Declared R version%s: %s.", plural(length(version_pin$r_versions)),
             paste(version_pin$r_versions, collapse = ", ")) else ""
    report_version_pin <- paste0(
      "The repository pins its analysis environment via ", found_txt, ".", rv_txt,
      if (nrow(version_pin$renv_packages) > 0) sprintf(
        " The `renv.lock` file%s lock%s %d package version%s.",
        plural(length(version_pin$renv_files)),
        if (length(version_pin$renv_files) == 1) "s" else "",
        nrow(version_pin$renv_packages), plural(nrow(version_pin$renv_packages))) else "",
      if (nrow(version_pin$session_packages) > 0) sprintf(
        " The `sessionInfo()` record lists %d package version%s.",
        # the same record is often pasted into several scripts
        nrow(unique(version_pin$session_packages[c("package", "version")])),
        plural(nrow(unique(version_pin$session_packages[c("package", "version")])))) else "",
      if (nrow(version_pin$pin_dates) > 0) sprintf(
        " Date%s the packages are pinned to: %s.",
        plural(length(unique(version_pin$pin_dates$date))),
        paste(sort(unique(version_pin$pin_dates$date)), collapse = ", ")) else "")
    summary_version_pin <- sprintf(
      "A pinned R/package environment was found (%s).",
      paste(ifelse(version_pin$mechanisms == "sessionInfo" & r_only,
                   paste("R version in", paste(basename(si_files), collapse = ", ")),
                   version_pin$mechanisms), collapse = ", "))
    report_table_version_pin <- if (nrow(version_pin$renv_packages) > 0) {
      tb <- version_pin$renv_packages[, c("file_name", "package", "version", "source")]
      colnames(tb) <- c("Lockfile", "Package", "Version", "Source")
      tb
    } else NULL
  }
  if (!show_r) {
    report_version_pin <- summary_version_pin <- character(0)
    report_table_version_pin <- NULL
  }
  if ("Python" %in% code_langs) {
    if (version_pin$python_pinned) {
      py_files <- paste0("`", version_pin$python_files, "`", collapse = ", ")
      report_version_pin <- c(report_version_pin, sprintf(
        "The repository lists the Python packages the code needs in %s.", py_files))
      summary_version_pin <- c(summary_version_pin, sprintf(
        "A list of Python packages was found (%s).",
        paste(basename(version_pin$python_files), collapse = ", ")))
    } else {
      report_version_pin <- c(report_version_pin, "No list of the Python packages the code needs (a `requirements.txt`, `environment.yml`, `Pipfile.lock`, `poetry.lock`, `uv.lock` or `pyproject.toml`) was found anywhere in the repository. Without one, the package versions used for the analysis may not be recoverable, and they may drift between when this analysis was run and any later reproduction attempt. Consider depositing a `requirements.txt` that lists each package with its version (for example the output of `pip freeze`).")
      summary_version_pin <- c(summary_version_pin, "No list of Python package versions (requirements.txt or similar) was found. Consider adding one to improve computational reproducibility.")
    }
  }
  if (length(other_langs)) {
    lang_txt <- paste(other_langs, collapse = " and ")
    report_version_pin <- c(report_version_pin, sprintf(paste(
      "The repository holds %s code. State the version of %s used in the README, and list any",
      "add-ons the code needs (for Stata, the user-written commands installed with `ssc install`;",
      "for MATLAB, the toolboxes), so that readers can run the code with the same software."),
      lang_txt, lang_txt))
  }
  report_version_pin <- paste(report_version_pin, collapse = "\n\n")
  env_pinned <- .code_env_pinned(version_pin, code_langs)

  ## merge packages and failed downloads into the manifest, one file per paper ----
  # code_check downloads its own subset of files (predownload + the catch-up
  # pass above), separately from data_check's download and its `files`
  # manifest section -- a code file data_check never wanted (e.g. download =
  # "none" there) can still fail here, so this is the only place those
  # failures are ever recorded. Deduplicated by (repo_url, file_name): the
  # same file can be attempted twice (once in .code_predownload(), again by
  # the catch-up pass above) if it failed the first time and file_location is
  # still NA. A file that a later attempt did get is left out, unless another
  # file of that name was not read.
  if (!is.null(code_failed_files) && nrow(code_failed_files) > 0) {
    key <- paste(code_failed_files$repo_url, code_failed_files$file_name)
    row_key <- paste(code_files$repo_url, code_files$file_name)
    was_read <- code_files$language %in% checked_langs & is.na(err)
    code_failed_files <- code_failed_files[
      !duplicated(key) & !key %in% setdiff(row_key[was_read], row_key[!was_read]), ]
  }
  # code_check() is called ONCE per module_run() -- for a paperlist (e.g. one
  # batch of a corpus run), all_packages/code_failed_files hold every paper's
  # rows together, not one paper's. Split by paper_id (same pattern as
  # pkg_counts/pin_by_paper above) and merge each paper's own manifest
  # separately -- a plain single write here would collapse every paper's
  # packages and failures into one file named after whichever paper happened
  # to be first (confirmed live 2026-09-07 during the Cooper corpus rerun: one
  # manifest ended up holding 46+ distinct repo_urls from dozens of papers).
  if (!is.null(manifest)) {
    pids <- if ("paper_id" %in% names(code_files) && nrow(code_files) > 0) {
      unique(code_files$paper_id)
    } else {
      pid <- paper_id(paper)
      if (length(pid) == 0) pid <- paper$paper_id %||% NA_character_
      pid
    }
    for (pid_i in pids) {
      pkgs_i <- if ("paper_id" %in% names(code_files) && nrow(code_files) > 0) {
        pkg_union(which(code_files$paper_id == pid_i))
      } else {
        all_packages
      }
      failed_i <- if (!is.null(code_failed_files) && nrow(code_failed_files) > 0 &&
                       "paper_id" %in% names(code_failed_files)) {
        code_failed_files[code_failed_files$paper_id %in% pid_i, , drop = FALSE]
      } else if (!is.null(code_failed_files) && length(pids) <= 1) {
        # No paper_id on the failed rows (e.g. a direct call with `files`
        # lacking that column) and only one paper in play: attribute them all
        # to it, same as the single-paper fallback everywhere else here.
        code_failed_files
      } else NULL

      if (length(pkgs_i) == 0 && (is.null(failed_i) || nrow(failed_i) == 0)) next

      path <- manifest
      if (!grepl("\\.json$", path, ignore.case = TRUE)) {
        pid_label <- if (!is.na(pid_i) && nzchar(pid_i %||% "")) pid_i else "manifest"
        path <- file.path(path, paste0(pid_label, ".manifest.json"))
      }
      files_failed_i <- if (!is.null(failed_i) && nrow(failed_i) > 0) {
        lapply(seq_len(nrow(failed_i)), function(i) list(
          file_name = failed_i$file_name[i],
          repo_url  = failed_i$repo_url[i],
          file_url  = failed_i$file_url[i],
          error     = failed_i$error[i]
        ))
      } else NULL
      # Filter(Negate(is.null), ...) before merging: jsonlite::toJSON()
      # renders a NULL list element as "{}" rather than dropping it (or
      # writing a real JSON null), which would otherwise make an absent
      # packages/files_failed section for THIS paper come back as an empty
      # object -- not NULL -- when re-read with fromJSON(simplifyVector =
      # FALSE). Same convention .data_check_write_manifest() already uses.
      tryCatch(
        manifest_merge(path, list(code = Filter(Negate(is.null), list(
          packages = if (length(pkgs_i) > 0) as.list(pkgs_i) else NULL,
          files_failed = files_failed_i,
          ddi_mapping = list(
            "code.packages" = "otherMat/software (loaded packages)",
            "code.files_failed" = "fileDscr/notes (code files whose download failed after retries)"
          )
        )))),
        error = function(e) NULL
      )
    }
  }

  # code files whose download failed: not checked (#667)
  failed_text <- .download_failed_text(code_failed_files)
  report <- c(
    "Below, we describe some best coding practices and give the results of automatic evaluation of these practices in the code files below. This check may miss things or produce false positives if your scripts are less typical.",
    failed_text$report,
    not_listed$report,
    scroll_table(report_table, maxrows = 5),
    report_not_checked,
    "#### Code Comments",
    report_comments,
    "#### Missing Files",
    report_missingfiles,
      scroll_table(report_table_files_missing, maxrows = 5),
    "#### Absolute Paths",
    report_absolute,
    scroll_table(report_table_absolute, maxrows = 5),
    "#### Working Directory (setwd)",
    report_setwd,
    scroll_table(report_table_setwd, maxrows = 5),
    "#### Package Installation (install.packages)",
    report_install_packages,
    scroll_table(report_table_install_packages, maxrows = 5),
    "#### Libraries / Imports",
    report_library,
    "#### Packages / Dependencies",
    report_packages,
    if (!jasp_only) "#### Reproducible Environment",
    report_version_pin,
    scroll_table(report_table_version_pin, maxrows = 10),
    "#### Parsable code",
    report_parse,
    scroll_table(report_table_parse)
  )

  # traffic_light ----
  # green only if no issues across all code files
  # parse_issues is a count, not a vector: length() on it is always 1, which
  # made green unreachable however clean the code was.
  # A green light means "we checked and found no issues", so it needs at least
  # one analysed file: a paper with only listed-but-unanalysed files (JASP) has
  # nothing to be green about.
  if (n_analysed == 0) {
    tl <- "na"
  } else if (length(missingfiles_issue) == 0 &&
      length(comment_issue) == 0 &&
      length(absolute_issues) == 0 &&
      length(setwd_issues) == 0 &&
      length(install_packages_issues) == 0 &&
      length(library_issue) == 0 &&
      parse_issues == 0 &&
      # asked of R and Python code only, as in the report
      (env_pinned || !any(c("R", "Python") %in% code_langs))) {
    tl <- "green"
  } else {
    tl <- "yellow"
  }
  # at least yellow when a repository was listed only in part or not at all, or
  # refused for its number of files: files went unchecked, so neither "no
  # issues" nor "nothing to check" holds (#681, #706)
  if ((!is.null(not_listed$summary) || nrow(count_refused)) && tl %in% c("na", "green")) tl <- "yellow"
  # nor is it green when a code file was not checked. A JAGS or BUGS model is
  # no R code, so it does not count, as a JASP file does not.
  if (tl == "green" && any(!is.na(err) & !grepl("JAGS or BUGS model", err, fixed = TRUE))) tl <- "yellow"

  # Aggregate by paper
  # Every code_* column below except code_n/code_checked is only set inside
  # the per-file try block earlier in this function, on a file that was
  # actually read -- absent from code_files entirely (not just NA-filled)
  # when every checked file errored before reaching that point, e.g. every
  # download in the batch failed (confirmed live 2026-08-31: unguarded
  # references here threw "In argument: `code_abs_path = sum(code_abs_path,
  # na.rm = TRUE)`", a real crash that took down an entire batch of an
  # unattended corpus run -- code_setwd was already guarded this way; the
  # rest were not, which was the actual bug).
  has_col <- function(col) col %in% names(code_files)
  summary_table <- code_files |>
    dplyr::summarise(
      code_n = dplyr::n(),
      code_checked = sum(checked, na.rm = TRUE),
      code_abs_path = if (has_col("code_abs_path"))
        sum(code_abs_path, na.rm = TRUE) else 0L,
      code_setwd = if (has_col("code_setwd"))
        sum(code_setwd, na.rm = TRUE) else 0L,
      code_install_packages = if (has_col("code_install_packages"))
        sum(code_install_packages, na.rm = TRUE) else 0L,
      code_missing_files = if (has_col("loaded_files_missing"))
        sum(loaded_files_missing, na.rm = TRUE) else 0L,
      # Guard the all-NA group (e.g. a file with no parseable code lines):
      # min(na.rm = TRUE) would warn and return Inf, so fall back to NA.
      code_min_comments = if (has_col("percentage_comment") && any(!is.na(percentage_comment)))
        min(percentage_comment, na.rm = TRUE) else NA_real_,
      code_parse_errors = if (has_col("parse_error"))
        sum(parse_error, na.rm = TRUE) else 0L,
      .by = paper_id
    )
  # Distinct packages per paper (union over that paper's files). Done as a
  # separate step (not inside summarise) because the union needs to split and
  # de-duplicate the comma-joined strings, which is awkward in a grouped
  # summarise; a small join keeps it correct for multi-paper paperlists.
  # a local folder checked without a paper has paper_id NA: split() drops the
  # NA group, so NA gets the key the loop above uses for it
  pid_key <- function(x) ifelse(is.na(x), "_NA", as.character(x))
  pkg_counts <- vapply(
    split(seq_len(nrow(code_files)), pid_key(code_files$paper_id)),
    function(rows) length(pkg_union(rows)), integer(1)
  )
  summary_table$code_packages_n <-
    pkg_counts[pid_key(summary_table$paper_id)] |> unname()
  summary_table$code_packages_n[is.na(summary_table$code_packages_n)] <- 0L
  # code files whose download failed, per paper (#667)
  summary_table$code_files_failed <- if (!is.data.frame(code_failed_files) || !nrow(code_failed_files)) 0L else
    if (nrow(summary_table) == 1 || !"paper_id" %in% names(code_failed_files)) nrow(code_failed_files) else
      vapply(summary_table$paper_id, \(id) sum(code_failed_files$paper_id %in% id), integer(1), USE.NAMES = FALSE)

  # Version-pinning is genuinely per-paper (renv.lock/sessionInfo.txt belong to
  # ONE paper's repository, unlike the whole-run `version_pin` used for the
  # report text above), so it needs its own per-paper split -- same shape as
  # pkg_counts just above, but keyed on all_files (renv.lock/sessionInfo.txt
  # are not in code_files at all, since code_lang() never classifies them).
  if ("paper_id" %in% names(all_files)) {
    groups <- split(seq_len(nrow(all_files)), pid_key(all_files$paper_id))
    # one paper: its files are all the files, checked above
    pin_by_paper <- if (length(groups) == 1) stats::setNames(env_pinned, names(groups)) else vapply(
      groups,
      function(rows) {
        pid_here <- pid_key(all_files$paper_id[rows[1]])
        .code_env_pinned(
          # with the module's caps and cache: without them a failed pin
          # download was fetched again with the defaults (U88)
          .code_version_pin_check(
            all_files[rows, , drop = FALSE],
            code_text_list = r_text_by_paper[[pid_here]] %||% list(),
            max_file_size = max_file_size, max_download_size = max_download_size,
            cache = cache, skip_on_api_limit = skip_on_api_limit,
            max_files_per_repo = max_files_per_repo),
          code_files$language[pid_key(code_files$paper_id) == pid_here])
      },
      logical(1))
    summary_table$code_version_pinned <-
      pin_by_paper[pid_key(summary_table$paper_id)] |> unname()
  } else {
    summary_table$code_version_pinned <- env_pinned
  }
  summary_table$code_version_pinned[is.na(summary_table$code_version_pinned)] <- FALSE

  # summary_text ----
  # summary_setwd/summary_install_packages are included only when something
  # was actually found (length(setwd_issues/install_packages_issues) > 0),
  # not unconditionally like every other line here -- setwd()/
  # install.packages() calls are rare enough in practice that "found" is
  # the only noteworthy outcome; "No setwd() calls were found" on every
  # single paper added two lines of always-true noise to the summary list
  # for a passing check nobody needed confirmed (per the user's own
  # request). Mirrors the conditional-inclusion convention
  # codebook_check.R's own summary_text already uses for its
  # only-when-present lines (n_conflicted > 0, n_unused > 0) -- a bare
  # if() with no else yields NULL, which c() silently drops.
  #
  # summary_missingfiles, summary_absolute, and summary_parse are left out
  # of this summary entirely (whether or not anything was found), per the
  # user's own request: the brief report's per-file to-do bullets
  # (.report_module_bullets$code_check, report-helpers.R) already name
  # every missing file / absolute path / parse error individually, so a
  # count-only headline here ("11 files...were missing", "Absolute file
  # paths were found") is redundant with the detail immediately below it.
  # summary_packages is dropped too, per the user's own call: the package
  # count is not an error or something to fix, just informational.
  summary_text <- c(
    summary_code,
    failed_text$summary,
    not_listed$summary,
    summary_not_checked,
    summary_comments,
    if (length(setwd_issues) > 0) summary_setwd,
    if (length(install_packages_issues) > 0) summary_install_packages,
    summary_library,
    summary_version_pin
  ) |>
    paste("\n- ", x = _, collapse = "")

  # table ----
  # file_location/file_path are kept (unlike earlier versions of this module):
  # reproducibility_check and other downstream consumers need a code file's
  # local path directly from this table, rather than re-deriving it from
  # data_check's structure table (which by default never downloads code
  # files at all -- see resolve_path() in reproducibility_check.R).
  table <- code_files

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = c(code_n = 0),
    traffic_light = tl,
    report = report,
    summary_text = summary_text,
    # Exposed for reproducibility_check()'s Docker backend: picks the base
    # image's R version from version_pin$r_versions when this check found a
    # declared one (renv.lock/sessionInfo), falling back to "latest"
    # otherwise -- see .repro_docker_image_for() (R/reproducibility_check_docker.R).
    version_pin = version_pin,
    # repositories refused for their number of files, for reproducibility_check (#706)
    count_refused = count_refused,
    # the code files whose download failed (repo_url, file_name, error), which
    # the report names; for the RO-Crate (repo_file_metadata(results = ))
    download_failed = code_failed_files
  )
}
