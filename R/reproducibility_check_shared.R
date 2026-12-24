# Steps of the reproducibility check that are the same for R and for Python
# code. inst/modules/reproducibility_check.R runs the R files and then the
# Python files; each step here was written out once for each language there,
# and the two copies had started to differ. Both languages now call these
# functions, and a step that must differ takes the difference as an argument.

# The place of each file the data check lists, by its name in the repository;
# character(0) without such a list. Used for R and Python files.
.repro_loc_lookup <- function(structure_df) {
  if (!is.null(structure_df) &&
      all(c("file_name", "file_location") %in% names(structure_df)))
    stats::setNames(structure_df$file_location, structure_df$file_name) else
    character(0)
}

# Where row `i` of a table of code files is read from: its own copy on this
# computer, else the copy the data check lists under its name, else under its
# base name (the two tables can name a file with a different folder), else its
# link; NA when there is none. By row and not by name: mirrors of a repository
# share file names, and each row has its own place. Used for R and Python files.
.repro_row_path <- function(files, i, loc_lookup) {
  own <- files$file_location[i] %||% NA_character_
  if (!is.na(own) && nzchar(own) && file.exists(own)) return(own)

  fn <- files$file_name[i]
  loc <- if (fn %in% names(loc_lookup)) loc_lookup[[fn]] else NA_character_
  if (!is.na(loc) && nzchar(loc) && file.exists(loc)) return(loc)
  if (length(loc_lookup)) {
    m <- which(basename(names(loc_lookup)) == basename(fn))
    for (j in m) {
      l <- loc_lookup[[j]]
      if (!is.na(l) && nzchar(l) && file.exists(l)) return(l)
    }
  }

  url <- files$file_url[i] %||% NA_character_
  if (!is.na(url) && nzchar(url)) return(url)
  NA_character_
}

# The md5 of the lines of a file, to find copies of one script. Used for R and
# Python files.
.repro_text_md5 <- function(txt) {
  tf <- tempfile()
  on.exit(unlink(tf), add = TRUE)
  writeLines(paste(txt, collapse = "\n"), tf, useBytes = TRUE)
  unname(tools::md5sum(tf))
}

# The hash of the text of row `i` of a table of code files, read with `read`
# (a function of a path or link that gives the lines); NA for a file with no
# place, that cannot be read, or with no lines. Of the content and not of the
# name: two files with one name are the same file only when their text is.
# Used for R and Python files.
.repro_row_hash <- function(files, i, loc_lookup, read) {
  path <- .repro_row_path(files, i, loc_lookup)
  if (is.na(path)) return(NA_character_)
  txt <- tryCatch(read(path), error = function(e) NULL)
  if (is.null(txt) || !length(txt)) return(NA_character_)
  .repro_text_md5(txt)
}

# A table of code files without the files whose text is identical to that of
# an earlier row: a paper can link several repositories that mirror each other,
# and the same script would run once for each. Gives list(files, n_dup,
# report): the rows kept, how many were dropped, and the lines for the report
# (NULL when none was dropped), which name each dropped copy and the copy kept
# by its link or its path in the repository. A copy in the folder of another
# study of the same repository ("study1/run.R" and "study2/run.R") can read that
# study's data, so it is kept. Used for R and Python files.
.repro_drop_identical_files <- function(files, loc_lookup, read) {
  hashes <- vapply(seq_len(nrow(files)), function(i)
    .repro_row_hash(files, i, loc_lookup, read), character(1))
  none <- rep(NA_character_, nrow(files))
  repo <- files$repo_url %||% none
  study <- .data_group_from_path(dirname(gsub("\\\\", "/", files$file_path %||% none)))
  copy_of <- rep(NA_integer_, nrow(files))
  for (i in which(!is.na(hashes) & duplicated(hashes))) {
    kept <- which(hashes == hashes[i] & is.na(copy_of) & seq_along(hashes) < i)
    same_study <- study[kept] %in% study[i]
    copy_of[i] <- c(kept[same_study], kept[!same_study & !repo[kept] %in% repo[i]])[1]
  }
  dup <- !is.na(copy_of)
  n_dup <- sum(dup)
  if (n_dup == 0) return(list(files = files, n_dup = n_dup, report = NULL))

  kept_idx <- copy_of[dup]
  # never the place on the computer that runs the check, which on a server is
  # the server's job folder (Lakens/tue_datamanager_check#5, item 2)
  dup_loc <- .repro_shown_location(files, which(dup))
  kept_loc <- .repro_shown_location(files, kept_idx)
  dup_desc <- sprintf(
    "`%s`%s (same as `%s`%s)",
    files$file_name[dup],
    ifelse(!is.na(dup_loc) & nzchar(dup_loc), paste0(" at `", dup_loc, "`"), ""),
    files$file_name[kept_idx],
    ifelse(!is.na(kept_loc) & nzchar(kept_loc), paste0(" at `", kept_loc, "`"), ""))
  report <- c("#### Duplicate files", sprintf(
    paste0(
      "%d file%s %s byte-identical to another file already in the run. ",
      "%s only run once, from its first occurrence, ",
      "to avoid wasted duplicate execution: %s."),
    n_dup, plural(n_dup), plural(n_dup, "is", "are"),
    plural(n_dup, "It was", "They were"),
    paste(dup_desc, collapse = "; ")))
  list(files = files[!dup, , drop = FALSE], n_dup = n_dup, report = report)
}

# The table of the module with a row for each code file: what the static
# checks found, and, when the code was run (`run_results`, `run_tbl`), how the
# run went. `io` gives what each file reads and writes. The columns each
# language adds are added by the module. Used for R and Python files.
.repro_file_table <- function(files, paper_id, script_paths, parses, order_tbl, rewrites_n, ambiguous_n,
                              runnable, not_runnable_reason, unresolved_inputs, io,
                              run_results = NULL, run_tbl = NULL) {
  n <- nrow(files)
  in_order <- match(files$file_name, order_tbl$file_name)
  # NA for every file when nothing was run
  match_run <- if (!is.null(run_results)) match(files$file_name, run_results$file_name) else rep(NA_integer_, n)
  of_run <- function(x) if (!is.null(run_results)) x[match_run] else rep(NA_character_, n)
  # the number of setwd() or os.chdir() calls taken out when the script was written
  setwd_of <- if (!is.null(run_tbl) && "setwd_removed" %in% names(run_tbl))
    run_tbl$setwd_removed[match(files$file_name, run_tbl$file_name)] else
    rep(NA_integer_, n)
  # what each file reads and writes, as list columns of file names, so a
  # caller (the RO-Crate provenance in R/psychds-convert.R) need not work it out again
  match_io <- match(files$file_name, io$file_name)
  reads_of <- if ("reads" %in% names(io)) io$reads[match_io] else rep(list(character(0)), n)
  writes_of <- if ("writes" %in% names(io)) io$writes[match_io] else rep(list(character(0)), n)
  reads_of[is.na(match_io)] <- list(character(0))
  writes_of[is.na(match_io)] <- list(character(0))

  table <- data.frame(
    paper_id = paper_id,
    file_name = files$file_name,
    file_path = script_paths,
    parses = parses,
    run_order = order_tbl$order[in_order],
    order_basis = order_tbl$order_basis[in_order],
    depends_on = order_tbl$depends_on[in_order],
    paths_rewritten = rewrites_n,
    paths_ambiguous = ambiguous_n,
    setwd_removed = setwd_of,
    runnable = runnable,
    not_runnable_reason = not_runnable_reason,
    unresolved_inputs = unresolved_inputs,
    outcome = of_run(run_results$outcome),
    error_type = of_run(run_results$error_type),
    undefined_var = of_run(run_results$undefined_var)
  )
  table$reads <- reads_of
  table$writes <- writes_of
  table
}

# The lines of the report on input files the code reads that are not
# available. When the code was run, its outcomes show what is missing, and
# code_check lists files that are not in the repository, so only what those
# two cannot say remains. Gives list(reported, text, table): the files that
# are reported, the sentence (NULL when there is nothing to say) and the table
# (NULL without files). Used for R and Python files.
.repro_missing_inputs_text <- function(missing_inputs, execute) {
  reported <- .repro_inputs_to_report(missing_inputs, execute)
  if (nrow(reported) == 0)
    return(list(reported = reported, table = NULL,
                text = if (!isTRUE(execute)) "Every data file whose name is written out in the code is either produced by a script or present in the repository. Names built while the code runs, and web addresses, were not checked."))
  if (isTRUE(execute))
    return(list(reported = reported,
                text = sprintf(
                  "%d input file%s the code reads %s in the deposit but not usable as named: too large to download, inside an archive, or under a similar name.",
                  nrow(reported), plural(nrow(reported)), plural(nrow(reported), "is", "are")),
                table = data.frame(File = reported$basename, Status = reported$status, Reason = reported$detail)))
  n <- nrow(missing_inputs)
  list(reported = reported,
       text = sprintf(
         "%d input file%s the code reads %s not available. The table says of each whether it is absent from the repository, only inside an archive there, or listed there but not downloaded.",
         n, plural(n), plural(n, "is", "are")),
       table = data.frame(File = missing_inputs$basename, Status = missing_inputs$status, Reason = missing_inputs$detail))
}

# Which scripts define each name another script stopped on, by
# "<script>||<name>", for .repro_undefined_report(). `defs` is the table of
# repro_defined_vars() or .repro_py_defined_vars(). A list, not a character
# vector: `[[` on that stops for a name that no script defines (#402).
.repro_definer_lookup <- function(run_results, defs) {
  undef <- run_results[run_results$error_type %in% "undefined_variable", , drop = FALSE]
  out <- list()
  for (i in seq_len(NROW(undef))) {
    v <- undef$undefined_var[i]
    hit <- vapply(defs$defines, function(dd) v %in% dd, logical(1))
    definers <- setdiff(defs$file_name[hit], undef$file_name[i])
    if (length(definers)) out[[paste0(undef$file_name[i], "||", v)]] <- paste(definers, collapse = ", ")
  }
  out
}

# The lines of the report on scripts that stopped on a name that is not
# defined: such a script usually expects a name another script defines.
# `definer_lookup` gives, by "<script>||<name>", the scripts that define the
# name; a name no script defines is said to be defined nowhere. NULL when no
# script stopped this way. The sentence and the heading of the column differ
# between the languages (`lang` is "R" or "Python").
.repro_undefined_report <- function(run_results, definer_lookup, lang = "R") {
  undef <- run_results[!is.na(run_results$error_type) &
                         run_results$error_type == "undefined_variable", , drop = FALSE]
  if (nrow(undef) == 0) return(NULL)
  defined_in <- vapply(seq_len(nrow(undef)), function(i)
    definer_lookup[[paste0(undef$file_name[i], "||", undef$undefined_var[i])]] %||% "",
    character(1))
  sentence <- if (lang == "Python")
    paste0("**%d script%s failed on an undefined name** (`NameError`). This ",
           "typically means the script expects a variable, function, or ",
           "class that another script defines \u2014 i.e. it is meant to be run ",
           "alongside a larger set of scripts, not on its own \u2014 or the name ",
           "is simply never created. When another of the paper's own ",
           "script files defines the same name, this is called out below as ",
           "a likely ordering/copy-paste gap. Each is counted as an error ",
           "(red).") else
    paste0("**%d script%s failed on an undefined variable or function** (`object ",
           "'...' not found` / `could not find function \"...\"`). This typically ",
           "means the script expects a variable or function that another script ",
           "defines \u2014 i.e. it is meant to be sourced into a larger session, not ",
           "run on its own \u2014 or the symbol is simply never created. When another ",
           "of the paper's own script files defines the same name, this is called ",
           "out below as a likely sourcing/copy-paste gap. Each is counted as an ",
           "error (red).")
  shown <- data.frame(
    File = undef$file_name,
    Missing = undef$undefined_var,
    `Defined in` = ifelse(nzchar(defined_in), defined_in,
                          "(not defined anywhere in the paper's code)"),
    check.names = FALSE)
  names(shown)[2] <- if (lang == "Python") "Missing name" else "Missing variable"
  c(sprintf(sentence, nrow(undef), plural(nrow(undef))), scroll_table(shown, maxrows = 10))
}

# The lines of the report on scripts that could not run because a package
# they need could not be installed: reported apart from the errors, and not
# counted for the traffic light, since it is not a fault of the paper's code.
# NULL when there is no such script. The sentence names where the package was
# looked for, which differs between the languages (`lang`).
.repro_no_dependency_report <- function(run_results, lang = "R") {
  nodep <- run_results[!is.na(run_results$error_type) &
                         run_results$error_type == "dependency_unavailable", , drop = FALSE]
  if (nrow(nodep) == 0) return(NULL)
  sentence <- if (lang == "Python")
    paste0("**%d script%s could not run because %s own dependency is ",
           "unavailable** \u2014 the package is not installed where the code ran, or ",
           "it failed to `pip install`. This is an ",
           "infrastructure limitation, not a defect in the paper's code, so ",
           "it does **not** force the traffic light red.") else
    paste0("**%d script%s could not run because %s own dependency is ",
           "unavailable** \u2014 the package is not installed where the code ",
           "ran, or it failed to install from both live ",
           "CRAN and the CRAN Archive (or a GitHub/URL source could not be ",
           "resolved). This is an infrastructure limitation, not a defect in ",
           "the paper's code, so it does **not** force the traffic light red.")
  c(sprintf(sentence, nrow(nodep), plural(nrow(nodep)), plural(nrow(nodep), "its", "their")),
    scroll_table(data.frame(File = nodep$file_name, check.names = FALSE), maxrows = 10))
}

# The table of the report with a row for each script that was to run: its
# outcome, the kind of error and the seconds it took. Used for R and Python.
.repro_exec_table <- function(run_results) {
  data.frame(
    File = run_results$file_name,
    Outcome = run_results$outcome,
    Detail = ifelse(!is.na(run_results$error_type), run_results$error_type, ""),
    `Time (s)` = round(run_results$elapsed, 1),
    check.names = FALSE)
}

# For every script that left output, a folded block of the report with what it
# printed and then its messages and errors: what the code gave when it was
# run. Each of the two is cut to its last `max_lines` lines, so a script that
# prints a lot does not fill the report; the whole output stays in the result.
# Gives list(blocks, note); `note` says where the whole output is, and is NULL
# when nothing was cut. Used for R and Python scripts.
# Render untrusted script stdout/stderr/error lines as an HTML `<pre>` block
# with HTML metacharacters and backticks entity-escaped (`&#96;`). Plain
# markdown backtick fences — even widened to 5+ backticks — do NOT stop knitr
# from matching ` ```{r} ` chunks or inline `` `r ...` `` expressions when a
# report is knitted (D62). Escaping backticks inside `<pre>` eliminates both
# Pandoc fence breakouts and knitr chunk/inline-R injection while displaying
# backticks identically in browsers.
.repro_output_pre <- function(lines) {
  txt <- paste(lines, collapse = "\n")
  txt <- gsub("&", "&amp;", txt, fixed = TRUE)
  txt <- gsub("<", "&lt;", txt, fixed = TRUE)
  txt <- gsub(">", "&gt;", txt, fixed = TRUE)
  txt <- gsub("`", "&#96;", txt, fixed = TRUE)
  paste0('<pre class="repro-output">', txt, "</pre>")
}

.repro_safe_title <- function(x) {
  s <- gsub("[\r\n]+", " ", as.character(x %||% ""))
  gsub('["{}`]', "", s, perl = TRUE)
}

.repro_output_blocks <- function(run_results, max_lines = 5000L) {
  truncated <- FALSE
  tail_cap <- function(txt) {
    if (is.null(txt) || !nzchar(txt)) return(character(0))
    lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
    if (length(lines) > max_lines) {
      truncated <<- TRUE
      lines <- c(sprintf("... [%d earlier lines omitted \u2014 see full output in the result object] ...",
                         length(lines) - max_lines),
                 utils::tail(lines, max_lines))
    }
    lines
  }
  blocks <- unlist(lapply(seq_len(nrow(run_results)), function(i) {
    so <- tail_cap(run_results$stdout[i])
    se <- tail_cap(run_results$stderr[i])
    # a file that never ran (skipped, not parsed) has no output to show
    if (length(so) == 0 && length(se) == 0 &&
        !nzchar(run_results$error[i] %||% "")) return(NULL)
    body <- character(0)
    if (length(so) > 0) {
      body <- c(body, "**Output (stdout):**", .repro_output_pre(so))
    }
    if (length(se) > 0) {
      body <- c(body, "**Messages / errors (stderr):**", .repro_output_pre(se))
    }
    if (length(body) == 0 && nzchar(run_results$error[i] %||% "")) {
      body <- .repro_output_pre(run_results$error[i])
    }
    collapse_section(
      paste(body, collapse = "\n"),
      title = sprintf("Output \u2014 %s (%s)",
                      .repro_safe_title(run_results$file_name[i]),
                      run_results$outcome[i]))
  }), use.names = FALSE)
  note <- if (isTRUE(truncated)) sprintf(
    paste0("*Output shown here is capped at the last %d lines per stream to ",
           "keep the report readable. The complete, untruncated output of every ",
           "script is stored in the module result: ",
           "`reproducibility_check_output$run_results$stdout` (and `$stderr`), ",
           "one row per script.*"),
    max_lines) else NULL
  list(blocks = blocks, note = note)
}

# Rows of `modifications` for the changes known without running the code: a
# row for each path in the code that was rewritten to a file of the deposit
# (`rewrite_list`, by script), and for each name spelled otherwise in the code
# than in the deposit (`name_corrections`). Used for R and Python scripts.
.repro_rewrite_rows <- function(rewrite_list, name_corrections) {
  rows <- dplyr::bind_rows(lapply(names(rewrite_list), function(fn) {
    d <- rewrite_list[[fn]]
    if (is.null(d) || !nrow(d)) return(NULL)
    # a reference that works as written (`as_written`, see
    # .repro_keep_working_refs()) is not changed, and is not counted in
    # paths_rewritten: it has no row
    kept <- if ("as_written" %in% names(d)) d$as_written %in% TRUE else rep(FALSE, nrow(d))
    good <- d$matched & !d$ambiguous & !kept & !is.na(d$target) & nzchar(d$target %||% "")
    if (!any(good)) return(NULL)
    data.frame(file_name = fn, change_type = "path_rewrite",
               detail = sprintf('"%s" -> "%s"', d$ref[good], d$target[good]))
  }))
  # a name in the code spelled otherwise than in the deposit, for the authors
  if (nrow(name_corrections))
    rows <- dplyr::bind_rows(rows, data.frame(
      file_name = name_corrections$file_name, change_type = "name_corrected",
      detail = sprintf('"%s" -> "%s"', name_corrections$name_in_code, name_corrections$name_in_deposit)))
  rows
}

# Rows of `modifications` for the setwd() or os.chdir() calls taken out of the
# scripts that were written to run (`run_tbl`), a row for each folder such a
# call named; NULL when there is none. Python's os.chdir() has the same
# change_type as R's setwd(), "setwd_removed": it is the same change, and what
# reads this column looks for that name.
.repro_setwd_rows <- function(run_tbl) {
  if (is.null(run_tbl) || !"setwd_paths" %in% names(run_tbl)) return(NULL)
  hit <- run_tbl$setwd_removed > 0 & nzchar(run_tbl$setwd_paths %||% "")
  if (!any(hit)) return(NULL)
  dplyr::bind_rows(lapply(which(hit), function(i)
    data.frame(file_name = run_tbl$file_name[i], change_type = "setwd_removed",
               detail = strsplit(run_tbl$setwd_paths[i], ", ", fixed = TRUE)[[1]])))
}

# Rows of `modifications` for what the later passes did: a script run once
# more after another script wrote its file (`written_later`, by script), a
# file copied to where a script looked (`placed`, `deposit_placed`), and a
# folder made for a script's write (`folders_made`). An argument that is NULL
# (a run that stopped before the later passes) gives no rows; NULL when there
# are none at all. Used for R and Python scripts.
.repro_later_rows <- function(written_later, placed, deposit_placed, folders_made) {
  rows <- if (length(written_later))
    data.frame(file_name = rep(names(written_later), lengths(written_later)),
               change_type = "run_again",
               detail = paste("run once more after another script wrote",
                              unlist(written_later, use.names = FALSE)))
  if (!is.null(placed) && nrow(placed))
    rows <- rbind(rows, data.frame(file_name = placed$script, change_type = "output_copied",
      detail = sprintf("copied %s, written by another script, to %s", placed$from, placed$to)))
  if (!is.null(deposit_placed) && nrow(deposit_placed)) {
    # a whole folder (its path ends in "/"), when the script's paths start in it
    folder <- endsWith(deposit_placed$to, "/")
    rows <- rbind(rows, data.frame(file_name = deposit_placed$script, change_type = "file_placed",
      detail = ifelse(folder,
        sprintf("copied the folder %s, of the deposit, to %s, where the script's paths start, and ran it once more",
                deposit_placed$from, deposit_placed$to),
        sprintf("copied %s, of the deposit, to %s, where the script looked, and ran it once more",
                deposit_placed$from, deposit_placed$to))))
  }
  if (!is.null(folders_made) && nrow(folders_made))
    rows <- rbind(rows, data.frame(file_name = folders_made$script, change_type = "folder_made",
      detail = sprintf("made the folder %s, where the script writes, and ran it once more", folders_made$folder)))
  rows
}

# Outcomes that say nothing about the code, given to scripts that stopped with
# an error: the container did not start, the script waited for a person, the
# network is off (both only in Docker), the memory ran out, or a file was not
# downloaded. Such a script keeps no kind of error. Then every script gets a
# message, a reason and the group it is counted in. Gives list(run_results,
# not_downloaded, lfs_stopped). Used after the R and after the Python scripts
# ran; `lang` is "R" or "Python".
.repro_relabel_outcomes <- function(run_results, code_text_list, lang, sandbox, structure_df,
                                    sandbox_root, from_report) {
  said <- function() paste(run_results$error, run_results$stderr)
  relabel <- function(rows, outcome) {
    run_results$outcome[rows] <<- outcome
    run_results$error_type[rows] <<- NA_character_
  }
  # A script whose container never started says nothing about the script.
  if (sandbox == "docker")
    relabel(run_results$outcome == "errored" & .repro_docker_failed(said()), "docker_failed")
  # A script that stopped because nobody could answer it says nothing about the code.
  relabel(run_results$outcome == "errored" &
            (.repro_needs_person_error(said()) |
               # a program that needs its arguments from the person running it (#568)
               .repro_needs_arguments(code_text_list[run_results$file_name], said(), lang,
                                      out = run_results$stdout)),
          "needs_a_person")
  # Stopped because the network is off, which says nothing about the code either.
  if (sandbox == "docker")
    relabel(run_results$outcome == "errored" & .repro_needs_internet_error(said()), "needs_internet")
  # Ran out of the memory each script may use (#578, item 8; see .repro_out_of_memory())
  relabel(run_results$outcome == "errored" & .repro_out_of_memory(said()), "out_of_memory")
  # Stopped on a file the repository lists but that we did not download, such
  # as one over the size limit: the script could not be tried (#568).
  not_downloaded <- .repro_not_downloaded(run_results, structure_df)
  relabel(run_results$file_name %in% not_downloaded$script, "not_downloaded")
  # Always a message, and a reason for each script that did not run through.
  no_message <- run_results$outcome == "errored" & !grepl("\\S", paste0(run_results$error, run_results$stderr))
  run_results$error[no_message] <- "the script stopped without a message"
  run_results$reason <- .repro_failure_reason(run_results$outcome, said())
  # stopped on a Git LFS pointer the deposit has no file for: a missing file (#568)
  lfs_stopped <- .repro_lfs_stopped(run_results, sandbox_root)
  run_results$reason[run_results$file_name %in% names(lfs_stopped)] <- "file"
  run_results$reason[.repro_from_report_failed(run_results, from_report)] <- "from_report"
  # ran, did not reproduce, a package or program not available, out of time,
  # or could not be checked automatically (#580)
  run_results$checked <- .repro_check_group(run_results$outcome, run_results$reason, said())
  list(run_results = run_results, not_downloaded = not_downloaded, lfs_stopped = lfs_stopped)
}

# The results of scripts that were run once more (`res`), put in place of
# their earlier rows of `run_results`. The rows are then sorted by
# `order_names`, the order the scripts ran in; without it they keep the order
# they had. The two languages differed here and each keeps its way: the R
# part sorts by the run order after every such pass, the Python part only
# after a file was fetched. `res` NULL (the run stopped with an error, which
# only the Python part catches) leaves the results as they were.
.repro_merge_rerun <- function(run_results, res, order_names = NULL) {
  if (is.null(res)) return(run_results)
  if (is.null(order_names)) order_names <- run_results$file_name
  run_results <- dplyr::bind_rows(run_results[!run_results$file_name %in% res$file_name, , drop = FALSE], res)
  run_results[order(match(run_results$file_name, order_names)), , drop = FALSE]
}

# A file a script could not open, which the repository lists but which was not
# downloaded, is fetched, and the scripts that stopped on it run once more
# (#568): the first download leaves out some kinds of files, and a name built
# while a script runs cannot be seen before. `plan_of` makes the layout plan of
# a table of the deposit's files; `run_again` runs the scripts named and gives
# their results (NULL when the run stopped with an error). Gives
# list(run_results, structure_df, plan), each changed only when a file was
# fetched. Used after the R scripts and after the Python scripts ran; `lang`
# only sets what is said while this runs, which differed between the two.
.repro_fetch_unopened <- function(run_results, structure_df, plan, download, total_timeout,
                                  max_file_size, max_download_size, cache, skip_on_api_limit,
                                  plan_of, sandbox_root, run_again, run_order_names, lang = "R") {
  out <- list(run_results = run_results, structure_df = structure_df, plan = plan)
  if (is.null(run_results) || identical(download, "none") || isFALSE(download) ||
      !any(.repro_fetchable(structure_df))) return(out)
  say <- function(...) message("[repro] ", if (lang == "Python") "[repro/py] ", ...)
  stopped <- run_results$outcome %in% "errored"
  unopened <- .repro_unopened_files(paste(run_results$error[stopped], run_results$stderr[stopped]))
  rows <- .repro_fetchable(structure_df) &
    tolower(basename(gsub("\\\\", "/", structure_df$file_name))) %in% tolower(unopened)
  # not when the time is up: the scripts would not be run again
  if (!any(rows) || .repro_short_of_time(total_timeout, 60)) return(out)
  if (lang == "Python") say("fetching ", sum(rows), " file(s) scripts could not open") else
    say("fetching ", sum(rows), " file(s) scripts could not open: ",
        paste(structure_df$file_name[rows], collapse = ", "))
  structure_df <- .repro_fetch_files(structure_df, rows, max_file_size, max_download_size,
                                     cache, skip_on_api_limit)
  out$structure_df <- structure_df
  got <- rows & !is.na(structure_df$file_location)
  if (!any(got)) return(out)
  plan <- plan_of(structure_df)
  out$plan <- plan
  new_plan <- plan[!is.na(plan$source) & plan$source %in% structure_df$file_location[got], , drop = FALSE]
  repro_materialize_layout(new_plan, structure_df, sandbox_root,
                           deadline = .repro_clock_deadline(total_timeout))
  # the scripts whose error names a fetched file: by the file's own name, as
  # the error may give another folder, or none, than the repository's path
  fetched_base <- tolower(basename(gsub("\\\\", "/", structure_df$file_name[got])))
  redo <- run_results$file_name[stopped][vapply(which(stopped), function(i)
    any(tolower(.repro_unopened_files(paste(run_results$error[i], run_results$stderr[i]))) %in% fetched_base),
    logical(1))]
  if (!length(redo)) return(out)
  if (lang != "Python")
    say("re-running ", length(redo), " script(s) with the fetched file(s): ", paste(redo, collapse = ", "))
  # a script with its file fetched but no time is skipped_time_limit, not the
  # missing-file failure the fetch was meant to fix (#581)
  out$run_results <- .repro_merge_rerun(run_results, run_again(redo), run_order_names)
  out
}

# One of the later passes, before its scripts run again: a script that stopped
# on a file another script wrote later, on a file the deposit holds in another
# folder, or on a write into a folder that is not there (#568, #575, #591).
# The files are copied to where the scripts looked and the folders are made
# here. `seen` gives, by script, the files it stopped on when it was run again
# before, and `folders_made` the folders made in earlier passes: a script runs
# again only for something new. `placed_paths` holds the copies the earlier
# passes made (the `to` of `placed` and `from_deposit`; a folder ends in "/"):
# they count as there before the run, or a copy of pass 1 is taken in pass 2 for
# a file another script wrote, and copied to a second path of the same name with
# the wrong content (#590). Not the whole sandbox: a file fetched after the first
# run must still count as new. `folder_cap` is the largest folder copied whole,
# in bytes. Gives list(later, placed, from_deposit, made, redo); `redo` names the
# scripts to run again. Used for R and Python scripts.
.repro_later_pass_prepare <- function(run_results, run_tbl, sandbox_root, names_before, seen, folders_made,
                                      placed_paths = character(0), folder_cap = 500 * 1024^2) {
  names_after <- .repro_sandbox_names(sandbox_root)
  if (length(placed_paths)) {
    folders <- placed_paths[endsWith(placed_paths, "/")]
    in_folders <- names_after[Reduce(`|`, lapply(folders, function(f) startsWith(names_after, f)), FALSE)]
    names_before <- union(names_before, c(placed_paths, in_folders))
  }
  later <- .repro_written_later(run_results, names_before, names_after)
  later <- later[vapply(names(later), function(s)
    length(setdiff(tolower(later[[s]]), tolower(seen[[s]]))) > 0, logical(1))]
  # a file written in another folder is copied to where the script looks
  placed <- .repro_place_written(later, run_results, run_tbl, sandbox_root, names_before, names_after)
  from_deposit <- .repro_place_from_deposit(run_results, run_tbl, sandbox_root, names_before, folder_cap)
  made <- .repro_make_failed_write_folders(run_results, run_tbl, sandbox_root,
                                           split(folders_made$folder, folders_made$script))
  list(later = later, placed = placed, from_deposit = from_deposit, made = made,
       redo = unique(c(names(later), from_deposit$script, made$script)))
}

# One of the later passes, after its scripts ran again with results `res`: the
# files each script waited for are noted for the scripts that did run, and the
# new results take the place of the old (see .repro_merge_rerun() for
# `order_names`). Gives list(run_results, written_later, seen, ran); `ran`
# names the scripts that had time to run. Used for R and Python scripts.
.repro_later_pass_finish <- function(run_results, res, later, written_later, seen, order_names = NULL) {
  ran <- res$file_name[res$outcome != "skipped_time_limit"]
  for (s in intersect(names(later), ran)) {
    written_later[[s]] <- unique(c(written_later[[s]], later[[s]]))
    seen[[s]] <- unique(c(seen[[s]], later[[s]]))
  }
  # a script this pass was to run but had no time for is skipped_time_limit,
  # not the failure the pass was meant to fix (#581)
  list(run_results = .repro_merge_rerun(run_results, res, order_names),
       written_later = written_later, seen = seen, ran = ran)
}

# Attach empty `script_lines` and `captures` list-columns to a non-executed
# run-result row (shared across R/Python process and Docker runners).
.repro_no_lines <- function(df) {
  dplyr::mutate(df, script_lines = list(character(0)), captures = list(NULL))
}

# Read a captured stdout/stderr log file as a single UTF-8 string ("" if absent).
.repro_read_cap <- function(f) {
  if (file.exists(f)) {
    paste(.utf8_lines(readLines(f, warn = FALSE)), collapse = "\n")
  } else {
    ""
  }
}
