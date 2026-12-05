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
# by its link or its path in the repository. Used for R and Python files.
.repro_drop_identical_files <- function(files, loc_lookup, read) {
  hashes <- vapply(seq_len(nrow(files)), function(i)
    .repro_row_hash(files, i, loc_lookup, read), character(1))
  dup <- !is.na(hashes) & duplicated(hashes)
  n_dup <- sum(dup)
  if (n_dup == 0) return(list(files = files, n_dup = n_dup, report = NULL))

  kept_idx <- vapply(which(dup), function(i) which(hashes == hashes[i])[1], integer(1))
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
  report <- c("#### Duplicate files across repo mirrors", sprintf(
    paste0(
      "%d file%s %s byte-identical to another file already in the run ",
      "(the paper links more than one repository/component that mirrors ",
      "the same materials). %s only run once, from its first occurrence, ",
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
                text = if (!isTRUE(execute)) "Every data file the code reads is either produced by an earlier script or present in the repository."))
  if (isTRUE(execute))
    return(list(reported = reported,
                text = sprintf(
                  "%d input file%s the code reads %s in the deposit but not usable as named: too large to download, inside an archive, or under a similar name.",
                  nrow(reported), plural(nrow(reported)), plural(nrow(reported), "is", "are")),
                table = data.frame(File = reported$basename, Status = reported$status, Reason = reported$detail)))
  n <- nrow(missing_inputs)
  list(reported = reported,
       text = sprintf(
         "%d input file%s the code reads %s not available. Files withheld only because of their size are distinguished from files absent from the repository — the former are a size-cap issue, not a reproducibility failure.",
         n, plural(n), plural(n, "is", "are")),
       table = data.frame(File = missing_inputs$basename, Status = missing_inputs$status, Reason = missing_inputs$detail))
}
