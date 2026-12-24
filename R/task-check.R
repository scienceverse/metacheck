# The experimental tasks in the trial-level files, for the report:
# codebook_check finds them with its scales (extract_tasks), scale_check
# reports them under the scales, with feedback on how the files are named.
# The tasks themselves are found by .repo_metadata_tasks() (R/task-stats.R),
# as for the RO-Crate.

# The tasks in the files that data_check has on disk. `structure_df` is
# data_check's structure (one row per file of the deposit: repo_url,
# file_path, file_location, paper_id); `paper` names the tasks
# (.task_standard_names()) when it is one paper. The files of each
# repository are looked at together, by their paths in the repository, so
# that the folders of the deposit count as they do for the RO-Crate; where
# each file is on disk is given with them (.task_at()), as the files of an
# archive that data_check unpacked lie elsewhere.
# Returns the task records of .repo_metadata_tasks(), each with its
# `repo_url` and `paper_id`, and as attribute "sampled" whether files of the
# deposit were not on disk (data_check downloads three of many similar
# files): the tasks are then found, but their participants are not all
# there.
.task_check_find <- function(structure_df, paper = NULL) {
  none <- structure(list(), sampled = FALSE)
  s <- structure_df
  if (!is.data.frame(s) || !nrow(s) || !all(c("file_path", "file_location") %in% names(s))) return(none)
  slash <- function(x) gsub("\\\\", "/", as.character(x))
  loc <- slash(s$file_location)
  rel <- gsub("^/+", "", slash(s$file_path))
  on_disk <- !is.na(loc) & nzchar(loc) & !is.na(rel) & nzchar(rel) & file.exists(loc)
  if (!any(on_disk)) return(none)
  repo <- if ("repo_url" %in% names(s)) as.character(s$repo_url) else rep(NA_character_, nrow(s))
  repo[is.na(repo)] <- ""
  id <- if ("paper_id" %in% names(s)) as.character(s$paper_id) else rep(NA_character_, nrow(s))
  tasks <- list()
  for (g in unique(repo[on_disk])) {
    at <- which(repo == g & on_disk & !duplicated(paste(repo, rel)))
    # (the files by their paths in the repository, with where each is on disk)
    full <- structure(g, where = stats::setNames(loc[at], rel[at]))
    found <- tryCatch(.repo_metadata_tasks(full, rel[at], summaries = FALSE), error = function(e) list())
    found <- tryCatch(.task_standard_names(found, if (.is_paper(paper)) paper), error = function(e) found)
    for (t in found) {
      t$repo_url <- g
      t$paper_id <- id[at[1]]
      tasks[[length(tasks) + 1L]] <- t
    }
  }
  structure(tasks, sampled = any(!on_disk))
}

# The tables among `keys` (the names of data_check's previews: a file's
# `source_file`, or "file [sheet]" for a file with several tables) that
# belong to the files of the tasks `tasks`, versions included: the files of
# trials, which the search for scales leaves out. `structure_df` ties a
# file's path in its repository to its `source_file`.
.task_check_tables <- function(tasks, structure_df, keys) {
  s <- structure_df
  if (!length(tasks) || !length(keys) || !is.data.frame(s) ||
      !all(c("file_path", "source_file") %in% names(s))) return(character(0))
  rel <- gsub("^/+", "", gsub("\\\\", "/", as.character(s$file_path)))
  repo <- if ("repo_url" %in% names(s)) as.character(s$repo_url) else rep("", nrow(s))
  repo[is.na(repo)] <- ""
  held <- unlist(lapply(tasks, function(t) paste(t$repo_url %||% "", c(t$files, unlist(t$versions)), sep = "\r")))
  src <- unique(stats::na.omit(as.character(s$source_file)[paste(repo, rel, sep = "\r") %in% held]))
  keys[keys %in% src | sub(" \\[[^]]*\\]$", "", keys) %in% src]
}

# Whether the name the files give a task says which task it is: a name is
# left when the words for an experiment, a session or a version of the data
# are taken away (.task_own_stem()), or the name is one of the dictionary of
# tasks with medium or high confidence.
.task_check_named <- function(t) {
  if (!is.null(t$standard_name) && !identical(t$standard_name_confidence, "low")) return(TRUE)
  nzchar(.task_own_stem(t))
}

# The folder of a task's files, without the folders of participants.
.task_check_folder <- function(t) {
  p <- strsplit(dirname(t$files[1]), "/", fixed = TRUE)[[1]]
  while (length(p) && grepl(.task_folder_not_name_re, tolower(p[length(p)]), perl = TRUE)) p <- p[-length(p)]
  paste(p, collapse = "/")
}

# What the files of the tasks `tasks` (.task_check_find()) do not say by
# their names, one row per finding: `kind`, the `task` (its number in
# `tasks`; the first of the tasks of a "split by name"), and the `files` it
# is about ("; " between, at most `max_files`):
#   "no name"       the names of the files and folders do not say which task
#   "split by name" tasks in one folder with the same response-time and
#                   accuracy columns, kept apart only by the names of their
#                   files or of their programs (also where a column of the
#                   files gives that name): possibly one task. One finding
#                   for the tasks together, each with its name and first
#                   file. Tasks that each have a standard name of their own
#                   are different tasks, and are no finding
#   "same trials"   other files hold the same trials (versions)
#   "by a column"   the file holds several tasks or experiments, told apart
#                   by a column
# The first two are problems of naming; the other two are told so that the
# authors can check that they are meant.
.task_check_feedback <- function(tasks, max_files = 5L) {
  out <- data.frame(kind = character(0), task = integer(0), files = character(0))
  if (!length(tasks)) return(out)
  some <- function(f) {
    f <- unique(basename(f))
    paste0(paste(utils::head(f, max_files), collapse = "; "),
           if (length(f) > max_files) sprintf(" and %d more", length(f) - max_files) else "")
  }
  add <- function(kind, task, files) out <<- rbind(out, data.frame(kind = kind, task = task, files = files))
  for (i in seq_along(tasks)) if (!.task_check_named(tasks[[i]])) add("no name", i, some(tasks[[i]]$files))
  beside <- vapply(tasks, function(t) paste(t$repo_url %||% "", .task_check_folder(t),
                                            .task_key_column(t$response_time_column),
                                            .task_key_column(t$accuracy_column), sep = "\r"), "")
  by_column <- vapply(tasks, function(t) grepl("^the column ", t$name_source %||% ""), logical(1))
  standard <- vapply(tasks, function(t) if (is.null(t$standard_name) || identical(t$standard_name_confidence, "low"))
    NA_character_ else as.character(t$standard_name)[1], "")
  for (b in unique(beside)) {
    at <- which(beside == b)
    if (length(at) < 2) next
    # (several tables of one file are named by their sheets, not their files)
    if (length(unique(vapply(tasks[at], function(t) t$files[1], ""))) < 2) next
    # (the same name in folders beside each other is the task run again)
    called <- vapply(tasks[at], function(t) tolower(t$name %||% .task_file_family(t$files[1])), "")
    if (length(unique(called)) < 2) next
    if (!anyNA(standard[at]) && !anyDuplicated(tolower(standard[at]))) next
    each <- vapply(tasks[at], function(t) sprintf("`%s` (%s)", t$name %||% .task_file_family(t$files[1]),
                                                   basename(t$files[1])), "")
    add("split by name", at[1], paste0(paste(utils::head(each, 8L), collapse = "; "),
                                       if (length(each) > 8L) sprintf(" and %d more", length(each) - 8L) else ""))
  }
  for (i in seq_along(tasks)) if (length(tasks[[i]]$versions))
    add("same trials", i, some(unlist(tasks[[i]]$versions)))
  for (f in unique(vapply(tasks[by_column], function(t) t$files[1], ""))) {
    at <- which(by_column & vapply(tasks, function(t) t$files[1], "") == f)
    if (length(at) > 1) add("by a column", at[1], some(tasks[[at[1]]]$files))
  }
  rownames(out) <- NULL
  out
}

# One row per task of `tasks`, for the module's output.
.task_check_table <- function(tasks) {
  chr <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
  if (!length(tasks)) return(data.frame(
    paper_id = character(0), repo_url = character(0), name = character(0), name_source = character(0),
    standard_name = character(0), confidence = character(0), name_in_paper = character(0),
    software = character(0), first_file = character(0), n_files = integer(0), n_version_files = integer(0),
    response_time_column = character(0), accuracy_column = character(0), phases = character(0),
    named = logical(0)))
  do.call(rbind, lapply(tasks, function(t) data.frame(
    paper_id = chr(t$paper_id), repo_url = chr(t$repo_url), name = chr(t$name), name_source = chr(t$name_source),
    standard_name = chr(t$standard_name), confidence = chr(t$standard_name_confidence),
    name_in_paper = chr(t$name_in_paper), software = chr(t$software), first_file = chr(t$files),
    n_files = length(unique(t$files)), n_version_files = length(unique(unlist(t$versions))),
    response_time_column = chr(t$response_time_column), accuracy_column = chr(t$accuracy_column),
    phases = if (length(t$phases)) paste(t$phases, collapse = "; ") else NA_character_,
    named = .task_check_named(t))))
}

# The texts of the feedback on file names, by kind of finding
# (.task_check_feedback()): what was seen, and what the authors can do.
.task_check_texts <- list(
  "no name" = c(
    "**The names of these files do not say which task they hold.**",
    paste("We found trials of a task in them, but neither the file names nor the folder names tell which task it is.",
          "Put the name of the task, as the paper calls it, in the file name or in the name of the folder,",
          "for example `stroop_sub-01.csv` or `stroop/sub-01.csv`.")),
  "split by name" = c(
    "**These files lie in one folder and have the same response time and accuracy columns, but their names differ, so we describe them as separate tasks (each name with its first file).**",
    paste("If they are one task (for example its blocks, its conditions, or the versions of the program that ran it),",
          "give them one shared name and put what differs behind it: `nback_block-1_sub-01.csv`, `nback_block-2_sub-01.csv`.",
          "If they are different tasks, give each the name of its task.")),
  "same trials" = c(
    "**These files hold the same trials as the files of a task above.**",
    paste("We describe the task once, from the file with the most trials. Say in the file names which version each is,",
          "for example `stroop_raw.csv` and `stroop_after-exclusions.csv`, and keep the raw and the processed data in",
          "folders of their own (`data/raw`, `data/processed`).")),
  "by a column" = c(
    "**These files hold several tasks or experiments, which only a column tells apart.**",
    paste("That is fine for reading the data, but nobody can see it from the file name.",
          "Name the tasks or experiments in the file name (`exp1-exp2_stroop.csv`), or store one file for each.")))

# The lines of the report about the tasks `tasks` (.task_check_find()), the
# tasks the paper names that no file could be tied to (`paper_only`), and
# the feedback on file names; at most `max_tasks` tasks and `max_findings`
# findings of a kind are listed. No counts of participants or trials: in a
# report not every file of a task is on disk. Returns list(lines, feedback
# (the table of .task_check_feedback()), table (.task_check_table()),
# problems (the number of findings on naming that the authors can act on:
# "no name" and "split by name")).
.task_check_report <- function(tasks, paper_only = character(0), max_tasks = 15L, max_findings = 10L) {
  first <- function(x, n, what) c(utils::head(x, n), if (length(x) > n)
    sprintf("- and %d more %s", length(x) - n, if (length(x) - n == 1) sub("s( |$)", "\\1", what) else what))
  feedback <- .task_check_feedback(tasks)
  table <- .task_check_table(tasks)
  lines <- character(0)
  if (length(tasks)) {
    described <- vapply(seq_along(tasks), function(i) {
      t <- tasks[[i]]
      name <- if (!is.null(t$standard_name)) {
        sprintf("**%s**%s", t$standard_name,
                if (identical(t$standard_name_confidence, "low")) " (the task the paper names; the files do not name it)" else
                  if (!is.null(t$name)) sprintf(" (`%s`, from %s)", t$name, t$name_source %||% "the files") else "")
      } else if (!is.null(t$name_in_paper)) {
        # ("medium": the files are named after this task of the paper)
        sprintf("**%s**%s", t$name_in_paper,
                if (!identical(t$name_in_paper_confidence, "medium")) " (the task the paper names; the files do not name it)" else
                  if (!is.null(t[["name"]])) sprintf(" (`%s`, from %s)", t[["name"]], t$name_source %||% "the files") else "")
      } else if (!is.null(t$name) && .task_check_named(t)) {
        sprintf("`%s` (from %s)", t$name, t$name_source %||% "the files")
      } else "a task that its files do not name"
      n <- length(unique(t$files))
      cols <- c(if (!is.null(t$response_time_column)) sprintf("response time `%s`", t$response_time_column),
                if (!is.null(t$accuracy_column)) sprintf("accuracy `%s`", t$accuracy_column))
      paste0("- ", name, ": `", basename(t$files[1]), "`", if (n > 1) sprintf(" and %d more file%s", n - 1, if (n == 2) "" else "s") else "",
             if (length(cols)) paste0("; ", paste(cols, collapse = ", ")) else "",
             if (length(t$phases)) paste0("; phases: ", paste(t$phases, collapse = ", ")) else "")
    }, "")
    lines <- c(lines, sprintf(
      "We found %d experimental task%s in the trial-level data files (one row per trial, with a response time or an accuracy column):",
      length(tasks), if (length(tasks) == 1) "" else "s"), first(described, max_tasks, "tasks"))
    for (kind in names(.task_check_texts)) {
      rows <- feedback[feedback$kind == kind, , drop = FALSE]
      if (!nrow(rows)) next
      lines <- c(lines, .task_check_texts[[kind]][1], .task_check_texts[[kind]][2],
                 first(paste0("- ", rows$files), max_findings, "sets of files"))
    }
  }
  if (length(paper_only)) lines <- c(lines, paste0(
    sprintf("**%d task%s named in the manuscript %s no matching data.** ", length(paper_only),
            if (length(paper_only) == 1) "" else "s", if (length(paper_only) == 1) "has" else "have"),
    "The paper may only mention the task, the trial-level data may not be shared or may be in a file we could not ",
    "read, or the files and columns may not carry the name of the task:"), paste0("- ", paper_only))
  if (length(lines)) lines <- c("#### Tasks", lines)
  list(lines = lines, feedback = feedback, table = table,
       problems = sum(feedback$kind %in% c("no name", "split by name")))
}
