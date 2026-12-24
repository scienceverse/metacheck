# -- The result of the scale_check module --------------------------------------
# `found` holds codebook_check's scale results (its extract_scales = TRUE):
# scale_groups (one row per set of columns kept as a scale), scale_report
# (what its report says about them), scales_osd, scale_unassigned and
# scale_groups_dropped, and its table (one row per column of the data files),
# task_files_n (the files with the columns of a task) and outlined_files (the
# tables with very many columns, which it did not search).
# Returns the module's output: nothing to report ("na") when no set of
# columns could be a scale ("info", with .scale_task_advice(), when the data
# files hold columns and no file has the columns of a task: scales or tasks
# may be there under names that are not recognised); yellow when something could be a
# scale but was not recognised as one (a set without a name, or named with
# medium or low confidence, or after what it measures and not after an
# instrument (#850), or by the language model in its own words, a score
# without its items, or a file with rating columns in no scale); green
# otherwise.
# The experimental tasks that codebook_check found in the trial-level files
# (its `tasks`, `task_report`, `task_feedback` and `task_problems_n`, with
# extract_tasks) are reported under the scales. Tasks whose files do not
# name them, or that the names of their files keep apart, make the result
# yellow; tasks without such findings make a result without scales green.
.scale_check_result <- function(paper, found) {
  groups <- found$scale_groups
  unassigned <- found$scale_unassigned
  lines <- as.character(found$scale_report %||% character(0))
  # codebook_check's note that it found no set of columns, which it gives
  # without an LLM, is no finding
  note <- grep("^No set of columns in the data files was recognised as a scale", lines)
  if (length(note)) lines <- lines[-c(note, (note - 1)[lines[note - 1] %in% "#### Scales"])]
  n_groups <- NROW(groups)
  n_left <- NROW(unassigned)
  # the tasks in the trial-level files, and the findings on their file names
  task_lines <- as.character(found$task_report %||% character(0))
  n_tasks <- NROW(found$tasks)
  n_task_problems <- sum(found$task_problems_n, na.rm = TRUE)
  # columns in the data files that were searched, and files with the columns of
  # a task
  n_columns <- NROW(found$table) - sum(found$table$source_file %in% found$outlined_files)
  n_task_files <- sum(found$task_files_n, na.rm = TRUE)
  chr <- function(x, n) if (is.null(x)) rep(NA_character_, n) else as.character(x)
  # the paper of a data file (scale_groups and scale_unassigned do not name it)
  or_first <- function(id) ifelse(is.na(id), .first_paper_id(paper, groups), as.character(id))
  paper_of <- function(file) or_first(chr(found$table$paper_id, NROW(found$table))[match(file, found$table$source_file)])

  table <- data.frame(paper_id = character(0), source_file = character(0), abbreviation = character(0),
                      n_columns = integer(0), scale = character(0), confidence = character(0),
                      scale_source = character(0), recognised = logical(0))
  n_named <- 0L
  n_unsure <- 0L
  n_topic <- 0L
  n_made <- 0L
  n_orphan <- 0L
  if (n_groups > 0) {
    named <- !is.na(chr(groups$scale, n_groups)) & nzchar(chr(groups$scale, n_groups))
    unsure <- named & chr(groups$confidence, n_groups) %in% c("medium", "low")
    # named after what the paper says is measured, not an instrument (#850)
    topic <- named & !unsure & chr(groups$scale_source, n_groups) %in% "topic"
    # named by the language model, not from the paper or the dictionary (#859)
    made <- named & !unsure & chr(groups$scale_source, n_groups) %in% "self_generated"
    # a score whose scale has no set of item columns (as codebook_check reports it)
    totals <- if ("totals_only" %in% names(groups)) groups$totals_only %in% TRUE & named else rep(FALSE, n_groups)
    orphan <- totals & !(tolower(groups$scale) %in% unique(tolower(groups$scale[!totals & named])))
    table <- data.frame(
      paper_id = if ("paper_id" %in% names(groups)) as.character(groups$paper_id) else paper_of(groups$source_file),
      source_file = chr(groups$source_file, n_groups),
      abbreviation = chr(groups$prefix, n_groups),
      n_columns = as.integer(groups$n_columns %||% lengths(groups$columns)),
      scale = chr(groups$scale, n_groups),
      confidence = chr(groups$confidence, n_groups),
      scale_source = chr(groups$scale_source, n_groups),
      recognised = named & !unsure & !topic & !made & !orphan)
    n_named <- sum(named)
    n_unsure <- sum(unsure & !orphan)
    n_topic <- sum(topic & !orphan)
    n_made <- sum(made & !orphan)
    n_orphan <- sum(orphan)
  }
  n_unnamed <- n_groups - n_named
  could_be <- n_unnamed + n_unsure + n_topic + n_made + n_orphan + n_left

  s <- function(n) if (n == 1) "" else "s"
  if (n_groups == 0 && n_left == 0) {
    # the paper may still describe instruments whose items are not in the data
    # data without a scale or a task that was recognised: how to make them findable
    advise <- n_columns > 0 && n_task_files == 0 && n_tasks == 0
    if (advise) lines <- c(lines, .scale_task_advice())
    tl <- if (length(lines)) "info" else "na"
    summary_text <- if (advise) {
      "We found no scales and no experimental tasks in the shared data. If the data hold them, the report says how to make them findable."
    } else if (n_columns > 0) {
      "We found no columns in the shared data that could be the items of a scale."
    } else if (!length(found$outlined_files)) {
      # no data, a failed download, or a repository that was not read
      "We found no data columns in which to look for scales and experimental tasks."
    }
  } else if (could_be == 0) {
    tl <- "green"
    summary_text <- sprintf("We found %d scale%s in the shared data, %smatched to a named instrument.",
                            n_groups, s(n_groups), if (n_groups == 1) "" else "each ")
  } else {
    tl <- "yellow"
    what <- c(
      if (n_unnamed > 0) sprintf("%d set%s of columns that we could not name", n_unnamed, s(n_unnamed)),
      if (n_unsure > 0) sprintf("%d scale%s named with medium or low confidence", n_unsure, s(n_unsure)),
      if (n_topic > 0) sprintf("%d scale%s named after what %s measure%s, not after an instrument",
                               n_topic, s(n_topic), if (n_topic == 1) "it" else "they",
                               if (n_topic == 1) "s" else ""),
      if (n_made > 0) sprintf("%d scale%s named by the language model, not from the paper", n_made, s(n_made)),
      if (n_orphan > 0) sprintf("%d score%s without item columns", n_orphan, s(n_orphan)),
      if (n_left > 0) sprintf("%d file%s with rating columns in no scale", n_left, s(n_left)))
    n_ok <- sum(table$recognised)
    summary_text <- sprintf("We recognised %d scale%s in the shared data, and found columns that could be a scale but were not recognised as one: %s.",
                            n_ok, s(n_ok), paste(what, collapse = ", "))
  }

  # the tasks, under the scales
  lines <- c(lines, task_lines)
  if (n_tasks > 0) {
    summary_text <- paste(
      if (n_groups == 0 && n_left == 0) "We found no columns in the shared data that could be the items of a scale." else summary_text,
      sprintf("We found %d experimental task%s in the trial-level data files%s.", n_tasks, s(n_tasks),
              if (n_task_problems > 0) ", but the names of some files do not make clear which task they hold or which files belong to one task" else ""))
    if (n_task_problems > 0) tl <- "yellow" else if (tl %in% c("na", "info")) tl <- "green"
  } else if (length(task_lines) && tl == "na") tl <- "info"
  if (length(found$outlined_files)) summary_text <- paste(c(summary_text, sprintf(
    "Not searched for scales or experimental tasks, because of the very many columns: %s.",
    paste(found$outlined_files, collapse = ", "))), collapse = " ")

  ids <- unique(c(paper_id(paper), table$paper_id))
  if (!length(ids)) ids <- .first_paper_id(paper, groups)
  per <- function(id) vapply(ids, function(i) sum(id %in% i), numeric(1), USE.NAMES = FALSE)
  summary_table <- data.frame(paper_id = ids)
  summary_table$scales_n <- per(table$paper_id)
  summary_table$scales_recognised_n <- per(table$paper_id[table$recognised])
  summary_table$scales_not_recognised_n <- summary_table$scales_n - summary_table$scales_recognised_n
  summary_table$rating_files_no_scale_n <- per(paper_of(unassigned$source_file))
  task_papers <- or_first(found$tasks$paper_id)
  summary_table$tasks_n <- per(task_papers)
  naming <- found$task_feedback$kind %in% c("no name", "split by name")
  summary_table$task_naming_findings_n <- per(task_papers[found$task_feedback$task[naming]])

  list(
    table = table,
    scales_osd = found$scales_osd,
    scale_unassigned = unassigned,
    scale_groups_dropped = found$scale_groups_dropped,
    tasks = found$tasks,
    task_feedback = found$task_feedback,
    summary_table = summary_table,
    na_replace = c(scales_n = 0, scales_recognised_n = 0, scales_not_recognised_n = 0,
                   rating_files_no_scale_n = 0, tasks_n = 0, task_naming_findings_n = 0),
    traffic_light = tl,
    report = lines,
    summary_text = summary_text
  )
}

# General advice for data files in which no scale and no experimental task
# was found: what makes the items of a scale and the trials of a task
# findable (see codebook_check for the scales, and .task_roles(),
# .task_rt_name(), .task_acc_words and .task_condition_points() for the
# tasks). Returns the lines of the report.
.scale_task_advice <- function() {
  c("#### Making scales and tasks findable",
    paste(
      "We found no questionnaire scales and no experimental tasks in the shared data files.",
      "If the data do hold them, they are stored or named in a way that we do not recognise.",
      "The following lets metacheck (and anyone reusing the data) find them."),
    paste(
      "**Scales:**",
      "\n- **Number the items, with one shared start**, and keep a scale's columns next to each other: `DASS_1`, `DASS_2`, ... `DASS_21`.",
      "\n- **Define the instrument in the paper with its abbreviation, and begin the column names with it.**",
      "\n- **Give the wording of each item**, as variable labels or in a codebook, or share the script that scores the scales.",
      sep = ""),
    paste(
      "**Experimental tasks:**",
      "\n- **Share the data of the single trials**, one row per trial, and not only the averages per participant. The file that the experiment program wrote (PsychoPy, jsPsych, Inquisit, E-Prime, OpenSesame, Gorilla, lab.js) is read as it is, but of E-Prime only the text file (.txt), not .edat or .edat2.",
      "\n- **Store them as a table with one header row of column names**, in a csv, tsv or Excel file. A file without column names, a table with one column per participant, or data stored only as a list in an R or MATLAB file are often not read as trials.",
      "\n- **Name the response time column `rt`**, or `response_time` or `reaction_time`, and use it for the time of one answer. Do not use these names for averages, totals or transformed times (`mean_rt`, `log_rt`).",
      "\n- **Name the column that says whether the answer was right `correct` or `accuracy`**, with 1 for right and 0 for wrong. A column of points, a score or a share of right answers is not read as right and wrong.",
      "\n- **Add a column that names the participant** (`participant`, `subject`), or store one file per participant, all in one folder and with the same columns.",
      "\n- **Give each condition a column of its own, with words as values**: a column `condition` or `congruency` with `congruent` and `incongruent`, not 1 and 2.",
      "\n- **Name the task** in the file name or in a column `task` (`stroop_sub01.csv`), with the name the paper uses, and mark the practice trials in a column (`practice`).",
      "\n- **Share the experiment program and the analysis script.** The columns the script groups by, and the variables of a PsychoPy Builder program (.psyexp), tell metacheck which columns are the conditions.",
      sep = ""))
}

# The arguments of report_module_run() for a list of modules in which codebook_check
# comes before scale_check: codebook_check finds the scales in its own run
# (extract_scales) and leaves their report to scale_check, so that the data
# files are read once. Without this, scale_check finds no scale results and
# runs codebook_check a second time. A value the caller gave for
# extract_scales is kept, and so are the other arguments.
.scale_check_args <- function(modules, args = list()) {
  at <- match(c("codebook_check", "scale_check"), modules)
  if (anyNA(at) || at[1] > at[2]) return(args)
  given <- args$codebook_check %||% list()
  if (!is.null(given$extract_scales)) return(args)
  args$codebook_check <- utils::modifyList(list(extract_scales = TRUE, scale_report = FALSE), given)
  args
}
