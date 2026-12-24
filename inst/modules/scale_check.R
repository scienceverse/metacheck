#' Scale Check
#'
#' @description
#' This module reports the scales in the shared data: the sets of columns that
#' are the items of one questionnaire. It lists the scales it recognised, and
#' the columns that could be a scale but that it could not recognise as one,
#' with what the authors can do so that they are recognised. When the data
#' files hold columns but no scale and no experimental task was found, it
#' gives general advice on how to make scales and tasks findable. It says
#' nothing when there are no data files.
#'
#' @details
#' The scales are found by `codebook_check` (its `extract_scales = TRUE`),
#' from the columns and files of `data_check`: the names of the columns, their
#' answers, the labels of a codebook, the authors' scripts and stored scores
#' propose sets of columns, and a selection rule keeps the likely scales (see
#' `codebook_check` for what makes a scale easy to find and name). When
#' `codebook_check` ran with `extract_scales = TRUE` before this module in
#' the same run (`report()`, `report_module_run()`), its results are used
#' and nothing is read again; give it `scale_report = FALSE` there, so that
#' the scales are reported once, by this module. Otherwise this module runs
#' `codebook_check` itself, which reads the data again.
#'
#' The result is "na" when no set of columns could be a scale and no
#' experimental task was found ("info" when the data files hold columns and
#' either `codebook_check` saw no file with the columns of an experimental
#' task, then with the general advice, or only the paper or the names of
#' columns name a task), green when every scale found was matched with high
#' confidence to a named instrument and no file has rating columns left over,
#' or when only tasks were found and their file names give neither of the
#' first two findings below, and yellow when something could
#' be a scale but was not recognised as one: a set of columns without a name
#' or with a name of medium or low confidence, a set named after what the
#' paper says it measures and not after an instrument (scale_source "topic"),
#' a set that the language model named in words that are not the paper's
#' (scale_source "self_generated"), a score without its items, or a file with
#' five or more rating columns that are in no scale.
#'
#' Returns the scales as `scales_osd` (OpenScales records, OSD 1.1.0), which
#' [repo_file_metadata()] writes into the RO-Crate, `table` (one row per
#' scale), `scale_unassigned` (per data file, the rating columns in no
#' scale) and `scale_groups_dropped` (sets of columns proposed and rejected).
#'
#' Under the scales, the module reports the experimental tasks that
#' `codebook_check` found in the trial-level data files (its
#' `extract_tasks`): the name of each task and where it comes from, its
#' files, its response-time and accuracy columns and its phases, and
#' feedback on the names of the files: files that do not say which task they
#' hold, files of one folder that only their names keep apart (possibly one
#' task), files with the same trials as another (raw and processed
#' versions), and files in which only a column tells tasks or experiments
#' apart. The first two make the result yellow. No numbers of participants
#' or trials are given, as a report does not download every file of a task.
#' The tasks are returned as `tasks` (one row per task) and `task_feedback`
#' (one row per finding).
#'
#' <validation>This module has not been validated. All checks in the scale_check module have unknown error rates. Carefully evaluate the output of this module.</validation>
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object, or NULL to check local
#'   files only (see [test_paper()])
#' @param local_path optional path to a local directory, passed through to
#'   `codebook_check` when its scales are not already available
#' @param local_only if TRUE, skip online repository lookups (see `repo_check`)
#' @param scale_method how the sets of columns that are scales are chosen,
#'   when this module runs `codebook_check` itself (see `codebook_check`)
#' @param deposit_files names of files of the deposit that are not among the
#'   files checked, when this module runs `codebook_check` itself (see
#'   `codebook_check`)
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, but when it runs `codebook_check`, that check gets the same value: with TRUE it may send column names, codebook texts and sentences of the paper to the model
#'
#' @returns a list
scale_check <- function(paper, local_path = NULL, local_only = FALSE,
                        scale_method = c("rule", "groups"),
                        deposit_files = NULL,
                        llm = llm_use()) {
  scale_method <- match.arg(scale_method)

  # the scales codebook_check found, when it ran before this module with
  # extract_scales; otherwise it is run here
  if (isTRUE(get_prev_outputs("codebook_check", "scales_extracted"))) {
    found <- list(
      scale_groups = get_prev_outputs("codebook_check", "scale_groups"),
      scale_report = get_prev_outputs("codebook_check", "scale_report"),
      outlined_files = get_prev_outputs("codebook_check", "outlined_files"),
      scales_osd = get_prev_outputs("codebook_check", "scales_osd"),
      scale_unassigned = get_prev_outputs("codebook_check", "scale_unassigned"),
      table = get_prev_outputs("codebook_check", "table"),
      task_files_n = get_prev_outputs("codebook_check", "task_files_n"),
      tasks = get_prev_outputs("codebook_check", "tasks"),
      task_feedback = get_prev_outputs("codebook_check", "task_feedback"),
      task_report = get_prev_outputs("codebook_check", "task_report"),
      task_problems_n = get_prev_outputs("codebook_check", "task_problems_n"),
      scale_groups_dropped = get_prev_outputs("codebook_check", "scale_groups_dropped"))
  } else {
    args <- list(paper, "codebook_check", local_only = local_only, extract_scales = TRUE,
                 scale_method = scale_method, deposit_files = deposit_files, scale_report = FALSE)
    if (!is.null(local_path)) args$local_path <- local_path
    found <- do.call(module_run, args)
  }

  .scale_check_result(paper, found)
}
