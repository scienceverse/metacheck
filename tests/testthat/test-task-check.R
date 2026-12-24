# The tasks in the trial-level files in the report: codebook_check finds
# them (extract_tasks), scale_check reports them with feedback on the names
# of the files (R/task-check.R).

tc_file <- function(path, who, n = 40) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(data.frame(participant = who, rt = round(stats::runif(n, 300, 900)),
                              correct = rep(c(1, 1, 1, 0), n / 4), condition = rep(c("a", "b"), n / 2)),
                   path, row.names = FALSE)
}
tc_run <- function(d, ...) module_run(test_paper("x"), "scale_check", local_path = d, local_only = TRUE, ...)

test_that("the feedback tells which files do not name their task", {
  expect_error(.task_check_feedback(bad_arg))
  expect_equal(nrow(.task_check_feedback(list())), 0)
  task <- function(...) utils::modifyList(list(files = "data/sub-01.csv", response_time_column = "rt",
                                               accuracy_column = "correct", repo_url = "r"), list(...))
  # a name that is only "data", a name of its own, a name of the dictionary
  expect_false(.task_check_named(task(name = "data", name_source = "the names of the files")))
  expect_false(.task_check_named(task()))
  expect_true(.task_check_named(task(name = "episodic_choice")))
  expect_true(.task_check_named(task(name = "exp1", standard_name = "Stroop task", standard_name_confidence = "medium")))
  expect_false(.task_check_named(task(standard_name = "Stroop task", standard_name_confidence = "low")))
  # two names in one folder with the same columns; the same name in two folders is the task run again
  two <- list(task(name = "nback-L1", files = "raw/03/03_nback-L1.csv"), task(name = "nback-R1", files = "raw/03/03_nback-R1.csv"))
  expect_equal(.task_check_feedback(two)$kind, "split by name")
  expect_equal(.task_check_feedback(two)$files, "`nback-L1` (03_nback-L1.csv); `nback-R1` (03_nback-R1.csv)")
  # also when a column of the files gives the names; not when each has a standard name of its own
  by_program <- lapply(two, function(t) utils::modifyList(t, list(name_source = "the column expName", standard_name = "n-back task",
                                                                  standard_name_confidence = "high")))
  expect_equal(.task_check_feedback(by_program)$kind, "split by name")
  by_program[[2]]$standard_name <- "Stroop task"
  expect_equal(nrow(.task_check_feedback(by_program)), 0)
  again <- list(task(name = "pgng", files = "s1/pgng.csv"), task(name = "pgng", files = "s2/pgng.csv"))
  expect_equal(nrow(.task_check_feedback(again)), 0)
  # versions, and tasks that a column tells apart
  fb <- .task_check_feedback(list(task(name = "stroop", versions = c("processed/a.csv", "processed/b.csv"))))
  expect_equal(fb$kind, "same trials")
  expect_equal(fb$files, "a.csv; b.csv")
  by_col <- list(task(name = "flanker", name_source = "the column task", files = "all.csv"),
                 task(name = "stroop", name_source = "the column task", files = "all.csv"))
  expect_equal(.task_check_feedback(by_col)$kind, "by a column")
})

test_that("the report lists the tasks and the findings, each kind with its advice", {
  tasks <- list(list(name = "stroop", name_source = "the names of the files", standard_name = "Stroop task",
                     standard_name_confidence = "high", files = c("stroop/sub-01.csv", "stroop/sub-02.csv"),
                     response_time_column = "rt", accuracy_column = "correct", phases = c("practice", "test"), repo_url = "r"),
                list(files = "data/trials.csv", response_time_column = "rt", repo_url = "r"))
  got <- .task_check_report(tasks, paper_only = "n-back task")
  txt <- paste(got$lines, collapse = "\n")
  expect_equal(got$lines[1], "#### Tasks")
  expect_match(txt, "We found 2 experimental tasks", fixed = TRUE)
  expect_match(txt, "**Stroop task** (`stroop`, from the names of the files): `sub-01.csv` and 1 more file", fixed = TRUE)
  expect_match(txt, "phases: practice, test", fixed = TRUE)
  expect_match(txt, "do not say which task they hold", fixed = TRUE)
  expect_match(txt, "1 task named in the manuscript has no matching data", fixed = TRUE)
  expect_equal(got$problems, 1)
  expect_equal(got$table$named, c(TRUE, FALSE))
  expect_match(txt, "- a task that its files do not name: `trials.csv`", fixed = TRUE)
  expect_equal(.task_check_report(list())$lines, character(0))
  # the tables of the files of trials among data_check's tables
  s <- data.frame(repo_url = "r", file_path = c("stroop/sub-01.csv", "stroop/sub-02.csv", "survey.xlsx", "data/trials.csv"),
                  source_file = c("stroop/sub-01.csv", "stroop/sub-02.csv", "survey.xlsx", "trials.csv"))
  keys <- c("stroop/sub-01.csv", "survey.xlsx [items]", "trials.csv [a]", "trials.csv [b]")
  expect_equal(.task_check_tables(tasks, s, keys), keys[c(1, 3, 4)])
  expect_equal(.task_check_tables(list(), s, keys), character(0))
  expect_error(.task_check_tables(bad_arg, s, keys))
  # long lists are cut
  many <- rep(tasks[2], 20)
  expect_match(paste(.task_check_report(many)$lines, collapse = "\n"), "and 5 more tasks", fixed = TRUE)
})

test_that("scale_check reports the tasks of the trial-level files and their file names", {
  llm_use(FALSE)
  set.seed(8)
  # files that name their task: nothing to act on
  d <- cbc_dir("tasks_named")
  for (i in 1:4) tc_file(file.path(d, "data", "stroop", sprintf("stroop_sub-%02d.csv", i)), i)
  sc <- tc_run(d)
  expect_equal(sc$traffic_light, "green")
  expect_equal(nrow(sc$tasks), 1)
  expect_equal(sc$tasks$standard_name, "Stroop task")
  expect_equal(sc$summary_table$tasks_n, 1)
  expect_equal(sc$summary_table$task_naming_findings_n, 0)
  expect_match(paste(sc$report, collapse = "\n"), "#### Tasks", fixed = TRUE)
  expect_no_match(paste(sc$report, collapse = "\n"), "Making scales and tasks findable", fixed = TRUE)
  # files that do not: yellow, with the advice
  d2 <- cbc_dir("tasks_unnamed")
  for (i in 1:4) tc_file(file.path(d2, "data", sprintf("sub-%02d.csv", i)), i)
  sc2 <- tc_run(d2)
  expect_equal(sc2$traffic_light, "yellow")
  expect_equal(sc2$task_feedback$kind, "no name")
  expect_match(paste(sc2$report, collapse = "\n"), "do not say which task they hold", fixed = TRUE)
  # codebook_check finds them only when asked, and reports them itself unless scale_report is FALSE
  cc <- module_run(test_paper("x"), "codebook_check", local_path = d2, local_only = TRUE)
  expect_false(cc$tasks_extracted)
  expect_equal(nrow(cc$tasks), 0)
  cc <- module_run(test_paper("x"), "codebook_check", local_path = d2, local_only = TRUE, extract_tasks = TRUE)
  expect_equal(cc$summary_table$trial_tasks_n, 1)
  expect_equal(cc$summary_table$trial_tasks_unnamed_n, 1)
  expect_match(paste(cc$report, collapse = "\n"), "#### Tasks", fixed = TRUE)
})

test_that("the files of a report are read from where they are on disk", {
  d <- withr::local_tempdir()
  set.seed(9)
  tc_file(file.path(d, "elsewhere", "a.csv"), 1)
  tc_file(file.path(d, "other", "b.csv"), 2)
  s <- data.frame(repo_url = "r", paper_id = "p", file_path = c("flanker/sub-01.csv", "flanker/sub-02.csv", "flanker/sub-03.csv"),
                  file_location = c(file.path(d, "elsewhere", "a.csv"), file.path(d, "other", "b.csv"), NA))
  found <- .task_check_find(s)
  expect_length(found, 1)
  expect_equal(found[[1]]$files, c("flanker/sub-01.csv", "flanker/sub-02.csv"))
  expect_equal(found[[1]]$standard_name, "Eriksen flanker task")
  expect_true(attr(found, "sampled"))
  expect_length(.task_check_find(NULL), 0)
  expect_equal(.task_at("root", "a/b.csv"), "root/a/b.csv")
})

test_that("a task whose files are named after the paper's task is not said to lack its name", {
  llm_use(FALSE)
  run <- function(files) {
    d <- withr::local_tempdir()
    for (i in seq_along(files)) tc_file(file.path(d, "data", files[i]), paste0("p", i))
    paper <- test_paper(c("Participants performed the metabites task.", "In the metabites task, they pressed a key.",
                          "Accuracy in the metabites task was high.", "The metabites task lasted ten minutes."))
    paste(module_run(paper, "scale_check", local_path = d, local_only = TRUE)$report, collapse = "\n")
  }
  named <- run(c("metabites_01.csv", "metabites_02.csv"))
  expect_match(named, "**metabites task** (`metabite`, from the names of the files)", fixed = TRUE)
  expect_no_match(named, "the files do not name it", fixed = TRUE)
  expect_match(run(c("sub-01.csv", "sub-02.csv")), "**metabites task** (the task the paper names; the files do not name it)",
               fixed = TRUE)
})
