# A Stroop task as one table of trials, with `n` participants, 40 test
# trials each (half congruent), some very slow responses, and some errors.
stroop_trials <- function(n = 20, seed = 5) {
  withr::local_seed(seed)
  do.call(rbind, lapply(seq_len(n), function(p) {
    cond <- rep(c("congruent", "incongruent"), 20)
    rt <- 500 + 50 * stats::rnorm(1) + ifelse(cond == "incongruent", 80, 0) + stats::rnorm(40, 0, 60)
    rt[sample(40, 2)] <- 3500 + stats::runif(2, 0, 1000)
    data.frame(participant = sprintf("s%02d", p), trial = seq_len(40), congruency = cond,
               rt = round(rt, 1), correct = as.integer(stats::runif(40) > .1))
  }))
}

test_that(".repo_metadata_tasks finds the summary columns of a task and how they were made", {
  d <- withr::local_tempdir()
  trials <- stroop_trials()
  utils::write.csv(trials, file.path(d, "stroop_trials.csv"), row.names = FALSE)
  keep <- trials$rt <= 3000
  m <- function(rows) tapply(trials$rt[rows], trials$participant[rows], mean)
  ids <- sort(unique(trials$participant))
  withr::local_seed(1)
  summary <- data.frame(
    pp = as.integer(sub("s", "", ids)),
    rt_congruent = as.numeric(m(trials$congruency == "congruent"))[seq_along(ids)],
    rt_incongruent_trimmed = as.numeric(m(trials$congruency == "incongruent" & keep)),
    error_pct = as.numeric(100 - 100 * tapply(trials$correct, trials$participant, mean)),
    stroop_effect = as.numeric(m(trials$congruency == "incongruent") - m(trials$congruency == "congruent")),
    noise = stats::runif(length(ids), 400, 900))
  utils::write.csv(summary, file.path(d, "participant_means.csv"), row.names = FALSE)
  writeLines("trials <- subset(trials, rt <= 3000)", file.path(d, "analysis.R"))

  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))
  expect_length(tasks, 1)
  s <- tasks[[1]]$summaries
  by_col <- stats::setNames(s, vapply(s, `[[`, "", "column"))
  expect_setequal(names(by_col), c("rt_congruent", "rt_incongruent_trimmed", "error_pct", "stroop_effect"))
  expect_equal(by_col$rt_congruent$participant_column, "pp")
  expect_equal(by_col$rt_congruent$condition, "congruency == 'congruent'")
  expect_equal(by_col$rt_congruent$exclusion, "none")
  expect_equal(by_col$rt_congruent$agreement, 1)
  expect_equal(by_col$rt_incongruent_trimmed$exclusion, "response times 0 to 3000 ms")
  expect_equal(by_col$rt_incongruent_trimmed$code, "analysis.R:1")
  expect_equal(by_col$error_pct$form, "as the percentage of errors")
  expect_equal(by_col$stroop_effect$statistic, "difference")
  expect_match(by_col$stroop_effect$difference, "incongruent minus congruent|congruent minus incongruent")

  # without summaries = FALSE no table is searched
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d), summaries = FALSE)
  expect_null(tasks[[1]]$summaries)
})

test_that("means over the correct trials are not labelled as over all trials (#915)", {
  d <- withr::local_tempdir()
  trials <- stroop_trials()
  # (response times that vary little within a participant, so that leaving
  # out the wrong answers moves no participant's mean by 1%)
  withr::local_seed(2)
  trials$rt <- round(500 + 5 * as.integer(factor(trials$participant)) +
                       ifelse(trials$congruency == "incongruent", 80, 0) + stats::rnorm(nrow(trials), 0, 15), 1)
  utils::write.csv(trials, file.path(d, "stroop_trials.csv"), row.names = FALSE)
  m <- function(rows) as.numeric(tapply(trials$rt[rows], trials$participant[rows], mean))
  right <- trials$correct == 1
  every <- rep(TRUE, nrow(trials))
  ids <- sort(unique(trials$participant))
  # for every participant the two differ by less than the 1% within which
  # a stored value agrees, so both rules agree; they are not the same
  off <- abs(m(right) - m(every)) / m(every)
  expect_lt(max(off), .01)
  expect_gt(mean(off > 0), .7)
  utils::write.csv(data.frame(pp = as.integer(sub("s", "", ids)), rt_all = m(every),
                              rt_correct = m(right)),
                   file.path(d, "participant_means.csv"), row.names = FALSE)
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))
  s <- tasks[[1]]$summaries
  by_col <- stats::setNames(s, vapply(s, `[[`, "", "column"))
  expect_equal(by_col$rt_all$trials, "all")
  expect_equal(by_col$rt_correct$trials, "correct")
  expect_equal(by_col$rt_correct$agreement, 1)
})

test_that("repo_file_metadata lists a task's summary columns in the crate", {
  d <- withr::local_tempdir()
  out <- withr::local_tempdir()
  trials <- stroop_trials()
  utils::write.csv(trials, file.path(d, "stroop_trials.csv"), row.names = FALSE)
  ids <- sort(unique(trials$participant))
  rows <- trials$congruency == "congruent"
  summary <- data.frame(participant = ids,
                        rt_congruent = as.numeric(tapply(trials$rt[rows], trials$participant[rows], mean)))
  utils::write.csv(summary, file.path(d, "participant_means.csv"), row.names = FALSE)

  path <- suppressMessages(repo_file_metadata(d, out, tasks = TRUE, quiet = TRUE))
  g <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  task <- Filter(function(e) identical(e[["@type"]], "metacheck:Task"), g)
  expect_length(task, 1)
  sc <- task[[1]][["metacheck:summaryColumns"]]
  expect_length(sc, 1)
  expect_equal(sc[[1]][["name"]], "rt_congruent")
  expect_equal(sc[[1]][["metacheck:sourceFile"]][["@id"]], "participant_means.csv")
  expect_equal(sc[[1]][["metacheck:participantVariable"]], "participant")
  expect_equal(sc[[1]][["metacheck:measure"]], "response time")
  expect_equal(sc[[1]][["metacheck:condition"]], "congruency == 'congruent'")
  expect_equal(sc[[1]][["metacheck:trialExclusion"]], "none")
  expect_equal(sc[[1]][["metacheck:agreement"]], 1)
  expect_equal(sc[[1]][["metacheck:numberOfParticipants"]], 20)
})

test_that(".task_code_bounds reads the exclusion bounds of a script", {
  f <- withr::local_tempfile(fileext = ".R")
  writeLines(c("d <- d %>% filter(rt > 200, rt < 4000)", "d2 <- subset(d, RT_sec >= 0.05)",
               "d <- d[abs(scale(d$rt)) < 2.5, ]", "x <- between(d$latency, 150, 3000)",
               "m <- mean(age > 18)"), f)
  b <- metacheck:::.task_code_bounds(f, "RT_sec")
  expect_setequal(b$bounds, c(200, 4000, .05, 150, 3000))
  expect_equal(b$sd, 2.5)
  expect_equal(b$where$line[b$where$number == 150], 4)
})

test_that(".task_id_key makes participant identifiers comparable", {
  expect_equal(metacheck:::.task_id_key(c("Sub-01", "s002.csv", " 7 "), "number"), c("1", "2", "7"))
  expect_equal(metacheck:::.task_id_key(c("P01_2020-01-05.csv"), "plain"), "p01_2020-01-05")
  expect_equal(metacheck:::.task_id_key("data/P01_x.csv", "digits"), "1")
})

test_that(".task_code_files leaves out the program that ran the experiment, copies and others' code", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "analysis")); dir.create(file.path(d, "copy")); dir.create(file.path(d, "node_modules"))
  writeLines(c("d <- read.csv('data.csv')", "d <- d[d$rt > 200, ]", "t.test(rt ~ cond, d)"),
             file.path(d, "analysis", "analysis.R"))
  file.copy(file.path(d, "analysis", "analysis.R"), file.path(d, "copy", "analysis.R"))
  writeLines(c("import pandas as pd", "d = pd.read_csv('data.csv')", "d = d[d.rt > 200]", "print(d.groupby('cond').rt.mean())"),
             file.path(d, "analysis", "analysis.py"))
  # an experiment PsychoPy's Builder wrote, and one written by hand
  writeLines(c("#!/usr/bin/env python", "\"\"\"", "This experiment was created using PsychoPy3 Experiment Builder (v2023.2.2),", "\"\"\"",
               "from psychopy import visual"), file.path(d, "task_lastrun.py"))
  writeLines(c("from psychopy import visual, event, core", "win = visual.Window()", "keys = event.waitKeys()", "win.flip()"),
             file.path(d, "run_experiment.py"))
  writeLines(c("Screen('OpenWindow', 0);", "KbWait;", "Screen('Flip', w);", "WaitSecs(1);"), file.path(d, "run_block.m"))
  writeLines("x <- 1", file.path(d, "node_modules", "helper.R"))
  expect_true(metacheck:::.task_code_is_experiment(file.path(d, "task_lastrun.py")))
  expect_true(metacheck:::.task_code_is_experiment(file.path(d, "run_experiment.py")))
  expect_true(metacheck:::.task_code_is_experiment(file.path(d, "run_block.m")))
  expect_false(metacheck:::.task_code_is_experiment(file.path(d, "analysis", "analysis.py")))
  expect_false(metacheck:::.task_code_is_experiment(file.path(d, "analysis", "analysis.R")))
  kept <- metacheck:::.task_code_files(d, list.files(d, recursive = TRUE))
  expect_setequal(basename(kept), c("analysis.R", "analysis.py"))
  expect_length(kept, 2)
  # no more than `max_bytes` of code are read
  expect_length(metacheck:::.task_code_files(d, list.files(d, recursive = TRUE), max_bytes = 100), 1)
  expect_length(metacheck:::.task_code_files(d, character(0)), 0)
  expect_error(metacheck:::.task_code_files(bad_arg))
})

test_that(".task_code_words and .task_named_in_code recognise a column a script works with", {
  d <- withr::local_tempdir()
  writeLines(c("d <- read.csv('data.csv')", "aggregate(rt ~ Cue.Type + `set size`, d, mean)", "d$group == \"young adults\""),
             file.path(d, "analysis.R"))
  words <- metacheck:::.task_code_words(file.path(d, "analysis.R"))
  expect_true(all(c("cue.type", "set size", "young adults") %in% words))
  expect_equal(metacheck:::.task_named_in_code(c("Cue Type", "set size", "colour"), words), c(TRUE, TRUE, FALSE))
  expect_equal(metacheck:::.task_named_in_code("x", character(0)), FALSE)
})
