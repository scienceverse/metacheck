# A jsPsych Stroop task with known numbers: `n` participants, one file each,
# 4 practice and 40 test trials, half congruent. Each participant has a
# speed of their own and a Stroop effect of their own, so the halves agree.
stroop_files <- function(dir, n = 20, seed = 3, seconds = FALSE) {
  withr::local_seed(seed)
  for (p in seq_len(n)) {
    speed <- 500 + 60 * stats::rnorm(1)
    effect <- 80 + 40 * stats::rnorm(1)
    cond <- rep(c("congruent", "incongruent"), 22)
    rt <- speed + ifelse(cond == "incongruent", effect, 0) + stats::rnorm(44, 0, 15)
    trials <- data.frame(
      trial_type = "html-keyboard-response",
      trial_index = seq_len(44) + 1,
      time_elapsed = cumsum(rt) + 3000,
      rt = if (seconds) rt / 1000 else rt,
      stimulus = paste0("<p style='color:", rep(c("red", "blue"), each = 22), "'>WORD", seq_len(44) %% 4, "</p>"),
      response = rep(c("f", "j"), each = 22),
      correct = c(rep("true", 40), rep("false", 4))[sample(44)],
      congruency = cond,
      phase = rep(c("practice", "test"), c(4, 40)))
    intro <- data.frame(trial_type = "instructions", trial_index = 1, time_elapsed = 3000,
                        rt = 2800, stimulus = NA, response = NA, correct = NA,
                        congruency = NA, phase = NA)
    utils::write.csv(rbind(intro, trials), file.path(dir, sprintf("stroop_%03d.csv", p)),
                     row.names = FALSE, na = "")
  }
  invisible(dir)
}

test_that(".repo_metadata_tasks puts the participants' files of one task together", {
  d <- withr::local_tempdir()
  stroop_files(d)
  writeLines("id,age\n1,20\n2,31", file.path(d, "demographics.csv"))
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))

  expect_length(tasks, 1)
  t <- tasks[[1]]
  expect_equal(t$name, "stroop")
  expect_equal(t$name_source, "the names of the files")
  expect_equal(t$software, "jsPsych")
  expect_length(t$files, 20)
  expect_equal(t$participants, 20)
  # the instruction screen is no trial, and practice trials are counted apart
  expect_equal(t$trials, list(median = 40, min = 40, max = 40))
  expect_equal(t$practice_trials, 4)
  expect_equal(t$response_options, 2)
  expect_equal(t$response_time_column, "rt")
  expect_equal(t$accuracy_column, "correct")
  expect_equal(t$condition_column, "congruency")
  expect_setequal(vapply(t$conditions, `[[`, "", "name"), c("congruent", "incongruent"))
})

test_that(".task_stats gives the means, the accuracy and the split-half reliability", {
  d <- withr::local_tempdir()
  stroop_files(d)
  files <- list.files(d, full.names = TRUE)
  all <- do.call(rbind, lapply(files, function(f) cbind(utils::read.csv(f), file = f)))
  test <- all[all$phase %in% "test", ]
  t <- metacheck:::.repo_metadata_tasks(d, list.files(d))[[1]]

  per <- tapply(test$rt[test$correct == "true"], test$file[test$correct == "true"], mean)
  expect_equal(t$response_time$mean, round(mean(per), 2))
  expect_equal(t$response_time$sd, round(stats::sd(per), 2))
  expect_equal(t$response_time$n, 20)
  expect_equal(t$response_time$recorded_unit, "ms")
  expect_equal(t$response_time$trials, "answered correctly")
  acc <- tapply(test$correct == "true", test$file, mean)
  expect_equal(t$accuracy$mean, round(mean(acc), 4))
  expect_equal(t$accuracy$chance, .5)
  expect_false(t$accuracy$near_chance)

  # stable differences between participants: the halves agree
  expect_gt(t$reliability$response_time$coefficient, .9)
  expect_equal(t$reliability$response_time$n, 20)
  diff <- t$reliability$condition_difference
  expect_equal(diff$contrast, "incongruent minus congruent")
  expect_gt(diff$coefficient, .7)
  expect_gt(diff$response_time$mean, 50)
  expect_equal(t$quality$no_response, 0)
  expect_equal(t$quality$faster_than_200_ms, 0)
})

test_that(".task_stats gives response times recorded in seconds in milliseconds", {
  d <- withr::local_tempdir()
  stroop_files(d, seconds = TRUE)
  t <- metacheck:::.repo_metadata_tasks(d, list.files(d))[[1]]
  expect_equal(t$response_time$recorded_unit, "s")
  expect_gt(t$response_time$mean, 300)
  expect_lt(t$response_time$mean, 800)
})

test_that("a participant without a wrong answer belongs to the task of the others (#914)", {
  d <- withr::local_tempdir()
  stroop_files(d)
  # three participants answer every trial correctly
  for (p in c(8, 13, 17)) {
    f <- file.path(d, sprintf("stroop_%03d.csv", p))
    trials <- utils::read.csv(f, colClasses = "character")
    trials$correct[trials$correct %in% "false"] <- "true"
    utils::write.csv(trials, f, row.names = FALSE, na = "")
  }
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))
  expect_length(tasks, 1)
  t <- tasks[[1]]
  expect_length(t$files, 20)
  expect_equal(t$participants, 20)
  expect_equal(t$accuracy_column, "correct")
  # the mean over all 20 participants of their share of right test trials
  share <- vapply(list.files(d, full.names = TRUE), function(f) {
    trials <- utils::read.csv(f)
    mean(trials$correct[trials$phase %in% "test"] %in% c("true", TRUE))
  }, numeric(1))
  expect_equal(sum(share == 1), 3)
  expect_equal(t$accuracy$mean, round(mean(share), 4))
  expect_equal(t$accuracy$n, 20)

  # a file on its own in which every answer is right has no accuracy column
  one <- withr::local_tempdir()
  file.copy(file.path(d, "stroop_008.csv"), one)
  alone <- metacheck:::.repo_metadata_tasks(one, list.files(one))
  expect_null(alone[[1]]$accuracy_column)
})

test_that(".task_adopt_correct takes the column only for the key of a scored table", {
  tbl <- function(v) data.frame(rt = 1:12, correct = v, .correct = NA)
  roles <- function(correct, one = NULL) {
    r <- c(.rt = "rt", .correct = correct)
    if (!is.null(one)) attr(r, "correct_one_value") <- one
    r
  }
  entry <- function(file, key_correct, ...) list(
    table = tbl(...), file = file, label = "", frame = "",
    key = paste(dirname(file), "rt", key_correct, "", "", sep = "\x01"))
  scored <- entry("a/s1.csv", "correct", rep(c(1, 0), 6)); scored$roles <- roles("correct")
  right <- entry("a/s2.csv", "NA", rep(1, 12)); right$roles <- roles(NA, "correct")
  elsewhere <- entry("b/s3.csv", "NA", rep(1, 12)); elsewhere$roles <- roles(NA, "correct")
  out <- metacheck:::.task_adopt_correct(list(scored, right, elsewhere))
  expect_equal(out[[2]]$key, scored$key)
  expect_equal(out[[2]]$roles[[".correct"]], "correct")
  expect_true(all(out[[2]]$table$.correct))
  # no scored table in folder b: unchanged
  expect_equal(out[[3]]$key, elsewhere$key)
  expect_true(is.na(out[[3]]$roles[[".correct"]]))
})

test_that(".task_split_half gives no coefficient below -1", {
  a <- c(1:10) + 0
  # halves that correlate at -1/2 would be corrected to -2
  b <- c(10, 9, 8, 7, 6, 1, 2, 3, 4, 5)
  expect_lt(stats::cor(a, b), -1 / 3)
  expect_null(metacheck:::.task_split_half(a, b))
  # a small negative correlation is still reported
  b <- c(5, 6, 4, 7, 3, 8, 2, 6, 5, 4)
  r <- stats::cor(a, b)
  expect_true(r < 0 && r > -1 / 3)
  expect_equal(metacheck:::.task_split_half(a, b)$coefficient, round(2 * r / (1 + r), 3))
})

test_that(".task_split_half needs ten participants", {
  expect_null(metacheck:::.task_split_half(1:9 + 0, 1:9 + 0))
  r <- metacheck:::.task_split_half(c(1:10) + 0, c(2, 1, 4, 3, 6, 5, 8, 7, 10, 9))
  rr <- stats::cor(1:10, c(2, 1, 4, 3, 6, 5, 8, 7, 10, 9))
  expect_equal(r$coefficient, round(2 * rr / (1 + rr), 3))
  expect_equal(r$n, 10)
})

test_that(".task_condition_column takes no column of answers or of the participant", {
  d <- data.frame(.participant = rep(c("a", "b"), each = 10), .kind = "x",
                  key_pressed = rep(c("f", "j"), 10), age = rep(c(20, 30), each = 10),
                  cue = rep(c("valid", "invalid"), 10))
  cols <- stats::setNames(rep(NA_character_, 8), metacheck:::.task_std_cols)
  expect_equal(metacheck:::.task_condition_column(d, rep(TRUE, 20), cols), "cue")
  expect_null(metacheck:::.task_condition_column(d[c(".participant", ".kind", "key_pressed", "age")],
                                                 rep(TRUE, 20), cols))
})

test_that("an Inquisit file of all participants is one task", {
  d <- withr::local_tempdir()
  withr::local_seed(1)
  iq <- data.frame(
    date = "2024-01-01", subject = rep(1:12, each = 30), blockcode = rep(rep(c("practice", "test"), c(6, 24)), 12),
    blocknum = rep(rep(1:2, c(6, 24)), 12), trialcode = rep(c("go", "go", "nogo"), 120),
    trialnum = rep(1:30, 12), response = rep(c(57, 57, 0), 120),
    correct = stats::rbinom(360, 1, .9), latency = round(stats::runif(360, 300, 700)),
    stimulusitem1 = "X")
  utils::write.table(iq, file.path(d, "gonogo_raw.iqdat"), sep = "\t", row.names = FALSE, quote = FALSE)
  t <- metacheck:::.repo_metadata_tasks(d, "gonogo_raw.iqdat")
  expect_length(t, 1)
  expect_equal(t[[1]]$name, "gonogo")
  expect_equal(t[[1]]$software, "Inquisit")
  expect_equal(t[[1]]$participants, 12)
  expect_equal(t[[1]]$participant_column, "subject")
  expect_equal(t[[1]]$trials$median, 24)
  expect_equal(t[[1]]$practice_trials, 6)
  expect_equal(t[[1]]$condition_column, "trialcode")
})

test_that("repo_file_metadata writes the tasks into the crate with tasks = TRUE", {
  d <- withr::local_tempdir()
  out <- withr::local_tempdir()
  stroop_files(d, n = 12)
  path <- suppressMessages(repo_file_metadata(d, out, tasks = TRUE, quiet = TRUE))
  g <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  task <- Filter(function(e) identical(e[["@type"]], "metacheck:Task"), g)
  expect_length(task, 1)
  expect_equal(task[[1]][["@id"]], "#task-1")
  expect_equal(task[[1]][["metacheck:numberOfParticipants"]], 12)
  expect_length(task[[1]][["metacheck:sourceFiles"]], 12)
  expect_equal(task[[1]][["metacheck:responseTime"]][["unit"]], "ms")
  file <- Filter(function(e) identical(e[["@id"]], "stroop_001.csv"), g)[[1]]
  expect_equal(file[["metacheck:tasks"]][[1]][["@id"]], "#task-1")

  # without `tasks`, no task is written
  path <- suppressMessages(repo_file_metadata(d, out, quiet = TRUE))
  g <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  expect_length(Filter(function(e) identical(e[["@type"]], "metacheck:Task"), g), 0)
})

test_that("repo_file_metadata adds the tasks to a description from its parts without the checks", {
  d <- withr::local_tempdir()
  out <- withr::local_tempdir()
  parts <- withr::local_tempfile(fileext = ".rds")
  stroop_files(d, n = 12)
  # (the paper is given to the first call only, which stores it in the parts)
  suppressMessages(repo_file_metadata(d, out, parts = parts, paper = demopaper("stroop_effect"), quiet = TRUE))
  before <- readRDS(parts)
  expect_null(before$parts$tasks)

  path <- suppressMessages(repo_file_metadata(d, out, parts = parts, checks = FALSE, tasks = TRUE, quiet = TRUE))
  g <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  task <- Filter(function(e) identical(e[["@type"]], "metacheck:Task"), g)
  expect_length(task, 1)
  expect_equal(task[[1]][["metacheck:numberOfParticipants"]], 12)
  file <- Filter(function(e) identical(e[["@id"]], "stroop_001.csv"), g)[[1]]
  expect_equal(file[["metacheck:tasks"]][[1]][["@id"]], "#task-1")
  # named from the paper the parts hold, as no paper was given now
  expect_equal(task[[1]][["metacheck:standardName"]], "Stroop task")
  expect_equal(task[[1]][["metacheck:nameConfidence"]], "high")
  # the parts now hold the tasks; what the checks found is as it was
  after <- readRDS(parts)
  expect_length(after$parts$tasks$value, 1)
  for (part in c("repo_check", "data_check", "codebook_check", "files"))
    expect_identical(after$parts[[part]], before$parts[[part]])

  # a later rebuild from the parts keeps the tasks
  path <- suppressMessages(repo_file_metadata(output_dir = out, parts = parts, checks = FALSE, quiet = TRUE))
  g <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  expect_length(Filter(function(e) identical(e[["@type"]], "metacheck:Task"), g), 1)

  # the tasks need the files
  expect_error(repo_file_metadata(output_dir = out, parts = parts, checks = FALSE, tasks = TRUE, quiet = TRUE),
               "needs `repo_dir`")
})

# The Stroop task of stroop_files() as one table with a participant column.
stroop_table <- function(n = 20, seed = 3) {
  d <- withr::local_tempdir()
  stroop_files(d, n = n, seed = seed)
  files <- list.files(d, full.names = TRUE)
  do.call(rbind, lapply(seq_along(files), function(i)
    cbind(participant = sprintf("p%02d", i), utils::read.csv(files[i]))))
}

test_that(".repo_metadata_tasks counts the trials of a copy in another format once", {
  d <- withr::local_tempdir()
  tbl <- stroop_table()
  utils::write.csv(tbl, file.path(d, "stroop_data.csv"), row.names = FALSE, na = "")
  saveRDS(tbl, file.path(d, "stroop_data.rds"))
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))

  expect_length(tasks, 1)
  expect_setequal(tasks[[1]]$files, c("stroop_data.csv", "stroop_data.rds"))
  expect_equal(tasks[[1]]$participants, 20)
  expect_equal(tasks[[1]]$trials$median, 40)
})

test_that(".repo_metadata_tasks keeps files of the same participants apart as sessions", {
  d <- withr::local_tempdir()
  utils::write.csv(stroop_table(seed = 3), file.path(d, "stroop_session1.csv"), row.names = FALSE, na = "")
  utils::write.csv(stroop_table(seed = 4), file.path(d, "stroop_session2.csv"), row.names = FALSE, na = "")
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))

  expect_length(tasks, 2)
  expect_equal(vapply(tasks, function(t) t$files, ""), c("stroop_session1.csv", "stroop_session2.csv"))
  expect_equal(vapply(tasks, function(t) t$trials$median, 0), c(40, 40))
  expect_equal(vapply(tasks, `[[`, 0, "participants"), c(20, 20))
  expect_equal(vapply(tasks, `[[`, "", "name"), c("stroop_session1", "stroop_session2"))
})

test_that(".task_file_tables splits a file by its task column only when the tasks follow each other", {
  d <- withr::local_tempdir()
  tbl <- stroop_table()
  # task switching: the task changes from trial to trial, one task
  tbl$task <- ifelse(tbl$trial_index %% 2 == 0, "colour", "word")
  utils::write.csv(tbl, file.path(d, "switching.csv"), row.names = FALSE, na = "")
  res <- metacheck:::.task_file_tables(file.path(d, "switching.csv"))
  expect_length(res$tables, 1)
  expect_null(res$label_source)

  # two tasks, one after the other
  tbl$task <- ifelse(tbl$trial_index <= 23, "colour", "word")
  utils::write.csv(tbl, file.path(d, "blocked.csv"), row.names = FALSE, na = "")
  res <- metacheck:::.task_file_tables(file.path(d, "blocked.csv"))
  expect_setequal(names(res$tables), c("colour", "word"))
  expect_equal(res$label_source, "the column task")
})

test_that(".task_file_tables splits a file into the parts of a study, practice staying with its part", {
  d <- withr::local_tempdir()
  tbl <- stroop_table()
  # practice, then learning and test parts that follow each other; the
  # instruction row belongs to no part
  tbl$stage <- ifelse(tbl$phase %in% "practice", "practice",
                      ifelse(tbl$trial_index <= 25, "learning", "transfer"))
  tbl$stage[tbl$trial_type == "instructions"] <- "instructions"
  utils::write.csv(tbl, file.path(d, "stages.csv"), row.names = FALSE, na = "")
  res <- metacheck:::.task_file_tables(file.path(d, "stages.csv"))
  expect_equal(res$label_source, "the column stage")
  expect_setequal(names(res$tables), c("learning", "transfer"))
  expect_true(all(res$tables$learning$phase[res$tables$learning$stage == "practice"] == "practice"))
  expect_false(any(res$tables$learning$trial_type == "instructions"))

  tasks <- metacheck:::.repo_metadata_tasks(d, "stages.csv")
  expect_equal(vapply(tasks, `[[`, "", "name"), c("learning", "transfer"))
  expect_equal(tasks[[1]]$practice_trials, 4)
  expect_equal(tasks[[1]]$trials$median, 20)
  expect_equal(tasks[[2]]$trials$median, 20)

  # parts named by numbers get the column's name
  tbl$stage <- ifelse(tbl$trial_index <= 25, "1", "2")
  utils::write.csv(tbl, file.path(d, "numbered.csv"), row.names = FALSE, na = "")
  res <- metacheck:::.task_file_tables(file.path(d, "numbered.csv"))
  expect_setequal(names(res$tables), c("stage 1", "stage 2"))
})

test_that(".task_roles takes a participant's number before a session's or a trial's", {
  tbl <- stroop_table(n = 6)
  tbl$session_id <- paste0(tbl$participant, "_", seq_len(nrow(tbl)) %/% 5)
  tbl$participantTrialIndex <- seq_len(nrow(tbl))
  names(tbl)[names(tbl) == "participant"] <- "user_id"
  expect_equal(metacheck:::.task_roles(tbl)[[".participant"]], "user_id")
  # Gorilla's private ID before its public one
  g <- data.frame(`Participant Public ID` = rep(c("a", "b"), each = 30),
                  `Participant Private ID` = rep(c("101", "102"), each = 30), check.names = FALSE)
  expect_equal(metacheck:::.task_roles(g)[[".participant"]], "Participant Private ID")
})

test_that(".task_roles takes no participant column that is empty in most trials", {
  # a recruitment code written in one row per participant, before `participant`
  tbl <- stroop_table(n = 6)
  code <- paste0("557MU", tbl$participant)
  code[duplicated(tbl$participant)] <- ""
  tbl <- cbind(Subject = code, tbl)
  expect_equal(metacheck:::.task_roles(tbl)[[".participant"]], "participant")
  # the only column with a participant's name is kept, also when half empty
  tbl$participant <- NULL
  expect_equal(metacheck:::.task_roles(tbl)[[".participant"]], "Subject")
})

test_that(".task_roles finds an unnamed participant column by how the rows are ordered", {
  tbl <- stroop_table(n = 6)
  names(tbl)[names(tbl) == "participant"] <- "kod"
  expect_equal(metacheck:::.task_roles(tbl)[[".participant"]], "kod")
  # blocked conditions in words fill stretches of rows too, but name no participant
  one <- tbl[tbl$kod == "p01", ]
  one <- one[rep(seq_len(nrow(one)), 3), ]
  one$kod <- NULL
  one$emotion <- rep(c("happy", "sad", "angry"), each = nrow(one) / 3)
  expect_true(is.na(metacheck:::.task_roles(one)[[".participant"]]))
})

test_that("files that each name the software's default participant number are one participant each", {
  d <- withr::local_tempdir()
  stroop_files(d, n = 8)
  for (f in list.files(d, full.names = TRUE)) {
    x <- utils::read.csv(f)
    x$subject_nr <- if (basename(f) == "stroop_001.csv") 1 else 0
    utils::write.csv(x, f, row.names = FALSE)
  }
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d))
  expect_equal(tasks[[1]]$participants, 8)
})

test_that(".repo_metadata_tasks counts a copy in another folder with other column names once", {
  d <- withr::local_tempdir()
  tbl <- stroop_table()
  utils::write.csv(tbl, file.path(d, "stroop_data.csv"), row.names = FALSE, na = "")
  dir.create(file.path(d, "export"))
  other <- tbl
  names(other)[names(other) == "rt"] <- "Target.RT"
  names(other)[names(other) == "participant"] <- "Subject"
  utils::write.csv(other, file.path(d, "export", "session_export.csv"), row.names = FALSE, na = "")
  tasks <- metacheck:::.repo_metadata_tasks(d, list.files(d, recursive = TRUE))
  expect_length(tasks, 1)
  expect_setequal(tasks[[1]]$files, c("stroop_data.csv", "export/session_export.csv"))
  expect_equal(tasks[[1]]$participants, 20)
})

test_that(".task_roles chooses the same response time in versions of one experiment, and no key to go on", {
  withr::local_seed(2)
  version <- function(n1, n2) data.frame(
    participant = "p1",
    reading.keys = "space", reading.rt = c(stats::runif(n1 + n2 - 2, .5, 2), NA, NA),
    q1.keys = c(sample(1:7, n1, TRUE), rep(NA, n2)), q1.rt = c(stats::runif(n1, .5, 2), rep(NA, n2)),
    q2.keys = c(rep(NA, n1), sample(1:7, n2, TRUE)), q2.rt = c(rep(NA, n1), stats::runif(n2, .5, 2)))
  expect_equal(metacheck:::.task_roles(version(40, 32))[[".rt"]], "q1.rt")
  expect_equal(metacheck:::.task_roles(version(32, 40))[[".rt"]], "q1.rt")
})

test_that(".task_condition_column prefers a column with as many trials of each value", {
  # two columns the authors' script names: `stage` has 15 and 5 trials per
  # participant, `flanker` 10 and 10
  d <- data.frame(.participant = rep(c("a", "b", "c"), each = 20), .kind = "x",
                  stage = rep(c(rep("early", 15), rep("late", 5)), 3),
                  flanker = rep(c("left", "right"), 30),
                  side = rep(c("up", "up", "down", "down"), 15))
  cols <- stats::setNames(rep(NA_character_, 8), metacheck:::.task_std_cols)
  got <- metacheck:::.task_condition_column(d, rep(TRUE, 60), cols, code_words = c("stage", "flanker", "side"))
  expect_equal(as.vector(got), "flanker")
  # the other columns with enough points are factors of the task too, the
  # balanced one first
  expect_equal(attr(got, "others"), c("side", "stage"))
  stats <- metacheck:::.task_stats(cbind(d, .rt = 500 + seq_len(60), .correct = 1, .trial = NA, .block = NA,
                                         .response = NA, .stimulus = NA),
                                   cols, code_words = c("stage", "flanker", "side"))
  expect_equal(stats$condition_column, "flanker")
  expect_equal(stats$other_condition_columns, c("side", "stage"))
})

test_that("a column the scripts divide the data by is preferred as the condition", {
  txt <- c("m <- lmer(rt ~ validity * soa_ms + (1 | id), data = d)",
           "d %>% group_by(id, Block.Type) %>% summarise(m = mean(rt))",
           "ggplot(d, aes(x = lag, y = rt, colour = 'emotion')) + facet_wrap(~ site)",
           "print(nothing_here)")
  got <- .task_code_groupings(txt)
  expect_true(all(c("validity", "soa_ms", "block.type", "lag", "emotion", "site") %in% got))
  expect_false("nothing_here" %in% got)
  expect_equal(.task_code_groupings(character(0)), character(0))

  dir <- withr::local_tempdir()
  writeLines(txt, file.path(dir, "analysis.R"))
  words <- .task_code_words(file.path(dir, "analysis.R"))
  expect_true("nothing_here" %in% words)
  expect_true("validity" %in% attr(words, "groupings"))

  # two columns alike in every other way: the one in the formula wins
  d <- data.frame(.participant = rep(c("a", "b", "c"), each = 20), .kind = "x",
                  hand = rep(c("l", "r"), 30), lag = rep(c("one", "one", "three", "three"), 15))
  cols <- stats::setNames(rep(NA_character_, 8), .task_std_cols)
  expect_equal(as.vector(.task_condition_column(d, rep(TRUE, 60), cols, code_words = words)), "lag")
  expect_equal(as.vector(.task_condition_column(d, rep(TRUE, 60), cols)), "hand")
})

test_that(".task_condition_points and the limits of a condition column", {
  # a name that says condition, even values
  expect_equal(.task_condition_points("congruency", c("con", "inc"), .5, 0, TRUE), 2 + 2 + .75 + 2 + 1 + 1 - .5)
  # a column of answers with numbers as values
  expect_lt(.task_condition_points("key_resp", c("1", "2"), .5, 0, FALSE), .task_condition_min)
  expect_error(.task_condition_points(bad_arg))
  d <- data.frame(.participant = rep(c("a", "b", "c"), each = 40), .kind = "x",
                  group = rep(c("young", "old", "old"), each = 40),
                  cue = rep(c("valid", "invalid"), 60),
                  rare_cue = rep(c(rep("valid", 39), "invalid"), 3))
  cols <- stats::setNames(rep(NA_character_, 8), .task_std_cols)
  got <- .task_condition_column(d, rep(TRUE, 120), cols)
  # `group` does not change within a participant, so it is no condition of
  # the task
  expect_equal(as.vector(got), "cue")
  expect_false("group" %in% attr(got, "others"))
})

test_that(".task_read_table leaves out the version lines Inquisit writes between the rows", {
  d <- withr::local_tempdir()
  rows <- paste("051710", "12:32", rep(101:104, each = 6), "trial", 1, 1:6, 23, 1, 400 + 1:24, sep = "\t")
  lines <- c(paste(c("date", "time", "subject", "trialcode", "blocknum", "trialnum", "response", "correct", "latency"),
                   collapse = "\t"), "Inq.3.0.2.0", rows[1:12], "Inq.3.0.2.0", rows[13:24])
  writeLines(lines, file.path(d, "raw.dat"))
  expect_equal(metacheck:::.task_without_version_lines(file.path(d, "other.csv")), file.path(d, "other.csv"))
  df <- metacheck:::.task_read_table(file.path(d, "raw.dat"))
  expect_equal(nrow(df), 24)
  expect_true(all(c("subject", "latency", "correct") %in% names(df)))
  roles <- metacheck:::.task_roles(df)
  expect_equal(roles[[".rt"]], "latency")
  expect_equal(roles[[".participant"]], "subject")
})

test_that("similar files without trials are sampled, and a task is cut at max_rows", {
  dir <- withr::local_tempdir()
  for (i in 1:12) { res <- list(estimate = i); save(res, file = file.path(dir, sprintf("Results%02d.Rdata", i))) }
  withr::local_seed(1)
  for (i in 1:14) {
    dat <- data.frame(subject = i, rt = round(runif(40, 300, 900)), correct = rbinom(40, 1, .8),
      condition = rep(c("a", "b"), 20))
    utils::write.csv(dat, file.path(dir, sprintf("sub%02d.csv", i)), row.names = FALSE)
  }
  opened <- character(0)
  testthat::local_mocked_bindings(.task_file_frames = function(path, ...) { opened <<- c(opened, basename(path)); NULL })
  tasks <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE)
  # three of the twelve result files are opened, and every file with trials
  expect_equal(sum(grepl("^Results", opened)), 3)
  expect_equal(sum(grepl("^sub", opened)), 14)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 14)
  expect_null(tasks[[1]]$files_read)
  # no more tables are kept once the task has `max_rows` rows of trials
  # (the first three files of 40 rows)
  rows <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE, max_rows = 100)
  expect_equal(length(rows[[1]]$files), 14)
  expect_equal(rows[[1]]$files_read, 3)
  expect_equal(rows[[1]]$participants, 3)
  # the crate says how many files were read
  ent <- .rocrate_tasks(rows, .repo_metadata_id(rows[[1]]$files))$entities[[1]]
  expect_equal(ent[["metacheck:numberOfFiles"]], 14)
  expect_equal(ent[["metacheck:numberOfFilesRead"]], 3)
  # with the option of the data checks off, every file is read
  withr::local_options(metacheck.sample_similar = FALSE)
  opened <- character(0)
  all <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE)
  expect_equal(sum(grepl("^Results", opened)), 12)
  expect_null(all[[1]]$files_read)
})

test_that("a task gets its standard name from the dictionary of tasks", {
  name_of <- function(...) .task_standard_name(...)$standard_name
  expect_error(.task_standard_name(bad_arg))
  expect_equal(name_of("DFStroop", "data/sub_01.csv"), "Stroop task")
  expect_equal(name_of(NULL, "gonogo/p1.csv"), "go/no-go task")
  expect_equal(name_of(NULL, "exp/2back_s1.csv"), "n-back task")
  expect_equal(name_of(NULL, "exp/flanker_s1.csv"), "Eriksen flanker task")
  # the name with the most words wins
  expect_equal(name_of("colorword stroop", "a/b.csv"), "color-word stroop task")
  # no name from a part of a word, or from a measure
  expect_null(.task_standard_name(NULL, "feedback/s1.csv"))
  expect_null(.task_standard_name("reaction time", "rt/s1.csv"))
  # a one-word name that is an ordinary word, and an acronym: only with the paper
  expect_null(.task_standard_name("recall", "x/recall_1.csv"))
  expect_equal(name_of("recall", "x/recall_1.csv", "They then did a recall test."), "recall test")
  expect_null(.task_standard_name("IAT", "exp/s1.csv"))
  with_paper <- .task_standard_name("IAT", "exp/s1.csv", "the Implicit Association Task was used")
  expect_equal(with_paper$standard_name, "Implicit Association Task")
  expect_equal(with_paper$confidence, "high")
  expect_equal(.task_standard_name("stroop", "a/b.csv")$confidence, "medium")
  # the tasks of a folder, and the crate
  tasks <- .task_standard_names(list(list(name = "stroop", files = "d/s.csv"), list(name = "other", files = "d/o.csv")),
                                demopaper("stroop_effect"))
  expect_equal(tasks[[1]]$standard_name, "Stroop task")
  expect_equal(tasks[[1]]$standard_name_confidence, "high")
  expect_null(tasks[[2]]$standard_name)
  ent <- .rocrate_tasks(tasks, .repo_metadata_id(c("d/s.csv", "d/o.csv")))$entities
  expect_equal(ent[[1]][["metacheck:standardName"]], "Stroop task")
  expect_match(ent[[1]][["sameAs"]], "cognitiveatlas")
  expect_null(ent[[2]][["metacheck:standardName"]])
  expect_equal(.task_standard_names(list()), list())
})

test_that("tasks that the Cognitive Atlas does not list are in the dictionary", {
  added <- metacheck::tasks[metacheck::tasks$source == "metacheck", ]
  expect_true(nrow(added) > 0)
  expect_true(all(added$atlas_id == "" & added$url == ""))
  expect_true(all(metacheck::tasks$atlas_id[metacheck::tasks$source == "cognitive_atlas"] != ""))
  expect_false(any(duplicated(tolower(metacheck::tasks$name[metacheck::tasks$source == "metacheck"]))))
  found <- .task_standard_name(NULL, "exp/dot_probe_s1.csv")
  expect_equal(found$standard_name, "dot-probe task")
  # a word such as "task" inside the name may be left out, and an acronym in
  # brackets after the name is not part of it
  expect_equal(.task_standard_name("voluntary switching", "a/b.csv")$standard_name, "voluntary task switching")
  expect_equal(.task_standard_name(NULL, "ultimatum_game/p1.csv")$standard_name, "Ultimatum Game (UG)")
  # no page in the Cognitive Atlas: no address in the crate
  tasks <- .task_standard_names(list(list(name = "dotprobe", files = "d/s.csv")))
  expect_equal(tasks[[1]]$standard_name, "dot-probe task")
  expect_null(tasks[[1]]$standard_name_url)
  ent <- .rocrate_tasks(tasks, .repo_metadata_id("d/s.csv"))$entities
  expect_null(ent[[1]][["sameAs"]])
})

test_that("the columns of a task and the paper together give a standard name", {
  task <- list(name = "data", files = "d/data.csv", condition_column = "congruency",
               conditions = list(list(name = "congruent"), list(name = "incongruent")))
  simon <- c("Participants did a Simon task.", "The Simon task had 200 trials.", "A Stroop task was not used.")
  expect_error(.task_name_from_columns(bad_arg, simon))
  found <- .task_name_from_columns(task, simon)
  expect_equal(found$standard_name, "Simon task")
  expect_equal(found$confidence, "medium")
  # not without a paper, with one sentence only, or when two tasks that fit are named as often
  expect_null(.task_name_from_columns(task, character(0)))
  expect_null(.task_name_from_columns(task, simon[1]))
  expect_null(.task_name_from_columns(task, c(simon[1:2], "A Stroop task followed.", "The Stroop task was short.")))
  # not when the columns do not fit the task that the paper names
  other <- list(name = "data", files = "d/data.csv", condition_column = "group", conditions = list(list(name = "a"), list(name = "b")))
  expect_null(.task_name_from_columns(other, simon))
  expect_equal(.task_name_from_columns(list(name = "x", files = "d/x.csv", condition_column = "Lexicality"),
    c("A lexical decision task was used.", "In the lexical decision task, words were shown."))$standard_name, "lexical decision task")
})

test_that("one folder per participant is one task", {
  expect_error(.task_file_family(bad_arg))
  expect_equal(.task_file_family("a/stroop_01.csv"), "stroop_#")
  expect_false(.task_file_family("a/stroop_01.csv") == .task_file_family("a/flanker_01.csv"))
  dir <- withr::local_tempdir()
  one <- function(who, n = 40) data.frame(participant = who, rt = round(stats::runif(n, 300, 900)),
    correct = rep(c(1, 1, 1, 0), n / 4), condition = rep(c("a", "b"), n / 2))
  set.seed(1)
  for (p in c("anna", "ben", "cleo", "dev")) {
    dir.create(file.path(dir, "raw", p), recursive = TRUE)
    utils::write.csv(one(p), file.path(dir, "raw", p, paste0(p, "_session.csv")), row.names = FALSE)
  }
  tasks <- .repo_metadata_tasks(dir, list.files(dir, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 4)
  expect_equal(length(tasks[[1]]$files), 4)
  # folders that each hold several participants stay tasks of their own
  dir2 <- withr::local_tempdir()
  for (e in c("exp1", "exp2", "exp3")) {
    dir.create(file.path(dir2, e))
    utils::write.csv(do.call(rbind, lapply(paste0(e, "_p", 1:5), one)), file.path(dir2, e, "trials.csv"), row.names = FALSE)
  }
  tasks2 <- .repo_metadata_tasks(dir2, list.files(dir2, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks2), 3)
})

test_that("the files PsychoPy saves of a session are one task, linked to its program", {
  expect_error(.task_session_forms(bad_arg))
  stamped <- c("d/01_s_2026-03-06_15h07.09.142.csv", "d/01_s_2026-03-06_15h07.09.142.xlsx",
               "d/01_s_2026-03-06_15h07.09.142_trials_2.csv", "e/01_s_2026-03-06_15h07.09.142_trials.csv",
               "d/x.csv", "d/02_s_2020_May_19_1620.csv", "d/02_s_2020_May_19_1620.xlsx")
  expect_equal(.task_session_forms(stamped), c(NA, 1, 1, NA, NA, NA, 6))
  expect_equal(.task_session_forms(character(0)), integer(0))

  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "data"))
  set.seed(2)
  session <- function(who, n = 40) data.frame(participant = who, expName = "gaze", psychopyVersion = "2026.1.1",
    frameRate = 60, trials.thisN = seq_len(n) - 1, validity = rep(c("valid", "invalid"), n / 2),
    key_resp.rt = round(stats::runif(n, .3, .9), 3), key_resp.corr = rep(c(1, 1, 1, 0), n / 4))
  for (p in c("anna", "ben", "cleo")) {
    d <- session(p)
    stem <- file.path(dir, "data", paste0(p, "_gaze_2026-03-06_15h07.09.142"))
    utils::write.csv(d, paste0(stem, ".csv"), row.names = FALSE)
    utils::write.csv(d, paste0(stem, "_trials.csv"), row.names = FALSE)
  }
  writeLines(c('<?xml version="1.0" ?>', '<PsychoPy2experiment encoding="utf-8" version="2026.1.1">',
    '<Settings><Param val="gaze" valType="str" updates="None" name="expName"/></Settings>',
    '<Routines/>', '<Flow>', '<LoopInitiator loopType="TrialHandler" name="trials">',
    '<Param name="conditions" updates="None" val="[{\'validity\': \'valid\', \'corrAns\': \'f\'}, {\'validity\': \'invalid\', \'corrAns\': \'j\'}]" valType="str"/>',
    '<Param name="conditionsFile" updates="None" val="conditions.xlsx" valType="file"/>',
    '<Param name="isTrials" updates="None" val="True" valType="bool"/>',
    '<Param name="nReps" updates="None" val="5" valType="num"/>', '</LoopInitiator>', '</Flow>',
    '</PsychoPy2experiment>'), file.path(dir, "gaze.psyexp"))

  program <- .task_psychopy_program(file.path(dir, "gaze.psyexp"))
  expect_equal(program$name, "gaze")
  expect_equal(program$loops$name, "trials")
  expect_equal(program$loops$repetitions, 5)
  expect_true(program$loops$trials)
  expect_equal(program$loops$conditions_file, "conditions.xlsx")
  expect_equal(program$loops$variables, "validity\tcorrAns")
  expect_null(.task_psychopy_program(file.path(dir, "none.psyexp")))
  expect_equal(.task_program_of("gaze", list(`a/gaze.psyexp` = program)), "a/gaze.psyexp")
  expect_equal(.task_program_of("gaze trials", list(`a/gaze.psyexp` = program)), "a/gaze.psyexp")
  expect_true(is.na(.task_program_of("stroop", list(`a/gaze.psyexp` = program))))
  expect_true(is.na(.task_program_of("gaze", list())))

  opened <- character(0)
  real <- .task_file_tables
  testthat::local_mocked_bindings(.task_file_tables = function(path, df = NULL) {
    opened <<- c(opened, basename(path))
    real(path, df)
  })
  paths <- list.files(dir, recursive = TRUE)
  tasks <- .repo_metadata_tasks(dir, paths, summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 3)
  # the files per loop are listed with the task, and were not read
  expect_equal(length(tasks[[1]]$files), 6)
  expect_false(any(grepl("_trials", opened)))
  expect_equal(tasks[[1]]$program, "gaze.psyexp")
  ent <- .rocrate_tasks(tasks, .repo_metadata_id(paths))$entities[[1]]
  expect_equal(ent[["metacheck:program"]][["@id"]], .repo_metadata_id("gaze.psyexp"))
  expect_null(.rocrate_tasks(tasks, .repo_metadata_id(tasks[[1]]$files))$entities[[1]][["metacheck:program"]])
})

test_that("data frames of a workspace with one participant each are one task", {
  dir <- withr::local_tempdir()
  set.seed(3)
  one <- function(who, n = 40) data.frame(participant = who, task = "gaze", rt = round(stats::runif(n, 300, 900)),
    correct = rep(c(1, 1, 1, 0), n / 4), condition = rep(c("a", "b"), n / 2))
  p1 <- one("anna"); p2 <- one("ben"); p3 <- one("cleo"); p4 <- one("dev")
  save(p1, p2, p3, p4, file = file.path(dir, "all.RData"))
  tasks <- .repo_metadata_tasks(dir, "all.RData", summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 4)
})

test_that("a column that numbers sessions is not the participant", {
  set.seed(4)
  df <- data.frame(session = rep(1:5, each = 20), key = "space", rt = round(stats::runif(100, 300, 900)))
  expect_equal(.task_participant_runs(df, "rt"), integer(0))
  for (nm in c("Session", "run", "day", "session_nr", "timepoint", "sessions")) {
    names(df)[1] <- nm
    expect_equal(.task_participant_runs(df, "rt"), integer(0), info = nm)
  }
  # the same values under a name that says nothing are a participant
  names(df)[1] <- "code"
  expect_equal(.task_participant_runs(df, "rt"), 1)
  expect_false(grepl(.task_occasion_re, "runner_id", perl = TRUE))
})

test_that(".task_json_table reads the forms in which programs save trials as JSON", {
  dir <- withr::local_tempdir()
  set.seed(5)
  trials <- function(who, n = 40) data.frame(subject = who, trial_index = seq_len(n), rt = round(stats::runif(n, 300, 900)),
    correct = rep(c(TRUE, TRUE, TRUE, FALSE), n / 4), congruency = rep(c("congruent", "incongruent"), n / 2))
  # an array of objects, as jsPsych saves it
  first <- trials("a")
  jsonlite::write_json(first, file.path(dir, "a.json"))
  got <- .task_json_table(file.path(dir, "a.json"))
  expect_equal(dim(got), c(40L, 5L))
  expect_equal(got$rt, first$rt)
  # one object per line
  lines <- vapply(seq_len(40), function(i) as.character(jsonlite::toJSON(as.list(trials("b")[i, ]), auto_unbox = TRUE)), "")
  writeLines(lines, file.path(dir, "b.jsonl"))
  expect_equal(dim(.task_json_table(file.path(dir, "b.jsonl"))), c(40L, 5L))
  # one participant's array per line: the rows of all, numbered
  writeLines(c(as.character(jsonlite::toJSON(trials("c"))), as.character(jsonlite::toJSON(trials("d")))), file.path(dir, "cd.txt"))
  both <- .task_json_table(file.path(dir, "cd.txt"))
  expect_equal(nrow(both), 80)
  expect_equal(unique(both$json_record), 1:2)
  expect_true(is.numeric(both$rt))
  # an object with the array among its members; an array in a cell is text
  nested <- trials("e"); nested$keys <- rep(list(c("f", "j")), 40)
  jsonlite::write_json(list(version = "1", data = nested), file.path(dir, "e.json"), auto_unbox = TRUE)
  inner <- .task_json_table(file.path(dir, "e.json"))
  expect_equal(nrow(inner), 40)
  expect_equal(inner$keys[1], "f, j")
  # no table, a file that is no JSON, a file that is too large, a missing file
  writeLines('{"name": "package", "version": "1.0"}', file.path(dir, "package.json"))
  expect_null(.task_json_table(file.path(dir, "package.json")))
  writeLines("not json at all", file.path(dir, "bad.json"))
  expect_null(.task_json_table(file.path(dir, "bad.json")))
  expect_null(.task_json_table(file.path(dir, "a.json"), max_bytes = 10))
  expect_null(.task_json_table(file.path(dir, "none.json")))
  expect_error(.task_json_table(bad_arg))

  # the files of three participants are one task
  for (w in c("p1", "p2", "p3")) jsonlite::write_json(trials(w), file.path(dir, paste0("stroop_", w, ".json")))
  paths <- list.files(dir, pattern = "^stroop_")
  tasks <- .repo_metadata_tasks(dir, paths, summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 3)
  expect_equal(tasks[[1]]$response_time_column, "rt")
  expect_equal(tasks[[1]]$condition_column, "congruency")
})

test_that(".task_mat_frames reads a MATLAB structure with one value per trial", {
  skip_if_not_installed("R.matlab")
  dir <- withr::local_tempdir()
  set.seed(6)
  n <- 40
  # fields that are lists of one value per trial, and one of another length
  R.matlab::writeMat(file.path(dir, "s1.mat"), results = list(RT = stats::runif(n, .3, .9), Corrects = rep(c(1, 1, 1, 0), n / 4),
    WhichCondition = rep(1:2, n / 2), settings = 1:3))
  got <- .task_mat_frames(file.path(dir, "s1.mat"))
  expect_equal(names(got), "results")
  expect_equal(dim(got$results), c(40L, 3L))
  expect_setequal(names(got$results), c("RT", "Corrects", "WhichCondition"))
  # fields that are matrices of blocks by trials
  R.matlab::writeMat(file.path(dir, "s2.mat"), data = list(RT = matrix(stats::runif(32, .3, .9), 4), accuracy = matrix(1, 4, 8), SubjectNumber = 1))
  blocks <- .task_mat_frames(file.path(dir, "s2.mat"))$data
  expect_equal(nrow(blocks), 32)
  expect_equal(max(blocks$mat_row), 4)
  expect_equal(max(blocks$mat_column), 8)
  # a matrix outside a structure has no column names
  R.matlab::writeMat(file.path(dir, "m.mat"), Data = matrix(1:60, 20))
  expect_equal(length(.task_mat_frames(file.path(dir, "m.mat"))), 0)
  writeLines("no MATLAB file", file.path(dir, "bad.mat"))
  expect_null(.task_mat_frames(file.path(dir, "bad.mat")))
  expect_null(.task_mat_frames(file.path(dir, "s1.mat"), max_bytes = 10))
  expect_error(.task_mat_frames(bad_arg))

  frames <- .task_file_frames(file.path(dir, "s1.mat"), min_tables = 1L)
  expect_equal(names(frames), "results")
})

test_that("a part called practice is the task when every scored trial lies in it", {
  # a learning task: the training phase is scored, the test phase is not
  d <- data.frame(.participant = rep(c("a", "b"), each = 40), .kind = NA, .block = NA,
                  phase = rep(rep(c("training", "test"), each = 20), 2),
                  .rt = NA_real_, .correct = rep(c(rep(TRUE, 20), rep(NA, 20)), 2))
  rows <- .task_trial_rows(d)
  expect_equal(sum(rows$trial), 40)
  expect_false(any(rows$practice))
  # with scored test trials beside it, the training phase is practice
  d$.correct <- TRUE
  rows <- .task_trial_rows(d)
  expect_equal(sum(rows$practice), 40)
  expect_equal(sum(rows$trial & !rows$practice), 40)
  # conditions called familiar and unfamiliar are no practice
  d$phase <- rep(rep(c("SocialFamiliar", "NonsocialUnfamiliar"), each = 20), 2)
  expect_false(any(.task_trial_rows(d)$practice))
  expect_true(grepl(.task_practice_re, "familiarisation", perl = TRUE))
  expect_true(grepl(.task_practice_re, "familiarization block", perl = TRUE))
})

test_that("E-Prime's clock time of an answer is no response time", {
  expect_equal(.task_rt_name(c("cue.RT", "cue.RTTime", "Target.RTTime", "rt")), c(TRUE, FALSE, FALSE, TRUE))
})

test_that("a column that numbers the rows in pairs is not the participant beside one that names them", {
  set.seed(7)
  df <- data.frame(id = rep(seq_len(60), each = 2), Parti_ID = rep(c("p1", "p2", "p3"), each = 40),
                   Trial = rep(seq_len(40), 3), RTs = round(stats::runif(120, 300, 900)))
  expect_equal(.task_roles(df)[[".participant"]], "Parti_ID")
  # alone, the column with few rows per value is still taken
  expect_equal(.task_roles(df[c("id", "Trial", "RTs")])[[".participant"]], "id")
})

test_that("files whose task names differ only in a list or version are one task", {
  expect_equal(.task_label_stem("DELONG_LIST_1_random"), "DELONG_random")
  expect_equal(.task_label_stem("stroop_v2"), "stroop")
  expect_equal(.task_label_stem("flanker version 3"), "flanker")
  expect_equal(.task_label_stem("Experiment 1"), "Experiment 1")
  expect_equal(.task_label_stem("list1"), "list1")
  expect_equal(.task_label_stem(""), "")
  expect_equal(.task_label_stem(NA), "")
  expect_equal(.task_key_column("quest1.ACC"), "quest.ACC")
  expect_equal(.task_key_column("key_resp_2.rt"), "key_resp.rt")
  expect_equal(.task_key_column(NA), "NA")
  expect_error(.task_label_stem(bad_arg))

  dir <- withr::local_tempdir()
  set.seed(8)
  one <- function(who, name, n = 40) data.frame(participant = who, experiment = name, rt = round(stats::runif(n, 300, 900)),
    correct = rep(c(1, 1, 1, 0), n / 4), congruency = rep(c("congruent", "incongruent"), n / 2))
  for (i in 1:4) utils::write.csv(one(paste0("p", i), paste0("stroop_list_", 1 + i %% 2)), file.path(dir, paste0("p", i, ".csv")), row.names = FALSE)
  tasks <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$name, "stroop")
  expect_equal(tasks[[1]]$participants, 4)

  # two experiments stay two tasks
  dir2 <- withr::local_tempdir()
  for (i in 1:4) utils::write.csv(one(paste0("p", i), paste0("Experiment ", 1 + i %% 2)), file.path(dir2, paste0("p", i, ".csv")), row.names = FALSE)
  expect_equal(length(.repo_metadata_tasks(dir2, list.files(dir2), summaries = FALSE)), 2)
})

test_that("the participant's own code in the file names does not divide a task", {
  expect_error(.task_file_family("a.csv", bad_arg))
  expect_equal(.task_file_family("day1_A15J42M6EC7Y1K.csv", "A15J42M6EC7Y1K"), "day#_#")
  expect_equal(.task_file_family("01MG_rw.csv", "1"), "#_rw")
  expect_equal(.task_file_family("1back_2.csv", "1"), "#back_#")
  set.seed(1)
  one <- function(who, n = 40) data.frame(subject = who, rt = round(stats::runif(n, 300, 900)),
    correct = rep(c(1, 1, 1, 0), n / 4))
  # two participants, whose file names differ in more than a number
  dir <- withr::local_tempdir()
  for (p in c("lxjzpv", "pzqdmk")) utils::write.csv(one(p), file.path(dir, paste0(p, ".csv")), row.names = FALSE)
  tasks <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 2)
  # one name in every file, and in some rows none, is no participant's
  dir1 <- withr::local_tempdir()
  for (p in 1:3) utils::write.csv(one(c(NA, rep("PARTICIPANT", 39))), file.path(dir1, paste0("run", p, ".csv")), row.names = FALSE)
  expect_equal(.repo_metadata_tasks(dir1, list.files(dir1), summaries = FALSE)[[1]]$participants, 3)
  # two tasks of the same participants stay two
  dir2 <- withr::local_tempdir()
  for (p in c("lxjzpv", "pzqdmk", "wwkabc")) for (t in c("stroop", "flanker"))
    utils::write.csv(one(p), file.path(dir2, paste0(p, "_", t, ".csv")), row.names = FALSE)
  tasks2 <- .repo_metadata_tasks(dir2, list.files(dir2), summaries = FALSE)
  expect_equal(vapply(tasks2, function(t) t$participants, 1), c(3, 3))
  # the code in two parts of the path, in an archive per participant
  dir3 <- withr::local_tempdir()
  for (p in c("11", "12", "13")) {
    to <- file.path(dir3, ".archive_members", paste0("download_", letters[as.numeric(p) - 10], ".contents"),
                    paste0("sub-", p), paste0("sub-", p, ".results"))
    dir.create(to, recursive = TRUE)
    utils::write.csv(one(paste0("90", p)), file.path(to, paste0("90", p, "-words.csv")), row.names = FALSE)
  }
  tasks3 <- .repo_metadata_tasks(dir3, list.files(dir3, recursive = TRUE, all.files = TRUE), summaries = FALSE)
  expect_equal(length(tasks3), 1)
  expect_equal(tasks3[[1]]$participants, 3)
})

test_that("a workbook per participant with a sheet named as the file is one task", {
  skip_if_not_installed("writexl")
  set.seed(1)
  dir <- withr::local_tempdir()
  one <- function(n = 40) data.frame(RT = round(stats::runif(n, 300, 900)), correct = rep(c(1, 1, 1, 0), n / 4))
  for (p in c("ac", "bd", "ce", "df")) {
    sheets <- stats::setNames(list(one(), one()), c(p, "practice list"))
    writexl::write_xlsx(sheets, file.path(dir, paste0(p, ".xlsx")))
  }
  tasks <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE)
  expect_equal(length(tasks), 2)
  expect_equal(vapply(tasks, function(t) t$participants, 1), c(4, 4))
  # folders of experiments with such files are tasks of their own
  dir2 <- withr::local_tempdir()
  for (e in 1:3) {
    dir.create(file.path(dir2, paste("Exp", e)))
    for (p in c("ac", "bd", "ce", "df"))
      utils::write.csv(one(), file.path(dir2, paste("Exp", e), paste0(p, letters[e], ".csv")), row.names = FALSE)
  }
  tasks2 <- .repo_metadata_tasks(dir2, list.files(dir2, recursive = TRUE), summaries = FALSE)
  expect_equal(vapply(tasks2, function(t) t$participants, 1), c(4, 4, 4))
})

test_that(".task_roles finds participants by names that can be something else", {
  expect_error(.task_participant_unclear(bad_arg))
  set.seed(1)
  tbl <- data.frame(who = rep(1:5, each = 40), rt = round(stats::runif(200, 300, 900)), picture = rep(1:40, 5))
  named <- function(cn, d = tbl) { names(d)[1] <- cn; .task_roles(d)[[".participant"]] }
  for (cn in c("ChildID", "Rater.ID", "personal_id", "pNO", "SNo", "Name", "num")) expect_equal(!!named(cn), !!cn)
  # a clearer name goes first
  expect_equal(named("SNo", cbind(tbl, subject = rep(1:5, each = 40))), "subject")
  # (not a mean or standard deviation of the participant)
  expect_equal(named("num", cbind(tbl, subjSD = rep(c(1.2345, 2.3456, 3.4567, 4.5678, 5.6789), each = 40))), "num")
  # the name of the picture of each trial, and a serial number, are none
  pictures <- data.frame(name = rep(paste0("pic", 1:5), 40), rt = tbl$rt)
  expect_true(is.na(.task_roles(pictures)[[".participant"]]))
  serial <- data.frame(SNo = 1:200, rt = tbl$rt)
  roles <- .task_roles(serial)
  expect_true(is.na(roles[[".participant"]]))
  expect_false(isTRUE(attr(roles, "per_participant")))
  # two experiments beside each other: the participant of the response time's
  two <- data.frame(`Experiment 1: ID` = rep(1:10, each = 20), `Experiment 2: RT` = tbl$rt,
                    `Experiment 2: ID` = rep(1:5, each = 40), check.names = FALSE)
  expect_equal(.task_roles(two)[[".participant"]], "Experiment 2: ID")
})

test_that("a heading that is repeated in the table is no participant", {
  set.seed(1)
  f <- withr::local_tempfile(fileext = ".csv")
  d <- data.frame(subject = rep(1:3, each = 20), rt = round(stats::runif(60, 300, 900)))
  lines <- utils::capture.output(utils::write.csv(d, row.names = FALSE, quote = FALSE))
  writeLines(append(lines, "subject,rt", after = 21), f)
  tbl <- .task_file_tables(f)$tables[[1]]
  expect_equal(nrow(tbl), 60)
  expect_equal(sort(unique(tbl$.participant)), c("1", "2", "3"))
})

test_that("a survey without participants and response times is no task", {
  expect_error(.task_is_survey(bad_arg))
  n <- 300
  survey <- data.frame(StartDate = seq_len(n), EndDate = seq_len(n), `Duration (in seconds)` = 60, Q1_correct = rep(0:1, n / 2),
                       check.names = FALSE)
  expect_true(.task_is_survey(survey))
  expect_true(.task_is_survey(data.frame(ID_global = paste0("k", 1:n), correct = rep(0:1, n / 2))))
  # trials with their own numbers, and pictures that differ in each trial, are none
  trials <- data.frame(V1 = 1:n, trial_id = paste0("t", 1:n), stimulus = paste0("s", 1:n), correct = rep(0:1, n / 2))
  expect_false(.task_is_survey(trials))
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(survey, f, row.names = FALSE)
  expect_null(.task_file_tables(f))
  utils::write.csv(trials, f, row.names = FALSE)
  expect_equal(nrow(.task_file_tables(f)$tables[[1]]), n)
})
