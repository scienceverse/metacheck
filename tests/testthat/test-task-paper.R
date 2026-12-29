test_that("the tasks a paper names are found in its sentences", {
  expect_error(.task_paper_tasks(bad_arg))
  expect_null(.task_paper_tasks(NULL))
  paper <- test_paper(c(
    "Participants completed a visual search task.",
    "In the visual search task, the target was a red circle.",
    "Accuracy in the Visual Search Task was high.",
    "They also did the heart rate discrimination task.",
    "The heart-rate discrimination task had 40 trials.",
    "Vigilance was high throughout the task.",
    "The same task was used in each block.",
    "Each participant's task was to respond quickly.",
    "Task load was rated on the NASA Task Load Index.",
    "They filled in the Edinburgh Handedness Inventory."))
  found <- .task_paper_tasks(paper)
  # a name of the dictionary, in three sentences
  expect_equal(found$name[1], "visual search task")
  expect_equal(found$n[1], 3L)
  expect_true(found$listed[1])
  # the paper's own name for a task that the dictionary does not list
  own <- found[!found$listed, ]
  expect_true("heart rate discrimination task" %in% own$name || "heart-rate discrimination task" %in% own$name)
  # an ordinary word of the dictionary without "task" after it, a
  # questionnaire, and phrases that name no task
  expect_false(any(grepl("vigilance|inventory|same|participant|nasa|load", found$name, ignore.case = TRUE)))
  # the reference list is left out
  refs <- test_paper(rep("Smith (2020). The Stroop task. Journal of Tasks.", 4))
  refs$section$header <- "References"
  expect_equal(NROW(.task_paper_tasks(refs)), 0)
})

test_that("an abbreviation counts for the name it is the initials of", {
  paper <- test_paper(c("We used an inattentional blindness task.",
                        "The IB task had one critical trial.",
                        "In the IB task, a cross appeared.",
                        "Performance in the IB task was scored."))
  found <- .task_paper_tasks(paper)
  expect_equal(found$name[1], "inattentional blindness task")
  expect_equal(found$n[1], 4L)
  expect_false(any(found$name == "ib task"))
})

test_that("the one task of a paper is the name that clearly leads", {
  expect_error(.task_paper_main(bad_arg))
  expect_null(.task_paper_main(NULL))
  tasks <- function(n) data.frame(name = c("Stroop task", "color-word stroop task", "digit span task"),
                                  n = n, listed = TRUE, i = 1:3)
  # at least three sentences
  expect_null(.task_paper_main(tasks(c(2L, 1L, 1L))))
  # twice as many as any other task; a variant of the name is no other task
  expect_equal(.task_paper_main(tasks(c(6L, 5L, 3L)))$name, "Stroop task")
  expect_null(.task_paper_main(tasks(c(6L, 5L, 4L))))
  expect_equal(.task_paper_main(tasks(c(6L, 5L, 4L)), ratio = 1.5)$name, "Stroop task")
  expect_null(.task_paper_main(tasks(c(6L, 5L, 3L)), min_n = 7))
})

test_that("a task without a name gets the one task the paper names", {
  stroop <- test_paper(c("Participants did a Stroop task.", "The Stroop task had 96 trials.",
                         "Response times in the Stroop task were analysed.", "A digit span task followed."))
  unnamed <- list(list(name = "exp1", files = "data/s1.csv"), list(name = NULL, files = "data/t.csv"))
  got <- .task_standard_names(unnamed, stroop)
  expect_equal(got[[1]]$standard_name, "Stroop task")
  expect_equal(got[[1]]$standard_name_confidence, "low")
  expect_equal(got[[1]]$name_in_paper, "Stroop task")
  expect_equal(got[[2]]$standard_name, "Stroop task")
  # a name from the files stays, with its own confidence
  mixed <- .task_standard_names(list(list(name = "gonogo", files = "a/g.csv"), list(name = "exp1", files = "a/s.csv")), stroop)
  expect_equal(mixed[[1]]$standard_name, "go/no-go task")
  expect_equal(mixed[[1]]$standard_name_confidence, "medium")
  expect_null(mixed[[1]]$name_in_paper)
  expect_equal(mixed[[2]]$standard_name, "Stroop task")
  # not when another task of the study has that name from its files
  other <- .task_standard_names(list(list(name = "stroop", files = "a/s.csv"), list(name = "exp1", files = "a/o.csv")), stroop)
  expect_equal(other[[1]]$standard_name_confidence, "high")
  expect_null(other[[2]]$standard_name)
  expect_null(other[[2]]$name_in_paper)
  # the paper's own name is no standard name
  own <- test_paper(rep("The metabites task was done online.", 3))
  got <- .task_standard_names(unnamed, own)
  expect_null(got[[1]]$standard_name)
  expect_equal(got[[1]]$name_in_paper, "metabites task")
  # no paper, or a paper that names no task often enough: as before
  expect_null(.task_standard_names(unnamed)[[1]]$name_in_paper)
  expect_null(.task_standard_names(unnamed, test_paper("A Stroop task was used."))[[1]]$standard_name)
  # the crate
  ent <- .rocrate_tasks(.task_standard_names(unnamed, stroop), .repo_metadata_id(c("data/s1.csv", "data/t.csv")))$entities
  expect_equal(ent[[1]][["metacheck:nameInPaper"]], "Stroop task")
  expect_equal(ent[[1]][["metacheck:nameConfidence"]], "low")
})

test_that("more spellings in file names give a standard name", {
  name_of <- function(...) .task_standard_name(...)$standard_name
  expect_equal(name_of("singletasknback_v2022", "d/a.csv"), "n-back task")
  expect_equal(name_of(NULL, "d/n-back_s1.csv"), "n-back task")
  expect_equal(name_of("posner_endo_new1", "d/a.csv"), "Posner cueing task")
  expect_equal(name_of("corsi_task", "d/a.csv"), "Corsi Blocks")
  expect_null(.task_standard_name("video games", "d/a.csv"))
})

test_that("the crate lists the tasks the paper names", {
  expect_null(.rocrate_paper_tasks(NULL))
  found <- data.frame(name = c("Stroop task", "metabites task", "odd task"), n = c(3L, 2L, 1L),
                      listed = c(TRUE, FALSE, FALSE), i = c(match("Stroop task", metacheck::tasks$name), NA, NA))
  listed <- .rocrate_paper_tasks(found)
  expect_length(listed, 2)
  expect_equal(listed[[1]]$name, "Stroop task")
  expect_true(listed[[1]][["metacheck:inTaskList"]])
  expect_match(listed[[1]]$sameAs, "cognitiveatlas")
  expect_equal(listed[[2]][["metacheck:sentences"]], 2L)
  expect_null(listed[[2]]$sameAs)
  expect_length(.rocrate_paper_tasks(found, max = 1), 1)

  # in a crate written with tasks = TRUE and a paper
  d <- withr::local_tempdir(); out <- withr::local_tempdir()
  set.seed(1)
  for (s in 1:3) write.csv(data.frame(subject = s, trial = 1:40, rt = round(rnorm(40, 600, 80)),
                                      correct = rbinom(40, 1, 0.9), condition = rep(c("a", "b"), 20)),
                           file.path(d, sprintf("exp1_s%d.csv", s)), row.names = FALSE)
  paper <- test_paper(c("Participants did a Stroop task.", "The Stroop task had 40 trials.",
                        "Response times in the Stroop task were analysed."))
  path <- suppressMessages(repo_file_metadata(d, out, paper = paper, tasks = TRUE, quiet = TRUE))
  graph <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  root <- Filter(function(e) identical(e[["@id"]], "./"), graph)[[1]]
  expect_equal(root[["metacheck:tasksNamedInPaper"]][[1]]$name, "Stroop task")
  task <- Filter(function(e) identical(e[["@type"]], "metacheck:Task"), graph)
  expect_gte(length(task), 1)
  expect_equal(task[[1]][["metacheck:standardName"]], "Stroop task")
  expect_equal(task[[1]][["metacheck:nameConfidence"]], "low")
  # without tasks = TRUE the crate has no such list
  path <- suppressMessages(repo_file_metadata(d, withr::local_tempdir(), paper = paper, quiet = TRUE))
  graph <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
  expect_null(Filter(function(e) identical(e[["@id"]], "./"), graph)[[1]][["metacheck:tasksNamedInPaper"]])
})

test_that("a task is matched to the task of the paper its files are named after", {
  expect_error(.task_paper_match(bad_arg))
  found <- data.frame(name = c("digit span task", "corsi task", "mental body rotation task", "visual search task", "oddity task"),
                      n = c(10L, 15L, 11L, 4L, 1L), listed = c(TRUE, FALSE, FALSE, TRUE, FALSE), i = c(1L, NA, NA, 2L, NA))
  at <- function(name, files = "data/all.csv") found$name[.task_paper_match(name, files, found)]
  # every word of the name, the words written together, and the initials
  expect_equal(at("corsi_task"), "corsi task")
  expect_equal(at(NULL, "data/Corsi01.csv"), "corsi task")
  expect_equal(at("visualsearch_p1"), "visual search task")
  expect_equal(at("VisualSearch"), "visual search task")
  expect_equal(at("ds_testblock"), "digit span task")
  expect_equal(at("MBRT_testblock_sequence"), "mental body rotation task")
  # the names of the folders count too
  expect_equal(at("exp1", "raw/digit_span/s1.csv"), "digit span task")
  # no name fits; a part of a word is no word; an own name in one sentence
  expect_true(is.na(.task_paper_match("exp1", "data/s1.csv", found)))
  expect_true(is.na(.task_paper_match("searching", "data/s1.csv", found)))
  expect_true(is.na(.task_paper_match("oddity", "data/s1.csv", found)))
  expect_equal(found$name[.task_paper_match("oddity", "data/s1.csv", found, min_n = 1)], "oddity task")
  expect_true(is.na(.task_paper_match("corsi", "data/s1.csv", NULL)))

  # the tasks of a study with several are told apart
  paper <- test_paper(c("Participants did a Corsi task and a digit span task.",
                        "The Corsi task had 20 trials.", "In the Corsi task, blocks lit up.",
                        "The digit span task had 14 trials.", "Digits in the digit span task were spoken."))
  got <- .task_standard_names(list(list(name = "corsi_block", files = "d/a.csv"), list(name = "ds", files = "d/b.csv"),
                                   list(name = "exp", files = "d/c.csv")), paper)
  expect_equal(got[[1]]$standard_name, "Corsi Blocks")       # from the files, as before
  expect_equal(got[[2]]$standard_name, "digit span task")
  expect_equal(got[[2]]$standard_name_confidence, "medium")
  expect_equal(got[[2]]$name_in_paper, "digit span task")
  expect_null(got[[3]]$name_in_paper)                         # the paper has no one task
})
