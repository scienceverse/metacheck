# How the files of a deposit are put together into tasks (R/task-stats.R):
# a participant's folder further up, files named as BIDS names them, sheets
# per participant or per repeat of a loop, the same trials in several
# versions, phases of one task, and simulated data.

one_file <- function(who, n = 40, rt = round(stats::runif(n, 300, 900))) data.frame(
  participant = who, rt = rt, correct = rep(c(1, 1, 1, 0), n / 4), condition = rep(c("a", "b"), n / 2))

test_that("a participant's folder further up the path is one task, named as BIDS names it", {
  dir <- withr::local_tempdir()
  set.seed(1)
  for (p in sprintf("sub-%02d", 1:4)) {
    dir.create(file.path(dir, "raw", p, "beh"), recursive = TRUE)
    for (task in c("risk", "ambiguity")) {
      d <- one_file(p)
      d$participant <- NULL
      utils::write.csv(d, file.path(dir, "raw", p, "beh", sprintf("%s_task-%s_beh.csv", p, task)), row.names = FALSE)
    }
  }
  tasks <- .repo_metadata_tasks(dir, list.files(dir, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks), 2)
  expect_setequal(vapply(tasks, `[[`, "", "name"), c("risk", "ambiguity"))
  expect_equal(tasks[[1]]$participants, 4)
  expect_equal(length(tasks[[1]]$files), 4)
  # the participant's code in a BIDS name can have letters
  expect_equal(.task_file_family("x/sub-5d87a3c_task-risk_run-1_events.tsv"),
               .task_file_family("x/sub-9fa001b_task-risk_run-2_events.tsv"))
  expect_equal(.task_name_from_files(c("sub-01_task-stroop_beh.tsv", "sub-02_task-stroop_beh.tsv")), "stroop")
  expect_false(identical(.task_name_from_files(c("sub-01_task-stroop_beh.tsv", "sub-01_task-flanker_beh.tsv")), "stroop"))
})

test_that("a workbook with a sheet per participant is one task", {
  skip_if_not_installed("writexl")
  dir <- withr::local_tempdir()
  set.seed(2)
  sheets <- lapply(stats::setNames(nm = sprintf("%03dAB1", 1:6)), function(s) {
    d <- one_file(s)
    d$participant <- NULL
    d
  })
  writexl::write_xlsx(sheets, file.path(dir, "eyetracking_pre.xlsx"))
  tasks <- .repo_metadata_tasks(dir, list.files(dir, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$name, "eyetracking_pre")
  # sheets named after experiments stay apart
  dir2 <- withr::local_tempdir()
  writexl::write_xlsx(stats::setNames(sheets, paste0("Exp", 1:6)), file.path(dir2, "all.xlsx"))
  tasks2 <- .repo_metadata_tasks(dir2, list.files(dir2, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks2), 6)
})

test_that("the same trials in several versions are one task, described from the largest", {
  expect_error(.task_versions(bad_arg))
  set.seed(3)
  d <- function(who, rt, correct = NA) data.frame(.participant = who, .rt = rt, .correct = correct)
  raw <- d(rep(1:10, each = 30), round(stats::runif(300, 300, 900)))
  cleaned <- raw[raw$.participant <= 8 & raw$.rt < 850, ]
  other <- d(rep(1:10, each = 30), round(stats::runif(300, 300, 900)))
  expect_equal(.task_versions(list(cleaned, raw, other))$of, c(2, 2, 3))
  # participants named otherwise: response times that are no whole numbers tell
  precise <- d(rep(letters[1:10], each = 30), stats::runif(300, .3, .9))
  renamed <- precise[1:240, ]
  renamed$.participant <- paste0("p", renamed$.participant)
  expect_equal(.task_versions(list(precise, renamed))$of, c(1, 1))
  # without response times: the same rows and right answers per participant
  scored <- d(rep(1:10, each = 30), NA, stats::runif(300) > .3)
  expect_equal(.task_versions(list(scored, scored[scored$.participant <= 8, ]))$of, c(1, 1))
  expect_equal(.task_versions(list(scored, d(rep(1:10, each = 30), NA, stats::runif(300) > .3)))$of, c(1, 2))
  # a file of all tasks beside a file per task: the tasks stay
  a <- raw
  b <- other
  expect_equal(.task_versions(list(rbind(a, b), a, b))$of, 1:3)
  # in a deposit
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "raw"))
  dir.create(file.path(dir, "processed"))
  full <- do.call(rbind, lapply(paste0("p", 1:8), one_file))
  utils::write.csv(full, file.path(dir, "raw", "trials.csv"), row.names = FALSE)
  utils::write.csv(full[full$participant != "p8" & full$rt > 320, ], file.path(dir, "processed", "trials_clean.csv"),
                   row.names = FALSE)
  tasks <- .repo_metadata_tasks(dir, list.files(dir, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$participants, 8)
  expect_equal(tasks[[1]]$files, "raw/trials.csv")
  expect_equal(tasks[[1]]$versions, "processed/trials_clean.csv")
})

test_that("a second copy of a file without response times counts once", {
  dir <- withr::local_tempdir()
  set.seed(4)
  d <- do.call(rbind, lapply(paste0("p", 1:6), one_file))
  d$rt <- NULL
  for (f in c("download_a", "download_b")) {
    dir.create(file.path(dir, f))
    utils::write.csv(d, file.path(dir, f, "choices.csv"), row.names = FALSE)
  }
  tasks <- .repo_metadata_tasks(dir, list.files(dir, recursive = TRUE), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(length(tasks[[1]]$files), 2)
  expect_equal(tasks[[1]]$participants, 6)
})

test_that("a column of phases lists the phases of one task", {
  expect_error(.task_phase_values(bad_arg))
  expect_true(.task_phase_values(c("learning", "test")))
  expect_true(.task_phase_values(c("explore", "generalize", "recognition_t")))
  expect_true(.task_phase_values(c("encoding_1", "retrieval_1")))
  expect_false(.task_phase_values(c("wm", "ltm")))
  expect_false(.task_phase_values(c("stroop", "flanker")))
  expect_false(.task_phase_values("test"))
  dir <- withr::local_tempdir()
  set.seed(5)
  d <- do.call(rbind, lapply(paste0("p", 1:6), function(p) cbind(one_file(p, 80), phase = rep(c("learning", "test"), each = 40))))
  utils::write.csv(d, file.path(dir, "memory.csv"), row.names = FALSE)
  tasks <- .repo_metadata_tasks(dir, "memory.csv", summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$phases, c("learning", "test"))
  # a column of parts that names tasks still divides the table
  d$phase <- rep(rep(c("wm", "ltm"), each = 40), 6)
  utils::write.csv(d, file.path(dir, "memory.csv"), row.names = FALSE)
  expect_equal(length(.repo_metadata_tasks(dir, "memory.csv", summaries = FALSE)), 2)
})

test_that("simulated data and a model's predictions are no tasks", {
  expect_true(all(grepl(.task_not_data_re, c("a/df1_simulated", "data/plot_df_hum", "faux data/fix", "out/model_predictions",
                                              "simulations/run1"), perl = TRUE)))
  expect_false(any(grepl(.task_not_data_re, c("a/prediction_task/s1", "sim/x", "data/similarity", "models/x"), perl = TRUE)))
  dir <- withr::local_tempdir()
  set.seed(6)
  d <- do.call(rbind, lapply(paste0("p", 1:6), one_file))
  utils::write.csv(d, file.path(dir, "trials.csv"), row.names = FALSE)
  utils::write.csv(d[sample(nrow(d)), ], file.path(dir, "trials_simulated.csv"), row.names = FALSE)
  tasks <- .repo_metadata_tasks(dir, list.files(dir), summaries = FALSE)
  expect_equal(length(tasks), 1)
  expect_equal(tasks[[1]]$files, "trials.csv")
})

test_that("the crate lists the versions and the phases of a task", {
  tasks <- list(list(name = "memory", files = "raw/trials.csv", versions = "processed/clean.csv",
                     phases = c("learning", "test"), participants = 8))
  ids <- .repo_metadata_id(c("raw/trials.csv", "processed/clean.csv"))
  out <- .rocrate_tasks(tasks, ids)
  entity <- out$entities[[1]] %||% out[[1]][[1]]
  expect_equal(entity[["metacheck:versionFiles"]], list(list(`@id` = ids[2])))
  expect_equal(entity[["metacheck:phases"]], list("learning", "test"))
})

test_that("a task its files do not name is named by its folder", {
  expect_error(.task_names_from_folders(bad_arg))
  tasks <- list(list(files = c("exp/Ospan/Data/s1.csv", "exp/Ospan/Data/s2.csv")),
                list(files = c("exp/Cspan/Data/s1.csv", "exp/Cspan/Data/s2.csv")),
                list(name = "stroop", name_source = "the names of the files", files = "exp/x/Data/stroop.csv"))
  out <- .task_names_from_folders(tasks)
  expect_equal(vapply(out, `[[`, "", "name"), c("Ospan", "Cspan", "stroop"))
  expect_equal(out[[1]]$name_source, "the name of the folder")
  # a participant's folder, and a folder of data in general, is no name
  tasks <- list(list(files = "raw/sub-01/beh/a.csv"), list(files = "raw/sub-06/beh/b.csv"))
  expect_null(.task_names_from_folders(tasks)[[1]]$name)
  tasks <- list(list(files = "x/raw data/a.csv"), list(files = "x/processed data/b.csv"))
  expect_null(.task_names_from_folders(tasks)[[1]]$name)
  # nor a part of the path in which the task's own files differ
  tasks <- list(list(files = c("x/anna/a.csv", "x/ben/a.csv")), list(files = c("x/cleo/b.csv", "x/dev/b.csv")))
  expect_null(.task_names_from_folders(tasks)[[1]]$name)
  expect_equal(.task_names_from_folders(list(list(files = "a/b.csv"))), list(list(files = "a/b.csv")))
})

test_that("the names a study gives its tasks are compared without experiment and version words", {
  expect_error(.task_own_stem(bad_arg))
  expect_equal(.task_own_stem(list(name = "Exp1_flanker_raw")), "flanker")
  expect_equal(.task_own_stem(list(name = "exp2 flanker clean")), "flanker")
  expect_equal(.task_own_stem(list(name = "opSpanLong")), "op span")
  expect_equal(.task_own_stem(list(files = "data/study3.csv")), "")
  expect_false(.task_own_stem(list(name = "memory_exp1")) == .task_own_stem(list(name = "search_exp1")))
})

test_that("many tables are compared for versions as two are", {
  set.seed(4)
  one <- function(who, n = 60) data.frame(.participant = who, .rt = round(runif(n, 300, 900), 2), .correct = TRUE)
  raw <- do.call(rbind, lapply(sprintf("p%02d", 1:6), one))
  other <- do.call(rbind, lapply(sprintf("p%02d", 1:6), one))
  renamed <- raw[raw$.rt > 350, ]
  renamed$.participant <- paste0("anon", match(renamed$.participant, unique(renamed$.participant)))
  expect_equal(.task_versions(list(raw, other, renamed, raw[1:200, ]))$of, c(1L, 2L, 1L, 1L))
  expect_equal(.task_versions(list(raw))$of, 1L)
})

test_that("the folder of an unpacked archive or of a pilot names no task", {
  no_names <- c("osf.io_download_mdbc7_.contents", ".archive_members", "osf.io_xhe8u", "pilot", "eeg", "sub-01", "raw_data",
                "raw", "processed", "preprocessed", "clean", "cleaned", "derivatives", "source")
  expect_true(all(grepl(.task_folder_not_name_re, no_names, perl = TRUE)))
  expect_false(any(grepl(.task_folder_not_name_re, c("stroop", "sustained attention task", "main_task",
                                                     "raw_stroop", "stroop_raw", "cleaning", "sources"), perl = TRUE)))
})

test_that("a small lone table without participants is no task, and a part inside a part is one part", {
  dir <- withr::local_tempdir()
  set.seed(5)
  # one row per participant: mean response times, no participant column
  utils::write.csv(data.frame(mean_rt = runif(60, 400, 800), group = rep(c("a", "b"), 30)),
                   file.path(dir, "summary.csv"), row.names = FALSE)
  expect_length(.repo_metadata_tasks(dir, list.files(dir), summaries = FALSE), 0)
  # a table, the same after exclusions, and the table of all experiments
  one <- function(who, n = 60) data.frame(.participant = who, .rt = round(runif(n, 300, 900), 2), .correct = TRUE)
  all_exp <- do.call(rbind, lapply(sprintf("p%02d", 1:8), one))
  exp1 <- all_exp[all_exp$.participant %in% sprintf("p%02d", 1:6), ]
  exp1_clean <- exp1[exp1$.rt > 320, ]
  expect_equal(.task_versions(list(all_exp, exp1, exp1_clean))$of, c(1L, 1L, 1L))
  # seconds against milliseconds
  in_s <- transform(exp1, .rt = .rt / 1000)
  expect_equal(.task_versions(list(exp1, in_s[1:300, ]))$of, c(1L, 1L))
  # two tasks of the same participants and the table that is their sum
  a <- exp1; b <- do.call(rbind, lapply(sprintf("p%02d", 1:6), one))
  got <- .task_versions(list(rbind(a, b), a, b), stems = c("all", "flanker", "stroop"))
  expect_equal(got$of, c(2L, 2L, 3L))
  expect_equal(got$also[[3]], 1L)
  # the same task in two files and the table of both: one task
  expect_equal(.task_versions(list(rbind(a, b), a, b), stems = c("all", "flanker", "flanker"))$of, c(1L, 1L, 1L))
})

test_that("no lookbehind in the package needs PCRE2 10.43 or later", {
  # "(?<=(^|_)task-)" worked on PCRE2 10.44 (Windows) and failed on the
  # server's older PCRE2: a lookbehind may have alternatives of different
  # lengths at its top level only, not inside a group
  files <- list.files(test_path("..", "..", "R"), "[.]R$", full.names = TRUE)
  files <- c(files, list.files(test_path("..", "..", "inst", "modules"), "[.]R$", full.names = TRUE))
  skip_if(length(files) == 0, "no package sources")
  code <- unlist(lapply(files, readLines, warn = FALSE))
  expect_false(any(grepl("[(][?]<[=!][^)]*[(][^)]*[|]", code)))
})
