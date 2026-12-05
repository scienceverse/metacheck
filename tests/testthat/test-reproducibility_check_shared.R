# The steps of the reproducibility check that the R part and the Python part of
# the module both call (R/reproducibility_check_shared.R).

test_that(".repro_loc_lookup gives the place of each listed file by name", {
  expect_equal(.repro_loc_lookup(NULL), character(0))
  expect_equal(.repro_loc_lookup(data.frame(file_name = "a.R")), character(0))
  s <- data.frame(file_name = c("a.R", "sub/b.csv"), file_location = c("/x/a.R", NA))
  expect_equal(.repro_loc_lookup(s), c("a.R" = "/x/a.R", "sub/b.csv" = NA))
})

test_that(".repro_row_path prefers the row's own copy, then the listed copy, then the link", {
  d <- withr::local_tempdir()
  own <- file.path(d, "own.R"); listed <- file.path(d, "listed.R")
  writeLines("1", own); writeLines("2", listed)
  files <- data.frame(
    file_name = c("own.R", "listed.R", "code/listed.R", "linked.R", "nowhere.R", "gone.R"),
    file_location = c(own, NA, "", NA, NA, file.path(d, "not_there.R")),
    file_url = c("https://example.org/own.R", NA, NA, "https://example.org/linked.R", NA, ""))
  lookup <- c("listed.R" = listed, "other/gone.R" = NA)
  expect_equal(.repro_row_path(files, 1, lookup), own)
  expect_equal(.repro_row_path(files, 2, lookup), listed)
  # by base name when the two tables name the folder differently
  expect_equal(.repro_row_path(files, 3, lookup), listed)
  expect_equal(.repro_row_path(files, 4, lookup), "https://example.org/linked.R")
  expect_identical(.repro_row_path(files, 5, lookup), NA_character_)
  # a copy that is no longer there and an empty link
  expect_identical(.repro_row_path(files, 6, lookup), NA_character_)
  expect_identical(.repro_row_path(files, 5, character(0)), NA_character_)
  # a table without the columns for a copy or a link
  expect_identical(.repro_row_path(data.frame(file_name = "x.R"), 1, character(0)), NA_character_)
})

test_that(".repro_row_hash is of the text, and NA for a file that gives none", {
  d <- withr::local_tempdir()
  writeLines(c("x <- 1", "y <- 2"), file.path(d, "a.R"))
  writeLines(c("x <- 1", "y <- 2"), file.path(d, "b.R"))
  writeLines("x <- 2", file.path(d, "c.R"))
  file.create(file.path(d, "empty.R"))
  files <- data.frame(file_name = c("a.R", "b.R", "c.R", "empty.R", "none.R"),
                      file_location = c(file.path(d, c("a.R", "b.R", "c.R", "empty.R")), NA),
                      file_url = NA_character_)
  h <- vapply(1:5, function(i) .repro_row_hash(files, i, character(0), readLines), character(1))
  expect_equal(h[1], h[2])
  expect_false(h[1] == h[3])
  expect_identical(h[4:5], c(NA_character_, NA_character_))
  expect_equal(h[1], .repro_text_md5(c("x <- 1", "y <- 2")))
  # a file that cannot be read
  expect_identical(.repro_row_hash(files, 1, character(0), function(p) stop("no")), NA_character_)
})

test_that(".repro_drop_identical_files keeps the first of identical files and reports the rest", {
  d <- withr::local_tempdir()
  for (f in c("a", "b", "c")) dir.create(file.path(d, f))
  writeLines("x <- 1", file.path(d, "a", "run.R"))
  writeLines("x <- 1", file.path(d, "b", "run.R"))
  writeLines("x <- 2", file.path(d, "c", "run.R"))
  files <- data.frame(file_name = c("run.R", "run.R", "run.R", "lost.R"),
                      file_location = c(file.path(d, c("a", "b", "c"), "run.R"), NA),
                      file_url = NA_character_,
                      file_path = c("a/run.R", "b/run.R", "c/run.R", "lost.R"))
  out <- .repro_drop_identical_files(files, character(0), readLines)
  expect_equal(out$n_dup, 1L)
  expect_equal(out$files$file_path, c("a/run.R", "c/run.R", "lost.R"))
  expect_equal(out$report[1], "#### Duplicate files across repo mirrors")
  expect_match(out$report[2], "1 file is byte-identical to another file already in the run", fixed = TRUE)
  expect_match(out$report[2], "It was only run once", fixed = TRUE)
  expect_match(out$report[2], "`run.R` at `b/run.R` (same as `run.R` at `a/run.R`)", fixed = TRUE)
  # the place on this computer is not shown
  expect_no_match(out$report[2], d, fixed = TRUE)

  # two copies dropped: the plural, and each names the copy that was kept
  writeLines("x <- 1", file.path(d, "c", "run.R"))
  out2 <- .repro_drop_identical_files(files, character(0), readLines)
  expect_equal(out2$n_dup, 2L)
  expect_equal(nrow(out2$files), 2L)
  expect_match(out2$report[2], "2 files are byte-identical", fixed = TRUE)
  expect_match(out2$report[2], "They were only run once", fixed = TRUE)
  expect_match(out2$report[2], "(same as `run.R` at `a/run.R`); `run.R` at `c/run.R` (same as `run.R` at `a/run.R`)", fixed = TRUE)

  # nothing identical: the table as it was, and no report
  out3 <- .repro_drop_identical_files(files[c(1, 4), ], character(0), readLines)
  expect_equal(out3$n_dup, 0L)
  expect_identical(out3$files, files[c(1, 4), ])
  expect_null(out3$report)
  # files that cannot be read are never taken for copies of each other
  out4 <- .repro_drop_identical_files(files[c(4, 4), ], character(0), readLines)
  expect_equal(out4$n_dup, 0L)
  # no rows
  expect_equal(.repro_drop_identical_files(files[0, ], character(0), readLines)$n_dup, 0L)
})

# a table of run results as the runners give it
run_rows <- function(file_name, outcome = "ran_ok", error = "", stderr = "", stdout = "",
                     error_type = NA_character_, undefined_var = NA_character_, elapsed = 0.12) {
  data.frame(file_name = file_name, outcome = outcome, error = error, error_type = error_type,
             undefined_var = undefined_var, stdout = stdout, stderr = stderr, elapsed = elapsed)
}

test_that(".repro_file_table has a row for each file, with the run's results when there was a run", {
  files <- data.frame(file_name = c("a.R", "b.R"), paper_id = "p1")
  order_tbl <- data.frame(file_name = c("b.R", "a.R"), order = 1:2, order_basis = c("data", "data"),
                          depends_on = c("", "b.R"))
  io <- data.frame(file_name = "a.R")
  io$reads <- list("x.csv"); io$writes <- list(character(0))
  tab <- function(...) .repro_file_table(
    files, files$paper_id, c("a.R", "code/b.R"), c(TRUE, FALSE), order_tbl, c(1L, 0L), c(0L, 0L),
    c(TRUE, FALSE), c(NA, "parse_error"), c(NA_character_, NA_character_), io, ...)
  static <- tab()
  expect_equal(names(static), c("paper_id", "file_name", "file_path", "parses", "run_order", "order_basis",
                                "depends_on", "paths_rewritten", "paths_ambiguous", "setwd_removed", "runnable",
                                "not_runnable_reason", "unresolved_inputs", "outcome", "error_type",
                                "undefined_var", "reads", "writes"))
  expect_equal(static$run_order, c(2L, 1L))
  expect_equal(static$depends_on, c("b.R", ""))
  expect_identical(static$outcome, c(NA_character_, NA_character_))
  expect_identical(static$setwd_removed, c(NA_integer_, NA_integer_))
  expect_equal(static$reads, list("x.csv", character(0)))
  expect_equal(static$writes, list(character(0), character(0)))

  rr <- run_rows(c("b.R", "a.R"), c("not_parsed", "errored"), error_type = c(NA, "undefined_variable"),
                 undefined_var = c(NA, "x"))
  run_tbl <- data.frame(file_name = c("a.R", "b.R"), setwd_removed = c(2L, 0L))
  ran <- tab(run_results = rr, run_tbl = run_tbl)
  expect_equal(ran$outcome, c("errored", "not_parsed"))
  expect_equal(ran$error_type, c("undefined_variable", NA))
  expect_equal(ran$undefined_var, c("x", NA))
  expect_equal(ran$setwd_removed, c(2L, 0L))
  # a table of what each file reads without those columns
  expect_equal(.repro_file_table(files, "p", c("a", "b"), TRUE, order_tbl, 0L, 0L, TRUE, NA, NA,
                                 data.frame(file_name = character(0)))$reads, list(character(0), character(0)))
})

test_that(".repro_missing_inputs_text says what is missing, before and after a run", {
  none <- data.frame(basename = character(0), status = character(0), detail = character(0), similar_to = character(0))
  out <- .repro_missing_inputs_text(none, FALSE)
  expect_match(out$text, "Every data file the code reads is either produced", fixed = TRUE)
  expect_null(out$table)
  expect_equal(nrow(out$reported), 0L)
  # after a run with nothing to report there is no sentence
  expect_null(.repro_missing_inputs_text(none, TRUE)$text)

  mi <- data.frame(basename = c("a.csv", "b.csv", "c.csv"), status = c("absent", "withheld_size", "absent"),
                   detail = c("not there", "too large", "similar"), similar_to = c(NA, NA, "C.csv"))
  static <- .repro_missing_inputs_text(mi, FALSE)
  expect_match(static$text, "3 input files the code reads are not available.", fixed = TRUE)
  expect_match(static$text, "repository \u2014 the former are a size-cap issue", fixed = TRUE)
  expect_equal(static$table, data.frame(File = mi$basename, Status = mi$status, Reason = mi$detail))
  # after a run: only what the deposit holds but the code could not use
  ran <- .repro_missing_inputs_text(mi, TRUE)
  expect_match(ran$text, "2 input files the code reads are in the deposit but not usable as named", fixed = TRUE)
  expect_equal(ran$table$File, c("b.csv", "c.csv"))
  expect_equal(ran$reported$basename, c("b.csv", "c.csv"))
  expect_match(.repro_missing_inputs_text(mi[2, ], TRUE)$text, "1 input file the code reads is in the deposit", fixed = TRUE)
})
