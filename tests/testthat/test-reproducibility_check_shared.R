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
  expect_equal(out$report[1], "#### Duplicate files")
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
  expect_match(out$text, "Every data file whose name is written out in the code is either produced", fixed = TRUE)
  expect_null(out$table)
  expect_equal(nrow(out$reported), 0L)
  # after a run with nothing to report there is no sentence
  expect_null(.repro_missing_inputs_text(none, TRUE)$text)

  mi <- data.frame(basename = c("a.csv", "b.csv", "c.csv"), status = c("absent", "withheld_size", "absent"),
                   detail = c("not there", "too large", "similar"), similar_to = c(NA, NA, "C.csv"))
  static <- .repro_missing_inputs_text(mi, FALSE)
  expect_match(static$text, "3 input files the code reads are not available.", fixed = TRUE)
  expect_match(static$text, "The table says of each whether it is absent from the repository", fixed = TRUE)
  expect_equal(static$table, data.frame(File = mi$basename, Status = mi$status, Reason = mi$detail))
  # after a run: only what the deposit holds but the code could not use
  ran <- .repro_missing_inputs_text(mi, TRUE)
  expect_match(ran$text, "2 input files the code reads are in the deposit but not usable as named", fixed = TRUE)
  expect_equal(ran$table$File, c("b.csv", "c.csv"))
  expect_equal(ran$reported$basename, c("b.csv", "c.csv"))
  expect_match(.repro_missing_inputs_text(mi[2, ], TRUE)$text, "1 input file the code reads is in the deposit", fixed = TRUE)
})

test_that(".repro_undefined_report names the scripts that define a name, in the words of each language", {
  rr <- run_rows(c("a.R", "b.R", "c.R"), c("errored", "errored", "ran_ok"),
                 error_type = c("undefined_variable", "undefined_variable", NA), undefined_var = c("x", "y", NA))
  lookup <- list("a.R||x" = "define.R")
  r <- paste(.repro_undefined_report(rr, lookup, "R"), collapse = "\n")
  expect_match(r, "**2 scripts failed on an undefined variable or function** (`object '...' not found`", fixed = TRUE)
  expect_match(r, "Missing variable", fixed = TRUE)
  expect_no_match(r, "Missing name", fixed = TRUE)
  expect_match(r, "define.R", fixed = TRUE)
  expect_match(r, "(not defined anywhere in the paper's code)", fixed = TRUE)
  py <- paste(.repro_undefined_report(rr[1, ], lookup, "Python"), collapse = "\n")
  expect_match(py, "**1 script failed on an undefined name** (`NameError`)", fixed = TRUE)
  expect_match(py, "Missing name", fixed = TRUE)
  expect_no_match(py, "Missing variable", fixed = TRUE)
  expect_null(.repro_undefined_report(rr[3, ], lookup, "R"))
  expect_null(.repro_undefined_report(rr[3, ], list(), "Python"))
})

test_that(".repro_no_dependency_report names where the package was looked for", {
  rr <- run_rows(c("a.R", "b.R"), c("dependency_unavailable", "ran_ok"), error_type = c("dependency_unavailable", NA))
  r <- paste(.repro_no_dependency_report(rr, "R"), collapse = "\n")
  expect_match(r, "**1 script could not run because its own dependency is unavailable**", fixed = TRUE)
  expect_match(r, "live CRAN and the CRAN Archive", fixed = TRUE)
  py <- paste(.repro_no_dependency_report(rbind(rr, rr[1, ]), "Python"), collapse = "\n")
  expect_match(py, "**2 scripts could not run because their own dependency is unavailable**", fixed = TRUE)
  expect_match(py, "failed to `pip install`", fixed = TRUE)
  expect_null(.repro_no_dependency_report(rr[2, ], "R"))
})

test_that(".repro_exec_table and .repro_output_blocks show each script's run", {
  rr <- run_rows(c("a.py", "b.py", "c.py", "d.py"), c("ran_ok", "errored", "not_parsed", "errored"),
                 stdout = c("one\ntwo", "", "", ""), stderr = c("", "Traceback\nValueError: no", "", ""),
                 error = c("", "ValueError: no", "", "only an error"),
                 error_type = c(NA, "runtime", NA, NA), elapsed = c(0.123, 1.26, 0, 0.5))
  expect_equal(.repro_exec_table(rr), data.frame(
    File = rr$file_name, Outcome = rr$outcome, Detail = c("", "runtime", "", ""),
    `Time (s)` = c(0.1, 1.3, 0, 0.5), check.names = FALSE))

  out <- .repro_output_blocks(rr)
  # a file that was not run has no block
  expect_length(out$blocks, 3L)
  expect_null(out$note)
  expect_match(out$blocks[1], "Output \u2014 a.py (ran_ok)", fixed = TRUE)
  expect_match(out$blocks[1], '**Output (stdout):**\n<pre class="repro-output">one\ntwo</pre>', fixed = TRUE)
  expect_no_match(out$blocks[1], "stderr", fixed = TRUE)
  expect_match(out$blocks[2], '**Messages / errors (stderr):**\n<pre class="repro-output">Traceback\nValueError: no</pre>', fixed = TRUE)
  # no output at all: the error itself
  expect_match(out$blocks[3], '<pre class="repro-output">only an error</pre>', fixed = TRUE)

  # long output is cut to its last lines, and a note says where the rest is
  rr$stdout[1] <- paste(seq_len(12), collapse = "\n")
  cut <- .repro_output_blocks(rr, max_lines = 10L)
  expect_match(cut$blocks[1], "... [2 earlier lines omitted \u2014 see full output in the result object] ...\n3\n4", fixed = TRUE)
  expect_match(cut$note, "capped at the last 10 lines per stream", fixed = TRUE)
  expect_null(.repro_output_blocks(rr[0, ])$blocks)
})

test_that(".repro_rewrite_rows, .repro_setwd_rows and .repro_later_rows give the rows of `modifications`", {
  rewrites <- list(
    "a.R" = data.frame(ref = c("C:/x/data.csv", "two.csv", "gone.csv"), target = c("data.csv", "sub/two.csv", NA),
                       matched = c(TRUE, TRUE, FALSE), ambiguous = c(FALSE, TRUE, FALSE)),
    "b.R" = data.frame(ref = character(0), target = character(0), matched = logical(0), ambiguous = logical(0)),
    "c.R" = NULL)
  no_names <- data.frame(file_name = character(0), name_in_code = character(0), name_in_deposit = character(0))
  expect_equal(.repro_rewrite_rows(rewrites, no_names),
               data.frame(file_name = "a.R", change_type = "path_rewrite", detail = "\"C:/x/data.csv\" -> \"data.csv\""))
  named <- data.frame(file_name = "b.R", name_in_code = "Data.CSV", name_in_deposit = "data.csv")
  rows <- .repro_rewrite_rows(rewrites, named)
  expect_equal(rows$change_type, c("path_rewrite", "name_corrected"))
  expect_equal(rows$detail[2], "\"Data.CSV\" -> \"data.csv\"")
  expect_equal(nrow(.repro_rewrite_rows(list(), no_names)), 0L)

  expect_null(.repro_setwd_rows(NULL))
  expect_null(.repro_setwd_rows(data.frame(file_name = "a.R")))
  run_tbl <- data.frame(file_name = c("a.py", "b.py", "c.py"), setwd_removed = c(2L, 0L, 1L),
                        setwd_paths = c("/home/a, /home/b", "", ""))
  expect_equal(.repro_setwd_rows(run_tbl),
               data.frame(file_name = "a.py", change_type = "setwd_removed", detail = c("/home/a", "/home/b")))
  expect_null(.repro_setwd_rows(run_tbl[2:3, ]))

  expect_null(.repro_later_rows(list(), NULL, NULL, NULL))
  copies <- data.frame(script = "a.R", file = "x.csv", from = "out/x.csv", to = "code/x.csv")
  rows <- .repro_later_rows(list("a.R" = c("x.csv", "y.csv")), copies, copies,
                            data.frame(script = "b.R", folder = "results"))
  expect_equal(rows$file_name, c("a.R", "a.R", "a.R", "a.R", "b.R"))
  expect_equal(rows$change_type, c("run_again", "run_again", "output_copied", "file_placed", "folder_made"))
  expect_equal(rows$detail, c(
    "run once more after another script wrote x.csv", "run once more after another script wrote y.csv",
    "copied out/x.csv, written by another script, to code/x.csv",
    "copied out/x.csv, of the deposit, to code/x.csv, where the script looked, and ran it once more",
    "made the folder results, where the script writes, and ran it once more"))
  # only a folder was made
  expect_equal(.repro_later_rows(NULL, copies[0, ], copies[0, ], data.frame(script = "b.R", folder = "results"))$change_type,
               "folder_made")
  # a whole folder of the deposit, copied beside the script (#590)
  folder <- data.frame(script = "a.R", file = "Data/", from = "zip/Data/", to = "code/Data/")
  expect_equal(.repro_later_rows(NULL, NULL, folder, NULL)$detail,
               "copied the folder zip/Data/, of the deposit, to code/Data/, where the script's paths start, and ran it once more")
})

test_that(".repro_relabel_outcomes gives outcomes that say nothing about the code, and a reason and group", {
  root <- withr::local_tempdir()
  rr <- run_rows(
    c("ok.py", "asks.py", "fails.py", "mute.py", "big.py"),
    c("ran_ok", "errored", "errored", "errored", "errored"),
    stderr = c("", "EOFError: EOF when reading a line", "ValueError: no", "",
               "FileNotFoundError: [Errno 2] No such file or directory: 'big.bin'"),
    error_type = c(NA, "runtime", "runtime", "runtime", "missing_file"))
  code <- list("ok.py" = "print(1)", "asks.py" = "x = input()", "fails.py" = "raise ValueError('no')",
               "mute.py" = "import sys", "big.py" = "open('big.bin')")
  listing <- data.frame(file_name = "big.bin", file_location = NA_character_, file_size = 9e9)
  out <- .repro_relabel_outcomes(rr, code, "Python", "process", listing, root, character(0))
  r <- out$run_results
  expect_equal(r$outcome, c("ran_ok", "needs_a_person", "errored", "errored", "not_downloaded"))
  # an outcome given here keeps no kind of error; an error of the code keeps its kind
  expect_equal(r$error_type, c(NA, NA, "runtime", "runtime", NA))
  expect_equal(r$error[4], "the script stopped without a message")
  expect_equal(out$not_downloaded$script, "big.py")
  expect_equal(out$lfs_stopped, list())
  expect_true(all(c("reason", "checked") %in% names(r)))
  expect_equal(r$reason, .repro_failure_reason(r$outcome, paste(r$error, r$stderr)))
  expect_equal(r$checked, .repro_check_group(r$outcome, r$reason, paste(r$error, r$stderr)))

  # the rules for a container apply in Docker only
  net <- run_rows("net.R", "errored", error = "cannot open URL 'https://example.org/x.csv'", error_type = "runtime")
  off <- .repro_needs_internet_error(paste(net$error, net$stderr))
  skip_if_not(off, "the message is not one the network rule knows")
  expect_equal(.repro_relabel_outcomes(net, list("net.R" = "x"), "R", "process", NULL, root, character(0))$run_results$outcome,
               "errored")
  in_docker <- .repro_relabel_outcomes(net, list("net.R" = "x"), "R", "docker", NULL, root, character(0))$run_results
  expect_equal(in_docker$outcome, "needs_internet")
  expect_identical(in_docker$error_type, NA_character_)

  # code recovered from a knitted report that failed: the reason says so
  rep_rr <- run_rows("report.R", "errored", error = "Error: boom", error_type = "runtime")
  expect_equal(.repro_relabel_outcomes(rep_rr, list("report.R" = "stop('boom')"), "R", "process", NULL, root,
                                       "report.R")$run_results$reason, "from_report")
})

test_that(".repro_merge_rerun puts the new results in place of the old", {
  rr <- run_rows(c("a.R", "b.R", "c.R"), c("errored", "ran_ok", "errored"))
  res <- run_rows(c("c.R", "a.R"), c("ran_ok", "skipped_time_limit"))
  # without an order: the rows stay where they were
  kept <- .repro_merge_rerun(rr, res)
  expect_equal(kept$file_name, c("a.R", "b.R", "c.R"))
  expect_equal(kept$outcome, c("skipped_time_limit", "ran_ok", "ran_ok"))
  # with an order: sorted by it, and a script it does not name comes last
  sorted <- .repro_merge_rerun(rr, res, c("c.R", "a.R"))
  expect_equal(sorted$file_name, c("c.R", "a.R", "b.R"))
  expect_equal(sorted$outcome, c("ran_ok", "skipped_time_limit", "ran_ok"))
  # a run that stopped with an error changes nothing, nor the order
  expect_identical(.repro_merge_rerun(rr, NULL, c("c.R", "a.R")), rr)
})

test_that(".repro_fetch_unopened fetches a listed file a script could not open and runs the script again", {
  d <- withr::local_tempdir()
  got_file <- file.path(d, "big.csv"); writeLines("x", got_file)
  here_file <- file.path(d, "here.csv"); writeLines("y", here_file)
  listing <- data.frame(file_name = c("data/big.csv", "other.csv", "here.csv"),
                        file_location = c(NA, NA, here_file),
                        file_url = c("https://example.org/big.csv", "https://example.org/other.csv", NA))
  rr <- run_rows(c("a.R", "b.R", "c.R"), c("errored", "ran_ok", "errored"),
                 error = c("cannot open file 'big.csv': No such file or directory", "",
                           "cannot open file 'nowhere.csv': No such file or directory"))
  fetched <- NULL; copied <- NULL; ran <- NULL
  local_mocked_bindings(
    .repro_fetch_files = function(structure_df, rows, ...) {
      fetched <<- structure_df$file_name[rows]
      structure_df$file_location[rows] <- got_file
      structure_df
    },
    repro_materialize_layout = function(plan, structure_df, root, ...) { copied <<- plan$source; invisible(NULL) })
  plan_of <- function(s) data.frame(source = s$file_location, target_path = s$file_name)
  again <- function(redo) { ran <<- redo; run_rows(redo, "ran_ok") }
  run <- function(lang = "R", run_results = rr, structure_df = listing, download = "data", total_timeout = 3600)
    .repro_fetch_unopened(run_results, structure_df, "old plan", download, total_timeout,
                          max_file_size = 100, max_download_size = 500, cache = FALSE, skip_on_api_limit = FALSE,
                          plan_of = plan_of, sandbox_root = d, run_again = again,
                          run_order_names = c("b.R", "a.R", "c.R"), lang = lang)
  expect_message(expect_message(out <- run(), "fetching 1 file(s) scripts could not open: data/big.csv", fixed = TRUE),
                 "re-running 1 script(s) with the fetched file(s): a.R", fixed = TRUE)
  expect_equal(fetched, "data/big.csv")
  expect_equal(copied, got_file)
  expect_equal(ran, "a.R")
  expect_equal(out$structure_df$file_location[1], got_file)
  expect_equal(out$plan$target_path, listing$file_name)
  # the new result in the place of the old, in the order the scripts ran in
  expect_equal(out$run_results$file_name, c("b.R", "a.R", "c.R"))
  expect_equal(out$run_results$outcome, c("ran_ok", "ran_ok", "errored"))

  # Python says less while it runs, and the result is the same
  msgs <- testthat::capture_messages(out_py <- run("Python"))
  expect_equal(msgs, "[repro] [repro/py] fetching 1 file(s) scripts could not open\n")
  expect_equal(out_py$run_results, out$run_results)

  # nothing is fetched when downloading is off, when nothing ran, when no file
  # can be fetched, or when the time is nearly up
  fetched <- NULL
  unchanged <- list(run_results = rr, structure_df = listing, plan = "old plan")
  expect_identical(run(download = "none"), unchanged)
  expect_identical(run(download = FALSE), unchanged)
  expect_identical(run(structure_df = listing[3, ]), list(run_results = rr, structure_df = listing[3, ], plan = "old plan"))
  expect_identical(run(total_timeout = Sys.time() + 30), unchanged)
  expect_null(run(run_results = NULL)$run_results)
  expect_null(fetched)

  # a file that could not be fetched: the listing is returned, nothing runs again
  ran <- NULL
  local_mocked_bindings(.repro_fetch_files = function(structure_df, rows, ...) structure_df)
  out <- suppressMessages(run())
  expect_null(ran)
  expect_identical(out$plan, "old plan")
  expect_identical(out$run_results, rr)
})

test_that(".repro_later_pass_prepare names the scripts to run again and .repro_later_pass_finish notes what ran", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "code"))
  writeLines("x", file.path(root, "code", "a.R"))
  before <- .repro_sandbox_names(root)
  # another script wrote the file a.R stopped on, after a.R ran
  writeLines("1", file.path(root, "code", "made.csv"))
  rr <- run_rows(c("a.R", "b.R"), c("errored", "ran_ok"),
                 error = c("cannot open file 'made.csv': No such file or directory", ""))
  run_tbl <- data.frame(file_name = c("a.R", "b.R"), script_path = file.path(root, "code", c("a.R", "b.R")),
                        run_dir = file.path(root, "code"))
  none <- data.frame(script = character(0), folder = character(0))
  p <- .repro_later_pass_prepare(rr, run_tbl, root, before, list(), none)
  expect_equal(p$later, list("a.R" = "made.csv"))
  expect_equal(p$redo, "a.R")
  expect_equal(nrow(p$placed), 0L)
  expect_equal(nrow(p$from_deposit), 0L)
  expect_equal(nrow(p$made), 0L)
  # a script that already ran again for that file does not run a third time
  p2 <- .repro_later_pass_prepare(rr, run_tbl, root, before, list("a.R" = "MADE.csv"), none)
  expect_length(p2$later, 0L)
  expect_length(p2$redo, 0L)

  # A copy an earlier pass placed is not a file another script wrote (#590): the
  # deposit holds M_inc.csv in net1 and net2, pass 1 copied net1's beside the
  # script, and the script now stops on net2's. Without `placed_paths` the pass-1
  # copy is taken for a later-written file and copied to the net2 path, with
  # net1's content; with it, net2's own file is placed.
  for (d in c("zip/Data/net1", "zip/Data/net2")) dir.create(file.path(root, d), recursive = TRUE)
  writeLines("net1", file.path(root, "zip/Data/net1/M_inc.csv"))
  writeLines("net2", file.path(root, "zip/Data/net2/M_inc.csv"))
  before2 <- .repro_sandbox_names(root)
  dir.create(file.path(root, "code/Data/net1"), recursive = TRUE)
  file.copy(file.path(root, "zip/Data/net1/M_inc.csv"), file.path(root, "code/Data/net1/M_inc.csv"))
  rr2 <- run_rows("a.R", "errored", error = "cannot open file 'Data/net2/M_inc.csv': No such file or directory")
  wrong <- .repro_later_pass_prepare(rr2, run_tbl, root, before2, list(), none, folder_cap = NULL)
  expect_equal(wrong$later, list("a.R" = "M_inc.csv"))
  expect_equal(readLines(file.path(root, "code/Data/net2/M_inc.csv")), "net1")
  unlink(file.path(root, "code/Data/net2"), recursive = TRUE)
  right <- .repro_later_pass_prepare(rr2, run_tbl, root, before2, list(), none,
                                     placed_paths = "code/Data/net1/M_inc.csv", folder_cap = NULL)
  expect_length(right$later, 0L)
  expect_equal(nrow(right$placed), 0L)
  expect_equal(right$from_deposit$from, "zip/Data/net2/M_inc.csv")
  expect_equal(readLines(file.path(root, "code/Data/net2/M_inc.csv")), "net2")
  expect_equal(right$redo, "a.R")
  # a folder placed whole counts with every file in it
  unlink(file.path(root, "code/Data/net2"), recursive = TRUE)
  whole <- .repro_later_pass_prepare(rr2, run_tbl, root, before2, list(), none,
                                     placed_paths = "code/Data/", folder_cap = NULL)
  expect_length(whole$later, 0L)
  expect_equal(whole$from_deposit$from, "zip/Data/net2/M_inc.csv")
  unlink(file.path(root, c("zip", "code/Data")), recursive = TRUE)

  f <- .repro_later_pass_finish(rr, run_rows("a.R", "ran_ok"), p$later, list(), list())
  expect_equal(f$ran, "a.R")
  expect_equal(f$written_later, list("a.R" = "made.csv"))
  expect_equal(f$seen, list("a.R" = "made.csv"))
  expect_equal(f$run_results$outcome, c("ran_ok", "ran_ok"))
  expect_equal(f$run_results$file_name, c("a.R", "b.R"))
  # no time to run it again: nothing is noted, and the row says so
  f2 <- .repro_later_pass_finish(rr, run_rows("a.R", "skipped_time_limit"), p$later, list(), list(),
                                 order_names = c("b.R", "a.R"))
  expect_length(f2$ran, 0L)
  expect_length(f2$written_later, 0L)
  expect_equal(f2$run_results$file_name, c("b.R", "a.R"))
  expect_equal(f2$run_results$outcome, c("ran_ok", "skipped_time_limit"))
})

test_that(".repro_rewrite_rows gives no row for a path that works as written (E-14)", {
  # .repro_keep_working_refs() marks it as_written with its own path as the
  # target; it got the row "data/x.csv" -> "data/x.csv"
  rewrites <- list("a.R" = data.frame(ref = c("data/x.csv", "C:/x/y.csv"), target = c("data/x.csv", "data/y.csv"),
                                      matched = c(TRUE, TRUE), ambiguous = c(FALSE, FALSE),
                                      as_written = c(TRUE, FALSE)))
  no_names <- data.frame(file_name = character(0), name_in_code = character(0), name_in_deposit = character(0))
  expect_equal(.repro_rewrite_rows(rewrites, no_names),
               data.frame(file_name = "a.R", change_type = "path_rewrite", detail = "\"C:/x/y.csv\" -> \"data/y.csv\""))
})

test_that(".repro_drop_identical_files keeps a copy in the folder of another study", {
  # study2/run.R was dropped as a copy of study1/run.R, though it reads other data
  d <- withr::local_tempdir()
  writeLines("x <- read.csv('data.csv')", file.path(d, "run.R"))
  paths <- c("study1/run.R", "study2/run.R", "study1/old/run.R", "study1_run.R", "study2_run.R")
  files <- data.frame(file_name = basename(paths), file_location = file.path(d, "run.R"),
                      file_url = NA_character_, file_path = paths)
  out <- .repro_drop_identical_files(files, character(0), readLines)
  # beside each other, or in one study, they read the same data
  expect_equal(out$files$file_path, c("study1/run.R", "study2/run.R", "study1_run.R"))
  expect_match(out$report[2], "(same as `study1_run.R`", fixed = TRUE)
  # a second repository with the same files holds the same data
  files <- files[c(1, 2, 1, 2, 1), ]
  files$file_path[5] <- "run.R"
  files$repo_url <- c("osf", "osf", "git", "git", "git")
  out <- .repro_drop_identical_files(files, character(0), readLines)
  expect_equal(out$files$file_path, c("study1/run.R", "study2/run.R"))
  expect_equal(out$files$repo_url, c("osf", "osf"))
  expect_equal(out$n_dup, 3)
})

test_that(".repro_definer_lookup gives the other scripts that define a name", {
  rr <- run_rows(c("a.R", "b.R", "c.R"), "errored", error_type = "undefined_variable", undefined_var = c("x", "y", "z"))
  defs <- repro_defined_vars(list(a.R = "x", b.R = c("x <- 1", "y"), c.R = c("x <- 2", "z <- 1")))
  expect_equal(.repro_definer_lookup(rr, defs), list("a.R||x" = "b.R, c.R"))
  # no run, or no script
  expect_equal(.repro_definer_lookup(NULL, defs), list())
  expect_equal(.repro_definer_lookup(rr, repro_defined_vars(list())), list())
})
