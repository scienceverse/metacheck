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
