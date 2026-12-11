test_that("exists", {
  expect_true(is.function(metacheck::retractionwatch))
  expect_true(is.function(metacheck::rw))
  expect_true(is.function(metacheck::rw_date))
  expect_true(is.function(metacheck::rw_update))
  expect_no_error(helplist <- help(retractionwatch, metacheck))
})

test_that("errors", {
  expect_error(retractionwatch(bad_arg))
})

test_that("defaults", {
  rw <- retractionwatch()
  expect_equal(names(rw), c("doi", "retractionwatch", "retraction_date"))
  expect_equal(rw, rw())

  date <- rw_date()
  expect_equal(date, attr(rw, "date"))
})

test_that("rw_update", {
  skip()
  path <- rw_update()
  expect_true(grepl("retractionwatch\\.Rds$", path))
  expect_true(file.exists(path))
}, "mock")

test_that("retractionwatch has no blank DOIs (U15)", {
  # a blank DOI matched every reference without a DOI in a join on doi
  r <- retractionwatch()
  expect_false(any(is.na(r$doi) | !nzchar(r$doi)))
})

test_that("the table has a date for every kind of notice (#716)", {
  r <- retractionwatch()
  n_kinds <- lengths(strsplit(r$retractionwatch, ";"))
  n_dates <- lengths(strsplit(paste0(r$retraction_date, ";."), ";")) - 1L
  expect_equal(n_dates, n_kinds)
  # the Wakefield paper: corrected in 2004, retracted in 2010
  w <- r[tolower(r$doi) == "10.1016/s0140-6736(97)11096-0", ]
  expect_equal(w$retractionwatch, "Correction;Retraction")
  expect_equal(w$retraction_date, "2004-03-06;2010-02-06")
})

test_that(".rw_summarise keeps the kinds in the file's order, each with its earliest date (#716)", {
  csv <- data.frame(
    OriginalPaperDOI = c("10.1/a ", "10.1/a", "10.1/a", "10.1/b", "unavailable", "", "10.1/c"),
    RetractionNature = c("Retraction", "Expression of concern", "Retraction", "Correction",
                         "Retraction", "Retraction", ""),
    RetractionDate = c("10/29/2023 0:00", "6/8/2023 0:00", "1/2/2023 0:00", "", "1/1/2020 0:00",
                       "1/1/2020 0:00", "1/1/2020 0:00"))
  out <- .rw_summarise(csv)
  expect_equal(names(out), c("doi", "retractionwatch", "retraction_date"))
  expect_equal(out$doi, c("10.1/a", "10.1/b"))
  expect_equal(out$retractionwatch, c("Retraction;Expression of concern", "Correction"))
  # of the two retraction records the earliest date; a record without a date
  # keeps an empty place
  expect_equal(out$retraction_date, c("2023-01-02;2023-06-08", ""))
})

test_that("a downloaded copy without dates is not used (#716)", {
  dir <- tools::R_user_dir("metacheck", "data")
  path <- file.path(dir, "retractionwatch.Rds")
  skip_if(file.exists(path), "a downloaded copy exists")
  dir.create(dir, FALSE, TRUE)
  old <- data.frame(doi = "10.1/only-in-old-copy", retractionwatch = "Retraction")
  attr(old, "date") <- Sys.Date() + 1
  saveRDS(old, path)
  withr::defer(unlink(path))
  expect_true("retraction_date" %in% names(retractionwatch()))
  expect_false("10.1/only-in-old-copy" %in% retractionwatch()$doi)
  # with dates, the newer downloaded copy is used
  old$retraction_date <- "2020-01-01"
  saveRDS(old, path)
  expect_equal(retractionwatch()$doi, "10.1/only-in-old-copy")
})
