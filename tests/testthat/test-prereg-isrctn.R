test_that("isrctn_info", {
  expect_true(is.function(metacheck::isrctn_info))
  expect_no_error(helplist <- help(isrctn_info, metacheck))

  expect_error(isrctn_info(bad_arg))
  expect_error(isrctn_info(list(1)), "id must be")

  # nothing asked for, or no ISRCTN id: no request
  local_mocked_bindings(.isrctn_fetch = function(keys) stop("no request expected"), .package = "metacheck")
  r <- isrctn_info(character(0))
  expect_equal(nrow(r), 0)
  expect_equal(names(r)[1:2], c("id", "url"))
  expect_equal(tail(names(r), 3), c("registered_prospectively", "days_registered_after_start", "error"))
  r <- isrctn_info("NCT01234567")
  expect_equal(r$error, "not an ISRCTN number")
  expect_true(is.na(r$url))
})

test_that("ISRCTN helpers", {
  expect_equal(metacheck:::.isrctn_key(c("ISRCTN17573805", "ISRCTN 17573805", "isrctn17573805",
                                         "17573805", "ISRCTN1757380", "NCT01234567")),
               c("17573805", "17573805", "17573805", "17573805", NA, NA))

  # the history ISRCTN keeps in the text
  h <- metacheck:::.prereg_inline_history(
    "Current primary outcome measure as of 30/04/2024:\n\nPain at 6 weeks\n\n_____\n\nPrevious primary outcome measure:\n\nPain at 12 weeks")
  expect_equal(h, list(current = "Pain at 6 weeks", registered = "Pain at 12 weeks", changed = TRUE))
  h <- metacheck:::.prereg_inline_history("Pain at 6 weeks")
  expect_equal(h, list(current = "Pain at 6 weeks", registered = "Pain at 6 weeks", changed = FALSE))

  # the first number of a text
  first <- metacheck:::.prereg_first_number
  expect_equal(first("1500 (500 per arm)"), 1500L)
  expect_equal(first("1,200 adults"), 1200L)
  expect_true(is.na(first("not given")))
})

test_that("the ISRCTN rows of the fields table", {
  f <- metacheck:::.prereg_registry_fields("isrctn")
  expect_true(all(c("title", "primary_outcomes", "date_registered", "date_start",
                    "sample_size", "contact") %in% f$field))
  expect_equal(f$path[f$field == "date_registered"], "trial/isrctn/@dateAssigned")
  expect_equal(f$type[f$field == "sample_size"], "integer")
})

test_that("the sample size as written is kept beside the number (#889)", {
  trial <- xml2::read_xml(paste0(
    "<fullTrial><trial><isrctn>12345678</isrctn><participants>",
    "<targetEnrolment>500 per arm, 1500 in total</targetEnrolment></participants></trial></fullTrial>"))
  row <- metacheck:::.isrctn_record_row(trial, metacheck:::.isrctn_fields())
  expect_equal(row$sample_size, 500L)
  expect_equal(row$sample_size_text, "500 per arm, 1500 in total")
  # a changed sample size is one changed item, though it fills two fields
  changed <- xml2::read_xml(paste0(
    "<fullTrial><trial><isrctn>12345678</isrctn><participants><targetEnrolment>",
    "Current target number of participants as of 01/02/2024: 160 (80 per arm)\n_____\n",
    "Previous target number of participants: 200</targetEnrolment></participants></trial></fullTrial>"))
  changed <- metacheck:::.isrctn_record_row(changed, metacheck:::.isrctn_fields())
  expect_equal(changed$sample_size_text, "160 (80 per arm)")
  expect_equal(changed$changed_since_registration, "sample_size")
  row$paper_id <- "a"
  row$url <- "https://www.isrctn.com/ISRCTN12345678"
  report <- paste(unlist(metacheck:::.prereg_isrctn_report(row)), collapse = "\n")
  expect_match(report, "500 per arm, 1500 in total", fixed = TRUE)
  # a record stored before the text was kept shows the number
  row$sample_size_text <- NULL
  report <- paste(unlist(metacheck:::.prereg_isrctn_report(row)), collapse = "\n")
  expect_match(report, "\\b500\\b")
})

test_that("isrctn_info reads several trials in one request", {
  metacheck:::.prereg_session_clear()
  n <- 0
  fetch <- metacheck:::.isrctn_fetch
  local_mocked_bindings(.isrctn_fetch = function(keys) { n <<- n + 1; fetch(keys) }, .package = "metacheck")
  r <- isrctn_info(c("ISRCTN17573805", "ISRCTN20141297", "ISRCTN 71674628", "ISRCTN00000000", "foo"))
  expect_equal(n, 1)
  expect_equal(nrow(r), 5)
  expect_equal(r$id, c("ISRCTN17573805", "ISRCTN20141297", "ISRCTN71674628", "ISRCTN00000000", "foo"))
  expect_equal(r$error, c(NA, NA, NA, "not found on ISRCTN", "not an ISRCTN number"))
  expect_equal(r$url[1], "https://www.isrctn.com/ISRCTN17573805")
  expect_match(r$title[1], "^The CIPHER study")
  expect_equal(r$date_registered[1], "2018-02-01")
  expect_equal(r$date_start[1], "2017-12-11")
  expect_equal(r$days_registered_after_start[1], 52)
  expect_false(r$registered_prospectively[1])
  expect_equal(r$sample_size[1], 4000L)
  expect_equal(r$study_type[1], "Observational")

  # the current text, and the text as registered
  expect_match(r$research_questions[1], "clinically confirmed PSH", fixed = TRUE)
  expect_match(r$research_questions_registered[1], "radiologically confirmed PSH", fixed = TRUE)
  expect_false(grepl("Previous", r$research_questions[1]))
  expect_match(r$changed_since_registration[1], "primary_outcomes", fixed = TRUE)
  expect_true(is.na(r$changed_since_registration[2]))
  expect_equal(r$primary_outcomes_registered[2], r$primary_outcomes[2])

  # the public contact, with an e-mail address
  expect_match(r$contact[1], "Lucy Ellis (Scientific)", fixed = TRUE)
  expect_match(r$contact[1], "@", fixed = TRUE)
  expect_match(r$documents[1], "Protocol", fixed = TRUE)

  # read again from the session, without a request
  local_mocked_bindings(.isrctn_fetch = function(keys) stop("no request expected"), .package = "metacheck")
  expect_equal(isrctn_info("ISRCTN17573805")$title, r$title[1])
}, mock = "mock")

test_that("isrctn_info with a table and the cache", {
  metacheck:::.prereg_session_clear()
  dir <- withr::local_tempdir()
  withr::local_options(metacheck.repo_info_cache.dir = dir)
  p <- test_paper(c("The trial was registered as ISRCTN17573805.",
                    "The review was registered in PROSPERO (CRD42016034040)."))
  regs <- registration_ids(p)
  r <- isrctn_info(regs, cache = TRUE)
  expect_equal(nrow(r), 1)
  expect_true(all(c("paper_id", "role", "title") %in% names(r)))
  expect_true(file.exists(metacheck:::.repo_info_cache_path("isrctn", "17573805")))

  metacheck:::.prereg_session_clear()
  local_mocked_bindings(.isrctn_fetch = function(keys) stop("no request expected"), .package = "metacheck")
  expect_equal(isrctn_info("ISRCTN17573805", cache = TRUE)$title, r$title)
}, mock = "mock")

test_that("an error for all of a request", {
  metacheck:::.prereg_session_clear()
  local_mocked_bindings(.isrctn_fetch = function(keys) "ISRCTN could not be reached: timeout", .package = "metacheck")
  r <- isrctn_info(c("ISRCTN17573805", "ISRCTN20141297"))
  expect_equal(r$error, rep("ISRCTN could not be reached: timeout", 2))
  expect_equal(r$id, c("ISRCTN17573805", "ISRCTN20141297"))
})

test_that("prereg_check reads the trial's ISRCTN registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The trial was registered as ISRCTN17573805.")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  # registered 52 days after recruitment started
  expect_equal(mo$summary_table$registered_after_start, 1)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$registration_info$id, "ISRCTN17573805")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on ISRCTN was read", fixed = TRUE)
  expect_match(report, "52 days after recruitment started", fixed = TRUE)
  expect_match(report, "the primary outcomes were changed after registration", fixed = TRUE)
}, mock = "mock")
