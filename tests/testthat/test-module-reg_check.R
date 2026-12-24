# what regcheck_compare() returns: a tidy per-dimension comparison table
mock_regcheck_table <- data.frame(
  dimension = c("Sample size", "Hypotheses", "Exclusion criteria"),
  deviation_judgement = c("yes", "no", "missing"),
  paper_summary = c("120 participants", "H1: A > B", "not described"),
  prereg_summary = c("100 participants", "H1: A > B", "exclude RT < 200 ms"),
  deviation_information = c(
    "Paper sample (120) exceeds preregistered sample (100).",
    "Consistent.",
    "Cannot be assessed from the paper."
  ),
  paper_quotes = "[PAPER_0001] quote",
  prereg_quotes = "[REG_0001] quote"
)

test_that("reg_check module exists", {
  mods <- module_list()
  expect_true("reg_check" %in% mods$name)
})

test_that("no preregistrations", {
  paper <- test_paper("There are no links here.")
  mo <- module_run(paper, "reg_check")

  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "No preregistrations")
  expect_equal(mo$summary_table$regcheck_deviations, 0)
})

test_that("standalone run (prereg_check run internally)", {
  testthat::local_mocked_bindings(
    regcheck_compare = function(...) mock_regcheck_table,
    .package = "metacheck"
  )

  guid <- "5xysn"
  paper <- test_paper("The study was preregistered.", url = paste0("https://osf.io/", guid))
  mo <- module_run(paper, "reg_check")

  # one row per compared dimension, labelled with prereg and paper ids
  expect_equal(nrow(mo$table), 3)
  expect_contains(names(mo$table),
                  c("dimension", "deviation_judgement", "prereg_id",
                    "paper_id"))
  expect_equal(unique(mo$table$prereg_id), guid)
  expect_equal(unique(mo$table$paper_id), paper_id(paper))

  # judgement counts in the summary table
  expect_equal(mo$summary_table$regcheck_deviations, 1)
  expect_equal(mo$summary_table$regcheck_consistent, 1)
  expect_equal(mo$summary_table$regcheck_unclear, 1)

  # presented in the report with the LLM disclaimer
  expect_true(any(grepl("RegCheck", mo$report)))
  expect_true(any(grepl("potential deviation", mo$report)))
  expect_true(any(grepl("large language model", mo$report)))
  expect_match(mo$summary_text, "flagged 1 potential deviation")

  # traffic light stays informational (no automated evaluation)
  expect_equal(mo$traffic_light, "info")
}, "mock")

test_that("chained after prereg_check", {
  # the recorded AsPredicted web page, not the API
  withr::local_options(metacheck.researchbox.token = "")
  testthat::local_mocked_bindings(
    online = function(...) TRUE,
    regcheck_compare = function(...) mock_regcheck_table,
    .package = "metacheck"
  )

  paper <- demopaper()
  mo <- paper |>
    module_run("prereg_check") |>
    module_run("reg_check")

  # demopaper has 2 preregistrations -> one comparison per prereg
  expect_equal(nrow(mo$table), 6)
  expect_setequal(unique(mo$table$prereg_id), c("48ncu", "by8i8v"))
  expect_equal(mo$summary_table$regcheck_deviations, 2)
  expect_equal(mo$traffic_light, "info")
}, "mock")

test_that("duplicate prereg links are compared only once", {
  calls <- 0
  testthat::local_mocked_bindings(
    regcheck_compare = function(...) {
      calls <<- calls + 1
      mock_regcheck_table
    },
    .package = "metacheck"
  )

  paper <- test_paper("The study was preregistered.", url = "https://osf.io/5xysn")
  prereg_out <- module_run(paper, "prereg_check")
  # simulate a paper that links the same preregistration twice
  prereg_out$table <- rbind(prereg_out$table, prereg_out$table)

  mo <- module_run(prereg_out, "reg_check")

  expect_equal(calls, 1)
  expect_equal(nrow(mo$table), 3)
  expect_equal(unique(mo$table$prereg_id), "5xysn")
}, "mock")

local({
  test_that("prereg_row_text flattens a prereg row to text", {
    row <- data.frame(
      paper_id = "p1",
      id = "abc123",
      link = "https://osf.io/abc123",
      ia_url = "https://web.archive.org/abc",
      via_project = "proj1",
      counted = TRUE,
      hypotheses = "We predict A > B.",
      sample_size = "N = 100"
    )
    txt <- metacheck:::prereg_row_text(row)

    # paper_id, link, ia_url and metacheck's own notes are excluded
    expect_false(grepl("paper_id", txt))
    expect_false(grepl("via_project|counted", txt))
    expect_false(grepl("osf.io", txt))
    expect_false(grepl("web.archive", txt))

    # content fields appear with their name as a header
    expect_match(txt, "hypotheses")
    expect_match(txt, "We predict A > B\\.")
    expect_match(txt, "sample_size")
    expect_match(txt, "N = 100")
  })

  test_that("prereg_row_text skips NA and empty fields", {
    row <- data.frame(
      paper_id = "p1",
      link = NA_character_,
      ia_url = "",
      hypotheses = NA_character_,
      sample_size = "   "
    )
    txt <- metacheck:::prereg_row_text(row)
    expect_equal(txt, "")
  })
})

test_that("all comparisons failing returns an error light", {
  testthat::local_mocked_bindings(
    regcheck_compare = function(...) stop("RegCheck server unreachable"),
    .package = "metacheck"
  )

  guid <- "5xysn"
  paper <- test_paper("The study was preregistered.", url = paste0("https://osf.io/", guid))
  expect_message(
    mo <- module_run(paper, "reg_check"),
    "RegCheck comparison failed"
  )

  expect_equal(mo$traffic_light, "fail")   # "error" is not a light (U30)
  expect_match(mo$summary_text, "RegCheck comparison failed")
  expect_true(is.na(mo$summary_table$regcheck_deviations))
}, "mock")

test_that("partial failure: successful comparisons are still returned", {
  calls <- 0
  testthat::local_mocked_bindings(
    online = function(...) TRUE,
    regcheck_compare = function(...) {
      calls <<- calls + 1
      if (calls == 1) mock_regcheck_table else stop("second prereg failed")
    },
    .package = "metacheck"
  )

  paper <- demopaper()  # has 2 preregistrations: 48ncu and by8i8v
  expect_message(
    mo <- paper |>
      module_run("prereg_check") |>
      module_run("reg_check"),
    "RegCheck comparison failed"
  )

  # one succeeded, one failed -> results from the successful one are returned
  expect_equal(mo$traffic_light, "info")
  expect_equal(nrow(mo$table), 3)
  expect_equal(length(unique(mo$table$prereg_id)), 1)
}, "mock")

test_that("a preregistration on AsPredicted that could not be read is named, not called absent (#662)", {
  withr::local_options(metacheck.researchbox.token = "")
  testthat::local_mocked_bindings(
    online = function(...) FALSE,
    regcheck_compare = function(...) mock_regcheck_table,
    .package = "metacheck"
  )
  p1 <- test_paper("Preregistered at https://aspredicted.org/by8i8v.pdf.")
  p2 <- test_paper("There are no links here.")
  mo <- module_run(paperlist(p1, p2), "reg_check")
  expect_equal(mo$traffic_light, "fail")
  expect_match(mo$summary_text, "We found 1 AsPredicted link that could not be read", fixed = TRUE)
  expect_equal(mo$summary_table$regcheck_deviations, c(NA, 0))

  # the demo paper also has a registration on the OSF, which is compared
  mo <- demopaper() |>
    module_run("prereg_check") |>
    module_run("reg_check")
  expect_equal(unique(mo$table$prereg_id), "48ncu")
  expect_match(mo$summary_text, "1 AsPredicted link could not be read and was not compared.", fixed = TRUE)
}, "mock")

test_that("a missing judgement is left out of the counts, and shared preregistrations get a section per paper (U120)", {
  # the summary read "flagged NA potential deviationNA"; two papers linking
  # one preregistration shared one section
  odd <- mock_regcheck_table
  odd$deviation_judgement[2] <- NA
  testthat::local_mocked_bindings(regcheck_compare = function(...) odd, .package = "metacheck")
  guid <- "5xysn"
  text <- "The study was preregistered."
  p1 <- test_paper(text, url = paste0("https://osf.io/", guid)); p1$paper_id <- "p1"
  p2 <- test_paper(text, url = paste0("https://osf.io/", guid)); p2$paper_id <- "p2"
  mo <- module_run(paperlist(p1, p2), "reg_check")
  expect_false(grepl("NA", mo$summary_text))
  expect_equal(mo$summary_table$regcheck_deviations, c(1, 1))
  r <- paste(unlist(mo$report), collapse = "\n")
  expect_match(r, "Comparison of paper p1 with preregistration", fixed = TRUE)
  expect_match(r, "Comparison of paper p2 with preregistration", fixed = TRUE)
}, "mock")

# prereg_check's answers without a request: A and B are preregistrations, C is
# withdrawn, D has no answers, E is an Open-Ended Registration
mock_osf <- function(guid) {
  id <- sub("^.*/", "", guid)
  info <- list(id = id, type = "registrations", attributes = list(
    title = paste("Registration", id), date_created = "2020-01-01", withdrawn = id == "ccccc",
    registration_supplement = if (id == "eeeee") "Open-Ended Registration" else "OSF Preregistration",
    registration_responses = if (id %in% c("aaaaa", "bbbbb", "eeeee")) list(q1 = "We expect A > B.") else list()))
  list(type = "registrations", info = info, registrations = list())
}
reg_paper <- function(id, text = "The study was preregistered (https://osf.io/%s).", paper_id = "p") {
  p <- test_paper(paste(sprintf(text, id), collapse = " "))
  p$paper_id <- paper_id
  p
}

test_that("without any judgement of the language model the comparison failed", {
  # the server stores an empty judgement for a dimension the model failed on:
  # the report said "flagged 0 potential deviations"
  rc <- mock_regcheck_table
  rc$deviation_judgement <- c("", "", NA)
  rc$deviation_information <- "[Model did not return a valid response: connection refused]"
  local_mocked_bindings(.osf_lookup = mock_osf, regcheck_compare = function(...) rc,
                        osf_schema_labels = function(info) c(q1 = "Hypotheses"), .package = "metacheck")
  mo <- suppressMessages(module_run(reg_paper("aaaaa"), "reg_check"))
  expect_equal(mo$traffic_light, "fail")
  expect_match(mo$summary_text, "the RegCheck comparison failed: [Model did not return a valid response: connection refused].", fixed = TRUE)
  expect_true(is.na(mo$summary_table$regcheck_deviations))

  # no reason, and no rows
  for (empty in list(transform(rc, deviation_information = NA), rc[0, ])) {
    local_mocked_bindings(regcheck_compare = function(...) empty, .package = "metacheck")
    mo <- suppressMessages(module_run(reg_paper("aaaaa"), "reg_check"))
    expect_equal(mo$traffic_light, "fail")
    expect_match(mo$summary_text, "failed: the language model gave no judgement.", fixed = TRUE)
  }

  # some dimensions only
  rc$deviation_judgement[1] <- "yes"
  local_mocked_bindings(regcheck_compare = function(...) rc, .package = "metacheck")
  mo <- suppressMessages(module_run(reg_paper("aaaaa"), "reg_check"))
  expect_equal(mo$traffic_light, "info")
  expect_equal(mo$summary_table$regcheck_deviations, 1)
  expect_match(mo$summary_text, "The language model gave no judgement for 2 dimensions.", fixed = TRUE)
})

test_that("a comparison that failed is named, and its paper has NA, not zero deviations", {
  asked <- character(0)
  local_mocked_bindings(
    .osf_lookup = mock_osf, osf_schema_labels = function(info) c(q1 = "Hypotheses"),
    regcheck_compare = function(paper_text, prereg_text, ...) {
      asked <<- c(asked, prereg_text)
      if (grepl("bbbbb", prereg_text)) stop("Timed out.")
      mock_regcheck_table
    }, .package = "metacheck")
  ps <- paperlist(reg_paper("aaaaa", paper_id = "p1"), reg_paper("bbbbb", paper_id = "p2"),
                  reg_paper(character(0), paper_id = "p3"), reg_paper("ccccc", paper_id = "p4"),
                  reg_paper("ddddd", paper_id = "p5"))
  mo <- suppressMessages(module_run(ps, "reg_check"))
  expect_equal(mo$summary_table$paper_id, paste0("p", 1:5))
  expect_equal(mo$summary_table$regcheck_deviations, c(1, NA, 0, NA, NA))
  expect_equal(mo$summary_table$regcheck_unclear, c(1, NA, 0, NA, NA))
  expect_match(mo$summary_text, "3 comparisons failed: bbbbb (Timed out), ccccc (the preregistration was withdrawn,", fixed = TRUE)
  expect_match(mo$summary_text, "ddddd (metacheck found no answers in the preregistration;", fixed = TRUE)
  expect_match(mo$report[[1]], "bbbbb (Timed out)", fixed = TRUE)
  # a registration that was withdrawn, or has no answers, is not sent
  expect_length(asked, 2)
  expect_false(any(grepl("ccccc|ddddd", asked)))

  # all failed: zero only for the paper without a preregistration
  mo <- suppressMessages(module_run(ps[2:4], "reg_check"))
  expect_equal(mo$traffic_light, "fail")
  expect_equal(mo$summary_table$regcheck_deviations, c(NA, 0, NA))
})

test_that("an Open-Ended Registration that prereg_check does not count is not compared", {
  local_mocked_bindings(.osf_lookup = mock_osf, osf_schema_labels = function(info) c(q1 = "Hypotheses"),
                        regcheck_compare = function(...) mock_regcheck_table, .package = "metacheck")
  mo <- suppressMessages(module_run(reg_paper("eeeee", "The data are at https://osf.io/%s."), "reg_check"))
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$regcheck_deviations, 0)
  expect_match(mo$summary_text, "1 Open-Ended Registration was not compared", fixed = TRUE)
  mo <- suppressMessages(module_run(reg_paper(c("eeeee", "aaaaa"), "The data are at https://osf.io/%s."), "reg_check"))
  expect_equal(mo$table$prereg_id, rep("aaaaa", 3))
  expect_match(mo$summary_text, "1 Open-Ended Registration was not compared", fixed = TRUE)
  mo <- suppressMessages(module_run(reg_paper("eeeee"), "reg_check"))
  expect_equal(mo$table$prereg_id, rep("eeeee", 3))
})

test_that("prereg_check is not run again after a run that could read nothing", {
  asked <- 0
  local_mocked_bindings(.osf_lookup = function(guid) {
    asked <<- asked + 1
    list(type = "unreachable", info = NULL, registrations = list())
  }, .package = "metacheck")
  first <- module_run(reg_paper("aaaaa"), "prereg_check")
  mo <- module_run(first, "reg_check")
  expect_equal(asked, 1)
  expect_equal(mo$traffic_light, "na")
  # but after one that stopped with an error
  first$traffic_light <- "fail"
  module_run(first, "reg_check")
  expect_equal(asked, 2)
})

test_that("the server's labels are taken out of the quotes, not confidence intervals", {
  rc <- mock_regcheck_table
  rc$paper_quotes <- "[PAPER_0012, relevance_score=0.812] The difference was 8 ms, 95% CI [2, 14].\n\n[PAPER_0013] Ages were [18, 65]."
  local_mocked_bindings(.osf_lookup = mock_osf, osf_schema_labels = function(info) c(q1 = "Hypotheses"),
                        regcheck_compare = function(...) rc, .package = "metacheck")
  mo <- suppressMessages(module_run(reg_paper("aaaaa"), "reg_check"))
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "95% CI [2, 14]", fixed = TRUE)
  expect_match(report, "Ages were [18, 65]", fixed = TRUE)
  expect_no_match(report, "PAPER_00|REG_0001")
})
