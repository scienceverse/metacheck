# Regression tests for the top 6 high-impact faults from metacheck-faults.md
# (U369, U297, U334, U362, U363, U377).

test_that("U369: .zenodo_license_id() maps CC BY-SA 4.0 and CC BY-NC-ND 4.0", {
  expect_equal(.zenodo_license_id("CC-By Attribution-ShareAlike 4.0 International"), "cc-by-sa-4.0")
  expect_equal(.zenodo_license_id("CC-By Attribution-ShareAlike 4.0"), "cc-by-sa-4.0")
  expect_equal(
    .zenodo_license_id("CC-By Attribution-NonCommercial-NoDerivatives 4.0 International"),
    "cc-by-nc-nd-4.0"
  )
  expect_equal(
    .zenodo_license_id("CC-By Attribution-NonCommercial-NoDerivatives 4.0"),
    "cc-by-nc-nd-4.0"
  )
})

test_that("U297: .task_error_re / tasks_in() recognizes isError and camelCase error columns", {
  expect_true(.task_is_error_col("isError"))
  expect_true(.task_is_error_col("trialError"))
  expect_true(.task_is_error_col("responseError"))
  expect_true(.task_is_error_col("iserror"))
  expect_true(.task_is_error_col("error"))
  expect_false(.task_is_error_col("correct"))
  expect_false(.task_is_error_col("terror"))

  d <- withr::local_tempdir()
  set.seed(1)
  df <- data.frame(
    participant = rep(paste0("p", 1:8), each = 24),
    condition = rep(c("near", "far"), length.out = 8 * 24),
    rt = round(stats::runif(8 * 24, 400, 900)),
    isError = rep(c(1, 0, 0, 0), length.out = 8 * 24)
  )
  utils::write.csv(df, file.path(d, "simon.csv"), row.names = FALSE)
  tk <- .repo_metadata_tasks(d, list.files(d), summaries = FALSE)
  expect_length(tk, 1L)
  expect_equal(tk[[1]]$accuracy$mean, 0.75, tolerance = 1e-6)
})

test_that("U334: convert_behaverse() writes response_time in seconds for Inquisit, jsPsych, and E-Prime", {
  d <- withr::local_tempdir()

  # Inquisit
  iq <- file.path(d, "stroop.iqdat")
  writeLines(c(
    "subject\tblockcode\ttrialnum\ttrialcode\tresponse\tlatency\tcorrect",
    "7\tstroop\t1\tred\t19\t845\t1"
  ), iq)
  expect_equal(convert_behaverse(iq)$stroop$Response[[1]]$response_time, 0.845)

  # jsPsych
  jp <- file.path(d, "j1_stroop-data.csv")
  utils::write.csv(data.frame(
    trial_type = c("html", "html"), trial_index = c(0, 1),
    rt = c("", 620), response = c("", "left"), stimulus = c("+", "word")
  ), jp, row.names = FALSE)
  jp_docs <- convert_behaverse(jp)
  expect_equal(jp_docs[[1]]$Response[[2]]$response_time, 0.62)

  # E-Prime
  ep <- file.path(d, "naming-1-1.txt")
  writeLines(c(
    "*** Header Start ***", "Experiment: naming", "Subject: 1", "Session: 1",
    "*** Header End ***",
    "\tLevel: 2", "\t*** LogFrame Start ***",
    "\tRunning: BlockA", "\tProcedure: proc",
    "\tstim.OnsetTime: 1000", "\tstim.RTTime: 1750", "\tstim.RT: 750",
    "\tstim.ACC: 1", "\tstim.RESP: l", "\t*** LogFrame End ***"
  ), ep)
  expect_equal(convert_behaverse(ep)$naming$Response[[1]]$response_time, 0.75)
})

test_that("U362: ref_consistency does not Cartesian-join NA text_id rows", {
  p <- demopaper()
  base_extra <- module_run(p, "ref_consistency")$summary_table$n_extra
  p$bib$text_id[4] <- NA
  p$text$text_id[1:3] <- NA
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$summary_table$n_extra, base_extra)
})

test_that("U363: ref_table() preserves existing bib$doi when bib_match$doi is NA", {
  p <- demopaper()
  orig_doi <- ref_table(p)$doi[3]
  expect_false(is.na(orig_doi))
  p$bib_match <- data.frame(bib_id = 3L, service = "openalex", doi = NA_character_)
  expect_equal(ref_table(p)$doi[3], orig_doi)
  # A non-NA matched DOI still overrides the original
  p$bib_match <- data.frame(bib_id = 3L, service = "openalex", doi = "10.1234/override")
  expect_equal(ref_table(p)$doi[3], "10.1234/override")
})

test_that("U377: Grobid reader does not carry 'references' section type onto trailing appendices", {
  d <- withr::local_tempdir()
  section <- function(head, text) paste0("<div><head>", head, "</head><p>", text, "</p></div>")
  tei <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<TEI xmlns="http://www.tei-c.org/ns/1.0"><teiHeader/><text><body>',
    section("Results", "The groups differed, p = .021."),
    section("References", "Doe, J. (2001). A title."),
    section("Appendix A", "In a further sample the effect was smaller, p = .040."),
    "</body></text></TEI>"
  )
  f <- file.path(d, "a.tei.xml")
  writeLines(tei, f)
  p <- read(f)
  pvals <- extract_p_values(p)$text
  expect_true("p = .021" %in% pvals)
  expect_true("p = .040" %in% pvals)
  expect_true("p = .040" %in% module_run(p, "all_p_values")$table$text)
})
