test_that("asr_info", {
  expect_true(is.function(metacheck::asr_info))
  expect_no_error(helplist <- help(asr_info, metacheck))

  expect_error(asr_info(bad_arg))
  expect_error(asr_info(list(1)), "id must be")

  # nothing asked for, or no Animal Study Registry DOI: no request
  local_mocked_bindings(.asr_fetch = function(keys) stop("no request expected"), .package = "metacheck")
  r <- asr_info(character(0))
  expect_equal(nrow(r), 0)
  r <- asr_info("10.5281/zenodo.2669586")
  expect_equal(r$error, "not an Animal Study Registry number")
  expect_equal(metacheck:::.asr_key(c("10.17590/asr.0000274", "https://doi.org/10.17590/ASR.0000274",
                                      "doi: 10.17590/asr.0000274", "10.17590/asr.274")),
               c(rep("10.17590/asr.0000274", 3), NA))
})

test_that("asr_info reads the DOIs' metadata in one request", {
  metacheck:::.prereg_session_clear()
  n <- 0
  fetch <- metacheck:::.asr_fetch
  local_mocked_bindings(.asr_fetch = function(keys) { n <<- n + 1; fetch(keys) }, .package = "metacheck")
  r <- asr_info(c("10.17590/asr.0000274", "10.17590/asr.0000300", "10.17590/asr.0000123"))
  expect_equal(n, 1)
  expect_equal(r$error, c(NA, NA, "not found on Animal Study Registry"))
  expect_equal(r$url[1], "https://doi.org/10.17590/asr.0000274")
  expect_equal(r$title[1], "RSV-Protect")
  expect_equal(r$date_registered[1], "2021-11-05")
  expect_equal(r$contact[1], "Matthias Tenbusch, Federal Institute for Risk Assessment")
  expect_equal(r$contact[2], "Saad El-Din El-Gendy")
  expect_match(r$conditions[1], "respiratory syncytial virus", fixed = TRUE)
  # the registration itself is a PDF: no timing
  expect_true(all(is.na(r$registered_prospectively)))
}, mock = "mock")

test_that("prereg_check names the study's Animal Study Registry registration", {
  metacheck:::.prereg_session_clear()
  p <- test_paper("The study was preregistered in the Animal Study Registry (doi: 10.17590/asr.0000274).")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$registration_info$title, "RSV-Protect")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration on the Animal Study Registry was found", fixed = TRUE)
}, mock = "mock")
