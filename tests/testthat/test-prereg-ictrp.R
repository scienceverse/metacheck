# A small snapshot: four trials of the ICTRP export of 1 March 2024, as
# data-raw/ictrp_snapshot.R stores them, and two made up (a Dutch trial
# found by its old NTR number, and a ChiCTR trial without a date of
# registration)
ictrp_test_snapshot <- function(dir) {
  snap <- data.frame(
    Export_date = as.POSIXct("2026-12-17 05:01:48", tz = "UTC"),
    TrialID = c("ACTRN12624000206527", "ChiCTR2400081437", "JPRN-jRCTs041230161", "NL-OMON57607",
                "NL-OMON99999", "ChiCTR2000099999"),
    Source_Register = c("ANZCTR", "ChiCTR", "JPRN", "NL-OMON", "NL-OMON", "ChiCTR"),
    web_address = c("https://anzctr.org.au/ACTRN12624000206527.aspx",
                    "https://www.chictr.org.cn/showproj.html?proj=222111",
                    "https://jrct.mhlw.go.jp/latest-detail/jRCTs041230161",
                    "https://onderzoekmetmensen.nl/en/trial/57607", NA, NA),
    Public_title = c("The Helpful Activities Before It is Time for Bed (HABITS) Study",
                     "Observation of Life Enhancer probiotic capsules", "Pilot trial of Codonopsis lanceolata",
                     "Pelvic Floor Muscle Physiotherapy effect on Stress urine Incontinence",
                     "A made-up Dutch trial", "A made-up Chinese trial"),
    Date_registration = c("01/03/2024", "2024-03-01", "01/03/2024", "2024-03-01", "15/06/2015", "1990-01-01"),
    Date_registration3 = c("20240301", "20240301", "20240301", "20240301", "20150615", "19900101"),
    Date_enrollement = c("09/03/2024", "2024-03-01", "09/05/2024", "2024-03-19", "March 1, 2015", "2020-05-01"),
    Prospective_registration = c("Yes", "Yes", "Yes", "Yes", "No", "No"),
    Target_size = c("72", "Control:50;Probiotics:50;", "8", "80", "1,500", NA),
    Primary_outcome = c("Total sleep time (minutes)", "cure rate of infection",
                        "Safety", "<p>Muscle strain:<br /><br>o Before PFMT<br /><br>o After PFMT</p>", NA, NA),
    Secondary_ID = c("Nil known", NA, "Nil known", "NL85627.100.24", "NTR4321; NL4321", NA),
    Contact_Firstname = c("Rachael Taylor", "Cheng Jiajing", "Yasuhito", NA, NA, NA),
    Contact_Lastname = c(NA, NA, "Imai", NA, NA, NA),
    Contact_Affiliation = c(NA, "Shanghai Fourth People's Hospital", "Mie University Hospital", "Selecteer", NA, NA),
    Contact_Email = c("rachael.taylor@otago.ac.nz", "chengjiajing1963@163.com", "imaiya@med.mie-u.ac.jp", NA, NA, NA),
    Ethics_review_status = c("Approved", "Approved", "Approval", "Approved", NA, NA),
    Last_Refreshed_on = c("1 June 2026", "4 March 2024", "29 June 2026", "8 September 2025", NA, NA),
    ids = c("ACTRN12624000206527", "ChiCTR2400081437", "jRCTs041230161", "NL-OMON57607",
            "NL-OMON99999; NTR4321; NL4321", "ChiCTR2000099999")
  )
  dir.create(file.path(dir, "ictrp"))
  saveRDS(snap, file.path(dir, "ictrp", "ictrp.rds"))
  dir
}

test_that("ictrp_info", {
  expect_true(is.function(metacheck::ictrp_info))
  expect_no_error(helplist <- help(ictrp_info, metacheck))

  expect_error(ictrp_info(bad_arg))
  expect_error(ictrp_info(list(1)), "id must be")

  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.snapshot.dir = NULL)
  r <- ictrp_info(character(0))
  expect_equal(nrow(r), 0)
  expect_equal(names(r)[1:2], c("id", "url"))
  # no snapshot: every number gives the reason
  r <- ictrp_info(c("ACTRN12624000206527", "NCT01234567"))
  expect_equal(r$error, c("no WHO ICTRP snapshot (see ?ictrp_info)", "not a WHO ICTRP number"))

  expect_equal(metacheck:::.ictrp_key(c("ACTRN 12624000206527", "JPRN-UMIN000050952", "JPRN-jRCTs041230161",
                                        "KCT0001234", "NCT01234567", "")),
               c("ACTRN12624000206527", "UMIN000050952", "jRCTs041230161", "KCT0001234", NA, NA))
})

test_that("ICTRP's forms of date", {
  expect_equal(metacheck:::.ictrp_date(c("20240301", "2024-03-01", "2024/3/1", "01/03/2024", "01-03-2024",
                                         "March 1, 2024", "1 March 2024", "01/01/1900", "soon", NA)),
               c(rep("2024-03-01", 7), NA, NA, NA))
  # a date followed by a long note
  expect_equal(metacheck:::.ictrp_date(paste("2024-03-01", strrep("note ", 50))), "2024-03-01")
})

test_that("ictrp_info reads trials from the snapshot", {
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.snapshot.dir = ictrp_test_snapshot(withr::local_tempdir()))
  r <- ictrp_info(c("ACTRN12624000206527", "jRCTs041230161", "NL-OMON57607", "NTR4321",
                    "ChiCTR2000099999", "ChiCTR2400081437", "ACTRN12699999999999", "nonsense"))
  expect_equal(r$error, c(rep(NA, 6), "not found on WHO ICTRP", "not a WHO ICTRP number"))
  expect_equal(r$id[1:4], c("ACTRN12624000206527", "jRCTs041230161", "NL-OMON57607", "NTR4321"))
  expect_equal(r$ictrp_id[2], "JPRN-jRCTs041230161")
  # the old NTR number finds its NL-OMON record
  expect_equal(r$ictrp_id[4], "NL-OMON99999")
  # the record on the registry's own site, or the ICTRP portal's page
  expect_equal(r$url[1], "https://anzctr.org.au/ACTRN12624000206527.aspx")
  expect_equal(r$url[4], "https://trialsearch.who.int/Trial2.aspx?TrialID=NTR4321")
  expect_true(is.na(r$url[8]))
  expect_equal(r$source_register[1:3], c("ANZCTR", "JPRN", "NL-OMON"))
  expect_equal(r$date_registered[1:4], c("2024-03-01", "2024-03-01", "2024-03-01", "2015-06-15"))
  expect_equal(r$date_start[c(1, 4)], c("2024-03-09", "2015-03-01"))
  expect_equal(r$registered_prospectively[1:4], c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(r$days_registered_after_start[4], 106L)
  # no date of registration (1990-01-01): WHO's own judgement
  expect_true(is.na(r$date_registered[5]))
  expect_false(r$registered_prospectively[5])
  expect_equal(r$prospective_who[5], "No")
  expect_equal(r$sample_size[c(1, 4, 6)], c(72L, 1500L, 50L))
  expect_equal(r$contact[1:3], c("Rachael Taylor, rachael.taylor@otago.ac.nz",
                                 "Yasuhito Imai, Mie University Hospital, imaiya@med.mie-u.ac.jp",
                                 NA))
  # HTML as text
  expect_equal(r$primary_outcomes[3], "Muscle strain:\no Before PFMT\no After PFMT")
  expect_equal(as.character(r$date_processed[1]), "2026-12-17 05:01:48")
  expect_true(all(c("secondary_ids", "ethics_approval", "date_last_update") %in% names(r)))
  # a date, as in the other registries
  expect_equal(r$date_last_update[1:4], c("2026-06-01", "2026-06-29", "2025-09-08", NA))

  # a table of registration_ids(): the rows of registries read through ICTRP
  tbl <- data.frame(paper_id = c("a", "a", "b"), id = c("ACTRN12624000206527", "NCT01234567", "NTR4321"),
                    registry = c("anzctr", "ctgov", "ntr"), read_via = c("ictrp", "ctgov", "ictrp"))
  r <- ictrp_info(tbl)
  expect_equal(r$paper_id, c("a", "b"))
  expect_equal(r$registry, c("anzctr", "ntr"))
  expect_equal(r$error, c(NA_character_, NA_character_))

  # the report
  r$paper_id <- c("a", "b")
  report <- metacheck:::.prereg_ictrp_report(r, list = TRUE)
  expect_match(report[1], "registrations were read from the WHO International Clinical Trials Registry Platform (ICTRP) (data processed by WHO ICTRP on 2026-12-17)", fixed = TRUE)
  # the sample size as written: 50 per arm, not 50 (#889)
  r <- ictrp_info("ChiCTR2400081437")
  expect_equal(r$sample_size, 50L)
  expect_match(paste(unlist(metacheck:::.prereg_ictrp_report(r)), collapse = "\n"), "Control:50;Probiotics:50;", fixed = TRUE)
  # long outcomes are shown from their start, also when the sample size, now
  # text, is named further on: a long cell is cut around the text of another
  # cell of its row
  r$sample_size_text <- "200"
  r$primary_outcomes <- paste0("Data extraction. ", strrep("Interviews with reviewers. ", 20), "The 200 participants.")
  report <- paste(unlist(metacheck:::.prereg_ictrp_report(r)), collapse = "\n")
  expect_match(report, "Data extraction. Interviews", fixed = TRUE)
})

test_that("prereg_check reads the study's ICTRP registration from the snapshot", {
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.snapshot.dir = ictrp_test_snapshot(withr::local_tempdir()))
  p <- test_paper("The trial was registered in the Japan Registry of Clinical Trials (jRCTs041230161) before the first participant was enrolled.")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registered_after_start, 0)
  expect_equal(mo$registration_info$title, "Pilot trial of Codonopsis lanceolata")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "registration was read from the WHO International Clinical Trials Registry Platform", fixed = TRUE)
  expect_no_match(report, "cannot read yet", fixed = TRUE)
})

# A folder laid out as the online snapshots: a PACTR trial and a Dutch trial
# in folders of their own, and a crosswalk of NTR numbers (one to the Dutch
# trial, one to a ClinicalTrials.gov study, which ictrp_info() leaves out)
ictrp_online_snapshot <- function(dir) {
  for (r in c("pactr", "omon", "crosswalk"))
    dir.create(file.path(dir, "registries", r), recursive = TRUE, showWarnings = FALSE)
  trial <- \(id, ictrp_id, registry, title, registered, start)
    data.frame(id = id, registry = registry, source = "ictrp", title = title,
               date_registered = registered, date_start = start,
               registered_prospectively = registered <= start,
               sample_size = 120L, ictrp_id = ictrp_id,
               registry_url = NA_character_, source_register = toupper(registry),
               prospective_who = "Yes", date_processed = "2026-12-17 05:01:48",
               snapshot_date = "2026-12-17")
  arrow::write_parquet(trial("PACTR202510891836729", "PACTR202510891836729", "pactr",
                             "An online African trial", "2025-10-01", "2025-11-01"),
                       file.path(dir, "registries", "pactr", "PACTR2025.parquet"))
  arrow::write_parquet(trial("NL-OMON99999", "NL-OMON99999", "omon",
                             "An online Dutch trial", "2015-06-15", "2015-03-01"),
                       file.path(dir, "registries", "omon", "NL-OMON.parquet"))
  arrow::write_parquet(data.frame(key = c("NTR4321", "NTR5555"), key_registry = "ntr",
                                  registry = c("omon", "ctgov"), id = c("NL-OMON99999", "NCT01234567")),
                       file.path(dir, "registries", "crosswalk", "ntr.parquet"))
  manifest <- list(registries = list(
    pactr = list(prefix_length = 9, files = list(list(path = "registries/pactr/PACTR2025.parquet"))),
    omon = list(prefix_length = 7, files = list(list(path = "registries/omon/NL-OMON.parquet")))),
    crosswalk = list(list(path = "registries/crosswalk/ntr.parquet")))
  jsonlite::write_json(manifest, file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  dir
}

test_that("ictrp_info reads trials from the online snapshots", {
  skip_if_not_installed("arrow")
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())
  withr::local_options(metacheck.snapshot.dir = NULL,
                       metacheck.snapshot.url = ictrp_online_snapshot(withr::local_tempdir()))
  read <- character(0)
  file <- metacheck:::.prereg_snapshot_file
  local_mocked_bindings(
    .prereg_snapshot_file = function(base, rel, ...) { read <<- c(read, rel); file(base, rel, ...) },
    .package = "metacheck")

  r <- ictrp_info(c("PACTR202510891836729", "NTR4321", "NTR5555", "PACTR202599999999999", "ACTRN12624000206527"))
  expect_equal(r$error, c(NA, NA, rep("not found on WHO ICTRP", 3)))
  expect_equal(r$title[1:2], c("An online African trial", "An online Dutch trial"))
  # the number as asked for; the trial's own number in ictrp_id
  expect_equal(r$id[2], "NTR4321")
  expect_equal(r$ictrp_id[2], "NL-OMON99999")
  expect_equal(r$registered_prospectively[1:2], c(TRUE, FALSE))
  # the types of ictrp_info()'s own rows
  expect_type(r$sample_size, "integer")
  expect_equal(r$sample_size[1], 120L)
  expect_equal(r$url[1], "https://trialsearch.who.int/Trial2.aspx?TrialID=PACTR202510891836729")
  # each file once: the manifest, the two trials' files, the crosswalk
  expect_equal(sort(unique(read)), sort(c("registries/manifest.json", "registries/pactr/PACTR2025.parquet",
                                          "registries/crosswalk/ntr.parquet", "registries/omon/NL-OMON.parquet")))
  expect_equal(anyDuplicated(read), 0L)

  # the report of a paper's registration read from the online snapshot
  paper <- test_paper("The trial was registered with the Pan African Clinical Trials Registry (PACTR202510891836729).")
  mo <- module_run(paper, "prereg_check")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "read from the WHO International Clinical Trials Registry Platform", fixed = TRUE)
  expect_match(report, "data processed by WHO ICTRP on 2026-12-17", fixed = TRUE)
  expect_equal(mo$summary_table$registered_after_start, 0L)

  # a local snapshot goes first
  withr::local_options(metacheck.snapshot.dir = ictrp_test_snapshot(withr::local_tempdir()))
  metacheck:::.prereg_session_clear()
  expect_equal(ictrp_info("PACTR202510891836729")$error, "not found on WHO ICTRP")

  # the online snapshots turned off, and no local one: the reason
  withr::local_options(metacheck.snapshot.dir = NULL, metacheck.snapshot.url = FALSE)
  metacheck:::.prereg_session_clear()
  expect_equal(ictrp_info("PACTR202510891836729")$error, "no WHO ICTRP snapshot (see ?ictrp_info)")
})

test_that("a trial whose online file cannot be read is not called not found", {
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())
  withr::local_options(metacheck.snapshot.dir = NULL)
  file <- \(r, f) list(prefix_length = 9, files = list(list(path = f)))
  local_mocked_bindings(
    .prereg_snapshot_manifest = function() list(registries = list(
      pactr = file("pactr", "registries/pactr/PACTR2025.parquet"),
      umin = file("umin", "registries/umin/UMIN00001.parquet"))),
    # PACTR's file does not come; UMIN's comes
    .prereg_snapshot_part = function(rel, key = identity, file_columns = NULL) {
      if (grepl("umin", rel)) data.frame(id = "UMIN000012345", key = "UMIN000012345", title = "A trial",
                                         date_last_update = "7 September 2026")
    },
    # an old Dutch number stands in PACTR's file
    .prereg_snapshot_crosswalk = function(registry) if (registry == "ntr")
      data.frame(key = "NTR4321", registry = "pactr", id = "PACTR202510891836729"),
    .package = "metacheck")
  r <- ictrp_info(c("PACTR202510891836729", "UMIN000012345", "UMIN000019999", "PACTR202699999999999", "NTR4321"))
  expect_equal(r$error, c("the WHO ICTRP snapshot could not be read", NA, "not found on WHO ICTRP", "not found on WHO ICTRP",
                          "the WHO ICTRP snapshot could not be read"))
  expect_equal(r$date_last_update[2], "2026-09-07")
})

test_that("a trial is not called not found when the crosswalk cannot be read", {
  metacheck:::.prereg_session_clear()
  withr::defer(metacheck:::.prereg_session_clear())
  withr::local_options(metacheck.snapshot.dir = NULL)
  # the manifest names a crosswalk of NTR numbers, which does not come, and
  # none of UMIN numbers
  local_mocked_bindings(
    .prereg_snapshot_manifest = function() list(registries = list(), crosswalk = list(
      list(path = "registries/crosswalk/ntr.parquet"))),
    .prereg_snapshot_part = function(...) NULL,
    .package = "metacheck")
  r <- ictrp_info(c("NTR1000", "UMIN000019999"))
  expect_equal(r$error, c("the WHO ICTRP snapshot could not be read", "not found on WHO ICTRP"))
})

test_that("ictrp_info reads trials from a snapshot in Parquet", {
  skip_if_not_installed("arrow")
  dir <- ictrp_test_snapshot(withr::local_tempdir())
  withr::local_options(metacheck.snapshot.dir = dir, metacheck.snapshot.url = FALSE)
  ids <- c("ACTRN12624000206527", "jRCTs041230161", "NL-OMON57607", "NTR4321",
           "ChiCTR2000099999", "ChiCTR2400081437", "ACTRN12699999999999", "nonsense")
  metacheck:::.prereg_session_clear()
  from_rds <- ictrp_info(ids)
  snap <- readRDS(file.path(dir, "ictrp", "ictrp.rds"))
  arrow::write_parquet(snap[order(snap$TrialID, method = "radix"), ], file.path(dir, "ictrp", "ictrp.parquet"))
  unlink(file.path(dir, "ictrp", "ictrp.rds"))
  metacheck:::.prereg_session_clear()
  from_parquet <- ictrp_info(ids)
  expect_equal(from_parquet, from_rds)
  expect_equal(from_parquet$ictrp_id[4], "NL-OMON99999")
})
