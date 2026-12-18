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
