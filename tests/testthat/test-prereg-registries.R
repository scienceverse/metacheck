test_that("registration_ids", {
  expect_true(is.function(metacheck::registration_ids))
  expect_no_error(helplist <- help(registration_ids, metacheck))

  expect_error(registration_ids(bad_arg))
  expect_error(registration_ids("NCT01234567"), "paper must be")

  # nothing found: the columns, no rows
  r <- registration_ids(test_paper("We ran a study."))
  expect_equal(nrow(r), 0)
  expect_equal(names(r), c("paper_id", "id", "registry", "registry_name", "url",
                           "read_via", "field", "source", "text_id", "text"))
})

test_that("the registry table: every example is found as itself", {
  reg <- metacheck:::.prereg_registries()
  expect_true(nrow(reg) >= 30)
  expect_false(anyDuplicated(reg$registry) > 0)
  # an example in a sentence that names its registry, so a number that needs
  # a context word is found too
  for (i in seq_len(nrow(reg))) {
    s <- sprintf("Registered in the %s (EudraCT, EGAP, Netherlands Trial Register, Peru): %s.",
                 reg$name[i], reg$example[i])
    r <- registration_ids(test_paper(s))
    expect_true(reg$example[i] %in% r$id, info = reg$registry[i])
    expect_equal(r$registry[r$id == reg$example[i]][1], reg$registry[i], info = reg$registry[i])
  }
})

test_that("numbers in the text and in links, in their usual form", {
  txt <- c(
    "The trial was registered at ClinicalTrials.gov (NCT 01234567) and ISRCTN-12345678.",
    "EudraCT number 2004-001234-12; the CTIS number was 2023-501234-12-00.",
    "Registered with ANZCTR (ACTRN12618000123456) and ChiCTR-TRC-12002399.",
    "The review was registered in PROSPERO (CRD42020123456).",
    "The trial was registered at ClinicalTrials.gov (NCT01234567) again."
  )
  url <- c("https://clinicaltrials.gov/study/NCT07654321",
           "https://trialsearch.who.int/Trial2.aspx?TrialID=JPRN-UMIN000012345")
  r <- registration_ids(test_paper(txt, url))
  expect_equal(r$id, c("NCT01234567", "ISRCTN12345678", "2004-001234-12", "2023-501234-12-00",
                       "ACTRN12618000123456", "ChiCTR-TRC-12002399", "CRD42020123456",
                       "NCT07654321", "UMIN000012345"))
  expect_equal(r$source, rep(c("text", "link"), c(7, 2)))
  # a number given twice is listed once, where it is first named
  expect_equal(r$text_id[r$id == "NCT01234567"], 1L)
  expect_equal(r$url[r$id == "NCT01234567"], "https://clinicaltrials.gov/study/NCT01234567")
  expect_equal(r$url[r$id == "ACTRN12618000123456"],
               "https://www.anzctr.org.au/Trial/Registration/TrialReview.aspx?ACTRN=12618000123456")
  expect_equal(r$url[r$id == "UMIN000012345"],
               "https://trialsearch.who.int/Trial2.aspx?TrialID=JPRN-UMIN000012345")
  expect_equal(r$read_via[r$id == "NCT01234567"], "ctgov")
  expect_equal(r$field[r$id == "CRD42020123456"], "systematic review")
})

test_that("a number of a general form counts only with its registry named", {
  ids <- function(s) registration_ids(test_paper(s))$id
  expect_equal(ids("Patients were seen from 2004-001234-12 onwards, see NL7254 and 20150708AA."), character(0))
  expect_equal(ids("EudraCT 2004-001234-12"), "2004-001234-12")
  expect_equal(ids("Netherlands Trial Register NL7254"), "NL7254")
  expect_equal(ids("registered with EGAP (20150708AA)"), "20150708AA")
  # a number is a whole word
  expect_equal(ids("Sample XNCT01234567 and NCT012345678 and DRKS000123456."), character(0))
  # the AEA's address leaves out the leading zeros
  r <- registration_ids(test_paper("AEA RCT Registry AEARCTR-0001234"))
  expect_equal(r$url, "https://www.socialscienceregistry.org/trials/1234")
  # no address made from the number
  expect_true(is.na(registration_ids(test_paper("EUPAS12345"))$url))
})

test_that("a list of papers: each number with its paper", {
  ps <- paperlist(test_paper("We ran a study."),
                  test_paper("Registered at NCT01234567 and DRKS00012345."),
                  test_paper("Registered at NCT01234567."))
  r <- registration_ids(ps)
  expect_equal(r$id, c("NCT01234567", "DRKS00012345", "NCT01234567"))
  expect_equal(r$paper_id, names(ps)[c(2, 2, 3)])
})
