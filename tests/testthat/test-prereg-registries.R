test_that("registration_ids", {
  expect_true(is.function(metacheck::registration_ids))
  expect_no_error(helplist <- help(registration_ids, metacheck))

  expect_error(registration_ids(bad_arg))
  expect_error(registration_ids("NCT01234567"), "paper must be")

  # nothing found: the columns, no rows
  r <- registration_ids(test_paper("We ran a study."))
  expect_equal(nrow(r), 0)
  expect_equal(names(r), c("paper_id", "id", "registry", "registry_name", "url",
                           "read_via", "field", "role", "source", "text_id", "text"))
})

test_that("the registry table: every example is found as itself", {
  reg <- metacheck:::.prereg_registries()
  expect_true(nrow(reg) >= 30)
  expect_false(anyDuplicated(reg$registry) > 0)
  # an example in a sentence that names its registry, so a number that needs
  # a context word is found too
  for (i in which(reg$kind == "number")) {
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

test_that("a ReBEC number written in capitals is found (#662)", {
  r <- registration_ids(test_paper("Registered in the Brazilian Clinical Trials Registry (ReBEC RBR-2GH23P)."))
  expect_equal(r$id, "RBR-2gh23p")
  expect_equal(r$url, "https://ensaiosclinicos.gov.br/rg/RBR-2gh23p")
  expect_equal(metacheck:::.ictrp_key("RBR-2GH23P"), "RBR-2gh23p")
  # six digits before the first letter: the whole number, not the digits only
  expect_equal(registration_ids(test_paper("Registered in ReBEC (RBR-553495P)."))$id, "RBR-553495p")
  expect_equal(nrow(registration_ids(test_paper("The RBR-PROTEIN was expressed."))), 0)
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

test_that("a link to a record by the registry's own record number", {
  txt <- c("Chinese Clinical Trial Registry, http://www.chictr.org.cn/showproj.aspx?proj=40996.",
           "We registered the protocol in PROSPERO (https://www.crd.york.ac.uk/PROSPERO/display_record.php?RecordID=88609).",
           "Registered at ANZCTR (http://www.anzctr.org.au/TrialSearch.aspx?searchTxt=12618000609257&isBasic=True).",
           "Australian New Zealand Clinical Trials Registry https://anzctr.org.au/Trial/Registration/TrialReview.aspx?ACTRN=12610000338066",
           "ANZCTR: https://www.anzctr.org.au/Trial/Registration/TrialReview.aspx?id=336603.",
           "AEA RCT Registry: AEARCTR-0001234.")
  url <- "https://www.socialscienceregistry.org/trials/1234"
  r <- registration_ids(test_paper(txt, url))
  expect_equal(r$id, c("ChiCTR record 40996", "PROSPERO record 88609", "ACTRN12618000609257",
                       "ACTRN12610000338066", "ANZCTR record 336603", "AEARCTR-0001234"))
  expect_equal(r$registry, c("chictr", "prospero", "anzctr", "anzctr", "anzctr", "aea"))
  # the address of a record link is the link itself, as the paper gives it
  expect_equal(r$url[1], "http://www.chictr.org.cn/showproj.aspx?proj=40996")
  expect_equal(r$url[2], "https://www.crd.york.ac.uk/PROSPERO/display_record.php?RecordID=88609")
  expect_equal(registration_ids(test_paper("See chictr.org.cn/showproj.aspx?proj=1"))$url,
               "https://chictr.org.cn/showproj.aspx?proj=1")
  expect_equal(r$url[3], "https://www.anzctr.org.au/Trial/Registration/TrialReview.aspx?ACTRN=12618000609257")
  # the AEA link is the number given in the text, so listed once
  expect_equal(sum(r$id == "AEARCTR-0001234"), 1)
  # and the host in capitals
  expect_equal(registration_ids(test_paper("See HTTP://WWW.CHICTR.ORG.CN/showproj.aspx?proj=12866"))$id,
               "ChiCTR record 12866")
})

test_that("a list of papers: each number with its paper", {
  ps <- paperlist(test_paper("We ran a study."),
                  test_paper("Registered at NCT01234567 and DRKS00012345."),
                  test_paper("Registered at NCT01234567."))
  r <- registration_ids(ps)
  expect_equal(r$id, c("NCT01234567", "DRKS00012345", "NCT01234567"))
  expect_equal(r$paper_id, names(ps)[c(2, 2, 3)])
})

test_that("the paper's own registration or a trial it mentions", {
  role <- function(s) registration_ids(test_paper(s))$role
  for (s in c("The trial was registered with ClinicalTrials.gov (NCT01234567).",
              "ClinicalTrials.gov, number NCT01234567.",
              "NCT01234567, ClinicalTrials.gov.",
              "Trial registration: ISRCTN12345678",
              "The review protocol was registered in PROSPERO (CRD42020123456).",
              "We conducted a 2-centre, parallel arm randomised clinical trial in Melbourne (ACTRN12618000123456).",
              "In this trial (NCT01234567), adults were randomised to two arms.",
              "https://clinicaltrials.gov/ct2/show/NCT01234567.")) {
    expect_equal(role(s), "registration", info = s)
  }
  for (s in c("A previous phase II trial (NCT01234567) found a large effect.",
              "Several phase 1 trials are ongoing (NCT03008122, NCT02952833).",
              "KEYNOTE-671 (NCT03425643) showed a 42% reduction in risk.")) {
    expect_true(all(role(s) == "mentioned"), info = s)
  }
  # a number that is mentioned once and called the registration elsewhere is
  # the registration
  r <- registration_ids(test_paper(c("The design followed our pilot (NCT01234567) closely.",
                                     "Trial registration: ClinicalTrials.gov NCT01234567.")))
  expect_equal(r$role, "registration")
  # in a section on registration
  p <- test_paper("ClinicalTrials.gov NCT01234567 (first posted 2020-01-01; recruitment began in May 2020 in 12 hospitals).")
  p$text$section_id <- 1L
  p$section$header <- "Trial registration"
  expect_equal(registration_ids(p)$role, "registration")
})

test_that("a registry's answer that is not a record is 'not found' only when it says so (#541)", {
  answer <- \(body, type) function(req) httr2::response(200, url = req$url, headers = paste("Content-Type:", type), body = charToRaw(body))
  fetched <- \(answer) httr2::with_mocked_responses(answer, c(
    .drks_fetch("DRKS00023505"), .aea_fetch("AEARCTR-0001234"), .ctis_fetch("2023-507164-39-00"),
    .prospero_fetch("CRD42018089581"), .inplasy_fetch("INPLASY202050001")))
  # a page in place of the record, such as a check of the browser
  expect_equal(fetched(answer("<html><body>Checking your browser</body></html>", "text/html")), c(
    "DRKS's answer could not be read", "the AEA RCT Registry's answer could not be read",
    "CTIS's answer could not be read", "PROSPERO's answer could not be read",
    "INPLASY's page gives no protocol"))
  # what each registry answers for a number it does not have
  gone <- \(answer, fetch, id) httr2::with_mocked_responses(answer, fetch(id))
  expect_equal(gone(answer('<p>No study data for the given DRKS ID "DRKS00000000" found.</p>', "text/html"),
                    .drks_fetch, "DRKS00000000"), "not found on DRKS")
  expect_equal(gone(answer("<p>Trial not found.</p>", "text/html"), .aea_fetch, "AEARCTR-9999999"),
               "not found on the AEA RCT Registry")
  expect_equal(gone(answer("{}", "application/json"), .ctis_fetch, "2023-599999-99-00"), "not found on CTIS")
  expect_equal(gone(answer('{"record": {}, "json": []}', "application/json"), .prospero_fetch, "CRD420251000000"),
               "not found on PROSPERO")
  # an answer without the record or the list of records does not say so
  later <- answer('{"message": "Try again later"}', "application/json")
  expect_equal(gone(later, .prospero_fetch, "CRD42018089581"), "PROSPERO's answer could not be read")
  expect_equal(gone(later, .ctis_fetch, "2023-507164-39-00"), "CTIS's answer could not be read")
  expect_equal(gone(later, .ctgov_fetch, "NCT01234567"), "ClinicalTrials.gov's answer could not be read")
  expect_equal(gone(later, .asr_fetch, "10.17590/asr.0000274"), "DataCite's answer could not be read")
  # nor does one that is only a text
  busy <- answer('"Too many requests"', "application/json")
  expect_equal(gone(busy, .prospero_fetch, "CRD42018089581"), "PROSPERO's answer could not be read")
  expect_equal(gone(busy, .ctis_fetch, "2023-507164-39-00"), "CTIS's answer could not be read")
  expect_equal(gone(busy, .ctgov_fetch, "NCT01234567"), "ClinicalTrials.gov's answer could not be read")
  expect_equal(gone(busy, .asr_fetch, "10.17590/asr.0000274"), "DataCite's answer could not be read")
  expect_equal(gone(busy, \(id) .pcte_fetch(), ""), "PreclinicalTrials.eu's answer could not be read")
  page <- answer("<html><body>Maintenance</body></html>", "text/html")
  expect_equal(gone(page, .isrctn_fetch, "17573805"), "ISRCTN's answer could not be read")
  expect_equal(gone(page, .euctr_fetch, "2015-001314-10"), "the EU Clinical Trials Register's answer could not be read")
  # nor an empty one
  expect_equal(gone(\(req) httr2::response(200), .euctr_fetch, "2015-001314-10"),
               "the EU Clinical Trials Register's answer could not be read")
  # an empty list does: no record is given back, which the readers call "not found"
  expect_length(gone(answer('{"studies": []}', "application/json"), .ctgov_fetch, "NCT99999999"), 0)
  expect_length(gone(answer('{"data": []}', "application/json"), .asr_fetch, "10.17590/asr.0000999"), 0)
  expect_length(gone(answer('<allTrials totalCount="0" xmlns="http://www.67bricks.com/isrctn"/>', "application/xml"),
                     .isrctn_fetch, "17573805"), 0)
})
