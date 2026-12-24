test_that("multiple prereg", {
  # the recorded AsPredicted web page, not the API
  local_mocked_bindings(online = \(...) TRUE)
  withr::local_options(metacheck.researchbox.token = "")
  paper <- demopaper()
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 2)
  expect_equal(mo$table$template_name, c("OSF Preregistration", "AsPredicted"))
  expect_equal(mo$table$id, c("48ncu", "by8i8v"))
}, "mock")

test_that("oer", {
  guid <- "5xysn"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "Open-Ended Registration")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("prc", {
  guid <- "jez3g"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "Prereg Challenge")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("osf_pr_28", {
  guid <- "g59u6"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "OSF Preregistration")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("osf_pr_31", {
  guid <- "7qcxa"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "OSF Preregistration")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("osf_pre", {
  guid <- "dr42m"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "OSF-Standard Pre-Data Collection Registration")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("prap", {
  guid <- "7v28u"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "Preregistration Template from AsPredicted.org")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("rrbrandt", {
  guid <- "vzb48"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "Replication Recipe (Brandt et al., 2013): Pre-Registration")
  expect_equal(mo$table$id, guid)
}, "mock")

test_that("vant veer (prsp)", {
  guid <- "r5bme"
  text <- paste0("https://osf.io/", guid)
  paper <- test_paper(url = text)
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(
    mo$table$template_name,
    "Pre-Registration in Social Psychology (van 't Veer & Giner-Sorolla, 2016): Pre-Registration"
  )
  expect_equal(mo$table$id, guid)
}, "mock")

# The unified, schema-driven extractor reads each field's label from the
# registration's schema (display_text for blocks-format, question title for
# pages-format) and maps it onto canonical prereg_schema fields. These tests
# check that the mapped fields hold the expected content, across both formats.

test_that("blocks-format extraction maps to canonical fields", {
  # 9h2pj is a current OSF Preregistration (v4, blocks-format)
  paper <- test_paper(url = "https://osf.io/9h2pj")
  mo <- module_run(paper, "prereg_check")

  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$template_name, "OSF Preregistration")

  # research-core fields are recognised and populated
  expect_contains(
    names(mo$table),
    c("research_questions", "sample_size", "sample_size_text", "statistical_tests",
      "inference_criteria", "data_exclusion_criteria")
  )
  # the answer as written; no number, as the answer is not one (#889)
  expect_equal(mo$table$sample_size_text, "The total sample size will be 400.")
  expect_identical(mo$table$sample_size, NA_integer_)
}, "mock")

test_that("pages-format extraction maps to canonical fields", {
  # g59u6 is an older OSF Preregistration (pages-format, qN keys)
  paper <- test_paper(url = "https://osf.io/g59u6")
  mo <- module_run(paper, "prereg_check")

  # the same canonical field names are produced from the pages schema's titles
  expect_contains(
    names(mo$table),
    c("research_questions", "sample_size", "sample_size_text", "statistical_tests")
  )
  expect_true(nzchar(mo$table$sample_size_text))
  expect_type(mo$table$sample_size, "integer")
}, "mock")

test_that("AsPredicted-on-OSF extraction maps to canonical fields", {
  # 7v28u is an AsPredicted-on-OSF registration (pages, semantic word keys).
  # Its word-style keys (hypothesis, sample, ...) map onto canonical fields.
  paper <- test_paper(url = "https://osf.io/7v28u")
  mo <- module_run(paper, "prereg_check")

  expect_contains(
    names(mo$table),
    c("research_questions", "sample_size", "sample_size_text")
  )
  expect_true(nzchar(mo$table$sample_size_text))
  expect_type(mo$table$sample_size, "integer")
}, "mock")

test_that("multiple papers", {
  # the recorded AsPredicted web page, not the API
  local_mocked_bindings(online = \(...) TRUE)
  withr::local_options(metacheck.researchbox.token = "")
  guid1 <- "48ncu"
  text1 <- paste0("https://osf.io/", guid1)
  paper1 <- test_paper(url = text1)

  guid2 <- "by8i8v"
  text2 <- paste0("https://aspredicted.org/", guid2, ".pdf")
  paper2 <- test_paper(url = text2)

  paper <- paperlist(paper1, paper2)

  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 2)
  expect_setequal(mo$table$template_name,
                  c("OSF Preregistration", "AsPredicted"))
  expect_contains(names(mo$table), "paper_id")
  expect_setequal(mo$table$id, c(guid1, guid2))
  ids <- paper_id(paper)
  expect_setequal(mo$table$paper_id, ids)
  expect_setequal(mo$summary_table$paper_id, ids)
  expect_setequal(mo$summary_table$preregistration, c(1,1))
}, "mock")

test_that("inaccessible registration link is reported, not dropped silently", {
  # https://github.com/scienceverse/metacheck/issues/361
  # .osf_lookup() gives the type "inaccessible" for a validly-formed OSF id
  # that cannot be read (private, embargoed, withdrawn, deleted) -- mocked here
  # since a real private resource cannot be safely recorded as a fixture.
  #
  # Uses with_mocked_bindings() (explicit scope), not local_mocked_bindings():
  # this project's custom test_that() wrapper in helper.R does not restore
  # local_mocked_bindings()'s deferred cleanup correctly -- confirmed the
  # mock leaks into the NEXT test's real calls when tried that way (same
  # class of problem test-archive-osf.R's .osf_status_error test comment
  # already documents for req_perform()).
  guid <- "abcde"
  paper <- test_paper(url = paste0("https://osf.io/", guid))
  mo <- testthat::with_mocked_bindings(
    module_run(paper, "prereg_check"),
    .osf_lookup = function(guid) list(type = "inaccessible", info = NULL, registrations = list()),
    .package = "metacheck"
  )

  # not the "no registrations" branch -- this is a real, distinct finding
  expect_false(grepl("no registrations", mo$summary_text))
  expect_match(mo$summary_text, "could not be accessed")
  expect_true(any(grepl("private, embargoed, withdrawn or deleted", mo$report)))
  expect_true(any(grepl(guid, mo$report)))
})

test_that(".osf_lookup(): one request gives the type, the record and a project's registrations (#749)", {
  # a refusal and a failed request are told apart (#361, #541), and a failed
  # request is not kept for the session
  # the session cache is off in tests (setup.R); on here, to test it
  withr::local_options(metacheck.osf.delay = 0, metacheck.osf.cache = TRUE)
  osf_cache_clear()
  kinds <- testthat::with_mocked_bindings(
    c(.osf_lookup("abcde")$type, .osf_lookup("fghij")$type),
    .osf_get_one_page = function(url, simplify = TRUE) {
      metacheck:::.osf_error_result(if (grepl("abcde", url)) "forbidden" else "request_failed")
    },
    .package = "metacheck"
  )
  expect_equal(kinds, c("inaccessible", "unreachable"))
  expect_true(exists("abcde|", envir = metacheck:::.osf_lookup_cache))
  expect_false(exists("fghij|", envir = metacheck:::.osf_lookup_cache))
  osf_cache_clear()
  expect_false(exists("abcde|", envir = metacheck:::.osf_lookup_cache))

  # a project: its registrations come with the answer, each in the form a
  # request for that record alone gives
  record <- function(id, type, embeds = NULL) {
    list(id = id, type = type,
         attributes = list(title = "T", registration_supplement = "OSF Preregistration",
                           registration_responses = list(q1 = "a", q2 = list("b", "c"))),
         embeds = embeds)
  }
  asked <- character(0)
  out <- testthat::with_mocked_bindings(
    list(.osf_lookup("https://osf.io/proj1/"), .osf_lookup("proj1")),
    .osf_get_one_page = function(url, simplify = TRUE) {
      asked <<- c(asked, url)
      list(data = record("proj1", "nodes", list(registrations = list(
        data = list(record("reg01", "registrations")), links = list(meta = list(total = 1))))))
    },
    .package = "metacheck"
  )
  expect_equal(out[[1]]$type, "nodes")
  expect_equal(out[[1]]$registrations[[1]]$id, "reg01")
  expect_equal(out[[1]]$registrations[[1]]$attributes$registration_responses$q2, c("b", "c"))
  # asked once: the second call is answered from the session
  expect_length(asked, 1)
  expect_match(asked, "guids/proj1/?embed=registrations", fixed = TRUE)
  osf_cache_clear()

  # a file or a preprint has no registrations (the OSF answers 400): its
  # type is asked alone, and the link is not called unreachable
  refused <- metacheck:::.osf_error_result("request_failed")
  attr(refused, "osf_status") <- 400L
  out <- testthat::with_mocked_bindings(
    .osf_lookup("file1"),
    .osf_get_one_page = function(url, simplify = TRUE) refused,
    osf_type = function(guid) "files",
    .package = "metacheck"
  )
  expect_equal(out$type, "files")
  osf_cache_clear()
})

test_that("a link the OSF did not answer for is not called private (#541)", {
  # a failed request says nothing about the link: the type is "unreachable",
  # and the report says the link could not be checked
  guid <- "klmno"
  paper <- test_paper(url = paste0("https://osf.io/", guid))
  mo <- testthat::with_mocked_bindings(
    module_run(paper, "prereg_check"),
    .osf_lookup = function(guid) list(type = "unreachable", info = NULL, registrations = list()),
    .package = "metacheck"
  )
  expect_false(grepl("no registrations", mo$summary_text))
  # the type is the same when the OSF refused the request
  expect_match(mo$summary_text, "could not be checked, because the OSF did not answer or refused the request.",
               fixed = TRUE)
  expect_true(any(grepl("too many requests) or refused the request, so it could not be checked",
                        mo$report, fixed = TRUE)))
  expect_false(any(grepl("private, embargoed, withdrawn or deleted", mo$report)))
  expect_false(grepl("could not be accessed", mo$summary_text))
  expect_true(any(grepl(guid, mo$report)))
})

test_that("a project's registration is found, a project called registered is flagged, and what the article says is kept (#749, #324)", {
  # the OSF's answers, without a request
  reg <- function(id, template = "OSF Preregistration") {
    list(id = id, type = "registrations",
         attributes = list(title = paste("Registration", id), registration_supplement = template))
  }
  osf <- list(
    proj1 = list(type = "nodes", info = NULL, registrations = list(reg("reg01"))),
    proj2 = list(type = "nodes", info = NULL, registrations = list()),
    open1 = list(type = "registrations", info = reg("open1", "Open-Ended Registration"), registrations = list()),
    reg01 = list(type = "registrations", info = reg("reg01"), registrations = list()),
    reg02 = list(type = "registrations", info = reg("reg02"), registrations = list())
  )
  run <- function(...) testthat::with_mocked_bindings(
    module_run(test_paper(c(...)), "prereg_check"),
    .osf_lookup = function(guid) osf[[sub("[?/].*$", "", osf_check_id(guid))]],
    .package = "metacheck"
  )

  # 1. the article links the project; the registration made from it is read
  mo <- run("The review was registered with the Open Science Framework (https://osf.io/proj1/).")
  expect_equal(mo$summary_table$preregistration, 1)
  expect_equal(mo$table$id, "reg01")
  expect_equal(mo$table$via_project, "proj1")
  expect_equal(mo$table$paper_id, mo$summary_table$paper_id)
  expect_true(any(grepl("links the OSF project", mo$report, fixed = TRUE)))
  expect_equal(mo$traffic_light, "info")
  # the project and its registration both linked: counted once, as linked
  mo <- run("We preregistered the study (https://osf.io/reg01).", "Files are at https://osf.io/proj1.")
  expect_equal(nrow(mo$table), 1)
  expect_false(any(grepl("links the OSF project", mo$report, fixed = TRUE)))

  # 2. "registered", but the project has no registration: yellow
  mo <- run("The protocol was prospectively registered online on OSF (https://osf.io/proj2/).")
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$preregistration, 0)
  expect_equal(mo$summary_table$project_without_registration, 1)
  expect_true(any(grepl("is a project, not a registration", mo$report, fixed = TRUE)))
  # a project linked for data is not flagged, nor one the article says was
  # not registered
  mo <- run("All data are available at https://osf.io/proj2/.")
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$project_without_registration, 0)
  mo <- run("The review was not registered (see https://osf.io/proj2/ for the data).")
  expect_equal(mo$summary_table$project_without_registration, 0)

  # 3. what the article says
  mo <- run("This study was not preregistered.")
  expect_true(mo$summary_table$not_preregistered)
  expect_equal(mo$summary_table$not_preregistered_statement, "This study was not preregistered.")
  expect_true(any(grepl("seems to say that a study, or a part of one, was not preregistered", mo$report, fixed = TRUE)))
  expect_true(run("A review protocol was not pre-registered for this review.")$summary_table$not_preregistered)
  expect_true(run("The review protocol was not registered.")$summary_table$not_preregistered)
  expect_true(run("None of the experiments was preregistered.")$summary_table$not_preregistered)
  # a denial of something else in the sentence is none
  for (s in c("We preregistered the hypotheses.", "Participants were not registered at the clinic.",
              "We ran a study.",
              "The plan was preregistered, and there were no deviations from the preregistration.",
              "From our sample of 60 participants, none met the pre-registered exclusion criteria.",
              "These results were not confirmed by our preregistered analyses.")) {
    expect_false(run(s)$summary_table$not_preregistered, info = s)
  }
  # a part that was not preregistered, in a study that was
  expect_false(run("The study was preregistered.", "These analyses were not preregistered.")$summary_table$not_preregistered)
  # a Registered Report, by the article type or the title
  p <- test_paper("We ran a study.")
  p$info$article_type <- "Registered Report"
  expect_true(module_run(p, "prereg_check")$summary_table$registered_report)
  p$info$article_type <- "research-article"
  expect_false(module_run(p, "prereg_check")$summary_table$registered_report)
  p$info$title <- "Registered report: does X cause Y?"
  expect_true(module_run(p, "prereg_check")$summary_table$registered_report)

  # #324: an Open-Ended Registration counts only when the article says the
  # study was preregistered, or the sentence with the link says registered
  mo <- run("The design and analysis plans for the experiments were not preregistered.",
            "Data are at https://osf.io/open1.")
  expect_equal(mo$summary_table$preregistration, 0)
  expect_equal(mo$summary_table$open_ended_not_counted, 1)
  expect_false(mo$table$counted)
  expect_true(any(grepl("is an Open-Ended Registration", mo$report, fixed = TRUE)))
  expect_equal(run("The data are stored at https://osf.io/open1.")$summary_table$preregistration, 0)
  mo <- run("The hypotheses were preregistered at https://osf.io/open1.")
  expect_equal(mo$summary_table$preregistration, 1)
  expect_true(mo$table$counted)
  expect_equal(run("We preregistered the hypotheses.", "Materials: https://osf.io/open1.")$summary_table$preregistration, 1)
  # a dedicated template counts whatever the article says
  expect_equal(run("Files are at https://osf.io/reg02.")$summary_table$preregistration, 1)

  # a list of papers: one row each
  ps <- paperlist(test_paper("This study was not preregistered."),
                  test_paper("The protocol was registered on OSF (https://osf.io/proj1)."))
  mo <- testthat::with_mocked_bindings(
    module_run(ps, "prereg_check"),
    .osf_lookup = function(guid) osf[[sub("[?/].*$", "", osf_check_id(guid))]],
    .package = "metacheck"
  )
  expect_equal(mo$summary_table$preregistration, c(0, 1))
  expect_equal(mo$summary_table$not_preregistered, c(TRUE, FALSE))
})

test_that("what a link, a project and a registration count for", {
  reg <- function(id, ...) {
    list(id = id, type = "registrations",
         attributes = list(title = paste("Registration", id), registration_supplement = "OSF Preregistration", ...))
  }
  answer <- \(type, info = NULL, registrations = list()) list(type = type, info = info, registrations = registrations)
  osf <- list(
    proj1 = answer("nodes", registrations = list(reg("reg01"))),
    proj2 = answer("nodes"),
    reg01 = answer("registrations", reg("reg01")),
    gone1 = answer("registrations", reg("gone1", withdrawn = TRUE)),
    priv1 = answer("inaccessible"),
    "priv1?view_only=1e70" = answer("registrations", reg("priv1")),
    priv2 = answer("inaccessible"),
    "priv2?view_only=1e70" = answer("nodes")
  )
  local_mocked_bindings(
    .osf_lookup = function(guid) osf[[guid]],
    aspredicted_info = function(urls, ...) {
      data.frame(ap_url = unique(urls), title = "Study A", AP_hypotheses = "H1", error = NA_character_)
    },
    .ctgov_fetch = function(ids) list(),
    .package = "metacheck"
  )
  run <- function(...) module_run(test_paper(c(...)), "prereg_check")
  report <- function(mo) paste(unlist(mo$report), collapse = "\n")

  # 1. the project a sentence gives for the data, beside the registration, is
  # not called registered; the number may have been given before
  for (given in c("https://osf.io/reg01", "https://osf.io/priv1", "https://aspredicted.org/abc12.pdf",
                  "AsPredicted #45678", "ClinicalTrials.gov", "NCT01234567")) {
    mo <- run("We ran a trial (NCT01234567).",
              sprintf("The study was preregistered (%s), and the data are at https://osf.io/proj2.", given))
    expect_equal(mo$summary_table$project_without_registration, 0, info = given)
    expect_false(mo$traffic_light == "yellow", info = given)
  }
  # but one in a sentence of its own, or beside another project, is, also when
  # it was read with its view-only key and cannot be read without
  for (s in list(c("Study 1 was preregistered (https://osf.io/reg01).", "Study 2 was preregistered (https://osf.io/proj2)."),
                 "The studies were preregistered (https://osf.io/proj1 and https://osf.io/proj2).",
                 "The study was registered (UTN U1111-1234-5678) at https://osf.io/proj2.",
                 "As predicted, the preregistered effect was larger (https://osf.io/proj2).",
                 c("The study was preregistered (https://osf.io/priv2/?view_only=1e70).", "Files: https://osf.io/priv2."))) {
    mo <- run(s)
    expect_equal(mo$summary_table$project_without_registration, 1)
    expect_equal(mo$traffic_light, "yellow")
  }

  # 2. links work in the report, however the article writes them
  mo <- run("The protocol was registered on OSF (osf.io/proj2).")
  expect_match(report(mo), "href='https://osf.io/proj2'", fixed = TRUE)
  linked <- function(url) report(module_run(test_paper("We ran a study.", url = url), "prereg_check"))
  for (u in c("osf.io/proj1", "doi:10.17605/OSF.IO/PROJ1", "http://http://osf.io/proj1")) {
    expect_match(linked(u), "links the OSF project <a href='https://osf.io/proj1'", fixed = TRUE, info = u)
  }
  for (u in c("https://doi.org/10.17605/OSF.IO/PROJ1", "http://osf.io/proj1")) {
    expect_match(linked(u), paste0("links the OSF project <a href='", u, "'"), fixed = TRUE)
  }
  expect_match(linked("aspredicted.org/abc12.pdf"), "href='https://aspredicted.org/abc12.pdf'", fixed = TRUE)

  # 3. a registration read with its view-only key is not also inaccessible
  mo <- run("We preregistered the study (https://osf.io/priv1/?view_only=1e70).", "See osf.io/priv1.")
  expect_equal(mo$summary_text, "We found 1 preregistration.")
  mo <- run("We preregistered the study (https://osf.io/priv1).")
  expect_match(mo$summary_text, "1 OSF link could not be accessed", fixed = TRUE)

  # 4. a withdrawn registration is named as withdrawn, without the advice to
  # check its full text
  mo <- run("We preregistered the study (https://osf.io/gone1).")
  expect_equal(mo$summary_table$preregistration, 1)
  expect_match(report(mo), "</a> was withdrawn: the OSF no longer shows the answers", fixed = TRUE)
  expect_no_match(report(mo), "manually checking the full preregistration", fixed = TRUE)
  mo <- run("We preregistered the studies (https://osf.io/gone1 and https://osf.io/reg01).")
  expect_match(report(mo), "manually checking the full preregistration", fixed = TRUE)
  expect_no_match(report(run("Preregistered: https://osf.io/reg01.")), "withdrawn", fixed = TRUE)

  # 5. in a list, a paper that links the project counts its registration also
  # when another paper links the registration itself
  mo <- module_run(paperlist(test_paper("Preregistered: https://osf.io/reg01."),
                             test_paper("Preregistered: https://osf.io/proj1."),
                             test_paper("Preregistered: https://osf.io/reg01, see https://osf.io/proj1.")), "prereg_check")
  expect_equal(mo$summary_table$preregistration, c(1, 1, 1))
  expect_equal(mo$table$via_project[match(mo$summary_table$paper_id, mo$table$paper_id)], c(NA, "proj1", NA))

  # 6. one AsPredicted preregistration given with http:// and https:// is one
  ap <- c("http://aspredicted.org/abc12.pdf", "https://aspredicted.org/abc12.pdf")
  for (urls in list(ap, sub("//", "//www.", ap[1]), c(ap[2], sub("//", "//www.", ap[2])))) {
    mo <- module_run(test_paper(url = urls), "prereg_check")
    expect_equal(mo$summary_table$preregistration, 1)
    expect_equal(mo$table$id, "abc12")
  }
  expect_no_warning(mo <- module_run(paperlist(test_paper(url = ap[1]), test_paper(url = ap[2])), "prereg_check"))
  expect_equal(mo$summary_table$preregistration, c(1, 1))
})

test_that("a WHO Universal Trial Number is not a registration", {
  mo <- module_run(test_paper("The Universal Trial Number (UTN) is U1111-1234-5678."), "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 0)
  expect_equal(mo$summary_text, "No preregistration links were found.")
  local_mocked_bindings(.ctgov_fetch = function(ids) list(), .package = "metacheck")
  mo <- module_run(test_paper("The trial was registered (NCT01234567; UTN U1111-1234-5678)."), "prereg_check")
  expect_equal(mo$summary_table$registration_ids, "NCT01234567")
})

test_that("osf_type() tells a failed request from a refusal (#541)", {
  types <- testthat::with_mocked_bindings(
    c(osf_type("abcde"), osf_type("fghij")),
    osf_get_all_pages = function(url, page_end = Inf) {
      metacheck:::.osf_error_result(if (grepl("abcde", url)) "request_failed" else "not_found")
    },
    .package = "metacheck"
  )
  expect_equal(types, c("unreachable", "inaccessible"))
})

test_that("combine >10 OSF registrations", {
  # https://github.com/scienceverse/metacheck/issues/262

  # with >10 reg, osf_get_all_pages will paginate
  # and the different reg forms often return incompatible DFs
  reg_urls <- c("https://osf.io/bdvxs",
               "https://osf.io/wrh4x",
               "https://osf.io/trwb4",
               "https://osf.io/z2bsa",
               "https://osf.io/jez3g",
               "https://osf.io/9bg3z",
               "https://osf.io/7qcxa",
               "https://osf.io/a6y7r",
               "https://osf.io/4v3sg",
               "https://osf.io/hwu9x",
               "https://osf.io/yab8q")
  # four of them are Open-Ended Registrations, which count only when the
  # article says the study was preregistered (#324)
  paper <- test_paper("All studies were preregistered.", url = reg_urls)
  mo <- module_run(paper, "prereg_check")

  expect_equal(mo$summary_table$preregistration, 11)
  expect_equal(nrow(mo$table), 11)
  expect_contains(names(mo$table), "paper_id")
}, "mock")

test_that("AsPredicted preregistrations: one row each, AsPredicted-only papers, OSF-only offline (U109)", {
  # an AsPredicted-only paper stopped on osf_type(character(0)); several
  # AsPredicted preregistrations were pasted into one row with paper_id NA;
  # aspredicted_info() was called without AsPredicted links
  llm_use(FALSE)
  p1 <- test_paper(url = "https://aspredicted.org/abc123.pdf")
  p1$paper_id <- p1$info$paper_id <- "paper1"
  p2 <- test_paper(url = "https://aspredicted.org/xyz789.pdf")
  p2$paper_id <- p2$info$paper_id <- "paper2"
  called <- 0
  local_mocked_bindings(
    aspredicted_info = function(urls, ...) {
      called <<- called + 1
      data.frame(ap_url = gsub("^(https://)?", "https://", urls),
                 AP_title = c("Study A", "Study B")[seq_along(urls)],
                 AP_created = "2020-01-01", AP_data = NA, AP_hypotheses = "H1",
                 AP_key_dv = "DV", AP_conditions = "C", AP_analyses = "t-test",
                 AP_outliers = NA, AP_sample_size = c("100", "200")[seq_along(urls)],
                 AP_anything_else = NA)
    },
    osf_type = function(ids, ...) rep("nodes", length(ids))
  )
  mo <- suppressMessages(module_run(p1, "prereg_check"))
  expect_equal(mo$table$title, "Study A")

  mo <- suppressMessages(module_run(paperlist(p1, p2), "prereg_check"))
  expect_equal(mo$table$paper_id, c("paper1", "paper2"))
  # a whole number as a number, the answer as written beside it (#889)
  expect_identical(mo$table$sample_size, c(100L, 200L))
  expect_equal(mo$table$sample_size_text, c("100", "200"))
  expect_true(all(is.na(mo$table$existing_data_explanation)))   # not "NA"
  expect_equal(mo$summary_table$preregistration, c(1, 1))

  called <- 0
  mo <- suppressMessages(module_run(test_paper(url = "https://osf.io/abcde"), "prereg_check"))
  expect_equal(called, 0)
})

test_that("a registration is joined to its paper by OSF id, and counted once (U110)", {
  # an http:// or upper-case link matched no paper, and a link given twice
  # counted the registration twice
  paper <- test_paper(url = c("https://osf.io/r5bme", "https://osf.io/r5bme",
                              "http://OSF.IO/r5bme/"))
  mo <- module_run(paper, "prereg_check")
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$table$paper_id, paper$paper_id)
  expect_equal(mo$summary_table$preregistration, 1)
}, "mock")

test_that("prsp reads response keys exactly, and a U+FFFE label does not stop the module (U111)", {
  # `$` on the list matched partially ("84-5" returned "84-56"), and
  # tolower() stopped on U+FFFE
  env <- asNamespace("metacheck")
  info <- list(id = "abcde", attributes = list(
    registration_responses = list(`84-56` = "an answer to another question")))
  expect_false(grepl("another question", env$prsp(info)$research_questions))
  expect_equal(env$osf_label_to_field("Study Design\ufffe"),
               env$osf_label_to_field("Study Design"))
})

test_that("an AsPredicted link that could not be read is named with its reason, not counted", {
  # it was a row with every field empty, counted as a preregistration found
  llm_use(FALSE)
  local_mocked_bindings(
    aspredicted_info = function(urls, ...) {
      rows <- lapply(urls, \(u) if (grepl("abc12", u)) {
        # the title in `title`, as aspredicted_info() gives it now (A1-19b)
        data.frame(ap_url = u, title = "Study A", AP_created = "2017/08/18 06:55 (PT)",
                   AP_registered = "2017-08-18", AP_analyses = "ANOVA", AP_outliers = NA,
                   AP_secondary = "Exploratory: domains", AP_sample_size = "35",
                   error = NA_character_)
      } else {
        data.frame(ap_url = u, error = "Not Found")
      })
      dplyr::bind_rows(rows)
    },
    osf_type = function(ids, ...) rep("nodes", length(ids))
  )
  urls <- c("https://aspredicted.org/abc12.pdf", "https://aspredicted.org/zzz99.pdf")
  mo <- suppressMessages(module_run(test_paper(url = urls), "prereg_check"))
  expect_equal(nrow(mo$table), 1)
  expect_equal(mo$summary_table$preregistration, 1)
  expect_match(mo$summary_text, "1 AsPredicted link could not be read")
  expect_true(any(grepl("zzz99.pdf (Not Found)", mo$report, fixed = TRUE)))
  # version 1.05 of AsPredicted's questions asks about secondary analyses
  # where version 2.00 asks about outliers
  expect_equal(mo$table$exploratory_analyses, "Exploratory: domains")
  expect_equal(mo$table$title, "Study A")
  expect_equal(mo$table$date_registered, "2017-08-18")

  # nothing could be read: not "0 OSF links"
  mo <- suppressMessages(module_run(test_paper(url = urls[2]), "prereg_check"))
  expect_match(mo$summary_text,
               "^We found 1 OSF or AsPredicted link, but no accessible registrations")
  expect_equal(mo$summary_table$preregistration, 0)
  expect_true(any(grepl("zzz99.pdf (Not Found)", mo$report, fixed = TRUE)))
  # told apart from a paper without a link: with a section in the full report,
  # and kept in the brief report (#662)
  expect_equal(mo$summary_table$aspredicted_not_read, 1)
  expect_equal(mo$traffic_light, "info")
  expect_true(mo$brief)
})

test_that("without a ResearchBox key, the report says AsPredicted's web pages were read", {
  llm_use(FALSE)
  local_mocked_bindings(
    aspredicted_info = function(urls, ...) {
      dplyr::bind_rows(lapply(urls, \(u) if (grepl("abc12", u)) {
        data.frame(ap_url = u, AP_title = "Study A", error = NA_character_)
      } else {
        data.frame(ap_url = u, error = "captcha")
      }))
    },
    osf_type = function(ids, ...) rep("nodes", length(ids))
  )
  note <- "No ResearchBox API key is set, so AsPredicted preregistrations are read from AsPredicted's web pages"
  urls <- c("https://aspredicted.org/abc12.pdf", "https://aspredicted.org/zzz99.pdf")

  # in R: set a key with rbox_token()
  withr::local_options(metacheck.researchbox.token = "", metacheck.keys.shared = NULL)
  mo <- suppressMessages(module_run(test_paper(url = urls), "prereg_check"))
  r <- paste(unlist(mo$report), collapse = "\n")
  expect_match(r, note, fixed = TRUE)
  expect_match(r, "Set a key with `rbox_token()` (make one at https://researchbox.org/api).",
               fixed = TRUE)
  # also when none could be read
  mo <- suppressMessages(module_run(test_paper(url = urls[2]), "prereg_check"))
  expect_match(paste(unlist(mo$report), collapse = "\n"), note, fixed = TRUE)

  # in the apps: the key field
  withr::local_options(metacheck.keys.shared = TRUE)
  mo <- suppressMessages(module_run(test_paper(url = urls), "prereg_check"))
  expect_match(paste(unlist(mo$report), collapse = "\n"),
               "You can enter your own ResearchBox key under \"Your own API keys\"",
               fixed = TRUE)

  # not with a key
  withr::local_options(metacheck.researchbox.token = "test-token")
  mo <- suppressMessages(module_run(test_paper(url = urls), "prereg_check"))
  expect_false(grepl(note, paste(unlist(mo$report), collapse = "\n"), fixed = TRUE))
})

test_that("registration numbers of other registries are named, not counted", {
  # made-up numbers: the registries are not asked, and find none of them
  local_mocked_bindings(.ctgov_fetch = function(ids) list(),
                        .prospero_fetch = function(id) "not found on PROSPERO",
                        .isrctn_fetch = function(keys) list(),
                        .drks_fetch = function(id) "not found on DRKS", .package = "metacheck")
  # no OSF or AsPredicted link: no request is made
  p <- test_paper(c("The trial was registered at ClinicalTrials.gov (NCT01234567).",
                    "The review protocol is in PROSPERO (CRD42020123456)."))
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$traffic_light, "info")
  expect_equal(mo$summary_table$preregistration, 0)
  expect_equal(mo$summary_table$registrations_other, 2)
  expect_equal(mo$summary_table$registration_ids, "NCT01234567; CRD42020123456")
  expect_equal(mo$registrations$id, c("NCT01234567", "CRD42020123456"))
  expect_match(mo$summary_text, "No OSF or AsPredicted preregistration links were found.", fixed = TRUE)
  expect_match(mo$summary_text, "2 registrations in other registries (ClinicalTrials.gov, PROSPERO)", fixed = TRUE)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "https://clinicaltrials.gov/study/NCT01234567", fixed = TRUE)
  # metacheck reads both registries, and neither has the number
  expect_match(report, "2 registrations could not be read, for the reason given", fixed = TRUE)
  expect_match(report, "not found on ClinicalTrials.gov", fixed = TRUE)
  expect_match(report, "not found on PROSPERO", fixed = TRUE)
  expect_no_match(report, "cannot read yet", fixed = TRUE)

  # none: as before
  mo <- module_run(test_paper("We ran a study."), "prereg_check")
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_text, "No preregistration links were found.")
  expect_equal(mo$summary_table$registrations_other, 0)
  expect_equal(mo$summary_table$registration_ids, "")

  # with an OSF registration, both are reported
  reg <- list(id = "reg01", type = "registrations",
              attributes = list(title = "Registration reg01", registration_supplement = "OSF Preregistration"))
  mo <- testthat::with_mocked_bindings(
    module_run(test_paper(c("We preregistered the study (https://osf.io/reg01).",
                            "The trial is registered as ISRCTN12345678.")), "prereg_check"),
    .osf_lookup = function(guid) list(type = "registrations", info = reg, registrations = list()),
    .package = "metacheck"
  )
  expect_equal(mo$summary_table$preregistration, 1)
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_match(mo$summary_text, "We found 1 preregistration. We found 1 registration in other registries (ISRCTN registry).", fixed = TRUE)

  # a list of papers: one row each (made-up numbers: the registries are not asked)
  local_mocked_bindings(.ctgov_fetch = function(ids) list(),
                        .drks_fetch = function(id) "not found on DRKS", .package = "metacheck")
  ps <- paperlist(test_paper("We ran a study."), test_paper("Registered at DRKS00012345 and NCT01234567."))
  mo <- module_run(ps, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, c(0, 2))
  expect_equal(mo$summary_table$registration_ids, c("", "DRKS00012345; NCT01234567"))
})

test_that("a registry that does not answer is named with the reason, apart from one metacheck cannot read (#662)", {
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.prereg.wait = 0)
  # one of the two DRKS trials is read, DRKS does not answer for the other
  drks <- metacheck:::.drks_record_row(NULL, metacheck:::.prereg_registry_fields("drks"))
  drks$date_registered <- "2020-11-03"
  drks$date_start <- "2021-03-01"
  drks$registered_prospectively <- TRUE
  local_mocked_bindings(
    .drks_fetch = function(id) if (id == "DRKS00012345") list() else "DRKS answered with status 503",
    .drks_record_row = function(doc, fields) drks,
    .isrctn_fetch = function(keys) "ISRCTN could not be reached: timeout",
    .package = "metacheck")
  p <- test_paper(c("The trials were registered at DRKS (DRKS00012345 and DRKS00054321).",
                    "The follow-up was registered as ISRCTN12345678.",
                    "The register study was registered as EUPAS12345."))
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 4)
  expect_equal(mo$registration_info$id, "DRKS00012345")
  expect_match(mo$summary_text, "2 registrations could not be read.", fixed = TRUE)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "The study's registration on DRKS was read", fixed = TRUE)
  expect_match(report, "2 registrations could not be read, for the reason given", fixed = TRUE)
  expect_match(report, "DRKS answered with status 503", fixed = TRUE)
  expect_match(report, "ISRCTN could not be reached: timeout", fixed = TRUE)
  # only the EU PAS Register has no reader
  expect_match(report, "The article names 1 registration in a registry that metacheck cannot read yet", fixed = TRUE)
  # and with each number
  expect_equal(mo$registrations$id, c("DRKS00012345", "DRKS00054321", "ISRCTN12345678", "EUPAS12345"))
  expect_equal(mo$registrations$error, c(NA, "DRKS answered with status 503", "ISRCTN could not be reached: timeout", NA))

  # none could be read, in a list of papers
  metacheck:::.prereg_session_clear()
  mo <- module_run(paperlist(test_paper("We ran a study."), test_paper("Registered as ISRCTN12345678.")), "prereg_check")
  expect_null(mo$registration_info)
  expect_match(mo$summary_text, "1 registration could not be read.", fixed = TRUE)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "ISRCTN could not be reached: timeout", fixed = TRUE)
})

test_that("a paper's other registrations are read when AsPredicted is offline (#662)", {
  metacheck:::.prereg_session_clear()
  withr::local_options(metacheck.researchbox.token = "")
  reg <- list(id = "reg01", type = "registrations",
              attributes = list(title = "Registration reg01", registration_supplement = "OSF Preregistration"))
  local_mocked_bindings(
    online = function(...) FALSE,
    .osf_lookup = function(guid) list(type = "registrations", info = reg, registrations = list()),
    .ctgov_fetch = function(ids) "ClinicalTrials.gov could not be reached: timeout",
    .package = "metacheck")
  p <- test_paper(c("Study 1 was preregistered (https://aspredicted.org/by8i8v.pdf).",
                    "Study 2 was preregistered (https://osf.io/reg01).",
                    "Study 3 was registered at ClinicalTrials.gov (NCT01234567)."))
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$preregistration, 1)
  expect_equal(mo$table$id, "reg01")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_match(mo$summary_text, "1 AsPredicted link could not be read.", fixed = TRUE)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "https://aspredicted.org/by8i8v.pdf (AsPredicted.org seems to be offline)", fixed = TRUE)
  expect_no_match(report, "were read from AsPredicted's web pages", fixed = TRUE)

  # not kept in the brief report, which would list the whole registration
  # that was read as things to improve
  expect_null(mo$brief)

  # only the AsPredicted link, in a list with a paper without a link: the
  # summary table tells the two apart
  p1 <- test_paper("Preregistered at https://aspredicted.org/by8i8v.pdf.")
  p2 <- test_paper("We ran a study.")
  mo <- module_run(paperlist(p1, p2), "prereg_check")
  expect_equal(mo$summary_table$preregistration, c(0, 0))
  expect_equal(mo$summary_table$aspredicted_not_read, c(1, 0))
  expect_equal(mo$aspredicted_not_read, data.frame(
    paper_id = mo$summary_table$paper_id[1], link = "https://aspredicted.org/by8i8v.pdf",
    error = "AsPredicted.org seems to be offline"))
  expect_match(mo$summary_text, "We found 1 OSF or AsPredicted link, but no accessible registrations", fixed = TRUE)

  # the reports of that paper: the full one names the link with the reason,
  # the brief one lists the check
  withr::local_options(metacheck.report_type = "full")
  qmd <- report_qmd(report_module_run(p1, "prereg_check"), p1)
  expect_match(qmd, "https://aspredicted.org/by8i8v.pdf (AsPredicted.org seems to be offline)", fixed = TRUE)
  withr::local_options(metacheck.report_type = "brief")
  qmd <- report_qmd(report_module_run(p1, "prereg_check"), p1)
  expect_match(qmd, "1 AsPredicted link could not be read.", fixed = TRUE)
  expect_no_match(qmd, "Nothing flagged", fixed = TRUE)

  # any other error still stops the check
  local_mocked_bindings(aspredicted_info = function(...) stop("subscript out of bounds"), .package = "metacheck")
  expect_error(module_run(p1, "prereg_check"), "subscript out of bounds")
})

test_that("a link to AsPredicted's home page is not a preregistration that could not be read", {
  local_mocked_bindings(aspredicted_info = function(...) stop("no request expected"), .package = "metacheck")
  p <- test_paper("Studies can be preregistered at AsPredicted.", url = "https://aspredicted.org/")
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_text, "No preregistration links were found.")
  expect_equal(mo$summary_table$aspredicted_not_read, 0)
  mo <- module_run(p, "reg_check")
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$regcheck_deviations, 0)
})

test_that("the brief report names what to look at, not a trial the article only mentions", {
  metacheck:::.prereg_session_clear()
  local_mocked_bindings(
    aspredicted_info = function(urls, ...) data.frame(ap_url = urls, error = "Not Found"),
    .ctgov_fetch = function(ids) list(), .package = "metacheck")
  text <- c("Preregistered at https://aspredicted.org/zzz99.pdf and https://aspredicted.org/zzz98.pdf.",
            "A previous phase II trial (NCT07654321) found a large effect.")
  mo <- module_run(test_paper(text), "prereg_check")
  expect_true(mo$brief)
  bullets <- .report_flagged_bullets(mo)
  expect_length(bullets, 1)
  expect_match(bullets, "- Could not be read (Not Found): <a href='https://aspredicted.org/zzz99.pdf'", fixed = TRUE)
  expect_match(bullets, "zzz98.pdf", fixed = TRUE)
  # a link in two papers is named once
  two <- list(test_paper(text), test_paper(text))
  two[[2]]$paper_id <- "second"
  mo <- module_run(paperlist(two[[1]], two[[2]]), "prereg_check")
  expect_equal(nrow(mo$aspredicted_not_read), 4)
  expect_equal(.report_flagged_bullets(mo), bullets)

  # beside a registration of the paper's own
  mo <- module_run(test_paper(c("The trial was registered as NCT01234567.", text[2])), "prereg_check")
  bullets <- .report_flagged_bullets(mo)
  expect_match(bullets, "NCT01234567", fixed = TRUE)
  expect_no_match(bullets, "NCT07654321", fixed = TRUE)
})

test_that("a trial the article only mentions is shown apart and not counted", {
  # made-up numbers: the registries are not asked, and find none of them
  local_mocked_bindings(.ctgov_fetch = function(ids) list(),
                        .prospero_fetch = function(id) "not found on PROSPERO",
                        .isrctn_fetch = function(keys) list(),
                        .drks_fetch = function(id) "not found on DRKS", .package = "metacheck")
  p <- test_paper(c("This trial was registered at ClinicalTrials.gov (NCT01234567).",
                    "A previous phase II trial (NCT07654321) found a large effect."))
  mo <- module_run(p, "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 1)
  expect_equal(mo$summary_table$registration_ids, "NCT01234567")
  expect_equal(mo$registrations$role, c("registration", "mentioned"))
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "Other registered studies named in the article", fixed = TRUE)
  # only mentioned: nothing counted, and the traffic light stays na
  mo <- module_run(test_paper("Several phase 1 trials are ongoing (NCT03008122, NCT02952833)."), "prereg_check")
  expect_equal(mo$summary_table$registrations_other, 0)
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_text, "No preregistration links were found.")
})

test_that("the sample size is a number only when the whole answer is one, with the answer beside it (#889)", {
  env <- asNamespace("metacheck")
  expect_identical(
    env$.prereg_sample_count(c("120", "120.", " 1,200 ", "1.200", "1 200", "12,5",
                               "14 people", "N = 72", "", NA, "12345678", "0120")),
    c(120L, 120L, 1200L, 1200L, 1200L, NA, NA, NA, NA, NA, NA, 120L))
  expect_identical(env$.prereg_sample_count(character(0)), integer(0))

  x <- env$.prereg_split_sample_size(list(id = "a", sample_size = "60"))
  expect_identical(x$sample_size, 60L)
  expect_identical(x$sample_size_text, "60")
  # without a sample size, or split already, nothing changes
  expect_identical(env$.prereg_split_sample_size(list(id = "a")), list(id = "a"))
  expect_identical(env$.prereg_split_sample_size(x), x)

  # the van 't Veer template, read by its own extractor
  info <- list(id = "abcde", attributes = list(registration_responses = list(`84-34` = "200")),
               relationships = list(registration_schema = list(data = list(id = "5730e99a9ad5a102c5745a8a"))))
  x <- osf_prereg_extract(info)
  expect_identical(x$sample_size, 200L)
  expect_identical(x$sample_size_text, "200")

  # in prereg_check's table, which can now be combined with another registry's
  answers <- c("120", "1,200", "14 people",
               "Our target sample size is 24 teams with 3 team members each (N = 72).")
  local_mocked_bindings(
    aspredicted_info = function(urls, ...) {
      data.frame(ap_url = gsub("^(https://)?", "https://", urls),
                 AP_title = paste("Study", seq_along(urls)), AP_created = "2020-01-01",
                 AP_hypotheses = "H1", AP_sample_size = answers[seq_along(urls)])
    },
    osf_type = function(ids, ...) rep("nodes", length(ids))
  )
  paper <- test_paper(paste0("https://aspredicted.org/", c("a1b2c", "d3e4f", "g5h6i", "j7k8l"), ".pdf",
                             collapse = " "))
  mo <- suppressMessages(module_run(paper, "prereg_check"))
  expect_identical(mo$table$sample_size, c(120L, 1200L, NA, NA))
  expect_equal(mo$table$sample_size_text, answers)
  both <- dplyr::bind_rows(mo$table, data.frame(id = "ISRCTN1", sample_size = 50L))
  expect_identical(both$sample_size, c(120L, 1200L, NA, NA, 50L))
  # the report shows the answer as written
  expect_true(any(grepl("24 teams with 3 team members", mo$report, fixed = TRUE)))
})
