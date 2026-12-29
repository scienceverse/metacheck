test_that("ethics_check", {
  module <- "ethics_check"
  mods <- module_list()
  expect_true(module %in% mods$name)
})


# a small paper with a title, an abstract and one more part, as the rule
# weighs where a sentence stands (#695, point 18)
ds_paper <- function(abstract = character(0), body = character(0),
                     header = "Method", title = "Test Paper") {
  p <- test_paper(c(abstract, body))
  p$text$section_id <- c(rep(0, length(abstract)), rep(1, length(body)))
  p$section <- dplyr::tibble(
    section_id = c(0, 1), header = c("Abstract", header),
    parent_section_id = NA_integer_, section_type = c("abstract", "method"),
    classification_score = 0
  )
  p$info$title <- title
  p
}

test_that("the authors' own data, with and without a statement", {
  module <- "ethics_check"
  own <- "Participants were recruited online and gave informed consent."
  mo <- module_run(ds_paper(body = own, header = "Participants"), module)
  expect_equal(mo$summary_table$data_source, "own")
  expect_equal(mo$summary_table$needs_ethics, TRUE)
  expect_equal(mo$summary_table$ethics_approved, FALSE)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  expect_match(mo$summary_table$data_source_signs, "consent; recruitment", fixed = TRUE)
  expect_equal(mo$summary_table$data_source_statements[[1]], own)
  expect_match(mo$report, "collected from people or animals, but we found no ethics statement", fixed = TRUE)
  expect_match(mo$report, "describe someone else's study in the same words", fixed = TRUE)
  expect_match(mo$report, own, fixed = TRUE)

  mo <- module_run(ds_paper(body = c(own, "This study was approved by the institutional review board."),
                            header = "Participants"), module)
  expect_equal(mo$summary_table$ethics_approved, TRUE)
  expect_equal(mo$traffic_light, "green")
  expect_match(mo$report, "and it has an ethics statement", fixed = TRUE)
  expect_match(mo$report, "institutional review board", fixed = TRUE)
  # "this study was approved" is not listed as a reason for the class "own"
  expect_no_match(mo$summary_table$data_source_signs, "records")
})

test_that("one sign of data collection needs a method part or a second sign", {
  module <- "ethics_check"
  s <- "Participants were recruited online."
  mo <- module_run(ds_paper(body = s, header = "Participants"), module)
  expect_equal(mo$summary_table$data_source, "own")
  mo <- module_run(ds_paper(body = s, header = "Discussion"), module)
  expect_equal(mo$summary_table$data_source, "none")
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$report, "at most one sign that the authors collected data", fixed = TRUE)
  # a negation near a participant phrase is no statement that there are no data
  mo <- module_run(ds_paper(body = c(s, "No participants were excluded."), header = "Participants"), module)
  expect_equal(mo$summary_table$data_source, "own")
})

test_that("sentences about other people's studies are not the authors' own (#695, point 18)", {
  module <- "ethics_check"
  mo <- module_run(ds_paper(body = "For instance, in a study by Mazar and Zhong (2010, study 3) participants were recruited online and gave informed consent.",
                            header = "Introduction"), module)
  expect_equal(mo$summary_table$data_source, "none")
  # a year is not a citation
  mo <- module_run(ds_paper(body = "In 2021, participants were recruited online and gave informed consent.",
                            header = "Introduction"), module)
  expect_equal(mo$summary_table$data_source, "own")
})

test_that("papers without data about people need no statement", {
  module <- "ethics_check"
  mo <- module_run(ds_paper(abstract = "We conducted a systematic review and meta-analysis of 35 studies.",
                            body = c("Databases were searched in May 2024.",
                                     "The 21 included studies enrolled a total of 7,035 participants who gave informed consent.")), module)
  expect_equal(mo$summary_table$data_source, "none")
  expect_equal(mo$summary_table$needs_ethics, FALSE)
  expect_match(mo$report, "a review or meta-analysis named in the title or abstract", fixed = TRUE)

  mo <- module_run(ds_paper(abstract = "In this commentary, we argue that preregistration is useful.",
                            body = "Participants were recruited online in the original study (Smith, 2019)."), module)
  expect_equal(mo$summary_table$data_source, "none")

  mo <- module_run(ds_paper(body = c("No human subjects were involved in this study.",
                                     "We analysed country-level mortality data.",
                                     "Aggregate data were taken from Eurostat.")), module)
  expect_equal(mo$summary_table$data_source, "none")
  expect_match(mo$summary_table$data_source_signs, "figures about groups", fixed = TRUE)

  mo <- module_run(test_paper("This paper presents a theoretical model of decision-making."), module)
  expect_equal(mo$summary_table$data_source, "none")
  expect_true(is.na(mo$summary_table$ethics_statements[[1]]))
  expect_equal(mo$traffic_light, "na")
})

test_that("open resources need no statement; obtained records do", {
  module <- "ethics_check"
  for (src in c("UK Biobank", "British Cohort Study")) {
    mo <- module_run(ds_paper(abstract = paste("We analysed data from the", src, "."),
                              body = c(paste("Data were obtained from the", src, "resource."),
                                       "Participants had a mean age of 56 years.")), module)
    expect_equal(mo$summary_table$data_source, "open_resource", info = src)
    expect_equal(mo$summary_table$needs_ethics, FALSE, info = src)
    expect_match(mo$report, "open resource, which needs no ethics statement", fixed = TRUE)
  }

  mo <- module_run(ds_paper(abstract = "This retrospective cohort study used electronic health records.",
                            body = c("We retrospectively reviewed the records of 412 patients treated at the university hospital.",
                                     "Consent was waived because the data were anonymised.")), module)
  expect_equal(mo$summary_table$data_source, "existing_records")
  expect_equal(mo$summary_table$needs_ethics, TRUE)
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$report, "records about individual people that the authors obtained for this study", fixed = TRUE)

  # existing data from a source the module cannot identify: the report says so
  mo <- module_run(ds_paper(abstract = "This is a secondary analysis of existing data.",
                            body = c("We used data from the Healthy Minds Study.",
                                     "The analytic sample comprised 2,004 students.")), module)
  expect_equal(mo$summary_table$data_source, "existing_unclear")
  expect_equal(mo$summary_table$needs_ethics, TRUE)
  expect_match(mo$report, "we could not tell where the data came from", fixed = TRUE)
  expect_match(mo$report, "UK Biobank or NHANES", fixed = TRUE)
})

test_that("only open data that the authors used make an open resource (#991)", {
  module <- "ethics_check"
  existing <- "This is a secondary analysis of existing data."
  sample <- "The analytic sample comprised 2,004 patients."
  # software, and the data the authors share themselves, are not the source
  other <- c("The publicly available, locally-executable workflow supports routine use.",
             "The code of the whole pipeline is freely available.",
             "The data that support the findings of this manuscript are openly available in Mendeley Data.")
  for (x in other) {
    mo <- module_run(ds_paper(abstract = existing, body = c(sample, x)), module)
    expect_equal(mo$summary_table$data_source, "existing_unclear", info = x)
    expect_equal(mo$traffic_light, "yellow", info = x)
  }
  mo <- module_run(ds_paper(abstract = existing, body = c(sample, other[1], "The study was approved by the ethics committee.")), module)
  expect_equal(mo$traffic_light, "green")

  # data that the authors used still are, also beside software
  used <- c("We analysed a publicly available, de-identified dataset.",
            "The data are publicly available from the CDC website.",
            "We used freely available software to analyse publicly available survey data.")
  for (x in used) {
    mo <- module_run(ds_paper(abstract = existing, body = c(sample, x)), module)
    expect_equal(mo$summary_table$data_source, "open_resource", info = x)
  }
})

test_that("a public dataset beside the authors' own participants does not decide (#991)", {
  module <- "ethics_check"
  public <- "Publicly available sequencing datasets were reanalysed."
  own <- "In total, 13 patients were included, all of whom gave written informed consent."
  mo <- module_run(ds_paper(abstract = public, body = own), module)
  expect_true(mo$summary_table$data_source %in% c("own", "existing_unclear"))
  expect_equal(mo$summary_table$needs_ethics, TRUE)
  expect_equal(mo$traffic_light, "yellow")

  # a well-known resource still decides: the consent is that of its participants
  mo <- module_run(ds_paper(abstract = "We analysed data from the UK Biobank.",
                            body = c("Data were obtained from the UK Biobank resource.",
                                     "All UK Biobank participants gave written informed consent.")), module)
  expect_equal(mo$summary_table$data_source, "open_resource")
})

test_that("protocols, uncertain papers and papers without text", {
  module <- "ethics_check"
  mo <- module_run(ds_paper(body = "Participants will be recruited online and will be asked to give informed consent."), module)
  expect_equal(mo$summary_table$data_source, "own")
  expect_match(mo$summary_table$data_source_signs, "future tense", fixed = TRUE)

  mo <- module_run(ds_paper(body = "We tested the model on new data."), module)
  expect_equal(mo$summary_table$data_source, "uncertain")
  expect_true(is.na(mo$summary_table$needs_ethics))
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$report, "We could not tell whether this paper reports data about people or animals", fixed = TRUE)
  expect_match(mo$summary_text, "we could not tell whether it reports data", fixed = TRUE)

  mo <- module_run(paper("empty"), module)
  expect_equal(mo$summary_table$data_source, "no_text")
  expect_equal(mo$traffic_light, "na")
})

test_that("ethics_check reads the results of modules that ran before it", {
  p <- ds_paper(body = c("Participants were recruited online.",
                         "The groups differed, t(28) = 2.40, p = .023."),
                header = "Participants")
  out <- report_module_run(p, c("stat_check", "ethics_check"))
  expect_match(out$ethics_check$summary_table$data_source_signs,
               "results of other modules", fixed = TRUE)
})

test_that("ethics_check paperlist", {
  module <- "ethics_check"
  paper <- paperlist(
    ds_paper(body = c("Participants were recruited and gave informed consent.",
                      "This study was approved by the ethics committee."),
             header = "Participants"),
    test_paper("This paper presents a theoretical model of decision-making.")
  )
  mo <- module_run(paper, module)
  expect_equal(nrow(mo$summary_table), 2)
  expect_equal(mo$summary_table$ethics_approved, c(TRUE, FALSE))
  expect_equal(mo$summary_table$needs_ethics, c(TRUE, FALSE))
  expect_equal(mo$traffic_light, "green")
})

test_that("approved but does not need ethics", {
  module <- "ethics_check"
  paper <- test_paper("No ethical approval was required for the completion of the study as there were no human or animal subjects used for the conduct of the research.")
  mo <- module_run(paper, module)
  expect_equal(mo$summary_table$needs_ethics, FALSE)
})

test_that("waiver and exemption phrasing", {
  module <- "ethics_check"
  paper <- test_paper("The study was deemed exempt by the institutional review board.")
  mo <- module_run(paper, module)
  expect_true(any(mo$table$ethics))
})

test_that("Declaration of Helsinki", {
  module <- "ethics_check"
  paper <- test_paper("The experiment was conducted in accordance with the Declaration of Helsinki.")
  mo <- module_run(paper, module)
  expect_true(any(mo$table$ethics))
})

test_that("animal research committee", {
  module <- "ethics_check"
  paper <- test_paper("All procedures were approved by the Animal Ethics Committee.")
  mo <- module_run(paper, module)
  expect_true(any(mo$table$ethics))
})

test_that("REC/REB/DEC abbreviations match only near ethics context", {
  module <- "ethics_check"

  # genuine approvals using short abbreviations should still match
  approved <- paperlist(
    test_paper("REB approval for this study was obtained from Carleton University (#118953)."),
    test_paper("The protocol was approved by the Research Ethics Board (REB) of the university."),
    test_paper("Approval was obtained from the local research ethics committee (REC)."),
    test_paper("Ethical approval was granted by the Dierexperimentencommissie (DEC) of Utrecht University.")
  )
  mo <- module_run(approved, module)
  expect_equal(mo$summary_table$ethics_approved, c(TRUE, TRUE, TRUE, TRUE))

  # unrelated jargon that happens to contain REC/DEC/REB should NOT match
  not_approved <- paperlist(
    test_paper("We used the recognition heuristic (REC/basic) to forecast the rank order of the election outcome."),
    test_paper("The number of the decision task (DEC) was logged for each trial."),
    test_paper("Regret priming has been shown to reduce decisional errors (Connolly & Reb, 2012).")
  )
  mo2 <- module_run(not_approved, module)
  expect_equal(mo2$summary_table$ethics_approved, c(FALSE, FALSE, FALSE))
})

test_that("approval phrasing without a leading ethics/irb/institutional word", {
  module <- "ethics_check"

  # institution-name-first approvals, and "received approval from" phrasing,
  # found to be missed during corpus validation (no "ethics/irb/institutional"
  # word immediately after "approved by")
  approved <- paperlist(
    test_paper("All studies were approved by the Scientific Council of Research and Creation at the West University of Timisoara regarding compliance with ethical aspects in scientific research."),
    test_paper("The research received approval from the Basque Center on Cognition, Brain and Language (BCBL)'s Ethics and Scientific Committee (ref.: 030522SM)."),
    test_paper("All experiments were approved by the University of Western Australia's Human Research Ethics Office.")
  )
  mo <- module_run(approved, module)
  expect_equal(mo$summary_table$ethics_approved, c(TRUE, TRUE, TRUE))

  # near-miss phrasing that should NOT match
  not_approved <- paperlist(
    test_paper("Approved the submitted version for publication: FGH, JDH, MP, AR, and FAS."),
    test_paper("Researchers should perform studies in compliance with the wishes of the faculty."),
    test_paper("CloudResearch approved participants for high-quality survey responses.")
  )
  mo2 <- module_run(not_approved, module)
  expect_equal(mo2$summary_table$ethics_approved, c(FALSE, FALSE, FALSE))
})

test_that("error: argument is of length zero", {
  module <- "ethics_check"
  paper <- psychsci$`0956797617714811`
  mo <- module_run(paper, module)

  expect_equal(mo$summary_table$ethics_approved, FALSE)
})

test_that("ethics_check quotes a statement once, and keeps a paper with an empty info table (U102)", {
  # a statement found at several text_ids was quoted each time; paper_id()
  # read ids from the info tables, so a paper without info rows had none
  s <- "We obtained ethics approval from the IRB."
  mo <- module_run(test_paper(c(s, s)), "ethics_check")
  expect_equal(lengths(regmatches(mo$report, gregexpr("obtained ethics approval", mo$report))), 1L)
  pl <- paperlist(paper("empty"), test_paper(s))
  expect_equal(paper_id(pl)[1], "empty")
})


test_that("more committee names and exemptions count as statements (#695, point 18)", {
  module <- "ethics_check"
  approved <- paperlist(
    test_paper("This study was evaluated and approved by the ETH Zurich Ethics Commission as proposal EK-2023-N-258."),
    test_paper("The empirical study was approved by the Bioethics Commission of the university."),
    test_paper("It was approved by the Regional Committees for Medical and Health Research Ethics (2017/2205)."),
    test_paper("All procedures were approved by the University of Nebraska-Lincoln Internal Review Board."),
    test_paper("The Swedish Ethical Review Authority approved the study protocol."),
    test_paper("The data were collected under a protocol approved by the Office for Human Subjects Protection at Florida State University."),
    test_paper("This secondary analysis did not require further ethical review."),
    test_paper("As such, this work was exempt from formal human research ethics review."),
    test_paper("This study was approved by the XXX University ethics committee."),
    test_paper("The study received ethical approval from the institutional review board (EK 227052019). [INSERT TABLE 1 HERE]")
  )
  mo <- module_run(approved, module)
  expect_equal(mo$summary_table$ethics_approved, rep(TRUE, 10))

  # a technical standard and a template line are not statements
  not_approved <- paperlist(
    test_paper("B was the IEC 62471 blue-light hazard function."),
    test_paper("RT was recorded in milliseconds. [Add ethics approval, recruitment, and stimulus details here.]")
  )
  mo2 <- module_run(not_approved, module)
  expect_equal(mo2$summary_table$ethics_approved, c(FALSE, FALSE))
})

test_that("ethics_check: the statement an article declares wins over a search that finds nothing", {
  # participants, and no sentence the search reads as an ethics statement
  txt <- c("We recruited 120 participants through Prolific and paid each of them 2 pounds.",
           "Participants gave informed consent and completed the questionnaire.")
  p <- test_paper(txt)
  mo <- module_run(p, "ethics_check")
  expect_false(mo$summary_table$ethics_approved)
  expect_true(is.na(mo$summary_table$ethics_source))

  # the publisher's XML declares one: it is the statement
  p$info$ethics_statement <- "The procedure was cleared by the faculty's review panel (no. 2021-17)."
  mo <- module_run(p, "ethics_check")
  expect_true(mo$summary_table$ethics_approved)
  expect_equal(mo$summary_table$ethics_source, "metadata")
  expect_equal(mo$summary_table$ethics_statements[[1]], p$info$ethics_statement)
  expect_true(any(grepl("review panel (no. 2021-17)", mo$report, fixed = TRUE)))

  # found in the text: "text"; found and declared: "both"
  q <- test_paper(c(txt, "The study was approved by the ethics committee of Test University."))
  expect_equal(module_run(q, "ethics_check")$summary_table$ethics_source, "text")
  q$info$ethics_statement <- "The study was approved by the ethics committee of Test University."
  expect_equal(module_run(q, "ethics_check")$summary_table$ethics_source, "both")
})

test_that("ethics_check gives the kind of statement", {
  kinds <- c(
    "The study was approved by the Human Investigation Committee of the university." = "approval",
    "The Eye Research Institute Review Board approved this study." = "approval",
    "Animal experiments were conducted under the guidance of the Animal Commission of the university." = "approval",
    "A pesquisa foi aprovada pelo Comit\u00ea de \u00c9tica em Pesquisa da universidade." = "approval",
    "Ethical review and approval were waived for this study." = "not_needed",
    "No permits were required for collecting the beetles." = "not_needed",
    "This article does not contain any studies with human participants or animals performed by any of the authors." = "not_needed",
    "Neither humans nor animals have been handled in this study." = "not_needed",
    "Field work was carried out under permit number 16823-2 issued by the ministry." = "permit",
    "We thank the landowners for permission to work on their land." = "permit",
    "Participants were treated in accordance with the ethical standards of the American Psychological Association." = "rules",
    "All procedures followed the Declaration of Helsinki." = "rules"
  )
  expect_equal(.ethics_kind(names(kinds)), unname(kinds))

  # ethics as a topic, and approval of something else
  not <- c("Robots require addressing ethical challenges through ethics by design and clinical ethics committees.",
           "The model must respect the ethical challenges of autonomy, agency and virtue.",
           "To view a copy of this license, visit http://creativecommons.org/licenses/by/4.0/.",
           "All authors read and approved the final manuscript.",
           "Verteporfin is an FDA-approved drug.",
           "We did not require approval from the company to disseminate the findings.",
           "Managers followed ethical guidelines more often when observed.",
           "Patients who did not need approval from their insurer were excluded.",
           "No human participants could detect the difference.",
           "Ethics approval and consent to participate.")
  expect_true(all(is.na(.ethics_kind(not))))
  expect_equal(.ethics_kind(character(0)), character(0))
})

test_that("a short sentence counts under a heading about ethics", {
  s <- c("Not applicable.", "This study was approved by MIT.", "Parental consent was not required.")
  expect_true(all(is.na(.ethics_kind(s))))
  expect_equal(.ethics_kind(s, rep("Ethics approval and consent to participate", 3)),
               c("not_needed", "approval", NA))
  expect_true(all(is.na(.ethics_kind(s, rep("Consent for publication", 3)))))

  own <- "Participants were recruited online and gave informed consent."
  p <- ds_paper(body = own, header = "Participants")
  p$text <- rbind(p$text, p$text)
  p$text$text[2] <- s[2]
  p$text$text_id <- 1:2
  p$text$section_id <- 1:2
  p$section <- rbind(p$section, p$section[2, ])
  p$section$section_id <- 0:2
  p$section$header[3] <- "Ethics statement"
  mo <- module_run(p, "ethics_check")
  expect_true(mo$summary_table$ethics_approved)
  expect_equal(mo$summary_table$ethics_kind, "approval")
})

test_that("the report says when a paper only names rules, or only consent", {
  own <- "Participants were recruited online and gave informed consent."
  mo <- module_run(ds_paper(body = own, header = "Participants"), "ethics_check")
  expect_match(mo$report, "mentions informed consent. That is not an approval", fixed = TRUE)
  mo <- module_run(ds_paper(body = c(own, "The study followed the Declaration of Helsinki."),
                            header = "Participants"), "ethics_check")
  expect_equal(mo$summary_table$ethics_kind, "rules")
  expect_equal(mo$traffic_light, "green")
  expect_match(mo$report, "but not that an ethics committee approved it", fixed = TRUE)
})

test_that("words for data collection count only for people and vertebrates", {
  source_of <- \(...) module_run(ds_paper(...), "ethics_check")$summary_table$data_source
  expect_equal(source_of(body = c("The mice were housed in groups of four.", "The mice were euthanized."),
                         header = "Animals"), "own")
  expect_equal(source_of(body = "Questionnaires were distributed to 300 employees.", header = "Data collection"), "own")
  expect_equal(source_of(abstract = "We report a rare case of a tumour in the jaw."), "own")

  # proteins, flies and vines
  expect_false(source_of(body = "The protein was recruited to the membrane.", header = "Methods") == "own")
  flies <- rep("Drosophila larvae were kept on food and adult flies were caught at 25 degrees.", 12)
  expect_false(source_of(body = c(flies, "The animals were housed in vials."), header = "Fly stocks",
                         title = "Gut signals in Drosophila") == "own")
  # helpers, and the people thanked
  expect_false(source_of(body = "Three graduate students were recruited and trained in the coding of posts.",
                         header = "Coding") == "own")
  expect_false(source_of(body = "We thank the participants, who were recruited online.",
                         header = "Acknowledgements") == "own")
})

test_that("the article type a publisher declares counts", {
  p <- ds_paper(body = rep("Patients often ask their doctors about the disease.", 3), header = "Text")
  p$info$article_type <- "editorial"
  mo <- module_run(p, "ethics_check")
  expect_equal(mo$summary_table$data_source, "none")
  expect_match(mo$summary_table$data_source_signs, "a commentary", fixed = TRUE)
})

test_that("an article that is not in English is not judged", {
  text <- c("Se realizaron entrevistas semiestructuradas con doce profesores de la universidad.",
            "Los participantes completaron un cuestionario sobre su experiencia docente.")
  paper <- ds_paper(body = rep(text, 6), header = "M\u00e9todo", title = "Impacto de la docencia en doce profesores")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$summary_table$data_source, "other_language")
  expect_equal(mo$summary_table$needs_ethics, NA)
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "not to be in English", fixed = TRUE)
  expect_match(mo$report, "does not appear to be in English", fixed = TRUE)
})

test_that("a declared statement about consent or about nothing is no statement", {
  for (x in c("The authors have nothing to report.",
              "Written informed consent was obtained from the patient for the publication of this case report.")) {
    paper <- ds_paper(body = "We recruited 40 participants, who gave informed consent.", header = "Participants")
    paper$info$ethics_statement <- x
    mo <- module_run(paper, "ethics_check")
    expect_false(mo$summary_table$ethics_approved, info = x)
  }
})

test_that("statements in a page of credits, and committees as a topic", {
  credits <- paste(c(rep("Conceptualization (lead); data curation (equal); writing - review and editing (equal).", 8),
                     "Fieldwork was conducted under the permit ABC-123 issued by the Ministry of Environment."), collapse = " ")
  kinds <- .ethics_kind(c(
    credits,
    "The same proposal must also be submitted to ethics committees.",
    "Institutional review boards can also impede the plans of researchers.",
    "The study was approved by the ethics committees of both universities.",
    "All owls were caught and handled under license.",
    "The work was done after the appropriate bioethics approval."
  ))
  expect_equal(kinds, c("permit", NA, NA, "approval", "permit", "approval"))
})

# With an LLM ----

# Mocked ellmer::chat() constructor: chat_structured() returns `answer`, or
# stops when it is "error". The texts it was asked about are added to `seen$text`.
.mock_ethics_chat <- function(answer = list(), seen = new.env()) {
  function(...) structure(list(
    chat_structured = function(text, type) {
      seen$text <- c(seen$text, text)
      if (identical(answer, "error")) stop("HTTP 400 Bad Request")
      utils::modifyList(list(
        data_quote = "", studied = "people", origin = "collected",
        statement_quote = "", statement = "none", explanation = "Because."
      ), answer)
    },
    chat = function(...) stop("HTTP 400 Bad Request")
  ), class = "Chat")
}

# llm_use() etc. are set back after each test
.local_ethics_llm <- function(max_calls = 30, env = parent.frame()) {
  withr::local_options(
    metacheck.llm.use = TRUE, metacheck.llm.model = "groq/openai/gpt-oss-120b",
    metacheck.llm.cache = FALSE, metacheck.llm_max_calls = max_calls,
    .local_envir = env
  )
  withr::local_envvar(GROQ_API_KEY = "test", .local_envir = env)
}

own_data <- "Participants were recruited online and gave informed consent."

test_that("LLM: asked only about papers that would be flagged", {
  .local_ethics_llm()
  seen <- new.env()
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(seen = seen), .package = "ellmer")

  mo <- module_run(ds_paper(body = c(own_data, "This study was approved by the institutional review board."),
                            header = "Participants"), "ethics_check")
  expect_equal(mo$traffic_light, "green")
  mo <- module_run(test_paper("This paper presents a theoretical model of decision-making."), "ethics_check")
  expect_equal(mo$traffic_light, "na")
  expect_null(seen$text)
  expect_false("llm_statement" %in% names(mo$summary_table))

  mo <- module_run(ds_paper(abstract = "We studied choices.", body = own_data, header = "Participants"), "ethics_check")
  expect_length(seen$text, 1)
  expect_match(seen$text, "TITLE: Test Paper\n\nABSTRACT: We studied choices.\n\nMETHOD AND NOTES: Participants were", fixed = TRUE)
  # the LLM agrees: red
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$summary_table$ethics_flag, "red")
  expect_match(mo$summary_text, "1 of 1 paper reported data that the authors collected from people", fixed = TRUE)
  expect_equal(mo$summary_table$data_source, "own")
  expect_equal(mo$summary_table$llm_statement, "none")
  expect_match(mo$report, "of such reports were right (", fixed = TRUE)
  expect_equal(mo$llm_answers$explanation, "Because.")

  # llm = FALSE keeps the module from asking
  mo <- module_run(ds_paper(body = own_data, header = "Participants"), "ethics_check", llm = FALSE)
  expect_length(seen$text, 1)
  expect_no_match(mo$report, "LLM")
})

test_that("LLM: a paper that needs no statement", {
  .local_ethics_llm()
  paper <- ds_paper(body = own_data, header = "Participants")
  cases <- list(
    none = list(studied = "other", origin = "not_applicable"),
    open_resource = list(origin = "open"),
    animals_observed = list(studied = "vertebrates", origin = "observed")
  )
  for (class in names(cases)) {
    testthat::local_mocked_bindings(chat = .mock_ethics_chat(cases[[class]]), .package = "ellmer")
    mo <- module_run(paper, "ethics_check")
    expect_equal(mo$summary_table$data_source, class)
    expect_equal(mo$summary_table$data_source_rules, "own", info = class)
    expect_false(mo$summary_table$needs_ethics, info = class)
    expect_equal(mo$traffic_light, "na", info = class)
    expect_match(mo$report, "It judged that no statement is needed", fixed = TRUE, info = class)
    # the sentences behind the class of the rules are not shown as evidence
    expect_no_match(mo$report, own_data, fixed = TRUE, info = class)
  }

  # the LLM cannot tell where the data came from: the class of the rules stays
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(list(origin = "unclear")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$summary_table$data_source, "own")
  expect_equal(mo$traffic_light, "yellow")
})

test_that("LLM: a statement counts only when its words are in the paper", {
  .local_ethics_llm()
  paper <- ds_paper(body = c(own_data, "All steps were vetted by the Riverside panel."), header = "Participants")
  expect_equal(module_run(paper, "ethics_check", llm = FALSE)$traffic_light, "yellow")

  # capitals, spaces and punctuation may differ
  answer <- list(statement = "approval", statement_quote = "all steps were vetted  by the Riverside panel")
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(answer), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$traffic_light, "green")
  expect_true(mo$summary_table$ethics_approved)
  expect_equal(mo$summary_table$ethics_source, "llm")
  expect_equal(mo$summary_table$ethics_kind, "approval")
  expect_match(mo$report, "> all steps were vetted", fixed = TRUE)

  answer$statement_quote <- "The ethics committee approved the study."
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(answer), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$traffic_light, "yellow")
  expect_false(mo$summary_table$ethics_approved)
  expect_match(mo$report, "are not in the text it read", fixed = TRUE)
  expect_no_match(mo$report, "The ethics committee approved", fixed = TRUE)

  # consent alone is no statement
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(
    list(statement = "consent", statement_quote = "gave informed consent")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$traffic_light, "red")
  expect_match(mo$report, "mentions informed consent", fixed = TRUE)
})

test_that("LLM: an article in another language is judged", {
  .local_ethics_llm()
  text <- c("Se realizaron entrevistas semiestructuradas con doce profesores de la universidad.",
            "Los participantes completaron un cuestionario sobre su experiencia docente.")
  paper <- ds_paper(body = rep(text, 6), header = "M\u00e9todo", title = "Impacto de la docencia en doce profesores")
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(
    list(data_quote = "entrevistas semiestructuradas con doce profesores")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$summary_table$data_source, "own")
  expect_equal(mo$traffic_light, "yellow")
  expect_no_match(mo$summary_text, "not to be in English", fixed = TRUE)
  expect_match(mo$report, "> entrevistas semiestructuradas", fixed = TRUE)
  expect_match(mo$report, "60% of such reports about articles in other languages were right (18 of 30)", fixed = TRUE)
})

test_that("LLM: too many calls, failed calls and unusable answers", {
  papers <- paperlist(ds_paper(body = own_data, header = "Participants"),
                      ds_paper(body = paste(own_data, "They were paid."), header = "Participants"))
  .local_ethics_llm(max_calls = 1)
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(), .package = "ellmer")
  mo <- module_run(papers, "ethics_check")
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "llm_max_calls(2)", fixed = TRUE)
  expect_null(mo$llm_answers)

  .local_ethics_llm()
  mo <- module_run(papers, "ethics_check")
  expect_equal(mo$summary_table$llm_statement, c("none", "none"))

  for (answer in list("error", list(studied = "robots"))) {
    testthat::local_mocked_bindings(chat = .mock_ethics_chat(answer), .package = "ellmer")
    mo <- suppressWarnings(module_run(papers[[1]], "ethics_check"))
    expect_equal(mo$traffic_light, "yellow")
    expect_equal(mo$summary_table$data_source, "own")
    expect_match(mo$summary_text, "failed to run", fixed = TRUE)
    expect_match(mo$report, "failed to run", fixed = TRUE)
  }
})

test_that("ethics as what participants judged or read is no statement (#961)", {
  kind <- \(x) .ethics_kind(x)
  no <- c(
    "Participants indicated how ethical and moral they thought the man was, and how much they approved of his behavior.",
    "Participants then rated the company on the following dimensions: moral, ethical, and selfish.",
    "According to their condition, participants were reminded of the code of conduct they had read.",
    "All staff including study participants are expected to behave according to the highest ethical standards.",
    "In our study, collectivism permits the use of dominance to reinforce the hierarchy."
  )
  expect_equal(kind(no), rep(NA_character_, length(no)))
  expect_equal(kind("An ethics review of the study was conducted by the research ethics committee."), "approval")
  expect_equal(kind("Fish were caught with a collections permit."), "permit")
  expect_equal(kind("The study was conducted according to the ethical standards of the university."), "rules")
})

test_that("a study of the authors' own beside other signs (#961)", {
  # a multisite study with a meta-analysis of its own results
  body <- c("Participants were randomly assigned to a condition.", "The mean age of participants was 21 years.",
            "We conducted a survey among participants.", rep("Participants completed the task, F(1, 30) = 5.2, p = .03.", 20))
  mo <- module_run(ds_paper(abstract = "A Bayesian meta-analysis of our sites showed no effect.", body = body, header = "Results"), "ethics_check")
  expect_equal(mo$summary_table$data_source, "own")
  # a sentence that compares the authors' sample with that of another study
  text <- "As in Jones et al. (2010), subjects were recruited from Mechanical Turk, although our sample was larger, p = .02."
  mo <- module_run(ds_paper(body = text, header = "The Current Research"), "ethics_check")
  expect_equal(mo$summary_table$data_source, "own")
})

test_that("LLM: the rest of a short article fills the space of the method (#961)", {
  long <- paste(rep("word", 700), collapse = " ")
  input <- \(text, header) .ethics_input("T", text, header, rep("", length(text)))
  x <- input(c("Memory matters.", "We tested 20 observers.", "The authors declare no conflict of interest."),
             c("Introduction", "Results", "Declaration of Conflicting Interests"))
  expect_match(x, "METHOD AND NOTES: The authors declare no conflict of interest.\n\nREST OF THE ARTICLE", fixed = TRUE)
  expect_match(x, "Memory matters. We tested 20 observers.", fixed = TRUE)
  # sentences about who was studied come first when there is no room for all
  x <- input(c(rep(paste("Theory", long), 3), "We tested 20 observers.", "None."), c(rep("Introduction", 3), "Results", "Declaration of Conflicting Interests"))
  expect_match(x, "We tested 20 observers.", fixed = TRUE)
  # enough text on the method: nothing is added
  x <- input(c("Memory matters.", long), c("Introduction", "Method"))
  expect_no_match(x, "REST OF THE ARTICLE", fixed = TRUE)
  expect_no_match(x, "Memory matters.", fixed = TRUE)
})

test_that("LLM: paid participants beside an open dataset, and approval of the manuscript (#961)", {
  .local_ethics_llm()
  paper <- ds_paper(body = c("Participants were recruited online and were paid $2.", "We also analyzed the World Values Survey.",
                             "All authors approved the final version of the manuscript."), header = "Participants")
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(list(origin = "open")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$data_source, "own")
  expect_equal(mo$summary_table$llm_origin, "open")
  expect_match(mo$report, "so we still expect a statement about them", fixed = TRUE)
  expect_no_match(mo$report, "It also judged that a statement is needed", fixed = TRUE)

  answer <- list(statement = "approval", statement_quote = "All authors approved the final version of the manuscript.")
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(answer), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$traffic_light, "red")
  expect_false(mo$summary_table$ethics_approved)
  expect_match(mo$report, "and found none", fixed = TRUE)
})

test_that("LLM: red only when the rules and the LLM agree on people's data of the authors' own", {
  .local_ethics_llm()
  paper <- ds_paper(body = own_data, header = "Participants")
  # records, animals, samples, and an origin the LLM cannot tell: to check
  for (answer in list(list(origin = "records"), list(studied = "vertebrates"), list(studied = "human_samples"), list(origin = "unclear"))) {
    testthat::local_mocked_bindings(chat = .mock_ethics_chat(answer), .package = "ellmer")
    mo <- module_run(paper, "ethics_check")
    expect_equal(mo$traffic_light, "yellow", info = paste(answer))
    expect_equal(mo$summary_table$ethics_flag, "yellow", info = paste(answer))
    expect_match(mo$summary_text, "1 of 1 paper might need an ethics statement", fixed = TRUE)
    expect_match(mo$report, "This report is uncertain", fixed = TRUE)
  }

  # a red and a paper that needs no statement in one list
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(), .package = "ellmer")
  papers <- paperlist(paper, ds_paper(body = "Memory is a topic of debate.", header = "Introduction"))
  mo <- module_run(papers, "ethics_check")
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$summary_table$ethics_flag, c("red", NA))

  # without an LLM never red
  mo <- module_run(paper, "ethics_check", llm = FALSE)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$ethics_flag, "yellow")
})

test_that("LLM: a sentence of the paper is shown, or the parts that the LLM read", {
  .local_ethics_llm()
  text <- c("Se realizaron entrevistas semiestructuradas con doce profesores de la universidad.",
            "Los participantes completaron un cuestionario sobre su experiencia docente.")
  paper <- ds_paper(body = rep(text, 6), header = "M\u00e9todo", title = "Impacto de la docencia en doce profesores")

  # words that are not in the paper word for word (here translated): the closest sentence
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(
    list(data_quote = "entrevistas semiestructuradas with twelve profesores of the universidad")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_true(mo$llm_answers$data_quote_closest)
  expect_match(mo$report, "based this on words such as \"entrevistas semiestructuradas with twelve profesores of the universidad\". These are not in the paper word for word. This is the sentence of the paper closest to them:\n\n> Se realizaron entrevistas", fixed = TRUE)
  expect_no_match(mo$report, "the sentences below", fixed = TRUE)

  # words that are like no sentence of the paper: the words themselves
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(list(data_quote = "the authors interviewed twelve teachers")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_equal(mo$llm_answers$data_quote, "")
  expect_equal(mo$llm_answers$data_quote_model, "the authors interviewed twelve teachers")
  expect_match(mo$report, "based this on words such as \"the authors interviewed twelve teachers\". We could not find these words, or a sentence like them, in the parts of the paper that it read (the title and the method part with its notes), so please check them.", fixed = TRUE)
  expect_no_match(mo$report, "the sentences below", fixed = TRUE)

  # no words: the parts that the LLM read
  testthat::local_mocked_bindings(chat = .mock_ethics_chat(list(data_quote = "")), .package = "ellmer")
  mo <- module_run(paper, "ethics_check")
  expect_match(mo$report, "We cannot show a sentence of the paper for this: the language model did not point to one. It read the title and the method part with its notes.", fixed = TRUE)
  expect_no_match(mo$report, "the sentences below", fixed = TRUE)
  expect_no_match(mo$report, "the answer of a language model", fixed = TRUE)

  # red needs a sentence that can be shown: the search rules find none in a
  # paper they class by its structure alone
  expect_equal(.ethics_closest("too few", "TITLE: a\n\nABSTRACT: \n\nMETHOD AND NOTES: Some sentence of the method part."), "")
  expect_equal(.ethics_closest("children were tested online by their parents",
                               "TITLE: a\n\nABSTRACT: \n\nMETHOD AND NOTES: We thank the lab. Children were tested at home by their parents.\n\nOTHER SENTENCES: Nothing | Else here to see"),
               "Children were tested at home by their parents.")
})
