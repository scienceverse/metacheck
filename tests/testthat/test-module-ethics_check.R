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
    expect_match(mo$report, "open resource, which usually needs no ethics statement", fixed = TRUE)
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
  expect_match(mo$report, "we could not tell whether these data need an ethics statement", fixed = TRUE)
  expect_match(mo$report, "UK Biobank or NHANES", fixed = TRUE)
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

test_that("institution-prefixed boards require approval wording", {
  papers <- paperlist(
    test_paper("All protocols were approved by the ABCIACUC."),
    test_paper("Recruitment was approved by XYZIRB-14."),
    test_paper("The ABCIACUC data file contained dates."),
    test_paper("The release was approved by ABCIRBsoftware.")
  )
  mo <- module_run(papers, "ethics_check")
  expect_equal(mo$summary_table$ethics_approved, c(TRUE, TRUE, FALSE, FALSE))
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
    test_paper("The current research was performed in compliance with ethical guidelines at the Faculty of Psychology, University of Bergen."),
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

test_that("ethics_check: 'Not applicable.' under an ethics heading is a statement", {
  # found as "Ethics approval: Not applicable." in one sentence, and missed
  # when the heading was a section of its own
  p <- ds_paper(body = "Not applicable.", header = "Ethics approval and consent to participate")
  mo <- module_run(p, "ethics_check")
  expect_true(mo$summary_table$ethics_approved)
  expect_equal(mo$summary_table$ethics_source, "text")
  expect_equal(mo$summary_table$ethics_statements[[1]],
               "Ethics approval and consent to participate: Not applicable.")
  for (h in c("ETHICS APPROVAL STATEMENT", "Ethical approval:", "Institutional Review Board Statement",
              "Ethics and Consent", "Ethics", "Ethics Committee Approval", "Ethics clearance",
              "Ethics declarations", "Ethics review", "Ethical permission", "IRB approval", "IRB statement")) {
    for (s in c("Not applicable.", "N/A", "None.")) {
      mo <- module_run(ds_paper(body = s, header = h), "ethics_check")
      expect_true(mo$summary_table$ethics_approved, info = paste(h, s))
    }
  }
  for (s in c("Not required.", "Not needed.", "Not necessary.", "N.A.", "NA", "N/A (review article).", "None required.",
              "This article does not contain any studies with human participants or animals.",
              "No human or animal samples were used.",
              "None required, as the study is model based in vitro.")) {
    mo <- module_run(ds_paper(body = s, header = "Ethics approval"), "ethics_check")
    expect_true(mo$summary_table$ethics_approved, info = s)
  }
  # two such answers in one paper: the first
  p <- ds_paper(abstract = "Not applicable.", body = "Not applicable.", header = "Institutional Review Board Statement")
  p$section$header[1] <- "Ethics approval"
  mo <- module_run(p, "ethics_check")
  expect_equal(mo$summary_table$ethics_statements[[1]], "Ethics approval: Not applicable.")
  # the same answer under another heading, and another sentence under this one
  for (h in c("Consent for publication", "Ethical considerations in artificial intelligence", "Funding")) {
    mo <- module_run(ds_paper(body = "Not applicable.", header = h), "ethics_check")
    expect_false(mo$summary_table$ethics_approved, info = h)
  }
  for (s in c("None of the participants withdrew.", "The authors have no conflicts of interest to disclose.")) {
    mo <- module_run(ds_paper(body = s, header = "Ethical statement"), "ethics_check")
    expect_false(mo$summary_table$ethics_approved, info = s)
  }
  # the initials of an author are not "N.A."
  mo <- module_run(ds_paper(body = "N. A., J. B., and C. D. collected the data.", header = "Ethics declarations"), "ethics_check")
  expect_false(mo$summary_table$ethics_approved)
  # an answer to another item of the section
  for (item in c("Consent for publication", "Conflict of interest")) {
    for (s in c("Not applicable.", "None.")) {
      mo <- module_run(ds_paper(body = c(item, s), header = "Ethics declarations"), "ethics_check")
      expect_false(mo$summary_table$ethics_approved, info = paste(item, s))
    }
  }
  # a whole sentence about people counts anywhere in the section
  s <- "This article does not contain any studies with human participants."
  mo <- module_run(ds_paper(body = c("Conflict of interest", "None.", s), header = "Ethics declarations"), "ethics_check")
  expect_equal(mo$summary_table$ethics_statements[[1]], paste("Ethics declarations:", s))
  # a statement in a sentence of its own comes first, and nothing is added to it
  p <- ds_paper(abstract = "This study was approved by the institutional review board.",
                body = "Not applicable.", header = "Ethics approval")
  mo <- module_run(p, "ethics_check")
  expect_equal(mo$summary_table$ethics_statements[[1]], "This study was approved by the institutional review board.")
  # data that the authors collected need an approval, or a reason why none was needed
  p <- ds_paper(abstract = "We recruited 40 patients at our clinic. All patients gave written informed consent.",
                body = "Not applicable.", header = "Ethics approval and consent to participate")
  mo <- module_run(p, "ethics_check")
  expect_equal(mo$summary_table$data_source, "own")
  expect_false(mo$summary_table$ethics_approved)
  expect_equal(mo$traffic_light, "yellow")
})

test_that("words about plots, plants and texts are not signs of research with people (#738)", {
  signs <- \(body, title = "Test Paper") module_run(ds_paper(body = body, title = title), "ethics_check")$summary_table
  not_people <- c("In total, we surveyed 59 transects, mapping over 700 plant populations.",
                  "Plots were randomly assigned to one of two treatments.",
                  "Forty-two extracted human teeth were randomly assigned to one of three groups.",
                  "Early flowering and prolific pollen production were seen in all plants.",
                  "The loss of water was compensated for by adding rain water.")
  for (s in not_people) expect_equal(signs(c(s, "Data were collected in June."))$data_source_signs, "", info = s)

  people <- c("We surveyed 523 Americans in June.",
              "We surveyed 1,000 individuals about their diets.",
              "We surveyed 310 veterans.",
              "We surveyed 200 Canadians in June.",
              "Fifty outpatients were randomly assigned to one of two groups.",
              "The data were collected via PROLIFIC.",
              "Seventy students were randomly assigned to one of two conditions.",
              "Twenty schools were randomly assigned to the programme or the waiting list.",
              "Forty newborns were randomly assigned to formula or breast milk.",
              "The study ran on Prolific and took ten minutes.",
              "They were compensated for their time.")
  for (s in people) expect_equal(signs(c(s, "Data were collected in June."))$data_source, "own", info = s)
  # animals are assigned at random, too
  expect_equal(signs(c("Fourteen female guppies were randomly assigned to one of two diets.",
                       "Data were collected in June."))$data_source, "own")

  # "Comments on" in a title, like "Comment on"
  body <- "Participants were asked to rate the words."
  expect_equal(signs(body, "Comments on the study of Smith")$data_source,
               signs(body, "Comment on the study of Smith")$data_source)
  expect_equal(signs(body, "The study of Smith: Comments on a debate")$data_source, "none")
  # but not comments that a study is about
  expect_equal(signs(body, "An analysis of student comments on peer feedback")$data_source, "own")
})

test_that("ethics_check: short names count only as written and near an ethics word", {
  own <- "Participants were recruited online and gave informed consent."
  found <- function(s, header = "Participants") {
    module_run(ds_paper(body = c(own, s), header = header), "ethics_check")$summary_table$ethics_approved
  }
  for (s in c("The study protocol was registered on 14 Dec 2020.",
              "IVD degeneration was graded on MRI by two radiologists.",
              "Health workers gave out information, education and communication (IEC) materials.",
              "The filter panel conformed to IEC 61260.",
              "We used an IEC-approved plug.",
              # a paper about papers, a game and a figure
              "Most of the research reviewed by Kahneman (2011) used student samples.",
              "The child placed the toy animals on the game board.",
              "The same animals as in panel B are shown.",
              "The animals used in the experiments of panel B are shown.")) {
    expect_false(found(s), info = s)
  }
  for (s in c("IEC clearance was obtained.",
              "APPROVED BY THE IEC OF THE HOSPITAL.",
              "Permission was given by the IEC (ref 12).",
              "O estudo foi aprovado pelo Comit\u00ea de \u00c9tica em Pesquisa.",
              "The Animal Health and Welfare Board agreed.",
              "The protocol was approved by the DEC and the IvD of the university.",
              "This research was reviewed by the University of X.",
              "Experiments were approved by the University of Oxford Animal Welfare and Ethical Review Body.",
              "El estudio fue aprobado por el Comit\u00e9 de \u00c9tica de la Universidad de Valencia.",
              "Procedures were in line with the Administrative Panel on Laboratory Animal Care of Stanford.",
              "The work was permitted by the Board for Animal Experiments.",
              "The Animal Care and Use Review Board permitted the work.")) {
    expect_true(found(s), info = s)
  }
})

test_that("ethics_check: a statement under an ethics heading need not say ethics", {
  own <- "We recruited 40 patients at our clinic. All patients gave written informed consent."
  s <- "Approval was granted by the University of Leeds School of Psychology (ref. PSYC-123)."
  mo <- module_run(ds_paper(abstract = own, body = s, header = "Ethics approval"), "ethics_check")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$summary_table$ethics_statements[[1]], paste("Ethics approval:", s))
  cpp <- "The study received a favourable opinion from the Committee for the Protection of Persons."
  mo <- module_run(ds_paper(abstract = own, body = cpp, header = "Ethics statement"), "ethics_check")
  expect_equal(mo$traffic_light, "green")
  ministry <- "The study was authorised by the ministry of health."
  mo <- module_run(ds_paper(abstract = own, body = ministry, header = "Ethics approval"), "ethics_check")
  expect_equal(mo$traffic_light, "green")
  for (h in c("Ethical considerations", "Statement of Ethics", "Compliance with ethical standards")) {
    mo <- module_run(ds_paper(abstract = own, body = s, header = h), "ethics_check")
    expect_equal(mo$traffic_light, "green", info = h)
  }
  for (h in c("Informed consent", "Procedure")) {
    mo <- module_run(ds_paper(abstract = own, body = s, header = h), "ethics_check")
    expect_false(mo$summary_table$ethics_approved, info = h)
  }
  for (a in c("Not required.", "All participants gave informed consent.")) {
    mo <- module_run(ds_paper(abstract = own, body = a, header = "Ethics approval"), "ethics_check")
    expect_false(mo$summary_table$ethics_approved, info = a)
  }
})

test_that("ethics_check quotes future work only where it decided", {
  own <- "Participants were recruited online and gave informed consent."
  mo <- module_run(ds_paper(abstract = "Further analyses will be conducted in a later paper.",
                            body = own, header = "Participants"), "ethics_check")
  expect_equal(mo$summary_table$data_source_statements[[1]], own)
  # a protocol: the plan is what decides
  plan <- "Participants will be recruited from three schools."
  mo <- module_run(ds_paper(body = plan, header = "Participants"), "ethics_check")
  expect_equal(mo$summary_table$data_source, "own")
  expect_equal(mo$summary_table$data_source_statements[[1]], plan)
})

test_that("ethics_check: 'no new data' does not hide a study of patient records", {
  abstract <- "This retrospective cohort study used electronic health records."
  body <- c("We retrospectively reviewed the records of 412 patients treated at the university hospital.",
            "Consent was waived because the data were anonymised.", "No new data were generated for this study.")
  mo <- module_run(ds_paper(abstract = abstract, body = body), "ethics_check")
  expect_equal(mo$summary_table$data_source, "existing_records")
  expect_equal(mo$traffic_light, "yellow")
  # nor does it make a paper without signs of records one about people
  mo <- module_run(ds_paper(abstract = "This paper reviews theories of memory.", body = body[3]), "ethics_check")
  expect_equal(mo$summary_table$data_source, "none")
})
