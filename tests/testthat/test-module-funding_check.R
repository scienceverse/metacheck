test_that("a contributor named Grant is not a funding heading", {
  credit <- "Grant Taylor: methodology, funding acquisition."
  funded <- "Grant Taylor was supported by the Science Foundation, grant 4155."
  p <- test_paper(c(credit, funded))
  p$section$section_type <- "author_contributions"
  p$author <- data.frame(author_id = 1L, given = "Grant", family = "Taylor")
  expect_equal(module_run(p, "funding_check")$table$text, funded)
  expect_equal(p$text$text, c(credit, funded))
})

test_that("funding_check with two funding title lines (U103)", {
  # the if() on a vector of title lines stopped the module for the whole list
  llm_use(FALSE)
  txt <- c("Funding", "This work was supported by NWO grant 123.", "Funding:", "None.")
  mo <- suppressMessages(module_run(test_paper(text = txt), "funding_check"))
  expect_match(mo$table$text, "supported by NWO grant 123", fixed = TRUE)
  expect_false(grepl("NA", mo$table$text, fixed = TRUE))
})

test_that("funding_check synonyms match, and the reference list starts at a sentence that begins with its title (U104)", {
  # "Ffoundation", "L(?i)terature" and "B(?i)ibliograpy" never matched, and
  # any sentence ending in "References <Capital>" was taken as the start
  env <- asNamespace("metacheck")
  s <- env$.create_synonyms()
  expect_true(any(grepl(paste(s$foundation, collapse = "|"), "Gates Foundation", perl = TRUE)))
  expect_true(any(grepl(paste(s$References, collapse = "|"), "Bibliography", perl = TRUE)))
  art <- c("Intro.", "References", "Smith 2020.", "Appendix: see the References Section.")
  expect_equal(env$.where_refs_txt(art), 2L)
})

test_that("funding_check, overinclusive, favours acknowledgment sections (U105)", {
  # the favoured types had only the British spelling "acknowledgement"
  p <- test_paper(c("This study was funded by the NSF grant 123.",
                    "This research was supported by NIH grant 456."))
  p$text$section_id <- c(0, 1)
  p$section <- dplyr::bind_rows(p$section, p$section)
  p$section$section_id <- c(0, 1)
  p$section$section_type <- c("intro", "acknowledgment")
  # of the sentences only the looser search finds, those in such a section are
  # kept when there are any
  env <- asNamespace("metacheck")
  expect_equal(env$.funding_overinclusive(p)$text, "This research was supported by NIH grant 456.")
  # the looser search also gives every sentence the normal search finds (#719)
  mo <- module_run(p, "funding_check", overinclusive = TRUE)
  expect_setequal(mo$table$text, c("This research was supported by NIH grant 456.",
                                   "This study was funded by the NSF grant 123."))
})

test_that("funding_check, overinclusive, has the steps of the normal search (M-10)", {
  # the looser search finds a sentence the normal search does not
  p <- test_paper("We thank the foundation for its support of the authors.")
  expect_equal(module_run(p, "funding_check")$traffic_light, "red")
  mo <- module_run(p, "funding_check", overinclusive = TRUE)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$summary_table$funding_source, "text")

  # the funders an article declares count, as in the normal search
  p <- read(test_path("fixtures", "formats", "wiley_cases.xml"))
  mo <- module_run(p, "funding_check", overinclusive = TRUE)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$funders$funder, "Test Research Council")

  # the paper that was green for funding_check and red for funding_check_oi
  p <- read(test_path("fixtures", "bibr12", "full.json"))
  expect_equal(module_run(p, "funding_check")$traffic_light, "green")
  expect_equal(module_run(p, "funding_check", overinclusive = TRUE)$traffic_light, "green")

  expect_error(module_run(p, "funding_check_oi"))
})

test_that("funding_check: the funders a publisher's XML declares", {
  # declared funders count as a funding statement, with their registry DOI
  # and award numbers
  p <- read(test_path("fixtures", "formats", "wiley_cases.xml"))
  mo <- module_run(p, "funding_check")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$funders$funder, "Test Research Council")
  expect_equal(mo$funders$funder_doi, "10.13039/501100000270")
  expect_equal(mo$funders$award_ids[[1]], c("TRC-1", "TRC-2"))
  expect_equal(mo$summary_table$funder_n, 1L)
  expect_equal(mo$summary_table$award_n, 2L)
  expect_true(mo$summary_table$funding_found)

  # declared funders and no sentence about funding: still found
  p$text <- p$text[!grepl("Council|TRC", p$text$text), ]
  p$info$funding_statement <- NA_character_
  mo <- module_run(p, "funding_check")
  expect_equal(mo$traffic_light, "green")
  expect_match(mo$summary_text, "metadata names its funders")
  expect_equal(mo$summary_table$funding_source, "metadata")

  # a paper read from a PDF has no funding table
  g <- read(demofile("xml"))
  mo <- module_run(g, "funding_check")
  expect_equal(nrow(mo$funders), 0)
  expect_equal(mo$summary_table$funder_n, 0L)
})

test_that("funding_check: where the answer is from", {
  # a sentence about funding and declared funders
  p <- read(test_path("fixtures", "formats", "jats_cases.xml"))
  expect_equal(module_run(p, "funding_check")$summary_table$funding_source, "both")
  # the Wiley article names its funder in the metadata and in a note with
  # "Grant/Award Number:", which is found as the statement since #719 (the
  # sentence search did not find it, so the source was "metadata")
  p <- read(test_path("fixtures", "formats", "wiley_cases.xml"))
  mo <- module_run(p, "funding_check")
  expect_equal(mo$table$text, "Test Research Council, Grant/Award Number: TRC-1")
  expect_equal(mo$summary_table$funding_source, "both")
  expect_equal(mo$traffic_light, "green")
  # a paper read from a PDF: the text alone, or nothing
  g <- test_paper("This research was supported by NIH grant 456.")
  expect_equal(module_run(g, "funding_check")$summary_table$funding_source, "text")
  expect_true(is.na(module_run(read(demofile("xml")), "funding_check")$summary_table$funding_source))
})

test_that("funding_check: a notice about another article is na also with funding text (E-13a)", {
  # the text of a correction corrects the funding statement of the article it
  # is about; it got green
  p <- test_paper(c("In the original article, the funding statement was incomplete.",
                    "The correct statement is: This research was funded by the Dutch Research Council (NWO), grant 452-17-013."))
  expect_equal(module_run(p, "funding_check")$traffic_light, "green")
  p$info$article_type <- "correction"
  mo <- module_run(p, "funding_check")
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "this is a correction notice", ignore.case = TRUE)
  # what was found is still given
  expect_true(mo$summary_table$funding_found)
  expect_match(mo$table$text, "NWO", fixed = TRUE)
  expect_true(any(grepl("NWO", mo$report, fixed = TRUE)))

  # funders the notice's metadata declares: na too
  w <- read(test_path("fixtures", "formats", "wiley_cases.xml"))
  w$info$article_type <- "retraction"
  expect_equal(module_run(w, "funding_check")$traffic_light, "na")
})

test_that("funding_check: the notice rule holds for each paper of a list (E-13b)", {
  notice <- function(txt, id) {
    p <- test_paper(txt); p$paper_id <- id; p$info$article_type <- "correction"; p
  }
  article <- function(txt, id) { p <- test_paper(txt); p$paper_id <- id; p }
  fund <- "This research was funded by the Dutch Research Council (NWO), grant 452-17-013."
  # two notices without a statement: "na", as one notice is; it was red
  mo <- module_run(paperlist(notice("Table 1 was wrong.", "n1"), notice("Table 2 was wrong.", "n2")),
                   "funding_check")
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_table$notice, c("a correction notice", "a correction notice"))
  # two notices with funding text: "na"; it was green
  mo <- module_run(paperlist(notice(fund, "n1"), notice(fund, "n2")), "funding_check")
  expect_equal(mo$traffic_light, "na")
  # the funding text of a notice does not make a list green: the article
  # without a statement decides; it was green
  mo <- module_run(paperlist(notice(fund, "n1"), article("We ran a study.", "a1")), "funding_check")
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$summary_text, "No funding statement was detected.")
  expect_true(any(grepl("Not counted: 1 paper is a notice", mo$report, fixed = TRUE)))
  # an article with a statement: green, as before
  mo <- module_run(paperlist(notice("Table 1 was wrong.", "n1"), article(fund, "a1")), "funding_check")
  expect_equal(mo$traffic_light, "green")
})

test_that("funding_check finds the standard statements of no funding and of open access funding (#768)", {
  note <- function(s) test_paper(text = c("Author note", "Correspondence concerning this article should be addressed to A. Author.", s))
  found <- function(s) module_run(note(s), "funding_check")$traffic_light == "green"
  # the ICMJE / BMJ / Elsevier wording, MDPI, Springer Nature, APA author notes
  expect_true(found("This research received no specific grant from any funding agency in the public, commercial, or not-for-profit sectors."))
  expect_true(found("This research did not receive any specific grant from funding agencies in the public, commercial, or not-for-profit sectors."))
  expect_true(found("This research received no external funding."))
  expect_true(found("The authors did not receive support from any organization for the submitted work."))
  expect_true(found("The authors did not receive any sponsorship to carry out the research reported in the present manuscript."))
  expect_true(found("This study was not funded."))
  expect_true(found("The study was conducted without external funding."))
  expect_true(found("We have no funding to disclose."))
  expect_true(found("Open access funding provided by Eindhoven University of Technology."))
  # not about the funding of the study
  expect_false(found("Participants did not receive any feedback on their performance."))
  expect_false(found("The control group did not receive any training."))
  expect_false(found("Children without any siblings were excluded."))
})

# a paper with a first section "Method" and a second section under `header`
fund_section_paper <- function(header, paragraphs) {
  p <- test_paper(c("We ran a study.", paragraphs))
  p$text$section_id <- c(1, rep(2, length(paragraphs)))
  p$text$paragraph_id <- c(1, seq_along(paragraphs) + 1)
  p$section <- dplyr::tibble(section_id = 1:2, header = c("Method", header),
                             parent_section_id = NA_integer_,
                             section_type = "unknown", classification_score = 0)
  p
}

test_that("funding_check reads the statement under a heading that names funding (#719)", {
  llm_use(FALSE)
  run <- function(header, paragraphs, ...) suppressMessages(module_run(fund_section_paper(header, paragraphs), "funding_check", ...))
  # the words about funding are only in the heading
  mo <- run("Funding", c("None.", "Publisher's note: maps."))
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, "Funding None.")
  expect_equal(mo$summary_table$funding_source, "text")
  expect_equal(run("Funding", "None.", overinclusive = TRUE)$traffic_light, "green")
  expect_equal(run("Funding", "Ghent University 01P05517.")$traffic_light, "green")
  # a heading whose letters the reading of the PDF split
  expect_equal(run("F U N D I N G", "None.")$traffic_light, "green")
  expect_equal(run("Financial support", "None.")$traffic_light, "green")
  # a heading that names funding and another statement: the paragraph must be
  # about funding, or say that there is nothing to state
  expect_equal(run("Conflict of Interest and Funding", "None.")$traffic_light, "green")
  expect_equal(run("Conflict of Interest and Funding", "Ghent University grant 01P05517.")$traffic_light, "green")
  expect_equal(run("Conflict of Interest and Funding", "The authors declare no conflict of interest.")$traffic_light, "red")
  expect_equal(run("Acknowledgements and Funding", "We are grateful to Jo Smith for comments.")$traffic_light, "red")
  # headings that are not those of a funding statement
  expect_equal(run("Funding acquisition", "A. Author.")$traffic_light, "red")
  expect_equal(run("How the funding of science changed", "It changed a lot.")$traffic_light, "red")
  expect_equal(run("Conflict of Interest", "None.")$traffic_light, "red")
  # a statement the sentence search finds is not given twice
  mo <- run("Funding", "This research was supported by NIH grant 456.")
  expect_equal(nrow(mo$table), 1)
  # a statement elsewhere in the paper is kept next to the section's
  p <- fund_section_paper("Funding", "See the acknowledgements.")
  p$text$text[1] <- "This research was supported by NIH grant 456."
  mo <- suppressMessages(module_run(p, "funding_check"))
  expect_equal(nrow(mo$table), 2)
  expect_true(any(grepl("NIH grant 456", mo$table$text, fixed = TRUE)))
})

test_that("funding_check: a list of author roles is not a funding statement (#719)", {
  credit <- c("Author contributions", "A. Author: Conceptualization, Funding acquisition, Writing.",
              "B. Author: Funding Acquisition, Project administration, Supervision of the study.")
  expect_equal(module_run(test_paper(credit), "funding_check")$traffic_light, "red")
  expect_equal(module_run(test_paper(credit), "funding_check", overinclusive = TRUE)$traffic_light, "red")
  # a statement next to the roles is still found, and only the statement
  mo <- module_run(test_paper(c(credit, "This research was supported by NIH grant 456.")), "funding_check")
  expect_equal(mo$table$text, "This research was supported by NIH grant 456.")
})

test_that("funding_check finds more wordings of no funding and of funding (#719)", {
  note <- function(s) test_paper(text = c("Author note", "Correspondence concerning this article should be addressed to A. Author.", s))
  found <- function(s, ...) module_run(note(s), "funding_check", ...)$traffic_light == "green"
  # no funding
  expect_true(found("There is no funding."))
  expect_true(found("There was no external funding for this project."))
  expect_true(found("No funding was involved."))
  expect_true(found("No specific funding was received for this study."))
  expect_true(found("Authors state no funding involved."))
  expect_true(found("The authors report no sources of funding."))
  expect_true(found("This work was not supported by any specific funding."))
  expect_true(found("The authors declare no conflict of interest and no funding."))
  expect_true(found("The author has no funding to report."))
  expect_true(found("We have not received any funding for this work."))
  # funding
  expect_true(found("We thank the Templeton Foundation for funding."))
  expect_true(found("The authors thank the university for financial support."))
  expect_true(found("D.L. acknowledges financial support from the Dutch Research Council."))
  expect_true(found("The Economic and Social Research Council supported this research."))
  expect_true(found("This work was made possible by a grant from the John Templeton Foundation."))
  expect_true(found("Funding was provided by USGS."))
  expect_true(found("Funding was provided by USGS.", overinclusive = TRUE))
  # not statements about the funding of the study
  expect_false(found("There is little or no funding for replication studies."))
  expect_false(found("We found no support for this hypothesis."))
  expect_false(found("We thank our colleagues for their support."))
  expect_false(found("Social support was provided by peers."))
  expect_false(found("The data supported the hypothesis of this research."))
})

test_that("funding_check, overinclusive: the word support alone is not about funding (#719)", {
  found <- function(s) module_run(test_paper(s), "funding_check", overinclusive = TRUE)$traffic_light == "green"
  expect_false(found("This replication supports the conclusions of the original study."))
  expect_false(found("Additional supporting information can be found online for this article."))
  expect_true(found("This study was carried out with support from the city of Eindhoven."))
  expect_true(found("The authors received financial support."))
})

test_that("funding_check uses the funding statement an article declares (#719)", {
  # the statement of a publisher's XML, in a wording the sentence search does
  # not find, and no declared funders
  p <- test_paper("We ran a study.")
  p$info$funding_statement <- "The Wellcome Trust (1234) paid for the scanner time."
  mo <- module_run(p, "funding_check")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, "The Wellcome Trust (1234) paid for the scanner time.")
  expect_equal(mo$summary_table$funding_source, "metadata")
  expect_equal(mo$summary_text, "A funding statement was detected.")
  expect_equal(module_run(p, "funding_check", overinclusive = TRUE)$traffic_light, "green")
  # a sentence found in the text is not replaced by it
  p <- test_paper("This research was supported by NIH grant 456.")
  p$info$funding_statement <- "Supported by NIH grant 456."
  mo <- module_run(p, "funding_check")
  expect_equal(mo$table$text, "This research was supported by NIH grant 456.")
  expect_equal(mo$summary_table$funding_source, "both")
})

test_that("funding_check finds the sentence on the role of the funder and a list of awards (#719)", {
  found <- function(s) module_run(test_paper(s), "funding_check")$traffic_light == "green"
  expect_true(found("The funders had no role in study design, data collection and analysis, decision to publish, or preparation of the manuscript."))
  expect_true(found("The funding source had no involvement in the writing of the report."))
  expect_true(found("Australian Research Council, Grant/Award Number: DP0557022"))
  expect_true(found("The Amer Cultural Foundation, Finland, supported this work."))
  # a helper, not a funder
  expect_false(found("We thank Jo Smith, who supported the project as part of course requirements."))
  expect_false(found("The experimenter had no role in the assignment to conditions."))
})

test_that("funding_check finds thanks for money in other words, in both searches (#719)", {
  found <- function(s, ...) module_run(test_paper(s), "funding_check", ...)$traffic_light == "green"
  s1 <- "The authors express their appreciation to the Institute for Global Innovation for financially supporting this study."
  s2 <- "We thank the Research Foundation Flanders for the fellowship support."
  expect_true(found(s1)); expect_true(found(s1, overinclusive = TRUE))
  expect_true(found(s2)); expect_true(found(s2, overinclusive = TRUE))
  # help, not money
  expect_false(found("We are indebted to the teachers for their support."))
})

# a paper with a section per heading; texts: a character vector per section
fund_sections <- function(headers, texts, paragraphs = TRUE, type = "unknown") {
  p <- test_paper(unlist(texts))
  p$text$section_id <- rep(seq_along(texts), lengths(texts))
  p$text$paragraph_id <- if (paragraphs) seq_along(unlist(texts)) else p$text$section_id
  p$section <- dplyr::tibble(section_id = seq_along(headers), header = headers, parent_section_id = NA_integer_,
                             section_type = rep(type, length.out = length(headers)), classification_score = 0)
  p
}

test_that("funding_check: 'grant' inside another word or as a name is no grant", {
  llm_use(FALSE)
  found <- function(s) module_run(test_paper(s), "funding_check")$traffic_light == "green"
  for (s in c("The authors interviewed 20 immigrants.", "MIGRANT SUPPORT GROUPS IN JAPAN",
              "We thank Grant Smith for comments on a draft.", "Life Technologies, Grant Island, NY")) {
    expect_false(found(s), info = s)
  }
  for (s in c("Grant Agency of the Czech Republic 123", "W. T. Grant Foundation funded this work.",
              "Grant No. 123 to A.B.", "This work was supported by Grant Number 5R01.",
              "European Union Grant Horizon 2020 number 1234", "Grant Norte-01-0145-FEDER-000001 to J.S.")) {
    expect_true(found(s), info = s)
  }
})

test_that("funding_check: support by evidence, and scholars, are no funding", {
  llm_use(FALSE)
  found <- function(s, ...) module_run(test_paper(s), "funding_check", ...)$traffic_light == "green"
  for (s in c("The validity of self-reports is also supported by neuroscientific evidence.",
              "Support for the idea of strategic task selection is also provided by studies of older adults.",
              "The authors argue that scholars should test this theory.",
              "The authors searched PubMed and Google Scholar.")) {
    expect_false(found(s), info = s)
  }
  expect_true(found("The study was supported by the Data Science Lab."))
  expect_true(found("This study was supported by Pfizer and analysed by data managers of the hospital."))
  # the looser search asks for "support for" the work, or for money
  expect_false(found("Three studies provide support for our interpretation.", overinclusive = TRUE))
  expect_true(found("We thank the university for support for this study.", overinclusive = TRUE))
  expect_true(found("Support for M.P. was provided by a fellowship to the author.", overinclusive = TRUE))
})

test_that("funding_check: the Declaration of Helsinki is no disclosure of funding", {
  llm_use(FALSE)
  s <- "The study was conducted in line with the Declaration of Helsinki, and participants had access to support."
  expect_equal(module_run(test_paper(s), "funding_check")$traffic_light, "red")
  expect_equal(module_run(test_paper("Disclosure of funding: None."), "funding_check")$traffic_light, "green")
})

test_that("funding_check: a section on the role of the funder is a statement", {
  llm_use(FALSE)
  for (h in c("Role of the funding source", "Role of the Funder/Sponsor")) {
    p <- fund_sections(c("Method", h), list("We ran a study.", "The sponsors were not involved in the study."))
    expect_equal(module_run(p, "funding_check")$table$text, paste(h, "The sponsors were not involved in the study."))
  }
})

test_that("funding_check, overinclusive, favours an appendix as it did an annex", {
  p <- fund_sections(c("Intro", "Appendix"), list("This study was funded by the NSF grant 123.",
                                                  "This research was supported by NIH grant 456."),
                     type = c("intro", "appendix"))
  expect_equal(metacheck:::.funding_overinclusive(p)$text, "This research was supported by NIH grant 456.")
})

test_that("funding_check counts a funder with several awards once", {
  llm_use(FALSE)
  p <- test_paper("We ran a study.")
  p$funding <- data.frame(paper_id = p$paper_id, funder = c("National Institutes of Health", "National Institutes of Health", "Wellcome"),
                          funder_doi = NA_character_)
  p$funding$award_ids <- list("R01 1", "R01 2", "W3")
  mo <- module_run(p, "funding_check")
  expect_equal(mo$summary_table$funder_n, 2)
  expect_equal(mo$summary_table$award_n, 3)
  expect_match(paste(mo$report, collapse = " "), "2 funders named in the article's metadata", fixed = TRUE)
})
