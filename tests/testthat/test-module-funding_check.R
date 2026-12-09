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
  env <- new.env(parent = asNamespace("metacheck"))
  sys.source(metacheck:::module_find("funding_check"), envir = env)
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
  mo <- module_run(p, "funding_check", overinclusive = TRUE)
  expect_equal(mo$table$text, "This research was supported by NIH grant 456.")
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
  mo <- module_run(p, "funding_check")
  expect_equal(mo$traffic_light, "green")
  expect_match(mo$summary_text, "metadata names its funders")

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
  # the Wiley article names its funder in both the metadata and its Funding note (#719)
  p <- read(test_path("fixtures", "formats", "wiley_cases.xml"))
  mo <- module_run(p, "funding_check")
  expect_equal(mo$summary_table$funding_source, "both")
  expect_equal(mo$traffic_light, "green")
  # what the article declares in metadata wins when no funding sentence is in text
  p$text <- p$text[!grepl("Council|TRC", p$text$text), ]
  mo_meta <- module_run(p, "funding_check")
  expect_equal(mo_meta$summary_table$funding_source, "metadata")
  expect_equal(mo_meta$traffic_light, "green")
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
