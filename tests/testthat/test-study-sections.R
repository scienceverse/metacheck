test_that("study_sections", {
  mk <- function(headers, types = rep("method", length(headers)), text = NULL) {
    paper <- demopaper()
    paper$section <- data.frame(
      section_id = seq_along(headers), header = headers, level = 1L,
      parent_section_id = NA_integer_, section_type = types
    )
    if (is.null(text)) text <- rep("Some text.", length(headers))
    paper$text <- data.frame(
      text = text, text_id = seq_along(text), paragraph_id = seq_along(text),
      section_id = seq_along(text)
    )
    paper
  }

  expect_equal(nrow(study_sections(bad_arg <- NULL)), 0)

  # a header starts a study, the sections after it follow, a general
  # discussion ends it
  s <- study_sections(mk(c("Introduction", "Study 1", "Method", "Results",
                           "Discussion", "Theory for the second study",
                           "Study 2: A replication", "Method (Study 2)",
                           "Discussion", "General Discussion", "References")))
  expect_equal(s$study, c(NA, "ex1", "ex1", "ex1", "ex1", NA,
                          "ex2", "ex2", "ex2", NA, NA))
  expect_equal(s$how, c("before", "header", "inherit", "inherit", "inherit",
                        "between", "header", "header", "inherit", "general",
                        "general"))

  # the forms of a header that names a study
  code <- function(x) as.character(metacheck:::.study_header_code(x))
  expect_equal(code("2.1 Experiment 2a: Replication"), "ex2a")
  expect_equal(code("2 Study one"), "ex1")
  expect_equal(code("Experiment II"), "ex2")
  expect_equal(code("Experiment #3"), "ex3")
  expect_equal(code("Results of Experiment 3"), "ex3")
  expect_equal(code("Novel tank test (Experiment 1)"), "ex1")
  expect_equal(code("Experiments 1a and 1b"), c("ex1a", "ex1b"))
  expect_equal(code("Simulation Study 1: path model"), "sim1")
  expect_equal(code("Pilot study"), "pilot")
  # headers that name no study of the paper
  expect_equal(code("Differences from Experiment 1"), character(0))
  expect_equal(code("Comparison of Study 1 and Study 2"), character(0))
  expect_equal(code("Overview of Studies 1-3"), character(0))
  expect_equal(code("Experiments 1 and 2 Compared."), character(0))
  expect_equal(code("Experiment 2 of Kosch et al. (2022)"), character(0))
  expect_equal(code("Study design and participants"), character(0))
  expect_equal(code("The current study"), character(0))

  # the first study has no header of its own
  s <- study_sections(mk(c("Introduction", "Method", "Results", "Experiment 2",
                           "Method", "General Discussion"),
                         c("intro", "method", "results", "method", "method",
                           "discussion")))
  expect_equal(s$study, c(NA, "ex1", "ex1", "ex2", "ex2", NA))
  expect_equal(s$how[2], "implied")

  # a main study inside a numbered study is a part of it
  s <- study_sections(mk(c("Study 1", "Pretest", "Main study", "Study 2")))
  expect_equal(s$study, c("ex1", "ex1", "ex1", "ex2"))

  # a paper ordered by part
  s <- study_sections(mk(c("Method", "Study 1", "Study 2", "Results",
                           "Study 1", "Study 2", "Discussion")))
  expect_equal(s$study, c(NA, "ex1", "ex2", NA, "ex1", "ex2", NA))

  # no header names a study: paragraphs that open with the name of a study
  s <- study_sections(mk(c("Introduction", "Method", "Results", "Method",
                           "Results"),
                         text = c("We report Experiment 1 and Experiment 2.",
                                  "Experiment 1. Forty people took part.",
                                  "People were faster.",
                                  "Experiment 2. Sixty people took part.",
                                  "People were slower.")))
  expect_equal(s$study, c(NA, "ex1", "ex1", "ex2", "ex2"))

  # a section under a numbered study whose first sentence opens with the
  # next study starts that study, when no header does
  s <- study_sections(mk(c("Introduction", "Study 1", "Method", "Results",
                           "Method", "Results", "General Discussion"),
                         text = c("We report two studies.", "Overview.",
                                  "Forty people took part.",
                                  "People were faster.",
                                  "In Study 2, sixty people took part.",
                                  "People were slower.", "Both studies.")))
  expect_equal(s$study, c(NA, "ex1", "ex1", "ex1", "ex2", "ex2", NA))
  expect_equal(s$how[5:6], c("text", "text"))
  # not when the sentence names two studies, and not when a header that
  # follows starts that study
  s <- study_sections(mk(c("Introduction", "Study 1", "Method", "Results",
                           "Discussion", "Study 2", "Method"),
                         text = c("We report two studies.", "Overview.",
                                  "Forty people took part.",
                                  "In Study 1 and 2 people were faster.",
                                  "In Study 2, we test this again.",
                                  "Overview.", "Sixty people took part.")))
  expect_equal(s$study, c(NA, "ex1", "ex1", "ex1", "ex1", "ex2", "ex2"))

  # a paper with one study
  s <- study_sections(mk(c("Introduction", "Method", "Results")))
  expect_true(all(is.na(s$study)))
  expect_true(all(s$how == "none"))
})

test_that("study_paragraphs", {
  paper <- demopaper()
  paper$section <- data.frame(
    section_id = 1:4, header = c("Method", "Study 1", "Study 2", "General Discussion"),
    level = 1L, parent_section_id = NA_integer_, section_type = "method"
  )
  paper$text <- data.frame(
    text = c("We report Study 1 and Study 2.",
             "For Study 2, a power analysis gave 80 participants.",
             "Forty people took part.", "Sixty people took part.",
             "Study 1 and Study 2 agree."),
    text_id = 1:5, paragraph_id = c(1, 2, 1, 1, 1), section_id = c(1, 1, 2, 3, 4)
  )
  s <- study_paragraphs(paper)
  expect_equal(s$study, c(NA, "ex2", "ex1", "ex2", NA))
  expect_equal(s$how[2], "mention")
  expect_equal(nrow(study_paragraphs(bad_arg <- NULL)), 0)
})

test_that("study codes are written in words for a report", {
  label <- asNamespace("metacheck")$.study_label
  expect_equal(label(c("ex1", "ex2a", "ex1a+ex1b", "ex1+ex2+ex3", "pilot1", "pilot",
                       "sim2", "main", "followup", NA)),
               c("Study 1", "Study 2a", "Studies 1a and 1b", "Studies 1, 2 and 3",
                 "Pilot 1", "Pilot", "Simulation 2", "Main study", "Follow-up", NA))
  expect_equal(label("pilot+ex1"), "Pilot and Study 1")
  expect_equal(label(character(0)), character(0))
})
