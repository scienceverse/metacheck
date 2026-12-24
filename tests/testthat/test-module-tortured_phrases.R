test_that("tortured_phrases", {
  module <- "tortured_phrases"
  mods <- module_list()
  expect_true(module %in% mods$name)
  local_pps_list()

  paper <- demopaper()
  expect_no_error(mo <- module_run(paper, module))
  expect_equal(mo$traffic_light, "green")
  expect_equal(nrow(mo$table), 0)

  # no relevant text
  mo <- module_run(test_paper("We used the training data."), module)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$summary_text, "No sentences include words in the 'tortured phrases' database.")

  # 1 phrase: green, but listed
  txt <- c("We trained the model on the preparation data.", "Again, the preparation data were used.")
  mo <- module_run(test_paper(txt), module)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, txt)
  expect_equal(mo$summary_table$tortured_phrases, 1)
  expect_equal(mo$summary_text, "We found 2 sentences that include words in the 'tortured phrases' database.")
  expect_true(any(grepl("usually an ordinary use", mo$report)))
  expect_match(mo$report[1], "These sentences contain 1 phrase from the database.", fixed = TRUE)

  # a phrase across a comma is not counted
  mo <- module_run(test_paper("Material preparation, data collection and analysis were done by AB."), module)
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_text, "No sentences include words in the 'tortured phrases' database.")

  # 2 to 4 phrases: yellow
  txt <- c("We trained the model on the preparation data.",
           "The irregular woodland classifier was best.",
           "Again, the preparation data were used.")
  mo <- module_run(test_paper(txt), module)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$table$text, txt[c(1, 2, 3)])
  expect_equal(mo$table$tortured_phrase, c("preparation data", "irregular woodland", "preparation data"))
  expect_equal(mo$table$expected, c("training data", "random forest", "training data"))
  # different phrases are counted, not sentences
  expect_equal(mo$summary_table$tortured_phrases, 2)
  expect_equal(mo$summary_text, "We found 3 sentences that include words in the 'tortured phrases' database.")

  # 5 or more phrases: red
  txt <- c("We trained the model on the preparation data.",
           "The irregular woodland classifier was best.",
           "Counterfeit consciousness is growing.",
           "We used a component extraction step.",
           "The bosom disease cases were treated.")
  mo <- module_run(test_paper(txt), module)
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$summary_table$tortured_phrases, 5)

  # fingerprints with NOT and AND
  mo <- module_run(test_paper(c("The surface highlights were found.", "They were specular.")), module)
  expect_equal(mo$traffic_light, "green")
  mo <- module_run(test_paper("A profound learning model."), module)
  expect_equal(mo$traffic_light, "green")
  mo <- module_run(test_paper(c("A profound learning model.", "Deep learning is used.")), module)
  expect_equal(mo$table$tortured_phrase, "profound learning")

  # each paper of a list on its own
  p1 <- test_paper(c("We trained the model on the preparation data.", "The irregular woodland was best."))
  p1$paper_id <- "a"
  p2 <- test_paper("We used the training data.")
  p2$paper_id <- "b"
  mo <- module_run(paperlist(p1, p2), module)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(unique(mo$table$paper_id), "a")
  expect_equal(mo$summary_table$tortured_phrases[mo$summary_table$paper_id == "b"], 0)

  # 1 phrase in each of two papers is still green
  p2 <- test_paper("Counterfeit consciousness is growing.")
  p2$paper_id <- "b"
  p1 <- test_paper("We trained the model on the preparation data.")
  p1$paper_id <- "a"
  mo <- module_run(paperlist(p1, p2), module)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$summary_text, "We found 2 sentences that include words in the 'tortured phrases' database.")
})

test_that("tortured_phrases counts sentences and writes phrases as the paper does", {
  local_pps_list()
  # one sentence with two phrases is one sentence
  txt <- c("The Preparation Data and the IRREGULAR woodland were used.", "Nothing here.")
  mo <- module_run(test_paper(txt), "tortured_phrases")
  expect_equal(mo$table$tortured_phrase, c("Preparation Data", "IRREGULAR woodland"))
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_text, "We found 1 sentence that includes words in the 'tortured phrases' database.")
  expect_match(mo$report[1], "This sentence contains 2 different phrases from the database.", fixed = TRUE)
  expect_true(any(grepl("Phrase in the Database", mo$report, fixed = TRUE)))
  # a hyphen in the text is kept
  mo <- module_run(test_paper("We used Preparation-Data."), "tortured_phrases")
  expect_equal(mo$table$tortured_phrase, "Preparation-Data")
})

test_that("tortured_phrases writes punctuation in a phrase as usual", {
  local_pps_list(fingerprint = c('"china national knowledge internet (CNKI)"', '"exactness, review"', '"acid/base"'),
                 expected = c("China National Knowledge Infrastructure", "precision, recall", "acid/base"))
  txt <- c("We searched the China National Knowledge Internet (CNKI).",
           "We report exactness, review and F1.", "The acid/base balance.")
  mo <- module_run(test_paper(txt), "tortured_phrases")
  expect_equal(mo$table$tortured_phrase,
               c("China National Knowledge Internet (CNKI)", "exactness, review", "acid/base"))
  expect_equal(mo$traffic_light, "yellow")
})

test_that("tortured_phrases fails when the list cannot be downloaded", {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  testthat::local_mocked_bindings(pps_update = function() stop("offline"))
  mo <- suppressMessages(module_run(test_paper("The preparation data."), "tortured_phrases"))
  expect_equal(mo$traffic_light, "fail")
  expect_match(mo$summary_text, "could not be downloaded")

  # an empty paper does not need the list
  mo <- module_run(paper(), "tortured_phrases")
  expect_equal(mo$traffic_light, "na")
})

test_that("the report says where the list came from", {
  path <- local_pps_list()
  paper <- test_paper("We trained the model on the preparation data.")

  mo <- module_run(paper, "tortured_phrases")
  report <- paste(unlist(mo$report), collapse = " ")
  expect_match(report, "from the Problematic Paper Screener. New tortured phrases", fixed = TRUE)
  expect_no_match(report, "backup|daily copy")

  # metacheck's daily copy in the online snapshots
  df <- readRDS(path)
  attr(df, "source") <- "https://raw.githubusercontent.com/scienceverse/snapshots/data/databases/pps/tortured.csv"
  saveRDS(df, path)
  mo <- module_run(paper, "tortured_phrases")
  report <- paste(unlist(mo$report), collapse = " ")
  expect_match(report, "from metacheck's [daily copy](https://github.com/scienceverse/snapshots) of the Problematic Paper Screener's list", fixed = TRUE)

  # a list an older metacheck got from the former backup
  attr(df, "source") <- "https://raw.githubusercontent.com/scienceverse/problematic-paper-screener-backup/main/data/tortured.csv"
  saveRDS(df, path)
  mo <- module_run(paper, "tortured_phrases")
  report <- paste(unlist(mo$report), collapse = " ")
  expect_match(report, "its former [backup on GitHub]", fixed = TRUE)
})

test_that("a phrase in two fingerprints counts once, and a missing term is named", {
  local_pps_list(c("\"delicate information\"", "\"delicate information\" AND \"sensitive data\"", "\"raw walnut shell\"", "\"client delight\""),
                 c("sensitive data", "sensitive data", "???", "(?)"))
  mo <- module_run(test_paper(c("They shared delicate information.", "We kept sensitive data.")), "tortured_phrases")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$summary_table$tortured_phrases, 1)
  expect_match(mo$report[1], "This sentence contains 1 phrase from the database.", fixed = TRUE)
  expect_equal(lengths(regmatches(mo$report[2], gregexpr("They shared", mo$report[2]))), 1)

  mo <- module_run(test_paper(c("We report the raw walnut shell.", "It was a client delight.")), "tortured_phrases")
  expect_false(any(grepl("(?)", mo$report, fixed = TRUE)))
  expect_false(any(grepl("???", mo$report, fixed = TRUE)))
  expect_true(any(grepl("not given in the database", mo$report)))
})
