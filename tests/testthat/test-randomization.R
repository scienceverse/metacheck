test_that("randomization_sentences exists", {
  expect_true(is.function(metacheck::randomization_sentences))
  expect_no_error(helplist <- help(randomization_sentences, metacheck))

  expect_error(randomization_sentences(bad_arg))
})

test_that("randomization_sentences finds 'randomised', skips negations, and keeps assignment next to random effects (U85)", {
  s <- c("Participants were randomised to two groups.",
         "The study was not randomized.",
         "Participants were randomly assigned to conditions, and the model had random intercepts.",
         "We used random effects for items.")
  r <- randomization_sentences(test_paper(s))
  expect_equal(r$text, s[c(1, 3)])
  # the columns of text_search()
  expect_true(all(c("text", "text_id", "paper_id") %in% names(r)))
})

test_that("randomization_sentences leaves out sampling and a randomized order", {
  s <- c("We drew a random sample of 200 students.",
         "The order of the trials was randomized.",
         "Each participant was allocated at random.",
         "Participants were randomly allocated to one of two arms.")
  r <- randomization_sentences(test_paper(s))
  expect_equal(r$text, s[4])
})

test_that("randomization_sentences gives no rows for a paper without such sentences, and works on a paper list", {
  none <- randomization_sentences(test_paper("We studied mood."))
  expect_equal(nrow(none), 0)

  p1 <- test_paper("Participants were randomly assigned to conditions.")
  p1$paper_id <- p1$info$paper_id <- "p1"
  p2 <- test_paper("We studied mood.")
  p2$paper_id <- p2$info$paper_id <- "p2"
  both <- randomization_sentences(paperlist(p1, p2))
  expect_equal(both$paper_id, "p1")
})

test_that("randomization_sentences leaves out a randomised order and randomized trials in general", {
  s <- c("The order of the blocks was randomised.", "Items were shown in a randomised order to all.",
         "Randomized trials have shown that it works.",
         "Evidence from randomised, double-blind, placebo-controlled trials is scarce.",
         "In order to compare them, participants were randomised to two groups.",
         "This was a two-arm randomised controlled trial.",
         "Patients were randomized in both trials.",
         "In both randomized studies, participants were randomly assigned to groups.",
         "Participants were randomised to groups in order to balance their age.",
         "We conducted two phase 1 randomized trials of the ring.",
         "We performed a meta-analysis of randomized trials.")
  expect_equal(randomization_sentences(test_paper(s))$text, s[5:10])
})
