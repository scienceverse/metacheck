test_that("ref_accuracy counts crossref tier as no_doi and returns na when 0 checked (#529)", {
  p <- test_paper(text = c(
    "See Smith (2020) and Jones (2021).",
    "Smith, A. (2020). Study one. Journal A.",
    "Jones, B. (2021). Study two. Journal B."
  ))
  p$bib <- data.frame(
    bib_id = c(1L, 2L),
    text_id = c(2L, 3L),
    doi = c(NA_character_, NA_character_),
    title = c("Study one", "Study two"),
    year = c(2020L, 2021L),
    authors = c("Smith, A.", "Jones, B."),
    container = c("Journal A", "Journal B"),
    stringsAsFactors = FALSE
  )
  p$bib_match <- data.frame(
    bib_id = c(1L, 2L),
    doi = c("10.1234/smith2020", NA_character_),
    title = c("Study one", NA_character_),
    year = c(2020L, NA_integer_),
    container = c("Journal A", NA_character_),
    score = c(120, NA_real_),
    stringsAsFactors = FALSE
  )
  p$bib_match$authors <- list(data.frame(family = "Smith", given = "A."), NULL)

  res <- module_run(p, "ref_accuracy")
  expect_equal(res$traffic_light, "na")
  expect_equal(res$summary_table$refs_checked, 0L)
  expect_equal(res$summary_table$no_doi, 2L)
  expect_equal(res$summary_table$crossref_matched, 1L)
  expect_match(res$summary_text, "CrossRef found a candidate DOI for 1")
  expect_match(paste(res$report, collapse = "\n"), "10.1234/smith2020", fixed = TRUE)
})

test_that("funding_check handles #719: no-funding statements, CRediT role, headings, bare support", {
  # 1. Short no-funding statement
  p1 <- test_paper(text = "There is no funding.")
  r1 <- module_run(p1, "funding_check")
  expect_equal(r1$traffic_light, "green")

  # 2. CRediT "Funding acquisition" alone must NOT trigger green
  p2 <- test_paper(text = "Author contributions: Conceptualization: A.B.; Funding acquisition: C.D.; Writing: A.B.")
  r2 <- module_run(p2, "funding_check")
  expect_equal(r2$traffic_light, "red")

  # 3. Statement under a Funding heading ("None.")
  p3 <- test_paper(text = "None.")
  p3$section <- data.frame(
    section_id = 1L, header = "Funding", level = 1L, section_type = "funding",
    stringsAsFactors = FALSE
  )
  p3$text$section_id <- 1L
  r3 <- module_run(p3, "funding_check")
  expect_equal(r3$traffic_light, "green")
  expect_match(r3$table$text[1], "Funding None")

  # 4. Bare "support" in overinclusive mode must NOT trigger false positive
  p4 <- test_paper(text = "This replication study supports the main conclusions of the paper.")
  r4 <- module_run(p4, "funding_check", overinclusive = TRUE)
  expect_equal(r4$traffic_light, "red")
})

test_that("affiliation_check verifies every author has an affiliation (#571)", {
  p <- test_paper(text = "A paper with two authors.")
  p$author <- data.frame(
    author_id = c(1L, 2L),
    given = c("Alice", "Bob"),
    family = c("Smith", "Jones"),
    stringsAsFactors = FALSE
  )
  p$affiliation <- data.frame(
    affiliation_id = 1L,
    text = "Eindhoven University of Technology",
    institution = "Eindhoven University of Technology",
    ror = "https://ror.org/02c2kyt77",
    stringsAsFactors = FALSE
  )
  p$affiliation$author_ids <- list(c(1L, 2L))

  res_ok <- module_run(p, "affiliation_check")
  expect_equal(res_ok$traffic_light, "green")
  expect_equal(res_ok$summary_table$n_missing_affiliation, 0L)

  # Missing one author
  p$affiliation$author_ids <- list(c(1L))
  res_part <- module_run(p, "affiliation_check")
  expect_equal(res_part$traffic_light, "yellow")
  expect_equal(res_part$summary_table$n_missing_affiliation, 1L)
  expect_match(res_part$summary_text, "Bob Jones")

  # No affiliations at all
  p$affiliation <- p$affiliation[0, , drop = FALSE]
  res_none <- module_run(p, "affiliation_check")
  expect_equal(res_none$traffic_light, "red")
})
