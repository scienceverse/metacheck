test_that("coi_check: a short heading as the last sentence, and no pasted NA (U97)", {
  # nchar(NA) as the condition stopped the module, and a read past the end
  # pasted "NA" into the statement
  llm_use(FALSE)
  mo <- suppressMessages(module_run(test_paper(text = "Conflict of interest"), "coi_check"))
  expect_equal(mo$table$text, "Conflict of interest")
  mo <- suppressMessages(module_run(
    test_paper(text = c("Conflict of interest", "The authors declare none")), "coi_check"))
  expect_false(grepl("NA", mo$table$text, fixed = TRUE))
})

test_that("coi_check keeps 'Nil.' and 'nothing to declare' statements (U95)", {
  # the clean-up kept only 4 of its 11 groups, so these became "" (red light)
  for (s in c("Conflict of interest: Nil. We thank our colleagues.",
              "Conflict of interest statement: The authors have nothing to declare. We thank our colleagues.")) {
    mo <- module_run(test_paper(s), "coi_check")
    expect_equal(mo$traffic_light, "green")
    expect_false(grepl("We thank", mo$table$text))
  }
})

test_that("coi_check takes the statement under a conflict-of-interest heading (#695, point 19)", {
  # a statement without the words "conflict of interest" ("None declared.")
  # under such a heading was missed; only the section's first paragraph is
  # taken, and a bare "Disclosure" heading counts only when it is about interests
  llm_use(FALSE)
  coi_paper <- function(header, paragraphs) {
    p <- test_paper(c("We ran a study.", paragraphs))
    p$text$section_id <- c(1, rep(2, length(paragraphs)))
    p$text$paragraph_id <- c(1, seq_along(paragraphs) + 1)
    p$section <- dplyr::tibble(section_id = 1:2, header = c("Method", header),
                               parent_section_id = NA_integer_,
                               section_type = "unknown", classification_score = 0)
    p
  }
  mo <- suppressMessages(module_run(coi_paper("Conflicts of Interest", c("None declared.", "Publisher's note: maps.")), "coi_check"))
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, "Conflicts of Interest None declared.")
  # letters split apart by the PDF reading
  mo <- suppressMessages(module_run(coi_paper("Co n fli c t o f i nte r e s t", "None."), "coi_check"))
  expect_equal(mo$traffic_light, "green")
  mo <- suppressMessages(module_run(coi_paper("Disclosure", "The authors have no financial ties to report."), "coi_check"))
  expect_equal(mo$traffic_light, "green")
  mo <- suppressMessages(module_run(coi_paper("Disclosure", "Statement of inclusion: our study brings together authors from several countries."), "coi_check"))
  expect_equal(mo$traffic_light, "red")
  mo <- suppressMessages(module_run(coi_paper("Financial disclosure", "None."), "coi_check"))
  expect_equal(mo$traffic_light, "red")

  # A detached answer must also be present verbatim in this paper.
  answer <- "The authors declare that they have no conflicts of interest."
  p <- coi_paper("Conflict of interest", answer)
  p$text$section_id <- c(1, 1)
  p$info$coi_statement <- answer
  expect_equal(.coi_section_statement(p)$text, paste("Conflict of interest", answer))
  p$info$coi_statement <- "A different author's conflicts of interest."
  expect_equal(.coi_section_statement(p)$text, "Conflict of interest")

  p <- coi_paper("Competing interests", "None declared.")
  p$section$header[1] <- "Competing interest: See page 12"
  p$text$section_id[1] <- NA
  expect_equal(.coi_section_statement(p)$text, "Competing interests None declared.")
  p$section$header[1] <- "Competing interest: A consults for a company. See page 12"
  expect_match(.coi_section_statement(p)$text, "A consults")
})

test_that("coi_check: nothing to disclose, under a heading of only 'Disclosure'", {
  # the statement of Neurology and its sister journals names no interest, so
  # the looser search showed other sentences with "disclosure" as the statement
  llm_use(FALSE)
  coi_paper <- function(header, paragraph) {
    p <- test_paper(c("We offer a framework for diagnostic disclosure in competing health systems.", paragraph))
    p$text$section_id <- 1:2
    p$text$paragraph_id <- 1:2
    p$section <- dplyr::tibble(section_id = 1:2, header = c("Discussion", header),
                               parent_section_id = NA_integer_,
                               section_type = "unknown", classification_score = 0)
    p
  }
  for (s in c("The authors report no relevant disclosures.", "The authors have no disclosures.",
              "The authors have nothing to disclose.", "None.", "Nil.", "Nothing.", "None declared.",
              "Nil to declare.", "None known.", "None for all authors.", "None of the authors have disclosures.",
              "None of the authors have anything to disclose.", "None for either author.",
              "None relevant to this article.")) {
    mo <- suppressMessages(module_run(coi_paper("Disclosure", s), "coi_check"))
    expect_equal(mo$traffic_light, "green", info = s)
    expect_equal(mo$table$text, paste("Disclosure", s), info = s)
  }
  # another statement under that heading still does not count
  for (s in c("Nonetheless, our study brings together authors from several countries.",
              "None of the participants withdrew.", "None of the data in this paper have been published before.",
              "None of the authors used AI tools in writing.", "Nothing in this article was written by AI.",
              "Nothing was generated using artificial intelligence tools.",
              "None of the authors disclosed information about patients.")) {
    mo <- suppressMessages(module_run(coi_paper("Disclosure", s), "coi_check"))
    expect_equal(mo$traffic_light, "red", info = s)
  }
  # and does not hide the statement in another section
  p <- coi_paper("Disclosure", "Nothing was written using generative AI tools.")
  p$text$text[1] <- "Dr. Smith received speaker fees from PharmaCorp; all other authors declare no conflict of interest."
  mo <- suppressMessages(module_run(p, "coi_check"))
  expect_match(mo$table$text, "speaker fees from PharmaCorp", fixed = TRUE)
})

test_that("coi_check's report shows at most 5 sentences and 1,000 characters (#695, point 19)", {
  # the reading can let the paragraph under the heading run on into an
  # appendix's tables; the table keeps the whole statement
  llm_use(FALSE)
  tables <- paste0("Table A", 1:8, " lists values.")
  p <- test_paper(c("We ran a study.", "None declared.", tables))
  p$text$section_id <- c(1, rep(2, 9))
  p$text$paragraph_id <- c(1, rep(2, 9))
  p$section <- dplyr::tibble(section_id = 1:2, header = c("Method", "Conflict of interest"),
                             parent_section_id = NA_integer_,
                             section_type = "unknown", classification_score = 0)
  mo <- suppressMessages(module_run(p, "coi_check"))
  shown <- paste(unlist(mo$report), collapse = " ")
  expect_true(grepl("Table A4 lists values.\u2026", shown, fixed = TRUE))
  expect_false(grepl("Table A5", shown, fixed = TRUE))
  expect_true(grepl("Table A8", mo$table$text, fixed = TRUE))
  env <- asNamespace("metacheck")
  long <- env$.coi_short_text(paste("Conflict of interest", strrep("x", 1500)))
  expect_equal(nchar(long), 1000)
})

test_that("coi_check: the statement an article declares wins over a search that finds nothing", {
  # no sentence about interests in the text; the publisher's XML declares one
  p <- test_paper("We ran a study.")
  mo <- module_run(p, "coi_check")
  expect_equal(mo$traffic_light, "red")
  p$info$coi_statement <- "None."
  mo <- module_run(p, "coi_check")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, "None.")
  expect_equal(mo$summary_table$coi_source, "metadata")

  # found in the text and declared: both; found in the text only: text
  p <- read(test_path("fixtures", "formats", "jats_cases.xml"))
  expect_equal(module_run(p, "coi_check")$summary_table$coi_source, "both")
  g <- test_paper("The authors declare no conflict of interest.")
  expect_equal(module_run(g, "coi_check")$summary_table$coi_source, "text")
})

test_that("a notice about another article needs no statement (.paper_notice)", {
  p <- test_paper("In the original article, Table 1 was wrong.")
  expect_true(is.na(.paper_notice(p)))
  expect_equal(module_run(p, "coi_check")$traffic_light, "red")
  expect_equal(module_run(p, "funding_check")$traffic_light, "red")

  # a correction: without a statement "na", not red
  p$info$article_type <- "correction"
  expect_equal(unname(.paper_notice(p)), "a correction notice")
  for (m in c("coi_check", "funding_check", "open_practices")) {
    mo <- module_run(p, m)
    expect_equal(mo$traffic_light, "na")
    expect_match(mo$summary_text, "this is a correction notice")
  }
  # the other kinds, and the names other publishers use
  kinds <- c(retraction = "a retraction notice", "partial-retraction" = "a retraction notice",
             corrigendum = "a correction notice", erratum = "a correction notice",
             addendum = "an addendum", "expression-of-concern" = "an expression of concern")
  for (k in names(kinds)) {
    p$info$article_type <- k
    expect_equal(unname(.paper_notice(p)), kinds[[k]])
  }
  # an article, an editorial: not a notice
  for (k in c("research-article", "editorial", "review-article")) {
    p$info$article_type <- k
    expect_true(is.na(.paper_notice(p)))
  }

  # a statement that is there is still reported
  p <- test_paper("The authors declare no conflict of interest.")
  p$info$article_type <- "correction"
  expect_equal(module_run(p, "coi_check")$traffic_light, "green")
})

test_that("coi_check, overinclusive, has the steps of the normal search (M-10)", {
  # the looser search returns the whole section, with its header
  g <- test_paper(c("The authors declare no conflict of interest.", "We ran a study."))
  mo <- module_run(g, "coi_check", overinclusive = TRUE)
  expect_equal(mo$traffic_light, "green")
  expect_true("header" %in% names(mo$table))
  expect_equal(mo$summary_table$coi_source, "text")

  # the statement an article declares wins over a search that finds nothing
  p <- test_paper("We ran a study.")
  expect_equal(module_run(p, "coi_check", overinclusive = TRUE)$traffic_light, "red")
  p$info$coi_statement <- "None."
  mo <- module_run(p, "coi_check", overinclusive = TRUE)
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, "None.")
  expect_equal(mo$summary_table$coi_source, "metadata")

  # a correction: without a statement "na", not red
  p <- test_paper("In the original article, Table 1 was wrong.")
  p$info$article_type <- "correction"
  expect_equal(module_run(p, "coi_check", overinclusive = TRUE)$traffic_light, "na")

  # the paper that was green for coi_check and red for coi_check_oi
  p <- read(test_path("fixtures", "bibr12", "full.json"))
  expect_equal(module_run(p, "coi_check")$traffic_light, "green")
  expect_equal(module_run(p, "coi_check", overinclusive = TRUE)$traffic_light, "green")

  expect_error(module_run(p, "coi_check_oi"))
})

test_that("coi_check: the notice rule holds for each paper of a list (E-13b)", {
  notice <- function(txt, id) {
    p <- test_paper(txt); p$paper_id <- id; p$info$article_type <- "correction"; p
  }
  article <- function(txt, id) { p <- test_paper(txt); p$paper_id <- id; p }
  # two notices without a statement: "na", as one notice is; it was red
  mo <- module_run(paperlist(notice("Table 1 was wrong.", "n1"), notice("Table 2 was wrong.", "n2")),
                   "coi_check")
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "all 2 papers are notices", fixed = TRUE)
  # the notice is given also for a paper without a statement; it was NA
  expect_equal(mo$summary_table$notice, c("a correction notice", "a correction notice"))
  expect_equal(mo$summary_table$coi_found, c(FALSE, FALSE))
  # an article without a statement in the list: red, as before
  mo <- module_run(paperlist(notice("Table 1 was wrong.", "n1"), article("We ran a study.", "a1")),
                   "coi_check")
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$summary_table$notice, c("a correction notice", NA))
})

test_that("coi_check takes eLife's statement as Europe PMC writes it (E-6)", {
  # <sec><title>Competing interests</title><fn-group><fn> without type or
  # label: the statement was read as a footnote, and coi_check gave only
  # the heading
  llm_use(FALSE)
  p <- read(test_path("fixtures", "formats", "europepmc_cases.xml"))
  expect_equal(p$info$coi_statement, "No competing interests declared.")
  mo <- suppressMessages(module_run(p, "coi_check"))
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$table$text, "Competing interests No competing interests declared.")
})

# a paper with a section per heading; texts: a character vector per section
coi_sections <- function(headers, texts, paragraphs = TRUE, type = "unknown") {
  p <- test_paper(unlist(texts))
  p$text$section_id <- rep(seq_along(texts), lengths(texts))
  p$text$paragraph_id <- if (paragraphs) seq_along(unlist(texts)) else p$text$section_id
  p$section <- dplyr::tibble(section_id = seq_along(headers), header = headers, parent_section_id = NA_integer_,
                             section_type = rep(type, length.out = length(headers)), classification_score = 0)
  p
}

test_that("coi_check: the disclosure a study measures is no statement", {
  llm_use(FALSE)
  for (s in c("Participants rated their self-disclosure, trust and liking.",
              "Disclosure of a concealed stigma improved well-being.",
              "Disclosure concerns and perceptions of employers add to this issue.",
              "Disclosure of HIV status to employees was rare.",
              "Voluntary disclosure, employee ownership and stock prices were related.",
              "Disclosure 809 86.7 Educational level None Ref Primary 1.42 0.81")) {
    expect_equal(module_run(test_paper(s), "coi_check")$traffic_light, "red", info = s)
  }
  for (s in list("The authors report no relevant disclosures.", c("Disclosure", "None."),
                 "Disclosures: A.B. reported personal fees from Pfizer during the conduct of the study.",
                 "Author disclosures: R.G. serves on the advisory board of Pfizer.",
                 "Disclosure The authors are members of the editorial board of this journal.",
                 "The first author's disclosure: he owns the company that sells the device.",
                 "Mr. Lee reports no disclosures.")) {
    expect_equal(module_run(test_paper(s), "coi_check")$traffic_light, "green", info = s[1])
  }
})

test_that("coi_check: a conflict of interest that a study is about is no statement", {
  # agrepl() allows one other letter, so "conflict" passed as "Conflict"
  llm_use(FALSE)
  mo <- module_run(test_paper("We modelled a conflict of interest between parents and offspring."), "coi_check")
  expect_equal(mo$traffic_light, "red")
  for (s in c("We have no competing interests to declare.", "I have a conflict of interest with Pfizer.",
              # split by the reading of a PDF
              "Confl ict of interest The writers work for Pfizer.")) {
    expect_equal(module_run(test_paper(s), "coi_check")$traffic_light, "green", info = s)
  }

  # nor is a section about it: the heading goes on after the words
  p <- coi_sections(c("Method", "Conflicts of interest between parents and offspring", "End"),
                    list("We ran a study.", "Offspring demand more food than parents provide.",
                         "The authors declare no conflict of interest."))
  expect_equal(module_run(p, "coi_check")$table$text, "The authors declare no conflict of interest.")
  for (h in c("Conflicts of Interest/Competing interests", "Conflict of interest statement",
              "Conflicts of interest and sources of funding", "Declaration of competing interest",
              "Conflict of interest of the authors", "Competing interests and consent for publication",
              "Conflict of Interest, Funding")) {
    p <- coi_sections(c("Method", h), list("We ran a study.", "None."))
    expect_equal(module_run(p, "coi_check")$table$text, paste(h, "None."), info = h)
  }
})

test_that("coi_check: a statement with a paragraph per author is whole", {
  llm_use(FALSE)
  one <- "Ann Smith received consulting fees from Pfizer."
  two <- "Bob Jones declares no competing interests."
  p <- coi_sections(c("Method", "Competing interests"),
                    list("We ran a study.", c(one, two, "Publisher's note: maps.")))
  # without the declared statement the later paragraphs can be anything
  expect_equal(module_run(p, "coi_check")$table$text, paste("Competing interests", one))
  p$info$coi_statement <- paste(one, two)
  expect_equal(module_run(p, "coi_check")$table$text, paste("Competing interests", one, two))
  p$info$coi_statement <- paste0(one, " ", two, "\n\nPublisher's note: maps.")
  p$text <- p$text[1:2, ]
  expect_equal(module_run(p, "coi_check")$table$text, paste("Competing interests", one, two))
})

test_that("coi_check: initials are no sentence ends, and the report shows the statement whole", {
  s <- "J. A. Smith is a consultant for Pfizer Inc. and M. B. Jones owns stock in Bayer. The others declare none."
  expect_equal(unname(metacheck:::.coi_short_text(s, max_sentences = 2)), s)
  expect_match(metacheck:::.coi_short_text(s, max_sentences = 1), "stock in Bayer\\.\\W*$")

  # the table of the report cut each cell at 300 characters
  llm_use(FALSE)
  s <- paste("Conflict of interest: Ann Smith received consulting fees from a company that makes the drug studied",
             "here, and she holds shares in that company, which were given to her in 2019 and which she has not sold.",
             "Bob Jones received travel support from the same company for two meetings in Berlin and in Paris, where",
             "he presented the first results. The other authors declare no conflict of interest in this matter.")
  mo <- module_run(test_paper(s), "coi_check")
  expect_match(paste(mo$report, collapse = " "), "in this matter", fixed = TRUE)
})

test_that("coi_check: a name that ends in 'no' does not end the statement", {
  llm_use(FALSE)
  s <- c("Conflict of interest: A. Rossi is employed by the University of Milano.",
         "B. Bianchi received fees from Pfizer.", "The other authors declare no conflict of interest.")
  mo <- module_run(test_paper(s), "coi_check")
  expect_match(mo$table$text, "B. Bianchi received fees from Pfizer.", fixed = TRUE)
})

test_that("coi_check: the looser search finds what the normal search finds", {
  llm_use(FALSE)
  for (s in c("The authors declare that there is no duality of interest associated with this manuscript.",
              "Disclosures: None.")) {
    mo <- module_run(test_paper(s), "coi_check", overinclusive = TRUE)
    expect_equal(mo$traffic_light, "green", info = s)
    expect_equal(mo$table$text, s)
  }
})

test_that("coi_check: a list says how many papers have a statement", {
  llm_use(FALSE)
  papers <- paperlist(test_paper("The researchers state no conflict of interest."),
                      test_paper("There is a conflict between X and Y."))
  mo <- module_run(papers, "coi_check")
  expect_equal(mo$summary_text, "A conflict of interest statement was detected in 1 of 2 papers.")
  expect_match(mo$report[1], "in 1 of 2 papers", fixed = TRUE)
})
