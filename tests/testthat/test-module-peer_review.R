fmt <- function(name) test_path("fixtures", "formats", name)

test_that("peer_review: the reviews a publisher's XML prints", {
  mo <- module_run(read(fmt("jats_cases.xml")), "peer_review", lookup = FALSE)
  expect_equal(mo$traffic_light, "info")
  t <- mo$table
  expect_equal(t$review_type, c("referee_report", "author_response"))
  expect_equal(t$reviewer, c("Rita Reviewer", NA))
  expect_equal(t$where, c("https://doi.org/10.1234/jtc.2026.001.r001", "in the article's XML"))
  expect_true(all(t$has_text))
  expect_equal(mo$review_text$text[mo$review_text$review_id == 1], "The reviewer liked it.")
  st <- mo$summary_table
  expect_true(st$peer_review_open)
  expect_equal(c(st$review_n, st$review_text_n), c(2L, 2L))
  # each review with its text is in a box that folds out
  expect_equal(sum(grepl("callout-note", mo$report, fixed = TRUE)), 2)
  expect_true(any(grepl("We changed the analysis.", mo$report, fixed = TRUE)))
  expect_match(mo$summary_text, "The peer review of this article is public: we found 2 documents, 2 with their text")
})

test_that("peer_review: the report has a row per address", {
  env <- new.env(parent = asNamespace("metacheck"))
  sys.source(metacheck:::module_find("peer_review"), envir = env)
  # one document: its kind; several: counted by kind, in the order given
  expect_equal(metacheck:::.peer_review_count("referee_report"), "Reviewer report")
  expect_equal(metacheck:::.peer_review_count(c("referee_report", "decision_letter", "referee_report", "history", "history")),
               "2 reviewer reports, 1 decision letter, 2 peer review histories")

  # twelve documents at one address are one row of the report
  docs <- data.frame(
    paper_id = "p", review_id = 1:4,
    review_type = c("referee_report", "decision_letter", "author_response", "decision_letter"),
    stage = "pre-publication", round = c(1L, 1L, 2L, 2L),
    date = c("2025-01-10", "2025-01-20", "2025-03-01", "2025-03-15"),
    reviewer = c("Rita Reviewer", NA, NA, NA), title = NA_character_, doi = NA_character_,
    where = "https://www.webofscience.com/api/gateway/wos/peer-review/10.1234/X",
    source = "crossref", has_text = FALSE)
  env$.peer_review_of <- function(p, id, lookup = TRUE, ...) list(
    docs = docs, texts = data.frame(paper_id = character(0), review_id = integer(0),
                                    paragraph_id = integer(0), text = character(0)),
    pubpeer = list(n = 2L, url = "https://pubpeer.com/publications/ABC"), not_asked = character(0))
  mo <- env$peer_review(test_paper("This article was peer reviewed."))
  expect_equal(nrow(mo$table), 4)
  expect_match(mo$summary_text, "The peer review of this article is public: we found 4 documents. PubPeer has 2 comments on it.", fixed = TRUE)
  rep <- paste(mo$report, collapse = "\n")
  expect_match(rep, "Reviewer or editor", fixed = TRUE)
  expect_match(rep, "1 reviewer report, 2 decision letters, 1 author response", fixed = TRUE)
  expect_match(rep, "1 to 2", fixed = TRUE)
  expect_match(rep, "2025-01-10 to 2025-03-15", fixed = TRUE)
  expect_match(rep, "These reviews are on Web of Science", fixed = TRUE)
  expect_match(rep, "pubpeer.com/publications/ABC", fixed = TRUE)
})

test_that("peer_review: a link to the peer review history", {
  # Wiley: the XML links to the history, and a sentence gives the same link
  mo <- module_run(read(fmt("wiley_cases.xml")), "peer_review", lookup = FALSE)
  expect_equal(mo$table$review_type, "history")
  expect_equal(mo$table$where, "https://publons.com/publon/10.1111/tst.10101")
  expect_false(mo$table$has_text)
  expect_true(any(grepl("Web of Science", mo$report, fixed = TRUE)))

  # a sentence that says where the reports are, in a paper without metadata
  p <- test_paper(c("The peer review reports for this article are available at https://example.org/reviews/12.",
                    "We thank two reviewers for their comments."))
  mo <- module_run(p, "peer_review", lookup = FALSE)
  expect_equal(mo$table$where, "https://example.org/reviews/12")
  expect_equal(mo$table$source, "text")
})

test_that("peer_review: nothing found", {
  mo <- module_run(test_paper("This article was peer reviewed."), "peer_review", lookup = FALSE)
  expect_equal(mo$traffic_light, "na")
  expect_false(mo$summary_table$peer_review_open)
  expect_equal(nrow(mo$table), 0)
  # a paper list: a row per paper
  both <- read(c(fmt("jats_cases.xml"), fmt("wiley_cases.xml")))
  mo <- module_run(both, "peer_review", lookup = FALSE)
  expect_equal(mo$summary_table$review_n, c(2L, 1L))
  expect_match(mo$summary_text, "2 of 2 papers have public peer review")
})

test_that("crossref_peer_reviews", {
  skip_if_offline("api.crossref.org")
  cr <- crossref_peer_reviews("10.7554/eLife.80984")
  skip_if(is.null(cr), "Crossref did not answer")
  expect_true(all(c("decision_letter", "author_response") %in% cr$review_type))
  expect_true(all(grepl("^10\\.7554/elife\\.80984\\.sa", cr$doi)))
  expect_equal(nrow(crossref_peer_reviews(NA_character_)), 0)
  # the publisher wrote the article's DOI in another way than it is given
  # here: in capitals (reviews on Web of Science), and with one capital
  rs <- crossref_peer_reviews("10.1098/rsob.210098")
  skip_if(is.null(rs), "Crossref did not answer")
  expect_true(nrow(rs) >= 5)
  expect_true(all(grepl("publons.com|webofscience.com", rs$url)))
  lower <- crossref_peer_reviews("10.7554/elife.80984")
  skip_if(is.null(lower), "Crossref did not answer")
  expect_equal(lower$doi, cr$doi)
})

test_that("peer_review asks PubPeer once for a list of papers (M-9)", {
  calls <- 0
  local_mocked_bindings(
    pubpeer_comments = \(doi) {
      calls <<- calls + 1
      second <- tolower(doi) == "10.1234/abc2"
      data.frame(doi = doi, total_comments = ifelse(second, 3, 0),
                 url = ifelse(second, "https://pubpeer.com/publications/ABC2", NA_character_),
                 users = ifelse(second, "statcheck, A Person", NA_character_))
    },
    crossref_peer_reviews = \(...) data.frame(),
    .europepmc_peer_reviews = \(...) list(review = data.frame(), review_text = data.frame())
  )
  papers <- lapply(1:5, \(j) {
    p <- test_paper("This article was peer reviewed.")
    p$paper_id <- p$info$paper_id <- paste0("p", j)
    p$info$doi <- paste0("10.1234/ABC", j)
    p
  })
  papers[[5]]$info$doi <- NA_character_
  mo <- suppressMessages(module_run(do.call(paperlist, papers), "peer_review"))
  expect_equal(calls, 1)
  # each paper gets its own answer; Statcheck's comment is not counted
  expect_equal(mo$summary_table$pubpeer_comments, c(0L, 2L, 0L, 0L, NA))
  expect_equal(mo$summary_table$pubpeer_url,
               c(NA, "https://pubpeer.com/publications/ABC2", NA, NA, NA))

  # one paper: one request, as before
  calls <- 0
  mo <- suppressMessages(module_run(papers[[2]], "peer_review"))
  expect_equal(calls, 1)
  expect_equal(mo$summary_table$pubpeer_comments, 2L)
})

test_that("peer_review says so when PubPeer does not answer (M-9)", {
  local_mocked_bindings(
    pubpeer_comments = \(doi) NULL,
    crossref_peer_reviews = \(...) data.frame(),
    .europepmc_peer_reviews = \(...) list(review = data.frame(), review_text = data.frame())
  )
  p <- test_paper("This article was peer reviewed.")
  p$info$doi <- "10.1234/abc1"
  mo <- suppressMessages(module_run(p, "peer_review"))
  expect_equal(mo$traffic_light, "fail")
  expect_match(paste(mo$summary_text, collapse = " "), "PubPeer", fixed = TRUE)
})

test_that("peer_review: a review in Europe PMC's XML is not listed twice (E-4)", {
  # Europe PMC gives a sub-article a <front> with its own <article-meta>, and
  # the DOIs of the reviews were not read, so the documents Crossref
  # registers were listed once more
  p <- read(test_path("fixtures", "formats", "europepmc_cases.xml"))
  expect_equal(p$review$doi, paste0("10.7554/elife.00001.sa", 0:2))
  cr <- data.frame(article_doi = "10.7554/elife.00001", doi = paste0("10.7554/elife.00001.sa", 0:2),
                   review_type = c("editor_report", "decision_letter", "author_response"),
                   stage = "pre-publication", round = 1L, date = "2023-01-13", reviewer = NA_character_,
                   title = NA_character_, url = NA_character_)
  local_mocked_bindings(
    pubpeer_comments = \(doi) data.frame(doi = doi, total_comments = 0, url = NA_character_, users = NA_character_),
    crossref_peer_reviews = \(...) cr,
    .europepmc_peer_reviews = \(...) list(review = data.frame(), review_text = data.frame())
  )
  mo <- suppressMessages(module_run(p, "peer_review"))
  expect_equal(nrow(mo$table), 3)
  expect_equal(mo$table$source, rep("xml, crossref", 3))
  expect_match(mo$summary_text, "we found 3 documents, 3 with their text")
})

test_that("peer_review: a sentence about other reviews is not this article's peer review", {
  links <- function(s) metacheck:::.peer_review_sentence_links(test_paper(s))
  for (s in c("This systematic review reports its methods following the PRISMA 2020 statement (http://www.prisma-statement.org).",
              "We collected 500 peer review reports from PeerJ (https://github.com/a/b).",
              "We searched PubMed (https://pubmed.ncbi.nlm.nih.gov) for peer-reviewed reports.")) {
    expect_equal(links(s), character(0), info = s)
  }
  expect_equal(links("Peer Review History. DOI: https://doi.org/10.5334/jopd.144.pr"), "https://doi.org/10.5334/jopd.144.pr")
  for (s in c("The peer review reports for this article are available at https://example.org/reviews/12.",
              "Peer review reports: https://example.org/reviews/12.")) {
    expect_equal(links(s), "https://example.org/reviews/12", info = s)
  }
})

test_that("crossref_peer_reviews: the authors of an article are not its reviewers", {
  item <- function(doi, type, ...) list(DOI = doi, review = list(type = type), ...)
  person <- function(given, family) list(list(given = given, family = family))
  httr2::local_mocked_responses(function(req) {
    body <- if (grepl("works/", req$url, fixed = TRUE)) list(message = list(DOI = "10.1234/x")) else
      list(message = list(items = list(
        item("10.1234/x.r1", "referee-report", author = person("Rita", "Reviewer")),
        item("10.1234/x.d1", "editor-report", editor = person("Ed", "Itor")),
        item("10.1234/x.a1", "author-comment", author = person("Ann", "Author")))))
    httr2::response_json(body = body)
  })
  cr <- crossref_peer_reviews("10.1234/x")
  expect_equal(cr$review_type[match(paste0("10.1234/x.", c("r1", "d1", "a1")), cr$doi)],
               c("referee_report", "editor_report", "author_response"))
  expect_equal(cr$reviewer[match(paste0("10.1234/x.", c("r1", "d1", "a1")), cr$doi)],
               c("Rita Reviewer", "Ed Itor", NA))
})

test_that("peer_review says when Europe PMC did not answer", {
  p <- test_paper("This article was peer reviewed.")
  p$info$doi <- "10.1234/abc1"
  local_mocked_bindings(
    pubpeer_comments = \(doi) data.frame(doi = doi, total_comments = 0, url = NA_character_, users = NA_character_),
    crossref_peer_reviews = \(...) data.frame()
  )
  status <- 503
  httr2::local_mocked_responses(function(req) {
    if (grepl("fullTextXML", req$url, fixed = TRUE)) return(httr2::response(status_code = status))
    if (status == 503) return(httr2::response(status_code = 503, body = charToRaw("<html>")))
    httr2::response_json(body = list(resultList = list(result = list(list(doi = "10.1234/ABC1", pmcid = "PMC1")))))
  })
  mo <- suppressMessages(module_run(p, "peer_review"))
  expect_equal(mo$traffic_light, "fail")
  expect_match(mo$summary_text, "We could not ask Europe PMC", fixed = TRUE)
  # it answered that it has no XML of the article
  status <- 404
  mo <- suppressMessages(module_run(p, "peer_review"))
  expect_equal(mo$traffic_light, "na")
  expect_equal(mo$summary_text, "We found no public peer review for this article.")

  local_mocked_bindings(pubpeer_comments = \(doi) NULL, crossref_peer_reviews = \(...) NULL,
                        .europepmc_peer_reviews = \(...) NULL)
  mo <- suppressMessages(module_run(p, "peer_review"))
  expect_match(mo$summary_text, "We could not ask Crossref, Europe PMC and PubPeer", fixed = TRUE)
})
