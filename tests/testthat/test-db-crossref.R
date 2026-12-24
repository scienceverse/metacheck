# skip online checking in aspredicted_* functions
testthat::local_mocked_bindings(
  online = \(...) TRUE
)

test_that("add_bib_match", {
  expect_true(is.function(metacheck::add_bib_match))
  expect_no_error(helplist <- help(add_bib_match, metacheck))

  expect_error(add_bib_match(bad_arg))

  # no refs
  paper <- test_paper("No refs")
  paper_bm <- add_bib_match(paper)
  expect_equal(nrow(paper_bm$bib), 0)
  expect_equal(nrow(paper_bm$bib_match), 0)

  # skip_api("api.labs.crossref.org")

  # only unmatching refs
  paper <- test_paper("No matching refs")
  paper$bib <- data.frame(
    bib_id = 1,
    doi = NA,
    title = "Not a real paper",
    container = "Journal of Journals",
    authors = "Not A. Realname"
  )
  paper_bm <- add_bib_match(paper)
  expect_equal(paper_bm$bib$bib_id, 1)
  expect_equal(nrow(paper_bm$bib_match), 0)

  # invalid DOI
  paper <- test_paper("Invalid DOI")
  paper$bib <- data.frame(
    bib_id = 1,
    doi = "not.a.doi",
    title = "Facial resemblance enhances trust",
    container = "Proceedings of the Royal Society of London B",
    authors = "Lisa DeBruine"
  )
  paper_bm <- add_bib_match(paper)
  expect_equal(paper_bm$bib$bib_id, 1)
  expect_equal(nrow(paper_bm$bib_match), 1)
  expect_equal(paper_bm$bib_match$doi, "10.1098/rspb.2002.2034")
  expect_gte(paper_bm$bib_match$score, 50)

  # valid DOI
  paper <- test_paper("Valid DOI")
  paper$bib <- data.frame(
    bib_id = 1,
    doi = "10.1098/rspb.2002.2034",
    title = "Facial resemblance enhances trust",
    container = "Proceedings of the Royal Society of London B",
    authors = "Lisa DeBruine"
  )
  paper_bm <- add_bib_match(paper)
  expect_equal(paper_bm$bib$bib_id, 1)
  expect_equal(nrow(paper_bm$bib_match), 1)
  expect_equal(paper_bm$bib_match$doi, "10.1098/rspb.2002.2034")
  expect_equal(paper_bm$bib_match$score, NA_real_)

  # make paper with 2 refs
  paper <- test_paper("LDB test papers")
  paper$bib <- data.frame(
    bib_id = 1:2,
    doi = NA,
    title = c("Facial resemblance enhances trust",
              "Trustworthy but not Lustworthy"),
    container = c("Proceedings of the Royal Society of London B"),
    authors = I(list("Lisa DeBruine", "Lisa DeBruine"))
  )
  paper_bm <- add_bib_match(paper, 0)

  expect_equal(paper_bm$bib_match$bib_id, 1:2)
  expect_equal(paper_bm$bib_match$doi, c("10.1098/rspb.2002.2034",
                                         "10.1098/rspb.2004.3003"))
  expect_equal(paper_bm$bib_match$year, c(2002, 2005))

  # set threshold between two papers
  min_score <- mean(paper_bm$bib_match$score)
  paper_bm2 <- add_bib_match(paper, min_score)
  expect_equal(paper_bm2$bib_match$doi, "10.1098/rspb.2002.2034")

  # paperlist
  paper1 <- test_paper()
  paper1$bib <- data.frame(
    bib_id = 1:2,
    doi = NA,
    title = c("Facial resemblance enhances trust",
              "Trustworthy but not Lustworthy"),
    container = c("Proceedings of the Royal Society of London B"),
    authors = c("Lisa DeBruine", "Lisa DeBruine")
  )
  paper2 <- test_paper()
  paper2$bib <- data.frame(
    bib_id = 1:2,
    doi = NA,
    title = c("Trustworthy but not Lustworthy",
              "Equivalence Tests: A Practical Primer for t Tests, Correlations, and Meta-Analyses"),
    container = c("Proceedings of the Royal Society of London B",
                  "Social Psychological and Personality Science"),
    authors = c("Lisa DeBruine", "Daniel Lakens")
  )
  paper <- paperlist(list(paper1, paper2))
  paper_bm <- add_bib_match(paper, 0)

  expect_equal(paper_bm[[1]]$bib_match$doi, c("10.1098/rspb.2002.2034",
                                              "10.1098/rspb.2004.3003"))
  expect_equal(paper_bm[[2]]$bib_match$doi, c("10.1098/rspb.2004.3003",
                                              "10.1177/1948550617697177"))
}, "mock")

test_that('Error in `[.data.frame`(ref[[i]], , ref[[i]] != "")', {
  skip_no_psychsci()
  paper <- psychsci[[1]]
  ref <- paper$bib[6:7, ]
  obs <- crossref_query(ref, min_score = 50)
  # the first has no journal: found since "NA" is no longer sent as the journal (M-2)
  exp <- c("Mirror neurons: From origin to function",
           "Action mirroring and action understanding: an alternative account")
  expect_equal(obs$title, exp)
  #obs <- add_bib_match(paper)
}, "mock")

test_that("longer bib", {
  skip_if_quick()

  xml_file <- test_path("fixtures", "formats", "published.pdf.tei.xml")
  paper <- grobid_to_bibr(xml_file, save_path = NULL, FALSE)
  paper_bm <- add_bib_match(paper, min_score = 50)

  bm <- dplyr::inner_join(paper_bm$bib, paper_bm$bib_match,
                          by = "bib_id", suffix = c(".bib", ".bm"))

  # DOIs same if present (some osf.io don't match)
  bib_dois <- bm$doi.bib[!is.na(bm$doi.bib)]
  bm_dois <- bm$doi.bm[!is.na(bm$doi.bib)]
  match_pcnt <- mean(bib_dois %in% bm_dois)
  expect_true(match_pcnt > .85)
}, "mock")


test_that("crossref_query", {
  expect_true(is.function(metacheck::crossref_query))
  expect_no_error(helplist <- help(crossref_query, metacheck))


  ref <- "Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024). The benefits of preregistration and Registered Reports. Evidence-Based Toxicology, 2(1)."

  obs <- crossref_query(ref, min_score = 50)
  exp <- "10.1080/2833373x.2024.2376046"
  expect_equal(obs$DOI, exp)
  exp <- c("ref", "DOI", "score", "type", "title", "author", "publisher",
           "container-title", "volume", "issue", "URL", "year")
  expect_setequal(names(obs), exp)

  ref <- "DeBruine, L. (2027) I haven't written this paper. Journal of Journals."
  obs <- crossref_query(ref, min_score = 50)
  expect_equal(obs$DOI, NA_character_)
  expect_equal(obs$ref, ref)

  # select
  ref <- "Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024). The benefits of preregistration and Registered Reports. Evidence-Based Toxicology, 2(1)."
  obs <- crossref_query(ref, select = c("DOI"))
  expect_setequal(names(obs), c("ref", "DOI"))

  ref <- "Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024). The benefits of preregistration and Registered Reports. Evidence-Based Toxicology, 2(1)."
  obs <- crossref_query(ref, select = c("score", "title"))
  expect_setequal(names(obs), c("ref", "score", "title"))

  ref <- data.frame(
    authors = "Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M.",
    title = "The benefits of preregistration and Registered Reports",
    container = "Evidence-Based Toxicology",
    year = 2024
  )
  obs <- crossref_query(ref, select = c("score", "title"))
  expect_equal(obs$title, "The benefits of preregistration and Registered Reports")

  # from bibentry
  # ref <- bibentry(
  #   "article",
  #   journal = psychsci[[1]]$bib$container[[1]],
  #   title = psychsci[[1]]$bib$title[[1]],
  #   author = psychsci[[1]]$bib$authors[[1]],
  #   year = psychsci[[1]]$bib$year[[1]]
  # )
  # obs <- crossref_query(ref)
  # exp <- "10.1093/brain/110.3.747"
  # expect_equal(obs$DOI, exp)

  # vectorised
  ref <- c("Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024). The benefits of preregistration and Registered Reports. Evidence-Based Toxicology, 2(1).",
           "DeBruine, L. (2027) I haven't written this paper. Journal of Journals.")
  obs <- crossref_query(ref)
  exp <- c("10.1080/2833373x.2024.2376046", NA)
  expect_equal(obs$DOI, exp)

  # problem with encoded ( and )
  ref <- "Levi DM, Klein SA, Aitsebaomo AP, Mon-Williams M, Tresilian JR, Strang NC, Kochhar P, Wann JP (1985. 1998).\n“Improving vision: Neural compensation for optical defocus.” _Proceedings of the Royal Society B:\nBiological Sciences_, *25*, 71-77. doi:10.1016/0042-6989(85)90207\n<https://doi.org/10.1016/0042-6989(85)90207>."
  obs <- crossref_query(ref)
  exp <- "10.1098/rspb.1998.0266"
  expect_equal(obs$DOI, exp)
}, "mock")

test_that("crossref_query batch", {
  skip("Broken!")

  # paper object as ref
  ref <- demopaper()
  obs <- crossref_query(ref)
  exp <- c(NA, # "10.32614/cran.package.faux",
           "10.1037/0003-066x.54.6.408",
           "10.1177/0956797614520714",
           "10.1177/2515245918770963",
           NA)
  expect_setequal(obs$DOI, exp)

  skip_if_quick()

  # longer paper list
  ref <- psychsci[[1]]$bib[1:20, ]
  obs <- crossref_query(ref)

  obs2 <- lapply(1:20, # seq_along(ref$bib$bib_id),
                 \(i) crossref_query(ref[i, , drop = FALSE])) |>
    dplyr::bind_rows()

  # scores aren't deterministic, but should be close
  score_diff <- abs(obs$score - obs2$score) |> na.omit()
  expect_true(all(score_diff < 2))

  obs$score <- NULL
  obs2$score <- NULL

  expect_equal(obs, obs2)
})

test_that("crossref_doi", {
  skip_no_psychsci()
  expect_true(is.function(metacheck::crossref_doi))
  expect_no_error(helplist <- help(crossref_doi, metacheck))

  doi <- "10.1177/fake"
  cr <- crossref_doi(doi)
  expect_equal(cr$DOI, doi)
  expect_equal(cr$error, "Not Found")
  expect_null(cr$author)

  # single doi
  doi <- "10.1177/0956797614520714"
  cr <- crossref_doi(doi)
  exp <- "Retracted: Evil Genius? How Dishonesty Can Lead to Greater Creativity"
  expect_equal(cr$title, exp)

  # list of DOIs
  dois <- paper_table(psychsci, "info")$doi
  doi <- dois[1:2]
  cr2 <- crossref_doi(doi, c("DOI", "title"))
  expect_equal(cr2$DOI, doi)
  expect_setequal(names(cr2), c("DOI", "title"))

  # paper
  doi <- psychsci[[1]]
  cr3 <- crossref_doi(doi, c("DOI", "title"))
  expect_equal(cr3$DOI, cr2$DOI[[1]])

  # paperlist
  doi <- psychsci[1:2]
  cr4 <- crossref_doi(doi, c("DOI", "title"))
  expect_equal(cr4$DOI, cr2$DOI)
}, "mock")

test_that("datacite_doi", {
  expect_true(is.function(metacheck::datacite_doi))
  expect_no_error(helplist <- help(datacite_doi, metacheck))

  expect_error(datacite_doi(badarg))

  # NULL VALUE
  doi <- NULL
  info <- datacite_doi(doi)
  expect_equal(nrow(info), 0)

  # empty vector
  doi <- c()
  info <- datacite_doi(doi)
  expect_equal(nrow(info), 0)

  # skip_api("api.datacite.org")

  # one item
  doi <- "10.5281/zenodo.2669586"
  info <- datacite_doi(doi)
  expect_equal(nrow(info), 1)
  expect_equal(info$service, "datacite")
  expect_equal(info$title, "faux: Simulation for Factorial Designs")

  # one NA
  doi <- NA
  info <- datacite_doi(doi)
  expect_equal(nrow(info), 1)
  expect_equal(info$service, "datacite")
  expect_equal(info$title, NA_character_)

  # multiple items
  doi <- c("10.5281/zenodo.2669586", "10.5281/zenodo.3564348")
  info <- datacite_doi(doi)
  expect_equal(info$title, c("faux: Simulation for Factorial Designs",
                             "Data Skills for Reproducible Science"))
}, "mock")

test_that("openalex_doi", {
  skip_no_psychsci()
  expect_true(is.function(metacheck::openalex_doi))
  expect_no_error(helplist <- help(openalex_doi, metacheck))

  doi <- "10.1177/fake"
  suppressWarnings(oa <- openalex_doi(doi))
  expect_equal(oa[[1]]$DOI, doi)   # one entry per DOI, as for the others (U12)
  expect_equal(oa[[1]]$error, "not found")

  doi <- "bad.form"
  oa <- openalex_doi(doi)
  expect_equal(oa[[1]]$DOI, doi)
  expect_equal(oa[[1]]$error, "malformed")

  # skip_api("api.openalex.org")

  # short DOI
  doi <- "10.1177/0956797614520714"
  oa <- openalex_doi(doi)
  expect_equal(oa[[1]]$is_retracted, TRUE)
  expect_equal(oa[[1]]$abstract, "We propose that dishonest and creative behavior have something in common: They both involve breaking rules. Because of this shared feature, creativity may lead to dishonesty (as shown in prior work), and dishonesty may lead to creativity (the hypothesis we tested in this research). In five experiments, participants had the opportunity to behave dishonestly by overreporting their performance on various tasks. They then completed one or more tasks designed to measure creativity. Those who cheated were subsequently more creative than noncheaters, even when we accounted for individual differences in their creative ability (Experiment 1). Using random assignment, we confirmed that acting dishonestly leads to greater creativity in subsequent tasks (Experiments 2 and 3). The link between dishonesty and creativity is explained by a heightened feeling of being unconstrained by rules, as indicated by both mediation (Experiment 4) and moderation (Experiment 5).")

  # long DOI
  doi <- c("https://doi.org/10.1177/0956797613520608")
  oa <- openalex_doi(doi)
  expect_equal(oa[[1]]$id, "https://openalex.org/W2134722098")

  # multiple DOIs
  dois <- c("10.1177/0956797613520608", "10.1177/0956797614522816")
  oa <- openalex_doi(dois)
  expect_equal(oa[[1]]$id, "https://openalex.org/W2134722098")
  expect_equal(oa[[2]]$id, "https://openalex.org/W2103593746")

  # DOI from paper
  paper <- psychsci[[1]]
  oa <- openalex_doi(paper)
  expect_equal(oa[[1]]$id, "https://openalex.org/W2134722098")

  # DOIs from paperlist
  paper <- psychsci[1:2]
  oa <- openalex_doi(paper)
  expect_equal(oa[[1]]$id, "https://openalex.org/W2134722098")
  expect_equal(oa[[2]]$id, "https://openalex.org/W2103593746")
  # one malformatted DOI
  paper <- psychsci[10:11]
  paper[[2]]$info$doi <- paste0(paper[[2]]$info$doi, "x")
  # expect_warning(oa <- openalex(paper))  DOES NOT FAIL ON LAKENS
  # expect_equal(oa[[1]]$id, "https://openalex.org/W1824074316")
  # expect_equal(oa[[2]], list(error = paper[[2]]$info$doi))

  # select
  doi <- "10.1177/0956797614520714"
  oa <- openalex_doi(doi, select = "is_retracted")
  expect_equal(oa[[1]]$is_retracted, TRUE)
}, "mock")

test_that("openalex_query", {
  expect_true(is.function(metacheck::openalex_query))
  expect_no_error(helplist <- help(openalex_query, metacheck))

  expect_error(openalex_query(bad_arg))

  # skip_api("api.openalex.org")

  doi <- "https://doi.org/10.1525/collabra.33267"
  title <- "Sample Size Justification"
  source <- "Collabra Psychology"
  authors <- "Lakens, D"
  b <- openalex_query(title, source, authors)
  expect_equal(nrow(b), 1)
  expect_equal(b$display_name, title)
  expect_equal(b$doi, doi)
}, "mock")


test_that(".crossref_parse_item reads a record with null fields (U13)", {
  # a JSON null left a field of length zero, and data.frame() stopped
  item <- list(DOI = "10.1/x", type = "journal-article", title = list("T"),
               volume = NULL, page = NULL, URL = "u",
               author = list(list(given = "A", family = "B")))
  out <- .crossref_parse_item(item)
  expect_equal(out$DOI, "10.1/x")
  expect_false("volume" %in% names(out))
})

test_that("doi_ra tells registered from missing DOIs", {
  asked <- NULL
  local_mocked_bindings(online = \(...) TRUE)
  httr2::local_mocked_responses(function(req) {
    asked <<- c(asked, utils::URLdecode(req$url))
    httr2::response_json(body = list(
      list(DOI = "10.1037/0033-2909.126.1.78", RA = "Crossref"),
      list(DOI = "10.1037/0033-2909.1261.7", status = "DOI does not exist"),
      list(DOI = "10.48550/arxiv.1706.03762", RA = "DataCite")))
  })
  ra <- doi_ra(c("10.1037/0033-2909.126.1.78", "10.1037/0033-2909.1261.7",
                 NA, "https://doi.org/10.48550/arxiv.1706.03762"))
  # one request for all of them
  expect_equal(asked, paste0(
    "https://doi.org/ra/10.1037/0033-2909.126.1.78,10.1037/0033-2909.1261.7,",
    "10.48550/arxiv.1706.03762"))
  expect_equal(ra$ra, c("Crossref", NA, NA, "DataCite"))
  expect_equal(ra$exists, c(TRUE, FALSE, NA, TRUE))
})

test_that("datacite_query searches for any word of a title misread from the PDF", {
  asked <- NULL
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(urls, ...) {
    asked <<- c(asked, utils::URLdecode(urls))
    list(httr2::response_json(body = list(data = list(list(
      id = "10.48550/arxiv.1512.03385",
      attributes = list(
        titles = list(list(title = "Deep Residual Learning for Image Recognition")),
        publicationYear = 2015L, types = list(resourceTypeGeneral = "Preprint"),
        creators = list(list(familyName = "He", givenName = "Kaiming"))))))))
  })
  dc <- datacite_query(c("Deep residual learning for image recog- nition", NA))
  # nothing is asked for the title that is NA
  expect_length(asked, 1)
  expect_match(asked, fixed = TRUE,
               "titles.title:(deep OR residual OR learning OR for OR image OR recog OR nition)")
  expect_equal(dc, data.frame(
    query = 1L, doi = "10.48550/arxiv.1512.03385",
    title = "Deep Residual Learning for Image Recognition", year = 2015L,
    authors = "He, Kaiming", type = "Preprint", error = FALSE))
})

test_that("datacite_query reads a record without a title, and searches operators as words", {
  urls <- NULL
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(u, ...) {
    urls <<- u
    list(httr2::response(200, headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"data":[{"id":"10.5281/x","attributes":{"titles":[],"publicationYear":2020,"creators":[]}}]}')))
  })
  dc <- datacite_query("To be or NOT to be")
  expect_true(is.na(dc$title))
  expect_false(grepl("NOT", utils::URLdecode(urls)))
})

test_that("datacite_query handles creators with only affiliation/nameIdentifiers and malformed hits (#693)", {
  # exact creator shape from DataCite record 10.57647/j.jrs.2024.1401.07:
  # a$name partially matched nameIdentifiers (empty list), stopping vapply()
  payload <- paste0(
    '{"data":[',
    '  "not-an-object",',
    '  {"id":"10.57647/j.jrs.2024.1401.07","attributes":{',
    '    "titles":[{"title":"Example Study"}],',
    '    "publicationYear":2024,',
    '    "types":{"resourceTypeGeneral":"JournalArticle"},',
    '    "creators":[',
    '      {"affiliation":[],"nameIdentifiers":[]},',
    '      {"familyName":"Smith","givenName":"Ada"},',
    '      {"name":"Open Science Consortium"}',
    '    ]',
    '  }}',
    ']}'
  )
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(u, ...) {
    list(httr2::response(200, headers = list(`Content-Type` = "application/json"),
                         body = charToRaw(payload)))
  })
  dc <- datacite_query("Example Study")
  expect_equal(nrow(dc), 1)
  expect_equal(dc$doi, "10.57647/j.jrs.2024.1401.07")
  # unknown first creator position preserved before "; "
  expect_equal(dc$authors, "; Smith, Ada; Open Science Consortium")
})

test_that("doi_csl handles null date-parts and empty-list author fields", {
  payload <- '{"DOI":"10.5281/x","title":"T","issued":{"date-parts":[[null]]},"author":[{"given":[],"family":[]},{"literal":"Org"}]}'
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(u, ...) {
    list(httr2::response(200, headers = list(`Content-Type` = "application/vnd.citationstyles.csl+json"),
                         body = charToRaw(payload)))
  })
  res <- doi_csl("10.5281/x")
  expect_equal(res$title, "T")
  expect_true(is.na(res$year))
  expect_equal(nrow(res$authors[[1]]), 2)
  expect_true(is.na(res$authors[[1]]$family[1]))
  expect_equal(res$authors[[1]]$family[2], "Org")
})

test_that("doi_ra matches returned DOIs by identifier rather than position", {
  # short, reordered JSON response from doi.org/ra/
  payload <- '[{"DOI":"10.1037/B","RA":"DataCite"},{"DOI":"10.1037/GONE","status":"DOI does not exist"},{"DOI":"10.1037/A","RA":"Crossref"}]'
  local_mocked_bindings(online = \(...) TRUE)
  httr2::with_mocked_responses(
    \(req) httr2::response(200, headers = list(`Content-Type` = "application/json"),
                           body = charToRaw(payload)),
    {
      out_reord <- doi_ra(c("10.1037/a", "10.1037/omitted", "10.1037/gone", "10.1037/b"))
      expect_equal(out_reord$ra, c("Crossref", NA_character_, NA_character_, "DataCite"))
      expect_equal(out_reord$exists, c(TRUE, NA, FALSE, TRUE))
    }
  )
  # offline path returns NA
  local_mocked_bindings(online = \(...) FALSE)
  out <- doi_ra(c("10.1037/a", "10.1037/b"))
  expect_equal(nrow(out), 2)
  expect_true(all(is.na(out$exists)))
})

test_that(".crossref_query_parse skips score:[null] hit without discarding valid sibling", {
  items <- list(
    list(DOI = "10.1/bad", title = list("Bad"), score = list(NULL)),
    list(DOI = "10.1/ok", title = list("Good Paper"), score = 95,
         author = list(list(given = "Ada", family = "Smith")))
  )
  out <- .crossref_query_parse(items, min_score = 50, select = c("DOI", "title", "score", "author"))
  expect_equal(nrow(out), 1)
  expect_equal(out$DOI, "10.1/ok")
  expect_equal(out$title, "Good Paper")
})

test_that("datacite_doi keeps slash literal in request URL while encoding reserved chars", {
  seen_urls <- NULL
  local_mocked_bindings(.batch_query = function(urls, ...) {
    seen_urls <<- urls
    replicate(length(urls), httr2::response(404), simplify = FALSE)
  })
  datacite_doi(c("10.5281/zenodo.2669586", "10.1002/a[1]"))
  expect_equal(seen_urls[1], "https://api.datacite.org/dois/10.5281/zenodo.2669586")
  expect_equal(seen_urls[2], "https://api.datacite.org/dois/10.1002/a%5B1%5D")
})

test_that("add_bib_match records looked_up provenance per paper in a batch", {
  p1 <- test_paper("P_ok")
  p1$bib <- data.frame(bib_id = 1, doi = "10.1098/ok", title = "T1", container = "J1", authors = "Smith, A")
  p2 <- test_paper("P_netfail")
  p2$bib <- data.frame(bib_id = 1, doi = "10.1098/fail", title = "T2", container = "J2", authors = "Jones, B")
  local_mocked_bindings(
    crossref_doi = function(doi, ...) {
      data.frame(
        DOI = c("10.1098/ok", NA_character_),
        title = c("T1", NA_character_),
        error = c(NA_character_, "HTTP 503 timeout"),
        stringsAsFactors = FALSE
      )
    }
  )
  out <- suppressMessages(add_bib_match(paperlist(p1, p2)))
  expect_true(isTRUE(attr(out[[1]]$bib_match, "looked_up")))
  expect_null(attr(out[[2]]$bib_match, "looked_up"))
})

test_that("add_bib_match keeps the match of a reference whose lookup failed (#245)", {
  # one is found again, Crossref does not have one, and the others get no
  # usable answer
  errors <- c(NA, "HTTP 404", "HTTP 403", "HTTP 407", "HTTP 408", "HTTP 429",
              "HTTP 503", "connection error")
  id <- seq_along(errors)
  paper <- test_paper("Matched before")
  paper$bib <- data.frame(bib_id = id, doi = paste0("10.1098/", id), title = "T",
                          container = "J", authors = "A")
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, title = "old", year = 2001L))
  paper <- add_bib_match(paper)
  expect_equal(paper$bib_match$title, rep("old", 8))

  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(
    DOI = doi, title = ifelse(is.na(errors), "new", NA),
    year = ifelse(is.na(errors), 2002L, NA), error = errors))
  expect_message(again <- add_bib_match(paper), "6 of 8 reference lookups did not complete")
  expect_equal(again$bib_match$bib_id, c(1, 3:8))
  expect_equal(again$bib_match$title, c("new", rep("old", 6)))
  expect_equal(again$bib_match$year, c(2002, rep(2001, 6)))
  expect_true(attr(again$bib_match, "looked_up"))
  expect_setequal(attr(again$bib_match, "doi_bib_ids"), id)

  # replace = FALSE finishes this: it asks for what failed, and for the DOI
  # Crossref does not have; bib 8 fails again
  asked <- NULL
  local_mocked_bindings(crossref_doi = \(doi, ...) {
    asked <<- c(asked, doi)
    data.frame(DOI = doi, title = c(NA, "new", NA, "new", "new", "new", NA),
               error = c("HTTP 404", NA, "HTTP 404", NA, NA, NA, "offline"))
  })
  suppressMessages(done <- add_bib_match(again, replace = FALSE))
  expect_equal(asked, paste0("10.1098/", 2:8))
  expect_equal(done$bib_match$bib_id, c(1, 3, 5:8))
  expect_equal(done$bib_match$title, c(rep("new", 5), "old"))
  asked <- NULL
  local_mocked_bindings(crossref_doi = \(doi, ...) {
    asked <<- c(asked, doi)
    data.frame(DOI = doi, title = c(NA, NA, "new"))
  })
  done <- add_bib_match(done, replace = FALSE)
  expect_equal(asked, paste0("10.1098/", c(2, 4, 8)))
  expect_equal(done$bib_match$title, rep("new", 6))

  # without a connection the paper keeps its matches, also in a list
  other <- test_paper("Never matched")
  other$bib <- paper$bib
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, error = "offline"))
  out <- suppressMessages(add_bib_match(paperlist(paper, other)))
  expect_equal(out[[1]]$bib_match, paper$bib_match, ignore_attr = "failed_bib_ids")
  expect_equal(NROW(out[[2]]$bib_match), 0)
  expect_null(attr(out[[2]]$bib_match, "looked_up"))

  # an old match is not kept beside a new one when two references have the same
  # bib_id and only one of them could not be looked up
  paper$bib <- paper$bib[1:2, ]
  paper$bib$bib_id <- 1
  paper$bib_match <- paper$bib_match[1, ]
  local_mocked_bindings(crossref_doi = \(doi, ...)
    data.frame(DOI = doi, title = c("new", NA), error = c(NA, "offline")))
  suppressMessages(out <- add_bib_match(paper))
  expect_equal(out$bib_match$title, "new")
})

test_that("add_bib_match keeps the matches when the answer is not Crossref's (#245)", {
  # a login page, for the references with a DOI and those searched by title
  paper <- demopaper()
  asked <- 0
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(urls, ...) {
    asked <<- asked + length(urls)
    lapply(urls, \(u) httr2::response(200, headers = list(`Content-Type` = "text/html"),
                                      body = charToRaw("<html>Please log in</html>")))
  })
  expect_message(out <- add_bib_match(paper), "5 of 5 reference lookups did not complete")
  expect_equal(nrow(paper$bib_match), 3)
  expect_equal(out$bib_match, paper$bib_match, ignore_attr = "failed_bib_ids")
  # all of them are asked for again
  asked <- 0
  suppressMessages(add_bib_match(out, replace = FALSE))
  expect_equal(asked, 5)
})

test_that("add_bib_match(replace = FALSE) looks up only what has no good match (#245)", {
  paper <- test_paper("Partly matched")
  paper$bib <- data.frame(
    bib_id = 1:6,
    doi = c("10.1098/a", NA, NA, NA, "10.1098/e", NA),
    title = paste("Title", 1:6), container = "J", authors = "A"
  )
  # found by its DOI (no score); by title: good, weak, good on bibr's scale; none
  paper$bib_match <- data.frame(
    bib_id = 1:4, service = "crossref", score = c(NA, 80, 30, 0.98),
    doi = c("10.1098/a", "10.1/b", "10.1/c", "10.1/d"), title = "old"
  )
  asked <- c()
  local_mocked_bindings(
    crossref_doi = \(doi, ...) {
      asked <<- c(asked, doi)
      data.frame(DOI = doi, title = "new")
    },
    crossref_query = \(ref, ...) {
      asked <<- c(asked, ref$title)
      found <- ref$title == "Title 6"
      data.frame(ref = ref$title, DOI = ifelse(found, "10.1/f", NA),
                 title = ifelse(found, "new", NA), score = ifelse(found, 90, NA))
    }
  )
  out <- add_bib_match(paper, replace = FALSE)
  expect_equal(asked, c("10.1098/e", "Title 3", "Title 6"))
  # the weak match stays, as nothing better was found
  expect_equal(out$bib_match$bib_id, 1:6)
  expect_equal(out$bib_match$title, c("old", "old", "old", "old", "new", "new"))
  expect_equal(out$bib_match$score, c(NA, 80, 30, 0.98, NA, 90))
  expect_setequal(attr(out$bib_match, "doi_bib_ids"), c(1, 5))

  # a higher min_score makes more matches weak: 0.98 counts as 98
  asked <- c()
  add_bib_match(paper, min_score = 85, replace = FALSE)
  expect_equal(asked, c("10.1098/e", "Title 2", "Title 3", "Title 6"))

  # Crossref's scores can be above 100, bibr's best is 1
  exact <- paper
  exact$bib_match$score[4] <- 1
  asked <- c()
  add_bib_match(exact, min_score = 120, replace = FALSE)
  expect_equal(asked, c("10.1098/e", "Title 2", "Title 3", "Title 6"))

  # a paper without matches: every reference is looked up
  asked <- c()
  none <- paper
  none$bib_match <- NULL
  expect_no_warning(add_bib_match(none, replace = FALSE))
  expect_length(asked, 6)

  # nothing left to look up
  paper$bib <- paper$bib[c(1, 2, 4), ]
  asked <- c()
  expect_identical(add_bib_match(paper, replace = FALSE), paper)
  expect_null(asked)
})

test_that("add_bib_match gives the same when it is finished after a failure (#245)", {
  # a weak match, a match found by its DOI, and a reference without a match
  paper <- test_paper("Weak match")
  paper$bib <- data.frame(
    bib_id = 1:3, doi = c(NA, "10.1098/b", "10.1098/c"),
    title = paste("Title", 1:3), container = "J", authors = "A"
  )
  paper$bib_match <- data.frame(
    bib_id = 1:2, service = "crossref", score = c(30, NA),
    doi = c("10.1/a", "10.1098/b"), title = "old"
  )
  # the title search finds nothing, the DOIs are found
  query_error <- doi_error <- NA_character_
  local_mocked_bindings(
    crossref_query = \(ref, ...) data.frame(ref = ref$title, DOI = NA_character_, error = query_error),
    crossref_doi = \(doi, ...) data.frame(DOI = doi, title = if (is.na(doi_error)) "new" else NA,
                                          error = doi_error)
  )
  titles <- \(p) stats::setNames(p$bib_match$title, p$bib_match$bib_id)
  kept <- c("1" = "old", "2" = "old", "3" = "new")
  expect_equal(titles(add_bib_match(paper, replace = FALSE)), kept)
  replaced <- c("2" = "new", "3" = "new")
  expect_equal(titles(add_bib_match(paper)), replaced)

  # the same when only the search fails at first, or everything does
  for (e in c(NA, "offline")) {
    query_error <- "offline"
    doi_error <- e
    suppressMessages(to_keep <- add_bib_match(paper, replace = FALSE))
    suppressMessages(to_replace <- add_bib_match(paper) |> add_bib_match(replace = FALSE))
    query_error <- doi_error <- NA_character_
    expect_equal(titles(add_bib_match(to_keep, replace = FALSE)), kept)
    expect_equal(titles(add_bib_match(to_replace, replace = FALSE)), replaced)
  }
})

test_that("add_bib_match does not say that a match was found by its DOI when the scores were lost (#245)", {
  # paper_write() leaves out Crossref's scores: the match of the demo's
  # reference 4, which cites no DOI, has none
  paper <- demopaper()
  expect_true(is.na(paper$bib$doi[4]))
  expect_equal(paper$bib_match$bib_id, 2:4)
  expect_equal(paper$bib_match$score, rep(NA_real_, 3))
  local_mocked_bindings(
    crossref_doi = \(doi, ...) data.frame(DOI = doi),
    crossref_query = \(ref, ...) data.frame(ref = ref$title, DOI = NA_character_)
  )
  out <- add_bib_match(paper, replace = FALSE)$bib_match
  expect_equal(out$doi, paper$bib_match$doi)
  expect_setequal(attr(out, "doi_bib_ids"), c(1, 5))

  # with that score, the matches without one were found by their DOI
  paper$bib_match$score[3] <- 80
  out <- add_bib_match(paper, replace = FALSE)$bib_match
  expect_setequal(attr(out, "doi_bib_ids"), c(1, 2, 3, 5))
})

test_that("add_bib_match counts a refusal by CrossRef as a lookup that did not complete (#541)", {
  p <- test_paper("Refused")
  p$bib <- data.frame(bib_id = 1:2, doi = c("10.1098/a", "10.1098/b"), title = c("T1", "T2"),
                      container = "J", authors = "Smith, A")
  answer <- httr2::response(429)
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(urls, ...) lapply(urls, \(u) answer))
  expect_message(out <- add_bib_match(p), "2 of 2 reference lookups did not complete")
  # the DOIs can still be checked: ref_accuracy asks doi.org about a paper that
  # was looked up
  expect_true(attr(out$bib_match, "looked_up"))
  expect_equal(attr(out$bib_match, "failed_bib_ids"), 1:2)
  # also when the paper has a table without rows
  empty <- p
  empty$bib_match <- data.frame(bib_id = integer(0))
  expect_true(attr(suppressMessages(add_bib_match(empty))$bib_match, "looked_up"))
  answer <- httr2::response(403)
  expect_message(out <- add_bib_match(p), "2 of 2 reference lookups did not complete (no connection, or no usable answer from Crossref)", fixed = TRUE)
  expect_true(attr(out$bib_match, "looked_up"))
  # a web page in place of the record
  answer <- httr2::response(200, headers = "Content-Type: text/html", body = charToRaw("<html></html>"))
  expect_message(add_bib_match(p), "2 of 2 reference lookups did not complete")
  # CrossRef does not have the DOIs
  answer <- httr2::response(404)
  expect_no_message(out <- add_bib_match(p))
  expect_true(attr(out$bib_match, "looked_up"))
})

test_that("openalex_doi says 'not found' only when OpenAlex said so (#541)", {
  answer <- NULL
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(urls, ...) lapply(urls, \(u) answer))
  error <- \() openalex_doi("10.1098/a")[[1]]$error
  expect_equal(error(), "OpenAlex did not answer")
  answer <- httr2::response(503)
  expect_equal(error(), "OpenAlex did not answer (HTTP 503)")
  answer <- httr2::response(403)
  expect_equal(error(), "OpenAlex refused the request (HTTP 403)")
  answer <- httr2::response(404)
  expect_equal(error(), "not found")
  answer <- httr2::response(200, headers = "Content-Type: text/html", body = charToRaw("<html></html>"))
  expect_equal(error(), "parse_error")
})

test_that("crossref_query offline returns one row per structured reference and add_bib_match does not error", {
  local_mocked_bindings(online = \(...) FALSE)
  p <- test_paper("Offline test")
  p$bib <- data.frame(
    bib_id = 1:2,
    doi = c(NA_character_, NA_character_),
    title = c("First Paper", "Second Paper"),
    container = c("Journal A", "Journal B"),
    authors = c("Smith, A", "Jones, B")
  )
  cr <- suppressMessages(crossref_query(p$bib))
  expect_equal(nrow(cr), 2)
  expect_equal(cr$error, c("offline", "offline"))
  p2 <- suppressMessages(add_bib_match(p))
  expect_equal(nrow(p2$bib_match), 0)
  expect_null(attr(p2$bib_match, "looked_up"))
})

test_that("crossref_query and add_bib_match without a connection (M-1)", {
  local_mocked_bindings(online = \(...) FALSE)

  # text references: one row each, in the same column as when online
  ref <- c("ref one", "ref two")
  expect_message(obs <- crossref_query(ref), "offline")
  expect_equal(obs$ref, ref)
  expect_equal(obs$DOI, c(NA_character_, NA_character_))
  expect_equal(obs$error, c("offline", "offline"))

  # a reference table: one row per reference
  paper <- demopaper()
  paper$bib$doi[] <- NA
  expect_message(obs <- crossref_query(paper$bib), "offline")
  expect_equal(nrow(obs), nrow(paper$bib))

  # two or more references without a DOI stopped add_bib_match()
  matches <- paper$bib_match
  paper$bib_match <- NULL
  suppressMessages(paper_bm <- add_bib_match(paper))
  expect_equal(nrow(paper_bm$bib_match), 0)

  # the matches the paper has are not lost (#245)
  expect_equal(nrow(matches), 3)
  paper$bib_match <- matches
  suppressMessages(paper_bm <- add_bib_match(paper))
  expect_equal(paper_bm$bib_match, matches, ignore_attr = "failed_bib_ids")
})

test_that("a DOI or reference given more than once is requested once (M-8)", {
  # count the addresses that are requested
  requested <- 0
  batch_query <- .batch_query
  local_mocked_bindings(.batch_query = \(urls, ...) {
    requested <<- requested + length(urls)
    batch_query(urls, ...)
  })

  # crossref_doi
  doi <- c("10.1177/0956797614520714", "10.1177/fake")
  once <- crossref_doi(doi)
  requested <- 0
  obs <- crossref_doi(doi[c(1, 2, 1, 2, 2)])
  expect_equal(requested, 2)
  expect_equal(obs, once[c(1, 2, 1, 2, 2), ], ignore_attr = TRUE)
  expect_equal(rownames(obs), as.character(1:5))

  # crossref_query
  ref <- c("Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024). The benefits of preregistration and Registered Reports. Evidence-Based Toxicology, 2(1).",
           "DeBruine, L. (2027) I haven't written this paper. Journal of Journals.")
  once <- crossref_query(ref)
  requested <- 0
  obs <- crossref_query(ref[c(2, 1, 2)])
  expect_equal(requested, 2)
  expect_equal(obs$ref, ref[c(2, 1, 2)])
  expect_equal(obs$DOI, once$DOI[c(2, 1, 2)])

  # datacite_doi
  doi <- c("10.5281/zenodo.2669586", "10.5281/zenodo.3564348")
  once <- datacite_doi(doi)
  requested <- 0
  obs <- datacite_doi(doi[c(1, 1, 2)])
  expect_equal(requested, 2)
  expect_equal(obs, once[c(1, 1, 2), ], ignore_attr = TRUE)

  # openalex_doi
  doi <- c("10.1177/0956797613520608", "10.1177/0956797614522816")
  once <- openalex_doi(doi)
  requested <- 0
  obs <- openalex_doi(doi[c(2, 1, 2)])
  expect_equal(requested, 2)
  expect_equal(obs, once[c(2, 1, 2)])
}, "mock")

test_that("openalex_doi and crossref_doi without a connection answer as before for repeated DOIs (M-8)", {
  local_mocked_bindings(online = \(...) FALSE)
  doi <- c("10.1/a", "10.1/a")
  expect_message(obs <- openalex_doi(doi), "offline")
  expect_equal(obs, list(DOI = doi, error = "offline"))
  expect_message(obs <- crossref_doi(doi), "offline")
  expect_equal(obs, data.frame(DOI = doi, error = "offline"))
})

test_that("crossref_query leaves a missing title or journal out of the search (M-2)", {
  urls <- NULL
  local_mocked_bindings(.batch_query = \(urls, ...) {
    urls <<- unlist(urls)
    vector("list", length(urls))
  })

  ref <- data.frame(
    title = c("Faux: Simulation for Factorial Designs", NA),
    authors = c("Debruine, Lisa", "Smith, F"),
    container = c(NA, "Journal of Journals")
  )
  obs <- crossref_query(ref)

  # the text "NA" was sent as the journal of the first and the title of the second
  expect_false(any(grepl("=NA(&|$)", urls)))
  expect_false(grepl("query.container-title", urls[[1]], fixed = TRUE))
  expect_false(grepl("query.title", urls[[2]], fixed = TRUE))
  expect_match(urls[[1]], "query.author=Debruine%2C%20Lisa", fixed = TRUE)
  expect_match(urls[[2]], "query.container-title=Journal%20of%20Journals", fixed = TRUE)
  expect_equal(nrow(obs), 2)
})

# a Crossref that knows the DOIs in `known` (small letters), answering
# .batch_query() without a connection; `fail` chooses what the list route does
.fake_crossref <- function(known, fail = c("none", "http", "connection")) {
  fail <- match.arg(fail)
  calls <- new.env()
  calls$urls <- character(0)
  record <- \(d, score = 1L) list(DOI = d, type = "journal-article", title = list(paste("Title of", d)),
                                  published = list(`date-parts` = list(list(2020))), score = score)
  query <- \(urls, ...) {
    calls$urls <- c(calls$urls, urls)
    lapply(urls, \(url) {
      if (grepl("/works?filter=", url, fixed = TRUE)) {
        if (fail == "connection") return(NULL)
        if (fail == "http") return(httr2::response(400))
        asked <- sub("&rows=.*$", "", sub("^.*filter=", "", url))
        asked <- sub("^doi:", "", utils::URLdecode(strsplit(asked, ",", fixed = TRUE)[[1]]))
        items <- lapply(intersect(tolower(asked), known), record, score = 0)
        httr2::response_json(body = list(status = "ok", message = list(items = items)))
      } else {
        d <- tolower(utils::URLdecode(sub("\\?mailto=.*$", "", sub("^.*/works/", "", url))))
        if (!d %in% known) return(httr2::response(404))
        httr2::response_json(body = list(status = "ok", message = record(d)))
      }
    })
  }
  list(query = query, calls = calls)
}

test_that("crossref_doi asks for 5 or more DOIs in one request", {
  doi <- c("10.1000/A1", "10.1000/b2", "10.1000/missing", "10.1000/c3", "10.1000/d4")
  known <- c("10.1000/a1", "10.1000/b2", "10.1000/c3", "10.1000/d4")
  cr <- .fake_crossref(known)
  local_mocked_bindings(online = \(...) TRUE, .batch_query = cr$query)

  obs <- crossref_doi(doi)
  is_batch <- grepl("/works?filter=", cr$calls$urls, fixed = TRUE)
  # one request for all five, and one for the DOI it did not return
  expect_equal(sum(is_batch), 1)
  expect_equal(sum(!is_batch), 1)
  expect_match(cr$calls$urls[!is_batch], "/works/10.1000%2Fmissing", fixed = TRUE)
  expect_match(cr$calls$urls[is_batch], "rows=5", fixed = TRUE)
  # whole records are asked for when the year is wanted
  expect_no_match(cr$calls$urls[is_batch], "select=", fixed = TRUE)
  # in the order given, whatever the capitals
  expect_equal(nrow(obs), 5)
  expect_equal(obs$DOI, c(known[1:2], doi[3], known[3:4]))
  expect_equal(obs$title[c(1, 2, 4, 5)], paste("Title of", known))
  expect_equal(obs$year[c(1, 2, 4, 5)], rep(2020, 4))
  expect_equal(obs$error, c(NA, NA, "HTTP 404", NA, NA))

  # the same answer as one DOI at a time
  single <- lapply(doi, crossref_doi) |> do.call(dplyr::bind_rows, args = _)
  expect_equal(obs, single)

  # fewer than 5 DOIs: one request each
  cr$calls$urls <- character(0)
  obs <- crossref_doi(doi[c(1, 2, 4, 5)])
  expect_equal(length(cr$calls$urls), 4)
  expect_false(any(grepl("filter=", cr$calls$urls, fixed = TRUE)))
  expect_equal(obs$DOI, known)

  # fields that can be selected are selected
  cr$calls$urls <- character(0)
  obs <- crossref_doi(doi, c("DOI", "title", "error"))
  expect_match(cr$calls$urls[1], "&select=DOI,title", fixed = TRUE)
  expect_equal(names(obs), c("DOI", "title", "error"))

  # the score differs between the two kinds of request: one request each
  cr$calls$urls <- character(0)
  obs <- crossref_doi(doi, c("DOI", "score"))
  expect_equal(length(cr$calls$urls), 5)
  expect_false(any(grepl("filter=", cr$calls$urls, fixed = TRUE)))
  expect_identical(obs$score, c(1L, 1L, NA, 1L, 1L))
})

test_that("crossref_doi asks for at most 40 DOIs and 1800 bytes in one request", {
  doi <- sprintf("10.1000/x%03d", 1:95)
  cr <- .fake_crossref(doi)
  local_mocked_bindings(online = \(...) TRUE, .batch_query = cr$query)
  obs <- crossref_doi(doi)
  expect_equal(length(cr$calls$urls), 3)
  expect_equal(obs$DOI, doi)

  # long DOIs: more requests, none longer than 1800 bytes
  doi <- paste0("10.1000/", strrep("y", 150), 1:30)
  cr <- .fake_crossref(doi)
  local_mocked_bindings(.batch_query = cr$query)
  obs <- crossref_doi(doi)
  expect_gt(length(cr$calls$urls), 1)
  expect_true(all(nchar(cr$calls$urls, type = "bytes") <= 1800))
  expect_equal(obs$DOI, doi)

  expect_equal(.chunk_by_length(c("aa", "bb", "cc", "dd", "ee"), 2, 100), c(1, 1, 2, 2, 3))
  expect_equal(.chunk_by_length(c("aa", "bb", "cc"), 10, 5), c(1, 1, 2))
  expect_equal(.chunk_by_length(c("aaaaaaaa", "bb"), 10, 5), c(1, 2))
  expect_equal(.chunk_by_length(character(0), 10, 5), integer(0))
})

test_that("crossref_doi asks one at a time for what a request for several did not give", {
  # with characters a DOI may have that mean something in an address
  doi <- c("10.1000/a1", "10.1002/(sici)1097-4679(199911)55:11<1401::aid-jclp8>3.0.co;2-g",
           "10.1000/c3", "10.1000/d4", "10.1000/e5")
  cr <- .fake_crossref(doi)
  local_mocked_bindings(online = \(...) TRUE, .batch_query = cr$query)
  obs <- crossref_doi(doi)
  expect_equal(length(cr$calls$urls), 1)
  expect_equal(obs$DOI, doi)

  # Crossref refuses the request for several: each DOI is asked for
  cr <- .fake_crossref(doi, fail = "http")
  local_mocked_bindings(.batch_query = cr$query)
  obs <- crossref_doi(doi)
  expect_equal(sum(!grepl("/works?filter=", cr$calls$urls, fixed = TRUE)), 5)
  expect_equal(obs$DOI, doi)

  # no connection: no DOI is asked for again
  cr <- .fake_crossref(doi, fail = "connection")
  local_mocked_bindings(.batch_query = cr$query)
  obs <- crossref_doi(doi)
  expect_equal(length(cr$calls$urls), 1)
  expect_equal(obs$DOI, doi)
  expect_equal(obs$error, rep("connection error", 5))
})

test_that("doi_csl keeps the type of data, software and preprints", {
  # CSL's "article" is a preprint or another text that is in no journal
  type <- NULL
  local_mocked_bindings(online = \(...) TRUE, .batch_query = \(u, ...) list(httr2::response(
    200, headers = list(`Content-Type` = "application/vnd.citationstyles.csl+json"),
    body = charToRaw(sprintf('{"DOI":"10.7910/DVN/X","title":"T","type":"%s"}', type)))))
  expected <- c(dataset = "dataset", software = "software", article = "misc", "article-journal" = "article")
  for (type in names(expected)) {
    expect_equal(doi_csl("10.7910/DVN/X")$bib_type, expected[[type]], label = type)
  }
})
