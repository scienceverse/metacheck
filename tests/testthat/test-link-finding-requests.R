# Reduced entries from api.datacite.org/dois on 2026-12-20. Keep the
# identifiers, directions and titles from the actual records, including a
# supplement that lists multiple journal articles.
dc_records <- jsonlite::read_json(test_path("fixtures", "datacite-related.json"))

test_that("a line break after a hyphen is joined only in a 4TU UUID (#786)", {
  broken <- c("10.1371/jour- nal.pone.0176706", "10.5281/ze- nodo.10207005",
              "10.5061/dry- ad.0cfxp", "10.1016/j.bio- psych.2007.05.018")
  expect_equal(.repair_links(broken), broken)
  expect_equal(.repair_links("10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199"),
               "10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199")
})

test_that("unknown DOI lookup excludes Crossref, known links, references and the paper itself", {
  p <- test_paper(text = c(
    paste("Data https://doi.org/10.20350/digitalCSIC/13825. See 10.1177/0956797614520714,",
          "10.17605/osf.io/5tbm9, 10.1111/1365-2664.13890 and 10.1234/other."),
    "Reference 10.1234/reference."),
    url = c("https://doi.org/10.20350/digitalCSIC/13825", "https://doi.org/10.1234/reference"))
  p$info$doi <- "10.1111/1365-2664.13890"
  p$text$section_id <- 1:2
  p$section <- data.frame(section_id = 1:2, header = c("Data", "References"),
                          section_type = c("body", "references"))
  csic <- "10.20350/digitalcsic/13825"
  local_mocked_bindings(
    doi_ra = function(doi) {
      expect_setequal(doi, c(csic, "10.1177/0956797614520714", "10.1234/other"))
      data.frame(doi = doi, ra = ifelse(grepl("10.1177", doi, fixed = TRUE), "Crossref", "DataCite"),
                 exists = TRUE)
    },
    .repo_doi_records = function(doi) {
      expect_setequal(doi, c(csic, "10.1234/other"))
      data.frame(doi = doi, url = "https://digital.csic.es/handle/10261/236117",
                 resource_type = ifelse(doi == csic, "Dataset", "JournalArticle"), in_datacite = TRUE)
    }
  )
  found <- unknown_doi_links(p, "https://osf.io/5tbm9")
  expect_equal(found$doi, csic)
  expect_equal(found$text_id, 1L)
  expect_equal(found$href, "https://digital.csic.es/handle/10261/236117")
  expect_equal(found$repo_type, "registry")
})

test_that("repo_check resolves the CSIC example with its paper and sentence only on request", {
  text <- "Data are available at https://doi.org/10.20350/digitalCSIC/13825."
  p <- test_paper(text = text)
  n <- 0L
  local_mocked_bindings(
    doi_ra = function(doi) data.frame(doi, ra = "DataCite", exists = TRUE),
    .repo_doi_records = function(doi) {
      n <<- n + 1L
      data.frame(doi = doi, url = "https://digital.csic.es/handle/10261/236117",
                 resource_type = "Dataset", in_datacite = TRUE)
    }
  )
  expect_equal(nrow(module_run(p, "repo_check", references = FALSE)$ownership), 0L)
  expect_equal(n, 0L)
  mo <- module_run(p, "repo_check", references = FALSE, resolve_unknown_dois = TRUE)
  expect_equal(n, 1L)
  expect_equal(mo$ownership$source, "text")
  expect_equal(mo$ownership$context, text)
  expect_match(mo$summary_text, "DIGITAL.CSIC", fixed = TRUE)
})

test_that("only the correct direction on the queried DOI counts, across papers and pages", {
  p <- test_paper(text = "No deposit link.")
  p$info$doi <- "10.1038/s41586-020-2649-2"
  q <- test_paper(text = "The Dryad example.")
  q$info$doi <- "https://doi.org/10.1111/1365-2664.13961"
  s <- test_paper(text = "The Dataverse example.")
  s$info$doi <- "10.1111/1365-2664.14229"
  calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    calls[[length(calls) + 1L]] <<- utils::URLdecode(urls)
    lapply(utils::URLdecode(urls), function(url) {
      second <- grepl("page[number]=2", url, fixed = TRUE)
      if (grepl(p$info$doi, url, fixed = TRUE)) {
        # A qualifying relation to some other DOI must not rescue a hit.
        bad <- dc_records$nature
        bad[[1]]$attributes$relatedIdentifiers[[2]] <- dc_records$dryad[[1]]$attributes$relatedIdentifiers[[1]]
        return(httr2::response_json(body = list(data = bad)))
      }
      if (grepl(s$info$doi, url, fixed = TRUE)) {
        return(httr2::response_json(body = list(data = dc_records$unimi)))
      }
      if (!second) return(httr2::response_json(body = list(data = dc_records$nature,
                                                           meta = list(totalPages = 2L))))
      unsupported <- dc_records$dryad[[1]]
      unsupported$id <- "10.9999/no-repository"
      unsupported$attributes$url <- "https://unrecognised.example/123"
      article <- dc_records$dryad[[1]]
      article$id <- "10.5061/dryad.article"
      article$attributes$types$resourceTypeGeneral <- "JournalArticle"
      httr2::response_json(body = list(data = c(dc_records$dryad, list(unsupported, article))))
    })
  })
  copy <- test_paper(text = "Another copy.")
  copy$info$doi <- q$info$doi
  found <- datacite_related_deposits(paperlist(p, q, s, copy))
  expect_equal(unname(lengths(calls)), c(3L, 1L))
  expect_match(calls[[2]], "10.1111/1365-2664.13961", fixed = TRUE)
  expect_equal(nrow(found), 3L)
  expect_false(p$paper_id %in% found$paper_id)
  expect_equal(sum(found$deposit_doi == "10.5061/dryad.0p2ngf20h"), 2L)
  expect_setequal(found$relation, c("IsCitedBy", "IsSupplementTo"))
  expect_setequal(found$repo_type, c("dryad", "dataverse"))
})

test_that("reverse discovery respects independent ownership and file decisions", {
  p <- test_paper(text = "No repository linked.")
  p$info$doi <- "https://doi.org/10.1111/1365-2664.13961"
  q <- test_paper(text = "Reused data.")
  q$info$doi <- "10.1111/1365-2745.13634"
  local_mocked_bindings(
    .batch_query = function(urls, ...) {
      lapply(urls, function(u) httr2::response_json(body = list(
        data = if (grepl("13961", u)) dc_records$dryad else dc_records$reuse)))
    },
    dryad_info = function(urls, ...) {
      data.frame(dryad_url = urls, doi = .dryad_doi(urls),
                 related = ifelse(grepl("0p2ngf20h", urls), "primary_article:10.1111/1365-2664.13961",
                                  "article:10.1111/1365-2745.13634 | primary_article:10.1111/1365-2745.13999"),
                 files = I(rep(list(list(list(path = "data.csv", size = 10))), length(urls))))
    }
  )
  mo <- module_run(paperlist(p, q), "repo_check", datacite_reverse = TRUE,
                   references = FALSE, peek_zips = FALSE)
  o <- mo$ownership
  expect_equal(nrow(o), 2L)
  expect_true(all(o$source == "datacite"))
  expect_true(all(grepl("DataCite (IsCitedBy)", o$ownership_reason, fixed = TRUE)))
  expect_equal(o$ownership[o$paper_id == p$paper_id], "own_this")
  expect_equal(o$ownership[o$paper_id == q$paper_id], "others_data")
  expect_match(o$ownership_reason[o$paper_id == q$paper_id], "another paper")
  expect_equal(mo$table$paper_id, p$paper_id)
  expect_match(mo$table_not_checked$repo_url, "7sqv9s4sh")
  expect_true(any(grepl("DataCite", mo$report, fixed = TRUE)))
})

test_that("a reverse link alone cannot establish ownership, even when the host fails", {
  p <- test_paper(text = "No repository linked.")
  p$info$doi <- "10.1111/1365-2664.13961"
  local_mocked_bindings(
    .batch_query = function(urls, ...) list(httr2::response_json(body = list(data = dc_records$dryad))),
    dryad_info = function(urls, ...) data.frame(dryad_url = urls, error = "unavailable")
  )
  mo <- module_run(p, "repo_check", datacite_reverse = TRUE, references = FALSE)
  expect_equal(mo$ownership$ownership, "unconfirmed")
  expect_equal(mo$summary_table$repo_n, 0)
  expect_equal(NROW(mo$table), 0L)
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "set aside")
  standalone <- module_run(p, "repo_check", datacite_reverse = TRUE, references = FALSE, check_ownership = FALSE)
  expect_equal(standalone$ownership$ownership, "unconfirmed")
  expect_equal(NROW(standalone$table), 0L)
})

test_that("failures are reported even without deposits and skip_on_api_limit is scoped", {
  p <- test_paper(text = "See 10.20350/digitalCSIC/13825.")
  p$info$doi <- "10.1111/1365-2664.13961"
  previous <- getOption("metacheck.skip_on_api_limit")
  n <- 0L
  local_mocked_bindings(
    doi_ra = function(doi) data.frame(doi, ra = "DataCite", exists = TRUE),
    .repo_doi_records = function(doi) {
      data.frame(doi = doi, url = NA_character_, resource_type = NA_character_, in_datacite = NA)
    },
    .batch_query = function(urls, ...) {
      n <<- n + 1L
      expect_true(getOption("metacheck.skip_on_api_limit"))
      list(httr2::response(status_code = 429L))
    }
  )
  mo <- module_run(p, "repo_check", references = FALSE, resolve_unknown_dois = TRUE,
                   datacite_reverse = TRUE, skip_on_api_limit = TRUE)
  expect_identical(getOption("metacheck.skip_on_api_limit"), previous)
  expect_setequal(mo$lookup_errors$lookup, c("datacite_reverse", "resolve_unknown_dois"))
  expect_match(mo$summary_text, "HTTP 429")
  expect_true(any(grepl("no usable response", mo$report)))
  expect_equal(mo$summary_table$repo_n, 0)
  expect_equal(n, 1L)
  local <- module_run(p, "repo_check", local_only = TRUE, resolve_unknown_dois = TRUE,
                      datacite_reverse = TRUE)
  expect_null(local$lookup_errors)
  expect_equal(n, 1L)
})

test_that("a failed second page keeps the first page and identifies the affected paper", {
  p <- test_paper(text = "An article with no repository link.")
  p$info$doi <- "10.1111/1365-2664.13961"
  q <- test_paper(text = "A successful empty lookup.")
  q$info$doi <- "10.1038/s41586-020-2649-2"
  local_mocked_bindings(.batch_query = function(urls, ...) {
    lapply(utils::URLdecode(urls), function(url) {
      if (grepl("page[number]=2", url, fixed = TRUE)) return(httr2::response(status_code = 503L))
      if (grepl(q$info$doi, url, fixed = TRUE)) {
        return(httr2::response_json(body = list(data = list())))
      }
      httr2::response_json(body = list(data = dc_records$dryad, meta = list(totalPages = 2L)))
    })
  })
  expect_warning(found <- datacite_related_deposits(p), "page 2 HTTP 503")
  expect_equal(found$deposit_doi, "10.5061/dryad.0p2ngf20h")
  known <- data.frame(paper_id = character(), repo_url = character())
  got <- .repo_lookup(paperlist(p, q), known, TRUE, FALSE)
  expect_equal(got$errors$paper_id, p$paper_id)
  expect_equal(got$errors$doi, p$info$doi)
  expect_equal(got$links, found)
})

test_that("known links and own DOIs are excluded per paper, even for marked links", {
  doi <- "10.20350/digitalcsic/13825"
  a <- test_paper(text = "This paper.", url = paste0("https://doi.org/", doi))
  a$info$doi <- doi
  b <- test_paper(text = "We deposited the data here.", url = paste0("https://doi.org/", doi))
  known <- data.frame(paper_id = a$paper_id, repo_url = doi)
  expect_equal(.unknown_doi_mentions(paperlist(a, b), known)$paper_id, b$paper_id)
  resolved <- data.frame(href = "https://digital.csic.es/handle/10261/236117", doi = doi, text_id = 1L)
  expect_equal(.own_text_context(b, resolved$href, resolved)$context, b$text$text)
  expect_true(is.na(.own_text_context(a, resolved$href)$context))
})

test_that("a deposit linked by landing page takes precedence over its DOI per paper", {
  hit <- dc_records$dryad[[1]]
  a <- test_paper(text = paste("Data:", hit$attributes$url))
  b <- test_paper(text = "No link.")
  a$info$doi <- b$info$doi <- "10.1111/1365-2664.13961"
  known <- data.frame(paper_id = a$paper_id, repo_url = hit$attributes$url)
  expect_equal(nrow(.unknown_doi_mentions(a, known)), 0L)
  local_mocked_bindings(.batch_query = function(urls, ...) {
    list(httr2::response_json(body = list(data = list(hit))))
  })
  add <- .repo_lookup(paperlist(a, b), known, TRUE, FALSE)
  expect_equal(add$links$paper_id, b$paper_id)
  expect_equal(add$links$deposit_doi, hit$id)
  expect_equal(nrow(add$errors), 0L)
})

test_that("a malformed DataCite entry leaves the valid deposits and reports the affected DOI", {
  p <- test_paper(text = "No deposit link.")
  p$info$doi <- "10.1111/1365-2664.13961"
  bad <- dc_records$dryad[[1]]
  bad$attributes$relatedIdentifiers <- "invalid"
  local_mocked_bindings(.batch_query = function(urls, ...) {
    list(httr2::response_json(body = list(data = c(dc_records$dryad, list(bad)))))
  })
  known <- data.frame(paper_id = character(), repo_url = character())
  got <- .repo_lookup(p, known, TRUE, FALSE)
  expect_equal(got$links$deposit_doi, dc_records$dryad[[1]]$id)
  expect_equal(got$errors$paper_id, p$paper_id)
  expect_equal(got$errors$doi, p$info$doi)
  expect_match(got$errors$repo_error, "page 1")
})

test_that("an answer with fewer records than DataCite counts is reported", {
  p <- test_paper(text = "No deposit link.")
  p$info$doi <- "10.1111/1365-2664.13961"
  known <- data.frame(paper_id = character(), repo_url = character())
  answer <- function(data, total) {
    local_mocked_bindings(.batch_query = function(urls, ...) {
      list(httr2::response_json(body = list(data = data, meta = list(total = total, totalPages = 1L))))
    })
    .repo_lookup(p, known, TRUE, FALSE)
  }
  empty <- answer(list(), 1L)
  expect_equal(NROW(empty$links), 0L)
  expect_equal(empty$errors$paper_id, p$paper_id)
  expect_match(empty$errors$repo_error, "incomplete results after page 1")
  # the records that did arrive are kept
  short <- answer(dc_records$dryad, length(dc_records$dryad) + 1L)
  expect_equal(short$links$deposit_doi, dc_records$dryad[[1]]$id)
  expect_match(short$errors$repo_error, "incomplete results after page 1")
  expect_equal(nrow(answer(dc_records$dryad, length(dc_records$dryad))$errors), 0L)
  expect_equal(nrow(answer(list(), 0L)$errors), 0L)
})

test_that("a DOI sharing a prefix with a second deposit keeps its own context", {
  p <- test_paper(text = c("Other data at 10.20350/digitalCSIC/138250.",
                           "Data here at 10.20350/digitalCSIC/13825."))
  resolved <- data.frame(href = "https://digital.csic.es/handle/10261/236117",
                         doi = "10.20350/digitalcsic/13825", text_id = 2L)
  expect_equal(.own_text_context(p, resolved$href, resolved)$context, p$text$text[2])
})

test_that("a batch error on a later page keeps the earlier results", {
  p <- test_paper(text = "An article with no repository link.")
  p$info$doi <- "10.1111/1365-2664.13961"
  local_mocked_bindings(.batch_query = function(urls, ...) {
    if (grepl("number%5D=2", urls, fixed = TRUE)) stop("network unavailable")
    list(httr2::response_json(body = list(data = dc_records$dryad, links = list(`next` = "page 2"))))
  })
  expect_warning(found <- datacite_related_deposits(p), "page 2 network unavailable")
  expect_equal(found$deposit_doi, dc_records$dryad[[1]]$id)
})

test_that("a known Zenodo or Figshare article is not looked up in another form", {
  p <- test_paper(text = "See 10.5281/zenodo.13136174 and 10.6084/m9.figshare.18093368.v1.")
  known <- c("https://zenodo.org/records/13136174", "https://figshare.com/articles/dataset/test/18093368")
  expect_equal(nrow(.unknown_doi_mentions(p, known)), 0L)
})

test_that("landing pages and DOIs identify the same record in the optional lookups", {
  known <- c("https://dataverse.unimi.it/dataset.xhtml?persistentId=doi:10.13130/RD_UNIMI/5ZXGIV",
             "https://data.4tu.nl/articles/_/12345/1", "https://data.mendeley.com/datasets/example/1",
             "https://www.openicpsr.org/openicpsr/project/195681/version/V1",
             "https://CRAN.R-project.org/package=foo")
  dois <- c("10.13130/rd_unimi/5zxgiv", "10.4121/12345.v1", "10.17632/example.1",
            "10.3886/E195681V1", "10.32614/CRAN.package.foo")
  expect_equal(.datacite_key(known), .datacite_key(dois))
  p <- test_paper(text = paste(known[1], paste(dois, collapse = " ")))
  expect_equal(nrow(.unknown_doi_mentions(p, known)), 0L)
})

test_that("DataCite supplies addresses, not prose mentioning a code host", {
  u <- c("https://figshare.com/articles/code/my-github-repo/12345678",
         "https://doi.org/10.3886/E195681V1", "https://doi.org/10.32614/CRAN.package.foo",
         "https://github.com/me/myproject", "https://example.org/articles/code/my-github-repo/12345678")
  found <- .route_deposit_urls(u)
  expect_equal(found$address, u[1:4])
  expect_equal(found$repo_type, c("figshare", "icpsr", "cran", "github"))
  expect_equal(found$href[1], u[1])
})

test_that("a finder failure does not discard other repositories", {
  local_mocked_bindings(.repo_link_finders = function() list(
    failed = function(p) stop("unavailable"), dryad = dryad_links))
  expect_warning(found <- .route_deposit_urls(dc_records$dryad[[1]]$attributes$url), "failed link finder")
  expect_equal(found$repo_type, "dryad")
})

test_that("a paper without a URL table can have references", {
  p <- test_paper(text = "See 10.20350/digitalCSIC/13825.")
  p$url <- NULL
  p$section$section_type <- "references"
  expect_equal(nrow(.unknown_doi_mentions(p, character())), 0L)
})

test_that("a Zenodo concept and its versions are one deposit per paper", {
  a <- test_paper(text = "We used the original version.")
  b <- test_paper(text = "No repository linked.")
  a$info$doi <- b$info$doi <- "10.5281/zenodo.24623275"
  local_mocked_bindings(.batch_query = function(urls, ...) {
    list(httr2::response_json(body = list(data = dc_records$zenodo)))
  })
  found <- datacite_related_deposits(a)
  expect_equal(found$deposit_doi, "10.5281/zenodo.24817536")
  for (url in c("https://zenodo.org/records/24602464", "https://doi.org/10.5281/zenodo.24602463")) {
    known <- data.frame(paper_id = a$paper_id, repo_url = url)
    got <- .repo_lookup(paperlist(a, b), known, TRUE, FALSE)
    expect_equal(nrow(got$errors), 0L)
    expect_equal(got$links$paper_id, b$paper_id)
    expect_equal(got$links$deposit_doi, found$deposit_doi)
  }
})

test_that("a known Dataverse dataset also excludes a reverse DOI match", {
  p <- test_paper(text = "Data are linked.")
  p$info$doi <- "10.1111/1365-2664.14229"
  known <- data.frame(paper_id = p$paper_id,
                      repo_url = "https://dataverse.unimi.it/dataset.xhtml?persistentId=doi:10.13130/RD_UNIMI/5ZXGIV")
  local_mocked_bindings(.batch_query = function(urls, ...) {
    list(httr2::response_json(body = list(data = dc_records$unimi)))
  })
  got <- .repo_lookup(p, known, TRUE, FALSE)
  expect_equal(nrow(got$links), 0L)
  expect_equal(nrow(got$errors), 0L)
})

test_that("a relation can identify a DOI by its resolver URL", {
  rec <- dc_records$dryad[[1]]
  d <- "10.1111/1365-2664.13961"
  rel <- list(relatedIdentifierType = "URL", relatedIdentifier = paste0("https://doi.org/", d),
              relationType = "IsCitedBy")
  rec$attributes$relatedIdentifiers <- list(rel)
  expect_equal(.datacite_candidate(rec, d)$deposit_doi, rec$id)
  rec$attributes$relatedIdentifiers[[1]]$relatedIdentifier <- paste0("https://example.org/", d)
  expect_null(.datacite_candidate(rec, d))
})

test_that("a reverse lookup without a DOI is distinguished from a successful empty search", {
  p <- test_paper(text = "No DOI.")
  p$info$doi <- NA_character_
  got <- module_run(p, "repo_check", references = FALSE, datacite_reverse = TRUE)
  expect_match(got$lookup_errors$repo_error, "No valid paper DOI")
  expect_equal(got$lookup_errors$paper_id, p$paper_id)
  p$info$doi <- "10.1111/1365-2664.13961"
  local_mocked_bindings(.batch_query = function(urls, ...) list(httr2::response_json(body = list(data = list()))))
  got <- module_run(p, "repo_check", references = FALSE, datacite_reverse = TRUE)
  expect_equal(nrow(got$lookup_errors), 0L)
})

test_that("a reverse match cannot hide the same link from a second paper's report", {
  a <- test_paper(text = "No deposit linked.")
  a$info$doi <- "10.1111/1365-2745.13634"
  b <- test_paper(text = "We reused data from https://doi.org/10.5061/dryad.7sqv9s4sh.")
  b$info$doi <- "10.1111/1365-2745.99999"
  local_mocked_bindings(
    .batch_query = function(urls, ...) lapply(urls, function(u) httr2::response_json(
      body = list(data = if (grepl("13634", u)) dc_records$reuse else list()))),
    dryad_info = function(urls, ...) data.frame(
      dryad_url = urls, doi = .dryad_doi(urls), related = "primary_article:10.1111/1365-2745.13999",
      files = I(rep(list(list(list(path = "data.csv", size = 10))), length(urls))))
  )
  run <- function() module_run(paperlist(a, b), "repo_check", references = FALSE,
                               datacite_reverse = TRUE, peek_zips = FALSE)
  result <- run()
  expect_match(result$summary_text, "1 linked deposit")
  expect_match(result$summary_text, "set aside")
  expect_equal(NROW(result$table), 0L)
  b$info$doi <- "10.1111/1365-2745.13999"
  result <- run()
  expect_equal(result$table$paper_id, b$paper_id)
  expect_equal(result$table_not_checked$paper_id, a$paper_id)
})
