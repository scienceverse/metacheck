test_that("GROBID footnotes/endnotes preserve and repair split dataset DOIs", {
  tei <- paste0(
    '<TEI xmlns="http://www.tei-c.org/ns/1.0"><teiHeader><fileDesc>',
    '<titleStmt><title>Storied Statistics</title></titleStmt>',
    '<sourceDesc><biblStruct><analytic><title>Storied Statistics</title></analytic></biblStruct></sourceDesc>',
    '</fileDesc></teiHeader><text><body><div><head>Intro</head><p>See footnote 1.</p></div>',
    '<note place="foot" n="1">4TU.ResearchData dataset. https://doi.org/10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199.</note>',
    '<note place="end" n="2">Supplementary code at https://doi.org/10.5281/zenodo.13136174.</note>',
    '</body></text></TEI>'
  )
  tf <- tempfile(fileext = ".tei.xml")
  on.exit(unlink(tf), add = TRUE)
  writeLines(tei, tf)
  p <- suppressWarnings(.grobid_to_bibr12(tf))
  links_4tu <- researchdata4tu_links(p)
  expect_true(any(grepl("6ec9e536-afd3-468a-9ca3-8a5b5ad3c199", links_4tu$href, fixed = TRUE)))
  links_zen <- zenodo_links(p)
  expect_true(any(grepl("13136174", links_zen$href, fixed = TRUE)))
})

test_that("unknown_doi_links routes non-publication DataCite DOIs to host (#786)", {
  p <- test_paper(
    text = c(
      "Data are available at https://doi.org/10.20350/digitalCSIC/13825.",
      "Also citing an article https://doi.org/10.1234/journal.article.1."
    )
  )
  p$info$doi <- "10.1063/5.0325415"

  testthat::local_mocked_bindings(
    .repo_doi_records = function(doi) {
      data.frame(
        doi = doi,
        url = ifelse(grepl("digitalcsic", doi), "https://digital.csic.es/handle/10261/12345",
                     "https://publisher.example/paper"),
        resource_type = ifelse(grepl("digitalcsic", doi), "Dataset", "JournalArticle"),
        in_datacite = rep(TRUE, length(doi)),
        stringsAsFactors = FALSE
      )
    }
  )
  found <- unknown_doi_links(p)
  expect_equal(nrow(found), 1L)
  expect_match(found$href, "digital\\.csic\\.es")
  expect_equal(found$doi, "10.20350/digitalcsic/13825")
})

test_that("datacite_related_deposits finds deposits naming the paper DOI (#786)", {
  p <- test_paper(text = "Data availability statement in references.")
  p$info$doi <- "10.1063/5.0325415"

  fake_json <- list(
    data = list(
      list(
        id = "10.60893/figshare.jcp.32060235",
        attributes = list(
          types = list(resourceTypeGeneral = "Dataset"),
          titles = list(list(title = "Supplementary Information")),
          url = "https://figshare.com/articles/dataset/Supplementary/32060235"
        )
      )
    )
  )
  fake_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "application/json"),
    body = charToRaw(jsonlite::toJSON(fake_json, auto_unbox = TRUE))
  )
  testthat::local_mocked_bindings(
    .mc_request = function(url, ...) httr2::request(url)
  )
  httr2::local_mocked_responses(function(req) fake_resp)

  found <- datacite_related_deposits(p)
  expect_equal(nrow(found), 1L)
  expect_equal(found$deposit_doi, "10.60893/figshare.jcp.32060235")
  expect_equal(found$repo_type, "figshare")
})
