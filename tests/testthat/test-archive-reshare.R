test_that("reshare_links finds real hyperlinks and a bare-text mention", {
  expect_true(is.function(metacheck::reshare_links))

  paper <- test_paper(url = c(
    "https://reshare.ukdataservice.ac.uk/854001/",
    "https://reshare.ukdataservice.ac.uk/854243",
    "https://doi.org/10.5255/UKDA-SN-854001",
    "https://osf.io/abcde"
  ))
  links <- reshare_links(paper)
  expect_equal(nrow(links), 3)

  by_href <- setNames(links$reshare_id, links$href)
  expect_equal(unname(by_href[["https://reshare.ukdataservice.ac.uk/854001"]]), "854001")
  expect_equal(unname(by_href[["https://reshare.ukdataservice.ac.uk/854243"]]), "854243")
  expect_equal(unname(by_href[["https://doi.org/10.5255/UKDA-SN-854001"]]), "854001")

  # Bare DOI mention in body text, no real hyperlink
  paper_text <- test_paper(text = "data are available at 10.5255/UKDA-SN-854001.")
  links_text <- reshare_links(paper_text)
  expect_equal(nrow(links_text), 1)
  expect_equal(unname(links_text$reshare_id), "854001")

  # Case-insensitivity of the DOI prefix on the url-table (hyperlink) branch
  paper_ci <- test_paper(url = "https://doi.org/10.5255/ukda-sn-854001")
  links_ci <- reshare_links(paper_ci)
  expect_equal(nrow(links_ci), 1)
})


test_that(".reshare_id extracts the eprint id from every citation form", {
  expect_true(is.function(metacheck:::.reshare_id))

  reshare_url <- c(
    "854001",
    "https://reshare.ukdataservice.ac.uk/854001",
    "https://reshare.ukdataservice.ac.uk/854001/",
    "http://reshare.ukdataservice.ac.uk/854001",
    "10.5255/UKDA-SN-854001",
    "https://doi.org/10.5255/UKDA-SN-854001",
    "https://dx.doi.org/10.5255/UKDA-SN-854001",
    "10.5255/ukda-sn-854001",
    "not-a-reshare-id",
    "",
    NA_character_
  )

  ids <- .reshare_id(reshare_url)
  expect_equal(unname(ids), c(
    "854001", "854001", "854001", "854001",
    "854001", "854001", "854001", "854001",
    NA_character_, NA_character_, NA_character_
  ))

  expect_equal(.reshare_id(NULL), character(0))
  expect_equal(.reshare_id(character(0)), character(0))
})

test_that("a deposit on another EPrints data repository is '<host>/<id>' (#637)", {
  expect_true(all(c("datacompass.lshtm.ac.uk", "researchdata.gla.ac.uk", "uclandata.uclan.ac.uk") %in% .eprints_hosts()))
  ids <- .reshare_id(c(
    "https://datacompass.lshtm.ac.uk/id/eprint/4333",
    "https://datacompass.lshtm.ac.uk/4333/",
    "http://researchdata.gla.ac.uk/2235",
    "datacompass.lshtm.ac.uk/4333",
    "https://www.example.org/id/eprint/4333",
    "https://datacompass.lshtm.ac.uk/view/divisions/"
  ))
  expect_equal(unname(ids), c("datacompass.lshtm.ac.uk/4333", "datacompass.lshtm.ac.uk/4333",
                              "researchdata.gla.ac.uk/2235", "datacompass.lshtm.ac.uk/4333", NA, NA))
  # ReShare's own deposits keep their plain id
  expect_equal(.reshare_id("https://reshare.ukdataservice.ac.uk/id/eprint/854001"), "854001")
})

test_that(".reshare_info asks the deposit's own EPrints host (#637)", local({
  asked <- character(0)
  testthat::local_mocked_bindings(.batch_query = function(url, ...) { asked <<- c(asked, url); list(NULL) })
  x <- suppressWarnings(.reshare_info("datacompass.lshtm.ac.uk/4333"))
  y <- suppressWarnings(.reshare_info("854001"))
  expect_equal(asked, c("https://datacompass.lshtm.ac.uk/id/eprint/4333",
                        "https://reshare.ukdataservice.ac.uk/id/eprint/854001"))
  expect_equal(x$error, "unfound")
  expect_warning(.reshare_info("datacompass.lshtm.ac.uk/4333"), "could not be found on datacompass.lshtm.ac.uk")
}))

test_that("eprints_links finds links, mentions and DOIs on every EPrints repository (#637)", local({
  asked <- character(0)
  # DataCite's records: a dataset, and a thesis on the same repository
  testthat::local_mocked_bindings(.repo_doi_records = function(doi) {
    asked <<- c(asked, doi)
    d <- tolower(doi)
    data.frame(doi = d,
               url = ifelse(grepl("00001411", d), "https://datacompass.lshtm.ac.uk/id/eprint/1411",
                            "https://datacompass.lshtm.ac.uk/id/eprint/77"),
               resource_type = ifelse(grepl("00001411", d), "Dataset", "Dissertation"),
               in_datacite = TRUE)
  })
  paper <- test_paper(
    text = c("Data are at researchdata.gla.ac.uk/2235/ and doi:10.17037/DATA.00001411.",
             "Methods follow 10.1016/j.cognition.2020.104 and 10.5255/UKDA-SN-854001.",
             "Our earlier thesis is 10.17037/THESIS.77."),
    url = "https://datacompass.lshtm.ac.uk/id/eprint/4333")
  links <- eprints_links(paper)
  # the thesis is left out before anything is read
  expect_setequal(links$reshare_id, c("datacompass.lshtm.ac.uk/4333", "researchdata.gla.ac.uk/2235",
                                      "datacompass.lshtm.ac.uk/1411", "854001"))
  # only DOIs under an EPrints repository's prefix are looked up
  expect_setequal(asked, c("10.17037/DATA.00001411", "10.17037/THESIS.77"))
  # ReShare's own links are found as before
  expect_equal(reshare_links(paper)$reshare_id, "854001")
}))


# ReShare's server for the tests below: the parts of deposit 854001 that
# .reshare_info() reads, with a made-up creator and made-up files. A nonexistent
# eprint gets HTTP 401, not 404 (confirmed live 2026-10-05).
reshare_server <- function(req) {
  if (req$url != "https://reshare.ukdataservice.ac.uk/id/eprint/854001")
    return(httr2::response(401))
  httr2::response_json(body = list(
    eprintid = 854001L, type = "data_collection", doi = "10.5255/UKDA-SN-854001",
    title = "Architectures of displacement",
    creators = list(list(name = list(given = "Ada", family = "Smith"))),
    documents = list(
      list(content = "data", files = list(list(filename = "interviews.zip"))),
      list(content = "readme", files = list(list(filename = "readme.txt"))))))
}

test_that(".reshare_info reads the metadata of a public deposit", {
  httr2::local_mocked_responses(reshare_server)
  info <- metacheck:::.reshare_info("854001")

  expect_false("error" %in% names(info))
  expect_equal(info$reshare_id, "854001")
  expect_equal(info$doi, "10.5255/UKDA-SN-854001")
  expect_equal(info$title, "Architectures of displacement")
  expect_equal(info$authors[[1]], "Ada Smith")
  # one entry per file, with the kind of the document it is in
  expect_equal(vapply(info$files[[1]], \(f) f$filename, ""), c("interviews.zip", "readme.txt"))
  expect_equal(vapply(info$files[[1]], \(f) f$content, ""), c("data", "readme"))
})


test_that("reshare_info warns and marks error for a nonexistent eprint", {
  # .reshare_info()'s `!= 200` check treats any non-200 identically; this
  # test pins down ReShare's real status code (401) so a future refactor that
  # special-cased "404 means not found" would not silently mishandle it.
  local_mocked_bindings(online = \(...) TRUE)
  httr2::local_mocked_responses(reshare_server)
  expect_warning(
    info <- reshare_info("999999999"),
    "could not be found"
  )
  expect_equal(info$error, "unfound")
})


test_that("reshare_info drops a stale pre-existing reshare_id column before recomputing it", {
  # Regression guard for the table/ids/left_join fix archive-reshare.R's own
  # comment describes: passing reshare_links()'s own output (which already
  # has a reshare_id column) back into reshare_info() must not leave a
  # stale value, or a .x/.y suffix column, in the result.
  local_mocked_bindings(online = \(...) TRUE)
  httr2::local_mocked_responses(reshare_server)
  table <- data.frame(
    reshare_url = "https://reshare.ukdataservice.ac.uk/854001",
    reshare_id = "WRONG_STALE_VALUE",
    stringsAsFactors = FALSE
  )
  result <- reshare_info(table, id_col = "reshare_url")

  expect_false(any(grepl("\\.x$|\\.y$", names(result))))
  expect_equal(result$reshare_id, "854001")
})

test_that("reshare_links keeps a DOI's edition (#634)", {
  paper <- test_paper("UK Data Service. SN: 5050, http://doi.org/10.5255/UKDA-SN-5050-20 here.")
  obs <- reshare_links(paper)
  expect_equal(obs$href, "http://doi.org/10.5255/UKDA-SN-5050-20")
  expect_equal(unname(obs$reshare_id), "5050")
})
