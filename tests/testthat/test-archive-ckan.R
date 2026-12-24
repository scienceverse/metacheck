# CKAN data portals (#637; R/archive-ckan.R). Offline: the portal's answer
# and DataCite's records are stood in for.

test_that(".ckan_id reads every CKAN dataset address", {
  expect_true(all(c("data.cnra.ca.gov", "envidat.ch", "data.nhm.ac.uk", "open.canada.ca") %in% .ckan_hosts()))
  ids <- .ckan_id(c(
    "https://data.cnra.ca.gov/dataset/statewide-crop-mapping",
    "https://www.envidat.ch/#/metadata/chelsa-climatologies",
    "http://data.nhm.ac.uk/dataset/8c67d782-c01d-4807-8913-f57d0daabf35",
    "https://open.canada.ca/data/en/dataset/0c0a6e7b-4c1d-4b6f-9b1e-1a2b3c4d5e6f",
    "https://data.cnra.ca.gov/dataset/6c3d65e3/resource/1",
    "https://data.cnra.ca.gov/organization/cdfa",
    "https://www.example.org/dataset/x"
  ))
  expect_equal(ids, c("data.cnra.ca.gov/statewide-crop-mapping", "www.envidat.ch/chelsa-climatologies",
                      "data.nhm.ac.uk/8c67d782-c01d-4807-8913-f57d0daabf35",
                      "open.canada.ca/0c0a6e7b-4c1d-4b6f-9b1e-1a2b3c4d5e6f",
                      "data.cnra.ca.gov/6c3d65e3", NA, NA))
})

test_that(".ckan_info lists the portal's own files, not links to other websites", local({
  asked <- character(0)
  body <- list(result = list(
    title = "Statewide Crop Mapping", license_title = "Creative Commons Attribution", doi = "10.1/x",
    author = "California DWR", resources = list(
      list(name = "Crop map 2024", format = "ZIP", size = 176115282, url_type = "upload",
           url = "https://data.cnra.ca.gov/dataset/6c3d/resource/1/download/i15_crop_2024.zip"),
      list(name = "Map service", format = "Data", url_type = "",
           url = "https://www.arcgis.com/home/item.html?id=39b6"),
      list(name = "Readme", format = "PDF", size = 2000, url_type = "",
           url = "https://data.cnra.ca.gov/dataset/6c3d/resource/2/download"))))
  testthat::local_mocked_bindings(.batch_query = function(url, ...) {
    asked <<- c(asked, url)
    list(httr2::response_json(body = body))
  })
  x <- ckan_info("https://data.cnra.ca.gov/dataset/statewide-crop-mapping")
  expect_equal(asked, "https://data.cnra.ca.gov/api/3/action/package_show?id=statewide-crop-mapping")
  expect_equal(x$title, "Statewide Crop Mapping")
  expect_equal(x$license, "Creative Commons Attribution")
  expect_true(is.na(x$error))
  f <- x$files[[1]]
  # the ArcGIS page is left out; a file without a name in its address is
  # named after the resource and its format
  expect_equal(f$file_name, c("i15_crop_2024.zip", "Readme.pdf"))
  expect_equal(f$file_size, c(176115282, 2000))
}))

test_that(".ckan_info marks a dataset the portal does not have", local({
  testthat::local_mocked_bindings(.batch_query = function(url, ...) list(httr2::response(status_code = 404)))
  x <- ckan_info("https://data.cnra.ca.gov/dataset/none")
  expect_equal(x$error, "unfound")
}))

test_that("ckan_links finds dataset links and DOIs of CKAN portals", local({
  asked <- character(0)
  testthat::local_mocked_bindings(.repo_doi_records = function(doi) {
    asked <<- c(asked, doi)
    data.frame(doi = tolower(doi), url = "https://www.envidat.ch/#/metadata/chelsa-climatologies",
               resource_type = "Dataset", in_datacite = TRUE)
  })
  paper <- test_paper(
    text = c("Crops were mapped from data.cnra.ca.gov/dataset/statewide-crop-mapping.",
             "Climate data: doi:10.16904/envidat.228 and 10.1016/j.cognition.2020.104."))
  links <- ckan_links(paper)
  expect_setequal(links$ckan_id, c("data.cnra.ca.gov/statewide-crop-mapping", "www.envidat.ch/chelsa-climatologies"))
  expect_equal(asked, "10.16904/envidat.228")
  # a paper without CKAN links gives an empty table with the columns
  # repo_check takes
  none <- ckan_links(test_paper(text = "No data."))
  expect_equal(nrow(none), 0)
  expect_true(all(c("paper_id", "href") %in% names(none)))
}))

test_that("ckan_info, cran_info and icpsr_info return a table of links with the records joined (A1-19c)", local({
  # they returned one row per distinct link, without the table's other
  # columns; the other *_info() functions return the table they were given
  json <- function(x) httr2::response(200L, headers = list(`Content-Type` = "application/json"),
                                      body = charToRaw(jsonlite::toJSON(x, auto_unbox = TRUE)))
  testthat::local_mocked_bindings(
    .batch_query = function(urls, ...) lapply(urls, function(u) {
      if (grepl("package_show", u)) return(json(list(result = list(title = "A CKAN dataset"))))
      json(list(data = list(attributes = list(titles = list(list(title = "An ICPSR deposit"))))))
    }),
    .seq_fetch = function(url) list(text = '{"Package":"Reol","Title":"A CRAN package"}', unreachable = FALSE))
  cases <- list(
    ckan_info = c("https://data.cnra.ca.gov/dataset/statewide-crop-mapping", "A CKAN dataset", ".ckan"),
    cran_info = c("https://CRAN.R-project.org/package=Reol", "A CRAN package", ".cran"),
    icpsr_info = c("https://doi.org/10.3886/E195681V1", "An ICPSR deposit", ".icpsr"))
  for (f in names(cases)) {
    u <- cases[[f]][[1]]; title <- cases[[f]][[2]]; suffix <- cases[[f]][[3]]
    tb <- data.frame(text_id = 1:4, link = c(u, NA, u, ""), note = letters[1:4])
    info <- get(f)(tb, id_col = "link")
    # one row per row of the table, its columns kept and first
    expect_equal(nrow(info), 4, label = f)
    expect_equal(names(info)[1:3], names(tb), label = f)
    expect_equal(info$note, tb$note, label = f)
    expect_equal(info$title, c(title, NA, title, NA), label = f)
    expect_equal(info$error, rep(NA_character_, 4), label = f)
    # by number, and a column the table already has gets the suffix
    tb2 <- data.frame(link = u, title = "the paper's own")
    info <- get(f)(tb2, id_col = 1)
    expect_equal(info$title, "the paper's own", label = f)
    expect_equal(info[[paste0("title", suffix)]], title, label = f)
    # a table without a link to look up keeps its rows, with empty records
    info <- get(f)(data.frame(link = c(NA, ""), n = 1:2))
    expect_equal(nrow(info), 2, label = f)
    expect_true(all(c("title", "error") %in% names(info)), label = f)
    expect_true(all(is.na(info$title)), label = f)
    # a vector gives one row per distinct link, as before
    info <- get(f)(c(u, NA, u, ""))
    expect_equal(nrow(info), 1, label = f)
    expect_equal(info[[1]], u, label = f)
    expect_equal(nrow(get(f)(character(0))), 0, label = f)
  }
}))
