# What the report says about a record depends on what its host answered:
# "unfound" only when the host said that it does not have the record (#541).

no_answer <- function(req) {
  rlang::abort("Failed to perform HTTP request.", class = c("httr2_failure", "httr2_error"))
}
status_answer <- function(status) function(req) httr2::response(status, url = req$url)

test_that(".unread_reason names why a record was not read", {
  reason <- function(status, ...) .unread_reason(httr2::response(status), "host.org", ...)
  expect_equal(reason(404), "unfound")
  expect_equal(reason(410), "unfound")
  expect_equal(reason(403), "host.org refused the request (HTTP 403)")
  expect_equal(reason(401), "host.org refused the request (HTTP 401)")
  expect_equal(reason(401, gone = c(401L, 404L)), "unfound")
  expect_equal(reason(429), "the rate limit of host.org was reached (HTTP 429)")
  expect_equal(reason(408), "host.org did not answer (HTTP 408)")
  expect_equal(reason(503), "host.org did not answer (HTTP 503)")
  # an answer, but not the record
  expect_equal(reason(200), "parse_error")
  expect_equal(reason(202), "parse_error")
  expect_equal(.unread_reason(NULL, "host.org"), "host.org did not answer")
  expect_equal(.unread_text("unfound", " is gone"), " is gone")
  expect_equal(.unread_text("host.org did not answer"), " could not be read: host.org did not answer")
})

test_that("a repository whose host is down or refuses is not reported as unfound (#541)", {
  local_mocked_bindings(online = \(...) TRUE)
  readers <- list(
    zenodo.org = \() zenodo_info("https://zenodo.org/records/2669586"),
    datadryad.org = \() dryad_info("https://doi.org/10.5061/dryad.6wwpzgmxt"),
    dataverse.harvard.edu = \() dataverse_info("https://doi.org/10.7910/DVN/TJCLKP"),
    api.figshare.com = \() figshare_info("https://figshare.com/articles/dataset/x/18093368"),
    data.4tu.nl = \() researchdata4tu_info("https://data.4tu.nl/articles/dataset/some_title/16766929"),
    data.mendeley.com = \() mendeley_info("https://data.mendeley.com/datasets/vjtxybrc28/1"),
    reshare.ukdataservice.ac.uk = \() reshare_info("https://reshare.ukdataservice.ac.uk/854433/"),
    arcticdata.io = \() dataone_info("https://doi.org/10.18739/A2RJ48V9W"),
    data.cnra.ca.gov = \() ckan_info("https://data.cnra.ca.gov/dataset/statewide-crop-mapping"),
    ecommons.cornell.edu = \() .dspace7_info("ecommons.cornell.edu", handle = "1813/12345"),
    ecommons.cornell.edu = \() .dspace7_info("ecommons.cornell.edu", uuid = "11111111-2222-3333-4444-555555555555"),
    www.psycharchives.org = \() psycharchives_info("https://hdl.handle.net/20.500.12034/2100"),
    services.fsd.tuni.fi = \() fsd_info("https://services.fsd.tuni.fi/catalogue/FSD2653"),
    ldbase.org = \() ldbase_info("https://ldbase.org/datasets/38d4a723-c167-4908-a250-2cf29a4ff49b")
  )
  for (i in seq_along(readers)) {
    host <- names(readers)[[i]]
    error <- function(answer) {
      httr2::with_mocked_responses(answer, suppressMessages(suppressWarnings(readers[[i]]())))$error
    }
    expect_equal(error(status_answer(404)), "unfound", label = host)
    expect_equal(error(status_answer(403)), paste(host, "refused the request (HTTP 403)"), label = host)
    expect_equal(error(status_answer(429)), sprintf("the rate limit of %s was reached (HTTP 429)", host), label = host)
    expect_equal(error(status_answer(503)), paste(host, "did not answer (HTTP 503)"), label = host)
    expect_equal(error(no_answer), paste(host, "did not answer"), label = host)
  }
  # the answers two hosts give for a record they do not have
  error_of <- \(status, read) httr2::with_mocked_responses(status_answer(status), suppressWarnings(read()))$error
  expect_equal(error_of(400, readers$data.mendeley.com), "unfound")
  expect_equal(error_of(401, readers$reshare.ukdataservice.ac.uk), "unfound")
  # LDbase: an answer without a page
  expect_equal(error_of(200, readers$ldbase.org), "parse_error")
  # DSpace and FSD: something else in place of the record
  not_the_record <- list(
    page = \(req) httr2::response(200, url = req$url, headers = "Content-Type: text/html", body = charToRaw("<html><br></html>")),
    xhtml = \(req) httr2::response(200, url = req$url, headers = "Content-Type: text/html", body = charToRaw("<html></html>")),
    message = \(req) httr2::response_json(url = req$url, body = list(message = "Try again later")),
    text = \(req) httr2::response_json(url = req$url, body = "Too many requests"),
    empty = \(req) httr2::response_json(url = req$url, body = list()),
    login = \(req) httr2::response(302, url = req$url, headers = "Location: /login"))
  for (answer in names(not_the_record)) {
    for (host in c("ecommons.cornell.edu", "www.psycharchives.org", "services.fsd.tuni.fi")) {
      for (read in readers[names(readers) == host])
        expect_equal(httr2::with_mocked_responses(not_the_record[[answer]], suppressWarnings(read()))$error,
                     "parse_error", label = paste(host, answer))
    }
  }
})

test_that("a DSpace link that names no item is not reported as unfound (#541)", {
  # nothing is asked, or the server has no item under the number in the link
  uuid <- "11111111-2222-3333-4444-555555555555"
  asked <- character(0)
  answer <- function(req) {
    asked <<- c(asked, req$url)
    if (grepl("/pid/find", req$url))
      return(httr2::response(302, headers = paste0("Location: https://conservancy.umn.edu/server/api/core/collections/", uuid)))
    httr2::response(404)
  }
  error <- \(url, read) unname(attr(httr2::with_mocked_responses(answer, suppressWarnings(read(url))), "error"))
  for (path in c("bitstreams/%s/download", "collections/%s", "communities/%s", "drum"))
    expect_equal(error(paste0("https://conservancy.umn.edu/", sub("%s", uuid, path)), dspace7_file_download),
                 "the link names no item", label = path)
  # the address of an item in PsychArchives' present pages
  expect_equal(error(paste0("https://www.psycharchives.org/en/item/", uuid), psycharchives_file_download),
               "no handle in the link")
  expect_length(asked, 0)
  # the handle of a collection
  expect_equal(error("https://conservancy.umn.edu/handle/11299/166578", dspace7_file_download), "parse_error")
  # items: the server is asked, and does not have them
  for (path in c("items/%s", "items/%s/full", "entities/publication/%s"))
    expect_equal(error(paste0("https://conservancy.umn.edu/", sub("%s", uuid, path)), dspace7_file_download),
                 "unfound", label = path)
})

test_that("CRAN: a database that is down or refuses is not a package that does not exist (#541)", {
  error <- \(answer) httr2::with_mocked_responses(answer, cran_info("https://CRAN.R-project.org/package=lme4"))$error
  expect_equal(error(status_answer(404)), "unfound")
  expect_equal(error(status_answer(403)), "unreachable")
  expect_equal(error(no_answer), "unreachable")
  # a web page or a message in place of the record; so for ArrayExpress
  for (text in c("<html></html>", '"Too many requests"')) {
    other <- \(req) httr2::response(200, body = charToRaw(text))
    expect_equal(error(other), "unreachable", label = text)
    expect_equal(httr2::with_mocked_responses(other, seq_archive_info(
      "https://www.ebi.ac.uk/biostudies/arrayexpress/studies/E-MTAB-6487"))$error, "unreachable", label = text)
  }
})

test_that("4TU: a DOI that doi.org gave no answer for is not a record that does not exist (#541)", {
  local_mocked_bindings(online = \(...) TRUE)
  url <- "https://doi.org/10.4121/uuid:04b25e70-ca3e-489f-9510-36385c1a4104"
  # 4TU does not have a record under the uuid of such a DOI
  info <- \(doi_org) httr2::with_mocked_responses(
    \(req) if (grepl("^https://doi.org/", req$url)) doi_org else httr2::response(404),
    suppressMessages(suppressWarnings(researchdata4tu_info(url))))
  expect_equal(info(httr2::response_json(404, body = list(responseCode = 100)))$error, "unfound")
  down <- info(httr2::response(503))
  expect_equal(down$error, "doi.org did not answer")
  expect_true(all(names(.figshare_info_cols) %in% names(down)))
})

test_that("Figshare: a link whose article could not be looked up says why (#541)", {
  # a project, a collection or a DOI without an article id has no record that
  # could give the reason: the link came back without one, and repo_check
  # counted it as an empty repository
  local_mocked_bindings(online = \(...) TRUE)
  links <- c("https://figshare.com/projects/A_project/133332",
             "https://figshare.com/collections/A_collection/5519235",
             "https://doi.org/10.15482/USDA.ADC/1529590")
  info <- \(answer, x = links) httr2::with_mocked_responses(answer, suppressMessages(suppressWarnings(figshare_info(x))))
  down <- info(status_answer(503))
  expect_equal(down$figshare_url, links)
  expect_equal(down$error, rep("api.figshare.com did not answer (HTTP 503)", 3))
  expect_true(all(names(.figshare_info_cols) %in% names(down)))
  expect_equal(info(status_answer(404))$error, rep("unfound", 3))
  # a web page in place of the list of articles
  page <- \(req) httr2::response(200, headers = "Content-Type: text/html", body = charToRaw("<html></html>"))
  expect_equal(info(page)$error, rep("parse_error", 3))
  # a project without an article is empty, not unread
  none <- info(\(req) httr2::response_json(body = list()), links[1])
  expect_true(is.null(none$error) || is.na(none$error))
  # beside an article that was read
  one <- function(req) {
    if (!grepl("/articles/18093368$", req$url)) return(httr2::response(503))
    httr2::response_json(body = list(id = 18093368, title = "A data set", doi = "10.6084/m9.figshare.18093368", files = list()))
  }
  both <- info(one, c("https://figshare.com/articles/dataset/x/18093368", links[1]))
  expect_equal(both$title, c("A data set", NA))
  expect_equal(both$error, c(NA, "api.figshare.com did not answer (HTTP 503)"))
  # a table with a column `error` of its own keeps it
  own <- info(status_answer(503), data.frame(figshare_url = links[1:2], error = c("a", "b")))
  expect_equal(own$error, c("a", "b"))
  expect_equal(own$error.figshare, rep("api.figshare.com did not answer (HTTP 503)", 2))
  expect_true(all(names(.figshare_info_cols) %in% names(own)))
  # links given as a factor
  factors <- info(status_answer(503), data.frame(figshare_url = factor(links, levels = rev(links))))
  expect_equal(factors$error, down$error)
  # beside a project without an article: no record was read either
  half <- info(\(req) if (grepl("133332", req$url)) httr2::response(503) else httr2::response_json(body = list()), links[1:2])
  expect_equal(half$error, c("api.figshare.com did not answer (HTTP 503)", NA))
  expect_true(all(names(.figshare_info_cols) %in% names(half)))
})

test_that("GitHub and GitLab: a repository is not empty or missing when they are down or refuse (#541)", {
  listed <- \(answer, f, url) httr2::with_mocked_responses(answer, suppressMessages(f(url)))
  hub <- \(answer) listed(answer, github_tree_files, "https://github.com/owner/repo")
  lab <- \(answer) listed(answer, gitlab_tree_files, "https://gitlab.com/grp/proj")
  for (status in c(403, 503)) {
    reason <- if (status == 403) "refused the request (HTTP 403)" else "did not answer (HTTP 503)"
    expect_true(hub(status_answer(status))$gated)
    expect_equal(hub(status_answer(status))$reason, paste("GitHub", reason))
    expect_equal(lab(status_answer(status))$reason, paste("GitLab", reason))
    # not kept for later runs
    expect_false(.repo_info_list_ok(hub(status_answer(status))))
  }
  expect_equal(hub(no_answer)$reason, "GitHub did not answer")
  expect_equal(lab(no_answer)$reason, "GitLab did not answer")
  expect_equal(hub(status_answer(404))$reason, "invalid or inaccessible GitHub repository")
  expect_equal(lab(status_answer(404))$reason, "invalid or inaccessible GitLab repository")

  # a repository without a commit: GitHub answers 409 for its files
  empty <- function(req) {
    if (grepl("/git/trees/", req$url)) return(httr2::response(409))
    if (grepl("/contents/", req$url)) return(httr2::response_json(404, body = list(message = "This repository is empty.")))
    if (grepl("^https://github.com/", req$url)) return(httr2::response(200))
    httr2::response_json(body = list(default_branch = "main"))
  }
  expect_false(hub(empty)$gated)
  expect_null(hub(empty)$files)
  # GitLab refuses the list of files
  refused <- function(req) {
    if (grepl("/repository/tree", req$url)) httr2::response(403) else httr2::response_json(body = list(default_branch = "main"))
  }
  expect_true(lab(refused)$gated)
})

test_that("repo_check names a repository it could not reach, and does not call it empty (#541)", {
  local_mocked_bindings(online = \(...) TRUE)
  llm_use(FALSE)
  paper <- test_paper(text = c("Data: https://zenodo.org/records/2669586", "Code: https://github.com/owner/repo",
                               "Materials: https://www.psycharchives.org/handle/20.500.12034/2100",
                               "Scans: https://conservancy.umn.edu/handle/11299/208294"))
  mo <- httr2::with_mocked_responses(status_answer(503), suppressWarnings(
    module_run(paper, "repo_check", references = FALSE, peek_zips = FALSE)))
  expect_equal(mo$summary_table$repo_unchecked, 4)
  for (host in c("zenodo.org", "GitHub", "www.psycharchives.org", "conservancy.umn.edu"))
    expect_match(mo$summary_text, paste(host, "did not answer (HTTP 503)"), fixed = TRUE)
  expect_no_match(mo$summary_text, "unfound|empty repositor")
})
