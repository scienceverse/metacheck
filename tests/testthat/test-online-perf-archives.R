test_that("zenodo_info batches multiple uncached records in one .batch_query call", {
  local_mocked_bindings(online = \(...) TRUE)
  batch_calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    batch_calls[[length(batch_calls) + 1L]] <<- urls
    lapply(urls, function(u) {
      rid <- sub("^.*/", "", u)
      if (identical(rid, "999")) return(httr2::response(status_code = 404L))
      httr2::response_json(body = list(
        id = as.integer(rid),
        doi = paste0("10.5281/zenodo.", rid),
        metadata = list(title = paste("Zen", rid), resource_type = list(type = "dataset")),
        files = list()
      ))
    })
  })

  out <- suppressWarnings(zenodo_info(c(
    "https://zenodo.org/records/101",
    "https://zenodo.org/records/999",
    "https://zenodo.org/records/102"
  )))
  expect_length(batch_calls, 1L)
  expect_length(batch_calls[[1L]], 3L)
  expect_equal(out$title, c("Zen 101", NA_character_, "Zen 102"))
})

test_that("mendeley_info and reshare_info batch uncached records and yield to native mocks", {
  local_mocked_bindings(online = \(...) TRUE)

  md_calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    md_calls[[length(md_calls) + 1L]] <<- urls
    lapply(urls, function(u) {
      id <- sub("^.*/", "", u)
      if (identical(id, "miss00")) return(httr2::response(status_code = 404L))
      httr2::response_json(body = list(
        id = id, name = paste("MD", id), doi = list(id = paste0("10.17632/", id, ".1")),
        contributors = list(list(first_name = "Ada", last_name = "Lovelace")),
        data_licence = list(short_name = "CC BY 4.0"), files = list()
      ))
    })
  })
  md_out <- suppressWarnings(mendeley_info(c(
    "https://data.mendeley.com/datasets/aaa111",
    "https://data.mendeley.com/datasets/miss00",
    "https://data.mendeley.com/datasets/bbb222"
  )))
  expect_length(md_calls, 1L)
  expect_length(md_calls[[1L]], 3L)
  expect_equal(md_out$title, c("MD aaa111", NA_character_, "MD bbb222"))

  # Mocking .mendeley_info directly bypasses fetch_many cleanly
  direct_hits <- character(0)
  local_mocked_bindings(.mendeley_info = function(id, pb = NULL) {
    direct_hits <<- c(direct_hits, id)
    data.frame(mendeley_id = id, title = paste("Direct", id), stringsAsFactors = FALSE)
  })
  md_direct <- mendeley_info(c("https://data.mendeley.com/datasets/aaa111",
                               "https://data.mendeley.com/datasets/bbb222"))
  expect_equal(direct_hits, c("aaa111", "bbb222"))
  expect_equal(md_direct$title, c("Direct aaa111", "Direct bbb222"))

  # ReShare batching
  rs_calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    rs_calls[[length(rs_calls) + 1L]] <<- urls
    lapply(urls, function(u) {
      id <- sub("^.*/", "", u)
      httr2::response_json(body = list(
        eprintid = as.integer(id), title = paste("RS", id), type = "dataset",
        doi = paste0("10.5255/UKDA-SN-", id), creators = list(), documents = list()
      ))
    })
  })
  rs_out <- reshare_info(c("https://reshare.ukdataservice.ac.uk/854001",
                           "https://reshare.ukdataservice.ac.uk/854002"))
  expect_length(rs_calls, 1L)
  expect_length(rs_calls[[1L]], 2L)
  expect_equal(rs_out$title, c("RS 854001", "RS 854002"))
})

test_that("dataverse_info interleaves hosts and respects narrow legacy .batch_query mocks", {
  local_mocked_bindings(online = \(...) TRUE)

  dv_calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    dv_calls[[length(dv_calls) + 1L]] <<- urls
    lapply(urls, function(u) {
      pid <- sub("^.*persistentId=doi:", "", u)
      httr2::response_json(body = list(
        status = "OK",
        data = list(
          persistentUrl = paste0("https://doi.org/", pid),
          latestVersion = list(
            metadataBlocks = list(citation = list(fields = list(
              list(typeName = "title", value = paste("DV", pid))
            ))),
            files = list()
          )
        )
      ))
    })
  })
  dv_urls <- c(
    "https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/H1",
    "https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/H2",
    "https://dataverse.nl/dataset.xhtml?persistentId=doi:10.34894/NL1",
    "https://dataverse.nl/dataset.xhtml?persistentId=doi:10.34894/NL2"
  )
  out <- dataverse_info(dv_urls)
  expect_length(dv_calls, 1L)
  expect_length(dv_calls[[1L]], 4L)
  # Round-robin interleaved across the 2 hosts
  hosts_sent <- vapply(dv_calls[[1L]], \(u) httr2::url_parse(u)$hostname, character(1), USE.NAMES = FALSE)
  expect_equal(hosts_sent[1:2], c("dataverse.harvard.edu", "dataverse.nl"))
  # Output rows match original input order
  expect_equal(out$title, c("DV 10.7910/DVN/H1", "DV 10.7910/DVN/H2",
                            "DV 10.34894/NL1", "DV 10.34894/NL2"))

  # Legacy narrow-signature mock without `...` returning 1-element list works cleanly
  local_mocked_bindings(.batch_query = function(urls, msg = NULL, req_func = identity) {
    list(httr2::response(status_code = 404L))
  })
  out_legacy <- suppressWarnings(dataverse_info(dv_urls[1:2]))
  expect_equal(out_legacy$error, c("unfound", "unfound"))
})

test_that("dryad_info batches metadata and page-1 file listings in two waves", {
  local_mocked_bindings(online = \(...) TRUE, .dryad_warn_if_no_key = function() invisible(NULL))
  waves <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    waves[[length(waves) + 1L]] <<- urls
    lapply(urls, function(u) {
      if (grepl("/api/v2/datasets/", u, fixed = TRUE)) {
        id <- utils::URLdecode(sub("^.*/datasets/doi%3A", "", u))
        return(httr2::response_json(body = list(
          identifier = paste0("doi:", id), title = paste("Dryad", id),
          authors = list(), storageSize = 42L,
          `_links` = list(`stash:version` = list(href = paste0("/api/v2/versions/", gsub("[^0-9]", "", id))))
        )))
      }
      httr2::response_json(body = list(
        total = 1L,
        `_embedded` = list(`stash:files` = list(list(path = "d.csv", size = 42L))),
        `_links` = list()
      ))
    })
  })
  out <- dryad_info(c("https://doi.org/10.5061/dryad.101", "https://doi.org/10.5061/dryad.102"))
  expect_length(waves, 2L)
  expect_length(waves[[1L]], 2L)
  expect_length(waves[[2L]], 2L)
  expect_equal(out$title, c("Dryad 10.5061/dryad.101", "Dryad 10.5061/dryad.102"))
  expect_equal(out$files_total, c(1, 1))
  expect_equal(out$files_incomplete, c(FALSE, FALSE))
})

test_that("dataone_info batches object GETs and uppercase DOI retries", {
  local_mocked_bindings(online = \(...) TRUE)
  eml_for <- function(lbl) {
    paste0("<eml:eml xmlns:eml='eml://ecoinformatics.org/eml-2.1.1'><dataset>",
           "<title>", lbl, "</title></dataset></eml:eml>")
  }
  waves <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    waves[[length(waves) + 1L]] <<- urls
    lapply(urls, function(u) {
      if (grepl("f1lower", u, fixed = TRUE)) return(httr2::response(status_code = 404L))
      if (grepl("F1LOWER", u, fixed = TRUE)) return(httr2::response(status_code = 200L, body = charToRaw(eml_for("Upper Found"))))
      httr2::response(status_code = 200L, body = charToRaw(eml_for("Direct Found")))
    })
  })
  out <- dataone_info(c(
    "https://knb.ecoinformatics.org/view/doi:10.5063/F1DIRECT",
    "https://knb.ecoinformatics.org/view/doi:10.5063/f1lower"
  ))
  expect_length(waves, 2L) # wave 1: 2 object GETs; wave 2: 1 uppercase retry
  expect_length(waves[[1L]], 2L)
  expect_length(waves[[2L]], 1L)
  expect_equal(out$title, c("Direct Found", "Upper Found"))
})

test_that("fsd_info, figshare_info, and ckan_info batch multiple uncached records", {
  local_mocked_bindings(online = \(...) TRUE)

  # FSD parallel XML fetch
  fsd_hits <- character(0)
  httr2::local_mocked_responses(function(req) {
    fsd_hits <<- c(fsd_hits, req$url)
    sid <- sub("_eng\\.xml$", "", basename(req$url))
    xml <- paste0("<codeBook xmlns='ddi:codebook:2_5'><stdyDscr><citation><titlStmt>",
                  "<titl>Study ", sid, "</titl></titlStmt></citation></stdyDscr></codeBook>")
    httr2::response(status_code = 200L, body = charToRaw(xml))
  })
  fsd_out <- fsd_info(c("https://services.fsd.tuni.fi/catalogue/FSD3001",
                        "https://services.fsd.tuni.fi/catalogue/FSD3002"))
  expect_length(fsd_hits, 2L)
  expect_equal(fsd_out$title, c("Study FSD3001", "Study FSD3002"))

  # Figshare single batched .batch_query call (throttled 1 req/s)
  fs_calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    fs_calls[[length(fs_calls) + 1L]] <<- urls
    lapply(urls, function(u) {
      id <- sub("^.*/", "", u)
      httr2::response_json(body = list(title = paste("FS", id), doi = paste0("10.6084/m9.figshare.", id),
                                       files = list(), size = 0))
    })
  })
  fs_out <- figshare_info(c("https://figshare.com/articles/dataset/a/111111",
                            "https://figshare.com/articles/dataset/b/222222"))
  expect_length(fs_calls, 1L)
  expect_length(fs_calls[[1L]], 2L)
  expect_equal(fs_out$title, c("FS 111111", "FS 222222"))

  # CKAN single batched .batch_query call
  ck_calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    ck_calls[[length(ck_calls) + 1L]] <<- urls
    lapply(urls, function(u) {
      id <- sub("^.*id=", "", u)
      httr2::response_json(body = list(result = list(title = paste("CK", id), resources = list())))
    })
  })
  ck_out <- ckan_info(c("https://www.envidat.ch/#/metadata/ds-a",
                        "https://www.envidat.ch/#/metadata/ds-b"))
  expect_length(ck_calls, 1L)
  expect_length(ck_calls[[1L]], 2L)
  expect_equal(ck_out$title, c("CK ds-a", "CK ds-b"))
})

test_that("icpsr_info and .repo_doi_records batch >= 3 DOIs via DataCite ids= with miss fallback", {
  seen_ic <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen_ic <<- c(seen_ic, req$url)
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/dois") && !is.null(parts$query$ids)) {
      dois <- strsplit(parts$query$ids, ",", fixed = TRUE)[[1]]
      data <- lapply(dois[!grepl("missing", dois, fixed = TRUE)], function(d) {
        list(id = d, type = "dois", attributes = list(
          doi = d, titles = list(list(title = paste("IC", d))),
          creators = list(list(name = "Doe, Jane")),
          publicationYear = 2024L,
          types = list(resourceTypeGeneral = "Dataset"),
          url = paste0("https://doi.org/", d)
        ))
      })
      return(httr2::response_json(body = list(data = data)))
    }
    httr2::response(status_code = 404L)
  })

  ic_out <- icpsr_info(c(
    "https://doi.org/10.3886/E100001V1",
    "https://doi.org/10.3886/E100002V1",
    "https://doi.org/10.3886/missing99",
    "https://doi.org/10.3886/E100003V1"
  ))
  expect_length(seen_ic, 2L) # 1 multi-DOI batch + 1 single-DOI fallback for missing99
  expect_match(seen_ic[[1L]], "ids=", fixed = TRUE)
  expect_equal(ic_out$title, c("IC 10.3886/e100001v1", "IC 10.3886/e100002v1",
                               NA_character_, "IC 10.3886/e100003v1"))
  expect_equal(ic_out$error[[3L]], "unfound")

  # .repo_doi_records multi-DOI batching
  rm(list = ls(metacheck:::.repo_doi_cache, all.names = TRUE), envir = metacheck:::.repo_doi_cache)
  seen_ic <- character(0)
  rd_out <- metacheck:::.repo_doi_records(c("10.9999/rd1", "10.9999/rd2", "10.9999/missing1", "10.9999/rd3"))
  expect_length(seen_ic, 2L)
  expect_match(seen_ic[[1L]], "ids=", fixed = TRUE)
  expect_equal(rd_out$in_datacite, c(TRUE, TRUE, FALSE, TRUE))
})

test_that("psycharchives_info and dspace7_file_download batch multi-item REST calls", {
  local_mocked_bindings(online = \(...) TRUE)

  pa_batches <- integer(0)
  orig_jgm <- metacheck:::.json_get_many
  local_mocked_bindings(.json_get_many = function(urls, ...) {
    pa_batches <<- c(pa_batches, length(urls))
    orig_jgm(urls, ...)
  })
  httr2::local_mocked_responses(function(req) {
    if (grepl("/rest/handle/", req$url, fixed = TRUE)) {
      hdl <- sub("\\?.*$", "", sub("^.*/rest/handle/", "", req$url))
      return(httr2::response_json(body = list(
        uuid = paste0("u-", hdl), name = paste("PA", hdl),
        metadata = list(), bitstreams = list()
      )))
    }
    if (grepl("/server/api/pid/find", req$url, fixed = TRUE)) {
      hid <- sub("^.*%2F", "", req$url)
      uid <- sprintf("00000000-0000-4000-8000-%012d", as.integer(hid))
      return(httr2::response(status_code = 302L,
                             headers = list(Location = paste0("https://conservancy.umn.edu/server/api/core/items/", uid))))
    }
    if (grepl("/server/api/core/items/", req$url, fixed = TRUE)) {
      uid <- sub("\\?.*$", "", sub("^.*/core/items/", "", req$url))
      return(httr2::response_json(body = list(
        uuid = uid, name = paste("DS7", uid), metadata = list(),
        `_embedded` = list(bundles = list(`_embedded` = list(bundles = list(list(
          uuid = "b1", name = "ORIGINAL",
          `_embedded` = list(bitstreams = list(
            page = list(totalElements = 1L),
            `_embedded` = list(bitstreams = list(list(
              name = "d.csv", sizeBytes = 10L, checkSum = list(value = "x"),
              `_links` = list(content = list(href = "https://conservancy.umn.edu/b/1"))
            )))
          ))
        )))))
      )))
    }
    httr2::response(status_code = 404L)
  })

  pa_out <- psycharchives_info(c("https://hdl.handle.net/20.500.12034/101",
                                 "https://hdl.handle.net/20.500.12034/102"))
  expect_equal(pa_batches, 2L)
  expect_equal(pa_out$PA_title, c("PA 20.500.12034/101", "PA 20.500.12034/102"))

  pa_batches <- integer(0)
  ds7_out <- dspace7_file_download(c("https://conservancy.umn.edu/handle/11299/101",
                                     "https://conservancy.umn.edu/handle/11299/102"))
  expect_equal(pa_batches, c(2L, 2L)) # 1 batch of /pid/find + 1 batch of /core/items
  expect_equal(nrow(ds7_out), 2L)
})

test_that(".repo_links, .github_owner_names, and .gitlab_blob_sizes handle parallel batches and errors", {
  rm(list = ls(metacheck:::.github_owner_memo, all.names = TRUE), envir = metacheck:::.github_owner_memo)
  httr2::local_mocked_responses(function(req) {
    if (grepl("raw\\.githubusercontent\\.com", req$url)) {
      if (grepl("bad", req$url, fixed = TRUE)) return(httr2::response(status_code = 404L))
      return(httr2::response(status_code = 200L, body = charToRaw("../data/a.csv\n")))
    }
    if (grepl("api\\.github\\.com/users/", req$url)) {
      lg <- basename(req$url)
      if (identical(lg, "ghost")) return(httr2::response(status_code = 404L))
      return(httr2::response_json(body = list(login = lg, name = paste("Name", lg))))
    }
    if (grepl("gitlab\\.com/api/graphql", req$url)) {
      txt <- if (is.raw(req$body$data)) rawToChar(req$body$data) else as.character(req$body$data$query %||% "")
      ms <- regmatches(txt, gregexpr("f_[0-9]+\\.csv", txt))[[1]]
      nodes <- lapply(ms, function(p) list(path = p, size = "55"))
      return(httr2::response_json(body = list(data = list(project = list(repository = list(blobs = list(nodes = nodes)))))))
    }
    httr2::response(status_code = 404L)
  })

  lk <- metacheck:::.repo_links(
    c("sub/good", "sub/bad"),
    all_paths = c("data/a.csv"),
    raw_urls = c("https://raw.githubusercontent.com/o/r/main/sub/good",
                 "https://raw.githubusercontent.com/o/r/main/sub/bad")
  )
  expect_equal(lk$target, c("../data/a.csv", NA_character_))
  expect_equal(lk$broken, c(FALSE, NA))

  owners <- metacheck:::.github_owner_names(c("alice", "ghost", "alice"))
  expect_equal(owners, c("Name alice", NA_character_, "Name alice"))

  paths <- sprintf("f_%03d.csv", 1:185)
  sizes <- metacheck:::.gitlab_blob_sizes("o/r", paths)
  expect_length(sizes, 185L)
  expect_true(all(sizes == 55))
})

test_that("ICPSR and .repo_doi_records respect DataCite 3 req/s and max_active = 3L", {
  local_mocked_bindings(online = \(...) TRUE)
  rm(list = ls(metacheck:::.repo_doi_cache, all.names = TRUE), envir = metacheck:::.repo_doi_cache)
  seen <- list()
  local_mocked_bindings(.batch_query = function(urls, ..., throttle_capacity = NULL,
                                                throttle_fill_time_s = 1, max_active = NULL) {
    seen[[length(seen) + 1L]] <<- list(
      urls = urls,
      throttle_capacity = throttle_capacity,
      max_active = max_active
    )
    lapply(urls, function(u) httr2::response_json(body = list(data = list())))
  })

  metacheck:::.repo_doi_records(c("10.3886/e100", "10.3886/e101", "10.3886/e102"))
  icpsr_info(c(
    "https://doi.org/10.3886/E200001V1",
    "https://doi.org/10.3886/E200002V1",
    "https://doi.org/10.3886/E200003V1"
  ))

  expect_gte(length(seen), 4L)
  for (rec in seen) {
    expect_equal(rec$throttle_capacity, 3)
    expect_equal(rec$max_active, 3L)
  }
})
