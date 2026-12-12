test_that("crossref_doi batches >= 3 DOIs and falls back per-DOI only on misses", {
  local_mocked_bindings(online = \(...) TRUE)
  seen_urls <- character(0)

  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/works") && !is.null(parts$query$filter)) {
      toks <- strsplit(parts$query$filter, ",", fixed = TRUE)[[1]]
      dois <- sub("^doi:", "", toks[startsWith(toks, "doi:")])
      dois <- utils::URLdecode(dois)
      items <- lapply(dois[dois != "10.1000/missing"], function(d) {
        list(
          DOI = d,
          title = list(paste("Title", d)),
          published = list(`date-parts` = list(list(2024L))),
          author = list(list(given = "Ada", family = "Lovelace"))
        )
      })
      return(httr2::response_json(body = list(status = "ok", message = list(items = items))))
    }
    if (startsWith(parts$path, "/works/")) {
      return(httr2::response(status_code = 404L, body = charToRaw("Not Found")))
    }
    httr2::response(status_code = 500L)
  })

  dois <- c("10.1000/a", "10.1000/b", "10.1000/missing", "10.1000/a", "10.1000/c")
  out <- crossref_doi(dois, select = c("DOI", "title", "year", "author"))

  # 1 batched filter call (omits select= when "year" is requested so journal-issue
  # is returned without Crossref 400 validation errors) + 1 fallback for the miss
  expect_length(seen_urls, 2L)
  expect_match(seen_urls[[1L]], "filter=", fixed = TRUE)
  expect_false(grepl("select=", seen_urls[[1L]], fixed = TRUE))
  expect_match(seen_urls[[2L]], "/works/10.1000%2Fmissing", fixed = TRUE)

  expect_equal(out$DOI, dois)
  expect_equal(out$title, c("Title 10.1000/a", "Title 10.1000/b", NA_character_,
                            "Title 10.1000/a", "Title 10.1000/c"))
  expect_equal(out$year[[1L]], 2024L)
  expect_equal(out$error[[3L]], "HTTP 404")

  # Explicit non-year selectable columns still send valid select=
  seen_urls <- character(0)
  out_narrow <- crossref_doi(c("10.1000/a", "10.1000/b", "10.1000/c"),
                             select = c("DOI", "title", "author"))
  expect_length(seen_urls, 1L)
  expect_match(seen_urls[[1L]], "select=DOI,title,author", fixed = TRUE)
  expect_false(grepl("journal-issue", seen_urls[[1L]], fixed = TRUE))
  expect_equal(out_narrow$title, c("Title 10.1000/a", "Title 10.1000/b", "Title 10.1000/c"))
})

test_that("crossref_doi short-circuits fallback when all batch requests fail", {
  local_mocked_bindings(online = \(...) TRUE)
  calls <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    calls[[length(calls) + 1L]] <<- urls
    rep(list(NULL), length(urls))
  })

  out <- crossref_doi(c("10.1000/a", "10.1000/b", "10.1000/c", "10.1000/d"))
  expect_length(calls, 1L)
  expect_equal(out$error, rep("connection error", 4L))
})

test_that("openalex_doi batches >= 3 DOIs and falls back only on misses", {
  local_mocked_bindings(online = \(...) TRUE)
  seen_urls <- character(0)

  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/works") && !is.null(parts$query$filter)) {
      raw <- sub("^doi:", "", parts$query$filter)
      dois <- sub("^https://doi\\.org/", "", strsplit(raw, "|", fixed = TRUE)[[1]])
      results <- lapply(seq_along(dois), function(i) {
        d <- dois[[i]]
        if (identical(d, "10.1000/missing")) return(NULL)
        list(
          id = paste0("https://openalex.org/W", i),
          doi = paste0("https://doi.org/", d),
          title = paste("OA", d),
          abstract_inverted_index = list(Hello = list(0L), world = list(1L))
        )
      })
      results <- Filter(Negate(is.null), results)
      return(httr2::response_json(body = list(results = results)))
    }
    if (startsWith(parts$path, "/works/https://doi.org/")) {
      return(httr2::response(status_code = 404L, body = charToRaw("{}")))
    }
    httr2::response(status_code = 500L)
  })

  dois <- c("10.1000/a", "10.1000/missing", "10.1000/b", "10.1000/c")
  out <- openalex_doi(dois)

  expect_length(seen_urls, 2L)
  expect_match(seen_urls[[1L]], "filter=doi:", fixed = TRUE)
  expect_match(seen_urls[[2L]], "10.1000%2Fmissing", fixed = TRUE)
  expect_length(out, 4L)
  expect_equal(out[[1L]]$title, "OA 10.1000/a")
  expect_equal(out[[1L]]$abstract, "Hello world")
  expect_equal(out[[2L]]$error, "not found")
  expect_equal(out[[3L]]$title, "OA 10.1000/b")
  expect_equal(out[[4L]]$title, "OA 10.1000/c")
})

test_that("datacite_doi batches >= 3 DOIs and falls back only on misses", {
  local_mocked_bindings(online = \(...) TRUE)
  seen_urls <- character(0)

  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/dois") && !is.null(parts$query$ids)) {
      dois <- strsplit(parts$query$ids, ",", fixed = TRUE)[[1]]
      data <- lapply(dois[dois != "10.1000/missing"], function(d) {
        list(
          id = d,
          type = "dois",
          attributes = list(
            doi = d,
            titles = list(list(title = paste("DC", d))),
            creators = list(list(givenName = "Jane", familyName = "Doe")),
            publisher = "Zenodo",
            publicationYear = 2024L,
            types = list(bibtex = "misc"),
            url = paste0("https://doi.org/", d)
          )
        )
      })
      return(httr2::response_json(body = list(data = data)))
    }
    if (startsWith(parts$path, "/dois/")) {
      return(httr2::response(status_code = 404L, body = charToRaw("{}")))
    }
    httr2::response(status_code = 500L)
  })

  dois <- c("10.1000/a", "10.1000/b", "10.1000/missing", "10.1000/c")
  out <- datacite_doi(dois)

  expect_length(seen_urls, 2L)
  expect_match(seen_urls[[1L]], "ids=", fixed = TRUE)
  expect_match(seen_urls[[2L]], "/dois/10.1000/missing", fixed = TRUE)
  expect_equal(out$title, c("DC 10.1000/a", "DC 10.1000/b", NA_character_, "DC 10.1000/c"))
})

test_that("opt-in DOI cache persists across calls, respects select & clear", {
  local_mocked_bindings(online = \(...) TRUE)
  td <- withr::local_tempdir()
  calls <- 0L

  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    parts <- httr2::url_parse(req$url)
    doi <- utils::URLdecode(sub("^/works/", "", parts$path))
    httr2::response_json(body = list(
      status = "ok",
      message = list(DOI = doi, title = list(paste("Cached", doi)), abstract = "Abs")
    ))
  })

  # Disabled by default: two calls hit the network twice
  withr::with_options(list(metacheck.doi_cache.dir = td), {
    crossref_doi("10.1000/x")
    crossref_doi("10.1000/x")
    expect_equal(calls, 2L)
  })

  # Enabled: populates memory + disk cache; second call makes zero HTTP requests
  calls <- 0L
  withr::with_options(list(metacheck.doi.cache = TRUE, metacheck.doi_cache.dir = td), {
    on.exit(metacheck:::.doi_cache_clear(), add = TRUE)
    r1 <- crossref_doi("10.1000/y", select = c("DOI", "title"))
    r2 <- crossref_doi("10.1000/y", select = c("DOI", "title"))
    expect_equal(calls, 1L)
    expect_equal(r1, r2)

    # Clearing in-memory cache still hits the on-disk .rds cache
    rm(list = ls(metacheck:::.doi_cache_mem, all.names = TRUE), envir = metacheck:::.doi_cache_mem)
    r3 <- crossref_doi("10.1000/y", select = c("DOI", "title"))
    expect_equal(calls, 1L)
    expect_equal(r3, r1)

    # Full clear removes memory and disk entries
    n_removed <- metacheck:::.doi_cache_clear()
    expect_gte(n_removed, 1L)
    crossref_doi("10.1000/y", select = c("DOI", "title"))
    expect_equal(calls, 2L)
  })
})

test_that("doi_resolves and doi_lookup deduplicate URLs before .batch_query", {
  asked <- list()
  local_mocked_bindings(.batch_query = function(urls, ...) {
    asked[[length(asked) + 1L]] <<- urls
    lapply(urls, function(u) {
      if (grepl("handles", u, fixed = TRUE)) {
        httr2::response_json(body = list(responseCode = 1L))
      } else {
        httr2::response_json(body = list(DOI = "10.1000/a", title = "A"))
      }
    })
  })

  res <- doi_resolves(c("10.1000/a", "10.1000/b", "10.1000/a"))
  expect_equal(res, c(TRUE, TRUE, TRUE))
  expect_length(asked[[1L]], 2L)

  lk <- doi_lookup(c("10.1000/a", "10.1000/a"))
  expect_equal(nrow(lk), 2L)
  expect_length(asked[[2L]], 1L)
})

test_that("run-scoped session coalesces GET requests across .batch_query and .http_session_perform", {
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    hdrs <- httr2::req_get_headers(req, redacted = "reveal")
    auth <- hdrs$Authorization %||% "anon"
    if (grepl("notfound", req$url, fixed = TRUE)) {
      return(httr2::response(status_code = 404L))
    }
    httr2::response_json(body = list(auth = auth, call = calls))
  })

  metacheck:::.with_session({
    r1 <- metacheck:::.batch_query(c("https://example.org/shared", "https://example.org/shared"),
                                   msg = NULL, delay = 0)
    r2 <- metacheck:::.http_session_perform(
      httr2::request("https://example.org/shared") |> httr2::req_headers(Accept = "application/json")
    )
    r3 <- metacheck:::.http_session_perform(
      httr2::request("https://example.org/shared") |>
        httr2::req_headers(Accept = "application/json", Authorization = "Bearer secret")
    )
    r3_dup <- metacheck:::.http_session_perform(
      httr2::request("https://example.org/shared") |>
        httr2::req_headers(Accept = "application/json", Authorization = "Bearer secret")
    )
    r4 <- metacheck:::.http_session_perform(
      httr2::request("https://example.org/shared") |>
        httr2::req_headers(Accept = "application/json", Authorization = "Bearer other")
    )
    # 404s are not cached
    metacheck:::.batch_query("https://example.org/notfound", msg = NULL, delay = 0)
    metacheck:::.batch_query("https://example.org/notfound", msg = NULL, delay = 0)

    expect_equal(httr2::resp_body_json(r1[[1L]])$call, 1L)
    expect_equal(httr2::resp_body_json(r1[[2L]])$call, 1L)
    expect_equal(httr2::resp_body_json(r2)$call, 1L)
    expect_equal(httr2::resp_body_json(r3)$auth, "Bearer secret")
    expect_equal(httr2::resp_body_json(r3)$call, 2L)
    expect_equal(httr2::resp_body_json(r3_dup)$call, 2L)
    expect_equal(httr2::resp_body_json(r4)$auth, "Bearer other")
    expect_equal(httr2::resp_body_json(r4)$call, 3L)
    expect_equal(calls, 5L) # 1 anon + 1 secret + 1 other + 2 uncached 404s
  })

  # Session exit clears the HTTP memo
  metacheck:::.batch_query("https://example.org/shared", msg = NULL, delay = 0)
  expect_equal(calls, 6L)
})

test_that("crossref_peer_reviews issues its two Crossref queries in one parallel call", {
  parallel_batches <- integer(0)
  orig_par <- metacheck:::.http_session_perform_parallel
  local_mocked_bindings(.http_session_perform_parallel = function(reqs, ...) {
    parallel_batches <<- c(parallel_batches, length(reqs))
    orig_par(reqs, ...)
  })
  httr2::local_mocked_responses(function(req) {
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/works")) {
      return(httr2::response_json(body = list(
        status = "ok",
        message = list(items = list(list(
          DOI = "10.1234/pr.1",
          type = "peer-review",
          title = list("Reviewer 1"),
          review = list(type = "referee-report", stage = "pre-publication"),
          issued = list(`date-parts` = list(list(2024L, 3L, 1L))),
          resource = list(primary = list(URL = "https://reviews.example/1"))
        )))
      )))
    }
    httr2::response_json(body = list(status = "ok", message = list(DOI = "10.1234/p1")))
  })

  out <- crossref_peer_reviews("10.1234/p1")
  expect_equal(parallel_batches, 2L)
  expect_equal(nrow(out), 1L)
  expect_equal(out$doi, "10.1234/pr.1")
})

test_that("DOI cache invalidates partial select on superset or full select and honours TTL", {
  local_mocked_bindings(online = \(...) TRUE)
  td <- withr::local_tempdir()
  calls <- 0L

  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/works") && !is.null(parts$query$filter)) {
      toks <- strsplit(parts$query$filter, ",", fixed = TRUE)[[1]]
      dois <- utils::URLdecode(sub("^doi:", "", toks[startsWith(toks, "doi:")]))
      sel <- if (!is.null(parts$query$select)) strsplit(parts$query$select, ",", fixed = TRUE)[[1]] else NULL
      items <- lapply(dois, function(d) {
        it <- list(DOI = d, title = list(paste("Cached", d)), abstract = "Full Abstract")
        if (!is.null(sel)) it <- it[intersect(names(it), sel)]
        it
      })
      return(httr2::response_json(body = list(status = "ok", message = list(items = items))))
    }
    doi <- utils::URLdecode(sub("^/works/", "", parts$path))
    httr2::response_json(body = list(
      status = "ok",
      message = list(DOI = doi, title = list(paste("Cached", doi)), abstract = "Full Abstract")
    ))
  })

  dois3 <- c("10.1000/sup1", "10.1000/sup2", "10.1000/sup3")
  withr::with_options(list(
    metacheck.doi.cache = TRUE,
    metacheck.doi_cache.dir = td,
    warnPartialMatchDollar = TRUE
  ), {
    on.exit(metacheck:::.doi_cache_clear(), add = TRUE)
    # 1. Batched partial select populates cache with fields = c("DOI", "title")
    crossref_doi(dois3, select = c("DOI", "title"))
    expect_equal(calls, 1L)

    # 2. Subset of cached fields hits without network
    crossref_doi("10.1000/sup1", select = c("DOI"))
    expect_equal(calls, 1L)

    # 3. Superset field ("abstract") misses and refreshes
    r_abs <- crossref_doi(dois3, select = c("DOI", "title", "abstract"))
    expect_equal(calls, 2L)
    expect_equal(r_abs$abstract[[1L]], "Full Abstract")

    # 4. Partial cache entry does NOT satisfy a full-record (required_fields = NULL) lookup
    expect_null(metacheck:::.doi_cache_get("crossref", "10.1000/sup1", required_fields = NULL))

    # 5. Single-DOI lookup (/works/<doi>) stores a full record (fields = NULL),
    #    which then satisfies any select or NULL lookup without network
    r_single <- crossref_doi("10.1000/single", select = c("DOI", "title"))
    expect_equal(calls, 3L)
    expect_equal(r_single$title, "Cached 10.1000/single")
    r_single_abs <- crossref_doi("10.1000/single", select = c("DOI", "abstract"))
    expect_equal(calls, 3L)
    expect_equal(r_single_abs$abstract, "Full Abstract")

    # 6. Expired TTL forces a re-fetch
    mkey <- "crossref\r10.1000/single"
    entry <- get(mkey, envir = metacheck:::.doi_cache_mem, inherits = FALSE)
    entry$ts <- entry$ts - 120
    assign(mkey, entry, envir = metacheck:::.doi_cache_mem)
    p <- metacheck:::.doi_cache_path("crossref", "10.1000/single")
    saveRDS(entry, p)
    withr::with_options(list(metacheck.doi.cache_ttl = 60), {
      crossref_doi("10.1000/single", select = c("DOI", "title"))
      expect_equal(calls, 4L)
    })
  })
})

test_that("openalex_doi falls back to free single-DOI lookups when batch list call gets 429", {
  local_mocked_bindings(online = \(...) TRUE)
  seen_urls <- character(0)

  httr2::local_mocked_responses(function(req) {
    seen_urls <<- c(seen_urls, req$url)
    parts <- httr2::url_parse(req$url)
    if (identical(parts$path, "/works") && !is.null(parts$query$filter)) {
      return(httr2::response(
        status_code = 429L,
        headers = list(`Retry-After` = "1"),
        body = charToRaw('{"error":"insufficient credits"}')
      ))
    }
    if (startsWith(parts$path, "/works/https://doi.org/")) {
      d <- utils::URLdecode(sub("^/works/https://doi\\.org/", "", parts$path))
      return(httr2::response_json(body = list(
        id = paste0("https://openalex.org/W_", d),
        doi = paste0("https://doi.org/", d),
        title = paste("FreeSingle", d)
      )))
    }
    httr2::response(status_code = 500L)
  })

  # Falls back immediately even without skip_on_api_limit (no sleep on batch 429)
  dois <- c("10.1000/a", "10.1000/b", "10.1000/c")
  out <- openalex_doi(dois)

  # 1 failed batch call + 3 free single-DOI fallback calls
  expect_length(seen_urls, 4L)
  expect_match(seen_urls[[1L]], "filter=doi:", fixed = TRUE)
  expect_equal(vapply(out, `[[`, character(1), "title"),
               c("FreeSingle 10.1000/a", "FreeSingle 10.1000/b", "FreeSingle 10.1000/c"))
})

test_that("Crossref and DataCite callers pass conservative rate and concurrency caps", {
  local_mocked_bindings(online = \(...) TRUE)
  recorded <- list()
  local_mocked_bindings(.batch_query = function(urls, ..., throttle_capacity = NULL,
                                                throttle_fill_time_s = 1, max_active = NULL) {
    recorded[[length(recorded) + 1L]] <<- list(
      urls = urls,
      throttle_capacity = throttle_capacity,
      throttle_fill_time_s = throttle_fill_time_s,
      max_active = max_active
    )
    lapply(urls, function(u) {
      if (grepl("api\\.crossref\\.org/works\\?filter=", u)) {
        return(httr2::response_json(body = list(status = "ok", message = list(items = list()))))
      }
      if (grepl("api\\.crossref\\.org/works\\?", u)) {
        return(httr2::response_json(body = list(status = "ok", message = list(items = list()))))
      }
      if (grepl("api\\.datacite\\.org/dois\\?ids=", u)) {
        return(httr2::response_json(body = list(data = list())))
      }
      httr2::response(status_code = 404L, body = charToRaw("{}"))
    })
  })

  crossref_doi(c("10.1000/a", "10.1000/b", "10.1000/c"))
  crossref_query(c("Ref one", "Ref two"))
  datacite_doi(c("10.1000/a", "10.1000/b", "10.1000/c"))

  # 1: crossref_doi batch, 2: crossref_doi fallback, 3: crossref_query,
  # 4: datacite_doi batch, 5: datacite_doi fallback
  expect_length(recorded, 5L)
  expect_equal(recorded[[1L]]$throttle_capacity, 3)
  expect_equal(recorded[[1L]]$max_active, 3L)
  expect_lte(recorded[[2L]]$throttle_capacity, 10)
  expect_equal(recorded[[2L]]$max_active, 3L)
  expect_equal(recorded[[3L]]$throttle_capacity, 3)
  expect_equal(recorded[[3L]]$max_active, 3L)
  expect_equal(recorded[[4L]]$throttle_capacity, 3)
  expect_equal(recorded[[4L]]$max_active, 3L)
  expect_equal(recorded[[5L]]$throttle_capacity, 3)
  expect_equal(recorded[[5L]]$max_active, 3L)
})

# Pure-R non-blocking loopback HTTP server for exercising the real production
# parallel transport (.http_perform_parallel / .batch_query) without internet.
.start_parallel_test_server <- function() {
  srv_script <- tempfile("mc_loopback_", fileext = ".R")
  port_file <- tempfile("mc_port_")
  writeLines(r'---(
args <- commandArgs(trailingOnly = TRUE)
port_file <- args[1]
srv <- NULL
port <- NA_integer_
for (p in sample(20000:55000, 100)) {
  srv <- tryCatch(serverSocket(p), error = function(e) NULL)
  if (!is.null(srv)) { port <- p; break }
}
stopifnot(!is.null(srv))
writeLines(as.character(port), port_file)

conns <- list()
peak <- 0L
total <- 0L
counts <- new.env(parent = emptyenv())

inc_count <- function(k) {
  v <- if (exists(k, envir = counts, inherits = FALSE)) get(k, envir = counts, inherits = FALSE) else 0L
  v <- v + 1L
  assign(k, v, envir = counts)
  v
}

parse_q <- function(path) {
  parts <- strsplit(path, "?", fixed = TRUE)[[1L]]
  route <- parts[[1L]]
  q <- list()
  if (length(parts) >= 2L && nzchar(parts[[2L]])) {
    pairs <- strsplit(parts[[2L]], "&", fixed = TRUE)[[1L]]
    for (pr in pairs) {
      kv <- strsplit(pr, "=", fixed = TRUE)[[1L]]
      if (length(kv) >= 1L && nzchar(kv[[1L]])) {
        q[[kv[[1L]]]] <- if (length(kv) >= 2L) kv[[2L]] else ""
      }
    }
  }
  list(route = route, q = q)
}

send_resp <- function(con, status, reason, body, ctype = "application/json", extra_hdrs = character(0)) {
  hdrs <- c(
    sprintf("HTTP/1.1 %d %s", status, reason),
    sprintf("Content-Type: %s", ctype),
    sprintf("Content-Length: %d", nchar(body, type = "bytes")),
    extra_hdrs,
    "Connection: close",
    "",
    ""
  )
  raw_out <- c(charToRaw(paste(hdrs, collapse = "\r\n")), charToRaw(body))
  tryCatch(writeBin(raw_out, con), error = function(e) NULL)
  tryCatch(close(con), error = function(e) NULL)
}

read_req_line <- function(con) {
  first <- ""
  for (k in 1:64) {
    ln <- tryCatch(readLines(con, n = 1L, warn = FALSE), error = function(e) character(0))
    if (length(ln) == 0L) break
    ln <- sub("\r$", "", ln)
    if (!nzchar(ln)) break
    if (!nzchar(first)) first <- ln
  }
  first
}

repeat {
  now <- as.numeric(Sys.time())
  ready <- socketSelect(list(srv), write = FALSE, timeout = 0.005)
  if (isTRUE(ready[1L])) {
    con <- tryCatch(socketAccept(srv, blocking = TRUE, open = "r+b", timeout = 1), error = function(e) NULL)
    if (!is.null(con)) {
      req_line <- read_req_line(con)
      path <- sub("^[A-Z]+ ([^ ]+).*", "\\1", req_line)
      parsed <- parse_q(path)
      route <- parsed$route
      q <- parsed$q

      if (identical(route, "/stats")) {
        nms <- ls(counts, all.names = TRUE)
        cnt_pairs <- if (length(nms) > 0L) {
          paste(sprintf('"%s":%d', nms, vapply(nms, function(nm) get(nm, envir = counts, inherits = FALSE), integer(1))), collapse = ",")
        } else ""
        body <- sprintf('{"peak":%d,"total":%d,"counts":{%s}}', peak, total, cnt_pairs)
        send_resp(con, 200L, "OK", body)
      } else if (identical(route, "/reset")) {
        peak <- 0L
        total <- 0L
        rm(list = ls(counts, all.names = TRUE), envir = counts)
        send_resp(con, 200L, "OK", '{"ok":true}')
      } else if (identical(route, "/quit")) {
        send_resp(con, 200L, "OK", '{"ok":true}')
        break
      } else if (identical(route, "/slow")) {
        total <- total + 1L
        ms <- suppressWarnings(as.numeric(q$ms %||% "120"))
        if (!is.finite(ms)) ms <- 120
        conns[[length(conns) + 1L]] <- list(
          con = con, due = now + ms / 1000,
          status = 200L, reason = "OK",
          body = sprintf('{"id":"%s"}', q$id %||% "")
        )
        if (length(conns) > peak) peak <- length(conns)
      } else if (identical(route, "/flaky503")) {
        total <- total + 1L
        key <- q$key %||% "k"
        fail_n <- as.integer(q$fail %||% "1")
        n_try <- inc_count(key)
        if (n_try <= fail_n) {
          send_resp(con, 503L, "Service Unavailable", '{"error":"busy"}')
        } else {
          send_resp(con, 200L, "OK", sprintf('{"key":"%s","attempts":%d}', key, n_try))
        }
      } else if (identical(route, "/flaky429")) {
        total <- total + 1L
        key <- q$key %||% "k"
        fail_n <- as.integer(q$fail %||% "1")
        ra <- q$ra %||% "0.05"
        n_try <- inc_count(key)
        if (n_try <= fail_n) {
          send_resp(con, 429L, "Too Many Requests", '{"error":"rate limit"}',
                    extra_hdrs = sprintf("Retry-After: %s", ra))
        } else {
          send_resp(con, 200L, "OK", sprintf('{"key":"%s","attempts":%d}', key, n_try))
        }
      } else if (identical(route, "/flaky429rl")) {
        total <- total + 1L
        key <- q$key %||% "k"
        fail_n <- as.integer(q$fail %||% "1")
        reset_s <- suppressWarnings(as.numeric(q$reset %||% "0.1"))
        n_try <- inc_count(key)
        if (n_try <= fail_n) {
          reset_at <- sprintf("%.3f", as.numeric(Sys.time()) + reset_s)
          send_resp(con, 429L, "Too Many Requests", '{"error":"quota"}',
                    extra_hdrs = c("RateLimit-Remaining: 0", sprintf("RateLimit-Reset: %s", reset_at)))
        } else {
          send_resp(con, 200L, "OK", sprintf('{"key":"%s","attempts":%d}', key, n_try))
        }
      } else if (identical(route, "/drop")) {
        total <- total + 1L
        key <- q$key %||% "k"
        fail_n <- as.integer(q$fail %||% "1")
        n_try <- inc_count(key)
        if (n_try <= fail_n) {
          tryCatch(close(con), error = function(e) NULL)
        } else {
          send_resp(con, 200L, "OK", sprintf('{"key":"%s","attempts":%d}', key, n_try))
        }
      } else if (identical(route, "/always503")) {
        total <- total + 1L
        key <- q$key %||% "perm503"
        inc_count(key)
        send_resp(con, 503L, "Service Unavailable", '{"error":"down"}')
      } else if (identical(route, "/always429")) {
        total <- total + 1L
        key <- q$key %||% "perm429"
        ra <- q$ra %||% "0.02"
        inc_count(key)
        send_resp(con, 429L, "Too Many Requests", '{"error":"limit"}',
                  extra_hdrs = sprintf("Retry-After: %s", ra))
      } else if (identical(route, "/file")) {
        total <- total + 1L
        key <- q$key %||% "f"
        fail_n <- as.integer(q$fail %||% "1")
        n_try <- inc_count(key)
        if (n_try <= fail_n) {
          send_resp(con, 503L, "Service Unavailable", "STALE_ERROR_BODY", ctype = "text/plain")
        } else {
          send_resp(con, 200L, "OK", paste0("CLEAN_PAYLOAD_", key), ctype = "text/plain")
        }
      } else {
        total <- total + 1L
        send_resp(con, 404L, "Not Found", '{"error":"not found"}')
      }
    }
  }

  now <- as.numeric(Sys.time())
  if (length(conns) > 0L) {
    keep <- list()
    for (item in conns) {
      if (now >= item$due) {
        send_resp(item$con, item$status, item$reason, item$body)
      } else {
        keep[[length(keep) + 1L]] <- item
      }
    }
    conns <- keep
  }
}
close(srv)
)---', srv_script)

  proc <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", srv_script, port_file)
  )
  for (k in seq_len(150L)) {
    if (file.exists(port_file) && length(readLines(port_file, warn = FALSE)) >= 1L) break
    Sys.sleep(0.02)
  }
  port <- suppressWarnings(as.integer(readLines(port_file, n = 1L, warn = FALSE)))
  if (length(port) != 1L || is.na(port)) {
    if (proc$is_alive()) proc$kill()
    unlink(c(srv_script, port_file))
    stop("Failed to start loopback test server")
  }
  base <- sprintf("http://127.0.0.1:%d", port)
  list(
    base = base,
    stats = function() httr2::request(paste0(base, "/stats")) |> httr2::req_perform() |> httr2::resp_body_json(),
    reset = function() httr2::request(paste0(base, "/reset")) |> httr2::req_perform(),
    stop = function() {
      tryCatch(httr2::request(paste0(base, "/quit")) |> httr2::req_timeout(2) |> httr2::req_perform(),
               error = function(e) NULL)
      if (proc$is_alive()) proc$kill()
      unlink(c(srv_script, port_file))
    }
  )
}

test_that("production parallel path retries 503/429/connection errors with bounded max_tries and exact max_active", {
  skip_if_not_installed("processx")
  srv <- .start_parallel_test_server()
  withr::defer(srv$stop())
  withr::defer(if (exists("127.0.0.1", envir = metacheck:::.host_rate_limit_cache, inherits = FALSE)) {
    rm("127.0.0.1", envir = metacheck:::.host_rate_limit_cache)
  })
  withr::local_options(metacheck.test_parallel = TRUE)

  fast_backoff <- function(i) 0.02

  # 1. Transient 503, transient 429 with Retry-After, and dropped connection all recover in parallel
  srv$reset()
  reqs <- list(
    httr2::request(paste0(srv$base, "/flaky503?key=a&fail=2")) |>
      httr2::req_retry(max_tries = 4L, retry_on_failure = TRUE,
                       is_transient = \(r) httr2::resp_status(r) %in% c(429L, 503L),
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE),
    httr2::request(paste0(srv$base, "/flaky429?key=b&fail=1&ra=0.05")) |>
      httr2::req_retry(max_tries = 4L, retry_on_failure = TRUE,
                       is_transient = \(r) httr2::resp_status(r) %in% c(429L, 503L),
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE),
    httr2::request(paste0(srv$base, "/drop?key=c&fail=1")) |>
      httr2::req_retry(max_tries = 4L, retry_on_failure = TRUE,
                       is_transient = \(r) httr2::resp_status(r) %in% c(429L, 503L),
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE)
  )
  resps <- metacheck:::.http_perform_parallel(reqs, on_error = "continue", max_active = 3L)
  expect_equal(vapply(resps, httr2::resp_status, integer(1)), c(200L, 200L, 200L))
  expect_equal(httr2::resp_body_json(resps[[1L]])$attempts, 3L)
  expect_equal(httr2::resp_body_json(resps[[2L]])$attempts, 2L)
  expect_equal(httr2::resp_body_json(resps[[3L]])$attempts, 2L)

  # 2. Permanent 503 and permanent 429 stop cleanly at max_tries (no httr2 infinite loop!)
  srv$reset()
  perm_reqs <- list(
    httr2::request(paste0(srv$base, "/always503?key=p503")) |>
      httr2::req_retry(max_tries = 3L,
                       is_transient = \(r) httr2::resp_status(r) %in% c(429L, 503L),
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE),
    httr2::request(paste0(srv$base, "/always429?key=p429&ra=0.02")) |>
      httr2::req_retry(max_tries = 2L,
                       is_transient = \(r) httr2::resp_status(r) %in% c(429L, 503L),
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE)
  )
  perm_resps <- metacheck:::.http_perform_parallel(perm_reqs, on_error = "continue", max_active = 2L)
  expect_equal(vapply(perm_resps, httr2::resp_status, integer(1)), c(503L, 429L))
  st_perm <- srv$stats()
  expect_equal(st_perm$counts$p503, 3L)
  expect_equal(st_perm$counts$p429, 2L)

  # 3. retry_on_failure = FALSE does NOT retry dropped connections
  srv$reset()
  no_fail_retry <- list(
    httr2::request(paste0(srv$base, "/drop?key=nofail&fail=5")) |>
      httr2::req_retry(max_tries = 3L, retry_on_failure = FALSE, backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE),
    httr2::request(paste0(srv$base, "/flaky503?key=ok&fail=0")) |>
      httr2::req_error(is_error = \(r) FALSE)
  )
  nf_resps <- metacheck:::.http_perform_parallel(no_fail_retry, on_error = "continue", max_active = 2L)
  expect_true(inherits(nf_resps[[1L]], "error"))
  expect_equal(httr2::resp_status(nf_resps[[2L]]), 200L)
  expect_equal(srv$stats()$counts$nofail, 1L)

  # 4. skip_on_api_limit = TRUE stops immediately on 429 in .batch_query()
  srv$reset()
  withr::with_options(list(metacheck.skip_on_api_limit = TRUE), {
    bq_skip <- metacheck:::.batch_query(
      c(paste0(srv$base, "/always429?key=sk1&ra=10"),
        paste0(srv$base, "/always429?key=sk2&ra=10")),
      msg = NULL, delay = 0
    )
    expect_equal(vapply(bq_skip, httr2::resp_status, integer(1)), c(429L, 429L))
    st_sk <- srv$stats()
    expect_equal(st_sk$counts$sk1, 1L)
    expect_equal(st_sk$counts$sk2, 1L)
  })

  # 5. paths downloads clean up stale 503 error bodies before retrying
  srv$reset()
  td <- withr::local_tempdir()
  p1 <- file.path(td, "f1.txt")
  p2 <- file.path(td, "f2.txt")
  dl_reqs <- list(
    httr2::request(paste0(srv$base, "/file?key=1&fail=1")) |>
      httr2::req_retry(max_tries = 3L, is_transient = \(r) httr2::resp_status(r) == 503L,
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE),
    httr2::request(paste0(srv$base, "/file?key=2&fail=1")) |>
      httr2::req_retry(max_tries = 3L, is_transient = \(r) httr2::resp_status(r) == 503L,
                       backoff = fast_backoff) |>
      httr2::req_error(is_error = \(r) FALSE)
  )
  dl_resps <- metacheck:::.http_perform_parallel(dl_reqs, paths = c(p1, p2),
                                                 on_error = "continue", max_active = 2L)
  expect_equal(vapply(dl_resps, httr2::resp_status, integer(1)), c(200L, 200L))
  expect_equal(readLines(p1, warn = FALSE), "CLEAN_PAYLOAD_1")
  expect_equal(readLines(p2, warn = FALSE), "CLEAN_PAYLOAD_2")

  # 6. RateLimit-Reset header with .http_req_retry() retries and records host reset
  srv$reset()
  rl_reqs <- list(
    httr2::request(paste0(srv$base, "/flaky429rl?key=rl1&fail=1&reset=0.08")) |>
      metacheck:::.http_req_retry(skip_on_api_limit = FALSE, max_tries = 3L) |>
      httr2::req_error(is_error = \(r) FALSE),
    httr2::request(paste0(srv$base, "/flaky429rl?key=rl2&fail=1&reset=0.08")) |>
      metacheck:::.http_req_retry(skip_on_api_limit = FALSE, max_tries = 3L) |>
      httr2::req_error(is_error = \(r) FALSE)
  )
  rl_resps <- metacheck:::.http_perform_parallel(rl_reqs, on_error = "continue", max_active = 2L)
  expect_equal(vapply(rl_resps, httr2::resp_status, integer(1)), c(200L, 200L))

  # 7. Exact max_active concurrency enforcement (compensating for httr2's <= off-by-one)
  for (cap in c(1L, 2L, 3L)) {
    srv$reset()
    slow_reqs <- lapply(seq_len(6L), function(i) {
      httr2::request(sprintf("%s/slow?ms=120&id=%d", srv$base, i)) |>
        httr2::req_error(is_error = \(r) FALSE)
    })
    out <- metacheck:::.http_perform_parallel(slow_reqs, on_error = "continue", max_active = cap)
    expect_equal(vapply(out, httr2::resp_status, integer(1)), rep(200L, 6L))
    st <- srv$stats()
    expect_lte(st$peak, cap)
    if (cap >= 2L) expect_gte(st$peak, 2L)
  }

  # 8. .batch_query() with Crossref-style throttle_capacity = 3 and fallback max_active = 3L
  #    never exceeds 3 concurrent in-flight connections
  srv$reset()
  urls_8 <- sprintf("%s/slow?ms=120&id=%d", srv$base, seq_len(6L))
  bq_cr <- metacheck:::.batch_query(urls_8, msg = NULL,
                                    throttle_capacity = 3, throttle_fill_time_s = 1,
                                    max_active = 3L)
  expect_equal(vapply(bq_cr, httr2::resp_status, integer(1)), rep(200L, 6L))
  expect_lte(srv$stats()$peak, 3L)

  srv$reset()
  bq_fb <- metacheck:::.batch_query(urls_8, msg = NULL,
                                    throttle_capacity = 5, throttle_fill_time_s = 1,
                                    max_active = 3L)
  expect_equal(vapply(bq_fb, httr2::resp_status, integer(1)), rep(200L, 6L))
  expect_lte(srv$stats()$peak, 3L)
})

