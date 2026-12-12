test_that(".remote_sizes deduplicates duplicate URLs before probing", {
  probed <- character(0)
  local_mocked_bindings(.remote_size = function(url) {
    probed <<- c(probed, url)
    42
  })
  res <- metacheck:::.remote_sizes(c("https://example.org/a", "https://example.org/b",
                                     "https://example.org/a"))
  expect_equal(res, c(42, 42, 42))
  expect_equal(probed, c("https://example.org/a", "https://example.org/b"))
})

test_that(".zip_peek_many warms peek and tail caches accurately even when reported size differs", {
  skip_if_not_installed("zip")
  td <- withr::local_tempdir()
  f1 <- file.path(td, "study1.csv")
  writeLines(c("a,b", "1,2"), f1)
  zpath <- file.path(td, "sample.zip")
  zip::zipr(zpath, f1)
  zbytes <- readBin(zpath, "raw", n = file.info(zpath)$size)
  zlen <- length(zbytes)

  u1 <- "https://zenodo.org/api/records/999001/files/a.zip/content"
  u2 <- "https://zenodo.org/api/records/999002/files/b.zip/content"
  on.exit({
    for (u in c(u1, u2)) {
      if (exists(u, envir = metacheck:::.zip_peek_cache, inherits = FALSE)) {
        rm(list = u, envir = metacheck:::.zip_peek_cache)
      }
      metacheck:::.zip_tail_cache_drop(u)
    }
  }, add = TRUE)

  hits <- 0L
  httr2::local_mocked_responses(function(req) {
    hits <<- hits + 1L
    httr2::response(
      status_code = 206L,
      headers = list("Content-Range" = sprintf("bytes 0-%d/%d", zlen - 1L, zlen)),
      body = zbytes
    )
  })

  # Pass slightly inflated reported sizes to verify eff_tot uses Content-Range total
  out <- metacheck:::.zip_peek_many(c(u1, u2, u1), sizes = c(zlen + 50, zlen + 50, zlen + 50),
                                    cache = FALSE)
  expect_equal(hits, 2L)
  expect_equal(nrow(out[[1L]]), 1L)
  expect_equal(out[[1L]]$name, "study1.csv")
  expect_equal(out[[3L]]$name, "study1.csv")

  # Tail cache has exact true total & start = 0 so slicing full archive matches zbytes
  sliced <- metacheck:::.zip_tail_cache_slice(u1, 0, zlen - 1)
  expect_identical(sliced, zbytes)

  # Subsequent zip_peek() hits memory cache with zero HTTP calls
  again <- zip_peek(u2, cache = FALSE, size = zlen)
  expect_equal(hits, 2L)
  expect_equal(again$name, "study1.csv")
})


test_that(".json_get_many coalesces duplicate GETs within a session and handles errors", {
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (grepl("fail", req$url, fixed = TRUE)) return(httr2::response(status_code = 500L))
    httr2::response_json(body = list(url = req$url, call = calls))
  })
  metacheck:::.with_session({
    out <- metacheck:::.json_get_many(c(
      "https://example.org/j1",
      "https://example.org/fail",
      "https://example.org/j1"
    ))
    expect_equal(calls, 2L)
    expect_equal(out[[1L]]$call, 1L)
    expect_null(out[[2L]])
    expect_equal(out[[3L]]$call, 1L)
  })
})

test_that("parallel downloads, size probes, and zip peeks retry transient 503/429 in production mode", {
  skip_if_not_installed("processx")
  skip_if_not_installed("zip")
  td <- withr::local_tempdir()
  sample_csv <- file.path(td, "data.csv")
  writeLines(c("x,y", "1,2"), sample_csv)
  zpath <- file.path(td, "archive.zip")
  zip::zipr(zpath, sample_csv)
  zlen <- file.info(zpath)$size

  srv_script <- tempfile("mc_dl_srv_", fileext = ".R")
  port_file <- tempfile("mc_dl_port_")
  writeLines(r'---(
args <- commandArgs(trailingOnly = TRUE)
port_file <- args[1]
zip_path <- args[2]
zbytes <- readBin(zip_path, "raw", n = file.info(zip_path)$size)
zlen <- length(zbytes)

srv <- NULL; port <- NA_integer_
for (p in sample(20000:55000, 100)) {
  srv <- tryCatch(serverSocket(p), error = function(e) NULL)
  if (!is.null(srv)) { port <- p; break }
}
stopifnot(!is.null(srv))
writeLines(as.character(port), port_file)

counts <- new.env(parent = emptyenv())
inc <- function(k) {
  v <- if (exists(k, envir = counts, inherits = FALSE)) get(k, envir = counts, inherits = FALSE) else 0L
  v <- v + 1L
  assign(k, v, envir = counts)
  v
}

send_raw <- function(con, status, reason, body_raw, ctype = "application/octet-stream",
                     extra = character(0), send_body = TRUE, content_length = length(body_raw)) {
  hdrs <- c(
    sprintf("HTTP/1.1 %d %s", status, reason),
    sprintf("Content-Type: %s", ctype),
    sprintf("Content-Length: %d", content_length),
    extra,
    "Connection: close",
    "",
    ""
  )
  out <- charToRaw(paste(hdrs, collapse = "\r\n"))
  if (send_body && length(body_raw) > 0L) out <- c(out, body_raw)
  tryCatch(writeBin(out, con), error = function(e) NULL)
  tryCatch(close(con), error = function(e) NULL)
}

repeat {
  ready <- socketSelect(list(srv), write = FALSE, timeout = 0.01)
  if (!isTRUE(ready[1L])) next
  con <- tryCatch(socketAccept(srv, blocking = TRUE, open = "r+b", timeout = 1), error = function(e) NULL)
  if (is.null(con)) next
  first <- ""
  for (k in 1:64) {
    ln <- tryCatch(readLines(con, n = 1L, warn = FALSE), error = function(e) character(0))
    if (length(ln) == 0L) break
    ln <- sub("\r$", "", ln)
    if (!nzchar(ln)) break
    if (!nzchar(first)) first <- ln
  }
  method <- sub("^([A-Z]+) .*", "\\1", first)
  path <- sub("^[A-Z]+ ([^ ]+).*", "\\1", first)

  if (identical(path, "/quit")) {
    send_raw(con, 200L, "OK", charToRaw("ok"), ctype = "text/plain")
    break
  } else if (grepl("^/size/", path)) {
    k <- paste0(method, ":", path)
    n <- inc(k)
    if (n == 1L) {
      send_raw(con, 503L, "Service Unavailable", charToRaw("busy"), ctype = "text/plain",
               extra = "Retry-After: 0.02", send_body = !identical(method, "HEAD"))
    } else {
      sz <- if (grepl("a$", path)) 1234L else 5678L
      send_raw(con, 200L, "OK", raw(0), send_body = FALSE, content_length = sz)
    }
  } else if (grepl("^/dl/", path)) {
    n <- inc(path)
    if (grepl("perm503", path, fixed = TRUE)) {
      send_raw(con, 503L, "Service Unavailable", charToRaw("down"), ctype = "text/plain",
               extra = "Retry-After: 0.01")
    } else if (n == 1L) {
      send_raw(con, 503L, "Service Unavailable", charToRaw("stale-error"), ctype = "text/plain",
               extra = "Retry-After: 0.02")
    } else {
      send_raw(con, 200L, "OK", charToRaw(paste0("FILE_", basename(path))), ctype = "text/plain")
    }
  } else if (grepl("^/zip/", path)) {
    n <- inc(path)
    if (n == 1L) {
      send_raw(con, 503L, "Service Unavailable", charToRaw("busy"), ctype = "text/plain",
               extra = "Retry-After: 0.02")
    } else {
      send_raw(con, 206L, "Partial Content", zbytes,
               extra = sprintf("Content-Range: bytes 0-%d/%d", zlen - 1L, zlen))
    }
  } else {
    send_raw(con, 404L, "Not Found", charToRaw("no"), ctype = "text/plain")
  }
}
close(srv)
)---', srv_script)

  proc <- processx::process$new(file.path(R.home("bin"), "Rscript"),
                                c("--vanilla", srv_script, port_file, zpath))
  withr::defer({
    if (exists("127.0.0.1", envir = metacheck:::.host_rate_limit_cache, inherits = FALSE)) {
      rm("127.0.0.1", envir = metacheck:::.host_rate_limit_cache)
    }
    if (proc$is_alive()) {
      port_val <- suppressWarnings(as.integer(readLines(port_file, n = 1L, warn = FALSE)))
      if (length(port_val) == 1L && !is.na(port_val)) {
        tryCatch(httr2::request(sprintf("http://127.0.0.1:%d/quit", port_val)) |>
                   httr2::req_timeout(2) |> httr2::req_perform(), error = function(e) NULL)
      }
      if (proc$is_alive()) proc$kill()
    }
    unlink(c(srv_script, port_file))
  })
  for (k in seq_len(150L)) {
    if (file.exists(port_file) && length(readLines(port_file, warn = FALSE)) >= 1L) break
    Sys.sleep(0.02)
  }
  port <- as.integer(readLines(port_file, n = 1L, warn = FALSE))
  base <- sprintf("http://127.0.0.1:%d", port)

  local_mocked_bindings(.storage_backoff = function(attempt) 0.02)
  withr::local_options(metacheck.test_parallel = TRUE)

  # 1. .remote_sizes() retries transient 503 HEAD in parallel and recovers exact sizes
  sizes <- metacheck:::.remote_sizes(c(paste0(base, "/size/a"), paste0(base, "/size/b")))
  expect_equal(sizes, c(1234, 5678))

  # 2. .download_many_throttled() retries transient 503, writes clean bodies, and bounds permanent 503
  d1 <- file.path(td, "d1.txt")
  d2 <- file.path(td, "d2.txt")
  d3 <- file.path(td, "d3.txt")
  errs <- metacheck:::.download_many_throttled(
    c(paste0(base, "/dl/one"), paste0(base, "/dl/two"), paste0(base, "/dl/perm503")),
    c(d1, d2, d3)
  )
  expect_true(is.na(errs[[1L]]))
  expect_true(is.na(errs[[2L]]))
  expect_match(errs[[3L]], "HTTP 503")
  expect_equal(readLines(d1, warn = FALSE), "FILE_one")
  expect_equal(readLines(d2, warn = FALSE), "FILE_two")
  expect_false(file.exists(d3))

  # 3. .zip_peek_many() retries transient 503 Range requests in parallel and populates caches
  zu1 <- paste0(base, "/zip/z1.zip")
  zu2 <- paste0(base, "/zip/z2.zip")
  withr::defer({
    for (u in c(zu1, zu2)) {
      if (exists(u, envir = metacheck:::.zip_peek_cache, inherits = FALSE)) {
        rm(list = u, envir = metacheck:::.zip_peek_cache)
      }
      metacheck:::.zip_tail_cache_drop(u)
    }
  })
  zout <- metacheck:::.zip_peek_many(c(zu1, zu2), sizes = c(zlen, zlen), cache = FALSE)
  expect_equal(zout[[1L]]$name, "data.csv")
  expect_equal(zout[[2L]]$name, "data.csv")
})
