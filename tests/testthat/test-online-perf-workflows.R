# Tests for workflow-level parallelization: per-host concurrency caps,
# OSF prereg_check <-> repo_check deduplication, batched GitHub/GitLab/READMEs,
# parallel peer_review & PubPeer session coalescing, multi-host report prefetch,
# report(paperlist) cross-paper batching, and parallel GROBID conversion.

.start_workflow_loopback_server <- function() {
  rscript <- file.path(R.home("bin"), "Rscript")
  port_file <- tempfile("mc_wf_port_", fileext = ".txt")
  srv_file <- tempfile("mc_wf_srv_", fileext = ".R")

  srv_code <- r'---(
args <- commandArgs(trailingOnly = TRUE)
port_file <- args[1]

srv <- NULL
port <- NA_integer_
for (p in sample(24000L:39000L, 80L)) {
  s <- tryCatch(serverSocket(p), error = function(e) NULL)
  if (!is.null(s)) { srv <- s; port <- p; break }
}
if (is.null(srv)) stop("could not bind loopback socket")
writeLines(as.character(port), port_file)

conns <- list()
peak_all <- 0L
peak_by_host <- new.env(parent = emptyenv())
counts <- new.env(parent = emptyenv())
active_by_host <- new.env(parent = emptyenv())

inc_env <- function(env, key, delta = 1L) {
  v <- if (exists(key, envir = env, inherits = FALSE)) get(key, envir = env, inherits = FALSE) else 0L
  v <- v + delta
  assign(key, v, envir = env)
  v
}

parse_req <- function(con) {
  lines <- character(0)
  for (k in 1:64) {
    ln <- tryCatch(readLines(con, n = 1L, warn = FALSE), error = function(e) character(0))
    if (length(ln) == 0L) break
    ln <- sub("\r$", "", ln)
    if (!nzchar(ln)) break
    lines <- c(lines, ln)
  }
  first <- if (length(lines)) lines[[1L]] else ""
  method <- sub("^([A-Z]+) .*", "\\1", first)
  path <- sub("^[A-Z]+ ([^ ]+).*", "\\1", first)
  host <- ""
  clen <- 0L
  expect_100 <- FALSE
  for (ln in lines[-1L]) {
    if (grepl("^host:", ln, ignore.case = TRUE)) {
      host <- tolower(trimws(sub("^[^:]+:", "", ln)))
      host <- sub(":.*$", "", host)
    } else if (grepl("^content-length:", ln, ignore.case = TRUE)) {
      clen <- suppressWarnings(as.integer(trimws(sub("^[^:]+:", "", ln))))
      if (is.na(clen) || clen < 0L) clen <- 0L
    } else if (grepl("^expect:.*100-continue", ln, ignore.case = TRUE)) {
      expect_100 <- TRUE
    }
  }
  if (expect_100) {
    tryCatch(writeBin(charToRaw("HTTP/1.1 100 Continue\r\n\r\n"), con), error = function(e) NULL)
  }
  body <- ""
  if (clen > 0L) {
    raw_b <- tryCatch(readBin(con, "raw", n = clen), error = function(e) raw(0))
    body <- tryCatch(rawToChar(raw_b[raw_b != as.raw(0)]), error = function(e) "")
  }
  parts <- strsplit(path, "?", fixed = TRUE)[[1L]]
  route <- parts[[1L]]
  qstr <- if (length(parts) >= 2L) parts[[2L]] else ""
  list(method = method, route = route, qstr = qstr, host = host, body = body)
}

send_resp <- function(con, status, reason, body, ctype = "application/json", extra_hdrs = character(0)) {
  has_cl <- any(grepl("^content-length:", extra_hdrs, ignore.case = TRUE))
  hdrs <- c(
    sprintf("HTTP/1.1 %d %s", status, reason),
    sprintf("Content-Type: %s", ctype),
    if (!has_cl) sprintf("Content-Length: %d", nchar(body, type = "bytes")),
    extra_hdrs,
    "Connection: close",
    "",
    ""
  )
  raw_out <- c(charToRaw(paste(hdrs, collapse = "\r\n")), charToRaw(body))
  tryCatch(writeBin(raw_out, con), error = function(e) NULL)
  tryCatch(close(con), error = function(e) NULL)
}

queue_resp <- function(con, host, delay_s, status, reason, body,
                       ctype = "application/json", extra_hdrs = character(0)) {
  cur_h <- inc_env(active_by_host, host, 1L)
  prev_pk <- if (exists(host, envir = peak_by_host, inherits = FALSE)) get(host, envir = peak_by_host) else 0L
  if (cur_h > prev_pk) assign(host, cur_h, envir = peak_by_host)
  conns[[length(conns) + 1L]] <<- list(
    con = con, host = host, due = as.numeric(Sys.time()) + delay_s,
    status = status, reason = reason, body = body, ctype = ctype, extra_hdrs = extra_hdrs
  )
  if (length(conns) > peak_all) peak_all <<- length(conns)
}

base_url <- sprintf("http://127.0.0.1:%d", port)
deadline_s <- as.numeric(Sys.time()) + 25

repeat {
  if (as.numeric(Sys.time()) > deadline_s) break
  ready <- socketSelect(list(srv), write = FALSE, timeout = 0.005)
  if (isTRUE(ready[1L])) {
    con <- tryCatch(socketAccept(srv, blocking = TRUE, open = "r+b", timeout = 1), error = function(e) NULL)
    if (!is.null(con)) {
      req <- parse_req(con)
      r <- req$route
      h <- req$host

      if (identical(r, "/stats")) {
        mk_obj <- function(env) {
          nms <- ls(env, all.names = TRUE)
          if (!length(nms)) return("{}")
          paste0("{", paste(sprintf('"%s":%d', nms, vapply(nms, function(nm) get(nm, envir = env), integer(1))), collapse = ","), "}")
        }
        send_resp(con, 200L, "OK",
                  sprintf('{"peak_all":%d,"peak_by_host":%s,"counts":%s}',
                          peak_all, mk_obj(peak_by_host), mk_obj(counts)))
      } else if (identical(r, "/reset")) {
        peak_all <- 0L
        rm(list = ls(peak_by_host, all.names = TRUE), envir = peak_by_host)
        rm(list = ls(counts, all.names = TRUE), envir = counts)
        send_resp(con, 200L, "OK", '{"ok":true}')
      } else if (identical(r, "/quit")) {
        send_resp(con, 200L, "OK", '{"ok":true}')
        break
      } else if (identical(r, "/slow")) {
        inc_env(counts, paste0("slow_", h))
        queue_resp(con, h, 0.12, 200L, "OK", '{"ok":true}')
      } else if (grepl("^/v2/guids/([a-z0-9]+)/?$", r)) {
        id <- sub("^/v2/guids/([a-z0-9]+)/?$", "\\1", r)
        inc_env(counts, paste0("osf_guid_", id))
        if (startsWith(id, "reg")) {
          loc <- sprintf("%s/v2/registrations/%s/", base_url, id)
        } else if (startsWith(id, "fil")) {
          loc <- sprintf("%s/v2/files/%s/", base_url, id)
        } else {
          loc <- sprintf("%s/v2/nodes/%s/", base_url, id)
        }
        queue_resp(con, h, 0.04, 302L, "Found", "", ctype = "text/plain",
                   extra_hdrs = sprintf("Location: %s", loc))
      } else if (grepl("^/v2/nodes/([a-z0-9]+)/?$", r)) {
        id <- sub("^/v2/nodes/([a-z0-9]+)/?$", "\\1", r)
        inc_env(counts, paste0("osf_node_", id))
        body <- sprintf(
          '{"data":{"id":"%s","type":"nodes","attributes":{"title":"Node %s","public":true,"date_created":"2024-01-01T00:00:00","date_modified":"2024-01-02T00:00:00","description":"desc","category":"project","tags":[]},"links":{"html":"https://osf.io/%s/","self":"%s/v2/nodes/%s/"},"relationships":{"files":{"links":{"related":{"href":"%s/v2/nodes/%s/files/"}}},"children":{"links":{"related":{"href":"%s/v2/nodes/%s/children/"}}},"root":{"data":{"id":"%s","type":"nodes"}}},"embeds":{"registrations":{"data":[],"links":{"meta":{"total":0}}},"bibliographic_contributors":{"data":[{"embeds":{"users":{"data":{"attributes":{"full_name":"Ada Lovelace","family_name":"Lovelace","social":{}}}}}}],"links":{"meta":{"total":1}}}}}}',
          id, id, id, base_url, id, base_url, id, base_url, id, id)
        queue_resp(con, h, 0.06, 200L, "OK", body)
      } else if (grepl("^/v2/nodes/?$", r)) {
        inc_env(counts, "osf_tree")
        send_resp(con, 200L, "OK", '{"data":[]}')
      } else if (grepl("^/v2/nodes/([a-z0-9]+)/(files|children)/?$", r)) {
        inc_env(counts, "osf_list")
        send_resp(con, 200L, "OK", '{"data":[],"links":{"meta":{"total":0,"per_page":10}}}')
      } else if (grepl("^/v2/registrations/([a-z0-9]+)/?$", r)) {
        id <- sub("^/v2/registrations/([a-z0-9]+)/?$", "\\1", r)
        inc_env(counts, paste0("osf_reg_", id))
        body <- sprintf(
          '{"data":{"id":"%s","type":"registrations","attributes":{"title":"Reg %s","public":true,"registration":true,"date_registered":"2024-01-01T00:00:00","date_created":"2024-01-01T00:00:00","date_modified":"2024-01-02T00:00:00","description":"reg desc","registration_supplement":"OSF Preregistration","registered_meta":{},"withdrawn":false},"links":{"html":"https://osf.io/%s/","self":"%s/v2/registrations/%s/"},"relationships":{"registered_from":{"data":{"id":"abcde","type":"nodes"}},"files":{"links":{"related":{"href":"%s/v2/registrations/%s/files/"}}},"children":{"links":{"related":{"href":"%s/v2/registrations/%s/children/"}}}},"embeds":{"bibliographic_contributors":{"data":[{"embeds":{"users":{"data":{"attributes":{"full_name":"Ada Lovelace","family_name":"Lovelace","social":{}}}}}}],"links":{"meta":{"total":1}}}}}}',
          id, id, id, base_url, id, base_url, id, base_url, id)
        queue_resp(con, h, 0.06, 200L, "OK", body)
      } else if (grepl("^/v2/files/([a-z0-9]+)/?$", r)) {
        id <- sub("^/v2/files/([a-z0-9]+)/?$", "\\1", r)
        inc_env(counts, paste0("osf_file_", id))
        if (grepl("embed=", req$qstr, fixed = TRUE)) {
          send_resp(con, 400L, "Bad Request", '{"errors":[{"detail":"not embeddable"}]}')
        } else {
          body <- sprintf(
            '{"data":{"id":"%s","type":"files","attributes":{"name":"data.csv","kind":"file","materialized_path":"/data.csv","size":42,"provider":"osfstorage"},"links":{"download":"%s/dl/%s","html":"https://osf.io/%s/"}}}',
            id, base_url, id, id)
          queue_resp(con, h, 0.04, 200L, "OK", body)
        }
      } else if (grepl("^/repos/([^/]+/[^/]+)$", r)) {
        slug <- sub("^/repos/", "", r)
        inc_env(counts, paste0("gh_meta_", slug))
        owner <- sub("/.*$", "", slug)
        body <- sprintf(
          '{"full_name":"%s","default_branch":"main","description":"Repo %s","created_at":"2024-01-01T00:00:00Z","pushed_at":"2024-02-01T00:00:00Z","owner":{"login":"%s","type":"User"},"homepage":"","topics":[],"stargazers_count":5,"forks_count":1,"fork":false,"license":{"spdx_id":"MIT"}}',
          slug, slug, owner)
        queue_resp(con, h, 0.08, 200L, "OK", body)
      } else if (grepl("^/repos/([^/]+/[^/]+)/git/trees/[^/]+$", r)) {
        slug <- sub("^/repos/([^/]+/[^/]+)/git/trees/.*$", "\\1", r)
        inc_env(counts, paste0("gh_tree_", slug))
        body <- '{"truncated":false,"tree":[{"path":"README.md","type":"blob","mode":"100644","size":20},{"path":"analysis.R","type":"blob","mode":"100644","size":100}]}'
        queue_resp(con, h, 0.08, 200L, "OK", body)
      } else if (grepl("^/users/([^/]+)$", r)) {
        lg <- sub("^/users/", "", r)
        inc_env(counts, paste0("gh_user_", lg))
        queue_resp(con, h, 0.05, 200L, "OK", sprintf('{"login":"%s","name":"Owner %s"}', lg, lg))
      } else if (grepl("^/raw/([^/]+/[^/]+)/main/README\\.md$", r)) {
        slug <- sub("^/raw/([^/]+/[^/]+)/main/README\\.md$", "\\1", r)
        inc_env(counts, paste0("gh_readme_", slug))
        queue_resp(con, h, 0.08, 200L, "OK", paste0("# README for ", slug), ctype = "text/plain")
      } else if (grepl("^/api/v4/projects/([^/]+)$", r)) {
        pid <- sub("^/api/v4/projects/", "", r)
        inc_env(counts, paste0("gl_meta_", pid))
        queue_resp(con, h, 0.08, 200L, "OK", '{"default_branch":"main","license":{"key":"mit"}}')
      } else if (grepl("^/api/v4/projects/([^/]+)/repository/tree$", r)) {
        pid <- sub("^/api/v4/projects/([^/]+)/repository/tree$", "\\1", r)
        pg <- if (grepl("page=2", req$qstr, fixed = TRUE)) 2L else 1L
        inc_env(counts, sprintf("gl_tree_%s_p%d", pid, pg))
        if (pg == 1L) {
          body <- '[{"type":"blob","mode":"100644","path":"script1.R","name":"script1.R"}]'
          queue_resp(con, h, 0.08, 200L, "OK", body,
                     extra_hdrs = c("x-next-page: 2", "x-total-pages: 2"))
        } else {
          body <- '[{"type":"blob","mode":"100644","path":"script2.R","name":"script2.R"}]'
          queue_resp(con, h, 0.08, 200L, "OK", body,
                     extra_hdrs = c("x-next-page: ", "x-total-pages: 2"))
        }
      } else if (identical(r, "/api/graphql")) {
        inc_env(counts, "gl_graphql")
        queue_resp(con, h, 0.04, 200L, "OK",
                   '{"data":{"project":{"repository":{"blobs":{"nodes":[{"path":"script1.R","size":111},{"path":"script2.R","size":222}]}}}}}')
      } else if (identical(r, "/works")) {
        inc_env(counts, "cr_pr")
        queue_resp(con, h, 0.08, 200L, "OK", '{"status":"ok","message":{"items":[]}}')
      } else if (startsWith(r, "/works/")) {
        inc_env(counts, "cr_art")
        queue_resp(con, h, 0.08, 200L, "OK", '{"status":"ok","message":{"DOI":"10.1000/art","relation":{}}}')
      } else if (identical(r, "/epmc/search")) {
        inc_env(counts, "epmc_search")
        queue_resp(con, h, 0.08, 200L, "OK", '{"resultList":{"result":[]}}')
      } else if (identical(r, "/pubpeer")) {
        inc_env(counts, "pubpeer")
        queue_resp(con, h, 0.08, 200L, "OK",
                   '{"feedbacks":[{"id":"10.1000/art1","total_comments":2,"url":"https://pubpeer.com/publications/A1","users":["Reviewer"]},{"id":"10.1000/ref1","total_comments":1,"url":"https://pubpeer.com/publications/R1","users":["Commenter"]}]}')
      } else if (identical(r, "/api/isalive")) {
        inc_env(counts, "grobid_alive")
        send_resp(con, 200L, "OK", "true", ctype = "text/plain")
      } else if (identical(r, "/api/processFulltextDocument")) {
        inc_env(counts, "grobid_proc")
        queue_resp(con, h, 0.12, 200L, "OK", "<TEI/>", ctype = "application/xml")
      } else if (startsWith(r, "/supp/")) {
        nm <- sub("^/supp/", "", r)
        inc_env(counts, "supp_head")
        queue_resp(con, h, 0.08, 200L, "OK", "", ctype = "text/plain",
                   extra_hdrs = c(sprintf('Content-Disposition: attachment; filename="%s.csv"', nm),
                                  "Content-Length: 1234"))
      } else {
        send_resp(con, 404L, "Not Found", '{"error":"not found"}')
      }
    }
  }

  now <- as.numeric(Sys.time())
  if (length(conns) > 0L) {
    keep <- list()
    for (item in conns) {
      if (now >= item$due) {
        inc_env(active_by_host, item$host, -1L)
        send_resp(item$con, item$status, item$reason, item$body, item$ctype, item$extra_hdrs)
      } else {
        keep[[length(keep) + 1L]] <- item
      }
    }
    conns <- keep
  }
}
tryCatch(close(srv), error = function(e) NULL)
)---'
  writeLines(srv_code, srv_file)
  system2(rscript, c("--vanilla", srv_file, port_file), wait = FALSE,
          stdin = "", stdout = FALSE, stderr = FALSE)

  deadline <- Sys.time() + 10
  while (!file.exists(port_file) && Sys.time() < deadline) Sys.sleep(0.05)
  if (!file.exists(port_file)) {
    unlink(c(srv_file, port_file))
    testthat::skip("loopback workflow test server failed to start")
  }
  port <- as.integer(readLines(port_file, n = 1L, warn = FALSE))
  base_url <- sprintf("http://127.0.0.1:%d", port)

  ready <- FALSE
  while (!ready && Sys.time() < deadline) {
    ready <- tryCatch({
      r <- httr2::request(paste0(base_url, "/stats")) |>
        httr2::req_timeout(1) |>
        httr2::req_perform()
      httr2::resp_status(r) == 200L
    }, error = function(e) FALSE)
    if (!ready) Sys.sleep(0.05)
  }
  if (!ready) {
    unlink(c(srv_file, port_file))
    testthat::skip("loopback workflow test server did not become ready")
  }

  list(
    port = port,
    base_url = base_url,
    stats = function() {
      httr2::request(paste0(base_url, "/stats")) |>
        httr2::req_perform() |>
        httr2::resp_body_json()
    },
    reset = function() {
      httr2::request(paste0(base_url, "/reset")) |>
        httr2::req_perform()
      invisible(NULL)
    },
    stop = function() {
      tryCatch(
        httr2::request(paste0(base_url, "/quit")) |>
          httr2::req_timeout(1) |>
          httr2::req_perform(),
        error = function(e) NULL
      )
      unlink(c(srv_file, port_file))
    }
  )
}

test_that(".http_perform_parallel enforces per-host host_max_active caps while overlapping hosts", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)
  withr::local_options(metacheck.test_parallel = TRUE)

  # 6 requests to localhost (cap 2) + 6 requests to 127.0.0.1 (cap 4)
  reqs <- c(
    lapply(1:6, \(i) httr2::request(sprintf("http://localhost:%d/slow?i=%d", srv$port, i))),
    lapply(1:6, \(i) httr2::request(sprintf("http://127.0.0.1:%d/slow?i=%d", srv$port, i)))
  )
  resps <- metacheck:::.http_perform_parallel(
    reqs,
    max_active = 10L,
    host_max_active = c("localhost" = 2L, "127.0.0.1" = 4L)
  )
  expect_length(resps, 12L)
  expect_true(all(vapply(resps, \(r) inherits(r, "httr2_response") && httr2::resp_status(r) == 200L, logical(1))))

  st <- srv$stats()
  expect_lte(st$peak_by_host$localhost, 2L)
  expect_lte(st$peak_by_host$`127.0.0.1`, 4L)
  # Cross-host overlap: combined peak exceeds either individual host cap
  expect_gte(st$peak_all, 3L)
})

test_that(".osf_lookup_target_url enforces same-origin safety and builds combined embeds", {
  api <- "https://api.osf.io/v2"
  expect_equal(
    metacheck:::.osf_lookup_target_url("https://api.osf.io/v2/nodes/abcde/", api),
    "https://api.osf.io/v2/nodes/abcde/?embed=registrations&embed=bibliographic_contributors"
  )
  expect_equal(
    metacheck:::.osf_lookup_target_url("https://api.osf.io/v2/nodes/abcde/?view_only=xyz", api),
    "https://api.osf.io/v2/nodes/abcde/?view_only=xyz&embed=registrations&embed=bibliographic_contributors"
  )
  expect_equal(
    metacheck:::.osf_lookup_target_url("https://api.osf.io/v2/registrations/reg01/", api),
    "https://api.osf.io/v2/registrations/reg01/?embed=bibliographic_contributors"
  )
  expect_equal(
    metacheck:::.osf_lookup_target_url("https://api.osf.io/v2/files/f123/", api),
    "https://api.osf.io/v2/files/f123/"
  )
  # Reject cross-origin redirect to prevent leaking OSF bearer tokens
  expect_null(metacheck:::.osf_lookup_target_url("https://evil.example.com/v2/nodes/abcde/", api))
})

test_that(".osf_lookup_many resolves redirects in parallel and deduplicates with .osf_info", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)
  osf_cache_clear()
  on.exit(osf_cache_clear(), add = TRUE)

  withr::local_options(
    metacheck.test_parallel = TRUE,
    metacheck.osf.api = paste0(srv$base_url, "/v2"),
    metacheck.osf.delay = 0,
    metacheck.osf.cache = TRUE
  )

  ids <- c("abcde", "reg01", "fil01")
  res <- metacheck:::.osf_lookup_many(ids)
  expect_equal(names(res), ids)
  expect_equal(res$abcde$type, "nodes")
  expect_equal(res$reg01$type, "registrations")
  expect_equal(res$fil01$type, "files")

  st1 <- srv$stats()
  expect_equal(st1$counts$osf_guid_abcde, 1L)
  expect_equal(st1$counts$osf_node_abcde, 1L)
  expect_equal(st1$counts$osf_guid_fil01, 1L)
  expect_equal(st1$counts$osf_file_fil01, 1L)

  # .osf_info() reuses .osf_guid_info_cache with ZERO additional HTTP requests!
  info <- metacheck:::.osf_info(ids)
  expect_equal(nrow(info), 3L)
  expect_equal(info$osf_type, c("nodes", "registrations", "files"))
  expect_equal(info$contributors[[1L]], "Ada Lovelace")

  st2 <- srv$stats()
  expect_equal(st2$counts, st1$counts)
})

test_that(".github_tree_files_many and .repo_readmes_from_listings batch in parallel", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)

  withr::local_options(
    metacheck.test_parallel = TRUE,
    metacheck.github.api = srv$base_url,
    metacheck.github.raw = paste0(srv$base_url, "/raw")
  )

  urls <- paste0("https://github.com/org/repo", 1:4)
  res <- metacheck:::.github_tree_files_many(urls, cache = FALSE)
  expect_length(res, 4L)
  expect_true(all(vapply(res, \(r) !isTRUE(r$gated), logical(1))))
  expect_equal(vapply(res, \(r) r$license, character(1)), rep("MIT", 4L))
  expect_equal(vapply(res, \(r) nrow(r$files), integer(1)), rep(2L, 4L))

  st1 <- srv$stats()
  expect_gte(st1$peak_all, 2L)

  srv$reset()
  readmes <- metacheck:::.repo_readmes_from_listings(lapply(res, `[[`, "files"))
  expect_equal(readmes, paste0("# README for org/repo", 1:4))
  st2 <- srv$stats()
  expect_gte(st2$peak_all, 2L)
})

test_that(".gitlab_tree_files_many batches metadata and paginated trees in parallel", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)

  withr::local_options(
    metacheck.test_parallel = TRUE,
    metacheck.gitlab.api = srv$base_url
  )

  urls <- paste0("https://gitlab.com/grp/proj", 1:3)
  res <- metacheck:::.gitlab_tree_files_many(urls, cache = FALSE)
  expect_length(res, 3L)
  expect_true(all(vapply(res, \(r) !isTRUE(r$gated), logical(1))))
  expect_equal(vapply(res, \(r) nrow(r$files), integer(1)), rep(2L, 3L))
  expect_equal(res[[1L]]$files$size, c(111, 222))

  st <- srv$stats()
  expect_gte(st$peak_all, 2L)
})

test_that("report(paperlist) prefetches across hosts, coalesces PubPeer, and deduplicates OSF", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)
  osf_cache_clear()
  on.exit(osf_cache_clear(), add = TRUE)
  rm(list = ls(metacheck:::.github_owner_memo, all.names = TRUE),
     envir = metacheck:::.github_owner_memo)

  localhost_url <- sprintf("http://localhost:%d", srv$port)
  withr::local_options(
    metacheck.test_parallel = TRUE,
    metacheck.osf.api = paste0(srv$base_url, "/v2"),
    metacheck.osf.delay = 0,
    metacheck.osf.cache = TRUE,
    metacheck.github.api = srv$base_url,
    metacheck.github.raw = paste0(srv$base_url, "/raw"),
    metacheck.crossref.api = localhost_url,
    metacheck.europepmc.api = paste0(localhost_url, "/epmc/"),
    metacheck.pubpeer.url = paste0(srv$base_url, "/pubpeer")
  )

  base_bib <- demopaper()$bib[1L, , drop = FALSE]
  base_bib$doi <- "10.1000/ref1"
  mk_paper <- function(id, doi, osf_id, gh_slug) {
    p <- test_paper(text = paste0(
      "Data at https://osf.io/", osf_id, " and code at https://github.com/", gh_slug, "."
    ))
    p$paper_id <- id
    p$info$paper_id <- id
    p$info$doi <- doi
    b <- base_bib
    b$text_id <- p$text$text_id[[1L]]
    p$bib <- b
    p$bib_match <- p$bib_match[0L, , drop = FALSE]
    p
  }
  p1 <- mk_paper("p1", "10.1000/art1", "abcde", "org/repo1")
  p2 <- mk_paper("p2", "10.1000/art2", "fghij", "org/repo2")
  pl <- paperlist(list(p1, p2))

  out_dir <- withr::local_tempdir()
  out_files <- file.path(out_dir, c("p1.qmd", "p2.qmd"))
  res <- suppressMessages(suppressWarnings(
    report(
      pl,
      modules = c("prereg_check", "repo_check", "ref_pubpeer", "peer_review"),
      output_file = out_files,
      output_format = "qmd"
    )
  ))

  expect_length(res, 2L)
  expect_true(all(file.exists(out_files)))
  expect_match(res[[1L]]$peer_review$summary_text, "PubPeer has 2 comments", fixed = TRUE)
  expect_equal(res[[1L]]$ref_pubpeer$traffic_light, "info")
  expect_equal(res[[1L]]$ref_pubpeer$table$total_comments, 1)
  expect_equal(res[[2L]]$ref_pubpeer$table$total_comments, 1)

  st <- srv$stats()
  # All 4 PubPeer module calls (2 papers x {ref_pubpeer, peer_review}) coalesced into 1 POST!
  expect_equal(st$counts$pubpeer, 1L)
  # Each OSF GUID resolved ONCE across BOTH prereg_check and repo_check!
  expect_equal(st$counts$osf_guid_abcde, 1L)
  expect_equal(st$counts$osf_node_abcde, 1L)
  expect_equal(st$counts$osf_guid_fghij, 1L)
  expect_equal(st$counts$osf_node_fghij, 1L)
  # Each GitHub repo fetched ONCE (zero redundant calls)!
  expect_equal(st$counts$`gh_meta_org/repo1`, 1L)
  expect_equal(st$counts$`gh_tree_org/repo1`, 1L)
  expect_equal(st$counts$`gh_meta_org/repo2`, 1L)
  expect_equal(st$counts$`gh_tree_org/repo2`, 1L)
  # Crossref + Europe PMC fetched once per paper, concurrently with other hosts!
  expect_equal(st$counts$cr_pr, 2L)
  expect_equal(st$counts$cr_art, 2L)
  expect_equal(st$counts$epmc_search, 2L)
  expect_gte(st$peak_all, 3L)
})

test_that("convert_grobid submits multiple PDFs in bounded parallel waves", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)
  withr::local_options(metacheck.test_parallel = TRUE)

  in_dir <- withr::local_tempdir()
  out_dir <- withr::local_tempdir()
  pdfs <- file.path(in_dir, paste0("doc", 1:4, ".pdf"))
  for (f in pdfs) writeLines("%PDF-1.5", f)

  xmls <- suppressMessages(convert_grobid(pdfs, out_dir, api_url = srv$base_url))
  expect_length(xmls, 4L)
  expect_true(all(file.exists(xmls)))

  st <- srv$stats()
  expect_equal(st$counts$grobid_alive, 1L)
  expect_equal(st$counts$grobid_proc, 4L)
  expect_gte(st$peak_all, 2L)
  expect_lte(st$peak_all, 3L)
})

test_that("grobid_to_bibr batches add_bib_match across multiple XMLs and preserves paper_ids", {
  xml1 <- demofile("xml")
  tmp <- withr::local_tempdir()
  f1 <- file.path(tmp, "a.xml")
  f2 <- file.path(tmp, "b.xml")
  file.copy(xml1, f1)
  file.copy(xml1, f2)

  seen_calls <- list()
  local_mocked_bindings(add_bib_match = function(paper, ...) {
    seen_calls[[length(seen_calls) + 1L]] <<- list(is_list = metacheck:::.is_paper_list(paper),
                                                   n = if (metacheck:::.is_paper_list(paper)) length(paper) else 1L)
    paper
  })

  res <- suppressWarnings(grobid_to_bibr(c(f1, f2), save_path = NULL, crossref_lookup = TRUE))
  expect_length(seen_calls, 1L)
  expect_true(seen_calls[[1L]]$is_list)
  expect_equal(seen_calls[[1L]]$n, 2L)
  expect_length(res, 2L)
  # Original paper_ids restored (no temporary .__mc_grobid_ sentinel leaked)
  expect_false(any(grepl("__mc_grobid_", names(res), fixed = TRUE)))
})

test_that(".supplement_resolve_many resolves multiple HEAD probes in parallel", {
  srv <- .start_workflow_loopback_server()
  on.exit(srv$stop(), add = TRUE)
  withr::local_options(metacheck.test_parallel = TRUE)

  urls <- paste0(srv$base_url, "/supp/table", 1:4)
  res <- metacheck:::.supplement_resolve_many(urls)
  expect_length(res, 4L)
  expect_equal(vapply(res, `[[`, character(1), "file_name"), paste0("table", 1:4, ".csv"))
  expect_equal(vapply(res, `[[`, numeric(1), "file_size"), rep(1234, 4L))

  st <- srv$stats()
  expect_gte(st$peak_all, 2L)
})
