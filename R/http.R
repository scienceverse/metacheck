# Unified internal HTTP transport, retry, per-host rate-limit, and parallel
# execution layer.
#
# Centralizes the request construction (.mc_request), shared per-host
# rate-limit tracking (.host_rate_limit_cache), transient/retry factories
# (.storage_is_transient_factory, .storage_retry_after_factory, .http_req_retry),
# loopback token policy (.http_is_loopback, .http_may_send_token), parallel
# execution (.http_perform_parallel), and batched metadata queries (.batch_query)
# previously scattered across R/utils.R, R/repo-download.R, R/zip-peek.R, and
# R/archive-osf.R.

# A request with a stall guard (#473): curl gives up when the connection
# moves less than 1 KB/s for `low_speed_time` seconds, or cannot connect
# within 30 s. Without one, a connection that stalled without closing kept
# repo_check waiting indefinitely. Not for requests where the server works
# before answering (LLM calls, GROBID/bibr conversions, uploads).
#
# The address is encoded first, so a space in a repository's file path does
# not stop the request (#667); an address already encoded is left as it is.
.mc_request <- function(url, low_speed_time = 60) {
  httr2::request(utils::URLencode(url)) |>
    httr2::req_options(low_speed_limit = 1024L,
                       low_speed_time = as.integer(low_speed_time),
                       connecttimeout = 30L)
}

# TRUE when `host` is `localhost` or a loopback IP literal (127.0.0.0/8 or ::1).
# Intentionally excludes *.localhost (a resolver may route subdomains remotely).
.http_is_loopback <- function(host) {
  if (!is.character(host) || length(host) != 1L || is.na(host)) return(FALSE)
  h <- tolower(sub("\\.+$", "", gsub("^\\[|\\]$", "", trimws(host))))
  if (!nzchar(h)) return(FALSE)
  if (h %in% c("localhost", "::1", "0:0:0:0:0:0:0:1")) return(TRUE)
  if (grepl("^127\\.(?:[0-9]{1,3}\\.){2}[0-9]{1,3}$", h)) {
    octs <- suppressWarnings(as.integer(strsplit(h, ".", fixed = TRUE)[[1L]]))
    return(length(octs) == 4L && all(!is.na(octs) & octs >= 0L & octs <= 255L))
  }
  FALSE
}

# Bearer tokens may travel over https:// anywhere, or over plain http:// only
# to localhost / loopback addresses.
.http_may_send_token <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url) || !nzchar(url)) return(FALSE)
  parts <- tryCatch(httr2::url_parse(url), error = function(e) NULL)
  if (is.null(parts)) return(FALSE)
  scheme <- tolower(parts$scheme %||% "")
  if (identical(scheme, "https")) return(TRUE)
  identical(scheme, "http") && .http_is_loopback(parts$hostname %||% "")
}

# Statuses treated as transient when fetching storage/file bytes: 403 is
# included alongside 429 and 5xx because S3/storage hosts emit transient 403s
# under burst concurrency or short pre-signed URL expiry.
.storage_is_transient <- function(resp) {
  httr2::resp_status(resp) %in% c(403, 429, 500, 502, 503, 504)
}

# Exponential backoff ceiling (2s, 4s, ... capped at 30s).
.storage_backoff <- function(attempt) {
  min(2^attempt, 30)
}

# Read a host-reported rate-limit reset off a 429 response (seconds from now,
# or NA if the response carries no rate-limit headers). Supports both IETF
# RateLimit-* (Dryad, GitLab) and X-RateLimit-* (Zenodo, GitHub).
.rate_limit_wait <- function(resp) {
  remaining <- httr2::resp_header(resp, "ratelimit-remaining") %||%
    httr2::resp_header(resp, "x-ratelimit-remaining")
  reset <- httr2::resp_header(resp, "ratelimit-reset") %||%
    httr2::resp_header(resp, "x-ratelimit-reset")

  if (is.null(remaining) || is.null(reset)) return(NA_real_)
  if (!identical(suppressWarnings(as.numeric(remaining)), 0)) return(NA_real_)

  reset_time <- suppressWarnings(as.numeric(reset))
  if (is.na(reset_time)) return(NA_real_)

  wait <- reset_time - as.numeric(Sys.time())
  if (is.na(wait) || wait < 0) 0 else wait
}

# Session-scoped, per-host record of the last confirmed rate-limit reset time
# (Unix timestamp) shared across all archive, download, and zip-peek callers.
.host_rate_limit_cache <- new.env(parent = emptyenv())

.host_rate_limit_record <- function(host, wait) {
  if (is.null(host) || is.na(wait)) return(invisible(NULL))
  service <- .key_service_for_host(host)
  if (!is.na(service)) .key_problem_record(service, "limit", Sys.time() + wait)
  reset_at <- as.numeric(Sys.time()) + wait
  prev <- .host_rate_limit_cache[[host]]
  if (is.null(prev) || reset_at > prev) {
    .host_rate_limit_cache[[host]] <- reset_at
  }
  invisible(NULL)
}

.host_rate_limit_remaining <- function(host) {
  if (is.null(host)) return(NA_real_)
  reset_at <- .host_rate_limit_cache[[host]]
  if (is.null(reset_at)) return(NA_real_)
  remaining <- reset_at - as.numeric(Sys.time())
  if (remaining <= 0) {
    rm(list = host, envir = .host_rate_limit_cache)
    return(NA_real_)
  }
  remaining
}

.format_wait_duration <- function(seconds) {
  if (seconds < 60) return(sprintf("%ds", ceiling(seconds)))
  if (seconds < 3600) return(sprintf("%.1f min", seconds / 60))
  sprintf("%.1f hours", seconds / 3600)
}

.announce_rate_limit_wait <- function(wait, resp = NULL, host = NULL) {
  if (wait > 5) {
    if (is.null(host) && !is.null(resp)) {
      host <- tryCatch(httr2::url_parse(httr2::resp_url(resp))$hostname, error = \(e) NULL)
    }
    host_part <- if (!is.null(host)) sprintf(" from %s", host) else ""
    message(sprintf(
      "Rate limit reached%s; waiting %s for the host's own reset before retrying (Ctrl+C to stop, or use skip_on_api_limit = TRUE to skip this file instead of waiting).",
      host_part, .format_wait_duration(wait)))
  }
}

.storage_retry_after_factory <- function(skip_on_api_limit = FALSE) {
  skip_on_api_limit <- isTRUE(skip_on_api_limit) ||
    isTRUE(getOption("metacheck.skip_on_api_limit", FALSE))
  function(resp) {
    if (isTRUE(skip_on_api_limit)) return(NA_real_)
    wait <- .rate_limit_wait(resp)
    if (is.na(wait)) {
      ra <- tryCatch(as.numeric(httr2::resp_retry_after(resp)), error = \(e) NA_real_)
      if (length(ra) == 1L && is.finite(ra)) wait <- max(0, ra)
    }
    if (!is.na(wait)) {
      host <- tryCatch(httr2::url_parse(httr2::resp_url(resp))$hostname, error = \(e) NULL)
      .host_rate_limit_record(host, wait)
      .announce_rate_limit_wait(wait, resp)
    }
    wait
  }
}

.storage_is_transient_factory <- function(skip_on_api_limit = FALSE) {
  skip_on_api_limit <- isTRUE(skip_on_api_limit) ||
    isTRUE(getOption("metacheck.skip_on_api_limit", FALSE))
  function(resp) {
    if (!.storage_is_transient(resp)) return(FALSE)
    if (isTRUE(skip_on_api_limit) && httr2::resp_status(resp) == 429L) {
      wait <- .rate_limit_wait(resp)
      if (!is.na(wait)) return(FALSE)
    }
    TRUE
  }
}

.wait_out_known_rate_limit <- function(url, skip_on_api_limit = FALSE) {
  skip_on_api_limit <- isTRUE(skip_on_api_limit) ||
    isTRUE(getOption("metacheck.skip_on_api_limit", FALSE))
  host <- tryCatch(httr2::url_parse(url)$hostname, error = \(e) NULL)
  remaining <- .host_rate_limit_remaining(host)
  if (is.na(remaining)) return(TRUE)
  if (isTRUE(skip_on_api_limit)) return(FALSE)
  .announce_rate_limit_wait(remaining, host = host)
  Sys.sleep(remaining)
  TRUE
}

# Attach metacheck's shared storage retry policy to an httr2 request.
.http_req_retry <- function(req, skip_on_api_limit = FALSE, max_tries = 3L,
                            is_transient = NULL) {
  if (is.null(is_transient)) {
    is_transient <- .storage_is_transient_factory(skip_on_api_limit)
  }
  httr2::req_retry(
    req,
    max_tries = max_tries,
    retry_on_failure = TRUE,
    is_transient = is_transient,
    backoff = .storage_backoff,
    after = .storage_retry_after_factory(skip_on_api_limit)
  )
}

# Whether parallel HTTP execution is active. Disabled during MOCK_CAPTURE,
# active httr2 mocking, and ordinary testthat runs (unless tests explicitly opt
# in with options(metacheck.test_parallel = TRUE) against a local test server).
.http_use_parallel <- function() {
  if (isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")) return(FALSE)
  if (!is.null(getOption("httr2_mock"))) return(FALSE)
  if (isTRUE(getOption("metacheck.test_parallel", FALSE))) return(TRUE)
  !isTRUE(Sys.getenv("TESTTHAT") == "true")
}

.http_httr2_state <- new.env(parent = emptyenv())

# httr2 <= 1.3.0's RequestQueue$process1() checks `n_active <= self$max_active`
# rather than `<`, launching `max_active + 1` simultaneous requests. Detect once
# so .http_perform_parallel() compensates and never exceeds the requested cap.
.httr2_max_active_off_by_one <- function() {
  val <- .http_httr2_state$off_by_one
  if (!is.null(val)) return(val)
  val <- tryCatch({
    rq <- get0("RequestQueue", envir = asNamespace("httr2"))
    fn <- if (!is.null(rq)) rq$public_methods$process1 else NULL
    if (is.function(fn)) {
      grepl("n_active\\s*<=\\s*self\\$max_active",
            paste(deparse(fn), collapse = "\n"))
    } else {
      FALSE
    }
  }, error = function(e) FALSE)
  .http_httr2_state$off_by_one <- val
  val
}

.http_resp_to_error <- function(resp) {
  err <- tryCatch({
    httr2::resp_check_status(resp)
    NULL
  }, error = function(e) e)
  if (inherits(err, "error")) return(err)
  simpleError(sprintf("HTTP %d", httr2::resp_status(resp)))
}

.http_default_backoff <- function(attempt) {
  round(min(stats::runif(1L, min = 1, max = 2^attempt), 60), 1)
}

# Perform a list of httr2 requests in parallel in production with bounded
# retries (honoring req_retry()'s max_tries, max_seconds, retry_on_failure,
# is_transient, after / Retry-After, and backoff policies) and exact max_active
# concurrency caps.
#
# httr2's own req_perform_parallel() cannot be relied on for retries:
#   1. PooledRequest$handle_response() skips retries whenever req_error() has
#      is_error = \(r) FALSE (so 429/5xx responses are never retried),
#   2. PooledRequest$fail() routes curl/connection errors to done_error() so
#      retry_on_failure = TRUE is ignored, and
#   3. RequestQueue$can_retry() returns TRUE unconditionally (ignoring
#      max_tries and looping forever on a permanently failing host).
# We therefore perform each wave with is_error = \(r) FALSE and drive retries
# ourselves up to each request's configured max_tries / deadline.
.http_perform_parallel <- function(reqs, paths = NULL, on_error = "continue",
                                   progress = FALSE, max_active = NULL,
                                   host_max_active = NULL) {
  n <- length(reqs)
  if (n == 0L) return(list())

  req_max_active <- if (is.null(max_active)) 10L else max(1L, as.integer(max_active))

  if (!.http_use_parallel() || n == 1L || req_max_active <= 1L) {
    return(httr2::req_perform_sequential(reqs, paths = paths,
                                         on_error = on_error, progress = progress))
  }

  host_caps <- NULL
  if (length(host_max_active) > 0L && !is.null(names(host_max_active))) {
    host_caps <- pmax(1L, as.integer(host_max_active))
    names(host_caps) <- tolower(names(host_max_active))
  }

  now0 <- as.numeric(Sys.time())
  max_tries <- numeric(n)
  deadlines <- numeric(n)
  retry_on_failure <- logical(n)
  is_transient_fns <- vector("list", n)
  backoff_fns <- vector("list", n)
  after_fns <- vector("list", n)
  orig_is_error_fns <- vector("list", n)
  hosts <- character(n)
  wire_reqs <- vector("list", n)

  default_transient <- function(resp) httr2::resp_status(resp) %in% c(429L, 503L)

  for (i in seq_len(n)) {
    req <- reqs[[i]]
    pol <- req$policies %||% list()
    has_wait <- !is.null(pol$retry_max_wait)
    mt <- pol$retry_max_tries %||% if (has_wait) Inf else 1L
    max_tries[[i]] <- max(1, as.numeric(mt))
    deadlines[[i]] <- now0 + as.numeric(pol$retry_max_wait %||% Inf)
    retry_on_failure[[i]] <- isTRUE(pol$retry_on_failure)
    is_transient_fns[[i]] <- pol$retry_is_transient %||% default_transient
    backoff_fns[[i]] <- pol$retry_backoff %||% .http_default_backoff
    after_fns[[i]] <- pol$retry_after %||% httr2::resp_retry_after
    orig_is_error_fns[[i]] <- pol$error_is_error %||% httr2::resp_is_error
    hosts[[i]] <- tolower(tryCatch(httr2::url_parse(req$url)$hostname, error = \(e) "") %||% "")
    wire_reqs[[i]] <- httr2::req_error(req, is_error = function(resp) FALSE)
  }

  eff_max_active <- if (.httr2_max_active_off_by_one()) {
    max(1L, req_max_active - 1L)
  } else {
    req_max_active
  }
  window_size <- max(4L * req_max_active, 16L)

  resps <- vector("list", n)
  tries <- integer(n)
  ready_at <- numeric(n)
  pending <- seq_len(n)

  while (length(pending) > 0L) {
    now <- as.numeric(Sys.time())
    # Drop requests whose retry deadline has already passed (they keep their
    # previous response/error in resps[[i]]).
    expired <- pending[tries[pending] > 0L & now >= deadlines[pending]]
    if (length(expired) > 0L) {
      pending <- setdiff(pending, expired)
      if (length(pending) == 0L) break
    }

    due <- pending[ready_at[pending] <= now + 0.05]
    if (length(due) == 0L) {
      wait_s <- min(ready_at[pending]) - now
      if (wait_s > 0) Sys.sleep(wait_s)
      now <- as.numeric(Sys.time())
      expired <- pending[tries[pending] > 0L & now >= deadlines[pending]]
      if (length(expired) > 0L) {
        pending <- setdiff(pending, expired)
        if (length(pending) == 0L) break
      }
      due <- pending[ready_at[pending] <= now + 0.05]
      if (length(due) == 0L) due <- pending[[which.min(ready_at[pending])]]
    }

    if (!is.null(host_caps)) {
      # Enforce per-host active caps by limiting how many requests for each
      # capped host enter one wave, allowing uncapped / other hosts to overlap
      # concurrently in the same libcurl multi-handle wave.
      picked <- integer(0)
      host_counts <- integer(length(host_caps))
      names(host_counts) <- names(host_caps)
      for (idx in due) {
        h <- hosts[[idx]]
        if (nzchar(h) && h %in% names(host_caps)) {
          if (host_counts[[h]] >= host_caps[[h]]) next
          host_counts[[h]] <- host_counts[[h]] + 1L
        }
        picked <- c(picked, idx)
        if (length(picked) >= req_max_active) break
      }
      if (length(picked) > 0L) due <- picked
    } else if (length(due) > window_size) {
      due <- due[seq_len(window_size)]
    }

    # Remove partial/error output written by an earlier failed attempt before retrying.
    if (!is.null(paths)) {
      for (i in due) {
        if (tries[[i]] > 0L && !is.na(paths[[i]]) && file.exists(paths[[i]])) {
          unlink(paths[[i]])
        }
      }
    }

    tries[due] <- tries[due] + 1L
    wave_paths <- if (is.null(paths)) NULL else paths[due]
    wave_resps <- httr2::req_perform_parallel(
      wire_reqs[due],
      paths = wave_paths,
      on_error = "continue",
      progress = FALSE,
      max_active = eff_max_active
    )

    now <- as.numeric(Sys.time())
    still_pending <- setdiff(pending, due)
    retry_queue <- integer(0)
    stop_early <- FALSE

    for (k in seq_along(due)) {
      i <- due[[k]]
      r <- wave_resps[[k]]
      resps[[i]] <- r
      can_more <- (tries[[i]] < max_tries[[i]]) && (now < deadlines[[i]])

      if (inherits(r, "error")) {
        if (can_more && retry_on_failure[[i]]) {
          wait <- tryCatch(as.numeric(backoff_fns[[i]](tries[[i]])), error = \(e) 1)
          if (length(wait) != 1L || !is.finite(wait) || wait < 0) wait <- 0
          if (now + wait < deadlines[[i]]) {
            ready_at[[i]] <- now + wait
            retry_queue <- c(retry_queue, i)
            next
          }
        }
        if (identical(on_error, "return")) stop_early <- TRUE
      } else if (inherits(r, "httr2_response")) {
        transient <- can_more &&
          tryCatch(isTRUE(is_transient_fns[[i]](r)), error = \(e) FALSE)
        if (transient) {
          after <- tryCatch(as.numeric(after_fns[[i]](r)), error = \(e) NA_real_)
          has_after <- length(after) == 1L && is.finite(after)
          wait <- if (has_after) {
            max(0, after)
          } else {
            b <- tryCatch(as.numeric(backoff_fns[[i]](tries[[i]])), error = \(e) 1)
            if (length(b) != 1L || !is.finite(b) || b < 0) 0 else b
          }
          if (now + wait < deadlines[[i]]) {
            target_t <- now + wait
            ready_at[[i]] <- target_t
            retry_queue <- c(retry_queue, i)
            # Propagate an explicit host 429 retry-after pause to other pending
            # requests on the same host so later waves don't fire into it.
            if (httr2::resp_status(r) == 429L && has_after && wait > 0 && nzchar(hosts[[i]])) {
              same_host <- c(still_pending, retry_queue)
              same_host <- same_host[hosts[same_host] == hosts[[i]]]
              if (length(same_host) > 0L) {
                ready_at[same_host] <- pmax(ready_at[same_host], target_t)
              }
            }
            next
          }
        }
        if (identical(on_error, "return") &&
            tryCatch(isTRUE(orig_is_error_fns[[i]](r)), error = \(e) FALSE)) {
          stop_early <- TRUE
        }
      }
    }

    if (stop_early) break
    pending <- c(still_pending, retry_queue)
  }

  for (i in seq_len(n)) {
    r <- resps[[i]]
    if (inherits(r, "httr2_response") &&
        tryCatch(isTRUE(orig_is_error_fns[[i]](r)), error = \(e) FALSE)) {
      resps[[i]] <- .http_resp_to_error(r)
    }
  }

  if (identical(on_error, "stop")) {
    err_idx <- which(vapply(resps, inherits, logical(1), "error"))
    if (length(err_idx) > 0L) stop(resps[[err_idx[[1L]]]])
  }

  resps
}

# Perform a single GET httr2 request with run-scoped session memoization when a
# report/module session is active.
.http_session_perform <- function(req) {
  key <- .session_http_key(req)
  hit <- .session_http_get(key)
  if (!is.null(hit)) return(hit)
  resp <- httr2::req_perform(req)
  .session_http_put(key, resp)
  resp
}

# Perform a list of GET httr2 requests in parallel with run-scoped session
# memoization, normalizing connection/request failures to NULL.
.http_session_perform_parallel <- function(reqs, max_active = NULL,
                                           host_max_active = NULL) {
  n <- length(reqs)
  if (n == 0L) return(list())
  resps <- vector("list", n)
  use_session <- .session_active() && !isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")
  keys <- if (use_session) lapply(reqs, .session_http_key) else vector("list", n)
  need <- integer(0)
  batch_first <- new.env(parent = emptyenv())
  dup_of <- integer(n)
  for (i in seq_len(n)) {
    if (is.null(reqs[[i]])) next
    k <- keys[[i]]
    hit <- if (use_session) .session_http_get(k) else NULL
    if (!is.null(hit)) {
      resps[[i]] <- hit
    } else if (use_session && !is.null(k) && exists(k, envir = batch_first, inherits = FALSE)) {
      dup_of[[i]] <- get(k, envir = batch_first, inherits = FALSE)
    } else {
      if (use_session && !is.null(k)) assign(k, i, envir = batch_first)
      need <- c(need, i)
    }
  }
  if (length(need) > 0L) {
    got <- if (!.http_use_parallel()) {
      lapply(reqs[need], function(req) tryCatch(httr2::req_perform(req), error = function(e) NULL))
    } else {
      .http_perform_parallel(reqs[need], on_error = "continue",
                             progress = FALSE, max_active = max_active,
                             host_max_active = host_max_active)
    }
    for (k in seq_along(need)) {
      i <- need[[k]]
      r <- got[[k]]
      if (inherits(r, "httr2_response")) {
        resps[[i]] <- r
        if (use_session) .session_http_put(keys[[i]], r)
      }
    }
  }
  for (i in which(dup_of > 0L)) {
    resps[[i]] <- resps[[dup_of[[i]]]]
  }
  resps
}

# Call .batch_query() with optional per-host throttle parameters while staying
# compatible with legacy test mocks whose .batch_query signature omits `...`
# or returns a 1-element list assuming single-URL calls.
.batch_query_throttled <- function(urls, msg = NULL, accept = "application/json",
                                   req_func = \(req) {req},
                                   throttle_capacity = 5,
                                   throttle_fill_time_s = 1,
                                   max_active = NULL) {
  if (length(urls) == 0L) return(list())
  fmls <- names(formals(.batch_query))
  can_throttle <- ("throttle_capacity" %in% fmls) || ("..." %in% fmls)
  can_max_active <- ("max_active" %in% fmls) || ("..." %in% fmls)
  call_bq <- function(u) {
    if (can_throttle && can_max_active) {
      .batch_query(u, msg = msg, accept = accept, req_func = req_func,
                   throttle_capacity = throttle_capacity,
                   throttle_fill_time_s = throttle_fill_time_s,
                   max_active = max_active)
    } else if (can_throttle) {
      .batch_query(u, msg = msg, accept = accept, req_func = req_func,
                   throttle_capacity = throttle_capacity,
                   throttle_fill_time_s = throttle_fill_time_s)
    } else {
      .batch_query(u, msg = msg, req_func = req_func)
    }
  }
  resps <- call_bq(urls)
  if (length(resps) == 1L && length(urls) > 1L) {
    # Legacy test mock hardcoded to return list(one_resp) per call.
    resps <- lapply(urls, function(u) {
      r <- call_bq(u)
      if (length(r) >= 1L) r[[1L]] else NULL
    })
  }
  resps
}

#' Batch query
#'
#' @param urls A vector of URLs
#' @param batch_size Size of each batch
#' @param msg Message to show in progress bar - set to NULL to omit progressbar
#' @param delay Courtesy delay between batches (in seconds)
#' @param accept The header type to accept
#' @param req_func Function applied to each httr2 request before retry/error setup
#' @param throttle_capacity requests per `throttle_fill_time_s` to allow, or
#'   NULL (default) for no throttling. Only set this for a host known to
#'   rate-limit (e.g. CrossRef).
#' @param throttle_fill_time_s time window (seconds) `throttle_capacity`
#'   applies to. Ignored when `throttle_capacity` is NULL.
#' @param timeout_s per-request timeout (seconds)
#' @param max_active maximum concurrent in-flight requests in production, or
#'   NULL to derive from `throttle_capacity` (when set) or `batch_size`.
#'
#' @returns a list of responses
#' @keywords internal
.batch_query <- function(urls,
                         batch_size = 5,
                         msg = "Batch Query",
                         delay = 0.5,
                         accept = "application/json",
                         req_func = \(req) {req},
                         throttle_capacity = NULL,
                         throttle_fill_time_s = 1,
                         timeout_s = 60,
                         max_active = NULL) {
  if (length(urls) == 0) return(list())

  reqs <- lapply(urls, \(url) {
    tryCatch({
      req <- httr2::request(utils::URLencode(url)) |>
        httr2::req_headers(Accept = accept) |>
        httr2::req_timeout(timeout_s) |>
        req_func()
      if (!is.null(throttle_capacity)) {
        req <- req |> httr2::req_throttle(capacity = throttle_capacity,
                                          fill_time_s = throttle_fill_time_s)
      }
      if (is.null(req$policies$retry_max_tries) && is.null(req$policies$retry_max_wait)) {
        req <- req |>
          httr2::req_retry(
            max_tries = 5,
            retry_on_failure = TRUE,
            is_transient = \(resp) {
              status <- httr2::resp_status(resp)
              if (isTRUE(getOption("metacheck.skip_on_api_limit", FALSE)) && status == 429L) {
                return(FALSE)
              }
              status %in% c(429, 500, 502, 503, 504)
            }
          )
      }
      req |>
        httr2::req_error(is_error = \(resp) FALSE)
    }, error = \(e) {
      warning("Bad URL: ", url, call. = FALSE)
      return(NULL)
    })
  })

  n <- length(reqs)
  resps <- vector("list", n)
  capture_mode <- isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")
  use_session <- .session_active() && !capture_mode

  # Coalesce against the active run session's GET cache (and deduplicate
  # identical keys within this call while a session is active).
  keys <- if (use_session) lapply(reqs, .session_http_key) else vector("list", n)
  need_idx <- integer(0)
  dup_of <- integer(n)
  seen_key <- new.env(parent = emptyenv())
  for (i in seq_len(n)) {
    if (is.null(reqs[[i]])) next
    if (use_session && !is.null(keys[[i]])) {
      hit <- .session_http_get(keys[[i]])
      if (!is.null(hit)) {
        resps[[i]] <- hit
        next
      }
      if (exists(keys[[i]], envir = seen_key, inherits = FALSE)) {
        dup_of[[i]] <- get(keys[[i]], envir = seen_key, inherits = FALSE)
        next
      }
      assign(keys[[i]], i, envir = seen_key)
    }
    need_idx <- c(need_idx, i)
  }

  if (!is.null(msg)) {
    format <- sprintf("%s [:bar] :current/:total", msg)
    pb <- pb(n, format = format)
    cached_n <- n - length(need_idx)
    if (cached_n > 0L) pb$tick(cached_n)
  }

  if (length(need_idx) > 0L) {
    if (capture_mode) {
      for (pos in seq_along(need_idx)) {
        idx <- need_idx[[pos]]
        resps[[idx]] <- httr2::req_perform(reqs[[idx]])
        if (!is.null(msg)) { pb$tick(1) }
        if (pos < length(need_idx)) Sys.sleep(delay)
      }
    } else if (!is.null(throttle_capacity) || delay <= 0) {
      # Sliding-window parallel execution: httr2::req_perform_parallel() honors
      # req_throttle() natively via libcurl's multi handle with no wave barrier
      # or fixed inter-batch courtesy sleep. When throttled, cap default
      # concurrency by throttle_capacity rather than inflating to batch_size.
      eff_max_active <- if (!is.null(max_active)) {
        max(1L, as.integer(max_active))
      } else if (!is.null(throttle_capacity)) {
        min(max(1L, as.integer(ceiling(throttle_capacity))), 32L)
      } else {
        min(max(1L, as.integer(batch_size)), 32L)
      }
      resps[need_idx] <- .http_perform_parallel(
        reqs[need_idx],
        on_error = "continue",
        progress = FALSE,
        max_active = eff_max_active
      )
      if (!is.null(msg)) { pb$tick(length(need_idx)) }
    } else {
      # Unthrottled callers with an explicit courtesy delay still run each
      # batch concurrently in production while keeping the pause between
      # batches (and never after the last batch).
      batches <- split(need_idx, ceiling(seq_along(need_idx) / batch_size))
      eff_max_active <- if (!is.null(max_active)) {
        max(1L, as.integer(max_active))
      } else {
        min(max(1L, as.integer(batch_size)), 16L)
      }
      for (b in seq_along(batches)) {
        idx <- batches[[b]]
        resps[idx] <- .http_perform_parallel(
          reqs[idx],
          on_error = "continue",
          progress = FALSE,
          max_active = eff_max_active
        )
        if (!is.null(msg)) { pb$tick(length(idx)) }
        if (b < length(batches)) Sys.sleep(delay)
      }
    }
  }

  resps <- lapply(resps, \(r) if (is.null(r) || inherits(r, "httr2_response")) r else NULL)
  if (use_session) {
    for (i in need_idx) {
      if (!is.null(keys[[i]]) && !is.null(resps[[i]])) {
        .session_http_put(keys[[i]], resps[[i]])
      }
    }
    for (i in which(dup_of > 0L)) {
      resps[[i]] <- resps[[dup_of[[i]]]]
    }
  }
  resps
}
