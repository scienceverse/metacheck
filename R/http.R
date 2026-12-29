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

# How many seconds metacheck waits at most when a service refuses a request
# and says when to ask again (the Retry-After header). httr2 waits as long as
# the service asks: OpenAlex, whose budget starts again at midnight UTC, can
# ask for hours, and a run stood still for that time without a message.
.max_retry_wait <- function() {
  wait <- suppressWarnings(as.numeric(getOption("metacheck.max_retry_wait", 300)))
  if (length(wait) != 1L || is.na(wait) || wait < 0) 300 else wait
}

# The hosts that asked for a longer wait, with the time at which it ends, so
# that the message is given once and not for every request.
.long_wait_told <- new.env(parent = emptyenv())

# TRUE when a service asks for a longer wait than .max_retry_wait(); a message
# says so, once for each host until its wait is over.
.retry_wait_too_long <- function(resp) {
  wait <- tryCatch(httr2::resp_retry_after(resp), error = \(e) NA_real_)
  if (length(wait) != 1L || is.na(wait) || wait <= .max_retry_wait()) return(FALSE)
  host <- tryCatch(httr2::url_parse(httr2::resp_url(resp))$hostname, error = \(e) NULL) %||%
    "A web service"
  until <- .long_wait_told[[host]]
  if (is.null(until) || until < Sys.time()) {
    .long_wait_told[[host]] <- Sys.time() + wait
    message(sprintf(
      "%s refused a request and asks to wait %s; not waited for, so this information is missing (to wait up to n seconds, set options(metacheck.max_retry_wait = n)).",
      host, .format_wait_duration(wait)))
  }
  TRUE
}

# httr2::req_retry() for requests for information, without the waits that are
# longer than .max_retry_wait(): the refusal is then the answer. The default
# of `is_transient` is httr2's own. File downloads use .http_req_retry(), which
# announces the wait and can be told to skip the file.
.req_retry <- function(req, ..., is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 503)) {
  httr2::req_retry(req, ...,
                   is_transient = \(resp) isTRUE(is_transient(resp)) && !.retry_wait_too_long(resp))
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

# Perform a list of httr2 requests in parallel in production (respecting
# max_active concurrency cap when provided) and sequentially under testthat so
# httptest2 mock-API mode intercepts every request.
.http_perform_parallel <- function(reqs, paths = NULL, on_error = "continue",
                                   progress = FALSE, max_active = NULL) {
  if (!length(reqs)) return(list())
  mocking <- isTRUE(Sys.getenv("TESTTHAT") == "true")
  if (mocking) {
    httr2::req_perform_sequential(reqs, paths = paths,
                                  on_error = on_error, progress = progress)
  } else if (!is.null(max_active)) {
    httr2::req_perform_parallel(reqs, paths = paths,
                                on_error = on_error, progress = progress,
                                max_active = as.integer(max_active))
  } else {
    httr2::req_perform_parallel(reqs, paths = paths,
                                on_error = on_error, progress = progress)
  }
}

# Why a record could not be read, from the archive's answer: "unfound" when
# the archive says that it has no such record (a status in `gone`),
# "unreachable" when there was no answer, and otherwise the status ("HTTP
# 403", as researchbox_info() gives), because an archive that refuses a
# request or is out of order says nothing about the record. All of these were
# "unfound": with Harvard Dataverse offline (December 2026, every request
# answered 403 by its status page) each of its datasets was reported as one
# that could not be found (#974).
.unread_reason <- function(resp, gone = c(404L, 410L)) {
  if (!inherits(resp, "httr2_response")) return("unreachable")
  status <- httr2::resp_status(resp)
  if (status %in% gone) "unfound" else paste("HTTP", status)
}

# The warning that goes with .unread_reason(). `what` names the record and
# `where` the archive.
.unread_warning <- function(what, reason, where = NULL) {
  archive <- where %||% "the archive"
  warning(what, switch(reason,
    unfound = paste0(" could not be found", if (!is.null(where)) paste0(" on ", where)),
    unreachable = paste0(" could not be read: ", archive, " did not answer"),
    parse_error = paste0(" could not be read: the answer of ", archive, " was not in the expected form"),
    paste0(" could not be read: ", archive, " answered ", reason,
           ", which does not mean that the record does not exist")),
    call. = FALSE)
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
#'
#' @param max_tries attempts per request, including the first, for a
#'   refused or failed request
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
                         max_tries = 5) {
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
      req |>
        .req_retry(
          max_tries = max_tries,
          retry_on_failure = TRUE,
          is_transient = \(resp) {
            status <- httr2::resp_status(resp)
            if (isTRUE(getOption("metacheck.skip_on_api_limit", FALSE)) && status == 429L) {
              return(FALSE)
            }
            status %in% c(429, 500, 502, 503, 504)
          }
        ) |>
        httr2::req_error(is_error = \(resp) FALSE)
    }, error = \(e) {
      warning("Bad URL: ", url, call. = FALSE)
      return(NULL)
    })
  })

  n <- length(reqs)
  resps <- vector("list", n)
  batches <- split(seq_len(n), ceiling(seq_len(n) / batch_size))

  if (!is.null(msg)) {
    format <- sprintf("%s [:bar] :current/:total", msg)
    pb <- pb(n, format = format)
  }

  mocking <- isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")
  if (!mocking) {
    for (b in seq_along(batches)) {
      idx <- batches[[b]]
      valid_idx <- !sapply(reqs[idx], is.null)
      resps[idx][valid_idx] <- httr2::req_perform_sequential(
        reqs[idx][valid_idx],
        on_error = "continue",
        progress = FALSE
      )
      if (!is.null(msg)) { pb$tick(length(idx)) }
      if (b < length(batches)) Sys.sleep(delay)
    }
  } else {
    for (idx in seq_along(reqs)) {
      if (is.null(reqs[[idx]])) next
      resps[[idx]] <- httr2::req_perform(reqs[[idx]])
      if (!is.null(msg)) { pb$tick(1) }
      if (idx < length(reqs)) Sys.sleep(delay)
    }
  }

  resps <- lapply(resps, \(r) if (is.null(r) || inherits(r, "httr2_response")) r else NULL)
  resps
}
