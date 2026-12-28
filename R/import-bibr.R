#' Convert documents using bibr
#'
#' Converts document files (PDF, DOC, DOCX) to structured JSON using the bibr
#' extraction service. Supports four backends: metacheck's API on SURF
#' Research Cloud (\code{"surf"}), which converts PDF files and needs no API
#' key; the Scienceverse platform (\code{"scivrs"}) which uses a job queue
#' with load balancing; a self-hosted bibr instance (\code{"selfhosted"}) for
#' direct synchronous extraction (\code{POST /papers/extract}); and bibr's
#' asynchronous job API (\code{"bibr"}, \code{POST /papers/jobs} + status
#' polling + \code{/result}) offered by \code{bibr serve} and hosted bibr
#' gateways.
#'
#' When \code{backend = "auto"} (the default), the \code{"bibr"} backend is
#' used if \code{api_url} is not passed and either \code{BIBR_URL} is set or
#' \code{BIBR_API_KEY} is set without \code{api_key}, \code{SCIVRS_API_KEY},
#' or \code{BIBR_API_URL}. Otherwise \code{"scivrs"} is used if \code{api_key}
#' is provided or \code{SCIVRS_API_KEY} is set, \code{"selfhosted"} if
#' \code{api_url} is provided or \code{BIBR_API_URL} is set, and \code{"surf"}
#' otherwise.
#'
#' The \code{"surf"} backend sends the PDF to the \code{/convert} endpoint of
#' metacheck's API on SURF Research Cloud, whose address can be set with the
#' \code{SURF_API_URL} environment variable. It converts only PDF files (at
#' most 50 MB), always whole and without figures, so \code{include_figures},
#' \code{start_page} and \code{end_page} do not apply. The server deletes the
#' upload once it is converted, and the result an hour later.
#'
#' A self-hosted bibr server or hosted bibr gateway that requires
#' authentication (\code{bibr serve} with \code{AUTH_API_KEY} set, as on a
#' SURF Research Cloud workspace) gets its bearer token from \code{api_key} or
#' the \code{BIBR_API_KEY} environment variable; its address can be set with
#' \code{BIBR_URL} (or \code{BIBR_API_URL}). On \code{backend = "bibr"}, a
#' bearer token is never sent over plain \code{http://} except to
#' \code{localhost} or loopback addresses (\code{127.0.0.0/8}, \code{::1}).
#'
#' @param file_path Path to the document file, or a directory of documents
#' @param save_path Path to a directory in which to save the JSON file; there is no default, because CRAN does not allow writing into the
#'   working directory unless you ask for it
#' @param backend Which backend to use: \code{"auto"} (default) detects from
#'   the available API key and URL (see Details), \code{"surf"} uses
#'   metacheck's API on SURF Research Cloud, \code{"scivrs"} uses the
#'   Scienceverse platform, \code{"selfhosted"} uses a direct synchronous bibr
#'   API instance (\code{/papers/extract}), and \code{"bibr"} uses bibr's
#'   asynchronous job API (\code{/papers/jobs}).
#' @param api_key API key. For the scivrs backend, a Bearer token starting
#'   with \code{sv_}, defaulting to the \code{SCIVRS_API_KEY} env var. For the
#'   selfhosted and bibr backends, the server's bearer token if it requires
#'   one, defaulting to the \code{BIBR_API_KEY} env var (none if unset).
#' @param api_url Base URL of the API. Defaults to the appropriate URL for
#'   the selected backend (for surf, the \code{SURF_API_URL} env var or
#'   \code{https://metacheckserve.metacheck.src.surf-hosted.nl/api};
#'   for selfhosted, the \code{BIBR_API_URL} env var or
#'   \code{http://localhost:8000}; for bibr, \code{BIBR_URL}, then
#'   \code{BIBR_API_URL}, or \code{http://localhost:8000}).
#' @param include_figures Whether to include base64-encoded figure images
#'   in the output (default FALSE; not for the surf backend)
#' @param start_page First page of the file to extract (default 1; not for
#'   the surf backend)
#' @param end_page Last page of the file to extract (default Inf for all
#'   pages; not for the surf backend)
#' @param poll_interval Seconds between status polls, scivrs and bibr backends
#'   (default 2; grows up to \code{max(poll_interval, 10)} for bibr)
#' @param timeout Maximum seconds to wait for processing (default 600)
#' @param max_retries Maximum number of HTTP 429 retries for the \code{"bibr"}
#'   and \code{"selfhosted"} backends (default 5)
#' @param max_retry_wait Maximum seconds to wait on a single HTTP 429
#'   \code{Retry-After} delay for the \code{"bibr"} and \code{"selfhosted"}
#'   backends (default 120)
#' @param include_region_meta Optional logical for \code{"bibr"} and
#'   \code{"selfhosted"} backends: whether to request bounding-box region
#'   metadata in the export (default \code{NULL}, server default)
#' @param enrich_references Optional logical for \code{"bibr"} and
#'   \code{"selfhosted"} backends: whether to run reference enrichment
#'   (default \code{NULL}, server default)
#' @param ocr_mode Optional character string for \code{"bibr"} and
#'   \code{"selfhosted"} backends selecting the OCR mode (e.g. \code{"auto"},
#'   \code{"force"}, \code{"off"}; default \code{NULL}, server default)
#' @param output_format Output format to save: \code{"json"} (the default) or
#'   \code{"bibr"} (Zstd-compressed \code{.bibr} v1 archive). With
#'   \code{"bibr"}, the \code{"bibr"} and \code{"selfhosted"} backends negotiate
#'   \code{Accept: application/vnd.bibr.archive+zip, application/json;q=0.9} so
#'   \code{bibr serve} 0.10.0+ returns a native \code{.bibr} archive while older
#'   servers transparently return JSON that is packed locally with
#'   [write_bibr_archive()]; the \code{"surf"} and \code{"scivrs"} backends
#'   pack the returned bibr export locally.
#'
#' @return Path(s) to the saved JSON or \code{.bibr} file(s)
#' @export
#'
#' @examples
#' \dontrun{
#' # Auto-detect backend from environment variables
#' pdf <- demofile("pdf")
#' convert_bibr(pdf, save_path = tempdir())
#'
#' # Explicitly use metacheck's API on SURF Research Cloud
#' convert_bibr(pdf, save_path = tempdir(), backend = "surf")
#'
#' # Explicitly use Scienceverse platform
#' convert_bibr(pdf, save_path = tempdir(), backend = "scivrs")
#'
#' # Use self-hosted bibr instance (synchronous or async job API)
#' convert_bibr(pdf, save_path = tempdir(), backend = "selfhosted")
#' convert_bibr(pdf, save_path = tempdir(), backend = "bibr")
#'
#' # Extract specific pages
#' convert_bibr(pdf, save_path = tempdir(), start_page = 1, end_page = 10)
#'
#' # Directory of papers
#' dir <- system.file("demo", package = "metacheck")
#' convert_bibr(dir, save_path = "results/")
#' }
convert_bibr <- function(file_path,
                         save_path,
                         backend = c("auto", "surf", "scivrs", "selfhosted", "bibr"),
                         api_key = NULL,
                         api_url = NULL,
                         include_figures = FALSE,
                         start_page = 1,
                         end_page = Inf,
                         poll_interval = 2,
                         timeout = 600,
                         max_retries = 5,
                         max_retry_wait = 120,
                         include_region_meta = NULL,
                         enrich_references = NULL,
                         ocr_mode = NULL,
                         output_format = c("json", "bibr")) {
  backend <- match.arg(backend)
  output_format <- match.arg(output_format)
  # before any file is sent to a server: there is no default folder
  force(save_path)

  # auto-detect backend ----
  # (BIBR_URL, or a lone BIBR_API_KEY without BIBR_API_URL, selects the async
  # "bibr" job API when no explicit api_url was passed; otherwise a key means
  # Scienceverse, an address or BIBR_API_URL means self-hosted bibr, else SURF)
  if (backend == "auto") {
    env_scivrs <- .bibr_env("SCIVRS_API_KEY")
    env_bibr_api_url <- .bibr_env("BIBR_API_URL")
    if (is.null(api_url) && is.null(api_key) &&
        (nzchar(.bibr_env("BIBR_URL")) ||
         (!nzchar(env_scivrs) && !nzchar(env_bibr_api_url) && nzchar(.bibr_env("BIBR_API_KEY"))))) {
      backend <- "bibr"
    } else if (!is.null(api_key) || nzchar(env_scivrs)) {
      backend <- "scivrs"
    } else if (!is.null(api_url) || nzchar(env_bibr_api_url)) {
      backend <- "selfhosted"
    } else {
      backend <- "surf"
    }
  }

  if (backend == "surf" &&
      (isTRUE(include_figures) || start_page > 1 || is.finite(end_page))) {
    warning("The SURF API converts whole PDFs without figures; ",
            "include_figures, start_page and end_page are not used.",
            call. = FALSE)
  }

  # resolve API key (scivrs: required) ----
  if (backend == "scivrs" && is.null(api_key)) {
    api_key <- Sys.getenv("SCIVRS_API_KEY")
    if (nchar(api_key) == 0) {
      stop("API key not set. ",
           "Set the SCIVRS_API_KEY environment variable or pass api_key directly.",
           call. = FALSE)
    }
  }

  # resolve API key (selfhosted / bibr: optional bearer token) ----
  # Track explicit empty-string suppression so batch recursion does not re-read
  # BIBR_API_KEY from the environment for files 2..N.
  suppress_bibr_key <- FALSE
  if (backend %in% c("selfhosted", "bibr")) {
    if (is.null(api_key)) {
      env_bibr_key <- .bibr_env("BIBR_API_KEY")
      if (nzchar(env_bibr_key)) api_key <- env_bibr_key
    } else if (!nzchar(trimws(as.character(api_key)))) {
      api_key <- NULL
      suppress_bibr_key <- TRUE
    }
  }

  # resolve API URL ----
  if (is.null(api_url)) {
    api_url <- switch(backend,
      surf = .surf_api_url(),
      scivrs = "https://platform.metacheck.app",
      selfhosted = rep_if(.bibr_env("BIBR_API_URL"), "http://localhost:8000", replace = ""),
      bibr = rep_if(.bibr_env_url(), "http://localhost:8000", replace = "")
    )
  }

  # validate target URL, bearer-token transport policy (bibr backend), and
  # numeric retry/timeout bounds once before any upload ----
  if (backend == "bibr") {
    .bibr_check_target(api_url, api_key)
    if (!is.numeric(poll_interval) || length(poll_interval) != 1L ||
        !is.finite(poll_interval) || poll_interval <= 0) {
      stop(
        "poll_interval must be a positive number of seconds (0 would poll the server in ",
        "a tight loop), not ", format(poll_interval), ".",
        call. = FALSE
      )
    }
    if (!is.numeric(max_retries) || length(max_retries) != 1L ||
        !is.finite(max_retries) || max_retries < 0) {
      stop("max_retries must be a finite non-negative number, not ", format(max_retries), ".",
           call. = FALSE)
    }
    if (!is.numeric(max_retry_wait) || length(max_retry_wait) != 1L ||
        !is.finite(max_retry_wait) || max_retry_wait < 0) {
      stop("max_retry_wait must be a finite non-negative number, not ", format(max_retry_wait), ".",
           call. = FALSE)
    }
    if (!is.numeric(timeout) || length(timeout) != 1L ||
        !is.finite(timeout) || timeout <= 0) {
      stop("timeout must be a finite positive number, not ", format(timeout), ".",
           call. = FALSE)
    }
  }

  # handle directory or multiple files ----
  if (identical(output_format, "bibr") && backend %in% c("surf", "scivrs")) {
    .bibr_preflight_archive_writer()
  }

  if (length(file_path) == 1 && dir.exists(file_path)) {
    dir_path <- file_path
    pat <- if (backend %in% c("bibr", "selfhosted")) {
      "\\.(docx?|pdf|x?html?|epub|nxml)$"
    } else {
      "\\.(docx?|pdf)$"
    }
    file_path <- list.files(dir_path,
                            pattern = pat,
                            full.names = TRUE,
                            ignore.case = TRUE)
  }

  if (length(file_path) > 1) {
    if (identical(output_format, "bibr")) {
      out_names <- vapply(file_path, .bibr_output_filename, character(1),
                          output_format = "bibr", USE.NAMES = FALSE)
      dup <- duplicated(tolower(out_names))
      if (any(dup)) {
        stop(
          "Filename collision for output_format = \"bibr\": multiple input files map to '",
          out_names[which(dup)[[1L]]], "'",
          call. = FALSE
        )
      }
    }
    pb <- pb(length(file_path), "Converting :current/:total [:bar] (:what)")
    recur_key <- if (suppress_bibr_key) "" else api_key
    json_paths <- sapply(file_path, \(fp) {
      pb$tick(1, list(what = basename(fp)))
      tryCatch(
        convert_bibr(file_path = fp,
                     save_path = save_path,
                     backend = backend,
                     api_key = recur_key,
                     api_url = api_url,
                     include_figures = include_figures,
                     start_page = start_page,
                     end_page = end_page,
                     poll_interval = poll_interval,
                     timeout = timeout,
                     max_retries = max_retries,
                     max_retry_wait = max_retry_wait,
                     include_region_meta = include_region_meta,
                     enrich_references = enrich_references,
                     ocr_mode = ocr_mode,
                     output_format = output_format),
        error = \(e) {
          if (inherits(e, "metacheck_bibr_auth_error")) stop(e)
          logger("convert_bibr", conditionMessage(e))
          return(NULL)
        })
    })
    return(json_paths)
  }


  # convert page values to zero-based (NULL = omit from request) ----
  zb_start_page <- if (start_page > 1) start_page - 1 else NULL
  zb_end_page <- if (is.finite(end_page)) end_page - 1 else NULL

  # dispatch to backend ----
  contents <- switch(backend,
    surf = .bibr_request_surf(file_path, api_url, timeout),
    scivrs = .bibr_request_scivrs(
      file_path, api_url, api_key, include_figures,
      zb_start_page, zb_end_page, poll_interval, timeout
    ),
    bibr = .bibr_request_bibr(
      file_path, api_url, api_key, include_figures,
      zb_start_page, zb_end_page, poll_interval, timeout,
      max_retries = max_retries, max_retry_wait = max_retry_wait,
      include_region_meta = include_region_meta,
      enrich_references = enrich_references,
      ocr_mode = ocr_mode,
      output_format = output_format
    ),
    selfhosted = .bibr_request_selfhosted(
      file_path, api_url, include_figures,
      zb_start_page, zb_end_page,
      api_key = api_key, timeout = timeout,
      max_retries = max_retries, max_retry_wait = max_retry_wait,
      include_region_meta = include_region_meta,
      enrich_references = enrich_references,
      ocr_mode = ocr_mode,
      output_format = output_format
    )
  )

  # save result ----
  .bibr_save_result(contents, file_path, save_path, output_format = output_format)
}

#' Format Bib Authors
#'
#' Formats a structured author list (data frame with given/family columns)
#' as a display string.
#'
#' @param authors a data frame with \code{given} and \code{family} columns,
#'   or a list of such data frames
#'
#' @returns a character string (or vector) of formatted author names
#' @export
#'
#' @examples
#' authors <- data.frame(given = c("Alice H.", "Wendy"),
#'                       family = c("Eagly", "Wood"))
#' format_bib_authors(authors)
format_bib_authors <- function(authors) {
  if (is.list(authors) && !is.data.frame(authors)) {
    return(sapply(authors, format_bib_authors))
  }
  if (is.null(authors) || (is.data.frame(authors) && nrow(authors) == 0)) {
    return(NA_character_)
  }
  if (is.character(authors)) {
    a <- paste(authors, collapse = "; ")
    return(a)
  }
  paste(authors$family, authors$given, sep = ", ", collapse = "; ")
}


#' Check bibr server status
#'
#' @param api_url the URL to the bibr server
#' @param api_key the API key to use (NULL if local)
#' @param error whether to generate and error on failure
#'
#' @returns boolean
#' @keywords internal
.bibr_isalive <- function(api_url,
                          api_key = Sys.getenv("SCIVRS_API_KEY"),
                          error = TRUE) {
  withheld <- !is.null(api_key) && nzchar(api_key) && !.http_may_send_token(api_url)
  resp <- tryCatch(
    {
      req <- httr2::request(api_url) |>
        httr2::req_url_path_append("ready")

      if (!is.null(api_key) && !withheld) {
        req <- httr2::req_auth_bearer_token(req, api_key)
      }
      req |>
        httr2::req_error(is_error = \(resp) FALSE) |>
        # retry_on_failure covers a connection-level failure (timeout, DNS,
        # refused), not just an HTTP error response -- a live server can
        # still throw here on one bad connection attempt (see issue #363,
        # same failure mode confirmed for the sibling .grobid_isalive()
        # check), so retrying absorbs a one-off blip instead of treating it
        # the same as a genuinely dead server.
        .req_retry(max_tries = 3, retry_on_failure = TRUE) |>
        httr2::req_perform()
    },
    error = function(e) {
      if (error) {
        stop(
          "Connection to the BIBR server failed. ",
          "Please check your connection or the URL: ", api_url,
          " (", conditionMessage(e), ")",
          call. = FALSE
        )
      }
    }
  )

  if (is.null(resp)) return(FALSE)

  # check status
  status <- httr2::resp_status(resp)
  # A missing or wrong API key is refused with 401/403 (platform.metacheck.app
  # did so on 2026-10-14; it used to answer 200 with a non-JSON page, which
  # the content-type check below catches). Either way the server is up and the
  # key is the problem, so say that rather than "not up and running".
  if (status %in% c(401L, 403L)) {
    if (error) {
      note <- if (withheld) " (it is not sent over plain http)" else ""
      stop("The server is running, but the API key is not valid", note,
           call. = FALSE)
    } else {
      return(FALSE)
    }
  }
  if (status != 200) {
    if (error) {
      stop("The BIBR server does not appear up and running on the URL ",
           api_url, ". Status: ", status,
           call. = FALSE)
    } else {
      return(FALSE)
    }
  }

  # check for bad API key
  ct <- resp$headers$`content-type`
  if (!grepl("json", resp$headers$`content-type`)) {
    if (error) {
      stop("The server is running, but the API key is not valid",
           call. = FALSE)
    } else {
      return(FALSE)
    }
  }

  # check readiness
  body <- httr2::resp_body_json(resp)
  # The Scienceverse platform reports checks$bibr; a self-hosted bibr serve
  # reports its own checks (ocr, classifiers, redis) and no bibr entry.
  bibr_check <- body$checks$bibr
  if (!identical(body$status, "ready") ||
      (!is.null(bibr_check) && !identical(bibr_check, "ok"))) {
    if (error) {
      stop("The server is running, but BIBR is not ready", status,
           call. = FALSE)
    } else {
      return(FALSE)
    }
  }

  return(TRUE)
}


#' Submit and poll a job on the Scienceverse platform
#' @noRd
.bibr_request_scivrs <- function(file_path, api_url, api_key,
                                  include_figures, start_page, end_page,
                                  poll_interval, timeout) {
  # submit job ----
  submit_req <- httr2::request(api_url) |>
    httr2::req_url_path_append("jobs") |>
    httr2::req_auth_bearer_token(api_key)

  body <- list(
    .req = submit_req,
    file = curl::form_file(file_path),
    include_figures = tolower(as.character(include_figures))
  )
  if (!is.null(start_page)) body$start_page <- as.character(start_page)
  if (!is.null(end_page)) body$end_page <- as.character(end_page)

  submit_req <- do.call(httr2::req_body_multipart, body) |>
    httr2::req_timeout(60)

  submit_resp <- httr2::req_perform(submit_req)
  if (httr2::resp_status(submit_resp) != 200) {
    logger("convert_bibr", "submission failed")
    stop("Job submission failed (HTTP ", httr2::resp_status(submit_resp), "): ",
         httr2::resp_body_string(submit_resp),
         call. = FALSE)
  }

  job <- httr2::resp_body_json(submit_resp)
  job_id <- job$job_id

  # poll for completion ----
  status_url <- paste0(api_url, "/jobs/", job_id)
  elapsed <- 0

  pb <- pb(NA, ":job (:spin) :elapsed :what")
  on.exit(pb$terminate())
  #job <- sprintf("Job: %s [%s]", job_id, basename(file_path))
  job <- basename(file_path)
  pb$tick(0, list(what = "submitted", job = job))

  repeat {
    Sys.sleep(poll_interval)
    elapsed <- elapsed + poll_interval

    status_resp <- httr2::request(status_url) |>
      httr2::req_auth_bearer_token(api_key) |>
      httr2::req_timeout(30) |>
      httr2::req_perform()

    status <- httr2::resp_body_json(status_resp)

    msg <- status$status
    if (!is.null(status$stage)) {
      msg <- sprintf("%s (%s)", status$status, status$stage)
    }
    pb$tick(0, list(what = msg, job = job))

    if (identical(status$status, "complete")) break

    if (identical(status$status, "failed")) {
      err_msg <- status$stage %||% "unknown error"
      logger("convert_bibr", list(job_id = job_id, error = err_msg))
      stop("Job ", job_id, " failed: ", err_msg, call. = FALSE)
    }

    if (elapsed >= timeout) {
      logger("convert_bibr", list(job_id = job_id, error = "timeout"))
      stop("Job ", job_id, " timed out after ", timeout, "s ",
           "(last status: ", status$status, ")",
           call. = FALSE)
    }
  }

  # download result ----
  result_req <- httr2::request(api_url) |>
    httr2::req_url_path_append("jobs", job_id, "result") |>
    httr2::req_auth_bearer_token(api_key) |>
    httr2::req_timeout(120)

  result_resp <- httr2::req_perform(result_req)
  if (httr2::resp_status(result_resp) != 200) {
    logger("convert_bibr", "download failed")
    stop("Result download failed (HTTP ", httr2::resp_status(result_resp), ")",
         call. = FALSE)
  }

  httr2::resp_body_raw(result_resp)
}


#' The address of metacheck's API on SURF Research Cloud
#' @noRd
.surf_api_url <- function() {
  rep_if(Sys.getenv("SURF_API_URL"), "https://metacheckserve.metacheck.src.surf-hosted.nl/api", replace = "")
}

#' Check that metacheck's API on SURF Research Cloud can convert PDFs
#'
#' Its /health endpoint answers with `status` "ok", `bibr` TRUE when the
#' server's bibr is ready, and `grobid` "local" when the server has a GROBID of
#' its own. Its /convert uses that GROBID when bibr is not ready or fails
#' (`.convert_paper()` in the surf-research-cloud repository), so the server can
#' convert a PDF when either one is there.
#'
#' @param api_url the URL of the API
#' @param error whether to generate an error on failure
#'
#' @returns boolean
#' @keywords internal
.surf_isalive <- function(api_url = .surf_api_url(), error = TRUE) {
  resp <- tryCatch(
    {
      httr2::request(api_url) |>
        httr2::req_url_path_append("health") |>
        httr2::req_timeout(15) |>
        httr2::req_error(is_error = \(resp) FALSE) |>
        # absorb a one-off connection blip (see .bibr_isalive())
        .req_retry(max_tries = 3, retry_on_failure = TRUE) |>
        httr2::req_perform()
    },
    error = function(e) {
      if (error) {
        stop("Connection to the SURF API failed. ",
             "Please check your connection or the URL: ", api_url,
             " (", conditionMessage(e), ")",
             call. = FALSE)
      }
    }
  )

  if (is.null(resp)) return(FALSE)

  status <- httr2::resp_status(resp)
  body <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
  ready <- status == 200 && identical(body$status, "ok") &&
    (isTRUE(body$bibr) || identical(body$grobid, "local"))
  if (!ready && error) {
    stop("The SURF API on ", api_url, " cannot convert PDFs at the moment",
         if (status != 200) paste0(" (HTTP ", status, ")")
         else " (its bibr is not ready and it has no GROBID of its own)",
         call. = FALSE)
  }

  ready
}

#' Convert a PDF with metacheck's API on SURF Research Cloud
#'
#' One call to /convert, which answers once bibr is done (the server's proxy
#' waits up to 30 minutes). A refused or failed conversion answers with JSON
#' holding the reason in `error` (400 bad upload, 413 too large, 422 bibr
#' failed, 429 too many requests, 503 queue full).
#' @noRd
.bibr_request_surf <- function(file_path, api_url, timeout = 600) {
  if (!grepl("\\.pdf$", file_path, ignore.case = TRUE)) {
    stop("The SURF API converts only PDF files, not ", basename(file_path),
         "; use backend = \"scivrs\" or \"selfhosted\" for DOC and DOCX files.",
         call. = FALSE)
  }

  resp <- httr2::request(api_url) |>
    httr2::req_url_path_append("convert") |>
    httr2::req_body_multipart(file = curl::form_file(file_path)) |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_timeout(timeout) |>
    httr2::req_perform()

  status <- httr2::resp_status(resp)
  if (status != 200) {
    msg <- tryCatch(httr2::resp_body_json(resp)$error, error = \(e) NULL) %||%
      httr2::resp_status_desc(resp)
    logger("convert_bibr", list(file = basename(file_path), error = msg))
    stop("The SURF API could not convert ", basename(file_path),
         " (HTTP ", status, "): ", msg, call. = FALSE)
  }

  # the server saves every upload as input.pdf, so bibr reports that name;
  # put the real one back
  json <- rawToChar(httr2::resp_body_raw(resp))
  real_name <- jsonlite::toJSON(enc2utf8(basename(file_path)), auto_unbox = TRUE)
  json <- sub("\"file_name\":\"input.pdf\"", paste0("\"file_name\":", real_name),
              json, fixed = TRUE, useBytes = TRUE)
  charToRaw(json)
}


#' Helpers for bibr serve / hosted bibr-gate (backends "bibr" and "selfhosted")
#' @noRd
.bibr_env <- function(name) {
  trimws(Sys.getenv(name, ""))
}

.bibr_env_url <- function() {
  for (nm in c("BIBR_URL", "BIBR_API_URL")) {
    val <- .bibr_env(nm)
    if (nzchar(val)) return(val)
  }
  ""
}

.bibr_check_target <- function(api_url, api_key = NULL) {
  parts <- tryCatch(httr2::url_parse(api_url), error = \(e) NULL)
  scheme <- tolower(.field(parts, "scheme", ""))
  host <- .field(parts, "hostname", "")
  if (is.null(parts) || !(scheme %in% c("http", "https")) || !nzchar(host)) {
    stop(
      "The bibr server address must start with http:// or https:// and name a host ",
      "(set BIBR_URL, or pass api_url).",
      call. = FALSE
    )
  }
  if (!is.null(api_key) && nzchar(api_key) && !.http_may_send_token(api_url)) {
    stop(
      "Refusing to send the bibr API token over plain http to ", host, ". ",
      "Use an https:// address; plain http is accepted only for localhost and ",
      "loopback addresses (127.0.0.1, ::1).",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.bibr_redact <- function(text, api_key = NULL) {
  if (is.null(api_key) || !nzchar(api_key) || nchar(api_key) < 8L) return(text)
  gsub(api_key, "***", text, fixed = TRUE)
}

.bibr_clean_text <- function(text, limit = 300L, api_key = NULL) {
  s <- paste(as.character(text), collapse = " ")
  s <- .bibr_redact(s, api_key)
  s <- gsub("[[:cntrl:]]", " ", s)
  s <- trimws(gsub("[[:space:]]+", " ", s))
  if (nchar(s) <= limit) s else paste0(substr(s, 1L, max(1L, limit - 3L)), "...")
}

.bibr_json_obj <- function(resp) {
  raw_bytes <- tryCatch(httr2::resp_body_raw(resp), error = \(e) raw(0))
  if (!length(raw_bytes)) return(list())
  txt <- tryCatch(rawToChar(raw_bytes), error = \(e) "")
  if (!nzchar(txt) || !isTRUE(tryCatch(jsonlite::validate(txt), error = \(e) FALSE))) {
    return(list())
  }
  con <- rawConnection(raw_bytes, "rb")
  on.exit(close(con), add = TRUE)
  body <- tryCatch(jsonlite::fromJSON(con, simplifyVector = FALSE), error = \(e) NULL)
  if (is.list(body) && !is.null(names(body))) body else list()
}

.bibr_server_detail <- function(resp, api_key = NULL) {
  body <- .bibr_json_obj(resp)
  for (k in c("detail", "message", "error")) {
    val <- .field(body, k)
    code <- NULL
    if (is.list(val)) {
      code <- .field(val, "error_code")
      val <- .field(val, "message") %||% .field(val, "detail") %||% .field(val, "error")
    }
    if (!is.null(val) && length(val) > 0L && nzchar(trimws(paste(as.character(val), collapse = " ")))) {
      msg <- if (!is.null(code) && nzchar(as.character(code))) {
        sprintf("%s (%s)", paste(as.character(val), collapse = " "), as.character(code))
      } else {
        paste(as.character(val), collapse = " ")
      }
      return(.bibr_clean_text(msg, api_key = api_key))
    }
  }
  ""
}

.bibr_status_hints <- c(
  "400" = "The server rejected the request as malformed.",
  "401" = "The token was rejected: it is missing, mistyped, expired or revoked. Check BIBR_API_KEY (or api_key).",
  "403" = "The request was refused: the token is not allowed to use this server, or a proxy in front of it blocked the request.",
  "404" = "Not found: the job has expired or was evicted (bibr keeps jobs for an hour by default), or BIBR_URL is not the address of the bibr API.",
  "413" = "The file is larger than the server accepts (bibr's limit is 50 MiB per file).",
  "415" = "The server does not accept this kind of file (the hosted service takes PDF files only).",
  "422" = "bibr could not process this document; sending the same file again fails the same way.",
  "429" = "The server is busy, or a quota is used up.",
  "500" = "The server failed while handling the request.",
  "502" = "The server, or the service behind it, is not available.",
  "503" = "The server is not available (or its job store is); try again later.",
  "504" = "The server timed out.",
  "507" = "The server has no room to store the upload."
)

.bibr_http_error <- function(resp, doing, api_key = NULL,
                             retry_after = NA_real_, gave_up = FALSE,
                             wait_too_long = FALSE) {
  status <- as.integer(httr2::resp_status(resp))
  desc <- tryCatch(httr2::resp_status_desc(resp), error = \(e) NA_character_)
  lead <- if (!is.na(desc) && nzchar(desc)) {
    sprintf("HTTP %d %s while %s.", status, desc, doing)
  } else {
    sprintf("HTTP %d while %s.", status, doing)
  }
  parts <- lead

  if (status >= 300L && status < 400L) {
    loc <- httr2::resp_header(resp, "location") %||% ""
    target <- tryCatch(httr2::url_parse(loc), error = \(e) NULL)
    shown <- if (!is.null(target) && nzchar(.field(target, "scheme", ""))) {
      paste0(.field(target, "scheme", ""), "://", .field(target, "hostname", ""), .field(target, "path", ""))
    } else ""
    parts <- c(parts, paste0(
      "The server redirected the request",
      if (nzchar(shown)) paste0(" to ", .bibr_clean_text(shown, 120L, api_key = api_key)) else "",
      ". metacheck does not follow redirects here, so the token stays with the host you ",
      "configured: set BIBR_URL to the address it redirects to."
    ))
  } else if (status == 401L && (is.null(api_key) || !nzchar(api_key))) {
    parts <- c(parts, "No API token was sent: set BIBR_API_KEY or pass api_key.")
  } else if (as.character(status) %in% names(.bibr_status_hints)) {
    parts <- c(parts, unname(.bibr_status_hints[as.character(status)]))
  }

  if (isTRUE(gave_up) && status == 429L) {
    parts <- c(parts, if (isTRUE(wait_too_long) && !is.na(retry_after)) {
      sprintf("It asks to wait %g s, which is more than metacheck will.", retry_after)
    } else {
      "Still busy after the allowed number of retries."
    })
  }

  detail <- .bibr_server_detail(resp, api_key = api_key)
  if (nzchar(detail)) {
    parts <- c(parts, sprintf('The server said: "%s".', detail))
  }

  cls <- c(
    if (status %in% c(401L, 403L)) "metacheck_bibr_auth_error",
    "metacheck_bibr_error",
    "error",
    "condition"
  )
  structure(
    list(message = paste(parts, collapse = " "), call = NULL,
         status = status, detail = detail, retry_after = retry_after),
    class = cls
  )
}

.bibr_retry_after <- function(resp) {
  val <- trimws(httr2::resp_header(resp, "retry-after") %||% "")
  if (!nzchar(val)) return(NA_real_)
  secs <- suppressWarnings(as.numeric(val))
  if (!is.na(secs) && is.finite(secs) && secs >= 0) return(secs)
  when <- tryCatch(curl::parse_date(val), error = \(e) as.POSIXct(NA))
  if (!is.na(when)) {
    return(max(0, as.numeric(when) - as.numeric(Sys.time())))
  }
  NA_real_
}

.bibr_sleep <- function(seconds) {
  if (is.numeric(seconds) && length(seconds) == 1L && is.finite(seconds) && seconds > 0) {
    Sys.sleep(seconds)
  }
  invisible(NULL)
}

.bibr_session <- function(api_url, api_key, timeout, max_retries, max_retry_wait,
                          follow_redirects = FALSE) {
  e <- new.env(parent = emptyenv())
  e$api_url <- api_url
  e$api_key <- if (!is.null(api_key) && nzchar(api_key)) api_key else NULL
  e$timeout <- as.numeric(timeout)
  e$max_retries <- as.integer(max_retries)
  e$max_retry_wait <- as.numeric(max_retry_wait)
  e$follow_redirects <- isTRUE(follow_redirects)
  e$waited <- 0
  e$started <- proc.time()[["elapsed"]]
  e
}

.bibr_elapsed <- function(sess) {
  max(sess$waited, proc.time()[["elapsed"]] - sess$started)
}

.bibr_sess_sleep <- function(sess, seconds) {
  if (seconds > 0) .bibr_sleep(seconds)
  sess$waited <- sess$waited + max(0, seconds)
  invisible(NULL)
}

.bibr_call <- function(sess, req, doing, allow_no_response = FALSE,
                       accept = "application/json") {
  req <- httr2::req_headers(req, Accept = accept)
  if (!is.null(sess$api_key)) {
    req <- httr2::req_auth_bearer_token(req, sess$api_key)
  }
  if (!sess$follow_redirects) {
    req <- httr2::req_options(req, followlocation = FALSE)
  }
  req <- httr2::req_error(req, is_error = \(r) FALSE)

  host <- tryCatch(httr2::url_parse(req$url)$hostname, error = \(e) NULL)
  retries <- 0L
  repeat {
    rem <- .host_rate_limit_remaining(host)
    if (!is.na(rem) && rem > 0) {
      if (rem > sess$max_retry_wait || .bibr_elapsed(sess) + rem > sess$timeout) {
        stop(structure(
          list(
            message = sprintf(
              "HTTP 429 Too Many Requests while %s. The server rate-limited an earlier request and asked to wait %.0f s more, which is more than metacheck will.",
              doing, rem
            ),
            call = NULL, status = 429L, detail = "", retry_after = rem
          ),
          class = c("metacheck_bibr_error", "error", "condition")
        ))
      }
      .bibr_sess_sleep(sess, rem)
    }

    resp <- tryCatch(httr2::req_perform(req), error = \(e) e)
    if (inherits(resp, "error")) {
      if (isTRUE(allow_no_response)) return(NULL)
      stop("Failed to perform HTTP request to ", sess$api_url,
           " (", conditionMessage(resp), ")", call. = FALSE)
    }

    status <- httr2::resp_status(resp)
    if (status >= 300L && status < 400L && !sess$follow_redirects) {
      stop(.bibr_http_error(resp, doing, sess$api_key))
    }
    if (status != 429L) return(resp)

    asked <- .bibr_retry_after(resp)
    wait <- if (!is.na(asked)) asked else min(2^retries, 30)
    too_long <- wait > sess$max_retry_wait || .bibr_elapsed(sess) + wait > sess$timeout
    if (retries >= sess$max_retries || too_long) {
      stop(.bibr_http_error(resp, doing, sess$api_key, retry_after = asked,
                            gave_up = TRUE, wait_too_long = too_long))
    }
    .bibr_sess_sleep(sess, wait)
    retries <- retries + 1L
  }
}

.bibr_job_error <- function(status_obj) {
  err <- .field(status_obj, "error")
  code <- NULL
  if (is.list(err)) {
    code <- .field(err, "error_code") %||% .field(err, "kind")
    err <- .field(err, "message") %||% .field(err, "detail") %||% .field(err, "error")
  }
  txt <- if (!is.null(err) && length(err) > 0L && nzchar(trimws(paste(as.character(err), collapse = " ")))) {
    .bibr_clean_text(err)
  } else {
    "unknown error"
  }
  if (!is.null(code) && nzchar(as.character(code))) sprintf("%s (%s)", txt, as.character(code)) else txt
}

.bibr_add_serve_opts <- function(body,
                                 include_region_meta = NULL,
                                 enrich_references = NULL,
                                 ocr_mode = NULL) {
  if (!is.null(include_region_meta)) {
    body$include_region_meta <- tolower(as.character(isTRUE(include_region_meta)))
  }
  if (!is.null(enrich_references)) {
    body$enrich_references <- tolower(as.character(isTRUE(enrich_references)))
  }
  if (!is.null(ocr_mode) && nzchar(trimws(as.character(ocr_mode)[[1L]]))) {
    body$ocr_mode <- trimws(as.character(ocr_mode)[[1L]])
  }
  body
}

.bibr_cancel_job <- function(sess, api_url, job_id_enc) {
  tryCatch({
    req <- httr2::request(api_url) |>
      httr2::req_url_path_append("papers", "jobs", job_id_enc) |>
      httr2::req_method("DELETE") |>
      httr2::req_timeout(10) |>
      httr2::req_error(is_error = \(r) FALSE)
    if (!is.null(sess$api_key)) {
      req <- httr2::req_auth_bearer_token(req, sess$api_key)
    }
    if (!sess$follow_redirects) {
      req <- httr2::req_options(req, followlocation = FALSE)
    }
    httr2::req_perform(req)
    invisible(TRUE)
  }, error = \(e) invisible(FALSE))
}

#' Submit and poll a job via bibr's asynchronous job API (POST /papers/jobs)
#' @noRd
.bibr_request_bibr <- function(file_path, api_url, api_key,
                                include_figures, start_page, end_page,
                                poll_interval, timeout,
                                max_retries = 5, max_retry_wait = 120,
                                include_region_meta = NULL,
                                enrich_references = NULL,
                                ocr_mode = NULL,
                                output_format = "json") {
  sess <- .bibr_session(api_url, api_key, timeout, max_retries, max_retry_wait,
                        follow_redirects = FALSE)

  # submit job ----
  submit_req <- httr2::request(api_url) |>
    httr2::req_url_path_append("papers", "jobs")
  body <- list(
    .req = submit_req,
    file = curl::form_file(file_path),
    include_figures = tolower(as.character(include_figures))
  )
  if (!is.null(start_page)) body$start_page <- as.character(start_page)
  if (!is.null(end_page)) body$end_page <- as.character(end_page)
  body <- .bibr_add_serve_opts(body, include_region_meta, enrich_references, ocr_mode)
  submit_req <- do.call(httr2::req_body_multipart, body) |>
    httr2::req_timeout(60)

  submit_resp <- .bibr_call(sess, submit_req, "submitting the job")
  submit_status <- httr2::resp_status(submit_resp)
  if (submit_status >= 400L) {
    stop(.bibr_http_error(submit_resp, "submitting the job", sess$api_key))
  }
  job_obj <- .bibr_json_obj(submit_resp)
  job_id <- .field(job_obj, "job_id")
  if (!(submit_status %in% c(200L, 202L)) ||
      is.null(job_id) || length(job_id) != 1L || !nzchar(as.character(job_id))) {
    logger("convert_bibr", "submission failed")
    body_txt <- tryCatch(httr2::resp_body_string(submit_resp), error = \(e) "")
    stop("Job submission failed (HTTP ", submit_status, "): ",
         .bibr_clean_text(body_txt, 200L, api_key = sess$api_key), call. = FALSE)
  }
  job_id <- as.character(job_id)
  shown <- .bibr_clean_text(job_id, 60L)
  job_id_enc <- utils::URLencode(job_id, reserved = TRUE)

  # poll for completion (never follow server-supplied status_url) ----
  doing <- paste0("checking job ", shown)
  fetching <- paste0("fetching the result of job ", shown)
  max_poll_failures <- 5L
  failures <- 0L
  delay <- poll_interval
  state <- NULL

  pb <- pb(NA, ":job (:spin) :elapsed :what")
  on.exit(pb$terminate(), add = TRUE)
  pb_name <- basename(file_path)
  pb$tick(0, list(what = "submitted", job = pb_name))

  is_unavail <- function(r) is.null(r) || httr2::resp_status(r) %in% c(502L, 503L, 504L)
  outage <- function(r, what) {
    failures <<- failures + 1L
    if (failures > max_poll_failures) {
      if (is.null(r)) {
        stop("Failed to perform HTTP request to ", sess$api_url, call. = FALSE)
      }
      stop(.bibr_http_error(r, what, sess$api_key))
    }
  }

  repeat {
    poll_req <- httr2::request(api_url) |>
      httr2::req_url_path_append("papers", "jobs", job_id_enc) |>
      httr2::req_timeout(30)
    resp <- .bibr_call(sess, poll_req, doing, allow_no_response = TRUE)

    if (is_unavail(resp)) {
      outage(resp, doing)
    } else if (httr2::resp_status(resp) >= 400L) {
      stop(.bibr_http_error(resp, doing, sess$api_key))
    } else {
      status_obj <- .bibr_json_obj(resp)
      state <- .field(status_obj, "status")
      if (is.character(state) && length(state) == 1L && nzchar(state)) {
        pb$tick(0, list(what = state, job = pb_name))
      }
      if (identical(state, "failed")) {
        err_msg <- .bibr_job_error(status_obj)
        logger("convert_bibr", list(job_id = shown, error = err_msg))
        stop("Job ", shown, " failed: ", err_msg, call. = FALSE)
      }
      if (identical(state, "succeeded")) {
        res_req <- httr2::request(api_url) |>
          httr2::req_url_path_append("papers", "jobs", job_id_enc, "result") |>
          httr2::req_timeout(300)
        res_accept <- if (identical(output_format, "bibr")) {
          paste0(.bibr_archive_mimetype, ", application/json;q=0.9")
        } else {
          "application/json"
        }
        rresp <- .bibr_call(sess, res_req, fetching, allow_no_response = TRUE,
                            accept = res_accept)
        if (!is.null(rresp) && httr2::resp_status(rresp) == 200L) {
          raw_body <- httr2::resp_body_raw(rresp)
          if (identical(output_format, "bibr")) {
            if (is_bibr_archive(raw_body) || length(.bibr_json_obj(rresp))) {
              return(raw_body)
            }
            stop(
              "The bibr server answered the .bibr result request with neither a .bibr archive ",
              "nor a paper JSON object. Is BIBR_URL the address of the bibr API?",
              call. = FALSE
            )
          }
          if (!length(.bibr_json_obj(rresp))) {
            stop(
              "The bibr server answered the result request with something that is not a paper ",
              "(a JSON object was expected). Is BIBR_URL the address of the bibr API?",
              call. = FALSE
            )
          }
          return(raw_body)
        }
        if (is_unavail(rresp)) {
          outage(rresp, fetching)
        } else if (httr2::resp_status(rresp) != 409L) {
          stop(.bibr_http_error(rresp, fetching, sess$api_key))
        } else {
          failures <- 0L
        }
      } else {
        failures <- 0L
      }
    }

    if (.bibr_elapsed(sess) >= sess$timeout) {
      .bibr_cancel_job(sess, api_url, job_id_enc)
      logger("convert_bibr", list(job_id = shown, error = "timeout"))
      stop(
        "Job ", shown, " timed out after ", sess$timeout, "s ",
        "(last status: ", if (!is.null(state)) as.character(state) else "", "); ",
        "cancellation was requested on the server",
        call. = FALSE
      )
    }

    .bibr_sess_sleep(sess, min(delay, max(sess$timeout - .bibr_elapsed(sess), 0)))
    delay <- min(delay * 1.5, max(poll_interval, 10))
  }
}


#' Send a direct request to a self-hosted bibr instance
#' @noRd
.bibr_request_selfhosted <- function(file_path, api_url,
                                      include_figures, start_page, end_page,
                                      api_key = NULL, timeout = 300,
                                      max_retries = 5, max_retry_wait = 120,
                                      include_region_meta = NULL,
                                      enrich_references = NULL,
                                      ocr_mode = NULL,
                                      output_format = "json") {
  sess <- .bibr_session(api_url, api_key, timeout, max_retries, max_retry_wait,
                        follow_redirects = is.null(api_key) || !nzchar(api_key))
  req <- httr2::request(api_url) |>
    httr2::req_url_path_append("papers", "extract")
  req_accept <- if (identical(output_format, "bibr")) {
    paste0(.bibr_archive_mimetype, ", application/json;q=0.9")
  } else {
    "application/json"
  }

  body <- list(
    .req = req,
    file = curl::form_file(file_path),
    include_figures = tolower(as.character(include_figures))
  )
  if (!is.null(start_page)) body$start_page <- as.character(start_page)
  if (!is.null(end_page)) body$end_page <- as.character(end_page)
  body <- .bibr_add_serve_opts(body, include_region_meta, enrich_references, ocr_mode)

  req <- do.call(httr2::req_body_multipart, body) |>
    httr2::req_timeout(timeout)

  resp <- .bibr_call(sess, req, "extracting the paper", accept = req_accept)

  if (httr2::resp_status(resp) != 200L) {
    code <- httr2::resp_status(resp)
    if (code >= 400L) {
      stop(.bibr_http_error(resp, "extracting the paper", sess$api_key))
    }
    msg <- httr2::resp_status_desc(resp)
    stop("Bibr request failed with status code: ", code, "\n", msg,
         call. = FALSE)
  }

  raw_body <- httr2::resp_body_raw(resp)
  if (identical(output_format, "bibr") &&
      !is_bibr_archive(raw_body) && !length(.bibr_json_obj(resp))) {
    stop(
      "The bibr server answered the .bibr extract request with neither a .bibr archive ",
      "nor a paper JSON object.",
      call. = FALSE
    )
  }
  raw_body
}


.bibr_output_filename <- function(file_path, output_format = "json") {
  bn <- basename(file_path)
  if (identical(output_format, "bibr")) {
    stem <- sub("(?<=.)\\.[^.]+$", "", bn, perl = TRUE)
    return(paste0(stem, ".bibr"))
  }
  gsub("\\..{1,4}$", "\\.json", x = bn)
}


#' Save raw bibr result to a JSON or .bibr archive file
#' @noRd
.bibr_save_result <- function(contents, file_path, save_path, output_format = "json") {
  dir.create(save_path, showWarnings = FALSE, recursive = TRUE)
  if (identical(output_format, "bibr")) {
    out_name <- .bibr_output_filename(file_path, "bibr")
    out_path <- file.path(save_path, out_name)
    if (is_bibr_archive(contents)) {
      tmp <- tempfile(pattern = ".bibr-", tmpdir = save_path, fileext = ".tmp")
      published <- FALSE
      on.exit(if (!published && file.exists(tmp)) unlink(tmp), add = TRUE)
      writeBin(contents, tmp)
      insp <- inspect_bibr_archive(tmp)
      if (!identical(insp$papers, 1L)) {
        stop("Expected a single-paper .bibr archive, got ", insp$papers, " papers", call. = FALSE)
      }
      read_bibr_archive(tmp, verify = TRUE, raw = TRUE)
      if (!file.rename(tmp, out_path)) {
        stop("Failed to publish verified .bibr archive to ", out_path, call. = FALSE)
      }
      published <- TRUE
      return(out_path)
    }
    txt <- rawToChar(contents)
    Encoding(txt) <- "UTF-8"
    obj <- .bibr_parse_json_strict(txt, label = basename(file_path), preserve_bigints = TRUE)
    if (!is.list(obj) ||
        !is.character(obj$schema_version) || length(obj$schema_version) != 1L ||
        is.na(obj$schema_version) || !grepl("^(12|13)\\.", obj$schema_version) ||
        !is.character(obj$paper_id) || length(obj$paper_id) != 1L ||
        is.na(obj$paper_id) || !nzchar(obj$paper_id)) {
      stop(
        "Cannot save as .bibr archive: server did not return a .bibr archive or a ",
        "bibr 12.x/13.x JSON export.",
        call. = FALSE
      )
    }
    write_bibr_archive(obj, out_path)
    return(out_path)
  }
  json_path <- file.path(save_path, .bibr_output_filename(file_path, "json"))
  writeBin(contents, json_path)
  json_path
}
