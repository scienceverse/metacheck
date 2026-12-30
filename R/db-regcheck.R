# RegCheck API client
#
# RegCheck (https://github.com/JamieCummins/regcheck) compares a study
# registration with the corresponding published paper using an LLM, one
# comparison per "dimension" (e.g. sample size, hypotheses, exclusion
# criteria). Its code is bundled in inst/regcheck/ (copied by
# data-raw/regcheck.R), with a small server that uses Ollama, so comparisons
# can run without any data leaving your machine. The bundled server has the
# same addresses as the public one: /api/v1/compare, /status and /reports.

# default server locations per client
.regcheck_hosted_url <- "https://preregpt-8584b32c9141.herokuapp.com"
.regcheck_local_url <- "http://localhost:8000"

#' RegCheck server URL for a client
#'
#' Returns the base URL to use for a given RegCheck client. An explicit
#' `base_url` always wins, then the `REGCHECK_BASE_URL` environment variable,
#' then a client-specific default: the bundled local RegCheck server
#' (`http://localhost:8000`) for `"ollama"`, and the hosted RegCheck app for
#' the other clients (`"openai"`, `"claude"`, `"deepseek"`, `"qwen"`).
#'
#' @param client the LLM client RegCheck should use
#' @param base_url an explicit base URL, or NULL to use defaults
#'
#' @returns the base URL with any trailing slash removed
#' @export
#' @keywords internal
#' @examples
#' regcheck_base_url()
#' regcheck_base_url(base_url = "http://localhost:11434/")
regcheck_base_url <- function(client = "ollama", base_url = NULL) {
  url <- base_url %||% ""
  if (!nzchar(url)) url <- Sys.getenv("REGCHECK_BASE_URL")
  if (!nzchar(url)) {
    url <- if (identical(client, "ollama")) {
      .regcheck_local_url
    } else {
      .regcheck_hosted_url
    }
  }
  sub("/+$", "", url)
}

#' Compare a Preregistration with a Paper via RegCheck
#'
#' Sends the full text of a paper and the text of its (pre)registration to a
#' [RegCheck](https://github.com/JamieCummins/regcheck) server, which uses an
#' LLM to compare them dimension by dimension (e.g., sample size, hypotheses,
#' exclusion criteria) and judge for each dimension whether the paper deviates
#' from the registration.
#'
#' @details
#' By default this uses the RegCheck server bundled in metacheck, running on
#' your own computer with Ollama (`client = "ollama"`, `http://localhost:8000`;
#' see [regcheck_start_local()]), so the text only goes to the Ollama server
#' you use. Set `client` to `"openai"`, `"claude"`, `"deepseek"` or `"qwen"`
#' to use the public RegCheck server instead; note that this sends the full
#' paper and registration text to that server and to the provider of the model,
#' and always also to OpenAI, whose embedding model finds the passages.
#' The report is then kept in your RegCheck account, visible only to you; the
#' message at the start gives its address, where you can also delete it.
#'
#' The public server requires an API key. Sign in at RegCheck, create a key on
#' your profile page (it starts with `rc_live_`), and set it in your
#' `.Renviron` (use `usethis::edit_r_environ()`) as:
#'
#' `REGCHECK_API_TOKEN="your_token"`
#'
#' The server on your own computer needs no key.
#'
#' A comparison makes at least one LLM call per dimension and can take several
#' minutes. The function polls the server until the comparison completes.
#'
#' @param paper_text the full text of the paper (single string); headings on a
#'   line of their own help RegCheck to find the right passages
#' @param prereg_text the text of the preregistration (single string); provide
#'   exactly one of `prereg_text` or `registration_id`
#' @param registration_id the ID of a clinical trial registration (such as an
#'   NCT number) to compare against, as an alternative to `prereg_text`
#' @param client the LLM client the RegCheck server should use: "ollama"
#'   (your own computer), "openai", "claude", "deepseek", or "qwen"
#' @param base_url the base URL of the RegCheck server; defaults to
#'   `http://localhost:8000` for ollama and the public RegCheck server otherwise
#'   (can also be set with the `REGCHECK_BASE_URL` environment variable)
#' @param api_token the RegCheck API token
#' @param dimensions optional data frame with columns `dimension` and
#'   `definition`, used instead of `dimension_set`
#' @param dimension_set the RegCheck set of dimensions to compare:
#'   "psychology", "clinical", "economics", "preclinical", or
#'   "political_science". Defaults to "clinical" with a `registration_id` and
#'   to "psychology" otherwise
#' @param reasoning_effort reasoning effort for OpenAI models ("low",
#'   "medium", "high"); ignored by other clients
#' @param poll_interval seconds between polls of the task status
#' @param timeout maximum seconds to wait for the comparison to complete
#'
#' @returns a data frame with one row per compared dimension, with columns
#'   `dimension`, `deviation_judgement` ("yes", "no", or "missing"; another
#'   value or an empty one means that the model gave no usable judgement),
#'   `paper_summary`, `prereg_summary`, `deviation_information`,
#'   `paper_quotes`, and `prereg_quotes`. The raw server result is attached
#'   as the "regcheck_result" attribute.
#' @export
#'
#' @examples
#' \dontrun{
#' paper <- demopaper()
#' paper_text <- paste(paper$text$text, collapse = " ")
#' prereg_text <- "We will collect 100 participants..."
#' rc <- regcheck_compare(paper_text, prereg_text)
#' }
regcheck_compare <- function(paper_text,
                             prereg_text = NULL,
                             registration_id = NULL,
                             client = c("ollama", "openai", "claude", "deepseek", "qwen"),
                             base_url = NULL,
                             api_token = NULL,
                             dimensions = NULL,
                             dimension_set = NULL,
                             reasoning_effort = "medium",
                             poll_interval = 5,
                             timeout = 3600) {
  client <- tryCatch(
    match.arg(client),
    error = function(e) {
      stop(
        "Unknown RegCheck client '", client, "'. ",
        "Use one of: \"ollama\" (your own computer), \"openai\", \"claude\", \"deepseek\", or \"qwen\".\n",
        if (identical(client, "groq")) "RegCheck no longer offers \"groq\"; its open model is now \"qwen\".\n",
        "See http://www.scienceverse.org/metacheck_book/ for setup instructions.",
        call. = FALSE
      )
    }
  )

  api_token <- .regcheck_token(client, api_token)

  if (!is.character(paper_text) || length(paper_text) != 1 ||
      !nzchar(trimws(paper_text))) {
    stop("paper_text must be a single non-empty string", call. = FALSE)
  }
  has_prereg <- !is.null(prereg_text) && nzchar(trimws(prereg_text))
  has_reg_id <- !is.null(registration_id) && nzchar(trimws(registration_id))
  if (has_prereg == has_reg_id) {
    stop("Provide exactly one of prereg_text or registration_id",
         call. = FALSE)
  }
  if (!is.null(dimensions) && !all(c("dimension", "definition") %in% names(dimensions))) {
    stop("dimensions must have the columns dimension and definition", call. = FALSE)
  }

  url <- regcheck_base_url(client, base_url)

  # submit the comparison ----
  created <- .regcheck_submit(
    url, api_token,
    paper_text = paper_text,
    prereg_text = if (has_prereg) prereg_text else NULL,
    registration_id = if (has_reg_id) registration_id else NULL,
    client = client,
    dimensions = dimensions,
    dimension_set = dimension_set %||% if (has_reg_id) "clinical" else "psychology",
    reasoning_effort = reasoning_effort
  )

  message("RegCheck task ", created$task_id, " queued on ", url,
          if (!is.null(created$view_url)) paste0("\nReport: ", created$view_url))

  # poll until done ----
  result <- .regcheck_poll(
    url, api_token, created$task_id,
    poll_interval = poll_interval, timeout = timeout
  )

  tidy <- regcheck_tidy(result)
  attr(tidy, "regcheck_result") <- result
  tidy
}

# The token to send. REGCHECK_API_TOKEN usually holds the key of the public
# server (rc_live_...), which must not go to a local server: that has a fixed
# token of its own, and refused the key.
.regcheck_token <- function(client, api_token = NULL) {
  if (!is.null(api_token) && nzchar(api_token)) return(api_token)
  api_token <- Sys.getenv("REGCHECK_API_TOKEN")
  if (identical(client, "ollama")) {
    if (!nzchar(api_token) || startsWith(api_token, "rc_live_")) {
      api_token <- .regcheck_default_token
    }
  } else if (!nzchar(api_token)) {
    stop(
      "RegCheck requires an API token for the '", client, "' client.\n",
      "Set REGCHECK_API_TOKEN in your .Renviron:\n",
      "  usethis::edit_r_environ()  # add: REGCHECK_API_TOKEN=\"your_token\"\n",
      "See http://www.scienceverse.org/metacheck_book/ for details.",
      call. = FALSE
    )
  }
  api_token
}

# The explanation in RegCheck's answer to a refused request, for the error.
.regcheck_error_body <- function(resp) {
  detail <- tryCatch(httr2::resp_body_json(resp)$detail, error = function(e) NULL)
  if (is.null(detail)) return(NULL)
  if (is.character(detail)) detail else as.character(jsonlite::toJSON(detail, auto_unbox = TRUE))
}

#' Submit a RegCheck comparison
#'
#' Sends the texts as .txt files to `POST /api/v1/compare`, the address of the
#' public RegCheck server and of the server bundled in metacheck.
#'
#' @param url base URL (no trailing slash)
#' @param api_token the RegCheck API token
#' @param paper_text,prereg_text,registration_id,client,dimensions,dimension_set,reasoning_effort
#'   see [regcheck_compare()]
#'
#' @returns the parsed creation response (list with task_id, status_url)
#' @keywords internal
.regcheck_submit <- function(url, api_token, paper_text,
                             prereg_text = NULL, registration_id = NULL,
                             client = "ollama", dimensions = NULL,
                             dimension_set = "psychology",
                             reasoning_effort = "medium") {
  dir <- tempfile("regcheck_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  txt_file <- function(text, name) {
    path <- file.path(dir, name)
    writeLines(enc2utf8(text), path, useBytes = TRUE)
    curl::form_file(path, type = "text/plain", name = name)
  }

  fields <- list(
    paper = txt_file(paper_text, "paper.txt"),
    client = client,
    reasoning_effort = reasoning_effort,
    append_previous_output = "yes",
    multiple_experiments = "no",
    visibility = "private"
  )
  if (!is.null(prereg_text)) {
    fields$preregistration <- txt_file(prereg_text, "preregistration.txt")
  }
  if (!is.null(registration_id)) {
    fields$clinical_registration <- "yes"
    fields$registration_id <- registration_id
  }
  # RegCheck takes a set of its own or a list of dimensions, not both
  if (is.null(dimensions)) {
    fields$dimension_set <- dimension_set
  } else {
    fields$dimensions_data <- as.character(
      jsonlite::toJSON(dimensions[, c("dimension", "definition")], auto_unbox = TRUE)
    )
  }

  req <- httr2::request(paste0(url, "/api/v1/compare")) |>
    httr2::req_headers_redacted(Authorization = paste("Bearer", api_token)) |>
    httr2::req_body_multipart(!!!fields) |>
    # the public server accepts 10 comparisons per minute; a refused request
    # (429, or 503 when it is busy) has not started one
    .req_retry(max_tries = 4, backoff = \(i) 20) |>
    httr2::req_error(body = .regcheck_error_body)

  resp <- tryCatch(
    httr2::req_perform(req),
    httr2_http_401 = function(e) {
      if (identical(client, "ollama")) {
        stop("The local RegCheck server rejected the API token.\n",
             "This should not happen with regcheck_start_local() -- ",
             "try stopping and restarting the server with regcheck_start_local().",
             call. = FALSE)
      }
      stop(
        "The RegCheck server rejected your API token (401 Unauthorized).\n",
        "Check that REGCHECK_API_TOKEN in your .Renviron is a current key ",
        "(rc_live_...) from your RegCheck profile page.\n",
        "See http://www.scienceverse.org/metacheck_book/ for details.",
        call. = FALSE
      )
    },
    httr2_http_404 = function(e) {
      stop("The server at ", url, " does not have the address /api/v1/compare. ",
           if (identical(client, "ollama")) {
             "Stop it and start the current version with regcheck_start_local()."
           } else {
             "RegCheck may have changed; look for a newer version of metacheck."
           }, call. = FALSE)
    },
    httr2_failure = function(e) {
      if (identical(client, "ollama")) {
        stop("Could not connect to the local RegCheck server at ", url, ".\n",
             "Start it first with regcheck_start_local(), then try again.\n",
             "See http://www.scienceverse.org/metacheck_book/ for setup instructions.",
             call. = FALSE)
      }
      stop(conditionMessage(e), call. = FALSE)
    }
  )

  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

#' Poll a RegCheck task until it completes
#'
#' @param url base URL (no trailing slash)
#' @param api_token the RegCheck API token
#' @param task_id the task to poll
#' @param poll_interval seconds between polls
#' @param timeout maximum seconds to wait
#'
#' @returns the task result (list with an `items` element)
#' @keywords internal
.regcheck_poll <- function(url, api_token, task_id,
                           poll_interval = 5, timeout = 3600) {
  get_json <- function(what) {
    .mc_request(paste0(url, "/api/v1/", what, "/", task_id)) |>
      httr2::req_headers_redacted(Authorization = paste("Bearer", api_token)) |>
      .req_retry(max_tries = 4) |>
      httr2::req_error(body = .regcheck_error_body) |>
      httr2::req_perform() |>
      httr2::resp_body_json(simplifyVector = FALSE)
  }
  deadline <- Sys.time() + timeout

  repeat {
    Sys.sleep(poll_interval)

    status <- get_json("status")
    state <- tolower(status$state %||% "unknown")

    if (state == "success") {
      message("RegCheck comparison complete.")
      return(get_json("reports")$result)
    }
    if (state == "failure") {
      stop("RegCheck comparison failed: ",
           status$status %||% "unknown error", call. = FALSE)
    }
    if (Sys.time() > deadline) {
      stop("Timed out waiting for RegCheck task ", task_id, call. = FALSE)
    }

    message("RegCheck running (",
            status$processed_dimensions %||% 0, "/",
            status$total_dimensions %||% 0, " dimensions)")
  }
}

#' Tidy a RegCheck result
#'
#' Converts the raw result of a RegCheck comparison (a list with an `items`
#' element, one item per compared dimension) into a data frame.
#'
#' @param result a raw RegCheck result list, as returned by the RegCheck API
#'
#' @returns a data frame with one row per dimension and columns `dimension`,
#'   `deviation_judgement`, `paper_summary`, `prereg_summary`,
#'   `deviation_information`, `paper_quotes`, and `prereg_quotes`
#' @export
#' @keywords internal
#' @examples
#' result <- list(items = list(list(dimension = "Sample size",
#'   deviation_judgement = "No deviation",
#'   paper_content_summary = "131 students took part.",
#'   registration_content_summary = "At least 100 students.")))
#' regcheck_tidy(result)[, c("dimension", "deviation_judgement")]
regcheck_tidy <- function(result) {
  items <- result$items %||% list()

  rows <- lapply(items, \(item) {
    data.frame(
      dimension = item$dimension %||% NA_character_,
      deviation_judgement = item$deviation_judgement %||% NA_character_,
      paper_summary = item$paper_content_summary %||% NA_character_,
      prereg_summary = item$registration_content_summary %||% NA_character_,
      deviation_information = item$deviation_information %||% NA_character_,
      paper_quotes = item$paper_content_quotes %||% NA_character_,
      prereg_quotes = item$registration_content_quotes %||% NA_character_
    )
  })

  if (length(rows) == 0) {
    return(data.frame(
      dimension = character(0),
      deviation_judgement = character(0),
      paper_summary = character(0),
      prereg_summary = character(0),
      deviation_information = character(0),
      paper_quotes = character(0),
      prereg_quotes = character(0)
    ))
  }

  do.call(rbind, rows)
}
