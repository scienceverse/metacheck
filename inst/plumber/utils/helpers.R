# helpers.R
# Helper functions for plumber API

# Only the server operator can enable a model. A server address alone
# may be set for other tools and does not opt uploaded papers into LLM use.
configure_llm <- function() {
  model <- trimws(Sys.getenv("METACHECK_LLM_MODEL"))
  local_model <- grepl("^(ollama|lmstudio|vllm)/[^[:space:]]+$", model)
  if (!local_model && !nzchar(Sys.getenv("GEMINI_API_KEY"))) return(FALSE)

  if (startsWith(model, "vllm/")) {
    base <- trimws(Sys.getenv("VLLM_BASE_URL"))
    if (nzchar(base)) {
      options(metacheck.llm.vllm.base_url = base)
    } else if (!nzchar(getOption("metacheck.llm.vllm.base_url", ""))) {
      stop("Set VLLM_BASE_URL to the vLLM endpoint including /v1.")
    }
  }
  # The library limit of 30 can be too low for a whole paper.
  limit <- Sys.getenv("METACHECK_LLM_MAX_CALLS")
  metacheck::llm_max_calls(if (nzchar(limit)) as.integer(limit) else 200L)
  metacheck::llm_model(if (nzchar(model)) model else "google_gemini/gemini-3.1-flash-lite-preview")
  metacheck::llm_use(TRUE)
}

# Classes the JSON serializer (jsonlite, via plain_json_serializer())
# knows how to encode. Anything else must be stripped before it reaches the
# response or serialization aborts the whole request.
.JSON_SAFE_CLASSES <- c(
  "logical", "integer", "numeric", "double", "character",
  "factor", "Date", "POSIXct", "POSIXt", "data.frame", "list", "AsIs"
)

#' Make a value safe for plain JSON serialization (D79)
#'
#' Module outputs can embed values carrying S3 classes jsonlite has no `asJSON`
#' method for — notably `ellmer_output`, attached by ellmer's structured LLM
#' extraction to columns inside a module's `table`/`summary_table`. metacheck
#' keeps these classes for R-side display (DT/`report_table`), but serializing
#' them aborts the request with "No method asJSON S3 class: ellmer_output".
#'
#' This walks the structure, drops any class outside `.JSON_SAFE_CLASSES` down
#' to its underlying type, and turns non-finite numeric values (`NaN`, `Inf`,
#' `-Inf`) into `NA_real_` so `plain_json()` writes them as JSON `null` rather
#' than strings (D79). Base types, `AsIs` arrays, factors, dates, and data
#' frames pass through cleanly.
#'
#' @param x Any value destined for a JSON response
#' @return The same value with unserializable S3 classes and non-finite numbers sanitized
json_safe <- function(x) {
  if (is.data.frame(x)) {
    x[] <- lapply(x, function(col) {
      if (is.list(col) && !is.data.frame(col)) {
        # Preserve list-columns (e.g. `keywords`) as JSON arrays regardless of
        # element length (0, 1, or >1) while still sanitizing nested classes (D79).
        I(lapply(unclass(col), function(el) {
          el <- json_safe(el)
          if (is.null(el)) NULL
          else if (is.atomic(el) && !is.list(el)) json_array(el)
          else el
        }))
      } else {
        json_safe(col)
      }
    })
    return(x)
  }
  was_asis <- inherits(x, "AsIs")
  if (length(setdiff(class(x), .JSON_SAFE_CLASSES))) {
    x <- unclass(x)
    if (!is.null(attr(x, "class"))) x <- as.character(x)
  }
  if (is.double(x) && !inherits(x, c("Date", "POSIXt"))) {
    bad <- is.nan(x) | is.infinite(x)
    if (any(bad)) x[bad] <- NA_real_
  }
  if (is.list(x)) {
    x <- lapply(x, json_safe)
  } else if (was_asis) {
    x <- I(x)
  }
  x
}

#' Keep a vector serialized as a JSON array even when length 1 (D79)
#'
#' @param x Vector or list that must always appear as a JSON array
#' @return `list()` when empty/NULL, or `I(x)` so `auto_unbox = TRUE` does not unbox scalars
json_array <- function(x) {
  if (is.null(x) || length(x) == 0L) return(list())
  if (is.list(x)) return(unname(x))
  I(unname(x))
}

#' Represent an absent paper table as an empty JSON array `[]` (D79)
#'
#' @param x A data frame (or NULL when a paper lacks that table)
#' @return `list()` when `NULL`, otherwise `x` unchanged
table_or_empty <- function(x) {
  if (is.null(x)) list() else x
}

#' Encode a value as plain, unboxed, full-precision JSON (D79)
#'
#' Scalars are unboxed, numbers keep full precision (`digits = NA`), missing
#' and non-finite numeric values (`NA`, `NaN`, `Inf`, `-Inf`) serialize as
#' `null` while retaining every column in data-frame rows, and `NULL`
#' serializes as `null` rather than `{}`.
#'
#' @param x Value to serialize
#' @return JSON string (`json` class from `jsonlite::toJSON()`)
plain_json <- function(x) {
  jsonlite::toJSON(
    json_safe(x),
    auto_unbox = TRUE,
    digits = NA,
    na = "null",
    null = "null",
    dataframe = "rows"
  )
}

#' Plumber serializer emitting plain JSON (D79)
#'
#' @return A plumber serializer function writing `application/json` via `plain_json()`
plain_json_serializer <- function() {
  plumber::serializer_content_type("application/json", function(val) {
    plain_json(val)
  })
}

#' Parse a multipart/form-data request body
#'
#' Reads the upload with `webutils::parse_http()`, the parser plumber itself
#' uses, rather than `mime::parse_multipart()` (#498). mime only recognises a
#' part whose `Content-Disposition` header comes first, but .NET's
#' `MultipartFormDataContent` (PowerShell, C#) writes `Content-Type` first, so
#' every upload from those clients was rejected with "No file uploaded", and
#' their text fields (`modules`, `fields`, ...) were lost too. Both orders are
#' valid (RFC 7578 does not fix the order of a part's headers).
#'
#' Returns the shape the endpoints already use: a text field as a character
#' string, and an uploaded file as `list(name, size, type, datapath)`, its
#' bytes written to a tempfile that the caller removes (see
#' `with_uploaded_paper()`). Several files under one field name become a list
#' of such lists, which `validate_file_upload()` rejects.
#'
#' @param req plumber request object
#' @return named list of form fields (empty when the body is not multipart)
parse_upload <- function(req) {
  ctype <- req$CONTENT_TYPE %||% req$HTTP_CONTENT_TYPE
  if (is.null(ctype) || !grepl("^multipart/form-data", ctype, ignore.case = TRUE))
    return(list())
  body <- req$bodyRaw
  if ((is.null(body) || length(body) == 0) && !is.null(req$rook.input)) {
    req$rook.input$rewind()
    body <- req$rook.input$read()
  }
  if (is.null(body) || length(body) == 0) return(list())
  parts <- tryCatch(webutils::parse_http(body, ctype), error = function(e) list())

  out <- list()
  for (i in seq_along(parts)) {
    nm <- names(parts)[[i]]
    p <- parts[[i]]
    if (is.null(nm) || !nzchar(nm)) next
    if (!is.null(p$filename)) {
      ext <- tools::file_ext(p$filename)
      path <- tempfile(fileext = if (nzchar(ext)) paste0(".", ext) else "")
      writeBin(p$value, path)
      f <- list(name = p$filename, size = length(p$value),
                type = p$content_type %||% NA_character_, datapath = path)
      out[[nm]] <- if (is.null(out[[nm]])) f
                   else if (!is.null(out[[nm]]$datapath)) list(out[[nm]], f)
                   else c(out[[nm]], list(f))
    } else {
      v <- rawToChar(p$value)
      Encoding(v) <- "UTF-8"
      out[[nm]] <- v
    }
  }
  out
}

#' Extract uploaded file path from multipart form data
#'
#' @param mp Parsed multipart form data
#' @return Character vector of file path(s), or NULL if no file uploaded
extract_uploaded_file <- function(mp) {
  if (is.null(mp$file)) {
    return(NULL)
  }

  # Handle single file upload
  if (is.list(mp$file) && !is.null(mp$file$datapath)) {
    return(mp$file$datapath)
  }

  # Handle multiple files with same field name (should be rejected)
  if (is.list(mp$file) && length(mp$file) > 0) {
    return(sapply(mp$file, function(f) f$datapath))
  }

  NULL
}

#' Create an error response
#'
#' @param res Plumber response object
#' @param status HTTP status code
#' @param message Error message
#' @return List with error message
error_response <- function(res, status, message) {
  res$status <- status
  res$serializer <- plain_json_serializer()
  list(error = message)
}


#' Parse a multipart string parameter into a logical
#'
#' Multipart form fields arrive as strings; this accepts the usual truthy/falsy
#' spellings ("true"/"false"/"1"/"0"/"yes"/"no", any case) and returns
#' `default` when the value is absent or unrecognised. (Base `as.logical()`
#' returns NA for "0"/"1"/"yes"/"no", which is why we don't lean on it here.)
#'
#' @param x the raw parameter value (character or NULL)
#' @param default logical to return when `x` is missing or unparseable
#' @return a single logical
parse_bool <- function(x, default = TRUE) {
  if (is.null(x) || length(x) == 0 || !nzchar(x[1])) return(default)
  v <- tolower(trimws(as.character(x)[1]))
  if (v %in% c("true", "t", "1", "yes", "y")) return(TRUE)
  if (v %in% c("false", "f", "0", "no", "n")) return(FALSE)
  default
}


#' Extract named info fields from a paper object
#'
#' Replacement for the removed package-level `info_table()`. Uses
#' `paper_table(paper, "info")` to get all info fields, then subsets to the
#' requested `fields`, tolerating any that are absent in the data.
#'
#' @param paper a paper object (scivrs_paper)
#' @param fields character vector of field names to return
#' @return a one-row tibble with paper_id plus the requested fields (NA for
#'   missing fields)
info_fields <- function(paper, fields) {
  tbl <- paper_table(paper, "info")

  # Add any requested columns that are absent in the table (e.g. "submission",
  # "received", "accepted" are not present in every bibr output)
  missing_cols <- setdiff(fields, names(tbl))
  for (col in missing_cols) {
    tbl[[col]] <- NA_character_
  }

  # Always prepend paper_id; then keep only requested fields
  keep <- intersect(c("paper_id", fields), names(tbl))
  tbl[, keep, drop = FALSE]
}


#' Read a paper from a bibr JSON file
#'
#' @param file_path Path to bibr JSON file
#' @param request_id Request ID for logging
#' @return List with success status and either paper object or error message
read_paper <- function(file_path, request_id) {
  logger::log_info("Reading paper: {request_id}")

  # .read_bibr directly, NOT read(): read() swallows per-file errors into
  # NULL, after which paperlist() throws a misleading error and print()s the
  # parsed structure into the logs. The internal reader surfaces the real
  # parse error so error_response() can return it to the client.
  result <- tryCatch(
    {
      logger::log_info("Reading bibr JSON file")
      metacheck:::.read_bibr(file_path)
    },
    error = function(e) {
      logger::log_error("Error reading paper: {conditionMessage(e)}")
      e
    }
  )

  if (inherits(result, "error")) {
    return(list(success = FALSE, error = conditionMessage(result)))
  }

  logger::log_info("Paper read successfully: {request_id}")
  list(success = TRUE, paper = result)
}


#' Run an endpoint handler against an uploaded, parsed paper
#'
#' Centralises the pipeline every paper endpoint used to repeat by hand: a
#' request id (+ start log), multipart parse, file extraction, upload
#' validation, and the bibr parse — returning the right `error_response()` at
#' each failure point.
#'
#' The upload is read straight from the tempfile `parse_upload()` wrote — no
#' second copy (that doubled I/O on payloads up to the 50MB cap) — and is
#' `unlink()`ed when the request returns, so parsed uploads don't accumulate
#' in the session tempdir.
#'
#' `prevalidate` (optional) runs after the multipart parse but BEFORE the
#' (expensive) bibr parse, so an endpoint can reject bad parameters without
#' paying the parse cost. It receives `mp` and returns NULL to proceed, or a
#' `list(status=, message=)` to abort the request with that error.
#'
#' @param req,res plumber request/response objects
#' @param endpoint short endpoint name, for logging
#' @param handler function(paper, mp, request_id) producing the response body
#' @param prevalidate optional function(mp) -> NULL | list(status, message)
#' @return the handler's value, or an `error_response()` list
with_uploaded_paper <- function(req, res, endpoint, handler, prevalidate = NULL) {
  request_id <- uuid::UUIDgenerate()
  logger::log_info("Request started ({endpoint}): {request_id}")

  mp <- parse_upload(req)
  uploaded_file <- extract_uploaded_file(mp)
  # parse_upload() writes the upload to a tempfile in the session tempdir; clean
  # it up when the request returns (the response body is already in memory by then).
  on.exit(if (!is.null(uploaded_file)) unlink(uploaded_file), add = TRUE)

  validation <- validate_file_upload(uploaded_file)
  if (!validation$valid) {
    return(error_response(res, validation$status, validation$message))
  }

  if (!is.null(prevalidate)) {
    pv <- prevalidate(mp)
    if (!is.null(pv)) return(error_response(res, pv$status, pv$message))
  }

  paper_obj <- read_paper(uploaded_file, request_id)
  if (!paper_obj$success) {
    return(error_response(res, 400, paper_obj$error))
  }

  handler(paper_obj$paper, mp, request_id)
}


#' Render metacheck's native HTML report from already-run module outputs
#'
#' Reuses the module outputs `/check` just computed (NO module re-run, no extra
#' LLM calls): builds the report qmd with `report_qmd()` and renders it to a
#' single self-contained HTML file with Quarto. The report template sets
#' `embed-resources: true`, so the output is one standalone file.
#'
#' Best-effort by contract: any failure (Quarto missing, render error, an
#' unexpected paper/module shape) returns "" so the JSON `/check` response is
#' never affected. The caller includes whatever this returns as `report_html`.
#'
#' @param module_output named list of `metacheck_module_output` objects
#' @param paper the paper object (`scivrs_paper`)
#' @param request_id request id, for logging
#' @return the rendered HTML as a single string, or "" if rendering failed
render_report_html <- function(module_output, paper, request_id = "") {
  tryCatch(
    {
      report_text <- metacheck::report_qmd(module_output, paper)

      qmd <- tempfile(fileext = ".qmd")
      html <- sub("\\.qmd$", ".html", qmd)
      on.exit(unlink(c(qmd, html)), add = TRUE)
      writeLines(report_text, qmd)

      # quarto writes the .html next to the input .qmd (both in tempdir)
      quarto::quarto_render(input = qmd, output_format = "html", quiet = TRUE)

      if (!file.exists(html)) {
        logger::log_warn("report html not produced ({request_id})")
        return("")
      }
      paste(readLines(html, warn = FALSE), collapse = "\n")
    },
    error = function(e) {
      logger::log_warn("report render failed ({request_id}): {conditionMessage(e)}")
      ""
    }
  )
}


#' Run one module for the /module endpoint
#'
#' The module is run with `module_run()`, as `/check` and `report()` run it:
#' the packages the module names in `@import` are attached, API keys a module
#' read from a file are removed from its result, and the result has the same
#' fields as in `/check` (module, title, table, summary_table, summary_text,
#' report, traffic_light), followed by the module's own extra fields. (The
#' module's function was called directly before, which did none of this, so
#' a module could stop with "could not find function".) The copy of the paper
#' that `module_run()` adds is left out.
#'
#' @param paper the paper object (`scivrs_paper`)
#' @param name the module's name
#' @return a plain list that can be written as JSON
run_module <- function(paper, name) {
  result <- unclass(metacheck::module_run(paper, name))
  json_safe(result[setdiff(names(result), c("paper", "prev_outputs"))])
}

#' Run the modules of /paper/check in one chain
#'
#' The modules are run with `report_module_run()`, as `report()` runs them:
#' each module receives the results of the modules before it. `repo_check`
#' goes first, so `code_check`, `data_check` and `codebook_check` use its
#' file listing and do not run it again, and `ethics_check` goes last, as it
#' reads the results of the others (R-12; each module was run on its own
#' before, in alphabetical order, so `repo_check` ran four times). A module
#' that stops with an error is kept as a result with the traffic light
#' "fail", so one failing module stops neither the answer nor the report.
#'
#' In a chain each module hands its summary table on, so the last module's
#' `summary_table` holds the columns of all modules and the others have none.
#'
#' @param paper the paper object (`scivrs_paper`)
#' @param modules the names of the modules to run
#' @return a named list of `metacheck_module_output` objects, ordered by
#'   report section
run_modules <- function(paper, modules) {
  first <- c("repo_check", "code_check", "data_check", "codebook_check")
  last <- "ethics_check"
  modules <- c(
    intersect(first, modules),
    setdiff(modules, c(first, last)),
    intersect(last, modules)
  )
  full_output <- suppressWarnings(metacheck::report_module_run(paper, modules))
  # a module that failed has no section, which the report needs
  lapply(full_output, function(result) {
    result$section <- result$section %||% "general"
    result
  })
}
