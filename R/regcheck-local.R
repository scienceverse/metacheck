# Local RegCheck server helpers
#
# RegCheck's Python code is bundled in inst/regcheck/, with a small server of
# metacheck's own (local_server.py). These functions start it either via Docker (recommended, no Python install needed) or via a manual
# Python virtual environment.

.regcheck_app_dir <- function() {
  system.file("regcheck", package = "metacheck")
}

.regcheck_venv_dir <- function() {
  file.path(.regcheck_app_dir(), ".venv")
}

.regcheck_default_token <- "metacheck-local"

#' Set up the local RegCheck server (manual Python path)
#'
#' Creates a Python virtual environment inside the bundled RegCheck app
#' directory and installs all dependencies. Only needed if you are using the manual Python path -- if you have Docker,
#' use [regcheck_start_local()] directly with `method = "docker"`.
#'
#' **System requirements:**
#' \itemize{
#'   \item Python 3.12+ -- \url{https://www.python.org/downloads/}
#'   \item Ollama -- \url{https://ollama.com/download}, then run
#'         \code{ollama pull llama3.2} and
#'         \code{ollama pull nomic-embed-text-v2-moe} in a terminal.
#' }
#'
#' @param python path to the Python 3.12+ executable; if `NULL` (default),
#'   tries `python3` then `python` on the system PATH.
#'
#' @return invisibly, the path to the virtual environment
#' @export
#' @examples
#' \dontrun{
#' # needs Python 3.12 or later; installs RegCheck's Python packages
#' regcheck_setup_local()
#' }
regcheck_setup_local <- function(python = NULL) {
  app_dir <- .regcheck_app_dir()
  if (!nzchar(app_dir)) {
    stop("Could not find the bundled RegCheck app. ",
         "Is the metacheck package installed?", call. = FALSE)
  }

  venv_dir <- .regcheck_venv_dir()

  python <- python %||% Sys.which("python3")
  if (!nzchar(python)) python <- Sys.which("python")
  if (!nzchar(python)) {
    stop("Python 3.12+ not found. Install it from https://www.python.org/downloads/ ",
         "and ensure it is on your PATH.", call. = FALSE)
  }
  ver <- tryCatch(
    system2(python, "--version", stdout = TRUE, stderr = FALSE),
    error = function(e) ""
  )
  ver <- sub("^Python +", "", paste(ver, collapse = " "))
  if (!isTRUE(tryCatch(numeric_version(sub("[^0-9.].*$", "", ver)) >= "3.12",
                       error = function(e) FALSE))) {
    stop("RegCheck needs Python 3.12 or later, but ", python, " is version ", ver, ".\n",
         "Give the path to a later version in `python`.", call. = FALSE)
  }
  message("Using Python: ", python, " (", ver, ")")

  if (!dir.exists(venv_dir)) {
    message("Creating Python virtual environment...")
    ret <- system2(python, c("-m", "venv", venv_dir))
    if (ret != 0) stop("Failed to create virtual environment.", call. = FALSE)
  } else {
    message("Virtual environment already exists, skipping creation.")
  }

  pip <- if (.Platform$OS.type == "windows") {
    file.path(venv_dir, "Scripts", "pip.exe")
  } else {
    file.path(venv_dir, "bin", "pip")
  }

  req_file <- file.path(app_dir, "requirements.txt")
  message("Installing Python dependencies (this may take a few minutes)...")
  ret <- system2(pip, c("install", "-r", req_file, "--quiet"))
  if (ret != 0) stop("pip install failed.", call. = FALSE)

  message("\nSetup complete. Start the server with regcheck_start_local().")
  invisible(venv_dir)
}

#' Start the local RegCheck server
#'
#' Starts the bundled RegCheck server as a background process, either via
#' Docker (recommended) or a manual Python virtual environment. The server
#' runs at `http://localhost:8000` and is used automatically by
#' `module_run(paper, "reg_check")` (the default `client = "ollama"`).
#'
#' **Docker path** (`method = "docker"`, recommended):
#' Requires [Docker](https://www.docker.com/get-started/) to be installed.
#' The first run builds the image (~5 minutes); subsequent starts are instant.
#' No Python installation needed.
#'
#' **Python path** (`method = "python"`):
#' Requires Python 3.12+ and Ollama. Run [regcheck_setup_local()] once first.
#'
#' In both cases, Ollama must be running with two models pulled: a language
#' model, for which you should use the largest one that fits your hardware, and
#' an embedding model, with which RegCheck finds the relevant passages:
#' ```
#' ollama pull nomic-embed-text-v2-moe
#' ollama pull llama3.2          # or gpt-oss:20b, mistral, etc.
#' ```
#'
#' To use Ollama on another computer, set the `OLLAMA_BASE_URL` environment
#' variable to its address (default `http://localhost:11434`). The texts of the
#' paper and the preregistration are then sent to that computer.
#'
#' RegCheck sends long questions to the model. Ollama silently drops the part
#' of a question that does not fit in the model's context window, which is only
#' 4,096 tokens by default on a computer with little video memory. Set the
#' environment variable `OLLAMA_CONTEXT_LENGTH` of the Ollama server to at
#' least 32768, if your hardware allows it.
#'
#' The server has a fixed API token, which metacheck uses by itself, and can be
#' reached only from your own computer.
#'
#' @param method `"docker"` (default) or `"python"`
#' @param model Ollama language model to use. Defaults to `NULL`, which
#'   auto-selects the largest language model currently pulled in Ollama, except
#'   models that only read text from images (with "ocr" in their name). Any
#'   model you have pulled with `ollama pull` can be used here -- larger
#'   models generally produce better judgements.
#' @param embedding_model Ollama embedding model to use. Defaults to `NULL`,
#'   which takes `nomic-embed-text-v2-moe` if you have it, and otherwise the
#'   largest embedding model currently pulled in Ollama.
#' @param port port to run the server on (default 8000)
#'
#' @return invisibly, the process object
#' @export
#' @examples
#' \dontrun{
#' # needs Docker (or Python, after regcheck_setup_local()) and Ollama
#' regcheck_start_local(method = "docker")
#' regcheck_stop_local()
#' }
regcheck_start_local <- function(method = c("docker", "python"),
                                 model  = NULL,
                                 embedding_model = NULL,
                                 port   = 8000) {
  method <- match.arg(method)

  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("The 'processx' package is required. ",
         "Install it with: install.packages('processx')", call. = FALSE)
  }

  app_dir <- .regcheck_app_dir()

  ollama_url <- rep_if(Sys.getenv("OLLAMA_BASE_URL"), "http://localhost:11434", replace = "")
  ollama_url <- sub("/+$", "", ollama_url)
  models <- .regcheck_ollama_models(ollama_url, model, embedding_model)
  model <- models$model
  embedding_model <- models$embedding_model

  # the server's messages go to a file: a pipe that is never read fills up, and
  # then the server stands still
  log_file <- tempfile("regcheck_server_", fileext = ".log")

  # "current" (in env, below) lets our values replace those of this session;
  # with c(Sys.getenv(), ...) both were passed on and Windows took the first, so
  # the server got the user's own REGCHECK_API_TOKEN and refused metacheck's
  if (method == "docker") {
    docker <- Sys.which("docker")
    if (!nzchar(docker)) {
      stop("Docker not found. Install it from https://www.docker.com/get-started/",
           call. = FALSE)
    }
    message("Starting local RegCheck server via Docker at http://localhost:", port,
            " (model: ", model, ", embedding model: ", embedding_model, ") ...")
    message("(First run will build the image -- this takes a few minutes.)")
    proc <- processx::process$new(
      command = docker,
      args    = c("compose", "up", "--build", "--force-recreate"),
      wd      = app_dir,
      env     = c(
        "current",
        OLLAMA_MODEL        = model,
        OLLAMA_EMBEDDING_MODEL = embedding_model,
        # inside Docker, localhost is the container itself
        REGCHECK_OLLAMA_URL = sub("^(https?://)(localhost|127\\.0\\.0\\.1)(?=[:/]|$)",
                                  "\\1host.docker.internal", ollama_url, perl = TRUE),
        # the host port; docker-compose.yml fixed it at 8000 and `port` was ignored (U14)
        REGCHECK_PORT       = as.character(port)
      ),
      stdout  = log_file,
      stderr  = "2>&1",
      cleanup = TRUE
    )
  } else {
    venv_dir <- .regcheck_venv_dir()
    if (!dir.exists(venv_dir)) {
      stop("Virtual environment not found. Run regcheck_setup_local() first.",
           call. = FALSE)
    }
    uvicorn <- if (.Platform$OS.type == "windows") {
      file.path(venv_dir, "Scripts", "uvicorn.exe")
    } else {
      file.path(venv_dir, "bin", "uvicorn")
    }
    message("Starting local RegCheck server (Python) at http://localhost:", port,
            " (model: ", model, ", embedding model: ", embedding_model, ") ...")
    proc <- processx::process$new(
      command = uvicorn,
      args    = c("local_server:app",
                  "--host", "127.0.0.1",
                  "--port", as.character(port)),
      wd      = app_dir,
      env     = c(
        "current",
        OLLAMA_MODEL       = model,
        OLLAMA_EMBEDDING_MODEL = embedding_model,
        OLLAMA_BASE_URL    = ollama_url,
        REGCHECK_API_TOKEN = .regcheck_default_token
      ),
      stdout  = log_file,
      stderr  = "2>&1",
      cleanup = TRUE
    )
  }

  message("Waiting for RegCheck server to become ready", appendLF = FALSE)
  server_url <- paste0("http://localhost:", port)
  deadline <- Sys.time() + 600
  ready <- FALSE
  while (Sys.time() < deadline) {
    if (!proc$is_alive()) {
      out <- utils::tail(readLines(log_file, warn = FALSE), 30)
      stop("RegCheck server failed to start.\n", paste(out, collapse = "\n"), call. = FALSE)
    }
    up <- tryCatch({
      httr2::request(server_url) |>
        httr2::req_timeout(2) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform()
      TRUE
    }, error = function(e) FALSE)
    if (up) { ready <- TRUE; break }
    message(".", appendLF = FALSE)
    Sys.sleep(3)
  }
  message("")
  if (!ready) stop("RegCheck server did not become ready within 10 minutes.",
                   call. = FALSE)

  message("RegCheck server running (PID ", proc$get_pid(), "). ",
          "Stop it with regcheck_stop_local().\n",
          "Its messages are in ", log_file)

  assign(".regcheck_proc", proc, envir = .regcheckEnv)
  assign(".regcheck_method", method, envir = .regcheckEnv)
  invisible(proc)
}

# The language model and the embedding model to use, checked against the models
# in Ollama. RegCheck cannot compare anything without an embedding model, and
# said so only in the explanation of every dimension.
.regcheck_ollama_models <- function(ollama_url, model = NULL, embedding_model = NULL) {
  models <- tryCatch(ellmer::models_ollama(ollama_url), error = function(e) NULL)
  if (is.null(models) || nrow(models) == 0) {
    stop("Ollama is not running at ", ollama_url, " or has no models pulled.\n",
         "Start Ollama and pull a language model, e.g.:\n",
         "  ollama pull llama3.2", call. = FALSE)
  }

  pick <- function(wanted, found, what, example) {
    if (!is.null(wanted)) {
      # Ollama gives the tag "latest" to a model pulled without a tag
      if (sub(":latest$", "", wanted) %in% sub(":latest$", "", models$id)) return(wanted)
      stop("The model ", wanted, " is not in Ollama. Pull it with:\n",
           "  ollama pull ", wanted, call. = FALSE)
    }
    if (nrow(found) == 0) {
      stop("No ", what, " model found in Ollama. Pull one, e.g.:\n",
           "  ollama pull ", example, call. = FALSE)
    }
    id <- found$id[which.max(found$size)]
    message("Auto-selected Ollama ", what, " model: ", id)
    id
  }

  lm <- models[grepl("completion", models$capabilities) &
                 !grepl("ocr", models$id, ignore.case = TRUE), ]
  em <- models[grepl("embedding", models$capabilities), ]
  preferred <- em[sub(":latest$", "", em$id) == "nomic-embed-text-v2-moe", ]
  if (nrow(preferred) > 0) em <- preferred

  list(
    model = pick(model, lm, "language", "llama3.2"),
    embedding_model = pick(embedding_model, em, "embedding", "nomic-embed-text-v2-moe")
  )
}

#' Stop the local RegCheck server
#'
#' Stops the background process started by [regcheck_start_local()], and with
#' Docker also removes the container of the server (not its image).
#'
#' @return invisibly NULL
#' @export
#' @examples
#' \dontrun{
#' regcheck_start_local(method = "docker")
#' regcheck_stop_local()
#' }
regcheck_stop_local <- function() {
  proc <- tryCatch(get(".regcheck_proc", envir = .regcheckEnv),
                   error = function(e) NULL)
  if (is.null(proc) || !proc$is_alive()) {
    message("No local RegCheck server appears to be running.")
    return(invisible(NULL))
  }
  if (identical(.regcheckEnv$.regcheck_method, "docker")) {
    # the container keeps running when only the process that started it is ended
    processx::run("docker", c("compose", "down"), wd = .regcheck_app_dir(),
                  error_on_status = FALSE)
  }
  proc$kill()
  message("Local RegCheck server stopped.")
  invisible(NULL)
}

.regcheckEnv <- new.env(parent = emptyenv())
