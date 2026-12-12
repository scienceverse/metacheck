# Run-scoped session memoization (internal)
#
# A session lives only for the duration of one `report_module_run()` or
# top-level `module_run()` call and is cleared on exit. Within a session,
# expensive pure derivations on the same paper object (text+section join,
# `ref_table()`, `data_study_roster()`, codebook dictionary scans) and
# implicit nested dependency runs (`codebook_check` -> `data_check` ->
# `repo_check`, `code_check` -> `repo_check`, `reg_check` -> `prereg_check`)
# are computed once instead of repeatedly.
#
# Invalidation safety:
# - Per-paper derived memos check `identical(entry$paper, paper)` (O(1) pointer
#   hit in R when the paper SEXP is untouched; exact deep-value check if copied
#   or modified), so a mutated paper never gets a stale hit.
# - File memos key on `(normalizePath, mtime, size, extra)`.
# - Nothing survives past the end of the top-level call.

.mc_session_env <- new.env(parent = emptyenv())
.mc_session_env$current <- NULL

.session_active <- function() {
  !is.null(.mc_session_env$current)
}

.session_enter <- function() {
  if (!is.null(.mc_session_env$current)) return(FALSE)
  sess <- new.env(parent = emptyenv())
  sess$derived <- new.env(parent = emptyenv())
  sess$modules <- new.env(parent = emptyenv())
  sess$files <- new.env(parent = emptyenv())
  sess$http <- new.env(parent = emptyenv())
  sess$pubpeer <- new.env(parent = emptyenv())
  .mc_session_env$current <- sess
  TRUE
}

.session_exit <- function(owned) {
  if (isTRUE(owned)) .mc_session_env$current <- NULL
  invisible(NULL)
}

.with_session <- function(expr) {
  owned <- .session_enter()
  on.exit(.session_exit(owned), add = TRUE)
  force(expr)
}

# Memoize a pure derivation on `paper` (and optional `extra` key) within the
# active session. Outside a session, evaluates `fn()` directly.
.session_memo <- function(tag, paper, fn, extra = NULL, max_entries = 64L) {
  sess <- .mc_session_env$current
  if (is.null(sess)) return(fn())

  bucket <- sess$derived[[tag]]
  if (!is.null(bucket)) {
    for (entry in bucket) {
      if (identical(entry$extra, extra) && identical(entry$paper, paper)) {
        return(entry$value)
      }
    }
  }

  val <- fn()
  if (is.null(bucket)) bucket <- list()
  if (length(bucket) >= max_entries) {
    bucket <- bucket[-1L]
  }
  bucket[[length(bucket) + 1L]] <- list(paper = paper, extra = extra, value = val)
  sess$derived[[tag]] <- bucket
  val
}

# Memoize a read-only file computation within the active session, keyed by
# canonical path, mtime, size, and `extra`.
.session_file_memo <- function(tag, path, extra, fn, max_entries = 256L,
                               cache_null = TRUE) {
  sess <- .mc_session_env$current
  if (is.null(sess) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(fn())
  }
  fi <- file.info(path)
  if (is.na(fi$mtime) || isTRUE(fi$isdir)) return(fn())
  norm <- normalizePath(path, winslash = "/", mustWork = FALSE)
  key <- paste(tag, norm, format(as.numeric(fi$mtime), digits = 17), fi$size, sep = "|")

  bucket <- sess$files[[key]]
  if (!is.null(bucket)) {
    for (entry in bucket) {
      if (identical(entry$extra, extra)) {
        return(entry$value)
      }
    }
  }

  val <- fn()
  if (is.null(val) && !isTRUE(cache_null)) return(val)
  if (is.null(bucket)) bucket <- list()
  if (length(bucket) >= max_entries) bucket <- bucket[-1L]
  bucket[[length(bucket) + 1L]] <- list(extra = extra, value = val)
  sess$files[[key]] <- bucket
  val
}

# Build a deterministic session-cache key for a read-only GET httr2 request.
# Includes URL, lowercased sorted headers (preserving Authorization isolation),
# and skip_on_api_limit state. Returns NULL when the request is not safely
# memoizable (non-GET or carries a body).
.session_http_key <- function(req) {
  if (!inherits(req, "httr2_request")) return(NULL)
  method <- toupper(req$method %||% "GET")
  if (!identical(method, "GET")) return(NULL)
  if (!is.null(req$body)) return(NULL)
  get_hdrs <- get0("req_get_headers", envir = asNamespace("httr2"), mode = "function")
  hdrs <- if (is.function(get_hdrs)) get_hdrs(req, redacted = "reveal") else req$headers
  hdr_part <- ""
  if (length(hdrs)) {
    # Bail out cleanly if any header value is an opaque redacted sentinel
    # (e.g. httr2 1.1.x weakref without req_get_headers): never collide or crash.
    if (any(vapply(hdrs, function(v) !is.atomic(v), logical(1)))) return(NULL)
    nms <- tolower(names(hdrs) %||% rep("", length(hdrs)))
    ord <- order(nms)
    vals <- vapply(hdrs[ord], function(v) paste(as.character(v), collapse = ","), character(1))
    hdr_part <- paste(paste0(nms[ord], "=", vals), collapse = "\n")
  }
  skip_flag <- if (isTRUE(getOption("metacheck.skip_on_api_limit", FALSE))) "1" else "0"
  paste(method, req$url %||% "", skip_flag, hdr_part, sep = "\r")
}

.session_http_get <- function(key) {
  sess <- .mc_session_env$current
  if (is.null(sess) || is.null(key) || isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")) {
    return(NULL)
  }
  if (exists(key, envir = sess$http, inherits = FALSE)) {
    get(key, envir = sess$http, inherits = FALSE)
  } else {
    NULL
  }
}

.session_http_put <- function(key, resp, max_entries = 8192L) {
  sess <- .mc_session_env$current
  if (is.null(sess) || is.null(key) || isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")) {
    return(invisible(NULL))
  }
  if (!inherits(resp, "httr2_response")) return(invisible(NULL))
  sc <- httr2::resp_status(resp)
  if (is.na(sc) || sc < 200L || sc >= 300L) return(invisible(NULL))
  if (length(ls(sess$http, all.names = TRUE)) >= max_entries) {
    rm(list = ls(sess$http, all.names = TRUE), envir = sess$http)
  }
  assign(key, resp, envir = sess$http)
  invisible(NULL)
}

# Run-scoped PubPeer memoization (keyed by lowercase DOI) so ref_pubpeer,
# peer_review, and report(paperlist) share one PubPeer lookup per DOI.
.session_pubpeer_get <- function(doi) {
  sess <- .mc_session_env$current
  if (is.null(sess) || isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE") ||
      !is.null(getOption("httr2_mock"))) {
    return(NULL)
  }
  k <- tolower(as.character(doi))
  if (length(k) != 1L || is.na(k) || !nzchar(k)) return(NULL)
  if (exists(k, envir = sess$pubpeer, inherits = FALSE)) {
    get(k, envir = sess$pubpeer, inherits = FALSE)
  } else {
    NULL
  }
}

.session_pubpeer_put <- function(df, max_entries = 16384L) {
  sess <- .mc_session_env$current
  if (is.null(sess) || isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE") ||
      !is.null(getOption("httr2_mock")) || !is.data.frame(df) || !nrow(df)) {
    return(invisible(NULL))
  }
  if (length(ls(sess$pubpeer, all.names = TRUE)) >= max_entries) {
    rm(list = ls(sess$pubpeer, all.names = TRUE), envir = sess$pubpeer)
  }
  for (i in seq_len(nrow(df))) {
    d <- df$doi[[i]]
    if (is.na(d) || !nzchar(d)) next
    k <- tolower(as.character(d))
    assign(k, list(
      total_comments = df$total_comments[[i]],
      url = df$url[[i]],
      users = df$users[[i]]
    ), envir = sess$pubpeer)
  }
  invisible(NULL)
}

# Built-in modules whose raw results can be safely memoized across nested
# calls within one run session (when their upstream prev_outputs were not
# manually overridden by a caller).
.session_memo_modules <- c("repo_check", "data_check", "code_check", "prereg_check")

.session_module_ambient <- function() {
  list(
    llm_use = tryCatch(llm_use(), error = \(e) FALSE),
    download_for_run = getOption("metacheck.download_for_run"),
    metadata_cache = getOption("metacheck.metadata_cache"),
    skip_on_api_limit = getOption("metacheck.skip_on_api_limit"),
    wd = getwd()
  )
}

# Resolve effective arguments (evaluated defaults merged with `...`) for a
# module function call so `data_check(paper, local_path = p)` and
# `data_check(paper, local_path = p, local_only = FALSE)` share one key.
.session_module_args <- function(module_fun, dots) {
  fmls <- formals(module_fun)
  if (is.null(fmls)) return(NULL)
  arg_names <- setdiff(names(fmls), c("paper", "..."))

  # Evaluate default values in a child env of module_fun's env; bail out
  # cleanly if any default cannot be evaluated statically or contains a
  # non-value object (function/environment).
  eval_env <- new.env(parent = environment(module_fun))
  out <- list()
  for (nm in arg_names) {
    if (nm %in% names(dots)) {
      val <- dots[[nm]]
    } else {
      expr <- fmls[[nm]]
      if (missing(expr) || identical(expr, quote(expr = ))) next
      val <- tryCatch(eval(expr, envir = eval_env), error = \(e) return(structure(list(), class = ".mc_unkeyable")))
      if (inherits(val, ".mc_unkeyable")) return(NULL)
    }
    if (is.function(val) || is.environment(val)) return(NULL)
    eval_env[[nm]] <- val
    out[[nm]] <- val
  }

  # Include any extra `...` arguments too.
  extra_names <- setdiff(names(dots), arg_names)
  for (nm in extra_names) {
    val <- dots[[nm]]
    if (is.function(val) || is.environment(val)) return(NULL)
    out[[nm]] <- val
  }
  # Also preserve any unnamed dots by position.
  if (length(dots) > 0 && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    unnamed_idx <- if (is.null(names(dots))) seq_along(dots) else which(!nzchar(names(dots)))
    out[[".__unnamed__"]] <- unname(dots[unnamed_idx])
  }
  out
}

# Can this module call safely use the session module cache?
# Modules that read upstream `prev_outputs` bypass the cache if the caller
# explicitly supplied those upstream outputs in `.__mc__prev_outputs` (for
# example a test injecting a synthetic `repo_check` table into `data_check`).
.session_module_eligible <- function(func_name, prev_outputs) {
  if (!func_name %in% .session_memo_modules) return(FALSE)
  if (length(prev_outputs) == 0L) return(TRUE)
  if (identical(func_name, "repo_check") || identical(func_name, "prereg_check")) {
    return(TRUE)
  }
  if (identical(func_name, "data_check")) {
    return(!any(c("repo_check", "codebook_check") %in% names(prev_outputs)))
  }
  if (identical(func_name, "code_check")) {
    return(!any(c("repo_check", "data_check") %in% names(prev_outputs)))
  }
  FALSE
}

.session_module_get <- function(norm_path, paper, args_key, ambient) {
  sess <- .mc_session_env$current
  if (is.null(sess) || is.null(args_key)) return(NULL)
  bucket <- sess$modules[[norm_path]]
  if (is.null(bucket)) return(NULL)
  for (entry in bucket) {
    if (identical(entry$ambient, ambient) &&
        identical(entry$args_key, args_key) &&
        identical(entry$paper, paper)) {
      return(list(hit = TRUE, value = entry$value))
    }
  }
  NULL
}

.session_module_set <- function(norm_path, paper, args_key, ambient, value, max_entries = 32L) {
  sess <- .mc_session_env$current
  if (is.null(sess) || is.null(args_key)) return(invisible(NULL))
  bucket <- sess$modules[[norm_path]]
  if (is.null(bucket)) bucket <- list()
  if (length(bucket) >= max_entries) bucket <- bucket[-1L]
  bucket[[length(bucket) + 1L]] <- list(
    paper = paper,
    args_key = args_key,
    ambient = ambient,
    value = value
  )
  sess$modules[[norm_path]] <- bucket
  invisible(NULL)
}
