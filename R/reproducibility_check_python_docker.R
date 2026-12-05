# The Docker execution backend for Python code, for
# reproducibility_check(execute = TRUE, sandbox = "docker") against a
# `language == "Python"` file. Same two-phase install-then-run design as
# reproducibility_check_docker.R's R backend (see that file's own header
# comment for the full rationale -- install phase has network + a
# bind-mounted throwaway library so pip can reach PyPI; run phase has
# --network none + --read-only so the script cannot reach the network or
# touch anything outside the mounted sandbox). The container-lifecycle
# helpers (.repro_docker_uid(), .repro_docker_container_name(),
# .repro_docker_stop(), .repro_docker_resource_args(),
# .repro_docker_container_path()) are GENERIC -- not R-specific at all (they
# only ever touch docker/processx and host/container path strings) -- so
# this file reuses them from reproducibility_check_docker.R directly rather
# than duplicating them.
#
# The library is mounted at /pylib, not into the image's own site-packages:
# same reasoning as the R backend's /rlib (not /lib) choice -- an empty host
# directory bind-mounted over a path the base image's OWN packages already
# occupy would shadow them, not just add to them. /pylib is not a path any
# Python base image reserves. PYTHONPATH (not a `pip install --target`-less
# default search path) is how the run phase's `python` finds packages
# installed there, mirroring the R run phase's explicit .libPaths(c("/rlib",
# ...)) addition inside its capture-runner wrapper for the identical reason
# (there is no docker-level equivalent that makes a bind-mounted library
# findable on its own).

#' The Docker base image to use for a Python run
#'
#' Unlike R's [.repro_docker_image_for()] (which can match the paper's own
#' DECLARED R version via `rocker/r-ver:<version>`), there is no equivalent
#' Python version-pin detection built yet (`code_check`'s
#' `.code_version_pin_check()` is R-specific — an `renv.lock`/`sessionInfo()`
#' concept, with no Python counterpart reading a `runtime.txt`/`python_requires`
#' pin), so this always returns the one pre-built image.
#'
#' Defaults to the SMALL image (45 packages seen in >=2 files of a 486-file
#' corpus scan: numpy/pandas/scipy/matplotlib/seaborn/scikit-learn/
#' statsmodels and the rest of the common data-science/psychology-research
#' stack) rather than the large one — same "smaller, more conservative
#' default" choice the R side's README documents for
#' `metacheck_r_small`/`metacheck_r_large`. The large image
#' (`metacheck_py_large`, ~8.3GB) additionally bundles CPU-only torch and
#' tensorflow (deliberately excluded from the small image despite being
#' common in the scan — measured at ~700MB and ~450MB respectively, on top
#' of several hundred MB more of their own transitive dependencies) plus ~70
#' more less-common packages. `reproducibility_check()` always uses the small
#' image, and a paper needing an uncommon package installs it at run time
#' (slower, needs network, same tradeoff the R side's install phase already
#' makes for an uncommon CRAN package). The large image can only be used by
#' calling [repro_install_deps_py_docker()] and [repro_run_scripts_py_docker()]
#' directly, with `image = "ghcr.io/scienceverse/metacheck_py_large:latest"`.
#'
#' psychopy was deliberately EXCLUDED from both images despite appearing in
#' 18 of 486 scanned files (tied with statsmodels for the most common
#' package after the core data-science set): it is a live-experiment
#' stimulus-presentation library (GUI display, audio/video playback, serial/
#' parallel port hardware I/O), and `reproducibility_check` only ever runs
#' ANALYSIS code against already-collected data — a paper's psychopy-based
#' experiment SCRIPT is not something this module runs, let alone
#' "reproduces" (it requires a live display/participant). Its own install
#' pulls in PyQt6 (261MB), ffmpeg/moviepy/pyglet (another ~250MB+), and
#' more — confirmed as a real, measured ~700MB+ cost for a package this
#' module's own execution path has no legitimate use for.
#'
#' The option `metacheck.docker_image_py` names another image, such as
#' `"ghcr.io/scienceverse/metacheck_py_large:latest"`, which adds about 70
#' packages and `torch` and `tensorflow` for ordinary processors; the metacheck
#' server uses that one.
#'
#' @returns the pre-built Python sandbox image reference,
#'   `"ghcr.io/scienceverse/metacheck_py_small:latest"` (see
#'   https://github.com/scienceverse/metacheck_docker_reproducibility for the
#'   Dockerfile/package list/build instructions — the same repo that builds
#'   the R images)
#' @keywords internal
.repro_docker_default_image_py <- "ghcr.io/scienceverse/metacheck_py_small:latest"

# The image that runs code written for Python 2 (#568): the official Python 2.7
# image. pip there installs the last version of each package that supports
# Python 2. The option `metacheck.docker_image_py2` names another image; set it
# to FALSE or "" to not run Python 2 code (it is then only named, as before).
.repro_docker_default_image_py2 <- "python:2.7-slim"

.repro_docker_image_py2 <- function() {
  img <- getOption("metacheck.docker_image_py2", .repro_docker_default_image_py2)
  if (isFALSE(img) || is.null(img) || !nzchar(img[1])) NULL else img[1]
}

#' Install Python dependencies inside a throwaway Docker container
#'
#' The Docker-backed twin of [repro_install_deps_py()]: same return contract,
#' same throwaway-library semantics, but the actual `pip install` runs INSIDE
#' a container (default networking, since PyPI must be reachable), writing
#' into `lib_dir` via a bind mount — so the run phase
#' ([repro_run_scripts_py_docker()]), which mounts the same `lib_dir` with the
#' network off, finds the packages already there.
#'
#' @param install_deps a data frame as produced inside `reproducibility_check()`
#'   (`package`, `source`, `ref`, `base`) — the non-base rows of
#'   [repro_dependencies_py()]'s output
#' @param lib_dir throwaway `pip install --target` directory ON THE HOST
#'   (created if absent); bind-mounted into the container at `/pylib`
#' @param image the Docker image to install into (see
#'   [.repro_docker_default_image_py])
#' @param timeout timeout in seconds for the whole install container run
#'   (default 600)
#'
#' @returns a data frame with `package`, `source`, `installed` (logical),
#'   `message` (pip's stderr on failure, else ""), `via_archive` (always
#'   FALSE — pip has no CRAN-Archive-style fallback), and `category` (always
#'   NA) — same columns as [repro_install_deps_py()] so callers do not need
#'   to branch on which backend ran.
#' @export
#' @examples
#' \dontrun{
#' # needs Docker
#' deps <- repro_dependencies_py("import numpy as np")
#' repro_install_deps_py_docker(deps, file.path(tempdir(), "pylib"))
#' }
repro_install_deps_py_docker <- function(install_deps, lib_dir,
                                         image = getOption("metacheck.docker_image_py", .repro_docker_default_image_py),
                                         timeout = 600) {
  empty <- data.frame(package = character(0), source = character(0),
                      installed = logical(0), message = character(0),
                      via_archive = logical(0), category = character(0))
  if (is.null(install_deps) || nrow(install_deps) == 0) return(empty)
  if (!requireNamespace("processx", quietly = TRUE))
    stop("the 'processx' package is required for sandbox = \"docker\".", call. = FALSE)
  dir.create(lib_dir, recursive = TRUE, showWarnings = FALSE)

  # One pip invocation covering the whole batch (not one docker run per
  # package), same reasoning as the R backend's single install.R script: a
  # container start's own overhead is paid once, and `pip install` already
  # reports per-package success/failure in its own output if one line fails
  # -- but since `pip install a b c` aborts the WHOLE command on the first
  # failing requirement (unlike install.packages(), which tries every
  # package and reports per-package), each requirement is installed with
  # its OWN pip invocation inside the one container/shell session, so one
  # bad requirement does not block every other package in the batch.
  reqs <- ifelse(!is.na(install_deps$ref) & nzchar(install_deps$ref %||% ""),
                 install_deps$ref, install_deps$package)
  sandbox_dir <- tempfile("repro_docker_install_py_")
  dir.create(sandbox_dir, recursive = TRUE)
  on.exit(unlink(sandbox_dir, recursive = TRUE), add = TRUE)

  per_package <- max(120L, min(900L, as.integer(ceiling(timeout / 2))))
  results_path <- file.path(sandbox_dir, ".install_results.jsonl")
  # A tiny shell driver, not a Python script: pip itself is the thing being
  # invoked per requirement, and a results line is appended after each one
  # (same incremental-write reasoning as the R backend's per-package
  # saveRDS() -- a batch that times out partway through still reports every
  # package that finished before the cutoff). JSON Lines (one compact JSON
  # object per line) rather than a single JSON array, specifically so a
  # truncated file (the container killed mid-write) still parses every
  # COMPLETE line that was flushed before the cutoff -- a single top-level
  # array left unclosed by a mid-write kill would fail to parse at all.
  driver_lines <- c(
    "#!/bin/sh",
    "set -u",
    paste0('OUT="', .repro_docker_container_path(results_path, sandbox_dir), '"'),
    ': > "$OUT"',
    # A wheel is preferred, since a package that must be compiled can take the whole
    # time limit; each package has a limit of its own, so one slow package leaves
    # time for the others: "requests" and "tqdm" failed only because the batch ran
    # out of time. A pinned version that does not install, as an old numpy does on
    # this Python, is replaced by the current one (#568, item 13).
    # pip installs inside the container and the result is then copied to /pylib:
    # pip's own move to /pylib copies file permissions, which a library on an
    # exFAT drive refuses ("Operation not permitted"), so numpy, pandas and most
    # others failed in 15 papers (#568). As with pip's --target, a package
    # already in /pylib is kept.
    unlist(lapply(seq_along(reqs), function(i) {
      pkg <- install_deps$package[i]; req <- reqs[i]; src <- install_deps$source[i]
      tmp <- sprintf("/tmp/pyt_%d", i)
      # PyTorch's own index too: the large image has torch for processors only
      # ("+cpu"), and torchvision from PyPI, built for the other torch, stopped with
      # "operator torchvision::nms does not exist"; the index has "+cpu" builds,
      # which pip prefers as the higher version (#568)
      pip <- sprintf(paste0("timeout %d pip install --quiet --prefer-binary --no-input --prefix %s",
                            " --extra-index-url https://download.pytorch.org/whl/cpu"), per_package, tmp)
      # --prefix, not --target: pip then uses what the image has. With --target it
      # installed everything again, so torch (about 800 MB, in the large image) for
      # segmentation_models_pytorch, and the install ran out of time
      # (10.1111/2041-210X.14327; #568). The packages are in
      # <prefix>/lib/python<version>/site-packages.
      copy <- sprintf('  for f in %s/lib*/python*/site-packages/* %s/lib*/python*/site-packages/.[!.]*; do [ -e "$f" ] && [ ! -e "/pylib/${f##*/}" ] && cp -r "$f" /pylib/; done; rm -rf %s',
                      tmp, tmp, tmp)
      tmp_t <- sprintf("/tmp/pyt_t%d", i)
      target_pip <- sprintf(paste0("rm -rf %s; timeout %d pip install --quiet --prefer-binary --no-input --target %s",
                                   " --extra-index-url https://download.pytorch.org/whl/cpu"), tmp_t, per_package, tmp_t)
      target_copy <- sprintf('  for f in %s/* %s/.[!.]*; do [ -e "$f" ] && [ ! -e "/pylib/${f##*/}" ] && cp -r "$f" /pylib/; done; rm -rf %s',
                             tmp_t, tmp_t, tmp_t)
      c(sprintf('if %s %s 2> /tmp/err_%d.txt; then', pip, shQuote(req), i),
        copy,
        sprintf('  printf \'{"package":"%s","source":"%s","installed":true,"message":""}\\n\' >> "$OUT"',
               pkg, src),
        if (!identical(req, pkg)) c(
          sprintf('elif %s %s 2>> /tmp/err_%d.txt; then', pip, shQuote(pkg), i),
          copy,
          sprintf('  printf \'{"package":"%s","source":"%s","installed":true,"message":"","version_note":"the pinned version %s could not be installed, so the current one was"}\\n\' >> "$OUT"',
                  pkg, src, gsub("['\"\\\\%]", "", req))),
        # When a package needs another version of one the image has, pip with
        # --prefix tries to change the image's copy, which it may not ("Permission
        # denied: 'REQUESTED'": pygam in 10.1111/2041-210X.14007; #568): then the
        # package and all it needs are installed apart, with --target, as before
        sprintf('elif %s %s 2>> /tmp/err_%d.txt; then', target_pip, shQuote(req), i),
        target_copy,
        sprintf('  printf \'{"package":"%s","source":"%s","installed":true,"message":""}\\n\' >> "$OUT"',
               pkg, src),
        'else',
        .repro_py_docker_err_line(sprintf("/tmp/err_%d.txt", i)),
        sprintf('  printf \'{"package":"%s","source":"%s","installed":false,"message":"%%s"}\\n\' "$ERR" >> "$OUT"',
               pkg, src),
        'fi')
    }))
  )
  driver_path <- file.path(sandbox_dir, "install.sh")
  con <- file(driver_path, open = "wb", encoding = "UTF-8")
  writeLines(driver_lines, con, useBytes = TRUE)
  close(con)
  Sys.chmod(driver_path, "0755")
  container_driver <- .repro_docker_container_path(driver_path, sandbox_dir)

  container_name <- .repro_docker_container_name()
  args <- c("run", "--rm", "--name", container_name,
           "--user", .repro_docker_uid(),
           "--cap-drop", "ALL",
           "--security-opt", "no-new-privileges",
           "--pids-limit", "512",
           .repro_docker_resource_args(),
           "-v", .repro_docker_bind(sandbox_dir, "/sandbox"),
           "-v", .repro_docker_lib_mount(lib_dir, "/pylib", image = image),
           image, "sh", container_driver)
  # kept for the environment element of the output (R/provenance.R)
  .repro_prov_note_docker("python_install", args, image)

  out_file <- tempfile(fileext = ".out")
  res <- tryCatch(
    processx::run("docker", args, error_on_status = FALSE, timeout = timeout,
                 stdout = out_file, stderr = out_file),
    error = function(e) NULL)

  # Same timeout-leaves-the-container-running risk the R backend's own
  # comment documents (GitHub issue #417) -- processx's timeout only kills
  # the host-side `docker run` CLI, never the container itself.
  if (is.null(res) || isTRUE(res$timeout)) .repro_docker_stop(container_name)

  parsed <- if (file.exists(results_path)) {
    ln <- tryCatch(readLines(results_path, warn = FALSE), error = function(e) character(0))
    ln <- ln[nzchar(trimws(ln))]
    if (length(ln) == 0) NULL else
      dplyr::bind_rows(lapply(ln, function(l) {
        tryCatch(as.data.frame(jsonlite::fromJSON(l)), error = function(e) NULL)
      }))
  } else NULL

  msg <- if (!is.null(res)) {
    txt <- tryCatch(paste(.utf8_lines(readLines(out_file, warn = FALSE)), collapse = "\n"),
                    error = function(e) "")
    if (isTRUE(res$timeout)) paste0("docker install timed out after ", round(timeout), "s")
    else paste0("docker install failed (status ", res$status, "): ", txt)
  } else "docker run could not be started"
  unlink(out_file)

  missing_pkgs <- setdiff(install_deps$package, parsed$package %||% character(0))
  padding <- if (length(missing_pkgs) > 0) {
    src_of <- stats::setNames(install_deps$source, install_deps$package)
    data.frame(package = missing_pkgs, source = unname(src_of[missing_pkgs]),
              installed = FALSE, message = msg)
  } else NULL

  out <- dplyr::bind_rows(parsed, padding)
  out$via_archive <- FALSE
  out$category <- NA_character_
  out
}

# The line of the install script that reads pip's error text from `file` into
# $ERR, for the "message" of the JSON line written next. Line ends, tabs and
# carriage returns become spaces, other control characters are removed, and
# backslashes and double quotes are escaped: with only the quotes escaped, a
# Windows path or a tab in pip's text gave a line that could not be read as
# JSON, and the reason for the failure was lost.
.repro_py_docker_err_line <- function(file) {
  sprintf('  ERR=$(tr \'\\n\\r\\t\' \'   \' < %s | tr -d \'\\000-\\037\' | sed -e \'s/\\\\/\\\\\\\\/g\' -e \'s/"/\\\\"/g\')',
          file)
}

#' Run Python scripts, in order, each in an isolated Docker container
#'
#' The Docker-backed twin of [repro_run_scripts_py()]: same return contract,
#' same per-script semantics (skip on missing inputs / parse failure,
#' timeout, error classification), but each script runs via `docker run
#' --network none --read-only --user <non-root>` instead of a `processx`
#' subprocess on the host — so the code cannot reach the network (unless `net`
#' is given) or touch anything outside the mounted sandbox and library, even
#' deliberately.
#'
#' @param run_tbl `repro_write_scripts()` output (`file_name`, `script_path`,
#'   `run_dir`) — `run_dir` must be the SAME directory as (or a subdirectory
#'   of) `sandbox_root`
#' @param order a vector of `file_name`s in the order to run
#' @param sandbox_root the materialised layout root on the HOST — mounted
#'   read-write at `/sandbox`
#' @param lib_dir throwaway `pip install --target` library ON THE HOST (or
#'   NULL) — mounted at `/pylib` when supplied, writable, so a package can keep
#'   data in its own folder
#' @param image the Docker image to run scripts in (see
#'   [.repro_docker_default_image_py])
#' @param timeout per-script timeout in seconds
#' @param skip character vector of `file_name`s to record as
#'   `skipped_missing_inputs` instead of running
#' @param parses named logical (by file_name); a file that will not parse is
#'   recorded `not_parsed` and not run
#' @param failed_deps character vector of package names
#'   [repro_install_deps_py_docker()] could not install
#'
#' @returns a data frame — identical columns to [repro_run_scripts_py()]'s
#'   return: `file_name`, `outcome`, `error`, `error_type`, `undefined_var`,
#'   `stdout`, `stderr`, `elapsed`, `script_lines`, `captures` (always `NULL`),
#'   `started_at`, `ended_at`, `exit_status`
#' @param deadline the time ([Sys.time()] plus the time for all scripts
#'   together) after which no script is started, recorded as
#'   `skipped_time_limit`; a running script is stopped then. `NULL` (the
#'   default) sets no such limit.
#' @param net `NULL` (the default) runs with the network off; see
#'   [repro_run_scripts_docker()].
#' @export
#' @examples
#' \dontrun{
#' # needs Docker
#' root <- file.path(tempdir(), "run_demo_py")
#' plan <- data.frame(file_name = "analysis.py", target_path = "analysis/analysis.py")
#' code <- list(analysis.py = "print(sum([1, 2, 3]))")
#' run_tbl <- repro_write_scripts(code, list(), plan, root, lang = "Python")
#' repro_run_scripts_py_docker(run_tbl, order = "analysis.py", sandbox_root = root)
#' }
repro_run_scripts_py_docker <- function(run_tbl, order, sandbox_root, lib_dir = NULL,
                                        image = getOption("metacheck.docker_image_py", .repro_docker_default_image_py),
                                        timeout = 600, skip = character(0),
                                        parses = NULL, failed_deps = character(0),
                                        deadline = NULL, net = NULL) {
  if (is.null(run_tbl) || nrow(run_tbl) == 0)
    return(data.frame(file_name = character(0), outcome = character(0),
                      error = character(0), error_type = character(0),
                      undefined_var = character(0), stdout = character(0),
                      stderr = character(0), elapsed = numeric(0)) |>
             dplyr::mutate(script_lines = list(), captures = list()) |> .repro_add_run_clock())
  if (!requireNamespace("processx", quietly = TRUE))
    stop("the 'processx' package is required for sandbox = \"docker\".", call. = FALSE)

  ordered_names <- c(order[order %in% run_tbl$file_name],
                     setdiff(run_tbl$file_name, order))

  sandbox_root <- normalizePath(sandbox_root, mustWork = TRUE)
  lib_dir_norm <- if (!is.null(lib_dir) && dir.exists(lib_dir))
    normalizePath(lib_dir, mustWork = TRUE) else NULL

  pb_run <- pb(length(ordered_names), ":what [:bar] :current/:total")
  pb_run$tick(0, list(what = ""))
  on.exit(pb_run$terminate())

  # each script's start, end and exit status, for run_results' started_at,
  # ended_at and exit_status (see .repro_add_run_clock(), R/provenance.R)
  clock <- new.env()
  run_one <- function(fn) {
    pb_run$tick(1, list(what = fn))
    row <- run_tbl[run_tbl$file_name == fn, ][1, ]

    no_lines <- function(df) dplyr::mutate(df, script_lines = list(character(0)),
                                           captures = list(NULL))
    if (!is.null(parses) && fn %in% names(parses) && !isTRUE(parses[[fn]]))
      return(no_lines(data.frame(file_name = fn, outcome = "not_parsed", error = "",
                        error_type = NA_character_, undefined_var = NA_character_,
                        stdout = "", stderr = "", elapsed = 0)))
    if (fn %in% skip)
      return(no_lines(data.frame(file_name = fn, outcome = "skipped_missing_inputs",
                        error = "", error_type = NA_character_,
                        undefined_var = NA_character_,
                        stdout = "", stderr = "", elapsed = 0)))
    # Once the time for all scripts together has run out, a script is not
    # started; a script that is started stops when that time runs out
    # (Lakens/tue_datamanager_check#4, item 6)
    left <- .repro_time_left(deadline)
    if (left <= 0)
      return(no_lines(data.frame(file_name = fn, outcome = "skipped_time_limit",
                        error = "not started: the time for all scripts together had run out",
                        error_type = NA_character_, undefined_var = NA_character_,
                        stdout = "", stderr = "", elapsed = 0)))
    # the time left for all scripts, not the script's own limit, may stop it (#581)
    cut_by_deadline <- ceiling(left) < timeout
    timeout <- min(timeout, ceiling(left))

    exec_lines <- tryCatch(.utf8_lines(readLines(row$script_path, warn = FALSE)),
                           error = function(e) character(0))
    message("[repro/py-docker]   -> running '", fn, "' (timeout ", timeout, "s) ...")

    container_script <- .repro_docker_container_path(row$script_path, sandbox_root)
    container_name <- .repro_docker_container_name()
    # PYTHONPATH is set via -e, not baked into the image: the mounted
    # /pylib is only populated once repro_install_deps_py_docker() has run,
    # so this must be an environment variable the container sees at RUN
    # time, not something the (shared, reused-across-papers) image itself
    # hardcodes.
    args <- c("run", "--rm", "--name", container_name,
             .repro_docker_network_args(net), "--read-only",
             # exec: compiled code in /tmp must load (see the R runner; #568)
             "--tmpfs", "/tmp:exec",
             "--user", .repro_docker_uid(),
             "--cap-drop", "ALL",
             "--security-opt", "no-new-privileges",
             "--pids-limit", "512",
             .repro_docker_resource_args(),
             "-w", .repro_docker_workdir(row$run_dir, sandbox_root),
             # PWD as a shell would set it: a Hydra or OmegaConf setting ${oc.env:PWD}
             # stopped three scripts of 10.1111/2041-210X.14007 (#568)
             "-e", paste0("PWD=", .repro_docker_workdir(row$run_dir, sandbox_root)),
             "-v", .repro_docker_bind(sandbox_root, "/sandbox"),
             # the container is read-only apart from /tmp, so caches go there: Numba
             # stopped with "cannot cache function" (#568, item 19). There is no
             # screen, so plots and windows must not ask for one.
             "-e", "HOME=/tmp", "-e", "NUMBA_CACHE_DIR=/tmp/numba", "-e", "MPLCONFIGDIR=/tmp/matplotlib",
             "-e", "XDG_CACHE_HOME=/tmp/.cache", "-e", "MPLBACKEND=Agg", "-e", "QT_QPA_PLATFORM=offscreen")
    # writable, so a package can keep data in its own folder, as in R (#575, item 8)
    if (!is.null(lib_dir_norm))
      args <- c(args, "-v", .repro_docker_lib_mount(lib_dir_norm, "/pylib", image = image))
    # the repository's own modules first, then what was installed (see
    # .repro_py_module_folders())
    own <- if ("module_folders" %in% names(row)) row$module_folders else NA_character_
    own <- if (!is.na(own) && nzchar(own)) strsplit(own, "\n", fixed = TRUE)[[1]] else character(0)
    py_path <- c(if (length(own)) ifelse(own == ".", "/sandbox", paste0("/sandbox/", own)),
                 if (!is.null(lib_dir_norm)) "/pylib")
    if (length(py_path)) args <- c(args, "-e", paste0("PYTHONPATH=", paste(py_path, collapse = ":")))
    args <- c(args, image, .repro_docker_counted_cmd(c("python", container_script), net))
    # kept for the environment element of the output (R/provenance.R)
    .repro_prov_note_docker("python_run", args, image)

    out_file <- tempfile(fileext = ".out")
    err_file <- tempfile(fileext = ".err")
    t0 <- Sys.time()
    clock$started <- t0
    watched <- .repro_docker_run_watched(args, container_name, timeout, out_file, err_file,
                                         sandbox_root, net)
    res <- watched$res
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    clock$ended <- Sys.time()
    clock$status <- .repro_exit_status(res)

    is_timeout <- (inherits(res, "condition") &&
      grepl("timed? ?out", conditionMessage(res), ignore.case = TRUE)) ||
      (is.list(res) && isTRUE(res$timeout))
    if (is_timeout) .repro_docker_stop(container_name)

    read_cap <- function(f) if (file.exists(f))
      paste(.utf8_lines(readLines(f, warn = FALSE)), collapse = "\n") else ""
    so <- read_cap(out_file); se <- read_cap(err_file)
    unlink(c(out_file, err_file))

    message("[repro/py-docker]   <- '", fn, "' done in ", round(elapsed, 1), "s")

    # stopped for what it downloaded, with the internet on
    if (!is.na(watched$stopped))
      return(data.frame(file_name = fn, outcome = "download_too_large", error = watched$stopped,
                        error_type = NA_character_, undefined_var = NA_character_,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(NULL)))

    if (inherits(res, "condition")) {
      msg <- conditionMessage(res)
      etype <- if (is_timeout) "timeout" else "runtime"
      outc <- if (is_timeout) "timed_out" else "errored"
      # stopped by the time left for all scripts, not its own limit (#581)
      if (is_timeout && isTRUE(cut_by_deadline)) etype <- "deadline"
      return(data.frame(file_name = fn, outcome = outc, error = msg,
                        error_type = etype, undefined_var = NA_character_,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(NULL)))
    }
    if (isTRUE(res$timeout)) {
      return(data.frame(file_name = fn, outcome = "timed_out",
                        error = .repro_timeout_text(timeout, watched),
                        error_type = if (isTRUE(cut_by_deadline)) "deadline" else "timeout", undefined_var = NA_character_,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(NULL)))
    }
    if (res$status != 0) {
      # stopped for using more memory than the limit (#568; see .repro_oom_text())
      se <- paste0(se, .repro_oom_text(res$status))
      err_lines <- strsplit(se, "\n", fixed = TRUE)[[1]]
      err_lines <- err_lines[nzchar(trimws(err_lines))]
      last_line <- if (length(err_lines)) err_lines[length(err_lines)] else se
      error_type <- sub("^([A-Za-z_][A-Za-z0-9_.]*Error)\\s*:.*$", "\\1",
                        last_line, perl = TRUE)
      if (identical(error_type, last_line)) error_type <- NA_character_
      undefined_var <- if (!is.na(error_type) && error_type == "NameError")
        sub(".*name ['\"]([^'\"]+)['\"] is not defined.*", "\\1", last_line,
           perl = TRUE) else NA_character_
      if (identical(undefined_var, last_line)) undefined_var <- NA_character_

      # with or without quotes: Python 2 writes "No module named librosa"
      # (10.1111/2041-210X.13114; #568)
      nomod_pat <- "No module named ['\"]?([A-Za-z0-9_.]+)['\"]?"
      nomod_src <- if (grepl(nomod_pat, se)) se else NA_character_
      nomod_var <- if (!is.na(nomod_src))
        sub(paste0(".*", nomod_pat, ".*"), "\\1",
            regmatches(nomod_src, regexpr(nomod_pat, nomod_src))) else NA_character_
      dep_unavailable <- !is.na(nomod_var) && .repro_py_pip_name(nomod_var) %in% failed_deps

      etype <- if (dep_unavailable) "dependency_unavailable"
               else if (!is.na(undefined_var)) "undefined_variable"
               else error_type %||% "runtime"
      outc <- if (dep_unavailable) "dependency_unavailable" else "errored"
      return(data.frame(file_name = fn, outcome = outc, error = last_line,
                        error_type = etype, undefined_var = undefined_var,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(NULL)))
    }
    data.frame(file_name = fn, outcome = "ran_ok", error = "",
              error_type = NA_character_, undefined_var = NA_character_,
              stdout = so, stderr = se, elapsed = elapsed) |>
      dplyr::mutate(script_lines = list(exec_lines), captures = list(NULL))
  }
  rows <- lapply(ordered_names, function(fn) {
    rm(list = ls(clock), envir = clock)
    .repro_add_run_clock(run_one(fn), clock)
  })
  .repro_add_run_clock(dplyr::bind_rows(rows))
}
