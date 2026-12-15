# The Docker execution backend for reproducibility_check(execute = TRUE,
# sandbox = "docker"). Same idea as repro_install_deps()/repro_run_scripts()
# (R/reproducibility_check.R) -- install the paper's declared dependencies,
# then run each script in order -- but INSIDE a container instead of a
# callr subprocess on the host, so the code cannot touch the host filesystem
# or network. See those functions' own roxygen for what callr isolates (a
# crash, not the filesystem/network) and why that is not enough for running
# untrusted downloaded code; this backend is the actual sandbox.
#
# Two-phase container use, because a single always-network-off container
# cannot install.packages() from CRAN:
#   1. INSTALL phase: `docker run` with default networking (so CRAN/GitHub
#      are reachable) but still non-root + dropped capabilities (a package's
#      configure/.onLoad code is as much "running someone else's code" as the
#      run phase is), writing into a library on a MOUNTED HOST DIRECTORY so
#      it survives into phase 2 (the container itself is --rm'd after each
#      run).
#   2. RUN phase: `docker run --network none --read-only --user <non-root>`
#      per script, with the materialised sandbox and the (already-populated)
#      library both mounted, so the script can read/write only inside the
#      sandbox and cannot reach the network at all.
#
# The library is mounted at /rlib, NOT /lib: an empty host directory bind-
# mounted over the container's own /lib shadows its real shared libraries
# (ld.so, libc, ...), so even `Rscript` itself fails to start with a
# misleading "exec .../Rscript: no such file or directory" -- confirmed
# against a real Docker Desktop run before this was caught. /rlib is not a
# path any Linux base image reserves.
#
# Both phases run as a non-root uid/gid (see .repro_docker_uid()): the image
# itself is root by default (confirmed against rocker/r-ver:latest), and a
# container escape as root is a strictly worse outcome than as an
# unprivileged uid.

#' Is Docker available and running?
#'
#' Checks `docker info` succeeds, so a caller can fail early and clearly
#' (before materialising anything) rather than partway through a batch of
#' papers with a cryptic `docker run` error. Used as the guard for
#' `sandbox = "docker"` the same way `requireNamespace("callr", ...)` guards
#' the process backend.
#'
#' @returns a list `ok` (logical) and `msg` (character, empty on success —
#'   otherwise a human-readable reason, e.g. Docker not installed, the
#'   daemon not running, or the daemon too busy to answer)
#' @export
#' @examples
#' \donttest{
#' # can wait up to 105 seconds for a busy Docker
#' repro_docker_available()$ok
#' }
repro_docker_available <- function() {
  bin <- tryCatch(Sys.which("docker"), error = function(e) "")
  if (!nzchar(bin))
    return(list(ok = FALSE, msg = "the 'docker' command was not found on PATH. Install Docker Desktop (https://www.docker.com/products/docker-desktop/) and ensure it is running."))
  if (!requireNamespace("processx", quietly = TRUE))
    return(list(ok = FALSE, msg = "the 'processx' package is required for sandbox = \"docker\"."))
  # A running Docker can be slow to answer while other containers are busy, so
  # only a late answer earns another, longer try (GitHub issue #560).
  for (wait in c(15, 30, 60)) {
    res <- tryCatch(
      processx::run("docker", c("info"), error_on_status = FALSE, timeout = wait),
      error = function(e) NULL)
    if (is.null(res) || !isTRUE(res$timeout)) break
  }
  if (!is.null(res) && isTRUE(res$timeout))
    return(list(ok = FALSE, msg = "Docker did not answer within 60 seconds, after two shorter tries. It may be busy; try again when it has less to do."))
  if (is.null(res) || res$status != 0)
    return(list(ok = FALSE, msg = "Docker does not appear to be running. Start Docker Desktop and try again."))
  list(ok = TRUE, msg = "")
}

# The non-root user and group (uid:gid) every docker run in this backend uses.
# On Linux it is the user running R: a folder R makes there may be written only
# by the user who owns it, so the image's own user (1000:1000) was refused in
# the folders it shares with R ("cannot open file '/sandbox/.install_status':
# Permission denied", on GitHub's Linux machine, where R runs as user 1001).
# Files the container writes then belong to the user running R, who can read
# and delete them. Docker Desktop (Windows, macOS) shares folders without that
# rule, so there it stays 1000:1000. When R runs as root, the containers still
# do not: they run as 1000:1000, and the folders are opened to them
# (.repro_docker_share()). options(metacheck.docker_user = "uid:gid") sets it.
.repro_docker_user_cache <- new.env(parent = emptyenv())
.repro_docker_uid <- function() {
  opt <- getOption("metacheck.docker_user")
  if (!is.null(opt)) return(as.character(opt))
  if (!identical(Sys.info()[["sysname"]], "Linux")) return("1000:1000")
  if (is.null(.repro_docker_user_cache$user)) {
    ids <- tryCatch(c(system2("id", "-u", stdout = TRUE, stderr = FALSE),
                      system2("id", "-g", stdout = TRUE, stderr = FALSE)),
                    error = function(e) character(0), warning = function(w) character(0))
    ok <- length(ids) == 2 && all(grepl("^[0-9]+$", ids)) && ids[1] != "0"
    .repro_docker_user_cache$user <- if (ok) paste(ids, collapse = ":") else "1000:1000"
  }
  .repro_docker_user_cache$user
}

# Opens a folder that a container writes in to the container's user, when that
# user is not the one running R on Linux (R runs as root, or
# options(metacheck.docker_user) names another user): every folder in it may
# then be written by anyone, and every file read and written, so a script can
# also replace a file of the deposit. Symbolic links are left alone, so a link
# in a deposit cannot open a folder outside it. R's temporary folder, which
# holds these folders, can still be entered only by the user running R.
.repro_docker_share <- function(dir) {
  if (!identical(Sys.info()[["sysname"]], "Linux") || !dir.exists(dir)) return(invisible(dir))
  own <- tryCatch(paste(system2("id", "-u", stdout = TRUE, stderr = FALSE),
                        system2("id", "-g", stdout = TRUE, stderr = FALSE), sep = ":"),
                  error = function(e) "", warning = function(w) "")
  if (identical(own, .repro_docker_uid())) return(invisible(dir))
  paths <- c(dir, list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE,
                             include.dirs = TRUE, no.. = TRUE))
  paths <- paths[!nzchar(Sys.readlink(paths))]
  is_dir <- dir.exists(paths)
  open_mode <- as.octmode(ifelse(is_dir, "777", "666"))
  Sys.chmod(paths, file.mode(paths) | open_mode, use_umask = FALSE)
  invisible(dir)
}

# The `-v` argument that mounts a folder of R's at `target` for the container to
# write in, opened to the container's user first (.repro_docker_share()).
.repro_docker_bind <- function(dir, target) {
  .repro_docker_share(dir)
  paste0(dir, ":", target)
}

# The `-v` argument that mounts a package library at `target` (/rlib, /pylib).
# The library is a Docker volume, not the host folder `lib_dir` itself (#568): a
# Windows drive does not tell file names apart by case, so INLA, whose help files
# include names that differ only in capitals, failed with "cannot create regular
# file ... File exists" (10.1111/1365-2435.14173, 18 scripts; the baseline run too);
# an exFAT drive also refuses Linux file permissions and stores every small file
# in a 1 MB block. The volume is named after `lib_dir`, made on first use and owned
# by the user the containers run as; .repro_docker_lib_remove() removes it. The
# option `metacheck.docker_lib_volume = FALSE` mounts the host folder, as before.
.repro_docker_lib_volume_name <- function(lib_dir) {
  p <- gsub("\\\\", "/", normalizePath(lib_dir, mustWork = FALSE))
  paste0("metacheck_lib_", gsub("[^A-Za-z0-9_.-]", "", paste0(basename(dirname(p)), "_", basename(p))))
}

.repro_docker_lib_mount <- function(lib_dir, target, read_only = FALSE, image = NULL) {
  ro <- if (read_only) ":ro" else ""
  if (isFALSE(getOption("metacheck.docker_lib_volume", TRUE))) {
    if (!read_only) .repro_docker_share(lib_dir)
    return(paste0(normalizePath(lib_dir, mustWork = FALSE), ":", target, ro))
  }
  vol <- .repro_docker_lib_volume_name(lib_dir)
  have <- tryCatch(processx::run("docker", c("volume", "inspect", vol), error_on_status = FALSE)$status == 0,
                   error = function(e) FALSE)
  if (!have && !read_only && !is.null(image)) {
    processx::run("docker", c("volume", "create", vol), error_on_status = FALSE)
    processx::run("docker", c("run", "--rm", "--network", "none", "-v", paste0(vol, ":/v"), image,
                              "chown", .repro_docker_uid(), "/v"), error_on_status = FALSE)
  }
  paste0(vol, ":", target, ro)
}

.repro_docker_lib_remove <- function(lib_dir) {
  if (isFALSE(getOption("metacheck.docker_lib_volume", TRUE))) return(invisible(NULL))
  tryCatch(processx::run("docker", c("volume", "rm", "-f", .repro_docker_lib_volume_name(lib_dir)),
                         error_on_status = FALSE), error = function(e) NULL)
  invisible(NULL)
}

# A unique container name for one docker run, so it can be `docker stop`ped
# by name afterwards if needed (see .repro_docker_stop() and its call sites
# below -- GitHub issue #417). Built from tempfile()'s own randomness
# (already used throughout this file for sandbox/results paths) rather than
# adding a uuid dependency; "docker" itself only allows
# [a-zA-Z0-9][a-zA-Z0-9_.-]* in a container name, so non-alphanumeric
# characters from the temp path are stripped rather than escaped.
.repro_docker_container_name <- function() {
  raw <- basename(tempfile("repro_"))
  paste0("repro_", gsub("[^a-zA-Z0-9_.-]", "", raw))
}

# Best-effort `docker stop` on a container BY NAME, for the case
# processx::run(..., timeout = ...) reports a timeout: that only kills the
# host-side `docker run` CLI process (confirmed directly: a `docker run`
# killed via a processx timeout leaves its container `Up` and burning CPU
# indefinitely -- the CLI dying is not something the container's own process
# tree is listening for), never the container itself. `--rm` alone does not
# help either: it removes the container on ITS OWN exit, which a
# `docker stop` still triggers -- see this function's own use immediately
# after a detected timeout, below. Errors here are swallowed (best-effort,
# not resignalled as the run's own failure): the run has already been
# recorded as `timed_out` regardless of whether the stop itself succeeds,
# and a stop failing (e.g. the container happened to exit on its own between
# the timeout firing and this call) must not mask that already-correct
# result with a second, unrelated error.
.repro_docker_stop <- function(name, timeout = 30) {
  tryCatch(
    processx::run("docker", c("stop", "--time", "5", name),
                  error_on_status = FALSE, timeout = timeout),
    error = function(e) NULL)
  invisible(NULL)
}

# `--cpus`/`--memory` args for a docker run, from whatever
# reproducibility_check()'s batch dispatcher (workers > 1 — see
# .reproducibility_check_batch() in inst/modules/reproducibility_check.R) set
# via the `metacheck.docker_resource_limits` option, so N concurrent
# containers cannot collectively exceed the host. A single-paper,
# sequential call (workers = 1, the default, or reproducibility_check()
# called directly rather than through the batch path) never sets this option,
# so there is no limit on the processors or memory of the container.
#
# `--ulimit core=1` is always there: when R crashes in a container on Windows,
# WSL writes a file of about 2.5 GB to the user's temp folder. Ten crashing
# scripts filled a disk. A limit of 0 does not stop WSL (confirmed directly);
# the kernel only leaves out the file for a limit of 1.
# The lines of an install's output that say why a package did not install: an
# "ERROR:" line that names it ("ERROR: dependencies 'rgdal', 'rgeos' are not
# available for package 'ellipsenm'"), and the errors in its own part of the
# output, from "installing *source* package 'pkg'" to the next package (a
# compiler's "fatal error: zlib.h: No such file or directory"). "" when none.
.repro_install_error_lines <- function(txt, pkg) {
  l <- strsplit(txt %||% "", "\n", fixed = TRUE)[[1]]
  if (!length(l) || is.na(pkg) || !nzchar(pkg)) return("")
  q <- .regex_escape(pkg)   # the [...] class used here escaped nothing (#597)
  # "... for package 'pkg'": the package that failed, not one it needs
  named <- grep(paste0("^ERROR: .*package ['\u2018\"]", q, "['\u2019\"]"), l, value = TRUE, perl = TRUE)
  start <- grep(paste0("installing \\*source\\* package ['\u2018\"]", q, "['\u2019\"]"), l, perl = TRUE)
  own <- character(0)
  # from the last section backwards: the last can be the current version's
  # build that worked, after the recorded version's that did not (#652)
  nxt <- grep("^\\* (installing|DONE)", l)
  for (s in rev(start)) {
    e <- c(nxt[nxt > s], length(l) + 1L)[1] - 1L
    # the compiler's errors; an "ERROR:" line counts only when it names this package (above)
    sect <- l[s:e]
    own <- sect[grepl("fatal error|error: ", sect) & !grepl("^ERROR: ", sect)]
    if (length(own)) break
  }
  out <- unique(trimws(c(named, own)))
  if (!length(out)) return("")
  substr(paste(utils::head(out, 4), collapse = " | "), 1, 500)
}

# The note added to a script's error output when its container was stopped for
# using more memory than the limit: Docker gives the process the exit status 137,
# and the script ends without a message. In 10.1111/2041-210X.14359 nimble's C++
# compiler went over 3 GB, and three scripts read as failures with no message and
# the reason "other" (#568). NULL when no memory limit is set.
.repro_oom_text <- function(status) {
  limits <- getOption("metacheck.docker_resource_limits")
  if (!identical(suppressWarnings(as.integer(status)), 137L) || is.null(limits$memory_gb)) return(NULL)
  sprintf(paste0("\n[reproducibility_check] The script was stopped for using more than the memory ",
                 "limit of %s GB that each script has here; this says nothing about the code."),
          format(limits$memory_gb))
}

# Whether a script's output shows that it, or a program it started, ran out of
# memory. A compiler that runs out is stopped on its own, and R carries on:
# in 10.1111/1365-2435.14319 compiling a Stan model ended with "g++: fatal error:
# Killed signal terminated program cc1plus", and the script then failed on sink()
# (#578, item 8). Also R's own "cannot allocate vector of size", C++'s
# std::bad_alloc, Python's MemoryError, and the note of .repro_oom_text().
.repro_out_of_memory <- function(txt) {
  grepl(paste0("Killed signal terminated program|cannot allocate vector of size|std::bad_alloc|",
               "(?m)^\\s*MemoryError\\b|was stopped for using more than the memory limit"),
        ifelse(is.na(txt), "", txt), perl = TRUE)
}

# The memory each script may use here, as text ("4 GB"), or NA when no limit is set.
.repro_memory_limit_text <- function() {
  gb <- getOption("metacheck.docker_resource_limits")$memory_gb
  if (is.null(gb)) NA_character_ else paste(format(gb), "GB")
}

.repro_docker_resource_args <- function() {
  no_crash_file <- c("--ulimit", "core=1")
  limits <- getOption("metacheck.docker_resource_limits")
  if (is.null(limits)) return(no_crash_file)
  c(no_crash_file, "--cpus", as.character(limits$cpus),
    "--memory", paste0(limits$memory_gb, "g"))
}

# The limits on what scripts download when the internet is on during a run (#568,
# item 21): the module's own max_file_size and max_download_size, in MB, as for the
# files of the repository, and what the paper's scripts received so far, which all
# of them share. NULL when the internet is off.
.repro_download_limits <- function(internet = FALSE, max_file_size = 100, max_download_size = 500) {
  if (!isTRUE(internet)) return(NULL)
  used <- new.env()
  used$bytes <- 0
  list(max_file = (max_file_size %||% Inf) * 1024^2,
       max_total = (max_download_size %||% Inf) * 1024^2, used = used)
}

# `docker run` arguments for the network: off, unless the internet is on.
.repro_docker_network_args <- function(net) {
  if (is.null(net)) c("--network", "none") else character(0)
}

# The command a container runs, with the internet on: it first marks its start in
# /tmp, so a file is known to be new, and at the end writes what it received to the
# sandbox, so a script that ends between two checks is still counted. The command's
# own exit status is kept.
.repro_docker_counted_cmd <- function(cmd, net) {
  if (is.null(net)) return(cmd)
  c("sh", "-c", paste0('touch /tmp/.repro_t0; "$@"; s=$?; ',
                       'cat /sys/class/net/eth0/statistics/rx_bytes > /sandbox/.repro_received 2>/dev/null; exit $s'),
    "sh", cmd)
}

# What a running container has received over the network, in bytes, and, once that
# is at least `max_file`, the first file of at least that size that appeared in the
# sandbox or /tmp since the script started. NA when the container could not be asked.
.repro_docker_received <- function(name, max_file = Inf) {
  find <- if (is.finite(max_file))
    sprintf(paste0('; [ "$r" -ge %.0f ] && find /sandbox /tmp -type f -newer /tmp/.repro_t0 ',
                   '-size +%.0fk -printf "%%s %%p\\n" 2>/dev/null | head -n 1'),
            max_file, floor(max_file / 1024)) else ""
  res <- tryCatch(processx::run("docker", c("exec", name, "sh", "-c",
                    paste0("r=$(cat /sys/class/net/eth0/statistics/rx_bytes); echo $r", find)),
                    error_on_status = FALSE, timeout = 20),
                  error = function(e) NULL)
  out <- if (is.null(res)) character(0) else strsplit(trimws(res$stdout), "\n", fixed = TRUE)[[1]]
  bytes <- suppressWarnings(as.numeric(out[1]))
  big <- if (length(out) > 1) regmatches(out[2], regexec("^(\\d+) (.+)$", out[2]))[[1]] else character(0)
  list(bytes = if (length(bytes) && !is.na(bytes)) bytes else NA_real_,
       file = if (length(big) == 3) big[3] else NA_character_,
       file_bytes = if (length(big) == 3) as.numeric(big[2]) else NA_real_)
}

.repro_mb <- function(bytes) format(round(bytes / 1024^2, 1), big.mark = ",")

# The error of a script that ran out of time, which names a download that was still
# coming in (see .repro_docker_run_watched()).
.repro_timeout_text <- function(timeout, watched = NULL) {
  paste0("timed out after ", round(timeout), "s",
         if (isTRUE(watched$arriving))
           sprintf(" while a download was still arriving (%s MB received)", .repro_mb(watched$received)))
}

# Run a `docker run` and wait for it. With the internet off (`net` NULL) this is
# processx::run(). With it on, the container is checked every two seconds (a check
# takes about 0.15 seconds), and
# stopped when the paper's scripts together have downloaded more than
# max_download_size, or a file larger than max_file_size has appeared (#568, item
# 21), as the repository's own files are limited. A download that ends between two
# checks is still counted towards the total, so a later script is stopped.
# `arriving` says whether data was still coming in when the time ran out, so a slow
# download is named as the reason.
# Pure lexical path normalization (collapses '.' and '..' segments even when
# the target does not exist, unlike normalizePath(mustWork = FALSE)).
.repro_norm_lexical_path <- function(path) {
  p <- gsub("\\\\", "/", path)
  prefix <- ""
  if (grepl("^[A-Za-z]:/", p)) {
    prefix <- substr(p, 1L, 3L)
    p <- substr(p, 4L, nchar(p))
  } else if (startsWith(p, "/")) {
    prefix <- "/"
    p <- sub("^/+", "", p)
  }
  parts <- strsplit(p, "/", fixed = TRUE)[[1L]]
  stack <- character(0)
  for (seg in parts) {
    if (!nzchar(seg) || identical(seg, ".")) next
    if (identical(seg, "..")) {
      if (length(stack) > 0L) stack <- stack[-length(stack)]
    } else {
      stack <- c(stack, seg)
    }
  }
  paste0(prefix, paste(stack, collapse = "/"))
}

# Remove escaping symlinks and FIFOs/sockets left inside a bind-mounted sandbox
# directory after a container exits, so host-side readers (capture/results/
# provenance/cleanup) never follow a symlink outside `sandbox_root` or block on
# a named pipe created by untrusted code (D62).
.repro_sanitize_sandbox <- function(sandbox_root) {
  if (is.null(sandbox_root) || !nzchar(sandbox_root) || !dir.exists(sandbox_root)) {
    return(invisible(character(0)))
  }
  root_norm <- normalizePath(sandbox_root, winslash = "/", mustWork = TRUE)
  root_clean <- sub("/+$", "", root_norm)
  root_prefix <- paste0(root_clean, "/")
  removed <- character(0)

  # Remove FIFOs and sockets without following symlinks (Unix only; R's
  # file.info() exposes only permission bits, not S_IFMT). Delete directly via
  # `find ... -print -delete` so host-side R never splits filenames on newlines
  # or expands globs/tildes in unlink() (D62).
  if (!identical(Sys.info()[["sysname"]], "Windows") && nzchar(Sys.which("find"))) {
    found <- if (requireNamespace("processx", quietly = TRUE)) {
      res <- tryCatch(
        processx::run("find", c(root_norm, "-mindepth", "1", "(", "-type", "p", "-o", "-type", "s", ")", "-print", "-delete"),
                      error_on_status = FALSE),
        error = function(e) NULL
      )
      if (!is.null(res) && nzchar(res$stdout %||% "")) {
        strsplit(res$stdout, "\n", fixed = TRUE)[[1L]]
      } else character(0)
    } else {
      c(
        tryCatch(system2("find", c(shQuote(root_norm), "-mindepth", "1", "-type", "p", "-print", "-delete"),
                         stdout = TRUE, stderr = FALSE), error = function(e) character(0)),
        tryCatch(system2("find", c(shQuote(root_norm), "-mindepth", "1", "-type", "s", "-print", "-delete"),
                         stdout = TRUE, stderr = FALSE), error = function(e) character(0))
      )
    }
    found <- found[nzchar(found)]
    if (length(found)) removed <- c(removed, found)
  }

  # Walk directories level-by-level without following directory symlinks
  # (list.files(recursive = TRUE) follows directory symlinks on Unix).
  queue <- root_norm
  while (length(queue) > 0L) {
    dir <- queue[[1L]]
    queue <- queue[-1L]
    entries <- list.files(dir, all.files = TRUE, full.names = TRUE, no.. = TRUE)
    if (!length(entries)) next
    links <- Sys.readlink(entries)
    is_link <- !is.na(links) & nzchar(links)
    for (idx in which(is_link)) {
      p <- entries[[idx]]
      target <- links[[idx]]
      cand <- if (grepl("^(/|[A-Za-z]:[/\\\\])", target)) target else file.path(dirname(p), target)
      resolved <- normalizePath(cand, winslash = "/", mustWork = FALSE)
      lex <- .repro_norm_lexical_path(resolved)
      inside <- !is.na(resolved) && !is.na(lex) &&
        (identical(lex, root_clean) || startsWith(lex, root_prefix)) &&
        !grepl("(^|/)\\.\\.(/|$)", lex)
      if (!inside) {
        unlink(p, expand = FALSE)
        removed <- c(removed, p)
      }
    }
    real_entries <- entries[!is_link]
    if (length(real_entries)) {
      sub_dirs <- real_entries[dir.exists(real_entries)]
      if (length(sub_dirs)) queue <- c(queue, sub_dirs)
    }
  }
  invisible(removed)
}

.repro_docker_run_watched <- function(args, name, timeout, stdout, stderr, sandbox_root, net = NULL) {
  container_done <- FALSE
  on.exit({
    if (!container_done) .repro_docker_stop(name)
    .repro_sanitize_sandbox(sandbox_root)
  }, add = TRUE)
  if (is.null(net)) {
    res <- tryCatch(
      processx::run("docker", args, error_on_status = FALSE, timeout = timeout,
                    stdout = stdout, stderr = stderr),
      error = function(e) e
    )
    is_timeout <- (inherits(res, "condition") && isTRUE(attr(res, "timeout") %||%
      grepl("timed? ?out", conditionMessage(res), ignore.case = TRUE))) ||
      (is.list(res) && isTRUE(res$timeout))
    if (is_timeout) .repro_docker_stop(name)
    container_done <- TRUE
    return(list(res = res, stopped = NA_character_, arriving = FALSE))
  }

  received_file <- file.path(sandbox_root, ".repro_received")
  unlink(received_file, expand = FALSE)
  p <- tryCatch(processx::process$new("docker", args, stdout = stdout, stderr = stderr),
                error = function(e) e)
  if (inherits(p, "condition")) {
    container_done <- TRUE
    return(list(res = p, stopped = NA_character_, arriving = FALSE))
  }
  t0 <- Sys.time()
  before <- net$used$bytes
  rx <- 0
  rx_prev <- 0
  stopped <- NA_character_
  timed_out <- FALSE
  repeat {
    left <- timeout - as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (left <= 0) { timed_out <- TRUE; break }
    p$wait(as.integer(ceiling(min(2, left) * 1000)))
    if (!p$is_alive()) break
    seen <- .repro_docker_received(name, net$max_file)
    if (is.na(seen$bytes)) next
    rx_prev <- rx
    rx <- seen$bytes
    # Stopped for the total: the script whose download took the paper's scripts
    # over the limit, or a later script while it downloads (more than 64 KB since
    # the check before, as for `arriving`). A script that starts after the limit
    # was reached was stopped at its first check whatever it did, and lost its own
    # outcome (#593: 17 scripts in 4 BES papers, which stopped on a missing
    # package or file within seconds).
    over <- before + rx > net$max_total
    if (over && (before + rx_prev <= net$max_total || rx - rx_prev > 64 * 1024)) {
      stopped <- sprintf(paste0("stopped: the paper's scripts downloaded %s MB, more than the limit ",
                                "of %s MB (max_download_size)"),
                         .repro_mb(before + rx), .repro_mb(net$max_total))
      break
    }
    if (!is.na(seen$file)) {
      stopped <- sprintf(paste0("stopped: it downloaded %s, a file of %s MB, more than the limit ",
                                "of %s MB per file (max_file_size)"),
                         sub("^/sandbox/", "", seen$file), .repro_mb(seen$file_bytes),
                         .repro_mb(net$max_file))
      break
    }
  }
  if (timed_out || !is.na(stopped)) {
    .repro_docker_stop(name)
    p$wait(10000)
    if (p$is_alive()) p$kill()
  }
  container_done <- TRUE
  if (file.exists(received_file)) {
    final <- suppressWarnings(as.numeric(readLines(received_file, warn = FALSE)[1]))
    if (length(final) && !is.na(final)) rx <- max(rx, final)
    unlink(received_file)
  }
  net$used$bytes <- before + rx
  res <- if (timed_out) list(status = NA_integer_, timeout = TRUE) else
    list(status = p$get_exit_status() %||% NA_integer_, timeout = FALSE)
  # more than 64 KB since the check before: data was still coming in
  list(res = res, stopped = stopped, received = rx,
       arriving = timed_out && rx - rx_prev > 64 * 1024)
}

# Whether a run's message comes from Docker itself rather than from the script: a
# script cannot be judged when its container never started. While Docker Desktop
# was down, every script of a paper was recorded as a failing script (#568, item 27).
.repro_docker_failed <- function(txt) {
  grepl(paste0("Error response from daemon|Docker Desktop is unable to start|",
               "Cannot connect to the Docker daemon|failed to connect to the docker API|",
               "error during connect|dockerDesktopLinuxEngine|",
               # Docker lost the container while it ran: three papers' scripts at
               # the same second (#568)
               "error waiting for container"), txt %||% "", ignore.case = TRUE)
}

# Where packages live that are on neither CRAN nor Bioconductor (#568, item 12): a
# GitHub owner/repository, or the address of a repository of packages.
.repro_known_package_places <- function() {
  c(INLA = "https://inla.r-inla-download.org/R/stable",
    NicheMapR = "mrke/NicheMapR", glmmADMB = "bbolker/glmmadmb", rethinking = "rmcelreath/rethinking",
    cmdstanr = "stan-dev/cmdstanr", TwGeos = "SLisovski/TwGeos", GeoLocTools = "SLisovski/GeoLocTools",
    SGAT = "SWotherspoon/SGAT", microclima = "ilyamaclean/microclima", V.PhyloMaker = "jinyizju/V.PhyloMaker",
    metabaR = "metabaRfactory/metabaR", calecopal = "an-bui/calecopal", easyGgplot2 = "kassambara/easyGgplot2",
    ggthemr = "Mikata-Project/ggthemr", BuenColors = "caleblareau/BuenColors", coefplot2 = "palday/coefplot2",
    tess3r = "bcm-uga/TESS3_encho_sen", PAMLr = "KiranLDA/PAMLr", rcoalescence = "thompsonsed/rcoalescence",
    datamodelr = "bergant/datamodelr", biomonitoR = "alexology/biomonitoR", scampr = "ElliotDovers/scampr",
    mapppdr = "CCheCastaldo/mapppdr", riojaPlot = "nsj3/riojaPlot", PCAviz = "NovembreLab/PCAviz",
    methClust = "kkdey/methClust", remake = "richfitz/remake", ascr = "b-steve/ascr",
    dentist = "phylotastic/dentist", Hmsc = "hmsc-r/HMSC", HMSC = "hmsc-r/HMSC")
}

#' The part of the install script for packages that are not on CRAN
#'
#' A second pass after every package has had its turn, since one time limit
#' covers the whole install: first the deposit's own copy of the package, when
#' it has one (see `.repro_deposit_packages()`); then Bioconductor, because the fixed list of
#' `.repro_bioc_packages()` misses many names and some packages moved there,
#' keeping only an old copy in the CRAN Archive; then the latest version in the
#' CRAN Archive, as [.repro_cran_archive_install()] does outside Docker; then a
#' list of known places, R-Forge and R-universe. Two rounds,
#' because a package can need another archived one (#568, items 9 and 11).
#' Runs inside the container, without this package.
#'
#' @returns lines of R code that follow the install loop
#' @keywords internal
.repro_docker_elsewhere_lines <- function() {
  c(
    # This R treats a warning old packages cause as an error, and has dropped
    # Calloc() and the like, so maptools did not compile. Only for this pass.
    r"(makevars <- file.path(tempdir(), "Makevars"))",
    r"(writeLines(c("CFLAGS += -Wno-error=format-security -DCalloc=R_Calloc -DRealloc=R_Realloc -DFree=R_Free", paste0(c("CXXFLAGS", "CXX11FLAGS", "CXX14FLAGS", "CXX17FLAGS", "CXX20FLAGS"), " += -Wno-error=format-security")), makevars))",
    r"(Sys.setenv(R_MAKEVARS_USER = makevars, R_LIBS = paste(.libPaths(), collapse = ":")))",
    r"(retry_rows <- function() which(vapply(out, function(x) !x$installed && identical(x$source, "cran") && grepl("is not available|there is no package called", x$message), logical(1))))",
    # What an install here says, kept: an install that gives only warnings
    # returned as if it had worked, and INLA, from its own repository, failed
    # without a word in 10.1111/1365-2435.14173 (#568)
    r"(last_log <- character(0))",
    r"(logged <- function(expr) withCallingHandlers(expr, warning = function(w) { last_log <<- c(last_log, conditionMessage(w)); invokeRestart("muffleWarning") }, error = function(e) last_log <<- c(last_log, conditionMessage(e))))",
    r"(bioc_known <- NULL)",
    # the deposit's own copy of a package, copied to /sandbox by
    # repro_install_deps_docker() (#588)
    r"(deposit_pkgs <- if (exists(".repro_docker_deposit")) .repro_docker_deposit else character(0))",
    r"(in_elsewhere <- function(pkg, depth = 1) {)",
    # First the deposit: a paper's own package, not on CRAN, that its scripts
    # load (7 papers in the BES run of 0.4.4.27, such as phenotools and TREX)
    r"(  if (pkg %in% names(deposit_pkgs)) {)",
    r"(    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes", lib = lib, quiet = TRUE))",
    r"(    logged(remotes::install_local(deposit_pkgs[[pkg]], lib = lib, upgrade = "never", dependencies = TRUE, quiet = TRUE)))",
    r"(    if (file.exists(file.path(lib, pkg, "DESCRIPTION"))) return("the deposit"))",
    r"(  })",
    r"(  if (is.null(bioc_known)) bioc_known <<- tryCatch({)",
    r"(    if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager", lib = lib, quiet = TRUE))",
    r"(    rownames(utils::available.packages(repos = BiocManager::repositories())))",
    r"(  }, error = function(e) character(0)))",
    # A package on CRAN can need one from Bioconductor, which install.packages()
    # does not find: speaq needs MassSpecWavelet.
    r"(  first_msg <- if (pkg %in% pkgs) paste(out[[match(pkg, pkgs)]]$message) else "")",
    r"(  bioc_needed <- regmatches(first_msg, regexpr("(?<=there is no package called .)[A-Za-z0-9.]+", first_msg, perl = TRUE)))",
    r"(  if (length(bioc_needed) && bioc_needed %in% bioc_known) {)",
    r"(    BiocManager::install(bioc_needed, lib = lib, update = FALSE, ask = FALSE))",
    r"(    return("bioc"))",
    r"(  })",
    r"(  if (pkg %in% bioc_known) {)",
    r"(    BiocManager::install(pkg, lib = lib, update = FALSE, ask = FALSE))",
    r"(    return("bioc"))",
    r"(  })",
    r"(  listing <- suppressWarnings(tryCatch(readLines(paste0("https://cran.r-project.org/src/contrib/Archive/", pkg, "/"), warn = FALSE), error = function(e) character(0))))",
    # rgdal and rgeos compile against sp's header files, which sp dropped in
    # version 2.2 after they left CRAN; 2.1-4 is the last version that has them
    # (#568). The run then loads this sp, from the temporary library.
    r"(  if (pkg %in% c("rgdal", "rgeos") && !file.exists(file.path(lib, "sp", "include", "sp.h"))) {)",
    r"(    sp_src <- file.path(tempdir(), "sp_2.1-4.tar.gz"))",
    r"(    try(utils::download.file("https://cran.r-project.org/src/contrib/Archive/sp/sp_2.1-4.tar.gz", sp_src, quiet = TRUE), silent = TRUE))",
    r"(    if (file.exists(sp_src)) try(install.packages(sp_src, lib = lib, repos = NULL, type = "source", quiet = TRUE), silent = TRUE))",
    r"(  })",
    r"(  hits <- grep(paste0(pkg, "_[0-9][^\"']*\\.tar\\.gz"), listing, value = TRUE))",
    r"(  if (!length(hits)) return(NA_character_))",
    r"(  dates <- sub(".*(\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}).*", "\\1", hits))",
    r"(  latest <- hits[order(dates, decreasing = TRUE)][1])",
    r"(  tarball <- regmatches(latest, regexpr(paste0(pkg, "_[0-9][^\"']*\\.tar\\.gz"), latest)))",
    r"(  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes", lib = lib, quiet = TRUE))",
    r"(  archive_url <- paste0("https://cran.r-project.org/src/contrib/Archive/", pkg, "/", tarball))",
    # A dependency that has left CRAN too is installed from the Archive first: the
    # install takes dependencies from CRAN only, so ggsn, which needs maptools,
    # stopped (10.1111/1365-2435.14195; #568). Read from the package's DESCRIPTION.
    r"(  if (depth < 3) tryCatch({)",
    r"(    tb <- file.path(tempdir(), tarball))",
    r"(    utils::download.file(archive_url, tb, quiet = TRUE))",
    r"(    ex <- file.path(tempdir(), paste0("desc_", pkg)))",
    r"(    utils::untar(tb, files = paste0(pkg, "/DESCRIPTION"), exdir = ex))",
    r"(    dcf <- read.dcf(file.path(ex, pkg, "DESCRIPTION")))",
    r"(    fields <- intersect(c("Depends", "Imports", "LinkingTo"), colnames(dcf)))",
    r"(    needs <- trimws(sub("\\(.*", "", unlist(strsplit(paste(dcf[1, fields], collapse = ","), ",")))))",
    r"(    needs <- setdiff(needs[nzchar(needs)], c("R", rownames(utils::installed.packages(lib.loc = .libPaths())), rownames(utils::available.packages()))))",
    r"(    for (d in needs) tryCatch(in_elsewhere(d, depth + 1), error = function(e) NULL))",
    r"(  }, error = function(e) NULL))",
    r"(  logged(remotes::install_url(archive_url, lib = lib, upgrade = "never", dependencies = TRUE, quiet = TRUE)))",
    r"(  "archive")",
    r"(})",
    # Packages only elsewhere (#568, item 12): a table of known places, then
    # R-universe's search for that exact name. A GitHub tarball needs no token.
    paste0("known_places <- ", deparse1(.repro_known_package_places())),
    r"(rforge <- "https://R-Forge.R-project.org")",
    r"(rforge_known <- NULL)",
    r"(in_known_place <- function(pkg) {)",
    r"(  place <- unname(known_places[pkg]))",
    r"(  if (!is.na(place) && startsWith(place, "https://")) {)",
    r"(    logged(install.packages(pkg, lib = lib, repos = c(place, getOption("repos")), quiet = TRUE)))",
    r"(    return(place))",
    r"(  })",
    r"(  if (!is.na(place)) {)",
    r"(    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes", lib = lib, quiet = TRUE))",
    r"(    logged(remotes::install_url(paste0("https://github.com/", place, "/archive/HEAD.tar.gz"), lib = lib, upgrade = "never", dependencies = TRUE, quiet = TRUE)))",
    r"(    return(paste0("github.com/", place)))",
    r"(  })",
    # R-Forge, a repository of packages that R-universe does not search: in the
    # BES run of 0.4.4.27, countreg (2 papers), gradientForest and extendedForest
    # were found nowhere, and R-Forge has all three
    r"(  if (is.null(rforge_known)) rforge_known <<- tryCatch(rownames(utils::available.packages(repos = rforge, type = "source")), error = function(e) character(0)))",
    r"(  if (pkg %in% rforge_known) {)",
    r"(    logged(install.packages(pkg, lib = lib, repos = c(rforge, getOption("repos")), type = "source", quiet = TRUE)))",
    r"(    return(rforge))",
    r"(  })",
    # a search that fails is not a package R-universe lacks (#389); a bare
    # rocker/r-ver image has no jsonlite, so the search always failed there
    r"(  if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite", lib = lib, quiet = TRUE))",
    r"(  found <- tryCatch(jsonlite::fromJSON(paste0("https://r-universe.dev/api/search?q=", pkg, "&limit=20"))$results, error = function(e) e))",
    r"(  if (inherits(found, "error")) return(paste("the search of R-universe failed:", conditionMessage(found))))",
    r"(  if (is.null(found) || !NROW(found)) return(NA_character_))",
    r"(  who <- found[["_user"]][found$Package == pkg])",
    r"(  if (!length(who)) return(NA_character_))",
    r"(  repo <- paste0("https://", who[1], ".r-universe.dev"))",
    r"(  logged(install.packages(pkg, lib = lib, repos = c(repo, getOption("repos")), quiet = TRUE)))",
    r"(  repo)",
    r"(})",
    r"(for (round in 1:2) for (i in retry_rows()) {)",
    r"(  pkg <- pkgs[i])",
    r"(  writeLines(as.character(i), "/sandbox/.install_status"))",
    r"(  last_log <- character(0))",
    # noted before the attempt, and saved after it: a time limit that stops the
    # attempt leaves the row at the round it was in (#617)
    r"(  out[[i]]$elsewhere <- paste("round", round))",
    r"(  saveRDS(do.call(rbind, out), "/sandbox/.install_results.rds"))",
    r"(  from <- tryCatch(in_elsewhere(pkg), error = function(e) conditionMessage(e)))",
    r"(  usable <- function() file.exists(file.path(lib, pkg, "DESCRIPTION")) && requireNamespace(pkg, quietly = TRUE, lib.loc = lib))",
    # what stopped it is kept, next to the first pass's "not available"
    r"(  tried <- from)",
    r"(  if (!usable()) from <- tryCatch(in_known_place(pkg), error = function(e) conditionMessage(e)))",
    r"(  stopped <- c(tried, from)[!is.na(c(tried, from)) & !c(tried, from) %in% c("bioc", "archive") & !grepl("^https://|^github", c(tried, from))])",
    r"(  if (!usable() && round == 2 && length(stopped)) out[[i]]$message <- paste0(out[[i]]$message, "; also tried elsewhere: ", substr(stopped[1], 1, 300)))",
    r"(  if (!usable() && round == 2 && !length(stopped) && length(last_log)) out[[i]]$message <- paste0(out[[i]]$message, "; installing it from ", c(from, tried)[!is.na(c(from, tried))][1], " failed: ", substr(paste(unique(last_log), collapse = " | "), 1, 400)))",
    # Found in none of the places: the code does not say where the package comes
    # from, which authors can act on (#389). See .repro_classify_install_message().
    r"(  if (!usable() && round == 2 && is.na(tried) && is.na(from)) out[[i]]$message <- paste0(out[[i]]$message, "; found nowhere else: not on Bioconductor, in the CRAN Archive, in our list of known places, on R-Forge or on R-universe"))",
    r"(  if (usable()) {)",
    r"(    out[[i]]$installed <- TRUE)",
    r"(    out[[i]]$message <- "")",
    r"(    out[[i]]$version_installed <- have_version(pkg))",
    r"(    out[[i]]$via_archive <- identical(from, "archive"))",
    r"(    if (identical(from, "bioc")) out[[i]]$source <- "bioc")",
    r"(    if (!from %in% c("bioc", "archive")) { out[[i]]$source <- "elsewhere"; out[[i]]$version_note <- paste0("installed from ", from) })",
    r"(  })",
    r"(  saveRDS(do.call(rbind, out), "/sandbox/.install_results.rds"))",
    r"(})"
  )
}

# The container's working directory for a script's run_dir: /sandbox itself, also
# when run_dir is missing, or a folder below it.
.repro_docker_workdir <- function(run_dir, sandbox_root) {
  if (is.null(run_dir) || is.na(run_dir) || !nzchar(run_dir)) return("/sandbox")
  if (normalizePath(run_dir, mustWork = FALSE) == normalizePath(sandbox_root, mustWork = FALSE)) return("/sandbox")
  .repro_docker_container_path(run_dir, sandbox_root)
}

# A HOST path known to be under sandbox_root -> its path INSIDE the container
# (mounted at /sandbox). Uses substring() on the known prefix length, not a
# regex strip: sandbox_root is a real filesystem path that can contain
# regex-special characters (parens, brackets, braces -- a temp dir name is
# not guaranteed free of them), and escaping every one of those correctly is
# more failure-prone than just slicing off a known-length prefix (confirmed:
# an early regex-based version of this broke on a Windows temp path).
.repro_docker_container_path <- function(host_path, sandbox_root) {
  host_norm <- normalizePath(host_path, mustWork = FALSE)
  root_norm <- normalizePath(sandbox_root, mustWork = FALSE)
  root_norm <- gsub("\\\\", "/", root_norm)
  host_norm <- gsub("\\\\", "/", host_norm)
  root_prefix <- paste0(root_norm, "/")
  rel <- if (startsWith(host_norm, root_prefix))
    substring(host_norm, nchar(root_prefix) + 1L) else
    if (identical(host_norm, root_norm)) "" else basename(host_norm)
  paste0("/sandbox/", rel)
}

#' The pre-built metacheck Docker image
#'
#' `ghcr.io/scienceverse/metacheck_r_large` has the ~750 most common
#' packages found across a corpus scan of real papers' R code already
#' installed, plus JAGS, a JDK, and the GDAL/GEOS/PROJ geospatial stack
#' (see https://github.com/scienceverse/metacheck_docker_reproducibility
#' for the Dockerfile/package list/build instructions -- that repo also
#' publishes a smaller `metacheck_r_small` variant, ~390 packages, seen in
#' at least 3 corpus files, also with JAGS/a JDK but without the geospatial
#' stack), so a run against it needs no install for most papers. (With
#' `install_missing = TRUE` every declared package is still installed.) This is the
#' DEFAULT image (see `.repro_docker_image_for()`'s `use_declared_version`
#' argument) -- pinned to whatever R version it was built against, NOT the
#' paper's own declared version, which is the tradeoff
#' `docker_use_declared_version` on `reproducibility_check()` exists to let
#' a caller opt out of.
#'
#' History: this constant pointed at a single, un-split
#' `ghcr.io/scienceverse/metacheck_r` image until 2026-10, when the
#' `_large`/`_small` split described in the build repo's own README/
#' Dockerfiles was ACTUALLY built and pushed under those names for the
#' first time (confirmed live via `docker pull`, not assumed from the
#' README) -- a prior attempt to point this constant at `metacheck_r_large`
#' earlier that same session had to be reverted because the name did not
#' yet exist on the registry at that time; it does now. If this constant
#' is ever repointed again, confirm with `docker pull` first, not from this
#' file's own README alone -- see that README's own naming-status note for
#' why that verification step matters here specifically.
#' @keywords internal
.repro_docker_default_image <- "ghcr.io/scienceverse/metacheck_r_large:latest"

#' The Docker base image to use for a run
#'
#' By default returns the pre-built [.repro_docker_default_image] regardless
#' of what R version the paper declared -- fast (most dependencies are
#' already installed), but runs against whatever R version that image was
#' built with, not necessarily the paper's own. When `use_declared_version`
#' is TRUE, picks the `rocker/r-ver` tag matching the R version
#' [.code_version_pin_check()] found declared in the paper's repository (an
#' `renv.lock`'s `R.Version`, or a `sessionInfo()` dump's first line — see
#' that function) instead — a bare image with nothing pre-installed, so
#' every dependency is installed from scratch, but it matches the paper's
#' own declared environment. Falls back to bare `rocker/r-ver:latest` (not
#' the pre-built image) when `use_declared_version = TRUE` but nothing was
#' declared, since there is no version to match in that case either way, and
#' silently reusing the pre-built image would defeat the point of asking for
#' version-matching in the first place.
#'
#' @param r_versions character vector of declared R version strings (e.g.
#'   from `.code_version_pin_check()$r_versions`), possibly empty
#' @param use_declared_version if TRUE, use `r_versions` (see above) instead
#'   of the pre-built image. Default FALSE.
#'
#' @returns a single image reference, e.g.
#'   `"ghcr.io/scienceverse/metacheck_r_large:latest"`, `"rocker/r-ver:4.3.1"`, or
#'   `"rocker/r-ver:latest"`
#' @keywords internal
.repro_docker_image_for <- function(r_versions = character(0),
                                    use_declared_version = FALSE) {
  # the option `metacheck.docker_image` names another image, to try one before it is published
  if (!isTRUE(use_declared_version)) return(getOption("metacheck.docker_image", .repro_docker_default_image))

  # Only a clean X.Y[.Z] shape is trusted as a tag -- anything else (embedded
  # whitespace/newlines from a malformed extraction upstream, a version with
  # extra text still attached, an empty string after trimming) falls back to
  # "latest" rather than being spliced into the image reference as-is.
  # Confirmed as a REAL failure mode, not a hypothetical: a corrupted
  # extraction upstream (see .code_version_pin_check()'s sessionInfo scan)
  # once produced the version string "\n4.5.0", which propagated all the way
  # into `docker run`'s image argument as "rocker/r-ver:\n4.5.0" -- an
  # embedded newline inside a single CLI argument, silently breaking EVERY
  # docker run call in the batch with "invalid reference format", with no
  # indication of why. That upstream bug is fixed at its source too, but this
  # function is the last point before the value becomes a shell/Docker
  # argument, so it validates independently rather than trusting any caller.
  clean_pat <- "^[0-9]+\\.[0-9]+(\\.[0-9]+)?$"
  v <- r_versions[!is.na(r_versions) & grepl(clean_pat, trimws(r_versions %||% ""))]
  v <- trimws(v)
  tag <- if (length(v) > 0) v[[1]] else "latest"
  paste0("rocker/r-ver:", tag)
}

# The Ubuntu packages the given R packages, and the packages they depend on,
# need, from Posit's list (the one `pak` and the package manager use): for
# tesseract libtesseract-dev and tesseract-ocr-eng, for sf libgdal-dev and
# three more (#652, point 2; #589). In groups of 40 names, as the address
# carries them. character(0) when none are needed, NULL when the list could
# not be read.
# The list refuses a whole request when it does not know one of its names (a
# Bioconductor package, a package from GitHub): "git2r" alone gave libgit2-dev,
# "git2r" with "limma" nothing, so a paper that installs one such package got
# no system library at all. A refused group is asked again in two halves, down
# to the single name the list does not know, which is left out (#589).
.repro_sysreqs <- function(pkgs, distribution = "ubuntu", release = "24.04") {
  pkgs <- unique(pkgs[!is.na(pkgs) & grepl("^[A-Za-z][A-Za-z0-9.]*$", pkgs)])
  if (!length(pkgs)) return(character(0))
  base <- paste0("https://packagemanager.posit.co/__api__/repos/cran/sysreqs?distribution=", distribution,
                 "&release=", release)
  ask <- function(group) {
    ans <- .repro_sysreqs_fetch(paste0(base, paste0("&pkgname=", group, collapse = "")))
    if (is.null(ans)) return(NULL)
    if (!isTRUE(ans$unknown)) return(ans$packages)
    if (length(group) == 1) return(character(0))
    half <- seq_len(length(group) %/% 2)
    first <- ask(group[half])
    if (is.null(first)) return(NULL)
    second <- ask(group[-half])
    if (is.null(second)) return(NULL)
    c(first, second)
  }
  out <- character(0)
  for (group in split(pkgs, ceiling(seq_along(pkgs) / 40))) {
    got <- ask(group)
    if (is.null(got)) return(NULL)
    out <- c(out, got)
  }
  unique(out[grepl("^[a-z0-9][a-z0-9.+-]*$", out)])
}

# One request to Posit's list of system requirements: list(packages, unknown),
# `packages` the Ubuntu packages it names, `unknown` TRUE when it refused the
# request because it does not know one of the names ("unrecognized package
# id"). NULL when the list could not be read (no connection, any other answer).
.repro_sysreqs_fetch <- function(url) {
  resp <- tryCatch(.mc_request(url) |>
                     httr2::req_error(is_error = function(resp) FALSE) |>
                     httr2::req_perform(),
                   error = function(e) NULL)
  if (is.null(resp)) return(NULL)
  body <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
  if (httr2::resp_status(resp) != 200L) {
    if (grepl("unrecognized package id", body, fixed = TRUE)) return(list(packages = character(0), unknown = TRUE))
    return(NULL)
  }
  ans <- tryCatch(jsonlite::fromJSON(body, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(ans)) return(NULL)
  list(packages = as.character(unlist(lapply(ans$requirements, function(r) unlist(r$requirements$packages)))),
       unknown = FALSE)
}

# What a Docker image lacks of the Ubuntu packages `debs`: list(os, missing),
# `os` the ID, VERSION_ID and VERSION_CODENAME of its /etc/os-release (named),
# `missing` the packages dpkg does not know as installed. NULL when the image
# could not be asked. One `docker run` without the network, as a user.
.repro_docker_image_lacks <- function(image, debs, timeout = 120) {
  debs <- debs[grepl("^[a-z0-9][a-z0-9.+-]*$", debs)]
  script <- paste0(
    "grep -E '^(ID|VERSION_ID|VERSION_CODENAME)=' /etc/os-release; echo '=='; ",
    "for p in ", paste(debs, collapse = " "), "; do ",
    "dpkg-query -W -f='${Status}' \"$p\" 2>/dev/null | grep -q 'ok installed' || echo \"$p\"; done")
  res <- tryCatch(processx::run("docker", c("run", "--rm", "--network", "none", "--entrypoint", "sh",
                                            "--user", .repro_docker_uid(), image, "-c", script),
                                error_on_status = FALSE, timeout = timeout), error = function(e) NULL)
  if (is.null(res) || !identical(as.integer(res$status), 0L)) return(NULL)
  lines <- strsplit(res$stdout, "\n", fixed = TRUE)[[1]]
  cut <- match("==", lines)
  if (is.na(cut)) return(NULL)
  os_lines <- lines[seq_len(cut - 1L)]
  os <- stats::setNames(gsub("\"", "", sub("^[A-Z_]+=", "", os_lines)), sub("=.*$", "", os_lines))
  list(os = os, missing = trimws(lines[-seq_len(cut)])[nzchar(trimws(lines[-seq_len(cut)]))])
}

# `docker build` of the Dockerfile in `dir` as `tag`; TRUE when it worked. The
# build's output goes to `log` (a file), for the message when it fails.
.repro_docker_build <- function(tag, dir, timeout = 900, log = tempfile(fileext = ".log")) {
  res <- tryCatch(processx::run("docker", c("build", "-t", tag, dir),
                                error_on_status = FALSE, timeout = timeout, stdout = log, stderr = "2>&1"),
                  error = function(e) NULL)
  !is.null(res) && identical(as.integer(res$status), 0L) && !isTRUE(res$timeout)
}

# An image with the system libraries the packages to install need (#652, point
# 2). The bare rocker/r-ver image lacks ImageMagick and Tesseract, and even
# metacheck_r_large lacks tesseract, libgit2 and libjq; every container runs as
# a user without capabilities, so apt cannot run in one, and a library installed
# in the install container is gone before the run. So, before the install, the
# Ubuntu packages Posit's list names for the R packages are compared with what
# the image has, and when any is missing a derived image is built from a
# Dockerfile (FROM image, USER root, apt-get install, USER back), root only inside
# the build, never in a `docker run`. Its tag comes from the Dockerfile's
# content, so a later run with the same needs finds it built. Returns the image
# to use: the derived tag, or `image` itself when nothing is missing, the image
# is not Ubuntu, the list could not be read, or the build failed (then with a
# message; on a server whose guard refuses `docker build`, the run goes on as
# before). With attribute `debs`, the packages added.
.repro_docker_image_with_sysreqs <- function(image, pkgs, timeout = 900) {
  pkgs <- unique(pkgs[!is.na(pkgs)])
  if (!length(pkgs)) return(image)
  probe <- .repro_docker_image_lacks(image, character(0))
  if (is.null(probe) || !identical(unname(probe$os["ID"]), "ubuntu") || is.na(probe$os["VERSION_ID"])) return(image)
  debs <- .repro_sysreqs(pkgs, "ubuntu", unname(probe$os["VERSION_ID"]))
  if (!length(debs)) return(image)
  lacks <- .repro_docker_image_lacks(image, debs)
  if (is.null(lacks) || !length(lacks$missing)) return(image)
  missing <- sort(lacks$missing)
  dir <- tempfile("repro_docker_build_")
  dir.create(dir, recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c(paste("FROM", image),
               "USER root",
               "ENV DEBIAN_FRONTEND=noninteractive",
               paste("RUN apt-get update && apt-get install -y --no-install-recommends", paste(missing, collapse = " "),
                     "&& rm -rf /var/lib/apt/lists/*"),
               paste("USER", .repro_docker_uid())),
             file.path(dir, "Dockerfile"))
  tag <- paste0("metacheck_run_", substr(unname(tools::md5sum(file.path(dir, "Dockerfile"))), 1, 12))
  if (.repro_docker_image_exists(tag)) {
    message("[repro/docker]   Using the image built earlier with ", length(missing), " system librar",
            if (length(missing) == 1) "y" else "ies", " added: ", paste(missing, collapse = ", "))
    return(structure(tag, debs = missing))
  }
  message("[repro/docker]   Adding ", length(missing), " system librar", if (length(missing) == 1) "y" else "ies",
          " to the image for ", paste(utils::head(pkgs, 5), collapse = ", "), if (length(pkgs) > 5) ", ...",
          ": ", paste(missing, collapse = ", "), " ...")
  log <- tempfile(fileext = ".log")
  ok <- .repro_docker_build(tag, dir, timeout = timeout, log = log)
  if (!ok) {
    said <- tryCatch(utils::tail(readLines(log, warn = FALSE), 3), error = function(e) character(0))
    message("[repro/docker]   The image could not be built (", if (length(said)) paste(said, collapse = " | ") else "no output",
            "); the run uses ", image, " as it is.")
    return(image)
  }
  .repro_prov_note_docker("image_build", c("FROM", image, "apt-get", "install", missing), tag)
  structure(tag, debs = missing)
}

# Whether Docker has an image of this name.
.repro_docker_image_exists <- function(tag, timeout = 30) {
  res <- tryCatch(processx::run("docker", c("image", "inspect", tag), error_on_status = FALSE, timeout = timeout),
                  error = function(e) NULL)
  !is.null(res) && identical(as.integer(res$status), 0L)
}

# Removes a derived image (see .repro_docker_image_with_sysreqs()) at the end
# of a run, unless keep_sandbox.
.repro_docker_remove_image <- function(tag, timeout = 60) {
  if (!grepl("^metacheck_run_[0-9a-f]{12}$", tag)) return(invisible(NULL))
  tryCatch(processx::run("docker", c("rmi", "-f", tag), error_on_status = FALSE, timeout = timeout),
           error = function(e) NULL)
  invisible(NULL)
}

# The deposit's own copies of packages the code loads (#588): a folder whose
# DESCRIPTION names the package, or a source tarball <package>_<version>.tar.gz. Of
# several copies of one package, the highest version. In the BES run of 0.4.4.27,
# 7 papers' scripts loaded the paper's own package, which is not on CRAN, and the
# deposit held it, mostly inside the zip of a GitHub release. A named vector of
# paths under `root`, with the package names as names; empty when there are none.
.repro_deposit_packages <- function(root, pkgs) {
  none <- stats::setNames(character(0), character(0))
  pkgs <- unique(pkgs[!is.na(pkgs)])
  if (!length(pkgs) || is.null(root) || !dir.exists(root)) return(none)
  files <- list.files(root, recursive = TRUE, full.names = TRUE)
  desc <- files[basename(files) == "DESCRIPTION"]
  found <- lapply(desc, function(f) {
    d <- tryCatch(read.dcf(f, fields = c("Package", "Version", "Built")), error = function(e) NULL)
    # an installed package (a renv library in the deposit) has "Built", and is
    # no source to install from
    if (is.null(d) || !nrow(d) || is.na(d[1, "Package"]) || !is.na(d[1, "Built"])) return(NULL)
    data.frame(package = trimws(d[1, "Package"]), version = trimws(d[1, "Version"]),
               path = dirname(f))
  })
  tgz_pat <- "^([A-Za-z][A-Za-z0-9.]*)_([0-9][0-9.-]*)\\.tar\\.gz$"
  tgz <- files[grepl(tgz_pat, basename(files))]
  if (length(tgz))
    found <- c(found, list(data.frame(package = sub(tgz_pat, "\\1", basename(tgz)),
                                      version = sub(tgz_pat, "\\2", basename(tgz)), path = tgz)))
  found <- do.call(rbind, found)
  if (is.null(found)) return(none)
  found <- found[found$package %in% pkgs, , drop = FALSE]
  if (!nrow(found)) return(none)
  ver <- suppressWarnings(numeric_version(found$version, strict = FALSE))
  best <- vapply(split(seq_len(nrow(found)), found$package), function(i) {
    v <- ver[i]
    ok <- !is.na(v)
    if (!any(ok)) i[1] else i[ok][which(v[ok] == max(v[ok]))[1]]
  }, integer(1))
  stats::setNames(found$path[best], found$package[best])
}

# Copy the deposit's packages (see .repro_deposit_packages()) into the install's
# own folder, which the container sees as /sandbox: a tarball as it is, a folder
# with only the parts a package install reads, since a paper's own package can be
# the whole deposit, with its data beside it. Returns their places in the
# container, with the package names as names.
.repro_copy_deposit_packages <- function(deposit_pkgs, sandbox_dir) {
  out <- stats::setNames(character(0), character(0))
  if (!length(deposit_pkgs)) return(out)
  to_dir <- file.path(sandbox_dir, "deposit_pkgs")
  dir.create(to_dir, showWarnings = FALSE)
  parts <- c("DESCRIPTION", "NAMESPACE", "R", "src", "inst", "data", "man", "exec",
             "tools", "demo", "configure", "cleanup", "LICENSE", "LICENCE")
  for (k in names(deposit_pkgs)) {
    src <- deposit_pkgs[[k]]
    if (grepl("\\.tar\\.gz$", src)) {
      if (file.copy(src, file.path(to_dir, basename(src))))
        out[k] <- paste0("/sandbox/deposit_pkgs/", basename(src))
    } else {
      to <- file.path(to_dir, k)
      dir.create(to, showWarnings = FALSE)
      have <- intersect(list.files(src, all.files = TRUE, no.. = TRUE), parts)
      if ("DESCRIPTION" %in% have &&
          all(file.copy(file.path(src, have), to, recursive = TRUE)))
        out[k] <- paste0("/sandbox/deposit_pkgs/", k)
    }
  }
  out
}

#' Install R dependencies inside a throwaway Docker container
#'
#' The Docker-backed twin of [repro_install_deps()]: same return contract,
#' same throwaway-library semantics, but the actual `install.packages()`/
#' `remotes::install_github()` call runs INSIDE a container (default
#' networking, since CRAN/GitHub must be reachable), writing into `lib_dir`
#' via a bind mount — so the run phase ([repro_run_scripts_docker()]), which
#' mounts the same `lib_dir` with the network off, finds the packages already
#' there.
#'
#' Unlike [repro_install_deps()], there is no `cran_to_main_lib` option: a
#' container has no access to (and must not be given access to) the host's
#' real R library, so every install always goes into the throwaway `lib_dir`.
#'
#' @param install_deps a data frame as produced inside `reproducibility_check()`
#'   (`package`, `source`, `ref`, `base`) — the non-base rows of
#'   [repro_dependencies()]'s output
#' @param lib_dir throwaway library directory ON THE HOST (created if absent);
#'   bind-mounted into the container at `/rlib`
#' @param image the Docker image to install into (see [.repro_docker_image_for()])
#' @param timeout per-package-batch timeout in seconds for the whole install
#'   container run (default 600 — installs can be slow, esp. compiling from
#'   source)
#' @param deposit_pkgs the deposit's own copies of packages, as
#'   `.repro_deposit_packages()` gives them: a named vector of folders or
#'   source tarballs on the host. A package that is not on CRAN is installed
#'   from its copy first (#588); `NULL` for none.
#' @param snapshot_date the date of the copy of CRAN at Posit's package manager
#'   that every package is installed from, as `.repro_snapshot_date()` gives it
#'   (#652): on an Ubuntu image the copy with ready-built packages for its
#'   release. A recorded version the copy has is installed with
#'   `install.packages()`, not compiled from the Archive. `NULL` (the default)
#'   or `NA` keeps the image's own repository
#'
#' @returns a data frame with `package`, `source`, `installed` (logical),
#'   `message` (error text on failure, else ""), `via_archive` (`TRUE` when the
#'   package was not on CRAN and came from the CRAN Archive; a package not on
#'   CRAN is first looked for on Bioconductor, see
#'   [.repro_docker_elsewhere_lines()]),
#'   `category` (see [.repro_classify_install_message()]; `NA` for a
#'   successful install), `version_recorded`, `version_installed` and
#'   `version_note` — same columns as [repro_install_deps()] so callers
#'   do not need to branch on which backend ran. A row with a `version` is
#'   treated as there (see [repro_install_deps()]).
#' @export
#' @examples
#' \dontrun{
#' # needs Docker
#' deps <- repro_dependencies("library(pwr)")
#' repro_install_deps_docker(deps, file.path(tempdir(), "lib"))
#' }
repro_install_deps_docker <- function(install_deps, lib_dir, image = "rocker/r-ver:latest",
                                      timeout = 600, deposit_pkgs = NULL, snapshot_date = NULL) {
  empty <- data.frame(package = character(0), source = character(0),
                      installed = logical(0), message = character(0),
                      via_archive = logical(0), category = character(0),
                      version_recorded = character(0),
                      version_installed = character(0),
                      version_note = character(0))
  if (is.null(install_deps) || nrow(install_deps) == 0) return(empty)
  dir.create(lib_dir, recursive = TRUE, showWarnings = FALSE)
  versions <- install_deps$version %||% rep(NA_character_, nrow(install_deps))

  # One install SCRIPT per call (not one docker run per package): a single
  # container start pays Docker's own startup overhead once for the whole
  # batch, and install.packages() already reports per-package success/failure
  # on its own -- so the script below installs every package in one process,
  # then writes a small per-package result table the host reads back.

  # Results are written back to the host INCREMENTALLY (one saveRDS() after
  # each package, not one at the very end) so a batch that times out partway
  # through still reports every package that finished before the cutoff,
  # rather than losing the whole batch to whichever package was slowest or
  # got cut off. This matters in practice: a real paper's dependency list can
  # be ~20 packages, several needing to compile from source (car, lme4,
  # DHARMa, simr, ...) against a rocker/r-ver image with no pre-built
  # binaries -- a single docker run covering the WHOLE batch can legitimately
  # take 30-40+ minutes, and losing every already-installed result to one
  # slow package near the end (confirmed as the original all-or-nothing
  # shape before this) makes the timeout choice far more failure-prone than
  # it needs to be.
  script_lines <- c(
    'lib <- "/rlib"',
    'dir.create(lib, recursive = TRUE, showWarnings = FALSE)',
    '.libPaths(c(lib, .libPaths()))',
    .repro_repos_lines(snapshot_date),
    # the versions the repository (a dated copy of CRAN, with `snapshot_date`)
    # has: a recorded version it has comes from install.packages(), ready built
    # when the copy has binaries, instead of being compiled from the Archive (#652)
    'repo_versions <- tryCatch(utils::available.packages()[, "Version"], error = function(e) character(0))',
    'pkgs   <- .repro_docker_pkgs',
    'srcs   <- .repro_docker_srcs',
    'refs   <- .repro_docker_refs',
    'vers   <- .repro_docker_vers',
    # A bare rocker/r-ver image does not have remotes, and without it no
    # recorded version and no GitHub package can be installed.
    'gh_avail <- requireNamespace("remotes", quietly = TRUE)',
    'if (!gh_avail && (any(!is.na(vers)) || any(srcs == "github"))) {',
    '  try(install.packages("remotes", lib = lib, quiet = TRUE))',
    '  gh_avail <- requireNamespace("remotes", quietly = TRUE)',
    '}',
    # The same rules as .repro_installed_version() and .repro_same_version()
    # (R/reproducibility_check.R), inlined because this script runs without
    # this package.
    'have_version <- function(pkg) {',
    '  v <- suppressWarnings(tryCatch(utils::packageDescription(pkg, lib.loc = .libPaths(), fields = "Version"),',
    '                                 error = function(e) NA_character_))',
    '  if (length(v) != 1 || is.na(v)) NA_character_ else as.character(v)',
    '}',
    'same_version <- function(a, b) {',
    '  if (is.na(a) || is.na(b)) return(FALSE)',
    '  isTRUE(tryCatch(package_version(a) == package_version(b), error = function(e) FALSE))',
    '}',
    # The same rule as .repro_load_error() (R/reproducibility_check.R): a bare
    # image often lacks a system library, which only this message tells.
    'load_error <- function(pkg) {',
    '  msg <- tryCatch({ loadNamespace(pkg); "" }, error = function(e) conditionMessage(e))',
    '  substr(gsub("[[:space:]]+", " ", msg), 1, 300)',
    '}',
    'out <- list()',
    'for (i in seq_along(pkgs)) {',
    '  pkg <- pkgs[i]; src <- srcs[i]; ref <- refs[i]; ver <- vers[i]',
    # Read by the host while this runs, for the progress display.
    '  writeLines(as.character(i), "/sandbox/.install_status")',
    '  warns <- character(0)',
    '  note <- ""',
    '  version_done <- same_version(have_version(pkg), ver)',
    '  if (!version_done && !is.na(ver) && identical(src, "bioc")) {',
    '    note <- "Bioconductor versions follow the R version, so the current version was installed"',
    '  } else if (!version_done && !is.na(ver) && identical(src, "cran")) {',
    # the repository's own version when it is the recorded one (#652)
    '    if (pkg %in% names(repo_versions) && same_version(repo_versions[[pkg]], ver)) {',
    '      try(install.packages(pkg, lib = lib, quiet = FALSE), silent = TRUE)',
    '      version_done <- same_version(have_version(pkg), ver)',
    '    }',
    '    if (!version_done && gh_avail) {',
    # a build that failed only warns ("had non-zero exit status"), and
    # install_version() returns: the warnings say why (#652)
    '      vwarns <- character(0)',
    '      version_done <- tryCatch({',
    '        withCallingHandlers(',
    '          remotes::install_version(pkg, version = ver, lib = lib, upgrade = "never",',
    '                                   dependencies = NA, force = TRUE, quiet = FALSE),',
    '          warning = function(w) vwarns <<- c(vwarns, conditionMessage(w)))',
    '        same_version(have_version(pkg), ver)',
    '      }, error = function(e) { note <<- conditionMessage(e); FALSE })',
    '      if (!version_done && !nzchar(note)) note <- paste0(',
    '        if (any(grepl("non-zero exit status", vwarns))) "the recorded version does not build on R "',
    '        else "the recorded version could not be installed on R ", getRversion())',
    '    } else if (!version_done) note <- "the remotes package is not available in this image"',
    '  }',
    '  res <- tryCatch({',
    '    withCallingHandlers({',
    '    if (version_done) {',
    '    } else if (identical(src, "github")) {',
    '      if (!gh_avail) stop("the remotes package is not available in this image")',
    '      remotes::install_github(ref, lib = lib, upgrade = "never", quiet = FALSE)',
    '    } else if (identical(src, "url")) {',
    '      install.packages(ref, lib = lib, repos = NULL, quiet = FALSE)',
    '    } else if (identical(src, "bioc")) {',
    '      if (!requireNamespace("BiocManager", quietly = TRUE))',
    '        install.packages("BiocManager", lib = lib, quiet = FALSE)',
    '      BiocManager::install(pkg, lib = lib, update = FALSE, ask = FALSE)',
    '    } else {',
    '      install.packages(pkg, lib = lib, quiet = FALSE)',
    '    }',
    '    }, warning = function(w) warns <<- c(warns, conditionMessage(w)))',
    # Same rule as .repro_not_loadable_msg() (R/reproducibility_check.R),
    # inlined because this script runs without this package: a package
    # install.packages() could not find only produces a "not available"
    # warning, which is the real reason (issue #421).
    # A recorded version already in the image is not in lib. Being in lib is
    # checked as well, since the load check also passes for a namespace an
    # earlier package loaded, and a failed install_github() does not stop. A
    # package that is gone from CRAN may still be in the image.
    '    in_lib <- file.exists(file.path(lib, pkg, "DESCRIPTION"))',
    '    in_image <- !in_lib && identical(src, "cran") && is.na(ver) && !is.na(have_version(pkg))',
    '    if (!(version_done || in_lib || in_image) ||',
    '        !requireNamespace(pkg, quietly = TRUE, lib.loc = if (in_lib && !version_done) lib else .libPaths())) {',
    '      na <- unique(grep("is not available|non-zero exit status", warns, value = TRUE))',
    '      stop(if (length(na) > 0) paste(na, collapse = "; ")',
    '           else if (!(version_done || in_lib)) "the install did not put the package in the library"',
    '           else paste0("installed but package is not loadable: ", load_error(pkg)))',
    '    }',
    '    list(ok = TRUE, msg = "")',
    '  }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))',
    # An install from GitHub or a web address that failed, for a package that
    # is on CRAN or Bioconductor: installed from there, with a note (#598,
    # embryogrowth: the address no longer answered). A failed download says so.
    # The same rules as repro_install_deps() (R/reproducibility_check.R).
    '  if (!res$ok && src %in% c("github", "url")) {',
    '    dl <- grep("cannot open URL|cannot open the connection|download|status was|Could not resolve host|HTTP error|HTTP status|404|403|Failed to connect", c(warns, res$msg), value = TRUE, ignore.case = TRUE)',
    '    first <- if (length(dl)) paste0("could not download ", ref, ": ", substr(gsub("[[:space:]]+", " ", dl[1]), 1, 200)) else res$msg',
    '    cran_has <- tryCatch(pkg %in% rownames(utils::available.packages()), error = function(e) FALSE)',
    '    alt <- if (cran_has) "CRAN" else if (isTRUE(.repro_docker_bioc[i])) "Bioconductor" else NA_character_',
    '    if (!is.na(alt)) {',
    '      try(if (alt == "CRAN") install.packages(pkg, lib = lib, quiet = FALSE) else {',
    '        if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager", lib = lib, quiet = FALSE)',
    '        BiocManager::install(pkg, lib = lib, update = FALSE, ask = FALSE) })',
    '      if (file.exists(file.path(lib, pkg, "DESCRIPTION")) && requireNamespace(pkg, quietly = TRUE, lib.loc = lib)) {',
    '        res <- list(ok = TRUE, msg = "")',
    '        note <- paste0("installed from ", alt, ": the install from ", ref, " failed (", substr(first, 1, 200), ")")',
    '      } else res$msg <- paste0(first, "; installing it from ", alt, " failed too")',
    '    } else res$msg <- first',
    '  }',
    '  v <- have_version(pkg)',
    '  if (res$ok && !is.na(ver) && !same_version(v, ver) && !nzchar(note))',
    '    note <- "the source gave another version than the recorded one"',
    # stringsAsFactors: the default is TRUE before R 4.0, and the image may be that old.
    # `elsewhere`: how far the second pass got with this row (#617; see
    # .repro_elsewhere_not_reached()), dropped on the host.
    '  out[[i]] <- data.frame(package = pkg, source = src, installed = res$ok, message = res$msg,',
    '                         version_installed = v, version_note = note, via_archive = FALSE,',
    '                         elsewhere = "not tried", stringsAsFactors = FALSE)',
    '  saveRDS(do.call(rbind, out), "/sandbox/.install_results.rds")',
    '}',
    .repro_docker_elsewhere_lines()
  )

  sandbox_dir <- tempfile("repro_docker_install_")
  dir.create(sandbox_dir, recursive = TRUE)
  on.exit(unlink(sandbox_dir, recursive = TRUE), add = TRUE)
  deposit_container <- .repro_copy_deposit_packages(deposit_pkgs, sandbox_dir)

  # The package/source/ref vectors are spliced in as literal R code (not
  # passed as docker run args) so they survive shell quoting untouched --
  # same reasoning code_read()/others use elsewhere for anything that must
  # round-trip exactly. dput() on a character vector is safe here: every
  # value originates from repro_dependencies()'s own regex extraction
  # (package/source names, GitHub refs), never from the paper's arbitrary
  # file content.
  # deparse1(), not deparse(): deparse() returns a character VECTOR of lines
  # once the deparsed value is long enough to wrap (R's default
  # width.cutoff), so paste0(prefix, deparse(x)) recycles the prefix against
  # each line instead of prefixing the whole literal -- header ends up with
  # the prefix attached only to the first line, and the remaining lines
  # spliced in bare, unassigned, later in the same c(). A paper with enough
  # dependencies (18 was enough in a real corpus paper) then produces a
  # broken install.R like:
  #   .repro_docker_pkgs <- c("a", "b", ...,
  #   "c", "d", ...
  #   .repro_docker_pkgs <- "e", "f", ...
  #   .repro_docker_pkgs"
  # which fails to parse, silently zeroing out every install in the batch.
  # deparse1() (base R, since R 4.0) always returns a single string, so the
  # prefix is never recycled. See GitHub issue #418.
  header <- c(
    paste0(".repro_docker_pkgs <- ", deparse1(install_deps$package)),
    paste0(".repro_docker_srcs <- ", deparse1(install_deps$source)),
    paste0(".repro_docker_refs <- ", deparse1(install_deps$ref)),
    paste0(".repro_docker_vers <- ", deparse1(as.character(versions))),
    # whether each package is a Bioconductor one, for a failed GitHub or URL
    # install (#598)
    paste0(".repro_docker_bioc <- ", deparse1(install_deps$package %in% .repro_bioc_packages())),
    # the deposit's own copies of packages, at their place in the container (#588)
    paste0(".repro_docker_deposit <- ", deparse1(deposit_container))
  )
  script_path <- file.path(sandbox_dir, "install.R")
  # No BOM: writeLines()/UTF-8 without a BOM is R's own default, but Docker
  # Desktop path handling on Windows makes this worth being explicit about --
  # a BOM here breaks the container's R parser (confirmed).
  con <- file(script_path, open = "wb", encoding = "UTF-8")
  writeLines(c(header, script_lines), con, useBytes = TRUE)
  close(con)

  # Network stays on (install.packages()/remotes need CRAN/GitHub reachable),
  # but everything else is still hardened: install.packages() runs each
  # package's configure/.onLoad code, which is as much "running someone
  # else's code" as the run phase is, just from CRAN/GitHub rather than the
  # paper's own repo. Not --read-only here (R build tooling writes temp files
  # in more places than just /sandbox and /rlib), but non-root + dropped
  # capabilities cost nothing and narrow what a malicious build script could
  # do even with network access.
  container_name <- .repro_docker_container_name()
  args <- c("run", "--rm", "--name", container_name,
           "--user", .repro_docker_uid(),
           "--cap-drop", "ALL",
           "--security-opt", "no-new-privileges",
           "--pids-limit", "512",
           .repro_docker_resource_args(),
           "-v", .repro_docker_bind(sandbox_dir, "/sandbox"),
           "-v", .repro_docker_lib_mount(lib_dir, "/rlib", image = image),
           image, "Rscript", "/sandbox/install.R")
  # kept for the environment element of the output (R/provenance.R)
  .repro_prov_note_docker("r_install", args, image)

  out_file <- tempfile(fileext = ".out")
  res <- tryCatch(
    .repro_docker_run_install("docker", args, timeout, out_file,
                              file.path(sandbox_dir, ".install_status"), install_deps, versions),
    error = function(e) NULL)

  # Stopping the `docker run` CLI at the timeout does not stop the container
  # that CLI started (confirmed directly: a container survives its own
  # `docker run` wrapper being killed on timeout, still consuming CPU
  # indefinitely afterwards -- see GitHub issue #417). `--name` above makes the
  # container reachable by name, so any non-clean outcome here gets a stop
  # attempt; a container that already exited on its own before this runs is
  # simply a harmless no-op (.repro_docker_stop() swallows the "no such
  # container" error).
  if (is.null(res) || isTRUE(res$timeout)) .repro_docker_stop(container_name)
  .repro_sanitize_sandbox(sandbox_dir)

  # A results file with FEWER rows than install_deps is a real, expected
  # outcome now that results are written incrementally (see script_lines'
  # own comment above): a timeout partway through the batch leaves rows for
  # every package that finished before the cutoff, but nothing at all for
  # the ones after it. Those missing packages must still be represented in
  # the returned table -- silently dropping them (an early `return(tbl)`
  # with no padding) would make failed_deps miss them entirely, so a run
  # phase script needing one of those UNLISTED packages would be
  # misclassified `errored` instead of `dependency_unavailable`.
  results_path <- file.path(sandbox_dir, ".install_results.rds")
  tbl <- if (!is.null(res) && file.exists(results_path))
    tryCatch(readRDS(results_path), error = function(e) NULL) else NULL

  txt <- if (!is.null(res)) tryCatch(paste(.utf8_lines(readLines(out_file, warn = FALSE)), collapse = "\n"),
                                     error = function(e) "") else ""
  # A failed install whose message gives no reason, only "had non-zero exit
  # status", gets the reason from the install's own output (#568): 7 of 111
  # failed installs in the corpus, such as ellipsenm (10.1111/1365-2656.13895),
  # whose output said "ERROR: dependencies 'rgdal', 'rgeos' are not available".
  if (!is.null(tbl) && nrow(tbl) && nzchar(txt)) {
    vague <- !tbl$installed & !grepl("ERROR: |error: |not available|there is no package|cannot ",
                                     tbl$message %||% "", ignore.case = FALSE)
    for (i in which(vague)) {
      why <- .repro_install_error_lines(txt, tbl$package[i])
      if (nzchar(why)) tbl$message[i] <- paste0(tbl$message[i], if (nzchar(tbl$message[i])) "; " else "", why)
    }
    # A recorded version that did not build, replaced by the current one: the
    # compiler's lines say why (dplyr 1.1.4 on R 4.6.1: "'Rf_allocSExp' was
    # not declared"), where the note only said it could not be installed (#652)
    replaced <- tbl$installed & startsWith(tbl$version_note %||% "", "the recorded version")
    for (i in which(replaced)) {
      why <- .repro_install_error_lines(txt, tbl$package[i])
      if (nzchar(why)) tbl$version_note[i] <- paste0(tbl$version_note[i], ": ", why)
    }
  }
  msg <- if (!is.null(res)) {
    if (isTRUE(res$timeout)) paste0("docker install timed out after ", round(timeout), "s")
    else paste0("docker install failed (status ", res$status, "): ", txt)
  } else "docker run could not be started"
  unlink(out_file)

  missing_pkgs <- setdiff(install_deps$package, tbl$package %||% character(0))
  padding <- if (length(missing_pkgs) > 0) {
    src_of <- stats::setNames(install_deps$source, install_deps$package)
    data.frame(package = missing_pkgs, source = unname(src_of[missing_pkgs]),
              installed = FALSE, message = msg)
  } else NULL

  out <- dplyr::bind_rows(tbl, padding)
  out <- .repro_elsewhere_not_reached(out, res, timeout)
  out$version_recorded <- as.character(versions)[match(out$package, install_deps$package)]
  if (!"version_installed" %in% names(out)) out$version_installed <- NA_character_
  if (!"version_note" %in% names(out)) out$version_note <- ""
  out$version_note[is.na(out$version_note)] <- ""
  out$via_archive <- if ("via_archive" %in% names(out)) out$via_archive %in% TRUE else rep(FALSE, nrow(out))
  # Classified on the HOST, not inside the container script: the container has
  # no access to this package's own R functions (it runs install.R as a
  # standalone Rscript with no library() of this package available), so each
  # row's message is categorised here once results are back, same classifier
  # repro_install_deps() uses.
  out$category <- ifelse(out$installed, NA_character_,
                         vapply(out$message, .repro_classify_install_message,
                                character(1)))
  out
}

# A CRAN package that "is not available" and was not looked for elsewhere: when
# the install's time limit, or a stop of the container, ended the run before the
# second pass (Bioconductor, the CRAN Archive, the known places) reached the
# package, its row says so, and a bare "is not available" can be told from
# "looked everywhere" (#617; Smisc on SURF). The container script writes the
# column `elsewhere`: "not tried" from the first pass, "round 1" or "round 2"
# when the second pass started on the row. A row with a second-pass suffix
# already says what was tried; a table without the column (an install run
# another way) is left alone. The column is dropped.
.repro_elsewhere_not_reached <- function(out, res, timeout) {
  if (is.null(out) || !nrow(out) || !"elsewhere" %in% names(out)) return(out)
  ended <- is.null(res) || isTRUE(res$timeout) || !identical(as.integer(res$status), 0L)
  why <- if (is.null(res)) "the install could not be started" else
    if (isTRUE(res$timeout)) paste0("the install's time limit of ", round(timeout), " s was reached first") else
    paste0("the install stopped first (status ", res$status, ")")
  rows <- ended & !out$installed %in% TRUE & out$source %in% "cran" & !is.na(out$elsewhere) &
    grepl("is not available|there is no package called", out$message %||% "") &
    !grepl("; also tried elsewhere: |; installing it from |; found nowhere else: ", out$message %||% "")
  not_tried <- rows & out$elsewhere == "not tried"
  cut_off <- rows & out$elsewhere != "not tried"
  out$message[not_tried] <- paste0(out$message[not_tried],
    "; not tried on Bioconductor, in the CRAN Archive or elsewhere: ", why)
  out$message[cut_off] <- paste0(out$message[cut_off],
    "; the search on Bioconductor, in the CRAN Archive and elsewhere was cut off: ", why)
  out$elsewhere <- NULL
  out
}

# Run the install container and show what it is doing. The container writes the
# number of the package it has started to `status_file`, on a mounted folder;
# this reads it every second, and shows the package, the count and the time so far
# (see .repro_install_what()). Returns a list `status`, `timeout`. A `docker run`
# in the foreground showed nothing until the whole install had ended.
.repro_docker_run_install <- function(command, args, timeout, out_file, status_file,
                                      install_deps, versions) {
  n <- nrow(install_deps)
  bar <- pb(NA, "(:spin) :what")
  on.exit(bar$terminate(), add = TRUE)
  started <- Sys.time()
  p <- processx::process$new(command, args, stdout = out_file, stderr = "2>&1")
  on.exit(if (p$is_alive()) p$kill(), add = TRUE)
  current <- 0L
  repeat {
    p$wait(1000)
    i <- suppressWarnings(tryCatch(as.integer(readLines(status_file, n = 1, warn = FALSE)),
                                   error = function(e) NA_integer_))
    if (length(i) == 1 && !is.na(i) && i >= 1L && i <= n) {
      what <- .repro_install_what(i, n, install_deps$package[i], versions[i], started)
      if (i != current) message("[repro/docker]   ", what)
      bar$tick(max(0L, i - current), list(what = what))
      current <- i
    }
    if (!p$is_alive()) return(list(status = p$get_exit_status(), timeout = FALSE))
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) >= timeout)
      return(list(status = NA_integer_, timeout = TRUE))
  }
}

# Render .r_capture_runner()/.r_capture_helpers()'s logic (R/r-capture.R) as
# a STANDALONE script fragment, for a container that has no shared R session
# to serialise a closure from the way callr::r() does. deparse()-ing each
# helper function reproduces exactly what callr's own serialisation already
# does implicitly (confirmed: every helper is a closure over nothing but the
# inlined .STATO_* tables, so its deparsed source is fully self-contained --
# see this file's own header comment). Returns character lines to prepend to
# the per-script runner, not a callable object.
.repro_docker_capture_preamble <- function() {
  helpers <- .r_capture_helpers()
  # stato_type_column() reads the vocabulary from its own surroundings, which
  # deparse() leaves behind, so the vocabulary is written out first; without
  # it every call to it failed, and aggregate()/tapply() results were never
  # captured in a container (found with Lakens/tue_datamanager_check#5, item 4).
  tbl_lines <- deparse(environment(helpers$stato_type_column)$stato_tables)
  out <- c(paste0("stato_tables <- ", tbl_lines[1]), tbl_lines[-1])
  for (nm in names(helpers)) {
    fn_lines <- deparse(helpers[[nm]])
    nm_lit <- if (grepl("^[.a-zA-Z][.a-zA-Z0-9_]*$", nm)) nm else paste0("`", nm, "`")
    out <- c(out, paste0(nm_lit, " <- ", fn_lines[1]), fn_lines[-1])
  }
  out
}

#' Run the paper's scripts, in order, each in an isolated Docker container
#'
#' The Docker-backed twin of [repro_run_scripts()]: same return contract, same
#' per-script semantics (skip on missing inputs / parse failure, timeout,
#' undefined-variable / dependency-unavailable classification, captured
#' result objects), but each script runs via `docker run --network none
#' --read-only --user <non-root>` instead of a `callr` subprocess — so the
#' code cannot reach the network (unless `net` is given) or touch anything
#' outside the mounted sandbox and library, even deliberately. See this file's header comment for
#' the two-phase (install-then-run) design and why the library is mounted at
#' `/rlib`, not `/lib`.
#'
#' @param run_tbl `repro_write_scripts()` output (`file_name`, `script_path`,
#'   `run_dir`) — `run_dir` must be the SAME directory as (or a subdirectory
#'   of) `sandbox_root`, so it can be bind-mounted as a whole
#' @param order a vector of `file_name`s in the order to run
#' @param sandbox_root the materialised layout root on the HOST (from
#'   [repro_materialize_layout()]) — mounted read-write at `/sandbox`
#' @param lib_dir throwaway library ON THE HOST (or NULL) — mounted
#'   at `/rlib` when supplied, writable, so a package can keep data in its own
#'   folder
#' @param image the Docker image to run scripts in (see [.repro_docker_image_for()])
#' @param timeout per-script timeout in seconds
#' @param skip character vector of `file_name`s to record as
#'   `skipped_missing_inputs` instead of running
#' @param parses named logical (by file_name); a file that will not parse is
#'   recorded `not_parsed` and not run
#' @param failed_deps character vector of package names
#'   [repro_install_deps_docker()] could not install
#'
#' @returns a data frame — identical columns to [repro_run_scripts()]'s
#'   return: `file_name`, `outcome`, `error`, `error_type`, `undefined_var`,
#'   `stdout`, `stderr`, `elapsed`, `script_lines`, `captures`, `started_at`,
#'   `ended_at`, `exit_status` (the container's exit status)
#' @param deadline the time ([Sys.time()] plus the time for all scripts
#'   together) after which no script is started, recorded as
#'   `skipped_time_limit`; a running script is stopped then. `NULL` (the
#'   default) sets no such limit.
#' @param net `NULL` (the default) runs with the network off. With the limits from
#'   `.repro_download_limits()`, scripts can use the internet, and a script is
#'   stopped (outcome `download_too_large`) when the scripts together download
#'   more than the total limit, or a file larger than the limit per file appears.
#' @export
#' @examples
#' \dontrun{
#' # needs Docker
#' root <- file.path(tempdir(), "run_demo")
#' plan <- data.frame(file_name = "analysis.R", target_path = "analysis/analysis.R")
#' code <- list(analysis.R = c("x <- c(1, 2, 3)", "print(mean(x))"))
#' run_tbl <- repro_write_scripts(code, list(), plan, root)
#' repro_run_scripts_docker(run_tbl, order = "analysis.R", sandbox_root = root)
#' }
repro_run_scripts_docker <- function(run_tbl, order, sandbox_root, lib_dir = NULL,
                                     image = "rocker/r-ver:latest", timeout = 600,
                                     skip = character(0), parses = NULL,
                                     failed_deps = character(0), deadline = NULL,
                                     net = NULL) {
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
  run_started <- Sys.time()

  capture_preamble <- .repro_docker_capture_preamble()

  # each script's start, end and exit status, for run_results' started_at,
  # ended_at and exit_status (see .repro_add_run_clock(), R/provenance.R)
  clock <- new.env()
  run_one <- function(fn) {
    pb_run$tick(1, list(what = sprintf("Running %s (%s so far)", fn, .repro_duration(
      as.numeric(difftime(Sys.time(), run_started, units = "secs"))))))
    row <- run_tbl[run_tbl$file_name == fn, ][1, ]

    no_lines <- .repro_no_lines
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

    message("[repro/docker]   -> running '", fn, "' (timeout ", timeout, "s) ...")

    # script_path is a HOST path under sandbox_root; translate it to the
    # container path (/sandbox/<relative part>) since the container never
    # sees the host's own path.
    container_script <- .repro_docker_container_path(row$script_path, sandbox_root)

    # The capture-runner wrapper: same parse/eval/echo/capture loop as
    # .r_capture_runner() (R/r-capture.R), rendered as a standalone script
    # since there is no shared R session to serialise a closure from. Written
    # fresh per script (not reused) so its own capture_file path is unique.
    #
    # The whole body is wrapped in a FUNCTION that is then called (not left
    # as top-level statements): on.exit() registered at the true top level of
    # an Rscript-executed file does not fire at interpreter shutdown -- R's
    # on.exit() semantics are scoped to a function's own call frame, and
    # Rscript's top level is the C driver loop, not a function call.
    # Confirmed directly: a minimal top-level `on.exit(saveRDS(...))` in an
    # Rscript file never wrote its file, while the identical on.exit() call
    # placed inside a function that is then invoked worked correctly. This is
    # exactly why .r_capture_runner() itself is a function in the first place
    # (called by callr::r()) -- this wrapper now matches that shape.
    cap_file_container <- "/sandbox/.capture.rds"
    # /rlib must be added to .libPaths() explicitly: unlike repro_run_scripts()'s
    # callr::r(libpath = ...), there is no Docker-level equivalent that makes an
    # installed package findable -- the script's own library()/require() calls
    # only see it if this wrapper puts it on the search path first. Confirmed as
    # a real bug: a package installed by repro_install_deps_docker() into the
    # SAME mounted /rlib was still reported "there is no package called" by the
    # run phase before this line was added.
    # R_LIBS too, so the R processes a script starts find the packages: gbm()'s
    # cross-validation workers stopped with "there is no package called 'gbm'"
    # in 10.1111/1365-2656.13910, as would a makeCluster() of the script's own (#568).
    libpath_setup <- if (!is.null(lib_dir_norm))
      c('  .libPaths(c("/rlib", .libPaths()))',
        '  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = ":"))') else NULL
    # The container is read-only apart from /tmp, its home folder too, so a
    # package that keeps files in the user's cache, configuration or data
    # folder stopped: renv::restore() with "failed to create directory at
    # path '/home/rcheck/.cache/R/renv'" (#523, item 4). Those folders are
    # put in /tmp. rmarkdown::render() looks for pandoc, which the image has
    # only inside Quarto (in bin/tools/<arch>/ on Linux, see
    # .report_pandoc_dir()), and stopped with "pandoc version 2.8 or higher
    # is required and was not found" (#523, item 5); RSTUDIO_PANDOC points
    # it there.
    env_setup <- c(
      '  Sys.setenv(XDG_CACHE_HOME = "/tmp/.cache", XDG_CONFIG_HOME = "/tmp/.config",',
      '             XDG_DATA_HOME = "/tmp/.local/share", R_USER_CACHE_DIR = "/tmp/.cache",',
      '             R_USER_CONFIG_DIR = "/tmp/.config", R_USER_DATA_DIR = "/tmp/.local/share")',
      '  quarto <- Sys.which("quarto")',
      '  if (nzchar(quarto) && !nzchar(Sys.getenv("RSTUDIO_PANDOC"))) {',
      '    tools <- file.path(dirname(normalizePath(quarto)), "tools")',
      '    pandoc <- c(file.path(tools, "pandoc"), Sys.glob(file.path(tools, "*", "pandoc")))',
      '    pandoc <- pandoc[file.exists(pandoc)]',
      '    if (length(pandoc)) Sys.setenv(RSTUDIO_PANDOC = dirname(pandoc[1]))',
      '  }',
      # reticulate does not use the image's Python by itself: it downloads uv
      # to fetch one, and without the internet stops with "uv bootstrap
      # failed", "Installation of Python not found" (10.1111/1365-2664.14382,
      # #589). The fallback setting names the image's Python for a script that
      # chooses none; a script's own use_python() or environment still wins.
      '  python <- Sys.which("python3")',
      '  if (nzchar(python) && !nzchar(Sys.getenv("RETICULATE_PYTHON_FALLBACK")))',
      '    Sys.setenv(RETICULATE_PYTHON_FALLBACK = unname(python))',
      # as in .r_capture_runner(): what a person\'s computer has and a check does not
      '  options(knitr.graphics.error = FALSE)',
      # Plots without a screen go to R's pdf device, which stops on a font it does
      # not know: theme_ipsum() asks for "Arial Narrow", "invalid font type"
      # (10.1111/1365-2435.14195; #568). Cairo's device takes any font name.
      '  if (isTRUE(capabilities("cairo"))) options(device = function(...) grDevices::cairo_pdf("Rplots.pdf", onefile = TRUE))',
      # In an attached environment of their own, not the workspace: a script that
      # starts with rm(list = ls()) removed them, and stopped with "could not find
      # function windowsFonts" (10.1111/1365-2656.13193; #568)
      '  stand_ins <- new.env()',
      '  assign("View", function(...) invisible(NULL), envir = stand_ins)',
      '  assign("windowsFonts", function(...) invisible(NULL), envir = stand_ins)',
      '  assign("windowsFont", function(...) "sans", envir = stand_ins)',
      '  for (ask in c("file.choose", "choose.files", "choose.dir", "tk_choose.files", "tk_choose.dir"))',
      '    assign(ask, function(...) stop("file choice cancelled", call. = FALSE), envir = stand_ins)',
      # A script that finds its own folder from "--file=" in commandArgs() found
      # this wrapper in /sandbox instead of its own folder (4sw6h_v4; #648): the
      # command line it sees names the script itself.
      paste0('  assign("commandArgs", function(trailingOnly = FALSE) { a <- base::commandArgs(trailingOnly); ',
             'if (!trailingOnly) a <- sub("^--file=.*$", "--file=', container_script, '", a); a }, envir = stand_ins)'),
      '  attach(stand_ins, name = "metacheck:stand_ins", warn.conflicts = FALSE)'
    )
    wrapper_lines <- c(
      '.repro_docker_run <- function() {',
      '  .mc_cap_env <- local({',
      capture_preamble,
      '    environment()',
      '  }, envir = new.env(parent = baseenv()))',
      env_setup,
      libpath_setup,
      '  captures <- list()',
      paste0('  on.exit(try(saveRDS(captures, "', cap_file_container, '"), silent = TRUE), add = TRUE)'),
      paste0('  exprs <- parse("', container_script, '", keep.source = TRUE)'),
      '  srcrefs <- attr(exprs, "srcref")',
      '  env <- globalenv()',
      # The echo of each expression goes past a sink() the script opened: a model
      # written with sink("m.jags"); cat("model {...}"); sink() got our "> cat(..."
      # lines, and JAGS stopped on "syntax error on line 1 near '>'"
      # (10.1111/1365-2656.14188, 10.1111/1365-2656.14113; #568)
      '  echo_con <- NULL',
      '  for (i in seq_along(exprs)) {',
      '    e <- exprs[[i]]',
      '    sr <- if (!is.null(srcrefs) && length(srcrefs) >= i) srcrefs[[i]] else NULL',
      '    txt <- if (!is.null(sr)) as.character(sr) else deparse(e)',
      '    echo <- paste0(paste0("> ", txt, collapse = "\\n"), "\\n")',
      '    if (sink.number() > 0) {',
      '      if (is.null(echo_con)) echo_con <- suppressWarnings(file("/dev/stdout", "w", raw = TRUE))',
      '      cat(echo, file = echo_con); flush(echo_con)',
      '    } else cat(echo)',
      '    res <- withVisible(eval(e, envir = env))',
      '    if (res$visible) print(res$value)',
      '    call_txt <- paste(txt, collapse = " ")',
      '    rec <- tryCatch(.mc_cap_env$.r_capture_value(res$value, call_txt), error = function(e) NULL)',
      '    if (!is.null(rec)) {',
      '      rec$line <- if (!is.null(sr)) as.integer(sr[1L]) else NA_integer_',
      '      rec$call_text <- call_txt',
      '      captures[[length(captures) + 1L]] <- rec',
      '    }',
      '  }',
      '  invisible(NULL)',
      '}',
      '.repro_docker_run()'
    )
    wrapper_path <- file.path(sandbox_root, paste0(".runner_", make.names(fn), ".R"))
    con <- file(wrapper_path, open = "wb", encoding = "UTF-8")
    writeLines(wrapper_lines, con, useBytes = TRUE)
    close(con)
    on.exit(unlink(wrapper_path), add = TRUE)
    container_wrapper <- .repro_docker_container_path(wrapper_path, sandbox_root)

    # The working directory is the script's run_dir (see repro_write_scripts()),
    # which is the sandbox root unless the package layout chose a folder below it.
    container_name <- .repro_docker_container_name()
    args <- c("run", "--rm", "--name", container_name,
             .repro_docker_network_args(net), "--read-only",
             # exec: Docker mounts /tmp noexec by default, so code compiled while
             # the script runs (rstan's models, Rcpp::sourceCpp(), TMB) could not be
             # loaded: "failed to map segment from shared object"
             # (10.1111/1365-2656.12673, 10.1111/1365-2656.13608; #568). The code can
             # already run anything R can; the other limits stay.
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
             # Java 17 and later keep other code out of their own classes, and
             # rJava, which calls Java's methods by reflection, was refused the
             # iterator of an ArrayList: tabulizer::extract_tables() stopped with
             # "IllegalAccessException: class RJavaTools cannot access a member
             # of class java.util.ArrayList$Itr" (10.1002/2688-8319.12124). Java
             # reads this when it starts, also inside R (#578, item 7); tested in
             # the image with Java 21.
             "-e", "JAVA_TOOL_OPTIONS=--add-opens=java.base/java.util=ALL-UNNAMED",
             "-v", .repro_docker_bind(sandbox_root, "/sandbox"))
    # The library is writable: a package can keep data in its own folder, as
    # zipcodeR::download_zip_data() does in /rlib/zipcodeR/data, which stopped
    # with "Read-only file system" (10.1002/pan3.10527; #575, item 8). The
    # library is the paper's own and is removed after the check.
    if (!is.null(lib_dir_norm))
      args <- c(args, "-v", .repro_docker_lib_mount(lib_dir_norm, "/rlib", image = image))
    args <- c(args, image, .repro_docker_counted_cmd(c("Rscript", container_wrapper), net))
    # kept for the environment element of the output (R/provenance.R)
    .repro_prov_note_docker("r_run", args, image)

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

    # is_timeout also drives error_type/outcome further below (moved up from
    # there, unchanged) -- computed once and reused here as well, for the
    # container-stop call: a timed-out `docker run` CLI does NOT stop the
    # container it started (confirmed directly, see .repro_docker_stop()'s
    # own comment) -- a real corpus run left a container running a
    # ~490-combination caret grid search for 80+ minutes past its own
    # recorded timeout, undetected, burning CPU that later papers'/scripts'
    # containers were competing for (GitHub issue #417). `--name` above
    # makes it reachable by either of processx's two timeout shapes (a
    # thrown condition, or a normal return with $timeout == TRUE); a
    # container that already exited cleanly makes the stop call a harmless
    # no-op.
    is_timeout <- (inherits(res, "condition") && isTRUE(attr(res, "timeout") %||%
      grepl("timed? ?out", conditionMessage(res), ignore.case = TRUE))) ||
      (is.list(res) && isTRUE(res$timeout))
    if (is_timeout) .repro_docker_stop(container_name)

    cap_file_host <- file.path(sandbox_root, ".capture.rds")
    captures <- if (file.exists(cap_file_host))
      tryCatch(readRDS(cap_file_host), error = function(e) NULL) else NULL
    unlink(cap_file_host)

    so <- .repro_read_cap(out_file); se <- .repro_read_cap(err_file)
    unlink(c(out_file, err_file))

    message("[repro/docker]   <- '", fn, "' done in ", round(elapsed, 1), "s")

    # stopped for what it downloaded, with the internet on
    if (!is.na(watched$stopped))
      return(data.frame(file_name = fn, outcome = "download_too_large", error = watched$stopped,
                        error_type = NA_character_, undefined_var = NA_character_,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(captures)))

    # is_timeout was already computed above (right after `res`, so the
    # container-stop call could reuse it too) -- not recomputed here.
    # processx::run(error_on_status = FALSE) never throws for a nonzero exit;
    # it returns normally with $status != 0. A THROWN condition here means
    # docker itself could not be started/completed (not the script's fault).
    if (inherits(res, "condition")) {
      msg <- conditionMessage(res)
      etype <- if (is_timeout) "timeout" else "runtime"
      outc <- if (is_timeout) "timed_out" else "errored"
      # stopped by the time left for all scripts, not its own limit (#581)
      if (is_timeout && isTRUE(cut_by_deadline)) etype <- "deadline"
      return(data.frame(file_name = fn, outcome = outc, error = msg,
                        error_type = etype, undefined_var = NA_character_,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(captures)))
    }
    if (isTRUE(res$timeout)) {
      return(data.frame(file_name = fn, outcome = "timed_out",
                        error = .repro_timeout_text(timeout, watched),
                        error_type = if (isTRUE(cut_by_deadline)) "deadline" else "timeout", undefined_var = NA_character_,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(captures)))
    }
    if (res$status != 0) {
      # stopped for using more memory than the limit (#568; see .repro_oom_text())
      se <- paste0(se, .repro_oom_text(res$status))
      # See repro_run_scripts()'s twin of this block (R/reproducibility_check.R)
      # for why a missing FUNCTION ("could not find function ...") is matched
      # alongside a missing variable ("object ... not found") into the same
      # undefined_var column.
      undef_pat <- "object ['\"]([^'\"]+)['\"] not found"
      fn_pat    <- "could not find function ['\"]([^'\"]+)['\"]"
      undef_src <- if (grepl(undef_pat, se)) se else
        if (grepl(fn_pat, se)) se else NA_character_
      undef_var <- if (!is.na(undef_src) && grepl(undef_pat, undef_src))
        sub(paste0(".*", undef_pat, ".*"), "\\1",
            regmatches(undef_src, regexpr(undef_pat, undef_src)))
        else if (!is.na(undef_src) && grepl(fn_pat, undef_src))
        sub(paste0(".*", fn_pat, ".*"), "\\1",
            regmatches(undef_src, regexpr(fn_pat, undef_src)))
        else NA_character_

      # curly quotes too: in a UTF-8 locale R writes them around the name,
      # which the ASCII-only quotes missed, so the script was "errored", not
      # dependency_unavailable (U132)
      nopkg_pat <- "there is no package called ['\"\u2018]([^'\"\u2019]+)['\"\u2019]"
      nopkg_src <- if (grepl(nopkg_pat, se)) se else NA_character_
      nopkg_var <- if (!is.na(nopkg_src))
        sub(paste0(".*", nopkg_pat, ".*"), "\\1",
            regmatches(nopkg_src, regexpr(nopkg_pat, nopkg_src))) else NA_character_
      dep_unavailable <- !is.na(nopkg_var) && nopkg_var %in% failed_deps

      etype <- if (dep_unavailable) "dependency_unavailable"
               else if (!is.na(undef_var)) "undefined_variable"
               else "runtime"
      outc <- if (dep_unavailable) "dependency_unavailable" else "errored"
      return(data.frame(file_name = fn, outcome = outc,
                        error = se, error_type = etype, undefined_var = undef_var,
                        stdout = so, stderr = se, elapsed = elapsed) |>
               dplyr::mutate(script_lines = list(exec_lines), captures = list(captures)))
    }
    data.frame(file_name = fn, outcome = "ran_ok", error = "",
              error_type = NA_character_, undefined_var = NA_character_,
              stdout = so, stderr = se, elapsed = elapsed) |>
      dplyr::mutate(script_lines = list(exec_lines), captures = list(captures))
  }
  rows <- lapply(ordered_names, function(fn) {
    rm(list = ls(clock), envir = clock)
    .repro_add_run_clock(run_one(fn), clock)
  })
  .repro_add_run_clock(dplyr::bind_rows(rows))
}
