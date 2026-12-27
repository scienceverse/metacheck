# Concurrent multi-paper batch dispatch and combine helpers for reproducibility_check.

# ── Concurrent multi-paper dispatch (reproducibility_check(paper = <paperlist>,
# workers > 1, execute = TRUE, sandbox = "docker")) ─────────────────────────
#
# One background R process per paper (callr::r_bg()), up to `workers` alive
# at any moment; the instant one finishes, the next queued paper starts —
# never fewer than `workers` running while papers remain, never more.  Each
# process runs the SAME single-paper reproducibility_check() call this file
# already defines above, completely unchanged — this is dispatch only, not a
# second implementation of the check itself.
#
# A background R PROCESS per paper, not e.g. a future/promise sharing this R
# session: reproducibility_check() reads and restores several process-global
# settings (options(metacheck.skip_on_api_limit = ...), llm_use()), which are
# fine to set/restore around ONE call in the caller's own session but are not
# safe for several papers to set/restore concurrently in a SHARED session —
# see this function's own header comment on options(). A separate OS process
# per paper sidesteps that entirely: each has its own session, so one
# paper's options() never observes another's.
.reproducibility_check_batch <- function(paper, workers, results_dir, ...) {
  if (!requireNamespace("callr", quietly = TRUE))
    stop("workers > 1 with sandbox = \"docker\" needs the 'callr' package ",
         "(each paper runs in its own background R process).", call. = FALSE)

  pids <- names(paper)
  n <- length(pids)
  workers <- max(1L, min(as.integer(workers), n))
  args_common <- list(...)

  # Per-worker container resource limits, sized so `workers` concurrent
  # containers cannot collectively exceed the host — see
  # .repro_docker_resource_limits()'s own header for why this is set here
  # (once, from the number of workers actually running) rather than as a
  # fixed constant in reproducibility_check_docker.R.
  limits <- .repro_docker_resource_limits(workers)
  prev_limits <- getOption("metacheck.docker_resource_limits")
  options(metacheck.docker_resource_limits = limits)
  on.exit(options(metacheck.docker_resource_limits = prev_limits), add = TRUE)

  # Every metacheck option the caller set (including the resource limits just
  # set above), copied into each background process: a callr process starts
  # with R's defaults, so it would otherwise lose e.g. metacheck.cache.dir and
  # write every cache into the working directory (#474).
  mc_opts <- options()[grep("^metacheck\\.", names(options()))]

  message("[repro] running ", n, " paper", if (n != 1) "s", " with up to ",
          workers, " at a time (", limits$cpus, " CPU / ", limits$memory_gb,
          "GB per container) ...")

  queue <- seq_len(n)          # indices into `paper`/`pids` still to start
  running <- list()            # pid -> callr process handle
  err_files <- list()          # pid -> stderr temp file path (see launch())
  out_files <- list()          # pid -> stdout temp file path (see launch())
  results <- vector("list", n); names(results) <- pids
  # When this function is stopped (Esc, an error, a time limit), the workers
  # still running are stopped as well and their log files removed; at a normal
  # end none is running and no file is left.
  on.exit({
    for (p in running) if (p$is_alive()) { p$kill_tree(); p$wait(5000) }
    unlink(unlist(c(out_files, err_files)))
  }, add = TRUE)
  # With metacheck loaded from its source folder (devtools::load_all()), the
  # workers load that code too; they loaded the installed version before, which
  # can be an older one.
  dev_dir <- if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("metacheck"))
    find.package("metacheck")

  launch <- function(i) {
    pid <- pids[[i]]
    message("[repro]   -> starting '", pid, "' (", sum(lengths(running) > 0 |
            vapply(running, function(x) TRUE, logical(1))), " already running)")
    # stdout/stderr go to temp files, NOT the r_bg() default of "|" (a pipe).
    # A pipe has a small, fixed OS buffer (~64KB); nothing in the poll loop
    # below drains it while a worker is still running (only read_all_error()
    # is called, and only once is_alive() has already gone FALSE). A paper
    # whose Docker run/module_run() output exceeds that buffer before the
    # parent reads it blocks the child on its next write() forever: the
    # process stays alive (is_alive() == TRUE, CPU frozen, not accumulating)
    # and its slot in `running` never frees, so the queue stalls behind it
    # and this function never returns. See callr::r_bg()'s own "Draining
    # standard output and error" documentation. Files have no such buffer
    # limit, so this class of deadlock cannot occur.
    out_file <- tempfile("repro_worker_out_")
    err_file <- tempfile("repro_worker_err_")
    p <- callr::r_bg(
      # module_run(), not reproducibility_check() directly: the module is
      # loaded from inst/modules/reproducibility_check.R at run time (see
      # module_run()'s own source(module_path, local = TRUE)), it is not an
      # exported package function -- library(metacheck) alone does not make
      # it callable, only module_run() knows how to find and source it.
      func = function(paper1, args, opts, dev_dir) {
        if (!is.null(dev_dir)) pkgload::load_all(dev_dir, quiet = TRUE)
        options(opts)
        do.call(metacheck::module_run,
                c(list(paper = paper1, module = "reproducibility_check"), args))
      },
      args = list(paper1 = paper[[i]], args = args_common, opts = mc_opts, dev_dir = dev_dir),
      package = if (is.null(dev_dir)) "metacheck" else FALSE,
      libpath = .metacheck_libpaths(),
      supervise = TRUE,
      stdout = out_file,
      stderr = err_file
    )
    running[[pid]] <<- p
    err_files[[pid]] <<- err_file
    out_files[[pid]] <<- out_file
  }

  # Prime the pool: start up to `workers` papers immediately.
  n_start <- min(workers, length(queue))
  if (n_start > 0) {
    for (i in queue[seq_len(n_start)]) launch(i)
    queue <- queue[-seq_len(n_start)]
  }

  # Poll for completions; the moment a slot frees up, start the next queued
  # paper. A short sleep between polls (not a busy-loop) — Docker runs take
  # minutes, so polling every second costs nothing but keeps the pool full
  # promptly rather than only checking once a minute.
  while (length(running) > 0) {
    done_now <- character(0)
    for (pid in names(running)) {
      p <- running[[pid]]
      if (!p$is_alive()) done_now <- c(done_now, pid)
    }
    for (pid in done_now) {
      p <- running[[pid]]
      why <- NULL
      res <- tryCatch(p$get_result(), error = function(e) {
        # callr's own message says only that the process failed; the worker's
        # error is its parent
        why <<- conditionMessage(e$parent %||% e)
        message("[repro]   x  '", pid, "' failed: ", why)
        NULL
      })
      if (is.null(res)) {
        # stderr was redirected to a file (see launch()), not read via
        # p$read_all_error() -- that reads from the pipe callr uses by
        # default, which this worker was not given. Only the end of this log is
        # kept: it holds every progress message of the check.
        err <- tryCatch(utils::tail(.utf8_lines(readLines(err_files[[pid]], warn = FALSE)), 5),
                        error = function(e) character(0))
        # named as the module, or module_run()'s output names it by its
        # position ("module_1", R/module.R) and the error lost its check (#695)
        res <- list(module = "reproducibility_check",
                    traffic_light = "error",
                    summary_text = paste0("Docker reproducibility check failed: ",
                                          paste(unique(c(why %||% "unknown error", err)), collapse = "\n")),
                    table = data.frame(),
                    summary_table = data.frame(paper_id = pid))
      }
      unlink(c(out_files[[pid]], err_files[[pid]]))
      out_files[[pid]] <- NULL
      err_files[[pid]] <- NULL
      results[[pid]] <- res
      if (!is.null(results_dir)) {
        # res is already a metacheck_module_output (from module_run(), inside
        # the background process above) whenever the paper's own check
        # succeeded; the synthetic error stand-in built above (get_result()
        # itself failing) is not, so it is wrapped the same way here as a
        # single-module "chain" for capture_module_tables()'s own contract.
        chain <- if (inherits(res, "metacheck_module_output")) list(res) else {
          err_out <- res
          class(err_out) <- "metacheck_module_output"
          list(err_out)
        }
        tryCatch(capture_module_tables(chain, results_dir, paper_id = pid),
                error = function(e) message(
                  "[repro]   (could not write ", pid, ".rds to results_dir: ",
                  conditionMessage(e), ")"))
      }
      message("[repro]   <- '", pid, "' done (", sum(vapply(results, Negate(is.null), logical(1))),
              "/", n, ")")
      running[[pid]] <- NULL
      if (length(queue) > 0) {
        launch(queue[[1]])
        queue <- queue[-1]
      }
    }
    if (length(running) > 0 && length(done_now) == 0) Sys.sleep(1)
  }

  .repro_combine_papers(results, pids, workers)
}

# ── Combine into the shape module_run() expects for a paperlist call ───────
# One row per paper_id in `summary_table` (module_run() left-joins this onto
# its own data.frame(paper_id = names(paper)) — see R/module.R), and every
# paper's own `table` row-bound together, tagged by paper_id, exactly like
# every other paperlist-aware module (e.g. stat_p_exact() via
# extract_p_values()/text_search()) already returns. `results` is each paper's
# own result, named by paper id; `workers` is how many were checked at a time.
.repro_combine_papers <- function(results, pids, workers = 1) {
  n <- length(pids)
  summary_table <- dplyr::bind_rows(lapply(pids, function(pid) {
    st <- results[[pid]]$summary_table
    if (is.null(st) || !nrow(st)) data.frame(paper_id = pid) else st
  }))
  table <- dplyr::bind_rows(lapply(pids, function(pid) {
    tb <- results[[pid]]$table
    if (is.null(tb) || !nrow(tb)) return(NULL)
    if (!"paper_id" %in% names(tb)) tb$paper_id <- pid
    tb
  }))
  if (is.null(table)) table <- data.frame()

  tls <- vapply(results, function(r) r$traffic_light %||% "na", character(1))
  overall_tl <- if (all(tls == "na")) "na" else
    if (any(tls == "red")) "red" else
    if (any(tls == "error")) "error" else
    if (any(tls == "yellow") || any(tls == "info")) "yellow" else "green"

  n_ok <- sum(tls %in% c("green", "yellow", "info"))
  n_red <- sum(tls == "red")
  n_err <- sum(tls == "error")
  summary_text <- sprintf(
    "Ran the reproducibility check on %d paper%s (up to %d at a time): %d ok, %d red, %d error%s, %d without code to check.",
    n, plural(n), workers, n_ok, n_red, n_err, plural(n_err), sum(tls == "na"))

  list(
    table = table,
    summary_table = summary_table,
    traffic_light = overall_tl,
    summary_text = summary_text,
    report = summary_text,
    per_paper = results   # each paper's full, untruncated result list
  )
}

# The statistical output of the files of `structure_df` whose name matches
# `pattern`, read with `reader` (a function of the file's place on this
# computer that gives its result tables): one list(file, n_tables, json, long)
# for each file that gave tables. NULL when no file has such a name. Used for
# JASP, jamovi, SPSS Viewer and notebook files, Stata logs and Mplus output,
# which were read by three copies of these lines.
.repro_stat_files <- function(structure_df, pattern, reader, paper_id) {
  if (is.null(structure_df) || !all(c("file_name", "file_location") %in% names(structure_df)))
    return(NULL)
  hit <- which(grepl(pattern, structure_df$file_name, ignore.case = TRUE))
  if (!length(hit)) return(NULL)
  out <- lapply(hit, function(i) {
    loc <- structure_df$file_location[i]; fn <- structure_df$file_name[i]
    if (is.na(loc) || !nzchar(loc) || !file.exists(loc)) return(NULL)
    tabs <- tryCatch(reader(loc), error = function(e) list())
    if (!length(tabs)) return(NULL)
    list(file = fn, n_tables = length(tabs),
         json = stat_output_json(tabs, paper_id = paper_id, source_file = basename(fn)),
         long = stat_results_long(tabs, paper_id = paper_id, source_file = basename(fn)))
  })
  Filter(Negate(is.null), out)
}

# Per-container `--cpus`/`--memory` limits for N concurrent workers, so N
# containers running at once cannot collectively claim more than the host
# has. Split evenly across `workers`: with 1 worker (the pre-existing,
# sequential path) this returns the host's full capacity, same as an
# unlimited container behaved before this existed. Read back by
# repro_install_deps_docker()/repro_run_scripts_docker() (see
# reproducibility_check_docker.R) via the `metacheck.docker_resource_limits`
# option this batch dispatcher sets around each worker's own call — set as an
# option, not a function argument threaded through reproducibility_check()'s
# own long signature, since it is dispatch-level configuration (how many
# OTHER papers are running right now), not something any single paper's own
# check has an opinion on.
.repro_docker_resource_limits <- function(workers) {
  workers <- max(1L, as.integer(workers))
  ncores <- tryCatch(parallel::detectCores(logical = TRUE), error = function(e) NA_integer_)
  if (is.na(ncores) || ncores < 1) ncores <- 4L   # conservative fallback

  mem_bytes <- tryCatch(.repro_docker_host_memory_bytes(), error = function(e) NA_real_)
  mem_gb <- if (is.na(mem_bytes)) 8 else mem_bytes / (1024^3)   # conservative fallback

  cpus <- max(1, floor((ncores / workers) * 10) / 10)  # one decimal place
  memory_gb <- max(1, floor(mem_gb / workers))
  list(cpus = cpus, memory_gb = memory_gb)
}

# Best-effort total host RAM in bytes, cross-platform, for
# .repro_docker_resource_limits(). Returns NA (handled by that function's own
# fallback) rather than erroring when the platform-specific lookup fails --
# e.g. a locked-down CI container without /proc, or wmic removed from newer
# Windows builds.
.repro_docker_host_memory_bytes <- function() {
  sysname <- Sys.info()[["sysname"]]
  if (identical(sysname, "Linux")) {
    meminfo <- tryCatch(readLines("/proc/meminfo", n = 1), error = function(e) NA_character_)
    kb <- suppressWarnings(as.numeric(sub("[^0-9]*([0-9]+).*", "\\1", meminfo)))
    if (!is.na(kb)) return(kb * 1024)
  } else if (identical(sysname, "Darwin")) {
    out <- tryCatch(system("sysctl -n hw.memsize", intern = TRUE), error = function(e) NA_character_)
    b <- suppressWarnings(as.numeric(out))
    if (!is.na(b)) return(b)
  } else if (identical(sysname, "Windows")) {
    out <- tryCatch(
      system("powershell -NoProfile -Command \"(Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory\"",
             intern = TRUE),
      error = function(e) NA_character_)
    b <- suppressWarnings(as.numeric(trimws(out[length(out)])))
    if (!is.na(b)) return(b)
  }
  NA_real_
}
