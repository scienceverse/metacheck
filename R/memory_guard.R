# Reading a large file with a stop before the computer runs out of memory.
#
# A reader can take many times a file's size: readxl reads an old binary .xls
# whole (about 6 to 10 times its size), haven a whole .sav, readRDS() a whole
# .rds (a compressed one many times its size). On a server that runs other
# work (a language model, other checks) the kernel then kills a process, which
# may not be the reader (9 December 2026: a set of large spreadsheets took
# 19.6 GB and the run was killed). Files of any size are still read: a file of
# .memory_guard_bytes() or more is read in a separate R process, the free
# memory is watched while it runs, and the process is stopped once less than
# .memory_reserve_bytes() is left free. The caller then gets an error of class
# "metacheck_out_of_memory" that names the file, the memory the reading had
# taken and the memory left, which the checks report. A smaller file is read
# directly, as starting an R process takes about a second.

# The size from which a file is read in a separate, watched R process
# (.memory_guard_needed()), in bytes: option `metacheck.memory_guard_mb` (in
# MB), 50 MB by default. Not a limit: every file is read.
.memory_guard_bytes <- function() {
  mb <- getOption("metacheck.memory_guard_mb", 50)
  if (!is.numeric(mb) || length(mb) != 1 || is.na(mb)) mb <- 50
  mb * 1024^2
}

# Whether this R process is one of .run_memory_guarded()'s: what it runs is
# run directly, as the process is already watched.
.in_memory_guard <- function() identical(Sys.getenv("METACHECK_MEMORY_GUARDED"), "1")

# Whether `path` is read in a separate, watched R process: a file of
# .memory_guard_bytes() or more, when not in one already.
.memory_guard_needed <- function(path) {
  length(path) == 1 && !is.na(path) && !.in_memory_guard() &&
    isTRUE(file.size(path) >= .memory_guard_bytes())
}

# The memory that reading leaves free, in bytes: option
# `metacheck.memory_reserve_gb` (in GB), or else 10% of the memory R may use
# (.memory_limit()), and at least 2 GB, but at most a quarter of it.
.memory_reserve_bytes <- function() {
  gb <- getOption("metacheck.memory_reserve_gb")
  if (is.numeric(gb) && length(gb) == 1 && !is.na(gb)) return(gb * 1024^3)
  total <- .memory_limit()["total"]
  if (is.na(total)) return(2 * 1024^3)
  min(max(0.1 * total, 2 * 1024^3), 0.25 * total)
}

# The memory R may use, in bytes: "total", the computer's memory or, when
# lower, the limit of the control group (cgroup) R runs in, which is what a
# Docker container's memory limit or systemd's MemoryMax sets and at which the
# kernel stops a process whatever the computer has free; and "avail", what of
# it is free (NA when it cannot be read). A limit of the group's parents
# counts too. Memory the group holds for files it read and no longer uses
# (inactive_file) counts as free, as the kernel gives it back before stopping
# a process.
.memory_limit <- function() {
  sys <- tryCatch(ps::ps_system_memory(), error = function(e) NULL)
  out <- c(total = sys[["total"]] %||% NA_real_, avail = sys[["avail"]] %||% NA_real_)
  for (g in .cgroup_dirs()) {
    lim <- .cgroup_read(g, c("memory.max", "memory.limit_in_bytes"))
    used <- .cgroup_read(g, c("memory.current", "memory.usage_in_bytes"))
    if (is.na(lim) || is.na(used) || lim >= 2^60) next
    stat <- if (file.exists(file.path(g, "memory.stat")))
      tryCatch(readLines(file.path(g, "memory.stat"), warn = FALSE), error = function(e) character(0))
    inactive <- suppressWarnings(as.numeric(sub(".* ", "", grep("^(total_)?inactive_file ", stat,
                                                                value = TRUE)[1])))
    free <- lim - used + (if (is.na(inactive)) 0 else inactive)
    out["total"] <- min(out["total"], lim, na.rm = TRUE)
    out["avail"] <- min(out["avail"], free, na.rm = TRUE)
  }
  out
}

# The memory free for R, in bytes (NA when it cannot be read).
.memory_available <- function() .memory_limit()[["avail"]]

# The folders of the memory control groups R runs in, its own and its
# parents' (Linux; none elsewhere): cgroup v2 ("0::/path" in /proc/self/cgroup)
# or v1 (the "memory" controller).
.cgroup_dirs <- function() {
  if (!file.exists("/proc/self/cgroup")) return(character(0))
  lines <- tryCatch(readLines("/proc/self/cgroup", warn = FALSE), error = function(e) character(0))
  if (!length(lines)) return(character(0))
  v1 <- grep("^[0-9]+:([^:]*,)?memory(,[^:]*)?:", lines, value = TRUE)
  if (length(v1)) {
    root <- "/sys/fs/cgroup/memory"
    path <- sub("^[^:]*:[^:]*:", "", v1[1])
  } else {
    v2 <- grep("^0::", lines, value = TRUE)
    if (!length(v2)) return(character(0))
    root <- "/sys/fs/cgroup"
    path <- sub("^0::", "", v2[1])
  }
  parts <- strsplit(path, "/", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts)]
  dirs <- c(root, if (length(parts))
    vapply(seq_along(parts), function(i) file.path(root, paste(parts[1:i], collapse = "/")), ""))
  dirs[dir.exists(dirs)]
}

# The number in the first of `files` that exists in folder `dir` ("max" is
# no limit: Inf), or NA.
.cgroup_read <- function(dir, files) {
  for (f in file.path(dir, files)) {
    if (!file.exists(f)) next
    v <- tryCatch(trimws(readLines(f, n = 1, warn = FALSE)), error = function(e) "")
    if (identical(v, "max")) return(Inf)
    return(suppressWarnings(as.numeric(v)))
  }
  NA_real_
}

# The package libraries for a separate R process: first the library this
# metacheck was loaded from, when it is an installed package (`path`, its
# folder, holds Meta/package.rds), so that the process loads this version of
# metacheck and not another one found earlier in .libPaths(). Loaded from
# source with pkgload::load_all(), .libPaths() alone.
.metacheck_libpaths <- function(path = tryCatch(getNamespaceInfo("metacheck", "path"),
                                                error = function(e) "")) {
  if (!nzchar(path) || !file.exists(file.path(path, "Meta", "package.rds")))
    return(.libPaths())
  unique(c(normalizePath(dirname(path), winslash = "/"), .libPaths()))
}

# The memory the separate R process of .run_memory_guarded() must use before
# it is stopped for a lack of free memory, in bytes: option
# `metacheck.memory_guard_min_gb` (in GB), 1 GB by default. R itself takes
# about 0.3 GB at the start. Stopping a process that uses less frees too
# little to matter, and when other programs had filled the memory, every
# workspace (.RData) file and every large file read while they did was
# stopped, however small: in the remake of the preprint crates of 14
# December 2026, with six R programs at work, a crate that had 35 variables
# the night before got none, and a 40 KB workspace was stopped with "0.3 GB"
# taken.
.memory_guard_min_use <- function() {
  gb <- getOption("metacheck.memory_guard_min_gb", 1)
  if (!is.numeric(gb) || length(gb) != 1 || is.na(gb)) gb <- 1
  gb * 1024^3
}

# Runs `fun(...)` with `args` in a separate R process and returns its value.
# While it runs, the free memory is checked every `interval` seconds; when it
# falls below `reserve` bytes while the process uses `min_use` bytes or more,
# the process is stopped and an error of class
# "metacheck_out_of_memory" is raised, naming `what` (the file read). An error
# in `fun`, or the process ending without a value (a crash), is raised as an
# error here, and its warnings are given here. `fun` runs with the
# metacheck.* options of this session; with `metacheck = TRUE` metacheck is
# loaded first (the source loaded with pkgload::load_all() when this session
# uses it), so `fun` can call its internal functions (through
# utils::getFromNamespace(), as R CMD check notes `:::`). `fun` must refer to
# what it uses with `::`, as it runs in an empty session. In one of these
# processes already, or without the callr or ps package, `fun` is run
# directly.
.run_memory_guarded <- function(fun, args = list(), what = "the file",
                                reserve = .memory_reserve_bytes(), interval = 0.2,
                                metacheck = FALSE, min_use = .memory_guard_min_use()) {
  if (.in_memory_guard() || !requireNamespace("callr", quietly = TRUE) ||
      !requireNamespace("ps", quietly = TRUE))
    return(do.call(fun, args))
  environment(fun) <- globalenv()
  src <- if (metacheck && isNamespaceLoaded("pkgload") &&
             isTRUE(tryCatch(pkgload::is_dev_package("metacheck"), error = function(e) FALSE)))
    getNamespaceInfo("metacheck", "path") else ""
  opts <- options()
  opts <- opts[startsWith(names(opts), "metacheck.")]
  child <- function(fun, args, opts, load, src) {
    Sys.setenv(METACHECK_MEMORY_GUARDED = "1")
    options(opts)
    if (load) {
      if (nzchar(src)) suppressMessages(pkgload::load_all(src, quiet = TRUE, helpers = FALSE,
                                                          attach_testthat = FALSE))
      else loadNamespace("metacheck")
    }
    warns <- character(0)
    value <- withCallingHandlers(do.call(fun, args), warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    list(value = value, warnings = warns)
  }
  p <- callr::r_bg(child, args = list(fun = fun, args = args, opts = opts,
                                      load = metacheck, src = src),
                   libpath = .metacheck_libpaths(),
                   stdout = NULL, stderr = NULL, supervise = TRUE)
  on.exit(if (p$is_alive()) p$kill(), add = TRUE)
  peak <- 0
  repeat {
    p$wait(interval * 1000)
    if (!p$is_alive()) break
    used <- tryCatch(ps::ps_memory_info(p$as_ps_handle())[["rss"]], error = function(e) NA_real_)
    if (!is.na(used)) peak <- max(peak, used)
    avail <- .memory_available()
    # (a process whose memory could not be read counts as using enough)
    if (!is.na(avail) && avail < reserve && (is.na(used) || used >= min_use)) {
      p$kill()
      stop(structure(class = c("metacheck_out_of_memory", "error", "condition"), list(
        message = sprintf(paste(
          "Reading %s was stopped before the computer ran out of memory: it had",
          "taken %s GB, and %s GB were left free (reading leaves %s GB free,",
          "option `metacheck.memory_reserve_gb`)"),
          what, .gb(peak), .gb(avail), .gb(reserve)),
        call = NULL, file = what, used = peak, available = avail, reserve = reserve)))
    }
  }
  res <- p$get_result()
  for (w in res$warnings) warning(w, call. = FALSE)
  res$value
}

.gb <- function(bytes)
  format(round(bytes / 1024^3, 1), nsmall = 1, big.mark = ",", scientific = FALSE)

# The warning, of class "metacheck_out_of_memory", with which a reader that
# returns NULL for a file passes on that the reading was stopped (see
# .run_memory_guarded()); data_check collects these and reports the files.
.warn_out_of_memory <- function(e) {
  warning(structure(class = c("metacheck_out_of_memory", "warning", "condition"),
                    list(message = conditionMessage(e), call = NULL, file = e$file)))
}
