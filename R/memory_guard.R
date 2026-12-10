# Reading a file that can only be read whole, with a stop before the computer
# runs out of memory.
#
# Some formats can only be read whole: readxl reads an old binary .xls file
# into memory at once (about 6 to 10 times its size). A 343 MB .xls takes
# several GB, and on a server that runs other work (a language model, other
# checks) the kernel then kills a process, which may not be the reader
# (9 December 2026: a set of large spreadsheets took 19.6 GB and the run was
# killed). Files of any size are still read: the reading runs in a separate R
# process, the computer's free memory is watched while it runs, and the
# process is stopped once less than .memory_reserve_bytes() is left free. The
# caller then gets an error of class "metacheck_out_of_memory" that names the
# file, the memory the reading had taken and the memory left, which the
# checks report.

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
    stat <- tryCatch(readLines(file.path(g, "memory.stat"), warn = FALSE),
                     error = function(e) character(0))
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

# Runs `fun(...)` with `args` in a separate R process and returns its value.
# While it runs, the computer's free memory is checked every `interval`
# seconds; when it falls below `reserve` bytes, the process is stopped and an
# error of class "metacheck_out_of_memory" is raised, naming `what` (the file
# read). An error in `fun` is raised as an error here, and so is a run longer
# than `timeout` seconds. Without the callr or ps package, `fun` is run in
# this process.
.run_memory_guarded <- function(fun, args = list(), what = "the file",
                                reserve = .memory_reserve_bytes(), interval = 0.2,
                                timeout = Inf) {
  if (!requireNamespace("callr", quietly = TRUE) || !requireNamespace("ps", quietly = TRUE))
    return(do.call(fun, args))
  p <- callr::r_bg(fun, args = args, supervise = TRUE)
  on.exit(if (p$is_alive()) p$kill(), add = TRUE)
  peak <- 0
  start <- Sys.time()
  repeat {
    p$wait(interval * 1000)
    if (!p$is_alive()) break
    if (as.numeric(Sys.time() - start, units = "secs") > timeout) {
      p$kill()
      stop("Reading ", what, " took more than ", timeout, " seconds")
    }
    used <- tryCatch(ps::ps_memory_info(p$as_ps_handle())[["rss"]], error = function(e) NA_real_)
    if (!is.na(used)) peak <- max(peak, used)
    avail <- .memory_available()
    if (!is.na(avail) && avail < reserve) {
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
  p$get_result()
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
