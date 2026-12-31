#' Copy a paper's files into a throwaway directory, as a plan places them
#'
#' The execute phase runs the paper's code in the repository as the authors
#' organised it ([.repro_package_plan()]: every file at its own path), but the
#' module has only the *plan* (file → `target_path`) and the
#' current on-disk location of each source file (`data_check`'s `structure`).
#' This builds the tree the plan describes inside a fresh temp directory: for
#' each planned file with a real target and an available source copy, the source
#' is copied to `<root>/<target_path>`. Nothing outside `root` is written, and
#' `root` is the caller's to delete.
#'
#' @param plan the `psychds_check` table (`file_name`, `target_path`), or the
#'   package layout's plan ([.repro_package_plan()]), whose `source` column
#'   names each row's own file
#' @param structure_df the `data_check` structure table (`file_name`,
#'   `file_location`)
#' @param root the temp directory to build into (created if absent)
#' @param deadline a clock time (`POSIXct`) after which no further file is
#'   copied; its folder is still made, and its row has `ok = FALSE`. `NULL` (the
#'   default) copies every file.
#'
#' @returns `root`, invisibly, with attribute `"materialised"`: a data frame of
#'   `target_path` / `source` / `ok` (whether the copy succeeded) rows, and
#'   attribute `"not_copied_time"`: the number of files not copied because
#'   `deadline` had passed.
#' @export
#' @examples
#' src <- tempfile(fileext = ".csv")
#' writeLines(c("a,b", "1,2"), src)
#' plan <- data.frame(file_name = "x.csv", target_path = "data/x.csv")
#' structure_df <- data.frame(file_name = "x.csv", file_location = src)
#' root <- file.path(tempdir(), "layout_demo")
#' repro_materialize_layout(plan, structure_df, root)
#' list.files(root, recursive = TRUE)
repro_materialize_layout <- function(plan, structure_df, root, deadline = NULL) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  # A flat folder every write call is redirected into (see
  # .repro_redirect_writes(), applied in repro_write_scripts()) — created
  # UNCONDITIONALLY, before the no-plan early return below, since a script can
  # write output even for a paper with no psychds_check plan at all (no data
  # files to lay out, but still code that writes a results file).
  dir.create(file.path(root, "output"), recursive = TRUE, showWarnings = FALSE)
  done <- data.frame(target_path = character(0), source = character(0),
                     ok = logical(0))
  if (is.null(plan) || nrow(plan) == 0 ||
      !all(c("file_name", "target_path") %in% names(plan)))
    return(invisible(structure(root, materialised = done)))

  # Each row's own source file (see .repro_plan_sources()): looked up by name,
  # the 20 log.csv files of 20 scan folders all got the first one's content.
  sources <- .repro_plan_sources(plan, structure_df)
  # A Git LFS pointer in place of the file, as GitHub's archives hold for files
  # kept in LFS: the copy of the same name and of the size the pointer states,
  # elsewhere in the deposit, is used instead. In 10.1111/1365-2664.14751 the
  # GitHub archive had pointers for the .RDS files, the Zenodo copy the files,
  # and five scripts stopped with "unknown input format" (#568).
  lfs <- .repro_lfs_swaps(sources)
  is_ptr <- sources %in% lfs$pointer
  if (any(is_ptr)) sources[is_ptr] <- lfs$file[match(sources[is_ptr], lfs$pointer)]

  has_target <- !is.na(plan$target_path) & nzchar(plan$target_path %||% "")
  # files not copied because `deadline` had passed: copying 10,658 files took
  # 16 minutes on the metacheck server, past its limit for the code
  late <- 0L
  too_late <- function() {
    if (is.null(deadline) || Sys.time() <= deadline) return(FALSE)
    late <<- late + 1L
    TRUE
  }
  rows <- lapply(which(has_target), function(i) {
    tgt <- plan$target_path[i]
    src <- sources[i]
    # The folder is made also when its file cannot be copied: a script can
    # write into a folder of the deposit that holds only a placeholder, as
    # data/raw/.dummy in pgcorpus/gutenberg (10.1002/pan3.10256), where the
    # empty placeholders had no source and their folders were not made (#575, item 5)
    # a target that leaves `root` is not written, with or without a source
    if (grepl("(^|/)\\.\\.(/|$)", gsub("\\\\", "/", tgt)))
      return(data.frame(target_path = tgt, source = src, ok = FALSE))
    dest <- file.path(root, .portable_path(tgt))
    if (is.na(src)) {
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      return(data.frame(target_path = tgt, source = NA_character_, ok = FALSE))
    }
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    if (too_late()) return(data.frame(target_path = tgt, source = src, ok = FALSE))
    ok <- isTRUE(file.copy(src, dest, overwrite = TRUE))
    # Copies are writable by the owner (0644), not world-writable (D135): the
    # Docker backend runs as the host user's uid:gid on Linux, so scripts can
    # still overwrite files in the sandbox without exposing them to other users.
    if (ok) Sys.chmod(dest, "0644", use_umask = FALSE)
    data.frame(target_path = tgt, source = src, ok = ok)
  })

  # A converted tabular row (psychds_check's `convert`/`original_target`
  # columns — see R/data_check_helpers.R and repro_rewrite_paths()'s own
  # roxygen) ALSO needs its untouched ORIGINAL copied in, not just the
  # `_data.csv` re-export above: repro_rewrite_paths() rewrites a script's
  # read_dta()/read_sav()/read_excel() call to `original_target` specifically
  # BECAUSE that reader needs the real file, not the CSV. Without this, the
  # rewrite correctly names the right path, but nothing ever puts a file there
  # — confirmed directly against a real paper (a read_dta("math.dta") call,
  # correctly rewritten to "data/math.dta" (original_target keeps the file's
  # own real basename — see psychds_check.R's same_dir_real_name()), still
  # failed at execute time with "'data/math.dta' does not exist", because only
  # the target_path loop above had ever populated the sandbox).
  if ("original_target" %in% names(plan)) {
    has_orig <- !is.na(plan$original_target) & nzchar(plan$original_target %||% "")
    orig_rows <- lapply(which(has_orig), function(i) {
      tgt <- plan$original_target[i]
      src <- sources[i]
      if (grepl("(^|/)\\.\\.(/|$)", gsub("\\\\", "/", tgt)))
        return(data.frame(target_path = tgt, source = src, ok = FALSE))
      if (is.na(src))
        return(data.frame(target_path = tgt, source = NA_character_, ok = FALSE))
      dest <- file.path(root, .portable_path(tgt))
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      if (too_late()) return(data.frame(target_path = tgt, source = src, ok = FALSE))
      ok <- isTRUE(file.copy(src, dest, overwrite = TRUE))
      data.frame(target_path = tgt, source = src, ok = ok)
    })
    if (length(orig_rows)) rows <- c(rows, orig_rows)
  }

  done <- if (length(rows)) dplyr::bind_rows(rows) else done
  # Owner-writable folders (0755, not world-writable 0777; D135).
  Sys.chmod(list.dirs(root, recursive = TRUE), "0755", use_umask = FALSE)
  invisible(structure(root, materialised = done, lfs = lfs, not_copied_time = late))
}

# The Git LFS pointers among `sources` (files on disk) and, for each, the file
# of the same name, elsewhere among them, of the size the pointer states. A
# pointer with no such file is left out. Returns a data frame `pointer`, `file`.
# After a run: the scripts that stopped while reading a Git LFS pointer for which
# the deposit has no copy of the file itself (a GitHub archive and a Zenodo copy
# made from it hold only the pointer): in 10.1111/2041-210X.14054 five scripts
# stopped on readRDS() with "unknown input format" (#568). The file was never
# deposited, so the script stopped on a missing file, not on its code. Returns a
# named list: script -> the pointer files it named.
.repro_lfs_stopped <- function(results, root) {
  if (is.null(results) || !nrow(results)) return(list())
  # without the installed packages (in _lib outside Docker), which were all read
  f <- file.path(root, .repro_sandbox_names(root))
  ptr <- unique(basename(f[!is.na(.lfs_pointer_size(f))]))
  if (!length(ptr)) return(list())
  stopped <- which(results$outcome %in% "errored")
  out <- lapply(stopped, function(i) {
    msg <- paste(results$error[i], results$stderr[i])
    ptr[vapply(ptr, function(p) grepl(p, msg, fixed = TRUE), logical(1))]
  })
  names(out) <- results$file_name[stopped]
  out[lengths(out) > 0]
}

# The report's sentence on scripts that stopped on a Git LFS pointer (see
# .repro_lfs_stopped()).
.repro_lfs_stopped_text <- function(lfs_stopped) {
  if (!length(lfs_stopped)) return("")
  n <- length(lfs_stopped)
  files <- unique(unlist(lfs_stopped, use.names = FALSE))
  sprintf(paste0(" **%d %s while reading a file the deposit holds only as a Git LFS pointer**, ",
                 "a small text file that names the file: %s. The file itself was never deposited ",
                 "(a GitHub archive does not include such files), so this is a missing file, not an ",
                 "error in the code: %s. Depositing the files themselves solves this."),
          n, plural(n, "script stopped", "scripts stopped"),
          paste(sprintf("`%s`", files), collapse = ", "),
          paste(sprintf("`%s`", names(lfs_stopped)), collapse = ", "))
}

.repro_lfs_swaps <- function(sources) {
  none <- data.frame(pointer = character(0), file = character(0))
  src <- unique(sources[!is.na(sources) & file.exists(sources %||% "")])
  if (!length(src)) return(none)
  size <- file.size(src)
  # a pointer that states no size has no file to swap in
  stated <- .lfs_pointer_size(src)
  stated[stated %in% -1] <- NA
  names(stated) <- src
  pointers <- src[!is.na(stated)]
  if (!length(pointers)) return(none)
  rows <- lapply(pointers, function(p) {
    same <- src[tolower(basename(src)) == tolower(basename(p)) & size == stated[[p]] & src != p]
    if (length(same)) data.frame(pointer = p, file = same[1]) else NULL
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) none else dplyr::bind_rows(rows)
}

#' The package layout's plan: every file in its own place
#'
#' The Psych-DS layout ([psychds_file_plan()]) gives the code only the data
#' files it recognised, renamed and moved into Psych-DS folders, with the
#' code's paths rewritten to match. That suits a study whose scripts read a
#' few tables, but code that reads folders of images or scan files, or imports
#' its own helper modules from a subfolder, then fails for files that are in
#' the package (`raw_data/scan1/img.tif` became `data/img.tif`;
#' `code/utils/helpers.py` became `analysis/helpers.py`, so `from utils import
#' helpers` failed). The package layout copies every file the run has (every
#' file of a local folder) to its own path in the package, so a path that
#' works in the package works in the sandbox; [repro_rewrite_paths()] still
#' rewrites a reference that does not (an absolute path on the author's
#' computer, a file in another folder) to where that file is.
#'
#' @param structure_df the `data_check` structure table (`file_name`,
#'   `file_path`, `file_location`)
#' @returns a plan with `file_name`, `current_path`, `target_path` (the file's
#'   own path in the package) and `source` (its file on disk), one row per
#'   path
#' @keywords internal
.repro_package_plan <- function(structure_df) {
  empty <- data.frame(file_name = character(0), current_path = character(0),
                      target_path = character(0), source = character(0))
  if (is.null(structure_df) || !nrow(structure_df) || !"file_name" %in% names(structure_df))
    return(empty)
  path <- if ("file_path" %in% names(structure_df)) structure_df$file_path else structure_df$file_name
  path[is.na(path) | !nzchar(path)] <- structure_df$file_name[is.na(path) | !nzchar(path)]
  path <- sub("^(\\./|/)+", "", gsub("\\\\", "/", path))
  source <- if ("file_location" %in% names(structure_df)) structure_df$file_location else NA_character_
  plan <- data.frame(file_name = structure_df$file_name, current_path = path,
                     target_path = path, source = source)
  plan <- plan[!is.na(plan$target_path) & nzchar(plan$target_path) &
                 !grepl("(^|/)\\.\\.(/|$)", plan$target_path) &
                 !duplicated(plan$target_path), , drop = FALSE]
  rownames(plan) <- NULL
  plan
}

# Where each file of an archive is once the archive is unpacked where it is, as
# the authors had it on their computer (#648). data_check, code_check and the
# download list a file inside an archive under the archive's path
# ("data/behaviour_data.zip/behaviour_data/p01.json"); copied to the run folder
# like that, the files sat in a folder named after the archive, where no code
# looks. Unpacked as Archive Utility on a Mac does: a zip or tar whose files
# are all in one folder is unpacked beside itself ("data/behaviour_data/p01.json"),
# one with loose files into a folder named after it ("data/behaviour_data/");
# a single compressed file (.gz, .bz2, .xz) beside itself ("x.json.gz" gives
# "x.json"). A path that a file outside archives already has is not taken: that
# file stays, and the archive's copy keeps its path. An archive inside an
# archive is unpacked in turn. Paths are compared without case, as on the
# authors' Windows or Mac computer.
.repro_archive_ext <- "\\.(zip|tar|tgz|tbz2?|txz|tar\\.(gz|bz2|xz)|7z|rar)$"
.repro_compress_ext <- "\\.(gz|bz2|xz)$"
.repro_unpacked_paths <- function(paths) {
  out <- sub("^(\\./|/)+", "", gsub("\\\\", "/", as.character(paths)))
  if (!length(out)) return(character(0))
  is_arch <- function(x) grepl(.repro_archive_ext, x, ignore.case = TRUE) |
    grepl(.repro_compress_ext, x, ignore.case = TRUE)
  # paths outside every archive: never taken by a file from an archive
  plain <- function(p) !vapply(strsplit(p, "/", fixed = TRUE), function(x)
    length(x) > 1 && any(is_arch(sub("\\.contents$", "", x[-length(x)], ignore.case = TRUE))), logical(1))
  taken <- tolower(out[!is.na(out) & plain(out)])
  for (round in 1:5) {
    parts <- strsplit(ifelse(is.na(out), "", out), "/", fixed = TRUE)
    pos <- vapply(parts, function(x) {
      n <- length(x)
      if (n < 2) return(0L)
      k <- which(is_arch(sub("\\.contents$", "", x[-n], ignore.case = TRUE)))
      if (length(k)) k[1] else 0L
    }, integer(1))
    if (!any(pos > 0)) break
    idx <- which(pos > 0)
    prefix <- vapply(idx, function(i) paste(parts[[i]][seq_len(pos[i])], collapse = "/"), "")
    inner <- vapply(idx, function(i) paste(parts[[i]][-seq_len(pos[i])], collapse = "/"), "")
    for (pf in unique(prefix)) {
      m <- which(prefix == pf)
      arch <- sub("\\.contents$", "", basename(pf), ignore.case = TRUE)
      dir <- dirname(pf)
      dir <- if (dir %in% c(".", "")) "" else paste0(dir, "/")
      if (!grepl(.repro_archive_ext, arch, ignore.case = TRUE)) {
        new <- paste0(dir, inner[m])
      } else {
        first <- sub("/.*$", "", inner[m])
        one_folder <- all(grepl("/", inner[m], fixed = TRUE)) && length(unique(tolower(first))) == 1
        new <- if (one_folder) paste0(dir, inner[m]) else
          paste0(dir, sub(.repro_archive_ext, "", arch, ignore.case = TRUE), "/", inner[m])
      }
      free <- !tolower(new) %in% taken
      # a path already taken: the archive's copy goes to a folder of its own
      # beside the archive ("data/x.zip_files/a.csv")
      out[idx[m][free]] <- new[free]
      out[idx[m][!free]] <- paste0(sub("\\.contents$", "", pf, ignore.case = TRUE), "_files/", inner[m][!free])
      taken <- c(taken, tolower(new[free]))
    }
  }
  out
}

# The module's file tables with every file of an archive at its place once the
# archive is unpacked (.repro_unpacked_paths()), decided for data and code
# together, as they share the archives. `file_path` is changed; the deposit's
# own path is kept in `file_path_deposit` for the report. Also returns the
# archives that are on disk (`archives`: file_name, file_path, file_location),
# which go into the run folder at their own path too, so code that unpacks an
# archive itself, or reads a .gz as it is, finds it.
.repro_unpack_archives <- function(structure_df, code_tbl) {
  get_paths <- function(d) {
    if (is.null(d) || !nrow(d)) return(character(0))
    p <- if ("file_path" %in% names(d)) as.character(d$file_path) else as.character(d$file_name)
    p[is.na(p) | !nzchar(p)] <- as.character(d$file_name)[is.na(p) | !nzchar(p)]
    p
  }
  ps <- get_paths(structure_df); pc <- get_paths(code_tbl)
  # the archives on disk
  a <- data.frame(archive_file_path = character(0), archive_file_location = character(0))
  if (!is.null(structure_df) && nrow(structure_df) &&
      all(c("archive_file_path", "archive_file_location") %in% names(structure_df))) {
    a <- unique(structure_df[!is.na(structure_df$archive_file_location) &
                               file.exists(structure_df$archive_file_location %||% "") &
                               !is.na(structure_df$archive_file_path),
                             c("archive_file_path", "archive_file_location"), drop = FALSE])
    a <- a[!duplicated(tolower(a$archive_file_path)), , drop = FALSE]
  }
  # an archive inside another archive is one of that archive's files
  new <- .repro_unpacked_paths(c(ps, pc, a$archive_file_path))
  set <- function(d, nw) {
    if (is.null(d) || !nrow(d)) return(d)
    if (!"file_path_deposit" %in% names(d)) d$file_path_deposit <- d$file_path %||% d$file_name
    d$file_path <- nw
    d
  }
  structure_df <- set(structure_df, new[seq_along(ps)])
  code_tbl <- set(code_tbl, new[length(ps) + seq_along(pc)])
  archives <- data.frame(file_name = basename(a$archive_file_path),
                         file_path = new[length(ps) + length(pc) + seq_len(nrow(a))],
                         file_location = a$archive_file_location)
  list(structure_df = structure_df, code_tbl = code_tbl, archives = archives)
}

# The report's sentence on the zip and tar files the run unpacked because the
# code reads files that are only inside them, while no script unpacks them
# itself: as deposited, the code does not find those files (#648). The code
# reads a file of the archive when it names the file, or the folder the
# archive unpacks to ("behaviour_data/*.json"); it unpacks the archive itself
# when it names the archive. "" when there is no such archive.
.repro_archive_text <- function(structure_df, code_text) {
  if (is.null(structure_df) || !nrow(structure_df) ||
      !all(c("file_path_deposit", "file_path") %in% names(structure_df))) return("")
  dep <- gsub("\\\\", "/", as.character(structure_df$file_path_deposit))
  now <- as.character(structure_df$file_path)
  arch_re <- "^((?:[^/]*/)*?[^/]*?\\.(?:zip|tar|tgz|tbz2?|txz|7z|rar|tar\\.(?:gz|bz2|xz)))(?:\\.contents)?/.*$"
  arch <- ifelse(is.na(dep), NA_character_, sub(arch_re, "\\1", dep, perl = TRUE, ignore.case = TRUE))
  ok <- !is.na(arch) & arch != dep & !is.na(now) & now != dep
  if (!any(ok)) return("")
  # (not tolower(), which is slow for the code of a large deposit: .tolower_long())
  txt <- .tolower_long(paste(unlist(code_text), collapse = "\n"))
  if (!nzchar(txt)) return("")
  # A name counts where a quote or a slash stands on both sides of it. The code
  # is cut at those marks once and the names are looked up among the pieces:
  # searching all the code again for every name took 39 minutes for 44,182
  # files and 1,583 scripts (medRxiv 2026.12.22.26371140v1, #839). Only a name
  # that holds such a mark itself ("author's data.csv") is searched for.
  pieces <- unique(strsplit(chartr("'/\\", "\"\"\"", txt), "\"", fixed = TRUE)[[1]])
  named <- function(x) {
    x <- unique(tolower(x[!is.na(x) & nzchar(x)]))
    marked <- grepl("[\"'/\\\\]", x)
    any(x[!marked] %in% pieces) ||
      any(vapply(x[marked], function(m)
        grepl(paste0("(^|[\"'/\\\\])", .regex_escape(m), "([\"'/\\\\]|$)"), txt, perl = TRUE), logical(1)))
  }
  used <- character(0)
  for (a in unique(arch[ok])) {
    i <- which(ok & arch == a)
    if (grepl(tolower(basename(a)), txt, fixed = TRUE)) next
    top <- dirname(a)
    rel <- if (top %in% c(".", "")) now[i] else substring(now[i], nchar(top) + 2L)
    first <- unique(sub("/.*$", "", rel[grepl("/", rel, fixed = TRUE)]))
    if (named(c(basename(now[i]), first))) used <- c(used, a)
  }
  if (!length(used)) return("")
  sprintf(paste(
    "The code reads files that are only inside %s, and no script unpacks %s. We unpacked %s in",
    "%s folder before the run. So that others can run the code as deposited, start the code with",
    "a line that unpacks %s (such as `unzip(\"%s\")` in R), or upload the files unpacked."),
    paste0("`", used, "`", collapse = ", "), plural(length(used), "it", "them"),
    plural(length(used), "it", "them"), plural(length(used), "its", "their"),
    plural(length(used), "it", "them"), basename(used[1]))
}

# The path rewrites reproducibility_check works out for the scripts of one
# language before a run, and the folder each script runs from: what the module
# does for R and for Python, kept in one place so .repro_rewrite_preview() and
# the tests see exactly what a run would. `code_text_list` is the code per
# script (an R Markdown file's chunks, a notebook's cells), named by file;
# `files` has `file_name` and `file_path` (code_check's table); `plan` and
# `structure_df` as in the module. Returns a list with `io`, `script_paths`,
# `rewrite_list`, `order_tbl`, `script_places`, `run_dirs`, and for R
# `here_roots` and `here_dirs`.
.repro_plan_rewrites <- function(code_text_list, files, plan, structure_df = NULL, lang = "R") {
  n <- length(code_text_list)
  io <- repro_file_io(code_text_list, lang)
  if (identical(lang, "R")) io$file_path <- .repro_order_path(files)
  script_paths <- .repro_script_path(files)
  # each plan file's place on disk, looked up once for all scripts
  plan_sources <- if (n > 0 && !is.null(plan) && nrow(plan) > 0 && !is.null(structure_df) &&
                      all(c("file_name", "target_path") %in% names(plan)) &&
                      all(c("file_name", "file_location") %in% names(structure_df)))
    .repro_plan_sources(plan, structure_df) else NULL
  plan_names <- if (n > 0) .repro_plan_names(plan) else NULL
  rewrite_list <- lapply(seq_len(n), function(i)
    repro_rewrite_paths(code_text_list[[i]], files$file_name[i], plan, lang,
                        structure_df = structure_df, script_path = script_paths[i],
                        plan_sources = plan_sources, plan_names = plan_names))
  names(rewrite_list) <- files$file_name
  order_tbl <- repro_run_order(io)
  script_places <- .repro_script_places(files)
  # the folder each script runs from
  run_dirs <- .repro_run_folders(script_places, code_text_list, plan, order_tbl, lang)
  here_roots <- here_dirs <- NULL
  if (identical(lang, "R")) {
    # where here() starts for each script (see .repro_here_roots() and the .here
    # marks the module writes with the scripts): a path given to here() counts
    # from there
    here_roots <- .repro_here_roots(code_text_list, run_dirs, plan)
    here_dirs <- vapply(seq_along(run_dirs), function(i)
      .repro_here_start(run_dirs[i], here_roots[i], plan), character(1))
  }
  # a reference that works as written stays as it is
  rewrite_list <- stats::setNames(lapply(seq_along(rewrite_list), function(i)
    .repro_keep_working_refs(rewrite_list[[i]], plan, script_paths[i], run_dirs[i],
                             here_dir = if (is.null(here_dirs)) "." else here_dirs[i])),
    names(rewrite_list))
  # a folder on the authors' computer held in a variable gets the deposit's folder
  if (identical(lang, "R"))
    rewrite_list <- stats::setNames(lapply(seq_along(rewrite_list), function(i)
      .repro_apply_folder_vars(rewrite_list[[i]],
                               .repro_folder_vars(code_text_list[[i]], plan, run_dirs[i],
                                                  rw = rewrite_list[[i]]))), names(rewrite_list))
  # a folder the script lists, where the deposit holds it (#578, item 2)
  rewrite_list <- stats::setNames(lapply(seq_along(rewrite_list), function(i) {
    d <- rewrite_list[[i]]
    lf <- .repro_listed_folders(code_text_list[[i]], plan, run_dirs[i], lang)
    dplyr::bind_rows(d, lf[!lf$ref %in% d$ref, , drop = FALSE])
  }), names(rewrite_list))
  list(io = io, script_paths = script_paths, rewrite_list = rewrite_list, order_tbl = order_tbl,
       script_places = script_places, run_dirs = run_dirs, here_roots = here_roots,
       here_dirs = here_dirs)
}

# What reproducibility_check would run, without running it: each R and Python
# script of the folder `dir` (a deposit) as written and as the module rewrites
# it (paths, setwd(), writes, Windows slashes), from .repro_plan_rewrites() and
# repro_write_scripts(). For tests and for checking a change to the rewrites on
# many deposits. Returns a data frame with `file_name`, `lang`, `run_dir`,
# `original` and `rewritten` (each the code joined by "\n").
.repro_rewrite_preview <- function(dir) {
  dir <- normalizePath(dir, winslash = "/")
  rel <- list.files(dir, recursive = TRUE, all.files = TRUE)
  rel <- rel[!grepl("(^|/)(\\.git|__MACOSX)/", rel)]
  structure_df <- data.frame(file_name = basename(rel), file_path = rel,
                             file_location = file.path(dir, rel))
  plan <- .repro_package_plan(structure_df)
  out <- list()
  for (lang in c("R", "Python")) {
    rx <- if (lang == "R") "\\.(r|rmd|qmd)$" else "\\.(py|ipynb)$"
    k <- grepl(rx, rel, ignore.case = TRUE)
    if (!any(k)) next
    files <- structure_df[k, , drop = FALSE]
    files$file_name <- files$file_path
    code <- lapply(files$file_location, function(p) {
      if (grepl("\\.(rmd|qmd)$", p, ignore.case = TRUE)) code_extract_r(p)
      else if (grepl("\\.ipynb$", p, ignore.case = TRUE)) code_extract_py(p)
      else code_read(p)
    })
    names(code) <- files$file_name
    rp <- .repro_plan_rewrites(code, files, plan, structure_df, lang)
    root <- tempfile("rewrite_preview_")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    wt <- suppressMessages(repro_write_scripts(code, rp$rewrite_list, plan, root, lang = lang,
                                               script_paths = rp$script_places, writes_in_place = TRUE,
                                               run_dirs = rp$run_dirs))
    out[[lang]] <- data.frame(
      file_name = wt$file_name, lang = lang, run_dir = rp$run_dirs,
      original = vapply(code[wt$file_name], paste, character(1), collapse = "\n"),
      rewritten = vapply(wt$script_path, function(p) paste(.utf8_lines(readLines(p, warn = FALSE)), collapse = "\n"),
                         character(1)),
      row.names = NULL)
  }
  if (!length(out)) return(data.frame(file_name = character(0), lang = character(0), run_dir = character(0),
                                      original = character(0), rewritten = character(0)))
  dplyr::bind_rows(out)
}

#' Rewrite only the references that cannot work as written
#'
#' Every script runs in the repository as the authors organised it, with every
#' file at its own path, from the folder `.repro_run_folders()` chooses. A
#' reference is then:
#' * left as written when it names a file's path from the top
#'   (`"raw_data/scan1/log.csv"`), also when other files share the name (20
#'   scan folders each with a `log.csv`), and when it is a relative path that
#'   names no file and no file with its name was found, or the file found has a
#'   path that ends in the path as written: the code probably joins it with a
#'   folder of its own (`os.path.join(base, "fig7/x.csv")`), and rewriting it
#'   to the full path gave `processed_data/fig7/processed_data/fig7/x.csv`;
#' * rewritten to the one file with its name elsewhere in the repository when
#'   it names no file as written (`"./data/x.csv"` with the file in
#'   `exploratory/`): the authors moved or left out a folder when they
#'   deposited;
#' * rewritten to the file's path from the top when it names a file relative
#'   to the script's own folder (`source("helpers.R")`,
#'   `"../raw_data/scores.csv"`), since the script does not run from there;
#' * rewritten as [repro_rewrite_paths()] found, by the file's name, when it
#'   is an absolute path (`Z:/Strontium/...` on the author's computer) or
#'   goes up out of the package.
#'
#' A reference left as written is marked `as_written`; it is not counted as
#' rewritten, and not as a missing input, unless it names no file and no file
#' with its name is in the repository. Another exception is a file the
#' package has only inside an archive, read at the path unpacking it would
#' give: as the package is, that path does not exist, so the reference is
#' not found, and the file becomes a missing input (`in_archive` in
#' [repro_missing_inputs()]).
#'
#' @param rw a [repro_rewrite_paths()] result for one script
#' @param plan the package layout's plan ([.repro_package_plan()])
#' @param script_path the script's own path in the package
#' @param run_dir the folder the script runs from, from the top of the package
#'   (see `.repro_run_folders()`); a reference works as written when it names a
#'   file counted from there, and a rewritten path is counted from there too
#' @param here_dir the folder `here()` starts in, from the top of the package
#'   (see `.repro_here_start()`): a path that is the one argument of `here()`
#'   (`in_here`) counts from there, not from `run_dir`
#' @returns `rw` with a logical `as_written` column
#' @keywords internal
.repro_keep_working_refs <- function(rw, plan, script_path = NA_character_, run_dir = ".",
                                     here_dir = ".") {
  rw$as_written <- rep(FALSE, nrow(rw))
  if (!nrow(rw) || is.null(plan) || !nrow(plan)) return(rw)
  is_call <- if ("is_call" %in% names(rw)) rw$is_call %in% TRUE else rep(FALSE, nrow(rw))
  ref <- sub("^(\\./)+", "", gsub("\\\\", "/", rw$ref))
  absolute <- grepl("^([A-Za-z]:/|/|~)", ref)
  # here("data/x.csv") counts from where here() starts: rewritten from the folder
  # the script runs from, here("JohnstoneStrait/dateModPars.csv") became
  # here("../data/dateModPars.csv"), above the top (10.1111/1365-2656.12852; #575, item 6)
  in_here <- if ("in_here" %in% names(rw)) rw$in_here %in% TRUE & !absolute else rep(FALSE, nrow(rw))
  if (is.null(here_dir) || length(here_dir) != 1 || is.na(here_dir)) here_dir <- "."
  dir_of <- ifelse(in_here, here_dir, run_dir)
  # the path from the top, when the reference names a file relative to the
  # script's own folder
  script_dir <- if (length(script_path) == 1 && !is.na(script_path) && nzchar(script_path))
    dirname(gsub("\\\\", "/", script_path)) else "."
  from_script <- vapply(ref, function(r) {
    if (grepl("^([A-Za-z]:/|/|~)", r)) return(NA_character_)
    p <- .repro_norm_rel(if (script_dir %in% c(".", "")) r else file.path(script_dir, r))
    if (!is.na(p) && p %in% plan$target_path) p else NA_character_
  }, character(1), USE.NAMES = FALSE)
  from_run <- vapply(seq_along(ref), function(i) {
    r <- ref[i]
    if (grepl("^([A-Za-z]:/|/|~)", r)) return(NA_character_)
    .repro_norm_rel(if (dir_of[i] %in% c(".", "")) r else file.path(dir_of[i], r))
  }, character(1), USE.NAMES = FALSE)
  in_place <- !is_call & !is.na(from_run) & from_run %in% plan$target_path
  relocate <- !in_place & !is_call & !is.na(from_script)
  up <- grepl("(^|/)\\.\\.(/|$)", ref)
  # a path built by sprintf()/file.path() is kept unless it holds an absolute path
  # ("/" alone is a separator, as in paste(dir, "x.csv", sep = "/"), not a path
  # from the top of the computer: such a call was rewritten as a whole; #648)
  absolute_call <- is_call & grepl("[\"']([A-Za-z]:[/\\\\]|/[^\"'/]|~)", rw$ref, perl = TRUE)
  keep <- in_place | (!relocate & ((is_call & !absolute_call) | (!is_call & !absolute & !up)))
  # a name spelled otherwise than the file's does not work as written
  if ("name_in_deposit" %in% names(rw)) keep <- keep & is.na(rw$name_in_deposit)
  tgt <- if ("target" %in% names(rw)) sub("^(\\./)+", "", gsub("\\\\", "/", rw$target)) else rep(NA_character_, nrow(rw))
  # A path that names no file, while repro_rewrite_paths() found the one file with
  # that name elsewhere in the repository: the authors moved or left out a folder
  # when they deposited (`./data/x.csv` with the file in `exploratory/`), and the
  # path is pointed there (#568). Not when the file's path ends in the path as
  # written: the code then probably joins it to a folder of its own
  # (`os.path.join(base, "fig7/x.csv")`).
  found <- !is.na(tgt) & nzchar(tgt) & rw$matched %in% TRUE & !(rw$ambiguous %in% TRUE)
  # A file at the top named as it is there is no joined path: the authors ran the
  # script from the top, while here it runs from its own folder. In
  # 10.1002/pan3.10310 the data, a deposit of its own, lies at the top, and
  # "./kilimanjaro_..._questionnaire.csv" was kept as written and not found (#568).
  joined <- found & endsWith(tolower(tgt), paste0("/", tolower(ref)))
  # A bare name is not joined as a whole: where it stands in a joining call
  # (file.path(dir, "x.csv")), that place is left as written when the rewrite
  # is applied (.repro_path_piece() in .repro_apply_rewrites()), while the same
  # name read directly elsewhere in the script is still pointed to its file.
  # Kept or rewritten for the whole script, one joined place kept a direct
  # read.csv("x.csv") from being pointed to the file (#648).
  joined <- joined & grepl("/", ref, fixed = TRUE)
  # the one argument of here() is joined to nothing but where here() starts
  joined <- joined & !in_here
  keep <- keep & !(!in_place & !is_call & !absolute & !up & found & !joined)
  # A name several files of the deposit have, none of which the path as written
  # names, is not one that works as written: it was kept, and its mark as
  # ambiguous was taken away, so paths_ambiguous did not count it (#575, item 3).
  keep <- keep & !(!in_place & rw$ambiguous %in% TRUE)
  # a path that names no file, with no file of its name in the repository, stays
  # as written and is a missing input
  absent <- keep & !in_place & !is_call & !(rw$matched %in% TRUE)
  # A file found by name only inside an archive ("data.zip/data/x.csv"),
  # read at the path unpacking the archive would give it ("data/x.csv"): the
  # code runs on the package as it is, where that path does not exist, so the
  # reference is not found, and the file is a missing input (#520, item 2).
  arch_re <- "(^|/)[^/]+\\.(zip|tar|tgz|tar\\.gz)/"
  unpacked <- sub(arch_re, "\\1", tgt)
  in_archive <- keep & !in_place & !is.na(tgt) & grepl(arch_re, tgt) &
    (unpacked == ref | endsWith(unpacked, paste0("/", ref)))
  keep <- keep & !in_archive

  rw$matched[relocate] <- TRUE
  rw$ambiguous[relocate] <- FALSE
  rw$target[relocate] <- from_script[relocate]
  rw$as_written <- keep
  rw$matched[keep] <- TRUE
  rw$ambiguous[keep] <- FALSE
  rw$target[keep] <- rw$ref[keep]
  rw$matched[in_archive] <- FALSE
  rw$target[in_archive] <- NA_character_
  rw$matched[absent] <- FALSE
  # a rewritten path counts from where the script runs, or where here() starts
  moved <- !keep & !is.na(rw$target) & nzchar(rw$target)
  rw$target[moved] <- vapply(which(moved), function(i) .repro_rel_from(rw$target[i], dir_of[i]),
                             character(1))
  rw
}

# The folder here() starts in for a script that runs from `run_dir` (both from the
# top of the package): the folder .repro_here_roots() chose (`here_root`), else the
# nearest folder at or above `run_dir` with a project's mark (.here, .Rproj,
# DESCRIPTION, .git), else the top, which always gets a .here mark.
.repro_here_start <- function(run_dir, here_root, plan) {
  if (length(here_root) == 1 && !is.na(here_root)) return(here_root)
  files <- if (is.null(plan) || !nrow(plan)) character(0) else
    gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
  marked <- unique(tolower(dirname(files[grepl("(^|/)(\\.here|[^/]*\\.rproj|description|\\.git)$",
                                               files, ignore.case = TRUE)])))
  d <- if (length(run_dir) == 1 && !is.na(run_dir) && nzchar(run_dir)) gsub("\\\\", "/", run_dir) else "."
  while (!d %in% c(".", "")) {
    if (tolower(d) %in% marked) return(d)
    d <- dirname(d)
  }
  "."
}

# Every folder that holds a file of `files` (paths with "/"), at any depth.
.repro_folders_of <- function(files) {
  folders <- character(0)
  d <- dirname(files)
  while (length(d <- setdiff(d[d != "."], folders))) {
    folders <- c(folders, d)
    d <- dirname(d)
  }
  folders
}

# Folders on the authors' computer held in a variable (#568): `root <-
# "~/Data_to_publish/"` with `paste0(root, "2_data/")` and `source(paste0(root,
# "/1_scripts/0_FUNCTIONS.R"))` (10.1111/1365-2656.14164), or `dataDir <-
# "~/MGDrivE/Main/SoftwarePaper2"` with `file.path(dataDir, "Data/k.csv")`
# (10.1111/2041-210X.13318). The variable gets the folder of the deposit under
# which the most of the paths pasted to it exist, counted from `run_dir`, the
# folder the script runs from; the pasted pieces are then not rewritten on their
# own (they were, so "/1_scripts/0_FUNCTIONS.R" became "0_FUNCTIONS.R" after the
# author's folder). Only an absolute folder ("C:/...", "/...", "~/...") is
# changed, and only when at least one pasted path exists in the deposit, or a
# pasted file is in the deposit by its name (see below): a piece the script's
# rewrites `rw` point to a file, or without them, a name one file has. Returns a data frame:
# `value` (the folder as written), `target` (its new value), `keep_pieces`
# (whether the pasted pieces keep their own rewrites) and a list-column `pieces`
# (the texts pasted to it, as written).
.repro_folder_vars <- function(code_text, plan, run_dir = ".", rw = NULL) {
  empty <- data.frame(value = character(0), target = character(0), keep_pieces = logical(0))
  empty$pieces <- list()
  if (is.null(plan) || !nrow(plan) || !length(code_text)) return(empty)
  nc <- tryCatch(code_remove_comments(.utf8_lines(code_text), "R"), error = function(e) .utf8_lines(code_text))
  absolute_folder <- function(x) grepl("^([A-Za-z]:[/\\\\]|/|~)", x) & !grepl("\\.[A-Za-z0-9]{1,8}$", x)
  # Every value a variable is given, not only the last: in 10.1111/1365-2435.14620
  # main_address is set four times, to the folder with and without a final "/",
  # and only the last value was rewritten (#578, item 4)
  assigned <- .repro_simple_string_vars(nc, calls = TRUE, all = TRUE)
  assigned <- assigned[absolute_folder(assigned)]
  vars <- assigned[!duplicated(names(assigned), fromLast = TRUE)]
  if (!length(vars)) return(empty)
  # the rows of one variable: each value it is given, with the new folder, and a
  # final "/" where the value has one
  rows_for <- function(v, to, keep) {
    vals <- unique(assigned[names(assigned) == v])
    base <- sub("/+$", "", to)
    if (!nzchar(base)) base <- "."
    out <- data.frame(value = vals, target = ifelse(grepl("[/\\\\]$", vals), paste0(base, "/"), base),
                      keep_pieces = keep)
    out$pieces <- rep(list(pieces_of[[v]]), nrow(out))
    out
  }
  pieces_of <- list()
  joined <- paste(nc, collapse = "\n")
  files <- tolower(gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)]))
  folders <- .repro_folders_of(files)
  known <- c(files, folders)
  rows <- lapply(names(vars), function(v) {
    vq <- gsub("([.\\\\])", "\\\\\\1", v)
    pat <- paste0("\\b(?:paste0|file\\.path|paste)\\s*\\(\\s*", vq, "\\s*,\\s*(['\"])([^'\"\n]*)\\1")
    hits <- regmatches(joined, gregexpr(pat, joined, perl = TRUE))[[1]]
    if (!length(hits)) return(NULL)
    pieces <- unique(sub(pat, "\\2", hits, perl = TRUE))
    pieces_of[[v]] <<- pieces
    rel <- sub("/+$", "", sub("^[/\\\\]+", "", gsub("\\\\", "/", pieces)))
    rel <- rel[nzchar(rel)]
    if (!length(rel)) return(NULL)
    # "../2_data/x.csv" counts from the folder too (10.1111/1365-2656.14164)
    score <- vapply(c(".", folders), function(f) {
      p <- vapply(if (f == ".") rel else file.path(f, rel), .repro_norm_rel, character(1), USE.NAMES = FALSE)
      sum(tolower(p[!is.na(p)]) %in% known)
    }, numeric(1))
    if (max(score) < 1) {
      # No pasted path exists as written, but a pasted file is in the deposit by
      # its name, and the path rewrite points the piece there, counted from the
      # run folder: the folder then becomes the run folder, and the piece keeps
      # its rewrite. In 10.1111/1365-2435.14620 "obsSurvival_Temperature_dfs/
      # observed_surv_df.xlsx" is in DATA.zip/DATA/..., and main_address stayed
      # the authors' folder (#578, item 4).
      by_name <- if (!is.null(rw) && nrow(rw))
        pieces[pieces %in% rw$ref[rw$matched %in% TRUE & !(rw$ambiguous %in% TRUE) &
                                    !is.na(rw$target) & !(rw$as_written %in% TRUE)]]
      else {
        # without the rewrites, a name that one file of the deposit has
        named <- tolower(basename(rel[grepl("\\.[A-Za-z0-9]{1,8}$", rel)]))
        named[vapply(named, function(b) sum(basename(files) == b) == 1, logical(1))]
      }
      if (!length(by_name)) return(NULL)
      # "./" with every value, so paste0() and file.path() both still join
      out <- rows_for(v, ".", TRUE)
      out$target <- "./"
      return(out)
    }
    best <- c(".", folders)[score == max(score)]
    # several equally good: the one nearest the script's own folder, else none
    near <- best[startsWith(paste0(tolower(run_dir), "/"), paste0(best, "/")) | best == "."]
    pick <- if (length(best) == 1) best else if (length(near)) near[which.max(nchar(near))] else NA
    if (is.na(pick)) return(NULL)
    # the original spelling of the folder, as case can matter
    if (pick != ".") {
      tp <- gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
      under <- tp[startsWith(tolower(tp), paste0(pick, "/"))]
      if (!length(under)) return(NULL)
      pick <- substr(under[1], 1, nchar(pick))
    }
    to <- dirname(.repro_rel_from(if (pick == ".") "./x" else file.path(pick, "x"), run_dir))
    rows_for(v, to, FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(empty)
  dplyr::bind_rows(rows)
}

# The folder here() should take as the project's top, for scripts that use it
# (#568). With no .Rproj, .here or the like in the deposit, here() starts in the
# folder the script runs from, so in 10.1111/1365-2664.14317 here("scripts",
# "functions.R") became /sandbox/scripts/scripts/functions.R. For each script,
# the folder at or above the one it runs from from which the most of its
# here("a", "b") paths exist; a `.here` file there makes here() start there. Not
# when a project marker already lies between. `code_text_list` and `run_dirs`
# (folders from the top) are per script; returns per script the folder, from the
# top in the deposit's spelling, or NA (no here() paths, or none found).
.repro_here_roots <- function(code_text_list, run_dirs, plan) {
  out <- stats::setNames(rep(NA_character_, length(code_text_list)), names(code_text_list))
  if (is.null(plan) || !nrow(plan) || !length(code_text_list)) return(out)
  tp <- gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
  files <- tolower(gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)]))
  folders <- .repro_folders_of(files)
  known <- c(files, folders)
  markers <- unique(dirname(files[grepl("(^|/)(\\.here|[^/]*\\.rproj|description|\\.git)$", files)]))
  for (i in seq_along(code_text_list)) {
    txt <- paste(.utf8_lines(code_text_list[[i]]), collapse = "\n")
    calls <- regmatches(txt, gregexpr("\\bhere(?:::here)?\\s*\\(\\s*([\"'][^\"'\n]*[\"']\\s*,?\\s*)+\\)", txt, perl = TRUE))[[1]]
    if (!length(calls)) next
    paths <- vapply(calls, function(cl) {
      a <- regmatches(cl, gregexpr("[\"'][^\"'\n]*[\"']", cl))[[1]]
      paste(gsub("^[\"']|[\"']$", "", a), collapse = "/")
    }, character(1), USE.NAMES = FALSE)
    paths <- tolower(sub("/+$", "", gsub("/+", "/", paths)))
    chain <- tolower(run_dirs[[i]] %||% ".")
    while (!chain[length(chain)] %in% c(".", "")) chain <- c(chain, dirname(chain[length(chain)]))
    # "../data/x.csv" counts from the folder too: here("../data/dateModPars.csv")
    # from "scripts/" names "data/dateModPars.csv" (10.1111/1365-2656.12852; #575, item 6)
    score <- vapply(chain, function(f) {
      p <- vapply(if (f == ".") paths else file.path(f, paths), .repro_norm_rel, character(1), USE.NAMES = FALSE)
      sum(p[!is.na(p)] %in% known)
    }, numeric(1))
    if (max(score) < 1) next
    pick <- chain[which(score == max(score))[1]]
    # a marker at or below the pick, on the way from the run folder, wins already
    between <- chain[seq_len(match(pick, chain))]
    if (any(between %in% markers)) next
    under <- tp[startsWith(tolower(tp), paste0(pick, "/"))]
    out[i] <- if (pick == ".") "." else if (length(under)) substr(under[1], 1, nchar(pick)) else NA_character_
  }
  out
}

# Folders a script lists, with list.files(), dir(), list.dirs(), Sys.glob() or
# fs::dir_ls() in R and os.listdir(), os.scandir(), glob.glob() or
# Path(...).glob() in Python, rewritten to where the deposit holds them: in
# 10.1111/1365-2435.14241 list.files("../data/ir_data/control_forage_data/")
# found nothing, while the folder is in heatwave_data_07_25_22.zip/heatwave_data/,
# and the data frame had no columns (#578, item 2). code_file_refs() returns only
# file names, so the path rewrite never saw the folder. A folder that works as
# written from `run_dir` stays. Otherwise its last parts are compared with the
# folders of the plan, as many as match, and it is rewritten only when that
# leaves one folder, counted from `run_dir`, with its final "/" kept. For a glob
# pattern ("data/*.csv") the folder before the pattern counts. Returns rows in
# the form of repro_rewrite_paths(), for the rewrites of the script.
.repro_listed_folders <- function(code_text, plan, run_dir = ".", lang = "R") {
  empty <- data.frame(ref = character(0), basename = character(0), matched = logical(0),
                      target = character(0), ambiguous = logical(0), n_candidates = integer(0),
                      is_call = logical(0), name_in_code = character(0), name_in_deposit = character(0),
                      as_written = logical(0))
  if (is.null(plan) || !nrow(plan) || !length(code_text)) return(empty)
  txt <- paste(tryCatch(code_remove_comments(.utf8_lines(code_text), lang), error = function(e) .utf8_lines(code_text)),
               collapse = "\n")
  pat <- if (identical(lang, "Python"))
    "\\b(?:os\\.listdir|os\\.scandir|glob\\.i?glob|Path)\\s*\\(\\s*([\"'])([^\"'\n]+)\\1" else
    "\\b(?:list\\.files|list\\.dirs|dir|Sys\\.glob|(?:fs::)?dir_ls)\\s*\\(\\s*(?:path\\s*=\\s*)?([\"'])([^\"'\n]+)\\1"
  hits <- regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1]]
  if (identical(lang, "Python")) {
    # Path("x") only when it is listed: Path("x").glob() or .iterdir()
    listed <- function(h) {
      at <- gregexpr(h, txt, fixed = TRUE)[[1]]
      after <- substring(txt, at + nchar(h), at + nchar(h) + 40)
      any(grepl("^\\s*\\)\\s*\\.(?:r?glob|iterdir)\\b", after, perl = TRUE))
    }
    keep <- vapply(hits, function(h) !startsWith(h, "Path") || listed(h), logical(1), USE.NAMES = FALSE)
    hits <- hits[keep]
  }
  refs <- unique(sub(paste0("(?s)", pat), "\\2", hits, perl = TRUE))
  if (!length(refs)) return(empty)
  files <- gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
  folders <- .repro_folders_of(files)
  if (!length(folders)) return(empty)
  folder_parts <- strsplit(tolower(folders), "/", fixed = TRUE)
  rows <- lapply(refs, function(ref) {
    r <- gsub("\\\\+", "/", ref)
    glob <- grepl("[*?]", basename(r))
    dir_part <- if (glob) dirname(r) else sub("/+$", "", r)
    rest <- if (glob) basename(r) else ""
    # works as written from where the script runs
    from_run <- if (grepl("^([A-Za-z]:/|/|~)", dir_part)) NA_character_ else
      .repro_norm_rel(if (run_dir %in% c(".", "")) dir_part else file.path(run_dir, dir_part))
    if (!is.na(from_run) && tolower(from_run) %in% tolower(folders)) return(NULL)
    parts <- strsplit(tolower(dir_part), "/", fixed = TRUE)[[1]]
    parts <- parts[nzchar(parts) & !parts %in% c(".", "..", "~") & !grepl("^[a-z]:$", parts)]
    if (!length(parts)) return(NULL)
    shared <- vapply(folder_parts, function(fp) {
      n <- min(length(fp), length(parts))
      same <- rev(fp)[seq_len(n)] == rev(parts)[seq_len(n)]
      if (all(same)) n else which(!same)[1] - 1L
    }, integer(1))
    best <- which(shared == max(shared))
    if (max(shared) < 1 || length(best) != 1) return(NULL)
    to <- .repro_rel_from(folders[best], run_dir)
    to <- if (glob) paste0(to, "/", rest) else paste0(to, if (grepl("[/\\\\]$", ref)) "/" else "")
    data.frame(ref = ref, basename = basename(dir_part), matched = TRUE, target = to, ambiguous = FALSE,
               n_candidates = 1L, is_call = FALSE, name_in_code = NA_character_,
               name_in_deposit = NA_character_, as_written = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) empty else dplyr::bind_rows(rows)
}

# Apply .repro_folder_vars() to one script's rewrites: a row for each folder's
# new value, and the pasted pieces no longer rewritten on their own.
.repro_apply_folder_vars <- function(rw, fv) {
  if (is.null(fv) || !nrow(fv)) return(rw)
  # pieces of a folder that became the run folder keep their rewrites (#578, item 4)
  dropped <- unlist(fv$pieces[!(fv$keep_pieces %in% TRUE)])
  if (nrow(rw)) rw <- rw[!rw$ref %in% dropped, , drop = FALSE]
  # such a piece is now joined to the run folder, so it is rewritten although
  # it is a piece of a path (.repro_path_piece()), as before #648
  kept <- unlist(fv$pieces[fv$keep_pieces %in% TRUE])
  if (nrow(rw) && length(kept)) {
    if (!"whole" %in% names(rw)) rw$whole <- FALSE
    rw$whole[rw$ref %in% kept] <- TRUE
  }
  add <- data.frame(ref = fv$value, basename = basename(gsub("\\\\", "/", fv$value)), matched = TRUE,
                    target = fv$target, ambiguous = FALSE, n_candidates = 1L, is_call = FALSE,
                    name_in_code = NA_character_, name_in_deposit = NA_character_, as_written = FALSE,
                    whole = TRUE)
  dplyr::bind_rows(rw, add)
}

# A path from the top of the package, counted from folder `dir` of the package.
.repro_rel_from <- function(path, dir = ".") {
  if (dir %in% c(".", "")) return(path)
  a <- strsplit(gsub("\\\\", "/", dir), "/", fixed = TRUE)[[1]]
  b <- strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1]]
  n <- min(length(a), length(b) - 1L)
  same <- if (n > 0) which(a[seq_len(n)] != b[seq_len(n)]) else integer(0)
  common <- if (length(same)) same[1] - 1L else n
  paste(c(rep("..", length(a) - common), b[seq.int(common + 1L, length(b))]), collapse = "/")
}

# The folder each script runs from, in the package layout. A path in code counts
# from the folder the authors ran it in, which is not recorded: their own folder,
# or the top of their project. Of 271 failures on a file in the listing, 96 would
# find it from the script's own folder and 59 from a folder above, also when the
# name is only known while the script runs, which no rewriting can follow (#568,
# item 4). So each script runs from the folder at or above its own from which the
# most of the files and folders it names exist. On a tie: the nearest folder with an
# .Rproj file, which is where RStudio runs a project, else the script's own folder.
# A script run with source() takes the folder of the script that sources it, since
# source() does not change the working folder.
# `places` are the scripts' paths from the top (.repro_script_places()); returns
# one folder per script from the top, "." being the top.
.repro_run_folders <- function(places, code_text_list, plan, order_tbl, lang = "R") {
  out <- rep(".", length(places))
  if (is.null(plan) || !nrow(plan)) return(out)
  files <- tolower(gsub("\\\\", "/", plan$target_path))
  folders <- .repro_folders_of(files)
  rproj <- dirname(files[grepl("\\.rproj$", files)])
  known <- c(files, folders)
  # The paths each script names, counted from each folder it could run from.
  # They are looked up in the listing in one go for all scripts, below: a lookup
  # per script and folder read the whole listing each time (#839).
  tried <- lapply(seq_along(places), function(i) {
    own <- dirname(tolower(gsub("\\\\", "/", places[i])))
    chain <- own
    while (!chain[length(chain)] %in% c(".", "")) chain <- c(chain, dirname(chain[length(chain)]))
    if (length(chain) == 1) return(NULL)
    # every quoted text counts: only what exists in the package adds to the score,
    # and a name also appears outside read calls: os.listdir("raw/scan1")
    code <- iconv(code_text_list[[i]], "", "UTF-8", sub = "")
    code <- tryCatch(code_remove_comments(code, lang), error = function(e) code)
    quoted <- unlist(regmatches(code, gregexpr("[\"'][^\"'\n]+[\"']", code)))
    refs <- tolower(gsub("\\\\", "/", unique(gsub("^[\"']|[\"']$", "", quoted))))
    refs <- refs[!grepl("^([a-z]:/|/|~)|://|[%{}$*]", refs)]
    from <- lapply(chain, function(dir)
      vapply(refs, function(r) .repro_norm_rel(if (dir == ".") r else file.path(dir, r)),
             character(1), USE.NAMES = FALSE))
    list(chain = chain, from = unlist(from), dir = rep(seq_along(chain), each = length(refs)),
         in_folder = rep(grepl("/", refs, fixed = TRUE), length(chain)))
  })
  from <- as.character(unlist(lapply(tried, `[[`, "from")))
  in_folder <- as.logical(unlist(lapply(tried, `[[`, "in_folder")))
  # a file written into a folder of the project counts by its folder
  found <- !is.na(from) & (from %in% known | (in_folder & dirname(from) %in% folders))
  last <- cumsum(vapply(tried, function(x) length(x$from), integer(1)))
  for (i in seq_along(places)) {
    if (is.null(tried[[i]])) next
    chain <- tried[[i]]$chain
    n_from <- length(tried[[i]]$from)
    score <- tabulate(tried[[i]]$dir[found[last[i] - n_from + seq_len(n_from)]], nbins = length(chain))
    best <- chain[score == max(score)]
    pick <- if (any(best %in% rproj)) best[best %in% rproj][1] else best[1]
    # the original spelling of the folder, as case can matter on the system that runs it
    depth <- length(chain) - match(pick, chain)
    orig <- dirname(gsub("\\\\", "/", places[i]))
    parts <- strsplit(orig, "/", fixed = TRUE)[[1]]
    out[i] <- if (pick == "." || depth <= 0) "." else paste(parts[seq_len(depth)], collapse = "/")
  }
  edges <- attr(order_tbl, "source_edges")
  if (!is.null(edges) && nrow(edges)) {
    fn <- names(code_text_list)
    for (round in 1:5) for (k in seq_len(nrow(edges))) {
      from <- match(edges$from[k], fn); to <- match(edges$to[k], fn)
      if (!is.na(from) && !is.na(to) && !edges$to[k] %in% edges$from) out[from] <- out[to]
    }
  }
  out
}

# Paths in a script that count from the script's own folder (package layout)
#
# Every script runs from the top of the package, but a script made in its own
# folder (or in an RStudio project, whose .Rproj folder is the working
# directory) writes `"Data/x_processed.csv"` into a `Data/` folder beside it.
# From the top that folder does not exist, and the write stopped with "Cannot
# open file for writing"; a later script reading the written file stopped too
# (#523, item 3). Reads of the package's own files are already rewritten
# (.repro_keep_working_refs()), but a file the code makes is not one of them.
#
# So every quoted relative path whose folder does not exist from the top, but
# does from the script's .Rproj folder or its own folder (in that order), is
# rewritten to its path from the top. A path given as a later piece of a
# joining call (`file.path(base, "fig7/x.csv")`, `os.path.join(...)`) is left
# alone: the code joins it with a folder of its own. `txt` is the script's
# lines, `script_path` its path from the top, and `plan` the package
# layout's plan (.repro_package_plan()); returns `txt` with those paths
# rewritten.
.repro_relocate_relative_paths <- function(txt, script_path, plan) {
  if (!length(txt) || is.null(plan) || !nrow(plan) ||
      is.na(script_path) || !nzchar(script_path)) return(txt)
  files <- gsub("\\\\", "/", plan$target_path)
  folders <- .repro_folders_of(files)
  if (!length(folders)) return(txt)
  script_dir <- dirname(gsub("\\\\", "/", script_path))
  # the nearest folder at or above the script's that holds an .Rproj file
  rproj <- dirname(files[grepl("\\.Rproj$", files, ignore.case = TRUE)])
  up <- script_dir
  proj_dir <- NA_character_
  repeat {
    if (up %in% rproj) { proj_dir <- up; break }
    if (up == ".") break
    up <- dirname(up)
  }
  bases <- unique(stats::na.omit(c(proj_dir, script_dir)))
  bases <- bases[bases != "."]
  if (!length(bases)) return(txt)

  relocate <- function(s) {
    p <- gsub("\\\\", "/", s)
    if (grepl("^([A-Za-z]:/|/|~)|://", p) || !grepl("/", p, fixed = TRUE)) return(s)
    dir <- if (endsWith(p, "/")) sub("/+$", "", p) else dirname(p)
    top <- .repro_norm_rel(dir)
    # a path going up out of the top ("../Data/x.csv") is tried from the bases
    if (!is.na(top) && (top %in% c("", ".") || top %in% folders)) return(s)
    for (b in bases) {
      from_base <- .repro_norm_rel(file.path(b, dir))
      if (!is.na(from_base) && from_base %in% folders) {
        out <- .repro_norm_rel(file.path(b, p))
        return(if (endsWith(p, "/")) paste0(out, "/") else out)
      }
    }
    s
  }
  join_pat <- "(file\\.path|os\\.path\\.join|paste0?|Path|here)\\s*\\([^()]*,\\s*$"
  lit_pat <- "(['\"])([^'\"\n]*/[^'\"\n]*)\\1"
  for (i in grep(lit_pat, txt, perl = TRUE)) {
    m <- gregexpr(lit_pat, txt[i], perl = TRUE)
    hits <- regmatches(txt[i], m)[[1]]
    starts <- m[[1]]
    new <- vapply(seq_along(hits), function(k) {
      before <- substr(txt[i], 1, starts[k] - 1)
      if (grepl(join_pat, before, perl = TRUE)) return(hits[k])
      q <- substr(hits[k], 1, 1)
      inner <- substr(hits[k], 2, nchar(hits[k]) - 1)
      paste0(q, relocate(inner), q)
    }, character(1))
    regmatches(txt[i], m) <- list(new)
  }
  txt
}

# The first lines of a script's console output, which are searched for
# statistical results. read_r_output() reads about 700 lines a second, so a
# script that printed a growing table in a loop (millions of lines in its 300
# seconds) kept the check busy for most of an hour after the script had been
# stopped, and the job ran into its 60-minute limit with no report (#523,
# item 2: OSF sq8y6). `metacheck.repro_output_max_lines` (default 20000) sets
# the number of lines. `txt` is one string or a vector of lines; the result
# has the same form, with attribute `n_lines` (the number of lines before
# cutting) when it was cut.
.repro_output_head <- function(txt, max_lines = getOption("metacheck.repro_output_max_lines", 20000L)) {
  if (!length(txt) || anyNA(txt) || !is.finite(max_lines)) return(txt)
  if (length(txt) > 1) {
    if (length(txt) <= max_lines) return(txt)
    return(structure(txt[seq_len(max_lines)], n_lines = length(txt)))
  }
  nl <- gregexpr("\n", txt, fixed = TRUE)[[1]]
  if (nl[1] == -1 || length(nl) < max_lines) return(txt)
  structure(substr(txt, 1, nl[max_lines] - 1), n_lines = length(nl) + 1)
}

# The report's note on scripts whose output was searched only in part: `cut`
# is a named vector, script name -> its number of output lines. NULL when
# nothing was cut.
.repro_output_cut_note <- function(cut,
                                   max_lines = getOption("metacheck.repro_output_max_lines", 20000L)) {
  if (!length(cut)) return(NULL)
  sprintf("*Statistical results were searched for in the first %s lines of the output of %s, to keep the check within its time.*",
          format(max_lines, big.mark = ","),
          paste(sprintf("`%s` (%s lines)", names(cut), format(cut, big.mark = ",", trim = TRUE)),
                collapse = ", "))
}

# A relative path with "." and ".." resolved ("code/../raw_data/x.csv" ->
# "raw_data/x.csv"); NA when it goes above the top.
.repro_norm_rel <- function(path) {
  out <- character(0)
  for (part in strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1]]) {
    if (part %in% c("", ".")) next
    if (part == "..") {
      if (!length(out)) return(NA_character_)
      out <- out[-length(out)]
    } else out <- c(out, part)
  }
  paste(out, collapse = "/")
}

# The repository's own files a Python file imports, and the files those import in
# turn: `start` is a file name of `code_text_list`, `paths` their places. The
# folders a script needs on Python's search path follow from all their imports:
# 10.1111/2041-210X.14007's scripts/run.py imports run_NNs, which imports the
# package fluxrgnn at the top of the repository (#568).
# `imports` is .repro_py_import_names() of all files, read once for all scripts;
# `links`, from .repro_py_import_links(), can be passed to reuse it too.
.repro_py_local_closure <- function(imports, paths, start, links = .repro_py_import_links(imports, paths)) {
  fns <- names(imports)
  seen <- rep(FALSE, length(fns))
  todo <- match(start, fns)
  todo <- todo[!is.na(todo)]
  seen[todo] <- TRUE
  while (length(todo)) {
    nxt <- unique(unlist(links[todo], use.names = FALSE))
    nxt <- nxt[!seen[nxt]]
    seen[nxt] <- TRUE
    todo <- nxt
  }
  setdiff(fns[seen], start)
}

# For each file, the positions of the repository's files it imports.
.repro_py_import_links <- function(imports, paths) {
  fns <- names(imports)
  paths <- gsub("\\\\", "/", ifelse(is.na(paths) | !nzchar(paths), fns, paths))
  stem <- tools::file_path_sans_ext(basename(paths))
  by_stem <- split(seq_along(stem), stem)
  lapply(imports, function(nm) unique(unlist(by_stem[intersect(nm, names(by_stem))], use.names = FALSE)))
}

# The module names each Python file imports ("a.b" gives a and b; "from a import
# b" gives a and b), by file.
.repro_py_import_names <- function(code_text_list) {
  lapply(code_text_list, function(txt) {
    txt <- txt[!grepl("^\\s*#", txt)]
    m1 <- regmatches(txt, regexec("^\\s*import\\s+([A-Za-z0-9_., ]+)", txt))
    m2 <- regmatches(txt, regexec("^\\s*from\\s+([A-Za-z0-9_.]+)\\s+import\\s+([A-Za-z0-9_, ()*]+)", txt))
    n1 <- unlist(lapply(m1, function(m) if (length(m) > 1)
      trimws(sub("\\s+as\\s+.*$", "", strsplit(m[[2]], ",")[[1]]))))
    n2 <- unlist(lapply(m2, function(m) if (length(m) > 2)
      c(m[[2]], trimws(sub("\\s+as\\s+.*$", "", strsplit(gsub("[()]", "", m[[3]]), ",")[[1]])))))
    unique(unlist(strsplit(as.character(c(n1, n2)), ".", fixed = TRUE)))
  })
}

#' Python files that other files of the run import
#'
#' A module such as `utils/data_handling.py` is not a script: it defines
#' functions for the scripts that import it, and run on its own it does
#' nothing, or fails on code meant to run only when imported. Like an R
#' script another script `source()`s, such a file is not run on its own. A
#' file with an `if __name__ == "__main__":` block is a script too, and still
#' runs.
#'
#' @param code_text_list named list of the Python files' code (names are
#'   file names)
#' @param paths the files' paths in the package (same order), for dotted
#'   imports (`from utils.data_handling import x`); `NULL` uses the names
#' @returns a named list: for each imported file, the files that import it
#' @keywords internal
.repro_py_imported <- function(code_text_list, paths = NULL) {
  fns <- names(code_text_list)
  if (!length(fns)) return(list())
  if (is.null(paths)) paths <- fns
  paths <- gsub("\\\\", "/", ifelse(is.na(paths) | !nzchar(paths), fns, paths))
  stem <- tools::file_path_sans_ext(basename(paths))
  # a package's __init__.py is imported by the package's (its folder's) name
  is_init <- stem == "__init__"
  stem[is_init] <- basename(dirname(paths[is_init]))
  # the module names each file imports: "a.b.c" gives a, b and c; "from . import
  # x" gives x
  imports <- .repro_py_import_names(code_text_list)
  is_main <- vapply(code_text_list, function(txt) {
    any(grepl("^\\s*if\\s+__name__\\s*==\\s*['\"]__main__['\"]", txt))
  }, logical(1))
  # Of several files with one module name, a file imports the one beside it, or
  # the one in the folder it names (from a.utils import x).
  dirs <- dirname(paths)
  repeated <- stem %in% stem[duplicated(stem)]
  imports_it <- function(j, i) {
    j != i && stem[[i]] %in% imports[[j]] &&
      (!repeated[[i]] || dirs[[j]] == dirs[[i]] || basename(dirs[[i]]) %in% imports[[j]])
  }
  # Only a .py file can be imported. `import audio` named the package's module,
  # and a tutorial notebook called audio.ipynb was taken as imported, so it was
  # never run (#568).
  importable <- grepl("\\.py$", paths, ignore.case = TRUE)
  out <- list()
  for (i in seq_along(fns)) {
    if (is_main[[i]] || stem[[i]] %in% c("", ".") || !importable[[i]]) next
    by <- fns[vapply(seq_along(fns), imports_it, logical(1), i = i)]
    if (length(by)) out[[fns[[i]]]] <- unique(by)
  }
  out
}

# The files `scripts` and the local modules they import, and the modules those
# import, by file name (see .repro_py_imported()): whose packages a run of these
# scripts needs (#593).
.repro_py_with_imports <- function(scripts, code_text_list, paths = NULL) {
  imp_by <- .repro_py_imported(code_text_list, paths)
  out <- scripts
  repeat {
    more <- setdiff(names(imp_by)[vapply(imp_by, function(by) any(by %in% out), logical(1))], out)
    if (!length(more)) break
    out <- c(out, more)
  }
  out
}

# Apply each resolved (matched, non-ambiguous, real target) rewrite of
# repro_rewrite_paths() to a script's text as a literal replacement. Fixed
# (non-regex) to avoid metacharacter surprises in file paths. A plain
# reference replaces just the path; an `is_call` row (sprintf()/paste()-family
# — see repro_rewrite_paths()) replaces the ENTIRE call with a bare literal
# string, since `ref` there is the whole call text: substituting only a
# substring inside it would leave the call's other arguments (e.g. `wd,
# wd_data` after the format string) orphaned in a now-broken expression.
#
# A plain reference is replaced only where it stands in quotes ("x.csv",
# 'x.csv', or \"x.csv\" inside a notebook's JSON). Replaced wherever the text
# appeared, the reference x.csv also changed "old_x.csv" into
# "old_data/study-x_data.csv", a file that does not exist.
# For each character of `text` (a whole script): the position of the innermost
# bracket, "(", "[" or "{", that holds it, 0 when none, and that bracket's
# closing position. Text in quotes and comments does not count. One pass over
# the script, for .repro_path_piece().
.repro_bracket_owner <- function(text) {
  ch <- strsplit(text, "", fixed = TRUE)[[1]]
  n <- length(ch)
  owner <- integer(n); close_at <- integer(n); comment <- logical(n)
  stack <- integer(0)
  in_str <- ""; triple <- FALSE; i <- 1L
  while (i <= n) {
    c1 <- ch[i]
    owner[i] <- if (length(stack)) stack[length(stack)] else 0L
    if (nzchar(in_str)) {
      if (c1 == "\\") { i <- i + 1L; if (i <= n) owner[i] <- owner[i - 1L] }
      else if (c1 == in_str) {
        if (!triple) in_str <- ""
        else if (i + 2L <= n && ch[i + 1L] == c1 && ch[i + 2L] == c1) {
          owner[i + 1L] <- owner[i]; owner[i + 2L] <- owner[i]; i <- i + 2L; in_str <- ""; triple <- FALSE
        }
      }
    } else if (c1 == "#") {
      while (i <= n && ch[i] != "\n") {
        owner[i] <- if (length(stack)) stack[length(stack)] else 0L; comment[i] <- TRUE; i <- i + 1L
      }
      next
    } else if (c1 %in% c("\"", "'", "`")) {
      in_str <- c1
      if (c1 != "`" && i + 2L <= n && ch[i + 1L] == c1 && ch[i + 2L] == c1) {
        triple <- TRUE; owner[i + 1L] <- owner[i]; owner[i + 2L] <- owner[i]; i <- i + 2L
      }
    } else if (c1 %in% c("(", "[", "{")) {
      stack <- c(stack, i)
    } else if (c1 %in% c(")", "]", "}") && length(stack)) {
      close_at[stack[length(stack)]] <- i
      stack <- stack[-length(stack)]
    }
    i <- i + 1L
  }
  list(chars = ch, owner = owner, close_at = close_at, comment = comment)
}

# Calls that join a name to a folder (with more than one part), and calls whose
# texts are patterns or replacements rather than file paths (#648)
.repro_join_fns <- c("file.path", "paste", "paste0", "str_c", "str_glue", "glue", "here", "path", "join",
                     "Path", "PurePath", "PosixPath", "WindowsPath")
.repro_regex_fns <- c("sub", "gsub", "regexpr", "gregexpr", "regexec", "regmatches", "grepl", "grep",
                      "str_replace", "str_replace_all", "str_detect", "str_extract", "str_extract_all",
                      "str_match", "str_remove", "str_remove_all", "str_split", "subn", "match", "search",
                      "compile", "findall", "finditer", "split", "fullmatch")

# Whether the quoted text from `from` (its opening quote) to `to` (its closing
# quote) in `text`, a whole script, is a piece the code joins to a folder
# itself, or no path at all, so that rewriting it to a whole path would put the
# folder in twice (#648): an argument of a joining call with more than one part
# (file.path(), paste0(), str_c(), here(), os.path.join(), Path()), next to a
# "/" or "+" (pathlib's `folder / "x.csv"`, `base + "/x.csv"`), an f-string or
# glue() text with a {}, one of several texts in a list (c(), list(), [], (),
# {}), or a text in a pattern call (sub(), re.sub(); "regex" functions of R,
# stringr and Python's re, by their name without the package). A name kept in a
# variable on its own (`f <- "x.csv"`) is a piece when that variable is used
# as one. `bo` is .repro_bracket_owner(text).
.repro_path_piece <- function(text, from, to, bo = .repro_bracket_owner(text), depth = 0L) {
  ch <- bo$chars; n <- length(ch)
  # in a comment: no code reads it, so it is left as it is
  if (isTRUE(bo$comment[from])) return(TRUE)
  space <- c(" ", "\t", "\n", "\r")
  prev_sig <- function(i) { while (i >= 1L && ch[i] %in% space) i <- i - 1L; if (i >= 1L) ch[i] else "" }
  next_sig <- function(i) { while (i <= n && ch[i] %in% space) i <- i + 1L; if (i <= n) ch[i] else "" }
  body <- paste(ch[from:to], collapse = "")
  # a Python f-string: f"{base}/x.csv"
  pre <- if (from > 1L) tolower(ch[max(1L, from - 2L):(from - 1L)]) else character(0)
  if ("f" %in% pre && grepl("{", body, fixed = TRUE)) return(TRUE)
  if (prev_sig(from - 1L) %in% c("/", "+") || next_sig(to + 1L) %in% c("/", "+")) return(TRUE)
  # the function before the "(" at `ob`, with its package or module
  # ("here::here", "os.path.join"); "" for another bracket
  fn_at <- function(ob) {
    if (ch[ob] != "(") return("")
    j <- ob - 1L
    while (j >= 1L && ch[j] %in% c(" ", "\t")) j <- j - 1L
    k <- j
    while (k >= 1L && grepl("[A-Za-z0-9_.:]", ch[k])) k <- k - 1L
    if (k < j) paste(ch[(k + 1L):j], collapse = "") else ""
  }
  n_args_at <- function(ob) {
    cl <- bo$close_at[ob]; if (cl == 0L) cl <- n
    inside <- if (cl - 1L >= ob + 1L) seq.int(ob + 1L, cl - 1L) else integer(0)
    1L + sum(ch[inside] == "," & bo$owner[inside] == ob)
  }
  is_list_at <- function(ob, fn) (ch[ob] == "(" && fn %in% c("c", "list", "")) || ch[ob] == "[" ||
    (ch[ob] == "{" && fn == "")
  ob <- bo$owner[from]
  if (ob > 0L) {
    fn <- fn_at(ob)
    base_fn <- sub("^.*(::|\\.)", "", fn)
    n_args <- n_args_at(ob)
    if (base_fn %in% .repro_regex_fns && nzchar(fn)) return(TRUE)
    if (base_fn %in% .repro_join_fns && n_args > 1L) return(TRUE)
    if (base_fn %in% c("glue", "str_glue") && grepl("{", body, fixed = TRUE)) return(TRUE)
    # one of several texts in a list: c("a.csv", "b.csv"), ["a.csv", "b.csv"],
    # a tuple or a dict, also when the list holds one text and stands in a
    # larger one: {"S4": ["x.csv"], "S5": ["y.csv"]} (5cx93_v2; #648)
    up <- ob
    while (up > 0L && is_list_at(up, fn_at(up))) {
      if (n_args_at(up) > 1L) return(TRUE)
      up <- bo$owner[up]
    }
    # a function of the authors' own that joins its argument to a folder:
    # derived_path <- function(f) file.path(DERIVED, f) (rxzpa_v1; #648)
    if (nzchar(base_fn) && !base_fn %in% c("c", "list") &&
        .repro_joining_function(text, base_fn)) return(TRUE)
  }
  # a name held in a variable on its own: a piece when the variable is used as one
  if (depth == 0L) {
    before <- paste(ch[max(1L, from - 200L):max(1L, from - 1L)], collapse = "")
    m <- regmatches(before, regexec("(?:^|\n)\\s*([A-Za-z_.][A-Za-z0-9_.]*)\\s*(?:<-|=)\\s*$", before,
                                    perl = TRUE))[[1]]
    if (length(m) == 2) {
      v <- m[2]
      hits <- gregexpr(paste0("(?<![A-Za-z0-9_.$])", gsub(".", "\\.", v, fixed = TRUE), "(?![A-Za-z0-9_.])"),
                       text, perl = TRUE)[[1]]
      for (h in hits[hits > 0]) {
        e <- h + nchar(v) - 1L
        # the variable being given a value is no use of it
        if (grepl("^\\s*(<-|=)(?!=)", substr(text, e + 1L, e + 5L), perl = TRUE)) next
        if (.repro_path_piece(text, h, e, bo, depth = 1L)) return(TRUE)
      }
    }
  }
  FALSE
}

# Whether the script `text` defines a function `fn` (R `fn <- function(x)`,
# Python `def fn(x)`) whose first argument it joins to a folder in the lines
# that follow: `derived_path <- function(f) file.path(DERIVED, f)`, `def
# out(name): return OUT / name` (#648). Also when it hands the argument on to
# another such function of the authors': `have_derived <- function(f)
# file.exists(derived_path(f))` (rxzpa_v1); `depth` stops a loop of functions
# that call each other.
.repro_joining_function <- function(text, fn, depth = 0L) {
  q <- gsub(".", "\\.", fn, fixed = TRUE)
  m <- regexpr(paste0("(?:(?<![A-Za-z0-9_.])", q, "\\s*(?:<-|=)\\s*function\\s*\\(|\\bdef\\s+", q, "\\s*\\()",
                      "\\s*([A-Za-z_.][A-Za-z0-9_.]*)"), text, perl = TRUE)
  if (m < 0) return(FALSE)
  st <- attr(m, "capture.start")[1]
  arg <- substr(text, st, st + attr(m, "capture.length")[1] - 1L)
  if (!nzchar(arg) || arg %in% c("self", "...")) return(FALSE)
  body <- substr(text, m + attr(m, "match.length"), m + attr(m, "match.length") + 800L)
  a <- gsub(".", "\\.", arg, fixed = TRUE)
  if (grepl(paste0("\\b(file\\.path|paste0?|str_c|here|path|join|Path)\\s*\\([^()]*(?<![A-Za-z0-9_.])", a,
                   "(?![A-Za-z0-9_.])|[/+]\\s*", a, "(?![A-Za-z0-9_.])|(?<![A-Za-z0-9_.])", a, "\\s*[/+]"),
            body, perl = TRUE)) return(TRUE)
  if (depth >= 3L) return(FALSE)
  # the argument handed on as the first argument of another function
  inner <- regmatches(body, gregexpr(paste0("(?<![A-Za-z0-9_.$])([A-Za-z_.][A-Za-z0-9_.]*)\\s*\\(\\s*", a,
                                            "\\s*[,)]"), body, perl = TRUE))[[1]]
  inner <- setdiff(unique(sub("\\s*\\(.*$", "", inner)), fn)
  any(vapply(inner, function(g) .repro_joining_function(text, g, depth + 1L), logical(1)))
}

# A call's text as .repro_format_call_refs() and .repro_redirect_writes() give it
# (comments and empty lines taken out), as a pattern that finds the call in the
# script as written: at each line break a comment, and comment or empty lines,
# may stand.
.repro_call_pattern <- function(call_text) {
  parts <- strsplit(call_text, "\n", fixed = TRUE)[[1]]
  paste0("\\Q", gsub("\\E", "\\E\\\\E\\Q", parts, fixed = TRUE), "\\E",
         collapse = "[ \t]*(?:#[^\n]*)?\n(?:[ \t]*(?:#[^\n]*)?\n)*")
}

# Replace `call_text` in `full` (a script joined by "\n") by `new`, every place
# or the first, keeping the script's number of lines: the lines the call loses
# are added as empty lines after the line the call ended on, where they cannot
# part the call from what follows it on that line (a pipe, a closing bracket).
.repro_replace_call <- function(full, call_text, new, all = TRUE) {
  pat <- .repro_call_pattern(call_text)
  m <- if (all) gregexpr(pat, full, perl = TRUE)[[1]] else regexpr(pat, full, perl = TRUE)
  if (m[1] == -1) return(full)
  n_nl <- function(x) nchar(gsub("[^\n]", "", x))
  starts <- as.integer(m)
  ends <- starts + attr(m, "match.length") - 1L
  # from the last place, so the earlier places keep their position
  for (j in rev(seq_along(starts))) {
    hit <- substr(full, starts[j], ends[j])
    rest <- substr(full, ends[j] + 1L, nchar(full))
    eol <- regexpr("\n", rest, fixed = TRUE)[1]
    at <- if (eol == -1) nchar(rest) else eol - 1L
    full <- paste0(substr(full, 1L, starts[j] - 1L), new, substr(rest, 1L, at),
                   strrep("\n", max(0L, n_nl(hit) - n_nl(new))),
                   substr(rest, at + 1L, nchar(rest)))
  }
  full
}

.repro_apply_rewrites <- function(txt, rw) {
  if (is.null(rw) || !nrow(rw)) return(txt)
  good <- rw$matched & !rw$ambiguous & !is.na(rw$target) & nzchar(rw$target)
  is_call_col <- if ("is_call" %in% names(rw)) rw$is_call else rep(FALSE, nrow(rw))
  # A file is copied into the sandbox under .portable_path() of its path (see
  # repro_materialize_layout()), so the path written into the script is changed
  # the same way: in 10.1002/2688-8319.12229 the copy went to "...Estimation_ a
  # Preliminary Assessment/Data/", while the script still read the folder with
  # its colon (#575, item 1). A relative path kept as written that holds such a
  # character is changed as well.
  kept <- if ("as_written" %in% names(rw)) rw$as_written %in% TRUE else rep(FALSE, nrow(rw))
  # a folder's final "/" stays, as the code pastes a file name to it
  portable <- function(p) paste0(.portable_path(p), ifelse(grepl("[/\\\\]$", p), "/", ""))
  rw$target[good] <- portable(rw$target[good])
  # A pattern of names ("./images/*.jpg") that matched a file gets that
  # file's folder, but keeps its pattern: it was replaced by the one file it
  # matched, "../docs/images/_.jpg", so the script read one image (#648).
  ref_name <- basename(gsub("\\\\", "/", rw$ref))
  wild <- good & !(is_call_col %in% TRUE) & !is.na(rw$ref) & grepl("[*?]", ref_name)
  if (any(wild)) rw$target[wild] <- paste0(dirname(rw$target[wild]), "/", ref_name[wild])
  unportable <- kept & !(is_call_col %in% TRUE) & !is.na(rw$ref) &
    !grepl("^([A-Za-z]:[/\\\\]|/|~)", rw$ref) & portable(rw$ref) != gsub("\\\\", "/", rw$ref)
  rw$target[unportable] <- portable(rw$ref[unportable])
  # a reference kept as written is left alone: for a call its target is
  # the call itself, which was put in quotes, so `sprintf("%s/x.xlsx", wd)`
  # became the unparseable `"sprintf("%s/x.xlsx", wd)"`
  # (Lakens/tue_datamanager_check#4, item 9)
  good <- good & (!kept | unportable)
  # a call is found in the whole script, as it can span lines and hold comments
  calls <- which(good & is_call_col %in% TRUE)
  if (length(calls)) {
    n_lines <- length(txt)
    full <- paste(txt, collapse = "\n")
    for (k in calls) full <- .repro_replace_call(full, rw$ref[k], paste0('"', rw$target[k], '"'))
    txt <- strsplit(full, "\n", fixed = TRUE)[[1]]
    # strsplit() drops empty lines at the end
    if (length(txt) < n_lines) txt <- c(txt, rep("", n_lines - length(txt)))
  }
  plain <- which(good & !is_call_col %in% TRUE)
  if (!length(plain)) return(txt)
  # Each place a plain reference stands in quotes is judged on its own: a piece
  # the code joins to a folder (file.path(RAW, "x.csv"), `folder / "x.csv"`), a
  # text in a list or a pattern stays as written, as the folder would be put in
  # twice (.repro_path_piece(); #648); a whole path elsewhere in the script is
  # rewritten. The places are found in the whole script, as a call can span
  # lines, and replaced from the last, so the earlier places keep their position.
  # A folder held in a variable on the authors' computer (.repro_folder_vars())
  # is a whole value, rewritten wherever it stands. A piece keeps its folders,
  # but a file name spelled otherwise than in the deposit is still corrected
  # in it: here("data", "x.Rds") with x.rds in the deposit (#648).
  whole <- if ("whole" %in% names(rw)) rw$whole %in% TRUE else rep(FALSE, nrow(rw))
  respelled <- if ("name_in_deposit" %in% names(rw)) rw$name_in_deposit else rep(NA_character_, nrow(rw))
  full <- paste(txt, collapse = "\n")
  bo <- .repro_bracket_owner(full)
  edits <- list()
  for (k in plain) {
    for (q in c('"', "'")) {
      needle <- paste0(q, rw$ref[k], q)
      at <- gregexpr(needle, full, fixed = TRUE)[[1]]
      for (s in at[at > 0]) {
        e <- s + nchar(needle) - 1L
        new <- if (whole[k] || !.repro_path_piece(full, s, e, bo)) rw$target[k] else
          if (!is.na(respelled[k]) && !isTRUE(bo$comment[s]))
            sub(paste0(.regex_escape(basename(rw$ref[k])), "$"),
                respelled[k], rw$ref[k], perl = TRUE) else NA_character_
        if (!is.na(new))
          edits[[length(edits) + 1L]] <- list(s = s, e = e, new = paste0(q, new, q))
      }
    }
  }
  if (length(edits)) {
    starts <- vapply(edits, `[[`, integer(1), "s")
    for (ed in edits[order(starts, decreasing = TRUE)])
      full <- paste0(substr(full, 1L, ed$s - 1L), ed$new, substr(full, ed$e + 1L, nchar(full)))
  }
  # a notebook's JSON escapes its quotes (\"x.csv\"); replaced as before
  for (k in plain)
    full <- gsub(paste0('\\"', rw$ref[k], '\\"'), paste0('\\"', rw$target[k], '\\"'), full, fixed = TRUE)
  out <- strsplit(full, "\n", fixed = TRUE)[[1]]
  # strsplit() drops empty lines at the end
  if (length(out) < length(txt)) out <- c(out, rep("", length(txt) - length(out)))
  out
}

# Replace each setwd()/os.chdir() line of a script with a statement that does
# nothing, keeping the original visible in a comment that says why. Not a bare
# comment: when the call is the only statement of a block, a comment leaves
# the block empty -- Python stops with "IndentationError: expected an
# indented block" (a try:/if:/with: body), and in R `if (x)` followed by
# setwd() on the next line would take the NEXT statement as its body (#480).
#
# Matches the call at a statement start (allowing leading whitespace). Also
# base::setwd(), and chdir() after `from os import chdir` or under another
# module name (o.chdir()): only setwd( and os.chdir( were caught, so such a
# call ran and failed on the author's own path (tue_datamanager_check#4, item
# 5). Not mychdir( or print(chdir).
#
# `by` names who removed it, in the comment. Returns list(txt, n = the number
# replaced, paths = the quoted path each named).
.repro_neutralise_setwd <- function(txt, lang = "R", by = "reproducibility_check") {
  setwd_line_for <- list(
    R = "^(\\s*)((?:base::)?setwd\\s*\\(.*)$",
    Python = "^(\\s*)((?:[A-Za-z_][A-Za-z0-9_]*\\.)?chdir\\s*\\(.*)$"
  )
  setwd_arg_for <- list(
    R = "(?:base::)?setwd\\s*\\(\\s*['\"]([^'\"]+)['\"]",
    Python = "(?:[A-Za-z_][A-Za-z0-9_]*\\.)?chdir\\s*\\(\\s*['\"]([^'\"]+)['\"]"
  )
  setwd_line <- setwd_line_for[[lang]] %||% setwd_line_for[["R"]]
  setwd_arg  <- setwd_arg_for[[lang]] %||% setwd_arg_for[["R"]]

  is_setwd <- grepl(setwd_line, txt, perl = TRUE)
  n <- sum(is_setwd)
  paths <- character(0)
  if (n > 0) {
    # A call written over several lines, as setwd(\n "SET WORKING DIRECORY
    # HERE"\n) in 10.1111/1365-2656.13801: its further lines up to the closing
    # bracket are made comments too, keeping their indentation, so the script
    # parses and keeps its number of lines. Only the first line was replaced,
    # and R stopped on the lone ")" (#578, item 1).
    call_start <- sub(".*?((?:[A-Za-z_][A-Za-z0-9_]*(?:::|\\.))?(?:setwd|chdir)\\s*\\(.*)$", "\\1",
                      txt, perl = TRUE)
    calls <- character(0)
    more <- integer(0)
    for (i in which(is_setwd)) {
      depth <- .repro_bracket_depth(call_start[[i]], lang)
      j <- i
      while (depth > 0 && j < length(txt) && j - i < 50) {
        j <- j + 1
        depth <- depth + .repro_bracket_depth(txt[[j]], lang)
      }
      if (j > i && depth <= 0) more <- c(more, seq.int(i + 1, j))
      calls <- c(calls, paste(c(call_start[[i]], if (j > i) txt[seq.int(i + 1, j)]), collapse = "\n"))
    }
    m <- regmatches(calls, regexpr(setwd_arg, calls, perl = TRUE))
    paths <- sub(paste0("(?s).*", setwd_arg, ".*"), "\\1", m[nzchar(m)], perl = TRUE)
    no_op <- if (identical(lang, "Python"))
      sprintf("\\1pass  # [%s removed os.chdir] \\2", by) else
      sprintf("\\1invisible(NULL)  # [%s removed setwd] \\2", by)
    txt[is_setwd] <- sub(setwd_line, no_op, txt[is_setwd], perl = TRUE)
    txt[more] <- sub("^(\\s*)", "\\1# ", txt[more], perl = TRUE)
  }
  list(txt = txt, n = n, paths = paths)
}

# A `lib.loc =` that points to a folder on the authors' computer, removed from
# library(), require(), requireNamespace() and loadNamespace(): the run has its
# own library, where the package is installed, and the folder is not there, so
# the script stopped with "no library trees found in '<folder>'" although the
# package was there (10.1111/2041-210X.13650; #594). Only an absolute path
# ("C:/...", "/home/...", "~/..."), which cannot be in the sandbox; a relative
# one may be a library the deposit holds, and stays. Returns list(txt, paths =
# the folders removed).
.repro_drop_author_lib_loc <- function(txt) {
  call_pat <- paste0("(\\b(?:library|require|requireNamespace|loadNamespace)\\s*\\([^()]*?)",
                     "\\s*,\\s*lib\\.loc\\s*=\\s*(['\"])((?:[A-Za-z]:[/\\\\]|/|~)[^'\"]*)\\2")
  paths <- character(0)
  hit <- which(grepl(call_pat, txt, perl = TRUE) & !grepl("^\\s*#", txt))
  for (i in hit) {
    m <- regmatches(txt[[i]], gregexpr(call_pat, txt[[i]], perl = TRUE))[[1]]
    paths <- c(paths, sub(paste0("(?s)", call_pat), "\\3", m, perl = TRUE))
    txt[[i]] <- gsub(call_pat, "\\1", txt[[i]], perl = TRUE)
  }
  list(txt = txt, paths = unique(paths))
}

# How many more brackets a line of code opens than it closes, leaving out
# brackets in quoted text and after a comment sign.
.repro_bracket_depth <- function(line, lang = "R") {
  if (is.na(line) || !nzchar(line)) return(0L)
  ch <- strsplit(line, "", fixed = TRUE)[[1]]
  depth <- 0L; quote <- ""; esc <- FALSE
  for (c in ch) {
    if (nzchar(quote)) {
      if (esc) esc <- FALSE
      else if (c == "\\") esc <- TRUE
      else if (c == quote) quote <- ""
    } else if (c %in% c("'", '"', if (identical(lang, "R")) "`")) quote <- c
    else if (c == "#") break
    else if (c == "(") depth <- depth + 1L
    else if (c == ")") depth <- depth - 1L
  }
  depth
}

# groundhog.library(...) as the library() calls that load the same packages: the
# code for one such call. `vars` holds the literal vectors the script assigns
# (see .code_char_vector_vars()). A bare name that is not one of those may be a
# package or a variable computed in the script, which only the run can tell.
.repro_groundhog_as_library <- function(call, vars) {
  call <- sub("^groundhog::", "", call)
  arg <- .repro_split_args(sub("(?s)^[^(]*\\((.*)\\)$", "\\1", call, perl = TRUE))
  first <- if (length(arg) > 0) sub("^\\s*pkg\\s*=\\s*", "", trimws(arg[[1]]$text)) else ""
  if (grepl("^[.A-Za-z][.A-Za-z0-9_]*$", first) && !first %in% names(vars))
    return(sprintf(paste0('{ if (exists("%1$s") && is.character(%1$s)) ',
                          'for (.pkg in %1$s) library(.pkg, character.only = TRUE) ',
                          'else library("%1$s") }'), first))
  known <- vapply(names(vars), function(nm) paste0(nm, " <- ", deparse1(vars[[nm]])), character(1))
  pkgs <- unique(code_library_names(c(known, call), "R")$package)
  if (!length(pkgs)) return("invisible(NULL)")
  sprintf("{ %s }", paste(sprintf('library("%s")', pkgs), collapse = "; "))
}

# pacman::p_load(a, b) as library() calls: p_load installs what is missing, which
# cannot work during a run, and the module has installed these packages.
.repro_p_load_as_library <- function(call, vars = list()) {
  held <- regmatches(call, regexec("\\bchar\\s*=\\s*([.A-Za-z][.A-Za-z0-9_]*)", call, perl = TRUE))[[1]]
  if (length(held) > 1 && !held[2] %in% names(vars))
    return(sprintf("{ for (.pkg in %s) library(.pkg, character.only = TRUE) }", held[2]))
  known <- vapply(names(vars), function(nm) paste0(nm, " <- ", deparse1(vars[[nm]])), character(1))
  pkgs <- unique(tryCatch(code_library_names(c(known, call), "R")$package, error = function(e) character(0)))
  pkgs <- setdiff(pkgs, "pacman")
  if (!length(pkgs)) return("invisible(NULL)")
  sprintf("{ %s }", paste(sprintf('library("%s")', pkgs), collapse = "; "))
}

# What asks a person to choose a file, which nobody can during a check.
.repro_choose_pat <- "(?<![\\w.])(?:utils::|tcltk::|rstudioapi::)?(?:file\\.choose|choose\\.files|tk_choose\\.files|selectFile)\\s*\\((?:[^()]|\\([^()]*\\))*\\)"

# Fill in the file where a script asks a person to choose one, when the code says
# which: a comment on that line or just above it names a data file of the deposit,
# or the deposit holds only one data file (#568, item 18). Otherwise the call stays,
# and the script stops there with the outcome needs_a_person. Returns the text and
# what was filled in.
.repro_fill_file_choice <- function(code_text, data_files) {
  out <- list(txt = code_text, filled = character(0))
  if (!length(code_text) || !length(data_files)) return(out)
  txt <- code_text
  stems <- tools::file_path_sans_ext(data_files)
  for (i in which(grepl(.repro_choose_pat, txt, perl = TRUE) & !grepl("^\\s*#", txt))) {
    ctx <- txt[seq.int(max(1L, i - 2L), i)]
    ctx <- c(ctx[-length(ctx)][grepl("^\\s*#", ctx[-length(ctx)])],
             sub("^.*?#", "", txt[i][grepl("#", txt[i], fixed = TRUE)], perl = TRUE))
    named <- data_files[vapply(stems, function(s) nchar(s) >= 4 &&
      any(grepl(s, ctx, fixed = TRUE, useBytes = TRUE)), logical(1))]
    pick <- if (length(unique(named)) == 1) named[1] else if (!length(named) && length(data_files) == 1) data_files else NA_character_
    if (is.na(pick)) next
    new <- paste0('"', gsub('"', '\\\\"', pick), '"')
    m <- gregexpr(.repro_choose_pat, txt[i], perl = TRUE)
    n_call <- length(m[[1]])
    regmatches(txt[i], m) <- list(rep(new, n_call))
    out$filled <- c(out$filled, rep(pick, n_call))
  }
  out$txt <- txt
  out
}

# Whether an R script starts an interactive app at its top level (runApp() and the
# like): it would wait for a person until the time limit, with nothing to show for it.
.repro_starts_app <- function(code_text) {
  ex <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return(FALSE)
  apps <- c("runApp", "shinyApp", "launch_shinystan", "runExample", "runGitHub", "runUrl",
            "shiny::runApp", "shiny::shinyApp", "shinystan::launch_shinystan")
  any(vapply(as.list(ex), function(e) is.call(e) && deparse(e[[1]])[1] %in% apps, logical(1)))
}

# Whether a Python script serves others: it waits for a connection until the time
# limit, with nothing to show for it (#568, item 22). `tcpserver.py` took 50 minutes.
# A program with a window waits for a person the same way: in
# 10.1111/1365-2435.14173 a Qt application waited 38 minutes, and 13 more
# scripts then had no time left (#568).
.repro_py_starts_server <- function(code_text) {
  nc <- code_text[!grepl("^\\s*#", code_text)]
  any(grepl(paste0("\\.serve_forever\\s*\\(|\\bsocketserver\\.|\\bapp\\.run\\s*\\(|\\buvicorn\\.run\\s*\\(|",
                   "\\.listen\\s*\\(\\s*\\d*\\s*\\).*$|\\bwhile True:.*\\.accept\\(|",
                   "\\bQ(?:Gui)?Application\\s*\\(|\\.mainloop\\s*\\(\\s*\\)|\\.MainLoop\\s*\\(\\s*\\)|",
                   "\\bpygame\\.display\\.set_mode\\s*\\("), nc, perl = TRUE, useBytes = TRUE))
}

# Whether a run's error shows that the code needs the internet, which is off during a
# Docker run, since this runs code nobody has checked (#568, item 21). A package
# that keeps data it downloads once, as tidyhydat keeps its HYDAT database, says
# so when the data is not there yet ("Run download_hydat()").
.repro_needs_internet_error <- function(txt) {
  grepl(paste0("cannot open URL|[Cc]ould not resolve host|Couldn't resolve host|Temporary failure in name resolution|",
               "Name or service not known|NameResolutionError|Max retries exceeded|urlopen error|",
               "ConnectionError|LocalEntryNotFound|Could not reach|Failed to connect|Network is unreachable|",
               "getaddrinfo failed|Timeout was reached|no internet|internet connection|",
               "Run download_hydat\\(\\)|",
               # GDAL reading from the web (sf, terra): Cannot open "/vsizip//vsicurl/https://..." (14079)
               "/vsicurl/"),
        txt %||% "", perl = TRUE)
}

# The report's sentence that scripts could use the internet, with its limits (see
# .repro_download_limits()), so a reader knows that what they downloaded may differ
# from what the authors had.
.repro_internet_text <- function(net) {
  lim <- function(b, what) if (is.finite(b)) sprintf("%s MB %s", .repro_mb(b), what) else NULL
  limits <- c(lim(net$max_file, "per file"), lim(net$max_total, "for all scripts together"))
  paste0("The scripts could use the internet",
         if (length(limits)) paste0(", up to ", paste(limits, collapse = " and ")), ", ",
         "so what they downloaded may differ from what the authors had.")
}

.repro_needs_internet_text <- function(files, internet = FALSE) {
  n <- length(files)
  sprintf(" **%d script%s need%s the internet**, %s: %s. Keeping what they download in the deposit solves this.",
          n, plural(n), plural(n, "s", ""),
          if (internet) "and could not reach what they asked for" else "which is off during the run",
          paste(files, collapse = ", "))
}

.repro_download_stop_text <- function(files) {
  n <- length(files)
  sprintf(" **%d script%s %s stopped for downloading more than our limits allow**: %s. Keeping what they download in the deposit solves this.",
          n, plural(n), plural(n, "was", "were"), paste(files, collapse = ", "))
}

# The program a script could not start, from its output, or NA: R's system()
# answers "sh: 1: mark: not found" (RMark, 10.1111/1365-2656.13583), Python's
# subprocess a FileNotFoundError that names the program, 'rsync' in
# 10.1002/pan3.10551 (#575, item 7).
.repro_missing_program <- function(msg) {
  vapply(msg, function(m) {
    if (is.na(m) || !nzchar(m)) return(NA_character_)
    pats <- c("sh: [0-9]+: ([^:\n]+): not found", "\\n?([^\\s:]+): command not found",
              "Unable to find or run ([^\\s]+)")
    for (p in pats) {
      hit <- regmatches(m, regexec(p, m, perl = TRUE))[[1]]
      if (length(hit) > 1) return(trimws(hit[2]))
    }
    # programs R packages start: Chrome for chrome_print() and webshot2, pandoc
    # for rmarkdown and Word tables, Python for reticulate and argparse (#648)
    if (grepl("Cannot find (Chromium or )?(Google )?Chrome|find_chrome\\(\\)", m, perl = TRUE)) return("Chrome")
    if (grepl("[Pp]andoc[^\n]{0,40}(is required|not found|was not found|is not available)", m, perl = TRUE)) return("pandoc")
    # reticulate without a Python tries to download one with uv, and says
    # "uv bootstrap failed" when it cannot (#589)
    if (grepl("\\b[Pp]ython3? (is required|was not found|not found)|Python was not found|uv bootstrap failed", m, perl = TRUE)) return("Python")
    if (grepl("subprocess", m, fixed = TRUE)) {
      hit <- regmatches(m, regexec("FileNotFoundError: \\[Errno 2\\] No such file or directory: '([^'/]+)'", m))[[1]]
      if (length(hit) > 1) return(hit[2])
    }
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

