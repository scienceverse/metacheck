#' Determine the order code files must run in
#'
#' Scripts in a repository usually depend on each other: a preparation script
#' writes a file a later analysis script reads, or one `source()`s another.
#' Running them in the wrong order fails for reasons that have nothing to do with
#' reproducibility, so a run must order them first. This derives an order from
#' three signals, in decreasing strength:
#'
#' 1. **read-after-write** — if file A's code writes `x.csv` and file B's code
#'    reads `x.csv`, A must precede B (hard data dependency);
#' 2. **`source()` edges** — if A `source()`s B, B must precede A;
#' 3. **numeric filename prefixes** — `0_prep.R` before `1_analysis.R` (a weak
#'    tie-breaker, not a dependency).
#'
#' The read/write and source references come from the shared static analysis
#' ([code_file_refs()] and a source scan); matching is by basename (as
#' elsewhere). The dependency graph is topologically sorted; a cycle (A reads a
#' file B writes and vice versa) cannot be ordered and is reported.
#'
#' @param files a data frame with one row per code file, columns `file_name`,
#'   and `reads` / `writes` / `sources` list-columns of basenames (as produced
#'   by [repro_file_io()]). When `reads`/`writes`/`sources` are absent they are
#'   derived from a `code_text` list-column if present. An optional `file_path`
#'   column holds each file's path, and an optional `source_refs` list-column
#'   each `source()` reference as written, in the order of `sources`: when
#'   several files share the name a `source()` call gives, these decide which
#'   one it means, and if they cannot, no edge is added.
#' @param extra_edges a list of `c(from_file_name, to_file_name)` pairs, or
#'   `NULL` (default). Each pair adds the rule that the file `from_file_name`
#'   runs before the file `to_file_name`, such as when an error about an
#'   undefined variable shows that the file defining it must run first.
#'
#' @returns a data frame with columns `file_name`, `order` (1-based run
#'   position, NA when unplaceable), `depends_on` (comma-joined file_names that
#'   must run earlier), and `order_basis` (`dependency`, `numeric`, or `none`).
#'   Attribute `"cycle"` is a character vector of file_names in a dependency
#'   cycle (empty when acyclic); attribute `"ambiguous"` is TRUE when no ordering
#'   signal placed a multi-file set (they share `order = NA`, basis `none`).
#'   Attribute `"fuzzy_sources"` is a data frame (`from`, `to`) of `source()`
#'   edges that only resolved after normalising both basenames (a renumbered/
#'   reworded script reference — see `.repro_normalize_basename()`), empty
#'   when every `source()` reference matched an exact basename. Attribute
#'   `"source_edges"` is a data frame (`from`, `to`) of every resolved
#'   `source()` edge, exact or fuzzy: `from` is the sourced file, `to` the
#'   file that sources it.
#' @export
#'
#' @examples
#' files <- data.frame(file_name = c("1_analysis.R", "0_prep.R"))
#' files$reads   <- list("clean.csv", character(0))
#' files$writes  <- list(character(0), "clean.csv")
#' files$sources <- list(character(0), character(0))
#' repro_run_order(files)
repro_run_order <- function(files, extra_edges = NULL) {
  if (is.null(files) || nrow(files) == 0)
    return(data.frame(file_name = character(0), order = integer(0),
                      depends_on = character(0), order_basis = character(0)))

  n <- nrow(files)
  fname <- files$file_name
  base_name <- tolower(basename(gsub("\\\\", "/", fname)))

  io_col <- function(col) {
    if (col %in% names(files)) files[[col]]
    else replicate(n, character(0), simplify = FALSE)
  }
  reads   <- io_col("reads")
  writes  <- io_col("writes")
  sources <- io_col("sources")

  # Edge j -> i means j must run BEFORE i. Built from read-after-write and
  # source(), keyed on basename.
  before <- vector("list", n)   # before[[i]] = indices that must precede i
  for (i in seq_len(n)) before[[i]] <- integer(0)

  # read-after-write: writer of a basename precedes its readers.
  writer_of <- list()
  for (j in seq_len(n)) for (w in tolower(writes[[j]]))
    writer_of[[w]] <- c(writer_of[[w]], j)
  for (i in seq_len(n)) for (r in tolower(reads[[i]])) {
    w <- setdiff(writer_of[[r]] %||% integer(0), i)   # not self
    if (length(w)) before[[i]] <- union(before[[i]], w)
  }
  # source(): if i sources B, the file whose basename is B precedes i. Tried
  # first by EXACT basename (as before); when that finds nothing, retried on
  # a NORMALISED basename (see .repro_normalize_basename()) — a script-to-
  # script source() reference is the one basename-mismatch case with real
  # evidence behind it (a renumbered/reworded file, e.g. `source("001 - data
  # prep.R")` when the actual file is `"103 - Data Prep.R"` — see issue #392;
  # general DATA-file references are deliberately NOT given this treatment,
  # per that issue's own evidence that fuzzy matching does not generalise
  # there). A fuzzy-matched edge is recorded in the `"fuzzy_sources"`
  # attribute (from_file -> to_file pairs) so a caller can flag it as a
  # lower-confidence match rather than silently treating it the same as an
  # exact hit — the same "never silently guess" posture
  # repro_rewrite_paths()'s own `ambiguous` column already follows.
  fuzzy_sources <- list()
  source_edges <- list()   # every resolved source() edge, exact or fuzzy
  norm_base <- .repro_normalize_basename(base_name)
  paths <- if ("file_path" %in% names(files)) files$file_path else fname
  source_refs <- if ("source_refs" %in% names(files)) files$source_refs else sources
  for (i in seq_len(n)) for (k in seq_along(sources[[i]])) {
    s <- tolower(sources[[i]][[k]])
    j <- setdiff(which(base_name == s), i)
    # several files with this name: only the one the call names
    if (length(j) > 1) j <- .repro_sourced_file(j, source_refs[[i]][[k]], paths, i)
    if (!length(j)) {
      s_norm <- .repro_normalize_basename(s)
      j <- setdiff(which(nzchar(s_norm) & norm_base == s_norm), i)
      if (length(j) == 1) {
        fuzzy_sources[[length(fuzzy_sources) + 1L]] <- c(fname[j], fname[i])
      } else if (length(j) > 1) {
        j <- integer(0)   # ambiguous after normalising too: do not guess
      }
    }
    if (length(j)) {
      before[[i]] <- union(before[[i]], j)
      for (jj in j) source_edges[[length(source_edges) + 1L]] <- c(fname[jj], fname[i])
    }
  }

  # extra_edges: soft ordering edges inferred from execution (e.g. an
  # undefined-variable error implies the file defining that variable must run
  # first). A list of c(from_file_name, to_file_name) pairs; each adds a
  # "from precedes to" edge, matched to file positions by file_name.
  for (e in extra_edges %||% list()) {
    from <- which(fname == e[[1]]); to <- which(fname == e[[2]])
    from <- setdiff(from, to)   # never self
    if (length(from) && length(to))
      before[[to[[1]]]] <- union(before[[to[[1]]]], from)
  }

  # Kahn topological sort. `before[[i]]` are i's predecessors; build the forward
  # adjacency (`after[[j]]` = successors of j) and the in-degree, then repeatedly
  # emit a zero-in-degree node and decrement its successors. Any node never
  # reaching in-degree 0 sits in a cycle.
  after <- vector("list", n)
  for (i in seq_len(n)) after[[i]] <- integer(0)
  for (i in seq_len(n)) for (j in before[[i]]) after[[j]] <- c(after[[j]], i)
  indeg <- vapply(before, length, integer(1))

  # Deterministic tie-break among ready nodes. Real scripts carry their sequence
  # as digit runs anywhere in the name, not just a leading prefix: "0_prep.R",
  # but also "Exp1_02_preprocessing.R", "study2_1_import.R". So the numeric key
  # is the VECTOR of all digit runs in the name (Exp1_02 -> c(1, 2)), padded to a
  # common length and compared component-wise, which sorts Exp1_02 < Exp2_1
  # correctly. Files with no digits sort last, then alphabetically.
  digit_runs <- lapply(base_name, function(b)
    as.numeric(regmatches(b, gregexpr("[0-9]+", b))[[1]]))
  has_num <- vapply(digit_runs, length, integer(1)) > 0
  maxk <- max(0L, vapply(digit_runs, length, integer(1)))
  # A matrix of padded numeric keys (NA-padded so no-digit names go last).
  num_key <- if (maxk > 0)
    do.call(rbind, lapply(digit_runs, function(v)
      c(v, rep(NA_real_, maxk - length(v))))) else
    matrix(NA_real_, nrow = n, ncol = 1)
  tie_key <- function(v) {
    args <- c(lapply(seq_len(ncol(num_key)), function(k) num_key[v, k]),
              list(base_name[v]))
    v[do.call(order, args)]
  }

  order_idx <- integer(0)
  placed <- rep(FALSE, n)
  ready <- tie_key(which(indeg == 0))
  while (length(ready) > 0) {
    node <- ready[[1]]; ready <- ready[-1]
    order_idx <- c(order_idx, node); placed[node] <- TRUE
    newly <- integer(0)
    for (i in after[[node]]) {
      indeg[i] <- indeg[i] - 1L
      if (indeg[i] == 0L) newly <- c(newly, i)
    }
    if (length(newly)) ready <- tie_key(c(ready, newly))
  }
  cycle_nodes <- which(!placed)

  # order_basis per file: `dependency` when it had an incoming edge (a real data
  # or source() dependency decided its position); else `numeric` when its name
  # carries digits that fed the ordering; else `none` (nothing distinguished it).
  had_edge <- vapply(before, function(x) length(x) > 0, logical(1))
  any_dependency <- any(had_edge)
  basis <- ifelse(had_edge, "dependency",
                  ifelse(has_num, "numeric", "none"))

  ord <- rep(NA_integer_, n)
  ord[order_idx] <- seq_along(order_idx)

  depends_on <- vapply(seq_len(n), function(i)
    paste(fname[before[[i]]], collapse = ", "), character(1))

  out <- data.frame(file_name = fname, order = ord,
                    depends_on = depends_on, order_basis = basis)
  attr(out, "cycle") <- fname[cycle_nodes]
  # Ambiguous when more than one file exists but nothing (no dependency edge and
  # no numbering in any filename) distinguishes their order.
  attr(out, "ambiguous") <- n > 1 && !any_dependency && !any(has_num)
  # source() edges resolved only after normalising both basenames (see above)
  # — a data frame of `from`/`to` file_name pairs, empty (0-row) when every
  # source() reference matched exactly. Distinct from an exact match so a
  # caller can flag it as lower-confidence, per issue #392.
  attr(out, "fuzzy_sources") <- if (length(fuzzy_sources))
    data.frame(from = vapply(fuzzy_sources, `[[`, character(1), 1),
               to = vapply(fuzzy_sources, `[[`, character(1), 2)) else
    data.frame(from = character(0), to = character(0))
  # Every source() edge, exact and fuzzy: `from` is the sourced file, `to` the
  # file that sources it. The module uses it to run a sourced script only
  # inside the script that sources it (see .repro_run_by_source()).
  attr(out, "source_edges") <- if (length(source_edges))
    data.frame(from = vapply(source_edges, `[[`, character(1), 1),
               to   = vapply(source_edges, `[[`, character(1), 2)) else
    data.frame(from = character(0), to = character(0))
  out
}

# Which of several same-named files `cand` a source() reference in script `from`
# names (see .repro_path_named()).
.repro_sourced_file <- function(cand, ref, paths, from) {
  cand[.repro_path_named(paths[cand], ref, paths[from])]
}

#' Which scripts run inside another script, through `source()`
#'
#' When `main.R` loads its packages and then runs `a.R` with `source()`, `a.R`
#' only works inside `main.R`: run on its own, in a fresh R process, it lacks
#' the packages and objects `main.R` set up first (the most common symptom is
#' `could not find function "%>%"`). Such a script is therefore not run on its
#' own; it runs as part of the script that sources it.
#'
#' A script counts as run through `source()` only when a chain of `source()`
#' calls leads to it from a script that IS run on its own (it parses, its
#' inputs are available, and nothing sources it). So two scripts that source
#' each other, or a script sourced only by a script that cannot run, are still
#' run on their own, as before.
#'
#' @param order_tbl [repro_run_order()] output (its `"source_edges"` attribute)
#' @param can_run named logical (by file_name): whether each script parses and
#'   has its inputs, i.e. would be run at all
#'
#' @returns a named list: for each script run through `source()`, the
#'   script(s) that source it. Empty when there are none.
#' @keywords internal
.repro_run_by_source <- function(order_tbl, can_run) {
  edges <- attr(order_tbl, "source_edges")
  if (is.null(edges) || !nrow(edges)) return(list())
  edges <- edges[edges$from != edges$to, , drop = FALSE]
  sourced <- unique(edges$from)
  # Start from the scripts that run on their own and follow source() calls
  # down: everything reached runs inside one of them.
  reached <- character(0)
  frontier <- setdiff(names(can_run)[can_run], sourced)
  while (length(frontier)) {
    nxt <- setdiff(edges$from[edges$to %in% frontier], reached)
    # A sourced script that does not parse, or lacks its inputs, keeps that
    # outcome of its own rather than being hidden inside the sourcing script.
    nxt <- nxt[nxt %in% names(can_run)[can_run]]
    reached <- c(reached, nxt)
    frontier <- nxt
  }
  out <- lapply(reached, function(f)
    unique(edges$to[edges$from == f & (edges$to %in% c(reached, names(can_run)[can_run]))]))
  stats::setNames(out, reached)
}

# Packages a script attaches itself (library(), require(), pacman::p_load()),
# in the order it attaches them -- not packages it only uses with `pkg::`.
.repro_attached_pkgs <- function(code_text) {
  libs <- tryCatch(code_library_names(code_text, "R"), error = function(e) NULL)
  if (is.null(libs) || !nrow(libs)) return(character(0))
  unique(libs$package[libs$source != "namespace"])
}

# Packages that export `%>%`, for when the package cannot be checked because
# it is not installed on this computer (a Docker run installs packages in the
# container only). "tidyverse" itself does not export it, but attaches dplyr,
# which does.
.repro_pipe_pkgs <- c("magrittr", "dplyr", "tidyr", "purrr", "stringr",
                      "tibble", "tidyverse")

#' Which `library()` calls to add for a missing function
#'
#' The module's corrective re-run calls this for a script that failed with
#' `could not find function "X"` when no script of the paper defines `X`. In
#' order:
#'
#' 1. When the paper's OTHER scripts attach a package that provides `X`, all
#'    the packages those scripts attach are returned, in the order they attach
#'    them. Such a script was written to run after them, in the same session
#'    (typically with `library(tidyverse)` in a script that runs first), and
#'    usually needs more than the one function that failed first: loading
#'    only magrittr for `%>%` would make the script fail one line later, on
#'    the first dplyr function.
#' 2. Otherwise, the one package among `candidates` that exports `X`
#'    ([.repro_find_export_pkg()]), as before.
#' 3. Otherwise, for `%>%` when no script of the paper attaches a package that
#'    provides it, `"magrittr"`.
#'
#' A package provides `X` when it is installed here and exports `X`, or, for
#' `%>%`, when it is one of `.repro_pipe_pkgs`, or it is `"tidyverse"`.
#'
#' @param name the missing function name (e.g. `"%>%"`)
#' @param user the file_name of the script that failed
#' @param code_text_list named list of every R script's code text
#' @param candidates candidate packages for step 2 (see the module)
#' @param unavailable packages the run could not install: never attached, as
#'   `library()` of such a package stops the script. In sd2hq_v2 all 23
#'   packages of a project were put in R/data.R, which then stopped on
#'   `library(mixedpower)`, a package from GitHub that was not installed (#648).
#'
#' @returns a character vector of package names to attach (empty when none)
#' @keywords internal
.repro_missing_fn_pkgs <- function(name, user, code_text_list, candidates, unavailable = character(0)) {
  provides <- function(pkg) {
    if (identical(pkg, "tidyverse") ||
        (identical(name, "%>%") && pkg %in% .repro_pipe_pkgs)) return(TRUE)
    if (!requireNamespace(pkg, quietly = TRUE)) return(FALSE)
    name %in% tryCatch(getNamespaceExports(asNamespace(pkg)),
                       error = function(e) character(0))
  }
  own <- .repro_attached_pkgs(code_text_list[[user]] %||% character(0))
  others <- unique(unlist(lapply(setdiff(names(code_text_list), user), function(f)
    .repro_attached_pkgs(code_text_list[[f]])), use.names = FALSE))
  others <- setdiff(others, c(own, unavailable))
  if (length(others) && any(vapply(others, provides, logical(1)))) return(others)

  pkg <- .repro_find_export_pkg(name, setdiff(candidates, unavailable))
  if (!is.na(pkg)) return(pkg)

  if (identical(name, "%>%") &&
      !any(vapply(unique(c(own, others)), provides, logical(1))))
    return("magrittr")
  character(0)
}

# The library() lines to add in a later run (#592): for each script that stopped
# on "could not find function" for a function no other script defines, the
# packages .repro_missing_fn_pkgs() gives that the script did not get yet. The
# corrective run looks only at the first run's errors, so a script that it gave
# library() lines and that then stopped on another missing function was left as
# it was: 22 scripts in 14 papers in the BES run of 0.4.4.27. A named list,
# script -> new packages; empty when there are none.
.repro_more_library_lines <- function(run_results, code_text_list, candidates,
                                      unavailable = character(0), injected = list()) {
  fn_pat <- "could not find function ['\"]([^'\"]+)['\"]"
  rows <- which(run_results$outcome %in% "errored" & grepl(fn_pat, run_results$error %||% "", perl = TRUE))
  if (!length(rows)) return(list())
  defs <- repro_defined_vars(code_text_list)
  out <- list()
  for (i in rows) {
    user <- run_results$file_name[i]
    if (!user %in% names(code_text_list)) next
    v <- sub(paste0(".*", fn_pat, ".*"), "\\1",
             regmatches(run_results$error[i], regexpr(fn_pat, run_results$error[i], perl = TRUE)), perl = TRUE)
    # defined in another script: loading that one first is the corrective run's
    # task, and a package is no answer
    other <- defs$file_name != user
    if (any(vapply(defs$defines[other], function(d) v %in% d, logical(1)))) next
    new <- setdiff(.repro_missing_fn_pkgs(v, user, code_text_list, candidates, unavailable),
                   c(injected[[user]], out[[user]]))
    if (length(new)) out[[user]] <- c(out[[user]], new)
  }
  out
}

# The package an R error says is missing, one per text (NA when none): R's own
# "there is no package called 'B'", insight's "Package `B` required" (performance,
# see, parameters and the rest of the easystats family), rlang's and broom.helpers'
# "The package \"B\" is required", and "The B package needs to be installed"
# (rnaturalearth). A package that another package needs only for one function is
# in neither script's library() calls, so it was never installed (#587).
.repro_missing_pkg_names <- function(txt) {
  pats <- c("there is no package called .([A-Za-z][A-Za-z0-9.]*[A-Za-z0-9])",
            "[Pp]ackage .([A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]). (is )?required",
            "The ([A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]) package needs to be installed")
  out <- rep(NA_character_, length(txt))
  txt <- ifelse(is.na(txt), "", txt)
  for (p in pats) {
    hit <- is.na(out) & grepl(p, txt, perl = TRUE)
    if (any(hit))
      out[hit] <- sub(paste0("(?s).*?", p, ".*"), "\\1", txt[hit], perl = TRUE)
  }
  out
}

# Normalise a basename for FUZZY source()-target matching (repro_run_order()'s
# own use, see issue #392) — lowercase (caller already lowercases, done again
# here so this helper is safe standalone too), strip the extension, strip a
# leading numbering prefix (`01_`, `103 - `, `12.`), and collapse every
# remaining separator (space/dot/underscore/hyphen) so `"001 - data prep.R"`
# and `"103 - Data Prep.R"` normalise to the same key ("dataprep"). Applied
# ONLY to script-to-script source() targets, never to general data-file
# references — see repro_run_order()'s own comment for why (this issue's own
# evidence found fuzzy matching does not generalise to data files).
# @keywords internal
.repro_normalize_basename <- function(b) {
  b <- tolower(tools::file_path_sans_ext(b))
  b <- sub("^[0-9]+[\\s._-]*", "", b, perl = TRUE)
  gsub("[\\s._-]+", "", b, perl = TRUE)
}

#' Extract the files a script reads, writes, and sources
#'
#' A thin wrapper that runs the static reference scans over each code file and
#' returns the per-file read / write / source basenames [repro_run_order()]
#' needs. Reads/writes come from [code_file_refs()] split by call type; sources
#' from a scan for `source()` (R only — see `lang` below). All returned as
#' lowercased basenames.
#'
#' @param code_text_list a named list of code-text character vectors, one per
#'   file (names are the file_names), OR a named list of such lists when
#'   files are in more than one language (see `lang`)
#' @param lang the language each element of `code_text_list` is in: either a
#'   single string applied to every file (default `"R"`), or a named
#'   character vector keyed by file_name for a mixed-language set. Python has
#'   no `source()`-equivalent for reusing a SIBLING analysis script by
#'   relative path (its code-reuse mechanism, `import`, names an installed
#'   module, not a local file run_order must sequence), so `sources` is
#'   always empty for a Python file; `open(..., "w"/"a"/...)` is classified
#'   as a write only when that same line's own mode argument says so (a bare
#'   `open(x)` defaults to Python's own read mode and is otherwise
#'   ambiguous between the two).
#'
#' @returns a data frame with `file_name` and list-columns `reads`, `writes`,
#'   `sources` (each a character vector of basenames).
#' @export
#' @examples
#' code <- list(clean.R = c("d <- read.csv('raw.csv')", "write.csv(d, 'clean.csv')"),
#'              analysis.R = c("source('clean.R')", "d <- read.csv('clean.csv')"))
#' io <- repro_file_io(code)
#' io$reads
#' io$writes
repro_file_io <- function(code_text_list, lang = "R") {
  if (is.null(code_text_list) || length(code_text_list) == 0)
    return(data.frame(file_name = character(0)))

  fname <- names(code_text_list) %||% as.character(seq_along(code_text_list))
  lang_for <- if (length(lang) == 1) stats::setNames(rep(lang, length(fname)), fname)
    else lang[fname]

  # A read call vs a write call, from the call name preceding the quoted path:
  # the same calls code_file_refs() takes as writes (.code_write_regex()), so a
  # file a script downloads is made by it, not read (#648)
  write_fns_for <- list(R = .code_write_regex("R"), Python = .code_write_regex("Python"))
  # open(...) is BOTH a read call (code_file_refs()'s Python branch) and a
  # potential write call, decided only by its own mode argument (see
  # .py_open_writes()).
  src_pat <- "source\\s*\\(\\s*['\"]([^'\"]+)['\"]"

  rows <- lapply(seq_along(code_text_list), function(k) {
    ct <- code_text_list[[k]]
    fn_lang <- lang_for[[k]] %||% "R"
    nc <- code_remove_comments(ct, fn_lang)
    # include_writes = TRUE: outputs must be visible here, because a file one
    # script writes is the input the next script reads. Without them `writes` is
    # always empty and every intermediate looks like a missing input.
    all_refs <- code_file_refs(nc, fn_lang, include_writes = TRUE)
    joined <- paste(nc, collapse = "\n")

    write_fns <- write_fns_for[[fn_lang]] %||% write_fns_for[["R"]]

    # Classify each ref per *occurrence*, not per file: a file can be written on
    # one line and read back on another (a cached intermediate), and it must then
    # count as both. Taking any-write-wins would drop such a file from `reads`.
    ref_base <- tolower(basename(gsub("\\\\", "/", all_refs)))
    is_write <- rep(FALSE, length(all_refs))
    is_read  <- rep(FALSE, length(all_refs))
    # A call over several lines is judged as a whole: its file name on a later
    # line has no call beside it, so `write.csv(x,` then `"out.csv")` counted as a
    # read (#568)
    io_regex <- paste0("\\b(read[._][A-Za-z._0-9]+|import(_list)?|fread|readRDS|load|readLines|",
                       "fromJSON|readtext|vroom|source|read_[A-Za-z_0-9]+|loadtxt|genfromtxt|",
                       "loadmat|open|", sub("^\\\\b\\(", "", sub("\\)\\\\s\\*\\\\\\($", "", write_fns)),
                       ")\\s*\\(")
    open_calls <- .code_open_calls(nc, io_regex)
    units <- c(if (length(open_calls$lines)) nc[-open_calls$lines] else nc, open_calls$calls)
    for (i in seq_along(all_refs)) {
      lines <- grep(all_refs[i], units, fixed = TRUE, value = TRUE)
      w <- grepl(write_fns, lines, perl = TRUE, ignore.case = TRUE)
      if (identical(fn_lang, "Python"))
        w <- w | vapply(lines, .py_open_writes, logical(1), USE.NAMES = FALSE)
      is_write[i] <- any(w)
      is_read[i]  <- any(!w)
    }
    reads  <- ref_base[is_read]
    writes <- ref_base[is_write]

    # source() is R-only (see this function's own roxygen for why Python's
    # import does not play the same role).
    if (identical(fn_lang, "R")) {
      srcs <- regmatches(joined, gregexpr(src_pat, joined, perl = TRUE))[[1]]
      src_refs <- sub(src_pat, "\\1", srcs, perl = TRUE)
      srcs <- tolower(basename(gsub("\\\\", "/", src_refs)))
    } else {
      src_refs <- srcs <- character(0)
    }

    # code_file_refs() lists source() among its "read" calls, so a sourced
    # script leaks into `reads`. A source() is a CODE dependency (handled by the
    # source-edge ordering), not a data input, so drop sourced files from reads —
    # otherwise a present, sourced .R file is later mis-reported as a missing
    # data input.
    reads <- setdiff(reads, srcs)

    data.frame(file_name = fname[k]) |>
      (\(d) { d$reads <- list(unique(reads)); d$writes <- list(unique(writes))
              d$sources <- list(unique(srcs))
              d$source_refs <- list(src_refs[!duplicated(srcs)]); d })()
  })
  dplyr::bind_rows(rows)
}

#' Whether a line of Python opens a file for writing
#'
#' Only the mode argument of an `open()` call counts: the second positional
#' argument, or `mode =`. A mode is a write when it is `w`, `a`, `x` or `r+`,
#' with `b`, `t` or `+`. Any quoted word with a w, a or x in it used to count,
#' so `open(p, encoding = "ascii")` was a write and `open(p, "r+")` was not
#' (U240).
#'
#' @param line one line of Python code, comments removed
#'
#' @returns TRUE when an `open()` call on the line has a write mode
#' @keywords internal
.py_open_writes <- function(line) {
  # the call text is blanked when its mode writes (code_check.R)
  !identical(.code_blank_write_opens(line, "Python",
                                     mode_regex = "^(['\"])(?=[^'\"]*[wax+])[rwaxbt+]+\\1$"),
             line)
}

#' Find the variables each script defines at top level
#'
#' When a script errors with `object 'X' not found`, the fix is usually to run
#' the script that *defines* `X` first. This scans each file for **top-level**
#' variable assignments — `x <- ...`, `x = ...`, `x <<- ...`, and
#' `assign("x", ...)` — so an undefined-variable error can be matched to the file
#' that would supply it (see the module's corrective re-run). Only assignments at
#' the start of a (comment-free) line are taken, which approximates "top level":
#' an assignment indented inside a `function`/`for` body is not a global the next
#' sourced script would see, and taking it would create false ordering edges.
#'
#' @param code_text_list a named list of code-text character vectors, one per
#'   file (names are the file_names)
#'
#' @returns a data frame with `file_name` and a list-column `defines` (character
#'   vector of variable names each file assigns at top level).
#' @export
#' @examples
#' code <- list(prep.R = c("x <- 1", "y <- x + 1"), analysis.R = "print(y)")
#' repro_defined_vars(code)
repro_defined_vars <- function(code_text_list) {
  if (is.null(code_text_list) || length(code_text_list) == 0)
    return(data.frame(file_name = character(0)))
  fname <- names(code_text_list) %||% as.character(seq_along(code_text_list))

  # A top-level assignment: line start (no indentation => not inside a block),
  # a valid R name, then <-, <<-, or = (not ==). Also assign("name", ...).
  assign_pat <- "^([.a-zA-Z][.a-zA-Z0-9_]*)\\s*(<<-|<-|=)(?!=)"
  assign_fn  <- "^\\s*assign\\s*\\(\\s*['\"]([.a-zA-Z][.a-zA-Z0-9_]*)['\"]"

  rows <- lapply(seq_along(code_text_list), function(k) {
    nc <- code_remove_comments(code_text_list[[k]], "R")
    m1 <- regmatches(nc, regexpr(assign_pat, nc, perl = TRUE))
    v1 <- sub(paste0(assign_pat, ".*"), "\\1", m1, perl = TRUE)
    m2 <- regmatches(nc, regexpr(assign_fn, nc, perl = TRUE))
    v2 <- sub(paste0(assign_fn, ".*"), "\\1", m2, perl = TRUE)
    defines <- unique(c(v1[nzchar(v1)], v2[nzchar(v2)]))
    data.frame(file_name = fname[k]) |>
      (\(d) { d$defines <- list(defines); d })()
  })
  dplyr::bind_rows(rows)
}

# A small curated safe-list of extremely common packages worth considering
# for the missing-library() corrective step (see .repro_find_export_pkg()
# and the module's own corrective re-run) even when a paper's OWN declared
# dependencies (repro_dependencies()) do not name them -- these are packages
# whose exported names turn up constantly in scripts that never library()
# them explicitly (a test file run standalone with no library(testthat); a
# %>% pipe with no library(magrittr)/library(dplyr)). Deliberately NOT a
# blind scan of every installed/CRAN package: the companion issue's own
# evidence found a blind scan ambiguous 13.5% of the time (e.g. %>% alone
# matches 69 installed packages) -- this list stays short and high-confidence
# on purpose, and the ambiguity check in .repro_find_export_pkg() still
# applies to it exactly as it does to a paper's own declared dependencies.
.repro_common_pkgs <- function() {
  c("testthat", "magrittr", "dplyr", "tidyr", "ggplot2", "purrr", "tibble",
    "stringr", "readr", "forcats", "data.table", "lubridate", "readxl", "nlme",
    "lme4", "emmeans", "lsmeans", "MASS", "ape", "picante", "shiny", "vegan")
}

#' Find the one installed package (if any) that unambiguously exports a name
#'
#' Used by the module's corrective re-run for a `could not find function "X"`
#' error that no file in the paper's own code defines (the sibling case to
#' [repro_defined_vars()]'s repo-file lookup, for when the missing symbol is a
#' PACKAGE export the author simply forgot to `library()`, not a local
#' variable/function). Deliberately scoped, not a blind search of every
#' installed or CRAN package: only `candidates` (the paper's own declared
#' dependencies plus `.repro_common_pkgs()`'s small curated safe-list) are
#' checked, so an ambiguous common name (`%>%`, `select`, ...) across the
#' package universe at large is never even considered — see this function's
#' caller for why a blind scan is unsafe (a real corpus check found `%>%`
#' alone exported by 69 installed packages).
#'
#' A candidate package that is not installed is silently skipped (not an
#' error): this only ever runs against packages already usable in the current
#' R installation, since `BiocManager`/`remotes`-style live lookups are out of
#' scope for a same-process check like this one.
#'
#' @param name the undefined symbol (e.g. `"test_that"`, `"%>%"`)
#' @param candidates character vector of candidate package names to check
#'   (already scoped by the caller — see above)
#'
#' @returns the single package name that exports `name`, or `NA_character_`
#'   when zero or more than one candidate does (never guessed)
#' @keywords internal
.repro_find_export_pkg <- function(name, candidates) {
  candidates <- unique(candidates[!is.na(candidates) & nzchar(candidates %||% "")])
  if (!length(candidates) || !nzchar(name %||% "")) return(NA_character_)
  hits <- character(0)
  for (pkg in candidates) {
    if (!requireNamespace(pkg, quietly = TRUE)) next   # not installed: skip
    exports <- tryCatch(getNamespaceExports(asNamespace(pkg)),
                        error = function(e) character(0))
    if (name %in% exports) hits <- c(hits, pkg)
  }
  hits <- unique(hits)
  if (length(hits) == 1) hits else NA_character_
}

# File names a script joins to a variable, as lower-case base names: the literal parts
# of paste(x, "field.csv"), paste0(x, "/field.csv") and, in Python, x + "field.csv". The
# whole name is known only when the code runs. A script that does not parse gives none.
.repro_built_names <- function(code_text, lang = "R") {
  if (is.null(code_text) || length(code_text) == 0) return(character(0))
  found <- if (identical(lang, "Python")) {
    nc <- paste(code_remove_comments(code_text, "Python"), collapse = "\n")
    hits <- regmatches(nc, gregexpr("\\+\\s*(['\"])[^'\"\n]+\\1", nc, perl = TRUE))[[1]]
    gsub("^\\+\\s*['\"]|['\"]$", "", hits, perl = TRUE)
  } else {
    walk <- function(e) {
      out <- character(0)
      if (deparse(e[[1]])[1] %in% c("paste", "paste0", "base::paste", "base::paste0")) {
        args <- as.list(e)[-1]
        if (!is.null(names(args))) args <- args[!nzchar(names(args))]
        literal <- vapply(args, is.character, logical(1))
        if (!all(literal)) out <- unlist(args[literal])
      }
      # e[[i]] is tested directly because x[, 1] holds an empty argument, which
      # cannot be passed on to a function of our own
      for (i in seq_along(e)) if (is.call(e[[i]])) out <- c(out, walk(e[[i]]))
      out
    }
    exprs <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
    unlist(lapply(Filter(is.call, as.list(exprs)), walk), use.names = FALSE)
  }
  found <- found %||% character(0)
  # text that is not valid UTF-8 (escapes turned into bytes by parse()) names no
  # file, and stopped gsub() (see .repro_assigned_names())
  found <- found[validUTF8(found)]
  unique(tolower(basename(gsub("\\\\", "/", found))))
}

# Which rows of a repro_rewrite_paths() table name a file that can be checked before
# the code runs. A name built at run time cannot: the row of a paste() or sprintf() call,
# a name from .repro_built_names() (`built`), a name with a placeholder ({name}.csv,
# %s.pdf), or a piece of one (_field.csv, .png). Such a name is only left out of the
# prediction, and the script is run in any case, so a real file called _data.csv does no
# harm here. A backslash is no such sign, because it separates folders on Windows.
.repro_ref_checkable <- function(d, built = character(0)) {
  is_call <- if ("is_call" %in% names(d)) d$is_call %in% TRUE else rep(FALSE, nrow(d))
  piece <- grepl("^[._]", d$basename) | !grepl(".", d$basename, fixed = TRUE)
  placeholder <- grepl("[%{}$*]|: ", d$ref)
  # a file read from a web address is not one the deposit should hold (#695);
  # a Windows drive written as "C://" is a path, not a web address (#723)
  web <- .is_web_address(d$ref)
  !is_call & !piece & !placeholder & !web & !(tolower(d$basename) %in% built)
}

# The predicted missing files worth reporting. Without a run, all of them. After a run,
# only files the deposit does hold but the code could not use: code_check already lists
# files that are not in the repository, and the run shows what happened to each script.
.repro_inputs_to_report <- function(missing_inputs, execute = FALSE) {
  if (!isTRUE(execute) || nrow(missing_inputs) == 0) return(missing_inputs)
  missing_inputs[missing_inputs$status != "absent" | !is.na(missing_inputs$similar_to), , drop = FALSE]
}

# The predicted missing files that still count after a run: those a script names that
# did not run through. A script that ran without an error did not need its file, as when
# it reads the file only inside if (file.exists()).
.repro_inputs_after_run <- function(missing_inputs, unresolved, file_names, run_results) {
  if (is.null(run_results) || nrow(missing_inputs) == 0) return(missing_inputs)
  ran <- file_names %in% run_results$file_name[
    run_results$outcome %in% c("ran_ok", "run_by_source", "run_by_import")]
  needed <- unlist(unresolved[!ran], use.names = FALSE)
  missing_inputs[missing_inputs$basename %in% needed, , drop = FALSE]
}

# The traffic light before any error in a run is counted. Red is the "code cannot run
# only because size-gated inputs were withheld" story: some inputs missing, and all of
# them size-gated. `clean` says that nothing else in the static check found a problem.
.repro_static_light <- function(missing_inputs, clean) {
  n <- nrow(missing_inputs)
  if (n > 0 && sum(missing_inputs$status == "withheld_size") == n) "red"
  else if (clean && n == 0) "green"
  else "yellow"
}

#' Diagnose why a referenced input file is unavailable
#'
#' When a script reads a file that is not present, the reason matters: a file
#' deliberately withheld because it was too large to download is a different
#' finding from a file simply absent from the repository. This cross-references
#' the referenced basenames against the file plan and the download-skip records
#' `download_repo_files()` attaches, and classifies each unresolved reference.
#'
#' @param refs a character vector of referenced file basenames (unresolved reads)
#' @param plan the `psychds_check` table (file_name + target_path)
#' @param structure_df the `data_check` structure table (file_name +
#'   file_location + file_size)
#' @param skipped optional data frame of size-skipped files (the
#'   `oversize_skipped` / `gated` attributes of [download_repo_files()], with a
#'   `file_name` column)
#'
#' @returns a data frame with `basename`, `status` (one of `in_repo_not_downloaded`,
#'   `withheld_size`, `in_archive` (the file is in the repository only inside
#'   a .zip or .tar, so the code cannot read it as the package is), `absent`),
#'   `detail` (a human-readable reason), and
#'   `similar_to` (a candidate near-match basename from the repository's file
#'   list, or `NA` — only ever set for `absent` rows; see below).
#' @export
#' @examples
#' skipped <- data.frame(file_name = "big.csv", file_size = 200 * 1024 * 1024)
#' repro_missing_inputs(c("missing.csv", "big.csv"), plan = NULL,
#'                      structure_df = NULL, skipped = skipped)
repro_missing_inputs <- function(refs, plan, structure_df, skipped = NULL) {
  refs <- unique(tolower(basename(gsub("\\\\", "/", refs))))
  empty <- data.frame(basename = character(0), status = character(0),
                      detail = character(0), similar_to = character(0))
  if (length(refs) == 0) return(empty)

  struct_base <- if (!is.null(structure_df) && "file_name" %in% names(structure_df))
    tolower(basename(gsub("\\\\", "/", structure_df$file_name))) else character(0)
  skip_base <- if (!is.null(skipped) && "file_name" %in% names(skipped))
    tolower(basename(gsub("\\\\", "/", skipped$file_name))) else character(0)
  # Files listed from inside an archive have its name in front of their path
  # ("data.zip/data/x.csv"); the archive is the path up to it (#520, item 2).
  arch_re <- "^(.*?[^/]+\\.(zip|tar|tgz|tar\\.gz))/.*$"
  struct_path <- if (!is.null(structure_df) && "file_path" %in% names(structure_df))
    gsub("\\\\", "/", structure_df$file_path) else rep(NA_character_, length(struct_base))
  struct_archive <- ifelse(!is.na(struct_path) & grepl(arch_re, struct_path, perl = TRUE),
                           sub(arch_re, "\\1", struct_path, perl = TRUE), NA_character_)

  # A file genuinely absent from the repository is sometimes actually PRESENT
  # under a near-identical name — a typo in the code, or a capitalisation/
  # separator mismatch ("Data.csv" referenced, "data.csv" present) — which is a
  # different (and more actionable) finding than "this file was never shared at
  # all". Tried only for an otherwise-`absent` reference (an exact match already
  # resolved above needs no fallback): first the SAME NAME in another data format
  # (a script asking for `data.csv` when only `data.xlsx` was shared — common
  # when authors describe a conversion in prose but never update the code), then
  # a small EDIT DISTANCE on the full basename (a typo/case/punctuation slip).
  # Never guesses across a large distance — a near-miss is surfaced as a
  # candidate for a human to confirm, not silently treated as a match.
  all_candidates <- unique(struct_base)
  # prepared once for the whole listing, not again for every missing file
  cand_ext <- tolower(tools::file_ext(all_candidates))
  cand_key <- .repro_name_key(all_candidates)
  find_similar <- function(b) {
    if (length(all_candidates) == 0) return(NA_character_)
    ext <- tolower(tools::file_ext(b))
    # The same name in another format counts only between data formats: x.csv
    # and x.html sharing a name is a coincidence.
    key <- .repro_name_key(b)
    stem_hit <- all_candidates[cand_key == key & nzchar(key) &
                                 cand_ext != ext & ext %in% .repro_data_exts &
                                 cand_ext %in% .repro_data_exts]
    if (length(stem_hit) > 0) return(stem_hit[[1]])
    # Small edit distance on the full basename, among files of the same
    # extension. Threshold: at most 3 edits, and never more than a
    # quarter of the reference's own length, so a short name ("x.csv") cannot
    # match something unrelated purely because 3 edits is a large fraction of
    # it — same "do not guess" spirit as the rest of this file.
    max_dist <- min(3L, floor(nchar(b) / 4))
    if (max_dist >= 1L) {
      d <- utils::adist(b, all_candidates)[1, ]
      d[cand_ext != ext] <- Inf
      hit <- which(d <= max_dist)
      if (length(hit) > 0) return(all_candidates[hit[which.min(d[hit])]])
    }
    # One name is the other with a piece added at its start or end, as a file
    # numbered or dated before it was shared: Plants2024.txt for Plants.txt
    # (10.1111/1365-2435.14714), VideoData.csv for FSVideoData.csv
    # (10.1111/1365-2435.14431) (#575, item 11). Same extension, a name of at
    # least four letters or digits, and only the one file with the shortest piece.
    if (nchar(key) < 4) return(NA_character_)
    short <- ifelse(nchar(cand_key) < nchar(key), cand_key, key)
    long <- ifelse(nchar(cand_key) < nchar(key), key, cand_key)
    affix <- cand_ext == ext & nchar(short) >= 4 & cand_key != key &
      (startsWith(long, short) | endsWith(long, short))
    if (!any(affix)) return(NA_character_)
    extra <- abs(nchar(cand_key) - nchar(key))
    best <- which(affix & extra == min(extra[affix]))
    if (length(best) == 1) all_candidates[best] else NA_character_
  }

  rows <- lapply(refs, function(b) {
    if (b %in% skip_base) {
      i <- which(skip_base == b)[1]
      # without a file_size column the size is left out: NULL[i] stopped the
      # function ("argument is of length zero") (U135)
      sz <- if ("file_size" %in% names(skipped))
        suppressWarnings(as.numeric(skipped$file_size[i])) else NA_real_
      mb <- if (is.finite(sz)) sprintf(" (%.0f MB)", sz / (1024 * 1024)) else ""
      return(data.frame(basename = b, status = "withheld_size",
                        detail = sprintf(
                          "referenced file is in the repository but was not downloaded%s: over the size cap",
                          mb), similar_to = NA_character_))
    }
    # in the repository only inside an archive: the code runs on the package
    # as it is, so it cannot read the file before someone unpacks it
    in_arch <- which(struct_base == b)
    if (length(in_arch) && all(!is.na(struct_archive[in_arch]))) {
      return(data.frame(basename = b, status = "in_archive",
                        detail = sprintf("referenced file is only inside %s; unpack it so the code finds it",
                                         paste(unique(struct_archive[in_arch]), collapse = ", ")),
                        similar_to = NA_character_))
    }
    if (b %in% struct_base) {
      i <- which(struct_base == b)[1]
      loc <- if ("file_location" %in% names(structure_df))
        structure_df$file_location[i] else NA_character_
      downloaded <- !is.na(loc) && nzchar(loc) && file.exists(loc %||% "")
      if (!downloaded)
        return(data.frame(basename = b, status = "in_repo_not_downloaded",
                          detail = "referenced file is listed in the repository but was not downloaded",
                          similar_to = NA_character_))
      # Present and downloaded — not actually missing; caller filters these out.
      return(data.frame(basename = b, status = "present",
                        detail = "referenced file is available",
                        similar_to = NA_character_))
    }
    similar <- find_similar(b)
    detail <- if (is.na(similar)) "referenced file is not present in the repository"
      else if (tolower(tools::file_ext(similar)) != tolower(tools::file_ext(b)))
        sprintf("the deposit holds %s, the code reads %s", similar, b)
      else sprintf("referenced file is not present in the repository, but a similarly-named file exists: %s",
                   similar)
    data.frame(basename = b, status = "absent", detail = detail,
              similar_to = similar)
  })
  out <- dplyr::bind_rows(rows)
  out[out$status != "present", , drop = FALSE]
}

# What a file is when it is not text, from its first bytes: saved R data
# (save()/saveRDS(), compressed or not), another compressed file, or a file with
# zero bytes in its first 4 KB, which text does not have. NA for text. Authors
# sometimes save data under a name ending in .R: 10.1111/2041-210X.13897's
# bbs-btnw-bundle.R is R data compressed with gzip (#568).
.repro_binary_kind <- function(path) {
  .binary_kind_raw(tryCatch(readBin(path, "raw", 4096L), error = function(e) raw(0)))
}

#' Sniff whether a `.R`/`.Rmd` file that failed to parse is actually R
#'
#' A parse failure ([code_parse_r()], via `code_check`'s `parse_error`) is
#' usually a genuine defect in the paper's code — but occasionally the file
#' was never R source at all (a serialized JSON/HTML widget export saved with
#' a `.R` extension) or is a well-known non-R DSL (a JAGS/BUGS model
#' definition, see [.repro_is_jags_model()]). Reporting either of those as
#' "failed to parse" reads identically to a real syntax error in real
#' analysis code, giving a reader no way to tell "the author has a bug" from
#' "this file was never R to begin with".
#'
#' Deliberately conservative: only the UNAMBIGUOUS cases are flagged (a JSON
#' object/array spanning essentially the whole file, or a clear HTML/XML
#' doctype/tag at the very start) — checked on the RAW text, not something
#' `code_parse_r()` already tried to parse as R, so this never depends on
#' *why* the parse failed. Anything else (including a real, if unusual, R
#' script) is left alone and reported as a genuine parse failure, same as
#' before this existed.
#'
#' @param code_text the file's raw text (character vector, one element per
#'   line, as read by `code_read()`/`code_extract_r()`)
#'
#' @returns `NA_character_` when nothing matches (treat as a genuine parse
#'   failure), else one of `"JSON"`, `"HTML"`, `"XML"` naming what was
#'   detected
#' @keywords internal
.repro_content_sniff <- function(code_text) {
  if (is.null(code_text) || !length(code_text)) return(NA_character_)
  txt <- trimws(paste(code_text, collapse = "\n"))
  if (!nzchar(txt)) return(NA_character_)

  # HTML/XML: an unambiguous doctype/root-tag marker at the very start (after
  # stripping leading whitespace) — real R code never legitimately starts
  # this way (a `<` at the very start of a file, before any comment or
  # assignment, is not valid R syntax either).
  if (grepl("^<!DOCTYPE\\s+html", txt, ignore.case = TRUE, perl = TRUE)) return("HTML")
  if (grepl("^<html\\b", txt, ignore.case = TRUE, perl = TRUE)) return("HTML")
  if (grepl("^<\\?xml\\b", txt, ignore.case = TRUE, perl = TRUE)) return("XML")

  # JSON: the file starts with `{` or `[` AND the matching close (found by a
  # simple bracket-depth scan, respecting quotes) is at or near the very end
  # of the file — "spans essentially the whole file", not merely a `{` that
  # opens an R block at the top of an otherwise-real script (e.g. a script
  # that starts with `{ x <- 1; ... }` -- rare, but real R). Requiring the
  # closing bracket to land in roughly the last 1% of the text (or the last
  # 5 characters, whichever is larger) is what keeps this conservative.
  first_ch <- substr(txt, 1, 1)
  if (first_ch %in% c("{", "[")) {
    close_ch <- if (first_ch == "{") "}" else "]"
    # Characters split once: this walks a WHOLE file, and substr(txt, i, i)
    # made it quadratic in the file's length (#481).
    chars <- strsplit(txt, "", fixed = TRUE)[[1]]
    n <- length(chars)
    depth <- 0L; i <- 1L; in_str <- NA_character_; end <- NA_integer_
    while (i <= n) {
      ch <- chars[i]
      if (!is.na(in_str)) {
        if (ch == "\\") i <- i + 1L
        else if (ch == in_str) in_str <- NA_character_
      } else if (ch %in% c('"')) in_str <- ch   # JSON strings are double-quoted only
      else if (ch == first_ch) depth <- depth + 1L
      else if (ch == close_ch) { depth <- depth - 1L; if (depth == 0L) { end <- i; break } }
      i <- i + 1L
    }
    if (!is.na(end)) {
      tail_len <- n - end
      # A trailing `# roxygen`-style comment or blank lines after the closing
      # bracket would still be "essentially the whole file"; anything with
      # substantial trailing content is left alone (more likely a real R
      # block followed by more R code).
      if (tail_len <= max(5L, ceiling(n * 0.01))) return("JSON")
    }
  }
  NA_character_
}

#' Recognise a JAGS/BUGS model-definition file
#'
#' A JAGS/BUGS model (`model { ... }`) is written in JAGS's own modelling
#' language, not R, and is meant to be passed as a text file to
#' `rjags::jags.model()`/`R2jags::jags()`/`runjags::run.jags()`, never parsed
#' as R directly — authors frequently save one with a `.R` extension, which
#' then fails [code_parse_r()] and reads identically to a genuine broken R
#' script. Matched via three signals, any one of which is treated as
#' sufficient (the third — an actual calling reference from the paper's own
#' code — is the strongest, since it confirms the paper's own code treats
#' this file as a JAGS model rather than something to run directly):
#'
#' 1. the file's first non-comment, non-blank content is the token `model`
#'    followed by `{`, also on the next line, or a `data { ... }` block with a
#'    `model` block after it;
#' 2. its path contains a component named `jags_script`/`bugs_script`/
#'    `jags_model` (case-insensitive);
#' 3. it is referenced elsewhere in the SAME paper's own R code as the
#'    `file=`/first argument to `rjags::jags.model()`, `R2jags::jags()`, or
#'    `runjags::run.jags()`.
#'
#' @param code_text the file's raw text (character vector, one element per
#'   line)
#' @param file_name the file's own name/path (checked for a `jags_script`/
#'   `bugs_script`/`jags_model` path component)
#' @param other_code_text optional list of OTHER files' code text (e.g. the
#'   paper's other R files) to scan for a `jags.model()`/`jags()`/`run.jags()`
#'   call naming this file — `NULL` skips this (strongest) signal
#'
#' @returns `TRUE` when any signal matches, else `FALSE`
#' @keywords internal
.repro_is_jags_model <- function(code_text, file_name = "", other_code_text = NULL) {
  if (!is.null(code_text) && length(code_text)) {
    nc <- code_remove_comments(code_text, "R")
    nc <- nc[nzchar(trimws(nc))]
    if (length(nc)) {
      start <- paste(utils::head(nc, 2), collapse = " ")
      if (grepl("^\\s*model\\s*\\{", start, perl = TRUE)) return(TRUE)
      if (grepl("^\\s*data\\s*\\{", start, perl = TRUE) &&
          any(grepl("^\\s*model\\s*(\\{|$)", nc, perl = TRUE))) return(TRUE)
    }
  }
  if (nzchar(file_name %||% "") &&
      grepl("(^|[/\\\\])(jags_script|bugs_script|jags_model)([/\\\\]|$)",
           file_name, ignore.case = TRUE, perl = TRUE)) return(TRUE)

  if (!is.null(other_code_text) && length(other_code_text)) {
    fn_base <- basename(gsub("\\\\", "/", file_name %||% ""))
    call_pat <- paste0(
      "\\b(rjags::jags\\.model|jags\\.model|R2jags::jags|runjags::run\\.jags|run\\.jags)",
      "\\s*\\(\\s*(?:file\\s*=\\s*)?['\"]([^'\"]+)['\"]")
    for (ct in other_code_text) {
      if (is.null(ct) || !length(ct)) next
      joined <- paste(code_remove_comments(ct, "R"), collapse = "\n")
      m <- regmatches(joined, gregexpr(call_pat, joined, perl = TRUE))[[1]]
      if (!length(m)) next
      refs <- sub(paste0(".*", call_pat), "\\2", m, perl = TRUE)
      if (nzchar(fn_base) && fn_base %in% basename(gsub("\\\\", "/", refs)))
        return(TRUE)
    }
  }
  FALSE
}

# The functions an R file defines, when defining things is all it does: apart from
# functions, only library() calls, constants and the like. Empty otherwise, also for
# a file that does not parse. Such a file is not an analysis: run on its own it
# "succeeds" without doing anything. A function counts when a script uses it (#568).
.repro_function_names <- function(code_text) {
  ex <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex) || !length(ex)) return(character(0))
  literal <- function(x) is.atomic(x) || (is.call(x) && identical(x[[1]], as.name("c")) &&
                                            all(vapply(.repro_call_parts(x)[-1], literal, logical(1))))
  setup <- c("library", "require", "requireNamespace", "suppressPackageStartupMessages",
             "setGeneric", "setMethod", "setClass", "setValidity", "setRefClass")
  defs <- character(0)
  for (e in ex) {
    if (is.atomic(e)) next
    if (!is.call(e)) return(character(0))
    if (identical(deparse(e[[1]])[1], "utils::globalVariables")) next
    if (!is.name(e[[1]])) return(character(0))
    f <- as.character(e[[1]])
    if (f %in% setup) next
    if (!f %in% c("<-", "=", "<<-") || length(e) != 3 ||
        !(is.name(e[[2]]) || is.character(e[[2]]))) return(character(0))
    v <- e[[3]]
    if (is.call(v) && identical(v[[1]], as.name("function"))) defs <- c(defs, as.character(e[[2]]))
    else if (!literal(v)) return(character(0))
  }
  defs
}

# The scripts that use a file's functions: calling one by name, or sourcing the file.
.repro_function_users <- function(fn, functions, code_text_list, sources = list()) {
  others <- setdiff(names(code_text_list), fn)
  if (!length(functions) || !length(others)) return(character(0))
  # every special character is escaped, not only the dot: a function defined
  # in quotes or backticks ("[.myclass", `%||%`) made the pattern invalid or
  # match any "(" after a space
  called <- paste0("(^|[^A-Za-z0-9._])(", paste(.regex_escape(functions), collapse = "|"), ")\\s*\\(")
  base <- tolower(basename(gsub("\\\\", "/", fn)))
  others[vapply(others, function(o) {
    base %in% sources[[o]] ||
      any(grepl(called, iconv(code_text_list[[o]], "", "UTF-8", sub = ""), perl = TRUE))
  }, logical(1))]
}

# A package's own tests: run on their own, they test whether the package is
# installed, not whether the paper's analysis reproduces.
.repro_is_r_test <- function(paths) {
  grepl("(^|/)tests/testthat(/|\\.[Rr]$)", gsub("\\\\", "/", paths))
}

# The same for Python, and the file that installs a package. A name alone is not
# enough: model_test.py and predict_test.py can be analyses.
.repro_is_py_test <- function(path, code_text) {
  path <- tolower(gsub("\\\\", "/", path))
  base <- basename(path)
  if (!grepl("\\.py$", base)) return(FALSE)
  if (base == "conftest.py") return(TRUE)
  has <- function(pat) any(grepl(pat, code_text, perl = TRUE, useBytes = TRUE))
  if (base == "setup.py")
    return(has("^\\s*(import|from)\\s+(setuptools|distutils)\\b") && has("\\bsetup\\s*\\("))
  in_tests <- grepl("(^|/)tests?/", path)
  named <- grepl("^test_.*\\.py$|_test\\.py$|^tests?\\.py$", base)
  ((named || in_tests) && has("^\\s*(import|from)\\s+(pytest|unittest|nose|django\\.test)\\b")) ||
    (in_tests && has("^\\s*def\\s+test_"))
}

# The report's section on files that are not run on their own; NULL when none.
# `why` gives, for a file that is not part of the analysis, the sentence of
# .repro_software_kind() (NA for a package's tests and setup.py).
.repro_not_run_report <- function(file_names, kinds, used_by = NULL, why = NULL, read_msg = NULL) {
  fn <- kinds %in% "defines_functions"
  ts <- kinds %in% "not_analysis"
  nr <- kinds %in% "not_read"   # #620
  em <- kinds %in% "empty"
  if (!any(fn) && !any(ts) && !any(nr) && !any(em)) return(NULL)
  used <- if (is.null(used_by)) rep(NA_character_, length(kinds)) else used_by
  c("#### Files not run on their own",
    if (any(nr)) sprintf(
      paste0("%d file%s could not be read, so %s not run and %s to be checked again: ",
             "this may be a problem of the computer that ran the check, not of the %s."),
      sum(nr), plural(sum(nr)), plural(sum(nr), "it was", "they were"),
      plural(sum(nr), "needs", "need"), plural(sum(nr), "file", "files")),
    if (any(nr)) scroll_table(data.frame(
      File = file_names[nr],
      Why = if (is.null(read_msg)) "" else read_msg[nr],
      check.names = FALSE), maxrows = 10),
    if (any(em)) sprintf(
      "%d file%s %s empty, so there is nothing to run, and %s not counted as %s: %s.",
      sum(em), plural(sum(em)), plural(sum(em), "is", "are"), plural(sum(em), "it is", "they are"),
      plural(sum(em), "a script", "scripts"), paste(file_names[em], collapse = ", ")),
    if (any(fn)) sprintf(
      paste0("%d file%s only define%s functions, so running %s on %s own says nothing: a ",
             "function counts when a script uses it. These files are not counted as scripts. ",
             "%d %s used by no script in the deposit."),
      sum(fn), plural(sum(fn)), plural(sum(fn), "s", ""), plural(sum(fn), "it", "them"),
      plural(sum(fn), "its", "their"), sum(is.na(used[fn])), plural(sum(is.na(used[fn])), "is", "are")),
    if (any(fn)) scroll_table(data.frame(
      File = file_names[fn],
      `Used by` = ifelse(is.na(used[fn]), "no script", used[fn]),
      check.names = FALSE), maxrows = 10),
    if (any(ts)) sprintf(
      paste0("%d file%s %s not part of the analysis but of software (a package, its tests or ",
             "documentation, a tool, a web application), so %s not run or counted as scripts."),
      sum(ts), plural(sum(ts)), plural(sum(ts), "is", "are"), plural(sum(ts), "it was", "they were")),
    if (any(ts)) scroll_table(data.frame(
      File = file_names[ts],
      Why = .repro_not_analysis_why(if (is.null(why)) rep(NA_character_, sum(ts)) else why[ts]),
      check.names = FALSE), maxrows = 10))
}

# ─────────────────────────────────────────────────────────────────────────────
# EXECUTION helpers (the `execute = TRUE` phase). Everything below actually runs
# downloaded code, so it is reached only when the caller explicitly opts in via
# reproducibility_check(execute = TRUE). Each script runs in an isolated
# subprocess (callr) so a crash cannot take down the R session; note this
# isolates crashes, NOT the filesystem or network — running untrusted code is a
# deliberate, gated action. The layout is materialised into a throwaway temp dir
# so the real psychds output and the download cache are never touched.
# ─────────────────────────────────────────────────────────────────────────────

# The file on disk behind each row of a plan, or NA when it has none.
#
# A plan that names each row's own source file (the package layout, see
# .repro_package_plan()) is used as it is. A plan made by psychds_file_plan()
# has one row per row of structure_df, in the same order, so row i's file is
# structure row i's. Only a plan that is neither (filtered, or built by hand)
# is looked up by file name, then by base name. The name lookup alone took
# the first file of that name: the demographics.csv of several OSF components
# all got the first component's content, and in repro_rewrite_paths() they
# then had the same content hash and were taken for copies of one file.
.repro_plan_sources <- function(plan, structure_df) {
  n <- nrow(plan)
  out <- rep(NA_character_, n)
  if (!n) return(out)
  exists_ <- function(p) !is.na(p) & nzchar(p %||% "") & file.exists(p %||% "")

  own <- if ("source" %in% names(plan)) plan$source else rep(NA_character_, n)
  has_own <- exists_(own)
  out[has_own] <- own[has_own]

  if (is.null(structure_df) ||
      !all(c("file_name", "file_location") %in% names(structure_df)))
    return(out)

  # psychds_file_plan() gives a row without a file name its path's base name
  s_name <- structure_df$file_name
  no_name <- is.na(s_name) | !nzchar(s_name)
  s_name[no_name] <- basename(structure_df$file_path %||% rep(NA_character_, nrow(structure_df)))[no_name]
  aligned <- nrow(structure_df) == n &&
    identical(as.character(plan$file_name), as.character(s_name))

  if (aligned) {
    loc <- structure_df$file_location
    use <- !has_own & exists_(loc)
    out[use] <- loc[use]
    return(out)
  }

  loc_lookup <- stats::setNames(structure_df$file_location, structure_df$file_name)
  # basename index, for when plan file_name and structure file_name differ by dir
  loc_base <- stats::setNames(loc_lookup, tolower(basename(names(loc_lookup))))
  for (i in which(!has_own)) {
    fn <- plan$file_name[i]
    if (is.na(fn)) next
    if (fn %in% names(loc_lookup) && exists_(loc_lookup[[fn]])) {
      out[i] <- loc_lookup[[fn]]; next
    }
    b <- tolower(basename(fn))
    if (b %in% names(loc_base) && exists_(loc_base[[b]])) out[i] <- loc_base[[b]]
  }
  out
}

