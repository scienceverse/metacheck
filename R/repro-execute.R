#' Write path-rewritten scripts into the materialised layout
#'
#' Each script's referenced data paths are rewritten to their Psych-DS target
#' (via the per-file `repro_rewrite_paths()` result) so that, run from `root`,
#' the reads/writes resolve against the materialised tree. The rewritten script
#' text is written to `root/<script target_path>` (or, when the plan has no
#' target for the script itself, to `root/<basename>` at the top level so it is
#' still runnable). A reference left ambiguous or unmatched is written unchanged
#' — the static report already flagged it.
#'
#' @param code_text_list named list of per-file code text (names are file_names)
#' @param rewrite_list named list of `repro_rewrite_paths()` results, same order
#' @param plan the `psychds_check` table (to find each script's own target_path)
#' @param root the materialised layout root
#'
#' @details
#' A `setwd()` call in analysis code is bad practice: it hardcodes an assumption
#' about where the code runs (often an absolute path on the author's own machine,
#' e.g. `setwd("D:/Dropbox/...")`), and it overrides the working directory the
#' runner sets to the materialised layout — so the script's relative reads then
#' resolve against a directory that does not exist here, and the reproduction
#' fails for a reason that has nothing to do with the analysis. To run the code
#' we therefore **comment out every `setwd()` call** (recorded per file in
#' `setwd_removed` and flagged in the report). The transform is in the same
#' spirit as the path rewriting: it makes the author's script runnable in its new
#' location without changing the analysis. A script that only reproduces after a
#' `setwd()` is removed is reported as "reproducible after ignoring a `setwd()`
#' that should not have been in the code and needs to be fixed".
#'
#' @param inject_libs optional named character vector/list (names are
#'   `file_name`s already present in `code_text_list`) — one or more package
#'   names to inject as `library(<pkg>)` calls at the very top of that
#'   script's text before it is written. Used by the module's corrective
#'   re-run for a `could not find function "X"` error (see
#'   [.repro_missing_fn_pkgs()] for which packages) —
#'   reusing this function's existing text-rewrite plumbing rather than a
#'   separate rewrite path. `NULL` (default) injects nothing, unchanged from
#'   before this parameter existed. R only: there is no Python corrective
#'   re-run (the module's missing-dependency/undefined-name recovery is
#'   namespace-export-based — see `.repro_find_export_pkg()` — with no
#'   equivalent built for Python's `import` statements), so this is ignored
#'   for a file whose `lang` is `"Python"`.
#' @param lang the language each element of `code_text_list` is in: a single
#'   string applied to every file (default `"R"`), or a named character
#'   vector keyed by file_name for a mixed-language set (same shape as
#'   [repro_file_io()]'s own `lang`). Selects the write-redirect function
#'   names ([.repro_redirect_writes()]) and the working-directory override
#'   that is replaced with a statement that does nothing (`setwd()` becomes
#'   `invisible(NULL)` in R, `os.chdir()` becomes `pass` in Python).
#'   Python's font-substitution analogue is deliberately NOT built: an
#'   unavailable font is a matplotlib WARNING with a silent DejaVu Sans
#'   fallback, not the hard "invalid font type" failure
#'   `family =`/`base_family =` causes in R's graphics devices (the actual
#'   reason this transform exists for R) — rewriting Python's many
#'   `rcParams`/`plt.rc()`/`fontdict=` spellings would be solving a failure
#'   mode Python's own ecosystem does not have here.
#'
#' @param script_paths optional character vector, one per element of
#'   `code_text_list`: the path (relative to `root`) to write that script to,
#'   as the package layout ([.repro_package_plan()]) needs. `NULL` (default),
#'   or an `NA` element, places the script by its basename in `plan`, as
#'   before.
#' @param writes_in_place if `TRUE` (the package layout), a write stays where
#'   the code puts it, so a later script finds the file where it expects it;
#'   only a write to an absolute path or out of the package (a relative path
#'   that, counted from the folder the script runs from, ends above the top) is
#'   redirected to `output/`. A quoted relative path whose folder exists from the script's
#'   own folder (or its `.Rproj` folder) but not from the top is first
#'   rewritten to its path from the top, for reads and writes alike.
#'   `FALSE` (default) redirects every write, as before.
#' @param run_dirs optional folder each script runs from, from `root`
#'   (`.repro_run_folders()`), which becomes its `run_dir`. `NULL` (default) runs
#'   every script from `root`.
#' @param prepend optional named list, by file name: lines to put at the top of a
#'   script, such as loading another script first (`.repro_run_after_lines()`).
#' @param replace_env_calls if `TRUE`, the calls to groundhog, checkpoint and renv
#'   in R code are replaced, since packages are installed before the run, and such
#'   a call would need the network (see `.repro_neutralise_env_calls()`).
#'   `FALSE` (default) leaves them.
#' @param write if `FALSE`, no script is changed or written (nothing will run,
#'   because too little time is left), and the table says so: `script_path` is
#'   `NA`. `TRUE` is the default.
#' @returns a data frame with `file_name`, `script_path` (absolute path written),
#'   `run_dir` (the working directory a run should use — always `root`),
#'   `setwd_removed` (count of `setwd()`/`os.chdir()` calls replaced with a
#'   statement that does nothing),
#'   `env_calls_replaced` (count of groundhog, checkpoint and renv calls replaced),
#'   `screen_calls_replaced` (the calls that need a screen replaced in R code,
#'   one name per call, joined by "; "; see `.repro_replace_screen_calls()`),
#'   `slashes_fixed` (the quoted Windows paths given `/`, as they were, joined by
#'   "; "; see `.repro_slash_paths()`),
#'   `setwd_folder_removed` (the paths made relative to the working folder
#'   because they lay under the folder of a removed `setwd()`, as
#'   "before -> after", joined by "; "; see `.repro_strip_setwd_folder()`),
#'   `setwd_paths` (comma-joined paths those calls named, for the warning),
#'   `writes_redirected` (the writes sent to `output/`, as "before -> after",
#'   joined by "; "),
#'   `family_replaced` (count of `family =`/`base_family =` named-font
#'   arguments replaced with `"sans"`, so a plot call does not fail with
#'   "invalid font type" for a font not registered on the machine running the
#'   sandbox), `family_detail` (semicolon-joined `<old> -> "sans"` text for
#'   each replacement), and `library_injected` (the package name(s) injected
#'   via `inject_libs` for that file, comma-joined, or `NA` when none was).
#' @export
#' @examples
#' root <- file.path(tempdir(), "scripts_demo")
#' plan <- data.frame(file_name = c("analysis.R", "x.csv"),
#'                    target_path = c("analysis/analysis.R", "data/study-x_data.csv"))
#' code <- list(analysis.R = 'a <- read.csv("x.csv")')
#' rw <- list(analysis.R = repro_rewrite_paths(code$analysis.R, "analysis.R", plan))
#' out <- repro_write_scripts(code, rw, plan, root)
#' readLines(out$script_path)
repro_write_scripts <- function(code_text_list, rewrite_list, plan, root,
                                inject_libs = NULL, lang = "R",
                                script_paths = NULL, writes_in_place = FALSE,
                                replace_env_calls = FALSE, run_dirs = NULL, prepend = NULL,
                                write = TRUE) {
  fnames <- names(code_text_list)
  plan_base <- if (!is.null(plan) && "file_name" %in% names(plan))
    tolower(basename(plan$file_name)) else character(0)
  lang_for <- if (length(lang) == 1) stats::setNames(rep(lang, length(fnames)), fnames)
    else lang[fnames]

  script_target <- function(fn, i) {
    # The package layout gives each script its own path, so two scripts with
    # the same name (two __init__.py) do not land on one place.
    own <- if (!is.null(script_paths)) script_paths[[i]] else NA_character_
    if (!is.na(own) && nzchar(own)) return(own)
    # A script's own place in the tree: match its basename in the plan; else put
    # it at the tree root under its basename so it is still runnable.
    if (length(plan_base)) {
      m <- which(plan_base == tolower(basename(fn)) &
                   !is.na(plan$target_path) & nzchar(plan$target_path %||% ""))
      if (length(m) >= 1) return(plan$target_path[m[[1]]])
    }
    basename(fn)
  }

  # nothing will run: the same table, with no script changed or written
  if (!isTRUE(write)) {
    n <- length(code_text_list)
    return(data.frame(file_name = as.character(fnames), script_path = rep(NA_character_, n), run_dir = rep(root, n),
                      setwd_removed = rep(0L, n), env_calls_replaced = rep(0L, n),
                      screen_calls_replaced = rep("", n), slashes_fixed = rep("", n),
                      setwd_folder_removed = rep("", n), setwd_paths = rep("", n),
                      lib_loc_removed = rep("", n), writes_redirected = rep("", n),
                      family_replaced = rep(0L, n), family_detail = rep("", n),
                      library_injected = rep(NA_character_, n)))
  }

  rows <- lapply(seq_along(code_text_list), function(i) {
    fn  <- fnames[[i]]
    txt <- code_text_list[[i]]
    rw  <- rewrite_list[[fn]]
    # One line per script, like the run step's own: without it a slow rewrite
    # of a very large script could not be told apart from a hang (#481).
    message("[repro]   rewriting '", fn, "' (", sum(nchar(txt, type = "bytes")), " bytes) ...")
    fn_lang <- lang_for[[i]] %||% "R"
    txt <- .repro_apply_rewrites(txt, rw)
    # a path under the folder of a setwd() removed below counts from the working
    # folder, before the Windows paths are changed (#578, item 3)
    under_setwd <- .repro_strip_setwd_folder(txt, .repro_neutralise_setwd(txt, fn_lang)$paths)
    txt <- under_setwd$txt
    slashed <- .repro_slash_paths(txt)
    txt <- slashed$txt

    # Redirect WRITE calls into the sandbox's flat output/ folder (see
    # .repro_redirect_writes()'s own roxygen for why: an unrewritten write
    # commonly targets a relative directory that does not exist in the
    # materialised layout — a sandboxing artefact, not a real reproducibility
    # finding — confirmed against a real corpus paper's script writing to
    # "../Data/Cleaned/..."). Applied on the WHOLE joined text (a write call
    # can wrap across lines, e.g. piped into write.csv() on its own line), then
    # re-split back into per-line form so the rest of this function's
    # line-vector operations (setwd detection below) still work unchanged.
    #
    # The output folder is given RELATIVE to the sandbox root ("output/"), not
    # as file.path(root, "output"): the root is a host path, and in the Docker
    # sandbox the same folder is mounted at /sandbox, so an absolute host path
    # does not exist inside the container and every script that wrote a file
    # failed with "cannot open the connection" (#502). Every run uses the root
    # as its working directory (run_dir, in both sandboxes; setwd()/os.chdir()
    # are neutralised below), which is also what the rewritten READ paths
    # (plan target paths, relative to the root) already rely on.
    # In the package layout, a path counted from the script's own (or its
    # .Rproj) folder is rewritten to its path from the top first, so such a
    # write stays in the package and a later script reads it there (#523)
    run_dir <- if (is.null(run_dirs)) "." else run_dirs[[i]]
    if (isTRUE(writes_in_place) && run_dir == ".")
      txt <- .repro_relocate_relative_paths(txt, script_target(fn, i), plan)
    wr <- all_wr <- .repro_redirect_writes(txt, lang = fn_lang)
    # In the package layout a write stays where the code puts it, so a later
    # script reads the file where it expects it; only a write to an absolute
    # path (the author's computer) or out of the package goes to output/.
    if (isTRUE(writes_in_place) && nrow(wr) > 0)
      wr <- wr[.repro_write_leaves(wr, run_dir), , drop = FALSE]
    # A write stays in place, so a folder the deposit lacks must exist: an empty
    # output folder is often not deposited, and the write stopped (#568, item 20).
    if (isTRUE(writes_in_place)) .repro_make_write_folders(all_wr, root, run_dir, txt)
    writes_redirected <- character(0)
    if (nrow(wr) > 0) {
      joined_txt <- paste(txt, collapse = "\n")
      # output/ is at the root, so from a folder below it the path goes up first
      ups <- if (run_dir == ".") "" else strrep("../", length(strsplit(run_dir, "/", fixed = TRUE)[[1]]))
      for (k in seq_len(nrow(wr))) {
        repl <- gsub("{{REPRO_OUTPUT}}", paste0(ups, "output/"), wr$replacement[k], fixed = TRUE)
        joined_txt <- .repro_replace_call(joined_txt, wr$call_text[k], repl, all = FALSE)
      }
      txt <- strsplit(joined_txt, "\n", fixed = TRUE)[[1]]
      # recorded for `$modifications`, which did not list a redirected write (#759)
      writes_redirected <- sprintf("%s -> %s", ifelse(is.na(wr$target), wr$redirected_name, wr$target),
                                   paste0(ups, "output/", wr$redirected_name))
    }

    # Replace setwd() lines so they cannot override the sandbox wd. Record
    # how many, and the path each named, for the report's warning.
    sw <- .repro_neutralise_setwd(txt, fn_lang)
    txt <- sw$txt
    setwd_n <- sw$n
    setwd_paths <- sw$paths

    env_n <- 0L
    if (isTRUE(replace_env_calls) && identical(fn_lang, "R")) {
      env <- .repro_neutralise_env_calls(txt)
      txt <- env$txt
      env_n <- env$n
    }

    # calls that need a screen, which the run does not have (#580)
    screen <- if (identical(fn_lang, "R")) .repro_replace_screen_calls(txt) else
      list(txt = txt, calls = character(0))
    txt <- screen$txt

    # lib.loc pointing to a folder on the authors' computer (#594)
    lib_loc <- if (identical(fn_lang, "R")) .repro_drop_author_lib_loc(txt) else
      list(txt = txt, paths = character(0))
    txt <- lib_loc$txt

    # Replace a named font family (family = "Times New Roman", base_family =
    # "Arial", ...) with grid's own universal fallback "sans" — a specific
    # named font is very commonly NOT registered as usable on the machine
    # actually running the sandboxed subprocess (no font-registration setup
    # of its own, unlike the author's own interactive session where the OS
    # font is simply present), so the plot call fails with "invalid font
    # type" for a reason that has nothing to do with the analysis itself —
    # confirmed against a real corpus paper's theme_few(base_family = "Times
    # New Roman") failing exactly this way in the callr subprocess. "sans" is
    # grid's own documented generic family name, resolved by every graphics
    # device without needing the named font installed at all. Deliberately
    # narrow: only a `family =` / `base_family =` NAMED argument is touched
    # (not any quoted string that merely looks like a font name), the same
    # "do not guess beyond what is clearly the thing in question" restraint
    # the rest of this function's rewrites already follow. R only — see this
    # function's own `lang` docs for why Python has no equivalent here.
    family_pat <- "\\b(base_family|family)\\s*=\\s*(['\"])[^'\"]*\\2"
    joined_for_family <- paste(txt, collapse = "\n")
    family_m <- gregexpr(family_pat, joined_for_family, perl = TRUE)
    family_all <- if (identical(fn_lang, "R")) regmatches(joined_for_family, family_m)[[1]] else character(0)
    # A model's family is no font: glmmTMB(..., family = "nbinom2") became
    # family = "sans" and stopped (#568)
    is_font <- .repro_is_font_family(family_all)
    family_matches <- family_all[is_font]
    family_n <- length(family_matches)
    if (family_n > 0) {
      regmatches(joined_for_family, family_m) <- list(ifelse(
        is_font, sub(family_pat, "\\1 = \"sans\"", family_all, perl = TRUE), family_all))
      txt <- strsplit(joined_for_family, "\n", fixed = TRUE)[[1]]
    }

    # Inject a missing library() call at the very top of the script, when the
    # caller resolved an undefined-function error to exactly one package (see
    # this function's own `inject_libs` param docs above). Prepended, not
    # inserted at the error's own line: the injected package must be attached
    # before ANY of the script's code runs, since a `library()` earlier in
    # the same file could otherwise already have been attempted and failed
    # first (also, the corrective rerun only has a file-level signal — "this
    # script needs package P" — not a line number to target). R only — see
    # this function's own `inject_libs` docs above.
    # One or more packages per file (a script that relies on the packages
    # another script of the project attaches gets all of them).
    injected_pkg <- if (identical(fn_lang, "R") && !is.null(inject_libs) &&
                        fn %in% names(inject_libs))
      inject_libs[[fn]] else character(0)
    injected_pkg <- injected_pkg[!is.na(injected_pkg) & nzchar(injected_pkg)]
    if (length(injected_pkg))
      txt <- c(sprintf("library(%s)  # [reproducibility_check injected]", injected_pkg), txt)
    if (fn %in% names(prepend)) txt <- c(prepend[[fn]], txt)

    tgt  <- script_target(fn, i)
    # A document (R Markdown, Quarto, a Jupyter notebook) runs as the code taken
    # out of it, written next to it under its own name with the language's
    # extension ("analysis.Rmd.R"); the document stays as deposited, so a script
    # that renders it (rmarkdown::render(), quarto::quarto_render(), nbconvert)
    # finds it whole. In vtwbs_v2 the .qmd files had become bare R code, so the
    # main script rendered nothing and was reported as having run (#648).
    run_ext <- if (identical(fn_lang, "Python")) "py" else "R"
    if (!grepl(paste0("\\.", run_ext, "$"), tgt, ignore.case = TRUE)) tgt <- paste0(tgt, ".", run_ext)
    dest <- file.path(root, .portable_path(tgt))
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    # A script that cannot be written (a path too long for the system) is run and
    # reported as failed, and the paper's other scripts still run. A file there
    # that is not text, such as R data saved under a name ending in .R, is kept:
    # writing over it made load() fail in five scripts of 10.1111/2041-210X.13897
    # with "bad restore file magic number" (#568).
    keep_binary <- file.exists(dest) && !is.na(.repro_binary_kind(dest))
    written <- keep_binary || tryCatch({
      suppressWarnings(writeLines(txt, dest))
      TRUE
    }, error = function(e) FALSE)
    if (!written) message("[repro]   could not write '", fn, "' to ", dest)
    data.frame(file_name = fn, script_path = dest,
               run_dir = if (run_dir == ".") root else file.path(root, .portable_path(run_dir)),
               setwd_removed = setwd_n,
               env_calls_replaced = env_n,
               screen_calls_replaced = paste(screen$calls, collapse = "; "),
               slashes_fixed = paste(slashed$paths, collapse = "; "),
               setwd_folder_removed = paste(under_setwd$paths, collapse = "; "),
               setwd_paths = paste(setwd_paths, collapse = ", "),
               lib_loc_removed = paste(lib_loc$paths, collapse = "; "),
               writes_redirected = paste(writes_redirected, collapse = "; "),
               family_replaced = family_n,
               family_detail = paste(
                 sprintf("%s -> \"sans\"", family_matches), collapse = "; "),
               library_injected = if (length(injected_pkg))
                 paste(injected_pkg, collapse = ", ") else NA_character_)
  })
  dplyr::bind_rows(rows)
}

# Stan code in the syntax Stan removed in version 2.33 (2023), in the newer form
# that means the same (#568): `#` comments, `<-`, `increment_log_prob()`,
# `get_lp()`, `fabs()`, `_log`/`_cdf_log`/`_ccdf_log` functions, and arrays
# declared after the name (`int y[N];`, `real[] x`). stanc() stopped on them in
# 12 scripts of 10.1111/1365-2656.12673 and 10.1111/1365-2656.13534. Returns the
# lines and the kinds of change made.
.repro_upgrade_stan <- function(txt) {
  if (!length(txt)) return(list(txt = txt, changes = character(0)))
  orig <- txt
  changes <- character(0)
  sub_all <- function(pat, rep, what) {
    new <- gsub(pat, rep, txt, perl = TRUE)
    if (!identical(new, txt)) changes <<- c(changes, what)
    txt <<- new
  }
  sub_all("(?<![/\"])#(?!include)", "//", "# comments")
  sub_all("\\s<-\\s", " = ", "<- assignments")
  sub_all("\\bincrement_log_prob\\s*\\((.*)\\)\\s*;", "target += \\1;", "increment_log_prob()")
  sub_all("\\bget_lp\\s*\\(\\s*\\)", "target()", "get_lp()")
  sub_all("\\bfabs\\s*\\(", "abs(", "fabs()")
  sub_all("_ccdf_log\\s*\\(", "_lccdf(", "_ccdf_log()")
  sub_all("_cdf_log\\s*\\(", "_lcdf(", "_cdf_log()")
  # name_log(y, a, b) -> name_lpdf(y | a, b), or _lpmf for a discrete distribution
  discrete <- c("bernoulli", "bernoulli_logit", "binomial", "binomial_logit", "beta_binomial",
                "hypergeometric", "categorical", "categorical_logit", "ordered_logistic",
                "ordered_probit", "neg_binomial", "neg_binomial_2", "neg_binomial_2_log",
                "poisson", "poisson_log", "multinomial", "discrete_range")
  continuous <- c("normal", "normal_id_glm", "std_normal", "student_t", "cauchy", "double_exponential",
                  "logistic", "gumbel", "skew_normal", "lognormal", "chi_square", "inv_chi_square",
                  "scaled_inv_chi_square", "exponential", "gamma", "inv_gamma", "weibull", "frechet",
                  "rayleigh", "pareto", "pareto_type_2", "beta", "beta_proportion", "von_mises",
                  "uniform", "multi_normal", "multi_normal_cholesky", "multi_normal_prec",
                  "multi_student_t", "dirichlet", "lkj_corr", "lkj_corr_cholesky", "wishart",
                  "inv_wishart", "exp_mod_normal", "skew_double_exponential")
  dist_pat <- paste0("\\b(", paste(c(discrete, continuous), collapse = "|"), ")_log\\s*\\(")
  for (i in grep(dist_pat, txt, perl = TRUE)) {
    line <- txt[i]
    ms <- gregexpr(dist_pat, line, perl = TRUE)[[1]]
    for (j in rev(seq_along(ms))) {
      m <- ms[j]
      if (m == -1) next
      name <- sub("_log\\s*\\($", "", substr(line, m, m + attr(ms, "match.length")[j] - 1L))
      # After `~`, poisson_log() and neg_binomial_2_log() are distributions of
      # their own (a log link), not poisson with the old _log suffix:
      # `y ~ poisson_log(x)` became poisson_lpmf in 10.1111/1365-2435.14436 (#568).
      # In a function call, poisson_log(y, l) was the old name of poisson's density.
      if (paste0(name, "_log") %in% c(discrete, continuous) &&
          grepl("~\\s*$", substr(line, 1L, m - 1L))) next
      open <- m + attr(ms, "match.length")[j] - 1L
      chars <- strsplit(line, "", fixed = TRUE)[[1]]
      depth <- 0L; comma <- NA_integer_
      for (k in seq.int(open, length(chars))) {
        ch <- chars[k]
        if (ch %in% c("(", "[", "{")) depth <- depth + 1L
        else if (ch %in% c(")", "]", "}")) { depth <- depth - 1L; if (depth == 0L) break }
        else if (ch == "," && depth == 1L) { comma <- k; break }
      }
      suffix <- if (name %in% discrete) "_lpmf(" else "_lpdf("
      rest <- substring(line, open + 1L)
      if (!is.na(comma)) rest <- paste0(substr(line, open + 1L, comma - 1L), " |", substring(line, comma + 1L))
      line <- paste0(substr(line, 1L, m - 1L), name, suffix, rest)
    }
    if (!identical(line, txt[i])) { changes <- c(changes, "_log() functions"); txt[i] <- line }
  }
  # name_cdf(y, a), _lcdf, _lccdf, _lpdf, _lpmf: since 2.33 a vertical bar after
  # the first argument, name_cdf(y | a); `logistic_cdf(cutoff, log(g), 1)` stopped
  # stanc in 10.1111/2041-210X.14079 (#568). A function's definition (`real
  # foo_lpdf(real y, ...)`) keeps its commas, and a call with a bar is left as it is.
  bar_pat <- "\\b[A-Za-z_][A-Za-z0-9_]*_(cdf|lcdf|lccdf|lpdf|lpmf|lupdf|lupmf)\\s*\\("
  def_before <- paste0("(\\b(real|int|vector|row_vector|matrix|void|complex|array\\[[^]]*\\]\\s*\\w+)",
                       "(\\[[^]]*\\])?\\s+)$")
  for (i in grep(bar_pat, txt, perl = TRUE)) {
    line <- txt[i]
    ms <- gregexpr(bar_pat, line, perl = TRUE)[[1]]
    for (m in rev(as.integer(ms))) {
      len <- attr(regexpr(bar_pat, substring(line, m), perl = TRUE), "match.length")
      if (grepl(def_before, substr(line, 1L, m - 1L), perl = TRUE)) next
      open <- m + len - 1L
      chars <- strsplit(line, "", fixed = TRUE)[[1]]
      depth <- 0L; at <- NA_integer_
      for (k in seq.int(open, length(chars))) {
        ch <- chars[k]
        if (ch %in% c("(", "[", "{")) depth <- depth + 1L
        else if (ch %in% c(")", "]", "}")) { depth <- depth - 1L; if (depth == 0L) break }
        else if (ch %in% c(",", "|") && depth == 1L) { at <- if (ch == ",") k else NA_integer_; break }
      }
      if (!is.na(at)) line <- paste0(substr(line, 1L, at - 1L), " |", substring(line, at + 1L))
    }
    if (!identical(line, txt[i])) { changes <- c(changes, "a vertical bar in _cdf()/_lpdf() calls"); txt[i] <- line }
  }
  # arrays: `int<lower=0> y[N];` -> `array[N] int<lower=0> y;`, and in function
  # arguments `real[] x` -> `array[] real x`
  types <- paste0("(?:int|real|complex|vector|row_vector|matrix|simplex|unit_vector|ordered|",
                  "positive_ordered|cov_matrix|corr_matrix|cholesky_factor_cov|cholesky_factor_corr)")
  dims <- "((?:[^\\[\\]]|\\[[^\\[\\]]*\\])+)"
  sub_all(paste0("^(\\s*)((?:data\\s+)?", types, "\\s*(?:<[^<>;]*>)?\\s*(?:\\[[^\\[\\]]*\\])?)\\s+",
                 "([A-Za-z_][A-Za-z0-9_]*)\\s*\\[", dims, "\\]"),
          "\\1array[\\4] \\2 \\3", "array declarations")
  sub_all(paste0("\\b((?:data\\s+)?", types, ")\\s*\\[(\\s*(?:,\\s*)*)\\]\\s+([A-Za-z_][A-Za-z0-9_]*)"),
          "array[\\2] \\1 \\3", "array arguments")
  list(txt = txt, changes = unique(changes))
}

# Give every Stan file in the sandbox the newer syntax (.repro_upgrade_stan());
# returns the files changed and how, as modifications rows (NULL when none).
# Stan programs held in R code, as a quoted text over several lines that the code
# writes to a .stan file or passes as model_code: write("data{ ... }",
# "TempCater.stan") in 10.1111/1365-2435.14436 (#568). The lines inside such a text
# get the same update as a .stan file (see .repro_upgrade_stan()); the lines where
# the text opens and closes also hold R code and are left as they are. A text
# counts as a Stan program when it has a model block and a data or parameters
# block. Returns list(txt, changes).
.repro_upgrade_stan_in_r <- function(txt) {
  none <- list(txt = txt, changes = character(0))
  if (!length(txt) || !any(grepl("model\\s*\\{", txt))) return(none)
  # where quoted texts that run over several lines start and end
  spans <- list(); q <- NA_character_; start <- NA_integer_
  for (i in seq_along(txt)) {
    ch <- strsplit(txt[i], "", fixed = TRUE)[[1]]
    k <- 1L
    while (k <= length(ch)) {
      c1 <- ch[k]
      if (is.na(q)) {
        if (c1 == "#") break                                   # an R comment
        if (c1 %in% c("\"", "'")) { q <- c1; start <- i }
      } else if (c1 == "\\") {
        k <- k + 1L                                            # an escaped character
      } else if (c1 == q) {
        if (i > start) spans[[length(spans) + 1]] <- c(start, i)
        q <- NA_character_
      }
      k <- k + 1L
    }
  }
  changes <- character(0)
  for (s in spans) {
    whole <- paste(txt[s[1]:s[2]], collapse = "\n")
    if (!grepl("\\bmodel\\s*\\{", whole, perl = TRUE) ||
        !grepl("\\b(data|parameters)\\s*\\{", whole, perl = TRUE)) next
    inner <- if (s[2] - s[1] >= 2) (s[1] + 1L):(s[2] - 1L) else integer(0)
    if (!length(inner)) next
    up <- .repro_upgrade_stan(txt[inner])
    if (length(up$changes)) { txt[inner] <- up$txt; changes <- c(changes, up$changes) }
  }
  list(txt = txt, changes = unique(changes))
}

.repro_upgrade_stan_files <- function(root) {
  files <- list.files(root, pattern = "\\.stan$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  rows <- lapply(files, function(f) {
    txt <- tryCatch(.utf8_lines(readLines(f, warn = FALSE)), error = function(e) NULL)
    if (is.null(txt)) return(NULL)
    up <- .repro_upgrade_stan(txt)
    if (!length(up$changes)) return(NULL)
    writeLines(up$txt, f)
    data.frame(file_name = sub(paste0("^", .regex_escape(normalizePath(root, "/", mustWork = FALSE)), "/"), "",
                               normalizePath(f, "/", mustWork = FALSE)),
               change_type = "stan_syntax",
               detail = paste("Stan from before 2.33:", paste(up$changes, collapse = ", ")))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) NULL else dplyr::bind_rows(rows)
}

# Which `family = "..."` / `base_family = "..."` arguments name a font, not a
# model's family. `base_family` is always a font. A model family is a lowercase
# name (binomial, nbinom2, zero_inflated_poisson) or a function in stats (Gamma);
# a font has capitals or spaces (Times New Roman, Arial), or is one of R's
# generic fonts (serif, mono). `args` are the matched argument texts.
.repro_is_font_family <- function(args) {
  if (!length(args)) return(logical(0))
  value <- sub("^.*=\\s*['\"]([^'\"]*)['\"]$", "\\1", args, perl = TRUE)
  base <- grepl("^base_family", args)
  generic <- tolower(value) %in% c("serif", "sans", "mono", "symbol", "times", "helvetica",
                                   "arial", "courier", "palatino", "calibri", "verdana", "georgia")
  stats_fn <- vapply(value, function(v) nzchar(v) &&
                       exists(v, envir = asNamespace("stats"), mode = "function", inherits = FALSE),
                     logical(1), USE.NAMES = FALSE)
  model <- !generic & (stats_fn | grepl("^[a-z][a-z0-9_.]*$", value))
  base | !model
}

# A path under the folder of a setwd() the check removes is made relative to the
# working folder, which is what the authors meant: in 10.1111/1365-2656.13449
# setwd("C:\\specify_directory_here") was removed, and jags() then could not open
# "C:\\specify_directory_here\\EGVU_mig_lat_survival_model.jags", a file the script
# writes itself into its working folder (#578, item 3). `folders` are the paths
# the setwd() calls named; only an absolute one counts ("C:/...", "/...", "~/...").
# Case does not count after a drive letter. Returns the lines and the paths
# changed, as "before -> after".
.repro_strip_setwd_folder <- function(txt, folders) {
  none <- list(txt = txt, paths = character(0))
  norm <- function(p) sub("/+$", "", gsub("\\\\+", "/", p))
  folders <- unique(norm(folders[grepl("^([A-Za-z]:[/\\\\]|/|~)", folders)]))
  folders <- folders[nzchar(folders) & !folders %in% c("/", "~")]
  if (!length(txt) || !length(folders)) return(none)
  changed <- character(0)
  pat <- "([\"'])((?:[^\"'\\\\\n]|\\\\.)*)\\1"
  txt <- vapply(txt, function(line) {
    if (!grepl("[\"']", line)) return(line)
    m <- gregexpr(pat, line, perl = TRUE)[[1]]
    if (m[1] == -1) return(line)
    hits <- regmatches(line, list(m))[[1]]
    new <- vapply(hits, function(h) {
      inner <- norm(substr(h, 2, nchar(h) - 1))
      for (f in folders) {
        drive <- grepl("^[A-Za-z]:", f)
        starts <- if (drive) startsWith(tolower(inner), paste0(tolower(f), "/")) else startsWith(inner, paste0(f, "/"))
        if (starts && nchar(inner) > nchar(f) + 1) {
          out <- paste0(substr(h, 1, 1), substring(inner, nchar(f) + 2), substr(h, 1, 1))
          changed <<- c(changed, sprintf("%s -> %s", h, out))
          return(out)
        }
      }
      h
    }, character(1), USE.NAMES = FALSE)
    regmatches(line, list(m)) <- list(new)
    line
  }, character(1), USE.NAMES = FALSE)
  list(txt = txt, paths = changed)
}

# Windows paths in quoted file names, "Data\\MatrixNoct.txt", get "/": on Linux
# the backslash is part of the name, so write.table() made one file named
# "Data\MatrixNoct.txt" beside the script and the scripts reading
# "Data/MatrixNoct.txt" stopped (#568). Only a quoted text that ends in a file
# extension and has no sign of a regular expression is changed, so
# list.files(pattern = "\\.csv$") stays as it is. Returns the lines and the
# paths changed, as they were.
.repro_slash_paths <- function(txt) {
  if (!length(txt)) return(list(txt = txt, paths = character(0)))
  pat <- "([\"'])((?:[^\"'\\\\\n]|\\\\\\\\)*\\\\\\\\(?:[^\"'\\\\\n]|\\\\\\\\)*\\.[A-Za-z0-9]{1,8})\\1"
  changed <- character(0)
  txt <- vapply(txt, function(line) {
    if (!grepl("\\\\\\\\", line)) return(line)
    m <- gregexpr(pat, line, perl = TRUE)[[1]]
    if (m[1] == -1) return(line)
    hits <- regmatches(line, list(m))[[1]]
    inner <- substr(hits, 2, nchar(hits) - 1)
    # a regular expression: an escaped dot, or one of ^ $ * + ? | ( ) [ ] { }
    path_like <- !grepl("\\\\\\\\\\.", inner, perl = TRUE) &
      !grepl("[\\^$*+?|()\\[\\]{}]", inner, perl = TRUE)
    # the replacement of a pattern call, where \\1 is the first group:
    # sub("^key(.*)[.]csv$", "sheet\\1_scored.xlsx", x) gave "sheet/1_scored.xlsx" (#648)
    in_pattern_call <- vapply(m, function(at) grepl(paste0(
      "\\b(sub|gsub|str_replace(_all)?|regmatches|re\\.subn?)\\s*\\("), substr(line, 1L, at - 1L), perl = TRUE),
      logical(1))
    path_like <- path_like & !(in_pattern_call & grepl("\\\\\\\\[0-9]", inner, perl = TRUE))
    if (!any(path_like)) return(line)
    new <- hits
    new[path_like] <- paste0(substr(hits[path_like], 1, 1),
                             gsub("\\\\\\\\", "/", inner[path_like]),
                             substr(hits[path_like], 1, 1))
    changed <<- c(changed, hits[path_like])
    regmatches(line, list(m)) <- list(new)
    line
  }, character(1), USE.NAMES = FALSE)
  list(txt = txt, paths = changed)
}

# The modifications rows for the Windows paths repro_write_scripts() changed, one
# per path, and for the paths it made relative to the working folder because
# they lay under the folder of a removed setwd() (`path_rewrite`, #578, item 3),
# and for the writes it sent to output/ (`write_redirected`, #759); NULL when
# there were none.
.repro_slash_rows <- function(run_tbl) {
  if (is.null(run_tbl) || !nrow(run_tbl)) return(NULL)
  rows_of <- function(col, type, detail) {
    if (!col %in% names(run_tbl)) return(NULL)
    hit <- !is.na(run_tbl[[col]]) & nzchar(run_tbl[[col]])
    dplyr::bind_rows(lapply(which(hit), function(i) {
      p <- strsplit(run_tbl[[col]][i], "; ", fixed = TRUE)[[1]]
      data.frame(file_name = run_tbl$file_name[i], change_type = type, detail = detail(p))
    }))
  }
  out <- dplyr::bind_rows(
    rows_of("setwd_folder_removed", "path_rewrite", \(p) paste(p, "(under the folder of a removed setwd())")),
    rows_of("slashes_fixed", "windows_path", \(p) sprintf("%s -> %s", p, gsub("\\\\\\\\", "/", p))),
    # a write sent to output/ was not listed (#759)
    rows_of("writes_redirected", "write_redirected", identity))
  if (!nrow(out)) NULL else out
}

# The report's part on Windows paths: a sentence and a table; NULL when none.
.repro_slash_report <- function(run_tbl) {
  rows <- .repro_slash_rows(run_tbl)
  if (is.null(rows)) return(NULL)
  rows <- rows[rows$change_type %in% "windows_path", , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  n <- length(unique(rows$file_name))
  c(sprintf(paste0("**%d script%s use%s Windows paths**, with `\\` between folders, which ",
                   "works only on Windows. To run the code we put `/` instead, which works on ",
                   "every system, Windows included."),
            n, plural(n), plural(n, "s", "")),
    scroll_table(data.frame(File = rows$file_name, `Path in the code` = sub(" -> .*", "", rows$detail),
                            check.names = FALSE), maxrows = 10))
}

# The highest of several version strings; NA when none can be read as a version.
.repro_highest_version <- function(versions) {
  versions <- versions[!is.na(versions) & nzchar(versions)]
  valid <- vapply(versions, function(v)
    !is.na(package_version(v, strict = FALSE)), logical(1), USE.NAMES = FALSE)
  versions <- versions[valid]
  if (!length(versions)) return(NA_character_)
  highest <- versions[1]
  for (v in versions[-1]) if (package_version(v) > package_version(highest)) highest <- v
  highest
}

# Whether two version strings are the same version: "1.1-21" and "1.1.21" are.
.repro_same_version <- function(a, b) {
  if (length(a) != 1 || length(b) != 1 || is.na(a) || is.na(b)) return(FALSE)
  isTRUE(tryCatch(package_version(a) == package_version(b), error = function(e) FALSE))
}

# Whether a package is on CRAN now, from the repositories R is set to (else
# cloud.r-project.org); the list is read once per session. FALSE when CRAN
# cannot be read.
.repro_cran_env <- new.env(parent = emptyenv())
.repro_on_cran <- function(pkg) {
  if (is.null(.repro_cran_env$names)) {
    repos <- getOption("repos")
    if (is.null(repos) || !length(repos) || any(repos == "@CRAN@")) repos <- c(CRAN = "https://cloud.r-project.org")
    ap <- tryCatch(suppressWarnings(utils::available.packages(repos = repos)), error = function(e) NULL)
    .repro_cran_env$names <- if (is.null(ap)) character(0) else rownames(ap)
  }
  pkg %in% .repro_cran_env$names
}

# "could not download <ref>: <why>" when a GitHub or URL install failed on the
# download (a dead address, a missing repository), else NULL (#598)
.repro_download_failed_msg <- function(ref, msgs) {
  hit <- grep(paste0("cannot open URL|cannot open the connection|download|status was|Could not resolve host|",
                     "HTTP error|HTTP status|404|403|Failed to connect"), msgs, value = TRUE, ignore.case = TRUE)
  if (!length(hit)) return(NULL)
  paste0("could not download ", ref, ": ", substr(gsub("[[:space:]]+", " ", hit[[1]]), 1, 200))
}

# The R packages metacheck reads a script with: code_read() (readr, stringi and
# curl), code_extract_r() (knitr) and code_extract_py() (jsonlite).
.repro_read_packages <- c("readr", "stringi", "curl", "knitr", "jsonlite")

# For each script that could not be read, why, for its row in the table and the
# report; NA where the read worked (#620). The read's error, and, when one of
# the packages that read scripts cannot be used on this computer, that: the
# script may then be fine and run on another computer.
.repro_read_failed_msg <- function(errors, max_chars = 300) {
  out <- rep(NA_character_, length(errors))
  bad <- !is.na(errors)
  if (!any(bad)) return(out)
  problems <- stats::na.omit(vapply(.repro_read_packages, .pkg_problem, character(1)))
  out[bad] <- vapply(errors[bad], function(e) {
    e <- trimws(gsub("\\s+", " ", e))
    if (nchar(e) > max_chars) e <- paste0(substr(e, 1, max_chars - 1), intToUtf8(8230L))   # an ellipsis
    paste0("metacheck could not read the file: ", e,
           if (length(problems)) paste0(
             ". The cause is probably the computer that ran the check, not the file: ",
             paste(problems, collapse = "; "), ". The script may run on another computer"),
           ".")
  }, character(1), USE.NAMES = FALSE)
  out
}

# The version of a package in the given libraries, NA when it is not in them.
# packageDescription() with lib.loc reads the file, and so is not misled by a
# package already loaded in this R session (see repro_install_deps()).
.repro_installed_version <- function(pkg, lib_paths) {
  v <- suppressWarnings(tryCatch(
    utils::packageDescription(pkg, lib.loc = lib_paths, fields = "Version"),
    error = function(e) NA_character_))
  if (length(v) != 1 || is.na(v)) NA_character_ else as.character(v)
}

# The version of each package on a dated copy of CRAN, from Posit's package
# manager (the copies start in late 2017). NA for a package that was not on CRAN
# at that date. All NA, with attribute `failed` TRUE, when the copy could not be
# read: a date before the first copy, or no network.
.repro_date_versions <- function(pkgs, date) {
  url <- paste0("https://packagemanager.posit.co/cran/", date)
  ap <- tryCatch(suppressWarnings(utils::available.packages(
    repos = url, type = "source", filters = "duplicates")), error = function(e) NULL)
  failed <- is.null(ap) || nrow(ap) == 0
  out <- stats::setNames(rep(NA_character_, length(pkgs)), pkgs)
  if (!failed) out[] <- unname(ap[match(pkgs, rownames(ap)), "Version"])
  attr(out, "failed") <- failed
  out
}

# When each recorded version was published on CRAN, from CRAN's own lists of
# the current tarballs (Meta/current.rds) and the archived ones (Meta/archive.rds).
# `versions` is a named vector, package -> version. A Date vector of the same
# length, NA for a version CRAN never had; all NA when the lists could not be read.
.repro_cran_published <- function(versions) {
  out <- rep(as.Date(NA), length(versions))
  names(out) <- names(versions)
  read <- function(file) tryCatch(suppressWarnings({
    con <- url(paste0("https://cran.r-project.org/src/contrib/Meta/", file), open = "rb")
    on.exit(close(con))
    readRDS(con)
  }), error = function(e) NULL)
  current <- read("current.rds")
  archive <- read("archive.rds")
  if (is.null(current) && is.null(archive)) return(out)
  for (i in seq_along(versions)) {
    pkg <- names(versions)[i]
    tarball <- paste0(pkg, "_", versions[[i]], ".tar.gz")
    when <- c(if (!is.null(current)) current$mtime[match(tarball, rownames(current))],
              if (!is.null(archive[[pkg]])) archive[[pkg]]$mtime[match(paste0(pkg, "/", tarball), rownames(archive[[pkg]]))])
    when <- when[!is.na(when)]
    if (length(when)) out[i] <- as.Date(when[1])
  }
  out
}

# The date of the copy of CRAN that a run with recorded versions installs from
# (#652). The Docker image fixes its repository to a dated copy from before the
# image was built, so `remotes::install_version()` read that copy's lists, found
# none of the versions published after it ("version '2.0.0' is invalid for
# package 'jsonlite'"), and the run got the copy's older version: for one paper
# 13 of 33 recorded versions. Three days after the newest recorded version was
# published, moved forward a day at a time (at most seven) while the copy still
# lacks a recorded version (a version published on 2025-11-14 appears in the
# copy of 2025-11-17), and never later than yesterday. The unrecorded packages
# come from the same copy, so every package is of one time. NA when no
# publication date could be read, or no copy holds the versions: the install
# then runs as before. `versions`: package -> recorded version, NA left out.
.repro_snapshot_date <- function(versions) {
  versions <- versions[!is.na(versions)]
  if (!length(versions)) return(NA_character_)
  published <- .repro_cran_published(versions)
  if (all(is.na(published))) return(NA_character_)
  date <- max(published, na.rm = TRUE) + 3
  latest <- Sys.Date() - 1
  # the versions CRAN has (the others never appear in any copy)
  known <- versions[!is.na(published)]
  for (try in 0:7) {
    if (date > latest) date <- latest
    have <- .repro_date_versions(names(known), format(date))
    if (isTRUE(attr(have, "failed"))) return(NA_character_)
    present <- mapply(function(rec, got) !is.na(got) && .repro_highest_version(c(rec, got)) == got,
                      known, have, USE.NAMES = FALSE)
    if (all(present) || date == latest || try == 7) return(format(date))
    date <- date + 1
  }
  format(date)
}

#' The recorded version of each package the scripts load
#'
#' A repository can record the package versions its analysis used: an
#' `renv.lock` file, a `sessionInfo()` or `session_info()` record, or a date in a
#' `groundhog.library()` or `checkpoint()` call (see
#' [.code_version_pin_check()]). This matches those records to the packages the
#' scripts load, because only those are installed: a listed package no script
#' loads is left out, and a loaded package that is not listed keeps `NA` and is
#' installed at its current version.
#'
#' `renv.lock` comes first, then the `sessionInfo()` and `session_info()` records,
#' then a date, the latest one when there are several. Within one kind of record
#' the highest version wins when files disagree, since a run has one library. A
#' package whose record says it came from GitHub is installed from that commit.
#'
#' `groundhog`, `checkpoint` and `renv` are left out: the scripts' calls to them
#' are rewritten (see [repro_write_scripts()]), since they would install packages
#' themselves, which needs the network that is off during a run.
#'
#' Packages that come with R (`Matrix`, `MASS`, ...) keep R's own version, since
#' they are built for that R version, and are listed in `kept_with_r`.
#'
#' @param deps the frame from [repro_dependencies()]: `package`, `source`, `ref`,
#'   `base`
#' @param version_pin the result of [.code_version_pin_check()]
#' @param use_dates `FALSE` not to look up the versions for a date, which needs
#'   the network; such a package then keeps `NA`
#'
#' @returns `NULL` when nothing records a version of a package the scripts load,
#'   else a list: `deps` (the non-base rows of `deps`, with `version` and
#'   `recorded_from`), `kept_with_r` (data frame `package`, `version`), `dates`
#'   (the date used, or `character(0)`), `date_failed` (`TRUE` when the date's
#'   versions could not be looked up) and `snapshot_date` (the date of the copy
#'   of CRAN every package is installed from, see `.repro_snapshot_date()`; `NA`
#'   when none was found or `use_dates` is `FALSE`)
#' @keywords internal
.repro_recorded_plan <- function(deps, version_pin, use_dates = TRUE) {
  if (is.null(deps) || !nrow(deps) || is.null(version_pin)) return(NULL)
  tools <- c("groundhog", "checkpoint", "renv")
  loaded <- setdiff(deps$package, tools)
  records <- list(version_pin$renv_packages, version_pin$session_packages)

  version <- stats::setNames(rep(NA_character_, length(loaded)), loaded)
  from <- version
  origin <- version
  remote <- version
  for (rec in records) {
    if (is.null(rec) || !nrow(rec)) next
    if (!"remote" %in% names(rec)) rec$remote <- NA_character_
    for (pkg in intersect(loaded[is.na(version)], rec$package)) {
      rows <- rec[rec$package == pkg, , drop = FALSE]
      v <- .repro_highest_version(rows$version)
      if (is.na(v)) next
      row <- rows[match(v, rows$version), , drop = FALSE]
      version[[pkg]] <- v
      from[[pkg]] <- row$file_name
      origin[[pkg]] <- row$source
      remote[[pkg]] <- row$remote
    }
  }

  dates <- sort(unique(version_pin$pin_dates$date %||% character(0)), decreasing = TRUE)
  date_failed <- FALSE
  if (length(dates) > 0 && isTRUE(use_dates)) {
    open <- names(version)[is.na(version) & !loaded %in% deps$package[deps$base]]
    if (length(open) > 0) {
      dv <- .repro_date_versions(open, dates[1])
      date_failed <- isTRUE(attr(dv, "failed"))
      if (date_failed)
        warning("reproducibility_check(): the package versions for the date ", dates[1],
                " could not be looked up, because copies of CRAN start in late 2017 or ",
                "the network could not be reached. Those packages are not installed at ",
                "recorded versions.", call. = FALSE)
      got <- open[!is.na(dv)]
      version[got] <- dv[got]
      from[got] <- paste("date", dates[1])
    }
  }
  if (all(is.na(version))) return(NULL)

  is_base <- deps$package %in% deps$package[deps$base]
  rec_base <- deps$package[is_base & deps$package %in% names(version)[!is.na(version)]]
  out <- deps[!deps$base & !deps$package %in% tools, , drop = FALSE]
  if (!any(!is.na(version[out$package]))) return(NULL)
  out$version <- unname(version[out$package])
  out$recorded_from <- unname(from[out$package])

  # Where the record says the package came from decides how it is installed,
  # unless the code itself names a GitHub or URL source.
  rec_src <- unname(origin[out$package])
  rec_remote <- unname(remote[out$package])
  is_gh <- !is.na(rec_src) & rec_src == "GitHub" & !is.na(rec_remote)
  out$source[is_gh] <- "github"
  out$ref[is_gh] <- rec_remote[is_gh]
  is_bioc <- !is.na(rec_src) & rec_src == "Bioconductor" & out$source == "cran"
  out$source[is_bioc] <- "bioc"

  # the copy of CRAN every package is installed from (#652; needs the network)
  snapshot_date <- if (isTRUE(use_dates)) .repro_snapshot_date(version[out$package[out$source == "cran"]]) else NA_character_
  list(deps = out,
       kept_with_r = data.frame(package = rec_base, version = unname(version[rec_base])),
       dates = if (length(dates) > 0) dates[1] else character(0),
       date_failed = date_failed,
       snapshot_date = snapshot_date)
}

# Which files or dates record the versions, as words for the warning and report.
.repro_recorded_sources <- function(version_pin) {
  dates <- version_pin$pin_dates$date %||% character(0)
  has_session <- nrow(version_pin$session_packages %||% data.frame()) > 0
  has_renv <- nrow(version_pin$renv_packages %||% data.frame()) > 0
  paste(c(if (has_renv) "an `renv.lock` file",
          if (has_session) "a `sessionInfo()` record",
          if (length(dates) > 0) sprintf("the date %s in a `groundhog` or `checkpoint` call",
                                         max(dates))),
        collapse = " and ")
}

# What installing recorded versions does not do, as sentences: the limitation
# stated in both the warning before a run and the report after it.
# The recorded R version a run used, or NA when it kept its own: only a
# Docker run with docker_use_declared_version = TRUE uses it, in the image
# rocker/r-ver:<version> (.repro_docker_image_for(), which takes "latest" for
# a version it cannot use as a tag).
.repro_recorded_r_used <- function(version_pin, sandbox, use_declared = FALSE) {
  declared <- version_pin$r_versions %||% character(0)
  if (!identical(sandbox, "docker") || !isTRUE(use_declared) || !length(declared)) return(NA_character_)
  tag <- sub("^rocker/r-ver:", "", .repro_docker_image_for(declared, use_declared_version = TRUE))
  if (identical(tag, "latest")) NA_character_ else tag
}

.repro_recorded_limits <- function(recorded, version_pin, sandbox, use_declared = FALSE) {
  declared <- version_pin$r_versions %||% character(0)
  r_kept <- is.na(.repro_recorded_r_used(version_pin, sandbox, use_declared))
  bioc <- recorded$deps$package[recorded$deps$source == "bioc" & !is.na(recorded$deps$version)]
  kept <- recorded$kept_with_r$package
  c(if (r_kept) sprintf(
      paste0("The R version is not changed: this run uses %s%s, so an old package may ",
             "not install, or may give other results than it gave the authors."),
      if (sandbox == "docker") "the R version of the Docker image"
      else paste("R", as.character(getRversion())),
      if (length(declared) > 0) sprintf(", while the repository records R %s", declared[1]) else ""),
    "Packages that the installed packages depend on are not at their recorded versions, which can also change results.",
    if (length(kept) > 0) sprintf("Packages that come with R keep R's own version: %s.",
                                  paste(kept, collapse = ", ")),
    if (length(bioc) > 0) sprintf(
      "Bioconductor versions follow the R version, so these get their current version: %s.",
      paste(bioc, collapse = ", ")))
}

# The warning before a run that installs recorded versions.
.repro_recorded_warning <- function(recorded, version_pin, sandbox, use_declared = FALSE) {
  n <- nrow(recorded$deps)
  n_listed <- sum(!is.na(recorded$deps$version))
  paste(c(
    sprintf(paste0("reproducibility_check(): the repository records package versions in ",
                   "%s, so %d of the %d package%s the scripts load will be installed at ",
                   "those versions. This can take a long time, because old versions are built from source."),
            .repro_recorded_sources(version_pin), n_listed, n, plural(n)),
    if (n_listed < n) sprintf("%d loaded package%s not listed and get%s the current version.",
                              n - n_listed, plural(n - n_listed, " is", "s are"),
                              plural(n - n_listed, "s", "")),
    .repro_recorded_limits(recorded, version_pin, sandbox, use_declared)), collapse = " ")
}

# The packages of a run with recorded versions, by what happened to them: TRUE
# per package in `exact` (at the recorded version), `replaced` (installed at
# another version) and `failed` (not installed), for the recorded packages.
.repro_recorded_counts <- function(recorded, install_results) {
  listed <- recorded$deps[!is.na(recorded$deps$version), , drop = FALSE]
  ir <- install_results[match(listed$package, install_results$package), , drop = FALSE]
  installed <- !is.na(ir$installed) & ir$installed
  same <- mapply(.repro_same_version, as.character(ir$version_installed %||% rep(NA, nrow(ir))),
                 listed$version, USE.NAMES = FALSE)
  same <- as.logical(same)
  list(listed = listed, results = ir, exact = installed & same,
       replaced = installed & !same, failed = !installed)
}

# One sentence for the summary and the checklist. NULL without recorded
# versions. It said "but did not change the R version" also when a Docker run
# with docker_use_declared_version = TRUE used the recorded R version (#649).
.repro_recorded_summary <- function(recorded, install_results, version_pin = NULL,
                                    sandbox = "none", use_declared = FALSE) {
  if (is.null(recorded) || is.null(install_results) || !nrow(install_results)) return(NULL)
  counts <- .repro_recorded_counts(recorded, install_results)
  n <- nrow(counts$listed)
  r_used <- .repro_recorded_r_used(version_pin, sandbox, use_declared)
  if (is.na(r_used)) {
    return(sprintf(paste0("We installed %d of the %d package%s the scripts load and the repository ",
                          "lists at the recorded version, but did not change the R version, so ",
                          "this is not an exact copy of the authors' setup."),
                   sum(counts$exact), n, plural(n)))
  }
  sprintf(paste0("We installed %d of the %d package%s the scripts load and the repository ",
                 "lists at the recorded version, and used the recorded R version (%s)%s."),
          sum(counts$exact), n, plural(n), r_used,
          if (sum(counts$exact) < n) ", so this is not an exact copy of the authors' setup" else "")
}

# The section of the report on the recorded versions a run used. NULL without them.
.repro_recorded_report <- function(recorded, install_results, version_pin, sandbox,
                                   use_declared = FALSE) {
  if (is.null(recorded) || is.null(install_results) || !nrow(install_results)) return(NULL)
  counts <- .repro_recorded_counts(recorded, install_results)
  n <- nrow(counts$listed)
  not_listed <- recorded$deps$package[is.na(recorded$deps$version)]
  odd <- !counts$exact
  ir <- counts$results
  why <- ifelse(nzchar(ir$version_note %||% rep("", nrow(ir))), ir$version_note,
                ifelse(is.na(ir$message), "", ir$message))
  snapshot <- !is.null(recorded$snapshot_date) && !is.na(recorded$snapshot_date)
  tb <- if (any(odd)) data.frame(
    Package = counts$listed$package[odd],
    Recorded = counts$listed$version[odd],
    Installed = ifelse(is.na(ir$version_installed[odd]), "not installed", ir$version_installed[odd]),
    Why = why[odd])
  c("#### Recorded package versions",
    paste(c(
      sprintf(paste0("The repository records package versions in %s. Of the %d package%s the ",
                     "scripts load and the repository lists, %d %s installed at the recorded ",
                     "version, %d got another version, and %d could not be installed."),
              .repro_recorded_sources(version_pin), n, plural(n), sum(counts$exact),
              plural(sum(counts$exact), "was", "were"), sum(counts$replaced), sum(counts$failed)),
      if (any(counts$replaced)) "A script that uses a package with another version is not an exact reproduction.",
      # a dated copy of CRAN gives every package, also the unrecorded ones and
      # the dependencies, the version of that date (#652)
      if (snapshot) sprintf(
        "Every package was installed from CRAN as it was on %s, three days after the newest recorded version was published.",
        recorded$snapshot_date),
      if (length(not_listed) > 0) sprintf(
        "The scripts also load %s, which %s not listed and got the %s.",
        paste(not_listed, collapse = ", "), plural(length(not_listed), "is", "are"),
        if (snapshot) paste("version of", recorded$snapshot_date) else "current version"),
      if (isTRUE(recorded$date_failed)) sprintf(
        "The versions for the date %s could not be looked up.", recorded$dates),
      # the requirements the installed packages did not meet (#652, point 4)
      if (NROW(recorded$requirements$replaced)) with(recorded$requirements$replaced, sprintf(
        "To keep the recorded versions, %s moved to an older version: %s.",
        plural(length(package), "an unlisted package was", sprintf("%d unlisted packages were", length(package))),
        paste(sprintf("%s from %s to %s (it needs %s newer than the recorded %s)", package, from, to, needs, has), collapse = "; "))),
      if (NROW(recorded$requirements$unmet)) with(recorded$requirements$unmet, sprintf(
        "%s not met: %s; a script that loads such a package fails.",
        plural(length(package), "A requirement was", sprintf("%d requirements were", length(package))),
        paste(sprintf("%s needs %s >= %s, but the recorded %s is %s", package, needs, required, needs, has), collapse = "; "))),
      # two or more recorded versions that do not build on this R: the
      # recorded R version would (#652); not on a shared server, which has no such setting
      if (sum(grepl("^the recorded version (does not build|could not be installed)", why[odd])) >= 2 &&
          sandbox == "docker" && !isTRUE(use_declared) && !isTRUE(getOption("metacheck.keys.shared")))
        "Several recorded versions do not build on this R version; `docker_use_declared_version = TRUE` runs the R version the repository records, on which they built.",
      .repro_recorded_limits(recorded, version_pin, sandbox, use_declared)), collapse = " "),
    if (!is.null(tb)) scroll_table(tb, maxrows = 15))
}

# How many packages the scripts load have a recorded version, without looking
# up the versions for a date, which needs the network.
.repro_recorded_n <- function(deps, version_pin) {
  if (is.null(deps) || !nrow(deps)) return(0L)
  recorded <- .repro_recorded_plan(deps, version_pin, use_dates = FALSE)
  dates <- version_pin$pin_dates$date %||% character(0)
  if (length(dates) > 0) sum(!deps$base & !deps$package %in% c("groundhog", "checkpoint", "renv"))
  else if (!is.null(recorded)) sum(!is.na(recorded$deps$version)) else 0L
}

# The recommendation after a run in which scripts failed, when the repository
# records versions that the run did not use. NULL otherwise. A shared server
# (see api_keys_use()) does not offer the setting, so there it says so.
.repro_recorded_advice <- function(deps, version_pin, run_results) {
  failed <- c("errored", "timed_out", "dependency_unavailable")
  if (is.null(run_results) || !any(run_results$outcome %in% failed)) return(NULL)
  if (.repro_recorded_n(deps, version_pin) == 0) return(NULL)
  paste(c(
    "Metacheck detected version information that can be used to install specific versions of software for the reproducibility run.",
    "We recommend retrying the reproducibility check with `recorded_versions = TRUE`.",
    "This will install the required R packages, if still available.",
    if (isTRUE(getOption("metacheck.keys.shared")))
      "As this takes a long time, this setting is not implemented on this shared server."),
    collapse = " ")
}

# What a run with execute = TRUE would install, for the report of a run without.
.repro_recorded_preview <- function(deps, version_pin) {
  n <- .repro_recorded_n(deps, version_pin)
  if (n == 0) return(NULL)
  sprintf(paste0("The repository records package versions in %s. A run with `execute = TRUE` ",
                 "would install %d package%s the scripts load at those versions, which can ",
                 "take a long time. It would not change the R version."),
          .repro_recorded_sources(version_pin), n, plural(n))
}

#' Install a paper's declared dependencies into a throwaway library
#'
#' Installs each non-base dependency into `lib_dir` (a temp library, never the
#' user's), so a run does not mutate the user's installed packages. CRAN packages
#' come from `install.packages()`; Bioconductor packages (`source == "bioc"`,
#' see [repro_dependencies()]/`.repro_bioc_packages()`) from
#' `BiocManager::install()`, installing `BiocManager` itself first if absent;
#' GitHub/URL sources from the ref the code named
#' (`remotes::install_github()` / `install.packages(url)`), honouring a pinned
#' `@ref` when present. Every install's outcome is recorded; installing runs
#' package build/configure scripts, so this is part of the gated execute phase.
#'
#' A row with a `version` is installed at that version with
#' `remotes::install_version()`, unless the libraries already hold it; packages
#' it depends on that are not there yet get their current version. When that
#' version cannot be installed, the current version is installed instead and
#' `version_note` says why. Such a row always goes into the throwaway `lib_dir`,
#' so an old version can never replace one in your own library. A Bioconductor
#' package always gets its current version, since Bioconductor versions follow
#' the R version.
#'
#' @param install_deps the module's `install_deps` frame (`package`, `source`,
#'   `ref`, and optionally `version`, from [.repro_recorded_plan()]), base
#'   packages already excluded
#' @param lib_dir the throwaway library path (created if absent); ignored for
#'   CRAN-source packages when `cran_to_main_lib = TRUE` (see below)
#' @param deadline the time ([Sys.time()] plus the time for installing) after
#'   which no further package is started; `NULL` (the default) sets no limit
#' @param snapshot_date the date of the copy of CRAN at Posit's package manager
#'   that every package is installed from, as `.repro_snapshot_date()` gives it;
#'   a recorded version the copy has is installed with `install.packages()`.
#'   `NULL` (the default) or `NA` keeps the repositories as they are
#' @param cran_to_main_lib if `TRUE`, CRAN-source packages are installed into
#'   your DEFAULT library (no `lib` argument — same as calling
#'   `install.packages(pkg)` yourself) instead of the throwaway `lib_dir`, and so
#'   PERSIST after the run rather than being deleted with the sandbox. This
#'   trades a one-time, permanent change to your R library for install work that
#'   is shared across every later call needing the same package (useful when
#'   `reproducibility_check()` runs across many papers in one session/script: a
#'   CRAN package installed for an early paper is already present, and skipped
#'   as already-installed, for every later one). GitHub/URL sources are
#'   deliberately excluded from this and always go into the throwaway `lib_dir`
#'   regardless of this argument — those are arbitrary, unreviewed code you
#'   likely do not want permanently in your main library. Default `FALSE`
#'   (everything throwaway, the original behaviour).
#'
#' A CRAN-source package that `install.packages()` cannot find is not
#' necessarily a broken dependency: CRAN removes (archives) packages that stop
#' passing its checks, but every version ever published stays available as a
#' source tarball under the CRAN Archive
#' (`https://cran.r-project.org/src/contrib/Archive/<pkg>/`). When the live-CRAN
#' install fails, this retries once from the Archive's most recent version
#' before giving up — a package the paper's authors could install at the time
#' (and that later dropped off live CRAN) still installs, instead of the run
#' recording an "errored" script for a cause that has nothing to do with the
#' paper's code. The retry is recorded in `via_archive` so the report can say
#' the run used a stale-but-real version rather than the one the authors had.
#'
#' @returns a data frame with `package`, `source`, `installed` (logical),
#'   `message` (error text on failure, else ""), `via_archive` (logical,
#'   TRUE when installed from the CRAN Archive after a live-CRAN failure),
#'   `category` (see [.repro_classify_install_message()]; `NA` for a
#'   successful install), `version_recorded` (the version asked for, or `NA`),
#'   `version_installed` (the version now in the libraries, or `NA`) and
#'   `version_note` (why the recorded version was not installed, else "").
#' @export
#' @examples
#' \dontrun{
#' # installs packages into a throwaway library
#' deps <- repro_dependencies("library(pwr)")
#' repro_install_deps(deps, file.path(tempdir(), "lib"))
#' }
repro_install_deps <- function(install_deps, lib_dir, cran_to_main_lib = FALSE,
                               deadline = NULL, snapshot_date = NULL) {
  # every package from the copy of CRAN of one date (#652; see .repro_snapshot_date())
  if (!is.null(snapshot_date) && !is.na(snapshot_date)) {
    old_repos <- options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/", snapshot_date)))
    on.exit(options(old_repos), add = TRUE)
  }
  repo_versions <- if (!is.null(snapshot_date) && !is.na(snapshot_date))
    tryCatch(utils::available.packages()[, "Version"], error = function(e) character(0)) else character(0)
  empty <- data.frame(package = character(0), source = character(0),
                      installed = logical(0), message = character(0),
                      via_archive = logical(0), category = character(0),
                      version_recorded = character(0),
                      version_installed = character(0),
                      version_note = character(0))
  if (is.null(install_deps) || nrow(install_deps) == 0) return(empty)
  versions <- install_deps$version %||% rep(NA_character_, nrow(install_deps))
  dir.create(lib_dir, recursive = TRUE, showWarnings = FALSE)
  old_lib <- .libPaths(); on.exit(.libPaths(old_lib), add = TRUE)
  .libPaths(c(lib_dir, old_lib))

  # A non-interactive session (Rscript, a Quarto render, a CI job) has repos set
  # to the unresolved placeholder "@CRAN@". Interactively R would prompt for a
  # mirror; here install.packages() just fails with "trying to use CRAN without
  # setting a mirror", so EVERY not-yet-installed dependency fails and the
  # paper's scripts then error on library() — which reads as the paper being
  # irreproducible when the real cause is this session's configuration. Set a
  # mirror for the duration of the installs when none is configured.
  repos <- getOption("repos")
  if (is.null(repos) || !length(repos) ||
      any(!nzchar(repos)) || any(repos == "@CRAN@")) {
    old_repos <- getOption("repos")
    on.exit(options(repos = old_repos), add = TRUE)
    options(repos = c(CRAN = "https://cloud.r-project.org"))
    message("[repro]     no CRAN mirror configured; using cloud.r-project.org ",
            "for this install.")
  }

  gh_avail <- requireNamespace("remotes", quietly = TRUE)

  bar <- pb(NA, "(:spin) :what")
  on.exit(bar$terminate(), add = TRUE)
  started <- Sys.time()

  rows <- lapply(seq_len(nrow(install_deps)), function(i) {
    pkg <- install_deps$package[i]
    src <- install_deps$source[i]
    ref <- install_deps$ref[i]
    version <- versions[i]
    bar$tick(1, list(what = .repro_install_what(i, nrow(install_deps), pkg, version, started)))
    # The time for installing has run out: a package that is left out may still
    # be found in another library when the scripts run.
    if (.repro_time_left(deadline) <= 0)
      return(data.frame(package = pkg, source = src, installed = FALSE,
                        message = "not started: the time for installing had run out",
                        via_archive = FALSE, category = "other",
                        version_recorded = version,
                        version_installed = .repro_installed_version(pkg, c(lib_dir, old_lib)),
                        version_note = ""))
    # The recorded version is already there, so there is nothing to do.
    have <- .repro_installed_version(pkg, c(lib_dir, old_lib))
    if (.repro_same_version(have, version)) {
      message("[repro]     '", pkg, "' ", version, " is already installed; skipping.")
      return(data.frame(package = pkg, source = src, installed = TRUE, message = "",
                        via_archive = FALSE, category = NA_character_,
                        version_recorded = version, version_installed = have,
                        version_note = ""))
    }
    # A CRAN package already installed in one of the REAL (pre-throwaway)
    # library paths needs no work — this is what makes cran_to_main_lib's reuse
    # across papers actually pay off, instead of every call re-installing it.
    # Checked against `old_lib` specifically (not requireNamespace()'s default
    # search), because requireNamespace() also returns TRUE for a namespace
    # that is merely already LOADED in this R session — which happens after
    # this function once installed a package into the throwaway `lib_dir` and
    # loaded it from there. That throwaway directory is deleted at the end of
    # the run, so a later call in the same session would report "already
    # installed" for a package that no longer exists anywhere on disk, and a
    # freshly spawned callr subprocess (which starts with none of this
    # session's loaded namespaces) would then fail to find it at all.
    cran_main <- identical(src, "cran") && isTRUE(cran_to_main_lib) && is.na(version)
    if (cran_main && length(find.package(pkg, lib.loc = old_lib, quiet = TRUE)) > 0) {
      message("[repro]     '", pkg, "' already installed (main library); skipping.")
      # the same columns as every other row, with category NA (U135)
      return(data.frame(package = pkg, source = src, installed = TRUE, message = "",
                        via_archive = FALSE, category = NA_character_,
                        version_recorded = version, version_installed = have,
                        version_note = ""))
    }
    # DEBUG (TEMPORARY — remove before release): quiet = FALSE so compilation
    # progress is visible; a slow install then reads as work, not a hang.
    message("[repro]     installing '", pkg, "'",
            if (!is.na(version)) paste0(" ", version), " (source: ", src,
            if (cran_main) ", into main library" else ", into throwaway library",
            ") ...")
    install_lib <- if (cran_main) old_lib[1] else lib_dir
    install_warnings <- character(0)
    version_note <- ""
    version_done <- FALSE
    if (!is.na(version) && identical(src, "bioc")) {
      version_note <- "Bioconductor versions follow the R version, so the current version was installed"
    } else if (!is.na(version) && identical(src, "cran")) {
      # the repository's own version when it is the recorded one (#652)
      if (pkg %in% names(repo_versions) && .repro_same_version(repo_versions[[pkg]], version)) {
        try(utils::install.packages(pkg, lib = lib_dir, quiet = FALSE), silent = TRUE)
        version_done <- .repro_same_version(.repro_installed_version(pkg, lib_dir), version)
      }
      if (!version_done && gh_avail) {
        # a build that failed only warns, and install_version() returns (#652)
        vwarns <- character(0)
        version_done <- tryCatch({
          # force: without it a package already in lib_dir, put there as a
          # dependency of an earlier package, can be left at that version
          withCallingHandlers(
            remotes::install_version(pkg, version = version, lib = lib_dir, upgrade = "never",
                                     dependencies = NA, force = TRUE, quiet = FALSE),
            warning = function(w) vwarns <<- c(vwarns, conditionMessage(w)))
          .repro_same_version(.repro_installed_version(pkg, lib_dir), version)
        }, error = function(e) {
          version_note <<- conditionMessage(e)
          FALSE
        })
        if (!version_done && !nzchar(version_note))
          version_note <- paste0(if (any(grepl("non-zero exit status", vwarns))) "the recorded version does not build on R "
                                 else "the recorded version could not be installed on R ", getRversion())
      } else if (!version_done) {
        version_note <- "the 'remotes' package is needed to install a recorded version"
      }
      if (!version_done)
        message("[repro]     '", pkg, "' ", version, " could not be installed (",
                version_note, "); installing the current version.")
    }
    res <- tryCatch({
      # Warnings are recorded (not silenced) for the load check below: see
      # .repro_not_loadable_msg().
      withCallingHandlers({
      if (version_done) {
        # installed above
      } else if (identical(src, "github")) {
        if (!gh_avail) stop("the 'remotes' package is needed to install GitHub sources")
        remotes::install_github(ref, lib = lib_dir, upgrade = "never",
                                quiet = FALSE)
      } else if (identical(src, "url")) {
        utils::install.packages(ref, lib = lib_dir, repos = NULL, quiet = FALSE)
      } else if (identical(src, "bioc")) {
        # BiocManager is deliberately NOT a hard dependency of this package
        # (see .repro_bioc_packages()'s own comment) -- installed here, into
        # the SAME throwaway lib_dir, only when an actual Bioconductor install
        # is needed. install.packages() (not remotes) is enough for this,
        # since BiocManager itself is an ordinary CRAN package.
        if (!requireNamespace("BiocManager", quietly = TRUE))
          utils::install.packages("BiocManager", lib = lib_dir, quiet = FALSE)
        BiocManager::install(pkg, lib = lib_dir, update = FALSE, ask = FALSE)
      } else {
        # Explicit lib=: .libPaths()[1] is `lib_dir` (the throwaway) at this
        # point, not R's real user library, so an unqualified install.packages()
        # call here would silently install into the throwaway and vanish at
        # the end of the run — the bug this whole block works around above.
        # old_lib[1] is the real library this session would install to
        # normally (captured before the throwaway push).
        utils::install.packages(pkg, lib = install_lib, quiet = FALSE)
      }
      }, warning = function(w)
        install_warnings <<- c(install_warnings, conditionMessage(w)))
      # Confirm it can actually be loaded (main library needs no lib.loc; the
      # throwaway paths were already prepended to .libPaths() above). Being where
      # it was installed is checked as well: the load check also passes for a copy
      # in the main library or a namespace already loaded, and a failed
      # install_github() does not stop. A package that is gone from CRAN may
      # still be in the main library, and the scripts can use it there.
      in_main <- identical(src, "cran") && is.na(version) &&
        !is.na(.repro_installed_version(pkg, old_lib))
      if ((!file.exists(file.path(install_lib, pkg, "DESCRIPTION")) && !in_main) ||
          (!requireNamespace(pkg, quietly = TRUE, lib.loc = lib_dir) &&
           !requireNamespace(pkg, quietly = TRUE)))
        stop(.repro_not_loadable_msg(pkg, install_warnings, .repro_load_error(pkg, lib_dir)))
      list(ok = TRUE, msg = "", via_archive = FALSE)
    }, error = function(e) list(ok = FALSE, msg = conditionMessage(e), via_archive = FALSE))

    # An install from GitHub or a web address that failed, for a package that
    # is on CRAN or Bioconductor: installed from there, with a note (#598,
    # embryogrowth: the address no longer answered). A failed download says
    # so, not "the install did not put the package in the library".
    if (!res$ok && src %in% c("github", "url")) {
      first <- .repro_download_failed_msg(ref, c(install_warnings, res$msg)) %||% res$msg
      alt <- if (.repro_on_cran(pkg)) "CRAN" else if (pkg %in% .repro_bioc_packages()) "Bioconductor" else NA_character_
      if (!is.na(alt)) {
        message("[repro]     '", pkg, "' could not be installed from ", ref, "; installing it from ", alt, " ...")
        try(if (alt == "CRAN") utils::install.packages(pkg, lib = lib_dir, quiet = FALSE) else {
          if (!requireNamespace("BiocManager", quietly = TRUE))
            utils::install.packages("BiocManager", lib = lib_dir, quiet = FALSE)
          BiocManager::install(pkg, lib = lib_dir, update = FALSE, ask = FALSE)
        })
        if (file.exists(file.path(lib_dir, pkg, "DESCRIPTION")) &&
            requireNamespace(pkg, quietly = TRUE, lib.loc = lib_dir)) {
          res <- list(ok = TRUE, msg = "", via_archive = FALSE)
          version_note <- paste0("installed from ", alt, ": the install from ", ref, " failed (",
                                 substr(first, 1, 200), ")")
        } else res$msg <- paste0(first, "; installing it from ", alt, " failed too")
      } else res$msg <- first
    }

    # A CRAN-source package that failed is not necessarily broken code: CRAN
    # may simply no longer be SERVING it (removed for a check failure, a
    # dependency going away, ...) while every version it ever published still
    # sits in the Archive. Retry once from there before accepting the failure —
    # this is the one case worth a second attempt, since GitHub/URL failures
    # already point at a specific, user-named source with nothing else to try.
    if (!res$ok && identical(src, "cran")) {
      message("[repro]     '", pkg, "' not available on live CRAN; trying the ",
              "CRAN Archive (last published version) ...")
      res2 <- .repro_cran_archive_install(pkg, install_lib, lib_dir)
      if (res2$ok) {
        message("[repro]     '", pkg, "' installed from the CRAN Archive (",
                res2$version, ").")
        res <- list(ok = TRUE, msg = "", via_archive = TRUE)
      } else {
        message("[repro]     '", pkg, "' could not be installed from the ",
                "CRAN Archive either: ", res2$msg)
        res$msg <- paste0(res$msg, " (CRAN Archive retry also failed: ", res2$msg, ")")
      }
    }
    have <- .repro_installed_version(pkg, c(lib_dir, old_lib))
    if (res$ok && !is.na(version) && !.repro_same_version(have, version) && !nzchar(version_note))
      version_note <- "the source gave another version than the recorded one"
    data.frame(package = pkg, source = src, installed = res$ok, message = res$msg,
              via_archive = isTRUE(res$via_archive),
              category = if (isTRUE(res$ok)) NA_character_
                        else .repro_classify_install_message(res$msg),
              version_recorded = version,
              version_installed = have,
              version_note = version_note)
  })
  dplyr::bind_rows(rows)
}

# Lines for a script that runs without this package, to set where packages come
# from. The rocker/r-ver images of R before 4.0 name MRAN, which closed in 2023,
# so nothing could be installed there ("package 'x' is not available"). Posit
# keeps the same dated copies of CRAN. With `snapshot_date` (see
# .repro_snapshot_date()), the copy of that date is the repository: on Ubuntu
# the one with ready-built packages for the release named in /etc/os-release,
# which Posit serves only to R's own user agent (#652).
.repro_repos_lines <- function(snapshot_date = NULL) {
  if (!is.null(snapshot_date) && !is.na(snapshot_date)) return(c(
    'os <- suppressWarnings(tryCatch(readLines("/etc/os-release"), error = function(e) character(0)))',
    'codename <- sub("^VERSION_CODENAME=", "", grep("^VERSION_CODENAME=", os, value = TRUE))',
    paste0('snapshot <- "', snapshot_date, '"'),
    'if (length(codename) == 1 && grepl("^[a-z]+$", codename) && any(grepl("^ID=ubuntu", os))) {',
    '  options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/", snapshot)),',
    '          HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),',
    '            paste(getRversion(), R.version[["platform"]], R.version[["arch"]], R.version[["os"]])))',
    '} else {',
    '  options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/", snapshot)))',
    '}'))
  c('repos <- getOption("repos")',
    'if (is.null(repos) || !length(repos) || any(!nzchar(repos)) || any(repos == "@CRAN@")) {',
    '  options(repos = c(CRAN = "https://cloud.r-project.org"))',
    '} else if (any(grepl("mran.microsoft.com", repos, fixed = TRUE))) {',
    '  options(repos = c(CRAN = sub("^.*/snapshot/", "https://packagemanager.posit.co/cran/", repos[1])))',
    '}')
}

# The order to install in: first the packages at their current version, then
# the recorded versions. Next to old versions, a current package can fail its
# own load test during the install: ggtree did, in a real repository. A conflict
# that is left then shows in the load check, which can repair it.
.repro_install_order <- function(deps) {
  current <- is.na(deps$version) | deps$source == "bioc"
  deps[order(!current), , drop = FALSE]
}

# The requirements the installed packages do not meet: a package whose
# Depends, Imports or LinkingTo asks for another at ">= v" while the library
# holds an older version of it ("namespace 'xfun' 0.52 is already loaded, but
# >= 0.54 is required" at run time; #652, point 4). Base R only, from R 3.6, as
# the load check script (which runs without this package) carries a copy of it.
# NULL when every requirement holds. Columns: package, needs, required, has.
.repro_unmet_requirements <- function(lib_paths) {
  # the DESCRIPTION files themselves, the first library's copy of a package
  # first, as installed.packages() refuses a package without its Meta folder
  files <- unlist(lapply(lib_paths, function(l) file.path(list.dirs(l, recursive = FALSE), "DESCRIPTION")))
  files <- files[file.exists(files)]
  fields <- c("Package", "Version", "Depends", "Imports", "LinkingTo")
  db <- do.call(rbind, lapply(files, function(f) {
    d <- tryCatch(read.dcf(f, fields = fields), error = function(e) NULL)
    if (is.null(d) || nrow(d) != 1 || is.na(d[1, "Package"]) || is.na(d[1, "Version"])) NULL else d
  }))
  if (is.null(db)) return(NULL)
  db <- db[!duplicated(db[, "Package"]), , drop = FALSE]
  have <- stats::setNames(db[, "Version"], db[, "Package"])
  out <- list()
  for (i in seq_len(nrow(db))) {
    deps <- db[i, c("Depends", "Imports", "LinkingTo")]
    for (d in strsplit(paste(deps[!is.na(deps)], collapse = ","), ",", fixed = TRUE)[[1]]) {
      m <- regmatches(d, regexec("^\\s*([A-Za-z][A-Za-z0-9.]*)\\s*\\(\\s*>=\\s*([0-9][0-9.-]*[0-9])\\s*\\)", d))[[1]]
      if (length(m) < 3 || !m[2] %in% names(have)) next
      older <- tryCatch(package_version(have[[m[2]]]) < package_version(m[3]), error = function(e) FALSE)
      if (isTRUE(older))
        out[[length(out) + 1L]] <- data.frame(package = db[i, "Package"], needs = m[2], required = m[3],
                                              has = have[[m[2]]], stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(NULL)
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' The script that checks whether the installed packages load
#'
#' Only the packages the scripts load are installed at their recorded versions,
#' next to the current versions of everything else. An old version can then keep
#' another package from loading (a current `ggplot2` next to a recorded `scales`
#' stopped with "namespace 'scales' 1.2.1 is being loaded, but >= 1.4.0 is
#' required"), or crash R when a current package uses it (a recorded `magrittr`
#' crashed `library(tidyverse)` on R 4.6.1). Both were found in real repositories.
#'
#' The script loads each package in a new R process, so a crash stops only that
#' process, and a namespace that an earlier package loaded does not hide a fault.
#' When a package does not load, a recorded version is set aside, so the current
#' version is used: the one the error names, or else the first recorded package
#' it depends on (or the package itself) without which it loads. A package that
#' does not load without them either is reported, and nothing is set aside for
#' it. The script runs without this package, in a container or in a new process,
#' and works from R 3.6.
#'
#' @param lib the library the packages were installed in
#' @param pkgs the packages the scripts load
#' @param recorded the packages installed at a recorded version
#' @param results_file where the script saves its results, after every package:
#'   a list of `set_aside` (`package`, `because`, `version_installed`, `note`) and
#'   `not_loading` (`package`, `message`)
#'
#' @returns the lines of the script
#' @keywords internal
.repro_load_check_lines <- function(lib, pkgs, recorded, results_file, snapshot_date = NULL) {
  c(
    paste0("lib <- ", deparse1(lib)),
    paste0("pkgs <- ", deparse1(pkgs)),
    paste0("recorded <- ", deparse1(recorded)),
    paste0("results_file <- ", deparse1(results_file)),
    '.libPaths(c(lib, .libPaths()))',
    .repro_repos_lines(snapshot_date),
    # a folder without a DESCRIPTION file is not a package for R
    'aside <- file.path(lib, ".set_aside")',
    'dir.create(aside, showWarnings = FALSE)',
    'load_file <- tempfile(fileext = ".R")',
    'writeLines(c("args <- commandArgs(TRUE)", ".libPaths(c(args[1], .libPaths()))",',
    '             "for (p in args[-1]) suppressPackageStartupMessages(library(p, character.only = TRUE))"), load_file)',
    # away from the folder of the scripts, which can hold an .Rprofile
    'setwd(tempdir())',
    'quote_arg <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")',
    'try_load <- function(p) {',
    '  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),',
    '                                  quote_arg(c(load_file, lib, p)), stdout = TRUE, stderr = TRUE, timeout = 300))',
    '  status <- attr(out, "status")',
    '  list(ok = is.null(status) || identical(as.integer(status), 0L), msg = paste(out, collapse = "\\n"))',
    '}',
    'in_lib <- function(p) file.exists(file.path(lib, p, "DESCRIPTION"))',
    'can_go <- function() recorded[vapply(recorded, in_lib, logical(1))]',
    # The current version comes from another library, or is installed.
    'other_copy <- function(p) length(find.package(p, lib.loc = setdiff(.libPaths(), lib), quiet = TRUE)) > 0',
    'use_current <- function(p) {',
    '  file.rename(file.path(lib, p), file.path(aside, p))',
    '  if (!other_copy(p)) try(utils::install.packages(p, lib = lib, quiet = TRUE), silent = TRUE)',
    '}',
    'put_back <- function(p) {',
    '  unlink(file.path(lib, p), recursive = TRUE)',
    '  file.rename(file.path(aside, p), file.path(lib, p))',
    '}',
    'depends_on <- function(p) {',
    '  db <- utils::installed.packages(lib.loc = .libPaths(), noCache = TRUE)',
    '  db <- db[!duplicated(db[, "Package"]), , drop = FALSE]',
    '  unique(unlist(tools::package_dependencies(p, db = db, which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE)))',
    '}',
    'named_in <- function(msg) {',
    '  m <- regmatches(msg, regexec("namespace [^A-Za-z]*([A-Za-z][A-Za-z0-9.]*)[^A-Za-z0-9.]+[0-9.-]+ is (?:being|already) loaded, but",',
    '                               msg, perl = TRUE))[[1]]',
    '  if (length(m) > 1) m[2] else NA_character_',
    '}',
    'have_version <- function(p) {',
    '  v <- suppressWarnings(tryCatch(utils::packageDescription(p, lib.loc = .libPaths(), fields = "Version"),',
    '                                 error = function(e) NA_character_))',
    '  if (length(v) != 1 || is.na(v)) NA_character_ else as.character(v)',
    '}',
    'set_aside <- list(); not_loading <- list(); replaced <- list(); unmet_left <- NULL',
    'save_results <- function() saveRDS(list(set_aside = do.call(rbind, set_aside),',
    '                                        not_loading = do.call(rbind, not_loading),',
    '                                        replaced = do.call(rbind, replaced), unmet = unmet_left), results_file)',
    # The requirements the installed packages do not meet (#652, point 4): an
    # unrecorded package that wants a recorded one newer than recorded is moved
    # to the newest older version that accepts it, a step at a time, in at most
    # five rounds; a recorded version is never raised. What is left is reported.
    paste0("unmet_requirements <- ", paste(deparse(.repro_unmet_requirements, width.cutoff = 500L), collapse = "\n")),
    'fix_requirements <- function() {',
    '  for (round in 1:5) {',
    '    unmet <- unmet_requirements(.libPaths())',
    '    todo <- if (is.null(unmet)) NULL else unmet[unmet$needs %in% recorded & !unmet$package %in% recorded, , drop = FALSE]',
    '    if (is.null(todo) || !nrow(todo)) break',
    '    if (!requireNamespace("remotes", quietly = TRUE)) try(utils::install.packages("remotes", lib = lib, quiet = TRUE), silent = TRUE)',
    '    if (!requireNamespace("remotes", quietly = TRUE)) break',
    '    moved <- FALSE',
    '    for (p in unique(todo$package)) {',
    '      before <- have_version(p)',
    '      if (is.na(before)) next',
    '      ok <- tryCatch({',
    '        suppressWarnings(remotes::install_version(p, version = paste0("< ", before), lib = lib,',
    '                                                  upgrade = "never", dependencies = FALSE, quiet = TRUE))',
    '        TRUE }, error = function(e) FALSE)',
    '      after <- have_version(p)',
    '      if (!ok || is.na(after) || identical(after, before)) next',
    '      moved <- TRUE',
    '      row <- todo[match(p, todo$package), , drop = FALSE]',
    '      replaced[[length(replaced) + 1L]] <<- data.frame(package = p, from = before, to = after,',
    '        needs = row$needs, has = row$has, stringsAsFactors = FALSE)',
    '    }',
    '    if (!moved) break',
    '  }',
    '  unmet <- unmet_requirements(.libPaths())',
    '  unmet_left <<- if (is.null(unmet)) NULL else unmet[unmet$needs %in% recorded, , drop = FALSE]',
    '  save_results()',
    '}',
    'note <- function(p, because) {',
    '  why <- if (identical(p, because)) "the recorded version does not load on R " else',
    '    paste0("the recorded version keeps ", because, " from loading on R ")',
    '  set_aside[[length(set_aside) + 1L]] <<- data.frame(package = p, because = because,',
    '    version_installed = have_version(p), note = paste0(why, getRversion(), ", so the current version was used"),',
    '    stringsAsFactors = FALSE)',
    '  save_results()',
    '}',
    'repair <- function(p) {',
    '  r <- try_load(p)',
    '  if (r$ok) return(invisible(TRUE))',
    # the package the error names, as often as it names one
    '  repeat {',
    '    named <- named_in(r$msg)',
    '    if (is.na(named) || !named %in% can_go()) break',
    '    use_current(named); note(named, p)',
    '    r <- try_load(p)',
    '    if (r$ok) return(invisible(TRUE))',
    '  }',
    # An error that names nothing, or a crash: what p depends on first, then p.
    '  tries <- intersect(depends_on(p), can_go())',
    '  tries <- tries[vapply(tries, other_copy, logical(1))]',
    '  if (p %in% can_go()) tries <- c(tries, p)',
    '  for (x in tries) {',
    '    use_current(x)',
    '    if (try_load(p)$ok) { note(x, p); return(invisible(TRUE)) }',
    '    put_back(x)',
    '  }',
    '  if (length(tries) > 1) {',
    '    for (x in tries) use_current(x)',
    '    if (try_load(p)$ok) { for (x in tries) note(x, p); return(invisible(TRUE)) }',
    '    for (x in tries) put_back(x)',
    '  }',
    '  lines <- strsplit(r$msg, "\\n", fixed = TRUE)[[1]]',
    '  not_loading[[length(not_loading) + 1L]] <<- data.frame(package = p,',
    '    message = paste0("the package does not load: ", substr(paste(utils::head(lines[nzchar(lines)], 5), collapse = " "), 1, 400)),',
    '    stringsAsFactors = FALSE)',
    '  save_results()',
    '  invisible(FALSE)',
    '}',
    'try(fix_requirements(), silent = TRUE)',
    'for (p in pkgs) repair(p)',
    # A conflict can also show only when the packages are loaded together.
    'for (i in seq_along(pkgs)) {',
    '  r <- try_load(pkgs[!pkgs %in% vapply(not_loading, function(x) x$package, "")])',
    '  named <- named_in(r$msg)',
    '  if (r$ok || is.na(named) || !named %in% can_go()) break',
    '  use_current(named); note(named, "the other packages")',
    '}',
    'save_results()'
  )
}

#' Replace recorded versions that keep the installed packages from loading
#'
#' Runs the script of [.repro_load_check_lines()] where the scripts will run, and
#' puts its findings in the install results. Does nothing when no package was
#' installed at a recorded version, since then no recorded version can be at fault.
#'
#' @param install_results the result of [repro_install_deps()] or
#'   [repro_install_deps_docker()]
#' @param lib_dir the library the packages were installed in
#' @param image the Docker image, or NULL to run in a new process on this machine
#' @param timeout the time in seconds for the check
#'
#' @returns `install_results`, with `version_installed` and `version_note` updated
#'   for a replaced package, and `installed` FALSE for a package that does not load
#' @keywords internal
.repro_load_check <- function(install_results, lib_dir, image = NULL, timeout = 1800, snapshot_date = NULL) {
  # in Docker the library is a volume (see .repro_docker_lib_mount()), not this folder
  in_lib <- if (!is.null(image) && !isFALSE(getOption("metacheck.docker_lib_volume", TRUE)))
    install_results$installed %in% TRUE else
    file.exists(file.path(lib_dir, install_results$package, "DESCRIPTION"))
  if (!any(in_lib)) return(install_results)
  at_recorded <- in_lib & install_results$installed & !is.na(install_results$version_recorded) &
    mapply(.repro_same_version, as.character(install_results$version_installed),
           install_results$version_recorded, USE.NAMES = FALSE)
  if (!any(at_recorded)) return(install_results)
  message("[repro]   Checking that the installed packages load (", sum(install_results$installed),
          " packages) ...")

  sandbox_dir <- tempfile("repro_load_check_")
  dir.create(sandbox_dir, recursive = TRUE)
  on.exit(unlink(sandbox_dir, recursive = TRUE), add = TRUE)
  in_docker <- !is.null(image)
  lib_path <- normalizePath(lib_dir, winslash = "/", mustWork = FALSE)
  lines <- .repro_load_check_lines(
    if (in_docker) "/rlib" else lib_path,
    install_results$package[install_results$installed],
    install_results$package[at_recorded],
    if (in_docker) "/sandbox/results.rds" else file.path(normalizePath(sandbox_dir, winslash = "/"), "results.rds"),
    snapshot_date = snapshot_date)
  script <- file.path(sandbox_dir, "check.R")
  con <- file(script, open = "wb", encoding = "UTF-8")
  writeLines(lines, con, useBytes = TRUE)
  close(con)

  container_name <- .repro_docker_container_name()
  res <- tryCatch(
    if (in_docker) {
      # as for the install: the network is on, because a replaced package may need installing
      processx::run("docker", c("run", "--rm", "--name", container_name,
                                "--user", .repro_docker_uid(),
                                "--cap-drop", "ALL",
                                "--security-opt", "no-new-privileges",
                                "--pids-limit", "512",
                                .repro_docker_resource_args(),
                                "-v", .repro_docker_bind(sandbox_dir, "/sandbox"),
                                "-v", .repro_docker_lib_mount(lib_dir, "/rlib", image = image),
                                image, "Rscript", "/sandbox/check.R"),
                    error_on_status = FALSE, timeout = timeout)
    } else {
      processx::run(file.path(R.home("bin"), "Rscript"), script,
                    error_on_status = FALSE, timeout = timeout)
    }, error = function(e) NULL)
  if (in_docker && (is.null(res) || isTRUE(res$timeout))) .repro_docker_stop(container_name)
  if (in_docker) .repro_sanitize_sandbox(sandbox_dir)

  found <- tryCatch(readRDS(file.path(sandbox_dir, "results.rds")), error = function(e) NULL)
  if (is.null(found)) {
    warning("reproducibility_check(): the check that the installed packages load did not finish, ",
            "so a recorded version may keep a package from loading.", call. = FALSE)
    return(install_results)
  }
  .repro_load_check_apply(install_results, found)
}

# Puts what the load check found in the install results.
.repro_load_check_apply <- function(install_results, found) {
  gone <- found$set_aside
  for (i in seq_len(NROW(gone))) {
    row <- match(gone$package[i], install_results$package)
    if (is.na(row)) next
    install_results$version_installed[row] <- gone$version_installed[i]
    install_results$version_note[row] <- gone$note[i]
  }
  bad <- found$not_loading
  for (i in seq_len(NROW(bad))) {
    row <- match(bad$package[i], install_results$package)
    if (is.na(row)) next
    install_results$installed[row] <- FALSE
    install_results$message[row] <- bad$message[i]
    install_results$category[row] <- .repro_classify_install_message(bad$message[i])
  }
  # an unrecorded package moved to an older version that accepts a recorded one (#652)
  moved <- found$replaced
  for (i in seq_len(NROW(moved))) {
    row <- match(moved$package[i], install_results$package)
    if (is.na(row)) next
    install_results$version_installed[row] <- moved$to[i]
    install_results$version_note[row] <- sprintf("moved from %s to %s, the newest version that accepts the recorded %s %s",
                                                 moved$from[i], moved$to[i], moved$needs[i], moved$has[i])
  }
  # for the report: also the dependencies, which have no row of their own
  attr(install_results, "requirements") <- list(replaced = found$replaced, unmet = found$unmet)
  install_results
}

# The failure message for a package that could not be loaded after its
# install step. install.packages() does not stop for a package it cannot
# find: it warns "package 'x' is not available for this version of R" and
# returns normally. Without this, the load check that follows reported
# "installed but package 'x' is not loadable" -- claiming an install that
# never happened, in wording .repro_classify_install_message() cannot place,
# so a name that is not a package at all was listed as an uncategorised
# failure (issue #421). The install step's own "not available" warning is the
# real reason, so it is reported instead when there is one. `reason` is what R
# said when loading failed (see .repro_load_error()).
.repro_not_loadable_msg <- function(pkg, warnings, reason = "") {
  unavailable <- grep("is not available", warnings, value = TRUE, fixed = TRUE)
  if (length(unavailable) > 0) return(paste(unique(unavailable), collapse = "; "))
  paste0("installed but package '", pkg, "' is not loadable", if (nzchar(reason)) paste0(": ", reason))
}

# What R says when a package does not load, on one line: often a system library
# that is missing, which "is not loadable" alone does not tell.
.repro_load_error <- function(pkg, lib_dir) {
  msg <- tryCatch({
    loadNamespace(pkg, lib.loc = c(lib_dir, .libPaths()))
    ""
  }, error = function(e) conditionMessage(e))
  substr(gsub("[[:space:]]+", " ", msg), 1, 300)
}

#' Classify why a package installation failed
#'
#' `repro_install_deps()`/`repro_install_deps_docker()` already capture the raw
#' error text for a failed package, but the raw text alone does not say what
#' KIND of failure it was — and the distinction matters for what a reader
#' should do about it: a package genuinely gone from CRAN with no successor is
#' a real, permanent problem (worth reporting as-is), a transient network
#' hiccup is worth an automatic retry rather than treating as conclusive, and a
#' missing compiler toolchain is an environment-setup gap, not a defect in the
#' paper's own code. None of these change whether the install COUNTS as a
#' failure (they still do, and still stay out of the traffic light — see the
#' module's own dependency-unavailable handling), only how informative the
#' report is about the subtype.
#'
#' Matched against the install error message's own text with a fixed set of
#' regexes, most-specific first, so a message that could plausibly match more
#' than one category (rare, but not impossible) is not misassigned to a looser
#' pattern. A message matching none of them is `"other"` — the raw `message`
#' column is always still the authoritative text; this is advisory framing on
#' top of it, not a replacement for reading the message.
#'
#' `install.packages()`'s own standard CRAN-unavailability message —
#' `"package 'x' is not available for this version of R"` — is CRAN's ONE
#' generic wording for two different real causes (the package was removed/
#' archived entirely, or a current version simply never supported this R
#' release) and does not itself say which one applies; confirmed directly
#' against real R output rather than assumed. Splitting those into two
#' categories from the message text alone would be a guess this classifier
#' does not make — both are reported as `"cran_unavailable"`, and the CRAN
#' Archive retry's own `via_archive` result elsewhere already provides the
#' real, non-guessed signal for the archived case ([repro_install_deps()]),
#' since a successful Archive install proves that specific cause rather than
#' inferring it from wording.
#'
#' @param msg the error message text (`repro_install_deps()`'s own `message`
#'   column for one failed row)
#'
#' A package that Docker's second pass found in none of the places it looks
#' (Bioconductor, the CRAN Archive, the list of known places, R-Forge, R-universe) is
#' `"source_unknown"`: the code loads it without saying where it comes from.
#'
#' @returns a single category string: `"source_unknown"`, `"cran_unavailable"`,
#'   `"system_library"` (a library of the operating system the package needs
#'   is missing), `"compile_failure"`, `"network"`,
#'   `"transitive_dependency_missing"`, or `"other"`
#' @keywords internal
.repro_classify_install_message <- function(msg) {
  if (is.null(msg) || is.na(msg) || !nzchar(msg)) return("other")

  # Our own time limit for installing in Docker ran out, which says nothing
  # about the network, so it must not reach the "timed out" pattern below.
  if (grepl("^docker install timed out after", msg)) return("other")

  # Docker's second pass looked everywhere it knows and found the package in
  # none of those places (see .repro_docker_elsewhere_lines()): the code does not
  # say where it comes from (#389). Before "not available", which it also says.
  if (grepl("found nowhere else: ", msg, fixed = TRUE)) return("source_unknown")

  # A source build that failed partway through compiling/configuring — most
  # often a missing system library or compiler toolchain, not an R-level
  # problem at all. Checked before the broader patterns below: a compile
  # failure's own text ("non-zero exit status") never overlaps with them, but
  # checking it first keeps this category's meaning narrow and unambiguous.
  # NOTE: a bare "error: " substring was deliberately tried and dropped here —
  # R wraps almost any condition's own text in "Error: ..." regardless of
  # cause (confirmed: it false-matched a GitHub 404 "not found" message that
  # has nothing to do with compiling), so it is not a usable compile signal on
  # its own; every pattern below is specific to an actual build-tool message.
  # A system library the package needs is not on the computer (#652): the
  # linker or configure says so, or the installed package cannot load its
  # shared object. Before compile_failure, whose text such a message also has.
  if (grepl("cannot open shared object file|error while loading shared libraries|unable to load shared object|Package .?[A-Za-z0-9_+.-]+.? was not found|No package .?[A-Za-z0-9_+.-]+.? found|cannot find -l[A-Za-z0-9_+.-]+|\\.h: No such file or directory|failed to find (the )?[A-Za-z0-9_+.-]+ (library|headers)",
           msg, ignore.case = TRUE, perl = TRUE))
    return("system_library")

  if (grepl("configure(:| failed| error)|non-zero exit status|compilation failed|make(:| error)\\b|\\bgcc\\b|g\\+\\+|gfortran",
           msg, ignore.case = TRUE, perl = TRUE))
    return("compile_failure")

  # Could not even reach the repository/host — a transient condition, worth
  # retrying, not evidence the package is unavailable.
  if (grepl("could not resolve host|couldn.t connect to server|timed? ?out|connection (refused|reset|timed out)|network is unreachable|ssl (connect|certificate) error|could not reach",
           msg, ignore.case = TRUE, perl = TRUE))
    return("network")

  # The package ITSELF is not being installed here — a NAMED dependency of it
  # is what's missing/unavailable ("there is no package called 'x'", "dependency
  # 'x' is not available for package 'y'"). Checked before the generic
  # cran_unavailable pattern below, since "dependency 'x' is not available..."
  # would otherwise also match that broader "is not available" wording and be
  # misclassified as the package's own CRAN availability, not its dependency's.
  if (grepl("there is no package called|depend(s|ency|encies) .*(is|are) not available|unable to (find|locate) (required )?package",
           msg, ignore.case = TRUE, perl = TRUE))
    return("transitive_dependency_missing")

  # CRAN's generic "not available" wording — covers both a fully archived
  # package and one simply incompatible with this R version; see roxygen above
  # for why those are not split further.
  if (grepl("is not available (for|as a package)|package .* is not available|was built (for|under) R version",
           msg, ignore.case = TRUE, perl = TRUE))
    return("cran_unavailable")

  "other"
}

#' Install a package's most recent CRAN Archive version
#'
#' Every package ever published to CRAN keeps its full version history under
#' the CRAN Archive (`https://cran.r-project.org/src/contrib/Archive/<pkg>/`),
#' even after the live repository stops serving it. This lists that directory,
#' takes the most recent version by file modification time (the directory
#' listing carries no other reliable ordering), and installs the source
#' tarball directly — the one fallback worth trying automatically when a
#' CRAN-source dependency is not on live CRAN, since it needs no extra
#' service or paper-specific date, just the package name.
#'
#' @param pkg the package name
#' @param install_lib the library to install into (the real library for
#'   `cran_to_main_lib`, else the throwaway `lib_dir`)
#' @param lib_dir the throwaway library (checked for loadability, same as the
#'   caller's main install path)
#'
#' @returns a list `ok` (logical), `msg` (character, error text on failure),
#'   `version` (the Archive version installed, or NA)
#' @keywords internal
.repro_cran_archive_install <- function(pkg, install_lib, lib_dir) {
  fail <- function(msg) list(ok = FALSE, msg = msg, version = NA_character_)
  archive_url <- paste0("https://cran.r-project.org/src/contrib/Archive/", pkg, "/")
  # The HTTP status is only in readLines()'s warning ("... HTTP status was
  # '404 Not Found'"); its error just says "cannot open the connection".
  # A 404 means the Archive has no folder for this package -- it was never
  # archived, or is not a CRAN package at all -- not that CRAN was
  # unreachable. Reporting it as "could not reach" made
  # .repro_classify_install_message() file every such package as a network
  # problem (issue #421).
  read_warnings <- character(0)
  listing <- withCallingHandlers(
    tryCatch(readLines(archive_url, warn = FALSE), error = function(e) NULL),
    warning = function(w) {
      read_warnings <<- c(read_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  if (is.null(listing)) {
    if (any(grepl("404", read_warnings, fixed = TRUE)))
      return(fail("package not found in the CRAN Archive"))
    return(fail("could not reach the CRAN Archive listing"))
  }

  # The Archive's directory listing is an HTML index: each row names a source
  # tarball "<pkg>_<version>.tar.gz" and its own modification date, which is
  # the only ordering signal available (versions do not always sort
  # lexically, e.g. "1.9" vs "1.10"). Take the row with the LATEST date.
  tarball_pat <- paste0(pkg, "_[0-9][^\"']*\\.tar\\.gz")
  hit_lines <- grep(tarball_pat, listing, value = TRUE)
  if (length(hit_lines) == 0)
    return(fail("package not found in the CRAN Archive"))

  date_pat <- "(\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2})"
  # A line without a date sorts last: given the whole line, as.POSIXct()
  # stopped, and the whole install failed (U135)
  date_txt <- ifelse(grepl(date_pat, hit_lines, perl = TRUE),
                     sub(paste0(".*", date_pat, ".*"), "\\1", hit_lines), NA_character_)
  dates <- as.POSIXct(date_txt, format = "%Y-%m-%d %H:%M", tz = "UTC")
  files <- regmatches(hit_lines, regexpr(tarball_pat, hit_lines))
  ord <- if (all(is.na(dates))) order(files, decreasing = TRUE) else
    order(is.na(dates), -as.numeric(dates))
  latest_file <- files[ord][1]
  version <- sub(paste0("^", pkg, "_(.*)\\.tar\\.gz$"), "\\1", latest_file)
  tarball_url <- paste0(archive_url, latest_file)

  ok <- tryCatch({
    if (requireNamespace("remotes", quietly = TRUE)) {
      # remotes::install_url() resolves the tarball's OWN Imports/Depends from
      # live CRAN before installing it; a plain install.packages(repos = NULL,
      # type = "source") does not (repos = NULL disables all dependency
      # resolution, since it means "this is a direct file, not a repository
      # lookup") — confirmed as a real, general bug, not specific to one
      # package: an archived package with ANY unmet CRAN dependency fails
      # R CMD INSTALL with a non-zero exit status here, which read as "this
      # package cannot be installed on this R version" even though the
      # package itself installs fine once its dependencies are present
      # (confirmed against dynamic 1.1.0's own missing `simstandard` import).
      remotes::install_url(tarball_url, dependencies = NA, lib = install_lib,
                           upgrade = "never", quiet = FALSE)
    } else {
      # No remotes: fall back to the old dependency-blind path rather than
      # failing outright — still works for an archived package with no unmet
      # dependencies of its own.
      utils::install.packages(tarball_url, lib = install_lib,
                              repos = NULL, type = "source", quiet = FALSE)
    }
    if (!requireNamespace(pkg, quietly = TRUE, lib.loc = lib_dir) &&
        !requireNamespace(pkg, quietly = TRUE))
      stop(.repro_not_loadable_msg(pkg, character(0), .repro_load_error(pkg, lib_dir)))
    TRUE
  }, error = function(e) conditionMessage(e))
  if (isTRUE(ok)) list(ok = TRUE, msg = "", version = version)
  else fail(ok)
}

# A script's path in its repository (forward slashes, nothing in front), or its
# file name when it has no path.
.repro_script_path <- function(files) {
  path <- if ("file_path" %in% names(files)) as.character(files$file_path) else
    rep(NA_character_, nrow(files))
  none <- is.na(path) | !nzchar(path)
  path[none] <- files$file_name[none]
  sub("^(\\./|/)+", "", gsub("\\\\", "/", path))
}

# A name of its own for each script of a paper. Every step of the check knows a
# script by file_name, which holds no folder, so scripts that share a name (not
# byte-identical copies, which are removed first) shared one result, and only
# the first ran (#568). A name that occurs once stays as it is, so results stay
# comparable. A repeated name becomes the script's path, which still ends in
# the file name; with the repository in front when the path repeats too (the
# same path in a GitHub and a Zenodo copy), and as a last resort a number.
# `taken` holds names already used by the other language.
.repro_unique_script_names <- function(files, taken = character(0)) {
  out <- files$file_name
  key <- tolower(out)
  repeated <- key %in% c(key[duplicated(key)], tolower(taken))
  if (!any(repeated)) return(out)
  out[repeated] <- .repro_script_path(files)[repeated]
  clashes <- function() {
    k <- tolower(out)
    repeated & k %in% c(k[duplicated(k)], tolower(taken))
  }
  if ("repo_name" %in% names(files)) {
    repo <- as.character(files$repo_name)
    add <- clashes() & !is.na(repo) & nzchar(repo)
    out[add] <- paste0(repo[add], "/", out[add])
  }
  left <- clashes()
  out[left] <- sprintf("%d/%s", which(left), out[left])
  out
}

# The path to tell a script's folder from, for repro_run_order(): its unique
# name when that holds a folder (it may have the repository in front), else its
# path in the repository.
.repro_order_path <- function(files) {
  ifelse(grepl("/", files$file_name, fixed = TRUE), files$file_name, .repro_script_path(files))
}

# Where repro_write_scripts() puts each script (`script_paths`): its own path in
# the repository. Two scripts with one place (the same path in two repositories)
# go by their unique names, and no script is put above the sandbox.
.repro_script_places <- function(files) {
  fname <- files$file_name
  out <- .repro_script_path(files)
  k <- tolower(out)
  clash <- !is.na(k) & k %in% k[!is.na(k) & duplicated(k)]
  out[clash] <- fname[clash]
  gsub("(^|/)\\.\\.(?=/|$)", "\\1_", out, perl = TRUE)
}

# Where code file `idx` of `files` (code_check's table) came from, for the
# report: its link, else its path in the repository, else NA. Never its
# place on the computer that runs the check, which on a server is the
# server's job folder (Lakens/tue_datamanager_check#5, item 2).
.repro_shown_location <- function(files, idx) {
  col <- function(nm) if (nm %in% names(files)) as.character(files[[nm]][idx]) else rep(NA_character_, length(idx))
  url <- col("file_url")
  # the path in the deposit, not where unpacking its archive put the file (#648)
  path <- dplyr::coalesce(col("file_path_deposit"), col("file_path"))
  ifelse(!is.na(url) & grepl("^https?://", url), url,
         ifelse(!is.na(path) & nzchar(path), path, NA_character_))
}

# The time for all of a paper's scripts together: the moment after which no
# script is started (NULL: no limit), and the seconds left until then
# (Lakens/tue_datamanager_check#4, item 6). A clock time (POSIXct) is the
# deadline itself, such as a server's job limit minus the time for the report.
.repro_deadline <- function(total_timeout) {
  if (is.null(total_timeout) || length(total_timeout) != 1 || is.na(total_timeout)) return(NULL)
  if (inherits(total_timeout, "POSIXct")) return(total_timeout)
  if (!is.finite(total_timeout)) return(NULL)
  Sys.time() + total_timeout
}
# The time limit as the report names it, for scripts not started because of it.
.repro_deadline_text <- function(total_timeout) {
  if (inherits(total_timeout, "POSIXct")) return("the time for all scripts together")
  sprintf("the time for all scripts together (%g minutes, `total_timeout`)", total_timeout / 60)
}
# A pass after the first runs scripts it changed (added lines, a new order,
# old defaults, a fetched or placed file). A script of such a pass that the
# time left for all scripts stopped (error_type "deadline", set by the
# runners), or did not start, says nothing about the change: it is
# skipped_time_limit, never the first pass's failure the change was meant to
# fix. A script got the last second of the paper and was reported as timed
# out (#581). In the first pass, such a script stays timed_out: it is slow.
.repro_later_pass <- function(res) {
  if (is.null(res) || !nrow(res)) return(res)
  cut <- res$outcome %in% "timed_out" & res$error_type %in% "deadline"
  if (any(cut)) {
    res$outcome[cut] <- "skipped_time_limit"
    res$error[cut] <- sprintf(
      "stopped after %d s: the time for all scripts together had run out",
      as.integer(ceiling(as.numeric(res$elapsed[cut]))))
  }
  res
}

.repro_time_left <- function(deadline) {
  if (is.null(deadline)) return(Inf)
  as.numeric(difftime(deadline, Sys.time(), units = "secs"))
}
# A length of time as words, for the progress display: "12 sec", "4 min", "1 h 5 min".
.repro_duration <- function(secs) {
  secs <- max(0, round(secs))
  if (secs < 60) return(sprintf("%d sec", as.integer(secs)))
  mins <- as.integer(round(secs / 60))
  if (mins < 60) return(sprintf("%d min", mins))
  sprintf("%d h %d min", mins %/% 60L, mins %% 60L)
}
# What the install step is doing, with the time so far and an estimate of the
# time left from the packages finished so far. The estimate is rough: one package
# can take far longer to build than the others.
.repro_install_what <- function(i, n, pkg, version, started) {
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  sprintf("Installing %s%s (%d of %d, %s so far%s)", pkg,
          if (is.na(version)) "" else paste0(" ", version), i, n, .repro_duration(elapsed),
          if (i > 1) sprintf(", about %s left", .repro_duration(elapsed / (i - 1) * (n - i + 1))) else "")
}
# The seconds for installing a paper's packages. Unless `install_timeout` says
# otherwise it is the per-script `timeout` as before, or at least an hour when
# recorded versions are installed, since those are built from source. With a
# clock time (such as a server's job limit), installing may take at most half of
# what is left, so that the scripts still get to run.
.repro_install_limit <- function(install_timeout, timeout, total_timeout, recorded = FALSE) {
  limit <- install_timeout %||% if (isTRUE(recorded)) max(timeout, 3600) else timeout
  if (inherits(total_timeout, "POSIXct"))
    limit <- min(limit, max(60, .repro_time_left(total_timeout) / 2))
  limit
}

# With a clock time as `total_timeout` (a server's job limit minus the time for
# its report): TRUE when at most `need` seconds are left. Always FALSE for a time
# in seconds, which counts from the first script and so has not begun.
.repro_short_of_time <- function(total_timeout, need = 0) {
  inherits(total_timeout, "POSIXct") && .repro_time_left(total_timeout) <= need
}

# The clock time by which copying the repository must stop: `total_timeout`
# when it is one, else NULL (no limit).
.repro_clock_deadline <- function(total_timeout) {
  if (inherits(total_timeout, "POSIXct")) total_timeout else NULL
}

# The seconds a clock time as `total_timeout` must leave when the code check
# starts, for it to copy the repository, install its packages and run its
# scripts. With less, none of that is done and every script is recorded as not
# started (skipped_time_limit), so that the job still has its time for the
# report. Copying a large repository alone can take longer: 10,658 files took
# 16 minutes on the metacheck server, after the other checks had left 12, and
# the server stopped the job before its report. The option
# `metacheck.repro_min_time` sets it (default 900, 15 minutes).
.repro_min_prep_time <- function() {
  as.numeric(getOption("metacheck.repro_min_time", 900))
}

# The sentence for the report when the code check started with too little time
# left (see .repro_min_prep_time()); "" otherwise.
.repro_no_prep_text <- function(left) {
  if (is.null(left)) return("")
  sprintf(paste0(" The checks before this one had left %s before the time limit, too",
                 " little to copy the repository, install its packages and run its",
                 " scripts (at least %s), so none of that was done."),
          .repro_duration(left), .repro_duration(.repro_min_prep_time()))
}

#' Run the paper's scripts, in order, in isolated subprocesses
#'
#' Runs each script with [callr::r()] from `run_dir`, with `lib_dir` prepended to
#' the subprocess `.libPaths()` so the throwaway library is seen. Each run is
#' bounded by `timeout` seconds; its exit, error, stdout and stderr are captured.
#' A script whose inputs are known-missing (in `skip`) is not run — it is
#' recorded `skipped_missing_inputs`, since it cannot succeed and would only
#' produce a confusing error. callr isolates a crash to the subprocess; it does
#' not sandbox the filesystem or network, so this only runs on explicit opt-in.
#'
#' @param run_tbl `repro_write_scripts()` output (`file_name`, `script_path`,
#'   `run_dir`)
#' @param order a vector of `file_name`s in the order to run (unplaceable files
#'   are appended at the end in input order)
#' @param lib_dir throwaway library to expose to each subprocess (or NULL)
#' @param timeout per-script timeout in seconds
#' @param skip character vector of `file_name`s to record as
#'   `skipped_missing_inputs` instead of running
#' @param parses named logical (by file_name); a file that will not parse is
#'   recorded `not_parsed` and not run
#' @param failed_deps character vector of package names that
#'   [repro_install_deps()] could not install (CRAN Archive retry included) —
#'   used only to tell apart a script that failed because ITS OWN dependency is
#'   genuinely unavailable (`dependency_unavailable`) from a script that failed
#'   for any other reason (`errored`), so an unavailable package does not read
#'   as a bug in the paper's code
#'
#' @returns a data frame with `file_name`, `outcome` (one of `ran_ok`,
#'   `errored`, `timed_out`, `not_parsed`, `skipped_missing_inputs`,
#'   `dependency_unavailable`), `error` (message or ""), `error_type`
#'   (`undefined_variable`, `timeout`, `dependency_unavailable`, `runtime`, or
#'   NA), `undefined_var` (the missing variable name when
#'   `error_type == "undefined_variable"`, else NA), `stdout`, `stderr`,
#'   `elapsed` (seconds), and `script_lines` (list-column: the EXECUTED script's
#'   own text, one element per source line — the exact text `stdout`'s echoed
#'   statements were run from, so [read_r_output()] can match them back to a
#'   line number; empty character(0) for a script that did not run),
#'   `captures`, and `started_at`, `ended_at` (when the run started and ended,
#'   ISO 8601 in UTC) and `exit_status` (the process's exit status, as callr
#'   reports it; NA for a script that did not run or reached a time limit),
#'   kept for a TRO (see `R/provenance.R`).
#' @param deadline the time ([Sys.time()] plus the time for all scripts
#'   together) after which no script is started, recorded as
#'   `skipped_time_limit`; a running script is stopped then. `NULL` (the
#'   default) sets no such limit.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("callr", quietly = TRUE)) {
#'   root <- file.path(tempdir(), "run_demo")
#'   plan <- data.frame(file_name = "analysis.R", target_path = "analysis/analysis.R")
#'   code <- list(analysis.R = c("x <- c(1, 2, 3)", "print(mean(x))"))
#'   run_tbl <- repro_write_scripts(code, list(), plan, root)
#'   res <- repro_run_scripts(run_tbl, order = "analysis.R")
#'   res[, c("file_name", "outcome")]
#' }
#' }
repro_run_scripts <- function(run_tbl, order, lib_dir = NULL, timeout = 600,
                              skip = character(0), parses = NULL,
                              failed_deps = character(0), deadline = NULL) {
  if (is.null(run_tbl) || nrow(run_tbl) == 0)
    return(data.frame(file_name = character(0), outcome = character(0),
                      error = character(0), error_type = character(0),
                      undefined_var = character(0), stdout = character(0),
                      stderr = character(0), elapsed = numeric(0)) |>
             dplyr::mutate(script_lines = list(), captures = list()) |> .repro_add_run_clock())
  if (!requireNamespace("callr", quietly = TRUE))
    stop("the 'callr' package is required to execute code (execute = TRUE).",
         call. = FALSE)

  # Order the files: placeable ones by the given order, the rest appended.
  ordered_names <- c(order[order %in% run_tbl$file_name],
                     setdiff(run_tbl$file_name, order))
  libs <- if (!is.null(lib_dir)) c(lib_dir, .libPaths()) else .libPaths()

  pb_run <- pb(length(ordered_names), ":what [:bar] :current/:total")
  pb_run$tick(0, list(what = ""))
  on.exit(pb_run$terminate())
  run_started <- Sys.time()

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

    # The EXECUTED script's own text (path-rewritten, setwd()-commented — what
    # actually ran), one element per source line: this is what read_r_output()
    # matches echoed statements against to recover a line number, so it must be
    # read from script_path (not the pre-rewrite code_text_list) to stay aligned
    # with what the echo in stdout actually shows.
    exec_lines <- tryCatch(.utf8_lines(readLines(row$script_path, warn = FALSE)),
                           error = function(e) character(0))

    # DEBUG (TEMPORARY — remove before release): announce each script as it starts
    # and finishes, so a hang is pinned to the exact script and its wall time.
    message("[repro]   -> running '", fn, "' (timeout ", timeout, "s) ...")

    # Capture the child's stdout/stderr to FILES, not OS pipes. With stdout = "|"
    # callr routes output through a pipe the parent only drains after the call
    # returns; a chatty script fills the pipe buffer and the child blocks on
    # write while the parent blocks on wait — a deadlock (this is the hang).
    # Redirecting to files removes the buffer entirely, so no script can wedge
    # the run, and the output is still captured (read back below).
    out_file <- tempfile(fileext = ".out")
    err_file <- tempfile(fileext = ".err")
    # Sidecar for CAPTURED RESULT OBJECTS (R/r-capture.R). A task callback in
    # the child records each top-level statistical object — the object itself,
    # not what it printed — so p-values, statistic identities and coefficient
    # matrices come back exact instead of re-parsed from console text. Written
    # by the child on exit; absent if the script died before writing, in which
    # case the stdout path alone is used.
    cap_file <- tempfile(fileext = ".rds")
    t0 <- Sys.time()
    clock$started <- t0
    out <- tryCatch(
      callr::r(
        # callr::r() has no working-directory argument, so set it INSIDE the
        # subprocess before sourcing, so the script's relative paths resolve
        # against the materialised layout root.
        .r_capture_runner(),
        args = list(script = row$script_path, wd = row$run_dir,
                    capture_file = cap_file,
                    helpers = .r_capture_helpers()),
        libpath = libs,
        timeout = timeout, error = "error",
        stdout = out_file, stderr = err_file),
      error = function(e) e)
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    clock$ended <- Sys.time()
    clock$status <- if (inherits(out, "condition")) .repro_exit_status(out) else 0L
    captures <- if (file.exists(cap_file))
      tryCatch(readRDS(cap_file), error = function(e) NULL) else NULL
    unlink(cap_file)

    # Read whatever the child wrote before it finished / errored / timed out.
    so <- .repro_read_cap(out_file); se <- .repro_read_cap(err_file)
    unlink(c(out_file, err_file))

    message("[repro]   <- '", fn, "' done in ", round(elapsed, 1), "s (",
            if (inherits(out, "condition")) "condition/error" else "ok",
            "; stdout ", nchar(so), " chars, stderr ", nchar(se), " chars)")

    # callr signals a timeout with a classed condition; a script error arrives as
    # a callr "error in processx"/"callr_error" carrying the child's message.
    if (inherits(out, "condition")) {
      # only callr's own class says the time limit was passed: the message also
      # holds the script's own error text, which may say "timed out" itself
      is_timeout <- inherits(out, "callr_timeout_error")
      msg <- conditionMessage(out)
      # Classify the error. An "object 'X' not found" is special: it usually
      # means the script expected a variable an earlier (unrun / separately-run)
      # script defined — the classic symptom of a snippet meant to be source()d
      # into a larger session, not run standalone. We capture the variable name;
      # a later phase uses it as a run-order signal (the file defining X should
      # precede this one). Check both the callr message and the captured stderr,
      # since the child's own error text lands in stderr.
      #
      # R phrases a missing FUNCTION differently from a missing variable
      # ("could not find function \"foo\"" vs "object 'x' not found") — both are
      # the same underlying problem (an unresolved top-level symbol, usually
      # because the script that defines it was never run/sourced first), so
      # both patterns are checked and feed the same undefined_var extraction.
      undef_pat <- "object ['\"]([^'\"]+)['\"] not found"
      fn_pat    <- "could not find function ['\"]([^'\"]+)['\"]"
      undef_src <- if (grepl(undef_pat, msg)) msg else
        if (grepl(undef_pat, se)) se else
        if (grepl(fn_pat, msg)) msg else
        if (grepl(fn_pat, se)) se else NA_character_
      undef_var <- if (!is.na(undef_src) && grepl(undef_pat, undef_src))
        sub(paste0(".*", undef_pat, ".*"), "\\1",
            regmatches(undef_src, regexpr(undef_pat, undef_src)))
        else if (!is.na(undef_src) && grepl(fn_pat, undef_src))
        sub(paste0(".*", fn_pat, ".*"), "\\1",
            regmatches(undef_src, regexpr(fn_pat, undef_src)))
        else NA_character_

      # A script that library()/require()s a package we already know FAILED to
      # install (even after the CRAN Archive retry — see repro_install_deps())
      # is not a bug in the paper's code: it never got the chance to run its
      # real analysis. R's own error for this is "there is no package called
      # 'x'" (from library()) or the same text via require()'s stop-on-failure
      # form; match it against failed_deps rather than trusting the message's
      # wording alone, so a script that merely REFERENCES an unavailable
      # package's name elsewhere is not misclassified.
      # curly quotes too: in a UTF-8 locale R writes them around the name,
      # which the ASCII-only quotes missed, so the script was "errored", not
      # dependency_unavailable (U132)
      nopkg_pat <- "there is no package called ['\"\u2018]([^'\"\u2019]+)['\"\u2019]"
      nopkg_src <- if (grepl(nopkg_pat, msg)) msg else
        if (grepl(nopkg_pat, se)) se else NA_character_
      nopkg_var <- if (!is.na(nopkg_src))
        sub(paste0(".*", nopkg_pat, ".*"), "\\1",
            regmatches(nopkg_src, regexpr(nopkg_pat, nopkg_src))) else NA_character_
      dep_unavailable <- !is.na(nopkg_var) && nopkg_var %in% failed_deps

      etype <- if (is_timeout) "timeout"
               else if (dep_unavailable) "dependency_unavailable"
               else if (!is.na(undef_var)) "undefined_variable"
               else "runtime"
      outc <- if (is_timeout) "timed_out"
              else if (dep_unavailable) "dependency_unavailable"
              else "errored"
      # stopped by the time left for all scripts, not its own limit (#581)
      if (is_timeout && isTRUE(cut_by_deadline)) etype <- "deadline"
      data.frame(file_name = fn, outcome = outc,
                 error = msg, error_type = etype, undefined_var = undef_var,
                 stdout = so, stderr = se, elapsed = elapsed) |>
        dplyr::mutate(script_lines = list(exec_lines),
                      captures = list(captures))
    } else {
      data.frame(file_name = fn, outcome = "ran_ok", error = "",
                 error_type = NA_character_, undefined_var = NA_character_,
                 stdout = so, stderr = se, elapsed = elapsed) |>
        dplyr::mutate(script_lines = list(exec_lines),
                      captures = list(captures))
    }
  }
  rows <- lapply(ordered_names, function(fn) {
    rm(list = ls(clock), envir = clock)
    .repro_add_run_clock(run_one(fn), clock)
  })
  .repro_add_run_clock(dplyr::bind_rows(rows))
}
