# The message of each script's failure, short, for the module's table (#615),
# so a reader of the table need not take it from the report text, whose wording
# changes: the error line of the script's output (as the report shows it, see
# .repro_error_line()), which names the package that is not there; for a script
# that needed the internet, with the address it asked for when the error line
# names none; for one that timed out, the time limit. Else the last line of the
# output. At most `max_chars` characters; NA for a script that ran through or
# has no message.
.repro_error_message <- function(outcome, error, stderr = NULL, python = FALSE, max_chars = 300) {
  n <- length(outcome)
  if (!n) return(character(0))
  error <- rep_len(error %||% NA_character_, n)
  stderr <- rep_len(stderr %||% NA_character_, n)
  shorten <- function(x) {
    x <- gsub("\\s+", " ", trimws(x))
    if (nchar(x) > max_chars) paste0(substr(x, 1, max_chars - 1), "\u2026") else x
  }
  url_pat <- "https?://[^\\s'\"<>)\\]]+"
  vapply(seq_len(n), function(i) {
    o <- outcome[[i]]
    if (is.na(o) || o %in% c("ran_ok", "run_by_source", "run_by_import", "jags_model", "not_r_content",
                             "defines_functions", "not_analysis", "empty")) return(NA_character_)
    e <- if (!is.na(error[[i]]) && nzchar(trimws(error[[i]]))) error[[i]] else stderr[[i]]
    if (is.na(e) || !nzchar(trimws(e))) return(NA_character_)
    # the time limit: error is the limit's own sentence ("timed out after 3600s")
    if (o %in% c("timed_out", "skipped_time_limit")) return(shorten(e))
    line <- .repro_error_line(e, python = python, max_chars = max_chars)
    if (!nzchar(line)) line <- .repro_error_line(e, python = !python, max_chars = max_chars)
    if (!nzchar(line)) {
      lines <- trimws(strsplit(e, "\r?\n")[[1]])
      lines <- lines[nzchar(lines) & !grepl("^(Execution halted|Calls:|Backtrace:)", lines)]
      line <- if (length(lines)) shorten(lines[[length(lines)]]) else ""
    }
    if (o %in% "needs_internet" && !grepl("https?://", line, ignore.case = TRUE)) {
      url <- regmatches(paste(e, stderr[[i]]), regexpr(url_pat, paste(e, stderr[[i]]), perl = TRUE))
      if (length(url)) line <- shorten(paste0(line, " (", url, ")"))
    }
    if (nzchar(line)) line else NA_character_
  }, character(1))
}

# Why a script did not run through, as one word, so reasons need not be recovered
# from messages afterwards (#568, item 24). NA for what is not a failure of the script.
.repro_failure_reason <- function(outcome, msg) {
  msg <- ifelse(is.na(msg), "", msg)
  has <- function(pat) grepl(pat, msg, perl = TRUE)
  out <- rep(NA_character_, length(outcome))
  out[outcome %in% c("dependency_unavailable")] <- "package"
  out[outcome %in% c("not_parsed", "python2")] <- "syntax"
  out[outcome %in% c("timed_out", "skipped_time_limit")] <- "time"
  out[outcome %in% c("needs_a_person")] <- "interactive"
  out[outcome %in% c("needs_internet")] <- "internet"
  out[outcome %in% c("out_of_memory")] <- "environment"   # #578, item 8
  # a download that was too large, or still arriving when the time ran out
  out[outcome %in% c("download_too_large")] <- "download"
  out[outcome %in% c("timed_out") & has("while a download was still arriving")] <- "download"
  out[outcome %in% c("skipped_missing_inputs")] <- "file"
  # A Python module that exists only on one platform (Google Colab, Kaggle,
  # Windows, OpenSAFELY): the script can be checked only there, so neither a
  # package that was not available nor an error of the code (#580, #648; in the
  # medRxiv runs google.colab, win32com and ehrql).
  out[outcome %in% c("errored", "dependency_unavailable") & !is.na(.repro_platform_of(msg))] <- "platform"
  # A file of a package of the code, which imports its other files with "from .",
  # run on its own: Python runs such a file only as a module of its package
  # (python -m package.module), so this says how the run started it, not that a
  # package was missing (#580, #648; 8 of 620 medRxiv papers)
  out[outcome %in% "errored" & has("attempted relative import (?:with no known parent package|beyond top-level package)")] <-
    "how_to_run"
  err <- outcome == "errored"
  set <- function(pat, label) out[err & is.na(out) & has(pat)] <<- label
  # stopped by the memory limit of the run (see .repro_oom_text()), before any
  # message the script's own output happens to contain
  set("was stopped for using more than the memory limit", "environment")
  # The reason comes from the error that stopped the script, not from a warning
  # before it: "object 'egg_hatching_date' not found" after a warning on
  # "TIFFOpen: C://your.file.directory/Figure1.tiff" was counted as a missing
  # file (10.1111/1365-2435.12953; #575, item 10). R's "cannot open the
  # connection" names no file, so the warnings, which do, count then; so does
  # the whole output when no error line is found (a crash, a time limit).
  full <- msg
  msg <- vapply(msg, function(m) {
    e <- .repro_error_line(m, max_chars = 5000)
    if (!nzchar(e)) e <- .repro_error_line(m, python = TRUE, max_chars = 5000)
    if (!nzchar(e) || grepl("cannot open the connection", e, fixed = TRUE)) m else e
  }, character(1), USE.NAMES = FALSE)
  # provided by Snakemake when it runs the script, so only there
  set("object 'snakemake' not found|name 'snakemake' is not defined", "environment")
  # a setting from the authors' computer that a deposit cannot hold: an
  # environment variable with the place of restricted data, or a personal key
  # for an online service ("LEVELS_DB is not set", "ANTHROPIC_API_KEY
  # environment variable is required", openai's "Missing credentials") (#648)
  set(paste0("\\b[A-Z][A-Z0-9]*_[A-Z0-9_]+\\b[^\n]{0,40}?\\b(?:is not set|not set\\b|is required|must be set)|",
             "environment variable[^\n]{0,60}?\\b(?:is not set|not set|is required|must be set|missing)|",
             "[Ss]et the [^\n]{0,40}?environment variable|Missing credentials|api[_ ]?key[^\n]{0,40}?(?:not set|missing|required)|",
             # a key, token or password the authors' own message asks for
             # ("ERROR: set ZENODO_TOKEN", "Either set OPENAI_API_KEY"), a
             # cloud sign-in (Google's "default credentials were not found"),
             # and a variable a platform sets, read from the environment
             # (All of Us: KeyError: 'WORKSPACE_CDR') (#648, K4)
             "(?i:\\b(?:set|provide|missing|export|define)\\b)[^\n]{0,40}?\\b[A-Z][A-Z0-9]*_(?:[A-Z0-9]+_)*",
             "(?:KEY|TOKEN|SECRET|PASSWORD|CREDENTIALS?|API)\\b|",
             "DefaultCredentialsError|default credentials were not found|",
             "could not automatically determine credentials"),
      "settings")
  out[err & is.na(out) & has("KeyError: '[A-Z][A-Z0-9_]{2,}'") &
        grepl("environ|os\\.py", full, perl = TRUE)] <- "settings"
  # also a package version that another package finds too old ("namespace
  # 'xfun' 0.52 is already loaded, but >= 0.54 is required"; #652)
  set("there is no package called|ModuleNotFoundError|No module named|ImportError|package or namespace|Error: package |is (?:being|already) loaded, but >=", "package")
  # a package that another package loads only when one of its functions is
  # used, so the run did not install it: "Please install the 'cmdstanr'
  # package", 'The package "broom.helpers" (>= 1.20.0) is required' (#648)
  set(paste0("[Pp]lease install the ['\"`\u2018][^'\"`\u2019]+['\"`\u2019] package|",
             "[Tt]he package ['\"`\u2018][^'\"`\u2019]+['\"`\u2019] (?:\\([^)]*\\) )?is required|",
             "requires the ['\"`\u2018][^'\"`\u2019]+['\"`\u2019] package"), "package")
  # a program our run does not have (git, pandoc, Chrome): a gap in our run
  out[err & is.na(out) & !is.na(.repro_missing_program(full))] <- "environment"
  # "does not exist" only of a file: Stan's "variable does not exist" is not one
  # (10.1111/1365-2435.14436; #575, item 10)
  file_pat <- paste0("cannot open the connection|cannot open file|No such file|FileNotFoundError|",
                     "(?:[Ff]ile|[Pp]ath|[Dd]irectory|[Ff]older|['\"\u2018\u2019`])[^\n]{0,300}?does not exist|",
                     "does not exist:? *['\"\u2018`/~.]|Cannot find the file|Could not find a root|cannot open compressed|",
                     # "Data file not found: x", "model file(s) not found", h5py's
                     # "unable to open file", ggsave's "Cannot find directory",
                     # sf's "The file doesn't seem to exist" (#648)
                     "[Ff]ile(?:\\(s\\)|s)? not found|[Uu]nable to open file|",
                     "[Cc]annot find (?:the )?(?:directory|folder)|doesn't seem to exist")
  # a file error after a program could not be started is about the program
  # (#575, item 7): "Output file does not exist. Unable to find or run mark.exe"
  out[err & is.na(out) & has(file_pat) & !is.na(.repro_missing_program(full))] <- "environment"
  set(file_pat, "file")
  # a function only R for Windows has, which the run's Linux lacks: the plot
  # windows (windows(), win.graph(), bringToTop()), its own plot files and fonts.
  # Without this, "could not find function \"windows\"" counted as something the
  # code does not define (#580).
  set(paste0("could not find function \"(?:windows|win\\.graph|win\\.metafile|win\\.print|",
             "bringToTop|msgWindow|windowsFonts?)\""), "environment")
  # names Jupyter itself provides to a notebook, run here as plain Python
  # (ufpgn_v1's display(); #648)
  set("name '(?:display|get_ipython)' is not defined", "environment")
  set("object '[^']*' not found|could not find function|NameError|is not defined", "undefined")
  set("SyntaxError|IndentationError", "syntax")
  set(paste0("shared object|ImproperlyConfigured|cannot cache function|cannot open display|X11|",
             "can only print from a screen device|unable to start data viewer"), "environment")
  # R itself crashed, in a package's compiled code: rgeos, installed from the
  # CRAN Archive, crashes on every geometry against the GEOS of the image (#568)
  set("caught segfault|Segmentation fault|core dumped|caught illegal operation", "environment")
  out[err & is.na(out) & !grepl("\\S", msg)] <- "no_message"
  out[err & is.na(out)] <- "other"
  out
}

# Which run results are of code recovered from a knitted report (`from_report`,
# file names) and stopped on what would otherwise count against the code: a
# file, a name not defined, a syntax error, or another error. A knitted report
# leaves out the chunks it does not show (echo = FALSE, include = FALSE), so
# such code is incomplete, and its failure says nothing about the authors'
# analysis (#648, K8a).
.repro_from_report_failed <- function(run_results, from_report) {
  if (is.null(run_results) || !nrow(run_results) || !length(from_report)) return(rep(FALSE, NROW(run_results)))
  run_results$outcome %in% "errored" & run_results$file_name %in% from_report &
    run_results$reason %in% c("file", "undefined", "syntax", "other", "no_message")
}

# The platform a Python module that exists only there belongs to, from an error
# "No module named '<module>'": "Google Colab" (google.colab), "Kaggle"
# (kaggle_secrets and the like), "Windows" (pywin32's win32com, win32api and
# the like; winreg and msvcrt of Python on Windows) or "OpenSAFELY" (ehrql,
# cohortextractor). NA for any other message.
.repro_platform_of <- function(msg) {
  msg <- ifelse(is.na(msg), "", msg)
  mod <- regmatches(msg, regexec("No module named ['\"]([A-Za-z0-9_.]+)['\"]", msg))
  mod <- vapply(mod, function(m) if (length(m) > 1) m[[2]] else "", character(1))
  top <- sub("\\..*$", "", mod)
  out <- rep(NA_character_, length(msg))
  out[grepl("^google\\.colab(\\.|$)", mod)] <- "Google Colab"
  out[grepl("^kaggle_(secrets|datasets|web_client|gcp)$", top)] <- "Kaggle"
  out[top %in% c("win32com", "win32api", "win32con", "win32gui", "win32file", "win32process",
                 "win32clipboard", "pywintypes", "pythoncom", "winreg", "_winreg", "msvcrt")] <- "Windows"
  out[top %in% c("ehrql", "cohortextractor")] <- "OpenSAFELY"
  out
}

# Which of the files `fnames` the code names: the file's name in quotes, alone or
# at the end of a path ("../data/rawdata.sav"), without regard to capitals
# (#695, point 42). `code_text` is the lines of all the code.
.repro_named_in_code <- function(fnames, code_text) {
  if (!length(fnames)) return(logical(0))
  txt <- tolower(paste(code_text, collapse = "\n"))
  vapply(tolower(basename(gsub("\\\\", "/", fnames))), function(b)
    grepl(paste0("[\"'/\\\\]\\Q", b, "\\E[\"']"), txt, perl = TRUE),
    logical(1), USE.NAMES = FALSE)
}

# The summary of a paper with no R or Python code to run, which names the
# repositories an earlier check refused for their number of files (#706): such a
# repository may hold code that was never looked at.
.repro_no_code_text <- function(non_r_note = "", count_refused = NULL) {
  paste0("We found no R or Python code files to assess for reproducibility.", non_r_note,
         if (NROW(count_refused) && "message" %in% names(count_refused))
           paste0(" ", paste(count_refused$message, collapse = " ")) else "")
}

# The packages the code loads that are on neither CRAN nor Bioconductor and that
# the install found nowhere else, since the code does not say where they come from
# (#389). character(0) when there are none.
.repro_source_unknown <- function(install_results) {
  if (is.null(install_results) || !nrow(install_results) || !"category" %in% names(install_results))
    return(character(0))
  unique(install_results$package[!install_results$installed &
                                   install_results$category %in% "source_unknown"])
}

# The report's sentence on the packages installed before the run. It named
# every package tried as installed, also those that failed: "6 succeeded, 1
# failed. matplotlib, monai, ... were installed." (#648)
.repro_install_sentence <- function(install_results, pip = FALSE) {
  ok <- install_results$package[install_results$installed %in% TRUE]
  n_ok <- length(ok)
  n_fail <- nrow(install_results) - n_ok
  paste0(sprintf("Dependencies were installed into a throwaway library before running%s: %d succeeded, %d failed.",
                 if (pip) " (`pip install`)" else "", n_ok, n_fail),
         if (n_ok) sprintf(" %s %s installed.", paste(ok, collapse = ", "), plural(n_ok, "was", "were")) else "")
}

.repro_source_unknown_text <- function(pkgs) {
  if (!length(pkgs)) return(NULL)
  n <- length(pkgs)
  sprintf(paste0("**%d package%s the code loads %s not on CRAN or Bioconductor, and the code ",
                 "does not say where %s from**: %s. We also looked in the CRAN Archive, on ",
                 "R-Forge, on R-universe and in a list of known places. Saying where to install %s from, ",
                 "such as with `remotes::install_github()` or in the README, solves this."),
          n, plural(n), plural(n, "is", "are"), plural(n, "it comes", "they come"),
          paste(sprintf("`%s`", pkgs), collapse = ", "), plural(n, "it", "them"))
}

# Every reason .repro_failure_reason() gives, so each paper's row of summary_table
# has the same columns, also for a reason none of its scripts had.
.repro_reason_levels <- c("file", "package", "undefined", "syntax", "environment",
                          "settings", "platform", "how_to_run", "from_report", "internet", "download",
                          "interactive", "time", "no_message", "other")

# Outcomes of files that are not scripts with a result of their own: run by
# another script, files of software or of functions only, not downloaded,
# empty. The summary counted them as scripts run: "0 of 5 scripts ran" when 4
# were files of a package that were rightly not run (#648).
.repro_not_own_outcomes <- c("run_by_source", "run_by_import", "jags_model", "not_r_content",
                             "static_jags_model", "static_not_r_content",
                             "defines_functions", "not_analysis",
                             "static_defines_functions", "static_not_analysis",
                             "not_downloaded", "empty", "static_empty")
# The rows of `install_results` when the install itself stopped with an
# error (Docker not reachable, a library folder that cannot be written):
# every package of `install_deps` as not installed, with the error as its
# message and the category "install_error" (P2-16).
.repro_install_error_rows <- function(install_deps, msg) {
  n <- nrow(install_deps)
  data.frame(package = install_deps$package,
             source = install_deps$source %||% rep(NA_character_, n),
             installed = rep(FALSE, n),
             message = rep(paste("the installation stopped on our side:", msg), n),
             via_archive = rep(FALSE, n), category = rep("install_error", n),
             version_recorded = as.character(install_deps$version %||% rep(NA_character_, n)),
             version_installed = rep(NA_character_, n), version_note = rep("", n))
}

# The same, with a Docker failure and a file not read on our side: what the
# per-paper counts (.repro_run_counts()) and the table by repository
# (.repro_by_repository()) leave out. Each had a list of its own, and the
# table counted a Docker failure and an unread file as scripts that failed
# (P-12).
.repro_not_counted_outcomes <- c(.repro_not_own_outcomes, "docker_failed", "not_read")
# Outcomes of scripts that were started. The summary said "We assessed AND ran
# 32 Python code files" when none was started (#648).
.repro_started_outcomes <- c("ran_ok", "errored", "timed_out", "needs_a_person", "needs_internet",
                             "download_too_large", "out_of_memory")

# What the run of each script says about the code (#580), in five groups, so
# that a script that does not reproduce is kept apart from one the check could
# not test:
# - "ran": it ran to the end;
# - "code_error": it did not reproduce: it stopped with an error of the code or
#   the deposit (a file it reads, something it does not define), could not be
#   read, is Python 2 code, or needs a file the deposit does not hold;
# - "dependency": a package or a program was not available: a package that
#   could not be installed or was not loaded ("there is no package called"), a
#   program outside R and Python, a system library ("shared object"), or R
#   crashing in a package's compiled code, which comes from a system library
#   of our computer that does not match the package (#652);
# - "time": it did not finish within the time limit for one script, or was not
#   started because the time for all scripts together had run out;
# - "not_checkable": it could not be checked automatically, because it needs a
#   person, the internet, a key or another setting of the authors' computer,
#   one platform (Google Colab, Kaggle, Windows, OpenSAFELY), more memory than
#   the run allows, a download that was too large, a file we did not download,
#   a screen, or a program that runs it (Snakemake), or it is a file of a
#   package of the code that Python runs only as a module of that package.
# NA for what is not a result of the script itself: a file run inside another
# script, a file that is not an analysis, a file not read, and a Docker failure,
# which says nothing about the code. `reason` is .repro_failure_reason()'s, and
# `msg` the script's output, which tells a missing program or system library
# apart from the other needs of the reason "environment".
.repro_check_groups <- c("ran", "code_error", "dependency", "time", "not_checkable")
.repro_check_group <- function(outcome, reason = NULL, msg = NULL) {
  n <- length(outcome)
  if (!n) return(character(0))
  reason <- rep_len(reason %||% NA_character_, n)
  msg <- rep_len(msg %||% "", n)
  msg[is.na(msg)] <- ""
  err <- outcome %in% "errored"
  out <- rep(NA_character_, n)
  out[outcome %in% "ran_ok"] <- "ran"
  out[outcome %in% c("errored", "not_parsed", "python2", "skipped_missing_inputs")] <- "code_error"
  out[outcome %in% "dependency_unavailable" | (err & reason %in% "package")] <- "dependency"
  out[outcome %in% c("timed_out", "skipped_time_limit")] <- "time"
  out[outcome %in% c("needs_a_person", "needs_internet", "out_of_memory", "download_too_large",
                     "not_downloaded")] <- "not_checkable"
  out[err & reason %in% c("settings", "internet", "interactive", "download")] <- "not_checkable"
  # a module of one platform, or a file of a package run on its own, also when
  # the install tried to find the module as a package
  out[outcome %in% c("errored", "dependency_unavailable") & reason %in% c("platform", "how_to_run", "from_report")] <-
    "not_checkable"
  env <- err & reason %in% "environment"
  missing_software <- env & !.repro_out_of_memory(msg) &
    (!is.na(.repro_missing_program(msg)) |
       grepl("shared object|caught segfault|Segmentation fault|core dumped|caught illegal operation",
             msg, perl = TRUE))
  out[missing_software] <- "dependency"
  out[env & !missing_software] <- "not_checkable"
  out
}

# The module summary's sentence on the scripts that did not run to the end,
# by group (#580): "Of the others, 2 did not reproduce, 1 could not run because
# a package or program was not available, and 1 could not be checked
# automatically." Only scripts with a result of their own count (as in "3 of 6
# scripts ran without error"), and not a Docker failure. NULL when there are none.
.repro_groups_sentence <- function(run_results) {
  if (is.null(run_results) || !nrow(run_results)) return(NULL)
  oc <- run_results$outcome
  group <- run_results$checked %||% .repro_check_group(
    oc, run_results$reason, paste(run_results$error %||% "", run_results$stderr %||% ""))
  own <- !oc %in% .repro_not_own_outcomes
  n <- vapply(c("code_error", "dependency", "time", "not_checkable"),
              function(g) sum(own & group %in% g), integer(1))
  parts <- c(code_error = "did not reproduce",
             dependency = "could not run because a package or program was not available",
             time = "did not finish within the time limit",
             not_checkable = "could not be checked automatically")
  parts <- sprintf("%d %s", n, parts)[n > 0]
  if (!length(parts)) return(NULL)
  if (length(parts) > 1) parts <- c(parts[-length(parts)], paste("and", parts[[length(parts)]]))
  paste0("Of the others, ", paste(parts, collapse = if (length(parts) > 2) ", " else " "), ".")
}

# The light after a run of one language, from the light before it (`tl`, from
# the files the code reads) and the scripts' outcomes and reasons. A script
# that stopped on an error of the code makes it red. Yellow, when nothing is
# red: a script whose package or program was not available, that ran past a
# time limit (a slow analysis is not an error of the code; a time-out alone
# made 5 papers red, #648), or that could not be checked automatically (see
# .repro_check_group(); #580); a Docker failure or a file not read on our
# side; and a run in which no script ran to the end, which was green when
# every script was set aside or could not install its packages (#648).
.repro_run_light <- function(tl, run_results) {
  if (is.null(run_results) || !nrow(run_results)) return(tl)
  oc <- run_results$outcome
  group <- run_results$checked %||% .repro_check_group(
    oc, run_results$reason, paste(run_results$error %||% "", run_results$stderr %||% ""))
  if (any(oc %in% "errored" & group %in% "code_error")) return("red")
  unfinished <- any(group %in% c("dependency", "time", "not_checkable")) ||
    any(oc %in% c("docker_failed", "not_read")) ||
    !any(oc %in% c("ran_ok", "run_by_source", "run_by_import"))
  if (unfinished && identical(tl, "green")) "yellow" else tl
}

# Per-paper counts for summary_table (#568, item 24): the scripts with a result
# of their own, the files of software that were not run (not analyses, counted
# apart), and for each reason how many scripts did not run through for it. A
# sourced or imported file, a model or function file, an empty file, and a Docker
# failure or a file not read on our side are not scripts with a result of their
# own, nor is a script that stopped on
# a file we did not download (counted apart as well). NA when nothing was run.
# Also, per group of .repro_check_group(), how many of these scripts are in it
# (`repro_ran_n`, `repro_code_error_n`, `repro_dependency_n`, `repro_time_n`,
# `repro_not_checkable_n`; #580).
.repro_run_counts <- function(run_results) {
  cols <- c("repro_scripts_n", "repro_not_analysis_n", "repro_not_downloaded_n",
            paste0("repro_", .repro_check_groups, "_n"),
            paste0("repro_fail_", .repro_reason_levels))
  if (is.null(run_results) || !nrow(run_results) || !"outcome" %in% names(run_results))
    return(as.data.frame(as.list(stats::setNames(rep(NA_integer_, length(cols)), cols))))
  outcome <- run_results$outcome
  reason <- if ("reason" %in% names(run_results)) run_results$reason else
    .repro_failure_reason(outcome, paste(run_results$error, run_results$stderr))
  counted <- !outcome %in% .repro_not_counted_outcomes & !is.na(outcome)
  fails <- vapply(.repro_reason_levels, function(r) sum(counted & reason %in% r), integer(1))
  group <- run_results$checked %||% .repro_check_group(
    outcome, reason, paste(run_results$error %||% "", run_results$stderr %||% ""))
  groups <- vapply(.repro_check_groups, function(g) sum(counted & group %in% g), integer(1))
  as.data.frame(as.list(stats::setNames(
    c(sum(counted), sum(outcome %in% "not_analysis"), sum(outcome %in% "not_downloaded"), groups, fails),
    cols)))
}

# One line per repository when a paper links several, so a reader can see when the
# failures lie in one of them, such as software by others that the paper only uses.
# Nothing is left out or labelled: a repository whose owner is no author is often the
# authors' own, and skipping those would hide 575 real failures (#568, item 8).
.repro_by_repository <- function(table) {
  if (is.null(table) || !nrow(table) || !all(c("repo_name", "outcome") %in% names(table))) return(NULL)
  counted <- !table$outcome %in% .repro_not_counted_outcomes & !is.na(table$outcome)
  repos <- table$repo_name[counted]
  if (length(unique(repos[!is.na(repos)])) < 2) return(NULL)
  ok <- table$outcome[counted] == "ran_ok"
  c("#### Results by repository", scroll_table(data.frame(
    Repository = sort(unique(repos[!is.na(repos)])),
    Scripts = as.integer(table(repos)[sort(unique(repos[!is.na(repos)]))]),
    `Ran to the end` = vapply(sort(unique(repos[!is.na(repos)])), function(r) sum(ok & repos %in% r), integer(1), USE.NAMES = FALSE),
    check.names = FALSE), maxrows = 10))
}

# What the deposit does not hold, for the scripts that did not run through, with
# scripts apart from data: authors can act on this (#568, item 23). NULL when none.
.repro_absent_report <- function(absent) {
  absent <- absent[absent$status == "absent" & is.na(absent$similar_to), , drop = FALSE]
  if (!nrow(absent)) return(NULL)
  is_code <- grepl("\\.(r|rmd|qmd|py|ipynb|stan|jags|bugs)$", absent$basename, ignore.case = TRUE)
  list_some <- function(x) paste0(paste(sprintf("`%s`", utils::head(x, 25)), collapse = ", "),
                                  if (length(x) > 25) sprintf(" and %d more", length(x) - 25) else "")
  c("#### Files the deposit does not hold",
    if (any(!is_code)) sprintf(
      "The scripts that did not run through read %d data file%s that %s not in the deposit, and no script of the deposit writes: %s.",
      sum(!is_code), plural(sum(!is_code)), plural(sum(!is_code), "is", "are"), list_some(absent$basename[!is_code])),
    if (any(is_code)) sprintf(
      "They also run %d script%s that %s not in the deposit: %s.",
      sum(is_code), plural(sum(is_code)), plural(sum(is_code), "is", "are"), list_some(absent$basename[is_code])))
}

# Whether a run's error shows that the script waited for a person.
# Whether a script is a program that needs arguments from the person running it,
# and stopped for want of them: its code reads command-line arguments and its
# error points at them. In R the call that failed names `args[`/`argv[` or
# commandArgs(); in Python argparse says which are required, or the failing line
# (which Python prints) reads sys.argv or parse_args(). 53 failed scripts in 8
# papers of the corpus read arguments, as in 10.1111/2041-210X.13845 (PyRate) and
# 10.1111/2041-210X.13721 (#568). `code` is a list of the scripts' lines.
# A program that prints how to use it, on its standard output (`out`) or in its
# error, also stopped for want of arguments: 45 tools of the Stacks pipeline of
# 10.1111/1365-2656.13545 print "Usage: ./extract_first_snp.py input_vcf
# output_vcf" when sys.argv is short, and stop without a message, and an R
# script with optparse prints its help before stop() (#578, item 6). In R,
# optparse, argparser and docopt read arguments too.
.repro_needs_arguments <- function(code, txt, lang = "R", out = NULL) {
  txt <- txt %||% rep("", length(code))
  txt[is.na(txt)] <- ""
  out <- if (is.null(out)) rep("", length(txt)) else ifelse(is.na(out), "", out)
  reads <- vapply(code, function(s) grepl(
    if (identical(lang, "Python")) "argparse|sys[.]argv|getopt|docopt|click[.](command|argument|option)"
    else "commandArgs[(]|optparse|OptionParser[(]|parse_args[(]|argparser::|arg_parser[(]|docopt[(]",
    paste(s, collapse = "\n"), perl = TRUE), logical(1))
  # The script's own message about its arguments, in either language: "Provide
  # the file index as the first command-line argument", "--units is required",
  # argparse's "error: one of --synthetic / --real is required", "One of -x,
  # -y, or -z should be given" (#648)
  own <- paste0("command[- ]line arguments?\\b|",
                "(?:^|[\\s'\"`])--?[A-Za-z][\\w-]*\\b[^\n]{0,60}?\\b(?:is|are) required|",
                "\\b[Oo]ne of --?[A-Za-z][\\w-]*|",
                "--?[A-Za-z][\\w-]*\\b[^\n]{0,60}?\\b(?:should|must) be (?:given|specified|provided|supplied)")
  points <- if (identical(lang, "Python"))
    grepl(paste0("the following arguments are required|: error: (argument|unrecognized arguments|one of)|",
                 "Use '-h'|sys[.]argv\\[|parse_args\\(|", own), txt, perl = TRUE)
  else grepl(paste0("Error in [^\n:]*(\\bargs?\\[|\\bargv\\[|commandArgs)|", own), txt, perl = TRUE)
  usage <- grepl("(?im)^\\s*usage\\s*:|Show this help message and exit", paste(txt, out), perl = TRUE)
  if (identical(lang, "Python")) return(unname(reads & (points | usage)))
  # In R, a script that stopped at its own check of how many arguments it got,
  # whatever its message says: `if (length(args) != 3) stop("...")`. Its message
  # ("Provide (only) signal strength for the analysis") named no argument (#593)
  own_check <- vapply(seq_along(code), function(i)
    .repro_stopped_at_arg_check(code[[i]], txt[i]), logical(1))
  # A script that indexes `args` it never assigned, as a file a driver script
  # sources after setting `args`: R then finds its own args() function, and the
  # script stops on "object of type 'closure' is not subsettable" (#593)
  closure <- grepl("Error in args\\[[^\n]*object of type 'closure' is not subsettable", txt, perl = TRUE) &
    vapply(code, function(s) {
      s <- sub("#.*$", "", unlist(strsplit(paste(s, collapse = "\n"), "\n", fixed = TRUE)))
      any(grepl("\\bargs\\s*\\[", s, perl = TRUE)) &&
        !any(grepl("(^|[^A-Za-z0-9._])args\\s*(<-|=[^=])|assign\\(\\s*['\"]args['\"]", s, perl = TRUE))
    }, logical(1))
  unname((reads & (points | usage | own_check)) | closure)
}

# Whether an R script stopped at its own check of the number of command-line
# arguments: the message it stopped with is in a stop() or quit() call within
# three lines after a test of length() of the variable it assigned from
# commandArgs(). `lines` are the script's lines, `txt` its error.
.repro_stopped_at_arg_check <- function(lines, txt) {
  if (is.na(txt) || !nzchar(txt) || !length(lines)) return(FALSE)
  lines <- strsplit(paste(as.character(lines), collapse = "\n"), "\n", fixed = TRUE)[[1]]
  var_pat <- "([A-Za-z.][A-Za-z0-9._]*)\\s*(?:<-|=)\\s*commandArgs\\s*\\("
  assigned <- regmatches(lines, regexpr(var_pat, lines, perl = TRUE))
  vars <- unique(sub(paste0("^", var_pat, ".*"), "\\1", assigned, perl = TRUE))
  if (!length(vars)) return(FALSE)
  msg <- regmatches(txt, regexpr("(?m)^Error: [^\n]+", txt, perl = TRUE))
  if (!length(msg)) return(FALSE)
  msg <- trimws(substr(sub("^Error: ", "", msg[1]), 1, 40))
  if (nchar(msg) < 5) return(FALSE)
  stops <- which(grepl("\\b(stop|quit)\\s*\\(", lines, perl = TRUE) &
                   grepl(msg, lines, fixed = TRUE))
  len_pat <- paste0("\\blength\\s*\\(\\s*(", paste(gsub(".", "\\.", vars, fixed = TRUE), collapse = "|"), ")\\s*\\)")
  any(vapply(stops, function(s) any(grepl(len_pat, lines[max(1, s - 3):s], perl = TRUE)), logical(1)))
}

.repro_needs_person_error <- function(txt) {
  grepl(paste0("file choice cancelled|invalid 'description' argument|menu\\(\\) cannot be used non-interactively|",
               "could not find function \"(choose\\.files|choose\\.dir)\"|",
               "RStudio not running|tcltk|EOFError: EOF when reading a line|",
               "no display name and no \\$DISPLAY|couldn't connect to display|",
               # read.table("clipboard"): what a person copied (10.1111/1365-2656.14113)
               "for the clipboard must be|clipboard cannot be opened"),
        txt %||% "", perl = TRUE)
}

# Replace the calls of groundhog, checkpoint and renv in a script, since they
# would install packages themselves, which needs the network that is off during
# a Docker run, and put them outside the library the run uses. renv::restore()
# stopped a run for this reason (#523, item 4). The packages are installed
# before the run (see .repro_recorded_plan()), so:
# groundhog.library() becomes library(); renv::*(), checkpoint() and the calls that
# load or set up these packages become a statement that does nothing and names
# what was removed; require(renv) becomes TRUE, so that
# `if (!require(renv)) install.packages("renv")` installs nothing.
#
# The whole text, not line by line: a call can run over several lines. Text that
# cannot be searched is returned as it is. Returns list(txt, n = the number
# replaced).
.repro_neutralise_env_calls <- function(txt) {
  if (!length(txt)) return(list(txt = txt, n = 0L))
  joined <- paste(txt, collapse = "\n")
  args_pat <- "(?:[^()]++|\\((?:[^()]++|\\([^()]*+\\))*+\\))*+"
  n <- 0L
  swap <- function(joined, pat, repl) {
    m <- gregexpr(pat, joined, perl = TRUE)
    calls <- regmatches(joined, m)[[1]]
    if (!length(calls)) return(joined)
    n <<- n + length(calls)
    regmatches(joined, m) <- list(vapply(calls, repl, character(1), USE.NAMES = FALSE))
    joined
  }
  removed <- function(name) function(call)
    sprintf('invisible("reproducibility_check removed %s")', name)
  out <- tryCatch({
    vars <- .code_char_vector_vars(txt)
    joined <- swap(joined, paste0("(?<![\\w.])(?:groundhog::)?groundhog\\.library\\s*\\(", args_pat, "\\)"),
                   function(call) .repro_groundhog_as_library(call, vars))
    joined <- swap(joined, paste0("(?<![\\w.:])(?:groundhog::)?(?:set\\.groundhog\\.folder|meta\\.groundhog)\\s*\\(",
                                  args_pat, "\\)"), removed("a groundhog call"))
    joined <- swap(joined, paste0("(?<![\\w.:])renv::\\w+(?:\\$[\\w.]+)*\\s*\\(", args_pat, "\\)"),
                   removed("an renv call"))
    # A function of the script's own can be called checkpoint(), so only when
    # the script names the package.
    if (grepl("checkpoint::|(?:library|require)\\s*\\(\\s*['\"]?checkpoint", joined, perl = TRUE))
      joined <- swap(joined, paste0("(?<![\\w.:])(?:checkpoint::)?(?:create_|use_)?checkpoint\\s*\\(",
                                    args_pat, "\\)"), removed("a checkpoint call"))
    joined <- swap(joined, "(?<![\\w.])source\\s*\\([^)\n]*renv[^)\n]*activate[^)\n]*\\)+",
                   removed("renv's activate.R"))
    # install.packages() and the like stop on the read-only system and with the
    # network off (82 scripts in 25 papers, #568, item 15), and the module installs
    # what the scripts load before the run. Without quotes, since such a call also
    # stands inside messages: "please run install.packages('x')".
    installers <- paste0("(?:(?:utils|remotes|devtools|BiocManager|pak|renv)::)?",
                         "(?:install\\.packages|update\\.packages|install_github|install_version|install_url|",
                         "install_cran|install_bitbucket|install_local|install_git|biocLite|pkg_install|pak)")
    joined <- swap(joined, paste0("(?<![\\w.:$])", installers, "\\s*\\(", args_pat, "\\)"),
                   function(call) "invisible(NULL)")
    joined <- swap(joined, paste0("(?<![\\w.:$])BiocManager::install\\s*\\(", args_pat, "\\)"),
                   function(call) "invisible(NULL)")
    # as a function name: sapply(pkgs, install.packages)
    joined <- swap(joined, "(?<![\\w.:$\"'])(?:utils::)?install\\.packages(?![\\w.(\"'])", function(call) "invisible")
    joined <- swap(joined, paste0("(?<![\\w.:])(?:pacman::)?p_load\\s*\\(", args_pat, "\\)"),
                   function(call) .repro_p_load_as_library(call, vars))
    tools <- "['\"]?(?:groundhog|checkpoint|renv|pacman|remotes|devtools|BiocManager|pak)['\"]?"
    joined <- swap(joined, paste0("(?<![\\w.:])(?:base::)?(?:requireNamespace|require)\\s*\\(\\s*", tools,
                                  "\\s*(?:,[^()]*)?\\)"), function(call) "TRUE")
    joined <- swap(joined, paste0("(?<![\\w.:])(?:base::)?library\\s*\\(\\s*", tools,
                                  "\\s*(?:,[^()]*)?\\)"), removed("the loading of a package manager"))
    list(txt = strsplit(joined, "\n", fixed = TRUE)[[1]], n = n)
  }, error = function(e) list(txt = txt, n = 0L))
  out
}

# The calls of R code that need a screen, which the run does not have (#580).
# Code written in RStudio or R on Windows always has one, so these calls are
# no error of the code, but they stopped the script: dev.print(),
# dev.copy2pdf() and dev.copy2eps() with "can only print from a screen
# device", savePlot() with "can only copy from 'X11(type="*cairo")' devices",
# x11() with "unable to start device X11cairo", View() with "unable to start
# data viewer", and windows() with "could not find function". The name of each
# call is replaced by a function written in its place, so the script's own
# arguments stay as they are (also over several lines and in a pipe, "df %>%
# View()") and the script keeps its number of lines:
# - dev.print(), dev.copy2pdf(), dev.copy2eps() and savePlot() copy the plot
#   to the file with dev.copy(), which needs no screen, close that copy, and
#   go back to the plot that was open, as the originals do; savePlot()'s type
#   chooses the device ("png" when it names none we have) and is added to a
#   file name without an extension, as R for Windows does;
# - windows(), win.graph(), x11(), X11() and quartz() open nothing: the next
#   plot opens the run's default device, which writes to a file;
# - View() shows nothing.
# Each replacement says what it replaced. Returns list(txt, calls = the name of
# each call replaced, once per call).
.repro_screen_replacements <- local({
  back <- "if (.d %in% grDevices::dev.list()) grDevices::dev.set(.d)"
  copy_to <- function(device) sprintf(paste0(
    "(function(...) { .d <- grDevices::dev.cur(); grDevices::dev.copy(device = %s, ...); ",
    "grDevices::dev.off(); %s; invisible(.d) })"), device, back)
  nothing <- function(name) sprintf(
    "(function(...) invisible(\"reproducibility_check removed %s(), which needs a screen\"))", name)
  c(dev.print = sprintf(paste0(
      "(function(device = grDevices::postscript, ...) { .d <- grDevices::dev.cur(); ",
      "grDevices::dev.copy(device = device, ...); grDevices::dev.off(); %s; invisible(.d) })"), back),
    dev.copy2pdf = sub("(function(...)", "(function(..., out.type = \"pdf\")",
                       copy_to("grDevices::pdf"), fixed = TRUE),
    dev.copy2eps = copy_to("grDevices::postscript"),
    savePlot = paste0(
      "(function(filename = \"Rplot\", type = \"png\", device = grDevices::dev.cur(), ...) { ",
      "type <- type[[1]]; to <- switch(type, jpg = , jpeg = grDevices::jpeg, tif = , tiff = grDevices::tiff, ",
      "bmp = grDevices::bmp, pdf = grDevices::pdf, ps = , eps = grDevices::postscript, grDevices::png); ",
      "if (!grepl(\".\", basename(filename), fixed = TRUE)) filename <- paste0(filename, \".\", type); ",
      ".d <- grDevices::dev.cur(); grDevices::dev.set(device); grDevices::dev.copy(device = to, filename); ",
      "grDevices::dev.off(); ", back, "; invisible(NULL) })"),
    windows = nothing("windows"), win.graph = nothing("win.graph"), x11 = nothing("x11"),
    X11 = nothing("X11"), quartz = nothing("quartz"), View = nothing("View"))
})

.repro_replace_screen_calls <- function(txt) {
  calls <- character(0)
  if (!length(txt)) return(list(txt = txt, calls = calls))
  for (f in names(.repro_screen_replacements)) {
    pat <- paste0("(?<![\\w.:$@])(?:(?:grDevices|utils)::)?", gsub(".", "\\.", f, fixed = TRUE),
                  "(?=\\s*\\()")
    # not in a line that is a comment, which would count a call never made
    hit <- grepl(pat, txt, perl = TRUE) & !grepl("^\\s*#", txt)
    if (!any(hit)) next
    n <- sum(lengths(regmatches(txt[hit], gregexpr(pat, txt[hit], perl = TRUE))))
    calls <- c(calls, rep(paste0(f, "()"), n))
    txt[hit] <- gsub(pat, .repro_screen_replacements[[f]], txt[hit], perl = TRUE)
  }
  list(txt = txt, calls = calls)
}

# The same for a project's .Rprofile, which R runs when it starts: it usually
# holds source("renv/activate.R"), which downloads renv and changes the library
# the run uses. The rest of the file stays, since it can set options the analysis
# relies on. Returns the number of calls replaced.
.repro_neutralise_rprofile <- function(root) {
  # in every folder, since a script can run from its project's folder
  paths <- list.files(root, pattern = "^\\.Rprofile$", recursive = TRUE, all.files = TRUE, full.names = TRUE)
  n <- 0L
  for (path in paths) {
    txt <- tryCatch(.utf8_lines(readLines(path, warn = FALSE)), error = function(e) NULL)
    if (is.null(txt)) next
    res <- .repro_neutralise_env_calls(txt)
    if (res$n > 0) tryCatch(writeLines(res$txt, path), error = function(e) NULL)
    n <- n + res$n
  }
  n
}

# Lines that load other scripts first, in the same session, each from its own run
# folder, since its paths count from there. `run_after` lists by script the scripts
# to load, and `run_tbl` is the repro_write_scripts() result. Errors stop the script,
# as they would have in the authors' session.
.repro_run_after_lines <- function(run_after, run_tbl, root) {
  if (!length(run_after)) return(NULL)
  from_top <- function(p) {
    p <- gsub("\\\\", "/", normalizePath(p, mustWork = FALSE))
    top <- gsub("\\\\", "/", normalizePath(root, mustWork = FALSE))
    if (identical(p, top)) "." else sub(paste0(top, "/"), "", p, fixed = TRUE)
  }
  q <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
  stats::setNames(lapply(names(run_after), function(user) {
    u <- match(user, run_tbl$file_name)
    vapply(run_after[[user]], function(def) {
      d <- match(def, run_tbl$file_name)
      def_dir <- from_top(run_tbl$run_dir[d])
      to_dir <- .repro_rel_from(if (def_dir == ".") "./x" else file.path(def_dir, "x"), from_top(run_tbl$run_dir[u]))
      to_dir <- if (dirname(to_dir) == ".") "." else dirname(to_dir)
      script <- .repro_rel_from(from_top(run_tbl$script_path[d]), def_dir)
      sprintf('local({ .old <- setwd(%s); on.exit(setwd(.old)); source(%s, local = globalenv()) })  # [reproducibility_check: load the script that defines what this one uses]',
              q(to_dir), q(script))
    }, character(1), USE.NAMES = FALSE)
  }), names(run_after))
}

# Defaults the code was written for that current R lacks, from a script's error
# (#568): before R 4.0, read.csv(), read.table() and data.frame() turned text into
# factors ("'relevel' only for (unordered) factors", "invalid 'labels'"), and
# code written on Windows reads data files in Latin-1 ("invalid multibyte
# string"). options(stringsAsFactors = TRUE) no longer has any effect in R 4.5.
# Four more messages of text that is no longer a factor (#578, item 5):
# "factor level [3] is duplicated" when levels(x) of text is NULL
# (10.1111/1365-2435.13548), droplevels() on text (10.1111/1365-2435.13795),
# arm::standardize()'s "must be either numeric or a factor"
# (10.1002/2688-8319.12171), and plot() of text, "need finite 'xlim' values",
# only with the warning that the text became NA (10.1111/1365-2664.13770):
# without it the message has other causes (10.1111/1365-2435.13388, binnedplot()).
# Returns, for each script that stopped on such an error, "factors", "latin1" or
# both; an empty list when none did.
.repro_old_defaults <- function(run_results) {
  if (is.null(run_results) || !nrow(run_results)) return(list())
  msg <- paste(run_results$error, run_results$stderr)
  stopped <- run_results$outcome %in% "errored"
  factors <- stopped & (grepl(paste0(
    "only for \\(unordered\\) factors|invalid 'labels'; length|",
    "is not a factor|level sets of factors are different|",
    "argument is not a factor|must be a factor|factor level \\[\\d+\\] is duplicated|",
    "no applicable method for '(?:droplevels|levels|relevel|reorder|nlevels)' applied to an object of class \"character\"|",
    "must be either numeric or a factor"), msg, perl = TRUE) |
      (grepl("need finite 'xlim' values", msg, fixed = TRUE) &
         grepl("xy\\.coords[^\n]*(?:\n[^\n]*)?NAs introduced by coercion", msg, perl = TRUE)))
  latin1 <- stopped & grepl("invalid multibyte string|is invalid in this locale|utf8towcs", msg, perl = TRUE)
  out <- lapply(which(factors | latin1), function(i) c(if (factors[i]) "factors", if (latin1[i]) "latin1"))
  stats::setNames(out, run_results$file_name[factors | latin1])
}

# The lines put at the top of a script for .repro_old_defaults()'s defaults. The
# default is changed in R's own functions, not only in the script: before R 4.0 it
# held inside packages too, and in 10.1111/1365-2435.13388 reshape2's dcast() gave
# the dates as text again, so the script still stopped. An argument the code
# gives itself still counts.
.repro_old_default_lines <- function(kinds) {
  c(if ("factors" %in% kinds) paste0(
      'local({ for (w in list(c("base", "data.frame"), c("base", "as.data.frame.character"), ',
      'c("base", "as.data.frame.list"), c("base", "rbind.data.frame"), c("base", "cbind.data.frame"), ',
      'c("utils", "read.table"))) for (env in list(asNamespace(w[1]), as.environment(paste0("package:", w[1])))) { ',
      'if (!exists(w[2], envir = env, inherits = FALSE)) next; f <- get(w[2], envir = env); ',
      'if (!"stringsAsFactors" %in% names(formals(f))) next; formals(f)$stringsAsFactors <- TRUE; ',
      'unlockBinding(w[2], env); assign(w[2], f, envir = env); lockBinding(w[2], env) } })',
      "  # [reproducibility_check: text read as factors, as before R 4.0]"),
    if ("latin1" %in% kinds)
      'options(encoding = "latin1")  # [reproducibility_check: data files written on Windows, in Latin-1]')
}

# The report's sentence on the scripts run again with the old defaults, and which
# of them then ran to the end.
.repro_old_defaults_text <- function(used, ran_ok = character(0)) {
  if (!length(used)) return(NULL)
  n <- length(used)
  kinds <- unique(unlist(used))
  what <- c(factors = "text read as factors, as R did before version 4.0",
            latin1 = "data files read as Latin-1, as written on Windows")[kinds]
  ok <- intersect(names(used), ran_ok)
  fix <- c(factors = "`stringsAsFactors = TRUE`", latin1 = "`fileEncoding = \"latin1\"`")[kinds]
  paste0(sprintf(" **%d script%s ran again with a default R had when the code was written** (%s), because %s, or a script that writes a file %s, stopped on a default that has changed since: %s.",
                 n, plural(n), paste(what, collapse = "; "), plural(n, "it", "they"),
                 plural(n, "it reads", "they read"), paste(names(used), collapse = ", ")),
         if (length(ok)) sprintf(" %s then ran to the end: %s.",
                                 plural(length(ok), "It", "These"), paste(ok, collapse = ", ")) else "",
         sprintf(" Setting %s in the code itself solves this.", paste(fix, collapse = " or ")))
}

# The paper with the outputs of the modules run before, in the shape module_run()
# hands on along a chain: the last output, with the paper and every output under
# `prev_outputs`, so a module run from inside another finds them with
# get_prev_outputs(). `prev` is module_run()'s `.__mc__prev_outputs`; the paper
# alone when there is none (#759).
.repro_chain_paper <- function(paper, prev) {
  if (!length(prev)) return(paper)
  last <- prev[[length(prev)]]
  last$paper <- paper
  last$module <- last$module %||% names(prev)[[length(prev)]]
  last$summary_table <- if (.is_paper_list(paper)) {
    data.frame(paper_id = names(paper) %||% character(0), stringsAsFactors = FALSE)
  } else {
    data.frame(paper_id = paper$paper_id %||% NA_character_, stringsAsFactors = FALSE)
  }
  last$prev_outputs <- prev
  class(last) <- "metacheck_module_output"
  last
}

# Which write calls leave the package: `wr` is a .repro_redirect_writes() result
# and `run_dir` the folder the script runs from, from the top. A write to an
# absolute path or to `~` leaves it; a relative path is counted from `run_dir`,
# and leaves only when it ends above the top. Every path with "../" counted as
# leaving, so "../data/clean.csv" written from code/ went to output/, and a
# later script reading data/clean.csv found an old copy or nothing (#759). A
# built path or a variable is judged by its first quoted part that holds a folder.
.repro_write_leaves <- function(wr, run_dir = ".") {
  vapply(seq_len(nrow(wr)), function(k) {
    p <- wr$target[k]
    if (is.na(p)) {
      q <- regmatches(wr$call_text[k], gregexpr("[\"'][^\"'\n]*[/\\\\][^\"'\n]*[\"']", wr$call_text[k]))[[1]]
      if (!length(q)) return(FALSE)
      p <- gsub("^[\"']|[\"']$", "", q[[1]])
    }
    p <- gsub("\\\\", "/", p)
    if (grepl("^([A-Za-z]:/|/|~)", p)) return(TRUE)
    if (!grepl("^\\.\\./", p)) return(FALSE)
    is.na(.repro_norm_rel(if (run_dir %in% c(".", "")) p else file.path(run_dir, p)))
  }, logical(1))
}

# Make the folders of the relative paths in write calls, counted from where the
# script runs. Never above the sandbox. `wr` is a .repro_redirect_writes() result.
# A folder held in a variable that a write call uses counts too, given the
# script's lines `txt`: `dirF <- "../Figures/"` with `ggsave(paste0(dirF,
# "x.png"))` stopped on "Cannot find directory" (10.1111/1365-2435.14353; #568).
.repro_make_write_folders <- function(wr, root, run_dir = ".", txt = NULL) {
  if (!nrow(wr)) return(invisible(NULL))
  quoted <- unlist(regmatches(wr$call_text, gregexpr("[\"'][^\"'\n]*[/\\\\][^\"'\n]*\\.[A-Za-z0-9]{1,8}[\"']", wr$call_text)))
  in_vars <- character(0)
  if (length(txt)) {
    vars <- .repro_simple_string_vars(tryCatch(code_remove_comments(.utf8_lines(txt), "R"),
                                               error = function(e) .utf8_lines(txt)))
    vars <- vars[grepl("[/\\\\]$", vars)]
    used <- vapply(names(vars), function(v)
      any(grepl(paste0("(?<![.\\w])", gsub("\\.", "\\\\.", v), "(?![.\\w])"), wr$call_text, perl = TRUE)),
      logical(1))
    in_vars <- paste0(sub("[/\\\\]+$", "", vars[used]), "/x")
    # a path given as `file =` and the like, to a function not on the list of
    # writers: "tables/duration_LMM_revision.doc" (10.1111/1365-2435.14173)
    named <- unlist(regmatches(txt, gregexpr(
      "\\b(?:file|out|outfile|filename|output)\\s*=\\s*[\"'][^\"'\n]*[/\\\\][^\"'\n]*\\.[A-Za-z0-9]{1,8}[\"']",
      txt, perl = TRUE)))
    in_vars <- c(in_vars, sub("^[^\"']*[\"']", "", sub("[\"']$", "", named)))
  }
  for (q in unique(c(gsub("^[\"']|[\"']$", "", quoted), in_vars))) {
    q <- gsub("\\\\", "/", q)
    if (grepl("^([A-Za-z]:/|/|~)|://", q)) next
    p <- .repro_norm_rel(if (run_dir == ".") q else file.path(run_dir, q))
    if (is.na(p) || dirname(p) == ".") next
    dir.create(file.path(root, .portable_path(dirname(p))), recursive = TRUE, showWarnings = FALSE)
  }
  invisible(NULL)
}

