# File-naming convention checks, per the metacheck "machine readable FAIR data
# and code" guide: no spaces or special characters, avoid CamelCase, use
# zero-padded numbering for lexicographic sort, and stay within path-length
# budgets a typical download would need. Used by repo_check() to surface
# naming problems alongside its other warnings.
#
# A file of a type metacheck does not know is not a naming problem (#648):
# the "unclassifiable" rule made every such file a "bad" naming problem
# (10,587 files in 150 of 563 papers: model files, game-engine assets,
# genomics and brain-scan formats, Stata help files), which the authors could
# not fix by renaming. repo_check lists those files on their own.
#
# A "date-format" rule (flagging an 8-digit run that doesn't parse as a valid
# YYYYMMDD date) was removed: there is no way to tell, from the filename
# alone, whether an 8-digit run was ever intended as a date rather than some
# other numeric ID (a DOI suffix, an accession number, a participant code),
# so any such heuristic produces false positives with no reliable signal to
# avoid them -- confirmed with the user rather than patched further (see
# issue #462, a 16-digit ID sliced into two bogus "invalid date" violations).
#
# Deliberately does NOT check case (lowercase-vs-uppercase is acceptable — the
# user confirmed this is not worth flagging even as a suggestion; two paths
# that differ ONLY in case are a different matter, "case-clash", #700) or
# underscore-vs-dash separator consistency: that convention (from the
# manuscript) is aimed at generic tools that parse a filename positionally.
# metacheck's own classifiers (file_category(), data_classify_files(),
# .data_group_from_path()) never do that — they match keywords ANYWHERE in a
# name (grepl("code", nm)) with an optional, unconstrained separator
# ([ ._-]?), so "codePowerSim.R", "power-sim_code.R", and "power_sim-code.R"
# all classify identically. Nothing in metacheck keys off separator
# consistency, so checking for it would flag a real convention with no actual
# consequence in this tool — checked and confirmed with the user rather than
# assumed.

# Severity per rule, decided with the user: "bad" rules break something real
# (unreadable names, or paths too long to unpack);
# "suggestion" rules are conventions metacheck's own classifiers do not
# actually depend on today (case is ignored, and no code relies on
# lexicographic sort order — see repro_run_order()'s numeric, not string,
# tie-break) — real, worth following, but not load-bearing, so they never
# affect the traffic light on their own.
# Files that do not belong in a repository because software creates them by
# itself, never the authors, and they hold nothing a reader can use. repo_check
# and data_check leave them out of the file list, and repo_check lists them so
# the authors can remove them. Kept, they were counted as files, flagged for
# naming, and the "._" copies of .csv files were read as (unreadable) data: in
# one LDbase zip they were 993 of 1,826 listed files.
#
# The list follows GitHub's ignore-file templates (github.com/github/gitignore:
# Global/macOS, Windows, Linux, MicrosoftOffice, LibreOffice, Python, R,
# Jupyter), each also seen in real repositories (metacheck's corpus cache,
# 2026-10-15), and the junk rules TU/e's data managers check before a package
# is archived (the RAPS data manager check, as in pytacheck's files_junk.json):
# editor backups, temporary files and .Rhistory (which can hold file paths and
# passwords) are on it for that reason. Version-control folders and editor
# settings are "suggestions" (see .useless_file_severity()): they can be kept
# on purpose. Files that may matter to someone (.RData, knitr caches) are
# deliberately not included.
#
# Returns, per path, the kind of useless file, or NA for any other file.
.useless_file_kind <- function(path) {
  if (!length(path)) return(character(0))
  p <- gsub("\\\\", "/", as.character(path))
  # Not basename(): it expands a leading "~" to the home folder first, so
  # "~$report.docx" became "Documents$report.docx".
  base <- sub("^.*/", "", p)
  in_dir <- function(dir) grepl(paste0("(^|/)", dir, "(/|$)"), p, perl = TRUE)
  kind <- rep(NA_character_, length(p))
  # Files the operating system adds: macOS's __MACOSX/ folder and "._" copies
  # (resource forks a Mac adds to every file it zips), Finder's .DS_Store and
  # other volume files, Windows's thumbnail caches, folder settings and
  # recycle bin, and the Linux desktop's equivalents.
  os <- in_dir("__MACOSX") | startsWith(base, "._") |
    tolower(base) %in% c(".ds_store", ".localized", "icon\r", "thumbs.db",
                         "ehthumbs.db", "ehthumbs_vista.db", "desktop.ini",
                         ".directory") |
    in_dir("\\.AppleDouble") | in_dir("\\.Spotlight-V100") | in_dir("\\.Trashes") |
    in_dir("\\.fseventsd") | in_dir("\\.TemporaryItems") | in_dir("\\$RECYCLE\\.BIN") |
    in_dir("\\.Trash-[0-9]+")
  kind[os] <- "operating system"
  # The history of a project kept by Git, Subversion or Mercurial: it can hold
  # earlier versions of files, including data that was later removed.
  kind[is.na(kind) & (in_dir("\\.git") | in_dir("\\.svn") | in_dir("\\.hg"))] <-
    "version control"
  # Editor settings (JetBrains, Visual Studio Code), which can hold paths on
  # the author's own computer.
  kind[is.na(kind) & (in_dir("\\.idea") | in_dir("\\.vscode"))] <- "editor settings"
  # RStudio's per-user session state (open tabs, unsaved edits).
  kind[is.na(kind) & in_dir("\\.Rproj\\.user")] <- "RStudio session files"
  # Jupyter's automatic duplicate copies of notebooks.
  kind[is.na(kind) & in_dir("\\.ipynb_checkpoints")] <- "Jupyter checkpoints"
  # Compiled Python files, recreated whenever the code runs.
  kind[is.na(kind) & (in_dir("__pycache__") | grepl("\\.py[co]$", base))] <-
    "compiled Python files"
  # Lock files Word, Excel, PowerPoint and LibreOffice leave while a document
  # is open.
  kind[is.na(kind) & (startsWith(base, "~$") | grepl("^\\.~lock\\..*#$", base))] <-
    "open-document lock files"
  # The commands typed in an R session: they can hold file paths and passwords.
  # The R app on macOS keeps it as .Rapp.history (#648).
  kind[is.na(kind) & base %in% c(".Rhistory", ".Rapp.history")] <- "R history"
  # Copies an editor makes by itself: "file~", .bak, and Vim's swap files.
  kind[is.na(kind) & grepl("(~|\\.bak|\\.swp|\\.swo)$", base, ignore.case = TRUE)] <-
    "editor backups"
  # Temporary files a program forgot to remove.
  # R writes a workspace to .RDataTmp first and renames it when saving ends,
  # so one left behind is an interrupted save (#648: a 9 MB one).
  kind[is.na(kind) & (grepl("\\.(tmp|temp)$", base, ignore.case = TRUE) |
                        grepl("^\\.RDataTmp[0-9]*$", base))] <- "temporary files"
  kind[is.na(p)] <- NA_character_
  kind
}

# How serious each kind of useless file is: "problem" (remove it; repo_check's
# light turns red) or "suggestion" (version control and editor settings, which
# can be kept on purpose; the light turns yellow). NA for NA.
.useless_file_severity <- function(kind) {
  ifelse(is.na(kind), NA_character_,
         ifelse(kind %in% c("version control", "editor settings"),
                "suggestion", "problem"))
}

.is_useless_file <- function(path) !is.na(.useless_file_kind(path))

.file_naming_severity <- c(
  "spaces"               = "bad",
  "special-characters"   = "bad",
  "diacritics"           = "bad",
  "zero-padding"         = "suggestion",
  "path-length-255"      = "bad",
  "path-length-228"      = "suggestion",
  "directory-length-100" = "suggestion",
  "filename-length-50"   = "suggestion",
  "case-clash"           = "bad"
)

# Check every file name (basename only, no directory) against the naming-
# convention rules that apply to a single file in isolation (i.e. everything
# except zero-padded numbering, which needs the sibling files in its family —
# see .file_naming_check_padding()). All names are checked at once: one data
# frame per file took 17 seconds for 20,000 files. Returns a data.frame of
# violations (0 rows when clean), one row per file and rule broken, the files
# in the order given and each file's rules in the order below: `file_name`,
# `rule`, `detail`.
.file_naming_check_names <- function(file_name) {
  base <- basename(file_name)
  rules <- list(
    # Spaces: never allowed in file/folder names.
    "spaces" = list(grepl(" ", base, fixed = TRUE), "contains a space"),
    # Special characters: only letters, digits, underscore, dash, and the
    # extension's leading dot are allowed. Spaces are EXCLUDED from this class
    # (not `[^A-Za-z0-9._ -]`) even though they aren't in the allowed set,
    # because a bare space is already fully reported by its own "spaces" rule
    # above — including it here too would report the same single problem
    # twice under two different rule names. Diacritics are similarly covered by
    # their own dedicated rule below, but those bytes ALSO fall outside
    # A-Za-z0-9._-, so an accented filename correctly gets both "special-
    # characters" and "diacritics" (they are genuinely two different kinds of
    # character, unlike a space, which is only ever one thing).
    "special-characters" = list(
      grepl("[^A-Za-z0-9._ -]", base),
      "contains a character other than letters, digits, underscore, or dash"),
    # Non-ASCII / diacritics.
    "diacritics" = list(grepl("[^\x01-\x7F]", base),
                        "contains non-ASCII characters (e.g. accented letters)"))
  hit <- do.call(cbind, lapply(rules, `[[`, 1))
  # rules in rows, so which() goes through the files in order, and through
  # each file's rules in order
  at <- which(t(hit), arr.ind = TRUE)
  detail <- vapply(rules, `[[`, character(1), 2)
  data.frame(file_name = file_name[at[, 2]], rule = names(rules)[at[, 1]],
             detail = unname(detail[at[, 1]]))
}

# Zero-padded numbering: within a family of files sharing the same stem prefix
# and suffix around a numeric run (e.g. "data-2.csv", "data-11.csv" -> family
# "data-<N>.csv"), the numeric run should be zero-padded to the width the
# family's largest number needs, so lexicographic sort matches numeric sort.
# Returns a data.frame (file_name, rule, detail) for members that break this,
# or 0 rows when every family already sorts correctly (including families of
# size 1, which have nothing to be inconsistent with). `folder` is the
# repository and folder each file is in: only files of one folder are compared
# ("fig1.png" in one repository was marked because another repository held
# "fig10.png"). NULL: all files are compared, as in one folder.
.file_naming_check_padding <- function(file_names, folder = NULL) {
  none <- data.frame(file_name = character(0), rule = character(0), detail = character(0))
  if (!length(file_names)) return(none)
  if (is.null(folder)) folder <- rep("", length(file_names))

  base <- basename(file_names)
  # Split each name into (prefix, number, suffix) around its LAST run of
  # digits (the common place a sequence index sits, e.g. "pp01.csv").
  m <- regexec("^(.*?)([0-9]+)([^0-9]*)$", base)
  parts <- regmatches(base, m)
  has_num <- lengths(parts) == 4L
  if (!any(has_num)) return(none)

  prefix <- vapply(parts[has_num], `[[`, character(1), 2)
  numstr <- vapply(parts[has_num], `[[`, character(1), 3)
  suffix <- vapply(parts[has_num], `[[`, character(1), 4)
  family_key <- paste(folder[has_num], prefix, suffix, sep = "\r")
  family <- factor(family_key, levels = unique(family_key))
  # every family at once: the width its largest number needs, and its size
  # (a family of one has nothing to be inconsistent with)
  width <- nchar(numstr)
  target <- stats::ave(width, family, FUN = max)
  size <- stats::ave(width, family, FUN = length)
  bad <- which(size >= 2L & width < target)
  if (!length(bad)) return(none)
  # family by family, in the order the families first occur
  bad <- bad[order(as.integer(family)[bad])]
  data.frame(
    file_name = file_names[which(has_num)[bad]],
    rule = "zero-padding",
    detail = sprintf(
      "numbered inconsistently with sibling files (pad to %d digit%s so names sort in numeric order)",
      target[bad], ifelse(target[bad] == 1, "", "s")))
}

# Path-length budgets: the four thresholds from the FAIR data/code guide —
# 255 chars for the full relative path, 228 accounting for a typical Downloads
# folder prefix, 100 for the directory portion, 50 for the base filename.
# Returns a data.frame (file_name, rule, detail) for files that exceed any
# budget; 0 rows when everything fits.
.file_naming_check_length <- function(file_path) {
  file_path <- gsub("\\\\", "/", file_path)
  dir_part  <- dirname(file_path)
  dir_part[dir_part == "."] <- ""
  base_part <- basename(file_path)

  out <- list()
  # detail: a sprintf() template for the length, in words a reader knows
  # (the rule's id is in `rule`)
  add_rows <- function(hit, rule, detail, actual) {
    if (!any(hit)) return(invisible())
    out[[length(out) + 1L]] <<- data.frame(
      file_name = file_path[hit], rule = rule,
      detail = sprintf(detail, actual[hit]),
      stringsAsFactors = FALSE)
  }
  add_rows(nchar(file_path) > 255L, "path-length-255",
           "The path is %d characters, over the 255-character limit", nchar(file_path))
  add_rows(nchar(file_path) > 228L, "path-length-228",
           "The path is %d characters, over the recommended 228, which leaves room for a download folder",
           nchar(file_path))
  add_rows(nchar(dir_part) > 100L, "directory-length-100",
           "The folder path is %d characters, over the recommended 100", nchar(dir_part))
  add_rows(nchar(base_part) > 50L, "filename-length-50",
           "The file name is %d characters, over the recommended 50", nchar(base_part))

  if (length(out)) do.call(rbind, out) else data.frame(
    file_name = character(0), rule = character(0), detail = character(0),
    stringsAsFactors = FALSE)
}

# Paths of one repository that differ only in capital letters ("data.csv",
# "Data.csv"): on Windows and macOS they cannot be stored side by side, so
# unpacked or downloaded there one replaces the other (#700). `repo` groups the
# paths by repository (NULL: all one repository). Returns a data.frame
# (file_name, rule, detail), one row per such path, 0 rows when none.
.file_naming_check_case <- function(file_path, repo = NULL) {
  none <- data.frame(file_name = character(0), rule = character(0),
                     detail = character(0), stringsAsFactors = FALSE)
  repo <- if (is.null(repo)) rep("", length(file_path)) else rep_len(as.character(repo), length(file_path))
  ok <- !is.na(file_path)
  out <- lapply(split(file_path[ok], addNA(factor(repo[ok]), ifany = TRUE)), function(p) {
    p <- unique(p)
    low <- tolower(p)
    clash <- low %in% low[duplicated(low)]
    if (!any(clash)) return(NULL)
    p <- p[clash]; low <- low[clash]
    others <- vapply(seq_along(p), function(i)
      paste(p[low == low[i] & p != p[i]], collapse = ", "), character(1))
    data.frame(file_name = p, rule = "case-clash",
               detail = sprintf("The path differs only in capital letters from %s: on Windows and macOS the two cannot be stored side by side, so one replaces the other", others),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) none else out
}

#' Check repository files against the FAIR file-naming conventions
#'
#' Checks every file's name against the naming conventions from the metacheck
#' "machine readable FAIR data and code" guide: no spaces, special characters
#' or diacritics, zero-padded numbering across sibling files, and four
#' path-length budgets (255/228/100/50 characters). A file of a type metacheck
#' does not know is not a naming problem (#648).
#'
#' @param file_name a character vector of file basenames
#' @param file_path a character vector of repo-relative paths (defaults to
#'   `file_name` when not supplied — length-checks need the full path,
#'   everything else only needs the basename)
#' @param data_type not used any more: it was only used for a rule that made
#'   a file of an unknown type a naming problem, which was removed (#648)
#' @param repo optional repository of each file: paths that differ only in
#'   capital letters are looked for within each repository, and numbering is
#'   compared within each folder of each repository (default: all files are
#'   one repository)
#'
#' @returns a data.frame with one row per naming violation: `file_name`,
#'   `rule`, `severity` (`"bad"` or `"suggestion"` — see Details), `detail`.
#'   0 rows when every file is clean.
#'
#' @details
#' Rules split into two severities. `"bad"`: spaces, special characters,
#' diacritics, exceeding the hard 255-character path limit, and a path that
#' differs only in capital letters from another in the same repository — these break
#' something real. `"suggestion"`: unpadded sibling numbering and the softer
#' 228/100/50 path-length budgets — real conventions worth following, but nothing in
#' metacheck's own classification or ordering logic actually depends on them
#' (classification matches a keyword anywhere in the name with any/no
#' separator — see `data_classify_files()`; nothing sorts files
#' lexicographically for correctness — see `repro_run_order()`'s numeric, not
#' string, tie-break). Letter case (uppercase, CamelCase) and
#' underscore-vs-dash separator consistency are deliberately NOT checked at
#' all, for the same reason: metacheck's classifiers never depend on them.
#' @export
#' @keywords internal
#' @examples
#' check_file_naming(c("data final (2).csv", "analysis.R", "My Data.xlsx"))
check_file_naming <- function(file_name, file_path = file_name,
                              data_type = NA_character_, repo = NULL) {
  n <- length(file_name)
  if (n == 0) return(data.frame(
    file_name = character(0), rule = character(0), severity = character(0),
    detail = character(0), stringsAsFactors = FALSE))

  data_type <- rep_len(data_type, n)

  # A name that is not valid UTF-8 (a zip's old Windows name) stopped the
  # checks below ("input string 1 is invalid", U76). Check a valid copy, and
  # give the result the names as they came in, so callers can match them.
  given <- c(file_name, file_path)
  file_name <- .utf8_lines(as.character(file_name))
  file_path <- .utf8_lines(as.character(file_path))
  as_given <- function(x) {
    i <- match(x, c(file_name, file_path))
    ifelse(is.na(i), x, given[i])
  }

  # a file without a name (a platform listing can have one) has nothing to
  # check; it stopped the module ("missing value where TRUE/FALSE needed", U122)
  per_file <- .file_naming_check_names(file_name[!is.na(file_name)])

  # sibling files are the files of one folder of one repository
  folder <- paste(if (is.null(repo)) "" else rep_len(as.character(repo), n),
                  dirname(gsub("\\\\", "/", file_path)), sep = "\r")
  padding <- .file_naming_check_padding(file_name[!is.na(file_name)],
                                        folder[!is.na(file_name)])
  length_issues <- .file_naming_check_length(file_path[!is.na(file_path)])
  case_issues <- .file_naming_check_case(file_path, repo)

  out <- rbind(per_file, padding, length_issues, case_issues)
  out$severity <- unname(.file_naming_severity[out$rule])
  out <- out[, c("file_name", "rule", "severity", "detail")]
  if (nrow(out)) out$file_name <- as_given(out$file_name)
  rownames(out) <- NULL
  out
}
