#' Rewrite a code file's data-file paths to the Psych-DS layout
#'
#' A script reads and writes data by relative path (`read_csv("raw/x.csv")`,
#' `saveRDS(m, "../out/model.rds")`). When the release is re-laid-out to
#' Psych-DS (data under `data/`, per-study `study-<group>/data/`), those paths no
#' lives, using the file→target plan `psychds_check` produced.
#'
#' Matching is by **basename** (a script's `../data/x.csv` and the repo's
#' `raw/x.csv` are the same file seen from different working directories, so the
#' prefix is ignored — the same choice `code_file_refs()` makes). When several
#' plan files share a basename (a `demographics.csv` in more than one study), the
#' ambiguity is resolved by **study group**: the candidate whose target path is
#' in the same study as the script (derived from the paths via
#' `.data_group_from_path()`) is chosen. Only when that still leaves more than
#' one candidate is the reference left unrewritten and flagged.
#'
#' A plan row for a converted tabular file (`psychds_check`'s `convert`/
#' `original_target` columns — a `.dta`/`.sav`/`.xlsx`/... source, whose
#' `target_path` is the re-exported `_data.csv`, with the untouched original
#' kept alongside at `original_target`) is matched **by the reference's own
#' extension**: a reference ending in the original's extension (`read_dta(
#' "math.dta")`) is rewritten to `original_target`, since a format-specific
#' reader needs the real file, not the CSV re-export — using `target_path`
#' there would silently point the reader at bytes it cannot correctly parse.
#' A reference that already names the CSV form (`"math_data.csv"`, or a bare
#' `.csv` extension) still rewrites to `target_path` as before.
#'
#' A path assembled at runtime with `sprintf()`/`paste()`/`paste0()`/
#' `file.path()` (see [.repro_format_call_refs()]) is matched the same way,
#' using the format string's own literal basename (with any resolvable
#' placeholder substituted via [.repro_simple_string_vars()]) — but since the
#' true "reference" there is the WHOLE call, not the quoted substring inside
#' it, such rows carry `is_call = TRUE` and `ref` holds the full call text
#' (`sprintf("%s/%s/x.csv", wd, wd_data)`), so [repro_write_scripts()] replaces
#' the entire expression rather than corrupting it with a substring swap that
#' would orphan the call's trailing arguments. A call whose placeholders could
#' not all be resolved is reported unmatched (`matched = FALSE`) rather than
#' guessed, and is separately flagged in the report as fragile authoring
#' practice regardless of whether it resolved.
#'
#' A basename can also collide across plan rows for a reason that is NOT real
#' ambiguity at all: a paper linking several OSF components that mirror each
#' other (see [repro_materialize_layout()]'s own de-duplication for the
#' execution-time counterpart of this) commonly lists the identical physical
#' file more than once, and the study-grouping step can assign DIFFERENT
#' (and for all-but-one, WRONG) groups to different mirrors of the same file
#' — e.g. one mirror's folder structure carries a "Study 1" hint the others
#' lack, so only that one gets grouped correctly. When `structure_df` is
#' supplied, candidates are first collapsed by the CONTENT HASH of their
#' resolved source files: byte-identical candidates count as ONE, using
#' whichever one's own group agrees with the majority (ties broken by the
#' first occurrence) — confirmed against a real corpus paper where 4 mirrors
#' of the same `Anonymized_2024-08-23.csv` were grouped ex1/ex1/ex1/ex3, which
#' made the existing "do all candidates already agree on one target"
#' shortcut fail (3 way agree, 1 disagrees) and fell through to `ambiguous =
#' TRUE` even though there was only ever one real file. Without
#' `structure_df` (or when a candidate's source cannot be resolved/read),
#' this collapsing step is skipped and candidates are compared as before.
#'
#' @param code_text the code text for a single file (character vector)
#' @param file_name the script's own name/path (used to derive its study group)
#' @param plan the `psychds_check` table: one row per file with `file_name`,
#'   `target_path`, `current_path`, and (for converted tabular files)
#'   `original_target`
#' @param lang the language: `"R"` or `"Python"` are rewritten; any other
#'   value returns the empty frame. Python's format-string call forms
#'   (f-strings, `.format()`, `os.path.join()`) are NOT resolved to a call
#'   row the way R's `sprintf()`/`paste()`/`file.path()` are (see
#'   `call_refs`/[.repro_format_call_refs()] below) — only a literal quoted
#'   path is rewritten for Python, so a path built by string
#'   concatenation/formatting is left alone and reported `matched = FALSE`
#'   rather than guessed at.
#' @param structure_df optional `data_check` structure table (`file_name`,
#'   `file_location`) — when supplied, enables the content-hash mirror
#'   collapsing described above. `NULL` (default) skips it.
#' @param script_path optional path of the script in its repository. When
#'   several files share the name a reference gives, the one the reference
#'   names counted from the script's own folder or a folder above it
#'   (`current_path` in `plan`) is the file it means. `NULL` (default) skips
#'   this; the folders in the reference's own path still count.
#' @param plan_sources optional: the file on disk of each row of `plan`, as
#'   worked out from `plan` and `structure_df`. A caller that rewrites many
#'   scripts against one plan gives it, so that the files are looked up on
#'   disk once and not again for every script. `NULL` (default) looks them up.
#' @param plan_names optional: the names in `plan`, prepared for comparing.
#'   Given for the same reason as `plan_sources`. `NULL` (default) prepares
#'   them.
#'
#' @returns a data frame with one row per referenced path, columns `ref` (the
#'   path as written, or the full call text when `is_call`), `basename`,
#'   `matched` (logical, a plan file was found), `target` (its Psych-DS path,
#'   or NA), `ambiguous` (logical, several plan files matched and the study
#'   could not disambiguate), `n_candidates`, and `is_call` (logical, TRUE when
#'   `ref` is a whole `sprintf()`/`paste()`-family call rather than a literal
#'   path — see above), and `name_in_code` and `name_in_deposit` (both names when
#'   they differ, else NA). A reference with no exact match also matches the one
#'   plan file with the same extension and the same name apart from case, spaces
#'   and punctuation. Empty frame when the script references no files.
#' @export
#'
#' @examples
#' plan <- data.frame(
#'   file_name = c("demographics.csv", "scores.csv"),
#'   target_path = c("study-ex1/data/study-demographics_data.csv",
#'                   "study-ex1/data/study-scores_data.csv"),
#'   current_path = c("ex1/demographics.csv", "ex1/scores.csv")
#' )
#' code_text <- c('d <- read.csv("data/demographics.csv")')
#' repro_rewrite_paths(code_text, "ex1/analysis.R", plan)
repro_rewrite_paths <- function(code_text, file_name, plan, lang = "R",
                                structure_df = NULL, script_path = NULL,
                                plan_sources = NULL, plan_names = NULL) {
  empty <- data.frame(ref = character(0), basename = character(0),
                      matched = logical(0), target = character(0),
                      ambiguous = logical(0), n_candidates = integer(0),
                      is_call = logical(0))
  if (!lang %in% c("R", "Python") || is.null(code_text)) return(empty)
  if (is.null(plan) || nrow(plan) == 0 ||
      !all(c("file_name", "target_path") %in% names(plan))) return(empty)

  refs <- code_file_refs(code_text, lang)
  # A listed file's name held in a variable, as in f <- c("NetworkFunction.R")
  # and later source(f): the code_file_refs() scan only sees a name in the call.
  # Kept below only when it resolves to one file, so it adds no missing file and
  # no ambiguous reference.
  if (is.null(plan_names)) plan_names <- .repro_plan_names(plan)
  plan_base <- plan_names$base
  assigned <- setdiff(.repro_assigned_names(code_text, lang), refs)
  assigned <- assigned[tolower(basename(gsub("\\\\", "/", assigned))) %in% plan_base]
  refs <- c(refs, assigned)
  # Format-string calls (sprintf()/paste()/paste0()/file.path()) are a SEPARATE
  # source of references: code_file_refs() already returns their raw format
  # string as a "reference" too (it matches the quoted-filename pattern), so
  # basename-matching still finds the right plan row from the placeholder-laden
  # text alone — but rewriting must replace the WHOLE call, not that substring,
  # or the call's trailing arguments are orphaned (see .repro_format_call_refs()
  # roxygen for the concrete case this fixes). Build the call rows here and
  # drop their raw format string from `refs`, so each such reference is
  # represented exactly once, as a call row. R only (see this function's own
  # `lang` docs) — a Python reference built by an f-string/.format()/
  # os.path.join() call is left as a literal-only match attempt instead.
  call_refs <- if (identical(lang, "R")) .repro_format_call_refs(code_text) else
    data.frame(call_text = character(0), fmt = character(0),
               resolved = character(0), line = integer(0))
  # A format string that also stands in quotes outside such calls stays a
  # reference of its own: paste(dir, "x.csv", sep = "/") took "x.csv" out, and a
  # read.csv("x.csv") elsewhere in the script was not pointed to its file (#648).
  if (nrow(call_refs) > 0) {
    code_joined <- paste(code_text, collapse = "\n")
    n_quoted <- function(f, x) sum(vapply(c(paste0('"', f, '"'), paste0("'", f, "'")), function(q)
      sum(gregexpr(q, x, fixed = TRUE)[[1]] > 0), integer(1)))
    fmts <- unique(call_refs$fmt[!is.na(call_refs$fmt)])
    only_in_calls <- vapply(fmts, function(f)
      n_quoted(f, code_joined) <= sum(vapply(call_refs$call_text, function(ct) n_quoted(f, ct), integer(1))),
      logical(1))
    refs <- setdiff(refs, fmts[only_in_calls])
  }
  if (length(refs) == 0 && nrow(call_refs) == 0) return(empty)

  # Candidate plan files by basename. Only rows with a real (non-NA) target are
  # reachable in the release; NA-target rows (consumed archives) are not.
  has_target <- !is.na(plan$target_path) & nzchar(plan$target_path %||% "")

  # A converted row's ORIGINAL extension, so a reference naming that same
  # extension is known to want the original, not the CSV re-export.
  orig_target <- if ("original_target" %in% names(plan))
    plan$original_target else rep(NA_character_, nrow(plan))
  orig_ext <- plan_names$orig_ext

  # Pick the right column for a candidate row, given the reference's own
  # extension: the original when the reference names the pre-conversion
  # format, else the (possibly-CSV) target_path.
  pick_target <- function(cand_i, ref_e) {
    if (!is.na(orig_target[cand_i]) && nzchar(orig_target[cand_i]) &&
        nzchar(ref_e) && ref_e == orig_ext[cand_i]) orig_target[cand_i]
    else plan$target_path[cand_i]
  }

  # The script's own study group, for disambiguation.
  script_grp <- .data_group_from_path(file_name)

  # The one candidate a reference's own path names, among files with one name
  # (see .repro_path_named()).
  plan_current <- plan_names$current
  named_by_path <- function(cand, ref) cand[.repro_path_named(plan_current[cand], ref, script_path)]
  # the one candidate nearest the script, when nothing else tells (see .repro_nearest_copy())
  nearest <- function(cand) cand[.repro_nearest_copy(plan_current[cand], script_path, plan_current)]

  # Resolve each PLAN ROW's own on-disk source (see .repro_plan_sources()),
  # for the content-hash mirror collapsing below. Only built when
  # structure_df was supplied; NA everywhere otherwise (skips collapsing
  # entirely, same as before this was added).
  plan_source_path <- if (length(plan_sources) == nrow(plan)) plan_sources else
    if (!is.null(structure_df) &&
        all(c("file_name", "file_location") %in% names(structure_df)))
      .repro_plan_sources(plan, structure_df) else rep(NA_character_, nrow(plan))
  # Checksums only of the candidates that are compared, when they are compared,
  # and kept for the session (see .repro_md5()): all files of the plan were
  # hashed for every script, which in 10.1111/2041-210X.13798 (12064 files, 281
  # scripts) was 75% of a 34-minute check (#568).
  plan_hash <- rep(NA_character_, nrow(plan))
  hashed <- rep(FALSE, nrow(plan))
  hash_rows <- function(rows) {
    todo <- rows[!hashed[rows] & !is.na(plan_source_path[rows])]
    if (length(todo)) plan_hash[todo] <<- .repro_md5(plan_source_path[todo])
    hashed[rows] <<- TRUE
    plan_hash[rows]
  }

  # Collapse candidates that are BYTE-IDENTICAL mirrors of the same real file
  # into one representative before any target/group comparison runs — a
  # basename-mirror duplicate whose study-grouping happened to disagree with
  # its sibling mirrors is not genuine ambiguity (see this function's own
  # roxygen for the confirmed real case). A hash-less candidate (structure_df
  # not supplied, or its source unreadable) is never collapsed with anything
  # — it keeps comparing exactly as before.
  collapse_by_hash <- function(cand) {
    if (length(cand) < 2) return(cand)
    h <- hash_rows(cand)
    has_hash <- !is.na(h)
    if (sum(has_hash) < 2) return(cand)   # nothing to collapse
    keep <- cand[!has_hash]                # hash-less candidates: untouched
    for (grp_h in unique(h[has_hash])) {
      grp_cand <- cand[has_hash][h[has_hash] == grp_h]
      if (length(grp_cand) == 1) { keep <- c(keep, grp_cand); next }
      # Among byte-identical mirrors, prefer whichever group the MAJORITY
      # agree on (a lone dissenting mirror is the mis-grouped one); ties (incl.
      # all-NA groups) keep the first occurrence, same "do not guess further"
      # spirit as the rest of this function.
      grp_of <- .data_group_from_path(plan$target_path[grp_cand])
      # a tie keeps the first listed group, as the comment says: table()
      # sorts its names, so a tie went to the alphabetically first (U135)
      seen <- unique(grp_of[!is.na(grp_of)])
      counts <- tabulate(match(grp_of, seen), nbins = length(seen))
      rep_i <- if (length(seen) > 0) grp_cand[which(!is.na(grp_of) &
                grp_of == seen[which.max(counts)])[1]] else grp_cand[1]
      keep <- c(keep, rep_i)
    }
    keep
  }

  # A file spelled differently in the code than in the deposit, which repositories
  # such as Dryad can cause on deposit (relative cover.csv, relative_cover.csv):
  # the one plan row with the same extension and the same name apart from case,
  # spaces and punctuation. A piece of a name, a placeholder, a name built from a
  # variable or a file the script writes itself can look like another file, so
  # is not compared; a call row has already worked out what it can of its name.
  plan_key <- plan_names$key
  plan_ext <- plan_names$ext
  not_compared <- c(.repro_built_names(code_text, lang),
                    unlist(repro_file_io(list(script = code_text), lang)$writes))
  other_spelling <- function(base, literal = TRUE) {
    if ((literal && tolower(base) %in% not_compared) || grepl("^[._]|[%{}$*]", base) ||
        !nzchar(tools::file_ext(base))) return(integer(0))
    key <- .repro_name_key(base)
    if (!nzchar(key)) return(integer(0))
    cand <- collapse_by_hash(which(plan_key == key & plan_ext == tolower(tools::file_ext(base)) & has_target))
    if (length(unique(plan$target_path[cand])) == 1) cand[[1]] else integer(0)
  }

  # One reference to its plan file. `key` is the path to match: the reference
  # itself, or for a format-string call (see .repro_format_call_refs()) the
  # resolved literal when every placeholder resolved, else the raw format
  # string (its file name is literal, so its base name still finds the plan
  # row). `ref` is what the caller replaces: for a call the whole CALL TEXT,
  # not the format string.
  resolve <- function(ref, key, is_call, by_path = TRUE) {
    key_base <- tolower(basename(gsub("\\\\", "/", key)))
    key_ext <- tolower(tools::file_ext(key_base))
    row <- function(matched, target, ambiguous, n)
      data.frame(ref = ref, basename = key_base, matched = matched, target = target,
                 ambiguous = ambiguous, n_candidates = n, is_call = is_call)
    cand <- which(plan_base == key_base & has_target)
    # copies with the same content are one file; for a call they are not yet
    # taken together, as before the two copies of this code were joined
    if (!is_call) cand <- collapse_by_hash(cand)
    n <- length(cand)
    if (n == 0) {
      other <- other_spelling(key_base, literal = !is_call)
      if (length(other)) return(row(TRUE, pick_target(other, key_ext), FALSE, 1L))
      return(row(FALSE, NA_character_, FALSE, 0L))
    }
    if (n == 1) return(row(TRUE, pick_target(cand, key_ext), FALSE, 1L))
    # Several PLAN ROWS share the basename, but that is not necessarily several
    # possible TARGETS: the plan can list the same file more than once (e.g. it
    # is referenced from several places in the repository listing), and every
    # row still resolves to the identical Psych-DS path. That is not ambiguity —
    # disambiguating would be solving a problem that does not exist, and the
    # earlier code marked every such reference unresolved even though only one
    # answer was ever possible.
    cand_targets <- unique(vapply(cand, pick_target, character(1), ref_e = key_ext))
    if (length(cand_targets) == 1) return(row(TRUE, cand_targets, FALSE, n))
    own <- if (by_path) named_by_path(cand, key) else integer(0)
    if (length(own) == 1) return(row(TRUE, pick_target(own, key_ext), FALSE, n))
    # Several candidates share the basename AND disagree on target: disambiguate
    # by study group. Prefer the candidate whose target path is in the script's
    # study; failing that, whose target is in the study the reference path
    # itself names; failing that, the copy nearest the script.
    cand_grp <- .data_group_from_path(plan$target_path[cand])
    key_grp <- .data_group_from_path(key)
    pick <- integer(0)
    if (!is.na(script_grp)) pick <- cand[cand_grp == script_grp & !is.na(cand_grp)]
    if (length(pick) != 1 && !is.na(key_grp))
      pick <- cand[cand_grp == key_grp & !is.na(cand_grp)]
    if (length(pick) != 1) pick <- nearest(cand)
    # Still ambiguous: do not guess. Flagged for the report; the script is run
    # unmodified for this reference.
    if (length(pick) == 1) row(TRUE, pick_target(pick, key_ext), FALSE, n) else
      row(TRUE, NA_character_, TRUE, n)
  }
  rows <- lapply(seq_along(refs), function(i) resolve(refs[i], refs[i], FALSE))
  call_rows <- lapply(seq_len(nrow(call_refs)), function(i) {
    known <- !is.na(call_refs$resolved[i])
    resolve(call_refs$call_text[i], if (known) call_refs$resolved[i] else call_refs$fmt[i],
            TRUE, by_path = known)
  })

  out <- dplyr::bind_rows(c(rows, call_rows))
  # a name in a variable counts only when it resolves to one file
  out <- out[!(out$ref %in% assigned & !out$is_call & (!out$matched | out$ambiguous)), , drop = FALSE]

  # Where the name in the code is not the name in the deposit, both names, so the
  # report can tell the authors. Only the name's case counts here too, since that
  # fails on a case-sensitive system.
  in_code <- basename(gsub("\\\\", "/", out$ref))
  in_code[out$is_call] <- ifelse(!is.na(call_refs$resolved), basename(gsub("\\\\", "/", call_refs$resolved)),
                                 basename(gsub("\\\\", "/", call_refs$fmt)))[
    match(out$ref[out$is_call], call_refs$call_text)]
  listed <- ifelse(out$is_call & grepl("[%{}$*]", in_code), NA_character_,
                   plan$file_name[match(out$target, plan$target_path)])
  from_original <- is.na(listed) & !is.na(out$target) & !(out$is_call & grepl("[%{}$*]", in_code))
  listed[from_original] <- plan$file_name[match(out$target[from_original], orig_target)]
  listed <- basename(gsub("\\\\", "/", listed))
  differs <- !is.na(listed) & !out$ambiguous & listed != in_code
  # as.character(): ifelse() of no rows gives logical(0), and joining that script's
  # rows with another's names then stopped the module for the paper
  out$name_in_code <- as.character(ifelse(differs, in_code, NA_character_))
  out$name_in_deposit <- as.character(ifelse(differs, listed, NA_character_))
  # Whether the name stands in a call that joins it to a folder of the code's own
  # (file.path(dir, "x.csv"), os.path.join(base, "x.csv")): such a name is left
  # as written when the file's path ends in it (.repro_keep_working_refs()). A
  # bare name read directly, after setwd("./data") was taken out, is not
  # (10.1111/1365-2664.14633; #568).
  joined_text <- paste(code_text, collapse = "\n")
  join_calls <- "\\b(?:file\\.path|paste0?|os\\.path\\.join|here|Path|sprintf|glue|str_c)\\s*\\([^()\n]*?"
  out$in_join <- vapply(seq_len(nrow(out)), function(i) {
    if (isTRUE(out$is_call[i])) return(FALSE)
    # .regex_escape(), not a [...\\[\\]] class: without perl = TRUE that
    # class ends at its first "]" and escaped nothing, so a name with "\P" or
    # "\6" ("D:\AviaNZ\...\Primary_dataset", "%s\6.0") made an invalid pattern
    # and stopped the module for the paper (#597)
    q <- .regex_escape(out$ref[i])
    if (grepl(paste0(join_calls, "[\"']", q, "[\"']"), joined_text, perl = TRUE)) return(TRUE)
    # The name kept in a variable that such a call, or an f-string after a "/",
    # joins to a folder later: `datname <- "Fig_2"` with `paste("Data/", datname)`
    # became "Data/Data/Fig_2" in 10.1111/1365-2664.13539 (#568)
    assigned <- regmatches(joined_text, gregexpr(paste0(
      "(?m)^\\s*([A-Za-z_.][A-Za-z0-9_.]*)(?:\\[[^]\n]*\\])?\\s*(?:<-|=)\\s*[\"']", q, "[\"']"),
      joined_text, perl = TRUE))[[1]]
    vars <- unique(sub("^\\s*([A-Za-z_.][A-Za-z0-9_.]*).*$", "\\1", assigned))
    any(vapply(vars, function(v) {
      vq <- gsub(".", "\\.", v, fixed = TRUE)
      grepl(paste0(join_calls, "\\b", vq, "\\b"), joined_text, perl = TRUE) ||
        grepl(paste0("/\\{", vq, "\\}"), joined_text, perl = TRUE)
    }, logical(1)))
  }, logical(1))
  # Whether the path is the one argument of here(): it then counts from the folder
  # here() starts in, not from the folder the script runs from (see
  # .repro_keep_working_refs()).
  out$in_here <- vapply(seq_len(nrow(out)), function(i) {
    if (isTRUE(out$is_call[i])) return(FALSE)
    q <- .regex_escape(out$ref[i])
    grepl(paste0("\\bhere(?:::here)?\\s*\\(\\s*[\"']", q, "[\"']\\s*\\)"), joined_text, perl = TRUE)
  }, logical(1))
  out
}

# Which of several same-named files a reference means, by the path it gives. The
# file it names counted from the script's own folder, else from each folder above
# that, nearest first: a script often counts from the top of its project. Else the
# one file sharing the most of the reference's last folders, at least one, which
# also serves an absolute path from the author's computer. Case does not count.
# Returns an index into `paths`; none when that leaves no file or several, since
# the code is not guessed at.
.repro_path_named <- function(paths, ref, script_path = NULL) {
  paths <- tolower(gsub("\\\\", "/", paths))
  ref <- tolower(gsub("\\\\", "/", ref))
  if (!is.null(script_path) && !is.na(script_path) && nzchar(script_path)) {
    d <- dirname(tolower(gsub("\\\\", "/", script_path)))
    repeat {
      from_d <- .repro_norm_rel(if (d %in% c(".", "")) ref else file.path(d, ref))
      hit <- if (is.na(from_d)) integer(0) else which(paths == from_d)
      if (length(hit)) return(if (length(hit) == 1) hit else integer(0))
      if (d %in% c(".", "")) break
      d <- dirname(d)
    }
  }
  parts <- strsplit(ref, "/", fixed = TRUE)[[1]]
  parts <- parts[!parts %in% c("", ".", "..")]
  if (length(parts) < 2) return(integer(0))
  shared <- vapply(strsplit(paths, "/", fixed = TRUE), function(p) {
    n <- min(length(p), length(parts))
    if (n == 0 || anyNA(p)) return(0L)
    same <- rev(p)[seq_len(n)] == rev(parts)[seq_len(n)]
    if (all(same)) n else which(!same)[1] - 1L
  }, integer(1))
  best <- which(shared == max(shared))
  if (max(shared) >= 2 && length(best) == 1) best else integer(0)
}

# Which of several same-named files a script means, when neither the reference's
# path nor the study tells. A copy inside a folder with scripts of its own, which
# the script is not in, belongs to another project of the deposit: in
# 10.1111/1365-2656.13220 "R Code/1-Primary Analysis/DMS-NRSA-CA.Rmd" reads
# "NRSA-invertebrates.csv", which is in "Data/" and, with other content, in
# "NRSA-CA-QC/data/", next to "NRSA-CA-QC/R/" and its own scripts (#575, item 3).
# Of the copies left, the one whose folder shares the most folders from the top
# with the script's own folder, when that is one copy and at least one folder.
# `paths` are the candidates' paths, `all_paths` every path of the deposit, both
# as `script_path`. Returns an index into `paths`; none when that leaves no copy
# or several, since the code is not guessed at.
.repro_nearest_copy <- function(paths, script_path = NULL, all_paths = character(0)) {
  if (is.null(script_path) || length(script_path) != 1 || is.na(script_path) ||
      !nzchar(script_path) || length(paths) < 2 || anyNA(paths)) return(integer(0))
  norm <- function(p) sub("^(\\./|/)+", "", tolower(gsub("\\\\", "/", p)))
  paths <- norm(paths)
  script_dir <- dirname(norm(script_path))
  code <- norm(all_paths[!is.na(all_paths) &
                           grepl("\\.(r|rmd|qmd|py|ipynb|m|do|jl|sas|sps)$", all_paths, ignore.case = TRUE)])
  inside <- function(p, f) startsWith(p, paste0(f, "/"))
  other_project <- vapply(paths, function(p) {
    d <- dirname(p)
    while (!d %in% c(".", "")) {
      if (any(inside(code, d)) && !inside(paste0(script_dir, "/x"), d)) return(TRUE)
      d <- dirname(d)
    }
    FALSE
  }, logical(1), USE.NAMES = FALSE)
  keep <- which(!other_project)
  if (length(keep) == 1) return(keep)
  if (!length(keep)) return(integer(0))
  sd <- if (script_dir %in% c(".", "")) character(0) else strsplit(script_dir, "/", fixed = TRUE)[[1]]
  shared <- vapply(paths[keep], function(p) {
    d <- dirname(p)
    pd <- if (d %in% c(".", "")) character(0) else strsplit(d, "/", fixed = TRUE)[[1]]
    n <- min(length(pd), length(sd))
    if (n == 0) return(0L)
    same <- pd[seq_len(n)] == sd[seq_len(n)]
    if (all(same)) n else which(!same)[1] - 1L
  }, integer(1), USE.NAMES = FALSE)
  best <- keep[shared == max(shared)]
  if (max(shared) >= 1 && length(best) == 1) best else integer(0)
}

# Text assigned to a variable, alone or in c(): names a later call may read.
.repro_assigned_names <- function(code_text, lang = "R") {
  if (identical(lang, "Python")) {
    m <- regmatches(code_text, regexec("^\\s*[A-Za-z_][A-Za-z0-9_.]*\\s*=\\s*[\"']([^\"']+)[\"']\\s*(#.*)?$", code_text))
    return(unique(vapply(m[lengths(m) > 1], `[`, character(1), 2)))
  }
  ex <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
  found <- character(0)
  text_of <- function(x) {
    if (is.character(x) && length(x) == 1 && !is.na(x)) return(x)
    if (is.call(x) && identical(x[[1]], as.name("c"))) return(unlist(lapply(.repro_call_parts(x)[-1], text_of)))
    NULL
  }
  walk <- function(e) {
    if (is.name(e[[1]]) && as.character(e[[1]]) %in% c("<-", "=", "<<-") && length(e) == 3)
      found <<- c(found, text_of(e[[3]]))
    for (a in .repro_call_parts(e)) if (is.call(a)) walk(a)
  }
  for (e in ex) if (is.call(e)) walk(e)
  # parse() turns escapes such as "\302[\200-\237]" into the bytes themselves, which
  # need not be valid UTF-8 (a pattern for control characters in malariafwd's
  # params.R); gsub() and basename() then stopped the module with "input string 2
  # is invalid" (Lakens/medrxiv_metacheck#14). Such text names no file in a deposit.
  unique(found[nzchar(found) & validUTF8(found)])
}

# The parts of a call, without empty arguments: x[1, ] has one, and using it stops
# with "argument is missing, with no default".
.repro_call_parts <- function(e) {
  parts <- as.list(e)
  parts[!vapply(seq_along(parts), function(k) identical(parts[[k]], quote(expr = )), logical(1))]
}

# The names in a plan as repro_rewrite_paths() compares them, one element per
# row: worked out once for all scripts of a deposit, as doing it again for each
# of 1,583 scripts took 4 minutes with 44,182 files (#839). `base` is the file
# name in lower case, `key` and `ext` that name for comparing spellings and its
# extension, `current` the path in the deposit, and `orig_ext` the extension of
# a converted table's original.
.repro_plan_names <- function(plan) {
  n <- NROW(plan)
  if (!n || !"file_name" %in% names(plan)) return(NULL)
  base <- tolower(basename(gsub("\\\\", "/", plan$file_name)))
  orig <- if ("original_target" %in% names(plan)) plan$original_target else rep(NA_character_, n)
  list(base = base, key = .repro_name_key(base), ext = tolower(tools::file_ext(base)),
       current = if ("current_path" %in% names(plan))
         sub("^(\\./|/)+", "", gsub("\\\\", "/", plan$current_path)) else rep(NA_character_, n),
       orig_ext = tolower(tools::file_ext(orig)))
}

# A file name for comparing spellings: no extension, case, spaces or punctuation.
# A separator between two digits stays, so s1_2 and s12 remain different files.
# Not .repro_normalize_basename(), which removes leading numbers, so that
# 1_data.csv and 2_data.csv would count as one file.
.repro_name_key <- function(x) {
  x <- tolower(tools::file_path_sans_ext(iconv(x, "UTF-8", "UTF-8", sub = "")))
  x <- gsub("([0-9])[^[:alnum:]]+(?=[0-9])", "\\1|", x, perl = TRUE)
  gsub("[^[:alnum:]|]", "", x)
}

# File extensions of data, for saying that the deposit holds a data file in another
# format than the code reads: x.csv and x.html sharing a name is a coincidence.
.repro_data_exts <- c("csv", "tsv", "txt", "dat", "tab", "xls", "xlsx", "ods",
                      "rds", "rda", "rdata", "sav", "dta")

# The names a script reads under another spelling than the deposit's, one row per
# name, from repro_rewrite_paths() results (a named list, by script).
.repro_name_corrections <- function(rewrite_list) {
  rows <- lapply(names(rewrite_list), function(fn) {
    d <- rewrite_list[[fn]]
    if (is.null(d) || !nrow(d) || !"name_in_deposit" %in% names(d)) return(NULL)
    d <- unique(d[!is.na(d$name_in_deposit), c("name_in_code", "name_in_deposit"), drop = FALSE])
    if (!nrow(d)) return(NULL)
    data.frame(file_name = fn, name_in_code = d$name_in_code, name_in_deposit = d$name_in_deposit)
  })
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) return(data.frame(file_name = character(0), name_in_code = character(0),
                                    name_in_deposit = character(0)))
  out
}

# For `table`: a script's corrected names as text, NA when there are none.
.repro_names_corrected <- function(corrections, file_names) {
  vapply(file_names, function(fn) {
    d <- corrections[corrections$file_name == fn, , drop = FALSE]
    if (!nrow(d)) return(NA_character_)
    paste(sprintf("%s -> %s", d$name_in_code, d$name_in_deposit), collapse = "; ")
  }, character(1), USE.NAMES = FALSE)
}

# The report's note on these names, so authors can change their code; NULL if none.
.repro_name_report <- function(corrections, execute = FALSE) {
  n <- nrow(corrections)
  if (!n) return(NULL)
  c(sprintf(
    paste0("**%d file name%s in the code %s not the same as in the deposit**, in case, ",
           "spaces or punctuation, and exactly one file in the deposit fits. %s ",
           "this in a copy of the script so that it finds the file. The script itself ",
           "should be changed, because as written it does not find the file on every ",
           "system."),
    n, plural(n), plural(n, "is", "are"),
    if (isTRUE(execute)) "To run the code we corrected" else "To run the code we would correct"),
    scroll_table(data.frame(File = corrections$file_name,
                            `Name in the code` = corrections$name_in_code,
                            `Name in the deposit` = corrections$name_in_deposit,
                            check.names = FALSE), maxrows = 10))
}

# The rows of a repository listing (data_check's `structure`) that are not on
# disk but can be fetched: a file address, or an archive and the member in it.
# Not a file left out as a program's record (.repro_leave_out_records()).
.repro_fetchable <- function(structure_df) {
  if (is.null(structure_df) || !nrow(structure_df)) return(logical(0))
  loc <- structure_df$file_location %||% rep(NA_character_, nrow(structure_df))
  url <- structure_df$file_url %||% rep(NA_character_, nrow(structure_df))
  left_out <- structure_df$left_out %||% rep(NA_character_, nrow(structure_df))
  arc <- structure_df$archive_url %||% rep(NA_character_, nrow(structure_df))
  mem <- structure_df$archive_member %||% rep(NA_character_, nrow(structure_df))
  (is.na(loc) | !nzchar(loc)) & is.na(left_out) &
    ((!is.na(url) & nzchar(url)) | (!is.na(arc) & nzchar(arc) & !is.na(mem)))
}

# Before a run: the files the repository lists, but that were not downloaded,
# which the code names, by file name, or by extension in a pattern such as
# `list.files(pattern = "\\.wav$")` or `glob("*.tif")`, or by the folder they are
# in, in `list.files("data/raw")` (.repro_code_folders()). The first download
# leaves out the files no check reads from repositories that send files one by
# one (see .run_download_want()); a script that reads one gets it here (#568).
# A folder brings in no images, sound, video or documents: they must be named.
# A named file brings in those with the same name and another extension beside
# it, such as the parts of a shapefile, and a named folder such as
# "regions.gdb" all files in it.
# With `by_extension = FALSE` only names count: for the files of deposits that
# are not the paper's own (#648), where a pattern such as "\\.csv$" fetched all
# 1,327 files of another team's repository (10.1101/2026.11.02.26367118).
# A file the code names only where it saves a file is not fetched: it is made
# by the code (.repro_code_names()).
# Of many files that are only a program's records of its own runs, a few are
# fetched and the others left out (.repro_leave_out_records()).
# Of a group of similar tables only a sample is downloaded before
# (.run_download_want()). When the code lists files in any way, all are fetched
# here: a script would find the three of the sample and take them for all, which
# gives wrong results and no error. A script that names a table some other way
# stops on it, and gets it after the run.
.repro_named_files <- function(structure_df, code_text, by_extension = TRUE) {
  want <- .repro_fetchable(structure_df)
  if (!any(want) || !length(code_text)) return(want)
  base <- basename(gsub("\\\\", "/", .utf8_lines(structure_df$file_name)))
  repo <- as.character(structure_df$repo_url %||% rep("", length(base)))
  found <- .repro_code_name_hits(base[want], code_text, by_extension)
  named <- logical(length(base))
  named[want] <- found$by_name | found$by_extension
  if (any(want & !named) && .repro_lists_files(code_text)) {
    rows <- which(want & !named)
    named[rows[.is_sampled_kind(structure_df[rows, , drop = FALSE])]] <- TRUE
  }
  if (isTRUE(by_extension) && any(want & !named)) {
    path <- tolower(gsub("\\\\", "/", .utf8_lines(structure_df$file_path %||% structure_df$file_name)))
    # The other files of a data set kept in several: the code names "roads.shp"
    # and the reader opens roads.dbf and roads.shx beside it. Also when the
    # named file is on disk already, and only for files that are not media.
    media <- grepl(.media_file_re, base, ignore.case = TRUE)
    have <- !want & !is.na(structure_df$file_location %||% NA_character_)
    if (any(have)) {
      hits <- .repro_code_name_hits(base[have], code_text, by_extension)
      have[have] <- hits$by_name | hits$by_extension
    }
    set <- paste(repo, sub("[.][^/]*$", "", path), sep = "\r")
    named <- named | (want & !media & set %in% set[(named | have) & !media])
    dir <- paste0("/", ifelse(grepl("/", path, fixed = TRUE), sub("/[^/]*$", "", path), ""), "/")
    # A folder with an extension that the code names is one data set
    # (st_read("regions.gdb"), open_zarr("x.zarr"))
    parts <- unique(unlist(strsplit(unique(dir[want & !named]), "/", fixed = TRUE)))
    parts <- parts[grepl("[^.][.][a-z][a-z0-9]{1,7}$", parts) & !grepl("[.](zip|tar|gz|tgz)$", parts)]
    sets <- parts[.repro_code_names(parts, code_text, by_extension = FALSE)]
    in_folder <- function(f) want & !media & grepl(paste0("/", f, "/"), dir, fixed = TRUE)
    for (f in c(sets, .repro_code_folders(code_text, dir))) named <- named | in_folder(f)
  }
  want & named
}

# Of the files the code names (`named`, from .repro_named_files()), which are
# only a program's records of its own runs: logs, lists of files and checksums
# (.program_record()). Files of one repository with the same extension
# and the same name, or the same recurring words in their names
# (.similar_name_words()), make a group, in whatever folders they are. Of a
# group of `min_n` or more files that can be such a record (JSON, .log and
# checksum files), the first, middle and last by path are fetched, of those that
# are not empty; a group of only empty files is left out. When all three are such a record, of the same kind, the group is left
# out. Whenever this is not certain the group is fetched. `fetch(rows)` downloads
# the rows and gives their locations. The files of an archive are not looked at:
# they arrive together with the archive.
# Gives `structure_df`, with the location of the files that were fetched, and,
# when a group was left out, with the column `left_out`, a text that describes
# the group, NA for the other files. Such a file is not fetched later either
# (.repro_fetchable()), and a script that needs it is not run
# (.repro_needs_left_out()): with three of the files it could give wrong results.
# github.com/schminin/Ebola_data_Codex holds 1,037 files "events.jsonl", the log
# of an AI assistant (medrxiv 2026.12.22.26371140v1).
# (options(metacheck.sample_similar = FALSE) fetches every file)
.repro_leave_out_records <- function(structure_df, named, fetch, min_n = 10L) {
  if (!.sample_similar_on()) return(structure_df)
  base <- tolower(basename(gsub("\\\\", "/", .utf8_lines(structure_df$file_name))))
  member <- structure_df$archive_member %||% rep(NA_character_, length(base))
  rows <- which(named & is.na(member) & grepl(.program_record_re, base))
  if (length(rows) < min_n) return(structure_df)
  repo <- as.character(structure_df$repo_url %||% rep("", length(base)))
  groups <- list()
  for (same in split(rows, paste(repo[rows], tools::file_ext(base[rows]), sep = "\r"))) {
    copies <- table(base[same])
    many <- base[same] %in% names(copies)[copies >= min_n]
    groups <- c(groups, split(same[many], base[same][many]),
                if (any(!many)) split(same[!many], .similar_name_words(base[same][!many])))
  }
  groups <- unname(groups[lengths(groups) >= min_n])
  if (!length(groups)) return(structure_df)
  paths <- .utf8_lines(structure_df$file_path %||% structure_df$file_name)
  empty <- suppressWarnings(as.numeric(structure_df$file_size %||% rep(NA, length(base)))) %in% 0
  samples <- lapply(groups, function(g) {
    filled <- g[!empty[g]]
    if (length(filled)) .similar_sample(filled, paths[filled], max_dirs = 0L)
  })
  sampled <- unlist(samples)
  if (length(sampled)) structure_df$file_location[sampled] <- fetch(sampled)
  left_out <- rep(NA_character_, length(base))
  for (i in seq_along(groups)) {
    kind <- if (length(samples[[i]]))
      vapply(structure_df$file_location[samples[[i]]], .program_record, character(1)) else "empty"
    if (anyNA(kind) || length(unique(kind)) > 1L) next
    left_out[groups[[i]]] <- sprintf(
      "%s files such as %s, %s", format(length(groups[[i]]), big.mark = ","),
      basename(paths[c(samples[[i]], groups[[i]])[1]]),
      switch(kind[[1]], log = "logs that a program kept of its own run",
             "file list" = "lists of files that a program made",
             checksums = "checksums of other files", empty = "which are empty"))
  }
  if (any(!is.na(left_out))) {
    # a script must not find three files of a group, and take them for all
    structure_df$file_location[!is.na(left_out)] <- NA_character_
    structure_df$left_out <- left_out
  }
  structure_df
}

# The scripts that need files left out as a program's records
# (.repro_leave_out_records()): one row per script and group of files, as
# .repro_not_downloaded() gives them. A script needs a group when its code,
# without comments, names one of the files, lists the folder they are directly
# in, or reads all files with their extension when all of the repository's files
# with that extension were left out (`Path("data")` says nothing about the logs
# in data/agent-runs/1, nor does `glob("*.json")` when there are other JSON
# files). A script that then still stops on such a file is reported in the same
# way (.repro_not_downloaded()). `code_text_list` holds the text of each script
# of the language `lang`, by its name.
.repro_needs_left_out <- function(structure_df, code_text_list, lang) {
  none <- data.frame(script = character(0), file = character(0), size = numeric(0))
  left_out <- structure_df$left_out
  if (is.null(left_out) || all(is.na(left_out)) || !length(code_text_list)) return(none)
  rows <- which(!is.na(left_out))
  base <- basename(gsub("\\\\", "/", .utf8_lines(structure_df$file_name)))
  key <- paste(structure_df$repo_url %||% "", tolower(tools::file_ext(base)), sep = "\r")
  all_left_out <- !key[rows] %in% key[is.na(left_out)]
  path <- tolower(gsub("\\\\", "/", .utf8_lines(structure_df$file_path %||% structure_df$file_name)))[rows]
  dir <- paste0("/", ifelse(grepl("/", path, fixed = TRUE), sub("/[^/]*$", "", path), ""), "/")
  out <- lapply(names(code_text_list), function(script) {
    text <- as.character(code_text_list[[script]])
    text <- tryCatch(code_remove_comments(text, lang), error = function(e) text)
    if (!length(text)) return(NULL)
    hits <- .repro_code_name_hits(base[rows], text)
    need <- hits$by_name | (hits$by_extension & all_left_out)
    for (f in .repro_code_folders(text)) need <- need | endsWith(dir, paste0("/", f, "/"))
    if (any(need)) data.frame(script = script, file = unique(left_out[rows][need]), size = NA_real_)
  })
  do.call(rbind, c(list(none), out))
}

# Whether the code lists the files of a folder, or hands a whole folder to a
# function that reads all files in it, whichever folder that is
.repro_lists_files <- function(code_text) {
  any(grepl(paste0("\\b(list\\.files|list\\.dirs|list_files|dir_ls|dir_info|dir_map|dir_copy|dir|listdir|scandir|",
                   "walk|r?glob|iglob|iterdir|Sys\\.glob|read_dir|open_dataset|read_bulk|copytree|",
                   "datastore|tabularTextDatastore)\\s*\\("),
            .utf8_lines(code_text), perl = TRUE))
}

# The folders whose files the code lists, in lower case and without "./", "../"
# and a "/" at the end: "data/raw" of `list.files("data/raw")`,
# `os.listdir("../data/raw/")`, `glob("data/raw/*")`, `dir('data/raw')`. When
# the code lists a folder it keeps in a variable (`RAW = ROOT / "data" / "raw"`,
# `RAW.iterdir()`), every folder of the repository (`dirs`, as "/data/raw/")
# whose own name is a text in the code counts. The whole repository
# (`list.files()`) does not: a script that stops on a file for that reason gets
# the file after the run (.repro_fetch_unopened()).
.repro_code_folders <- function(code_text, dirs = character(0)) {
  call <- paste0("\\b(list\\.files|list\\.dirs|dir_ls|dir_info|dir|listdir|scandir|walk|i?glob|Path|",
                 "read_dir|Sys\\.glob)\\s*\\(\\s*(?:(?:path|paths)\\s*=\\s*)?",
                 "(?:(?:here::)?here\\(\\s*|(?:file|os)\\.path(?:\\.join)?\\(\\s*)?[rf]?(['\"])([^'\"]+)\\2")
  txt <- .utf8_lines(code_text)
  m <- regmatches(txt, gregexpr(call, txt, perl = TRUE))
  arg <- unlist(m)
  by_variable <- paste0("\\b(list\\.files|list\\.dirs|dir_ls|dir|listdir|scandir|walk|i?glob|Sys\\.glob)",
                        "\\s*\\(\\s*(?:path\\s*=\\s*)?[A-Za-z_][A-Za-z0-9_.]*\\s*[,)/]|",
                        "[.](iterdir|r?glob)\\s*\\(")
  in_text <- character(0)
  if (length(dirs) && any(grepl(by_variable, txt, perl = TRUE))) {
    dirs <- unique(gsub("^/+|/+$", "", dirs))
    dirs <- dirs[nzchar(dirs)]
    said <- unlist(regmatches(txt, gregexpr("(['\"])[^'\"\n]{1,200}\\1", txt, perl = TRUE)))
    said <- unique(unlist(strsplit(tolower(gsub("^.|.$", "", said)), "[/\\\\]+")))
    in_text <- dirs[basename(dirs) %in% said]
  }
  if (!length(arg)) return(in_text)
  arg <- tolower(gsub("\\\\+", "/", sub(".*?['\"]([^'\"]+)['\"]$", "\\1", arg, perl = TRUE)))
  # what a pattern asks for in the folder ("data/raw/*", "data/**/x*.json")
  arg <- sub("/?[^/]*[*?\\[{].*$", "", arg)
  arg <- gsub("^/+|/+$", "", gsub("(^|/)\\.{1,2}(?=/|$)", "", arg, perl = TRUE))
  # (a file in `Path("data/x.csv")` is found by its name)
  unique(c(arg[nzchar(arg) & !grepl("\\.[a-z][a-z0-9]{0,6}$", arg)], in_text))
}

# Which of the file names `base` the code `code_text` names, by file name, or,
# with `by_extension`, by extension in a pattern such as
# `list.files(pattern = "\\.wav$")` or `glob("*.tif")`, or in a name put together
# from parts: `paste0(id, ".mat")`, `f"{id}.npy"`, `sprintf("%03d.mat", id)`. A
# name counts only
# where the code does more than save a file by it (.repro_unsaved_code()):
# `ggsave("Figures/Figure6.png")` makes the figure, and of 930 MB of images and
# sound the code named in 164 preprints with code that was run, about 300 MB
# were such figures, which were downloaded before the run only to be made
# again by it. Used before a run (.repro_named_files()) and to choose the
# files to store (repo_files_to_store()).
.repro_code_names <- function(base, code_text, by_extension = TRUE) {
  hits <- .repro_code_name_hits(base, code_text, by_extension)
  hits$by_name | hits$by_extension
}
# The same, as list(by_name, by_extension)
.repro_code_name_hits <- function(base, code_text, by_extension = TRUE) {
  none <- rep(FALSE, length(base))
  if (!length(base) || !length(code_text)) return(list(by_name = none, by_extension = none))
  # bytes that are not UTF-8 stopped tolower() for the whole paper (#568)
  # (not tolower(): see .tolower_long())
  txt <- .tolower_long(paste(.repro_unsaved_code(.utf8_lines(code_text)), collapse = "\n"))
  base <- .tolower_long(base)
  ext <- ifelse(grepl("\\.", base), sub(".*\\.", "", base), "")
  # Only the files still to fetch are looked for, each name once, among the words
  # of the code: searching all of the code for every listed file took more than 4
  # minutes in 10.1111/2041-210X.13798, a software repository (#568). A name with
  # other characters than these is still searched for in the text.
  cand <- unique(base)
  words <- unique(strsplit(txt, "[^a-z0-9._+-]+")[[1]])
  # a name at the end of a sentence in a comment
  words <- unique(c(words, sub("[.]+$", "", words)))
  plain <- grepl("^[a-z0-9._+-]+$", cand)
  found <- cand[plain][cand[plain] %in% words]
  if (any(!plain)) found <- c(found, cand[!plain][vapply(cand[!plain], function(b)
    grepl(b, txt, fixed = TRUE), logical(1), USE.NAMES = FALSE)])
  by_name <- base %in% found
  # MATLAB's load('results') reads results.mat
  mat <- ext == "mat"
  if (any(mat)) {
    loaded <- regmatches(txt, gregexpr("\\bload[ (]+['\"]?[a-z0-9_./\\\\-]+", txt, perl = TRUE))[[1]]
    by_name <- by_name | (mat & sub("[.]mat$", "", base) %in% sub("^.*[^a-z0-9_.-]", "", loaded))
  }
  if (!isTRUE(by_extension)) return(list(by_name = by_name, by_extension = none))
  exts <- unique(ext[nzchar(ext)])
  # the extension is escaped: what follows the last dot of a name such as
  # "README (v1.2)" ("2)") made the pattern invalid
  ext_named <- exts[vapply(exts, function(e)
    grepl(paste0("(\\\\{1,2}\\.|\\*\\.|['\"]\\.|\\}\\.|%[0-9.]*[sdi]\\.)", .regex_escape(e), "\\b"),
          txt, perl = TRUE), logical(1))]
  list(by_name = by_name, by_extension = ext %in% ext_named)
}

# The calls by which code saves a file under a name it gives: the writes of
# .code_write_calls (R, Python, MATLAB, downloads included, which make the
# file they save), the graphics devices of R (as .repro_write_failed_folders()
# knows them), and other calls that save a figure, a table or a sound.
.repro_save_calls <- function() {
  c(unique(unlist(.code_write_calls)),
    "pdf", "png", "jpeg", "tiff", "bmp", "svg", "svglite", "cairo_pdf", "cairo_ps", "postscript",
    "dev\\.copy", "dev\\.print", "saveWidget", "save_as_image", "save_kable", "anim_save",
    "tmap_save", "audiowrite", "imsave")
}

# The lines of code `lines` without the calls that save a file
# (.repro_save_calls()): a call over several lines is taken as a whole
# (.code_open_calls()), as in repro_file_io(). A line that keeps a path in a
# variable is left out too when every other line that uses the variable saves
# a file: `fig <- paste0("Figure_", x, ".png")` before `ggsave(fig)`. Comments
# stay: a file name in a comment still counts, so that a mistake here costs a
# download, not a script that cannot run. A file read in the same line as a
# file is saved is not seen; a script that stops on it gets it after the run
# (.repro_fetch_unopened()). A line of more than 2,000 characters (compressed
# JavaScript, data written out in the code) stays as it is: following each
# call through such a line one character at a time took minutes for the 137 MB
# of code of psyarxiv an3yb_v2.
.repro_unsaved_code <- function(lines) {
  if (length(lines) < 1) return(lines)
  long <- nchar(lines, type = "bytes", allowNA = TRUE) > 2000L
  long[is.na(long)] <- TRUE
  kept_long <- lines[long]
  lines <- lines[!long]
  if (!length(lines)) return(kept_long)
  save_re <- paste0("\\b(", paste(.repro_save_calls(), collapse = "|"), ")\\s*\\(")
  open <- .code_open_calls(lines, save_re)
  units <- c(if (length(open$lines)) lines[-open$lines] else lines, open$calls)
  save <- grepl(save_re, units, perl = TRUE)
  lhs_re <- "^\\s*([A-Za-z_.][A-Za-z0-9_.]*)\\s*(<-|=)(?!=)"
  # (an assignment with a quoted file name or extension: ".png", "out/fig.svg")
  kept <- !save & grepl("['\"][^'\"]*\\.[A-Za-z0-9]{1,5}['\"]", units, perl = TRUE) &
    grepl(lhs_re, units, perl = TRUE)
  if (any(kept)) {
    var <- sub(paste0(lhs_re, ".*"), "\\1", units[kept], perl = TRUE)
    # only the lines that name one of the variables are split into words: all
    # 4.3 million lines of psyarxiv r8swx_v3 took 10 seconds
    others <- which(!kept)
    names_var <- unique(var)
    hit <- logical(length(others))
    for (part in split(names_var, ceiling(seq_along(names_var) / 200)))
      hit <- hit | grepl(paste0("(?<![A-Za-z0-9_.])(", paste(.regex_escape(part), collapse = "|"),
                                ")(?![A-Za-z0-9_.])"), units[others], perl = TRUE)
    others <- others[hit]
    words <- strsplit(units[others], "[^A-Za-z0-9_.]+")
    uses <- data.frame(unit = rep(others, lengths(words)), word = as.character(unlist(words)))
    uses <- uses[uses$word %in% var, , drop = FALSE]
    if (nrow(uses)) {
      only_saves <- tapply(save[uses$unit], uses$word, all)
      save[which(kept)[var %in% names(only_saves)[only_saves]]] <- TRUE
    }
  }
  c(units[!save], kept_long)
}

# The paths of the files in the sandbox, to see later which files the scripts
# wrote. Installed packages are not counted.
.repro_sandbox_names <- function(root) {
  f <- gsub("\\\\", "/", list.files(root, recursive = TRUE))
  # _lib is the R library (see the module), in the sandbox outside Docker
  f[!grepl("^(_r?lib|_pylib2?)/", f)]
}

# Before a script runs once more (see .repro_written_later()): a file it looked
# for in vain, which another script wrote during the run in another folder, is
# copied to where it looked. Authors often run every script from one folder, so a
# file saved by one is where the next looks; here each script runs from its own
# folder: in 10.1111/2041-210X.13923 "1_format/220520_format-datasets.R" saves
# Ha_daily.Rdata, and five scripts in "2_suit-corr/" and other folders load
# "Ha_daily.Rdata" (#568). Only when exactly one file of that name was written
# during the run. Returns the copies: script, file, from, to (from the top).
.repro_place_written <- function(later, results, run_tbl, root, before, after) {
  none <- data.frame(script = character(0), file = character(0), from = character(0), to = character(0))
  if (!length(later)) return(none)
  .repro_place_files(results, run_tbl, root, setdiff(after, before), later)
}

# Before a script runs once more: a file it looked for in vain, which the deposit
# holds in another folder, is copied to where it looked. A path built while the
# script runs cannot be rewritten: in 10.1111/1365-2656.13415
# file.path(local.directory, "data") gave "./data/HMSC_YXdata.csv", while Dryad,
# which keeps no folders, has the file at the top (#575, item 2). Only when one
# file of the deposit has that name, or all that do have the same content.
# `before` holds the sandbox's files before the run (.repro_sandbox_names()).
# When the deposit holds the whole path the script asked for under some folder
# (the script was run from the wrong folder), the top folder of that path is
# copied beside the script as well, up to `folder_cap` bytes: a loop over seven
# per-site folders stops on one file a pass, and five passes do not reach the
# end (#590). Returns the copies: script, file, from, to (from the top); a
# folder's `file`, `from` and `to` end in "/".
.repro_place_from_deposit <- function(results, run_tbl, root, before, folder_cap = 500 * 1024^2) {
  none <- data.frame(script = character(0), file = character(0), from = character(0), to = character(0))
  if (is.null(results) || !nrow(results) || !length(before)) return(none)
  .repro_place_files(results, run_tbl, root, before, NULL, same_content = TRUE, folder_cap = folder_cap)
}

# The copies of .repro_place_written() and .repro_place_from_deposit(): for each
# script that stopped on a file (only the files in `wanted[[script]]` when that
# is given), the one file of `pool` (paths from the top of `root`) with its name
# is copied to the path the error gives, counted from the folder the script runs
# in. Several files of that name count as one when `same_content` and they are
# identical. A path on the authors' computer, or one outside the sandbox, gets no copy.
# `folder_cap` (bytes, NULL for never) allows the whole top folder of the path to
# be copied too, when the deposit holds the whole path under one folder (see
# .repro_place_from_deposit()).
.repro_place_files <- function(results, run_tbl, root, pool, wanted = NULL, same_content = FALSE,
                               folder_cap = NULL) {
  none <- data.frame(script = character(0), file = character(0), from = character(0), to = character(0))
  if (is.null(results) || !nrow(results) || !length(pool) || is.null(run_tbl)) return(none)
  root_n <- gsub("\\\\", "/", normalizePath(root, mustWork = FALSE))
  # an existing folder, from the top of the sandbox ("." for the top); NA outside it
  rel_dir <- function(path) {
    p <- gsub("\\\\", "/", normalizePath(path, mustWork = FALSE))
    if (identical(tolower(p), tolower(root_n))) return(".")
    if (!startsWith(tolower(p), paste0(tolower(root_n), "/"))) return(NA_character_)
    substring(p, nchar(root_n) + 2)
  }
  pool_base <- tolower(basename(pool))
  scripts <- if (is.null(wanted)) results$file_name[results$outcome %in% "errored"] else names(wanted)
  rows <- list()
  for (s in scripts) {
    i <- match(s, results$file_name); k <- match(s, run_tbl$file_name)
    if (is.na(i) || is.na(k)) next
    paths <- .repro_unopened_files(paste(results$error[i], results$stderr[i]), full = TRUE)
    if (!is.null(wanted)) paths <- paths[tolower(basename(paths)) %in% tolower(wanted[[s]])]
    run_dir <- rel_dir(run_tbl$run_dir[k])
    for (p in unique(paths)) {
      # the path from the top of the sandbox; NA for one on the authors' own
      # computer, or one that leaves the sandbox
      to <- if (startsWith(p, "/sandbox/")) .repro_norm_rel(sub("^/sandbox/", "", p))
            else if (grepl("^(/|~|[A-Za-z]:)", p) || is.na(run_dir)) NA_character_
            else .repro_norm_rel(if (run_dir == ".") p else file.path(run_dir, p))
      if (is.na(to) || !nzchar(to)) next
      dest <- file.path(root, to)
      if (file.exists(dest)) next
      cand <- pool[pool_base == tolower(basename(p)) & file.exists(file.path(root, pool))]
      if (length(cand) > 1 && same_content &&
          length(unique(.repro_md5(file.path(root, cand)))) == 1) cand <- cand[1]
      # Of several that differ, the one in the folders the path names: the
      # deposit of 10.1111/1365-2745.14340 has popmap_Cm.txt in two folders, and
      # the script asked for output/ADMIXTURE/popmap/popmap_Cm.txt (#590). Only
      # when one matches more folders than every other, and at least one.
      if (length(cand) > 1) {
        depth <- .repro_path_tail_match(p, cand)
        best <- which(depth == max(depth))
        if (max(depth) >= 2 && length(best) == 1) cand <- cand[best]
      }
      if (length(cand) != 1) next
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      if (!isTRUE(file.copy(file.path(root, cand), dest))) next
      rows[[length(rows) + 1]] <- data.frame(script = s, file = basename(p), from = cand, to = to)
      # The deposit holds the whole path under one folder: the script's paths
      # start there, so the top folder of the path is copied beside the script
      # too (#590). Only a path of two parts or more, held whole (every part the
      # same), that `to` ends with as well (no ".." in it), and a folder under the cap.
      p_norm <- .repro_norm_rel(p)
      if (is.null(folder_cap) || is.na(p_norm)) next
      p_parts <- strsplit(p_norm, "/", fixed = TRUE)[[1]]
      if (length(p_parts) < 2 ||
          .repro_path_tail_match(p_norm, cand) < length(p_parts) ||
          !endsWith(tolower(to), tolower(p_norm))) next
      from_top <- paste0(substr(cand, 1, nchar(cand) - nchar(p_norm)), p_parts[1], "/")
      to_top <- paste0(substr(to, 1, nchar(to) - nchar(p_norm)), p_parts[1], "/")
      in_top <- pool[startsWith(tolower(pool), tolower(from_top)) & file.exists(file.path(root, pool))]
      sizes <- file.size(file.path(root, in_top))
      if (!length(in_top) || sum(sizes, na.rm = TRUE) > folder_cap) next
      to_in_top <- paste0(to_top, substring(in_top, nchar(from_top) + 1))
      new <- !file.exists(file.path(root, to_in_top))
      if (!any(new)) next
      for (d in unique(dirname(file.path(root, to_in_top[new]))))
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
      copied <- file.copy(file.path(root, in_top[new]), file.path(root, to_in_top[new]))
      if (any(copied))
        rows[[length(rows) + 1]] <- data.frame(script = s, file = paste0(p_parts[1], "/"), from = from_top, to = to_top)
    }
  }
  if (length(rows)) do.call(rbind, rows) else none
}

# For each path of `cand`, how many of its last parts (the file name and the
# folders above it) are the same as the last parts of `want`, without regard to
# capitals: 3 for "x/output/RAxML/popmap_HC.txt" against "output/RAxML/popmap_HC.txt".
.repro_path_tail_match <- function(want, cand) {
  w <- rev(strsplit(tolower(gsub("\\\\", "/", want)), "/", fixed = TRUE)[[1]])
  w <- w[nzchar(w) & w != "."]
  vapply(cand, function(cp) {
    c2 <- rev(strsplit(tolower(gsub("\\\\", "/", cp)), "/", fixed = TRUE)[[1]])
    c2 <- c2[nzchar(c2) & c2 != "."]
    k <- 0L
    while (k < min(length(w), length(c2)) && w[k + 1] == c2[k + 1]) k <- k + 1L
    k
  }, integer(1), USE.NAMES = FALSE)
}

# The folders a script's write stopped on, from its error (#591): a script
# writes into a folder that is not in the deposit (authors leave empty output
# folders out), and Metacheck could make it before the run only when it could
# see the path (a quoted path, or a folder in a variable of the same script),
# not when the path was built elsewhere: in a function of a sourced file
# (10.1111/1365-2664.14583, "cannot create file './outputs/...xlsx'") or inside
# here() (10.1111/1365-2664.14735, ggsave's "Cannot find directory
# '/sandbox/.../5_figs/final'"). Only a message of a write: "cannot create file",
# ggsave's "Cannot find directory", "cannot open (compressed) file" when the call
# that failed writes (a mode "w", "a" or "wb", pdf(), png(), save(), saveRDS(),
# sink(), write.csv(), ...), and Python's FileNotFoundError when the line it
# names writes (open(..., "w"), savefig(), to_csv(), ...). A file a script reads
# but does not find gives a message too, and is not a folder to make. Returns
# the folders as the message gives them.
.repro_write_failed_folders <- function(msg) {
  if (is.na(msg) || !nzchar(msg)) return(character(0))
  q <- paste0("['\"`", intToUtf8(c(8216L, 8217L)), "]")
  nq <- paste0("[^'\"`", intToUtf8(c(8216L, 8217L)), "\n]+")
  grab <- function(pat) {
    m <- regmatches(msg, gregexpr(pat, msg, perl = TRUE))[[1]]
    if (!length(m)) character(0) else sub(paste0(".*?", q, "(", nq, ")", q, ".*"), "\\1", m, perl = TRUE)
  }
  out <- c(dirname(grab(paste0("cannot create file ", q, nq, q))),
           grab(paste0("Cannot find directory ", q, nq, q)))
  calls <- regmatches(msg, gregexpr("Error in [^\n]*", msg, perl = TRUE))[[1]]
  writes_r <- paste0("[\"'](?:w|a|wb|ab|w\\+|a\\+)[\"']|",
                     "\\b(?:pdf|png|jpeg|jpg|tiff|bmp|svg|svglite|cairo_pdf|cairo_ps|postscript|sink|save|",
                     "saveRDS|ggsave|writeLines|writeBin|dev\\.copy|dev\\.print)\\s*\\(|",
                     "\\bwrite[A-Za-z_.]*\\s*\\(|\\bsaveWorkbook\\s*\\(")
  if (any(grepl(writes_r, calls, perl = TRUE)))
    out <- c(out, dirname(grab(paste0("cannot open (?:compressed )?file ", q, nq, q))))
  if (grepl("FileNotFoundError", msg, fixed = TRUE)) {
    lines <- trimws(strsplit(msg, "\n", fixed = TRUE)[[1]])
    code <- lines[!grepl("^(File |Traceback|FileNotFoundError|\\^|~)", lines) & nzchar(lines)]
    writes_py <- paste0("\\bopen\\s*\\([^)]*,\\s*(?:mode\\s*=\\s*)?[\"'][^\"']*[wax]|",
                        "\\.(?:savefig|to_csv|to_excel|to_parquet|to_pickle|to_json|to_feather|to_html|",
                        "to_latex|to_netcdf|write|save)\\s*\\(|\\bnp\\.(?:save|savez|savetxt)\\s*\\(|",
                        "\\b(?:savefig|imsave|imwrite)\\s*\\(")
    if (length(code) && grepl(writes_py, code[[length(code)]], perl = TRUE))
      out <- c(out, dirname(grab(paste0("No such file or directory: ", q, nq, q))))
  }
  out <- gsub("\\\\", "/", out)
  unique(out[nzchar(out) & !out %in% c(".", "/")])
}

# Before a script runs once more: the folders its writes stopped on are made,
# inside the sandbox only (see .repro_write_failed_folders()), counted from the
# folder the script runs in; a folder on the authors' computer is left. `seen`
# holds the folders made for each script before, which are not made again.
# Returns the folders made: script, folder (from the top of the sandbox).
.repro_make_failed_write_folders <- function(results, run_tbl, root, seen = list()) {
  none <- data.frame(script = character(0), folder = character(0))
  if (is.null(results) || !nrow(results) || is.null(run_tbl)) return(none)
  root_n <- gsub("\\\\", "/", normalizePath(root, mustWork = FALSE))
  rel_dir <- function(path) {
    p <- gsub("\\\\", "/", normalizePath(path, mustWork = FALSE))
    if (identical(tolower(p), tolower(root_n))) return(".")
    if (!startsWith(tolower(p), paste0(tolower(root_n), "/"))) return(NA_character_)
    substring(p, nchar(root_n) + 2)
  }
  rows <- list()
  # folders made here, for this or another script, now or in a pass before
  made_by_us <- unique(unlist(seen, use.names = FALSE))
  for (s in results$file_name[results$outcome %in% "errored"]) {
    i <- match(s, results$file_name); k <- match(s, run_tbl$file_name)
    if (is.na(i) || is.na(k)) next
    run_dir <- rel_dir(run_tbl$run_dir[k])
    for (d in .repro_write_failed_folders(paste(results$error[i], results$stderr[i]))) {
      to <- if (startsWith(d, "/sandbox/")) .repro_norm_rel(sub("^/sandbox/", "", d))
            else if (startsWith(tolower(d), paste0(tolower(root_n), "/"))) rel_dir(d)
            else if (grepl("^(/|~|[A-Za-z]:)", d) || is.na(run_dir)) NA_character_
            else .repro_norm_rel(if (run_dir == ".") d else file.path(run_dir, d))
      if (is.na(to) || !nzchar(to) || to == "." || to %in% seen[[s]]) next
      dest <- file.path(root, .portable_path(to))
      # A folder made for another script that stopped on it too: this script
      # runs once more as well. In 10.1111/1365-2664.14445 four figure scripts
      # stopped on "Figures/", which was made for the first, and the other
      # three were not run again (#590)
      if (dir.exists(dest)) {
        if (to %in% made_by_us) rows[[length(rows) + 1]] <- data.frame(script = s, folder = to)
        next
      }
      if (isTRUE(dir.create(dest, recursive = TRUE, showWarnings = FALSE))) {
        rows[[length(rows) + 1]] <- data.frame(script = s, folder = to)
        made_by_us <- c(made_by_us, to)
      }
    }
  }
  if (length(rows)) do.call(rbind, rows) else none
}

# The report's sentence on the folders made for scripts whose writes stopped on
# them (see .repro_make_failed_write_folders()).
.repro_folders_made_text <- function(made) {
  if (is.null(made) || !nrow(made)) return("")
  # one folder made for several scripts counts once (#590)
  n_s <- length(unique(made$script)); n <- length(unique(made$folder))
  sprintf(paste0(" **%s wrote into %s that the deposit does not have**, so we made %s and ran %s once more: %s. ",
                 "Keeping the (empty) output folders in the deposit, or making them in the code with ",
                 "`dir.create()`, solves this."),
          plural(n_s, "A script", sprintf("%d scripts", n_s)), plural(n, "a folder", sprintf("%d folders", n)),
          plural(n, "it", "them"), plural(n_s, "it", "them"),
          paste(sprintf("`%s` for `%s`", made$folder, made$script), collapse = "; "))
}

# The report's sentence on the files of the deposit copied to where a script
# looked for them (see .repro_place_from_deposit()).
.repro_placed_text <- function(placed) {
  if (is.null(placed) || !nrow(placed)) return("")
  folder <- endsWith(placed$to, "/")   # a whole folder, copied because the script's paths start in it
  n <- sum(!folder)
  what <- if (n) plural(n, "a file", sprintf("%d files", n)) else plural(sum(folder), "a folder", sprintf("%d folders", sum(folder)))
  sprintf(paste0(" **%s looked for %s in another folder than the deposit has %s**, so before ",
                 "running %s once more we copied %s there: %s. Building paths from the top of ",
                 "the project (as with `here::here()`), or keeping the folders the code expects, solves this."),
          plural(length(unique(placed$script)), "A script", sprintf("%d scripts", length(unique(placed$script)))),
          what, plural(max(n, 1), "it", "them"),
          plural(length(unique(placed$script)), "it", "them"), plural(max(n, 1), "it", "them"),
          paste(ifelse(folder, sprintf("the folder `%s` to `%s` for `%s`", placed$from, placed$to, placed$script),
                       sprintf("`%s` to `%s` for `%s`", placed$from, placed$to, placed$script)), collapse = "; "))
}

# After a run: the scripts that stopped on a file of a name a script wrote at a
# path that was not in the sandbox before the run (`before` and `after`, from
# .repro_sandbox_names()). A name built while a script runs, such as
# f"input{i}.txt", cannot be seen before, so the run order missed it: in
# 10.1111/2041-210X.13814 "analyse_results.py" ran before "create_inputs.py"
# (#568). Paths, not names, are compared, since the deposit can hold a file of
# the same name elsewhere (there in a zip's folder). Returns a named list:
# script -> the files it can now open.
.repro_written_later <- function(results, before, after) {
  new <- unique(tolower(basename(setdiff(after, before))))
  if (!length(new) || is.null(results) || !nrow(results)) return(list())
  stopped <- which(results$outcome %in% "errored")
  out <- lapply(stopped, function(i) {
    u <- .repro_unopened_files(paste(results$error[i], results$stderr[i]))
    unique(u[tolower(u) %in% new])     # the name as the error gives it
  })
  names(out) <- results$file_name[stopped]
  out[lengths(out) > 0]
}

# The report's sentence on the scripts run once more after a later script wrote the
# file they stopped on (see .repro_written_later()); `ran_ok` names the scripts that
# then ran to the end.
.repro_written_later_text <- function(later, ran_ok = character(0), placed = NULL) {
  if (!length(later)) return("")
  n <- length(later)
  ok <- intersect(names(later), ran_ok)
  copied <- if (!is.null(placed) && nrow(placed)) sprintf(paste0(
    " %s in another folder than where the script looked, so before that run we copied ",
    "%s there: %s. The scripts assume they all run from one folder; saying which, or ",
    "building paths from the top of the project (as with `here::here()`), solves this."),
    plural(nrow(placed), "One file was written", sprintf("%d files were written", nrow(placed))),
    plural(nrow(placed), "it", "them"),
    paste(sprintf("`%s` to `%s` for `%s`", placed$from, placed$to, placed$script), collapse = "; ")) else ""
  sprintf(paste0(" **%d %s on a file another script writes**, so %s run once more after ",
                 "the other scripts: %s.%s%s Which script must run first can ",
                 "be stated in a README, or shown by numbering the file names (01_, 02_)."),
          n, plural(n, "script stopped", "scripts stopped"),
          plural(n, "it was", "they were"),
          paste(sprintf("`%s` (%s)", names(later), vapply(later, paste, character(1), collapse = ", ")),
                collapse = "; "),
          copied,
          if (length(ok)) sprintf(" Then %s ran to the end: %s.", plural(length(ok), "this one", "these"),
                                  paste(sprintf("`%s`", ok), collapse = ", ")) else "")
}

# After a run: the names of the files scripts could not open, from their errors;
# with `full = TRUE` the paths as the errors give them.
.repro_unopened_files <- function(msgs, full = FALSE) {
  # also sf's 'Cannot open "x.shp"' and terra's 'file does not exist: x.tif' (#575, item 2)
  # and the curly quotes R uses in a UTF-8 locale: readxl's "`path` does not exist: '~/...'"
  q <- "['\"\u2018\u2019]"; nq <- "[^'\"\u2018\u2019\n]"
  pat <- paste0("(?:cannot open (?:compressed )?file|No such file or directory:?|does not exist)",
                nq, "*", q, "(", nq, "+)", q, "|", q, "(", nq, "+)", q, ":? No such file|",
                q, "(", nq, "+)", q, " does not exist",
                "|Cannot open ", q, "(", nq, "+)", q, "|file does not exist: ([^\\s'\"]+)",
                # "Data file not found: ../data/x.csv", Rcpp's "file not found: 'x.cpp'",
                # h5py's "unable to open file: name = 'x.h5'", ggsave's "Cannot find
                # directory `x`", a FileNotFoundError with only a path (#648)
                "|[Ff]ile not found:? *", q, "?([^\\s'\"\u2018\u2019(]+[./][^\\s'\"\u2018\u2019(]*)",
                "|unable to open file[^\n]*?name = ", q, "(", nq, "+)", q,
                "|[Cc]annot find (?:the )?(?:file|directory|folder) [`'\"\u2018](", nq, "+?)[`'\"\u2019]",
                "|FileNotFoundError: (?!\\[Errno)([^\\s'\"]+[./][^\\s'\"]*)")
  out <- unlist(lapply(.utf8_lines(msgs[!is.na(msgs)]), function(m) {
    k <- regmatches(m, gregexpr(pat, m, perl = TRUE))[[1]]
    vapply(k, function(x) { g <- regmatches(x, regexec(pat, x, perl = TRUE))[[1]][-1]; g[nzchar(g)][1] },
           character(1), USE.NAMES = FALSE)
  }))
  out <- gsub("\\\\", "/", out[!is.na(out)])
  unique(if (full) out else basename(out))
}

# The scripts that stopped on a file the repository lists but that was not
# downloaded, such as one over the size limit: one row per script and file
# (#568). Such a script was not tried, so it says nothing about the code. A file
# is matched by its name and the folder above it, as far as the error gives
# them; when a downloaded file matches as well, the script may have looked in
# the wrong place, and it stays a failure.
.repro_not_downloaded <- function(run_results, structure_df) {
  none <- data.frame(script = character(0), file = character(0), size = numeric(0))
  if (is.null(run_results) || !nrow(run_results) || is.null(structure_df) || !nrow(structure_df))
    return(none)
  loc <- structure_df$file_location %||% rep(NA_character_, nrow(structure_df))
  absent <- is.na(loc) | !nzchar(loc)
  if (!any(absent)) return(none)
  listed <- .utf8_lines(structure_df$file_path %||% structure_df$file_name)
  listed[is.na(listed)] <- .utf8_lines(structure_df$file_name)[is.na(listed)]
  parts <- function(p) { x <- strsplit(tolower(p), "/", fixed = TRUE)[[1]]; x[nzchar(x) & !x %in% c(".", "..")] }
  listed_parts <- lapply(gsub("\\\\", "/", listed), parts)
  ends_with <- function(lp, up) length(lp) >= length(up) && identical(utils::tail(lp, length(up)), up)
  size <- suppressWarnings(as.numeric(structure_df$file_size %||% rep(NA, nrow(structure_df))))
  left_out <- structure_df$left_out %||% rep(NA_character_, nrow(structure_df))
  rows <- lapply(which(run_results$outcome %in% "errored"), function(i) {
    unopened <- .repro_unopened_files(paste(run_results$error[i], run_results$stderr[i]), full = TRUE)
    hits <- unlist(lapply(unopened, function(u) {
      up <- utils::tail(parts(u), 2)
      if (!length(up)) return(integer(0))
      m <- vapply(listed_parts, ends_with, logical(1), up = up)
      if (any(m & !absent)) integer(0) else which(m & absent)
    }))
    if (!length(hits)) return(NULL)
    hits <- unique(hits)
    # a group of files left out as a program's records is named once
    file <- dplyr::coalesce(left_out[hits], listed[hits])
    data.frame(script = run_results$file_name[i], file = file,
               size = ifelse(is.na(left_out[hits]), size[hits], NA))[!duplicated(file), ]
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) none else out
}

# The report's sentence on scripts that could not be tried, naming each file
# and, when it was over the limit, its size.
.repro_not_downloaded_text <- function(nd, max_file_size = 100) {
  if (is.null(nd) || !nrow(nd)) return(NULL)
  n <- length(unique(nd$script))
  files <- nd[!duplicated(nd$file), , drop = FALSE]
  too_large <- !is.na(files$size) & files$size > max_file_size * 1024^2
  desc <- ifelse(too_large, sprintf("%s (%s MB)", files$file, .repro_mb(files$size)), files$file)
  sprintf(paste0(" **%d script%s could not be tried, because a file %s need%s was not downloaded**: %s. ",
                 "%s not counted as %s that did not reproduce. The file%s: %s%s."),
          n, plural(n), plural(n, "it", "they"), plural(n, "s", ""),
          paste(unique(nd$script), collapse = ", "),
          plural(n, "It is", "They are"), plural(n, "a script", "scripts"),
          plural(nrow(files)), paste(desc, collapse = ", "),
          if (any(too_large)) sprintf("; files over %s MB are not downloaded", max_file_size) else "")
}

# Fetch rows `rows` of a repository listing with download_repo_files(), within
# the module's own size limits; returns the listing with the locations filled in.
.repro_fetch_files <- function(structure_df, rows, max_file_size = 100, max_download_size = 500,
                               cache = FALSE, skip_on_api_limit = FALSE) {
  if (!any(rows)) return(structure_df)
  # downloaded under the path in the deposit, where the cache keeps it, not
  # where unpacking its archive puts it in the run (#648)
  # The whole listing, under the same paths, gives the file counts and the
  # choice of files for the budget (#699)
  listing <- structure_df
  if ("file_path_deposit" %in% names(listing))
    listing$file_path <- dplyr::coalesce(as.character(listing$file_path_deposit),
                                         as.character(listing$file_path))
  want <- listing[rows, , drop = FALSE]
  dl <- tryCatch(download_repo_files(want,
                                     max_file_size = max_file_size,
                                     max_download_size = max_download_size,
                                     repo_listing = listing,
                                     cache = cache, skip_on_api_limit = skip_on_api_limit),
                 error = function(e) NULL)
  if (!is.null(dl)) structure_df$file_location[rows] <- dl$file_location
  structure_df
}

# The report's sentence on the paths that do not work in the repository as
# deposited and were pointed to the file (#568), so authors can change their code: an
# absolute path on their computer, a path from another folder, or a file that is
# elsewhere in the repository (see .repro_keep_working_refs()). One string, since
# the module adds sentences to it. `rewrite_list` holds a repro_rewrite_paths()
# result per script, named by script.
# `absent` holds the names the code reads that the repository does not hold
# (the module's unresolved references, which leave out names the code builds
# and files other scripts write).
.repro_path_fix_text <- function(rewrite_list, execute = FALSE, absent = character(0)) {
  fixes <- do.call(rbind, lapply(names(rewrite_list), function(f) {
    d <- rewrite_list[[f]]
    if (!nrow(d)) return(NULL)
    ok <- d$matched %in% TRUE & !(d$ambiguous %in% TRUE) & !(d$as_written %in% TRUE) &
      !is.na(d$target) & d$target != d$ref
    if (!any(ok)) return(NULL)
    data.frame(file = f, ref = d$ref[ok], target = d$target[ok])
  }))
  n <- NROW(fixes)
  # paths to files the deposit does not hold: "every data path works" was said
  # of reports whose scripts then stopped on missing files (#648, K8f)
  absent <- unique(absent[!is.na(absent) & nzchar(absent)])
  if (!n && length(absent))
    return(sprintf(paste0("The data paths in the code to files the repository holds work as deposited, but %d ",
                          "path%s name%s a file the repository does not hold: %s%s."),
                   length(absent), plural(length(absent)), plural(length(absent), "s", ""),
                   paste(sprintf("`%s`", utils::head(absent, 10)), collapse = ", "),
                   if (length(absent) > 10) sprintf(", and %d more", length(absent) - 10) else ""))
  if (!n) return("Every data path in the code works in the repository as deposited.")
  shown <- utils::head(fixes, 10)
  sprintf(paste0("**%d data path%s in the code %s not work in the repository as deposited.** ",
                 "%s %s to where the file is, so the code could run: %s%s. ",
                 "The code should be changed, because as written it does not find %s."),
          n, plural(n), plural(n, "does", "do"),
          if (isTRUE(execute)) "We pointed" else "We would point", plural(n, "it", "them"),
          paste(sprintf("`%s` to `%s` (in %s)", shown$ref, shown$target, shown$file), collapse = "; "),
          if (n > 10) sprintf(", and %d more", n - 10) else "",
          plural(n, "the file", "these files"))
}

