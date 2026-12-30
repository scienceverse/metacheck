# Groups of similar files, of which only a sample is opened (#864).
#
# A deposit can hold hundreds of files of one kind: one per participant, per
# session or per trial block. Opening each to see what it holds costs a
# request each, and on the OSF's file server a request costs about 2 seconds:
# the OSF project of PsyArXiv preprint 9msby_v3 holds 744 zips, each with one
# eye-tracking recording (l1_155.edf.zip, ...), and repo_check spent about 25
# minutes reading the end of every one of them (verified 2026-12-15), before
# code_check and data_check started. data_check downloaded the 582 csv files
# of zg7tv_v3 one by one, and the OSF refused 389 of the requests for coming
# too fast (HTTP 429).
#
# Files are similar when they are in the same repository, the same OSF
# component (`osf_node`, when the listing has it) and the same folder, have
# the same extension -- for an archive also the extension before it, so
# "l1_1.edf.zip" and "l1_1.asc.zip" make two groups -- and a size within a
# factor `size_factor` of the group's median. A group needs at least `min_n`
# files. Of each group a sample is opened (the first, middle and last file by
# path); when the sample agrees, the other files are taken to hold the same
# and are not opened.
#
# The folder is first the top folder (the first part of `file_path`), so that
# the files of a deposit with one folder per participant make one group. When
# that sample disagrees, the group is split by the folder each file is in, and
# each folder of at least `min_n` such files is sampled on its own: a top
# folder "fits" with subfolders that each hold a summary and a subjects table
# per study disagrees as a whole (bjnma_v1), while its subfolders may agree.
# What "agrees" means depends on what is read: .zip_sample_similar() for zips
# (repo_check), .data_sample_similar() for data files (data_check).

# The extension that groups a file: the last one, and for a name with two
# (such as "x.edf.zip") the one before it too, when that one is short enough
# to be an extension (letters and digits, at most 5).
.similar_ext <- function(name) {
  n <- tolower(basename(as.character(name %||% character(0))))
  n[is.na(n)] <- ""
  ext <- tools::file_ext(n)
  inner <- tools::file_ext(tools::file_path_sans_ext(n))
  two <- nzchar(ext) & grepl("^[a-z0-9]{1,5}$", inner)
  ifelse(two, paste(inner, ext, sep = "."), ext)
}

# Group number for each row of `files` (NA for a row in no group). Only the
# rows in `rows` are grouped. `files` needs file_name and file_size, and is
# grouped further by repo_url, osf_node and folder of file_path where it has
# them: the top folder (`folder = "top"`) or the folder the file is in
# (`folder = "dir"`).
.similar_groups <- function(files, rows = seq_len(nrow(files)),
                            min_n = 10L, size_factor = 3, folder = c("top", "dir")) {
  folder <- match.arg(folder)
  out <- rep(NA_integer_, nrow(files))
  if (!length(rows)) return(out)
  col <- function(x) {
    v <- if (x %in% names(files)) as.character(files[[x]][rows]) else rep(NA_character_, length(rows))
    v[is.na(v)] <- ""
    v
  }
  path <- sub("^/+", "", col("file_path"))
  has_dir <- grepl("/", path, fixed = TRUE)
  where <- if (folder == "top") ifelse(has_dir, sub("/.*$", "", path), "")
           else ifelse(has_dir, sub("/[^/]*$", "", path), "")
  ext <- .similar_ext(col("file_name"))
  key <- paste(col("repo_url"), col("osf_node"), where, ext, sep = "\r")
  size <- suppressWarnings(as.numeric(files$file_size[rows]))
  name <- col("file_name")
  g <- 0L
  for (k in unique(key[nzchar(ext)])) {
    i <- which(key == k)
    if (length(i) < min_n) next
    med <- stats::median(size[i], na.rm = TRUE)
    if (!is.finite(med) || med <= 0) next
    ok <- is.finite(size[i]) & size[i] >= med / size_factor & size[i] <= med * size_factor
    if (sum(ok) < min_n) next
    i <- i[ok]
    # files named with other words are other files, see .similar_name_words()
    words <- .similar_name_words(name[i])
    for (w in unique(words)) {
      j <- i[words == w]
      if (length(j) < min_n) next
      g <- g + 1L
      out[rows[j]] <- g
    }
  }
  out
}

# Which of the rows `rows` of `files` are in a group of which .similar_plan()
# opens a sample: by top folder, or by the folder each file is in
.in_similar_group <- function(files, rows) {
  if (length(rows) < 10L) return(rep(FALSE, length(rows)))
  !is.na(.similar_groups(files, rows, folder = "top")[rows]) |
    !is.na(.similar_groups(files, rows, folder = "dir")[rows])
}

# The files of a listing that data_check samples when there are many: tables of
# data, and text files, which can hold one (.data_sample_similar())
.is_sampled_kind <- function(files) {
  name <- as.character(files$file_name %||% basename(files$file_path))
  type <- files$data_type %||% data_classify_files(name, files$file_path %||% name, group = files$repo_url)
  format <- files$data_format %||% data_format(tolower(tools::file_ext(name)))
  ((type %in% "data" & format %in% "tabular") | grepl("[.](txt|iqdat)$", name, ignore.case = TRUE)) &
    !.is_readable_archive(name)
}

# The words that recur in the names of a group of files, one text per file.
# A folder can hold different tables side by side, told apart only by their
# names: "..._optimal.csv" beside "..._error_util.csv" (tzfsq_v4), or
# "201_alone_peaks_corrected.csv" beside "207_alone_sound_hr_long.csv"
# (5xtjq_v1); a sample of 3 from such a folder can by chance hold one kind
# only. Files are therefore grouped further by the words (runs of 2 or more
# letters) of their names that occur in at least a quarter of the group's
# names and in at least 2 of them. A word in only a few names, such as a
# participant code ("participantAP492", "654f39d42ccb9fe00c46be78"), does
# not split the group. A word counts wherever it stands in a name, also run
# together with the letters of a code ("participantfa3e..."), which would
# otherwise split names whose code starts with a letter from those whose
# code starts with a digit. A word of 2 letters counts only where it stands
# on its own, as 2 letters recur by chance inside such codes.
.similar_name_words <- function(name) {
  stem <- tolower(tools::file_path_sans_ext(tools::file_path_sans_ext(basename(name))))
  toks <- lapply(regmatches(stem, gregexpr("[a-z]{2,}", stem)), unique)
  # words standing on their own in at least 2 names
  n_alone <- table(unlist(toks))
  cand <- names(n_alone)[n_alone >= 2]
  if (!length(cand)) return(rep("", length(name)))
  # a word of 2 letters counts only where it stands on its own: as part of
  # a code of letters and digits, 2 letters such as "ee" recur by chance
  has <- vapply(cand, function(w) {
    if (nchar(w) >= 3) grepl(w, stem, fixed = TRUE)
    else vapply(toks, function(t) w %in% t, logical(1))
  }, logical(length(stem)))
  if (!is.matrix(has)) has <- matrix(has, nrow = length(stem), dimnames = list(NULL, cand))
  common <- colSums(has) >= max(2, length(name) / 4)
  if (!any(common)) return(rep("", length(name)))
  has <- has[, common, drop = FALSE]
  apply(has, 1, function(r) paste(sort(colnames(has)[r]), collapse = " "))
}

# Whether files are opened by a sample (TRUE, the default). Set
# options(metacheck.sample_similar = FALSE) to open every file, as before
# #864.
.sample_similar_on <- function() isTRUE(getOption("metacheck.sample_similar", TRUE))

# The rows of a group to open: the first, middle and last by path (`k` of
# them, spread evenly), so a sample is the same on every run. A group that
# spans several folders (a top folder with subfolders) also opens the first
# file of each of up to `max_dirs` of its folders, spread evenly: in
# jnpgc_v2, "population_estimates_480.rds" in a folder per task differed
# between the tasks, while 3 files happened to agree.
.similar_sample <- function(idx, paths, k = 3L, max_dirs = 10L) {
  ord <- order(paths)
  o <- idx[ord]
  smp <- o[unique(round(seq(1, length(o), length.out = min(k, length(o)))))]
  dirs <- dirname(paths[ord])
  ud <- unique(dirs)
  if (length(ud) > 1L) {
    pick <- ud[unique(round(seq(1, length(ud), length.out = min(max_dirs, length(ud)))))]
    smp <- c(smp, o[match(pick, dirs)])
  }
  unique(smp)
}

# The sampling itself, for zips and data files alike. `read_sigs(idx)` opens
# the files of rows idx and returns what each holds as one text (its
# "signature"), NA for a file that could not be opened or must not be taken
# from a sample; a row is opened at most once. Returns, for each row of
# `files`, the row of the sampled file it is taken to be like (NA for a file
# that is opened, or in no group).
.similar_plan <- function(files, rows, read_sigs, min_n = 10L, k = 3L) {
  out <- rep(NA_integer_, nrow(files))
  sigs <- rep(NA_character_, nrow(files))
  opened <- rep(FALSE, nrow(files))
  paths <- dplyr::coalesce(as.character(files$file_path), as.character(files$file_name))
  sig_of <- function(idx) {
    new <- idx[!opened[idx]]
    if (length(new)) {
      s <- tryCatch(read_sigs(new), error = function(e) rep(NA_character_, length(new)))
      sigs[new] <<- s
      opened[new] <<- TRUE
    }
    sigs[idx]
  }
  try_groups <- function(rows, folder) {
    grp <- .similar_groups(files, rows, min_n = min_n, folder = folder)
    for (g in unique(stats::na.omit(grp))) {
      idx <- which(grp %in% g)
      smp <- .similar_sample(idx, paths[idx], k = k)
      s <- sig_of(smp)
      if (!anyNA(s) && length(unique(s)) == 1L) {
        out[setdiff(idx, smp)] <<- smp[[1]]
      } else if (folder == "top") {
        try_groups(idx, "dir")
      }
    }
  }
  try_groups(rows, "top")
  out
}

# For the zips in `rows` of `files`: which ones need not be opened, because a
# sample of their group was opened and agreed (repo_check). `peek(i)` opens
# the zip of row i and returns zip_peek()'s listing or NULL; zip_peek() keeps
# the sampled zips' listings in memory (.zip_peek_cache), so opening them
# again later costs nothing. `src` is each row's address as zip_peek() gets
# it.
#
# The sampled zips agree when each was read and they hold the same number of
# files with the same extensions, and every file in them has one and the same
# type (data_classify_files(), so all data, for example), none of them code
# or a zip: code_check takes the code files out of each zip by name, and a
# zip inside a zip is opened in turn, so neither can be taken from a sample.
#
# Returns a character vector, one per row of `files`: for a zip that is not
# opened, the address of the first sampled zip of its group (stored as the
# table's `similar_to`, which code_check and data_check read); NA otherwise.
.zip_sample_similar <- function(files, rows, src, peek, min_n = 10L, k = 3L) {
  read_sigs <- function(idx) vapply(idx, function(i) {
    p <- tryCatch(peek(i), error = function(e) NULL)
    if (is.null(p) || !NROW(p)) return(NA_character_)
    nm <- basename(p$name)
    if (any(!is.na(code_lang(nm)) | .is_zip(nm))) return(NA_character_)
    type <- unique(data_classify_files(nm))
    if (length(type) != 1L) return(NA_character_)
    paste0(length(nm), "|", type, "|",
           paste(sort(unique(tolower(tools::file_ext(nm)))), collapse = ","))
  }, character(1))
  like <- .similar_plan(files, rows, read_sigs, min_n = min_n, k = k)
  out <- rep(NA_character_, nrow(files))
  out[!is.na(like)] <- src[like[!is.na(like)]]
  out
}

# What a data file holds, as far as data_check's reading goes: whether it is
# JSON written as text, whether it is a trial-level export (E-Prime,
# Inquisit, ...), its sheets, and the names of its columns in order. NA for a
# file that cannot be read as a table, so that a sample with such a file is
# never trusted.
.data_file_signature <- function(path) {
  if (is.na(path) || !nzchar(path) || !file.exists(path)) return(NA_character_)
  json <- isTRUE(tryCatch(.text_holds_json(path), error = function(e) FALSE))
  trial <- isTRUE(tryCatch(.bh_is_trial_level_file(path), error = function(e) FALSE))
  df <- tryCatch(suppressWarnings(data_read_head(path, n_rows = 5)), error = function(e) NULL)
  if (!is.data.frame(df) || !ncol(df)) return(NA_character_)
  sheets <- tryCatch(.data_file_sheets(path), error = function(e) NULL)
  paste(json, trial, paste(sheets, collapse = "\t"), paste(names(df), collapse = "\t"),
        sep = "\n")
}

# What a downloaded archive (a zip, or a single compressed file such as
# .json.gz) holds, as far as data_check goes (#864): it is unpacked as
# data_check unpacks it (.expand_zip() or .expand_compressed(), into
# "<archive>.contents/", which the unpacking later reuses). A file data_check
# reads as a table counts by its columns (.data_file_signature()), any other
# file by its extension and type; these are joined in sorted order, without
# the names, which differ from archive to archive (one per participant). NA
# for an archive that was not downloaded or holds nothing, of which a file
# could not be unpacked, did not fit the limits, or is a table that could not
# be read, so that such a sample is never trusted.
.archive_data_signature <- function(path, row, skip_types = "materials", max_bytes = Inf,
                                    max_total = Inf) {
  if (is.na(path) || !nzchar(path) || !file.exists(path)) return(NA_character_)
  expand <- if (.is_zip(path)) .expand_zip else if (.is_single_compress(path)) .expand_compressed
  if (is.null(expand)) return(NA_character_)
  rows <- tryCatch(suppressMessages(expand(path, row, skip_types = skip_types,
                                           max_bytes = max_bytes, max_total = max_total)),
                   error = function(e) NULL)
  if (!is.data.frame(rows) || !nrow(rows)) return(NA_character_)
  if (NROW(attr(rows, "oversize")) || NROW(attr(rows, "over_budget")) ||
      NROW(attr(rows, "unpack_failed"))) return(NA_character_)
  tab <- rows$data_type %in% "data" &
    (rows$data_format %in% "tabular" | grepl("[.](txt|iqdat)$", rows$file_name, ignore.case = TRUE))
  sig <- paste(tolower(tools::file_ext(rows$file_name)), rows$data_type, sep = "|")
  sig[tab] <- vapply(rows$file_location[tab], .data_file_signature, character(1), USE.NAMES = FALSE)
  if (anyNA(sig)) return(NA_character_)
  paste(sort(sig), collapse = "\n\n")
}

# For the data files in `rows` of `files`: which need not be downloaded and
# read, because a sample of their group was and agreed (data_check, #864).
# `fetch(idx)` downloads the rows idx (a file already on disk is not
# downloaded again) and returns their file_location, NA where the download
# failed. The sampled files agree when each was read and they have the same
# columns, sheets and format (.data_file_signature()).
#
# Returns list(similar_to, location), one element per row of `files`:
# `similar_to` is, for a file that is not read, the address of the first
# sampled file of its group (file_url, or file_path for a member of an
# archive), NA otherwise; `location` is where each sampled file was saved,
# so that the main download does not fetch it again.
.data_sample_similar <- function(files, rows, fetch, min_n = 10L, k = 3L) {
  location <- rep(NA_character_, nrow(files))
  read_sigs <- function(idx) {
    loc <- tryCatch(fetch(idx), error = function(e) rep(NA_character_, length(idx)))
    location[idx] <<- loc
    vapply(loc, .data_file_signature, character(1), USE.NAMES = FALSE)
  }
  like <- .similar_plan(files, rows, read_sigs, min_n = min_n, k = k)
  paths <- dplyr::coalesce(as.character(files$file_path), as.character(files$file_name))
  addr <- dplyr::coalesce(as.character(files$file_url), paths)
  similar_to <- rep(NA_character_, nrow(files))
  similar_to[!is.na(like)] <- addr[like[!is.na(like)]]
  list(similar_to = similar_to, location = location)
}

# For the data files in `rows` of `files` that are on disk (a folder of the
# user's own, the files unpacked from a downloaded zip): which need not be
# read in full and described. Opening a file on disk costs no request, so
# the first rows of every file are read (.data_file_signature()), and files
# are alike when they are in the same repository, have the same extension,
# the same columns, sheets and format, and a size within a factor
# `size_factor` of the median of such files: no file is taken to be like
# another on trust, wherever in the deposit it lies (a folder per
# participant with several kinds of file in each, as in ResearchBox 7299,
# makes no group by folder). Of `min_n` or more files that are alike, `k`
# are read (the first, middle and last by path). `files` needs
# file_location. Returns a character vector, one per row of `files`: for a
# file that is not read, the address of the first file of its group that
# is (file_url, or file_path), NA otherwise.
.data_similar_on_disk <- function(files, rows, min_n = 10L, k = 3L, size_factor = 3) {
  similar_to <- rep(NA_character_, nrow(files))
  if (length(rows) < min_n) return(similar_to)
  loc <- as.character(files$file_location[rows])
  size <- file.size(loc)
  repo <- if ("repo_url" %in% names(files)) as.character(files$repo_url[rows]) else rep("", length(rows))
  repo[is.na(repo)] <- ""
  # (only files of which there are `min_n` with one extension are opened:
  # an .rds or .RData file is read whole for its first rows)
  kind <- paste(repo, tolower(tools::file_ext(loc)), sep = "\r")
  many <- kind %in% names(which(table(kind) >= min_n))
  sig <- rep(NA_character_, length(rows))
  sig[many] <- vapply(loc[many], function(p) tryCatch(.data_file_signature(p), error = function(e) NA_character_),
                      character(1), USE.NAMES = FALSE)
  key <- paste(kind, sig, sep = "\r")
  paths <- dplyr::coalesce(as.character(files$file_path), as.character(files$file_name))
  addr <- dplyr::coalesce(as.character(files$file_url), paths)
  for (g in unique(key[!is.na(sig)])) {
    i <- which(key == g & !is.na(sig))
    if (length(i) < min_n) next
    med <- stats::median(size[i], na.rm = TRUE)
    i <- i[is.finite(size[i]) & size[i] >= med / size_factor & size[i] <= med * size_factor]
    if (length(i) < min_n) next
    idx <- rows[i]
    ord <- idx[order(paths[idx])]
    smp <- ord[unique(round(seq(1, length(ord), length.out = k)))]
    similar_to[setdiff(idx, smp)] <- addr[smp[[1]]]
  }
  similar_to
}

# Whether a file is a record that a program kept of its own run and that holds
# no data: "log" for a log of events, "file list" for a list of files,
# "checksums" for the checksums of files, NA for any other file and when this is
# not certain. JSON files, .log files and checksum files are looked at. Used to leave out groups
# of such files the code names, of which one repository can hold thousands
# (.repro_leave_out_records()). A mistake here keeps a script from being tried,
# so a file counts only when nothing speaks for data:
# - a log has records with different fields, most of which name an event only a
#   program's log has (a step of an AI assistant), or records that all have a
#   level such as "info" and a message. No field of a record (with a level, nor
#   of an object in it) holds a number other than times, sizes, counts, costs
#   and identifiers. The log of an experiment ("trial_started", "response")
#   names other events;
# - a list of files has records that each hold a path and a checksum, or a full
#   path on a computer and, in most of them, a second path, and no other
#   number.
# Settings and results of single runs do not count: 400 files of
# medrxiv 2026.11.03.26367147v1 ("status": "byte_identical", "exit_code": 0)
# are results a script can count. The extension .log says nothing: PsychoPy and
# Presentation also give it to the recording of an experiment, see
# .text_program_log(). Of the 9,590 JSON files in authors'
# repositories that were on disk for other evaluations, nine counted, all lists
# of files, and of 1,878 .log files none (2026-12-30).
.program_record_re <- "[.](json|jsonl|ndjson|log|md5|sha1|sha224|sha256|sha384|sha512)$"
.program_record <- function(path, max_bytes = 20 * 1024^2) {
  if (length(path) != 1L || is.na(path) || !file.exists(path)) return(NA_character_)
  size <- file.size(path)
  if (!grepl(.program_record_re, path, ignore.case = TRUE) || size == 0 || size > max_bytes)
    return(NA_character_)
  parse <- function(s) tryCatch(jsonlite::fromJSON(s, simplifyVector = FALSE), error = function(e) NULL)
  is_object <- function(z) is.list(z) && length(z) > 0 && !is.null(names(z))
  is_text <- function(z) is.character(z) && length(z) == 1L && !is.na(z)
  lines <- tryCatch(.utf8_lines(readLines(path, warn = FALSE)), error = function(e) character(0))
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(NA_character_)
  if (grepl("[.]log$", path, ignore.case = TRUE)) return(if (.text_program_log(lines)) "log" else NA_character_)
  if (!grepl("json", tools::file_ext(path), ignore.case = TRUE)) {
    # "<checksum>  <file>", only a checksum, or "SHA256 (<file>) = <checksum>"
    sum_re <- "([0-9a-f]{32}|[0-9a-f]{40}|[0-9a-f]{56}|[0-9a-f]{64}|[0-9a-f]{96}|[0-9a-f]{128})"
    checksums <- grepl(paste0("^\\s*", sum_re, "(\\s+\\S.*)?$|^[A-Z0-9-]+ ?\\(.+\\) ?= ?", sum_re, "\\s*$"),
                       lines, perl = TRUE, ignore.case = TRUE)
    return(if (all(checksums)) "checksums" else NA_character_)
  }
  if (grepl("[.]json$", path, ignore.case = TRUE)) {
    x <- parse(paste(lines, collapse = "\n"))
  } else {
    # one record per line; of a long file, 300 lines spread evenly
    x <- lapply(lines[unique(round(seq(1, length(lines), length.out = min(300, length(lines)))))], parse)
  }
  if (!is.list(x) || !length(x)) return(NA_character_)
  records <- if (is.null(names(x)) && all(vapply(x, is_object, logical(1)))) x

  if (length(records) > 1L) {
    text_of <- function(field) vapply(records, function(r)
      if (is_text(r[[field]])) tolower(r[[field]]) else NA_character_, character(1))
    level <- text_of("level")
    if (all(is.na(level))) level <- text_of("severity")
    message <- !is.na(text_of("message")) | !is.na(text_of("msg"))
    levels <- all(message & level %in% c("trace", "debug", "info", "notice", "warn", "warning",
                                         "error", "critical", "fatal"))
    type <- text_of("type")
    ai <- paste0("^(assistant|tool[_-](use|result|call)s?|(thread|turn|item)[.](started|updated|completed|failed)|",
                 "response_item|event_msg|session_meta|turn_context)$")
    fields <- unique(vapply(records, function(r) paste(sort(names(r)), collapse = "\r"), character(1)))
    # (a conversation that is the data of a study has the same fields in each
    # record, "type" and "text")
    steps <- (length(fields) > 1L || any(type %in% "session_meta")) && !anyNA(type) && any(grepl(ai, type)) &&
      mean(grepl(ai, type) | type %in% c("user", "system", "summary", "progress", "attachment",
                                         "queue-operation", "file-history-snapshot")) > 0.5
    if ((levels && .json_only_bookkeeping(records, depth = 2L)) ||
        (steps && .json_only_bookkeeping(records, depth = 1L))) return("log")
  }

  lists <- if (length(records)) list(records) else if (is_object(x))
    Filter(function(z) is.list(z) && length(z) > 0 && is.null(names(z)) &&
             all(vapply(z, is_object, logical(1))), x)
  is_path <- function(z) is_text(z) && !grepl("\\s|^[a-z]+://", z) && grepl("[/\\\\]|[.][A-Za-z0-9]{1,8}$", z)
  # 2 for a path with a checksum or a second path, 1 for a full path, else 0
  of_file <- function(r) {
    paths <- r[vapply(r, is_path, logical(1))]
    checksum <- any(vapply(r, function(z)
      is_text(z) && grepl("^(sha[0-9]+[:-]|md5[:-])?([0-9a-f]{32}|[0-9a-f]{40}|[0-9a-f]{64}|[0-9a-f]{128})$", z),
      logical(1)))
    if (length(paths) && checksum) return(2)
    full <- any(vapply(paths, grepl, logical(1), pattern = "^(/|[A-Za-z]:[/\\\\])[^/\\\\]+[/\\\\]"))
    if (full) min(length(paths), 2) else 0
  }
  file_list <- function(l) {
    n <- vapply(l, of_file, numeric(1))
    all(n > 0) && mean(n == 2) >= 0.8
  }
  if (length(lists) && all(vapply(lists, file_list, logical(1))) && .json_only_bookkeeping(x))
    return("file list")
  NA_character_
}

# Whether the lines of a .log file are the log of a program without data: each
# entry begins with a calendar date, a time and, among the next words, a level
# such as "INFO" or "ERROR". The recording of an experiment has other lines
# (PsychoPy: "5.2574 WARNING ...", with the seconds since the start, and the
# levels EXP and DATA; Presentation: a table). An entry that is not a warning or
# an error holds no decimal number and no "name = number", which could be the
# result of a simulation ("INFO epoch 3 loss=0.23"), and lines that are not an
# entry only follow a warning or an error, as its details.
.text_program_log <- function(lines) {
  lines <- sub("^\ufeff", "", lines)
  entry_re <- paste0("^\\s*\\[?[0-9]{4}[-/][0-9]{2}[-/][0-9]{2}[T ][0-9]{2}:[0-9]{2}(:[0-9]{2})?([.,][0-9]+)?",
                     "(Z|\\s?[+-][0-9]{2}:?[0-9]{2})?\\]?[\\s:|,-]+(\\S+[\\s:|-]+){0,2}?",
                     "\\[?(TRACE|DEBUG|INFO|NOTICE|WARN|WARNING|ERROR|CRITICAL|FATAL)\\b\\]?")
  entry <- grepl(entry_re, lines, perl = TRUE)
  if (!entry[1]) return(FALSE)
  problem <- grepl(paste0(sub("\\(TRACE.*$", "", entry_re), "(WARN|WARNING|ERROR|CRITICAL|FATAL)\\b"),
                   lines, perl = TRUE)
  # the entry each line belongs to
  of_problem <- problem[which(entry)[cumsum(entry)]]
  message <- sub(entry_re, "", lines, perl = TRUE)
  value <- grepl("(^|[^0-9.A-Za-z])-?[0-9]*[.][0-9]+($|[^0-9.])|[=:]\\s*-?[0-9]", message, perl = TRUE)
  all(of_problem | (entry & !value))
}

# Whether every number in `x`, a JSON value as nested lists, stands in a field
# that says when, how long, how large, how many or which one ("mtime_ns",
# "size", "total_tokens", "exit_code", "line"). A number written as text counts
# as a number. With `depth`, only the numbers in the fields of each record of
# `x` (1) and in the objects directly in it (2) are looked at: a log holds whole
# settings files and tool descriptions further down.
.json_only_bookkeeping <- function(x, depth = Inf) {
  key_re <- paste0("(^|_)(tokens?|time|timestamp|ts|date|started|finished|created|updated|elapsed|duration|",
                   "timeout|ms|ns|secs?|seconds|size|bytes|lines?|offset|limit|port|pid|uid|gid|mode|version|",
                   "attempts?|retries|retry|exit|code|seq|index|idx|id|uuid|depth|requests?|calls?|count|",
                   "ordinal|cost)(_|$)")
  ok <- function(z, key, level) {
    if (is.list(z)) {
      if (level >= depth && level > 0) return(TRUE)
      keys <- names(z) %||% rep(key, length(z))
      return(all(vapply(seq_along(z), function(i) ok(z[[i]], keys[i], level + 1), logical(1))))
    }
    number <- is.numeric(z) || (is.character(z) && any(grepl("^\\s*-?[0-9]*[.]?[0-9]+([eE][-+]?[0-9]+)?\\s*$", z)))
    # "totalAPIDuration" as "total_api_duration"
    key <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", gsub("([A-Z])([A-Z][a-z])", "\\1_\\2", key))
    !number || grepl(key_re, tolower(key), perl = TRUE)
  }
  if (is.finite(depth)) all(vapply(x, ok, logical(1), key = "", level = 0)) else ok(x, "", 0)
}
