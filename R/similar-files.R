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
