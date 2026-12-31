# Evidence from outside the answers on which columns form a scale: the
# authors' scripts, and score columns stored in the data
#
# Used by codebook_check (.scale_groups_add_evidence()) after the groups of
# columns are formed and named, before they are filtered by their answers.

# Words of a statement that averages or sums columns into a score: R
# rowMeans/rowSums, mean/sum and apply(x, 1, mean), SPSS MEAN/SUM (MEAN.3),
# Stata egen rowmean/rowtotal, pandas .mean(axis=1)/.sum(axis=1).
.code_score_re <- paste0(
  "(rowMeans|rowSums|row_means|row_sums|rowmean|rowtotal|rowmeans|",
  "\\bmean\\s*\\(|\\bsum\\s*\\(|\\bMEAN(\\.[0-9]+)?\\s*\\(|\\bSUM(\\.[0-9]+)?\\s*\\(|",
  "\\.(mean|sum)\\s*\\(\\s*axis\\s*=\\s*1|\\bapply\\s*\\([^,]*,\\s*1\\s*,\\s*(mean|sum)\\b)")
# Words of a statement that tests the reliability of columns.
.code_reliability_re <- paste0(
  "(\\balpha\\s*\\(|\\bomega\\s*\\(|\\bRELIABILITY\\b|scoreItems|scoreFast|",
  "cronbach|\\breliability\\s*\\(|splitHalf|\\bci\\.reliability)")
# Words of a statement that summarises rows: a mean or sum in it averages
# trials, people or groups, not the items of a scale (dplyr summarise and
# group_by, aggregate, tapply, plyr ddply, SPSS AGGREGATE, pandas groupby and
# agg), unless it works row by row (rowwise, c_across, rowMeans, axis=1).
# In 550 evaluation deposits, 788 such statements named 2 or more columns
# of the data file and 13 of these matched a scale.
.code_row_summary_re <- paste0(
  "(summari[sz]e\\s*\\(|\\baggregate\\s*\\(|\\btapply\\s*\\(|\\bddply\\s*\\(|",
  "group_by\\s*\\(|\\bAGGREGATE\\b|\\.groupby\\s*\\(|\\.agg\\s*\\()")
.code_rowwise_re <- "(rowwise|c_across|rowMeans|rowSums|row_means|row_sums|axis\\s*=\\s*1)"

#' Whether a statement's means and sums only count or compare
#'
#' A statement whose only score words are R or Python mean() and sum()
#' (not a function that works row by row, SPSS MEAN/SUM, Stata egen or
#' apply(x, 1, ...)), and in which every such call's argument compares
#' values (==, !=, <, >, <=, >=, %in%) or counts missing values or names
#' (is.na(), grepl(), names()), computes a share or a count over rows: the
#' share of rows where two columns agree (mean(d$a == d$b)), the number of
#' missing answers, the number of columns whose names match. It does not
#' combine the items of a scale. In the RO-Crates of 315 preprints, 58 sets
#' had such statements as their only script evidence, and the sets read were
#' not scales.
#'
#' @param s the text of a statement
#' @returns TRUE when it has at least one mean() or sum() call and all of
#'   them count or compare
#' @noRd
.code_score_only_counts <- function(s) {
  if (grepl(.code_rowwise_re, s, perl = TRUE) ||
      grepl("\\b(MEAN|SUM)(\\.[0-9]+)?\\s*\\(|\\brow(mean|total)\\b|\\bapply\\s*\\([^,]*,\\s*1\\s*,",
            s, perl = TRUE)) return(FALSE)
  starts <- gregexpr("(?<![A-Za-z0-9_.])(mean|sum)\\s*\\(", s, perl = TRUE)[[1]]
  if (starts[1] < 0) return(FALSE)
  ch <- strsplit(s, "")[[1]]
  args <- vapply(seq_along(starts), function(k) {
    i <- starts[k] + attr(starts, "match.length")[k]
    from <- i; depth <- 1L
    while (i <= length(ch) && depth > 0L) {
      if (ch[i] == "(") depth <- depth + 1L else if (ch[i] == ")") depth <- depth - 1L
      i <- i + 1L
    }
    paste(ch[from:max(from, i - 2L)], collapse = "")
  }, "")
  # pipes and assignments hold < and > that compare nothing
  bare <- gsub("%>%|\\|>|<-|->|<<-", " ", args)
  counts <- grepl("==|!=|<=|>=|%in%|<|>", bare) |
    grepl("\\b(is\\.na|grepl|names)\\s*\\(", args, perl = TRUE)
  all(counts)
}

#' The deposit's files as the scale steps need them
#'
#' data_check's table of files has a place on disk (`file_location`) only for
#' the files data_check read itself: data and documentation. In a check of a
#' paper it downloads no code, so the authors' scripts have no place in it,
#' also when code_check downloaded them; a check of a folder has every place.
#' The scale steps read the scripts (.scale_groups_add_evidence(),
#' .scale_groups_by_rule()) and would find none. Here each script without a
#' place gets the place code_check recorded for it, when that file exists.
#'
#' The steps also look at the names of the deposit's files
#' (.scale_file_features()). A check of the files that were downloaded does
#' not see the files that were not; their names are added as rows that hold
#' a name only.
#'
#' @param structure_df data_check's structure
#' @param code_tbl code_check's table (repo_url, file_path, file_location),
#'   or NULL when code_check did not run
#' @param deposit_files names or paths of further files of the deposit, or
#'   NULL
#' @returns structure_df with those places filled in and those rows added
#' @noRd
.scale_structure <- function(structure_df, code_tbl = NULL, deposit_files = NULL) {
  if (!is.data.frame(structure_df)) return(structure_df)
  s <- structure_df
  key <- function(t) paste(t$repo_url, gsub("^/+", "", gsub("[\\\\]", "/", t$file_path)), sep = "\r")
  if (nrow(s) && is.data.frame(code_tbl) && nrow(code_tbl) &&
      all(c("repo_url", "file_path", "file_location", "data_type") %in% names(s)) &&
      all(c("repo_url", "file_path", "file_location") %in% names(code_tbl))) {
    loc <- as.character(code_tbl$file_location)[match(key(s), key(code_tbl))]
    fill <- s$data_type %in% "code" & (is.na(s$file_location) | !nzchar(s$file_location)) &
      !is.na(loc) & nzchar(loc) & file.exists(loc)
    s$file_location[fill] <- loc[fill]
  }
  more <- basename(as.character(deposit_files[!is.na(deposit_files)]))
  if ("file_name" %in% names(s)) more <- setdiff(more, s$file_name)
  if (length(more) && "file_name" %in% names(s)) {
    add <- s[rep(NA_integer_, length(more)), , drop = FALSE]
    add$file_name <- more
    s <- rbind(s, add)
    rownames(s) <- NULL
  }
  s
}

#' Statements of the authors' scripts that compute scales
#'
#' Reads code files and keeps every statement that averages or sums named
#' columns into a score, or tests their reliability: the authors' own
#' statement of which columns form a scale. A statement is a line together
#' with the lines that continue it: until its round and square brackets
#' close (R, Python), until a line ends in a full stop (SPSS .sps), or while
#' a line ends in /// (Stata .do); at most 30 lines. Lines that are comments
#' (starting with #, * or //) are not statements; the last comment within
#' the three lines before a statement is kept with it, as the authors' name
#' for what it computes. A sum written out (`x <- a + b + c`, also divided by
#' a number, also as one part of a statement: `mutate(x = (a + b) / 2, ...)`,
#' Stata `gen x = a + b if ...`) counts as a score, each sum on its own. A
#' mean or sum in a statement that summarises rows (group_by, summarise,
#' aggregate; .code_row_summary_re) is not a score: it averages trials,
#' people or groups. Nor is a statement whose means and sums only count or
#' compare (mean(d$a == d$b), sum(is.na(x)); .code_score_only_counts()). A
#' lavaan measurement model (`F =~ a + b + c`) is read from the whole file,
#' as its model strings run over several lines. Notebooks (.ipynb) are read
#' cell by cell.
#'
#' The columns are found later, per data file (.code_statement_columns()):
#' the statement's words are kept here, with the ranges, name stems and
#' name sequences it uses.
#'
#' @param paths paths of code files on disk
#' @param max_files,max_size code files beyond the first `max_files`, and
#'   files larger than `max_size` bytes, are not read; copies of a file
#'   count once
#' @param max_total the bytes of code read in all; when the files hold more,
#'   the smallest are read
#' @returns a data frame: code_file, line, kind ("score", "reliability" or
#'   "measurement model"),
#'   target (the name the result is stored under, or NA), comment, text (at
#'   most 300 characters), and the list columns words, ranges, stems,
#'   contains, sequences; with the attribute "sets": the vectors of words
#'   that statements assign to a name (items <- c("a", "b")), by name, used
#'   when a score statement names such a vector
#' @noRd
.code_score_statements <- function(paths, max_files = 100L, max_size = 2e6, max_total = 2e7) {
  empty <- data.frame(code_file = character(), line = integer(), kind = character(),
                      target = character(), comment = character(), text = character())
  for (lc in c("words", "ranges", "stems", "contains", "sequences")) empty[[lc]] <- list()
  attr(empty, "sets") <- list()
  paths <- paths[!is.na(paths) & file.exists(paths)]
  if (!length(paths)) return(empty)
  paths <- utils::head(paths[!.same_file_before(paths)], max_files)
  # at most `max_total` bytes of code in all, the smallest files when there
  # is more: scripts written by hand are small, and a megabyte of generated
  # code takes 4 seconds to read
  size <- file.size(paths)
  size[is.na(size)] <- 0
  readable <- size <= max_size
  if (sum(size[readable]) > max_total) {
    by_size <- which(readable)[order(size[readable])]
    readable[by_size[cumsum(size[by_size]) > max_total]] <- FALSE
  }
  paths <- paths[readable]
  out <- list(); sets <- list()
  for (p in paths) {
    # read once per run: codebook_check asks for the statements of a
    # deposit's scripts twice (.scale_groups_by_rule(),
    # .scale_groups_add_evidence()), and scale_check again
    one <- .session_file_memo("code_score_statements", p, NULL,
                              function() .code_file_statements(p))
    out <- c(out, one$rows)
    # in the order of the statements, over all files: a later assignment to
    # a name replaces or cancels the vector kept under it
    for (a in one$sets) sets[[a$target]] <- a$names
  }
  res <- if (length(out)) do.call(rbind, out) else empty
  attr(res, "sets") <- sets
  attr(res, "lookup") <- .code_statement_lookup(res)
  res
}

# The names every statement of `st` (.code_score_statements()) can take a
# column by, once for all data files: `word` and `row`, each different name
# of each statement (its words, the names in the vectors it uses by name,
# and its sequences) in lower case with the row of the statement; and
# `open`, the rows with a range, a stem or a text to search for, which can
# take more columns than they have names.
.code_statement_lookup <- function(st) {
  sets <- attr(st, "sets")
  words <- lapply(seq_len(nrow(st)), function(i) {
    w <- st$words[[i]]
    unique(c(w, unlist(sets[intersect(w, names(sets))], use.names = FALSE),
             unlist(lapply(st$sequences[[i]], `[[`, "names"), use.names = FALSE)))
  })
  list(word = tolower(as.character(unlist(words))),
       row = rep(seq_along(words), lengths(words)),
       open = which(lengths(st$ranges) + lengths(st$stems) + lengths(st$contains) > 0))
}

# The rows of `st` (.code_score_statements()) that can use two or more of
# the columns `nm`; every other statement gives fewer than two by
# .code_statement_columns(), which no set of columns is made of. Comparing
# every statement with every data file took most of the 25 minutes that
# codebook_check needed for 2,040 data files on the metacheck server.
.code_statements_for <- function(st, nm) {
  if (is.null(st) || !nrow(st)) return(integer(0))
  look <- attr(st, "lookup") %||% .code_statement_lookup(st)
  hits <- tabulate(look$row[look$word %in% tolower(nm)], nrow(st))
  sort(union(which(hits >= 2), look$open))
}

# The statements of one code file (see .code_score_statements()): `rows`, a
# list of one-row data frames, and `sets`, the assignments of a plain vector
# of names in the file's order, each a list of target and names (NULL for
# another assignment to that name, which cancels the vector).
.code_file_statements <- function(p) {
  out <- list(); sets <- list()
  ext <- tolower(tools::file_ext(p))
  txt <- tryCatch(code_read(p), error = function(e) character(0))
  if (!length(txt)) return(list(rows = list(), sets = list()))
  if (ext == "ipynb") {
    txt <- tryCatch(unlist(lapply(jsonlite::fromJSON(paste(txt, collapse = "\n"),
      simplifyVector = FALSE)$cells, function(c)
        if (identical(c$cell_type, "code")) c(unlist(c$source), "") else NULL)),
      error = function(e) character(0))
    # a notebook without code cells has no lines (#891, also in pull request 895)
    if (!length(txt)) return(list(rows = list(), sets = list()))
    txt <- unlist(strsplit(txt, "\n", fixed = TRUE))
  }
  # a statement with only its words (written sums, measurement models)
  row_of <- function(line, kind, target, comment, text, words) data.frame(
    code_file = p, line = line, kind = kind, target = target, comment = comment,
    text = substr(text, 1, 300), words = I(list(words)), ranges = I(list(list())),
    stems = I(list(character(0))), contains = I(list(character(0))),
    sequences = I(list(list())))
  st <- .code_statements_of(txt, ext)
  # asked of all statements at once, which is much faster than one by one
  texts <- vapply(st, function(s) s$text, character(1))
  may_score <- (grepl(.code_score_re, texts, perl = TRUE, ignore.case = FALSE) |
    grepl("^(rowmean|rowtotal)", tolower(texts))) &
    !(grepl(.code_row_summary_re, texts, perl = TRUE) &
        !grepl(.code_rowwise_re, texts, perl = TRUE))
  rel <- grepl(.code_reliability_re, texts, perl = TRUE, ignore.case = TRUE)
  # a written sum needs a "+", a name to store under a "<-" or "="
  has_plus <- grepl("+", texts, fixed = TRUE)
  assigns <- grepl("=", texts, fixed = TRUE) | grepl("<-", texts, fixed = TRUE)
  for (k in seq_along(st)) {
    s <- st[[k]]
    is_score <- may_score[k] && !.code_score_only_counts(s$text)
    is_rel <- rel[k]
    sums <- if (has_plus[k]) .code_written_sums(s$text) else list()
    for (ws in sums) out[[length(out) + 1L]] <-
      row_of(s$line, "score", ws$target, s$comment, ws$text, ws$words)
    # a reliability test stores no score under a name of interest
    target <- if ((is_rel && !is_score) || !assigns[k]) NA_character_ else .code_target(s$text)
    # a vector of names (items <- c("a", "b"), items = ["a", "b"],
    # items <- paste0("a", 1:5)): kept by its name, for statements that use
    # it; any other assignment to that name cancels it
    if (!is_score && !is_rel && !length(sums) && !is.na(target)) {
      vec <- .code_name_vector(s$text)
      sets[[length(sets) + 1L]] <- list(target = target, names = if (length(vec) >= 2) vec)
    }
    if (!is_score && !is_rel) next
    # only for the statements that are kept: for every statement of a
    # generated experiment script of 32,086 lines this took half of the 45
    # seconds the file took, and osf.io/as2tq holds dozens of its copies
    # (r8swx_v3, stopped by the server after 70 minutes)
    w <- .code_words(s$text, ext)
    out[[length(out) + 1L]] <- data.frame(
      code_file = p, line = s$line, kind = if (is_rel) "reliability" else "score",
      target = target, comment = s$comment, text = substr(s$text, 1, 300),
      words = I(list(w$words)), ranges = I(list(w$ranges)), stems = I(list(w$stems)),
      contains = I(list(w$contains)), sequences = I(list(w$sequences)))
  }
  for (f in .code_measurement_models(txt)) out[[length(out) + 1L]] <-
    row_of(f$line, "measurement model", f$target, NA_character_, f$text, f$items)
  list(rows = out, sets = sets)
}

# Which of `paths` hold the same bytes as a file earlier in `paths`: a copy
# of a script says what the first one said. Only files of the same size are
# compared, by their checksum. (osf.io/as2tq keeps a generated experiment
# script of 1.6 MB in 24 folders.)
.same_file_before <- function(paths) {
  size <- file.size(paths)
  again <- !is.na(size) & (duplicated(size) | duplicated(size, fromLast = TRUE))
  sum_of <- rep(NA_character_, length(paths))
  sum_of[again] <- unname(tools::md5sum(paths[again]))
  !is.na(sum_of) & duplicated(sum_of)
}

# The statements of a code file: list(text, line, comment) per statement
# (see .code_score_statements()).
.code_statements_of <- function(txt, ext) {
  out <- list(); buf <- integer(0); start <- 0L; depth <- 0L
  last_comment <- NA_character_; comment_line <- -10L
  count <- function(l, ch) lengths(regmatches(l, gregexpr(ch, l, fixed = TRUE)))
  # What is asked of each line is worked out for all lines at once: line by
  # line it took 12 seconds for a generated script of 32,086 lines.
  blank <- !nzchar(trimws(txt))
  is_comment <- grepl("^\\s*(#|\\*|//)", txt)
  comment_text <- rep(NA_character_, length(txt))
  comment_text[is_comment] <- trimws(sub("^\\s*(#+'?|\\*+|//+)", "", txt[is_comment]))
  # brackets inside strings and comments are rare in the statements of
  # interest; they are counted as they come
  code <- sub("(^|\\s)#.*$", "", txt)
  opened <- count(code, "(") + count(code, "[") - count(code, ")") - count(code, "]")
  t <- trimws(code)
  ends <- if (ext == "sps") grepl("\\.$", t) else
    if (ext == "do") !grepl("///$", t) else
      !grepl("(%>%|\\|>|\\+|-|\\*|/|,|<-|=|&|\\||\\\\)$", t)
  by_depth <- !ext %in% c("sps", "do")
  for (i in seq_along(txt)) {
    if (!length(buf)) {
      if (blank[i]) next
      if (is_comment[i]) {
        last_comment <- comment_text[i]
        comment_line <- i
        next
      }
      start <- i
    }
    buf <- c(buf, i)
    depth <- depth + opened[i]
    done <- if (by_depth) depth <= 0L && ends[i] else ends[i]
    if (done || length(buf) >= 30L) {
      out[[length(out) + 1L]] <- list(
        text = paste(t[buf], collapse = " "), line = start,
        comment = if (start - comment_line <= 3L) last_comment else NA_character_)
      buf <- integer(0); depth <- 0L
    }
  }
  out
}

# The name a statement stores its result under: the name just before the
# <- or = in front of the score function (mutate(act = rowMeans(...)),
# COMPUTE act = MEAN(...), egen act = rowmean(...)), else the last name left
# of the first <- or = (df$act <- ..., df['act'] = ...), or NA.
.code_target <- function(s) {
  f <- regmatches(s, regexec(paste0(
    "([A-Za-z_][A-Za-z0-9_.]*)[\"'\\]]*\\s*(<-|=)\\s*([A-Za-z_.]+::)?",
    "(rowMeans|rowSums|row_means|row_sums|rowmean|rowtotal|mean|sum|MEAN|SUM)\\b"),
    s, perl = TRUE))[[1]]
  if (length(f)) return(f[2])
  m <- regmatches(s, regexpr("^[^(=<]*?(<-|(?<![=!<>])=(?!=))", s, perl = TRUE))
  if (!length(m)) return(NA_character_)
  w <- regmatches(m, gregexpr("[A-Za-z_][A-Za-z0-9_.]*", m))[[1]]
  w <- setdiff(w, c("COMPUTE", "compute", "egen", "gen", "generate", "replace",
                    "df", "data", "dat", "d"))
  if (length(w)) w[length(w)] else NA_character_
}

# The names a statement assigns as a plain vector: the right-hand side is
# only names or quoted names, in c(...), list(...) or [...], or one name
# sequence (paste0("x", 1:5)). character(0) for any other statement.
.code_name_vector <- function(s) {
  rhs <- sub("^[^(=<]*?(<-|(?<![=!<>])=(?!=))\\s*", "", s, perl = TRUE)
  if (identical(rhs, s)) return(character(0))
  rhs <- sub("[;\\s]*$", "", rhs, perl = TRUE)
  el <- "(\"[^\"]*\"|'[^']*'|[A-Za-z_.][A-Za-z0-9_.]*)"
  if (grepl(paste0("^(c|list)?\\s*[([]\\s*", el, "(\\s*,\\s*", el, ")*\\s*,?\\s*[])]$"),
            rhs, perl = TRUE)) {
    inner <- sub("^(c|list)?\\s*[([]", "", rhs)
    inner <- sub("[])]$", "", inner)
    v <- trimws(strsplit(inner, ",", fixed = TRUE)[[1]])
    return(gsub("^[\"']|[\"']$", "", v[nzchar(v)]))
  }
  if (!grepl("^(paste0?|sprintf)\\s*\\(.*\\)$", rhs)) return(character(0))
  sq <- .code_words(rhs, "")$sequences
  if (length(sq) == 1) return(sq[[1]]$names)
  character(0)
}

# The sums written out in a statement: name <- a + b (+ ...), perhaps in
# brackets and divided by a number, as a whole statement or as one part of
# a longer one (mutate(x = (a + b + c) / 3, y = ...); Stata gen/replace
# x = (a + b) / 2 if ...; SPSS COMPUTE x = (a + b) / 2.). A list with per
# sum: target, words (the names summed) and text.
.code_written_sums <- function(s) {
  s <- gsub("[A-Za-z_.][A-Za-z0-9_.]*\\$", "", s)           # df$x -> x
  s <- gsub("[A-Za-z_.][A-Za-z0-9_.]*\\[\\[?[\"']([^\"']+)[\"']\\]\\]?", "\\1", s) # df['x'] -> x
  id <- "[A-Za-z_.][A-Za-z0-9_.]*"
  re <- paste0("(?<![A-Za-z0-9_.])(", id, ")[\"'`]*\\s*(?:<-|(?<![=!<>~])=(?![=~]))",
               "\\s*[(\\s]*(", id, "(?:\\s*\\+\\s*", id, ")+)[)\\s]*(?:/\\s*[0-9.]+)?",
               "(?=\\s*(?:[,);]|\\.?\\s*$|\\bif\\b))")
  hits <- regmatches(s, gregexpr(re, s, perl = TRUE))[[1]]
  lapply(hits, function(h) {
    p <- regmatches(h, regexec(re, h, perl = TRUE))[[1]]
    list(target = p[2], words = unique(trimws(strsplit(p[3], "+", fixed = TRUE)[[1]])),
         text = h)
  })
}

# The latent variables a lavaan model defines (F =~ a + b + c, in a model
# string, also over several lines, with the items perhaps fixed or labelled:
# 1*a, NA*b, l2*b): the authors' statement that these columns measure one
# thing. A list with per definition: target (the latent name), line, items
# and text.
.code_measurement_models <- function(txt) {
  code <- sub("(^|\\s)#.*$", "", txt)
  all <- paste(code, collapse = "\n")
  if (!grepl("=~", all, fixed = TRUE)) return(list())
  id <- "[A-Za-z_.][A-Za-z0-9_.]*"
  item <- paste0("(?:[A-Za-z0-9_.]+\\s*\\*\\s*)?", id)
  re <- paste0("(?<![A-Za-z0-9_.])(", id, ")\\s*=~\\s*(", item,
               "(?:\\s*\\+\\s*", item, ")*)")
  m <- gregexpr(re, all, perl = TRUE)[[1]]
  if (m[1] == -1) return(list())
  hits <- regmatches(all, list(m))[[1]]
  nl <- gregexpr("\n", all, fixed = TRUE)[[1]]
  nl <- nl[nl > 0]
  lapply(seq_along(hits), function(i) {
    p <- regmatches(hits[i], regexec(re, hits[i], perl = TRUE))[[1]]
    items <- sub("^.*\\*\\s*", "", trimws(strsplit(p[3], "+", fixed = TRUE)[[1]]))
    list(target = p[2], line = 1L + sum(nl < m[i]), items = unique(items),
         text = gsub("\\s+", " ", hits[i]))
  })
}

# The words of a statement that can be column names, and the ranges, name
# stems and name sequences it uses (see .code_score_statements()).
.code_words <- function(s, ext) {
  ids <- sub("[.]+$", "", regmatches(s, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", s))[[1]])
  quoted <- gsub("^[\"'`]|[\"'`]$", "",
                 regmatches(s, gregexpr("[\"'`][^\"'`]{1,80}[\"'`]", s))[[1]])
  # ranges: a TO b (SPSS), a:b (R), a-b (Stata)
  rng_re <- if (ext == "do") "([A-Za-z_][A-Za-z0-9_.]*)\\s*(-|TO|to)\\s*([A-Za-z_][A-Za-z0-9_.]*)" else
    "([A-Za-z_][A-Za-z0-9_.]*)\\s*(\\bTO\\b|\\bto\\b|:)\\s*([A-Za-z_][A-Za-z0-9_.]*)"
  rm <- regmatches(s, gregexpr(rng_re, s, perl = TRUE))[[1]]
  ranges <- lapply(rm, function(x) {
    p <- regmatches(x, regexec(rng_re, x, perl = TRUE))[[1]]
    c(p[2], p[4])
  })
  # name stems: starts_with("x"), matches("^x"), grep("^x", ...), filter(regex='^x')
  stems <- regmatches(s, gregexpr(paste0(
    "(starts_with|matches|grepl?|regex\\s*=|like\\s*=)\\s*\\(?\\s*[\"']\\^?",
    "[A-Za-z_.][A-Za-z0-9_.]*"), s, perl = TRUE))[[1]]
  stems <- sub("^.*[\"']\\^?", "", stems)
  contains <- regmatches(s, gregexpr("contains\\s*\\(\\s*[\"'][^\"']+", s, perl = TRUE))[[1]]
  contains <- sub("^.*[\"']", "", contains)
  # name sequences: paste0("x", 1:5), paste("x", 1:5, sep = ""), sprintf("x%d", 1:5)
  sq <- regmatches(s, gregexpr(paste0(
    "(paste0\\s*\\(\\s*[\"'][^\"']*[\"']\\s*,\\s*[0-9]+\\s*:\\s*[0-9]+(\\s*,\\s*[\"'][^\"']*[\"'])?|",
    "paste\\s*\\(\\s*[\"'][^\"']*[\"']\\s*,\\s*[0-9]+\\s*:\\s*[0-9]+\\s*,\\s*sep\\s*=\\s*[\"']{2}|",
    "sprintf\\s*\\(\\s*[\"'][^\"']*%0?[0-9]*d[^\"']*[\"']\\s*,\\s*[0-9]+\\s*:\\s*[0-9]+)"),
    s, perl = TRUE))[[1]]
  sequences <- lapply(sq, function(x) {
    q <- regmatches(x, gregexpr("[\"'][^\"']*[\"']", x))[[1]]
    q <- gsub("^[\"']|[\"']$", "", q)
    n <- as.integer(regmatches(x, regexec("([0-9]+)\\s*:\\s*([0-9]+)", x))[[1]][2:3])
    if (anyNA(n) || abs(n[2] - n[1]) > 500) return(list(names = character(0)))
    i <- seq(n[1], n[2])
    # a format with a second directive ("x%d_%d", "%s%d") names columns
    # from more than the one sequence seen here, so it gives no names
    if (startsWith(x, "sprintf") &&
        lengths(gregexpr("%", gsub("%%", "", q[1], fixed = TRUE), fixed = TRUE)) != 1)
      return(list(names = character(0)))
    names <- if (startsWith(x, "sprintf")) sprintf(q[1], i) else
      paste0(q[1], i, if (length(q) > 1 && !startsWith(x, "paste(")) q[2] else "")
    list(names = names)
  })
  list(words = unique(c(ids, quoted)), ranges = ranges, stems = unique(stems),
       contains = unique(contains), sequences = sequences)
}

#' The columns of one data file that a script statement uses
#'
#' Words of the statement that are column names (the same name, or else the
#' same name apart from upper and lower case), the columns of a range from
#' its first to its last column in the file's order, the columns whose name
#' starts with a stem or contains a text, the names of a sequence, and the
#' names in a vector the statement uses by its name. A recoded copy (`copy_of`
#' in data_check's table) counts as the column it copies, and the column the
#' statement stores its result in is not one of its items.
#'
#' @param st one row of .code_score_statements()
#' @param nm the column names of the data file, in their order
#' @param sets the "sets" attribute of .code_score_statements()
#' @param copy_of named character vector: copy -> the column it copies
#' @returns the column names, in the file's order
#' @noRd
.code_statement_columns <- function(st, nm, sets = list(), copy_of = character(0)) {
  low <- tolower(nm)
  pick <- function(w) {
    j <- match(w, nm)
    j[is.na(j)] <- match(tolower(w[is.na(j)]), low)
    nm[j[!is.na(j)]]
  }
  words <- st$words[[1]]
  used_sets <- intersect(words, names(sets))
  cols <- pick(c(words, unlist(sets[used_sets]),
                 unlist(lapply(st$sequences[[1]], `[[`, "names"))))
  for (r in st$ranges[[1]]) {
    a <- match(tolower(r[1]), low); b <- match(tolower(r[2]), low)
    if (!is.na(a) && !is.na(b) && a < b && b - a < 300) cols <- c(cols, nm[a:b])
  }
  for (s in st$stems[[1]]) if (nchar(s) >= 2) cols <- c(cols, nm[startsWith(low, tolower(s))])
  for (s in st$contains[[1]]) if (nchar(s) >= 2) cols <- c(cols, nm[grepl(tolower(s), low, fixed = TRUE)])
  cols <- unique(cols)
  if (length(copy_of)) {
    cp <- cols %in% names(copy_of)
    cols[cp] <- copy_of[cols[cp]]
    cols <- unique(cols[cols %in% nm])
  }
  tg <- st$target[[1]]
  if (!is.na(tg)) cols <- setdiff(cols, nm[tolower(nm) == tolower(tg)])
  nm[nm %in% cols]
}

#' Adds what the scripts and the stored score columns say to the groups
#'
#' Each script statement that averages, sums or tests the reliability of
#' columns of a data file (.code_score_statements(),
#' .code_statement_columns()), and each score column data_check found
#' (`score_of`: a stored column equal to the mean or sum of items), names a
#' set of columns that the authors scored as one. Identifiers are never
#' items. Per set, in this order:
#'   * it is (nearly) a group already (Jaccard >= .8): the evidence is added
#'     to that group;
#'   * it is part of one group: the group is split into the sets inside it
#'     (the largest first, sets that overlap one taken already are left
#'     out), and what is left of the group stays a group when it has at
#'     least 2 columns;
#'   * it has 2 columns: a new group (the groups by the answers alone need 3
#'     columns, as a pair of columns that go together is as often two
#'     conditions or two times of one measure as a scale);
#'   * at least half of its columns are in no group: a new group.
#' A set spread over several groups changes nothing. New and split groups
#' still pass .scale_groups_filter().
#'
#' @param scale_groups the groups (as .identify_scales_prefix_llm() returns)
#' @param previews the tables the scale stages see, by source file
#' @param columns_df data_check's table (source_file, column_name, role,
#'   copy_of, score_of, paper_id)
#' @param code_files a data frame of the code files: paper_id, path
#' @returns scale_groups with the list column `evidence` (per group, a list
#'   of what supports it: source "script" with file, line, kind, target,
#'   comment, text; or source "score column" with column and text)
#' @noRd
.scale_groups_add_evidence <- function(scale_groups, previews, columns_df,
                                       code_files = NULL) {
  base <- data.frame(source_file = character(), prefix = character(),
                     scale = character(), confidence = character(),
                     scale_source = character(), n_columns = integer(),
                     max_item = integer(), totals_only = logical())
  base$columns <- I(list())
  if (is.null(scale_groups)) scale_groups <- base
  if (!"evidence" %in% names(scale_groups))
    scale_groups$evidence <- I(rep(list(list()), nrow(scale_groups)))
  if (!length(previews)) return(scale_groups)
  cdf <- columns_df %||% data.frame()
  col_of <- function(x) if (x %in% names(cdf)) cdf[[x]] else rep(NA_character_, nrow(cdf))
  statements <- list()
  statements_of <- function(pid) {
    key <- if (is.na(pid)) "(no paper id)" else pid  # a list element named "" cannot be looked up
    if (is.null(statements[[key]])) {
      p <- if (is.null(code_files) || !nrow(code_files)) character(0) else
        code_files$path[is.na(pid) | is.na(code_files$paper_id) | code_files$paper_id %in% pid]
      statements[[key]] <<- .code_score_statements(unique(p))
    }
    statements[[key]]
  }
  new_rows <- list()
  for (f in names(previews)) {
    df <- previews[[f]]
    if (is.null(df) || ncol(df) < 2) next
    nm <- names(df)
    here <- if (nrow(cdf)) cdf$source_file == f else logical(0)
    ident <- cdf$column_name[here & col_of("role") %in% "identifier"]
    cp <- here & !is.na(col_of("copy_of"))
    copy_of <- stats::setNames(cdf$copy_of[cp], cdf$column_name[cp])
    pid <- if (any(here) && "paper_id" %in% names(cdf)) cdf$paper_id[here][1] else NA_character_
    sets <- list(); ev <- list()
    add <- function(cols, e) {
      cols <- setdiff(cols, ident)
      if (length(cols) < 2) return(invisible())
      k <- paste(sort(cols), collapse = "\x01")
      if (is.null(sets[[k]])) { sets[[k]] <<- cols; ev[[k]] <<- list() }
      ev[[k]][[length(ev[[k]]) + 1L]] <<- e
    }
    st <- statements_of(pid)
    for (i in .code_statements_for(st, nm)) {
      cols <- .code_statement_columns(st[i, ], nm, attr(st, "sets"), copy_of)
      add(cols, Filter(Negate(is.na), list(
        source = "script", file = basename(st$code_file[i]), line = st$line[i],
        kind = st$kind[i], target = st$target[i], comment = st$comment[i],
        text = st$text[i])))
    }
    # stored score columns: "mean of 2 items: a and b", "sum of 7 items, ...: a to b"
    so <- if (any(here)) col_of("score_of")[here] else character(0)
    for (j in which(!is.na(so))) {
      cols <- .score_of_columns(so[j], nm)
      if (!length(cols)) next
      add(cols, list(source = "score column", column = cdf$column_name[here][j],
                     text = so[j]))
    }
    if (!length(sets)) next

    gi <- which(scale_groups$source_file == f)
    split_into <- list()
    for (k in names(sets)) {
      S <- sets[[k]]
      J <- vapply(gi, function(g) {
        G <- scale_groups$columns[[g]]
        length(intersect(S, G)) / length(union(S, G))
      }, numeric(1))
      if (length(J) && max(J) >= .8) {
        g <- gi[which.max(J)]
        scale_groups$evidence[[g]] <- c(scale_groups$evidence[[g]], ev[[k]])
        next
      }
      inside <- gi[vapply(gi, function(g) all(S %in% scale_groups$columns[[g]]), logical(1))]
      if (length(inside)) {
        g <- as.character(inside[1])
        split_into[[g]] <- c(split_into[[g]], k)
        next
      }
      grouped <- unlist(scale_groups$columns[gi], use.names = FALSE)
      if (length(S) == 2 || mean(!S %in% grouped) >= .5) {
        S <- nm[nm %in% S]
        tg <- unlist(lapply(ev[[k]], `[[`, "target"))
        new_rows[[length(new_rows) + 1L]] <- list(
          source_file = f, prefix = if (length(tg)) tg[1] else S[1], columns = S,
          evidence = ev[[k]])
      }
    }
    for (g in names(split_into)) {
      g <- as.integer(g)
      G <- scale_groups$columns[[g]]
      ks <- split_into[[as.character(g)]]
      ks <- ks[order(-lengths(sets[ks]))]
      taken <- character(0); parts <- list()
      for (k in ks) {
        if (any(sets[[k]] %in% taken)) next
        taken <- c(taken, sets[[k]])
        parts[[length(parts) + 1L]] <- list(cols = G[G %in% sets[[k]]], ev = ev[[k]])
      }
      rest <- setdiff(G, taken)
      if (length(rest) >= 2) parts[[length(parts) + 1L]] <- list(cols = rest, ev = list())
      # the first part keeps the group's row, the others become new rows
      # with the group's name and source
      scale_groups$columns[[g]] <- parts[[1]]$cols
      scale_groups$n_columns[g] <- length(parts[[1]]$cols)
      scale_groups$evidence[[g]] <- c(scale_groups$evidence[[g]], parts[[1]]$ev)
      for (p in parts[-1]) new_rows[[length(new_rows) + 1L]] <- list(
        source_file = f, prefix = scale_groups$prefix[g], columns = p$cols,
        evidence = p$ev, from = g)
    }
  }
  if (!length(new_rows)) return(scale_groups)
  add_df <- do.call(rbind, lapply(new_rows, function(r) {
    from <- r$from %||% NA_integer_
    row <- if (!is.na(from)) scale_groups[from, , drop = FALSE] else {
      x <- base[NA_integer_, , drop = FALSE]
      x$evidence <- I(list(list()))
      x$totals_only <- FALSE
      x
    }
    row <- row[, names(scale_groups)[names(scale_groups) %in% names(row)], drop = FALSE]
    for (m in setdiff(names(scale_groups), names(row))) row[[m]] <- NA
    row$source_file <- r$source_file
    row$prefix <- r$prefix
    row$columns <- I(list(r$columns))
    row$n_columns <- length(r$columns)
    row$evidence <- I(list(r$evidence))
    row[, names(scale_groups), drop = FALSE]
  }))
  out <- rbind(scale_groups, add_df)
  for (a in setdiff(names(attributes(scale_groups)), c("names", "row.names", "class")))
    attr(out, a) <- attr(scale_groups, a)
  out
}
