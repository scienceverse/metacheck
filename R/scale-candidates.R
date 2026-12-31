# Candidate sets of columns for scales
#
# Every way of seeing which columns of a data file may form one scale
# proposes sets of columns: the groups codebook_check formed (kept or dropped
# by its filters), runs of names, answer ranges, value labels, labels and
# questions, the authors' scripts, jamovi formulas, the groups of the other
# data files, and stored score columns. Overlapping sets are pooled into
# candidates; a later step weighs what is known about each candidate and
# keeps the likely scales (.scale_candidates_select()).
#
# The sources and the pooling follow the evaluation in which the decision
# rule was fitted (scienceverse-database/work/scale_eval, 15_candidates.R):
# a change here changes what the fitted weights mean.

# The sources, in the order their sets are pooled: a candidate takes the
# columns of the first set that makes it.
.scale_candidate_sources <- c(
  "kept", "dropped", "number_any", "word_start", "same_range", "value_labels",
  "label_start", "question", "script_score", "script_reliability",
  "script_measurement", "analysis_reliability", "analysis_measurement",
  "omv_formula", "other_file", "pair_name",
  "number_pos", "range_gap", "score_col")

#' Sets of columns that may form a scale, by the source that proposes them
#'
#' For one data file. A set has 2 to `max_cols` columns, in the file's order;
#' identifiers, and columns derived from other columns (a recoded copy of an
#' item, the stored score of a block: data_check's copy_of and score_of), are
#' never part of a set, as they are left out of codebook_check's groups. A
#' stored score still proposes the items it is the score of (score_col). In
#' a set the authors name themselves (a script statement, a jamovi formula, a
#' JASP or jamovi analysis), a recoded copy stands for the column it copies:
#' a reliability analysis of ssdo_1R, ssdo_2, ssdo_3R and ssdo_4 proposes
#' ssdo_1 to ssdo_4, where dropping the copies would leave half the scale.
#' The sources:
#'   * kept, dropped: the groups codebook_check formed and kept, or dropped
#'     as not scales (.scale_groups_filter());
#'   * number_any: names that are the same apart from their last number (at
#'     least 3: bfi_1, bfi_2, bfi_3);
#'   * word_start: runs of neighbouring columns whose names start with the
#'     same part of at least 2 letters (the first part, or all parts but the
#'     last);
#'   * same_range, value_labels, question: runs of at least 3 neighbouring
#'     columns with the same lowest and highest answer, the same value
#'     labels, or the same question (of at least 10 characters);
#'   * label_start: runs of at least 3 neighbouring columns whose labels
#'     start with the same text of at least 15 characters;
#'   * script_score, script_reliability, script_measurement: the columns a
#'     statement of the authors' scripts averages or sums, tests for
#'     reliability, or models as a factor (.code_score_statements());
#'   * analysis_reliability, analysis_measurement: the items of a reliability
#'     analysis, or of a factor of a confirmatory factor analysis or SEM
#'     model, stored in a JASP or jamovi file (.analysis_item_sets()); the
#'     decision rule weighs them as script_reliability and
#'     script_measurement, the same evidence written in a script
#'     (.scale_rule_signals());
#'   * omv_formula: the columns a computed variable of a jamovi file uses;
#'   * other_file: the columns of this file whose names make a group of
#'     another data file (at least 3);
#'   * pair_name: two columns that are the only two with one numbered name,
#'     or two neighbouring columns whose names differ only in a last part
#'     that is not a number, with the same answer range;
#'   * number_pos: names that are the same apart from a number that is not
#'     their last one (item3_text, t1_q3_a; at least 3);
#'   * range_gap: runs of at least 3 columns with the same answer range that
#'     skip up to 2 other columns (a recoded copy, a timing column);
#'   * score_col: the items a stored score column is the mean or sum of
#'     (data_check's score_of).
#'
#' @param nm the column names of the file, in their order
#' @param columns data_check's rows for these columns, in the same order
#'   (min, max, role, copy_of, score_of)
#' @param labels codebook_check's rows for these columns, in the same order
#'   (label, value_labels, question), or NULL
#' @param kept,dropped,other lists of character vectors: the groups kept
#'   and dropped in this file, and the groups of the other data files
#' @param code_files,omv_files,jasp_files paths of the deposit's code,
#'   jamovi and JASP files
#' @param code_statements the statements of the code files
#'   (.code_score_statements()), when already read: a deposit's scripts are
#'   then not read again for each of its data files
#' @param max_cols sets with more columns are left out
#' @returns a data frame with one row per set: source, info (the group's
#'   reason or score column, else NA) and the list column columns
#' @noRd
.scale_candidate_sets <- function(nm, columns, labels = NULL, kept = list(),
                                  dropped = list(), other = list(),
                                  code_files = character(0),
                                  omv_files = character(0),
                                  jasp_files = character(0),
                                  code_statements = NULL, max_cols = 200L) {
  out <- list()
  derived <- function(x) if (x %in% names(columns)) !is.na(columns[[x]]) & nzchar(columns[[x]]) else FALSE
  ident <- nm[columns$role %in% "identifier" | derived("copy_of") | derived("score_of")]
  copy_of <- if ("copy_of" %in% names(columns)) as.character(columns$copy_of) else
    rep(NA_character_, length(nm))
  # the column a recoded copy copies, when it is in this file (copies of
  # copies followed); any other column as it is
  original <- function(x) {
    for (k in 1:3) {
      o <- copy_of[match(x, nm)]
      x <- ifelse(!is.na(o) & nzchar(o) & o %in% nm, o, x)
    }
    unique(x)
  }
  add <- function(source, sets, info = NA_character_, copies = FALSE) {
    info <- rep_len(info, length(sets))
    for (i in seq_along(sets)) {
      cols <- nm[nm %in% setdiff(if (copies) original(sets[[i]]) else sets[[i]], ident)]
      if (length(cols) < 2 || length(cols) > max_cols) next
      out[[length(out) + 1L]] <<- data.frame(source = source, info = info[i],
                                            columns = I(list(cols)))
    }
  }
  col_of <- function(df, x) if (!is.null(df) && x %in% names(df)) as.character(df[[x]]) else
    rep(NA_character_, length(nm))
  add("kept", kept, names(kept) %||% NA_character_)
  add("dropped", dropped, names(dropped) %||% NA_character_)
  if (length(nm)) {
    tmpl <- .name_template(nm)
    add("number_any", unname(Filter(function(x) length(x) >= 3,
                                    split(nm[!is.na(tmpl)], tmpl[!is.na(tmpl)]))))
    add("word_start", c(.runs_of(.two_letters(.name_first_part(nm)), nm),
                        .runs_of(.two_letters(.name_all_but_last(nm)), nm)))
    mn <- suppressWarnings(as.numeric(col_of(columns, "min")))
    mx <- suppressWarnings(as.numeric(col_of(columns, "max")))
    rk <- ifelse(is.finite(mn) & is.finite(mx) & mx > mn, paste(mn, mx), NA_character_)
    add("same_range", .runs_of(rk, nm))
    vl <- col_of(labels, "value_labels"); vl[!is.na(vl) & !nzchar(vl)] <- NA
    add("value_labels", .runs_of(vl, nm))
    add("label_start", .label_start_sets(col_of(labels, "label"), nm))
    q <- col_of(labels, "question"); q[!is.na(q) & nchar(q) < 10] <- NA
    add("question", .runs_of(q, nm))
  }
  if ((length(code_files) || !is.null(code_statements)) && length(nm)) {
    st <- code_statements %||%
      tryCatch(.code_score_statements(code_files), error = function(e) NULL)
    for (i in .code_statements_for(st, nm)) {
      cols <- .code_statement_columns(st[i, ], nm, attr(st, "sets"))
      add(switch(st$kind[i], score = "script_score", reliability = "script_reliability",
                 "script_measurement"), list(cols), copies = TRUE)
    }
  }
  if (length(omv_files) && length(nm)) {
    low <- tolower(nm)
    for (f in unlist(lapply(omv_files, .omv_formulas))) add("omv_formula", list(nm[low %in% tolower(.formula_names(f))]), copies = TRUE)
  }
  if (length(c(omv_files, jasp_files)) && length(nm)) {
    low <- tolower(nm)
    for (s in unlist(lapply(c(omv_files, jasp_files), .analysis_item_sets), recursive = FALSE))
      add(if (s$kind == "reliability") "analysis_reliability" else "analysis_measurement",
          list(nm[low %in% tolower(s$items)]), copies = TRUE)
  }
  if (length(other) && length(nm)) {
    key <- .norm_name(nm)
    add("other_file", Filter(function(x) length(x) >= 3,
                             lapply(other, function(g) nm[key %in% .norm_name(g)])))
  }
  if (length(nm)) {
    tmpl <- .name_template(nm)
    pr <- Filter(function(x) length(x) == 2, split(nm[!is.na(tmpl)], tmpl[!is.na(tmpl)]))
    last <- vapply(.name_parts(nm), function(p) if (length(p)) p[length(p)] else "", "")
    abl <- ifelse(grepl("[0-9]$", last), NA_character_, .two_letters(.name_all_but_last(nm)))
    pr2 <- Filter(function(x) length(x) == 2, .runs_of(abl, nm, 2L))
    add("pair_name", Filter(function(x) { r <- rk[match(x, nm)]; !anyNA(r) && r[1] == r[2] },
                            unname(c(pr, pr2))))
    add("number_pos", .number_pos_sets(nm))
    add("range_gap", .runs_gap(rk, nm))
  }
  so <- col_of(columns, "score_of")
  for (j in which(!is.na(so))) {
    cols <- .score_of_columns(so[j], nm)
    if (length(cols)) add("score_col", list(cols), nm[j])
  }
  if (!length(out)) return(data.frame(source = character(), info = character(),
                                      columns = I(list())))
  do.call(rbind, out)
}

#' Pools sets of columns into candidates
#'
#' Sets are taken in the order of their sources (.scale_candidate_sources):
#' a set whose Jaccard similarity with a candidate made already is at least
#' `min_j` joins it, otherwise it makes a new candidate with its columns. A
#' candidate has a source when any set of that source has Jaccard >= `min_j`
#' with the candidate's columns.
#'
#' @param sets the sets (.scale_candidate_sets())
#' @param min_j the Jaccard similarity at which two sets are one candidate
#' @returns a data frame with one row per candidate: the list column columns,
#'   one logical column per source, and info_kept, info_dropped,
#'   info_score_col (the info of the first such set, else NA)
#' @noRd
.scale_candidates_pool <- function(sets, min_j = .8) {
  sets <- sets[order(match(sets$source, .scale_candidate_sources)), , drop = FALSE]
  # every candidate is the columns of one set, so the Jaccard similarities of
  # all pairs of sets, computed once, answer every comparison below
  J <- .jaccard_matrix(sets$columns)
  chosen <- integer(0)
  for (i in seq_along(sets$columns)) {
    if (!length(chosen) || max(J[i, chosen]) < min_j) chosen <- c(chosen, i)
  }
  cands <- unclass(sets$columns)[chosen]
  close <- J[, chosen, drop = FALSE] >= min_j
  out <- data.frame(row.names = seq_along(cands))
  out$columns <- I(cands)
  for (k in .scale_candidate_sources) {
    out[[k]] <- colSums(close & sets$source == k) > 0
  }
  for (k in c("kept", "dropped", "score_col")) {
    out[[paste0("info_", k)]] <- vapply(seq_along(cands), function(j) {
      i <- which(sets$source == k & close[, j])
      if (length(i)) sets$info[i[1]] else NA_character_
    }, character(1))
  }
  out
}

# Jaccard similarities of all pairs of sets of names, as a matrix; the same
# numbers as .jaccard(), from a table of which set holds which name.
.jaccard_matrix <- function(sets) {
  sets <- lapply(sets, unique)
  n <- length(sets)
  if (!n) return(matrix(numeric(0), 0, 0))
  u <- unique(unlist(sets))
  m <- matrix(0, n, length(u))
  m[cbind(rep(seq_len(n), lengths(sets)), match(unlist(sets), u))] <- 1
  inter <- tcrossprod(m)
  size <- lengths(sets)
  uni <- outer(size, size, "+") - inter
  J <- inter / uni
  J[uni == 0] <- 0
  J
}

# Jaccard similarity of two sets: the share of their union they share.
.jaccard <- function(a, b) {
  u <- length(union(a, b))
  if (!u) 0 else length(intersect(a, b)) / u
}

# Names compared without case and without anything but letters and digits.
.norm_name <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))

# The parts of names, split at brackets, dots, underscores, spaces and dashes.
.name_parts <- function(x) strsplit(x, "[\\[\\]._ -]+", perl = TRUE)

# The first part of a name of at least 2 parts, else NA.
.name_first_part <- function(nm) vapply(.name_parts(nm), function(p)
  if (length(p) >= 2) p[1] else NA_character_, character(1))

# All parts of a name but the last, for a name of at least 2 parts, else NA.
.name_all_but_last <- function(nm) vapply(.name_parts(nm), function(p)
  if (length(p) >= 2) paste(p[-length(p)], collapse = "_") else NA_character_, character(1))

# A key with at least 2 letters, in lower case, else NA.
.two_letters <- function(k) ifelse(!is.na(k) & nchar(gsub("[^A-Za-z]", "", k)) >= 2,
                                   tolower(k), NA_character_)

# A name with its last number replaced by #, for names with a letter and a
# number, else NA (bfi_12 -> bfi_#, q3a -> q#a).
.name_template <- function(nm) {
  tmpl <- sub("[0-9]+([^0-9]*)$", "#\\1", nm)
  tmpl[!grepl("#", tmpl) | !grepl("[A-Za-z]", tmpl)] <- NA_character_
  tmpl
}

# The runs of at least n neighbouring columns with the same key, as names.
.runs_of <- function(key, nm, n = 3L) lapply(.item_runs(key, n), function(b) nm[b])

# The runs of at least n columns with the same key in which neighbouring
# members are at most `gap` other columns apart; only the runs that skip a
# column (.runs_of() gives the others).
.runs_gap <- function(key, nm, n = 3L, gap = 2L) {
  out <- list()
  ok <- !is.na(key)
  for (k in unique(key[ok])) {
    p <- which(ok & key == k)
    if (length(p) < n) next
    for (b in split(p, cumsum(c(TRUE, diff(p) > gap + 1L)))) {
      if (length(b) >= n && max(b) - min(b) + 1L > length(b)) out[[length(out) + 1L]] <- nm[b]
    }
  }
  out
}

# For each pair of neighbouring labels, their shared beginning up to its last
# separator (: ? . ) ] -), when at least 15 characters long; a run of
# neighbouring pairs with the same shared beginning is one set of columns
# (of at least n).
.label_start_sets <- function(lab, nm, n = 3L) {
  len <- length(lab)
  if (len < n) return(list())
  pk <- rep(NA_character_, len - 1L)
  for (i in seq_len(len - 1L)) {
    a <- lab[i]; b <- lab[i + 1L]
    if (is.na(a) || is.na(b)) next
    m <- min(nchar(a), nchar(b))
    if (!m) next
    d <- which(substring(a, 1:m, 1:m) != substring(b, 1:m, 1:m))[1]
    p <- substr(a, 1, if (is.na(d)) m else d - 1L)
    p <- sub("[^:?.)\\]-]*$", "", p)
    if (nchar(p) >= 15) pk[i] <- p
  }
  out <- list()
  for (b in .item_runs(pk, 1L)) {
    cols <- nm[c(b, max(b) + 1L)]
    if (length(cols) >= n) out[[length(out) + 1L]] <- cols
  }
  out
}

# Names that are the same apart from a number that is not their last one:
# for every such number, the name with it replaced by #; the groups of at
# least 3 columns per template.
.number_pos_sets <- function(nm) {
  mm <- gregexpr("[0-9]+", nm)
  tl <- character(0); tj <- integer(0)
  for (j in seq_along(nm)) {
    st <- mm[[j]]
    if (st[1] == -1L || length(st) < 2) next
    len <- attr(st, "match.length")
    for (i in seq_len(length(st) - 1L)) {
      tl <- c(tl, paste0(substr(nm[j], 1, st[i] - 1L), "#", substring(nm[j], st[i] + len[i])))
      tj <- c(tj, j)
    }
  }
  keep <- grepl("[A-Za-z]", tl)
  g <- split(tj[keep], tolower(tl[keep]))
  unname(lapply(Filter(function(x) length(unique(x)) >= 3, g), function(x) nm[sort(unique(x))]))
}

# The columns a stored score column is the mean or sum of, from data_check's
# score_of ("mean of 2 items: a and b", "sum of 7 items, ...: a to b"); the
# columns from the first to the last named one, in the file's order.
.score_of_columns <- function(score_of, nm) {
  span <- sub("^.*: ", "", score_of)
  ends <- strsplit(span, " (and|to) ")[[1]]
  if (length(ends) != 2) return(character(0))
  a <- match(ends[1], nm); b <- match(ends[2], nm)
  if (is.na(a) || is.na(b) || b <= a) return(character(0))
  if (grepl(" and ", span, fixed = TRUE)) nm[c(a, b)] else nm[a:b]
}

# The formulas of the computed variables of a jamovi (.omv) file; none for a
# file that is missing or cannot be read.
.omv_formulas <- function(path) {
  if (!isTRUE(file.exists(path))) return(character(0))
  m <- tryCatch({
    con <- unz(path, "metadata.json")
    on.exit(close(con))
    .read_archive_json(con, simplifyVector = FALSE)
  }, error = function(e) NULL, warning = function(w) NULL)
  f <- unlist(lapply(m$dataSet$fields %||% list(), function(x)
    if (nzchar(x$formula %||% "")) x$formula else NULL))
  f %||% character(0)
}

# The sets of items that the analyses stored in a JASP (.jasp) or jamovi
# (.omv) file state measure one thing: the items of a reliability analysis,
# and the items of each factor of a confirmatory factor analysis or of the
# measurement part of an SEM model. An exploratory factor analysis or a
# principal component analysis is left out: it is run over items whose
# grouping is not yet known, often of several scales. Returns a list of
# list(kind = "reliability" or "measurement", items); none for a file that is
# missing or cannot be read. At most `max_analyses` analyses are read.
.analysis_item_sets <- function(path, max_analyses = 200L) {
  if (!isTRUE(file.exists(path))) return(list())
  ext <- tolower(tools::file_ext(path))
  out <- tryCatch(if (ext == "jasp") .jasp_item_sets(path, max_analyses) else
    if (ext == "omv") .omv_item_sets(path, max_analyses) else list(),
    error = function(e) list(), warning = function(w) list())
  Filter(function(s) length(s$items) >= 2, out)
}

# The item sets of a .jasp file's analyses.json: the variables of each
# reliability analysis (ReliabilityAnalysis, unidimensionalReliability...,
# reliabilityUniDim...), the indicators of each factor of a
# confirmatoryFactorAnalysis, and the factors of each SEM model's syntax as
# its author wrote it (modelOriginal, else model). JASP 0.19 and later store a
# list of variables as list(types, value), older versions as a plain list.
.jasp_item_sets <- function(path, max_analyses = 200L) {
  if (!"analyses.json" %in% utils::unzip(path, list = TRUE)$Name) return(list())
  con <- unz(path, "analyses.json")
  on.exit(close(con))
  a <- .read_archive_json(con, simplifyVector = FALSE)
  al <- utils::head(a$analyses %||% a, max_analyses)
  vals <- function(v) as.character(unlist(if (is.list(v) && !is.null(v$value)) v$value else v))
  out <- list()
  for (x in al) {
    nm <- as.character(x$name %||% "")
    op <- x$options %||% list()
    if (grepl("reliab", nm, ignore.case = TRUE) && !is.null(op$variables)) {
      out[[length(out) + 1L]] <- list(kind = "reliability", items = vals(op$variables))
    } else if (identical(nm, "confirmatoryFactorAnalysis")) {
      for (f in op$factors %||% list())
        out[[length(out) + 1L]] <- list(kind = "measurement", items = vals(f$indicators))
    } else if (grepl("^SEM", nm)) {
      for (m in op$models %||% list(op)) {
        syn <- m$syntax %||% m$model
        syn <- if (is.list(syn)) syn$modelOriginal %||% syn$model else syn
        if (!is.character(syn)) next
        for (f in .code_measurement_models(unlist(strsplit(syn, "\n", fixed = TRUE))))
          out[[length(out) + 1L]] <- list(kind = "measurement", items = f$items)
      }
    }
  }
  out
}

# The item sets of a .omv file's analyses, from the R call jamovi stores
# with each analysis (.omv_extract_syntax()): the vars of a reliability
# analysis (jmv::reliability), the vars of each factor of a confirmatory
# factor analysis (jmv::cfa), and the factors of any lavaan model in the call
# (F =~ a + b).
.omv_item_sets <- function(path, max_analyses = 200L) {
  ent <- utils::unzip(path, list = TRUE)
  ent <- utils::head(ent[basename(ent$Name) == "analysis", , drop = FALSE], max_analyses)
  out <- list()
  for (i in seq_len(nrow(ent))) {
    con <- unz(path, ent$Name[i], open = "rb")
    raw <- readBin(con, "raw", n = ent$Length[i])
    close(con)
    raw[raw < as.raw(32) | raw > as.raw(126)] <- as.raw(32)
    syn <- .omv_extract_syntax(rawToChar(raw))
    fn <- sub("^[A-Za-z0-9.]+::([A-Za-z0-9_.]+).*$", "\\1", syn)
    if (identical(fn, "reliability")) {
      v <- .call_name_lists(syn, "vars")
      if (length(v)) out[[length(out) + 1L]] <- list(kind = "reliability", items = v[[1]])
    } else if (identical(fn, "cfa")) {
      for (v in .call_name_lists(syn, "vars"))
        out[[length(out) + 1L]] <- list(kind = "measurement", items = v)
    }
    if (grepl("=~", syn, fixed = TRUE)) {
      model <- gsub("\\\\n", "\n", syn)
      for (f in .code_measurement_models(unlist(strsplit(model, "\n", fixed = TRUE))))
        out[[length(out) + 1L]] <- list(kind = "measurement", items = f$items)
    }
  }
  out
}

# The lists of names given to the argument `arg` in an R call: each
# `arg = vars(a, b)` or `arg = c("a", "b")`, as a character vector of the
# names without their backticks or quotes.
.call_name_lists <- function(syn, arg) {
  m <- gregexpr(paste0("\\b", arg, "\\s*=\\s*(vars|c)\\s*\\("), syn, perl = TRUE)[[1]]
  if (m[1] == -1) return(list())
  chars <- strsplit(syn, "", fixed = TRUE)[[1]]
  lapply(seq_along(m), function(i) {
    open <- m[i] + attr(m, "match.length")[i] - 1L
    depth <- 0L; end <- length(chars)
    for (k in open:length(chars)) {
      if (chars[k] == "(") depth <- depth + 1L
      else if (chars[k] == ")") { depth <- depth - 1L; if (depth == 0L) { end <- k; break } }
    }
    inner <- paste(chars[(open + 1L):(end - 1L)], collapse = "")
    v <- trimws(strsplit(inner, ",", fixed = TRUE)[[1]])
    v <- gsub("^[`\"']|[`\"']$", "", v)
    v[nzchar(v)]
  })
}

# The names a formula uses: names in backticks (which may hold spaces or
# brackets), then bare names.
.formula_names <- function(f) {
  bt <- gsub("`", "", regmatches(f, gregexpr("`[^`]+`", f))[[1]])
  rest <- gsub("`[^`]+`", " ", f)
  unique(c(bt, regmatches(rest, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", rest))[[1]]))
}

#' What is known about each candidate set of columns
#'
#' Per candidate, from the columns and their answers (the properties the
#' decision rule weighs, .scale_candidates_select()):
#'   * contiguous: the columns stand next to each other;
#'   * one_template, numbers_in_order: the names are one name with a number
#'     (.name_template()), and the numbers run 1 by 1;
#'   * same_range, same_value_labels, same_answer_set: every column has the
#'     same lowest and highest answer, the same value labels, the same set of
#'     answers (data_check's answer_set);
#'   * share_likert, share_labelled, share_in_code: the share of columns
#'     data_check calls Likert items, that have a variable label, whose name
#'     the code files use;
#'   * rating_like: the answers look like ratings
#'     (.scale_block_is_ratinglike());
#'   * share_not_whole: the share of numeric columns holding numbers that are
#'     not whole (data_check's whole);
#'   * waves: the names differ only in a measurement wave (.waves_set());
#'   * n_complete, alpha, alpha_as_stored, mean_r (.scale_reliability()),
#'     mean_r_pairwise: the rows that answered every column, Cronbach's
#'     alpha with and without reversing items, the mean correlation between
#'     the columns over complete rows and over the pairs of answers;
#'   * score_exact, score_rounded: another column of the file is the
#'     candidate's mean or sum (.stored_score_of()), as stored or after
#'     rounding; info_score_exact, info_score_rounded name it.
#'
#' @param cands the candidates (.scale_candidates_pool())
#' @param columns data_check's rows for the file's columns, in the file's
#'   order (source_file, column_name, min, max, role, concept, answer_set,
#'   representation, whole)
#' @param labels codebook_check's rows for the same columns, or NULL
#' @param df the file's data (a preview), or NULL
#' @param code_text the text of the deposit's code files, in lower case
#' @param code_names the names that text uses (.code_name_index()), when the
#'   caller has them already; made from `code_text` otherwise
#' @returns cands with the properties added
#' @noRd
.scale_candidate_properties <- function(cands, columns, labels = NULL, df = NULL,
                                        code_text = "", code_names = NULL) {
  if (is.null(code_names) && nzchar(code_text))
    code_names <- tryCatch(.code_name_index(strsplit(code_text, "\n", fixed = TRUE)[[1]]),
                           error = function(e) NULL)
  nm <- columns$column_name
  src <- columns$source_file[1]
  # (whether the code uses each column's name, asked once for the columns
  # that are in a candidate set: a column is in many sets)
  in_code <- rep(NA, length(nm))
  if (nzchar(code_text)) {
    asked <- unique(match(unlist(cands$columns), nm))
    in_code[asked] <- vapply(tolower(nm[asked]), function(x) .code_uses_name(x, code_names, code_text), logical(1))
  }
  col_of <- function(d, x) if (!is.null(d) && x %in% names(d)) as.character(d[[x]]) else
    rep(NA_character_, length(nm))
  all_same <- function(v) all(!is.na(v) & nzchar(v)) && length(unique(v)) == 1
  Y <- NULL
  if (!is.null(df)) {
    idc <- intersect(nm[columns$role %in% "identifier"], names(df))
    Y <- .numeric_matrix(df[, setdiff(names(df), idc), drop = FALSE])
    keep <- colSums(!is.na(Y)) >= 20 &
      apply(Y, 2, function(v) isTRUE(stats::sd(v, na.rm = TRUE) > 0))
    Y <- Y[, keep, drop = FALSE]
    dec <- apply(Y, 2, .decimals_of)
  }
  rows <- lapply(cands$columns, function(cols) {
    p <- match(cols, nm)
    r <- list()
    r$contiguous <- max(p) - min(p) + 1 == length(p)
    tmpl <- sub("[0-9]+([^0-9]*)$", "#\\1", cols)
    nums <- suppressWarnings(as.integer(sub("^.*?([0-9]+)[^0-9]*$", "\\1", cols)))
    r$one_template <- all(grepl("#", tmpl)) && length(unique(tmpl)) == 1
    r$numbers_in_order <- r$one_template && !anyNA(nums) && all(diff(nums) == 1)
    mn <- suppressWarnings(as.numeric(col_of(columns, "min")[p]))
    mx <- suppressWarnings(as.numeric(col_of(columns, "max")[p]))
    r$same_range <- all(is.finite(mn) & is.finite(mx)) && all_same(paste(mn, mx))
    r$same_value_labels <- all_same(col_of(labels, "value_labels")[p])
    r$same_answer_set <- all_same(col_of(columns, "answer_set")[p])
    r$share_likert <- mean(col_of(columns, "concept")[p] %in% "likert")
    lab <- col_of(labels, "label")[p]
    r$share_labelled <- mean(!is.na(lab) & nzchar(lab))
    r$share_in_code <- if (nzchar(code_text)) mean(in_code[p]) else NA_real_
    r$rating_like <- isTRUE(.scale_block_is_ratinglike(cols, src, columns))
    nu <- col_of(columns, "representation")[p] %in% "numeric"
    r$share_not_whole <- if (any(nu)) mean(col_of(columns, "whole")[p][nu] %in% "FALSE") else 0
    r$waves <- .waves_set(cols)
    r$n_complete <- r$alpha <- r$alpha_as_stored <- r$mean_r <- r$mean_r_pairwise <- NA_real_
    r$info_score_exact <- r$info_score_rounded <- NA_character_
    if (!is.null(df) && all(cols %in% names(df))) {
      X <- .numeric_matrix(df[, cols, drop = FALSE])
      yk <- !colnames(Y) %in% cols
      sc <- .stored_score_of(X, Y[, yk, drop = FALSE], dec[yk])
      r$info_score_exact <- sc[["exact"]]; r$info_score_rounded <- sc[["rounded"]]
      rel <- tryCatch(.scale_reliability(df[, cols, drop = FALSE], min_rows = 10L),
                      error = function(e) NULL)
      if (!is.null(rel)) {
        r$n_complete <- rel$n_complete; r$alpha <- rel$alpha
        r$alpha_as_stored <- rel$alpha_as_stored; r$mean_r <- rel$mean_r
      }
      R <- suppressWarnings(stats::cor(X, use = "pairwise.complete.obs"))
      r$mean_r_pairwise <- mean(R[upper.tri(R)], na.rm = TRUE)
    }
    r$score_exact <- !is.na(r$info_score_exact)
    r$score_rounded <- !is.na(r$info_score_rounded)
    as.data.frame(r)
  })
  cbind(cands, do.call(rbind, rows))
}

# Whether code uses a name, asked for every column of every candidate set of
# every data file. Searching the whole text of the code for each name took
# almost all of codebook_check's time for a deposit whose code files hold tens
# of megabytes (osf.io/as2tq, r8swx_v3: the server stopped the check after 70
# minutes). The names are collected once instead (.code_name_index()), and
# each name is then looked up (.code_uses_name()), with the same answer as
# the search: the name stands in the text with no letter, digit, underscore
# or full stop before it and no letter, digit or underscore after it.
#
# `lines`: the lines of the code, in lower case. Returns an environment with
# `runs`, every unbroken run of letters, digits, underscores and full stops
# in the code, and each such run cut off before each of its full stops
# ("dat.item1.mean" also gives "dat" and "dat.item1"), as the names of an
# environment; and `asked`, the answers given so far.
.code_name_max <- 1000L
.code_name_index <- function(lines) {
  runs <- unique(unlist(lapply(split(lines, ceiling(seq_along(lines) / 20000)), function(part)
    unique(unlist(regmatches(part, gregexpr("[a-z0-9_.]+", part))))), use.names = FALSE))
  dotted <- runs[grepl(".", runs, fixed = TRUE)]
  cut <- unique(unlist(lapply(dotted, function(r) {
    at <- gregexpr(".", r, fixed = TRUE)[[1]]
    at <- at[at > 1L]
    if (length(at)) substring(r, 1L, at - 1L) else character(0)
  }), use.names = FALSE))
  all <- unique(c(runs, cut))
  # (a run of more than .code_name_max bytes cannot be a name in R, and made
  # the index fail for code with compressed JavaScript or an image stored as
  # text: every name was then searched for in the whole text. No such run is
  # indexed; a name that long is searched for, see .code_uses_name())
  all <- all[!is.na(all) & nzchar(all) & nchar(all, type = "bytes") <= .code_name_max]
  index <- new.env(parent = emptyenv())
  index$runs <- list2env(stats::setNames(rep(list(TRUE), length(all)), all),
                         envir = new.env(hash = TRUE, parent = emptyenv(), size = length(all)))
  index$asked <- new.env(hash = TRUE, parent = emptyenv())
  index
}

# Whether the code uses the name `x` (lower case): looked up in `index`
# (.code_name_index()) when the name has only letters, digits, underscores and
# full stops; any other name (with a space or a hyphen, say) is searched for in
# `code_text`, once per name.
.code_uses_name <- function(x, index, code_text) {
  # (the name as it is written must stand in the text at all, which is
  # searched for much faster than with what may stand around it)
  search <- function() grepl(x, code_text, fixed = TRUE) &&
    grepl(paste0("(?<![a-z0-9_.])", .regex_escape(x), "(?![a-z0-9_])"), code_text, perl = TRUE)
  # without an index (the names could not be collected), or without a name
  if (is.null(index) || is.na(x) || !nzchar(x) || nchar(x, type = "bytes") > .code_name_max) return(search())
  if (grepl("^[a-z0-9_.]+$", x) && nchar(x, type = "bytes") <= .code_name_max)
    return(exists(x, envir = index$runs, inherits = FALSE))
  # a name with other characters ("theta_mu[1]") stands in the text only
  # where the part before its first other character ("theta_mu") stands
  # there as a name of its own, which the index says without a search
  first <- regmatches(x, regexpr("^[a-z0-9_.]+", x))
  if (length(first) && nchar(first, type = "bytes") <= .code_name_max && nchar(first) < nchar(x) &&
      !exists(first, envir = index$runs, inherits = FALSE)) return(FALSE)
  key <- paste0("name:", x)
  known <- index$asked[[key]]
  if (is.null(known)) {
    known <- search()
    index$asked[[key]] <- known
  }
  known
}

#' What a data file and its deposit say about scales as a whole
#'
#' @param columns data_check's rows for the file's columns
#' @param paper_text the text of the paper ("" when there is none)
#' @param files the names (or paths) of the deposit's files
#' @param deposit what the text and the files say, when the caller has it
#'   already (.scale_deposit_features())
#' @returns a list: rating_share (the share of the file's columns that are
#'   ratings: numbers from at least -3 to at most 11, with 2 to 11 distinct
#'   values), paper_scales (the paper mentions scale, subscale, Likert,
#'   questionnaire, inventory, Cronbach or alpha at least 3 times), docs (the
#'   deposit has a pdf, docx, txt or md file whose name suggests a
#'   questionnaire, materials or codebook)
#' @noRd
.scale_file_features <- function(columns, paper_text = "", files = character(0),
                                 deposit = .scale_deposit_features(paper_text, files)) {
  mn <- suppressWarnings(as.numeric(columns$min)); mx <- suppressWarnings(as.numeric(columns$max))
  nu <- suppressWarnings(as.numeric(columns$n_unique))
  rating <- is.finite(mn) & is.finite(mx) & mn >= -3 & mx <= 11 & !is.na(nu) & nu >= 2 & nu <= 11
  c(list(rating_share = if (length(rating)) round(mean(rating), 3) else 0), deposit)
}

# The features of .scale_file_features() that are the same for every data
# file of a deposit (paper_scales, docs): .scale_groups_by_rule() asks them
# once per paper, as a deposit can have thousands of data files.
.scale_deposit_features <- function(paper_text = "", files = character(0)) {
  txt <- tolower(paste(paper_text, collapse = " "))
  hits <- lengths(regmatches(txt, gregexpr(
    "\\b(scales?|subscales?|likert|questionnaires?|inventory|cronbach|alpha)\\b", txt)))
  b <- tolower(basename(files))
  list(paper_scales = hits >= 3,
       docs = any(tools::file_ext(b) %in% c("pdf", "docx", "txt", "md") &
                    grepl(.scale_doc_re, b) & !grepl("paper_text", b)))
}

# The columns of data_check's table that say which file a column is in: they
# differ between two copies of a table, and change nothing about its scales
# (see .scale_groups_by_rule()).
.scale_own_file_cols <- c("paper_id", "repo_url", "source_file", "sheet", "group")

# Words in a file name that suggest a questionnaire, materials or a codebook.
.scale_doc_re <- paste0("questionnaire|survey|material|measure|item|instrument|scale|",
                        "fragebogen|appendix|supplement|codebook|stimuli|method")

# Is the part of the names that differs a measurement wave? Then the set is
# one measure repeated over time (IRQ_W1, IRQ_W2, IRQ_W3; T1_mood, T2_mood;
# score_pre, score_post), not the items of a scale. The common start and end
# of the names are removed; what is left must be a number right after a time
# word (w, t, wave, time, session, day, visit, week ...) or a time word itself.
.waves_set <- function(nm) {
  if (length(nm) < 2) return(FALSE)
  cp <- function(s) {
    n <- min(nchar(s)); i <- 0L
    while (i < n && length(unique(substr(s, i + 1L, i + 1L))) == 1L) i <- i + 1L
    substr(s[1], 1L, i)
  }
  rv <- function(s) vapply(strsplit(s, ""), function(z) paste(rev(z), collapse = ""), character(1))
  nm <- tolower(nm); p <- cp(nm); sfx <- rv(cp(rv(nm)))
  if (nchar(p) + nchar(sfx) >= min(nchar(nm))) return(FALSE)
  v <- substr(nm, nchar(p) + 1L, nchar(nm) - nchar(sfx))
  tm <- "(w|t|wave|time|tp|session|sess|day|visit|week|month|year|y|occasion)"
  # for whole time words, the common parts are cut back to a separator
  # (score_pre, score_post share "score_p")
  p2 <- sub("[^_.]*$", "", p); s2 <- sub("^[^_.]*", "", sfx)
  v2 <- substr(nm, nchar(p2) + 1L, nchar(nm) - nchar(s2))
  (grepl(paste0("(^|[_.])", tm, "[_.]?$"), p) && all(grepl("^[0-9]+$", v))) ||
    all(grepl(paste0("^", tm, "[_.]?[0-9]+$|^(pre|post|baseline|bl|fu|followup|follow_up)[0-9]*$"), v2))
}

# The columns of a table as a numeric matrix: labelled values and factors by
# their codes, text read as numbers where it can be.
.numeric_matrix <- function(df) {
  X <- lapply(df, function(x) {
    if (inherits(x, "haven_labelled") || is.factor(x)) x <- as.vector(unclass(x))
    if (!is.numeric(x)) x <- suppressWarnings(as.numeric(as.character(x)))
    as.numeric(x)
  })
  as.matrix(as.data.frame(X, check.names = FALSE))
}

# The fewest decimals (0 to 4) that hold every value of a column; NA when
# more are needed.
.decimals_of <- function(y) {
  y <- y[!is.na(y)]
  if (!length(y)) return(NA_integer_)
  for (v in 0:4) if (all(abs(y * 10^v - round(y * 10^v)) < 1e-6)) return(v)
  NA_integer_
}

# Is another column the mean or sum of the items X? Compared over the rows
# that answered every item (at least 20): a column is the score when it is
# within .006 of the mean or sum in 95% of them (exact), or within half its
# last decimal for a column stored with 1 to 4 decimals (rounded); also with
# the items that correlate negatively with the others reversed
# (.reversed_items(): lowest + highest - x). Y: the numeric columns that may
# be a score; dec: their decimals (.decimals_of()). Returns c(exact = ,
# rounded = ), each "column (how)" or NA.
.stored_score_of <- function(X, Y, dec) {
  out <- c(exact = NA_character_, rounded = NA_character_)
  ok <- if (is.matrix(X)) which(rowSums(is.na(X)) == 0) else which(stats::complete.cases(X))
  if (length(ok) < 20 || is.null(Y) || !ncol(Y)) return(out)
  Xo <- X[ok, , drop = FALSE]
  versions <- list(stored = Xo)
  rev <- tryCatch(.reversed_items(Xo), error = function(e) logical(0))
  if (length(rev) && any(rev)) {
    fl <- Xo; lim <- range(Xo); fl[, rev] <- sum(lim) - fl[, rev]; versions$reversed <- fl
  }
  head <- seq_len(min(50, length(ok)))
  # Comparing every column of Y on these rows for each candidate set took
  # most of the search's time in a wide table. A column that is the score
  # may differ in at most 5% of the rows of `head`, so in one more row than
  # that (`few`: 3 of 50) it agrees at least once: only the columns that do
  # (within the widest tolerance) are compared on `head`, and on all rows.
  few <- head[seq_len(min(length(head), floor(length(head) * .05 + 1e-9) + 1L))]
  Yf <- Y[ok[few], , drop = FALSE]
  # a score rounded to whole numbers is too coarse to be evidence: rounding
  # counts only for columns stored with 1 to 4 decimals
  tol_r <- ifelse(is.na(dec) | dec == 0, .006, pmax(.006, 0.5 * 10^-dec + 1e-9))
  for (v in names(versions)) for (how in c("mean", "sum")) {
    t <- if (how == "mean") rowMeans(versions[[v]]) else rowSums(versions[[v]])
    Df <- abs(Yf - t[few])
    may <- which(colSums(Df <= rep(tol_r, each = nrow(Df)) & !is.na(Df)) >= 1)
    if (!length(may)) next
    Dh <- abs(Y[ok[head], may, drop = FALSE] - t[head])
    for (kind in c("exact", "rounded")) {
      if (!is.na(out[[kind]])) next
      tol <- if (kind == "exact") rep(.006, ncol(Y)) else tol_r
      pass <- may[colMeans(Dh <= rep(tol[may], each = nrow(Dh)) & !is.na(Dh)) >= .95]
      for (j in pass) {
        y <- Y[ok, j]; k <- !is.na(y)
        if (sum(k) >= 20 && mean(abs(y[k] - t[k]) <= tol[j]) >= .95) {
          out[[kind]] <- sprintf("%s (%s%s%s)", colnames(Y)[j], how,
                                 if (v == "reversed") ", reversed" else "",
                                 if (kind == "rounded") paste0(", ", dec[j], " decimals") else "")
          break
        }
      }
    }
  }
  out
}

# The sources whose sets are weak evidence alone: in a file full of ratings
# they count for more (the decision rule weighs them with the file's share
# of rating columns).
.scale_weak_sources <- c("number_any", "word_start", "same_range", "value_labels",
                         "label_start", "question", "pair_name", "number_pos", "range_gap")

#' The yes/no signals of each candidate, as the decision rule weighs them
#'
#' One column per signal, 1 for yes and 0 for no: each source
#' (.scale_candidate_sources; analysis_reliability and analysis_measurement
#' count as script_reliability and script_measurement) and score_exact; the
#' properties as thresholds
#' (rating_like; complete10: at least 10 complete rows; alpha_6,
#' alpha_stored_6: alpha at least .6 with items reversed, and as stored;
#' pair_r_2: mean pairwise correlation at least .2; contiguous,
#' one_template, numbers_in_order, same_range_prop (all columns have the same
#' answer range), same_value_labels, same_answer_set; likert, labelled,
#' in_code: at least 80% of the columns are Likert items, have a label, are
#' named in the code; three_plus: at least 3 columns; not_whole: half or more
#' of the numeric columns hold numbers that are not whole; waves); the
#' file's features (file_rating_share, a share; paper_scales; docs); and
#' file_rating_share times each weak source (.scale_weak_sources).
#'
#' @param cands candidates with their properties (.scale_candidate_properties())
#' @param features the file's features (.scale_file_features())
#' @returns a numeric data frame, one row per candidate
#' @noRd
.scale_rule_signals <- function(cands, features) {
  yes <- function(x) as.numeric(!is.na(x) & x)
  s <- data.frame(row.names = seq_len(nrow(cands)))
  for (k in c(.scale_candidate_sources, "score_exact")) s[[k]] <- yes(cands[[k]])
  # a reliability analysis or factor model stored in a JASP or jamovi file is
  # the same evidence as one written in a script: one signal each
  s$script_reliability <- pmax(s$script_reliability, s$analysis_reliability)
  s$script_measurement <- pmax(s$script_measurement, s$analysis_measurement)
  s$analysis_reliability <- s$analysis_measurement <- NULL
  s$rating_like <- yes(cands$rating_like)
  s$complete10 <- yes(cands$n_complete >= 10)
  s$alpha_6 <- yes(cands$alpha >= .6)
  s$alpha_stored_6 <- yes(cands$alpha_as_stored >= .6)
  s$pair_r_2 <- yes(cands$mean_r_pairwise >= .2)
  s$contiguous <- yes(cands$contiguous)
  s$one_template <- yes(cands$one_template)
  s$numbers_in_order <- yes(cands$numbers_in_order)
  s$same_range_prop <- yes(cands$same_range)
  s$same_value_labels <- yes(cands$same_value_labels)
  s$same_answer_set <- yes(cands$same_answer_set)
  s$likert <- yes(cands$share_likert >= .8)
  s$labelled <- yes(cands$share_labelled >= .8)
  s$in_code <- yes(cands$share_in_code >= .8)
  s$three_plus <- yes(lengths(cands$columns) >= 3)
  s$not_whole <- yes(cands$share_not_whole >= .5)
  s$waves <- yes(cands$waves)
  s$file_rating_share <- rep(features$rating_share %||% 0, nrow(s))
  s$paper_scales <- rep(as.numeric(isTRUE(features$paper_scales)), nrow(s))
  s$docs <- rep(as.numeric(isTRUE(features$docs)), nrow(s))
  for (k in .scale_weak_sources) s[[paste0("file_rating_share:", k)]] <- s$file_rating_share * s[[k]]
  s
}

#' The probability that each candidate is a scale
#'
#' A logistic regression on the signals (.scale_rule_signals()), with the
#' weights fitted on 500 labelled data files (.scale_rule_weights, made by
#' scienceverse-database/work/scale_eval/28_package_rule.R). A signal without
#' a weight counts as 0.
#'
#' @param signals the signals (.scale_rule_signals())
#' @param weights named weights: "(Intercept)" and one per signal
#' @returns the probabilities
#' @noRd
.scale_rule_probability <- function(signals, weights = .scale_rule_weights) {
  w <- weights[!is.na(weights)]
  lp <- rep(w[["(Intercept)"]] %||% 0, nrow(signals))
  for (k in intersect(names(w), names(signals))) lp <- lp + w[[k]] * signals[[k]]
  stats::plogis(lp)
}

#' Keeps the candidates that are likely scales and do not overlap
#'
#' Per file, the candidates with a probability of at least `threshold` are
#' taken from the most to the least likely (the larger first when equally
#' likely); a candidate is left out when more than `max_overlap` of its
#' columns are in one taken already. A candidate whose columns correlate
#' more than `max_r` on average (mean_r, .scale_candidate_properties()) is
#' never kept: such columns are copies or codings of one variable (a
#' sentence number from two sources, one gene in several assays), not the
#' items of a scale. Of 9,368 candidates in 499 labelled data files, 66 had
#' a mean correlation above .98 and none of them was a labelled scale; above
#' .95, 5 of 111 were.
#'
#' @param cands the candidates of one file (with the list column columns,
#'   and mean_r when known)
#' @param p their probabilities (.scale_rule_probability())
#' @param threshold the lowest probability a kept candidate has
#' @param max_overlap the largest share of a kept candidate's columns that
#'   may be in candidates kept before it
#' @param max_r the highest mean correlation between a kept candidate's
#'   columns
#' @returns a logical vector: which candidates are kept
#' @noRd
.scale_candidates_select <- function(cands, p, threshold = .3, max_overlap = .2, max_r = .98) {
  keep <- logical(nrow(cands))
  copies <- if ("mean_r" %in% names(cands))
    !is.na(cands$mean_r) & cands$mean_r > max_r else logical(nrow(cands))
  r <- which(!is.na(p) & p >= threshold & !copies)
  r <- r[order(-p[r], -lengths(cands$columns)[r])]
  taken <- character(0)
  for (j in r) {
    cl <- cands$columns[[j]]
    if (mean(cl %in% taken) > max_overlap) next
    keep[j] <- TRUE
    taken <- c(taken, cl)
  }
  keep
}

#' Chooses the scales of each data file with the selection rule
#'
#' Per data file: the candidate sets (.scale_candidate_sets(), with the
#' groups kept and dropped by .scale_groups_filter() as two of the
#' sources), pooled (.scale_candidates_pool()), described
#' (.scale_candidate_properties(), .scale_file_features()), judged with the
#' stored weights (.scale_rule_signals(), .scale_rule_probability()) and
#' chosen (.scale_candidates_select()). On 500 labelled data files, at
#' threshold .3 this found more of the labelled scales than the groups
#' alone, and more of the sets it reported were scales.
#'
#' A chosen set that is (nearly) a group keeps that group's name, source,
#' evidence and prefix; another chosen set takes the one scale name its
#' columns were given (labels_df), when at least half of them carry it.
#'
#' @param groups the groups before .scale_groups_filter()
#' @param kept the groups .scale_groups_filter() kept
#' @param previews the full tables of the data files, by source file
#' @param columns_df data_check's table
#' @param labels_df codebook_check's table (label, value_labels, question,
#'   scale, scale_confidence, scale_source)
#' @param structure_df data_check's structure (file_location, file_name,
#'   data_type, paper_id)
#' @param paper the paper or paperlist (for the text of the paper)
#' @param threshold,max_overlap see .scale_candidates_select()
#' @param weights see .scale_rule_probability()
#' @returns the chosen sets in the form of `groups`, with the columns
#'   rule_p (the probability) and rule_sources (the sources that proposed
#'   the set), and the attribute "dropped": the groups not chosen, in the
#'   form .scale_groups_filter() gives them, reason "selection rule" for a
#'   group .scale_groups_filter() had kept
#' @noRd
.scale_groups_by_rule <- function(groups, kept, previews, columns_df,
                                  labels_df = NULL, structure_df = NULL,
                                  paper = NULL, threshold = .3,
                                  max_overlap = .2,
                                  weights = .scale_rule_weights) {
  base <- data.frame(source_file = character(), prefix = character(),
                     scale = character(), confidence = character(),
                     scale_source = character(), n_columns = integer(),
                     max_item = integer(), totals_only = logical())
  base$columns <- I(list())
  base$evidence <- I(list())
  if (is.null(groups)) groups <- base
  if (!"evidence" %in% names(groups))
    groups$evidence <- I(rep(list(list()), nrow(groups)))
  gkey <- function(g) paste(g$source_file, vapply(g$columns, function(x)
    paste(sort(x), collapse = "\x01"), ""), sep = "\x02")
  was_kept <- gkey(groups) %in% if (is.null(kept)) character(0) else gkey(kept)
  dropped_in <- attr(kept, "dropped")
  sdf <- structure_df %||% data.frame()
  scol <- function(x) if (x %in% names(sdf)) as.character(sdf[[x]]) else rep(NA_character_, nrow(sdf))
  cdf <- columns_df %||% data.frame()
  ccol <- function(x) if (x %in% names(cdf)) as.character(cdf[[x]]) else rep(NA_character_, nrow(cdf))
  ldf <- labels_df %||% data.frame()
  lcol <- function(x) if (x %in% names(ldf)) as.character(ldf[[x]]) else rep(NA_character_, nrow(ldf))

  # what is shared by all data files of one paper: code, jamovi and JASP files, the
  # text of the paper and the names of the files
  paper_parts <- list()
  parts_of <- function(pid) {
    key <- if (is.na(pid)) "(no paper id)" else pid  # a list element named "" cannot be looked up
    if (!is.null(paper_parts[[key]])) return(paper_parts[[key]])
    mine <- is.na(pid) | is.na(scol("paper_id")) | scol("paper_id") %in% pid
    loc <- scol("file_location")[mine]
    ok <- !is.na(loc) & file.exists(loc)
    code <- loc[ok & scol("data_type")[mine] %in% "code"]
    omv <- loc[ok & tolower(tools::file_ext(loc)) %in% "omv"]
    jasp <- loc[ok & tolower(tools::file_ext(loc)) %in% "jasp"]
    # a copy of a script adds nothing to the text (.same_file_before())
    code_lines <- if (length(code)) tolower(unlist(lapply(
      utils::head(code[!.same_file_before(code)], 100), function(p)
        if (isTRUE(file.size(p) < 2e6)) tryCatch(code_read(p), error = function(e) "") else "")))
    code_text <- if (length(code)) paste(code_lines, collapse = "\n") else ""
    code_names <- if (nzchar(code_text)) tryCatch(.code_name_index(code_lines), error = function(e) NULL)
    p <- if (.is_paper(paper)) paper else if (inherits(paper, "scivrs_paperlist") && !is.na(pid) &&
                                              pid %in% names(paper)) paper[[pid]] else NULL
    txt <- if (.is_paper(p) && !is.null(p$text) && nrow(p$text)) as.character(p$text$text) else ""
    nm <- scol("file_name")[mine]
    st <- tryCatch(.code_score_statements(code), error = function(e) NULL)
    paper_parts[[key]] <<- list(code = code, statements = st, omv = omv, jasp = jasp, code_text = code_text,
                                code_names = code_names,
                                features = .scale_deposit_features(txt, nm[!is.na(nm)]))
    paper_parts[[key]]
  }

  out <- list()
  carried <- logical(nrow(groups))
  known <- new.env(parent = emptyenv())
  files <- intersect(names(previews), unique(ccol("source_file")))
  for (f in files) {
    d <- cdf[ccol("source_file") %in% f, , drop = FALSE]
    d <- d[!duplicated(d$column_name), , drop = FALSE]
    # columns of the export machinery (paradata: PsychoPy loop counters,
    # survey platform metadata; .scale_is_nonanalytic_col()) are not items
    para <- names(previews[[f]])[.scale_is_nonanalytic_col(previews[[f]])]
    d <- d[!d$column_name %in% para, , drop = FALSE]
    nm <- as.character(d$column_name)
    if (length(nm) < 2) next
    cb <- ldf[lcol("source_file") %in% f, , drop = FALSE]
    cb <- cb[match(nm, cb$column_name), , drop = FALSE]
    pid <- if ("paper_id" %in% names(d)) d$paper_id[1] else NA_character_
    pp <- parts_of(pid)
    gi <- which(groups$source_file == f)
    gk <- gi[was_kept[gi]]
    gd <- gi[!was_kept[gi]]
    same_paper <- groups$source_file != f
    if (!is.na(pid) && "paper_id" %in% names(cdf)) {
      pid_of <- cdf$paper_id[match(groups$source_file, cdf$source_file)]
      same_paper <- same_paper & (is.na(pid_of) | pid_of %in% pid)
    }
    other <- unname(groups$columns[same_paper & was_kept])
    sets <- .scale_candidate_sets(nm, d, cb,
                                  kept = stats::setNames(groups$columns[gk], gk),
                                  dropped = stats::setNames(groups$columns[gd], gd),
                                  other = other, code_statements = pp$statements,
                                  omv_files = pp$omv, jasp_files = pp$jasp)
    if (!nrow(sets)) next
    cands <- .scale_candidates_pool(sets)
    # an exact copy of a table read before (a deposit can hold the same data in
    # each of its repositories) has the properties found then
    same <- digest::digest(list(pid, unclass(cands$columns), as.list(d[setdiff(names(d), .scale_own_file_cols)]),
                             as.list(cb[intersect(c("label", "value_labels"), names(cb))]),
                             as.list(previews[[f]])), algo = "xxhash64")
    if (is.null(known[[same]])) {
      given <- names(cands)
      cands <- .scale_candidate_properties(cands, d, cb, previews[[f]], pp$code_text, pp$code_names)
      known[[same]] <- cands[setdiff(names(cands), given)]
    } else cands <- cbind(cands, known[[same]])
    feats <- .scale_file_features(d, deposit = pp$features)
    p <- .scale_rule_probability(.scale_rule_signals(cands, feats), weights)
    keep <- .scale_candidates_select(cands, p, threshold, max_overlap)
    srcs <- intersect(.scale_candidate_sources, names(cands))
    for (j in which(keep)) {
      cols <- cands$columns[[j]]
      g <- suppressWarnings(as.integer(c(cands$info_kept[j], cands$info_dropped[j])))
      g <- g[!is.na(g)][1]
      if (!is.na(g)) {
        r <- groups[g, , drop = FALSE]
        carried[g] <- TRUE
      } else {
        r <- base[NA_integer_, , drop = FALSE]
        r$source_file <- f
        r$evidence <- I(list(list()))
        r$totals_only <- FALSE
        pre <- .common_start(cols)
        r$prefix <- if (nzchar(pre)) pre else cols[1]
        sc <- lcol("scale")[match(paste(f, cols, sep = "\x01"),
                                  paste(lcol("source_file"), lcol("column_name"), sep = "\x01"))]
        named <- sc[!is.na(sc) & nzchar(sc)]
        if (length(unique(named)) == 1 && length(named) >= length(cols) / 2) {
          i <- match(paste(f, cols[sc %in% named[1]][1], sep = "\x01"),
                     paste(lcol("source_file"), lcol("column_name"), sep = "\x01"))
          r$scale <- named[1]
          r$confidence <- lcol("scale_confidence")[i]
          r$scale_source <- lcol("scale_source")[i]
        }
      }
      r$columns <- I(list(cols))
      r$n_columns <- length(cols)
      r$rule_p <- round(p[j], 3)
      r$rule_sources <- paste(srcs[unlist(cands[j, srcs])], collapse = ", ")
      out[[length(out) + 1L]] <- r
    }
  }
  all_names <- unique(c(names(base), unlist(lapply(out, names))))
  res <- if (length(out)) do.call(rbind, lapply(out, function(r) {
    for (k in setdiff(all_names, names(r))) r[[k]] <- NA
    r[, all_names, drop = FALSE]
  })) else cbind(base, rule_p = numeric(), rule_sources = character())
  rownames(res) <- NULL

  # the groups not chosen
  drop_rows <- which(!carried & groups$source_file %in% files)
  none <- data.frame(source_file = character(), prefix = character(),
                     scale = character(), columns = I(list()),
                     n_complete = integer(), alpha = numeric(),
                     reason = character())
  dr <- if (length(drop_rows)) {
    old <- if (!is.null(dropped_in) && nrow(dropped_in)) gkey(dropped_in) else character(0)
    rows <- lapply(drop_rows, function(g) {
      i <- match(gkey(groups[g, , drop = FALSE]), old)
      if (!is.na(i)) return(dropped_in[i, names(none), drop = FALSE])
      data.frame(source_file = groups$source_file[g], prefix = groups$prefix[g],
                 scale = groups$scale[g], columns = I(groups$columns[g]),
                 n_complete = NA_integer_, alpha = NA_real_, reason = "selection rule")
    })
    do.call(rbind, rows)
  } else none
  # groups of files the rule did not see (no table) keep what the filter said
  if (!is.null(dropped_in) && nrow(dropped_in))
    dr <- rbind(dr, dropped_in[!dropped_in$source_file %in% files, names(none), drop = FALSE])
  kept_unseen <- if (!is.null(kept) && nrow(kept)) kept[!kept$source_file %in% files, , drop = FALSE] else NULL
  if (!is.null(kept_unseen) && nrow(kept_unseen)) {
    for (k in setdiff(names(res), names(kept_unseen))) kept_unseen[[k]] <- NA
    res <- rbind(res, kept_unseen[, names(res), drop = FALSE])
  }
  attr(res, "dropped") <- dr
  res
}

# The longest start the names share, without a trailing separator or number.
.common_start <- function(x) {
  if (!length(x)) return("")
  s <- x[1]
  for (y in x[-1]) {
    n <- min(nchar(s), nchar(y))
    i <- 0L
    while (i < n && substr(s, i + 1L, i + 1L) == substr(y, i + 1L, i + 1L)) i <- i + 1L
    s <- substr(s, 1L, i)
  }
  sub("[-_. 0-9]+$", "", s)
}

#' Finds the rating columns that are in no scale
#'
#' Per data file, the columns data_check judged to be rating answers
#' (concept "likert") that are in none of the chosen scales, leaving out
#' identifiers, recoded copies, stored scores and the columns codebook_check
#' labelled as export machinery (label_method "paradata_rule"). Many such columns in a
#' file suggest items of a scale that were not found, often because their
#' names do not show which scale they belong to.
#'
#' @param scale_groups the chosen scales (source_file, columns)
#' @param columns_df data_check's table
#' @param min_cols files with fewer such columns are left out
#' @param labels_df codebook_check's table (source_file, column_name,
#'   label_method), to leave out the export machinery
#' @returns a data frame: source_file, n, and the list column columns
#' @noRd
.scale_unassigned_items <- function(scale_groups, columns_df, min_cols = 5L,
                                    labels_df = NULL) {
  none <- data.frame(source_file = character(), n = integer(), columns = I(list()))
  cdf <- columns_df %||% data.frame()
  if (!nrow(cdf) || !all(c("source_file", "column_name", "concept") %in% names(cdf))) return(none)
  col_of <- function(x) if (x %in% names(cdf)) cdf[[x]] else rep(NA, nrow(cdf))
  item <- col_of("concept") %in% "likert" & !col_of("role") %in% "identifier" &
    is.na(col_of("copy_of")) & is.na(col_of("score_of"))
  in_scale <- if (!is.null(scale_groups) && nrow(scale_groups))
    unlist(lapply(seq_len(nrow(scale_groups)), function(i)
      paste(scale_groups$source_file[i], scale_groups$columns[[i]], sep = "\x01"))) else character(0)
  machinery <- if (!is.null(labels_df) && all(c("source_file", "column_name", "label_method") %in% names(labels_df))) {
    m <- labels_df$label_method %in% "paradata_rule"
    paste(labels_df$source_file[m], labels_df$column_name[m], sep = "\x01")
  } else character(0)
  key <- paste(cdf$source_file, cdf$column_name, sep = "\x01")
  free <- item & !key %in% in_scale & !key %in% machinery
  out <- lapply(unique(cdf$source_file[free]), function(f) {
    cols <- unique(as.character(cdf$column_name[free & cdf$source_file == f]))
    if (length(cols) < min_cols) return(NULL)
    data.frame(source_file = f, n = length(cols), columns = I(list(cols)))
  })
  out <- do.call(rbind, Filter(Negate(is.null), out))
  if (is.null(out)) none else out
}

#' Is a set of columns a set of scores rather than the items of one scale?
#'
#' More than half of its columns look like a total or a mean on their own
#' values (.col_looks_like_total(): values that are not whole numbers, or a
#' range wider than 10), as three subscale totals of the Parenting Stress
#' Index (psi_pd, psi_pcdi, psi_dc) do (#850). data_check marks a column as
#' a score (score_of) only when its items are in the same file; this needs
#' no items. On the sets of a stored run on 499 labelled data files it marked
#' 150 of the 158 sets made mostly of columns the labels call scores, and 17
#' of the 944 sets that are a labelled scale (mostly items answered on a
#' slider or as a frequency).
#'
#' @param cols the set's columns
#' @param df the data file's values (a preview)
#' @returns TRUE or FALSE; FALSE without values
#' @noRd
.scale_set_is_scores <- function(cols, df) {
  if (is.null(df)) return(FALSE)
  cols <- intersect(as.character(cols), names(df))
  if (!length(cols)) return(FALSE)
  total <- vapply(cols, function(col) {
    x <- df[[col]]
    v <- if (is.numeric(x)) as.numeric(unclass(x)) else suppressWarnings(as.numeric(as.character(x)))
    v <- v[is.finite(v)]
    if (!length(v)) return(NA)
    .col_looks_like_total(list(rng = diff(range(v)), int = all(v == round(v))))
  }, logical(1))
  if (all(is.na(total))) return(FALSE)
  mean(total, na.rm = TRUE) > .5
}

#' Mark the chosen sets that are sets of scores
#'
#' Every chosen set that is a set of scores (.scale_set_is_scores()) is
#' marked `totals_only`, as a block of only totals is when it is found
#' (.scale_split_items()); a set the selection rule took from another source
#' (a script, the codebook, numbered columns) was never tested (#850). Such
#' a set is written as a score without its items (kind "scale_total_only").
#'
#' @param groups the chosen sets (source_file, columns, totals_only)
#' @param previews the data files' values, by file
#' @returns `groups`, with totals_only TRUE for the sets of scores
#' @noRd
.scale_groups_mark_totals <- function(groups, previews) {
  if (is.null(groups) || !nrow(groups)) return(groups)
  if (!"totals_only" %in% names(groups)) groups$totals_only <- FALSE
  for (i in seq_len(nrow(groups))) {
    if (isTRUE(groups$totals_only[i])) next
    groups$totals_only[i] <- .scale_set_is_scores(groups$columns[[i]],
                                                  previews[[groups$source_file[i]]])
  }
  groups
}
