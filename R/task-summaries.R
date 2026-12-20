# The summary columns of a task: columns of the deposit's other tables, with
# a row per participant (or per participant and condition), whose values are
# the participants' averages of the task's trials (a mean response time per
# condition, a proportion correct, a Stroop effect). They are found by
# computing each participant's value under many rules (which trials, which
# exclusion of outlying response times, which condition) and comparing them
# with every numeric column of a table that names the same participants.
# Authors exclude trials and participants in ways no list of rules covers
# fully, so a column is a summary when most participants agree, not all.

# The exclusions of outlying response times that are tried: a lower bound
# (ms), an upper bound (ms), and removal beyond a number of SDs of the
# participant's (or the participant's and condition's) mean.
.task_rt_lower <- c(0, 100, 150, 200, 250, 300)
.task_rt_upper <- c(Inf, 2000, 2500, 3000, 5000)
.task_rt_sd <- c(2, 2.5, 3)

# A column is a summary of a task when at least this share of the
# participants in both agree (.task_summary_agree()), the correlation over
# them is at least .task_summary_min_r (trimming a few outlying trials
# keeps it high; a column that agrees by chance does not), and at least
# .task_summary_min_n participants are in both.
.task_summary_min_agreement <- .7
.task_summary_min_r <- .9
.task_summary_min_n <- 5

# Whether stored values `x` agree with the computed values `v` (a matrix, a
# column per rule): within 1% of the stored value, or within `tol` (per
# column: the unit's own small difference, see .task_summary_forms).
.task_summary_agree <- function(x, v, tol) {
  abs(x - v) <= pmax(abs(x) * .01, rep(tol, each = length(x)))
}

# Identifiers of participants made comparable, `how`: "plain", in lower
# case without spaces (a file's name without its folder and extension);
# "digits", only their digits; "number", their first number ("sub-01_2020"
# is 1); without leading zeros.
.task_id_key <- function(x, how = "plain") {
  x <- tolower(trimws(as.character(x)))
  x <- sub("[.](csv|tsv|txt|xlsx?|iqdat|edat2?|rds|sav|dat|log|json)$", "", basename(x))
  if (how == "digits") x <- gsub("[^0-9]", "", x)
  if (how == "number") x <- ifelse(grepl("[0-9]", x), sub("^[^0-9]*([0-9]+).*$", "\\1", x), "")
  if (how != "plain") x <- sub("^0+(?=[0-9])", "", x, perl = TRUE)
  x[!nzchar(x)] <- NA
  x
}

# Each participant's value of the task's trials under every rule, as
# `values` (a matrix: a row per participant, in the order of `ids`, a
# column per rule) and `rules` (a data frame describing each column:
# measure, statistic, trials, condition, difference, exclusion). `d` is the
# task's table with the standard columns, `cols` its roles and `format` the
# software (see .task_stats()). `code` (.task_code_bounds()) adds the
# bounds and SDs of the authors' scripts to the rules tried. NULL when the
# task has no test trials.
.task_summary_bank <- function(d, cols, format = NULL, code = NULL) {
  rows <- .task_trial_rows(d)
  test <- rows$trial & !rows$practice
  if (!any(test)) return(NULL)
  condition <- .task_condition_column(d, test, cols, format, code$words)
  other_conditions <- attr(condition, "others")
  if (!is.null(condition)) condition <- as.vector(condition)
  t <- d[test, , drop = FALSE]
  who <- t$.participant
  ids <- unique(who)
  g <- match(who, ids)
  n_id <- length(ids)
  answered <- !is.na(t$.rt) & t$.rt > 0
  unit <- if (any(answered)) { if (stats::median(t$.rt[answered]) < 20) "s" else "ms" }
  rt <- if (identical(unit, "s")) t$.rt * 1000 else t$.rt
  correct <- t$.correct
  scored <- any(!is.na(correct))
  # (computed once: they are used for every rule and every group of rows)
  right <- correct %in% TRUE
  correct_number <- as.numeric(correct)
  cond <- if (!is.null(condition)) .task_as_text(t[[condition]])
  levels <- if (!is.null(cond)) names(sort(table(cond), decreasing = TRUE))
  levels <- utils::head(levels, 8)

  # per participant: the sum and number of x over the rows `keep`
  sums <- function(x, keep) {
    k <- keep & !is.na(x)
    s <- n <- rep(0, n_id)
    if (any(k)) {
      r <- rowsum(cbind(x[k], 1), g[k])
      at <- as.integer(rownames(r))
      s[at] <- r[, 1]; n[at] <- r[, 2]
    }
    list(s = s, n = n)
  }
  pmean <- function(x, keep) { z <- sums(x, keep); ifelse(z$n > 0, z$s / z$n, NA_real_) }
  pmedian <- function(x, keep) {
    k <- keep & !is.na(x)
    out <- rep(NA_real_, n_id)
    if (any(k)) { m <- tapply(x[k], g[k], stats::median); out[as.integer(names(m))] <- m }
    out
  }
  # rows `keep` without those beyond `k` SDs of the mean of their group
  trim <- function(keep, k, group) {
    gi <- match(group, unique(group))
    ok <- keep & !is.na(rt)
    r <- rowsum(cbind(rt[ok], rt[ok]^2, 1), gi[ok])
    at <- as.integer(rownames(r))
    m <- s <- rep(NA_real_, max(gi))
    m[at] <- r[, 1] / r[, 3]
    s[at] <- sqrt(pmax(r[, 2] - r[, 1]^2 / r[, 3], 0) / pmax(r[, 3] - 1, 1))
    ok & abs(rt - m[gi]) <= k * s[gi]
  }

  values <- list(); rules <- list()
  # (`level`: a value of the condition column, or with `cell`, the whole
  # text of the rows a rule is about)
  add <- function(v, measure, statistic, trials, level, exclusion, difference = NA_character_, cell = FALSE) {
    if (all(is.na(v))) return()
    values[[length(values) + 1L]] <<- v
    rules[[length(rules) + 1L]] <<- data.frame(
      measure = measure, statistic = statistic, trials = trials,
      condition = if (is.na(level)) NA_character_ else if (cell) level else paste0(condition, " == '", level, "'"),
      difference = difference, exclusion = exclusion)
  }
  # the plain values of the rows `at` (no exclusion): the averages, and the
  # numbers of trials, of trials without a response, of right and of wrong
  # answers
  plain <- function(at, level, cell = FALSE) {
    z <- sums(rep(1, length(rt)), at)
    add(ifelse(z$n > 0, z$n, NA_real_), "trials", "count", "all", level, "none", cell = cell)
    add(ifelse(z$n > 0, z$n - sums(rep(1, length(rt)), at & answered)$n, NA_real_), "trials without a response",
        "count", "all", level, "none", cell = cell)
    if (!cell) return()
    add(pmean(rt, at & answered), "response time", "mean", "all", level, "none", cell = TRUE)
    add(pmedian(rt, at & answered), "response time", "median", "all", level, "none", cell = TRUE)
    if (scored) {
      add(pmean(rt, at & answered & right), "response time", "mean", "correct", level, "none", cell = TRUE)
      add(pmedian(rt, at & answered & right), "response time", "median", "correct", level, "none", cell = TRUE)
      add(pmean(correct_number, at & answered), "accuracy", "proportion", "all", level, "none", cell = TRUE)
      zc <- sums(correct_number, at)
      add(ifelse(zc$n > 0, zc$s / zc$n, NA_real_), "accuracy", "proportion", "all", level,
          "none (trials without a response included)", cell = TRUE)
      add(zc$n - zc$s, "errors", "count", "all", level, "none (trials without a response included)", cell = TRUE)
      add(zc$s, "correct answers", "count", "all", level, "none (trials without a response included)", cell = TRUE)
    }
  }
  subsets <- c(list(rep(TRUE, nrow(t))), lapply(levels, function(l) cond %in% l))
  subset_name <- c(NA_character_, levels)

  # the trial rules: which trials of which response times, with the bounds
  # of the authors' scripts (in seconds when the times are)
  lower <- .task_rt_lower; upper <- .task_rt_upper; sd_k <- .task_rt_sd
  if (length(code$bounds) && any(answered)) {
    b <- code$bounds
    if (identical(unit, "s")) b <- ifelse(b < 20, b * 1000, b)
    middle <- stats::median(rt[answered])
    lower <- unique(c(lower, utils::head(sort(b[b < middle]), 4)))
    upper <- unique(c(upper, utils::head(sort(b[b > middle]), 4)))
  }
  if (length(code$sd)) sd_k <- unique(c(sd_k, code$sd))
  rule_rows <- list(); rule_names <- character(0)
  for (lo in lower) for (up in upper) {
    keep <- answered & rt >= lo & rt <= up
    rule_rows[[length(rule_rows) + 1L]] <- keep
    rule_names <- c(rule_names, if (lo == 0 && is.infinite(up)) "none" else
      paste0("response times ", lo, " to ", if (is.infinite(up)) "any" else up, " ms"))
  }
  for (lo in unique(c(0, 200, setdiff(lower, .task_rt_lower)))) for (k in sd_k) for (by_cond in c(FALSE, TRUE)) {
    if (by_cond && is.null(cond)) next
    base <- answered & rt >= lo
    group <- if (by_cond) paste(who, cond) else who
    rule_rows[[length(rule_rows) + 1L]] <- trim(base, k, group)
    rule_names <- c(rule_names, paste0(if (lo > 0) paste0("response times from ", lo, " ms, then ") else "",
                                       "beyond ", k, " SD of the participant's",
                                       if (by_cond) " and condition's" else "", " mean removed"))
  }

  for (s in seq_along(subsets)) {
    at <- subsets[[s]]
    for (r in seq_along(rule_rows)) {
      keep <- rule_rows[[r]] & at
      add(pmean(rt, keep), "response time", "mean", "all", subset_name[s], rule_names[r])
      if (scored) {
        add(pmean(rt, keep & right), "response time", "mean", "correct", subset_name[s], rule_names[r])
        add(pmean(correct_number, keep), "accuracy", "proportion", "all", subset_name[s], rule_names[r])
      }
      if (rule_names[r] == "none") {
        add(pmedian(rt, keep), "response time", "median", "all", subset_name[s], "none")
        if (scored) add(pmedian(rt, keep & right), "response time", "median", "correct",
                        subset_name[s], "none")
      }
    }
    if (scored) {
      # all trials, with or without a response
      z <- sums(correct_number, at)
      add(ifelse(z$n > 0, z$s / z$n, NA_real_), "accuracy", "proportion", "all", subset_name[s],
          "none (trials without a response included)")
      add(z$n - z$s, "errors", "count", "all", subset_name[s], "none (trials without a response included)")
      add(z$s, "correct answers", "count", "all", subset_name[s], "none (trials without a response included)")
    }
    plain(at, subset_name[s])
  }
  # the values of the other columns that divide the trials (a second
  # condition, a block, a session), and the cells of two or three of these
  # columns and the condition, with the plain rule only
  # (the other balanced factors of the task come before the other columns)
  for (cell in .task_summary_cells(t, cols, format, c(condition, other_conditions), code$words))
    plain(cell$rows, cell$text, cell = TRUE)
  # differences between two conditions, with the plain and the trimmed rules
  if (length(levels) >= 2) {
    pairs <- utils::combn(utils::head(levels, 4), 2, simplify = FALSE)
    of_level <- stats::setNames(subsets[-1], levels)
    for (pr in pairs) for (r in seq_along(rule_rows)) {
      keep <- rule_rows[[r]]
      for (trials in c("all", if (scored) "correct")) {
        k <- if (trials == "correct") keep & right else keep
        add(pmean(rt, k & of_level[[pr[1]]]) - pmean(rt, k & of_level[[pr[2]]]), "response time", "difference",
            trials, NA, rule_names[r], paste(pr[1], "minus", pr[2]))
      }
      if (scored && rule_names[r] == "none")
        add(pmean(correct_number, keep & of_level[[pr[1]]]) - pmean(correct_number, keep & of_level[[pr[2]]]),
            "accuracy", "difference", "all", NA, "none", paste(pr[1], "minus", pr[2]))
    }
  }
  if (!length(values)) return(NULL)
  list(ids = ids, values = do.call(cbind, values), rules = do.call(rbind, rules))
}

# The columns of the trials `t` that divide them into groups an average
# can be of, apart from the condition column `condition`: columns with 2 to
# 12 values in nearly every trial, more than one of them for most
# participants, that are no standard column, no column of the software's
# own, and by their name no answer, time or participant. At
# most `max_cols`: first those the authors' scripts name (`code_words`),
# then those with fewer values.
.task_group_columns <- function(t, cols, format, condition, code_words, max_cols = 5L) {
  taken <- unname(cols[setdiff(names(cols), ".kind")])
  cand <- setdiff(names(t), c(.task_std_cols, taken[!is.na(taken)], ".file", ".loop", condition))
  cand <- cand[!.bh_is_machinery_col(cand, tolower(format %||% ""))]
  cand <- cand[!grepl(.task_group_not_re, tolower(cand), perl = TRUE)]
  n_values <- vapply(cand, function(cn) {
    # (as in .task_condition_column(): a column with many values is left
    # out before its values are made text)
    x <- t[[cn]]
    if (is.list(x)) return(NA_integer_)
    u <- unique(x)
    if (length(u) > 20) return(NA_integer_)
    v <- .task_as_text(u)[match(x, u)]
    if (mean(is.na(v)) > .1) return(NA_integer_)
    # (a column with one value per participant divides the participants,
    # not a participant's trials)
    if (mean(tapply(v, t$.participant, function(x) length(unique(stats::na.omit(x))) > 1)) < .5) return(NA_integer_)
    length(unique(stats::na.omit(v)))
  }, integer(1))
  keep <- !is.na(n_values) & n_values >= 2 & n_values <= 12
  cand <- cand[keep]; n_values <- n_values[keep]
  if (!length(cand)) return(character(0))
  utils::head(cand[order(!.task_named_in_code(cand, code_words), n_values)], max_cols)
}

# A column that divides no trials into groups, by its name: what was
# answered, when, and by whom.
.task_group_not_re <- paste0(
  "^rt$|_rt$|^correct|^acc|resp|^key|answer|time|date|onset|duration|latency|",
  "^trial.?(num|index|n|nr|number|id)?$|^order$|^age$|gender|^sex$|^id$|subject|participant|worker|prolific")

# The groups of the trials `t` an average can be of besides the levels of
# the condition column: the values of each group column
# (.task_group_columns()), and the cells of every two and of the first
# three of these columns and the condition. A list of `rows` (which trials)
# and `text` (as "A == 'x' & B == 'y'"); groups of less than 1% of the
# trials are left out, and at most `max_cells` are given.
.task_summary_cells <- function(t, cols, format, condition, code_words, max_cells = 200L) {
  groupers <- .task_group_columns(t, cols, format, condition, code_words)
  if (!length(groupers)) return(list())
  values <- lapply(stats::setNames(nm = c(condition, groupers)), function(cn) .task_as_text(t[[cn]]))
  out <- list()
  cells_of <- function(cns) {
    key <- do.call(paste, c(values[cns], sep = "\r"))
    key[Reduce(`|`, lapply(values[cns], is.na))] <- NA
    n <- table(key)
    for (k in names(n)[n >= .01 * nrow(t)]) {
      if (length(out) >= max_cells) return()
      lv <- strsplit(k, "\r", fixed = TRUE)[[1]]
      if (length(lv) != length(cns)) next
      out[[length(out) + 1L]] <<- list(rows = key %in% k, text = paste0(cns, " == '", lv, "'", collapse = " & "))
    }
  }
  # (`condition` can hold several columns: the levels of the first are
  # rules of the bank already)
  for (cn in c(condition[-1], groupers)) cells_of(cn)
  all_cols <- utils::head(c(condition, groupers), 4)
  if (length(all_cols) >= 2) for (pr in utils::combn(all_cols, 2, simplify = FALSE)) cells_of(pr)
  if (length(all_cols) >= 3) cells_of(all_cols[1:3])
  out
}

# The ways a stored value can be written: as computed, in seconds, as a
# percentage, as the share of wrong answers (proportion or percentage), and
# with the opposite sign (a difference the other way round).
# Each form has `rules`, which rules (rows of the bank's `rules`) it applies
# to, `f`, the change of their values, and `tol`, the small difference that
# still agrees, per rule, in the form's unit (1 ms, 0.001 s, 0.005 of a
# proportion, half a percent or a count).
.task_summary_tol <- function(r) {
  ifelse(r$measure == "response time", 1, ifelse(r$statistic == "count", .5, .005))
}
.task_summary_forms <- list(
  "as computed" = list(rules = function(r) rep(TRUE, nrow(r)), f = function(v) v,
                       tol = function(r) .task_summary_tol(r)),
  "in seconds" = list(rules = function(r) r$measure == "response time", f = function(v) v / 1000,
                      tol = function(r) rep(.001, nrow(r))),
  "as a percentage" = list(rules = function(r) r$measure == "accuracy", f = function(v) v * 100,
                           tol = function(r) rep(.5, nrow(r))),
  "as the share of errors" = list(rules = function(r) r$measure == "accuracy" & r$statistic == "proportion",
                                  f = function(v) 1 - v, tol = function(r) rep(.005, nrow(r))),
  "as the percentage of errors" = list(rules = function(r) r$measure == "accuracy" & r$statistic == "proportion",
                                       f = function(v) 100 - 100 * v, tol = function(r) rep(.5, nrow(r))),
  "with the opposite sign" = list(rules = function(r) r$statistic == "difference", f = function(v) -v,
                                  tol = function(r) .task_summary_tol(r)))

# The bank's values for the rows `at` of a table (the bank's row of each
# table row, NA when the row is no participant of the task), in each form of
# .task_summary_forms: per form the rules it applies to (`use`), their
# values, tolerances and means over the table's participants. Made once per
# table, as the conversion of every rule is the slow part of the search.
.task_summary_prepare <- function(bank, at) {
  pre <- list()
  for (f in names(.task_summary_forms)) {
    form <- .task_summary_forms[[f]]
    use <- which(form$rules(bank$rules))
    if (!length(use)) next
    v <- form$f(bank$values[at, use, drop = FALSE])
    pre[[f]] <- list(use = use, v = v, tol = form$tol(bank$rules[use, , drop = FALSE]),
                     mean = colMeans(v, na.rm = TRUE))
  }
  pre
}

# The best rule of `bank` (.task_summary_bank()) for the stored values `x` of
# a table's rows, with the bank's values for those rows from
# .task_summary_prepare(): a list with the rule's row of `bank$rules`, its
# form, the share of participants that agree, their number and the
# correlation; NULL when no rule reaches .task_summary_min_agreement. Only
# rules whose mean is near the column's mean are compared row by row (an
# exclusion of outliers moves a mean little). Of rules that agree equally
# well (bounds that remove the same trials), one the authors' scripts state
# (`prefer`, per rule of the bank) is taken; of those left, the rule whose
# values are closest to the stored ones (the smallest mean difference), and
# of rules as close as each other the first. A stored value agrees within
# 1%, so means over all trials and over the correct trials often agree for
# every participant, and the first, "all", was taken for a column of means
# over the correct trials (#915).
.task_summary_best <- function(x, pre, bank, prefer = rep(FALSE, nrow(bank$rules))) {
  if (!length(pre)) return(NULL)
  ok <- !is.na(x) & !is.na(pre[[1]]$v[, 1])
  if (sum(ok) < .task_summary_min_n) return(NULL)
  x <- x[ok]
  # (a column without variation, all 1 or all 0, agrees with any ceiling)
  if (length(unique(round(x, 6))) < 3) return(NULL)
  mx <- mean(x)
  margin <- .3 * abs(mx) + .5 * stats::sd(x)
  best <- NULL
  for (f in names(pre)) {
    p <- pre[[f]]
    keep <- which(abs(p$mean - mx) <= margin + p$tol)
    if (!length(keep)) next
    v <- p$v[ok, keep, drop = FALSE]
    agree <- .task_summary_agree(x, v, p$tol[keep])
    share <- colMeans(agree, na.rm = TRUE)
    n <- colSums(!is.na(agree))
    share[n < .task_summary_min_n | n < .5 * length(x)] <- NA
    if (all(is.na(share))) next
    j <- which(share == max(share, na.rm = TRUE))
    use <- p$use[keep]
    if (any(prefer[use][j])) j <- j[prefer[use][j]]
    j <- j[which.min(colMeans(abs(x - v[, j, drop = FALSE]), na.rm = TRUE))]
    if (is.null(best) || share[j] > best$agreement)
      best <- list(rule = bank$rules[use[j], ], form = f, agreement = unname(share[j]), n = unname(n[j]),
                   correlation = suppressWarnings(stats::cor(x, v[, j], use = "complete.obs")))
  }
  if (is.null(best) || best$agreement < .task_summary_min_agreement ||
      !isTRUE(best$correlation >= .task_summary_min_r)) return(NULL)
  best
}

# The summary columns of a task in the tables `tables` (a named list: path
# from the deposit's top to a data frame), for the task's table `d` (see
# .task_summary_bank()). One list per column: file, column, row_filter (the
# rows of a long table the column is about, else NULL), participant_column,
# measure, statistic, trials, condition, difference, form, exclusion,
# agreement, participants, correlation. `cache` keeps the participant keys
# of the tables' columns between calls for the tasks of one deposit.
.task_summaries <- function(d, cols, format, tables, code = NULL, cache = new.env()) {
  if (!length(tables)) return(list())
  bank <- .task_summary_bank(d, cols, format, code)
  if (is.null(bank)) return(list())
  prefer <- vapply(bank$rules$exclusion, function(e) !is.null(.task_rule_code(e, code)), logical(1))
  keys <- lapply(c(plain = "plain", digits = "digits", number = "number"),
                 function(how) .task_id_key(bank$ids, how))
  out <- list()
  for (path in names(tables)) {
    tbl <- tables[[path]]
    # the column that names the task's participants, and how
    # (a participant's name, or values that are nearly all different: an
    # age of 18 to 60 is no participant number of 1 to 100; most of its
    # values are the task's participants, and they are at least 30% of them;
    # without a participant's name, at least 90% both ways)
    best_id <- NULL
    for (cn in names(tbl)) {
      v <- tbl[[cn]]
      if (inherits(v, c("Date", "POSIXt")) || is.logical(v)) next
      if (is.numeric(v) && any(v != round(v), na.rm = TRUE)) next
      named <- grepl(.task_participant_re, tolower(cn), perl = TRUE) &&
        !grepl(.task_participant_not_re, tolower(cn), perl = TRUE)
      # (keys are made of the distinct values only: a long table repeats them)
      # (and kept in `cache` for the deposit's other tasks)
      u <- unique(v)
      if (!named && length(u) < .9 * sum(!is.na(v))) next
      at_u <- match(v, u)
      for (k in names(keys)) {
        if (k != "plain" && any(duplicated(stats::na.omit(keys[[k]])))) next
        ck <- paste(path, cn, k, sep = "\r")
        if (is.null(cache[[ck]])) cache[[ck]] <- .task_id_key(u, k)
        tk <- cache[[ck]][at_u]
        present <- tk[!is.na(tk)]
        if (!length(present)) next
        if (!named && length(unique(present)) < .9 * length(present)) next
        share <- mean(present %in% keys[[k]])
        cover <- mean(keys[[k]] %in% present)
        score <- share + named
        # (an unnamed column, such as row numbers 1 to N, must nearly
        # coincide with the task's participants)
        if (!named && (share < .9 || cover < .9)) next
        if (share >= .5 && cover >= .3 && (is.null(best_id) || score > best_id$score))
          best_id <- list(column = cn, key = k, score = score, values = tk)
      }
    }
    if (is.null(best_id)) next
    at_all <- match(best_id$values, keys[[best_id$key]])
    # a long table: a column whose values name the conditions of the rows
    groups <- list(list(rows = rep(TRUE, nrow(tbl)), filter = NULL))
    if (any(duplicated(best_id$values[!is.na(best_id$values)]))) {
      groups <- list()
      for (cn in setdiff(names(tbl), best_id$column)) {
        v <- .task_as_text(tbl[[cn]])
        lv <- unique(stats::na.omit(v))
        if (length(lv) < 2 || length(lv) > 20) next
        for (l in lv) {
          rows <- v %in% l
          if (!any(duplicated(best_id$values[rows & !is.na(best_id$values)])))
            groups[[length(groups) + 1L]] <- list(rows = rows, filter = paste0(cn, " == '", l, "'"))
        }
      }
    }
    pre <- .task_summary_prepare(bank, at_all)
    nums <- list()
    for (cn in setdiff(names(tbl), best_id$column)) {
      v <- tbl[[cn]]
      if (inherits(v, c("Date", "POSIXt"))) next
      x <- if (is.numeric(v)) as.numeric(v) else suppressWarnings(as.numeric(as.character(v)))
      if (sum(!is.na(x) & !is.na(at_all)) >= .task_summary_min_n) nums[[cn]] <- x
    }
    for (gr in groups) {
      for (cn in names(nums)) {
        x <- nums[[cn]]
        if (sum(!is.na(x[gr$rows])) < .task_summary_min_n) next
        x[!gr$rows] <- NA
        b <- .task_summary_best(x, pre, bank, prefer)
        if (is.null(b)) next
        out[[length(out) + 1L]] <- Filter(Negate(is.null), list(
          file = path, column = cn, row_filter = gr$filter, participant_column = best_id$column,
          measure = b$rule$measure, statistic = b$rule$statistic, trials = b$rule$trials,
          condition = if (!is.na(b$rule$condition)) b$rule$condition,
          difference = if (!is.na(b$rule$difference)) b$rule$difference,
          form = b$form, exclusion = b$rule$exclusion,
          code = .task_rule_code(b$rule$exclusion, code),
          agreement = round(b$agreement, 3), participants = b$n,
          correlation = round(b$correlation, 3)))
      }
    }
  }
  out
}

# Code files whose statements may exclude trials before averaging.
.task_code_exts <- c("r", "rmd", "qmd", "py", "ipynb", "sps", "do", "m", "sas", "jl")

# The lines of the code file `path` (of a notebook, its code cells), or
# character(0) when it cannot be read.
.task_code_text <- function(path) {
  txt <- tryCatch(code_read(path), error = function(e) character(0))
  if (tolower(tools::file_ext(path)) == "ipynb" && length(txt)) {
    txt <- tryCatch(unlist(lapply(jsonlite::fromJSON(paste(txt, collapse = "\n"), simplifyVector = FALSE)$cells,
      function(c) if (identical(c$cell_type, "code")) c(unlist(c$source), "") else NULL)),
      error = function(e) character(0))
    txt <- unlist(strsplit(txt, "\n", fixed = TRUE))
  }
  txt
}

# Signs that a Python or MATLAB file shows stimuli and collects responses
# (PsychoPy, pygame, Expyriment, Psychtoolbox, Cogent), that it reads data,
# and that it computes statistics or draws figures.
.task_code_shows_re <- paste0(
  "psychopy|pygame|expyriment|pyglet|opensesame|\\bScreen\\s*\\(\\s*'|KbCheck|KbWait|KbName|",
  "PsychPortAudio|Psychtoolbox|\\bcogent\\b|Eyelink\\s*\\(|GetSecs|WaitSecs|\\.flip\\s*\\(|",
  "waitKeys|getKeys|DrawFormattedText|ShowCursor|HideCursor|visual\\.Window")
.task_code_reads_re <- paste0(
  "read_(csv|excel|table|spss|stata|sas|json|pickle|parquet|feather|hdf)|loadtxt|genfromtxt|",
  "loadmat|\\breadtable\\b|csvread|xlsread|importdata|dlmread|readmatrix|readcell|textscan|",
  "\\bload\\s*\\(|\\bload\\s+[A-Za-z'\"]|glob\\.glob|\\bdir\\s*\\(")
.task_code_stats_re <- paste0(
  "scipy|statsmodels|pingouin|sklearn|seaborn|matplotlib|ttest|anova|fitlme?\\b|\\bregress\\b|",
  "corrcoef|\\bcorr\\s*\\(|nanmean|\\bmean\\s*\\(|\\bstd\\s*\\(|\\bmedian\\s*\\(|groupby|",
  "\\bplot\\s*\\(|errorbar|histogram|bootstrp|ranksum|signrank")

# Whether the code file `path` is the program that ran the experiment and
# not a script that analyses the data. Experiments are not written in R,
# SPSS, Stata, SAS or Julia, and a notebook is an analysis, so only a Python
# or MATLAB file can be one: a file PsychoPy's Builder wrote, or a file with
# at least 3 signs that it shows stimuli and collects responses
# (.task_code_shows_re) and more of those than of signs that it reads data
# or computes statistics (an analysis script reads data; an experiment
# writes it). The first `max_size` bytes of the file are searched.
.task_code_is_experiment <- function(path, max_size = 3e5) {
  if (!tolower(tools::file_ext(path)) %in% c("py", "m")) return(FALSE)
  n <- file.size(path)
  if (is.na(n) || n == 0) return(FALSE)
  txt <- tryCatch(suppressWarnings(readChar(path, min(n, max_size), useBytes = TRUE)), error = function(e) "")
  txt <- iconv(txt, "", "UTF-8", sub = " ")
  if (!length(txt) || is.na(txt)) return(FALSE)
  if (grepl("created using PsychoPy", substr(txt, 1, 2000), fixed = TRUE)) return(TRUE)
  count <- function(re) lengths(regmatches(txt, gregexpr(re, txt, perl = TRUE, ignore.case = TRUE)))
  shows <- count(.task_code_shows_re)
  shows >= 3 && shows > count(.task_code_reads_re) + count(.task_code_stats_re)
}

# The code files of the deposit at `full` (files `paths`) in which the
# authors analyse their data: files in a language of .task_code_exts that
# are not software of others or installed software (.is_others_code_path(),
# .in_installed_software_folder()), not the program that ran the experiment
# (.task_code_is_experiment()), and not a copy of a file already taken. At
# most `max_files` files of at most `max_size` bytes each and `max_bytes`
# together, the smallest first: one deposit held 113 programs written by
# PsychoPy, 111 MB that took 7 minutes to search. Returns their full paths.
.task_code_files <- function(full, paths, max_files = 100L, max_size = 2e6, max_bytes = 1e7) {
  paths <- paths[!is.na(paths) & tolower(tools::file_ext(paths)) %in% .task_code_exts]
  paths <- paths[!.is_others_code_path(paths) & !.in_installed_software_folder(paths)]
  at <- file.path(full, paths)
  size <- file.size(at)
  keep <- !is.na(size) & size > 0 & size <= max_size
  at <- at[keep][order(size[keep])]
  out <- character(0); seen <- character(0); bytes <- 0
  for (p in at) {
    if (length(out) >= max_files) break
    if (bytes + file.size(p) > max_bytes) break
    md5 <- unname(tools::md5sum(p))
    if (is.na(md5) || md5 %in% seen) next
    seen <- c(seen, md5)
    if (.task_code_is_experiment(p)) next
    out <- c(out, p); bytes <- bytes + file.size(p)
  }
  out
}

# The names the authors' scripts `paths` use: every word that can name a
# variable and every short quoted text, in lower case, so that a column the
# code works with can be recognised (.task_named_in_code()). The attribute
# `groupings` holds the names the scripts divide the data by
# (.task_code_groupings()). At most `max_files` files of at most `max_size`
# bytes are read.
.task_code_words <- function(paths, max_files = 100L, max_size = 2e6) {
  paths <- paths[!is.na(paths) & file.exists(paths)]
  size <- file.size(paths)
  paths <- utils::head(paths[!is.na(size) & size <= max_size], max_files)
  words <- character(0)
  groupings <- character(0)
  for (p in paths) {
    txt <- .task_code_text(p)
    if (!length(txt)) next
    w <- unlist(regmatches(txt, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", txt)))
    q <- unlist(regmatches(txt, gregexpr("([\"'`])[^\"'`]{1,80}\\1", txt)))
    words <- unique(c(words, tolower(w), tolower(substr(q, 2, nchar(q) - 1))))
    groupings <- unique(c(groupings, tryCatch(.task_code_groupings(txt), error = function(e) character(0))))
  }
  attr(words, "groupings") <- groupings
  words
}

# The places where a script divides its data by a variable: the right side
# of a formula, group_by() and groupby(), an argument that names groups
# (by =, within =, between =, x =, fill =, colour =, hue =, index =), the
# facets of a figure, ddply()'s .( ), and BY in SPSS and Stata.
.task_grouping_res <- c(
  "~[^~\\n;#]*",
  "group_?by\\s*\\((?:[^()]|\\([^()]*\\))*\\)",
  paste0("\\b(?:by|within|between|groupvars|wid|within_vars|index|hue|col|row|x|fill|colou?r|group|linetype|shape|facets?)",
         "\\s*=\\s*(?:c\\((?:[^()]|\\([^()]*\\))*\\)|\\[[^\\]]*\\]|\\.\\([^)]*\\)|[\"'][^\"']*[\"']|[A-Za-z_.][A-Za-z0-9_.$]*)"),
  "facet_(?:wrap|grid)\\s*\\((?:[^()]|\\([^()]*\\))*\\)",
  "\\.\\((?:[^()])*\\)",
  "(?i)\\bBY\\s+[A-Za-z_][A-Za-z0-9_ ]*")

# The names by which the lines of code `txt` divide the data
# (.task_grouping_res), in lower case: a column the authors compare the
# trials on is a condition of the task (of the columns labelled as a
# condition in 116 studies with scripts 52% were named so, of the other
# columns 20%; named anywhere in the scripts: 87% and 61%).
.task_code_groupings <- function(txt) {
  txt <- paste(txt, collapse = "\n")
  hits <- unlist(lapply(.task_grouping_res, function(p) unlist(regmatches(txt, gregexpr(p, txt, perl = TRUE)))))
  unique(tolower(unlist(regmatches(hits, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", hits)))))
}


# Whether the authors' scripts (`words`, .task_code_words()) name the
# columns `cn`: as written, as R writes the name of a column it reads
# ("prime_eval[SubTrial]" as prime_eval.SubTrial.), or with underscores for
# other signs.
.task_named_in_code <- function(cn, words) {
  if (!length(words)) return(rep(FALSE, length(cn)))
  vapply(cn, function(x) {
    forms <- unique(tolower(c(x, make.names(x), gsub("[^A-Za-z0-9]+", "_", x),
                              gsub("[^A-Za-z0-9]+$", "", gsub("[^A-Za-z0-9]+", "_", x)))))
    any(forms %in% words)
  }, logical(1), USE.NAMES = FALSE)
}

# The exclusion bounds the authors' scripts `paths` set on the response
# times: numbers compared with a response-time column (`rt_names`, the
# tasks' own, and the usual names: rt, latency, reaction_time ...), as in
# rt > 200, RT_sec < 0.05, 150 <= rt, between(rt, 200, 3000); and numbers
# from 1.5 to 4 in a statement about SDs or z scores (abs(z) > 2.5, mean +
# 3 * sd). A list: `bounds` and `sd`, numbers, and `where`, a data frame of
# number, file and line. At most `max_files` files of at most `max_size`
# bytes are read.
.task_code_bounds <- function(paths, rt_names = character(0), max_files = 100L, max_size = 2e6) {
  empty <- list(bounds = numeric(0), sd = numeric(0),
                where = data.frame(number = numeric(0), file = character(0), line = integer(0)))
  paths <- paths[!is.na(paths) & file.exists(paths)]
  size <- file.size(paths)
  paths <- utils::head(paths[!is.na(size) & size <= max_size], max_files)
  if (!length(paths)) return(empty)
  esc <- function(x) gsub("([.\\\\|()\\[\\]{}^$*+?])", "\\\\\\1", x, perl = TRUE)
  names_re <- paste(c(esc(unique(rt_names[!is.na(rt_names)])),
                      "rts?", "latenc(y|ies)", "reaction_?times?", "response_?times?", "rt_[a-z]+", "[a-z]+_rt"),
                    collapse = "|")
  name <- paste0("(?<![A-Za-z0-9_.])(", names_re, ")(?![A-Za-z0-9_(])")
  num <- "(-?[0-9]*\\.?[0-9]+)"
  op <- "(<=|>=|<|>)"
  after <- paste0(name, "\\s*\\]?\\s*", op, "\\s*", num)
  before <- paste0(num, "\\s*", op, "\\s*", name)
  between <- paste0("between\\s*\\(\\s*[^,]*(", names_re, ")[^,]*,\\s*", num, "\\s*,\\s*", num)
  sd_re <- "(\\bsd\\b|\\bstd\\b|\\bSD\\b|z_?score|\\bz\\b|scale\\s*\\(|stdev|standard)"
  bounds <- numeric(0); sds <- numeric(0); where <- list()
  for (p in paths) {
    ext <- tolower(tools::file_ext(p))
    txt <- .task_code_text(p)
    if (!length(txt)) next
    st <- .code_statements_of(txt, ext)
    for (s in st) {
      x <- s$text
      found <- numeric(0)
      for (re in c(after, before, between)) {
        m <- regmatches(x, gregexpr(re, x, perl = TRUE, ignore.case = TRUE))[[1]]
        for (one in m) {
          n <- suppressWarnings(as.numeric(regmatches(one, gregexpr(num, one, perl = TRUE))[[1]]))
          found <- c(found, n[!is.na(n) & n > 0])
        }
      }
      if (grepl(sd_re, x, perl = TRUE)) {
        n <- suppressWarnings(as.numeric(regmatches(x, gregexpr("(?<![0-9.])[1-4](\\.[0-9]+)?(?![0-9])", x, perl = TRUE))[[1]]))
        n <- n[!is.na(n) & n >= 1.5 & n <= 4]
        if (length(n) && grepl(paste0("(", names_re, ")|abs\\s*\\("), x, perl = TRUE, ignore.case = TRUE)) {
          sds <- c(sds, n)
          where[[length(where) + 1L]] <- data.frame(number = n, file = p, line = s$line)
        }
      }
      if (length(found)) {
        bounds <- c(bounds, found)
        where[[length(where) + 1L]] <- data.frame(number = found, file = p, line = s$line)
      }
    }
  }
  list(bounds = unique(bounds), sd = unique(sds),
       where = if (length(where)) do.call(rbind, where) else empty$where)
}

# Where the authors' scripts (`code`, .task_code_bounds()) state a number of
# the exclusion rule `exclusion` (a text of .task_summary_bank()), as
# "file:line" texts; NULL when none does. A number counts in milliseconds
# and in seconds.
.task_rule_code <- function(exclusion, code) {
  if (is.null(code$where) || !nrow(code$where) || grepl("^none", exclusion)) return(NULL)
  n <- suppressWarnings(as.numeric(regmatches(exclusion, gregexpr("[0-9]+(\\.[0-9]+)?", exclusion))[[1]]))
  n <- n[!is.na(n)]
  hit <- code$where$number %in% c(n, n / 1000)
  if (!any(hit)) return(NULL)
  unique(paste0(basename(code$where$file[hit]), ":", code$where$line[hit]))
}
