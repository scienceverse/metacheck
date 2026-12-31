test_that(".scale_candidate_sets proposes sets by names, answers, labels and stored scores", {
  nm <- c("id", "bfi_1", "bfi_2", "bfi_3", "rt", "aq1x", "aq2x", "aq3x",
          "sat_home", "sat_work", "lik1", "lik2", "time1", "lik3", "bfi_mean")
  columns <- data.frame(
    column_name = nm,
    role = c("identifier", rep(NA, 14)),
    min = c(1, 1, 1, 1, 200, 0, 0, 0, 1, 1, 1, 1, 0, 1, 1),
    max = c(500, 5, 5, 5, 900, 1, 1, 1, 7, 7, 4, 4, 60, 4, 5),
    score_of = c(rep(NA, 14), "mean of 3 items: bfi_1 to bfi_3"))
  labels <- data.frame(
    column_name = nm,
    label = c(NA, rep("How much do you agree: ", 3), NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA),
    value_labels = c(NA, rep("1=no; 5=yes", 3), rep(NA, 11)),
    question = NA)
  labels$label[2:4] <- paste0(labels$label[2:4], c("talkative", "reserved", "lazy"))
  sets <- metacheck:::.scale_candidate_sets(nm, columns, labels)
  of <- function(src) lapply(sets$columns[sets$source == src], as.character)
  expect_true(list(paste0("bfi_", 1:3)) %in% of("number_any"))
  expect_true(list(c("aq1x", "aq2x", "aq3x")) %in% of("number_any"))
  expect_true(list(paste0("bfi_", 1:3)) %in% of("same_range"))
  expect_equal(of("value_labels"), list(paste0("bfi_", 1:3)))
  expect_equal(of("label_start"), list(paste0("bfi_", 1:3)))
  expect_equal(of("pair_name"), list(c("sat_home", "sat_work")))
  # a run with the same answer range that skips a timing column
  expect_equal(of("range_gap"), list(c("lik1", "lik2", "lik3")))
  expect_equal(of("score_col"), list(paste0("bfi_", 1:3)))
  expect_equal(sets$info[sets$source == "score_col"], "bfi_mean")
  # an identifier is never part of a set
  expect_false(any(vapply(sets$columns, function(x) "id" %in% x, logical(1))))
})

test_that(".scale_candidate_sets reads groups, scripts and other files", {
  d <- withr::local_tempdir()
  writeLines("dat$pa <- rowMeans(dat[, c(\"pa1\", \"pa2\", \"pa3\")])", file.path(d, "a.R"))
  nm <- c("pa1", "pa2", "pa3", "na1", "na2", "ex_a", "ex_b", "ex_c")
  columns <- data.frame(column_name = nm, role = NA, min = 1, max = 5, score_of = NA)
  sets <- metacheck:::.scale_candidate_sets(
    nm, columns, kept = list(Positive = c("pa1", "pa2", "pa3")),
    dropped = list("too few complete rows" = c("na1", "na2")),
    other = list(c("EX_A", "EX_B", "EX_C"), c("pa1", "zz")),
    code_files = file.path(d, "a.R"))
  of <- function(src) lapply(sets$columns[sets$source == src], as.character)
  expect_equal(of("kept"), list(c("pa1", "pa2", "pa3")))
  expect_equal(sets$info[sets$source == "kept"], "Positive")
  expect_equal(of("dropped"), list(c("na1", "na2")))
  expect_equal(of("script_score"), list(c("pa1", "pa2", "pa3")))
  # a group of another file counts when at least 3 of its names are here
  expect_equal(of("other_file"), list(c("ex_a", "ex_b", "ex_c")))
})

test_that(".scale_candidate_sets reads the formulas of jamovi files", {
  skip_if_not(nzchar(Sys.which("zip")), "zip utility not available")
  d <- withr::local_tempdir()
  writeLines('{"dataSet": {"fields": [{"name": "NA_mean", "formula": "MEAN(na1, na2, `na 3`)"}, {"name": "x", "formula": ""}]}}',
             file.path(d, "metadata.json"))
  withr::with_dir(d, utils::zip("data.omv", "metadata.json", flags = "-q"))
  nm <- c("na1", "na2", "na 3", "x")
  columns <- data.frame(column_name = nm, role = NA, min = 1, max = 5, score_of = NA)
  sets <- metacheck:::.scale_candidate_sets(nm, columns, omv_files = file.path(d, "data.omv"))
  expect_equal(lapply(sets$columns[sets$source == "omv_formula"], as.character), list(c("na1", "na2", "na 3")))
  expect_equal(metacheck:::.omv_formulas(file.path(d, "missing.omv")), character(0))
})

test_that(".analysis_item_sets reads reliability analyses and factor models of JASP and jamovi files", {
  skip_if_not(nzchar(Sys.which("zip")), "zip utility not available")
  d <- withr::local_tempdir()
  # JASP: a reliability analysis (JASP 0.19 list), an older one (plain list),
  # a confirmatory factor analysis, an SEM model, and an exploratory factor
  # analysis, which is left out
  writeLines('{"analyses": [
    {"name": "unidimensionalReliabilityFrequentist", "options": {"variables": {"types": ["scale", "scale"], "value": ["pa1", "pa2"]}}},
    {"name": "ReliabilityAnalysis", "options": {"variables": ["na1", "na2", "na3"]}},
    {"name": "confirmatoryFactorAnalysis", "options": {"factors": [
      {"name": "Factor1", "indicators": {"types": ["scale", "scale"], "value": ["f1", "f2"]}},
      {"name": "Factor2", "indicators": {"types": ["scale", "scale"], "value": ["g1", "g2"]}}]}},
    {"name": "SEM", "options": {"models": [{"name": "Model 1", "syntax": {"model": "A =~ JaspColumn_1_Encoded + JaspColumn_2_Encoded", "modelOriginal": "# latent\\nA =~ s1 + s2 + s3\\nA ~ x"}}]}},
    {"name": "exploratoryFactorAnalysis", "options": {"variables": ["e1", "e2", "e3"]}}]}',
    file.path(d, "analyses.json"))
  withr::with_dir(d, utils::zip("a.jasp", "analyses.json", flags = "-q"))
  sets <- metacheck:::.analysis_item_sets(file.path(d, "a.jasp"))
  expect_equal(vapply(sets, `[[`, "", "kind"), c("reliability", "reliability", rep("measurement", 3)))
  expect_equal(lapply(sets, `[[`, "items"),
               list(c("pa1", "pa2"), c("na1", "na2", "na3"), c("f1", "f2"), c("g1", "g2"), c("s1", "s2", "s3")))
  # jamovi: the R call stored with each analysis, between protobuf bytes
  blob <- function(dir, syntax) {
    dir.create(file.path(d, "omv", dir), recursive = TRUE)
    writeBin(c(as.raw(c(10, 3)), charToRaw("abc"), as.raw(0x52), charToRaw(syntax), as.raw(c(0, 1))),
             file.path(d, "omv", dir, "analysis"))
  }
  blob("01 reliability", "jmv::reliability( data = data, vars = vars(r1, r2, `r 3`), omegaScale = TRUE)")
  blob("02 cfa", 'jmv::cfa( data = data, factors = list( list( label="F1", vars=c("c1", "c2")), list( label="F2", vars=c("c3", "c4"))), resCov = NULL)')
  blob("03 efa", "jmv::efa( data = data, vars = vars(e1, e2, e3))")
  blob("04 descriptives", "jmv::descriptives( data = data, vars = vars(r1, r2))")
  withr::with_dir(file.path(d, "omv"), utils::zip(file.path(d, "a.omv"), list.files(recursive = TRUE), flags = "-q"))
  sets <- metacheck:::.analysis_item_sets(file.path(d, "a.omv"))
  expect_equal(vapply(sets, `[[`, "", "kind"), c("reliability", "measurement", "measurement"))
  expect_equal(lapply(sets, `[[`, "items"), list(c("r1", "r2", "r 3"), c("c1", "c2"), c("c3", "c4")))
  expect_equal(metacheck:::.analysis_item_sets(file.path(d, "missing.jasp")), list())
  writeLines("not a zip", file.path(d, "bad.omv"))
  expect_equal(metacheck:::.analysis_item_sets(file.path(d, "bad.omv")), list())

  # the sets become candidates of their own source, matched to the columns
  # without regard to case
  nm <- c("PA1", "pa2", "r1", "r2", "r 3", "x")
  columns <- data.frame(column_name = nm, role = NA, min = 1, max = 5, score_of = NA)
  cs <- metacheck:::.scale_candidate_sets(nm, columns, omv_files = file.path(d, "a.omv"),
                                          jasp_files = file.path(d, "a.jasp"))
  of <- function(src) lapply(cs$columns[cs$source == src], as.character)
  expect_equal(of("analysis_reliability"), list(c("r1", "r2", "r 3"), c("PA1", "pa2")))
  expect_equal(of("analysis_measurement"), list())
})

test_that("in a set the authors name, a recoded copy stands for the column it copies", {
  skip_if_not(nzchar(Sys.which("zip")), "zip utility not available")
  d <- withr::local_tempdir()
  writeLines('{"dataSet": {"fields": [{"name": "s_mean", "formula": "MEAN(s1r, s2, s3r, s4)"}]}}',
             file.path(d, "metadata.json"))
  withr::with_dir(d, utils::zip("data.omv", "metadata.json", flags = "-q"))
  writeLines(c("library(psych)", "alpha(d[, c('s1r', 's2', 's3r', 's4')])"), file.path(d, "a.R"))
  nm <- c("s1", "s2", "s3", "s4", "s1r", "s3r")
  columns <- data.frame(column_name = nm, role = NA, min = 1, max = 5, score_of = NA,
                        copy_of = c(NA, NA, NA, NA, "s1", "s3"))
  sets <- metacheck:::.scale_candidate_sets(nm, columns, kept = list(c("s1r", "s2", "s3r")),
                                            code_files = file.path(d, "a.R"),
                                            omv_files = file.path(d, "data.omv"))
  of <- function(src) lapply(sets$columns[sets$source == src], as.character)
  expect_equal(of("omv_formula"), list(paste0("s", 1:4)))
  expect_equal(of("script_reliability"), list(paste0("s", 1:4)))
  # in a group metacheck formed itself, a copy is still left out
  expect_length(of("kept"), 0)
})

test_that(".scale_candidates_pool pools overlapping sets and records their sources", {
  sets <- data.frame(source = c("number_any", "kept", "same_range", "score_col"),
                     info = c(NA, "Mood", NA, "m_mean"))
  sets$columns <- I(list(paste0("m", 1:5), paste0("m", 1:5), paste0("m", 1:4),
                         c("m1", "m2")))
  pc <- metacheck:::.scale_candidates_pool(sets)
  # m1:m4 has Jaccard .8 with m1:m5, so it joins it; m1, m2 makes its own
  expect_equal(nrow(pc), 2)
  expect_equal(lapply(pc$columns, as.character), (list(paste0("m", 1:5), c("m1", "m2"))))
  expect_equal(pc$kept, c(TRUE, FALSE))
  expect_equal(pc$same_range, c(TRUE, FALSE))
  expect_equal(pc$number_any, c(TRUE, FALSE))
  expect_equal(pc$score_col, c(FALSE, TRUE))
  expect_equal(pc$info_kept, c("Mood", NA))
  expect_equal(pc$info_score_col, c(NA, "m_mean"))
  expect_true(all(metacheck:::.scale_candidate_sources %in% names(pc)))
})

test_that("name helpers of the candidate step", {
  expect_equal(metacheck:::.name_template(c("bfi_12", "q3a", "age", "123")),
               c("bfi_#", "q#a", NA, NA))
  expect_equal(metacheck:::.number_pos_sets(c("t1_q1", "t1_q2", "t2_q1", "t3_q1", "x")),
               list(c("t1_q1", "t2_q1", "t3_q1")))
  expect_equal(metacheck:::.jaccard(c("a", "b"), c("b", "c")), 1 / 3)
  expect_equal(metacheck:::.jaccard(character(0), character(0)), 0)
  expect_equal(metacheck:::.formula_names("MEAN(a, `b c`) + d.e"),
               c("b c", "MEAN", "a", "d.e"))
})

test_that(".scale_candidate_properties describes each candidate from its columns and answers", {
  set.seed(1)
  n <- 60
  trait <- rnorm(n)
  item <- function() pmin(5, pmax(1, round(3 + trait + rnorm(n, sd = .7))))
  df <- data.frame(id = seq_len(n), m1 = item(), m2 = item(), m3 = item(),
                   rt = round(runif(n, 300, 900)), w1 = item(), w2 = item())
  df$m_mean <- rowMeans(df[, c("m1", "m2", "m3")])
  nm <- names(df)
  columns <- data.frame(
    source_file = "d.csv", column_name = nm, role = c("identifier", rep(NA, 7)),
    min = vapply(df, min, numeric(1)), max = vapply(df, max, numeric(1)),
    concept = c(NA, "likert", "likert", "likert", NA, "likert", "likert", NA),
    answer_set = c(NA, "1-5", "1-5", "1-5", NA, "1-5", "1-5", NA),
    representation = "numeric",
    whole = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  cands <- data.frame(row.names = 1:3)
  cands$columns <- I(list(c("m1", "m2", "m3"), c("w1", "w2"), c("m3", "rt", "w1")))
  p <- metacheck:::.scale_candidate_properties(cands, columns, df = df,
                                               code_text = "dat$m <- rowmeans(dat[, c('m1', 'm2', 'm3')])")
  expect_equal(p$contiguous, c(TRUE, TRUE, TRUE))
  expect_equal(p$one_template, c(TRUE, TRUE, FALSE))
  expect_equal(p$numbers_in_order, c(TRUE, TRUE, FALSE))
  expect_equal(p$share_likert, c(1, 1, 2 / 3))
  expect_equal(p$share_in_code, c(1, 0, 1 / 3))
  expect_equal(p$rating_like, c(TRUE, FALSE, FALSE))
  # w1, w2: names that differ only in a wave (W1, W2)
  expect_equal(p$waves, c(FALSE, TRUE, FALSE))
  expect_equal(p$n_complete, c(n, n, n))
  expect_true(p$alpha[1] > .7)
  # the stored mean of m1 to m3 is found, and only for that candidate
  expect_equal(p$score_exact, c(TRUE, FALSE, FALSE))
  expect_equal(p$info_score_exact[1], "m_mean (mean)")
})

test_that(".waves_set and .scale_file_features", {
  expect_true(metacheck:::.waves_set(c("IRQ_W1", "IRQ_W2", "IRQ_W3")))
  expect_true(metacheck:::.waves_set(c("T1_mood", "T2_mood")))
  expect_true(metacheck:::.waves_set(c("score_pre", "score_post")))
  expect_false(metacheck:::.waves_set(c("bfi_1", "bfi_2", "bfi_3")))
  expect_false(metacheck:::.waves_set(c("PANAS_T1_1", "PANAS_T1_2")))
  expect_false(metacheck:::.waves_set("single"))
  columns <- data.frame(min = c(1, 1, 18, 0), max = c(5, 5, 70, 1), n_unique = c(5, 5, 40, 2))
  f <- metacheck:::.scale_file_features(columns,
    paper_text = "We used the Big Five Inventory. The scale had good alpha. Each subscale ...",
    files = c("data/d.csv", "materials/Questionnaire.pdf"))
  expect_equal(f, list(rating_share = 0.75, paper_scales = TRUE, docs = TRUE))
  f0 <- metacheck:::.scale_file_features(columns)
  expect_false(f0$paper_scales)
  expect_false(f0$docs)
})

test_that(".scale_rule_signals, .scale_rule_probability and .scale_candidates_select", {
  cands <- data.frame(row.names = 1:3)
  cands$columns <- I(list(c("a1", "a2", "a3"), c("a3", "b1"), c("b1", "b2")))
  for (k in metacheck:::.scale_candidate_sources) cands[[k]] <- FALSE
  cands$kept <- c(TRUE, FALSE, FALSE)
  cands$number_any <- c(TRUE, FALSE, TRUE)
  cands$analysis_reliability <- c(FALSE, TRUE, FALSE)
  cands$analysis_measurement <- c(FALSE, FALSE, TRUE)
  cands$score_exact <- c(FALSE, FALSE, TRUE)
  cands$rating_like <- c(TRUE, NA, FALSE)
  cands$n_complete <- c(50, 50, NA)
  cands$alpha <- c(.8, .2, NA)
  cands$alpha_as_stored <- c(.8, .2, NA)
  cands$mean_r_pairwise <- c(.5, .1, NA)
  for (k in c("contiguous", "one_template", "numbers_in_order", "same_range",
              "same_value_labels", "same_answer_set", "waves")) cands[[k]] <- FALSE
  cands$share_likert <- c(1, .5, 0)
  cands$share_labelled <- 0
  cands$share_in_code <- NA
  cands$share_not_whole <- c(0, 0, 1)
  s <- metacheck:::.scale_rule_signals(cands, list(rating_share = .5, paper_scales = TRUE, docs = FALSE))
  expect_equal(nrow(s), 3)
  expect_true(all(vapply(s, is.numeric, logical(1))))
  expect_equal(s$kept, c(1, 0, 0))
  # a reliability analysis or factor model of a JASP or jamovi file is the
  # same signal as one in a script
  expect_equal(s$script_reliability, c(0, 1, 0))
  expect_equal(s$script_measurement, c(0, 0, 1))
  expect_false(any(c("analysis_reliability", "analysis_measurement") %in% names(s)))
  expect_equal(s$rating_like, c(1, 0, 0))
  expect_equal(s$complete10, c(1, 1, 0))
  expect_equal(s$alpha_6, c(1, 0, 0))
  expect_equal(s$likert, c(1, 0, 0))
  expect_equal(s$in_code, c(0, 0, 0))
  expect_equal(s$three_plus, c(1, 0, 0))
  expect_equal(s$not_whole, c(0, 0, 1))
  expect_equal(s$paper_scales, c(1, 1, 1))
  expect_equal(s$`file_rating_share:number_any`, c(.5, 0, .5))
  # weights by name; a missing or NA weight counts as 0
  w <- c("(Intercept)" = -2, kept = 3, not_whole = -4, docs = NA)
  p <- metacheck:::.scale_rule_probability(s, w)
  expect_equal(p, stats::plogis(c(1, -2, -6)))
  # the most likely first; a candidate sharing more than 20% of its columns
  # with one kept already is left out
  keep <- metacheck:::.scale_candidates_select(cands, c(.9, .8, .7), threshold = .3)
  expect_equal(keep, c(TRUE, FALSE, TRUE))
  expect_equal(metacheck:::.scale_candidates_select(cands, c(.9, .2, .1)), c(TRUE, FALSE, FALSE))
  expect_equal(metacheck:::.scale_candidates_select(cands, c(NA, .4, .1)), c(FALSE, TRUE, FALSE))
  # columns that correlate more than .98 on average are copies, never kept
  # (the second is then kept, and the third overlaps it)
  near <- cands
  near$mean_r <- c(.995, .5, NA)
  expect_equal(metacheck:::.scale_candidates_select(near, c(.9, .8, .7)), c(FALSE, TRUE, FALSE))
  expect_equal(metacheck:::.scale_candidates_select(near, c(.9, .8, .7), max_r = 1), c(TRUE, FALSE, TRUE))
})

test_that(".scale_groups_by_rule keeps likely sets, with the names of their groups", {
  dir <- withr::local_tempdir()
  set.seed(3)
  n <- 40
  f1 <- rnorm(n); f2 <- rnorm(n)
  lik <- function(f) pmin(5, pmax(1, round(3 + f + rnorm(n, 0, .6))))
  df <- data.frame(id = 1:n, a1 = lik(f1), a2 = lik(f1), a3 = lik(f1), a4 = lik(f1),
                   b1 = lik(f2), b2 = lik(f2), b3 = lik(f2),
                   rt1 = round(runif(n, 300, 900), 2), rt2 = round(runif(n, 300, 900), 2))
  utils::write.csv(df, file.path(dir, "x.csv"), row.names = FALSE)
  writeLines('df$b <- rowMeans(df[, c("b1", "b2", "b3")])', file.path(dir, "s.R"))
  m <- module_run(NULL, "data_check", local_path = dir, local_only = TRUE)
  groups <- data.frame(source_file = "x.csv", prefix = c("a", "rt"),
                       scale = c("Alpha scale", NA), confidence = c("high", NA),
                       scale_source = c("manuscript", NA), n_columns = c(4L, 2L),
                       max_item = NA_integer_, totals_only = FALSE)
  groups$columns <- I(list(paste0("a", 1:4), c("rt1", "rt2")))
  groups$note <- c("n1", "n2")  # a column new sets do not have
  kept <- groups
  attr(kept, "dropped") <- data.frame(source_file = character(), prefix = character(),
                                      scale = character(), columns = I(list()),
                                      n_complete = integer(), alpha = numeric(),
                                      reason = character())
  w <- c("(Intercept)" = -2, kept = 3, script_score = 3, not_whole = -10)
  res <- metacheck:::.scale_groups_by_rule(groups, kept, m$previews, m$table,
                                           structure_df = m$structure, weights = w)
  cols <- lapply(res$columns, as.character)
  expect_true(list(paste0("a", 1:4)) %in% cols)
  expect_true(list(paste0("b", 1:3)) %in% cols)
  expect_false(list(c("rt1", "rt2")) %in% cols)
  a <- which(vapply(cols, function(x) identical(x, paste0("a", 1:4)), TRUE))
  expect_equal(res$scale[a], "Alpha scale")
  expect_equal(res$scale_source[a], "manuscript")
  expect_equal(res$note[a], "n1")
  b <- which(vapply(cols, function(x) identical(x, paste0("b", 1:3)), TRUE))
  expect_true(is.na(res$scale[b]))
  expect_equal(res$prefix[b], "b")
  expect_match(res$rule_sources[b], "script_score")
  expect_true(all(res$rule_p >= .3))
  dr <- attr(res, "dropped")
  expect_equal(nrow(dr), 1)
  expect_equal(as.character(dr$columns[[1]]), c("rt1", "rt2"))
  expect_equal(dr$reason, "selection rule")
  # no groups and no tables
  none <- metacheck:::.scale_groups_by_rule(NULL, NULL, list(), m$table, weights = w)
  expect_equal(nrow(none), 0)
  expect_equal(metacheck:::.common_start(c("bfi_1", "bfi_2", "bfi_10")), "bfi")
  expect_equal(metacheck:::.common_start(c("x", "y")), "")
})

test_that(".scale_unassigned_items lists the rating columns in no scale", {
  cdf <- data.frame(source_file = rep(c("x.csv", "y.csv"), c(9, 3)),
                    column_name = c("id", paste0("q", 1:6), "q6r", "mean_q", "a", "b", "c"),
                    concept = c("count", rep("likert", 7), "likert", rep("likert", 3)),
                    role = c("identifier", rep(NA, 11)),
                    copy_of = c(rep(NA, 7), "q6", rep(NA, 4)),
                    score_of = c(rep(NA, 8), "mean of 6 items", rep(NA, 3)))
  u <- metacheck:::.scale_unassigned_items(NULL, cdf)
  expect_equal(u$source_file, "x.csv")
  expect_equal(as.character(u$columns[[1]]), paste0("q", 1:6))
  # columns in a scale are not listed; too few left
  sg <- data.frame(source_file = "x.csv")
  sg$columns <- I(list(paste0("q", 1:3)))
  expect_equal(nrow(metacheck:::.scale_unassigned_items(sg, cdf)), 0)
  expect_equal(metacheck:::.scale_unassigned_items(sg, cdf, min_cols = 3)$source_file, c("x.csv", "y.csv"))
  expect_equal(nrow(metacheck:::.scale_unassigned_items(NULL, NULL)), 0)
  # columns codebook_check labelled as export machinery are left out
  lab <- data.frame(source_file = "x.csv", column_name = paste0("q", 1:2),
                    label_method = "paradata_rule")
  expect_equal(as.character(metacheck:::.scale_unassigned_items(NULL, cdf, min_cols = 3, labels_df = lab)$columns[[1]]),
               paste0("q", 3:6))
})

test_that(".scale_set_is_scores finds a set of totals or means (#850)", {
  withr::local_seed(4)
  n <- 50
  df <- data.frame(psi_pd = sample(12:60, n, TRUE), psi_pcdi = sample(12:60, n, TRUE),
                   psi_dc = sample(12:60, n, TRUE),
                   m1 = round(stats::runif(n, 1, 5), 2), m2 = round(stats::runif(n, 1, 5), 2),
                   q1 = sample(1:5, n, TRUE), q2 = sample(1:5, n, TRUE), q3 = sample(1:5, n, TRUE),
                   vas1 = sample(0:100, n, TRUE), vas2 = sample(0:100, n, TRUE))
  is_scores <- metacheck:::.scale_set_is_scores
  expect_true(is_scores(c("psi_pd", "psi_pcdi", "psi_dc"), df))   # sums: a range wider than 10
  expect_true(is_scores(c("m1", "m2", "q1"), df))                 # means: not whole numbers
  expect_false(is_scores(c("q1", "q2", "q3"), df))                # items on 1 to 5
  expect_false(is_scores(c("q1", "q2", "m1"), df))                # not more than half
  # the known cost: items answered on a slider from 0 to 100 look like totals
  expect_true(is_scores(c("vas1", "vas2"), df))
  expect_false(is_scores(c("q1", "q2"), NULL))
  expect_false(is_scores(c("not_there"), df))
  # values with labels (SPSS)
  df$q1 <- structure(df$q1, class = c("haven_labelled", "vctrs_vctr", "integer"))
  expect_false(is_scores(c("q1", "q2", "q3"), df))

  g <- data.frame(source_file = "d.csv", totals_only = c(FALSE, TRUE, NA))
  g$columns <- I(list(c("psi_pd", "psi_pcdi", "psi_dc"), c("q1", "q2"), c("q2", "q3")))
  out <- metacheck:::.scale_groups_mark_totals(g, list(d.csv = df))
  # a mark found before stays
  expect_equal(out$totals_only, c(TRUE, TRUE, FALSE))
  expect_null(metacheck:::.scale_groups_mark_totals(NULL, list()))
})

test_that(".code_uses_name gives the answer of a search of the code's text", {
  # The search of the whole text for every column of every candidate set took
  # almost all of codebook_check's time for a deposit with tens of megabytes
  # of code (r8swx_v3); the names are now collected once and looked up.
  lines <- tolower(c(
    "dat$act <- rowMeans(dat[, c(\"ACT1_1\", \"ACT1_2\")])", "x = df.item1.mean()",
    "y <- foo.bar..baz", ".hidden <- 1; a. <- 2", "df['my col'] = df['q1 - text']",
    "z <- item10 + item1x + xitem1 + item_1.", "COMPUTE hz = MEAN(h1 TO h3)."))
  text <- paste(lines, collapse = "\n")
  index <- metacheck:::.code_name_index(lines)
  search <- function(x) grepl(paste0("(?<![a-z0-9_.])", metacheck:::.regex_escape(x), "(?![a-z0-9_])"),
                              text, perl = TRUE)
  names <- c("act1_1", "act1", "act", "dat", "item1", "df.item1", "df", "df.item1.mean", "foo.bar",
             "foo.bar.", "foo", "bar", "baz", ".hidden", "hidden", "a.", "a", "my col", "q1 - text",
             "q1", "text", "item10", "item1x", "xitem1", "item_1", "item_1.", "h1", "h3", "hz",
             "mean", "notthere", "x(y", ".", "dat[, c(", "notthere[1]", "item1.mean()", "df.item1.mean()",
             "act1_1\", \"act1_2", "h1 to h3", "h2 to h3", " hz", "[, c(")
  expect_equal(vapply(names, \(x) metacheck:::.code_uses_name(x, index, text), logical(1)),
               vapply(names, search, logical(1)))
  # a run of characters too long to be a name (compressed JavaScript) does not stop the index
  long <- c(lines, paste(rep("a", 20000), collapse = ""))
  index_long <- metacheck:::.code_name_index(long)
  expect_true(metacheck:::.code_uses_name("act1_1", index_long, paste(long, collapse = "\n")))
  expect_true(metacheck:::.code_uses_name(paste(rep("a", 20000), collapse = ""), index_long, paste(long, collapse = "\n")))
  expect_false(metacheck:::.code_uses_name(paste(rep("a", 1500), collapse = ""), index_long, paste(long, collapse = "\n")))
  # a name that is part of a longer name is not used; one before a full stop is
  expect_false(metacheck:::.code_uses_name("item1", index, text))
  expect_true(metacheck:::.code_uses_name("item_1", index, text))
  # without the collected names, the text is searched
  expect_true(metacheck:::.code_uses_name("act1_1", NULL, text))
  expect_false(metacheck:::.code_uses_name("act1", NULL, text))
})

test_that(".scale_groups_by_rule computes the properties of copies of a table once", {
  dir <- withr::local_tempdir()
  set.seed(3)
  f <- rnorm(40)
  lik <- function() pmin(5, pmax(1, round(3 + f + rnorm(40, 0, .6))))
  df <- data.frame(id = 1:40, b1 = lik(), b2 = lik(), b3 = lik())
  utils::write.csv(df, file.path(dir, "x.csv"), row.names = FALSE)
  m <- module_run(NULL, "data_check", local_path = dir, local_only = TRUE)
  # the same table under three names, and one with other values in one column
  files <- c("x.csv", "copy.csv", "again.csv", "other.csv")
  previews <- stats::setNames(rep(m$previews["x.csv"], 4), files)
  previews$other.csv$b3 <- rev(previews$other.csv$b3)
  tab <- do.call(rbind, lapply(files, function(x) { d <- m$table; d$source_file <- x; d }))
  w <- c("(Intercept)" = -2, number_any = 4)
  real <- metacheck:::.scale_candidate_properties
  asked <- character(0)
  testthat::local_mocked_bindings(.scale_candidate_properties = function(cands, columns, ...) {
    asked <<- c(asked, columns$source_file[1])
    real(cands, columns, ...)
  }, .package = "metacheck")
  res <- metacheck:::.scale_groups_by_rule(NULL, NULL, previews, tab, weights = w)
  expect_equal(asked, c("x.csv", "other.csv"))
  expect_equal(res$source_file, files)
  # each copy has the outcome it has on its own
  for (x in files) {
    one <- metacheck:::.scale_groups_by_rule(NULL, NULL, previews[x], tab, weights = w)
    both <- res[res$source_file == x, ]
    rownames(both) <- NULL
    expect_equal(both, one, ignore_attr = "dropped")
  }
})
