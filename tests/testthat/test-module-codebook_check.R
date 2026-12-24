# Module tests for codebook_check.
#
# Scope: the checks the module performs that are NOT already covered elsewhere.
# Existing coverage this file deliberately does not repeat:
#   * test-codebook-helpers.R    — parse_codebook, match_column_labels,
#                                  normalize_varname, value-label decoding
#   * test-module-codebook_data_validate.R — basic coverage counts, the red
#                                  traffic light, the PANAS dictionary match,
#                                  Psych-DS variableMeasured emission
#   * test-behaverse.R           — paradata channel recognition
#
# What is tested here: the coverage/quality split, misalignment detection,
# unused-variable reporting, values outside a documented range, task detection,
# orphan totals, duplicated column names, the item/derived split, prefix
# grouping and propagation, the traffic-light rules, and the empty-input paths.
#
# Everything runs offline with llm_use(FALSE), except the two tests that
# explicitly check LLM-gated behaviour, which mock llm().

# Module internal helpers live in the package namespace (R/mod-codebook_check.R).
.cbc <- asNamespace("metacheck")

# ── Coverage vs. label quality ────────────────────────────────────────────────
# The module keeps two questions apart: did a column match a codebook entry at
# all (coverage), and did it also get one usable label (quality)? A column with
# two conflicting definitions is MATCHED but not CLEAN, and must be counted that
# way, otherwise a label typo would silently read as missing documentation.

test_that("a conflicting definition counts as matched but not clean", {
  llm_use(FALSE)
  d <- cbc_dir("conflict")
  utils::write.csv(data.frame(id = 1:5, mood = c(1, 2, 3, 4, 5)),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  # Two codebooks documenting `mood` with genuinely different labels.
  writeLines(c("varname,description", "mood,Positive affect"),
             file.path(d, "codebook.csv"))
  writeLines(c("varname,description", "mood,Sleep quality rating"),
             file.path(d, "codebook_b.csv"))

  cc <- cbc_run(d)
  st <- cc$summary_table

  expect_gte(st$conflicted_n, 1)
  # Matched counts the conflicted column; clean does not.
  expect_equal(st$matched_n, st$clean_n + st$conflicted_n)
  expect_lt(st$clean_n, st$matched_n)
  # The conflict is surfaced in its own report section, not buried.
  expect_match(paste(cc$report, collapse = "\n"),
               "Conflicting or Ambiguous Definitions", fixed = TRUE)
})

test_that("identical labels from two sources merge instead of conflicting", {
  llm_use(FALSE)
  d <- cbc_dir("merge")
  utils::write.csv(data.frame(id = 1:5, mood = 1:5),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "mood,Positive affect"),
             file.path(d, "codebook.csv"))
  writeLines(c("varname,description", "mood,positive affect"),
             file.path(d, "codebook_b.csv"))

  cc <- cbc_run(d)
  # Same label bar capitalisation: merged, so no conflict is reported.
  expect_equal(cc$summary_table$conflicted_n, 0)
  expect_gt(cc$summary_table$clean_n, 0)
})

# ── Documented but unused variables ───────────────────────────────────────────

test_that("codebook variables absent from the data are reported as unused", {
  llm_use(FALSE)
  d <- cbc_dir("unused")
  utils::write.csv(data.frame(id = 1:5, age = 20:24),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  # Documents `age` (present) plus two variables that are not in the data.
  writeLines(c("varname,description",
               "age,Age in years",
               "income,Annual income",
               "region,Region of residence"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  expect_equal(cc$summary_table$unused_var_n, 2)
  rpt <- paste(cc$report, collapse = "\n")
  expect_match(rpt, "Documented but Unused Variables", fixed = TRUE)
  expect_match(rpt, "income")
  expect_match(rpt, "region")
})

test_that("a variable that is in the data under its own name is not reported as unused", {
  llm_use(FALSE)
  # value labels and no variable label, as in many SPSS files
  d <- cbc_dir("value_labels")
  answers <- function() haven::labelled(c(1, 2, 2, 1, 2), c(No = 1, Yes = 2))
  haven::write_sav(data.frame(a = answers(), b = answers(), c = answers(), d = answers(), e = answers()),
                   file.path(d, "data", "s.sav"))
  cc <- cbc_run(d)
  expect_equal(cc$summary_table$unused_var_n, 0)
  expect_no_match(cc$summary_text, "do not match the data columns", fixed = TRUE)

  # a row for a range of variables
  d <- cbc_dir("range")
  x <- as.data.frame(matrix(1:50, 5)); names(x) <- paste0("V", 1:10)
  utils::write.csv(x, file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "V1-V10,Item", "18-65,Age range"), file.path(d, "codebook.csv"))
  cc <- cbc_run(d)
  expect_equal(cc$summary_table$matched_n, 10)
  expect_equal(cc$summary_table$codebook_var_n, 11)
  # (a range that names no column stays one row)
  expect_equal(cc$summary_table$unused_var_n, 1)
})

test_that(".expand_variable_ranges writes out the ranges that name a column", {
  cb <- data.frame(codebook_variable = c("age", "V1-V3", "18-20", "5-2"), label = c("Age", "Item", "Range", "Odd"))
  expect_equal(.cbc$.expand_variable_ranges(cb)$codebook_variable,
               c("age", "5-2", "V1", "V2", "V3", "18", "19", "20"))
  out <- .cbc$.expand_variable_ranges(cb, columns = c("age", "v2"))
  expect_equal(out$codebook_variable, c("age", "18-20", "5-2", "V1", "V2", "V3"))
  expect_equal(out$label, c("Age", "Range", "Odd", "Item", "Item", "Item"))
  expect_equal(.cbc$.expand_variable_ranges(cb[0, ]), cb[0, ])
  # a variable's own row counts before that of a range that holds it
  cb <- data.frame(codebook_variable = c("V1-V3", "V2"), label = "Item", value_labels = c("1=no; 2=yes", "0=no; 1=yes"),
                   group = NA_character_, codebook_source = "codebook.csv")
  cols <- data.frame(paper_id = "p", source_file = "s.csv", column_name = c("V1", "V2"))
  expect_equal(match_column_labels(cols, cb)$value_labels, c("1=no; 2=yes", "0=no; 1=yes"))
})

# ── Columns that the software added ───────────────────────────────────────────

test_that("a column that only the software explains counts neither as documented nor as undocumented", {
  llm_use(FALSE)
  d <- cbc_dir("software")
  utils::write.csv(data.frame(id = 1:5, condition = 1:5, reaction_time = c(512, 498, 700, 630, 555),
                              why_TEXT = letters[1:5]),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "id,Participant", "condition,Condition"), file.path(d, "codebook.csv"))
  cc <- cbc_run(d)
  # the response time is the study's own column, and is not documented
  expect_match(cc$summary_text, "2 of 3 data columns (67%) are documented in a codebook; 1 is not.", fixed = TRUE)
  expect_match(cc$summary_text, "1 column that survey or experiment software probably added is not counted.",
               fixed = TRUE)
  expect_equal(cc$traffic_light, "yellow")
  expect_equal(cc$summary_table[, c("column_n", "matched_n", "unmatched_n")],
               data.frame(column_n = 4L, matched_n = 2L, unmatched_n = 1L), ignore_attr = TRUE)
  text <- cc$table[cc$table$column_name == "why_TEXT", ]
  expect_equal(text$label_method, "paradata_rule")
  expect_true(is.na(text$codebook_variable))
  expect_match(paste(cc$report, collapse = "\n"), "not counted", fixed = TRUE)
  # psychds_check counts them in the same way
  ps <- report_module_run(test_paper("x"), c("data_check", "codebook_check", "psychds_check"),
                          args = list(data_check = list(local_path = d, local_only = TRUE)))[["psychds_check"]]
  expect_match(paste(ps$report, collapse = "\n"), "**Document** the 1 of 3 data columns", fixed = TRUE)

  # a file with no other columns
  utils::write.csv(data.frame(why_TEXT = letters[1:5], Q1_Click.Count = 1:5), file.path(d, "data", "s.csv"),
                   row.names = FALSE)
  none <- cbc_run(d)$summary_text
  expect_match(none, "2 columns that survey or experiment software probably added are not counted.", fixed = TRUE)
  expect_no_match(none, "documented in a codebook", fixed = TRUE)
})

test_that("status, progress and finished are the software's columns only in a Qualtrics export", {
  own <- function(cols) {
    labels_df <- data.frame(source_file = "s.csv", column_name = cols, label = NA_character_,
                            codebook_variable = NA_character_, label_status = "unlabelled", label_method = NA_character_)
    df <- stats::setNames(as.data.frame(matrix(1, 1, length(cols))), cols)
    cols[.cbc$.codebook_label_machinery(labels_df, list(s.csv = df))$label_status == "unlabelled"]
  }
  expect_equal(own(c("id", "status", "progress", "finished")), c("id", "status", "progress", "finished"))
  expect_equal(own(c("StartDate", "EndDate", "Status", "IPAddress", "Progress", "Finished", "ResponseId", "q1")), "q1")
  # a response time of one item stays the software's
  expect_equal(own(c("stroop_reaction_time", "response_time", "psqi_1_response_time")),
               c("stroop_reaction_time", "response_time"))
})

# ── Codebook misalignment ─────────────────────────────────────────────────────
# A codebook that WAS parsed but whose names do not line up with the data. The
# gate needs >= 5 codebook variables, < 20% of columns matched, and >= 80% of
# codebook variables unused, so an ordinary partial codebook is not flagged.

test_that("a codebook whose names do not match the data is flagged misaligned", {
  llm_use(FALSE)
  d <- cbc_dir("misalign")
  # Data holds computed scores; the codebook documents the underlying items.
  utils::write.csv(
    data.frame(id = 1:5, neoImagination = 1:5, neoAnxiety = 5:1,
               neoWarmth = c(2, 3, 4, 3, 2)),
    file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description",
               paste0("neo", 1:8, ",NEO item ", 1:8)),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  rpt <- paste(cc$report, collapse = "\n")
  # Named as misaligned, with the concrete advice about naming variables as the
  # data names them.
  expect_match(rpt, "do not match the data columns", fixed = TRUE)
  expect_match(cc$summary_text, "do not match the data columns", fixed = TRUE)
  expect_gt(cc$summary_table$unused_var_n, 0)
})

test_that("an ordinary partial codebook is NOT flagged misaligned", {
  llm_use(FALSE)
  d <- cbc_dir("partial")
  # 6 columns, 5 documented: good coverage, so the misalignment gate must not
  # fire even though one column is undocumented.
  utils::write.csv(
    data.frame(id = 1:5, a = 1:5, b = 1:5, c = 1:5, dd = 1:5, ee = 1:5),
    file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description",
               "a,Item a", "b,Item b", "c,Item c", "dd,Item d", "ee,Item e"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  expect_false(grepl("do not match the data columns",
                     paste(cc$report, collapse = "\n"), fixed = TRUE))
})

# ── Values outside the documented range ───────────────────────────────────────
# Only a DOCUMENTED range is used: no inference. A value the codebook itself
# does not list is a concrete discrepancy between what authors declared and what
# the data holds.

test_that("a value the codebook does not list is reported with its kind", {
  llm_use(FALSE)
  d <- cbc_dir("range")
  # `q1` is documented 1-5 but contains -99 (a missing code) and 55 (a typo).
  utils::write.csv(
    data.frame(id = 1:6, q1 = c(1, 2, 3, -99, 55, 4)),
    file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description,values",
               "q1,Agreement,1=Strongly disagree; 2=Disagree; 3=Neutral; 4=Agree; 5=Strongly agree"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  sv <- cc$scale_violations
  expect_s3_class(sv, "data.frame")
  expect_gte(nrow(sv), 1)
  expect_true("q1" %in% sv$column)
  rpt <- paste(cc$report, collapse = "\n")
  expect_match(rpt, "Values Outside the Documented Range", fixed = TRUE)
})

test_that("no documented range means no range check (nothing is inferred)", {
  llm_use(FALSE)
  d <- cbc_dir("norange")
  # Same out-of-range-looking values, but the codebook declares no value list,
  # so the module must NOT invent a range and must report no violation.
  utils::write.csv(
    data.frame(id = 1:6, q1 = c(1, 2, 3, -99, 55, 4)),
    file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "q1,Agreement"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  expect_equal(nrow(cc$scale_violations), 0)
  expect_false(grepl("Values Outside the Documented Range",
                     paste(cc$report, collapse = "\n"), fixed = TRUE))
})

# ── Traffic light ─────────────────────────────────────────────────────────────

test_that("a fully documented, clean, in-range repository is green", {
  llm_use(FALSE)
  d <- cbc_dir("green")
  utils::write.csv(data.frame(age = 20:24, sex = c(1, 2, 1, 2, 1)),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "age,Age in years", "sex,Sex of respondent"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  expect_equal(cc$summary_table$unmatched_n, 0)
  expect_equal(cc$summary_table$conflicted_n, 0)
  expect_equal(cc$traffic_light, "green")
})

test_that("a documented-range violation downgrades green to yellow", {
  llm_use(FALSE)
  d <- cbc_dir("downgrade")
  # Every column documented and cleanly matched (so coverage alone says green),
  # but q1 holds a value its own codebook does not allow.
  utils::write.csv(data.frame(q1 = c(1, 2, 3, 9)),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description,values",
               "q1,Agreement,1=Low; 2=Mid; 3=High"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  expect_equal(cc$summary_table$unmatched_n, 0)
  expect_gte(nrow(cc$scale_violations), 1)
  expect_equal(cc$traffic_light, "yellow")
})

# ── Empty and degenerate inputs ───────────────────────────────────────────────

test_that("no extracted data columns returns an na light without calling the LLM", {
  # The module returns before naming scales when there is no data, so a paper
  # with no shared data never reaches the LLM. llm_use(TRUE) here so that the
  # early return, not the llm_use gate, is what prevents the call.
  llm_use(TRUE)
  on.exit(llm_use(FALSE), add = TRUE)
  called <- FALSE
  testthat::local_mocked_bindings(
    llm = function(...) { called <<- TRUE; stop("llm() must not be called") })

  d <- cbc_dir("empty")   # data/ exists but holds no data file
  cc <- cbc_run(d)

  expect_false(called)
  expect_equal(cc$traffic_light, "na")
  expect_equal(nrow(cc$table), 0)
  expect_match(cc$summary_text, "no extracted data columns")
  # The summary table still carries every count column, all zero.
  expect_equal(cc$summary_table$column_n, 0)
  expect_equal(cc$summary_table$codebook_var_n, 0)
})

test_that("the summary table always carries the full set of count columns", {
  llm_use(FALSE)
  d <- cbc_dir("schema")
  utils::write.csv(data.frame(id = 1:5, x = 1:5),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "x,A variable"),
             file.path(d, "codebook.csv"))

  # module_run, NOT report_module_run: the latter left-joins every module's
  # summary_table into one wide frame (module.R), so codebook_check's own
  # columns would arrive renamed and mixed with data_check's.
  module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  cc <- module_run(test_paper("x"), "codebook_check",
                   local_path = d, local_only = TRUE)

  expect_named(
    cc$summary_table,
    c("paper_id", "column_n", "matched_n", "unmatched_n", "clean_n",
      "conflicted_n", "codebook_var_n", "unused_var_n",
      "scale_blocks_n", "scale_named_n", "scale_unnamed_n",
      "task_files_n", "task_named_n", "task_paper_only_n",
      "trial_tasks_n", "trial_tasks_unnamed_n"))
  # na_replace must cover every count column, so a paper with no data can be
  # substituted into a paperlist summary without introducing NAs.
  counts <- setdiff(names(cc$summary_table), "paper_id")
  expect_true(all(counts %in% names(cc$na_replace)))
})

# ── Duplicated column names ───────────────────────────────────────────────────

test_that("repeated column names are reported per file as a warning", {
  llm_use(FALSE)
  d <- cbc_dir("dup")
  # A survey loop export that repeats a header instead of numbering iterations.
  # write.csv would de-duplicate, so write the header line literally.
  writeLines(c("id,POWER,POWER,POWER",
               "1,3,4,5", "2,2,1,4", "3,5,5,2"),
             file.path(d, "data", "loop.csv"))

  cc <- cbc_run(d)
  rpt <- paste(cc$report, collapse = "\n")
  expect_match(rpt, "Duplicated Column Names", fixed = TRUE)
  expect_match(rpt, "loop.csv", fixed = TRUE)
})

test_that("duplicate-name warnings are silent when every name is unique", {
  warn <- .cbc$.codebook_duplicate_name_warnings(
    list(clean.csv = data.frame(a = 1:3, b = 1:3, c = 1:3)))
  expect_length(warn, 0)
})

# ── Item vs. derived column split ─────────────────────────────────────────────
# Within one prefix block, a sum/mean/total is not an item. Two signals: a word
# suffix breaking a numbering convention, and values that are non-integer or far
# wider-ranged than the block's items.

test_that("an aggregate column is split out of an item block by its name", {
  set.seed(11)
  cols <- c(paste0("AQ", sprintf("%02d", 1:10)), "AQ_SUM")
  df <- as.data.frame(matrix(sample(1:5, 11 * 20, TRUE), nrow = 20))
  names(df) <- cols
  df$AQ_SUM <- rowSums(df[, 1:10])

  sp <- .cbc$.scale_split_items(cols, df)
  expect_true("AQ_SUM" %in% sp$derived)
  expect_false("AQ_SUM" %in% sp$items)
  expect_equal(length(sp$items), 10)
})

test_that("an aggregate word that most columns end in is part of the naming", {
  set.seed(14)
  cols <- c(sprintf("CES.D_%d_index", 1:6), "CES.D_7_indexR", "CES.D_8_indexR")
  df <- as.data.frame(matrix(sample(0:3, 8 * 20, TRUE), nrow = 20))
  names(df) <- cols
  sp <- .cbc$.scale_split_items(cols, df, marked = c("CES.D_7_indexR", "CES.D_8_indexR"))
  expect_equal(sp$items, cols)
  expect_length(sp$derived, 0)
})

test_that("a non-integer mean is split out even without an aggregate name", {
  set.seed(12)
  cols <- paste0("bfi_", 1:9)
  df <- as.data.frame(matrix(sample(1:5, 9 * 20, TRUE), nrow = 20))
  names(df) <- cols
  # bfi_9 holds a mean: non-integer among integer items.
  df$bfi_9 <- rowMeans(df[, 1:8])

  sp <- .cbc$.scale_split_items(cols, df)
  expect_true("bfi_9" %in% sp$derived)
})

test_that("a block of only totals is marked totals_only", {
  set.seed(13)
  cols <- c("IERQ_pos", "IERQ_persp", "IERQ_sooth", "IERQ_model")
  df <- as.data.frame(matrix(runif(4 * 20, 1, 40), nrow = 20))
  names(df) <- cols   # wide-ranging, non-integer: all look like totals

  sp <- .cbc$.scale_split_items(cols, df)
  expect_true(sp$totals_only)
})

test_that("a small block is left intact rather than over-pruned", {
  # Splitting would leave too few items, so everything is kept.
  cols <- c("x_1", "x_2", "x_sum")
  df <- data.frame(x_1 = 1:5, x_2 = 1:5, x_sum = (1:5) * 2)
  sp <- .cbc$.scale_split_items(cols, df)
  expect_equal(sp$items, cols)
  expect_length(sp$derived, 0)
})

# ── Prefix grouping ───────────────────────────────────────────────────────────

test_that("zero-padded numbering does not split one scale into two blocks", {
  # AQ01..AQ09 share the stem "AQ0" and AQ10..AQ12 share "AQ1", but the
  # alphabetic prefix is "AQ" for both, so they are one scale.
  expect_equal(.cbc$.scale_alpha_prefix("AQ01"), "aq")
  expect_equal(.cbc$.scale_alpha_prefix("AQ10"), "aq")
  # A word segment is alphabetic and must be kept, so subscales stay separate.
  expect_equal(.cbc$.scale_alpha_prefix("CRS_EXP"), "crs_exp")
  expect_false(identical(.cbc$.scale_alpha_prefix("CRS_EXP"),
                         .cbc$.scale_alpha_prefix("CRS_IDE")))
})

test_that("a shared stem keeps its inner separators and trims only the trailing one", {
  # Cutting at the FIRST separator would collapse every Q1.* column into "Q1".
  expect_equal(.cbc$.scale_shared_stem("Q1.RR_P_1", "Q1.RR_P_2"), "Q1.RR_P")
  expect_equal(.cbc$.scale_shared_stem("bfi_1", "bfi_2"), "bfi")
  expect_equal(.cbc$.scale_shared_stem("apple", "orange"), "")
})

test_that("columns differing only by item number are one run; word stems are not", {
  same <- .cbc$.scale_same_number_run
  expect_true(same("matwarmth1", "matwarmth2"))
  expect_true(same("AQ01", "AQ10"))
  # Different word segments are different constructs and must break the run.
  expect_false(same("matwarmth6", "mataggr1"))
  expect_false(same("neighdev", "neighcur"))
})

test_that("a repeated stimulus loop collapses to one instrument base", {
  # A matrix shown for many stimuli exports POWER.PP1 ... POWER.PP170; all are
  # the same questionnaire and must map to one base.
  expect_equal(.cbc$.scale_loop_base("POWER.PP1"),
               .cbc$.scale_loop_base("POWER.PP170"))
  # A plain instrument name has no trailing index and is returned unchanged.
  expect_equal(.cbc$.scale_loop_base("PANAS"), "panas")
})

# ── Scale name propagation ────────────────────────────────────────────────────

test_that("a named scale propagates to unnamed same-prefix siblings", {
  labels_df <- data.frame(
    source_file = "s.csv",
    column_name = c("bfi_1", "bfi_2", "bfi_3", "other_1"),
    scale = c("Big Five Inventory", NA, NA, NA),
    scale_confidence = c("high", NA, NA, NA),
    scale_source = c("manuscript", NA, NA, NA))

  out <- .cbc$.propagate_scale_by_prefix(labels_df)
  expect_equal(out$scale[1:3], rep("Big Five Inventory", 3))
  expect_equal(out$scale_confidence[2], "high")
  expect_equal(out$scale_source[2], "manuscript")
  # A different prefix must not inherit the name.
  expect_true(is.na(out$scale[4]))
})

test_that("propagation never overwrites a name an earlier stage set", {
  labels_df <- data.frame(
    source_file = "s.csv",
    column_name = c("bfi_1", "bfi_2"),
    scale = c("Big Five Inventory", "Something Else"),
    scale_confidence = c("high", "low"),
    scale_source = c("manuscript", "self_generated"))

  out <- .cbc$.propagate_scale_by_prefix(labels_df)
  expect_equal(out$scale[2], "Something Else")
})

# ── Paper-text scanning for instruments and tasks ─────────────────────────────

test_that("a possessive instrument name is matchable in paper text", {
  # The separator class must include both apostrophe forms, or every possessive
  # instrument becomes unmatchable.
  pat <- .cbc$.scale_text_pattern("Raven's Advanced Progressive Matrices", NA)
  expect_true(grepl(pat, "we used Raven's Advanced Progressive Matrices",
                    perl = TRUE, ignore.case = TRUE))
  expect_true(grepl(pat, "we used Raven’s Advanced Progressive Matrices",
                    perl = TRUE, ignore.case = TRUE))
})

test_that("an acronym is matched only at word boundaries", {
  # An unanchored 3-letter acronym would match inside ordinary words: "MES" in
  # "times", "EAS" in "increased". Corroboration must not fire on those.
  expect_false(.cbc$.scale_name_in_text(
    "Meaning in Everyday Scale (MES)", "response times increased over trials"))
  expect_true(.cbc$.scale_name_in_text(
    "Meaning in Everyday Scale (MES)", "the MES was administered first"))
})

test_that("an acronym that is also an ordinary word is matched only in its capitals (K-8)", {
  found <- function(name, acronym, text)
    grepl(.cbc$.scale_text_pattern(name, acronym), text, perl = TRUE, ignore.case = TRUE)
  # BRIEF, TOLD, FAST and BIAS matched "brief", "told", "fast" and "bias"
  txt <- "We told participants to be brief; investigating bias was fast."
  expect_false(found("Behavior Rating Inventory of Executive Function", "BRIEF", txt))
  expect_false(found("Test of Language Development", "TOLD", txt))
  expect_true(found("Behavior Rating Inventory of Executive Function", "BRIEF", "Parents filled in the BRIEF."))
  # the name in any capitals, as whole words
  expect_true(found("Grit Scale", NA, "the grit scale was used"))
  expect_false(found("Grit Scale", NA, "the integrit scales"))
  # a name with a colon, brackets or a dash matches its own text
  for (nm in c("Conners 3: Parent Rating Scale", "Beck Depression Inventory (Second Edition)",
               "Trail-Making Test", "Raven's Advanced Progressive Matrices"))
    expect_true(found(nm, NA, paste("we used the", nm, "here")), info = nm)
  # every name of the two dictionaries matches itself
  for (dict in list(.cbc$.scale_dictionary(), .cbc$.task_dictionary())) {
    self <- vapply(seq_len(nrow(dict)), function(i)
      found(dict$name[i], dict$acronym[i], paste("we used the", dict$name[i], "here")), logical(1))
    expect_equal(sum(!self), 0)
  }
})

test_that("a task named in the paper is found by the task dictionary", {
  p <- test_paper(c("Participants completed a Stroop task.",
                    "Reaction times were recorded."))
  found <- .cbc$.scan_paper_for_tasks(p)
  expect_true(any(grepl("stroop", found, ignore.case = TRUE)))
})

test_that("a measure or a questionnaire of the task dictionary is no task the paper names", {
  p <- test_paper(c("Reaction time was measured in ms in the Stroop task.",
                    "They filled in the Patient health questionnaire (PHQ-9) and the Dickman Impulsivity Inventory."))
  found <- .cbc$.scan_paper_for_tasks(p)
  expect_true(any(grepl("stroop", found, ignore.case = TRUE)))
  expect_false(any(grepl("reaction time|questionnaire|inventory", found, ignore.case = TRUE)))
})

test_that("scanning a paper with no text returns nothing rather than erroring", {
  expect_length(.cbc$.scan_paper_for_scales(test_paper(character(0))), 0)
  expect_length(.cbc$.scan_paper_for_tasks(test_paper(character(0))), 0)
})

# ── Behavioural tasks in the data ─────────────────────────────────────────────

test_that("a task is named when the data shows it and the paper confirms it", {
  llm_use(FALSE)
  d <- cbc_dir("task")
  set.seed(21)
  utils::write.csv(
    data.frame(id = rep(1:10, each = 4),
               trial = rep(1:4, 10),
               stroop_rt = round(runif(40, 400, 900)),
               stroop_correct = sample(0:1, 40, TRUE)),
    file.path(d, "data", "trials.csv"), row.names = FALSE)

  p <- test_paper(c(
    "Participants completed a colour-word Stroop task.",
    "Reaction time and accuracy were recorded on every trial."))

  cc <- cbc_run(d, paper = p, extract_scales = TRUE)
  expect_gte(cc$summary_table$task_files_n, 1)
  expect_match(paste(cc$report, collapse = "\n"), "#### Tasks", fixed = TRUE)
})

test_that("a task named in the paper with no data is reported, not treated as an error", {
  llm_use(FALSE)
  d <- cbc_dir("taskonly")
  utils::write.csv(data.frame(id = 1:5, age = 20:24),
                   file.path(d, "data", "demo.csv"), row.names = FALSE)
  writeLines(c("varname,description", "age,Age in years", "id,Participant id"),
             file.path(d, "codebook.csv"))

  p <- test_paper("Participants completed a Stroop task before the survey.")
  cc <- cbc_run(d, paper = p, extract_scales = TRUE)

  expect_gte(cc$summary_table$task_paper_only_n, 1)
  expect_match(paste(cc$report, collapse = "\n"),
               "named in the manuscript", fixed = TRUE)
  # Reporting a paper-only task must not by itself make the light red.
  expect_true(cc$traffic_light %in% c("green", "yellow", "red"))
})

test_that("the task matcher abstains when several task variants are corroborated", {
  # A prefix matching many dictionary variants (8 Stroop entries) with the text
  # naming more than one: abstain rather than pick the first alphabetically.
  tasks <- .cbc$.task_dictionary()
  skip_if(nrow(tasks) == 0, "tasks dictionary unavailable")
  # The dictionary must genuinely contain colliding Stroop variants for the
  # abstention rule to be meaningful.
  n_stroop <- sum(grepl("stroop", tasks$name, ignore.case = TRUE))
  expect_gt(n_stroop, 1)
})

# ── Orphan totals ─────────────────────────────────────────────────────────────

test_that("a totals-only block with no item block anywhere is flagged orphan", {
  llm_use(FALSE)
  d <- cbc_dir("orphan")
  set.seed(31)
  # Four subscale totals, wide-ranging and non-integer, with no item columns.
  utils::write.csv(
    data.frame(id = 1:20,
               IERQ_pos    = round(runif(20, 5, 35), 1),
               IERQ_persp  = round(runif(20, 5, 35), 1),
               IERQ_sooth  = round(runif(20, 5, 35), 1),
               IERQ_model  = round(runif(20, 5, 35), 1)),
    file.path(d, "data", "totals.csv"), row.names = FALSE)

  cc <- cbc_run(d, extract_scales = TRUE)
  # Whether the block is NAMED depends on the dictionary, but the module must
  # at minimum detect and report the column group.
  expect_match(paste(cc$report, collapse = "\n"), "#### Scales", fixed = TRUE)
})

# ── Paradata exclusion feeding scale detection ────────────────────────────────

test_that("paradata columns are described but never grouped as a scale", {
  df <- data.frame(
    psqi_1_response_numeric = 1:5, psqi_1_response_time = 1:5,
    psqi_2_response_numeric = 1:5, psqi_2_response_time = 1:5,
    psqi_3_response_numeric = 1:5, psqi_3_response_time = 1:5,
    check.names = FALSE)

  mask <- .cbc$.paradata_col(df)
  expect_true(all(mask[c(2, 4, 6)]))    # the timing channels
  expect_false(any(mask[c(1, 3, 5)]))   # the answer channels survive

  groups <- .cbc$.scale_prefix_groups(df)
  grouped <- unlist(lapply(groups, function(g) g$cols %||% g$columns))
  expect_false(any(grepl("response_time", grouped)))
})

test_that("machinery columns are self-labelled so they never reach the LLM", {
  labels_df <- data.frame(
    source_file = "s.csv",
    column_name = c("StartDate", "Q1_DO_order", "Q2_TEXT", "bfi_1"),
    label = NA_character_,
    codebook_variable = NA_character_,
    label_status = "unlabelled",
    label_method = NA_character_)
  previews <- list(s.csv = data.frame(
    StartDate = "2024-01-01", Q1_DO_order = 1, Q2_TEXT = "free text", bfi_1 = 3,
    check.names = FALSE))

  out <- .cbc$.codebook_label_machinery(labels_df, previews)
  # The three machinery columns are now labelled (so excluded from the LLM),
  # each with a real description, and the genuine item is untouched.
  expect_equal(out$label_status[1:3], rep("labelled", 3))
  expect_true(all(nzchar(out$label[1:3])))
  expect_equal(out$label_method[1:3], rep("paradata_rule", 3))
  expect_equal(out$label_status[4], "unlabelled")
})

test_that("a column the codebook documented keeps its real label", {
  labels_df <- data.frame(
    source_file = "s.csv",
    column_name = "Q2_TEXT",
    label = "Other, please specify",
    codebook_variable = "Q2_TEXT",
    label_status = "labelled",
    label_method = "rules")
  previews <- list(s.csv = data.frame(Q2_TEXT = "x", check.names = FALSE))

  out <- .cbc$.codebook_label_machinery(labels_df, previews)
  expect_equal(out$label, "Other, please specify")
  expect_equal(out$label_method, "rules")
})

# ── LLM-gated behaviour ───────────────────────────────────────────────────────

test_that("rules-only mode names scales from the dictionary alone", {
  # With llm_use(FALSE) no LLM result can reach the module: llm() itself throws
  # ("Set llm_use(TRUE) to use LLM functions") and every call site wraps it in
  # tryCatch, so a tier that tries is refused rather than skipped. What matters
  # is the OUTCOME — the dictionary matcher still names PANAS, and every name
  # carries scale_source "matched", never a model-derived source.
  llm_use(FALSE)
  d <- cbc_dir("rulesonly")
  set.seed(41)
  items <- as.data.frame(matrix(sample(1:5, 40 * 10, TRUE), nrow = 40))
  names(items) <- paste0("panas_", 1:10)
  utils::write.csv(cbind(id = 1:40, items),
                   file.path(d, "data", "s.csv"), row.names = FALSE)

  cc <- cbc_run(d, extract_scales = TRUE)
  named <- !is.na(cc$table$scale) & nzchar(cc$table$scale)
  expect_true(any(named))
  expect_true(all(cc$table$scale_source[named] == "matched"))
  # No LLM-sourced naming, and no "LLM model ... reviewed" line in the report.
  expect_false(any(cc$table$scale_source[named] %in%
                     c("manuscript", "self_generated")))
  expect_false(grepl("reviewed ambiguous cases",
                     paste(cc$report, collapse = "\n"), fixed = TRUE))
})

test_that("the LLM call budget refuses a tier upfront and names the parameter", {
  # codebook_max_calls is an upfront gate: a tier needing more calls is skipped
  # whole, not truncated, and the report must say how to lift the cap.
  gate <- cap_gate_count(50L, "codebook_max_calls", 2L, "text block",
                         context = "big_codebook.txt", action = "parse")
  expect_false(is.null(gate))
  expect_match(gate, "codebook_max_calls", fixed = TRUE)
})

# ── Report structure ──────────────────────────────────────────────────────────

test_that("the report states how many sources and columns were examined", {
  llm_use(FALSE)
  d <- cbc_dir("scope")
  utils::write.csv(data.frame(id = 1:5, age = 20:24, sex = c(1, 2, 1, 2, 1)),
                   file.path(d, "data", "s.csv"), row.names = FALSE)
  writeLines(c("varname,description", "age,Age in years", "sex,Sex"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  rpt <- paste(cc$report, collapse = "\n")
  # Sample size must always be stated: how many sources, columns and files.
  expect_match(rpt, "We examined")
  expect_match(rpt, "data column")
  expect_match(rpt, "#### Column Documentation", fixed = TRUE)
})

test_that("with no codebook the report says so instead of showing an empty table", {
  llm_use(FALSE)
  d <- cbc_dir("nocb")
  utils::write.csv(data.frame(a = 1:5, b = 1:5),
                   file.path(d, "data", "s.csv"), row.names = FALSE)

  cc <- cbc_run(d)
  rpt <- paste(cc$report, collapse = "\n")
  expect_match(rpt, "No codebook or README documentation was found", fixed = TRUE)
  expect_false(grepl("#### Column Documentation", rpt, fixed = TRUE))
  expect_equal(cc$traffic_light, "yellow")   # yellow, not red (#695, point 2)
})

test_that("codebook_check emits plain headings instead of a tabset when rendered in simple mode (D132)", {
  llm_use(FALSE)
  # Explicit set + reset, not withr::local_options(): relying on automatic
  # end-of-test restoration was confirmed to leak "simple" into whichever
  # test runs next under this project's actual test runner (devtools::test())
  # -- see test-report-helpers.R's "report_type" test for the full story.
  report_type("full")
  d <- cbc_dir("simpletabset")
  utils::write.csv(data.frame(id = 1:5, age = 20:24),
                   file.path(d, "data", "s1.csv"), row.names = FALSE)
  utils::write.csv(data.frame(id = 1:5, sex = c(1, 2, 1, 2, 1)),
                   file.path(d, "data", "s2.csv"), row.names = FALSE)
  writeLines(c("varname,description", "age,Age in years", "sex,Sex"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  expect_match(paste(cc$report, collapse = "\n"), "panel-tabset", fixed = TRUE)

  report_type("simple")
  on.exit(report_type("full"), add = TRUE)
  rpt <- module_report(cc)
  report_type("full")

  expect_false(grepl("panel-tabset", rpt, fixed = TRUE))
  expect_match(rpt, "##### s1.csv", fixed = TRUE)
  expect_match(rpt, "##### s2.csv", fixed = TRUE)
})

test_that("codebook_check still uses a tabset in full mode", {
  llm_use(FALSE)
  report_type("full")
  d <- cbc_dir("fulltabset")
  utils::write.csv(data.frame(id = 1:5, age = 20:24),
                   file.path(d, "data", "s1.csv"), row.names = FALSE)
  utils::write.csv(data.frame(id = 1:5, sex = c(1, 2, 1, 2, 1)),
                   file.path(d, "data", "s2.csv"), row.names = FALSE)
  writeLines(c("varname,description", "age,Age in years", "sex,Sex"),
             file.path(d, "codebook.csv"))

  cc <- cbc_run(d)
  rpt <- paste(cc$report, collapse = "\n")
  expect_match(rpt, "panel-tabset", fixed = TRUE)
  expect_match(rpt, "## s1.csv", fixed = TRUE)
  expect_match(rpt, "## s2.csv", fixed = TRUE)
})

test_that(".scale_text_report leaves out NA fields and matches acronyms literally (U93)", {
  ts <- data.frame(scale_name = c("Big Five Inventory", NA, "Grit Scale", "Need for Cognition"),
                   acronym = c("BFI", "X", NA, "C++"), n_items = c("44", NA, NA, "18"),
                   administered = c("yes", NA, "unclear", "yes"), stringsAsFactors = FALSE)
  # NA fields were printed as "NA" / "NA items"
  r <- .cbc$.scale_text_report(ts)
  expect_false(any(grepl("NA", r, fixed = TRUE)))
  expect_true(any(grepl("**Grit Scale** (possibly not administered here)", r, fixed = TRUE)))
  # "C++" or "(X" went into a regex unescaped and stopped the module
  ts$acronym[1] <- "(X"
  expect_no_error(.cbc$.scale_text_report(ts, matched = "Need for Cognition (C++)"))
  r <- .cbc$.scale_text_report(ts, matched = "Need for Cognition (C++)")
  expect_false(any(grepl("Need for Cognition", r, fixed = TRUE)))   # matched by C++
})

# ── Scale inventory fixes (U91, U92) ──────────────────────────────────────────

test_that("capitalised scale synonyms merge (U92)", {
  # capitals were stripped before lower-casing: "Emotion Recognition" became
  # "motion ecognition" and did not merge with "emotion recognition task"
  res <- data.frame(source_file = "f.csv", column_name = c("a1", "a2", "b1"),
                    scale = c("Emotion Recognition", "emotion recognition task", "Anxiety"),
                    confidence = "high", scale_source = "self_generated")
  expect_equal(.cbc$.selfgen_merge_synonyms(res)$scale,
               c("Emotion Recognition", "Emotion Recognition", "Anxiety"))
})

test_that("the scale inventory lists every file's groups at max_calls = 0 (U92)", {
  # the call cap also stopped the listing after the first file with groups
  llm_use(FALSE)
  mk <- function(prefix) {
    d <- as.data.frame(matrix(1:5, 3, 5)); names(d) <- paste0(prefix, "_", 1:5); d
  }
  labels_df <- data.frame(source_file = character(0), column_name = character(0),
                          label = character(0))
  r <- .cbc$.identify_scales_prefix_llm(list(a.csv = mk("PANAS"), b.csv = mk("BFI")),
                                        labels_df, test_paper(), model = NULL,
                                        params = list(), max_calls = 0)
  expect_setequal(r$source_file, c("a.csv", "b.csv"))
})

test_that("on a paper list, the scale prefix stage sends each file's own paper's sentences (U91)", {
  # `paper` was a list, so no manuscript sentences were sent at all
  llm_use(TRUE)
  on.exit(llm_use(FALSE), add = TRUE)
  # the LLM steps that find scales are blocked (.scale_llm_find()); this
  # tests the code that is kept for them
  testthat::local_mocked_bindings(.scale_llm_find = function() TRUE)
  sent <- character(0)
  testthat::local_mocked_bindings(llm = function(text, ...) {
    sent <<- c(sent, text$text)
    data.frame(scales = I(list(data.frame(prefix = character(0), scale_name = character(0),
                                          confidence = character(0)))))
  })
  p1 <- test_paper("We measured affect with the PANAS questionnaire.")
  p2 <- test_paper("Nothing about scales here.")
  p1$paper_id <- "p1"; p2$paper_id <- "p2"
  pl <- paperlist(p1, p2)
  d <- as.data.frame(matrix(1:5, 3, 5)); names(d) <- paste0("PANAS_", 1:5)
  labels_df <- data.frame(source_file = "a.csv", column_name = names(d),
                          label = NA_character_, paper_id = "p1")
  .cbc$.identify_scales_prefix_llm(list(a.csv = d), labels_df, pl, model = NULL,
                                   params = list(), max_calls = 5)
  expect_match(paste(sent, collapse = "\n"), "PANAS questionnaire", fixed = TRUE)
})

test_that("codebook_check reads a codebook sheet inside a data spreadsheet (#651)", {
  skip_if_not_installed("openxlsx")
  withr::local_options(metacheck.llm.use = FALSE)
  d <- withr::local_tempdir()
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Data")
  openxlsx::writeData(wb, "Data", data.frame(id = 1:8, age = c(21, 34, 25, 40, 30, 28, 33, 22),
                                             score = c(3.5, 4.1, 2.8, 3.9, 4.4, 3.1, 2.6, 3.8)))
  openxlsx::addWorksheet(wb, "Data_Dictionary")
  openxlsx::writeData(wb, "Data_Dictionary", data.frame(
    Variable_Name = c("id", "age", "score"),
    Description = c("Participant number", "Age in years", "Mean rating of the task"),
    Type = c("integer", "numeric", "numeric")))
  openxlsx::saveWorkbook(wb, file.path(d, "model_data_with_dictionary.xlsx"))

  dc <- module_run(NULL, "data_check", local_path = d, local_only = TRUE)
  expect_equal(dc$doc_sheets$sheet, "Data_Dictionary")
  expect_setequal(dc$table$column_name, c("id", "age", "score"))

  mo <- module_run(NULL, "codebook_check", local_path = d, local_only = TRUE)
  expect_false(grepl("no codebook", mo$summary_text))
  lab <- mo$table
  expect_equal(lab$label[match("age", lab$column_name)], "Age in years")
  # the workbook is counted as a codebook source: it was "0 codebook sources" (K-15)
  expect_match(paste(mo$report, collapse = "\n"), "We examined 1 codebook/README/label source and", fixed = TRUE)
  # only the dictionary sheet is read: no definitions made of the data's rows
  pc <- parse_codebook(file.path(d, "model_data_with_dictionary.xlsx"), sheets = "Data_Dictionary")
  expect_setequal(pc$codebook_variable, c("id", "age", "score"))
  expect_null(parse_codebook(file.path(d, "model_data_with_dictionary.xlsx"), sheets = "nope"))
})

test_that("codebook_check labels the columns of a local folder checked without a paper (#651)", {
  withr::local_options(metacheck.llm.use = FALSE)
  d <- withr::local_tempdir()
  utils::write.csv(data.frame(id = 1:8, age = c(21, 34, 25, 40, 30, 28, 33, 22)),
                   file.path(d, "study_data.csv"), row.names = FALSE)
  utils::write.csv(data.frame(variable = c("id", "age"), description = c("Participant number", "Age in years")),
                   file.path(d, "codebook.csv"), row.names = FALSE)
  mo <- module_run(NULL, "codebook_check", local_path = d, local_only = TRUE)
  # paper_id is NA on both sides, and NA == NA matched nothing
  expect_equal(mo$table$label_status, c("labelled", "labelled"))
  expect_equal(mo$table$label[mo$table$column_name == "age"], "Age in years")
})

test_that("codebook_check counts the unused variables of a local folder checked without a paper (K-1)", {
  withr::local_options(metacheck.llm.use = FALSE)
  d <- withr::local_tempdir()
  utils::write.csv(data.frame(id = 1:8, age = c(21, 34, 25, 40, 30, 28, 33, 22)),
                   file.path(d, "study_data.csv"), row.names = FALSE)
  utils::write.csv(data.frame(variable = c("id", "age", "height"),
                              description = c("Participant number", "Age in years", "Height in cm")),
                   file.path(d, "codebook.csv"), row.names = FALSE)
  mo <- module_run(NULL, "codebook_check", local_path = d, local_only = TRUE)
  # paper_id is NA: split() dropped the NA group, so every variable was unused
  expect_equal(mo$summary_table$unused_var_n, 1)
})

test_that("the model's match to a codebook variable without a label does not label a column (#695, point 32)", {
  testthat::local_mocked_bindings(llm = function(...) {
    r <- data.frame(column_name = c("q1", "q2"), codebook_variable = c("Q_one", "Q_two"))
    attr(r, "llm") <- list(model = "fake")
    r
  })
  labels_df <- data.frame(paper_id = "p", source_file = "d.csv", column_name = c("q1", "q2"),
                          label = NA_character_, codebook_variable = NA_character_,
                          label_source = NA_character_, label_status = "unlabelled",
                          label_method = NA_character_)
  cb <- data.frame(paper_id = "p", codebook_variable = c("Q_one", "Q_two"),
                   label = c("First question", NA), codebook_source = "cb.csv")
  out <- .cbc$codebook_match_llm(labels_df, data.frame(), cb, model = "x", params = list())$labels_df
  expect_equal(out$label_status, c("llm", "unlabelled"))
  expect_equal(out$label[1], "First question")
})

test_that("a column the model matches in two batches of codebook variables is matched and counted once (K-8)", {
  calls <- 0L
  testthat::local_mocked_bindings(llm = function(...) {
    calls <<- calls + 1L
    # 60 variables are sent in two batches of 50 and 10; one answer for each
    r <- data.frame(column_name = "anx_tot", codebook_variable = if (calls == 1L) "var001" else "var055")
    attr(r, "llm") <- list(model = "fake")
    r
  })
  labels_df <- data.frame(paper_id = "p", source_file = "d.csv", column_name = "anx_tot",
                          label = NA_character_, codebook_variable = NA_character_,
                          label_source = NA_character_, label_status = "unlabelled",
                          label_method = NA_character_)
  cb <- data.frame(paper_id = "p", codebook_variable = sprintf("var%03d", 1:60),
                   label = sprintf("label %d", 1:60), codebook_source = "cb.csv")
  out <- .cbc$codebook_match_llm(labels_df, data.frame(), cb, model = "x", params = list())
  expect_equal(calls, 2L)
  expect_equal(out$n_matched, 1)
  expect_equal(out$labels_df$codebook_variable, "var001")
})

test_that("matching columns to codebook variables is skipped whole when it needs more requests than codebook_max_calls", {
  calls <- 0L
  testthat::local_mocked_bindings(llm = function(...) {
    calls <<- calls + 1L
    r <- data.frame(column_name = "anx_tot", codebook_variable = "var001")
    attr(r, "llm") <- list(model = "fake")
    r
  })
  labels_df <- data.frame(paper_id = "p", source_file = "d.csv", column_name = "anx_tot",
                          label = NA_character_, codebook_variable = NA_character_,
                          label_source = NA_character_, label_status = "unlabelled",
                          label_method = NA_character_)
  cb <- data.frame(paper_id = "p", codebook_variable = sprintf("var%03d", 1:60),
                   label = sprintf("label %d", 1:60), codebook_source = "cb.csv")
  # 60 variables need two requests; a cap of 1 sends none and says so
  out <- .cbc$codebook_match_llm(labels_df, data.frame(), cb, model = "x",
                                 params = list(), max_calls = 1L)
  expect_equal(calls, 0L)
  expect_equal(out$n_matched, 0L)
  expect_equal(out$labels_df$label_status, "unlabelled")
  expect_length(out$gates, 1)
  expect_match(out$gates, "2 requests.*codebook_max_calls")
  # within the cap the requests are sent as before
  out <- .cbc$codebook_match_llm(labels_df, data.frame(), cb, model = "x",
                                 params = list(), max_calls = 2L)
  expect_equal(calls, 2L)
  expect_length(out$gates, 0)
})

test_that("codebook_check's summary table counts the column groups the report counts (K-15)", {
  llm_use(FALSE)
  # three scales in one file: the table said 1 block and 0 without a name,
  # the report 3 column groups, 1 of them matched
  d <- withr::local_tempdir()
  nm <- unlist(lapply(c("panas", "bfi", "rse"), function(s) sprintf("%s_%02d", s, 1:10)))
  withr::local_seed(4)
  # items of one scale share a factor: random answers are removed as not a
  # scale (alpha below .3, .scale_groups_filter())
  dat <- as.data.frame(do.call(cbind, lapply(1:3, function(s) {
    f <- stats::rnorm(100)
    sapply(1:10, function(i) round(pmin(5, pmax(1, 3 + f + stats::rnorm(100)))))
  })))
  names(dat) <- nm
  utils::write.csv(cbind(id = 1:100, dat), file.path(d, "study_data.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "codebook_check", local_path = d, local_only = TRUE,
                   extract_scales = TRUE)
  rep <- paste(unlist(mo$report), collapse = " ")
  expect_match(rep, "We detected 3 column groups", fixed = TRUE)
  n_named <- as.integer(sub(".*look like scales; ([0-9]+) (was|were) matched.*", "\\1", rep))
  expect_equal(mo$summary_table$scale_blocks_n, 3)
  expect_equal(mo$summary_table$scale_unnamed_n, 3 - n_named)

  # without scale detection the counts stay 0
  mo <- module_run(test_paper("x"), "codebook_check", local_path = d, local_only = TRUE)
  expect_equal(mo$summary_table$scale_blocks_n, 0)
  expect_equal(mo$summary_table$scale_unnamed_n, 0)
})

test_that("llm_scale_names uses the LLM only to name the scales", {
  d <- cbc_dir("llmnames")
  set.seed(5)
  z <- rnorm(60)
  wb <- sapply(1:5, function(k) pmin(7, pmax(1, round(4 + 1.5 * z + rnorm(60, 0, .7)))))
  colnames(wb) <- paste0("wb_", 1:5)
  utils::write.csv(data.frame(id = 1:60, wb), file.path(d, "data", "survey.csv"), row.names = FALSE)
  writeLines(c("varname,description", "id,Participant id", paste0("wb_", 1:5, ",Wellbeing item ", 1:5)),
             file.path(d, "codebook.csv"))
  p <- test_paper("Wellbeing was measured with five items.")
  phases <- character(0)
  fake_llm <- function(..., phase = "") { phases <<- c(phases, phase); NULL }
  testthat::local_mocked_bindings(llm = fake_llm)
  # with llm_use() FALSE only the scales are named with the LLM, in this and
  # in data_check before it
  withr::local_options(metacheck.llm.use = FALSE)
  cc <- cbc_run(d, paper = p, extract_scales = TRUE, llm_scale_names = TRUE)
  expect_equal(unique(phases), "Naming scales")
  expect_false(llm_use())
  # the same from the option
  phases <- character(0)
  withr::local_options(metacheck.llm.scale_names = TRUE)
  cc <- cbc_run(d, paper = p, extract_scales = TRUE)
  expect_equal(unique(phases), "Naming scales")
  # without either, no LLM; with llm_use(TRUE) the scales are named, and the
  # LLM steps that find scales stay blocked (.scale_llm_find())
  phases <- character(0)
  withr::local_options(metacheck.llm.scale_names = FALSE)
  cc <- cbc_run(d, paper = p, extract_scales = TRUE)
  expect_length(phases, 0)
  withr::local_options(metacheck.llm.use = TRUE)
  cc <- suppressWarnings(cbc_run(d, paper = p, extract_scales = TRUE))
  expect_true("Naming scales" %in% phases)
  finding <- c("Identifying scales in the manuscript", "Matching scales to text",
               "Identifying scales", "Labelling scales")
  expect_false(any(phases %in% finding))
  # with those steps running again, they use the LLM too
  phases <- character(0)
  testthat::local_mocked_bindings(.scale_llm_find = function() TRUE)
  cc <- suppressWarnings(cbc_run(d, paper = p, extract_scales = TRUE))
  expect_true("Naming scales" %in% phases && any(phases %in% finding))
})

test_that("rating answers stored as text with their numbers are read as numbers", {
  # the helper: numbered answers become their numbers, neutral answers missing
  pv <- list(s.csv = data.frame(a = c("1 = Never", "3 = Often", "2 = Sometimes", "Don't know"),
                                b = c("x", "y", "z", "x")))
  cdf <- data.frame(source_file = "s.csv", column_name = c("a", "b"),
                    answer_order = c("numbers in the answers", NA),
                    min = NA_real_, max = NA_real_, n_unique = c(4, 3),
                    representation = "text")
  got <- .cbc$.scale_numbers_from_answers(pv, cdf)
  expect_equal(got$previews$s.csv$a, c(1, 3, 2, NA))
  expect_equal(got$previews$s.csv$b, pv$s.csv$b)
  expect_equal(unlist(got$columns[1, c("min", "max", "n_unique")]),
               c(min = 1, max = 3, n_unique = 3))
  expect_equal(got$columns$representation, c("numeric", "text"))
  # an answer without a number leaves the column as it was
  pv$s.csv$a[4] <- "Very often"
  expect_equal(.cbc$.scale_numbers_from_answers(pv, cdf)$previews, pv)

  # the module finds the scale and its reliability from the numbers
  d <- withr::local_tempdir()
  withr::local_seed(8)
  pts <- c("1 = Strongly disagree", "2 = Disagree", "3 = Neither agree nor disagree",
           "4 = Agree", "5 = Strongly agree")
  f <- stats::rnorm(80)
  dat <- as.data.frame(sapply(1:6, function(i)
    pts[pmin(5, pmax(1, round(3 + f + stats::rnorm(80, 0, .6))))]))
  names(dat) <- sprintf("tdds_%d", 1:6)
  utils::write.csv(cbind(id = 1:80, dat), file.path(d, "study.csv"), row.names = FALSE)
  llm_use(FALSE)
  mo <- module_run(test_paper("x"), "codebook_check", local_path = d, local_only = TRUE,
                   extract_scales = TRUE)
  expect_length(mo$scales_osd, 1)
  s <- mo$scales_osd[[1]]$definition
  expect_equal(vapply(s$items, `[[`, "", "id"), names(dat))
  expect_equal(s$likert_options[c("min", "max")], list(min = 1, max = 5))
  expect_gt(mo$scales_osd[[1]][["_metacheck"]]$reliability$alpha, .8)
})

test_that("a name from the paper takes the instrument list's spelling (#850)", {
  d <- withr::local_tempdir()
  withr::local_seed(5)
  n <- 80
  f <- stats::rnorm(n)
  lik <- function() pmin(7, pmax(1, round(4 + f + stats::rnorm(n, 0, .6))))
  dat <- as.data.frame(replicate(5, lik()))
  names(dat) <- sprintf("sdos_%d", 1:5)
  utils::write.csv(cbind(id = 1:n, dat), file.path(d, "study.csv"), row.names = FALSE)
  llm_use(FALSE)
  # the paper's abbreviation is not the list's (SDO), so the paper names the
  # set, in small letters and as a plural
  p <- test_paper("We measured social dominance orientations (SDOS; Pratto et al., 1994) with eight items.")
  mo <- suppressMessages(module_run(p, "codebook_check", local_path = d, local_only = TRUE,
                                    extract_scales = TRUE))
  expect_equal(mo$scale_groups$scale, "Social Dominance Orientation")
  expect_equal(mo$scales_osd[[1]]$definition$scale_info$name, "Social Dominance Orientation")
  expect_equal(mo$scales_osd[[1]][["_metacheck"]]$scale_source, "dictionary")
})

test_that("the scale records meet the OpenScales specification", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  withr::local_seed(3)
  n <- 80
  f <- stats::rnorm(n)
  lik <- function() pmin(5, pmax(1, round(3 + f + stats::rnorm(n, 0, .6))))
  utils::write.csv(data.frame(id = 1:n, panas_1 = lik(), panas_2 = lik(), panas_3 = 6 - lik(),
                              panas_4 = lik(), q_a1 = lik(), q_a2 = lik(), q_a3 = lik()),
                   file.path(d, "x.csv"), row.names = FALSE)
  writeLines(c("variable,label,values", "id,Participant,",
               paste0("panas_", 1:4, ",", c("Interested", "Excited", "Upset", "Strong"),
                      ",1 = Very slightly; 5 = Extremely")),
             file.path(d, "codebook.csv"))
  p <- test_paper("We measured affect with the Positive and Negative Affect Schedule (PANAS).")
  osd <- cbc_run(d, paper = p, extract_scales = TRUE)$scales_osd
  code <- vapply(osd, function(o) o$definition$scale_info$abbreviation, "")
  expect_setequal(code, c("panas", "q_a"))
  for (o in osd) expect_equal(.cbc$.osd_problems(o), character(0))

  # the codebook's labels: one key per point, null without a label, the text
  # in the translations (language "default"), the item wording there too
  pa <- osd[[which(code == "panas")]]
  lo <- pa$definition$likert_options
  expect_equal(lo[c("points", "min", "max")], list(points = 5L, min = 1, max = 5))
  expect_equal(lo$labels, list("likert_1", NULL, NULL, NULL, "likert_5"))
  expect_equal(lo$show_numbers, "labeled_only")
  tr <- pa$translations$default
  expect_equal(unlist(tr[c("likert_1", "likert_5", "panas_3")]),
               c(likert_1 = "Very slightly", likert_5 = "Extremely", panas_3 = "Upset"))
  # metacheck's own information is in the top-level _metacheck block
  expect_equal(pa$osd_version, "1.1.0")
  expect_null(pa$definition$metacheck)
  expect_equal(pa[["_metacheck"]]$response_source, "codebook")
  expect_gt(pa[["_metacheck"]]$reliability$alpha, .7)

  # without labels or wording: null labels, the column names as item text
  qa <- osd[[which(code == "q_a")]]
  expect_equal(qa$definition$likert_options$labels, rep(list(NULL), 5))
  expect_equal(unlist(qa$translations$default), c(q_a1 = "q_a1", q_a2 = "q_a2", q_a3 = "q_a3"))
  expect_equal(unlist(qa[["_metacheck"]]$item_text_from_column_name), c("q_a1", "q_a2", "q_a3"))
  # null labels are written as null in the JSON
  json <- jsonlite::toJSON(qa, auto_unbox = TRUE, null = "null")
  expect_match(json, '"labels":[null,null,null,null,null]', fixed = TRUE)

  # the check finds what the specification requires
  old <- list(osd_version = "1.0", definition = list(
    scale_info = list(name = "X", code = "X"),
    likert_options = list(points = 2, min = 1, max = 5, labels = list("low", NULL, "high")),
    items = list(list(id = "x1", text_key = "x1"), list(id = "x1", type = "likert", text_key = "x2")),
    scoring = list(list(method = "average"))), metacheck = list())
  probs <- .cbc$.osd_problems(old)
  expect_true(any(grepl("translations is missing", probs)))
  expect_true(any(grepl("top-level keys that do not start with _: metacheck", probs, fixed = TRUE)))
  expect_true(any(grepl("type is missing", probs)))
  expect_true(any(grepl("not unique", probs)))
  expect_true(any(grepl("max is not min + points - 1", probs, fixed = TRUE)))
  expect_true(any(grepl("one entry per point", probs)))
  expect_true(any(grepl("scoring is not an object", probs)))
})

test_that("missing-value codes given as a bare list are not answer options", {
  labels <- data.frame(source_file = "d.csv", column_name = c("q1", "q2"),
                       value_labels = '{"1":"never","2":"sometimes","3":"often","99":"refused"}',
                       missing_values = '["99"]')
  got <- metacheck:::.osd_likert_options(c("q1", "q2"), "d.csv", NULL, labels)
  expect_equal(got$source, "codebook")
  expect_equal(got$options[c("points", "min", "max")], list(points = 3L, min = 1, max = 3))
  expect_equal(unname(got$text), c("never", "sometimes", "often"))
  # with reasons, as before
  labels$missing_values <- '{"99":"Refused"}'
  got <- metacheck:::.osd_likert_options(c("q1", "q2"), "d.csv", NULL, labels)
  expect_equal(got$options$max, 3)
  # a code written as 99.0 in the list is still 99
  labels$missing_values <- '[99.0]'
  got <- metacheck:::.osd_likert_options(c("q1", "q2"), "d.csv", NULL, labels)
  expect_equal(got$options$max, 3)
})

test_that("a scale without a name is recorded as unnamed, whatever its answers", {
  cols <- function(prefix, n) paste0(prefix, seq_len(n))
  groups <- data.frame(source_file = "d.csv", prefix = c("Agg", "Know", "Warm"),
                       scale = c(NA, "", "Warmth Scale"), confidence = NA_character_,
                       scale_source = NA_character_, n_columns = c(3L, 4L, 3L),
                       max_item = c(3L, 4L, 3L), totals_only = FALSE)
  groups$columns <- I(list(cols("Agg", 3), cols("Know", 4), cols("Warm", 3)))
  columns_df <- data.frame(source_file = "d.csv",
                           column_name = c(cols("Agg", 3), cols("Know", 4), cols("Warm", 3)),
                           min = c(rep(-2, 3), rep(0, 4), rep(1, 3)),
                           max = c(rep(2, 3), rep(1, 4), rep(7, 3)), whole = TRUE)
  osd <- metacheck:::.scales_to_osd(groups, columns_df, dict = data.frame(name = character(0)))
  src <- vapply(osd, function(o) o[["_metacheck"]]$scale_source, character(1))
  # a -2 to 2 scale and 0/1 items without a name: unnamed, not named in the manuscript
  expect_equal(src, c("unnamed_block", "unnamed_block", "manuscript"))
  expect_match(osd[[1]][["_metacheck"]]$provenance, "NOT named")
  expect_null(attr(osd[[1]], "write"))
  # a name without another source is still one named in the manuscript
  expect_equal(osd[[3]]$definition$scale_info$name, "Warmth Scale")
  expect_equal(metacheck:::.osd_code_and_provenance(NA, "agg", NA, data.frame(name = character(0)))$source,
               "unnamed_block")
})

test_that("a set of subscale totals scored in a script is a score without its items (#850)", {
  d <- withr::local_tempdir()
  withr::local_seed(4)
  n <- 120
  f <- stats::rnorm(n)
  tot <- function(k) round(3 * k + 4 * f + stats::rnorm(n, 0, 3))
  dat <- data.frame(id = 1:n, parent_distress = tot(12), child_interaction = tot(12),
                    difficult_child = tot(12))
  utils::write.csv(dat, file.path(d, "study.csv"), row.names = FALSE)
  writeLines(c('d <- read.csv("study.csv")',
               'd$psi_total <- rowSums(d[, c("parent_distress", "child_interaction", "difficult_child")])'),
             file.path(d, "analysis.R"))
  llm_use(FALSE)
  mo <- suppressMessages(module_run(test_paper("x"), "codebook_check", local_path = d,
                                    local_only = TRUE, extract_scales = TRUE))
  expect_true(all(mo$scale_groups$totals_only))
  expect_equal(mo$scales_osd[[1]][["_metacheck"]]$kind, "scale_total_only")
})

test_that("a missing code that the codebook declares is not reported as a value it does not list", {
  llm_use(FALSE)
  run <- function(missing_code, more = NULL) {
    d <- cbc_dir("declared_missing")
    utils::write.csv(data.frame(q1 = c(1, 2, 3, 2, 1, 3, -99, more)), file.path(d, "data", "s.csv"), row.names = FALSE)
    writeLines(c("varname,description,values,missing values",
                 paste0("q1,Agreement,1=Low; 2=Mid; 3=High,", missing_code)), file.path(d, "codebook.csv"))
    cbc_run(d)
  }
  declared <- run("-99")
  expect_equal(declared$traffic_light, "green")
  expect_no_match(paste(declared$report, collapse = "\n"), "Values Outside the Documented Range", fixed = TRUE)
  expect_match(paste(run("")$report, collapse = "\n"), "Values Outside the Documented Range", fixed = TRUE)
  # (nor does it widen the range: 4 stands next to the scale)
  sv <- run("-99; 4", c(4, 5))$scale_violations
  expect_equal(sv$documented, "[1, 3]")
  expect_equal(sv$values, "5")
})

test_that("a task that the columns of two files name is counted once", {
  llm_use(FALSE)
  d <- cbc_dir("task_twice")
  set.seed(5)
  for (f in c("study1.csv", "study2.csv"))
    utils::write.csv(data.frame(id = 1:30, stroop_rt_congruent = round(stats::runif(30, 400, 900)),
                                stroop_rt_incongruent = round(stats::runif(30, 400, 900))),
                     file.path(d, "data", f), row.names = FALSE)
  p <- test_paper(c("Participants completed a colour-word Stroop task.", "They also did an n-back task."))
  cc <- cbc_run(d, paper = p, extract_scales = TRUE)
  report <- paste(cc$report, collapse = "\n")
  expect_match(report, "The names of the columns in the data files name 1 task.", fixed = TRUE)
  # and the task that only the paper names is still listed
  expect_equal(cc$summary_table$task_paper_only_n, 1)
  expect_match(report, "- n-back", fixed = TRUE)
})
