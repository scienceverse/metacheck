# Scale identification helpers and the reference instrument tables.
#
# Offline tests of the helpers that find and name scales: paper-context
# retrieval, scale-block detection, the paper-text scan, and the lookup of a
# named instrument in scale_meta / scale_items / scale_scoring. The module-level
# scale tests (codebook_check with extract_scales = TRUE) live in
# test-module-codebook_check.R.

test_that("scale paper-context retrieves naming sentences and corroborates", {
  p <- test_paper(c(
    "Affect was measured with the 20-item Positive and Negative Affect Schedule (PANAS).",
    "Participants rated how interested and enthusiastic they felt.",
    "Self-esteem was assessed using the Rosenberg scale."))

  ctx <- metacheck:::.scale_paper_context(
    p, prefixes = rep("panas", 10),
    labels = c("Interested", "Distressed", "Excited", "Enthusiastic", "Proud"))
  # It finds the PANAS-naming sentence (via prefix) and the item-word sentence.
  expect_true(any(grepl("PANAS", ctx)))
  expect_true(any(grepl("enthusiastic", ctx, ignore.case = TRUE)))

  # Corroboration: PANAS is named in this context, Rosenberg is not.
  expect_true(metacheck:::.scale_name_in_text(
    "Positive and Negative Affect Schedule (PANAS)", ctx))
  expect_false(metacheck:::.scale_name_in_text("Rosenberg Self-Esteem Scale", ctx))

  # No paper text / generic prefixes -> no context, no crash.
  expect_length(metacheck:::.scale_paper_context(
    test_paper(), prefixes = c("q", "v"), labels = NA_character_), 0)
})

test_that("scale-block detection groups items and splits by prefix", {
  # 8 panas items then 6 rse items, same 1-5 metric, adjacent -> two blocks.
  set.seed(2)
  df <- as.data.frame(matrix(sample(1:5, 30 * 14, replace = TRUE), nrow = 30))
  names(df) <- c(paste0("panas_", 1:8), paste0("rse_", 1:6))
  blocks <- metacheck:::.detect_scale_blocks(df)
  expect_length(blocks, 2)
  expect_equal(vapply(blocks, length, integer(1)), c(8L, 6L))
  # `.scale_min_items` is 3, deliberately: it catches genuine short scales
  # (3-item subscales) and the naming stage filters the noisier small fragments
  # out. So both a 4-item and a 3-item block are returned ...
  df2 <- as.data.frame(matrix(sample(1:5, 30 * 4, replace = TRUE), nrow = 30))
  names(df2) <- paste0("x_", 1:4)
  expect_length(metacheck:::.detect_scale_blocks(df2), 1)
  df3 <- as.data.frame(matrix(sample(1:5, 30 * 3, replace = TRUE), nrow = 30))
  names(df3) <- paste0("y_", 1:3)
  expect_length(metacheck:::.detect_scale_blocks(df3), 1)
  # ... and a 2-item block is below the minimum and is not returned.
  df4 <- as.data.frame(matrix(sample(1:5, 30 * 2, replace = TRUE), nrow = 30))
  names(df4) <- paste0("z_", 1:2)
  expect_length(metacheck:::.detect_scale_blocks(df4), 0)
})

test_that("scale-block detection reads LimeSurvey names QUESTION[ITEM]", {
  expect_equal(metacheck:::.scale_name_prefix(
    c("SUPPORT[UTIL01]", "SUPPORT[QUAL02]", "Zeitraum[LEC1]", "bfi_1", "RSE10")),
    c("support", "support", "zeitraum", "bfi", "rse"))
  # the items of one question form one block, the next question another, and a
  # score column stored after them is found as their mean
  set.seed(3)
  df <- as.data.frame(matrix(sample(1:7, 40 * 8, replace = TRUE), nrow = 40))
  names(df) <- c(paste0("SURV[SURV0", 1:5, "]"), paste0("INTR[INTR0", 1:3, "]"))
  blocks <- metacheck:::.detect_scale_blocks(df)
  expect_equal(lapply(blocks, function(b) names(df)[b]),
               list(names(df)[1:5], names(df)[6:8]))
  df$Surveillance <- rowMeans(df[1:5])
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  utils::write.csv(df, file.path(d, "data", "lime.csv"), row.names = FALSE)
  cols <- suppressMessages(module_run(test_paper("x"), "data_check",
                                      local_path = d, local_only = TRUE))$table
  expect_equal(cols$score_of[cols$column_name == "Surveillance"],
               "mean of 5 items: SURV[SURV01] to SURV[SURV05]")
})

test_that("a rating-like block holds whole numbers, not model parameters", {
  cd <- data.frame(source_file = "f.csv",
                   column_name = c(paste0("q", 1:3), paste0("drift_", 1:3), paste0("yn", 1:3)),
                   min = c(1, 1, 1, 0.89, 0.03, 0.10, NA, NA, NA),
                   max = c(7, 7, 7, 2.34, 3.26, 3.56, NA, NA, NA),
                   whole = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, NA, NA, NA))
  expect_true(metacheck:::.scale_block_is_ratinglike(paste0("q", 1:3), "f.csv", cd))
  expect_false(metacheck:::.scale_block_is_ratinglike(paste0("drift_", 1:3), "f.csv", cd))
  # one stored mean among the items does not reject the block
  expect_true(metacheck:::.scale_block_is_ratinglike(c("q1", "q2", "q3", "drift_1"), "f.csv", cd))
})

test_that("paper-text scan finds named instruments and ignores unrelated text", {
  p <- test_paper(c(
    "We administered the 20-item PANAS and the Rosenberg Self-Esteem Scale.",
    "Personality was measured with the HEXACO inventory."))
  hits <- metacheck:::.scan_paper_for_scales(p)
  # The scan now returns canonical dictionary names (from `scales`), not the old
  # hardcoded keys.
  expect_true(all(c("Positive and Negative Affect Schedule",
                    "Rosenberg Self-Esteem Scale",
                    "HEXACO Personality Inventory") %in% hits))

  # No instruments mentioned -> no hits; a bare paper -> empty, no error.
  none <- test_paper(c("We recorded reaction times.", "No surveys were used."))
  expect_length(metacheck:::.scan_paper_for_scales(none), 0)
  expect_length(metacheck:::.scan_paper_for_scales(NULL), 0)

  # Acronym-only mention is enough (word-boundary, not a substring of a word).
  acr <- test_paper("Stress was indexed by the PSS.")
  expect_true("Perceived Stress Scale" %in% metacheck:::.scan_paper_for_scales(acr))
})

test_that("a dictionary instrument resolves to its reference items and scoring", {
  # IPIP Need for Cognition: 10 items, 4 reverse-keyed, alpha .93 upstream.
  code <- metacheck:::.scale_ref_code("IPIP Need for Cognition Scale", scales)
  expect_equal(code, "IPIP-NFC")
  ref <- metacheck:::.scale_reference(code)
  expect_equal(ref$meta$n_items, 10)
  expect_equal(nrow(ref$items), 10)
  expect_equal(sum(ref$items$reverse), 4)
  expect_true(all(ref$scoring$alpha == 0.93))

  # Every OpenScales code in the name dictionary has a reference definition.
  coded <- scales$code[nzchar(scales$code)]
  expect_true(all(coded %in% scale_meta$code))

  # A curated addition (no upstream code) and an unknown name resolve to NA.
  expect_true(is.na(metacheck:::.scale_ref_code(
    "Positive and Negative Affect Schedule", scales)))
  expect_true(is.na(metacheck:::.scale_ref_code("Not A Real Scale", scales)))
  expect_null(metacheck:::.scale_reference(NA_character_))
})

test_that("the instrument and task lists are read without metacheck attached (#844)", {
  skip_if_not_installed("callr")
  # A dataset is kept in the package's store of lazy data, not in its
  # namespace, so reading it by name found it only when metacheck was attached
  # (library() or devtools::load_all(), as in these tests). A fresh R process
  # loads metacheck without attaching it: from the source when the tests run
  # on it, else the installed package (as in R CMD check).
  root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
  # An installed package also has a DESCRIPTION and a folder R, and covr runs the
  # tests from inside it: only the source has the .R files
  src <- if (file.exists(file.path(root, "R", "data-read.R"))) root else ""
  n <- callr::r(function(src) {
    if (nzchar(src)) suppressMessages(pkgload::load_all(src, attach = FALSE, quiet = TRUE))
    else loadNamespace("metacheck")
    ref <- metacheck:::.scale_ref_data()
    c(attached = "package:metacheck" %in% search(),
      scales = nrow(metacheck:::.scale_dictionary()), scales_data = nrow(metacheck::scales),
      tasks = nrow(metacheck:::.task_dictionary()), tasks_data = nrow(metacheck::tasks),
      meta = NROW(ref$meta), items = NROW(ref$items), scoring = NROW(ref$scoring))
  }, args = list(src = src), show = FALSE)
  expect_equal(unname(n["attached"]), 0)
  expect_gt(n[["scales"]], 0)
  expect_equal(n[["scales"]], n[["scales_data"]])
  expect_equal(n[["tasks"]], n[["tasks_data"]])
  expect_gt(n[["meta"]], 0)
  expect_gt(n[["items"]], 0)
  expect_gt(n[["scoring"]], 0)
})
