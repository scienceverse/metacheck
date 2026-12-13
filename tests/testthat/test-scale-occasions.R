# a scale record (OSD) with items `ids`, name `name` and item wording `words`
rec <- function(ids, name = "", files = "d.csv", words = NULL, source = "unnamed_block") {
  tr <- stats::setNames(as.list(ids), ids)
  if (!is.null(words)) tr <- stats::setNames(as.list(words), ids)
  list(osd_version = "1.1.0",
       definition = list(scale_info = list(name = name, code = if (nzchar(name)) tolower(name) else tolower(ids[1])),
                         items = lapply(ids, function(i) list(id = i, type = "likert", text_key = i))),
       translations = list(default = tr),
       `_metacheck` = list(scale_source = if (nzchar(name)) source else "unnamed_block",
                           source_files = as.list(files),
                           item_text_from_column_name = if (is.null(words)) as.list(ids),
                           reliability = list(file = files[1], alpha = 0.8)))
}

test_that(".occasion_marker finds the one piece in which two occasions differ", {
  m <- metacheck:::.occasion_marker(c("B2I_happy_W1", "B2I_sad_W1"), c("B2I_sad_W3", "B2I_happy_W3"))
  expect_equal(m[c("a", "b", "word")], list(a = "1", b = "3", word = "W"))
  expect_equal(metacheck:::.occasion_marker(c("T0_pgsi_a", "T0_pgsi_b"), c("T1_pgsi_a", "T1_pgsi_b"))$word, "T")
  expect_equal(metacheck:::.occasion_marker(c("anx_Time_1_a", "anx_Time_1_b"),
                                            c("anx_Time_2_a", "anx_Time_2_b"))$word, "Time")
  expect_equal(metacheck:::.occasion_marker(c("Pre_x_1", "Pre_x_2"), c("Post_x_1", "Post_x_2"))[c("a", "b")],
               list(a = "Pre", b = "Post"))
  # not two occasions: other items (the number varies within a set), two pieces
  # differ, different numbers of columns, a column in both
  expect_null(metacheck:::.occasion_marker(c("PAN_1", "PAN_2"), c("PAN_3", "PAN_5")))
  expect_null(metacheck:::.occasion_marker(c("a_W1_x1", "a_W1_x2"), c("b_W2_x1", "b_W2_x2")))
  expect_null(metacheck:::.occasion_marker(c("x_W1", "y_W1"), c("x_W2", "y_W2", "z_W2")))
  expect_null(metacheck:::.occasion_marker(c("x_W1", "y_W1"), c("x_W1", "y_W2")))
  expect_null(metacheck:::.occasion_marker("x_W1", "x_W2"))
})

test_that(".occasion_pair joins occasions by a time word or by the same wording only", {
  pair <- metacheck:::.occasion_pair
  expect_true(pair(rec(c("anx1_W1", "anx2_W1")), rec(c("anx1_W2", "anx2_W2")))$timed)
  expect_false(is.null(pair(rec(c("Pre_x_1", "Pre_x_2")), rec(c("Post_x_1", "Post_x_2")))))
  # (in the order of time, not of the alphabet)
  got <- metacheck:::.osd_merge_occasions(list(rec(c("post_a", "post_b")), rec(c("pre_a", "pre_b"))))
  expect_equal(vapply(got[[1]][["_metacheck"]]$occasions, `[[`, "", "label"), c("pre", "post"))
  # other scales numbered alike, and a bare number without wording: apart
  expect_null(pair(rec(c("win_happy1", "win_happy2")), rec(c("win_afraid1", "win_afraid2"))))
  expect_null(pair(rec(c("story9_1", "story9_2")), rec(c("story10_1", "story10_2"))))
  expect_null(pair(rec(c("Q47_1", "Q47_2")), rec(c("Q48_1", "Q48_2"))))
  # the same wording (without its numbers), different for each item: joined
  w <- c("I feel calm", "I feel tense")
  m <- pair(rec(c("Q47_1", "Q47_2"), words = w), rec(c("Q48_1", "Q48_2"), words = paste(w, "(2)")))
  expect_false(is.null(m))
  expect_false(m$timed)
  # wording that differs, or one instruction as every item's text: apart
  expect_null(pair(rec(c("Q47_1", "Q47_2"), words = w), rec(c("Q48_1", "Q48_2"), words = c("I sleep", "I eat"))))
  same <- c("Rate on a scale of 1 to 7", "Rate on a scale of 1 to 7")
  expect_null(pair(rec(c("DSCa_1", "DSCa_2"), words = same), rec(c("DSCb_1", "DSCb_2"), words = same)))
  # the wording is compared item by item, whatever order the items are in
  expect_false(is.null(pair(rec(c("Q47_1", "Q47_2"), words = w),
                            rec(c("Q48_2", "Q48_1"), words = rev(w)))))
})

test_that(".osd_merge_occasions makes one record of a scale's occasions", {
  osds <- list(rec(c("anx1_W1", "anx2_W1", "anx3_W1"), files = "w.csv"),
               rec(c("dep1", "dep2", "dep3")),
               rec(c("anx3_W2", "anx1_W2", "anx2_W2"), name = "Anxiety Scale", files = "w.csv"),
               rec(c("anx1_W10", "anx2_W10", "anx3_W10"), files = "w10.csv"),
               # the W1 set again, in another file: the same occasion
               rec(c("anx1_W1", "anx2_W1", "anx3_W1"), files = "w_copy.csv"))
  got <- metacheck:::.osd_merge_occasions(osds)
  expect_length(got, 2)
  # the best named record stands for the scale; the record of dep1-3 is untouched
  expect_identical(got[[1]], osds[[2]])
  m <- got[[2]]
  expect_equal(m$definition$scale_info$name, "Anxiety Scale")
  occ <- m[["_metacheck"]]$occasions
  expect_equal(vapply(occ, `[[`, "", "label"), c("W1", "W2", "W10"))
  # each occasion's columns in the order of the record's items
  expect_equal(unlist(m$definition$items |> lapply(`[[`, "id")), c("anx3_W2", "anx1_W2", "anx2_W2"))
  expect_equal(unlist(occ[[1]]$columns), c("anx3_W1", "anx1_W1", "anx2_W1"))
  expect_equal(unlist(occ[[3]]$columns), c("anx3_W10", "anx1_W10", "anx2_W10"))
  expect_setequal(unlist(occ[[1]]$source_files), c("w.csv", "w_copy.csv"))
  expect_equal(unlist(occ[[3]]$source_files), "w10.csv")
  # nothing to merge: the records as they are
  expect_identical(metacheck:::.osd_merge_occasions(osds[2]), osds[2])
  expect_identical(metacheck:::.osd_merge_occasions(osds[1:2]), osds[1:2])
})

test_that("the same items under other column names in another file are one scale, without an occasion label", {
  w <- c("How much do you identify with your community", "How much do you identify with all humans")
  osds <- list(rec(c("IWAH1", "IWAH2"), name = "Identification with All Humanity Scale",
                   files = "uk.sav", words = w, source = "dictionary"),
               rec(c("Empathy1", "Empathy2"), files = "ie.sav", words = w))
  got <- metacheck:::.osd_merge_occasions(osds)
  expect_length(got, 1)
  occ <- got[[1]][["_metacheck"]]$occasions
  expect_length(occ, 2)
  expect_null(occ[[1]]$label)
  expect_null(occ[[2]]$label)
  expect_equal(unlist(occ[[2]]$columns), c("Empathy1", "Empathy2"))
  # in one file, the same wording under two names is two occasions
  osds[[2]][["_metacheck"]]$source_files <- list("uk.sav")
  occ <- metacheck:::.osd_merge_occasions(osds)[[1]][["_metacheck"]]$occasions
  expect_setequal(vapply(occ, `[[`, "", "label"), c("IWAH", "Empathy"))
})

test_that(".osd_occasion_views gives one record per occasion, each pointing to the scale's record", {
  osds <- list(rec(c("anx1_W1", "anx2_W1")), rec(c("anx1_W2", "anx2_W2"), files = "w2.csv"), rec(c("dep1", "dep2")))
  osds[[1]][["_metacheck"]]$reliability <- list(file = "d.csv", alpha = 0.7)
  osds[[2]][["_metacheck"]]$reliability <- list(file = "w2.csv", alpha = 0.9)
  m <- metacheck:::.osd_merge_occasions(osds)
  expect_length(m, 2)
  v <- metacheck:::.osd_occasion_views(m)
  expect_length(v, 3)
  # the merged record (first) as its two occasions, then dep1-2 as it is
  expect_equal(vapply(v[1:2], function(x) attr(x, "occasion"), ""), c("W1", "W2"))
  expect_null(attr(v[[3]], "occasion"))
  expect_identical(v[[3]], osds[[3]])
  expect_equal(vapply(v[[2]]$definition$items, `[[`, "", "id"), c("anx1_W2", "anx2_W2"))
  expect_equal(unlist(v[[2]][["_metacheck"]]$source_files), "w2.csv")
  expect_equal(v[[2]][["_metacheck"]]$reliability$alpha, 0.9)
  expect_equal(v[[1]][["_metacheck"]]$reliability$alpha, 0.7)
  expect_null(v[[2]][["_metacheck"]]$occasions)
  expect_identical(attr(v[[1]], "osd"), m[[1]])
  expect_identical(attr(v[[2]], "osd"), m[[1]])
})

test_that("the RO-Crate describes each occasion's columns as a scale with one .osd file", {
  repo <- withr::local_tempdir()
  set.seed(5)
  n <- 90
  f <- rnorm(n)
  lik <- function() pmin(5, pmax(1, round(3 + f + rnorm(n, 0, .6))))
  d <- data.frame(id = seq_len(n))
  for (w in 1:3) for (i in 1:4) d[[sprintf("W%d_anx_%d", w, i)]] <- lik()
  utils::write.csv(d, file.path(repo, "panel.csv"), row.names = FALSE)
  out <- withr::local_tempdir()
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, out, quiet = TRUE, scales = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  scales <- graph[type == "metacheck:Scale"]
  expect_length(scales, 3)
  expect_setequal(vapply(scales, function(s) s[["metacheck:occasion"]] %||% NA_character_, ""), c("W1", "W2", "W3"))
  osd <- unique(vapply(scales, function(s) s$subjectOf[["@id"]], ""))
  expect_length(osd, 1)
  expect_length(list.files(file.path(out, "openscales"), "[.]osd$", recursive = TRUE), 1)
  rec <- jsonlite::fromJSON(file.path(out, osd), simplifyVector = FALSE)
  expect_length(rec[["_metacheck"]]$occasions, 3)
  # every rating column is in a scale; each occasion has its own reliability
  vars <- graph[vapply(graph, function(e) !is.null(e[["metacheck:inScale"]]), logical(1))]
  expect_length(vars, 12)
  fx <- graph[[which(vapply(graph, `[[`, "", "@id") == "panel.csv")]]
  expect_null(fx[["metacheck:ratingColumnsNotInScale"]])
  expect_true(all(vapply(scales, function(s) s[["metacheck:reliability"]]$alpha > .7, TRUE)))
})
