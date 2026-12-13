items_with_reversed <- function(n = 300, seed = 5) {
  withr::local_seed(seed)
  t <- stats::rnorm(n)
  lam <- c(.8, .7, .6, .5, .4, .7)
  X <- sapply(lam, function(l) round(pmin(5, pmax(1, 3 + 1.2 * (l * t + stats::rnorm(n, 0, sqrt(1 - l^2)))))))
  colnames(X) <- paste0("i", 1:6)
  X
}

test_that(".scale_reliability gives alpha, omega and item-rest correlations, after reversing what was stored reversed", {
  X <- items_with_reversed()
  stored <- X
  stored[, 3] <- 6 - stored[, 3]          # item 3 stored the other way round
  r <- metacheck:::.scale_reliability(as.data.frame(stored))

  expect_equal(r$reversed, "i3")
  expect_equal(r$n_items, 6)
  expect_equal(r$n_complete, 300)
  # alpha from its definition, on the items as authors score them
  k <- 6
  alpha <- k / (k - 1) * (1 - sum(apply(X, 2, stats::var)) / stats::var(rowSums(X)))
  expect_equal(r$alpha, alpha)
  R <- stats::cor(X)
  expect_equal(r$mean_r, mean(R[upper.tri(R)]))
  expect_equal(r$alpha_standardized, k * r$mean_r / (1 + (k - 1) * r$mean_r))
  expect_equal(unname(r$item_rest_r[["i1"]]), stats::cor(X[, 1], rowSums(X[, -1])))
  # the item stored reversed lowers alpha as stored
  expect_lt(r$alpha_as_stored, r$alpha - .2)
  expect_gt(r$omega_total, .7)
  expect_lt(r$omega_total, .8)
})

test_that(".scale_reliability agrees with psych and lavaan", {
  skip_if_not_installed("psych")
  skip_if_not_installed("lavaan")
  X <- as.data.frame(items_with_reversed())
  r <- metacheck:::.scale_reliability(X)
  a <- psych::alpha(X, check.keys = FALSE, warnings = FALSE)
  expect_equal(r$alpha, a$total$raw_alpha, tolerance = 1e-6)
  expect_equal(r$alpha_standardized, a$total$std.alpha, tolerance = 1e-6)
  expect_equal(unname(r$item_rest_r), a$item.stats$r.drop, tolerance = 1e-6)
  fit <- lavaan::cfa("f =~ i1 + i2 + i3 + i4 + i5 + i6", data = as.data.frame(scale(X)), std.lv = TRUE)
  pe <- lavaan::parameterEstimates(fit)
  l <- pe$est[pe$op == "=~"]
  u <- pe$est[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs != "f"]
  expect_equal(r$omega_total, sum(l)^2 / (sum(l)^2 + sum(u)), tolerance = 1e-3)
})

test_that(".scale_reliability handles too few rows, items without variation, two items and text numbers", {
  X <- as.data.frame(items_with_reversed())
  few <- metacheck:::.scale_reliability(X[1:5, ])
  expect_true(is.na(few$alpha))
  expect_match(few$note, "fewer than 10 rows")

  X$flat <- 3
  r <- metacheck:::.scale_reliability(X)
  expect_equal(r$dropped, "flat")
  expect_equal(length(r$item_rest_r), 6)

  two <- metacheck:::.scale_reliability(X[, 1:2])
  expect_false(is.na(two$alpha))
  expect_true(is.na(two$omega_total))   # one factor needs three items

  txt <- X[, 1:4]
  txt$i1 <- as.character(txt$i1)
  expect_equal(metacheck:::.scale_reliability(txt)$alpha,
               metacheck:::.scale_reliability(X[, 1:4])$alpha)
})

test_that("codebook_check adds the reliability of each scale to its record", {
  withr::local_options(metacheck.llm.use = FALSE)
  X <- as.data.frame(items_with_reversed())
  names(X) <- paste0("anx_", 1:6)
  d <- withr::local_tempdir()
  utils::write.csv(cbind(id = sprintf("p%03d", seq_len(nrow(X))), X),
                   file.path(d, "data.csv"), row.names = FALSE)
  mo <- suppressMessages(report_module_run(test_paper("x"), c("data_check", "codebook_check"),
    args = list(data_check = list(local_path = d, local_only = TRUE),
                codebook_check = list(extract_scales = TRUE))))
  osd <- Filter(function(o) "anx_1" %in% vapply(o$definition$items, function(it) it$id, ""),
                mo$codebook_check$scales_osd)
  expect_length(osd, 1)
  rel <- osd[[1]]$definition$metacheck$reliability
  expect_equal(rel$n_items, 6)
  expect_equal(rel$alpha, round(metacheck:::.scale_reliability(X)$alpha, 3))
  expect_true(all(c("alpha_standardized", "omega_total", "mean_r", "item_rest_r") %in% names(rel)))
})

test_that(".osd_add_reliability gives a scale found in two data files the reliability in each", {
  X <- as.data.frame(items_with_reversed())
  Y <- as.data.frame(items_with_reversed(n = 200, seed = 9))
  osd <- list(list(definition = list(
    items = lapply(paste0("i", 1:6), function(x) list(id = x)),
    metacheck = list(source_files = list("a.csv", "b.sav")))))
  out <- metacheck:::.osd_add_reliability(osd, list(a.csv = X, b.sav = Y))
  mc <- out[[1]]$definition$metacheck
  # the first file's, as before, and each file's own
  expect_equal(mc$reliability$file, "a.csv")
  expect_equal(mc$reliability$alpha, round(metacheck:::.scale_reliability(X)$alpha, 3))
  expect_equal(names(mc$reliability_by_file), c("a.csv", "b.sav"))
  expect_equal(mc$reliability_by_file[["b.sav"]]$n_complete, 200)
  expect_equal(mc$reliability_by_file[["b.sav"]]$alpha, round(metacheck:::.scale_reliability(Y)$alpha, 3))

  # a scale in one file gets no list by file
  one <- metacheck:::.osd_add_reliability(osd, list(a.csv = X))
  expect_null(one[[1]]$definition$metacheck$reliability_by_file)
  expect_equal(one[[1]]$definition$metacheck$reliability$n_complete, 300)
  # no file with the items: the record is left as is
  expect_identical(metacheck:::.osd_add_reliability(osd, list(c.csv = X)), osd)
})

test_that(".scale_versions finds items answered in parallel versions by different respondents", {
  X <- as.data.frame(items_with_reversed(n = 60))[, 1:4]
  d <- cbind(setNames(X, paste0("dk", 1:4)), setNames(X, paste0("mb", 1:4)))
  d[31:60, 1:4] <- NA
  d[1:30, 5:8] <- NA
  expect_equal(metacheck:::.scale_versions(d),
               list(paste0("dk", 1:4), paste0("mb", 1:4)))
  # versions of unequal size, or too few rows in one, are not parallel versions
  expect_null(metacheck:::.scale_versions(d[, 1:7]))
  d2 <- d
  d2[1:25, 1] <- NA
  expect_null(metacheck:::.scale_versions(d2))
  # items with complete rows are one version, not several
  expect_null(metacheck:::.scale_versions(X))
})

test_that(".scale_groups_filter removes groups whose answers are not a scale, unless the paper names them", {
  withr::local_seed(3)
  X <- as.data.frame(items_with_reversed(n = 60))
  noise <- data.frame(a1 = sample(1:5, 60, TRUE), a2 = sample(1:5, 60, TRUE),
                      a3 = sample(1:5, 60, TRUE))
  sparse <- X[, 1:3]
  names(sparse) <- paste0("s", 1:3)
  sparse[seq(1, 60, 2), 1] <- NA
  sparse[seq(2, 60, 2), 2] <- NA
  sg <- data.frame(source_file = "f", prefix = c("i", "a", "s", "a2"),
                   scale = c(NA, NA, NA, "Named Scale"),
                   confidence = c(NA, NA, NA, "high"),
                   scale_source = c(NA, NA, NA, "manuscript"))
  sg$columns <- I(list(names(X), names(noise), names(sparse), names(noise)))
  r <- metacheck:::.scale_groups_filter(sg, list(f = cbind(X, noise, sparse)))
  expect_equal(r$prefix, c("i", "a2"))
  dr <- attr(r, "dropped")
  expect_equal(dr$prefix, c("a", "s"))
  expect_match(dr$reason[1], "alpha")
  expect_match(dr$reason[2], "fewer than 10 rows")
})

test_that(".scale_number_groups groups names that differ in one number, wherever it stands", {
  g <- metacheck:::.scale_number_groups(c(
    "CES.D_1_index", "CES.D_2_index", "CES.D_3_index", "age",
    "q_24_SNSatti", "q_25_SNSatti", "q_26_SNSatti",
    "KH1correct", "KH2correct", "KH3correct",
    "SS_1.0", "SS_2.0", "SS_3.0", "x1", "x2"))
  expect_equal(vapply(g, `[[`, "", "stem"), c("CES.D", "SNSatti", "KH", "SS"))
  expect_equal(g[[4]]$cols, c("SS_1.0", "SS_2.0", "SS_3.0"))
  # of two numbers shared by as many columns, the last one is the item number
  g <- metacheck:::.scale_number_groups(c(paste0("rf1_", 1:3), paste0("rf2_", 1:3), paste0("rf3_", 1:3)))
  expect_equal(lapply(g, `[[`, "cols"),
               list(paste0("rf1_", 1:3), paste0("rf2_", 1:3), paste0("rf3_", 1:3)))
})

test_that(".scale_number_groups joins items stored under a mark for reversed", {
  g <- metacheck:::.scale_number_groups(c(
    "SDO1", "SDO2", "SDO3R", "SDO4R", "neuro_1", "neuro_2", "neuro_3_rev",
    "R_abl1", "abl2", "abl3", "abl4", "CES.D_1_index", "CES.D_2_index",
    "CES.D_3_indexR"))
  expect_equal(vapply(g, `[[`, "", "stem"), c("SDO", "neuro", "abl", "CES.D"))
  expect_equal(g[[1]]$cols, c("SDO1", "SDO2", "SDO3R", "SDO4R"))
  expect_equal(g[[1]]$marked, c("SDO3R", "SDO4R"))
  expect_equal(g[[3]]$cols, c("R_abl1", "abl2", "abl3", "abl4"))
  # a marked copy of an item that is there is not joined
  g <- metacheck:::.scale_number_groups(c("anx1", "anx2", "anx3", "anx3r"))
  expect_equal(g[[1]]$cols, c("anx1", "anx2", "anx3"))
  expect_length(g[[1]]$marked, 0)
  # other added text is not a mark (Qualtrics timing columns)
  g <- metacheck:::.scale_number_groups(c("item1", "item2", "item3", "item4_First Click",
                                         "item5_First Click", "item6_First Click"))
  expect_equal(lapply(g, `[[`, "cols"),
               list(paste0("item", 1:3), paste0("item", 4:6, "_First Click")))
  # without join_marks, as before
  g <- metacheck:::.scale_number_groups(c("SDO1", "SDO2", "SDO3", "SDO4R", "SDO5R", "SDO6R"),
                                        join_marks = FALSE)
  expect_length(g, 2)
})

test_that(".scale_prefix_groups keeps marked items joined only when they go with the others", {
  withr::local_seed(3)
  n <- 200
  f <- stats::rnorm(n)
  item <- function(s = f) round(pmin(5, pmax(1, 3 + s + stats::rnorm(n))))
  # the marked items are not reversed yet (they correlate negatively with
  # the others): they still go with the others
  d <- data.frame(SDO1 = item(), SDO2 = item(), SDO3 = item(),
                  SDO4R = 6 - item(), SDO5R = 6 - item(), SDO6R = 6 - item())
  g <- metacheck:::.scale_prefix_groups(d)
  expect_length(g, 1)
  expect_equal(g[[1]]$columns, names(d))
  # the marked items measure something else: two groups, as before
  f2 <- stats::rnorm(n)
  d[4:6] <- lapply(1:3, function(i) item(f2))
  g <- metacheck:::.scale_prefix_groups(d)
  expect_equal(unname(lapply(g, `[[`, "columns")),
               list(c("SDO1", "SDO2", "SDO3"), c("SDO4R", "SDO5R", "SDO6R")))
})

test_that(".scale_split_by_correlation splits a group holding two scales only when the parts also differ in name or answer range", {
  withr::local_seed(2)
  n <- 200
  mk <- function(k, top) {
    f <- stats::rnorm(n)
    sapply(1:k, function(i) round(pmin(top, pmax(1, (top + 1) / 2 + f + stats::rnorm(n)))))
  }
  # two scales, one name pattern, different answer ranges: split
  d <- as.data.frame(cbind(mk(6, 5), mk(6, 7)))
  names(d) <- paste0("q", 1:12)
  expect_equal(metacheck:::.scale_split_by_correlation(names(d), d),
               list(paste0("q", 1:6), paste0("q", 7:12)))
  # two scales, one name pattern, one answer range: left whole
  d2 <- as.data.frame(cbind(mk(6, 5), mk(6, 5)))
  names(d2) <- paste0("q", 1:12)
  expect_length(metacheck:::.scale_split_by_correlation(names(d2), d2), 1)
  # the same with different names: split
  names(d2) <- c(paste0("anx", 1:6), paste0("dep", 1:6))
  expect_length(metacheck:::.scale_split_by_correlation(names(d2), d2), 2)
  # one scale: left whole
  d3 <- as.data.frame(mk(12, 5))
  names(d3) <- c(paste0("anx", 1:6), paste0("dep", 1:6))
  expect_length(metacheck:::.scale_split_by_correlation(names(d3), d3), 1)
})
