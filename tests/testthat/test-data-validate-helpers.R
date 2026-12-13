# The helpers of the data-validation part of data_check stood in the module
# file, where no test could call them (DC-18). These tests call them directly.

test_that(".dv_excel_inspect gives the sheets in the order of the workbook, with their names", {
  skip_if_not_installed("openxlsx")
  # "gamma" is stored in sheet3.xml and shown first; it has the empty row
  d <- withr::local_tempdir()
  wb <- openxlsx::createWorkbook()
  for (s in c("alpha", "beta", "gamma")) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, data.frame(id = 1:4, v = 1:4))
  }
  openxlsx::writeData(wb, "gamma", data.frame(id = c(1, 2, NA, 4), v = c(1, 2, NA, 4)))
  openxlsx::worksheetOrder(wb) <- c(3, 1, 2)
  path <- file.path(d, "reordered.xlsx")
  openxlsx::saveWorkbook(wb, path)

  obs <- .dv_excel_inspect(path)
  expect_named(obs, "sheets")
  expect_equal(vapply(obs$sheets, \(s) s$name, character(1)), c("gamma", "alpha", "beta"))
  expect_equal(vapply(obs$sheets, \(s) s$empty_rows, integer(1)), c(1L, 0L, 0L))
  expect_named(obs$sheets[[1]], c("name", "color_cells", "merges", "empty_rows", "empty_cols"))

  # a file that is not there, or is no workbook
  expect_null(.dv_excel_inspect(file.path(d, "none.xlsx")))
  writeLines("not a zip", file.path(d, "bad.xlsx"))
  expect_null(.dv_excel_inspect(file.path(d, "bad.xlsx")))
})

test_that(".dv_excel_inspect names the right sheet in a workbook of more than nine sheets", {
  skip_if_not_installed("openxlsx")
  # sorted as text, sheet10.xml comes before sheet2.xml
  d <- withr::local_tempdir()
  wb <- openxlsx::createWorkbook()
  sheets <- sprintf("s%02d", 1:12)
  for (s in sheets) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, data.frame(id = 1:4, v = 1:4))
  }
  openxlsx::writeData(wb, "s02", data.frame(id = c(1, 2, NA, 4), v = c(1, 2, NA, 4)))
  path <- file.path(d, "twelve.xlsx")
  openxlsx::saveWorkbook(wb, path)

  obs <- .dv_excel_inspect(path)
  expect_equal(vapply(obs$sheets, \(s) s$name, character(1)), sheets)
  expect_equal(which(vapply(obs$sheets, \(s) s$empty_rows, integer(1)) > 0), 2L)
})

test_that(".dv_ods_inspect counts the empty rows and columns of a sheet", {
  skip_if_not_installed("readODS")
  d <- withr::local_tempdir()
  path <- file.path(d, "t.ods")
  readODS::write_ods(data.frame(id = c(1, 2, NA, 4), v = c(1, 2, NA, 4), e = NA), path)

  obs <- .dv_ods_inspect(path)
  expect_length(obs$sheets, 1)
  expect_named(obs$sheets[[1]], c("name", "color_cells", "merges", "empty_rows", "empty_cols"))
  expect_equal(obs$sheets[[1]]$empty_rows, 1L)
  expect_equal(obs$sheets[[1]]$empty_cols, 1L)
  expect_equal(obs$sheets[[1]]$color_cells, 0L)

  expect_null(.dv_ods_inspect(file.path(d, "none.ods")))
})

test_that(".dv_ods_col_letter gives spreadsheet column letters", {
  expect_equal(vapply(c(1, 26, 27, 52, 703), .dv_ods_col_letter, character(1)),
               c("A", "Z", "AA", "AZ", "AAA"))
})

test_that(".dv_careless_by_respondent gives the empty table when every flagged row has a missing id (#758)", {
  block_df <- data.frame(scale = "ugds (1-5, 19 items)", respondent = NA_character_,
                         longstring = c(19, 19), irv = 0, reason = "straightlining",
                         n_items = 19L, straight_cut = 16L, scale_range = "1-5",
                         source_file = "s2.omv")
  obs <- .dv_careless_by_respondent(block_df)
  expect_equal(nrow(obs), 0)
  expect_named(obs, c("respondent", "source_file", "n_blocks_flagged", "scales",
                      "reasons", "max_longstring", "irv", "short_scale_only",
                      "threshold"))
})

test_that(".dv_careless_block names a respondent without an id by the row number (#758)", {
  skip_if_not_installed("careless")
  set.seed(1)
  block <- as.data.frame(matrix(sample(1:5, 40 * 8, replace = TRUE), nrow = 40))
  # rows 5, 6 and 9 straightline with the same answers; 5 and 6 have no id,
  # 9 an empty one
  block[c(5, 6, 9), ] <- 3
  ids <- as.character(1:40)
  ids[c(5, 6)] <- NA
  ids[9] <- ""
  obs <- .dv_careless_block(block, ids, "1-5", "q")
  expect_setequal(obs$respondent, c("row 5", "row 6", "row 9"))

  # and they stay three respondents
  obs$source_file <- "survey.csv"
  by_resp <- .dv_careless_by_respondent(obs)
  expect_setequal(by_resp$respondent, c("row 5", "row 6", "row 9"))
})

test_that(".longstring gives careless::longstring's runs, also with missing answers", {
  skip_if_not_installed("careless")
  set.seed(3)
  for (k in c(1, 2, 5, 25)) {
    m <- as.data.frame(matrix(sample(c(1:3, NA), 500 * k, TRUE, prob = c(.4, .3, .2, .1)), ncol = k))
    expect_equal(.longstring(m), as.integer(careless::longstring(m)))
  }
  expect_equal(.longstring(data.frame(a = c(1, NA, NA), b = c(1, NA, 2), c = c(1, 2, 2))), c(3L, 1L, 2L))
  expect_equal(.longstring(data.frame(a = numeric(0), b = numeric(0))), integer(0))
})
