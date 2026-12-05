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
