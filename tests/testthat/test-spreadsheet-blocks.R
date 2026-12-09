# A sheet too large to read whole is read and inspected in blocks of rows
# (R/spreadsheet_blocks.R): four .xlsx files of osf.io/8fr54, with sheets of
# 300 MB of XML, took data_check over 12 GB and stopped the SURF server's jobs
# and language model (9 December 2026). The tests make the blocks a few KB
# (option metacheck.xlsx_max_sheet_mb) and compare every read with readxl's
# or readODS's read of the whole sheet.

# Test sheets: types that change after row 1000 (readxl guesses from 1000
# rows), empty rows and columns, empty rows and columns above and left of the
# data, a blank header, a value far below and to the right.
block_test_sheets <- function() {
  set.seed(1)
  make <- function(n, k, lead_rows = 0, lead_cols = 0, gaps = TRUE) {
    d <- as.data.frame(lapply(seq_len(k), function(j) {
      switch(j %% 5 + 1,
        round(rnorm(n), 3),
        sample(c("a", "b", "c d", NA), n, TRUE),
        as.POSIXct("2020-01-01", tz = "UTC") + 86400 * sample(1:900, n, TRUE),
        sample(c(TRUE, FALSE, NA), n, TRUE),
        { v <- as.character(sample(1:50, n, TRUE)); if (n > 1100) v[1101:n] <- "late text"; v })
    }))
    names(d) <- c(paste0("v", seq_len(k - 1)), "")
    if (gaps) {
      d[sample(n, max(1, n %/% 50)), ] <- NA
      d[[min(3, k)]][seq_len(min(n, 1200))] <- NA
    }
    list(d = d, lead_rows = lead_rows, lead_cols = lead_cols)
  }
  list(plain = make(300, 6, gaps = FALSE),
       gaps = make(1500, 8, lead_rows = 2, lead_cols = 1),
       wide = make(40, 120, lead_rows = 1),
       late_types = make(2500, 5))
}

block_test_xlsx <- function(path, sheets = block_test_sheets()) {
  wb <- openxlsx::createWorkbook()
  for (nm in names(sheets)) {
    openxlsx::addWorksheet(wb, nm)
    s <- sheets[[nm]]
    openxlsx::writeData(wb, nm, s$d, startRow = 1 + s$lead_rows, startCol = 1 + s$lead_cols)
    openxlsx::writeData(wb, nm, "far", startRow = nrow(s$d) + s$lead_rows + 5,
                        startCol = ncol(s$d) + 3)
  }
  # a sheet whose column A holds each row's number, with rows 1, 2, 6 and 7
  # empty: readxl counts `skip` and `n_max` from the first row with a value
  openxlsx::addWorksheet(wb, "numbers")
  for (r in setdiff(1:14, c(1, 2, 6, 7)))
    openxlsx::writeData(wb, "numbers", r, startRow = r, startCol = 1, colNames = FALSE)
  openxlsx::saveWorkbook(wb, path)
  path
}

block_read_args <- c(
  list(list(), list(n_max = 5), list(n_max = 1050), list(skip = 3), list(skip = 3, n_max = 20),
       list(col_names = FALSE), list(col_names = FALSE, n_max = 10, col_types = "text"),
       list(skip = 1, col_names = FALSE), list(col_types = "text"),
       list(.name_repair = "unique_quiet"), list(skip = 100000)),
  unlist(lapply(c(TRUE, FALSE), function(cn) unlist(lapply(0:5, function(sk)
    lapply(c(1, 2, 4), function(n) list(col_names = cn, skip = sk, n_max = n))),
    recursive = FALSE)), recursive = FALSE))

expect_same_table <- function(whole, blocks, info) {
  expect_equal(as.data.frame(blocks), as.data.frame(whole), info = info)
}

test_that("an .xlsx sheet too large to read whole is read in blocks as readxl reads it whole", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  path <- block_test_xlsx(file.path(withr::local_tempdir(), "t.xlsx"))
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)   # 4 KB
  split <- attr(.xlsx_safe_path(path), "split")
  expect_gt(length(split$files), 20)
  expect_setequal(names(split$sheets), c("plain", "gaps", "wide", "late_types"))
  # the copies have the workbook's sheets
  expect_equal(readxl::excel_sheets(split$files[2]), readxl::excel_sheets(path))
  for (nm in c(names(split$sheets), "numbers")) for (a in block_read_args) {
    whole <- suppressWarnings(suppressMessages(do.call(readxl::read_excel, c(list(path, sheet = nm), a))))
    blocks <- suppressWarnings(suppressMessages(do.call(.read_excel_safe, c(list(path, sheet = nm), a))))
    expect_same_table(whole, blocks, paste(nm, deparse(a)))
  }
  # by number, and the first sheet by default
  expect_same_table(readxl::read_excel(path, sheet = 2), .read_excel_safe(path, sheet = 2), "2")
  expect_same_table(readxl::read_excel(path), .read_excel_safe(path), "first")

  # data_read_head gives the same table as from the whole sheet
  in_blocks <- data_read_head(path, n_rows = Inf, sheet = "late_types")
  withr::local_options(metacheck.xlsx_max_sheet_mb = 25)
  expect_null(attr(.xlsx_safe_path(path), "split"))
  expect_equal(data_read_head(path, n_rows = Inf, sheet = "late_types"), in_blocks)
  expect_equal(nrow(in_blocks), 2504)   # to the lone value 4 rows below the data
})

test_that("an .xlsx sheet whose rows and cells do not give their place is read in blocks as readxl reads it", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  d <- withr::local_tempdir()
  path <- file.path(d, "t.xlsx")
  set.seed(2)
  openxlsx::write.xlsx(data.frame(id = 1:400, x = round(rnorm(400), 2), g = sample(letters, 400, TRUE)), path)
  # the same file without r="..." on its rows and cells
  x <- file.path(d, "x")
  utils::unzip(path, exdir = x)
  f <- file.path(x, "xl", "worksheets", "sheet1.xml")
  xml <- paste(readLines(f, warn = FALSE), collapse = "")
  writeLines(gsub(' r="[A-Z]*[0-9]+"', "", xml), f)
  bare <- file.path(d, "bare.xlsx")
  zip::zipr(bare, list.files(x, full.names = TRUE))
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)
  expect_false(is.null(attr(.xlsx_safe_path(bare), "split")))
  for (a in block_read_args[1:11]) {
    expect_same_table(suppressWarnings(do.call(readxl::read_excel, c(list(bare), a))),
                      suppressWarnings(do.call(.read_excel_safe, c(list(bare), a))), deparse(a))
  }
})

test_that("a large .xlsx sheet with text cells without a value is read in blocks without crashing R", {
  # readxl crashes R on such a cell (PsyArXiv mqyu2_v3, see .xlsx_safe_path());
  # the cells lose their mark in every block
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  d <- withr::local_tempdir()
  path <- file.path(d, "t.xlsx")
  openxlsx::write.xlsx(data.frame(id = 1:400, v = rep(c("a", "b"), 200)), path)
  x <- file.path(d, "x")
  utils::unzip(path, exdir = x)
  f <- file.path(x, "xl", "worksheets", "sheet1.xml")
  xml <- paste(readLines(f, warn = FALSE), collapse = "")
  # cell C of every row: marked as a text with no value
  xml <- gsub("</row>", '<c r="C0" t="s"/></row>', xml, fixed = TRUE)
  writeLines(xml, f)
  bad <- file.path(d, "bad.xlsx")
  zip::zipr(bad, list.files(x, full.names = TRUE))
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)
  df <- .read_excel_safe(bad)
  expect_equal(dim(df), c(400L, 2L))
  expect_equal(df$id, 1:400)
})

test_that("an .xlsx whose large sheet cannot be split is not read whole", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  d <- withr::local_tempdir()
  path <- file.path(d, "t.xlsx")
  openxlsx::write.xlsx(data.frame(id = 1:400), path)
  x <- file.path(d, "x")
  utils::unzip(path, exdir = x)
  f <- file.path(x, "xl", "worksheets", "sheet1.xml")
  xml <- paste(readLines(f, warn = FALSE), collapse = "")
  writeLines(sub("</sheetData>", "", xml, fixed = TRUE), f)   # its rows do not end
  broken <- file.path(d, "broken.xlsx")
  zip::zipr(broken, list.files(x, full.names = TRUE))
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)
  expect_true(isTRUE(attr(.xlsx_safe_path(broken), "too_large")))
  expect_error(.read_excel_safe(broken), "too large")
  expect_null(suppressWarnings(data_read_head(broken)))
})

test_that("an .ods too large to read whole is read in blocks as readODS reads it whole", {
  skip_if_not_installed("readODS")
  skip_if_not_installed("zip")
  sheets <- block_test_sheets()
  path <- file.path(withr::local_tempdir(), "t.ods")
  readODS::write_ods(sheets$plain$d, path, sheet = "plain")
  for (nm in setdiff(names(sheets), "plain"))
    readODS::write_ods(sheets[[nm]]$d, path, sheet = nm, append = TRUE)
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)
  split <- .ods_split(path)
  expect_equal(names(split), names(sheets))
  expect_true(all(vapply(split, nrow, 1L) > 10))
  expect_equal(.ods_sheets_safe(path), readODS::list_ods_sheets(path))
  for (nm in names(sheets)) for (a in block_read_args) {
    if (!is.null(a$col_types)) a$col_types <- NA   # readODS's "all text"
    whole <- suppressWarnings(suppressMessages(do.call(readODS::read_ods, c(list(path, sheet = nm), a))))
    blocks <- suppressWarnings(suppressMessages(do.call(.read_ods_safe, c(list(path, sheet = nm), a))))
    expect_same_table(whole, blocks, paste(nm, deparse(a)))
  }
  expect_same_table(readODS::read_ods(path, sheet = 3), .read_ods_safe(path, sheet = 3), "3")
  in_blocks <- data_read_head(path, n_rows = Inf, sheet = "late_types")
  withr::local_options(metacheck.xlsx_max_sheet_mb = 25)
  expect_null(.ods_split(path))
  expect_equal(data_read_head(path, n_rows = Inf, sheet = "late_types"), in_blocks)
})

test_that("a .fods too large to read whole is read in blocks as readODS reads it whole", {
  skip_if_not_installed("readODS")
  path <- file.path(withr::local_tempdir(), "t.fods")
  set.seed(3)
  d <- data.frame(id = 1:600, x = round(rnorm(600), 2), g = sample(c("a", NA, "b"), 600, TRUE))
  readODS::write_fods(d, path)
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)
  expect_gt(nrow(.ods_split(path)[[1]]), 5)
  for (a in block_read_args[1:11]) {
    if (!is.null(a$col_types)) a$col_types <- NA
    expect_same_table(suppressWarnings(do.call(readODS::read_ods, c(list(path), a))),
                      suppressWarnings(do.call(.read_ods_safe, c(list(path), a))), deparse(a))
  }
})

test_that("a sheet is inspected in pieces: colour and merged cells at its end are found", {
  skip_if_not_installed("openxlsx")
  path <- file.path(withr::local_tempdir(), "t.xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "data")
  openxlsx::writeData(wb, "data", data.frame(id = c(1:500, NA, 502:1000),
                                             v = c(rep(1, 500), NA, rep(1, 499)), e = NA))
  # colour in the last rows only, and a merged range
  openxlsx::addStyle(wb, "data", openxlsx::createStyle(fgFill = "#FFFF00"), rows = 998:1001, cols = 2)
  openxlsx::mergeCells(wb, "data", cols = 1:2, rows = 1000:1001)
  openxlsx::saveWorkbook(wb, path)
  whole <- .dv_excel_inspect(path)
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)   # pieces of 1 KB
  pieces <- .dv_excel_inspect(path)
  expect_identical(pieces, whole)
  s <- pieces$sheets[[1]]
  expect_equal(s$color_cells, 4L)
  expect_equal(s$merges, "A1000:B1001")
  expect_equal(s$empty_rows, 1L)
  expect_equal(s$empty_cols, 1L)
})

test_that("an .ods too large to read whole is inspected in blocks as it is whole", {
  skip_if_not_installed("readODS")
  skip_if_not_installed("zip")
  sheets <- block_test_sheets()
  path <- file.path(withr::local_tempdir(), "t.ods")
  readODS::write_ods(sheets$gaps$d, path, sheet = "gaps")
  readODS::write_ods(sheets$wide$d, path, sheet = "wide", append = TRUE)
  whole <- .dv_ods_inspect(path)
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.004)
  expect_false(is.null(.ods_split(path)))
  blocks <- .dv_ods_inspect(path)
  expect_identical(blocks, whole)
  expect_equal(vapply(blocks$sheets, `[[`, "", "name"), c("gaps", "wide"))
  expect_gt(blocks$sheets[[1]]$empty_rows, 0L)
})

test_that("an .xls larger than metacheck.xls_max_mb is not read", {
  # an .xls is read whole: 3.6 GB for the format's largest sheet (343 MB)
  skip_if_not_installed("readxl")
  path <- file.path(withr::local_tempdir(), "d.xls")
  file.copy(readxl::readxl_example("datasets.xls"), path)
  expect_false(.xls_too_large(path))
  expect_s3_class(data_read_head(path), "data.frame")
  withr::local_options(metacheck.xls_max_mb = 0.001)   # 1 KB
  expect_true(.xls_too_large(path))
  expect_false(.xls_readable(path))
  expect_warning(df <- data_read_head(path), "metacheck.xls_max_mb")
  expect_null(df)
})

test_that("data_check reads a large .xlsx sheet whole, in blocks, and says which .xls was too large", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(5)
  openxlsx::write.xlsx(data.frame(participant_id = 1:3000, rt = round(rnorm(3000, 600, 80)),
                                  age = sample(18:60, 3000, TRUE)),
                       file.path(d, "data", "trials.xlsx"))
  file.copy(readxl::readxl_example("datasets.xls"), file.path(d, "data", "old.xls"))
  whole <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.02, metacheck.xls_max_mb = 0.001)
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  # every row of the sheet, as when it is read whole
  trials <- mo$table[grepl("trials", mo$table$source_file), ]
  expect_true(all(trials$n == 3000))
  cols <- setdiff(names(trials), "paper_id")
  expect_equal(trials[cols], whole$table[grepl("trials", whole$table$source_file), cols])
  expect_match(mo$xls_too_large, "old.xls")
  expect_length(whole$xls_too_large, 0)
  expect_true(any(grepl("old.xls", mo$report, fixed = TRUE) &
                    grepl("metacheck.xls_max_mb", mo$report, fixed = TRUE)))
})

test_that(".xlsx_rows_cells reads cells as xml2 does, also with formulas, inline texts and a prefix", {
  rows <- paste0(
    '<row r="1"><c r="A1" s="2" t="s"><v>0</v></c><c r="B1" s="3"/>',
    '<c r="C1" t="inlineStr"><is><t>x &lt;/c&gt; y</t></is></c><c r="D1"><f>A1*2</f><v>4</v></c>',
    '<c r="E1" t="str"><f>""</f><v></v></c><c r="F1" s="12"><f t="shared" si="0"/><v>1.5</v></c></row>',
    '<row r="2" spans="1:27"><c r="AA2"><v>7</v></c><c r="AB2" t="s"/></row>')
  main <- 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"'
  root <- paste0("<worksheet ", main, ">")
  got <- .xlsx_rows_cells(rows, root, "")
  expect_equal(got, .xlsx_rows_cells_xml(rows, root, ""))
  expect_equal(got$col, c(1, 2, 3, 4, 5, 6, 27, 28))
  expect_equal(got$value, c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_equal(got$s, c(2L, 3L, NA, NA, NA, 12L, NA, NA))
  # the elements with a prefix
  x_rows <- gsub("<(/?)(row|c|v|f|is|t)\\b", "<\\1x:\\2", rows)
  x_root <- '<x:worksheet xmlns:x="http://schemas.openxmlformats.org/spreadsheetml/2006/main">'
  expect_equal(.xlsx_rows_cells(x_rows, x_root, "x:"), got)
  # cells without their reference: by their place in the row
  bare <- gsub(' r="[A-Z]+[0-9]+"', "", rows)
  expect_equal(.xlsx_rows_cells(bare, root, "")$col, c(1:6, 1:2))
})
