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

test_that("an .xlsx sheet of more than 99,999 rows, with accented letters in its XML and rows without their number, is read in blocks as readxl reads it", {
  # readxl's ranges in A1 notation take no row number of more than 5 digits,
  # and the rows' tags were numbered by character, which took more than 25
  # minutes for a sheet of 97 MB with accented letters (p6buw_v2)
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  d <- withr::local_tempdir()
  path <- file.path(d, "t.xlsx")
  n <- 100500
  openxlsx::write.xlsx(data.frame(id = seq_len(n), word = rep(c("a", "b", "c"), length.out = n)), path)
  # the words as texts in the sheet itself, with accented letters, and the
  # rows without r="..."
  x <- file.path(d, "x")
  utils::unzip(path, exdir = x)
  f <- file.path(x, "xl", "worksheets", "sheet1.xml")
  xml <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "")
  xml <- gsub(' t="s"><v>([0-9]+)</v>', ' t="inlineStr"><is><t>caf\u00e9 na\u00efve \\1</t></is>', xml)
  xml <- gsub('<row r="[0-9]+"', "<row", xml)
  writeLines(enc2utf8(xml), f, useBytes = TRUE)
  accented <- file.path(d, "accented.xlsx")
  zip::zipr(accented, list.files(x, full.names = TRUE))
  withr::local_options(metacheck.xlsx_max_sheet_mb = 1)
  split <- attr(.xlsx_safe_path(accented), "split")
  expect_gt(length(split$files), 2)
  whole <- readxl::read_excel(accented)
  blocks <- .read_excel_safe(accented)
  expect_equal(nrow(blocks), n)
  expect_same_table(whole, blocks, "accented")
  # the texts (also of the header) keep their accented letters
  expect_true(all(grepl("^caf\u00e9 na\u00efve [0-9]+$", c(names(blocks)[2], blocks[[2]]))))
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

test_that("data_check reads a large .xlsx sheet whole, in blocks", {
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
  whole <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.02)
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  # every row of the sheet, as when it is read whole
  trials <- mo$table[grepl("trials", mo$table$source_file), ]
  expect_true(all(trials$n == 3000))
  cols <- setdiff(names(trials), "paper_id")
  expect_equal(trials[cols], whole$table[grepl("trials", whole$table$source_file), cols])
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

test_that(".run_memory_guarded returns the value, passes on errors and stops before memory runs out", {
  skip_if_not_installed("callr")
  skip_if_not_installed("ps")
  expect_equal(.run_memory_guarded(function(x) x * 2, list(x = 21)), 42)
  expect_error(.run_memory_guarded(function() stop("no such sheet")), "no such sheet")
  # a process that dies (as readxl's xls library can crash R) gives an error
  expect_error(.run_memory_guarded(function() tools::pskill(Sys.getpid())))
  # a reserve larger than the computer's memory: stopped at the first check
  # (min_use = 0: also while the process uses less than 1 GB)
  t0 <- Sys.time()
  err <- tryCatch(.run_memory_guarded(function() { Sys.sleep(30); 1 }, what = "big.xls",
                                      reserve = Inf, min_use = 0),
                  metacheck_out_of_memory = function(e) e)
  expect_s3_class(err, "metacheck_out_of_memory")
  expect_match(conditionMessage(err), "Reading big.xls was stopped before the computer ran out of memory")
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 20)
  # a process that uses less than 1 GB is not stopped, however little is
  # free: other programs took the memory, and stopping it frees too little
  expect_equal(.run_memory_guarded(function() { Sys.sleep(1); 7 }, reserve = Inf), 7)
  withr::local_options(metacheck.memory_guard_min_gb = 0.5)
  expect_equal(.memory_guard_min_use(), 0.5 * 1024^3)
  withr::local_options(metacheck.memory_guard_min_gb = NULL)
  expect_equal(.memory_guard_min_use(), 1024^3)
  withr::local_options(metacheck.memory_reserve_gb = 3)
  expect_equal(.memory_reserve_bytes(), 3 * 1024^3)
  withr::local_options(metacheck.memory_reserve_gb = NULL)
  lim <- .memory_limit()
  expect_true(lim[["avail"]] > 0 && lim[["avail"]] <= lim[["total"]])
  expect_equal(.memory_reserve_bytes(),
               min(max(0.1 * lim[["total"]], 2 * 1024^3), 0.25 * lim[["total"]]))
})

test_that("a separate R process looks first in the library metacheck was loaded from", {
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "metacheck", "Meta"), recursive = TRUE)
  file.create(file.path(lib, "metacheck", "Meta", "package.rds"))
  got <- .metacheck_libpaths(file.path(lib, "metacheck"))
  expect_equal(got[1], normalizePath(lib, winslash = "/"))
  expect_true(all(.libPaths() %in% got))
  # loaded from source (no Meta/package.rds), or not found: .libPaths() alone
  expect_equal(.metacheck_libpaths(withr::local_tempdir()), .libPaths())
  expect_equal(.metacheck_libpaths(""), .libPaths())
})

test_that(".memory_limit reads a cgroup's limit (v2 and v1)", {
  d <- withr::local_tempdir()
  writeLines("max", file.path(d, "memory.max"))
  expect_equal(.cgroup_read(d, c("memory.max", "memory.limit_in_bytes")), Inf)
  writeLines("3221225472", file.path(d, "memory.max"))
  expect_equal(.cgroup_read(d, c("memory.max", "memory.limit_in_bytes")), 3 * 1024^3)
  writeLines("4294967296", file.path(d, "memory.limit_in_bytes"))
  expect_equal(.cgroup_read(d, c("memory.current", "memory.limit_in_bytes")), 4 * 1024^3)
  expect_true(is.na(.cgroup_read(d, "memory.none")))
  # a 3 GB limit with 2.5 GB used, of which 0.5 GB inactive file pages: 1 GB free
  writeLines(as.character(2.5 * 1024^3), file.path(d, "memory.current"))
  writeLines(c("anon 1", paste("inactive_file", 0.5 * 1024^3)), file.path(d, "memory.stat"))
  local_mocked_bindings(.cgroup_dirs = function() d)
  lim <- .memory_limit()
  expect_equal(lim[["total"]], 3 * 1024^3)
  expect_equal(lim[["avail"]], 1 * 1024^3)
  expect_equal(.memory_reserve_bytes(), 0.75 * 1024^3)
})

test_that("a file whose reading is stopped for memory is named in data_check's report", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("callr")
  skip_if_not_installed("ps")
  xls <- readxl::readxl_example("datasets.xls")
  skip_if(!file.exists(xls))
  llm_use(FALSE)
  run <- function() {
    d <- withr::local_tempdir(.local_envir = parent.frame())
    dir.create(file.path(d, "data"))
    file.copy(xls, file.path(d, "data", "datasets.xls"))
    module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  }
  ok <- run()
  expect_equal(nrow(ok$memory_stopped), 0)
  expect_true(any(grepl("datasets", ok$table$source_file)))

  # every file read in a watched process, which leaves more than there is
  withr::local_options(metacheck.memory_guard_mb = 0, metacheck.memory_reserve_gb = 1e6,
                       metacheck.memory_guard_min_gb = 0)
  # data_read_head gives NULL with a warning of the class
  d <- withr::local_tempdir()
  file.copy(xls, file.path(d, "datasets.xls"))
  w <- NULL
  df <- withCallingHandlers(data_read_head(file.path(d, "datasets.xls")),
                            metacheck_out_of_memory = function(x) {
                              w <<- x
                              invokeRestart("muffleWarning")
                            })
  expect_null(df)
  expect_match(conditionMessage(w), "datasets.xls was stopped")

  mo <- run()
  expect_equal(nrow(mo$memory_stopped), 1)
  expect_match(mo$memory_stopped$source_file, "datasets.xls")
  expect_false(any(grepl("datasets", mo$table$source_file)))
  expect_true(any(grepl("could not be checked, because reading it was stopped before the computer ran out of memory",
                        mo$report, fixed = TRUE)))
  expect_true(any(grepl("datasets.xls: Reading datasets.xls was stopped", mo$report, fixed = TRUE)))
  expect_match(mo$structure$not_read_reason[mo$structure$file_name == "datasets.xls"], "too little free memory")
  expect_true(all(is.na(mo$structure$not_read_reason[mo$structure$file_name != "datasets.xls"])))
  # the RO-Crate says why the file has no variables
  d <- withr::local_tempdir()
  file.copy(xls, file.path(d, "datasets.xls"))
  graph <- jsonlite::fromJSON(repo_file_metadata(d, withr::local_tempdir(), quiet = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  entry <- Filter(function(e) identical(e[["@id"]], "datasets.xls"), graph)[[1]]
  expect_match(entry[["metacheck:notRead"]], "too little free memory")
})

test_that(".memory_guard_needed: files from option metacheck.memory_guard_mb, not in a watched process", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeBin(as.raw(rep(65, 2048)), f)
  expect_false(.memory_guard_needed(f))
  withr::local_options(metacheck.memory_guard_mb = 1 / 1024)   # 1 KB
  expect_true(.memory_guard_needed(f))
  withr::local_envvar(METACHECK_MEMORY_GUARDED = "1")
  expect_false(.memory_guard_needed(f))
})

test_that("data_check gives the same result when every file is read in a watched process", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("ps")
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("haven")
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(8)
  df <- data.frame(participant_id = 1:300, condition = sample(c("a", "b"), 300, TRUE),
                   rt = round(rnorm(300, 600, 80)), age = sample(18:60, 300, TRUE))
  write.csv(df, file.path(d, "data", "trials.csv"), row.names = FALSE)
  openxlsx::write.xlsx(list(main = df, extra = df[1:50, ]), file.path(d, "data", "trials2.xlsx"))
  haven::write_sav(df, file.path(d, "data", "trials3.sav"))
  saveRDS(df, file.path(d, "data", "trials4.rds"))
  ws <- new.env(); ws$scores <- df
  save(list = "scores", envir = ws, file = file.path(d, "data", "trials5.RData"))
  paper <- test_paper("x")
  direct <- module_run(paper, "data_check", local_path = d, local_only = TRUE)
  withr::local_options(metacheck.memory_guard_mb = 0)
  watched <- module_run(paper, "data_check", local_path = d, local_only = TRUE)
  expect_equal(nrow(watched$memory_stopped), 0)
  expect_equal(watched$table, direct$table)
  expect_equal(watched$previews, direct$previews)
  expect_equal(watched$report, direct$report)
})

test_that("a large sheet is inspected while it is split, as .xlsx_inspect_sheet finds it", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "data")
  set.seed(4)
  x <- data.frame(id = 1:3000, score = round(rnorm(3000), 3), label = sample(letters, 3000, TRUE))
  x$score[c(10, 11)] <- NA
  openxlsx::writeData(wb, "data", x)
  openxlsx::addStyle(wb, "data", openxlsx::createStyle(fgFill = "#FFFF00"), rows = 2990:3001, cols = 2)
  openxlsx::mergeCells(wb, "data", cols = 5:6, rows = 2995)
  openxlsx::writeData(wb, "data", "note", startCol = 5, startRow = 2995)
  f <- file.path(withr::local_tempdir(), "colours.xlsx")
  openxlsx::saveWorkbook(wb, f)
  whole <- .dv_excel_inspect(f)
  expect_null(.file_facts_get(f, "data"))
  withr::local_options(metacheck.xlsx_max_sheet_mb = 0.02)
  expect_false(is.null(attr(.xlsx_safe_path(f), "split")))
  expect_equal(.file_facts_get(f, "data"), whole$sheets[[1]])
  expect_equal(.dv_excel_inspect(f), whole)
  expect_gt(whole$sheets[[1]]$color_cells, 0)
  expect_length(whole$sheets[[1]]$merges, 1)
})

test_that("data_validate uses the first rows of a sheet that data_check read", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  f <- file.path(withr::local_tempdir(), "banner.xlsx")
  df <- data.frame(id = 1:30, score = round(rnorm(30), 2), group = rep(c("a", "b"), 15))
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "s")
  openxlsx::writeData(wb, "s", "Study 1 results", startRow = 1)
  openxlsx::writeData(wb, "s", df, startRow = 3)
  openxlsx::saveWorkbook(wb, f)
  fresh <- .dv_spreadsheet_offset_header(f)
  expect_null(.file_scan_get(f, 1L))
  data_read_head(f, n_rows = Inf)
  expect_false(is.null(.file_scan_get(f, 1L)))
  expect_equal(.dv_spreadsheet_offset_header(f), fresh)
})
