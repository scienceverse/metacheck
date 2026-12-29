# Tests for data_read_head() — the file-reading layer shared by data_check and
# the data modules — and its encoding/robustness handling. All offline.

test_that("data_read_head reads delimited text and detects the delimiter", {
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1:3, b = c("x", "y", "z")), csv,
                   row.names = FALSE)
  df <- data_read_head(csv, n_rows = Inf)
  expect_s3_class(df, "data.frame")
  expect_equal(names(df), c("a", "b"))
  expect_equal(nrow(df), 3)

  # tab-separated, header present
  tsv <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("id\tval", "1\t10", "2\t20"), tsv)
  dft <- data_read_head(tsv, n_rows = Inf)
  expect_equal(names(dft), c("id", "val"))
  expect_equal(nrow(dft), 2)
})

test_that("a long text on one line is not read as a table (#908)", {
  text <- strrep("once upon a time there was a caf\u00e9 in the old town ", 3000)
  write_file <- function(content, ext = ".txt") {
    f <- withr::local_tempfile(fileext = ext, .local_envir = parent.frame())
    writeBin(charToRaw(enc2utf8(content)), f)
    f
  }
  book <- write_file(text)
  expect_true(.is_one_line_text(book))
  expect_null(data_read_head(book))
  expect_null(.data_read_file(book)$tables[[1]])
  expect_true(is.na(txt_classify_content(book)))
  expect_false(.bh_is_trial_level_file(book))
  expect_equal(.task_file_columns(book), character(0))

  # a line break or a separator near the start: read as before
  expect_false(.is_one_line_text(write_file(paste0("text\n", text))))
  wide <- write_file(paste0(paste0("column_", 1:12000, collapse = ","), "\n",
                            paste(1:12000, collapse = ","), "\n"), ".csv")
  expect_gt(file.size(wide), 100000)
  expect_false(.is_one_line_text(wide))
  expect_equal(ncol(data_read_head(wide)), 12000)

  # a small file, another format and a missing file
  expect_false(.is_one_line_text(write_file("one line of text")))
  expect_false(.is_one_line_text(write_file(text, ".md")))
  expect_false(.is_one_line_text("no_such_file.txt"))
  expect_false(.is_one_line_text(NA_character_))
})

test_that("data_read_head finds the delimiter when column names hold commas", {
  # the comma was chosen because it occurs most often in the first line, so
  # the file was read as one column and none of its columns was checked
  semi <- withr::local_tempfile(fileext = ".csv")
  writeLines(c('"Age, years";"Score, raw, total";id', "23;5;1", "24;6;2"), semi)
  expect_equal(.sniff_delimiter(semi), ";")
  expect_equal(names(data_read_head(semi, n_rows = Inf)),
               c("Age, years", "Score, raw, total", "id"))

  tab <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("id\tnote, long, with, commas\tcond", "1\tx\ta", "2\ty\tb"), tab)
  expect_equal(.sniff_delimiter(tab), "\t")

  # a comma-separated file with semicolons inside a quoted value stays a csv
  txt <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("id,comment", '1,"well; it was fine; really"', "2,ok"), txt)
  expect_equal(.sniff_delimiter(txt), ",")
  # semicolons with decimal commas
  dec <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("id;rt;acc", "1;501,5;0,81", "2;503,0;0,82"), dec)
  expect_equal(.sniff_delimiter(dec), ";")
})

test_that(".count_fields counts a delimiter only outside double quotes", {
  expect_equal(.count_fields("", ","), 0L)
  expect_equal(.count_fields("a", ","), 1L)
  expect_equal(.count_fields('"a,b",c', ","), 2L)
  expect_equal(.count_fields('"a""b,c",d,,', ","), 4L)
  expect_equal(.count_fields("caf\u00e9;\"x;y\";z", ";"), 3L)
})

test_that("data_read_head keeps a header with more fields than the rows (#805)", {
  # PsychoPy writes a header with every column of the experiment, and rows
  # that end before the last columns; fread skipped the header and took the
  # first row for the column names
  skip_if_not_installed("data.table")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("trial,rt,resp,key,extra1,extra2",
               "1,0.512,left,x",
               "2,0.634,right,y",
               "3,0.498,left,x"), csv)
  df <- data_read_head(csv, n_rows = Inf)
  expect_equal(names(df), c("trial", "rt", "resp", "key", "extra1", "extra2"))
  expect_equal(nrow(df), 3)
  expect_equal(df$rt, c(0.512, 0.634, 0.498))
  expect_true(all(is.na(df$extra2)))
  expect_equal(names(data_read_head(csv, n_rows = 2)), names(df))
  expect_equal(.first_line_fields(csv, ","), 6L)

  # a title line above a table is still not taken for the header
  title <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Table 1", "id,score", "1,10", "2,12", "3,9"), title)
  expect_equal(names(data_read_head(title, n_rows = Inf)), c("id", "score"))
})

test_that("a table written with row names keeps its header (#631)", {
  # R's write.table() writes the row names as a first column without a name,
  # so the header has one field fewer than the rows; fread skipped the header
  # and took the first row for the column names
  skip_if_not_installed("data.table")
  d <- data.frame(site = c("a", "b", "c", "d"), rich = c(7L, 10L, 14L, 9L),
                  ph = c(7.09, 7.2, 7.25, 6.9))
  txt <- withr::local_tempfile(fileext = ".txt")
  utils::write.table(d, txt, sep = "\t")
  expect_equal(.row_names_header(txt, "\t"), 1L)
  df <- data_read_head(txt, n_rows = Inf)
  expect_equal(names(df), c("row_names", "site", "rich", "ph"))
  expect_equal(nrow(df), 4)
  expect_equal(df$rich, d$rich)
  expect_equal(df$ph, d$ph)
  expect_equal(as.character(df$row_names), as.character(1:4))
  expect_equal(names(data_read_head(txt, n_rows = 2)), names(df))
  expect_equal(nrow(data_read_head(txt, n_rows = 2)), 2)
  expect_equal(txt_classify_content(txt), "data")

  # with commas, without quotes, and below a comment line
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("# plots", "Achmil,Dacglo,Plalan", "LDF1,7.75,1.7,37.1",
               "LDF2,10.2,0,65.55", "LDF3,3.1,2.2,40"), csv)
  expect_equal(.row_names_header(csv, ","), 2L)
  df <- data_read_head(csv, n_rows = Inf)
  expect_equal(names(df), c("row_names", "Achmil", "Dacglo", "Plalan"))
  expect_equal(df$row_names, c("LDF1", "LDF2", "LDF3"))
  expect_equal(df$Dacglo, c(1.7, 0, 2.2))

  # not a table with row names: the same number of fields on every line, a
  # delimiter at the end of every row, a title line with one delimiter above
  # the real header, and a file of two rows
  same <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("id,score", "1,10", "2,12", "3,9"), same)
  expect_true(is.na(.row_names_header(same, ",")))
  ends <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("id,score", "1,10,", "2,12,", "3,9,"), ends)
  expect_true(is.na(.row_names_header(ends, ",")))
  title <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Table 1, results", "id,group,score", "1,a,10", "2,b,12"), title)
  expect_true(is.na(.row_names_header(title, ",")))
  short <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "x,1,2"), short)
  expect_true(is.na(.row_names_header(short, ",")))
})

test_that("txt_classify_content recognises a table whose rows end in empty cells (#631)", {
  # strsplit() drops the empty cells at the end of a row, so the rows had
  # different numbers of fields
  txt <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("id\tweight\tdate\tnote", "1\t132.0\t2018-06-28\t",
               "2\t142.9\t2018-06-29\tdead", "3\t120.1\t\t"), txt)
  expect_equal(txt_classify_content(txt), "data")
  # prose with the odd comma is still not data
  prose <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("This file describes the data, the code, and the licence.",
               "Contact the authors for questions.", "Thank you."), prose)
  expect_true(is.na(txt_classify_content(prose)))
  # lines that end in a delimiter are not a table of two columns: program
  # code, and a list with a comma after each value
  code <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("import java.io.*;", "import javax.imageio.*;", "int n = 3;", "run(n);"), code)
  expect_true(is.na(txt_classify_content(code)))
  lst <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("\"Bellbird\",", "\"Falcon\",", "\"Kaka\",", "\"Tui\","), lst)
  expect_true(is.na(txt_classify_content(lst)))
  # a table that ends only its header, or only its rows, with a delimiter
  # is recognised as before
  head_end <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("Selection\tView\tSpecies\t", "1\tSpectrogram 1\tWOTH",
               "2\tSpectrogram 1\tEATO", "3\tSpectrogram 1\tWOTH"), head_end)
  expect_equal(txt_classify_content(head_end), "data")
})

test_that("data_read_head honours n_rows", {
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1:100), csv, row.names = FALSE)
  expect_equal(nrow(data_read_head(csv, n_rows = 5)), 5)
  expect_equal(nrow(data_read_head(csv, n_rows = Inf)), 100)
})

test_that("data_read_head returns NULL for unsupported formats", {
  f <- withr::local_tempfile(fileext = ".xyz")
  writeLines("nothing", f)
  expect_null(data_read_head(f))
})

test_that("data_read_head recovers a data frame from an .RData workspace", {
  skip_if_not_installed("processx")
  f <- withr::local_tempfile(fileext = ".RData")
  study_data <- data.frame(id = 1:5, score = rnorm(5))
  a_model <- lm(score ~ id, study_data)   # a non-data object alongside the data
  save(study_data, a_model, file = f)

  df <- data_read_head(f, n_rows = Inf)
  expect_s3_class(df, "data.frame")
  expect_equal(names(df), c("id", "score"))
  expect_equal(nrow(df), 5)
})

test_that("an .RData workspace is read whatever the length of the functions that find its tables", {
  skip_if_not_installed("processx")
  # the text of these functions was part of the text sprintf() fills in, which
  # may have 8,192 bytes: under covr, which adds a line for each line of code,
  # no .RData file was read
  f <- withr::local_tempfile(fileext = ".RData")
  d <- data.frame(id = 1:5, score = 1:5 / 2)
  save(d, file = f)
  longer <- .r_object_table
  # "%" has a meaning in sprintf() and must stay as it is
  body(longer) <- call("{", strrep("50% of a long text ", 600), body(.r_object_table))
  local_mocked_bindings(.r_object_table = longer)
  expect_equal(.read_rdata_isolated(f), d)
})

test_that("data_read_head reads the largest table of an .RData workspace", {
  skip_if_not_installed("processx")
  # the tables of a workspace have no fixed order: of the data and a two-row
  # codebook, the codebook was read and the data were not checked
  f <- withr::local_tempfile(fileext = ".RData")
  d <- data.frame(id = 1:50, score = rnorm(50))
  codebook <- data.frame(variable = c("id", "score"), label = c("Person", "Score"))
  save(d, codebook, file = f)
  expect_equal(names(data_read_head(f, n_rows = Inf)), c("id", "score"))
  expect_equal(nrow(data_read_head(f, n_rows = 5)), 5)

  f2 <- withr::local_tempfile(fileext = ".RData")
  demographics <- data.frame(id = 1:10, age = 21:30)
  trials <- data.frame(id = rep(1:10, 20), rt = rnorm(200), correct = 1)
  summary_table <- data.frame(m = 1, sd = 2)
  save(demographics, trials, summary_table, file = f2)
  expect_equal(names(data_read_head(f2, n_rows = Inf)), c("id", "rt", "correct"))
})

test_that("data_read_head returns NULL for an .RData with no data frame", {
  skip_if_not_installed("processx")
  # A workspace of only non-data objects (a model, a vector) -> no reusable
  # tabular data -> NULL (data_check turns this into a sharing recommendation).
  f <- withr::local_tempfile(fileext = ".RData")
  a_model <- lm(mpg ~ cyl, mtcars)
  some_numbers <- 1:100
  save(a_model, some_numbers, file = f)

  expect_null(data_read_head(f, n_rows = Inf))
})

test_that("data_read_head sanitises invalid-UTF-8 column names when present", {
  # When a data frame comes back carrying a header with an invalid-UTF-8 byte
  # (a stray Latin-1 / BOM byte some readers tolerate), data_read_head must
  # coerce the names to valid UTF-8 so downstream grepl(..., perl = TRUE) name
  # checks do not crash with "invalid multibyte string". We drive the read via a
  # readable .rds so the name reaches the sanitisation step regardless of the
  # platform's CSV-reader tolerance for header bytes.
  bad <- paste0(rawToChar(as.raw(0xef)), "PeronalData_fullname")
  d <- data.frame(1:3, 4:6)
  names(d) <- c(bad, "ok")
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(d, rds)

  df <- data_read_head(rds, n_rows = Inf)
  expect_s3_class(df, "data.frame")
  expect_false(any(is.na(iconv(names(df), "UTF-8", "UTF-8"))))
  expect_no_error(grepl("id", names(df), perl = TRUE))
})

test_that("data_col_type survives an invalid-UTF-8 column name", {
  # The specific downstream call that used to crash in the sweep.
  bad <- paste0(rawToChar(as.raw(0xef)), "PeronalData_fullname")
  expect_no_error(res <- data_col_type(bad, 1:10))
  expect_type(res, "list")
})

test_that("data_read_head repairs invalid-UTF-8 values, not just names", {
  # A Latin-1 byte inside a value of a nominally-UTF-8 CSV (here 0xEA, "ê",
  # from a mis-encoded apostrophe — the openmind.opmia00203 case) survives
  # fread's encoding = "UTF-8" as an invalid-UTF-8 string, and the first base
  # regex call in data_check then dies with "input string N is invalid UTF-8".
  # data_read_head must return values that are all valid UTF-8, with the
  # invalid bytes reinterpreted as Latin-1 rather than dropped.
  csv <- withr::local_tempfile(fileext = ".csv")
  con <- file(csv, open = "wb")
  writeLines(c("id,sentence", "1,ok", "2,ok"), con, useBytes = TRUE)
  writeBin(charToRaw("3,She\xead like\n"), con)
  close(con)

  df <- data_read_head(csv, n_rows = Inf)
  expect_s3_class(df, "data.frame")
  expect_true(all(validUTF8(df$sentence)))
  expect_no_error(grepl("a", df$sentence))
  # The Latin-1 byte is preserved as its UTF-8 equivalent (0xEA -> U+00EA),
  # not stripped.
  expect_identical(df$sentence[3], "She\u00ead like")
  # The repair is recorded per column, so data_check can carry it into its
  # table and data_validate can raise the "Mixed encoding" warning.
  expect_identical(attr(df, "utf8_repaired"), c(sentence = 1L))
})

test_that("data_read_head reads a CSV with Latin-1 bytes in its first lines", {
  # The collabra.102 corpus case: a Latin-1 byte in the header or the FIRST
  # data row (unlike the row-3 byte above) hits the pre-read sniffers —
  # .sniff_delimiter / .detect_header / .is_single_field_blob run trimws /
  # strsplit on raw readLines() output — which used to error with "input
  # string 1 is invalid UTF-8", so the whole file was skipped before fread's
  # tolerant read and the post-read repair ever ran.
  csv <- withr::local_tempfile(fileext = ".csv")
  con <- file(csv, open = "wb")
  writeBin(charToRaw("id,caf\xe9\n1,caf\xe9 study\n2,plain\n"), con)
  close(con)

  expect_no_warning(df <- data_read_head(csv, n_rows = Inf))
  expect_s3_class(df, "data.frame")
  expect_identical(nrow(df), 2L)
  # Header and values come back as valid UTF-8 with the byte reinterpreted as
  # Latin-1 (0xE9 -> U+00E9), not dropped.
  expect_identical(names(df)[2], "caf\u00e9")
  expect_identical(df[[2]][1], "caf\u00e9 study")
  expect_true(all(validUTF8(df[[2]])))
})

# ── Qualtrics multi-row header handling ───────────────────────────────────────

# Write a minimal Qualtrics "use choice text" export: machine-name header, a
# question-text row, an ImportId JSON row, then `n` data rows.
.write_qualtrics <- function(path, n = 6, status = NULL, finished = NULL,
                             durations = NULL) {
  q <- function(...) paste0('"', c(...), '"', collapse = ",")
  hdr  <- q("StartDate", "EndDate", "Status", "IPAddress", "Progress",
            "Duration (in seconds)", "Finished", "RecordedDate", "ResponseId")
  qtxt <- q("Start Date", "End Date", "Response Type", "IP Address", "Progress",
            "Duration (in seconds)", "Finished", "Recorded Date", "Response ID")
  imp  <- q('{"ImportId":"startDate"}', '{"ImportId":"endDate"}',
            '{"ImportId":"status"}', '{"ImportId":"ipAddress"}',
            '{"ImportId":"progress"}', '{"ImportId":"duration"}',
            '{"ImportId":"finished"}', '{"ImportId":"recordedDate"}',
            '{"ImportId":"_recordId"}')
  status    <- status    %||% rep(0, n)
  finished  <- finished  %||% rep(1, n)
  durations <- durations %||% rep(300, n)
  rows <- vapply(seq_len(n), function(i) q(
    sprintf("2021-05-%02d 10:00:00", i), sprintf("2021-05-%02d 10:05:00", i),
    status[i], sprintf("192.168.0.%d", i), 100, durations[i], finished[i],
    sprintf("2021-05-%02d 10:05:00", i),
    sprintf("R_%s", paste(sample(c(letters, 0:9), 8, TRUE), collapse = ""))),
    character(1))
  writeLines(c(hdr, qtxt, imp, rows), path)
}

test_that("data_read_head strips Qualtrics header rows and re-types columns", {
  csv <- withr::local_tempfile(fileext = ".csv")
  .write_qualtrics(csv, n = 6)
  df <- data_read_head(csv, n_rows = Inf)
  # The question-text and ImportId rows are gone: 6 data rows remain.
  expect_equal(nrow(df), 6)
  # Numeric metadata columns are numeric again (the junk rows had forced text).
  expect_true(is.numeric(df[["Duration (in seconds)"]]))
  expect_true(is.numeric(df[["Progress"]]))
  expect_equal(df[["Duration (in seconds)"]], rep(300, 6))
})

test_that("data_read_head leaves a non-Qualtrics CSV untouched", {
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(id = 1:5, StartDate = Sys.Date() + 0:4,
                              score = rnorm(5)), csv, row.names = FALSE)
  df <- data_read_head(csv, n_rows = Inf)
  expect_equal(nrow(df), 5)          # a lone StartDate is not a Qualtrics export
})

test_that("data_read_head skips a single-big-field (blob) file quickly", {
  # A .csv that is really one giant value under a single header (JSON, XML, ...)
  # is not tabular. It must be skipped (NULL) — and cheaply, not via a slow read.
  blob <- withr::local_tempfile(fileext = ".csv")
  json <- paste0("\"{", paste(sprintf("\"\"k%d\"\":%d", 1:5000, 1:5000),
                              collapse = ","), "}\"")
  writeLines(c("studyRunData", json), blob)
  t <- system.time(df <- data_read_head(blob, n_rows = Inf))
  expect_null(df)
  expect_lt(t[["elapsed"]], 2)       # cheap bail, not the multi-second read

  # A genuine one-column CSV with short rows must NOT be caught.
  ok <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("score", as.character(round(rnorm(20), 3))), ok)
  expect_equal(nrow(data_read_head(ok, n_rows = Inf)), 20)
})

test_that("data_read_head reads a table with large quoted cells fast", {
  # A real table whose cells hold big quoted values full of commas (e.g. numpy
  # array dumps) is genuinely tabular but murders base read.delim's quote scanner
  # (minutes). fread handles it in a moment; verify it reads correctly and fast.
  skip_if_not_installed("data.table")
  f <- withr::local_tempfile(fileext = ".csv")
  # column 3 is a large quoted field containing thousands of commas.
  blob_cell <- paste0("\"[", paste(rep("1.0", 5000), collapse = ","), "]\"")
  cells <- vapply(1:5, function(i)
    sprintf("%d,r%d,%s", i, i, blob_cell), character(1))
  writeLines(c("id,label,arr", cells), f)
  t <- system.time(df <- data_read_head(f, n_rows = Inf))
  expect_false(is.null(df))
  expect_equal(nrow(df), 5)
  expect_equal(names(df), c("id", "label", "arr"))
  expect_lt(t[["elapsed"]], 5)   # seconds, not minutes
})

test_that("data_read_head reads .ods like .xlsx", {
  skip_if_not_installed("readODS")
  p <- file.path(tempdir(), paste0("rh_", as.integer(runif(1, 1, 1e6)), ".ods"))
  readODS::write_ods(data.frame(id = 1:4, grp = c("a", "b", "a", "b")), p)

  df <- data_read_head(p, n_rows = 3)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 3)
  expect_equal(names(df), c("id", "grp"))
})

test_that(".ods is treated as tabular data", {
  expect_equal(data_format("ods"), "tabular")
  expect_equal(data_format("fods"), "tabular")
})

test_that("data_read_head reads a column whose values need an R package that is not installed (Lakens/tue_datamanager_check#4, item 8a)", {
  # lubridate's periods and durations are values of a formal (S4) class: R
  # loads the file without lubridate, but head() and every later step stop
  # with "unable to load required package". A made-up package stands in for
  # lubridate; the data frame is put together by hand, since even `$<-`
  # needs the class.
  span <- asS4(structure(c(60, 120, 180),
                         class = structure("Span", package = "notinstalledpkg")))
  d <- structure(list(id = 1:3, span = span), class = "data.frame", row.names = 1:3)
  rds <- withr::local_tempfile(fileext = ".rds")
  rda <- withr::local_tempfile(fileext = ".rda")
  saveRDS(d, rds)
  save(d, file = rda)
  for (f in c(rds, rda)) {
    expect_no_warning(df <- data_read_head(f, n_rows = Inf))
    expect_equal(df$span, c(60, 120, 180))
    expect_equal(df$id, 1:3)
    expect_identical(attr(df, "s4_converted"),
                     c(span = "Span, from the R package notinstalledpkg"))
  }
  # the first rows only
  expect_identical(attr(data_read_head(rds, n_rows = 2), "s4_converted"),
                   c(span = "Span, from the R package notinstalledpkg"))
})

test_that("data_read_head gives a table from an .rds or .RData file as a plain data frame", {
  # PsyArXiv runs: loo's model comparison (a column marked "matrix" that is a
  # row of numbers) made unique() stop (nm3wd_v1); a data.table date stored as
  # decimal numbers in a tibble made head() stop (v2x3b_v4); a marginaleffects
  # table carrying its brms model needed rstan in the report (c3skb_v4)
  skip_if_not_installed("tibble")
  d <- data.frame(id = 1:2)
  d$elpd_diff <- structure(c(0, -1.1), class = c("compare.loo", "matrix", "array"))
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(d, rds)
  df <- data_read_head(rds, n_rows = Inf)
  expect_identical(df$elpd_diff, c(0, -1.1))
  expect_identical(.text_counts(df$elpd_diff)$values, c("0", "-1.1"))

  # built without tibble(), which (with vctrs >= 0.7) refuses an IDate stored
  # as decimal numbers; such a column is what the files in the runs hold
  d <- data.frame(id = 1:3)
  d$day <- structure(c(19000, 19001, 19002), class = c("IDate", "Date"))
  class(d) <- c("tbl_df", "tbl", "data.frame")
  saveRDS(d, rds)
  df <- data_read_head(rds, n_rows = Inf)
  expect_identical(class(df), "data.frame")
  expect_identical(class(df$day), "Date")
  expect_equal(as.numeric(df$day), c(19000, 19001, 19002))
  expect_equal(nrow(utils::head(df, 100)), 3)

  model <- asS4(structure(1, class = structure("Fit", package = "notinstalledpkg")))
  d <- structure(list(x = 1:3, y = c(.1, .2, .3)), class = c("predictions", "data.frame"),
                 row.names = 1:3, model = model)
  rda <- withr::local_tempfile(fileext = ".RData")
  saveRDS(d, rds)
  save(d, file = rda)
  for (f in c(rds, rda)) {
    df <- data_read_head(f, n_rows = Inf)
    expect_identical(class(df), "data.frame")
    expect_null(attr(df, "model"))
    expect_identical(df$y, c(.1, .2, .3))
    expect_no_error(deparse(df))
  }

  # factors, dates and times of another class become R's own; a column of
  # any other class its plain values, with its label
  d <- data.frame(id = 1:2)
  d$f <- structure(1:2, levels = c("a", "b"), class = c("myfactor", "factor"))
  d$t <- structure(c(0, 3600), class = c("mytime", "POSIXct", "POSIXt"), tzone = "UTC")
  d$u <- structure(c(5, 6), class = "units", label = "Length")
  saveRDS(d, rds)
  df <- data_read_head(rds, n_rows = Inf)
  expect_identical(df$f, factor(c("a", "b")))
  expect_identical(class(df$t), c("POSIXct", "POSIXt"))
  expect_identical(attr(df$t, "tzone"), "UTC")
  expect_null(oldClass(df$u))
  expect_identical(attr(df$u, "label"), "Length")
})

test_that(".utf8_repair_df repairs variable and value labels in another encoding", {
  # an older Stata or SPSS file stores labels in its own encoding; the label
  # extractor stopped on them ("input string 1 is invalid UTF-8")
  latin1 <- function(...) rawToChar(c(...))
  df <- data.frame(q = c(1, 2))
  attr(df$q, "label") <- latin1(charToRaw("Gem"), as.raw(0xfc), charToRaw("se"))
  attr(df$q, "labels") <- stats::setNames(c(1, 2), c(latin1(charToRaw("gr"), as.raw(0xfc), charToRaw("n")), "rot"))
  class(df$q) <- c("haven_labelled", "vctrs_vctr", "double")
  r <- .utf8_repair_df(df)
  expect_identical(attr(r$q, "label"), "Gem\u00fcse")
  expect_identical(names(attr(r$q, "labels")), c("gr\u00fcn", "rot"))
  expect_identical(unname(attr(r$q, "labels")), c(1, 2))
  expect_error(.extract_haven_labels(df, "x.dta"))
  expect_no_error(.extract_haven_labels(r, "x.dta"))
  # a value-label code that is text
  df2 <- data.frame(s = c("a", "b"))
  attr(df2$s, "labels") <- stats::setNames(c("a", latin1(as.raw(0xfc), charToRaw("b"))), c("A", "B"))
  expect_identical(unname(attr(.utf8_repair_df(df2)$s, "labels")), c("a", "\u00fcb"))
})

test_that("data_read_head keeps SPSS's codes for missing values of a column in an .rds tibble", {
  skip_if_not_installed("haven")
  skip_if_not_installed("tibble")
  d <- tibble::tibble(q = haven::labelled_spss(c(1, 2, 99), labels = c(yes = 1, no = 2, missing = 99),
                                               na_values = 99, label = "Question"))
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(d, rds)
  df <- data_read_head(rds, n_rows = 2)
  expect_s3_class(df$q, "haven_labelled_spss")
  expect_identical(attr(df$q, "na_values"), 99)
  expect_identical(attr(df$q, "label"), "Question")
  expect_length(attr(df$q, "labels"), 3)
})

test_that("an .xlsx with text cells without a value is read from a repaired copy (PsyArXiv mqyu2_v3)", {
  # readxl crashes R on a cell marked as an entry of the table of texts that
  # holds no value (only a formula, or nothing), as LIONESS writes them
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("zip")
  tmp <- withr::local_tempdir()
  x <- file.path(tmp, "ok.xlsx")
  openxlsx::write.xlsx(data.frame(a = 1:3, b = c("p", "q", "r")), x)
  expect_identical(.xlsx_safe_path(x), x)

  dir <- file.path(tmp, "unz")
  utils::unzip(x, exdir = dir)
  sh <- file.path(dir, "xl/worksheets/sheet1.xml")
  s <- readChar(sh, file.size(sh), useBytes = TRUE)
  s <- sub('(<c r="B3"[^>]*t="s"[^>]*>)<v>[0-9]+</v>(</c>)', "\\1<f>A3</f>\\2", s, perl = TRUE)
  s <- sub('(<c r="B4"[^>]*t="s"[^>]*)><v>[0-9]+</v></c>', "\\1/>", s, perl = TRUE)
  expect_match(s, '<c r="B3"[^>]*t="s"[^>]*><f>A3</f></c>', perl = TRUE)
  expect_match(s, '<c r="B4"[^>]*t="s"[^>]*/>', perl = TRUE)
  writeChar(s, sh, eos = NULL, useBytes = TRUE)
  bad <- file.path(tmp, "bad.xlsx")
  zip::zipr(bad, list.files(dir, full.names = TRUE, all.files = TRUE, no.. = TRUE))

  fixed <- .xlsx_safe_path(bad)
  expect_false(identical(fixed, bad))
  expect_identical(.xlsx_safe_path(bad), fixed)
  df <- data_read_head(bad, n_rows = Inf)
  expect_equal(df$a, c(1, 2, 3))
  expect_identical(df$b, c("p", NA, NA))
})

test_that("data_read_head reads an .rds file made with save() (Lakens/tue_datamanager_check#5, item 3)", {
  d <- data.frame(x = 1:3, y = c("p", "q", "r"))
  ws <- withr::local_tempfile(fileext = ".rds")
  save(d, file = ws)
  expect_true(.rds_is_workspace(ws))
  expect_no_warning(df <- data_read_head(ws, n_rows = Inf))
  expect_equal(df$x, 1:3)
  # a real .rds file is not taken for one
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(d, rds)
  expect_false(.rds_is_workspace(rds))
  saveRDS(d, rds, compress = FALSE)
  expect_false(.rds_is_workspace(rds))
})

test_that("data_read_head reads an SPSS file with Windows (CP1252) text (#523, item 6)", {
  skip_if_not_installed("haven")
  sav <- withr::local_tempfile(fileext = ".sav")
  df <- data.frame(x = c("café", "abc"))
  attr(df$x, "label") <- "Café label"
  haven::write_sav(df, sav)
  # every UTF-8 "é" (C3 A9) becomes CP1252's "é" and a space (E9 20),
  # bytes that are not valid UTF-8, as in a file made on Windows
  b <- readBin(sav, "raw", file.size(sav))
  i <- which(b[-length(b)] == as.raw(0xc3) & b[-1] == as.raw(0xa9))
  b[i] <- as.raw(0xe9)
  b[i + 1] <- as.raw(0x20)
  writeBin(b, sav)
  expect_error(haven::read_sav(sav), "requested encoding")

  out <- data_read_head(sav, n_rows = Inf)
  expect_equal(nrow(out), 2)
  expect_equal(trimws(out$x[1]), "café")
  expect_equal(trimws(attr(.read_sav_any(sav, n_max = 0L)$x, "label")), "Café  label")
  # any other error is not hidden
  expect_error(.read_sav_any(bad_arg))
})

test_that("an .rds with a labelled text column is read and counted before haven is loaded", {
  # readRDS() does not load haven, and without it as.character() on a
  # labelled text column stopped data_check ("Can't convert `x`
  # <haven_labelled> to <character>", PsyArXiv preprint jev3u_v1). This
  # session has loaded haven already, so the check runs in a new one.
  skip_on_cran()
  # The coverage run tests a changed copy of the package, which the new
  # session cannot load (it stopped with status 1); R CMD check and the full
  # tests run it
  skip_on_covr()
  skip_if_not_installed("processx")
  skip_if_not_installed("haven")
  wd <- withr::local_tempdir()
  rds <- file.path(wd, "pisa.rds")
  saveRDS(data.frame(id = 1:3, cnt = haven::labelled(c("826", "826", "250"),
                                                     c(UK = "826", France = "250"))), rds)
  # the package as tested: from its source folder (devtools::test()), or the
  # installed one (R CMD check)
  root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  load <- if (file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "R")))
    sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE, helpers = FALSE))", deparse(root))
  else "suppressMessages(library(metacheck))"
  prog <- file.path(wd, "p.R")
  writeLines(c(load,
               'cat("haven loaded:", "haven" %in% loadedNamespaces(), "\n")',
               sprintf('df <- metacheck:::data_read_head(%s, n_rows = Inf)', deparse(gsub("\\\\", "/", rds))),
               'cat("values:", metacheck:::.text_counts(df$cnt)$values, "\n")',
               'cat("manifest:", metacheck::data_is_manifest(df, c("a.csv", "b.R")), "\n")'), prog)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  res <- processx::run(rscript, prog, error_on_status = FALSE, timeout = 120)
  expect_equal(res$status, 0L, info = res$stderr)
  out <- strsplit(res$stdout, "\r?\n")[[1]]
  expect_true("haven loaded: FALSE " %in% out)   # the case of the fault
  expect_true("values: 826 250 " %in% out)
  expect_true("manifest: FALSE " %in% out)
})

test_that("a labelled table read in a watched process can be checked in this one (#883)", {
  # A file of 50 MB or more is read in a separate R process
  # (.run_memory_guarded()), which loads haven there and not here. Without
  # haven, .is_likert_item() stopped data_check ("<haven_labelled> -
  # <haven_labelled> is not permitted", the 76 MB gfs_all_countries_wave2.sav
  # of PsyArXiv preprint cd2hn_v2). This session has loaded haven already, so
  # the check runs in a new one, with every file read in a watched process.
  skip_on_cran()
  skip_on_covr()   # see the test above
  skip_if_not_installed("processx")
  skip_if_not_installed("callr")
  skip_if_not_installed("ps")
  skip_if_not_installed("haven")
  wd <- withr::local_tempdir()
  sav <- file.path(wd, "survey.sav")
  set.seed(883)
  item <- function() haven::labelled(sample(1:5, 30, TRUE), c(never = 1, always = 5))
  haven::write_sav(data.frame(q_1 = item(), q_2 = item(), q_3 = item(),
                              cnt = haven::labelled(sample(c("SE", "NO"), 30, TRUE),
                                                    c(Sweden = "SE", Norway = "NO"))), sav)
  root <- normalizePath(test_path("..", ".."), winslash = "/", mustWork = FALSE)
  load <- if (file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "R")))
    sprintf("suppressMessages(pkgload::load_all(%s, quiet = TRUE, helpers = FALSE))", deparse(root))
  else "suppressMessages(library(metacheck))"
  prog <- file.path(wd, "p.R")
  writeLines(c(load,
               'options(metacheck.memory_guard_mb = 0)',
               sprintf('f <- %s', deparse(gsub("\\\\", "/", sav))),
               'cat("watched:", metacheck:::.memory_guard_needed(f), "\n")',
               'cat("haven before:", "haven" %in% loadedNamespaces(), "\n")',
               'df <- metacheck:::.data_read_file(f)$tables[[1]]',
               'cat("haven after:", "haven" %in% loadedNamespaces(), "\n")',
               'cat("blocks:", length(metacheck:::.detect_scale_blocks(df)), "\n")',
               'cat("values:", metacheck:::.text_counts(df$cnt)$values, "\n")'), prog)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  res <- processx::run(rscript, prog, error_on_status = FALSE, timeout = 180)
  expect_equal(res$status, 0L, info = res$stderr)
  out <- strsplit(res$stdout, "\r?\n")[[1]]
  expect_true("watched: TRUE " %in% out)
  expect_true("haven before: FALSE " %in% out)   # the case of the fault
  expect_true("haven after: TRUE " %in% out)
  expect_true("blocks: 1 " %in% out)
  expect_true(any(grepl("^values: (SE NO|NO SE) $", out)))
})

# ── R objects that are not data frames (#826) ─────────────────────────────────

# Objects whose classes belong to an R package that is not installed
# ("notapkgxyz"), shaped like phyloseq's: a table of samples (a class built on a
# data frame) and a table of counts (a class built on a matrix) in the slots
# of an outer object. Written to `dir`; the file names are returned.
write_r_objects <- function(dir) {
  env <- new.env()
  methods::setClass("Thing", representation(x = "numeric"), where = env)
  methods::setClass("SampleData", contains = "data.frame",
                    representation(note = "character"), where = env)
  methods::setClass("OtuTable", contains = "matrix",
                    representation(taxa_are_rows = "logical"), where = env)
  methods::setClass("Phylo", representation(otu_table = "ANY", sam_data = "ANY"),
                    where = env)
  fake <- function(obj) {
    cl <- class(obj)
    attr(cl, "package") <- "notapkgxyz"
    class(obj) <- cl
    obj
  }
  samples <- methods::new("SampleData", data.frame(id = c("s1", "s2", "s3"),
                                                   age = c(31, 45, 28)), note = "x")
  counts <- methods::new("OtuTable", matrix(1:12, 3, 4, dimnames = list(
    c("s1", "s2", "s3"), paste0("otu", 1:4))), taxa_are_rows = FALSE)
  files <- c(thing = "thing.rds", phylo = "phylo.rds", list = "list.rds",
             matrix = "matrix.rds", model = "model.rds")
  saveRDS(fake(methods::new("Thing", x = 1)), file.path(dir, files[["thing"]]))
  saveRDS(fake(methods::new("Phylo", otu_table = fake(counts), sam_data = fake(samples))),
          file.path(dir, files[["phylo"]]))
  saveRDS(list(trials = data.frame(rt = c(300, 410), ok = c(TRUE, FALSE)), note = "x"),
          file.path(dir, files[["list"]]))
  saveRDS(matrix(c(1.5, 2, 3, 4), 2, dimnames = list(NULL, c("a", "b"))),
          file.path(dir, files[["matrix"]]))
  saveRDS(lm(mpg ~ wt, mtcars), file.path(dir, files[["model"]]))
  stats::setNames(file.path(dir, files), names(files))
}

test_that("data_read_head reads a table inside an R object whose package is not installed (#826)", {
  f <- write_r_objects(withr::local_tempdir())
  # is.data.frame() of such an object stops; the reader does not
  expect_error(is.data.frame(readRDS(f[["phylo"]])), "unable to load required package")
  expect_no_warning(df <- data_read_head(f[["phylo"]], n_rows = Inf))
  # of the two tables, the data frame is read before the matrix
  expect_equal(names(df), c("id", "age"))
  expect_equal(df$age, c(31, 45, 28))
  info <- .file_facts_get(f[["phylo"]], "r_object")
  expect_equal(info$class, "Phylo")
  expect_equal(info$package, "notapkgxyz")
  expect_equal(info$missing, "notapkgxyz")
  expect_equal(info$where, "@sam_data")
  expect_equal(info$n_tables, 2)
  expect_true(info$inside)
  expect_equal(nrow(data_read_head(f[["phylo"]], n_rows = 2)), 2)

  # an object without a table: NULL, and what it is is kept
  expect_no_warning(expect_null(data_read_head(f[["thing"]], n_rows = Inf)))
  info <- .file_facts_get(f[["thing"]], "r_object")
  expect_true(is.na(info$where))
  expect_equal(info$missing, "notapkgxyz")
  expect_equal(info$n_tables, 0)
})

test_that("data_read_head reads a table from a list or a matrix in an .rds file, not from a fitted model (#826)", {
  f <- write_r_objects(withr::local_tempdir())
  df <- data_read_head(f[["list"]], n_rows = Inf)
  expect_equal(names(df), c("rt", "ok"))
  info <- .file_facts_get(f[["list"]], "r_object")
  expect_equal(info$where, "trials")
  expect_true(is.na(info$class))   # a plain list has no class
  expect_length(info$missing, 0)

  df <- data_read_head(f[["matrix"]], n_rows = Inf)
  expect_equal(df, data.frame(a = c(1.5, 2), b = c(3, 4)))
  expect_equal(.file_facts_get(f[["matrix"]], "r_object")$kind, "matrix")

  # the model's own table is not taken for shared data
  expect_null(data_read_head(f[["model"]], n_rows = Inf))
  info <- .file_facts_get(f[["model"]], "r_object")
  expect_equal(info$class, "lm")
  expect_true(is.na(info$where))

  # a data frame saved as it is gives no description
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(data.frame(x = 1:2), rds)
  expect_equal(data_read_head(rds)$x, 1:2)
  expect_null(.file_facts_get(rds, "r_object"))
})

test_that(".r_object_tables names where each table lies, ranks them, and stops at its limits (#826)", {
  x <- list(a = list(data.frame(p = 1:10), matrix(1:100, 10)), b = data.frame(q = 1:2))
  found <- .r_object_tables(x)
  # a data frame before a matrix, then the larger one
  expect_equal(vapply(found$tables, `[[`, "", "where"), c("$a[[1]]", "$b", "$a[[2]]"))
  # as the objects of a workspace (level 1), the one the file holds comes first
  found <- .r_object_tables(x, top = 1L)
  expect_equal(found$tables[[1]]$where, "$b")
  expect_length(.r_object_tables(x, max_depth = 1L)$tables, 1)
  expect_length(.r_object_tables(x, max_nodes = 2L)$tables, 0)
  # environments, functions and calls are left out; a model is recorded, not searched
  y <- list(e = new.env(), f = mean, q = quote(a + b), m = lm(mpg ~ wt, mtcars))
  found <- .r_object_tables(y)
  expect_length(found$tables, 0)
  expect_equal(found$models[[1]]$where, "$m")
  # a column of another length is left out of the table
  bad <- structure(list(a = 1:3, b = 1:2), names = c("a", "b"), row.names = 1:3,
                   class = "data.frame")
  expect_equal(names(.r_object_table(.r_object_tables(list(bad))$tables[[1]])), "a")
  expect_error(.r_object_tables(bad_arg))
})

test_that("data_read_head reads a table inside an object of an .RData workspace without a data frame (#826)", {
  skip_if_not_installed("processx")
  dir <- withr::local_tempdir()
  f <- write_r_objects(dir)
  ws <- file.path(dir, "ws.RData")
  results <- readRDS(f[["list"]])
  phylo <- readRDS(f[["phylo"]])
  save(results, phylo, file = ws)
  df <- data_read_head(ws, n_rows = Inf)
  # the larger of the two data frames inside the objects
  expect_equal(names(df), c("id", "age"))
  info <- .file_facts_get(ws, "r_object")
  expect_equal(info$where, "phylo@sam_data")
  expect_true(info$workspace)
  expect_true(info$inside)
  expect_equal(info$missing, "notapkgxyz")

  # a data frame of the workspace itself is still read first, also when a
  # table inside another object is larger
  small <- data.frame(id = 1:3)
  big <- list(d = data.frame(x = 1:100, y = 1:100))
  ws2 <- file.path(dir, "ws2.RData")
  save(small, big, file = ws2)
  expect_equal(names(data_read_head(ws2, n_rows = Inf)), "id")
  expect_false(.file_facts_get(ws2, "r_object")$inside)
})
