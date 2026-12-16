# Tests for the JASP (.jasp) reader, against a small real published .jasp file
# committed under fixtures/formats/. import_jasp() returns a labelled data frame
# (haven-style label/labels attributes), a column table, and the parsed analyses,
# so downstream codebook extraction treats a .jasp like a .sav. import_omv() is
# its jamovi counterpart (see test-omv.R).

test_that("import_jasp reads a real binary-format .jasp file", {
  r <- import_jasp(test_path("fixtures", "formats", "sample.jasp"))
  expect_equal(r$format, "binary")
  expect_equal(nrow(r$data), 32L)
  expect_equal(ncol(r$data), 40L)
  expect_true("Age" %in% names(r$data))
})

test_that("import_jasp attaches haven-style value labels", {
  r <- import_jasp(test_path("fixtures", "formats", "sample.jasp"))
  # Several columns carry value labels (measure type + coding), like a .sav.
  n_labelled <- sum(vapply(r$data,
    function(c) !is.null(attr(c, "labels")), logical(1)))
  expect_gt(n_labelled, 0L)
})

test_that("import_jasp recovers the stored analyses", {
  r <- import_jasp(test_path("fixtures", "formats", "sample.jasp"))
  # JASP stores analyses.json as structured JSON; the reader returns it parsed.
  expect_false(is.null(r$analyses))
  summ <- .jasp_analyses_summary(r$analyses)
  expect_true(length(summ) >= 1L)
})

test_that("import_jasp errors on a non-jasp file", {
  d <- withr::local_tempdir()
  f <- file.path(d, "not.jasp")
  writeLines("not a zip", f)
  expect_error(import_jasp(f))
})

# ── modern SQLite format ──────────────────────────────────────────────────────
# The only SQLite-format .jasp files in the corpus are multi-MB, too large to
# commit as fixtures. Build a minimal one here from the documented schema
# (Columns / DataSet_<n> with Column_<id>_DBL|INT / Labels) so the SQLite reader
# path (.read_jasp_sqlite) is exercised without a heavy binary fixture.
make_sqlite_jasp <- function(dir) {
  sq <- file.path(dir, "internal.sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), sq)
  DBI::dbExecute(con, "CREATE TABLE Columns (id INT, name TEXT, columnType TEXT, colIdx INT, title TEXT)")
  DBI::dbExecute(con, "INSERT INTO Columns VALUES (1,'grp','nominal',0,'grp'),(2,'score','scale',1,'Total')")
  DBI::dbExecute(con, "CREATE TABLE DataSet_1 (rowNumber INT, Column_1_INT INT, Column_2_DBL REAL)")
  DBI::dbExecute(con, "INSERT INTO DataSet_1 VALUES (0,1,1.5),(1,2,2.5),(2,1,3.5)")
  DBI::dbExecute(con, "CREATE TABLE Labels (columnId INT, value INT, ordering INT, label TEXT)")
  DBI::dbExecute(con, "INSERT INTO Labels VALUES (1,1,0,'Control'),(1,2,1,'Treatment')")
  DBI::dbExecute(con, "CREATE TABLE DataSets (dataFilePath TEXT)")
  DBI::dbExecute(con, "INSERT INTO DataSets VALUES ('orig.csv')")
  DBI::dbDisconnect(con)

  jasp <- file.path(dir, "sqlite.jasp")
  wd <- setwd(dir); on.exit(setwd(wd))
  utils::zip(basename(jasp), "internal.sqlite", flags = "-q")
  jasp
}

test_that("import_jasp reads the modern SQLite format", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  skip_if_not(nzchar(Sys.which("zip")), "zip utility not available")
  d <- withr::local_tempdir()
  r <- import_jasp(make_sqlite_jasp(d))
  expect_equal(r$format, "sqlite")
  expect_equal(nrow(r$data), 3L)
  expect_equal(r$data$grp, c(1L, 2L, 1L), ignore_attr = TRUE)
  expect_equal(r$data$score, c(1.5, 2.5, 3.5), ignore_attr = TRUE)
  expect_equal(attr(r$data$grp, "labels"),
               stats::setNames(c(1, 2), c("Control", "Treatment")))
})

# JASP >= 0.17 stores an ordinal or nominal column's INTERNAL label key in
# Column_<id>_INT; the value from the data is in Column_<id>_DBL and in
# Labels.originalValueJson. Layout copied from a real file (val 167, JASP 0.18):
# an answer of 4 had key 1, so the old reader returned 1.
make_modern_sqlite_jasp <- function(dir) {
  sq <- file.path(dir, "internal.sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), sq)
  DBI::dbExecute(con, "CREATE TABLE Columns (id INT, name TEXT, columnType TEXT, colIdx INT, title TEXT)")
  DBI::dbExecute(con, paste(
    "INSERT INTO Columns VALUES (1,'item','ordinal',0,''),(2,'gender','nominal',1,''),",
    "(3,'score','scale',2,''),(4,'agree','ordinal',3,'')"))
  DBI::dbExecute(con, paste(
    "CREATE TABLE DataSet_1 (rowNumber INT, Column_1_DBL REAL, Column_1_INT INT,",
    "Column_2_DBL REAL, Column_2_INT INT, Column_3_DBL REAL, Column_3_INT INT,",
    "Column_4_DBL REAL, Column_4_INT INT)"))
  DBI::dbExecute(con, paste(
    "INSERT INTO DataSet_1 VALUES",
    "(0, 4.0, 1, 'nan', 1, 1.5, NULL, 1.0, 2),",
    "(1, 5.0, 2, 'nan', 2, 2.5, NULL, 2.0, 1),",
    "(2, 1.0, 5, 'nan', 1, 3.5, NULL, NULL, -2147483648)"))
  DBI::dbExecute(con, paste(
    "CREATE TABLE Labels (id INT, columnId INT, value INT, ordering INT,",
    "label TEXT, originalValueJson TEXT)"))
  DBI::dbExecute(con, paste(
    "INSERT INTO Labels VALUES",
    "(1,1,5,0,'','1.0\n'),(2,1,4,1,'','2.0\n'),(3,1,1,2,'','4.0\n'),(4,1,2,3,'','5.0\n'),",
    "(5,2,1,0,'Female','\"Female\"\n'),(6,2,2,1,'','\"Male\"\n'),",
    "(7,4,2,0,'disagree','1.0\n'),(8,4,1,1,'agree','2.0\n')"))
  DBI::dbExecute(con, "CREATE TABLE DataSets (dataFilePath TEXT)")
  DBI::dbExecute(con, "INSERT INTO DataSets VALUES ('orig.csv')")
  DBI::dbDisconnect(con)

  jasp <- file.path(dir, "modern.jasp")
  wd <- setwd(dir); on.exit(setwd(wd))
  utils::zip(basename(jasp), "internal.sqlite", flags = "-q")
  jasp
}

test_that("import_jasp reads the data values, not JASP's label keys", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  skip_if_not(nzchar(Sys.which("zip")), "zip utility not available")
  d <- withr::local_tempdir()
  r <- import_jasp(make_modern_sqlite_jasp(d))
  # numbers come from _DBL; JASP's "1.0"-style placeholders are not labels
  expect_equal(r$data$item, c(4, 5, 1), ignore_attr = TRUE)
  expect_null(attr(r$data$item, "labels"))
  # real labels are keyed on the data value; missing stays missing
  expect_equal(r$data$agree, c(1, 2, NA), ignore_attr = TRUE)
  expect_equal(attr(r$data$agree, "labels"),
               stats::setNames(c(1, 2), c("disagree", "agree")))
  # text values keep the key as code, labelled with the text (or its label)
  expect_equal(r$data$gender, c(1, 2, 1), ignore_attr = TRUE)
  expect_equal(attr(r$data$gender, "labels"),
               stats::setNames(c(1, 2), c("Female", "Male")))
  expect_equal(r$data$score, c(1.5, 2.5, 3.5), ignore_attr = TRUE)
})

# Numbers and text in one field, and -1 in _INT for "no label": layout copied
# from a real file (val 329, JASP 0.19). The first row is text, so RSQLite
# would read the whole field as text, or as numbers with 'nan' turned into 0.
test_that("import_jasp reads fields that mix numbers and text", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  skip_if_not(nzchar(Sys.which("zip")), "zip utility not available")
  d <- withr::local_tempdir()
  sq <- file.path(d, "internal.sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), sq)
  DBI::dbExecute(con, "CREATE TABLE Columns (id INT, name TEXT, columnType TEXT, colIdx INT, title TEXT)")
  DBI::dbExecute(con, paste(
    "INSERT INTO Columns VALUES (1,'rating','scale',0,''),(2,'veg','nominal',1,''),",
    "(3,'lat','scale',2,''),(4,'done','nominal',3,'')"))
  DBI::dbExecute(con, paste(
    "CREATE TABLE DataSet_1 (rowNumber INT, Column_1_DBL REAL, Column_1_INT INT,",
    "Column_2_DBL REAL, Column_2_INT INT, Column_3_DBL REAL, Column_3_INT INT,",
    "Column_4_DBL REAL, Column_4_INT INT)"))
  DBI::dbExecute(con, paste(
    "INSERT INTO DataSet_1 VALUES",
    "(0, 'nan', -1, 'nan', -1, 'nan', -1, 'nan', 0),",
    "(1, 6.0, -1, 1.0, -1, 48.1535, -1, 0.0, 1),",
    "(2, 5.0, -1, 2.0, -1, '48.2169', -1, 1.0, 2)"))
  DBI::dbExecute(con, paste(
    "CREATE TABLE Labels (id INT, columnId INT, value INT, ordering INT,",
    "label TEXT, originalValueJson TEXT)"))
  DBI::dbExecute(con, paste(
    "INSERT INTO Labels VALUES (1,4,1,0,'0','0.0\n'),(2,4,2,1,'1','1.0\n'),",
    "(3,4,0,2,'WAHR','\"WAHR\"\n')"))
  DBI::dbExecute(con, "CREATE TABLE DataSets (dataFilePath TEXT)")
  DBI::dbExecute(con, "INSERT INTO DataSets VALUES ('orig.csv')")
  DBI::dbDisconnect(con)
  wd <- setwd(d); on.exit(setwd(wd))
  utils::zip("mixed.jasp", "internal.sqlite", flags = "-q")

  r <- import_jasp(file.path(d, "mixed.jasp"))
  # 'nan' is missing, not 0
  expect_equal(r$data$rating, c(NA, 6, 5), ignore_attr = TRUE)
  # _INT of -1 is "no label": the values come from _DBL
  expect_equal(r$data$veg, c(NA, 1, 2), ignore_attr = TRUE)
  # a number stored as text is still a number
  expect_true(is.numeric(r$data$lat))
  expect_equal(r$data$lat, c(NA, 48.1535, 48.2169), ignore_attr = TRUE)
  # a field with a text value keeps JASP's key as code, labelled with the value
  expect_equal(r$data$done, c(0, 1, 2), ignore_attr = TRUE)
  expect_equal(attr(r$data$done, "labels"),
               stats::setNames(c(1, 2, 0), c("0", "1", "WAHR")))
})

test_that(".read_archive_json drops a character JASP cut in half", {
  # JASP can end a long text with the first byte of a two-byte letter; the
  # rest of the file, a whole letter included, is kept
  f <- withr::local_tempfile(fileext = ".json")
  writeBin(c(charToRaw('{"a": "dok'), as.raw(c(0xc5, 0x82)), charToRaw('adnie", "b": "najbli'),
             as.raw(0xc5), charToRaw('"}')), f)
  expect_error(jsonlite::fromJSON(f))
  j <- metacheck:::.read_archive_json(f)
  expect_equal(j$a, "dokładnie")
  expect_equal(j$b, "najbli")
})
