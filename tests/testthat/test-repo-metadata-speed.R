test_that(".json_text() writes what jsonlite writes", {
  obj <- list(
    "@context" = list("https://w3id.org/ro/crate/1.3/context", list(ddi = "https://ddialliance.org/")),
    "@graph" = list(
      list("@id" = "a b.csv", "@type" = "File", contentSize = "123", caseQuantity = 40L,
           mean = 1.23456789, big = 123456789.5, small = 0.0000123, neg = -2, whole = 3,
           na_num = NA_real_, na_int = NA_integer_, na_chr = NA_character_, na_lgl = NA,
           yes = TRUE, no = FALSE, nothing = NULL, empty = list(),
           one_in_array = I("x"), several = c("p", "q"), nums = c(1.5, NA, 2),
           quote = "say \"hi\"\\ now", tab = "a\tb\nc", accents = "café üß",
           nested = list(list(k = 1L), list(k = 2L)))),
    "3" = "named by a number")
  ours <- .json_text(obj)
  theirs <- as.character(jsonlite::toJSON(obj, auto_unbox = TRUE, na = "null", null = "null", digits = 4))
  expect_identical(ours, theirs)
  expect_identical(jsonlite::fromJSON(ours, simplifyVector = FALSE),
                   jsonlite::fromJSON(theirs, simplifyVector = FALSE))
})

test_that(".json_text() writes a missing or empty name as its position, as jsonlite does", {
  obj <- list(a = 1, 2, list(x = "y"))
  names(obj) <- c("a", "", NA)
  expect_identical(.json_text(obj),
                   as.character(jsonlite::toJSON(obj, auto_unbox = TRUE, na = "null", null = "null", digits = 4)))
})

test_that(".json_strings() escapes as jsonlite does and writes NA as null", {
  x <- c("plain", "a \"q\"", "back\\slash", "line\nbreak", "é", NA)
  expect_identical(.json_strings(x),
                   c("\"plain\"", "\"a \\\"q\\\"\"", "\"back\\\\slash\"", "\"line\\nbreak\"", "\"é\"", "null"))
  expect_identical(.json_strings(character(0)), character(0))
})

test_that("the RO-Crate is written as jsonlite would write it", {
  repo <- demofile("repo")
  out <- withr::local_tempdir()
  path <- repo_file_metadata(repo, out, quiet = TRUE)
  crate <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  # read back and written again by jsonlite: the same document
  again <- jsonlite::toJSON(crate, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  expect_identical(jsonlite::fromJSON(again, simplifyVector = FALSE), crate)
  expect_true(jsonlite::validate(paste(readLines(path, encoding = "UTF-8"), collapse = "\n")))
})

test_that(".text_holds_json() finds JSON saved as delimited text, and nothing else", {
  d <- withr::local_tempdir()
  write_file <- function(name, text, bom = FALSE) {
    p <- file.path(d, name)
    con <- file(p, "wb")
    if (bom) writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
    writeBin(charToRaw(text), con)
    close(con)
    p
  }
  paths <- c(
    jspsych = write_file("jspsych.txt", '[{"rt":512,"stimulus":"a","trial_type":"html-keyboard-response"}]'),
    object  = write_file("object.csv", '  {"data": [1, 2, 3]}'),
    bom     = write_file("bom.txt", '\n[ { "a": 1 } ]', bom = TRUE),
    table   = write_file("table.csv", "id,rt,cond\n1,512,a\n2,430,b\n"),
    brace   = write_file("brace.txt", "{not json} a b c\n1 2 3\n"),
    array   = write_file("array.tsv", "[1, 2, 3]"),
    json    = write_file("real.json", '[{"a": 1}]'),
    missing = file.path(d, "gone.txt"))
  got <- .text_holds_json(paths)
  expect_identical(got, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(.text_holds_json(character(0)), logical(0))
})

test_that("data_check still lists JSON saved as .txt, and has no columns from it", {
  d <- withr::local_tempdir()
  trials <- lapply(1:300, function(i) list(rt = i, stimulus = paste0("s", i), key = "f"))
  writeLines(as.character(jsonlite::toJSON(trials, auto_unbox = TRUE)), file.path(d, "sub01.txt"))
  utils::write.csv(data.frame(id = 1:5, rt = c(500, 512, 430, 610, 588)), file.path(d, "data.csv"), row.names = FALSE)
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_false(any(grepl("sub01.txt", mo$table$source_file, fixed = TRUE)))
  expect_true("data.csv" %in% basename(mo$table$source_file))
  expect_true("sub01.txt" %in% basename(mo$structure$file_location))
})

test_that("data_check with describe_only describes the files and columns as the full run does", {
  repo <- demofile("repo")
  paper <- test_paper("x")
  full <- module_run(paper, "data_check", local_path = repo, local_only = TRUE)
  only <- module_run(paper, "data_check", local_path = repo, local_only = TRUE,
                     describe_only = TRUE)
  expect_identical(only$table, full$table)
  expect_identical(only$structure, full$structure)
  expect_identical(only$previews, full$previews)
  expect_identical(only$doc_sheets, full$doc_sheets)
  expect_identical(only$traffic_light, "na")
  expect_identical(only$report, character(0))
  expect_equal(only$summary_table$column_n, full$summary_table$column_n)
})

test_that(".parse_frac() reads a long column of time stamps from a spread of its values", {
  fmts <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%d/%m/%Y %H:%M")
  t0 <- as.POSIXct("2015-01-01 00:00:00", tz = "UTC")
  ts <- format(t0 + seq(0, by = 360, length.out = 50000), "%Y-%m-%d %H:%M:%S")
  expect_equal(.parse_frac(ts, fmts), 1)
  expect_equal(.parse_frac(factor(ts), fmts), 1)
  expect_equal(.parse_frac(paste("answer", 1:50000), fmts), 0)
  # half time stamps and half text, in two blocks: the spread of values sees both
  half <- c(ts[1:20000], paste("note", 1:20000))
  expect_equal(.parse_frac(half, fmts), 0.5, tolerance = 0.01)
  # weighed by how often each value occurs
  expect_equal(.parse_frac(c(rep("2020-01-01 10:00:00", 9), "x"), fmts), 0.9)
  # up to .parse_frac_sample distinct values: every value is read
  few <- c(ts[1:600], paste("note", 1:400))
  expect_equal(.parse_frac(few, fmts), 0.6)
  expect_equal(.parse_frac(c(NA, "", "2020-01-01 10:00:00"), fmts), 1)
  expect_equal(.parse_frac(c(NA, ""), fmts), 0)
  expect_equal(.parse_frac(1:10, fmts), 0)
})

test_that(".stats_row() gives what data.frame() gives", {
  a <- .stats_row(n = 3L, mean = 1.5, label = "x", miss = NA_real_)
  b <- data.frame(n = 3L, mean = 1.5, label = "x", miss = NA_real_)
  expect_equal(a, b)
  expect_identical(lapply(a, class), lapply(b, class))
})

test_that("each file gets its own variables, also with two files of one name and none", {
  vars <- lapply(1:4, function(i) list(name = paste0("v", i), `metacheck:sourceFile` = c("a/d.csv", "b/d.csv", "a/d.csv", NA)[i]))
  v <- .rocrate_variables(vars)
  ids <- function(id) vapply(.rocrate_table_fields(id, v, integer(0))[["metacheck:variables"]] %||% list(), `[[`, "", "@id")
  expect_equal(ids(v$file[1]), c("#variable-1", "#variable-3"))
  expect_equal(ids(v$file[2]), "#variable-2")
  expect_length(ids("other.csv"), 0)

  cols <- data.frame(source_file = c("d.csv", "e.csv", "f.csv"), column_name = c("x", "x", "y"), sample_values = c("1 | 2", "3 | 4", "5"))
  m <- .repo_metadata_variables(cols, NULL, c(e.csv = "sub/e.csv", d.csv = "d.csv"))
  expect_equal(vapply(m, `[[`, "", "metacheck:sourceFile"), c("d.csv", "sub/e.csv", "f.csv"))
  expect_equal(vapply(m, `[[`, "", "metacheck:sampleValues"), c("1 | 2", "3 | 4", "5"))
})
