test_that("exists", {
  expect_true(is.function(metacheck::pps_tortured))
  expect_no_error(helplist <- help(pps_tortured, metacheck))

  expect_true(is.function(metacheck::pps_date))
  expect_no_error(helplist <- help(pps_date, metacheck))

  expect_true(is.function(metacheck::pps_update))
  expect_no_error(helplist <- help(pps_update, metacheck))
})

test_that("errors", {
  expect_error(pps_tortured(bad_arg))
})

test_that("defaults", {
  path <- local_pps_list(date = as.Date("2026-12-11"))
  pps <- pps_tortured()
  expect_equal(names(pps), c("fingerprint", "expected", "n_papers"))
  expect_equal(nrow(pps), 7)
  expect_equal(pps_date(), as.Date("2026-12-11"))

  # every fingerprint is split into terms
  terms <- .pps_index()$terms
  expect_setequal(unique(terms$fp_id), 1:7)

  # a new download in the same place is read again
  saveRDS(pps[1, ], path)
  Sys.setFileTime(path, Sys.time() + 5)
  expect_equal(nrow(pps_tortured()), 1)
})

test_that("the list is downloaded the first time it is needed", {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  calls <- 0
  testthat::local_mocked_bindings(pps_update = function() {
    calls <<- calls + 1
    dir <- tools::R_user_dir("metacheck", "data")
    dir.create(dir, FALSE, TRUE)
    df <- data.frame(fingerprint = '"preparation data"', expected = "training data", n_papers = 1L)
    attr(df, "date") <- Sys.Date()
    saveRDS(df, file.path(dir, "pps_tortured.Rds"))
  })
  expect_message(pps <- pps_tortured(), "only the first time")
  expect_equal(nrow(pps), 1)
  expect_equal(calls, 1)
  # not again
  expect_no_message(pps_tortured())
  expect_equal(calls, 1)
})

test_that("a list that cannot be downloaded or is not complete stops", {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  testthat::local_mocked_bindings(pps_update = function() stop("offline"))
  expect_error(suppressMessages(pps_tortured()), "offline")

  path <- local_pps_list()
  saveRDS(data.frame(fingerprint = '"a b"'), path)
  expect_error(pps_tortured(), "not complete")
})

test_that(".pps_read_csv() reads the CSV dump of the PPS", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(
    '"Fingerprint - Tortured Phrase","Expected Text","Nb Retrieved Papers"',
    '"""preparation data""","training data","49,734"',
    '"""surface highlights"" NOT specular","surface features","3,780"',
    '"""a b"" AND (""c"" OR ""d""","nothing","1"'
  ), path)
  expect_warning(df <- .pps_read_csv(path), "Left out 1 fingerprint")
  expect_equal(names(df), c("fingerprint", "expected", "n_papers"))
  expect_equal(df$fingerprint, c('"preparation data"', '"surface highlights" NOT specular'))
  expect_equal(df$n_papers, c(49734L, 3780L))

  # a failed download (an HTML page) is not read as the list
  writeLines("<html><body>Error</body></html>", path)
  expect_error(.pps_read_csv(path), "not the list of tortured phrases")
})

test_that(".pps_parse() splits fingerprints into terms", {
  t <- .pps_parse('"preparation data"')
  expect_equal(t$group, 1L)
  expect_equal(t$term, "preparation data")
  expect_equal(t$n_words, 2L)
  expect_true(is.na(t$slop))

  # NOT, with a quoted phrase or a single word
  t <- .pps_parse('"surface highlights" NOT specular')
  expect_equal(t$group, c(1L, 0L))
  expect_equal(t$term, c("surface highlights", "specular"))

  # AND with OR in brackets: one group per AND
  t <- .pps_parse('"preformation" AND ("rat" OR "mouse") AND ("final destiny" OR "ultimate destiny")')
  expect_equal(t$group, c(1L, 2L, 2L, 3L, 3L))

  # NOT before brackets: every term in them is excluded
  t <- .pps_parse('"a b" NOT ("c" OR "d")')
  expect_equal(t$group, c(1L, 0L, 0L))

  # words at most n positions apart
  t <- .pps_parse('"extricating highlights"~20 NOT specular')
  expect_equal(t$slop, c(20L, NA))

  # punctuation, letter case, a curly quotation mark and a backslash: a
  # hyphen counts as a space, brackets and commas are kept
  t <- .pps_parse('"Pre-handling (PH)"')
  expect_equal(t$term, "pre handling ( ph )")
  expect_equal(t$n_words, 5L)
  expect_equal(.pps_parse('"exactness, review"')$term, "exactness , review")
  expect_equal(.pps_parse('"energy productivity”')$term, "energy productivity")
  expect_equal(.pps_parse('"Innovative Work (R\\&D)"')$term, "innovative work ( r d )")

  # forms that cannot be read
  expect_error(.pps_parse('"a" AND ("b" OR ("c" OR "d"))'), "nested brackets")
  expect_error(.pps_parse('"a" AND ("b" AND "c")'), "AND inside brackets")
  expect_error(.pps_parse('"a" AND ("b" OR "c"'), "Unbalanced")
  expect_error(.pps_parse('"a" AND "b" OR "c")'), "Unbalanced")
  expect_error(.pps_parse('"()"'), "Empty term")
  expect_error(.pps_parse('NOT "a"'), "No term")
  expect_error(.pps_parse('"a" "b'), "Cannot read")
})

test_that(".pps_words() keeps the punctuation that a phrase cannot cross", {
  expect_equal(.pps_words("Material preparation, data collection")[[1]],
               c("material", "preparation", ",", "data", "collection"))
  expect_equal(.pps_words("self-regulated (SRL) [1]")[[1]],
               c("self", "-", "regulated", "(", "srl", ")", "(", "1", ")"))
  # a dash with a space next to it separates, as a comma (kept as "|"); an
  # en dash between words is a hyphen
  expect_equal(.pps_words("profound – bore")[[1]], c("profound", "|", "bore"))
  expect_equal(.pps_words("profound - bore")[[1]], c("profound", "|", "bore"))
  expect_equal(.pps_words("sign–to-noise")[[1]], c("sign", "-", "to", "-", "noise"))
  expect_equal(.pps_words("acid/base \"quoted\" e.g. it's")[[1]],
               c("acid", "/", "base", "quoted", "e", "g", "it", "s"))
  expect_equal(.pps_words(c("", "A b"))[[1]], character(0))
})

test_that(".pps_match() finds fingerprints in sentences", {
  fps <- c('"preparation data"', '"data gain"', '"surface highlights" NOT specular',
           '"profound learning" AND "deep learning"', '"oblivious blind"~3',
           '"china national knowledge internet (CNKI)"', '"sign to noise"', '"regulated learning"',
           '"exactness, review"')
  terms <- do.call(rbind, lapply(seq_along(fps), \(i) {
    t <- .pps_parse(fps[[i]])
    t$fp_id <- i
    t
  }))
  match_text <- function(text, paper_id = "a") {
    .pps_match(data.frame(paper_id = rep(paper_id, length.out = length(text)), text = text), terms)
  }

  # whole words, in any letter case, within one sentence
  m <- match_text(c("The Preparation-Data were split.", "We used metadata gains.",
                    "After sample preparation. Data were collected."))
  expect_equal(m$fp_id, 1L)
  expect_equal(m$row, 1L)
  expect_equal(m$term, "preparation data")

  # NOT and AND apply to the whole paper
  expect_equal(nrow(match_text(c("Surface highlights were found.", "These were specular."))), 0)
  expect_equal(match_text(c("Surface highlights were found.", "Nothing else."))$fp_id, 3L)
  expect_equal(nrow(match_text("A profound learning model.")), 0)
  m <- match_text(c("A profound learning model.", "Also known as deep learning."))
  expect_equal(m$fp_id, 4L)
  expect_equal(m$row, 1L)

  # each paper on its own
  m <- match_text(c("Surface highlights were found.", "These were specular."), c("a", "b"))
  expect_equal(m$fp_id, 3L)
  expect_equal(m$row, 1L)

  # words at most 3 positions more apart than the phrase takes up, any order
  expect_equal(nrow(match_text("An oblivious and fully blind test.")), 1)
  expect_equal(nrow(match_text("A blind and oblivious test.")), 1)
  expect_equal(nrow(match_text("An oblivious test that was in the end blind.")), 0)
  # punctuation is not counted for these
  expect_equal(nrow(match_text("An oblivious (and fully, blind) test.")), 1)

  # a phrase does not cross a comma, bracket or dash with a space
  expect_equal(nrow(match_text(c("Material preparation, data collection.",
                                 "Sample preparation (data in Table 1).",
                                 "The preparation – data were lost."))), 0)
  # but punctuation in the phrase must be in the text too
  expect_equal(match_text("We searched the China National Knowledge Internet (CNKI) too.")$fp_id, 6L)
  expect_equal(nrow(match_text("We searched the China National Knowledge Internet CNKI too.")), 0)
  expect_equal(match_text("Exactness, review and recall.")$fp_id, 9L)
  expect_equal(nrow(match_text("Exactness review and recall.")), 0)

  # a hyphen within the phrase counts as a space; a phrase hyphenated to a
  # word outside it is not matched
  expect_equal(match_text("The sign-to-noise ratio was high.")$fp_id, 7L)
  expect_equal(match_text("The sign–to–noise ratio was high.")$fp_id, 7L)
  expect_equal(nrow(match_text("We measured self-regulated learning.")), 0)
  expect_equal(nrow(match_text("A preparation data-set.")), 0)
  expect_equal(match_text("A preparation data set.")$fp_id, 1L)
  expect_equal(match_text("We studied regulated learning.")$fp_id, 8L)

  # nothing to search
  expect_equal(nrow(match_text(character(0))), 0)
  expect_equal(nrow(match_text("")), 0)
})

test_that(".pps_as_written() gives the phrase as the sentence writes it", {
  expect_equal(.pps_as_written("ddos assault", "We built a DDoS assault detector."), "DDoS assault")
  expect_equal(.pps_as_written("sign to noise", "The sign-to-noise ratio."), "sign-to-noise")
  expect_equal(.pps_as_written("china national knowledge internet ( cnki )",
                               "the China National Knowledge Internet (CNKI), and"),
               "China National Knowledge Internet (CNKI)")
  expect_equal(.pps_as_written("exactness , review", "Exactness, review and F1."), "Exactness, review")
  # the first place where the words are not split by a comma
  expect_equal(.pps_as_written("preparation data", "Preparation, data and the preparation data."),
               "preparation data")
  # words that are not next to each other: the term, with punctuation as usual
  expect_equal(.pps_as_written("oblivious blind", "An oblivious and blind test."), "oblivious blind")
  expect_equal(.pps_as_written("a ( b )", "nothing"), "a (b)")
  expect_equal(.pps_as_written(character(0), character(0)), character(0))
})

test_that("pps_update() downloads the list of tortured phrases", {
  skip_if_quick()
  skip_on_cran()
  skip_if_offline("dbrech.irit.fr")
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())

  path <- pps_update()
  expect_true(grepl("pps_tortured\\.Rds$", path))
  df <- readRDS(path)
  expect_equal(names(df), c("fingerprint", "expected", "n_papers"))
  expect_true(nrow(df) > 8000)
  expect_type(df$n_papers, "integer")
  expect_equal(attr(df, "date"), Sys.Date())
  # pps_tortured() gives the download, and every fingerprint can be read
  expect_equal(pps_date(), Sys.Date())
  expect_setequal(unique(.pps_index()$terms$fp_id), seq_len(nrow(df)))
})

# a folder laid out as metacheck's online snapshots, with the Screener's list of
# tortured phrases as the Screener sends it
pps_snapshot_dir <- function(fingerprints = '"preparation data"', checked = Sys.Date(),
                             prepared = checked, md5 = NULL) {
  base <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(base, "databases", "pps"), recursive = TRUE)
  path <- file.path(base, "databases", "pps", "tortured.csv")
  write.csv(data.frame(`Fingerprint - Tortured Phrase` = fingerprints, `Expected Text` = "training data",
                       `Nb Retrieved Papers` = "1,234", check.names = FALSE), path, row.names = FALSE)
  manifest <- list(databases = list(pps = list(
    version = format(prepared), prepared_at = paste0(format(prepared), "T05:00:00Z"),
    checked_at = paste0(format(checked), "T05:00:00Z"),
    files = list(list(path = "databases/pps/tortured.csv", md5 = md5 %||% unname(tools::md5sum(path)))))))
  jsonlite::write_json(manifest, file.path(base, "databases", "manifest.json"), auto_unbox = TRUE)
  base
}
pps_screener_file <- function(fingerprints = '"irregular woodland"') {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  write.csv(data.frame(`Fingerprint - Tortured Phrase` = fingerprints, `Expected Text` = "random forest",
                       `Nb Retrieved Papers` = "7", check.names = FALSE), path, row.names = FALSE)
  path
}
local_pps_sources <- function(sources, check = 1, env = parent.frame()) {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_options(metacheck.pps.check = check, .local_envir = env)
  testthat::local_mocked_bindings(.pps_sources = function() sources, .env = env)
  rm(list = ls(.pps_check), envir = .pps_check)
  withr::defer(rm(list = ls(.pps_check), envir = .pps_check), envir = env)
}
pps_snap <- function(base) list(kind = "snapshot", url = base)
pps_scr <- function(path) list(kind = "screener", url = path)

test_that("pps_update() reads metacheck's copy first, and the Screener when the copy fails or is a week old", {
  copy <- pps_snapshot_dir()
  screener <- pps_screener_file()
  local_pps_sources(list(pps_snap(copy), pps_scr(screener)))
  path <- pps_update()
  df <- readRDS(path)
  expect_equal(df$fingerprint, '"preparation data"')
  expect_equal(df$n_papers, 1234L)
  expect_match(attr(df, "source"), "/databases/pps/tortured.csv", fixed = TRUE)

  # a copy whose source has not changed for a month, but was checked today, is used
  local_pps_sources(list(pps_snap(pps_snapshot_dir(prepared = Sys.Date() - 30)), pps_scr(screener)))
  expect_equal(readRDS(pps_update())$fingerprint, '"preparation data"')

  # not reachable, not checked for a week, or not its checksum: the Screener
  cases <- list(offline = list(kind = "snapshot", url = "http://127.0.0.1:9"),
                stale = pps_snap(pps_snapshot_dir(checked = Sys.Date() - 10)),
                checksum = pps_snap(pps_snapshot_dir(md5 = "0")))
  for (case in names(cases)) {
    local_pps_sources(list(cases[[case]], pps_scr(screener)))
    df <- readRDS(pps_update())
    expect_equal(df$fingerprint, '"irregular woodland"', label = case)
    expect_equal(attr(df, "source"), screener, label = case)
    expect_equal(attr(df, "date"), Sys.Date(), label = case)
  }

  # nothing answers
  local_pps_sources(list(list(kind = "snapshot", url = "http://127.0.0.1:9"), pps_scr(file.path(tempdir(), "none.csv"))))
  expect_error(pps_update(), "Could not download")
})

test_that("a newer list is looked for at most once a day, and the list kept is used without a connection", {
  local_pps_sources(list(pps_snap(pps_snapshot_dir())))
  # the first time, the list is downloaded
  expect_message(expect_equal(pps_tortured()$fingerprint, '"preparation data"'), "only the first time")
  # a newer list appears: not looked for again today
  newer <- pps_snapshot_dir('"bosom disease"')
  testthat::local_mocked_bindings(.pps_sources = function() list(pps_snap(newer)))
  rm(list = ls(.pps_check), envir = .pps_check)
  expect_equal(pps_tortured()$fingerprint, '"preparation data"')
  # with metacheck.pps.check = 0, at each new session
  withr::local_options(metacheck.pps.check = 0)
  rm(list = ls(.pps_check), envir = .pps_check)
  expect_equal(pps_tortured()$fingerprint, '"bosom disease"')
  # without a connection, the list kept, without an error
  testthat::local_mocked_bindings(.pps_sources = function() list(list(kind = "snapshot", url = "http://127.0.0.1:9")))
  rm(list = ls(.pps_check), envir = .pps_check)
  expect_no_error(expect_equal(pps_tortured()$fingerprint, '"bosom disease"'))
})

test_that("metacheck's copy of the list can be downloaded", {
  skip_if_quick()
  skip_on_cran()
  skip_if_offline("raw.githubusercontent.com")
  withr::local_options(metacheck.snapshot.url = NULL)
  df <- .pps_from_snapshot(.db_snapshot_bases()[1], NULL)
  expect_equal(names(df), c("fingerprint", "expected", "n_papers"))
  expect_true(nrow(df) > 8000)
})

test_that("a word with * stands for every word that starts so", {
  local_pps_list("\"enhancement calculation\" AND optimiz*", "optimization algorithm")
  find <- function(...) .pps_match(data.frame(paper_id = "a", text = c(...)), .pps_index()$terms)
  hits <- find("The enhancement calculation converged.", "We used an optimization algorithm.")
  expect_equal(hits$term, "enhancement calculation")
  expect_equal(hits$row, 1)
  expect_equal(nrow(find("The enhancement calculation converged.", "It was optimal.")), 0)
})

test_that("'enduring state' is the tortured phrase, not 'transient'", {
  local_pps_list("\"transient\" AND \"enduring state\"", "steady state")
  hits <- .pps_match(data.frame(paper_id = "a", text = c("Moods were transient.", "It is an enduring state.")),
                     .pps_index()$terms)
  expect_equal(hits$term, "enduring state")
  expect_equal(hits$row, 2)
})

test_that("a damaged list is downloaded again", {
  path <- local_pps_list()
  good <- readRDS(path)
  writeBin(readBin(path, "raw", 50), path)
  calls <- 0
  testthat::local_mocked_bindings(pps_update = function() {
    calls <<- calls + 1
    saveRDS(good, path)
  })
  expect_equal(pps_tortured()$fingerprint, good$fingerprint)
  expect_equal(calls, 1)
})
