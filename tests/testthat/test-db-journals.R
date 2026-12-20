# a folder laid out as metacheck's online snapshots, with the journal lists
journal_snapshot_dir <- function(titles = c("IEEE Transactions on Testing", "PLOS One"),
                                 names = data.frame(item = c("Q1", "Q1", "Q2"),
                                                    name = c("Old Journal", "Old J Name", "New Journal")),
                                 links = data.frame(from = c("Q1", "Q2"), to = c("Q2", "Q1")),
                                 version = Sys.Date() + 1, prepared = version, checked = Sys.Date(), sha = "sha-a",
                                 md5 = NULL, columns = c("title", "item", "name", "from", "to")) {
  base <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(base, "databases", "journals"), recursive = TRUE)
  files <- c("journal_names.csv", "journal_successions.csv", "journal_links.csv")
  paths <- file.path(base, "databases", "journals", files)
  readr::write_csv(data.frame(title = titles), paths[1])
  readr::write_csv(names, paths[2])
  readr::write_csv(links, paths[3])
  md5s <- unname(tools::md5sum(paths))
  if (!is.null(md5)) md5s[1] <- md5
  manifest <- list(databases = list(journals = list(
    version = format(version), prepared_at = paste0(format(prepared), "T05:00:00Z"),
    checked_at = paste0(format(checked), "T05:00:00Z"), source = "https://qlever.dev/wikidata",
    sha256_source = sha, columns = columns,
    files = lapply(seq_along(files), \(i) list(path = file.path("databases", "journals", files[i]), md5 = md5s[i])))))
  jsonlite::write_json(manifest, file.path(base, "databases", "manifest.json"), auto_unbox = TRUE)
  base
}

local_journals <- function(sources, check = 1, env = parent.frame()) {
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_options(metacheck.journals.check = check, .local_envir = env)
  local_mocked_bindings(.journal_sources = function() sources, .env = env)
  dir.create(dirname(.journal_local_path()), recursive = TRUE, showWarnings = FALSE)
  reset_journals()
  withr::defer(reset_journals(), envir = env)
}
reset_journals <- function() {
  rm(list = ls(.journals_check), envir = .journals_check)
  rm(list = ls(.journals_cache), envir = .journals_cache)
}
j_snap <- function(base) list(kind = "snapshot", url = base)
j_offline <- list(kind = "snapshot", url = "http://127.0.0.1:9")

test_that("the built-in journal lists have the form ref_accuracy reads", {
  local_journals(list(), check = FALSE)
  l <- .journal_lists()
  expect_true(length(l$names$titles) > 10000)
  expect_true("PNAS" %in% l$names$acronyms)
  expect_s3_class(l$names$date, "Date")
  expect_equal(sum(l$successions$size), length(l$successions$names))
  expect_true(is.matrix(l$successions$links))
  expect_true(all(l$successions$links <= length(l$successions$size)))
})

test_that(".journal_lists() takes newer lists from metacheck's snapshots and keeps them", {
  local_journals(list(j_snap(journal_snapshot_dir())))
  l <- .journal_lists()
  expect_equal(l$names$titles, c("IEEE Transactions on Testing", "PLOS One"))
  expect_equal(l$names$acronyms, .journal_acronyms)
  expect_equal(l$names$date, Sys.Date() + 1)
  # the item numbers are dropped: names in order of journal, their number, and the links as positions
  expect_equal(l$successions$names, c("Old Journal", "Old J Name", "New Journal"))
  expect_equal(l$successions$size, c(2L, 1L))
  expect_equal(l$successions$links, matrix(c(1L, 2L, 2L, 1L), ncol = 2))
  expect_true(file.exists(.journal_local_path()))
})

test_that(".journal_lists() looks online at most once a day", {
  local_journals(list(j_snap(journal_snapshot_dir())))
  expect_length(.journal_lists()$names$titles, 2)
  newer <- journal_snapshot_dir(titles = "Proceedings of the National Academy of Sciences",
                                version = Sys.Date() + 2, sha = "sha-b")
  local_mocked_bindings(.journal_sources = function() list(j_snap(newer)))
  reset_journals()
  expect_length(.journal_lists()$names$titles, 2)
  withr::local_options(metacheck.journals.check = 0)
  reset_journals()
  expect_equal(.journal_lists()$names$titles, "Proceedings of the National Academy of Sciences")
  withr::local_options(metacheck.journals.check = FALSE)
  reset_journals()
  local_mocked_bindings(.journal_sources = function() stop("not to be asked"))
  expect_length(.journal_lists()$names$titles, 1)
})

test_that(".journal_lists() goes on when a copy does not answer, lacks a column, was not checked for a week, or differs from its checksum", {
  good <- journal_snapshot_dir(titles = "Good", sha = "sha-good")
  cases <- list(
    offline = j_offline,
    lacking = j_snap(journal_snapshot_dir(columns = c("title", "item", "name"))),
    stale = j_snap(journal_snapshot_dir(checked = Sys.Date() - 10)),
    checksum = j_snap(journal_snapshot_dir(md5 = "0"))
  )
  for (case in names(cases)) {
    local_journals(list(cases[[case]], j_snap(good)))
    expect_equal(.journal_lists()$names$titles, "Good", label = case)
  }
  # a copy whose source has not changed for a month, but was checked today, is used
  local_journals(list(j_snap(journal_snapshot_dir(titles = "Unchanged", prepared = Sys.Date() - 30))))
  expect_equal(.journal_lists()$names$titles, "Unchanged")
})

test_that("QLever is asked only when the copy in use is more than a week old", {
  asked <- 0
  local_mocked_bindings(
    .journal_names_query = function(...) { asked <<- asked + 1; "Journal From QLever" },
    .journal_successions_query = function(...) list(names = data.frame(item = c("Q1", "Q1"), name = c("A", "B")),
                                                    links = data.frame(from = character(0), to = character(0)))
  )
  recent <- .journal_builtin()
  recent$names$date <- recent$successions$date <- Sys.Date() - 3
  expect_equal(.journal_from_qlever(recent), "current")
  expect_equal(asked, 0)
  old <- recent
  old$names$date <- old$successions$date <- Sys.Date() - 8
  got <- .journal_from_qlever(old)
  expect_equal(asked, 1)
  expect_equal(got$names$titles, "Journal From QLever")
  expect_equal(got$successions$size, 2L)
  expect_equal(.journal_date(got), Sys.Date())
  # without a copy to compare with (a forced look) it asks too
  expect_equal(.journal_from_qlever(NULL)$names$titles, "Journal From QLever")
})

test_that("without a connection .journal_lists() uses the copy kept last, or the built-in one, without an error", {
  local_journals(list(j_offline, list(kind = "snapshot", url = "http://127.0.0.1:9")))
  took <- system.time(expect_no_error(l <- .journal_lists()))[["elapsed"]]
  expect_equal(l$names$titles, .journal_builtin()$names$titles)
  expect_lt(took, 30)
})

test_that("the module ref_accuracy reads the lists in use", {
  local_journals(list(j_snap(journal_snapshot_dir())))
  l <- .journal_lists()
  # the lists the module reads are those in use (ref_accuracy reads them through .journal_lists())
  expect_equal(l$names$titles, c("IEEE Transactions on Testing", "PLOS One"))
  code <- readLines(system.file("modules/ref_accuracy.R", package = "metacheck"))
  expect_false(any(grepl("journal_(names|successions)\\.Rds", code)))
  expect_true(any(grepl(".journal_lists()$successions", code, fixed = TRUE)))
  expect_true(any(grepl(".journal_lists()$names", code, fixed = TRUE)))
})
