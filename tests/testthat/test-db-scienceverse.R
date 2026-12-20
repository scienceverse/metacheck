test_that("exists", {
  expect_true(is.function(metacheck::scienceverse_search))
  expect_true(is.function(metacheck::scienceverse_table))
  expect_true(is.function(metacheck::scienceverse_sql))
  expect_no_error(helplist <- help(scienceverse_search, metacheck))
  expect_no_error(helplist <- help(scienceverse_table, metacheck))
  expect_no_error(helplist <- help(scienceverse_sql, metacheck))

  expect_error(scienceverse_search(bad_arg))
  expect_error(scienceverse_table(bad_arg))
  expect_error(scienceverse_sql(bad_arg))
})

test_that("arguments are checked before anything is asked", {
  local_mocked_bindings(req_perform = function(req, ...) {
    stop("no request expected")
  }, .package = "httr2")
  expect_error(scienceverse_search(c("a", "b")), "one character string")
  expect_error(scienceverse_search(NA_character_), "one character string")
  expect_error(scienceverse_search("a", "nonsense"), "should be one of")
  expect_error(scienceverse_table("variables; drop"), "name of one table")
  expect_error(scienceverse_table("variables", "x"), "column name")
  expect_error(scienceverse_sql(1), "one character string")
  expect_error(scienceverse_sql("select :a", list(1)), "named list")
  expect_error(scienceverse_sql("select :a", "x"), "named list")
})

test_that("scienceverse_search: the address, the query and the data frame", {
  withr::local_envvar(SCIENCEVERSE_API_URL = "https://example.org/sv-api/")
  sent <- NULL
  local_mocked_bindings(req_perform = function(req, ...) {
    sent <<- req$url
    httr2::response_json(body = list(
      ok = TRUE,
      rows = list(list(scale_id = 1, name = "Self-Esteem", alpha = 0.8),
                  list(scale_id = 2, name = NA, alpha = 0.75)),
      columns = list("scale_id", "name", "alpha"),
      truncated = FALSE))
  }, .package = "httr2")
  res <- scienceverse_search("rosenberg self-esteem", "scales")
  expect_match(sent, "^https://example.org/sv-api/scienceverse/search_scales.json\\?")
  expect_match(sent, "q=rosenberg%20self-esteem", fixed = TRUE)
  expect_match(sent, "_shape=objects", fixed = TRUE)
  expect_match(sent, "_extra=columns", fixed = TRUE)
  expect_s3_class(res, "data.frame")
  expect_equal(names(res), c("scale_id", "name", "alpha"))
  expect_equal(res$scale_id, c(1, 2))
  expect_equal(res$name, c("Self-Esteem", NA))
  expect_equal(res$alpha, c(0.8, 0.75))
})

test_that("scienceverse_search: no results, more results than given, an error", {
  answer <- list(ok = TRUE, rows = list(), columns = list("a", "b"),
                 truncated = FALSE)
  status <- 200L
  local_mocked_bindings(req_perform = function(req, ...) {
    httr2::response_json(status_code = status, body = answer)
  }, .package = "httr2")

  res <- scienceverse_search("zzz")
  expect_equal(nrow(res), 0)
  expect_equal(names(res), c("a", "b"))

  answer <- list(ok = TRUE, rows = list(list(a = 1, b = "x")),
                 columns = list("a", "b"), truncated = TRUE)
  expect_warning(res <- scienceverse_search("age"), "only the best 1")
  expect_equal(nrow(res), 1)

  # Datasette's own error answers can hold HTML
  status <- 400L
  answer <- list(ok = FALSE, error = "<p>SQL query took too long.</p>",
                 rows = list(), columns = list())
  expect_error(scienceverse_sql("select 1"),
               "The Scienceverse Database search API: SQL query took too long.",
               fixed = TRUE)
})

test_that("scienceverse_table: filters, pages and max_rows", {
  sent <- character()
  page <- function(ids, nxt) {
    list(rows = lapply(ids, \(i) list(variable_id = i, name = if (i == 3) 5 else "v")),
         columns = list("variable_id", "name", "study_id", "n"), truncated = FALSE,
         `next` = nxt)
  }
  local_mocked_bindings(req_perform = function(req, ...) {
    sent <<- c(sent, req$url)
    body <- if (!grepl("_next=", req$url)) page(1:2, "2") else page(3, NA)
    httr2::response_json(body = body)
  }, .package = "httr2")

  res <- scienceverse_table("variables", study_id = "rb-1", n__gt = 10,
                            search = "age")
  expect_length(sent, 2)
  expect_match(sent[1], "/scienceverse/variables.json?", fixed = TRUE)
  expect_match(sent[1], "study_id=rb-1", fixed = TRUE)
  expect_match(sent[1], "n__gt=10", fixed = TRUE)
  expect_match(sent[1], "_search=age", fixed = TRUE)
  expect_match(sent[1], "_size=1000", fixed = TRUE)
  expect_match(sent[2], "_next=2", fixed = TRUE)
  expect_equal(res$variable_id, 1:3)
  # a column with numbers on one page and text on another is text
  expect_equal(res$name, c("v", "v", "5"))

  # a filter on a column the table does not have
  expect_error(scienceverse_table("variables", max = 3, name__startswith = "a"),
               "The table variables has no column max")

  sent <- character()
  expect_warning(res <- scienceverse_table("variables", max_rows = 2),
                 "More than 2 rows")
  expect_length(sent, 1)
  expect_match(sent[1], "_size=2", fixed = TRUE)
  expect_equal(nrow(res), 2)
})

test_that("scienceverse_sql: parameters and more rows than given", {
  sent <- NULL
  local_mocked_bindings(req_perform = function(req, ...) {
    sent <<- req$url
    httr2::response_json(body = list(
      ok = TRUE, rows = list(list(n = 3)), columns = list("n"),
      truncated = TRUE))
  }, .package = "httr2")
  expect_warning(res <- scienceverse_sql("select count(*) as n from scales where study_id = :s",
                                         params = list(s = "rb-1")),
                 "limit and offset")
  expect_match(sent, "/scienceverse/-/query.json?", fixed = TRUE)
  expect_match(sent, "s=rb-1", fixed = TRUE)
  expect_equal(res$n, 3)
})

test_that("the search API on the SURF server", {
  skip_on_cran()
  skip_if_offline("metacheckserve.metacheck.src.surf-hosted.nl")

  res <- scienceverse_search("rosenberg self-esteem", "scales")
  expect_true(nrow(res) > 0)
  expect_true(all(c("scale_id", "name", "study_id", "study_title") %in% names(res)))

  sc <- scienceverse_table("scales", study_id = res$study_id[1])
  expect_true(res$scale_id[1] %in% sc$scale_id)

  n <- scienceverse_sql("select count(*) as n from studies where study_id = :s",
                        params = list(s = res$study_id[1]))
  expect_equal(n$n, 1)

  expect_error(scienceverse_sql("select nonsense"), "no such column")
})
