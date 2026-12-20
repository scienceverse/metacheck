# The online snapshot of the OSF's registrations (github.com/scienceverse/snapshots):
# .osf_lookup() reads a public registration from it and osf_schema_labels()
# the template, before the OSF is asked.

# A folder laid out as the online snapshots, with three made-up registrations
# and one template
osf_online_snapshot <- function(dir) {
  dir.create(file.path(dir, "registries", "osf"), recursive = TRUE)
  schema <- list(blocks = list(
    list(block_type = "question-label", display_text = "Hypotheses"),
    list(block_type = "long-text-input", registration_response_key = "q1"),
    list(block_type = "question-label", display_text = "Sample size"),
    list(block_type = "long-text-input", registration_response_key = "q2")))
  rows <- data.frame(
    id = c("ab123", "ab456", "ab789"),
    title = c("A registered study", "A withdrawn study", "A study the OSF no longer lists"),
    template_name = "A made-up template", template_id = "template0001",
    status = c("public", "withdrawn", "public"),
    listed_by_osf = c(TRUE, TRUE, FALSE),
    date_created = "2021-03-01T10:00:00.000000", date_modified = "2021-03-02T10:00:00.000000",
    date_registered = "2021-03-01", embargo_end_date = NA_character_, ia_url = NA_character_,
    responses_json = c('{"7-1":"We predict an effect.","7-3":"120 participants"}', NA, '{"7-1":"x"}'),
    a_column_not_needed = "left out when the file is read",
    registry = "osf", snapshot_date = "2026-12-19")
  arrow::write_parquet(rows, file.path(dir, "registries", "osf", "ab.parquet"))
  arrow::write_parquet(rows[0, ], file.path(dir, "registries", "osf", "cd.parquet"))
  templates <- data.frame(template_id = "template0001", template_name = "A made-up template",
                          template_version = "1",
                          schema_json = as.character(jsonlite::toJSON(schema, auto_unbox = TRUE)))
  arrow::write_parquet(templates, file.path(dir, "registries", "osf_templates.parquet"))
  manifest <- list(topic = "registries",
    registries = list(osf = list(registry = "osf", prefix_length = 2, files = list(
      list(path = "registries/osf/ab.parquet", records = 3),
      list(path = "registries/osf/cd.parquet", records = 0)))),
    tables = list(osf_templates = list(path = "registries/osf_templates.parquet", records = 1)))
  jsonlite::write_json(manifest, file.path(dir, "registries", "manifest.json"), auto_unbox = TRUE)
  dir
}

# the snapshot folder on, and every request to the OSF noted and answered as
# a project without registrations
local_osf_snapshot <- function(env = parent.frame()) {
  withr::local_options(metacheck.snapshot.url = osf_online_snapshot(withr::local_tempdir(.local_envir = env)),
                       .local_envir = env)
  metacheck:::.prereg_session_clear()
  osf_cache_clear()
  withr::defer({ metacheck:::.prereg_session_clear(); osf_cache_clear() }, envir = env)
  asked <- new.env()
  asked$urls <- character(0)
  local_mocked_bindings(
    .osf_get_one_page = function(url, ...) {
      asked$urls <- c(asked$urls, url)
      list(data = list(id = "zz999", type = "nodes", embeds = list(registrations = list(data = list()))))
    },
    osf_delay = function(...) 0,
    .mc_request = function(...) stop("a template was asked from the OSF"),
    .package = "metacheck", .env = env)
  asked
}

test_that("a registration in the snapshot is read without asking the OSF", {
  skip_if_not_installed("arrow")
  asked <- local_osf_snapshot()
  r <- metacheck:::.osf_lookup("https://osf.io/AB123/")
  expect_equal(r$type, "registrations")
  expect_equal(r$info$id, "ab123")
  expect_equal(asked$urls, character(0))

  # the template's labels come from the snapshot too
  x <- osf_prereg_extract(r$info)
  expect_equal(x$title, "A registered study")
  expect_equal(x$template_name, "A made-up template")
  expect_equal(x$link, "https://osf.io/ab123")
  expect_equal(x$date_registered, "2021-03-01")
  expect_true("We predict an effect." %in% unlist(x))
  expect_equal(x$sample_size_text, "120 participants")
  expect_identical(x$sample_size, NA_integer_)
  expect_equal(asked$urls, character(0))

  # only the columns that are needed are kept from the file
  e <- metacheck:::.prereg_session_env("snapshots_online")
  expect_false("a_column_not_needed" %in% names(e[["registries/osf/ab.parquet"]]))
})

test_that("a withdrawn registration in the snapshot is read as withdrawn", {
  skip_if_not_installed("arrow")
  asked <- local_osf_snapshot()
  r <- metacheck:::.osf_lookup("ab456")
  expect_equal(r$type, "registrations")
  expect_true(r$info$attributes$withdrawn)
  expect_equal(osf_prereg_extract(r$info)$description, "WITHDRAWN")
  expect_equal(asked$urls, character(0))
})

test_that("the OSF is asked for what the snapshot does not have", {
  skip_if_not_installed("arrow")
  asked <- local_osf_snapshot()
  # not in its file; no file for its first characters; no longer listed by
  # the OSF; a link with a view-only key
  for (id in c("ab999", "xy123", "ab789", "https://osf.io/ab123/?view_only=0123456789abcdef0123456789abcdef")) {
    asked$urls <- character(0)
    r <- metacheck:::.osf_lookup(id)
    expect_equal(r$type, "nodes", info = id)
    expect_length(asked$urls, 1)
  }
  expect_null(metacheck:::.osf_snapshot_registration("not an id"))
})

test_that("the OSF is asked when the snapshots are off", {
  skip_if_not_installed("arrow")
  asked <- local_osf_snapshot()
  withr::local_options(metacheck.snapshot.url = FALSE)
  expect_equal(metacheck:::.osf_lookup("ab123")$type, "nodes")
  expect_length(asked$urls, 1)
  expect_null(metacheck:::.osf_snapshot_schema("template0001"))
})

test_that("only the files read last are kept for the session", {
  skip_if_not_installed("arrow")
  asked <- local_osf_snapshot()
  withr::local_options(metacheck.snapshot.files = 1)
  e <- metacheck:::.prereg_session_env("snapshots_online")
  expect_false(is.null(metacheck:::.osf_snapshot_registration("ab123")))
  expect_true(is.data.frame(e[["registries/osf/ab.parquet"]]))
  expect_null(metacheck:::.osf_snapshot_registration("cd123"))
  expect_null(e[["registries/osf/ab.parquet"]])
  expect_equal(e$kept_files, "registries/osf/cd.parquet")
  # read again when needed
  expect_equal(metacheck:::.osf_snapshot_registration("ab123")$attributes$title, "A registered study")
})

test_that("a template that is not in the snapshot is asked from the OSF", {
  skip_if_not_installed("arrow")
  asked <- local_osf_snapshot()
  expect_null(metacheck:::.osf_snapshot_schema("another_template"))
  expect_equal(names(metacheck:::.osf_snapshot_schema("template0001")), "blocks")
})
