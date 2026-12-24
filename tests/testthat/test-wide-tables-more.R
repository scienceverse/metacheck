# More rules of the outline of wide tables (#908): which columns are described,
# and what is still found in, or said of, the columns that are not

wide_folder <- function(..., .env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = .env)
  dir.create(file.path(d, "data"))
  tables <- list(...)
  for (f in names(tables))
    utils::write.csv(tables[[f]], file.path(d, "data", f), row.names = FALSE)
  d
}
wide_numbers <- function(k, name = "ch_%03d", n = 40L, values = rnorm(n * k))
  stats::setNames(as.data.frame(matrix(round(values, 2), nrow = n)), sprintf(name, seq_len(k)))
wide_check <- function(d, ...) suppressMessages(
  module_run(test_paper("p"), "data_check", local_path = d, local_only = TRUE, ...))

test_that("a limit that is not one number of at least 1 is the default", {
  llm_use(FALSE)
  for (bad in list(0, -1, NA_real_, c(10, 20), "20", NULL)) {
    withr::local_options(metacheck.data_max_cols = bad)
    expect_equal(.data_max_cols(), 5000)
  }
  withr::local_options(metacheck.data_max_cols = Inf)
  expect_equal(.data_max_cols(), Inf)
})

test_that("latencies without a longitude are not taken for coordinates when columns are chosen", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 150)
  d <- wide_folder(lat.csv = cbind(id = 1:40, wide_numbers(200, "lat_%03d", values = runif(8000, 1, 80))))
  # the about 100 columns of any wide table, not 150 latencies
  expect_equal(nrow(wide_check(d)$table), 100L)
})

test_that("both kinds of coordinates are described when their names alone are more than the limit", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  d <- wide_folder(places.csv = cbind(wide_numbers(30, "lat_%02d", values = runif(1200, 1, 80)),
                                      wide_numbers(30, "lon_%02d", values = runif(1200, 1, 80))))
  shown <- wide_check(d)$table$column_name
  expect_length(shown, 20L)
  expect_true(any(startsWith(shown, "lat")) && any(startsWith(shown, "lon")))
})

test_that("the columns of an outlined table are described in their order, with their types and encoding", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  x <- cbind(id = sprintf("p%02d", 1:40), wide_numbers(30), gender = "GENDER", wide_numbers(30, "px_%03d"))
  d <- wide_folder(wide.csv = x)
  f <- file.path(d, "data", "wide.csv")
  writeLines(gsub("GENDER", "m\xe4nnlich", readLines(f), useBytes = TRUE), f, useBytes = TRUE)
  mo <- wide_check(d)
  shown <- mo$table$column_name
  expect_true("gender" %in% shown)
  expect_equal(shown, names(x)[names(x) %in% shown])
  expect_gt(mo$table$utf8_repaired[shown == "gender"], 0)
  expect_equal(mo$outlined_tables$column_types, "90% numeric, 10% text")
  expect_true(any(grepl("of the 20 columns described, 90% numeric, 10% text", mo$report, fixed = TRUE)))
  expect_true(any(grepl("Not every column was checked in full: of wide.csv", mo$report, fixed = TRUE)))
})

test_that("an outlined table is not screened for careless responding", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 40)
  d <- wide_folder(items.csv = cbind(id = 1:40, wide_numbers(60, "att_%02d", values = sample(1:5, 2400, TRUE))))
  expect_true(any(grepl("No file could be screened for careless responding", wide_check(d, careless = TRUE)$report, fixed = TRUE)))
})

test_that("another limit is not answered from the results kept in the session", {
  llm_use(FALSE)
  set.seed(1)
  d <- wide_folder(wide.csv = wide_numbers(30))
  paper <- test_paper("p")
  n_described <- function() nrow(suppressMessages(
    module_run(paper, "data_check", local_path = d, local_only = TRUE))$table)
  .with_session({
    withr::with_options(list(metacheck.data_max_cols = 20), expect_equal(n_described(), 20L))
    withr::with_options(list(metacheck.data_max_cols = Inf), expect_equal(n_described(), 30L))
  })
})

test_that("a wide table of trials is not read as a task", {
  skip_if_not_installed("openxlsx")
  llm_use(FALSE)
  set.seed(8)
  trials <- data.frame(participant = rep(sprintf("s%02d", 1:4), each = 20),
                       condition = rep(c("congruent", "incongruent"), length.out = 80),
                       rt = round(runif(80, 300, 900)), correct = sample(0:1, 80, TRUE, prob = c(.1, .9)))
  # (columns with names: of a table of which most names are "V1", "V2" no task is read at any width)
  wide <- cbind(trials, wide_numbers(35, "px_%02d", n = 80L))
  tasks <- function(d) NROW(suppressMessages(report_module_run(
    test_paper("p"), c("repo_check", "data_check", "codebook_check"),
    args = list(repo_check = list(local_path = d, local_only = TRUE), data_check = list(local_only = TRUE),
                codebook_check = list(local_only = TRUE, extract_scales = TRUE, extract_tasks = TRUE))))$codebook_check$tasks)
  d <- wide_folder(stroop.csv = wide)
  b <- wide_folder()
  openxlsx::write.xlsx(list(people = data.frame(id = 1:40, score = rnorm(40)), stroop = wide), file.path(b, "data", "book.xlsx"))
  withr::with_options(list(metacheck.data_max_cols = Inf), { expect_equal(tasks(d), 1); expect_equal(tasks(b), 1) })
  withr::with_options(list(metacheck.data_max_cols = 15), { expect_equal(tasks(d), 0); expect_equal(tasks(b), 0) })
})

test_that("codebook_check run alone knows all names of an outlined table and says so in its summary", {
  skip_if_not_installed("haven")
  llm_use(FALSE)
  set.seed(8)
  withr::local_options(metacheck.data_max_cols = 15)
  d <- wide_folder()
  items <- lapply(1:40, function(j) haven::labelled(sample(1:5, 40, TRUE), label = paste("Item", j)))
  haven::write_sav(tibble::as_tibble(stats::setNames(items, sprintf("item_%02d", 1:40))), file.path(d, "data", "survey.sav"))
  cb <- suppressMessages(module_run(test_paper("p"), "codebook_check", local_path = d, local_only = TRUE))
  expect_equal(cb$summary_table$unused_var_n, 0)
  expect_match(cb$summary_text, "survey.sav has very many columns", fixed = TRUE)
})

test_that("a workbook with an outlined sheet and one without column names gives no number of columns", {
  skip_if_not_installed("openxlsx")
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 15)
  d <- wide_folder()
  openxlsx::write.xlsx(list(a = wide_numbers(30, "px%d"), b = wide_numbers(30, "V%d")), file.path(d, "data", "book.xlsx"))
  graph <- jsonlite::fromJSON(repo_file_metadata(d, withr::local_tempdir(), quiet = TRUE), simplifyVector = FALSE)[["@graph"]]
  book <- Filter(function(e) identical(e[["@id"]], "data/book.xlsx"), graph)[[1]]
  expect_null(book[["metacheck:columnCount"]])
  expect_equal(book[["metacheck:tableKind"]], "outline only")
})

wide_chain <- function(d, mods = c("repo_check", "data_check", "codebook_check"), ...) suppressMessages(
  report_module_run(test_paper("p"), mods, args = list(
    repo_check = list(local_path = d, local_only = TRUE), data_check = list(local_only = TRUE),
    codebook_check = list(local_only = TRUE, ...), scale_check = list(local_only = TRUE))[mods]))

test_that("keys and personal information are found in every column of a wide table", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  n <- 40L
  mood <- rep(c("mood", "focus"), n / 2)
  hidden <- data.frame(
    contact = sprintf("p%d@uni.edu", 1:n), IP1 = sprintf("145.20.2.%d", 1:n), paid_with = 4111111111111111,
    remarks = sprintf("I felt that my %s was good when I did this task at home with partner %d", mood, 1:n),
    setup = paste0("ghp_", "aB3dE5gH7jK9mN1pQ3rS5tU7vW9xY1zA3bC5"), "filter_$" = rep(0:1, n / 2), check.names = FALSE)
  mo <- wide_check(wide_folder(wide.csv = cbind(id = 1:n, wide_numbers(58), hidden, wide_numbers(57, "x_%03d"))))
  # (the key's column is not among those described)
  expect_false("setup" %in% mo$table$column_name)
  expect_equal(unique(mo$keys$file), "wide.csv")
  expect_equal(mo$traffic_light, "red")
  found <- function(check) mo$findings$column[mo$findings$check == check]
  expect_setequal(found("Personal info (values)"), c("contact", "IP1", "paid_with"))
  expect_equal(found("Free-text (may hold PII)"), "remarks")
  expect_equal(found("SPSS filter variable"), "filter_$")
  expect_equal(mo$outlined_tables$found_cols, 5L)
  expect_true(any(grepl("5 columns were found this way, all of them described", mo$report, fixed = TRUE)))
  expect_true(any(grepl("up to 100 others", mo$report, fixed = TRUE)))
})

test_that("rare names come first when more columns have a telling name than are described", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  n <- 40L
  x <- cbind(id = 1:n, wide_numbers(45, "cell_phone_%d"), email = sprintf("p%d@uni.edu", 1:n),
             surname = rep(c("Jansen", "Smith"), n / 2), wide_numbers(45, "cell_phone_%d_b"),
             wide_numbers(3, "lat_%d", values = runif(3 * n, 1, 80)),
             wide_numbers(30, "lon_%d", values = runif(30 * n, 1, 80)))
  mo <- wide_check(wide_folder(phones.csv = x))
  expect_equal(nrow(mo$table), 20L)
  expect_true(all(c("email", "surname", "lat_1", "lat_2", "lat_3") %in% mo$findings$column))
  expect_true(all(c("lon_1", "cell_phone_1", "cell_phone_1_b") %in% mo$table$column_name))
  expect_equal(mo$outlined_tables$found_cols, 125L)
  expect_true(any(grepl("125 columns were found this way, 20 of them described", mo$report, fixed = TRUE)))

  # one column with an address among many of the same name
  x <- cbind(id = 1:n, wide_numbers(60, "ip_%d"))
  x$ip_31 <- sprintf("145.20.2.%d", 1:n)
  expect_equal(wide_check(wide_folder(ip.csv = x))$findings$column[1], "ip_31")
})

test_that("the traffic light counts the columns that are not described as those that are", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  n <- 40L
  light <- function(x) wide_check(wide_folder(a.csv = x))$traffic_light
  as_text <- function(k, name) as.data.frame(lapply(stats::setNames(seq_len(k), sprintf(name, seq_len(k))), function(i)
    c(" n/a", sprintf(" %d", sample(100:999, n - 1)))))
  # every column has a problem, by its values or by its name
  expect_equal(light(as_text(100, "m_%03d")), "red")
  email <- as.data.frame(lapply(stats::setNames(1:40, sprintf("email_%02d", 1:40)), function(k) sprintf("u%d_%d@uni.edu", k, 1:n)))
  expect_equal(light(cbind(id = 1:n, email, wide_numbers(40))), "red")
  # 25 of 126 have one: the 20 described say nothing of the columns that were not found
  expect_equal(light(cbind(id = 1:n, email[1:25], wide_numbers(100))), "yellow")
  # one column in five has one
  expect_equal(light(cbind(id = 1:n, as_text(12, "m_%02d"), wide_numbers(48))), "yellow")
  # five names in all, each of twelve columns: counted once, as in a smaller table
  loop <- stats::setNames(wide_numbers(60), rep(sprintf("power_%d", 1:5), 12))
  expect_equal(light(cbind(id = 1:n, loop)), "yellow")
})

test_that("a table that repeats a block of columns is judged by all columns of the block", {
  llm_use(FALSE)
  set.seed(1)
  n <- 40L
  blocks <- function(k, size, text) {
    x <- lapply(seq_len(k), function(i) c(as.list(wide_numbers(size - 1L)), list(text(i))))
    x <- as.data.frame(unlist(x, recursive = FALSE))
    stats::setNames(cbind(1:n, x), c("id", sprintf("t%03d_%s", rep(seq_len(k), each = size), c(letters[seq_len(size - 1L)], "stim"))))
  }
  # evenly spaced, every one of 200 columns would be the block's column of text
  withr::local_options(metacheck.data_max_cols = 20)
  x <- blocks(199, 3L, function(i) sprintf("picture %d that was shown to person %d in the room", i, sample(1e4, n)))
  mo <- wide_check(wide_folder(trials.csv = x))
  expect_equal(nrow(mo$table), 20L)
  # and every one of the 100 described would be the one in eight with a problem
  withr::local_options(metacheck.data_max_cols = 150)
  x <- blocks(99, 8L, function(i) sprintf(" p%d", sample(100:999, n)))
  mo <- wide_check(wide_folder(trials.csv = x))
  expect_equal(nrow(mo$table), 100L)
  expect_equal(mo$traffic_light, "yellow")
  expect_lt(length(unique(mo$findings$column)), 25)
  # whatever the number of columns and the length of the block
  for (p in c(598, 600, 5971, 6000, 49052)) {
    at <- .spread_over(seq_len(p), 200)
    expect_length(unique(at), 200)
    for (size in 2:20) expect_lt(max(tabulate(at %% size + 1, size)) / 200, 1 / size + 0.2)
  }
})

test_that("data_check_colname_collisions() says the same as before, also of names repeated many times", {
  # as the function was, with one text made per column
  before <- function(col_names) {
    nms <- as.character(col_names)
    key <- gsub("[^\\p{L}\\p{N}]", "_", nms, perl = TRUE)
    out <- list()
    for (k in unique(key[duplicated(key)])) for (i in which(key == k)) {
      members <- nms[key == k]
      others <- unique(members[members != nms[i]])
      n_same <- sum(members == nms[i]) - 1L
      out <- c(out, stats::setNames(list(sprintf(
        "Column name becomes \"%s\" when special characters are replaced, the same as %s: tools that sanitize names (R's make.names(), SPSS/SAS/Stata import, codebook section links) cannot tell these columns apart.",
        k, if (length(others) == 0) sprintf("%d other identically named column%s", n_same, plural(n_same)) else
          paste(sprintf('"%s"', utils::head(others, 5)), collapse = ", "))), nms[i]))
    }
    out
  }
  set.seed(1)
  parts <- c("a", "b_", "b.", "b-", "\u00e9t\u00e9", "", " ", "x 1", "x_1", "x.1", "x-1", "x:1", "x/1", "x+1")
  for (k in c(0, 1, 5, 20, 200)) {
    nms <- sample(parts, k, TRUE)
    expect_identical(data_check_colname_collisions(nms), before(nms))
  }
  # a loop of 30 names, repeated to 49,000 columns: 40 seconds when each column was compared with all others
  expect_lt(system.time(loop <- data_check_colname_collisions(rep(sprintf("q_%d", 1:30), 1633)))[["elapsed"]], 10)
  expect_length(loop, 48990)
})

test_that("repeated names are looked for among all names of a wide table", {
  llm_use(FALSE)
  set.seed(4)
  withr::local_options(metacheck.data_max_cols = 20)
  q <- wide_numbers(30, "q_%d", values = sample(1:5, 1200, TRUE))
  d <- wide_folder()
  x <- cbind(id = 1:40, q, q)
  writeLines(c(paste(names(x), collapse = ","), do.call(paste, c(unname(as.list(x)), sep = ","))), file.path(d, "data", "loop.csv"))
  ops <- wide_chain(d)
  expect_true(any(grepl("30 column names appear more than once (worst: `q_1`\u00d72", ops$codebook_check$report, fixed = TRUE)))
  expect_true(any(grepl("so 60 of the file's 61 columns share a name", ops$codebook_check$report, fixed = TRUE)))
  expect_equal(ops$data_check$traffic_light, "red")
  expect_equal(sum(ops$data_check$findings$check == "Colliding column names"), 19)
})

test_that("codebook_check says which other columns of a wide table no codebook describes", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  x <- cbind(id = 1:40, wide_numbers(60, "px%d"))
  run <- function(variable) wide_chain(wide_folder(
    wide.csv = x, codebook.csv = data.frame(variable = variable, label = paste("Meaning of", variable))))$codebook_check
  shown <- run(names(x))
  expect_equal(shown$traffic_light, "green")
  expect_match(shown$summary_text, "A codebook describes the other columns as well.", fixed = TRUE)
  left_out <- setdiff(names(x), shown$table$column_name)[1:5]
  some <- run(setdiff(names(x), left_out))
  expect_equal(some$traffic_light, "yellow")
  expect_match(some$summary_text, "20 of 20 data columns (100%) are documented", fixed = TRUE)
  expect_match(some$summary_text, "No codebook describes 5 of the other columns.", fixed = TRUE)
  # by the same rules as the columns that are described
  range <- run(c("id", "px1-px60"))
  expect_equal(range$traffic_light, "green")
  names(x)[match(left_out[1], names(x))] <- "other_TEXT"
  expect_equal(run(setdiff(names(x), "other_TEXT"))$traffic_light, "green")
})

test_that("scale_check does not say that a wide table has no scales and no tasks", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  mods <- c("repo_check", "data_check", "codebook_check", "scale_check")
  wide <- cbind(id = 1:40, wide_numbers(60, "bfi_%d", values = sample(1:5, 2400, TRUE)))
  run <- function(...) wide_chain(wide_folder(...), mods, extract_scales = TRUE, scale_report = FALSE)$scale_check
  only <- run(a.csv = wide)
  expect_equal(only$traffic_light, "info")
  expect_equal(only$summary_text, "Not searched for scales or experimental tasks, because of the very many columns: a.csv.")
  expect_false(any(grepl("We found no", only$report, fixed = TRUE)))
  expect_true(any(grepl("Not searched for scales or experimental tasks", only$report, fixed = TRUE)))
  # what was searched is still reported on
  both <- run(a.csv = wide, b.csv = data.frame(id = 1:40, height = rnorm(40, 170, 8)))
  expect_match(both$summary_text, "^We found no scales and no experimental tasks in the shared data\\..*Not searched for scales or experimental tasks, because of the very many columns: a.csv\\.$")
  expect_true(all(.scale_task_advice() %in% both$report))
})

test_that("FAIR_repo() writes the codebook's labels of all columns of a wide table", {
  llm_use(FALSE)
  set.seed(1)
  withr::local_options(metacheck.data_max_cols = 20)
  x <- cbind(id = 1:40, wide_numbers(60, "item_%d"))
  # (item_1, which is not described, has two labels: neither is written)
  d <- wide_folder(a.csv = x, codebook.csv = data.frame(
    variable = c(names(x), "item_1"), label = c(paste("Label of", names(x)), "Something else")))
  out <- file.path(withr::local_tempdir(), "out")
  suppressMessages(FAIR_repo(d, output_dir = out))
  vars <- jsonlite::fromJSON(file.path(out, "dataset_description.json"), simplifyVector = FALSE)$variableMeasured
  label <- vapply(vars, function(v) v$description %||% "", "")
  name <- vapply(vars, function(v) v$name, "")
  expect_length(label, 61)
  expect_equal(label, ifelse(name == "item_1", "", paste("Label of", name)))
  expect_true(any(grepl("... and 41 more variables", readLines(file.path(out, "README.md")), fixed = TRUE)))
})

test_that("the names of a table are split into words once, not once for each coordinate", {
  llm_use(FALSE)
  set.seed(1)
  split_name <- .pii_split_name
  n_split <- 0
  local_mocked_bindings(.pii_split_name = function(x) {
    n_split <<- n_split + 1
    split_name(x)
  })
  x <- cbind(wide_numbers(40, "lat_%d", values = runif(1600, 1, 80)), wide_numbers(40, "lon_%d", values = runif(1600, 1, 80)))
  mo <- wide_check(wide_folder(track.csv = x))
  expect_setequal(mo$findings$column[mo$findings$check == "Geographic coordinates"], names(x))
  expect_lt(n_split, 10 * ncol(x))
})
