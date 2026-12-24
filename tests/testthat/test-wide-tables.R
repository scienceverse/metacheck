# Tables with a great many columns, which data_check describes only in outline
# (#908)

test_that("data_check outlines tables above metacheck.data_max_cols while keeping PII, coordinates and demographics (#908)", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(11)
  n <- 40L
  wide <- as.data.frame(matrix(round(rnorm(n * 51L), 2), nrow = n))
  names(wide) <- sprintf("ch%04d", seq_len(51L))
  wide <- cbind(
    data.frame(
      id = sprintf("p%02d", seq_len(n)),
      email = sprintf("person%d@uni.edu", seq_len(n)),
      latitude = round(runif(n, 51, 52), 4),
      longitude = round(runif(n, 4, 5), 4),
      age = sample(20:60, n, TRUE),
      gender = rep(c("Male", "Female"), length.out = n),
      phone_dev = rep(c("iPhone", "Android"), length.out = n),
      phone_num = sprintf("+31 6 %08d", seq_len(n)),
      stringsAsFactors = FALSE
    ),
    wide,
    data.frame(email_dup = rep(NA_character_, n), stringsAsFactors = FALSE)
  )
  # Give the trailing column the same name "email" to check duplicate-name retention
  hdr <- sub("email_dup$", "email", paste(names(wide), collapse = ","))
  body <- apply(wide, 1, function(r) paste(ifelse(is.na(r), "", r), collapse = ","))
  writeLines(c(hdr, body), file.path(d, "data", "wide_eeg.csv"))
  all_wide_names <- strsplit(hdr, ",", fixed = TRUE)[[1]]

  small <- data.frame(id = seq_len(n), age = sample(20:60, n, TRUE),
                      rt = round(rnorm(n, 520, 60)), cond = rep(c("c1", "c2"), length.out = n),
                      stringsAsFactors = FALSE)
  utils::write.csv(small, file.path(d, "data", "small.csv"), row.names = FALSE)

  paper <- test_paper("p_wide")
  withr::with_options(list(metacheck.data_max_cols = 20), {
    mo <- suppressMessages(module_run(paper, "data_check", local_path = d, local_only = TRUE))

    # Wide file is described in outline; small file stays untouched
    wide_rows <- mo$table[mo$table$source_file == "wide_eeg.csv", , drop = FALSE]
    small_rows <- mo$table[mo$table$source_file == "small.csv", , drop = FALSE]
    expect_lte(nrow(wide_rows), 20L)
    expect_true(all(c("id", "ch0051") %in% wide_rows$column_name))
    expect_true(all(wide_rows$table_kind == "outline only"))
    expect_equal(ncol(mo$previews[["wide_eeg.csv"]]), nrow(wide_rows))
    expect_equal(nrow(small_rows), 4L)
    expect_false(any(small_rows$table_kind %in% "outline only"))

    # All column names are kept in the result, and report/summary explain how to raise the limit
    expect_equal(nrow(mo$outlined_tables), 1L)
    expect_equal(mo$outlined_tables$source_file, "wide_eeg.csv")
    expect_equal(mo$outlined_tables$n_cols, 60L)
    expect_identical(mo$outlined_tables$column_names[[1]], all_wide_names)
    expect_true(any(grepl("wide_eeg.csv", mo$report, fixed = TRUE)))
    expect_true(any(grepl("60", mo$report, fixed = TRUE)))
    expect_true(any(grepl("metacheck.data_max_cols", mo$report, fixed = TRUE)))
    expect_match(mo$summary_text, "wide_eeg.csv", fixed = TRUE)

    # Nothing about people is lost: PII (name + values), geo, demographics, duplicate email
    expect_equal(mo$traffic_light, "yellow")
    expect_equal(sum(wide_rows$column_name == "email"), 2L)
    expect_true("Personal info (values)" %in% mo$findings$check[mo$findings$column == "email"])
    expect_true("Personal info (column name)" %in% mo$findings$check[mo$findings$column == "email"])
    expect_true("phone_num" %in% mo$findings$column)
    expect_false("phone_dev" %in% mo$findings$column)
    expect_true(all(c("latitude", "longitude") %in%
                    mo$findings$column[mo$findings$check == "Geographic coordinates"]))
    wide_demo <- mo$demographics$column[mo$demographics$source_file == "wide_eeg.csv"]
    expect_true(all(c("age", "gender") %in% wide_demo))

    # describe_only returns the same short table and outlined_tables
    only <- suppressMessages(module_run(paper, "data_check", local_path = d,
                                        local_only = TRUE, describe_only = TRUE))
    expect_identical(only$table, mo$table)
    expect_identical(only$outlined_tables, mo$outlined_tables)
  })

  # Inf lifts the cap; invalid values fall back to default (5,000, so 60 cols stay full)
  for (opt in list(Inf, "bad")) {
    full <- withr::with_options(list(metacheck.data_max_cols = opt), {
      suppressMessages(module_run(paper, "data_check", local_path = d,
                                  local_only = TRUE, describe_only = TRUE))
    })
    expect_equal(sum(full$table$source_file == "wide_eeg.csv"), 60L)
    expect_false(any(full$table$table_kind %in% "outline only"))
  }
})

test_that("data_check preserves Qualtrics detection and demographics on outlined exports and ignores lone lat columns", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(12)
  n <- 40L
  pq <- 50L
  qcols <- as.data.frame(matrix(sample(1:5, n * pq, replace = TRUE), nrow = n))
  names(qcols) <- sprintf("Q%d_%d", rep(1:5, each = 10), rep(1:10, 5))
  qdf <- cbind(data.frame(
    StartDate = "2024-05-01 10:00:00", EndDate = "2024-05-01 10:15:00",
    Status = 0, Progress = 100, `Duration (in seconds)` = rep(900, n),
    Finished = 1, ResponseId = sprintf("R_%08d", seq_len(n)),
    age = sample(18:65, n, TRUE), gender = rep(c("Male", "Female"), length.out = n),
    check.names = FALSE, stringsAsFactors = FALSE
  ), qcols)
  hdr1 <- paste(names(qdf), collapse = ",")
  hdr2 <- paste(c("Start Date", "End Date", "Response Type", "Progress", "Duration (in seconds)",
                  "Finished", "Response ID", "Your age", "Your gender", paste("Question", seq_len(pq))), collapse = ",")
  hdr3 <- paste(sprintf('"{""ImportId"":""c%d""}"', seq_len(ncol(qdf))), collapse = ",")
  writeLines(c(hdr1, hdr2, hdr3, apply(qdf, 1, paste, collapse = ",")),
             file.path(d, "data", "qualtrics.csv"))

  # Latency columns named lat_* without any lon partner must not bypass outlining
  lat_df <- as.data.frame(matrix(round(runif(n * 50L, 250, 850)), nrow = n))
  names(lat_df) <- sprintf("lat_%03d", seq_len(50L))
  utils::write.csv(cbind(id = seq_len(n), lat_df),
                   file.path(d, "data", "lat_only.csv"), row.names = FALSE)

  withr::local_options(metacheck.data_max_cols = 25)
  mo <- suppressMessages(module_run(test_paper("p_qual"), "data_check",
                                    local_path = d, local_only = TRUE, careless = TRUE))
  q_rows <- mo$table[mo$table$source_file == "qualtrics.csv", , drop = FALSE]
  l_rows <- mo$table[mo$table$source_file == "lat_only.csv", , drop = FALSE]

  expect_lte(nrow(q_rows), 25L)
  expect_true(all(q_rows$table_kind == "outline only"))
  expect_true(all(q_rows$is_qualtrics))
  expect_equal(nrow(mo$qualtrics), 1L)
  expect_setequal(mo$demographics$column[mo$demographics$source_file == "qualtrics.csv"],
                  c("age", "gender"))
  expect_equal(length(mo$outlined_tables$column_names[[which(mo$outlined_tables$source_file == "qualtrics.csv")]]),
               ncol(qdf))

  expect_lte(nrow(l_rows), 25L)
  expect_true(all(l_rows$table_kind == "outline only"))
  expect_false(any(mo$findings$source_file == "lat_only.csv" &
                   mo$findings$check == "Geographic coordinates"))
})

test_that("data_check outlines a table above the default 5,000-column limit", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  n <- 10L
  p <- 5005L
  hdr <- paste(c("id", "email", "age", sprintf("px_%04d", seq_len(p - 3L))), collapse = ",")
  vals <- paste(rep(1L, p - 3L), collapse = ",")
  rows <- sprintf("%d,u%d@uni.edu,%d,%s", seq_len(n), seq_len(n), 20L + seq_len(n), vals)
  writeLines(c(hdr, rows), file.path(d, "data", "wide5005.csv"))

  mo <- suppressMessages(module_run(test_paper("p_5005"), "data_check",
                                    local_path = d, local_only = TRUE))
  # 2 name-flagged columns (email, age) + 100 evenly spread others
  expect_equal(nrow(mo$table), 102L)
  expect_true(all(mo$table$table_kind == "outline only"))
  expect_equal(mo$outlined_tables$n_cols, p)
  expect_equal(length(mo$outlined_tables$column_names[[1]]), p)
  expect_true("email" %in% mo$findings$column)
  expect_true("age" %in% mo$demographics$column)
})

test_that("codebook_check, scale_check and RO-Crate stay short and do not treat outlined columns as scales or batteries", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(19)
  n <- 40L
  px <- as.data.frame(matrix(sample(1:5, n * 38L, replace = TRUE), nrow = n))
  names(px) <- sprintf("px_%03d", seq_len(38L))
  utils::write.csv(cbind(data.frame(id = sprintf("s%02d", seq_len(n)),
                                    cond = rep(c("ctrl", "exp"), length.out = n)), px),
                   file.path(d, "data", "pixels.csv"), row.names = FALSE)

  ans <- c("Strongly disagree", "Disagree", "Neither", "Agree", "Strongly agree")
  bat <- as.data.frame(matrix(sample(ans, n * 39L, replace = TRUE), nrow = n), stringsAsFactors = FALSE)
  names(bat) <- sprintf("att_%03d", seq_len(39L))
  utils::write.csv(cbind(data.frame(id = sprintf("s%02d", seq_len(n))), bat),
                   file.path(d, "data", "battery.csv"), row.names = FALSE)

  withr::local_options(metacheck.data_max_cols = 15)
  ops <- suppressMessages(report_module_run(
    test_paper("p_px"),
    c("repo_check", "data_check", "codebook_check", "scale_check"),
    args = list(
      repo_check = list(local_path = d, local_only = TRUE),
      data_check = list(local_only = TRUE),
      codebook_check = list(local_only = TRUE, extract_scales = TRUE, scale_report = FALSE),
      scale_check = list(local_only = TRUE)
    )
  ))
  expect_lte(nrow(ops$data_check$table), 30L)
  expect_false(any(ops$data_check$table$concept %in% "likert"))
  expect_true(all(is.na(ops$data_check$table$answer_set)))
  expect_lte(nrow(ops$codebook_check$table), 30L)
  expect_true(any(grepl("pixels.csv", ops$codebook_check$report, fixed = TRUE)))
  expect_match(ops$codebook_check$summary_text, "pixels.csv have very many columns", fixed = TRUE)
  expect_equal(nrow(ops$scale_check$table), 0L)
  expect_equal(nrow(ops$scale_check$scale_unassigned), 0L)
  expect_true(any(grepl("pixels.csv", ops$scale_check$report, fixed = TRUE)))

  out_crate <- withr::local_tempdir()
  cpath <- repo_file_metadata(d, out_crate, scales = TRUE, quiet = TRUE)
  graph <- jsonlite::fromJSON(cpath, simplifyVector = FALSE)[["@graph"]]
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), graph)
  scales_e <- Filter(function(e) identical(e[["@type"]], "metacheck:Scale"), graph)
  files_e <- Filter(function(e) identical(e[["@id"]], "data/pixels.csv"), graph)
  expect_lte(length(vars), 30L)
  expect_length(scales_e, 0L)
  expect_equal(files_e[[1]][["metacheck:tableKind"]], "outline only")
})

test_that("a table described only in outline is judged by all its columns", {
  llm_use(FALSE)
  n <- 40L
  set.seed(7)
  check <- function(...) {
    d <- withr::local_tempdir()
    dir.create(file.path(d, "data"))
    tables <- list(...)
    for (f in names(tables))
      utils::write.csv(tables[[f]], file.path(d, "data", f), row.names = FALSE)
    suppressMessages(module_run(test_paper("p"), "data_check", local_path = d, local_only = TRUE))
  }
  numbers <- function(k, name = "ch_%03d", values = rnorm(n * k))
    stats::setNames(as.data.frame(matrix(round(values, 2), nrow = n)), sprintf(name, seq_len(k)))
  withr::local_options(metacheck.data_max_cols = 20)

  # columns chosen for their names are mostly text here: the table is still a dataset
  address <- stats::setNames(as.data.frame(lapply(1:15, function(k)
    sprintf("Street %d, Apt %d, Person %d", k, seq_len(n), sample(100:999, n)))), sprintf("address_%02d", 1:15))
  mo <- check(mixed.csv = cbind(address, numbers(45)))
  expect_true(mo$structure$tabular_usable)
  expect_equal(nrow(mo$table), 20L)
  expect_equal(mo$outlined_tables$n_cols, 60L)
  expect_setequal(mo$findings$column, names(address))

  # 6 of 60 columns are personal information, not 6 of the 20 described
  email <- stats::setNames(as.data.frame(lapply(1:6, function(k)
    sprintf("u%d@uni.edu", seq_len(n)))), sprintf("email_%02d", 1:6))
  expect_equal(check(wide60.csv = cbind(email, numbers(54)))$traffic_light, "yellow")

  # not more columns than the limit, and coordinates and Qualtrics' columns
  # stay together when the names of more columns than that say something
  export <- cbind(
    data.frame(id = sprintf("p%02d", seq_len(n)), StartDate = "2024-05-01 10:00:00",
               EndDate = "2024-05-01 10:15:00", Status = 0, Progress = 100,
               LocationLatitude = round(runif(n, 51, 52), 4),
               LocationLongitude = round(runif(n, 4, 5), 4)),
    numbers(40, "age_%02d", sample(20:60, n * 40L, TRUE)))
  mo <- check(export.csv = export)
  expect_equal(nrow(mo$table), 20L)
  expect_true(all(mo$table$is_qualtrics))
  expect_equal(nrow(mo$qualtrics), 1L)
  expect_setequal(mo$findings$column[mo$findings$check == "Geographic coordinates"],
                  c("LocationLatitude", "LocationLongitude"))
  # also between more latencies ("lat_01") than that
  mo <- check(export.csv = cbind(export[1:7], numbers(30, "lat_%02d", runif(n * 30L, 300, 800))))
  expect_true(all(mo$table$is_qualtrics))
  expect_setequal(mo$findings$column[mo$findings$check == "Geographic coordinates"],
                  c("LocationLatitude", "LocationLongitude"))

  # whether a table has column names is said of all its columns, not of those described
  expect_equal(unique(check(few_names.csv = cbind(numbers(12, "email_%02d"), numbers(48, "V%d")))$table$table_kind),
               "no column names")
  expect_equal(unique(check(most_names.csv = cbind(numbers(31, "x_%02d"), numbers(29, "V%d")))$table$table_kind),
               "outline only")
})

test_that("the names of columns are read also when they are not in UTF-8 or missing", {
  expect_false(data_check_pii_geo(character(0))$problem)
  expect_false(data_check_pii_geo(NA_character_)$problem)
  expect_true(data_check_pii_geo("l\xe4nge latitude")$problem)
})

test_that("codebook_check and the RO-Crate know all columns of an outlined table", {
  skip_if_not_installed("haven")
  skip_if_not_installed("openxlsx")
  llm_use(FALSE)
  withr::local_options(metacheck.data_max_cols = 15)
  set.seed(8)
  n <- 40L
  run <- function(d) suppressMessages(report_module_run(
    test_paper("p"), c("repo_check", "data_check", "codebook_check"),
    args = list(repo_check = list(local_path = d, local_only = TRUE), data_check = list(local_only = TRUE),
                codebook_check = list(local_only = TRUE, extract_scales = TRUE, extract_tasks = TRUE))))

  # every column of the file has a label: none is "documented but unused"
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  items <- lapply(1:40, function(j) haven::labelled(sample(1:5, n, TRUE), label = paste("Item", j)))
  haven::write_sav(tibble::as_tibble(stats::setNames(items, sprintf("item_%02d", 1:40))),
                   file.path(d, "data", "survey.sav"))
  st <- run(d)$codebook_check$summary_table
  expect_equal(st$codebook_var_n, 40)
  expect_equal(st$unused_var_n, 0)

  # a wide sheet of a workbook is not read as a table of trials, another sheet is
  trials <- data.frame(participant = rep(sprintf("s%02d", 1:4), each = 20),
                       condition = rep(c("congruent", "incongruent"), length.out = 80),
                       rt = round(runif(80, 300, 900)), correct = sample(0:1, 80, TRUE, prob = c(.1, .9)))
  # (columns with names: a table of which most columns are "V1", "V2" is never read as trials)
  wide <- cbind(trials, stats::setNames(as.data.frame(matrix(round(rnorm(80 * 35L), 2), nrow = 80)), sprintf("px_%02d", 1:35)))
  book <- function(...) {
    d <- withr::local_tempdir(.local_envir = parent.frame())
    dir.create(file.path(d, "data"))
    openxlsx::write.xlsx(list(...), file.path(d, "data", "book.xlsx"))
    run(d)
  }
  ops <- book(people = data.frame(id = 1:40, score = rnorm(40)), stroop = wide)
  expect_equal(ops$data_check$outlined_tables$source_file, "book.xlsx [stroop]")
  expect_equal(NROW(ops$codebook_check$tasks), 0)
  expect_equal(NROW(book(stroop = trials, eeg = wide)$codebook_check$tasks), 1)
  expect_equal(NROW(book(stroop = wide, more = wide)$codebook_check$tasks), 0)
  withr::with_options(list(metacheck.data_max_cols = Inf),
    expect_equal(NROW(book(people = data.frame(id = 1:40, score = rnorm(40)), stroop = wide)$codebook_check$tasks), 1))
  # nor is one of many similar files, of which data_check describes a sample
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  for (k in 1:12)
    utils::write.csv(cbind(participant = sprintf("s%02d", k), wide[1:20, -1]),
                     file.path(d, "data", sprintf("stroop_s%02d.csv", k)), row.names = FALSE)
  expect_equal(NROW(run(d)$codebook_check$tasks), 0)

  # a matrix without column names has none in the RO-Crate, but their number
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  utils::write.table(matrix(round(rnorm(n * 60), 2), nrow = n), file.path(d, "data", "matrix.csv"),
                     sep = ",", row.names = FALSE, col.names = FALSE)
  utils::write.csv(as.data.frame(matrix(1:(n * 30), nrow = n, dimnames = list(NULL, sprintf("px%d", 1:30)))),
                   file.path(d, "data", "named.csv"), row.names = FALSE)
  # in a workbook, the sheets are counted together, and one sheet's number is not that of the file
  sheet <- function(k, name) stats::setNames(as.data.frame(matrix(round(rnorm(n * k), 2), nrow = n)),
                                             sprintf(name, seq_len(k)))
  openxlsx::write.xlsx(list(a = sheet(10, "V%d"), b = sheet(30, "V%d")), file.path(d, "data", "unnamed.xlsx"))
  openxlsx::write.xlsx(list(a = sheet(30, "px_a%d"), b = sheet(30, "px_b%d")), file.path(d, "data", "two.xlsx"))
  graph <- jsonlite::fromJSON(repo_file_metadata(d, withr::local_tempdir(), quiet = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  of_file <- function(id) Filter(function(e) identical(e[["@id"]], id), graph)[[1]]
  expect_equal(of_file("data/unnamed.xlsx")[["metacheck:columnCount"]], 40)
  expect_null(of_file("data/two.xlsx")[["metacheck:columnCount"]])
  expect_equal(of_file("data/two.xlsx")[["metacheck:variableCount"]], 30)
  expect_equal(of_file("data/matrix.csv")[["metacheck:tableKind"]], "no column names")
  expect_equal(of_file("data/matrix.csv")[["metacheck:columnCount"]], 60)
  expect_equal(of_file("data/named.csv")[["metacheck:tableKind"]], "outline only")
  expect_equal(of_file("data/named.csv")[["metacheck:columnCount"]], 30)
  variables <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), graph)
  expect_true(all(grepl("^px", vapply(variables, function(v) v$name, ""))))
})

test_that("the columns of an outlined table are not sent to the LLM as unmatched codebook variables", {
  skip_if_not_installed("haven")
  llm_use(FALSE)
  withr::local_options(metacheck.data_max_cols = 15)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(8)
  n <- 40L
  items <- lapply(1:120, function(j) haven::labelled(sample(1:5, n, TRUE), label = paste("Item", j)))
  haven::write_sav(tibble::as_tibble(stats::setNames(items, sprintf("item_%03d", 1:120))),
                   file.path(d, "data", "survey.sav"))
  utils::write.csv(data.frame(subj_id = 1:n, reaction_tm = rnorm(n)), file.path(d, "data", "small.csv"), row.names = FALSE)
  utils::write.csv(data.frame(variable = c("participant_id", "rt_ms"), label = c("Participant ID", "Reaction time")),
                   file.path(d, "data", "codebook.csv"), row.names = FALSE)
  ops <- suppressMessages(report_module_run(
    test_paper("p"), c("repo_check", "data_check"),
    args = list(repo_check = list(local_path = d, local_only = TRUE), data_check = list(local_only = TRUE))))

  asked <- character(0)
  local_mocked_bindings(llm = function(text, ...) {
    asked <<- c(asked, text$text)
    data.frame(matches.column_name = c("subj_id", "reaction_tm"),
               matches.codebook_variable = c("participant_id", "rt_ms"), stringsAsFactors = FALSE)
  })
  llm_use(TRUE)
  withr::defer(llm_use(FALSE))
  cb <- suppressMessages(suppressWarnings(
    module_run(ops$data_check, "codebook_check", local_only = TRUE, codebook_max_calls = 2L)))
  asked <- grep("Codebook variables (unmatched)", asked, fixed = TRUE, value = TRUE)
  expect_length(asked, 1)
  expect_no_match(asked, "item_", fixed = TRUE)
  expect_setequal(cb$table$label[cb$table$source_file == "small.csv"], c("Participant ID", "Reaction time"))
})

test_that(".reversed_items() gives the same with more columns than rows", {
  rev_fn <- .reversed_items
  eigen_ref <- function(X) {
    v <- eigen(stats::cor(X), symmetric = TRUE)$vectors[, 1]
    if (sum(v > 0) < sum(v < 0)) v <- -v
    v < 0
  }

  # Fewer columns than rows (p <= n): BFI-2 5-factor block stays exact
  set.seed(2024)
  n <- 150L; F5 <- matrix(rnorm(n * 5), n); key <- rep(c(1, -1), 30); fac <- rep(1:5, 12)
  X_bfi <- sapply(1:60, function(j) pmin(5, pmax(1, round(3 + key[j] * 0.9 * F5[, fac[j]] + rnorm(n)))))
  expect_identical(rev_fn(X_bfi), eigen_ref(X_bfi))

  # More columns than rows (p > n, odd p so positive/negative counts cannot tie)
  set.seed(42)
  n2 <- 40L; p2 <- 65L; f <- rnorm(n2)
  rev_true <- seq_len(p2) <= 20L
  X_1f <- sapply(seq_len(p2), function(j) {
    sgn <- if (rev_true[j]) -1 else 1
    pmin(5, pmax(1, round(3 + sgn * f + rnorm(n2, 0, 0.5))))
  })
  expect_identical(rev_fn(X_1f), rev_true)
  expect_identical(rev_fn(X_1f), eigen_ref(X_1f))

  X_noise <- matrix(sample(1:5, n2 * p2, replace = TRUE), nrow = n2)
  expect_identical(rev_fn(X_noise), eigen_ref(X_noise))

  # Half of the items reversed: which half counts as reversed is the sign that
  # eigen() gives, so an ordinary table keeps its result
  half <- function(p, reversed, n = 30L) {
    f <- rnorm(n)
    sapply(seq_len(p), function(j) pmin(5, pmax(1, round(3 + (if (j %in% reversed) -1 else 1) * f + rnorm(n, 0, 0.7)))))
  }
  for (seed in 1:12) {
    set.seed(seed)
    X_half <- half(40L, sample(40L, 20L))
    expect_identical(rev_fn(X_half), eigen_ref(X_half))
  }
  # a long block, for which the vector comes from svd(): the first item is not reversed
  for (seed in 1:12) {
    set.seed(seed)
    expect_identical(rev_fn(half(600L, seq(2, 600, 2))), rep(c(FALSE, TRUE), 300))
  }
})
