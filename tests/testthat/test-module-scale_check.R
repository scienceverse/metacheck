# Module tests for scale_check: it reports the scales codebook_check finds
# (extract_scales), and only when the data hold something that could be a scale.

.sc <- asNamespace("metacheck")

# a data file with seven items of one scale (named with a shared start and
# the item number, answered on five points, correlated)
sc_items <- function(d, n = 60) {
  set.seed(11)
  trait <- stats::rnorm(n)
  items <- lapply(1:7, function(i) pmin(5, pmax(1, round(3 + trait + stats::rnorm(n, sd = 0.7)))))
  names(items) <- paste0("dass_", 1:7)
  utils::write.csv(cbind(data.frame(id = seq_len(n)), as.data.frame(items)),
                   file.path(d, "data", "survey.csv"), row.names = FALSE)
}
sc_run <- function(d, modules, codebook = list(), scale = list(), paper = test_paper("x")) {
  report_module_run(paper, modules,
                    args = list(data_check = list(local_path = d, local_only = TRUE),
                                codebook_check = codebook, scale_check = scale))
}

test_that("scale_check reports the scales codebook_check found before it", {
  llm_use(FALSE)
  d <- cbc_dir("scale_chain")
  sc_items(d)
  ops <- sc_run(d, c("data_check", "codebook_check", "scale_check"),
                codebook = list(extract_scales = TRUE, scale_report = FALSE))
  cc <- ops$codebook_check
  sc <- ops$scale_check
  # the scales are reported once, by scale_check
  expect_false(any(grepl("#### Scales", cc$report, fixed = TRUE)))
  expect_match(paste(sc$report, collapse = "\n"), "#### Scales", fixed = TRUE)
  expect_true(nrow(sc$table) >= 1)
  expect_true("dass" %in% tolower(sc$table$abbreviation))
  expect_identical(sc$scales_osd, cc$scales_osd)
  expect_true(length(sc$scales_osd) >= 1)
  expect_true(sc$traffic_light %in% c("green", "yellow"))
  expect_equal(sc$summary_table$scales_n, nrow(sc$table))
})

test_that("codebook_check reports the scales itself unless scale_report is FALSE", {
  llm_use(FALSE)
  d <- cbc_dir("scale_default")
  sc_items(d)
  cc <- cbc_run(d, extract_scales = TRUE)
  expect_match(paste(cc$report, collapse = "\n"), "#### Scales", fixed = TRUE)
  expect_true(cc$scales_extracted)
  expect_false(cbc_run(d)$scales_extracted)
})

test_that("scale_check runs codebook_check itself when it did not find scales before", {
  llm_use(FALSE)
  d <- cbc_dir("scale_alone")
  sc_items(d)
  p <- test_paper("x")
  chain <- sc_run(d, c("data_check", "codebook_check", "scale_check"), paper = p,
                  codebook = list(extract_scales = TRUE, scale_report = FALSE))$scale_check
  # codebook_check ran without the scale steps: its results cannot be used
  after <- sc_run(d, c("data_check", "codebook_check", "scale_check"), paper = p,
                  scale = list(local_path = d, local_only = TRUE))$scale_check
  alone <- sc_run(d, "scale_check", paper = p, scale = list(local_path = d, local_only = TRUE))$scale_check
  expect_equal(after$table, chain$table)
  expect_equal(alone$table, chain$table)
  expect_equal(alone$traffic_light, chain$traffic_light)
})

test_that("a set without a name gets the advice on what helps to find and name it", {
  llm_use(FALSE)
  d <- cbc_dir("scale_advice")
  sc_items(d)
  # items whose shared start names no instrument
  f <- file.path(d, "data", "survey.csv")
  x <- utils::read.csv(f)
  names(x) <- sub("^dass_", "xq_", names(x))
  utils::write.csv(x, f, row.names = FALSE)
  sc <- sc_run(d, c("data_check", "codebook_check", "scale_check"),
               codebook = list(extract_scales = TRUE, scale_report = FALSE))$scale_check
  txt <- paste(sc$report, collapse = "\n")
  expect_match(txt, "find and name these scales", fixed = TRUE)
  expect_match(txt, "Number the items, with one shared start", fixed = TRUE)
  expect_match(txt, "Share the script that scores the scales", fixed = TRUE)
  expect_match(txt, "Mark measurement occasions", fixed = TRUE)
  expect_false(grepl("number of items", txt, fixed = TRUE))
})

test_that("scale_check gives general advice when the data hold no scale and no task", {
  llm_use(FALSE)
  d <- cbc_dir("scale_none")
  set.seed(5)
  utils::write.csv(data.frame(id = 1:30, height = round(stats::rnorm(30, 170, 10)),
                              age = sample(18:70, 30, replace = TRUE)),
                   file.path(d, "data", "body.csv"), row.names = FALSE)
  sc <- sc_run(d, c("data_check", "codebook_check", "scale_check"),
               codebook = list(extract_scales = TRUE, scale_report = FALSE))$scale_check
  expect_equal(sc$traffic_light, "info")
  expect_equal(nrow(sc$table), 0)
  expect_false(any(grepl("#### Scales", sc$report, fixed = TRUE)))
  expect_match(sc$summary_text, "no scales and no experimental tasks", fixed = TRUE)
  expect_equal(sc$report, .sc$.scale_task_advice())
  # the same when the module runs codebook_check itself
  alone <- sc_run(d, "scale_check", scale = list(local_path = d, local_only = TRUE))$scale_check
  expect_equal(alone$report, .sc$.scale_task_advice())
  # nothing when a file has the columns of a task (codebook_check reports it)
  d <- cbc_dir("scale_task")
  utils::write.csv(data.frame(id = 1:30, rt_ms = round(stats::runif(30, 300, 900)),
                              age = sample(18:70, 30, replace = TRUE)),
                   file.path(d, "data", "task.csv"), row.names = FALSE)
  task <- sc_run(d, c("data_check", "codebook_check", "scale_check"),
                 codebook = list(extract_scales = TRUE, scale_report = FALSE))$scale_check
  expect_equal(task$traffic_light, "na")
  expect_length(task$report, 0)
  # and nothing without any data
  e <- cbc_dir("scale_empty")
  none <- sc_run(e, c("data_check", "codebook_check", "scale_check"),
                 codebook = list(extract_scales = TRUE, scale_report = FALSE))$scale_check
  expect_equal(none$traffic_light, "na")
  expect_length(none$report, 0)
})

test_that(".scale_check_result is yellow for what could be a scale but is not recognised", {
  groups <- data.frame(source_file = "s.csv", prefix = c("dass", "q"), n_columns = c(7L, 6L),
                       scale = c("Depression Anxiety Stress Scales", NA),
                       confidence = c("high", NA), scale_source = c("dictionary", NA))
  groups$columns <- list(paste0("dass_", 1:7), paste0("q", 1:6))
  none <- .sc$.scale_unassigned_items(NULL, NULL)

  both <- .sc$.scale_check_result(test_paper("x"), list(scale_groups = groups, scale_unassigned = none))
  expect_equal(both$traffic_light, "yellow")
  expect_equal(both$table$recognised, c(TRUE, FALSE))
  expect_match(both$summary_text, "1 set of columns that we could not name", fixed = TRUE)
  expect_equal(both$summary_table$scales_not_recognised_n, 1)

  named <- .sc$.scale_check_result(test_paper("x"), list(scale_groups = groups[1, ], scale_unassigned = none))
  expect_equal(named$traffic_light, "green")

  # a name of low confidence, and a file with rating columns in no scale
  groups$confidence[1] <- "low"
  unsure <- .sc$.scale_check_result(test_paper("x"), list(scale_groups = groups[1, ], scale_unassigned = none))
  expect_equal(unsure$traffic_light, "yellow")
  left <- data.frame(source_file = "s.csv", n = 6L)
  left$columns <- list(paste0("v", 1:6))
  loose <- .sc$.scale_check_result(test_paper("x"), list(scale_groups = NULL, scale_unassigned = left))
  expect_equal(loose$traffic_light, "yellow")
  expect_match(loose$summary_text, "1 file with rating columns in no scale", fixed = TRUE)

  expect_equal(.sc$.scale_check_result(test_paper("x"), list())$traffic_light, "na")
  expect_error(.sc$.scale_check_result(bad_arg, list()))
  expect_error(module_run(test_paper("x"), "scale_check", scale_method = "bad_arg"))
})

test_that("the report counts as matched only scales named from the paper or the dictionary (#859)", {
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "data"))
  withr::local_seed(1)
  n <- 200; f1 <- stats::rnorm(n); f2 <- stats::rnorm(n)
  item <- function(f, k) pmin(k, pmax(1, round((k + 1) / 2 + f + stats::rnorm(n, sd = 0.8))))
  d <- data.frame(id = sprintf("p%03d", 1:n), age = sample(18:65, n, TRUE))
  for (i in 1:5) d[[paste0("SWLS_", i)]] <- item(f1, 7)
  for (i in 1:6) d[[paste0("belong_", i)]] <- item(f2, 5)
  utils::write.csv(d, file.path(repo, "data", "survey.csv"), row.names = FALSE)
  paper <- test_paper("Participants completed the Satisfaction With Life Scale (SWLS) and six items on belonging.")
  mo <- module_run(paper, "scale_check", local_path = repo, local_only = TRUE)
  expect_equal(mo$table$scale_source[mo$table$abbreviation == "belong"], "column_names")
  expect_match(paste(mo$report, collapse = " "), "look like scales; 1 was matched to a named instrument", fixed = TRUE)
})

test_that("a set named after what it measures is a topic, not a named instrument (#850)", {
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "data"))
  withr::local_seed(2)
  n <- 200; f1 <- stats::rnorm(n); f2 <- stats::rnorm(n)
  item <- function(f, k) pmin(k, pmax(1, round((k + 1) / 2 + f + stats::rnorm(n, sd = 0.8))))
  d <- data.frame(id = sprintf("p%03d", 1:n))
  for (i in 1:5) d[[paste0("SWLS_", i)]] <- item(f1, 7)
  for (i in 1:6) d[[paste0("ai_", i)]] <- item(f2, 5)
  utils::write.csv(d, file.path(repo, "data", "survey.csv"), row.names = FALSE)
  paper <- test_paper(paste("Participants completed the Satisfaction With Life Scale (SWLS) and",
                            "six items on their trust in artificial intelligence (AI)."))
  llm_use(FALSE)
  mo <- module_run(paper, "scale_check", local_path = repo, local_only = TRUE)
  ai <- mo$table$abbreviation == "ai"
  expect_equal(mo$table$scale[ai], "artificial intelligence")
  expect_equal(mo$table$scale_source[ai], "topic")
  expect_false(mo$table$recognised[ai])
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "1 scale named after what it measures, not after an instrument", fixed = TRUE)
  expect_match(paste(mo$report, collapse = " "), "look like scales; 1 was matched to a named instrument", fixed = TRUE)
  src <- vapply(mo$scales_osd, function(o) o[["_metacheck"]]$scale_source, "")
  name <- vapply(mo$scales_osd, function(o) o$definition$scale_info$name, "")
  expect_equal(src[name == "artificial intelligence"], "topic")
})

test_that(".scale_check_result advises only for data without scales and without task files", {
  cols <- data.frame(column_name = c("id", "height"))
  none <- .sc$.scale_unassigned_items(NULL, NULL)
  res <- function(...) .sc$.scale_check_result(test_paper("x"), list(scale_unassigned = none, ...))
  advice <- .sc$.scale_task_advice()
  expect_true(all(c("`rt`", "`correct`", "`DASS_1`") %in% unlist(regmatches(advice, gregexpr("`[^`]+`", advice)))))

  plain <- res(table = cols, task_files_n = 0L)
  expect_equal(plain$traffic_light, "info")
  expect_equal(plain$report, advice)
  # a file with the columns of a task: no advice
  task <- res(table = cols, task_files_n = 1L)
  expect_equal(task$traffic_light, "na")
  expect_length(task$report, 0)
  # no columns at all: no advice
  empty <- res(table = cols[0, , drop = FALSE])
  expect_equal(empty$traffic_light, "na")
  # a scale was found: its report, without the general advice
  groups <- data.frame(source_file = "s.csv", prefix = "dass", n_columns = 7L,
                       scale = "Depression Anxiety Stress Scales", confidence = "high", scale_source = "dictionary")
  groups$columns <- list(paste0("dass_", 1:7))
  found <- res(scale_groups = groups, table = cols)
  expect_equal(found$traffic_light, "green")
  expect_false(any(grepl("Making scales and tasks findable", found$report, fixed = TRUE)))
})

test_that("report_module_run() has codebook_check find the scales that scale_check reports", {
  both <- c("data_check", "codebook_check", "scale_check")
  set <- .sc$.scale_check_args(both, list(data_check = list(local_only = TRUE)))
  expect_equal(set$codebook_check, list(extract_scales = TRUE, scale_report = FALSE))
  expect_equal(set$data_check, list(local_only = TRUE))
  # the caller's other arguments are kept, and a value given for extract_scales decides
  kept <- .sc$.scale_check_args(both, list(codebook_check = list(local_path = "x")))
  expect_equal(kept$codebook_check, list(extract_scales = TRUE, scale_report = FALSE, local_path = "x"))
  own <- list(codebook_check = list(extract_scales = FALSE))
  expect_equal(.sc$.scale_check_args(both, own), own)
  # nothing is set without both modules, or when scale_check comes first
  expect_equal(.sc$.scale_check_args("codebook_check", list()), list())
  expect_equal(.sc$.scale_check_args("scale_check", list()), list())
  expect_equal(.sc$.scale_check_args(rev(both), list()), list())
  # the default modules of report() hold the three, in this order
  defaults <- eval(formals(report)$modules)
  expect_equal(defaults[match("data_check", defaults) + 0:2], both)
})

test_that("a name the language model made up is no named instrument (#859)", {
  groups <- data.frame(source_file = "s.csv", prefix = "q", n_columns = 6L, scale = "Attitudes to Trains",
                       confidence = "high", scale_source = "self_generated")
  groups$columns <- list(paste0("q", 1:6))
  made <- .sc$.scale_check_result(test_paper("x"), list(scale_groups = groups))
  expect_equal(made$traffic_light, "yellow")
  expect_false(made$table$recognised)
  expect_match(made$summary_text, "1 scale named by the language model, not from the paper", fixed = TRUE)
  groups$scale_source <- "manuscript"
  expect_equal(.sc$.scale_check_result(test_paper("x"), list(scale_groups = groups))$traffic_light, "green")
})

test_that("a score without item columns and with an uncertain name is told once", {
  groups <- data.frame(source_file = "s.csv", prefix = "Depression", n_columns = 3L, scale = "Depression",
                       confidence = "low", scale_source = "column_names", totals_only = TRUE)
  groups$columns <- list(paste0("Depression_", 1:3))
  res <- .sc$.scale_check_result(test_paper("x"), list(scale_groups = groups))
  expect_equal(res$traffic_light, "yellow")
  expect_match(res$summary_text, "recognised as one: 1 score without item columns.", fixed = TRUE)
})

test_that("in a list of papers, each scale and task belongs to the paper of its data", {
  papers <- paperlist(test_paper("x"), test_paper("y"))
  ids <- paper_id(papers)
  groups <- data.frame(source_file = "b.csv", prefix = "dass", n_columns = 7L, scale = "Depression Anxiety Stress Scales",
                       confidence = "high", scale_source = "dictionary")
  groups$columns <- list(paste0("dass_", 1:7))
  left <- data.frame(source_file = "a.csv", n = 6L)
  left$columns <- list(paste0("v", 1:6))
  res <- .sc$.scale_check_result(papers, list(
    scale_groups = groups, scale_unassigned = left,
    table = data.frame(paper_id = ids, source_file = c("a.csv", "b.csv"), column_name = c("v1", "dass_1")),
    tasks = data.frame(paper_id = ids[c(1, 2, 2)]), task_problems_n = 1L,
    task_feedback = data.frame(kind = c("no name", "same trials"), task = c(3L, 1L), files = "t.csv")))
  expect_equal(res$table$paper_id, ids[2])
  st <- res$summary_table
  expect_equal(st$paper_id, ids)
  expect_equal(st$scales_recognised_n, c(0, 1))
  expect_equal(st$rating_files_no_scale_n, c(1, 0))
  expect_equal(st$tasks_n, c(1, 2))
  expect_equal(st$task_naming_findings_n, c(0, 1))
})
