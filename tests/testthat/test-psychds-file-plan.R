test_that("psychds_file_plan takes a missing name from the path and excludes a file with neither (U113)", {
  # a missing name became the target "unknown/NA"; no file_name column stopped
  s <- data.frame(paper_id = "p", file_name = c("data.csv", NA, NA),
                  file_path = c("data/data.csv", "code/analysis.R", NA),
                  file_type = c("data", "code", "data"), data_type = NA)
  plan <- psychds_file_plan(s, FALSE)$table
  expect_equal(plan$file_name[2], "analysis.R")
  expect_equal(plan$status[3], "excluded")
  s$file_name <- NULL
  expect_equal(nrow(psychds_file_plan(s, FALSE)$table), 3)
})

test_that("psychds_check draws its tree when a file has neither name nor path (K-7)", {
  # the module's helpers are not in the package, so the module is read into an environment
  mod <- new.env(parent = asNamespace("metacheck"))
  sys.source(module_find("psychds_check"), envir = mod)
  nodes <- data.frame(path = c("data/a.csv", NA, "", "README"),
                      status = c("present", "present", "present", "missing"), note = "")
  # stopped with "subscript out of bounds"
  tree <- mod$psychds_tree_html(nodes)
  expect_match(tree, "a.csv", fixed = TRUE)
  expect_match(tree, "README", fixed = TRUE)
  expect_equal(mod$psychds_tree_html(nodes[2:3, ]), "")
})

test_that("psychds_check returns the plan of psychds_file_plan(), with a missing file name taken from the path (K-14)", {
  withr::local_options(metacheck.llm.use = FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  utils::write.csv(data.frame(id = 1:5, x = 1:5), file.path(d, "data", "s1.csv"), row.names = FALSE)
  writeLines("x <- 1", file.path(d, "analysis.R"))
  dc <- suppressWarnings(module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE))
  i <- which(dc$structure$file_name == "analysis.R")
  dc$structure$file_name[i] <- NA
  mo <- suppressWarnings(module_run(dc, "psychds_check"))
  # the module built the table a second time, with the name still missing
  expect_equal(mo$table$file_name[i], "analysis.R")
  expect_equal(mo$table, psychds_file_plan(dc$structure, dc$group_no_evidence)$table)
})

test_that("psychds_file_plan puts a README in a subfolder in documentation/, named after the folder", {
  # every README went to the top, where they replaced each other
  s <- data.frame(file_name = c("README", "README", "README.md", "README", "README"),
                  file_path = c("README", "nest-1/README", "Archive of OSF Storage/README.md",
                                "data.zip.contents/README", "data.zip/README"),
                  data_type = "documentation", doc_role = "readme", group = NA_character_)
  tb <- psychds_file_plan(s)$table
  expect_equal(tb$target_path, c("README", "documentation/nest-1_README",
                                 "documentation/Archive-of-OSF-Storage_README.md",
                                 "README", "README"))
})

test_that("psychds_file_plan keeps a script's folders below the folder the scripts share", {
  # put flat in analysis/, two default.py collided and Python's imports broke
  s <- data.frame(file_name = c("a.R", "helpers.py", "default.py", "default.py", "b.R"),
                  file_path = c("Code/a.R", "Code/utils/helpers.py", "Code/x/default.py",
                                "Code/y/default.py", "data.zip/Code/b.R"),
                  data_type = "code", group = NA_character_)
  tb <- psychds_file_plan(s)$table
  expect_equal(tb$target_path, c("analysis/a.R", "analysis/utils/helpers.py",
                                 "analysis/x/default.py", "analysis/y/default.py",
                                 "analysis/b.R"))
  # one script in a folder of its own goes straight to analysis/
  one <- data.frame(file_name = "analysis.R", file_path = "Code/analysis.R",
                    data_type = "code", group = NA_character_)
  expect_equal(psychds_file_plan(one)$table$target_path, "analysis/analysis.R")
})

test_that("psychds_file_plan keeps a README about one file under its own name", {
  # README_for_a.txt and README_for_b.txt became README.txt and README_2.txt
  s <- data.frame(file_name = c("README_for_a.txt", "README_for_b.txt", "a.csv"),
                  file_path = c("README_for_a.txt", "README_for_b.txt", "a.csv"),
                  data_type = c("documentation", "documentation", "data"),
                  doc_role = c("readme", "readme", NA), group = NA_character_)
  expect_equal(psychds_file_plan(s)$table$target_path,
               c("documentation/README_for_a.txt", "documentation/README_for_b.txt",
                 "data/study-a_data.csv"))
  # next to a plain README, which is the main one
  s2 <- rbind(s, data.frame(file_name = "README.md", file_path = "README.md",
                            data_type = "documentation", doc_role = "readme",
                            group = NA_character_))
  expect_equal(psychds_file_plan(s2)$table$target_path[c(1, 4)],
               c("documentation/README_for_a.txt", "README.md"))
  # the only README is the main one, whatever its name
  s3 <- s[-2, ]
  expect_equal(psychds_file_plan(s3)$table$target_path[1], "README.txt")
})

test_that("psychds_file_plan ignores a top folder that holds every file, and keeps data folders", {
  s <- data.frame(file_name = c("README.md", "a.R", "x.csv", "x.csv"),
                  file_path = c("repo-1a2b/README.md", "repo-1a2b/Code/a.R",
                                "repo-1a2b/Data/lb/x.csv", "repo-1a2b/Data/ub/x.csv"),
                  data_type = c("documentation", "code", "data", "data"),
                  doc_role = c("readme", NA, NA, NA), group = NA_character_)
  tb <- psychds_file_plan(s)$table
  expect_equal(tb$target_path, c("README.md", "analysis/a.R",
                                 "data/lb/study-x_data.csv", "data/ub/study-x_data.csv"))
})

test_that("psychds_file_plan leaves correctly placed files and valid data names alone (U112)", {
  # data/eeg.npy was told to move to itself, and study-a_data.csv was renamed
  # data/study-studyadata_data.csv
  s <- data.frame(file_name = c("data/eeg.npy", "data/study-a_data.csv", "raw.csv"),
                  file_path = c("data/eeg.npy", "data/study-a_data.csv", "raw.csv"),
                  data_type = "data", group = NA_character_)
  tb <- psychds_file_plan(s)$table
  expect_equal(tb$status, c("present", "present", "move"))
  expect_equal(tb$target_path[2], "data/study-a_data.csv")
})

test_that("psychds_check gives each paper of a list its own row and report section (U113)", {
  # checked together, the first paper got the one summary row and the
  # others 0 through na_replace
  llm_use(FALSE)
  pa <- test_paper("a"); pa$paper_id <- "A"
  pb <- test_paper("b"); pb$paper_id <- "B"
  structure_df <- data.frame(
    paper_id = c("A", "A", "B", "B", "B"),
    file_name = c("raw.csv", "README.md", "data/study-x_data.csv", "dataset_description.json", "README.md"),
    file_path = c("raw.csv", "README.md", "data/study-x_data.csv", "dataset_description.json", "README.md"),
    data_type = c("data", "documentation", "data", "documentation", "documentation"),
    doc_role = c(NA, "readme", NA, NA, "readme"),
    group = NA_character_)
  columns_df <- data.frame(paper_id = c("A", "B"), source_file = c("raw.csv", "data/study-x_data.csv"),
                           column_name = "x")
  fake <- structure(list(module = "data_check", table = columns_df, paper = paperlist(pa, pb),
                         summary_table = data.frame(paper_id = c("A", "B")),
                         structure = structure_df),
                    class = "metacheck_module_output")
  mo <- module_run(fake, "psychds_check")
  # A misses dataset_description.json and a data file under data/ (raw.csv is at
  # the top: any data file met that item before #695, point 33)
  expect_equal(mo$summary_table$required_missing, c(2, 0))
  expect_equal(sum(grepl("^#### Paper ", unlist(mo$report))), 2)
})

test_that("psychds_check's data/ item needs a data file under data/ (#695, point 33)", {
  llm_use(FALSE)
  p <- test_paper("a")
  run <- function(paths) {
    s <- data.frame(paper_id = p$paper_id, file_name = basename(paths), file_path = paths,
                    data_type = "data", doc_role = NA_character_, group = NA_character_)
    fake <- structure(list(module = "data_check", paper = p, structure = s,
                           table = data.frame(paper_id = p$paper_id, source_file = paths[1], column_name = "x"),
                           summary_table = data.frame(paper_id = p$paper_id)),
                      class = "metacheck_module_output")
    # dataset_description.json is missing in each, so 1 is all items but that
    module_run(fake, "psychds_check")$summary_table$required_missing
  }
  expect_equal(run("raw.csv"), 2)
  expect_equal(run("data/raw.csv"), 1)
  expect_equal(run("project-v1/data/raw.csv"), 1)
  expect_equal(run("a/b/data/raw.csv"), 2)
})

test_that("psychds_file_plan gives targets every operating system can write (#557)", {
  s <- data.frame(paper_id = "p", file_name = c("code.R", "PTHR1:SF7"),
                  file_path = c("Title: a subtitle/code.R", "Title: a subtitle/PTHR1:SF7"),
                  file_type = c("code", "other"), data_type = c("code", "documentation"))
  plan <- psychds_file_plan(s, FALSE)$table
  expect_false(any(grepl("[:*?\"<>|]", plan$target_path)))
})

test_that("psychds_file_plan leaves dataset_description.json and renv.lock at the top", {
  # the repository's own description went to data/ and renv.lock to analysis/
  paths <- c("dataset_description.json", "renv.lock", "raw.csv", "analysis.R",
             "old/dataset_description.json")
  s <- data.frame(paper_id = "p", file_name = basename(paths), file_path = paths,
                  data_type = c("data", "code", "data", "code", "data"))
  plan <- psychds_file_plan(s, FALSE)$table
  expect_equal(plan$target_path[1:2], c("dataset_description.json", "renv.lock"))
  expect_equal(plan$status[1:2], c("present", "present"))
  expect_false(any(plan$convert[1:2]))
  # one in a subfolder is not the dataset's own, and is placed as before
  expect_equal(plan$target_path[5], "data/old/dataset_description.json")
  # the other files are placed as they are without those two
  rest <- psychds_file_plan(s[3:4, ], FALSE)$table
  expect_equal(plan$target_path[3:4], rest$target_path)
})
