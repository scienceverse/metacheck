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

# psychds_check on the given files, as data_check would have found them
check_paths <- function(paths, type = NA, role = NA, group = NA, repo = "r", columns = 1L,
                        location = "x", labels = NULL, extra = list(), prev = list()) {
  p <- test_paper("a")
  s <- data.frame(paper_id = p$paper_id, file_name = basename(paths), file_path = paths, repo_url = repo,
                  file_location = location, data_type = type, doc_role = role, group = group)
  if (all(is.na(type))) s$data_type <- ifelse(grepl("\\.(csv|xlsx)$", paths), "data", "documentation")
  s$doc_role[grepl("^readme", s$file_name, ignore.case = TRUE)] <- "readme"
  cols <- data.frame(paper_id = rep(p$paper_id, columns), source_file = rep(paths[1], columns),
                     column_name = rep("x", columns))
  fake <- structure(c(list(module = "data_check", paper = p, structure = s, table = cols,
                           summary_table = data.frame(paper_id = p$paper_id)), extra),
                    class = "metacheck_module_output")
  if (!is.null(labels)) prev$codebook_check <- list(table = labels)
  fake$prev_outputs <- prev
  mo <- module_run(fake, "psychds_check")
  mo$text <- paste(mo$report, collapse = "\n")
  mo
}
item <- function(mo, name) {
  if (grepl(paste0("**Add** ", name), mo$text, fixed = TRUE)) "missing" else "present"
}

test_that("psychds_check is green only with a data file Psych-DS accepts next to the description", {
  desc <- "dataset_description.json"
  # any file under data/ was enough
  for (f in c("data/results.csv", "data/results.xlsx")) {
    mo <- check_paths(c(desc, f))
    expect_equal(mo$traffic_light, "yellow", info = f)
    expect_match(mo$summary_text, "No folder has both a", fixed = TRUE)
  }
  expect_equal(check_paths(c(desc, "data/study-1_data.csv"))$traffic_light, "green")
  # the whole dataset in one folder, beside another file
  expect_equal(check_paths(c("p/dataset_description.json", "p/data/study-1_data.csv", "n.pdf"))$traffic_light, "green")
  # the description of one repository is not that of another
  expect_equal(check_paths(c(desc, "data/study-1_data.csv"), repo = c("r1", "r2"))$traffic_light, "yellow")
  # nor is one beside a zip that of the data in the zip; in one zip they belong together
  expect_equal(check_paths(c(desc, "n.pdf", "d.zip/data/study-1_data.csv"))$traffic_light, "yellow")
  expect_equal(check_paths(c("d.zip/dataset_description.json", "n.pdf", "d.zip/data/study-1_data.csv"))$traffic_light,
               "green")
})

test_that("psychds_check looks for the description and the README at the top of the dataset", {
  # a BIDS dataset in a subfolder has a file of the same name
  mo <- check_paths(c("bids/dataset_description.json", "data/study-1_data.csv", "old/README.md"))
  expect_equal(item(mo, "dataset_description.json"), "missing")
  expect_equal(item(mo, "README"), "missing")
  # data_check gives these two files the role of a README
  mo <- check_paths(c("dataset_description.json", "ro-crate-metadata.json", "data/study-1_data.csv"),
                    role = c("readme", "readme", NA))
  expect_equal(item(mo, "dataset_description.json"), "present")
  expect_equal(item(mo, "README"), "missing")
  mo <- check_paths(c("p/dataset_description.json", "p/README.md", "p/data/study-1_data.csv", "n.pdf"))
  expect_equal(item(mo, "dataset_description.json"), "present")
  expect_equal(item(mo, "README"), "present")
  # the plan sends these two to documentation/, but they are at the top
  mo <- check_paths(c("README_study1.txt", "README_study2.txt", "x.csv"))
  expect_equal(item(mo, "README"), "present")
})

test_that("psychds_check asks a complete dataset of every study with data", {
  one <- paste0("study1/", c("dataset_description.json", "README.md", "CHANGES.md", "data/study-1_data.csv"))
  two <- c("study2/x.csv", "study2/run.R")
  mo <- check_paths(c(one, two), group = rep(c("ex1", "ex2"), c(4, 2)))
  # one complete study made the repository green, and the tree showed nothing missing
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "Not every study has its data under `data/`", fixed = TRUE)
  red <- lengths(regmatches(mo$text, gregexpr("c0392b\"?;?[^<]*>[^<]*dataset_description.json", mo$text)))
  expect_equal(red, 1)
  # one dataset may hold several studies
  mo <- check_paths(c("dataset_description.json", "data/study-1_data.csv", "data/study-2_data.csv"),
                    group = c(NA, "ex1", "ex2"))
  expect_equal(mo$traffic_light, "green")
  # with a second file whose name is not one of Psych-DS
  mo <- check_paths(c("dataset_description.json", "data/study-1_data.csv", "data/exp2.csv"),
                    group = c(NA, "ex1", "ex2"))
  expect_equal(mo$traffic_light, "green")
  mo <- check_paths(c("dataset_description.json", "data/study-1_data.csv", "raw/exp2.csv"),
                    group = c(NA, "ex1", "ex2"))
  expect_equal(mo$traffic_light, "yellow")
})

test_that("the files at the top of a dataset, or of a study, stay there", {
  top <- c("dataset_description.json", "ro-crate-metadata.json", "CHANGES.md", "README.md", "renv.lock")
  plan <- function(paths, group = NA) psychds_file_plan(data.frame(
    file_name = basename(paths), file_path = paths, group = group,
    data_type = ifelse(grepl("csv$", paths), "data", "documentation"),
    doc_role = ifelse(grepl("README|ro-crate", paths), "readme", NA)))$table
  expect_equal(plan(c(top, "data/study-1_data.csv"))$status, rep("present", 6))

  # each study's own files went to documentation/ of that study
  two <- c("study1/README.md", "study1/CHANGES.md", "study1/dataset_description.json", "study1/data/a.csv",
           "Experiment 2/README.md", "Experiment 2/b.csv", "study1/sub/README.md", "CHANGES.md")
  tb <- plan(two, group = c("ex1", "ex1", "ex1", "ex1", "ex2", "ex2", "ex1", "ex1"))
  expect_equal(tb$target_path[c(1:3, 5, 7)],
               c("study-ex1/README.md", "study-ex1/CHANGES.md", "study-ex1/dataset_description.json",
                 "study-ex2/README.md", "study-ex1/documentation/sub_README.md"))
  # a list of changes at the top is about all studies, whatever study it was given
  expect_equal(tb$target_path[8], "CHANGES.md")

  # a folder with a dataset of its own is the top of that dataset, whatever its name
  own <- c("dataset_description.json", "README.md", "CHANGES.md", "data/study-1_data.csv")
  tb <- plan(c(paste0("Study 1 - memory/", own), paste0("Study 2 - speed/", own)),
             group = rep(c("ex1", "ex2"), each = 4))
  expect_equal(tb$target_path, c(paste0("study-ex1/", own), paste0("study-ex2/", own)))
  expect_equal(plan(c("paper.pdf", paste0("p/", own)))$target_path[-1], own)
  # not when the repository has these files at its own top, or two such folders
  tb <- plan(c(own, paste0("p/", own)))
  expect_equal(tb$status[1:3], rep("present", 3))
  expect_equal(tb$target_path[5], "documentation/p/dataset_description.json")
  tb <- plan(c(paste0("p/", own), paste0("q/", own)))
  expect_false(any(tb$target_path == "dataset_description.json"))
})

test_that("psychds_check says nothing on variable descriptions when codebook_check did not run", {
  # run alone, it said that no column has a description
  paths <- c("dataset_description.json", "README.md", "data/study-1_data.csv")
  expect_no_match(check_paths(paths)$text, "variable descriptions|\\*\\*Document\\*\\*")
  none <- data.frame(column_name = "x", label_status = "unlabelled")
  expect_match(check_paths(paths, labels = none)$text, "**Document** the 1 of 1", fixed = TRUE)
})

test_that("psychds_check does not call the columns of data that were not downloaded missing", {
  paths <- c("dataset_description.json", "data/study-1_data.csv")
  mo <- check_paths(paths, columns = 0L, location = NA_character_)
  expect_equal(mo$traffic_light, "yellow")
  expect_equal(mo$summary_table$required_missing, 0)
  expect_match(mo$summary_text, "1 of 1 data file was not downloaded", fixed = TRUE)
  expect_equal(item(mo, "describable"), "present")
  mo <- check_paths(c(paths, "data/study-2_data.csv"), columns = 0L, location = c(NA, "x", NA))
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "1 of 2 data files was not downloaded", fixed = TRUE)
  # a file that is there, and gave no columns
  mo <- check_paths(paths, columns = 0L)
  expect_equal(mo$traffic_light, "red")
  expect_equal(item(mo, "describable"), "missing")
})

test_that("psychds_check names a refused repository once for a list of papers", {
  papers <- lapply(c("A", "B", "C"), function(id) { p <- test_paper(id); p$paper_id <- id; p })
  fake <- structure(list(
    module = "data_check", paper = do.call(paperlist, papers),
    summary_table = data.frame(paper_id = c("A", "B", "C")),
    table = data.frame(paper_id = "A", source_file = "raw.csv", column_name = "x"),
    structure = data.frame(paper_id = "A", file_name = "raw.csv", file_path = "raw.csv", data_type = "data",
                           doc_role = NA_character_, group = NA_character_),
    count_refused = data.frame(repo_url = "https://osf.io/big", n_files = 9000L,
                               message = "https://osf.io/big holds 9000 files.")),
    class = "metacheck_module_output")
  mo <- module_run(fake, "psychds_check")
  expect_match(mo$summary_text, "1 could be converted, 0 could not be converted yet, and 2 had no", fixed = TRUE)
  expect_match(mo$summary_text, "https://osf.io/big holds 9000 files.", fixed = TRUE)
  expect_no_match(paste(unlist(mo$report), collapse = "\n"), "osf.io/big", fixed = TRUE)
})

test_that("psychds_check does not send two files to one name", {
  mo <- check_paths(c("data/results.csv", "data/results.xlsx", "data/x.csv", "data/study-x_data.csv"))
  expect_match(mo$text, "study-results_data.csv", fixed = TRUE)
  expect_match(mo$text, "study-results1_data.csv", fixed = TRUE)
  # a file that is in its place keeps its name
  expect_match(mo$text, "`data/x.csv` → `data/study-x1_data.csv`", fixed = TRUE)
  # the licence of other people's code is not a second one for the top ("LICENSE1")
  mo <- check_paths(c("LICENSE", "lib/a/LICENSE", "data/study-1_data.csv"), role = c("license", "license", NA))
  expect_no_match(mo$text, "LICENSE1|lib/a/LICENSE` →")
})

test_that("psychds_check finds data/ in the zip of a GitHub release", {
  # the zip has a folder of its own above data/
  expect_equal(item(check_paths(c("a.pdf", "r-v1.zip/r-v1/data/study-1_data.csv")), "data/ directory"), "present")
  expect_equal(item(check_paths(c("a.pdf", "data/raw.zip/study-1_data.csv")), "data/ directory"), "present")
  # but a data file inside a zip in data/ is not one Psych-DS accepts
  expect_equal(check_paths(c("dataset_description.json", "data/raw.zip/study-1_data.csv"))$traffic_light, "yellow")
})

test_that("psychds_check leaves results/ and files of an unknown type where they are", {
  mo <- check_paths(c("data/study-1_data.csv", "results/f.png", "thing.xyz", "fig/g.png"),
                    type = c("data", "output", "unknown", "output"))
  expect_no_match(mo$text, "outputs/|unknown/")
  expect_match(mo$text, "`fig/g.png` → `results/fig/g.png`", fixed = TRUE)
  expect_equal(mo$summary_table$misplaced_n, 1)
  mo <- check_paths(c("Results/figs/a.png", "outputs/b.png"), type = "output")
  expect_match(mo$text, "`outputs/b.png` → `results/b.png`", fixed = TRUE)
  expect_match(mo$text, "b.png <[^>]*>\\(move from outputs/b.png\\)")
  expect_no_match(mo$text, "figs/a.png` →", fixed = TRUE)
})

test_that("psychds_check says when a repository was listed only in part", {
  paths <- "raw.csv"
  part <- data.frame(paper_id = test_paper("a")$paper_id, repo_url = "https://osf.io/abcde", files_listed = 1L,
                     reason = "refused by the OSF")
  # from repo_check, or from the data_check this check starts itself
  mo <- check_paths(paths, columns = 0L, repo = "https://osf.io/abcde", prev = list(repo_check = list(partial_repos = part)))
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "https://osf.io/abcde", fixed = TRUE)
  expect_match(mo$text, "#### Repositories not listed in full", fixed = TRUE)

  # with no file at all, "We found no repository files" was all it said
  gated <- data.frame(paper_id = "B", repo_url = "https://osf.io/fghij", repo_error = "HTTP 503")
  fake <- structure(list(module = "data_check", paper = test_paper("a"), table = data.frame(), structure = data.frame(),
                         prev_outputs = list(repo_check = list(gated_repos = gated))),
                    class = "metacheck_module_output")
  mo <- module_run(fake, "psychds_check")
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "https://osf.io/fghij (could not be listed: HTTP 503)", fixed = TRUE)

  # in a list of papers, such a paper is not one that could be converted
  papers <- lapply(c("A", "B", "C"), function(id) { p <- test_paper(id); p$paper_id <- id; p })
  fake$paper <- do.call(paperlist, papers)
  fake$table <- data.frame(paper_id = "A", source_file = "raw.csv", column_name = "x")
  fake$structure <- data.frame(paper_id = "A", file_name = "raw.csv", file_path = "raw.csv", data_type = "data",
                               doc_role = NA_character_, group = NA_character_)
  mo <- module_run(fake, "psychds_check")
  expect_match(mo$summary_text, "1 could be converted, 0 could not be converted yet, and 1 had no", fixed = TRUE)
  expect_match(mo$summary_text, "For 1 paper, not every file of the repositories could be listed.", fixed = TRUE)
})
