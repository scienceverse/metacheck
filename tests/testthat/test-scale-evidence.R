test_that(".code_score_statements reads which columns R, SPSS and Stata scripts score as one", {
  d <- withr::local_tempdir()
  writeLines(c(
    "library(dplyr)",
    "# Financial actions",
    "dat$act <- rowMeans(dat[, c(\"ACT1_1\", \"ACT1_2\")], na.rm = TRUE)",
    "items <- c(\"rse1\", \"rse2\",",
    "  \"rse3\", \"rse4\")",
    "psych::alpha(dat[, items])",
    "dat <- dat %>% mutate(bsc = rowMeans(select(., starts_with(\"bsc\"))))",
    "dat$tot <- dat$a1 + dat$a2 + dat$a3",
    "x <- mean(dat$age)",
    "dat$p <- rowMeans(dat[, paste0(\"pp\", 1:3)])",
    "dat$o <-", "  transmute(dat, o_1, o_2) %>%", "  apply(., 1, mean, na.rm = TRUE)"), file.path(d, "a.R"))
  writeLines(c("COMPUTE awe = MEAN(ManipC_1, ManipC_2).",
               "COMPUTE hz = MEAN(h1 TO", "  h3).",
               "RELIABILITY /VARIABLES=q1 q2 q3."), file.path(d, "b.sps"))
  writeLines(c("egen eng = rowmean(Understand_English Speak_English)",
               "egen t = rowtotal(x1-x4)"), file.path(d, "c.do"))
  st <- metacheck:::.code_score_statements(file.path(d, c("a.R", "b.sps", "c.do")))
  nm <- c("id", "age", "ACT1_1", "ACT1_2", "rse1", "rse2", "rse3", "rse4", "bsc1",
          "bsc2", "bsc3", "a1", "a2", "a3", "pp1", "pp2", "pp3", "o_1", "o_2", "ManipC_1", "ManipC_2",
          "h1", "h2", "h3", "q1", "q2", "q3", "Understand_English", "Speak_English",
          "x1", "x2", "x3", "x4")
  cols <- lapply(seq_len(nrow(st)), function(i)
    metacheck:::.code_statement_columns(st[i, ], nm, attr(st, "sets")))
  expect_equal(st$target, c("act", NA, "bsc", "tot", "x", "p", "o", "awe", "hz", NA, "eng", "t"))
  expect_equal(st$kind[c(2, 10)], c("reliability", "reliability"))
  expect_equal(st$comment[1], "Financial actions")
  expect_equal(cols, list(c("ACT1_1", "ACT1_2"), paste0("rse", 1:4), paste0("bsc", 1:3),
                          paste0("a", 1:3), "age", paste0("pp", 1:3), c("o_1", "o_2"),
                          c("ManipC_1", "ManipC_2"), paste0("h", 1:3), paste0("q", 1:3),
                          c("Understand_English", "Speak_English"), paste0("x", 1:4)))
  # a reversed copy counts as the item it copies; the stored score is no item
  st2 <- metacheck:::.code_score_statements(file.path(d, "a.R"))[1, ]
  st2$words[[1]] <- c(st2$words[[1]], "act")
  expect_equal(metacheck:::.code_statement_columns(st2, c("ACT1_1", "ACT1_2", "act")),
               c("ACT1_1", "ACT1_2"))
})

test_that(".code_score_statements: a mean in a statement that summarises rows is no score", {
  d <- withr::local_tempdir()
  writeLines(c(
    "acc <- dat |> group_by(id, age) |> summarize(m = mean(correct))",
    "tab <- aggregate(rt ~ cond, data = dat, FUN = mean)",
    "dat <- dat |> rowwise() |> mutate(s = mean(c_across(s1:s3)))",
    "dat <- dat |> mutate(t = (t1 + t2) / 2) |> group_by(g) |> summarise(mt = mean(t))",
    "dat$u <- rowMeans(dat[, c(\"u1\", \"u2\")])"), file.path(d, "a.R"))
  writeLines("AGGREGATE /OUTFILE=* /BREAK=id /m = MEAN(rt).", file.path(d, "b.sps"))
  st <- metacheck:::.code_score_statements(file.path(d, c("a.R", "b.sps")))
  nm <- c("id", "age", "correct", "rt", "cond", "s1", "s2", "s3", "t1", "t2", "u1", "u2")
  cols <- lapply(seq_len(nrow(st)), function(i)
    metacheck:::.code_statement_columns(st[i, ], nm, attr(st, "sets")))
  # row by row (rowwise, c_across, rowMeans) and written sums stay scores
  expect_equal(st$target, c("s", "t", "u"))
  expect_equal(cols, list(c("s1", "s2", "s3"), c("t1", "t2"), c("u1", "u2")))
})

test_that(".code_score_statements: a mean or sum that only compares or counts is no score", {
  d <- withr::local_tempdir()
  writeLines(c(
    "share_agree <- mean(agree$sentence_tobii == agree$sentence_corrected)",
    "n_miss <- sum(is.na(dat$q1))",
    "n_q <- sum(grepl(\"^q\", names(dat)))",
    "hits <- dat %>% filter(sum(q1 > 3) > 0)",
    "dat$m <- mean(c(dat$q1, dat$q2), na.rm = TRUE)",
    "dat$s <- rowSums(dat[, c(\"q1\", \"q2\")] == 1)",
    "dat <- dat |> mutate(t = mean(c(q1, q2))) |> select(id, t)"), file.path(d, "a.R"))
  st <- metacheck:::.code_score_statements(file.path(d, "a.R"))
  # comparisons and counts of missing values or names go; a plain mean, a
  # row-by-row function (also of a comparison) and a pipe stay scores
  expect_equal(st$target, c("m", "s", "t"))
  expect_true(metacheck:::.code_score_only_counts("x <- mean(a$p == a$q)"))
  expect_true(metacheck:::.code_score_only_counts("x <- sum(a %in% c(1, 2))"))
  expect_false(metacheck:::.code_score_only_counts("x <- mean(c(a, b))"))
  expect_false(metacheck:::.code_score_only_counts("x <- sum(a == 1) + mean(c(a, b))"))
  expect_false(metacheck:::.code_score_only_counts("COMPUTE x = MEAN(a, b)."))
  expect_false(metacheck:::.code_score_only_counts("x <- y"))
})

test_that(".code_score_statements reads sprintf() name sequences, and skips formats with two directives", {
  d <- withr::local_tempdir()
  writeLines(c("dat$s <- rowMeans(dat[, sprintf(\"s%d\", 1:3)])",
               "say(paste(sprintf(\"I%d=%d\", 0:3, sapply(0:3, f)), collapse = \", \"))",
               "dat$t <- rowMeans(dat[, sprintf(\"t%d_%s\", 1:3, \"a\")])"), file.path(d, "a.R"))
  st <- metacheck:::.code_score_statements(file.path(d, "a.R"))
  nm <- c("s1", "s2", "s3", "t1_a", "t2_a", "t3_a")
  cols <- lapply(seq_len(nrow(st)), function(i)
    metacheck:::.code_statement_columns(st[i, ], nm, attr(st, "sets")))
  expect_equal(st$target, c("s", "t"))
  expect_equal(cols[[1]], c("s1", "s2", "s3"))
  expect_length(cols[[2]], 0)
})

test_that(".code_score_statements reads written sums inside longer statements, and lavaan measurement models", {
  d <- withr::local_tempdir()
  writeLines(c(
    "dat <- dat %>% mutate(",
    "  sd = (moving + socializing + friends) / 3,",
    "  tot = a1 + a2, n = n() , same = x == y + z)",
    "i <- i + 1",
    "model <- 'AS =~ as_1 + as_2 + as_3",
    "  # a comment line",
    "  GR =~ 1*gr_1 + NA*gr_2 + gr_3",
    "  + gr_4",
    "  AS ~~ GR'"), file.path(d, "a.R"))
  writeLines(c("replace eng = (u_eng + s_eng)/2 if wave == 1",
               "gen pos = p1 + p2 + p3"), file.path(d, "c.do"))
  writeLines("COMPUTE awe = (m_1 + m_2 + m_3) / 3.", file.path(d, "b.sps"))
  st <- metacheck:::.code_score_statements(file.path(d, c("a.R", "c.do", "b.sps")))
  nm <- c("moving", "socializing", "friends", "a1", "a2", "x", "y", "z", "as_1", "as_2",
          "as_3", "gr_1", "gr_2", "gr_3", "gr_4", "u_eng", "s_eng", "p1", "p2", "p3",
          "m_1", "m_2", "m_3", "i")
  cols <- lapply(seq_len(nrow(st)), function(i)
    metacheck:::.code_statement_columns(st[i, ], nm, attr(st, "sets")))
  expect_equal(st$target, c("sd", "tot", "AS", "GR", "eng", "pos", "awe"))
  expect_equal(st$kind, rep(c("score", "measurement model", "score"), c(2, 2, 3)))
  expect_equal(st$line[3:4], c(5L, 7L))
  expect_equal(cols, list(c("moving", "socializing", "friends"), c("a1", "a2"),
                          paste0("as_", 1:3), paste0("gr_", 1:4), c("u_eng", "s_eng"),
                          paste0("p", 1:3), paste0("m_", 1:3)))
})

test_that(".code_score_statements reads a script once when a repository holds copies of it", {
  # osf.io/as2tq keeps a generated experiment script of 1.6 MB in 24 folders;
  # each copy took 45 seconds, and the server stopped the check (r8swx_v3)
  d <- withr::local_tempdir()
  script <- c("# Financial actions", "dat$act <- rowMeans(dat[, c(\"ACT1_1\", \"ACT1_2\")])")
  for (f in c("1A", "1B", "2A")) {
    dir.create(file.path(d, f))
    writeLines(script, file.path(d, f, "score.R"))
  }
  # of the same size, with other content
  writeLines(sub("ACT1_2", "ACT1_9", script), file.path(d, "other.R"))
  paths <- c(file.path(d, c("1A", "1B", "2A"), "score.R"), file.path(d, "other.R"))
  expect_equal(metacheck:::.same_file_before(paths), c(FALSE, TRUE, TRUE, FALSE))
  expect_equal(metacheck:::.same_file_before(character(0)), logical(0))
  st <- metacheck:::.code_score_statements(paths)
  expect_equal(st$code_file, paths[c(1, 4)])
  expect_equal(st$target, c("act", "act"))
  # the copies do not count for the number of files read
  st <- metacheck:::.code_score_statements(paths, max_files = 2)
  expect_equal(st$code_file, paths[c(1, 4)])
})

test_that(".code_score_statements reads a script once per run, with the same result", {
  d <- withr::local_tempdir()
  writeLines(c("items <- c(\"rse1\", \"rse2\")", "dat$rse <- rowMeans(dat[, items])"), file.path(d, "a.R"))
  # cancels the vector of a.R and keeps one of its own
  writeLines(c("items <- 3", "more <- c(\"k1\", \"k2\")", "dat$k <- rowMeans(dat[, more])"), file.path(d, "b.R"))
  paths <- file.path(d, c("a.R", "b.R"))
  plain <- metacheck:::.code_score_statements(paths)
  expect_equal(plain$target, c("rse", "k"))
  expect_equal(attr(plain, "sets"), list(more = c("k1", "k2")))
  expect_equal(attr(metacheck:::.code_score_statements(paths[1]), "sets"), list(items = c("rse1", "rse2")))

  n_read <- 0L
  real <- metacheck:::.code_file_statements
  local_mocked_bindings(.code_file_statements = function(p) {
    n_read <<- n_read + 1L
    real(p)
  }, .package = "metacheck")
  metacheck:::.with_session({
    first <- metacheck:::.code_score_statements(paths)
    again <- metacheck:::.code_score_statements(paths)
  })
  expect_equal(n_read, 2L)
  expect_identical(first, plain)
  expect_identical(again, plain)
  # a notebook without code cells has no statements
  writeLines(as.character(jsonlite::toJSON(list(cells = list(list(cell_type = "markdown", source = list("# Notes")))),
                                           auto_unbox = TRUE)), file.path(d, "notes.ipynb"))
  expect_equal(nrow(metacheck:::.code_score_statements(file.path(d, "notes.ipynb"))), 0)
})

test_that(".code_score_statements reads the smallest scripts when there is more code than `max_total`", {
  d <- withr::local_tempdir()
  writeLines(c("dat$a <- rowMeans(dat[, c(\"a1\", \"a2\")])", rep("# generated", 200)), file.path(d, "big.R"))
  writeLines("dat$b <- rowMeans(dat[, c(\"b1\", \"b2\")])", file.path(d, "small.R"))
  writeLines("dat$c <- rowMeans(dat[, c(\"c1\", \"c2\")])", file.path(d, "tiny.R"))
  paths <- file.path(d, c("big.R", "small.R", "tiny.R"))
  expect_equal(metacheck:::.code_score_statements(paths)$target, c("a", "b", "c"))
  # room for the two small files only, in the order given
  room <- sum(file.size(paths[2:3])) + 10
  expect_equal(metacheck:::.code_score_statements(paths, max_total = room)$target, c("b", "c"))
  # a file over `max_size` is not read, and does not count
  expect_equal(metacheck:::.code_score_statements(paths, max_size = 1000, max_total = room)$target, c("b", "c"))
  expect_equal(nrow(metacheck:::.code_score_statements(paths, max_total = 0)), 0)
})

test_that(".code_statements_of joins the lines of a statement and keeps the comment above it", {
  txt <- c("", "# Self-esteem", "items <- c(\"rse1\", \"rse2\",", "  \"rse3\")  # the items",
           "x <- 1", "", "", "", "dat$o <-", "  transmute(dat, o_1) %>%", "  apply(., 1, mean)")
  st <- metacheck:::.code_statements_of(txt, "R")
  expect_equal(vapply(st, \(s) s$text, ""),
               c("items <- c(\"rse1\", \"rse2\", \"rse3\")", "x <- 1",
                 "dat$o <- transmute(dat, o_1) %>% apply(., 1, mean)"))
  expect_equal(vapply(st, \(s) s$line, 1L), c(3L, 5L, 9L))
  expect_equal(vapply(st, \(s) s$comment, ""), c("Self-esteem", "Self-esteem", NA))
  # SPSS statements end with a full stop, Stata's go on after ///
  expect_equal(vapply(metacheck:::.code_statements_of(c("COMPUTE hz = MEAN(h1 TO", "  h3)."), "sps"),
                      \(s) s$text, ""), "COMPUTE hz = MEAN(h1 TO h3).")
  expect_equal(vapply(metacheck:::.code_statements_of(c("egen t = rowtotal(x1 ///", "  x2)", "gen y = 1"), "do"),
                      \(s) s$text, ""), c("egen t = rowtotal(x1 /// x2)", "gen y = 1"))
  expect_length(metacheck:::.code_statements_of(character(0), "R"), 0)
})

test_that(".scale_groups_add_evidence adds pairs, new groups and splits from scripts and stored scores", {
  withr::local_seed(1)
  n <- 80
  it <- function(f) round(pmin(7, pmax(1, 4 + f + stats::rnorm(n))))
  f1 <- stats::rnorm(n); f2 <- stats::rnorm(n); f3 <- stats::rnorm(n); f4 <- stats::rnorm(n)
  df <- data.frame(act_1 = it(f1), act_2 = it(f1), Confidence_stock = it(f2),
                   Calmness_stock = it(f2), Boldness_stock = it(f2),
                   bfi_1 = it(f3), bfi_2 = it(f3), bfi_3 = it(f3),
                   bfi_4 = it(f4), bfi_5 = it(f4), bfi_6 = it(f4))
  d <- withr::local_tempdir()
  writeLines(c("dat$temp <- rowMeans(dat[, c(\"Confidence_stock\", \"Calmness_stock\", \"Boldness_stock\")])",
               "dat$ext <- rowMeans(dat[, paste0(\"bfi_\", 1:3)])"), file.path(d, "a.R"))
  sg <- data.frame(source_file = "f.csv", prefix = "bfi", scale = NA_character_,
                   confidence = NA_character_, scale_source = NA_character_,
                   n_columns = 6L, max_item = 6L, totals_only = FALSE)
  sg$columns <- I(list(paste0("bfi_", 1:6)))
  cdf <- data.frame(paper_id = "p", source_file = "f.csv", column_name = names(df),
                    role = NA_character_, copy_of = NA_character_,
                    score_of = c("mean of 2 items: act_1 and act_2", rep(NA, 10)))
  out <- metacheck:::.scale_groups_add_evidence(sg, list(f.csv = df), cdf,
                                                data.frame(paper_id = "p", path = file.path(d, "a.R")))
  got <- lapply(out$columns, sort)
  expect_setequal(vapply(got, paste, "", collapse = " "), c(
    "bfi_1 bfi_2 bfi_3", "bfi_4 bfi_5 bfi_6",                 # split by the script
    "Boldness_stock Calmness_stock Confidence_stock",        # new group from the script
    "act_1 act_2"))                                          # pair from the stored score
  ev <- out$evidence[[which(vapply(out$columns, function(x) "act_1" %in% x, TRUE))]]
  expect_equal(ev[[1]]$source, "score column")
  ev <- out$evidence[[which(vapply(out$columns, function(x) "Calmness_stock" %in% x, TRUE))]]
  expect_equal(ev[[1]]$target, "temp")
})

test_that(".scale_groups_add_evidence reads the scripts of files without a paper id", {
  dir <- withr::local_tempdir()
  set.seed(1)
  utils::write.csv(data.frame(id = 1:20, a1 = sample(1:5, 20, TRUE), a2 = sample(1:5, 20, TRUE),
                              a3 = sample(1:5, 20, TRUE)), file.path(dir, "x.csv"), row.names = FALSE)
  writeLines('df$s <- rowMeans(df[, c("a1", "a2", "a3")])', file.path(dir, "s.R"))
  m <- module_run(NULL, "data_check", local_path = dir, local_only = TRUE)
  expect_true(all(is.na(m$table$paper_id)))
  cf <- data.frame(paper_id = NA_character_,
                   path = m$structure$file_location[m$structure$data_type %in% "code"])
  sg <- metacheck:::.scale_groups_add_evidence(NULL, m$previews, m$table, cf)
  expect_equal(nrow(sg), 1)
  expect_equal(as.character(sg$columns[[1]]), c("a1", "a2", "a3"))
})

test_that(".scale_structure gives a script the place code_check recorded and adds the names of files not checked", {
  d <- withr::local_tempdir()
  script <- file.path(d, "score.R")
  writeLines("x <- 1", script)
  structure_df <- data.frame(repo_url = "https://osf.io/abcde",
                             file_path = c("data.csv", "code/score.R", "code/gone.R"),
                             file_name = c("data.csv", "score.R", "gone.R"),
                             data_type = c("data", "code", "code"),
                             file_location = c(file.path(d, "data.csv"), NA, NA))
  code_tbl <- data.frame(repo_url = "https://osf.io/abcde", file_path = c("code/score.R", "code/gone.R"),
                         file_location = c(script, file.path(d, "not there.R")))
  got <- metacheck:::.scale_structure(structure_df, code_tbl, c("docs/Supplementary Materials.docx", "data.csv", NA))
  # the script that is on disk has its place; the one that is not stays without
  expect_equal(got$file_location[1:3], c(file.path(d, "data.csv"), script, NA))
  # a file not among those checked is a row with its name only
  expect_equal(got$file_name, c("data.csv", "score.R", "gone.R", "Supplementary Materials.docx"))
  expect_true(all(is.na(got[4, setdiff(names(got), "file_name")])))

  # without code_check's table or further files, nothing changes
  expect_equal(metacheck:::.scale_structure(structure_df), structure_df)
  expect_equal(metacheck:::.scale_structure(structure_df, code_tbl[0, ]), structure_df)
  expect_null(metacheck:::.scale_structure(NULL, code_tbl, "a.docx"))
  # a place data_check gave is not replaced
  structure_df$file_location[2] <- file.path(d, "own.R")
  expect_equal(metacheck:::.scale_structure(structure_df, code_tbl)$file_location[2], file.path(d, "own.R"))
  # the names of further files count for the selection rule's sign of a document
  expect_true(metacheck:::.scale_file_features(structure_df[0, ], "", got$file_name)$docs)
  expect_false(metacheck:::.scale_file_features(structure_df[0, ], "", structure_df$file_name)$docs)
})

test_that(".code_score_statements reads a notebook, and one without code cells gives no statements (#891)", {
  d <- withr::local_tempdir()
  # an empty notebook and one with only text stopped with "non-character argument"
  writeLines('{"cells": [], "metadata": {}, "nbformat": 4, "nbformat_minor": 5}',
             file.path(d, "empty.ipynb"))
  writeLines('{"cells": [{"cell_type": "markdown", "source": ["# Notes"]}], "metadata": {}, "nbformat": 4, "nbformat_minor": 5}',
             file.path(d, "text.ipynb"))
  expect_no_error(st <- metacheck:::.code_score_statements(file.path(d, c("empty.ipynb", "text.ipynb"))))
  expect_equal(nrow(st), 0)

  # a code cell is still read, also next to a notebook without one
  nb <- list(cells = list(list(cell_type = "code", source = list(
    'df$wb <- rowMeans(df[, c("wb_1", "wb_2", "wb_3")])'))),
    metadata = list(kernelspec = list(language = "R", name = "ir")),
    nbformat = 4, nbformat_minor = 5)
  writeLines(jsonlite::toJSON(nb, auto_unbox = TRUE), file.path(d, "code.ipynb"))
  st <- metacheck:::.code_score_statements(file.path(d, c("empty.ipynb", "code.ipynb")))
  expect_equal(basename(st$code_file), "code.ipynb")
  expect_true(all(c("wb_1", "wb_2", "wb_3") %in% st$words[[1]]))
})

test_that(".code_statements_for leaves out only statements that give fewer than two columns", {
  d <- withr::local_tempdir()
  writeLines(c("items <- c(\"rse1\", \"rse2\")", "psych::alpha(dat[, items])",
               "dat$tot <- dat$a1 + dat$a2", "dat$One <- dat$a1 + dat$zz",
               "dat$b <- rowMeans(select(dat, starts_with(\"bsc\")))",
               "dat$p <- rowMeans(dat[, paste0(\"pp\", 1:3)])",
               "dat$same <- dat$Q1 + dat$q1"), file.path(d, "a.R"))
  writeLines("COMPUTE hz = MEAN(h1 TO h3).", file.path(d, "b.sps"))
  st <- metacheck:::.code_score_statements(file.path(d, c("a.R", "b.sps")))
  files <- list(c("RSE1", "rse2"), c("a1", "A2", "b"), c("a1", "tot"), c("bsc_x", "bsc_y"),
                c("pp1", "pp3"), c("Q1", "q1"), c("h1", "h2", "h3"), c("none", "of"), character(0))
  taken <- 0
  for (nm in files) {
    n <- vapply(seq_len(nrow(st)), function(i)
      length(metacheck:::.code_statement_columns(st[i, ], nm, attr(st, "sets"))), 0L)
    kept <- metacheck:::.code_statements_for(st, nm)
    expect_true(all(which(n >= 2) %in% kept))
    taken <- taken + sum(n >= 2)
  }
  expect_gte(taken, 6)
  expect_length(metacheck:::.code_statements_for(st, "none"), length(attr(st, "lookup")$open))
  expect_length(metacheck:::.code_statements_for(st[0, ], "a1"), 0)
  expect_length(metacheck:::.code_statements_for(NULL, "a1"), 0)
  expect_error(metacheck:::.code_statements_for(bad_arg))
})
