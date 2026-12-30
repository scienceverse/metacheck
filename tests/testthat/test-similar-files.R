# Groups of similar files, of which only a sample is opened (#864,
# R/similar-files.R).

similar_listing <- function(n = 12, ext = "edf.zip", size = 2e7, path = "") {
  nm <- sprintf("p%02d.%s", seq_len(n), ext)
  data.frame(repo_url = "https://osf.io/abcde", file_name = nm,
             file_path = paste0(path, nm), file_size = size,
             file_url = paste0("https://files.osf.io/", nm))
}

test_that(".similar_groups groups files of one folder, extension and size (#864)", {
  f <- rbind(similar_listing(12, "edf.zip"), similar_listing(12, "asc.zip"))
  g <- .similar_groups(f)
  # the extension before ".zip" makes two groups
  expect_equal(length(unique(g)), 2)
  expect_false(anyNA(g))
  # fewer than 10 files: no group
  expect_true(all(is.na(.similar_groups(similar_listing(9)))))
  # a file far from the median size is left out of the group
  f <- similar_listing(12)
  f$file_size[1] <- 1e9
  g <- .similar_groups(f)
  expect_true(is.na(g[1]))
  expect_false(anyNA(g[-1]))
  # another top folder is another group
  f <- rbind(similar_listing(12, path = "s1/"), similar_listing(12, path = "s2/"))
  expect_equal(length(unique(.similar_groups(f))), 2)
  # a file with no extension is never grouped
  f <- similar_listing(12)
  f$file_name <- sub("[.].*$", "", f$file_name)
  expect_true(all(is.na(.similar_groups(f))))
})

test_that("files named with other recurring words make other groups (#864)", {
  # two kinds of table side by side (as in tzfsq_v4)
  f <- similar_listing(24, "csv")
  f$file_name <- c(sprintf("set%02d_optimal.csv", 1:12), sprintf("set%02d_error_util.csv", 1:12))
  f$file_path <- f$file_name
  g <- .similar_groups(f)
  expect_equal(length(unique(g)), 2)
  expect_equal(length(unique(g[1:12])), 1)
  # a participant code in each name does not split the group
  set.seed(1)
  codes <- replicate(24, paste(sample(c(letters[1:6], 0:9), 24, TRUE), collapse = ""))
  f$file_name <- paste0("participant", codes, ".csv")
  f$file_path <- f$file_name
  expect_equal(length(unique(.similar_groups(f))), 1)
  expect_equal(.similar_name_words(c("subject-001.csv", "subject-002.csv", "notes.csv")),
               c("subject", "subject", ""))
  # a word of 2 letters standing on its own still splits
  w <- .similar_name_words(c(sprintf("s%02d_rt.csv", 1:6), sprintf("s%02d_acc.csv", 1:6)))
  expect_equal(length(unique(w)), 2)
})

test_that(".similar_sample adds the first file of up to 10 subfolders (#864)", {
  paths <- c(sprintf("top/a/p%02d.csv", 1:6), sprintf("top/b/p%02d.csv", 1:6))
  s <- .similar_sample(1:12, paths)
  # first, middle, last, and the first of each subfolder
  expect_setequal(s, c(1L, 6L, 12L, 7L))
  paths <- sprintf("top/s%02d/p.csv", 1:30)
  expect_lte(length(.similar_sample(1:30, paths)), 13)
})

test_that(".similar_plan samples the subfolders when the top folder disagrees (#864)", {
  f <- rbind(similar_listing(12, "csv", path = "fits/a/"), similar_listing(12, "csv", path = "fits/b/"))
  opened <- integer(0)
  # every file of a subfolder holds the same, the two subfolders differ
  read_sigs <- function(idx) {
    opened <<- c(opened, idx)
    ifelse(grepl("/a/", f$file_path[idx]), "A", "B")
  }
  like <- .similar_plan(f, seq_len(nrow(f)), read_sigs)
  # 3 for the top folder, then 3 per subfolder, none opened twice
  expect_equal(anyDuplicated(opened), 0L)
  expect_lte(length(opened), 10)
  expect_equal(sum(!is.na(like)), 24 - length(opened))
  # each file is taken to be like a file of its own subfolder
  expect_true(all(grepl("/a/", f$file_path[like[1:12][!is.na(like[1:12])]])))
  expect_true(all(grepl("/b/", f$file_path[like[13:24][!is.na(like[13:24])]])))
  # a subfolder whose files disagree is opened whole
  read_sigs <- function(idx) ifelse(grepl("/a/", f$file_path[idx]), "A", paste0("B", idx))
  like <- .similar_plan(f, seq_len(nrow(f)), read_sigs)
  expect_true(all(is.na(like[13:24])))
  expect_gt(sum(!is.na(like[1:12])), 0)
})

test_that(".similar_sample opens the first, middle and last file by path (#864)", {
  expect_equal(.similar_sample(1:12, sprintf("p%02d", 12:1)), c(12L, 7L, 1L))
  expect_equal(.similar_sample(1:2, c("a", "b")), 1:2)
})

test_that(".zip_sample_similar trusts a sample only when it agrees (#864)", {
  f <- similar_listing(12)
  opened <- integer(0)
  inside <- function(i) sub("[.]zip$", "", f$file_name[i])
  peek <- function(i) {
    opened <<- c(opened, i)
    data.frame(name = inside(i), size = 1e8)
  }
  s <- .zip_sample_similar(f, seq_len(nrow(f)), f$file_url, peek)
  expect_equal(sort(opened), c(1L, 6L, 12L))
  expect_equal(sum(!is.na(s)), 9)
  expect_true(all(s[!is.na(s)] == f$file_url[1]))
  expect_true(all(is.na(s[c(1, 6, 12)])))

  # a sampled zip that holds code: no file of the group is taken from the sample
  inside <- function(i) if (i == 6) c("p06.edf", "analysis.R") else sub("[.]zip$", "", f$file_name[i])
  expect_true(all(is.na(.zip_sample_similar(f, seq_len(nrow(f)), f$file_url, peek))))
  # a different number of files, or another extension
  inside <- function(i) if (i == 12) c("p12.edf", "p12b.edf") else sub("[.]zip$", "", f$file_name[i])
  expect_true(all(is.na(.zip_sample_similar(f, seq_len(nrow(f)), f$file_url, peek))))
  inside <- function(i) if (i == 1) "p01.csv" else sub("[.]zip$", "", f$file_name[i])
  expect_true(all(is.na(.zip_sample_similar(f, seq_len(nrow(f)), f$file_url, peek))))
  # a sampled zip that could not be read
  peek_fail <- function(i) if (i == 6) NULL else data.frame(name = sub("[.]zip$", "", f$file_name[i]), size = 1)
  expect_true(all(is.na(.zip_sample_similar(f, seq_len(nrow(f)), f$file_url, peek_fail))))
})

# A Zenodo dataset of 12 zips, one recording each, and a script.
similar_zenodo <- function(zenodo_url, ...) {
  out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "8640001", title = "Eye-tracking data",
                    resource_type = "dataset", resource_subtype = NA_character_,
                    doi = "10.5281/zenodo.8640001", license = "cc-by-4.0")
  f <- \(key, size) list(key = key, size = size,
                         links = list(self = paste0("https://zenodo.org/api/records/8640001/files/", key, "/content")))
  out$files <- list(c(lapply(sprintf("p%02d.edf.zip", 1:12), f, size = 2e7),
                      list(f("analysis.R", 2000))))
  out
}

test_that("repo_check opens 3 of 12 similar zips and lists the others as their type (#864)", local({
  peeked <- character(0)
  code_in_middle <- FALSE
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = similar_zenodo,
    zip_peek = function(url, ...) {
      peeked <<- c(peeked, url)
      nm <- sub("[.]zip$", "", basename(dirname(url)))
      if (code_in_middle && grepl("p06", url)) nm <- c(nm, "plot.R")
      data.frame(name = nm, size = 1e8)
    }
  )
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640001")
  mo <- module_run(paper, "repo_check", references = FALSE)
  tbl <- mo$table
  expect_equal(length(unique(peeked)), 3)
  # the 3 sampled zips are replaced by their files
  expect_setequal(tbl$file_name[!is.na(tbl$archive_url)], c("p01.edf", "p06.edf", "p12.edf"))
  # the 9 others stay one row each, named after the sampled zip they are like
  sim <- tbl[!is.na(tbl$similar_to), , drop = FALSE]
  expect_equal(nrow(sim), 9)
  expect_true(all(grepl("p01[.]edf[.]zip", sim$similar_to)))
  # with the type of the sampled zips' files, so they are no archives that
  # could not be listed (which turns the light yellow) and not of unknown type
  expect_true(all(sim$data_type == "data"))
  expect_true(all(sim$file_kind == "data"))
  expect_equal(mo$summary_table$files_zip, 0)
  expect_match(mo$report, "ZIP Files Not Opened", fixed = TRUE, all = FALSE)
  expect_match(mo$summary_text, "9 ZIP files were not opened", fixed = TRUE)

  # a sampled zip that also holds code: every zip is opened, as before
  peeked <- character(0)
  code_in_middle <- TRUE
  rm(list = ls(.zip_peek_cache), envir = .zip_peek_cache)
  mo <- module_run(paper, "repo_check", references = FALSE)
  expect_equal(length(unique(peeked)), 12)
  expect_null(mo$table$similar_to)
  expect_false(grepl("not opened", mo$summary_text, fixed = TRUE))
}))

test_that("options(metacheck.sample_similar = FALSE) opens every zip (#864)", local({
  peeked <- character(0)
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = similar_zenodo,
    zip_peek = function(url, ...) {
      peeked <<- c(peeked, url)
      data.frame(name = sub("[.]zip$", "", basename(dirname(url))), size = 1e8)
    }
  )
  withr::local_options(metacheck.sample_similar = FALSE)
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640001")
  mo <- module_run(paper, "repo_check", references = FALSE)
  expect_equal(length(unique(peeked)), 12)
  expect_null(mo$table$similar_to)
}))

# 12 csv files written to disk, with the columns `cols(i)` for file i
write_similar_csv <- function(dir, cols, n = 12) {
  vapply(seq_len(n), function(i) {
    p <- file.path(dir, sprintf("p%02d.csv", i))
    df <- as.data.frame(stats::setNames(replicate(length(cols(i)), 1:5, simplify = FALSE), cols(i)))
    utils::write.csv(df, p, row.names = FALSE)
    p
  }, character(1))
}

test_that(".data_sample_similar reads 3 of 12 data files and trusts them when their columns agree (#864)", {
  d <- withr::local_tempdir()
  paths <- write_similar_csv(d, function(i) c("id", "rt", "acc"))
  f <- similar_listing(12, "csv", size = 2000)
  fetched <- integer(0)
  fetch <- function(idx) { fetched <<- c(fetched, idx); paths[idx] }
  s <- .data_sample_similar(f, seq_len(nrow(f)), fetch)
  expect_equal(sort(fetched), c(1L, 6L, 12L))
  expect_equal(sum(!is.na(s$similar_to)), 9)
  expect_true(all(s$similar_to[!is.na(s$similar_to)] == f$file_url[1]))
  expect_equal(s$location[c(1, 6, 12)], paths[c(1, 6, 12)])

  # other columns in one sampled file: none is taken from the sample
  d2 <- withr::local_tempdir()
  paths <- write_similar_csv(d2, function(i) if (i == 12) c("id", "rt") else c("id", "rt", "acc"))
  s <- .data_sample_similar(f, seq_len(nrow(f)), fetch)
  expect_true(all(is.na(s$similar_to)))
  # a sampled file that could not be downloaded
  s <- .data_sample_similar(f, seq_len(nrow(f)), function(idx) ifelse(idx == 6, NA, paths[idx]))
  expect_true(all(is.na(s$similar_to)))
})

# A Zenodo dataset of 12 csv files, one per participant.
similar_zenodo_csv <- function(zenodo_url, ...) {
  out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "8640002", title = "Reaction times",
                    resource_type = "dataset", resource_subtype = NA_character_,
                    doi = "10.5281/zenodo.8640002", license = "cc-by-4.0")
  f <- \(key, size) list(key = key, size = size,
                         links = list(self = paste0("https://zenodo.org/api/records/8640002/files/", key, "/content")))
  out$files <- list(lapply(sprintf("p%02d.csv", 1:12), f, size = 2000))
  out
}

test_that("data_check downloads and reads 3 of 12 similar data files (#864)", local({
  d <- withr::local_tempdir()
  cols <- function(i) c("id", "rt", "acc")
  paths <- write_similar_csv(d, function(i) cols(i))
  loc_dir <- d
  downloaded <- character(0)
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = similar_zenodo_csv,
    download_repo_files = function(files, ...) {
      downloaded <<- c(downloaded, files$file_name)
      files$file_location <- file.path(loc_dir, files$file_name)
      files
    }
  )
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640002")
  mo <- suppressMessages(module_run(paper, "data_check"))
  expect_setequal(downloaded, c("p01.csv", "p06.csv", "p12.csv"))
  expect_equal(sum(!is.na(mo$structure$similar_to)), 9)
  expect_match(mo$summary_text, "9 data files were not read", fixed = TRUE)
  # not counted as files that could not be downloaded
  expect_false(grepl("could not be read because", mo$summary_text, fixed = TRUE))
  expect_setequal(unique(mo$table$source_file), c("p01.csv", "p06.csv", "p12.csv"))

  # every file downloaded when the sampled files differ; of the 11 on disk
  # with the same columns 3 are read in full, and the one that differs
  # (.data_similar_on_disk())
  # (written to another folder: data_read_head() keeps what it read of a path)
  downloaded <- character(0)
  loc_dir <- withr::local_tempdir()
  write_similar_csv(loc_dir, function(i) if (i == 6) c("id", "rt") else cols(i))
  mo <- suppressMessages(module_run(paper, "data_check"))
  expect_equal(length(unique(downloaded)), 12)
  expect_equal(sum(!is.na(mo$structure$similar_to)), 8)
  expect_setequal(unique(mo$table$source_file), c("p01.csv", "p06.csv", "p07.csv", "p12.csv"))
}))

# A Zenodo dataset of 20 zips, each with the csv file of one participant.
similar_zenodo_zip <- function(zenodo_url, ...) {
  out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "8640003", title = "Reaction times",
                    resource_type = "dataset", resource_subtype = NA_character_,
                    doi = "10.5281/zenodo.8640003", license = "cc-by-4.0")
  f <- \(key, size) list(key = key, size = size,
                         links = list(self = paste0("https://zenodo.org/api/records/8640003/files/", key, "/content")))
  out$files <- list(lapply(sprintf("p%02d.csv.zip", 1:20), f, size = 2e6))
  out
}

test_that("data_check downloads 3 of the zips repo_check took from a sample (#864)", local({
  rm(list = ls(.zip_peek_cache), envir = .zip_peek_cache)
  cols <- function(nm) c("id", "rt", "acc")
  loc_dir <- withr::local_tempdir()
  downloaded <- character(0)
  write_csv <- function(path, nm) {
    cl <- cols(nm)
    df <- as.data.frame(stats::setNames(replicate(length(cl), 1:5, simplify = FALSE), cl))
    utils::write.csv(df, path, row.names = FALSE)
  }
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = similar_zenodo_zip,
    zip_peek = function(url, ...) {
      data.frame(name = sub("[.]zip$", "", basename(dirname(url))), size = 1000)
    },
    download_repo_files = function(files, ...) {
      downloaded <<- c(downloaded, files$file_name)
      files$file_location <- vapply(files$file_name, function(nm) {
        if (grepl("[.]zip$", nm)) {
          src <- file.path(loc_dir, sub("[.]zip$", "", nm))
          write_csv(src, nm)
          withr::with_dir(loc_dir, utils::zip(nm, basename(src), flags = "-q"))
          unlink(src)
        } else {
          write_csv(file.path(loc_dir, nm), nm)
        }
        file.path(loc_dir, nm)
      }, character(1), USE.NAMES = FALSE)
      files
    }
  )
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640003")
  mo <- suppressMessages(module_run(paper, "data_check"))
  # repo_check opened 3 of the 20 zips; of the other 17, data_check downloads 3
  zips <- unique(downloaded[grepl("[.]zip$", downloaded)])
  expect_length(zips, 3)
  expect_match(mo$summary_text, "14 ZIP files were not downloaded", fixed = TRUE)
  # the tables of the 3 zips repo_check opened and of the 3 downloaded are read
  expect_length(unique(mo$table$source_file), 6)
  expect_false(grepl("could not be read because", mo$summary_text, fixed = TRUE))
  # the data section of the report says the results rest on a sample
  expect_true(any(grepl("Not every file was opened: 14 files belong", mo$report, fixed = TRUE)))

  # a downloaded zip with other columns: every zip is downloaded
  rm(list = ls(.zip_peek_cache), envir = .zip_peek_cache)
  downloaded <- character(0)
  loc_dir <- withr::local_tempdir()
  cols <- function(nm) if (grepl("p20|p19|p18|p17|p16", nm)) c("id", "rt") else c("id", "rt", "acc")
  mo <- suppressMessages(module_run(paper, "data_check"))
  expect_length(unique(downloaded[grepl("[.]zip$", downloaded)]), 17)
  expect_false(grepl("not downloaded", mo$summary_text, fixed = TRUE))
  # of the 15 tables on disk with the same columns 3 are read in full, and the 5 others
  expect_true(any(grepl("Not every file was opened: 12 files belong", mo$report, fixed = TRUE)))
  expect_length(unique(mo$table$source_file), 8)
}))

# A Zenodo dataset of 12 compressed csv files, one per participant.
similar_zenodo_gz <- function(zenodo_url, ...) {
  out <- data.frame(zenodo_url = zenodo_url, zenodo_id = "8640004", title = "Reaction times",
                    resource_type = "dataset", resource_subtype = NA_character_,
                    doi = "10.5281/zenodo.8640004", license = "cc-by-4.0")
  f <- \(key, size) list(key = key, size = size,
                         links = list(self = paste0("https://zenodo.org/api/records/8640004/files/", key, "/content")))
  out$files <- list(lapply(sprintf("p%02d.csv.gz", 1:12), f, size = 2000))
  out
}

test_that("data_check downloads 3 of 12 similar compressed files (#864)", local({
  cols <- function(nm) c("id", "rt", "acc")
  loc_dir <- withr::local_tempdir()
  downloaded <- character(0)
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = similar_zenodo_gz,
    download_repo_files = function(files, ...) {
      downloaded <<- c(downloaded, files$file_name)
      files$file_location <- vapply(files$file_name, function(nm) {
        cl <- cols(nm)
        df <- as.data.frame(stats::setNames(replicate(length(cl), 1:5, simplify = FALSE), cl))
        # other values in each file: a file of the user's own is unpacked
        # into a folder named after its checksum (.archive_dest())
        df[[1]] <- paste(nm, df[[1]])
        p <- file.path(loc_dir, nm)
        con <- gzfile(p, "w")
        utils::write.csv(df, con, row.names = FALSE)
        close(con)
        p
      }, character(1), USE.NAMES = FALSE)
      files
    }
  )
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640004")
  mo <- suppressMessages(module_run(paper, "data_check"))
  expect_setequal(unique(downloaded), c("p01.csv.gz", "p06.csv.gz", "p12.csv.gz"))
  expect_match(mo$summary_text, "9 compressed files (.gz, .bz2 or .xz) were not downloaded",
               fixed = TRUE)
  expect_true(any(grepl("Not every file was opened: 9 files belong", mo$report, fixed = TRUE)))
  expect_length(unique(mo$table$source_file), 3)
  expect_false(grepl("could not be read because", mo$summary_text, fixed = TRUE))

  # one with other columns: every file is downloaded and read
  downloaded <- character(0)
  loc_dir <- withr::local_tempdir()
  cols <- function(nm) if (grepl("p12", nm)) c("id", "rt") else c("id", "rt", "acc")
  mo <- suppressMessages(module_run(paper, "data_check"))
  expect_length(unique(downloaded), 12)
  # (of the 11 on disk with the same columns 3 are read in full, and the one that differs)
  expect_length(unique(mo$table$source_file), 4)
}))

test_that("what unpacking adds to a repository's folder counts for its budget, archive by archive (#699, #839)", local({
  # Counted in each archive's own folder: counting the repository's whole
  # folder again after each of 9,072 archives took most of a check's time.
  withr::local_options(metacheck.repo_cache.session_dir = withr::local_tempdir(),
                       metacheck.repo_cache.dir = withr::local_tempdir())
  two_gz <- function(zenodo_url, ...) {
    out <- similar_zenodo_gz(zenodo_url)
    out$files <- list(out$files[[1]][1:2])
    out
  }
  unpacked_bytes <- NA_real_
  packed_bytes <- NA_real_
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = two_gz,
    download_repo_files = function(files, ...) {
      dir <- metacheck:::.repo_cache_subdir(files$repo_url[1], cache = FALSE)
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      files$file_location <- vapply(files$file_name, function(nm) {
        p <- file.path(dir, nm)
        csv <- withr::local_tempfile(fileext = ".csv")
        utils::write.csv(data.frame(id = 1:2000, rt = 1000 + 1:2000), csv, row.names = FALSE)
        unpacked_bytes <<- file.size(csv)
        con <- gzfile(p, "wb")
        writeBin(readBin(csv, "raw", file.size(csv)), con)
        close(con)
        packed_bytes <<- file.size(p)
        p
      }, character(1), USE.NAMES = FALSE)
      files
    }
  )
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640004")
  # room for both
  mo <- suppressWarnings(suppressMessages(module_run(paper, "data_check", max_download_size = 1)))
  expect_length(unique(mo$table$source_file), 2)
  expect_false(grepl("unpacked the smallest files", mo$summary_text, fixed = TRUE))

  # room for the two downloads and one of the unpacked files, not for both
  withr::local_options(metacheck.repo_cache.session_dir = withr::local_tempdir())
  mo <- suppressWarnings(suppressMessages(module_run(paper, "data_check",
                                                     max_download_size = (2 * packed_bytes + 1.5 * unpacked_bytes) / 1024^2)))
  expect_length(unique(mo$table$source_file), 1)
  expect_match(mo$summary_text, "unpacked the smallest files from p0[12].csv.gz up to the cap, 1 file omitted")
}))

test_that("data_check does not download zips like a sample that holds nothing it reads (#864)", local({
  rm(list = ls(.zip_peek_cache), envir = .zip_peek_cache)
  downloaded <- character(0)
  local_mocked_bindings(
    online = \(...) TRUE,
    zenodo_info = similar_zenodo,
    zip_peek = function(url, ...) data.frame(name = sub("[.]zip$", "", basename(dirname(url))), size = 1e8),
    download_repo_files = function(files, ...) {
      downloaded <<- c(downloaded, files$file_name)
      files$file_location <- NA_character_
      files
    }
  )
  paper <- test_paper(text = "The data are at https://doi.org/10.5281/zenodo.8640001")
  mo <- suppressMessages(module_run(paper, "data_check"))
  # the 9 zips repo_check did not open are like p01.edf.zip, whose .edf file
  # data_check does not read, so they are not downloaded
  expect_false(any(grepl("[.]zip$", downloaded)))
  s <- mo$structure
  z <- !is.na(s$similar_to) & grepl("[.]zip$", s$file_name)
  expect_equal(sum(z), 9)
  # and they are data files, as repo_check typed them, not unknown files
  expect_true(all(s$data_type[z] == "data"))
  expect_false(grepl("unknown", mo$summary_text, fixed = TRUE))
}))

test_that("a file like a sample does not count for the download limit (#864)", {
  f <- rbind(similar_listing(3, "csv", size = 2000), similar_listing(3, "edf.zip", size = 2e7))
  f$file_name <- make.unique(f$file_name)
  expect_true(all(.budget_counted(f)))
  f$similar_to <- c(NA, "x", "x", NA, "y", "y")
  expect_equal(.budget_counted(f), c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("the file list of data_check says why a file like a sample was not downloaded (#864)", {
  d <- withr::local_tempdir()
  f <- similar_listing(3, "csv", size = 2000)
  f$repo_url <- "https://osf.io/abcde"
  f$data_type <- "data"
  f$file_location <- NA_character_
  f$similar_to <- c(NA, f$file_url[1], f$file_url[1])
  out <- file.path(d, "p.manifest.json")
  .data_check_write_manifest(out, f, want = c(TRUE, FALSE, FALSE), gated = NULL,
                             paper_id = "p", download = "data",
                             max_file_size = 100, max_download_size = 500)
  m <- jsonlite::fromJSON(out)$files
  expect_true(all(grepl("like the files sampled", m$skip_reason[2:3])))
  expect_true(all(m$skip_intentional[2:3]))
  expect_false(grepl("like the files sampled", m$skip_reason[1]))
})

test_that("code_check does not open a zip repo_check took from a sample (#864)", local({
  peeked <- 0
  local_mocked_bindings(zip_peek = function(...) {
    peeked <<- peeked + 1
    NULL
  })
  f <- similar_listing(3)
  f$similar_to <- "https://files.osf.io/p00.edf.zip"
  out <- .code_expand_zip(f)
  expect_equal(peeked, 0)
  expect_equal(nrow(out), 3)
  # a zip without similar_to is opened as before
  f$similar_to[1] <- NA
  .code_expand_zip(f)
  expect_equal(peeked, 1)
}))

test_that("of many files on disk with the same columns 3 are read in full", {
  expect_error(.data_similar_on_disk(bad_arg, 1))
  dir <- withr::local_tempdir()
  # 12 participants in a folder each, with a table of trials and a table of ratings
  for (i in 1:12) {
    d <- file.path(dir, sprintf("p%02d", i))
    dir.create(d)
    utils::write.csv(data.frame(id = i, rt = 1:5, acc = 1), file.path(d, "trials.csv"), row.names = FALSE)
    utils::write.csv(data.frame(id = i, item = 1:5, answer = 3), file.path(d, if (i <= 9) "ratings.csv" else "other.csv"),
                     row.names = FALSE)
  }
  rel <- list.files(dir, recursive = TRUE)
  files <- data.frame(file_name = basename(rel), file_path = rel, file_location = file.path(dir, rel), file_url = NA_character_)
  like <- .data_similar_on_disk(files, seq_len(nrow(files)))
  trials <- grepl("trials", rel)
  # the tables of trials: the first, middle and last are read; the 12 tables of ratings have the same columns too
  expect_equal(sum(is.na(like[trials])), 3)
  expect_equal(unique(stats::na.omit(like[trials])), "p01/trials.csv")
  expect_equal(sum(is.na(like[!trials])), 3)
  # fewer than 10 alike: all are read
  expect_true(all(is.na(.data_similar_on_disk(files, which(trials)[1:9]))))
  # a file of another size is read
  utils::write.csv(data.frame(id = 1, rt = 1:5000, acc = 1), file.path(dir, "p01", "trials.csv"), row.names = FALSE)
  expect_equal(sum(is.na(.data_similar_on_disk(files, which(trials))[trials])), 4)
})

test_that(".program_record knows logs and lists of files, and leaves data alone", {
  dir <- withr::local_tempdir()
  kind <- function(lines, ext = "json") {
    f <- file.path(dir, paste0("x.", ext))
    writeLines(lines, f)
    .program_record(f)
  }
  # the log of an AI assistant, and of a program
  expect_equal(kind(c('{"type":"user","message":{"role":"user","content":"Read the data"}}',
                      '{"type":"assistant","uuid":"a","message":{"role":"assistant","usage":{"input_tokens":3}}}',
                      '{"type":"assistant","uuid":"b","message":{"role":"assistant"},"durationMs":12}'), "jsonl"), "log")
  expect_equal(kind(c('{"level":"info","time":1785186618,"message":"started"}',
                      '{"level":"error","time":1785186619,"message":"no such file"}'), "jsonl"), "log")
  expect_equal(kind(c('{"timestamp":"2026-10-06T00:12:01Z","type":"session_meta","payload":{"id":"a1"}}',
                      '{"timestamp":"2026-10-06T00:12:02Z","type":"event_msg","payload":{"model_context_window":258400}}'),
                    "jsonl"), "log")
  # lists of files
  expect_equal(kind('{"files":[{"path":"data/a.csv","sha256":"f62f0441c8c1903d87ac88a4c6c2c14ab4f5d926f957372a362e89e5d6211f61","size":12}]}'),
               "file list")
  expect_equal(kind('{"readonly":[{"source":"/opt/x/data/a.csv","target":"data/a.csv"}]}'), "file list")

  # data: trials, the events of an experiment, a conversation, posts, stimuli
  expect_true(is.na(kind('[{"trial_type":"stroop","rt":512},{"trial_type":"survey","response":"yes"}]')))
  expect_true(is.na(kind(c('{"event":"trial_started","time":1.2}', '{"event":"response","key":"f","time":1.9}'), "jsonl")))
  expect_true(is.na(kind('[{"type":"user","text":"Hello"},{"type":"assistant","text":"Hi"}]')))
  expect_true(is.na(kind(c('{"id":1,"created_at":"2026-01-02","text":"a post"}',
                           '{"id":2,"created_at":"2026-01-03","text":"a reply","reply_to":1}'), "jsonl")))
  expect_true(is.na(kind('[{"image":"img/a.png","condition":"old"},{"image":"img/b.png","condition":"new"}]')))
  # a log or a list of files with a measured value
  expect_true(is.na(kind(c('{"type":"item.completed","score":0.81}', '{"type":"turn.completed","text":"x"}'), "jsonl")))
  expect_true(is.na(kind('{"files":[{"path":"a.wav","md5":"0123456789abcdef0123456789abcdef","loudness":61.2}]}')))
  # the settings or the result of one run: a script may count them
  expect_true(is.na(kind('{"session_id":"R023","status":"byte_identical","exit_code":0}')))
  # not JSON, not complete, not there
  expect_true(is.na(kind("a,b\n1,2", "csv")))
  expect_true(is.na(kind('{"type":"item.completed"', "jsonl")))
  expect_true(is.na(kind(character(0), "jsonl")))
  expect_true(is.na(.program_record(file.path(dir, "none.json"))))
})

test_that(".program_record knows checksums and the logs of programs, not the recordings of experiments", {
  dir <- withr::local_tempdir()
  kind <- function(lines, ext = "log") {
    f <- file.path(dir, paste0("x.", ext))
    writeLines(lines, f)
    .program_record(f)
  }
  sha <- strrep("1165c1e6", 8)
  expect_equal(kind(c(paste0(sha, "  data/a.csv"), paste0(sha, " *b c.csv")), "sha256"), "checksums")
  expect_equal(kind(strrep("0a1b2c3d", 4), "md5"), "checksums")
  expect_equal(kind(paste0("SHA256 (a.csv) = ", sha), "sha256"), "checksums")
  expect_true(is.na(kind(c(paste0(sha, "  a.csv"), "a,b"), "sha256")))
  # checksums under another extension are not looked at
  expect_true(is.na(kind(sha, "txt")))

  expect_equal(kind(c("2026-09-08T00:28:22.577609Z ERROR codex_core::tools::router: verification failed",
                      '    "rings": 34, 0.21', "2026-09-08T00:28:23Z  INFO done")), "log")
  expect_equal(kind(c("2026-09-08 10:00:01,123 - root - INFO - reading a.csv", "2026-09-08 10:00:02,001 - root - WARNING - slow")), "log")
  expect_equal(kind("[2026-09-08 10:00:01] [error] no such file"), NA_character_)
  # PsychoPy, Presentation, a table
  expect_true(is.na(kind("12.5893 \tWARNING \tUser requested fullscreen with size [2560 1440]")))
  expect_true(is.na(kind(c("5.25 \tEXP \tCreated window1", "6.79 \tDATA \tKeypress: f"))))
  expect_true(is.na(kind(c("2026-01-02 10:00:01 INFO start", "2026-01-02 10:00:02 DATA Keypress: f"))))
  expect_true(is.na(kind(c("Scenario - dp_emo", "49\t601\tPicture\tinst\t17053185"))))
  expect_true(is.na(kind(c("subject,date,rt", "1,2020-11-16,512"))))
  # results: a value in an entry, or a table below it
  expect_true(is.na(kind("2026-01-02 10:00:01 INFO epoch 3 loss=0.23")))
  expect_true(is.na(kind("2026-01-02 10:00:01 INFO accuracy 0.81")))
  expect_true(is.na(kind(c("2026-01-02 10:00:01 INFO results", "a 12 13"))))
})
