test_that("file_category", {
  expect_true(is.function(metacheck::file_category))
  expect_no_error(helplist <- help(file_category, metacheck))

  # handle zero results and/or OSF down
  summary <- file_category(data.frame())
  expect_equal(nrow(summary), 0)

  # as vector
  contents <- c("a.csv", "b.R", "codebook.xlsx", "readme.txt", "ambiguous", "file.json")
  summary <- file_category(contents)
  obs <- summary$file_category
  # .json is "data" in file_types since 2026-10-13 (it was listed as both code
  # and data, which file_category() left undecided)
  exp <- c("data", "code", "codebook", "readme", NA, "data")
  expect_equal(obs, exp)

  # as data frame (an explicit "code;data" filetype is still left undecided)
  contents <- data.frame(
    name = c("a.csv", "b.R", "codebook.xlsx", "readme.txt", "ambiguous", "file.json"),
    category = c("code", "data", "data", "code", "code", NA),
    filetype = c("data", "code", "data", "text", "text", "code;data")
  )
  summary <- file_category(contents)
  obs <- summary$file_category
  # not currently categorising from category
  exp <- c("data", "code", "codebook", "readme", NA, NA)
  expect_equal(obs, exp)
})

test_that("data_classify_files recognises genomic sequence formats, compressed or not", {
  # Confirmed against real corpus files (data_availability validation) that
  # were falling through to "unknown", wrongly reading a paper as having no
  # data available when real sequencing data was genuinely present. The bare
  # extensions (.fasta/.fa/.fq/.fastq) are format-locked via .ext_registry
  # (data_classify_files()'s Tier 1), so they must be checked through that
  # function rather than file_category() alone, which does not consult
  # .ext_registry and has no entry for them on its own.
  contents <- c("sample.fasta", "sample.fa", "sample.fq", "sample.fastq",
               "sample.fasta.gz", "sample.fa.gz", "sample.fq.gz", "sample.fastq.gz")
  obs <- data_classify_files(contents)
  expect_equal(obs, rep("data", length(contents)))

  # A real archive with no data extension of its own must NOT be swept into
  # "data" by the same "data;archive" compound-type rule file_category() uses
  # for the .gz-compressed forms above -- that rule only fires when the
  # filename ALSO matches a genuine data extension.
  expect_equal(data_classify_files("random_archive.tar.gz"), "unknown")
  expect_equal(data_classify_files("random.gz"), "unknown")

  # A single compressed file is typed as the file inside it (#648): .dat is
  # not format-locked, but the crosswalk makes "sample.dat" data, and so
  # "sample.dat.gz" too.
  expect_equal(data_classify_files("sample.dat.gz"), data_classify_files("sample.dat"))
})

test_that("data_classify_files types build files, notices, Stata help and compressed files (#648)", {
  x <- c("Makefile", "Dockerfile", "Snakefile_inflation", "Makefile.win", "postBuild",
         "NOTICE", "NEWS", "CHANGELOG", "asdoc.sthlp", "estadd.hlp",
         "scan.nii.gz", "trials.csv.gz", "ids.txt.xz",
         # not changed: a type found otherwise, an archive, an unknown format
         "makefile.txt", "news.md", "pkg.tar.gz", "reads.wxyz.gz", "newsletter")
  expect_equal(data_classify_files(x), c(
    rep("code", 5), rep("documentation", 5), "data", "data", "documentation",
    "documentation", "documentation", "unknown", "unknown", "unknown"))
  # .bed (genomic intervals) is data in file_types, so its compressed form is too
  expect_equal(data_classify_files(c("reads.bed", "reads.bed.gz")), c("data", "data"))
  # a compressed file in a folder is typed with its path, as the file inside
  expect_equal(data_classify_files("x.gz", "raw/x.gz"), "unknown")
  expect_equal(data_classify_files("trials.txt.gz", "data/trials.txt.gz"),
               data_classify_files("trials.txt", "data/trials.txt"))
  # a file of an unknown type is not a naming problem
  expect_equal(nrow(check_file_naming("model.joblib", data_type = "unknown")), 0L)
})

test_that("data_classify_files does not make media files code for a code folder", {
  p <- c("ecind.famous.b code.zip/images/ah1.jpg", "scripts/beep.wav",
         "code/demo.mp4", "code/head.obj", "code/fonts/arial.otf",
         "code/analysis.R", "data/faces/ah1.jpg", "code/notes.txt")
  expect_equal(data_classify_files(basename(p), p),
               c(rep("materials", 5), "code", "data", "code"))
  # listed with the media in file_types, but not media in a code folder
  q <- c("code/case.scad", "code/print.gcode", "code/model.mod",
         "code/talk.srt", "code/route.gpx")
  expect_equal(data_classify_files(basename(q), q), rep("code", 5))
})

test_that("add_filetype", {
  # edge case classification
  files <- c(
    "datarelease.pdf" = "text",    # pdf cannot be data or code
    "my_r_code.pdf" = "text",
    "data.sas" = "stats",          # sas is always code
    "codebook.sas" = "stats",
    "codebook.pdf" = "text"
  )
  ft <- filetype(names(files))
  expect_equal(ft, files)
})

test_that("filetype gives NA, not the text 'NA', for a name without a known extension", {
  ft <- filetype(c("README", "data.csv", "x.unknownext"))
  expect_equal(unname(ft), c(NA, "data", NA))
  expect_true(is.na(filetype("README")))
  # a file without a type is classified as before
  expect_equal(file_category(data.frame(name = "README", filetype = filetype("README")))$file_category,
               file_category(data.frame(name = "README", filetype = "NA"))$file_category)
})

test_that("edge case summarise", {
  # edge case classification
  # category is from OSF, so can be: analysis, communication, data, hypothesis, instrumentation, methods and measures, procedure, project, software, other, but mostly uncategorized (NA)
  contents <- dplyr::tribble(
    ~name,              ~category, ~classify,
    "datarelease.pdf",  NA,         NA,        # pdf cannot be data or code
    "data.pdf",         "data",     NA,        # what about qual data?
    "my_r_code.pdf",    NA,         NA,
    "readme.xls",       "project",  "readme",    # is an xls file always data?
    "data.sas",         NA,         "code",    # sas is always code
    "codebook.sas",     NA,         "codebook",
    "readme.sas",       NA,         "readme",
    "codebook.pdf",     NA,         "codebook" # not a great format but possible
  )
  contents$filetype <- filetype(contents$name)

  summary <- file_category(contents)
  expect_equal(summary$file_category, contents$classify)
})

test_that("README names, including read.me (#487)", {
  readmes <- c("README.md", "README_data.txt", "Read_me.txt", "READ ME.pdf", "read-me.txt",
               "read.me.txt", "READ.ME", "DataReadMe.txt", "27README", "Lange.et.al.2021_readme.txt")
  expect_true(all(.is_readme_name(readmes)))
  expect_true(all(file_category(readmes)$file_category == "readme"))
  # Dryad 10.5061/dryad.dt7bh4b keeps its README as read.me.txt
  expect_equal(.data_doc_role("read.me.txt"), "readme")

  # the dotted form only as a whole word
  not_readmes <- c("spread.means.csv", "thread.metadata.csv", "bread.me", "data.csv")
  expect_false(any(.is_readme_name(not_readmes)))
})

test_that("names that are not valid UTF-8 are classified, not refused (U76)", {
  bad <- c("a.csv", rawToChar(as.raw(c(0x62, 0xff, 0x2e, 0x74, 0x78, 0x74))))  # "b<ff>.txt"
  expect_equal(filetype(bad), setNames(c("data", "text"), bad))  # named as given
  fc <- file_category(bad)
  expect_equal(fc$filetype[[2]], "text")
  expect_identical(fc$name, bad)          # names kept as given
  expect_length(data_classify_files(bad), 2)
  cfn <- check_file_naming(bad)
  expect_true(bad[2] %in% cfn$file_name)  # returned as given, so callers can match
})

test_that("check_file_naming() names paths that differ only in capital letters, per repository (#700)", {
  p <- c("names/case/Data.csv", "names/case/data.csv", "b.csv")
  out <- check_file_naming(basename(p), p, repo = "r")
  clash <- out[out$rule == "case-clash", ]
  expect_equal(clash$file_name, p[1:2])
  expect_equal(unique(clash$severity), "bad")
  expect_match(clash$detail[1], "differs only in capital letters from names/case/data.csv")
  # in two repositories they do not clash
  out <- check_file_naming(c("a.csv", "A.csv"), repo = c("r", "s"))
  expect_false("case-clash" %in% out$rule)
})

test_that("check_file_naming() lists the files in the order given, each file's rules in a fixed order", {
  # all names are checked at once (.file_naming_check_names()); the result is
  # the same as when each file was checked on its own
  out <- check_file_naming(c("my file.csv", "ok.R", "r\u00e9sum\u00e9 (2).txt", "s1.csv", "s10.csv", "t2.csv"))
  expect_equal(out$file_name, c("my file.csv", rep("r\u00e9sum\u00e9 (2).txt", 3), "s1.csv"))
  expect_equal(out$rule, c("spaces", "spaces", "special-characters", "diacritics", "zero-padding"))
  expect_equal(out$severity, c(rep("bad", 4), "suggestion"))
  expect_match(out$detail[5], "pad to 2 digits")
  expect_equal(nrow(check_file_naming(c("clean.csv", "also_clean.R"))), 0)
  expect_equal(nrow(.file_naming_check_names(character(0))), 0)
})

test_that("check_file_naming() compares numbering only among the files of one folder of one repository", {
  # fig1.png in one repository was marked because another held fig10.png
  two_repos <- check_file_naming(c("fig1.png", "fig10.png"),
                                 file_path = c("fig1.png", "fig10.png"), repo = c("r", "s"))
  expect_false("zero-padding" %in% two_repos$rule)
  two_folders <- check_file_naming(c("fig1.png", "fig10.png"),
                                   file_path = c("study1/fig1.png", "study2/fig10.png"), repo = "r")
  expect_false("zero-padding" %in% two_folders$rule)
  # in one folder they are siblings, as before
  one_folder <- check_file_naming(c("fig1.png", "fig10.png"),
                                  file_path = c("study1/fig1.png", "study1/fig10.png"), repo = "r")
  expect_equal(one_folder$file_name[one_folder$rule == "zero-padding"], "fig1.png")
  # names given without folders are compared with each other, as before
  expect_equal(check_file_naming(c("fig1.png", "fig10.png"))$rule, "zero-padding")
})

test_that("the files of survey programs have the type survey", {
  survey <- c("qsf", "lss", "lsa", "lsg", "lsq", "lsl", "sss", "mdd", "fmf", "qes", "epx")
  expect_equal(unname(filetype(paste0("study.", survey))), rep("survey", length(survey)))
  expect_equal(unname(filetype("Study.QSF")), "survey")
  # one type per extension, so a join on the extension adds no rows
  expect_false(any(duplicated(metacheck::file_types$ext)))

  # in the data check a questionnaire is materials; a Qualtrics or LimeSurvey
  # file, which parse_qsf() and parse_lss() read as a codebook, is documentation
  cl <- data_classify_files(c("study1.qsf", "study1.lss", "study1.qes"))
  expect_equal(cl, c("documentation", "documentation", "materials"))
  # .dcf is not a survey file: RStudio writes its publishing records in it
  expect_true(is.na(filetype("Document.dcf")))
})

test_that("frequent extensions of research deposits have a type, and one the data check agrees with", {
  expect_equal(unname(filetype(c("map.shp", "map.dbf", "seq.fasta", "tree.nwk", "model.stan",
                                 "refs.bib", "CITATION.cff", "paper.sty", "task.psyexp",
                                 "task.osexp", "lib.so", ".gitattributes"))),
               c("data", "data", "data", "data", "code", "reference", "reference",
                 "typesetting", "experiment", "experiment", "exec", "config"))
  # every type has a class in the data check
  expect_true(all(unique(metacheck::file_types$type) %in% names(metacheck:::.file_type_crosswalk)))
  # the class the data check gives is the class of the type, for the added extensions
  ext <- c("shp", "fasta", "newick", "sqlite3", "stan", "pyx", "bib", "ris", "sty", "latex",
           "psyexp", "es3", "so", "pyd", "conf")
  type <- metacheck::file_types$type[match(ext, metacheck::file_types$ext)]
  expect_equal(data_classify_files(paste0("file.", ext)),
               unname(metacheck:::.file_type_crosswalk[type]))
  expect_false(any(duplicated(metacheck::file_types$ext)))
})
