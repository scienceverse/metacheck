test_that("repo_file_metadata writes an RO-Crate that describes every file and variable", {
  repo <- demofile("repo")
  out <- withr::local_tempdir()
  path <- repo_file_metadata(repo, out, url = "https://example.org/repository", quiet = TRUE)
  expect_equal(basename(path), "ro-crate-metadata.json")
  crate <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  graph <- crate[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  id <- vapply(graph, `[[`, "", "@id")

  # what RO-Crate 1.3 requires: the descriptor and a root with these fields
  expect_equal(graph[[which(id == "ro-crate-metadata.json")]]$conformsTo[["@id"]], "https://w3id.org/ro/crate/1.3")
  root <- graph[[which(id == "./")]]
  expect_true(all(c("@type", "name", "description", "datePublished", "license") %in% names(root)))
  expect_match(root$datePublished, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  expect_match(root$dateModified, "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$")
  expect_equal(root$url, "https://example.org/repository")

  # every file, with its size and hash
  files <- list.files(repo, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  expect_setequal(id[type == "File"], files)
  expect_setequal(vapply(root$hasPart, `[[`, "", "@id"), files)
  csv <- graph[[which(id == "data/raw/stroop_raw.csv")]]
  expect_equal(csv$sha256, .sha256_file(file.path(repo, "data/raw/stroop_raw.csv")))
  expect_equal(csv$contentSize, as.character(file.size(file.path(repo, "data/raw/stroop_raw.csv"))))
  expect_equal(csv$encodingFormat, "text/csv")
  expect_equal(csv[["metacheck:dataType"]], "data")

  # a data table: its rows and its variables, named as DDI names them
  rows <- nrow(utils::read.csv(file.path(repo, "data/raw/stroop_raw.csv")))
  expect_equal(csv$caseQuantity, rows)
  vars <- graph[type == "PropertyValue"]
  mine <- Filter(function(v) v[["metacheck:sourceFile"]][["@id"]] == "data/raw/stroop_raw.csv", vars)
  expect_equal(length(mine), csv[["metacheck:variableCount"]])
  expect_setequal(vapply(mine, `[[`, "", "@id"), vapply(csv[["metacheck:variables"]], `[[`, "", "@id"))
  expect_setequal(vapply(mine, `[[`, "", "name"), names(utils::read.csv(file.path(repo, "data/raw/stroop_raw.csv"))))
  expect_true(all(vapply(vars, function(v) !is.null(v$classificationLevel), logical(1))))
  expect_false(any(grepl("measurementLevel|metacheck:statistics", unlist(lapply(vars, names)))))
  expect_setequal(vapply(root$variableMeasured, `[[`, "", "@id"), vapply(vars, `[[`, "", "@id"))
  # a label from the codebook in the repository
  expect_true(any(vapply(vars, function(v) !is.null(v$description), logical(1))))

  # every DDI name used is declared in the context
  context <- crate[["@context"]][[2]]
  expect_equal(context$ddi, "https://ddialliance.org/Specification/DDI-Lifecycle/3.3/")
  used <- intersect(unique(unlist(lapply(graph, names))), names(.repo_metadata_ddi_terms))
  expect_true(all(used %in% names(context)))
  expect_true(all(c("caseQuantity", "classificationLevel", "summaryStatistic") %in% used))
})

test_that("a path with a space is written as a valid identifier", {
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "my data"))
  utils::write.csv(data.frame(a = 1:3, b = c("x", "y", "z")), file.path(repo, "my data", "file one.csv"), row.names = FALSE)
  out <- withr::local_tempdir()
  crate <- jsonlite::fromJSON(repo_file_metadata(repo, out, quiet = TRUE), simplifyVector = FALSE)
  id <- vapply(crate[["@graph"]], `[[`, "", "@id")
  expect_true("my%20data/file%20one.csv" %in% id)
  file <- crate[["@graph"]][[which(id == "my%20data/file%20one.csv")]]
  expect_equal(file$name, "file one.csv")
  expect_equal(file$caseQuantity, 3)
  expect_equal(file[["metacheck:variableCount"]], 2)
})

test_that("repo_archive_pack can write the description, marking what is stored", {
  repo <- withr::local_tempdir()
  utils::write.csv(data.frame(a = 1:20, b = rnorm(20)), file.path(repo, "values.csv"), row.names = FALSE)
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 1:40)), file.path(repo, "figure.png"))
  inner <- withr::local_tempdir()
  writeLines("x <- 1", file.path(inner, "analysis.R"))
  withr::with_dir(inner, utils::zip(file.path(repo, "code.zip"), "analysis.R", flags = "-q"))
  skip_if_not(file.exists(file.path(repo, "code.zip")), "no zip program")

  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, metadata = TRUE, quiet = TRUE)
  expect_true(file.exists(file.path(arc, "ro-crate-metadata.json")))
  graph <- jsonlite::fromJSON(file.path(arc, "ro-crate-metadata.json"), simplifyVector = FALSE)[["@graph"]]
  id <- vapply(graph, `[[`, "", "@id")
  expect_true(graph[[which(id == "values.csv")]][["metacheck:stored"]])
  expect_false(graph[[which(id == "figure.png")]][["metacheck:stored"]])
  expect_equal(graph[[which(id == "figure.png")]][["metacheck:notStoredReason"]], "image, sound or video")
  # the file inside the downloaded archive is described too
  member <- graph[[which(id == "code.zip.contents/analysis.R")]]
  expect_true(member[["metacheck:stored"]])
  expect_equal(member$sha256, x$sha256[x$path == "code.zip.contents/analysis.R"])
  # the archive still restores, with the description beside it
  res <- repo_archive_unpack(arc, withr::local_tempdir(), quiet = TRUE)
  expect_true(all(res$restored))
})

test_that("files unpacked from a downloaded archive in the cache are described too", {
  repo <- withr::local_tempdir()
  inside <- file.path(repo, ".archive_members", "download-1.contents", "project")
  dir.create(inside, recursive = TRUE)
  utils::write.csv(data.frame(id = 1:12, score = c(1:11, NA)), file.path(inside, "scores.csv"), row.names = FALSE)
  writeLines("x <- 1", file.path(inside, "analysis.R"))
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), quiet = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  id <- vapply(graph, `[[`, "", "@id")
  csv <- graph[[which(id == ".archive_members/download-1.contents/project/scores.csv")]]
  expect_equal(csv$caseQuantity, 12)
  expect_equal(csv[["metacheck:variableCount"]], 2)
  expect_equal(csv[["metacheck:dataType"]], "data")
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), graph)
  expect_setequal(vapply(vars, `[[`, "", "name"), c("id", "score"))
  expect_true(all(vapply(vars, function(v) v[["metacheck:sourceFile"]][["@id"]], "") == csv[["@id"]]))
})

test_that("files unpacked from an archive in the folder of one of a paper's repositories are described too", {
  # the downloads for a paper: one folder per repository, each with its own
  # .archive_members (download_repo_files())
  full <- withr::local_tempdir()
  inside <- file.path(full, "doi.org_10.5281_zenodo.1", ".archive_members", "zenodo.org_files_all.zip.contents", "data")
  dir.create(inside, recursive = TRUE)
  utils::write.csv(data.frame(id = 1:12, score = c(1:11, NA)), file.path(inside, "scores.csv"), row.names = FALSE)
  dir.create(file.path(full, "osf.io_abcde"))
  utils::write.csv(data.frame(age = 20:29), file.path(full, "osf.io_abcde", "ages.csv"), row.names = FALSE)
  expect_equal(metacheck:::.repo_metadata_roots(full),
               c("", "doi.org_10.5281_zenodo.1/.archive_members/zenodo.org_files_all.zip.contents"))
  graph <- jsonlite::fromJSON(repo_file_metadata(full, withr::local_tempdir(), quiet = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  id <- vapply(graph, `[[`, "", "@id")
  csv <- graph[[which(id == "doi.org_10.5281_zenodo.1/.archive_members/zenodo.org_files_all.zip.contents/data/scores.csv")]]
  expect_equal(csv$caseQuantity, 12)
  expect_equal(csv[["metacheck:variableCount"]], 2)
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), graph)
  expect_setequal(vapply(vars, `[[`, "", "name"), c("id", "score", "age"))
  # no folder of unpacked archives: the folder alone
  expect_equal(metacheck:::.repo_metadata_roots(file.path(full, "osf.io_abcde")), "")
})

test_that("with the list of contents, only the files it lists are described and the stored hashes are reused (#763)", {
  repo <- withr::local_tempdir()
  utils::write.csv(data.frame(a = 1:5), file.path(repo, "values.csv"), row.names = FALSE)
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 1:40)), file.path(repo, "figure.png"))
  dir.create(file.path(repo, "node_modules", "pkg"), recursive = TRUE)
  writeLines("{}", file.path(repo, "node_modules", "pkg", "package.json"))
  arc <- file.path(withr::local_tempdir(), "archive")
  ct <- repo_archive_pack(repo, arc, metadata = FALSE, quiet = TRUE)
  expect_false(ct$keep[ct$path == "node_modules/pkg/package.json"])
  # the hashing of files is counted: the stored file's hash comes from the
  # list, the picture is hashed, the installed software is not
  hashed <- character(0)
  local_mocked_bindings(.sha256_file = function(path) {
    hashed <<- c(hashed, path)
    rep("0", length(path))
  })
  out <- withr::local_tempdir()
  expect_message(repo_file_metadata(repo, out, contents = ct), "checks on the folder")
  expect_equal(basename(hashed), "figure.png")
  graph <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"), simplifyVector = FALSE)[["@graph"]]
  id <- vapply(graph, `[[`, "", "@id")
  expect_equal(graph[[which(id == "values.csv")]]$sha256, ct$sha256[ct$path == "values.csv"])
  soft <- graph[[which(id == "node_modules/pkg/package.json")]]
  expect_null(soft$sha256)
  expect_false(soft[["metacheck:stored"]])
  expect_match(soft[["metacheck:notStoredReason"]], "installed software")
})

test_that("the variables of a spreadsheet's sheets link to the spreadsheet, with their sheet (#789)", {
  skip_if_not_installed("openxlsx")
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "data"))
  openxlsx::write.xlsx(list(young = data.frame(id = 1:3, score = c(4, 5, 6)),
                            old = data.frame(id = 4:7, score = c(17, 18, 19, 20))),
                       file.path(repo, "data", "scores.xlsx"))
  openxlsx::write.xlsx(data.frame(rt = c(500, 510)), file.path(repo, "data", "one.xlsx"))
  out <- withr::local_tempdir()
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, out, quiet = TRUE), simplifyVector = FALSE)[["@graph"]]
  id <- vapply(graph, `[[`, "", "@id")
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  vars <- graph[type == "PropertyValue"]
  src <- vapply(vars, function(v) v[["metacheck:sourceFile"]][["@id"]] %||% NA_character_, "")
  sheet <- vapply(vars, function(v) v[["metacheck:sheet"]] %||% NA_character_, "")
  name <- vapply(vars, `[[`, "", "name")

  # every variable links to a file of the crate
  expect_true(all(src %in% id))
  mine <- src == "data/scores.xlsx"
  expect_equal(sort(paste(sheet[mine], name[mine])), c("old id", "old score", "young id", "young score"))
  file <- graph[[which(id == "data/scores.xlsx")]]
  expect_equal(file[["metacheck:variableCount"]], 4)
  expect_setequal(vapply(file[["metacheck:variables"]], `[[`, "", "@id"),
                  vapply(vars[mine], `[[`, "", "@id"))
  # the sheets have their own number of rows, so the file has none
  expect_null(file$caseQuantity)
  # each sheet's column has its own example values
  ex <- vapply(vars, function(v) v[["metacheck:sampleValues"]] %||% NA_character_, "")
  expect_match(ex[mine & sheet == "old" & name == "score"], "17")
  expect_no_match(ex[mine & sheet == "young" & name == "score"], "17")

  # a spreadsheet with one table: its variables, without a sheet, and its rows
  one <- graph[[which(id == "data/one.xlsx")]]
  expect_equal(one[["metacheck:variableCount"]], 1)
  expect_equal(one$caseQuantity, 2)
  expect_true(is.na(sheet[src == "data/one.xlsx"]))
})

test_that("without a paper, the RO-Crate has the fields for the authors to fill in, as FAIR_repo() writes them", {
  out <- withr::local_tempdir()
  crate <- jsonlite::fromJSON(repo_file_metadata(demofile("repo"), out, quiet = TRUE), simplifyVector = FALSE)
  g <- crate[["@graph"]]
  by_id <- stats::setNames(g, vapply(g, `[[`, "", "@id"))
  root <- by_id[["./"]]
  expect_equal(root$author, "unknown")
  # the repository's LICENSE file, as FAIR_repo() gives it
  expect_equal(root$license[["@id"]], "LICENSE")
  expect_setequal(vapply(root$about, `[[`, "", "@id"),
                  c("#study-design", "#lifecycle-collection", "#lifecycle-processing"))
  expect_equal(by_id[["#lifecycle-collection"]]$obtainedDate, list("unknown"))
  expect_equal(by_id[["#lifecycle-processing"]]$description, "unknown")
  expect_equal(by_id[["#study-design"]]$dataCollectionMethodology, list("unknown"))
  # every term used is declared, and every @id referred to is described
  context <- crate[["@context"]][[2]]
  used <- intersect(unique(unlist(lapply(g, names))), c(names(.repo_metadata_ddi_terms), names(.rocrate_study_terms)))
  expect_true(all(used %in% names(context)))
  flat <- unlist(g)
  refs <- unique(unname(flat[grepl("@id$", names(flat))]))
  expect_setequal(setdiff(refs, names(by_id)), "https://w3id.org/ro/crate/1.3")
  expect_false(file.exists(file.path(out, "dataset_description.json")))
})

test_that("with a paper, the RO-Crate has its title, authors, citation and CRediT roles", {
  out <- withr::local_tempdir()
  p <- test_paper("x")
  p$info$title <- "A test paper"
  p$info$doi <- "10.1234/abc"
  p$author <- data.frame(given = c("Ann", "Bob"), family = c("Lee", "Kim"),
                         email = c("ann@x.org", NA), corresponding = c(TRUE, FALSE),
                         orcid = c("0000-0001-2345-6789", NA))
  crate <- jsonlite::fromJSON(repo_file_metadata(demofile("repo"), out, paper = p, quiet = TRUE),
                              simplifyVector = FALSE)
  g <- crate[["@graph"]]
  by_id <- stats::setNames(g, vapply(g, `[[`, "", "@id"))
  root <- by_id[["./"]]
  expect_equal(root$name, "A test paper")
  expect_equal(root$citation[["@id"]], "https://doi.org/10.1234/abc")
  expect_equal(by_id[["https://doi.org/10.1234/abc"]][["@type"]], "ScholarlyArticle")
  expect_setequal(vapply(root$author, `[[`, "", "@id"), c("https://orcid.org/0000-0001-2345-6789", "#author-2"))
  expect_equal(by_id[["https://orcid.org/0000-0001-2345-6789"]]$email, "ann@x.org")
  expect_equal(by_id[["mailto:ann@x.org"]]$contactType, "corresponding author")
  roles <- Filter(function(e) identical(e[["@type"]], "Role"), g)
  expect_length(roles, 2)
  expect_true(all(c("#credit-1", "#credit-2") %in% vapply(root$about, `[[`, "", "@id")))
  expect_error(repo_file_metadata(demofile("repo"), out, paper = "not a paper"), "paper object")
})

test_that("psychds = TRUE also writes the variables with Psych-DS's names", {
  out <- withr::local_tempdir()
  crate <- jsonlite::fromJSON(repo_file_metadata(demofile("repo"), out, psychds = TRUE, quiet = TRUE),
                              simplifyVector = FALSE)
  desc <- jsonlite::fromJSON(file.path(out, "dataset_description.json"), simplifyVector = FALSE)
  expect_match(desc[["@context"]], "^https://schema.org/?$")
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue"), crate[["@graph"]])
  expect_equal(length(desc$variableMeasured), length(vars))
  expect_setequal(vapply(desc$variableMeasured, `[[`, "", "name"), vapply(vars, `[[`, "", "name"))
  # the demo repository's own dataset_description.json is completed: its
  # authors' text is kept, first, and the variables it did not list are added
  own <- jsonlite::fromJSON(file.path(demofile("repo"), "dataset_description.json"), simplifyVector = FALSE)
  expect_equal(desc$name, own$name)
  expect_equal(desc$creator, own$creator)
  first <- desc$variableMeasured[seq_along(own$variableMeasured)]
  expect_equal(Map(function(v, o) v[names(o)], first, own$variableMeasured), own$variableMeasured)
  expect_equal(desc[["@context"]], own[["@context"]])
  expect_true(all(vapply(first, function(v) !is.null(v[["metacheck:measurementLevel"]]), logical(1))))
  # schema.org's names and metacheck's, not DDI's: a Psych-DS file's context is schema.org alone
  keys <- unique(unlist(lapply(desc$variableMeasured, names)))
  expect_false(any(c("classificationLevel", "summaryStatistic", "codeList", "concept") %in% keys))
  expect_true("metacheck:measurementLevel" %in% keys)
  expect_true(all(vapply(desc$variableMeasured, function(v) v[["metacheck:sourceFile"]], "") %in%
                    c("data/raw/stroop_raw.csv", "data/stroop_data.csv")))
})

# a paper with a reference list: one reference matched in Crossref, one only
# as read, one given twice, and one that is the paper itself
refs_paper <- function(doi = "10.1234/own") {
  # the demo paper, so the checks FAIR_repo() runs on its text work; its
  # reference list replaced, the references' texts added to its text
  p <- demopaper("stroop_effect")
  p$info$title <- "A paper with references"
  p$info$doi <- if (is.null(doi)) NA_character_ else doi
  ids <- max(p$text$text_id) + 1:4
  added <- p$text[rep(1, 4), , drop = FALSE]
  added$text_id <- ids
  added$text <- c("Bates, D. (2015). Fitting linear mixed-effects models. JSS.",
                  "Smith, A. (2020). A report.", "Bates again.", "Own, A. (2024). Ourselves.")
  p$text <- rbind(p$text, added)
  p$bib_match <- NULL
  p$bib <- data.frame(bib_id = 1:4, text_id = ids, bib_type = c("article", "techreport", "article", "article"),
                      doi = c("10.18637/JSS.V067.I01", NA, "https://doi.org/10.18637/jss.v067.i01", "10.1234/own"),
                      title = c("Fitting mixed models", "A report", "Fitting mixed models", "Ourselves"),
                      authors = c("Bates, D; Maechler, M", "Smith, A", "Bates, D", "Own, A"),
                      year = c(2015L, 2020L, 2015L, 2024L), container = c("J Stat Softw", NA, "J Stat Softw", "Journal"),
                      volume = c("67", NA, "67", NA), issue = c("1", NA, "1", NA),
                      first_page = c("1", NA, "1", NA), last_page = c("48", NA, "48", NA), url = NA)
  m <- data.frame(bib_id = 1L, service = "crossref", bib_type = "article", doi = "10.18637/jss.v067.i01",
                  title = "Fitting Linear Mixed-Effects Models Using lme4", year = 2015L,
                  container = "Journal of Statistical Software", volume = "67", issue = "1",
                  first_page = "1", last_page = "48", url = NA)
  m$authors <- list(data.frame(given = c("Douglas", "Martin"), family = c("Bates", "M\u00e4chler")))
  p$bib_match <- m
  p
}

test_that("the RO-Crate lists the works the paper cites, as Crossref matched them or as read", {
  out <- withr::local_tempdir()
  g <- jsonlite::fromJSON(repo_file_metadata(demofile("repo"), out, paper = refs_paper(), quiet = TRUE),
                          simplifyVector = FALSE)[["@graph"]]
  by_id <- stats::setNames(g, vapply(g, `[[`, "", "@id"))
  art <- by_id[["https://doi.org/10.1234/own"]]
  # the same work twice is one entity; the paper does not cite itself
  expect_setequal(vapply(art$citation, `[[`, "", "@id"),
                  c("https://doi.org/10.18637/jss.v067.i01", "#reference-2"))
  lme4 <- by_id[["https://doi.org/10.18637/jss.v067.i01"]]
  expect_equal(lme4[["@type"]], "ScholarlyArticle")
  expect_equal(lme4$name, "Fitting Linear Mixed-Effects Models Using lme4")
  expect_equal(unlist(lme4$author), c("Bates, Douglas", "M\u00e4chler, Martin"))
  expect_equal(lme4[["metacheck:referenceSource"]], "Crossref")
  expect_equal(lme4[["metacheck:referenceText"]], "Bates, D. (2015). Fitting linear mixed-effects models. JSS.")
  expect_equal(lme4$pagination, "1-48")
  expect_equal(by_id[[lme4$isPartOf[["@id"]]]]$name, "Journal of Statistical Software")
  report <- by_id[["#reference-2"]]
  expect_equal(report[["@type"]], "Report")
  expect_equal(report[["metacheck:referenceSource"]], "the paper")
  expect_equal(unlist(report$author), "Smith, A")
  # every @id referred to is described
  flat <- unlist(g)
  refs <- unique(unname(flat[grepl("@id$", names(flat))]))
  expect_setequal(setdiff(refs, names(by_id)), "https://w3id.org/ro/crate/1.3")
})

test_that("a paper with references but no DOI is the entity #paper", {
  out <- withr::local_tempdir()
  g <- jsonlite::fromJSON(repo_file_metadata(demofile("repo"), out, paper = refs_paper(doi = NULL), quiet = TRUE),
                          simplifyVector = FALSE)[["@graph"]]
  by_id <- stats::setNames(g, vapply(g, `[[`, "", "@id"))
  expect_equal(by_id[["./"]]$citation[["@id"]], "#paper")
  expect_length(by_id[["#paper"]]$citation, 3)
})

test_that("FAIR_repo writes the works the paper cites as repo_file_metadata does", {
  withr::local_options(metacheck.llm.use = FALSE)
  out <- file.path(withr::local_tempdir(), "out")
  suppressMessages(FAIR_repo(demofile("repo"), output_dir = out, paper = refs_paper()))
  g <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"), simplifyVector = FALSE)[["@graph"]]
  by_id <- stats::setNames(g, vapply(g, `[[`, "", "@id"))
  expect_setequal(vapply(by_id[["https://doi.org/10.1234/own"]]$citation, `[[`, "", "@id"),
                  c("https://doi.org/10.18637/jss.v067.i01", "#reference-2"))
  expect_equal(by_id[["https://doi.org/10.18637/jss.v067.i01"]][["metacheck:referenceSource"]], "Crossref")
})

test_that("every variable has a level, its counts and, where values repeat, their frequencies", {
  withr::local_options(metacheck.llm.use = FALSE)
  set.seed(2)
  n <- 60
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "data"))
  utils::write.csv(data.frame(
    pid = sprintf("P%03d", seq_len(n)),
    sex = sample(c("female", "male", "other"), n, TRUE, c(.5, .4, .1)),
    children = sample(0:4, n, TRUE),
    score = round(stats::rnorm(n), 2),
    comment = vapply(seq_len(n), function(i)
      paste(sample(c("this", "study", "was", "long", "and", "rather", "interesting", "to", "do"), 12, TRUE),
            collapse = " "), "")),
    file.path(repo, "data", "study.csv"), row.names = FALSE)
  out <- withr::local_tempdir()
  suppressMessages(repo_file_metadata(repo, out, quiet = TRUE))
  graph <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"),
                              simplifyVector = FALSE)[["@graph"]]
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue") &&
                   !is.null(e[["metacheck:sourceFile"]]), graph)
  v <- stats::setNames(vars, vapply(vars, `[[`, "", "name"))
  # no variable is without a level or without its counts
  expect_true(all(vapply(vars, function(e) !is.null(e$classificationLevel), TRUE)))
  expect_true(all(vapply(vars, function(e) !is.null(e$summaryStatistic$n_unique), TRUE)))
  # text categories: every value with how often it occurs
  expect_equal(v$sex$classificationLevel, "nominal")
  expect_setequal(names(v$sex$categoryStatistic), c("female", "male", "other"))
  expect_equal(sum(unlist(v$sex$categoryStatistic)), n)
  expect_equal(v$sex$summaryStatistic$mode, names(which.max(unlist(v$sex$categoryStatistic))))
  expect_setequal(strsplit(v$sex$valuePattern, "|", fixed = TRUE)[[1]], c("female", "male", "other"))
  # a few whole numbers: frequencies and statistics, the level not known
  expect_equal(v$children$classificationLevel, "unknown")
  expect_equal(v$children[["metacheck:shape"]], "few whole numbers")
  expect_null(v$children[["metacheck:levelEvidence"]])
  expect_equal(sum(unlist(v$children$categoryStatistic)), n)
  expect_false(is.null(v$children$summaryStatistic$mean))
  # decimals: interval or ratio, with what that rests on
  expect_equal(v$score$classificationLevel, "continuous")
  expect_equal(v$score[["metacheck:levelEvidence"]], "numbers with decimals or many values")
  # the values of an identifier and of free text are not copied
  for (name in c("pid", "comment")) {
    expect_null(v[[name]]$categoryStatistic)
    expect_null(v[[name]]$summaryStatistic$mode)
    expect_null(v[[name]][["metacheck:sampleValues"]])
    expect_null(v[[name]]$valuePattern)
  }
  expect_equal(v$pid[["metacheck:role"]], "identifier")
  expect_equal(v$comment[["metacheck:shape"]], "free text")
  # the DDI name for the frequencies is declared
  context <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"),
                                simplifyVector = FALSE)[["@context"]][[2]]
  expect_equal(context$categoryStatistic, "ddi:CategoryStatistic")
})

test_that("the values of a column that data_check flags as personal are not copied (#368)", {
  withr::local_options(metacheck.llm.use = FALSE)
  # several rows per person, so every name and address repeats
  who <- c("Annabel", "Bertrand", "Cornelia", "Dominik", "Eleonore",
           "Ferdinand", "Gwendolyn", "Hendrika", "Isabella", "Joachim")
  person <- rep(1:10, each = 6)
  repo <- withr::local_tempdir()
  utils::write.csv(data.frame(
    person,
    first_name = who[person],
    team = LETTERS[person],
    contact = paste0(tolower(who), "@example.org")[person],
    address = sprintf("145.10.7.%d", 1:10)[person],
    phone = 31612345600 + 7 * person,
    bsn = 123456700 + 7 * person,
    age = 20 + person,
    cond = rep(c("low", "middle", "high"), 20),
    # questions about e-mail: their names hold a personal word, their values do not
    email_use = rep(c("Never", "Rarely", "Sometimes", "Often", "Always"), 12),
    email_overload = rep(1:5, 12),
    email_share = rep(c("0,12345", "0,23456", "0,34567"), 20),
    email_ratio = rep(c(0.5, 2, Inf), 20),
    email_sent = rep(c(TRUE, FALSE), 30),
    recipient_email = "*******",
    # a whole number that differs in every row is no identifier when there are gaps
    email_rt = 10000 + 37 * 1:60,
    remarks = c(paste("I live next to the", c("bakery", "church", "station", "school", "harbour", "library"),
                      "and I walked over this morning"), rep("no", 54))),
    file.path(repo, "trials.csv"), row.names = FALSE)
  out <- withr::local_tempdir()
  suppressMessages(repo_file_metadata(repo, out, quiet = TRUE))
  file <- file.path(out, "ro-crate-metadata.json")
  txt <- paste(readLines(file, warn = FALSE), collapse = "\n")
  for (value in c("Annabel", "@example.org", "145.10.7.", "bakery", "316123456", "1234567"))
    expect_false(grepl(value, txt, fixed = TRUE), info = value)
  # they are described and counted, and other columns keep their values
  graph <- jsonlite::fromJSON(file, simplifyVector = FALSE)[["@graph"]]
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue") && !is.null(e$name), graph)
  v <- stats::setNames(vars, vapply(vars, `[[`, "", "name"))
  expect_equal(v$contact$summaryStatistic$n_unique, 10)
  expect_equal(v$first_name$summaryStatistic$n, 60)
  expect_setequal(names(v$cond$categoryStatistic), c("low", "middle", "high"))
  expect_equal(length(v$age$categoryStatistic), 10)
  expect_equal(v$email_use$classificationLevel, "ordinal")
  expect_equal(names(v$email_use$categoryStatistic), c("Never", "Rarely", "Sometimes", "Often", "Always"))
  expect_equal(v$email_overload$summaryStatistic$mean, 3)
  expect_equal(length(v$email_overload$categoryStatistic), 5)
  expect_equal(names(v$recipient_email$categoryStatistic), "*******")
  expect_equal(names(v$email_share$categoryStatistic), c("0,12345", "0,23456", "0,34567"))
  expect_equal(length(v$email_ratio$categoryStatistic), 3)
  expect_equal(v$email_sent$categoryStatistic, list(`TRUE` = 30L, `FALSE` = 30L))
  # numbers that are left out are still described as numbers
  expect_equal(v$phone[["metacheck:shape"]], "few whole numbers")
  expect_equal(v$email_rt[["metacheck:shape"]], "whole numbers")
  expect_equal(v$email_rt[["metacheck:role"]], "measure")
  for (e in v[c("phone", "bsn", "email_rt")]) {
    expect_null(e$minValue)
    expect_null(e$summaryStatistic$mean)
  }
})

test_that("two columns with one name do not get each other's example values (#368)", {
  withr::local_options(metacheck.llm.use = FALSE)
  repo <- withr::local_tempdir()
  # (more than 20 different values, so they are not counted one by one)
  writeLines(c("cond,score,score", sprintf("%s,%d,%d", c("a", "b"), rep(101:130, 2), rep(501:530, 2))),
             file.path(repo, "two.csv"))
  out <- withr::local_tempdir()
  suppressMessages(repo_file_metadata(repo, out, quiet = TRUE))
  graph <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"), simplifyVector = FALSE)[["@graph"]]
  scores <- Filter(function(e) identical(e$name, "score"), graph)
  expect_equal(vapply(scores, function(e) e$minValue, numeric(1)), c(101, 501))
  for (e in scores) expect_null(e[["metacheck:sampleValues"]])
})

test_that("a folder without files gets a description without files", {
  withr::local_options(metacheck.llm.use = FALSE)
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "empty"))
  out <- withr::local_tempdir()
  expect_no_error(suppressMessages(repo_file_metadata(repo, out, quiet = TRUE)))
  crate <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"), simplifyVector = FALSE)
  types <- vapply(crate[["@graph"]], function(e) paste(unlist(e[["@type"]]), collapse = " "), "")
  expect_false(any(types == "File"))
  expect_true(any(grepl("Dataset", types)))
})

test_that("ordered text is ordinal, and a table without column names has no variables", {
  withr::local_options(metacheck.llm.use = FALSE)
  set.seed(4)
  n <- 60
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "data"))
  utils::write.csv(data.frame(
    pid = sprintf("P%03d", seq_len(n)),
    age_group = sample(c("18-25", "26-35", "36-50", "65+"), n, TRUE),
    agree = sample(c("Strongly disagree", "Disagree", "Agree", "Strongly agree", "Prefer not to say"), n, TRUE),
    colour = sample(c("red", "green", "blue"), n, TRUE)),
    file.path(repo, "data", "survey.csv"), row.names = FALSE)
  # a file without a header row: data_check names its columns col_1, col_2, ...
  utils::write.table(matrix(round(stats::rnorm(n * 4), 3), ncol = 4),
                     file.path(repo, "data", "matrix.csv"), row.names = FALSE, col.names = FALSE, sep = ",")
  out <- withr::local_tempdir()
  suppressMessages(repo_file_metadata(repo, out, quiet = TRUE))
  graph <- jsonlite::fromJSON(file.path(out, "ro-crate-metadata.json"),
                              simplifyVector = FALSE)[["@graph"]]
  by_id <- stats::setNames(graph, vapply(graph, `[[`, "", "@id"))
  vars <- Filter(function(e) identical(e[["@type"]], "PropertyValue") &&
                   !is.null(e[["metacheck:sourceFile"]]), graph)
  v <- stats::setNames(vars, vapply(vars, `[[`, "", "name"))
  expect_equal(v$age_group$classificationLevel, "ordinal")
  expect_equal(v$age_group[["metacheck:levelEvidence"]], "ranges of numbers")
  expect_equal(v$agree$classificationLevel, "ordinal")
  expect_equal(v$agree[["metacheck:levelEvidence"]], "ordered answer words")
  expect_equal(v$colour$classificationLevel, "nominal")
  # the table with names: its kind and unit, on the file
  survey <- by_id[["data/survey.csv"]]
  expect_equal(survey[["metacheck:tableKind"]], "one row per unit")
  expect_equal(survey[["metacheck:unitVariable"]], "pid")
  # the table without: the file is described, its columns are not
  dat <- by_id[["data/matrix.csv"]]
  expect_equal(dat[["metacheck:tableKind"]], "no column names")
  expect_equal(dat[["metacheck:columnCount"]], 4)
  expect_equal(dat$caseQuantity, n)
  expect_null(dat[["metacheck:variables"]])
  expect_false(any(grepl("^col_", names(v))))
})

test_that("each repository's licence: the one it states, else the LICENSE file at its top", {
  # a folder with one folder per repository, as a preprint's downloads are:
  # a GitHub repository with a LICENSE file, and a Zenodo record whose
  # licence is known from Zenodo; before, only a LICENSE file at the top of
  # the whole folder counted, so every such folder got "unknown"
  gh <- "https://github.com/u/r"
  zen <- "https://zenodo.org/records/123"
  listing <- data.frame(repo_url = c(gh, gh, zen),
                        file_path = c("LICENSE", "run.R", "data.csv"))
  repo <- withr::local_tempdir()
  put <- function(rel, text = "a,b\n1,2\n") {
    p <- file.path(repo, rel)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    writeLines(text, p)
  }
  gh_dir <- dirname(.repo_cache_rel(gh, "x"))
  zen_dir <- dirname(.repo_cache_rel(zen, "x"))
  put(file.path(gh_dir, "LICENSE"), "MIT License")
  put(file.path(gh_dir, "run.R"), "x <- 1")
  put(file.path(gh_dir, "sub/LICENSE"), "a licence of a part, not of the repository")
  put(file.path(zen_dir, "data.csv"))
  root_licence <- function(...) {
    g <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), listing = listing,
                                               quiet = TRUE, ...), simplifyVector = FALSE)[["@graph"]]
    Filter(function(e) identical(e[["@id"]], "./"), g)[[1]]$license
  }
  gh_file <- list(`@id` = paste0(gh_dir, "/LICENSE"))

  # the LICENSE file at the top of the repository's own folder
  expect_equal(root_licence(), gh_file)
  # with the licence Zenodo states: both, as a list
  expect_equal(root_licence(licence = c("https://zenodo.org/records/123/" = "cc-by-4.0")),
               list(gh_file, "cc-by-4.0"))
  # a stated licence comes before the LICENSE file
  expect_equal(root_licence(licence = c("http://github.com/u/r" = "MIT")), "MIT")
  # one licence for the whole folder (ResearchBox's, from its Zenodo record)
  expect_equal(root_licence(licence = "cc-by-4.0"), "cc-by-4.0")
  # one licence spelled differently by two platforms: once, as found first
  expect_equal(root_licence(licence = c("https://github.com/u/r" = "MIT",
                                        "https://zenodo.org/records/123" = "mit-license")), "MIT")
  expect_equal(root_licence(licence = c("https://github.com/u/r" = "CC-BY-4.0",
                                        "https://zenodo.org/records/123" = "cc-by-4.0")), "CC-BY-4.0")
  # two licences stay two
  expect_equal(root_licence(licence = c("https://github.com/u/r" = "MIT",
                                        "https://zenodo.org/records/123" = "cc-by-4.0")),
               list("MIT", "cc-by-4.0"))
  expect_error(repo_file_metadata(repo, withr::local_tempdir(), licence = 1, quiet = TRUE),
               "`licence` must be a character vector")

  # no repositories and no LICENSE: unknown
  plain <- withr::local_tempdir()
  writeLines("a,b\n1,2", file.path(plain, "data.csv"))
  g <- jsonlite::fromJSON(repo_file_metadata(plain, withr::local_tempdir(), quiet = TRUE),
                          simplifyVector = FALSE)[["@graph"]]
  expect_equal(Filter(function(e) identical(e[["@id"]], "./"), g)[[1]]$license, "unknown")
})

test_that("each file gets the address it can be downloaded from, and its repository's", {
  # a folder with one folder per repository, as the cache of downloads is:
  # two files of an OSF project (one in a storage of its own), a file that
  # was unpacked from an archive of a Zenodo record, and a file that is not
  # in the list of files
  osf <- "https://osf.io/abcde/?view_only=0123456789abcdef"
  zen <- "https://zenodo.org/records/123"
  arc <- "https://zenodo.org/api/records/123/files/all.zip/content"
  listing <- data.frame(
    repo_url = c(osf, osf, zen, zen),
    file_name = c("survey.csv", "run.R", "all.zip", "inner.csv"),
    file_path = c("data/survey.csv", "code/run.R", "all.zip", "all.zip/sub/inner.csv"),
    file_url = c("https://osf.io/download/f1/?view_only=0123456789abcdef",
                 "https://raw.githubusercontent.com/u/r/main/code/run.R", arc, NA),
    provider = c("osfstorage", "github", NA, NA),
    archive_url = c(NA, NA, NA, arc),
    archive_member = c(NA, NA, NA, "sub/inner.csv"))
  repo <- withr::local_tempdir()
  put <- function(rel, text = "a,b\n1,2\n") {
    p <- file.path(repo, rel)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    writeLines(text, p)
  }
  osf_dir <- dirname(.repo_cache_rel(osf, "x"))
  zen_dir <- dirname(.repo_cache_rel(zen, "x"))
  unpacked <- file.path(zen_dir, ".archive_members",
                        paste0(basename(.archive_member_paths(arc, zen)$arc_path), ".contents"))
  put(file.path(osf_dir, "data/survey.csv"))
  put(file.path(osf_dir, "_storage_github/code/run.R"), "x <- 1")
  put(file.path(osf_dir, "notes.txt"), "not in the list")
  put(file.path(unpacked, "sub/inner.csv"))

  graph <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), listing = listing, quiet = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  f <- Filter(function(e) identical(e[["@type"]], "File"), graph)
  f <- stats::setNames(f, vapply(f, function(e) e$name, ""))
  # a listed file: its own address (with the key of a view-only link) and its repository
  expect_equal(f$survey.csv$contentUrl, "https://osf.io/download/f1/?view_only=0123456789abcdef")
  expect_equal(f$survey.csv$url, osf)
  expect_equal(f$run.R$contentUrl, "https://raw.githubusercontent.com/u/r/main/code/run.R")
  # a file from an archive: no address of its own, the archive's, and its repository
  expect_null(f$inner.csv$contentUrl)
  expect_equal(f$inner.csv[["metacheck:archiveUrl"]], arc)
  expect_equal(f$inner.csv$url, zen)
  # a file that is not listed: the repository whose folder it is in
  expect_null(f$notes.txt$contentUrl)
  expect_equal(f$notes.txt$url, osf)

  # the folder of one repository: files are found by their path alone, and
  # without a list every file gets the repository's address
  one <- file.path(repo, osf_dir)
  g1 <- jsonlite::fromJSON(repo_file_metadata(one, withr::local_tempdir(), listing = listing[1, ], quiet = TRUE),
                           simplifyVector = FALSE)[["@graph"]]
  s1 <- Filter(function(e) identical(e$name, "survey.csv"), g1)[[1]]
  expect_equal(s1$contentUrl, listing$file_url[1])
  # a repository listed without "https://" is found, and written with it
  bare <- transform(listing[1, ], repo_url = "osf.io/abcde/?view_only=0123456789abcdef")
  expect_equal(.repo_metadata_addresses(file.path(osf_dir, "data/survey.csv"), bare)$repo, osf)
  g2 <- jsonlite::fromJSON(repo_file_metadata(one, withr::local_tempdir(), url = "https://researchbox.org/15", quiet = TRUE),
                           simplifyVector = FALSE)[["@graph"]]
  s2 <- Filter(function(e) identical(e$name, "survey.csv"), g2)[[1]]
  expect_null(s2$contentUrl)
  expect_equal(s2$url, "https://researchbox.org/15")
})

test_that("the scales in the data files are described, with their items and rating columns in no scale", {
  repo <- withr::local_tempdir()
  set.seed(3)
  n <- 60
  f1 <- rnorm(n); f2 <- rnorm(n)
  lik <- function(f) pmin(5, pmax(1, round(3 + f + rnorm(n, 0, .6))))
  df <- data.frame(id = 1:n, panas_1 = lik(f1), panas_2 = lik(f1), panas_3 = 6 - lik(f1),
                   panas_4 = lik(f1), b1 = lik(f2), b2 = lik(f2), b3 = lik(f2),
                   q_a = lik(rnorm(n)), q_b = lik(rnorm(n)), q_c = lik(rnorm(n)))
  df$b_mean <- rowMeans(df[, c("b1", "b2", "b3")])
  utils::write.csv(df, file.path(repo, "x.csv"), row.names = FALSE)
  writeLines(c('df$b <- rowMeans(df[, c("b1", "b2", "b3")])',
               'df$p <- rowMeans(df[, c("panas_1", "panas_2", "panas_3", "panas_4")])'),
             file.path(repo, "s.R"))
  paper <- test_paper("We measured affect with the Positive and Negative Affect Schedule (PANAS).")
  out <- withr::local_tempdir()
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, out, paper = paper, quiet = TRUE, scales = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  id <- vapply(graph, `[[`, "", "@id")
  scales <- graph[type == "metacheck:Scale"]
  expect_length(scales, 2)
  items <- lapply(scales, function(s) unlist(s[["metacheck:itemNames"]]))
  p <- which(vapply(items, function(x) identical(x, paste0("panas_", 1:4)), TRUE))
  b <- which(vapply(items, function(x) identical(x, paste0("b", 1:3)), TRUE))
  expect_length(p, 1)
  expect_length(b, 1)
  # the named scale: its name, items as variables, reliability, reversed item, scoring
  sp <- scales[[p]]
  expect_equal(sp$name, "Positive and Negative Affect Schedule")
  expect_equal(sp[["metacheck:sourceFile"]][["@id"]], "x.csv")
  vname <- vapply(graph[type == "PropertyValue"], `[[`, "", "name")
  vid <- vapply(graph[type == "PropertyValue"], `[[`, "", "@id")
  expect_equal(vapply(sp[["metacheck:items"]], `[[`, "", "@id"), unname(vid[match(paste0("panas_", 1:4), vname)]))
  expect_gt(sp[["metacheck:reliability"]]$alpha, .7)
  expect_equal(unlist(sp[["metacheck:reversedItems"]]), "panas_3")
  expect_equal(sp[["metacheck:scoredAs"]], "mean")
  expect_gte(sp[["metacheck:selectionProbability"]], .3)
  # an unnamed scale has no name and no instrument code; its stored score is evidence
  sb <- scales[[b]]
  expect_null(sb$name)
  expect_null(sb[["metacheck:instrumentCode"]])
  expect_true("score column" %in% vapply(sb[["metacheck:evidence"]], `[[`, "", "source"))
  # the file lists its scales and its rating columns in no scale; an item points to its scale
  fx <- graph[[which(id == "x.csv")]]
  expect_setequal(vapply(fx[["metacheck:scales"]], `[[`, "", "@id"), c(sp[["@id"]], sb[["@id"]]))
  expect_setequal(vapply(fx[["metacheck:ratingColumnsNotInScale"]], `[[`, "", "@id"),
                  unname(vid[match(c("q_a", "q_b", "q_c"), vname)]))
  v <- graph[[which(id == vid[match("b2", vname)])]]
  expect_equal(v[["metacheck:inScale"]][[1]][["@id"]], sb[["@id"]])
  # each scale's OpenScales record is a file beside the crate, openscales/<code>/<code>.osd,
  # that meets the specification; the scale and the file point to each other
  osd <- vapply(scales, function(s) s$subjectOf[["@id"]], "")
  expect_true(all(grepl("^openscales/([^/]+)/\\1[.]osd$", osd)))
  expect_true(all(file.exists(file.path(out, osd))))
  for (k in seq_along(osd)) {
    rec <- jsonlite::fromJSON(file.path(out, osd[k]), simplifyVector = FALSE)
    expect_equal(.osd_problems(rec), character(0))
    expect_equal(basename(dirname(osd[k])), rec$definition$scale_info$code)
    fe <- graph[[which(id == osd[k])]]
    expect_equal(fe[["@type"]], "File")
    expect_match(fe$conformsTo[["@id"]], "OpenScales")
    expect_equal(fe$about[[1]][["@id"]], scales[[k]][["@id"]])
  }
  expect_true(all(osd %in% vapply(graph[[which(id == "./")]]$hasPart, `[[`, "", "@id")))

  # without scales = TRUE (the default) no scale is looked for
  out2 <- withr::local_tempdir()
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, out2, paper = paper, quiet = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  expect_false("metacheck:Scale" %in% type)
  expect_false(dir.exists(file.path(out2, "openscales")))
  fx <- graph[[which(vapply(graph, `[[`, "", "@id") == "x.csv")]]
  expect_null(fx[["metacheck:scales"]])
  expect_null(fx[["metacheck:ratingColumnsNotInScale"]])
})

test_that("a scale found in two data files has the reliability in each", {
  repo <- withr::local_tempdir()
  set.seed(4)
  make <- function(n) {
    f <- rnorm(n)
    lik <- function() pmin(5, pmax(1, round(3 + f + rnorm(n, 0, .6))))
    data.frame(id = seq_len(n), anx_1 = lik(), anx_2 = lik(), anx_3 = lik(), anx_4 = lik())
  }
  utils::write.csv(make(80), file.path(repo, "study1.csv"), row.names = FALSE)
  utils::write.csv(make(50), file.path(repo, "study2.csv"), row.names = FALSE)
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), quiet = TRUE, scales = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  scales <- graph[type == "metacheck:Scale"]
  file <- vapply(scales, function(s) s[["metacheck:sourceFile"]][["@id"]], "")
  expect_setequal(file, c("study1.csv", "study2.csv"))
  n <- vapply(scales, function(s) s[["metacheck:reliability"]]$nComplete %||% NA_real_, 0)
  expect_equal(unname(n[match(c("study1.csv", "study2.csv"), file)]), c(80, 50))
  expect_true(all(vapply(scales, function(s) s[["metacheck:reliability"]]$alpha > .7, TRUE)))
  # one scale in two files: one .osd file, about both
  osd <- unique(vapply(scales, function(s) s$subjectOf[["@id"]], ""))
  expect_length(osd, 1)
  fe <- graph[[which(vapply(graph, `[[`, "", "@id") == osd)]]
  expect_setequal(vapply(fe$about, `[[`, "", "@id"), vapply(scales, `[[`, "", "@id"))
})

test_that("an .osd file gets a code of its own when its path is taken", {
  rec <- function(code, items) list(osd_version = "1.1.0",
                                    definition = list(scale_info = list(name = code, code = code),
                                                      items = lapply(items, function(i) list(id = i))))
  vars <- list(entities = list(), ids = character(0), file = character(0))
  scales <- list(list(file = "a.csv", items = c("x1", "x2"), .osd = rec("anx", c("x1", "x2"))),
                 list(file = "b.csv", items = c("y1", "y2"), .osd = rec("anx", c("y1", "y2"))),
                 list(file = "c.csv", items = c("z1", "z2"), .osd = rec("a b/c", c("z1", "z2"))))
  got <- metacheck:::.rocrate_scales(scales, list(), vars, taken = "openscales/anx/anx.osd")
  expect_equal(names(got$osd_files),
               c("openscales/anx-2/anx-2.osd", "openscales/anx-3/anx-3.osd", "openscales/a_b_c/a_b_c.osd"))
  expect_equal(vapply(got$osd_files, function(o) o$definition$scale_info$code, "", USE.NAMES = FALSE),
               c("anx-2", "anx-3", "a_b_c"))
  expect_equal(vapply(got$entities, function(e) e$subjectOf[["@id"]], ""), names(got$osd_files))
})

test_that("an .osd file's path is neither a name Windows reserves nor one taken in another letter case", {
  rec <- function(code, items) list(osd_version = "1.1.0",
                                    definition = list(scale_info = list(name = code, code = code),
                                                      items = lapply(items, function(i) list(id = i))))
  vars <- list(entities = list(), ids = character(0), file = character(0))
  scales <- list(list(file = "a.csv", items = c("x1", "x2"), .osd = rec("CON", c("x1", "x2"))),
                 list(file = "b.csv", items = c("y1", "y2"), .osd = rec("com1", c("y1", "y2"))),
                 list(file = "c.csv", items = c("z1", "z2"), .osd = rec("Anx", c("z1", "z2"))),
                 list(file = "d.csv", items = c("w1", "w2"), .osd = rec("ANX", c("w1", "w2"))))
  got <- metacheck:::.rocrate_scales(scales, list(), vars, taken = "openscales/anx/ANX.osd")
  expect_equal(names(got$osd_files),
               c("openscales/CON_/CON_.osd", "openscales/com1_/com1_.osd",
                 "openscales/Anx-2/Anx-2.osd", "openscales/ANX-3/ANX-3.osd"))
  # (a code that only begins with a reserved name is left as it is)
  scales <- list(list(file = "a.csv", items = c("x1", "x2"), .osd = rec("console", c("x1", "x2"))))
  expect_equal(names(metacheck:::.rocrate_scales(scales, list(), vars)$osd_files),
               "openscales/console/console.osd")
})

test_that("a check that failed is named in the RO-Crate and in its parts, also when written from them", {
  repo <- withr::local_tempdir()
  file.copy(list.files(demofile("repo"), full.names = TRUE), repo, recursive = TRUE)
  root <- function(path) Filter(function(e) identical(e[["@id"]], "./"),
                                jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]])[[1]]
  args <- list(repo_check = list(local_path = repo, local_only = TRUE),
               data_check = list(local_only = TRUE, describe_only = TRUE),
               codebook_check = list(local_only = TRUE))
  results <- suppressMessages(report_module_run(test_paper(), names(args), args = args))
  # checks that ran
  expect_null(root(repo_file_metadata(repo, withr::local_tempdir(), results = results,
                                      quiet = TRUE))[["metacheck:checksFailed"]])
  # one that stopped with an error (report_module_run()'s result for it)
  results$codebook_check$traffic_light <- "fail"
  results$codebook_check$table <- NULL
  parts <- file.path(withr::local_tempdir(), "parts.rds")
  path <- repo_file_metadata(repo, withr::local_tempdir(), results = results, parts = parts, quiet = TRUE)
  expect_equal(root(path)[["metacheck:checksFailed"]], list("codebook_check"))
  cb <- metacheck:::.rocrate_part(metacheck:::.rocrate_parts_read(parts), "codebook_check")
  expect_true(cb[[1]]$failed)
  expect_equal(root(repo_file_metadata(output_dir = withr::local_tempdir(), parts = parts, checks = FALSE,
                                       quiet = TRUE))[["metacheck:checksFailed"]], list("codebook_check"))
  # checks that gave nothing at all (they ran out of time, say)
  testthat::local_mocked_bindings(report_module_run = function(...) stop("reached elapsed time limit"))
  parts <- file.path(withr::local_tempdir(), "parts.rds")
  path <- repo_file_metadata(repo, withr::local_tempdir(), parts = parts, quiet = TRUE)
  expect_equal(root(path)[["metacheck:checksFailed"]], list("codebook_check", "data_check", "repo_check"))
  expect_true(metacheck:::.rocrate_part(metacheck:::.rocrate_parts_read(parts), "data_check")[[1]]$failed)
})

test_that("a scale in copies of one data file is described once", {
  repo <- withr::local_tempdir()
  set.seed(4)
  f <- rnorm(80)
  lik <- function() pmin(5, pmax(1, round(3 + f + rnorm(80, 0, .6))))
  d <- data.frame(id = 1:80, anx_1 = lik(), anx_2 = lik(), anx_3 = lik(), anx_4 = lik())
  dir.create(file.path(repo, "original"))
  utils::write.csv(d, file.path(repo, "study.csv"), row.names = FALSE)
  utils::write.csv(d, file.path(repo, "original", "study.csv"), row.names = FALSE)
  # the same items with other values: another sample, described apart
  d2 <- d; d2$anx_1 <- lik()
  utils::write.csv(d2, file.path(repo, "study_b.csv"), row.names = FALSE)
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), quiet = TRUE, scales = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  scales <- graph[type == "metacheck:Scale"]
  file <- vapply(scales, function(s) s[["metacheck:sourceFile"]][["@id"]], "")
  expect_length(scales, 2)
  expect_true("study_b.csv" %in% file)
  copy <- scales[[which(file != "study_b.csv")]]
  same <- vapply(copy[["metacheck:sameDataIn"]], function(x) x[["@id"]], "")
  expect_setequal(c(copy[["metacheck:sourceFile"]][["@id"]], same), c("study.csv", "original/study.csv"))
  expect_null(scales[[which(file == "study_b.csv")]][["metacheck:sameDataIn"]])
})

test_that("scales of text answers are copies only when every answer count is the same", {
  rec <- function(src) list(file = src, items = c("q1", "q2", "q3"), .source = src)
  cols <- data.frame(source_file = rep(c("a.csv", "b.csv", "c.csv"), each = 3),
                     column_name = rep(c("q1", "q2", "q3"), 3), n = 50, n_missing = 0,
                     mean = NA_real_, sd = NA_real_,
                     value_counts = c(rep('{"Yes":30,"No":20}', 6), '{"Yes":20,"No":30}',
                                      rep('{"Yes":30,"No":20}', 2)))
  got <- metacheck:::.repo_metadata_same_data(list(rec("a.csv"), rec("b.csv"), rec("c.csv")), cols)
  expect_equal(vapply(got, `[[`, "", "file"), c("a.csv", "c.csv"))
  expect_equal(got[[1]]$same_data, "b.csv")
  # without the counts the same n is not enough
  cols$value_counts <- NA
  got <- metacheck:::.repo_metadata_same_data(list(rec("a.csv"), rec("b.csv"), rec("c.csv")), cols)
  expect_length(got, 3)
})

test_that("the parts of the description are kept, and the RO-Crate is written again from them without the files", {
  repo <- demofile("repo")
  out <- withr::local_tempdir()
  parts <- file.path(withr::local_tempdir(), "kept", "crate-parts.rds")
  p <- test_paper("x")
  p$info$title <- "A test paper"
  first <- jsonlite::fromJSON(repo_file_metadata(repo, out, paper = p, parts = parts, quiet = TRUE,
                                                 url = "https://example.org/repository"),
                              simplifyVector = FALSE)
  expect_true(file.exists(parts))
  info <- metacheck:::.rocrate_parts_info(metacheck:::.rocrate_parts_read(parts))
  expect_true(all(c("repo_check", "data_check", "codebook_check", "files", "url", "paper") %in% info$part))
  expect_equal(unique(info$metacheck), as.character(utils::packageVersion("metacheck")))

  # again from the parts alone: no folder, no check, the same file but for
  # the time it was written
  out2 <- withr::local_tempdir()
  expect_no_message(path <- repo_file_metadata(output_dir = out2, parts = parts, checks = FALSE, quiet = TRUE))
  expect_equal(crate_untimed(jsonlite::fromJSON(path, simplifyVector = FALSE)), crate_untimed(first))

  # a paper given now replaces the one kept; the files and variables stay
  p$info$title <- "Another title"
  again <- jsonlite::fromJSON(repo_file_metadata(output_dir = out2, parts = parts, checks = FALSE,
                                                 paper = p, quiet = TRUE), simplifyVector = FALSE)
  root <- function(crate) Filter(function(e) identical(e[["@id"]], "./"), crate[["@graph"]])[[1]]
  expect_equal(root(again)$name, "Another title")
  expect_equal(root(again)$hasPart, root(first)$hasPart)
  expect_equal(root(again)$variableMeasured, root(first)$variableMeasured)
  expect_equal(root(again)$url, "https://example.org/repository")
  # and is kept in its turn
  expect_equal(metacheck:::.rocrate_part(metacheck:::.rocrate_parts_read(parts), "paper")$info$title, "Another title")

  # without `parts` nothing is kept, as before
  expect_equal(list.files(out), "ro-crate-metadata.json")

  expect_error(repo_file_metadata(repo, out, parts = 1, quiet = TRUE), "path of one file")
  expect_error(repo_file_metadata(output_dir = out, checks = FALSE, quiet = TRUE), "file of parts")
  expect_error(repo_file_metadata(output_dir = out, parts = file.path(out, "none.rds"), checks = FALSE),
               "file of parts")
  expect_error(repo_file_metadata(output_dir = out, checks = TRUE, quiet = TRUE), "not a folder")
})

test_that("the parts of an RO-Crate are set, read, removed and stored", {
  p <- metacheck:::.rocrate_parts_new("a repository")
  expect_equal(p$name, "a repository")
  expect_equal(nrow(metacheck:::.rocrate_parts_info(p)), 0)
  expect_null(metacheck:::.rocrate_part(p, "files"))

  p <- metacheck:::.rocrate_part_set(p, "files", data.frame(path = "a.csv"))
  p <- metacheck:::.rocrate_part_set(p, "something new", list(1, "two"))
  expect_equal(metacheck:::.rocrate_part(p, "files")$path, "a.csv")
  expect_equal(metacheck:::.rocrate_parts_info(p)$part, c("files", "something new"))
  expect_match(metacheck:::.rocrate_parts_info(p)$made[1], "^[0-9]{4}-[0-9]{2}-[0-9]{2}T")

  # stored and read back as they were; a second saving replaces the first
  path <- file.path(withr::local_tempdir(), "sub", "parts.rds")
  metacheck:::.rocrate_parts_save(p, path)
  expect_equal(metacheck:::.rocrate_parts_read(path), p)
  p <- metacheck:::.rocrate_part_set(p, "files", NULL)
  expect_equal(metacheck:::.rocrate_parts_info(p)$part, "something new")
  metacheck:::.rocrate_parts_save(p, path)
  expect_equal(metacheck:::.rocrate_parts_read(path), p)
  expect_false(file.exists(paste0(path, ".tmp")))

  # no file, or a file that does not hold parts
  expect_null(metacheck:::.rocrate_parts_read(NULL))
  expect_null(metacheck:::.rocrate_parts_read(file.path(dirname(path), "none.rds")))
  other <- withr::local_tempfile(fileext = ".rds")
  saveRDS(1:3, other)
  expect_null(metacheck:::.rocrate_parts_read(other))
  expect_error(metacheck:::.rocrate_part_set(bad_arg))
})

test_that("a part repo_file_metadata() does not make is kept when the checks run again", {
  repo <- demofile("repo")
  parts <- file.path(withr::local_tempdir(), "crate-parts.rds")
  repo_file_metadata(repo, withr::local_tempdir(), parts = parts, quiet = TRUE)
  p <- metacheck:::.rocrate_part_set(metacheck:::.rocrate_parts_read(parts), "from elsewhere", "kept")
  metacheck:::.rocrate_parts_save(p, parts)
  repo_file_metadata(repo, withr::local_tempdir(), parts = parts, quiet = TRUE)
  expect_equal(metacheck:::.rocrate_part(metacheck:::.rocrate_parts_read(parts), "from elsewhere"), "kept")
})

test_that("the RO-Crate is written from the results of checks that already ran, without running them again", {
  repo <- withr::local_tempdir()
  file.copy(list.files(demofile("repo"), full.names = TRUE), repo, recursive = TRUE)
  by_folder <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), quiet = TRUE),
                                  simplifyVector = FALSE)
  # the checks as repo_file_metadata() runs them, run here
  args <- list(repo_check = list(local_path = repo, local_only = TRUE),
               data_check = list(local_only = TRUE, describe_only = TRUE),
               codebook_check = list(local_only = TRUE))
  results <- suppressMessages(report_module_run(test_paper(), names(args), args = args))
  # (no check may run now)
  testthat::local_mocked_bindings(report_module_run = function(...) stop("a check ran"))
  expect_no_message(path <- repo_file_metadata(repo, withr::local_tempdir(), results = results, quiet = TRUE))
  expect_equal(crate_untimed(jsonlite::fromJSON(path, simplifyVector = FALSE)), crate_untimed(by_folder))

  expect_error(repo_file_metadata(repo, withr::local_tempdir(), results = "none", quiet = TRUE),
               "results of repo_check")
})

test_that("the RO-Crate says what was missing from the downloads, and keeps saying it", {
  repo <- withr::local_tempdir()
  file.copy(list.files(demofile("repo"), full.names = TRUE), repo, recursive = TRUE)
  args <- list(repo_check = list(local_path = repo, local_only = TRUE),
               data_check = list(local_only = TRUE, describe_only = TRUE),
               codebook_check = list(local_only = TRUE))
  results <- suppressMessages(report_module_run(test_paper(), names(args), args = args))
  root_of <- function(path) jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]][[2]]
  # nothing missing: nothing said
  expect_null(metacheck:::.repo_metadata_downloads(results))
  plain <- root_of(repo_file_metadata(repo, withr::local_tempdir(), results = results, quiet = TRUE))
  expect_false(any(c("metacheck:repositoriesIncomplete", "metacheck:filesNotDownloaded") %in% names(plain)))

  results$repo_check$partial_repos <- data.frame(paper_id = "x", repo_url = "https://osf.io/abcde",
                                                 files_listed = 3L, reason = "request limit")
  results$data_check$download_failed <- data.frame(
    repo_url = "https://osf.io/abcde", file_name = c("b.csv", "a.csv"),
    error = c("Failed to perform HTTP request.\nCaused by error in `curl`:\n! Timeout was reached", NA))
  results$code_check <- list(download_failed = data.frame(repo_url = "https://osf.io/abcde", file_name = "a.csv",
                                                          error = "HTTP 404 Not Found."))
  results$data_check$download_oversize <- data.frame(repo_url = "https://osf.io/abcde", file_name = "big.sav",
                                                     file_size = 5e9)
  got <- metacheck:::.repo_metadata_downloads(results)
  expect_equal(got$incomplete$reason, "request limit")
  expect_equal(got$missing$file_name, c("a.csv", "b.csv", "big.sav"))
  expect_equal(got$missing$reason, c("download failed: no reason given", "download failed: Timeout was reached",
                                     "larger than the size limit for downloads"))

  out <- withr::local_tempdir()
  parts <- file.path(out, "parts.rds")
  root <- root_of(repo_file_metadata(repo, out, results = results, quiet = TRUE, parts = parts))
  expect_equal(root[["metacheck:repositoriesIncomplete"]],
               list(list(url = "https://osf.io/abcde", `metacheck:filesListed` = 3L, `metacheck:reason` = "request limit")))
  expect_equal(vapply(root[["metacheck:filesNotDownloaded"]], `[[`, "", "name"), c("a.csv", "b.csv", "big.sav"))
  # written again from the parts alone, and after a check of the folder
  # (which cannot know what was missing): still said
  again <- root_of(repo_file_metadata(output_dir = withr::local_tempdir(), parts = parts, checks = FALSE, quiet = TRUE))
  expect_equal(again[["metacheck:filesNotDownloaded"]], root[["metacheck:filesNotDownloaded"]])
  folder <- root_of(repo_file_metadata(repo, withr::local_tempdir(), quiet = TRUE, parts = parts))
  expect_equal(folder[["metacheck:repositoriesIncomplete"]], root[["metacheck:repositoriesIncomplete"]])
  # a later run of the checks on the paper with nothing missing takes it away
  results$repo_check$partial_repos <- NULL
  results$data_check$download_failed <- results$data_check$download_oversize <- results$code_check <- NULL
  none <- root_of(repo_file_metadata(repo, withr::local_tempdir(), results = results, quiet = TRUE, parts = parts))
  expect_false("metacheck:filesNotDownloaded" %in% names(none))
})

test_that("results of checks on a paper give each file its place in the folder of downloads", {
  full <- gsub("\\\\", "/", normalizePath(withr::local_tempdir(), winslash = "/"))
  dir.create(file.path(full, "osf.io_abcde", "data"), recursive = TRUE)
  writeLines("a,b\n1,2", file.path(full, "osf.io_abcde", "data", "read here.csv"))
  listing <- data.frame(repo_url = c("https://osf.io/abcde", "https://osf.io/abcde", "https://github.com/a/b", "https://osf.io/abcde"),
                        file_path = c("data/read here.csv", "code/run.R", "README.md", "all.zip"),
                        file_url = c(NA, NA, NA, "https://osf.io/download/all.zip"),
                        provider = c("osfstorage", "github", NA, "osfstorage"),
                        archive_member = c(NA, NA, NA, "inside/x.csv"),
                        file_location = c(file.path(full, "osf.io_abcde", "data", "read here.csv"), NA, NA, NA))
  results <- list(repo_check = list(table = listing,
                                    repo_metadata = data.frame(repo_url = "https://osf.io/abcde", license = "CC-BY-4.0")),
                  data_check = list(structure = listing))
  got <- metacheck:::.repo_metadata_from_results(results, full)
  expect_equal(got$repo_check$table$file_path,
               c("osf.io_abcde/data/read here.csv", "osf.io_abcde/_storage_github/code/run.R", "github.com_a_b/README.md",
                 "osf.io_abcde/.archive_members/osf.io_download_all.zip.contents/inside/x.csv"))
  expect_equal(got$data_check$structure$file_path, got$repo_check$table$file_path)
  expect_equal(got$repo_check$licence, c("https://osf.io/abcde" = "CC-BY-4.0"))
  expect_equal(got$repo_check$root, "")
  expect_false(got$codebook_check$scales)
})

test_that("the description is given a name when the folder's name says nothing", {
  root <- function(path) Filter(function(e) identical(e[["@id"]], "./"),
                                jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]])[[1]]
  parts <- file.path(withr::local_tempdir(), "crate-parts.rds")
  got <- root(repo_file_metadata(demofile("repo"), withr::local_tempdir(), name = "abc12_v1", parts = parts, quiet = TRUE))
  expect_equal(got$name, "abc12_v1")
  expect_match(got$description, "repository abc12_v1,", fixed = TRUE)
  # kept with the parts, and replaced when given again
  out <- withr::local_tempdir()
  expect_equal(root(repo_file_metadata(output_dir = out, parts = parts, checks = FALSE, quiet = TRUE))$name, "abc12_v1")
  expect_equal(root(repo_file_metadata(output_dir = out, parts = parts, checks = FALSE, name = "other", quiet = TRUE))$name, "other")
  expect_error(repo_file_metadata(demofile("repo"), out, name = c("a", "b"), quiet = TRUE), "one name")
})

test_that("the RO-Crate lists the repository's files that were not downloaded, and marks files its list does not have", {
  full <- gsub("\\\\", "/", normalizePath(withr::local_tempdir(), winslash = "/"))
  dir.create(file.path(full, "osf.io_abcde", "data"), recursive = TRUE)
  writeLines("a,b\n1,2", file.path(full, "osf.io_abcde", "data", "d.csv"))
  writeLines("old", file.path(full, "osf.io_abcde", "left.csv"))
  dir.create(file.path(full, "osf.io_abcde", ".archive_members", "osf.io_download_all.zip.contents"), recursive = TRUE)
  writeLines("x", file.path(full, "osf.io_abcde", ".archive_members", "osf.io_download_all.zip.contents", "in.csv"))
  listing <- data.frame(repo_url = "https://osf.io/abcde",
                        file_path = c("data/d.csv", "docs/manual.pdf", "big.sav", "all.zip"),
                        file_name = c("d.csv", "manual.pdf", "big.sav", "all.zip"),
                        file_size = c(8, 1234, 5e9, 99),
                        file_url = c(NA, "https://osf.io/download/m", NA, "https://osf.io/download/all.zip"),
                        data_type = c("data", "documentation", "data", "archive"),
                        provider = "osfstorage", archive_member = NA_character_)
  paths <- list.files(full, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  where <- metacheck:::.repo_metadata_addresses(paths, listing)
  expect_equal(attr(where, "listed"), !grepl("left.csv", paths))
  nd <- attr(where, "not_downloaded")
  expect_equal(nd$path, paste0("osf.io_abcde/", c("docs/manual.pdf", "big.sav", "all.zip")))
  expect_equal(nd$unpacked, c(FALSE, FALSE, TRUE))
  # every file is there: nothing to say
  all_there <- metacheck:::.repo_metadata_addresses("osf.io_abcde/data/d.csv", listing[1, ])
  expect_null(attr(all_there, "not_downloaded"))

  results <- list(repo_check = list(table = listing),
                  data_check = list(structure = listing[0, ],
                                    download_oversize = data.frame(repo_url = "https://osf.io/abcde", file_name = "big.sav",
                                                                   file_size = 5e9)))
  entries <- function(path) {
    g <- jsonlite::fromJSON(path, simplifyVector = FALSE)[["@graph"]]
    f <- Filter(function(e) identical(e[["@type"]], "File"), g)
    stats::setNames(f, vapply(f, function(e) basename(e[["@id"]]), ""))
  }
  out <- withr::local_tempdir()
  parts <- file.path(out, "parts.rds")
  f <- entries(repo_file_metadata(full, out, results = results, quiet = TRUE, parts = parts))
  expect_setequal(names(f), c("d.csv", "left.csv", "in.csv", "manual.pdf", "big.sav", "all.zip"))
  # in the folder and in the list: as before
  expect_false(any(c("metacheck:downloaded", "metacheck:inRepositoryList") %in% names(f$d.csv)))
  expect_true(nzchar(f$d.csv$sha256))
  # listed, not downloaded: from the list alone, with the reason
  expect_false(f$manual.pdf[["metacheck:downloaded"]])
  expect_equal(f$manual.pdf[["metacheck:notDownloadedReason"]], "not downloaded for the checks")
  expect_equal(f$manual.pdf$contentSize, "1234")
  expect_equal(f$manual.pdf$contentUrl, "https://osf.io/download/m")
  expect_null(f$manual.pdf$sha256)
  expect_equal(f$big.sav[["metacheck:notDownloadedReason"]], "larger than the size limit for downloads")
  expect_match(f$all.zip[["metacheck:notDownloadedReason"]], "its files were unpacked")
  # in the folder, not in the list: said so
  expect_false(f$left.csv[["metacheck:inRepositoryList"]])
  expect_equal(f$left.csv$url, "https://osf.io/abcde")
  expect_equal(f$d.csv$url, "https://osf.io/abcde")
  # the same from the parts alone
  again <- entries(repo_file_metadata(output_dir = withr::local_tempdir(), parts = parts, checks = FALSE, quiet = TRUE))
  expect_equal(again, f)
  # a repository whose list is incomplete: a file not in it is not marked
  results$repo_check$partial_repos <- data.frame(repo_url = "https://osf.io/abcde", files_listed = 4L, reason = "request limit")
  part <- entries(repo_file_metadata(full, withr::local_tempdir(), results = results, quiet = TRUE))
  expect_null(part$left.csv[["metacheck:inRepositoryList"]])
  expect_equal(part$left.csv$url, "https://osf.io/abcde")
})

test_that("a set of scores is described as a score without its items (#850)", {
  repo <- withr::local_tempdir()
  withr::local_seed(4)
  n <- 120
  f <- stats::rnorm(n)
  tot <- function(k) round(3 * k + 4 * f + stats::rnorm(n, 0, 3))
  df <- data.frame(id = 1:n, parent_distress = tot(12), child_interaction = tot(12),
                   difficult_child = tot(12))
  utils::write.csv(df, file.path(repo, "x.csv"), row.names = FALSE)
  writeLines('df$psi_total <- rowSums(df[, c("parent_distress", "child_interaction", "difficult_child")])',
             file.path(repo, "s.R"))
  llm_use(FALSE)
  graph <- jsonlite::fromJSON(repo_file_metadata(repo, withr::local_tempdir(), paper = test_paper("x"),
                                                 quiet = TRUE, scales = TRUE),
                              simplifyVector = FALSE)[["@graph"]]
  type <- vapply(graph, function(e) paste(unlist(e[["@type"]]), collapse = "+"), "")
  scales <- graph[type == "metacheck:Scale"]
  expect_length(scales, 1)
  expect_true(scales[[1]][["metacheck:totalOnly"]])
})
