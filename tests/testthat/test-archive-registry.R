# The list of repositories these tests use is local_registry() in
# helper-registry.R, a small list of the shape of the real one.

test_that("registry_links finds a repository by its link: the host, a subdomain, and a path (#755)", {
  local_registry()
  p <- test_paper(text = c("Coordinates are at https://www.rcsb.org/structure/6JNX.",
                           "See https://files.rcsb.org/download/6JNX.pdb.",
                           "The structure is at https://www.ccdc.cam.ac.uk/solutions/software/csd/entry/1.",
                           "The university is at https://www.example.edu/about and the data at https://example.edu/data/12."),
                  url = c("https://www.rcsb.org/structure/6JNX", "https://files.rcsb.org/download/6JNX.pdb",
                          "https://www.ccdc.cam.ac.uk/solutions/software/csd/entry/1",
                          "https://www.example.edu/about", "https://example.edu/data/12"))
  l <- registry_links(p)
  # one row per repository, the first link of each
  expect_equal(l$registry_name, c("RCSB Protein Data Bank", "Cambridge Structural Database", "Example Service"))
  expect_equal(l$href, c("https://www.rcsb.org/structure/6JNX",
                         "https://www.ccdc.cam.ac.uk/solutions/software/csd/entry/1", "https://example.edu/data/12"))
  expect_false(any(l$named))
  expect_equal(l$repo_type, rep("registry", 3))
  # a link elsewhere on a site whose repository is a part of it is no deposit
  expect_false("https://www.example.edu/about" %in% l$href)
  expect_false("https://www.ccdc.cam.ac.uk/" %in% registry_links(test_paper(url = "https://www.ccdc.cam.ac.uk/"))$href)
  expect_equal(nrow(registry_links(test_paper("No repository here."))), 0)
})

test_that("registry_links finds a repository by its name, with an abbreviation only in capitals (#755)", {
  local_registry()
  p <- test_paper(text = c("Atomic coordinates have been deposited in the Protein Data Bank under 6JNX.",
                           "The data are available from the UK Data Service (study 8000).",
                           "the pdb file was converted with a script.",
                           "Crystal data are in the CCDC.",
                           "We thank the ccdc team for help."))
  l <- registry_links(p)
  expect_true(all(l$named))
  # in the order of the sentences
  expect_equal(l$registry_name, c("RCSB Protein Data Bank", "UK Data Service", "Cambridge Structural Database"))
  # the repository's address stands in for the link, and the sentence is kept
  expect_equal(l$href[l$registry_name == "RCSB Protein Data Bank"], "https://www.rcsb.org/")
  expect_equal(l$text_id, c(1L, 2L, 4L))
  expect_true(is.na(l$link[[1]]))
  # a name of several words whatever its capitals
  expect_equal(registry_links(test_paper("deposited in the protein data bank."))$registry_name, "RCSB Protein Data Bank")
  # a repository without a name that counts is found by its link only
  expect_equal(nrow(registry_links(test_paper("Data are at the Example Service."))), 0)
})

test_that("a link and the name of one repository give one row, the link first (#755)", {
  local_registry()
  p <- test_paper(text = c("Coordinates are in the Protein Data Bank (https://www.rcsb.org/structure/6JNX)."),
                  url = "https://www.rcsb.org/structure/6JNX")
  l <- registry_links(p)
  expect_equal(nrow(l), 1)
  expect_false(l$named)
  expect_equal(l$href, "https://www.rcsb.org/structure/6JNX")
  expect_equal(l$access, "open")
})

test_that("registry_links works on a paper list and gives each paper its rows (#755)", {
  local_registry()
  p1 <- test_paper("Coordinates are in the Protein Data Bank.")
  p2 <- test_paper("Nothing here.")
  p3 <- test_paper("Data are at the UK Data Service.")
  l <- registry_links(paperlist(list(p1, p2, p3)))
  expect_equal(l$paper_id, c(paper_id(p1), paper_id(p3)))
  expect_equal(l$registry_name, c("RCSB Protein Data Bank", "UK Data Service"))
  expect_error(registry_links(bad_arg))
})

test_that(".repository_links lists the registry finder and leaves a link another finder found to that finder (#755)", {
  local_registry()
  expect_true("registry" %in% names(metacheck:::.repository_finders))
  expect_true("registry" %in% metacheck:::.repository_finders_typed)
  # a repository that registered an address another finder reads: in the
  # test list, the host of the OSF
  tbl <- metacheck:::.repo_registry_cache$table
  tbl <- rbind(tbl, data.frame(id = "r3d5", name = "Open Science Framework", url = "https://osf.io/", host = "osf.io",
                               path = NA, names = "", access = "open", type = "other"))
  assign("table", tbl, envir = metacheck:::.repo_registry_cache)
  p <- test_paper(text = "Data are at https://osf.io/abcde and https://www.rcsb.org/structure/6JNX.",
                  url = c("https://osf.io/abcde", "https://www.rcsb.org/structure/6JNX"))
  found <- metacheck:::.repository_links(p)
  expect_equal(found$registry$href, "https://www.rcsb.org/structure/6JNX")
  expect_true("https://osf.io/abcde" %in% found$osf$href)
})

test_that("the real list holds the repositories #755 missed, and no name of one word in small letters", {
  reg <- metacheck:::.repo_registry()
  expect_gt(nrow(reg), 1000)
  expect_true(all(c("id", "name", "url", "host", "path", "names", "access") %in% names(reg)))
  nm <- unlist(strsplit(reg$names, "|", fixed = TRUE))
  nm <- nm[!is.na(nm)]
  # (PDB, three letters, is added by hand, #857)
  one_word <- setdiff(nm[!grepl(" ", nm, fixed = TRUE)], "PDB")
  # an abbreviation has two capitals or a digit, and four characters or more
  expect_true(all(nchar(one_word) >= 4))
  expect_true(all(nchar(gsub("[^A-Z]", "", one_word)) >= 2 | grepl("[0-9]", one_word)))
  # the ones #755 named
  for (w in c("Protein Data Bank", "Cambridge Crystallographic Data Centre", "ClinVar", "ProteomeXchange", "GenBank"))
    expect_true(any(grepl(w, nm, fixed = TRUE)), label = w)
  # the repositories other finders read are not on it
  expect_false(any(reg$host %in% c("osf.io", "zenodo.org", "github.com", "figshare.com", "datadryad.org")))
})

test_that("a deposit in the Protein Data Bank or the PDB counts, by the names papers use (#857)", {
  shared <- function(x) module_run(test_paper(x), "open_practices")$summary_table$data_sharing
  for (x in c("The data have been deposited in the Protein Data Bank.",
              "All data are available at the Protein Data Bank under accession 7XYZ.",
              "The data have been deposited in the PDB under accession code 7XYZ.")) {
    expect_equal(shared(x), "repository", label = x)
    expect_equal(registry_links(test_paper(x))$registry_name, "Worldwide Protein Data Bank", label = x)
  }
  # a longer name still gives its own repository, and only that one
  r <- registry_links(test_paper("The data have been deposited in the RCSB Protein Data Bank."))
  expect_equal(r$registry_name, "RCSB Protein Data Bank")
  # reusing a structure is not sharing, and "pdb" in small letters is no name
  expect_true(is.na(shared("Structures were downloaded from the Protein Data Bank.")))
  expect_equal(nrow(registry_links(test_paper("Models were saved in the pdb file format and deposited."))), 0)
})
