# the demo paper with its references numbered 0 to 4, as it was stored when
# the tests of ref_accuracy below were written (it is stored with 1 to 5 since
# the bibr 12.0 form); these tests name references by those numbers
demopaper0 <- function() {
  p <- demopaper()
  p$bib$bib_id <- p$bib$bib_id - 1L
  p$bib_match$bib_id <- p$bib_match$bib_id - 1L
  cites <- p$xref$xref_type == "bib"
  p$xref$target_id[cites] <- p$xref$target_id[cites] - 1L
  p
}


# title searches that find nothing, for tests whose references cite a DOI
# that does not exist (these are searched by title)
mock_no_search <- function(env = parent.frame()) {
  local_mocked_bindings(
    crossref_query = \(ref, ...) data.frame(ref = unlist(ref), DOI = NA_character_),
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), error = logical(0)),
    semanticscholar_query = \(title) data.frame(query = integer(0),
      doi = character(0), url = character(0), title = character(0),
      year = integer(0), authors = character(0), venue = character(0),
      type = character(0), error = logical(0)),
    .package = "metacheck", .env = env)
}

test_that("ref_consistency", {
  module <- "ref_consistency"
  mods <- module_list()
  expect_true(module %in% mods$name)

  paper <- demopaper()

  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "yellow")   # yellow, not red (#695, point 2)
  # not Debruine (2025), which the text cites without a link (#716)
  expect_setequal(mod_output$table$bib_id, c(2, 4, 5))
  expect_equal(mod_output$module, module)

  # iteration
  skip_no_psychsci()
  paper <- psychsci[c(23, 25)]
  mod_output1 <- module_run(paper[[1]], module)
  mod_output2 <- module_run(paper[[2]], module)
  mod_output3 <- module_run(paper, module)
  t12 <- rbind(mod_output1$table, mod_output2$table)
  diffs <- dplyr::setdiff(t12, mod_output3$table)
  expect_equal(nrow(diffs), 0)
})

test_that("ref_miscitation", {
  module <- "ref_miscitation"
  mods <- module_list()
  expect_true(module %in% mods$name)

  paper <- demopaper()

  ## custom db
  test_doi <- "10.1037/0003-066x.54.6.408"
  db <- data.frame(
    doi = test_doi,
    reftext = "The full reference (this is a test)",
    warning = "Lorem ipsum this is a test..."
  )

  mod_output <- module_run(paper, module, db = db)
  expect_equal(mod_output$table$doi[[1]], test_doi)
  # the bib_id of the miscited reference
  expect_equal(mod_output$summary_table$`miscite_10.1037/0003-066x.54.6.408`,
               2)

  ## all matched papers are reported
  db <- data.frame(
    doi = unique(na.omit(paper$bib$doi))[1:2],
    reftext = c("Reference A", "Reference B"),
    warning = c("Warning A", "Warning B")
  )
  mod_output <- module_run(paper, module, db = db)
  # the sentence on how many references were checked, and one part per paper
  expect_length(mod_output$report, 3)
})


test_that("ref_accuracy", {
  # doi.org reports the demo paper's two unresolved DOIs as not existing; a
  # title search finds the first (faux, in DataCite) and not the second
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE),
                        crossref_doi = \(doi, ...) data.frame(DOI = doi),
                        crossref_query = \(ref, ...) data.frame(ref = unlist(ref), DOI = NA_character_),
                        datacite_query = \(title, ...) {
                          k <- grep("^Faux", title)
                          data.frame(query = k, doi = rep("10.5281/zenodo.2669586", length(k)),
                                     title = title[k], year = 2019L, authors = "DeBruine, Lisa",
                                     type = "Software", error = FALSE)
                        },
                        semanticscholar_query = \(title) data.frame(query = integer(0),
                          doi = character(0), url = character(0), title = character(0),
                          year = integer(0), authors = character(0), venue = character(0),
                          type = character(0), error = logical(0)))
  module <- "ref_accuracy"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no references
  paper <- demopaper()
  paper$bib <- paper$bib[c(), ]
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # no bib_match: nothing is checked, but references without a DOI are
  # counted
  paper <- demopaper()
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_match(mod_output$summary_text, "not looked up at Crossref")
  expect_equal(mod_output$summary_table$refs_checked, 0)
  expect_equal(mod_output$summary_table$no_doi, 1)
  expect_match(mod_output$summary_text, "and 1 does not")

  # relevant references
  paper <- demopaper()
  mod_output <- module_run(paper, module)
  expect_equal(nrow(mod_output$table), nrow(paper$bib))

  # references that supplied a DOI are checked; the demo paper includes two
  # references with a DOI that does not exist, and one without a DOI, which
  # Crossref matched by title (#528). The work of the first DOI is found by
  # its title, so it is flagged with that record; the second is not found.
  # Crossref's match for the reference without a DOI has the cited title,
  # shortened, and two authors the reference omits, so it is flagged too.
  st <- mod_output$summary_table
  expect_equal(st$refs_checked, 4)
  expect_equal(st$no_doi, 1)
  expect_equal(st$incoherent, 2)
  expect_equal(mod_output$traffic_light, "yellow")
  unresolved <- mod_output$table[mod_output$table$tier == "unresolved", ]
  expect_equal(unresolved$incoherent, c(TRUE, FALSE))
  expect_equal(unresolved$not_found, c(FALSE, TRUE))
  # the package's DOI at CRAN (Crossref) or Zenodo (DataCite)
  expect_match(unresolved$doi.match[1], "faux|zenodo\\.2669586", ignore.case = TRUE)
  report <- paste(unlist(mod_output$report), collapse = "\n")
  expect_match(report, "the DOI shown is that of the work found by the cited title in", fixed = TRUE)
  expect_match(report, "The cited DOI is not registered at doi.org.", fixed = TRUE)

  # a checked reference (one whose DOI resolves) whose cited journal differs
  # from the record its DOI points to is also incoherent. Corrupt the journal
  # of a "provided" reference and confirm one more reference is flagged.
  checked_id <- mod_output$table$bib_id[mod_output$table$tier == "provided"][[1]]
  bad <- demopaper()
  bad$bib$container[bad$bib$bib_id == checked_id] <-
    "A Completely Different Journal Name"
  bad_out <- module_run(bad, module)
  expect_equal(bad_out$traffic_light, "yellow")
  expect_equal(bad_out$summary_table$incoherent, 3)

  # min_mismatches controls whether a single title/author mismatch flags. A lone
  # author mismatch flags at the default (1) but not when set to 2.
  auth <- demopaper()
  auth$bib$authors[auth$bib$bib_id == checked_id] <- "Nonexistent, A; Madeup, B"
  loose  <- module_run(auth, module)                       # default = 1
  expect_warning(strict <- module_run(auth, module, min_mismatches = 2), "deprecated")
  # the lone author mismatch adds one only at the sensitive setting
  expect_equal(loose$summary_table$incoherent, 3)
  expect_equal(strict$summary_table$incoherent, 1)
})

test_that("ref_replication", {
  module <- "ref_replication"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no references
  paper <- demopaper()
  paper$bib <- paper$bib[c(), ]
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # no DOIs
  paper <- demopaper()
  paper$bib$doi[[1]] <- NA
  paper$bib <- paper$bib[is.na(paper$bib$doi), ]
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # relevant references
  paper <- demopaper()
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "info")
  expect_equal(nrow(mod_output$table), 1)

  mod_output <- module_run(paper, module, show_outcomes = TRUE)
  expect_equal(mod_output$table$replication_outcome, "failed")
  expect_equal(mod_output$table$replication_type, "replication")
})

test_that("ref_retraction", {
  module <- "ref_retraction"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no references
  paper <- demopaper()
  paper$bib <- paper$bib[c(), ]
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # no DOIs
  paper <- demopaper()
  paper$bib <- paper$bib[is.na(paper$bib$doi), ]
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # relevant references
  paper <- demopaper()
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "info")
  expect_equal(nrow(mod_output$table), 1)
  expect_equal(mod_output$table$retractionwatch, "Retraction")
})

test_that("ref_pubpeer", {
  skip_no_psychsci()
  module <- "ref_pubpeer"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # no references
  paper <- demopaper()
  paper$bib <- paper$bib[c(), ]
  paper$bib_match <- paper$bib_match[c(), ]
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # no bib_match
  paper <- demopaper()
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "info")
  # 2, not 3: one of the 3 comments on 10.1177/0956797614520714 is Statcheck's,
  # which is left out of the count (#695, point 14); PubPeer's own data, so
  # this changes when someone comments on the cited papers
  expect_equal(sum(mod_output$table$total_comments), 2)

  # no DOIs
  paper <- demopaper()
  paper$bib <- paper$bib[is.na(paper$bib$doi), ]
  paper$bib_match <- NULL
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "na")
  expect_null(mod_output$table)

  # relevant references
  paper <- demopaper()
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "info")
  expect_equal(sum(mod_output$table$total_comments), 2)   # see above

  # multiple papers
  paper <- psychsci[c(4, 9)]
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "info")
  expect_gte(nrow(mod_output$table), 2)
  expect_equal(mod_output$summary_table$paper_id, names(psychsci)[c(4, 9)])
}, "mock")


test_that("ref_summary", {
  module <- "ref_summary"
  mods <- module_list()
  expect_true(module %in% mods$name)

  # relevant references
  paper <- demopaper()
  mod_output <- module_run(paper, module)
  expect_equal(mod_output$traffic_light, "info")
  expect_equal(nrow(mod_output$table), 5)
  expect_in("doi", names(mod_output$table))
  expect_disjoint("crossref_doi_mismatch", names(mod_output$table))
  expect_disjoint("retractionwatch", names(mod_output$table))

  # chaining 1
  paper <- demopaper()
  mod_output <- paper |>
    module_run("ref_accuracy") |>
    module_run(module)
  expect_in("accuracy_mismatch", names(mod_output$table))
  expect_disjoint("retractionwatch", names(mod_output$table))
})

test_that("ref_pubpeer reports a failed PubPeer request instead of stopping (U23)", {
  # pubpeer_comments() gives NULL for an error answer; the join stopped on it
  local_mocked_bindings(pubpeer_comments = function(doi) NULL)
  mo <- module_run(demopaper(), "ref_pubpeer")
  expect_equal(mo$traffic_light, "fail")
  expect_match(mo$summary_text, "PubPeer could not be reached", fixed = TRUE)
})

test_that("ref_consistency reports a citation to a missing reference, and reads 'bib' xrefs (U115, U207)", {
  # a citation with a bib_id that is not in the bibliography was never
  # reported, and an older bibr export ("bib" xrefs) had no citations at all
  p <- demopaper()
  x <- p$xref[p$xref$xref_type == "bib", ][1, ]
  x$xref_id <- max(p$xref$xref_id) + 1L
  x$target_id <- 99L; x$contents <- "(Nobody, 1900)"
  p$xref <- rbind(p$xref, x)
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$summary_table$n_missing, 1)
  expect_true(99L %in% mo$table$bib_id)

  p2 <- demopaper()
  n_cited <- module_run(p2, "ref_consistency")$summary_table$n_xrefs
  p2$xref$xref_type[p2$xref$xref_type == "bibr"] <- "bib"
  expect_equal(module_run(p2, "ref_consistency")$summary_table$n_xrefs, n_cited)
})

# a paper for ref_consistency: its sentences, its references (authors and year),
# the citations the reader found, with the reference each is linked to (NA for
# none), and the rows of a table
ref_paper <- function(text, authors, year, cite = character(0), link = rep(NA_integer_, length(cite)),
                      cells = NULL) {
  p <- test_paper(text)
  n <- length(authors)
  tables <- list(
    text = list(text = text, text_id = seq_along(text), paragraph_id = rep(1L, length(text)),
                section_id = rep(1L, length(text)), formatted = text),
    section = list(section_id = 1L, header = "Test", section_type = "unknown"),
    bib = list(bib_id = seq_len(n), authors = authors, year = year,
               title = paste("The title of reference number", seq_len(n))),
    xref = list(xref_id = seq_along(cite), xref_type = rep("bib", length(cite)), contents = cite,
                target_id = link,
                text_id = vapply(cite, \(x) c(grep(x, text, fixed = TRUE), NA)[1], 1L, USE.NAMES = FALSE))
  )
  p <- .bibr12_paper(p$paper_id, p$info, tables, p$extraction)
  if (!is.null(cells)) p$table <- dplyr::tibble(table_id = 1L, contents = list(cells))
  p
}

test_that("ref_consistency looks for the authors and year before it reports a citation or reference (#716)", {
  p <- ref_paper(
    text = c("This is known (Debruine, 2025; Müller et al., 2019).",
             "Nicholls and colleagues (2007, 2008) disagree.",
             "It was measured twice (Open Science Collaboration, 2015).",
             "Lee & Lang (2006) and Nobody (1900) found the same, see also p. 191."),
    authors = c("DeBruine, L.", "Muller, A., Weber, B., & Koch, C.", "Nicholls, M. E. R., & Orr, C. A.",
                "Open Science Collaboration", "Lang, A.", "Uncited, U."),
    year = c("2025", "2019", "2008", "2015", "2006", "2011"),
    cite = c("(Debruine, 2025;", "Nobody (1900)", "p. 191"))
  mo <- module_run(p, "ref_consistency")
  # Lang (2006) is not "Lee & Lang (2006)"
  expect_setequal(stats::na.omit(mo$table$bib_id), c(5L, 6L))
  # "p. 191" is not a citation
  expect_equal(mo$table$contents[is.na(mo$table$bib_id)], "Nobody (1900)")
  expect_equal(mo$summary_table$n_missing, 1)
  expect_equal(mo$summary_table$n_extra, 2)
  expect_equal(mo$summary_table$n_matched, 5)
  expect_equal(mo$traffic_light, "yellow")
  expect_match(paste(mo$report, collapse = " "), "1 citation and 4 references", fixed = TRUE)

  # all found: green
  p <- ref_paper("This is known (Debruine, 2025).", "DeBruine, L.", "2025", cite = "(Debruine, 2025)")
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$traffic_light, "green")
  expect_equal(nrow(mo$table), 0)
})

test_that("ref_consistency settles a reference only with a citation of its own authors (#716)", {
  # reports of a paper with one citation, which the reader did not link
  uncited <- \(cite, authors) module_run(ref_paper(paste0("This is known (", cite, ", 2013)."), authors,
    rep("2013", length(authors)), cite = paste0("(", cite, ", 2013)")), "ref_consistency")$table$bib_id
  two <- "Szpunar, K. K., & Schacter, D. L."
  four <- "Szpunar, K. K., Addis, D. R., McLelland, V. C., & Schacter, D. L."
  expect_equal(uncited("Szpunar & Schacter", c(four, two)), 1L)
  expect_equal(uncited("Szpunar et al.", c(four, two)), 2L)
  expect_equal(uncited("Szpunar, Addis, et al.", c(four, two)), 2L)
  # nothing fits: the reference and the citation (NA) are both reported
  expect_equal(uncited("Szpunar", four), c(1L, NA))
  expect_equal(uncited("Szpunar & Addis", two), c(1L, NA))

  # the ways the readers write the authors
  for (who in c("O'Brien, K., & Van der Berg, J.", "O'Brien K, van der Berg J", "O'Brien, K; Van Der Berg, J",
                "K. O'Brien and J. van der Berg", "O'Brien, K., III, & Van der Berg, J.")) {
    expect_length(uncited("O'Brien & Van der Berg", who), 0)
    expect_length(uncited("O'Brien and colleagues", who), 0)
    expect_equal(uncited("O'Brien et al.", who), c(1L, NA), info = who)
  }
  expect_length(uncited("Davies", "Davies, Mark"), 0)
  expect_length(uncited("RStudio Team", "Team, Rstudio"), 0)
  expect_length(uncited("R Core Team", "Core, Team"), 0)
  expect_length(uncited("WHO", "World Health Organization"), 0)

  # the year in front, and the list of references printed as text
  p <- ref_paper(c("In 2011, Ash and colleagues saw this.", "Birch, B., & Elm, E. (2002)."),
                 c("Ash, A., & Fir, F.", "Birch, B., & Elm, E."), c("2011", "2002"))
  expect_equal(module_run(p, "ref_consistency")$table$bib_id, 2L)
})

test_that("ref_consistency keeps references of the same author and year apart (#716)", {
  # the first citation is linked to the first of the two; nothing cites the
  # second. The reader also marked a citation without its text.
  authors <- c("Smith, A., Jones, B., & Lee, C.", "Smith, A., Brown, C., & Lee, C.")
  p <- ref_paper("This is known (Smith et al., 2010).", authors, c("2010", "2010"),
                 cite = c("(Smith et al., 2010)", ""), link = c(1L, 1L))
  p$xref$contents[2] <- NA
  p$xref$text_id[2] <- 1L
  expect_equal(module_run(p, "ref_consistency")$table$bib_id, 2L)
  # with a letter, the second is cited
  p <- ref_paper("This is known (Smith et al., 2010a, b).", authors, c("2010", "2010"),
                 cite = "(Smith et al., 2010a", link = 1L)
  p$bib$year_suffix <- c("a", "b")
  expect_equal(module_run(p, "ref_consistency")$traffic_light, "green")
})

test_that("ref_consistency reads short names, names in capitals and given names (#716)", {
  # whether the paper's only reference is found in its sentence
  cited <- \(text, who) nrow(module_run(ref_paper(text, who, "2020"), "ref_consistency")$table) == 0
  expect_true(cited("Shown by Li & Zhang (2020).", "Li J, Zhang Y"))
  expect_false(cited("Group J (2020) scored higher.", "Li J"))
  for (who in c("SMITH, J., LI, K., & LEE, M.", "SMITH J, LI K, LEE M")) {
    expect_true(cited("Shown by Smith, Li, and Lee (2020).", who), info = who)
    expect_false(cited("Shown by Smith (2020).", who), info = who)
  }
  expect_true(cited("Shown by Li (2020).", "LI, A."))
  # "Jr." is no name, and a double name can be written with or without a hyphen
  expect_true(cited("Shown by Behmer and Fournier (2020).", "Behmer, L P; Jr, ; Fournier, L R"))
  expect_true(cited("Shown by Reales-Avilés (2020).", "Reales Avilés, J. M."))
  expect_true(cited("Shown by Reales Avilés (2020).", "Reales-Avilés, J. M."))
  expect_true(cited("Gezeigt von Müller und Schmidt (2020).", "Müller, A., & Schmidt, B."))
  # one author, not two
  for (who in c("DeBruine, Lisa M", "DeBruine, Lisa Marie")) {
    expect_true(cited("Shown by DeBruine (2020).", who), info = who)
    expect_false(cited("Shown by DeBruine and colleagues (2020).", who), info = who)
  }
  # an organisation's capitals, but not those of "R Core Team"
  expect_true(cited("The NHS (2020) recommends it.", "National Health Service"))
  expect_false(cited("We conducted an RCT (2020) in five hospitals.", "R Core Team"))
})

test_that("ref_consistency takes no citation of another reference for one of this reference (#716)", {
  # a paper that cites the first of its two references, and what is reported of it
  reported <- \(cite, authors, link = 1L) module_run(ref_paper(paste0("Shown by ", cite, "."), authors,
    c("2020", "2020"), cite = cite, link = link), "ref_consistency")$table$bib_id
  expect_equal(reported("Berg (2020)", c("Berg, A.", "van der Berg, J.")), 2L)
  expect_equal(reported("American Heart Association (2020)",
                        c("American Heart Association", "American Psychological Association")), 2L)
  three <- c("Lee, A., Lang, B., & Kim, C.", "Lang, B., & Kim, C.")
  expect_equal(reported("Lee, Lang, & Kim (2020)", three), 2L)
  # linked to the wrong one of the two: the names count
  expect_length(reported("Lang & Kim (2020)", three), 0)
  # double names, also when the reader made no link
  for (link in c(1L, NA)) {
    expect_equal(reported("Smith-Brown (2020)", c("Smith-Brown, A.", "Brown, B."), link), 2L)
    expect_equal(reported("O'Brien (2020)", c("O'Brien, K.", "Brien, M."), link), 2L)
  }
  # but a dash can also stand before a name
  expect_length(reported("one theory\u2014Brown (2020)", c("Brown, B.", "Brown, B."), NA), 0)
  # two authors of the same name, linked to the reference of one of them
  expect_length(reported("Hartigan & Hartigan (2020)", c("Hartigan, J., & Hartigan, P.", "Hartigan, P."), 2L), 0)

  # the letter of another citation in the sentence
  p <- ref_paper("Both Smith (2010) and Jones (2010b) found this.", c("Smith, A.", "Smith, A.", "Jones, B."),
                 rep("2010", 3), cite = c("Smith (2010)", "Jones (2010b)"), link = c(1L, 3L))
  p$bib$year_suffix <- c("a", "b", "b")
  expect_equal(module_run(p, "ref_consistency")$table$bib_id, 2L)
  # "" for no letter, as in papers from Grobid
  p <- ref_paper("This is known (Smith et al., 2010).",
                 c("Smith, A., Jones, B., & Lee, C.", "Smith, A., Brown, C., & Lee, C."), c("2010", "2010"),
                 cite = "(Smith et al., 2010)", link = 1L)
  p$bib$year_suffix <- c("", "")
  expect_equal(module_run(p, "ref_consistency")$table$bib_id, 2L)
  p <- ref_paper("This is known (Smith, 2010a).", "Smith, A.", "2010")
  p$bib$year_suffix <- ""
  expect_equal(module_run(p, "ref_consistency")$traffic_light, "green")
})

test_that("ref_consistency looks at the place of a citation in its sentence (#716)", {
  # both are marked as "(2020)", and only Smith is in the list
  p <- ref_paper("Smith (2020) found one thing, while Jones (2020) found another.", "Smith, A.", "2020",
                 cite = c("(2020)", "(2020)"), link = c(1L, NA))
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$summary_table$n_missing, 1)
  expect_equal(mo$summary_table$n_matched, 0)
  p <- ref_paper("Jones (2020) found one thing, while Smith (2020) found another.", "Smith, A.", "2020",
                 cite = c("(2020)", "(2020)"))
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$summary_table$n_missing, 1)
  expect_equal(mo$summary_table$n_matched, 2)   # the citation and the reference
  expect_named(mo$table, c("paper_id", "bib_id", "reference", "contents", "text"))
})

test_that("ref_consistency takes no date for a citation (#716)", {
  extra <- \(text, who, year) module_run(ref_paper(text, who, year), "ref_consistency")$summary_table$n_extra
  expect_equal(extra("The study was done in May 2020.", "May, R. M.", "2020"), 1)
  expect_equal(extra("This is known (May 2020).", "May, R. M.", "2020"), 0)
  expect_equal(extra("May (2020) says so.", "May, R. M.", "2020"), 0)
  expect_equal(extra("In 2020, Smith (2019) was replicated.", c("Smith, A.", "Smith, A."), c("2019", "2020")), 1)
  expect_equal(extra("In 2020, Smith et al. (2019) were replicated.", "Smith, A., Jones, B., & Lee, C.", "2020"), 1)
  expect_equal(extra("In 2020, Smith replicated this.", "Smith, A.", "2020"), 0)

  # what is reported of a text that is marked as a citation
  missing <- \(cite) module_run(ref_paper(paste("Known", cite), "Ash, A.", "2001", cite = cite),
                                "ref_consistency")$summary_table$n_missing
  for (cite in c("April 13, 2004)", "August 11,2017.", "(31 December 2013)", "to May 3, 2021)", "May 26, 2017,190"))
    expect_equal(missing(cite), 0, info = cite)
  for (cite in c("May 2020)", "(April & May, 2020)", "Poort and Rodd (2017, May 30)", "(Smith, May 5, 2020)"))
    expect_equal(missing(cite), 1, info = cite)
})

test_that("ref_consistency reports a citation without a year that is not in the list (#716)", {
  cite <- c("(Nobody, n.d.)", "(Nobody, In press)", "(Nobody et al., manuscript under review)",
            "(Elm, in press)", "submitted)", "(Fig 3B)", "(Nobody, personal communication)")
  p <- ref_paper(paste("This is known", c(cite[1:4], "(Ash, 2001; submitted)", cite[6:7])),
                 c("Ash, A.", "Elm, E."), c("2001", NA), cite = c("(Ash, 2001;", cite), link = c(1L, rep(NA, 7)))
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$table$contents, cite[1:3])
  expect_equal(mo$summary_table$n_matched, 2)   # Elm (in press), from both sides
  expect_match(paste(mo$report, collapse = " "), "We left out 3 texts marked as a citation", fixed = TRUE)
})

test_that("ref_consistency looks for the number in papers that cite by number (#716)", {
  a <- c("Ash, A.", "Birch, B.", "Cedar, C.", "Date, D.", "Elm, E.", "Fir, F.")
  y <- as.character(2001:2006)
  extra <- \(...) module_run(ref_paper(..., authors = a, year = y), "ref_consistency")$table$bib_id
  p <- ref_paper(c("This is known [1].", "This too [2-4].", "The mean was 5 (95% CI [5, 6]).", "Birch et al. [2] and Yew et al. [9]."),
                 a, y, cite = c("[1]", "[2-4]", "[2]", "[9]", "Birch et al. [2]", "Yew et al. [9]"),
                 link = c(1L, 2L, 2L, NA, NA, NA))
  mo <- module_run(p, "ref_consistency")
  expect_setequal(stats::na.omit(mo$table$bib_id), c(5L, 6L))
  expect_equal(mo$table$contents[is.na(mo$table$bib_id)], c("[9]", "Yew et al. [9]"))

  # results in brackets are not citations; "in 2017 [4, 5]", "COVID-19 [4, 5]" and
  # "IL-10 [5]" are
  square <- c("This is known [1].", "This too [2].", "And that [3].")
  expect_equal(extra(c(square, "It took 5 [4-6] days.", "Ages were 58 [1-841].", "The scale [1-6] was new."),
                     cite = c("[1]", "[2]", "[3]"), link = 1:3), 4:6)
  for (s in c("Date did so in 2017 [4, 5].", "They had COVID-19 [4, 5].")) {
    expect_equal(extra(c(square, s), cite = c("[1]", "[2]", "[3]"), link = 1:3), 6L, info = s)
  }
  expect_equal(extra(c(square, "It lowered IL-10 [5]."), cite = c("[1]", "[2]", "[3]"), link = 1:3), c(4L, 6L))
  expect_equal(extra(c("This is known (1).", "This too (2).", "So F(1, 6) = 5.2 and M = 4 (5).", "And that (3, 4)."),
                     cite = c("(1)", "(2)"), link = 1:2), 5:6)

  # the numbers of equations and pages are none, either
  expect_equal(extra(c("This is known (1).", "This too (2).", "It follows from Eq. (3) and equation (4)."),
                     cite = c("(1)", "(2)"), link = 1:2), 3:6)

  # raised numbers, which stand right behind a word
  raised <- c("This is known1.", "This too2,3.")
  expect_length(extra(c(raised, "And this4-6."), cite = c("1", "2,3"), link = 1:2), 0)
  expect_equal(extra(c(raised, "They say so (p.4, pp.5-6)."), cite = c("1", "2,3"), link = 1:2), 4:6)
  # in a table, only there or in the column of references
  cells <- list(c("Dose", "n", "Refs."), c("1-6 mg", "4, 5", "4"), c("4,001-6,000", "6", "5"))
  expect_equal(extra(raised, cite = c("1", "2,3"), link = 1:2, cells = cells), 6L)
})

test_that("ref_consistency reads the numbers of a citation without a link (#716)", {
  # what is reported of a citation without a link, in a paper with four references
  missing <- \(cite, known = c("[1]", "[2]", "[3]", "[4]")) module_run(
    ref_paper(c(paste0("Known ", known, "."), paste0("See ", cite, ".")), c("Ash, A.", "Birch, B.", "Cedar, C.", "Date, D."),
              as.character(2001:2004), cite = c(known, cite), link = c(1:4, NA)), "ref_consistency")$table$contents
  for (cite in c("[2-4]", "[1-2-3]", "[2--4]", "[3-", "Buschman et al. [4]")) expect_length(missing(cite), 0)
  for (cite in c("[2-9]", "[3-4-5]", "Buschman et al. [9]")) expect_equal(missing(cite), cite)
  # a number of more than three figures is no citation, and neither is a date
  for (cite in c("See [1-9999999999]", "See [2020-01-01]", "[30-11-2017]", "[19-6-30]")) expect_length(missing(cite), 0)
  # in round brackets only behind a name
  for (cite in c("Buschman et al. (999)", "Tapki (70)")) {
    expect_equal(missing(cite), cite)
    expect_equal(missing(cite, c("(1)", "(2)", "(3)", "(4)")), cite)
  }
  for (cite in c("Buschman et al. (4)", "patients (120)", "BRCA (949)")) expect_length(missing(cite), 0)
})

test_that("ref_consistency names references it could not look for (#716)", {
  p <- ref_paper("This is known (Ash, 2001).", c("Ash, A.", NA), c("2001", "2002"),
                 cite = "(Ash, 2001)", link = 1L)
  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$traffic_light, "green")
  expect_equal(mo$summary_table$n_extra, 0)
  expect_equal(mo$summary_table$n_unread, 1)
  expect_match(mo$summary_text, "entries that could be checked were cross-referenced", fixed = TRUE)
  expect_match(paste(mo$report, collapse = " "), "We could not check whether 1 reference is cited", fixed = TRUE)

  # none could be looked for: not green
  mo <- module_run(ref_paper("This is known.", c(NA_character_, NA), c("2001", NA)), "ref_consistency")
  expect_equal(mo$traffic_light, "na")
  expect_match(mo$summary_text, "could not be checked", fixed = TRUE)
})

test_that("ref_accuracy counts a reference with several bib_match rows once, and ignores footnote markers in titles (U114)", {
  mock_no_search()
  # doi.org reports the demo paper's two unresolved DOIs as not existing
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE),
                        crossref_doi = \(doi, ...) data.frame(DOI = doi))
  # three joins multiplied duplicate bib_match rows (3 copies: 31 rows for 5
  # references); <sup> markers were compared as part of the title
  p <- demopaper()
  n <- nrow(module_run(p, "ref_accuracy")$table)
  p$bib_match <- rbind(p$bib_match, p$bib_match[1, ], p$bib_match[1, ])
  expect_equal(nrow(module_run(p, "ref_accuracy")$table), n)

  p <- demopaper()
  i <- match(p$bib_match$bib_id[1], p$bib$bib_id)
  before <- module_run(p, "ref_accuracy")$table
  p$bib$title[i] <- paste0(p$bib$title[i], "<sup>1</sup>")
  after <- module_run(p, "ref_accuracy")$table
  expect_equal(after$title_mismatch, before$title_mismatch)
})

test_that("ref_accuracy accepts a cited DOI written as a URL", {
  # a PLOS article URL around the matched DOI was flagged as a DOI mismatch
  p <- demopaper0()
  i <- match(p$bib_match$bib_id[1], p$bib$bib_id)
  doi <- p$bib_match$doi[1]
  p$bib$doi[i] <- paste0("http://journals.plos.org/plosone/article?id=", doi)
  tbl <- module_run(p, "ref_accuracy")$table
  expect_false(tbl$doi_mismatch[tbl$bib_id == p$bib_match$bib_id[1]])
  p$bib$doi[i] <- paste0("https://doi.org/", toupper(doi))
  tbl <- module_run(p, "ref_accuracy")$table
  row <- tbl$bib_id == p$bib_match$bib_id[1]
  expect_false(tbl$doi_mismatch[row])
  expect_false(tbl$incoherent[row])

  # a genuinely different DOI is still flagged (the cited DOI could not be
  # looked up, so the record was found by a title search; a record found by
  # the cited DOI itself is an alias)
  p$bib$doi[i] <- "https://doi.org/10.1037/0003-066x.54.6.4 09"
  p$bib_match$score[1] <- 80
  tbl <- module_run(p, "ref_accuracy")$table
  expect_true(tbl$doi_mismatch[row])
  expect_true(tbl$incoherent[row])

  # an unresolved DOI written as a URL links to doi.org once
  p$bib_match <- p$bib_match[-1, ]
  p$bib$doi[i] <- paste0("https://doi.org/", doi)
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))
  mock_no_search()
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$table$tier[mo$table$bib_id == p$bib$bib_id[i]], "unresolved")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_false(grepl("doi.org/https", report, fixed = TRUE))
  expect_match(report, paste0("https://doi.org/", doi), fixed = TRUE)
})

test_that("ref_accuracy asks doi.org about a cited DOI without a record", {
  p <- demopaper0()
  i <- match(1, p$bib$bib_id)
  own_rec <- p$bib_match[p$bib_match$bib_id == 1, ]
  p$bib_match <- p$bib_match[p$bib_match$bib_id != 1, ]
  ra <- NULL
  # the record doi.org returns: none, or that of the cited work
  csl <- NULL
  no_csl <- data.frame(doi = NA_character_, title = NA_character_, year = NA_integer_,
                       container = NA_character_, bib_type = NA_character_)
  no_csl$authors <- list(data.frame(given = character(0), family = character(0)))
  local_mocked_bindings(doi_csl = \(doi) csl %||% no_csl[rep(1, length(doi)), ])
  # the answer for bib 1; the demo's other unresolved DOIs get none
  local_mocked_bindings(doi_ra = \(doi) {
    own <- doi == p$bib$doi[i]
    data.frame(doi = doi, ra = ifelse(own, ra$ra, NA_character_),
               exists = ifelse(own, ra$exists, NA))
  })
  row <- \(mo) mo$table[mo$table$bib_id == 1, ]

  # doi.org: the DOI does not exist
  # (and its title is not found: listed as not found)
  mock_no_search()
  ra <- list(ra = NA_character_, exists = FALSE)
  mo <- module_run(p, "ref_accuracy")
  expect_equal(row(mo)$tier, "unresolved")
  expect_false(row(mo)$incoherent)
  expect_true(row(mo)$not_found)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "is not registered at doi.org", fixed = TRUE)

  # doi.org could not be asked: not checked, not flagged
  ra <- list(ra = NA_character_, exists = NA)
  mo <- module_run(p, "ref_accuracy")
  expect_equal(row(mo)$tier, "unconfirmed")
  expect_false(row(mo)$incoherent)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "no answer from doi.org", fixed = TRUE)

  # the DOI is registered with another agency: listed, not flagged
  ra <- list(ra = "mEDRA", exists = TRUE)
  mo <- module_run(p, "ref_accuracy")
  expect_equal(row(mo)$tier, "registered")
  expect_false(row(mo)$incoherent)
  expect_equal(row(mo)$doi_ra, "mEDRA")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "DOIs that could not be checked", fixed = TRUE)
  expect_match(report, "mEDRA", fixed = TRUE)
  expect_match(mo$summary_text, "1 cited DOI is registered, but no record was retrieved for it", fixed = TRUE)

  # doi.org returns the agency's record: compared like a Crossref record
  csl <- data.frame(doi = own_rec$doi, title = own_rec$title, year = own_rec$year,
                    container = own_rec$container, bib_type = own_rec$bib_type)
  csl$authors <- own_rec$authors
  mo <- module_run(p, "ref_accuracy")
  expect_equal(row(mo)$tier, "provided")
  expect_false(row(mo)$incoherent)
  expect_equal(row(mo)$record_source, "mEDRA")

  # ... and a record that differs from the reference is flagged
  csl$title <- "A wholly different title about something else entirely"
  mo <- module_run(p, "ref_accuracy")
  expect_equal(row(mo)$tier, "provided")
  expect_true(row(mo)$incoherent)
  expect_true(row(mo)$title_mismatch)
})

test_that("ref_accuracy lists references without a DOI that no registry holds", {
  # bib 3 (Lakens 2018) has no DOI; without its CrossRef match it is searched
  # by title in CrossRef, then in DataCite, then in Semantic Scholar
  p <- demopaper0()
  p$bib_match <- p$bib_match[p$bib_match$bib_id != 3, ]
  title <- p$bib$title[p$bib$bib_id == 3]
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  cr_title <- dc_title <- s2 <- NULL
  dc_called <- FALSE
  local_mocked_bindings(
    crossref_query = \(ref, ...) {
      q <- unlist(ref)
      if (is.na(cr_title)) return(data.frame(ref = q, DOI = NA_character_, error = "request failed"))
      data.frame(ref = q, DOI = "10.1/x", title = cr_title, score = 20)
    },
    datacite_query = \(title, ...) {
      dc_called <<- TRUE
      if (is.null(dc_title)) return(data.frame(query = integer(0), doi = character(0),
        title = character(0), year = integer(0), authors = character(0), error = logical(0)))
      data.frame(query = 1L, doi = paste0("10.2/y", c("", "z"))[seq_along(dc_title)],
                 title = dc_title, year = 2018L, authors = "Lakens", error = FALSE)
    },
    semanticscholar_query = \(title) s2 %||% data.frame(query = integer(0),
      doi = character(0), url = character(0), title = character(0),
      year = integer(0), authors = character(0), venue = character(0),
      type = character(0), error = logical(0)))
  nf <- \(mo) mo$table$not_found[mo$table$bib_id == 3]

  # found nowhere: listed, with the summary
  cr_title <- "Equivalence of something else entirely"
  mo <- module_run(p, "ref_accuracy")
  expect_true(nf(mo))
  expect_true(dc_called)
  expect_equal(mo$summary_table$not_found, 1)
  expect_match(mo$summary_text, "1 was not found in Crossref, DataCite or Semantic Scholar", fixed = TRUE)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "### References not found", fixed = TRUE)
  # without Semantic Scholar, a title the other two did not find is not
  # checked, not "not found"
  local({
    local_mocked_bindings(semanticscholar_query = \(title) stop("not searched"))
    mo <- module_run(p, "ref_accuracy", semantic_scholar = FALSE)
    expect_false(nf(mo))
    expect_true(mo$table$search_failed[mo$table$bib_id == 3])
    expect_match(mo$summary_text, "1 reference not found in Crossref or DataCite was not checked, because Semantic Scholar was not searched", fixed = TRUE)
    expect_match(paste(unlist(mo$report), collapse = "\n"), "Semantic Scholar was not searched", fixed = TRUE)
  })
  # a reference not found does not change the traffic light
  p2 <- p; p2$bib_match <- p2$bib_match[0, ]
  expect_equal(module_run(p2, "ref_accuracy")$traffic_light, "na")

  # CrossRef holds the title, with a score too low for add_bib_match()
  cr_title <- paste0(title, ": A Tutorial")
  dc_called <- FALSE
  mo <- module_run(p, "ref_accuracy")
  expect_false(nf(mo))
  expect_false(dc_called)

  # DataCite holds it, with the cited year and authors: its DOI is suggested,
  # unless another work has that title and year (a review of a book)
  cr_title <- "Equivalence of something else entirely"
  dc_title <- title
  mo <- module_run(p, "ref_accuracy")
  expect_false(nf(mo))
  expect_equal(mo$table$doi.match[mo$table$bib_id == 3], "10.2/y")
  expect_true(mo$table$doi_suggested[mo$table$bib_id == 3])
  dc_title <- c(title, title)
  mo <- module_run(p, "ref_accuracy")
  expect_false(mo$table$doi_suggested[mo$table$bib_id == 3])
  expect_match(paste(unlist(mo$report), collapse = "\n"), "2 records with this title and year", fixed = TRUE)
  # a title cut short in reading the PDF, whose full title is in the
  # reference text: the work with that full title has its DOI suggested
  p4 <- p
  p4$bib$title[p4$bib$bib_id == 3] <- sub(" Research$", "", title)
  dc_title <- title
  mo <- module_run(p4, "ref_accuracy")
  expect_true(mo$table$doi_suggested[mo$table$bib_id == 3])
  # a number that continues the title is another work, not a footnote
  dc_title <- paste(title, "2")
  mo <- module_run(p, "ref_accuracy")
  expect_false(mo$table$doi_suggested[mo$table$bib_id == 3])

  # Semantic Scholar holds it, with other authors: flagged, linking its page
  dc_title <- NULL
  s2 <- data.frame(query = 1L, doi = NA_character_, url = "https://www.semanticscholar.org/paper/abc",
                   title = title, year = 2018L, authors = "Smith, John; Jones, Ann",
                   venue = "Some Conference", type = "Conference", error = FALSE)
  mo <- module_run(p, "ref_accuracy")
  expect_false(nf(mo))
  expect_true(mo$table$incoherent[mo$table$bib_id == 3])
  expect_match(paste(unlist(mo$report), collapse = "\n"),
               "https://www.semanticscholar.org/paper/abc", fixed = TRUE)
  s2 <- NULL

  # the search failed: not listed, but counted as not checked
  cr_title <- NA
  dc_title <- NULL
  mo <- module_run(p, "ref_accuracy")
  expect_false(nf(mo))
  expect_true(mo$table$search_failed[mo$table$bib_id == 3])
  expect_match(mo$summary_text, "The title search failed for 1 reference", fixed = TRUE)

  # a title in a script written without spaces is counted in words, and
  # searched
  p3 <- p
  p3$bib$title[p3$bib$bib_id == 3] <- "\u57fa\u4e8e\u6df1\u5ea6\u5b66\u4e60\u7684\u56fe\u50cf\u8bc6\u522b\u65b9\u6cd5\u7814\u7a76"
  cr_title <- "Equivalence of something else entirely"
  expect_true(nf(module_run(p3, "ref_accuracy")))

  # a title cited twice is found for both references
  p2 <- p
  b <- p2$bib[p2$bib$bib_id == 3, ]
  b$bib_id <- 30L
  p2$bib <- rbind(p2$bib, b)
  cr_title <- title
  tbl <- module_run(p2, "ref_accuracy")$table
  expect_false(any(tbl$not_found[tbl$bib_id %in% c(3, 30)]))
})

test_that("ref_accuracy accepts author lists truncated with et al.", {
  # bib 3 (Lakens, Scheel & Isager 2018) cites only Lakens; its record has
  # all three. A confident match, so the record is compared.
  p <- demopaper0()
  i <- p$bib$bib_id == 3
  m <- p$bib_match$bib_id == 3
  p$bib_match$score[m] <- 90
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  row <- \(p) { t <- module_run(p, "ref_accuracy")$table; t[t$bib_id == 3, ] }
  expect_true(row(p)$author_mismatch)

  # "et al." in the author list, or "others" as BibTeX gives it
  p1 <- p; p1$bib$authors[i] <- "Lakens, Daniël; et al."
  expect_false(row(p1)$incoherent)
  p2 <- p; p2$bib$authors[i] <- "Lakens, Daniël; others"
  expect_false(row(p2)$incoherent)
  # "et al." only in the reference text, before the title
  p3 <- p
  ti <- p3$text$text_id == p3$bib$text_id[i]
  p3$text$text[ti] <- sub("Lakens, Daniël.", "Lakens, Daniël, et al.", p3$text$text[ti], fixed = TRUE)
  expect_false(row(p3)$incoherent)
  # also when the title was read with other capitals than the text has
  p5 <- p3; p5$bib$title[i] <- toupper(p5$bib$title[i])
  expect_false(row(p5)$incoherent)
  # the cited authors must still be the record's first authors
  p4 <- p; p4$bib$authors[i] <- "Scheel, Anne M; et al."
  expect_true(row(p4)$author_mismatch)
})

test_that("ref_accuracy compares a record that a title search finds", {
  # bib 3 without its CrossRef match is searched by title; a record with the
  # same title whose authors or year differ flags it
  p <- demopaper0()
  p$bib_match <- p$bib_match[p$bib_match$bib_id != 3, ]
  title <- p$bib$title[p$bib$bib_id == 3]
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
                        crossref_doi = \(doi, ...) data.frame(DOI = doi))
  cr_authors <- "Lakens"
  cr_year <- 2018L
  cr_container <- NA_character_
  local_mocked_bindings(
    crossref_query = \(ref, ...) {
      x <- data.frame(ref = unlist(ref), DOI = "10.1177/2515245918770963",
                      title = title, score = 20, year = cr_year,
                      type = "journal-article", `container-title` = cr_container,
                      check.names = FALSE)
      x$author <- list(data.frame(given = "A", family = cr_authors))
      x
    },
    datacite_query = \(title, ...) stop("not searched"),
    semanticscholar_query = \(title) stop("not searched"))
  row <- \(mo) mo$table[mo$table$bib_id == 3, ]

  mo <- module_run(p, "ref_accuracy")
  expect_false(row(mo)$incoherent)
  expect_false(row(mo)$not_found)

  cr_authors <- c("Smith", "Jones")
  mo <- module_run(p, "ref_accuracy")
  expect_equal(row(mo)$tier, "search")
  expect_true(row(mo)$incoherent)
  # ref_summary reports the mismatch, not "no match"
  expect_false(row(mo)$no_match)
  expect_true(row(mo)$author_mismatch)
  expect_equal(row(mo)$doi.match, "10.1177/2515245918770963")
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "The work found by its title in Crossref differs", fixed = TRUE)
  expect_equal(mo$traffic_light, "yellow")

  cr_authors <- "Lakens"
  cr_year <- 2012L
  mo <- module_run(p, "ref_accuracy")
  expect_true(row(mo)$year_mismatch)
  expect_false(row(mo)$author_mismatch)

  # and the journal of a CrossRef journal article
  cr_year <- 2018L
  cr_container <- "Psychological Methods"
  mo <- module_run(p, "ref_accuracy")
  expect_true(row(mo)$container_mismatch)
  expect_equal(row(mo)$container.match, "Psychological Methods")

  # a book is not flagged, but its DOI is suggested only when a record has
  # its title by the cited authors
  p2 <- p
  p2$bib$bib_type[p2$bib$bib_id == 3] <- "book"
  mo <- module_run(p2, "ref_accuracy")
  expect_false(row(mo)$incoherent)
  expect_false(row(mo)$not_found)
  cr_container <- NA_character_
  cr_authors <- c("Smith", "Jones")
  s2_authors <- "Smith, John"
  s2_doi <- NA_character_
  local_mocked_bindings(
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), error = logical(0)),
    semanticscholar_query = \(titles) {
      x <- data.frame(query = match(title, titles), doi = s2_doi,
                      url = "https://www.semanticscholar.org/paper/b", title = title,
                      year = 2018L, authors = s2_authors, venue = NA_character_,
                      type = NA_character_, error = FALSE)
      x[!is.na(x$query), ]
    })
  mo <- module_run(p2, "ref_accuracy")
  expect_false(row(mo)$incoherent)
  expect_false(row(mo)$doi_suggested)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "has other authors", fixed = TRUE)
  # Semantic Scholar holds the book by the cited author, without a DOI
  s2_authors <- "Lakens, Daniel"
  mo <- module_run(p2, "ref_accuracy")
  expect_false(row(mo)$incoherent)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "Semantic Scholar has no DOI", fixed = TRUE)
  # with a DOI that Crossref registers as an article in a journal the
  # reference does not name: perhaps a review of the book
  s2_doi <- "10.9/review"
  cr_year <- 2012L  # Crossref's book by other authors is another edition
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, type = "journal-article",
    `container-title` = "Journal of Book Reviews", check.names = FALSE))
  mo <- module_run(p2, "ref_accuracy")
  expect_false(row(mo)$doi_suggested)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "may be a review of the book", fixed = TRUE)
  # a book, or an article in a journal the reference names (here split at a
  # line break, "Ad- vances in Methods ..."), is suggested
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, type = "book",
    `container-title` = NA_character_, check.names = FALSE))
  mo <- module_run(p2, "ref_accuracy")
  expect_true(row(mo)$doi_suggested)
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, type = "journal-article",
    `container-title` = "Advances in Methods and Practices in Psychological Science", check.names = FALSE))
  mo <- module_run(p2, "ref_accuracy")
  expect_true(row(mo)$doi_suggested)
  # a journal whose name is in the cited title only is not named by the
  # reference ("Equivalence Testing for Psychological Research")
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, type = "journal-article",
    `container-title` = "Psychological Research", check.names = FALSE))
  mo <- module_run(p2, "ref_accuracy")
  expect_false(row(mo)$doi_suggested)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "may be a review of the book", fixed = TRUE)
  # a record of the book that lists no authors (as publishers' records of
  # books often do) is suggested; one with other authors is not (above)
  s2_authors <- NA_character_
  local_mocked_bindings(crossref_doi = \(doi, ...) data.frame(DOI = doi, type = "book",
    `container-title` = NA_character_, check.names = FALSE))
  mo <- module_run(p2, "ref_accuracy")
  expect_true(row(mo)$doi_suggested)
})

test_that("ref_accuracy discovers synthetic errors and ignores cosmetic differences", {
  # bib 1 (Eagly & Wood 1999) cites its own DOI and matches its record; each
  # case changes the citation or the record and runs the module on it
  base <- demopaper0()
  i <- match(1, base$bib$bib_id)
  m <- match(1, base$bib_match$bib_id)
  # a cited DOI that does not exist is searched by its title, which finds
  # the record
  local_mocked_bindings(
    crossref_doi = \(doi, ...) data.frame(DOI = doi),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE),
    crossref_query = \(ref, ...) {
      q <- unlist(ref)
      x <- data.frame(ref = q, DOI = ifelse(q == base$bib$title[i], base$bib_match$doi[m], NA),
                      title = q, score = 90, year = 1999L, type = "journal-article",
                      `container-title` = "American Psychologist", check.names = FALSE)
      x$author <- rep(list(base$bib_match$authors[[m]]), nrow(x))
      x
    })
  run <- function(edit) {
    p <- edit(base)
    tbl <- module_run(p, "ref_accuracy")$table
    as.list(tbl[tbl$bib_id == 1, ])
  }
  expect_false(run(identity)$incoherent)
  # given and family names swapped in the record: a note, not a flag
  r <- run(\(p) { p$bib_match$authors[[m]][2, c("given", "family")] <- c("Wood", "Wendy"); p })
  expect_false(r$incoherent)
  expect_match(r$name_note, "swapped")

  # errors that should be discovered, with the field that shows them
  errors <- list(
    year = \(p) { p$bib$year[i] <- 2004L; p },
    container = \(p) { p$bib$container[i] <- "Journal of Experimental Social Psychology"; p },
    # the title as parsed and in the reference text, which the module also
    # searches for the record's title
    title = \(p) {
      new <- "Gender differences in moral judgement: A meta-analysis"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    author = \(p) { p$bib$authors[i] <- "Smith, John; Wood, Wendy"; p },
    # a misspelled author, as in "Bernsten" for "Berntsen"
    author = \(p) { p$bib$authors[i] <- "Eagley, Alice H; Wood, Wendy"; p },
    # the DOI of another paper: its record disagrees with the citation
    title = \(p) {
      p$bib$doi[i] <- base$bib_match$doi[2]
      p$bib_match[m, setdiff(names(p$bib_match), "bib_id")] <-
        base$bib_match[2, setdiff(names(p$bib_match), "bib_id")]
      p
    },
    # a DOI that could not be looked up, so the record came from a title
    # search, and that points elsewhere
    doi = \(p) { p$bib$doi[i] <- "10.1037/0003-066x.54.6.4 09"; p$bib_match$score[m] <- 80; p },
    # a fabricated DOI that does not resolve
    unresolved = \(p) { p$bib$doi[i] <- "10.1037/0003-066x.99.9.999"; p$bib_match <- p$bib_match[-m, ]; p },
    # a changed compound surname shares only its last word with the record
    author = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "Smith Jones"
      p$bib$authors[i] <- "Brown Jones, Alice H; Wood, Wendy"; p
    },
    # a surname is not found across the boundary to the given name
    author = \(p) { p$bib$authors[i] <- "Eag, Ly; Wood, Wendy"; p },
    author = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "St. John"
      p$bib$authors[i] <- "Smith, John; Wood, Wendy"; p
    },
    # the record's title continues without a title delimiter
    title = \(p) {
      p$bib_match$title[m] <- "The Origins of Sex Differences in Human Behavior"
      new <- "The Origins of Sex Differences in Human Behaviorism and the Long-Term Effects of Hormone Therapy"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    title = \(p) {
      p$bib_match$title[m] <- "The Origins of Sex Differences in Human Behavior"
      new <- "The Origins of Sex Differences in Human Behavior and the Long-Term Effects of Hormone Therapy"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    # the record's title is found in the reference text only inside a word
    title = \(p) {
      p$bib_match$title[m] <- "Learning changes human behaviour"
      new <- "Unlearning changes human behaviour: A different account of animal cognition"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    # a short record title that is found in the reference text as the journal
    title = \(p) { p$bib_match$title[m] <- "American Psychologist"; p },
    # a misspelling that a spelling-variant rule must not fold ("Rolles")
    title = \(p) {
      new <- sub("Roles", "Rolles", p$bib$title[i], fixed = TRUE)
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    # one word changed
    title = \(p) {
      new <- sub("Human", "Animal", p$bib$title[i], fixed = TRUE)
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    # a DOI written as a URL that was matched by a title search, before
    # add_bib_match() cleaned DOIs, to a work with another DOI
    doi = \(p) {
      p$bib$doi[i] <- "https://doi.org/10.1037/0003-066x.99.9.999"
      p$bib_match$score[m] <- 80; p
    },
    # a one-word journal name that a longer one starts with
    container = \(p) {
      p$bib_match$container[m] <- "Cognition and Emotion"
      p$bib$container[i] <- "Cognition"; p
    },
    # a journal whose name has the cited one's words with another between them
    container = \(p) {
      p$bib_match$container[m] <- "Journal of Experimental Social Psychology"
      p$bib$container[i] <- "Journal of Experimental Psychology"; p
    },
    # another journal that begins with the name of the record's predecessor
    # in Wikidata ("Philosophical Transactions of the Royal Society of London")
    container = \(p) {
      p$bib_match$container[m] <- "Philosophical Transactions of the Royal Society B: Biological Sciences"
      p$bib$container[i] <- "Philosophical Transactions of the Royal Society of London. Series A"; p
    },
    # a word missing from a name Wikidata gives the journal
    container = \(p) {
      p$bib_match$container[m] <- "Journal of the Royal Statistical Society Series B: Statistical Methodology"
      p$bib$container[i] <- "Journal of the Royal Society B: Methodological"; p
    },
    # a journal whose name contains the cited one, and the reverse
    container = \(p) {
      p$bib_match$container[m] <- "Current Directions in Psychological Science"
      p$bib$container[i] <- "Psychological Science"; p
    },
    container = \(p) {
      p$bib_match$container[m] <- "Psychological Science"
      p$bib$container[i] <- "Current Directions in Psychological Science"; p
    },
    container = \(p) { p$bib$container[i] <- "Journal of the American Psychologist"; p },
    # an abbreviated short form is not an acronym that may be left out
    container = \(p) {
      p$bib_match$container[m] <- "Psychological Science"
      p$bib$container[i] <- "Curr. Dir. Psychol. Sci."; p
    },
    # another conference's acronym
    container = \(p) {
      p$bib_match$container[m] <- "Proceedings of the AAAI Conference on Artificial Intelligence"
      p$bib$container[i] <- "IJCAI"; p
    },
    # the first author is not cited first
    author = \(p) { p$bib$authors[i] <- "Wood, Wendy; Eagly, Alice H"; p },
    author = \(p) { p$bib$authors[i] <- "Smith, John; Eagly, Alice H; Wood, Wendy"; p },
    # names without a comma ("Given Family") match on whole words only
    author = \(p) { p$bib$authors[i] <- "Alice H Eagly; John Blackwood"; p },
    author = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "Smith Jones"
      p$bib$authors[i] <- "Alice Brown Jones; Wendy Wood"; p
    }
  )
  for (k in seq_along(errors)) {
    field <- names(errors)[k]
    r <- run(errors[[k]])
    expect_true(r$incoherent, label = paste("error", k, field))
    if (field == "unresolved") {
      expect_equal(r$tier, "unresolved")
    } else {
      expect_true(r[[paste0(field, "_mismatch")]], label = paste("error", k, field))
    }
  }

  # cosmetic differences that should not be flagged
  fine <- list(
    doi_url = \(p) { p$bib$doi[i] <- "https://doi.org/10.1037/0003-066X.54.6.408"; p },
    doi_double_slash = \(p) { p$bib$doi[i] <- "10.1037//0003-066x.54.6.408"; p },
    year_online_first = \(p) { p$bib$year[i] <- 2000L; p },
    journal_abbreviated = \(p) { p$bib$container[i] <- "Am. Psychol."; p },
    # another name Wikidata gives the journal, and its predecessor's name
    # (data-raw/journal_successions.R)
    journal_other_name = \(p) {
      p$bib_match$container[m] <- "Philosophical Transactions of the Royal Society B: Biological Sciences"
      p$bib$container[i] <- "Philosophical Transactions of the Royal Society of London. Series B: Biological Sciences"; p
    },
    journal_predecessor = \(p) {
      p$bib_match$container[m] <- "Journal of the Royal Statistical Society Series B: Statistical Methodology"
      p$bib$container[i] <- "Journal of the Royal Statistical Society. Series B (Methodological)"; p
    },
    # the record has only the main title, and a line-break hyphen in the
    # reference text ("Dif- ferences") hides it there
    subtitle_not_in_record = \(p) {
      p$bib_match$title[m] <- "The Origins of Sex Differences in Human Behavior"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub("Differences", "Dif- ferences", p$text$text[j], fixed = TRUE)
      p
    },
    particle_spacing = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "Le Eagly"
      p$bib$authors[i] <- "LeEagly, Alice H; Wood, Wendy"; p
    },
    nonbreaking_space = \(p) {
      p$bib_match$authors[[m]]$family[2] <- "de\u00a0Wood"
      p$bib$authors[i] <- "Eagly, Alice H; De Wood, Wendy"; p
    },
    given_name_in_family = \(p) { p$bib_match$authors[[m]]$family[1] <- "Alice Eagly"; p },
    comma_below = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "\u021aurcanu"
      p$bib$authors[i] <- "Turcanu, Alice H; Wood, Wendy"; p
    },
    given_first = \(p) { p$bib$authors[i] <- "Alice H Eagly; Wendy Wood"; p },
    vietnamese = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "Nguy\u1ec5n"
      p$bib$authors[i] <- "Nguyen, Alice H; Wood, Wendy"; p
    },
    icelandic = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "\u00de\u00f3rsson"
      p$bib$authors[i] <- "Thorsson, Alice H; Wood, Wendy"; p
    },
    # "O'Connell" read from the PDF as "Connell"
    elided_particle = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "O\u2019Eagly"
      p$bib$authors[i] <- "Eagly, Alice H; Wood, Wendy"; p
    },
    hyphen_part = \(p) {
      p$bib_match$authors[[m]]$family[1] <- "Purdie-Eagly"
      p$bib$authors[i] <- "Eagly, Alice H; Wood, Wendy"; p
    },
    # the record's title in the reference text, followed by an APA description
    software_version = \(p) {
      j <- p$text$text_id == p$bib$text_id[i]
      p$bib_match$title[m] <- "The origins of sex differences in human behavior"
      p$text$text[j] <- sub(p$bib$title[i], "The origins of sex differences in human behavior (Version 1.0.0) [Computer code]", p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- "The origins of sex differences in human behavior (Version 1.0.0) [Computer code]. Zenodo"
      p
    },
    # spellings from VarCon's list, and a compound word ending in one
    british_title = \(p) {
      new <- sub("Behavior", "Behaviour", p$bib$title[i], fixed = TRUE)
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    compound_british_title = \(p) {
      p$bib_match$title[m] <- sub("human behavior", "human neurobehavioral analysis", p$bib_match$title[m], ignore.case = TRUE)
      new <- sub("Human Behavior", "Human Neurobehavioural Analysis", p$bib$title[i], fixed = TRUE)
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    british_spelling = \(p) {
      p$bib_match$container[m] <- "Nature Human Behaviour"
      p$bib$container[i] <- "Nat. Hum. Behav."; p
    },
    american_spelling = \(p) {
      p$bib_match$container[m] <- "Journal of Paediatric Behaviour and Organisation"
      p$bib$container[i] <- "Journal of Pediatric Behavior and Organization"; p
    },
    journal_subtitle = \(p) { p$bib_match$container[m] <- "American Psychologist: Official Journal"; p },
    # words of the journal lost in reading the PDF, which the reference text
    # has ("Perception, & Psychophysics" for "Attention, Perception, &
    # Psychophysics")
    journal_words_lost = \(p) {
      p$bib_match$container[m] <- "Journal of the American Psychologist"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub("American Psychologist", "Journal of the American Psychologist", p$text$text[j], fixed = TRUE)
      p
    },
    # a word split at a line break, and a longer form of the name
    journal_word_split = \(p) { p$bib$container[i] <- "Ameri can Psychologist"; p },
    journal_word_split_abbreviated = \(p) {
      p$bib_match$container[m] <- "Psychological Review"
      p$bib$container[i] <- "Psycho logical Rev."; p
    },
    # an acronym before the full name
    journal_acronym = \(p) {
      p$bib_match$container[m] <- "MMWR. Morbidity and Mortality Weekly Report"
      p$bib$container[i] <- "Morbidity and Mortality Weekly Report"; p
    },
    journal_proceedings = \(p) {
      p$bib_match$container[m] <- "Proceedings of the AAAI Conference on Artificial Intelligence"
      p$bib$container[i] <- "AAAI Conference on Artificial Intelligence"; p
    },
    journal_conference_acronym = \(p) {
      p$bib_match$container[m] <- "Proceedings of the AAAI Conference on Artificial Intelligence"
      p$bib$container[i] <- "AAAI"; p
    },
    journal_wires = \(p) {
      p$bib_match$container[m] <- "Wiley Interdisciplinary Reviews: Cognitive Science"
      p$bib$container[i] <- "WIREs Cognitive Science"; p
    },
    # the citation omits a subtitle that the record has
    record_subtitle = \(p) {
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(": Evolved Dispositions Versus Social Roles", "", p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- "The Origins of Sex Differences in Human Behavior"
      p
    },
    # a title in another language with its English translation in brackets
    translated_title = \(p) {
      new <- "Les origines des différences sexuelles [The origins of sex differences in human behavior: Evolved dispositions versus social roles]"
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub(p$bib$title[i], new, p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- new
      p
    },
    # a title cut short in reading the PDF, whose full title is in the
    # reference text, split at a line break
    title_cut_in_reading = \(p) {
      j <- p$text$text_id == p$bib$text_id[i]
      p$text$text[j] <- sub("Dispositions", "Dis- positions", p$text$text[j], fixed = TRUE)
      p$bib$title[i] <- sub(" Social Roles$", " Social", p$bib$title[i])
      p
    },
    # the record drops the particle the citation keeps
    particle_not_in_record = \(p) { p$bib$authors[i] <- "Eagly, Alice H; Van Wood, Wendy"; p },
    no_authors_read = \(p) { p$bib$authors[i] <- ""; p },
    # a line-break space in a DOI that was then matched by a title search
    doi_space_title_search = \(p) {
      p$bib$doi[i] <- "10.1037/0003-066x.54.6.4 08"; p$bib_match$score[m] <- 80; p
    },
    # a bib_match table without a score column
    no_score_column = \(p) { p$bib_match$score <- NULL; p },
    # an article number read as the journal
    article_number_as_journal = \(p) { p$bib$container[i] <- "Article e17018"; p },
    # a book chapter, whose registry container is a series or platform name
    chapter_container = \(p) {
      p$bib_match$bib_type[m] <- "incollection"
      p$bib_match$container[m] <- "Oxford Handbooks Online"; p
    }
  )
  for (k in names(fine)) {
    expect_false(run(fine[[k]])$incoherent, label = k)
  }

  # known misses: errors the module does not find, recorded so that a change
  # in them is deliberate
  misses <- list(
    extra_author = \(p) { p$bib$authors[i] <- "Eagly, Alice H; Smith, John; Wood, Wendy"; p },
    given_name = \(p) { p$bib$authors[i] <- "Eagly, John; Wood, Wendy"; p }
  )
  for (k in names(misses)) {
    expect_false(run(misses[[k]])$incoherent, label = k)
  }

  # a cited DOI that the registry lists as an alias of the record's DOI is a
  # note, not an incoherence
  # (in a paper that kept the score of the record a title search found)
  kept <- \(p) { p$bib_match$score[p$bib_match$bib_id == 3] <- 0.9; p }
  r <- run(\(p) { p$bib_match$doi[m] <- "10.1037/alias-of-the-cited"; kept(p) })
  expect_true(r$doi_alias)
  expect_false(r$incoherent)
  # a paper that lost its scores (a record without a score for a reference
  # that cites no DOI): the record may come from a title search, so a flag
  r <- run(\(p) { p$bib_match$doi[m] <- "10.1037/alias-of-the-cited"; p })
  expect_false(r$doi_alias)
  expect_true(r$doi_mismatch)
  # also after a new lookup that kept this record
  r <- run(\(p) {
    p$bib_match$doi[m] <- "10.1037/alias-of-the-cited"
    add_bib_match(p, replace = FALSE)
  })
  expect_false(r$doi_alias)
  expect_true(r$doi_mismatch)
})

test_that("ref_accuracy counts references without a DOI and suggests a DOI for confident matches (#528)", {
  # a reference with no printed DOI that CrossRef matched by title search was
  # counted neither as checked nor as without a DOI, and no DOI was suggested
  # bib 3 printed no DOI; CrossRef found one. The demo cites only its first
  # author, which would be flagged
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))
  demo3 <- \() {
    p <- demopaper0()
    p$bib$authors[p$bib$bib_id == 3] <- "Lakens, Daniël; Scheel, Anne M; Isager, Peder M"
    p
  }
  p <- demo3()
  k <- match(3, p$bib_match$bib_id)
  p$bib_match$score[k] <- 85
  mo <- module_run(p, "ref_accuracy")
  tbl <- mo$table
  expect_equal(tbl$tier[tbl$bib_id == 3], "crossref")
  expect_true(tbl$no_doi[tbl$bib_id == 3])
  expect_true(tbl$doi_suggested[tbl$bib_id == 3])
  expect_equal(mo$summary_table$no_doi, sum(tbl$tier %in% c("crossref", "none")))
  expect_equal(mo$summary_table$doi_suggested, 1)
  expect_equal(mo$summary_table$refs_checked + mo$summary_table$no_doi, nrow(tbl))
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, paste0("https://doi.org/", p$bib_match$doi[k]), fixed = TRUE)

  # a low-scoring match with the cited title and details is suggested too;
  # one with a similar title is counted but not suggested
  p$bib_match$score[k] <- 40
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$summary_table$doi_suggested, 1)
  p$bib_match$title[k] <- "Equivalence Testing in Psychological Research Settings"
  mo <- module_run(p, "ref_accuracy")
  expect_true(mo$table$no_doi[mo$table$bib_id == 3])
  expect_equal(mo$summary_table$doi_suggested, 0)

  # with no reference that supplied a DOI, in its DOI field or its text, the
  # light is green when a reference without one was compared
  p$bib$doi <- ""
  p$text$text <- gsub("(https?://doi\\.org/|doi:)\\S+", "", p$text$text)
  expect_equal(module_run(p, "ref_accuracy")$traffic_light, "green")

  # a match with another title is another work: no DOI is suggested. A title
  # that continues the cited title after a delimiter (a subtitle) is the same
  # title; one that continues without a delimiter is another title.
  p <- demo3()
  p$bib_match$score[k] <- 85
  p$bib_match$title[k] <- "A different paper by the same authors"
  mo <- module_run(p, "ref_accuracy")
  expect_false(mo$table$doi_suggested[mo$table$bib_id == 3])
  p$bib_match$title[k] <- "Equivalence testing for psychological research in practice"
  mo <- module_run(p, "ref_accuracy")
  expect_false(mo$table$doi_suggested[mo$table$bib_id == 3])
  expect_true(mo$table$title_mismatch[mo$table$bib_id == 3])
  p$bib_match$title[k] <- "Equivalence testing for psychological research: A tutorial"
  mo <- module_run(p, "ref_accuracy")
  expect_true(mo$table$doi_suggested[mo$table$bib_id == 3])
  # the suggestion shows the record it points to
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "Equivalence testing for psychological research: A tutorial (2018)", fixed = TRUE)
})

test_that("ref_accuracy reads DOIs from the reference text and lists entries it could not read", {
  run <- function(p, id = 3) {
    tbl <- module_run(p, "ref_accuracy")$table
    as.list(tbl[tbl$bib_id == id, ])
  }
  set_text <- function(p, id, text) {
    p$text$text[p$text$text_id == p$bib$text_id[p$bib$bib_id == id]] <- text
    p
  }
  base <- demopaper0()
  i <- match(3, base$bib$bib_id)
  k <- match(3, base$bib_match$bib_id)
  base$bib_match$score[k] <- 85
  ref <- "Lakens, D., Scheel, A. M., & Isager, P. M. (2018). Equivalence testing for psychological research: A tutorial. Advances in Methods and Practices in Psychological Science, 1(2), 259-269."
  base$bib$container[i] <- "Advances in Methods and Practices in Psychological Science"
  base$bib$authors[i] <- "Lakens, Daniel; Scheel, Anne M; Isager, Peder M"

  # a DOI printed as a URL with "%2F" that the PDF reader did not take as the
  # DOI is the cited DOI, and the reference is checked
  p <- set_text(base, 3, paste(ref, "https://doi.org/10.1177%2F2515245918770963"))
  r <- run(p)
  expect_equal(r$tier, "provided")
  expect_false(r$incoherent)

  # a malformed printed DOI that is the DOI found by the title search, without
  # its prefix or punctuation, is a DOI mismatch
  for (bad in c("https://doi.org/2515245918770963", "https://doi.org/101177/2515245918770963")) {
    r <- run(set_text(base, 3, paste(ref, bad)))
    expect_true(r$doi_mismatch, label = bad)
    expect_true(r$incoherent, label = bad)
  }

  # another printed DOI was not looked up: a reading problem, not a flag
  mo <- module_run(set_text(base, 3, paste(ref, "https://doi.org/10.1177/0000000000000001")), "ref_accuracy")
  r <- as.list(mo$table[mo$table$bib_id == 3, ])
  expect_equal(r$tier, "unreadable")
  expect_false(r$incoherent)
  expect_equal(mo$summary_table$unreadable, 1)
  expect_match(paste(unlist(mo$report), collapse = "\n"), "Entries that could not be read reliably")

  # two references read as one entry are listed, not compared, and do not
  # change the traffic light
  p <- demopaper0()
  j <- match(1, p$bib$bib_id)
  p$bib$container[j] <- "Nature Reviews Neuroscience"
  p <- set_text(p, 1, "Eagly, A. H., & Wood, W. (1999). The origins of sex differences in human behavior: Evolved dispositions versus social roles. American Psychologist, 54(6), 408-423. https://doi.org/10.1037/ 0003-066x.54.6.408 Bar, M. (2004). Visual objects in context. Nature Reviews Neuroscience, 5(8), 617-629.")
  r <- run(p, 1)
  expect_equal(r$tier, "unreadable")
  expect_false(r$incoherent)
  expect_false(r$container_mismatch)

  # only a DOI was read: when the entry before has no DOI and its title search
  # found this DOI, the DOI is given to it
  p <- base
  frag <- p$bib[i, ]
  frag$bib_id <- 99L
  frag$text_id <- max(p$text$text_id) + 1L
  frag[c("title", "authors", "container")] <- ""
  frag$year <- NA
  frag$doi <- base$bib_match$doi[k]
  p$bib <- rbind(p$bib[1:i, ], frag, p$bib[-(1:i), ])
  tx <- p$text[p$text$text_id == p$bib$text_id[i], ]
  tx$text_id <- frag$text_id
  tx$text <- paste0("https://doi.org/", frag$doi)
  p$text <- rbind(p$text, tx)
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$table$tier[mo$table$bib_id == 3], "provided")
  expect_equal(mo$table$tier[mo$table$bib_id == 99], "fragment")
  expect_equal(mo$summary_table$unreadable, 0)
  # without such an entry before it, it is a reading problem
  p$bib$doi[i] <- "10.1177/0956797614520714"
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$table$tier[mo$table$bib_id == 99], "unreadable")
})

test_that("ref_accuracy names the missing author, and ref_summary reports the same references", {
  p <- demopaper0()
  i <- match(1, p$bib$bib_id)
  p$bib$authors[i] <- "Eagley, Alice H; Wood, Wendy"
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$table$author_note[mo$table$bib_id == 1], "Eagly is cited as Eagley")
  # shown letter by letter: the "e" only in the printed name struck through
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "Eagl<del", fixed = TRUE)
  p$bib$authors[i] <- "Wood, Wendy; Eagly, Alice H"
  report <- paste(unlist(module_run(p, "ref_accuracy")$report), collapse = "\n")
  expect_match(report, "the record's first author, Eagly, is not cited first", fixed = TRUE)

  # at min_mismatches = 2 a lone author mismatch is not flagged, and its
  # mismatch column is FALSE, so that ref_summary does not report it
  expect_warning(mo <- module_run(p, "ref_accuracy", min_mismatches = 2), "deprecated")
  r <- mo$table[mo$table$bib_id == 1, ]
  expect_false(r$incoherent)
  expect_false(r$author_mismatch)
})

test_that("ref_pubpeer counts a DOI cited three times once, and runs without url fields (U118)", {
  # 3 citations x 3 lookups gave 9 rows ("You cited 9 references", 18
  # comments); without a url the module stopped
  p <- test_paper("x")
  local_mocked_bindings(
    ref_table = function(paper) data.frame(paper_id = paper$paper_id, bib_id = 1:3,
                                           doi = "10.1/x", text = c("A", "A2", "A3")),
    pubpeer_comments = function(doi) data.frame(doi = doi, total_comments = 2, users = "someone"))
  mo <- module_run(p, "ref_pubpeer")
  expect_match(mo$summary_text, "You cited 1 reference", fixed = TRUE)
  expect_equal(mo$summary_table$pubpeer_comments, 2)
})

test_that("ref_retraction compares DOIs without case (U157)", {
  # a lower-case citation of a RetractionWatch DOI with capitals was missed
  p <- test_paper("x")
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = paper$paper_id, bib_id = 1, doi = "10.1016/s0140-6736(97)11096-0",
               text = "Wakefield"))
  mo <- module_run(p, "ref_retraction")
  expect_equal(mo$table$doi, "10.1016/s0140-6736(97)11096-0")
  expect_match(mo$table$retractionwatch, "Retraction", fixed = TRUE)
})

test_that("ref_miscitation matches DOIs without case, and a missing DOI matches nothing (U117, U157)", {
  paper <- demopaper()
  test_doi <- "10.1037/0003-066x.54.6.408"
  db <- data.frame(doi = c(toupper(test_doi), NA), reftext = c("Ref", "None"),
                   warning = c("Warn", "No DOI"))
  mo <- module_run(paper, "ref_miscitation", db = db)
  expect_equal(unique(mo$table$doi), test_doi)
  expect_false("No DOI" %in% mo$table$warning)
})

test_that("ref_replication drops a citation of the original only when the same paper cites the replication (U116)", {
  # paper B citing a replication hid paper A's citation of the original
  fl <- FLoRA()
  row <- fl[!is.na(fl$doi_r) & nzchar(fl$doi_r) & !is.na(fl$doi_o) & nzchar(fl$doi_o), ][1, ]
  pa <- test_paper("x"); pa$paper_id <- "A"
  pb <- test_paper("y"); pb$paper_id <- "B"
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = c("A", "B"), bib_id = 1L, doi = c(row$doi_o, row$doi_r),
               text = c("original", "replication")))
  mo <- module_run(paperlist(pa, pb), "ref_replication")
  # the replication paper B cites is still listed for paper A
  expect_true(tolower(row$doi_r) %in% tolower(mo$table$replication_doi[mo$table$paper_id == "A"]))
})

test_that("ref_replication does not suggest the citing paper itself (#695)", {
  # a replication report cites its original, and was told to cite itself
  fl <- FLoRA()
  row <- fl[!is.na(fl$doi_r) & nzchar(fl$doi_r) & !is.na(fl$doi_o) & nzchar(fl$doi_o), ][1, ]
  n_rep <- sum(tolower(fl$doi_o) == tolower(row$doi_o))
  pa <- test_paper("x"); pa$paper_id <- "A"
  pa$info$doi <- paste0("https://doi.org/", toupper(row$doi_r))
  pb <- test_paper("y"); pb$paper_id <- "B"
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = c("A", "B"), bib_id = 1L, doi = row$doi_o, text = "original"))
  mo <- module_run(paperlist(pa, pb), "ref_replication")
  expect_false(tolower(row$doi_r) %in% tolower(mo$table$replication_doi[mo$table$paper_id == "A"]))
  expect_equal(sum(mo$table$paper_id == "A"), n_rep - 1)
  # another paper citing the same original is still told about it
  expect_true(tolower(row$doi_r) %in% tolower(mo$table$replication_doi[mo$table$paper_id == "B"]))
})

test_that("ref_replication keeps the individual report's URL in a project paper's reference", {
  # "Individual report available at <url>" lost its URL, which was taken for a
  # repeat of the link to the project paper's DOI
  fl <- FLoRA()
  row <- fl[grepl("available at https?://[^[:space:]]+$", fl$apa_ref_r), ][1, ]
  report_url <- sub(".*available at (https?://[^[:space:]]+)$", "\\1", row$apa_ref_r)
  p <- test_paper("x")
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = p$paper_id, bib_id = 1L, doi = row$doi_o, text = "original"))
  mo <- module_run(p, "ref_replication")
  refs <- mo$table$replication_ref[mo$table$replication_doi %in% row$doi_r]
  expect_true(any(endsWith(refs, report_url)))
  report <- paste(unlist(mo$report), collapse = " ")
  expect_match(report, paste0("href='", report_url, "'"), fixed = TRUE)
})

test_that("ref_replication counts a replication as cited by any DOI FLoRA gives for it", {
  # an Open Science Collaboration row: doi_r is the project paper, and the
  # study's own report a DOI among its other identifiers
  fl <- FLoRA()
  rpp <- fl[fl$doi_r %in% "10.1126/science.aac4716" & grepl("^10\\.17605/[^,]+$", fl$alt_identifier_r), ]
  orig <- names(which(table(rpp$doi_o) >= 2))[1]
  rows <- rpp[rpp$doi_o == orig, ]
  p <- test_paper("x")
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = p$paper_id, bib_id = 1:2, doi = c(orig, tolower(rows$alt_identifier_r[1])),
               text = c("original", "report")))
  mo <- module_run(p, "ref_replication")
  # the cited study report is left out; the other study of the same original stays
  expect_false(rows$alt_identifier_r[1] %in% mo$table$replication_alt)
  expect_true(rows$alt_identifier_r[2] %in% mo$table$replication_alt)

  # the citing paper is a preprint listed in alt_identifier_r
  row <- fl[grepl("^10\\.31234/", fl$alt_identifier_r) & !grepl(",", fl$alt_identifier_r) &
              !is.na(fl$doi_r), ][1, ]
  p$info$doi <- paste0("https://doi.org/", row$alt_identifier_r)
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = p$paper_id, bib_id = 1L, doi = row$doi_o, text = "original"))
  mo <- module_run(p, "ref_replication")
  expect_false(row$doi_r %in% mo$table$replication_doi)
})

test_that("ref_replication matches identifiers and titles as FLoRA writes them (#716)", {
  sici <- "10.1002/(sici)1099-0771(199806)11:2<107::aid-bdm292>3.0.co;2-y"
  fake <- dplyr::tibble(
    doi_o = c("10.1/orig", "10.1/orig", "10.1/orig", sici, "10.1/twin", "10.1/twin", "10.1/asch"),
    apa_ref_o = "Original",
    doi_r = c("10.2/rep1", "10.2/rep2", "10.2/rep4", "10.2/rep3",
              "10.2/twin1", "10.2/twin2", "10.2/nauts"),
    apa_ref_r = c("Rep 1", "Jones, A., & Lee, B. (2021). A replication of the original effect in a new sample. J.",
                  "Rep 4", "Rep 3",
                  "Brown, A. (2020). Reproduction of a twin study in management science. M.",
                  "Kim, B. (2021). Reproduction of a twin study in management science. M.",
                  "Nauts, S. (2014). Forming Impressions of Personality. Social Psychology."),
    url_r = NA_character_,
    title_r = c("Rep one", "A replication of the original effect in a new sample", "Rep four",
                "Rep three", rep("Reproduction of a twin study in management science", 2),
                "Forming Impressions of Personality"),
    alt_identifier_r = c("10.3/pre1, 10.3/pre2", NA, NA, NA, NA, NA, NA),
    outcome = "failed", outcome_quote = NA_character_, type = "replication"
  )
  p <- test_paper("x")
  local_mocked_bindings(FLoRA = function() fake)
  refs <- \(doi, text) data.frame(paper_id = p$paper_id, bib_id = seq_along(doi), doi = doi, text = text)
  local_mocked_bindings(ref_table = function(paper) refs(
    c("10.1/orig", "10.3/PRE2", NA, sici,
      "https://doi.org/10.1002/(sici)1099-0771(199806)11:2%3C107::aid-bdm292%3E3.0.co;2-y"),
    c("original", "preprint",
      "Jones, A. & Lee, B. (2021). A Replication of the Original Effect in a New Sample. Journal of Tests, 1.",
      "Hsee", "Hsee again")))
  mo <- module_run(p, "ref_replication")
  # rep1 is cited as its second alternative identifier; rep2 by its title and
  # first author without a DOI
  expect_setequal(mo$table$replication_doi, c("10.2/rep4", "10.2/rep3"))
  # an original cited twice, once percent-encoded, is one original with one
  # replication
  expect_equal(sum(mo$table$replication_doi == "10.2/rep3"), 2)
  expect_match(mo$summary_text, "We found 2 replications for 2 originals")
  expect_equal(mo$summary_table$replications, 2)

  # two reproductions with one title: the cited one is found by its first
  # author, and a third author's work with that title hides neither
  local_mocked_bindings(ref_table = function(paper) refs(
    c("10.1/twin", NA, NA),
    c("original", "Brown, A. (2020). Reproduction of a twin study in management science. M.",
      "Lee, C. (2019). Reproduction of a twin study in management science. Working paper.")))
  mo <- module_run(p, "ref_replication")
  expect_equal(mo$table$replication_doi, "10.2/twin2")

  # another version of the replication (a preprint with its own DOI) counts
  local_mocked_bindings(ref_table = function(paper) refs(
    c("10.1/orig", "10.31234/osf.io/abcde"),
    c("original", "Jones, A. (2020). A replication of the original effect in a new sample. PsyArXiv.")))
  mo <- module_run(p, "ref_replication")
  expect_false("10.2/rep2" %in% mo$table$replication_doi)

  # the paper is the replication, with a DOI FLoRA does not list
  p$info$title <- "A Replication of the Original Effect in a New Sample"
  p$info$doi <- "10.5/published"
  local_mocked_bindings(ref_table = function(paper) refs("10.1/orig", "original"))
  mo <- module_run(p, "ref_replication")
  expect_false("10.2/rep2" %in% mo$table$replication_doi)

  # a replication titled like its original is not cited by citing the original
  local_mocked_bindings(ref_table = function(paper) refs(
    "10.1/asch", "Asch, S. E. (1946). Forming impressions of personality. JASP, 41, 258."))
  mo <- module_run(p, "ref_replication")
  expect_equal(mo$table$replication_doi, "10.2/nauts")
})

test_that("reference modules run on a paper whose reference list could not be read", {
  # bib has no rows and only bib_id; ref_table() stopped at its join
  p <- test_paper("x")
  p$bib <- data.frame(bib_id = integer(0))
  rt <- ref_table(p)
  expect_equal(nrow(rt), 0)
  expect_equal(names(rt), c("paper_id", "bib_id", "doi", "text"))
  mo <- module_run(p, "ref_replication")
  expect_equal(mo$traffic_light, "na")

  # citations, and a reference list without any column
  p <- demopaper()
  p$bib <- data.frame()
  expect_no_warning(mo <- module_run(p, "ref_consistency"))
  expect_equal(mo$traffic_light, "na")
})

test_that("a reference without text is checked by its DOI", {
  # a bibr export has no text_id for a reference it could not match to the
  # text. Such a reference was dropped, and with it a retracted one
  p <- demopaper()
  p$bib$text_id[3] <- NA
  details <- paste("Gino, Francesca; Wiltermuth, Scott S (2014). Evil Genius? How Dishonesty Can",
                   "Lead to Greater Creativity. Psychological Science. https://doi.org/10.1177/0956797614520714")
  report <- \(mo) paste(unlist(mo$report), collapse = "\n")

  mo <- module_run(p, "ref_retraction")
  expect_equal(mo$table$bib_id, 3)
  expect_equal(mo$table$text, NA_character_)
  expect_equal(mo$table$retractionwatch, "Retraction")
  # the report says which reference it is, and that all five were checked
  expect_match(report(mo), details, fixed = TRUE)
  expect_match(report(mo), "We checked 5 references with DOIs.", fixed = TRUE)

  asked <- NULL
  local_mocked_bindings(pubpeer_comments = \(doi) {
    asked <<- doi
    data.frame(doi = doi, total_comments = ifelse(doi == "10.1177/0956797614520714", 1L, 0L),
               url = "https://pubpeer.com/x", users = "Someone")
  })
  mo <- module_run(p, "ref_pubpeer")
  expect_equal(asked, ref_table(p)$doi)
  expect_equal(mo$table$bib_id, 3)
  expect_match(report(mo), details, fixed = TRUE)

  # an original that FLoRA has a replication of
  q <- demopaper()
  q$bib$text_id[2] <- NA
  mo <- module_run(q, "ref_replication")
  expect_equal(mo$table$bib_id, 2)
  expect_match(report(mo), "Eagly, Alice H; Wood, Wendy (1999). The Origins of Sex Differences", fixed = TRUE)

  # a replication that is in the reference list without text and without a DOI
  # is cited: it is found by its title and first author in the list
  cited <- q$bib[1, ]
  cited$bib_id <- 6
  cited$text_id <- NA
  cited$doi <- NA
  cited$title <- mo$table$replication_title
  cited$authors <- "Zhang, Lingshan; Lee, Anthony J"
  q$bib <- rbind(q$bib, cited)
  expect_equal(nrow(module_run(q, "ref_replication")$table), 0)

  mo <- module_run(p, "ref_summary")
  expect_equal(mo$table$bib_id, 1:5)
  expect_match(report(mo), details, fixed = TRUE)

  # a list of papers
  a <- p; a$paper_id <- "a"
  b <- demopaper(); b$paper_id <- "b"
  mo <- module_run(paperlist(a, b), "ref_retraction")
  expect_equal(mo$table$paper_id, c("a", "b"))
  expect_equal(is.na(mo$table$text), c(TRUE, FALSE))
  expect_match(report(mo), details, fixed = TRUE)
})

test_that("every reference of bibr's example export is read, and no citation of one is missing", {
  # An invented paper written by bibr, and the values to read from it: copies of
  # valid/reader_contract.json and expected/reader_contract.json in bibr's
  # tests/fixtures/schema_conformance (scienceverse/bibr#363).
  # References 2 and 3 are not linked to the text; 1 and 2 are cited
  p <- read(test_path("fixtures", "bibr12", "reader_contract.json"))
  expected <- jsonlite::read_json(
    test_path("fixtures", "bibr12", "reader_contract_expected.json"), simplifyVector = TRUE)

  refs <- ref_table(p)
  expect_equal(refs$bib_id, expected$references$bib_id)
  expect_equal(refs$doi, expected$references$doi)
  expect_equal(!is.na(refs$text), expected$references$has_text_row)
  # the DOI of reference 2 is checked
  expect_match(module_run(p, "ref_retraction")$report,
               "We checked 2 of 3 references; 1 had no DOI.", fixed = TRUE)

  mo <- module_run(p, "ref_consistency")
  expect_equal(mo$summary_table$n_missing, expected$citations_without_reference)
  expect_equal(mo$table$bib_id, setdiff(expected$references$bib_id, expected$cited_bib_ids))
  # the report shows what the reference list has of the one that is not cited
  expect_match(paste(mo$report, collapse = "\n"), "Marmotte, E. (1998).", fixed = TRUE)

  # ref_accuracy prints the details it has, and no "NA" for the others
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  mo <- module_run(p, "ref_accuracy")
  expect_match(paste(unlist(mo$report), collapse = "\n"), "<td>Marmotte, E. (1998).</td>", fixed = TRUE)
})

test_that(".ref_shown gives what the bib table has of a reference without text", {
  p <- test_paper("x")
  p$bib <- data.frame(
    bib_id = 1:6, text_id = NA_integer_,
    doi = c("10.1/a", "https://doi.org/10.1/b", NA, NA, "10.1/e", NA),
    authors = c("Smith, J.", "Smith, J.", "The Archive", NA, "", NA),
    year = c(2016L, NA, 2015L, 2014L, NA, NA),
    title = c("A title?", "Another title.", NA, NA, NA, NA),
    container = c("Journal", NA, NA, "Book", NA, NA))
  refs <- ref_table(p)
  # nothing in brackets or between full stops for what is not known, never "NA"
  shown <- c("Smith, J. (2016). A title? Journal. https://doi.org/10.1/a",
             "Smith, J. Another title. https://doi.org/10.1/b",
             "The Archive (2015).", "(2014). Book.", "https://doi.org/10.1/e", NA)
  expect_equal(.ref_shown(refs$text, refs, p), shown)

  # only a reference without text is changed, in any order of the rows
  expect_equal(.ref_shown(c("As printed", "", NA), refs[c(2, 3, 1), ], p),
               c("As printed", shown[3], shown[1]))
  # a bib table without these columns, and a bib_id that is not in it
  p$bib <- p$bib[, c("bib_id", "text_id", "doi")]
  expect_equal(.ref_shown(refs$text, refs, p)[1:3], c("https://doi.org/10.1/a", "https://doi.org/10.1/b", NA))
  expect_equal(.ref_shown(NA_character_, data.frame(paper_id = p$paper_id, bib_id = 99L), p), NA_character_)
})

test_that("ref_summary labels unmatched references and keeps one row per reference (U119)", {
  # no_match with every *_mismatch FALSE gave NA; two replications repeated
  # the reference
  p <- demopaper()
  pid <- p$paper_id; b <- unique(ref_table(p)$bib_id)
  acc <- data.frame(paper_id = pid, bib_id = b[1:3], no_match = c(TRUE, FALSE, TRUE),
                    title_mismatch = c(FALSE, TRUE, FALSE), doi_mismatch = FALSE,
                    tier = c("none", "provided", "unresolved"))
  rep_tbl <- data.frame(paper_id = pid, bib_id = b[3], replication_type = c("direct", "conceptual"))
  fake <- structure(list(module = "ref_replication", table = rep_tbl, paper = p,
                         summary_table = data.frame(paper_id = pid),
                         prev_outputs = list(ref_accuracy = list(table = acc))),
                    class = "metacheck_module_output")
  mo <- module_run(fake, "ref_summary")
  expect_equal(nrow(mo$table), length(b))
  expect_equal(mo$table$accuracy_mismatch[mo$table$bib_id == b[1]], "no match")
  # a cited DOI that does not exist is not "no match"
  expect_equal(mo$table$accuracy_mismatch[mo$table$bib_id == b[3]], "DOI not found")
})

test_that("ref_accuracy reads bibr 12.x author lists and article types", {
  # bibr 12.x keeps the author list as printed ("Adam, H., Shirako, A., &
  # Maddux, W. W") and calls a journal article "journal_article"
  p <- read(test_path("fixtures", "bibr12", "preprint.json"))
  # no searches for the references without a DOI
  local_mocked_bindings(
    crossref_query = \(ref, ...) data.frame(ref = unlist(ref), DOI = NA_character_, error = "offline"),
    datacite_query = \(title, ...) data.frame(query = seq_along(title), doi = NA_character_,
      title = NA_character_, year = NA_integer_, authors = NA_character_, error = TRUE),
    semanticscholar_query = \(title) data.frame(query = seq_along(title), doi = NA_character_,
      url = NA_character_, title = NA_character_, year = NA_integer_,
      authors = NA_character_, venue = NA_character_, type = NA_character_, error = TRUE))
  mo <- module_run(p, "ref_accuracy")
  tbl <- mo$table[mo$table$tier == "provided", ]
  expect_true(any(tbl$bib_type.match == "journal_article"))
  expect_lt(sum(tbl$author_mismatch), 3)

  k <- which(p$bib$bib_id == tbl$bib_id[!tbl$incoherent][1])
  q <- p
  q$bib$container[k] <- "A Completely Different Journal Name"
  r <- module_run(q, "ref_accuracy")$table
  expect_true(r$container_mismatch[r$bib_id == p$bib$bib_id[k]])
  q <- p
  q$bib$authors[k] <- "Nobody, A., & Else, B"
  r <- module_run(q, "ref_accuracy")$table
  expect_true(r$author_mismatch[r$bib_id == p$bib$bib_id[k]])

  # record surnames are whole words of the printed list, the first one first,
  # and a compound surname may be cited by its last part
  fam <- tbl$authors.match[!tbl$incoherent][[1]]$family
  m <- match(p$bib$bib_id[k], p$bib_match$bib_id)
  check <- function(authors, family = fam) {
    q <- p
    q$bib$authors[k] <- authors
    q$bib_match$authors[[m]]$family <- family
    r <- module_run(q, "ref_accuracy")$table
    r$incoherent[r$bib_id == p$bib$bib_id[k]]
  }
  printed <- \(f) paste0(f, ", A.", collapse = ", ")
  expect_false(check(printed(fam)))
  expect_true(check(printed(paste0("Mc", fam))))
  expect_true(check(printed(rev(fam))))
  expect_false(check(printed(c("Vaughns", fam[-1])), c("Purdie-Vaughns", fam[-1])))
  expect_false(check(printed(c("Le Doux", fam[-1])), c("LeDoux", fam[-1])))
})

test_that("ref_accuracy compares a reference without a DOI only with a record it would suggest", {
  mock_no_search()
  # an uncertain title-search match is not compared, so ref_summary shows no
  # mismatch for it
  # no CrossRef dates for the record, unless a test gives them
  dates <- data.frame()
  local_mocked_bindings(crossref_doi = \(doi, ...) if (nrow(dates)) dates else data.frame(DOI = doi),
                        doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))
  p <- demopaper0()
  k <- match(3, p$bib_match$bib_id)
  p$bib_match$year[k] <- 1900L
  p$bib_match$score[k] <- 40
  q <- p
  q$bib_match$title[k] <- "Equivalence Testing in Psychological Research Settings"
  tbl <- module_run(q, "ref_accuracy")$table
  expect_equal(tbl$tier[tbl$bib_id == 3], "crossref")
  expect_false(tbl$year_mismatch[tbl$bib_id == 3])
  expect_false(tbl$incoherent[tbl$bib_id == 3])
  # whatever its score, a match with the cited title is compared
  tbl <- module_run(p, "ref_accuracy")$table
  expect_true(tbl$year_mismatch[tbl$bib_id == 3])

  # a confident match with the same title but other authors, journal or year
  # is flagged, with the record, and its DOI is not suggested
  p$bib_match$score[k] <- 85
  mo <- module_run(p, "ref_accuracy")
  tbl <- mo$table
  expect_true(tbl$incoherent[tbl$bib_id == 3])
  expect_true(tbl$year_mismatch[tbl$bib_id == 3])
  expect_false(tbl$doi_suggested[tbl$bib_id == 3])
  expect_true(tbl$no_doi[tbl$bib_id == 3])
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "differs from its record (possible citation error)", fixed = TRUE)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_match(report, "No DOI cited. The work found by its title in Crossref differs", fixed = TRUE)
  # a title that differs in one word from the record it was matched to
  q <- p
  q$bib_match$year[k] <- q$bib$year[q$bib$bib_id == 3]
  q$bib$title[q$bib$bib_id == 3] <- "Equivalence Testing for Psychiatric Research"
  r <- module_run(q, "ref_accuracy")$table
  expect_true(r$incoherent[r$bib_id == 3])
  expect_true(r$title_mismatch[r$bib_id == 3])
  expect_match(report, paste0("https://doi.org/", p$bib_match$doi[k]), fixed = TRUE)
  p$bib_match$year[k] <- tbl$year.orig[tbl$bib_id == 3]
  p$bib_match$authors[[k]] <- data.frame(given = "Ann", family = "Other")
  tbl <- module_run(p, "ref_accuracy")$table
  expect_true(tbl$author_mismatch[tbl$bib_id == 3])
  expect_false(tbl$doi_suggested[tbl$bib_id == 3])
  # differing authors alone need min_mismatches = 1, as the title is not
  # compared; the demo cites only the first of the record's three authors
  p <- demopaper0()
  p$bib_match$score[k] <- 85
  tbl <- module_run(p, "ref_accuracy")$table
  expect_equal(tbl$author_note[tbl$bib_id == 3], "Scheel is in the record but not in the reference; Isager is in the record but not in the reference")
  expect_warning(tbl <- module_run(p, "ref_accuracy", min_mismatches = 2)$table, "deprecated")
  expect_false(tbl$incoherent[tbl$bib_id == 3])
  expect_true(tbl$doi_suggested[tbl$bib_id == 3])

  # a match without a DOI is not suggested, nor counted as suggested
  p$bib_match$score[k] <- 90
  p$bib_match$doi[k] <- NA_character_
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$summary_table$doi_suggested, 0)

  # in a paper list, a paper that was not looked up has no DOIs that "could
  # not be found"
  a <- demopaper0()
  b <- demopaper0()
  b$paper_id <- "nolookup"
  b$bib_match <- b$bib_match[0, ]
  mo <- module_run(paperlist(a, b), "ref_accuracy")
  st <- mo$summary_table[mo$summary_table$paper_id == "nolookup", ]
  expect_equal(st$refs_checked, 0)
  expect_equal(st$incoherent, 0)
  expect_true(all(mo$table$tier[mo$table$paper_id == "nolookup"] %in%
                    c("not_checked", "none")))
  expect_match(mo$summary_text, "not looked up at Crossref")

  # a reference whose title was not read is not compared with, and gets no
  # DOI from, a confident match with another title
  p <- demopaper0()
  i <- p$bib$bib_id == 3
  p$bib$title[i] <- ""
  p$bib_match$score[k] <- 85
  p$bib_match$title[k] <- "Completely Unrelated Paper Title"
  tbl <- module_run(p, "ref_accuracy")$table
  expect_false(tbl$incoherent[tbl$bib_id == 3])
  expect_false(tbl$doi_suggested[tbl$bib_id == 3])

  # below suggest_score, an article with almost the same title is compared
  p <- demopaper0()
  p$bib_match$title[k] <- p$bib$title[i]
  p$bib_match$score[k] <- 60
  p$bib_match$year[k] <- 2010L
  tbl <- module_run(p, "ref_accuracy")$table
  expect_true(tbl$year_mismatch[tbl$bib_id == 3])
  # a book with the same title in another year is another edition: not
  # flagged, and its DOI not suggested (its authors are compared)
  p$bib_match$authors[[k]] <- data.frame(given = "Daniël", family = "Lakens")
  p$bib$bib_type[i] <- "book"
  p$bib_match$bib_type[k] <- "book"
  p$bib_match$score[k] <- 100
  tbl <- module_run(p, "ref_accuracy")$table
  expect_false(tbl$incoherent[tbl$bib_id == 3])
  expect_false(tbl$doi_suggested[tbl$bib_id == 3])

  # a cited preprint is not compared on its year or journal with a published
  # version, which is noted instead of suggested
  p <- demopaper0()
  p$bib_match$score[k] <- 85
  p$bib_match$year[k] <- 2010L
  p$bib_match$authors[[k]] <- data.frame(given = "Daniël", family = "Lakens")
  p$bib$container[i] <- "PsyArXiv"
  mo <- module_run(p, "ref_accuracy")
  r <- mo$table[mo$table$bib_id == 3, ]
  expect_false(r$incoherent)
  expect_false(r$doi_suggested)
  expect_equal(r$published_doi, p$bib_match$doi[k])
  expect_match(paste(unlist(mo$report), collapse = "\n"), "Cites a preprint", fixed = TRUE)

  # a cited journal article whose same-title match is a preprint is searched
  # by title, and flagged when the search finds only the preprint
  hits <- \(types) {
    x <- data.frame(ref = p$bib$title[i], DOI = paste0("10.31234/", seq_along(types)),
                    title = p$bib$title[i], score = 90, year = p$bib$year[i],
                    type = types, `container-title` = NA_character_, check.names = FALSE)
    x$author <- rep(list(data.frame(given = "Daniël", family = "Lakens")), length(types))
    x
  }
  found <- "posted-content"
  local_mocked_bindings(
    crossref_query = \(ref, ...) hits(found),
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), error = logical(0)),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))
  q <- demopaper0()
  q$bib_match$score[k] <- 85
  q$bib_match$bib_type[k] <- "misc"
  q$bib$container[i] <- "Journal of Imaginary Results"
  r <- module_run(q, "ref_accuracy")
  expect_true(r$table$preprint_only[r$table$bib_id == 3])
  expect_true(r$table$incoherent[r$table$bib_id == 3])
  expect_match(paste(unlist(r$report), collapse = "\n"), "only a preprint was found", fixed = TRUE)
  # not when it is cited from a conference
  q$bib$container[i] <- "ICML"
  r <- module_run(q, "ref_accuracy")$table
  expect_false(r$preprint_only[r$bib_id == 3])
  # a journal named like a conference is a journal
  q$bib$container[i] <- "Proceedings of the National Academy of Sciences"
  r <- module_run(q, "ref_accuracy")$table
  expect_true(r$preprint_only[r$bib_id == 3])
  # not when the search also finds the published article, after the preprint
  found <- c("posted-content", "journal-article")
  r <- module_run(q, "ref_accuracy")$table
  expect_false(r$preprint_only[r$bib_id == 3])
  # nor when Crossref finds only the preprint but Semantic Scholar finds the
  # journal article, or the Semantic Scholar search fails
  found <- "posted-content"
  s2 <- data.frame(query = 1L, doi = NA_character_, url = "https://www.semanticscholar.org/paper/abc",
                   title = p$bib$title[i], year = p$bib$year[i], authors = "Lakens, Daniël",
                   venue = "Journal of Imaginary Results", type = "JournalArticle", error = FALSE)
  local_mocked_bindings(semanticscholar_query = \(title) {
    s2$query <- match(p$bib$title[i], title)
    s2[!is.na(s2$query), ]
  })
  r <- module_run(q, "ref_accuracy")$table
  expect_false(r$preprint_only[r$bib_id == 3])
  s2 <- data.frame(query = 1L, doi = NA_character_, url = NA_character_, title = NA_character_,
                   year = NA_integer_, authors = NA_character_, venue = NA_character_,
                   type = NA_character_, error = TRUE)
  r <- module_run(q, "ref_accuracy")$table
  expect_false(r$preprint_only[r$bib_id == 3])
  # but a Semantic Scholar record of unknown type does not clear it
  s2 <- data.frame(query = 1L, doi = NA_character_, url = NA_character_, title = p$bib$title[i],
                   year = p$bib$year[i], authors = "Lakens, Daniël", venue = NA_character_,
                   type = NA_character_, error = FALSE)
  r <- module_run(q, "ref_accuracy")$table
  expect_true(r$preprint_only[r$bib_id == 3])

  # a cited year that is the year the DOI was created, before the work was
  # published, is a note; one near the
  # online date is neither a note nor a flag
  p$bib$container[i] <- NA_character_
  y <- p$bib$year[i]
  p$bib_match$year[k] <- y + 2L
  dates <- data.frame(DOI = p$bib_match$doi[k], issued = paste0(y + 2, "; 1"),
                      created = paste0(y, "; 5; 2"))
  r <- module_run(p, "ref_accuracy")$table
  r <- r[r$bib_id == 3, ]
  expect_false(r$incoherent)
  expect_match(r$year_note, "near the year of the DOI.s creation")
  # but not when the work was published more than a year after that
  p$bib_match$year[k] <- y + 3L
  dates$issued <- paste0(y + 3, "; 1")
  r <- module_run(p, "ref_accuracy")$table
  expect_true(r$year_mismatch[r$bib_id == 3])
  p$bib_match$year[k] <- y + 2L
  dates$issued <- paste0(y + 2, "; 1")
  dates$`published-online` <- paste0(y, "; 6")
  r <- module_run(p, "ref_accuracy")$table
  expect_false(r$incoherent[r$bib_id == 3])
  expect_true(is.na(r$year_note[r$bib_id == 3]))
})

test_that("ref_pubpeer leaves Statcheck's comment out of the count (#695, point 14)", {
  p <- demopaper()
  dois <- unique(stats::na.omit(p$bib$doi))[1:3]
  local_mocked_bindings(pubpeer_comments = function(doi) data.frame(
    doi = dois, total_comments = c(1, 3, 2), url = "https://pubpeer.com/x",
    users = c("Statcheck", "Statcheck, A. Reader", "A. Reader, B. Writer")))
  mo <- module_run(p, "ref_pubpeer")
  # Statcheck alone: left out; with others: one comment less, and not a commenter
  expect_setequal(mo$table$doi, dois[2:3])
  expect_equal(mo$table$total_comments[mo$table$doi == dois[2]], 2)
  expect_equal(mo$table$users[mo$table$doi == dois[2]], "A. Reader")
  expect_match(paste(mo$report, collapse = " "), "Commenters", fixed = TRUE)
})

test_that("ref_accuracy handles markup, footers, fragments, Greek, and title spills", {
  mock_no_search()
  local_mocked_bindings(
    crossref_doi = \(doi, ...) data.frame(DOI = doi),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA)
  )
  base <- demopaper0()
  i <- match(1, base$bib$bib_id)
  m <- match(1, base$bib_match$bib_id)
  ti <- match(base$bib$text_id[i], base$text$text_id)
  run1 <- \(p) {
    tbl <- module_run(p, "ref_accuracy", semantic_scholar = FALSE)$table
    as.list(tbl[tbl$bib_id == 1, ])
  }

  # 1. Escaped HTML tags in record title (&lt;em&gt;)
  p <- base
  p$bib$title[i] <- "Growth of Quercus robur in temperate forests"
  p$bib_match$title[m] <- "Growth of &lt;em&gt;Quercus robur&lt;/em&gt; in temperate forests"
  expect_false(run1(p)$title_mismatch)

  # 2. Inline scientific superscripts preserved (R^2 != R^3), trailing footnote still stripped
  p <- base
  p$bib$title[i] <- "Interpreting R<sup>2</sup> in ecology"
  p$bib_match$title[m] <- "Interpreting R<sup>3</sup> in ecology"
  expect_true(run1(p)$title_mismatch)
  p$bib_match$title[m] <- "Interpreting R2 in ecology"
  expect_false(run1(p)$title_mismatch)

  # 3. Spelled-out Greek letters (alpha/beta/delta15N) and negative control (alpha != beta)
  p <- base
  p$bib$title[i] <- "Patterns of alpha-diversity and beta diversity with delta15N"
  p$bib_match$title[m] <- "Patterns of \u03b1-diversity and \u03b2-diversity with \u03b4<sup>15</sup>N"
  expect_false(run1(p)$title_mismatch)
  p$bib_match$title[m] <- "Patterns of \u03b2-diversity and \u03b2-diversity with \u03b4<sup>15</sup>N"
  expect_true(run1(p)$title_mismatch)

  # 4. Ellipsis-shortened author lists (both in authors.orig and dropped into text),
  #    with negative controls for wrong first or wrong final author
  p <- base
  p$bib_match$authors[[m]] <- data.frame(
    given = LETTERS[1:10],
    family = c("Alpha", "Beta", "Gamma", "Delta", "Epsilon",
               "Zeta", "Eta", "Theta", "Iota", "Omega")
  )
  p$bib$authors[i] <- "Alpha, A; Beta, B; \u2026; Omega, J"
  expect_false(run1(p)$author_mismatch)
  # GROBID dropped the ellipsis from authors.orig, keeping it only in text
  p2 <- p
  p2$bib$authors[i] <- "Alpha, A; Beta, B; Omega, J"
  p2$text$text[ti] <- paste0("Alpha, A., Beta, B., \u2026 Omega, J. (1999). ", p2$bib$title[i], ".")
  expect_false(run1(p2)$author_mismatch)
  # negative control: wrong final author after ellipsis is still flagged
  p3 <- p
  p3$bib$authors[i] <- "Alpha, A; Beta, B; \u2026; Wronglast, J"
  expect_true(run1(p3)$author_mismatch)
  # negative control: wrong first author before ellipsis is still flagged
  p4 <- p
  p4$bib$authors[i] <- "Beta, B; Alpha, A; \u2026; Omega, J"
  expect_true(run1(p4)$author_mismatch)

  # 5. "et al." in text when title is hyphenated at a line break
  p <- base
  p$bib_match$authors[[m]] <- data.frame(given = c("A", "B", "C"), family = c("Alpha", "Beta", "Gamma"))
  p$bib$authors[i] <- "Alpha, A"
  p$bib$title[i] <- "Ecological dynamics of temperate forests"
  p$bib_match$title[m] <- p$bib$title[i]
  p$text$text[ti] <- "Alpha, A., et al. (1999). Eco- logical dynamics of temperate forests. American Psychologist."
  expect_false(run1(p)$author_mismatch)

  # 6. Former journal name with Crossref subtitle ("Proceedings of the Royal Society B: Biological Sciences")
  p <- base
  p$bib$container[i] <- "Proceedings of the Royal Society of London B"
  p$bib_match$container[m] <- "Proceedings of the Royal Society B: Biological Sciences"
  expect_false(run1(p)$container_mismatch)

  # 7. End of title spilled into container.orig ("Alaska. Journal of Experimental Zoology")
  #    and negative control (unrelated prefix before period)
  p <- base
  p$bib$title[i] <- "Population dynamics of salmon in"
  p$bib_match$title[m] <- "Population dynamics of salmon in Alaska"
  p$bib$container[i] <- "Alaska. Journal of Experimental Zoology"
  p$bib_match$container[m] <- "Journal of Experimental Zoology"
  p$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Population dynamics of salmon in Alaska. Journal of Experimental Zoology, 12, 1-10."
  r <- run1(p)
  expect_false(r$container_mismatch)
  expect_false(r$title_mismatch)
  # negative control: prefix is NOT the end of the title -> still flagged
  p_bad <- p
  p_bad$bib$container[i] <- "Biogeochemistry. Journal of Experimental Zoology"
  expect_true(run1(p_bad)$container_mismatch)

  # 8. Anchored in_text rescues cut title at parenthesis, but does NOT let a
  #    journal name in text match a wrong single-word title ("Ecology")
  p <- base
  p$bib$title[i] <- "Effects of fire on Pinus sylvestris"
  p$bib_match$title[m] <- "Effects of fire on Pinus sylvestris (Pinaceae) regeneration"
  p$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Effects of fire on Pinus sylvestris (Pinaceae) regeneration. American Psychologist, 54, 1-10."
  expect_false(run1(p)$title_mismatch)
  # negative control: real title error still flagged even with trailing Wiley footer
  p_eco <- base
  p_eco$bib$title[i] <- "Ecology"
  p_eco$bib$container[i] <- "Annual Review of Ecology and Evolution"
  p_eco$bib_match$title[m] <- "Annual Review of Ecology and Evolution"
  p_eco$bib_match$container[m] <- "Annual Review of Ecology and Evolution"
  p_eco$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Ecology. Annual Review of Ecology and Evolution, 30, 1-10."
  expect_true(run1(p_eco)$title_mismatch)

  # 9. Fragment entry with stray DOI-derived year ("1007") and DOI-derived year ignored
  p <- base
  p$bib$year[i] <- 1007L
  p$bib$doi[i] <- "10.1007/s00442-012-2345-6"
  p$bib_match$doi[m] <- "10.1007/s00442-012-2345-6"
  p$bib_match$year[m] <- 2012L
  expect_false(run1(p)$year_mismatch)
  # DOI-only fragment that also carries stray year 1007 is still caught as unreadable/fragment
  p_frag <- base
  p_frag$bib$title[i] <- ""
  p_frag$bib$authors[i] <- ""
  p_frag$bib$container[i] <- ""
  p_frag$bib$year[i] <- 1007L
  expect_equal(run1(p_frag)$tier, "unreadable")
  expect_false(run1(p_frag)$incoherent)

  # 10. Wiley download footer: mid-entry/contaminating -> unreadable;
  #     trailing non-contaminating footer keeps a real citation error flagged
  p <- base
  footer <- "Downloaded from https://besjournals.onlinelibrary.wiley.com/doi/10.1111/123 by Test Univ, Wiley Online Library on [12/05/2023]. See the Terms and Conditions (https://onlinelibrary.wiley.com/terms-and-conditions) on Wiley Online Library."
  p$text$text[ti] <- paste("Eagly, A. H., & Wood, W. (1999).", footer, p$bib$title[i], "American Psychologist.")
  expect_equal(run1(p)$tier, "unreadable")
  expect_false(run1(p)$incoherent)
  # trailing footer + real surname typo still flags the surname error
  p_trail <- base
  p_trail$bib$authors[i] <- "Eagley, Alice H; Wood, Wendy"
  p_trail$text$text[ti] <- paste(p_trail$text$text[ti], footer)
  r_trail <- run1(p_trail)
  expect_equal(r_trail$tier, "provided")
  expect_true(r_trail$author_mismatch)

  # 11. Deduplication prefers unscored DOI hit over scored title search
  p <- base
  dup <- p$bib_match[m, ]
  dup$score <- 95
  dup$title <- "Wrong Scored Title Match"
  p$bib_match <- rbind(dup, p$bib_match)
  expect_false(run1(p)$title_mismatch)
})

test_that("ref_accuracy title search is invariant to paper order for shared titles", {
  # Two papers cite the same title with different years and venue classes;
  # candidate selection must evaluate each reference independently.
  p1 <- demopaper0(); p1$paper_id <- "P1"
  p2 <- demopaper0(); p2$paper_id <- "P2"
  k1 <- match(3, p1$bib$bib_id)
  p1$bib_match <- p1$bib_match[p1$bib_match$bib_id != 3, ]
  p2$bib_match <- p2$bib_match[p2$bib_match$bib_id != 3, ]
  title <- p1$bib$title[k1]
  p1$bib$year[k1] <- 2018L
  p1$bib$container[k1] <- "PsyArXiv"
  p1$bib$authors[k1] <- "Lakens, Daniël"
  p2$bib$year[k1] <- 2020L
  p2$bib$container[k1] <- "Advances in Methods and Practices in Psychological Science"
  p2$bib$authors[k1] <- "Lakens, Daniël"

  cr_hits <- data.frame(
    ref = rep(title, 2),
    DOI = c("10.31234/pre", "10.1177/pub"),
    title = rep(title, 2),
    score = c(90, 88),
    year = c(2018L, 2020L),
    type = c("posted-content", "journal-article"),
    `container-title` = c(NA_character_, "Advances in Methods and Practices in Psychological Science"),
    check.names = FALSE
  )
  cr_hits$author <- rep(list(data.frame(given = "Daniël", family = "Lakens")), 2)

  local_mocked_bindings(
    crossref_query = \(ref, ...) cr_hits,
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), type = character(0), error = logical(0)),
    semanticscholar_query = \(title) data.frame(query = integer(0), doi = character(0), url = character(0),
      title = character(0), year = integer(0), authors = character(0), venue = character(0), type = character(0), error = logical(0)),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    crossref_doi = \(doi, ...) data.frame(DOI = doi)
  )
  m12 <- module_run(paperlist(p1, p2), "ref_accuracy", semantic_scholar = FALSE)$table
  m21 <- module_run(paperlist(p2, p1), "ref_accuracy", semantic_scholar = FALSE)$table
  r12_p2 <- m12[m12$paper_id == "P2" & m12$bib_id == 3, ]
  r21_p2 <- m21[m21$paper_id == "P2" & m21$bib_id == 3, ]
  expect_equal(r12_p2$doi.match, "10.1177/pub")
  expect_equal(r21_p2$doi.match, "10.1177/pub")
  expect_equal(r12_p2$incoherent, r21_p2$incoherent)
  expect_equal(r12_p2$doi_suggested, r21_p2$doi_suggested)
})

test_that("ref_accuracy handles PDF diacritics, journal variants, author shifts, and candidate ranking", {
  mock_no_search()
  local_mocked_bindings(
    crossref_doi = \(doi, ...) data.frame(DOI = doi),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA)
  )
  base <- demopaper0()
  i <- match(1, base$bib$bib_id)
  m <- match(1, base$bib_match$bib_id)
  ti <- match(base$bib$text_id[i], base$text$text_id)
  run1 <- \(p) {
    tbl <- module_run(p, "ref_accuracy", semantic_scholar = FALSE)$table
    as.list(tbl[tbl$bib_id == 1, ])
  }

  # 1. Trademark symbol in journal name ("Thyroid\u00ae" vs "Thyroid")
  p <- base
  p$bib$container[i] <- "Thyroid"
  p$bib_match$container[m] <- "Thyroid\u00ae"
  expect_false(run1(p)$container_mismatch)

  # 2. ISO-4 short abbreviations not broken by VarCon ("J. Coll. Stud. Ret.", "Eur. J. For. Res.")
  p <- base
  p$bib$container[i] <- "J. Coll. Stud. Ret."
  p$bib_match$container[m] <- "Journal of College Student Retention: Research, Theory & Practice"
  expect_false(run1(p)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Eur. J. For. Res."
  p$bib_match$container[m] <- "European Journal of Forest Research"
  expect_false(run1(p)$container_mismatch)

  # 3. Latin "et" stopword and optional "Section"/"Series" before single section letter
  p <- base
  p$bib$container[i] <- "Biochim Biophys Acta"
  p$bib_match$container[m] <- "Biochimica et Biophysica Acta (BBA) - Bioenergetics"
  expect_false(run1(p)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Acta Crystallogr. D. Biol. Crystallogr"
  p$bib_match$container[m] <- "Acta Crystallographica Section D Biological Crystallography"
  expect_false(run1(p)$container_mismatch)
  # negative control: Section A must NOT match Section D
  p_sec <- p
  p_sec$bib$container[i] <- "Acta Crystallogr. A. Biol. Crystallogr"
  expect_true(run1(p_sec)$container_mismatch)

  # 4. One-word journal with parenthetical city ("Cancers (Basel)") or delimited subtitle ("Flora - ...")
  p <- base
  p$bib$container[i] <- "Cancers (Basel)"
  p$bib_match$container[m] <- "Cancers"
  expect_false(run1(p)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Flora"
  p$bib_match$container[m] <- "Flora - Morphology, Distribution, Functional Ecology of Plants"
  expect_false(run1(p)$container_mismatch)
  # negative control: "Science" must NOT match "Science Advances" (no subtitle separator)
  p_sci <- base
  p_sci$bib$container[i] <- "Science"
  p_sci$bib_match$container[m] <- "Science Advances"
  expect_true(run1(p_sci)$container_mismatch)

  # 5. Reverse Royal Society B succession with subtitle & subtitle-only container.orig
  p <- base
  p$bib$container[i] <- "Proceedings of the Royal Society B: Biological Sciences"
  p$bib_match$container[m] <- "Proceedings of the Royal Society of London. Series B: Biological Sciences"
  expect_false(run1(p)$container_mismatch)
  # negative control: wrong subtitle still flags
  p_sub <- p
  p_sub$bib$container[i] <- "Proceedings of the Royal Society B: Mathematical Sciences"
  expect_true(run1(p_sub)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Biological Sciences"
  p$bib_match$container[m] <- "Proceedings of the Royal Society B: Biological Sciences"
  p$text$text[ti] <- paste0(
    "Eagly, A. H., & Wood, W. (1999). ", p$bib$title[i],
    ". Proceedings of the Royal Society of London. Series B, Biological Sciences, 276, 3819-3825.")
  expect_false(run1(p)$container_mismatch)

  # 6. Glued bare footnote digit at end of title (vs spaced number / COVID19 vs COVID20)
  p <- base
  p$bib$title[i] <- "Analysis of genetic diversity via microsatellite markers"
  p$bib_match$title[m] <- "Analysis of genetic diversity via microsatellite markers12"
  expect_false(run1(p)$title_mismatch)
  p_q <- base
  p_q$bib$title[i] <- "Job satisfaction and employee \"citizenship\"1"
  p_q$bib_match$title[m] <- "Job satisfaction and employee \"citizenship\""
  expect_false(run1(p_q)$title_mismatch)
  # negative controls: spaced number and differing suffix digits must stay flagged
  p_sp <- base
  p_sp$bib$title[i] <- "Memory across adult life"
  p_sp$bib_match$title[m] <- "Memory across adult life 2"
  p_sp$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Memory across adult life. American Psychologist."
  expect_true(run1(p_sp)$title_mismatch)
  p_cov <- base
  p_cov$bib$title[i] <- "Epidemiology of COVID19"
  p_cov$bib_match$title[m] <- "Epidemiology of COVID20"
  p_cov$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Epidemiology of COVID19. American Psychologist."
  expect_true(run1(p_cov)$title_mismatch)

  # 7. Generational suffix, particle-shortened surname, detached PDF diacritics, Vancouver shift
  p <- base
  p$bib$authors[i] <- "Hatanaka, T; Galetti, P M"
  p$bib_match$authors[[m]] <- data.frame(given = c("Terumi", "Pedro"), family = c("Hatanaka", "Galetti Jr."))
  expect_false(run1(p)$author_mismatch)

  p <- base
  p$bib$authors[i] <- "Hubert, M; Der Veeken, S V"
  p$bib_match$authors[[m]] <- data.frame(given = c("Mia", "Stephan"), family = c("Hubert", "Van der Veeken"))
  expect_false(run1(p)$author_mismatch)

  p <- base
  p$bib$authors[i] <- "Cadena, C D; Jime, I"
  p$bib_match$authors[[m]] <- data.frame(given = c("Carlos", "Ivan"), family = c("Cadena", "Jim\u00e9nez"))
  p$text$text[ti] <- paste0("Cadena, C. D., I. Jime \u00b4nez. 1999. ", p$bib$title[i], ". American Psychologist.")
  expect_false(run1(p)$author_mismatch)

  p <- base
  p$bib$authors[i] <- "Lu, H C; Kim, Wang W"
  p$bib_match$authors[[m]] <- data.frame(given = c("Hsiang", "Wei", "Ji-Yoen"), family = c("Lu", "Wang", "Kim"))
  p$text$text[ti] <- paste0("Lu HC, Wang W, Kim JY. 1999. ", p$bib$title[i], ". American Psychologist.")
  expect_false(run1(p)$author_mismatch)
  # negative control: real typo in Vancouver text stays flagged
  p_typo <- p
  p_typo$bib$authors[i] <- "Lu, H C; Kim, Wong W"
  p_typo$text$text[ti] <- paste0("Lu HC, Wong W, Kim JY. 1999. ", p$bib$title[i], ". American Psychologist.")
  expect_true(run1(p_typo)$author_mismatch)

  # 8. Title search ranks by author/container & rejects "Re: <Title>" and zero-corroboration hits
  p_s <- demopaper0()
  k3 <- match(3, p_s$bib$bib_id)
  p_s$bib_match <- p_s$bib_match[p_s$bib_match$bib_id != 3, ]
  t3 <- p_s$bib$title[k3]
  p_s$bib$year[k3] <- 2018L
  p_s$bib$container[k3] <- "Advances in Methods and Practices in Psychological Science"
  p_s$bib$authors[k3] <- "Lakens, Dani\u00ebl"

  # 8a: multi-candidate search prefers matching author/journal over Yearbook summary
  cr_multi <- data.frame(
    ref = rep(t3, 2),
    DOI = c("10.1016/yearbook", "10.1177/2515245918770963"),
    title = rep(t3, 2),
    score = c(95, 85),
    year = c(2018L, 2018L),
    type = c("journal-article", "journal-article"),
    `container-title` = c("Yearbook of Psychology", "Advances in Methods and Practices in Psychological Science"),
    check.names = FALSE
  )
  cr_multi$author <- list(
    data.frame(given = "Other", family = "Dungan"),
    data.frame(given = "Dani\u00ebl", family = "Lakens")
  )
  local_mocked_bindings(
    crossref_query = \(ref, ...) cr_multi,
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), type = character(0), error = logical(0)),
    semanticscholar_query = \(title) data.frame(query = integer(0), doi = character(0), url = character(0),
      title = character(0), year = integer(0), authors = character(0), venue = character(0), type = character(0), error = logical(0)),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    crossref_doi = \(doi, ...) data.frame(DOI = doi)
  )
  r_multi <- module_run(p_s, "ref_accuracy", semantic_scholar = FALSE)$table
  r_m3 <- r_multi[r_multi$bib_id == 3, ]
  expect_false(r_m3$incoherent)
  expect_false(r_m3$doi_suggested) # two records with same title+year -> conservative no-suggest
  # when the Yearbook summary has another year, the author/journal-matching record is suggested
  cr_multi2 <- cr_multi
  cr_multi2$year <- c(2019L, 2018L)
  local_mocked_bindings(crossref_query = \(ref, ...) cr_multi2)
  r_multi2 <- module_run(p_s, "ref_accuracy", semantic_scholar = FALSE)$table
  r_m3b <- r_multi2[r_multi2$bib_id == 3, ]
  expect_false(r_m3b$incoherent)
  expect_true(r_m3b$doi_suggested)
  expect_equal(r_m3b$doi.match, "10.1177/2515245918770963")

  # 8b: "Re: <Title>" commentary and zero-corroboration different work do not false-flag
  cr_re <- data.frame(
    ref = t3,
    DOI = "10.1016/comment",
    title = paste0("Re: ", t3),
    score = 90,
    year = 2021L,
    type = "journal-article",
    `container-title` = "Other Journal",
    check.names = FALSE
  )
  cr_re$author <- list(data.frame(given = "Someone", family = "Else"))
  local_mocked_bindings(
    crossref_query = \(ref, ...) cr_re,
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), type = character(0), error = logical(0)),
    semanticscholar_query = \(title) data.frame(query = integer(0), doi = character(0), url = character(0),
      title = character(0), year = integer(0), authors = character(0), venue = character(0), type = character(0), error = logical(0)),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    crossref_doi = \(doi, ...) data.frame(DOI = doi)
  )
  r_re <- module_run(p_s, "ref_accuracy", semantic_scholar = FALSE)$table
  expect_false(r_re$incoherent[r_re$bib_id == 3])

  # 8c: single-field error (wrong year, right author/journal) in no-DOI search STILL flags!
  cr_yr <- data.frame(
    ref = t3,
    DOI = "10.1177/2515245918770963",
    title = t3,
    score = 90,
    year = 2022L,
    type = "journal-article",
    `container-title` = "Advances in Methods and Practices in Psychological Science",
    check.names = FALSE
  )
  cr_yr$author <- list(data.frame(given = "Dani\u00ebl", family = "Lakens"))
  local_mocked_bindings(
    crossref_query = \(ref, ...) cr_yr,
    datacite_query = \(title, ...) data.frame(query = integer(0), doi = character(0),
      title = character(0), year = integer(0), authors = character(0), type = character(0), error = logical(0)),
    semanticscholar_query = \(title) data.frame(query = integer(0), doi = character(0), url = character(0),
      title = character(0), year = integer(0), authors = character(0), venue = character(0), type = character(0), error = logical(0)),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    crossref_doi = \(doi, ...) data.frame(DOI = doi)
  )
  r_yr <- module_run(p_s, "ref_accuracy", semantic_scholar = FALSE)$table
  expect_true(r_yr$incoherent[r_yr$bib_id == 3])
  expect_true(r_yr$year_mismatch[r_yr$bib_id == 3])
})

test_that("ref_accuracy preserves batch invariance, scientific superscripts, DOI recovery, and HTML escaping", {
  mock_no_search()
  local_mocked_bindings(
    crossref_doi = \(doi, ...) data.frame(DOI = doi),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA)
  )
  base <- demopaper0()
  i <- match(1, base$bib$bib_id)
  m <- match(1, base$bib_match$bib_id)
  ti <- match(base$bib$text_id[i], base$text$text_id)
  run1 <- \(p) {
    tbl <- module_run(p, "ref_accuracy", semantic_scholar = FALSE)$table
    as.list(tbl[tbl$bib_id == 1, ])
  }

  # 1. Trailing scientific superscript R^2 vs R^3 at END of title stays flagged
  p <- base
  p$bib$title[i] <- "Measuring variance with R<sup>2</sup>"
  p$bib_match$title[m] <- "Measuring variance with R<sup>3</sup>"
  p$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Measuring variance with R2. American Psychologist."
  expect_true(run1(p)$title_mismatch)
  # trailing footnote after >=4-letter word still stripped
  p_fn <- base
  p_fn$bib$title[i] <- "Measuring variance in psychology"
  p_fn$bib_match$title[m] <- "Measuring variance in psychology<sup>1</sup>"
  expect_false(run1(p_fn)$title_mismatch)

  # 2. Invisible Unicode format/bidi marks (U+200E LRM) stripped in clean()
  p <- base
  p$bib$title[i] <- "Replication and extension of Svenson"
  p$bib_match$title[m] <- "Replication and extension of Svenson (1981)\u200e"
  p$text$text[ti] <- "Eagly, A. H., & Wood, W. (1999). Replication and extension of Svenson (1981). American Psychologist."
  expect_false(run1(p)$title_mismatch)

  # 3. Journal normalization: section letters, ISO-4 "For.", and UK/US stems
  p <- base
  p$bib$container[i] <- "Acta Crystallogr. A"
  p$bib_match$container[m] <- "Acta Crystallographica Section B"
  expect_true(run1(p)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Ann. For."
  p$bib_match$container[m] <- "Annals of Forestry"
  expect_false(run1(p)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Paediatr Perinat Epidemiol"
  p$bib_match$container[m] <- "Paediatric and Perinatal Epidemiology"
  expect_false(run1(p)$container_mismatch)

  p <- base
  p$bib$container[i] <- "Int J Paediatr Dent"
  p$bib_match$container[m] <- "International Journal of Paediatric Dentistry"
  expect_false(run1(p)$container_mismatch)

  # 4. bare_frag requires non-NA text
  p <- base
  p$bib$title[i] <- ""
  p$bib$authors[i] <- ""
  p$text$text[ti] <- NA_character_
  expect_false(identical(run1(p)$tier, "unreadable"))

  # 5. GROBID-mangled doi.orig recovered from single intact printed DOI in text
  #    with negative controls when text itself contains the truncated/hyphenated DOI
  p_trunc <- base
  p_trunc$bib$doi[i] <- "10.1037/0003-066x."
  p_trunc$bib_match <- p_trunc$bib_match[-m, ]
  attr(p_trunc$bib_match, "looked_up") <- TRUE
  p_trunc$text$text[ti] <- paste(p_trunc$text$text[ti], "doi:10.1037/0003-066x.54.6.408")
  local_mocked_bindings(
    doi_ra = \(doi) data.frame(doi = doi, ra = ifelse(doi == "10.1037/0003-066x.54.6.408", "Crossref", NA_character_),
                               exists = doi == "10.1037/0003-066x.54.6.408"),
    doi_csl = \(doi) {
      r <- data.frame(doi = doi, title = base$bib$title[i], year = base$bib$year[i],
                      container = base$bib$container[i], bib_type = "article", stringsAsFactors = FALSE)
      r$authors <- list(base$bib_match$authors[[m]])
      r
    }
  )
  r_trunc <- run1(p_trunc)
  expect_equal(r_trunc$tier, "provided")
  expect_false(r_trunc$incoherent)
  # extra hyphen inserted by GROBID absent in printed text
  p_hyp <- p_trunc
  p_hyp$bib$doi[i] <- "10.1037/0003--066x.54.6.408"
  r_hyp <- run1(p_hyp)
  expect_equal(r_hyp$tier, "provided")
  expect_false(r_hyp$incoherent)
  # Negative control: genuinely truncated DOI printed in text stays unresolved
  p_bad_t <- p_trunc
  p_bad_t$text$text[ti] <- sub("10\\.1037/0003-066x\\.54\\.6\\.408", "10.1037/0003-066x.", p_bad_t$text$text[ti])
  r_bad_t <- run1(p_bad_t)
  expect_equal(r_bad_t$tier, "unresolved")

  # 6. looked_up attribute with 0 bib_match rows still checks unresolved DOIs
  p_zero <- base
  p_zero$bib <- p_zero$bib[i, , drop = FALSE]
  p_zero$bib_match <- p_zero$bib_match[0, , drop = FALSE]
  attr(p_zero$bib_match, "looked_up") <- TRUE
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))
  r_zero <- module_run(p_zero, "ref_accuracy", semantic_scholar = FALSE)$table
  expect_equal(r_zero$tier, "unresolved")

  # 7. Batch-independent DataCite fallback: adding another paper that triggers
  #    DataCite for a shared title must NOT change P2's result
  p_a <- demopaper0(); p_a$paper_id <- "PA"
  p_b <- demopaper0(); p_b$paper_id <- "PB"
  k3 <- match(3, p_a$bib$bib_id)
  p_a$bib_match <- p_a$bib_match[p_a$bib_match$bib_id != 3, ]
  p_b$bib_match <- p_b$bib_match[p_b$bib_match$bib_id != 3, ]
  sh_t <- p_a$bib$title[k3]
  # PA cites a journal -> Crossref preprint triggers DataCite fallback for PA
  p_a$bib$container[k3] <- "Psychological Science"
  p_a$bib$authors[k3] <- "Lakens, Dani\u00ebl"
  # PB cites a preprint (not a journal!) -> Crossref preprint already suffices for PB,
  # so PB alone does NOT query DataCite; PB has wrong author -> flagged alone AND in batch
  p_b$bib$container[k3] <- "PsyArXiv"
  p_b$bib$authors[k3] <- "Wrongauthor, Z"
  cr_pre <- data.frame(
    ref = sh_t, DOI = "10.31234/osf.io/abc", title = sh_t, score = 90,
    year = 2018L, type = "posted-content", `container-title` = NA_character_,
    check.names = FALSE
  )
  cr_pre$author <- list(data.frame(given = "Dani\u00ebl", family = "Lakens"))
  dc_alt <- data.frame(
    query = 1L, doi = "10.5281/zenodo.999", title = sh_t, year = 2018L,
    authors = "Wrongauthor, Z", type = "Preprint", error = FALSE, stringsAsFactors = FALSE
  )
  local_mocked_bindings(
    crossref_query = \(ref, ...) cr_pre,
    datacite_query = \(title, ...) dc_alt,
    semanticscholar_query = \(title) data.frame(query = integer(0), doi = character(0), url = character(0),
      title = character(0), year = integer(0), authors = character(0), venue = character(0), type = character(0), error = logical(0)),
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    crossref_doi = \(doi, ...) data.frame(DOI = doi)
  )
  alone_b <- module_run(p_b, "ref_accuracy", semantic_scholar = FALSE)$table
  batch_ab <- module_run(paperlist(p_a, p_b), "ref_accuracy", semantic_scholar = FALSE)$table
  rb_alone <- alone_b[alone_b$bib_id == 3, ]
  rb_batch <- batch_ab[batch_ab$paper_id == "PB" & batch_ab$bib_id == 3, ]
  expect_identical(rb_batch$incoherent, rb_alone$incoherent)
  expect_identical(rb_batch$doi.match, rb_alone$doi.match)

  # 8. Report HTML/attribute escaping (read_problem, doi_href #, ?, [], and preprint context note)
  p_esc <- base
  p_esc$bib$doi[i] <- NA_character_
  p_esc$bib_match <- p_esc$bib_match[-m, ]
  p_esc$text$text[ti] <- "Smith (2020). Title. doi:10.1000/<img/onerror=1>"
  rep_esc <- paste(unlist(module_run(p_esc, "ref_accuracy", semantic_scholar = FALSE)$report), collapse = "\n")
  expect_false(grepl("<img", rep_esc, fixed = TRUE))
  expect_match(rep_esc, "&lt;img", fixed = TRUE)

  p_pre <- base
  p_pre$bib$doi[i] <- "10.31234/osf.io/5yexm"
  p_pre$bib_match$doi[m] <- "10.31234/osf.io/5yexm"
  p_pre$bib_match$bib_type[m] <- "preprint"
  p_pre$bib$authors[i] <- "Eagly, A H"
  mo_pre <- module_run(p_pre, "ref_accuracy", semantic_scholar = FALSE)
  expect_true(mo_pre$table$incoherent[mo_pre$table$bib_id == 1])
  expect_match(paste(unlist(mo_pre$report), collapse = "\n"),
               "preprint; its registry record may have been revised", fixed = TRUE)
})

test_that("ref_accuracy handles journal abbreviations, encoding corruption, umlauts, and DOI recovery", {
  mock_no_search()
  base <- demopaper0()
  i <- match(1, base$bib$bib_id)
  m <- match(1, base$bib_match$bib_id)
  ti <- match(base$bib$text_id[i], base$text$text_id)
  run1 <- \(p) {
    tbl <- module_run(p, "ref_accuracy", semantic_scholar = FALSE)$table
    tbl[tbl$bib_id == 1, ]
  }

  # 1. Journal matching: Wikidata 1-word alias with city/subtitle, bilingual '=',
  #    Polish/European stopwords, numbered journals, ISO-4 contractions, compound
  #    hyphens, 2-letter uppercase initials, multi-word parenthetical qualifiers,
  #    leading acronym with hyphen/initials, De Gruyter publisher codes, tight
  #    abbreviation-aware edit distance
  j_ok <- list(
    c("Europace", "EP Europace"),
    c("Eklem hastaliklari ve cerrahisi = Jt Dis Relat Surg", "Joint Diseases and Related Surgery"),
    c("Neurol. Neurochir. Pol", "Neurologia i Neurochirurgia Polska"),
    c("Periodontol.2000", "Periodontology 2000"),
    c("J. Bone Jt. Surg", "The Journal of Bone & Joint Surgery"),
    c("Eur. J. Cardiothorac. Surg", "European Journal of Cardio-Thoracic Surgery"),
    c("Neuro-Image", "NeuroImage"),
    c("Ann NY Acad Sci", "Annals of the New York Academy of Sciences"),
    c("Obesity (Silver Spring)", "Obesity"),
    c("BMJ (Clinical Research", "BMJ"),
    c("JARO-J Assoc Res Otolaryngol", "Journal of the Association for Research in Otolaryngology"),
    c("PNAS Proceedings of the National Academy of Sciences of the United States of America",
      "Proceedings of the National Academy of Sciences"),
    c("J. Neuroscince", "Journal of Neuroscience"),
    c("I-Perception", "i-Perception"),
    c("Revista Brasileira de Cineantropometria E Desempenho Humano",
      "Revista Brasileira de Cineantropometria e Desempenho Humano")
  )
  for (pair in j_ok) {
    p <- base
    p$bib$container[i] <- pair[1]
    p$bib_match$container[m] <- pair[2]
    expect_false(run1(p)$container_mismatch, info = paste(pair, collapse = " vs "))
  }

  # De Gruyter lowercase journal code in Crossref when DOI carries the code
  p_dg <- base
  p_dg$bib$doi[i] <- "10.1515/cogl.2005.16.3.437"
  p_dg$bib_match$doi[m] <- "10.1515/cogl.2005.16.3.437"
  p_dg$bib$container[i] <- "Cognitive Linguistics"
  p_dg$bib_match$container[m] <- "cogl"
  expect_false(run1(p_dg)$container_mismatch)

  # Negative controls: genuinely wrong journals MUST stay flagged
  j_bad <- list(
    c("Clin Epidemiol", "Journal of Clinical Epidemiology"),
    c("The American Journal of Sports Medicine", "Medicine & Science in Sports & Exercise"),
    c("Journal of Sport", "Journal of Support"),
    c("Psychol Med", "Psychological Methods"),
    c("Stat Med", "Statistical Methods in Medical Research"),
    c("Psychol Res", "Psychological Reports"),
    c("Annals of Hematology", "Annals of Hepatology"),
    c("J Hepatol", "Journal of Hematology"),
    c("Journal of Ethology", "Journal of Ethnology"),
    c("Physical Review E", "Physical Review A"),
    c("Acta Crystallogr. E", "Acta Crystallographica Section A"),
    c("Nature", "cogl")
  )
  for (pair in j_bad) {
    p <- base
    p$bib$container[i] <- pair[1]
    p$bib_match$container[m] <- pair[2]
    if (pair[2] == "cogl") {
      p$bib$doi[i] <- "10.1515/cogl.2005.16.3.437"
      p$bib_match$doi[m] <- "10.1515/cogl.2005.16.3.437"
    }
    expect_true(run1(p)$container_mismatch, info = paste(pair, collapse = " vs "))
  }

  # 2. Registry UTF-8 encoding corruption (\uFFFD and ??) in record surnames & titles
  p_enc <- base
  p_enc$bib$authors[i] <- "Cola\u00e7o, P; Ingulf Medbo, J"
  p_enc$bib_match$authors[[m]] <- data.frame(
    given = c("P.", "J."), family = c("Cola\uFFFDo", "INGULF MEDB??"),
    stringsAsFactors = FALSE
  )
  expect_false(run1(p_enc)$author_mismatch)

  # Negative controls: corrupted record surname must NOT match unrelated or short names
  p_enc_bad <- p_enc
  p_enc_bad$bib$authors[i] <- "Smith, P; Ingulf Medbo, J"
  expect_true(run1(p_enc_bad)$author_mismatch)
  p_enc_short <- base
  p_enc_short$bib$authors[i] <- "Kimura, J"
  p_enc_short$bib_match$authors[[m]] <- data.frame(given = "J.", family = "Kim??", stringsAsFactors = FALSE)
  expect_true(run1(p_enc_short)$author_mismatch)

  p_tenc <- base
  p_tenc$bib$title[i] <- "Effects of \u00e7-peptide on metabolism in adults"
  p_tenc$bib_match$title[m] <- "Effects of \uFFFD-peptide on metabolism in adults"
  expect_false(run1(p_tenc)$title_mismatch)

  # 3. ASCII umlaut / Nordic transliteration in surnames (both directions)
  p_um <- base
  p_um$bib$authors[i] <- "Mueller, L; Luethen, F; Soerensen, K"
  p_um$bib_match$authors[[m]] <- data.frame(
    given = c("L.", "F.", "K."), family = c("M\u00fcller", "L\u00fcthen", "S\u00f8rensen"),
    stringsAsFactors = FALSE
  )
  expect_false(run1(p_um)$author_mismatch)

  p_um_rev <- base
  p_um_rev$bib$authors[i] <- "M\u00fcller, L; L\u00fcthen, F"
  p_um_rev$bib_match$authors[[m]] <- data.frame(
    given = c("L.", "F."), family = c("Mueller", "Luethen"),
    stringsAsFactors = FALSE
  )
  expect_false(run1(p_um_rev)$author_mismatch)

  # Negative control: non-umlaut names ("Bauer" vs "Baur") must stay flagged
  p_um_bad <- base
  p_um_bad$bib$authors[i] <- "Baur, L"
  p_um_bad$bib_match$authors[[m]] <- data.frame(given = "L.", family = "Bauer", stringsAsFactors = FALSE)
  expect_true(run1(p_um_bad)$author_mismatch)

  # 4. Truncated journal-level DOI recovery even when truncated stub had a record
  p_tr <- base
  p_tr$bib$doi[i] <- "10.5007/1980-0037"
  p_tr$bib_match$doi[m] <- "10.5007/1980-0037"
  p_tr$bib_match$title[m] <- "Journal Name Stub"
  p_tr$bib_match$bib_type[m] <- "journal"
  p_tr$text$text[ti] <- paste(base$bib$authors[i], base$bib$title[i],
                              "http://dx.doi.org/10.5007/1980-0037.2014v16n2p233")
  local_mocked_bindings(
    doi_ra = \(doi) data.frame(doi = doi, ra = "Crossref", exists = TRUE),
    doi_csl = \(doi) {
      d <- data.frame(
        doi = "10.5007/1980-0037.2014v16n2p233",
        title = base$bib$title[i], year = base$bib$year[i],
        container = base$bib$container[i], bib_type = "article",
        stringsAsFactors = FALSE
      )
      d$authors <- list(base$bib_match$authors[[m]])
      d
    }
  )
  r_tr <- run1(p_tr)
  expect_equal(r_tr$doi.orig, "10.5007/1980-0037.2014v16n2p233")
  expect_false(r_tr$incoherent)

  # Negative control: glued text after a valid DOI (".../a0012345.Epub") must NOT
  # wipe an already-matching article record
  p_glued <- base
  p_glued$bib$doi[i] <- "10.1037/a0012345"
  p_glued$bib_match$doi[m] <- "10.1037/a0012345"
  p_glued$text$text[ti] <- paste(base$bib$authors[i], base$bib$title[i],
                                 "https://doi.org/10.1037/a0012345.Epub")
  r_glued <- run1(p_glued)
  expect_equal(r_glued$doi.orig, "10.1037/a0012345")
  expect_false(r_glued$incoherent)

  # Cold Spring Harbor journal DOI (10.1101/gr.*) must NOT get the preprint note
  p_csh <- base
  p_csh$bib$doi[i] <- "10.1101/gr.123456.111"
  p_csh$bib_match$doi[m] <- "10.1101/gr.123456.111"
  p_csh$bib$authors[i] <- "Eagly, A H"
  mo_csh <- module_run(p_csh, "ref_accuracy", semantic_scholar = FALSE)
  expect_true(mo_csh$table$incoherent[mo_csh$table$bib_id == 1])
  expect_false(grepl("this is a preprint", paste(unlist(mo_csh$report), collapse = "\n"), fixed = TRUE))

  # 5. Unresolved DOI with PDF line-break hyphen recovered via title search
  p_hy <- base
  p_hy$bib$doi[i] <- "10.1152/japplphys-iol.00630.2016"
  p_hy$bib_match <- p_hy$bib_match[-m, ]
  attr(p_hy$bib_match, "looked_up") <- TRUE
  p_hy$text$text[ti] <- paste(base$bib$authors[i], base$bib$title[i], "10.1152/japplphys-iol.00630.2016")
  cr_hit <- data.frame(
    ref = base$bib$title[i], DOI = "10.1152/japplphysiol.00630.2016",
    title = base$bib$title[i], score = 95, year = base$bib$year[i],
    type = "journal-article", `container-title` = base$bib$container[i],
    check.names = FALSE
  )
  cr_hit$author <- list(base$bib_match$authors[[m]])
  local_mocked_bindings(
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE),
    crossref_query = \(ref, ...) cr_hit,
    crossref_doi = \(doi, ...) data.frame(DOI = doi)
  )
  r_hy <- run1(p_hy)
  expect_equal(r_hy$tier, "provided")
  expect_false(r_hy$incoherent)

  # Negative control: line-break hyphen recovery STILL flags a genuine wrong year
  p_hy_bad <- p_hy
  p_hy_bad$bib$year[i] <- base$bib$year[i] - 5L
  r_hy_bad <- run1(p_hy_bad)
  expect_true(r_hy_bad$incoherent)
  expect_true(r_hy_bad$year_mismatch)
})

test_that("ref_accuracy compares DOIs without the link before them, and accepts a year that is no number (M-5)", {
  p <- demopaper()
  k <- which(p$bib$bib_id %in% p$bib_match$bib_id &
               !is.na(p$bib$doi) & nzchar(p$bib$doi))[1]
  id <- p$bib$bib_id[k]
  before <- module_run(p, "ref_accuracy")$table
  expect_false(before$doi_mismatch[before$bib_id == id])

  # the same DOI written as a link, in capitals, was called a different DOI
  p$bib$doi[k] <- paste0("https://doi.org/", toupper(p$bib$doi[k]))
  after <- module_run(p, "ref_accuracy")$table
  expect_false(after$doi_mismatch[after$bib_id == id])

  # a different DOI is still reported
  p$bib$doi[k] <- "https://doi.org/10.1234/another"
  other <- module_run(p, "ref_accuracy")$table
  expect_true(other$doi_mismatch[other$bib_id == id])

  # "in press" gave the warning "NAs introduced by coercion"
  p <- demopaper()
  p$bib$year <- as.character(p$bib$year)
  p$bib$year[k] <- "in press"
  expect_no_warning(press <- module_run(p, "ref_accuracy")$table)
  expect_false(press$year_mismatch[press$bib_id == id])
})

test_that("ref_miscitation gives no warning when none of the listed papers is cited (M-6)", {
  paper <- demopaper()
  db <- data.frame(doi = "10.1234/not.cited", reftext = "Ref", warning = "Warn")
  expect_no_warning(mo <- module_run(paper, "ref_miscitation", db = db))
  expect_equal(mo$traffic_light, "na")
  expect_equal(nrow(mo$table), 0)

  # two references with the same DOI: the lowest bib_id is reported
  test_doi <- "10.1037/0003-066x.54.6.408"
  paper$bib$doi[paper$bib$bib_id %in% c(2, 4)] <- test_doi
  db <- data.frame(doi = test_doi, reftext = "Ref", warning = "Warn")
  expect_no_warning(mo <- module_run(paper, "ref_miscitation", db = db))
  expect_equal(mo$summary_table[[paste0("miscite_", test_doi)]], 2)
})

test_that("ref_retraction gives the date of each notice, and whether all came after the paper (#716)", {
  ref <- function(paper)
    data.frame(paper_id = paper$paper_id, bib_id = 1, doi = "10.1016/s0140-6736(97)11096-0",
               text = "Wakefield")
  local_mocked_bindings(ref_table = ref)
  # a manuscript has no publication date
  p <- test_paper("x")
  mo <- module_run(p, "ref_retraction")
  expect_equal(mo$table$retractionwatch, "Correction;Retraction")
  expect_equal(mo$table$retraction_date, "2004-03-06;2010-02-06")
  expect_true(is.na(mo$table$notice_after_paper))
  expect_match(paste(mo$report, collapse = " "), "Notice date", fixed = TRUE)
  expect_no_match(paste(mo$report, collapse = " "), "could not have been known", fixed = TRUE)
  # published before the first notice: the authors could not know of either
  p$info$published_date <- "2003-05-01"
  mo <- module_run(p, "ref_retraction")
  expect_true(mo$table$notice_after_paper)
  expect_match(paste(mo$report, collapse = " "), "could not have been known", fixed = TRUE)
  # published between the two notices, or in the year of the first
  p$info$published_date <- "2006"
  expect_false(module_run(p, "ref_retraction")$table$notice_after_paper)
  p$info$published_date <- "2004"
  expect_false(module_run(p, "ref_retraction")$table$notice_after_paper)
})

test_that("ref_replication leaves out a replication published more than a year after the paper (#716)", {
  fl <- FLoRA()
  yr <- .ref_replication_year(fl$apa_ref_r, in_brackets = TRUE)
  ok <- !is.na(fl$doi_r) & nzchar(fl$doi_r) & !is.na(fl$doi_o) & nzchar(fl$doi_o) & !is.na(yr)
  # an original with one replication, so that the count is that replication's
  one <- ok & !fl$doi_o %in% fl$doi_o[duplicated(tolower(fl$doi_o))]
  row <- fl[one, ][1, ]; year <- yr[one][1]
  local_mocked_bindings(ref_table = function(paper)
    data.frame(paper_id = paper$paper_id, bib_id = 1L, doi = row$doi_o, text = "original"))
  p <- test_paper("x")
  # a manuscript without a date gets the reminder
  expect_equal(nrow(module_run(p, "ref_replication")$table), 1)
  # so does a paper of the year before the replication
  p$info$published_date <- sprintf("%d-06-01", year - 1L)
  expect_equal(nrow(module_run(p, "ref_replication")$table), 1)
  # a paper from two years before it does not, and the report says so
  p$info$published_date <- as.character(year - 2L)
  mo <- module_run(p, "ref_replication")
  expect_equal(nrow(mo$table), 0)
  expect_match(paste(mo$report, collapse = " "), "We left out 1 replication", fixed = TRUE)
})

test_that(".ref_replication_year reads the year of a date and of a reference", {
  expect_equal(.ref_replication_year(c("2022-01-06", "2015-05", "2005", NA, "January 2020")),
               c(2022L, 2015L, 2005L, NA, NA))
  expect_equal(.ref_replication_year(c("Nauts, S., & Wigboldus, D. (2014). Forming impressions (1946).",
                                       "Open Science Collaboration (2015a, May). Estimating",
                                       "No year here (in press)."), in_brackets = TRUE),
               c(2014L, 2015L, NA))
})

test_that("ref_accuracy gives a note, not a flag, for a difference that comes from the record (#693)", {
  base <- demopaper()
  i <- match(2, base$bib$bib_id)
  m <- match(2, base$bib_match$bib_id)
  run <- function(edit) {
    mo <- module_run(edit(base), "ref_accuracy", semantic_scholar = FALSE)
    c(as.list(mo$table[mo$table$bib_id == 2, ]), list(report = paste(unlist(mo$report), collapse = "\n")))
  }
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))

  # a publisher, repository or university where the journal belongs
  for (cont in c("North Carolina State University", "ETH Zurich Research Collection",
                 "Springer", "Zenodo")) {
    r <- run(\(p) { p$bib_match$container[m] <- cont; p })
    expect_false(r$incoherent, label = cont)
    expect_match(r$record_note, "where the journal belongs", label = cont)
    expect_match(r$report, "where the journal belongs", fixed = TRUE, label = cont)
  }
  # another journal is still a flag
  r <- run(\(p) { p$bib_match$container[m] <- "Journal of the University of Somewhere"; p })
  expect_true(r$container_mismatch)
  expect_true(is.na(r$record_note))

  # "Members*" in the record's author list is no person
  r <- run(\(p) {
    p$bib_match$authors[[m]] <- rbind(p$bib_match$authors[[m]],
                                      data.frame(given = NA, family = "Members*"))
    p
  })
  expect_false(r$incoherent)
  # a missing person is still a flag
  r <- run(\(p) {
    p$bib_match$authors[[m]] <- rbind(p$bib_match$authors[[m]],
                                      data.frame(given = "Jo", family = "Membersen"))
    p
  })
  expect_true(r$author_mismatch)

  # software and data: the title and the year of the record are not compared
  soft <- \(p) {
    p$bib_match$title[m] <- "willemsleegers/tidystats: tidystats 0.5"
    p$bib_match$year[m] <- 2015L
    p
  }
  r <- run(\(p) { p <- soft(p); p$bib_match$bib_type[m] <- "software"; p })
  expect_false(r$incoherent)
  expect_match(r$record_note, "software or data")
  r <- run(\(p) { p <- soft(p); p$bib$doi[i] <- p$bib_match$doi[m] <- "10.5281/zenodo.123456"; p })
  expect_false(r$incoherent)
  # a CRAN record: the year is that of the first version
  r <- run(\(p) { p$bib$doi[i] <- p$bib_match$doi[m] <- "10.32614/CRAN.package.x"; p$bib_match$year[m] <- 2010L; p })
  expect_false(r$incoherent)
  # a journal article with another title and year is still a flag
  r <- run(soft)
  expect_true(r$title_mismatch)
  expect_true(r$year_mismatch)
  # a report on Zenodo with another title is still a flag
  r <- run(\(p) {
    p$bib$doi[i] <- p$bib_match$doi[m] <- "10.5281/zenodo.123456"
    p$bib_match$title[m] <- "A wholly different title about something else"
    p
  })
  expect_true(r$title_mismatch)

  # the number of the title's footnote at the end of the record's title
  for (mark in c(" 1", "1")) {
    r <- run(\(p) { p$bib_match$title[m] <- paste0(p$bib_match$title[m], mark); p })
    expect_false(r$incoherent, label = mark)
  }
  # a title that counts is still compared
  r <- run(\(p) {
    p$bib$title[i] <- "The origins of sex differences in human behavior, part 2"
    p$bib_match$title[m] <- "The origins of sex differences in human behavior, part 1"
    p
  })
  expect_true(r$title_mismatch)

  # a contraction of the National Library of Medicine that is not the
  # start of the word
  r <- run(\(p) {
    p$bib$container[i] <- "J Food Compost Anal"
    p$bib_match$container[m] <- "Journal of Food Composition and Analysis"
    p
  })
  expect_false(r$incoherent)
  r <- run(\(p) {
    p$bib$container[i] <- "J Food Compos Anal"
    p$bib_match$container[m] <- "Journal of Food Compression and Analysis"
    p
  })
  expect_true(r$container_mismatch)
  # a journal code in capitals as the record's journal
  r <- run(\(p) {
    p$bib$container[i] <- "Quaestiones Geographicae"
    p$bib_match$container[m] <- "QUAGEO"
    p
  })
  expect_false(r$incoherent)
  r <- run(\(p) { p$bib_match$container[m] <- "QUAGEO"; p })
  expect_true(r$container_mismatch)

  # initials in front of the record's surname, and a record that gives a
  # person as one name, the surname first
  r <- run(\(p) { p$bib_match$authors[[m]]$family[2] <- "W.Wood"; p })
  expect_false(r$incoherent)
  r <- run(\(p) { p$bib_match$authors[[m]]$family[2] <- "Wood, Jr.,"; p })
  expect_false(r$incoherent)
  r <- run(\(p) {
    p$bib_match$authors[[m]] <- data.frame(given = NA, family = c("Eagly Alice", "Wood Wendy"))
    p
  })
  expect_false(r$incoherent)
  r <- run(\(p) {
    p$bib_match$authors[[m]] <- data.frame(given = NA, family = c("Eagly Alice", "Smith Wanda"))
    p
  })
  expect_true(r$author_mismatch)

  # the article's pages at the end of the record's title
  r <- run(\(p) {
    p$bib_match$title[m] <- paste0(p$bib_match$title[m], "; pp. 408\u2013423")
    p$bib_match$year[m] <- 2010L
    p
  })
  expect_false(r$incoherent)
  # such a record has the year in which it was made
  other <- "A wholly different title about something else"
  r <- run(\(p) {
    p$bib_match$title[m] <- paste0(other, "; pp. 408\u2013423")
    p$bib_match$year[m] <- 2010L
    p
  })
  expect_false(r$year_mismatch)
  expect_match(r$record_note, "article's pages")
  r <- run(\(p) { p$bib_match$title[m] <- other; p$bib_match$year[m] <- 2010L; p })
  expect_true(r$year_mismatch)

  # a SICI DOI with one colon where two belong: the message names the colon
  r <- run(\(p) {
    p$bib$doi[i] <- "10.1002/(SICI)1097-0258(19990228)18:4<375:AID-SIM20>3.0.CO;2-J"
    p$bib_match <- p$bib_match[-m, ]
    p
  })
  expect_equal(r$tier, "unresolved")
  expect_match(r$report, "a colon may be missing", fixed = TRUE)
  r <- run(\(p) { p$bib$doi[i] <- "10.1037/0003-066x.54.6.999"; p$bib_match <- p$bib_match[-m, ]; p })
  expect_no_match(r$report, "a colon may be missing", fixed = TRUE)

  # flags of a paper read from a PDF: the report says how often they are real
  pdf <- run(\(p) { p$bib$year[i] <- 1990L; p })
  expect_true(pdf$incoherent)
  expect_match(pdf$report, "about six in ten were real citation errors", fixed = TRUE)
  xml <- run(\(p) { p$bib$year[i] <- 1990L; p$info$input_format <- "xml"; p })
  expect_true(xml$incoherent)
  expect_no_match(xml$report, "about six in ten", fixed = TRUE)
})

test_that("the reference checks say how many references have no DOI (#716, point 17)", {
  expect_equal(.ref_checked_text(3, 3), "We checked 3 references with DOIs.")
  expect_equal(.ref_checked_text(1, 1), "We checked 1 reference with a DOI.")
  expect_equal(.ref_checked_text(3, 5), "We checked 3 of 5 references; 2 had no DOI.")

  # the demo paper: 5 references, 1 without a DOI in the list or from Crossref
  p <- demopaper()
  p$bib_match <- p$bib_match[p$bib_match$bib_id != 4, ]
  said <- "We checked 4 of 5 references; 1 had no DOI."
  mo <- module_run(p, "ref_miscitation")
  expect_match(paste(unlist(mo$report), collapse = "\n"), said, fixed = TRUE)
  mo <- module_run(p, "ref_retraction")
  expect_match(paste(unlist(mo$report), collapse = "\n"), said, fixed = TRUE)
  mo <- module_run(p, "ref_replication")
  expect_match(paste(unlist(mo$report), collapse = "\n"), said, fixed = TRUE)
  local_mocked_bindings(pubpeer_comments = \(doi) data.frame(
    doi = doi, total_comments = 0L, url = NA_character_, users = NA_character_))
  mo <- module_run(p, "ref_pubpeer")
  expect_match(paste(unlist(mo$report), collapse = "\n"), said, fixed = TRUE)
})

test_that("ref_miscitation counts papers, and shows each sentence that cites one once", {
  p <- demopaper()
  p$bib_match <- NULL
  report <- \(mo) paste(unlist(mo$report), collapse = "\n")

  # a listed paper whose citation was not found in the text was "1 citation",
  # quoted as "> NA"
  p$bib$doi[p$bib$bib_id == 1] <- "10.1/listed"
  db <- data.frame(doi = "10.1/listed", reftext = "Ref", warning = "W1")
  mo <- module_run(p, "ref_miscitation", db = db)
  expect_match(mo$summary_text, "We found 1 commonly miscited paper among the references", fixed = TRUE)
  expect_match(report(mo), "We found no sentence that cites this paper", fixed = TRUE)
  expect_no_match(report(mo), "> NA", fixed = TRUE)

  # two warnings for one paper counted its sentence twice under each
  p$bib$doi[p$bib$bib_id == 1] <- NA
  p$bib$doi[p$bib$bib_id == 3] <- "10.1/listed"
  db <- data.frame(doi = "10.1/listed", reftext = "Ref", warning = c("W1", "W2"))
  mo <- module_run(p, "ref_miscitation", db = db)
  expect_match(mo$summary_text, "We found 1 commonly miscited paper", fixed = TRUE)
  expect_equal(lengths(regmatches(report(mo), gregexpr("*1 Instance:*", report(mo), fixed = TRUE))), 2)
})

test_that("a reference with several bib_match rows is one checked reference", {
  # ref_table() gives such a reference once per row: "We checked 7 references"
  # for a paper with 5
  p <- demopaper()
  p$bib_match <- rbind(p$bib_match, p$bib_match[1, ], p$bib_match[1, ])
  local_mocked_bindings(pubpeer_comments = \(doi) data.frame(
    doi = doi[1], total_comments = 1, url = "https://pubpeer.com/x", users = "A. Reader"))
  for (module in c("ref_pubpeer", "ref_retraction", "ref_replication")) {
    report <- paste(unlist(module_run(p, module)$report), collapse = "\n")
    expect_match(report, "We checked 5 references", fixed = TRUE, label = module)
  }
  mo <- module_run(p, "ref_summary")
  expect_equal(mo$table$bib_id, 1:5)
  expect_match(mo$summary_text, "5 references", fixed = TRUE)
})

test_that("ref_retraction counts articles, and finds a DOI in either spelling", {
  p <- test_paper("x")
  refs <- \(doi) data.frame(paper_id = p$paper_id, bib_id = seq_along(doi), doi = doi, text = "Reference")
  # in the reference list twice: one article
  local_mocked_bindings(ref_table = \(paper) refs(rep("10.1016/s0140-6736(97)11096-0", 2)))
  mo <- module_run(p, "ref_retraction")
  expect_equal(nrow(mo$table), 2)
  expect_match(mo$summary_text, "You cited 1 article in", fixed = TRUE)
  expect_equal(mo$summary_table$retractionwatch, 1)

  # RetractionWatch has this DOI with "%3c" and "%3e"
  doi <- "10.1002/1521-4095(20020219)14:4<323::aid-adma323>3.0.co;2-5"
  coded <- gsub(">", "%3e", gsub("<", "%3c", doi))
  local_mocked_bindings(ref_table = \(paper) refs(c(doi, coded)))
  mo <- module_run(p, "ref_retraction")
  expect_equal(mo$table$doi, c(doi, coded))
  expect_equal(mo$table$retractionwatch, rep("Retraction", 2))
  expect_match(mo$summary_text, "You cited 1 article in", fixed = TRUE)
  expect_equal(mo$summary_table$retractionwatch, 1)
})

test_that("ref_replication links each replication, and lists and counts it once", {
  old_doi <- "10.2/0879(200007)7:3<220::aid-cpp243>3.0.co;2-f"
  row <- \(doi_o, doi_r, apa_ref_r, title_r, url_r = NA_character_, apa_ref_o = "Original") dplyr::tibble(
    doi_o = doi_o, apa_ref_o = apa_ref_o, doi_r = doi_r, apa_ref_r = apa_ref_r, url_r = url_r,
    title_r = title_r, alt_identifier_r = NA_character_, outcome = "failed",
    outcome_quote = NA_character_, type = "replication")
  goo <- "Goo, J. (2012). Corrective feedback and working memory capacity in learning. J."
  fake <- rbind(
    row("10.1/bare", NA, "Klein, R. (2014). Variation. J.", "Variation", url_r = "10.2/a000178"),
    row("10.1/old", old_doi, "Lee, A. (2000). Therapy again. J.", "Therapy again"),
    row("10.1/goo", "10.2/goo16", "Goo, J. (2016). Feedback and working memory capacity. J.",
        "Feedback and working memory capacity", apa_ref_o = goo),
    row("10.1/same", "10.2/same", "Ray, C. (2015). A title that both of them have. J.",
        "A title that both of them have", apa_ref_o = "Poe, D. (1999). A title that both of them have. J."),
    row("10.1/two", "10.2/two", "Fox, B. (2019). Again. J.", "Again"),
    row("10.1/two", "10.2/two", "Fox, B. (2019). Again. J.", "Again", url_r = "https://doi.org/10.3/pre"))
  local_mocked_bindings(FLoRA = \() fake)
  p <- test_paper("x")
  cites <- "10.1/bare"
  text <- "Reference"
  local_mocked_bindings(ref_table = \(paper) data.frame(
    paper_id = rep(if (.is_paper_list(paper)) c("A", "B") else p$paper_id, each = length(cites)),
    bib_id = seq_along(cites), doi = cites, text = text))
  run <- \(paper = p) {
    mo <- module_run(paper, "ref_replication")
    mo$html <- paste(unlist(mo$report), collapse = "\n")
    mo
  }

  # a DOI in FLoRA's URL column was linked as a page of the report itself
  expect_match(run()$html, "href='https://doi.org/10.2/a000178'", fixed = TRUE)
  # "<" in a DOI broke the link's tag, which was then shown as text
  cites <- "10.1/old"
  expect_match(run()$html, "<a href='https://doi.org/10.2/0879(200007)7:3%3C220::aid-cpp243%3E3.0.co;2-f'", fixed = TRUE)
  # a pair in two rows of FLoRA
  cites <- "10.1/two"
  mo <- run()
  expect_equal(nrow(mo$table), 1)
  expect_match(mo$summary_text, "We found 1 replication for 1 original", fixed = TRUE)

  # the original by the same first author, whose title holds the replication's,
  # is not the replication
  cites <- "10.1/goo"
  text <- goo
  expect_equal(run()$table$replication_doi, "10.2/goo16")
  cites <- c("10.1/goo", NA)
  text <- c(text, "Goo, J. (2016). Feedback and working memory capacity. J.")
  expect_equal(NROW(run()$table), 0)
  # a cited replication whose title search found the original's DOI is cited
  cites <- "10.1/same"
  text <- "Ray, C. (2015). A title that both of them have. J."
  expect_equal(NROW(run()$table), 0)
  text <- "Poe, D. (1999). A title that both of them have. J."
  expect_equal(run()$table$replication_doi, "10.2/same")

  # one original cited by two papers has one replication, and one that is
  # cited twice has one that came out too late
  cites <- "10.1/two"
  text <- "Reference"
  pa <- test_paper("x"); pa$paper_id <- "A"
  pb <- test_paper("y"); pb$paper_id <- "B"
  mo <- run(paperlist(pa, pb))
  expect_match(mo$summary_text, "We found 1 replication for 1 original", fixed = TRUE)
  expect_equal(mo$summary_table$replications, c(1, 1))
  cites <- c("10.1/two", "https://doi.org/10.1/two")
  p$info$published_date <- "2012"
  expect_match(run()$html, "We left out 1 replication", fixed = TRUE)
})

test_that("ref_summary says what ref_accuracy did with a reference", {
  p <- demopaper()
  cell <- \(mo, id) mo$table$accuracy_mismatch[mo$table$bib_id == id]
  after <- \(p, acc) module_run(structure(
    list(module = "ref_accuracy", table = acc, paper = p, prev_outputs = list(),
         summary_table = data.frame(paper_id = p$paper_id)), class = "metacheck_module_output"), "ref_summary")

  # not read reliably, and so not compared, also with a record
  acc <- data.frame(paper_id = p$paper_id, bib_id = 2, no_match = FALSE, title_mismatch = FALSE,
                    tier = "unreadable")
  expect_equal(cell(after(p, acc), 2), "not read")

  # "no match" only for a paper whose references were looked up
  acc$tier <- "none"
  acc$no_match <- TRUE
  expect_equal(cell(after(p, acc), 2), "no match")
  p$bib_match <- NULL
  expect_equal(cell(after(p, acc), 2), "not looked up")
})

test_that("ref_summary gives each reference to a work its PubPeer link", {
  # ref_pubpeer lists a work cited twice once
  p <- demopaper()
  p$bib_match <- NULL
  doi <- p$bib$doi[p$bib$bib_id == 2]
  p$bib$doi[p$bib$bib_id == 3] <- doi
  local_mocked_bindings(pubpeer_comments = \(doi) data.frame(
    doi = doi, total_comments = 1, url = "https://pubpeer.com/x", users = "A. Reader"))
  mo <- module_run(p, "ref_pubpeer") |> module_run("ref_summary")
  expect_match(mo$table$pubpeer[mo$table$bib_id %in% 2:3], "https://pubpeer.com/x", fixed = TRUE)
})

# ref_accuracy on the demo paper's reference 3 (Lakens 2018, without a DOI)
# after a change to it (ref) and to its record (rec, NULL for none)
accuracy3 <- function(ref = list(), rec = list(), p = demopaper0(), ...) {
  i <- which(p$bib$bib_id == 3)
  k <- which(p$bib_match$bib_id == 3)
  p$bib$authors[i] <- "Lakens, Daniël; Scheel, Anne M; Isager, Peder M"
  for (n in names(ref)) p$bib[[n]][i] <- ref[[n]]
  for (n in names(rec)) p$bib_match[[n]][k] <- rec[[n]]
  if (is.null(rec)) p$bib_match <- p$bib_match[-k, ]
  mo <- module_run(p, "ref_accuracy", ...)
  mo$row <- as.list(mo$table[mo$table$bib_id == 3, ])
  mo$html <- paste(unlist(mo$report), collapse = "\n")
  mo
}

test_that("ref_accuracy does not call a cited preprint its own published version", {
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
                        crossref_doi = \(doi, ...) data.frame(DOI = doi))
  # SSRN's preprints are journal articles in Crossref
  for (doi in c("10.48550/arxiv.1706.03762", "10.2139/ssrn.3725699")) {
    record <- list(doi = doi, bib_type = "article", container = "SSRN Electronic Journal", score = 90)
    mo <- accuracy3(list(doi = doi, container = "arXiv"), record)
    expect_true(is.na(mo$row$published_doi), label = doi)
    expect_false(mo$row$incoherent, label = doi)
    expect_no_match(mo$html, "a published version was found", fixed = TRUE)
    # a later year is that of a later version, which arXiv's own citation gives
    mo <- accuracy3(list(doi = doi, container = "arXiv", year = 2023), record)
    expect_false(mo$row$incoherent, label = doi)
    expect_match(mo$row$record_note, "a preprint posted in 2018", fixed = TRUE, label = doi)
    # an earlier year is an error, but a paper on SSRN can be older than its record
    mo <- accuracy3(list(doi = doi, container = "arXiv", year = 2009), record)
    expect_equal(mo$row$year_mismatch, grepl("arxiv", doi), label = doi)
    # the preprint's record found by its title
    mo <- accuracy3(list(container = "SSRN"), record)
    expect_true(is.na(mo$row$published_doi), label = doi)
  }
})

test_that("ref_accuracy notes the published version of a preprint that was not read as one", {
  # Grobid has no type for preprints
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  p <- demopaper0()
  p$text$text[p$text$text_id == p$bib$text_id[p$bib$bib_id == 3]] <-
    "Lakens, D., Scheel, A. M., & Isager, P. M. (2018). Equivalence testing for psychological research: A tutorial. PsyArXiv."
  for (type in c("preprint", "other", "journal_article")) {
    mo <- accuracy3(list(bib_type = type, container = "PsyArXiv"), list(score = 90), p)
    expect_equal(mo$row$published_doi, "10.1177/2515245918770963", label = type)
    expect_false(mo$row$incoherent, label = type)
  }
})

test_that("ref_accuracy takes no preprint on SSRN for the cited article", {
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  # Crossref's own match for a reference to a journal
  mo <- accuracy3(rec = list(doi = "10.2139/ssrn.3725699", container = "SSRN Electronic Journal", score = 90))
  expect_false(mo$row$doi_suggested)
  expect_false(mo$row$container_mismatch %in% TRUE)
  # another work with the same title, found by the title search
  title <- demopaper0()$bib$title[demopaper0()$bib$bib_id == 3]
  doi <- "10.2139/ssrn.3725699"
  local_mocked_bindings(crossref_query = \(ref, ...) {
    x <- data.frame(ref = unlist(ref), DOI = doi, title = title, score = 20,
                    year = 2008L, type = "journal-article",
                    `container-title` = "SSRN Electronic Journal", check.names = FALSE)
    x$author <- list(data.frame(given = c("Ann", "Bob"), family = c("Zimmer", "Yates")))
    x
  })
  expect_false(accuracy3(rec = NULL)$row$incoherent)
  # a cited preprint with the record's title and other authors is flagged
  doi <- "10.48550/arxiv.1706.03762"
  expect_true(accuracy3(list(container = "arXiv"), rec = NULL)$row$author_mismatch)
})

test_that("ref_accuracy searches for an article whose closest record has a similar title", {
  # it was neither compared nor searched, and called a book
  searched <- character(0)
  mock_no_search()
  local_mocked_bindings(
    crossref_query = \(ref, ...) {
      searched <<- c(searched, unlist(ref))
      data.frame(ref = unlist(ref), DOI = NA_character_)
    },
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  mo <- accuracy3(rec = list(title = "Equivalence Testing in Psychological Research Settings", score = 60))
  expect_true(any(grepl("Equivalence Testing for Psychological Research", searched, ignore.case = TRUE)))
  expect_true(mo$row$not_found)
  expect_no_match(mo$html, "is a book, chapter or report", fixed = TRUE)
})

test_that("ref_accuracy compares a conference paper with the record of a conference paper", {
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
                        crossref_doi = \(doi, ...) data.frame(DOI = doi))
  cited <- list(bib_type = "conference_paper", container = "Proceedings of CVPR", year = 2012)
  record <- list(bib_type = "inproceedings", container = "2016 IEEE Conference on Computer Vision and Pattern Recognition (CVPR)",
                 year = 2016, score = 90)
  mo <- accuracy3(cited, record)
  expect_true(mo$row$year_mismatch)
  expect_false(mo$row$container_mismatch)
  # the same work in a journal is another version of it
  record$bib_type <- "article"
  expect_false(accuracy3(cited, record)$row$incoherent)
})

test_that("ref_accuracy accepts the proceedings of the conference Semantic Scholar names", {
  mock_no_search()
  venue <- "Neural Information Processing Systems"
  local_mocked_bindings(
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    semanticscholar_query = \(title) data.frame(
      query = 1L, doi = NA_character_, url = "https://www.semanticscholar.org/paper/abc",
      title = title, year = 2018L, authors = "Lakens, Daniël; Scheel, Anne M; Isager, Peder M",
      venue = venue, type = "Conference", error = FALSE))
  cited <- \(container, type = "journal_article")
    accuracy3(list(container = container, bib_type = type), rec = NULL)$row$container_mismatch
  expect_false(cited("Advances in Neural Information Processing Systems"))
  expect_true(cited("Conference on Imaginary Results"))
  venue <- "International Conference on Machine Learning"
  expect_false(cited("Proceedings of the 34th International Conference on Machine Learning"))
  expect_false(cited("Proc. of ICML"))
  expect_true(cited("International Conference on Learning Representations"))
  expect_true(cited("Proc. of ICLR"))
  expect_true(cited("Journal of Machine Learning Research"))
  # the conference of a reference that was read as a conference paper is not compared
  expect_false(cited("Proceedings of Machine Learning Research", "conference_paper"))
})

test_that("ref_accuracy is not green when no reference had a record", {
  # one reference, whose DOI does not exist and whose title is found nowhere
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = FALSE))
  p <- demopaper0()
  p$bib <- p$bib[p$bib$bib_id == 4, ]
  p$bib_match <- p$bib_match[0, ]
  attr(p$bib_match, "looked_up") <- TRUE
  mo <- module_run(p, "ref_accuracy")
  expect_equal(mo$table$tier, "unresolved")
  expect_true(mo$table$not_found)
  expect_equal(mo$traffic_light, "na")
})

test_that("ref_accuracy has no 'no_match' for a work that its title search found", {
  title <- demopaper0()$bib$title[demopaper0()$bib$bib_id == 3]
  mock_no_search()
  local_mocked_bindings(
    doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA),
    crossref_query = \(ref, ...) {
      x <- data.frame(ref = unlist(ref), DOI = "10.2/y", title = title, score = 20, year = 2018L,
                      type = "journal-article",
                      `container-title` = "Advances in Methods and Practices in Psychological Science",
                      check.names = FALSE)
      x$author <- list(data.frame(given = c("Daniël", "Anne M", "Peder M"),
                                  family = c("Lakens", "Scheel", "Isager")))
      x
    })
  mo <- accuracy3(rec = NULL)
  expect_true(mo$row$doi_suggested)
  expect_false(mo$row$no_match)
  cells <- module_run(mo, "ref_summary")$table
  expect_true(is.na(cells$accuracy_mismatch[cells$bib_id == 3]))
  # nor for the published version of a cited preprint
  mo <- accuracy3(list(container = "PsyArXiv"), rec = NULL)
  expect_equal(mo$row$published_doi, "10.2/y")
  expect_false(mo$row$no_match)
})

test_that("ref_accuracy does not count a DOI line as a reference", {
  mock_no_search()
  p <- demopaper0()
  i <- which(p$bib$bib_id == 3)
  frag <- p$bib[i, ]
  frag$bib_id <- 99L
  frag$text_id <- max(p$text$text_id) + 1L
  frag[c("title", "authors", "container")] <- ""
  frag$year <- NA
  frag$doi <- p$bib_match$doi[p$bib_match$bib_id == 3]
  p$bib <- rbind(p$bib[i, ], frag)
  tx <- p$text[p$text$text_id == p$bib$text_id[1], ]
  tx$text_id <- frag$text_id
  tx$text <- paste0("https://doi.org/", frag$doi)
  p$text <- rbind(p$text, tx)
  mo <- accuracy3(p = p)
  expect_equal(mo$table$tier, c("provided", "fragment"))
  expect_match(mo$summary_text, "Of 1 reference,", fixed = TRUE)
})

test_that("ref_accuracy suggests an article for a cited book only when the journal is named", {
  # for Crossref's own match too, not only for one that the title search finds
  mock_no_search()
  local_mocked_bindings(doi_ra = \(doi) data.frame(doi = doi, ra = NA_character_, exists = NA))
  mo <- accuracy3(list(bib_type = "book"), list(score = 90))
  expect_true(mo$row$doi_suggested)
  mo <- accuracy3(list(bib_type = "book"), list(score = 90, container = "The Imaginary Review"))
  expect_false(mo$row$doi_suggested)
  expect_false(mo$row$incoherent)
})
