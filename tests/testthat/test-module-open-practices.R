test_that("open_practices", {
  module <- "open_practices"
  mods <- module_list()
  expect_true(module %in% mods$name)
})

test_that("single paper", {
  module <- "open_practices"
  paper <- demopaper()
  mo <- module_run(paper, module)

  expect_equal(mo$traffic_light, "green")
  expect_true(any(mo$table$data))
  expect_true(any(mo$table$code))
  expect_false(any(mo$table$materials))
  expect_true(any(mo$table$prereg))
})

test_that("open_practices paperlist", {
  module <- "open_practices"
  paper <- paperlist(
    test_paper("Open code is available at https://github.com/repo/mine."),
    test_paper("Data available upon request.")
  )
  mo <- module_run(paper, module)
  expect_equal(nrow(mo$table), length(paper))
  expect_equal(mo$table$data, c(F, T))
  expect_equal(mo$table$code, c(T, F))
  expect_equal(mo$table$on_request, c(F, T))

  # on request is flagged, but is not open sharing
  expect_equal(mo$summary_table$data_open, c(F, F))
  expect_equal(mo$summary_table$on_request, c(F, T))

  # unless the same sentence also names a repository
  paper <- test_paper("Data are available at https://osf.io/hk4yq/; raw data on request.")
  mo <- module_run(paper, module)
  expect_equal(mo$summary_table$data_open, TRUE)
  expect_equal(mo$traffic_light, "yellow")   # yellow, not red (#695, point 2)
})


test_that("open_practices only open data", {
  # examples from https://authorservices.taylorandfrancis.com/data-sharing-policies/open-data/
  module <- "open_practices"
  paper <- test_paper("Data for all experiments have been made publicly available on OSF at https://osf.io/hk4yq/.")
  mo <- module_run(paper, module)
  expect_equal(mo$table$data, TRUE)
})

test_that("open_practices only open code", {
  statements <- c("The computer code for the analyses reported here can be accessed at the Open Science Framework (https://osf.io/geq9x/).",
                  "All analysis code for this study has been made publicly available via the Open Science Framework and can be accessed at https://osf.io/geq9x/.")

  # just statements
  module <- "open_practices"
  paper <- test_paper(statements)
  mo <- module_run(paper, module)
  expect_equal(mo$table$data, c(F, F))
  expect_equal(mo$table$code, c(T, T))
  expect_equal(mo$table$text, statements)
  expect_equal(mo$summary_table$data_open, F)
  expect_equal(mo$summary_table$code_open, T)
})

test_that("open_practices both open data and code", {
  # examples from https://authorservices.taylorandfrancis.com/data-sharing-policies/open-data/
  module <- "open_practices"
  paper <- test_paper("The data and code to reproduce the findings of this study are available at the Open Science Framework at https://osf.io/abcde.")
  mo <- module_run(paper, module)
  expect_equal(mo$table$data, TRUE)
  expect_equal(mo$table$code, TRUE)
  expect_equal(mo$summary_table$data_open, T)
  expect_equal(mo$summary_table$code_open, T)
})


test_that("error: argument is of length zero", {
  skip_no_psychsci()
  module <- "open_practices"
  paper <- psychsci$`0956797617714811`
  mo <- module_run(paper, module)

  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$summary_table$data_open, FALSE)
})

test_that("open_practices: a list counts papers without a statement, on-request ignores case (U106, U107)", {
  # a list with one flagged paper got the single-paper light and summary;
  # "ON REQUEST" was not flagged
  p1 <- test_paper("All data are available at https://osf.io/abcde."); p1$paper_id <- "p1"
  p2 <- test_paper("We report r(68) = .58."); p2$paper_id <- "p2"
  mo <- module_run(paperlist(p1, p2), "open_practices")
  expect_equal(mo$traffic_light, "info")
  expect_match(mo$summary_text, "1 only data, 0 only code, and 1 neither", fixed = TRUE)
  mo3 <- module_run(test_paper("Data are available ON REQUEST from the authors."), "open_practices")
  expect_match(mo3$summary_text, "only on request", fixed = TRUE)
})

test_that("open_practices: the badges a publisher's XML declares", {
  # jats_cases.xml declares the Open Data badge, and no other
  mo <- module_run(read(test_path("fixtures", "formats", "jats_cases.xml")), "open_practices")
  st <- mo$summary_table
  expect_true(st$badge_data)
  expect_false(st$badge_materials)
  expect_false(st$badge_prereg)
  expect_true(any(grepl("open-science badge Open Data", mo$report, fixed = TRUE)))

  # a paper read from a PDF does not say: NA, and no line in the report
  mo <- module_run(read(demofile("xml")), "open_practices")
  expect_true(is.na(mo$summary_table$badge_data))
  expect_false(any(grepl("badge", mo$report)))
})

test_that("open_practices: a badge wins over a search that finds nothing", {
  # jats_cases.xml has the Open Data badge, and no sentence the search counts
  mo <- module_run(read(test_path("fixtures", "formats", "jats_cases.xml")), "open_practices")
  st <- mo$summary_table
  expect_true(st$data_open)
  expect_equal(st$data_source, "metadata")
  expect_true(is.na(st$materials_source))
  expect_true(any(grepl("according to the Open Data badge", mo$report, fixed = TRUE)))

  # a sentence without a badge: the text's answer alone
  p <- test_paper("All data are available at https://osf.io/abcde.")
  st <- module_run(p, "open_practices")$summary_table
  expect_true(st$data_open)
  expect_equal(st$data_source, "text")
})

test_that("open_practices: the licence and author contributions", {
  # JATS: a CC BY licence; CRediT roles declared and a contributions note
  st <- module_run(read(test_path("fixtures", "formats", "jats_cases.xml")), "open_practices")$summary_table
  expect_equal(st$license, "CC BY 4.0")
  expect_true(st$license_open)
  expect_true(st$contributions)
  expect_true(st$contributions_credit)
  expect_equal(st$contributions_source, "both")

  # Wiley: a contributions section in plain words
  st <- module_run(read(test_path("fixtures", "formats", "wiley_cases.xml")), "open_practices")$summary_table
  expect_equal(st$contributions_source, "text")
  expect_false(st$contributions_credit)

  # a paper without metadata
  st <- module_run(test_paper("We ran a study."), "open_practices")$summary_table
  expect_true(is.na(st$license_open))
  expect_false(st$contributions)
})

test_that(".article_license and the CRediT role names", {
  # the module's own helpers
  env <- new.env(parent = asNamespace("metacheck"))
  sys.source(metacheck:::module_find("open_practices"), envir = env)
  lic <- function(u) env$.article_license(list(info = data.frame(license_url = u)))
  expect_equal(lic("https://creativecommons.org/licenses/by-nc-nd/4.0/")$name, "CC BY-NC-ND 4.0")
  expect_equal(lic("http://creativecommons.org/publicdomain/zero/1.0/")$name, "CC0 1.0")
  expect_true(lic("https://creativecommons.org/licenses/by/3.0/igo/")$open)
  expect_false(lic("http://onlinelibrary.wiley.com/termsAndConditions#vor")$open)
  expect_true(is.na(lic(NA_character_)$open))
  # two CRediT role names in a contributions section: CRediT
  p <- test_paper(c("A.B.: Conceptualization, Methodology.", "C.D.: Writing - original draft."))
  p$section$header <- "Author contributions"
  expect_true(env$.contributions_declared(p)$credit)
  p <- test_paper("A.B. designed the study and C.D. wrote the paper.")
  p$section$header <- "Author contributions"
  con <- env$.contributions_declared(p)
  expect_true(con$text)
  expect_false(con$credit)
})

test_that("open_practices: a link to the article itself is no repository (#751)", {
  # the sentence a publisher adds to every article with a supplement counted
  # as openly shared data, as any web address was taken as a repository
  own <- function(text, doi = "10.1080/02640414.2025.2478731") {
    p <- test_paper(text)
    p$info$doi <- doi
    module_run(p, "open_practices")
  }
  mo <- own("Supplemental data for this article can be accessed online at https://doi.org/10.1080/02640414.2025.2478731.")
  expect_false(mo$summary_table$data_open)
  expect_equal(mo$table$sharing, "supplement")
  expect_equal(mo$summary_table$data_sharing, "supplement")
  expect_true(is.na(mo$summary_table$supplement_data_file))
  expect_true(any(grepl("points to its own supplement", mo$report, fixed = TRUE)))

  # other publishers' forms: the address holds the article's DOI
  for (s in c(
    "Supplemental data for this article is available online at: http://journals.sagepub.com/doi/suppl/10.1371/JOURNAL.PBIO.3001234",
    "The online version contains supplementary data available at https://doi.org/10.1371/journal.pbio.3001234."))
    expect_false(own(s, "10.1371/journal.pbio.3001234")$summary_table$data_open, info = s)

  # a link elsewhere is a repository, also next to a link to the article
  expect_true(own("Data are available at https://osf.io/abcde.")$summary_table$data_open)
  mo <- own("Data can be accessed at https://doi.org/10.1080/02640414.2025.2478731 and at https://zenodo.org/records/1.")
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "repository")
  # a repository named in words, without a link elsewhere
  expect_true(own("Data are available in the Zenodo repository; see https://doi.org/10.1080/02640414.2025.2478731.")$summary_table$data_open)
  # the DOI of another article is not the article's own
  expect_true(own("Data are available at https://doi.org/10.5281/zenodo.8394958.")$summary_table$data_open)
  # without a DOI nothing changes
  expect_true(own("Supplemental data can be accessed online at https://doi.org/10.1080/x.", doi = NA_character_)$summary_table$data_open)

  # a link the publisher's XML lists as a supplement, and its file types
  p <- test_paper("The raw data are available online at https://publisher.example/suppl/data.xlsx.")
  p$info$doi <- "10.1234/abc.1"
  p$supplement <- data.frame(supplement_id = 1L, label = "S1", text_id = NA_integer_,
                             caption = NA_character_, doi = NA_character_,
                             url = "https://publisher.example/suppl/data.xlsx",
                             file_name = "data.xlsx", media_type = NA_character_)
  # a data file among the supplements: the data are shared
  mo <- module_run(p, "open_practices")
  expect_true(mo$summary_table$supplement_data_file)
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "supplement_data")
  expect_true(any(grepl("data.xlsx", mo$report, fixed = TRUE)))
  # only a Word file: they are not
  p$text$text <- "The raw data are available online at https://publisher.example/suppl/tables.docx."
  p$supplement$file_name <- "tables.docx"
  p$supplement$url <- "https://publisher.example/suppl/tables.docx"
  mo <- module_run(p, "open_practices")
  expect_false(mo$summary_table$supplement_data_file)
  expect_false(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "supplement")
  expect_true(any(grepl("which holds no data file", mo$report, fixed = TRUE)))
  # a data file, but the data statement speaks of a request: the request stands
  p$text$text <- "The data are available from the authors on request; see also https://publisher.example/suppl/tables.docx."
  p$supplement$file_name <- "data.xlsx"
  mo <- module_run(p, "open_practices")
  expect_equal(mo$summary_table$data_sharing, "on_request")
  expect_equal(mo$traffic_light, "red")
})

test_that("open_practices: data only on request is red, with the advice to use a repository (#750, #751)", {
  advice <- "Data available upon request is too often not available after some years have passed. Upload the data to a repository, under restriction if need be, so that files are stored and in principle accessible in the future."
  for (s in c("The data are available from the corresponding author upon reasonable request.",
              "Data are available on a reasonable request.",
              "The data are available on the reasonable request of the reader.")) {
    mo <- module_run(test_paper(s), "open_practices")
    expect_equal(mo$traffic_light, "red", info = s)
    expect_equal(mo$summary_table$data_sharing, "on_request", info = s)
    expect_true(any(grepl(advice, mo$report, fixed = TRUE)), info = s)
  }
  # the publisher's sentence about the supplement does not hide the request
  p <- test_paper(c("The data are available from the authors on request.",
                    "Supplemental data for this article can be accessed online at https://doi.org/10.1080/a.b."))
  p$info$doi <- "10.1080/a.b"
  mo <- module_run(p, "open_practices")
  expect_equal(mo$traffic_light, "red")
  expect_equal(mo$summary_table$data_sharing, "on_request")
  expect_equal(mo$table$sharing, c("on_request", "supplement"))

  # data in a repository and something else on request: not red
  mo <- module_run(test_paper("Data are available at https://osf.io/hk4yq/; raw data on request."), "open_practices")
  expect_equal(mo$summary_table$data_sharing, "repository")
  expect_false(mo$traffic_light == "red")
  expect_false(any(grepl(advice, mo$report, fixed = TRUE)))
  # only materials on request: the earlier sentence, not red
  mo <- module_run(test_paper("The questionnaires are available on request."), "open_practices")
  expect_false(mo$traffic_light == "red")
  expect_true(is.na(mo$summary_table$data_sharing))
  # a sentence that says the opposite is no request
  mo <- module_run(test_paper("Individual data are not available on request due to the ethics agreement term."), "open_practices")
  expect_false(mo$summary_table$on_request)
  expect_false(mo$traffic_light == "red")
})

test_that("open_practices: a repository is found by its link, DOI or accession number, and a numbered data file of the supplement counts (#751)", {
  own <- function(text, doi = "10.1371/journal.pbio.3001234") {
    p <- test_paper(text)
    p$info$doi <- doi
    module_run(p, "open_practices")
  }
  # no web address and no word of the list: the finders of repo_check see it
  mo <- own("The underlying data can be found at doi:10.5061/dryad.qd4vd71.")
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$table$sharing, "repository")
  mo <- own("The data underlying this figure can be found at GEO under accession number GSE153232. https://doi.org/10.1371/journal.pbio.3001234.g004")
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "repository")

  # a numbered data file of the supplement, with or without a link
  for (s in c("The data underlying this figure can be found in S1 Data. https://doi.org/10.1371/journal.pbio.3001234.g003",
              "The data underlying this figure can be found in S1 Data.",
              "DOI: https://doi.org/10.1371/journal.pbio.3001234.007 The following source data is available for figure 3: Source data 1.")) {
    mo <- own(s)
    expect_true(mo$summary_table$data_open, info = s)
    expect_equal(mo$summary_table$data_sharing, "supplement_data", info = s)
  }
  # the supplement in general, and a caption that only ends in the figure's DOI
  for (s in c("Supplemental data for this article can be accessed online at https://doi.org/10.1371/journal.pbio.3001234.",
              "These figures contain a base map and data from OpenStreetMap, which is made available under the Open Database License. https://doi.org/10.1371/journal.pbio.3001234.g009"))
    expect_false(own(s)$summary_table$data_open, info = s)

  # a data file and a request: the data file counts, and the paper is not red
  mo <- own(c("The data underlying Fig 1 can be found in S1 Data.", "Other data are available on request."))
  expect_equal(mo$summary_table$data_sharing, "supplement_data")
  expect_false(mo$traffic_light == "red")

  # an R package the paper uses is not shared code
  expect_false(own("The analysis used the lme4 package, available at CRAN.R-project.org/package=lme4.")$summary_table$code_open)

  # the list of finders is the one repo_check reads from
  expect_true(all(c("osf", "zenodo", "dryad", "seq", "figshare") %in% names(metacheck:::.repository_finders)))
  links <- metacheck:::.repository_links(test_paper("Data: https://osf.io/abcde and doi:10.5061/dryad.qd4vd71."),
                                         except = c("handle", "cran"))
  expect_false(any(c("handle", "cran") %in% names(links)))
  expect_equal(unique(links$dryad$repo_type), "dryad")
  expect_equal(nrow(links$osf), 1)
})
