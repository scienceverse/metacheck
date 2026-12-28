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
  # jats_cases.xml has the Open Data badge, and a data availability
  # statement that names the OSF: the badge and the text agree
  jats <- read(test_path("fixtures", "formats", "jats_cases.xml"))
  st <- module_run(jats, "open_practices")$summary_table
  expect_true(st$data_open)
  expect_equal(st$data_source, "both")
  # without the statement no sentence counts ("The data are on OSF" has no
  # word of availability), and the badge alone decides
  statement <- jats$section$section_type %in% "data_availability"
  jats$section$header[statement] <- "Notes"
  jats$section$section_type[statement] <- "appendix"
  jats$info$data_availability <- NA_character_
  mo <- module_run(jats, "open_practices")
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

  # Europe PMC: the licence only as a link in its text (E-5)
  st <- module_run(read(test_path("fixtures", "formats", "europepmc_cases.xml")), "open_practices")$summary_table
  expect_equal(st$license, "CC BY 4.0")
  expect_true(st$license_open)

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
  # the module's own helpers (R/mod-open_practices.R)
  env <- asNamespace("metacheck")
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

test_that("open_practices: the notice rule holds for each paper of a list (E-13b)", {
  notice <- function(txt, id) {
    p <- test_paper(txt); p$paper_id <- id; p$info$article_type <- "correction"; p
  }
  article <- function(txt, id) { p <- test_paper(txt); p$paper_id <- id; p }
  # a notice that shared neither is not counted with the papers that shared
  # neither; it was
  mo <- module_run(paperlist(notice("Table 1 was wrong.", "n1"),
                             article("All data are available at https://osf.io/abcde.", "a1"),
                             article("We report r(68) = .58.", "a2")), "open_practices")
  expect_equal(mo$traffic_light, "info")
  expect_match(mo$summary_text, "1 only data, 0 only code, and 1 neither.", fixed = TRUE)
  expect_match(mo$summary_text, "Not counted: 1 notice about another article", fixed = TRUE)
  # a list of notices only: "na", as one notice is
  mo <- module_run(paperlist(notice("Table 1 was wrong.", "n1"), notice("Table 2 was wrong.", "n2")),
                   "open_practices")
  expect_equal(mo$traffic_light, "na")
})

test_that("open_practices: printed addresses name locations only in sharing statements", {
  statements <- c(
    "Supplementary data can be found online at doi:10.1000/paper.",
    "Study data can be accessed via the study site (www.example.org/data).",
    "Our experiment was preregistered on www.AsPredicted.org.",
    "The online questionnaire used a web survey host (www.example.org).",
    "Smith AB. Analysis of online data access. J Methods. doi:10.1000/article.",
    "Figure 2. Distribution of shared data. Full-size DOI: 10.1000/paper/fig-2.",
    "Data analysis in daily life. Available online at doi:10.1000/paper."
  )
  p <- test_paper(statements)
  p$info$doi <- "10.1000/paper"
  mo <- module_run(p, "open_practices")
  expect_equal(mo$table$text, statements[1:3])
  expect_equal(mo$table$sharing[1], "supplement")
  expect_equal(mo$table$prereg, c(FALSE, FALSE, TRUE))
  expect_false(mo$summary_table$data_open)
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
  # a web address alone is no repository, also for a paper without a DOI:
  # a repository is named, or its link is one a finder recognises
  expect_false(own("Supplemental data can be accessed online at https://doi.org/10.1080/x.", doi = NA_character_)$summary_table$data_open)
  expect_false(own("Requests for access to the data can be made at http://www.nhls.ac.za/.")$summary_table$data_open)
  expect_true(own("Data are available in our institutional repository at https://research.example.edu/data/12.")$summary_table$data_open)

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

test_that("open_practices: the data availability statement is sorted into a kind (#750)", {
  # a paper whose only section is a data availability statement
  statement_paper <- function(text) {
    p <- test_paper(text)
    p$section$section_type <- "data_availability"
    p$section$header <- "Data availability statement"
    p
  }
  kind_of <- function(text) module_run(statement_paper(text), "open_practices")$summary_table$data_statement_kind
  # statements of the Journal of Sports Sciences articles the issue lists
  expected <- list(
    not_shared = c(
      "The participants of this study did not give written consent for their data to be shared publicly, so due to the sensitive nature of the research, supporting data is not available.",
      "Research data are not shared.",
      "The research data from this study is not publicly available.",
      "Individual data are not available on request due to the ethics agreement term.",
      "The authors do not have permission to share the raw data.",
      "Potentially identifiable raw datafiles have not been made available.",
      "Due to commercial restrictions, supporting data is not available."),
    third_party = c(
      "The data for this study is owned by the Danish League (Divisionsforeningen) and the author of this paper have gained access to the data from the Danish League.",
      "The data that support the findings of this study are available from Statsbomb.",
      "Restrictions apply to the availability of this data, which were used under licence for this study.",
      "Researchers who want access to data sets for replication should apply through helsedata.no."),
    supplement = c(
      "All data generated or analysed during this study are included in this published article.",
      "The authors confirm that the data supporting the findings of this study are available within the article.",
      "All data are presented in the manuscript.",
      "The raw data for primary outcomes (strength and hypertrophy adaptations) is available as supplementary material."),
    on_request = c(
      "The data that support the findings of this study are available from the corresponding author upon reasonable request.",
      "The raw data supporting the conclusions of this article will be made available by the authors on request, without undue reservation.",
      "The data are not publicly available due to privacy restrictions, but are available from the corresponding author on reasonable request."),
    repository = c(
      "The data that support the findings of this study are openly available in Zenodo at 10.5281/zenodo.8394958.",
      "Stimulus material and data are available in the following link: https://osf.io/nrfs4"),
    later = "The data will be made publicly available after acceptance of the manuscript.",
    no_data = "Data sharing is not applicable to this article as no new data were created or analyzed in this study.",
    other = "The study was approved by the local committee.")
  for (k in names(expected)) for (s in expected[[k]]) expect_equal(kind_of(s), k, info = s)

  # other wordings, from statements in publishers' XML of other journals
  more <- list(
    on_request = c(
      "The data sets are available from the corresponding author on reasonable written request.",
      "The original data can be obtained by contacting the first author.",
      "The datasets for this article are not publicly available due to concerns regarding participant anonymity. Requests to access the datasets should be directed to the corresponding author.",
      "The raw data supporting the conclusions of this article will be made available by the authors, without undue reservation."),
    not_shared = "No additional data are available.",
    supplement = "All relevant data are within the paper and its Supporting Information files.",
    # what a reader can do, not where the authors got the data
    repository = c(
      "The raw dataset can be retrieved from https://figshare.com/s/818c1a38da814b0bdf20.",
      "The atomic coordinates have been deposited in Zenodo with the accession codes https://doi.org/10.5281/zenodo.8394958."),
    # no data were produced: neither "apply to" nor "this article" decides
    no_data = c(
      "Data sharing does not apply to this article as no datasets were generated or analyzed during the current study.",
      "No data sets were used in this article."),
    third_party = "Data used are property of the Ministry of Health, sourced from the online system.",
    # a mention of the article is not "the data are in the article"
    other = c(
      "Requests for the specific purpose of replicating results in this manuscript are welcome.",
      "Antibodies used in this study are available from W.A.H. under a material transfer agreement."))
  for (k in names(more)) for (s in more[[k]]) expect_equal(kind_of(s), k, info = s)
  # a sentence about code in a repository says nothing about the data
  expect_equal(kind_of(c("All data is available on request.",
                         "Code is available at the following site: https://github.com/someone/some_paper.")),
               "on_request")

  # no statement
  st <- module_run(test_paper("We ran a study."), "open_practices")$summary_table
  expect_equal(st$data_statement_kind, "none")
  expect_true(is.na(st$data_statement))

  # the statement is kept, with whether it gives a reason; neither kind is red
  mo <- module_run(statement_paper("The research data from this study is not publicly available."), "open_practices")
  expect_equal(mo$summary_table$data_statement, "The research data from this study is not publicly available.")
  expect_false(mo$summary_table$data_statement_reason)
  expect_false(mo$traffic_light == "red")
  expect_true(any(grepl("and we did not recognise a reason", mo$report, fixed = TRUE)))
  mo <- module_run(statement_paper("Due to commercial restrictions, supporting data is not available."), "open_practices")
  expect_true(mo$summary_table$data_statement_reason)
  expect_true(any(grepl("and gives a reason", mo$report, fixed = TRUE)))

  # a request in the statement is red; a request elsewhere in the text is
  # not, when the statement says something else
  mo <- module_run(statement_paper("Data are available from the authors upon reasonable request."), "open_practices")
  expect_equal(mo$traffic_light, "red")
  p <- test_paper(c("Companies are required to share this data on request.",
                    "Research data are not shared."))
  p$section <- data.frame(section_id = 1:2, header = c("Discussion", "Data availability"),
                          section_type = c("discussion", "data_availability"))
  p$text$section_id <- 1:2
  mo <- module_run(p, "open_practices")
  expect_equal(mo$summary_table$data_statement_kind, "not_shared")
  expect_false(mo$traffic_light == "red")

  # data of others are not the authors' shared data
  mo <- module_run(test_paper("We used two datasets (GSE25099, GSE139869) from the GEO database, which are publicly available."), "open_practices")
  expect_false(mo$summary_table$data_open)
  expect_equal(mo$table$sharing, "third_party")
  expect_true(module_run(test_paper("The sequencing data were deposited in GEO and are available under accession number GSE218156."), "open_practices")$summary_table$data_open)
})

test_that("open_practices counts a repository registered at re3data, named or linked, as sharing in a repository (#755)", {
  local_registry()
  own <- function(text, url = character(0)) {
    p <- test_paper(text, url = url)
    p$info$doi <- "10.1371/journal.pbio.3001234"
    module_run(p, "open_practices")
  }
  # named: before, only the words of the module's own list counted
  mo <- own("Atomic coordinates and structure factors have been deposited in the Protein Data Bank under accession codes 6JNX and 6JNY.")
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "repository")
  # named by an abbreviation, with its capitals
  expect_true(own("Crystallographic data have been deposited with the CCDC under 1234567.")$summary_table$data_open)
  # linked, on a host no other finder reads
  mo <- own("Data are available at https://www.rcsb.org/structure/6JNX.", url = "https://www.rcsb.org/structure/6JNX")
  expect_true(mo$summary_table$data_open)
  expect_equal(mo$summary_table$data_sharing, "repository")
  # the statement decides: a deposit named in it is a repository, not a request
  p <- test_paper(c("Data availability", "Data supporting the findings are available from the corresponding author upon reasonable request. Atomic coordinates have been deposited in the Protein Data Bank under 6JNX."))
  p$info$doi <- "10.1371/journal.pbio.3001234"
  p$section$section_type <- "data_availability"
  mo <- module_run(p, "open_practices")
  expect_equal(mo$summary_table$data_statement_kind, "repository")
  expect_true(mo$summary_table$data_open)
  expect_false(mo$traffic_light == "red")
  # a sentence without a repository is as before
  expect_false(own("Data are available from the authors upon reasonable request.")$summary_table$data_open)
  # a named repository counts when the data were put there, not when the
  # authors used its data
  expect_false(own("Figures contain a base map and data from the Protein Data Bank.")$summary_table$data_open)
  expect_false(own("Structures were obtained from the Protein Data Bank.")$summary_table$data_open)
  expect_true(own("Structures are available at the Protein Data Bank under 6JNX.")$summary_table$data_open)
})

test_that("open_practices: data that were 'analysed' are not analysis code", {
  # the sentence that many publishers give their authors for the data
  for (s in c("The datasets generated and/or analysed during the current study are available in the OSF repository, https://osf.io/abcde.",
              "The datasets used and analyzed during the current study are available at https://osf.io/abcde.",
              "All data generated or analysed during this study are available at https://osf.io/abcde.")) {
    mo <- module_run(test_paper(s), "open_practices")
    expect_true(mo$summary_table$data_open, info = s)
    expect_false(mo$summary_table$code_open, info = s)
    expect_true(is.na(mo$summary_table$code_sharing), info = s)
  }
  mo <- module_run(test_paper("The datasets used and/or analysed during the current study are available from the corresponding author on reasonable request."), "open_practices")
  expect_equal(mo$summary_table$data_sharing, "on_request")
  expect_true(is.na(mo$summary_table$code_sharing))
  # the nouns are about analysis code, as before
  for (s in c("All data and analysis files are available at https://osf.io/abcde.",
              "The analyses are available at https://osf.io/abcde.",
              "The analytic syntax is available at https://osf.io/abcde.",
              "The data were analysed in R, and the scripts are available at https://osf.io/abcde.")) {
    mo <- module_run(test_paper(s), "open_practices")
    expect_true(mo$summary_table$code_open, info = s)
  }
  # and so are other names of code, with or without the verb
  for (s in c("The codes used to analyse the data are available at https://osf.io/abcde.",
              "All data and codes are available at https://osf.io/abcde.",
              "The SPSS syntax used to analyze the data is available at https://osf.io/abcde.",
              "Data, materials, and syntax are available on OSF at https://osf.io/abcde.",
              "The Stata do-files used to analyze the data are available at https://osf.io/abcde.",
              "The Stata do files can be found at https://osf.io/abcde.")) {
    mo <- module_run(test_paper(s), "open_practices")
    expect_true(mo$summary_table$code_open, info = s)
  }
})

test_that("open_practices: the accession code of a database is not analysis code", {
  s <- "The structure is available in the Protein Data Bank under accession code 9X0E, https://www.rcsb.org/structure/9X0E."
  mo <- module_run(test_paper(s), "open_practices")
  expect_false(mo$summary_table$code_open)
  expect_true(is.na(mo$summary_table$code_sharing))
  # beside real code it changes nothing
  s <- "Data are available in GEO under accession code GSE1234, and the code is available at https://github.com/user/repo."
  expect_true(module_run(test_paper(s), "open_practices")$summary_table$code_open)
  expect_equal(.open_practices_names_code(c("PDB code 9X0E", "Accession codes: 1ABC", "ICD-10 codes", "R code", "the R package", "r(68) = .58", "code")),
               c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE))
  # other wordings for the code of an entry
  for (s in c("The coordinates have been deposited in the Protein Data Bank (PDB ID code 7XYZ).",
              "The structure has been deposited in the Protein Data Bank under code 7XYZ.",
              "The map is available in the EMDB under the code EMD-12345.",
              "Raw data are available in GEO with the access code GSE12345.",
              "The sequences are available in GenBank under code V01234.",
              "The data are deposited in Dryad under the code 10.5061/dryad.abc12."))
    expect_false(.open_practices_names_code(s), info = s)
})

test_that("open_practices: the codes of a classification are not analysis code, program code is", {
  for (s in c("the postal code", "zip code", "QR code", "the CPT code", "billing code", "diagnosis code", "ICD code",
              "the diagnostic codes", "procedure codes", "Diagnostic terminology/codes/system",
              "item meaning codes/definitions"))
    expect_false(.open_practices_names_code(s), info = s)
  # the same words before the code of a program
  for (s in c("Our open-access code is available at https://github.com/a/b.",
              "To access code, see https://github.com/a/b.",
              "The data entry code is available at https://github.com/a/b.",
              "The model diagnostic code is available at https://osf.io/abcde.",
              "The particle identification code is available at https://github.com/a/b.",
              "The image acquisition procedure code is available at https://osf.io/abcde.",
              "The data are available with the code: https://github.com/a/b1.",
              # a version is no entry of a database
              "Our open-access code v1.0 is available at https://github.com/a/b.",
              "Our open access code 2.1 is available at https://github.com/a/b."))
    expect_true(module_run(test_paper(s), "open_practices")$summary_table$code_open, info = s)
})

test_that("open_practices: the plural 'codes' with a word that says what they code is not analysis code", {
  for (s in c(# joc.194
              'The mapping between meaning codes and definitions for each item can be found in the file "Definitions.csv" (https://osf.io/abcde/).',
              "The ICD-10-CM codes and the dataset are available at https://osf.io/abcde.",
              "The CPT-4 codes for each procedure are available at https://osf.io/abcde.",
              "Data and country codes are available at https://osf.io/abcde.",
              "The ICD-10-CM code of each patient is in the data at https://osf.io/abcde.")) {
    mo <- module_run(test_paper(s), "open_practices")
    expect_false(mo$summary_table$code_open, info = s)
    expect_true(is.na(mo$summary_table$code_sharing), info = s)
  }
  for (s in c("Codes are available on the following public repository: https://github.com/a/b.",
              "All field data and simulation codes are available from DRYAD: https://doi.org/10.5061/dryad.kprr4xhb9.",
              "The trial-level data and the codes for the modeling process are available at https://osf.io/abcde.",
              "The MATLAB codes are available at https://osf.io/abcde."))
    expect_true(module_run(test_paper(s), "open_practices")$summary_table$code_open, info = s)
  for (s in c("the associated codes are available", "Data & codes", "data/codes", "the numerical codes", "the C++ codes", "R codes",
              "our customised codes", "the experiment codes"))
    expect_true(.open_practices_names_code(s), info = s)
})

test_that("open_practices: the syntax that a study is about is not analysis code", {
  for (s in c("All data and stimuli for the syntax experiments are available at https://osf.io/abcde.",
              "Data on syntax and vocabulary are available at https://osf.io/abcde.")) {
    mo <- module_run(test_paper(s), "open_practices")
    expect_true(mo$summary_table$data_open, info = s)
    expect_false(mo$summary_table$code_open, info = s)
  }
  for (s in c("Data, materials, and syntax for Studies 1 and 2 are available on OSF at https://osf.io/abcde.",
              "More information can be found in the syntax file at https://osf.io/abcde."))
    expect_true(module_run(test_paper(s), "open_practices")$summary_table$code_open, info = s)
})

test_that("open_practices quotes the statement that decided, also without the search words", {
  llm_use(FALSE)
  statement <- function(...) {
    p <- test_paper(c("We ran a study.", ...))
    p$text$section_id <- c(1, rep(2, length(c(...))))
    p$section <- dplyr::tibble(section_id = 1:2, header = c("Method", "Data availability"), parent_section_id = NA_integer_,
                               section_type = c("method", "data_availability"), classification_score = 0)
    module_run(p, "open_practices")
  }
  s <- "All sequencing files can be obtained from GEO under accession GSE298325."
  mo <- statement(s)
  expect_true(mo$summary_table$data_open)
  expect_match(mo$report[1], paste0("following text:\n\n> ", s), fixed = TRUE)

  # red, with the reason and the sentence
  s <- "The dataset can be obtained from the corresponding author."
  mo <- statement(s)
  expect_equal(mo$traffic_light, "red")
  expect_match(mo$report[1], "is quoted below", fixed = TRUE)
  expect_equal(sum(grepl(s, mo$report, fixed = TRUE)), 1)
  p <- test_paper("We ran a study.")
  p$info$data_availability <- "Data are available from the authors on request."
  mo <- module_run(p, "open_practices")
  expect_equal(mo$traffic_light, "red")
  expect_equal(sum(grepl("Data are available from the authors on request.", mo$report, fixed = TRUE)), 1)

  # a link to the code or a preprint is not one to the data
  mo <- statement("Readers may access the code for the analytical routines on OSF (https://osf.io/axrtv/).",
                  "Data will be made available upon request to the first author.")
  expect_equal(mo$summary_table$data_statement_kind, "on_request")
  expect_false(mo$summary_table$data_open)
  expect_false(statement("Earlier versions of this article were pre-printed at https://osf.io/preprints/psyarxiv/epzgy.")$summary_table$data_open)
  mo <- statement("The data are deidentified.", "Readers can access them, together with the code, at https://osf.io/axrtv/.")
  expect_true(mo$summary_table$data_open)

  # the authors' own deposit of data that came from others
  mo <- statement("Our study uses publicly available data from the ECLS-K:2011 study, and we share the data set we analyzed at the OSF (https://osf.io/brdyt).")
  expect_equal(mo$summary_table$data_statement_kind, "repository")
  mo <- statement("We used publicly available data from the ESS, and we share the analysis code at https://osf.io/brdyt.")
  expect_equal(mo$summary_table$data_statement_kind, "third_party")
})

test_that("open_practices: a repository that is promised or denied is not shared", {
  llm_use(FALSE)
  st <- function(s) module_run(test_paper(s), "open_practices")$summary_table
  for (s in c("Upon acceptance, all data will be deposited in a public repository.",
              "The data will be made available on Zenodo after publication.")) {
    expect_false(st(s)$data_open, info = s)
    expect_equal(st(s)$data_sharing, "later", info = s)
  }
  for (s in c("The analysis scripts will be deposited in a public repository upon acceptance.",
              "The analysis code is not available in a public repository.",
              "The data and the analysis code are not available in a public repository.")) {
    expect_false(st(s)$code_open, info = s)
  }
  # a promised repository is more than "only on request", and the report quotes the promise
  s <- "The anonymised dataset and the analysis code will be deposited in an institutional repository at the time of publication."
  mo <- module_run(test_paper(c("The data will be made available upon reasonable request.", s)), "open_practices")
  expect_equal(mo$traffic_light, "yellow")
  expect_false(mo$summary_table$data_on_request)
  expect_equal(sum(grepl(s, mo$report, fixed = TRUE)), 2)
  # something is there already
  expect_true(st("The data will be available upon acceptance at https://osf.io/hk4yq/.")$data_open)
  expect_true(st("The data are in the Dryad Digital Repository, and the materials will be made available on request.")$data_open)
  expect_true(st("The analysis code is available on GitHub, but the stimuli cannot be shared.")$code_open)
  expect_true(st("The data are not available in a public repository, but the analysis code is available on GitHub.")$code_open)
  for (s in c("Not only the code but also the data are available in a public repository.",
              "The data can be found in Zenodo; the scripts will be shared on GitHub.",
              "We deposited the data in Zenodo, which will be available upon acceptance.")) {
    expect_true(st(s)$data_open, info = s)
  }
})

test_that("open_practices: 'not formally preregistered' is no preregistration", {
  prereg <- function(s) module_run(test_paper(s), "open_practices")$summary_table$prereg_open
  expect_false(prereg("The hypotheses were not formally preregistered but were uploaded to OSF (https://osf.io/4u3sm)."))
  expect_false(prereg("This study was neither preregistered nor funded; see https://osf.io/hk4yq/."))
  expect_false(prereg("The study has not been preregistered; see https://osf.io/hk4yq/."))
  expect_true(prereg("We did not deviate from the preregistered plans (https://osf.io/hk4yq/)."))
})

test_that("open_practices: two ordinary words are not the CRediT taxonomy", {
  credit <- function(s) {
    p <- test_paper(c("We ran a study.", s))
    p$text$section_id <- 1:2
    p$section <- dplyr::tibble(section_id = 1:2, header = c("Method", "Author contributions"), parent_section_id = NA_integer_,
                               section_type = c("method", "author_contributions"), classification_score = 0)
    module_run(p, "open_practices")$summary_table$contributions_credit
  }
  expect_false(credit("Conception and design: A. Bo. Development of methodology: C. Dy. Study supervision: G. Ha."))
  expect_true(credit("A.B.: Conceptualization, Methodology. C.D.: Software, Supervision."))
})

test_that("open_practices keeps external repository links in paper$supplement instead of stripping them", {
  # OSF/Zenodo link in data_availability ALSO listed in supplement[].url/doi
  p <- test_paper("We ran a study.")
  p$info$doi <- "10.1234/article.2026.1"
  p$info$data_availability <- "All data are available at https://zenodo.org/records/999."
  p$supplement <- data.frame(
    supplement_id = 1L, label = "S1", text_id = NA_integer_,
    caption = NA_character_, doi = "10.5281/zenodo.999",
    url = "https://zenodo.org/records/999",
    file_name = "README.pdf", media_type = "application/pdf",
    stringsAsFactors = FALSE
  )
  mo <- module_run(p, "open_practices")
  expect_equal(mo$summary_table$data_statement_kind, "repository")
  expect_true(mo$summary_table$data_open)

  # A non-data PDF appendix hosted on Figshare in supplement[] does NOT trigger data_open on its own
  p_doc <- test_paper("We ran a study.")
  p_doc$info$doi <- "10.1234/article.2026.2"
  p_doc$supplement <- data.frame(
    supplement_id = 1L, label = "S1 Appendix", text_id = NA_integer_,
    caption = "Supplementary tables.", doi = "10.6084/m9.figshare.12345",
    url = "https://figshare.com/articles/dataset/12345",
    file_name = "S1_Appendix.pdf", media_type = "application/pdf",
    stringsAsFactors = FALSE
  )
  mo_doc <- module_run(p_doc, "open_practices")
  expect_false(mo_doc$summary_table$data_open)

  # An explicit on_request statement is NOT overridden by supplement[].url
  p_req <- test_paper("We ran a study.")
  p_req$info$doi <- "10.1234/article.2026.3"
  p_req$info$data_availability <- "Data are available from the corresponding author on reasonable request."
  p_req$supplement <- data.frame(
    supplement_id = 1L, label = "Supplementary Data 1", text_id = NA_integer_,
    caption = NA_character_, doi = "10.17605/osf.io/abcde",
    url = "https://osf.io/abcde", file_name = "data.csv",
    media_type = "text/csv", stringsAsFactors = FALSE
  )
  mo_req <- module_run(p_req, "open_practices")
  expect_equal(mo_req$summary_table$data_statement_kind, "on_request")
  expect_false(mo_req$summary_table$data_open)
  expect_equal(mo_req$traffic_light, "red")
})
