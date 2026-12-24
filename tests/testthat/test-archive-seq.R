test_that("seq_archive_links finds sequence and expression archive deposits (#660)", {
  p <- test_paper(text = c(
    "RNA-seq data are deposited in GEO (GSE149523) and the SRA (PRJNA770129, SRR16287660).",
    "The single nucleus reads are deposited (SRR7416431 to SRR7416438).",
    "Data are in ArrayExpress under E-MTAB-6487; see E-ISSN 1234-5678.",
    "All reads were deposited in the DDBJ Sequence Read Archive (DRA007363).",
    "We analysed 20 participants."))
  l <- seq_archive_links(p)
  expect_setequal(paste(l$accession, l$repo_type),
                  c("GSE149523 geo", "PRJNA770129 ena", "SRR7416431 ena", "E-MTAB-6487 arrayexpress", "DRA007363 ena"))
  expect_equal(l$href[l$accession == "GSE149523"], "https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523")
  # a run in a sentence that names its study is not a deposit of its own
  expect_false("SRR16287660" %in% l$accession)
  # an accession is found in its sentence (the link itself is not written there)
  expect_equal(.own_needle("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523"), "gse149523")
  expect_equal(.own_needle("https://osf.io/abcde"), .own_core("https://osf.io/abcde"))
  expect_equal(nrow(seq_archive_links(test_paper(text = "No accession here."))), 0)
  # a paper naming many accessions keeps those in depositing sentences first
  many <- test_paper(text = c(paste("We reanalysed", paste0("GSE", 1001:1030, collapse = ", "), "."),
                              "Our data have been deposited in GEO (GSE999999)."))
  m <- seq_archive_links(many, max_n = 5)
  expect_equal(nrow(m), 5)
  expect_true("GSE999999" %in% m$accession)
})

test_that("an archive record's institute counts as authorship only without people (#660)", {
  aff <- c("Department of Biology, Michigan State University, East Lansing",
           "Fundacion para el Fomento de la Investigacion Sanitaria y Biomedica (FISABIO), Valencia")
  expect_true(.own_org_match("Michigan State University", aff))
  expect_true(.own_org_match("FISABIO", aff))
  expect_false(.own_org_match("University of Groningen", aff))
  expect_true(is.na(.own_org_match("SUB14660361", aff)))
  expect_true(is.na(.own_org_match("Michigan State University", character(0))))

  pf <- list(title = "Host genotype controls ecological change in the leaf fungal microbiome",
             doi = "10.1371/journal.pbio.0000001", family = c("Vanwallendael", "Lowry"),
             full = c("Acer Vanwallendael", "David Lowry"), orcids = character(0),
             affiliations = "Department of Plant Biology, Michigan State University, East Lansing",
             year = 2022, date = as.Date("2022-07-01"), abstract = "")
  own <- function(...) .repo_ownership(data.frame(..., stringsAsFactors = FALSE), pf)
  # deposited, by the authors' institute: the paper's own
  x <- own(source = "text", repo_url = "https://www.ebi.ac.uk/ena/browser/view/PRJNA717293", repo_type = "ena",
           context = "Raw sequence data are available in the Sequence Read Archive as BioProject PRJNA717293.",
           dep_type = "Dataset", dep_org = "Michigan State University", dep_date = "2021-05-10")
  expect_equal(x$ownership, "own_this")
  # taken from elsewhere, and only the institute is shared: others'
  y <- own(source = "text", repo_url = "https://www.ebi.ac.uk/ena/browser/view/PRJEB14199", repo_type = "ena",
           context = "Additional sequences derived from other publications are deposited in the ENA (PRJEB14199).",
           dep_type = "Dataset", dep_org = "Michigan State University", dep_date = "2021-05-10")
  expect_equal(y$ownership_group, "others")
  # a record with people: they decide, not the institute it shares with the paper
  z <- own(source = "text", repo_url = "https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE157827", repo_type = "geo",
           context = "The single-nucleus data were downloaded from GEO (GSE157827).",
           dep_type = "Dataset", dep_org = "Michigan State University", dep_creators = "Nancy Ip; Shun-Fat Lau",
           dep_date = "2020-09-11")
  expect_equal(z$ownership, "others_data")
})

test_that("seq_archive_info reads GEO, ENA and ArrayExpress records (#660)", {
  skip_if_not(online("www.ebi.ac.uk"))
  skip_if_not(online("www.ncbi.nlm.nih.gov"))
  skip_on_cran()
  i <- seq_archive_info(c("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523",
                          "https://www.ebi.ac.uk/ena/browser/view/PRJNA770129",
                          "https://www.ebi.ac.uk/ena/browser/view/SRR7416431",
                          "https://www.ebi.ac.uk/biostudies/arrayexpress/studies/E-MTAB-6487"))
  # an archive that did not answer during the run is not a fault here
  skip_if(any(i$error %in% "unreachable"), "an archive did not answer")
  expect_true(all(is.na(i$error)))
  expect_match(i$creators[1], "Walser", fixed = TRUE)
  expect_match(i$related[1], "IsSupplementTo:10.1371/journal.pbio.3001317", fixed = TRUE)
  expect_match(i$organisation[2], "National Institute of Biological Sciences", fixed = TRUE)
  expect_equal(i$study[3], "PRJNA477348")
  expect_match(i$creators[4], "Naldini", fixed = TRUE)
})

test_that("repo_check lists the authors' own archive deposits and does not check them (#660)", {
  skip_if_not(online("www.ebi.ac.uk"))
  skip_if_not(online("www.ncbi.nlm.nih.gov"))
  skip_on_cran()
  p <- test_paper(text = "All RNA-seq raw data generated in this study have been deposited to NCBI under BioProject ID PRJNA770129.")
  mo <- module_run(p, "repo_check")
  # an archive that did not answer during the run is not a fault here: the
  # deposit is then listed without its title and run count
  rep <- paste(unlist(mo$report), collapse = "\n")
  skip_if(!grepl("runs", rep, fixed = TRUE), "the archive did not answer")
  expect_equal(mo$summary_table$archive_own_n, 1L)
  expect_equal(mo$summary_table$repo_n, 0L)
  expect_equal(mo$traffic_light, "na")
  expect_match(rep, "#### Sequence and expression archives", fixed = TRUE)
  expect_match(rep, "67 runs", fixed = TRUE)
  expect_no_match(rep, "without READMEs", fixed = TRUE)
  # nothing of it in the file table the other modules read
  expect_false(any(grepl("PRJNA770129", mo$table$repo_url %||% character(0))))
})

test_that("code_check names the archive deposit when files the code reads are missing (#660)", {
  skip_if_not(online("www.ebi.ac.uk"))
  skip_if_not(online("www.ncbi.nlm.nih.gov"))
  skip_on_cran()
  p <- test_paper(text = "All RNA-seq raw data generated in this study have been deposited to NCBI under BioProject ID PRJNA770129.")
  mo <- module_run(p, "code_check", local_path = test_path("fixtures", "code_files"))
  rep <- paste(unlist(mo$report), collapse = " ")
  expect_match(rep, "The paper deposited raw data in SRA / BioProject: PRJNA770129. If some of these files",
               fixed = TRUE)
  # without an archive deposit, no such sentence
  q <- module_run(test_paper(), "code_check", local_path = test_path("fixtures", "code_files"))
  expect_no_match(paste(unlist(q$report), collapse = " "), "deposited raw data", fixed = TRUE)
})

test_that("a record whose archive did not answer is 'unreachable', not 'unfound'", {
  # GEO answered with a server error: the deposit may well exist
  local_mocked_bindings(req_perform = function(req, ...) httr2::response(status_code = 503),
                        .package = "httr2")
  got <- .seq_fetch("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE1")
  expect_null(got$text)
  expect_true(got$unreachable)
  i <- seq_archive_info(c("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523",
                          "https://www.ebi.ac.uk/ena/browser/view/PRJNA770129",
                          "https://www.ebi.ac.uk/biostudies/arrayexpress/studies/E-MTAB-6487"))
  expect_equal(i$error, rep("unreachable", 3))

  # no answer at all (no connection or a time-out)
  local_mocked_bindings(req_perform = function(req, ...) stop("Timeout was reached"),
                        .package = "httr2")
  expect_true(.seq_fetch("https://www.ebi.ac.uk/x")$unreachable)

  # the archive refused the request (#541)
  status <- 403L
  local_mocked_bindings(req_perform = function(req, ...) httr2::response(status_code = status),
                        .package = "httr2")
  for (status in c(401L, 403L, 406L, 429L, 451L))
    expect_true(.seq_fetch("https://www.ebi.ac.uk/x")$unreachable, label = status)
  # no such record
  for (status in c(204L, 400L, 410L))
    expect_false(.seq_fetch("https://www.ebi.ac.uk/x")$unreachable, label = status)

  # the archive answered that it has no such record
  local_mocked_bindings(req_perform = function(req, ...) httr2::response(status_code = 404),
                        .package = "httr2")
  expect_false(.seq_fetch("https://www.ebi.ac.uk/x")$unreachable)
  i <- seq_archive_info("https://www.ebi.ac.uk/biostudies/arrayexpress/studies/E-MTAB-6487")
  expect_equal(i$error, "unfound")
})

test_that("sequence archive records: second title source, one-word names, no samples, empty fields (A2-5)", {
  # (a) an ArrayExpress title given only among the study's own attributes
  j <- list(attributes = list(list(name = "Title", value = "Top level title"),
                              list(name = "ReleaseDate", value = "2020-01-02")),
            section = list(attributes = list(), subsections = list()))
  local_mocked_bindings(.seq_fetch = function(url) list(
    text = as.character(jsonlite::toJSON(j, auto_unbox = TRUE)), unreachable = FALSE))
  x <- .seq_arrayexpress_info("https://www.ebi.ac.uk/biostudies/arrayexpress/studies/E-MTAB-6487")
  expect_equal(x$title, "Top level title")
  expect_equal(x$publication_date, "2020-01-02")

  # (b) a contributor of one word is written once; (d) no institute and no
  # summary give NA, as the other archives do; (c) no sample is 0 samples
  txt <- paste0("^SERIES = GSE149523\n!Series_title = A title\n",
                "!Series_contributor = Manish,V,Bais\n!Series_contributor = Consortium\n")
  local_mocked_bindings(.seq_fetch = function(url) list(text = txt, unreachable = FALSE),
                        .seq_get = function(url) if (grepl("ftp", url)) NULL else txt,
                        .seq_geo_suppl_bytes = function(acc) NA_real_)
  x <- .seq_geo_info("https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523")
  expect_equal(x$creators, "Manish Bais; Consortium")
  expect_true(is.na(x$organisation))
  expect_true(is.na(x$description))
  expect_equal(seq_archive_size(x)$units, 0)
})

test_that("seq_archive_size keeps the other sizes when one ENA answer cannot be read (E-10)", {
  info <- data.frame(
    seq_url = c("https://www.ebi.ac.uk/ena/browser/view/PRJNA000001",
                "https://www.ebi.ac.uk/ena/browser/view/PRJNA000002",
                "https://www.ebi.ac.uk/ena/browser/view/PRJNA000003",
                "https://www.ebi.ac.uk/ena/browser/view/PRJNA770129",
                "https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE149523"),
    accession = c("PRJNA000001", "PRJNA000002", "PRJNA000003", "PRJNA770129", "GSE149523"),
    repo_type = c("ena", "ena", "ena", "ena", "geo"),
    study = c(NA, NA, NA, "PRJNA770129", NA))
  header <- "run_accession\tfastq_bytes\tsubmitted_bytes\n"
  answer <- function(body) httr2::response(status_code = 200, body = charToRaw(body))
  local_mocked_bindings(req_perform = function(req, ...) {
    u <- req$url
    # an empty answer, a file report without runs, a message instead of a report
    if (grepl("PRJNA000001", u)) return(httr2::response(status_code = 200, body = raw(0)))
    if (grepl("PRJNA000002", u)) return(answer(header))
    if (grepl("PRJNA000003", u)) return(answer('[{"message":"No results."}]'))
    if (grepl("PRJNA770129", u)) return(answer(paste0(header, "SRR1\t100;200\t\nSRR2\t\t300\n")))
    if (grepl("ftp.ncbi", u)) return(answer("<a>x</a> 2020-01-01 10:00  550K\n"))
    if (grepl("GSE149523", u)) return(answer("^SERIES = GSE149523\n!Series_sample_id = GSM1\n!Series_sample_id = GSM2\n"))
    httr2::response(status_code = 404)
  }, .package = "httr2")

  expect_null(.seq_fetch("https://www.ebi.ac.uk/ena/portal/api/filereport?accession=PRJNA000001")$text)
  s <- seq_archive_size(info)
  expect_equal(s$seq_url, info$seq_url)
  expect_equal(s$units, c(NA, 0L, NA, 2L, 2L))
  expect_equal(s$unit, c(NA, "runs", NA, "runs", "samples"))
  expect_equal(s$bytes, c(NA, 0, NA, 600, 550000))

  # any other error in one record: NA for that record alone
  local_mocked_bindings(.seq_geo_suppl_bytes = function(acc) stop("an unreadable listing"))
  s <- seq_archive_size(info)
  expect_equal(s$units, c(NA, 0L, NA, 2L, NA))
  expect_equal(s$bytes, c(NA, 0, NA, 600, NA))
})
