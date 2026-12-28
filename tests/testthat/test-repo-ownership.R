# Whose deposit is each link? (#634; R/repo-ownership.R). Offline: every
# test builds the link's text and the deposit's record by hand.

pf <- list(title = "Memory for faces in older adults and their caregivers",
           doi = "10.1234/abcd.5678", family = c("Smith", "Wonder", "Okafor"),
           full = c("Anna Smith", "Ben Wonder", "Chidi Okafor"),
           orcids = "0000-0002-1825-0097",
           affiliations = c("Allen Institute for Neural Dynamics", "University of Glasgow"),
           year = 2023, date = as.Date("2023-07-01"), abstract = "")

own1 <- function(...) .repo_ownership(data.frame(..., stringsAsFactors = FALSE), pf)

test_that("a preprint server's record is a publication, whatever the sentence says (#634)", {
  x <- own1(source = "reference", repo_url = "osf.io/v7xpg", repo_type = "osf",
            ref_text = "Beffara, B. (2019). A blind protocol for sequential analyses. PsyArXiv. https://doi.org/10.31234/osf.io/v7xpg",
            citing = "We used custom-written scripts (Beffara, 2019).")
  expect_equal(x$ownership, "not_data")
  expect_equal(x$ownership_group, "not_data")
  expect_true(.own_preprint_link("osf.io/v7xpg", x$ref_text))
  expect_true(.own_preprint_link("https://doi.org/10.1101/2020.01.01.123456"))
  expect_false(.own_preprint_link("https://osf.io/abcde", "Smith (2020). Data. OSF."))
})

test_that("a deposit that names the paper's DOI is the paper's own (#634)", {
  x <- own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.1", repo_type = "zenodo",
            context = "Data are at https://doi.org/10.5281/zenodo.1.",
            dep_related = "isSupplementTo:https://doi.org/10.1234/abcd.5678", listed = TRUE, n_files = 4)
  expect_equal(x$ownership, "own_this")
})

test_that("a deposit of another paper, by others, is others' data (#634)", {
  x <- own1(source = "text", repo_url = "https://doi.org/10.5061/dryad.x", repo_type = "dryad",
            context = "We reanalysed the data of a published study (https://doi.org/10.5061/dryad.x).",
            dep_creators = "Maria Garcia; Tom Lee", dep_related = "primary_article:https://doi.org/10.9999/other.1",
            dep_type = "Dataset", listed = TRUE, n_files = 5, has_data = TRUE)
  expect_equal(x$ownership, "others_data")
  expect_equal(x$ownership_group, "others")
})

test_that("a widely used tool by others is others' code; one under the authors' lab account is theirs (#634)", {
  x <- own1(source = "text", repo_url = "https://github.com/crsh/papaja", repo_type = "github",
            context = "Analyses used papaja (https://github.com/crsh/papaja).", gh_stars = "400", listed = TRUE, n_files = 50)
  expect_equal(x$ownership, "others_code")
  y <- own1(source = "text", repo_url = "https://github.com/WonderLab/facemem", repo_type = "github",
            context = "Code is at https://github.com/WonderLab/facemem.", gh_stars = "400", listed = TRUE, n_files = 5)
  expect_equal(y$ownership_group, "own")
  z <- own1(source = "text", repo_url = "https://github.com/AllenNeuralDynamics/voxel", repo_type = "github",
            context = "Hardware was controlled with a library (https://github.com/AllenNeuralDynamics/voxel).",
            gh_stars = "400", listed = TRUE, n_files = 50)
  expect_equal(z$ownership_group, "own")
})

test_that("data 'available from' the cited reference's creator are that creator's (#634)", {
  x <- own1(source = "reference", repo_url = "https://doi.org/10.5281/zenodo.2", repo_type = "zenodo",
            ref_text = "Robert Koch-Institut. 7-Tage-Inzidenz der COVID-19-Faelle. Zenodo https://doi.org/10.5281/zenodo.2 (2024).",
            ref_year = "2024", citing = "The incidence data are available from the Robert Koch Institute [26].",
            dep_creators = "Robert Koch-Institut", dep_type = "Dataset", dep_date = "2024-08-01", listed = TRUE, n_files = 4)
  expect_equal(x$ownership, "others_data")
  # the same sentence without naming the source is the paper's own statement
  y <- own1(source = "reference", repo_url = "https://doi.org/10.5281/zenodo.3", repo_type = "zenodo",
            ref_text = "Smith, A. Data for: memory for faces. Zenodo https://doi.org/10.5281/zenodo.3 (2023).",
            ref_authors = "Smith, A", ref_year = "2023", citing = "All data are available on Zenodo [12].",
            dep_type = "Dataset", listed = TRUE, n_files = 4)
  expect_equal(y$ownership, "own_this")
})

test_that("a paper without a title or DOI can be classified (#634)", {
  # repo_check looks up reference deposits through a paper of links only,
  # whose info table has no rows
  p <- paper("p1")
  p$info <- data.frame(title = character(0), doi = character(0))
  f <- .own_paper_facts(p)
  expect_true(is.na(f$title))
  expect_true(is.na(f$doi))
  x <- .repo_ownership(data.frame(source = "text", repo_url = "https://doi.org/10.5281/zenodo.1",
                                  repo_type = "zenodo", context = "Data are on Zenodo.",
                                  dep_related = "isSupplementTo:10.1/x"), f)
  expect_equal(x$ownership_group, "own")
})

test_that("an empty table gets the ownership columns (#634)", {
  x <- .repo_ownership(data.frame(source = character(0), repo_url = character(0), repo_type = character(0)), pf)
  expect_true(all(c("ownership", "ownership_group", "ownership_reason") %in% names(x)))
  expect_equal(nrow(x), 0)
})

test_that(".own_dep_type reads every host's record type alike (#634)", {
  expect_equal(.own_dep_type(c("zenodo", "zenodo", "zenodo", "figshare", "figshare", "dryad", "github"),
                             c("publication", "software", "dataset", "journal contribution", "dataset", NA, NA),
                             c("preprint", NA, NA, NA, NA, NA, NA)),
               c("Preprint", "Software", "Dataset", "JournalArticle", "Dataset", "Dataset", NA))
})

test_that(".meta_related writes a deposit's related works as relation:identifier (#634)", {
  expect_equal(.meta_related(list(list(relation = "isSupplementTo", identifier = "10.1/a"),
                                  list(relation = "cites", identifier = "")), "relation", "identifier"),
               "isSupplementTo:10.1/a")
  expect_true(is.na(.meta_related(NULL, "relation", "identifier")))
})

test_that(".own_facts counts a deposit's files and reads its record (#634)", {
  links <- data.frame(paper_id = "p1", repo_url = c("https://osf.io/abcde", "https://github.com/a/b"),
                      repo_type = c("osf", "github"))
  meta <- data.frame(repo_url = "https://github.com/a/b", title = "a/b", creators = "a",
                     published = "2020-01-02", stars = 3L, forks = 0L, readme = "# b\ninstall.packages('b')")
  files <- data.frame(repo_url = "https://github.com/a/b", file_name = c("DESCRIPTION", "x.R"),
                      file_path = c("DESCRIPTION", "R/x.R"), data_type = c("other", "code"))
  od <- data.frame(repo_url = "https://osf.io/abcde", title = "Faces", category = "project",
                   osf_type = "nodes", creators = "Anna Smith", published = "2022-05-01")
  p <- paper("p1")
  x <- .own_facts(p, links, meta, files, od)
  expect_equal(x$n_files, c(0L, 2L))
  expect_equal(x$pkg_layout, c(FALSE, TRUE))
  expect_equal(x$has_code, c(FALSE, TRUE))
  expect_equal(x$osf_contributors, c("Anna Smith", NA))
  # a code host's owner is not counted as the deposit's creators
  expect_true(is.na(x$dep_creators[2]))
  expect_equal(x$dep_date, c("2022-05-01", "2020-01-02"))
})

test_that(".repo_readme_from_listing reads the top-level README, README.md first (#634)", {
  asked <- character(0)
  local_mocked_bindings(.repo_readme_text = function(url, n = 20000) { asked <<- c(asked, url); "text" })
  files <- data.frame(path = c("docs/README.md", "README.txt", "README.md", "R/x.R"),
                      download_url = c("u/docs", "u/txt", "u/md", "u/x"))
  expect_equal(.repo_readme_from_listing(files), "text")
  expect_equal(asked, "u/md")
  # GitLab's listing has the same columns; a repository without a README,
  # or without a listing, asks nothing
  expect_true(is.na(.repo_readme_from_listing(files[c(1, 4), ])))
  expect_true(is.na(.repo_readme_from_listing(NULL)))
  expect_equal(asked, "u/md")
})

test_that("a README that is not UTF-8 is read, not an error (medrxiv_metacheck#8)", {
  # "Code by M<fc>ller" in Latin-1: marked as UTF-8, substr() stopped with
  # "invalid multibyte string" and repo_check with it
  latin1 <- c(charToRaw("Code by M"), as.raw(0xfc), charToRaw("ller"))
  s <- .repo_readme_utf8(latin1)
  expect_true(validUTF8(s))
  expect_equal(s, "Code by M\u00fcller")
  expect_equal(substr(s, 1, 5), "Code ")
  # UTF-8 stays as it is
  utf8 <- c(charToRaw("Code by M"), as.raw(c(0xc3, 0xbc)), charToRaw("ller"))
  expect_equal(.repo_readme_utf8(utf8), "Code by M\u00fcller")
  # UTF-8 cut in the middle of its last character: that character is
  # dropped, and the rest is not read as Latin-1
  cut <- c(charToRaw("M"), as.raw(c(0xc3, 0xbc)), charToRaw("ller "), as.raw(0xc3))
  expect_equal(.repo_readme_utf8(cut, cut = TRUE), "M\u00fcller ")
  expect_true(validUTF8(.repo_readme_utf8(cut)))
  expect_equal(.repo_readme_utf8(raw(0)), "")
})

test_that(".own_reference_links finds deposits cited only in the reference list (#634)", {
  p <- paper("p1")
  p$text <- data.frame(
    text = c("We used the data of Lee (2020).", "Our code is at https://github.com/a/b.",
             "Lee, T. (2020). Survey data. Zenodo. https://doi.org/10.5281/zenodo.123"),
    text_id = 1:3, paragraph_id = 1:3, section_id = c(1L, 1L, 2L), paper_id = "p1")
  p$section <- data.frame(section_id = 1:2, header = c("Methods", "References"),
                          section_type = c("method", "references"))
  p$bib <- data.frame(bib_id = "b1", authors = "Lee, T", year = "2020", title = "Survey data",
                      doi = NA_character_, text_id = 3L)
  p$xref <- data.frame(xref_id = "b1", xref_type = "bibr", contents = "Lee (2020)", text_id = 1L)
  r <- .own_reference_links(p, exclude = "https://github.com/a/b")
  expect_equal(nrow(r), 1)
  expect_equal(r$repo_type, "zenodo")
  expect_equal(r$citing, "We used the data of Lee (2020).")
  expect_equal(r$ref_authors, "Lee, T")
})

test_that("a deposit's DOI written in a reference and given as its link is one deposit (#644)", {
  expect_equal(.own_key(c("10.6084/m9.figshare.29094266", "https://doi.org/10.6084/M9.figshare.29094266",
                          "doi.org/10.6084/m9.figshare.29094266/")),
               rep(.own_key("10.6084/m9.figshare.29094266"), 3))
  expect_false(.own_key("10.6084/m9.figshare.29094266") == .own_key("10.6084/m9.figshare.c.8754103"))
  p <- paper("p1")
  p$text <- data.frame(
    text = c("All scripts are available from Figshare [74].",
             "Yang S. 2025 IGPC. Figshare. (doi:10.6084/m9.figshare.29094266)"),
    text_id = 1:2, paragraph_id = 1:2, section_id = c(1L, 2L), paper_id = "p1")
  p$section <- data.frame(section_id = 1:2, header = c("Data accessibility", "References"),
                          section_type = c("availability", "references"))
  p$bib <- data.frame(bib_id = "b74", authors = "Yang, S", year = "2025", title = "",
                      doi = "10.6084/m9.figshare.29094266", text_id = 2L)
  p$xref <- data.frame(xref_id = "b74", xref_type = "bibr", contents = "[74]", text_id = 1L)
  r <- .own_reference_links(p)
  expect_equal(r$repo_url, "https://doi.org/10.6084/m9.figshare.29094266")
  # the lookup's record, under either form, marks the same row
  out <- own1(source = "reference", repo_url = r$repo_url, repo_type = "figshare",
              context = NA_character_)
  expect_equal(.own_mark_publications(out, "10.6084/m9.figshare.29094266")$ownership, "not_data")
})

test_that(".own_dep_type reads InvenioRDM's combined types (#634, #636)", {
  expect_equal(.own_dep_type(c("zenodo", "zenodo", "zenodo"), c("publication-article", "dataset", "image-figure")),
               c("JournalArticle", "Dataset", "Image"))
})

test_that("a link repo_check ignored as a publication is not a deposit (#634, #637)", {
  out <- own1(source = c("text", "text"), repo_url = c("https://repo.example/handle/1/2", "https://osf.io/abcde"),
              repo_type = c("dspace7", "osf"), context = c("Our earlier paper.", "Data are at osf.io/abcde."))
  m <- .own_mark_publications(out, "https://repo.example/handle/1/2")
  expect_equal(m$ownership, c("not_data", out$ownership[2]))
  expect_equal(m$ownership_reason[1], .own_pub_reason)
  expect_equal(.own_mark_publications(out, character(0)), out)
})

test_that(".own_reference_links finds deposits with repo_check's general finders (#636, #637)", local({
  testthat::local_mocked_bindings(.repo_doi_records = function(doi) data.frame(
    doi = tolower(doi), url = "https://datacompass.lshtm.ac.uk/id/eprint/409", resource_type = "Dataset", in_datacite = TRUE))
  p <- paper("p1")
  p$text <- data.frame(
    text = c("We used survey data (Lee, 2020).",
             "Lee, T. (2020). Survey data. LSHTM Data Compass. https://doi.org/10.17037/DATA.174"),
    text_id = 1:2, paragraph_id = 1:2, section_id = c(1L, 2L), paper_id = "p1")
  p$section <- data.frame(section_id = 1:2, header = c("Methods", "References"), section_type = c("method", "references"))
  p$bib <- data.frame(bib_id = "b1", authors = "Lee, T", year = "2020", title = "Survey data", doi = NA_character_, text_id = 2L)
  p$xref <- data.frame(xref_id = "b1", xref_type = "bibr", contents = "Lee, 2020", text_id = 1L)
  r <- .own_reference_links(p)
  expect_equal(r$repo_type, "reshare")
  expect_equal(r$repo_url, "https://datacompass.lshtm.ac.uk/id/eprint/409")
}))

test_that("a reference whose link gave nothing is a publication only without a deposit's marks (#634)", {
  # written as a deposit (a repository's name, a version): its authors decide
  x <- own1(source = "reference", repo_url = "https://github.com/smithlab/facetool", repo_type = "github",
            ref_text = "Smith, A. & Lee, T. Facetool: a platform for face stimuli. GitHub repository, smithlab/facetool: v0.0.1 (2023).",
            ref_authors = "Smith, A; Lee, T", ref_year = "2023")
  expect_equal(x$ownership_group, "own")
  y <- own1(source = "reference", repo_url = "https://swh.example/x", repo_type = "ckan",
            ref_text = "Smith, A. 2023. Macroeco. swh:1:rev:3d0e. Software Heritage.",
            ref_authors = "Smith, A", ref_year = "2023")
  expect_equal(y$ownership_group, "own")
  # an article's reference without such a mark is still a publication
  z <- own1(source = "reference", repo_url = "https://data.example.org/dataset/x", repo_type = "ckan",
            ref_text = "Smith, A. (2023). Faces in memory. Journal of Memory, 12(3), 45-60.",
            ref_authors = "Smith, A", ref_year = "2023")
  expect_equal(z$ownership, "not_data")
  # the link itself is no mark: every OSF link names the OSF (osf.io/5qkm3,
  # a preprint's file)
  w <- own1(source = "reference", repo_url = "https://osf.io/5qkm3", repo_type = "osf",
            ref_text = "Smith, A. (2018). Word segmentation from text. Preprint. Retrieved from https://osf.io/5qkm3/",
            ref_authors = "Smith, A", ref_year = "2018")
  expect_equal(w$ownership, "not_data")
  # an OSF project is a deposit whatever its category (osf.io/4g7fv,
  # "instrumentation")
  v <- own1(source = "reference", repo_url = "https://osf.io/4g7fv", repo_type = "osf",
            ref_text = "Smith, A. (2016). Competitive reaction time task. https://doi.org/10.17605/OSF.IO/4G7FV",
            ref_authors = "Smith, A", ref_year = "2016", osf_type = "nodes", osf_category = "instrumentation")
  expect_equal(v$ownership_group, "own")
})

test_that("the paper's own data statement in the reference list: 'data is located in' (#634)", {
  x <- own1(source = "reference", repo_url = "https://doi.org/10.5061/dryad.abc", repo_type = "dryad",
            ref_text = "data is located in a permanent Dryad repository https://doi.org/10.5061/dryad.abc.",
            dep_type = "Dataset", listed = FALSE, n_files = 0)
  expect_equal(x$ownership, "own_this")
  expect_equal(x$ownership_reason, "the reference is the paper's own data statement")
})

test_that("the name a GitHub account gives itself settles whose repository it is (#634)", {
  old <- list(source = "text", repo_url = "https://github.com/AnWier/nanotool", repo_type = "github",
              context = "See more information in https://github.com/AnWier/nanotool.",
              dep_date = "2018-01-01", listed = TRUE, n_files = 40, has_code = TRUE)
  # an account login that names no author: an old repository by others
  expect_equal(do.call(own1, old)$ownership, "others_code")
  # the account's name is a paper author's
  expect_equal(do.call(own1, c(old, gh_owner_name = "Ben Wonder"))$ownership, "own_earlier_code")
  # or a lab named after paper authors
  expect_equal(do.call(own1, c(old, gh_owner_name = "Smith & Okafor Computational Lab"))$ownership_group, "own")
  # a name that is no author's leaves it others'
  expect_equal(do.call(own1, c(old, gh_owner_name = "Maria Garcia"))$ownership, "others_code")
})

test_that(".github_owner_names asks once per account, and keeps no failed answer (#634)", local({
  rm(list = ls(.github_owner_memo), envir = .github_owner_memo)
  withr::defer(rm(list = ls(.github_owner_memo), envir = .github_owner_memo))
  asked <- character(0)
  local_mocked_bindings(req_perform = function(req, ...) {
    asked <<- c(asked, req$url)
    status <- if (grepl("down", req$url)) 503L else if (grepl("gone", req$url)) 404L else 200L
    body <- if (grepl("nameless", req$url)) '{"login":"nameless","name":null}' else '{"login":"x","name":"Anna Wierczeiko"}'
    httr2::response(status_code = status, url = req$url, headers = list(`Content-Type` = "application/json"),
                    body = charToRaw(body))
  }, .package = "httr2")
  got <- .github_owner_names(c("AnWiercze", "anwiercze", NA, "nameless", "gone", "down"))
  expect_equal(got, c("Anna Wierczeiko", "Anna Wierczeiko", NA, NA, NA, NA))
  # one request per account (logins are not case sensitive)
  expect_equal(sum(grepl("users/AnWiercze$", asked)), 1)
  expect_false(any(grepl("users/anwiercze$", asked)))
  # a failed request is asked again; a settled answer is not
  .github_owner_names(c("AnWiercze", "gone", "down"))
  expect_equal(sum(grepl("users/down$", asked)), 2)
  expect_equal(sum(grepl("users/gone$", asked)), 1)
}))

test_that(".own_paper_facts takes the authors from the text when the author table is empty (#634)", {
  p <- paper("p1")
  p$info <- data.frame(title = "Selecting fitted models under epistemic uncertainty", doi = NA_character_)
  p$text <- data.frame(
    text = c("Selecting fitted models under epistemic uncertainty Alexandre René 1,2,3 & André Longtin 3, 4, 5 Fitting models to data is important.",
             "Correspondence and requests for materials should be addressed to Maria Okafor.",
             "We thank the reviewers."),
    text_id = 1:3, paragraph_id = 1:3, section_id = 1L, paper_id = "p1")
  pf2 <- .own_paper_facts(p)
  expect_setequal(pf2$family, c("René", "Longtin", "Okafor"))
  expect_setequal(pf2$full, c("Alexandre René", "André Longtin", "Maria Okafor"))
  # no names in the text: none made up
  p$text$text <- c("Selecting fitted models under epistemic uncertainty Fitting models to data is important.",
                   "Correspondence should be addressed to the corresponding author.", "We thank the reviewers.")
  expect_length(.own_paper_facts(p)$family, 0)
})

test_that(".own_reference_links gives a GitHub name written alone its address (#634)", {
  p <- paper("p1")
  p$text <- data.frame(
    text = c("We used Prop3D [1].",
             "Draizen, E. J. Prop3D: a platform for protein structures. GitHub repository, bouralab/Prop3D: v0.0.1 (2024)."),
    text_id = 1:2, paragraph_id = 1:2, section_id = c(1L, 2L), paper_id = "p1")
  p$section <- data.frame(section_id = 1:2, header = c("Methods", "References"), section_type = c("method", "references"))
  p$bib <- data.frame(bib_id = "b1", authors = "Draizen, E J", year = "2024", title = "Prop3D", doi = NA_character_, text_id = 2L)
  p$xref <- data.frame(xref_id = "b1", xref_type = "bibr", contents = "1", text_id = 1L)
  r <- .own_reference_links(p)
  expect_equal(r$repo_url, "https://github.com/bouralab/Prop3D")
  # the same repository linked in the text is not looked up twice
  expect_equal(nrow(.own_reference_links(p, exclude = "http://github.com/bouralab/Prop3D")), 0)
})

test_that("a family name with a particle matches only that family name, as a whole word (#682)", {
  # the examples of the issue: "van" alone, or "lissa" inside a given name
  expect_false(.own_names_author("Marcel A.L.M. van Assen; Melissa Lewis", family = "Van Lissa"))
  expect_false(.own_names_author("Melissa Lewis", family = "Van Lissa"))
  expect_false(.own_names_author("Marcel A.L.M. van Assen", family = "Van Lissa"))
  expect_false(.own_people_author("Marcel A.L.M. van Assen; Melissa Lewis", "Van Lissa"))
  expect_false(.own_people_author("Melissa Lewis", "Van Lissa"))
  # the family name itself, written either way
  expect_true(.own_people_author("Caspar J. van Lissa", "Van Lissa"))
  expect_true(.own_people_author("Van Lissa, C.; Lee, T.", "Van Lissa"))
  # an account name runs the name together
  expect_true(.own_names_author("cjvanlissa", "Van Lissa", inside = TRUE))
  expect_true(.own_names_author("rbmvanaert", "Van Aert", inside = TRUE))
  # Grobid's family name can hold the given name, or noise
  expect_true(.own_people_author("Heene, M.", "Moritz Heene"))
  expect_true(.own_people_author("Hecker, L.", "Hecker -Orcid"))
  expect_true(.own_people_author("Przybylski, A.", "Przybyl- Ski"))
  expect_equal(.own_fam_keys(c("Van 't Veer", "De Bruin", "Van Der")), c("veer", "bruin", "vander"))
  # a double family name matches either part, but not a given name
  expect_true(.own_people_author("Gabriel García Márquez", "García Márquez"))
  expect_true(.own_people_author("García, G.", "García Márquez"))
  expect_false(.own_people_author("García Lopez", "García Márquez"))
  # a family name followed by initials
  expect_true(.own_people_author("Smith AB; Lee C", "Smith"))
  # the OSF's own family names, where it gives them
  expect_false(.own_people_author("Lissa Brown", "Van Lissa", families = "Brown"))
  # a README may run names together, so a name of five letters or more can
  # be part of a word there ("Chang" in "Changes"), which is why only its
  # opening is read; the name an account gives itself is read word by word
  expect_true(.own_names_author("Changes made", "Chang", inside = TRUE))
  expect_false(.own_names_author("Changes made", "Chang"))
  expect_true(is.na(.own_people_author(NA_character_, "Smith")))
})

test_that("an old OSF project with many contributors, none an author, is others' data (#682)", {
  pf2 <- pf
  pf2$family <- c("Hoijtink", "De Bruin", "Duken", "Flores", "Frankenhuis", "Van Lissa")
  pf2$full <- c("Herbert Hoijtink", "Caspar J. Van Lissa")
  pf2$year <- 2025; pf2$date <- as.Date("2025-07-01")
  ten <- paste("Christopher Jon Anderson; Joanna Anderson; Marcel A.L.M. van Assen; Peter Raymond Attridge;",
               "Angela Attwood; Jordan Axt; Molly Babel; Melissa Lewis; Erica Baranski; Michael Barnett-Cowan")
  row <- list(source = "text", repo_url = "https://osf.io/ezcuj", repo_type = "osf",
              context = "The Reproducibility Project (https://osf.io/ezcuj) replicated 100 studies.",
              osf_type = "nodes", osf_category = "project", dep_date = "2012-10-08", dep_creators = ten,
              osf_contributors = ten, listed = TRUE, n_files = 1756, has_data = TRUE, has_code = TRUE)
  rpp <- function(...)
    .repo_ownership(as.data.frame(utils::modifyList(row, list(...)), stringsAsFactors = FALSE), pf2)
  x <- rpp(dep_n_creators = "270",
           dep_creator_families = "Anderson; van Assen; Attridge; Attwood; Axt; Babel; Lewis; Baranski; Barnett-Cowan")
  expect_equal(x$ownership, "others_data")
  expect_equal(x$ownership_reason, "an OSF project more than 5 years older than the paper, without a paper author")
  # a record stored before the OSF's count was kept: the same
  expect_equal(rpp()$ownership, "others_data")
  # a recent project whose list of contributors was cut short: the 10 it
  # names do not show that the authors are not among the others
  y <- rpp(dep_date = "2025-01-01", dep_n_creators = "30",
           context = "Materials are at https://osf.io/ezcuj.")
  expect_equal(y$ownership, "own_this")
  # the whole list, without an author: made by others
  z <- rpp(dep_date = "2025-01-01", dep_n_creators = "10",
           context = "Materials are at https://osf.io/ezcuj.")
  expect_equal(z$ownership, "others_data")
  # an author among the 10 named settles it
  w <- rpp(dep_n_creators = "270", osf_contributors = paste(ten, "; Caspar J. van Lissa"),
           dep_creators = paste(ten, "; Caspar J. van Lissa"))
  expect_equal(w$ownership_group, "own")
})

test_that(".own_facts keeps the OSF's family names and number of contributors (#682)", {
  links <- data.frame(paper_id = "p1", repo_url = "https://osf.io/abcde", repo_type = "osf")
  od <- data.frame(repo_url = "https://osf.io/abcde", title = "Faces", category = "project", osf_type = "nodes",
                   creators = "Anna van Smith", creator_families = "van Smith", n_creators = "12",
                   published = "2022-05-01")
  x <- .own_facts(paper("p1"), links, NULL, NULL, od)
  expect_equal(x$dep_creator_families, "van Smith")
  expect_equal(x$dep_n_creators, "12")
})

test_that("a repository named in the paper's title is the paper's own code (#710)", {
  t <- function(h, title) .own_title_names_repo(h, "github", title)
  expect_true(t("https://github.com/vixen-project/vixen", "ViXeN: An open-source package for managing multimedia data"))
  expect_true(t("https://github.com/duke-malaria-collaboratory/bistro_pipeline", "bistro: An R package for vector bloodmeal identification"))
  expect_true(t("https://github.com/OpenFeeder/mechanics", "The OpenFeeder: A flexible automated RFID feeder"))
  expect_false(t("https://github.com/faircloth-lab/phyluce", "Phylogenomics of birds"))
  expect_false(t("https://github.com/someone/data-analysis", "Data analysis of a bird study"))
  expect_false(.own_title_names_repo("https://doi.org/10.5281/zenodo.1", "zenodo", "Zenodo data"))
  pf <- list(title = "ViXeN: An open-source package for managing multimedia data", doi = "10.1111/2041-210X.12892",
             family = "Ramachandran", full = "Prabhu Ramachandran", orcids = character(0), affiliations = character(0),
             year = 2018, date = as.Date("2018-01-01"), abstract = "")
  o <- .repo_ownership(data.frame(source = "text", repo_url = "https://github.com/vixen-project/vixen", repo_type = "github",
                                  context = "ViXeN is a tool available at https://github.com/vixen-project/vixen.",
                                  dep_date = "2012-01-01", stringsAsFactors = FALSE), pf)
  expect_equal(o$ownership, "own_this")
})

test_that("the authors' repository is judged by its last change, not its creation (#710)", {
  pf <- list(title = "Trait variation across a lineage of plants", doi = "10.1111/1365-2745.12759",
             family = c("Bentlage", "Smith"), full = c("Bastian Bentlage", "Jo Smith"), orcids = character(0),
             affiliations = character(0), year = 2017, date = as.Date("2017-05-01"), abstract = "")
  own <- function(updated) .repo_ownership(data.frame(
    source = "text", repo_url = "https://github.com/bastodian/Dimensions", repo_type = "github",
    context = "The data and pipelines supporting the transcriptomics results are on Github.",
    dep_date = "2012-11-28", dep_updated = updated, gh_owner_name = "Bastian Bentlage", stringsAsFactors = FALSE), pf)
  # changed until October 2016, before the 2017 paper: not earlier work
  expect_equal(own("2016-10-05")$ownership, "own_this")
  # last changed long before the paper, or no last change known: earlier work
  expect_equal(own("2013-01-05")$ownership, "own_earlier_code")
  expect_equal(own(NA)$ownership, "own_earlier_code")
})

test_that(".own_citations reads both forms of a paper's citations", {
  # Grobid's TEI: a "bibr" xref whose xref_id is the bib_id
  old <- list(xref = data.frame(xref_id = c(2L, 0L, 5L), xref_type = c("bibr", "foot", "bibr"),
                                text_id = c(4L, 8L, 9L)))
  expect_equal(.own_citations(old), data.frame(bib_id = c(2L, 5L), text_id = c(4L, 9L)))
  # bibr 12.x (bibr's JSON, publisher XML): a "bib" xref with the bib_id in target_id
  v12 <- list(xref = data.frame(xref_id = 1:3, target_id = c(7L, 1L, NA), xref_type = c("bib", "figure", "bib"),
                                text_id = c(4L, 8L, 9L)))
  expect_equal(.own_citations(v12), data.frame(bib_id = 7L, text_id = 4L))
  expect_equal(nrow(.own_citations(list(xref = NULL))), 0)
})

test_that("every preprint server is known at each place that asks (EdArXiv, SSRN)", {
  # three lists of DOI prefixes differed: a deposit that supplements the
  # paper's own EdArXiv preprint was called another paper's, by others
  x <- own1(source = "text", repo_url = "https://zenodo.org/records/123", repo_type = "zenodo",
            dep_related = c("IsSupplementTo: 10.31234/osf.io/abcde", "IsSupplementTo: 10.35542/osf.io/abcde",
                            "IsSupplementTo: 10.1016/j.cognition.2019.01.001"),
            context = "Data are at zenodo.")
  expect_equal(x$ownership, c("own_this", "own_this", "others_data"))
  # a preprint server's DOI as the link itself is a publication
  expect_true(all(.own_preprint_link(c("https://doi.org/10.35542/osf.io/abcde", "https://doi.org/10.2139/ssrn.1234567",
                                       "https://doi.org/10.20944/preprints202001.0001.v1"))))
  # PsyArXiv's own site gives DOIs without "osf.io"; more preprint servers
  expect_true(all(.own_preprint_link(c("https://doi.org/10.31234/sb2cy_v1", "https://doi.org/10.26434/chemrxiv-2024-abcde",
                                       "https://doi.org/10.31223/X5ABCD", "https://doi.org/10.36227/techrxiv.1234567.v1",
                                       "https://doi.org/10.7287/peerj.preprints.1234v1"))))
  # an OSF address that names the preprint's server or version
  expect_true(all(.own_preprint_link(c("https://osf.io/preprints/psyarxiv/k5qe8_v1/", "osf.io/preprints/osf/abcde",
                                       "https://osf.io/abcde_v2"))))
  expect_false(any(.own_preprint_link(c("https://osf.io/preprints", "https://osf.io/abcde/files/x1y2z"))))
  # a journal article and an OSF project are not preprints
  expect_false(any(.own_preprint_link(c("https://doi.org/10.1016/j.cognition.2019.01.001", "https://doi.org/10.17605/OSF.IO/ABCDE"))))
  # an OSF link whose reference gives the preprint's new form of DOI
  expect_true(.own_preprint_link("https://osf.io/sb2cy", "Smith (2026). A study. PsyArXiv. https://doi.org/10.31234/sb2cy_v1"))
  expect_false(.own_preprint_link("https://osf.io/sb2cy", "Smith (2026). Data. https://doi.org/10.17605/osf.io/sb2cy"))
})

test_that("a README that says it accompanies the paper counts when the first author's family name is short", {
  # "Li", "Wu" and "Xu" are too short to look for in a repository's name; the
  # README's own words were then passed over as well, and the repository was
  # set aside as a tool by others
  short <- function(fam) {
    p <- pf
    p$family <- fam
    .repo_ownership(data.frame(
      source = "text", repo_url = "https://github.com/someone/proj", repo_type = "github",
      readme = "This repository accompanies the paper. Run pip install -r requirements.txt first.",
      context = "See https://github.com/someone/proj."), p)$ownership
  }
  expect_equal(short("Smith"), "own_this")
  expect_equal(short("Li"), "own_this")
  expect_equal(short("Wu"), "own_this")
})

test_that("a GitHub address with capital letters in the host is read like any other", {
  # the repository's name was not found in "https://GitHub.com/...", so the
  # whole address, with the account's name, was searched for the author's name
  x <- own1(source = "text", repo_type = "github", context = "Code is at the link.",
            repo_url = c("https://github.com/smith2023/tools", "https://GitHub.com/smith2023/tools"))
  expect_equal(x$ownership_reason[2], x$ownership_reason[1])
  expect_equal(x$ownership[2], x$ownership[1])
})

test_that(".own_prereg_said finds a sentence that calls a link a preregistration or protocol (#747)", {
  expect_true(.own_prereg_said("The design and analysis of this study were pre-registered (https://osf.io/abcde)."))
  expect_true(.own_prereg_said("The study protocol can be accessed on the Open Science Framework."))
  # data named only as the moment of registering are not shared data
  expect_true(.own_prereg_said("The hypotheses were preregistered prior to data collection: https://osf.io/abcde."))
  # data, code or materials shared there: a deposit
  expect_false(.own_prereg_said("The preregistration, data and analysis code are available at https://osf.io/abcde."))
  expect_false(.own_prereg_said("Materials and the preregistration: https://osf.io/abcde."))
  # denied, or not about registering
  expect_false(.own_prereg_said("This study was not preregistered; data are at https://osf.io/abcde."))
  expect_false(.own_prereg_said("The study was not pre-registered (https://osf.io/abcde)."))
  expect_false(.own_prereg_said("See https://osf.io/abcde."))
  expect_false(.own_prereg_said(NA))
})

test_that(".own_preregistrations labels own OSF links that lead to no data or code (#747)", {
  own <- data.frame(
    paper_id = "p1", source = "text", repo_type = "osf",
    repo_url = c("https://osf.io/reg01", "https://osf.io/reg02", "https://osf.io/reg03",
                 "https://osf.io/proj4", "https://osf.io/proj5", "https://osf.io/reg06"),
    osf_type = c("registrations", "registrations", "registrations", "nodes", "nodes", "registrations"),
    osf_template = c("OSF Preregistration", "Open-Ended Registration", "Open-Ended Registration",
                     NA, NA, "AsPredicted Preregistration"),
    context = c("See https://osf.io/reg01.", "See https://osf.io/reg02.",
                "The study was preregistered (https://osf.io/reg03).",
                "The protocol is on https://osf.io/proj4.", "Data are on https://osf.io/proj5.",
                "Preregistration: https://osf.io/reg06."),
    ownership = "own_this", ownership_group = "own", ownership_reason = "x")
  # a data file reached through the registration's parent project (reg06)
  files <- data.frame(repo_url = c("https://osf.io/reg01", "https://osf.io/par06"),
                      file_name = c("prereg.pdf", "data.csv"), data_type = c("text", "data"))
  r <- .own_preregistrations(own, files, c("https://osf.io/reg06" = "https://osf.io/par06"))
  # a dedicated template; an Open-Ended Registration the sentence calls a
  # preregistration; a project the sentence calls a protocol
  expect_equal(r$ownership, c("preregistration", "own_this", "preregistration",
                              "preregistration", "own_this", "own_this"))
  expect_equal(r$ownership_group[1], "not_data")
  expect_equal(r$ownership_reason[c(1, 3)], unname(.own_prereg_reasons[c("template", "said")]))
  # only the paper's own links in the text are looked at
  o2 <- own; o2$ownership <- "others_data"
  expect_equal(.own_preregistrations(o2, files)$ownership, o2$ownership)
  o3 <- own; o3$source <- "reference"
  expect_equal(.own_preregistrations(o3, files)$ownership, o3$ownership)
})

test_that(".own_not_this sets aside a preregistration, not the project the paper also links as its own (#747)", {
  own <- data.frame(paper_id = "p1", source = "text",
                    repo_url = c("https://osf.io/reg01", "https://osf.io/reg02", "https://osf.io/proj1"),
                    ownership = c("preregistration", "preregistration", "own_this"))
  out <- .own_not_this(own, c("https://osf.io/reg01" = "https://osf.io/proj1",
                              "https://osf.io/reg02" = "https://osf.io/proj2"))
  expect_setequal(out$repo_url, c("https://osf.io/reg01", "https://osf.io/reg02", "https://osf.io/proj2"))
})

test_that(".own_keep_all relabels text-linked set-aside deposits as own_this for standalone repo checks", {
  own <- data.frame(
    paper_id = "p1",
    source = c("text", "text", "text", "text", "text", "reference"),
    repo_url = c(
      "https://github.com/org/tool",
      "https://zenodo.org/records/13136174",
      "https://osf.io/reg01",
      "https://zenodo.org/records/999",
      "https://osf.io/preprint",
      "https://github.com/other/ref"
    ),
    ownership = c("others_code", "own_earlier_data", "preregistration",
                  "own_this", "not_data", "others_code"),
    ownership_group = c("others", "own", "not_data", "own", "not_data", "others"),
    ownership_reason = c("a tool by others", "earlier", "template",
                         "this paper", "a publication", "ref by others")
  )
  kept <- metacheck:::.own_keep_all(own)
  expect_equal(kept$ownership,
               c("own_this", "own_this", "own_this", "own_this", "not_data", "others_code"))
  expect_equal(kept$ownership_group,
               c("own", "own", "own", "own", "not_data", "others"))
  expect_equal(kept$ownership_reason[1:4], rep("checked on its own, without a paper", 4))
  expect_equal(kept$ownership_reason[5:6], c("a publication", "ref by others"))
  expect_equal(nrow(metacheck:::.own_not_this(kept)), 0L)
  expect_equal(nrow(metacheck:::.own_keep_all(own[0, , drop = FALSE])), 0L)
})

test_that("repo_check() rejects invalid check_ownership values", {
  p <- test_paper(text = "No repositories here.")
  for (bad in list(NA, NULL, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(module_run(p, "repo_check", local_only = TRUE, check_ownership = bad),
                 "check_ownership")
  }
})

test_that("repo_check(check_ownership = FALSE) keeps offline mocked GitHub and Zenodo repos and omits Whose Deposits", {
  gh_url <- "https://github.com/org/analysis-pkg"
  zn_url <- "https://zenodo.org/records/13136174"
  p <- test_paper(text = paste(gh_url, zn_url))
  p$info$title <- "Unrelated Manuscript Title"

  fake_gh_tree <- function(url, ...) {
    list(
      gated = FALSE,
      files = data.frame(repo = url, name = "run.R", path = "run.R",
                         download_url = paste0(url, "/run.R"),
                         size = 100, type = "file"),
      license = "MIT",
      info = list(owner = "org", description = "analysis package")
    )
  }
  fake_zn_info <- function(urls, ...) {
    data.frame(
      zenodo_url = urls,
      zenodo_id = "13136174",
      doi = "10.5281/zenodo.13136174",
      license = "CC-BY-4.0",
      resource_type = "dataset",
      files = I(list(list(list(key = "data.csv", size = 200,
                               links = list(self = paste0(urls, "/files/data.csv"))))))
    )
  }
  fake_own <- function(paper, links, all_files, ...) {
    data.frame(
      paper_id = rep(paper$paper_id, 2),
      source = c("text", "text"),
      repo_url = c(gh_url, zn_url),
      ownership = c("others_code", "others_data"),
      ownership_group = c("others", "others"),
      ownership_reason = c("tool by others", "unrelated record")
    )
  }

  local_mocked_bindings(
    github_tree_files = fake_gh_tree,
    .github_owner_names = function(owners, ...) rep(NA_character_, length(owners)),
    .repo_readme_from_listing = function(...) NA_character_,
    zenodo_info = fake_zn_info,
    .own_classify = fake_own,
    .package = "metacheck"
  )

  # Default check_ownership = TRUE sets both deposits aside
  rc_true <- module_run(p, "repo_check", references = FALSE, peek_zips = FALSE)
  expect_equal(nrow(rc_true$table), 0L)
  expect_equal(nrow(rc_true$table_not_checked), 2L)
  expect_true(any(grepl("Whose Deposits", rc_true$report, fixed = TRUE)))

  # Standalone check_ownership = FALSE keeps both and omits Whose Deposits
  rc_false <- module_run(p, "repo_check", references = FALSE, peek_zips = FALSE, check_ownership = FALSE)
  expect_equal(nrow(rc_false$table), 2L)
  expect_setequal(rc_false$table$repo_url, c(gh_url, zn_url))
  expect_equal(nrow(rc_false$table_not_checked), 0L)
  expect_equal(rc_false$ownership$ownership, c("own_this", "own_this"))
  expect_equal(rc_false$ownership$ownership_reason, rep("checked on its own, without a paper", 2))
  expect_false(any(grepl("Whose Deposits", rc_false$report, fixed = TRUE)))
})

test_that("repo_check(check_ownership = FALSE) uses neutral wording for standalone CRAN packages", {
  cran_url <- "https://CRAN.R-project.org/package=dplyr"
  p <- test_paper(text = cran_url, url = cran_url)
  local_mocked_bindings(
    cran_info = function(urls, ...) {
      data.frame(cran_url = urls, package = "dplyr", title = "A Grammar of Data Manipulation",
                 authors = "Hadley Wickham", version = "1.1.4", publication_date = "2023-11-17",
                 description = "A fast, consistent tool for working with data frame like objects.",
                 doi = "10.32614/CRAN.package.dplyr", license = "MIT", error = NA_character_)
    },
    .own_classify = function(paper, links, all_files, ...) {
      data.frame(paper_id = paper$paper_id, source = "text", repo_url = cran_url,
                 repo_type = "cran", ownership = "others_code",
                 ownership_group = "others", ownership_reason = "CRAN package by others")
    },
    .package = "metacheck"
  )
  rc <- module_run(p, "repo_check", references = FALSE, peek_zips = FALSE, check_ownership = FALSE)
  expect_false(any(grepl("The paper's own R", rc$report, fixed = TRUE)))
  expect_false(grepl("The paper's own R", rc$summary_text, fixed = TRUE))
  expect_true(any(grepl("This check includes an R package on CRAN", rc$report, fixed = TRUE)))
  expect_true(grepl("This check includes an R package on CRAN", rc$summary_text, fixed = TRUE))
  expect_true(any(grepl("a package is not an analysis repository", rc$report, fixed = TRUE)))
})

test_that("a paper's own CRAN package keeps the paper's wording when ownership is checked", {
  cran_url <- "https://CRAN.R-project.org/package=dplyr"
  p <- test_paper(text = cran_url, url = cran_url)
  local_mocked_bindings(
    cran_info = function(urls, ...) {
      data.frame(cran_url = urls, package = "dplyr", title = "A Grammar of Data Manipulation",
                 authors = "Hadley Wickham", version = "1.1.4", publication_date = "2023-11-17",
                 description = "A fast, consistent tool for working with data frame like objects.",
                 doi = "10.32614/CRAN.package.dplyr", license = "MIT", error = NA_character_)
    },
    .own_classify = function(paper, links, all_files, ...) {
      data.frame(paper_id = paper$paper_id, source = "text", repo_url = cran_url,
                 repo_type = "cran", ownership = "own_this",
                 ownership_group = "own", ownership_reason = "the authors' package")
    },
    .package = "metacheck"
  )
  rc <- module_run(p, "repo_check", references = FALSE, peek_zips = FALSE)
  expect_true(any(grepl("The paper's own R package is on CRAN", rc$report, fixed = TRUE)))
  expect_true(any(grepl("a package is not the paper's analysis", rc$report, fixed = TRUE)))
  expect_false(any(grepl("This check includes", rc$report, fixed = TRUE)))
})

test_that("standalone mode uses neutral wording for private boxes, downstream code_check sequence deposits, and strips query tokens in file tree", {
  # 1. File tree strips view_only query tokens from web repository headings
  ft_tbl <- data.frame(
    repo_url = "https://osf.io/abcde/?view_only=SUPER_SECRET_TOKEN",
    file_path = "data/results.csv",
    file_name = "results.csv",
    data_type = "data"
  )
  ft <- .file_tree_block(ft_tbl)
  expect_false(any(grepl("SUPER_SECRET_TOKEN", ft, fixed = TRUE)))
  expect_true(any(grepl("https://osf.io/abcde/", ft, fixed = TRUE)))

  # 2. Private ResearchBox box in standalone mode does not assume a public preprint
  rb_url <- "https://researchbox.org/999"
  p_rb <- test_paper(text = rb_url, url = rb_url)
  local_mocked_bindings(
    rbox_file_download = function(urls, ...) {
      df <- data.frame(rb_url = character(0), name = character(0), file_location = character(0),
                       size = numeric(0), isdir = logical(0))
      attr(df, "failed") <- data.frame(rb_url = urls, name = NA_character_,
                                       error = "does not exist or is not public")
      df
    },
    .package = "metacheck"
  )
  rc_rb <- module_run(p_rb, "repo_check", references = FALSE, peek_zips = FALSE, check_ownership = FALSE)
  expect_false(any(grepl("If the paper is public", rc_rb$report, fixed = TRUE)))
  expect_false(grepl("If the paper is public", rc_rb$summary_text, fixed = TRUE))
  expect_true(any(grepl("does not exist or is not public, so it could not be opened", rc_rb$report, fixed = TRUE)))

  # 3. Private OSF view-only project in standalone mode does not assume a public preprint
  osf_vo_url <- "https://osf.io/abcde/?view_only=SUPER_SECRET_TOKEN"
  p_osf_vo <- test_paper(text = osf_vo_url, url = osf_vo_url)
  local_mocked_bindings(
    osf_info = function(urls, ...) {
      data.frame(
        osf_url = urls,
        osf_id = "abcde?view_only=SUPER_SECRET_TOKEN",
        osf_type = "nodes",
        public = FALSE,
        title = "Private Study",
        category = "project",
        kind = "file",
        name = "data.csv",
        path = "data.csv",
        size = 100,
        download_url = "https://files.osf.io/v1/resources/abcde/providers/osfstorage/data.csv",
        filetype = "data",
        stringsAsFactors = FALSE
      )
    },
    .package = "metacheck"
  )
  rc_osf_vo <- module_run(p_osf_vo, "repo_check", references = FALSE, peek_zips = FALSE, check_ownership = FALSE)
  expect_false(any(grepl("If the paper is public", rc_osf_vo$report, fixed = TRUE)))
  expect_false(grepl("If the paper is public", rc_osf_vo$summary_text, fixed = TRUE))
  expect_true(any(grepl("Make the OSF project public when you are ready to share it openly", rc_osf_vo$report, fixed = TRUE)))
  expect_true(grepl("Make the OSF project public when you are ready to share it openly", rc_osf_vo$summary_text, fixed = TRUE))

  # 4. Standalone sequence deposit propagates standalone flag into code_check
  script_dir <- withr::local_tempdir()
  writeLines("df <- read.csv('counts_matrix.csv')", file.path(script_dir, "run.R"))
  p_seq_only <- test_paper(text = "GSE123456")
  local_mocked_bindings(
    seq_archive_info = function(urls, ...) {
      data.frame(repo_url = urls, accession = "GSE123456", archive = "GEO",
                 title = "RNA-seq", creators = "Someone", stringsAsFactors = FALSE)
    },
    seq_archive_size = function(urls, ...) {
      data.frame(repo_url = urls, units = 2L, unit = "samples", bytes = 1024, stringsAsFactors = FALSE)
    },
    .package = "metacheck"
  )
  rc_geo <- module_run(p_seq_only, "repo_check", references = FALSE, peek_zips = FALSE, check_ownership = FALSE)
  expect_true(isTRUE(attr(rc_geo$archive_deposits, "standalone")))
  rc_seq <- module_run(p_seq_only, "repo_check", local_path = script_dir, local_only = TRUE, check_ownership = FALSE)
  rc_seq$archive_deposits <- rc_geo$archive_deposits
  cc <- module_run(rc_seq, "code_check", local_only = TRUE)
  expect_false(any(grepl("The paper deposited raw data", cc$report, fixed = TRUE)))
  expect_false(grepl("The paper deposited raw data", cc$summary_text, fixed = TRUE))
  expect_true(any(grepl("This check includes raw data in GEO: GSE123456", cc$report, fixed = TRUE)))

  # 5. HTTP-peeked nested archive preserves parent directory in archive_file_path
  gh_zip_url <- "https://github.com/example/nested-zip"
  p_zip <- test_paper(text = gh_zip_url, url = gh_zip_url)
  local_mocked_bindings(
    github_tree_files = function(url, ...) {
      list(
        files = data.frame(repo = url, name = "bundle.zip", path = "data/bundle.zip",
                           download_url = paste0(url, "/raw/main/data/bundle.zip"),
                           size = 500, type = "file", stringsAsFactors = FALSE),
        license = "MIT",
        info = list(owner = "example", description = "nested archive")
      )
    },
    .github_owner_names = function(owners, ...) rep(NA_character_, length(owners)),
    .repo_readme_from_listing = function(...) NA_character_,
    zip_peek = function(url, ...) {
      data.frame(name = "raw.csv", size = 123, stringsAsFactors = FALSE)
    },
    .package = "metacheck"
  )
  rc_zip <- module_run(p_zip, "repo_check", references = FALSE, peek_zips = TRUE, check_ownership = FALSE)
  expect_equal(nrow(rc_zip$table), 1L)
  expect_equal(rc_zip$table$archive_file_path, "data/bundle.zip")
  expect_equal(rc_zip$table$archive_member, "raw.csv")
})

test_that("repo_check(check_ownership = FALSE) keeps live standalone GitHub repo", {
  skip_on_cran()
  skip_if_offline()
  skip_if_not(online("api.github.com"), "api.github.com unreachable")

  url <- "https://github.com/SysBioOncology/AutoencoderABM"
  p <- test_paper(text = url, url = url)
  rc <- module_run(p, "repo_check", check_ownership = FALSE)
  expect_gt(nrow(rc$table), 0L)
  expect_equal(nrow(rc$table_not_checked), 0L)
  expect_equal(rc$ownership$ownership, "own_this")
  expect_equal(rc$ownership$ownership_reason, "checked on its own, without a paper")
  expect_false(any(grepl("Whose Deposits", rc$report, fixed = TRUE)))
})

test_that("a link that stands only under the reference list's heading is a reference (EdArXiv dbm8w_v1)", {
  # spaCy's Zenodo record, cited as software: the conversion found no reference
  # list and gave its lines the type of the data availability statement
  spacy <- function(..., sections = "data_availability:References") own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.1212303", repo_type = "zenodo",
    context = "Zenodo. https://doi.org/10.5281/zenodo.1212303", sections = sections,
    dep_title = "explosion/spaCy: v3.7.2", dep_creators = "Ines Montani; Matthew Honnibal", dep_type = "Software",
    dep_related = "isSupplementTo:https://github.com/explosion/spaCy/tree/v3.7.2", dep_date = "2022-10-16",
    listed = TRUE, n_files = 1722, has_code = TRUE, file_paper_words = 11, ...)
  expect_equal(spacy(pkg_layout = TRUE)$ownership, "others_code")
  x <- spacy(pkg_layout = FALSE)
  expect_equal(x$ownership_group, "others")
  expect_equal(x$ownership_reason, "a link in the reference list, by others")
  # the same link in the data availability statement as well is presented as the paper's own
  expect_equal(spacy(pkg_layout = FALSE,
                     sections = "data_availability:Data availability statement | data_availability:References")$ownership_group, "own")
  # the authors' own record, cited in their reference list
  own <- own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.2", repo_type = "zenodo",
    context = "Zenodo. https://doi.org/10.5281/zenodo.2", sections = "data_availability:7. References",
    dep_title = "Analysis code", dep_creators = "Smith, Anna", dep_type = "Software", dep_date = "2023-05-01",
    listed = TRUE, n_files = 12, has_code = TRUE)
  expect_equal(own$ownership, "own_this")
  expect_equal(.own_in_ref_list(c("references:References", "intro:Preferences of readers", "method:Method | references:Bibliography", NA)),
               c(TRUE, FALSE, FALSE, FALSE))
})

test_that("Zenodo's copy of a GitHub release by others is others' code, unless presented as the paper's own", {
  rel <- function(context, sections) own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.7199437",
    repo_type = "zenodo", context = context, sections = sections, dep_title = "rspeer/wordfreq: v3.0",
    dep_creators = "Robyn Speer", dep_type = "Software", dep_date = "2022-09-26",
    dep_related = "isSupplementTo:https://github.com/rspeer/wordfreq/tree/v3.0.2",
    listed = TRUE, n_files = 98, has_code = TRUE, file_paper_words = 4)
  x <- rel("Word frequencies came with wordfreq (https://doi.org/10.5281/zenodo.7199437).", "method:Method")
  expect_equal(x$ownership, "others_code")
  y <- rel("Our code is available at https://doi.org/10.5281/zenodo.7199437.", "data_availability:Data availability")
  expect_equal(y$ownership_group, "own")
})

test_that("a creator given as an account name or with 'et al.' is a paper author by the family name in it (#720)", {
  # 10.1111/1365-2664.14013, 10.1111/1365-2745.14366 and 10.1111/2041-210X.13541
  expect_true(.own_people_author("Hertzog et al.", c("Hertzog", "Lens")))
  expect_true(.own_people_author("johngodlee", c("Godlee", "Ryan")))
  expect_true(.own_people_author("emanuelmfonseca; P2C2M", c("Fonseca", "Carstens")))
  expect_equal(.own_person_family(c("Hertzog et al.", "Lionel Hertzog et al", "Hertzog, L. et al.")), rep("Hertzog", 3))
  # an account name that spells no author, or names another person
  expect_false(.own_people_author("alexology", c("Laini", "Guareschi")))
  expect_false(.own_people_author("Garcia et al.", c("Hertzog", "Lens")))
  # a person's name is still compared as a whole word
  expect_false(.own_people_author("John McDonald; Johnson", c("Donald", "Johns")))
  expect_false(.own_people_author("McDonald, J.", "Donald"))
  expect_false(.own_people_author("McDonald", "Donald"))
  expect_false(.own_people_author("Garcia-Martinez; MARTINEZ", "Martin"))
  # 10.1111/2041-210X.13103: Grill's detector, released by a co-author's account
  expect_false(.own_people_author("danstowell; Thomas Grill", c("Stowell", "Wood")))
  expect_true(.own_people_author("julj; danstowell", c("Stowell", "Wood")))
  # an account with capitals is read as the name it spells (10.1111/1365-2435.14644,
  # 10.1111/1365-2435.14350), not as any word that begins like one
  for (a in c("KyleCoblentz", "JPGibert; DanWieczynski", "KHMacphie", "ManuelHidalgoIEO", "VanAert"))
    expect_true(.own_people_author(!!a, c("Coblentz", "Gibert", "Macphie", "Hidalgo", "Van Aert")))
  for (a in c("FieldTrip", "Martinez-de-la-Cruz", "FitzPatrick", "McDONALD", "O\u2019Martinez", "J.McDonald"))
    expect_false(.own_people_author(!!a, c("Field", "Martin", "Patrick", "Donald")))
  # one named after the author's lab, and one without capitals
  for (a in c("PoldrackLab", "PoldrackLab-Stanford", "poldracklab", "russpoldrack", "poldrackr", "poldrack2"))
    expect_true(.own_people_author(!!a, "Poldrack"))
  for (a in c("fieldtrip", "martinezlab", "brownian-motion"))
    expect_false(.own_people_author(!!a, c("Field", "Martin", "Brown")))
  # where the OSF gives the family name, that name counts; for an account that
  # names none, .osf_contributors() gives the account
  expect_false(.own_people_author("j_browning", "Brown", families = "Browning"))
  expect_true(.own_people_author("johngodlee", "Godlee", families = "johngodlee"))
  # the paper's own code, called others' as its sentence also cites R
  x <- own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.3516971", repo_type = "zenodo",
            context = "All analyses were performed using R (R Core Team, 2019) and can be reproduced from https://doi.org/10.5281/zenodo.3516971.",
            sections = "method:Modelling framework", cites_others = TRUE, dep_creators = "Smith et al.",
            dep_type = "Software", dep_date = "2023-05-01", listed = TRUE, n_files = 5, has_code = TRUE)
  expect_equal(x$ownership, "own_this")
})

test_that("the authors' code that a sentence says is available at the link is not their earlier tool (#720)", {
  # 10.1111/1365-2745.14366 from its PDF: the data statement was read as part of the funding section
  code <- function(context, creators, ...) own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.12514970",
    repo_type = "zenodo", context = context, dep_creators = creators, dep_type = "Software", dep_date = "2023-06-24",
    listed = TRUE, n_files = 27, has_code = TRUE, pkg_layout = TRUE, ...)$ownership
  found <- "Code developed for data analysis can be found at the following DOI: https://doi.org/10.5281/zenodo.https://doi.org/10.5281/zenodo.12514970."
  expect_equal(code(found, "chidiokafor"), "own_this")
  # 10.1111/2041-210X.13324
  expect_equal(code("The r package code is available on GitHub and deposited in Zenodo: https ://doi.org/10.5281/zenodo.12514970", "Anna Smith"), "own_this")
  # 10.1111/2041-210X.13438: the last of a list of links
  expect_equal(code("Code is available for each part at: (a) http://github.com/a/monitor, (b) http://github.com/b/server and (c) https://doi.org/10.5281/zenodo.12514970", "Anna Smith"), "own_this")
  # someone else's tool, the authors' tool the paper only uses, or one that is widely used
  expect_equal(code(found, "Maria Garcia"), "others_code")
  expect_equal(code("Models were fitted with our toolbox.", "Anna Smith"), "own_earlier_code")
  # the words are about other code: it is on request, not public, or at another link
  tool <- "Models were fitted with memfit (https://doi.org/10.5281/zenodo.12514970; Smith, 2017)"
  for (s in c(paste0(tool, "; analysis scripts are available on request."),
              paste0(tool, "; the analysis code is available at https://osf.io/abcde."),
              paste0("The task code is not available. ", tool, "."),
              paste0("Analysis scripts are available on request, and models were ", sub("^Models were ", "", tool), "."),
              paste0("The analysis code is available at https://osf.io/abcde, and models were ", sub("^Models were ", "", tool), "."),
              "The analysis code is available at https://osf.io/abcde and uses our package memfit (https://doi.org/10.5281/zenodo.12514970).",
              paste0("The analysis code is available at osf.io/abcde, and models were ", sub("^Models were ", "", tool), "."),
              "The analysis code is available at https://osf.io/abcde; we ran our R tool (https://doi.org/10.5281/zenodo.12514970).",
              paste0("All analysis code is available in the Supplementary Material. ", tool, "."),
              paste0("All analysis code is available in the Supplementary Material.12,13 ", tool, "."),
              paste0("The analysis code is available at gitlab.gwdg.de/lab/study, and models were ", sub("^Models were ", "", tool), "."),
              paste0("The analysis code is no longer available, but models were ", sub("^Models were ", "", tool), ".")))
    expect_equal(code(!!s, "Anna Smith"), "own_earlier_code")
  expect_equal(code(found, "Anna Smith", gh_stars = "400"), "own_earlier_code")
  # a list of links without "https://"
  expect_true(.own_code_at("Code is available at: (a) github.com/a/monitor, (b) github.com/b/server", "https://github.com/b/server"))
  # 10.1111/2041-210X.13451: the link is only the beginning of the one that holds the code
  s <- "Code for the figures can be found at https://github.com/thompsonsed/rcoalescence_examples"
  expect_true(.own_code_at(s, "https://github.com/thompsonsed/rcoalescence_examples"))
  expect_false(.own_code_at(s, "https://github.com/thompsonsed/rcoalescence"))
  s <- "Code is available in the repository of A. Smith (https://github.com/asmith/memfit.jl)."
  expect_true(.own_code_at(s, "https://github.com/asmith/memfit.jl"))
  expect_false(.own_code_at(s, "https://github.com/asmith/memfit"))
  # a row without a link
  expect_false(.own_code_at("The code is available in the national archive.", NA_character_))
  expect_false(.own_code_at("The code is available in the national archive.", ""))
})

test_that("'And' and 'The' among the family names match no README and no account (#720)", {
  used <- function(family, url = "https://github.com/codelucas/newspaper") {
    p <- paper("p1")
    p$author <- data.frame(author_id = seq_along(family), given = NA_character_, family = family)
    .repo_ownership(data.frame(source = "text", repo_url = url, repo_type = "github",
      context = paste0("Articles were read with ", url, "."), gh_stars = "13000",
      readme = "Newspaper3k: The article scraping and curation library"), .own_paper_facts(p))$ownership
  }
  # 10.1111/2041-210X.13608 ("Kulkarni, Minin, And, Minin"), 10.5334/joc.235 ("And Proctor")
  # and 10.1371/journal.pone.0158135 (Hong The)
  expect_equal(used(c("Kulkarni", "Minin", "And", "Minin")), "others_code")
  expect_equal(used(c("Proctor", "And Proctor", "Han")), "others_code")
  expect_equal(used(c("The", "Nguyen")), "others_code")
  expect_equal(used(c("The", "Nguyen"), "https://github.com/the-newspaper-lab/newspaper"), "others_code")
  expect_equal(used(c("The", "Lucas")), "own_earlier_code")
  # nor a repository whose name holds "the" and the year
  expect_equal(.repo_ownership(data.frame(source = "text", repo_url = "https://github.com/codelucas/weather-2023",
    repo_type = "github", context = "Weather was read with https://github.com/codelucas/weather-2023.", gh_stars = "13000"),
    replace(pf, "family", list(c("The", "Nguyen"))))$ownership, "others_code")
  # a person of that name is still found among the creators of a deposit
  expect_true(.own_people_author("The, H.C.", c("The", "Baker")))
})

test_that("a record typed as an article is a deposit when it holds data or code (#737)", {
  # 10.1111/1365-2664.13580 (code) and 10.1111/1365-2656.12906 (data)
  rec <- function(..., url = "https://doi.org/10.5281/zenodo.3605605") own1(source = "text", repo_url = url, repo_type = "zenodo",
    context = paste("The data and code are at", url), dep_type = "JournalArticle",
    dep_creators = "Anna Smith", dep_date = "2023-05-01", listed = TRUE, ...)
  expect_equal(rec(n_files = 2, has_data = FALSE, has_code = TRUE)$ownership, "own_this")
  expect_equal(rec(n_files = 1, has_data = TRUE, has_code = FALSE)$ownership, "own_this")
  # an article, and a preprint server's record whatever it holds
  expect_equal(rec(n_files = 1, has_data = FALSE, has_code = FALSE)$ownership, "not_data")
  expect_equal(rec(n_files = 2, has_data = TRUE, url = "https://doi.org/10.31234/osf.io/abcde")$ownership, "not_data")
  # 10.1111/1365-2656.13848: in the reference list, the data of the authors' other article
  cited <- function(title, authors = "Smith, A.; Petr, P.") own1(source = "reference", repo_url = "https://doi.org/10.5281/zenodo.4088174",
    repo_type = "zenodo", ref_text = paste0("(2022). ", title, ". Zenodo."), ref_authors = authors, ref_year = "2022",
    citing = "We employed three publicly available isotopic datasets (2022).", dep_title = title, dep_creators = authors,
    dep_type = "JournalArticle", dep_date = "2022-10-14", listed = TRUE, n_files = 2, has_data = TRUE)$ownership
  expect_equal(cited("Carry-over effects in a migratory songbird"), "own_earlier_data")
  expect_equal(cited("Carry-over effects in a migratory songbird", "Hahn, S.; Petr, P."), "others_data")
  expect_equal(cited(pf$title), "own_this")
  # the same when no reference list was read and the link stands under its heading
  expect_equal(own1(source = "text", repo_url = "https://doi.org/10.5281/zenodo.4088174", repo_type = "zenodo",
    context = "Smith, A., & Petr, P. (2022). Carry-over effects. Zenodo. https://doi.org/10.5281/zenodo.4088174",
    sections = "references:References", dep_title = "Carry-over effects in a migratory songbird",
    dep_creators = "Smith, A.; Petr, P.", dep_type = "JournalArticle", dep_date = "2022-10-14", listed = TRUE,
    n_files = 2, has_data = TRUE)$ownership, "own_earlier_data")
})

test_that("a tool or dataset whose reference names other people is not the paper's own (#737)", {
  # 10.1111/1365-2656.13512: "we created" is about the matrix, not corrplot
  ref <- function(authors) own1(source = "reference", repo_url = "https://github.com/taiyun/corrplot", repo_type = "github",
    ref_text = "R package corrplot: Visualization of a correlation matrix (2017). https://github.com/taiyun/corrplot",
    ref_authors = authors, ref_year = "2017", citing = "We created the correlation matrix with corrplot (2017).",
    dep_date = "2011-12-04", listed = TRUE, n_files = 45, has_code = TRUE, pkg_layout = TRUE)
  expect_equal(ref("Wei, T.; Simko, V.")$ownership, "others_code")
  expect_equal(ref("Smith, A.; Simko, V.")$ownership, "own_this")
  expect_equal(ref(NA)$ownership, "own_this")
  # lists as bibr gives them, a paper author not the first
  for (a in c("Wei T, Simko V", "Wei, T., & Simko, V.", "T. Wei, V. Simko", "Wei T", "T. Wei"))
    expect_equal(ref(!!a)$ownership, "others_code")
  for (a in c("Wei T, Smith A", "Wei, T., & Smith, A.", "T. Wei, A. Smith"))
    expect_equal(ref(!!a)$ownership, "own_this")
  # a family name of two letters, and a project named as the author
  expect_false(.own_ref_others("Li, J.; Chen, K.", c("Li", "Zhang")))
  expect_true(.own_ref_others("Liu, J.; Chen, K.", c("Li", "Zhang")))
  expect_false(.own_ref_others("ViXeN Developers", "Ramachandran"))
  expect_false(.own_ref_others("Hackuarium GitHub, ", "Erismann"))
  for (a in c("ViXeN Developers, Inc.", "Development, Stan; , Team", "U.S. Geological Survey",
              "National Academies of Sciences, Engineering, and Medicine", "National Center for PTSD"))
    expect_false(.own_ref_others(!!a, "Smith"))
  # initials are no family name, and one without Latin letters is in no list
  for (a in c("Cheepala SB, Yin W, Kleiner HE", "Cyders MA, Smith GT", "\u00c9. Wei, T. Simko", "Najjar R.",
              "R. Wang and L. D. Negro", "S. La Bella, M. Attanasi, A. Di Ludovico", "Lo, W.-Y; Girshick, R"))
    expect_true(.own_ref_others(!!a, c("He", "Ma", "\u674e")))
  # an article by others is a publication, also when the paper "created" something with it
  expect_equal(own1(source = "reference", repo_url = "https://doi.org/10.5281/zenodo.99900", repo_type = "zenodo",
    ref_text = "Wei, T., & Simko, V. (2017). Visualizing correlations. Zenodo. https://doi.org/10.5281/zenodo.99900",
    ref_authors = "Wei, T.; Simko, V.", ref_year = "2017", citing = "We created the correlation matrix following Wei & Simko (2017).",
    dep_creators = "Wei, T.; Simko, V.", dep_type = "JournalArticle", dep_date = "2017-05-01", listed = TRUE, n_files = 1,
    has_data = FALSE, has_code = FALSE)$ownership, "not_data")
  # 10.1111/1365-2656.13005: a word of the paper's title in the repository's name
  tool <- function(authors, owner) .repo_ownership(data.frame(source = "reference",
    repo_url = paste0("https://github.com/", owner, "/effectiveness_pckg"), repo_type = "github",
    ref_text = "An R package for plots of effectiveness landscapes (2014).", ref_authors = authors,
    citing = "Plots follow the package (2014).", listed = TRUE, n_files = 12, has_code = TRUE),
    utils::modifyList(pf, list(title = "Large frugivores matter: insights from seed dispersal effectiveness")))
  expect_equal(tool("Jordano, P.", "pedroj")$ownership, "others_code")
  expect_equal(tool("Smith, A.", "asmith")$ownership, "own_this")
  # the reference names the account, the account a paper author
  expect_equal(tool("effectlab", "asmith")$ownership, "own_this")
})

test_that("a family name with an accent is found with and without it, on every computer (#737)", {
  # iconv() gives "Lazarevi'c" on some computers, which was read as "lazarevi" and "c"
  expect_equal(.own_fam_keys(c("Lazarevi\u0107", "Fern\u00e1ndez-L\u00f3pez", "M\u00fcller")), c("lazarevic", "fernandez", "lopez", "muller"))
  # 10.5334/jopd.144
  expect_true(.own_people_author("Scherhag, J G; Lazarevic, L B; Knezevic, G", c("Lazarevi\u0107", "Kne\u017eevi\u0107")))
  # "Sch\"ulke" and "Sch\"oneweis" had "sch" in common
  expect_false(.own_people_author("Cornelius, C; Sch\u00f6neweis, K", "Sch\u00fclke"))
  expect_false(.own_ref_others("Jones A, Pe\u00f1a M", "Pe\u00f1a"))
  expect_false(.own_ref_others("Jones A, Fernandez-Lopez M", "Fern\u00e1ndez-L\u00f3pez"))
  expect_false(.own_ref_others("Jones A, Mueller M", "M\u00fcller"))
  expect_false(.own_ref_others("Jones A, M\u00fcller M", "Mueller"))
  expect_true(.own_ref_others("Jones A, Xue M", "Xu"))
  expect_true(.own_org_match("EPF", "\u00c9cole Polytechnique F\u00e9d\u00e9rale de Lausanne"))
  # 10.1111/1365-2656.12686: a name that the PDF broke at its accents
  expect_true(.own_people_author("Sebasti An-Gonz Alez, E", "Sebasti\u00e1n\u2010Gonz\u00e1lez"))
})

test_that("a paper author who is not the first in a list as bibr gives it is found (#737)", {
  norms <- function(by) own1(source = "reference", repo_url = "https://osf.io/abcde", repo_type = "osf",
    ref_text = paste(by, "(2023). Word norms. OSF. https://osf.io/abcde"), ref_authors = by, ref_year = "2023",
    osf_category = "project", citing = "Stimuli came from a set of norms (Wang et al., 2023).", listed = TRUE,
    n_files = 4, has_data = TRUE)$ownership
  expect_equal(norms("Wang, A., Smith, A., & G\u00fcnther, F."), "own_this")
  expect_equal(norms("Wang, A., Brysbaert, M., & G\u00fcnther, F."), "others_data")
  # 10.3758/s13428-026-03257-w
  expect_true(.own_ref_author("Wang, A., Brysbaert, M., & G\u00fcnther, F.", "Brysbaert"))
  expect_true(.own_ref_author("Wei T, Smith AB", "Smith"))
  expect_true(.own_ref_author("R. Wang and A. Smith", "Smith"))
  expect_false(.own_ref_author("Wang, A., Brysbaert, M., & G\u00fcnther, F.", "Smith"))
  expect_true(is.na(.own_ref_author(NA_character_, "Smith")))
})

test_that("an institute below the authors' university is one of their affiliations", {
  p <- paper("p1")
  p$author <- data.frame(author_id = 1:2, given = c("Anna", "Ben"), family = c("Smith", "Wonder"))
  p$affiliation <- data.frame(
    affiliation_id = 1:2,
    text = c("Donders Institute, Radboud University, Nijmegen, The Netherlands",
             "Karolinska Institutet, Stockholm, Sweden"),
    institution = c("Radboud University", "Karolinska Institutet"),
    department = c("Donders Institute", NA))
  p$affiliation$author_ids <- list(1L, 2L)
  f <- .own_paper_facts(p)
  expect_equal(f$affiliations, c("Radboud University", "Karolinska Institutet", "Donders Institute"))
  expect_true(.own_org_match("Donders Institute", f$affiliations))
  # the city is no affiliation: this is another university
  expect_false(.own_org_match("Stockholm University", f$affiliations))
  # a record that names only the institute that submitted it
  x <- .repo_ownership(data.frame(source = "text", repo_url = "https://www.ncbi.nlm.nih.gov/bioproject/PRJNA1",
                                  repo_type = "sra", context = "The sequences are in PRJNA1.",
                                  dep_type = "Dataset", dep_org = "Donders Institute"), f)
  expect_equal(x$ownership_group, "own")
  # without a table of affiliations nothing is added
  p$affiliation <- NULL
  expect_length(.own_paper_facts(p)$affiliations, 0)
})

test_that("a reverse match needs evidence specific to this paper (#786)", {
  x <- own1(source = "datacite", repo_type = "dryad", repo_url = "https://doi.org/10.5061/dryad.x",
            dep_creators = c("B Smith", NA, NA, NA, NA),
            dep_date = c("2050-01-01", rep(NA, 4)),
            dep_title = c(NA, NA, pf$title, NA, pf$title),
            readme = c(NA, "This accompanies the paper.", NA, "Cites 10.1234/abcd.56789", NA),
            dep_related = c(NA, "article:10.1234/abcd.5678", "primary_article:10.5555/other", NA, NA))
  expect_equal(x$ownership, c("unconfirmed", "unconfirmed", "others_data", "unconfirmed", "own_this"))
})

test_that("generic wording and citations cannot override a different primary article (#786)", {
  x <- own1(source = "datacite", repo_type = c("osf", "github", "zenodo"),
            repo_url = c("https://osf.io/abcde", "https://github.com/lab/test", "https://doi.org/10.5281/zenodo.1"),
            dep_creators = c(NA, NA, "Anna Smith"), dep_date = "2023-01-01",
            dep_description = c("Data for the paper", NA, NA),
            readme = c(NA, "Code to reproduce the study", NA),
            dep_related = c(NA, NA, "isSupplementTo:10.5555/other | isCitedBy:10.1234/abcd.5678"))
  expect_equal(x$ownership, c("unconfirmed", "others_code", "own_earlier_data"))
})

test_that("a preprint does not displace a reverse deposit's primary article (#786)", {
  x <- own1(source = "datacite", repo_type = "zenodo", repo_url = "https://doi.org/10.5281/zenodo.5",
            dep_related = c("IsSupplementTo:10.1101/preprint | IsSupplementTo:10.1234/abcd.5678",
                            "IsSupplementTo:10.1101/preprint | IsCitedBy:10.1234/abcd.5678",
                            "IsSupplementTo:10.1234/abcd.5678 | IsSupplementTo:10.2222/other"))
  expect_equal(x$ownership, c("own_this", "unconfirmed", "unconfirmed"))
})
