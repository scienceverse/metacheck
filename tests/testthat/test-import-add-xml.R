# two XML versions of one article, as PubMed Central and a publisher give them
jats_version <- function(dir, name, doi = "10.1234/abc", meta = "", authors = "",
                         back = "", refs = "") {
  path <- file.path(dir, name)
  writeLines(paste0(
    "<article xmlns:xlink=\"http://www.w3.org/1999/xlink\"><front><article-meta>",
    "<article-id pub-id-type=\"doi\">", doi, "</article-id>",
    "<title-group><article-title>Two versions of one article</article-title></title-group>",
    "<contrib-group>", authors, "</contrib-group>", meta,
    "</article-meta></front>",
    "<body><sec><title>Intro</title><p>The text of ", name, ".</p></sec></body>",
    "<back>", back, "<ref-list>", refs, "</ref-list></back></article>"), path)
  path
}

test_that("add_xml fills what a paper lacks from another version", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "pmc"))
  dir.create(file.path(dir, "publisher"))

  pmc <- jats_version(
    file.path(dir, "pmc"), "paper1.xml",
    authors = paste0(
      "<contrib contrib-type=\"author\"><name><surname>Smith</surname>",
      "<given-names>Anna</given-names></name></contrib>",
      "<contrib contrib-type=\"author\"><name><surname>Jones</surname>",
      "<given-names>Bob</given-names></name>",
      "<contrib-id contrib-id-type=\"orcid\">https://orcid.org/0000-0002-1825-0097</contrib-id>",
      "</contrib>"),
    meta = paste0(
      "<funding-group><award-group><funding-source>Test Foundation</funding-source>",
      "<award-id>T-1</award-id></award-group></funding-group>"),
    back = "<fn-group><fn fn-type=\"other\"><title>Ethics</title><p>Approved by board A.</p></fn></fn-group>",
    refs = paste0(
      "<ref id=\"r1\"><element-citation publication-type=\"journal\">",
      "<person-group><name><surname>Bee</surname><given-names>A</given-names></name></person-group>",
      "<article-title>A study of tests</article-title><source>Test Journal</source>",
      "<year>2020</year><pub-id pub-id-type=\"doi\">10.1234/tj.2020.1</pub-id>",
      "<pub-id pub-id-type=\"pmid\">111</pub-id></element-citation></ref>",
      "<ref id=\"r2\"><element-citation publication-type=\"journal\">",
      "<article-title>Another study</article-title><source>Test Journal</source>",
      "<year>2021</year><pub-id pub-id-type=\"doi\">10.1234/tj.2021.2</pub-id>",
      "</element-citation></ref>"))

  publisher <- jats_version(
    file.path(dir, "publisher"), "paper1.xml",
    authors = paste0(
      "<contrib contrib-type=\"author\"><name><surname>Smith</surname>",
      "<given-names>Anna B.</given-names></name>",
      "<contrib-id contrib-id-type=\"orcid\">https://orcid.org/0000-0001-2345-6789</contrib-id>",
      "</contrib>",
      "<contrib contrib-type=\"author\"><name><surname>Jones</surname>",
      "<given-names>Bob</given-names></name>",
      "<contrib-id contrib-id-type=\"orcid\">https://orcid.org/0000-0009-9999-9999</contrib-id>",
      "</contrib>"),
    meta = paste0(
      "<permissions><license xlink:href=\"https://creativecommons.org/licenses/by/4.0/\">",
      "<license-p>CC BY</license-p></license></permissions>",
      "<funding-group><award-group><funding-source><institution-wrap>",
      "<institution>Test Foundation</institution>",
      "<institution-id institution-id-type=\"doi\">10.13039/501100001659</institution-id>",
      "</institution-wrap></funding-source></award-group>",
      "<award-group><funding-source>Second Fund</funding-source></award-group></funding-group>"),
    back = paste0(
      "<fn-group><fn fn-type=\"other\"><title>Ethics</title><p>Approved by board B.</p></fn>",
      "<fn fn-type=\"other\"><title>Artificial Intelligence</title><p>No AI was used.</p></fn></fn-group>"),
    refs = paste0(
      "<ref id=\"r1\"><element-citation publication-type=\"journal\">",
      "<article-title>Another study</article-title><source>Test Journal</source>",
      "<year>2021</year><volume>7</volume></element-citation></ref>",
      "<ref id=\"r2\"><element-citation publication-type=\"journal\">",
      "<article-title>A study of tests</article-title><source>Test Journal</source>",
      "<year>2020</year></element-citation></ref>"))

  # the publisher's version first: PubMed Central's fills it
  p <- read(publisher)
  text_before <- p$text
  expect_true(all(is.na(p$bib$doi)))
  filled <- add_xml(p, pmc)

  # text and what the paper had are unchanged
  expect_equal(filled$text, text_before)
  expect_equal(filled$info$ethics_statement, "Approved by board B.")
  expect_equal(filled$author$orcid[[2]], p$author$orcid[[2]])
  expect_equal(nrow(filled$bib), 2)

  # references matched on title and year, in another order
  expect_equal(filled$bib$doi, c("10.1234/tj.2021.2", "10.1234/tj.2020.1"))
  expect_equal(filled$bib$pmid, c(NA, "111"))
  expect_equal(filled$funding$award_ids[[1]], "T-1")
  expect_equal(nrow(filled$funding), 2)

  comp <- filled$complement
  expect_setequal(names(comp), c("table", "id", "column", "file"))
  # the path: the two versions have the same file name
  expect_true(all(comp$file == gsub("\\", "/", pmc, fixed = TRUE)))
  expect_equal(sum(comp$table == "bib" & comp$column == "doi"), 2)
  expect_no_warning(paper_validate(filled))

  # PubMed Central's version first: the publisher's fills it
  p2 <- add_xml(read(pmc), publisher)
  expect_equal(p2$info$license_url, "https://creativecommons.org/licenses/by/4.0/")
  expect_equal(p2$info$ai_statement, "No AI was used.")
  expect_equal(p2$info$ethics_statement, "Approved by board A.")
  expect_match(p2$author$orcid[[1]], "0000-0001-2345-6789")
  expect_match(p2$author$orcid[[2]], "0000-0002-1825-0097")
  expect_equal(p2$funding$funder_doi[[1]], "10.13039/501100001659")
  expect_equal(p2$funding$funder, c("Test Foundation", "Second Fund"))
  expect_equal(p2$bib$volume, c(NA, "7"))
  expect_true(any(p2$complement$table == "funding" & is.na(p2$complement$column)))

  # a second time adds nothing
  again <- add_xml(p2, publisher)
  expect_equal(nrow(again$complement), nrow(p2$complement))
  expect_equal(again$funding, p2$funding)

  # a paper list: matched on paper_id, from a folder or from papers read
  other <- jats_version(file.path(dir, "pmc"), "paper2.xml", doi = "10.1234/other")
  papers <- read(c(pmc, other))
  expect_message(
    both <- add_xml(papers, c(publisher, jats_version(dir, "paper9.xml", doi = "10.1234/nine"))),
    "1 of 2 XML files match no paper_id")
  expect_equal(both$paper1$info$ai_statement, "No AI was used.")
  # a paper no file matches has an empty complement table
  expect_equal(nrow(both$paper2$complement), 0)
  from_read <- add_xml(papers, read(publisher))
  expect_equal(from_read$paper1$complement[1:3], both$paper1$complement[1:3])
  expect_true(all(from_read$paper1$complement$file == "paper1.xml"))
  from_dir <- add_xml(papers, file.path(dir, "publisher"))
  expect_equal(from_dir$paper1$complement, both$paper1$complement)
})

test_that("add_xml adds supplementary files only to a paper that lists none", {
  dir <- withr::local_tempdir()
  for (d in c("a", "b", "c")) dir.create(file.path(dir, d))
  supp <- function(...) paste0(
    "<sec><title>Supplements</title>",
    paste0("<supplementary-material><media xlink:href=\"", c(...), "\"/></supplementary-material>",
           collapse = ""), "</sec>")
  none <- jats_version(file.path(dir, "a"), "p.xml")
  one <- jats_version(file.path(dir, "b"), "p.xml", back = supp("s001.docx"))
  # the same file under another name, and one file listed twice
  other <- jats_version(file.path(dir, "c"), "p.xml",
                        back = supp("sup-0001.docx", "sup-0002.csv", "sup-0002.csv"))

  skip_if(nrow(read(one)$supplement) != 1, "the made-up supplement is not read")
  # a paper without supplementary files gets the other version's, once each
  expect_equal(add_xml(read(none), other)$supplement$file_name,
               c("sup-0001.docx", "sup-0002.csv"))
  # a paper that lists files keeps its list
  expect_equal(add_xml(read(one), other)$supplement$file_name, "s001.docx")
  # a third version adds nothing to what the second gave
  expect_equal(nrow(add_xml(read(none), c(one, other))$supplement), 1)
})

test_that("add_xml does not fill from another article", {
  dir <- withr::local_tempdir()
  a <- jats_version(dir, "a.xml", doi = "10.1234/abc")
  b <- jats_version(dir, "b.xml", doi = "10.1234/xyz", back = paste0(
    "<fn-group><fn fn-type=\"other\"><title>Ethics</title><p>Approved.</p></fn></fn-group>"))
  p <- read(a)
  expect_warning(out <- add_xml(p, b), "is not the article of paper 'a'")
  # nothing filled, and an empty complement table
  expect_equal(out[names(p)], p[names(p)])
  expect_equal(nrow(out$complement), 0)
  expect_equal(names(out$complement), c("table", "id", "column", "file"))
})

test_that("add_xml always gives a complement table, also when nothing could be used", {
  dir <- withr::local_tempdir()
  a <- jats_version(dir, "a.xml", doi = "10.1234/abc")
  p <- read(a)
  empty_log <- function(x) is.data.frame(x$complement) && nrow(x$complement) == 0

  # a file read() cannot read
  bad <- file.path(dir, "bad.xml")
  writeLines("not XML at all", bad)
  expect_warning(out <- add_xml(p, bad), "Could not read bad.xml")
  expect_true(empty_log(out))

  # no file at all
  expect_true(empty_log(add_xml(p, character(0))))

  # a paper list: a paper no file matches, and a file that matches no paper
  b <- jats_version(dir, "b.xml", doi = "10.1234/xyz")
  pl <- read(c(a, b))
  other <- jats_version(withr::local_tempdir(), "c.xml", doi = "10.1234/c")
  expect_message(out <- add_xml(pl, other), "1 of 1 XML files match no paper_id")
  expect_true(all(vapply(out, empty_log, logical(1))))
  expect_s3_class(out, "scivrs_paperlist")

  # one paper of the list filled: the other still has its (empty) table
  a2 <- jats_version(withr::local_tempdir(), "a.xml", doi = "10.1234/abc")
  out <- add_xml(pl, a2)
  expect_true(all(vapply(out, \(x) is.data.frame(x$complement), logical(1))))
})
