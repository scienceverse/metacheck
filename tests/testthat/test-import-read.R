
test_that(".read_bibr", {
  expect_true(is.function(metacheck::.read_bibr))
  expect_no_error(helplist <- help(.read_bibr, metacheck))

  expect_error(.read_bibr(bad_arg))

  # single paper from json
  file_path <- demofile("json")
  paper <- .read_bibr(file_path)

  expect_true(paper_validate(paper))
  #expect_match(paper$paper_id, "^[a-f0-9]{14,16}$")
})

test_that("read", {
  expect_true(is.function(metacheck::read))
  expect_no_error(helplist <- help(read, metacheck))

  expect_error(read(bad_arg))

  # no files
  file_path <- file.path(withr::local_tempdir(), "emptydir")
  dir.create(file_path)
  expect_message(paper <- read(file_path))
  expect_equal(length(paper), 0)

  # no relevant files
  txt_path <- file.path(file_path, "hi.txt")
  write("hi", txt_path)
  expect_message(expect_warning(paper <- read(file_path), "hi.txt"))
  expect_equal(length(paper), 0)
})

test_that("read - json and xml together", {
  # set up temp
  file_path <- file.path(withr::local_tempdir(), "a")
  dir.create(file_path)
  file.copy(demofile("xml"), file.path(file_path, "demo.xml"))
  file.copy(demofile("json"), file.path(file_path, "demo.json"))

  paper <- read(file_path)
  expect_true(.is_paper(paper))
})

test_that("read - recursive", {
  skip_no_psychsci()
  # set up temp
  a <- file.path(withr::local_tempdir(), "a")
  b1 <- file.path(a, "b1")
  b2 <- file.path(a, "b2")
  dir.create(a)
  dir.create(b1)
  dir.create(b2)

  sink <- paper_write(psychsci[[1]], save_path = a )
  sink <- paper_write(psychsci[[1]], save_path = b1)
  sink <- paper_write(psychsci[[2]], save_path = b1)
  sink <- paper_write(psychsci[[3]], save_path = b1)
  sink <- paper_write(psychsci[[3]], save_path = b2)

  # no recursive ----
  paper <- read(a)
  expect_equal(paper$paper_id, psychsci[[1]]$paper_id)

  paper <- read(b1)
  expect_equal(paper_id(paper), paper_id(psychsci[1:3]))

  # recursive ----
  # the same paper in two folders: the second copy is renamed "~2" (U208)
  expect_warning(paper <- read(a, recursive = TRUE), "shared a paper_id")
  expect_equal(length(paper), 5)
  # read(recursive = TRUE) lists files via list.files(..., recursive = TRUE),
  # which returns paths in alphabetical order -- derive the expectation the
  # same way rather than hardcoding a paper-id-dependent pattern.
  exp <- list.files(a, pattern = "\\.json$", recursive = TRUE, full.names = TRUE) |>
    sort() |>
    basename() |>
    gsub("\\.json$", "", x = _)
  exp <- ifelse(duplicated(exp), paste0(exp, "~2"), exp)
  expect_equal(paper_id(paper), exp)
})

test_that("read - single paper", {
  file_path <- demofile("json")
  paper <- read(file_path)

  expect_s3_class(paper, "scivrs_paper")
  expect_true(paper_validate(paper))

  # check for no urls ending in .
  end_dot <- grepl("\\.$", paper$url$href)
  expect_true(all(!end_dot))
  expect_true(all(is.na(paper$figure$image)))
})

# test_that("read - images", {
#   file_path <- system.file("demos/to_err_is_human.json", package = "metacheck")
#   paper <- read(file_path, include_images = TRUE)
#
#   expect_true(paper_validate(paper))
#   expect_true(all(!is.na(paper$figure$image)))
# })

test_that("read - vector of paths", {
  file_path <- demofile("json")
  paper <- read(file_path)

  file_path <- c(
    demofile("json"),
    test_path("fixtures", "psychsci", "0956797613520608.json")
  )
  papers <- read(file_path)
  expect_s3_class(papers, "scivrs_paperlist")
  expect_true(paper_validate(papers[[1]]))
  expect_true(paper_validate(papers[[2]]))

  expect_equal(paper, papers[[1]])
  expect_equal(names(papers),
               c(papers[[1]]$paper_id, papers[[2]]$paper_id))
})

test_that("read - directory", {
  file_path <- test_path("fixtures", "psychsci")
  papers <- read(file_path)
  expect_s3_class(papers, "scivrs_paperlist")
  expect_true(paper_validate(papers[[1]]))
  expect_true(paper_validate(papers[[2]]))
  expect_true(paper_validate(papers[[3]]))
})

test_that("read - a file of another kind gives a warning; extensions in capitals are found in a folder", {
  pdf <- withr::local_tempfile(fileext = ".pdf")
  writeLines("%PDF-1.5", pdf)
  expect_warning(papers <- read(pdf), "not a JSON, XML or DOCX file")
  expect_equal(length(papers), 0)

  dir <- withr::local_tempdir()
  file.copy(demofile("xml"), file.path(dir, "PAPER.XML"))
  paper <- read(dir)
  expect_s3_class(paper, "scivrs_paper")

  # the JSON file is read, not the XML file of the same name
  file.copy(demofile("json"), file.path(dir, "PAPER.JSON"))
  paper <- read(dir)
  expect_s3_class(paper, "scivrs_paper")
})

test_that("read - a folder names the papers it does not read (a PDF, a web page)", {
  dir <- withr::local_tempdir()
  file.copy(demofile("xml"), file.path(dir, "a.xml"))
  writeLines("%PDF-1.5", file.path(dir, "b.pdf"))
  writeLines("<html><body><p>x</p></body></html>", file.path(dir, "c.html"))
  # data and images in the folder are not papers: no word about them
  writeLines("x,y", file.path(dir, "d.csv"))
  expect_warning(paper <- read(dir), "Not read, as not a JSON, XML or DOCX file: b.pdf, c.html$")
  expect_s3_class(paper, "scivrs_paper")
  expect_equal(paper$paper_id, "a")

  # in a subfolder, with recursive = TRUE, the path within the folder is named
  sub <- file.path(dir, "sub")
  dir.create(sub)
  writeLines("%PDF-1.5", file.path(sub, "e.PDF"))
  expect_warning(papers <- read(dir, recursive = TRUE), "b.pdf, c.html, sub/e.PDF$")

  # a folder with no paper metacheck reads: the warning and the message
  only <- withr::local_tempdir()
  writeLines("%PDF-1.5", file.path(only, "b.pdf"))
  expect_message(
    expect_warning(papers <- read(only), "b.pdf"),
    "No JSON, XML or DOCX files found")
  expect_equal(length(papers), 0)

  # a folder with only data: the message alone
  data_only <- withr::local_tempdir()
  writeLines("x,y", file.path(data_only, "d.csv"))
  expect_no_warning(expect_message(read(data_only), "No JSON, XML or DOCX files found"))
})

test_that("a JSON file that is not a paper is refused with a clear message (#499)", {
  f <- withr::local_tempfile(fileext = ".json")
  for (txt in c("{}", "[]", '{"foo": 1}', '{"paper_id": ""}')) {
    writeLines(txt, f)
    expect_error(metacheck:::.read_bibr(f), "is not bibr output", fixed = TRUE)
    # read() skips it with a warning instead of returning a paper without an id
    expect_warning(p <- read(f), "is not bibr output")
    expect_length(p, 0)
  }
})

test_that("module_run reports the module's own error for a paper without an id (#499)", {
  p <- paper()
  p$paper_id <- character(0)
  p$info <- data.frame(title = "x")
  # paper_id() itself fails on such a paper
  expect_error(paper_id(p))
  # the module's error is the one reported, not paper_id()'s
  err <- tryCatch(module_run(p, "power"), error = function(e) conditionMessage(e))
  expect_match(err, "Running the module 'power' produced errors", fixed = TRUE)
})

test_that("a legacy bibr file without bib has no references, not its bib_match rows (U25)", {
  # data$bib matched data$bib_match by its prefix
  f <- withr::local_tempfile(fileext = ".json")
  writeLines('{"paper_id": "p1", "info": {"title": "T"}, "bib_match": [{"bib_id": 1, "title": "Matched"}]}', f)
  p <- suppressWarnings(read(f))
  expect_equal(nrow(p$bib), 0)
})

test_that(".repair_links joins links split by a space, for every reader", {
  x <- c(
    "Code is on https://github.com/ seantuck12/MODISTools for all.",
    "See https://github.com/nardus/zoonotic_ rank/tree/main/FigureData and more.",
    "doi 10.6084/m9.figshare. 19518898 and https://doi. org/ 10.1002/ zoo.21834",
    "github. com/ etldrz/phage and https:// doi.org/10.1/x"
  )
  expect_equal(metacheck:::.repair_links(x), c(
    "Code is on https://github.com/seantuck12/MODISTools for all.",
    "See https://github.com/nardus/zoonotic_rank/tree/main/FigureData and more.",
    "doi 10.6084/m9.figshare.19518898 and https://doi.org/10.1002/zoo.21834",
    "github.com/etldrz/phage and https://doi.org/10.1/x"
  ))
})

test_that(".repair_links keeps the letters as written", {
  x <- "Data: https://doi. ORG/ 10.17605/OSF. IO/ CY68W and GITHUB. COM/x/y."
  expect_equal(metacheck:::.repair_links(x),
               "Data: https://doi.ORG/10.17605/OSF.IO/CY68W and GITHUB.COM/x/y.")
})

test_that(".repair_links joins a website's name split before or after any of its dots", {
  x <- c(
    "Pain, 23, 1616-1628. https://doi .org/10.1016/j.jpain.2022.03.1",
    "Materials are at osf .io/abcde and code at github .com/a/b.",
    "Retrieved from http://hdl. handle. net/1911/16324 and http://dx. doi. org/10.1/x",
    "Preregistered (https://aspredicted. org/vp4rg.pdf); https://archive. softwareheritage. org/swh:1:dir:1"
  )
  expect_equal(metacheck:::.repair_links(x), c(
    "Pain, 23, 1616-1628. https://doi.org/10.1016/j.jpain.2022.03.1",
    "Materials are at osf.io/abcde and code at github.com/a/b.",
    "Retrieved from http://hdl.handle.net/1911/16324 and http://dx.doi.org/10.1/x",
    "Preregistered (https://aspredicted.org/vp4rg.pdf); https://archive.softwareheritage.org/swh:1:dir:1"
  ))
})

test_that(".repair_links leaves a website's name without a '/' after it as written", {
  x <- c("Data are available at datadryad. org for production of results.",
         "Software: github. com;2022.",
         "We use the OSF .io file format.")
  expect_equal(metacheck:::.repair_links(x), x)
})

test_that(".repair_links takes GROBID's temporary folder and Check Point wrappers out of links (#634)", {
  x <- c(
    "found in file://localhost/opt/grobid/grobid-home/tmp/10.5281/zenodo.15527338. More",
    "accessed at file://localhost/opt/grobid/grobid-home/tmp/www.osf.io/qknug.",
    "(Study 1: https://protect.checkpoint.com/v2/___https://osf.io/qby5j___.YzJ1OnN0b255YnJvb2s6YzpnOjY5 and"
  )
  expect_equal(metacheck:::.repair_links(x), c(
    "found in 10.5281/zenodo.15527338. More",
    "accessed at www.osf.io/qknug.",
    "(Study 1: https://osf.io/qby5j and"
  ))
})

test_that(".repair_links leaves a space before an ordinary word", {
  x <- c(
    "Data are in Zenodo https://zenodo.org/ with doi: 10.5281/zenodo.3876533.",
    "Available at figshare.com/ upon request and aspredicted.org/ Clinical trials.",
    "The variable my_ var is not a link.",
    NA
  )
  expect_equal(metacheck:::.repair_links(x), x)
})

test_that(".paper_repair_text moves the positions of items after a removed space", {
  p <- paper("t")
  s <- "See https://github.com/ owner/repo and https:// doi.org/ 10.1/x (Smith, 2020)."
  p$text <- data.frame(text = s, text_id = 1L)
  at <- function(x) regexpr(x, s, fixed = TRUE)[[1]] - 1L
  p$url <- data.frame(url_id = 1L, text_id = 1L, start = at("https:// doi"),
                      end = at("10.1/x") + 6L)
  p$xref <- data.frame(xref_id = 1L, text_id = 1L, start = at("Smith"),
                       end = at("Smith") + 11L)
  q <- metacheck:::.paper_repair_text(p)
  expect_equal(q$text$text,
               "See https://github.com/owner/repo and https://doi.org/10.1/x (Smith, 2020).")
  expect_equal(substr(q$text$text, q$url$start + 1, q$url$end), "https://doi.org/10.1/x")
  expect_equal(substr(q$text$text, q$xref$start + 1, q$xref$end), "Smith, 2020")
})

test_that(".repair_links repairs wrapped 4TU.ResearchData UUID DOIs and dataset links", {
  x <- c(
    "4TU.ResearchData dataset. https://doi.org/10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199.",
    "Multi-wrap: https://doi. org/ 10.4121/ 6ec9e536- afd3- 468a-\n9ca3- 8a5b5ad3c199.v1 (see note).",
    "Legacy label: 10.4121/UUID: 04b25e70-1234- 5678-9abc- DEF012345678, archived.",
    "Dataset page: https://data.4tu.nl/datasets/ decee3aa-f7e7- 4cbe-b320-15c0d3fc8504/1."
  )
  expect_equal(metacheck:::.repair_links(x), c(
    "4TU.ResearchData dataset. https://doi.org/10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199.",
    "Multi-wrap: https://doi.org/10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199.v1 (see note).",
    "Legacy label: 10.4121/UUID:04b25e70-1234-5678-9abc-DEF012345678, archived.",
    "Dataset page: https://data.4tu.nl/datasets/decee3aa-f7e7-4cbe-b320-15c0d3fc8504/1."
  ))

  # researchdata4tu_links() gets the full UUID after repair (not the leading digit "6")
  p <- test_paper(text = x[[1]])
  p <- metacheck:::.paper_repair_text(p)
  links <- researchdata4tu_links(p)
  expect_equal(links$researchdata4tu_id, "6ec9e536-afd3-468a-9ca3-8a5b5ad3c199")

  # Even when paper$url$href holds a truncated hyperlink alongside the wrapped
  # text, .researchdata4tu_id() does not misread the prefix as article "6" and
  # .repo_links_tidy() collapses the truncated prefix into the repaired UUID
  p_trunc <- test_paper(
    text = x[[1]],
    url = "https://doi.org/10.4121/6ec9e536-afd3-"
  )
  p_trunc <- metacheck:::.paper_repair_text(p_trunc)
  links_trunc <- researchdata4tu_links(p_trunc)
  expect_equal(
    unname(links_trunc$researchdata4tu_id[!is.na(links_trunc$researchdata4tu_id)]),
    "6ec9e536-afd3-468a-9ca3-8a5b5ad3c199"
  )
  tidy_trunc <- metacheck:::.repo_links_tidy(
    data.frame(paper_id = links_trunc$paper_id,
               repo_url = links_trunc$researchdata4tu_url,
               repo_type = "researchdata4tu"),
    p_trunc
  )
  expect_equal(nrow(tidy_trunc), 1L)
  expect_equal(
    tidy_trunc$repo_url,
    "https://doi.org/10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199"
  )
})

test_that(".repair_links leaves discretionary line-break hyphens in other DOIs untouched", {
  x <- c(
    "See 10.1371/jour- nal.pone.0176706 for the original study.",
    "Archived at 10.5281/ze- nodo.10207005 and 10.5061/dry- ad.0cfxp.",
    "Also 10.1016/j.bio- psych.2007.05.018.",
    "Truncated UUID: 10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c19.",
    "Overlong trailing hex: 10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199a.",
    "Non-4TU host: https://evil.data.4tu.nl/datasets/decee3aa-f7e7- 4cbe-b320-15c0d3fc8504.",
    "Embedded path lookalike: https://example.org/data.4tu.nl/datasets/decee3aa-f7e7- 4cbe-b320-15c0d3fc8504.",
    "Extended hyphen suffix: 10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199-supplement.",
    "Extended underscore suffix: 10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199_raw.",
    "Sentence break before version-like word: 10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199. v1 was used."
  )
  expect_equal(metacheck:::.repair_links(x), x)
})

test_that(".paper_repair_text shifts offsets after repairing a wrapped 4TU UUID DOI", {
  p <- paper("t")
  s <- "Data: https://doi.org/10.4121/6ec9e536-afd3- 468a-9ca3-8a5b5ad3c199 (van Vliet, 2025)."
  p$text <- data.frame(text = s, text_id = 1L)
  at <- function(x) regexpr(x, s, fixed = TRUE)[[1]] - 1L
  p$url <- data.frame(url_id = 1L, text_id = 1L, start = at("https://doi"),
                      end = at("8a5b5ad3c199") + 12L)
  p$xref <- data.frame(xref_id = 1L, text_id = 1L, start = at("van Vliet"),
                       end = at("2025") + 4L)
  q <- metacheck:::.paper_repair_text(p)
  expect_equal(
    q$text$text,
    "Data: https://doi.org/10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199 (van Vliet, 2025)."
  )
  expect_equal(
    substr(q$text$text, q$url$start + 1, q$url$end),
    "https://doi.org/10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199"
  )
  expect_equal(substr(q$text$text, q$xref$start + 1, q$xref$end), "van Vliet, 2025")
})

test_that(".repair_bib_dois joins a reference's DOI with the DOI the reader found (#459)", {
  s <- c(
    "Main text: see 10.5281/zenodo.76187 49 here.",
    "Smith (2024). Data. Zenodo. https:// doi. org/ 10. 5281/ ZENODO. 13986711",
    "Lee (2021). Data. https://doi.org/10.5061/dryad.7d7wm 3806",
    "Kim (2020). Text. https://doi.org/10.1016/j.cell.2017.10.041"
  )
  bib <- data.frame(doi = c("10.5281/ZENODO.13986711", "10.5061/dryad.7d7wm3806",
                            "10.1016/j.cell.2017.10.041"), text_id = 2:4)
  expect_equal(metacheck:::.repair_bib_dois(s, 1:4, bib), c(
    s[[1]],
    "Smith (2024). Data. Zenodo. https:// doi. org/ 10.5281/ZENODO.13986711",
    "Lee (2021). Data. https://doi.org/10.5061/dryad.7d7wm3806",
    s[[4]]
  ))
  # a space before a capitalised word stays: the reader's DOI took in the
  # next reference's author; the spaces before it are still removed
  s <- "Lee (1990). Vision Res. 10.1016/0042- 6989(90)90173-I Cao, X. (2001)."
  bib <- data.frame(doi = "10.1016/0042-6989(90)90173-ICao", text_id = 1L)
  expect_equal(metacheck:::.repair_bib_dois(s, 1L, bib),
               "Lee (1990). Vision Res. 10.1016/0042-6989(90)90173-I Cao, X. (2001).")
  # a DOI written twice is left alone
  s <- "Ann (1994). Med Biol Eng. 10.1007/BF025 10705 10.1007/BF02510705"
  bib <- data.frame(doi = "10.1007/BF0251070510.1007/BF02510705", text_id = 1L)
  expect_equal(metacheck:::.repair_bib_dois(s, 1L, bib), s)
  # the DOI of an old Wiley article, percent-encoded in print and decoded in the
  # bib table
  s <- "Lee (1999). Int J Cancer. 10 . 1 0 0 2 / ( s i c i ) 1 0 9 7 - 0 2 1 5 ( 1 9 9 9 ) 8 1 : 5 % 3 C 8 2 9 : : a i d - i j c 2 6 % 3 E 3 . 0 . c o ; 2 - 3."
  bib <- data.frame(doi = "10.1002/(sici)1097-0215(1999)81:5<829::aid-ijc26>3.0.co;2-3", text_id = 1L)
  expect_equal(metacheck:::.repair_bib_dois(s, 1L, bib),
               "Lee (1999). Int J Cancer. 10.1002/(sici)1097-0215(1999)81:5%3C829::aid-ijc26%3E3.0.co;2-3.")
  s <- "Ann (1994). Med Biol Eng. 10.1007/BF025 10705 10.1007/BF02510705"
  # no bib table, or one without DOIs
  expect_equal(metacheck:::.repair_bib_dois(s, 1L, NULL), s)
  expect_equal(metacheck:::.repair_bib_dois(s, 1L, data.frame(doi = NA, text_id = 1L)), s)
})

test_that(".paper_repair_text joins references' DOIs after the link rules (#459)", {
  p <- paper("t")
  s <- "Lee (2021). Data. https:// doi. org/ 10. 5061/ dryad. 7d7wm 3806 (Lee, 2021)."
  p$text <- data.frame(text = s, text_id = 1L)
  p$bib <- data.frame(bib_id = 1L, doi = "10.5061/dryad.7d7wm3806", text_id = 1L)
  at <- function(x) regexpr(x, s, fixed = TRUE)[[1]] - 1L
  p$url <- data.frame(url_id = 1L, text_id = 1L, start = at("https"),
                      end = at("3806") + 4L)
  p$xref <- data.frame(xref_id = 1L, text_id = 1L, start = at("Lee, 2021"),
                       end = at("Lee, 2021") + 9L)
  q <- metacheck:::.paper_repair_text(p)
  expect_equal(q$text$text,
               "Lee (2021). Data. https://doi.org/10.5061/dryad.7d7wm3806 (Lee, 2021).")
  expect_equal(substr(q$text$text, q$url$start + 1, q$url$end),
               "https://doi.org/10.5061/dryad.7d7wm3806")
  expect_equal(substr(q$text$text, q$xref$start + 1, q$xref$end), "Lee, 2021")
  # a second repair changes nothing
  expect_equal(metacheck:::.paper_repair_text(q)$text$text, q$text$text)
})

# a manuscript's text with a line number after every 80 characters or so
.numbered_lines <- function(from, to) {
  line <- "the participants in this study read each of the short texts on the screen and"
  vapply(from:to, \(k) paste(line, k), character(1))
}

test_that(".repair_line_numbers removes a manuscript's line numbers (#648)", {
  s <- c(paste(.numbered_lines(100, 120), collapse = " "),
         "The effect was large, t(118) = 7.35, p < 121 .001, in the 250 children.",
         paste(.numbered_lines(122, 140), collapse = " "))
  out <- metacheck:::.repair_line_numbers(s)
  expect_false(any(grepl("\\b1[0-4]\\d\\b", out[-2], perl = TRUE)))
  expect_equal(out[[2]], "The effect was large, t(118) = 7.35, p < .001, in the 250 children.")
  expect_equal(out[[1]], paste(rep("the participants in this study read each of the short texts on the screen and",
                                   21), collapse = " "))
  # NA stays NA
  expect_equal(metacheck:::.repair_line_numbers(c(s, NA))[[4]], NA_character_)
  # the last line of a paragraph can be short
  s <- c(paste(.numbered_lines(100, 120), collapse = " "), "and at the end. 121",
         "122 The next paragraph", paste(.numbered_lines(123, 140), collapse = " "))
  out <- metacheck:::.repair_line_numbers(s)
  expect_equal(out[2:3], c("and at the end.", "The next paragraph"))
})

test_that(".line_step_ok takes a line's distance, and one short line (#648)", {
  expect_equal(metacheck:::.line_step_ok(c(1L, 1L, 1L, 2L, 2L, 3L), c(12, 80, 200, 30, 160, 600)),
               c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE))
})

test_that(".repair_line_numbers removes runs and the line numbers beside them (#648)", {
  line <- "the participants in this study read each of the short texts on the screen and"
  s <- c("There was no main effect of 918 919 920 921 922 cue type, F(2, 80) = 0.01.",
         paste(line, "923", line, "924 the end."),
         # not a line number: a table row, an amount, and numbers far off
         paste("Age 25-34 1169 925 21.4 and", line, "926 an estimated 927 million people."),
         "Tables 1 2 3 4 5 and the years 2011 2012 2013 2014 2015 stay.")
  out <- metacheck:::.repair_line_numbers(s)
  expect_equal(out[[1]], "There was no main effect of cue type, F(2, 80) = 0.01.")
  expect_equal(out[[2]], paste(line, line, "the end."))
  expect_equal(out[[3]], paste("Age 25-34 1169 925 21.4 and", line, "an estimated 927 million people."))
  expect_equal(out[[4]], s[[4]])
})

test_that(".repair_line_numbers leaves a text without line numbers alone (#648)", {
  s <- c("We tested 120 children and 130 adults in 2020.",
         "Of these, 140 children and 150 adults came back, and 160 did not.",
         "Table 2 shows the 170 tests, and Study 3 the other 180.",
         .numbered_lines(1, 20))
  expect_equal(metacheck:::.repair_line_numbers(s), s)
  expect_equal(metacheck:::.repair_line_numbers(character(0)), character(0))
})

test_that(".paper_repair_text moves positions after a removed line number (#648)", {
  p <- paper("t")
  s <- c(paste(.numbered_lines(100, 125), collapse = " "),
         "As shown in the earlier studies of reading with the same kind of short 126 texts (Smith, 2020).")
  p$text <- data.frame(text = s, text_id = 1:2)
  at <- regexpr("Smith", s[[2]], fixed = TRUE)[[1]] - 1L
  p$xref <- data.frame(xref_id = 1L, text_id = 2L, start = at, end = at + 11L)
  q <- metacheck:::.paper_repair_text(p)
  expect_equal(q$text$text[[2]],
               "As shown in the earlier studies of reading with the same kind of short texts (Smith, 2020).")
  expect_equal(substr(q$text$text[[2]], q$xref$start + 1, q$xref$end), "Smith, 2020")
})
