# bibr export schema 12.x: read, and write with paper_write(schema_version)

bibr12 <- function(name) test_path("fixtures", "bibr12", paste0(name, ".json"))

test_that("read a bibr 12.0 export", {
  path <- bibr12("PMC4383902")
  json <- jsonlite::read_json(path)
  paper <- read(path)

  expect_s3_class(paper, "scivrs_paper")
  expect_true(paper_validate(paper))
  expect_equal(paper$paper_id, "PMC4383902")

  # metadata and source make the info table
  expect_equal(paper$info$title, json$metadata$title)
  expect_equal(paper$info$doi, "10.1093/nar/gku1061")
  expect_equal(paper$info$abstract, json$metadata$abstract)
  expect_equal(paper$info$file_name, "PMC4383902.xml")
  expect_equal(paper$info$sha256, json$source$sha256)
  expect_equal(paper$info$input_format, "jats")
  expect_equal(paper$info$schema_version, "12.0")

  # a group author, and the affiliation table
  expect_equal(paper$author$literal, "The Europe PMC Consortium")
  expect_true(is.na(paper$author$family))
  expect_equal(nrow(paper$affiliation), 4)
  expect_equal(paper$affiliation$author_ids[[1]], 1L)

  # sections in order, and the sentences
  expect_equal(paper$section$section_id, seq_along(json$section))
  expect_equal(paper$section$header,
               vapply(json$section, \(s) s$header, character(1)))
  expect_equal(paper$text$text, vapply(json$text, \(t) t$text, character(1)))

  # references, and a citation that resolves to its reference
  expect_equal(paper$bib$bib_id, 1:17)
  cite <- paper$xref[paper$xref$xref_type == "bib", ][1, ]
  expect_equal(cite$contents, "(1)")
  expect_match(paper$text$text[[cite$text_id]], "NAR database issue (1)",
               fixed = TRUE)
  ref <- paper$bib[paper$bib$bib_id == cite$target_id, ]
  expect_equal(ref$title, "UKPMC: a full text article resource for the life sciences")
  expect_equal(ref$doi, "10.1093/nar/gkq1063")

  # a figure: label, caption and its caption row, which has no section
  fig <- paper$figure[1, ]
  expect_equal(fig$label, "1")
  expect_match(fig$caption, "^Figure 1\\. \\(a\\) Total scope of content")
  expect_equal(paper$text$text[[fig$text_id]], fig$caption)
  expect_true(is.na(paper$text$section_id[[fig$text_id]]))
  expect_in(fig$section_id, paper$section$section_id)
  ref <- paper$xref[paper$xref$xref_type == "figure", ][1, ]
  expect_equal(ref$contents, "Figure 1a")
  expect_equal(ref$target_id, fig$figure_id)

  # a footnote
  expect_equal(paper$footnote$label, "\u2020")
  note <- paper$text[paper$footnote$text_id, ]
  expect_match(note$text, "list of authors of the Europe PMC Consortium")
  expect_true(is.na(note$section_id))

  # no caption or footnote pseudo-sections: every section holds body text
  body <- paper$text[!paper$text$text_id %in%
                       c(paper$figure$text_id, paper$footnote$text_id), ]
  expect_false(anyNA(body$section_id))

  # text search still finds captions and footnotes
  found <- text_search(paper, "list of authors of the Europe PMC Consortium")
  expect_equal(found$text_id, paper$footnote$text_id)

  # how the paper was made
  expect_equal(paper$extraction$producer$name, "bibr")
  expect_null(paper$extraction$converter)
  expect_equal(paper$extraction$warnings[[1]]$code, "STATEMENT_LEXICAL_FALLBACK")
})

test_that("read a bibr 12.0 table", {
  paper <- read(bibr12("probe_html"))
  expect_true(paper_validate(paper))

  tbl <- paper$table[1, ]
  expect_equal(tbl$label, "1")
  expect_equal(tbl$caption, "Table 1. Values")
  expect_equal(paper$text$text[[tbl$text_id]], "Table 1. Values")
  expect_true(is.na(paper$text$section_id[[tbl$text_id]]))
  expect_equal(paper$table$contents[[1]], list(c("A", "B"), c("1", "2")))

  # references that name no row have no target
  sup <- paper$xref[paper$xref$xref_type %in% c("equation", "section",
                                                 "supplementary"), ]
  expect_equal(nrow(sup), 4)
  expect_true(all(is.na(sup$target_id)))
})

test_that("read bibr 12.0 statistics, matches and images", {
  paper <- read(bibr12("full"))
  expect_true(paper_validate(paper))

  # metacheck keeps degrees of freedom in parentheses; 12.x writes "28"
  expect_equal(paper$eq$df, "(28)")
  expect_equal(paper$eq$verbatim, "t(28) = 3.42")

  # match tables, with the given/family columns metacheck's modules read
  expect_equal(paper$info_match$score, 0.99)
  expect_equal(paper$bib_match$author[[1]][[1]]$family, "Smith")
  expect_equal(paper$bib_match$authors[[1]],
               data.frame(given = "Jane", family = "Smith"))
  expect_equal(paper$affiliation_match$service_id, "https://ror.org/0abcde123")
  expect_equal(paper$funding_match$funder_doi, "10.13039/100000001")

  # figure images are dropped unless asked for
  docx <- read(bibr12("probe_docx"))
  expect_true(is.na(docx$figure$image))
  docx <- read(bibr12("probe_docx"), include_images = TRUE)
  expect_match(docx$figure$image, "^data:image/png;base64,")
})

test_that("modules read citations of bibr 12.x papers", {
  paper <- read(bibr12("PMC4383902"))
  n_cite <- sum(paper$xref$xref_type == "bib")

  mo <- module_run(paper, "ref_consistency")
  expect_equal(mo$summary_table$n_bib, 17)
  expect_equal(mo$summary_table$n_xrefs, n_cite)
})

test_that("ref_accuracy scores bibr 12.x matches 0-1", {
  paper <- read(bibr12("full"))
  # a reference without a DOI, and a title-search match scoring 0.98 with one
  paper$bib$doi <- NA_character_
  paper$bib$text_id <- 2L
  expect_equal(paper$bib_match$score, 0.98)

  mo <- module_run(paper, "ref_accuracy")
  expect_match(paste(mo$report, collapse = "\n"), "10.1234/prior", fixed = TRUE)

  # after add_bib_match() refreshes the paper, its scores are CrossRef
  # relevance scores: 60 is below the default suggest_score of 70, but a
  # match with the cited title, authors, year and journal is suggested
  # whatever its score (Crossref scores short references low)
  paper$bib_match$score <- 60
  mo <- module_run(paper, "ref_accuracy")
  expect_true(mo$table$doi_suggested)
})

test_that("a later bibr 12.x file reads, ignoring keys it does not know", {
  json <- jsonlite::read_json(bibr12("probe_html"))
  json$schema_version <- "12.1"
  json$new_table <- list(list(new_id = 1L))
  json$metadata$new_field <- "new"
  json$text[[1]]$new_field <- "new"
  json$extraction$new_block <- list(new_field = "new")
  path <- file.path(withr::local_tempdir(), "probe_html.json")
  jsonlite::write_json(json, path, auto_unbox = TRUE, null = "null")

  paper <- read(path)
  orig <- read(bibr12("probe_html"))
  expect_true(paper_validate(paper))
  expect_equal(paper$info$schema_version, "12.1")
  expect_equal(names(paper), names(orig))
  expect_equal(paper$info$title, orig$info$title)
  expect_equal(paper$text, orig$text)
  expect_equal(paper$extraction$new_block, list(new_field = "new"))
})

test_that("read a bibr 12.1 export from the ScienceVerse Platform", {
  path <- bibr12("platform_12_1")
  json <- jsonlite::read_json(path)
  paper <- read(path)

  expect_s3_class(paper, "scivrs_paper")
  expect_true(paper_validate(paper))
  expect_equal(paper$paper_id, "08be289905897e61")

  # metadata and source make the info table
  expect_equal(paper$info$schema_version, "12.1")
  expect_equal(paper$info$title, json$metadata$title)
  expect_equal(paper$info$journal, "Open Research Europe")
  expect_equal(paper$info$keywords[[1]], unlist(json$metadata$keywords))
  expect_equal(paper$info$sha256, json$source$sha256)
  expect_equal(paper$info$bibr_version, "0.5.1")

  # extraction.fields, which 12.1 adds, says why the DOI is missing
  expect_true(is.na(paper$info$doi))
  expect_equal(paper$extraction$fields$doi$state, "abstained")
  expect_equal(paper$extraction$fields$doi$issues[[1]], "VAL_DOI_AMBIGUOUS")
  expect_equal(paper$extraction$fields$title$state, "extracted")

  # a citation resolves to its reference by target_id; its xref_id is the
  # row's own key, which no reference has
  cite <- paper$xref[paper$xref$xref_type == "bib", ][1, ]
  expect_equal(cite$contents, "Paulin, 2020")
  expect_match(paper$text$text[[cite$text_id]], "Paulin, 2020", fixed = TRUE)
  ref <- paper$bib[paper$bib$bib_id == cite$target_id, ]
  expect_equal(ref$title, "An overview of ten years of liquid democracy research")
  expect_false(cite$xref_id %in% paper$bib$bib_id)

  # the table caption and the note under it are text rows with no section
  tbl <- paper$table[1, ]
  expect_equal(tbl$label, "1")
  expect_equal(paper$text$text[[tbl$text_id]], tbl$caption)
  expect_true(is.na(paper$text$section_id[[tbl$text_id]]))
  expect_match(paper$text$text[[paper$footnote$text_id]], "^Note: All metrics")
  expect_true(is.na(paper$text$section_id[[paper$footnote$text_id]]))

  # every citation counts
  mo <- module_run(paper, "ref_consistency")
  expect_equal(mo$summary_table$n_bib, 10)
  expect_equal(mo$summary_table$n_xrefs, 28)
})

test_that("a bibr export from a later 12.x reads, with what it adds", {
  # bibr's policy for 12.x: a later minor version adds optional keys and enum
  # values, and a reader keeps what it knows
  json <- jsonlite::read_json(bibr12("platform_12_1"))
  json$schema_version <- "12.3"
  json$notes <- list(added_in = "12.3")
  json$section[[1]]$section_type <- "preregistration"
  json$extraction$fields$data_availability <- list(state = "extracted")
  path <- file.path(withr::local_tempdir(), "platform_12_3.json")
  jsonlite::write_json(json, path, auto_unbox = TRUE, null = "null",
                       digits = NA)

  paper <- read(path)
  orig <- read(bibr12("platform_12_1"))
  expect_true(paper_validate(paper))
  expect_equal(paper$info$schema_version, "12.3")
  expect_equal(names(paper), names(orig))
  expect_equal(paper$section$section_type[[1]], "preregistration")
  expect_equal(paper$text, orig$text)
  expect_equal(paper$xref, orig$xref)
  expect_equal(paper$extraction$fields$data_availability$state, "extracted")
})

test_that("a file in metacheck's older form is brought to the 12.x form", {
  # the demo paper as it was stored before (bibr 10.0, made from Grobid's
  # output), and the same paper made anew from that output
  old <- test_path("fixtures", "formats", "bibr10_to_err_is_human.json")
  paper <- read(old)
  new <- .grobid_to_bibr(demofile("xml"))
  expect_true(paper_validate(paper))
  expect_true(.is_bibr12(paper))
  expect_equal(paper$extraction$producer$name, "grobid")
  expect_equal(paper$extraction$warnings[[1]]$code, "METACHECK_FROM_OLDER_FORM")
  expect_equal(paper$info$title, new$info$title)
  expect_setequal(names(paper), names(new))
  for (tbl in names(new)) {
    if (is.data.frame(new[[tbl]])) expect_setequal(names(paper[[tbl]]), names(new[[tbl]]))
  }
  # numbered from 1, and a citation names the row it cites in target_id
  expect_equal(paper$section, new$section)
  expect_equal(paper$bib$bib_id, 1:5)
  cols <- c("xref_id", "target_id", "xref_type", "contents", "text_id")
  expect_equal(paper$xref[cols], new$xref[cols])
  # captions and footnotes: text without a section that the tables point at
  expect_equal(paper$figure$label, new$figure$label)
  expect_true(all(is.na(paper$text$section_id[paper$text$text_id %in%
    c(paper$figure$text_id, paper$table$text_id, paper$footnote$text_id)])))
  expect_equal(nrow(paper$footnote), 1)
  # the Crossref matches that were stored
  expect_equal(paper$bib_match$bib_id, 2:4)
  expect_equal(paper$bib_match$service, rep("crossref", 3))

  # another older layout (here: sentences without ids) is not read
  other <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(paper_id = "other", info = list(title = "T"),
         text = data.frame(text = "A sentence.", section = "intro")),
    other, auto_unbox = TRUE)
  expect_error(.read_bibr(other),
               "older form of bibr output that metacheck no longer reads")

  # a folder can hold both
  dir <- withr::local_tempdir()
  file.copy(old, file.path(dir, "demo.json"))
  file.copy(bibr12("platform_12_1"), file.path(dir, "platform.json"))
  papers <- read(dir)
  expect_length(papers, 2)
  expect_equal(unname(vapply(papers, .is_bibr12, logical(1))), c(TRUE, TRUE))
})

test_that("only bibr schema 12.x and 13.x are read from files with a schema_version", {
  json <- jsonlite::read_json(bibr12("probe_html"))
  path <- file.path(withr::local_tempdir(), "v11.json")

  json$schema_version <- "11.0"
  jsonlite::write_json(json, path, auto_unbox = TRUE, null = "null")
  expect_error(.read_bibr(path), paste(
    "schema 11.0 is not supported.*reads schema 12.x and 13.x.*\\(v11\\.json\\)\\.",
    "Extract the paper again with a bibr version that writes schema 12\\.x or 13\\.x\\.$"
  ))

  json$schema_version <- "14.0"
  jsonlite::write_json(json, path, auto_unbox = TRUE, null = "null")
  expect_error(.read_bibr(path),
               "schema 14.0 is not supported.*Update metacheck, or extract")

  # read() warns with the reason and skips the file
  expect_warning(papers <- read(path),
                 "Could not read v11.json: bibr export schema 14.0")
  expect_length(papers, 0)
  file.copy(bibr12("platform_12_1"), dirname(path))
  expect_warning(paper <- read(dirname(path)), "schema 14.0 is not supported")
  expect_equal(paper$info$schema_version, "12.1")
})

test_that("paper_write writes bibr 12.0 that reads back the same", {
  save_path <- withr::local_tempdir()

  for (name in c("PMC4383902", "probe_html", "full", "preprint")) {
    path <- bibr12(name)
    paper <- read(path)
    json_path <- paper_write(paper, save_path = save_path,
                             schema_version = "12.0")
    if (requireNamespace("jsonvalidate", quietly = TRUE)) {
      expect_valid_bibr12(json_path)
    }

    # nothing is lost: the rewrite differs from bibr's JSON only in converter
    orig <- jsonlite::read_json(path)
    json <- jsonlite::read_json(json_path)
    expect_null(orig$extraction$converter)
    expect_equal(json$extraction$converter,
                 list(name = "metacheck",
                      version = as.character(packageVersion("metacheck")),
                      build_sha = NULL))
    orig$extraction["converter"] <- NULL
    json$extraction["converter"] <- NULL
    expect_equal(json, orig)

    # and it reads back the same paper
    paper2 <- read(json_path)
    paper$extraction["converter"] <- NULL
    paper2$extraction["converter"] <- NULL
    expect_equal(paper2, paper)
  }

  # images are kept when read with them
  paper <- read(bibr12("probe_docx"), include_images = TRUE)
  json_path <- paper_write(paper, save_path = save_path,
                           schema_version = "12.0")
  expect_equal(jsonlite::read_json(json_path)$figure,
               jsonlite::read_json(bibr12("probe_docx"))$figure)
})

test_that("paper_write keeps its default output", {
  paper <- read(bibr12("probe_html"))
  save_path <- withr::local_tempdir()

  # without schema_version, the paper object is saved as before
  json_path <- paper_write(paper, save_path = save_path)
  json <- jsonlite::read_json(json_path)
  expect_null(json$schema_version)
  expect_equal(json$info[[1]]$title, paper$info$title)

  # a folder that does not exist yet is made, without a warning
  new_folder <- file.path(save_path, "new", "folder")
  expect_no_warning(json_path <- paper_write(paper, save_path = new_folder))
  expect_true(file.exists(json_path))

  # 12.0 needs a 12.x paper
  older <- paper("older")
  older$info$schema_version <- NA_character_
  expect_error(paper_write(older, save_path = save_path,
                           schema_version = "12.0"),
               "metacheck's older format")
  expect_error(paper_write(paper, save_path = save_path,
                           schema_version = "11.0"),
               "schema_version must be NULL, \"12.0\", or \"13.0\"")

  # a paper read from a later 12.x file is not rewritten
  paper$info$schema_version <- "12.1"
  expect_error(paper_write(paper, save_path = save_path,
                           schema_version = "12.0"),
               "read from bibr export schema 12.1")
})

test_that("paper_write converts bib_match rows from add_bib_match()", {
  paper <- read(bibr12("full"))
  # the columns add_bib_match() makes: given/family authors, CrossRef scores
  paper$bib_match <- data.frame(
    bib_id = 1L, service = "crossref", service_id = NA_character_,
    score = 61.7, bib_type = "article", doi = "10.1234/PRIOR",
    title = "A Prior Study", publisher = NA_character_, year = 2020L,
    date = NA_character_, container = "Journal of Things"
  )
  paper$bib_match$authors <- list(data.frame(given = "Jane", family = "Smith"))
  paper$bib_match$editors <- list(data.frame(given = character(0),
                                             family = character(0)))

  json_path <- paper_write(paper, save_path = withr::local_tempdir(),
                           schema_version = "12.0")
  if (requireNamespace("jsonvalidate", quietly = TRUE)) {
    expect_valid_bibr12(json_path)
  }

  json <- jsonlite::read_json(json_path)
  match <- json$bib_match[[1]]
  expect_equal(match$author, list(list(given = "Jane", family = "Smith")))
  expect_null(match$editor)
  expect_null(match$score)
  expect_equal(match$bib_type, "journal_article")
  expect_equal(match$doi, "10.1234/prior")
  codes <- vapply(json$extraction$warnings, \(w) w$code, character(1))
  expect_in("METACHECK_MATCH_SCORE_NOT_0_1", codes)
})

test_that("paper_write keeps the authors of a match added beside bibr's own (#245)", {
  paper <- read(bibr12("full"))
  own <- paper$bib_match
  paper$bib <- paper$bib[c(1, 1), ]
  paper$bib$bib_id <- 1:2
  local_mocked_bindings(crossref_doi = \(doi, ...) {
    out <- data.frame(DOI = "10.1234/new", title = "New")
    out$author <- list(data.frame(given = "Jane", family = "Smith"))
    out
  })
  paper$bib$doi[2] <- "10.1234/new"
  paper <- add_bib_match(paper, replace = FALSE)
  expect_equal(paper$bib_match$title, c(own$title, "New"))

  json_path <- paper_write(paper, save_path = withr::local_tempdir(),
                           schema_version = "12.0")
  match <- jsonlite::read_json(json_path)$bib_match
  expect_equal(match[[1]]$author, lapply(own$author[[1]], \(p) p[lengths(p) > 0]))
  expect_equal(match[[2]]$author, list(list(given = "Jane", family = "Smith")))

  # a reference list made from the records has its authors too
  csl <- paper_to_csl_json(paper, prefer = "record")
  expect_equal(csl[[2]]$title, "New")
  expect_equal(csl[[2]]$author, list(list(family = "Smith", given = "Jane")))
})

test_that("paper_write(schema_version = '12.0') keeps long decimals exactly (U22)", {
  # 15 significant digits changed 0.9411764705882353 into 0.941176470588235
  p <- suppressWarnings(.grobid_to_bibr(demofile("xml"), schema_version = "12.0"))
  p$extraction$diagnostics$citation_linking <- 0.9411764705882353
  d <- withr::local_tempdir()
  p2 <- read(paper_write(p, "a", d, schema_version = "12.0"))
  expect_identical(p2$extraction$diagnostics$citation_linking, 0.9411764705882353)
  expect_equal(.json_exact_doubles(list(a = c(0.1, 0.9411764705882353), b = 0.5)),
               list(a = list(0.1, structure("0.9411764705882353", class = "json")), b = 0.5))
})

test_that("bibr 13.0 exports are read, validated, mirrored into eq, and written cleanly", {
  save_path <- withr::local_tempdir()

  for (name in c("v13_full", "v13_publisher_xml")) {
    path <- bibr12(name)
    paper <- read(path)

    expect_true(.is_bibr12(paper))
    expect_equal(.bibr12_paper_ids(paper), paper$paper_id)
    expect_equal(paper$info$schema_version, "13.0")
    expect_no_warning(expect_true(paper_validate(paper)))
    expect_true(all(c("stat", "equation", "bib_author") %in% names(paper)))
    expect_true("kind" %in% names(paper$text))

    # paper_write(schema_version = "13.0") produces valid strict v13 JSON
    json_path <- paper_write(paper, save_path = save_path, schema_version = "13.0")
    if (requireNamespace("jsonvalidate", quietly = TRUE)) {
      expect_valid_bibr13(json_path)
    }

    # round-trip through read() keeps all v13 tables identical
    paper2 <- read(json_path)
    paper$extraction["converter"] <- NULL
    paper2$extraction["converter"] <- NULL
    expect_equal(paper2, paper)

    # paper_write(schema_version = NULL) round-trips without running v10 upgrade
    obj_path <- paper_write(paper, file_name = paste0(name, "_obj"),
                            save_path = save_path)
    paper3 <- read(obj_path)
    expect_equal(paper3$info$schema_version, "13.0")
    expect_equal(paper3$stat, paper$stat)
    expect_equal(paper3$equation, paper$equation)
    expect_equal(paper3$bib_author, paper$bib_author)
  }

  # v13_full specific checks: stat mirrored into eq with parenthesized df,
  # equation, bib_author, text$kind, and downstream modules
  p <- read(bibr12("v13_full"))
  expect_gt(nrow(p$stat), 0L)
  expect_equal(nrow(p$eq), nrow(p$stat))
  expect_equal(p$eq$eq_id, p$stat$stat_id)
  expect_equal(p$stat$df[[1]], "(28)")
  expect_equal(p$eq$df[[1]], "(28)")
  expect_s3_class(p$equation, "data.frame")
  expect_gt(nrow(p$bib_author), 0L)
  expect_true(all(p$text$kind %in% c("body", "abstract", "caption", "footnote", "reference")))

  # equation rows round-trip through paper_write(schema_version = "13.0")
  p_eq <- p
  p_eq$equation <- data.frame(
    equation_id = 1L, label = "(1)", latex = "E = mc^2",
    section_id = 1L, paragraph_id = 1L, text_id = NA_integer_, page_number = 1L
  )
  eq_path <- paper_write(p_eq, file_name = "v13_with_eq",
                         save_path = save_path, schema_version = "13.0")
  if (requireNamespace("jsonvalidate", quietly = TRUE)) {
    expect_valid_bibr13(eq_path)
  }
  p_eq2 <- read(eq_path)
  expect_equal(nrow(p_eq2$equation), 1L)
  expect_equal(p_eq2$equation$latex, "E = mc^2")
  expect_no_warning(expect_true(paper_validate(p_eq2)))

  # extract_tests() and reference checks work seamlessly on v13
  tests <- extract_tests(p)
  expect_s3_class(tests, "data.frame")
  expect_gt(nrow(tests), 0L)
  rc <- module_run(p, "ref_consistency")
  expect_false(identical(rc$status, "error"))

  # upgrading a 12.0 paper to strict 13.0 produces valid v13 JSON
  p12 <- read(bibr12("full"))
  v13_from_12 <- paper_write(p12, file_name = "full_upgraded_13",
                             save_path = save_path, schema_version = "13.0")
  if (requireNamespace("jsonvalidate", quietly = TRUE)) {
    expect_valid_bibr13(v13_from_12)
  }
  upgraded <- read(v13_from_12)
  expect_equal(upgraded$info$schema_version, "13.0")
  expect_equal(nrow(upgraded$stat), nrow(p12$eq))
  expect_true(all(!is.na(upgraded$text$kind)))
  expect_false("foot" %in% upgraded$xref$xref_type)
  expect_false("supplementary" %in% upgraded$xref$xref_type)
})
