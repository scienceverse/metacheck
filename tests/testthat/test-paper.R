test_that("exists", {
  expect_true(is.function(metacheck::paper))
  expect_true(is.function(metacheck::paperlist))
})

test_that(".paper_schema", {
  expect_true(is.function(metacheck:::.paper_schema))
  expect_error(.paper_schema(bad_arg))

  schema <- .paper_schema()
  expect_contains(names(schema), c("$schema", "$defs"))

  # check the same version as online. Since 2026-10-13 (scienceverse/schema#2)
  # paper.json is bibr's 12.2 export schema; the 10.5 schema metacheck bundles
  # is kept, unchanged, at paper-v10.5.json.
  skip_if_offline("scienceverse.org")
  skip_on_cran()
  url <- "https://scienceverse.org/schema/paper-v10.5.json"
  sv_schema <- jsonlite::read_json(url, simplifyVector = TRUE)

  # metacheck bundles the published schema with ONE deliberate relaxation:
  # `schema_version` is dropped from info.required so that papers produced by
  # pre-10.5 bibr (which do not emit it) still validate. Pin that this is the
  # *only* difference, then compare everything else for exact drift.
  relaxed <- "schema_version"
  expect_setequal(
    setdiff(sv_schema$`$defs`$info$required, schema$`$defs`$info$required),
    relaxed
  )
  expect_length(
    setdiff(schema$`$defs`$info$required, sv_schema$`$defs`$info$required), 0
  )
  sv_schema$`$defs`$info$required <-
    setdiff(sv_schema$`$defs`$info$required, relaxed)
  expect_equal(schema, sv_schema)
})


test_that("paper", {
  paper <- paper()
  expect_s3_class(paper, "scivrs_paper")
  expect_match(paper$paper_id, "^[a-f0-9]{14}$")
  expect_true(paper_validate(paper))

  expect_equal(class(paper$author$role), "list")
  expect_equal(class(paper$text$section_id), "integer")
  expect_equal(class(paper$info$keywords), "list")
})

test_that(".paper_coerce", {
  expect_true(is.function(metacheck:::.paper_coerce))
  expect_no_error(helplist <- help(.paper_coerce, metacheck))

  expect_error(.paper_coerce("no"))

  paper <- paper()
  paper$info <- data.frame(
    title = 1,
    oecd_confidence = "20",
    keywords = I(list(c("A", "B")))
  )
  paper$text$text_id <- double(0)
  cpaper <- .paper_coerce(paper)

  expect_equal("character", typeof(cpaper$info$title))
  expect_equal("double", typeof(cpaper$info$oecd_confidence))
  expect_equal("integer", typeof(cpaper$text$text_id))
  expect_equal("list", typeof(cpaper$info$keywords))

  # NAs introduced by coercion
  paper <- paper()
  paper$info <- data.frame(
    oecd_confidence = "NO",
    keywords = "kw"
  )
  expect_warning(cpaper <- .paper_coerce(paper))
  expect_equal(cpaper$info$oecd_confidence, NA_real_)
  expect_equal(cpaper$info$keywords, list("kw"))

  # check log
  ll <- lastlog(1)
  expect_equal(ll$label, ".paper_coerce")
  expect_equal(ll$paper_id, paper$paper_id)
  expect_equal(ll$table, "info")
  expect_equal(ll$column, "oecd_confidence")
  expect_equal(ll$rows, "1")
  expect_equal(ll$example, "NO")

  # handle paper_list
  skip_no_psychsci()
  paper <- psychsci[1:3]
  paper[[1]]$info$file_name <- 10
  paper[[2]]$bib$bib_id <- as.character(paper[[2]]$bib$bib_id)

  x <- .paper_coerce(paper)
  expect_equal(names(x), names(paper))
  expect_true(paper_validate(x[[1]]))
  expect_true(paper_validate(x[[2]]))
  expect_true(paper_validate(x[[3]]))

  expect_equal(x[[1]]$info$file_name, "10")
  expect_equal(x[[2]]$bib$bib_id, as.integer(x[[2]]$bib$bib_id))
})

test_that("paper_validate", {
  expect_true(is.function(metacheck::paper_validate))
  expect_no_error(helplist <- help(paper_validate, metacheck))

  expect_error(paper_validate(bad_arg))

  paper <- paper()
  expect_true(paper_validate(paper))

  paper <- list(paper_id = "not a paper")
  expect_error(paper_validate(paper))
})


test_that("paperlist", {
  skip_no_psychsci()
  # individual papers
  p1 <- psychsci[[1]]
  p2 <- psychsci[[2]]
  pl <- paperlist(p1, p2)

  expect_s3_class(pl, "scivrs_paperlist")
  expect_equal(names(pl), c(p1$paper_id, p2$paper_id))

  # single list of papers
  pl <- paperlist(psychsci[1:2])

  expect_s3_class(pl, "scivrs_paperlist")
  expect_equal(names(pl), c(p1$paper_id, p2$paper_id))

  # multiple lists of papers
  pl <- paperlist(psychsci[1:2], psychsci[3:4])

  expect_s3_class(pl, "scivrs_paperlist")
  expect_equal(names(pl), names(psychsci[1:4]))

  # single plus lists of papers
  pl <- paperlist(p1, psychsci[2:4])

  expect_s3_class(pl, "scivrs_paperlist")
  expect_equal(names(pl), names(psychsci[1:4]))

  # merge duplicate papers
  merged <- paperlist(psychsci[1:2], psychsci[2:3], psychsci[1:3],
                      merge_duplicates = TRUE)
  expect_equal(names(merged), names(psychsci[1:3]))

  # don't merge duplicate papers; the second copy is renamed "~2", with a
  # warning (U208)
  expect_warning(merged <- paperlist(psychsci[1:2], psychsci[2:3]), "renamed")
  expect_equal(names(merged), c(names(psychsci)[1:2],
                                paste0(names(psychsci)[2], "~2"),
                                names(psychsci)[3]))
})


test_that("test_paper", {
  expect_true(is.function(metacheck::test_paper))
  expect_no_error(helplist <- help(test_paper, metacheck))

  p <- test_paper("A")
  expect_equal(p$text$text, "A")

  p <- test_paper(LETTERS)
  expect_equal(p$text$text, LETTERS)
})

test_that("demopaper", {
  expect_true(is.function(metacheck::demopaper))
  expect_no_error(helplist <- help(demopaper, metacheck))

  paper <- demopaper()
  expect_s3_class(paper, "scivrs_paper")
  expect_match(paper$info$title, "^To Err is Human")
  expect_true(paper_validate(paper))
  expect_true(!is.null(paper$bib_match))
})

test_that("demofile", {
  expect_true(is.function(metacheck::demofile))
  expect_no_error(helplist <- help(demofile, metacheck))

  json <- demofile()
  json2 <- demofile("json")
  expect_equal(json, json2)

  pdf <- demofile("pdf")
  expect_match(pdf, "\\.pdf$")
})

test_that("paper_table", {
  expect_true(is.function(metacheck::paper_table))
  expect_no_error(helplist <- help(paper_table, metacheck))

  paper <- demopaper()
  expect_error(paper_table("x", "info"))
  expect_equal(paper_table(paper, "notatable"),
               data.frame(),
               ignore_attr = TRUE)

  # concat 2 papers
  skip_no_psychsci()
  paper <- psychsci[1:2]
  bibs <- paper_table(paper, "bib")
  n <- nrow(paper[[1]]$bib) + nrow(paper[[2]]$bib)
  expect_equal(nrow(bibs), n)

  ids <- unique(bibs$paper_id)
  expect_equal(ids, names(paper))

  # concat 1 paper
  paper <- demopaper()
  info <- paper_table(paper, "info")
  # expect_equal(info$file_hash, paper$paper_id)

  # select columns
  paper <- demopaper()
  cols <- c("given", "family")
  authors <- paper_table(paper, "author", cols)
  expect_equal(names(authors), c(cols, "paper_id"))

  # concat 1 paper empty table
  paper <- demopaper()
  paper$bib <- data.frame(text = character(0))
  bib <- paper_table(paper, c("bib"))
  expect_equal(nrow(bib), 0)
  expect_equal(names(bib), c("text", "paper_id"))
})

test_that("paper_id", {
  expect_true(is.function(metacheck::paper_id))
  expect_no_error(helplist <- help(paper_id, metacheck))

  expect_error(paper_id("x"))

  paper <- demopaper()
  obs <- paper_id(paper)
  exp <- paper$paper_id
  expect_equal(obs, exp)

  skip_no_psychsci()
  paper <- psychsci
  obs <- paper_id(paper)
  expect_equal(length(obs), length(paper))
  expect_equal(obs[[4]], names(paper[4]))
})


test_that("ref_table", {
  expect_true(is.function(metacheck::ref_table))
  expect_no_error(helplist <- help(ref_table, metacheck))

  expect_error(ref_table())

  paper <- demopaper()
  bib <- ref_table(paper)
  expect_equal(bib$bib_id, 1:5)
  expect_equal(bib$doi[[5]], paper$bib$doi[[5]])
  expect_in(bib$doi[2:4], paper$bib_match$doi[1:4])

  paper$bib_match <- NULL
  bib <- ref_table(paper)
  expect_true(is.na(bib$doi[[4]]))
  expect_equal(names(bib), c("paper_id", "bib_id", "doi", "text"))
})

test_that("ref_table keeps a reference that is not linked to the text", {
  # a bibr export has no text_id for a reference it could not match to the text
  p <- test_paper(c("As shown before (A, 2001; B, 2002).", "Ref A", "Ref B", "Ref C"))
  p$bib <- data.frame(bib_id = 1:3, text_id = c(2L, NA, 4L), doi = c("10.1/a", "10.1/b", NA))
  rt <- ref_table(p)
  expect_equal(names(rt), c("paper_id", "bib_id", "doi", "text"))
  expect_equal(rt$bib_id, 1:3)
  expect_equal(rt$doi, c("10.1/a", "10.1/b", NA))
  expect_equal(rt$text, c("Ref A", NA, "Ref C"))

  # a text_id that is not in the text
  q <- p
  q$bib$text_id[2] <- 99L
  expect_equal(ref_table(q), rt)

  # a row of the text without a text_id is not the text of that reference:
  # a join matches NA with NA
  q <- p
  q$text$text_id[1] <- NA
  expect_equal(ref_table(q), rt)

  # no reference has a text_id
  q <- p
  q$bib$text_id <- NA
  expect_equal(ref_table(q)$doi, rt$doi)
  expect_equal(ref_table(q)$text, rep(NA_character_, 3))

  # a paper made by hand without an id keeps the text of its references
  q <- p
  q$paper_id <- NA_character_
  expect_equal(ref_table(q)$text, rt$text)

  # a reference with two rows in the text is still repeated
  q <- p
  q$text$text_id[3] <- 2L
  expect_equal(ref_table(q)$bib_id, c(1, 1, 2, 3))
  expect_equal(ref_table(q)$text, c("Ref A", "Ref B", NA, "Ref C"))

  # a matched DOI is used, and a match for a bib_id that is not in the list
  # adds no reference
  q <- p
  q$bib_match <- data.frame(bib_id = c(2L, 9L), doi = c("10.1/match", "10.1/stray"))
  expect_equal(ref_table(q)$bib_id, 1:3)
  expect_equal(ref_table(q)$doi, c("10.1/a", "10.1/match", NA))
  expect_equal(ref_table(q)$text, rt$text)

  # a list of papers: each reference with the text of its own paper
  a <- p
  a$paper_id <- "a"
  a$text$text_id[1] <- NA
  b <- test_paper(c("Ref D", "Ref E"))
  b$paper_id <- "b"
  b$bib <- data.frame(bib_id = 1:2, text_id = c(NA, 2L), doi = c("10.1/d", NA))
  rt <- ref_table(paperlist(a, b))
  expect_equal(rt$paper_id, c("a", "a", "a", "b", "b"))
  expect_equal(rt$bib_id, c(1:3, 1:2))
  expect_equal(rt$doi, c("10.1/a", "10.1/b", NA, "10.1/d", NA))
  expect_equal(rt$text, c("Ref A", NA, "Ref C", NA, "Ref E"))
})



test_that(".is_paper_list", {
  skip_no_psychsci()
  expect_equal(.is_paper_list(psychsci), TRUE)
  expect_equal(.is_paper_list(psychsci[1]), TRUE)
  expect_equal(.is_paper_list(psychsci[[1]]), FALSE)
  expect_equal(.is_paper_list(list(1,3,5)), FALSE)
  expect_equal(.is_paper_list(NULL), FALSE)

  # empty lists return TRUE
  expect_equal(.is_paper_list(psychsci[c()]), TRUE)
  expect_equal(.is_paper_list(list()), TRUE)
})

test_that("print.scivrs_paper", {
  paper <- demopaper()
  op <- capture_output(print(paper))
  op.sv <- capture_output(print.scivrs_paper(paper))

  expect_equal(op, op.sv)
  expect_match(op, paper$paper_id)
  expect_match(op, paper$info$title, fixed = TRUE)
})

test_that("print.scivrs_paperlist", {
  # test papers
  x <- paperlist(
    test_paper(LETTERS),
    test_paper(letters)
  )

  op <- capture_output(print(x))
  expect_match(op, x[[1]]$paper_id)
  expect_match(op, x[[2]]$paper_id)
})

test_that("[.scivrs_paperlist", {
  skip_no_psychsci()
  # subsetting maintains class
  x <- psychsci[1:3]
  expect_s3_class(psychsci, "scivrs_paperlist")
  expect_s3_class(x, "scivrs_paperlist")
})


test_that("paper_write", {
  expect_true(is.function(metacheck::paper_write))
  expect_no_error(helplist <- help(paper_write, metacheck))

  expect_error(paper_write("x"))

  # save an exact copy
  paper <- demopaper()
  save_path <- withr::local_tempdir()
  json_path <- paper_write(paper, NULL, save_path)
  expect_true(file.exists(json_path))
  paper2 <- read(json_path)
  expect_setequal(names(paper), names(paper2))

  # save changes
  paper <- demopaper()
  paper$info$title <- "New paper"
  paper$bib <- paper$bib[1:2, ]
  save_path <- withr::local_tempdir()
  json_path <- paper_write(paper, NULL, save_path)
  expect_true(file.exists(json_path))
  paper2 <- read(json_path)
  expect_setequal(names(paper), names(paper2))
})

test_that("paper_table() of an empty paper list has typed columns (U79)", {
  tb <- paper_table(paperlist(), "text")
  expect_equal(nrow(tb), 0)
  expect_type(tb$text, "character")
  expect_type(tb$paper_id, "character")
  expect_equal(names(paper_table(paperlist(), "bib", c("bib_id", "doi"))),
               c("bib_id", "doi", "paper_id"))
})

test_that(".per_paper_table() has one row per paper, none for no papers (U79)", {
  st <- metacheck:::.per_paper_table(paperlist(), repo_n = 0, files_n = NA)
  expect_equal(nrow(st), 0)
  expect_named(st, c("paper_id", "repo_n", "files_n"))
  p <- demopaper()
  st <- metacheck:::.per_paper_table(p, repo_n = 0)
  expect_equal(st, data.frame(paper_id = paper_id(p), repo_n = 0))
})

test_that("papers sharing a paper_id are renamed where a list comes in (U208, U101)", {
  # a shared id doubled rows (sentences joined to the other paper's sections)
  # and stopped ethics_check and open_practices
  llm_use(FALSE)
  a <- test_paper(text = c("We found t(28) = 2.4, p = .03.", "And p = .04."))
  b <- test_paper(text = c("Here F(1, 20) = 5.1, p = .02.", "Finally p = .01."))
  a$paper_id <- b$paper_id <- "same_id"
  expect_warning(pl <- paperlist(a, b), "same_id~2")
  expect_equal(names(pl), c("same_id", "same_id~2"))
  expect_equal(nrow(module_run(pl, "all_p_values")$table), 4)
  expect_no_error(suppressMessages(module_run(pl, "ethics_check")))
  # a list that did not come through paperlist()
  raw_list <- structure(list(a, b), class = c("scivrs_paperlist", "list"))
  expect_warning(mo <- module_run(raw_list, "all_p_values"), "renamed")
  expect_equal(mo$summary_table$paper_id, c("same_id", "same_id~2"))
})

test_that("the names of known sites broken by a line-end hyphen are joined in the text table (#695, point 4)", {
  x <- c("see https://aspre-dicted.org/BUC_HUQ).", "code at git-hub.com/a/b and o-sf.io/abc12",
         "namecensus.com/baby-names", "the co-sf.io thing", "pro-cessmacro.org", NA, "github.com/x/y-z")
  expect_equal(.known_host_unbroken(x),
               c("see https://aspredicted.org/BUC_HUQ).", "code at github.com/a/b and osf.io/abc12",
                 "namecensus.com/baby-names", "the co-sf.io thing", "pro-cessmacro.org", NA, "github.com/x/y-z"))
  p <- test_paper("Our data are at fig-share.com/articles/123.")
  expect_match(paper_table(p, "text")$text[1], "figshare.com/articles/123", fixed = TRUE)
})

test_that("made-up papers have the 12.x form; a link finder lists a link once", {
  expect_true(paper_validate(paper("x")))
  u <- "https://osf.io/abcde"
  p <- test_paper(text = paste("The data are at", u, "for all."), url = u)
  expect_true(paper_validate(p))
  expect_true(metacheck:::.is_bibr12(p))
  expect_equal(names(p), names(demopaper()))
  # the link is marked and also written in the text
  links <- osf_links(p)
  expect_equal(nrow(links), 1)
  expect_equal(names(links)[[1]], "href")
  # the same for a paper read from a file
  expect_false(any(duplicated(osf_links(demopaper())$href)))
  # no papers: no rows
  expect_equal(nrow(paper_table(paperlist(), "info")), 0)
})
