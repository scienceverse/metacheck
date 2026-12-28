test_that("write_bibr_jsonl, read_bibr_corpus, list_bibr_corpus, and read() handle JSONL and Zstd shards", {
  make_v13_paper <- function(pid, title, sentence, df_val = "20") {
    tmp <- tempfile(fileext = ".json")
    on.exit(unlink(tmp), add = TRUE)
    doc <- list(
      paper_id = pid,
      schema_version = "13.0",
      source = list(file_name = paste0(pid, ".pdf"), sha256 = strrep("a", 64), input_format = "pdf"),
      metadata = list(
        title = title,
        abstract = "Abstract text.",
        keywords = list("k1"),
        doi = paste0("10.1234/", pid),
        language = "en",
        paper_type = "empirical",
        journal = "Journal of Testing",
        published = "2026"
      ),
      author = list(list(
        author_id = 1L, given = "Jane", family = "Doe",
        corresponding = TRUE, role = list(), credit_roles = list()
      )),
      affiliation = list(),
      funding = list(),
      section = list(list(
        section_id = 1L, header = "Results", level = 1L, section_type = "results"
      )),
      text = list(list(
        text_id = 1L, paragraph_id = 1L, section_id = 1L,
        page_number = 1L, kind = "body", text = sentence, formatted = NULL
      )),
      bib = list(),
      bib_author = list(),
      xref = list(),
      url = list(list(
        url_id = 1L, href = "https://example.org/page", where = "furniture"
      )),
      figure = list(),
      table = list(),
      footnote = list(),
      equation = list(list(
        equation_id = 1L, label = "1", latex = "y = ax + b",
        section_id = 1L, paragraph_id = 2L, text_id = NULL, page_number = 1L
      )),
      stat = list(list(
        stat_id = 1L, text_id = 1L, start = 0L, end = 12L, grp_id = 1L,
        verbatim = paste0("t(", df_val, ") = 2.50"), lhs = "t", df = df_val, comp = "=", rhs = "2.50"
      )),
      supplement = list(),
      subject = list(),
      contributor = list(),
      review = list(),
      review_text = list(),
      metadata_match = list(),
      affiliation_match = list(),
      funding_match = list(),
      bib_match = list(),
      extraction = list(
        producer = list(name = "bibr", version = "1.0.0", build_sha = NULL),
        converter = NULL,
        completed_at = "2026-12-13T12:00:00Z",
        ocr = NULL,
        llm = NULL,
        warnings = list(),
        fields = list(title = list(state = "extracted", source = "local", issues = list()))
      )
    )
    jsonlite::write_json(doc, tmp, auto_unbox = TRUE, null = "null", na = "null")
    read(tmp)
  }

  p1_old <- make_v13_paper("p1", "Old Title", "t(20) = 2.50, p = .021.", df_val = "20")
  p1_new <- make_v13_paper("p1", "Updated Title", "t(28) = 2.10, p = .045.", df_val = "28")
  p2 <- make_v13_paper("p2", "Second Paper", "F(1, 30) = 4.20, p = .049.", df_val = "1, 30")

  # 1. Single plain .jsonl file
  td <- tempfile("corpus_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  plain <- file.path(td, "pair.jsonl")
  write_bibr_jsonl(paperlist(list(p1_old, p2)), plain, schema_version = "13.0", compress = FALSE)
  expect_equal(list_bibr_corpus(plain), c("p1", "p2"))

  loaded_plain <- read(plain)
  expect_true(inherits(loaded_plain, "scivrs_paperlist"))
  expect_equal(names(loaded_plain), c("p1", "p2"))
  expect_equal(loaded_plain$p1$stat$df, "(20)")
  expect_equal(loaded_plain$p1$eq$df, "(20)")
  expect_equal(loaded_plain$p1$equation$latex, "y = ax + b")
  expect_equal(loaded_plain$p1$url$where, "furniture")

  # 2. `bibr batch --format jsonl-zst` root dir with --force shard deduplication
  can_zst <- requireNamespace("archive", quietly = TRUE) ||
    requireNamespace("arrow", quietly = TRUE) ||
    nzchar(Sys.which("zstd"))
  if (can_zst) {
    batch_zst <- file.path(td, "batch_zst")
    shards_dir <- file.path(batch_zst, "shards")
    dir.create(shards_dir, recursive = TRUE)
    writeLines('{"run_id": "r1", "n_inputs": 2}', file.path(batch_zst, "run_info.json"))
    writeLines('{"paper_id": "p1", "status": "ok"}', file.path(batch_zst, "outcomes.jsonl"))
    writeLines('{"run_id": "r1"}', file.path(batch_zst, "runs.jsonl"))

    write_bibr_jsonl(paperlist(list(p1_old, p2)), file.path(shards_dir, "part-00001.jsonl.zst"))
    write_bibr_jsonl(p1_new, file.path(shards_dir, "part-00002.jsonl.zst"))

    expect_equal(list_bibr_corpus(batch_zst), c("p1", "p2"))
    loaded_zst <- read(batch_zst)
    expect_equal(names(loaded_zst), c("p1", "p2"))
    expect_equal(loaded_zst$p1$info$title, "Updated Title")
    expect_equal(loaded_zst$p1$stat$df, "(28)")

    # Subset paper_ids preserves requested order
    sub_zst <- read_bibr_corpus(batch_zst, paper_ids = c("p2", "p1"))
    expect_equal(names(sub_zst), c("p2", "p1"))
    expect_equal(sub_zst$p1$info$title, "Updated Title")

    # deduplicate = FALSE keeps both p1 versions (paperlist disambiguates duplicate IDs)
    raw_zst <- suppressWarnings(read_bibr_corpus(batch_zst, deduplicate = FALSE))
    expect_equal(length(raw_zst), 3L)

    # Sharded writer creates part-00001.jsonl.zst, part-00002.jsonl.zst
    sharded_out <- file.path(td, "written_shards")
    written <- write_bibr_jsonl(paperlist(list(p1_new, p2)), sharded_out, shard_size = 1L)
    expect_equal(basename(written), c("part-00001.jsonl.zst", "part-00002.jsonl.zst"))
    expect_equal(names(read(sharded_out)), c("p1", "p2"))
  }

  # 3. `bibr batch --format json` root dir skips run_info.json without warnings
  batch_json <- file.path(td, "batch_json")
  dir.create(batch_json)
  writeLines('{"run_id": "r2", "n_inputs": 1}', file.path(batch_json, "run_info.json"))
  writeLines('{"paper_id": "p2", "status": "ok"}', file.path(batch_json, "outcomes.jsonl"))
  paper_write(p2, "p2", batch_json, schema_version = "13.0")
  expect_no_warning(res_json <- read(batch_json))
  expect_true(inherits(res_json, "scivrs_paper"))
  expect_equal(res_json$paper_id, "p2")
})


test_that("relational Parquet reconstruction handles sharding, dedup, figure_image, and extraction", {
  td <- tempfile("pq_mock_")
  tables_dir <- file.path(td, "tables")
  dir.create(file.path(tables_dir, "paper"), recursive = TRUE)
  dir.create(file.path(tables_dir, "text"), recursive = TRUE)
  dir.create(file.path(tables_dir, "section"), recursive = TRUE)
  dir.create(file.path(tables_dir, "stat"), recursive = TRUE)
  dir.create(file.path(tables_dir, "equation"), recursive = TRUE)
  dir.create(file.path(tables_dir, "figure"), recursive = TRUE)
  dir.create(file.path(tables_dir, "figure_image"), recursive = TRUE)
  dir.create(file.path(tables_dir, "bib_match"), recursive = TRUE)
  dir.create(file.path(tables_dir, "extraction_fields"), recursive = TRUE)
  dir.create(file.path(tables_dir, "extraction_warnings"), recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  writeLines('{"run_id": "pq1", "n_inputs": 2}', file.path(td, "run_info.json"))

  # Create stub .parquet files so layout discovery sees the partitioned structure
  touch <- function(rel) {
    fp <- file.path(tables_dir, rel)
    writeBin(charToRaw("PAR1"), fp)
    normalizePath(fp, mustWork = FALSE)
  }
  f_paper_1 <- touch("paper/part-00001.parquet")
  f_paper_2 <- touch("paper/part-00002.parquet")
  f_sec_1 <- touch("section/part-00001.parquet")
  f_sec_2 <- touch("section/part-00002.parquet")
  f_text_1 <- touch("text/part-00001.parquet")
  f_text_2 <- touch("text/part-00002.parquet")
  f_stat_2 <- touch("stat/part-00002.parquet")
  f_eq_2 <- touch("equation/part-00002.parquet")
  f_fig_2 <- touch("figure/part-00002.parquet")
  f_img_2 <- touch("figure_image/part-00002.parquet")
  f_bm_2 <- touch("bib_match/part-00002.parquet")
  f_fields_2 <- touch("extraction_fields/part-00002.parquet")
  f_warn_2 <- touch("extraction_warnings/part-00002.parquet")

  img_raw <- charToRaw("PNGFAKE")
  ts <- as.POSIXct("2026-12-13 12:00:00", tz = "UTC")

  store <- list()
  store[[f_paper_1]] <- data.frame(
    paper_id = c("p1", "p2"),
    schema_version = c("13.0", "13.0"),
    file_name = c("p1.pdf", "p2.pdf"),
    sha256 = c(strrep("1", 64), strrep("2", 64)),
    input_format = c("pdf", "pdf"),
    title = c("Old P1", "Paper Two"),
    producer = c("bibr", "bibr"),
    producer_version = c("1.0.0", "1.0.0"),
    completed_at = c(ts, ts),
    paper_type_confidence = c(0.5, 0.9),
    extraction_extra_json = c(NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )
  store[[f_paper_2]] <- data.frame(
    paper_id = "p1",
    schema_version = "13.0",
    file_name = "p1.pdf",
    sha256 = strrep("1", 64),
    input_format = "pdf",
    title = "Updated P1",
    producer = "bibr",
    producer_version = "1.0.0",
    completed_at = ts,
    paper_type_confidence = 0.88,
    extraction_extra_json = NA_character_,
    stringsAsFactors = FALSE
  )
  store[[f_sec_1]] <- data.frame(
    paper_id = c("p1", "p2"), section_id = c(1L, 1L),
    header = c("Intro", "Intro"), level = c(1L, 1L), section_type = c("intro", "intro"),
    stringsAsFactors = FALSE
  )
  store[[f_sec_2]] <- data.frame(
    paper_id = "p1", section_id = 1L,
    header = "Results", level = 1L, section_type = "results",
    stringsAsFactors = FALSE
  )
  store[[f_text_1]] <- data.frame(
    paper_id = c("p1", "p2"), text_id = c(1L, 1L), paragraph_id = c(1L, 1L),
    section_id = c(1L, 1L), page_number = c(1L, 1L), kind = c("body", "body"),
    text = c("Old body", "P2 body"), stringsAsFactors = FALSE
  )
  store[[f_text_2]] <- data.frame(
    paper_id = "p1", text_id = 1L, paragraph_id = 1L,
    section_id = 1L, page_number = 1L, kind = "body",
    text = "Updated body, t(28) = 2.10, p = .045.", stringsAsFactors = FALSE
  )
  store[[f_stat_2]] <- data.frame(
    paper_id = "p1", stat_id = 1L, text_id = 1L, start = 14L, end = 26L,
    grp_id = 1L, verbatim = "t(28) = 2.10", lhs = "t", df = "28", comp = "=", rhs = "2.10",
    stringsAsFactors = FALSE
  )
  store[[f_eq_2]] <- data.frame(
    paper_id = "p1", equation_id = 1L, label = "1", latex = "x^2",
    section_id = 1L, paragraph_id = 2L, text_id = NA_integer_, page_number = 1L,
    stringsAsFactors = FALSE
  )
  store[[f_fig_2]] <- data.frame(
    paper_id = "p1", figure_id = 1L, label = "1", section_id = 1L,
    text_id = NA_integer_, image = NA_character_, caption = "Plot", page_number = 1L,
    stringsAsFactors = FALSE
  )
  img_df <- data.frame(paper_id = "p1", figure_id = 1L, media_type = "image/png", stringsAsFactors = FALSE)
  img_df$image_bytes <- I(list(img_raw))
  store[[f_img_2]] <- img_df

  bm_df <- data.frame(
    paper_id = "p1", bib_id = 1L, service = "crossref", score = 0.98,
    doi = "10.1234/ref1", title = "Matched Ref", stringsAsFactors = FALSE
  )
  bm_df$author <- I(list(data.frame(family = "Smith", given = "J.", stringsAsFactors = FALSE)))
  store[[f_bm_2]] <- bm_df

  fields_df <- data.frame(
    paper_id = "p1", field = "title", state = "extracted",
    source = "local", rule = "extracted", stringsAsFactors = FALSE
  )
  fields_df$issues <- I(list(character(0)))
  store[[f_fields_2]] <- fields_df

  store[[f_warn_2]] <- data.frame(
    paper_id = "p1", code = "TEST_WARN", message = "ok", stringsAsFactors = FALSE
  )

  mock_reader <- function(path, paper_ids = NULL, col_select = NULL) {
    df <- store[[normalizePath(path, mustWork = FALSE)]]
    if (is.null(df)) return(data.frame())
    if (!is.null(paper_ids)) df <- df[df$paper_id %in% paper_ids, , drop = FALSE]
    if (!is.null(col_select)) df <- df[, intersect(col_select, names(df)), drop = FALSE]
    df
  }

  testthat::local_mocked_bindings(.bibr_read_parquet_file = mock_reader)

  # Passing the `bibr batch` root dir auto-resolves <out>/tables/
  expect_equal(list_bibr_corpus(td), c("p1", "p2"))

  plist <- read(td)
  expect_true(inherits(plist, "scivrs_paperlist"))
  expect_equal(names(plist), c("p1", "p2"))
  expect_equal(plist$p1$info$title, "Updated P1")
  expect_equal(plist$p1$text$text, "Updated body, t(28) = 2.10, p = .045.")
  expect_equal(plist$p1$stat$df, "(28)")
  expect_equal(plist$p1$eq$df, "(28)")
  expect_equal(plist$p1$equation$latex, "x^2")
  expect_equal(plist$p1$extraction$diagnostics$paper_classification$paper_type_confidence, 0.88)
  expect_equal(plist$p1$extraction$fields$title$state, "extracted")
  expect_equal(plist$p1$extraction$warnings[[1]]$code, "TEST_WARN")
  expect_equal(plist$p1$bib_match$authors[[1]]$family, "Smith")
  expect_true(is.na(plist$p1$figure$image[[1]]))

  # Subset + include_images = TRUE attaches binary figure_image as data URI
  sub <- read_bibr_corpus(td, paper_ids = "p1", include_images = TRUE)
  expect_equal(names(sub), "p1")
  expected_uri <- paste0("data:image/png;base64,", base64enc::base64encode(img_raw))
  expect_equal(sub$p1$figure$image[[1]], expected_uri)

  # Nested single-file Parquet mock
  nested_fp <- file.path(td, "nested.parquet")
  writeBin(charToRaw("PAR1"), nested_fp)
  nested_df <- data.frame(
    paper_id = "n1",
    schema_version = "13.0",
    extraction_json = '{"producer":{"name":"bibr","version":"1.0.0"},"warnings":[]}',
    stringsAsFactors = FALSE
  )
  nested_df$source <- I(list(list(file_name = "n1.pdf", sha256 = strrep("a", 64), input_format = "pdf")))
  nested_df$metadata <- I(list(list(title = "Nested Paper", keywords = list("k"))))
  nested_df$equation <- I(list(data.frame(
    equation_id = 1L, label = "1", latex = "E=mc^2",
    section_id = NA_integer_, paragraph_id = NA_integer_, text_id = NA_integer_, page_number = 1L,
    stringsAsFactors = FALSE
  )))
  store[[normalizePath(nested_fp, mustWork = FALSE)]] <- nested_df

  nested_paper <- read(nested_fp)
  expect_true(inherits(nested_paper, "scivrs_paper"))
  expect_equal(nested_paper$paper_id, "n1")
  expect_equal(nested_paper$info$title, "Nested Paper")
  expect_equal(nested_paper$equation$latex, "E=mc^2")
})


test_that("reference export helpers render BibTeX, RIS, and CSL-JSON with printed and record modes", {
  p <- paper("ref_export_test")
  p$bib <- data.frame(
    bib_id = c(1L, 2L, 3L),
    bib_type = c("journal_article", "report", "conference_paper"),
    authors = c("M\u00fcller, A.; Doe, J. et al.", NA_character_, "Smith, J."),
    editors = c(NA_character_, NA_character_, "Lee, K."),
    title = c("A 100% Fast & $50 Study", "Global Health Report", "Neural Checks"),
    container = c("Journal of Testing", NA_character_, "Proc. Conf."),
    year = c(2020L, 2020L, NA_integer_),
    published_date = c("2020-05-12", "2020", NA_character_),
    volume = c("12", NA_character_, NA_character_),
    issue = c("3", NA_character_, NA_character_),
    first_page = c("1267", NA_character_, "e01234"),
    last_page = c("89", NA_character_, "e01234"),
    publisher = c(NA_character_, "WHO Press", NA_character_),
    doi = c("https://doi.org/10.1234/first", NA_character_, "10.1000/a{b}"),
    url = c(NA_character_, "https://who.int/report", "https://example.org/p"),
    pmid = c(NA_character_, NA_character_, "12345678"),
    arxiv = c(NA_character_, NA_character_, "2601.00001"),
    is_in_press = c(FALSE, FALSE, TRUE),
    note = c(NA_character_, NA_character_, "Printed note"),
    stringsAsFactors = FALSE
  )
  p$bib_author <- data.frame(
    bib_author_id = 1:3,
    bib_id = c(1L, 1L, 2L),
    position = c(1L, 2L, 1L),
    family = c("M\u00fcller", "Doe", NA_character_),
    given = c("A.", "J.", NA_character_),
    literal = c(NA_character_, NA_character_, "World Health Organization"),
    stringsAsFactors = FALSE
  )
  bm <- data.frame(
    bib_id = 2L,
    service = "crossref",
    score = 0.99,
    doi = "10.9999/who.2020",
    title = "Global Health Report (Verified)",
    year = 2020L,
    stringsAsFactors = FALSE
  )
  bm$author <- I(list(list(list(literal = "World Health Organization"))))
  p$bib_match <- bm

  p$bib_check <- data.frame(
    bib_id = 3L,
    service = "crossref",
    status = "doi_unregistered",
    stringsAsFactors = FALSE
  )

  # Printed mode
  bib_printed <- paper_to_bibtex(p, prefer = "printed")
  expect_match(bib_printed, "@article\\{Muller2020,")
  expect_match(bib_printed, "A 100\\\\% Fast \\\\& \\\\\\$50 Study")
  expect_match(bib_printed, "pages = \\{1267--1289\\}")
  expect_match(bib_printed, "month = may")
  expect_match(bib_printed, "and others")
  expect_match(bib_printed, "author = \\{\\{World Health Organization\\}\\}")
  expect_match(bib_printed, "institution = \\{WHO Press\\}")
  expect_false(grepl("10.9999/who.2020", bib_printed, fixed = TRUE))
  expect_match(bib_printed, "@inproceedings\\{Smithinpress,")
  expect_match(bib_printed, "editor = \\{Lee, K\\.\\}")
  expect_match(bib_printed, "doi = \\{10\\.1000/a%7Bb%7D\\}")
  expect_match(bib_printed, "eprint = \\{2601\\.00001\\}")
  expect_match(bib_printed, "pubstate = \\{inpress\\}")
  expect_match(bib_printed, "doi\\.org says the printed DOI does not exist")
  expect_false(grepl("doi.org says", paper_to_bibtex(p, check_note = FALSE), fixed = TRUE))

  # Record mode
  bib_record <- paper_to_bibtex(p, prefer = "record")
  expect_match(bib_record, "doi = \\{10\\.9999/who\\.2020\\}")
  expect_match(bib_record, "Global Health Report \\(Verified\\)")

  # RIS
  ris <- paper_to_ris(p, prefer = "printed")
  expect_match(ris, "TY  - JOUR")
  expect_match(ris, "AU  - M\u00fcller, A\\.")
  expect_match(ris, "DA  - 2020/05/12")
  expect_match(ris, "SP  - 1267")
  expect_match(ris, "EP  - 1289")
  expect_match(ris, "TY  - RPRT")
  expect_match(ris, "AU  - World Health Organization")
  expect_match(ris, "ED  - Lee, K\\.")
  expect_match(ris, "N1  - PMID: 12345678")
  expect_match(ris, "N1  - arXiv: 2601\\.00001")

  # CSL-JSON
  csl <- paper_to_csl_json(p, prefer = "record")
  expect_equal(length(csl), 3L)
  expect_equal(csl[[1]]$type, "article-journal")
  expect_equal(csl[[1]]$page, "1267-1289")
  expect_equal(csl[[1]]$DOI, "10.1234/first")
  expect_equal(csl[[2]]$DOI, "10.9999/who.2020")
  expect_equal(csl[[3]]$status, "in press")
  expect_equal(csl[[3]]$PMID, "12345678")
  expect_equal(csl[[3]]$`citation-key`, "Smithinpress")

  # Cite key uniqueness across a paperlist
  p_second <- p
  p_second$paper_id <- "ref_export_test_2"
  bib_multi <- paper_to_bibtex(paperlist(list(p, p_second)))
  expect_match(bib_multi, "@article\\{Muller2020,")
  expect_match(bib_multi, "@article\\{Muller2020a,")

  # export_references() auto-detection & file writing
  td <- tempfile("refexp_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  ris_path <- file.path(td, "refs.ris")
  txt_ris <- export_references(p, path = ris_path)
  expect_true(file.exists(ris_path))
  expect_equal(paste(readLines(ris_path, warn = FALSE), collapse = "\n"), sub("\n$", "", txt_ris))

  csl_path <- file.path(td, "refs.json")
  export_references(p, path = csl_path, prefer = "record")
  parsed_csl <- jsonlite::read_json(csl_path)
  expect_equal(length(parsed_csl), 3L)
})
