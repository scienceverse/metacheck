test_that("Codec v1 encodes and decodes losslessly with all derivations, blobs, and 13.x extras", {
  tiny_png <- as.raw(c(
    0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a,
    0x00, 0x00, 0x00, 0x0d, 0x49, 0x48, 0x44, 0x52,
    0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01,
    0x08, 0x02, 0x00, 0x00, 0x00, 0x90, 0x77, 0x53,
    0xde, 0x00, 0x00, 0x00, 0x0c, 0x49, 0x44, 0x41,
    0x54, 0x78, 0x9c, 0x63, 0xf8, 0xcf, 0xc0, 0x00,
    0x00, 0x03, 0x01, 0x01, 0x00, 0x18, 0xdd, 0x8d,
    0xb0, 0x00, 0x00, 0x00, 0x00, 0x49, 0x45, 0x4e,
    0x44, 0xae, 0x42, 0x60, 0x82
  ))
  png_uri <- paste0("data:image/png;base64,", base64enc::base64encode(tiny_png))

  fixture <- test_path("fixtures/bibr12/v13_full.json")
  doc <- jsonlite::read_json(fixture, simplifyVector = FALSE)
  doc$paper_id <- "codec-rich"
  doc$metadata$title <- "Testing <i> & <x> and &lt;literal&gt;"
  doc$metadata$title_formatted <- "Testing <i>&lt;i&gt;</i> &amp; &lt;x&gt; and &amp;lt;literal&amp;gt;"
  doc$metadata$abstract <- "Abstract sentence one. Abstract sentence two."
  doc$metadata["abstract_formatted"] <- list(NULL)
  doc$metadata$future_meta_flag <- list(nested = list(1L, 2L, 3L))
  doc$future_root_ext <- "v13.2-value"
  doc$text <- list(
    list(text_id = 1L, text = "Abstract sentence one.", kind = "abstract",
         paragraph_id = 1L, section_id = 1L, page_number = 1L,
         formatted = "Abstract <i>sentence</i> one."),
    list(text_id = 2L, text = "Abstract sentence two.", kind = "abstract",
         paragraph_id = 1L, section_id = 1L, page_number = 1L,
         formatted = "Abstract sentence two."),
    list(text_id = 3L, text = "See Smith (2020) and t(28) = 2.45, p = .021 at https://example.org.",
         kind = "body", paragraph_id = 2L, section_id = 2L, page_number = 1L,
         formatted = "See Smith (2020) and <i>t</i>(28) = 2.45, <i>p</i> = .021 at https://example.org.",
         future_row_only = 42L),
    list(text_id = 4L, text = "Figure 1. Sample plot.", kind = "caption",
         paragraph_id = NULL, section_id = NULL, page_number = 2L,
         formatted = "<b>Figure 1.</b> Sample plot."),
    list(text_id = 5L, text = "Table 1. Summary stats.", kind = "caption",
         paragraph_id = NULL, section_id = NULL, page_number = 2L,
         formatted = "Table 1. Summary stats."),
    list(text_id = 6L, text = "Entity test: <tag> & &lt;keep&gt;", kind = "body",
         paragraph_id = 3L, section_id = 2L, page_number = 2L,
         formatted = "Entity test: &lt;tag&gt; &amp; &amp;lt;keep&amp;gt;")
  )
  doc$xref <- list(
    list(xref_id = 1L, target_id = 1L, xref_type = "bib", contents = "Smith (2020)",
         text_id = 3L, start = 4L, end = 16L),
    list(xref_id = 2L, target_id = 1L, xref_type = "bib", contents = "override",
         text_id = 3L, start = 4L, end = 16L)
  )
  doc$stat <- list(
    list(stat_id = 1L, text_id = 3L, start = 21L, end = 43L, grp_id = 1L,
         verbatim = "t(28) = 2.45, p = .021", lhs = "t", df = "28", comp = "=", rhs = "2.45")
  )
  doc$url <- list(
    list(url_id = 1L, href = "https://example.org", link_text = "https://example.org",
         text_id = 3L, start = 47L, end = 66L, table_id = NULL)
  )
  doc$figure <- list(
    list(figure_id = 1L, label = "Figure 1", section_id = 2L, text_id = 4L,
         caption = "Figure 1. Sample plot.", page_number = 2L,
         image = png_uri, alt_text = NULL, image_file = NULL),
    list(figure_id = 2L, label = "Figure 2", section_id = 2L, text_id = 4L,
         caption = "Custom non-derived caption", page_number = 2L,
         image = paste0(png_uri, "\n"), alt_text = NULL, image_file = NULL)
  )
  doc$table <- list(
    list(table_id = 1L, label = "Table 1", section_id = 2L, text_id = 5L,
         caption = "Table 1. Summary stats.", page_number = 2L,
         contents = list(list("A & B", "C < D"), list("1", "2")),
         html = "<table><thead><tr><th>A &amp; B</th><th>C &lt; D</th></tr></thead><tbody><tr><td>1</td><td>2</td></tr></tbody></table>",
         header_rows = 1L)
  )

  blobs_env <- new.env(hash = TRUE, parent = emptyenv())
  enc <- .bibr_encode_paper(doc, blobs_env = blobs_env, verify_roundtrip = TRUE)
  expect_equal(enc[["$v"]], 1L)
  expect_false("$raw" %in% names(enc))
  expect_equal(length(ls(blobs_env)), 1L) # only canonical URI extracted
  expect_true("title:fmt" %in% unlist(enc[["$m"]]))
  expect_true("abstract:join" %in% unlist(enc[["$m"]]))
  expect_true("text" %in% unlist(enc[["$t"]]))

  dec <- .bibr_decode_paper(enc, blobs_env = blobs_env, restore_images = TRUE)
  expect_identical(.bibr_canonical_json_bytes(dec), .bibr_canonical_json_bytes(doc))
  expect_equal(dec$future_root_ext, "v13.2-value")
  expect_equal(dec$text[[3L]]$future_row_only, 42L)
  expect_false("future_row_only" %in% names(dec$text[[1L]]))
  expect_equal(dec$text[[6L]]$text, "Entity test: <tag> & &lt;keep&gt;")
  expect_equal(dec$figure[[1L]]$image, png_uri)
  expect_equal(dec$figure[[2L]]$image, paste0(png_uri, "\n"))

  # Reserved key collision falls back cleanly to $raw
  doc_coll <- doc
  doc_coll[["$v"]] <- "user-key"
  enc_coll <- .bibr_encode_paper(doc_coll, blobs_env = new.env(parent = emptyenv()))
  expect_true("$raw" %in% names(enc_coll))
  dec_coll <- .bibr_decode_paper(enc_coll)
  expect_identical(.bibr_canonical_json_bytes(dec_coll), .bibr_canonical_json_bytes(doc_coll))

  # content_sha256 is invariant to paper_id, source, completed_at, and figure.image
  doc2 <- doc
  doc2$paper_id <- "other-id"
  doc2$source$file_name <- "renamed.pdf"
  doc2$extraction$completed_at <- "2099-01-01T00:00:00Z"
  doc2$figure[[1L]]["image"] <- list(NULL)
  expect_identical(.bibr_compute_content_sha256(doc), .bibr_compute_content_sha256(doc2))
  expect_false(identical(.bibr_compute_export_sha256(doc), .bibr_compute_export_sha256(doc2)))
})


test_that("write_bibr_archive, read_bibr_archive, inspect_bibr_archive, read_bibr_corpus, and read() work end-to-end", {
  can_zst <- requireNamespace("archive", quietly = TRUE) ||
    requireNamespace("arrow", quietly = TRUE) ||
    nzchar(Sys.which("zstd"))
  skip_if_not(can_zst, "No Zstandard backend available")

  tiny_png <- as.raw(c(
    0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a,
    0x00, 0x00, 0x00, 0x0d, 0x49, 0x48, 0x44, 0x52,
    0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01,
    0x08, 0x02, 0x00, 0x00, 0x00, 0x90, 0x77, 0x53,
    0xde, 0x00, 0x00, 0x00, 0x0c, 0x49, 0x44, 0x41,
    0x54, 0x78, 0x9c, 0x63, 0xf8, 0xcf, 0xc0, 0x00,
    0x00, 0x03, 0x01, 0x01, 0x00, 0x18, 0xdd, 0x8d,
    0xb0, 0x00, 0x00, 0x00, 0x00, 0x49, 0x45, 0x4e,
    0x44, 0xae, 0x42, 0x60, 0x82
  ))
  png_uri <- paste0("data:image/png;base64,", base64enc::base64encode(tiny_png))

  doc1 <- jsonlite::read_json(test_path("fixtures/bibr12/v13_full.json"), simplifyVector = FALSE)
  doc1$paper_id <- "arch-1"
  doc1$figure[[1L]]$image <- png_uri
  doc2 <- jsonlite::read_json(test_path("fixtures/bibr12/v13_publisher_xml.json"), simplifyVector = FALSE)
  doc2$paper_id <- "arch-2"
  if (length(doc2$figure) > 0L) doc2$figure[[1L]]$image <- png_uri

  td <- tempfile("bibr_arch_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # 1. Single-paper .bibr archive
  single_path <- file.path(td, "single.bibr")
  write_bibr_archive(doc1, single_path, compression_level = 6L)
  expect_true(is_bibr_archive(single_path))

  insp <- inspect_bibr_archive(single_path)
  expect_equal(insp$papers, 1L)
  expect_equal(insp$figures, 1L)
  expect_equal(insp$profile, "full")
  expect_equal(insp$entries$paper_id, "arch-1")

  p_single <- read(single_path)
  expect_true(inherits(p_single, "scivrs_paper"))
  expect_equal(p_single$paper_id, "arch-1")
  expect_true(is.na(p_single$figure$image[[1L]]))

  p_single_img <- read(single_path, include_images = TRUE)
  expect_equal(p_single_img$figure$image[[1L]], png_uri)

  # MCP reader accepts single-paper .bibr
  mcp_p <- .mcp_read_paper(single_path)
  expect_equal(mcp_p$paper_id, "arch-1")

  # 2. Multi-paper .bibr corpus archive (deduplicating shared figure blob)
  corpus_path <- file.path(td, "corpus.bibr")
  write_bibr_archive(list(doc1, doc2), corpus_path, compression_level = 6L)
  insp_multi <- inspect_bibr_archive(corpus_path)
  expect_equal(insp_multi$papers, 2L)
  expect_equal(insp_multi$figures, 1L) # shared PNG stored once

  expect_equal(list_bibr_corpus(corpus_path), c("arch-1", "arch-2"))
  loaded_multi <- read(corpus_path)
  expect_true(inherits(loaded_multi, "scivrs_paperlist"))
  expect_equal(names(loaded_multi), c("arch-1", "arch-2"))

  sub <- read_bibr_corpus(corpus_path, paper_ids = c("arch-2", "arch-1"))
  expect_equal(names(sub), c("arch-2", "arch-1"))

  # 3. profile = "core" + drop_table_html = TRUE
  core_path <- file.path(td, "core.bibr")
  write_bibr_archive(doc1, core_path, profile = "core", drop_table_html = TRUE, compression_level = 3L)
  insp_core <- inspect_bibr_archive(core_path)
  expect_equal(insp_core$profile, "core")
  expect_equal(insp_core$transforms, "drop_table_html")
  p_core <- read(core_path)
  expect_equal(p_core$paper_id, "arch-1")

  # 4. Writing from scivrs_paper / scivrs_paperlist objects
  from_obj_path <- file.path(td, "from_paperlist.bibr")
  write_bibr_archive(loaded_multi, from_obj_path, compression_level = 3L)
  reloaded <- read(from_obj_path)
  expect_equal(names(reloaded), c("arch-1", "arch-2"))

  # 5. Sharded batch layout (<out>/shards/part-NNNNN.bibr) with --force dedup
  batch_dir <- file.path(td, "batch_out")
  shards_dir <- file.path(batch_dir, "shards")
  written_shards <- write_bibr_archive(list(doc1, doc2), shards_dir, shard_size = 1L, compression_level = 3L)
  expect_equal(basename(written_shards), c("part-00001.bibr", "part-00002.bibr"))
  doc1_upd <- doc1
  doc1_upd$metadata$title <- "Updated Archive Title"
  doc1_upd$metadata$title_formatted <- "Updated Archive Title"
  write_bibr_archive(doc1_upd, file.path(shards_dir, "part-00003.bibr"), compression_level = 3L)
  writeLines('{"run_id": "b1"}', file.path(batch_dir, "run_info.json"))

  expect_equal(list_bibr_corpus(batch_dir), c("arch-1", "arch-2"))
  batch_loaded <- read(batch_dir)
  expect_equal(names(batch_loaded), c("arch-1", "arch-2"))
  expect_equal(batch_loaded$`arch-1`$info$title, "Updated Archive Title")

  # 6. Tamper detection rejects modified block bytes
  raw_bytes <- readBin(single_path, "raw", n = file.info(single_path)$size)
  idx <- .bibr_zip_index(single_path)
  blk <- Filter(\(e) startsWith(e$name, "papers/"), idx)[[1L]]
  tampered <- file.path(td, "tampered.bibr")
  tampered_bytes <- raw_bytes
  # Flip last byte of compressed block payload
  flip_pos <- blk$lho + 30L + nchar(blk$name) + blk$comp_size
  tampered_bytes[[flip_pos]] <- as.raw(bitwXor(as.integer(tampered_bytes[[flip_pos]]), 255L))
  writeBin(tampered_bytes, tampered)
  expect_error(read_bibr_archive(tampered, verify = TRUE), "SHA-256 mismatch")
})


test_that("Parquet 13.x _paper_extras, _completed_at_raw, and nested extra_json restore losslessly", {
  paper_row <- list(
    paper_id = "pq-ext-1",
    schema_version = "13.2",
    file_name = "paper.pdf",
    sha256 = strrep("a", 64),
    input_format = "pdf",
    title = "Parquet Extras Paper",
    producer = "bibr",
    producer_version = "0.10.0",
    completed_at = "2026-06-01T12:00:00Z",
    extraction_extra_json = jsonlite::toJSON(
      list(
        `_completed_at_raw` = "2026-06-01T14:00:00+02:00",
        `_present` = list("pages"),
        `_paper_extras` = list(
          root = list(future_root = list(k = "v")),
          source = list(u = list(ingest_id = "ing-9")),
          metadata = list(u = list(journal_abbrev = "J. Test.")),
          tables = list(
            text = list(`0` = list(u = list(lang_score = 0.99))),
            bib_match = list(
              `0` = list(
                u = list(match_rank = 1L),
                n = list(author = list(`0` = list(u = list(orcid = "0000-0001-2345-6789"))))
              )
            )
          ),
          ext_nested = list(producer = list(channel = "beta")),
          ext_tables = list(extraction_pages = list(`0` = list(u = list(dpi = 300L))))
        )
      ),
      auto_unbox = TRUE
    )
  )
  table_rows <- list(
    text = list(list(paper_id = "pq-ext-1", text_id = 1L, text = "Hello.", kind = "body")),
    bib_match = list(list(
      paper_id = "pq-ext-1", bib_id = 1L, service = "crossref",
      author = list(list(given = "Ada", family = "Lovelace"))
    )),
    extraction_pages = list(list(paper_id = "pq-ext-1", page = 1L, width = 612, height = 792))
  )

  rec <- .bibr_reconstruct_paper_list(paper_row, table_rows, include_images = FALSE)
  expect_equal(rec$future_root$k, "v")
  expect_equal(rec$source$ingest_id, "ing-9")
  expect_equal(rec$metadata$journal_abbrev, "J. Test.")
  expect_equal(rec$text[[1L]]$lang_score, 0.99)
  expect_equal(rec$bib_match[[1L]]$match_rank, 1L)
  expect_equal(rec$bib_match[[1L]]$author[[1L]]$orcid, "0000-0001-2345-6789")
  expect_equal(rec$extraction$completed_at, "2026-06-01T14:00:00+02:00")
  expect_equal(rec$extraction$producer$channel, "beta")
  expect_equal(rec$extraction$pages[[1L]]$dpi, 300L)
  expect_false("_paper_extras" %in% names(rec$extraction))
  expect_false("_completed_at_raw" %in% names(rec$extraction))

  # Nested Parquet extra_json restoration
  nested <- list(
    paper_id = "pq-ext-2",
    schema_version = "13.2",
    source = list(file_name = "p.pdf", sha256 = strrep("b", 64), input_format = "pdf"),
    metadata = list(title = "Nested"),
    text = list(list(text_id = 1L, text = "Hi.", kind = "body")),
    extraction_json = '{"producer":{"name":"bibr","version":"0.10.0"}}',
    extra_json = '{"root":{"future_nested_root":123},"metadata":{"u":{"extra_meta":"yes"}},"tables":{"text":{"0":{"u":{"custom_tag":"ok"}}}}}'
  )
  norm <- .bibr_normalize_nested_row(nested)
  expect_false("extra_json" %in% names(norm))
  expect_equal(norm$future_nested_root, 123L)
  expect_equal(norm$metadata$extra_meta, "yes")
  expect_equal(norm$text[[1L]]$custom_tag, "ok")
})
