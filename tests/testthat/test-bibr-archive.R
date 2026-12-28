test_that("Committed Python-generated v13_full.bibr matches golden SHA-256 digests bit-for-bit", {
  can_zst <- requireNamespace("archive", quietly = TRUE) ||
    .bibr_arrow_has_zstd() ||
    nzchar(Sys.which("zstd"))
  skip_if_not(can_zst, "No Zstandard backend available")

  py_arch <- test_path("fixtures/bibr12/v13_full.bibr")
  py_json <- test_path("fixtures/bibr12/v13_full.json")
  expect_true(file.exists(py_arch))
  expect_true(is_bibr_archive(py_arch))

  golden_export_sha <- "8247fcafb739614f23b401cfa5d74e00b337cadb0776b31dfed5c67ef6c1c48e"
  golden_content_sha <- "0a84a778e69f92b423d9187ef5c765ccd387876c1f1751b6760d98c0c5345a05"

  insp <- inspect_bibr_archive(py_arch)
  expect_equal(insp$format_version, 1L)
  expect_equal(insp$codec_version, 1L)
  expect_equal(insp$papers, 1L)
  expect_equal(insp$entries$paper_id, "demo")
  expect_equal(insp$entries$export_sha256, golden_export_sha)
  expect_equal(insp$entries$content_sha256, golden_content_sha)

  # Raw read defaults include_images = TRUE and matches original JSON byte-for-byte
  raw_list <- read_bibr_archive(py_arch, verify = TRUE, raw = TRUE)
  expect_equal(names(raw_list), "demo")
  ref_doc <- .bibr_parse_json_strict(
    paste(readLines(py_json, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    preserve_bigints = TRUE
  )
  expect_identical(.bibr_compute_export_sha256(raw_list$demo), golden_export_sha)
  expect_identical(.bibr_compute_content_sha256(raw_list$demo), golden_content_sha)
  expect_identical(.bibr_canonical_json_bytes(raw_list$demo), .bibr_canonical_json_bytes(ref_doc))

  # write_bibr_archive accepts the named raw-export list directly and stays bit-exact
  rt_path <- tempfile(fileext = ".bibr")
  on.exit(unlink(rt_path), add = TRUE)
  write_bibr_archive(raw_list, rt_path, compression_level = 3L)
  expect_identical(inspect_bibr_archive(rt_path)$entries$export_sha256, golden_export_sha)

  # Default read returns scivrs_paper
  p <- read(py_arch)
  expect_true(inherits(p, "scivrs_paper"))
  expect_equal(p$paper_id, "demo")
})


test_that("CRC-32 fallback and digest implementations match IEEE 802.3 known answers", {
  to_hex_be <- function(le4) {
    paste(sprintf("%02x", as.integer(rev(le4))), collapse = "")
  }
  expect_equal(to_hex_be(.bibr_crc32_le_fallback(raw(0))), "00000000")
  expect_equal(to_hex_be(.bibr_crc32_le_raw(raw(0))), "00000000")

  kat <- charToRaw("123456789")
  expect_equal(to_hex_be(.bibr_crc32_le_fallback(kat)), "cbf43926")
  expect_equal(to_hex_be(.bibr_crc32_le_raw(kat)), "cbf43926")

  fp <- test_path("fixtures/bibr12/v13_full.json")
  fraw <- readBin(fp, "raw", n = file.info(fp)$size)
  expect_equal(to_hex_be(.bibr_crc32_le_fallback(fraw)), "5695f4b4")
  expect_equal(to_hex_be(.bibr_crc32_le_raw(fraw)), "5695f4b4")
})


test_that("Canonical JSON formatting matches Python across numeric boundaries, bigints, and strings", {
  cases <- list(
    list(val = 0.0, exp = "0.0"),
    list(val = -0.0, exp = "-0.0"),
    list(val = 1.0, exp = "1.0"),
    list(val = 2^-24, exp = "5.960464477539063e-08"),
    list(val = 0.9012798070907593, exp = "0.9012798070907593"),
    list(val = 1e-4, exp = "0.0001"),
    list(val = 1e-5, exp = "1e-05"),
    list(val = 1e15, exp = "1000000000000000.0"),
    list(val = 1e15 + 0.5, exp = "1000000000000000.5"),
    list(val = 1e16, exp = "1e+16"),
    list(val = 1.5e16, exp = "1.5e+16"),
    list(val = 1.2345678901234568e16, exp = "1.2345678901234568e+16"),
    list(val = 1.7976931348623157e308, exp = "1.7976931348623157e+308"),
    list(val = 5e-324, exp = "5e-324"),
    list(val = 1e-323, exp = "1e-323")
  )
  for (cs in cases) {
    expect_identical(.bibr_canonical_json_str(cs$val), cs$exp)
  }

  # Bigints beyond 32-bit R integer preserve exact decimal integer tokens alongside long-fraction floats
  big_json <- '{"a":2147483648,"b":-2147483648,"c":9007199254740993,"d":-9007199254740993,"e":42,"f":0.9012798070907593,"g":1.2345678901234568e+16}'
  parsed_big <- .bibr_parse_json_strict(big_json, preserve_bigints = TRUE)
  expect_identical(.bibr_canonical_json_str(parsed_big), big_json)

  # NaN and Inf are rejected
  expect_error(.bibr_canonical_json_str(NaN), "NaN or Inf")
  expect_error(.bibr_canonical_json_str(Inf), "NaN or Inf")
  expect_error(.bibr_canonical_json_str(-Inf), "NaN or Inf")

  # Control characters, solidus (no \/ escape), and UTF-8
  expect_identical(
    .bibr_canonical_json_str(list(html = "<i>a/b</i>", ctrl = "a\tb\nc\r\x01")),
    '{"ctrl":"a\\tb\\nc\\r\\u0001","html":"<i>a/b</i>"}'
  )

  # Embedded \u0000 rejected cleanly
  expect_error(.bibr_parse_json_strict('{"s":"a\\u0000b"}'), "NUL")

  # NA normalized out of content_sha256 identically to NULL
  d_null <- list(paper_id = "x", metadata = list(title = "T", doi = NULL))
  d_na <- list(paper_id = "x", metadata = list(title = "T", doi = NA_character_))
  expect_identical(.bibr_compute_content_sha256(d_null), .bibr_compute_content_sha256(d_na))
})


test_that("Codec v1 emits all column/derivation tags, handles mixed NULLs, empty HTML rows, and {} tables", {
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

  long_cite <- "Smith, Johnson, Williams, Brown, Jones, Garcia, and Miller (2020a, 2020b)"
  long_stat <- "F(2, 148) = 14.37, p < .0001, partial eta^2 = 0.163, 95% CI [0.08, 0.25]"
  long_url <- "https://osf.io/repositories/very-long-reproducible-materials-bundle-2026/"
  body_s <- paste0("See ", long_cite, " and ", long_stat, " at ", long_url, " for details.")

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
    list(text_id = 3L, text = body_s, kind = "body",
         paragraph_id = 2L, section_id = 2L, page_number = 1L,
         formatted = body_s, future_row_only = 42L),
    list(text_id = 4L, text = "Figure 1. A comprehensive sample plot showing all experimental groups across time.",
         kind = "caption", paragraph_id = NULL, section_id = NULL, page_number = 2L,
         formatted = "<b>Figure 1.</b> A comprehensive sample plot showing all experimental groups across time."),
    list(text_id = 5L, text = "Table 1. Summary statistics across all cohorts and experimental conditions.",
         kind = "caption", paragraph_id = NULL, section_id = NULL, page_number = 2L,
         formatted = NULL),
    list(text_id = 6L, text = NULL, kind = "body",
         paragraph_id = 3L, section_id = 2L, page_number = 2L,
         formatted = NULL),
    list(text_id = 7L, text = "Entity test: <tag> & &lt;keep&gt;", kind = "body",
         paragraph_id = 3L, section_id = 2L, page_number = 2L,
         formatted = "Entity test: &lt;tag&gt; &amp; &amp;lt;keep&amp;gt;")
  )
  # Mixed derived + explicit NULL in xref (dslice), stat (dslice), url (dslice),
  # figure (dref), and table (dhtml + empty HTML row)
  c_start <- regexpr(long_cite, body_s, fixed = TRUE)[[1L]] - 1L
  c_end <- c_start + nchar(long_cite)
  doc$xref <- list(
    list(xref_id = 1L, target_id = 1L, xref_type = "bibliography_ref", contents = long_cite,
         text_id = 3L, start = c_start, end = c_end),
    list(xref_id = 2L, target_id = 1L, xref_type = "bibliography_ref", contents = NULL,
         text_id = 3L, start = c_start, end = c_end),
    list(xref_id = 3L, target_id = 1L, xref_type = "bibliography_ref", contents = long_cite,
         text_id = 3L, start = c_start, end = c_end),
    list(xref_id = 4L, target_id = 1L, xref_type = "bibliography_ref", contents = long_cite,
         text_id = 3L, start = c_start, end = c_end),
    list(xref_id = 5L, target_id = 1L, xref_type = "bibliography_ref", contents = long_cite,
         text_id = 3L, start = c_start, end = c_end),
    list(xref_id = 6L, target_id = 99L, xref_type = "figure_reference", contents = long_cite,
         text_id = 3L, start = c_start, end = c_end)
  )
  s_start <- regexpr(long_stat, body_s, fixed = TRUE)[[1L]] - 1L
  s_end <- s_start + nchar(long_stat)
  doc$stat <- list(
    list(stat_id = 1L, text_id = 3L, start = s_start, end = s_end, grp_id = 1L,
         verbatim = long_stat, lhs = "F", df = "2, 148", comp = "=", rhs = "14.37"),
    list(stat_id = 2L, text_id = 3L, start = s_start, end = s_end, grp_id = 1L,
         verbatim = NULL, lhs = "F", df = "2, 148", comp = "=", rhs = "14.37"),
    list(stat_id = 3L, text_id = 3L, start = s_start, end = s_end, grp_id = 1L,
         verbatim = long_stat, lhs = "F", df = "2, 148", comp = "=", rhs = "14.37")
  )
  u_start <- regexpr(long_url, body_s, fixed = TRUE)[[1L]] - 1L
  u_end <- u_start + nchar(long_url)
  doc$url <- list(
    list(url_id = 1L, href = long_url, link_text = long_url,
         text_id = 3L, start = u_start, end = u_end, table_id = NULL),
    list(url_id = 2L, href = long_url, link_text = NULL,
         text_id = 3L, start = u_start, end = u_end, table_id = NULL)
  )
  doc$figure <- list(
    list(figure_id = 1L, label = "Figure 1", section_id = 2L, text_id = 4L,
         caption = "Figure 1. A comprehensive sample plot showing all experimental groups across time.",
         page_number = 2L, image = png_uri, alt_text = NULL, image_file = NULL),
    list(figure_id = 2L, label = "Figure 2", section_id = 2L, text_id = 4L,
         caption = NULL, page_number = 2L,
         image = paste0(png_uri, "\n"), alt_text = NULL, image_file = NULL)
  )
  doc$table <- list(
    list(table_id = 1L, label = "Table 1", section_id = 2L, text_id = 5L,
         caption = "Table 1. Summary statistics across all cohorts and experimental conditions.",
         page_number = 2L,
         contents = list(list("A & B", "C < D"), list(), list("1", "2")),
         html = "<table><thead><tr><th>A &amp; B</th><th>C &lt; D</th></tr></thead><tbody><tr></tr><tr><td>1</td><td>2</td></tr></tbody></table>",
         header_rows = 1L),
    list(table_id = 2L, label = "Table 2", section_id = 2L, text_id = 5L,
         caption = NULL, page_number = 2L,
         contents = list(list("Col1", "Col2"), list("v1", "v2")),
         html = NULL,
         header_rows = 1L)
  )
  # Zero-column {} rows table
  empty_obj <- structure(list(), names = character(0))
  doc$footnote <- list(empty_obj, empty_obj, empty_obj)

  blobs_env <- new.env(hash = TRUE, parent = emptyenv())
  expect_no_warning(enc <- .bibr_encode_paper(doc, blobs_env = blobs_env, verify_roundtrip = TRUE))
  expect_equal(enc[["$v"]], 1L)
  expect_false("$raw" %in% names(enc))
  expect_equal(length(ls(blobs_env)), 1L)

  # Verify actual encoding tags were emitted (not fallen back to $raw or literal)
  expect_true("title:fmt" %in% unlist(enc[["$m"]]))
  expect_true("abstract:join" %in% unlist(enc[["$m"]]))
  expect_equal(enc$p$text$d$text_id[[1L]], "seq")
  expect_equal(enc$p$text$d$text[[1L]], "dfmt")
  expect_equal(enc$p$text$d$future_row_only[[1L]], "opt")
  expect_equal(enc$p$xref$d$text_id[[1L]], "c")
  expect_equal(enc$p$xref$d$xref_type[[1L]], "sp")
  expect_equal(enc$p$xref$d$contents[[1L]], "dslice")
  expect_equal(enc$p$stat$d$verbatim[[1L]], "dslice")
  expect_equal(enc$p$url$d$link_text[[1L]], "dslice")
  expect_equal(enc$p$figure$d$caption[[1L]], "dref")
  expect_equal(enc$p$table$d$html[[1L]], "dhtml")

  dec <- .bibr_decode_paper(enc, blobs_env = blobs_env, restore_images = TRUE)
  expect_identical(.bibr_canonical_json_bytes(dec), .bibr_canonical_json_bytes(doc))
  expect_null(dec$text[[6L]]$text)
  expect_null(dec$xref[[2L]]$contents)
  expect_null(dec$figure[[2L]]$caption)
  expect_null(dec$table[[2L]]$html)
  expect_identical(.bibr_canonical_json_str(dec$footnote), "[{},{},{}]")

  # Direct decode test for zero-column columnar spec [{}, {}, {}]
  zero_col_spec <- list(`$c` = 1L, n = 3L, k = list(), d = stats::setNames(list(), character(0)))
  zero_dec <- .bibr_decode_table(zero_col_spec, new.env(parent = emptyenv()))
  expect_identical(.bibr_canonical_json_str(zero_dec), "[{},{},{}]")

  # Duplicate text_id disables dref/dslice safely
  doc_dup_tid <- doc
  doc_dup_tid$text[[2L]]$text_id <- 3L
  enc_dup <- .bibr_encode_paper(doc_dup_tid, blobs_env = new.env(parent = emptyenv()), verify_roundtrip = TRUE)
  expect_false("$raw" %in% names(enc_dup))
  dec_dup <- .bibr_decode_paper(enc_dup, blobs_env = new.env(parent = emptyenv()), restore_images = FALSE)
  expect_identical(dec_dup$xref[[1L]]$contents, long_cite)

  # Reserved key collision falls back cleanly to $raw
  doc_coll <- doc
  doc_coll[["$v"]] <- "user-key"
  enc_coll <- .bibr_encode_paper(doc_coll, blobs_env = new.env(parent = emptyenv()))
  expect_true("$raw" %in% names(enc_coll))
  dec_coll <- .bibr_decode_paper(enc_coll)
  expect_identical(.bibr_canonical_json_bytes(dec_coll), .bibr_canonical_json_bytes(doc_coll))

  # content_sha256 invariant to paper_id, source, completed_at, and figure.image
  doc2 <- doc
  doc2$paper_id <- "other-id"
  doc2$source$file_name <- "renamed.pdf"
  doc2$extraction$completed_at <- "2099-01-01T00:00:00Z"
  doc2$figure[[1L]]["image"] <- list(NULL)
  expect_identical(.bibr_compute_content_sha256(doc), .bibr_compute_content_sha256(doc2))
  expect_false(identical(.bibr_compute_export_sha256(doc), .bibr_compute_export_sha256(doc2)))
})


test_that("Hostile, corrupt, and edge-case inputs are safely rejected", {
  # C1: strict JSON parser never reads files or URLs
  expect_error(.bibr_parse_json_strict("/etc/passwd"), "Malformed JSON")
  expect_error(.bibr_parse_json_strict("http://127.0.0.1:1/never"), "Malformed JSON")

  # C2 / H5: huge n bomb, byte-expansion bomb, and bad indices rejected before allocating
  env0 <- new.env(parent = emptyenv())
  bomb_n <- list(`$c` = 1L, n = 20000000L, k = list("a"), d = list(a = list("c", 1L)))
  expect_error(.bibr_decode_table(bomb_n, env0), "row count|cell limit")

  bomb_bytes <- list(
    `$v` = 1L, `$t` = list("text"),
    p = list(text = list(`$c` = 1L, n = 5000L, k = list("a"), d = list(a = list("c", strrep("A", 10000)))))
  )
  expect_error(.bibr_decode_paper(bomb_bytes, max_bytes = 1e6), "expands to more than")

  bad_neg <- list(`$c` = 1L, n = 4L, k = list("a"), d = list(a = list("sp", 0L, list(-2L), list(1L))))
  expect_error(.bibr_decode_table(bad_neg, env0), ">= 0")

  bad_dup <- list(`$c` = 1L, n = 4L, k = list("a"), d = list(a = list("sp", 0L, list(1L, 1L), list(1L, 2L))))
  expect_error(.bibr_decode_table(bad_dup, env0), "Duplicate index")

  bad_oob <- list(`$c` = 1L, n = 4L, k = list("a"), d = list(a = list("opt", list(4L), list("v", list(1L)))))
  expect_error(.bibr_decode_table(bad_oob, env0), "<= 3")

  bad_frac <- list(`$c` = 1L, n = 4L, k = list("a"), d = list(a = list("sp", 0L, list(0.5), list(1L))))
  expect_error(.bibr_decode_table(bad_frac, env0), "finite integer")

  # Out-of-bounds dslice rejected
  tmap <- new.env(hash = TRUE, parent = emptyenv())
  assign("1", "short", envir = tmap)
  bad_slice <- list(
    `$c` = 1L, n = 1L, k = list("text_id", "start", "end", "contents"),
    d = list(
      text_id = list("c", 1L), start = list("c", 0L), end = list("c", 99L),
      contents = list("dslice", "text_id", "start", "end", TRUE, list())
    )
  )
  expect_error(.bibr_decode_table(bad_slice, tmap), "dslice end")

  # L1 / M8: is_bibr_archive() safely returns FALSE on EPUB and embedded NULs
  td <- tempfile("bibr_hostile_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  epub_path <- file.path(td, "book.epub")
  zst_epub <- .bibr_zip_stream_open(epub_path)
  .bibr_zip_stream_add(zst_epub, "mimetype", charToRaw("application/epub+zip"))
  .bibr_zip_stream_close(zst_epub)
  expect_false(is_bibr_archive(epub_path))

  nul_path <- file.path(td, "nuls.bin")
  writeBin(c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), raw(80)), nul_path)
  expect_false(is_bibr_archive(nul_path))
  expect_false(is_bibr_archive(file.path(td, "does_not_exist.bibr")))

  # H5: Duplicate ZIP members rejected
  dup_zip <- file.path(td, "dup.bibr")
  zst_dup <- .bibr_zip_stream_open(dup_zip)
  .bibr_zip_stream_add(zst_dup, "mimetype", charToRaw(.bibr_archive_mimetype))
  .bibr_zip_stream_add(zst_dup, "manifest.json", charToRaw("{}"))
  .bibr_zip_stream_add(zst_dup, "manifest.json", charToRaw("{}"))
  .bibr_zip_stream_close(zst_dup)
  expect_error(.bibr_zip_index(dup_zip), "duplicate ZIP member")

  # H3 / H4 / L2: writer argument validation, dir refusal, data.frame refusal, RNG invariance
  doc1 <- jsonlite::read_json(test_path("fixtures/bibr12/v13_full.json"), simplifyVector = FALSE)
  expect_error(write_bibr_archive(doc1, td), "existing directory")
  expect_error(write_bibr_archive(doc1, file.path(td, "x.bibr"), compression_level = 1.9), "finite integer")
  expect_error(write_bibr_archive(doc1, file.path(td, "x.bibr"), shard_size = 1.5), "finite integer")

  df_doc <- jsonlite::read_json(test_path("fixtures/bibr12/v13_full.json"), simplifyVector = TRUE)
  expect_error(write_bibr_archive(df_doc, file.path(td, "df.bibr")), "data.frame")

  # Empty directory gives clear error in read_bibr_archive
  empty_dir <- file.path(td, "empty_dir")
  dir.create(empty_dir)
  expect_error(read_bibr_archive(empty_dir), "No .bibr archive files found")

  can_zst <- requireNamespace("archive", quietly = TRUE) ||
    .bibr_arrow_has_zstd() ||
    nzchar(Sys.which("zstd"))
  skip_if_not(can_zst, "No Zstandard backend available")

  # M9: writing does not mutate .Random.seed
  set.seed(12345L)
  seed_before <- .Random.seed
  zero_path <- file.path(td, "zero.bibr")
  write_bibr_archive(list(), zero_path, compression_level = 3L)
  expect_identical(.Random.seed, seed_before)

  # 0-paper archive round-trip (empty Zstd frame!)
  expect_true(is_bibr_archive(zero_path))
  insp0 <- inspect_bibr_archive(zero_path)
  expect_equal(insp0$papers, 0L)
  expect_equal(length(read_bibr_archive(zero_path)), 0L)

  # ZIP CRC-32 corruption rejected even with verify = FALSE
  good_path <- file.path(td, "good.bibr")
  write_bibr_archive(doc1, good_path, compression_level = 3L)
  raw_bytes <- readBin(good_path, "raw", n = file.info(good_path)$size)
  idx <- .bibr_zip_index(good_path)
  blk <- Filter(\(e) startsWith(e$name, "papers/"), idx)[[1L]]
  tampered <- file.path(td, "tampered.bibr")
  tampered_bytes <- raw_bytes
  flip_pos <- blk$lho + 30L + nchar(blk$name) + blk$comp_size
  tampered_bytes[[flip_pos]] <- as.raw(bitwXor(as.integer(tampered_bytes[[flip_pos]]), 255L))
  writeBin(tampered_bytes, tampered)
  expect_error(read_bibr_archive(tampered, verify = TRUE), "CRC-32 mismatch")
  expect_error(read_bibr_archive(tampered, verify = FALSE), "CRC-32 mismatch")

  # H3: Missing export_sha256 in index rejected when verify = TRUE (valid CRC)
  no_sha_path <- file.path(td, "no_export_sha.bibr")
  con_good <- file(good_path, "rb")
  on.exit(try(close(con_good), silent = TRUE), add = TRUE)
  idx_map <- stats::setNames(idx, vapply(idx, \(e) e$name, character(1)))
  m_bytes <- .bibr_zip_read_stored(con_good, idx_map, "manifest.json", max_bytes = 1e6)
  m_obj <- .bibr_parse_json_strict(.bibr_raw_to_utf8_strict(m_bytes))
  i_zst <- .bibr_zip_read_stored(con_good, idx_map, "index.jsonl.zst", max_bytes = 1e6)
  i_raw <- .bibr_decompress_zst_raw(i_zst)
  i_obj <- .bibr_parse_json_strict(trimws(.bibr_raw_to_utf8_strict(i_raw)))
  i_obj[["export_sha256"]] <- NULL
  bad_idx_raw <- charToRaw(paste0(.bibr_compact_json_str(i_obj), "\n"))
  bad_idx_zst <- .bibr_compress_zst_raw(bad_idx_raw, level = 3L)
  m_obj$index$raw_bytes <- .bibr_int(length(bad_idx_raw))
  m_obj$index$compressed_bytes <- .bibr_int(length(bad_idx_zst))
  m_obj$index$raw_sha256 <- .bibr_sha256_raw(bad_idx_raw)
  m_obj$index$zstd_sha256 <- .bibr_sha256_raw(bad_idx_zst)
  b_zst <- .bibr_zip_read_stored(con_good, idx_map, "papers/00000.jsonl.zst", max_bytes = 1e6)
  close(con_good)
  zst_bad <- .bibr_zip_stream_open(no_sha_path)
  .bibr_zip_stream_add(zst_bad, "mimetype", charToRaw(.bibr_archive_mimetype))
  .bibr_zip_stream_add(zst_bad, "papers/00000.jsonl.zst", b_zst)
  .bibr_zip_stream_add(zst_bad, "index.jsonl.zst", bad_idx_zst)
  .bibr_zip_stream_add(zst_bad, "manifest.json", .bibr_canonical_json_bytes(m_obj))
  .bibr_zip_stream_close(zst_bad)
  expect_error(inspect_bibr_archive(no_sha_path), "SHA-256")
  expect_error(read_bibr_archive(no_sha_path, verify = TRUE), "SHA-256")

  # Zstd levels 1, 19, 20, 22 round-trip cleanly
  for (lvl in c(1L, 19L, 20L, 22L)) {
    lp <- file.path(td, sprintf("lvl_%d.bibr", lvl))
    write_bibr_archive(doc1, lp, compression_level = lvl)
    expect_equal(inspect_bibr_archive(lp)$compression_level, lvl)
    expect_equal(read_bibr_archive(lp)[[1L]]$paper_id, doc1$paper_id)
  }
})


test_that("write_bibr_archive, read_bibr_archive, sharded append, recursive read(), MCP, and Plumber work end-to-end", {
  can_zst <- requireNamespace("archive", quietly = TRUE) ||
    .bibr_arrow_has_zstd() ||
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

  # 1. Single-paper .bibr archive (levels 1, 3, 19, 20, 22 work)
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
  expect_equal(insp_multi$figures, 1L)

  expect_equal(list_bibr_corpus(corpus_path), c("arch-1", "arch-2"))
  loaded_multi <- read(corpus_path)
  expect_true(inherits(loaded_multi, "scivrs_paperlist"))
  expect_equal(names(loaded_multi), c("arch-1", "arch-2"))

  sub <- read_bibr_corpus(corpus_path, paper_ids = c("arch-2", "arch-1"))
  expect_equal(names(sub), c("arch-2", "arch-1"))

  # MCP rejects multi-paper .bibr and duplicate-ID 2-entry .bibr cleanly via inspect_bibr_archive
  expect_error(.mcp_read_paper(corpus_path), "single-paper .bibr archive, got 2 papers")
  dup_id_path <- file.path(td, "dup_id.bibr")
  .bibr_write_single_archive(list(doc1, doc1), dup_id_path, compression_level = 3L,
                             allow_duplicate_ids = TRUE)
  expect_error(.mcp_read_paper(dup_id_path), "single-paper .bibr archive, got 2 papers")

  # Plumber helpers::read_paper rejects multi-paper .bibr via .bibr_open_archive_meta without reading blocks
  helpers_fp <- system.file("plumber/utils/helpers.R", package = "metacheck")
  if (nzchar(helpers_fp) && requireNamespace("logger", quietly = TRUE)) {
    penv <- new.env(parent = globalenv())
    sys.source(helpers_fp, envir = penv)
    res_multi <- penv$read_paper(corpus_path, "req-multi")
    expect_false(res_multi$success)
    expect_match(res_multi$error, "paper limit|single-paper")
    res_dup <- penv$read_paper(dup_id_path, "req-dup")
    expect_false(res_dup$success)
    expect_match(res_dup$error, "paper limit|single-paper")
    res_one <- penv$read_paper(single_path, "req-one")
    expect_true(res_one$success)
    expect_equal(res_one$paper$paper_id, "arch-1")
  }

  # JSONL record with embedded \u0000 warns and skips only the bad paper
  jsonl_nul <- file.path(td, "mixed_nul.jsonl")
  writeLines(c(
    '{"paper_id":"bad-nul","schema_version":"13.0","metadata":{"title":"a\\u0000b"}}',
    .bibr_compact_json_str(doc1)
  ), jsonl_nul)
  expect_warning(j_raw <- read_bibr_corpus(jsonl_nul, raw = TRUE), "embedded NUL")
  expect_equal(names(j_raw), "arch-1")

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

  # 5. Sharded batch layout appends after existing shards (never overwrites part-00001)
  batch_dir <- file.path(td, "batch_out")
  shards_dir <- file.path(batch_dir, "shards")
  written_1 <- write_bibr_archive(list(doc1, doc2), shards_dir, shard_size = 1L, compression_level = 3L)
  expect_equal(basename(written_1), c("part-00001.bibr", "part-00002.bibr"))
  doc1_upd <- doc1
  doc1_upd$metadata$title <- "Updated Archive Title"
  doc1_upd$metadata$title_formatted <- "Updated Archive Title"
  written_2 <- write_bibr_archive(list(doc1_upd), shards_dir, shard_size = 1L, compression_level = 3L)
  expect_equal(basename(written_2), "part-00003.bibr")
  writeLines('{"run_id": "b1"}', file.path(batch_dir, "run_info.json"))

  expect_equal(list_bibr_corpus(batch_dir), c("arch-1", "arch-2"))
  batch_loaded <- read(batch_dir)
  expect_equal(names(batch_loaded), c("arch-1", "arch-2"))
  expect_equal(batch_loaded$`arch-1`$info$title, "Updated Archive Title")

  # 6. Folder with standalone .bibr + subfolder JSON + PDF warning respects recursive = TRUE
  mixed_dir <- file.path(td, "mixed_docs")
  sub_dir <- file.path(mixed_dir, "sub")
  dir.create(sub_dir, recursive = TRUE)
  file.copy(single_path, file.path(mixed_dir, "top.bibr"))
  jsonlite::write_json(doc2, file.path(sub_dir, "nested.json"), auto_unbox = TRUE, null = "null", na = "null")
  writeLines("%PDF-1.5", file.path(mixed_dir, "ignored.pdf"))

  expect_warning(
    mixed_res <- read(mixed_dir, recursive = TRUE),
    "Not read, as not a JSON, XML or DOCX file: ignored.pdf"
  )
  expect_true(inherits(mixed_res, "scivrs_paperlist"))
  expect_setequal(names(mixed_res), c("arch-1", "arch-2"))
})


test_that("Parquet 13.x extras, NULL preservation, microsecond POSIXt, raw = TRUE, and winning-shard binding work", {
  # Exact microsecond POSIXt formatting matches Python datetime.isoformat() without 1-us truncation
  t_whole <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
  expect_equal(.bibr_arrow_val(t_whole), "2026-06-01T12:00:00Z")
  t_us <- as.POSIXct("2026-06-01 12:00:00.123456", tz = "UTC")
  expect_equal(.bibr_arrow_val(t_us), "2026-06-01T12:00:00.123456Z")

  # Arrow 1-element list column stays a JSON array (not unboxed scalar)
  list_df <- data.frame(paper_id = "p1", stringsAsFactors = FALSE)
  list_df$keywords <- I(list("single-kw"))
  list_recs <- .bibr_df_to_records(list_df)
  expect_identical(list_recs[[1L]]$keywords, list("single-kw"))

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
        `_present` = list("pages", "diagnostics"),
        diagnostics_extra = list(explicit_null_diag = NULL, diag_flag = TRUE),
        unknown = list(explicit_null_ext = NULL, custom_ext = "ok"),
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
      auto_unbox = TRUE,
      null = "null"
    )
  )
  table_rows <- list(
    text = list(list(paper_id = "pq-ext-1", text_id = 1L, text = "Hello.", kind = "body")),
    bib_match = list(list(
      paper_id = "pq-ext-1", bib_id = 1L, service = "crossref",
      author = list(list(given = "Ada", family = "Lovelace"))
    )),
    extraction_pages = list(list(paper_id = "pq-ext-1", page = 1L, width = 612, height = 792,
                                 source = NULL, ocr_backend = NULL, read_as = NULL)),
    extraction_section_classification = list(list(paper_id = "pq-ext-1", section_id = 1L,
                                                  header_supplied = NULL))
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
  expect_false("source" %in% names(rec$extraction$pages[[1L]]))
  expect_false("header_supplied" %in% names(rec$extraction$diagnostics$section_classification[[1L]]))
  # Explicit NULLs in diagnostics_extra and unknown are preserved
  expect_true("explicit_null_diag" %in% names(rec$extraction$diagnostics))
  expect_null(rec$extraction$diagnostics$explicit_null_diag)
  expect_true("explicit_null_ext" %in% names(rec$extraction))
  expect_null(rec$extraction$explicit_null_ext)
  expect_equal(rec$extraction$custom_ext, "ok")
  expect_false("_paper_extras" %in% names(rec$extraction))
  expect_false("_completed_at_raw" %in% names(rec$extraction))

  # Sharded relational Parquet binds child tables to winning parent shard (no ghost rows)
  # and read_bibr_corpus(..., raw = TRUE) exposes restored 13.x extras publicly
  td <- tempfile("pq_shard_bind_")
  tables_dir <- file.path(td, "tables")
  dir.create(file.path(tables_dir, "paper"), recursive = TRUE)
  dir.create(file.path(tables_dir, "text"), recursive = TRUE)
  dir.create(file.path(tables_dir, "footnote"), recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  touch <- function(rel) {
    fp <- file.path(tables_dir, rel)
    writeBin(charToRaw("PAR1"), fp)
    normalizePath(fp, mustWork = FALSE)
  }
  f_p1 <- touch("paper/part-00001.parquet")
  f_p2 <- touch("paper/part-00002.parquet")
  f_t1 <- touch("text/part-00001.parquet")
  f_t2 <- touch("text/part-00002.parquet")
  f_fn1 <- touch("footnote/part-00001.parquet")

  ts <- as.POSIXct("2026-12-13 12:00:00", tz = "UTC")
  store <- list()
  store[[f_p1]] <- data.frame(
    paper_id = c("p1", "p2"),
    schema_version = c("13.2", "13.2"),
    file_name = c("p1.pdf", "p2.pdf"),
    sha256 = c(strrep("1", 64), strrep("2", 64)),
    input_format = c("pdf", "pdf"),
    title = c("Old P1", "Paper Two"),
    producer = c("bibr", "bibr"),
    producer_version = c("0.10.0", "0.10.0"),
    completed_at = c(ts, ts),
    extraction_extra_json = c(NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )
  store[[f_p2]] <- data.frame(
    paper_id = "p1",
    schema_version = "13.2",
    file_name = "p1.pdf",
    sha256 = strrep("1", 64),
    input_format = "pdf",
    title = "Rerun P1 (No Footnotes)",
    producer = "bibr",
    producer_version = "0.10.0",
    completed_at = ts,
    extraction_extra_json = '{"_paper_extras":{"root":{"public_extra":"kept"}}}',
    stringsAsFactors = FALSE
  )
  store[[f_t1]] <- data.frame(
    paper_id = c("p1", "p2"), text_id = c(1L, 1L), paragraph_id = c(1L, 1L),
    section_id = c(1L, 1L), page_number = c(1L, 1L), kind = c("body", "body"),
    text = c("Old P1 text", "P2 text"), stringsAsFactors = FALSE
  )
  store[[f_t2]] <- data.frame(
    paper_id = "p1", text_id = 1L, paragraph_id = 1L,
    section_id = 1L, page_number = 1L, kind = "body",
    text = "New P1 text", stringsAsFactors = FALSE
  )
  # Only part-00001 has footnotes for p1 & p2; p1's winning shard is part-00002 (no footnote shard!)
  store[[f_fn1]] <- data.frame(
    paper_id = c("p1", "p2"), footnote_id = c(1L, 1L), label = c("1", "1"),
    text_id = c(1L, 1L), text = c("Old ghost footnote", "Valid P2 footnote"),
    page_number = c(1L, 1L), stringsAsFactors = FALSE
  )

  mock_reader <- function(path, paper_ids = NULL, col_select = NULL) {
    df <- store[[normalizePath(path, mustWork = FALSE)]]
    if (is.null(df)) return(data.frame())
    if (!is.null(paper_ids)) df <- df[df$paper_id %in% paper_ids, , drop = FALSE]
    if (!is.null(col_select)) df <- df[, intersect(col_select, names(df)), drop = FALSE]
    df
  }
  testthat::local_mocked_bindings(.bibr_read_parquet_file = mock_reader)

  raw_corpus <- read_bibr_corpus(td, raw = TRUE)
  expect_equal(names(raw_corpus), c("p1", "p2"))
  expect_equal(raw_corpus$p1$public_extra, "kept")
  expect_equal(length(raw_corpus$p1$footnote), 0L) # old footnote NOT resurrected!
  expect_equal(length(raw_corpus$p2$footnote), 1L) # p2 won in part-00001, keeps its footnote!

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


test_that("paper_write() and convert_bibr() support opt-in .bibr format while keeping JSON default", {
  skip_if_not(
    nzchar(Sys.which("zstd")) ||
      requireNamespace("archive", quietly = TRUE) ||
      requireNamespace("arrow", quietly = TRUE),
    "Zstd backend required for .bibr opt-in tests"
  )

  td <- withr::local_tempdir()
  base_doc <- .bibr_parse_json_strict(
    paste(readLines(test_path("fixtures/bibr12/v13_full.json"), warn = FALSE, encoding = "UTF-8"),
          collapse = "\n"),
    preserve_bigints = TRUE
  )
  doc1 <- base_doc
  doc1$paper_id <- "opt-1"
  doc2 <- base_doc
  doc2$paper_id <- "opt-2"
  doc2$metadata$title <- "Second Opt-In Paper"
  doc2$metadata$title_formatted <- "Second Opt-In Paper"
  src_arch <- file.path(td, "src_corpus.bibr")
  write_bibr_archive(list(doc1, doc2), src_arch, compression_level = 3L)
  papers <- read(src_arch)
  p1 <- papers[[1L]]

  # 1. paper_write() keeps JSON default
  default_out <- paper_write(p1, "default_paper", td)
  expect_true(grepl("\\.json$", default_out))
  expect_false(is_bibr_archive(default_out))

  # 2. paper_write(..., format = "bibr") and inferred ".bibr" extension
  explicit_out <- paper_write(p1, "explicit_paper", td, format = "bibr")
  expect_equal(basename(explicit_out), "explicit_paper.bibr")
  expect_true(is_bibr_archive(explicit_out))
  expect_equal(read(explicit_out)$paper_id, "opt-1")

  inferred_out <- paper_write(p1, "inferred.bibr", td)
  expect_equal(basename(inferred_out), "inferred.bibr")
  expect_true(is_bibr_archive(inferred_out))

  # 3. paper_write() on paperlist: single file_name -> one corpus .bibr (preserving per-paper
  #    12.0 vs 13.0 schema versions!); NULL -> per-paper .bibr
  mixed_papers <- paperlist(list(demopaper(), p1))
  corpus_out <- paper_write(mixed_papers, "corpus.bibr", td)
  expect_length(corpus_out, 1L)
  expect_equal(basename(corpus_out), "corpus.bibr")
  insp_mixed <- inspect_bibr_archive(corpus_out)
  expect_equal(insp_mixed$papers, 2L)
  expect_equal(insp_mixed$entries$schema_version, c("12.0", "13.0"))

  per_dir <- file.path(td, "per_paper")
  per_out <- paper_write(papers, save_path = per_dir, format = "bibr")
  expect_length(per_out, 2L)
  expect_true(all(grepl("\\.bibr$", per_out)))
  expect_true(all(vapply(per_out, is_bibr_archive, logical(1))))

  # 3b. Path traversal, Windows reserved names, collisions, and mismatched lengths rejected
  for (bad_nm in c("../escape", "/tmp/abs", "sub/nested", "CON", "trailing.", ".hidden")) {
    expect_error(paper_write(p1, bad_nm, td, format = "bibr"), "Invalid")
  }
  bad_p <- p1
  bad_p$paper_id <- "../escape"
  expect_error(paper_write(bad_p, save_path = td, format = "bibr"), "Invalid paper_id")
  expect_error(paper_write(papers, c("same", "same.json"), td, format = "bibr"), "Filename collision")
  expect_error(paper_write(papers, c("a", "b", "c"), td, format = "bibr"), "expects either 1 file_name")

  # 4. convert_bibr(..., output_format = "bibr") on selfhosted, legacy server, bibr async, and surf
  expect_equal(.bibr_output_filename("paper.xhtml", "bibr"), "paper.bibr")
  expect_equal(.bibr_output_filename("a..pdf", "bibr"), "a..bibr")
  expect_equal(.bibr_output_filename("a.pdf", "bibr"), "a.bibr")
  expect_error(
    convert_bibr(c("dir1/a.pdf", "dir2/a.docx"), save_path = td,
                 backend = "selfhosted", output_format = "bibr"),
    "Filename collision"
  )

  arch1_path <- file.path(td, "srv1.bibr")
  write_bibr_archive(doc1, arch1_path, compression_level = 3L)
  arch1_raw <- readBin(arch1_path, what = "raw", n = file.info(arch1_path)$size)
  doc1_json_raw <- .bibr_compact_json_bytes(doc1)
  pdf_path <- demofile("pdf")
  expected_accept <- "application/vnd.bibr.archive+zip, application/json;q=0.9"

  captured_reqs <- list()
  httr2::local_mocked_responses(function(req) {
    captured_reqs[[length(captured_reqs) + 1L]] <<- req
    if (grepl("/papers/extract", req$url, fixed = TRUE)) {
      if (grepl("format=bibr", req$url, fixed = TRUE)) {
        return(httr2::response_json(status_code = 400L, body = list(detail = "format must be 'json' or 'parquet'")))
      }
      if (grepl("legacy.example", req$url, fixed = TRUE)) {
        return(httr2::response(
          status_code = 200L,
          headers = list("Content-Type" = "application/json"),
          body = doc1_json_raw
        ))
      }
      return(httr2::response(
        status_code = 200L,
        headers = list("Content-Type" = "application/vnd.bibr.archive+zip"),
        body = arch1_raw
      ))
    }
    if (grepl("/papers/jobs$", req$url)) {
      return(httr2::response_json(status_code = 202L, body = list(job_id = "j-bibr-1", status = "queued")))
    }
    if (grepl("/papers/jobs/j-bibr-1$", req$url)) {
      return(httr2::response_json(status_code = 200L, body = list(job_id = "j-bibr-1", status = "succeeded")))
    }
    if (grepl("/papers/jobs/j-bibr-1/result", req$url, fixed = TRUE)) {
      return(httr2::response(
        status_code = 200L,
        headers = list("Content-Type" = "application/vnd.bibr.archive+zip"),
        body = arch1_raw
      ))
    }
    if (grepl("/convert$", req$url)) {
      return(httr2::response(
        status_code = 200L,
        headers = list("Content-Type" = "application/json"),
        body = doc1_json_raw
      ))
    }
    httr2::response(status_code = 404L)
  })

  # selfhosted via convert() forwarding output_format = "bibr" (negotiates Accept, no ?format=bibr)
  self_dir <- file.path(td, "conv_self")
  self_out <- convert(pdf_path, save_path = self_dir, method = "bibr",
                      backend = "selfhosted", api_url = "http://localhost:8000",
                      output_format = "bibr")
  expect_true(grepl("\\.bibr$", self_out))
  expect_identical(readBin(self_out, "raw", file.info(self_out)$size), arch1_raw)
  expect_false(grepl("format=bibr", captured_reqs[[1L]]$url, fixed = TRUE))
  expect_identical(captured_reqs[[1L]]$headers$Accept, expected_accept)

  # Preceding bibr serve release returns JSON -> packed losslessly to .bibr
  leg_dir <- file.path(td, "conv_legacy")
  leg_out <- convert_bibr(pdf_path, save_path = leg_dir, backend = "selfhosted",
                          api_url = "https://legacy.example", output_format = "bibr")
  expect_true(grepl("\\.bibr$", leg_out))
  expect_true(is_bibr_archive(leg_out))
  expect_equal(read(leg_out)$paper_id, "opt-1")

  # async bibr backend
  bibr_dir <- file.path(td, "conv_bibr")
  bibr_out <- convert_bibr(pdf_path, save_path = bibr_dir, backend = "bibr",
                           api_url = "http://localhost:8000", poll_interval = 0.01,
                           output_format = "bibr")
  expect_true(grepl("\\.bibr$", bibr_out))
  expect_identical(readBin(bibr_out, "raw", file.info(bibr_out)$size), arch1_raw)
  res_req <- captured_reqs[[length(captured_reqs)]]
  expect_false(grepl("format=bibr", res_req$url, fixed = TRUE))
  expect_identical(res_req$headers$Accept, expected_accept)

  # surf backend returns JSON and auto-packs losslessly into .bibr
  surf_dir <- file.path(td, "conv_surf")
  surf_out <- convert_bibr(pdf_path, save_path = surf_dir, backend = "surf",
                           api_url = "https://surf.example/api",
                           output_format = "bibr")
  expect_true(grepl("\\.bibr$", surf_out))
  expect_true(is_bibr_archive(surf_out))
  expect_equal(read(surf_out)$paper_id, "opt-1")

  # Malformed .bibr (mimetype-only) and unsupported schema 11.0 JSON are refused
  z_bad <- file.path(td, "mime_only.bibr")
  zst <- .bibr_zip_stream_open(z_bad)
  .bibr_zip_stream_add(zst, "mimetype", charToRaw(.bibr_archive_mimetype))
  .bibr_zip_stream_close(zst)
  bad_raw <- readBin(z_bad, "raw", file.info(z_bad)$size)
  expect_error(.bibr_save_result(bad_raw, pdf_path, file.path(td, "bad_out"), "bibr"))
  expect_error(
    .bibr_save_result(charToRaw('{"paper_id":"old","schema_version":"11.0"}'),
                      pdf_path, file.path(td, "bad_v11"), "bibr"),
    "12.x/13.x"
  )
})
