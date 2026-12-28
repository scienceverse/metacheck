# bibr .bibr v1 archival container & Codec v1 ----
#
# Standalone pure-R reader, inspector, and writer for the frozen bibr Codec v1
# and Container v1 (.bibr) archival format (single papers and corpora of 2+
# documents). Zero dependency on Python or the `bibr` package; uses base R
# ZIP_STORED I/O + Zstandard (via suggested `archive`, `arrow`, or `zstd` CLI)
# + `jsonlite` + `base64enc` + SHA-256 (`digest` or base R `tools::sha256sum`).

.bibr_archive_extension <- ".bibr"
.bibr_archive_mimetype <- "application/vnd.bibr.archive+zip"
.bibr_archive_format_version <- 1L
.bibr_archive_codec_version <- 1L
.bibr_archive_default_level <- 19L
.bibr_archive_default_block_papers <- 64L
.bibr_archive_default_block_max_raw <- 4 * 1024 * 1024

.bibr_archive_max_manifest <- 16 * 1024 * 1024
.bibr_archive_max_index <- 256 * 1024 * 1024
.bibr_archive_max_block <- 256 * 1024 * 1024
.bibr_archive_max_figure <- 128 * 1024 * 1024

.bibr_archive_core_extraction_keys <- c(
  "producer", "converter", "completed_at", "fields", "validation", "warnings"
)

.bibr_archive_content_hash_excluded <- c(
  "paper_id", "schema_version", "source", "extraction",
  "metadata_match", "affiliation_match", "funding_match", "bib_match"
)

.bibr_archive_root_tables <- c(
  "author", "affiliation", "funding", "section", "text", "bib", "bib_author",
  "xref", "url", "figure", "table", "footnote", "equation", "stat",
  "supplement", "subject", "contributor", "review", "review_text",
  "metadata_match", "affiliation_match", "funding_match", "bib_match"
)

.bibr_archive_ext_table_paths <- list(
  c("pages"),
  c("float_parts"),
  c("text_regions"),
  c("regions"),
  c("warnings"),
  c("validation", "issues"),
  c("diagnostics", "section_classification"),
  c("diagnostics", "xref_tier"),
  c("diagnostics", "consolidation"),
  c("diagnostics", "verification"),
  c("settings", "models")
)

.bibr_archive_media_ext <- c(
  `image/jpeg` = ".jpg",
  `image/png` = ".png",
  `image/webp` = ".webp",
  `image/gif` = ".gif",
  `image/tiff` = ".tif",
  `image/bmp` = ".bmp",
  `image/svg+xml` = ".svg",
  `image/wmf` = ".wmf",
  `image/emf` = ".emf"
)

.bibr_archive_reserved_keys <- c("$v", "$raw", "$b", "$m", "$t", "$et")


# ---- Low-level raw / hash / Zstd helpers ------------------------------------

.bibr_sha256_raw <- function(raw_bytes) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(digest::digest(raw_bytes, algo = "sha256", serialize = FALSE))
  }
  tmp <- tempfile(fileext = ".bin")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(raw_bytes, tmp)
  .sha256_file(tmp)
}

.bibr_crc32_le_raw <- function(raw_bytes) {
  if (requireNamespace("digest", quietly = TRUE)) {
    hex <- digest::digest(raw_bytes, algo = "crc32", serialize = FALSE)
    b <- vapply(c(7L, 5L, 3L, 1L), \(pos) strtoi(substr(hex, pos, pos + 1L), 16L), integer(1))
    return(as.raw(b))
  }
  # Pure-R IEEE 802.3 CRC-32 using 16-bit halves (never overflows 32-bit signed int)
  lo <- 65535L
  hi <- 65535L
  ints <- as.integer(raw_bytes)
  for (byte in ints) {
    lo <- bitwXor(lo, byte)
    for (k in seq_len(8L)) {
      lsb <- bitwAnd(lo, 1L)
      carry <- bitwAnd(hi, 1L)
      lo <- bitwOr(bitwShiftR(lo, 1L), bitwShiftL(carry, 15L))
      hi <- bitwShiftR(hi, 1L)
      if (lsb != 0L) {
        lo <- bitwXor(lo, 33568L) # 0x8320
        hi <- bitwXor(hi, 60840L) # 0xEDB8
      }
    }
  }
  lo <- bitwXor(lo, 65535L)
  hi <- bitwXor(hi, 65535L)
  as.raw(c(
    bitwAnd(lo, 255L),
    bitwAnd(bitwShiftR(lo, 8L), 255L),
    bitwAnd(hi, 255L),
    bitwAnd(bitwShiftR(hi, 8L), 255L)
  ))
}

.bibr_u16_le <- function(n) {
  n <- as.numeric(n)
  as.raw(c(n %% 256, floor(n / 256) %% 256))
}

.bibr_u32_le <- function(n) {
  n <- as.numeric(n)
  as.raw(c(
    n %% 256,
    floor(n / 256) %% 256,
    floor(n / 65536) %% 256,
    floor(n / 16777216) %% 256
  ))
}

.bibr_read_u16_le <- function(buf, pos) {
  as.integer(buf[[pos]]) + 256L * as.integer(buf[[pos + 1L]])
}

.bibr_read_u32_le <- function(buf, pos) {
  as.numeric(buf[[pos]]) +
    256 * as.numeric(buf[[pos + 1L]]) +
    65536 * as.numeric(buf[[pos + 2L]]) +
    16777216 * as.numeric(buf[[pos + 3L]])
}

.bibr_read_u64_le <- function(buf, pos) {
  .bibr_read_u32_le(buf, pos) + 4294967296 * .bibr_read_u32_le(buf, pos + 4L)
}

.bibr_decompress_zst_raw <- function(zst_bytes,
                                     max_bytes = .bibr_archive_max_block,
                                     expected_raw_bytes = NULL,
                                     expected_raw_sha256 = NULL,
                                     label = "frame") {
  limit <- if (is.null(expected_raw_bytes)) {
    as.numeric(max_bytes)
  } else {
    min(as.numeric(max_bytes), as.numeric(expected_raw_bytes))
  }
  raw_out <- NULL

  if (requireNamespace("archive", quietly = TRUE)) {
    tmp <- tempfile(fileext = ".zst")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(zst_bytes, tmp)
    con <- archive::file_read(tmp, filter = "zstd")
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    chunks <- list()
    total <- 0
    repeat {
      ch <- readBin(con, what = "raw", n = 1048576L)
      if (!length(ch)) break
      total <- total + length(ch)
      if (total > limit) {
        stop("Archive ", label, " exceeded decompressed size limit (", limit, " bytes)",
             call. = FALSE)
      }
      chunks[[length(chunks) + 1L]] <- ch
    }
    raw_out <- if (length(chunks)) do.call(c, chunks) else raw(0)
  } else if (requireNamespace("arrow", quietly = TRUE)) {
    tmp <- tempfile(fileext = ".zst")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(zst_bytes, tmp)
    stream <- arrow::CompressedInputStream$create(tmp, codec = "zstd")
    on.exit(try(stream$close(), silent = TRUE), add = TRUE)
    chunks <- list()
    total <- 0
    repeat {
      buf <- stream$Read(1048576L)
      ch <- as.raw(buf)
      if (!length(ch)) break
      total <- total + length(ch)
      if (total > limit) {
        stop("Archive ", label, " exceeded decompressed size limit (", limit, " bytes)",
             call. = FALSE)
      }
      chunks[[length(chunks) + 1L]] <- ch
    }
    raw_out <- if (length(chunks)) do.call(c, chunks) else raw(0)
  } else {
    zstd_bin <- Sys.which("zstd")
    if (!nzchar(zstd_bin)) {
      stop("Reading .bibr archives requires the `archive` or `arrow` R package, ",
           "or a `zstd` command-line binary.", call. = FALSE)
    }
    tmp_in <- tempfile(fileext = ".zst")
    tmp_out <- tempfile(fileext = ".raw")
    on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)
    writeBin(zst_bytes, tmp_in)
    rc <- system2(zstd_bin, c("-d", "-q", "-f", shQuote(tmp_in), "-o", shQuote(tmp_out)),
                  stdout = FALSE, stderr = FALSE)
    if (!identical(rc, 0L) || !file.exists(tmp_out)) {
      stop("Failed to decompress archive ", label, " with zstd", call. = FALSE)
    }
    sz <- file.info(tmp_out)$size
    if (is.na(sz) || sz > limit) {
      stop("Archive ", label, " exceeded decompressed size limit (", limit, " bytes)",
           call. = FALSE)
    }
    raw_out <- if (sz == 0) raw(0) else readBin(tmp_out, what = "raw", n = as.integer(sz))
  }

  if (!is.null(expected_raw_bytes) && length(raw_out) != as.numeric(expected_raw_bytes)) {
    stop("Archive ", label, " size mismatch: expected ", expected_raw_bytes,
         " B, got ", length(raw_out), " B", call. = FALSE)
  }
  if (!is.null(expected_raw_sha256) && nzchar(expected_raw_sha256)) {
    actual <- .bibr_sha256_raw(raw_out)
    if (!is.na(actual) && !identical(actual, expected_raw_sha256)) {
      stop("Archive ", label, " SHA-256 mismatch: expected ", expected_raw_sha256,
           ", got ", actual, call. = FALSE)
    }
  }
  raw_out
}

.bibr_compress_zst_raw <- function(raw_bytes, level = .bibr_archive_default_level) {
  level <- as.integer(level)
  if (is.na(level) || level < 1L || level > 22L) {
    stop("compression_level must be an integer between 1 and 22", call. = FALSE)
  }
  if (requireNamespace("archive", quietly = TRUE)) {
    tmp <- tempfile(fileext = ".zst")
    on.exit(unlink(tmp), add = TRUE)
    con <- archive::file_write(
      tmp,
      filter = "zstd",
      options = paste0("zstd:compression-level=", level)
    )
    ok <- tryCatch({
      writeBin(raw_bytes, con)
      close(con)
      TRUE
    }, error = \(e) {
      try(close(con), silent = TRUE)
      FALSE
    })
    if (isTRUE(ok) && file.exists(tmp)) {
      sz <- file.info(tmp)$size
      return(readBin(tmp, what = "raw", n = as.integer(sz)))
    }
  }
  if (requireNamespace("arrow", quietly = TRUE)) {
    tmp <- tempfile(fileext = ".zst")
    on.exit(unlink(tmp), add = TRUE)
    codec <- arrow::Codec$create("zstd", compression_level = level)
    stream <- arrow::CompressedOutputStream$create(tmp, codec = codec)
    on.exit(try(stream$close(), silent = TRUE), add = TRUE)
    stream$write(raw_bytes)
    stream$close()
    sz <- file.info(tmp)$size
    return(readBin(tmp, what = "raw", n = as.integer(sz)))
  }
  zstd_bin <- Sys.which("zstd")
  if (nzchar(zstd_bin)) {
    tmp_in <- tempfile(fileext = ".raw")
    tmp_out <- tempfile(fileext = ".zst")
    on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)
    writeBin(raw_bytes, tmp_in)
    args <- c("-q", "-f")
    if (level >= 20L) args <- c(args, "--ultra")
    args <- c(args, paste0("-", level), shQuote(tmp_in), "-o", shQuote(tmp_out))
    rc <- system2(zstd_bin, args, stdout = FALSE, stderr = FALSE)
    if (identical(rc, 0L) && file.exists(tmp_out)) {
      sz <- file.info(tmp_out)$size
      return(readBin(tmp_out, what = "raw", n = as.integer(sz)))
    }
  }
  stop("Writing .bibr archives requires the `archive` or `arrow` R package, ",
       "or a `zstd` command-line binary.", call. = FALSE)
}


# ---- Pure-R ZIP_STORED reader & deterministic writer ------------------------

.bibr_validate_member_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || !nzchar(name) ||
      startsWith(name, "/") || grepl("\\\\", name) ||
      any(strsplit(name, "/", fixed = TRUE)[[1L]] == "..") ||
      !grepl("^[a-zA-Z0-9._/-]+$", name)) {
    stop("Unsafe archive member name: ", name, call. = FALSE)
  }
}

.bibr_zip_index <- function(path) {
  fsize <- file.info(path)$size
  if (is.na(fsize) || fsize < 22) {
    stop(basename(path), " is not a valid .bibr archive (too small)", call. = FALSE)
  }
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)

  # Find End of Central Directory (PK\x05\x06) in trailing up to 65557 bytes
  tail_len <- as.integer(min(fsize, 65557))
  seek(con, where = fsize - tail_len, origin = "start")
  tail_buf <- readBin(con, what = "raw", n = tail_len)

  eocd_pos <- NA_integer_
  for (i in seq.int(length(tail_buf) - 21L, 1L, by = -1L)) {
    if (tail_buf[[i]] == as.raw(0x50) &&
        tail_buf[[i + 1L]] == as.raw(0x4b) &&
        tail_buf[[i + 2L]] == as.raw(0x05) &&
        tail_buf[[i + 3L]] == as.raw(0x06)) {
      comment_len <- .bibr_read_u16_le(tail_buf, i + 20L)
      if (i + 21L + comment_len == length(tail_buf)) {
        eocd_pos <- i
        break
      }
    }
  }
  if (is.na(eocd_pos)) {
    stop(basename(path), " is not a valid .bibr archive (missing ZIP EOCD)", call. = FALSE)
  }

  cd_entries <- .bibr_read_u16_le(tail_buf, eocd_pos + 10L)
  cd_size <- .bibr_read_u32_le(tail_buf, eocd_pos + 12L)
  cd_offset <- .bibr_read_u32_le(tail_buf, eocd_pos + 16L)

  # Handle ZIP64 EOCD locator (PK\x06\x07) immediately preceding EOCD when needed
  if (cd_entries == 65535L || cd_size == 4294967295 || cd_offset == 4294967295) {
    if (eocd_pos >= 21L &&
        tail_buf[[eocd_pos - 20L]] == as.raw(0x50) &&
        tail_buf[[eocd_pos - 19L]] == as.raw(0x4b) &&
        tail_buf[[eocd_pos - 18L]] == as.raw(0x06) &&
        tail_buf[[eocd_pos - 17L]] == as.raw(0x07)) {
      z64_off <- .bibr_read_u64_le(tail_buf, eocd_pos - 12L)
      seek(con, where = z64_off, origin = "start")
      z64 <- readBin(con, what = "raw", n = 56L)
      if (length(z64) == 56L &&
          identical(z64[1:4], as.raw(c(0x50, 0x4b, 0x06, 0x06)))) {
        cd_entries <- .bibr_read_u64_le(z64, 33L)
        cd_size <- .bibr_read_u64_le(z64, 41L)
        cd_offset <- .bibr_read_u64_le(z64, 49L)
      }
    }
  }

  if (cd_offset + cd_size > fsize || cd_size > .bibr_archive_max_index) {
    stop(basename(path), " has invalid ZIP central directory bounds", call. = FALSE)
  }
  seek(con, where = cd_offset, origin = "start")
  cd_buf <- readBin(con, what = "raw", n = as.integer(cd_size))

  entries <- list()
  pos <- 1L
  cd_len <- length(cd_buf)
  while (pos + 45L <= cd_len) {
    if (!identical(cd_buf[pos:(pos + 3L)], as.raw(c(0x50, 0x4b, 0x01, 0x02)))) {
      stop(basename(path), " has corrupt ZIP central directory entry", call. = FALSE)
    }
    method <- .bibr_read_u16_le(cd_buf, pos + 10L)
    comp_size <- .bibr_read_u32_le(cd_buf, pos + 20L)
    uncomp_size <- .bibr_read_u32_le(cd_buf, pos + 24L)
    name_len <- .bibr_read_u16_le(cd_buf, pos + 28L)
    extra_len <- .bibr_read_u16_le(cd_buf, pos + 30L)
    comment_len <- .bibr_read_u16_le(cd_buf, pos + 32L)
    lho <- .bibr_read_u32_le(cd_buf, pos + 42L)

    name_start <- pos + 46L
    name_end <- name_start + name_len - 1L
    name <- if (name_len > 0L) rawToChar(cd_buf[name_start:name_end]) else ""
    Encoding(name) <- "UTF-8"

    # Parse ZIP64 extra field (tag 0x0001) if any 32-bit field is saturated
    if (extra_len >= 4L &&
        (uncomp_size == 4294967295 || comp_size == 4294967295 || lho == 4294967295)) {
      epos <- name_end + 1L
      eend <- epos + extra_len - 1L
      while (epos + 3L <= eend) {
        tag <- .bibr_read_u16_le(cd_buf, epos)
        elen <- .bibr_read_u16_le(cd_buf, epos + 2L)
        if (tag == 1L) {
          dpos <- epos + 4L
          if (uncomp_size == 4294967295 && dpos + 7L <= epos + 3L + elen) {
            uncomp_size <- .bibr_read_u64_le(cd_buf, dpos)
            dpos <- dpos + 8L
          }
          if (comp_size == 4294967295 && dpos + 7L <= epos + 3L + elen) {
            comp_size <- .bibr_read_u64_le(cd_buf, dpos)
            dpos <- dpos + 8L
          }
          if (lho == 4294967295 && dpos + 7L <= epos + 3L + elen) {
            lho <- .bibr_read_u64_le(cd_buf, dpos)
          }
          break
        }
        epos <- epos + 4L + elen
      }
    }

    entries[[length(entries) + 1L]] <- list(
      name = name,
      method = method,
      comp_size = comp_size,
      uncomp_size = uncomp_size,
      lho = lho
    )
    pos <- name_end + 1L + extra_len + comment_len
  }
  entries
}

.bibr_zip_read_stored <- function(con, idx_map, name, max_bytes) {
  .bibr_validate_member_name(name)
  entry <- idx_map[[name]]
  if (is.null(entry)) {
    stop("Archive is missing required member '", name, "'", call. = FALSE)
  }
  if (!identical(entry$method, 0L)) {
    stop("Archive member '", name, "' uses unsupported ZIP compression method ",
         entry$method, call. = FALSE)
  }
  if (entry$comp_size != entry$uncomp_size || entry$uncomp_size > max_bytes) {
    stop("Archive member '", name, "' exceeds size cap (", max_bytes, " bytes)", call. = FALSE)
  }
  seek(con, where = entry$lho, origin = "start")
  lh <- readBin(con, what = "raw", n = 30L)
  if (length(lh) != 30L || !identical(lh[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    stop("Corrupt ZIP local file header for '", name, "'", call. = FALSE)
  }
  ln_len <- .bibr_read_u16_le(lh, 27L)
  le_len <- .bibr_read_u16_le(lh, 29L)
  data_off <- entry$lho + 30 + ln_len + le_len
  if (entry$uncomp_size == 0) return(raw(0))
  seek(con, where = data_off, origin = "start")
  data <- readBin(con, what = "raw", n = as.integer(entry$uncomp_size))
  if (length(data) != entry$uncomp_size) {
    stop("Truncated archive member '", name, "'", call. = FALSE)
  }
  data
}

.bibr_write_zip_stored <- function(members, out_path) {
  # Deterministic ZIP_STORED writer matching bibr's fixed 2026-01-01 00:00:00 timestamp
  # DOS time 00:00:00 = 0x0000; DOS date 2026-01-01 = ((2026-1980)<<9)|(1<<5)|1 = 0x5c21
  dos_time <- as.raw(c(0x00, 0x00))
  dos_date <- as.raw(c(0x21, 0x5c))
  unix_attr <- .bibr_u32_le(420 * 65536) # 0o644 << 16

  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
  tmp_path <- file.path(
    dirname(out_path),
    sprintf(".bibr-%s.tmp", paste(sample(c(0:9, letters[1:6]), 12L, replace = TRUE), collapse = ""))
  )
  on.exit(if (file.exists(tmp_path)) unlink(tmp_path), add = TRUE)

  con <- file(tmp_path, "wb")
  ok <- FALSE
  on.exit(try(close(con), silent = TRUE), add = TRUE)

  cd_records <- vector("list", length(members))
  offset <- 0
  for (i in seq_along(members)) {
    name <- enc2utf8(names(members)[[i]])
    name_raw <- charToRaw(name)
    data <- members[[i]]
    sz <- length(data)
    if (sz >= 4294967295 || offset >= 4294967295) {
      stop("Pure-R ZIP_STORED writer supports archives up to 4 GiB; use shard_size for larger corpora",
           call. = FALSE)
    }
    crc <- .bibr_crc32_le_raw(data)
    sz_le <- .bibr_u32_le(sz)
    nlen_le <- .bibr_u16_le(length(name_raw))

    # Local file header (30 bytes + name + raw data)
    lh <- c(
      as.raw(c(0x50, 0x4b, 0x03, 0x04)), # signature
      as.raw(c(0x14, 0x00)),             # version needed: 2.0
      as.raw(c(0x00, 0x08)),             # general purpose bit flag: UTF-8
      as.raw(c(0x00, 0x00)),             # method: ZIP_STORED
      dos_time, dos_date,
      crc, sz_le, sz_le,
      nlen_le, as.raw(c(0x00, 0x00)),    # extra length = 0
      name_raw
    )
    writeBin(lh, con)
    if (sz > 0L) writeBin(data, con)

    cd_records[[i]] <- c(
      as.raw(c(0x50, 0x4b, 0x01, 0x02)), # central dir signature
      as.raw(c(0x14, 0x03)),             # version made by: Unix, 2.0
      as.raw(c(0x14, 0x00)),             # version needed: 2.0
      as.raw(c(0x00, 0x08)),             # flags: UTF-8
      as.raw(c(0x00, 0x00)),             # method: ZIP_STORED
      dos_time, dos_date,
      crc, sz_le, sz_le,
      nlen_le,
      as.raw(c(0x00, 0x00)),             # extra len
      as.raw(c(0x00, 0x00)),             # comment len
      as.raw(c(0x00, 0x00)),             # disk number start
      as.raw(c(0x00, 0x00)),             # internal attrs
      unix_attr,                         # external attrs (0o644 << 16)
      .bibr_u32_le(offset),              # relative offset of local header
      name_raw
    )
    offset <- offset + length(lh) + sz
  }

  cd_offset <- offset
  cd_raw <- if (length(cd_records)) do.call(c, cd_records) else raw(0)
  writeBin(cd_raw, con)

  eocd <- c(
    as.raw(c(0x50, 0x4b, 0x05, 0x06)), # EOCD signature
    as.raw(c(0x00, 0x00)),             # disk number
    as.raw(c(0x00, 0x00)),             # start disk
    .bibr_u16_le(length(members)),
    .bibr_u16_le(length(members)),
    .bibr_u32_le(length(cd_raw)),
    .bibr_u32_le(cd_offset),
    as.raw(c(0x00, 0x00))              # comment length
  )
  writeBin(eocd, con)
  close(con)

  if (!file.rename(tmp_path, out_path)) {
    ok_cp <- file.copy(tmp_path, out_path, overwrite = TRUE)
    unlink(tmp_path)
    if (!isTRUE(ok_cp)) stop("Failed to write archive to ", out_path, call. = FALSE)
  }
  invisible(out_path)
}


# ---- Canonical JSON & dual digests (matching bibr Python byte-for-byte) -----

.bibr_format_double_canonical <- function(v) {
  if (!is.finite(v)) stop("Canonical JSON does not allow NaN or Inf", call. = FALSE)
  if (v == 0) return(if (1 / v < 0) "-0.0" else "0.0")
  if (abs(v) >= 1e15 && abs(v) < 1e16 && v == trunc(v)) {
    return(sprintf("%.1f", v))
  }
  s <- sprintf("%.15g", v)
  if (as.numeric(s) != v) s <- sprintf("%.16g", v)
  if (as.numeric(s) != v) s <- sprintf("%.17g", v)
  if (!grepl("[.eE]", s)) s <- paste0(s, ".0")
  s
}

.bibr_json_escape_str <- function(s) {
  s <- enc2utf8(s)
  if (!grepl('["\\\\\x01-\x1f]', s, perl = TRUE)) {
    return(paste0('"', s, '"'))
  }
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub('"', '\\"', s, fixed = TRUE)
  s <- gsub("\b", "\\b", s, fixed = TRUE)
  s <- gsub("\f", "\\f", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  m <- gregexpr("[\x01-\x1f]", s, perl = TRUE)
  if (!(length(m[[1L]]) == 1L && m[[1L]][[1L]] == -1L)) {
    hits <- regmatches(s, m)[[1L]]
    repl <- vapply(hits, \(ch) sprintf("\\u%04x", as.integer(charToRaw(ch)[[1L]])), character(1))
    regmatches(s, m) <- list(repl)
  }
  paste0('"', s, '"')
}

.bibr_canonical_json_str <- function(x) {
  if (is.null(x)) return("null")
  if (is.list(x)) {
    nms <- names(x)
    if (!is.null(nms)) {
      if (!length(x)) return("{}")
      ord <- order(enc2utf8(nms), method = "radix")
      parts <- vapply(ord, \(i) {
        paste0(.bibr_json_escape_str(nms[[i]]), ":", .bibr_canonical_json_str(x[[i]]))
      }, character(1))
      return(paste0("{", paste(parts, collapse = ","), "}"))
    }
    if (!length(x)) return("[]")
    parts <- vapply(x, .bibr_canonical_json_str, character(1))
    return(paste0("[", paste(parts, collapse = ","), "]"))
  }
  if (inherits(x, "AsIs") || length(x) != 1L) {
    if (!length(x)) return("[]")
    parts <- vapply(as.list(unclass(x)), .bibr_canonical_json_str, character(1))
    return(paste0("[", paste(parts, collapse = ","), "]"))
  }
  if (is.na(x)) return("null")
  if (is.logical(x)) return(if (isTRUE(x)) "true" else "false")
  if (is.integer(x)) return(as.character(x))
  if (is.double(x)) return(.bibr_format_double_canonical(x))
  if (is.character(x)) return(.bibr_json_escape_str(x))
  stop("Unsupported value in canonical JSON: ", typeof(x), call. = FALSE)
}

.bibr_compact_json_str <- function(x) {
  if (is.null(x)) return("null")
  if (is.list(x)) {
    nms <- names(x)
    if (!is.null(nms)) {
      if (!length(x)) return("{}")
      parts <- vapply(seq_along(x), \(i) {
        paste0(.bibr_json_escape_str(nms[[i]]), ":", .bibr_compact_json_str(x[[i]]))
      }, character(1))
      return(paste0("{", paste(parts, collapse = ","), "}"))
    }
    if (!length(x)) return("[]")
    parts <- vapply(x, .bibr_compact_json_str, character(1))
    return(paste0("[", paste(parts, collapse = ","), "]"))
  }
  if (inherits(x, "AsIs") || length(x) != 1L) {
    if (!length(x)) return("[]")
    parts <- vapply(as.list(unclass(x)), .bibr_compact_json_str, character(1))
    return(paste0("[", paste(parts, collapse = ","), "]"))
  }
  if (is.na(x)) return("null")
  if (is.logical(x)) return(if (isTRUE(x)) "true" else "false")
  if (is.integer(x)) return(as.character(x))
  if (is.double(x)) return(.bibr_format_double_canonical(x))
  if (is.character(x)) return(.bibr_json_escape_str(x))
  stop("Unsupported value in compact JSON: ", typeof(x), call. = FALSE)
}

.bibr_canonical_json_bytes <- function(x) {
  charToRaw(enc2utf8(.bibr_canonical_json_str(x)))
}

.bibr_compact_json_bytes <- function(x) {
  charToRaw(enc2utf8(.bibr_compact_json_str(x)))
}

.bibr_compute_export_sha256 <- function(payload) {
  .bibr_sha256_raw(.bibr_canonical_json_bytes(payload))
}

.bibr_normalize_content_hash <- function(val) {
  if (is.list(val)) {
    nms <- names(val)
    if (!is.null(nms)) {
      out <- stats::setNames(list(), character(0))
      for (k in nms) {
        v <- val[[k]]
        if (is.null(v)) next
        if (is.list(v) && is.null(names(v)) && !length(v)) next
        out[[k]] <- .bibr_normalize_content_hash(v)
      }
      return(out)
    }
    return(lapply(val, .bibr_normalize_content_hash))
  }
  val
}

.bibr_compute_content_sha256 <- function(payload) {
  semantic <- stats::setNames(list(), character(0))
  for (k in names(payload)) {
    if (k %in% .bibr_archive_content_hash_excluded) next
    v <- payload[[k]]
    if (identical(k, "figure") && is.list(v) && is.null(names(v))) {
      v <- lapply(v, \(fig) {
        if (is.list(fig) && !is.null(names(fig))) {
          fig[setdiff(names(fig), "image")]
        } else {
          fig
        }
      })
    }
    if (is.null(v)) {
      semantic[k] <- list(NULL)
    } else {
      semantic[[k]] <- v
    }
  }
  norm <- .bibr_normalize_content_hash(semantic)
  domain <- c(charToRaw("bibr-content-13-v1"), as.raw(0x00))
  .bibr_sha256_raw(c(domain, .bibr_canonical_json_bytes(norm)))
}


# ---- Codec v1 (exact frozen parity with bibr/export/archive_codec.py) -------

.bibr_strip_inline_markup <- function(formatted) {
  s <- gsub("</?(?:i|b|sub|sup)>", "", formatted, perl = TRUE)
  m <- gregexpr("&(?:lt|gt|amp);", s, perl = TRUE)
  if (length(m[[1L]]) == 1L && m[[1L]][[1L]] == -1L) return(s)
  matches <- regmatches(s, m)[[1L]]
  repl <- c(`&lt;` = "<", `&gt;` = ">", `&amp;` = "&")[matches]
  regmatches(s, m) <- list(unname(repl))
  s
}

.bibr_escape_html_cell <- function(text) {
  s <- gsub("&", "&amp;", text, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  gsub(">", "&gt;", s, fixed = TRUE)
}

.bibr_render_canonical_table_html <- function(contents, variant) {
  if (!length(contents)) return("<table></table>")
  variant <- as.integer(variant)
  row_html <- function(cells, tag) {
    paste0(
      "<tr>",
      paste0("<", tag, ">", vapply(cells, .bibr_escape_html_cell, character(1)), "</", tag, ">",
             collapse = ""),
      "</tr>"
    )
  }
  if (identical(variant, 0L)) {
    head <- row_html(contents[[1L]], "th")
    body <- if (length(contents) > 1L) {
      paste(vapply(contents[-1L], \(r) row_html(r, "td"), character(1)), collapse = "")
    } else {
      ""
    }
    return(paste0("<table><thead>", head, "</thead><tbody>", body, "</tbody></table>"))
  }
  if (identical(variant, 1L)) {
    head <- row_html(contents[[1L]], "th")
    body <- if (length(contents) > 1L) {
      paste(vapply(contents[-1L], \(r) row_html(r, "td"), character(1)), collapse = "")
    } else {
      ""
    }
    return(paste0("<table>", head, body, "</table>"))
  }
  if (identical(variant, 2L)) {
    body <- paste(vapply(contents, \(r) row_html(r, "td"), character(1)), collapse = "")
    return(paste0("<table>", body, "</table>"))
  }
  stop("Unsupported canonical table HTML variant: ", variant, call. = FALSE)
}

.bibr_match_canonical_table_html <- function(html_str, contents) {
  if (!is.character(html_str) || length(html_str) != 1L || is.na(html_str)) return(NULL)
  if (!is.list(contents) || !is.null(names(contents)) || !length(contents)) return(NULL)
  ok <- all(vapply(contents, \(r) {
    is.list(r) && is.null(names(r)) &&
      all(vapply(r, \(c) is.character(c) && length(c) == 1L && !is.na(c), logical(1)))
  }, logical(1)))
  if (!ok) return(NULL)
  for (v in 0:2) {
    if (identical(.bibr_render_canonical_table_html(contents, v), html_str)) return(as.integer(v))
  }
  NULL
}

.bibr_exact_eq <- function(a, b) {
  if (!identical(typeof(a), typeof(b))) return(FALSE)
  if (is.null(a)) return(TRUE)
  if (is.double(a)) {
    if (length(a) != 1L || length(b) != 1L || is.na(a) || is.na(b)) return(FALSE)
    if (a == 0 && b == 0) return(identical(1 / a < 0, 1 / b < 0))
    return(identical(a, b))
  }
  if (is.list(a)) {
    if (length(a) != length(b)) return(FALSE)
    na <- names(a)
    nb <- names(b)
    if (is.null(na) != is.null(nb)) return(FALSE)
    if (!is.null(na)) {
      if (!setequal(na, nb)) return(FALSE)
      return(all(vapply(na, \(k) .bibr_exact_eq(a[[k]], b[[k]]), logical(1))))
    }
    if (!length(a)) return(TRUE)
    return(all(vapply(seq_along(a), \(i) .bibr_exact_eq(a[[i]], b[[i]]), logical(1))))
  }
  identical(a, b)
}

.bibr_scalar_key <- function(v) {
  if (is.null(v)) return("N:")
  if (is.logical(v) && length(v) == 1L && !is.na(v)) return(if (v) "B:1" else "B:0")
  if (is.integer(v) && length(v) == 1L && !is.na(v)) return(paste0("I:", v))
  if (is.character(v) && length(v) == 1L && !is.na(v)) return(paste0("S:", v))
  if (is.double(v) && length(v) == 1L && is.finite(v)) {
    return(paste0("D:", .bibr_format_double_canonical(v)))
  }
  NULL
}

.bibr_encode_value_list <- function(vals) {
  n <- length(vals)
  if (n == 0L) return(list("v", list()))
  first <- vals[[1L]]
  if (n == 1L || all(vapply(vals[-1L], \(v) .bibr_exact_eq(v, first), logical(1)))) {
    return(list("c", first))
  }
  if (n >= 2L && is.integer(first) && length(first) == 1L && !is.na(first)) {
    is_seq <- all(vapply(seq_len(n), \(i) {
      v <- vals[[i]]
      is.integer(v) && length(v) == 1L && !is.na(v) && identical(v, first + i - 1L)
    }, logical(1)))
    if (is_seq) return(list("seq", first))
  }
  if (n >= 4L) {
    keys <- lapply(vals, .bibr_scalar_key)
    if (!any(vapply(keys, is.null, logical(1)))) {
      kvec <- unlist(keys, use.names = FALSE)
      tab <- table(kvec)
      top_idx <- which.max(tab)
      mode_key <- names(tab)[[top_idx]]
      mode_count <- as.integer(tab[[top_idx]])
      if (mode_count >= n * 0.75) {
        first_mode <- which(kvec == mode_key)[[1L]]
        default_val <- vals[[first_mode]]
        diff_pos <- which(kvec != mode_key)
        indices <- as.list(as.integer(diff_pos - 1L))
        overrides <- vals[diff_pos]
        sparse <- list("sp", default_val, indices, overrides)
        if (length(.bibr_compact_json_bytes(sparse)) <
            length(.bibr_compact_json_bytes(list("v", vals)))) {
          return(sparse)
        }
      }
    }
  }
  list("v", vals)
}

.bibr_decode_value_list <- function(spec, n) {
  tag <- spec[[1L]]
  if (identical(tag, "v")) {
    vals <- spec[[2L]]
    if (length(vals) != n) {
      stop("Column length mismatch: expected ", n, ", got ", length(vals), call. = FALSE)
    }
    return(as.list(vals))
  }
  if (identical(tag, "c")) {
    val <- spec[[2L]]
    if (is.null(val)) return(vector("list", n))
    return(rep(list(val), n))
  }
  if (identical(tag, "seq")) {
    start <- spec[[2L]]
    if (!is.integer(start) && !(is.numeric(start) && length(start) == 1L && start == trunc(start))) {
      stop("Invalid seq start", call. = FALSE)
    }
    start_i <- as.integer(start)
    if (n == 0L) return(list())
    return(as.list(seq.int(start_i, start_i + n - 1L)))
  }
  if (identical(tag, "sp")) {
    default_val <- spec[[2L]]
    indices <- unlist(spec[[3L]], use.names = FALSE)
    overrides <- spec[[4L]]
    if (length(indices) != length(overrides)) {
      stop("Sparse column index/value length mismatch", call. = FALSE)
    }
    out <- if (is.null(default_val)) vector("list", n) else rep(list(default_val), n)
    for (k in seq_along(indices)) {
      pos <- as.integer(indices[[k]]) + 1L
      ov <- overrides[[k]]
      if (is.null(ov)) out[pos] <- list(NULL) else out[[pos]] <- ov
    }
    return(out)
  }
  stop("Unknown column encoding tag: ", tag, call. = FALSE)
}

.bibr_encode_column <- function(rows, key) {
  has_key <- vapply(rows, \(r) key %in% names(r), logical(1))
  if (all(has_key)) {
    return(.bibr_encode_value_list(lapply(rows, \(r) r[[key]])))
  }
  p_idx <- which(has_key)
  p_vals <- lapply(rows[p_idx], \(r) r[[key]])
  list("opt", as.list(as.integer(p_idx - 1L)), .bibr_encode_value_list(p_vals))
}

.bibr_try_derive_column <- function(rows, table_name, col_name, text_by_id) {
  n <- length(rows)
  if (!all(vapply(rows, \(r) col_name %in% names(r), logical(1)))) return(NULL)

  if (identical(table_name, "text") && identical(col_name, "text") &&
      all(vapply(rows, \(r) "formatted" %in% names(r), logical(1)))) {
    matched <- integer(0)
    remaining <- list()
    for (i in seq_len(n)) {
      fmt <- rows[[i]][["formatted"]]
      txt <- rows[[i]][["text"]]
      if (is.character(fmt) && length(fmt) == 1L && !is.na(fmt) &&
          is.character(txt) && length(txt) == 1L && !is.na(txt) &&
          identical(.bibr_strip_inline_markup(fmt), txt)) {
        matched <- c(matched, i - 1L)
      } else {
        remaining[[length(remaining) + 1L]] <- txt
      }
    }
    if (length(matched)) {
      idx_enc <- if (length(matched) == n) TRUE else as.list(matched)
      return(list("dfmt", "formatted", idx_enc, remaining))
    }
    return(NULL)
  }

  if (table_name %in% c("figure", "table", "supplement") && identical(col_name, "caption") &&
      all(vapply(rows, \(r) "text_id" %in% names(r), logical(1)))) {
    matched <- integer(0)
    remaining <- list()
    for (i in seq_len(n)) {
      tid <- rows[[i]][["text_id"]]
      cap <- rows[[i]][["caption"]]
      key <- if (is.integer(tid) && length(tid) == 1L && !is.na(tid)) as.character(tid) else NULL
      if (!is.null(key) && exists(key, envir = text_by_id, inherits = FALSE) &&
          is.character(cap) && length(cap) == 1L && !is.na(cap) &&
          identical(get(key, envir = text_by_id, inherits = FALSE), cap)) {
        matched <- c(matched, i - 1L)
      } else {
        remaining[[length(remaining) + 1L]] <- cap
      }
    }
    if (length(matched)) {
      idx_enc <- if (length(matched) == n) TRUE else as.list(matched)
      return(list("dref", "text_id", idx_enc, remaining))
    }
    return(NULL)
  }

  is_slice_col <- (identical(table_name, "xref") && identical(col_name, "contents")) ||
    (identical(table_name, "stat") && identical(col_name, "verbatim")) ||
    (identical(table_name, "url") && identical(col_name, "link_text"))
  if (is_slice_col &&
      all(vapply(rows, \(r) all(c("text_id", "start", "end") %in% names(r)), logical(1)))) {
    matched <- integer(0)
    remaining <- list()
    for (i in seq_len(n)) {
      tid <- rows[[i]][["text_id"]]
      st <- rows[[i]][["start"]]
      en <- rows[[i]][["end"]]
      val <- rows[[i]][[col_name]]
      key <- if (is.integer(tid) && length(tid) == 1L && !is.na(tid)) as.character(tid) else NULL
      if (!is.null(key) && exists(key, envir = text_by_id, inherits = FALSE) &&
          is.integer(st) && length(st) == 1L && !is.na(st) &&
          is.integer(en) && length(en) == 1L && !is.na(en) &&
          is.character(val) && length(val) == 1L && !is.na(val)) {
        full_txt <- get(key, envir = text_by_id, inherits = FALSE)
        if (st >= 0L && st <= en && en <= nchar(full_txt, type = "chars") &&
            identical(substr(full_txt, st + 1L, en), val)) {
          matched <- c(matched, i - 1L)
          next
        }
      }
      remaining[[length(remaining) + 1L]] <- val
    }
    if (length(matched)) {
      idx_enc <- if (length(matched) == n) TRUE else as.list(matched)
      return(list("dslice", "text_id", "start", "end", idx_enc, remaining))
    }
    return(NULL)
  }

  if (identical(table_name, "table") && identical(col_name, "html") &&
      all(vapply(rows, \(r) "contents" %in% names(r), logical(1)))) {
    matched <- integer(0)
    variants <- list()
    remaining <- list()
    for (i in seq_len(n)) {
      v <- .bibr_match_canonical_table_html(rows[[i]][["html"]], rows[[i]][["contents"]])
      if (!is.null(v)) {
        matched <- c(matched, i - 1L)
        variants[[length(variants) + 1L]] <- v
      } else {
        remaining[[length(remaining) + 1L]] <- rows[[i]][["html"]]
      }
    }
    if (length(matched)) {
      idx_enc <- if (length(matched) == n) TRUE else as.list(matched)
      return(list("dhtml", "contents", idx_enc, .bibr_encode_value_list(variants), remaining))
    }
    return(NULL)
  }

  NULL
}

.bibr_encode_table <- function(rows, table_name, text_by_id) {
  if (!is.list(rows) || !is.null(names(rows)) || !length(rows)) return(NULL)
  if (!all(vapply(rows, \(r) is.list(r) && !is.null(names(r)), logical(1)))) return(NULL)

  keys <- character(0)
  for (r in rows) {
    new_k <- setdiff(names(r), keys)
    if (length(new_k)) keys <- c(keys, new_k)
  }

  encoded_cols <- stats::setNames(vector("list", length(keys)), keys)
  for (k in keys) {
    base_col <- .bibr_encode_column(rows, k)
    derived <- .bibr_try_derive_column(rows, table_name, k, text_by_id)
    if (!is.null(derived) &&
        length(.bibr_compact_json_bytes(derived)) < length(.bibr_compact_json_bytes(base_col))) {
      encoded_cols[[k]] <- derived
    } else {
      encoded_cols[[k]] <- base_col
    }
  }
  candidate <- list(`$c` = 1L, n = as.integer(length(rows)), k = as.list(keys), d = encoded_cols)
  if (length(.bibr_compact_json_bytes(candidate)) < length(.bibr_compact_json_bytes(rows))) {
    return(candidate)
  }
  NULL
}

.bibr_decode_table <- function(spec, text_by_id) {
  n <- as.integer(spec[["n"]])
  keys <- unlist(spec[["k"]], use.names = FALSE)
  cols <- spec[["d"]]
  if (is.na(n) || n < 0L) stop("Invalid columnar row count", call. = FALSE)

  decoded_cols <- stats::setNames(vector("list", length(keys)), keys)
  present_masks <- list()
  deferred <- character(0)

  for (k in keys) {
    col_spec <- cols[[k]]
    tag <- col_spec[[1L]]
    if (tag %in% c("dfmt", "dref", "dslice", "dhtml")) {
      deferred <- c(deferred, k)
    } else if (identical(tag, "opt")) {
      p_idx <- as.integer(unlist(col_spec[[2L]], use.names = FALSE)) + 1L
      p_vals <- .bibr_decode_value_list(col_spec[[3L]], length(p_idx))
      col_arr <- vector("list", n)
      for (m in seq_along(p_idx)) {
        val <- p_vals[[m]]
        if (!is.null(val)) col_arr[[p_idx[[m]]]] <- val
      }
      decoded_cols[[k]] <- col_arr
      mask <- rep(FALSE, n)
      if (length(p_idx)) mask[p_idx] <- TRUE
      present_masks[[k]] <- mask
    } else {
      decoded_cols[[k]] <- .bibr_decode_value_list(col_spec, n)
    }
  }

  for (k in deferred) {
    col_spec <- cols[[k]]
    tag <- col_spec[[1L]]
    if (identical(tag, "dfmt")) {
      src_vals <- decoded_cols[[col_spec[[2L]]]]
      idx_enc <- col_spec[[3L]]
      rem <- col_spec[[4L]]
      matched <- if (isTRUE(idx_enc)) rep(TRUE, n) else {
        m <- rep(FALSE, n)
        pos <- as.integer(unlist(idx_enc, use.names = FALSE)) + 1L
        if (length(pos)) m[pos] <- TRUE
        m
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (matched[[i]]) {
          out_col[[i]] <- .bibr_strip_inline_markup(src_vals[[i]])
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else if (identical(tag, "dref")) {
      id_vals <- decoded_cols[[col_spec[[2L]]]]
      idx_enc <- col_spec[[3L]]
      rem <- col_spec[[4L]]
      matched <- if (isTRUE(idx_enc)) rep(TRUE, n) else {
        m <- rep(FALSE, n)
        pos <- as.integer(unlist(idx_enc, use.names = FALSE)) + 1L
        if (length(pos)) m[pos] <- TRUE
        m
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (matched[[i]]) {
          out_col[[i]] <- get(as.character(as.integer(id_vals[[i]])), envir = text_by_id, inherits = FALSE)
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else if (identical(tag, "dslice")) {
      id_vals <- decoded_cols[[col_spec[[2L]]]]
      starts <- decoded_cols[[col_spec[[3L]]]]
      ends <- decoded_cols[[col_spec[[4L]]]]
      idx_enc <- col_spec[[5L]]
      rem <- col_spec[[6L]]
      matched <- if (isTRUE(idx_enc)) rep(TRUE, n) else {
        m <- rep(FALSE, n)
        pos <- as.integer(unlist(idx_enc, use.names = FALSE)) + 1L
        if (length(pos)) m[pos] <- TRUE
        m
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (matched[[i]]) {
          txt <- get(as.character(as.integer(id_vals[[i]])), envir = text_by_id, inherits = FALSE)
          out_col[[i]] <- substr(txt, as.integer(starts[[i]]) + 1L, as.integer(ends[[i]]))
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else if (identical(tag, "dhtml")) {
      contents_vals <- decoded_cols[[col_spec[[2L]]]]
      idx_enc <- col_spec[[3L]]
      var_spec <- col_spec[[4L]]
      rem <- col_spec[[5L]]
      matched_pos <- if (isTRUE(idx_enc)) seq_len(n) else as.integer(unlist(idx_enc, use.names = FALSE)) + 1L
      variants <- .bibr_decode_value_list(var_spec, length(matched_pos))
      var_map <- rep(NA_integer_, n)
      for (m in seq_along(matched_pos)) {
        var_map[[matched_pos[[m]]]] <- as.integer(variants[[m]])
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (!is.na(var_map[[i]])) {
          out_col[[i]] <- .bibr_render_canonical_table_html(contents_vals[[i]], var_map[[i]])
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else {
      stop("Unknown derived column tag: ", tag, call. = FALSE)
    }
  }

  has_opt <- length(present_masks) > 0L
  lapply(seq_len(n), \(i) {
    row_keys <- if (has_opt) {
      keep <- vapply(keys, \(k) {
        m <- present_masks[[k]]
        is.null(m) || m[[i]]
      }, logical(1))
      keys[keep]
    } else {
      keys
    }
    row <- stats::setNames(vector("list", length(row_keys)), row_keys)
    for (k in row_keys) {
      val <- decoded_cols[[k]][[i]]
      if (!is.null(val)) row[[k]] <- val
    }
    row
  })
}

.bibr_build_text_map <- function(text_rows) {
  env <- new.env(hash = TRUE, parent = emptyenv())
  if (!is.list(text_rows) || !is.null(names(text_rows))) return(env)
  dups <- new.env(hash = TRUE, parent = emptyenv())
  for (row in text_rows) {
    if (!is.list(row) || is.null(names(row))) next
    tid <- row[["text_id"]]
    txt <- row[["text"]]
    if (is.integer(tid) && length(tid) == 1L && !is.na(tid) &&
        is.character(txt) && length(txt) == 1L && !is.na(txt)) {
      key <- as.character(tid)
      if (exists(key, envir = env, inherits = FALSE) ||
          exists(key, envir = dups, inherits = FALSE)) {
        if (exists(key, envir = env, inherits = FALSE)) rm(list = key, envir = env)
        assign(key, TRUE, envir = dups)
      } else {
        assign(key, txt, envir = env)
      }
    }
  }
  env
}

.bibr_extract_figure_blobs <- function(figures, blobs_env) {
  if (!is.list(figures) || !is.null(names(figures))) {
    return(list(figures = figures, refs = list()))
  }
  refs <- list()
  for (i in seq_along(figures)) {
    row <- figures[[i]]
    if (!is.list(row) || is.null(names(row))) next
    uri <- row[["image"]]
    if (!is.character(uri) || length(uri) != 1L || is.na(uri)) next
    m <- regexec("^data:([a-zA-Z0-9.+_-]+/[a-zA-Z0-9.+_-]+);base64,(.+)$", uri, perl = TRUE)
    parts <- regmatches(uri, m)[[1L]]
    if (length(parts) != 3L) next
    media_type <- parts[[2L]]
    b64_part <- parts[[3L]]
    if (grepl("\\s", b64_part, perl = TRUE)) next
    raw_bytes <- tryCatch(base64enc::base64decode(b64_part), error = \(e) NULL)
    if (is.null(raw_bytes)) next
    reenc <- base64enc::base64encode(raw_bytes)
    if (!identical(paste0("data:", media_type, ";base64,", reenc), uri)) next
    digest_hex <- .bibr_sha256_raw(raw_bytes)
    ext <- unname(.bibr_archive_media_ext[tolower(media_type)])
    if (is.na(ext)) ext <- ".bin"
    blob_name <- paste0("figures/", digest_hex, ext)
    if (!exists(blob_name, envir = blobs_env, inherits = FALSE)) {
      assign(blob_name, raw_bytes, envir = blobs_env)
    }
    refs[[length(refs) + 1L]] <- list(as.integer(i - 1L), blob_name, media_type)
    row["image"] <- list(NULL)
    figures[[i]] <- row
  }
  list(figures = figures, refs = refs)
}

.bibr_get_nested <- function(root, path) {
  node <- root
  for (part in path) {
    if (!is.list(node) || is.null(names(node)) || !part %in% names(node)) return(NULL)
    node <- node[[part]]
  }
  node
}

.bibr_set_nested <- function(root, path, value) {
  if (length(path) == 1L) {
    if (is.null(value)) root[path] <- list(NULL) else root[[path]] <- value
    return(root)
  }
  k <- path[[1L]]
  root[[k]] <- .bibr_set_nested(root[[k]], path[-1L], value)
  root
}

.bibr_project_paper <- function(payload, profile = "full", drop_table_html = FALSE) {
  if (!profile %in% c("full", "core")) {
    stop("Unsupported archive profile '", profile, "'; choose \"full\" or \"core\"", call. = FALSE)
  }
  doc <- payload
  if (identical(profile, "core") && is.list(doc[["extraction"]]) && !is.null(names(doc[["extraction"]]))) {
    ext <- doc[["extraction"]]
    keep <- intersect(.bibr_archive_core_extraction_keys, names(ext))
    doc[["extraction"]] <- ext[keep]
  }
  if (isTRUE(drop_table_html) && is.list(doc[["table"]]) && is.null(names(doc[["table"]]))) {
    doc[["table"]] <- lapply(doc[["table"]], \(row) {
      if (is.list(row) && !is.null(names(row)) && "html" %in% names(row)) {
        row["html"] <- list(NULL)
      }
      row
    })
  }
  doc
}

.bibr_encode_paper <- function(payload, blobs_env = NULL, verify_roundtrip = TRUE) {
  if (any(.bibr_archive_reserved_keys %in% names(payload))) {
    return(list(`$v` = .bibr_archive_codec_version, `$raw` = payload))
  }
  staged_blobs <- new.env(hash = TRUE, parent = emptyenv())
  doc <- payload

  blob_refs <- list()
  if (!is.null(blobs_env) && is.list(doc[["figure"]]) && is.null(names(doc[["figure"]]))) {
    res <- .bibr_extract_figure_blobs(doc[["figure"]], staged_blobs)
    doc[["figure"]] <- res$figures
    blob_refs <- res$refs
  }

  text_by_id <- .bibr_build_text_map(doc[["text"]])

  meta_derivs <- character(0)
  meta <- doc[["metadata"]]
  if (is.list(meta) && !is.null(names(meta))) {
    for (pair in list(c("title", "title_formatted"), c("abstract", "abstract_formatted"))) {
      pk <- pair[[1L]]
      fk <- pair[[2L]]
      pv <- meta[[pk]]
      fv <- meta[[fk]]
      if (pk %in% names(meta) &&
          is.character(pv) && length(pv) == 1L && !is.na(pv) &&
          is.character(fv) && length(fv) == 1L && !is.na(fv) &&
          identical(.bibr_strip_inline_markup(fv), pv)) {
        meta[[pk]] <- NULL
        meta_derivs <- c(meta_derivs, paste0(pk, ":fmt"))
      }
    }
    if ("abstract" %in% names(meta) &&
        is.character(meta[["abstract"]]) && length(meta[["abstract"]]) == 1L &&
        !is.na(meta[["abstract"]]) &&
        is.list(doc[["text"]]) && is.null(names(doc[["text"]]))) {
      abs_parts <- character(0)
      for (r in doc[["text"]]) {
        if (is.list(r) && !is.null(names(r)) && identical(r[["kind"]], "abstract") &&
            is.character(r[["text"]]) && length(r[["text"]]) == 1L && !is.na(r[["text"]])) {
          abs_parts <- c(abs_parts, r[["text"]])
        }
      }
      if (length(abs_parts) && identical(paste(abs_parts, collapse = " "), meta[["abstract"]])) {
        meta[["abstract"]] <- NULL
        meta_derivs <- c(meta_derivs, "abstract:join")
      }
    }
    doc[["metadata"]] <- meta
  }

  encoded_root_tables <- character(0)
  for (tname in .bibr_archive_root_tables) {
    rows <- doc[[tname]]
    if (is.list(rows) && is.null(names(rows)) && length(rows)) {
      col_enc <- .bibr_encode_table(rows, tname, text_by_id)
      if (!is.null(col_enc)) {
        doc[[tname]] <- col_enc
        encoded_root_tables <- c(encoded_root_tables, tname)
      }
    }
  }

  encoded_ext_tables <- list()
  if (is.list(doc[["extraction"]]) && !is.null(names(doc[["extraction"]]))) {
    ext <- doc[["extraction"]]
    for (path in .bibr_archive_ext_table_paths) {
      rows <- .bibr_get_nested(ext, path)
      if (is.list(rows) && is.null(names(rows)) && length(rows)) {
        col_enc <- .bibr_encode_table(rows, paste(path, collapse = "."), text_by_id)
        if (!is.null(col_enc)) {
          ext <- .bibr_set_nested(ext, path, col_enc)
          encoded_ext_tables[[length(encoded_ext_tables) + 1L]] <- as.list(path)
        }
      }
    }
    doc[["extraction"]] <- ext
  }

  record <- list(`$v` = .bibr_archive_codec_version, p = doc)
  if (length(encoded_root_tables)) record[["$t"]] <- as.list(encoded_root_tables)
  if (length(encoded_ext_tables)) record[["$et"]] <- encoded_ext_tables
  if (length(meta_derivs)) record[["$m"]] <- as.list(meta_derivs)
  if (length(blob_refs)) record[["$b"]] <- blob_refs

  if (isTRUE(verify_roundtrip)) {
    ok <- tryCatch({
      check_blobs <- new.env(hash = TRUE, parent = emptyenv())
      if (!is.null(blobs_env)) {
        for (bn in ls(blobs_env, all.names = TRUE)) {
          assign(bn, get(bn, envir = blobs_env, inherits = FALSE), envir = check_blobs)
        }
      }
      for (bn in ls(staged_blobs, all.names = TRUE)) {
        assign(bn, get(bn, envir = staged_blobs, inherits = FALSE), envir = check_blobs)
      }
      decoded <- .bibr_decode_paper(record, blobs_env = check_blobs, restore_images = TRUE)
      identical(.bibr_canonical_json_bytes(decoded), .bibr_canonical_json_bytes(payload))
    }, error = \(e) FALSE)
    if (!isTRUE(ok)) {
      return(list(`$v` = .bibr_archive_codec_version, `$raw` = payload))
    }
  }

  if (!is.null(blobs_env)) {
    for (bn in ls(staged_blobs, all.names = TRUE)) {
      if (!exists(bn, envir = blobs_env, inherits = FALSE)) {
        assign(bn, get(bn, envir = staged_blobs, inherits = FALSE), envir = blobs_env)
      }
    }
  }
  record
}

.bibr_decode_paper <- function(record, blobs_env = NULL, restore_images = TRUE) {
  ver <- record[["$v"]]
  if (!identical(as.integer(ver), .bibr_archive_codec_version)) {
    stop("Unsupported archive codec version: ", ver, call. = FALSE)
  }
  if ("$raw" %in% names(record)) {
    raw_doc <- record[["$raw"]]
    if (!is.list(raw_doc) || is.null(names(raw_doc))) {
      stop("Archive raw payload must be a JSON object", call. = FALSE)
    }
    return(raw_doc)
  }

  doc <- record[["p"]]
  if (!is.list(doc) || is.null(names(doc))) {
    stop("Archive payload 'p' must be a JSON object", call. = FALSE)
  }

  encoded_root_tables <- unlist(record[["$t"]] %||% list(), use.names = FALSE)
  encoded_ext_tables <- record[["$et"]] %||% list()
  meta_derivs <- unlist(record[["$m"]] %||% list(), use.names = FALSE)
  blob_refs <- record[["$b"]] %||% list()

  if ("text" %in% encoded_root_tables) {
    doc[["text"]] <- .bibr_decode_table(doc[["text"]], new.env(parent = emptyenv()))
  }
  text_by_id <- .bibr_build_text_map(doc[["text"]])

  for (tname in encoded_root_tables) {
    if (identical(tname, "text")) next
    doc[[tname]] <- .bibr_decode_table(doc[[tname]], text_by_id)
  }

  if (length(encoded_ext_tables) && is.list(doc[["extraction"]]) && !is.null(names(doc[["extraction"]]))) {
    ext <- doc[["extraction"]]
    for (path_list in encoded_ext_tables) {
      path <- as.character(unlist(path_list, use.names = FALSE))
      spec <- .bibr_get_nested(ext, path)
      ext <- .bibr_set_nested(ext, path, .bibr_decode_table(spec, text_by_id))
    }
    doc[["extraction"]] <- ext
  }

  if (length(meta_derivs) && is.list(doc[["metadata"]]) && !is.null(names(doc[["metadata"]]))) {
    meta <- doc[["metadata"]]
    for (rule in meta_derivs) {
      if (identical(rule, "title:fmt")) {
        meta[["title"]] <- .bibr_strip_inline_markup(meta[["title_formatted"]])
      } else if (identical(rule, "abstract:fmt")) {
        meta[["abstract"]] <- .bibr_strip_inline_markup(meta[["abstract_formatted"]])
      } else if (identical(rule, "abstract:join")) {
        text_rows <- doc[["text"]] %||% list()
        abs_parts <- character(0)
        for (r in text_rows) {
          if (is.list(r) && !is.null(names(r)) && identical(r[["kind"]], "abstract") &&
              is.character(r[["text"]]) && length(r[["text"]]) == 1L && !is.na(r[["text"]])) {
            abs_parts <- c(abs_parts, r[["text"]])
          }
        }
        meta[["abstract"]] <- paste(abs_parts, collapse = " ")
      } else {
        stop("Unknown metadata derivation rule: ", rule, call. = FALSE)
      }
    }
    doc[["metadata"]] <- meta
  }

  if (length(blob_refs) && isTRUE(restore_images)) {
    if (is.null(blobs_env)) {
      stop("Archive record references figure blobs, but no blob store was given", call. = FALSE)
    }
    figs <- doc[["figure"]]
    if (!is.list(figs) || !is.null(names(figs))) {
      stop("Archive record references figure blobs, but 'figure' is not a list", call. = FALSE)
    }
    for (ref in blob_refs) {
      row_idx <- as.integer(ref[[1L]]) + 1L
      blob_name <- as.character(ref[[2L]])
      media_type <- as.character(ref[[3L]])
      if (!exists(blob_name, envir = blobs_env, inherits = FALSE)) {
        stop("Missing figure blob in archive: '", blob_name, "'", call. = FALSE)
      }
      raw_bytes <- get(blob_name, envir = blobs_env, inherits = FALSE)
      b64 <- base64enc::base64encode(raw_bytes)
      figs[[row_idx]][["image"]] <- paste0("data:", media_type, ";base64,", b64)
    }
    doc[["figure"]] <- figs
  }

  doc
}


# ---- Archive layout helpers -------------------------------------------------

.bibr_sorted_archive_files <- function(dir_path) {
  files <- list.files(dir_path, pattern = "\\.bibr$", full.names = TRUE, ignore.case = TRUE)
  files <- files[!dir.exists(files) & !startsWith(basename(files), ".")]
  if (!length(files)) return(character(0))
  bn <- basename(files)
  is_part <- grepl("^part-([0-9]+)\\.bibr$", bn, ignore.case = TRUE)
  idx <- ifelse(
    is_part,
    suppressWarnings(as.integer(sub("^part-([0-9]+)\\.bibr$", "\\1", bn, ignore.case = TRUE))),
    0L
  )
  prefix <- ifelse(is_part, "part-", bn)
  files[order(prefix, idx, bn)]
}

.bibr_resolve_archive_paths <- function(path_or_dir) {
  target <- path.expand(path_or_dir)
  if (dir.exists(target)) {
    direct <- .bibr_sorted_archive_files(target)
    shards_sub <- file.path(target, "shards")
    if (dir.exists(shards_sub) && !length(direct)) {
      sh <- .bibr_sorted_archive_files(shards_sub)
      if (length(sh)) return(sh)
    }
    return(direct)
  }
  target
}


# ---- Public API -------------------------------------------------------------

#' Check whether a path is a `.bibr` v1 archive
#'
#' Performs a fast header check verifying the leading uncompressed `mimetype`
#' entry (`application/vnd.bibr.archive+zip`) of a `.bibr` container.
#'
#' @param path path to a file (or a raw vector of archive bytes)
#'
#' @returns logical scalar
#' @export
#'
#' @examples
#' tmp <- tempfile(fileext = ".bibr")
#' on.exit(unlink(tmp), add = TRUE)
#' is_bibr_archive(tmp)
is_bibr_archive <- function(path) {
  if (is.raw(path)) {
    buf <- path
  } else {
    if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
      return(FALSE)
    }
    target <- path.expand(path)
    if (!file.exists(target) || dir.exists(target)) return(FALSE)
    con <- tryCatch(file(target, "rb"), error = \(e) NULL)
    if (is.null(con)) return(FALSE)
    on.exit(close(con), add = TRUE)
    buf <- readBin(con, what = "raw", n = 128L)
  }
  if (length(buf) < 70L) return(FALSE)
  # PK\x03\x04, method ZIP_STORED (0), filename length 8 ("mimetype")
  if (!identical(buf[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) return(FALSE)
  method <- .bibr_read_u16_le(buf, 9L)
  if (!identical(method, 0L)) return(FALSE)
  nlen <- .bibr_read_u16_le(buf, 27L)
  elen <- .bibr_read_u16_le(buf, 29L)
  if (!identical(nlen, 8L)) return(FALSE)
  if (length(buf) < 30L + nlen + elen + nchar(.bibr_archive_mimetype)) return(FALSE)
  fname <- rawToChar(buf[31:38])
  if (!identical(fname, "mimetype")) return(FALSE)
  dstart <- 31L + nlen + elen
  mlen <- nchar(.bibr_archive_mimetype)
  mime <- trimws(rawToChar(buf[dstart:(dstart + mlen - 1L)]))
  identical(mime, .bibr_archive_mimetype)
}

.bibr_open_archive_meta <- function(path, verify = TRUE) {
  entries <- .bibr_zip_index(path)
  if (!length(entries) || !identical(entries[[1L]]$name, "mimetype")) {
    stop(basename(path), " is not a valid .bibr archive (missing leading 'mimetype' member)",
         call. = FALSE)
  }
  idx_map <- stats::setNames(entries, vapply(entries, \(e) e$name, character(1)))
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)

  mime_raw <- .bibr_zip_read_stored(con, idx_map, "mimetype", max_bytes = 256)
  mime <- trimws(rawToChar(mime_raw))
  if (!identical(mime, .bibr_archive_mimetype)) {
    stop(basename(path), " is not a valid .bibr archive (unexpected mimetype '", mime, "')",
         call. = FALSE)
  }

  manifest_raw <- .bibr_zip_read_stored(con, idx_map, "manifest.json",
                                        max_bytes = .bibr_archive_max_manifest)
  manifest_str <- rawToChar(manifest_raw)
  Encoding(manifest_str) <- "UTF-8"
  manifest <- jsonlite::fromJSON(manifest_str, simplifyVector = FALSE)
  if (!is.list(manifest) || is.null(names(manifest))) {
    stop("manifest.json must be a JSON object", call. = FALSE)
  }
  if (!identical(manifest[["format"]], "bibr-archive")) {
    stop("Unsupported archive format: ", manifest[["format"]], call. = FALSE)
  }
  if (!identical(as.integer(manifest[["format_version"]]), .bibr_archive_format_version)) {
    stop("Unsupported archive format_version: ", manifest[["format_version"]], call. = FALSE)
  }
  if (!identical(as.integer(manifest[["codec_version"]]), .bibr_archive_codec_version)) {
    stop("Unsupported archive codec_version: ", manifest[["codec_version"]], call. = FALSE)
  }

  idx_meta <- manifest[["index"]]
  if (!is.list(idx_meta) || is.null(names(idx_meta))) {
    stop("manifest.json is missing 'index' descriptor", call. = FALSE)
  }
  idx_name <- as.character(idx_meta[["name"]] %||% "index.jsonl.zst")
  idx_zst <- .bibr_zip_read_stored(con, idx_map, idx_name, max_bytes = .bibr_archive_max_index)
  if (isTRUE(verify) && !is.null(idx_meta[["zstd_sha256"]])) {
    actual_z <- .bibr_sha256_raw(idx_zst)
    if (!is.na(actual_z) && !identical(actual_z, idx_meta[["zstd_sha256"]])) {
      stop("Archive index Zstd SHA-256 mismatch", call. = FALSE)
    }
  }
  idx_raw <- .bibr_decompress_zst_raw(
    idx_zst,
    max_bytes = .bibr_archive_max_index,
    expected_raw_bytes = idx_meta[["raw_bytes"]],
    expected_raw_sha256 = if (isTRUE(verify)) idx_meta[["raw_sha256"]] else NULL,
    label = "index"
  )
  idx_entries <- list()
  if (length(idx_raw) > 0L) {
    idx_txt <- rawToChar(idx_raw)
    Encoding(idx_txt) <- "UTF-8"
    lines <- strsplit(idx_txt, "\r?\n")[[1L]]
    for (ln in lines) {
      ln <- trimws(ln)
      if (!nzchar(ln)) next
      idx_entries[[length(idx_entries) + 1L]] <- jsonlite::fromJSON(ln, simplifyVector = FALSE)
    }
  }
  list(manifest = manifest, entries = idx_entries, idx_map = idx_map)
}

#' Inspect a `.bibr` archive without decompressing paper blocks
#'
#' Reads `manifest.json` and `index.jsonl.zst` from a `.bibr` v1 archive and
#' returns format metadata, compression statistics, and the per-paper index
#' table.
#'
#' @param path path to a `.bibr` archive file
#'
#' @returns a named list with archive metadata (`format_version`,
#'   `codec_version`, `profile`, `compression_level`, `transforms`, `writer`,
#'   `papers`, `blocks`, `figures`, `archive_bytes`, `raw_json_bytes`,
#'   `figure_bytes`, `compression_ratio`, and `entries`)
#' @export
inspect_bibr_archive <- function(path) {
  target <- path.expand(path)
  if (!file.exists(target) || dir.exists(target)) {
    stop("No .bibr archive file at: ", path, call. = FALSE)
  }
  meta <- .bibr_open_archive_meta(target, verify = TRUE)
  manifest <- meta$manifest
  entries <- meta$entries
  archive_bytes <- as.numeric(file.info(target)$size)
  raw_json_bytes <- as.numeric(manifest[["raw_json_bytes"]] %||% 0)
  figs_meta <- manifest[["figures"]] %||% list()
  figure_bytes <- sum(vapply(figs_meta, \(v) as.numeric(v[["bytes"]] %||% 0), numeric(1)))

  entries_df <- if (length(entries)) {
    data.frame(
      paper_id = vapply(entries, \(e) as.character(e[["paper_id"]] %||% NA_character_), character(1)),
      schema_version = vapply(entries, \(e) as.character(e[["schema_version"]] %||% NA_character_), character(1)),
      doi = vapply(entries, \(e) as.character(e[["doi"]] %||% NA_character_), character(1)),
      title = vapply(entries, \(e) as.character(e[["title"]] %||% NA_character_), character(1)),
      source_sha256 = vapply(entries, \(e) as.character(e[["source_sha256"]] %||% NA_character_), character(1)),
      export_sha256 = vapply(entries, \(e) as.character(e[["export_sha256"]] %||% NA_character_), character(1)),
      content_sha256 = vapply(entries, \(e) as.character(e[["content_sha256"]] %||% NA_character_), character(1)),
      block = vapply(entries, \(e) as.integer(e[["block"]] %||% NA_integer_), integer(1)),
      line = vapply(entries, \(e) as.integer(e[["line"]] %||% NA_integer_), integer(1)),
      raw_json_bytes = vapply(entries, \(e) as.numeric(e[["raw_json_bytes"]] %||% 0), numeric(1)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      paper_id = character(0), schema_version = character(0), doi = character(0),
      title = character(0), source_sha256 = character(0), export_sha256 = character(0),
      content_sha256 = character(0), block = integer(0), line = integer(0),
      raw_json_bytes = numeric(0), stringsAsFactors = FALSE
    )
  }

  list(
    path = target,
    format_version = as.integer(manifest[["format_version"]]),
    codec_version = as.integer(manifest[["codec_version"]]),
    profile = as.character(manifest[["profile"]] %||% "full"),
    compression_level = as.integer(manifest[["compression_level"]] %||% .bibr_archive_default_level),
    transforms = as.character(unlist(manifest[["transforms"]] %||% list())),
    writer = manifest[["writer"]] %||% list(name = "?", version = "?"),
    papers = length(entries),
    blocks = length(manifest[["blocks"]] %||% list()),
    figures = length(figs_meta),
    archive_bytes = archive_bytes,
    raw_json_bytes = raw_json_bytes,
    figure_bytes = figure_bytes,
    compression_ratio = if (archive_bytes > 0) raw_json_bytes / archive_bytes else 0,
    entries = entries_df
  )
}

.bibr_list_archive_ids <- function(path_or_dir) {
  paths <- .bibr_resolve_archive_paths(path_or_dir)
  seen <- character(0)
  for (fp in paths) {
    meta <- .bibr_open_archive_meta(fp, verify = FALSE)
    ids <- vapply(meta$entries, \(e) {
      pid <- e[["paper_id"]]
      if (length(pid) >= 1L && !is.na(pid[[1L]])) as.character(pid[[1L]]) else NA_character_
    }, character(1))
    ids <- ids[!is.na(ids) & nzchar(ids)]
    seen <- c(seen, setdiff(ids, seen))
  }
  seen
}

.bibr_read_single_archive_payloads <- function(path,
                                               wanted = NULL,
                                               verify = TRUE,
                                               include_images = FALSE) {
  meta <- .bibr_open_archive_meta(path, verify = verify)
  manifest <- meta$manifest
  entries <- meta$entries
  idx_map <- meta$idx_map
  blocks_meta <- manifest[["blocks"]] %||% list()
  figs_meta <- manifest[["figures"]] %||% list()

  if (!is.null(wanted)) {
    entries <- Filter(\(e) as.character(e[["paper_id"]]) %in% wanted, entries)
  }
  if (!length(entries)) return(list())

  # Group entries by block index so each Zstd block is decompressed at most once
  block_ids <- vapply(entries, \(e) as.integer(e[["block"]]), integer(1))
  unique_blocks <- sort(unique(block_ids))

  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  blob_cache <- new.env(hash = TRUE, parent = emptyenv())
  need_blobs <- isTRUE(verify) || isTRUE(include_images)

  out <- list()
  for (b_idx in unique_blocks) {
    if (b_idx < 0L || b_idx >= length(blocks_meta)) {
      stop("Archive index references missing block ", b_idx, call. = FALSE)
    }
    bm <- blocks_meta[[b_idx + 1L]]
    bname <- as.character(bm[["name"]])
    comp <- .bibr_zip_read_stored(con, idx_map, bname, max_bytes = .bibr_archive_max_block)
    if (isTRUE(verify) && !is.null(bm[["zstd_sha256"]])) {
      actual_z <- .bibr_sha256_raw(comp)
      if (!is.na(actual_z) && !identical(actual_z, bm[["zstd_sha256"]])) {
        stop("Archive block '", bname, "' Zstd SHA-256 mismatch", call. = FALSE)
      }
    }
    raw_block <- .bibr_decompress_zst_raw(
      comp,
      max_bytes = .bibr_archive_max_block,
      expected_raw_bytes = bm[["raw_bytes"]],
      expected_raw_sha256 = if (isTRUE(verify)) bm[["raw_sha256"]] else NULL,
      label = bname
    )
    txt <- rawToChar(raw_block)
    Encoding(txt) <- "UTF-8"
    lines <- strsplit(txt, "\r?\n")[[1L]]
    lines <- lines[nzchar(trimws(lines))]
    if (!is.null(bm[["papers"]]) && length(lines) != as.integer(bm[["papers"]])) {
      stop("Archive block '", bname, "' line count mismatch: expected ",
           bm[["papers"]], ", got ", length(lines), call. = FALSE)
    }

    b_entries <- entries[block_ids == b_idx]
    for (entry in b_entries) {
      l_idx <- as.integer(entry[["line"]])
      if (l_idx < 0L || l_idx >= length(lines)) {
        stop("Archive index references missing line ", l_idx, " in block ", b_idx, call. = FALSE)
      }
      rec <- jsonlite::fromJSON(lines[[l_idx + 1L]], simplifyVector = FALSE)
      if (!is.list(rec) || is.null(names(rec))) {
        stop("Malformed encoded paper record for '", entry[["paper_id"]], "'", call. = FALSE)
      }
      if (need_blobs && length(rec[["$b"]])) {
        for (ref in rec[["$b"]]) {
          blob_name <- as.character(ref[[2L]])
          if (!exists(blob_name, envir = blob_cache, inherits = FALSE)) {
            raw_fig <- .bibr_zip_read_stored(con, idx_map, blob_name,
                                             max_bytes = .bibr_archive_max_figure)
            if (isTRUE(verify) && is.list(figs_meta[[blob_name]])) {
              exp_sha <- figs_meta[[blob_name]][["sha256"]]
              if (!is.null(exp_sha)) {
                act_sha <- .bibr_sha256_raw(raw_fig)
                if (!is.na(act_sha) && !identical(act_sha, exp_sha)) {
                  stop("Figure blob '", blob_name, "' SHA-256 mismatch", call. = FALSE)
                }
              }
            }
            assign(blob_name, raw_fig, envir = blob_cache)
          }
        }
      }
      decoded <- .bibr_decode_paper(rec, blobs_env = blob_cache, restore_images = need_blobs)
      if (isTRUE(verify) && !is.null(entry[["export_sha256"]])) {
        act_exp <- .bibr_compute_export_sha256(decoded)
        if (!is.na(act_exp) && !identical(act_exp, entry[["export_sha256"]])) {
          stop("Export SHA-256 mismatch for paper '", entry[["paper_id"]], "': expected ",
               entry[["export_sha256"]], ", got ", act_exp, call. = FALSE)
        }
      }
      out[[length(out) + 1L]] <- decoded
    }
  }
  out
}

#' Read papers from a `.bibr` v1 archive or shard directory
#'
#' Reads one or more papers from a single `.bibr` archive file, a directory of
#' `part-NNNNN.bibr` shards, or a `bibr batch --format bibr` output directory
#' (`<out>/shards/`). When `paper_ids` is provided, only the Zstd blocks
#' holding those papers are decompressed.
#'
#' @param path path to a `.bibr` archive file, shard directory, or `bibr batch`
#'   output directory
#' @param paper_ids optional character vector of `paper_id` values to read
#' @param include_images whether to re-attach figure images as data URIs
#' @param verify if `TRUE` (the default), verify SHA-256 digests of the index,
#'   blocks, figure blobs, and decoded exports
#' @param deduplicate if `TRUE` (the default), keep the newest shard's record
#'   when a `paper_id` appears in multiple shards, preserving first-seen order
#'
#' @returns a `paperlist` object
#' @export
read_bibr_archive <- function(path,
                              paper_ids = NULL,
                              include_images = FALSE,
                              verify = TRUE,
                              deduplicate = TRUE) {
  paths <- .bibr_resolve_archive_paths(path)
  if (!length(paths)) return(paperlist())
  wanted <- if (!is.null(paper_ids)) {
    ids <- as.character(paper_ids)
    ids[!is.na(ids) & nzchar(ids)]
  } else {
    NULL
  }

  payloads <- list()
  for (fp in paths) {
    chunk <- .bibr_read_single_archive_payloads(
      fp,
      wanted = wanted,
      verify = verify,
      include_images = include_images
    )
    if (length(chunk)) payloads <- c(payloads, chunk)
  }
  selected <- .bibr_select_payloads(payloads, paper_ids = wanted, deduplicate = deduplicate)
  if (!length(selected)) return(paperlist())
  label <- basename(path)
  papers <- lapply(selected, \(p) {
    .bibr_payload_to_paper(p, include_images = include_images, label = label)
  })
  paperlist(papers)
}

.bibr_paper_to_plain_payload <- function(item, schema_version = "13.0") {
  if (.is_paper(item)) {
    obj <- .json_exact_doubles(.paper_to_bibr12(item, schema_version))
    txt <- as.character(jsonlite::toJSON(
      obj,
      na = "null",
      null = "null",
      auto_unbox = TRUE,
      pretty = FALSE,
      digits = NA,
      json_verbatim = TRUE
    ))
    return(jsonlite::fromJSON(txt, simplifyVector = FALSE))
  }
  if (is.list(item) && !is.null(names(item))) {
    return(item)
  }
  stop("Expected a paper, paperlist, or named export list", call. = FALSE)
}

.bibr_write_single_archive <- function(payloads,
                                       out_path,
                                       profile = "full",
                                       compression_level = .bibr_archive_default_level,
                                       drop_table_html = FALSE,
                                       block_papers = .bibr_archive_default_block_papers,
                                       block_max_raw_bytes = .bibr_archive_default_block_max_raw,
                                       allow_duplicate_ids = FALSE) {
  seen_ids <- character(0)
  entries <- list()
  blocks_meta <- list()
  blobs_env <- new.env(hash = TRUE, parent = emptyenv())
  zip_members <- list(mimetype = charToRaw(.bibr_archive_mimetype))

  block_lines <- list()
  block_raw_bytes <- 0
  total_raw_json_bytes <- 0

  flush_block <- function() {
    if (!length(block_lines)) return()
    b_idx <- length(blocks_meta)
    b_name <- sprintf("papers/%05d.jsonl.zst", b_idx)
    raw_block <- do.call(c, block_lines)
    raw_sha <- .bibr_sha256_raw(raw_block)
    comp <- .bibr_compress_zst_raw(raw_block, level = compression_level)
    zstd_sha <- .bibr_sha256_raw(comp)
    zip_members[[b_name]] <<- comp
    blocks_meta[[b_idx + 1L]] <<- list(
      index = as.integer(b_idx),
      name = b_name,
      papers = as.integer(length(block_lines)),
      raw_bytes = as.integer(length(raw_block)),
      compressed_bytes = as.integer(length(comp)),
      raw_sha256 = raw_sha,
      zstd_sha256 = zstd_sha
    )
    block_lines <<- list()
    block_raw_bytes <<- 0
  }

  for (payload in payloads) {
    sv <- payload[["schema_version"]]
    pid <- payload[["paper_id"]]
    if (!is.character(sv) || length(sv) != 1L || !nzchar(sv)) {
      stop("Cannot archive payload without root schema_version", call. = FALSE)
    }
    if (!is.character(pid) || length(pid) != 1L || !nzchar(pid)) {
      stop("Cannot archive payload without paper_id", call. = FALSE)
    }
    if (!isTRUE(allow_duplicate_ids) && pid %in% seen_ids) {
      stop("Duplicate paper_id '", pid, "' in archive ", out_path, call. = FALSE)
    }

    projected <- .bibr_project_paper(payload, profile = profile, drop_table_html = drop_table_html)
    raw_json_len <- length(.bibr_compact_json_bytes(projected))
    export_sha <- .bibr_compute_export_sha256(projected)
    content_sha <- .bibr_compute_content_sha256(projected)

    encoded <- .bibr_encode_paper(projected, blobs_env = blobs_env, verify_roundtrip = TRUE)
    line_raw <- c(.bibr_compact_json_bytes(encoded), as.raw(0x0a))

    if (length(block_lines) &&
        (length(block_lines) >= block_papers ||
         block_raw_bytes + length(line_raw) > block_max_raw_bytes)) {
      flush_block()
    }

    b_idx <- length(blocks_meta)
    l_idx <- length(block_lines)
    block_lines[[l_idx + 1L]] <- line_raw
    block_raw_bytes <- block_raw_bytes + length(line_raw)
    total_raw_json_bytes <- total_raw_json_bytes + raw_json_len
    seen_ids <- c(seen_ids, pid)

    meta <- if (is.list(projected[["metadata"]])) projected[["metadata"]] else list()
    src <- if (is.list(projected[["source"]])) projected[["source"]] else list()
    e <- list(
      paper_id = pid,
      schema_version = sv,
      doi = if (is.character(meta[["doi"]]) && length(meta[["doi"]]) == 1L) meta[["doi"]] else NULL,
      title = if (is.character(meta[["title"]]) && length(meta[["title"]]) == 1L) meta[["title"]] else NULL,
      source_sha256 = if (is.character(src[["sha256"]]) && length(src[["sha256"]]) == 1L) src[["sha256"]] else NULL,
      export_sha256 = export_sha,
      content_sha256 = content_sha,
      block = as.integer(b_idx),
      line = as.integer(l_idx),
      raw_json_bytes = as.integer(raw_json_len)
    )
    entries[[length(entries) + 1L]] <- e

    if (length(block_lines) >= block_papers || block_raw_bytes >= block_max_raw_bytes) {
      flush_block()
    }
  }

  flush_block()

  # Write content-addressed binary figure blobs in deterministic sorted order
  blob_names <- sort(ls(blobs_env, all.names = TRUE))
  figures_meta <- stats::setNames(list(), character(0))
  for (bn in blob_names) {
    raw_fig <- get(bn, envir = blobs_env, inherits = FALSE)
    zip_members[[bn]] <- raw_fig
    figures_meta[[bn]] <- list(
      bytes = as.integer(length(raw_fig)),
      sha256 = .bibr_sha256_raw(raw_fig)
    )
  }

  idx_lines <- lapply(entries, \(e) c(.bibr_compact_json_bytes(e), as.raw(0x0a)))
  idx_raw <- if (length(idx_lines)) do.call(c, idx_lines) else raw(0)
  idx_raw_sha <- .bibr_sha256_raw(idx_raw)
  idx_zst <- .bibr_compress_zst_raw(idx_raw, level = compression_level)
  idx_zst_sha <- .bibr_sha256_raw(idx_zst)
  zip_members[["index.jsonl.zst"]] <- idx_zst

  transforms <- if (isTRUE(drop_table_html)) list("drop_table_html") else list()
  pkg_ver <- tryCatch(as.character(utils::packageVersion("metacheck")), error = \(e) "0.0.0")
  manifest <- list(
    format = "bibr-archive",
    format_version = .bibr_archive_format_version,
    codec_version = .bibr_archive_codec_version,
    profile = profile,
    transforms = transforms,
    compression = "zstd",
    compression_level = as.integer(compression_level),
    writer = list(name = "metacheck", version = pkg_ver),
    papers = as.integer(length(entries)),
    raw_json_bytes = as.integer(total_raw_json_bytes),
    index = list(
      name = "index.jsonl.zst",
      raw_bytes = as.integer(length(idx_raw)),
      compressed_bytes = as.integer(length(idx_zst)),
      raw_sha256 = idx_raw_sha,
      zstd_sha256 = idx_zst_sha
    ),
    blocks = blocks_meta,
    figures = figures_meta
  )
  zip_members[["manifest.json"]] <- .bibr_canonical_json_bytes(manifest)

  .bibr_write_zip_stored(zip_members, out_path)
  invisible(out_path)
}

#' Write papers as a `.bibr` v1 archive (single file or sharded directory)
#'
#' Serialises one or more papers into the lossless, Zstd-compressed `.bibr` v1
#' archival format (Codec v1 + deterministic `ZIP_STORED` container), fully
#' compatible with `bibr` 0.10.0+ and Python `pytacheck`.
#'
#' @param paper a `paper`, `paperlist`, or list of bibr export lists
#' @param path destination `.bibr` file path (or destination directory when
#'   `shard_size` is provided)
#' @param schema_version `"13.0"` (the default) or `"12.0"`
#' @param profile `"full"` (the default, 100% lossless) or `"core"` (retains
#'   only the portable CC0 `CoreExtractionExport` extraction keys)
#' @param compression_level Zstandard compression level from `1` to `22`
#'   (default `19L`)
#' @param drop_table_html if `TRUE`, sets `table[].html` to `null` (lossy,
#'   recorded in `manifest.json`)
#' @param shard_size optional positive integer number of papers per shard; when
#'   set, `path` is created as a directory and written as `part-00001.bibr`,
#'   `part-00002.bibr`, ...
#'
#' @returns invisibly, the path (or character vector of shard paths) written
#' @export
write_bibr_archive <- function(paper,
                               path,
                               schema_version = "13.0",
                               profile = c("full", "core"),
                               compression_level = 19L,
                               drop_table_html = FALSE,
                               shard_size = NULL) {
  if (!schema_version %in% c("12.0", "13.0")) {
    stop("schema_version must be \"12.0\" or \"13.0\"", call. = FALSE)
  }
  profile <- match.arg(profile)
  compression_level <- as.integer(compression_level)
  if (is.na(compression_level) || compression_level < 1L || compression_level > 22L) {
    stop("compression_level must be an integer between 1 and 22", call. = FALSE)
  }

  items <- if (.is_paper(paper)) {
    list(paper)
  } else if (.is_paper_list(paper)) {
    unclass(paper)
  } else if (is.list(paper) && !is.null(names(paper)) && "paper_id" %in% names(paper)) {
    list(paper)
  } else if (is.list(paper)) {
    paper
  } else {
    stop("paper must be a paper, paperlist, or list of bibr exports", call. = FALSE)
  }

  payloads <- lapply(items, \(it) .bibr_paper_to_plain_payload(it, schema_version = schema_version))

  if (!is.null(shard_size)) {
    shard_size <- as.integer(shard_size)
    if (is.na(shard_size) || shard_size < 1L) {
      stop("shard_size must be a positive integer", call. = FALSE)
    }
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    starts <- if (length(payloads)) seq.int(1L, length(payloads), by = shard_size) else integer(0)
    written <- character(length(starts))
    for (k in seq_along(starts)) {
      s <- starts[[k]]
      e <- min(length(payloads), s + shard_size - 1L)
      dest <- file.path(path, sprintf("part-%05d.bibr", k))
      .bibr_write_single_archive(
        payloads[s:e],
        dest,
        profile = profile,
        compression_level = compression_level,
        drop_table_html = drop_table_html,
        allow_duplicate_ids = TRUE
      )
      written[[k]] <- dest
    }
    return(invisible(written))
  }

  .bibr_write_single_archive(
    payloads,
    path,
    profile = profile,
    compression_level = compression_level,
    drop_table_html = drop_table_html
  )
}
