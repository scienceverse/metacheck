# bibr .bibr v1 archival container & Codec v1 ----
#
# Standalone pure-R reader, inspector, and writer for the frozen bibr Codec v1
# and Container v1 (.bibr) archival format (single papers and corpora of 2+
# documents). Zero dependency on Python or the `bibr` package; uses pure base-R
# deterministic ZIP_STORED I/O + Zstandard (via suggested `archive`, `arrow`,
# or `zstd` CLI) + `jsonlite::parse_json` + `base64enc` + SHA-256 (`digest` or
# base R >= 4.5 `tools::sha256sum`).

.bibr_archive_extension <- ".bibr"
.bibr_archive_mimetype <- "application/vnd.bibr.archive+zip"
.bibr_archive_format_version <- 1L
.bibr_archive_codec_version <- 1L
.bibr_archive_default_level <- 19L
.bibr_archive_default_block_papers <- 64L
.bibr_archive_default_block_max_raw <- 4 * 1024 * 1024

# Valid RFC-8878 empty Zstandard frames (9-byte without checksum; 13-byte with xxHash64)
.bibr_zstd_empty_frame <- as.raw(c(0x28, 0xb5, 0x2f, 0xfd, 0x20, 0x00, 0x01, 0x00, 0x00))
.bibr_zstd_empty_frame_cksum <- as.raw(c(0x28, 0xb5, 0x2f, 0xfd, 0x24, 0x00, 0x01, 0x00, 0x00,
                                         0x99, 0xe9, 0xd8, 0x51))

.bibr_archive_max_manifest <- 16 * 1024 * 1024
.bibr_archive_max_index <- 256 * 1024 * 1024
.bibr_archive_max_block <- 256 * 1024 * 1024
.bibr_archive_max_figure <- 128 * 1024 * 1024
.bibr_archive_max_table_rows <- 2000000L
.bibr_archive_max_table_cells <- 20000000L
.bibr_archive_max_restored_fig_bytes <- 256 * 1024 * 1024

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


# ---- Strict scalar validators & JSON integer wrapper ------------------------

.bibr_int <- function(n) {
  if (is.character(n) && length(n) == 1L && grepl("^-?[0-9]+$", n)) {
    return(structure(n, class = "bibr_int"))
  }
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n != trunc(n)) {
    stop("Expected a finite whole number", call. = FALSE)
  }
  structure(sprintf("%.0f", n), class = "bibr_int")
}

.bibr_strict_whole_num <- function(x, label, min_val = NULL, max_val = NULL) {
  if (inherits(x, "bibr_int")) {
    val <- suppressWarnings(as.numeric(unclass(x)))
  } else {
    if (is.logical(x) || !is.numeric(x) || length(x) != 1L || !is.finite(x) || x != trunc(x)) {
      stop("Invalid ", label, ": expected a finite integer", call. = FALSE)
    }
    val <- as.numeric(x)
  }
  if (is.na(val) || !is.finite(val) || val != trunc(val)) {
    stop("Invalid ", label, ": expected a finite integer", call. = FALSE)
  }
  if (!is.null(min_val) && val < min_val) {
    stop("Invalid ", label, ": must be >= ", min_val, call. = FALSE)
  }
  if (!is.null(max_val) && val > max_val) {
    stop("Invalid ", label, ": must be <= ", max_val, call. = FALSE)
  }
  val
}

.bibr_strict_int <- function(x, label, min_val = NULL, max_val = NULL) {
  val <- .bibr_strict_whole_num(x, label, min_val = min_val, max_val = max_val)
  if (val < -2147483647 || val > 2147483647) {
    stop("Invalid ", label, ": exceeds 32-bit integer range", call. = FALSE)
  }
  as.integer(val)
}

.bibr_strict_sha256_str <- function(x, label) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !grepl("^[0-9a-f]{64}$", x)) {
    stop("Archive is missing or has malformed SHA-256 digest for ", label, call. = FALSE)
  }
  x
}

.bibr_strict_nonempty_str <- function(x, label) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop("Invalid ", label, ": expected a non-empty string", call. = FALSE)
  }
  x
}

# Parse literal JSON text only (never URL/file lookup as jsonlite::fromJSON does),
# rejecting embedded \u0000 and preserving unquoted integers outside R's 32-bit
# integer range as exact `bibr_int` tokens so canonical hashes match Python.
.bibr_tag_bigints_in_json <- function(text, marker) {
  # Scan character-by-character only when text has >=10 consecutive digits.
  # Replaces unquoted JSON integers outside [-2147483647, 2147483647] with
  # {"<marker>":"<digits>"} so jsonlite never converts them to float.
  raw_b <- charToRaw(enc2utf8(text))
  n <- length(raw_b)
  out_parts <- list()
  last_emit <- 1L
  i <- 1L
  in_str <- FALSE
  esc <- FALSE
  changed <- FALSE
  quote_b <- as.raw(0x22)
  bslash_b <- as.raw(0x5c)
  minus_b <- as.raw(0x2d)
  plus_b <- as.raw(0x2b)
  zero_b <- as.raw(0x30)
  nine_b <- as.raw(0x39)
  dot_b <- as.raw(0x2e)
  e_lo <- as.raw(0x65)
  e_hi <- as.raw(0x45)

  while (i <= n) {
    b <- raw_b[[i]]
    if (in_str) {
      if (esc) {
        esc <- FALSE
      } else if (b == bslash_b) {
        esc <- TRUE
      } else if (b == quote_b) {
        in_str <- FALSE
      }
      i <- i + 1L
      next
    }
    if (b == quote_b) {
      in_str <- TRUE
      i <- i + 1L
      next
    }
    if (b == minus_b || (b >= zero_b && b <= nine_b)) {
      start <- i
      if (b == minus_b) i <- i + 1L
      d_start <- i
      while (i <= n && raw_b[[i]] >= zero_b && raw_b[[i]] <= nine_b) {
        i <- i + 1L
      }
      is_float <- i <= n && (raw_b[[i]] == dot_b || raw_b[[i]] == e_lo || raw_b[[i]] == e_hi)
      if (is_float) {
        if (i <= n && raw_b[[i]] == dot_b) {
          i <- i + 1L
          while (i <= n && raw_b[[i]] >= zero_b && raw_b[[i]] <= nine_b) i <- i + 1L
        }
        if (i <= n && (raw_b[[i]] == e_lo || raw_b[[i]] == e_hi)) {
          i <- i + 1L
          if (i <= n && (raw_b[[i]] == minus_b || raw_b[[i]] == plus_b)) i <- i + 1L
          while (i <= n && raw_b[[i]] >= zero_b && raw_b[[i]] <= nine_b) i <- i + 1L
        }
      } else if ((i - d_start) >= 10L) {
        tok <- rawToChar(raw_b[start:(i - 1L)])
        num_val <- suppressWarnings(as.numeric(tok))
        if (is.na(num_val) || num_val < -2147483647 || num_val > 2147483647) {
          if (start > last_emit) {
            out_parts[[length(out_parts) + 1L]] <- rawToChar(raw_b[last_emit:(start - 1L)])
          }
          out_parts[[length(out_parts) + 1L]] <- paste0('{"', marker, '":"', tok, '"}')
          last_emit <- i
          changed <- TRUE
        }
      }
      next
    }
    i <- i + 1L
  }
  if (!changed) return(NULL)
  if (last_emit <= n) {
    out_parts[[length(out_parts) + 1L]] <- rawToChar(raw_b[last_emit:n])
  }
  res <- paste(unlist(out_parts, use.names = FALSE), collapse = "")
  Encoding(res) <- "UTF-8"
  res
}

.bibr_restore_tagged_bigints <- function(x, marker) {
  if (!is.list(x)) return(x)
  nms <- names(x)
  if (!is.null(nms) && length(x) == 1L && identical(nms[[1L]], marker) &&
      is.character(x[[1L]]) && length(x[[1L]]) == 1L) {
    return(.bibr_int(x[[1L]]))
  }
  if (!length(x)) return(x)
  for (i in seq_along(x)) {
    el <- x[[i]]
    if (is.list(el)) {
      val <- .bibr_restore_tagged_bigints(el, marker)
      if (is.null(val)) x[i] <- list(NULL) else x[[i]] <- val
    }
  }
  x
}

.bibr_untag_bigints <- function(x) {
  if (inherits(x, "bibr_int")) return(as.numeric(unclass(x)))
  if (!is.list(x) || !length(x)) return(x)
  for (i in seq_along(x)) {
    el <- x[[i]]
    if (inherits(el, "bibr_int")) {
      x[[i]] <- as.numeric(unclass(el))
    } else if (is.list(el)) {
      val <- .bibr_untag_bigints(el)
      if (is.null(val)) x[i] <- list(NULL) else x[[i]] <- val
    }
  }
  x
}

.bibr_parse_json_strict <- function(text, label = "JSON", preserve_bigints = FALSE) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    stop("Malformed ", label, ": expected a single UTF-8 string", call. = FALSE)
  }
  if (grepl("(?<!\\\\)(?:\\\\\\\\)*\\\\u0000", text, perl = TRUE)) {
    stop("Unsupported NUL character (\\u0000) in ", label, call. = FALSE)
  }
  if (isTRUE(preserve_bigints) &&
      grepl("(?:^|[:,\\[\\s])-?[0-9]{10,}(?=[,\\]\\}\\s]|$)", text, perl = TRUE)) {
    marker <- "__bibr_bi__"
    while (grepl(marker, text, fixed = TRUE)) {
      marker <- paste0(marker, "x")
    }
    tagged <- .bibr_tag_bigints_in_json(text, marker)
    if (!is.null(tagged)) {
      parsed <- tryCatch(
        jsonlite::parse_json(tagged, simplifyVector = FALSE),
        error = \(e) stop("Malformed ", label, ": ", conditionMessage(e), call. = FALSE)
      )
      return(.bibr_restore_tagged_bigints(parsed, marker))
    }
  }
  tryCatch(
    jsonlite::parse_json(text, simplifyVector = FALSE),
    error = \(e) stop("Malformed ", label, ": ", conditionMessage(e), call. = FALSE)
  )
}

.bibr_raw_to_utf8_strict <- function(raw_bytes, label = "payload") {
  if (!length(raw_bytes)) return("")
  if (any(raw_bytes == as.raw(0x00))) {
    stop("Embedded NUL byte in UTF-8 ", label, call. = FALSE)
  }
  txt <- rawToChar(raw_bytes)
  Encoding(txt) <- "UTF-8"
  if (!isTRUE(validUTF8(txt))) {
    stop("Invalid UTF-8 in ", label, call. = FALSE)
  }
  txt
}


# ---- Low-level raw / hash / Zstd helpers ------------------------------------

.bibr_sha256_raw <- function(raw_bytes) {
  if (requireNamespace("digest", quietly = TRUE)) {
    h <- digest::digest(raw_bytes, algo = "sha256", serialize = FALSE)
    if (is.character(h) && length(h) == 1L && grepl("^[0-9a-f]{64}$", h)) {
      return(h)
    }
  }
  tmp <- tempfile(".bibr-sha-", fileext = ".bin")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(raw_bytes, tmp)
  h <- .sha256_file(tmp)
  if (!is.character(h) || length(h) != 1L || is.na(h) || !grepl("^[0-9a-f]{64}$", h)) {
    stop("SHA-256 hashing is unavailable; install the `digest` package or use R >= 4.5.0.",
         call. = FALSE)
  }
  h
}

.bibr_crc32_le_fallback <- function(raw_bytes) {
  # Pure-R IEEE 802.3 CRC-32 (reflected polynomial 0xEDB88320) using 16-bit
  # unsigned halves so arithmetic never overflows R's signed 32-bit integer.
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
        lo <- bitwXor(lo, 0x8320L)
        hi <- bitwXor(hi, 0xEDB8L)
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

.bibr_crc32_le_raw <- function(raw_bytes) {
  if (requireNamespace("digest", quietly = TRUE)) {
    hex <- digest::digest(raw_bytes, algo = "crc32", serialize = FALSE)
    b <- vapply(c(7L, 5L, 3L, 1L), \(pos) strtoi(substr(hex, pos, pos + 1L), 16L), integer(1))
    return(as.raw(b))
  }
  .bibr_crc32_le_fallback(raw_bytes)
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

.bibr_arrow_has_zstd <- function() {
  requireNamespace("arrow", quietly = TRUE) &&
    isTRUE(tryCatch(arrow::codec_is_available("zstd"), error = \(e) FALSE))
}

.bibr_decompress_zst_archive_pkg <- function(zst_bytes, limit, label) {
  tmp <- tempfile(".bibr-zst-", fileext = ".zst")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(zst_bytes, tmp)
  con <- archive::file_read(tmp, mode = "rb", filter = "zstd")
  open(con, "rb")
  on.exit(try(close(con), silent = TRUE), add = TRUE, after = FALSE)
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
  if (length(chunks)) do.call(c, chunks) else raw(0)
}

.bibr_decompress_zst_arrow_pkg <- function(zst_bytes, limit, label) {
  tmp <- tempfile(".bibr-zst-", fileext = ".zst")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(zst_bytes, tmp)
  stream <- arrow::CompressedInputStream$create(tmp, codec = "zstd")
  on.exit(try(stream$close(), silent = TRUE), add = TRUE, after = FALSE)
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
  if (length(chunks)) do.call(c, chunks) else raw(0)
}

.bibr_decompress_zst_cli <- function(zst_bytes, limit, label, zstd_bin) {
  tmp_in <- tempfile(".bibr-zst-", fileext = ".zst")
  on.exit(unlink(tmp_in), add = TRUE)
  writeBin(zst_bytes, tmp_in)
  cmd <- sprintf("%s -d -c -q %s", shQuote(zstd_bin), shQuote(tmp_in))
  pcon <- pipe(cmd, open = "rb")
  closed <- FALSE
  on.exit(if (!closed) try(close(pcon), silent = TRUE), add = TRUE, after = FALSE)
  chunks <- list()
  total <- 0
  repeat {
    ch <- readBin(pcon, what = "raw", n = 1048576L)
    if (!length(ch)) break
    total <- total + length(ch)
    if (total > limit) {
      try(close(pcon), silent = TRUE)
      closed <- TRUE
      stop("Archive ", label, " exceeded decompressed size limit (", limit, " bytes)",
           call. = FALSE)
    }
    chunks[[length(chunks) + 1L]] <- ch
  }
  rc <- close(pcon)
  closed <- TRUE
  if (!is.null(rc) && !identical(as.integer(rc), 0L)) {
    stop("Failed to decompress archive ", label, " with zstd (exit ", rc, ")", call. = FALSE)
  }
  if (length(chunks)) do.call(c, chunks) else raw(0)
}

.bibr_decompress_zst_raw <- function(zst_bytes,
                                     max_bytes = .bibr_archive_max_block,
                                     expected_raw_bytes = NULL,
                                     expected_raw_sha256 = NULL,
                                     label = "frame") {
  if (!is.raw(zst_bytes) || length(zst_bytes) < 4L ||
      !identical(zst_bytes[1:4], as.raw(c(0x28, 0xb5, 0x2f, 0xfd)))) {
    stop("Archive ", label, " is not a valid Zstandard frame", call. = FALSE)
  }
  exp_len <- if (!is.null(expected_raw_bytes)) {
    .bibr_strict_whole_num(expected_raw_bytes, paste0(label, " raw_bytes"),
                           min_val = 0, max_val = max_bytes)
  } else {
    NULL
  }
  limit <- if (is.null(exp_len)) as.numeric(max_bytes) else min(as.numeric(max_bytes), exp_len)

  # Exact empty RFC-8878 Zstd frames (libarchive raw detector rejects 0-byte frames)
  if (identical(zst_bytes, .bibr_zstd_empty_frame) ||
      identical(zst_bytes, .bibr_zstd_empty_frame_cksum)) {
    raw_out <- raw(0)
  } else if (requireNamespace("archive", quietly = TRUE)) {
    arch_res <- tryCatch(
      list(ok = TRUE, val = .bibr_decompress_zst_archive_pkg(zst_bytes, limit, label)),
      error = \(e) list(ok = FALSE, err = e)
    )
    if (isTRUE(arch_res$ok)) {
      raw_out <- arch_res$val
    } else if (grepl("unsupported|not supported|no such filter|unknown filter",
                     conditionMessage(arch_res$err), ignore.case = TRUE)) {
      if (.bibr_arrow_has_zstd()) {
        raw_out <- .bibr_decompress_zst_arrow_pkg(zst_bytes, limit, label)
      } else if (nzchar(Sys.which("zstd"))) {
        raw_out <- .bibr_decompress_zst_cli(zst_bytes, limit, label, Sys.which("zstd"))
      } else {
        stop(arch_res$err)
      }
    } else {
      stop(arch_res$err)
    }
  } else if (.bibr_arrow_has_zstd()) {
    raw_out <- .bibr_decompress_zst_arrow_pkg(zst_bytes, limit, label)
  } else {
    zstd_bin <- Sys.which("zstd")
    if (!nzchar(zstd_bin)) {
      stop("Reading .bibr archives requires the `archive` or `arrow` R package, ",
           "or a `zstd` command-line binary.", call. = FALSE)
    }
    raw_out <- .bibr_decompress_zst_cli(zst_bytes, limit, label, zstd_bin)
  }

  if (!is.null(exp_len) && length(raw_out) != exp_len) {
    stop("Archive ", label, " size mismatch: expected ", exp_len,
         " B, got ", length(raw_out), " B", call. = FALSE)
  }
  if (!is.null(expected_raw_sha256)) {
    exp_sha <- .bibr_strict_sha256_str(expected_raw_sha256, label)
    actual <- .bibr_sha256_raw(raw_out)
    if (!identical(actual, exp_sha)) {
      stop("Archive ", label, " SHA-256 mismatch: expected ", exp_sha,
           ", got ", actual, call. = FALSE)
    }
  }
  raw_out
}

.bibr_compress_zst_archive_pkg <- function(raw_bytes, level) {
  tmp <- tempfile(".bibr-zst-", fileext = ".zst")
  on.exit(unlink(tmp), add = TRUE)
  con <- archive::file_write(
    tmp,
    mode = "wb",
    filter = "zstd",
    options = paste0("zstd:compression-level=", level)
  )
  open(con, "wb")
  closed <- FALSE
  on.exit(if (!closed) try(close(con), silent = TRUE), add = TRUE, after = FALSE)
  writeBin(raw_bytes, con)
  close(con)
  closed <- TRUE
  sz <- file.info(tmp)$size
  if (is.na(sz) || sz <= 0) stop("archive::file_write produced empty output", call. = FALSE)
  readBin(tmp, what = "raw", n = as.integer(sz))
}

.bibr_compress_zst_arrow_pkg <- function(raw_bytes, level) {
  tmp <- tempfile(".bibr-zst-", fileext = ".zst")
  on.exit(unlink(tmp), add = TRUE)
  codec <- arrow::Codec$create("zstd", compression_level = level)
  stream <- arrow::CompressedOutputStream$create(tmp, codec = codec)
  closed <- FALSE
  on.exit(if (!closed) try(stream$close(), silent = TRUE), add = TRUE, after = FALSE)
  stream$write(raw_bytes)
  stream$close()
  closed <- TRUE
  sz <- file.info(tmp)$size
  if (is.na(sz) || sz <= 0) stop("arrow Zstd compression produced empty output", call. = FALSE)
  readBin(tmp, what = "raw", n = as.integer(sz))
}

.bibr_compress_zst_cli <- function(raw_bytes, level, zstd_bin) {
  tmp_in <- tempfile(".bibr-raw-", fileext = ".raw")
  tmp_out <- tempfile(".bibr-zst-", fileext = ".zst")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)
  writeBin(raw_bytes, tmp_in)
  args <- c("-q", "-f")
  if (level >= 20L) args <- c(args, "--ultra")
  args <- c(args, paste0("-", level), shQuote(tmp_in), "-o", shQuote(tmp_out))
  rc <- system2(zstd_bin, args, stdout = FALSE, stderr = FALSE)
  if (!identical(rc, 0L) || !file.exists(tmp_out)) {
    stop("Failed to compress payload with zstd (exit ", rc, ")", call. = FALSE)
  }
  sz <- file.info(tmp_out)$size
  readBin(tmp_out, what = "raw", n = as.integer(sz))
}

.bibr_compress_zst_raw <- function(raw_bytes, level = .bibr_archive_default_level) {
  level <- .bibr_strict_int(level, "compression_level", min_val = 1L, max_val = 22L)
  if (!length(raw_bytes)) {
    return(.bibr_zstd_empty_frame)
  }
  if (requireNamespace("archive", quietly = TRUE)) {
    res <- tryCatch(.bibr_compress_zst_archive_pkg(raw_bytes, level), error = \(e) NULL)
    if (!is.null(res)) return(res)
  }
  if (.bibr_arrow_has_zstd()) {
    return(.bibr_compress_zst_arrow_pkg(raw_bytes, level))
  }
  zstd_bin <- Sys.which("zstd")
  if (nzchar(zstd_bin)) {
    return(.bibr_compress_zst_cli(raw_bytes, level, zstd_bin))
  }
  stop("Writing .bibr archives requires the `archive` or `arrow` R package, ",
       "or a `zstd` command-line binary.", call. = FALSE)
}


# ---- Pure-R ZIP_STORED reader & streaming deterministic writer --------------

.bibr_validate_member_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name) ||
      startsWith(name, "/") || grepl("\\\\", name) ||
      any(strsplit(name, "/", fixed = TRUE)[[1L]] == "..") ||
      !grepl("^[a-zA-Z0-9._/-]+$", name)) {
    stop("Unsafe archive member name: ", name, call. = FALSE)
  }
}

.bibr_zip_index <- function(path) {
  if (!file.exists(path) || dir.exists(path)) {
    stop("No .bibr archive file at: ", path, call. = FALSE)
  }
  fsize <- file.info(path)$size
  if (is.na(fsize) || fsize < 22) {
    stop(basename(path), " is not a valid .bibr archive (too small)", call. = FALSE)
  }
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)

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

  disk_no <- .bibr_read_u16_le(tail_buf, eocd_pos + 4L)
  cd_disk <- .bibr_read_u16_le(tail_buf, eocd_pos + 6L)
  disk_entries <- .bibr_read_u16_le(tail_buf, eocd_pos + 8L)
  cd_entries <- .bibr_read_u16_le(tail_buf, eocd_pos + 10L)
  cd_size <- .bibr_read_u32_le(tail_buf, eocd_pos + 12L)
  cd_offset <- .bibr_read_u32_le(tail_buf, eocd_pos + 16L)

  is_z64 <- (disk_no == 65535L || cd_disk == 65535L || disk_entries == 65535L ||
             cd_entries == 65535L || cd_size == 4294967295 || cd_offset == 4294967295)
  if (!is_z64 && (disk_no != 0L || cd_disk != 0L || disk_entries != cd_entries)) {
    stop(basename(path), ": multi-disk ZIP archives are not supported", call. = FALSE)
  }

  if (is_z64) {
    if (eocd_pos < 21L ||
        !identical(tail_buf[(eocd_pos - 20L):(eocd_pos - 17L)], as.raw(c(0x50, 0x4b, 0x06, 0x07)))) {
      stop(basename(path), ": missing ZIP64 EOCD locator", call. = FALSE)
    }
    z64_off <- .bibr_read_u64_le(tail_buf, eocd_pos - 12L)
    if (z64_off + 56 > fsize) {
      stop(basename(path), ": invalid ZIP64 EOCD offset", call. = FALSE)
    }
    seek(con, where = z64_off, origin = "start")
    z64 <- readBin(con, what = "raw", n = 56L)
    if (length(z64) != 56L || !identical(z64[1:4], as.raw(c(0x50, 0x4b, 0x06, 0x06)))) {
      stop(basename(path), ": corrupt ZIP64 EOCD record", call. = FALSE)
    }
    z64_disk <- .bibr_read_u32_le(z64, 17L)
    z64_cd_disk <- .bibr_read_u32_le(z64, 21L)
    z64_disk_entries <- .bibr_read_u64_le(z64, 25L)
    cd_entries <- .bibr_read_u64_le(z64, 33L)
    cd_size <- .bibr_read_u64_le(z64, 41L)
    cd_offset <- .bibr_read_u64_le(z64, 49L)
    if (z64_disk != 0 || z64_cd_disk != 0 || z64_disk_entries != cd_entries) {
      stop(basename(path), ": multi-disk ZIP64 archives are not supported", call. = FALSE)
    }
  }

  if (cd_offset < 0 || cd_size < 0 || cd_offset + cd_size > fsize ||
      cd_size > .bibr_archive_max_index) {
    stop(basename(path), " has invalid ZIP central directory bounds", call. = FALSE)
  }
  seek(con, where = cd_offset, origin = "start")
  cd_buf <- if (cd_size > 0) readBin(con, what = "raw", n = as.integer(cd_size)) else raw(0)
  if (length(cd_buf) != cd_size) {
    stop(basename(path), ": truncated ZIP central directory", call. = FALSE)
  }

  entries <- list()
  seen_names <- new.env(hash = TRUE, parent = emptyenv())
  pos <- 1L
  cd_len <- length(cd_buf)
  while (pos <= cd_len) {
    if (pos + 45L > cd_len ||
        !identical(cd_buf[pos:(pos + 3L)], as.raw(c(0x50, 0x4b, 0x01, 0x02)))) {
      stop(basename(path), " has corrupt ZIP central directory entry", call. = FALSE)
    }
    flags <- .bibr_read_u16_le(cd_buf, pos + 8L)
    if (bitwAnd(flags, 1L) != 0L) {
      stop(basename(path), ": encrypted ZIP entries are not supported", call. = FALSE)
    }
    method <- .bibr_read_u16_le(cd_buf, pos + 10L)
    crc32 <- cd_buf[(pos + 16L):(pos + 19L)]
    comp_size <- .bibr_read_u32_le(cd_buf, pos + 20L)
    uncomp_size <- .bibr_read_u32_le(cd_buf, pos + 24L)
    name_len <- .bibr_read_u16_le(cd_buf, pos + 28L)
    extra_len <- .bibr_read_u16_le(cd_buf, pos + 30L)
    comment_len <- .bibr_read_u16_le(cd_buf, pos + 32L)
    lho <- .bibr_read_u32_le(cd_buf, pos + 42L)

    name_start <- pos + 46L
    name_end <- name_start + name_len - 1L
    next_pos <- name_end + 1L + extra_len + comment_len
    if (next_pos - 1L > cd_len) {
      stop(basename(path), ": truncated ZIP central directory entry", call. = FALSE)
    }
    name_raw <- if (name_len > 0L) cd_buf[name_start:name_end] else raw(0)
    if (any(name_raw == as.raw(0x00))) {
      stop(basename(path), ": NUL byte in ZIP member name", call. = FALSE)
    }
    name <- if (name_len > 0L) rawToChar(name_raw) else ""
    Encoding(name) <- "UTF-8"
    .bibr_validate_member_name(name)
    if (exists(name, envir = seen_names, inherits = FALSE)) {
      stop(basename(path), ": duplicate ZIP member '", name, "'", call. = FALSE)
    }
    assign(name, TRUE, envir = seen_names)

    if (extra_len >= 4L &&
        (uncomp_size == 4294967295 || comp_size == 4294967295 || lho == 4294967295)) {
      epos <- name_end + 1L
      eend <- epos + extra_len - 1L
      while (epos + 3L <= eend) {
        tag <- .bibr_read_u16_le(cd_buf, epos)
        elen <- .bibr_read_u16_le(cd_buf, epos + 2L)
        if (epos + 3L + elen > eend) {
          stop(basename(path), ": truncated ZIP extra field for '", name, "'", call. = FALSE)
        }
        if (tag == 1L) {
          dpos <- epos + 4L
          dend <- epos + 3L + elen
          if (uncomp_size == 4294967295) {
            if (dpos + 7L > dend) stop(basename(path), ": truncated ZIP64 uncomp_size", call. = FALSE)
            uncomp_size <- .bibr_read_u64_le(cd_buf, dpos)
            dpos <- dpos + 8L
          }
          if (comp_size == 4294967295) {
            if (dpos + 7L > dend) stop(basename(path), ": truncated ZIP64 comp_size", call. = FALSE)
            comp_size <- .bibr_read_u64_le(cd_buf, dpos)
            dpos <- dpos + 8L
          }
          if (lho == 4294967295) {
            if (dpos + 7L > dend) stop(basename(path), ": truncated ZIP64 offset", call. = FALSE)
            lho <- .bibr_read_u64_le(cd_buf, dpos)
          }
          break
        }
        epos <- epos + 4L + elen
      }
    }

    if (lho < 0 || lho + 30 + name_len + comp_size > cd_offset) {
      stop(basename(path), ": ZIP member '", name, "' extends past central directory", call. = FALSE)
    }

    entries[[length(entries) + 1L]] <- list(
      name = name,
      flags = flags,
      method = method,
      crc32 = crc32,
      comp_size = comp_size,
      uncomp_size = uncomp_size,
      lho = lho,
      cd_offset = cd_offset
    )
    pos <- next_pos
  }

  if (length(entries) != cd_entries) {
    stop(basename(path), ": ZIP central directory entry count mismatch (expected ",
         cd_entries, ", got ", length(entries), ")", call. = FALSE)
  }

  # Reject overlapping local headers/payloads using actual local extra-field lengths
  if (length(entries) > 1L) {
    starts <- vapply(entries, \(e) e$lho, numeric(1))
    ord <- order(starts)
    prev_end <- 0
    for (idx in ord) {
      e <- entries[[idx]]
      if (e$lho < prev_end) {
        stop(basename(path), ": overlapping ZIP entries detected at '", e$name, "'", call. = FALSE)
      }
      seek(con, where = e$lho, origin = "start")
      lh30 <- readBin(con, what = "raw", n = 30L)
      if (length(lh30) != 30L || !identical(lh30[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
        stop(basename(path), ": corrupt ZIP local header at '", e$name, "'", call. = FALSE)
      }
      le_len <- .bibr_read_u16_le(lh30, 29L)
      entry_end <- e$lho + 30 + nchar(enc2utf8(e$name), type = "bytes") + le_len + e$comp_size
      if (entry_end > cd_offset) {
        stop(basename(path), ": ZIP member '", e$name, "' extends past central directory", call. = FALSE)
      }
      prev_end <- entry_end
    }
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
  l_flags <- .bibr_read_u16_le(lh, 7L)
  l_method <- .bibr_read_u16_le(lh, 9L)
  if (bitwAnd(l_flags, 1L) != 0L || !identical(l_method, 0L) || !identical(l_flags, entry$flags)) {
    stop("ZIP local header flags/method mismatch for '", name, "'", call. = FALSE)
  }
  if (bitwAnd(l_flags, 8L) == 0L) {
    l_crc <- lh[15:18]
    l_comp <- .bibr_read_u32_le(lh, 19L)
    l_uncomp <- .bibr_read_u32_le(lh, 23L)
    if (!identical(l_crc, entry$crc32)) {
      stop("ZIP local header CRC-32 mismatch for '", name, "'", call. = FALSE)
    }
    if ((l_comp != 4294967295 && l_comp != entry$comp_size) ||
        (l_uncomp != 4294967295 && l_uncomp != entry$uncomp_size)) {
      stop("ZIP local header size mismatch for '", name, "'", call. = FALSE)
    }
  }
  ln_len <- .bibr_read_u16_le(lh, 27L)
  le_len <- .bibr_read_u16_le(lh, 29L)
  expected_name_raw <- charToRaw(enc2utf8(name))
  if (!identical(ln_len, length(expected_name_raw))) {
    stop("ZIP local filename length mismatch for '", name, "'", call. = FALSE)
  }
  lname_raw <- readBin(con, what = "raw", n = ln_len)
  if (!identical(lname_raw, expected_name_raw)) {
    stop("ZIP local filename mismatch for '", name, "'", call. = FALSE)
  }
  data_off <- entry$lho + 30 + ln_len + le_len
  if (data_off + entry$uncomp_size > entry$cd_offset) {
    stop("Archive member '", name, "' data extends past central directory", call. = FALSE)
  }
  if (entry$uncomp_size == 0) {
    data <- raw(0)
  } else {
    seek(con, where = data_off, origin = "start")
    data <- readBin(con, what = "raw", n = as.integer(entry$uncomp_size))
    if (length(data) != entry$uncomp_size) {
      stop("Truncated archive member '", name, "'", call. = FALSE)
    }
  }
  actual_crc <- .bibr_crc32_le_raw(data)
  if (!identical(actual_crc, entry$crc32)) {
    stop("CRC-32 mismatch for archive member '", name, "'", call. = FALSE)
  }
  data
}

# Streaming deterministic ZIP_STORED writer (writes each member directly to disk)
.bibr_zip_stream_open <- function(out_path) {
  if (dir.exists(out_path)) {
    stop("Output archive path is an existing directory: ", out_path, call. = FALSE)
  }
  parent <- dirname(out_path)
  dir.create(parent, showWarnings = FALSE, recursive = TRUE)
  tmp_path <- tempfile(".bibr-", tmpdir = parent, fileext = ".tmp")
  con <- file(tmp_path, "wb")
  st <- new.env(parent = emptyenv())
  st$out_path <- out_path
  st$tmp_path <- tmp_path
  st$con <- con
  st$closed <- FALSE
  st$offset <- 0
  st$cd_records <- list()
  st$dos_time <- as.raw(c(0x00, 0x00))
  st$dos_date <- as.raw(c(0x21, 0x5c)) # 2026-01-01
  st$unix_attr <- .bibr_u32_le(420 * 65536) # 0o644 << 16
  st
}

.bibr_zip_stream_add <- function(st, name, data) {
  .bibr_validate_member_name(name)
  # 65535 (0xFFFF) is the ZIP64 sentinel, so ZIP32 safely holds at most 65534 members
  if (length(st$cd_records) >= 65534L) {
    stop("ZIP32 archive limit exceeded (> 65534 members); use shard_size for large corpora",
         call. = FALSE)
  }
  name_raw <- charToRaw(enc2utf8(name))
  sz <- as.numeric(length(data))
  lh_len <- 30 + length(name_raw)
  if (sz >= 4294967295 || st$offset >= 4294967295 || (st$offset + lh_len + sz) >= 4294967295) {
    stop("Pure-R ZIP_STORED writer supports archives up to 4 GiB; use shard_size for larger corpora",
         call. = FALSE)
  }
  crc <- .bibr_crc32_le_raw(data)
  sz_le <- .bibr_u32_le(sz)
  nlen_le <- .bibr_u16_le(length(name_raw))

  lh <- c(
    as.raw(c(0x50, 0x4b, 0x03, 0x04)),
    as.raw(c(0x14, 0x00)),
    as.raw(c(0x00, 0x08)),
    as.raw(c(0x00, 0x00)),
    st$dos_time, st$dos_date,
    crc, sz_le, sz_le,
    nlen_le, as.raw(c(0x00, 0x00)),
    name_raw
  )
  writeBin(lh, st$con)
  if (sz > 0) writeBin(data, st$con)

  st$cd_records[[length(st$cd_records) + 1L]] <- c(
    as.raw(c(0x50, 0x4b, 0x01, 0x02)),
    as.raw(c(0x14, 0x03)),
    as.raw(c(0x14, 0x00)),
    as.raw(c(0x00, 0x08)),
    as.raw(c(0x00, 0x00)),
    st$dos_time, st$dos_date,
    crc, sz_le, sz_le,
    nlen_le,
    as.raw(c(0x00, 0x00)),
    as.raw(c(0x00, 0x00)),
    as.raw(c(0x00, 0x00)),
    as.raw(c(0x00, 0x00)),
    st$unix_attr,
    .bibr_u32_le(st$offset),
    name_raw
  )
  st$offset <- st$offset + lh_len + sz
  invisible(NULL)
}

.bibr_zip_stream_abort <- function(st) {
  if (!st$closed) {
    try(close(st$con), silent = TRUE)
    st$closed <- TRUE
  }
  if (file.exists(st$tmp_path)) unlink(st$tmp_path)
  invisible(NULL)
}

.bibr_zip_stream_close <- function(st) {
  cd_offset <- st$offset
  n_entries <- length(st$cd_records)
  if (n_entries >= 65535L || cd_offset >= 4294967295) {
    stop("Pure-R ZIP_STORED writer exceeded ZIP32 limits; use shard_size", call. = FALSE)
  }
  cd_size <- sum(vapply(st$cd_records, length, integer(1)))
  if (cd_size >= 4294967295 || (cd_offset + cd_size + 22) >= 4294967295) {
    stop("Pure-R ZIP_STORED writer exceeded 4 GiB archive size limit; use shard_size",
         call. = FALSE)
  }
  for (rec in st$cd_records) {
    writeBin(rec, st$con)
  }
  eocd <- c(
    as.raw(c(0x50, 0x4b, 0x05, 0x06)),
    as.raw(c(0x00, 0x00)),
    as.raw(c(0x00, 0x00)),
    .bibr_u16_le(n_entries),
    .bibr_u16_le(n_entries),
    .bibr_u32_le(cd_size),
    .bibr_u32_le(cd_offset),
    as.raw(c(0x00, 0x00))
  )
  writeBin(eocd, st$con)
  close(st$con)
  st$closed <- TRUE

  expected_size <- cd_offset + cd_size + 22
  actual_size <- file.info(st$tmp_path)$size
  if (is.na(actual_size) || actual_size != expected_size) {
    unlink(st$tmp_path)
    stop("Short write while creating archive ", st$out_path, call. = FALSE)
  }
  if (!file.rename(st$tmp_path, st$out_path)) {
    unlink(st$tmp_path)
    stop("Failed to publish archive atomically to ", st$out_path, call. = FALSE)
  }
  invisible(st$out_path)
}


# ---- Vectorized Canonical JSON & dual digests (Python-exact on all CPUs) ----

.bibr_format_double_exact <- function(val) {
  neg <- val < 0
  av <- abs(val)
  e25 <- sprintf("%.25e", av)
  parts <- strsplit(e25, "e", fixed = TRUE)[[1L]]
  mant26 <- sub(".", "", parts[[1L]], fixed = TRUE)
  exp_val <- as.integer(parts[[2L]])
  e16 <- sprintf("%.16e", av)
  p16 <- strsplit(e16, "e", fixed = TRUE)[[1L]]
  mant17 <- sub(".", "", p16[[1L]], fixed = TRUE)
  exp17 <- as.integer(p16[[2L]])

  inc_dec <- function(ds) {
    digs <- as.integer(strsplit(ds, "")[[1L]])
    carry <- 1L
    for (j in length(digs):1L) {
      s <- digs[[j]] + carry
      if (s == 10L) {
        digs[[j]] <- 0L
        carry <- 1L
      } else {
        digs[[j]] <- s
        carry <- 0L
        break
      }
    }
    if (carry == 1L) c(1L, digs) else digs
  }

  fmt_digits <- function(digs_str, e_adj) {
    d_trim <- sub("0+$", "", digs_str)
    if (!nzchar(d_trim)) d_trim <- "0"
    sign_p <- if (neg) "-" else ""
    if (e_adj >= -4L && e_adj < 16L) {
      if (e_adj < 0L) {
        paste0(sign_p, "0.", strrep("0", -e_adj - 1L), d_trim)
      } else {
        k <- nchar(d_trim)
        if (k <= e_adj + 1L) {
          paste0(sign_p, d_trim, strrep("0", e_adj + 1L - k), ".0")
        } else {
          paste0(sign_p, substr(d_trim, 1L, e_adj + 1L), ".", substr(d_trim, e_adj + 2L, k))
        }
      }
    } else {
      e_str <- sprintf("%+03d", e_adj)
      if (nchar(d_trim) == 1L) {
        paste0(sign_p, d_trim, "e", e_str)
      } else {
        paste0(sign_p, substr(d_trim, 1L, 1L), ".", substr(d_trim, 2L, nchar(d_trim)), "e", e_str)
      }
    }
  }

  for (sig in c(15L, 16L)) {
    m_lo <- substr(mant26, 1L, sig)
    cand_lo <- fmt_digits(m_lo, exp_val)
    inc <- inc_dec(m_lo)
    if (length(inc) > sig) {
      cand_hi <- fmt_digits(paste(inc[seq_len(sig)], collapse = ""), exp_val + 1L)
    } else {
      cand_hi <- fmt_digits(paste(inc, collapse = ""), exp_val)
    }
    parsed <- jsonlite::parse_json(paste0("[", cand_lo, ",", cand_hi, "]"), simplifyVector = FALSE)
    lo_ok <- identical(parsed[[1L]], val)
    hi_ok <- identical(parsed[[2L]], val)
    if (lo_ok && !hi_ok) return(cand_lo)
    if (hi_ok && !lo_ok) return(cand_hi)
    if (lo_ok && hi_ok) {
      rem <- substr(mant26, sig + 1L, nchar(mant26))
      mid <- paste0("5", strrep("0", nchar(rem) - 1L))
      if (rem < mid) return(cand_lo)
      if (rem > mid) return(cand_hi)
      last_d <- as.integer(substr(m_lo, sig, sig))
      return(if (last_d %% 2L == 0L) cand_lo else cand_hi)
    }
  }
  fmt_digits(mant17, exp17)
}

.bibr_format_doubles_canonical <- function(v) {
  if (any(is.nan(v) | is.infinite(v))) {
    stop("Canonical JSON does not allow NaN or Inf", call. = FALSE)
  }
  n <- length(v)
  out <- character(n)
  is_na <- is.na(v)
  if (any(is_na)) out[is_na] <- "null"
  ok <- which(!is_na)
  if (!length(ok)) return(out)

  vo <- v[ok]
  so <- character(length(vo))
  is_z <- vo == 0
  if (any(is_z)) so[is_z] <- ifelse(1 / vo[is_z] < 0, "-0.0", "0.0")
  nz <- which(!is_z)
  if (length(nz)) {
    vn <- vo[nz]
    sn <- character(length(vn))
    av <- abs(vn)

    sub_i <- which(av < 2.2250738585072014e-308)
    if (length(sub_i)) {
      for (k in sub_i) {
        val <- vn[[k]]
        got <- .bibr_format_double_exact(val)
        for (d in 1:14) {
          cand <- sprintf(paste0("%.", d, "g"), val)
          if (identical(jsonlite::parse_json(paste0("[", cand, "]"), simplifyVector = FALSE)[[1L]], val)) {
            got <- cand
            break
          }
        }
        sn[[k]] <- got
      }
    }

    norm_i <- which(av >= 2.2250738585072014e-308)
    if (length(norm_i)) {
      rv <- vn[norm_i]
      big_m <- abs(rv) >= 1e16
      rs <- character(length(rv))
      if (any(big_m)) {
        bs <- sprintf("%.14e", rv[big_m])
        bs <- sub("(\\.[0-9]*?[1-9])0+e", "\\1e", bs, perl = TRUE)
        bs <- sub("\\.0+e", "e", bs, perl = TRUE)
        rs[big_m] <- bs
      }
      if (any(!big_m)) {
        rs_s <- sprintf("%.15g", rv[!big_m])
        w15 <- abs(rv[!big_m]) >= 1e15 & rv[!big_m] == trunc(rv[!big_m])
        if (any(w15)) rs_s[w15] <- sprintf("%.1f", rv[!big_m][w15])
        no_dot <- !grepl("[.eE]", rs_s)
        if (any(no_dot)) rs_s[no_dot] <- paste0(rs_s[no_dot], ".0")
        rs[!big_m] <- rs_s
      }
      back <- unlist(jsonlite::parse_json(paste0("[", paste(rs, collapse = ","), "]"),
                                          simplifyVector = FALSE))
      bad <- which(back != rv)
      for (b in bad) {
        rs[[b]] <- .bibr_format_double_exact(rv[[b]])
      }
      sn[norm_i] <- rs
    }
    so[nz] <- sn
  }
  out[ok] <- so
  out
}

.bibr_json_escape_one <- function(s) {
  s <- enc2utf8(s)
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

.bibr_json_escape_vec <- function(s) {
  s <- enc2utf8(s)
  out <- character(length(s))
  is_na <- is.na(s)
  if (any(is_na)) out[is_na] <- "null"
  ok <- which(!is_na)
  if (!length(ok)) return(out)
  so <- s[ok]
  needs <- grepl('["\\\\\x01-\x1f]', so, perl = TRUE)
  res <- paste0('"', so, '"')
  if (any(needs)) {
    res[needs] <- vapply(so[needs], .bibr_json_escape_one, character(1), USE.NAMES = FALSE)
  }
  out[ok] <- res
  out
}

.bibr_json_encode_str <- function(x, sort_keys = TRUE) {
  if (is.null(x)) return("null")
  if (inherits(x, "bibr_int")) return(unclass(x))
  if (is.list(x)) {
    if (is.data.frame(x)) {
      stop("Cannot encode data.frame directly in Codec v1; convert to list of row lists (simplifyVector = FALSE)",
           call. = FALSE)
    }
    n <- length(x)
    nms <- names(x)
    if (n == 0L) return(if (!is.null(nms)) "{}" else "[]")

    ty <- vapply(x, typeof, character(1), USE.NAMES = FALSE)
    one <- lengths(x, use.names = FALSE) == 1L
    is_plain <- vapply(x, \(el) is.null(attr(el, "class")), logical(1), USE.NAMES = FALSE)
    out <- character(n)
    out[ty == "NULL"] <- "null"

    i_chr <- ty == "character" & one & is_plain
    if (any(i_chr)) out[i_chr] <- .bibr_json_escape_vec(unlist(x[i_chr], use.names = FALSE))

    i_int <- ty == "integer" & one & is_plain
    if (any(i_int)) {
      iv <- unlist(x[i_int], use.names = FALSE)
      out[i_int] <- ifelse(is.na(iv), "null", as.character(iv))
    }

    i_dbl <- ty == "double" & one & is_plain
    if (any(i_dbl)) out[i_dbl] <- .bibr_format_doubles_canonical(unlist(x[i_dbl], use.names = FALSE))

    i_lgl <- ty == "logical" & one & is_plain
    if (any(i_lgl)) {
      lv <- unlist(x[i_lgl], use.names = FALSE)
      out[i_lgl] <- ifelse(is.na(lv), "null", ifelse(lv, "true", "false"))
    }

    rest <- which(!(i_chr | i_int | i_dbl | i_lgl | ty == "NULL"))
    for (q in rest) {
      out[[q]] <- .bibr_json_encode_str(x[[q]], sort_keys = sort_keys)
    }

    if (is.null(nms)) {
      return(paste0("[", paste(out, collapse = ","), "]"))
    }
    keys_esc <- .bibr_json_escape_vec(nms)
    pairs <- paste0(keys_esc, ":", out)
    if (isTRUE(sort_keys)) {
      ord <- order(enc2utf8(nms), method = "radix")
      pairs <- pairs[ord]
    }
    return(paste0("{", paste(pairs, collapse = ","), "}"))
  }

  if (inherits(x, "AsIs") || length(x) != 1L) {
    if (!length(x)) return("[]")
    return(.bibr_json_encode_str(as.list(unclass(x)), sort_keys = sort_keys))
  }
  if (is.double(x)) return(.bibr_format_doubles_canonical(x))
  if (is.na(x)) return("null")
  if (is.logical(x)) return(if (isTRUE(x)) "true" else "false")
  if (is.integer(x)) return(as.character(x))
  if (is.character(x)) return(.bibr_json_escape_vec(x))
  stop("Unsupported value in JSON encoder: ", typeof(x), call. = FALSE)
}

.bibr_canonical_json_str <- function(x) {
  .bibr_json_encode_str(x, sort_keys = TRUE)
}

.bibr_compact_json_str <- function(x) {
  .bibr_json_encode_str(x, sort_keys = FALSE)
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
        if (!is.list(v) && !inherits(v, "bibr_int") && length(v) == 1L && is.na(v) && !is.nan(v)) next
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
  variant <- .bibr_strict_int(variant, "dhtml variant", min_val = 0L, max_val = 2L)
  row_html <- function(cells, tag) {
    if (!length(cells)) return("<tr></tr>")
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
  body <- paste(vapply(contents, \(r) row_html(r, "td"), character(1)), collapse = "")
  paste0("<table>", body, "</table>")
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
  if (inherits(a, "bibr_int") || inherits(b, "bibr_int")) {
    return(inherits(a, "bibr_int") && inherits(b, "bibr_int") && identical(unclass(a), unclass(b)))
  }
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
  if (inherits(v, "bibr_int")) return(paste0("I:", unclass(v)))
  if (is.logical(v) && length(v) == 1L && !is.na(v)) return(if (v) "B:1" else "B:0")
  if (is.integer(v) && length(v) == 1L && !is.na(v)) return(paste0("I:", v))
  if (is.character(v) && length(v) == 1L && !is.na(v)) return(paste0("S:", v))
  if (is.double(v) && length(v) == 1L && is.finite(v)) {
    return(paste0("D:", .bibr_format_doubles_canonical(v)))
  }
  NULL
}

.bibr_validate_index_list <- function(idx_list, n, label, require_unique = TRUE) {
  if (!is.list(idx_list) || !is.null(names(idx_list))) {
    stop("Invalid ", label, ": expected an array of integer indices", call. = FALSE)
  }
  m <- length(idx_list)
  if (m == 0L) return(integer(0))
  if (require_unique && m > n) {
    stop("Invalid ", label, ": index count (", m, ") exceeds row count (", n, ")", call. = FALSE)
  }
  out <- integer(m)
  seen <- if (isTRUE(require_unique)) logical(n) else NULL
  for (k in seq_len(m)) {
    idx <- .bibr_strict_int(idx_list[[k]], label, min_val = 0L, max_val = n - 1L)
    pos <- idx + 1L
    if (isTRUE(require_unique)) {
      if (seen[[pos]]) stop("Duplicate index ", idx, " in ", label, call. = FALSE)
      seen[[pos]] <- TRUE
    }
    out[[k]] <- pos
  }
  out
}

.bibr_encode_value_list <- function(vals) {
  n <- length(vals)
  if (n == 0L) return(list("v", list()))
  first <- vals[[1L]]
  if (n == 1L || all(vapply(vals[-1L], \(v) .bibr_exact_eq(v, first), logical(1)))) {
    return(list("c", first))
  }
  if (n >= 2L && is.integer(first) && length(first) == 1L && !is.na(first) &&
      (as.numeric(first) + n - 1) <= 2147483647) {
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
  if (!is.list(spec) || !is.null(names(spec)) || length(spec) < 2L) {
    stop("Malformed column encoding specification", call. = FALSE)
  }
  tag <- spec[[1L]]
  if (identical(tag, "v")) {
    vals <- spec[[2L]]
    if (!is.list(vals) || !is.null(names(vals)) || length(vals) != n) {
      stop("Column length mismatch: expected ", n, ", got ", length(vals), call. = FALSE)
    }
    return(vals)
  }
  if (identical(tag, "c")) {
    val <- spec[[2L]]
    if (is.null(val)) return(vector("list", n))
    return(rep(list(val), n))
  }
  if (identical(tag, "seq")) {
    start_num <- .bibr_strict_whole_num(spec[[2L]], "seq start")
    if (n == 0L) return(list())
    end_num <- start_num + (n - 1)
    if (start_num >= -2147483647 && end_num <= 2147483647) {
      return(as.list(seq.int(as.integer(start_num), as.integer(end_num))))
    }
    if (abs(start_num) > 9007199254740991 || abs(end_num) > 9007199254740991) {
      stop("seq range exceeds exact 53-bit integer precision", call. = FALSE)
    }
    return(lapply(seq.int(0L, n - 1L), \(k) .bibr_int(start_num + k)))
  }
  if (identical(tag, "sp")) {
    if (length(spec) < 4L) stop("Malformed sparse column encoding", call. = FALSE)
    default_val <- spec[[2L]]
    positions <- .bibr_validate_index_list(spec[[3L]], n, "sparse column indices",
                                           require_unique = TRUE)
    overrides <- spec[[4L]]
    if (!is.list(overrides) || !is.null(names(overrides)) ||
        length(positions) != length(overrides)) {
      stop("Sparse column index/value length mismatch", call. = FALSE)
    }
    out <- if (is.null(default_val)) vector("list", n) else rep(list(default_val), n)
    for (k in seq_along(positions)) {
      pos <- positions[[k]]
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
    matched_mask <- logical(n)
    remaining <- list()
    for (i in seq_len(n)) {
      fmt <- rows[[i]][["formatted"]]
      txt <- rows[[i]][["text"]]
      if (is.character(fmt) && length(fmt) == 1L && !is.na(fmt) &&
          is.character(txt) && length(txt) == 1L && !is.na(txt) &&
          identical(.bibr_strip_inline_markup(fmt), txt)) {
        matched_mask[[i]] <- TRUE
      } else {
        remaining[length(remaining) + 1L] <- list(txt)
      }
    }
    if (any(matched_mask)) {
      idx_enc <- if (all(matched_mask)) TRUE else as.list(as.integer(which(matched_mask) - 1L))
      return(list("dfmt", "formatted", idx_enc, remaining))
    }
    return(NULL)
  }

  if (table_name %in% c("figure", "table", "supplement") && identical(col_name, "caption") &&
      all(vapply(rows, \(r) "text_id" %in% names(r), logical(1)))) {
    matched_mask <- logical(n)
    remaining <- list()
    for (i in seq_len(n)) {
      tid <- rows[[i]][["text_id"]]
      cap <- rows[[i]][["caption"]]
      key <- if (is.integer(tid) && length(tid) == 1L && !is.na(tid)) as.character(tid) else NULL
      if (!is.null(key) && exists(key, envir = text_by_id, inherits = FALSE) &&
          is.character(cap) && length(cap) == 1L && !is.na(cap) &&
          identical(get(key, envir = text_by_id, inherits = FALSE), cap)) {
        matched_mask[[i]] <- TRUE
      } else {
        remaining[length(remaining) + 1L] <- list(cap)
      }
    }
    if (any(matched_mask)) {
      idx_enc <- if (all(matched_mask)) TRUE else as.list(as.integer(which(matched_mask) - 1L))
      return(list("dref", "text_id", idx_enc, remaining))
    }
    return(NULL)
  }

  is_slice_col <- (identical(table_name, "xref") && identical(col_name, "contents")) ||
    (identical(table_name, "stat") && identical(col_name, "verbatim")) ||
    (identical(table_name, "url") && identical(col_name, "link_text"))
  if (is_slice_col &&
      all(vapply(rows, \(r) all(c("text_id", "start", "end") %in% names(r)), logical(1)))) {
    matched_mask <- logical(n)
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
          matched_mask[[i]] <- TRUE
          next
        }
      }
      remaining[length(remaining) + 1L] <- list(val)
    }
    if (any(matched_mask)) {
      idx_enc <- if (all(matched_mask)) TRUE else as.list(as.integer(which(matched_mask) - 1L))
      return(list("dslice", "text_id", "start", "end", idx_enc, remaining))
    }
    return(NULL)
  }

  if (identical(table_name, "table") && identical(col_name, "html") &&
      all(vapply(rows, \(r) "contents" %in% names(r), logical(1)))) {
    matched_mask <- logical(n)
    variants <- list()
    remaining <- list()
    for (i in seq_len(n)) {
      v <- .bibr_match_canonical_table_html(rows[[i]][["html"]], rows[[i]][["contents"]])
      if (!is.null(v)) {
        matched_mask[[i]] <- TRUE
        variants[[length(variants) + 1L]] <- v
      } else {
        remaining[length(remaining) + 1L] <- list(rows[[i]][["html"]])
      }
    }
    if (any(matched_mask)) {
      idx_enc <- if (all(matched_mask)) TRUE else as.list(as.integer(which(matched_mask) - 1L))
      return(list("dhtml", "contents", idx_enc, .bibr_encode_value_list(variants), remaining))
    }
    return(NULL)
  }

  NULL
}

.bibr_encode_table <- function(rows, table_name, text_by_id) {
  if (!is.list(rows) || is.data.frame(rows) || !is.null(names(rows)) || !length(rows)) return(NULL)
  if (!all(vapply(rows, \(r) is.list(r) && !is.data.frame(r) && !is.null(names(r)), logical(1)))) {
    return(NULL)
  }

  keys <- character(0)
  seen_k <- new.env(hash = TRUE, parent = emptyenv())
  for (r in rows) {
    for (nm in names(r)) {
      if (!exists(nm, envir = seen_k, inherits = FALSE)) {
        assign(nm, TRUE, envir = seen_k)
        keys <- c(keys, nm)
      }
    }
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

.bibr_decode_matched_mask <- function(idx_enc, n, label) {
  if (isTRUE(idx_enc)) return(rep(TRUE, n))
  positions <- .bibr_validate_index_list(idx_enc, n, label, require_unique = TRUE)
  m <- logical(n)
  if (length(positions)) m[positions] <- TRUE
  m
}

.bibr_json_size_est <- function(x) {
  if (is.null(x)) return(4)
  if (inherits(x, "bibr_int")) return(nchar(unclass(x), type = "bytes"))
  if (is.list(x)) {
    nm <- names(x)
    s <- 2 + if (is.null(nm)) 0 else sum(nchar(nm, type = "bytes")) + 4 * length(nm)
    for (v in x) s <- s + .bibr_json_size_est(v) + 1
    return(s)
  }
  sum(nchar(as.character(x), type = "bytes")) + 2
}

.bibr_charge_bytes <- function(budget, bytes) {
  if (is.null(budget)) return(invisible(NULL))
  budget$bytes <- budget$bytes + as.numeric(bytes)
  if (budget$bytes > budget$max_bytes) {
    stop("Archive paper expands to more than ", budget$max_bytes, " bytes", call. = FALSE)
  }
  invisible(NULL)
}

.bibr_charge_col_spec <- function(budget, spec, n) {
  if (is.null(budget) || !is.list(spec) || length(spec) < 2L) return(invisible(NULL))
  if (spec[[1L]] %in% c("c", "sp")) {
    .bibr_charge_bytes(budget, as.numeric(n) * .bibr_json_size_est(spec[[2L]]))
  } else if (identical(spec[[1L]], "seq")) {
    .bibr_charge_bytes(budget, as.numeric(n) * 8)
  }
  invisible(NULL)
}

.bibr_decode_table <- function(spec, text_by_id, budget = NULL) {
  if (!is.list(spec) || is.null(names(spec))) {
    stop("Malformed columnar table specification", call. = FALSE)
  }
  marker <- .bibr_strict_int(spec[["$c"]], "columnar marker", min_val = 1L, max_val = 1L)
  n <- .bibr_strict_int(spec[["n"]], "columnar row count",
                        min_val = 0L, max_val = .bibr_archive_max_table_rows)
  raw_keys <- spec[["k"]]
  if (!is.list(raw_keys) || !is.null(names(raw_keys))) {
    stop("Invalid columnar key list", call. = FALSE)
  }
  keys <- if (length(raw_keys)) {
    vapply(raw_keys, \(k) .bibr_strict_nonempty_str(k, "column key"), character(1))
  } else {
    character(0)
  }
  if (anyDuplicated(keys)) {
    stop("Duplicate column key in columnar table", call. = FALSE)
  }
  cols <- spec[["d"]]
  if (!is.list(cols) || is.null(names(cols))) {
    stop("Invalid columnar data object", call. = FALSE)
  }

  # Enforce total decoded cell budget before allocating (defends against tiny bomb payloads)
  cells <- as.numeric(n) * max(1, as.numeric(length(keys)))
  if (cells > .bibr_archive_max_table_cells) {
    stop("Columnar table exceeds decoded cell limit (", .bibr_archive_max_table_cells, ")",
         call. = FALSE)
  }
  if (!is.null(budget)) {
    budget$cells <- budget$cells + cells
    if (budget$cells > budget$max_cells) {
      stop("Archive paper exceeds total decoded cell budget (", budget$max_cells, ")",
           call. = FALSE)
    }
  }

  .bibr_charge_bytes(budget, as.numeric(n) * (2 + sum(nchar(keys, type = "bytes") + 5)))
  if (n == 0L) return(list())
  if (!length(keys)) {
    empty_obj <- structure(list(), names = character(0))
    return(rep(list(empty_obj), n))
  }

  decoded_cols <- stats::setNames(vector("list", length(keys)), keys)
  present_masks <- list()
  deferred <- character(0)

  for (k in keys) {
    if (!k %in% names(cols)) {
      stop("Columnar table is missing column '", k, "'", call. = FALSE)
    }
    col_spec <- cols[[k]]
    if (!is.list(col_spec) || !is.null(names(col_spec)) || !length(col_spec)) {
      stop("Malformed column spec for '", k, "'", call. = FALSE)
    }
    tag <- col_spec[[1L]]
    if (tag %in% c("dfmt", "dref", "dslice", "dhtml")) {
      deferred <- c(deferred, k)
    } else if (identical(tag, "opt")) {
      if (length(col_spec) < 3L) stop("Malformed opt column '", k, "'", call. = FALSE)
      positions <- .bibr_validate_index_list(col_spec[[2L]], n, paste0("opt indices for ", k),
                                             require_unique = TRUE)
      .bibr_charge_col_spec(budget, col_spec[[3L]], length(positions))
      p_vals <- .bibr_decode_value_list(col_spec[[3L]], length(positions))
      col_arr <- vector("list", n)
      for (m in seq_along(positions)) {
        val <- p_vals[[m]]
        if (!is.null(val)) col_arr[[positions[[m]]]] <- val
      }
      decoded_cols[[k]] <- col_arr
      mask <- logical(n)
      if (length(positions)) mask[positions] <- TRUE
      present_masks[[k]] <- mask
    } else {
      .bibr_charge_col_spec(budget, col_spec, n)
      decoded_cols[[k]] <- .bibr_decode_value_list(col_spec, n)
    }
  }

  for (k in deferred) {
    col_spec <- cols[[k]]
    tag <- col_spec[[1L]]
    if (identical(tag, "dfmt")) {
      if (length(col_spec) < 4L) stop("Malformed dfmt column '", k, "'", call. = FALSE)
      src_col <- .bibr_strict_nonempty_str(col_spec[[2L]], "dfmt source column")
      if (!src_col %in% names(decoded_cols)) stop("Missing dfmt source column '", src_col, "'", call. = FALSE)
      src_vals <- decoded_cols[[src_col]]
      matched <- .bibr_decode_matched_mask(col_spec[[3L]], n, "dfmt indices")
      rem <- col_spec[[4L]]
      if (!is.list(rem) || !is.null(names(rem)) || length(rem) != sum(!matched)) {
        stop("dfmt remaining value count mismatch", call. = FALSE)
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (matched[[i]]) {
          sv <- src_vals[[i]]
          if (!is.character(sv) || length(sv) != 1L || is.na(sv)) {
            stop("dfmt source value must be a string", call. = FALSE)
          }
          .bibr_charge_bytes(budget, nchar(sv, type = "bytes"))
          out_col[[i]] <- .bibr_strip_inline_markup(sv)
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else if (identical(tag, "dref")) {
      if (length(col_spec) < 4L) stop("Malformed dref column '", k, "'", call. = FALSE)
      id_col <- .bibr_strict_nonempty_str(col_spec[[2L]], "dref id column")
      if (!id_col %in% names(decoded_cols)) stop("Missing dref id column '", id_col, "'", call. = FALSE)
      id_vals <- decoded_cols[[id_col]]
      matched <- .bibr_decode_matched_mask(col_spec[[3L]], n, "dref indices")
      rem <- col_spec[[4L]]
      if (!is.list(rem) || !is.null(names(rem)) || length(rem) != sum(!matched)) {
        stop("dref remaining value count mismatch", call. = FALSE)
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (matched[[i]]) {
          tid <- .bibr_strict_int(id_vals[[i]], "dref text_id")
          tkey <- as.character(tid)
          if (!exists(tkey, envir = text_by_id, inherits = FALSE)) {
            stop("dref references missing text_id ", tid, call. = FALSE)
          }
          out_col[[i]] <- get(tkey, envir = text_by_id, inherits = FALSE)
          .bibr_charge_bytes(budget, nchar(out_col[[i]], type = "bytes"))
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else if (identical(tag, "dslice")) {
      if (length(col_spec) < 6L) stop("Malformed dslice column '", k, "'", call. = FALSE)
      id_col <- .bibr_strict_nonempty_str(col_spec[[2L]], "dslice id column")
      st_col <- .bibr_strict_nonempty_str(col_spec[[3L]], "dslice start column")
      en_col <- .bibr_strict_nonempty_str(col_spec[[4L]], "dslice end column")
      if (!all(c(id_col, st_col, en_col) %in% names(decoded_cols))) {
        stop("Missing dslice source column", call. = FALSE)
      }
      id_vals <- decoded_cols[[id_col]]
      starts <- decoded_cols[[st_col]]
      ends <- decoded_cols[[en_col]]
      matched <- .bibr_decode_matched_mask(col_spec[[5L]], n, "dslice indices")
      rem <- col_spec[[6L]]
      if (!is.list(rem) || !is.null(names(rem)) || length(rem) != sum(!matched)) {
        stop("dslice remaining value count mismatch", call. = FALSE)
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (matched[[i]]) {
          tid <- .bibr_strict_int(id_vals[[i]], "dslice text_id")
          tkey <- as.character(tid)
          if (!exists(tkey, envir = text_by_id, inherits = FALSE)) {
            stop("dslice references missing text_id ", tid, call. = FALSE)
          }
          txt <- get(tkey, envir = text_by_id, inherits = FALSE)
          tlen <- nchar(txt, type = "chars")
          st <- .bibr_strict_int(starts[[i]], "dslice start", min_val = 0L, max_val = tlen)
          en <- .bibr_strict_int(ends[[i]], "dslice end", min_val = st, max_val = tlen)
          .bibr_charge_bytes(budget, en - st)
          out_col[[i]] <- substr(txt, st + 1L, en)
        } else {
          val <- rem[[r_i]]
          r_i <- r_i + 1L
          if (!is.null(val)) out_col[[i]] <- val
        }
      }
      decoded_cols[[k]] <- out_col
    } else if (identical(tag, "dhtml")) {
      if (length(col_spec) < 5L) stop("Malformed dhtml column '", k, "'", call. = FALSE)
      contents_col <- .bibr_strict_nonempty_str(col_spec[[2L]], "dhtml contents column")
      if (!contents_col %in% names(decoded_cols)) {
        stop("Missing dhtml contents column '", contents_col, "'", call. = FALSE)
      }
      contents_vals <- decoded_cols[[contents_col]]
      idx_enc <- col_spec[[3L]]
      matched_pos <- if (isTRUE(idx_enc)) {
        seq_len(n)
      } else {
        .bibr_validate_index_list(idx_enc, n, "dhtml indices", require_unique = TRUE)
      }
      variants <- .bibr_decode_value_list(col_spec[[4L]], length(matched_pos))
      rem <- col_spec[[5L]]
      if (!is.list(rem) || !is.null(names(rem)) || length(rem) != (n - length(matched_pos))) {
        stop("dhtml remaining value count mismatch", call. = FALSE)
      }
      var_map <- rep(NA_integer_, n)
      for (m in seq_along(matched_pos)) {
        var_map[[matched_pos[[m]]]] <- .bibr_strict_int(variants[[m]], "dhtml variant",
                                                        min_val = 0L, max_val = 2L)
      }
      out_col <- vector("list", n)
      r_i <- 1L
      for (i in seq_len(n)) {
        if (!is.na(var_map[[i]])) {
          .bibr_charge_bytes(budget, 2 * .bibr_json_size_est(contents_vals[[i]]))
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
    if (!length(row_keys)) return(structure(list(), names = character(0)))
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
  if (!is.list(figures) || is.data.frame(figures) || !is.null(names(figures))) {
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
    if (is.null(raw_bytes) || length(raw_bytes) > .bibr_archive_max_figure) next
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
    # Verify against staged_blobs only AND under the reader's exact decode caps
    enc_len <- as.numeric(length(.bibr_compact_json_bytes(record)))
    ok <- tryCatch({
      decoded <- .bibr_decode_paper(
        record,
        blobs_env = staged_blobs,
        restore_images = TRUE,
        max_cells = min(.bibr_archive_max_table_cells, max(10000, 10 * enc_len)),
        max_bytes = min(.bibr_archive_max_block, max(1e6, 10 * enc_len))
      )
      identical(.bibr_canonical_json_bytes(decoded), .bibr_canonical_json_bytes(payload))
    }, error = \(e) FALSE)
    if (!isTRUE(ok)) {
      warning("Archive codec round-trip mismatch for '", payload[["paper_id"]],
              "'; falling back to literal $raw storage", call. = FALSE)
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

.bibr_decode_paper <- function(record,
                               blobs_env = NULL,
                               restore_images = TRUE,
                               max_cells = .bibr_archive_max_table_cells,
                               max_bytes = .bibr_archive_max_block) {
  ver <- .bibr_strict_int(record[["$v"]], "codec version ($v)")
  if (!identical(ver, .bibr_archive_codec_version)) {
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

  raw_root_tables <- record[["$t"]] %||% list()
  raw_ext_tables <- record[["$et"]] %||% list()
  raw_meta_derivs <- record[["$m"]] %||% list()
  blob_refs <- record[["$b"]] %||% list()

  encoded_root_tables <- if (length(raw_root_tables)) {
    vapply(raw_root_tables, \(t) .bibr_strict_nonempty_str(t, "$t entry"), character(1))
  } else {
    character(0)
  }
  meta_derivs <- if (length(raw_meta_derivs)) {
    vapply(raw_meta_derivs, \(m) .bibr_strict_nonempty_str(m, "$m entry"), character(1))
  } else {
    character(0)
  }

  budget <- new.env(parent = emptyenv())
  budget$cells <- 0
  budget$max_cells <- as.numeric(max_cells)
  budget$bytes <- 0
  budget$max_bytes <- as.numeric(max_bytes)

  if ("text" %in% encoded_root_tables) {
    doc[["text"]] <- .bibr_decode_table(doc[["text"]], new.env(parent = emptyenv()),
                                        budget = budget)
  }
  text_by_id <- .bibr_build_text_map(doc[["text"]])

  for (tname in encoded_root_tables) {
    if (identical(tname, "text")) next
    doc[[tname]] <- .bibr_decode_table(doc[[tname]], text_by_id, budget = budget)
  }

  if (length(raw_ext_tables) && is.list(doc[["extraction"]]) && !is.null(names(doc[["extraction"]]))) {
    ext <- doc[["extraction"]]
    for (path_list in raw_ext_tables) {
      if (!is.list(path_list) || !length(path_list)) {
        stop("Malformed $et path entry", call. = FALSE)
      }
      path <- vapply(path_list, \(p) .bibr_strict_nonempty_str(p, "$et path segment"), character(1))
      spec <- .bibr_get_nested(ext, path)
      ext <- .bibr_set_nested(ext, path, .bibr_decode_table(spec, text_by_id, budget = budget))
    }
    doc[["extraction"]] <- ext
  }

  if (length(meta_derivs) && is.list(doc[["metadata"]]) && !is.null(names(doc[["metadata"]]))) {
    meta <- doc[["metadata"]]
    for (rule in meta_derivs) {
      if (identical(rule, "title:fmt")) {
        meta[["title"]] <- .bibr_strip_inline_markup(
          .bibr_strict_nonempty_str(meta[["title_formatted"]], "title_formatted")
        )
      } else if (identical(rule, "abstract:fmt")) {
        meta[["abstract"]] <- .bibr_strip_inline_markup(
          .bibr_strict_nonempty_str(meta[["abstract_formatted"]], "abstract_formatted")
        )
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
    n_figs <- length(figs)
    seen_fig_rows <- logical(n_figs)
    restored_bytes <- 0
    for (ref in blob_refs) {
      if (!is.list(ref) || length(ref) < 3L) stop("Malformed $b blob reference", call. = FALSE)
      row_idx <- .bibr_strict_int(ref[[1L]], "$b row_idx", min_val = 0L, max_val = n_figs - 1L) + 1L
      if (seen_fig_rows[[row_idx]]) {
        stop("Duplicate $b figure row index: ", row_idx - 1L, call. = FALSE)
      }
      seen_fig_rows[[row_idx]] <- TRUE
      blob_name <- .bibr_strict_nonempty_str(ref[[2L]], "$b blob_name")
      media_type <- .bibr_strict_nonempty_str(ref[[3L]], "$b media_type")
      if (!exists(blob_name, envir = blobs_env, inherits = FALSE)) {
        stop("Missing figure blob in archive: '", blob_name, "'", call. = FALSE)
      }
      raw_bytes <- get(blob_name, envir = blobs_env, inherits = FALSE)
      est_b64 <- ceiling(length(raw_bytes) / 3) * 4 + nchar(media_type) + 16
      restored_bytes <- restored_bytes + est_b64
      if (restored_bytes > .bibr_archive_max_restored_fig_bytes) {
        stop("Restored figure data URIs exceed per-paper limit (",
             .bibr_archive_max_restored_fig_bytes, " bytes)", call. = FALSE)
      }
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
  files[order(enc2utf8(prefix), idx, enc2utf8(bn), method = "radix")]
}

.bibr_sorted_part_archive_files <- function(dir_path) {
  files <- .bibr_sorted_archive_files(dir_path)
  if (!length(files)) return(character(0))
  files[grepl("^part-[0-9]+\\.bibr$", basename(files), ignore.case = TRUE)]
}

.bibr_next_archive_shard_index <- function(out_dir) {
  if (!dir.exists(out_dir)) return(1L)
  parts <- .bibr_sorted_part_archive_files(out_dir)
  if (!length(parts)) return(1L)
  nums <- suppressWarnings(as.integer(
    sub("^part-([0-9]+)\\.bibr$", "\\1", basename(parts), ignore.case = TRUE)
  ))
  nums <- nums[!is.na(nums)]
  if (!length(nums)) return(1L)
  max(nums) + 1L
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
#' Performs a fast raw-byte header check verifying the leading uncompressed
#' `mimetype` entry (`application/vnd.bibr.archive+zip`) of a `.bibr` container.
#' Safe on arbitrary binary files (including EPUBs and files containing NUL
#' bytes).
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
    buf <- tryCatch(readBin(con, what = "raw", n = 128L), error = \(e) raw(0))
  }
  mime_raw <- charToRaw(.bibr_archive_mimetype)
  mlen <- length(mime_raw)
  if (length(buf) < 38L + mlen) return(FALSE)
  if (!identical(buf[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) return(FALSE)
  method <- .bibr_read_u16_le(buf, 9L)
  if (!identical(method, 0L)) return(FALSE)
  comp_sz <- .bibr_read_u32_le(buf, 19L)
  uncomp_sz <- .bibr_read_u32_le(buf, 23L)
  if (comp_sz != mlen || uncomp_sz != mlen) return(FALSE)
  nlen <- .bibr_read_u16_le(buf, 27L)
  elen <- .bibr_read_u16_le(buf, 29L)
  if (!identical(nlen, 8L)) return(FALSE)
  if (length(buf) < 30L + nlen + elen + mlen) return(FALSE)
  if (!identical(buf[31:38], charToRaw("mimetype"))) return(FALSE)
  dstart <- 31L + nlen + elen
  identical(buf[dstart:(dstart + mlen - 1L)], mime_raw)
}

.bibr_open_archive_meta <- function(path,
                                    verify = TRUE,
                                    max_papers = Inf,
                                    max_index_bytes = .bibr_archive_max_index,
                                    max_block_bytes = .bibr_archive_max_block) {
  entries <- .bibr_zip_index(path)
  if (!length(entries) || !identical(entries[[1L]]$name, "mimetype")) {
    stop(basename(path), " is not a valid .bibr archive (missing leading 'mimetype' member)",
         call. = FALSE)
  }
  idx_map <- stats::setNames(entries, vapply(entries, \(e) e$name, character(1)))
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)

  mime_raw <- .bibr_zip_read_stored(con, idx_map, "mimetype", max_bytes = 256)
  mime <- trimws(.bibr_raw_to_utf8_strict(mime_raw, "mimetype"))
  if (!identical(mime, .bibr_archive_mimetype)) {
    stop(basename(path), " is not a valid .bibr archive (unexpected mimetype '", mime, "')",
         call. = FALSE)
  }

  manifest_raw <- .bibr_zip_read_stored(con, idx_map, "manifest.json",
                                        max_bytes = .bibr_archive_max_manifest)
  manifest_str <- .bibr_raw_to_utf8_strict(manifest_raw, "manifest.json")
  manifest <- .bibr_parse_json_strict(manifest_str, label = "manifest.json")
  if (!is.list(manifest) || is.null(names(manifest))) {
    stop("manifest.json must be a JSON object", call. = FALSE)
  }
  if (!identical(manifest[["format"]], "bibr-archive")) {
    stop("Unsupported archive format: ", manifest[["format"]], call. = FALSE)
  }
  fmt_ver <- .bibr_strict_int(manifest[["format_version"]], "format_version")
  if (!identical(fmt_ver, .bibr_archive_format_version)) {
    stop("Unsupported archive format_version: ", fmt_ver, call. = FALSE)
  }
  cdc_ver <- .bibr_strict_int(manifest[["codec_version"]], "codec_version")
  if (!identical(cdc_ver, .bibr_archive_codec_version)) {
    stop("Unsupported archive codec_version: ", cdc_ver, call. = FALSE)
  }

  if (!is.null(manifest[["papers"]])) {
    declared_papers_pre <- .bibr_strict_int(manifest[["papers"]], "manifest papers", min_val = 0L)
    if (declared_papers_pre > max_papers) {
      stop("Archive exceeds allowed paper limit (declared ", declared_papers_pre,
           ", limit ", max_papers, ")", call. = FALSE)
    }
  }

  idx_meta <- manifest[["index"]]
  if (!is.list(idx_meta) || is.null(names(idx_meta))) {
    stop("manifest.json is missing 'index' descriptor", call. = FALSE)
  }
  if (!is.null(idx_meta[["raw_bytes"]])) {
    idx_rb <- .bibr_strict_whole_num(idx_meta[["raw_bytes"]], "index raw_bytes", min_val = 0)
    if (idx_rb > max_index_bytes) {
      stop("Archive index exceeds size limit (", max_index_bytes, " bytes)", call. = FALSE)
    }
  }
  for (bm in manifest[["blocks"]] %||% list()) {
    if (!is.list(bm) || is.null(names(bm))) {
      stop("Malformed block descriptor in manifest.json", call. = FALSE)
    }
    if (!is.null(bm[["raw_bytes"]])) {
      brb <- .bibr_strict_whole_num(bm[["raw_bytes"]], "block raw_bytes", min_val = 0)
      if (brb > max_block_bytes) {
        stop("Archive block exceeds size limit (", max_block_bytes, " bytes)", call. = FALSE)
      }
    }
  }

  idx_name <- .bibr_strict_nonempty_str(idx_meta[["name"]] %||% "index.jsonl.zst", "index name")
  idx_zst <- .bibr_zip_read_stored(con, idx_map, idx_name, max_bytes = max_index_bytes)
  if (isTRUE(verify)) {
    exp_z <- .bibr_strict_sha256_str(idx_meta[["zstd_sha256"]], "index zstd")
    actual_z <- .bibr_sha256_raw(idx_zst)
    if (!identical(actual_z, exp_z)) {
      stop("Archive index Zstd SHA-256 mismatch", call. = FALSE)
    }
  }
  exp_idx_sha <- if (isTRUE(verify)) {
    .bibr_strict_sha256_str(idx_meta[["raw_sha256"]], "index")
  } else {
    NULL
  }
  idx_raw <- .bibr_decompress_zst_raw(
    idx_zst,
    max_bytes = max_index_bytes,
    expected_raw_bytes = idx_meta[["raw_bytes"]],
    expected_raw_sha256 = exp_idx_sha,
    label = "index"
  )
  idx_entries <- list()
  if (length(idx_raw) > 0L) {
    idx_txt <- .bibr_raw_to_utf8_strict(idx_raw, "index.jsonl.zst")
    lines <- strsplit(idx_txt, "\r?\n")[[1L]]
    for (ln in lines) {
      ln <- trimws(ln)
      if (!nzchar(ln)) next
      e <- .bibr_parse_json_strict(ln, label = "index entry")
      if (!is.list(e) || is.null(names(e))) {
        stop("Malformed archive index entry", call. = FALSE)
      }
      .bibr_strict_nonempty_str(e[["paper_id"]], "index paper_id")
      .bibr_strict_nonempty_str(e[["schema_version"]], "index schema_version")
      .bibr_strict_int(e[["block"]], "index block", min_val = 0L)
      .bibr_strict_int(e[["line"]], "index line", min_val = 0L)
      if (isTRUE(verify)) {
        .bibr_strict_sha256_str(e[["export_sha256"]], paste0("paper '", e[["paper_id"]], "' export"))
        .bibr_strict_sha256_str(e[["content_sha256"]], paste0("paper '", e[["paper_id"]], "' content"))
      }
      idx_entries[[length(idx_entries) + 1L]] <- e
    }
  }
  if (length(idx_entries) > max_papers) {
    stop("Archive exceeds allowed paper limit (", length(idx_entries),
         " > ", max_papers, ")", call. = FALSE)
  }
  if (!is.null(manifest[["papers"]])) {
    declared_papers <- .bibr_strict_int(manifest[["papers"]], "manifest papers", min_val = 0L)
    if (!identical(length(idx_entries), declared_papers)) {
      stop("Manifest paper count mismatch: declared ", declared_papers,
           ", index has ", length(idx_entries), call. = FALSE)
    }
  }
  list(manifest = manifest, entries = idx_entries, idx_map = idx_map)
}

#' Inspect a `.bibr` archive without decompressing paper blocks
#'
#' Reads and verifies `manifest.json` and `index.jsonl.zst` from a `.bibr` v1
#' archive and returns format metadata, compression statistics, and the
#' per-paper index table. Requires the suggested `archive` or `arrow` package,
#' or a `zstd` command-line binary, plus SHA-256 support (`digest` or R >= 4.5).
#'
#' @param path path to a `.bibr` archive file
#'
#' @returns a named list with archive metadata (`format_version`,
#'   `codec_version`, `profile`, `compression_level`, `transforms`, `writer`,
#'   `papers`, `blocks`, `figures`, `archive_bytes`, `raw_json_bytes`,
#'   `figure_bytes`, `compression_ratio`, and `entries`)
#' @export
#'
#' @examples
#' if (nzchar(Sys.which("zstd")) || requireNamespace("archive", quietly = TRUE) ||
#'     requireNamespace("arrow", quietly = TRUE)) {
#'   tmp <- tempfile(fileext = ".bibr")
#'   on.exit(unlink(tmp), add = TRUE)
#'   write_bibr_archive(demopaper(), tmp, compression_level = 3L)
#'   inspect_bibr_archive(tmp)$papers
#' }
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

.bibr_list_archive_ids <- function(path_or_dir, verify = TRUE) {
  paths <- .bibr_resolve_archive_paths(path_or_dir)
  seen_env <- new.env(hash = TRUE, parent = emptyenv())
  ordered <- list()
  for (fp in paths) {
    meta <- .bibr_open_archive_meta(fp, verify = verify)
    for (e in meta$entries) {
      pid <- as.character(e[["paper_id"]])
      if (nzchar(pid) && !exists(pid, envir = seen_env, inherits = FALSE)) {
        assign(pid, TRUE, envir = seen_env)
        ordered[[length(ordered) + 1L]] <- pid
      }
    }
  }
  if (length(ordered)) unlist(ordered, use.names = FALSE) else character(0)
}

.bibr_strip_figure_images <- function(doc) {
  figs <- doc[["figure"]]
  if (is.list(figs) && is.null(names(figs)) && length(figs)) {
    doc[["figure"]] <- lapply(figs, \(f) {
      if (is.list(f) && !is.null(names(f)) && "image" %in% names(f)) {
        f["image"] <- list(NULL)
      }
      f
    })
  }
  doc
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

  # Group entry positions once per block (O(N), not O(N*B))
  block_ids <- vapply(entries, \(e) as.integer(e[["block"]]), integer(1))
  groups <- split(seq_along(entries), block_ids)
  unique_blocks <- sort(as.integer(names(groups)))

  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  need_blobs <- isTRUE(verify) || isTRUE(include_images)

  out <- vector("list", length(entries))
  out_i <- 0L
  for (b_idx in unique_blocks) {
    if (b_idx < 0L || b_idx >= length(blocks_meta)) {
      stop("Archive index references missing block ", b_idx, call. = FALSE)
    }
    bm <- blocks_meta[[b_idx + 1L]]
    if (!is.list(bm) || is.null(names(bm))) {
      stop("Malformed block descriptor ", b_idx, call. = FALSE)
    }
    bname <- .bibr_strict_nonempty_str(bm[["name"]], paste0("block ", b_idx, " name"))
    comp <- .bibr_zip_read_stored(con, idx_map, bname, max_bytes = .bibr_archive_max_block)
    if (isTRUE(verify)) {
      exp_z <- .bibr_strict_sha256_str(bm[["zstd_sha256"]], paste0("block '", bname, "' zstd"))
      actual_z <- .bibr_sha256_raw(comp)
      if (!identical(actual_z, exp_z)) {
        stop("Archive block '", bname, "' Zstd SHA-256 mismatch", call. = FALSE)
      }
    }
    exp_raw_sha <- if (isTRUE(verify)) {
      .bibr_strict_sha256_str(bm[["raw_sha256"]], paste0("block '", bname, "'"))
    } else {
      NULL
    }
    raw_block <- .bibr_decompress_zst_raw(
      comp,
      max_bytes = .bibr_archive_max_block,
      expected_raw_bytes = bm[["raw_bytes"]],
      expected_raw_sha256 = exp_raw_sha,
      label = bname
    )
    txt <- .bibr_raw_to_utf8_strict(raw_block, bname)
    lines <- if (nzchar(txt)) strsplit(txt, "\r?\n")[[1L]] else character(0)
    lines <- lines[nzchar(trimws(lines))]
    if (!is.null(bm[["papers"]])) {
      exp_papers <- .bibr_strict_int(bm[["papers"]], paste0("block '", bname, "' papers"), min_val = 0L)
      if (!identical(length(lines), exp_papers)) {
        stop("Archive block '", bname, "' line count mismatch: expected ",
             exp_papers, ", got ", length(lines), call. = FALSE)
      }
    }

    # Reset blob cache per block to bound peak RAM on multi-block corpora
    blob_cache <- new.env(hash = TRUE, parent = emptyenv())
    entry_positions <- groups[[as.character(b_idx)]]
    for (epos in entry_positions) {
      entry <- entries[[epos]]
      l_idx <- as.integer(entry[["line"]])
      if (l_idx < 0L || l_idx >= length(lines)) {
        stop("Archive index references missing line ", l_idx, " in block ", b_idx, call. = FALSE)
      }
      line_str <- lines[[l_idx + 1L]]
      line_bytes <- as.numeric(nchar(line_str, type = "bytes"))
      rec <- .bibr_parse_json_strict(line_str,
                                     label = paste0("paper '", entry[["paper_id"]], "'"),
                                     preserve_bigints = TRUE)
      if (!is.list(rec) || is.null(names(rec))) {
        stop("Malformed encoded paper record for '", entry[["paper_id"]], "'", call. = FALSE)
      }
      if (need_blobs && length(rec[["$b"]])) {
        for (ref in rec[["$b"]]) {
          if (!is.list(ref) || length(ref) < 3L) stop("Malformed $b blob reference", call. = FALSE)
          blob_name <- .bibr_strict_nonempty_str(ref[[2L]], "$b blob_name")
          if (!exists(blob_name, envir = blob_cache, inherits = FALSE)) {
            raw_fig <- .bibr_zip_read_stored(con, idx_map, blob_name,
                                             max_bytes = .bibr_archive_max_figure)
            if (isTRUE(verify)) {
              fmeta <- figs_meta[[blob_name]]
              if (!is.list(fmeta) || is.null(names(fmeta))) {
                stop("Figure blob '", blob_name, "' missing from manifest.json", call. = FALSE)
              }
              exp_sha <- .bibr_strict_sha256_str(fmeta[["sha256"]], paste0("figure '", blob_name, "'"))
              act_sha <- .bibr_sha256_raw(raw_fig)
              if (!identical(act_sha, exp_sha)) {
                stop("Figure blob '", blob_name, "' SHA-256 mismatch", call. = FALSE)
              }
            }
            assign(blob_name, raw_fig, envir = blob_cache)
          }
        }
      }
      # Bound per-paper decoded cells & expanded bytes against actual encoded line size
      entry_max_cells <- min(.bibr_archive_max_table_cells, max(10000, 10 * line_bytes))
      entry_max_bytes <- min(.bibr_archive_max_block, max(1e6, 10 * line_bytes))
      decoded <- .bibr_decode_paper(rec, blobs_env = blob_cache,
                                    restore_images = need_blobs,
                                    max_cells = entry_max_cells,
                                    max_bytes = entry_max_bytes)
      if (!identical(as.character(decoded[["paper_id"]]), as.character(entry[["paper_id"]]))) {
        stop("Decoded paper_id '", decoded[["paper_id"]], "' does not match index entry '",
             entry[["paper_id"]], "'", call. = FALSE)
      }
      if (!identical(as.character(decoded[["schema_version"]]),
                     as.character(entry[["schema_version"]]))) {
        stop("Decoded schema_version '", decoded[["schema_version"]],
             "' does not match index entry '", entry[["schema_version"]], "'", call. = FALSE)
      }
      if (isTRUE(verify)) {
        exp_sha <- .bibr_strict_sha256_str(entry[["export_sha256"]],
                                           paste0("paper '", entry[["paper_id"]], "' export"))
        act_exp <- .bibr_compute_export_sha256(decoded)
        if (!identical(act_exp, exp_sha)) {
          stop("Export SHA-256 mismatch for paper '", entry[["paper_id"]], "': expected ",
               exp_sha, ", got ", act_exp, call. = FALSE)
        }
      }
      # Drop restored data URIs immediately after verification if caller does not want images
      if (!isTRUE(include_images) && isTRUE(need_blobs) && length(rec[["$b"]])) {
        decoded <- .bibr_strip_figure_images(decoded)
      }
      out_i <- out_i + 1L
      out[[out_i]] <- decoded
    }
  }
  out[seq_len(out_i)]
}

#' Read papers from a `.bibr` v1 archive or shard directory
#'
#' Reads one or more papers from a single `.bibr` archive file, a directory of
#' `part-NNNNN.bibr` shards, or a `bibr batch --format bibr` output directory
#' (`<out>/shards/`). When `paper_ids` is provided, only the Zstd blocks
#' holding those papers are decompressed. Requires the suggested `archive` or
#' `arrow` package, or a `zstd` command-line binary; `verify = TRUE` also
#' requires SHA-256 support (`digest` or R >= 4.5).
#'
#' @param path path to a `.bibr` archive file, shard directory, or `bibr batch`
#'   output directory
#' @param paper_ids optional character vector of `paper_id` values to read
#' @param include_images whether to re-attach figure images as data URIs
#'   (defaults to `FALSE` for `paperlist` reads, or `TRUE` when `raw = TRUE`
#'   so raw exports stay lossless and match `export_sha256`)
#' @param verify if `TRUE` (the default), verify SHA-256 digests of the index,
#'   blocks, figure blobs, and decoded exports, as well as ZIP CRC-32 checksums
#' @param deduplicate if `TRUE` (the default), keep the newest shard's record
#'   when a `paper_id` appears in multiple shards, preserving first-seen order
#' @param raw if `TRUE`, return a named list of lossless raw `bibr` export
#'   lists (preserving images by default, all 13.x extension fields, and exact
#'   canonical JSON) instead of converting to `scivrs_paper` objects
#'
#' @returns a `paperlist` object, or a named list of raw export lists when
#'   `raw = TRUE`
#' @export
#'
#' @examples
#' if (nzchar(Sys.which("zstd")) || requireNamespace("archive", quietly = TRUE) ||
#'     requireNamespace("arrow", quietly = TRUE)) {
#'   tmp <- tempfile(fileext = ".bibr")
#'   on.exit(unlink(tmp), add = TRUE)
#'   write_bibr_archive(demopaper(), tmp, compression_level = 3L)
#'   papers <- read_bibr_archive(tmp)
#'   length(papers)
#' }
read_bibr_archive <- function(path,
                              paper_ids = NULL,
                              include_images = FALSE,
                              verify = TRUE,
                              deduplicate = TRUE,
                              raw = FALSE) {
  if (missing(include_images) && isTRUE(raw)) {
    include_images <- TRUE
  }
  target <- path.expand(path)
  if (!file.exists(target)) {
    stop("No .bibr archive or shard directory at: ", path, call. = FALSE)
  }
  paths <- .bibr_resolve_archive_paths(target)
  if (!length(paths)) {
    stop("No .bibr archive files found in: ", path, call. = FALSE)
  }
  wanted <- if (!is.null(paper_ids)) {
    ids <- as.character(paper_ids)
    ids[!is.na(ids) & nzchar(ids)]
  } else {
    NULL
  }

  chunk_lists <- vector("list", length(paths))
  for (i in seq_along(paths)) {
    chunk_lists[[i]] <- .bibr_read_single_archive_payloads(
      paths[[i]],
      wanted = wanted,
      verify = verify,
      include_images = include_images
    )
  }
  payloads <- unlist(chunk_lists, recursive = FALSE)
  if (is.null(payloads) || !length(payloads)) {
    return(if (isTRUE(raw)) stats::setNames(list(), character(0)) else paperlist())
  }
  selected <- .bibr_select_payloads(payloads, paper_ids = wanted, deduplicate = deduplicate)
  if (!length(selected)) {
    return(if (isTRUE(raw)) stats::setNames(list(), character(0)) else paperlist())
  }
  if (isTRUE(raw)) {
    ids <- vapply(selected, \(p) as.character(p[["paper_id"]] %||% ""), character(1))
    return(stats::setNames(selected, ids))
  }
  label <- basename(path)
  papers <- lapply(selected, \(p) {
    .bibr_payload_to_paper(p, include_images = include_images, label = label)
  })
  paperlist(papers)
}

.bibr_assert_no_dataframes <- function(x, path = "payload") {
  if (is.data.frame(x)) {
    stop("Archive input contains a data.frame at '", path,
         "'; parse raw JSON with simplifyVector = FALSE or pass a scivrs_paper object",
         call. = FALSE)
  }
  if (is.list(x)) {
    nms <- names(x)
    for (i in seq_along(x)) {
      el <- x[[i]]
      if (is.list(el)) {
        sub_path <- if (!is.null(nms)) paste0(path, "$", nms[[i]]) else paste0(path, "[[", i, "]]")
        .bibr_assert_no_dataframes(el, sub_path)
      }
    }
  }
}

.bibr_preflight_archive_writer <- function() {
  .bibr_sha256_raw(raw(0))
  has_zstd <- requireNamespace("archive", quietly = TRUE) ||
    .bibr_arrow_has_zstd() ||
    nzchar(Sys.which("zstd"))
  if (!isTRUE(has_zstd)) {
    stop("Writing .bibr archives requires the `archive` or `arrow` R package, ",
         "or a `zstd` command-line binary.", call. = FALSE)
  }
  invisible(TRUE)
}

.bibr_paper_to_plain_payload <- function(item, schema_version = "13.0") {
  if (.is_paper(item)) {
    target_sv <- schema_version
    if (identical(target_sv, "auto")) {
      if (.is_bibr12(item)) {
        src_sv <- item$info$schema_version[[1L]]
        converted <- !identical(item$extraction$producer$name, "bibr")
        if (identical(src_sv, "12.0") || (identical(src_sv, "12.6") && converted)) {
          target_sv <- "12.0"
        } else {
          target_sv <- "13.0"
        }
      } else {
        target_sv <- "13.0"
      }
    }
    obj <- .json_exact_doubles(.paper_to_bibr12(item, target_sv))
    txt <- as.character(jsonlite::toJSON(
      obj,
      na = "null",
      null = "null",
      auto_unbox = TRUE,
      pretty = FALSE,
      digits = NA,
      json_verbatim = TRUE
    ))
    return(.bibr_parse_json_strict(txt, label = "serialized paper", preserve_bigints = TRUE))
  }
  if (is.list(item) && !is.data.frame(item) && !is.null(names(item))) {
    .bibr_assert_no_dataframes(item)
    return(item)
  }
  stop("Expected a paper, paperlist, or named export list (parsed with simplifyVector = FALSE)",
       call. = FALSE)
}

.bibr_write_single_archive <- function(payloads,
                                       out_path,
                                       profile = "full",
                                       compression_level = .bibr_archive_default_level,
                                       drop_table_html = FALSE,
                                       block_papers = .bibr_archive_default_block_papers,
                                       block_max_raw_bytes = .bibr_archive_default_block_max_raw,
                                       allow_duplicate_ids = FALSE) {
  # Fail early if SHA-256 hashing is unavailable
  .bibr_sha256_raw(raw(0))

  zst <- .bibr_zip_stream_open(out_path)
  published <- FALSE
  on.exit(if (!published) .bibr_zip_stream_abort(zst), add = TRUE)

  .bibr_zip_stream_add(zst, "mimetype", charToRaw(.bibr_archive_mimetype))

  seen_ids <- new.env(hash = TRUE, parent = emptyenv())
  entries <- list()
  blocks_meta <- list()
  written_blobs <- new.env(hash = TRUE, parent = emptyenv())
  figures_meta <- stats::setNames(list(), character(0))

  block_lines <- list()
  block_raw_bytes <- 0
  total_raw_json_bytes <- 0

  flush_block <- function() {
    if (!length(block_lines)) return()
    b_idx <- length(blocks_meta)
    b_name <- sprintf("papers/%05d.jsonl.zst", b_idx)
    raw_block <- do.call(c, block_lines)
    if (length(raw_block) > .bibr_archive_max_block) {
      stop("Archive block '", b_name, "' exceeds max block size (",
           .bibr_archive_max_block, " bytes)", call. = FALSE)
    }
    raw_sha <- .bibr_sha256_raw(raw_block)
    comp <- .bibr_compress_zst_raw(raw_block, level = compression_level)
    zstd_sha <- .bibr_sha256_raw(comp)
    .bibr_zip_stream_add(zst, b_name, comp)
    blocks_meta[[b_idx + 1L]] <<- list(
      index = as.integer(b_idx),
      name = b_name,
      papers = as.integer(length(block_lines)),
      raw_bytes = .bibr_int(length(raw_block)),
      compressed_bytes = .bibr_int(length(comp)),
      raw_sha256 = raw_sha,
      zstd_sha256 = zstd_sha
    )
    block_lines <<- list()
    block_raw_bytes <<- 0
  }

  for (payload in payloads) {
    sv <- payload[["schema_version"]]
    pid <- payload[["paper_id"]]
    if (!is.character(sv) || length(sv) != 1L || is.na(sv) || !nzchar(sv)) {
      stop("Cannot archive payload without root schema_version", call. = FALSE)
    }
    if (!is.character(pid) || length(pid) != 1L || is.na(pid) || !nzchar(pid)) {
      stop("Cannot archive payload without paper_id", call. = FALSE)
    }
    if (!isTRUE(allow_duplicate_ids) && exists(pid, envir = seen_ids, inherits = FALSE)) {
      stop("Duplicate paper_id '", pid, "' in archive ", out_path, call. = FALSE)
    }

    projected <- .bibr_project_paper(payload, profile = profile, drop_table_html = drop_table_html)
    raw_json_len <- as.numeric(length(.bibr_compact_json_bytes(projected)))
    export_sha <- .bibr_compute_export_sha256(projected)
    content_sha <- .bibr_compute_content_sha256(projected)

    paper_blobs <- new.env(hash = TRUE, parent = emptyenv())
    encoded <- .bibr_encode_paper(projected, blobs_env = paper_blobs, verify_roundtrip = TRUE)
    line_raw <- c(.bibr_compact_json_bytes(encoded), as.raw(0x0a))

    if (length(block_lines) &&
        (length(block_lines) >= block_papers ||
         block_raw_bytes + length(line_raw) > block_max_raw_bytes)) {
      flush_block()
    }

    # Stream newly encountered figure blobs immediately to disk (O(1) RAM)
    blob_names <- ls(paper_blobs, all.names = TRUE)
    if (length(blob_names)) {
      blob_names <- blob_names[order(enc2utf8(blob_names), method = "radix")]
      for (bn in blob_names) {
        if (!exists(bn, envir = written_blobs, inherits = FALSE)) {
          raw_fig <- get(bn, envir = paper_blobs, inherits = FALSE)
          .bibr_zip_stream_add(zst, bn, raw_fig)
          assign(bn, TRUE, envir = written_blobs)
          figures_meta[[bn]] <- list(
            bytes = .bibr_int(length(raw_fig)),
            sha256 = .bibr_sha256_raw(raw_fig)
          )
        }
      }
    }

    b_idx <- length(blocks_meta)
    l_idx <- length(block_lines)
    block_lines[[l_idx + 1L]] <- line_raw
    block_raw_bytes <- block_raw_bytes + length(line_raw)
    total_raw_json_bytes <- total_raw_json_bytes + raw_json_len
    assign(pid, TRUE, envir = seen_ids)

    meta <- if (is.list(projected[["metadata"]])) projected[["metadata"]] else list()
    src <- if (is.list(projected[["source"]])) projected[["source"]] else list()
    e <- list(
      paper_id = pid,
      schema_version = sv,
      doi = if (is.character(meta[["doi"]]) && length(meta[["doi"]]) == 1L && !is.na(meta[["doi"]])) meta[["doi"]] else NULL,
      title = if (is.character(meta[["title"]]) && length(meta[["title"]]) == 1L && !is.na(meta[["title"]])) meta[["title"]] else NULL,
      source_sha256 = if (is.character(src[["sha256"]]) && length(src[["sha256"]]) == 1L && !is.na(src[["sha256"]])) src[["sha256"]] else NULL,
      export_sha256 = export_sha,
      content_sha256 = content_sha,
      block = as.integer(b_idx),
      line = as.integer(l_idx),
      raw_json_bytes = .bibr_int(raw_json_len)
    )
    entries[[length(entries) + 1L]] <- e

    if (length(block_lines) >= block_papers || block_raw_bytes >= block_max_raw_bytes) {
      flush_block()
    }
  }

  flush_block()

  idx_strs <- vapply(entries, .bibr_compact_json_str, character(1))
  idx_raw <- if (length(idx_strs)) {
    charToRaw(enc2utf8(paste0(paste(idx_strs, collapse = "\n"), "\n")))
  } else {
    raw(0)
  }
  if (length(idx_raw) > .bibr_archive_max_index) {
    stop("Archive index exceeds max index size (", .bibr_archive_max_index, " bytes); use shard_size",
         call. = FALSE)
  }
  idx_raw_sha <- .bibr_sha256_raw(idx_raw)
  idx_zst <- .bibr_compress_zst_raw(idx_raw, level = compression_level)
  idx_zst_sha <- .bibr_sha256_raw(idx_zst)
  .bibr_zip_stream_add(zst, "index.jsonl.zst", idx_zst)

  # Deterministic key ordering for figures metadata
  if (length(figures_meta)) {
    fig_nms <- names(figures_meta)
    figures_meta <- figures_meta[order(enc2utf8(fig_nms), method = "radix")]
  }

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
    raw_json_bytes = .bibr_int(total_raw_json_bytes),
    index = list(
      name = "index.jsonl.zst",
      raw_bytes = .bibr_int(length(idx_raw)),
      compressed_bytes = .bibr_int(length(idx_zst)),
      raw_sha256 = idx_raw_sha,
      zstd_sha256 = idx_zst_sha
    ),
    blocks = blocks_meta,
    figures = figures_meta
  )
  manifest_bytes <- .bibr_canonical_json_bytes(manifest)
  if (length(manifest_bytes) > .bibr_archive_max_manifest) {
    stop("Archive manifest exceeds max manifest size (", .bibr_archive_max_manifest, " bytes)",
         call. = FALSE)
  }
  .bibr_zip_stream_add(zst, "manifest.json", manifest_bytes)

  .bibr_zip_stream_close(zst)
  published <- TRUE
  invisible(out_path)
}

#' Write papers as a `.bibr` v1 archive (single file or sharded directory)
#'
#' Serialises one or more papers into the Zstd-compressed `.bibr` v1 archival
#' format (Codec v1 + deterministic `ZIP_STORED` container), compatible with
#' `bibr` 0.10.0+ and Python `pytacheck`.
#'
#' Passing raw `bibr` export lists (parsed with `simplifyVector = FALSE`)
#' preserves the export losslessly byte-for-byte in canonical JSON (`profile =
#' "full"`). Passing `scivrs_paper` / `paperlist` objects first converts them to
#' `schema_version` (`"13.0"` or `"12.0"`) using the same schema projection as
#' [paper_write()]. Requires the suggested `archive` or `arrow` package, or a
#' `zstd` command-line binary, plus SHA-256 support (`digest` or R >= 4.5).
#' Single-file archives support up to 4 GiB and 65,535 ZIP members; use
#' `shard_size` for larger corpora.
#'
#' @param paper a `paper`, `paperlist`, or list of raw `bibr` export lists
#'   (parsed with `simplifyVector = FALSE`)
#' @param path destination `.bibr` file path (or destination directory when
#'   `shard_size` is provided; new shards continue after any existing
#'   `part-NNNNN.bibr` files)
#' @param schema_version `"13.0"` (the default), `"12.0"`, or `"auto"` (selects
#'   each paper's native `"12.0"` / `"12.6"` / `"13.0"` projection independently
#'   when converting `scivrs_paper` objects)
#' @param profile `"full"` (the default, lossless for raw export lists) or
#'   `"core"` (retains only the portable CC0 `CoreExtractionExport` extraction
#'   keys)
#' @param compression_level integer Zstandard compression level from `1` to `22`
#'   (default `19L`)
#' @param drop_table_html if `TRUE`, sets `table[].html` to `null` (lossy,
#'   recorded in `manifest.json`)
#' @param shard_size optional positive integer number of papers per shard; when
#'   set, `path` is created as a directory and new `part-NNNNN.bibr` shards are
#'   appended after any existing numbered shards
#'
#' @returns invisibly, the path (or character vector of shard paths) written
#' @export
#'
#' @examples
#' if (nzchar(Sys.which("zstd")) || requireNamespace("archive", quietly = TRUE) ||
#'     requireNamespace("arrow", quietly = TRUE)) {
#'   tmp <- tempfile(fileext = ".bibr")
#'   on.exit(unlink(tmp), add = TRUE)
#'   write_bibr_archive(demopaper(), tmp, compression_level = 3L)
#'   file.exists(tmp)
#' }
write_bibr_archive <- function(paper,
                               path,
                               schema_version = "13.0",
                               profile = c("full", "core"),
                               compression_level = 19L,
                               drop_table_html = FALSE,
                               shard_size = NULL) {
  if (!is.character(schema_version) || length(schema_version) != 1L ||
      !schema_version %in% c("12.0", "13.0", "auto")) {
    stop("schema_version must be \"12.0\", \"13.0\", or \"auto\"", call. = FALSE)
  }
  profile <- match.arg(profile)
  compression_level <- .bibr_strict_int(compression_level, "compression_level",
                                        min_val = 1L, max_val = 22L)

  items <- if (.is_paper(paper)) {
    list(paper)
  } else if (.is_paper_list(paper)) {
    unclass(paper)
  } else if (is.list(paper) && !is.data.frame(paper) && !is.null(names(paper)) &&
             "paper_id" %in% names(paper)) {
    list(paper)
  } else if (is.list(paper) && !is.data.frame(paper)) {
    unname(paper)
  } else {
    stop("paper must be a paper, paperlist, or list of bibr exports (simplifyVector = FALSE)",
         call. = FALSE)
  }

  payloads <- lapply(items, \(it) .bibr_paper_to_plain_payload(it, schema_version = schema_version))

  if (!is.null(shard_size)) {
    shard_size <- .bibr_strict_int(shard_size, "shard_size", min_val = 1L)
    if (file.exists(path) && !dir.exists(path)) {
      stop("shard_size requires path to be a directory, not an existing file: ", path,
           call. = FALSE)
    }
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    next_idx <- .bibr_next_archive_shard_index(path)
    n_p <- length(payloads)
    if (n_p == 0L) return(invisible(character(0)))
    starts <- seq.int(1L, n_p, by = shard_size)
    written <- character(length(starts))
    for (k in seq_along(starts)) {
      s <- starts[[k]]
      e <- as.integer(min(as.numeric(n_p), as.numeric(s) + as.numeric(shard_size) - 1))
      dest <- file.path(path, sprintf("part-%05d.bibr", next_idx + k - 1L))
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
