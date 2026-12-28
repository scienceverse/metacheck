# bibr corpus & archive readers ----
#
# Direct readers for bibr v13.0+ corpus archive formats:
# - .bibr v1 archives (single paper, multi-paper corpus, or sharded
#   shards/part-NNNNN.bibr from `bibr batch --format bibr`).
# - Relational Zstd Parquet directories (flat <table>.parquet or chunk-sharded
#   <table>/part-NNNNN.parquet), either directly or inside a `bibr batch`
#   output directory (<out>/tables/).
# - Single-file nested Parquet archives (one row per paper, with Arrow
#   structs/lists and lossless extraction_json).
# - Sharded or single-file JSONL / JSONL+Zstd (.jsonl, .jsonl.zst), either
#   directly or inside a `bibr batch --format jsonl-zst` output directory
#   (<out>/shards/).
#
# Parquet reading uses optional `arrow` when installed; Zstandard decompression
# uses optional `archive`, optional `arrow`, or the system `zstd` CLI.

.bibr_corpus_source_fields <- c("file_name", "sha256", "input_format")

.bibr_corpus_metadata_fields <- c(
  "title", "title_formatted", "abstract", "abstract_formatted", "keywords",
  "doi", "pmid", "pmcid", "arxiv", "language", "paper_type", "article_type",
  "oecd_l1", "oecd_l2", "journal", "volume", "issue", "first_page",
  "last_page", "issn", "publisher", "published", "published_date", "license",
  "license_url", "license_spdx", "funding_statement", "coi_statement",
  "ethics_statement", "data_availability"
)

.bibr_corpus_content_tables <- c(
  "author", "affiliation", "funding", "text", "section", "url", "bib",
  "bib_author", "xref", "figure", "table", "footnote", "supplement", "subject",
  "contributor", "review", "review_text", "equation", "stat", "metadata_match",
  "affiliation_match", "funding_match", "bib_match"
)

.bibr_corpus_extraction_tables <- c(
  "extraction_pages", "extraction_float_parts", "extraction_text_regions",
  "extraction_section_classification", "extraction_xref_tier",
  "extraction_consolidation", "extraction_verification", "extraction_fields",
  "extraction_validation_issues", "extraction_warnings"
)

.bibr_batch_ledger_files <- c("outcomes.jsonl", "runs.jsonl")
.bibr_batch_meta_files <- c("run_info.json")


#' Read papers from a bibr corpus archive
#'
#' Reads papers directly from any `bibr` corpus output layout:
#' - A `.bibr` v1 archive file (single paper or corpus) or a directory of
#'   `part-NNNNN.bibr` shards (`<out>/shards/` from `bibr batch --format bibr`).
#' - A `bibr batch` output directory (auto-resolving `<out>/tables/` for the
#'   default Zstd Parquet format or `<out>/shards/` for `--format bibr` and
#'   `--format jsonl-zst`).
#' - A relational Parquet tables directory (flat `<table>.parquet` or
#'   chunk-sharded `<table>/part-NNNNN.parquet`), optionally filtering by
#'   `paper_ids` and re-attaching binary `figure_image` rows when
#'   `include_images = TRUE`.
#' - A single-file nested Parquet archive (one row per paper, e.g. from
#'   `bibr serve` with `?format=parquet`).
#' - A `.jsonl` or `.jsonl.zst` file or shard directory.
#'
#' Parquet archives require the suggested `arrow` package. Zstandard-compressed
#' `.bibr` and `.jsonl.zst` files use the suggested `archive` or `arrow`
#' package, or a `zstd` command-line binary if installed.
#'
#' @param path path to a `.bibr` archive, a `bibr batch` output directory, a
#'   `tables/` or `shards/` directory, a `.parquet` file, or a `.jsonl` /
#'   `.jsonl.zst` file
#' @param paper_ids optional character vector of `paper_id` values to read;
#'   pushed down to Parquet scans when reading relational Parquet tables
#' @param include_images whether to keep figure images (re-attaching binary
#'   `figure_image` rows as data URIs when reading relational Parquet tables)
#' @param deduplicate if `TRUE` (the default), when the same `paper_id` appears
#'   in multiple shards (e.g. after `bibr batch --force`), keep the newest
#'   shard's record while preserving first-seen order
#' @param raw if `TRUE`, return a named list of lossless raw `bibr` export
#'   lists (preserving all 13.x extension fields) instead of converting to
#'   `scivrs_paper` objects
#'
#' @returns a `paperlist` object, or a named list of raw export lists when
#'   `raw = TRUE`
#' @export
#'
#' @examples
#' tmp <- tempfile(fileext = ".jsonl")
#' on.exit(unlink(tmp), add = TRUE)
#' write_bibr_jsonl(demopaper(), tmp, schema_version = "13.0", compress = FALSE)
#' papers <- read_bibr_corpus(tmp)
#' length(papers)
read_bibr_corpus <- function(path,
                             paper_ids = NULL,
                             include_images = FALSE,
                             deduplicate = TRUE,
                             raw = FALSE) {
  if (missing(include_images) && isTRUE(raw)) {
    include_images <- TRUE
  }
  resolved <- .bibr_resolve_corpus_source(path)
  if (is.null(resolved)) {
    stop("No bibr archive (.bibr), Parquet tables, nested Parquet archive, or ",
         "JSONL(+Zstd) shards found at: ", path, call. = FALSE)
  }
  if (!is.null(paper_ids)) {
    paper_ids <- as.character(paper_ids)
    paper_ids <- paper_ids[!is.na(paper_ids) & nzchar(paper_ids)]
  }
  switch(
    resolved$kind,
    bibr = read_bibr_archive(
      resolved$path,
      paper_ids = paper_ids,
      include_images = include_images,
      deduplicate = deduplicate,
      raw = raw
    ),
    parquet = .bibr_read_parquet_corpus(
      resolved$path,
      paper_ids = paper_ids,
      include_images = include_images,
      raw = raw
    ),
    nested_parquet = .bibr_read_nested_parquet(
      resolved$path,
      paper_ids = paper_ids,
      include_images = include_images,
      deduplicate = deduplicate,
      raw = raw
    ),
    jsonl = .bibr_read_jsonl_corpus(
      resolved$path,
      paper_ids = paper_ids,
      include_images = include_images,
      deduplicate = deduplicate,
      raw = raw
    )
  )
}


#' List paper IDs in a bibr corpus archive
#'
#' Returns every distinct `paper_id` stored in a `bibr` corpus directory or
#' archive file. For Parquet tables and nested Parquet archives, only the
#' `paper_id` column is read.
#'
#' @param path path to a `.bibr` archive, a `bibr batch` output directory,
#'   `tables/` or `shards/` directory, `.parquet` file, or `.jsonl` /
#'   `.jsonl.zst` file
#'
#' @returns character vector of distinct `paper_id` values in corpus order
#' @export
#'
#' @examples
#' tmp <- tempfile(fileext = ".jsonl")
#' on.exit(unlink(tmp), add = TRUE)
#' write_bibr_jsonl(demopaper(), tmp, schema_version = "13.0", compress = FALSE)
#' list_bibr_corpus(tmp)
list_bibr_corpus <- function(path) {
  resolved <- .bibr_resolve_corpus_source(path)
  if (is.null(resolved)) return(character(0))
  switch(
    resolved$kind,
    bibr = .bibr_list_archive_ids(resolved$path),
    parquet = .bibr_list_parquet_ids(resolved$path),
    nested_parquet = {
      .bibr_require_arrow()
      tbl <- arrow::read_parquet(resolved$path, col_select = "paper_id", as_data_frame = TRUE)
      ids <- as.character(tbl$paper_id)
      unique(ids[!is.na(ids) & nzchar(ids)])
    },
    jsonl = {
      payloads <- .bibr_read_jsonl_payloads(resolved$path)
      ids <- vapply(payloads, \(p) {
        pid <- if (is.list(p)) p[["paper_id"]] else NULL
        if (length(pid) >= 1L && !is.na(pid[[1L]])) as.character(pid[[1L]]) else NA_character_
      }, character(1))
      unique(ids[!is.na(ids) & nzchar(ids)])
    }
  )
}


# ---- layout discovery -------------------------------------------------------

.bibr_has_plain_paper_files <- function(dir_path) {
  entries <- list.files(dir_path, full.names = TRUE, recursive = FALSE)
  if (!length(entries)) return(FALSE)
  files <- entries[!dir.exists(entries)]
  if (!length(files)) return(FALSE)
  low <- tolower(basename(files))
  low <- low[!low %in% .bibr_batch_meta_files]
  any(grepl("\\.(json|xml|docx)$", low) |
        (grepl("\\.bibr$", low) & !grepl("^part-[0-9]+\\.bibr$", low)))
}

.bibr_is_batch_run_info <- function(fp) {
  if (!identical(tolower(basename(fp)), "run_info.json")) return(FALSE)
  parent <- dirname(fp)
  if (file.exists(file.path(parent, "outcomes.jsonl")) ||
      file.exists(file.path(parent, "runs.jsonl"))) {
    return(TRUE)
  }
  data <- tryCatch(jsonlite::read_json(fp, simplifyVector = FALSE), error = \(e) NULL)
  is.list(data) && is.null(data[["paper_id"]]) && !is.null(data[["run_id"]])
}

.bibr_table_source_path <- function(tables_dir, table_name) {
  flat <- file.path(tables_dir, paste0(table_name, ".parquet"))
  if (file.exists(flat) && !dir.exists(flat)) return(flat)
  part_dir <- file.path(tables_dir, table_name)
  if (dir.exists(part_dir)) {
    parts <- .bibr_sorted_parquet_parts(part_dir)
    if (length(parts) > 0L) return(part_dir)
  }
  NULL
}

.bibr_sorted_parquet_parts <- function(part_dir) {
  files <- list.files(part_dir, pattern = "\\.parquet$", full.names = TRUE)
  files <- files[!dir.exists(files) & !startsWith(basename(files), ".")]
  if (!length(files)) return(character(0))
  bn <- basename(files)
  idx <- ifelse(
    grepl("^part-([0-9]+)\\.parquet$", bn),
    suppressWarnings(as.integer(sub("^part-([0-9]+)\\.parquet$", "\\1", bn))),
    0L
  )
  files[order(idx, bn)]
}

.bibr_sorted_jsonl_shards <- function(dir_path) {
  files <- list.files(dir_path, pattern = "\\.jsonl(\\.zst)?$", full.names = TRUE, ignore.case = TRUE)
  files <- files[!dir.exists(files) & !startsWith(basename(files), ".")]
  files <- files[!tolower(basename(files)) %in% .bibr_batch_ledger_files]
  if (!length(files)) return(character(0))
  bn <- basename(files)
  idx <- ifelse(
    grepl("^part-([0-9]+)\\.jsonl(\\.zst)?$", bn, ignore.case = TRUE),
    suppressWarnings(as.integer(sub("^part-([0-9]+)\\.jsonl(\\.zst)?$", "\\1", bn, ignore.case = TRUE))),
    0L
  )
  files[order(idx, bn)]
}

.bibr_resolve_corpus_source <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    return(NULL)
  }
  target <- path.expand(path)
  if (!file.exists(target)) return(NULL)
  if (!dir.exists(target)) {
    low <- tolower(basename(target))
    if (grepl("\\.bibr$", low) || is_bibr_archive(target)) {
      return(list(kind = "bibr", path = target))
    }
    if (grepl("\\.parquet$", low)) return(list(kind = "nested_parquet", path = target))
    if (grepl("\\.jsonl(\\.zst)?$", low)) return(list(kind = "jsonl", path = target))
    return(NULL)
  }
  if (!is.null(.bibr_table_source_path(target, "paper"))) {
    return(list(kind = "parquet", path = target))
  }
  tables_sub <- file.path(target, "tables")
  if (dir.exists(tables_sub) && !is.null(.bibr_table_source_path(tables_sub, "paper"))) {
    return(list(kind = "parquet", path = tables_sub))
  }
  shards_sub <- file.path(target, "shards")
  if (dir.exists(shards_sub)) {
    if (length(.bibr_sorted_archive_files(shards_sub)) > 0L) {
      return(list(kind = "bibr", path = shards_sub))
    }
    if (length(.bibr_sorted_jsonl_shards(shards_sub)) > 0L) {
      return(list(kind = "jsonl", path = shards_sub))
    }
  }
  if (length(.bibr_sorted_archive_files(target)) > 0L) {
    return(list(kind = "bibr", path = target))
  }
  if (length(.bibr_sorted_jsonl_shards(target)) > 0L) {
    return(list(kind = "jsonl", path = target))
  }
  NULL
}

.bibr_is_corpus_dir_for_read <- function(dir_path) {
  target <- path.expand(dir_path)
  if (!dir.exists(target)) return(FALSE)
  if (!is.null(.bibr_table_source_path(target, "paper"))) return(TRUE)
  if (.bibr_has_plain_paper_files(target)) return(FALSE)
  tables_sub <- file.path(target, "tables")
  if (dir.exists(tables_sub) && !is.null(.bibr_table_source_path(tables_sub, "paper"))) {
    return(TRUE)
  }
  shards_sub <- file.path(target, "shards")
  if (dir.exists(shards_sub)) {
    if (length(.bibr_sorted_archive_files(shards_sub)) > 0L) return(TRUE)
    if (length(.bibr_sorted_jsonl_shards(shards_sub)) > 0L) return(TRUE)
  }
  if (length(.bibr_sorted_part_archive_files(target)) > 0L) return(TRUE)
  length(.bibr_sorted_jsonl_shards(target)) > 0L
}

.bibr_is_corpus_file <- function(fp) {
  grepl("\\.(bibr|jsonl|jsonl\\.zst|parquet)$", tolower(basename(fp)))
}


# ---- Zstandard helpers ------------------------------------------------------

.bibr_is_zstd_file <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  magic <- readBin(con, what = "raw", n = 4L)
  length(magic) == 4L && identical(magic, as.raw(c(0x28, 0xb5, 0x2f, 0xfd)))
}

.bibr_read_lines_maybe_zst <- function(path) {
  compressed <- .bibr_is_zstd_file(path) || grepl("\\.zst$", path, ignore.case = TRUE)
  if (!compressed) {
    return(readLines(path, warn = FALSE, encoding = "UTF-8"))
  }
  if (requireNamespace("archive", quietly = TRUE)) {
    con <- archive::file_read(path, filter = "zstd")
    on.exit(close(con), add = TRUE)
    return(readLines(con, warn = FALSE, encoding = "UTF-8"))
  }
  if (.bibr_arrow_has_zstd()) {
    stream <- arrow::CompressedInputStream$create(path, codec = "zstd")
    on.exit(stream$close(), add = TRUE)
    chunks <- list()
    repeat {
      buf <- stream$Read(1048576L)
      raw_chunk <- as.raw(buf)
      if (!length(raw_chunk)) break
      chunks[[length(chunks) + 1L]] <- raw_chunk
    }
    text <- rawToChar(if (length(chunks)) do.call(c, chunks) else raw(0))
    Encoding(text) <- "UTF-8"
    return(strsplit(text, "\r?\n")[[1L]])
  }
  zstd_bin <- Sys.which("zstd")
  if (nzchar(zstd_bin)) {
    out <- system2(zstd_bin, c("-d", "-c", shQuote(path)), stdout = TRUE, stderr = FALSE)
    status <- attr(out, "status")
    if (is.null(status) || identical(status, 0L)) {
      Encoding(out) <- "UTF-8"
      return(out)
    }
  }
  stop("Reading Zstandard-compressed bibr files (.zst) requires the `archive` ",
       "or `arrow` R package, or a `zstd` command-line binary.", call. = FALSE)
}

.bibr_write_bytes_zst <- function(raw_bytes, dest) {
  if (requireNamespace("archive", quietly = TRUE)) {
    con <- archive::file_write(dest, mode = "wb", filter = "zstd")
    open(con, "wb")
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    writeBin(raw_bytes, con)
    return(invisible(dest))
  }
  if (.bibr_arrow_has_zstd()) {
    stream <- arrow::CompressedOutputStream$create(dest, codec = "zstd")
    on.exit(stream$close(), add = TRUE)
    stream$write(raw_bytes)
    return(invisible(dest))
  }
  zstd_bin <- Sys.which("zstd")
  if (nzchar(zstd_bin)) {
    tmp <- tempfile(fileext = ".jsonl")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(raw_bytes, tmp)
    rc <- system2(zstd_bin, c("-q", "-f", "-3", shQuote(tmp), "-o", shQuote(dest)))
    if (identical(rc, 0L)) return(invisible(dest))
  }
  stop("Writing Zstandard-compressed bibr files (.zst) requires the `archive` ",
       "or `arrow` R package, or a `zstd` command-line binary.", call. = FALSE)
}


# ---- JSONL / JSONL+Zstd corpus reader ---------------------------------------

.bibr_read_jsonl_payloads <- function(path_or_dir) {
  files <- if (dir.exists(path_or_dir)) .bibr_sorted_jsonl_shards(path_or_dir) else path_or_dir
  out <- list()
  for (fp in files) {
    lines <- .bibr_read_lines_maybe_zst(fp)
    for (i in seq_along(lines)) {
      line <- trimws(lines[[i]])
      if (!nzchar(line)) next
      obj <- tryCatch(
        .bibr_parse_json_strict(line, label = paste0(basename(fp), ":", i), preserve_bigints = TRUE),
        error = \(e) {
          if (grepl("NUL", conditionMessage(e), fixed = TRUE)) {
            warning(basename(fp), ":", i,
                    ": skipping JSONL record containing embedded NUL (\\u0000)",
                    call. = FALSE)
            return(NULL)
          }
          stop(e)
        }
      )
      if (is.null(obj)) next
      if (!is.list(obj) || is.null(names(obj))) {
        stop(basename(fp), ":", i, ": expected a JSON object", call. = FALSE)
      }
      out[[length(out) + 1L]] <- obj
    }
  }
  out
}

.bibr_select_payloads <- function(payloads, paper_ids = NULL, deduplicate = TRUE) {
  if (!length(payloads)) return(list())
  wanted <- if (!is.null(paper_ids)) as.character(paper_ids) else NULL
  wanted_env <- if (!is.null(wanted)) {
    env <- new.env(hash = TRUE, parent = emptyenv())
    for (w in wanted) assign(w, TRUE, envir = env)
    env
  } else {
    NULL
  }
  get_pid <- function(p) {
    pid <- p[["paper_id"]]
    if (length(pid) >= 1L && !is.na(pid[[1L]])) as.character(pid[[1L]]) else ""
  }
  if (!isTRUE(deduplicate)) {
    if (is.null(wanted)) return(payloads)
    keep <- Filter(\(p) exists(get_pid(p), envir = wanted_env, inherits = FALSE), payloads)
    ord <- match(vapply(keep, get_pid, character(1)), wanted)
    return(keep[order(ord)])
  }

  by_id_env <- new.env(hash = TRUE, parent = emptyenv())
  order_ids <- list()
  anonymous <- list()
  for (p in payloads) {
    pid <- get_pid(p)
    if (!is.null(wanted_env) && !exists(pid, envir = wanted_env, inherits = FALSE)) next
    if (!nzchar(pid)) {
      anonymous[[length(anonymous) + 1L]] <- p
      next
    }
    if (!exists(pid, envir = by_id_env, inherits = FALSE)) {
      order_ids[[length(order_ids) + 1L]] <- pid
    }
    assign(pid, p, envir = by_id_env) # latest shard wins (--force re-runs)
  }
  if (!is.null(wanted)) {
    res <- list()
    for (w in wanted) {
      if (exists(w, envir = by_id_env, inherits = FALSE)) {
        res[[length(res) + 1L]] <- get(w, envir = by_id_env, inherits = FALSE)
      }
    }
    return(res)
  }
  ord_vec <- if (length(order_ids)) unlist(order_ids, use.names = FALSE) else character(0)
  named_res <- lapply(ord_vec, \(id) get(id, envir = by_id_env, inherits = FALSE))
  c(named_res, anonymous)
}

.bibr_payload_to_paper <- function(payload, include_images = FALSE, label = "<corpus>") {
  payload <- .bibr_untag_bigints(payload)
  if (!is.null(payload[["schema_version"]])) {
    return(.read_bibr12_from_list(payload, include_images = include_images, label = label))
  }
  # Fallback for legacy v10 exports without root schema_version
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  jsonlite::write_json(payload, tmp, auto_unbox = TRUE, null = "null", na = "null")
  .read_bibr(tmp, include_images = include_images)
}

.bibr_read_jsonl_corpus <- function(path_or_dir,
                                    paper_ids = NULL,
                                    include_images = FALSE,
                                    deduplicate = TRUE,
                                    raw = FALSE) {
  payloads <- .bibr_read_jsonl_payloads(path_or_dir)
  selected <- .bibr_select_payloads(payloads, paper_ids = paper_ids, deduplicate = deduplicate)
  if (!length(selected)) {
    return(if (isTRUE(raw)) stats::setNames(list(), character(0)) else paperlist())
  }
  if (isTRUE(raw)) {
    ids <- vapply(selected, \(p) as.character(p[["paper_id"]] %||% ""), character(1))
    return(stats::setNames(selected, ids))
  }
  label <- basename(path_or_dir)
  papers <- lapply(selected, \(p) {
    .bibr_payload_to_paper(p, include_images = include_images, label = label)
  })
  paperlist(papers)
}


# ---- Parquet corpus & nested Parquet reader (optional arrow) ----------------

.bibr_require_arrow <- function() {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("Reading bibr Parquet files requires the `arrow` package. ",
         "Install it with install.packages(\"arrow\").", call. = FALSE)
  }
}

# Normalize an R value read from Arrow/Parquet into the plain list/scalar shape
# produced by jsonlite::read_json(simplifyVector = FALSE).
.bibr_arrow_val <- function(v) {
  if (is.null(v)) return(NULL)
  if (is.raw(v)) return(v)
  if (inherits(v, "POSIXt")) {
    if (length(v) == 1L && is.na(v)) return(NULL)
    sec <- as.numeric(as.POSIXct(v, tz = "UTC"))
    us_total <- round(sec * 1e6)
    whole_sec <- floor(us_total / 1e6)
    frac_us <- as.integer(round(us_total - whole_sec * 1e6))
    if (frac_us >= 1000000L) {
      whole_sec <- whole_sec + 1
      frac_us <- 0L
    }
    base <- format(as.POSIXct(whole_sec, origin = "1970-01-01", tz = "UTC"),
                   "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    return(if (frac_us == 0L) paste0(base, "Z") else sprintf("%s.%06dZ", base, frac_us))
  }
  if (is.data.frame(v)) {
    return(.bibr_df_to_records(v))
  }
  if (inherits(v, "arrow_list") || is.list(v)) {
    if (!length(v)) return(list())
    if (!is.null(names(v))) {
      out <- lapply(v, .bibr_arrow_val)
      return(out)
    }
    return(lapply(as.list(v), .bibr_arrow_cell))
  }
  if (length(v) == 1L) {
    if (is.na(v)) return(NULL)
    return(v)
  }
  if (!length(v)) return(list())
  as.list(v)
}

# A cell of an Arrow list column is always a JSON array, even with one element
.bibr_arrow_cell <- function(x) {
  if (is.atomic(x) && !is.null(x) && !is.raw(x)) {
    lapply(as.list(x), .bibr_arrow_val)
  } else {
    .bibr_arrow_val(x)
  }
}

.bibr_df_to_records <- function(df) {
  n <- NROW(df)
  if (n == 0L) return(list())
  cols <- names(df)
  # Pre-extract column vectors/lists once (avoids slow per-row data.frame indexing)
  col_data <- lapply(cols, \(nm) df[[nm]])
  names(col_data) <- cols
  lapply(seq_len(n), \(i) {
    # Pre-allocated list already holds NULL at every slot; assigning NULL via
    # rec[[j]] <- NULL would delete the slot and shift subsequent indices in R.
    rec <- stats::setNames(vector("list", length(cols)), cols)
    for (j in seq_along(cols)) {
      col <- col_data[[j]]
      cell <- if (is.data.frame(col)) {
        .bibr_df_to_records(col[i, , drop = FALSE])[[1L]]
      } else if (is.list(col)) {
        .bibr_arrow_cell(col[[i]])
      } else {
        .bibr_arrow_val(col[[i]])
      }
      if (!is.null(cell)) rec[[j]] <- cell
    }
    rec
  })
}

.bibr_clean_match_row <- function(row) {
  for (lk in c("author", "editor")) {
    people <- row[[lk]]
    if (is.list(people) && length(people) > 0L) {
      row[[lk]] <- lapply(people, \(person) {
        if (!is.list(person)) return(person)
        person[!vapply(person, is.null, logical(1))]
      })
    }
  }
  row
}

.bibr_read_parquet_file <- function(path, paper_ids = NULL, col_select = NULL) {
  .bibr_require_arrow()
  if (is.null(paper_ids)) {
    tbl <- if (is.null(col_select)) {
      arrow::read_parquet(path, as_data_frame = TRUE)
    } else {
      arrow::read_parquet(path, col_select = dplyr::all_of(col_select), as_data_frame = TRUE)
    }
    return(as.data.frame(tbl))
  }
  ds <- arrow::open_dataset(path, format = "parquet")
  q <- dplyr::filter(ds, .data$paper_id %in% paper_ids)
  if (!is.null(col_select)) {
    q <- dplyr::select(q, dplyr::all_of(col_select))
  }
  # Scanner$create()$ToTable() preserves file/row-group row order for filtered reads
  as.data.frame(arrow::Scanner$create(q)$ToTable())
}

.bibr_list_parquet_ids <- function(tables_dir) {
  src <- .bibr_table_source_path(tables_dir, "paper")
  if (is.null(src)) return(character(0))
  if (!dir.exists(src)) {
    df <- .bibr_read_parquet_file(src, col_select = "paper_id")
    ids <- as.character(df$paper_id)
    return(unique(ids[!is.na(ids) & nzchar(ids)]))
  }
  seen <- character(0)
  for (part in .bibr_sorted_parquet_parts(src)) {
    df <- .bibr_read_parquet_file(part, col_select = "paper_id")
    ids <- as.character(df$paper_id)
    ids <- ids[!is.na(ids) & nzchar(ids)]
    seen <- c(seen, setdiff(ids, seen))
  }
  seen
}

.bibr_read_table_by_paper <- function(tables_dir,
                                      table_name,
                                      paper_ids = NULL,
                                      winning_shards = NULL) {
  src <- .bibr_table_source_path(tables_dir, table_name)
  if (is.null(src)) return(list())
  group_records <- function(df) {
    if (!NROW(df)) return(list())
    recs <- .bibr_df_to_records(df)
    pids <- as.character(df$paper_id)
    split(recs, factor(pids, levels = unique(pids)))
  }
  if (!dir.exists(src)) {
    df <- .bibr_read_parquet_file(src, paper_ids = paper_ids)
    return(group_records(df))
  }
  by_paper <- list()
  for (part in .bibr_sorted_parquet_parts(src)) {
    shard_bn <- basename(part)
    shard_pids <- if (!is.null(winning_shards)) {
      names(winning_shards)[winning_shards == shard_bn]
    } else {
      paper_ids
    }
    if (!is.null(winning_shards) && !length(shard_pids)) next
    df <- .bibr_read_parquet_file(part, paper_ids = shard_pids)
    if (!NROW(df)) next
    shard_groups <- group_records(df)
    for (pid in names(shard_groups)) {
      by_paper[[pid]] <- shard_groups[[pid]] # newest shard wins (--force)
    }
  }
  by_paper
}

.bibr_read_paper_table_with_shards <- function(tables_dir, paper_ids = NULL) {
  src <- .bibr_table_source_path(tables_dir, "paper")
  if (is.null(src)) return(list(by_paper = list(), winning_shards = NULL))
  group_records <- function(df) {
    if (!NROW(df)) return(list())
    recs <- .bibr_df_to_records(df)
    pids <- as.character(df$paper_id)
    split(recs, factor(pids, levels = unique(pids)))
  }
  if (!dir.exists(src)) {
    df <- .bibr_read_parquet_file(src, paper_ids = paper_ids)
    return(list(by_paper = group_records(df), winning_shards = NULL))
  }
  by_paper <- list()
  winning <- character(0)
  for (part in .bibr_sorted_parquet_parts(src)) {
    shard_bn <- basename(part)
    df <- .bibr_read_parquet_file(part, paper_ids = paper_ids)
    if (!NROW(df)) next
    shard_groups <- group_records(df)
    for (pid in names(shard_groups)) {
      by_paper[[pid]] <- shard_groups[[pid]]
      winning[[pid]] <- shard_bn
    }
  }
  list(by_paper = by_paper, winning_shards = winning)
}

.bibr_extraction_table_paths <- list(
  extraction_pages = c("extraction", "pages"),
  extraction_float_parts = c("extraction", "float_parts"),
  extraction_text_regions = c("extraction", "text_regions"),
  extraction_section_classification = c("extraction", "diagnostics", "section_classification"),
  extraction_xref_tier = c("extraction", "diagnostics", "xref_tier"),
  extraction_consolidation = c("extraction", "diagnostics", "consolidation"),
  extraction_verification = c("extraction", "diagnostics", "verification"),
  extraction_validation_issues = c("extraction", "validation", "issues"),
  extraction_warnings = c("extraction", "warnings")
)

.bibr_apply_model_extras <- function(obj, extra) {
  if (!is.list(obj) || is.null(names(obj)) || !is.list(extra)) return(obj)
  unk <- extra[["u"]]
  if (is.list(unk) && !is.null(names(unk))) {
    for (k in names(unk)) {
      if (is.null(unk[[k]])) obj[k] <- list(NULL) else obj[[k]] <- unk[[k]]
    }
  }
  nested <- extra[["n"]]
  if (is.list(nested) && !is.null(names(nested))) {
    for (fname in names(nested)) {
      sub_extra <- nested[[fname]]
      target <- obj[[fname]]
      if (is.list(target) && is.null(names(target)) && is.list(sub_extra) && !is.null(names(sub_extra))) {
        for (idx_str in names(sub_extra)) {
          idx <- suppressWarnings(as.integer(idx_str)) + 1L
          if (!is.na(idx) && idx >= 1L && idx <= length(target) &&
              is.list(target[[idx]]) && !is.null(names(target[[idx]]))) {
            target[[idx]] <- .bibr_apply_model_extras(target[[idx]], sub_extra[[idx_str]])
          }
        }
        obj[[fname]] <- target
      } else if (is.list(target) && !is.null(names(target)) && is.list(sub_extra)) {
        obj[[fname]] <- .bibr_apply_model_extras(target, sub_extra)
      }
    }
  }
  obj
}

.bibr_apply_paper_extras <- function(payload, extras) {
  if (!is.list(extras) || is.null(names(extras))) return(payload)

  root_unk <- extras[["root"]]
  if (is.list(root_unk) && !is.null(names(root_unk))) {
    for (k in names(root_unk)) {
      if (is.null(root_unk[[k]])) payload[k] <- list(NULL) else payload[[k]] <- root_unk[[k]]
    }
  }

  if (is.list(extras[["source"]]) && is.list(payload[["source"]])) {
    payload[["source"]] <- .bibr_apply_model_extras(payload[["source"]], extras[["source"]])
  }
  if (is.list(extras[["metadata"]]) && is.list(payload[["metadata"]])) {
    payload[["metadata"]] <- .bibr_apply_model_extras(payload[["metadata"]], extras[["metadata"]])
  }

  tbl_extras <- extras[["tables"]]
  if (is.list(tbl_extras) && !is.null(names(tbl_extras))) {
    for (tname in names(tbl_extras)) {
      rows <- payload[[tname]]
      row_map <- tbl_extras[[tname]]
      if (is.list(rows) && is.null(names(rows)) && is.list(row_map) && !is.null(names(row_map))) {
        for (idx_str in names(row_map)) {
          idx <- suppressWarnings(as.integer(idx_str)) + 1L
          if (!is.na(idx) && idx >= 1L && idx <= length(rows) &&
              is.list(rows[[idx]]) && !is.null(names(rows[[idx]]))) {
            rows[[idx]] <- .bibr_apply_model_extras(rows[[idx]], row_map[[idx_str]])
          }
        }
        payload[[tname]] <- rows
      }
    }
  }

  ext <- payload[["extraction"]]
  if (!is.list(ext) || is.null(names(ext))) return(payload)

  ext_nested <- extras[["ext_nested"]]
  if (is.list(ext_nested) && !is.null(names(ext_nested))) {
    for (key in names(ext_nested)) {
      unk <- ext_nested[[key]]
      if (!is.list(unk) || is.null(names(unk))) next
      if (identical(key, "diagnostics.paper_classification")) {
        if (is.list(ext[["diagnostics"]]) && is.list(ext[["diagnostics"]][["paper_classification"]])) {
          for (uk in names(unk)) {
            if (is.null(unk[[uk]])) {
              ext[["diagnostics"]][["paper_classification"]][uk] <- list(NULL)
            } else {
              ext[["diagnostics"]][["paper_classification"]][[uk]] <- unk[[uk]]
            }
          }
        }
      } else if (is.list(ext[[key]]) && !is.null(names(ext[[key]]))) {
        for (uk in names(unk)) {
          if (is.null(unk[[uk]])) ext[[key]][uk] <- list(NULL) else ext[[key]][[uk]] <- unk[[uk]]
        }
      }
    }
  }

  ext_fields <- extras[["ext_fields"]]
  if (is.list(ext_fields) && !is.null(names(ext_fields)) && is.list(ext[["fields"]])) {
    for (fname in names(ext_fields)) {
      rec <- ext[["fields"]][[fname]]
      if (is.list(rec) && !is.null(names(rec))) {
        ext[["fields"]][[fname]] <- .bibr_apply_model_extras(rec, ext_fields[[fname]])
      }
    }
  }

  payload[["extraction"]] <- ext

  ext_tables <- extras[["ext_tables"]]
  if (is.list(ext_tables) && !is.null(names(ext_tables))) {
    for (tname in names(ext_tables)) {
      path <- .bibr_extraction_table_paths[[tname]]
      row_map <- ext_tables[[tname]]
      if (is.null(path) || !is.list(row_map) || is.null(names(row_map))) next
      rows <- .bibr_get_nested(payload, path)
      if (is.list(rows) && is.null(names(rows))) {
        for (idx_str in names(row_map)) {
          idx <- suppressWarnings(as.integer(idx_str)) + 1L
          if (!is.na(idx) && idx >= 1L && idx <= length(rows) &&
              is.list(rows[[idx]]) && !is.null(names(rows[[idx]]))) {
            rows[[idx]] <- .bibr_apply_model_extras(rows[[idx]], row_map[[idx_str]])
          }
        }
        payload <- .bibr_set_nested(payload, path, rows)
      }
    }
  }

  payload
}

.bibr_reconstruct_paper_list <- function(paper_row, table_rows, include_images = FALSE) {
  extra_raw <- paper_row[["extraction_extra_json"]]
  extra <- if (is.character(extra_raw) && length(extra_raw) == 1L && nzchar(extra_raw)) {
    .bibr_parse_json_strict(extra_raw, label = "extraction_extra_json", preserve_bigints = TRUE)
  } else {
    list()
  }
  present <- as.character(unlist(extra[["_present"]]))

  source_obj <- stats::setNames(
    lapply(.bibr_corpus_source_fields, \(k) paper_row[[k]]),
    .bibr_corpus_source_fields
  )
  meta_obj <- stats::setNames(
    lapply(.bibr_corpus_metadata_fields, \(k) paper_row[[k]]),
    .bibr_corpus_metadata_fields
  )
  if (is.null(meta_obj$keywords)) meta_obj$keywords <- list()

  img_by_fig_id <- list()
  if (isTRUE(include_images)) {
    for (img in table_rows[["figure_image"]] %||% list()) {
      fid <- img[["figure_id"]]
      media <- img[["media_type"]]
      raw_bytes <- img[["image_bytes"]]
      if (!is.null(fid) && is.character(media) && nzchar(media) && is.raw(raw_bytes)) {
        b64 <- base64enc::base64encode(raw_bytes)
        img_by_fig_id[[as.character(as.integer(fid))]] <- paste0("data:", media, ";base64,", b64)
      }
    }
  }

  payload <- list(
    paper_id = as.character(paper_row[["paper_id"]]),
    schema_version = as.character(paper_row[["schema_version"]] %||% "13.0"),
    source = source_obj,
    metadata = meta_obj
  )

  for (tname in .bibr_corpus_content_tables) {
    raw_rows <- table_rows[[tname]] %||% list()
    clean_rows <- lapply(raw_rows, \(r) {
      r[["paper_id"]] <- NULL
      if (identical(tname, "figure") && isTRUE(include_images) && is.null(r[["image"]])) {
        fid <- r[["figure_id"]]
        if (!is.null(fid)) {
          key <- as.character(as.integer(fid))
          if (key %in% names(img_by_fig_id)) r[["image"]] <- img_by_fig_id[[key]]
        }
      }
      if (tname %in% c("bib_match", "metadata_match")) {
        r <- .bibr_clean_match_row(r)
      }
      r
    })
    payload[[tname]] <- clean_rows
  }

  # Reassemble extraction block
  extraction <- list(
    producer = list(
      name = paper_row[["producer"]] %||% "bibr",
      version = paper_row[["producer_version"]] %||% "0.0.0",
      build_sha = paper_row[["producer_build_sha"]]
    )
  )
  if ("converter" %in% present || !is.null(paper_row[["converter"]])) {
    if (!is.null(paper_row[["converter"]])) {
      extraction$converter <- list(
        name = paper_row[["converter"]],
        version = paper_row[["converter_version"]] %||% "",
        build_sha = paper_row[["converter_build_sha"]]
      )
    } else {
      extraction["converter"] <- list(NULL)
    }
  }
  completed_at <- extra[["_completed_at_raw"]]
  if (!is.character(completed_at) || length(completed_at) != 1L || !nzchar(completed_at)) {
    completed_at <- if (!is.null(paper_row[["completed_at"]])) as.character(paper_row[["completed_at"]]) else NULL
  }
  if (!is.null(completed_at)) {
    extraction$completed_at <- completed_at
  }
  if (any(!vapply(paper_row[c("ocr_backend", "ocr_model", "ocr_profile")], is.null, logical(1)))) {
    extraction$ocr <- list(
      backend = paper_row[["ocr_backend"]],
      model = paper_row[["ocr_model"]],
      profile = paper_row[["ocr_profile"]]
    )
  } else if ("ocr" %in% present) {
    extraction["ocr"] <- list(NULL)
  }
  if (any(!vapply(paper_row[c("llm_provider", "llm_model", "llm_backend")], is.null, logical(1)))) {
    extraction$llm <- list(
      provider = paper_row[["llm_provider"]],
      model = paper_row[["llm_model"]],
      backend = paper_row[["llm_backend"]]
    )
  } else if ("llm" %in% present) {
    extraction["llm"] <- list(NULL)
  }
  if (!is.null(paper_row[["ref_seg"]])) {
    settings <- list(
      ref_seg = paper_row[["ref_seg"]],
      ref_parse = paper_row[["ref_parse"]],
      crossref_enrich = paper_row[["crossref_enrich"]],
      consolidate = paper_row[["consolidate"]]
    )
    for (opt_k in c("native_text_header_footer", "native_text_formula_number", "mode")) {
      if (!is.null(paper_row[[opt_k]])) settings[[opt_k]] <- paper_row[[opt_k]]
    }
    if ("settings_models" %in% names(extra)) settings$models <- extra[["settings_models"]]
    extraction$settings <- settings
  }
  if (!is.null(paper_row[["total_seconds"]]) || "timings_stages" %in% names(extra)) {
    extraction$timings <- list(
      stages = extra[["timings_stages"]],
      total_seconds = paper_row[["total_seconds"]]
    )
  }
  if ("usage" %in% names(extra)) extraction$usage <- extra[["usage"]]
  if (!is.null(paper_row[["enrichment_complete"]])) {
    extraction$enrichment <- list(
      complete = isTRUE(paper_row[["enrichment_complete"]]),
      refs_enriched = paper_row[["refs_enriched"]] %||% 0L,
      refs_total = paper_row[["refs_total"]] %||% 0L
    )
  }
  if ("identity" %in% names(extra)) extraction$identity <- extra[["identity"]]

  has_diag <- "diagnostics" %in% present ||
    !is.null(paper_row[["references_complete"]]) ||
    !is.null(paper_row[["text_quality"]]) ||
    !is.null(paper_row[["paper_type_confidence"]]) ||
    !is.null(paper_row[["oecd_confidence"]]) ||
    "diagnostics_extra" %in% names(extra)
  if (has_diag) {
    diag <- list(
      text_quality = paper_row[["text_quality"]],
      references_complete = if (!is.null(paper_row[["references_complete"]])) {
        isTRUE(paper_row[["references_complete"]])
      } else {
        TRUE
      },
      ref_seg_fallback_used = isTRUE(paper_row[["ref_seg_fallback_used"]])
    )
    diag_map <- c(
      section_classification = "extraction_section_classification",
      xref_tier = "extraction_xref_tier",
      consolidation = "extraction_consolidation",
      verification = "extraction_verification"
    )
    for (sub_k in names(diag_map)) {
      raw_sub <- table_rows[[diag_map[[sub_k]]]] %||% list()
      if (length(raw_sub) || paste0("diagnostics.", sub_k) %in% present) {
        diag[[sub_k]] <- lapply(raw_sub, \(r) {
          r[["paper_id"]] <- NULL
          if (identical(sub_k, "section_classification") && !isTRUE(r[["header_supplied"]])) {
            r[["header_supplied"]] <- NULL
          } else if (identical(sub_k, "consolidation")) {
            for (opt in c("expected", "receipt")) if (is.null(r[[opt]])) r[[opt]] <- NULL
          } else if (identical(sub_k, "verification")) {
            for (opt in c("volume", "issue", "first_page", "last_page")) {
              if (is.null(r[[opt]])) r[[opt]] <- NULL
            }
          }
          r
        })
      }
    }
    if ("diagnostics.paper_classification" %in% present ||
        !is.null(paper_row[["paper_type_confidence"]]) ||
        !is.null(paper_row[["oecd_confidence"]])) {
      diag$paper_classification <- list(
        paper_type_confidence = paper_row[["paper_type_confidence"]],
        oecd_confidence = paper_row[["oecd_confidence"]]
      )
    }
    if (is.list(extra[["diagnostics_extra"]])) {
      for (dk in names(extra[["diagnostics_extra"]])) {
        if (is.null(extra[["diagnostics_extra"]][[dk]])) {
          diag[dk] <- list(NULL)
        } else {
          diag[[dk]] <- extra[["diagnostics_extra"]][[dk]]
        }
      }
    }
    extraction$diagnostics <- diag
  }

  raw_fields <- table_rows[["extraction_fields"]] %||% list()
  if (length(raw_fields)) {
    fields_dict <- list()
    for (r in raw_fields) {
      rec <- list(
        state = r[["state"]],
        source = r[["source"]],
        issues = r[["issues"]] %||% list()
      )
      if (!is.null(r[["rule"]])) rec$rule <- r[["rule"]]
      fields_dict[[as.character(r[["field"]])]] <- rec
    }
    extraction$fields <- fields_dict
  }

  if ("qualification" %in% names(extra)) extraction$qualification <- extra[["qualification"]]

  if (!is.null(paper_row[["validation_errors"]])) {
    raw_issues <- table_rows[["extraction_validation_issues"]] %||% list()
    clean_issues <- lapply(raw_issues, \(r) {
      r[["paper_id"]] <- NULL
      for (opt in c("count", "origin_stage", "evidence_ids", "blocking")) {
        if (is.null(r[[opt]])) r[[opt]] <- NULL
      }
      r
    })
    extraction$validation <- list(
      errors = paper_row[["validation_errors"]],
      warnings = paper_row[["validation_warnings"]] %||% 0L,
      blocking = paper_row[["validation_blocking"]] %||% 0L,
      promotable = isTRUE(paper_row[["validation_promotable"]]),
      issues = clean_issues
    )
  }

  extraction$warnings <- lapply(table_rows[["extraction_warnings"]] %||% list(), \(r) {
    r[["paper_id"]] <- NULL
    r
  })

  ext_map <- c(
    pages = "extraction_pages",
    float_parts = "extraction_float_parts",
    text_regions = "extraction_text_regions"
  )
  for (ek in names(ext_map)) {
    raw_ext <- table_rows[[ext_map[[ek]]]] %||% list()
    if (length(raw_ext) || ek %in% present) {
      extraction[[ek]] <- lapply(raw_ext, \(r) {
        r[["paper_id"]] <- NULL
        if (identical(ek, "pages")) {
          for (opt in c("source", "ocr_backend", "read_as")) if (is.null(r[[opt]])) r[[opt]] <- NULL
        }
        r
      })
    }
  }

  for (xk in c("regions", "trace")) {
    if (xk %in% names(extra)) extraction[[xk]] <- extra[[xk]]
  }
  if (is.list(extra[["unknown"]])) {
    for (uk in names(extra[["unknown"]])) {
      if (is.null(extra[["unknown"]][[uk]])) {
        extraction[uk] <- list(NULL)
      } else {
        extraction[[uk]] <- extra[["unknown"]][[uk]]
      }
    }
  }

  payload$extraction <- extraction
  if (is.list(extra[["_paper_extras"]])) {
    payload <- .bibr_apply_paper_extras(payload, extra[["_paper_extras"]])
  }
  payload
}

.bibr_read_parquet_corpus <- function(tables_dir,
                                      paper_ids = NULL,
                                      include_images = FALSE,
                                      raw = FALSE) {
  parent <- .bibr_read_paper_table_with_shards(tables_dir, paper_ids = paper_ids)
  paper_by_id <- parent$by_paper
  winning_shards <- parent$winning_shards
  if (!length(paper_by_id)) {
    return(if (isTRUE(raw)) stats::setNames(list(), character(0)) else paperlist())
  }

  ordered_ids <- if (!is.null(paper_ids)) {
    paper_ids[paper_ids %in% names(paper_by_id)]
  } else {
    names(paper_by_id)
  }
  if (!length(ordered_ids)) {
    return(if (isTRUE(raw)) stats::setNames(list(), character(0)) else paperlist())
  }

  if (!is.null(winning_shards)) {
    winning_shards <- winning_shards[ordered_ids]
  }

  table_names <- c(.bibr_corpus_content_tables, .bibr_corpus_extraction_tables)
  if (isTRUE(include_images)) table_names <- c(table_names, "figure_image")

  all_tables <- stats::setNames(
    lapply(table_names, \(tn) {
      .bibr_read_table_by_paper(
        tables_dir,
        tn,
        paper_ids = ordered_ids,
        winning_shards = winning_shards
      )
    }),
    table_names
  )

  payloads <- stats::setNames(
    lapply(ordered_ids, \(pid) {
      rows_for_p <- paper_by_id[[pid]]
      paper_row <- rows_for_p[[length(rows_for_p)]]
      per_paper <- stats::setNames(
        lapply(table_names, \(tn) all_tables[[tn]][[pid]] %||% list()),
        table_names
      )
      .bibr_reconstruct_paper_list(paper_row, per_paper, include_images = include_images)
    }),
    ordered_ids
  )
  if (isTRUE(raw)) return(payloads)

  label <- basename(tables_dir)
  papers <- lapply(unname(payloads), \(payload) {
    .read_bibr12_from_list(payload, include_images = include_images, label = label)
  })
  paperlist(papers)
}

.bibr_normalize_nested_row <- function(row) {
  extra_raw <- row[["extra_json"]]
  row[["extra_json"]] <- NULL
  if ("extraction_json" %in% names(row)) {
    raw_ext <- row[["extraction_json"]]
    row[["extraction_json"]] <- NULL
    row[["extraction"]] <- if (is.character(raw_ext) && length(raw_ext) == 1L && nzchar(raw_ext)) {
      .bibr_parse_json_strict(raw_ext, label = "extraction_json", preserve_bigints = TRUE)
    } else {
      NULL
    }
  } else {
    for (jc in c("source", "metadata", "extraction")) {
      v <- row[[jc]]
      if (is.character(v) && length(v) == 1L && nzchar(v)) {
        row[[jc]] <- .bibr_parse_json_strict(v, label = jc, preserve_bigints = TRUE)
      }
    }
  }
  for (tk in .bibr_corpus_content_tables) {
    items <- row[[tk]]
    if (is.null(items)) {
      row[[tk]] <- list()
    } else if (tk %in% c("bib_match", "metadata_match") && is.list(items)) {
      row[[tk]] <- lapply(items, \(it) if (is.list(it)) .bibr_clean_match_row(it) else it)
    }
  }
  if (is.character(extra_raw) && length(extra_raw) == 1L && nzchar(extra_raw)) {
    parsed_extra <- .bibr_parse_json_strict(extra_raw, label = "extra_json", preserve_bigints = TRUE)
    if (is.list(parsed_extra)) {
      row <- .bibr_apply_paper_extras(row, parsed_extra)
    }
  }
  row
}

.bibr_read_nested_parquet <- function(path,
                                      paper_ids = NULL,
                                      include_images = FALSE,
                                      deduplicate = TRUE,
                                      raw = FALSE) {
  df <- .bibr_read_parquet_file(path, paper_ids = paper_ids)
  if (!NROW(df)) {
    return(if (isTRUE(raw)) stats::setNames(list(), character(0)) else paperlist())
  }
  rows <- lapply(.bibr_df_to_records(df), .bibr_normalize_nested_row)
  selected <- .bibr_select_payloads(rows, paper_ids = paper_ids, deduplicate = deduplicate)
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
