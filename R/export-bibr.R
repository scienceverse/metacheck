# bibr export helpers ----
#
# Reference-manager exports (BibTeX, RIS, CSL-JSON) mirroring bibr's citation
# exporter, plus lossless compact JSONL / JSONL+Zstd corpus export.

# bib_type -> c(csl, bibtex, ris)
.bibr_ref_types <- list(
  journal_article  = c(csl = "article-journal",  bibtex = "article",       ris = "JOUR"),
  article          = c(csl = "article-journal",  bibtex = "article",       ris = "JOUR"),
  book             = c(csl = "book",             bibtex = "book",          ris = "BOOK"),
  book_chapter     = c(csl = "chapter",          bibtex = "incollection",  ris = "CHAP"),
  conference_paper = c(csl = "paper-conference", bibtex = "inproceedings", ris = "CPAPER"),
  report           = c(csl = "report",           bibtex = "techreport",    ris = "RPRT"),
  thesis           = c(csl = "thesis",           bibtex = "phdthesis",     ris = "THES"),
  dataset          = c(csl = "dataset",          bibtex = "misc",          ris = "DATA"),
  software         = c(csl = "software",         bibtex = "misc",          ris = "COMP"),
  preprint         = c(csl = "article",          bibtex = "misc",          ris = "UNPB"),
  other            = c(csl = "document",         bibtex = "misc",          ris = "GEN")
)

.bibr_ref_months <- c(
  "jan", "feb", "mar", "apr", "may", "jun",
  "jul", "aug", "sep", "oct", "nov", "dec"
)

.bibr_ref_service_names <- c(
  crossref    = "Crossref",
  openalex    = "OpenAlex",
  datacite    = "DataCite",
  `doi.org`   = "doi.org",
  openlibrary = "Open Library",
  ror         = "ROR"
)

.bibr_ref_notice_words <- list(
  retraction         = c("retraction", "retracted"),
  partial_retraction = c("partial retraction", "partly retracted"),
  withdrawal         = c("withdrawal", "withdrawn"),
  removal            = c("removal", "removed")
)


#' Export paper references as BibTeX
#'
#' Renders the reference list (`paper$bib`, enriched with v13 `bib_author` and
#' optionally `bib_match` / `bib_check`) of a `paper` or `paperlist` as a
#' BibTeX string with deterministic, unique cite keys and escaped special
#' characters.
#'
#' @param paper a `paper` or `paperlist` object
#' @param prefer `"printed"` (the default) writes each reference as printed in
#'   the paper; `"record"` prefers matched registry values from `bib_match`
#' @param check_note if `TRUE` (the default), appends `bib_check` warning notes
#'   (such as unregistered DOIs or retraction notices) when `bib_check` rows
#'   are present
#'
#' @returns a length-1 character string containing the BibTeX entries (or `""`
#'   when there are no references)
#' @export
#'
#' @examples
#' cat(paper_to_bibtex(demopaper()))
paper_to_bibtex <- function(paper,
                            prefer = c("printed", "record"),
                            check_note = TRUE) {
  prefer <- match.arg(prefer)
  entries <- .bibr_collect_ref_entries(paper, prefer = prefer, check_note = check_note)
  if (!length(entries)) return("")
  blocks <- vapply(entries, .bibr_format_bibtex_entry, character(1))
  paste0(paste(blocks, collapse = "\n\n"), "\n")
}


#' Export paper references as RIS
#'
#' Renders the reference list of a `paper` or `paperlist` as an RIS string
#' suitable for import into Zotero, EndNote, Mendeley, or Covidence.
#'
#' @inheritParams paper_to_bibtex
#'
#' @returns a length-1 character string containing the RIS records (or `""`
#'   when there are no references)
#' @export
#'
#' @examples
#' cat(paper_to_ris(demopaper()))
paper_to_ris <- function(paper,
                         prefer = c("printed", "record"),
                         check_note = TRUE) {
  prefer <- match.arg(prefer)
  entries <- .bibr_collect_ref_entries(paper, prefer = prefer, check_note = check_note)
  if (!length(entries)) return("")
  blocks <- vapply(entries, .bibr_format_ris_entry, character(1))
  paste0(paste(blocks, collapse = "\n\n"), "\n")
}


#' Export paper references as CSL-JSON
#'
#' Converts the reference list of a `paper` or `paperlist` into a list of
#' CSL-JSON item lists (ready for `jsonlite::toJSON(..., auto_unbox = TRUE)`,
#' Zotero, Pandoc, or citeproc).
#'
#' @inheritParams paper_to_bibtex
#'
#' @returns a list of named lists, one per reference
#' @export
#'
#' @examples
#' items <- paper_to_csl_json(demopaper())
#' length(items)
paper_to_csl_json <- function(paper,
                              prefer = c("printed", "record"),
                              check_note = TRUE) {
  prefer <- match.arg(prefer)
  entries <- .bibr_collect_ref_entries(paper, prefer = prefer, check_note = check_note)
  lapply(entries, .bibr_format_csl_item)
}


#' Export paper references to BibTeX, RIS, or CSL-JSON
#'
#' Exports the reference list of a `paper` or `paperlist` in BibTeX, RIS, or
#' CSL-JSON format, optionally writing the output to `path`.
#'
#' @inheritParams paper_to_bibtex
#' @param format output format: `"auto"` (the default, inferred from `path`'s
#'   extension `.bib`, `.ris`, or `.json`, falling back to `"bibtex"`),
#'   `"bibtex"` (`"bib"`), `"ris"`, or `"csl-json"` (`"csl"`, `"json"`)
#' @param path optional destination file path; if supplied, writes UTF-8 text
#'   to `path` (creating parent directories as needed) and returns the text
#'   invisibly
#'
#' @returns character scalar containing the rendered references (invisibly when
#'   `path` is provided)
#' @export
#'
#' @examples
#' out <- tempfile(fileext = ".bib")
#' on.exit(unlink(out), add = TRUE)
#' export_references(demopaper(), path = out)
#' file.exists(out)
export_references <- function(paper,
                              format = "auto",
                              path = NULL,
                              prefer = c("printed", "record"),
                              check_note = TRUE) {
  prefer <- match.arg(prefer)
  fmt <- .bibr_normalize_ref_format(format, path)
  text <- switch(
    fmt,
    bibtex = paper_to_bibtex(paper, prefer = prefer, check_note = check_note),
    ris = paper_to_ris(paper, prefer = prefer, check_note = check_note),
    `csl-json` = paste0(
      jsonlite::toJSON(
        paper_to_csl_json(paper, prefer = prefer, check_note = check_note),
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null"
      ),
      "\n"
    )
  )
  if (!is.null(path)) {
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    con <- file(path, open = "wb")
    on.exit(close(con), add = TRUE)
    writeBin(charToRaw(enc2utf8(text)), con)
    return(invisible(text))
  }
  text
}


#' Write papers as a bibr JSONL or JSONL+Zstd corpus archive
#'
#' Serialises a `paper` or `paperlist` in compact one-paper-per-line NDJSON
#' (`.jsonl`) or Zstandard-compressed `.jsonl.zst` format, either as a single
#' file or as chunked `part-NNNNN.jsonl.zst` shards matching `bibr batch`.
#'
#' @param paper a `paper` or `paperlist` object
#' @param path destination file path (or destination directory when
#'   `shard_size` is provided)
#' @param schema_version `"13.0"` (the default) or `"12.0"`
#' @param compress whether to Zstd-compress the output. `NULL` (the default)
#'   compresses when `path` ends with `.zst` (or always `TRUE` in sharded mode)
#' @param shard_size optional positive integer number of papers per shard; when
#'   set, `path` is created as a directory and written as `part-00001.jsonl.zst`
#'   (or `.jsonl` when `compress = FALSE`)
#'
#' @returns invisibly, the path (or character vector of shard paths) written
#' @export
#'
#' @examples
#' tmp <- tempfile(fileext = ".jsonl")
#' on.exit(unlink(tmp), add = TRUE)
#' write_bibr_jsonl(demopaper(), tmp, schema_version = "13.0", compress = FALSE)
#' read_bibr_corpus(tmp)[[1]]$paper_id
write_bibr_jsonl <- function(paper,
                             path,
                             schema_version = "13.0",
                             compress = NULL,
                             shard_size = NULL,
                             sidecar = FALSE) {
  if (!schema_version %in% c("12.0", "13.0")) {
    stop("schema_version must be \"12.0\" or \"13.0\"", call. = FALSE)
  }
  papers <- if (.is_paper(paper)) list(paper) else if (.is_paper_list(paper)) unclass(paper) else {
    stop("paper must be a paper or paperlist object", call. = FALSE)
  }
  extras_by_id <- list()
  lines <- vapply(papers, \(p) {
    payload <- .paper_to_bibr12(p, schema_version)
    extras <- attr(payload, "v126_extras")
    attr(payload, "v126_extras") <- NULL
    if (isTRUE(sidecar) && !is.null(extras)) {
      extras_by_id[[as.character(p$paper_id)]] <<- extras
    }
    obj <- .json_exact_doubles(payload)
    as.character(jsonlite::toJSON(
      obj,
      na = "null",
      null = "null",
      auto_unbox = TRUE,
      pretty = FALSE,
      digits = NA,
      json_verbatim = TRUE
    ))
  }, character(1))

  if (!is.null(shard_size)) {
    shard_size <- as.integer(shard_size)
    if (is.na(shard_size) || shard_size < 1L) {
      stop("shard_size must be a positive integer", call. = FALSE)
    }
    use_zst <- if (is.null(compress)) TRUE else isTRUE(compress)
    dir.create(path, showWarnings = FALSE, recursive = TRUE)
    ext <- if (use_zst) ".jsonl.zst" else ".jsonl"
    starts <- if (length(lines)) seq.int(1L, length(lines), by = shard_size) else integer(0)
    written <- character(length(starts))
    for (k in seq_along(starts)) {
      s <- starts[[k]]
      e <- min(length(lines), s + shard_size - 1L)
      raw_bytes <- charToRaw(enc2utf8(paste0(paste(lines[s:e], collapse = "\n"), "\n")))
      dest <- file.path(path, sprintf("part-%05d%s", k, ext))
      if (use_zst) {
        .bibr_write_bytes_zst(raw_bytes, dest)
      } else {
        writeBin(raw_bytes, dest)
      }
      written[[k]] <- dest
    }
    if (isTRUE(sidecar) && length(extras_by_id)) {
      jsonlite::write_json(extras_by_id, file.path(path, "v126-extras.json"),
                           na = "null", null = "null", auto_unbox = TRUE, pretty = TRUE)
    }
    return(invisible(written))
  }

  use_zst <- if (is.null(compress)) grepl("\\.zst$", path, ignore.case = TRUE) else isTRUE(compress)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  payload <- if (length(lines)) paste0(paste(lines, collapse = "\n"), "\n") else ""
  raw_bytes <- charToRaw(enc2utf8(payload))
  if (use_zst) {
    .bibr_write_bytes_zst(raw_bytes, path)
  } else {
    writeBin(raw_bytes, path)
  }
  if (isTRUE(sidecar) && length(extras_by_id)) {
    jsonlite::write_json(extras_by_id, paste0(path, ".v126-extras.json"),
                         na = "null", null = "null", auto_unbox = TRUE, pretty = TRUE)
  }
  invisible(path)
}


# ---- reference export internals ---------------------------------------------

.bibr_normalize_ref_format <- function(format, path = NULL) {
  low <- tolower(trimws(as.character(format[[1L]] %||% "auto")))
  if (identical(low, "auto")) {
    if (!is.null(path)) {
      ext <- tolower(tools::file_ext(path))
      if (identical(ext, "ris")) return("ris")
      if (identical(ext, "json")) return("csl-json")
    }
    return("bibtex")
  }
  aliases <- c(
    bibtex = "bibtex", bib = "bibtex",
    ris = "ris",
    `csl-json` = "csl-json", csl_json = "csl-json",
    csljson = "csl-json", csl = "csl-json", json = "csl-json"
  )
  if (!low %in% names(aliases)) {
    stop("Unknown reference export format '", format,
         "'; expected one of \"bibtex\", \"ris\", or \"csl-json\".", call. = FALSE)
  }
  unname(aliases[[low]])
}

.bibr_ref_str <- function(x) {
  if (is.null(x) || is.logical(x) || is.list(x) || is.data.frame(x)) return(NULL)
  if (length(x) == 0L || is.na(x[[1L]])) return(NULL)
  s <- as.character(x[[1L]])
  s <- gsub("</?[A-Za-z][A-Za-z0-9:-]*(?:\\s[^<>]*)?/?>", "", s, perl = TRUE)
  s <- trimws(gsub("\\s+", " ", s, perl = TRUE))
  if (nzchar(s)) s else NULL
}

.bibr_ref_clean_doi <- function(x) {
  s <- .bibr_ref_str(x)
  if (is.null(s)) return(NULL)
  s <- trimws(sub("^(?i)(?:https?://(?:dx\\.)?doi\\.org/|doi:\\s*)", "", s, perl = TRUE))
  if (nzchar(s)) s else NULL
}

.bibr_ref_date_parts <- function(published_date, year) {
  pd <- .bibr_ref_str(published_date)
  if (!is.null(pd) && grepl("^([0-9]{4})(?:-([0-9]{2})(?:-([0-9]{2}))?)?$", pd, perl = TRUE)) {
    parts <- as.integer(strsplit(pd, "-", fixed = TRUE)[[1L]])
    if (length(parts) >= 2L && (parts[[2L]] < 1L || parts[[2L]] > 12L)) {
      parts <- parts[1L]
    }
    if (length(parts) >= 3L && (parts[[3L]] < 1L || parts[[3L]] > 31L)) {
      parts <- parts[1:2]
    }
    return(parts)
  }
  ys <- .bibr_ref_str(year)
  if (!is.null(ys)) {
    m <- regmatches(ys, regexpr("\\b(?:1[5-9]|20|21)[0-9]{2}\\b", ys, perl = TRUE))
    if (length(m) == 1L && nzchar(m)) return(as.integer(m))
  }
  NULL
}

.bibr_expand_page_range <- function(first_page, last_page) {
  fp <- .bibr_ref_str(first_page)
  lp <- .bibr_ref_str(last_page)
  if (is.null(fp) || is.null(lp)) return(list(first = fp, last = lp))
  if (identical(fp, lp)) return(list(first = fp, last = NULL))
  rx <- "^([^0-9\\W_]*)([0-9]+)$"
  if (grepl(rx, fp, perl = TRUE) && grepl(rx, lp, perl = TRUE)) {
    p1 <- sub(rx, "\\1", fp, perl = TRUE)
    d1 <- sub(rx, "\\2", fp, perl = TRUE)
    p2 <- sub(rx, "\\1", lp, perl = TRUE)
    d2 <- sub(rx, "\\2", lp, perl = TRUE)
    if (identical(p1, p2) || !nzchar(p2)) {
      if (nchar(d2) < nchar(d1)) {
        expanded <- paste0(substr(d1, 1L, nchar(d1) - nchar(d2)), d2)
        if (suppressWarnings(as.numeric(expanded) > as.numeric(d1))) {
          lp <- paste0(p1, expanded)
        }
      }
    }
  }
  list(first = fp, last = lp)
}

.bibr_parse_ref_authors <- function(raw) {
  if (is.null(raw)) return(list(authors = list(), et_al = FALSE))
  if (is.data.frame(raw)) {
    if (!nrow(raw)) return(list(authors = list(), et_al = FALSE))
    out <- list()
    for (i in seq_len(nrow(raw))) {
      fam <- if ("family" %in% names(raw)) .bibr_ref_str(raw$family[[i]]) else NULL
      giv <- if ("given" %in% names(raw)) .bibr_ref_str(raw$given[[i]]) else NULL
      lit <- if ("literal" %in% names(raw)) .bibr_ref_str(raw$literal[[i]]) else NULL
      if (!is.null(fam)) {
        item <- list(family = fam)
        if (!is.null(giv)) item$given <- giv
        out[[length(out) + 1L]] <- item
      } else if (!is.null(lit)) {
        out[[length(out) + 1L]] <- list(literal = lit)
      }
    }
    return(list(authors = out, et_al = FALSE))
  }
  if (is.list(raw) && length(raw) > 0L && all(vapply(raw, is.list, logical(1)))) {
    out <- list()
    for (r in raw) {
      fam <- .bibr_ref_str(r[["family"]])
      giv <- .bibr_ref_str(r[["given"]])
      lit <- .bibr_ref_str(r[["literal"]])
      if (!is.null(fam)) {
        item <- list(family = fam)
        if (!is.null(giv)) item$given <- giv
        out[[length(out) + 1L]] <- item
      } else if (!is.null(lit)) {
        out[[length(out) + 1L]] <- list(literal = lit)
      }
    }
    return(list(authors = out, et_al = FALSE))
  }

  s <- .bibr_ref_str(raw)
  if (is.null(s)) return(list(authors = list(), et_al = FALSE))
  et_al_rx <- "(?i)(?:,?\\s*(?:&|and)?\\s*)?\\bet\\s+al\\.?\\s*$"
  has_et_al <- grepl(et_al_rx, s, perl = TRUE)
  s <- gsub("^[ ,;&]+|[ ,;&]+$", "", sub(et_al_rx, "", s, perl = TRUE))
  if (!nzchar(s)) return(list(authors = list(), et_al = has_et_al))

  chunks <- if (grepl(";", s, fixed = TRUE)) {
    strsplit(s, ";", fixed = TRUE)[[1L]]
  } else if (grepl("\\s+(?:&|and)\\s+", s, perl = TRUE)) {
    strsplit(s, ",?\\s+(?:&|and)\\s+", perl = TRUE)[[1L]]
  } else {
    s
  }
  chunks <- trimws(chunks)
  chunks <- chunks[nzchar(chunks)]

  authors <- list()
  for (chunk in chunks) {
    chunk <- gsub("^[ ,;]+|[ ,;]+$", "", chunk)
    if (!nzchar(chunk)) next
    if (grepl(",", chunk, fixed = TRUE)) {
      pos <- regexpr(",", chunk, fixed = TRUE)[[1L]]
      fam <- trimws(substr(chunk, 1L, pos - 1L))
      giv <- trimws(substring(chunk, pos + 1L))
      if (nzchar(fam)) {
        entry <- list(family = fam)
        if (nzchar(giv)) entry$given <- giv
        authors[[length(authors) + 1L]] <- entry
      }
    } else {
      words <- strsplit(chunk, "\\s+", perl = TRUE)[[1L]]
      if (length(words) == 2L && all(grepl("^[A-Z]", words))) {
        authors[[length(authors) + 1L]] <- list(given = words[[1L]], family = words[[2L]])
      } else {
        authors[[length(authors) + 1L]] <- list(literal = chunk)
      }
    }
  }
  list(authors = authors, et_al = has_et_al)
}

.bibr_best_bib_matches <- function(paper) {
  bm <- paper$bib_match
  if (!is.data.frame(bm) || !nrow(bm) || !"bib_id" %in% names(bm)) return(list())
  out <- list()
  best_rank <- list()
  for (i in seq_len(nrow(bm))) {
    bid <- bm$bib_id[[i]]
    if (is.na(bid)) next
    key <- as.character(bid)
    svc <- if ("service" %in% names(bm)) tolower(as.character(bm$service[[i]] %||% "")) else ""
    is_cr <- if (identical(svc, "crossref")) 1 else 0
    sc <- if ("score" %in% names(bm) && is.numeric(bm$score[[i]]) && !is.na(bm$score[[i]])) {
      as.numeric(bm$score[[i]])
    } else {
      -1
    }
    rank_val <- is_cr * 1e6 + sc
    if (is.null(best_rank[[key]]) || rank_val > best_rank[[key]]) {
      best_rank[[key]] <- rank_val
      out[[key]] <- bm[i, , drop = FALSE]
    }
  }
  out
}

.bibr_v13_bib_authors_map <- function(paper) {
  ba <- paper$bib_author
  if (!is.data.frame(ba) || !nrow(ba) || !"bib_id" %in% names(ba)) return(list())
  if ("position" %in% names(ba)) {
    ba <- ba[order(ba$position, na.last = TRUE), , drop = FALSE]
  }
  out <- list()
  for (i in seq_len(nrow(ba))) {
    bid <- ba$bib_id[[i]]
    if (is.na(bid)) next
    key <- as.character(bid)
    fam <- if ("family" %in% names(ba)) .bibr_ref_str(ba$family[[i]]) else NULL
    giv <- if ("given" %in% names(ba)) .bibr_ref_str(ba$given[[i]]) else NULL
    lit <- if ("literal" %in% names(ba)) .bibr_ref_str(ba$literal[[i]]) else NULL
    item <- if (!is.null(fam)) {
      x <- list(family = fam)
      if (!is.null(giv)) x$given <- giv
      x
    } else if (!is.null(lit)) {
      list(literal = lit)
    } else {
      NULL
    }
    if (!is.null(item)) {
      out[[key]] <- c(out[[key]] %||% list(), list(item))
    }
  }
  out
}

.bibr_bib_checks_map <- function(paper) {
  bc <- paper$bib_check
  out <- list()
  if (is.data.frame(bc) && nrow(bc) && "bib_id" %in% names(bc)) {
    for (i in seq_len(nrow(bc))) {
      bid <- bc$bib_id[[i]]
      if (is.na(bid)) next
      out[[as.character(bid)]] <- as.list(bc[i, , drop = FALSE])
    }
  } else if (is.list(bc) && length(bc)) {
    for (row in bc) {
      if (is.list(row) && !is.null(row[["bib_id"]])) {
        out[[as.character(row[["bib_id"]])]] <- row
      }
    }
  }
  out
}

.bibr_check_notes <- function(check) {
  if (is.null(check) || !is.list(check)) return(character(0))
  svc_raw <- as.character(check[["service"]][[1L]] %||% "")
  service <- if (svc_raw %in% names(.bibr_ref_service_names)) {
    unname(.bibr_ref_service_names[[svc_raw]])
  } else {
    "registry"
  }
  status <- .bibr_ref_str(check[["status"]])
  notes <- character(0)
  if (identical(status, "fields_disagree")) {
    raw_notes <- check[["notes"]]
    if (is.list(raw_notes) && length(raw_notes) == 1L && is.list(raw_notes[[1L]]) &&
        is.null(names(raw_notes[[1L]]))) {
      raw_notes <- raw_notes[[1L]]
    }
    fields <- character(0)
    field_words <- c(first_page = "pages", last_page = "pages", container = "journal")
    if (is.list(raw_notes)) {
      for (n in raw_notes) {
        fn <- if (is.list(n)) .bibr_ref_str(n[["field"]]) else NULL
        if (!is.null(fn)) {
          word <- if (fn %in% names(field_words)) unname(field_words[[fn]]) else gsub("_", " ", fn, fixed = TRUE)
          if (!word %in% fields) fields <- c(fields, word)
        }
      }
    }
    rec_label <- if (nzchar(svc_raw)) paste0("the ", service, " record") else "the record its DOI names"
    detail <- if (length(fields)) paste0(" (", paste(fields, collapse = ", "), ")") else ""
    notes <- c(notes, paste0("bibr reference check: differs from ", rec_label, detail))
  } else if (identical(status, "doi_unregistered")) {
    notes <- c(notes, "bibr reference check: doi.org says the printed DOI does not exist")
  } else if (identical(status, "not_found")) {
    notes <- c(notes, "bibr reference check: not found in Crossref")
  }
  retraction <- check[["retraction"]]
  if (is.list(retraction) && length(retraction) == 1L && is.list(retraction[[1L]])) {
    retraction <- retraction[[1L]]
  }
  if (is.list(retraction) && !is.null(names(retraction))) {
    rtype <- as.character(retraction[["type"]] %||% "retraction")
    words <- .bibr_ref_notice_words[[rtype]] %||% .bibr_ref_notice_words$retraction
    notice <- paste0("a ", words[[1L]], " notice")
    rdate <- .bibr_ref_str(retraction[["date"]])
    if (!is.null(rdate)) notice <- paste0(notice, " dated ", rdate)
    rdoi <- .bibr_ref_clean_doi(retraction[["doi"]])
    if (!is.null(rdoi)) notice <- paste0(notice, ", https://doi.org/", rdoi)
    if (identical(status, "matched")) {
      notes <- c(notes, paste0("bibr reference check: ", words[[2L]],
                               " (the ", service, " record lists ", notice, ")"))
    } else {
      notes <- c(notes, paste0("bibr reference check: the ", service,
                               " record matched to this reference lists ", notice))
    }
  }
  notes
}

.bibr_ascii_slug <- function(text) {
  if (is.null(text) || !nzchar(text)) return("")
  repl <- c(
    "\u00df" = "ss", "\u00e6" = "ae", "\u0153" = "oe", "\u00f8" = "o",
    "\u0111" = "d", "\u0142" = "l", "\u0131" = "i", "\u00fe" = "th",
    "\u00c6" = "AE", "\u0152" = "OE", "\u00d8" = "O", "\u0110" = "D",
    "\u0141" = "L", "\u00de" = "Th"
  )
  s <- text
  for (k in names(repl)) s <- gsub(k, repl[[k]], s, fixed = TRUE)
  s2 <- suppressWarnings(iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT"))
  if (!is.na(s2)) s <- s2
  gsub("[^A-Za-z0-9]", "", s)
}

.bibr_cite_key <- function(authors, year, fallback_idx, used_env, in_press = FALSE) {
  lead <- ""
  if (length(authors) > 0L) {
    first <- authors[[1L]]
    raw_lead <- first$family %||% first$literal %||% first$given %||% ""
    lead <- substr(.bibr_ascii_slug(raw_lead), 1L, 40L)
  }
  when <- if (!is.null(year)) as.character(year) else if (isTRUE(in_press)) "inpress" else as.character(fallback_idx)
  base <- paste0(if (nzchar(lead)) lead else "ref", when)
  if (!exists(tolower(base), envir = used_env, inherits = FALSE)) {
    assign(tolower(base), TRUE, envir = used_env)
    return(base)
  }
  for (ltr in letters) {
    cand <- paste0(base, ltr)
    if (!exists(tolower(cand), envir = used_env, inherits = FALSE)) {
      assign(tolower(cand), TRUE, envir = used_env)
      return(cand)
    }
  }
  k <- 2L
  repeat {
    cand <- paste0(base, "_", k)
    if (!exists(tolower(cand), envir = used_env, inherits = FALSE)) {
      assign(tolower(cand), TRUE, envir = used_env)
      return(cand)
    }
    k <- k + 1L
  }
}

.bibr_resolve_ref_type <- function(bib_type, container, volume, issue, first_page) {
  if (!is.null(bib_type)) {
    low <- gsub("[- ]", "_", tolower(trimws(bib_type)))
    if (low %in% names(.bibr_ref_types)) return(low)
  }
  if (!is.null(container) && (!is.null(volume) || !is.null(issue) || !is.null(first_page))) {
    return("journal_article")
  }
  "other"
}

.bibr_collect_ref_entries <- function(paper, prefer = "printed", check_note = TRUE) {
  papers <- if (.is_paper(paper)) {
    list(paper)
  } else if (.is_paper_list(paper)) {
    unclass(paper)
  } else {
    stop("paper must be a paper or paperlist object", call. = FALSE)
  }

  entries <- list()
  used_keys <- new.env(hash = TRUE, parent = emptyenv())
  seq_idx <- 0L

  for (p in papers) {
    bib <- p$bib
    if (!is.data.frame(bib) || !nrow(bib)) next
    matches <- if (identical(prefer, "record")) .bibr_best_bib_matches(p) else list()
    ba_map <- .bibr_v13_bib_authors_map(p)
    checks <- .bibr_bib_checks_map(p)

    for (i in seq_len(nrow(bib))) {
      seq_idx <- seq_idx + 1L
      bid <- if ("bib_id" %in% names(bib)) bib$bib_id[[i]] else seq_idx
      bkey <- if (!is.na(bid)) as.character(bid) else ""
      match_row <- if (identical(prefer, "record") && nzchar(bkey)) matches[[bkey]] else NULL
      check_row <- if (nzchar(bkey)) checks[[bkey]] else NULL

      pick <- function(field) {
        if (!is.null(match_row) && field %in% names(match_row)) {
          mv <- .bibr_ref_str(match_row[[field]][[1L]])
          if (!is.null(mv)) return(mv)
        }
        if (field %in% names(bib)) bib[[field]][[i]] else NULL
      }

      # Authors: match author/authors -> v13 bib_author -> printed bib$authors
      authors <- list()
      et_al <- FALSE
      if (!is.null(match_row)) {
        # a match add_bib_match() added beside bibr's own has only `authors`
        raw_ma <- if (length(unlist(match_row[["author"]]))) {
          match_row$author[[1L]]
        } else if ("authors" %in% names(match_row)) {
          match_row$authors[[1L]]
        } else {
          NULL
        }
        if (!is.null(raw_ma)) {
          parsed <- .bibr_parse_ref_authors(raw_ma)
          authors <- parsed$authors
          et_al <- parsed$et_al
        }
      }
      if (!length(authors) && nzchar(bkey) && !is.null(ba_map[[bkey]])) {
        authors <- ba_map[[bkey]]
        raw_a <- if ("authors" %in% names(bib)) .bibr_ref_str(bib$authors[[i]]) else NULL
        et_al <- !is.null(raw_a) && grepl("(?i)\\bet\\s+al\\.?\\s*$", raw_a, perl = TRUE)
      }
      if (!length(authors) && "authors" %in% names(bib)) {
        parsed <- .bibr_parse_ref_authors(bib$authors[[i]])
        authors <- parsed$authors
        et_al <- parsed$et_al
      }

      # Editors
      editors <- list()
      editors_et_al <- FALSE
      if (!is.null(match_row)) {
        raw_me <- if ("editor" %in% names(match_row)) {
          match_row$editor[[1L]]
        } else if ("editors" %in% names(match_row)) {
          match_row$editors[[1L]]
        } else {
          NULL
        }
        if (!is.null(raw_me)) {
          parsed_e <- .bibr_parse_ref_authors(raw_me)
          editors <- parsed_e$authors
          editors_et_al <- parsed_e$et_al
        }
      }
      if (!length(editors) && "editors" %in% names(bib)) {
        parsed_e <- .bibr_parse_ref_authors(bib$editors[[i]])
        editors <- parsed_e$authors
        editors_et_al <- parsed_e$et_al
      }

      title <- .bibr_ref_str(pick("title"))
      container <- .bibr_ref_str(pick("container"))
      series <- if ("series" %in% names(bib)) .bibr_ref_str(bib$series[[i]]) else NULL
      edition <- .bibr_ref_str(pick("edition"))
      version <- .bibr_ref_str(pick("version"))
      volume <- .bibr_ref_str(pick("volume"))
      issue <- .bibr_ref_str(pick("issue"))
      pages <- .bibr_expand_page_range(pick("first_page"), pick("last_page"))
      doi <- .bibr_ref_clean_doi(pick("doi"))
      url <- .bibr_ref_str(pick("url"))
      pmid <- if ("pmid" %in% names(bib)) .bibr_ref_str(bib$pmid[[i]]) else NULL
      arxiv <- if ("arxiv" %in% names(bib)) .bibr_ref_str(bib$arxiv[[i]]) else NULL
      access_date <- if ("access_date" %in% names(bib)) .bibr_ref_str(bib$access_date[[i]]) else NULL
      publisher <- .bibr_ref_str(pick("publisher"))
      issn <- .bibr_ref_str(pick("issn"))
      isbn <- .bibr_ref_str(pick("isbn"))
      dparts <- .bibr_ref_date_parts(pick("published_date"), pick("year"))
      yr <- if (length(dparts) >= 1L) dparts[[1L]] else NULL
      mo <- if (length(dparts) >= 2L) dparts[[2L]] else NULL
      dy <- if (length(dparts) >= 3L) dparts[[3L]] else NULL
      in_press <- "is_in_press" %in% names(bib) && isTRUE(bib$is_in_press[[i]]) && is.null(yr)

      btype_raw <- .bibr_ref_str(pick("bib_type"))
      if (identical(btype_raw, "other") && "bib_type" %in% names(bib)) {
        bt_p <- .bibr_ref_str(bib$bib_type[[i]])
        if (!is.null(bt_p)) btype_raw <- bt_p
      }
      btype <- .bibr_resolve_ref_type(btype_raw, container, volume, issue, pages$first)

      notes <- character(0)
      printed_note <- if ("note" %in% names(bib)) .bibr_ref_str(bib$note[[i]]) else NULL
      if (!is.null(printed_note)) notes <- c(notes, printed_note)
      if (isTRUE(check_note)) notes <- c(notes, .bibr_check_notes(check_row))

      key <- .bibr_cite_key(authors, yr, seq_idx, used_keys, in_press = in_press)
      entries[[length(entries) + 1L]] <- list(
        id = key,
        bib_id = bid,
        bib_type = btype,
        authors = authors,
        et_al = et_al,
        editors = editors,
        editors_et_al = editors_et_al,
        title = title,
        container = container,
        series = series,
        edition = edition,
        version = version,
        volume = volume,
        issue = issue,
        first_page = pages$first,
        last_page = pages$last,
        date_parts = dparts,
        year = yr,
        month = mo,
        day = dy,
        in_press = in_press,
        doi = doi,
        url = url,
        pmid = pmid,
        arxiv = arxiv,
        access_date = access_date,
        publisher = publisher,
        issn = issn,
        isbn = isbn,
        notes = notes
      )
    }
  }
  entries
}

.bibr_bibtex_escape <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  if (!length(chars)) return("")
  esc <- c(
    "\\" = "\\textbackslash{}",
    "{"  = "\\textbraceleft{}",
    "}"  = "\\textbraceright{}",
    "%"  = "\\%",
    "&"  = "\\&",
    "$"  = "\\$",
    "#"  = "\\#",
    "_"  = "\\_",
    "~"  = "\\textasciitilde{}",
    "^"  = "\\textasciicircum{}"
  )
  hit <- match(chars, names(esc))
  chars[!is.na(hit)] <- unname(esc[hit[!is.na(hit)]])
  paste0(chars, collapse = "")
}

.bibr_bibtex_verbatim <- function(text) {
  s <- gsub("\\s+", "", text, perl = TRUE)
  s <- gsub("\\", "%5C", s, fixed = TRUE)
  s <- gsub("{", "%7B", s, fixed = TRUE)
  s <- gsub("}", "%7D", s, fixed = TRUE)
  gsub("^", "%5E", s, fixed = TRUE)
}

.bibr_bibtex_names <- function(authors, et_al = FALSE) {
  if (!length(authors)) return(NULL)
  wrap_part <- function(s) {
    e <- .bibr_bibtex_escape(s)
    if (grepl("(?i)\\band\\b|,", s, perl = TRUE)) paste0("{", e, "}") else e
  }
  parts <- vapply(authors, \(a) {
    if (!is.null(a$literal)) {
      paste0("{", .bibr_bibtex_escape(a$literal), "}")
    } else if (!is.null(a$given)) {
      paste0(wrap_part(a$family), ", ", wrap_part(a$given))
    } else {
      wrap_part(a$family)
    }
  }, character(1))
  if (isTRUE(et_al)) parts <- c(parts, "others")
  paste(parts, collapse = " and ")
}

.bibr_format_bibtex_entry <- function(e) {
  btype <- unname(.bibr_ref_types[[e$bib_type]][["bibtex"]])
  fields <- character(0)
  add_raw <- function(k, v) {
    if (!is.null(v) && nzchar(v)) fields <<- c(fields, paste0("  ", k, " = ", v))
  }
  add_esc <- function(k, v) {
    if (!is.null(v) && nzchar(v)) add_raw(k, paste0("{", .bibr_bibtex_escape(v), "}"))
  }
  add_verb <- function(k, v) {
    if (!is.null(v) && nzchar(v)) add_raw(k, paste0("{", .bibr_bibtex_verbatim(v), "}"))
  }

  auth <- .bibr_bibtex_names(e$authors, e$et_al)
  if (!is.null(auth)) add_raw("author", paste0("{", auth, "}"))
  ed <- .bibr_bibtex_names(e$editors, e$editors_et_al)
  if (!is.null(ed)) add_raw("editor", paste0("{", ed, "}"))
  add_esc("title", e$title)

  container <- e$container
  series <- e$series
  publisher <- e$publisher
  if (e$bib_type %in% c("journal_article", "article")) {
    add_esc("journal", container)
  } else if (e$bib_type %in% c("book_chapter", "conference_paper")) {
    add_esc("booktitle", container)
  } else if (identical(e$bib_type, "book")) {
    if (is.null(series)) series <- container
  } else if (identical(e$bib_type, "report")) {
    add_esc("institution", publisher %||% container)
    if (!is.null(publisher) && is.null(series)) series <- container
    publisher <- NULL
  } else if (identical(e$bib_type, "thesis")) {
    add_esc("school", publisher %||% container)
    publisher <- NULL
  } else {
    add_esc("howpublished", container)
  }
  add_esc("series", series)
  add_esc("edition", e$edition)
  add_esc("publisher", publisher)
  if (!is.null(e$year)) add_raw("year", paste0("{", e$year, "}"))
  if (!is.null(e$month)) add_raw("month", .bibr_ref_months[[e$month]])
  add_esc("volume", e$volume)
  add_esc("number", e$issue)
  if (!is.null(e$first_page)) {
    pg <- if (!is.null(e$last_page)) paste0(e$first_page, "--", e$last_page) else e$first_page
    add_esc("pages", pg)
  }
  add_verb("doi", e$doi)
  add_verb("url", e$url)
  if (!is.null(e$access_date) && grepl("^[0-9]{4}(?:-[0-9]{2}(?:-[0-9]{2})?)?$", e$access_date)) {
    add_esc("urldate", e$access_date)
  }
  add_esc("pmid", e$pmid)
  if (!is.null(e$arxiv)) {
    add_verb("eprint", e$arxiv)
    add_raw("eprinttype", "{arxiv}")
    add_raw("archiveprefix", "{arXiv}")
  }
  add_esc("version", e$version)
  if (isTRUE(e$in_press)) add_raw("pubstate", "{inpress}")
  add_esc("issn", e$issn)
  add_esc("isbn", e$isbn)
  if (length(e$notes)) add_esc("note", paste(e$notes, collapse = "; "))

  if (!length(fields)) return(paste0("@", btype, "{", e$id, "}"))
  paste0("@", btype, "{", e$id, ",\n", paste(fields, collapse = ",\n"), "\n}")
}

.bibr_format_ris_entry <- function(e) {
  ris_type <- unname(.bibr_ref_types[[e$bib_type]][["ris"]])
  lines <- paste0("TY  - ", ris_type)
  add <- function(tag, val) {
    if (!is.null(val) && nzchar(as.character(val))) {
      lines <<- c(lines, paste0(tag, "  - ", val))
    }
  }
  fmt_person <- function(p) {
    if (!is.null(p$literal)) p$literal
    else if (!is.null(p$given)) paste0(p$family, ", ", p$given)
    else p$family
  }
  for (a in e$authors) add("AU", fmt_person(a))
  for (ed in e$editors) add("ED", fmt_person(ed))
  add("TI", e$title)
  add("T2", e$container)
  add("T3", e$series)
  if (!is.null(e$year)) add("PY", as.character(e$year))
  if (!is.null(e$year) && !is.null(e$month)) {
    dy_s <- if (!is.null(e$day)) sprintf("/%02d", e$day) else ""
    add("DA", sprintf("%d/%02d%s", e$year, e$month, dy_s))
  }
  add("VL", e$volume)
  add("IS", e$issue)
  add("SP", e$first_page)
  add("EP", e$last_page)
  add("ET", e$edition)
  add("PB", e$publisher)
  add("DO", e$doi)
  add("UR", e$url)
  add("SN", e$issn %||% e$isbn)
  notes <- e$notes
  if (isTRUE(e$in_press)) notes <- c(notes, "In press")
  if (!is.null(e$pmid)) notes <- c(notes, paste0("PMID: ", e$pmid))
  if (!is.null(e$arxiv)) notes <- c(notes, paste0("arXiv: ", e$arxiv))
  for (nt in notes) add("N1", nt)
  lines <- c(lines, "ER  - ")
  paste(lines, collapse = "\n")
}

.bibr_format_csl_item <- function(e) {
  item <- list(
    id = e$id,
    `citation-key` = e$id,
    type = unname(.bibr_ref_types[[e$bib_type]][["csl"]])
  )
  put <- function(k, v) {
    if (!is.null(v) && length(v) > 0L) item[[k]] <<- v
  }
  put("title", e$title)
  if (length(e$authors)) item$author <- e$authors
  if (length(e$editors)) item$editor <- e$editors
  if (length(e$date_parts)) item$issued <- list(`date-parts` = list(as.list(e$date_parts)))
  if (isTRUE(e$in_press)) item$status <- "in press"
  put("container-title", e$container)
  put("collection-title", e$series)
  put("edition", e$edition)
  put("version", e$version)
  put("volume", e$volume)
  put("issue", e$issue)
  if (!is.null(e$first_page)) {
    item$page <- if (!is.null(e$last_page)) paste0(e$first_page, "-", e$last_page) else e$first_page
  }
  put("DOI", e$doi)
  put("URL", e$url)
  put("PMID", e$pmid)
  if (!is.null(e$access_date)) {
    ap <- .bibr_ref_date_parts(e$access_date, NULL)
    item$accessed <- if (length(ap)) list(`date-parts` = list(as.list(ap))) else list(raw = e$access_date)
  }
  put("publisher", e$publisher)
  put("ISSN", e$issn)
  put("ISBN", e$isbn)
  notes <- e$notes
  if (!is.null(e$arxiv)) notes <- c(notes, paste0("arXiv: ", e$arxiv))
  if (length(notes)) item$note <- paste(notes, collapse = "\n")
  item
}
