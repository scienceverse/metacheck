# bibr export schema 12.x ----
#
# Reads and writes the JSON of bibr's export schema 12.x
# (https://bibr.org/schema/bibr-export-v12.schema.json). A paper read from a
# 12.x file keeps metacheck's own names where it has them -- the 12.x
# `metadata` and `source` objects make the `info` table and `metadata_match` is
# `info_match` -- and the 12.x names and meanings everywhere else: `xref_id` is
# the row's own key and `target_id` the row it cites, and a caption or footnote
# is a text row with no section that `figure`, `table` or `footnote` points at
# with `text_id`. The export's `extraction` block is kept as `paper$extraction`.
# Metacheck keeps a degrees-of-freedom value in its parentheses ("(28)"), as
# its own statistics code expects; 12.x writes it bare ("28").

# The columns of each 12.0 table, in the order bibr writes them, and their
# types: chr, int, num and lgl are scalars; chr[] and int[] are arrays;
# chr[][] is an array of arrays of strings (table contents); json is kept as
# parsed (the person and funder objects of the match tables).
.bibr12_match_cols <- c(
  service = "chr", service_id = "chr", score = "num", bib_type = "chr",
  doi = "chr", title = "chr", author = "json", editor = "json",
  publisher = "chr", year = "int", published_date = "chr", container = "chr",
  volume = "chr", issue = "chr", first_page = "chr", last_page = "chr",
  edition = "chr", version = "chr", url = "chr", license_url = "chr",
  license_spdx = "chr", funder = "json"
)

.bibr12_cols <- list(
  metadata = c(
    title = "chr", abstract = "chr", keywords = "chr[]", doi = "chr",
    title_formatted = "chr", abstract_formatted = "chr", # 12.6: inline formatting
    pmid = "chr", pmcid = "chr", arxiv = "chr", language = "chr",
    paper_type = "chr", oecd_l1 = "chr", oecd_l2 = "chr", journal = "chr",
    volume = "chr", issue = "chr", first_page = "chr", last_page = "chr",
    issn = "chr", publisher = "chr", published = "chr",
    published_date = "chr", license = "chr", license_url = "chr",
    license_spdx = "chr", funding_statement = "chr", coi_statement = "chr",
    ethics_statement = "chr", data_availability = "chr",
    # 12.6: what a publisher's XML declares
    article_type = "chr", received_date = "chr", revised_date = "chr",
    accepted_date = "chr", copyright_statement = "chr", copyright_holder = "chr",
    copyright_year = "int", significance_statement = "chr", ai_statement = "chr",
    open_practices_statement = "chr", word_count = "int", figure_count = "int",
    table_count = "int", ref_count = "int", page_count = "int"
  ),
  author = c(
    author_id = "int", given = "chr", family = "chr", suffix = "chr",
    literal = "chr", email = "chr", corresponding = "lgl", orcid = "chr",
    role = "chr[]", credit_roles = "chr[]"
  ),
  affiliation = c(
    affiliation_id = "int", text = "chr", institution = "chr",
    department = "chr", city = "chr", country = "chr", author_ids = "int[]",
    ror = "chr" # 12.6
  ),
  funding = c(funding_id = "int", funder = "chr", award_ids = "chr[]",
              funder_doi = "chr", recipients = "chr[]"), # 12.6: funder_doi, recipients
  text = c(
    text = "chr", text_id = "int", paragraph_id = "int", section_id = "int",
    page_number = "int", formatted = "chr",
    kind = "chr" # 13.0: body, abstract, caption, footnote, reference
  ),
  section = c(
    section_id = "int", header = "chr", level = "int",
    parent_section_id = "int", section_type = "chr"
  ),
  url = c(
    url_id = "int", href = "chr", link_text = "chr", text_id = "int",
    start = "int", end = "int",
    table_id = "int", # 12.5: a link printed in a table cell
    where = "chr" # 13.0: body, references, table, furniture
  ),
  bib = c(
    bib_id = "int", text_id = "int", bib_type = "chr", doi = "chr",
    title = "chr", authors = "chr", editors = "chr", publisher = "chr",
    year = "int", year_suffix = "chr", date = "chr", published_date = "chr",
    container = "chr", volume = "chr", issue = "chr", first_page = "chr",
    last_page = "chr", edition = "chr", version = "chr", url = "chr",
    is_in_press = "lgl", arxiv = "chr", pmid = "chr", series = "chr",
    access_date = "chr", note = "chr",
    relation = "chr" # 12.6
  ),
  bib_author = c(
    bib_author_id = "int", bib_id = "int", position = "int",
    given = "chr", family = "chr", suffix = "chr", literal = "chr"
  ),
  xref = c(
    xref_id = "int", target_id = "int", xref_type = "chr", contents = "chr",
    text_id = "int", start = "int", end = "int"
  ),
  figure = c(
    figure_id = "int", label = "chr", section_id = "int", text_id = "int",
    image = "chr", caption = "chr", page_number = "int",
    alt_text = "chr", # 12.6
    image_file = "chr" # 12.6
  ),
  table = c(
    table_id = "int", label = "chr", section_id = "int", text_id = "int",
    html = "chr", contents = "chr[][]", caption = "chr", page_number = "int",
    header_rows = "int" # 12.6
  ),
  footnote = c(footnote_id = "int", label = "chr", text_id = "int"),
  # 12.6: what a publisher's XML declares beyond the text
  subject = c(subject_id = "int", scheme = "chr", term = "chr", code = "chr"),
  related = c(related_id = "int", relation = "chr", doi = "chr", url = "chr",
              title = "chr"),
  contributor = c(
    contributor_id = "int", given = "chr", family = "chr", literal = "chr",
    orcid = "chr", role = "chr[]", affiliation = "chr"
  ),
  supplement = c(
    supplement_id = "int", label = "chr", text_id = "int", caption = "chr",
    doi = "chr", url = "chr", file_name = "chr", media_type = "chr"
  ),
  review = c(
    review_id = "int", review_type = "chr", title = "chr", round = "int",
    date = "chr", doi = "chr", url = "chr", contributor_ids = "int[]"
  ),
  review_text = c(review_text_id = "int", review_id = "int", paragraph_id = "int",
                  text = "chr"),
  eq = c(
    eq_id = "int", text_id = "int", start = "int", end = "int",
    grp_id = "int", verbatim = "chr", lhs = "chr", df = "chr", comp = "chr",
    rhs = "chr"
  ),
  equation = c(
    equation_id = "int", label = "chr", latex = "chr", section_id = "int",
    paragraph_id = "int", text_id = "int", page_number = "int"
  ),
  stat = c(
    stat_id = "int", text_id = "int", start = "int", end = "int",
    grp_id = "int", verbatim = "chr", lhs = "chr", df = "chr", comp = "chr",
    rhs = "chr"
  ),
  metadata_match = .bibr12_match_cols,
  affiliation_match = c(
    affiliation_id = "int", service = "chr", service_id = "chr",
    score = "num", name = "chr", country_code = "chr"
  ),
  funding_match = c(
    funding_id = "int", service = "chr", service_id = "chr", score = "num",
    name = "chr", country_code = "chr", funder_doi = "chr"
  ),
  bib_match = c(bib_id = "int", .bibr12_match_cols)
)

# 12.0 record tables (names) and the paper table that holds each (values)
.bibr12_tables <- c(
  author = "author", affiliation = "affiliation", funding = "funding",
  text = "text", section = "section", url = "url", bib = "bib",
  bib_author = "bib_author", xref = "xref", figure = "figure", table = "table",
  footnote = "footnote", eq = "eq", equation = "equation", stat = "stat",
  subject = "subject", related = "related",
  contributor = "contributor", supplement = "supplement", review = "review",
  review_text = "review_text", metadata_match = "info_match",
  affiliation_match = "affiliation_match", funding_match = "funding_match",
  bib_match = "bib_match"
)

# the extraction keys 12.x/13.x define; other keys are not written
.bibr12_extraction_keys <- c(
  "producer", "converter", "completed_at", "ocr", "llm", "settings",
  "timings", "usage", "identity", "enrichment", "fields", "diagnostics",
  "validation", "qualification", "warnings", "pages", "float_parts",
  "text_regions", "regions", "trace"
)

#' Paper schema with the bibr 12.x additions
#'
#' paper.json (see `.paper_schema()`) merged with inst/schema/paper-bibr12.json:
#' the tables and columns a paper read from a bibr 12.x export adds. Every
#' addition is optional, so papers in the older format validate as before.
#'
#' The two files are read and merged once per session and then kept (as
#' `.handle_cache` keeps resolved handles); after a change to
#' inst/schema/*.json the package must be loaded again.
#'
#' @returns the schema as a list
#' @noRd
.paper_schema_bibr12 <- function() {
  if (!is.null(.schema_cache$bibr12)) return(.schema_cache$bibr12)
  merge <- function(base, add) {
    for (nm in names(add)) {
      b <- base[[nm]]
      a <- add[[nm]]
      base[[nm]] <- if (is.list(b) && is.list(a) && !is.null(names(a))) {
        merge(b, a)
      } else if (identical(nm, "enum")) {
        union(b, a)
      } else {
        a
      }
    }
    base
  }

  add <- system.file("schema/paper-bibr12.json", package = "metacheck") |>
    jsonlite::read_json(simplifyVector = TRUE)
  add$description <- NULL
  .schema_cache$bibr12 <- merge(.paper_schema(), add)
  .schema_cache$bibr12
}

# the merged schema, kept after its first use (see `.paper_schema_bibr12()`)
.schema_cache <- new.env(parent = emptyenv())

#' Is this a paper in bibr export schema 12.x form?
#'
#' @param paper a paper object
#' @returns logical
#' @noRd
.is_bibr12 <- function(paper) {
  isTRUE(grepl("^1[23]\\.", paper$info$schema_version[1]))
}

#' Is this a paper in bibr export schema 13.x form?
#'
#' @param paper a paper object
#' @returns logical
#' @noRd
.is_bibr13 <- function(paper) {
  isTRUE(grepl("^13\\.", paper$info$schema_version[1]))
}

#' The paper_ids of the papers in bibr export schema 12.x form
#'
#' @param paper a paper or paperlist
#' @returns character vector
#' @noRd
.bibr12_paper_ids <- function(paper) {
  if (.is_paper(paper)) paper <- list(paper)
  ids <- vapply(paper, \(p) {
    if (.is_bibr12(p)) as.character(p$paper_id) else NA_character_
  }, character(1))
  ids[!is.na(ids)]
}

#' Build a typed data frame for one 12.0 table
#'
#' @param columns a named list of columns: vectors, or lists with one element
#'   per row (NULL for a missing value); a missing column is all NA
#' @param cols the table's column types (see `.bibr12_cols`)
#' @param n the number of rows (default: the length of the longest column)
#' @returns a data frame with the columns of `cols`, in order
#' @noRd
.bibr12_df <- function(columns, cols, n = max(c(0L, lengths(columns)))) {
  scalar <- list(chr = as.character, int = as.integer, num = as.double,
                 lgl = as.logical)

  out <- lapply(stats::setNames(nm = names(cols)), \(col) {
    v <- columns[[col]]
    type <- cols[[col]]

    if (type %in% names(scalar)) {
      if (is.null(v)) v <- rep(NA, n)
      if (is.list(v)) {
        v <- unlist(lapply(v, \(e) if (length(e) == 0) NA else e[[1]]))
      }
      return(scalar[[type]](v %||% logical(0)))
    }

    if (is.null(v)) v <- vector("list", n)
    switch(
      type,
      "chr[]" = lapply(v, \(e) as.character(unlist(e))),
      "int[]" = lapply(v, \(e) as.integer(unlist(e))),
      "chr[][]" = lapply(v, \(e) lapply(e, \(r) as.character(unlist(r)))),
      json = lapply(v, \(e) e)
    )
  })

  structure(out, class = "data.frame", row.names = .set_row_names(n))
}

#' The columns of a JSON array of objects
#'
#' @param rows a list of parsed JSON objects
#' @param cols the table's column types (see `.bibr12_cols`)
#' @returns a named list with one list per column, NULL for a missing value
#' @noRd
.bibr12_rows <- function(rows, cols) {
  lapply(stats::setNames(nm = names(cols)), \(col) {
    lapply(rows, \(r) r[[col]])
  })
}

#' Build the info table of a 12.x paper
#'
#' @param metadata the 12.x metadata object (a named list)
#' @param source the 12.x source object (a named list)
#' @param schema_version the file's schema version
#' @param producer the extraction producer object
#' @returns a one-row data frame
#' @noRd
.bibr12_info <- function(metadata, source, schema_version, producer) {
  info <- .bibr12_df(lapply(metadata, list), .bibr12_cols$metadata, 1L)
  info$file_name <- as.character(source$file_name %||% NA)
  info$sha256 <- as.character(source$sha256 %||% NA)
  info$input_format <- as.character(source$input_format %||% NA)
  info$schema_version <- as.character(schema_version)
  # the older info columns paper.json requires
  info$file_hash <- substr(info$sha256, 1, 16)
  info$bibr_version <- if (identical(producer$name, "bibr")) {
    as.character(producer$version)
  } else {
    NA_character_
  }

  info
}

#' Assemble a paper object from 12.x parts
#'
#' @param paper_id the paper id
#' @param info the info table (see `.bibr12_info()`)
#' @param tables a named list (12.0 table names) of column lists
#' @param extraction the extraction block (a list)
#' @returns a paper object
#' @noRd
.bibr12_paper <- function(paper_id, info, tables, extraction) {
  paper <- structure(list(paper_id = paper_id, info = info),
                     class = c("scivrs_paper", "list"))
  for (tbl in names(.bibr12_tables)) {
    paper[[.bibr12_tables[[tbl]]]] <- .bibr12_df(tables[[tbl]] %||% list(),
                                                 .bibr12_cols[[tbl]])
  }

  # the older given/family columns metacheck's modules read (ref_accuracy)
  names_df <- function(persons) {
    data.frame(
      given = vapply(persons, \(p) as.character(p$given %||% NA), ""),
      family = vapply(persons, \(p) as.character(p$family %||% NA), "")
    )
  }
  for (tbl in c("bib_match", "info_match")) {
    paper[[tbl]]$authors <- lapply(paper[[tbl]]$author, names_df)
    paper[[tbl]]$editors <- lapply(paper[[tbl]]$editor, names_df)
  }

  paper$extraction <- extraction

  # links split by a space when the PDF was read (see .repair_links())
  paper <- .paper_repair_text(paper)

  .paper_coerce(paper)
}

#' Read a bibr export schema 12.x file
#'
#' Called by `.read_bibr()` for a file with a root `schema_version`.
#'
#' @param file_path path to the JSON file
#' @param include_images whether to keep figure images
#' @returns a paper object
#' @noRd
.read_bibr12 <- function(file_path, include_images = FALSE) {
  x <- jsonlite::read_json(file_path, simplifyVector = FALSE)
  sidecar_path <- .bibr13_sidecar_path(file_path)
  if (file.exists(sidecar_path)) {
    x <- .bibr13_merge_sidecar(x, sidecar_path)
  }
  .read_bibr12_from_list(x, include_images = include_images, label = basename(file_path))
}

#' Build a paper object from a parsed bibr 12.x/13.x export list
#'
#' @param x named list parsed from bibr 12.x/13.x JSON or reconstructed from
#'   a Parquet corpus archive
#' @param include_images whether to keep figure images
#' @param label file or source label for error messages
#' @returns a paper object
#' @noRd
.read_bibr12_from_list <- function(x, include_images = FALSE, label = "<memory>") {
  # keys read exactly ([[ ]], not $), which matches a unique prefix (U25)

  version <- as.character(x[["schema_version"]][[1]])
  if (!grepl("^1[23]\\.", version)) {
    major <- suppressWarnings(as.integer(sub("^\\s*([0-9]+).*$", "\\1", version)))
    advice <- if (isTRUE(major > 13)) {
      "Update metacheck, or extract the paper again with a bibr version that writes schema 12.x or 13.x."
    } else {
      "Extract the paper again with a bibr version that writes schema 12.x or 13.x."
    }
    stop("bibr export schema ", version, " is not supported: metacheck ",
         "reads schema 12.x and 13.x and the older files without a root ",
         "schema_version (", label, "). ", advice, call. = FALSE)
  }

  tables <- lapply(stats::setNames(nm = names(.bibr12_tables)), \(tbl) {
    .bibr12_rows(x[[tbl]], .bibr12_cols[[tbl]])
  })

  # metacheck keeps degrees of freedom in parentheses, as printed: "(28)"
  paren_df <- function(vals) {
    lapply(vals, \(df) {
      if (is.null(df) || grepl("^\\(.*\\)$", df)) df else paste0("(", df, ")")
    })
  }
  tables$eq$df <- paren_df(tables$eq$df)
  tables$stat$df <- paren_df(tables$stat$df)

  # v13 splits eq[] into stat[] (inline statistics) and equation[] (formulas);
  # mirror stat[] into paper$eq so existing checks reading paper$eq keep working
  if (grepl("^13\\.", version) && is.null(x[["eq"]]) && length(x[["stat"]])) {
    tables$eq <- tables$stat
    names(tables$eq)[names(tables$eq) == "stat_id"] <- "eq_id"
  }

  if (!include_images) tables$figure$image <- NULL

  info <- .bibr12_info(x[["metadata"]], x[["source"]], version, x[["extraction"]][["producer"]])
  .bibr12_paper(x[["paper_id"]], info, tables, x[["extraction"]])
}

# TRUE when a parsed JSON paper object (without a root schema_version) was
# written from a 12.x paper via paper_write(schema_version = NULL) (U259).
.is_bibr12_paper_object_data <- function(data) {
  if (!is.list(data)) return(FALSE)
  info <- data[["info"]]
  if (is.null(info)) return(FALSE)
  sv <- if (is.data.frame(info)) {
    if ("schema_version" %in% names(info) && nrow(info) > 0L) info[["schema_version"]][[1L]] else NULL
  } else if (is.list(info)) {
    if (!is.null(names(info))) {
      info[["schema_version"]]
    } else if (length(info) > 0L && is.list(info[[1L]])) {
      info[[1L]][["schema_version"]]
    } else {
      NULL
    }
  } else {
    NULL
  }
  is.character(sv) && length(sv) >= 1L && !is.na(sv[[1L]]) && grepl("^1[23]\\.", sv[[1L]])
}

# Read back a 12.x paper written as a paper object (paper_write(schema_version
# = NULL)) without running .bibr10_to_bibr12() over its 12.x tables (U259).
.read_bibr12_paper_object <- function(file_path, include_images = FALSE) {
  x <- jsonlite::read_json(file_path, simplifyVector = FALSE)
  info_rows <- x[["info"]]
  row <- if (is.list(info_rows) && length(info_rows) > 0L && is.null(names(info_rows))) {
    info_rows[[1L]]
  } else if (is.list(info_rows)) {
    info_rows
  } else {
    list()
  }
  version <- as.character(row[["schema_version"]][[1L]] %||% "12.0")
  extraction <- x[["extraction"]]
  producer <- if (is.list(extraction)) extraction[["producer"]] else NULL
  info <- .bibr12_info(row, row, version, producer)
  for (col in c("file_hash", "bibr_version")) {
    if (col %in% names(row)) {
      val <- row[[col]]
      info[[col]] <- if (length(val) == 0L || is.null(val)) NA_character_ else as.character(val[[1L]])
    }
  }
  tables <- lapply(stats::setNames(nm = names(.bibr12_tables)), \(tbl) {
    key <- .bibr12_tables[[tbl]]
    rows <- x[[key]]
    if (!is.list(rows)) rows <- list()
    .bibr12_rows(rows, .bibr12_cols[[tbl]])
  })
  if (!include_images) tables$figure$image <- NULL
  pid <- x[["paper_id"]]
  pid <- if (length(pid) >= 1L) as.character(pid[[1L]]) else NA_character_
  .bibr12_paper(pid, info, tables, extraction)
}

#' Convert a paper to bibr export schema 12.0 or 12.6
#'
#' Called by `paper_write(schema_version = "12.0")`. Keeps the extraction
#' block of the paper (a bibr export keeps bibr as its producer and the time
#' bibr extracted it) and names metacheck as the converter. A paper in 12.0
#' form is written as 12.0. A paper in 12.6 form that metacheck converted
#' itself (from a publisher's XML) is written as 12.6, with its 12.6 keys. A
#' paper read from a later 12.x bibr export is not rewritten, since the
#' rewrite would have to keep keys metacheck does not know.
#'
#' @param paper a paper object in 12.0 or 12.6 form
#' @returns a list that `jsonlite::write_json(auto_unbox = TRUE)` writes as
#'   a 12.0 or 12.6 export
#' @noRd
.paper_to_bibr12 <- function(paper, target_version = NULL) {
  if (!.is_bibr12(paper)) {
    req_ver <- target_version %||% "12.0"
    stop("paper_write(schema_version = \"", req_ver, "\") writes papers read from a ",
         "bibr 12.x or 13.x export, or converted from Grobid TEI with ",
         "grobid_to_bibr(schema_version = \"12.0\"); '", paper$paper_id,
         "' is in metacheck's older format", call. = FALSE)
  }
  source_version <- paper$info$schema_version[[1]]
  converted <- !identical(paper$extraction$producer$name, "bibr")
  write_v13 <- identical(target_version, "13.0")
  if (write_v13) {
    if (!identical(source_version, "13.0") && !identical(source_version, "12.0") &&
        !(identical(source_version, "12.6") && converted)) {
      stop("paper_write(schema_version = \"13.0\") cannot rewrite '",
           paper$paper_id, "': it was read from bibr export schema ", source_version,
           ", and a rewrite keeps every key, including those metacheck does ",
           "not know", call. = FALSE)
    }
    version <- "13.0"
  } else {
    if (!identical(source_version, "12.0") && !(identical(source_version, "12.6") && converted)) {
      stop("paper_write(schema_version = \"12.0\") cannot rewrite '",
           paper$paper_id, "': it was read from bibr export schema ", source_version,
           ", and a rewrite keeps every key, including those metacheck does ",
           "not know", call. = FALSE)
    }
    version <- source_version
  }

  warnings <- paper$extraction$warnings %||% list()
  warn <- function(code, message) {
    warnings[[length(warnings) + 1L]] <<- list(code = code, message = message)
  }

  tables <- lapply(stats::setNames(nm = names(.bibr12_tables)), \(tbl) {
    df <- paper[[.bibr12_tables[[tbl]]]]
    columns <- if (is.data.frame(df)) as.list(df) else list()
    out <- .bibr12_df(columns, .bibr12_cols[[tbl]], n = NROW(df))
    if (identical(version, "12.0")) {
      out <- out[setdiff(names(out), c(.bibr12_v126$cols[[tbl]], .bibr13_only$cols[[tbl]]))]
    } else if (identical(version, "12.6")) {
      out <- out[setdiff(names(out), .bibr13_only$cols[[tbl]])]
    } else if (identical(version, "13.0")) {
      out <- out[setdiff(names(out), .bibr13_drop_126$cols[[tbl]])]
    }
    out
  })

  # 12.x/13.x write degrees of freedom bare: "28"
  tables$eq$df <- sub("^\\((.*)\\)$", "\\1", tables$eq$df)
  tables$stat$df <- sub("^\\((.*)\\)$", "\\1", tables$stat$df)

  if (write_v13) {
    # derive stat[] from eq[] if stat[] is empty (e.g. upgrading a 12.0 paper)
    if (!nrow(tables$stat) && nrow(tables$eq)) {
      tables$stat <- tables$eq
      names(tables$stat)[names(tables$stat) == "eq_id"] <- "stat_id"
    }
    # ensure text$kind is populated for every row in strict v13 exports
    if (nrow(tables$text) && anyNA(tables$text$kind)) {
      tables$text$kind <- .bibr13_fill_text_kind(
        tables$text, tables$section, tables$bib, tables$figure,
        tables$table, tables$footnote
      )
    }
    # canonical v13 text column order (text_id first)
    v13_text_cols <- c("text_id", "text", "kind", "paragraph_id", "section_id",
                       "page_number", "formatted")
    tables$text <- tables$text[intersect(v13_text_cols, names(tables$text))]
    # normalize v13 xref_type renames (foot -> footnote, supplementary -> supplement)
    if (nrow(tables$xref)) {
      xt <- tables$xref$xref_type
      xt[xt == "foot"] <- "footnote"
      xt[xt == "supplementary"] <- "supplement"
      tables$xref$xref_type <- xt
    }
    # v13 drops synthetic footnote/figure/table section_type values
    if (nrow(tables$section)) {
      st <- tables$section$section_type
      st[st %in% c("footnote", "figure", "table")] <- "unknown"
      tables$section$section_type <- st
    }
  }

  # match rows made by metacheck's add_bib_match() have the older columns, also
  # when it added them beside bibr's own
  for (tbl in c("bib_match", "metadata_match")) {
    df <- paper[[.bibr12_tables[[tbl]]]]
    rows <- tables[[tbl]]
    if (!NROW(df)) next

    for (who in c("author", "editor")) {
      older <- df[[paste0(who, "s")]]
      if (is.list(older)) {
        only_older <- lengths(df[[who]] %||% vector("list", nrow(df))) == 0 &
          vapply(older, NROW, integer(1)) > 0
        rows[[who]][only_older] <- lapply(older[only_older], \(p) {
          if (!is.data.frame(p) || !nrow(p)) return(NULL)
          lapply(seq_len(nrow(p)), \(i) {
            person <- list(given = p$given[[i]], family = p$family[[i]])
            person[!is.na(person)]
          })
        })
      }
    }

    if (is.null(df$published_date) && !is.null(df$date)) {
      date <- as.character(df$date)
      iso <- grepl("^[0-9]{4}(-[0-9]{2}(-[0-9]{2})?)?$", date)
      rows$published_date <- ifelse(iso, date, NA_character_)
    }

    off_scale <- !is.na(rows$score) & (rows$score < 0 | rows$score > 1)
    if (any(off_scale)) {
      rows$score[off_scale] <- NA_real_
      warn("METACHECK_MATCH_SCORE_NOT_0_1", sprintf(
        "%d %s score(s) were not on the 0-1 scale (e.g. CrossRef relevance scores) and were written as null",
        sum(off_scale), tbl))
    }

    services <- c("crossref", "openalex", "datacite", "doi.org", "openlibrary",
                  "ror", "manual", "other")
    rows$service[!rows$service %in% services] <- "other"
    rows$bib_type <- .bibr12_bib_type(rows$bib_type)
    rows$doi <- .bibr12_doi(rows$doi)

    tables[[tbl]] <- rows
  }

  # arrays: I() keeps a one-element array an array under auto_unbox
  tables <- lapply(stats::setNames(nm = names(tables)), \(tbl) {
    rows <- tables[[tbl]]
    cols <- .bibr12_cols[[tbl]]
    cols <- cols[names(cols) %in% names(rows)] # a 12.0 export left out 12.6's
    for (col in names(cols)[cols %in% c("chr[]", "int[]")]) {
      rows[[col]] <- lapply(rows[[col]], I)
    }
    for (col in names(cols)[cols == "chr[][]"]) {
      rows[[col]] <- lapply(rows[[col]], \(x) lapply(x, I))
    }
    rows
  })

  info <- paper$info
  metadata_full <- .bibr12_df(as.list(info), .bibr12_cols$metadata, n = 1L) |>
    as.list() |>
    lapply(\(v) if (is.list(v)) I(v[[1]]) else v[[1]])
  metadata <- metadata_full
  v126_extras <- NULL
  if (identical(version, "12.0")) {
    metadata <- metadata[setdiff(names(metadata), .bibr12_v126$cols$metadata)]
  } else if (identical(version, "13.0")) {
    dropped <- .bibr13_collect_dropped_126(paper, metadata_full)
    if (length(dropped$fields)) {
      msg <- sprintf(
        "Strict bibr 13.0 export omitted populated 12.6 field(s): %s",
        paste(dropped$fields, collapse = ", ")
      )
      warn("METACHECK_V13_DROPPED_FIELDS", msg)
      warning(
        msg, " (paper '", paper$paper_id, "'). Pass sidecar = TRUE to paper_write() ",
        "or write_bibr_jsonl() to preserve them losslessly.",
        call. = FALSE
      )
      v126_extras <- dropped$extras
    }
    metadata <- metadata[.bibr13_metadata_cols]
  }

  # bibr's input formats; another (a publisher's own XML, "xml") is written
  # as "unknown", as the paper keeps it
  formats <- c("pdf", "docx", "jats", "tei", "html", "epub", "unknown")
  input_format <- as.character(info$input_format[[1]])
  if (!input_format %in% formats) input_format <- "unknown"
  source <- list(
    file_name = as.character(info$file_name[[1]]),
    sha256 = as.character(info$sha256[[1]] %||% NA),
    input_format = input_format
  )

  extraction <- paper$extraction
  extraction <- extraction[intersect(names(extraction), .bibr12_extraction_keys)]
  extraction["converter"] <- list(list(
    name = "metacheck",
    version = as.character(utils::packageVersion("metacheck")),
    build_sha = NULL
  ))
  # when the producer extracted the content, which a converter keeps
  extraction["completed_at"] <- list(
    extraction$completed_at %||%
      format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  for (key in c("ocr", "llm")) {
    if (!key %in% names(extraction)) extraction[key] <- list(NULL)
  }
  extraction["warnings"] <- list(warnings)
  first <- intersect(c("producer", "converter", "completed_at", "ocr", "llm"),
                     names(extraction))
  extraction <- extraction[c(first, setdiff(names(extraction), first))]

  table_order <- if (write_v13) {
    c("author", "affiliation", "funding", "text", "section", "url",
      "bib", "bib_author", "xref", "figure", "table", "footnote",
      "equation", "stat", "supplement", "subject", "contributor",
      "review", "review_text", "metadata_match", "affiliation_match",
      "funding_match", "bib_match")
  } else {
    c("author", "affiliation", "funding", "text", "section", "url",
      "bib", "xref", "figure", "table", "footnote", "eq",
      # in bibr's order
      if (identical(version, "12.6")) {
        c("supplement", "subject", "related", "contributor", "review",
          "review_text")
      },
      "metadata_match", "affiliation_match", "funding_match",
      "bib_match")
  }

  out <- c(
    list(
      paper_id = as.character(paper$paper_id),
      schema_version = version,
      source = source,
      metadata = metadata
    ),
    tables[table_order],
    list(extraction = extraction)
  )
  if (!is.null(v126_extras)) attr(out, "v126_extras") <- v126_extras
  out
}

# Companion sidecar path for lossless preservation of 12.6 fields dropped by
# strict bibr 13.0 export.
.bibr13_sidecar_path <- function(file_path) {
  paste0(sub("\\.json$", "", file_path, ignore.case = TRUE), ".v126-extras.json")
}

# Collect populated 12.6 fields that strict bibr 13.0 cannot hold.
.bibr13_collect_dropped_126 <- function(paper, metadata_full) {
  fields <- character(0)
  extras <- list(
    paper_id = as.character(paper$paper_id),
    schema_version = "13.0-extras"
  )

  # 1. Dropped 12.6 metadata fields (14 fields)
  drop_meta <- setdiff(names(.bibr12_cols$metadata), .bibr13_metadata_cols)
  meta_extras <- list()
  for (k in drop_meta) {
    v <- metadata_full[[k]]
    if (length(v) && !all(is.na(v))) {
      if (is.character(v) && !any(nzchar(trimws(v[!is.na(v)])))) next
      fields <- c(fields, paste0("metadata.", k))
      meta_extras[[k]] <- v
    }
  }
  if (length(meta_extras)) extras$metadata <- meta_extras

  # 2. Dropped 12.6 table columns (funding.recipients, bib.relation, figure.alt_text/image_file)
  id_cols <- c(funding = "funding_id", bib = "bib_id", figure = "figure_id")
  tbl_extras <- list()
  for (tbl in names(.bibr13_drop_126$cols)) {
    df <- paper[[.bibr12_tables[[tbl]]]]
    if (!is.data.frame(df) || !nrow(df)) next
    id_col <- id_cols[[tbl]]
    for (col in .bibr13_drop_126$cols[[tbl]]) {
      if (!col %in% names(df)) next
      vals <- df[[col]]
      has_val <- if (is.list(vals)) {
        vapply(vals, \(x) length(x) > 0L && any(!is.na(x) & nzchar(as.character(x))), logical(1))
      } else {
        !is.na(vals) & nzchar(trimws(as.character(vals)))
      }
      if (!any(has_val)) next
      fields <- c(fields, paste0(tbl, ".", col))
      ids <- if (id_col %in% names(df)) df[[id_col]][has_val] else which(has_val)
      kept_vals <- if (is.list(vals)) lapply(vals[has_val], I) else as.list(vals[has_val])
      entries <- Map(\(id, val) {
        rec <- list(val)
        names(rec) <- col
        c(stats::setNames(list(id), id_col), rec)
      }, ids, kept_vals)
      tbl_extras[[tbl]] <- c(tbl_extras[[tbl]], unname(entries))
    }
  }
  if (length(tbl_extras)) extras$tables <- tbl_extras

  # 3. Dropped 12.6 `related` table
  rel <- paper[["related"]]
  if (is.data.frame(rel) && nrow(rel) > 0L) {
    fields <- c(fields, "related")
    rel_df <- .bibr12_df(as.list(rel), .bibr12_cols$related, n = nrow(rel))
    extras$related <- lapply(seq_len(nrow(rel_df)), \(i) as.list(rel_df[i, , drop = FALSE]))
  }

  list(fields = fields, extras = if (length(fields)) extras else NULL)
}

# Merge a lossless .v126-extras.json sidecar back into a parsed v13 JSON list.
.bibr13_merge_sidecar <- function(x, sidecar_path) {
  sc <- tryCatch(jsonlite::read_json(sidecar_path, simplifyVector = FALSE), error = \(e) NULL)
  if (!is.list(sc)) return(x)
  if (!is.null(sc$paper_id) && !is.null(x$paper_id) && !identical(as.character(sc$paper_id), as.character(x$paper_id))) {
    return(x)
  }
  if (is.list(sc$metadata) && is.list(x$metadata)) {
    for (k in names(sc$metadata)) {
      if (is.null(x$metadata[[k]])) x$metadata[[k]] <- sc$metadata[[k]]
    }
  }
  if (is.list(sc$related) && (is.null(x$related) || !length(x$related))) {
    x$related <- sc$related
  }
  id_cols <- c(funding = "funding_id", bib = "bib_id", figure = "figure_id")
  if (is.list(sc$tables)) {
    for (tbl in names(sc$tables)) {
      rows <- x[[tbl]]
      if (!is.list(rows) || !length(rows)) next
      id_col <- id_cols[[tbl]]
      row_ids <- vapply(rows, \(r) as.character(r[[id_col]] %||% NA_character_), character(1))
      for (entry in sc$tables[[tbl]]) {
        eid <- as.character(entry[[id_col]] %||% NA_character_)
        at <- which(row_ids == eid)
        if (!length(at)) next
        for (col in setdiff(names(entry), id_col)) {
          rows[[at[[1L]]]][[col]] <- entry[[col]]
        }
      }
      x[[tbl]] <- rows
    }
  }
  x
}

# Columns added in bibr 13.0 (stripped when writing 12.0 or 12.6)
.bibr13_only <- list(
  cols = list(
    text = "kind",
    url = "where"
  ),
  tables = c("bib_author", "equation", "stat")
)

# Columns metacheck's 12.6 publisher-XML extension tracks that strict bibr 13.0
# does not define (stripped when writing strict 13.0)
.bibr13_drop_126 <- list(
  cols = list(
    funding = "recipients",
    bib = "relation",
    figure = c("alt_text", "image_file")
  )
)

# Exact 30 metadata keys of bibr export schema 13.0, in canonical order
.bibr13_metadata_cols <- c(
  "title", "title_formatted", "abstract", "abstract_formatted", "keywords",
  "doi", "pmid", "pmcid", "arxiv", "language", "paper_type", "article_type",
  "oecd_l1", "oecd_l2", "journal", "volume", "issue", "first_page",
  "last_page", "issn", "publisher", "published", "published_date", "license",
  "license_url", "license_spdx", "funding_statement", "coi_statement",
  "ethics_statement", "data_availability"
)

# Fill missing text$kind values when upgrading a 12.x paper to 13.0
.bibr13_fill_text_kind <- function(text, section, bib, figure, table, footnote) {
  kind <- text$kind
  tids <- text$text_id
  sec_type <- rep(NA_character_, nrow(text))
  if (nrow(section)) {
    m <- match(text$section_id, section$section_id)
    sec_type[!is.na(m)] <- section$section_type[m[!is.na(m)]]
  }
  ref_ids <- unique(c(
    if (nrow(bib)) bib$text_id else integer(0),
    tids[!is.na(sec_type) & sec_type == "references"]
  ))
  cap_ids <- unique(c(
    if (nrow(figure)) figure$text_id else integer(0),
    if (nrow(table)) table$text_id else integer(0)
  ))
  fn_ids <- if (nrow(footnote)) footnote$text_id else integer(0)
  abs_ids <- tids[!is.na(sec_type) & sec_type == "abstract"]

  miss <- is.na(kind)
  kind[miss & tids %in% fn_ids] <- "footnote"
  miss <- is.na(kind)
  kind[miss & tids %in% cap_ids] <- "caption"
  miss <- is.na(kind)
  kind[miss & tids %in% ref_ids] <- "reference"
  miss <- is.na(kind)
  kind[miss & tids %in% abs_ids] <- "abstract"
  kind[is.na(kind)] <- "body"
  kind
}

# What bibr export schema 12.6 added to 12.0: the columns of existing tables
# (and of the metadata), and the new tables. A 12.0 export leaves all of them
# out; a 12.6 export writes them all, so a paper read from a publisher's XML,
# written and read back, keeps everything metacheck read from it.
.bibr12_v126 <- list(
  cols = list(
    metadata = c("title_formatted", "abstract_formatted",
                 "article_type", "received_date", "revised_date", "accepted_date",
                 "copyright_statement", "copyright_holder", "copyright_year",
                 "significance_statement", "ai_statement",
                 "open_practices_statement", "word_count", "figure_count",
                 "table_count", "ref_count", "page_count"),
    affiliation = "ror",
    funding = c("funder_doi", "recipients"),
    url = "table_id",
    bib = "relation",
    figure = c("alt_text", "image_file"),
    table = "header_rows"
  ),
  tables = c("subject", "related", "contributor", "supplement", "review",
             "review_text")
)

#' Normalize DOIs for bibr 12.x: bare and lowercase, NA when not a DOI
#'
#' @param x character vector
#' @returns character vector
#' @noRd
.bibr12_doi <- function(x) {
  x <- tolower(doi_clean(x))
  x[!doi_valid_format(x)] <- NA_character_
  x
}

#' Map reference types to the bibr 12.x vocabulary
#'
#' @param x character vector of bibtex, CrossRef or 12.x types
#' @returns character vector
#' @noRd
.bibr12_bib_type <- function(x) {
  types <- c("journal_article", "book", "book_chapter", "dataset", "software",
             "preprint", "conference_paper", "report", "thesis", "other")
  map <- c(
    article = "journal_article", "journal-article" = "journal_article",
    incollection = "book_chapter", inbook = "book_chapter",
    "book-chapter" = "book_chapter", inproceedings = "conference_paper",
    conference = "conference_paper",
    "proceedings-article" = "conference_paper", techreport = "report",
    phdthesis = "thesis", mastersthesis = "thesis",
    dissertation = "thesis", "posted-content" = "preprint"
  )
  x <- as.character(x)
  mapped <- !is.na(x) & x %in% names(map)
  x[mapped] <- map[x[mapped]]
  x[!is.na(x) & !x %in% types] <- "other"
  x
}

#' SHA-256 digest of a file
#'
#' The name the bibr import and the Dryad check use; the work is done by
#' .sha256_file() (R/provenance.R), which reproducibility_check() also uses.
#'
#' @param path file path
#' @returns 64 lowercase hex characters, or NA when neither R >= 4.5 nor the
#'   digest package is available
#' @noRd
.bibr12_sha256 <- function(path) .sha256_file(path)
