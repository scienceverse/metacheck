# A paper stored in metacheck's older form, brought to the 12.x form ----
#
# Before bibr export schema 12, metacheck saved a paper converted from
# Grobid's output as JSON without a `schema_version` (its info says bibr
# 10.x). `.read_bibr()` reads such a file as it always did and
# `.bibr10_to_bibr12()` then gives the paper the tables and columns of the
# 12.x form, as `.grobid_to_bibr12()` makes them, so that every paper has one
# form whatever it was read from. What differs between the two forms:
#
# - sections, references and the targets of cross-references counted from 0,
#   and count from 1;
# - a cross-reference's `xref_id` was the row it cites, which is `target_id`;
#   `xref_id` is the row's own key;
# - a caption or footnote was text in a section of type "figure", "table" or
#   "foot"; it is text without a section that `figure`, `table` or `footnote`
#   points at with `text_id`;
# - an author's affiliation was a column of `author`, and is the
#   `affiliation` table.
#
# The text rows keep their order and their `text_id`, so a caption of several
# sentences stays several rows (`.grobid_to_bibr12()` makes it one). Only
# this one older layout is converted: a file without a `schema_version` that
# has another layout stops with a message.

#' The 12.x section type of a Grobid section type
#'
#' @param x section types as Grobid's TEI and metacheck's older form name
#'   them
#' @returns the 12.x names; "unknown" for a type 12.x does not have
#' @noRd
.bibr12_section_type <- function(x) {
  map <- c(
    acknowledgement = "acknowledgment", annex = "appendix",
    availability = "data_availability", conflict = "coi",
    contribution = "author_contributions", foot = "footnote"
  )
  x <- as.character(x)
  mapped <- !is.na(x) & x %in% names(map)
  x[mapped] <- map[x[mapped]]
  x[!is.na(x) & !x %in% c(
    "title", "abstract", "intro", "method", "results", "discussion",
    "references", "acknowledgment", "funding", "keywords", "endnote",
    "appendix", "data_availability", "author_contributions", "coi",
    "ethics", "footnote", "table", "figure", "unknown"
  )] <- "unknown"
  x
}

#' Bring a paper read from metacheck's older JSON to the 12.x form
#'
#' @param paper the paper `.read_bibr()` made from a file without a
#'   `schema_version`
#' @param file_name the file's name, for the message
#' @returns a paper in bibr export schema 12.x form
#' @noRd
.bibr10_to_bibr12 <- function(paper, file_name = paper$paper_id) {
  tx <- paper$text
  sec <- paper$section
  known <- is.data.frame(tx) && all(c("text", "text_id", "section_id") %in% names(tx)) &&
    is.data.frame(sec) && all(c("section_id", "section_type") %in% names(sec))
  if (!known) {
    stop(file_name, " was saved in an older form of bibr output that ",
         "metacheck no longer reads (bibr ", paper$info$bibr_version[[1]] %||% "?",
         "); convert the paper again with convert()", call. = FALSE)
  }
  na_if_empty <- function(x) {
    x <- as.character(x)
    x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
    x
  }
  col <- function(df, name, n = NROW(df)) df[[name]] %||% rep(NA, n)
  # ids that counted from 0 count from 1
  from1 <- function(id) {
    id <- suppressWarnings(as.integer(id))
    if (length(id) && any(id %in% 0L)) id + 1L else id
  }

  # sections: the float sections go, the others are numbered from 1 ----
  float_type <- c("figure", "table", "foot")
  is_float <- sec$section_type %in% float_type
  keep <- sec[!is_float, , drop = FALSE]
  header <- na_if_empty(keep$header)
  header[grepl("^\\[div-\\d+\\]$", header)] <- NA_character_
  sections <- list(
    section_id = seq_len(nrow(keep)),
    header = header,
    level = rep(1L, nrow(keep)),
    section_type = .bibr12_section_type(keep$section_type)
  )
  text_section <- match(tx$section_id, keep$section_id)

  # figures, tables and footnotes point at their text ----
  # Never match NA section_id to NA text rows (U261)
  rows_of <- function(section_id) {
    section_id <- section_id[!is.na(section_id)]
    if (!length(section_id)) return(integer(0))
    tx$text_id[tx$section_id %in% section_id]
  }
  float <- function(df) {
    n <- NROW(df)
    sid <- col(df, "section_id")
    tid <- vapply(seq_len(n), \(i) rows_of(sid[[i]])[1] %||% NA_integer_, integer(1))
    head <- sec$header[match(sid, sec$section_id)]
    said <- vapply(seq_len(n), \(i) {
      if (is.na(sid[[i]])) return("")
      paste(tx$text[tx$section_id %in% sid[[i]]], collapse = " ")
    }, character(1))
    caption <- na_if_empty(col(df, "caption"))
    caption[is.na(caption)] <- na_if_empty(said)[is.na(caption)]
    list(
      id = seq_len(n),
      label = na_if_empty(gsub("[^0-9A-Za-z.]|^(fig(ure)?|tab(le)?)\\.?", "", head,
                               ignore.case = TRUE)),
      text_id = tid, caption = caption,
      page_number = suppressWarnings(as.integer(col(df, "page_number")))
    )
  }
  fig <- float(paper$figure)
  figure <- list(figure_id = fig$id, label = fig$label, text_id = fig$text_id,
                 image = col(paper$figure, "image"), caption = fig$caption,
                 page_number = fig$page_number)
  tab <- float(paper$table)
  table <- list(table_id = tab$id, label = tab$label, text_id = tab$text_id,
                html = col(paper$table, "html"),
                contents = paper$table$contents %||% vector("list", NROW(paper$table)),
                caption = tab$caption, page_number = tab$page_number)
  foot_rows <- rows_of(sec$section_id[sec$section_type %in% "foot"])
  footnote <- list(footnote_id = seq_along(foot_rows),
                   label = rep(NA_character_, length(foot_rows)),
                   text_id = foot_rows)

  # references ----
  bib <- paper$bib
  n_bib <- NROW(bib)
  year <- suppressWarnings(as.integer(col(bib, "year")))
  bib_tbl <- list(
    bib_id = from1(col(bib, "bib_id")),
    text_id = suppressWarnings(as.integer(col(bib, "text_id"))),
    bib_type = .bibr12_bib_type(col(bib, "bib_type")),
    doi = .bibr12_doi(na_if_empty(col(bib, "doi"))),
    title = na_if_empty(col(bib, "title")),
    authors = na_if_empty(col(bib, "authors")),
    editors = na_if_empty(col(bib, "editors")),
    publisher = na_if_empty(col(bib, "publisher")),
    year = year,
    year_suffix = na_if_empty(col(bib, "year_suffix")),
    published_date = ifelse(!is.na(year) & year >= 1000 & year <= 2999,
                            sprintf("%04d", year), NA_character_),
    container = na_if_empty(col(bib, "container")),
    volume = na_if_empty(col(bib, "volume")),
    issue = na_if_empty(col(bib, "issue")),
    first_page = na_if_empty(col(bib, "first_page")),
    last_page = na_if_empty(col(bib, "last_page")),
    is_in_press = rep(FALSE, n_bib)
  )
  zero_based <- n_bib > 0 && any(suppressWarnings(as.integer(bib$bib_id)) %in% 0L)

  # cross-references: xref_id was the row cited ----
  xr <- paper$xref
  xref_types <- c(bibr = "bib", bib = "bib", figure = "figure", table = "table",
                  foot = "foot", formula = "equation", equation = "equation")
  xr <- xr[xr$xref_type %in% names(xref_types), , drop = FALSE]
  target <- suppressWarnings(as.integer(col(xr, "xref_id")))
  # the rows of the older form were numbered from 0 in document order
  if (zero_based || any(target %in% 0L)) target <- target + 1L
  xref <- list(
    xref_id = seq_len(NROW(xr)), target_id = target,
    xref_type = unname(xref_types[as.character(xr$xref_type)]),
    contents = as.character(col(xr, "contents")),
    text_id = suppressWarnings(as.integer(col(xr, "text_id")))
  )

  # authors and their affiliations ----
  au <- paper$author
  n_au <- NROW(au)
  affs <- lapply(seq_len(n_au), \(i) {
    a <- as.character(unlist(col(au, "affiliation")[[i]]))
    a[!is.na(a) & nzchar(trimws(a))]
  })
  aff_text <- unique(unlist(affs))
  author <- list(
    author_id = seq_len(n_au),
    given = na_if_empty(col(au, "given")),
    family = na_if_empty(col(au, "family")),
    email = na_if_empty(col(au, "email")),
    corresponding = as.logical(col(au, "corresponding")) %in% TRUE,
    orcid = na_if_empty(col(au, "orcid")),
    role = lapply(seq_len(n_au), \(i) as.character(unlist(col(au, "role")[[i]]))),
    credit_roles = rep(list(character(0)), n_au)
  )
  affiliation <- list(
    affiliation_id = seq_along(aff_text),
    text = aff_text,
    author_ids = lapply(aff_text, \(a) which(vapply(affs, \(x) a %in% x, logical(1))))
  )

  # the Crossref matches add_bib_match() stored ----
  bm <- paper$bib_match
  bib_match <- NULL
  if (is.data.frame(bm) && nrow(bm)) {
    persons <- function(x) lapply(x, \(p) {
      if (!is.data.frame(p) || !nrow(p)) return(list())
      lapply(seq_len(nrow(p)), \(i) list(given = p$given[[i]], family = p$family[[i]]))
    })
    bib_match <- as.list(bm[intersect(names(bm), names(.bibr12_cols$bib_match))])
    bib_match$bib_id <- if (zero_based) as.integer(bm$bib_id) + 1L else as.integer(bm$bib_id)
    bib_match$author <- persons(bm$authors %||% vector("list", nrow(bm)))
    bib_match$editor <- persons(bm$editors %||% vector("list", nrow(bm)))
  }

  # metadata, source and producer ----
  info <- paper$info
  metadata <- list(
    title = na_if_empty(info$title[[1]] %||% NA),
    keywords = list(as.character(unlist(info$keywords))),
    doi = .bibr12_doi(na_if_empty(info$doi[[1]] %||% NA)),
    paper_type = na_if_empty(info$paper_type[[1]] %||% NA),
    oecd_l1 = na_if_empty(info$oecd_l1[[1]] %||% NA),
    oecd_l2 = na_if_empty(info$oecd_l2[[1]] %||% NA)
  )
  made_by <- as.character(info$input_format[[1]] %||% NA)
  grobid <- grepl("^grobid", made_by, ignore.case = TRUE)
  producer <- list(
    name = if (grobid) "grobid" else "bibr",
    version = if (grobid) sub("^grobid\\s*", "", made_by, ignore.case = TRUE) else
      as.character(info$bibr_version[[1]] %||% "unknown"),
    build_sha = NULL
  )
  source <- list(file_name = basename(as.character(info$file_name[[1]] %||% NA)),
                 sha256 = NA_character_, input_format = "pdf")
  extraction <- list(
    producer = producer,
    converter = list(name = "metacheck",
                     version = as.character(utils::packageVersion("metacheck")),
                     build_sha = NULL),
    completed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    ocr = NULL,
    llm = NULL,
    warnings = list(list(
      code = "METACHECK_FROM_OLDER_FORM",
      message = paste(
        "The paper was saved in metacheck's older form and brought to the",
        "12.x form on reading: a caption of several sentences is several",
        "text rows, and the source file's SHA-256 is unknown.")))
  )

  url <- paper$url
  eq <- paper$eq
  tables <- list(
    author = author,
    affiliation = affiliation,
    text = list(text = tx$text, text_id = tx$text_id,
                paragraph_id = col(tx, "paragraph_id"), section_id = text_section,
                page_number = col(tx, "page_number"), formatted = col(tx, "formatted")),
    section = sections,
    url = list(url_id = seq_len(NROW(url)), href = col(url, "href"),
               link_text = col(url, "link_text"), text_id = col(url, "text_id")),
    bib = bib_tbl,
    xref = xref,
    figure = figure,
    table = table,
    footnote = footnote,
    eq = list(eq_id = seq_len(NROW(eq)), text_id = col(eq, "text_id"),
              grp_id = col(eq, "grp_id"), lhs = col(eq, "lhs"), df = col(eq, "df"),
              comp = col(eq, "comp"), rhs = col(eq, "rhs")),
    bib_match = bib_match
  )

  .bibr12_paper(paper$paper_id, .bibr12_info(metadata, source, "12.0", producer),
                tables, extraction)
}
