#' Convert Grobid TEI to a paper in bibr export schema 12.x form
#'
#' Called by `.grobid_to_bibr(schema_version = "12.0")`. The body text is
#' split into sentences as `.grobid_to_bibr()` does; captions and footnotes
#' are one text row each, with no section, after the body and the reference
#' list. Ids are 1-based positions in document order, and cross-reference
#' targets are looked up from the xml:id each `<ref>` points at.
#'
#' The source is the PDF Grobid read when it sits next to the TEI (published.pdf
#' for published.pdf.tei.xml or published.xml), else the TEI file. The
#' producer is Grobid (the version in the TEI header), which also says when it
#' extracted the content, and the converter metacheck. Metacheck's own warning
#' codes start with METACHECK_.
#'
#' @param xml_path path to a single XML file
#' @param schema_version the export schema version ("12.0")
#' @param pdf_repairs passed to `.xml_read_grobid()`: FALSE for TEI translated
#'   from a publisher's XML, whose numbers a PDF never split
#' @returns a paper object
#' @noRd
.grobid_to_bibr12 <- function(xml_path, schema_version = "12.0", pdf_repairs = TRUE,
                              source_pdf = NULL) {
  if (!identical(schema_version, "12.0")) {
    stop("schema_version must be NULL or \"12.0\"", call. = FALSE)
  }
  section_id <- header <- section_type <- NULL # cmdcheck

  xml <- .xml_read_grobid(xml_path, pdf_repairs = pdf_repairs)

  warnings <- list()
  warn <- function(code, message) {
    warnings[[length(warnings) + 1L]] <<- list(code = code, message = message)
  }
  squish <- function(x) trimws(gsub("\\s+", " ", x))
  na_if_empty <- function(x) {
    x <- as.character(x)
    x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
    x
  }

  # source: explicit source_pdf (from convert_grobid(save_path = NULL), U260),
  # or the PDF Grobid read when it sits next to the TEI ----
  if (!is.null(source_pdf) && length(source_pdf) == 1L &&
      !is.na(source_pdf) && file.exists(source_pdf)) {
    pdfs <- source_pdf
  } else {
    stem <- sub("\\.tei\\.xml$", "", xml_path, ignore.case = TRUE)
    pdfs <- c(stem, sub("\\.xml$", ".pdf", xml_path, ignore.case = TRUE))
    pdfs <- pdfs[grepl("\\.pdf$", pdfs, ignore.case = TRUE) & file.exists(pdfs)]
  }
  src_path <- if (length(pdfs)) pdfs[[1]] else xml_path
  if (!length(pdfs)) {
    warn("METACHECK_SOURCE_IS_TEI", paste(
      "The PDF Grobid read was not found next to the TEI file,",
      "so source is the TEI file."))
  }
  source <- list(
    file_name = basename(src_path),
    sha256 = .bibr12_sha256(src_path),
    input_format = if (length(pdfs)) "pdf" else "tei"
  )
  if (is.na(source$sha256)) {
    warn("METACHECK_SOURCE_SHA256_UNAVAILABLE",
         "SHA-256 needs R >= 4.5 or the digest package.")
  }

  # floats, notes and references, in document (TEI) order ----
  floats <- .xml_all(xml, "//figure")
  is_tab <- xml2::xml_attr(floats, "type") %in% "table"
  notes <- .xml_all(xml, "//note[@place='foot']")
  bibs <- .xml_all(xml, "//listBibl //biblStruct")

  # body: sentences as .grobid_to_bibr() makes them, without floats and notes
  body_xml <- xml2::read_xml(as.character(xml))
  .xml_all(body_xml, "//figure | //note[@place='foot']") |>
    xml2::xml_remove()
  body <- .tei_text(body_xml)
  sec <- dplyr::count(body, section_id, header, section_type)
  empty_headers <- (body$formatted == body$header) |> sapply(isTRUE)
  body <- body[!empty_headers, ]

  # the same header text .grobid_to_bibr() makes
  sec_header <- sapply(sec$header, \(h) {
    if (is.na(h)) return(NA_character_)
    x <- paste0("<p>", h, "</p>") |> xml2::read_xml()
    head <- .xml_first(x, "//head")
    if (length(head) == 0) return(xml2::xml_text(x))
    header <- xml2::xml_text(head)
    n <- xml2::xml_attr(head, "n")
    if (!is.na(n)) header <- paste(n, header)
    return(header)
  }, USE.NAMES = FALSE)
  sec_header[grepl("^\\[div-\\d+\\]$", sec_header)] <- NA_character_

  sec_type <- .bibr12_section_type(sec$section_type)

  sections <- list(
    section_id = seq_along(sec$section_id),
    header = na_if_empty(sec_header),
    level = rep(1L, nrow(sec)),
    section_type = sec_type
  )
  body_section <- match(body$section_id, sec$section_id)

  # references: one text row each, in a References section ----
  bib <- .tei_bib(xml)
  n_bib <- nrow(bib)
  ref_section <- length(sections$section_id) + 1L
  if (n_bib > 0) {
    sections$section_id <- c(sections$section_id, ref_section)
    sections$header <- c(sections$header, "References")
    sections$level <- c(sections$level, 1L)
    sections$section_type <- c(sections$section_type, "references")
  }

  # captions and footnotes: one text row each, with no section ----
  desc <- lapply(floats, .xml_first, ".//figDesc")
  caption <- vapply(desc, \(d) {
    if (inherits(d, "xml_missing")) NA_character_ else squish(xml2::xml_text(d))
  }, character(1)) |> na_if_empty()
  # a caption starts with its printed label, which Grobid can leave out of
  # figDesc but keeps in <head> ("Figure 1 :")
  float_head <- vapply(floats, \(f) {
    squish(.xml_find1_text(f, "./head"))
  }, character(1)) |> sub("\\s+([:.])$", "\\1", x = _)
  labelled <- grepl("^(fig(ure)?|tab(le)?)\\.?\\s*[A-Z]{0,2}[0-9]", caption,
                    ignore.case = TRUE) |
    startsWith(tolower(caption), tolower(float_head))
  add_head <- !is.na(caption) & nzchar(float_head) & !labelled
  caption[add_head] <- paste(float_head[add_head], caption[add_head])
  # the notes below a table, which Grobid keeps apart from figDesc ("* p < .05"):
  # they follow the caption in its row, as in papers read from a publisher's XML
  float_notes <- lapply(floats, .xml_all, "./note[not(@place='foot')]")
  below <- vapply(float_notes, \(n) {
    n <- squish(xml2::xml_text(n))
    paste(n[nzchar(n)], collapse = " ")
  }, character(1))
  add_note <- nzchar(below)
  start <- ifelse(is.na(caption), float_head, caption)
  caption[add_note] <- trimws(paste(start[add_note], below[add_note]))
  has_caption <- !is.na(caption)
  note_text <- squish(xml2::xml_text(notes))

  # the text table, and the TEI markup of each row to find <ref>s in
  n_body <- nrow(body)
  n_cap <- sum(has_caption)
  # body rows squished like captions, notes and the abstract: they kept runs
  # of spaces (U27)
  text <- c(squish(body$text), bib$bib_text %||% character(0), caption[has_caption],
            note_text)
  markup <- c(body$formatted, rep(NA_character_, n_bib),
              mapply(\(d, n) paste(c(as.character(d), as.character(n)), collapse = " "),
                     desc[has_caption], float_notes[has_caption]) |> as.character(),
              vapply(notes, as.character, character(1)))
  text_id <- seq_along(text)
  para <- max(c(0L, body$paragraph_id))
  paragraph_id <- c(body$paragraph_id, para + seq_len(n_bib + n_cap + length(notes)))
  text_section <- c(body_section, rep(ref_section, n_bib),
                    rep(NA_integer_, n_cap + length(notes)))
  ref_text_id <- n_body + seq_len(n_bib)
  cap_text_id <- rep(NA_integer_, length(floats))
  cap_text_id[has_caption] <- n_body + n_bib + seq_len(n_cap)
  note_text_id <- n_body + n_bib + n_cap + seq_along(notes)

  # figures, tables and footnotes: 1-based positions in document order ----
  float_label <- vapply(floats, \(f) {
    gsub("\\s", "", .xml_find1_text(f, "./label"))
  }, character(1)) |> na_if_empty()
  float_page <- vapply(floats, \(f) {
    coords <- xml2::xml_attr(f, "coords")
    if (is.na(coords)) {
      coords <- xml2::xml_attr(.xml_first(f, ".//graphic"), "coords")
    }
    page <- suppressWarnings(as.integer(sub(",.*", "", coords)))
    if (!is.na(page) && page >= 1) page else NA_integer_
  }, integer(1))
  if (length(floats)) {
    warn("METACHECK_FLOAT_SECTION_UNKNOWN", paste(
      "Grobid lists figures and tables after the body, so the section each is",
      "printed in is unknown: their section_id is null."))
  }

  figure <- list(
    figure_id = seq_len(sum(!is_tab)),
    label = float_label[!is_tab],
    text_id = cap_text_id[!is_tab],
    caption = caption[!is_tab],
    page_number = float_page[!is_tab]
  )
  table_nodes <- lapply(floats[is_tab], .xml_first, ".//table")
  table <- list(
    table_id = seq_len(sum(is_tab)),
    label = float_label[is_tab],
    text_id = cap_text_id[is_tab],
    contents = lapply(table_nodes, \(t) .tei_table_contents(t) %||% list()),
    caption = caption[is_tab],
    page_number = float_page[is_tab]
  )
  footnote <- list(
    footnote_id = seq_along(notes),
    label = na_if_empty(xml2::xml_attr(notes, "n")),
    text_id = note_text_id,
    type = na_if_empty(xml2::xml_attr(notes, "type"))
  )

  # references ----
  bib_col <- function(col) bib[[col]] %||% rep(NA, n_bib)
  bib_doi <- na_if_empty(bib_col("doi"))
  year <- as.integer(bib_col("year"))
  bib_tbl <- list(
    bib_id = seq_len(n_bib),
    text_id = ref_text_id,
    bib_type = .bibr12_bib_type(bib_col("bib_type")),
    doi = .bibr12_doi(bib_doi),
    title = na_if_empty(bib_col("title")),
    authors = na_if_empty(bib_col("authors")),
    editors = na_if_empty(bib_col("editors")),
    publisher = na_if_empty(bib_col("publisher")),
    year = year,
    year_suffix = na_if_empty(bib_col("year_suffix")),
    published_date = ifelse(!is.na(year) & year >= 1000 & year <= 2999,
                            sprintf("%04d", year), NA_character_),
    container = na_if_empty(bib_col("container")),
    volume = na_if_empty(bib_col("volume")),
    issue = na_if_empty(bib_col("issue")),
    first_page = na_if_empty(bib_col("first_page")),
    last_page = na_if_empty(bib_col("last_page")),
    is_in_press = rep(FALSE, n_bib)
  )

  # cross-references: the xml:id each <ref> targets, by type ----
  ids <- function(nodes, n = seq_along(nodes)) {
    stats::setNames(n, xml2::xml_attr(nodes, "id"))
  }
  targets <- list(
    bib = ids(bibs),
    figure = ids(floats[!is_tab]),
    table = ids(floats[is_tab]),
    foot = ids(notes)
  )
  xref_types <- c(bibr = "bib", figure = "figure", table = "table",
                  foot = "foot", formula = "equation")

  refs <- mapply(\(f, tid) {
    if (is.na(f)) return(NULL)
    r <- paste0("<p>", f, "</p>") |>
      xml2::read_html() |>
      .xml_all("//ref")
    if (length(r) == 0) return(NULL)
    dplyr::tibble(
      type = xml2::xml_attr(r, "type"),
      target = xml2::xml_attr(r, "target"),
      contents = squish(xml2::xml_text(r)),   # as the text is (U27)
      text_id = tid
    )
  }, markup, text_id, SIMPLIFY = FALSE) |>
    dplyr::bind_rows()
  if (!nrow(refs)) {
    refs <- dplyr::tibble(type = character(0), target = character(0),
                          contents = character(0), text_id = integer(0))
  }
  urls <- refs[refs$type %in% "url", ]
  refs <- refs[!refs$type %in% "url", ]

  unmapped <- !refs$type %in% names(xref_types)
  if (any(unmapped)) {
    warn("METACHECK_XREF_TYPE_UNMAPPED", sprintf(
      "%d reference(s) of Grobid type %s have no xref_type and were left out.",
      sum(unmapped), paste(unique(refs$type[unmapped]), collapse = ", ")))
    refs <- refs[!unmapped, ]
  }
  refs$xref_type <- unname(xref_types[refs$type])
  # a <ref> naming several targets is one row per target
  target <- strsplit(refs$target, "\\s+")
  refs <- refs[rep(seq_len(nrow(refs)), lengths(target)), ]
  refs$target <- as.character(unlist(target))
  refs$target_id <- mapply(\(type, target) {
    if (is.na(target) || is.null(targets[[type]])) return(NA_integer_)
    unname(targets[[type]][sub("^#", "", target)])
  }, refs$xref_type, refs$target, USE.NAMES = FALSE) |>
    as.integer()

  # URLs, cleaned up as .grobid_to_bibr() does ----
  href <- gsub("\\s", "", urls$target) |> gsub("\\.$", "", x = _)
  link_text <- urls$contents
  same <- .link_text_is_url(link_text, href)
  # only in the URL's own row, once: replaced in every row, a short link text
  # ("osf") was also replaced inside other links, and a link without a target
  # made every row printing its text NA (U28)
  for (tid in unique(urls$text_id)) {
    i <- which(urls$text_id == tid)
    text[tid] <- .print_link_urls(text[tid], link_text[i], href[i], same[i])
  }
  link_text[same] <- NA_character_

  # where each item is printed in its sentence, when that is unambiguous
  span <- function(tid, x) {
    s <- mapply(\(t, x) {
      if (is.na(t) || is.na(x) || !nzchar(x)) return(c(NA_integer_, NA_integer_))
      at <- gregexpr(x, t, fixed = TRUE)[[1]]
      if (length(at) != 1 || at[[1]] < 1) return(c(NA_integer_, NA_integer_))
      c(at[[1]] - 1L, at[[1]] - 1L + nchar(x))
    }, text[tid], x, USE.NAMES = FALSE)
    matrix(as.integer(s), nrow = 2)
  }
  xref_span <- span(refs$text_id, refs$contents)
  url_span <- span(urls$text_id, href) # the text now prints each href

  # authors and their affiliations ----
  au <- .tei_authors(xml, all_affiliations = TRUE)
  n_au <- nrow(au)
  au_col <- function(col) au[[col]] %||% rep(NA, n_au)
  # every affiliation of an author, not only the first: an author with two
  # affiliations lost the second (Grobid and publisher XML alike)
  affs <- au[["affiliations"]] %||% rep(list(character(0)), n_au)
  aff_text <- unique(unlist(affs))
  aff_text <- aff_text[!is.na(aff_text) & nzchar(aff_text)]
  orcid <- as.character(au_col("orcid"))
  orcid_pattern <- "[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]"
  # the first ORCID: the greedy ".*(" kept an author's last one (U28)
  orcid <- ifelse(grepl(orcid_pattern, orcid),
                  sub(paste0("^.*?(", orcid_pattern, ").*$"),
                      "https://orcid.org/\\1", orcid, perl = TRUE),
                  NA_character_)

  author <- list(
    author_id = seq_len(n_au),
    given = na_if_empty(au_col("given")),
    family = na_if_empty(au_col("family")),
    email = na_if_empty(au_col("email")),
    corresponding = rep(FALSE, n_au),
    orcid = orcid,
    role = rep(list(character(0)), n_au),
    credit_roles = rep(list(character(0)), n_au)
  )
  affiliation <- list(
    affiliation_id = seq_along(aff_text),
    text = aff_text,
    author_ids = lapply(aff_text, \(a) which(vapply(affs, \(x) a %in% x, logical(1))))
  )

  # metadata ----
  keywords <- .xml_find_text(xml, ".//textClass/keywords/term")
  if (identical(keywords, "")) keywords <- character(0)
  abstract <- .xml_all(xml, ".//abstract //p") |>
    xml2::xml_text() |>
    squish() |>
    paste(collapse = " ")
  doi <- .xml_find1_text(xml, "//teiHeader//idno[@type='DOI']") |>
    na_if_empty()
  dois <- c(doi, bib_doi)
  bad_doi <- !is.na(dois) & is.na(.bibr12_doi(dois))
  if (any(bad_doi)) {
    warn("METACHECK_DOI_NOT_VALID", sprintf(
      "%d DOI(s) are not bare DOIs (10.xxxx/...) and were left out: %s",
      sum(bad_doi), paste(utils::head(dois[bad_doi], 3), collapse = "; ")))
  }
  metadata <- list(
    title = na_if_empty(.xml_find1_text(xml, ".//titleStmt/title")),
    abstract = na_if_empty(abstract),
    keywords = list(keywords),
    doi = .bibr12_doi(doi),
    # the date the header gives for the publication, as Grobid normalised it
    # ("2022-01-06", "2015-05" or "2005"): it was not stored, so no check
    # could compare a date with the paper's own (#716)
    published_date = .grobid_published_date(xml)
  )

  # extraction: Grobid produced it, metacheck converted it ----
  app <- .xml_first(xml, "//teiHeader//application[@ident='GROBID']")
  if (inherits(app, "xml_missing")) {
    app <- .xml_first(xml, "//teiHeader//application")
  }
  app_name <- na_if_empty(tolower(xml2::xml_attr(app, "ident")))
  app_version <- na_if_empty(xml2::xml_attr(app, "version"))
  producer <- list(
    name = if (is.na(app_name)) "unknown" else app_name,
    version = if (is.na(app_version)) "unknown" else app_version,
    build_sha = NULL
  )
  # when Grobid extracted the content, else when metacheck converted it
  completed_at <- .bibr12_utc(xml2::xml_attr(app, "when"))
  if (is.na(completed_at)) {
    completed_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }

  # statistics, as .grobid_to_bibr() finds them ----
  paper_id <- tools::file_path_sans_ext(basename(src_path))
  tmp <- paper(paper_id)
  tmp$text <- data.frame(text = text, text_id = text_id,
                         paragraph_id = paragraph_id, section_id = text_section)
  tmp$section <- data.frame(section_id = sections$section_id,
                            header = sections$header,
                            section_type = sections$section_type)
  eq <- extract_eq(tmp)
  comps <- c("=", "<", ">", "~", "\u2248", "\u2260", "\u2264", "\u2265",
             "\u226A", "\u226B")
  comp_map <- c("<=" = "\u2264", "=<" = "\u2264", ">=" = "\u2265",
                "=>" = "\u2265", "<<" = "\u226A", ">>" = "\u226B",
                "~=" = "\u2248", "~~" = "\u2248", "==" = "=")
  eq$comp <- ifelse(eq$comp %in% names(comp_map), comp_map[eq$comp], eq$comp)
  off_vocab <- !eq$comp %in% comps
  if (any(off_vocab)) {
    warn("METACHECK_EQ_COMP_UNMAPPED", sprintf(
      "%d statistic(s) with comparator %s were left out.",
      sum(off_vocab), paste(unique(eq$comp[off_vocab]), collapse = ", ")))
    eq <- eq[!off_vocab, ]
  }

  tables <- list(
    author = author,
    affiliation = affiliation,
    text = list(text = text, text_id = text_id, paragraph_id = paragraph_id,
                section_id = text_section),
    section = sections,
    url = list(url_id = seq_along(href), href = href, link_text = link_text,
               text_id = urls$text_id, start = url_span[1, ],
               end = url_span[2, ]),
    bib = bib_tbl,
    xref = list(xref_id = seq_len(nrow(refs)), target_id = refs$target_id,
                xref_type = refs$xref_type, contents = refs$contents,
                text_id = refs$text_id, start = xref_span[1, ],
                end = xref_span[2, ]),
    figure = figure,
    table = table,
    footnote = footnote,
    eq = list(eq_id = seq_len(nrow(eq)), text_id = eq$text_id,
              grp_id = eq$grp_id, lhs = eq$lhs, df = eq$df, comp = eq$comp,
              rhs = eq$rhs)
  )

  extraction <- list(
    producer = producer,
    converter = list(
      name = "metacheck",
      version = as.character(utils::packageVersion("metacheck")),
      build_sha = NULL
    ),
    completed_at = completed_at,
    ocr = NULL,
    llm = NULL,
    warnings = warnings
  )

  info <- .bibr12_info(metadata, source, schema_version, producer)
  .bibr12_paper(paper_id, info, tables, extraction)
}

#' The publication date in the header of a Grobid TEI file
#'
#' The `when` of the header's `<date type="published">`: of the journal issue
#' (`sourceDesc//monogr/imprint`) or, without one, of the publication
#' statement. Grobid writes it as a year, a year and month, or a full date.
#'
#' Some publishers print the day of the download on the PDF ("Downloaded from
#' http://... by ... user on 16 June 2026"), and Grobid can take it for the
#' publication date. A date that is also in such a line is not used.
#'
#' @param xml the TEI document
#' @returns "YYYY", "YYYY-MM" or "YYYY-MM-DD", or NA when the header has no
#'   such date, it has another form, or it is the day of the download
#' @noRd
.grobid_published_date <- function(xml) {
  for (xpath in c("//teiHeader//sourceDesc//monogr/imprint/date[@type='published']",
                  "//teiHeader//publicationStmt/date[@type='published']")) {
    node <- .xml_first(xml, xpath)
    if (inherits(node, "xml_missing")) next
    when <- trimws(xml2::xml_attr(node, "when"))
    if (!is.na(when) && grepl("^[12][0-9]{3}(-[01][0-9](-[0-3][0-9])?)?$", when) &&
        !when %in% .download_dates(xml2::xml_text(xml))) return(when)
  }
  NA_character_
}

#' The days of download that a publisher printed on a PDF
#'
#' @param text the text of the document
#' @returns the dates in lines such as "Downloaded from http://... on 16 June
#'   2026" or "... on June 16, 2026", as "YYYY-MM-DD"; character(0) without any
#' @noRd
.download_dates <- function(text) {
  months <- paste(month.name, collapse = "|")
  dmy <- paste0("([0-3]?[0-9]) (", months, "),? ([12][0-9]{3})")
  mdy <- paste0("(", months, ") ([0-3]?[0-9]),? ([12][0-9]{3})")
  text <- gsub("\\s+", " ", text)
  lines <- regmatches(text, gregexpr(paste0("Downloaded (from|by|on) .{0,300}?(", dmy, "|", mdy, ")"),
                                     text, perl = TRUE))[[1]]
  date <- sub(paste0("^.*?(", dmy, "|", mdy, ")$"), "\\1", lines, perl = TRUE)
  first_day <- grepl("^[0-9]", date)
  day <- ifelse(first_day, sub(" .*$", "", date), gsub("^[A-Za-z]+ |,? [0-9]{4}$", "", date))
  month <- match(gsub("[^A-Za-z]", "", date), month.name)
  unique(sprintf("%s-%02d-%02d", sub("^.*([0-9]{4})$", "\\1", date), month, as.integer(day)))
}

#' An ISO 8601 date and time as the UTC "YYYY-MM-DDTHH:MM:SSZ" of bibr 12.x
#'
#' @param x a date and time with a UTC offset, e.g. Grobid's
#'   "2025-07-10T14:15+0000"
#' @returns character, NA when `x` has no time or offset
#' @noRd
.bibr12_utc <- function(x) {
  x <- sub("Z$", "+0000", trimws(as.character(x)))
  x <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", x)
  # Vectorised, and the year written with four digits: format() dropped the
  # zero padding of years before 1000 ("26-05-27T08:58:00Z"), which is not a
  # valid 12.0 date-time, and `if (!is.na(time))` failed for a vector (U26).
  # A time outside the years 0000-9999 is NA.
  time <- as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
  miss <- is.na(time)
  time[miss] <- as.POSIXct(x[miss], format = "%Y-%m-%dT%H:%M%z", tz = "UTC")
  lt <- as.POSIXlt(time, tz = "UTC")
  year <- lt$year + 1900
  out <- sprintf("%04d-%02d-%02dT%02d:%02d:%02dZ", as.integer(year), lt$mon + 1L,
                 lt$mday, lt$hour, lt$min, as.integer(floor(lt$sec)))
  out[is.na(time) | year < 0 | year > 9999] <- NA_character_
  out
}

#' Is the text of a link its web address?
#'
#' Spaces, hyphens, the protocol, "www." and "doi:" do not count, nor does
#' punctuation at the end; the first part of the address, as printed before a
#' line break, is the address too.
#'
#' @param link_text the text of each link
#' @param href the web address of each link
#' @returns a logical vector, FALSE where either is missing
#' @noRd
.link_text_is_url <- function(link_text, href) {
  key <- function(x) {
    # without hyphens, as an address can be broken by one at the end of a line
    x <- tolower(gsub("[\\s-]", "", x, perl = TRUE))
    x <- sub("^((https?|ftp)://|mailto:)", "", x)
    x <- sub("^(doi:|(dx\\.)?doi\\.org/(doi:)?|www\\.)", "", x)
    sub("[].,;:)/]+$", "", x)
  }
  shown <- key(link_text)
  url <- key(href)
  same <- shown == url | (grepl("[./]", shown) & startsWith(url, shown))
  same & nzchar(shown) & !is.na(same)
}

#' Print the web addresses of the links of a sentence in it
#'
#' A link text that is its address becomes the full address. Any other link
#' text stays, as Grobid can take whole sentences for a link; its address
#' follows in brackets, unless the sentence prints it already. The text of a
#' link to something that is no web address stays as it is.
#'
#' @param text one sentence
#' @param link_text,href,same per link of the sentence, in order: its text,
#'   its address and whether the text is the address
#' @returns the sentence
#' @noRd
.print_link_urls <- function(text, link_text, href, same) {
  done <- ""
  todo <- text
  after <- list() # an address to add, and the position it follows
  # Grobid can take a statistic for an address ("https://F(2386.74"), or cut
  # one off ("https://osf"): a host without a domain name is no address
  no_host <- grepl("^(https?|ftp)://", href, ignore.case = TRUE) &
    !grepl("^[a-z]+://[^/?#]*[[:alnum:]]\\.[[:alpha:]][[:alnum:]-]*\\.?(:[0-9]+)?([/?#]|$)",
           href, ignore.case = TRUE)
  use <- !is.na(href) & nzchar(href) & !no_host &
    !is.na(link_text) & nzchar(link_text)
  for (i in which(use)) {
    shown <- link_text[[i]]
    at <- regexpr(shown, todo, fixed = TRUE)
    if (is.na(at) || at < 1) next
    done <- paste0(done, substr(todo, 1L, at - 1L))
    todo <- substr(todo, at + nchar(shown), nchar(todo))
    if (same[[i]]) {
      # punctuation after the address is the sentence's
      close <- sub("^.*?([].,;:)]*)$", "\\1", shown, perl = TRUE)
      if (endsWith(href[[i]], close)) close <- ""
      shown <- paste0(href[[i]], close)
    } else {
      # a link can end inside a word or a number
      rest <- regexpr("^([[:alnum:]]|[.,](?=[0-9]))+", todo, perl = TRUE)
      inside <- max(0L, attr(rest, "match.length"))
      stop <- if (inside) 0L else nchar(sub("^.*?([.,;:]*)$", "\\1", shown, perl = TRUE))
      at <- nchar(done) + nchar(shown) + inside - stop
      after <- c(after, list(list(at = at, href = href[[i]])))
    }
    done <- paste0(done, shown)
  }
  text <- paste0(done, todo)
  shift <- 0L
  for (a in after) {
    if (.url_is_printed(a$href, text)) next
    add <- paste0(" (", a$href, ")")
    at <- a$at + shift
    text <- paste0(substr(text, 1L, at), add, substr(text, at + 1L, nchar(text)))
    shift <- shift + nchar(add)
  }
  text
}

#' Is a web address printed in a sentence?
#'
#' @param href one web address
#' @param text one sentence
#' @returns TRUE or FALSE; an address that goes on is another address
#' @noRd
.url_is_printed <- function(href, text) {
  bare <- sub("^https?://", "", href)
  at <- gregexpr(bare, text, fixed = TRUE)[[1]]
  if (at[[1]] < 1) return(FALSE)
  rest <- substring(text, at + nchar(bare))
  any(!grepl("^/?[[:alnum:]_=&?%-]", rest))
}
