# Complement a paper with another XML version of the same article ----
#
# Many articles are available as XML from more than one source: PubMed
# Central, the publisher's own XML, Europe PMC. The versions are not copies of
# each other: the text is usually the same, but what is tagged around it
# differs, and each has things the others lack (#746). `add_xml()` takes a
# paper that was already read and fills its empty values from another version,
# as `add_bib_match()` adds Crossref's values to a paper: the paper's own
# text, sections, figures and tables are never touched, and a value the paper
# already has is never changed.

#' Complement a Paper with Another XML Version
#'
#' Fill the empty values of a paper from another XML file of the same
#' article, for example the publisher's own XML next to PubMed Central's.
#' The paper that was read first keeps its text, sections, figures, tables
#' and every value it has; only what it lacks is filled:
#'
#' * the article's information (`info`): licence, statements (funding,
#'   conflicts of interest, ethics, data availability, AI use, open
#'   practices), dates, identifiers, abstract and keywords
#' * references (`bib`): the two versions' references are matched on DOI,
#'   else on title and year, and a reference's missing DOI, PMID and other
#'   fields are filled; no reference is added or removed
#' * authors: matched on family name and first initial; a missing ORCID,
#'   email and affiliation are filled
#' * funders (`funding`): matched on funder DOI, else on name; a missing
#'   funder DOI and award numbers are filled, and funders the paper lacks
#'   are added
#' * supplementary files (`supplement`): a file's missing DOI, address and
#'   caption are filled; the other version's files are added only when the
#'   paper lists none, since two versions often give the same file another
#'   name
#'
#' Call it again with a third file to fill what is still empty. Every filled
#' value is listed in the paper's `complement` table (`table`, `id`,
#' `column`, `file`); an added row has `NA` as its column. `file` is the
#' path as given in `xml`, so versions with the same file name in a folder
#' per source can be told apart; for papers already read it is the file
#' name the paper holds.
#'
#' When the other file is another article (a different DOI, or a different
#' title when one of the two has no DOI), nothing is filled and a warning is
#' given.
#'
#' @param paper a paper object or paperlist object
#' @param xml the other version: the path of an XML file, several paths, a
#'   folder of XML files, or a paper or paperlist already read. For a single
#'   paper, every file is used, in the order given. For a paperlist, each
#'   file is used for the paper with the same `paper_id` (the file's name
#'   without its extension).
#'
#' @returns the paper or paperlist, with its empty values filled and a
#'   `complement` table
#' @export
#'
#' @examples
#' paper <- read(demofile("xml"))
#' # the same file has nothing to add
#' paper <- add_xml(paper, demofile("xml"))
#' paper$complement
add_xml <- function(paper, xml) {
  single <- .is_paper(paper)
  if (!single && !.is_paper_list(paper)) {
    stop("paper must be a paper or paperlist object.")
  }
  extra <- xml
  files <- NULL
  if (!.is_paper(extra) && !.is_paper_list(extra)) {
    if (!is.character(xml)) stop("xml must be file paths, a folder, or papers already read.")
    files <- xml
    if (length(xml) == 1 && dir.exists(xml)) {
      files <- list.files(xml, pattern = "\\.xml$", full.names = TRUE, ignore.case = TRUE)
    }
    # each file on its own: versions of one article have the same file name,
    # so the same paper_id, which a paper list would rename ("id~2")
    extra <- lapply(files, \(f) {
      p <- read(f)
      if (.is_paper(p)) p else NULL
    })
    files <- files[!vapply(extra, is.null, logical(1))]
    extra <- extra[!vapply(extra, is.null, logical(1))]
  }
  if (.is_paper(extra)) extra <- list(extra)
  extra_ids <- sub("~[0-9]+$", "", vapply(extra, \(e) as.character(e$paper_id)[1], ""))

  # every paper has a `complement` table, also when nothing could be used
  # (another article, a file read() could not read, no paper with its id)
  if (single) {
    for (j in seq_along(extra)) paper <- .complement_paper(paper, extra[[j]], files[j])
    return(.complement_table(paper))
  }
  for (i in seq_along(paper)) paper[[i]] <- .complement_table(paper[[i]])

  ids <- vapply(paper, \(p) as.character(p$paper_id)[1], "")
  used <- extra_ids %in% ids
  if (!all(used)) {
    message(sum(!used), " of ", length(extra), " XML files match no paper_id and were not used.")
  }
  for (j in which(used)) {
    i <- match(extra_ids[[j]], ids)
    paper[[i]] <- .complement_paper(paper[[i]], extra[[j]], files[j])
  }
  paper
}

#' An empty `complement` table
#' @returns a data frame with the columns table, id, column and file
#' @noRd
.complement_log <- function() {
  data.frame(table = character(0), id = integer(0),
             column = character(0), file = character(0))
}

#' The paper with its `complement` table, empty when it has none yet
#' @param paper a paper object
#' @returns the paper
#' @noRd
.complement_table <- function(paper) {
  if (!is.data.frame(paper$complement)) paper$complement <- .complement_log()
  paper
}

#' Is a value empty: NA, "", or (a list column) nothing or only NA
#' @param x a column of a paper's table
#' @returns logical, one per row
#' @noRd
.complement_empty <- function(x) {
  if (is.list(x)) {
    return(vapply(x, \(v) !length(v) || all(is.na(v)) || all(!nzchar(as.character(v))), logical(1)))
  }
  is.na(x) | (is.character(x) & !nzchar(trimws(as.character(x))))
}

#' A text as a key for matching: lower case, accents removed, letters and
#' digits only; NA when nothing is left
#' @param x character vector
#' @returns character vector
#' @noRd
.complement_key <- function(x) {
  x <- as.character(x)
  plain <- suppressWarnings(iconv(x, to = "ASCII//TRANSLIT"))
  x <- ifelse(is.na(plain), x, plain)
  x <- gsub("[^a-z0-9]", "", tolower(x))
  x[!nzchar(x)] <- NA_character_
  x
}

#' Match the rows of two tables on a series of keys
#'
#' A row is matched on the first key that it shares with exactly one row of
#' the other table and that is unique in its own table, so two references
#' with the same title and year are not matched on that key.
#'
#' @param keys_to a list of character vectors, a key per row of the paper's
#'   table, in order of trust
#' @param keys_from the same keys for the other version's table
#' @returns a data frame `to`, `from`: the matched row numbers
#' @noRd
.complement_match <- function(keys_to, keys_from) {
  n_to <- length(keys_to[[1]])
  n_from <- length(keys_from[[1]])
  to <- integer(0)
  from <- integer(0)
  for (k in seq_along(keys_to)) {
    a <- keys_to[[k]]
    b <- keys_from[[k]]
    a[seq_len(n_to) %in% to | a %in% a[duplicated(a)]] <- NA
    b[seq_len(n_from) %in% from | b %in% b[duplicated(b)]] <- NA
    hit <- match(a, b)
    ok <- !is.na(a) & !is.na(hit)
    to <- c(to, which(ok))
    from <- c(from, hit[ok])
  }
  data.frame(to = to, from = from)
}

#' Fill the empty values of matched rows
#'
#' @param to the paper's table
#' @param from the other version's table
#' @param pairs the matched rows (`.complement_match()`)
#' @param cols the columns to fill; those not in both tables, or of another
#'   type in the two, are left
#' @returns a list: `table` (the paper's table, filled) and `filled` (a data
#'   frame `row`, `column` of the values filled)
#' @noRd
.complement_fill <- function(to, from, pairs, cols) {
  filled <- data.frame(row = integer(0), column = character(0))
  if (!nrow(pairs)) return(list(table = to, filled = filled))
  for (col in intersect(cols, intersect(names(to), names(from)))) {
    a <- to[[col]]
    b <- from[[col]]
    if (is.list(a) != is.list(b)) next
    if (!is.list(a) && is.character(a) != is.character(b)) next
    take <- .complement_empty(a[pairs$to]) & !.complement_empty(b[pairs$from])
    if (!any(take)) next
    a[pairs$to[take]] <- b[pairs$from[take]]
    to[[col]] <- a
    filled <- rbind(filled, data.frame(row = pairs$to[take], column = col))
  }
  list(table = to, filled = filled)
}

#' Complement one paper with one other version
#'
#' @param paper a paper object
#' @param extra the other version, a paper object
#' @param file the path the other version was read from, for the
#'   `complement` table; when NULL (papers already read) its file name
#' @returns the paper, filled, with rows added to its `complement` table
#' @noRd
.complement_paper <- function(paper, extra, file = NULL) {
  # the path, not the name alone: versions of one article in a folder per
  # source have the same file name
  if (is.null(file) || is.na(file)) file <- as.character(extra$info$file_name %||% NA)[1]
  if (is.na(file)) file <- as.character(extra$paper_id)[1]
  file <- gsub("\\", "/", file, fixed = TRUE)
  log <- .complement_log()
  note <- function(table, id, column) {
    if (!length(id)) return()
    log <<- rbind(log, data.frame(table = table, id = as.integer(id),
                                  column = as.character(column), file = file))
  }
  has_rows <- function(x) is.data.frame(x) && nrow(x) > 0

  # the same article? ----
  doi_a <- .bibr12_doi(paper$info$doi %||% NA)[1]
  doi_b <- .bibr12_doi(extra$info$doi %||% NA)[1]
  title_a <- .complement_key(paper$info$title %||% NA)[1]
  title_b <- .complement_key(extra$info$title %||% NA)[1]
  other <- if (!is.na(doi_a) && !is.na(doi_b)) {
    doi_a != doi_b
  } else if (!is.na(title_a) && !is.na(title_b)) {
    # a version may add a subtitle: the shorter title opens the longer
    n <- min(nchar(title_a), nchar(title_b))
    substr(title_a, 1, n) != substr(title_b, 1, n)
  } else {
    FALSE
  }
  if (other) {
    warning(sprintf(
      "add_xml: '%s' is not the article of paper '%s' (%s); nothing was filled.",
      file, paper$paper_id,
      if (!is.na(doi_a) && !is.na(doi_b)) paste("DOI", doi_b, "against", doi_a) else "another title"),
      call. = FALSE)
    return(paper)
  }

  # the article's information ----
  if (has_rows(paper$info) && has_rows(extra$info)) {
    cols <- intersect(names(.bibr12_cols$metadata), names(extra$info))
    # a column a paper read from a PDF does not have yet
    for (col in setdiff(cols, names(paper$info))) {
      paper$info[[col]] <- extra$info[[col]][NA_integer_]
    }
    res <- .complement_fill(paper$info, extra$info, data.frame(to = 1L, from = 1L), cols)
    paper$info <- res$table
    note("info", rep(NA_integer_, nrow(res$filled)), res$filled$column)
  }

  # references ----
  if (has_rows(paper$bib) && has_rows(extra$bib)) {
    keys <- function(bib) list(
      .bibr12_doi(bib$doi %||% rep(NA, nrow(bib))),
      ifelse(is.na(.complement_key(bib$title)) | is.na(bib$year), NA_character_,
             paste(.complement_key(bib$title), bib$year))
    )
    pairs <- .complement_match(keys(paper$bib), keys(extra$bib))
    cols <- setdiff(names(paper$bib), c("bib_id", "text_id", "bib_type", "is_in_press",
                                        "year_suffix", "relation"))
    res <- .complement_fill(paper$bib, extra$bib, pairs, cols)
    paper$bib <- res$table
    note("bib", paper$bib$bib_id[res$filled$row], res$filled$column)
  }

  # authors ----
  author_pairs <- data.frame(to = integer(0), from = integer(0))
  if (has_rows(paper$author) && has_rows(extra$author)) {
    author_keys <- function(au) list(
      ifelse(is.na(.complement_key(au$family)), NA_character_,
             paste(.complement_key(au$family), substr(.complement_key(au$given), 1, 1)))
    )
    author_pairs <- .complement_match(author_keys(paper$author), author_keys(extra$author))
    res <- .complement_fill(paper$author, extra$author, author_pairs,
                            c("orcid", "email", "suffix", "credit_roles", "affiliation"))
    paper$author <- res$table
    note("author", paper$author$author_id[res$filled$row], res$filled$column)
    # no corresponding author known: the one the other version names
    cor_a <- paper$author$corresponding
    cor_b <- extra$author$corresponding
    if (!is.null(cor_a) && !is.null(cor_b) && !any(cor_a %in% TRUE)) {
      take <- cor_b[author_pairs$from] %in% TRUE
      if (any(take)) {
        paper$author$corresponding[author_pairs$to[take]] <- TRUE
        note("author", paper$author$author_id[author_pairs$to[take]], "corresponding")
      }
    }
  }

  # affiliations: a table of their own in a paper read from XML ----
  if (is.data.frame(paper$affiliation) && has_rows(extra$affiliation)) {
    if (!nrow(paper$affiliation) && nrow(author_pairs)) {
      # the paper has none: the other version's, for the authors matched
      aff <- extra$affiliation
      id_to <- paper$author$author_id[author_pairs$to]
      id_from <- extra$author$author_id[author_pairs$from]
      aff$author_ids <- lapply(aff$author_ids, \(ids) as.integer(id_to[match(ids, id_from)][!is.na(match(ids, id_from))]))
      aff <- aff[lengths(aff$author_ids) > 0, , drop = FALSE]
      if (nrow(aff)) {
        aff$affiliation_id <- seq_len(nrow(aff))
        paper$affiliation <- aff
        note("affiliation", aff$affiliation_id, NA_character_)
      }
    } else if (nrow(paper$affiliation)) {
      pairs <- .complement_match(list(.complement_key(paper$affiliation$text)),
                                 list(.complement_key(extra$affiliation$text)))
      res <- .complement_fill(paper$affiliation, extra$affiliation, pairs,
                              c("ror", "institution", "department", "city", "country"))
      paper$affiliation <- res$table
      note("affiliation", paper$affiliation$affiliation_id[res$filled$row], res$filled$column)
    }
  }

  # funders and supplementary files: filled, and those lacking added ----
  # A row is lacking when none of its keys is a key of a row the paper has.
  # Supplementary files are added only to a paper that lists none: two
  # versions name the same file differently ("MOL2-18-707-s001.docx" in
  # PubMed Central, "mol213572-sup-0001-Supinfo.docx" at the publisher), so
  # adding to a list the paper has would list files twice.
  add_rows <- function(table, id_col, keys, cols, only_if_none = FALSE) {
    from <- extra[[table]]
    if (!has_rows(from)) return()
    to <- paper[[table]]
    if (!is.data.frame(to)) to <- from[0, , drop = FALSE]
    pairs <- .complement_match(keys(to), keys(from))
    res <- .complement_fill(to, from, pairs, cols)
    to <- res$table
    note(table, to[[id_col]][res$filled$row], res$filled$column)
    k_to <- keys(to)
    k_from <- keys(from)
    present <- Reduce(`|`, Map(\(a, b) !is.na(b) & b %in% a, k_to, k_from))
    # a row the other version itself lists twice is added once
    twice <- Reduce(`|`, lapply(k_from, \(b) !is.na(b) & duplicated(b)))
    lacking <- !present & !twice & !seq_len(nrow(from)) %in% pairs$from
    if (only_if_none && nrow(to)) lacking[] <- FALSE
    new <- from[lacking, , drop = FALSE]
    if (nrow(new)) {
      new[[id_col]] <- max(c(0L, to[[id_col]]), na.rm = TRUE) + seq_len(nrow(new))
      # the row of the other version's text is not a row of this paper's
      if ("text_id" %in% names(new)) new$text_id <- NA_integer_
      to <- dplyr::bind_rows(to, new)
      note(table, new[[id_col]], NA_character_)
    }
    paper[[table]] <<- to
  }
  add_rows("funding", "funding_id",
           \(f) list(.bibr12_doi(f$funder_doi %||% rep(NA, nrow(f))), .complement_key(f$funder)),
           c("funder_doi", "award_ids", "recipients"))
  add_rows("supplement", "supplement_id",
           \(s) list(.bibr12_doi(s$doi %||% rep(NA, nrow(s))), .complement_key(s$file_name),
                     .complement_key(s$url), .complement_key(s$label)),
           c("doi", "url", "file_name", "media_type", "caption", "label"),
           only_if_none = TRUE)

  old <- paper$complement
  paper$complement <- if (is.data.frame(old)) rbind(old, log) else log
  paper
}
