
# Safe scalar extraction from parsed JSON lists (guards against partial matching
# with `$`, empty lists `list()`, `[null]`, and multi-valued fields).
.json_chr <- function(x, default = NA_character_) {
  if (is.null(x) || !length(x)) return(default)
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  if (!length(x) || is.na(x[[1]])) return(default)
  as.character(x[[1]])
}

.json_int <- function(x, default = NA_integer_) {
  if (is.null(x) || !length(x)) return(default)
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  if (!length(x) || is.na(x[[1]])) return(default)
  v <- suppressWarnings(as.integer(x[[1]]))
  if (is.na(v)) default else v
}

# crossref_doi() asks for 5 or more DOIs together, at most 40 in one request
# and in an address of at most 1800 bytes. Below 5 one request each is as fast:
# a request for several takes 0.3 to 3 seconds, one for a single DOI 0.2.
.CROSSREF_BATCH_MIN <- 5
.CROSSREF_BATCH_MAX <- 40
.CROSSREF_URL_MAX <- 1800

# The fields the list route (/works?select=) can be limited to
.CROSSREF_SELECTABLE <- c(
  "DOI", "ISBN", "ISSN", "URL", "abstract", "accepted", "alternative-id",
  "approved", "archive", "article-number", "assertion", "author", "chair",
  "clinical-trial-number", "container-title", "content-created",
  "content-domain", "created", "degree", "deposited", "editor", "event",
  "funder", "group-title", "indexed", "is-referenced-by-count", "issn-type",
  "issue", "issued", "license", "link", "member", "original-title", "page",
  "posted", "prefix", "published", "published-online", "published-print",
  "publisher", "publisher-location", "reference", "references-count",
  "relation", "resource", "score", "short-container-title", "short-title",
  "standards-body", "subject", "subtitle", "title", "translator", "type",
  "update-policy", "update-to", "updated-by", "volume"
)

# The fields to limit a list request to for crossref_doi()'s `select`, or NULL
# for whole records. The year is read from `journal-issue` first, which
# Crossref refuses in select= (HTTP 400), so whole records are asked for when
# the year is wanted, and for any column that is not a selectable field.
.crossref_api_select <- function(select) {
  select <- setdiff(select, "error")
  if (!length(select) || !all(select %in% .CROSSREF_SELECTABLE)) return(NULL)
  union("DOI", select)
}

# The number of the chunk each of `x` belongs to, with at most `max_items` in
# a chunk and at most `max_bytes` bytes for a chunk joined by a 1-byte separator
.chunk_by_length <- function(x, max_items, max_bytes) {
  chunk <- integer(length(x))
  k <- 1
  n <- 0
  bytes <- 0
  for (i in seq_along(x)) {
    add <- nchar(x[i], type = "bytes") + (n > 0)
    if (n > 0 && (n >= max_items || bytes + add > max_bytes)) {
      k <- k + 1
      n <- 0
      bytes <- 0
      add <- add - 1
    }
    chunk[i] <- k
    n <- n + 1
    bytes <- bytes + add
  }
  chunk
}

#' Doi.org Info from DataCite
#'
#' @param doi the DOI(s) to get info for
#'
#' @return bib_match data frame
#' @export
#' @examples
#' doi <- "10.5281/zenodo.2669586"
#' \donttest{
#' if (online("api.datacite.org")) {
#'   doi_info <- datacite_doi(doi)
#' }
#' }
datacite_doi <- function(doi) {
  if (length(doi) == 0) {
    return(data.frame(
      service = character(0),
      title = character(0),
      authors = I(list()),
      doi = character(0)
    ))
  }

  # a DOI that is given more than once is requested once
  if (is.character(doi) && anyDuplicated(doi)) {
    u <- unique(doi)
    res <- datacite_doi(u)
    return(res[match(doi, u), , drop = FALSE])
  }

  # build requests for non-NA DOIs, perform in parallel
  cleaned <- doi_clean(doi)
  is_valid <- !is.na(doi)

  valid_idx <- which(is_valid)
  # encode reserved characters per path segment while keeping "/" literal so
  # DataCite paths and recorded httptest2 fixtures resolve cleanly
  enc_doi_path <- vapply(cleaned[valid_idx], \(s) {
    if (is.na(s) || !nzchar(s)) return("")
    parts <- strsplit(s, "/", fixed = TRUE)[[1]]
    paste(vapply(parts, \(p) utils::URLencode(p, reserved = TRUE), character(1)),
          collapse = "/")
  }, character(1), USE.NAMES = FALSE)
  urls <- paste0("https://api.datacite.org/dois/", enc_doi_path)

  resps <- .batch_query(urls, msg = "Querying DataCite")

  bibdata <- vector("list", length(doi))
  for (i in seq_along(doi)) {
    if (!is_valid[i]) {
      bibdata[[i]] <- list(doi = doi[i])
    }
  }
  # A failed lookup is an empty row of its own: return() inside tryCatch()
  # returned from datacite_doi(), so one error emptied the whole result, and
  # bibdata[[i]] <- NULL deleted the element, shifting later rows (U12)
  for (j in seq_along(valid_idx)) {
    i <- valid_idx[j]
    resp <- resps[[j]]
    failed <- is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400
    bd <- if (failed) NULL else tryCatch({
      if (httr2::resp_content_type(resp) == "application/json") httr2::resp_body_json(resp) else NULL
    }, error = \(e) NULL)
    bibdata[i] <- list(bd %||% list(doi = doi[i]))
  }

  bib_table <- lapply(bibdata, \(bd) {
    data_obj <- if (is.list(bd)) bd[["data"]] else NULL
    att <- if (is.list(data_obj)) data_obj[["attributes"]] else NULL
    if (!is.list(att)) att <- list()

    # authors (preserve position and name-only organisation creators)
    creators <- att[["creators"]]
    authors <- if (is.list(creators) && length(creators)) {
      lapply(creators, \(a) {
        if (!is.list(a) || !length(a)) {
          data.frame(given = NA_character_, family = NA_character_)
        } else {
          fam <- .json_chr(a[["familyName"]])
          giv <- .json_chr(a[["givenName"]])
          if (is.na(fam)) fam <- .json_chr(a[["name"]])
          data.frame(given = giv, family = fam)
        }
      }) |> dplyr::bind_rows()
    } else {
      data.frame(given = character(0), family = character(0))
    }

    titles <- att[["titles"]]
    title_val <- if (is.list(titles) && length(titles) && is.list(titles[[1]])) {
      .json_chr(titles[[1]][["title"]])
    } else .json_chr(titles)

    cont <- att[["container"]]
    cont_val <- if (is.list(cont)) .json_chr(cont[["title"]]) else .json_chr(cont)

    dates <- att[["dates"]]
    date_val <- if (is.list(dates) && length(dates) && is.list(dates[[1]])) {
      .json_chr(dates[[1]][["date"]])
    } else .json_chr(dates)

    types <- if (is.list(att[["types"]])) att[["types"]] else list()
    pub_year <- .json_int(att[["publicationYear"]], NA_integer_)

    info <- list(
      service    = "datacite",
      service_id = if (is.list(data_obj)) .json_chr(data_obj[["id"]]) else NA_character_,
      score      = NA_real_,
      doi        = .json_chr(att[["doi"]]),
      bib_type   = .json_chr(types[["bibtex"]]),
      title      = title_val,
      authors    = NA,
      container  = cont_val,
      publisher  = .json_chr(att[["publisher"]]),
      year       = if (is.na(pub_year)) NA_real_ else as.numeric(pub_year),
      date       = date_val,
      url        = .json_chr(att[["url"]]),
      version    = .json_chr(att[["version"]])
    )

    info <- lapply(info, \(i) {
      if (length(i) == 1 & is.atomic(i)) return(i[[1]])
      unlist(i) |> paste(sep = ", ", collapse = "; ")
    })

    info$authors <- list(authors)
    info
  }) |> dplyr::bind_rows()

  bib_table
}

#' Registration agency of DOIs from doi.org
#'
#' Asks doi.org which registration agency (Crossref, DataCite, mEDRA, ...)
#' registered each DOI, which also tells whether the DOI exists at all.
#'
#' @param doi the DOI(s) to check
#'
#' @returns a data frame with the DOI as given, the registration agency
#'   (`ra`, NA when there is none) and `exists`: TRUE for a registered DOI,
#'   FALSE for a DOI that doi.org reports as not existing or invalid, NA when
#'   the DOI was missing or the lookup failed
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' doi_ra(c("10.1037/0033-2909.126.1.78", "10.1037/0033-2909.1261.7"))
#' }
doi_ra <- function(doi) {
  out <- data.frame(doi = doi, ra = rep(NA_character_, length(doi)),
                    exists = rep(NA, length(doi)))
  cleaned <- doi_clean(doi)
  todo <- unique(cleaned[!is.na(cleaned) & nzchar(cleaned)])
  if (!length(todo) || !online("doi.org")) return(out)
  # doi.org answers several comma-separated DOIs at once
  res <- lapply(split(todo, ceiling(seq_along(todo) / 20)), \(dois) {
    url <- paste0("https://doi.org/ra/",
                  paste(utils::URLencode(dois, reserved = TRUE), collapse = ","))
    tryCatch({
      j <- .mc_request(url) |> httr2::req_timeout(30) |>
        httr2::req_retry(max_tries = 2) |>
        httr2::req_perform() |> httr2::resp_body_json()
      if (!is.list(j) || !length(j)) {
        return(data.frame(doi = dois, ra = NA_character_, status = NA_character_))
      }
      # match returned entries by DOI (case-insensitive) instead of position,
      # so a short or reordered answer cannot misattribute or recycle results
      ret_doi <- vapply(j, \(x) if (is.list(x)) .json_chr(x[["DOI"]]) else NA_character_, character(1))
      ret_ra <- vapply(j, \(x) if (is.list(x)) .json_chr(x[["RA"]]) else NA_character_, character(1))
      ret_status <- vapply(j, \(x) if (is.list(x)) .json_chr(x[["status"]]) else NA_character_, character(1))
      idx <- match(tolower(dois), tolower(ret_doi))
      data.frame(
        doi = dois,
        ra = ret_ra[idx],
        status = ret_status[idx])
    }, error = \(e) data.frame(doi = dois, ra = NA_character_, status = NA_character_))
  }) |> dplyr::bind_rows()
  m <- match(tolower(cleaned), tolower(res$doi))
  out$ra <- res$ra[m]
  out$exists <- ifelse(!is.na(res$ra[m]), TRUE,
    ifelse(res$status[m] %in% c("DOI does not exist", "Invalid DOI"), FALSE, NA))
  out
}

#' Record of DOIs from doi.org
#'
#' Asks doi.org for the citation record (CSL JSON) of each DOI. doi.org passes
#' the request to the agency that registered the DOI, so this also returns
#' records of DataCite, mEDRA, JaLC and other agencies whose records are not
#' looked up in Crossref.
#'
#' @param doi the DOI(s) to look up
#'
#' @returns a data frame with one row per DOI, in the order given, with the
#'   `doi`, `title`, `authors` (a list of data frames with `given` and
#'   `family`), `year`, `container` and `bib_type` of each record; all NA, with
#'   no authors, when no record was returned
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' doi_csl("10.5281/zenodo.1165402")
#' }
doi_csl <- function(doi) {
  na_chr <- rep(NA_character_, length(doi))
  out <- data.frame(doi = na_chr, title = na_chr, year = rep(NA_integer_, length(doi)),
                    container = na_chr, bib_type = na_chr)
  out$authors <- replicate(length(doi), data.frame(given = character(0),
                                                   family = character(0)),
                           simplify = FALSE)
  cleaned <- doi_clean(doi)
  todo <- which(!is.na(cleaned) & nzchar(cleaned))
  if (!length(todo) || !online("doi.org")) return(out)
  urls <- paste0("https://doi.org/", utils::URLencode(cleaned[todo], reserved = TRUE))
  resps <- .batch_query(urls, msg = NULL,
                        accept = "application/vnd.citationstyles.csl+json",
                        max_tries = 2, timeout_s = 30)
  first <- \(x) if (length(x)) as.character(unlist(x)[[1]]) else NA_character_
  # CSL types, as bib_match names them (see .bibtype_convert()); "article" is a
  # preprint or another text that is in no journal
  csl_type <- c("article-journal" = "article", "article" = "misc", "book" = "book",
                "dataset" = "dataset", "software" = "software",
                "chapter" = "incollection", "paper-conference" = "inproceedings",
                "report" = "techreport", "thesis" = "phdthesis",
                "entry-encyclopedia" = "incollection", "entry-dictionary" = "incollection")
  for (j in seq_along(todo)) {
    resp <- resps[[j]]
    failed <- is.null(resp) || inherits(resp, "error") ||
      httr2::resp_status(resp) >= 400
    rec <- if (!failed) tryCatch(httr2::resp_body_json(resp, check_type = FALSE),
                                 error = \(e) NULL)
    title_val <- if (is.list(rec)) .json_chr(rec[["title"]]) else NA_character_
    if (is.na(title_val) || !nzchar(title_val)) next
    i <- todo[j]
    out$doi[i] <- .json_chr(rec[["DOI"]])
    out$title[i] <- title_val
    issued <- rec[["issued"]]
    dp <- if (is.list(issued)) issued[["date-parts"]] else NULL
    out$year[i] <- if (is.list(dp) && length(dp) && length(dp[[1]])) {
      .json_int(dp[[1]][[1]], NA_integer_)
    } else NA_integer_
    out$container[i] <- .json_chr(rec[["container-title"]])
    type <- .json_chr(rec[["type"]])
    # Crossref's records keep Crossref's type names ("journal-article")
    type <- if (!is.na(type) && type %in% names(csl_type)) csl_type[[type]] else .bibtype_convert(type)
    out$bib_type[i] <- if (!is.na(type) && type %in% c(csl_type, "inbook", "proceedings")) type else "misc"
    raw_authors <- rec[["author"]]
    if (is.list(raw_authors) && length(raw_authors)) {
      out$authors[[i]] <- data.frame(
        given = vapply(raw_authors, \(a) if (is.list(a)) .json_chr(a[["given"]]) else NA_character_, character(1)),
        family = vapply(raw_authors, \(a) {
          if (!is.list(a)) return(NA_character_)
          fam <- .json_chr(a[["family"]])
          if (is.na(fam)) fam <- .json_chr(a[["literal"]])
          if (is.na(fam)) fam <- .json_chr(a[["name"]])
          fam
        }, character(1)))
    }
  }
  out
}

#' Search DataCite by title
#'
#' Searches DataCite's records (which include arXiv, Zenodo, OSF and many data
#' repositories) for works whose titles share words with each title, most
#' relevant first.
#'
#' @param title the title(s) to search for
#' @param n how many records to return per title
#'
#' @returns a data frame with the index of the title searched for (`query`),
#'   and the `doi`, `title`, `year`, `authors` ("Family, Given" names
#'   separated by "; ") and `type` (DataCite's resourceTypeGeneral) of each record found. A title whose search failed has a row with
#'   `doi` NA and `error` TRUE; a title with no records has no rows.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' datacite_query("Deep residual learning for image recognition")
#' }
datacite_query <- function(title, n = 5) {
  empty <- data.frame(query = integer(0), doi = character(0),
                      title = character(0), year = integer(0),
                      authors = character(0), type = character(0),
                      error = logical(0))
  words <- lapply(title, \(x) {
    if (is.na(x)) return(character(0))
    # lower case, so that "AND", "OR", "NOT" and "TO" in a title are words,
    # not search operators (DataCite answered 400 to them)
    w <- strsplit(gsub("[^[:alnum:] ]", " ", tolower(x)), "\\s+")[[1]]
    w[nchar(w) >= 2]
  })
  todo <- which(lengths(words) > 0)
  if (!length(todo)) return(empty)
  if (!online("api.datacite.org")) {
    return(data.frame(query = todo, doi = NA_character_, title = NA_character_,
                      year = NA_integer_, authors = NA_character_,
                      type = NA_character_, error = TRUE))
  }
  # words joined with OR and sorted by relevance, so a title misread from the
  # PDF ("ulti- matum") still finds the work; the caller compares the titles
  urls <- vapply(todo, \(i) paste0(
    "https://api.datacite.org/dois?sort=relevance&page[size]=", n,
    "&fields[dois]=titles,publicationYear,creators,types&query=",
    utils::URLencode(sprintf("titles.title:(%s)",
                             paste(words[[i]], collapse = " OR ")), reserved = TRUE)),
    character(1))
  resps <- .batch_query(urls, msg = NULL)
  lapply(seq_along(todo), \(j) {
    resp <- resps[[j]]
    failed <- is.null(resp) || inherits(resp, "error") ||
      httr2::resp_status(resp) >= 400
    data <- if (!failed) tryCatch(httr2::resp_body_json(resp)[["data"]],
                                  error = \(e) NULL)
    if (failed || !is.list(data)) {
      return(data.frame(query = todo[j], doi = NA_character_,
                        title = NA_character_, year = NA_integer_,
                        authors = NA_character_, type = NA_character_,
                        error = TRUE))
    }
    if (!length(data)) return(empty)
    # keep valid hits when one hit in the array is malformed
    data <- Filter(is.list, data)
    if (!length(data)) return(empty)
    data.frame(
      query = todo[j],
      doi = vapply(data, \(d) .json_chr(d[["id"]]), character(1)),
      # a record may have no title
      title = vapply(data, \(d) {
        att <- d[["attributes"]]
        t <- if (is.list(att)) att[["titles"]] else NULL
        if (is.list(t) && length(t) && is.list(t[[1]])) .json_chr(t[[1]][["title"]]) else NA_character_
      }, character(1)),
      year = vapply(data, \(d) {
        att <- d[["attributes"]]
        if (is.list(att)) .json_int(att[["publicationYear"]]) else NA_integer_
      }, integer(1)),
      # "Family, Given; ...", using exact `[[` extraction so a creator with
      # only `affiliation` and `nameIdentifiers` never partially matches `name`,
      # and preserving creator position when a creator's name is unknown
      authors = vapply(data, \(d) {
        att <- d[["attributes"]]
        creators <- if (is.list(att)) att[["creators"]] else NULL
        if (!is.list(creators) || !length(creators)) return("")
        paste(vapply(creators, \(a) {
          if (!is.list(a)) return("")
          fam <- .json_chr(a[["familyName"]], "")
          if (!nzchar(fam)) return(.json_chr(a[["name"]], ""))
          giv <- .json_chr(a[["givenName"]], "")
          if (nzchar(giv)) paste(fam, giv, sep = ", ") else fam
        }, character(1)), collapse = "; ")
      }, character(1)),
      type = vapply(data, \(d) {
        att <- d[["attributes"]]
        types <- if (is.list(att)) att[["types"]] else NULL
        if (is.list(types)) .json_chr(types[["resourceTypeGeneral"]]) else NA_character_
      }, character(1)),
      error = FALSE)
  }) |> dplyr::bind_rows(empty)
}

#' Convert crossref/doi types to bibtex types
#'
#' @param type a vector of crossref types
#'
#' @returns a vector of bibtext types
#' @keywords internal
#'
.bibtype_convert <- function(type) {
  if (is.null(type)) return(NULL)

  # required <- list(
  #   "article" = c("author", "title", "journal", "year"),
  #   "book" = c("title", "publisher", "year"),  # plus author OR editor
  #   "booklet" = c("title"),
  #   "conference" = c("author", "title", "booktitle", "year"),
  #   "inbook" = c("title", "publisher", "year"),  # plus author OR editor; and chapter OR pages
  #   "incollection" = c("author", "title", "booktitle", "publisher", "year"),
  #   "inproceedings" = c("author", "title", "booktitle", "year"),
  #   "manual" = c("title"),
  #   "mastersthesis" = c("author", "title", "school", "year"),
  #   "misc" = character(0),
  #   "phdthesis" = c("author", "title", "school", "year"),
  #   "proceedings" = c("title", "year"),
  #   "techreport" = c("author", "title", "institution", "year"),
  #   "unpublished" = c("author", "title", "note")
  # )

  dplyr::recode_values(type,
    "journal-article"        ~ "article",
    "book"                   ~ "book",
    "book-chapter"           ~ "incollection",
    "book-part"              ~ "inbook",
    "book-section"           ~ "inbook",
    "book-series"            ~ "book",
    "edited-book"            ~ "book",
    "reference-book"         ~ "book",
    "monograph"              ~ "book",
    "report"                 ~ "techreport",
    "proceedings-article"    ~ "inproceedings",
    "proceedings"            ~ "proceedings",
    "conference-paper"       ~ "inproceedings",
    "conference-proceeding"  ~ "proceedings",
    "posted-content"         ~ "misc",
    "dissertation"           ~ "phdthesis",
    "thesis"                 ~ "phdthesis",
    "dataset"                ~ "misc",
    "standard"               ~ "misc",
    "reference-entry"        ~ "incollection",
    "reference-work"         ~ "book",
    "report-series"          ~ "techreport",
    "other"                  ~ "misc",
    default = type)
}


# CrossRef Functions ----

#' CrossRef Info from DOI
#'
#' Valid selects for crossref API are:
#'
#' abstract, URL, resource, member, posted, score, created, degree, update-policy, short-title, license, ISSN, container-title, issued, update-to, issue, prefix, approved, indexed, article-number, clinical-trial-number, accepted, author, group-title, DOI, is-referenced-by-count, updated-by, event, chair, standards-body, original-title, funder, translator, published, archive, published-print, alternative-id, subject, subtitle, published-online, publisher-location, content-domain, reference, title, link, type, publisher, volume, references-count, ISBN, issn-type, assertion, deposited, page, content-created, short-container-title, relation, editor
#'
#' @param doi the DOI of the paper to get info for
#' @param select what fields to select from the crossref API
#'
#' @return data frame with DOIs and info
#' @export
#' @examples
#' doi <- "10.7717/peerj.4375"
#' \donttest{
#' if (online("api.crossref.org")) {
#'   cr_info <- crossref_doi(doi)
#' }
#' }
crossref_doi <- function(doi, select = c(
                           "DOI",
                           "type",
                           "title",
                           "author",
                           "container-title",
                           "volume",
                           "issue",
                           "page",
                           "URL",
                           "abstract",
                           "year",
                           "error"
                         )) {
  if (length(doi) == 0) {
    return(data.frame())
  } else if (all(is.na(doi))) {
    return(data.frame(DOI = doi))
  }

  if (.is_paper(doi) || .is_paper_list(doi)) {
    papers <- doi
    doi <- paper_table(papers, "info", "doi")$doi
  }

  # a DOI that is given more than once (the same reference in several papers)
  # is requested once
  if (is.character(doi) && anyDuplicated(doi)) {
    u <- unique(doi)
    res <- crossref_doi(u, select)
    res <- res[match(doi, u), , drop = FALSE]
    rownames(res) <- NULL
    return(res)
  }

  if (!online("api.crossref.org")) {
    message("Crossref is offline")
    return(data.frame(DOI = doi, error = "offline"))
  }

  ## vectorise with parallel requests ----
  cleaned <- doi_clean(doi)
  valid <- doi_valid_format(cleaned)

  # build requests only for valid DOIs
  valid_idx <- which(valid)
  invalid_idx <- which(!valid)

  if (length(valid_idx) > 0) {
    todo <- cleaned[valid_idx]
    keys <- tolower(todo)
    # the record (a list) or the error (a text) of each DOI, by DOI in small letters
    found <- list()

    # 5 or more DOIs are asked for together, up to 40 in one request
    # (/works?filter=doi:a,doi:b), which takes one request where the
    # single-record route takes 40. No DOI has a comma, which would split the
    # filter: doi_valid_format() does not allow one. Not when the score is
    # wanted: Crossref gives 0 for a record of a request for several and 1 for
    # a single record, so the value would depend on the number of DOIs.
    no_connection <- FALSE
    if (length(todo) >= .CROSSREF_BATCH_MIN && !"score" %in% select) {
      api_select <- .crossref_api_select(select)
      select_q <- if (is.null(api_select)) "" else
        paste0("&select=", paste(api_select, collapse = ","))
      enc <- paste0("doi:", utils::URLencode(todo, reserved = TRUE))
      prefix <- sprintf("https://api.crossref.org/works?filter=&rows=%d&mailto=%s%s",
                        .CROSSREF_BATCH_MAX, email(), select_q)
      chunk <- .chunk_by_length(enc, .CROSSREF_BATCH_MAX,
                                .CROSSREF_URL_MAX - nchar(prefix, type = "bytes"))
      batch_urls <- vapply(split(enc, chunk), \(ch) {
        sprintf("https://api.crossref.org/works?filter=%s&rows=%d&mailto=%s%s",
                paste(ch, collapse = ","), length(ch), email(), select_q)
      }, character(1), USE.NAMES = FALSE)

      # api.crossref.org list route (/works?filter=): the polite pool allows
      # 3 req/s (same announcement as below), a third of the single-record route
      batch_resps <- .batch_query(batch_urls, msg = "Querying CrossRef by DOI",
                                  throttle_capacity = 3, throttle_fill_time_s = 1)
      no_connection <- all(vapply(batch_resps, is.null, logical(1)))
      for (resp in batch_resps) {
        items <- tryCatch({
          if (is.null(resp) || httr2::resp_status(resp) >= 400) NULL else {
            body <- httr2::resp_body_json(resp)
            if (identical(body$status, "ok")) body$message$items else NULL
          }
        }, error = \(e) NULL)
        for (it in items) {
          if (is.character(it$DOI) && length(it$DOI) == 1) found[[tolower(it$DOI)]] <- it
        }
      }
    }

    # each DOI no batch returned is asked for on its own: a DOI Crossref does
    # not have, one whose batch failed, and all of them when there are fewer
    # than 5. When no batch got an answer at all, the connection is down and
    # they are not asked for again.
    single <- which(!keys %in% names(found))
    if (no_connection) {
      found[keys[single]] <- "connection error"
      single <- integer(0)
    }
    if (length(single) > 0) {
      urls <- sprintf(
        "https://api.crossref.org/works/%s?mailto=%s",
        utils::URLencode(todo[single], reserved = TRUE),
        email()
      )

      # api.crossref.org single-record works/{doi} lookup: polite pool allows
      # 10 req/s (https://www.crossref.org/blog/announcing-changes-to-rest-api-rate-limits/,
      # effective 2025-12-01; verified with mailto identified above). Uses the
      # production host, not the experimental api.labs.crossref.org mirror,
      # which has no service guarantee and returns the same fields.
      resps <- .batch_query(urls, msg = "Querying CrossRef by DOI",
                            throttle_capacity = 10, throttle_fill_time_s = 1)

      for (j in seq_along(single)) {
        found[[keys[single[j]]]] <- tryCatch({
          resp <- resps[[j]]
          if (is.null(resp) || inherits(resp, "error")) {
            "connection error"
          } else if (httr2::resp_status(resp) >= 400) {
            paste("HTTP", httr2::resp_status(resp))
          } else {
            item <- httr2::resp_body_json(resp)
            if (item$status != "ok") {
              item$body$`message-type` %||% "unknown"
            } else {
              item$message
            }
          }
        }, error = \(e) e$message)
      }
    }

    valid_results <- lapply(seq_along(valid_idx), \(j) {
      item <- found[[keys[j]]]
      if (is.character(item)) {
        return(data.frame(DOI = doi[valid_idx[j]], error = item))
      }
      tryCatch(.crossref_parse_item(item, select), error = \(e) {
        data.frame(DOI = doi[valid_idx[j]], error = e$message)
      })
    })
  } else {
    valid_results <- list()
  }

  invalid_results <- lapply(invalid_idx, \(i) {
    data.frame(DOI = doi[i], error = "malformed")
  })

  # combine in original order
  all_results <- vector("list", length(doi))
  for (j in seq_along(valid_idx)) all_results[[valid_idx[j]]] <- valid_results[[j]]
  for (j in seq_along(invalid_idx)) all_results[[invalid_idx[j]]] <- invalid_results[[j]]
  # handle all-NA DOIs
  na_idx <- which(is.na(doi))
  for (i in na_idx) all_results[[i]] <- data.frame(DOI = NA_character_)

  table <- do.call(dplyr::bind_rows, all_results)
  return(table)
}


#' Parse a CrossRef item into a data frame row
#' @param item a list from CrossRef API response
#' @param select fields to select
#' @returns a data frame
#' @keywords internal
.crossref_parse_item <- function(item, select = c("DOI", "type", "title", "author",
                                                    "container-title", "volume",
                                                    "issue", "page", "URL",
                                                    "abstract", "year", "error")) {
  if (!is.list(item)) return(data.frame(DOI = NA_character_))

  if (length(item[["title"]])) {
    item[["title"]] <- item[["title"]][[1]]
  } else {
    item[["title"]] <- NULL
  }

  if (length(item[["container-title"]])) {
    item[["container-title"]] <- item[["container-title"]][[1]]
  } else {
    item[["container-title"]] <- NULL
  }

  ji <- item[["journal-issue"]]
  pp <- if (is.list(ji)) ji[["published-print"]] else NULL
  pp_dp <- if (is.list(pp)) pp[["date-parts"]] else NULL
  pub <- item[["published"]]
  pub_dp <- if (is.list(pub)) pub[["date-parts"]] else NULL
  if (is.list(pp_dp) && length(pp_dp) && length(pp_dp[[1]]) && !is.null(pp_dp[[1]][[1]])) {
    item[["year"]] <- pp_dp[[1]][[1]]
  } else if (is.list(pub_dp) && length(pub_dp) && length(pub_dp[[1]]) && !is.null(pub_dp[[1]][[1]])) {
    item[["year"]] <- pub_dp[[1]][[1]]
  }
  item[["published"]] <- NULL

  raw_authors <- item[["author"]]
  authors <- if (is.list(raw_authors) && length(raw_authors)) {
    lapply(raw_authors, \(a) {
      cols <- c("given", "family", "ORCID")
      if (!is.list(a)) {
        return(data.frame(given = NA_character_, family = NA_character_, ORCID = NA_character_))
      }
      suba <- lapply(cols, \(k) .json_chr(a[[k]]))
      names(suba) <- cols
      as.data.frame(suba, stringsAsFactors = FALSE)
    }) |> do.call(dplyr::bind_rows, args = _)
  } else {
    data.frame()
  }
  item[["author"]] <- NULL

  to_select <- intersect(select, names(item))

  # A JSON null leaves a field of length zero, which stopped data.frame()
  # ("differing number of rows: 1, 0"), and a list-valued field gave deparsed
  # column names; empty fields are left out and lists become one text (U13)
  vals <- item[to_select]
  vals <- vals[lengths(vals) > 0]
  vals <- lapply(vals, \(v) if (is.list(v) || length(v) > 1)
    paste(unlist(v), collapse = "; ") else v)
  ret <- if (length(vals)) data.frame(vals, check.names = FALSE) else
    data.frame(DOI = NA_character_)
  if ("author" %in% select && nrow(authors)) ret$author <- list(authors)

  return(ret)
}


#' Look up Reference in CrossRef
#'
#' @details
#' The argument `ref` can take many formats.  Crossref queries only look for authors, title, and container-title (e.g., journal or book), but extra information doesn't seem to hurt.
#'
#' - a text reference or fragment
#' - a bibentry object (authors, title and container will be extracted)
#' - a vector of text or bibentry objects
#' - a paper object (the bib table will be extracted)
#'
#' Valid selects for this route are: abstract, URL, resource, member, posted, score, created, degree, update-policy, short-title, license, ISSN, container-title, issued, update-to, issue, prefix, approved, indexed, article-number, clinical-trial-number, accepted, author, group-title, DOI, is-referenced-by-count, updated-by, event, chair, standards-body, original-title, funder, translator, published, archive, published-print, alternative-id, subject, subtitle, published-online, publisher-location, content-domain, reference, title, link, type, publisher, volume, references-count, ISBN, issn-type, assertion, deposited, page, content-created, short-container-title, relation, editor
#'
#' @param ref the full text reference of the paper to get info for, see Details
#' @param min_score minimal score that is taken to be a reliable match (default 50)
#' @param rows the maximum number of rows to return per reference (default 1)
#' @param select what fields to select from the crossref API
#'
#' @return doi
#' @export
#' @examples
#' ref <- paste(
#'   "Lakens, D., Mesquida, C., Rasti, S., & Ditroilo, M. (2024).",
#'   "The benefits of preregistration and Registered Reports.",
#'   "Evidence-Based Toxicology, 2(1)."
#' )
#' \donttest{
#' if (online("api.crossref.org")) {
#'   cr <- crossref_query(ref)
#' }
#' }
crossref_query <- function(ref, min_score = 50, rows = 1,
                           select = c(
                             "DOI",
                             "score",
                             "type",
                             "title",
                             "author",
                             "editor",
                             "publisher",
                             "container-title",
                             "year",
                             "volume",
                             "issue",
                             "page",
                             "URL"
                           )) {
  if (.is_paper(ref)) {
    # pull the whole reference list
    paper <- ref
    ref <- paper$bib
  }

  if (length(ref) == 0) {
    return(data.frame())
  }

  if (inherits(ref, "bibentry") || is.data.frame(ref)) {
    # to take advantage of query.title, query.author, query.container-title
    x <- data.frame(
      title = ref$title,
      author =(ref$authors %||% ref$author), # |> paste(collapse = ", "),
      container = ref$container %||% ref$journal %||% ref$booktitle
    )
    # a missing title, author or container is left out of the search:
    # URLencode(NA) is "NA", which was sent to Crossref as a search word
    x[is.na(x)] <- ""
    # split into a list of 1-row tables (revisit)
    ref <- lapply(seq_along(x$title), \(i) x[i, , drop = FALSE])
  }

  if (!online("api.crossref.org")) {
    message("Crossref is offline")
    # one row per reference; a reference table is by now a list of one-row
    # tables, which data.frame() spread over the columns of a single row
    out <- data.frame(DOI = rep(NA_character_, length(ref)), error = "offline")
    if (is.character(ref)) out <- cbind(data.frame(ref = ref), out)
    return(out)
  }

  # build requests in parallel
  urls <- lapply(ref, \(r) {
    if (inherits(r, "bibentry") || is.data.frame(r)) {
      title <- utils::URLencode(r$title, reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)
      author <- utils::URLencode(r$author, reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)
      container <- (r$container %||% r$journal %||% r$booktitle) |>
        utils::URLencode(reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)

      url <- sprintf(
        "https://api.crossref.org/works?mailto=%s&rows=%d&sort=score",
        email(), rows
      )
      if (nzchar(title))  url <- sprintf("%s&query.title=%s", url, title)
      if (nzchar(author))  url <- sprintf("%s&query.author=%s", url, author)
      if (nzchar(container))  url <- sprintf("%s&query.container-title=%s", url, container)

      url
    } else {
      query <- utils::URLencode(r, reserved = TRUE) |>
        gsub("%28", "(", x = _) |>
        gsub("%29", ")", x = _)

      sprintf(
        "https://api.crossref.org/works?mailto=%s&rows=%d&sort=score&query.bibliographic=%s",
        email(), rows, query
      )
    }
  })

  # api.crossref.org list/search (query.*) endpoint: polite pool allows only
  # 3 req/s here, vs 10 req/s for single-record works/{doi} lookups
  # (https://www.crossref.org/blog/announcing-changes-to-rest-api-rate-limits/,
  # effective 2025-12-01; verified with mailto identified above)
  # an address that occurs more than once (the same reference in several
  # papers) is requested once
  urls <- unlist(urls)
  unique_urls <- unique(urls)
  resps <- .batch_query(unique_urls, msg = "Querying CrossRef",
                        throttle_capacity = 3, throttle_fill_time_s = 1)
  resps <- resps[match(urls, unique_urls)]

  table <- lapply(seq_along(ref), \(i) {
    r <- if (is.character(ref[[i]])) {
      data.frame(ref = ref[[i]])
    } else {
      nonblank <- !ref[[i]] %in% c("", NA_character_)
      ref[[i]][, nonblank] |>
        paste(collapse = "; \\n") |>
        data.frame(ref = _)
    }
    tryCatch({
      resp <- resps[[i]]
      if (is.null(resp) ||
          inherits(resp, "error") ||
          httr2::resp_status(resp) >= 400) {
        r$DOI <- NA_character_
        r$error  <- "request failed"
        return(r)
      }
      j <- httr2::resp_body_json(resp)
      if (j$status != "ok") {
        r$DOI <- NA_character_
        r$error = j$body$message %||% "unknown"
        return(r)
      }
      x <- .crossref_query_parse(j$message$items, min_score, select)
      x$ref <- r$ref
      x
    }, error = \(e) {
      r$DOI <- NA_character_
      r$error = e$message
      r
    })
  }) |> do.call(dplyr::bind_rows, args = _)

  return(table)
}

#' Parse crossref query items into a table
#' @param items list of items from CrossRef query response
#' @param min_score minimum score threshold
#' @param select fields to select
#' @returns a data frame
#' @keywords internal
.crossref_query_parse <- function(items, min_score, select) {
  if (!is.list(items) || !length(items)) {
    return(data.frame(DOI = NA_character_))
  }
  scores <- vapply(items, \(it) {
    if (!is.list(it)) return(NA_real_)
    s <- it[["score"]]
    if (is.null(s) || !length(s) || is.null(s[[1]])) return(NA_real_)
    val <- suppressWarnings(as.numeric(s[[1]]))
    if (length(val) == 1L) val else NA_real_
  }, numeric(1))
  keep <- !is.na(scores) & scores >= min_score
  if (!any(keep)) {
    return(data.frame(DOI = NA_character_))
  }
  items <- items[keep]

  # parse each item independently so one malformed candidate does not fail
  # the rest of the query
  parsed_items <- Filter(Negate(is.null), lapply(items, \(item) {
    tryCatch(.crossref_parse_item(item, select), error = \(e) NULL)
  }))
  if (!length(parsed_items)) {
    return(data.frame(DOI = NA_character_))
  }

  table <- do.call(dplyr::bind_rows, parsed_items)
  cols <- intersect(select, names(table))
  table[, cols, drop = FALSE]
}


#' Match table from bib table
#'
#' A reference whose lookup failed keeps the match it has. A lookup failed when
#' Crossref could not be reached, or gave an error or an answer that cannot be
#' read. Only a DOI that Crossref does not have (HTTP 404), or a search that
#' finds nothing, removes a match.
#'
#' @param paper a paper or paperlist object
#' @param min_score minimal score that is taken to be a reliable match
#' @param replace `TRUE` (the default) looks up every reference and replaces
#'   the matches the paper has. `FALSE` looks up only the references without a
#'   match, with one that scores below `min_score`, or whose lookup failed with
#'   `TRUE`, and keeps the other matches. When nothing better is found, a weak
#'   match stays, but a match whose lookup failed with `TRUE` is removed, as
#'   `TRUE` would have done. A score of 1 or less is on bibr's 0-1 scale, where
#'   `min_score` counts as a percentage (100 at most). The paper object
#'   remembers which lookups failed; a file written with [paper_write()] does
#'   not.
#'
#' @returns the paper or paperlist with bib_match table added
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.crossref.org")) {
#'   paper <- demopaper()
#'   paper$bib_match <- NULL # remove existing
#'   paper2 <- add_bib_match(paper)
#'   paper2$bib_match
#' }
#' }
add_bib_match <- function(paper, min_score = 50, replace = TRUE) {
  page <- paper_id <- bib_id <- NULL
  bib <- paper_table(paper, "bib")

  if (!replace) {
    # leave out the references with a good match (one found by its DOI has no
    # score), unless their lookup failed with `replace`
    old <- paper_table(paper, "bib_match")
    score <- old[["score"]] %||% NA_real_
    weak <- score < ifelse(score > 1, min_score, min(min_score, 100) / 100)
    ref_id <- \(paper_id, bib_id) paste(paper_id, bib_id, sep = "\001")
    papers <- if (.is_paper(paper)) list(paper) else paper
    failed <- lapply(papers, \(p) ref_id(p$paper_id, attr(p$bib_match, "failed_bib_ids")))
    done <- setdiff(ref_id(old[["paper_id"]], old[["bib_id"]])[!weak %in% TRUE],
                    unlist(failed))
    bib <- bib[!ref_id(bib[["paper_id"]], bib[["bib_id"]]) %in% done, , drop = FALSE]
  }

  if (nrow(bib) == 0) {
    return(paper)
  }

  # look up by doi
  # cleaned first, so a DOI written as a URL or read with a space or a full
  # stop from the PDF is looked up as a DOI
  has_doi <- doi_valid_format(doi_clean(bib$doi)) %in% TRUE

  # look up papers with DOI
  cr_data_doi <- data.frame()
  if (sum(has_doi) > 0) {
    cr_data_doi <- crossref_doi(bib$doi[has_doi])
    cr_data_doi$paper_id <- bib$paper_id[has_doi]
    cr_data_doi$bib_id <- bib$bib_id[has_doi]
  }
  # look up papers without
  cr_data_no <- data.frame()
  if (sum(!has_doi) > 0) {
    cr_data_no <- crossref_query(bib[!has_doi, ], min_score = min_score, rows = 1)
    cr_data_no$ref <- NULL
    cr_data_no$paper_id <- bib$paper_id[!has_doi]
    cr_data_no$bib_id <- bib$bib_id[!has_doi]
  }

  cr_data <- dplyr::bind_rows(cr_data_doi, cr_data_no)

  # Warn about lookups that did not complete (offline, dropped connection,
  # timeout, a server error, a refusal such as 429, or an answer that is not
  # Crossref's, such as a login page), as opposed to a DOI CrossRef genuinely
  # could not find (404). Such a failure means the bib_match table is
  # incomplete, so downstream checks that treat a missing match as a problem
  # (e.g. flagging an unresolvable DOI) could misfire. We surface it here, at
  # lookup time; the paper keeps the bib_ids for `replace = FALSE`.
  net_err_vec <- no_answer <- rep(FALSE, nrow(cr_data))
  if (!is.null(cr_data$error)) {
    net_err_vec <- !is.na(cr_data$error) & !grepl("^HTTP 404", cr_data$error)
    # A refusal by Crossref (such as HTTP 403 or 429, or a web page in place of
    # the record) does not make a paper "not looked up" below: ref_accuracy asks
    # doi.org only about the DOIs of papers that were looked up.
    no_answer <- net_err_vec &
      grepl("offline|connection|timeout|failed|http 5", tolower(cr_data$error))
    n_net <- sum(net_err_vec)
    if (n_net > 0) {
      msg <- sprintf(
        "%d of %d reference lookups did not complete (no connection, or no usable answer from Crossref); the bib_match table may be incomplete. Run add_bib_match(paper, replace = FALSE) with a stable connection to look them up again.",
        n_net, nrow(cr_data))
      message(msg)
      logger("add_bib_match", list(network_errors = n_net,
                                   total = nrow(cr_data), msg = msg))
    }
  }

  if ("page" %in% names(cr_data)) {
    cr_data <- tidyr::separate(
      cr_data, page,
      c("first_page", "last_page"),
      sep = "-", extra = "merge", fill = "right"
    )
  }

  # convert CrossRef author list to list of given/family data.frames
  if (is.null(cr_data$author)) {
    authors <- replicate(nrow(cr_data),
      data.frame(given = character(0), family = character(0)),
      simplify = FALSE
    )
  } else {
    authors <- lapply(cr_data$author, \(a) {
      if (is.null(a) || nrow(a) == 0) {
        data.frame(given = character(0), family = character(0))
      } else {
        data.frame(
          given = a$given %||% NA_character_,
          family = a$family %||% NA_character_
        )
      }
    })
  }

  bib_match <- data.frame(
    paper_id         = cr_data$paper_id,
    bib_id           = cr_data$bib_id,
    service          = "crossref",
    service_id       = NA_character_,
    score            = cr_data$score %||% NA_real_,
    bib_type         = .bibtype_convert(cr_data$type) %||% NA_character_,
    doi              = cr_data$DOI %||% NA_character_,
    title            = cr_data$title %||% NA_character_,
    authors          = NA,
    editors          = NA,
    publisher        = cr_data$publisher %||% NA_character_,
    year             = cr_data$year %||% NA_integer_,
    date             = NA_character_,
    container        = cr_data$`container-title` %||% NA_character_,
    volume           = cr_data$volume %||% NA_character_,
    issue            = cr_data$issue %||% NA_character_,
    first_page       = cr_data$first_page %||% NA_character_,
    last_page        = cr_data$last_page %||% NA_character_,
    edition          = NA_character_,
    version          = NA_character_,
    url              = cr_data$URL %||% NA_character_
  )
  bib_match$authors <- authors
  bib_match$editors <- replicate(nrow(bib_match),
    data.frame(given = character(0), family = character(0)),
    simplify = FALSE
  )

  # remove unfound
  bib_match_table <- bib_match[!is.na(bib_match$title), ] |>
    dplyr::arrange(paper_id, bib_id)

  # add bib_match table to paper object(s), recording lookup provenance per paper
  # so a network failure on one paper is not masked by another paper's success
  add_to_paper <- \(p) {
    pi <- cr_data$paper_id == p$paper_id
    looked_up <- any(pi) && !all(no_answer[pi])
    failed <- cr_data$bib_id[pi & net_err_vec]
    old <- p$bib_match
    # the matches that `replace` could not look up yet: only these may still
    # be removed without `replace`
    unfinished <- if (replace) failed else intersect(failed, attr(old, "failed_bib_ids"))
    # no lookup of this paper succeeded: it keeps its table
    if (is.data.frame(old) && all(net_err_vec[pi]) && (nrow(old) > 0 || !looked_up)) {
      if (length(unfinished)) attr(p$bib_match, "failed_bib_ids") <- unfinished
      return(p)
    }

    new <- bib_match_table[bib_match_table$paper_id == p$paper_id, ]
    new$paper_id <- NULL
    doi_ids <- bib$bib_id[bib$paper_id == p$paper_id & has_doi]
    # a reference whose lookup failed keeps the match it has; without `replace`
    # also one that was not looked up, or whose weak match has no better one
    kept <- old$bib_id %in% failed
    if (!replace) kept <- kept | !old$bib_id %in% attr(old, "failed_bib_ids")
    kept <- kept & !old$bib_id %in% new$bib_id
    if (any(kept)) {
      # their matches were found as before: by DOI, or by title with a score.
      # A file in bibr's form has no Crossref scores: a match without a score
      # for a reference that cites no DOI shows this, and then it is not known
      # which matches were found by DOI (ref_accuracy goes by the same rule)
      ids <- old$bib_id[kept]
      no_score <- old$bib_id[is.na(old[["score"]] %||% NA)]
      no_doi <- p$bib$bib_id[is.na(p$bib$doi) | !nzchar(trimws(p$bib$doi))]
      scores_lost <- .is_bibr12(p) && any(no_score %in% no_doi)
      old_doi_ids <- attr(old, "doi_bib_ids") %||% if (!scores_lost) no_score
      doi_ids <- union(intersect(old_doi_ids, ids), setdiff(doi_ids, ids))
      new <- dplyr::bind_rows(old[kept, , drop = FALSE], new) |>
        dplyr::arrange(bib_id)
    }
    if (looked_up) {
      attr(new, "looked_up") <- TRUE
      attr(new, "doi_bib_ids") <- doi_ids
      attr(new, "failed_bib_ids") <- if (length(unfinished)) unfinished
    }
    p$bib_match <- new
    p
  }
  if (.is_paper(paper)) {
    paper <- add_to_paper(paper)
  } else if (.is_paper_list(paper)) {
    paper <- lapply(paper, add_to_paper) |> paperlist()
  }

  paper
}


# OpenAlex functions ----

#' OpenAlex info from DOI
#'
#' See details for a list of root-level fields that can be selected.
#'
#' See <https://docs.openalex.org/api-entities/works/work-object> for explanations of the information you can retrieve about works.
#'
#' Root-level fields for the select argument:
#'
#' * id
#' * doi
#' * title
#' * display_name
#' * publication_year
#' * publication_date
#' * ids
#' * language
#' * primary_location
#' * type
#' * type_crossref
#' * indexed_in
#' * open_access
#' * authorships
#' * institution_assertions
#' * countries_distinct_count
#' * institutions_distinct_count
#' * corresponding_author_ids
#' * corresponding_institution_ids
#' * apc_list
#' * apc_paid
#' * fwci
#' * has_fulltext
#' * fulltext_origin
#' * cited_by_count
#' * citation_normalized_percentile
#' * cited_by_percentile_year
#' * biblio
#' * is_retracted
#' * is_paratext
#' * primary_topic
#' * topics
#' * keywords
#' * concepts
#' * mesh
#' * locations_count
#' * locations
#' * best_oa_location
#' * sustainable_development_goals
#' * grants
#' * datasets
#' * versions
#' * referenced_works_count
#' * referenced_works
#' * related_works
#' * abstract_inverted_index
#' * abstract_inverted_index_v3
#' * cited_by_api_url
#' * counts_by_year
#' * updated_date
#' * created_date
#'
#' @param doi the DOI of the paper to get info for
#' @param select a vector of fields to return, NULL returns all
#'
#' @return list with DOIs and info
#' @export
#'
#' @examples
#' doi <- "10.7717/peerj.4375"
#' \donttest{
#' if (online("api.openalex.org")) {
#'   oa_info <- openalex_doi(doi)
#'   oa_info <- openalex_doi(doi, "title")
#' }
#' }
openalex_doi <- function(doi, select = NULL) {
  # handle papers, paperlists, and vectors of multiple dois
  if (length(doi) == 0) {
    return(list())
  } else if (all(is.na(doi))) {
    return(list(DOI = doi))
  }

  if (.is_paper(doi) || .is_paper_list(doi)) {
    papers <- doi
    doi <- paper_table(papers, "info", "doi")$doi
  }

  # a DOI that is given more than once is requested once
  if (is.character(doi) && anyDuplicated(doi)) {
    u <- unique(doi)
    res <- openalex_doi(u, select)
    # the offline answer is one list for all DOIs, not one entry per DOI
    if (!is.null(names(res))) return(list(DOI = doi, error = res$error))
    return(res[match(doi, u)])
  }

  if (!online("api.openalex.org")) {
    message("OpenAlex is offline")
    return(list(DOI = doi, error = "offline"))
  }

  cleaned <- doi_clean(doi)
  valid <- !is.na(doi) & doi_valid_format(cleaned)

  # build requests only for valid DOIs
  valid_idx <- which(valid)
  invalid_idx <- which(!valid)

  if (length(valid_idx) > 0) {
    urls <- sprintf(
      "https://api.openalex.org/works/https://doi.org/%s?mailto=%s",
      utils::URLencode(cleaned[valid_idx], reserved = TRUE),
      email()
    )

    resps <- .batch_query(urls, msg = "Querying OpenAlex by DOI",
                          req_func = .openalex_headers)
  }

  oa <- vector("list", length(doi))
  for (i in seq_along(doi)) {
    if (is.na(doi[i])) {
      oa[[i]] <- list(DOI = doi[i])
    } else if (!valid[i]) {
      oa[[i]] <- list(DOI = doi[i], error = "malformed")
    }
  }
  # each DOI its own entry: return() inside tryCatch() returned from
  # openalex_doi(), so one failure gave only that DOI's error (U12)
  for (j in seq_along(valid_idx)) {
    i <- valid_idx[j]
    resp <- resps[[j]]
    failed <- is.null(resp) || inherits(resp, "error") || httr2::resp_status(resp) >= 400
    # "not found" only when OpenAlex said so, else why there is no record (#541)
    reason <- .openalex_limit(resp) %||%
      sub("^unfound$", "not found", .unread_reason(resp, "OpenAlex"))
    oa[[i]] <- if (failed) list(DOI = doi[i], error = reason) else
      tryCatch(.openalex_add_abstract(httr2::resp_body_json(resp)),
               error = \(e) list(DOI = doi[i], error = reason))
  }
  return(oa)
}

#' Set or get an OpenAlex API key
#'
#' OpenAlex works without a key, with a budget of US$0.10 per day: about
#' 1,000 searches, while looking up a work by its DOI or OpenAlex ID is free.
#' A free key raises the budget to US$1 per day. Make one by signing up at
#' `https://openalex.org/signup` and copying the key from
#' `https://openalex.org/settings/api-key`.
#'
#' Store it as the `OPENALEX_API_KEY` environment variable so it is read every
#' time R starts. A key OpenAlex refuses makes it refuse every request, so a
#' refused key is left out (see [api_key_status()]).
#'
#' @param key the key to set, or NULL to get the current key
#'
#' @returns the current key (character; `""` when none is set)
#' @export
#'
#' @examples
#' openalex_key() # returns "" unless a key is set
openalex_key <- function(key = NULL) {
  opt <- "metacheck.openalex.key"
  if (is.null(key)) {
    return(getOption(opt) %||% Sys.getenv("OPENALEX_API_KEY"))
  }
  if (!is.character(key) || length(key) != 1 || is.na(key)) {
    stop("Set openalex_key with a single string containing your OpenAlex key",
         call. = FALSE)
  }
  options(metacheck.openalex.key = key)
  invisible(key)
}

# Adds the OpenAlex key (see openalex_key()) to a request, when one is set
# and OpenAlex has not refused it.
.openalex_headers <- function(req) {
  key <- tryCatch(.key_use("openalex", check = .openalex_key_check),
                  error = \(e) "")
  if (nzchar(key %||% "")) {
    req <- req |> httr2::req_headers(Authorization = sprintf("Bearer %s", key))
  }
  req
}

# A key OpenAlex refuses answers 401 even for a single work (checked
# 2026-10-28); a lookup by ID costs nothing from the budget.
.openalex_key_check <- function(key) {
  .key_check_request("https://api.openalex.org/works/W2741809807?select=id",
                     list(Authorization = sprintf("Bearer %s", key)))
}

# The message for a response refused because OpenAlex's budget or speed limit
# was reached (recorded, see .key_limit_reached()), or NULL for any other
# response. The daily budget starts again at midnight UTC.
.openalex_limit <- function(resp) {
  if (is.null(resp) || inherits(resp, "error") ||
      httr2::resp_status(resp) != 429L) return(NULL)
  wait <- suppressWarnings(as.numeric(httr2::resp_header(resp, "retry-after")))
  until <- if (length(wait) == 1 && !is.na(wait)) {
    Sys.time() + wait
  } else {
    as.POSIXct(paste(as.Date(Sys.time(), tz = "UTC") + 1, "00:00:00"), tz = "UTC")
  }
  .key_limit_reached("openalex", until)
}

#' Add abstract from inverted index
#' @param info OpenAlex response list
#' @returns the info list with abstract field added
#' @keywords internal
.openalex_add_abstract <- function(info) {
  # an empty index ({}) has no words to put in order: rep() stopped (U14)
  if (length(info$abstract_inverted_index) > 0) {
    aii <- info$abstract_inverted_index
    words <- rep(names(aii), sapply(aii, length))
    order <- unname(unlist(aii))
    info$abstract <- paste(words[order(order)], collapse = " ")
  }
  info
}


#' Look up a reference in OpenAlex
#'
#' @param title The title of the work
#' @param source The source (journal or book)
#' @param authors The authors
#' @param strict Whether to return NULL or the best match if there isn't a single match
#'
#' @returns A data frame with citation info
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.openalex.org")) {
#'   openalex_query("Sample Size Justification", "Collabra Psychology")
#' }
#' }
openalex_query <- function(title, source = NA, authors = NA, strict = TRUE) {
  relevance_score <- title_match <- source_match <- NULL

  if (is.null(email())) {
    stop("You need to set an email with email('your@address.org') to use OpenAlex")
  }

  fields <- c(
    "id",
    "doi",
    "relevance_score",
    "display_name",
    "publication_year",
    "primary_location",
    "authorships",
    "type",
    "biblio"
  ) |>
    paste0(collapse = ",")

  url <- paste0(
    "https://api.openalex.org/works?filter=title.search:",
    utils::URLencode(gsub(",", "", title)),
    "&mailto=", email(),
    "&select=", fields
  )

  j <- tryCatch({
    resp <- .mc_request(url) |>
      httr2::req_headers(Accept = "application/json") |>
      .openalex_headers() |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform()
    limit <- .openalex_limit(resp)
    if (!is.null(limit)) {
      message(limit)
      return(NULL)
    }
    httr2::resp_body_json(resp)
  },
    error = \(e) {
      if (grepl("Couldn't resolve host name|Could not resolve host",
                e$message)) {
        return("offline")
      }
      "error"
    }
  )

  if (is.character(j)) {
    if (j == "offline") {
      message("OpenAlex is offline")
      return(NULL)
    } else if (j == "error") {
      message("Error querying OpenAlex")
      return(NULL)
    }
  }

  if (is.null(j$results) || length(j$results) == 0) {
    if (grepl(":", title)) {
      # try partial title match
      maintitle <- strsplit(title, ":", TRUE)[[1]][[1]]
      bib <- openalex_query(maintitle, source, authors, strict)
      return(bib)
    } else {
      message("No results from OpenAlex")
      return(NULL)
    }
  }

  info <- lapply(j$results, \(res) {
    res$source <- res$primary_location$source$display_name
    res$primary_location <- NULL
    res$authors <- res$authorships |>
      sapply(\(a) a$raw_author_name) |>
      paste(collapse = "; ")
    res$authorships <- NULL
    res <- unlist(res)
  }) |>
    do.call(dplyr::bind_rows, args = _) |>
    # unlist() made every field text, so the scores were sorted as text
    # ("9.5" before "10.2") (U13)
    dplyr::arrange(dplyr::desc(suppressWarnings(as.numeric(relevance_score))))

  required_cols <- c("display_name", "source")
  for (rq in required_cols) {
    if (!rq %in% names(info)) info[[rq]] <- ""
  }

  info$title_match <- tolower(info$display_name) == tolower(title)
  info$source_match <- tolower(info$source) == tolower(source)
  # TODO: fuzzy match authors

  matches <- dplyr::filter(info, title_match, source_match)

  if (nrow(matches) == 1) {
    message("1 title/source match")
    return(matches)
  } else if (nrow(matches) > 1) {
    message("multiple title/source matches")
    if (strict) {
      return(NULL)
    }
    return(matches[1, ])
  }

  matches <- dplyr::filter(info, title_match)
  if (nrow(matches) == 1) {
    message("matches title, not source")
    if (strict) {
      return(NULL)
    }
    return(matches[1, ])
  } else if (nrow(matches) > 1) {
    message("multiple title matches, no source match")
    if (strict) {
      return(NULL)
    }
    return(matches[1, ])
  }

  message("no title/journal exact matches")
  if (strict) {
    return(NULL)
  }
  return(info[1, ])
}

