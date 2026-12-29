# Reading registrations on INPLASY, the register of systematic review
# protocols: the record's page links to the protocol as a PDF, whose
# sections are read with pdftools (two requests per protocol). The sections
# read and their fields are in inst/extdata/prereg_registry_fields.tsv.

# The number of an INPLASY id ("INPLASY202050001")
.inplasy_key <- function(x) {
  x <- toupper(gsub("\\s", "", x))
  x <- sub("^(?:HTTPS?://)?(?:DOI\\.ORG/)?10\\.37766/INPLASY(\\d{4})\\.(\\d{1,2})\\.(\\d{4})$", "INPLASY\\1\\2\\3", x, perl = TRUE)
  ifelse(grepl("^INPLASY\\d{9,10}$", x), x, NA_character_)
}

# The address of a record's page: INPLASY202050001 is inplasy-2020-5-0001
.inplasy_url <- function(id) {
  d <- sub("^INPLASY", "", id)
  ifelse(is.na(id), NA_character_,
         sprintf("https://inplasy.com/inplasy-%s-%s-%s/", substr(d, 1, 4),
                 suppressWarnings(as.integer(substr(d, 5, nchar(d) - 4))), substring(d, nchar(d) - 3)))
}

# The text of a protocol's PDF in reading order: each page split at the gap
# between its columns, the left column first (the first page in two parts);
# the line printed down the margin is left out
.inplasy_pdf_text <- function(pages) {
  # the columns of a block of lines, the left one first
  columns <- function(lines) {
    long <- lines[nchar(lines) > 60]
    if (!length(long)) return(paste(trimws(lines), collapse = "\n"))
    # the column of characters that is blank in most lines
    cand <- 30:min(90, max(nchar(long)) - 10)
    # of the lines with text past it
    blank <- vapply(cand, \(k) {
      past <- grepl("\\S", substring(lines, k + 2))
      if (sum(past) < 3) return(0)
      mean(substr(lines[past], k - 1, k + 1) == "   ")
    }, numeric(1))
    k <- cand[which.max(blank)]
    if (max(blank) < 0.5) return(paste(trimws(lines), collapse = "\n"))
    left <- trimws(substr(lines, 1, k))
    right <- trimws(substring(lines, k + 1))
    paste(c(left, right), collapse = "\n")
  }
  out <- vapply(pages, \(p) {
    lines <- strsplit(p, "\n", fixed = TRUE)[[1]]
    # the line down the margin, and the footer
    lines <- lines[!grepl("Downloaded from https://inplasy.com|Inplasy protocol \\d+\\. doi:", lines, perl = TRUE)]
    # the first page: a sidebar beside the summary, and two columns below
    # the heading INTRODUCTION
    intro <- grep("^\\s*INTRODUCTION\\b", lines)
    if (length(intro)) {
      paste(columns(lines[seq_len(intro[1] - 1)]), columns(lines[intro[1]:length(lines)]), sep = "\n")
    } else {
      columns(lines)
    }
  }, character(1))
  txt <- paste(out, collapse = "\n")
  # ligatures as letters
  for (l in names(.inplasy_ligatures)) txt <- gsub(l, .inplasy_ligatures[[l]], txt, fixed = TRUE)
  txt <- gsub("(\\w)-\n(\\w)", "\\1\\2", txt, perl = TRUE)
  txt <- gsub("[ \t]+", " ", txt)
  txt
}

.inplasy_ligatures <- c("\ufb00" = "ff", "\ufb01" = "fi", "\ufb02" = "fl", "\ufb03" = "ffi", "\ufb04" = "ffl")

# Labels of the protocol that are not read, and its headings: where a
# section ends
.inplasy_stops <- c("Contributions of each author", "Author Affiliation", "Author A liation", "To cite",
                    "INPLASY registration number", "Amendments", "ADMINISTRATIVE INFORMATION", "Search strategy",
                    "International Platform of Registered Systematic Review and Meta-analysis Protocols")

# The sections of a protocol's text, by label. A label may be broken over
# two lines; a section given twice (the first page's summary, the body) is
# taken from the body, the last time it is given.
.inplasy_sections <- function(txt, labels) {
  all <- c(labels, .inplasy_stops)
  esc <- gsub("([().|/?*+\\[\\]])", "\\\\\\1", all, perl = TRUE)
  esc <- gsub(" ", "\\s+", esc, fixed = TRUE)
  # a label's first letter may stand apart (a drop cap)
  esc <- sub("^(\\w)", "\\1\\\\s*", esc, perl = TRUE)
  labs <- paste(esc, collapse = "|")
  # "Label:" anywhere; "Label -" or a label alone at the start of a line
  # (the form since 2025)
  pattern <- paste0("(?<=^|\\s)(?:(?:", labs, ")(?::|\\s+-\\s)|(?<=\\n)(?:", labs, ")\\s|(?:INTRODUCTION|METHODS|REFERENCES)\\b)")
  pos <- gregexpr(pattern, txt, perl = TRUE)[[1]]
  if (pos[1] < 0) return(list())
  lens <- attr(pos, "match.length")
  ends <- c(pos[-1] - 1, nchar(txt))
  key <- function(x) tolower(gsub("[^A-Za-z]", "", x))
  out <- list()
  for (i in seq_along(pos)) {
    lab <- labels[match(key(substr(txt, pos[i], pos[i] + lens[i] - 1)), key(labels))]
    if (is.na(lab)) next
    val <- trimws(gsub("\\s+", " ", substr(txt, pos[i] + lens[i], ends[i])))
    # the page's header, where a column ends with it
    val <- trimws(sub("\\S*\\s*Registered Systematic Review and Meta-analysis Protocols.*$", "", val))
    if (nzchar(val)) out[[lab]] <- val
  }
  out
}

# One protocol: its record page's title and the sections of its PDF, or an
# error message
.inplasy_fetch <- function(id) {
  page <- .prereg_get_html(.inplasy_url(id), "INPLASY")
  if (is.character(page)) return(page)
  pdf <- xml2::xml_attr(xml2::xml_find_all(page, "//a[contains(@href, '.pdf')]"), "href")
  pdf <- pdf[grepl("inplasy.com/wp-content/uploads", pdf, fixed = TRUE)]
  # a number it does not have is answered with 404, read above
  if (!length(pdf)) return("INPLASY gave a page without a protocol")
  title <- xml2::xml_text(xml2::xml_find_first(page, "//*[contains(@class, 'elementor-heading-title')][not(starts-with(normalize-space(), 'INPLASY'))]"))
  resp <- .prereg_get(pdf[1], "INPLASY", accept = "application/pdf")
  if (is.character(resp)) return(resp)
  if (!requireNamespace("pdftools", quietly = TRUE)) return("reading INPLASY protocols needs the package pdftools")
  pages <- tryCatch(pdftools::pdf_text(httr2::resp_body_raw(resp)), error = \(e) NULL)
  if (is.null(pages)) return("INPLASY's protocol could not be read")
  list(title = trimws(title), text = .inplasy_pdf_text(pages), pdf = pdf[1])
}

# "01 May 2020" as "2020-05-01"
.inplasy_date <- function(x) .prospero_date(x)

# One row of fields from one protocol (or an empty list for the empty row)
.inplasy_record_row <- function(record, fields) {
  # a path may name other labels the form has had ("a | b")
  labels <- setdiff(trimws(unlist(strsplit(fields$path[!is.na(fields$path)], "|", fixed = TRUE))), "title")
  secs <- if (length(record$text)) .inplasy_sections(record$text, labels) else list()
  value <- function(path) {
    if (path == "title") return(record$title %||% character(0))
    for (l in trimws(strsplit(path, "|", fixed = TRUE)[[1]])) if (!is.null(secs[[l]])) return(secs[[l]])
    character(0)
  }
  row <- .prereg_fields_row(fields, value)
  for (f in c("date_registered", "date_first_posted")) row[[f]] <- .inplasy_date(sub("^(\\d{1,2} \\w+ \\d{4}).*", "\\1", row[[f]]))
  # the corresponding author's name and e-mail address (the sidebar puts
  # the next label after them)
  if (!is.na(row$contact)) row$contact <- sub("\\s+(\\S+@\\S+)", ", \\1", row$contact)
  row$pdf <- record$pdf %||% NA_character_
  .prereg_timing(row, start = NA_character_)
}

#' Retrieve registrations from INPLASY
#'
#' Reads the registrations of systematic review protocols on INPLASY: the
#' record's page links to the protocol as a PDF, whose sections are read
#' with pdftools, two requests per protocol. A registration asked for twice
#' is read once, and one read before in the session is not asked for again.
#'
#' The fields are those of INPLASY's protocol form: `research_questions`,
#' `conditions`, `eligibility_population`, `interventions`, `comparators`,
#' `study_type`, `searches`, `primary_outcomes` (the main outcomes),
#' `secondary_outcomes`, `risk_of_bias`, `statistical_tests` (the strategy of
#' data synthesis), `subgroup_analyses`, `review_stage` (how far the review
#' was when it was submitted), `contact` (the corresponding author, with an
#' e-mail address) and others, as listed in `system.file("extdata",
#' "prereg_registry_fields.tsv", package = "metacheck")`. `date_registered`
#' is the date the protocol was received. INPLASY asks for no start date, so
#' `registered_prospectively` is `NA`; `review_stage` says how far the
#' review was.
#'
#' @param id INPLASY ids (such as "INPLASY202050001") or DOIs (such as
#'   "10.37766/inplasy2020.5.0001"), or a table that holds them (as made by
#'   `registration_ids()`, whose rows of other registries are left out)
#' @param id_col the name or index of the column with the ids, if `id` is a
#'   table
#' @param cache if `TRUE`, reuse a registration stored by an earlier session
#'   (see [repo_info_cache_clear()]) instead of asking again, and store the
#'   ones read. Off by default.
#'
#' @returns a data frame with one row per id: `id`, `url`, the fields, and
#'   `error`, which is `NA` for a registration that was read and gives the
#'   reason otherwise. For a table, the rows of its INPLASY ids with these
#'   columns added.
#' @export
#' @examples
#' \donttest{
#' if (online("inplasy.com")) {
#'   inplasy_info("INPLASY202050001")
#' }
#' }
inplasy_info <- function(id, id_col = "id", cache = FALSE) {
  fields <- .prereg_registry_fields("inplasy")
  .prereg_read(
    id, id_col, registry = "inplasy", name = "INPLASY",
    key = .inplasy_key,
    fetch = \(keys, given) {
      rec <- .inplasy_fetch(keys[1])
      if (!is.character(rec)) {
        rec <- .inplasy_record_row(rec, fields)
        rec$id <- keys[1]
      }
      out <- list(rec)
      names(out) <- keys[1]
      out
    },
    empty = .inplasy_record_row(list(), fields),
    url = .inplasy_url,
    batch = 1, wait = 1, cache = cache)
}

# The part of prereg_check's report on the review's own registrations read
# from INPLASY (`ip`, rows of inplasy_info() with `paper_id`). `list` adds
# the paper_id column.
.prereg_inplasy_report <- function(ip, list = FALSE) {
  outcomes <- ifelse(nchar(ip$primary_outcomes) > 300, paste0(substr(ip$primary_outcomes, 1, 297), "..."), ip$primary_outcomes)
  shown <- data.frame(
    registration = link(ip$url, ip$id),
    registered = ip$date_registered,
    stage_when_registered = ip$review_stage,
    main_outcomes = outcomes
  )
  if (list) shown <- cbind(paper_id = ip$paper_id, shown)
  c(sprintf("The review's registration%s on INPLASY %s read, from the protocol's PDF. INPLASY asks how far the review was when it was submitted, not when it started. Compare %s with the article:",
            plural(nrow(ip)), plural(nrow(ip), "was", "were"), plural(nrow(ip), "it", "them")),
    scroll_table(shown))
}
