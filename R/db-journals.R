# Two lists of journal names from Wikidata (CC0), used by ref_accuracy:
#
# - journal names that look like conference names ("IEEE Transactions on ...",
#   "Proceedings of the National Academy of Sciences", "PLOS One"), so that a
#   reference to such a journal is still treated as one to a journal;
# - the former and later names of journals, so that a cited name the journal
#   had at the time is accepted when Crossref's record gives its current name.
#
# metacheck comes with a copy of each (inst/databases/journal_names.Rds and
# journal_successions.Rds, made by data-raw/journal_names.R and
# data-raw/journal_successions.R), and .journal_lists() looks for a newer one
# at most once a day, as FLoRA() does: metacheck's daily summary in the online
# snapshots (databases/journals/, made by the snapshots' databases/publish.R
# with the functions below), on GitHub and then at the EOSC; and, only when the
# copy in use is more than a week old, Wikidata itself through QLever.

.journals_cache <- new.env(parent = emptyenv())
.journals_check <- new.env(parent = emptyenv())

.journal_qlever <- "https://qlever.dev/api/wikidata"
.journal_source_names <- "Wikidata (CC0), items with an ISSN, via qlever.dev"
.journal_source_successions <- "Wikidata (CC0), English names of journals with an ISSN that have an alias or are linked by P155, P156, P1365 or P1366, via qlever.dev"

# journals often cited by their acronym alone
.journal_acronyms <- c("PNAS", "JAMA", "BMJ", "NEJM", "PLoS ONE", "PLOS ONE",
                       "JMLR", "TMLR", "TACL", "JAIR", "TPAMI", "IJCV")

# A query to QLever's copy of Wikidata, as a data frame of text. `tries`
# requests, the later ones after a pause (QLever can be busy).
.journal_sparql <- function(query, tries = 1, timeout = 300) {
  resp <- .mc_request(.journal_qlever, low_speed_time = 60) |>
    httr2::req_url_query(query = query) |>
    httr2::req_headers(Accept = "text/tab-separated-values") |>
    httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
    httr2::req_timeout(timeout)
  if (tries > 1) resp <- httr2::req_retry(resp, max_tries = tries, backoff = \(i) 30 * i)
  resp <- httr2::req_perform(resp)
  utils::read.delim(text = httr2::resp_body_string(resp), quote = "",
                    colClasses = "character", check.names = FALSE)
}

.journal_literal <- function(x) gsub('\\\\"', '"', sub('"@en$', "", sub('^"', "", x)))
.journal_qid <- function(x) sub("^<http://www.wikidata.org/entity/(Q\\d+)>$", "\\1", x)

#' Journal names that look like conference names, from Wikidata
#'
#' ref_accuracy flags a reference cited in a journal whose work is found only
#' as a preprint, but not one cited from a conference, because many
#' proceedings have no DOIs. A venue is taken as a conference when its name
#' has an acronym ("ICML") or a conference word ("Proceedings"). This list
#' holds the journals with such names, so that they are still treated as
#' journals. It is built from the English names of the Wikidata items that
#' have an ISSN. Conference series with an ISSN ("IEEE International
#' Conference on Robotics and Biomimetics, ROBIO") are left out: a name with
#' an event word and no journal word, or ending with an acronym after a comma,
#' and series of proceedings.
#'
#' @param tries the number of requests to QLever
#' @returns the names, sorted
#' @noRd
.journal_names_query <- function(tries = 1) {
  query <- paste(
    "PREFIX wdt: <http://www.wikidata.org/prop/direct/>",
    "PREFIX rdfs: <http://www.w3.org/2000/01/rdf-schema#>",
    "SELECT DISTINCT ?l WHERE { ?j wdt:P236 ?issn . ?j rdfs:label ?l .",
    "FILTER(LANG(?l) = \"en\") }")
  titles <- unique(.journal_literal(.journal_sparql(query, tries)[[1]]))
  titles <- titles[!is.na(titles) & nzchar(titles)]

  # the module's test for a conference-like venue
  conference_words <- "(?i)\\b(proc|proceedings|conference|conf|workshops?|symposium|meeting|congress|colloquium|summit|track)\\b|advances in neural information processing"
  acronym_word <- "(^|[^[:alnum:]])[[:alnum:]]*[A-Z][[:alnum:]]*[A-Z][[:alnum:]]*($|[^[:alnum:]])"
  looks_like_conference <- grepl(conference_words, titles, perl = TRUE) |
    grepl(acronym_word, titles)

  event <- "(?i)\\b(conferences?|conferencia|congreso|symposium|workshops?|meetings?|congress|colloquium|summit|digest|convention|forum)\\b"
  journal_word <- "(?i)\\b(journal|review|letters|transactions|bulletin|annals|quarterly|magazine)\\b"
  is_event <- grepl(event, titles, perl = TRUE) & !grepl(journal_word, titles, perl = TRUE)
  ends_with_acronym <- grepl(",\\s*[[:alnum:] -]*[A-Z]{2,}[[:alnum:] -]*$", titles)

  # series of conference proceedings with an ISSN ("Proceedings of Machine
  # Learning Research" for ICML, "Advances in Neural Information Processing
  # Systems" for NeurIPS, "Leibniz International Proceedings in Informatics",
  # "Springer Proceedings in Physics")
  series <- paste0("(?i)\\bproceedings (in|series)\\b|machine learning research|",
                   "lecture notes|electronic proceedings|conference proceedings|",
                   "\\babstracts\\b|\\bseminar\\b|sinn und bedeutung|",
                   "advances in neural information processing")
  is_series <- grepl(series, titles, perl = TRUE)

  # in a fixed order (not the language setting's), so a new list differs from
  # the last only where Wikidata changed
  sort(titles[looks_like_conference & !is_event & !ends_with_acronym & !is_series], method = "radix")
}

# The list ref_accuracy reads (as stored in inst/databases/journal_names.Rds)
.journal_names_list <- function(titles, date, source = .journal_source_names) {
  list(titles = titles, acronyms = .journal_acronyms, source = source, date = date)
}

#' Former and later names of journals, from Wikidata
#'
#' Crossref's records of older articles may give the journal's current name,
#' when the publisher redeposits its back issues, so a reference that gives
#' the name the journal had at the time differs from its record (in Crossref,
#' a 1972 article in the Journal of the Royal Statistical Society, Series B
#' (Methodological) is in its successor, Series B: Statistical Methodology).
#' ref_accuracy accepts a cited journal name that Wikidata gives for the
#' record's journal: one of its English names (its label and aliases, as a
#' journal renamed under the same ISSN, such as ILR Review, keeps its item),
#' or a name of a journal linked to it as predecessor or successor (P155
#' "follows", P156 "followed by", P1365 "replaces", P1366 "replaced by"; a new
#' name often has a new ISSN and item). This gives the English names of the
#' items with an ISSN that have an alias or such a link, and the links. Only
#' direct links are used: a chain of links can join journals that split
#' ("Philosophical Transactions" was followed by its series A and B).
#'
#' @param tries the number of requests to QLever for each query
#' @param pause seconds between the queries
#' @returns a list: `names`, a data frame with the Wikidata item (`item`) and
#'   `name`, sorted; `links`, a data frame with `from` and `to` (items), each
#'   link in both directions, sorted
#' @noRd
.journal_successions_query <- function(tries = 1, pause = 5) {
  prefixes <- paste(
    "PREFIX wdt: <http://www.wikidata.org/prop/direct/>",
    "PREFIX rdfs: <http://www.w3.org/2000/01/rdf-schema#>",
    "PREFIX skos: <http://www.w3.org/2004/02/skos/core#>")
  sparql <- \(query) .journal_sparql(paste(prefixes, query), tries)

  links <- sparql(paste(
    "SELECT DISTINCT ?j ?o WHERE { ?j wdt:P236 ?i1 . ?o wdt:P236 ?i2 .",
    "VALUES ?p { wdt:P155 wdt:P156 wdt:P1365 wdt:P1366 } ?j ?p ?o .",
    "FILTER(?j != ?o) }"))
  Sys.sleep(pause)
  links <- data.frame(from = .journal_qid(links[["?j"]]), to = .journal_qid(links[["?o"]]))
  # each link in both directions, once
  links <- unique(rbind(links, data.frame(from = links$to, to = links$from)))

  # the names of the items with an English alias, and of the linked items
  aliased <- sparql(paste(
    "SELECT DISTINCT ?j ?l WHERE { ?j wdt:P236 ?i . ?j skos:altLabel ?a .",
    "FILTER(LANG(?a) = \"en\") { ?j rdfs:label ?l } UNION { ?j skos:altLabel ?l }",
    "FILTER(LANG(?l) = \"en\") }"))
  # the items at either end of a link, in two queries (one with both timed out)
  linked <- lapply(c("?j ?p ?o", "?o ?p ?j"), \(link) {
    Sys.sleep(pause)
    sparql(paste(
      "SELECT DISTINCT ?j ?l WHERE { ?j wdt:P236 ?i1 . ?o wdt:P236 ?i2 .",
      "VALUES ?p { wdt:P155 wdt:P156 wdt:P1365 wdt:P1366 }", link, ".",
      "{ ?j rdfs:label ?l } UNION { ?j skos:altLabel ?l } FILTER(LANG(?l) = \"en\") }"))
  })
  names <- do.call(rbind, c(list(aliased), linked))
  names <- data.frame(item = .journal_qid(names[["?j"]]), name = .journal_literal(names[["?l"]]))
  names <- unique(names[!is.na(names$name) & nzchar(trimws(names$name)), ])

  # Names the module does not need are left out, to keep the list small:
  # - a name that differs from another name of the journal only in case,
  #   punctuation, "&" or the words "of", "the", "and" (the module compares
  #   names without them);
  # - a name that abbreviates another name of the journal word for word ("J R
  #   Stat Soc Series B Stat Methodol"), as the module accepts abbreviations;
  # - a name with which another name of the journal begins ("Philosophical
  #   Transactions of the Royal Society B" before "... B: Biological
  #   Sciences"), as the module accepts a cited name that stops early;
  # - web addresses;
  # - a journal left with one name and no link to a journal with a name here,
  #   which offers no other name.
  stop_words <- c("of", "and", "the", "for", "in", "on", "a", "an", "de")
  names <- names[!grepl("/|\\.(com|org|net)\\b|^www\\.", names$name), ]
  words <- lapply(strsplit(gsub("[^a-z ]", " ", gsub("&", " and ", tolower(names$name))), "\\s+"),
                  \(w) w[nzchar(w) & !w %in% stop_words])
  key <- vapply(words, paste, "", collapse = " ")
  keep <- nzchar(key) & !duplicated(paste(names$item, key))
  names <- names[keep, ]
  words <- words[keep]
  abbreviates <- \(a, b) length(a) == length(b) && !identical(a, b) && all(startsWith(b, a))
  begins <- \(a, b) length(a) < length(b) && identical(b[seq_along(a)], a)
  redundant <- rep(FALSE, nrow(names))
  for (g in split(seq_len(nrow(names)), names$item)) {
    if (length(g) < 2) next
    for (k in g) redundant[k] <- any(vapply(setdiff(g, k), \(o)
      abbreviates(words[[k]], words[[o]]) || begins(words[[k]], words[[o]]), logical(1)))
  }
  names <- names[!redundant, ]
  links <- links[links$from %in% names$item & links$to %in% names$item, ]
  several <- names(which(table(names$item) > 1))
  names <- names[names$item %in% c(several, links$from, links$to), ]

  # a fixed order, so that a new list differs from the last only where
  # Wikidata changed
  qnum <- \(x) as.numeric(sub("^Q", "", x))
  names <- names[order(qnum(names$item), names$name, method = "radix"), ]
  links <- links[order(qnum(links$from), qnum(links$to)), ]
  rownames(names) <- rownames(links) <- NULL
  list(names = names, links = links)
}

# The list ref_accuracy reads (as stored in inst/databases/journal_successions.Rds):
# without Wikidata's item numbers, the names in order of journal, the number of
# names of each journal, and the links as pairs of journals (their positions in
# that order)
.journal_successions_list <- function(names, links, date, source = .journal_source_successions) {
  names <- names[order(names$item), ]
  journals <- rle(names$item)
  pairs <- matrix(match(c(links$from, links$to), journals$values), ncol = 2)
  list(names = names$name, size = journals$lengths, links = pairs, source = source, date = date)
}

# The two lists in use: list(names, successions), each as ref_accuracy reads
# it. A downloaded copy (at .journal_local_path()) is used when it is from the
# same or a later date than both built-in lists.
.journal_lists <- function() {
  .journal_refresh()
  int <- system.file("databases", c("journal_names.Rds", "journal_successions.Rds"), package = "metacheck")
  ext <- .journal_local_path()
  fi <- file.info(c(int, ext))
  sig <- paste(c(int, ext), format(as.numeric(fi$mtime), digits = 17), fi$size, collapse = "|")
  if (identical(.journals_cache$sig, sig) && !is.null(.journals_cache$lists)) return(.journals_cache$lists)
  builtin <- .journal_builtin()
  local <- if (file.exists(ext)) tryCatch(readRDS(ext), error = \(e) NULL)
  lists <- if (.journal_usable(local, builtin)) local else builtin
  .journals_cache$sig <- sig
  .journals_cache$lists <- lists
  lists
}

.journal_builtin <- function() {
  list(names = readRDS(system.file("databases/journal_names.Rds", package = "metacheck")),
       successions = readRDS(system.file("databases/journal_successions.Rds", package = "metacheck")))
}

.journal_local_path <- function() {
  file.path(tools::R_user_dir("metacheck", "data"), "journals.Rds")
}

.journal_date <- function(lists) {
  d <- c(lists$names$date, lists$successions$date)
  if (length(d) == 2 && !anyNA(d)) max(d) else as.Date(NA)
}

.journal_usable <- function(local, builtin) {
  is.list(local) && is.character(local$names$titles) && length(local$names$titles) &&
    is.character(local$successions$names) && length(local$successions$names) &&
    is.matrix(local$successions$links) &&
    isTRUE(min(local$names$date, local$successions$date) >= .journal_date(builtin))
}

# The places a newer copy is looked for, in order: metacheck's summary in the
# online snapshots (see .db_snapshot_bases()), then QLever's copy of Wikidata
.journal_sources <- function() {
  c(lapply(.db_snapshot_bases(), \(u) list(kind = "snapshot", url = u)),
    list(list(kind = "qlever", url = .journal_qlever)))
}

# Looks for newer lists at most once a day (getOption("metacheck.journals.check"),
# in days; FALSE never) and keeps them at .journal_local_path(), as
# .rw_refresh() does. QLever is asked only when the copy in use is more than a
# week old (or with `force`): its queries take a minute and load a free
# service, and the names of journals change slowly.
.journal_refresh <- function(force = FALSE) {
  stamp <- file.path(tools::R_user_dir("metacheck", "data"), "journals_checked.txt")
  if (force) {
    .db_stamp(stamp)
  } else if (!.db_check_due(stamp, getOption("metacheck.journals.check", 1), .journals_check)) {
    return(invisible(NULL))
  }

  builtin <- .journal_builtin()
  local <- if (file.exists(.journal_local_path())) tryCatch(readRDS(.journal_local_path()), error = \(e) NULL)
  in_use <- if (.journal_usable(local, builtin)) local else builtin
  current <- if (force) NULL else in_use

  for (src in .journal_sources()) {
    got <- tryCatch(switch(src$kind,
      snapshot = .journal_from_snapshot(src$url, current),
      qlever = .journal_from_qlever(current)
    ), error = \(e) NULL)
    if (is.null(got)) next
    if (identical(got, "stale")) next
    if (identical(got, "current")) return(invisible("current"))
    if (!force && !isTRUE(.journal_date(got) >= .journal_date(in_use))) return(invisible("current"))
    saveRDS(got, .journal_local_path(), compress = "xz")
    return(invisible(got))
  }
  invisible(NULL)
}

# metacheck's daily summary in the online snapshots: databases/journals/
# journal_names.csv (`title`), journal_successions.csv (`item`, `name`) and
# journal_links.csv (`from`, `to`)
.journal_from_snapshot <- function(base, current) {
  snap <- .db_snapshot_entry(base, "journals", c("title", "item", "name", "from", "to"))
  if (is.null(snap)) return(NULL)
  entry <- snap$entry
  if (!is.null(current) && identical(current$sha256, entry$sha256_source)) return("current")
  if (Sys.Date() - snap$checked > 7) return("stale")
  date <- as.Date(entry$version %||% "", optional = TRUE)
  if (is.na(date)) return(NULL)
  read <- list()
  for (f in entry$files) {
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    if (is.null(f$path) || is.null(.db_fetch(paste0(base, "/", f$path), tmp))) return(NULL)
    if (!identical(unname(tools::md5sum(tmp)), f$md5)) return(NULL)
    read[[basename(f$path)]] <- as.data.frame(readr::read_csv(tmp, col_types = readr::cols(.default = "c"),
                                                             na = character(0), progress = FALSE))
  }
  titles <- read[["journal_names.csv"]]$title
  names <- read[["journal_successions.csv"]]
  links <- read[["journal_links.csv"]]
  if (!length(titles) || !all(c("item", "name") %in% names(names)) || !nrow(names) ||
      !all(c("from", "to") %in% names(links))) return(NULL)
  list(names = .journal_names_list(titles, date),
       successions = .journal_successions_list(names, links, date),
       source = entry$source, sha256 = entry$sha256_source)
}

# Wikidata through QLever, only when the copy in use is more than a week old
.journal_from_qlever <- function(current) {
  if (!is.null(current) && isTRUE(Sys.Date() - .journal_date(current) <= 7)) return("current")
  titles <- .journal_names_query()
  s <- .journal_successions_query()
  if (!length(titles) || !nrow(s$names)) return(NULL)
  list(names = .journal_names_list(titles, Sys.Date()),
       successions = .journal_successions_list(s$names, s$links, Sys.Date()),
       source = .journal_qlever, sha256 = NA_character_)
}
