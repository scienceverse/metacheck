.pps_cache <- new.env(parent = emptyenv())
.pps_check <- new.env(parent = emptyenv())

# the CSV dump of the tortured phrases on the Fingerprints page of the
# Problematic Paper Screener (the page says "We invite publishers to screen
# their incoming manuscripts against this CSV dump of fingerprints")
.pps_tortured_url <- "https://dbrech.irit.fr/pls/apex/f?p=9999:5::IR%5Btortured%5D_CSV::::"

# The places the list is got from, in order: metacheck's daily copy of the
# Screener's lists in the online snapshots (databases/pps/, made by the
# snapshots' databases/publish.R; see .db_snapshot_bases()), then the Screener
# itself. The copy comes first: it answers at once, where the Screener, a
# small university server, takes about 8 seconds, and fewer requests reach it.
.pps_sources <- function() {
  c(lapply(.db_snapshot_bases(), \(u) list(kind = "snapshot", url = u)),
    list(list(kind = "screener", url = .pps_tortured_url)))
}

#' Tortured phrases from the Problematic Paper Screener
#'
#' The fingerprints of tortured phrases that the Problematic Paper Screener (PPS) searches for in the scientific literature. A tortured phrase is an odd replacement of an established term, such as "preparation data" for "training data", typically produced by software that rewrites text to hide plagiarism. metacheck does not include the list: the first time it is needed, it is downloaded into `tools::R_user_dir("metacheck", "data")` from metacheck's daily copy of the Screener's lists in its online snapshots (\url{https://github.com/scienceverse/snapshots}, at the European Open Science Cloud (EOSC) and then on GitHub), or, when that cannot be reached, from the PPS itself. After that, a newer list is looked for at most once a day (option `metacheck.pps.check`, in days; `FALSE` never looks); without a connection the list kept is used. Use `pps_date()` to find the date the list was got from the PPS, and `pps_update()` to get the latest list now.
#'
#' @format A data frame with 3 columns:
#' \describe{
#'   \item{fingerprint}{the search query of the PPS, in the syntax of the Dimensions database: phrases in double quotes, combined with AND, OR and NOT, and `"two words"~5` for words at most 5 positions apart}
#'   \item{expected}{the established term the tortured phrase replaces}
#'   \item{n_papers}{the number of papers in Dimensions that matched the fingerprint on the day of the download}
#' }
#' @source The Fingerprints page of the Problematic Paper Screener, \url{https://dbrech.irit.fr/pls/apex/f?p=9999:5::::::}, and metacheck's daily copy of it, \url{https://github.com/scienceverse/snapshots} (`databases/pps/`). Cabanac, G., Labbé, C., & Magazinov, A. (2022). The 'Problematic Paper Screener' automatically selects suspect publications for post-publication (re)assessment. \doi{10.48550/arXiv.2210.04895}
#'
#' @returns a data frame
#' @export
#'
#' @examples
#' \dontrun{
#' # downloads the list the first time
#' pps_tortured() |> head()
#' }
pps_tortured <- function() {
  .pps_index()$df
}

#' Get the date of the tortured phrases list
#'
#' @returns the date the list of tortured phrases that `pps_tortured()` uses was got from the Problematic Paper Screener (for metacheck's daily copy, the day on which the copy had last been found to be the Screener's current list when it was downloaded)
#' @export
#'
#' @examples
#' \dontrun{
#' # downloads the list the first time
#' pps_date()
#' }
pps_date <- function() {
  attr(pps_tortured(), "date")
}

#' Update the tortured phrases list
#'
#' Gets the newest list of tortured phrases (see `pps_tortured()`) now: from metacheck's daily copy of the Problematic Paper Screener's lists in its online snapshots (\url{https://github.com/scienceverse/snapshots}, at the European Open Science Cloud (EOSC) and then on GitHub), or, when that cannot be reached or is more than a week old, from the Screener itself. This happens by itself the first time the list is needed, and a newer list is looked for once a day. Fingerprints that metacheck cannot read are left out with a warning.
#'
#' @returns the path to the data frame (invisibly)
#' @export
#'
#' @examples
#' \dontrun{
#' # downloads the list into tools::R_user_dir("metacheck", "data")
#' pps_update()
#' }
pps_update <- function() {
  got <- .pps_refresh(force = TRUE)
  if (!is.data.frame(got)) {
    stop("Could not download the tortured phrases from metacheck's copy ",
         "(https://github.com/scienceverse/snapshots) or from the Problematic Paper ",
         "Screener (https://dbrech.irit.fr/pls/apex/f?p=9999:5::::::)",
         call. = FALSE)
  }
  invisible(.pps_local_path())
}

.pps_local_path <- function() {
  file.path(tools::R_user_dir("metacheck", "data"), "pps_tortured.Rds")
}

# Looks for a newer list at most once a day (getOption("metacheck.pps.check"),
# in days; FALSE never), as .rw_refresh() does, and keeps it at
# .pps_local_path(). With `force`, the daily limit is left out and the list got
# is kept even when it is the one in use. Gives the list kept (a data frame),
# "current" when the newest list is the one in use, or NULL when nothing was
# looked for or no source answered.
.pps_refresh <- function(force = FALSE) {
  stamp <- file.path(tools::R_user_dir("metacheck", "data"), "pps_checked.txt")
  if (force) {
    .db_stamp(stamp)
  } else if (!.db_check_due(stamp, getOption("metacheck.pps.check", 1), .pps_check)) {
    return(invisible(NULL))
  }
  current <- if (!force && file.exists(.pps_local_path())) tryCatch(readRDS(.pps_local_path()), error = \(e) NULL)
  for (src in .pps_sources()) {
    got <- tryCatch(switch(src$kind,
      snapshot = .pps_from_snapshot(src$url, current),
      screener = .pps_from_screener(src$url, current)
    ), error = \(e) NULL)
    if (is.null(got)) next
    if (identical(got, "stale")) next
    if (identical(got, "current")) return(invisible("current"))
    dir.create(dirname(.pps_local_path()), FALSE, TRUE)
    saveRDS(got, .pps_local_path(), compress = "xz")
    return(invisible(got))
  }
  invisible(NULL)
}

# metacheck's daily copy of the Screener's tortured phrases in the online
# snapshots (databases/pps/tortured.csv, the Screener's file as it sends it):
# the list, "current" when it is the list in use, "stale" when the daily job
# has not found it current for a week, or NULL
.pps_from_snapshot <- function(base, current) {
  manifest <- .db_fetch_json(paste0(base, "/databases/manifest.json"))
  entry <- manifest$databases$pps
  file <- Filter(\(f) identical(basename(f$path %||% ""), "tortured.csv"), entry$files)
  if (!length(file) || is.null(file[[1]]$md5)) return(NULL)
  file <- file[[1]]
  checked <- as.Date(substr(entry$checked_at %||% entry$prepared_at %||% "", 1, 10), optional = TRUE)
  if (is.na(checked)) return(NULL)
  if (Sys.Date() - checked > 7) return("stale")
  if (!is.null(current) && identical(attr(current, "source_md5"), file$md5)) return("current")
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  url <- paste0(base, "/", file$path)
  if (is.null(.db_fetch(url, tmp))) return(NULL)
  if (!identical(unname(tools::md5sum(tmp)), file$md5)) return(NULL)
  .pps_label(.pps_read_csv(tmp), checked, url, file$md5)
}

# The Screener itself (its file is about 0.5 MB, and it gives no checksum
# before the download)
.pps_from_screener <- function(url, current) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.db_fetch(url, tmp))) return(NULL)
  md5 <- unname(tools::md5sum(tmp))
  if (!is.null(current) && identical(attr(current, "source_md5"), md5)) return("current")
  .pps_label(.pps_read_csv(tmp), Sys.Date(), url, md5)
}

.pps_label <- function(df, date, source, md5) {
  attr(df, "date") <- date
  attr(df, "source") <- source
  attr(df, "source_md5") <- md5
  df
}

#' Read the CSV dump of the tortured phrases
#'
#' Checks that the file has the columns of the PPS dump (a failed download is
#' an HTML page, not the data), gives the columns short names, turns the
#' number of papers ("49,734") into a number, and leaves out fingerprints that
#' `.pps_parse()` cannot read, with a warning.
#'
#' @param path the path to the CSV file
#'
#' @returns a data frame with the columns fingerprint, expected and n_papers
#' @keywords internal
.pps_read_csv <- function(path) {
  cols <- c("Fingerprint - Tortured Phrase", "Expected Text", "Nb Retrieved Papers")
  raw <- tryCatch(
    utils::read.csv(path, check.names = FALSE, encoding = "UTF-8",
                    colClasses = "character"),
    error = \(e) data.frame()
  )
  if (!all(cols %in% names(raw)) || nrow(raw) == 0) {
    stop("The downloaded file is not the list of tortured phrases; try again later",
         call. = FALSE)
  }

  df <- data.frame(
    fingerprint = trimws(raw[[cols[1]]]),
    expected = trimws(raw[[cols[2]]]),
    n_papers = suppressWarnings(as.integer(gsub("[^0-9]", "", raw[[cols[3]]])))
  )
  df <- df[df$fingerprint != "", , drop = FALSE]

  ok <- vapply(df$fingerprint, \(q) {
    !inherits(tryCatch(.pps_parse(q), error = \(e) e), "error")
  }, logical(1), USE.NAMES = FALSE)
  if (any(!ok)) {
    warning("Left out ", sum(!ok), " fingerprint", ifelse(sum(!ok) == 1, "", "s"),
            " that metacheck cannot read: ",
            paste(df$fingerprint[!ok], collapse = "; "), call. = FALSE)
  }
  df <- df[ok, , drop = FALSE]
  rownames(df) <- NULL
  df
}

# the downloaded list, with the fingerprints split into terms (see
# .pps_parse()); kept until the file changes. metacheck does not include the
# list: the PPS invites everyone to screen against it, but gives no licence
# to pass it on, so it is downloaded the first time it is needed.
.pps_index <- function() {
  path <- .pps_local_path()
  if (!file.exists(path)) {
    message("Downloading the list of tortured phrases of the Problematic ",
            "Paper Screener (only the first time)")
    pps_update()
  } else {
    .pps_refresh()
  }

  fi <- file.info(path)
  sig <- paste(path, format(as.numeric(fi$mtime), digits = 17), fi$size, sep = "|")
  if (identical(.pps_cache$sig, sig) && !is.null(.pps_cache$df)) {
    return(list(df = .pps_cache$df, terms = .pps_cache$terms))
  }

  # a damaged file, such as after R was stopped while saving it, is got again
  df <- tryCatch(readRDS(path), error = \(e) NULL)
  if (is.null(df)) {
    pps_update()
    df <- readRDS(path)
  }
  cols <- c("fingerprint", "expected", "n_papers")
  if (!all(cols %in% names(df))) {
    stop("The list of tortured phrases in ", path,
         " is not complete; download it again with pps_update()", call. = FALSE)
  }

  # nine in ten fingerprints are one phrase in quotes, read here at once
  # (.pps_parse() one by one took 5 seconds for all of them)
  plain <- grepl('^"[^"]+"$', df$fingerprint)
  words <- .pps_term_words(gsub('"', "", gsub("\\", "", df$fingerprint[plain], fixed = TRUE), fixed = TRUE))
  ok <- vapply(words, \(w) any(grepl("[\\p{L}\\p{N}]", w, perl = TRUE)), logical(1))
  terms_plain <- data.frame(
    group = rep(1L, sum(ok)),
    term = vapply(words[ok], paste, character(1), collapse = " "),
    n_words = lengths(words[ok]),
    slop = rep(NA_integer_, sum(ok)),
    fp_id = which(plain)[ok]
  )
  # a fingerprint that cannot be read is skipped, not an error: a download
  # leaves these out already, this guards a list saved by other means
  terms_other <- lapply(which(!plain), \(i) {
    q <- df$fingerprint[[i]]
    # the one fingerprint with the ordinary word before the tortured phrase
    if (q == '"transient" AND "enduring state"') q <- '"enduring state" AND "transient"'
    t <- tryCatch(.pps_parse(q), error = \(e) NULL)
    if (!is.null(t) && nrow(t)) t$fp_id <- i
    t
  })
  terms <- do.call(rbind, c(list(terms_plain), terms_other))
  terms <- terms[order(terms$fp_id, terms$group), , drop = FALSE]
  rownames(terms) <- NULL

  .pps_cache$sig <- sig
  .pps_cache$df <- df
  .pps_cache$terms <- terms
  list(df = df, terms = terms)
}

#' Split text into words for matching fingerprints
#'
#' Lower case, split into words of letters and digits. Commas, slashes,
#' brackets, vertical bars and dashes with a space next to them (kept as "|")
#' are words of their own, because a phrase must not run across them
#' ("Material preparation, data collection" is not "preparation data"). A
#' hyphen or dash between two words is kept as "-" (see `.pps_match()`). Other
#' characters, such as spaces, quotation marks and full stops inside a
#' sentence, only separate words: "Pre-handling (PH)" becomes "pre", "-",
#' "handling", "(", "ph", ")".
#'
#' @param x a character vector
#'
#' @returns a list of character vectors
#' @keywords internal
.pps_words <- function(x) {
  dash <- "[\\-\u2010\u2011\u2012\u2013\u2014\u2015\u2212]"
  x <- tolower(x)
  # a dash with a space next to it separates parts of a sentence, as a comma
  x <- gsub(paste0("\\s+", dash, "+\\s*|\\s*", dash, "+\\s+"), " | ", x, perl = TRUE)
  x <- gsub(dash, "-", x, perl = TRUE)
  x <- gsub("\\[", "(", gsub("\\]", ")", x))
  x <- gsub("([,/()|-])", " \\1 ", x, perl = TRUE)
  words <- strsplit(x, "[^\\p{L}\\p{N},/()|-]+", perl = TRUE)
  lapply(words, \(w) w[nzchar(w)])
}

# the words of a term of a fingerprint: a hyphen between words counts as a
# space ("sign-to-noise" is the term "sign to noise")
.pps_term_words <- function(x) {
  lapply(.pps_words(x), \(w) w[w != "-"])
}

#' Split a PPS fingerprint into terms
#'
#' A fingerprint is a search query in the syntax of the Dimensions database:
#' phrases in double quotes or single words, joined by AND (also implied
#' between terms), OR inside brackets, and NOT; `"two words"~5` asks for the
#' words at most 5 positions apart. Each term gets a group: a paper matches
#' when it has at least one term of every group above 0 and no term of group
#' 0 (the NOT terms). Group 1 is the tortured phrase itself.
#'
#' @param query a fingerprint, e.g. `"surface highlights" NOT specular`
#'
#' @returns a data frame with the columns group, term (the words of the term,
#'   separated by a space), n_words and slop (NA for a phrase)
#' @keywords internal
.pps_parse <- function(query) {
  q <- gsub("[\u201C\u201D]", "\"", query)
  q <- gsub("\\", "", q, fixed = TRUE)
  tokens <- regmatches(q, gregexpr('"[^"]*"(~[0-9]+)?|[()]|[^\\s()"]+', q, perl = TRUE))[[1]]
  # nothing may be left over, such as a lone quotation mark
  rest <- gsub('"[^"]*"(~[0-9]+)?|[()]|[^\\s()"]+', "", q, perl = TRUE)
  if (grepl("\\S", rest, perl = TRUE)) stop("Cannot read the fingerprint ", query, call. = FALSE)

  group <- 0L
  in_brackets <- FALSE
  brackets_not <- FALSE
  next_not <- FALSE
  next_or <- FALSE
  rows <- list()
  for (tok in tokens) {
    if (tok == "AND") {
      if (in_brackets) stop("Cannot read AND inside brackets in ", query, call. = FALSE)
      next
    }
    if (tok == "OR") {
      if (!in_brackets) next_or <- TRUE
      next
    }
    if (tok == "NOT") {
      next_not <- TRUE
      next
    }
    if (tok == "(") {
      if (in_brackets) stop("Cannot read nested brackets in ", query, call. = FALSE)
      in_brackets <- TRUE
      brackets_not <- next_not
      next_not <- FALSE
      if (!brackets_not) group <- group + 1L
      next
    }
    if (tok == ")") {
      if (!in_brackets) stop("Unbalanced brackets in ", query, call. = FALSE)
      in_brackets <- FALSE
      next
    }

    slop <- NA_integer_
    if (grepl('~[0-9]+$', tok)) {
      slop <- as.integer(sub('^.*~', "", tok))
      tok <- sub('~[0-9]+$', "", tok)
    }
    words <- .pps_term_words(gsub('"', "", tok, fixed = TRUE))[[1]]
    if (!any(grepl("[\\p{L}\\p{N}]", words, perl = TRUE))) stop("Empty term in ", query, call. = FALSE)
    # "optimiz*" stands for every word that starts with "optimiz"
    if (length(words) == 1 && grepl('\\*"?$', tok)) words <- paste0(words, "*")

    if (in_brackets) {
      g <- if (brackets_not) 0L else group
    } else if (next_not) {
      g <- 0L
    } else if (next_or && group > 0L) {
      g <- group
    } else {
      group <- group + 1L
      g <- group
    }
    next_not <- FALSE
    next_or <- FALSE

    rows[[length(rows) + 1]] <- data.frame(
      group = g,
      term = paste(words, collapse = " "),
      n_words = length(words),
      slop = slop
    )
  }
  if (in_brackets) stop("Unbalanced brackets in ", query, call. = FALSE)
  if (group == 0L) stop("No term to search for in ", query, call. = FALSE)

  do.call(rbind, rows)
}

#' Find PPS fingerprints in sentences
#'
#' Phrases are matched as whole words within one sentence, in any letter
#' case; a phrase split over two sentences is not matched ("... sample
#' preparation. Data were ..." is not "preparation data"). Commas, slashes,
#' brackets, vertical bars and dashes with a space next to them must be the
#' same as in the phrase ("Material preparation, data collection" is not "preparation data").
#' A hyphen between two words of the phrase counts as a space ("sign-to-noise"
#' is "sign to noise"), but a phrase hyphenated to a word outside it is not
#' matched ("self-regulated learning" is not "regulated learning"). Words with
#' a slop (`~5`) must all be in one sentence, at most that many positions more
#' apart than the words of the phrase take up, in any order; punctuation is
#' not counted for these. The AND, OR and NOT of a fingerprint are applied to
#' the whole paper.
#'
#' @param sentences a data frame with the columns paper_id and text, one row
#'   per sentence (as `text_search()` returns)
#' @param terms the terms of the fingerprints, as `.pps_index()` returns
#'
#' @returns a data frame with one row per sentence that has the group 1 term
#'   of a matched fingerprint: the columns fp_id, term and row (the row of
#'   `sentences`)
#' @keywords internal
.pps_match <- function(sentences, terms) {
  none <- data.frame(fp_id = integer(0), term = character(0), row = integer(0))
  if (nrow(sentences) == 0 || is.null(terms) || nrow(terms) == 0) return(none)

  # a sentence of the text table can hold more than one sentence when the
  # text was extracted from a PDF, so a phrase cannot cross a full stop,
  # question mark, exclamation mark, colon or semicolon followed by a space
  parts <- strsplit(sentences$text, "(?<=[.!?;:])\\s+", perl = TRUE)
  part_row <- rep(seq_len(nrow(sentences)), lengths(parts))
  words <- .pps_words(unlist(parts, use.names = FALSE))
  paper_of_part <- sentences$paper_id[part_row]

  # what every paper needs, made once: the phrases by number of words, with
  # their first words (only runs of words that start with one are looked up),
  # and the number of groups of each fingerprint
  phr <- unique(terms[is.na(terms$slop), c("term", "n_words"), drop = FALSE])
  keys <- split(phr$term, phr$n_words)
  pos <- terms$group > 0
  lookup <- list(
    keys = keys,
    first = lapply(keys, \(x) unique(sub(" .*$", "", x))),
    starts = grep("^[^ ]+\\*$", phr$term, value = TRUE),
    n_groups = tapply(terms$group[pos], terms$fp_id[pos], \(g) length(unique(g)))
  )

  hits <- lapply(split(seq_along(words), paper_of_part), \(i) {
    .pps_match_paper(words[i], i, terms, part_row, lookup)
  })
  hits <- do.call(rbind, hits)
  if (is.null(hits) || nrow(hits) == 0) return(none)
  rownames(hits) <- NULL
  hits
}

#' Find a matched phrase as the text writes it
#'
#' `.pps_match()` gives the words of a term as the list has them, in lower
#' case ("ddos assault"); this finds the same words in the sentence, in any
#' letter case and with the punctuation between them, and returns them as the
#' sentence writes them ("DDoS assault"). Where the words are not next to each
#' other in the sentence (a term with `~5`), the term is returned with its
#' punctuation written as usual ("a ( b )" becomes "a (b)").
#'
#' @param term the terms, as `.pps_match()` returns them
#' @param text the sentences they were found in
#'
#' @returns a character vector
#' @keywords internal
.pps_as_written <- function(term, text) {
  vapply(seq_along(term), \(j) {
    as_listed <- term[[j]] |>
      gsub(pattern = " ([,)])", replacement = "\\1") |>
      gsub(pattern = "\\( ", replacement = "(") |>
      gsub(pattern = " / ", replacement = "/", fixed = TRUE)
    tok <- strsplit(term[[j]], " ", fixed = TRUE)[[1]]
    is_word <- grepl("[\\p{L}\\p{N}]", tok, perl = TRUE)
    w <- which(is_word)
    if (!length(w)) return(as_listed)
    # between two words: anything but a letter or digit, and only a comma,
    # slash, bracket or bar where the term has one there
    gaps <- vapply(seq_along(w)[-1], \(i) {
      if (w[i] - w[i - 1] > 1) "[^\\p{L}\\p{N}]+" else "[^\\p{L}\\p{N},/()\\[\\]|]+"
    }, character(1))
    pattern <- tok[w[1]]
    for (i in seq_along(gaps)) pattern <- paste0(pattern, gaps[i], tok[w[i + 1]])
    end <- if (tok[length(tok)] == ")") "(?:\\s*[)\\]])?" else ""
    pattern <- paste0("(?i)(?<![\\p{L}\\p{N}])", pattern, end, "(?![\\p{L}\\p{N}])")
    m <- regmatches(text[[j]], regexpr(pattern, text[[j]], perl = TRUE))
    if (length(m)) m else as_listed
  }, character(1))
}

# the matches of one paper: `words` are the words of its parts of sentences,
# `rows` the numbers of those parts, `part_row` the row of the table given to
# .pps_match() that each part comes from, and `lookup` what .pps_match() made
# from the terms
.pps_match_paper <- function(words, rows, terms, part_row, lookup) {
  tok <- unlist(words, use.names = FALSE)
  sid <- rep(rows, lengths(words))
  if (length(tok) == 0) return(NULL)

  # hyphens are taken out, but each word remembers whether it was hyphenated
  # to the word before it in the same sentence
  hy <- tok == "-"
  same <- c(FALSE, sid[-1] == sid[-length(sid)])
  joined <- c(FALSE, hy[-length(hy)]) & same
  tok <- tok[!hy]
  sid <- sid[!hy]
  joined <- joined[!hy]
  nt <- length(tok)
  if (nt == 0) return(NULL)

  # phrases: every run of n words within one sentence, looked up in the terms,
  # that is not hyphenated to the word before or after it
  found <- list()
  for (nn in names(lookup$keys)) {
    n <- as.integer(nn)
    if (n > nt) next
    start <- seq_len(nt - n + 1)
    start <- start[tok[start] %in% lookup$first[[nn]]]
    start <- start[sid[start] == sid[start + n - 1] & !joined[start]]
    after <- start + n
    hyph_after <- after <= nt & joined[pmin(after, nt)] & sid[pmin(after, nt)] == sid[start]
    start <- start[!hyph_after]
    if (!length(start)) next
    grams <- tok[start]
    if (n > 1) for (k in 1:(n - 1)) grams <- paste(grams, tok[start + k])
    hit <- grams %in% lookup$keys[[nn]]
    if (any(hit)) {
      found[[length(found) + 1]] <- data.frame(term = grams[hit], slop = NA_integer_,
                                               row = sid[start[hit]])
    }
  }

  # words that start with the letters before a "*" ("optimiz*")
  for (w in lookup$starts) {
    hit <- startsWith(tok, sub("*", "", w, fixed = TRUE))
    if (any(hit)) {
      found[[length(found) + 1]] <- data.frame(term = w, slop = NA_integer_, row = unique(sid[hit]))
    }
  }

  # words at most `slop` positions apart, in one sentence, counting words only
  punct <- c(",", "/", "(", ")", "|")
  wtok <- tok[!tok %in% punct]
  wsid <- sid[!tok %in% punct]
  prox <- unique(terms[!is.na(terms$slop), c("term", "n_words", "slop"), drop = FALSE])
  for (i in seq_len(nrow(prox))) {
    w <- strsplit(prox$term[[i]], " ", fixed = TRUE)[[1]]
    w <- w[!w %in% punct]
    if (!length(w) || !all(w %in% wtok)) next
    for (r in unique(wsid[wtok %in% w])) {
      st <- wtok[wsid == r]
      pos <- lapply(w, \(x) which(st == x))
      if (any(lengths(pos) == 0)) next
      combos <- as.matrix(expand.grid(pos))
      span <- apply(combos, 1, \(p) max(p) - min(p) + 1)
      if (min(span) <= length(w) + prox$slop[[i]]) {
        found[[length(found) + 1]] <- data.frame(term = prox$term[[i]], slop = prox$slop[[i]],
                                                 row = r)
      }
    }
  }
  if (!length(found)) return(NULL)
  found <- unique(do.call(rbind, found))

  # apply AND, OR and NOT to the paper
  key <- paste(terms$term, terms$slop)
  hit_terms <- terms[key %in% paste(found$term, found$slop), , drop = FALSE]
  if (!nrow(hit_terms)) return(NULL)
  n_groups <- lookup$n_groups
  pos <- hit_terms[hit_terms$group > 0, , drop = FALSE]
  got <- tapply(pos$group, pos$fp_id, \(g) length(unique(g)))
  matched <- names(got)[got == n_groups[names(got)]]
  excluded <- unique(hit_terms$fp_id[hit_terms$group == 0])
  matched <- setdiff(as.integer(matched), excluded)
  if (!length(matched)) return(NULL)

  # the sentences with the tortured phrase itself (group 1)
  g1 <- terms[terms$fp_id %in% matched & terms$group == 1, c("fp_id", "term", "slop"), drop = FALSE]
  out <- merge(g1, found, by = c("term", "slop"))
  out$row <- part_row[out$row]
  out <- unique(out[, c("fp_id", "term", "row"), drop = FALSE])
  out[order(out$row, out$fp_id), , drop = FALSE]
}
