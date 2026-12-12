.pps_cache <- new.env(parent = emptyenv())

# the CSV dump of the tortured phrases on the Fingerprints page of the
# Problematic Paper Screener (the page says "We invite publishers to screen
# their incoming manuscripts against this CSV dump of fingerprints"), and the
# weekly backup copy of it on GitHub, used when the Screener cannot be reached
.pps_tortured_urls <- c(
  pps = "https://dbrech.irit.fr/pls/apex/f?p=9999:5::IR%5Btortured%5D_CSV::::",
  backup = "https://raw.githubusercontent.com/scienceverse/problematic-paper-screener-backup/main/data/tortured.csv"
)

#' Tortured phrases from the Problematic Paper Screener
#'
#' The fingerprints of tortured phrases that the Problematic Paper Screener (PPS) searches for in the scientific literature. A tortured phrase is an odd replacement of an established term, such as "preparation data" for "training data", typically produced by software that rewrites text to hide plagiarism. metacheck does not include the list: the first time it is needed, it is downloaded from the PPS into `tools::R_user_dir("metacheck", "data")`, or, when the PPS cannot be reached, from a weekly backup copy on GitHub. Use `pps_date()` to find the date it was downloaded, and `pps_update()` to download the latest list.
#'
#' @format A data frame with 3 columns:
#' \describe{
#'   \item{fingerprint}{the search query of the PPS, in the syntax of the Dimensions database: phrases in double quotes, combined with AND, OR and NOT, and `"two words"~5` for words at most 5 positions apart}
#'   \item{expected}{the established term the tortured phrase replaces}
#'   \item{n_papers}{the number of papers in Dimensions that matched the fingerprint on the day of the download}
#' }
#' @source The Fingerprints page of the Problematic Paper Screener, \url{https://dbrech.irit.fr/pls/apex/f?p=9999:5::::::}, and its weekly backup, \url{https://github.com/scienceverse/problematic-paper-screener-backup}. Cabanac, G., Labbé, C., & Magazinov, A. (2022). The 'Problematic Paper Screener' automatically selects suspect publications for post-publication (re)assessment. \doi{10.48550/arXiv.2210.04895}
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
#' @returns the date the list of tortured phrases that `pps_tortured()` uses was downloaded from the Problematic Paper Screener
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
#' Downloads the list of tortured phrases from the Problematic Paper Screener (see `pps_tortured()`). This happens by itself the first time the list is needed; the screener adds phrases often, and you can use this function to download the newest list. When the Screener cannot be reached or does not send the list, the list is downloaded from its backup copy on GitHub (\url{https://github.com/scienceverse/problematic-paper-screener-backup}), which is updated every week. Fingerprints that metacheck cannot read are left out with a warning.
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
  # the Screener first, then its backup
  tortured <- NULL
  for (url in .pps_tortured_urls) {
    tortured <- .pps_download(url)
    if (!is.null(tortured)) break
  }
  if (is.null(tortured)) {
    stop("Could not download the tortured phrases from the Problematic Paper ",
         "Screener (https://dbrech.irit.fr/pls/apex/f?p=9999:5::::::) or from its ",
         "backup (https://github.com/scienceverse/problematic-paper-screener-backup)",
         call. = FALSE)
  }
  if (url != .pps_tortured_urls[["pps"]]) {
    message("The Problematic Paper Screener could not be reached; the list ",
            "was downloaded from its backup on GitHub")
  }
  attr(tortured, "date") <- Sys.Date()
  attr(tortured, "source") <- url

  dir <- tools::R_user_dir("metacheck", "data")
  dir.create(dir, FALSE, TRUE)
  path <- file.path(dir, "pps_tortured.Rds")
  saveRDS(tortured, path, compress = "xz")

  invisible(path)
}

# the list from one address, read by .pps_read_csv(); NULL when it cannot be
# downloaded or is not the list (a failed download is often an HTML page)
.pps_download <- function(url) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  resp <- tryCatch(
    .mc_request(url) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform(path = tmp),
    error = \(e) NULL
  )
  if (is.null(resp) || httr2::resp_status(resp) != 200) return(NULL)
  tryCatch(.pps_read_csv(tmp), error = \(e) NULL)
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
  path <- tools::R_user_dir("metacheck", "data") |>
    file.path("pps_tortured.Rds")
  if (!file.exists(path)) {
    message("Downloading the list of tortured phrases from the Problematic ",
            "Paper Screener (only the first time)")
    pps_update()
  }

  fi <- file.info(path)
  sig <- paste(path, format(as.numeric(fi$mtime), digits = 17), fi$size, sep = "|")
  if (identical(.pps_cache$sig, sig) && !is.null(.pps_cache$df)) {
    return(list(df = .pps_cache$df, terms = .pps_cache$terms))
  }

  df <- readRDS(path)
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
    t <- tryCatch(.pps_parse(df$fingerprint[[i]]), error = \(e) NULL)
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
