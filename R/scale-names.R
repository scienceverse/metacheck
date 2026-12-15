# Names and kinds of scales
#
# Used by codebook_check after the sets of columns that are scales are
# chosen: a set without a name whose columns begin with an abbreviation the
# paper defines takes the name the paper gives it (.scale_names_from_text());
# a set whose answers are scored correct or incorrect is marked as such
# (.scale_items_scored_correct()).

# Words of a name that need not give a letter of its abbreviation (they
# still may): short joining words, words for the version of an instrument,
# and the words for the kind of instrument (the Center for Epidemiologic
# Studies Depression Scale is the CES-D).
.acronym_skip_words <- c("a", "an", "and", "at", "by", "for", "in", "of", "on",
                         "or", "the", "to", "with", "revised", "short", "form",
                         "version", "brief", "scale", "scales", "questionnaire",
                         "inventory", "index", "test", "measure", "survey",
                         "checklist", "schedule")
# A version ending of an abbreviation (AAQ-II, DASS-21, PHQ9, NEO-PI-R, BFI-SF):
# a number, with or without a separator, or after a separator a Roman number,
# R, S, SF or LF. Removed until none is left.
.acronym_version_re <- "([- ]([0-9]+|[IVX]+|R|S|SF|LF)|[0-9]+)$"

#' The abbreviations a text defines
#'
#' Finds each abbreviation written in brackets directly after a name ("Full
#' Name (ABC" or "Full Name [ABC", the bracket closed or followed by ; or ,),
#' or a name written in brackets directly after an abbreviation ("ABC (Full
#' Name)"). The name is the shortest run of words before the bracket (or the
#' first words inside it) whose first letters spell the abbreviation in order
#' (.acronym_long_form()). An abbreviation has at least two capitals; its
#' version ending (-II, -21, -R, -SF) is removed before its letters are
#' matched (.acronym_version_re).
#'
#' @param text the text, as a character vector (paragraphs or sentences)
#' @returns a data frame: abbreviation (as written), base (without its
#'   version ending, letters and digits only), name (the words of the text
#'   that define it)
#' @noRd
.text_acronym_definitions <- function(text) {
  none <- data.frame(abbreviation = character(), base = character(), name = character())
  text <- as.character(text)
  text <- text[!is.na(text) & nzchar(text)]
  if (!length(text)) return(none)
  text <- gsub("\\s+", " ", text)
  out <- list()
  add <- function(sf, words, from_end) {
    base <- sf
    repeat {
      b <- sub(.acronym_version_re, "", base)
      if (identical(b, base) || nchar(gsub("[^A-Za-z]", "", b)) < 2) break
      base <- b
    }
    base <- gsub("[^A-Za-z0-9]", "", base)
    if (nchar(gsub("[^A-Z]", "", base)) < 2 || nchar(base) > 10) return()
    nm <- .acronym_long_form(base, words, from_end)
    if (!is.na(nm)) out[[length(out) + 1L]] <<- data.frame(abbreviation = sf, base = base, name = nm)
  }
  sf_re <- "[A-Za-z][A-Za-z0-9]*(?:[- ][A-Za-z0-9]+){0,2}"
  # a name, then the abbreviation in brackets
  m <- gregexpr(paste0("[(\\[]\\s*(", sf_re, ")\\s*[;,)\\]]"), text, perl = TRUE)
  for (i in seq_along(text)) {
    st <- attr(m[[i]], "capture.start")
    if (m[[i]][1] < 0) next
    ln <- attr(m[[i]], "capture.length")
    for (k in seq_len(nrow(st))) {
      sf <- substr(text[i], st[k, 1], st[k, 1] + ln[k, 1] - 1)
      before <- substr(text[i], 1, m[[i]][k] - 1)
      # the words of the same clause: after the last full stop, colon,
      # semicolon or bracket
      before <- sub("^.*[.;:()\\[\\]]\\s", "", before, perl = TRUE)
      add(sf, before, TRUE)
    }
  }
  # an abbreviation, then the name in brackets
  m <- gregexpr("\\b([A-Z][A-Za-z0-9]*(?:-[A-Za-z0-9]+){0,2})\\s*[(\\[]([^()\\[\\];,]+)[;,)\\]]", text, perl = TRUE)
  for (i in seq_along(text)) {
    if (m[[i]][1] < 0) next
    st <- attr(m[[i]], "capture.start")
    ln <- attr(m[[i]], "capture.length")
    for (k in seq_len(nrow(st))) {
      sf <- substr(text[i], st[k, 1], st[k, 1] + ln[k, 1] - 1)
      inside <- substr(text[i], st[k, 2], st[k, 2] + ln[k, 2] - 1)
      add(sf, inside, FALSE)
    }
  }
  if (!length(out)) return(none)
  res <- do.call(rbind, out)
  res[!duplicated(res), , drop = FALSE]
}

#' The name an abbreviation stands for, in the words around it
#'
#' Looks for the shortest run of words that ends at the last word (when
#' `from_end`, the words before the bracket) or starts at the first word
#' (the words inside the bracket), whose words give the letters of the
#' abbreviation in order: each word its first letter and, after it, any
#' further letters of the word in order (MoCA: Montreal Cognitive
#' Assessment). Short joining words and version words
#' (.acronym_skip_words, numbers, Roman numbers) may give no letter; every
#' other word gives at least its first letter. The run starts with a word
#' that gives the first letter. At most as many words as the abbreviation
#' has letters, plus 5, are looked at.
#'
#' @param base the abbreviation without its version ending
#' @param words the text before the bracket, or inside it
#' @param from_end whether the run ends at the last word
#' @returns the words of the text that form the name, or NA
#' @noRd
.acronym_long_form <- function(base, words, from_end = TRUE) {
  letters <- strsplit(tolower(base), "")[[1]]
  # the words with the text between them, so the name keeps its own spelling
  pieces <- regmatches(words, gregexpr("[A-Za-z0-9\u00C0-\u024F']+", words))[[1]]
  if (!length(pieces)) return(NA_character_)
  pos <- gregexpr("[A-Za-z0-9\u00C0-\u024F']+", words)[[1]]
  n_max <- length(letters) + 5L
  idx <- if (from_end) rev(utils::tail(seq_along(pieces), n_max)) else utils::head(seq_along(pieces), n_max)
  w <- tolower(pieces)
  skippable <- w %in% .acronym_skip_words | grepl("^([0-9]+|[ivx]+)$", w)
  fits <- function(ws) {
    sk <- skippable[ws]
    f <- function(li, wi) {
      if (wi > length(ws)) return(li > length(letters))
      wd <- w[ws[wi]]
      if (sk[wi] && f(li, wi + 1L)) return(TRUE)
      if (li > length(letters) || substr(wd, 1, 1) != letters[li]) return(FALSE)
      if (f(li + 1L, wi + 1L)) return(TRUE)
      rest <- substring(wd, 2); at <- 0L; lj <- li + 1L
      while (lj <= length(letters)) {
        p <- regexpr(letters[lj], substring(rest, at + 1L), fixed = TRUE)
        if (p < 0) break
        at <- at + as.integer(p)
        if (f(lj + 1L, wi + 1L)) return(TRUE)
        lj <- lj + 1L
      }
      FALSE
    }
    f(1L, 1L)
  }
  for (k in seq_along(idx)) {
    ws <- sort(idx[seq_len(k)])
    first <- ws[1]
    if (skippable[first] || substr(w[first], 1, 1) != letters[1]) next
    if (fits(ws)) {
      from <- pos[min(ws)]
      to <- pos[max(ws)] + attr(pos, "match.length")[max(ws)] - 1L
      return(trimws(substr(words, from, to)))
    }
  }
  NA_character_
}

#' A scale's name without its version words, numbers and punctuation
#'
#' Two names the paper gives one abbreviation are the same name when these
#' are equal ("Short Form of the X", "X": yes; "X Scale", "X": yes; "X
#' Scale", "Y Scale": no).
#'
#' @param x names
#' @returns the names in small letters, without the words revised, short,
#'   form, version and brief, the words for the kind of instrument (scale,
#'   questionnaire, inventory, index, test, measure, survey, checklist,
#'   schedule), numbers, Roman numerals and punctuation
#' @noRd
.acronym_bare_name <- function(x) {
  drop <- c("revised", "short", "form", "version", "brief", "scale", "scales", "questionnaire",
            "inventory", "index", "test", "measure", "survey", "checklist", "schedule")
  trimws(gsub("\\s+", " ", gsub(paste0("(?i)\\b(", paste(drop, collapse = "|"),
    "|[0-9]+|[ivx]+)\\b|[^A-Za-z0-9 ]"), " ", tolower(x), perl = TRUE)))
}

#' The name the paper gives an abbreviation, from its definitions
#'
#' @param names the names the paper defines one abbreviation with
#' @returns NA when they are different names (.acronym_bare_name()); else
#'   the fullest form the paper gives (the longest; "Situational Pathogen
#'   Avoidance Scale" rather than "Situational Pathogen Avoidance")
#' @noRd
.acronym_pick_name <- function(names) {
  names <- names[!is.na(names) & nzchar(names)]
  if (!length(names) || length(unique(.acronym_bare_name(names))) > 1) return(NA_character_)
  names[which.max(nchar(names))]
}

#' The full name the paper gives an abbreviation
#'
#' When `name`, before a colon (the subscale after it is kept), is only an
#' abbreviation the paper defines (.text_acronym_definitions(); compared in
#' small letters without punctuation, with or without its version ending),
#' the paper's full name of it; when the paper gives it different names
#' (apart from their version words, .acronym_bare_name()), or does not
#' define it, `name` as it is.
#'
#' @param name a scale's name ("FFMQ", "PCL-5: Intrusion")
#' @param defs .text_acronym_definitions() of the paper's text
#' @returns the name, with the abbreviation replaced by its full name
#' @noRd
.acronym_expand_name <- function(name, defs) {
  if (is.null(defs) || !nrow(defs) || is.na(name) || !nzchar(name)) return(name)
  head <- sub(":.*$", "", name)
  rest <- substring(name, nchar(head) + 1L)
  key <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  k <- key(head)
  hit <- nzchar(k) & (key(defs$abbreviation) == k | key(defs$base) == k)
  full <- if (any(hit)) .acronym_pick_name(defs$name[hit]) else NA_character_
  if (is.na(full)) name else paste0(full, rest)
}

#' The parts of a column name that can be an abbreviation
#'
#' At the start of the name: its first letters, these cut where a small
#' letter is followed by a capital (dassStress), and its first two parts
#' joined (CES.D_1: cesd). Later in the name: each part after the first,
#' unless the first part has two or more capitals (AGQ2_PAG): the name then
#' begins with an abbreviation of its own, and a later part is a code of a
#' subscale or item, not the instrument's. The name is split into parts at anything but letters and digits and where
#' a small letter is followed by a capital; the item number at the end of a
#' part is removed (MFC1: mfc), and parts with fewer than 2 letters are
#' left out (T0, but CES.D still joins).
#'
#' @param col one column name
#' @returns a list: start and later, each a character vector of parts in
#'   small letters
#' @noRd
.column_name_parts <- function(col) {
  a <- sub("^([A-Za-z]*).*$", "\\1", col)
  b <- sub("^([A-Z]+(?=[A-Z][a-z])|[A-Z]+(?![a-z])|[A-Za-z][a-z]*).*$", "\\1", a, perl = TRUE)
  p <- strsplit(gsub("([a-z])([A-Z])", "\\1_\\2", col), "[^A-Za-z0-9]+")[[1]]
  p <- sub("[0-9]+$", "", p[nzchar(p)])
  p <- p[nzchar(p)]
  own_abbreviation <- length(p) && nchar(gsub("[^A-Z]", "", p[1])) >= 2
  p <- tolower(p)
  two <- if (length(p) >= 2) paste0(p[1], p[2]) else character(0)
  later <- if (own_abbreviation) character(0) else p[-1]
  list(start = unique(c(tolower(a), tolower(b), two)),
       later = unique(later[nchar(gsub("[^a-z]", "", later)) >= 2]))
}

#' Is a word an abbreviation written as parts joined by dashes?
#'
#' TABS-R, QIDS-SR16, MDS-UPDRS, SCOPA-AUT: every part capitals and digits,
#' the first part with at least two capitals, and at least two parts with
#' letters; not when all parts with letters have the same letters, which is
#' a range of items (SDR2-SDR4).
#'
#' @param x words, as a character vector
#' @returns TRUE or FALSE for each
#' @noRd
.is_dash_abbreviation <- function(x) {
  vapply(strsplit(as.character(x), "-"), function(p) {
    lt <- gsub("[0-9]", "", p)
    length(p) >= 2 && all(grepl("^[A-Z0-9]+$", p)) && sum(nzchar(lt)) >= 2 &&
      nchar(lt[1]) >= 2 && length(unique(lt[nzchar(lt)])) > 1
  }, logical(1))
}

#' The abbreviations a text writes as parts joined by dashes
#'
#' An abbreviation of parts joined by dashes (.is_dash_abbreviation(): TABS-R,
#' QIDS-SR16, MDS-UPDRS, SCOPA-AUT, not COVID-19 or SDR2-SDR4). A column can hold it
#' by a part of it with 3 or more letters (its digits removed: scopa, updrs)
#' or by the letters of all its parts joined (qidssr). Its name is the name
#' the paper defines (.text_acronym_definitions(), .acronym_pick_name()) for
#' the whole abbreviation or, when the whole is not defined, for one of its
#' parts of 3 or more letters (QIDS-SR16: the name of QIDS); without a
#' definition, the abbreviation as written. Tested on the labelled scales of
#' 549 data files that the paper rule left without a name (#850): 18 named,
#' 14 rightly, 3 by another version of the same instrument.
#'
#' @param text the text, as a character vector
#' @param defs .text_acronym_definitions() of the same text
#' @returns a list with one entry per abbreviation, most often written
#'   first: token (as written), keys (small letters), name (NA when the paper
#'   defines it with different names), defined (TRUE when the paper defines
#'   it or a part)
#' @noRd
.text_dash_abbreviations <- function(text, defs = .text_acronym_definitions(text)) {
  text <- as.character(text)
  text <- text[!is.na(text) & nzchar(text)]
  if (!length(text)) return(list())
  tk <- unlist(regmatches(text, gregexpr(
    "(?<![A-Za-z0-9-])[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)+(?![A-Za-z0-9-])", text, perl = TRUE)))
  if (!length(tk)) return(list())
  tk <- names(sort(table(tk), decreasing = TRUE))
  keep <- .is_dash_abbreviation(tk)
  dbase <- tolower(defs$base)
  dwhole <- tolower(gsub("[^A-Za-z]", "", defs$abbreviation))
  lapply(tk[keep], function(t) {
    p <- tolower(gsub("[0-9]", "", strsplit(t, "-")[[1]]))
    joined <- paste(p, collapse = "")
    long <- p[nchar(p) >= 3]
    hit <- dbase == joined | dwhole == joined
    if (!any(hit)) hit <- dbase %in% long
    # defined with different names: no name
    nm <- if (any(hit)) .acronym_pick_name(defs$name[hit]) else t
    list(token = t, keys = unique(c(joined, long)), defined = any(hit), name = nm)
  })
}

#' Name the scales from the abbreviations the paper defines
#'
#' A set of columns without a name takes the name the paper gives the
#' abbreviation its columns hold (.text_acronym_definitions()); more than
#' half of a set's columns must hold it. A column holds the abbreviation
#' when one of its parts (.column_name_parts()), in any case, is the
#' abbreviation without its version ending, or the letters of the whole
#' abbreviation (AAQII, CESD for CES-D): a part at the start of the name
#' (also two parts joined: CES.D_1), or, for an abbreviation of 3 or more
#' letters, a later part (T0_pgsi_tolerance, cognpre_MFC1; a later part of
#' 2 letters is too often something else: an abbreviation the paper defines
#' as standard deviations or artificial intelligence). When the paper
#' defines the abbreviation with different names (apart from their version
#' words and the word for the kind of instrument, .acronym_bare_name()), the
#' set is not named; else it takes the fullest form the paper gives
#' (.acronym_pick_name()). A set the definitions do not name may hold an
#' abbreviation the paper writes as parts joined by dashes
#' (.text_dash_abbreviations(): QIDS-SR16 by t1_qidssr16_1, SCOPA-AUT by
#' scopa_gi); it takes that abbreviation's name, when all the ones it holds
#' give the same name, without a subscale. When the names' common start
#' goes on after the abbreviation with English words (bfas_compassion_01,
#' DASS_Stress_1), these are the subscale, added after a colon ("Big Five
#' Aspect Scales: Compassion"; .column_name_words()). A set named before is not
#' changed, and which sets are scales is not changed.
#'
#' @param groups the chosen sets (source_file, columns, scale, confidence,
#'   scale_source)
#' @param columns_df data_check's table (source_file, paper_id), to find
#'   each file's paper
#' @param paper the paper or paperlist
#' @returns `groups`, with scale, confidence ("high") and scale_source
#'   ("manuscript") filled in for the sets named
#' @noRd
.scale_names_from_text <- function(groups, columns_df = NULL, paper = NULL) {
  if (is.null(groups) || !nrow(groups) || is.null(paper)) return(groups)
  for (k in c("scale", "confidence", "scale_source"))
    if (!k %in% names(groups)) groups[[k]] <- NA_character_
  pid_of <- if (!is.null(columns_df) && all(c("source_file", "paper_id") %in% names(columns_df)))
    stats::setNames(as.character(columns_df$paper_id), columns_df$source_file) else character(0)
  defs_cache <- list()
  defs_for <- function(file) {
    pid <- unname(pid_of[file])
    key <- if (length(pid) && !is.na(pid)) pid else "(no paper id)"
    if (!is.null(defs_cache[[key]])) return(defs_cache[[key]])
    p <- if (.is_paper(paper)) paper else if (.is_paper_list(paper) && length(pid) && !is.na(pid) &&
                                              pid %in% names(paper)) paper[[pid]] else NULL
    txt <- if (.is_paper(p) && !is.null(p$text) && nrow(p$text)) as.character(p$text$text) else character(0)
    defs <- .text_acronym_definitions(txt)
    defs_cache[[key]] <<- list(defs = defs, dash = .text_dash_abbreviations(txt, defs))
    defs_cache[[key]]
  }
  for (i in seq_len(nrow(groups))) {
    if (!is.na(groups$scale[i]) && nzchar(groups$scale[i])) next
    paper_abbr <- defs_for(groups$source_file[i])
    defs <- paper_abbr$defs
    if (!nrow(defs) && !length(paper_abbr$dash)) next
    cols <- as.character(groups$columns[[i]])
    parts <- lapply(cols, .column_name_parts)
    holds <- function(keys) {
      keys_later <- keys[nchar(gsub("[^a-z]", "", keys)) >= 3]
      mean(vapply(parts, function(p) any(keys %in% p$start) || any(keys_later %in% p$later),
                  logical(1))) > .5
    }
    whole <- tolower(gsub("[^A-Za-z]", "", defs$abbreviation))
    hit <- vapply(seq_len(nrow(defs)), function(j) holds(unique(c(tolower(defs$base[j]), whole[j]))),
                  logical(1))
    name <- if (any(hit)) .acronym_pick_name(defs$name[hit]) else NA_character_
    if (is.na(name)) {
      # an abbreviation written as parts joined by dashes (TABS-R,
      # QIDS-SR16), named without a subscale
      dash <- Filter(function(t) !is.na(t$name) && holds(t$keys), paper_abbr$dash)
      if (!length(dash)) next
      nms <- vapply(dash, function(t) t$name, "")
      if (length(unique(.acronym_bare_name(nms))) > 1) next
      groups$scale[i] <- nms[1]
      groups$confidence[i] <- "high"
      groups$scale_source[i] <- "manuscript"
      next
    }
    # the subscale: the words of the names' common start after the
    # abbreviation (bfas_compassion_01 ... : Compassion)
    keys <- unique(c(tolower(defs$base[hit]), whole[hit]))
    stem <- .common_start(cols)
    key <- keys[startsWith(tolower(stem), keys)]
    after <- if (length(key)) substring(stem, max(nchar(key)) + 1L) else {
      m <- regexpr(paste0("(?<![a-z])(", paste(keys, collapse = "|"), ")(?![a-z])"), tolower(stem), perl = TRUE)
      if (m > 0) substring(stem, m + attr(m, "match.length")) else ""
    }
    if (nzchar(after)) {
      sub_words <- .column_name_words(after)
      if (length(sub_words)) name <- paste0(name, ": ", paste(sub_words, collapse = " "))
    }
    groups$scale[i] <- name
    groups$confidence[i] <- "high"
    groups$scale_source[i] <- "manuscript"
  }
  groups
}

#' Are a scale's items answers scored correct (1) or incorrect (0)?
#'
#' A knowledge test or task scored per answer, rather than ratings. Every
#' item holds only the values 0 and 1 (data_check's min and max), and either
#' more than half of the items' names have a part that begins with "acc" or
#' "corr" (POLKNOW_Q7_corr, acc_3, isCorrect; parts are split at anything
#' but letters and where a small letter is followed by a capital), or the
#' codebook's labels, questions or value labels of an item say correct,
#' incorrect, right or wrong.
#'
#' @param cols the scale's columns
#' @param source_file their data file
#' @param columns_df data_check's table (source_file, column_name, min, max)
#' @param labels_df codebook_check's table (label, question, value_labels)
#' @returns TRUE or FALSE
#' @noRd
.scale_items_scored_correct <- function(cols, source_file, columns_df, labels_df = NULL) {
  if (length(cols) < 2 || is.null(columns_df) || !nrow(columns_df) ||
      !all(c("source_file", "column_name", "min", "max") %in% names(columns_df))) return(FALSE)
  i <- match(paste(source_file, cols, sep = "\x01"),
             paste(columns_df$source_file, columns_df$column_name, sep = "\x01"))
  if (anyNA(i)) return(FALSE)
  mn <- suppressWarnings(as.numeric(columns_df$min[i]))
  mx <- suppressWarnings(as.numeric(columns_df$max[i]))
  if (anyNA(mn) || anyNA(mx) || any(mn < 0) || any(mx > 1) || !any(mx == 1)) return(FALSE)
  parts <- strsplit(tolower(gsub("([a-z])([A-Z])", "\\1_\\2", cols)), "[^a-z]+")
  by_name <- mean(vapply(parts, function(p) any(grepl("^(acc|corr)", p)), logical(1))) > .5
  if (by_name) return(TRUE)
  if (is.null(labels_df) || !nrow(labels_df) ||
      !all(c("source_file", "column_name") %in% names(labels_df))) return(FALSE)
  j <- match(paste(source_file, cols, sep = "\x01"),
             paste(labels_df$source_file, labels_df$column_name, sep = "\x01"))
  j <- j[!is.na(j)]
  txt <- unlist(lapply(intersect(c("label", "question", "value_labels"), names(labels_df)),
                       function(k) as.character(labels_df[[k]][j])))
  any(grepl("\\b(correct|incorrect|right|wrong)\\b", txt[!is.na(txt)], ignore.case = TRUE))
}

# Words of a column name that say nothing of what the items measure.
.column_name_generic_words <- c("item", "items", "q", "question", "questions", "quest",
  "var", "variable", "response", "responses", "resp", "answer", "answers", "ans",
  "rating", "ratings", "rate", "score", "scores", "scale", "scales", "trial", "trials",
  "block", "part", "page", "sec", "section", "time", "wave", "pre", "post", "col",
  "column", "value", "values", "choice", "choices", "data", "survey", "test", "task")

#' The words of the start of a column name, as a name
#'
#' Splits at anything but letters and where a small letter is followed by a
#' capital, and drops the words that say nothing of what is measured
#' (.column_name_generic_words). The words left are returned with a capital
#' first letter (words in capitals kept) when every one has at least 3
#' letters and is a word of the English dictionary (written in small
#' letters, hunspell's en_US), at least one has 4 or more, and not all are
#' capitals only; else, or without the hunspell package, none.
#'
#' @param stem the start of the column names
#' @returns a character vector of words, possibly empty
#' @noRd
.column_name_words <- function(stem) {
  if (!length(stem) || is.na(stem) || !nzchar(stem) || !requireNamespace("hunspell", quietly = TRUE))
    return(character(0))
  w <- strsplit(gsub("([a-z])([A-Z])", "\\1_\\2", stem), "[^A-Za-z]+")[[1]]
  w <- w[nzchar(w) & !tolower(w) %in% .column_name_generic_words]
  if (!length(w) || !any(nchar(w) >= 4) || any(nchar(w) < 3) || all(w == toupper(w)) ||
      !all(hunspell::hunspell_check(tolower(w), dict = hunspell::dictionary("en_US"))))
    return(character(0))
  ifelse(w == toupper(w), w, paste0(toupper(substr(w, 1, 1)), tolower(substring(w, 2))))
}

#' Name the scales from the words of their column names
#'
#' A set of columns without a name, whose names all begin with the same
#' words (National_Identification_1, National_Identification_2), takes those
#' words as its name ("National Identification"), recorded as named from the
#' column names: the name of what the items measure, not of an instrument,
#' and not checked against the paper. The words are the common start of the
#' names (.common_start()), split at anything but letters and where a small
#' letter is followed by a capital; words that say nothing of what is
#' measured (.column_name_generic_words) are dropped. Every word left must
#' have at least 3 letters and be a word of the English dictionary (written
#' in small letters, hunspell's en_US: an abbreviation such as lwai, sdos or
#' auth is not a name), at least one must have 4 or more, and not all may
#' be capitals only. Without the hunspell package no set is named this way.
#'
#' @param groups the chosen sets (columns, scale, confidence, scale_source)
#' @returns `groups`, with scale, confidence ("low") and scale_source
#'   ("column_names") filled in for the sets named
#' @noRd
.scale_names_from_columns <- function(groups) {
  if (is.null(groups) || !nrow(groups) || !requireNamespace("hunspell", quietly = TRUE))
    return(groups)
  for (k in c("scale", "confidence", "scale_source"))
    if (!k %in% names(groups)) groups[[k]] <- NA_character_
  for (i in seq_len(nrow(groups))) {
    if (!is.na(groups$scale[i]) && nzchar(groups$scale[i])) next
    w <- .column_name_words(.common_start(as.character(groups$columns[[i]])))
    if (!length(w)) next
    groups$scale[i] <- paste(w, collapse = " ")
    groups$confidence[i] <- "low"
    groups$scale_source[i] <- "column_names"
  }
  groups
}

#' Name the scales with the language model
#'
#' One request per data file: the file's chosen sets, each with its column
#' names (at most 15), the range of its answers and the wording of at most 5
#' of its items (the codebook's label or question), and the paper's
#' sentences that describe instruments or mention the sets' abbreviations
#' (.scale_description_sentences(), .scale_prefix_sentences(); at most 80).
#' For each set the model gives the instrument's name as the paper gives it
#' (and the subscale, when the set is one), else a short name of what the
#' items measure; and where the name came from (the paper, the item wording,
#' the column names).
#'
#' A name from the paper is recorded as named from the manuscript, another
#' as generated by the model (self_generated). A name the model says is from
#' the paper must be in the text it was sent (apart from case, punctuation
#' and an abbreviation in brackets after it), else it was made up and is
#' dropped; a subscale's name is added only when it is in that text too. A
#' name with an underscore, or holding one of the set's column names with a
#' number, is a column name and not a name of what is measured, and is
#' dropped (so is such a subscale). A name that is only an abbreviation the
#' paper defines takes the paper's full name (.acronym_expand_name()), and
#' is then recorded as named from the manuscript. A set named from the
#' paper's abbreviations or metacheck's list of instruments keeps its name; a
#' name taken from the column words (.scale_names_from_columns()) is
#' replaced, and a name from the paper that names a topic
#' (.scale_name_is_topic()) only by a name from the paper that names an
#' instrument. Which sets are scales is not changed, nor whether their items
#' are scored correct or incorrect (.scale_items_scored_correct() decides
#' that from the column names and the codebook).
#'
#' @param groups the chosen sets (source_file, columns, prefix, scale,
#'   confidence, scale_source)
#' @param columns_df data_check's table (source_file, column_name, min,
#'   max, paper_id)
#' @param labels_df codebook_check's table (label, question)
#' @param paper the paper or paperlist
#' @param model,params passed to llm()
#' @param max_calls at most this many requests
#' @returns `groups`, with scale, confidence and scale_source filled in, and
#'   the attribute "llm_answers": per data file, the request sent and the
#'   model's answers
#' @noRd
.scale_names_llm <- function(groups, columns_df, labels_df, paper, model = llm_model(),
                             params = list(), max_calls = 40L) {
  if (is.null(groups) || !nrow(groups) || !llm_use()) return(groups)
  for (k in c("scale", "confidence", "scale_source"))
    if (!k %in% names(groups)) groups[[k]] <- NA_character_
  cdf <- columns_df %||% data.frame()
  ldf <- labels_df %||% data.frame()
  ckey <- if (nrow(cdf)) paste(cdf$source_file, cdf$column_name, sep = "\x01") else character(0)
  lkey <- if (nrow(ldf) && all(c("source_file", "column_name") %in% names(ldf)))
    paste(ldf$source_file, ldf$column_name, sep = "\x01") else character(0)
  lcol <- function(x, i) if (x %in% names(ldf)) as.character(ldf[[x]][i]) else rep(NA_character_, length(i))
  pid_of <- if (all(c("source_file", "paper_id") %in% names(cdf)))
    stats::setNames(as.character(cdf$paper_id), cdf$source_file) else character(0)
  paper_for <- function(file) {
    pid <- unname(pid_of[file])
    if (.is_paper(paper)) return(paper)
    if (.is_paper_list(paper) && length(pid) && !is.na(pid) && pid %in% names(paper)) paper[[pid]] else NULL
  }
  fixed <- c("manuscript", "dictionary", "matched", "task_matched")
  todo <- which(is.na(groups$scale) | !nzchar(groups$scale) | !groups$scale_source %in% fixed)
  if (!length(todo)) return(groups)

  type_spec <- ellmer::type_object(
    sets = ellmer::type_array(ellmer::type_object(
      id = ellmer::type_string("The set's id, exactly as given (S1, S2, ...)."),
      name = ellmer::type_string(paste(
        "The instrument's full name as the paper or the item wording gives it; else a short",
        "name of what the items measure, made only of whole words in the item wording or",
        "the column names. Empty when neither gives one.")),
      subscale = ellmer::type_string("When the set is one subscale of the instrument, the subscale's name; else empty."),
      named_in = ellmer::type_enum(c("paper", "item wording", "column names", "none"),
                                   "Where the name comes from."),
      confidence = ellmer::type_enum(c("high", "medium", "low"), "How sure the name is."))))
  prompt <- paste(
    "Each set is a group of columns of a shared data file that together form one",
    "questionnaire scale or test, as found by a program. You get each set's column",
    "names, the range of its answers and, when a codebook gives it, the wording of",
    "some items, and sentences from the paper that describe the study's measures.",
    "For EACH set give the instrument it is, by its full name as the paper gives",
    "it, matching the set to the paper's description by its abbreviation, its",
    "number of items, its answer range and its item wording. Never expand an",
    "abbreviation yourself: an abbreviation stands for a name only when the paper",
    "or the item wording says so. When the paper does not name the set, give a",
    "short name of what the items measure from the item wording, or else from the",
    "whole words in the column names, and say where it came from in named_in;",
    "when neither gives one, leave the name empty and set named_in to none. An",
    "author-year citation is not a name, and neither is a column name. Return one",
    "entry per set, with the short values asked for in named_in and confidence.")

  n_calls <- 0L
  answers <- list()
  defs_cache <- list()
  # a column name, not a name of what is measured: with an underscore, or
  # holding one of the set's column names that has a number (P_1, lit_)
  column_like <- function(x, cols) {
    tok <- strsplit(tolower(x), "[,;:/ ]+")[[1]]
    grepl("_", x, fixed = TRUE) || any(tok %in% tolower(cols[grepl("[0-9]", cols)]))
  }
  for (f in unique(groups$source_file[todo])) {
    if (n_calls >= max_calls) break
    rows <- todo[groups$source_file[todo] == f]
    ids <- paste0("S", seq_along(rows))
    desc <- vapply(seq_along(rows), function(k) {
      cols <- as.character(groups$columns[[rows[k]]])
      i <- match(paste(f, cols, sep = "\x01"), ckey)
      mn <- suppressWarnings(min(as.numeric(cdf$min[i]), na.rm = TRUE))
      mx <- suppressWarnings(max(as.numeric(cdf$max[i]), na.rm = TRUE))
      j <- match(paste(f, cols, sep = "\x01"), lkey)
      w <- ifelse(!is.na(lcol("label", j)) & nzchar(lcol("label", j)), lcol("label", j), lcol("question", j))
      w <- unique(substr(w[!is.na(w) & nzchar(w)], 1, 150))
      sprintf("- %s: %d columns: %s%s; answers %s%s", ids[k], length(cols),
              paste(utils::head(cols, 15), collapse = ", "), if (length(cols) > 15) ", ..." else "",
              if (is.finite(mn) && is.finite(mx)) paste(mn, "to", mx) else "not numbers",
              if (length(w)) paste0("; item wording: ", paste(utils::head(w, 5), collapse = " | ")) else "")
    }, character(1))
    p <- paper_for(f)
    # the abbreviations the paper defines, once per paper
    pkey <- unname(pid_of[f])
    pkey <- if (length(pkey) && !is.na(pkey)) pkey else "(no paper id)"
    if (is.null(defs_cache[[pkey]]))
      defs_cache[[pkey]] <- .text_acronym_definitions(
        if (.is_paper(p) && !is.null(p$text) && nrow(p$text)) as.character(p$text$text) else character(0))
    defs <- defs_cache[[pkey]]
    prefixes <- unique(stats::na.omit(as.character(groups$prefix[rows])))
    sents <- if (.is_paper(p)) unique(c(.scale_prefix_sentences(p, prefixes),
                                        .scale_description_sentences(p, max_sent = 80L))) else character(0)
    sents <- utils::head(sents, 80L)
    text_in <- paste0("Sets in this data file:\n", paste(desc, collapse = "\n"),
                      if (length(sents)) paste0("\n\nSentences from the paper:\n", paste("-", sents, collapse = "\n"))
                      else "\n\n(No sentences from the paper.)")
    n_calls <- n_calls + 1L
    resp <- tryCatch(llm(text = data.frame(text = text_in), text_col = "text", system_prompt = prompt,
                         type = type_spec, model = model, params = params, phase = "Naming scales"),
                     error = function(e) NULL)
    resp <- .strip_llm_wrapper(resp, "sets")
    answers[[f]] <- list(request = text_in, answer = resp)
    plain <- function(x) trimws(gsub("[^a-z0-9]+", " ", tolower(x)))
    sent_text <- paste0(" ", plain(text_in), " ")
    in_text <- function(x) {
      core <- plain(sub("\\s*[(\\[][^)\\]]*[)\\]]?\\s*$", "", x, perl = TRUE))
      nzchar(core) && grepl(paste0(" ", core, " "), sent_text, fixed = TRUE)
    }
    if (is.null(resp) || !nrow(resp) || !"id" %in% names(resp)) next
    for (k in seq_along(rows)) {
      a <- resp[trimws(as.character(resp$id)) == ids[k], , drop = FALSE]
      if (!nrow(a)) next
      val <- function(x) { v <- trimws(as.character(a[[x]][1] %||% "")); if (is.na(v)) "" else v }
      r <- rows[k]
      cols <- as.character(groups$columns[[r]])
      nm <- val("name")
      if (!nzchar(nm) || tolower(nm) %in% c("unknown", "unclear", "none", "na") ||
          startsWith(tolower(val("named_in")), "none") || column_like(nm, cols)) next
      from_paper <- startsWith(tolower(val("named_in")), "paper")
      # a name from the paper must be in the text sent (apart from case,
      # punctuation and an abbreviation in brackets after it): one that is
      # not was made up, and is dropped; so is a subscale that is not
      if (from_paper && !in_text(nm)) next
      # an abbreviation the paper defines takes the paper's full name
      full <- .acronym_expand_name(nm, defs)
      if (!identical(full, nm)) { nm <- full; from_paper <- TRUE }
      sub_nm <- val("subscale")
      if (nzchar(sub_nm) && in_text(sub_nm) && !column_like(sub_nm, cols) &&
          !grepl(sub_nm, nm, fixed = TRUE))
        nm <- paste0(nm, ": ", sub_nm)
      # a topic from the paper (#850) gives way only to a name from the
      # paper that names an instrument
      if (groups$scale_source[r] %in% "topic" && !(from_paper && !.scale_name_is_topic(nm))) next
      cf <- tolower(val("confidence"))
      groups$scale[r] <- nm
      groups$confidence[r] <- if (cf %in% c("high", "medium", "low")) cf else "medium"
      groups$scale_source[r] <- if (from_paper) "manuscript" else "self_generated"
    }
  }
  attr(groups, "llm_answers") <- answers
  groups
}

#' A scale's name in a form for comparing names
#'
#' Two names are the same name when they are equal in this form (#850): in
#' small letters, without punctuation, hyphens and apostrophes, without a
#' plural s at the end of a word (of four letters or more, and not ending in
#' ss) and without the word "version". Numbers and words such as "short" or
#' "revised" stay, as they name another form of an instrument: the Big Five
#' Inventory-2 is not the Big Five Inventory.
#'
#' @param x names, as a character vector
#' @returns a character vector as long as `x`; NA for NA
#' @noRd
.scale_name_key <- function(x) {
  s <- tolower(as.character(x))
  s <- gsub("['\u2019]", "", s)
  s <- gsub("[^a-z0-9]+", " ", s)
  out <- vapply(strsplit(trimws(s), " +"), function(w) {
    w <- w[nzchar(w) & w != "version"]
    plural <- nchar(w) > 3 & endsWith(w, "s") & !endsWith(w, "ss")
    w[plural] <- substr(w[plural], 1, nchar(w[plural]) - 1L)
    paste(w, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
  out[is.na(x)] <- NA_character_
  out
}

# .scale_name_key() of a list's names, kept for the session: the lists are
# compared with every scale's name, and preparing their names each time took
# 24 ms per scale. One entry per list (the instruments, the instruments and
# tasks in the order .scale_standard_names() uses, ...).
.scale_name_keys_of <- local({
  cache <- new.env(parent = emptyenv())
  function(x) {
    x <- as.character(x)
    id <- paste(length(x), x[1], x[length(x)], sep = "\x01")
    hit <- cache[[id]]
    if (is.null(hit) || !identical(hit$names, x)) {
      hit <- list(names = x, keys = .scale_name_key(x))
      assign(id, hit, envir = cache)
    }
    hit$keys
  }
})

#' The instrument list's spelling of scale names
#'
#' A name that is the same name (.scale_name_key()) as an instrument or task
#' in metacheck's lists takes the list's spelling, whatever stage of
#' codebook_check named the scale: "social dominance orientation" becomes
#' "Social Dominance Orientation" and "Generalized Self Efficacy Scale" the
#' "Generalized Self-Efficacy Scale" (#850). The instruments come before the
#' tasks. When a list gives one name in more than one spelling, the spelling
#' with the most capitals is used, then the first.
#'
#' @param x names, as a character vector
#' @param dict the lists, data frames with a column `name`
#' @returns `x`, with every name the lists have in the lists' spelling
#' @noRd
.scale_standard_names <- function(x, dict = list(.scale_dictionary(), .task_dictionary())) {
  x <- as.character(x)
  names_list <- unlist(lapply(dict, function(d) as.character(d$name)))
  names_list <- names_list[!is.na(names_list) & nzchar(names_list)]
  if (!length(x) || !length(names_list)) return(x)
  caps <- nchar(gsub("[^A-Z]", "", names_list))
  names_list <- names_list[order(-caps, seq_along(names_list))]
  i <- match(.scale_name_key(x), .scale_name_keys_of(names_list))
  hit <- !is.na(x) & nzchar(x) & !is.na(i)
  x[hit] <- names_list[i[hit]]
  x
}

# Words for a kind of instrument: a name from the paper with one of them (or
# its plural) names an instrument, not only what is measured (#850).
.scale_kind_words <- c("scale", "subscale", "questionnaire", "inventory", "index",
                       "test", "measure", "survey", "checklist", "schedule", "battery",
                       "task", "assessment", "interview", "profile", "screener", "form",
                       "rating")

#' Does a name from the paper name a topic rather than an instrument?
#'
#' The paper rule (.scale_names_from_text()) names a set after any
#' abbreviation the paper defines, so a set can be named "artificial
#' intelligence" or "attention deficit hyperactivity disorder": what is
#' measured, not the instrument. A name names an instrument when the part
#' before a colon (the part after it is the subscale) is a name in
#' metacheck's lists of instruments and tasks (.scale_name_key()), or holds a
#' word for a kind of instrument (.scale_kind_words: "Big Five Aspect Scales",
#' "Beck Depression Inventory-II"), or is an abbreviation written as parts
#' joined by dashes (TABS-R, .is_dash_abbreviation()); else
#' it names a topic (#850). Tested on
#' the names the paper rule gives in 499 labelled data files: every name kept
#' is an instrument's; of the 21 made a topic, most name what is measured
#' ("sense of coherence", "cardiac output"), about 3 an instrument without
#' such a word ("Propensity to Trust in Automation").
#'
#' @param x names, as a character vector
#' @returns TRUE for a topic; FALSE for an instrument, a name in the lists, NA
#'   or ""
#' @noRd
.scale_name_is_topic <- function(x) {
  x <- as.character(x)
  inst <- trimws(sub(":.*$", "", x))
  named <- !is.na(inst) & nzchar(inst)
  lists <- c(as.character(.scale_dictionary()$name), as.character(.task_dictionary()$name))
  in_list <- .scale_name_key(inst) %in% .scale_name_keys_of(lists[!is.na(lists)])
  kind <- grepl(paste0("\\b(", paste(.scale_kind_words, collapse = "|"), ")(s|es)?\\b"),
                inst, ignore.case = TRUE, perl = TRUE)
  named & !in_list & !kind & !.is_dash_abbreviation(inst)
}

#' Mark names from the paper that name a topic
#'
#' A name recorded as from the paper (scale_source "manuscript") that names
#' a topic (.scale_name_is_topic()) is recorded as a topic (scale_source
#' "topic"); the name and the set stay (#850).
#'
#' @param scale names
#' @param source their scale_source
#' @returns `source`, with "topic" for those names
#' @noRd
.scale_source_topics <- function(scale, source) {
  if (!length(source)) return(source)
  topic <- source %in% "manuscript" & .scale_name_is_topic(scale)
  source[topic] <- "topic"
  source
}
