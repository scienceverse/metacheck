# Internal helpers for the ref_consistency module.
#
# The module compares the links between a paper's citations and its reference
# list. Reading a PDF loses many of these links: the citation is in the text and
# the reference in the list, only not tied together. Before a citation or a
# reference without a link is reported, these helpers look for the other half:
# by the authors' names and the year, or by the number in papers that cite by
# number (#716, point 12).

# Letters without their accents, and every dash as "-" (a "" for NA)
.ref_plain <- function(x) {
  x <- as.character(x %||% character(0))
  x[is.na(x)] <- ""
  stringi::stri_trans_general(x, "Latin-ASCII")
}

# The names of a reference's authors in their order, without initials: "Ferrari
# AR, Rozeboom HJ", "K. Koshelev and G. Favraud" and "Halada, P; Leitner, C" give
# the surnames, "National Research Council" all of it. An "et al." in the list
# gives an NA at the end. Nothing when the first name was not read.
.ref_authors <- function(who) {
  # one author with a given name ("Davies, Mark"), or an organisation that was
  # read as one ("Systems, Neurobehavioral")
  if (grepl("^[^,;&]+,\\s*[A-Z][a-z]+$", who) && !grepl("\\b[A-Z]{1,3}\\b|\\band\\b", who)) {
    return(sub("^(.+?),\\s*(.+)$", "\\2 \\1", who, perl = TRUE))
  }
  parts <- if (grepl(";", who, fixed = TRUE)) {
    sub("^([,\\s]*[^,]*).*$", "\\1", strsplit(who, ";", fixed = TRUE)[[1]], perl = TRUE)
  } else {
    strsplit(gsub("\\([^()]*\\)", " ", who), ",|&|\\band\\b|\\bet al\\b", perl = TRUE)[[1]]
  }
  parts <- sub("^[,\\s]+", "", parts, perl = TRUE)
  parts <- sub("^(?:[A-Z]{1,2}\\.[- ]*)+", "", trimws(parts), perl = TRUE)
  parts <- sub("(?<=[a-z]{2})\\s+[A-Z]{1,3}\\b.*$", "", parts, perl = TRUE)
  is_name <- grepl("[A-Za-z]{2}", parts)
  if (!isTRUE(is_name[1])) return(character(0))
  initials <- grepl("^(?:[A-Z]{1,3}[. -]*)+$|^(?:[JS]r|I[Ii]+)\\b", parts, perl = TRUE) & seq_along(parts) > 1
  c(parts[is_name & !initials], if (grepl("\\bet al\\b", who)) NA)
}

# A pattern for the name of a first author as a citation gives it, "" when it was
# not read: the name, its last word, or the capitals of an organisation's name
.ref_name_pattern <- function(first, who) {
  vapply(seq_along(first), \(i) {
    if (is.na(first[i])) return("")
    names <- unique(c(first[i], sub("^.*\\s", "", first[i])))
    names <- names[!grepl("^[A-Z]{2}$", names)]
    short <- c(gsub("[^A-Z]", "", c(first[i], if (!grepl("\\b[A-Z]{1,3}\\b", who[i])) who[i])), sub("\\s.*$", "", first[i]))
    short <- unique(short[grepl("^[A-Z]{3,12}$", short)])
    if (!length(c(names, short))) return("")
    # a name that starts with a capital has one in the text, too: "An, 2019"
    # is not "an experiment in 2019"
    esc <- gsub("\\s+", "\\\\s+", .regex_escape(names))
    capital <- grepl("^[A-Z]", names)
    esc <- ifelse(capital, paste0(substr(esc, 1, 1), "(?i:", substring(esc, 2), ")"),
                  paste0("(?i:", esc, ")"))
    # not the second name of a citation: "Lee & Lang, 2006" is not Lang (2006)
    paste0("(?<![A-Za-z])(?<![a-z.] & )(?<![a-z.], & )(?<![a-z.] and )(?<![a-z.], and )(?:",
           paste(c(esc, short), collapse = "|"), ")(?![A-Za-z])\\)?")
  }, character(1))
}

# What stands in place of a year in a citation of a work without one
.ref_undated <- "(?i:\\bn\\.\\s?d\\b|\\bno date\\b|\\bundated\\b|\\bin press\\b|\\bforthcoming\\b|\\bsubmitted\\b|\\bsubm\\.|\\bin prep|\\b(?:under|in) review\\b|\\baccepted\\b|\\bunpublished\\b)"

# A pattern for the citation of each reference in the text: the name, then only
# what stands between a name and its year (other names, "et al.", "and
# colleagues", "'s results", brackets without a number, earlier years), and the
# year: "Trombini, 1987", "Nicholls and colleagues (2007, 2008)", "Zhang et al.,
# 2021a, b". `letter` is the letter after the reference's year, or NA. A
# reference without a year is cited as "n.d." or "in press" (.ref_undated).
.ref_citation_pattern <- function(name, year, letter) {
  between <- paste0(
    "(?:[\\s,.&:]|'s?(?:\\s[a-z]+){0,3}(?=\\s*\\()|'s?|\\b[A-Z][A-Za-z'-]*|",
    "\\b(?:and|et|al|colleagues|others|co-?workers|manuscript|of|for|the|de|den|der|di|da|dos|van|von|zu|y)\\b|",
    "\\((?![^0-9()]*", .ref_undated, ")[^0-9()]*\\)|\\[[^0-9\\[\\]]*\\])*+\\(?\\s*",
    "(?:[0-9]{4}(?:[\\s,;&/]|and\\b|[a-z]\\b)*+)*")
  end <- "(?![A-Za-z0-9])"
  # "In 2011, Fujikake and colleagues ..."
  before <- ifelse(is.na(year), "", paste0(
    "|\\b[Ii]n ", year, ",?\\s+", name, "(?:\\s+(?:et al|(?:and|&) (?:colleagues|[A-Z][A-Za-z'-]+)))?"))
  y <- ifelse(is.na(year), .ref_undated,
              ifelse(is.na(letter), paste0(year, "[a-z]?", end),
                     paste0(year, "(?:(?:[a-z],\\s*)*", letter, ")?", end)))
  ifelse(nzchar(name), paste0(name, between, y, before), "")
}

# Whether the names behind the first one in a citation (`others`) are those of the
# reference: its next authors in their order, and all of them unless the citation
# says "et al.", which stands for two or more, or "and colleagues", for one or
# more. "Smith & Brown, 2010" is neither Smith and Jones nor Smith, Jones, and
# Brown (2010).
.ref_same_authors <- function(others, authors) {
  et_al <- grepl("\\bal\\b", others, perl = TRUE)
  and_others <- grepl("\\b(?:colleagues|others|co-?workers)\\b", others, perl = TRUE)
  if (anyNA(authors)) return(et_al || and_others)
  authors <- strsplit(tolower(authors), "[^a-z']+")
  cited <- tolower(regmatches(others, gregexpr("(?<![A-Za-z'])[A-Z][A-Za-z']*[a-z][A-Za-z']*", others, perl = TRUE))[[1]])
  at <- vapply(cited, \(x) match(TRUE, vapply(authors[-1], \(a) x %in% a, logical(1))), 1L)
  # a word more of the first name: "Core" is the last word of "Team Core"
  at <- at[!(is.na(at) & cited %in% authors[[1]])]
  n <- length(unique(at))
  !anyNA(at) && !is.unsorted(at) && all(unique(at) == seq_len(n)) &&
    (if (et_al) length(authors) > 2 else if (and_others) length(authors) > 1 else length(authors) == n + 1)
}

# Where a reference is cited in each text: the last character of its citations
.ref_cited_until <- function(pattern, name, authors, texts) {
  lapply(texts, \(s) {
    m <- gregexpr(pattern, s, perl = TRUE)[[1]]
    if (m[1] == -1) return(integer(0))
    cite <- regmatches(s, list(m))[[1]]
    others <- gsub("^[Ii]n |\\([^0-9()]*\\)|\\[[^]]*\\]|'s\\b|'(?![A-Za-z])", " ",
                   sub(name, "", cite, perl = TRUE), perl = TRUE)
    # the capitals of organisations stand for their whole names: "WHO & UNHCR"
    whole <- grepl("^[A-Z]{3,}\\b", cite) & !grepl("[a-z]{2}", others)
    same <- whole | vapply(others, .ref_same_authors, logical(1), authors = authors)
    # with initials it is the reference itself, printed once more
    printed <- grepl("(?<![A-Za-z'])[A-Z]{1,2}(?![A-Za-z'])", others, perl = TRUE)
    (m + attr(m, "match.length") - 1L)[same & !printed]
  })
}

# Whether a citation is only numbers: "[3, 7-9]", "(12)", "13-15", "[203,"
.ref_is_number <- function(x) {
  grepl("^[\\[(]?\\s*[0-9]{1,3}(?:[\\s,;-]+[0-9]{1,3})*[\\s,;-]*[\\])]?$", x, perl = TRUE)
}

# All numbers in such citations, with those inside a range. With `n`, the last
# number of the list, a citation with a higher number, a 0 or a "001" is left
# out: "[1-841]" and "6,001-12,000" are no citations in a list of 50.
.ref_numbers <- function(x, n = NULL) {
  x <- gsub("\\s*-\\s*", "-", gsub("[][()]", " ", x))
  unique(unlist(lapply(strsplit(trimws(x), "[,;[:space:]]+"), \(parts) {
    parts <- strsplit(parts[grepl("^[0-9]+(-[0-9]+)?$", parts)], "-")
    all <- unlist(parts)
    if (!is.null(n) && any(grepl("^0", all) | as.integer(all) > n)) return(NULL)
    unlist(lapply(parts, \(p) {
      p <- as.integer(p)
      if (length(p) == 2 && p[2] > p[1]) p[1]:p[2] else p
    }))
  })))
}

# The numbers cited in a paper whose citations are numbers (`contents`, those the
# reader found): looked for in the text and the tables in the same form, and in
# the columns of references of the tables. `n` is the last number of the list.
.ref_cited_numbers <- function(contents, texts, cells, n) {
  one <- "[0-9]{1,3}"
  more <- paste0(one, "(?:\\s?[,;-]\\s?", one, ")+")
  # (all sentences together: a sentence can end inside the brackets)
  texts <- paste(texts, collapse = "\n")
  find <- \(form, x) unlist(regmatches(x, gregexpr(form, x, perl = TRUE)))
  square <- mean(grepl("[][]", contents)) > 0.5
  if (square || mean(grepl("[()]", contents)) > 0.5) {
    # in brackets, but not behind a number, which is a result: "58 [31-84]", "1.9
    # (2)"; behind a year it is a citation: "in 2017 [24]", and in square brackets
    # behind a name with a number: "COVID-19 [7, 13]". Two or more numbers also not
    # behind a word for a range: "95% CI [5, 6]"
    b <- if (square) c("\\[\\s*", "\\s*\\]") else c("(?<![A-Za-z])\\(\\s*", "\\s*\\)")
    behind <- paste0("(?<=\\b19[0-9]{2} |\\b20[0-9]{2} ",
                     if (square) "|[A-Za-z]-[0-9] |[A-Za-z]-[0-9]{2} |[A-Za-z][0-9] |[A-Za-z][0-9]{2} ", ")")
    form <- paste0("(?:(?<![0-9%=:])(?<![0-9%=:] )|", behind, ")(?:", b[1], one, b[2], "|",
                   "(?<!CI )(?<!IQR )(?i)(?<!range )(?<!age )(?<!aged )(?<!years )(?<!scale )(?-i)", b[1], more, b[2], ")")
    # in the text, one number in square brackets is a citation also there: "levels
    # of IL-10 [132]"
    found <- c(find(form, c(texts, cells$text)),
               if (square) find(paste0("(?<!=)(?<!= )", b[1], one, b[2]), texts))
  } else {
    # raised, which is a number right behind a word: "in Alzheimer's disease89."
    end <- "(?![0-9A-Za-z%]|[.,][0-9])"
    form <- paste0("(?<=[a-z]{3}|[a-z][.,)])(?<!\\blog)(?<!able)(?<![Ff]igure)(?<!\\b[Ff]ig\\.)(?<!\\b[Nn]o\\.)",
                   "(?:", more, "|", one, ")", end)
    # or at the start of the next sentence, when the reader put them there
    start <- paste0("(?m)^", more, "(?=$|\\s+[A-Z(])")
    found <- c(contents, find(form, c(texts, cells$text)), find(start, texts))
  }
  in_column <- grepl("^\\W*(?:refs?|references?|citations?|sources?)\\b", cells$header,
                     ignore.case = TRUE, perl = TRUE)
  .ref_numbers(c(found, cells$text[in_column & .ref_is_number(cells$text)]), n)
}

# The cells of a paper's tables: `text`, and the `header` of their column
.ref_table_cells <- function(paper) {
  tb <- paper_table(paper, "table")
  out <- lapply(tb[["contents"]], \(ct) {
    if (!is.list(ct) || length(ct) < 2) return(NULL)
    do.call(rbind, lapply(ct[-1], \(row) {
      data.frame(text = .ref_plain(row), header = .ref_plain(ct[[1]])[seq_along(row)])
    }))
  })
  do.call(rbind, c(list(data.frame(text = character(0), header = character(0))), out))
}

# What to do with each citation or reference of one paper that has no link.
#
# `rows` are the module's rows: `bib_id`, and for a citation its `contents`
# and its sentence (`text`); `missing` says which are citations. `xrefs` are all
# citations of the paper. The answer for each row: "found" (the citation's
# reference is in the list, or the reference is cited in the text), "not a
# citation" (a personal communication, or text without a year, words in its place,
# or a number in a paper that cites by number), "unread" (a reference that cannot
# be looked for: no year, or no author's name in Latin letters), or "report".
.ref_unlinked <- function(paper, rows, missing, xrefs) {
  out <- rep("report", nrow(rows))
  bib <- paper_table(paper, "bib")
  # (a list that could not be read can have no columns)
  if (!nrow(bib)) bib <- data.frame(bib_id = integer(0))
  col <- \(x) as.character(bib[[x]] %||% rep(NA, nrow(bib)))
  who <- .ref_plain(col("authors"))
  who <- ifelse(nzchar(trimws(who)), who, .ref_plain(col("editors")))
  authors <- lapply(who, .ref_authors)
  first <- vapply(authors, \(x) x[1], character(1))
  year <- stringi::stri_extract_first_regex(col("year"), "[12][0-9]{3}")
  refs <- ref_table(paper)
  reference <- .ref_plain(refs$text[match(bib$bib_id, refs$bib_id)])
  letter <- col("year_suffix")
  letter <- ifelse(is.na(letter) & !is.na(year),
                   stringi::stri_match_first_regex(reference, paste0("\\b", year, "([a-z])\\b"))[, 2],
                   letter)
  name <- .ref_name_pattern(first, who)
  pattern <- .ref_citation_pattern(name, year, letter)
  cited_until <- \(j, texts) .ref_cited_until(pattern[j], name[j], authors[[j]], texts)

  contents <- trimws(.ref_plain(xrefs$contents))
  is_number <- .ref_is_number(contents)
  linked <- xrefs$bib_id %in% bib$bib_id
  by_number <- length(contents) > 0 && mean(is_number) > 0.5

  # by number ----
  if (by_number) {
    # the number of each entry: its bib_id, moved by as much as at the nearest
    # entry that is linked to a number of its own (an entry that is none, such as
    # a heading, moves all behind it)
    one <- linked & grepl("^[\\[(]?[0-9]{1,3}[\\])]?$", contents, perl = TRUE)
    shift <- xrefs$bib_id[one] - as.integer(gsub("[^0-9]", "", contents[one]))
    number <- vapply(bib$bib_id, \(id) {
      if (!any(one)) return(as.numeric(id))
      as.numeric(id - shift[which.min(abs(xrefs$bib_id[one] - id))])
    }, numeric(1))
  }

  # citations ----
  for (i in which(missing)) {
    cite <- trimws(.ref_plain(rows$contents[i]))
    if (by_number) {
      # "[42]", also in "Buschman et al. [42]"
      numbers <- if (.ref_is_number(cite)) cite else
        regmatches(cite, gregexpr("\\[\\s*[0-9]{1,3}[0-9\\s,;-]*\\]", cite, perl = TRUE))[[1]]
      if (length(numbers)) {
        if (all(.ref_numbers(numbers) %in% number)) out[i] <- "found"
        next
      }
    }
    years <- unique(stringi::stri_extract_all_regex(cite, "(?<![0-9])(?<![0-9]\\.)(?:1[5-9]|20)[0-9]{2}(?![0-9]|/[0-9])")[[1]])
    # (or "n.d.", "in press" and the like)
    dated <- !all(is.na(years))
    if (grepl("personal communication", cite, ignore.case = TRUE) ||
        (!dated && !grepl(.ref_undated, cite, perl = TRUE))) {
      out[i] <- "not a citation"
      next
    }
    # the citation with the words before it, which can hold the name (", 2007b")
    before <- ""
    at <- regexpr(cite, .ref_plain(rows$text[i]), fixed = TRUE)
    if (at > 0) before <- substr(.ref_plain(rows$text[i]), max(1, at - 150), at - 1)
    known <- vapply(years, \(y) {
      any(vapply(which(nzchar(pattern) & year %in% y), \(j) {
        any(cited_until(j, paste0(before, cite))[[1]] > nchar(before))
      }, logical(1)))
    }, logical(1))
    # "submitted)" without a name says too little to be reported
    if (all(known)) out[i] <- "found" else
      if (!dated && !grepl("[A-Z][a-z]", gsub(.ref_undated, "", cite, perl = TRUE))) out[i] <- "not a citation"
  }
  if (all(missing)) return(out)

  # references ----
  tx <- .non_ref_text_rows(paper)
  tx <- tx[!tx$text_id %in% stats::na.omit(bib[["text_id"]]), , drop = FALSE]
  texts <- .ref_plain(tx$text)
  cells <- .ref_table_cells(paper)
  if (by_number) cited <- .ref_cited_numbers(contents[is_number], texts, cells, max(number))
  all_texts <- c(texts, cells$text)
  key <- paste(tolower(first), year)
  for (i in which(!missing)) {
    j <- match(rows$bib_id[i], bib$bib_id)
    # (an entry before number 1 is not one of the numbered ones)
    if (by_number && number[j] >= 1) {
      if (number[j] %in% cited) out[i] <- "found"
      next
    }
    if (!nzchar(name[j])) {
      out[i] <- "unread"
      next
    }
    hit <- grepl(pattern[j], all_texts, perl = TRUE)
    hit[hit] <- lengths(cited_until(j, all_texts[hit])) > 0
    # Another reference with the same name and year: a citation linked to that
    # one says nothing about this one, unless it has this one's letter
    rival <- nzchar(contents) & xrefs$bib_id %in% bib$bib_id[key == key[j] & bib$bib_id != bib$bib_id[j]]
    own_letter <- !is.na(letter[j]) && any(grepl(paste0(year[j], "(?:[a-z],\\s*)*", letter[j], "\\b"),
                                                 all_texts[hit], perl = TRUE))
    if (any(rival) && !own_letter) {
      for (k in which(hit)) {
        s <- all_texts[k]
        for (r in which(rival & xrefs$text_id %in% tx$text_id[k])) s <- sub(contents[r], " ", s, fixed = TRUE)
        hit[k] <- length(cited_until(j, s)[[1]]) > 0
      }
    }
    if (any(hit)) out[i] <- "found" else if (is.na(year[j])) out[i] <- "unread"
  }
  out
}
