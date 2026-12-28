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
  # one author with given names ("Davies, Mark", "DeBruine, Lisa M"), or an
  # organisation that was read as one ("Systems, Neurobehavioral"). With initials
  # before the comma it is two authors: "Costa PT, McCrae RR"
  if (grepl("^[^,;&]+,\\s*[A-Z][\\w.'-]*(?:\\s+[\\w.'-]+)*$", who, perl = TRUE) &&
      grepl(",.*[a-z]", who) && !grepl("(?:^[A-Z]|\\s[A-Z]{1,3})\\b.*,|\\band\\b", who, perl = TRUE)) {
    return(sub("^(.+?),\\s*(.+)$", "\\2 \\1", who, perl = TRUE))
  }
  surnames <- grepl(";", who, fixed = TRUE)
  parts <- if (surnames) {
    sub("^([,\\s]*[^,]*).*$", "\\1", strsplit(who, ";", fixed = TRUE)[[1]], perl = TRUE)
  } else {
    strsplit(gsub("\\([^()]*\\)", " ", who), ",|&|\\band\\b|\\bet al\\b", perl = TRUE)[[1]]
  }
  parts <- trimws(sub("^[,\\s]+", "", parts, perl = TRUE))
  parts <- parts[nzchar(parts) | seq_along(parts) == 1]
  # initials behind a comma: single letters ("M. E. R.") or up to three together,
  # as "MER" in "Orr, MER". What is right behind initials is the next surname: "LI"
  # in "SMITH, J., LI, K."
  together <- grepl("^[A-Z]{2,3}$", parts)
  initials <- !surnames & (together | grepl("^(?:[A-Z][. -]+)*[A-Z]\\.?$", parts, perl = TRUE))
  for (i in which(together)) initials[i] <- initials[i] && i > 1 && !initials[i - 1]
  initials <- initials | grepl("^(?:[JS]r|I[Ii]+)\\b", parts, perl = TRUE)
  parts <- sub("^(?:[A-Z]{1,2}\\.[- ]*)+", "", parts, perl = TRUE)
  parts <- sub("(?<=[A-Za-z][a-z])\\s+[A-Z]{1,3}\\b.*$|(?<=[A-Z]{2})\\s+[A-Z]{1,2}$", "", parts, perl = TRUE)
  is_name <- grepl("[A-Za-z]{2}", parts)
  if (!isTRUE(is_name[1])) return(character(0))
  c(parts[is_name & !initials], if (grepl("\\bet al\\b", who)) NA)
}

# A pattern for the name of a first author as a citation gives it, "" when it was
# not read: the name, its last word, or the capitals of an organisation's name
.ref_name_pattern <- function(first, who) {
  vapply(seq_along(first), \(i) {
    if (is.na(first[i])) return("")
    last <- sub("^.*\\s", "", first[i])
    names <- unique(c(first[i], if (!grepl("^[A-Z]{0,2}$", last)) last))
    # (no capitals of a name with a single letter: "R Core Team" is not "RCT", a trial)
    whole <- c(if (!grepl("(?:^|\\s)[A-Z](?:\\s|$)", first[i])) first[i],
               if (!grepl("\\b[A-Z]{1,3}\\b", who[i])) who[i])
    short <- c(gsub("[^A-Z]", "", whole), sub("\\s.*$", "", first[i]))
    short <- unique(short[grepl("^[A-Z]{3,12}$", short)])
    if (!length(c(names, short))) return("")
    # a name that starts with a capital has one in the text, too: "An, 2019"
    # is not "an experiment in 2019"
    # (the two words of a double name can have a hyphen in the text, or have lost it)
    esc <- gsub("[\\s-]+", "[\\\\s-]+", .regex_escape(names), perl = TRUE)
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
    "\\b(?:and|et|al|colleagues|others|co-?workers|manuscript|of|for|the|de|den|der|di|da|dos|van|von|zu|y|und)\\b|",
    "\\((?![^0-9()]*", .ref_undated, ")[^0-9()]*\\)|\\[[^0-9\\[\\]]*\\])*+\\(?\\s*",
    "(?:[0-9]{4}(?:[\\s,;&/]|and\\b|[a-z]\\b)*+)*")
  end <- "(?![A-Za-z0-9])"
  # "In 2011, Fujikake and colleagues ...", but not "In 2020, Smith (2019) ..."
  before <- ifelse(is.na(year), "", paste0(
    "|\\b[Ii]n ", year, ",?\\s+", name, "(?:\\s+(?:et al|(?:and|&) (?:colleagues|[A-Z][A-Za-z'-]+)))?+",
    "(?![\\s.,]*\\(?[12][0-9]{3})"))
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
  # a word more of the first name: "Core" is the last word of "Team Core". Its last
  # word is another author: "Hartigan & Hartigan" is not Hartigan alone
  at <- at[!(is.na(at) & cited %in% authors[[1]][-length(authors[[1]])])]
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
    # "in May 2020" is a date, "(May 2020)" can be a citation
    before <- substring(s, 1, m - 1)
    date <- grepl(paste0("^(?:", .ds_months, ")\\s+[0-9]"), cite, perl = TRUE) &
      !grepl("[(;]\\s*$", before)
    # "Smith-Brown (2020)" is not Brown, and "O'Brien (2020)" is not Brien
    double <- grepl("[A-Z][A-Za-z']*['-]$", before, perl = TRUE)
    (m + attr(m, "match.length") - 1L)[same & !printed & !date & !double]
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
  x <- gsub("\\s*-[-\\s]*", "-", gsub("[][()]", " ", x), perl = TRUE)
  unique(unlist(lapply(strsplit(trimws(x), "[,;[:space:]]+"), \(parts) {
    parts <- lapply(strsplit(parts, "-", fixed = TRUE), \(p) p[nzchar(p)])
    all <- unlist(parts)
    if (!is.null(n) && any(grepl("^0", all) | as.integer(all) > n)) return(NULL)
    unlist(lapply(parts, \(p) {
      p <- as.integer(p)
      # ("19-6-30" is no range and no citation, "112-9" can be one)
      if (length(p) && !is.unsorted(p)) p[1]:p[length(p)] else if (length(p) == 2) p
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
    # (and never the number of an equation: "Eq. (5)")
    b[1] <- paste0("(?<!\\b[Ee]q\\.|\\b[Ee]q\\. |\\b[Ee]qs\\. |\\b[Ee]quation |\\b[Ee]quations )", b[1])
    form <- paste0("(?:(?<![0-9%=:])(?<![0-9%=:] )|", behind, ")(?:", b[1], one, b[2], "|",
                   "(?<!CI )(?<!IQR )(?i)(?<!range )(?<!age )(?<!aged )(?<!years )(?<!scale )(?-i)", b[1], more, b[2], ")")
    # in the text, one number in square brackets is a citation also there: "levels
    # of IL-10 [132]"
    found <- c(find(form, c(texts, cells$text)),
               if (square) find(paste0("(?<!=)(?<!= )", b[1], one, b[2]), texts))
  } else {
    # raised, which is a number right behind a word: "in Alzheimer's disease89."
    end <- "(?![0-9A-Za-z%]|[.,][0-9])"
    form <- paste0("(?<=[a-z]{3}|[a-z][.,)])(?<!\\blog)(?<!able)(?<![Ff]igure)(?<!\\b[Ff]ig\\.)(?<!\\b[Nn]o\\.)(?<!\\b[Ee]q\\.)(?<!\\bp\\.|\\bpp\\.)",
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
  if (!nrow(tb)) return(data.frame(text = character(0), header = character(0)))
  out <- lapply(seq_len(nrow(tb)), \(i) {
    eff <- .table_effective_contents(tb, i)
    if (is.null(eff)) return(NULL)
    ct <- eff$contents
    do.call(rbind, lapply(ct[-1], \(row) {
      data.frame(text = .ref_plain(row), header = .ref_plain(ct[[1]])[seq_along(row)])
    }))
  })
  do.call(rbind, c(list(data.frame(text = character(0), header = character(0))), out))
}

# Where each citation starts in its sentence, NA when it is not there. The same words
# can be there twice ("Smith (2020) ..., while Jones (2020) ..."), so a citation is
# looked for behind the one before it, and only then in the whole sentence.
.ref_places <- function(contents, sentences, text_id) {
  at <- rep(NA_integer_, length(contents))
  for (same in split(which(nzchar(contents)), text_id[nzchar(contents)])) {
    from <- 1L
    for (i in same) {
      m <- regexpr(contents[i], substring(sentences[i], from), fixed = TRUE)[[1]]
      if (m > 0) m <- m + from - 1L else m <- regexpr(contents[i], sentences[i], fixed = TRUE)[[1]]
      if (m < 0) next
      at[i] <- m
      from <- m + nchar(contents[i])
    }
  }
  at
}

# What to do with each citation or reference of one paper that has no link.
#
# `rows` are the module's rows: `bib_id` of a reference, or `xref`, the row of a
# citation in `xrefs`; `missing` says which are citations. `xrefs` are all citations
# of the paper. The answer for each row: "found" (the citation's reference is in the
# list, or the reference is cited in the text), "not a citation" (a personal
# communication, or text without a year, words in its place, or a number in a paper
# that cites by number), "unread" (a reference that cannot be looked for: no year, or
# no author's name in Latin letters), or "report".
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
  # (Grobid's papers can have "" for none)
  letter[letter %in% ""] <- NA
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
  # the place of each citation: in its sentence, which can hold the name before it
  # (", 2007b"), or by itself when the sentence does not have it
  tx <- paper_table(paper, "text")
  sentence <- .ref_plain(as.character(tx[["text"]])[match(xrefs$text_id, tx[["text_id"]])])
  from <- .ref_places(contents, sentence, xrefs$text_id)
  placed <- !is.na(from)
  sentence[!placed] <- contents[!placed]
  from[!placed] <- 1L
  to <- from + nchar(contents) - 1L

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
  # the years of each citation that is not settled by its number or its words
  years <- vector("list", nrow(rows))
  for (i in which(missing)) {
    cite <- contents[rows$xref[i]]
    if (by_number) {
      # "[42]", also in "Buschman et al. [42]"; "(42)" only behind a name
      numbers <- if (is_number[rows$xref[i]]) cite else sub("^[^[(]*", "", regmatches(cite, gregexpr(
        "\\[[^][]*\\]|\\b(?:[A-Z][a-z]+|al\\.?) \\([^()]*\\)", cite, perl = TRUE))[[1]])
      numbers <- .ref_numbers(numbers[.ref_is_number(numbers)])
      if (length(numbers)) {
        if (all(numbers %in% number)) out[i] <- "found"
        next
      }
    }
    # (a date has none: "2017-11-30", "19-11-2017", "to April 13, 2004", "13 April 2004")
    date <- grepl(paste0("^\\W*(?:to )?(?:(?:", .ds_months, ") [0-9]{1,2}|[0-9]{1,2} (?:", .ds_months, ")),?\\s?[0-9]{4}(?![0-9])"),
                  cite, perl = TRUE)
    y <- unique(stringi::stri_extract_all_regex(cite, "(?<![0-9])(?<![0-9]\\.)(?<![0-9]-[0-9]{1,2}-)(?:1[5-9]|20)[0-9]{2}(?![0-9]|/[0-9]|-[0-9]{1,2}-)")[[1]])
    # (or "n.d.", "in press" and the like)
    if (date || grepl("personal communication", cite, ignore.case = TRUE) ||
        (all(is.na(y)) && !grepl(.ref_undated, cite, perl = TRUE))) {
      out[i] <- "not a citation"
    } else {
      years[[i]] <- y
    }
  }
  open <- which(lengths(years) > 0)
  # one reference after the other: its pattern is the slow part
  for (j in which(nzchar(pattern) & year %in% unlist(years))) {
    i <- open[vapply(years[open], \(y) year[j] %in% y, logical(1))]
    x <- rows$xref[i]
    i <- i[grepl(pattern[j], sentence[x], perl = TRUE)]
    x <- rows$xref[i]
    ends <- cited_until(j, sentence[x])
    for (k in seq_along(i)) {
      if (any(ends[[k]] >= from[x[k]] & ends[[k]] <= to[x[k]])) years[[i[k]]] <- setdiff(years[[i[k]]], year[j])
    }
  }
  out[open[lengths(years[open]) == 0]] <- "found"
  # "submitted)" without a name says too little to be reported
  says <- gsub(.ref_undated, "", contents[rows$xref[open]], perl = TRUE)
  out[open[is.na(years[open]) & !grepl("[A-Z][a-z]", says)]] <- "not a citation"
  if (all(missing)) return(out)

  # references ----
  tx <- .non_ref_text_rows(paper)
  tx <- tx[!tx$text_id %in% stats::na.omit(bib[["text_id"]]), , drop = FALSE]
  texts <- .ref_plain(tx$text)
  cells <- .ref_table_cells(paper)
  if (by_number) cited <- .ref_cited_numbers(contents[is_number], texts, cells, max(number))
  all_texts <- c(texts, cells$text)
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
    for (k in which(grepl(pattern[j], all_texts, perl = TRUE))) {
      ends <- cited_until(j, all_texts[k])[[1]]
      # A citation that is linked to another reference, and fits that one, says
      # nothing about this one: a second paper of the same authors and year, or
      # "Berg (2020)" for van der Berg (2020)
      for (x in which(linked & placed & xrefs$text_id %in% tx$text_id[k] & xrefs$bib_id != rows$bib_id[i])) {
        other <- match(xrefs$bib_id[x], bib$bib_id)
        if (!any(ends >= from[x] & ends <= to[x]) || !nzchar(pattern[other])) next
        theirs <- cited_until(other, all_texts[k])[[1]]
        ends <- setdiff(ends, theirs[theirs >= from[x] & theirs <= to[x]])
      }
      if (length(ends)) {
        out[i] <- "found"
        break
      }
    }
    if (out[i] != "found" && is.na(year[j])) out[i] <- "unread"
  }
  out
}
