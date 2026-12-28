# Internal helpers for the coi_check module (compiled into package namespace).

# The looser search of `overinclusive = TRUE`: the sections with a word for
# an interest and a word for a conflict, one row per section.
.coi_overinclusive <- function(paper) {
  pattern_main <- c(
    "\\binterests?\\b",
    "\\bCOI\\b"
  )
  pattern_inc <- c(
    "conflict",
    "compet",
    "disclosure",
    "declaration"
  )
  # definitely exclude
  pattern_exc <- c("financial disclosure")

  paper |>
    text_search(pattern_main, search_header = TRUE) |>
    text_search(pattern_inc, search_header = TRUE) |>
    text_search(pattern_exc, exclude = TRUE) |>
    # merge the text by section/id
    text_search(return = "section")
}

# Words about interests, and the words that say there is nothing to disclose:
# what makes a mention of "disclosure" a statement
.coi_interest_words <- paste0(
  "conflict|competing|interest|financial|funding|funded|honorari|consult|shares|stock|",
  "\\bemploy(?:ees?|ers?|ment|ed (?:by|at))\\b|\\bfees?\\b|\\bgrants?\\b(?! numbers?\\b)|royalt|patent|",
  "inventor|speaker|\\badvis[eo]r|(?<!review )\\bboard\\b|\\b(?:owns|owner|founder|paid)\\b|payment")
.coi_nothing_to_disclose <- paste0(
  "\\bno (?:\\w+ ){0,3}disclosures?\\b|\\b(?:nothing|none) to (?:disclose|declare|report)\\b")

# The statement of each paper with a section whose heading names a conflict of
# interest ("Conflict of Interest", "Competing interests", "Declaration of
# conflicting interests", "Duality of interest", "Disclosure"): the heading and
# the section's text, per paper (paper_id, text); no rows when there is none.
# The heading is compared without its spaces, as the PDF reading often splits
# its letters ("co n fli c t o f i nte r e s t"). The reading's own section type
# "conflict" is not used: it also marks "Peer review", "Open practices",
# "Acknowledgements" and "Author contributions" (#695, point 19).
.coi_section_statement <- function(paper) {
  none <- data.frame(paper_id = character(0), text = character(0))
  sec <- tryCatch(paper_table(paper, "section"), error = function(e) NULL)
  if (is.null(sec) || !nrow(sec) || !all(c("header", "section_id") %in% names(sec))) return(none)
  head_flat <- gsub("[^a-z]", "", tolower(sec$header))
  # a heading that goes on is one of the paper's subject ("Conflicts of interest
  # between parents and offspring"), unless it goes on with the authors or with
  # another statement ("Conflict of interest and funding")
  subject <- paste0("\\binterests?\\s+(?:",
                    "(?:of|for)\\b(?!\\s+(?:the\\s+|all\\s+)*authors?\\b)|",
                    "and\\b(?!\\s+(?:sources?\\s+of\\s+)?(?:fund|financ|disclos|declar|ethic|acknowledg|author|",
                    "data\\s+avail|consent|informed|conflict|competing|use\\s+of|generative|ai\\b))|",
                    "(?:between|among|amongst|in|on|as|at|within|from|during|across|under|with)\\b)")
  heading <- paste0("conflicts?of(?:competing)?interests?|competinginterests?|",
                    "declarationsof(?:conflicting)?interests?|declarationof(?:conflicting)?interests?|",
                    "dualit(?:y|ies)ofinterests?")
  bare <- paste0("^(?:", heading, ")(?:statement)?$")
  names_coi <- grepl(paste0(heading, "|^disclosures?(?:statement)?$"), head_flat, perl = TRUE) &
    !grepl("financialdisclosure", head_flat, fixed = TRUE) &
    !grepl(subject, sec$header, ignore.case = TRUE, perl = TRUE)
  sec <- sec[names_coi, , drop = FALSE]
  if (!nrow(sec)) return(none)
  tx <- paper_table(paper, "text")
  declared <- .coi_declared(paper)
  out <- lapply(seq_len(nrow(sec)), function(i) {
    rows <- which(tx$paper_id == sec$paper_id[i] & tx$section_id %in% sec$section_id[i])
    said <- c(declared$text[declared$paper_id %in% sec$paper_id[i]], "")[1]
    # the section's first paragraph only: the reading often lets the section run
    # on into a publisher's notice or an appendix's tables (up to 8,592
    # characters in Ecology and Evolution). A later paragraph (one per author)
    # counts when the statement the article declares holds it.
    if ("paragraph_id" %in% names(tx) && length(rows)) {
      first <- tx$paragraph_id[rows] %in% min(tx$paragraph_id[rows], na.rm = TRUE)
      declares <- vapply(tx$text[rows], \(x) grepl(x, said, fixed = TRUE) %in% TRUE, logical(1))
      if (any(first)) rows <- rows[first | declares]
    }
    body <- tx$text[rows]
    # the section can also end too early, at a page break: the declared
    # statement goes on
    start <- paste(body, collapse = " ")
    if (nzchar(start) && startsWith(said, start) && sum(sec$paper_id == sec$paper_id[i]) == 1) {
      body <- sub("\n\n.*", "", said)
    }
    head <- trimws(sec$header[i] %||% "")
    if (!any(nzchar(trimws(body[!is.na(body)])))) {
      flat <- gsub("[^a-z]", "", tolower(head))
      # A front-page pointer sometimes precedes the actual declaration.
      if (grepl("\\bsee\\s+page\\s+\\d+\\.?$", head, ignore.case = TRUE, perl = TRUE) &&
          grepl(bare, sub("seepage$", "", flat), perl = TRUE) &&
          sum(sec$paper_id == sec$paper_id[i], na.rm = TRUE) > 1L) return(NULL)
      # Columns or footnotes can detach the answer from a bare heading.
      # Require the declared statement verbatim in this paper's text.
      if (grepl(bare, flat, perl = TRUE)) {
        printed <- tx$text[tx$paper_id == sec$paper_id[i]]
        about <- grepl(heading, gsub("[^a-z]", "", tolower(declared$text)), perl = TRUE)
        body <- declared$text[declared$paper_id == sec$paper_id[i] & declared$text %in% printed & about]
      }
    }
    # a heading of only "Disclosure(s)" holds other statements too ("Statement
    # of Inclusion", "Benefit Sharing" in Ecology and Evolution): it counts only
    # when its paragraph is about interests, or says that there is nothing to
    # disclose ("The authors report no relevant disclosures.", in Neurology and
    # its sister journals; "None.")
    if (grepl("^disclosures?(?:statement)?$", gsub("[^a-z]", "", tolower(head)), perl = TRUE) &&
        !grepl(paste0(.coi_interest_words, "|", .coi_nothing_to_disclose, "|",
                      # not "None of the participants withdrew." or "Nothing was written by AI."
                      "^\\W*(?:none|nil|nothing)\\b(?!\\s+(?:of|in|is|are|was|were|has|have)\\b)|",
                      "^\\W*none of the authors\\b.{0,60}\\b(?:to (?:disclose|declare|report)|disclosures?)\\b"),
               paste(body, collapse = " "), ignore.case = TRUE, perl = TRUE))
      return(NULL)
    txt <- trimws(paste(c(if (nzchar(head)) head, body[!is.na(body)]), collapse = " "))
    data.frame(paper_id = sec$paper_id[i], text = txt)
  })
  if (!length(Filter(Negate(is.null), out))) return(none)
  out <- do.call(rbind, out)
  out <- out[nzchar(out$text), , drop = FALSE]
  if (!nrow(out)) return(none)
  stats::aggregate(text ~ paper_id, data = out, FUN = function(x) paste(x, collapse = " "))
}

# A statement as the report shows it: its first `max_sentences` sentences, and
# at most `max_chars` characters, with an ellipsis where text was left out.
# The table keeps the whole statement. The reading can let a statement run on
# into an appendix's tables (8,592 characters in Ecology and Evolution, one
# "sentence" of 5,977), while 96% of statements are at most three sentences
# (#695, point 19).
.coi_short_text <- function(x, max_sentences = 5, max_chars = 1000) {
  vapply(x, function(s) {
    if (is.na(s)) return(s)
    # not after an initial ("J. A. Smith"), nor before a small letter ("Inc. and")
    parts <- strsplit(trimws(s), "(?<=[.!?])(?<!\\b[A-Z]\\.)\\s+(?=[^a-z\\s])", perl = TRUE)[[1]]
    cut <- length(parts) > max_sentences
    out <- paste(utils::head(parts, max_sentences), collapse = " ")
    if (nchar(out) > max_chars) {
      out <- substr(out, 1, max_chars - 1)
      cut <- TRUE
    }
    if (cut) out <- paste0(trimws(out), "\u2026")
    out
  }, character(1), USE.NAMES = FALSE)
}

# function adapted from rtransparent
rtransparent_coi <- function(splitted) {
  conflict <- "conflict of interest"
  conflicts <- "conflicts of interest"
  competing <- "competing interest"
  disclosure <- "disclosure"
  finance <- "competing financial interest"
  declare <- "declaration of interest"
  dual <- "duality of interest"

  is_conflict <- agrep(conflict, splitted, ignore.case = T)
  is_conflicts <- agrep(conflicts, splitted, ignore.case = T)
  is_competing <- agrep(competing, splitted, ignore.case = T)
  is_disclosure <- agrep(disclosure, splitted, ignore.case = T)
  is_finance <- agrep(finance, splitted, ignore.case = T)
  is_declare <- agrep(declare, splitted, ignore.case = T)
  is_dual <- agrep(dual, splitted, ignore.case = T)

  # Exclude financial disclosures
  if (length(is_disclosure) > 0) {
    a <- grep("financial disclosure", splitted[is_disclosure], ignore.case = T, invert = T)
    is_disclosure <- is_disclosure[a]
  }

  # Exclude mentions of COI that are not COI
  # Assume if no capital C, no mention of "no", no punctuation and no reported
  # then, this is NOT a mention of COI.
  the_conflicts <- unique(c(is_conflict, is_conflicts, is_competing))

  if (length(the_conflicts) > 0) {
    for (j in seq_along(the_conflicts)) {
      # No capital C (grepl(), not agrepl(): that allows one other letter, so
      # "conflict" passed as "Conflict", and reads a pattern as plain text).
      # Without spaces, as the reading can split a word ("Confl ict")
      is_capital <- grepl("Conflict|CONFLICT|Compet|COMPET", gsub("\\s", "", splitted[the_conflicts[j]]))
      # No mention of "no"
      is_no <- grepl("no.{0,20}(conflict|compet)", splitted[the_conflicts[j]], ignore.case = T)
      # No mention of authors (needed for 0245)
      is_author <- agrepl("author", splitted[the_conflicts[j]], ignore.case = T)
      # No punctuation after interests
      is_punctuation <-
        grepl("interest.{0,1}[.:;,]", splitted[the_conflicts[j]], ignore.case = T)
      # No mention of reporting after interests
      # ("I have a conflict of interest with ...", "we wish to disclose ...")
      is_report <- grepl("disclos|declar|\\b(I|we) have\\b|reported|mentioned|communicated|revealed|divulged|aired|voiced|expressed", splitted[the_conflicts[j]], ignore.case = T)

      if (!is_capital & !is_no & !is_punctuation & !is_report & !is_author) {
        the_conflicts[j] <- NA
      }
    }
    the_conflicts <- the_conflicts[!is.na(the_conflicts)]
  }

  index <- unique(c(the_conflicts, is_disclosure, is_finance, is_declare, is_dual)) |> sort()

  # Try to protect from mentions of words in other sections of text
  # If a hit ends with interest or starts with Disclosure, more likely to be COI
  vals <- c("interest.{0,1}:|Disclosure.{0,1}:")
  if (length(index) > 1) {
    a <- grep(vals, splitted[index], ignore.case = T)

    if (length(a) > 0) { # only do this if a hit was found
      index <- index[index >= index[min(a)]]
    }
  }

  # If in point form, sections are missed when they do not include the keywords.
  if (length(index) > 1 & any(diff(index) > 1)) {
    if (max(index) - min(index) < 10) { # Safeguard
      index <- seq(min(index), max(index), 1)
    }
  }

  coi_text <- splitted[index] |>
    unlist() |>
    paste(collapse = " ")

  # Identify text that may have been  missed because it was in a new line
  if (length(index) == 1) {
    no_stop_words <- gsub(" of ", " ", coi_text, ignore.case = T)
    if (length(strsplit(no_stop_words, " ")[[1]]) < 4) {
      # Only lines that exist are read: a heading as the last sentence made
      # nchar(NA) the condition, which stopped the module, and a read past
      # the end pasted "NA" into the statement (U97). The heading is then
      # used as found.
      n_lines <- length(splitted)
      if (!grepl("no", splitted[index], ignore.case = T) && index < n_lines) {
        if (nchar(splitted[index + 1]) == 0 && index + 2 <= n_lines) {
          index <- c(index, index + 2)
        } else {
          index <- c(index, index + 1)
        }
        new_str <- gsub("^.+(None.*$)", "\\1", splitted[index[2]])
        if (grepl("^.*\\.$", new_str) || index[2] >= n_lines) {
          # make sure this is a whole sentence
          coi_text <- paste(coi_text, new_str)
        } else {
          coi_text <- paste(coi_text, new_str, splitted[index[2] + 1])
        }
      }
    }
  }

  # Exclude other mentions of disclosure that are not disclosures of interest
  # e.g. Patient information disclosure
  # If no capital D and no mention of competing/conflicts, or None
  # then false positive
  # I am doing this after the above b/c things like Disclosure/n None. would not be captured otherwise
  if (length(is_disclosure) > 0 & length(the_conflicts) == 0) {
    # Capital D
    is_capital <- grepl("Disclos|DISCLOS", coi_text)
    # Mention of conflict/competing
    # (this uses only mentions of conflict/competing interest deemed relevant)
    is_compconf <- length(the_conflicts) > 0
    # Mention negation
    is_no_1 <- grepl("None|Nothing|No|Nil", coi_text)
    is_no_2 <- grepl("NONE|NOTHING|NO|NIL", coi_text)
    is_no <- any(c(is_no_1, is_no_2))
    # Punctuation
    # (disclose. needed for 0245)
    is_punctuation <- grepl("disclosure.{0,1}[.:;,]", coi_text, ignore.case = T)
    # Mention of author
    is_author <- grepl("Author.{0,2} [dD]isclo", coi_text)

    # Not the disclosure a study is about ("Disclosure of a concealed stigma
    # improved well-being."): a statement has a title ("Disclosures: ...",
    # "Disclosure The authors ..."), says that there is nothing to disclose, or
    # is about an author's interests
    says <- function(pattern) grepl(pattern, coi_text, ignore.case = TRUE, perl = TRUE)
    is_statement <- length(c(is_finance, is_declare, is_dual)) > 0 ||
      says(paste0("^\\W*(?:authors?\\W{0,2}s?\\s+)?disclosures?(?:\\s+statements?)?",
                  "\\s*(?:[:.]|$|(?-i:\\b(?:The|All|Both|None|No|Dr|Prof)\\b))")) ||
      says(paste0(.coi_nothing_to_disclose, "|\\b(?:none|nothing|nil)\\W*(?:[.;]|$)")) ||
      (says("\\b(?:authors?|drs?)\\b") && says(.coi_interest_words))

    if ((!is_capital & !is_compconf & !is_no & !is_punctuation & !is_author) | !is_statement) {
      index <- c()
      coi_text <- ""
    }
  }

  # Adjudicate presence of COI
  is_coi_pred <- length(index) > 0

  # Remove preceding text that is not relevant
  coi_text <-
    gsub( # lazy match to stop at first occurrence of a word
      "^.*?(Disclosure.*conflict.*$)|^.*?(Disclosure.*compet.*$)|^.*?(Declaration of Conflict.*$)|^.*?(Declaration of Interest.*$)|^.*?(Potential conflict.{0,1} of interest.*$)|^.*?(Conflict.*$)|^.*?(Competing.*$)", # disclosure may refer to financial disclosures
      "\\1\\2\\3\\4\\5\\6\\7",
      coi_text,
      fixed = F
    )

  # Capture disclosures that do not contain "conflict" but are relevant
  if (grepl("disclosure", coi_text, ignore.case = T)) {
    val <- "^.*conflict.*disclosure.*$|^.*compet.*disclosure.*$"
    if (!grepl(val, coi_text, ignore.case = T)) {
      coi_text <- gsub("^.*?(Disclosure.*$)", "\\1", coi_text, fixed = F)
    }
  }

  # If only None/No/Nothing appear, stop after the fullstop. One group for
  # all the endings: the replacement kept only groups 1-4 of 11, so "Nil.",
  # "No.", "None mentioned." and "Nothing to declare." became "" and the
  # statement was dropped (U95).
  coi_text <-
    gsub(
      "^(.+\\b(None|None disclosed|None reported|None declared|None mentioned|None aired|None communicated|None revealed|Nothing to declare|No|Nil)\\.).*$",
      "\\1",
      coi_text,
      fixed = F, ignore.case = T
    )

  # Correct statements with repeating sentences (e.g. 0036, 0405)
  # 0405 not fixed b/c it contains 3 slightly different versions - hard to fix
  new <- strsplit(coi_text, "\\. {0,1}")[[1]]
  if (length(new) > 1) {
    if (all(duplicated(new)[2:length(new)])) {
      coi_text <- paste0(new[1], ".")
    }
  }

  # If 'The authors declare no competing financial interests' appears, extract.
  # (solves e.g. 0077, 0098)
  # e.g. "no competing interests exist."
  val1 <- "^.*(The author.+no.*competing.+interest.*$)"
  val2 <- "^.*(The author.+no.*conflict.+interest.*$)"
  val3 <- "^.*(None of the author.+no.*competing.+interest.*$)"
  val4 <- "^.*(None of the author.+no.*conflict.+interest.*$)"
  val5 <- "^.*(No conflict.*$)"
  val6 <- "^.*(No competing.*$)"
  vals <- paste(val1, val2, val3, val4, sep = "|")
  if (grepl(vals, coi_text)) {
    # Make sure that we are not missing the title
    new_n <- lengths(regmatches(coi_text, gregexpr("[cC]ompeting|[cC]onflict", coi_text)))
    # Identify all statements that are not preceded by a title
    # and extract everything from "The author" onwards
    if (new_n == 1 & length(c(is_disclosure, is_declare, is_dual)) == 0) {
      coi_text <- gsub(vals, "\\1\\2\\3\\4\\5\\6", coi_text)
    }

    # Do not extract info after the last such sentence, if such info exists.
    # Only do this if "author" is mentioned once.
    # (e.g. 0089, 0097, 0137, 0231)
    if (lengths(regmatches(coi_text, gregexpr("author", coi_text))) < 2) {
      val1 <- "(^.*The author.+no.*competing.+interest.*?\\.) [A-Z].*$"
      val2 <- "(^.*The author.+no.*conflict.+interest.*?\\.) [A-Z].*$"
      val3 <- "(^.*All authors.+no.*conflict.+interest.*?\\.) [A-Z].*$"
      val4 <- "(^.*Both authors.+no.*conflict.+interest.*?\\.) [A-Z].*$"
      val5 <- "(^.*No conflicts of interest.{0,12}?\\.) [A-Z].*$"
      val6 <- "(^.*No conflicting.{0,12} interest.{0,12}?\\.) [A-Z].*$"
      val7 <- "(^.*No competing.{0,12} interest.{0,12}?\\.) [A-Z].*$"
      vals <- paste(val1, val2, val3, val4, val5, val6, val7, sep = "|")
      coi_text <- gsub(vals, "\\1\\2\\3\\4\\5\\6\\7", coi_text)
    }
  }

  trimws(coi_text)
}

#' The conflict-of-interest statement an article declares
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame: `paper_id` and `text`, a row per paper whose info
#'   table has a declared statement (a paper read from a publisher's XML)
#' @noRd
.coi_declared <- function(paper) {
  empty <- data.frame(paper_id = character(0), text = character(0))
  info <- tryCatch(paper_table(paper, "info"), error = function(e) NULL)
  if (!is.data.frame(info) || !all(c("paper_id", "coi_statement") %in% names(info))) return(empty)
  has <- !is.na(info$coi_statement) & nzchar(info$coi_statement)
  data.frame(paper_id = as.character(info$paper_id[has]), text = as.character(info$coi_statement[has]))
}
