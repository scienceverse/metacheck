#' Funding Check
#'
#' @description
#' Identify and extract funding statements.
#'
#' @details
#' The Funding Check module uses regular expressions to check sentences for words related to funding statements. It will return the sentences in which the funding statement was found.
#'
#' The funders an article declares, in a paper read from a publisher's XML or converted by bibr, count as a funding statement: each funder is listed with its DOI in the Crossref Funder Registry and its award numbers (`funders`; `summary_table$funder_n` and `award_n`).
#'
#' A notice about another article (a correction, an addendum, a retraction or an expression of concern, from the article type a publisher's XML declares) has no funding of its own: its light is "na", also when it contains funding text, since that text is about the article the notice concerns.
#'
#' A section whose heading names funding ("Funding", "Financial support", "Conflict of Interest and Funding") is a statement too, given with its heading: the words about funding are often only in the heading, above "None." or the name of a funder. Under a heading that also names another statement, the section counts only when its first paragraph names money or says that there is nothing to state. The funding statement a publisher's XML declares (`info$funding_statement`) is used when the search finds nothing. A list of author roles with "Funding acquisition" is not a funding statement.
#'
#' With `overinclusive = TRUE` the sentence search is looser: besides what the normal search finds, every sentence with a word for funding ("funded", "funding", "supported by", "financial support", ...) and a word for the work or the people ("study", "grant", "thank", ...) is returned; when a paper has such sentences in a funding, annex or acknowledgment section, only those of them are kept. The word "support" alone is not a word for funding. This gives more false positives, but is less likely to miss a statement. (Until version 0.5.1 this was the separate module `funding_check_oi`.)
#'
#' The function incorporates code from [rtransparent](https://github.com/serghiou/rtransparent), which is no longer maintained. For their validation, see [the paper](https://doi.org/10.1371/journal.pbio.3001107).
#'
#' @references
#' Serghiou, S., Contopoulos-Ioannidis, D. G., Boyack, K. W., Riedel, N., Wallach, J. D., & Ioannidis, J. P. (2021). Assessment of transparency indicators across the biomedical literature: How open is open?. PLoS biology, 19(3), e3001107. doi: 10.1371/journal.pbio.3001107
#'
#' Serghiou S (2025). _rtransparent: Identifies indicators of transparency_. R package version 0.2.5, commit d0d5dfe4b6c4e519d54e341436d4263fb05d84be, <https://github.com/serghiou/rtransparent>.
#'
#' @keywords general
#'
#' @import dplyr
#'
#' @author Daniel Lakens (\email{d.lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param overinclusive use the looser search, which returns more text but is less likely to miss a statement
#'
#' @returns a list
#'
funding_check <- function(paper, overinclusive = FALSE) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # table ----

  if (isTRUE(overinclusive)) {
    # the looser search: every sentence with a funding and a study term, and
    # every sentence the normal search finds, so that the looser search never
    # finds less than the normal one (#719)
    sentences <- paper |>
      text_search() |>
      dplyr::select(paper_id, text) |>
      dplyr::reframe(text = rtransparent_funding(text, collapse = FALSE), .by = paper_id)
    table <- dplyr::bind_rows(.funding_overinclusive(paper), sentences) |>
      dplyr::filter(!is.na(text) & nzchar(text)) |>
      dplyr::distinct()
  } else {
    table <- paper |>
      text_search() |>
      dplyr::select(paper_id, text) |>
      dplyr::summarise(text = rtransparent_funding(text), .by = paper_id) |>
      dplyr::filter(!is.na(text) & nzchar(text))
  }

  # A section whose heading names funding is the statement, with its heading
  # (see .funding_section_statement()): the words about funding are often only
  # in the heading, above "None." or the name of a funder and a grant number,
  # which the sentence search cannot see (#719: 131 of 150 Meta-Psychology
  # papers have such a heading). It is added to what the sentence search
  # found, which can be a statement elsewhere in the paper; the same text is
  # given once: the section is left out when the sentences found have all of
  # its text, and sentences that are part of the section are left out.
  from_section <- .funding_section_statement(paper)
  if (nrow(from_section)) {
    flat <- function(x) gsub("[^a-z0-9]", "", tolower(x))
    found <- vapply(from_section$paper_id, \(id) flat(paste(table$text[table$paper_id == id], collapse = " ")),
                    character(1))
    is_new <- !mapply(\(body, all) nzchar(all) && grepl(flat(body), all, fixed = TRUE),
                      from_section$body, found)
    from_section <- from_section[is_new, , drop = FALSE]
    in_section <- vapply(seq_len(nrow(table)), \(i) {
      bodies <- flat(from_section$body[from_section$paper_id == table$paper_id[i]])
      any(vapply(bodies, \(b) grepl(flat(table$text[i]), b, fixed = TRUE), logical(1)))
    }, logical(1))
    table <- dplyr::bind_rows(table[!in_section, , drop = FALSE],
                              from_section[, c("paper_id", "text"), drop = FALSE])
  }

  # The statement the article declares (a paper read from a publisher's XML
  # has it in `info$funding_statement`) wins over a search that found nothing:
  # it is the statement, as in coi_check (#719: 15 of 1,843 Psychological
  # Science papers had "no funding statement" although the XML declares one).
  declared <- .funding_declared_statement(paper)
  from_text <- unique(table$paper_id)
  only_meta <- declared[!declared$paper_id %in% from_text, , drop = FALSE]
  if (nrow(only_meta)) table <- dplyr::bind_rows(table, only_meta)

  # the funders the article declares ----
  # A paper read from a publisher's XML (or converted by bibr) has a funding
  # table: each funder, with its DOI in the Crossref Funder Registry and the
  # award numbers when the publisher gives them. A publisher can name the
  # funders only there (Wiley), without a sentence the search above finds: of
  # 58 British Ecological Society papers with declared funders, 10 had "no
  # funding statement". Declared funders count as a funding statement.
  funders <- .funding_declared(paper)

  # summary_table ----
  ids <- paper_id(paper)
  summary_table <- data.frame(paper_id = ids)
  summary_table$funding_found <- ids %in% table$paper_id | ids %in% funders$paper_id
  # where the answer is from: the sentence found ("text"), the statement or
  # the funders the article declares ("metadata"), or "both"; NA when neither
  in_text <- ids %in% from_text
  in_meta <- ids %in% funders$paper_id | ids %in% declared$paper_id
  summary_table$funding_source <- ifelse(in_text & in_meta, "both",
                                         ifelse(in_meta, "metadata", ifelse(in_text, "text", NA_character_)))
  summary_table$funder_n <- vapply(ids, \(id) sum(funders$paper_id %in% id), integer(1), USE.NAMES = FALSE)
  summary_table$award_n <- vapply(ids, \(id) sum(lengths(funders$award_ids[funders$paper_id %in% id])),
                                  integer(1), USE.NAMES = FALSE)

  # a notice about another article (a correction, a retraction) reports no
  # study, so it has no funding of its own: it is "na", not red, without a
  # statement, and "na", not green, with funding text, because that text
  # corrects or repeats the statement of the article the notice is about
  # (see .paper_notice()). In a list each paper is a notice or not: the light
  # and the report are those of the papers that are not notices, and "na"
  # when every paper is one.
  notice <- .paper_notice(paper)
  summary_table$notice <- unname(notice[summary_table$paper_id])
  is_notice <- !is.na(summary_table$notice)
  counted <- if (all(is_notice)) ids else ids[!is_notice]
  table_shown <- table[table$paper_id %in% counted, , drop = FALSE]
  funders_shown <- funders[funders$paper_id %in% counted, , drop = FALSE]

  # traffic light ----
  tl <- ifelse(nrow(table_shown) || nrow(funders_shown), "green", "red")

  # report ----
  # summary_text ----
  report_funders <- NULL
  if (nrow(funders_shown)) {
    shown <- data.frame(
      Funder = funders_shown$funder,
      "Funder Registry" = ifelse(is.na(funders_shown$funder_doi), "",
                                 sprintf("<a href='https://doi.org/%s' target='_blank'>%s</a>",
                                         funders_shown$funder_doi, funders_shown$funder_doi)),
      "Award numbers" = vapply(funders_shown$award_ids, \(a) paste(a, collapse = ", "), character(1)),
      check.names = FALSE)
    report_funders <- c(
      sprintf("The article's metadata names %d funder%s:", nrow(funders_shown), plural(nrow(funders_shown))),
      scroll_table(shown, maxrows = 10))
  }
  if (nrow(table_shown)) {
    report <- c(
      "The following funding statement was detected:",
      scroll_table(table_shown$text),
      report_funders
    )
    summary_text <- "A funding statement was detected."
  } else if (nrow(funders_shown)) {
    report <- c(
      "No funding statement was detected in the text, but the article's metadata names its funders.",
      report_funders)
    summary_text <- "The article's metadata names its funders; no funding statement was detected in the text."
  } else {
    report <- "No funding statement was detected. Consider adding one."
    summary_text <- "No funding statement was detected."
  }
  if (all(is_notice)) {
    if (tl == "red") {
      summary_text <- if (length(ids) == 1)
        sprintf("No funding statement was detected; this is %s, where none is expected.", notice) else
        sprintf("No funding statement was detected; all %d papers are notices about another article, where none is expected.", length(ids))
      report <- summary_text
    } else {
      summary_text <- if (length(ids) == 1)
        sprintf("This is %s: the funding it names is that of the article it is about, so it is not checked.", notice) else
        sprintf("All %d papers are notices about another article: the funding they name is that of the articles they are about, so it is not checked.", length(ids))
      report <- c(summary_text, report)
    }
    tl <- "na"
  } else if (any(is_notice)) {
    report <- c(report, sprintf(
      "Not counted: %d paper%s %s a notice about another article (a correction, a retraction), where no funding statement is expected (%s).",
      sum(is_notice), plural(sum(is_notice)), plural(sum(is_notice), "is", "are"),
      paste(summary_table$paper_id[is_notice], collapse = ", ")))
  }

  # return list ----
  list(
    table = table,
    # the funders the article declares: paper_id, funder, funder_doi (its DOI
    # in the Crossref Funder Registry) and award_ids
    funders = funders,
    summary_table = summary_table,
    na_replace = list(funding_found = FALSE),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

# The looser search of `overinclusive = TRUE`: all sentences with both a
# funding and a study term.
.funding_overinclusive <- function(paper) {
  # The bare word "support" is not about funding: of the papers this search
  # found beyond the normal one, 35 to 66% had no funding word at all ("Three
  # studies provide support for our interpretation", "Additional supporting
  # information can be found online"; #719). It counts with a word that names
  # a giver or money. "Funding acquisition" is a role of an author, not a
  # statement.
  pattern_fund <- c(
    "funder",
    "funded",
    "funding(?! acquisition)",
    "financed",
    "supported (in part |partly |partially |jointly |financially |generously )?(by|from|through)",
    "support (from|of|for|through)",
    "financial(ly)? support",
    "(fellowship|scholarship|grant) support",
    "sponsored by"
  )
  pattern_study <- c(
    "work",
    "study",
    "studies",
    "research",
    "manuscript",
    "collaboration",
    "paper",
    "article",
    "project",
    "program",
    "grant",
    "award",
    "fellowship",
    "scholarship",
    "stipend",
    # other common words
    "none",
    "author",
    "declare",
    "thank",
    "acknowledge"
  )

  # if more than 1 per ID, favour those in specific sections
  # metacheck's section type is "acknowledgment"; with only the British
  # spelling, acknowledgment sections were not favoured (U105)
  likely_section <- c("funding", "annex", "acknowledgement", "acknowledgment")

  paper |>
    # one pattern, so that the text is searched once
    text_search(paste(pattern_fund, collapse = "|"), perl = TRUE) |>
    text_search(pattern_study) |>
    dplyr::filter(
      !any(section_type %in% likely_section) |
        section_type %in% likely_section,
      .by = paper_id
    ) |>
    dplyr::select(paper_id, text)
}

#' The funders a paper declares
#'
#' The rows of a paper's funding table that name a funder. A paper read from
#' Grobid's TEI has no such table.
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame: `paper_id`, `funder`, `funder_doi` and `award_ids`
#'   (a list of character vectors)
#' @noRd
.funding_declared <- function(paper) {
  empty <- data.frame(paper_id = character(0), funder = character(0), funder_doi = character(0))
  empty$award_ids <- list()
  f <- tryCatch(paper_table(paper, "funding"), error = \(e) NULL)
  if (!is.data.frame(f) || !nrow(f) || !all(c("paper_id", "funder") %in% names(f))) return(empty)
  f <- f[!is.na(f$funder) & nzchar(f$funder), , drop = FALSE]
  if (!nrow(f)) return(empty)
  out <- data.frame(paper_id = as.character(f$paper_id), funder = as.character(f$funder),
                    funder_doi = as.character(f[["funder_doi"]] %||% rep(NA_character_, nrow(f))))
  awards <- f[["award_ids"]] %||% rep(list(character(0)), nrow(f))
  out$award_ids <- lapply(awards, \(a) { a <- as.character(unlist(a)); a[!is.na(a) & nzchar(a)] })
  out
}

#' The funding statement an article declares
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame: `paper_id` and `text`, a row per paper whose info
#'   table has a declared statement (a paper read from a publisher's XML)
#' @noRd
.funding_declared_statement <- function(paper) {
  empty <- data.frame(paper_id = character(0), text = character(0))
  info <- tryCatch(paper_table(paper, "info"), error = function(e) NULL)
  if (!is.data.frame(info) || !all(c("paper_id", "funding_statement") %in% names(info))) return(empty)
  has <- !is.na(info$funding_statement) & nzchar(trimws(info$funding_statement))
  data.frame(paper_id = as.character(info$paper_id[has]), text = as.character(info$funding_statement[has]))
}

# The statement of each paper with a section whose heading names funding
# ("Funding", "Funding information", "Financial support", "Sources of
# funding"), alone or with other statements ("Conflict of Interest and
# Funding", "Acknowledgements and funding"): the heading and the section's
# first paragraph (`text`) and that paragraph alone (`body`), per section
# (paper_id, text, body); no rows when there is none. Modelled on
# .coi_section_statement() of coi_check. The heading is compared without its
# spaces, as the reading of a PDF often splits its letters ("F U N D I N G").
# Under a heading that names funding only, any paragraph is the statement
# ("None.", "Ghent University 01P05517."). Under a heading that also names
# another statement, the paragraph must name money or say that there is
# nothing to state: "The authors declare no conflict of interest." under
# "Conflict of Interest and Funding" says nothing about funding (#719).
.funding_section_statement <- function(paper) {
  none <- data.frame(paper_id = character(0), text = character(0), body = character(0))
  sec <- tryCatch(paper_table(paper, "section"), error = function(e) NULL)
  if (is.null(sec) || !nrow(sec) || !all(c("header", "section_id") %in% names(sec))) return(none)
  head_flat <- gsub("[^a-z]", "", tolower(sec$header))
  head_flat[is.na(sec$header)] <- ""
  fund <- paste0("(?:(?:declaration|statement|disclosure|sources?|roleofthe)of)?",
                 "(?:funding|financialsupport|financialdisclosures?|funders?|grantsupport)",
                 "(?:sources?|information|statements?|details|disclosures?|declarations?)?")
  other <- paste0("(?:(?:declarations?|statements?|disclosures?)of)?",
                  "(?:conflicts?of(?:competing)?interests?|(?:competing|conflicting)interests?|",
                  "acknowledge?ments?|disclosures?|declarations?|authors?notes?|",
                  "authors?contributions?|dataavailability|openpractices|ethics|ethicalapproval)",
                  "(?:statements?)?")
  part <- paste0("(?:", fund, "|", other, ")")
  only_fund <- grepl(paste0("^", fund, "$"), head_flat, perl = TRUE)
  combined <- !only_fund & grepl(paste0("^", part, "(?:and", part, ")*$"), head_flat, perl = TRUE) &
    grepl(fund, head_flat, perl = TRUE)
  keep <- which(only_fund | combined)
  if (!length(keep)) return(none)
  tx <- paper_table(paper, "text")
  out <- lapply(keep, function(i) {
    rows <- tx$paper_id == sec$paper_id[i] & tx$section_id %in% sec$section_id[i]
    # the section's first paragraph only: the reading often lets the section
    # run on into a publisher's notice or an appendix (see coi_check)
    if ("paragraph_id" %in% names(tx) && any(rows)) {
      first_par <- min(tx$paragraph_id[rows], na.rm = TRUE)
      if (is.finite(first_par)) rows <- rows & tx$paragraph_id %in% first_par
    }
    body <- tx$text[rows]
    body <- trimws(paste(body[!is.na(body)], collapse = " "))
    if (!nzchar(body)) return(NULL)
    if (combined[i] &&
        !grepl(paste0("\\b(fund\\w*|grants?|financed|financial(ly)?\\s+support\\w*|sponsor\\w*|",
                      "awards?|awarded|fellowships?|scholarships?|stipends?)\\b|",
                      "\\bsupported\\s+(in\\s+part\\s+)?(by|through|from)\\b|",
                      "^\\W*(none|nothing|n/?a|not applicable)\\b[^.]{0,15}\\.?$"),
               body, ignore.case = TRUE, perl = TRUE))
      return(NULL)
    data.frame(paper_id = as.character(sec$paper_id[i]),
               text = trimws(paste(trimws(sec$header[i]), body)), body = body)
  })
  out <- Filter(Negate(is.null), out)
  if (!length(out)) return(none)
  do.call(rbind, out)
}

# Code from rtransparent ----

rtransparent_funding <- function(text, collapse = TRUE) {
  # "Funding acquisition" is a role in a list of author contributions (CRediT),
  # not a statement: the search does not see these words, so a sentence with
  # only a list of roles is not found, and a sentence with a statement still
  # is (#719: 34 of 1,843 Psychological Science papers had a statement only
  # by such a list). The sentences are returned as they were.
  original <- text
  text <- gsub("\\bfunding\\s+acquisition\\b", "", text, ignore.case = TRUE, perl = TRUE)

  index <- integer()
  disclosure <- integer()
  diff <- integer()

  # Index sets (any)
  index_any <- list()
  index_any[["support_1"]] <- get_support_1(text)
  index_any[["support_3"]] <- get_support_3(text)
  index_any[["support_4"]] <- get_support_4(text)
  index_any[["support_5"]] <- get_support_5(text)
  index_any[["support_6"]] <- get_support_6(text)
  index_any[["support_7"]] <- get_support_7(text)
  index_any[["support_8"]] <- get_support_8(text)
  index_any[["support_9"]] <- get_support_9(text)
  index_any[["support_10"]] <- get_support_10(text)
  index_any[["developed_1"]] <- get_developed_1(text)
  index_any[["received_1"]] <- get_received_1(text)
  index_any[["received_2"]] <- get_received_2(text)
  index_any[["recipient_1"]] <- get_recipient_1(text)
  index_any[["authors_1"]] <- get_authors_1(text)
  index_any[["authors_2"]] <- get_authors_2(text)
  index_any[["thank_1"]] <- get_thank_1(text)
  index_any[["thank_2"]] <- get_thank_2(text)
  index_any[["fund_1"]] <- get_fund_1(text)
  index_any[["fund_2"]] <- get_fund_2(text)
  index_any[["fund_3"]] <- get_fund_3(text)
  index_any[["supported_1"]] <- get_supported_1(text)
  index_any[["financial_1"]] <- get_financial_1(text)
  index_any[["financial_2"]] <- get_financial_2(text)
  index_any[["financial_3"]] <- get_financial_3(text)
  index_any[["grant_1"]] <- get_grant_1(text)
  index_any[["french_1"]] <- get_french_1(text)
  index_any[["common_1"]] <- get_common_1(text)
  index_any[["common_2"]] <- get_common_2(text)
  index_any[["common_3"]] <- get_common_3(text)
  index_any[["common_4"]] <- get_common_4(text)
  index_any[["common_5"]] <- get_common_5(text)
  index_any[["common_6"]] <- get_common_6(text)
  index_any[["common_7"]] <- get_common_7(text)
  index_any[["acknow_1"]] <- get_acknow_1(text)
  index_any[["disclosure_1"]] <- get_disclosure_1(text)
  index_any[["disclosure_2"]] <- get_disclosure_2(text)

  index <- sort(unique(unlist(index_any)))

  # Remove potential mistakes (absence)
  if (length(index) > 0) {
    is_absent <- negate_absence_1(text[index])
    index <- index[!is_absent]
  }

  # Identify potentially missed signals within Acknowledgements
  index_fund <- list()
  if (length(index) == 0) {
    from <- .where_acknows_txt(text)
    to <- .where_refs_txt(text) - 1
    if (length(from) > 0 && length(to) > 0) {
      diff <- to - from
      if (diff < 0) {
        to <- min(length(text), from + 100)
        diff <- to - from
      }
      if (diff <= 100) {
        index_fund[["fund"]] <- get_fund_acknow(text[from:to])
        index_fund[["project"]] <- get_project_acknow(text[from:to])
        adjusted <- unlist(index_fund) + (from - 1)
        index <- adjusted
      }
    }
  }

  index <- sort(unique(index))
  # each sentence found, or all of them as one text
  if (!isTRUE(collapse)) return(original[index])
  paste(original[index], collapse = " ")
}

## Utilities -------------------------------

# Cache for synonyms to avoid recomputing
.syn_cache <- new.env(parent = emptyenv())

.create_synonyms <- function() {
  if (!is.null(.syn_cache$syn)) {
    return(.syn_cache$syn)
  }

  synonyms <- list()

  synonyms[["txt"]] <- "[a-zA-Z0-9\\s,()\\[\\]/:-]*" # order matters

  synonyms[["This"]] <- c("This", "These", "The", "Our", "All")
  synonyms[["This_singular"]] <- c("This", "The", "Our")
  synonyms[["These"]] <- c("These", "Our", "Research", "All")
  synonyms[["this"]] <- c("[Tt]his", "[Tt]hese", "[Tt]he", "[Oo]ur")
  synonyms[["this_singular"]] <- c("this", "the")
  synonyms[["these"]] <- c("these")

  synonyms[["is"]] <- c("is", "are", "was", "were", "been")
  synonyms[["is_singular"]] <- c("is", "was", "have", "has")
  synonyms[["are"]] <- c("are", "were", "have", "had")
  synonyms[["have"]] <- c("have", "has", "had")
  synonyms[["is_have"]] <- c(synonyms[["is"]], synonyms[["have"]])

  synonyms[["We"]] <- c("We")

  synonyms[["by"]] <- c("by", "from", "within", "under")
  synonyms[["and"]] <- c("and", "&", "or")
  synonyms[["for"]] <- c("for")
  synonyms[["of"]] <- c("of", "about")
  synonyms[["for_of"]] <- c(synonyms[["for"]], synonyms[["of"]])

  synonyms[["no"]] <- c("[Nn]o", "[Nn]il", "[Nn]one", "[Nn]othing")
  synonyms[["No"]] <- c("N(?i)o(?-i)", "N(?i)il(?-i)", "N(?i)one(?-i)", "N(?i)othing(?-i)")
  synonyms[["not"]] <- c("not")

  synonyms[["author"]] <- c(
    "author(|s|\\(s\\))", "researcher(|s|\\(s\\))",
    "investigator(|s|\\(s\\))", "scientist(|s|\\(s\\))"
  )

  synonyms[["research"]] <- c(
    "[Ww]ork(|s)", "[Rr]esearch", "[Ss]tud(y|ies)", "[Pp]roject(|s)",
    "[Tt]rial(|s)", "[Pp]ublication(|s)", "[Rr]eport(|s)", "[Pp]rogram(|s)",
    "[Pp]aper(|s)", "[Mm]anuscript(|s)", "[Aa]nalys(is|es)", "[Ii]nvestigation(|s)",
    "[Pp]rotocol(|s)", "[Cc]ohort(|s)", "[Cc]ollaboration(|s)"
  )
  synonyms[["research_strict"]] <- c(
    "[Ww]ork(|s)", "[Rr]esearch", "[Ss]tud(y|ies)", "[Pp]roject(|s)",
    "[Tt]rial(|s)", "[Pp]rogram(|s)", "[Aa]nalys(is|es)", "[Ii]nvestigation(|s)",
    "[Pp]rotocol(|s)", "[Cc]ohort(|s)", "[Cc]ollaboration(|s)"
  )
  synonyms[["research_lower"]] <- c(
    "work(|s)", "research", "stud(y|ies)", "project(|s)", "trial(|s)",
    "publication(|s)", "report(|s)", "program(|s)", "paper(|s)",
    "manuscript(|s)", "analys(is|es)", "investigation(|s)", "protocol(|s)",
    "cohort(|s)", "collaboration(|s)"
  )
  synonyms[["research_lower_strict"]] <- c(
    "work(|s)", "research", "stud(y|ies)", "project(|s)", "trial(|s)",
    "program(|s)", "analys(is|es)", "investigation(|s)", "protocol(|s)",
    "cohort(|s)", "collaboration(|s)"
  )
  synonyms[["Research"]] <- c(
    "Work(|s)", "Research", "Stud(y|ies)", "Project(|s)", "Trial(|s)",
    "Publication(|s)", "Report(|s)", "Program(|s)", "Paper(|s)",
    "Manuscript(|s)", "Analys(is|es)", "Investigation(|s)"
  )
  synonyms[["Research_strict"]] <- c(
    "Work(|s)", "Research", "Stud(y|ies)", "Project(|s)", "Trial(|s)",
    "Program(|s)", "Analys(is|es)", "Investigation(|s)"
  )
  synonyms[["research_singular"]] <- c(
    "[Ww]ork", "[Rr]esearch", "[Ss]tudy", "[Pp]roject", "[Tt]rial",
    "[Pp]ublication", "[Rr]eport", "[Pp]rogram", "[Pp]aper",
    "[Mm]anuscript", "[Aa]nalysis", "[Ii]nvestigation"
  )
  synonyms[["researches"]] <- c(
    "[Ww]orks", "[Ss]tudies", "[Pp]rojects", "[Tt]rials", "[Pp]ublications",
    "[Rr]eports", "[Pp]rograms", "[Pp]apers", "[Mm]anuscripts",
    "[Aa]nalyses", "[Ii]nvestigations"
  )

  synonyms[["funder"]] <- c("[Ff]under", "[Ss]ponsor", "[Ss]upporter")
  synonyms[["funds"]] <- c("[Ff]und(|s)", "[Ff]unding", "[Ss]elf-funding")
  synonyms[["funded"]] <- c(
    "[Ff]unded", "[Ss]elf-funded", "[Ff]inanced", "[Ss]upported",
    "[Ss]ponsored", "[Rr]esourced", "[Aa]ided"
  )
  synonyms[["funding"]] <- c(
    "[Ff]unding", "[Ff]unds", "[Ss]elf-funding", "[Ff]und support(|s)",
    "[Ss]upport", "[Ss]ponsorship", "\\b[Aa]id", "[Rr]esources"
  )
  synonyms[["funded_funding"]] <- c(synonyms[["funded"]], synonyms[["funding"]])
  synonyms[["funding_financial"]] <- c(synonyms[["funding"]], "[Ff]inancial")

  synonyms[["funding_title"]] <- c(
    "F(?i)unding(?-i)", "F(?i)unding/Support(?-i)", "F(?i)unding source(|s)(?-i)",
    "S(?i)ource(|s) of funding(?-i)", "F(?i)unding source(|s) for the stud(y|ies)(?-i)",
    "F(?i)unding information(?-i)", "F(?i)unding statement(|s)(?-i)",
    "S(?i)upport statement(|s)(?-i)", "S(?i)ource(|s) of support(|s)(?-i)",
    "S(?i)ource(|s) of funding(?-i)",
    "F(?i)unding and (|potential )(conflict(|s)|competing) (|of )interest(|s)(?-i)"
  )

  synonyms[["financial"]] <- c(
    "[Ff]inancial support(|s)", "[Ff]inancial source(|s)",
    "[Ff]inancial or other support(|s)", "[Ff]inancial assistance",
    "[Ff]inancial aid(|s)", "[Ff]inancial sponsorship(|s)",
    "[Ff]inancial support(|s) and sponsorship(|s)",
    "[Gg]rant support(|s)", "[Gg]rant assistance", "[Gg]rant aid(|s)",
    "[Gg]rant sponsorship(|s)"
  )

  synonyms[["financial_title"]] <- c(
    "F(?i)inancial support(|s)(?-i)", "F(?i)inancial source(|s)(?-i)",
    "S(?i)ource(|s) of financial support(|s)(?-i)", "F(?i)inancial or other support(|s)(?-i)",
    "F(?i)inancial assistance(?-i)", "F(?i)inancial aid(?-i)",
    "F(?i)inancial sponsorship(|s)(?-i)",
    "F(?i)inancial support(|s) and sponsorship(|s)(?-i)",
    "F(?i)inancial source(|s) for the stud(y|ies)(?-i)",
    "F(?i)inancial information(?-i)", "F(?i)inancial statement(|s)(?-i)",
    "F(?i)inanciamento(?-i)"
  )

  synonyms[["any_title"]] <- c(
    synonyms[["funding_title"]], synonyms[["financial_title"]],
    "G(?i)rant(|s)(?-i)", "G(?i)rant sponsor(|s|ship(|s))(?-i)",
    "G(?i)rant support(|s)(?-i)", "G(?i)rant assistance(?-i)", "G(?i)rant aid(|s)(?-i)"
  )

  synonyms[["disclosure_title"]] <- c(
    "F(?i)unding disclosure(|s)(?-i)", "F(?i)inancial disclosure(|s)(?-i)",
    "F(?i)inancial declaration(|s)(?-i)",
    "F(?i)inancial (&|and) competing interests disclosure(|s)(?-i)",
    "F(?i)inancial (&|and) competing interests declaration(|s)(?-i)",
    "D(?i)isclosure(|s)(?-i)", "D(?i)eclaration(|s)(?-i)"
  )

  synonyms[["support"]] <- c("[Ss]upport(|s)", "\\b[Aa]id(|s)", "[Aa]ssistance", "[Ss]ponsorship(|s)")
  synonyms[["support_only"]] <- c("[Ss]upport(|s)")
  synonyms[["Supported"]] <- c("Supported")

  synonyms[["award"]] <- c(
    "[Gg]rant(|s)", "(?<![Ss]pecialty) [Ff]ellowship(|s)", "[Aa]ward(|s|ing)",
    "[Ss]cholar(|s|ship|ships)", "[Ee]ndowment(|s)", "[Ss]tipend(|s)", "[Bb]ursar(y|ies)"
  )

  synonyms[["grant_title"]] <- c(
    "G(?i)rant(|s)(?-i)", "G(?i)rant sponsor(|s|ship(|s))(?-i)",
    "G(?i)rant support(|s)(?-i)", "G(?i)rant assistance(?-i)", "G(?i)rant aid(|s)(?-i)",
    "^[A-Z]\\w+ grant sponsor(|s|ship(|s))(?-i)"
  )

  synonyms[["funds_award_financial"]] <- c(synonyms[["funds"]], synonyms[["financial"]], synonyms[["award"]])
  synonyms[["funding_financial_award"]] <- c(synonyms[["funding"]], synonyms[["financial"]], synonyms[["award"]])

  synonyms[["receive"]] <- c("received", "own(|s)", "hold(|s)", "ha(s|ve)", "charged", "invent(ed|or|ors)", "declare")
  synonyms[["received"]] <- c(
    "[Rr]eceived", "[Aa]ccepted", "[Aa]cquired", "[Pp]rovided", "[Gg]ranted",
    "[Aa]warded", "[Gg]iven", "[Oo]ffered", "[Aa]llotted", "[Dd]isclosed",
    "[Dd]eclared", "[Ss]upplied", "[Pp]resented"
  )
  synonyms[["received_strict"]] <- c("[Rr]eceived", "[Aa]ccepted", "[Aa]cquired", "[Gg]iven", "[Oo]ffered", "[Dd]isclose(|d)", "[Dd]eclare(|d)")

  synonyms[["recipient"]] <- c("[Rr]ecipient(|s)", "[Aa]wardee(|s)", "[Gg]rantee(|s)")

  synonyms[["provide"]] <- c("provid(ed|ing)", "g(ave|iving)", "award(ed|ing)")

  synonyms[["thank"]] <- c("[Tt]hank(|ful)", "[Aa]cknowledge", "[Dd]isclose", "[Gg]rateful")

  synonyms[["info"]] <- c("info(|rmation)\\b", "detail(|s)", "particulars", "data\\b", "material\\b")

  synonyms[["acknowledge"]] <- c("acknowledge", "recognize", "disclose", "declare", "report", "appreciate")
  synonyms[["acknowledged"]] <- c("acknowledged", "recognized", "disclosed", "declared", "reported", "appreciated")

  # typos fixed: "Ffoundation", "[Pp]papers" (above), "L(?i)terature",
  # "B(?i)ibliograpy" never matched, and "Conflicting financial intere" left
  # caseless matching on for the later patterns (U104)
  synonyms[["foundation"]] <- c(
    "Foundation(|s)", "Institut(e|es|ution)", "Universit", "Universit(y|ies)",
    "Academ(y|ies)", "Ministr(y|ies)", "[Gg]overnment(|s)", "Council(|s)",
    "National", "NIH", "NSF", "HHMI", "Trust(|s)", "Association(|s)",
    "Societ(y|ies)", "College(|s)", "Commission(|s)", "Center(|s)",
    "[Oo]ffice(|s)", "[Pp]rogram(|s)", "[Aa]lliance(|s)", "[Aa]gency"
  )
  synonyms[["foundation_award"]] <- c(synonyms[["foundation"]], synonyms[["award"]])

  synonyms[["References"]] <- c(
    "R(?i)eferences(?-i)", "L(?i)iterature(?-i)", "L(?i)iterature Cited(?-i)",
    "N(?i)otes and References(?-i)", "W(?i)orks Cited(?-i)", "^C(?i)itations(?-i)",
    "B(?i)ibliography(?-i)", "B(?i)ibliographic references(?-i)", "R(?i)eferences and recommended reading(?-i)"
  )

  synonyms[["Methods"]] <- c(
    ".{0,4}M(?i)ethod(|s)(?-i)", ".{0,4}O(?i)nline method(|s)(?-i)",
    ".{0,4}M(?i)aterial(|s) and Method(|s)(?-i)", ".{0,4}M(?i)aterial(|s)/Method(|s)(?-i)",
    ".{0,4}M(?i)ethod(|s) and Material(|s)(?-i)", ".{0,4}M(?i)ethod(|s)/Material(|s)(?-i)",
    ".{0,4}S(?i)ubjects and method(|s)(?-i)", ".{0,4}P(?i)atients and method(|s)(?-i)",
    ".{0,4}P(?i)articipants and method(|s)(?-i)", ".{0,4}M(?i)ethods and preliminary analysis(?-i)",
    ".{0,4}E(?i)xperimental section(?-i)", ".{0,4}M(?i)ethodology(?-i)",
    ".{0,4}M(?i)etodologia(?-i)", ".{0,4}M(?i)etodologie(?-i)"
  )
  synonyms[["Abstract"]] <- c("Abstract", "Synopsis", "Summary")
  synonyms[["Introduction"]] <- c("Introduction", "Background")
  synonyms[["Results"]] <- c("Results", "Findings")
  synonyms[["Conclusion"]] <- c("Conclusion", "Interpretation")

  synonyms[["sources"]] <- c("source(|s)")
  synonyms[["register"]] <- c("register")
  synonyms[["registered"]] <- c("registered")
  synonyms[["registration"]] <- c("registration")
  synonyms[["registry"]] <- c("[Rr]egistr(y|ies)")
  synonyms[["registered_registration"]] <- c(synonyms[["registered"]], synonyms[["registration"]])

  synonyms[["conflict_title"]] <- c(
    "C(?i)onflict(|s) of interest(|s)(?-i)",
    "C(?i)onflict(|s) of interest(|s) declaration(?-i)",
    "C(?i)onflicting interest(|s)(?-i)",
    "C(?i)onflicting interest(|s) declaration(?-i)",
    "C(?i)onflicting financial interest(|s)(?-i)",
    "C(?i)onflicting of interest(|s)(?-i)",
    "C(?i)onflits d'int(?-i)",
    "C(?i)onflictos de Inter(?-i)",
    "C(?i)ompeting interest(|s)(?-i)",
    "C(?i)ompeting interest(|s) declaration(?-i)",
    "C(?i)ompeting of interest(|s)(?-i)",
    "C(?i)ompeting financial interest(|s)(?-i)",
    "D(?i)eclaration of interest(|s)(?-i)",
    "D(?i)eclaration of conflicting interest(|s)(?-i)",
    "D(?i)uality of interest(|s)(?-i)",
    "S(?i)ource(|s) of bias(?-i)",
    "F(?i)unding and (|\\w+ )(conflict(|s)|competing) (|of )interest(|s)(?-i)"
  )

  synonyms[["conflict_title_strict"]] <- c(
    "(|\\w+ )C(?i)onflict(|s) of interest(|s)(?-i)(| \\(?COI\\)?| \\w+)",
    "(|\\w+ )C(?i)onflicting interest(|s)(?-i)(| \\(?COI\\)?| \\w+)",
    "(|\\w+ )C(?i)onflicting financial interest(|s)(?-i)(| \\w+)",
    "(|\\w+ )C(?i)onflicting of interest(|s)(?-i)(| \\(?COI\\)?| \\w+)",
    "(|\\w+ )C(?i)onflits d'int(?-i)",
    "(|\\w+ )C(?i)onflictos de Inter(?-i)",
    "(|\\w+ )C(?i)ompeting interest(|s)(?-i)(| \\w+)",
    "(|\\w+ )C(?i)ompeting of interest(|s)(?-i)(| \\(?COI\\)?| \\w+)",
    "(|\\w+ )C(?i)ompeting financial interest(|s)(?-i)(| \\w+)",
    "D(?i)eclaration of interest(|s)(?-i)(| \\w+)",
    "D(?i)eclaration of conflicting interest(|s)(?-i)",
    "D(?i)uality of interest(|s)(?-i)(| \\w+)",
    "(|\\w+ )S(?i)ource(|s) of bias(?-i)(| \\w+)",
    "F(?i)unding and (|\\w+ )(conflict(|s)|competing) (|of )interest(|s)(?-i)"
  )

  synonyms[["conflict"]] <- c("[Cc]onflict(|ing)(|s)", "[Cc]ompet(e|ing)", "source(|s) of bias", "[Cc]onflits", "[Cc]onflictos")
  synonyms[["disclose"]] <- c("disclose(|s)", "declare(|s)", "state(|s)", "disclaim(|s)", "report(|s)", "acknowledge(|s)")
  synonyms[["disclosure"]] <- c("disclosure", "declaration", "statement", "disclaimer", "acknowledgement", "reporting")

  synonyms[["disclosure_coi_title"]] <- c(
    "F(?i)inancial disclosure(|s)(?-i)", "F(?i)inancial declaration(|s)(?-i)",
    "F(?i)inancial (&|and) competing interests disclosure(|s)(?-i)",
    "F(?i)inancial (&|and) competing interests declaration(|s)(?-i)",
    "D(?i)isclosure(|s)(?-i)", "D(?i)eclaration(|s)(?-i)"
  )

  synonyms[["no_financial_disclosure"]] <- c(
    "[Nn]othing to (disclose|declare|report|acknowledge)",
    "[Nn]o financial disclosure(|s)",
    "[Nn]o [a-z]+ financial disclosure(|s)",
    "[Nn]o [a-z]+ [a-z]+ financial disclosure(|s)"
  )

  synonyms[["commercial"]] <- c("commercial(|ly)", "financial(|y)")
  synonyms[["commercial_strict"]] <- c("commercial(|ly)")

  synonyms[["relationship"]] <- c("relation(|s|ship(|s))", "connection(|s)", "association(|s)", "involvement(|s)", "tie(|s)", "contract(|s)")
  synonyms[["relationship_strict"]] <- c("relation(|s|ship(|s))", "connection(|s)", "association(|s)", "involvement(|s)", "tie(|s)")
  synonyms[["related_adjectives"]] <- c("related", "connected", "associated", "involved", "tied")

  synonyms[["interests"]] <- c("gain(|s)", "benefit(|s)", "interest(|s)")
  synonyms[["stock"]] <- c("stock(|s)", "shares", "bonds")
  synonyms[["fees"]] <- c("fe(e|es)", "compensation", "payment", "honorari(um|a)", "sponsorship")
  synonyms[["consultant"]] <- c("consultant(|s)", "advis(or(|s)|er(|s))", "board member(|s)", "member(|s) of the board")
  synonyms[["consult"]] <- c("consult(|s|ing)", "advise(|s)", "counsel(|s)")
  synonyms[["consult_all"]] <- c("consult(|s|ant(|s))", "advis(e(|s)|or(|s)|er(|s))", "counsel(|s)")
  synonyms[["speaker"]] <- c("speaker", "presenter", "lectur(e|es|ing)", "employee(|s)")
  synonyms[["proprietary"]] <- c("proprietary", "patent(|s)", "copyright(|s)", "license(|s)", "rights", "permit(|s)", "priviledge(|s)", "franchise(|s)")
  synonyms[["founder"]] <- c("founder", "co(|-)founder", "founding member")
  synonyms[["played"]] <- c("played", "had")
  synonyms[["role"]] <- c("role", "hand", "part", "involvement")

  .syn_cache$syn <- synonyms
  return(synonyms)
}

# Helper: encase vector into a single capturing group joined by OR
.encase <- function(x) {
  return(paste0("(", paste0(x, collapse = "|"), ")"))
}

# Helper: place word boundaries
.bound <- function(x, location = "end") {
  if (location == "both") {
    return(paste0("\\b[[:alnum:]]{0,1}", x, "\\b"))
  }
  if (location == "end") {
    return(paste0(x, "\\b"))
  }
  if (location == "start") {
    return(paste0("\\b[[:alnum:]]{0,1}", x))
  }
  stop("Unknown location in .bound")
}

# Helper: allow up to n_max words between tokens
.max_words <- function(x, n_max = 3, space_first = TRUE) {
  if (space_first) {
    return(paste0(x, "(?:\\s+\\w+){0,", n_max, "}"))
  } else {
    return(paste0(x, "(?:\\w+\\s+){0,", n_max, "}"))
  }
}

# Title helpers
.title <- function(x, within_text = FALSE) {
  if (within_text) {
    return(paste0(x, "(|:|\\.)"))
  } else {
    return(paste0("^", x, "(|:|\\.)$"))
  }
}

# Locators (references, acknowledgements) -------

.where_refs_txt <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("References")
  next_sentence <- "((|:|\\.)|(|:|\\.) [A-Z0-9]+.*)$"

  # at the start of the sentence: any sentence with "References" near its
  # end was taken as the start of the reference list (U104)
  pats <- lapply(synonyms[words], function(x) paste0("^\\s*", sub("^\\^", "", x), next_sentence))
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = "|")
  ref_index <- grep(pattern, article, perl = TRUE)

  if (length(ref_index) > 0) {
    ref_index <- ref_index[length(ref_index)]
  } else {
    ref_index <- grep("^1(|\\.)\\s+[A-Z]", article)
    if (length(ref_index) > 0) ref_index <- ref_index[length(ref_index)]
  }
  return(ref_index)
}

.where_acknows_txt <- function(article) {
  stopifnot(is.character(article))
  acknow_index <- get_acknow_2(article)
  fund_index <- get_fund_2(article)
  finance_index <- get_financial_1(article)
  grant_index <- get_grant_1(article)

  if (length(acknow_index) > 0) acknow_index <- acknow_index[length(acknow_index)]
  if (length(fund_index) > 0) fund_index <- fund_index[1]
  if (length(finance_index) > 0) finance_index <- finance_index[1]
  if (length(grant_index) > 0) grant_index <- grant_index[1]

  all <- c(acknow_index, fund_index, finance_index, grant_index)
  from <- integer()
  if (length(all) > 0) {
    all_max <- max(all)
    all_min <- min(all)
    if ((all_max - all_min) <= 10) {
      from <- all_min
    } else {
      from <- all_max
    }
  }
  return(from)
}

## Patterned builders ----

get_support_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("This_singular", "research_singular", "is_singular", "funded_funding", "by")

  parts1 <- lapply(synonyms[words[1:2]], .bound)
  parts1 <- lapply(parts1, .encase)
  this_research <- paste(unlist(parts1), collapse = ".{0,15}")

  parts2 <- lapply(synonyms[words[3:5]], .bound)
  parts2 <- lapply(parts2, .encase)
  was_funded_by <- paste(unlist(parts2), collapse = synonyms$txt)

  singular <- paste(this_research, was_funded_by, sep = synonyms$txt)
  singular_idx <- grep(singular, article, perl = TRUE)
  if (length(singular_idx) > 0) {
    return(singular_idx)
  }

  words <- c("These", "researches", "are", "funded_funding", "by")
  parts <- lapply(synonyms[words], .bound, location = "end")
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_support_3 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("research", "is_have", "funded", "by")

  parts1 <- lapply(synonyms[words[1:2]], .bound, location = "end")
  parts1 <- lapply(parts1, .encase)
  research_is <- paste(unlist(parts1), collapse = " ")

  parts2 <- lapply(synonyms[words[3:4]], .bound, location = "end")
  parts2 <- lapply(parts2, .encase)
  pattern <- paste(unlist(parts2), collapse = synonyms$txt)
  pattern <- paste(research_is, pattern, sep = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_support_4 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("funded", "by", "award")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_support_5 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("funded", "by", "foundation")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  funded_by_award <- paste(unlist(parts), collapse = synonyms$txt)
  start_of_sentence <- "(^\\s*|(:|\\.)\\s*|[A-Z][a-zA-Z]+\\s*)"
  pattern <- paste0(.max_words(start_of_sentence, n_max = 4, space_first = FALSE), funded_by_award)
  return(grep(pattern, article, perl = TRUE))
}

get_support_6 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words_1 <- c("acknowledge", "support_only", "foundation_award")
  words_2 <- c("support_only", "foundation_award", "acknowledged")

  acknowledge <- lapply(synonyms[words_1[1]], .bound)
  acknowledge <- lapply(acknowledge, .encase)
  acknowledge <- lapply(acknowledge, .max_words)

  support_foundation <- lapply(synonyms[words_1[2:3]], .bound)
  support_foundation <- lapply(support_foundation, .encase)
  support_foundation <- paste(unlist(support_foundation), collapse = synonyms$txt)

  a <- paste(c(acknowledge, support_foundation), collapse = " ")
  a_idx <- grep(a, article, perl = TRUE)

  parts <- lapply(synonyms[words_2], .bound)
  parts <- lapply(parts, .encase)
  b <- paste(unlist(parts), collapse = synonyms$txt)
  b_idx <- grep(b, article, perl = TRUE)

  return(unique(c(a_idx, b_idx)))
}

get_support_7 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  a <- "Support"
  b <- .encase(synonyms$received)
  d <- .encase(synonyms$by)
  pattern <- paste(a, b, d, sep = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_support_8 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("foundation", "provide", "funding_financial", "for_of", "research")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_support_9 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("foundation", "funded", "research")

  foundation <- lapply(synonyms[words[1]], .bound)
  foundation <- lapply(foundation, .encase)

  funding <- lapply(synonyms[words[2]], function(v) grep("upport", v, value = TRUE, invert = TRUE))
  funding <- lapply(funding, .bound)
  funding <- lapply(funding, .encase)

  research <- lapply(synonyms[words[3]], .bound)
  research <- lapply(research, .encase)
  research <- paste0(unlist(research), ".{0,20}\\.")

  pattern <- paste(unlist(c(foundation, funding, research)), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_support_10 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("thank", "foundation", "funding_financial", "research")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_developed_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("This", "research", "is", "developed", "by", "foundation")

  p1 <- lapply(synonyms[words[1:3]], .bound)
  p1 <- lapply(p1, .encase)
  this_research_is <- paste(unlist(p1), collapse = synonyms$txt)

  developed <- words[4]

  p2 <- lapply(synonyms[words[5:6]], .bound)
  p2 <- lapply(p2, .encase)
  by_foundation <- paste(unlist(p2), collapse = synonyms$txt)

  pattern <- paste(this_research_is, developed, by_foundation, sep = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_received_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("received", "funds_award_financial", "by")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = " ")
  return(grep(pattern, article, perl = TRUE))
}

get_received_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("received", "funding_financial", "by", "foundation_award")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_recipient_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("recipient", "award")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_authors_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("This", "author", "funds_award_financial")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_authors_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("This", "author", "have", "no", "funding_financial_award")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_thank_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  synonyms$financial <- c(synonyms$financial, "for supporting")
  words <- c("We", "thank", "financial")
  parts <- lapply(synonyms[words], .bound)
  parts <- lapply(parts, .encase)
  pattern <- paste(unlist(parts), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_thank_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("thank")
  thank <- lapply(synonyms[words], .bound)
  thank <- lapply(thank, .encase)
  thank <- paste(unlist(thank), collapse = synonyms$txt)
  txt <- "[a-zA-Z0-9\\s,()/:;-]*"
  pattern <- paste(thank, "[0-9]{5}", sep = txt)
  return(grep(pattern, article, perl = TRUE))
}

get_fund_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("funding_financial_award", "for", "research", "received")

  p1 <- lapply(synonyms[words[1:2]], .bound)
  p1 <- lapply(p1, .encase)
  funding_for <- paste(unlist(p1), collapse = " ")

  p2 <- lapply(synonyms[words[3:4]], .bound)
  p2 <- lapply(p2, .encase)
  pattern <- paste(unlist(p2), collapse = synonyms$txt)
  pattern <- paste(funding_for, pattern, sep = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

# Each title line in `a` with the line after it (or the one after that, when
# the next is empty), only lines that exist. With two title lines ("Funding"
# and "Funding:") the if() on a vector stopped funding_check for the whole
# paper list, and a line past the end pasted "NA" into the statement (U103).
.title_lines_with_next <- function(a, article) {
  n <- length(article)
  nxt <- vapply(a, function(i) {
    if (i + 1 > n) return(NA_integer_)
    if (nchar(article[i + 1]) == 0) {
      if (i + 2 <= n) as.integer(i + 2) else NA_integer_
    } else {
      as.integer(i + 1)
    }
  }, integer(1))
  sort(unique(c(a, nxt[!is.na(nxt)])))
}

get_fund_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("funding_title")

  p1 <- lapply(synonyms[words], .title)
  p1 <- lapply(p1, .encase)
  pattern <- paste(unlist(p1), collapse = "|")
  a <- grep(pattern, article, perl = TRUE)

  if (length(a) > 0) {
    return(.title_lines_with_next(a, article))
  } else {
    p2 <- lapply(synonyms[words], .title, within_text = TRUE)
    p2 <- lapply(p2, .encase)
    pattern2 <- paste(unlist(p2), collapse = "|")
    return(grep(pattern2, article, perl = TRUE))
  }
}

get_fund_3 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("any_title")
  pats <- lapply(synonyms[words], .encase)
  pattern <- paste(unlist(pats), collapse = "|")
  pattern <- paste(pattern, "[A-Z]")
  return(grep(pattern, article, perl = TRUE))
}

get_fund_acknow <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("funded", "funds_award_financial")
  funded_synonyms <- lapply(synonyms[words], .bound)
  funded_synonyms <- unlist(funded_synonyms)
  pats <- c(funded_synonyms, "NIH (|\\()(?:(R|P))[0-9]{2}", "awarded by")
  pattern <- .encase(pats)
  return(grep(pattern, article, perl = TRUE, ignore.case = TRUE))
}

get_supported_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("Supported", "by")
  pats <- lapply(synonyms[words], .bound)
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = " ")
  pattern <- paste(pattern, "[a-zA-Z]+")
  return(grep(pattern, article, perl = TRUE))
}

get_financial_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("financial_title")

  p1 <- lapply(synonyms[words], .title)
  p1 <- lapply(p1, .encase)
  pattern <- paste(unlist(p1), collapse = "|")
  a <- grep(pattern, article, perl = TRUE)

  if (length(a) > 0) {
    return(.title_lines_with_next(a, article))
  } else {
    p2 <- lapply(synonyms[words], .title, within_text = TRUE)
    p2 <- lapply(p2, .encase)
    pattern2 <- paste(unlist(p2), collapse = "|")
    return(grep(pattern2, article, perl = TRUE))
  }
}

get_financial_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("financial_title", "No")
  pats <- lapply(synonyms[words], .bound)
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = " ")
  return(grep(pattern, article, perl = TRUE))
}

get_financial_3 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("financial_title", "this", "research")
  pats <- lapply(synonyms[words], .bound)
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_disclosure_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("disclosure_title")
  p1 <- lapply(synonyms[words], .title)
  p1 <- lapply(p1, .encase)
  pattern <- paste(unlist(p1), collapse = "|")
  a <- grep(pattern, article, perl = TRUE)

  out <- integer()
  if (length(a) > 0) {
    for (i in seq_along(a)) {
      next_line <- a[i] + 1
      if (!is.na(article[next_line]) && nchar(article[next_line]) == 0) next_line <- a[i] + 2
      d <- lapply(.create_synonyms()$funding_financial_award, .bound)
      d <- unlist(d)
      d_pat <- paste(d, collapse = "|")
      hit <- grep(d_pat, article[next_line], perl = TRUE)
      if (length(hit) > 0) out <- c(out, a[i], next_line)
    }
  }
  return(out)
}

get_disclosure_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("disclosure_title", "funding_financial_award")
  disclosure <- lapply(synonyms[words[1]], .title, within_text = TRUE)
  funding <- lapply(synonyms[words[2]], .bound)
  pats <- lapply(c(disclosure, funding), .encase)
  pattern <- paste(unlist(pats), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_grant_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("grant_title")
  p1 <- lapply(synonyms[words], .title)
  p1 <- lapply(p1, .encase)
  pattern <- paste(unlist(p1), collapse = "|")
  a <- grep(pattern, article, perl = TRUE)

  if (length(a) > 0) {
    return(.title_lines_with_next(a, article))
  } else {
    grant <- c("G(?i)rant ", "^[A-Z](?i)\\w+ grant ", "Contract grant ")

    support <- c(unlist(lapply(synonyms[c("support", "funder")], function(v) .title(v, within_text = TRUE))))
    combos <- unlist(lapply(grant, function(g) paste0(g, support)))
    pattern2 <- .encase(combos)
    return(grep(pattern2, article, perl = TRUE))
  }
}

get_french_1 <- function(article) {
  stopifnot(is.character(article))
  return(grep("Cette.*tude.*financ.*par", article, perl = TRUE, ignore.case = TRUE))
}

get_project_acknow <- function(article) {
  stopifnot(is.character(article))
  return(grep("project (no|num)", article, perl = TRUE, ignore.case = TRUE))
}

get_common_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("no", "funding_financial_award", "is", "received")

  p1 <- lapply(synonyms[words[1:2]], .bound)
  p1 <- lapply(p1, .encase)
  no_funding <- paste(unlist(p1), collapse = " ")

  p2 <- lapply(synonyms[words[3:4]], .bound)
  p2 <- lapply(p2, .encase)
  was_received <- paste(unlist(p2), collapse = " ")

  pattern <- paste(no_funding, was_received, sep = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_common_2 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("No", "funding_financial_award", "received")
  pats <- lapply(synonyms[words], .bound)
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_common_3 <- function(article) {
  stopifnot(is.character(article))
  return(grep("required to disclose.*disclosed none", article))
}

get_common_4 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("no", "funding_financial_award", "for", "this", "research")

  p1 <- lapply(synonyms[words[1:2]], .bound)
  p1 <- lapply(p1, .encase)
  no_funding <- paste(unlist(p1), collapse = synonyms$txt)

  p2 <- lapply(synonyms[words[3:4]], .bound)
  p2 <- lapply(p2, .encase)
  for_this <- paste(unlist(p2), collapse = " ")

  p3 <- lapply(synonyms[words[5]], .bound)
  p3 <- lapply(p3, .encase)
  research <- paste(unlist(p3), collapse = "|")

  pattern <- paste(no_funding, for_this, research, sep = synonyms$txt)
  return(grep(pattern, article, perl = TRUE))
}

get_common_5 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("no", "sources", "funding_financial")
  pats <- lapply(synonyms[words], .bound)
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = .max_words(" ", space_first = FALSE))
  return(grep(pattern, article, perl = TRUE))
}

# Statements of no funding with the verb before "no", or with "not", which
# the patterns above do not have (#768): the ICMJE wording "received no
# specific grant from any funding agency" (BMJ, Elsevier, Taylor & Francis,
# Brieflands), MDPI's "received no external funding", "did not receive any
# specific grant / sponsorship / support from any organization" (Springer
# Nature), "was not funded", "without external funding", "no funding to
# disclose". Also Springer Nature's "Open access funding provided by", a
# statement of funding that names no grant.
get_common_6 <- function(article) {
  stopifnot(is.character(article))
  money <- "(grants?|funding|funds|financial (support|assistance)|sponsorship|external support|support from any \\w+)"
  gap <- "(\\w+\\s+){0,3}"
  patterns <- c(
    paste0("\\b(received?|obtained?|had|has|have|got)\\s+no\\s+(\\w+\\s+){0,2}", money, "\\b"),
    paste0("\\b(did|does|do)\\s+not\\s+(receive|obtain|get|have)\\s+(any\\s+)?(\\w+\\s+){0,2}", money, "\\b"),
    "\\b(was|were|is|are)\\s+not\\s+(externally\\s+)?(funded|financed|sponsored)\\b",
    "\\bwithout\\s+(any\\s+)?(\\w+\\s+)?(funding|financial support|grants?)\\b",
    "\\bno\\s+(\\w+\\s+)?funding\\s+to\\s+(disclose|report|declare)\\b",
    "\\bopen access funding (provided|enabled|organi[sz]ed|paid) by\\b",
    # short statements of no funding (#719): "There is no funding.", "No
    # funding was involved.", "Authors state no funding involved.", "no
    # sources of funding", "not supported by any specific funding", "no
    # conflict of interest and no funding", "have not received any funding".
    # A bare "no ... funding" is not enough ("little or no funding for
    # replications" is about the field, not the study).
    paste0("\\bthere\\s+(is|was|are|were)\\s+no\\s+", gap, "funding\\b"),
    paste0("\\bno\\s+", gap, "funding\\s+((was|were|is|are|has been|have been)\\s+)?",
           "(involved|used|associated|attached|obtained|received|provided|available|acquired|sought|secured|required|needed)\\b"),
    paste0("\\b(state|declare|report|confirm)s?\\s+(that\\s+)?(they\\s+|he\\s+|she\\s+)?",
           "((have|has|had|received)\\s+)?no\\s+", gap, "funding\\b"),
    paste0("\\bno\\s+", gap, "sources?\\s+of\\s+(funding|financial support)\\b"),
    paste0("\\bnot\\s+(supported|funded|financed)\\s+by\\s+any\\s+", gap,
           "(funding|grants?|funds?|funders?|agency|agencies|organi[sz]ations?|institutions?)\\b"),
    paste0("(?<!little\\s)\\b(and|or)\\s+no\\s+", gap, "funding\\b"),
    paste0("\\b(have|has|had)\\s+no\\s+", gap, "funding\\b"),
    paste0("\\bnot\\s+received\\s+any\\s+", gap, "(funding|grants?|funds|financial support)\\b"))
  pattern <- paste0("(", paste(patterns, collapse = "|"), ")")
  return(grep(pattern, article, perl = TRUE, ignore.case = TRUE))
}

# Statements of funding in wordings the patterns above do not have (#719: of
# 1,315 statements the Psychological Science XML declares, the search missed
# 26, all of these kinds): thanks for funding or financial support ("We thank
# the X Foundation for funding"), "acknowledges (financial) support from",
# the funder as the subject ("The Council (grant 1) supported this research"),
# "made possible by a grant from", and "Funding (for ...) was provided by";
# and "The funders had no role in study design, ...", which says that there
# was a funder (11 of 400 PLOS Biology and PLOS ONE PDFs had no other
# sentence the search finds).
# Thanks for "support" alone are not counted ("We thank our colleagues for
# their support"), nor is "support ... was provided by" ("Social support was
# provided by peers").
get_common_7 <- function(article) {
  stopifnot(is.character(article))
  who <- "[^.;]{0,200}?"
  patterns <- c(
    paste0("\\b(thank(s|ful)?|grateful|gratitude|acknowledge[sd]?|acknowledging|appreciate[sd]?|appreciation|indebted)\\b", who,
           "\\bfor\\s+((its|their|his|her|the|this|generous|partial|providing|research|project|grant|financial|funding)\\s+){0,4}",
           "(financial\\s+support|(fellowship|scholarship|grant)\\s+support|funding|financing|financial\\s+assistance|grants?)\\b"),
    # thanks for "supporting this study" alone can be for help, not money
    paste0("\\b(thank(s|ful)?|grateful|gratitude|acknowledge[sd]?|appreciation|indebted)\\b", who,
           "\\bfor\\s+(funding|financing|financially\\s+supporting)\\s+(this|the|our|their|his|her)\\s+",
           "(research|study|studies|work|project|experiments?)\\b"),
    "\\backnowledge[sd]?\\s+((the|generous|partial|financial|funding|research)\\s+){0,3}(support|funding)\\s+(from|by|of|through|provided)\\b",
    # "supported the project" is also said of a helper, so "supported" needs
    # "this", "our" or "the present"
    "\\b(funded|financed|sponsored)\\s+(this|the|our|the present|the current)\\s+(research|study|studies|work|project|investigation)\\b",
    "\\bsupported\\s+(this|our|the present|the current)\\s+(research|study|studies|work|project|investigation)\\b",
    paste0("\\bmade\\s+possible\\s+(by|through|thanks to|with)\\b", who,
           "\\b(grants?|funds?|funding|awards?|fellowships?|scholarships?|financial support)\\b"),
    paste0("\\b(funding|funds|financial\\s+support|research\\s+support|grant\\s+support)\\s+([^.;]{0,80}?\\s)?",
           "(was|were|has been|is)\\s+(also\\s+|partly\\s+|partially\\s+|generously\\s+|kindly\\s+)?provided\\s+by\\b"),
    # the sentence on the role of the funder that PLOS, eLife and medical
    # journals ask for, and Wiley's list of funders ("Grant/Award Number:")
    paste0("\\b(funders?|sponsors?|funding\\s+(sources?|body|bodies|agency|agencies|organi[sz]ations?))\\s+",
           "(had|have|has|played|play)\\s+no\\s+(\\w+\\s+)?(role|influence|involvement|part)\\b"),
    "\\bgrant/award\\s+numbers?\\b")
  pattern <- paste0("(", paste(patterns, collapse = "|"), ")")
  return(grep(pattern, article, perl = TRUE, ignore.case = TRUE))
}

## Negation/predicate helpers ----

negate_absence_1 <- function(article) {
  stopifnot(is.character(article))
  synonyms <- .create_synonyms()
  words <- c("No", "info", "of", "funding_financial_award", "is", "received")
  pats <- lapply(synonyms[words], .bound)
  pats <- lapply(pats, .encase)
  pattern <- paste(unlist(pats), collapse = synonyms$txt)
  return(grepl(pattern, article, perl = TRUE))
}

## Acknowledgements section ----

get_acknow_1 <- function(article) {
  stopifnot(is.character(article))
  txt <- "[a-zA-Z0-9\\s,()-]*"
  txt_0 <- "^Acknowledg(|e)ment(|s)"
  txt_1 <- "(of|and)"
  txt_2 <- "([Ss]upport |\\b[Ff]unding|\\b[Ff]inancial)"
  total_txt <- c(txt_0, txt_1, txt_2)
  indicator_regex <- paste0(total_txt, collapse = " ")
  a <- grep(indicator_regex, article, perl = TRUE, ignore.case = TRUE)
  if (length(a) > 0) {
    return(.title_lines_with_next(a, article))
  } else {
    return(a)
  }
}

get_acknow_2 <- function(article) {
  stopifnot(is.character(article))
  txt_0 <- "(^A(?i)cknowledg(|e)ment(|s)(?-i))"
  txt_1 <- "(^Acknowledg(|e)ment(|s)"
  txt_2 <- "(of|and)"
  txt_3 <- "([Ss]upport |\\b[Ff]unding|\\b[Ff]inancial))"
  total_txt <- c(txt_1, txt_2, txt_3)
  indicator_regex <- paste0(total_txt, collapse = " ")
  indicator_regex <- paste(txt_0, indicator_regex, sep = "|")
  return(grep(indicator_regex, article, perl = TRUE))
}
