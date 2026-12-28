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
#' A section whose heading names funding ("Funding", "Financial support", "Conflict of Interest and Funding") is a statement too, given with its heading: the words about funding are often only in the heading, above "None." or the name of a funder. Under a heading that also names another statement, the section counts only when its first paragraph names money or says that there is nothing to state. The funding statement a publisher's XML declares, or bibr read from the paper (`info$funding_statement`), is used when the search finds nothing. A list of author roles with "Funding acquisition" is not a funding statement.
#'
#' With `overinclusive = TRUE` the sentence search is looser: besides what the normal search finds, every sentence with a word for funding ("funded", "funding", "supported by", "financial support", ...) and a word for the work or the people ("study", "grant", "thank", ...) is returned; when a paper has such sentences in a funding, appendix or acknowledgment section, only those of them are kept. The word "support" alone is not a word for funding. This gives more false positives, but is less likely to miss a statement. (Until version 0.5.1 this was the separate module `funding_check_oi`.)
#'
#' The function incorporates code from [rtransparent](https://github.com/serghiou/rtransparent), which is no longer maintained. For their validation, see [the paper](https://doi.org/10.1371/journal.pbio.3001107).
#'
#' @references
#' Serghiou, S., Contopoulos-Ioannidis, D. G., Boyack, K. W., Riedel, N., Wallach, J. D., & Ioannidis, J. P. A. (2021). Assessment of transparency indicators across the biomedical literature: How open is open? PLOS Biology, 19(3), e3001107. doi: 10.1371/journal.pbio.3001107
#'
#' Serghiou S (2024). _rtransparent: Identifies indicators of transparency_. R package version 0.2.5, commit d0d5dfe4b6c4e519d54e341436d4263fb05d84be, <https://github.com/serghiou/rtransparent>.
#'
#' @keywords general
#'
#' @import dplyr
#'
#' @author Daniel Lakens (\email{d.lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param overinclusive use the looser search, which returns more text but is less likely to miss a statement
#' @param use_bibr logical; when `TRUE`, treats bibr-classified notices
#'   (`corrigendum`, `erratum`, `retraction`) as notices (opt-in pending
#'   validation; default `FALSE`). The declared `info$funding_statement` is
#'   used whenever the text search finds nothing, with or without this option
#'   (#719)
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
#'
funding_check <- function(paper, overinclusive = FALSE, use_bibr = FALSE, llm = llm_use()) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # table ----

  candidates <- .funding_sentences(paper)
  if (isTRUE(overinclusive)) {
    # the looser search: every sentence with a funding and a study term, and
    # every sentence the normal search finds, so that the looser search never
    # finds less than the normal one (#719)
    sentences <- candidates |>
      dplyr::select(paper_id, text) |>
      dplyr::reframe(text = rtransparent_funding(text, collapse = FALSE), .by = paper_id)
    table <- dplyr::bind_rows(.funding_overinclusive(paper), sentences) |>
      dplyr::filter(!is.na(text) & nzchar(text)) |>
      dplyr::distinct()
  } else {
    table <- candidates |>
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
  in_text <- ids %in% from_text
  in_meta <- ids %in% funders$paper_id | ids %in% declared$paper_id
  summary_table <- data.frame(paper_id = ids)
  summary_table$funding_found <- in_text | in_meta
  # where the answer is from: the sentence found ("text"), the statement or
  # the funders the article declares ("metadata"), or "both"; NA when neither
  summary_table$funding_source <- ifelse(in_text & in_meta, "both",
                                         ifelse(in_meta, "metadata", ifelse(in_text, "text", NA_character_)))
  # a funder with several awards can have a row for each
  summary_table$funder_n <- vapply(ids, \(id) length(unique(funders$funder[funders$paper_id %in% id])),
                                   integer(1), USE.NAMES = FALSE)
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
  if (isTRUE(use_bibr)) {
    notice <- .paper_notice_with_bibr(paper, notice, .PAPER_NOTICE_TYPES)
  }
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
    n_funders <- length(unique(funders_shown$funder))
    shown <- data.frame(
      Funder = funders_shown$funder,
      "Funder Registry" = ifelse(is.na(funders_shown$funder_doi), "",
                                 sprintf("<a href='https://doi.org/%s' target='_blank'>%s</a>",
                                         funders_shown$funder_doi, funders_shown$funder_doi)),
      "Award numbers" = vapply(funders_shown$award_ids, \(a) paste(a, collapse = ", "), character(1)),
      check.names = FALSE)
    report_funders <- c(
      sprintf("%d funder%s named in the article's metadata or read from its text:", n_funders, plural(n_funders)),
      scroll_table(shown, maxrows = 10))
  }
  if (nrow(table_shown)) {
    report <- c(
      "The following text about funding was detected:",
      scroll_table(table_shown$text),
      report_funders
    )
    summary_text <- if (length(counted) == 1) "A funding statement was detected." else
      sprintf("A funding statement was detected in %d of %d papers.",
              length(unique(table_shown$paper_id)), length(counted))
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

# Keep a contributor named Grant from matching the detector's 'Grant X' heading.
.funding_sentences <- function(paper) {
  tx <- text_search(paper)
  if (!"section_type" %in% names(tx)) return(tx)
  suspect <- tx$section_type %in% c("title", "author_contributions") &
    grepl("\\bGrant [A-Z]", tx$text)
  if (!any(suspect)) return(tx)
  authors <- paper_table(paper, "author")
  if (!all(c("paper_id", "given", "family") %in% names(authors))) return(tx)
  full_names <- paste(authors$given, authors$family)
  complete <- nzchar(trimws(authors$given), keepNA = TRUE) & nzchar(trimws(authors$family), keepNA = TRUE)
  for (j in which(complete & grepl("Grant ", full_names, fixed = TRUE))) {
    rows <- which(suspect & tx$paper_id == authors$paper_id[j] & grepl(full_names[j], tx$text, fixed = TRUE))
    rest <- gsub(full_names[j], "", tx$text[rows], fixed = TRUE)
    rest <- gsub("\\bfunding\\s+acquisition\\b", "", rest, ignore.case = TRUE)
    other <- grepl("\\b(fund|grant|financ|award|support|sponsor|scholarship|fellowship|contract)|\\d{3}",
                   rest, ignore.case = TRUE)
    # Keep the position so neighbouring title lines still refer to the same rows.
    tx$text[rows[!other]] <- ""
  }
  tx
}
