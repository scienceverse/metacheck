#' COI Check
#'
#' @description
#' Identify and extract Conflicts of Interest (COI) statements.
#'
#' @details
#' The COI Check module uses regular expressions to check sentences for words related to conflict of interest statements. It will return the sentences in which the conflict of interest statement was found.
#'
#' With `overinclusive = TRUE` the sentence search is looser: every section with "interest" or "COI" and one of "conflict", "compet", "disclosure" or "declaration" is returned. This gives more false positives, but is less likely to miss a statement. (Until version 0.5.1 this was the separate module `coi_check_oi`.)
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
#' @author Daniel Lakens (\email{d.lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param overinclusive use the looser search, which returns more text but is less likely to miss a statement
#' @param use_bibr logical; when `TRUE`, treats confident bibr
#'   `info$paper_type` notices (`corrigendum`, `erratum`, `retraction`) as
#'   notices where no COI statement is expected (opt-in pending validation;
#'   default `FALSE`)
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
coi_check <- function(paper, overinclusive = FALSE, use_bibr = FALSE, llm = llm_use()) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # table ----

  if (isTRUE(overinclusive)) {
    # the looser search: every section that names an interest and a conflict
    table <- .coi_overinclusive(paper)
  } else {
    # get text and send to rtransparent function (defined below)
    table <- paper |>
      text_search() |>
      dplyr::select(paper_id, text) |>
      dplyr::summarise(text = rtransparent_coi(text), .by = paper_id) |>
      dplyr::filter(!is.na(text) & nzchar(text))
  }
  # A section whose heading names a conflict of interest is the statement, with
  # its heading (see .coi_section_statement()): the words "conflict of
  # interest" are often only in the heading, above "None." or "All three
  # authors worked at Code Ocean", which the sentence search above cannot see
  # (#695, point 19: 7 Meta-Psychology papers; in mp20202601 it took a sentence
  # about "selective disclosure" from the body instead). A paper without such a
  # section keeps the sentence search's statement.
  # The looser search keeps all it found: the section is added only for a
  # paper where it found nothing.
  from_section <- .coi_section_statement(paper)
  if (isTRUE(overinclusive)) {
    from_section <- from_section[!from_section$paper_id %in% table$paper_id, , drop = FALSE]
  }
  if (nrow(from_section)) {
    table <- dplyr::bind_rows(table[!table$paper_id %in% from_section$paper_id, , drop = FALSE],
                              from_section)
  }

  # The statement the article declares (a paper read from a publisher's XML
  # has it in `info$coi_statement`) wins over a search that found nothing:
  # it is the statement. `coi_source` says where the statement is from:
  # "text", "metadata" or "both".
  declared <- .coi_declared(paper)
  from_text <- unique(table$paper_id)
  only_meta <- declared[!declared$paper_id %in% from_text, , drop = FALSE]
  if (nrow(only_meta)) table <- dplyr::bind_rows(table, only_meta)

  # summary_table ----
  summary_table <- table |>
    dplyr::summarise(coi_found = TRUE, .by = paper_id)
  summary_table$coi_source <- ifelse(
    !summary_table$paper_id %in% from_text, "metadata",
    ifelse(summary_table$paper_id %in% declared$paper_id, "both", "text"))

  # traffic light ----
  tl <- ifelse(nrow(table), "green", "red")

  # report ----
  # summary_text ----
  if (tl == "green") {
    report <- c(
      "The following conflict of interest statement was detected.",
      scroll_table(.coi_short_text(table$text))
    )
    summary_text <- "A conflict of interest statement was detected."
  } else if (tl == "red") {
    report <- "No conflict of interest statement was detected. Consider adding one."
    summary_text <- "No conflict of interest statement was detected."
  }
  # a notice about another article (a correction, a retraction) reports no
  # study: without a statement it is "na", not red (see .paper_notice()); a
  # list without a statement is "na" when every paper is such a notice. The
  # notice is given for every paper, so a paper without a statement, which
  # had no row, gets one (as in open_practices)
  notice <- .paper_notice(paper)
  if (isTRUE(use_bibr)) {
    notice <- .paper_notice_with_bibr(paper, notice, .PAPER_NOTICE_TYPES)
  }
  summary_table <- dplyr::left_join(data.frame(paper_id = paper_id(paper)),
                                    summary_table, by = "paper_id")
  summary_table$coi_found <- summary_table$coi_found %in% TRUE
  summary_table$notice <- unname(notice[summary_table$paper_id])
  if (tl == "red" && length(notice) && all(!is.na(notice))) {
    tl <- "na"
    summary_text <- if (length(notice) == 1)
      sprintf("No conflict of interest statement was detected; this is %s, where none is expected.", notice) else
      sprintf("No conflict of interest statement was detected; all %d papers are notices about another article, where none is expected.", length(notice))
    report <- summary_text
  }

  # return list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(coi_found = FALSE),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
