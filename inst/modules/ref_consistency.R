#' Reference Consistency
#'
#' @description
#' Check if all references are cited and all citations are referenced
#'
#' @details
#' This module is currently under development and should not be relied on until we have increased the accuracy of the reference labeling while importing papers. Reading a PDF loses some references and some links between citations and references, and takes some text for citations.
#'
#' Before a citation or a reference without a link is reported, the module looks for its other half: by the authors' names and the year, or by the number in papers that cite by number. A reference is also looked for in the tables and footnotes. Text that is marked as a citation but has no year or number (a date such as "2017-11-30" is none), nor words such as "in press" or "n.d.", and personal communications are left out. The summary table gives the number of citations not in the bibliography (`n_missing`), of references not cited (`n_extra`), of citations and references found in this way (`n_matched`), and of references that could not be looked for because the year, or an author's name in Latin letters, was not read (`n_unread`). The result is "na" when the paper has no bibliography, or when none of its entries could be checked and no citation is reported.
#'
#' @keywords reference
#'
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#' @importFrom tidyr pivot_wider
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
ref_consistency <- function(paper, llm = llm_use()) {
  # detailed table of results ----
  # once per reference: ref_table() repeats a reference that has several
  # bib_match rows (U114)
  bibs <- ref_table(paper) |>
    dplyr::select(paper_id, bib_id, reference = text) |>
    dplyr::distinct()
  xrefs <- paper_table(paper, "xref")
  # bibr 12.x papers cite a reference with a "bib" xref whose target_id is
  # the bib_id (their xref_id is the row's own key). Other papers use "bibr"
  # (Grobid TEI) or "bib" (older bibr exports, whose xref_id is the bib_id):
  # with "bibr" only, every reference of an older bibr export was uncited
  # and the light red (U207)
  v12 <- xrefs$paper_id %in% .bibr12_paper_ids(paper)
  if (any(v12)) xrefs$xref_id[v12] <- xrefs$target_id[v12]
  xrefs <- xrefs[ifelse(v12, xrefs$xref_type %in% "bib",
                        xrefs$xref_type %in% c("bibr", "bib")), ] |>
    dplyr::select(paper_id, bib_id = xref_id, contents, text_id)
  text <- paper_table(paper, "text") |>
    dplyr::select(paper_id, text_id, text)

  # Marked by the side each row comes from: a citation whose bib_id is not in
  # the bibliography (bib_id 99) has a bib_id, so testing is.na(bib_id) never
  # reported it (U115)
  table <- dplyr::full_join(
    dplyr::mutate(bibs, .in_bib = TRUE),
    dplyr::mutate(xrefs, xref = dplyr::row_number(), .by = paper_id),
    by = c("paper_id", "bib_id")
  ) |>
    dplyr::filter(is.na(xref) | is.na(.in_bib)) |>
    dplyr::left_join(text, by = c("paper_id", "text_id"))
  table$text_id <- NULL
  is_missing <- is.na(table$.in_bib)
  table$.in_bib <- NULL

  # A row is a missing link, which can be a fault of the reading: look for the
  # authors and the year, or the number, before it is reported (#716, point 12)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  status <- rep("report", nrow(table))
  for (p in papers) {
    at <- which(table$paper_id == p$paper_id)
    if (!length(at)) next
    status[at] <- .ref_unlinked(p, table[at, , drop = FALSE], is_missing[at],
                                xrefs[xrefs$paper_id == p$paper_id, , drop = FALSE])
  }
  table$xref <- NULL
  matched <- table[status == "found", , drop = FALSE]
  unread <- table[status == "unread", , drop = FALSE]
  n_cites <- sum(status == "found" & is_missing)
  n_left_out <- sum(status == "not a citation")
  table <- table[status == "report", , drop = FALSE]
  is_missing <- is_missing[status == "report"]

  # summary_table ----
  # n_missing and n_extra always: they existed only when a row was flagged (U115)
  nbibs <- dplyr::count(bibs, paper_id, name = "n_bib")
  nxrefs <- dplyr::count(xrefs, paper_id, name = "n_xrefs")
  nmiss <- dplyr::count(table[is_missing, , drop = FALSE], paper_id, name = "n_missing")
  nextra <- dplyr::count(table[!is_missing, , drop = FALSE], paper_id, name = "n_extra")
  nmatched <- dplyr::count(matched, paper_id, name = "n_matched")
  nunread <- dplyr::count(unread, paper_id, name = "n_unread")
  summary_table <- data.frame(paper_id = paper_id(paper)) |>
    dplyr::left_join(nbibs, by = "paper_id") |>
    dplyr::left_join(nxrefs, by = "paper_id") |>
    dplyr::left_join(nmiss, by = "paper_id") |>
    dplyr::left_join(nextra, by = "paper_id") |>
    dplyr::left_join(nmatched, by = "paper_id") |>
    dplyr::left_join(nunread, by = "paper_id")
  for (n in c("n_missing", "n_extra", "n_matched", "n_unread")) {
    summary_table[[n]][is.na(summary_table[[n]])] <- 0L
  }

  # traffic light ----
  tl <- dplyr::case_when(
    # also when nothing could be checked
    nrow(bibs) == 0 | (nrow(table) == 0 & nrow(unread) == nrow(bibs)) ~ "na",
    # yellow, not red: in the Meta-Psychology run it was red for 146 of 149 papers,
    # mostly for faults of the PDF conversion (#695, point 2)
    nrow(table) > 0 ~ "yellow",
    .default = "green"
  )

  # report ----
  report <- c(
    yellow = "At least one citation could not be linked to a bibliography entry, or at least one bibliography entry has no citation linked to it",
    green = paste0("All cross-references were in the bibliography and bibliography entries ",
                   if (nrow(unread) > 0) "that could be checked ", "were cross-referenced in the text"),
    na = if (nrow(bibs) == 0) "No bibliography entries were detected" else
      "The bibliography could not be checked, because the year, or an author's name in Latin letters, was not read for any of its entries"
  )

  cols <- c("bib_id", "type", "contents", "reference")
  report_table <- table
  report_table$type = ifelse(is_missing, "missing", "extra")
  report_table$reference <- .ref_shown(table$reference, table, paper)
  report_table$reference <- ifelse(is.na(report_table$reference), report_table$text, report_table$reference)
  report_table <- report_table[, cols]
  # a citation without an entry has no reference: the column shows its sentence
  names(report_table)[4] <- "reference or sentence"

  report_text <- c(
    "This module relies on the references and citations having been read correctly from the file. Anything it flags may be a false positive, so check it against the paper.",
    if (nrow(matched) > 0) sprintf(
      "The link between citation and reference was not read for %d citation%s and %d reference%s, but we found the other half by authors and year, or by number; these are not listed.",
      n_cites, plural(n_cites), nrow(matched) - n_cites, plural(nrow(matched) - n_cites)),
    if (n_left_out > 0) sprintf(
      "We left out %d text%s marked as a citation: a date, a personal communication, or without a year or a number.",
      n_left_out, plural(n_left_out)),
    scroll_table(report_table),
    if (nrow(unread) > 0) c(
      sprintf("We could not check whether %d reference%s cited, because the year, or an author's name in Latin letters, was not read:",
              nrow(unread), plural(nrow(unread), " is", "s are")),
      scroll_table(data.frame(bib_id = unread$bib_id,
                              reference = .ref_shown(unread$reference, unread, paper))))
  )

  # return
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    report = report_text,
    summary_text = report[[tl]]
  )
}
