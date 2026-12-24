#' Miscitation
#'
#' @description
#' Check for frequently miscited papers. This module is just a proof of concept -- the miscite database lists only three papers so far.
#'
#' @keywords reference
#'
#' @details
#' If you want to use your own database, create a data frame with the columns "doi", "reftext", and "warning", which will be used to match the DOI in papers (use short DOIs like xxx/1234, not https://doi.org/xxx/1234) and produce the report text.
#'
#' @import dplyr
#' @import tidyr
#'
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @param paper a paper object or paperlist object
#' @param db the miscitation database (data frame with doi, reftext, and warning columns)
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
ref_miscitation <- function(paper, db = .miscite_db(), llm = llm_use()) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # consolidate bib tables (including bib_match DOIs via ref_table()) and filter
  # DOIs compared in lower case (U157), and a missing DOI matches nothing:
  # an NA DOI in the database matched every reference without a DOI (U117)
  bibs <- ref_table(paper)
  bibs <- bibs[, intersect(c("paper_id", "bib_id", "doi"), names(bibs)), drop = FALSE]
  bibs <- unique(bibs)
  bibs_doi <- as.character(bibs$doi)
  # the number of references, and of those with a DOI, for the report
  n_refs <- nrow(unique(bibs[, c("paper_id", "bib_id")]))
  bibs <- bibs[!is.na(bibs_doi) & nzchar(bibs_doi), , drop = FALSE]
  checked_text <- .ref_checked_text(nrow(unique(bibs[, c("paper_id", "bib_id")])), n_refs)
  bibs$.doi_key <- tolower(as.character(bibs$doi))
  # Coerce factor/categorical doi columns to character before nzchar() (U253)
  db_doi <- as.character(db$doi)
  db_keyed <- db[!is.na(db_doi) & nzchar(db_doi), , drop = FALSE]
  db_keyed$.doi_key <- tolower(as.character(db_keyed$doi))
  db_keyed$doi <- NULL
  bibs <- dplyr::inner_join(bibs, db_keyed, by = ".doi_key") |>
    unique()
  bibs$.doi_key <- NULL

  # consolidate xrefs, filter, and expand
  text <- paper_table(paper, "text")
  xrefs <- paper_table(paper, "xref")
  # bibr 12.x papers cite a reference with a "bib" xref whose target_id is
  # the bib_id (their xref_id is the row's own key)
  v12 <- xrefs$paper_id %in% .bibr12_paper_ids(paper)
  if (any(v12)) {
    xrefs$xref_id[v12] <- ifelse(xrefs$xref_type[v12] %in% "bib",
                                 xrefs$target_id[v12], NA_integer_)
  }
  # citations only: a footnote, figure or table xref whose xref_id equals a
  # bib_id counted as a citation (U117). Grobid uses "bibr", older bibr
  # exports "bib".
  if (any(!v12)) {
    xrefs$xref_id[!v12 & !xrefs$xref_type %in% c("bibr", "bib")] <- NA
  }
  xrefs <- xrefs |>
    dplyr::filter(!is.na(xref_id)) |>
    dplyr::left_join(text, by = c("paper_id", "text_id")) |>
    dplyr::select(paper_id, bib_id = xref_id, citation = text) |>
    dplyr::right_join(bibs, by = c("paper_id", "bib_id")) |>
    # text_expand(paper, expand_to = "paragraph")
    unique()

  # detailed table of results ----
  cols <- c("paper_id", "bib_id", "doi", "citation", "reftext", "warning")
  table <- xrefs[, cols] |> unique()

  # summary output for paperlists ----
  # one bib_id per paper and DOI: two references with the same DOI made list
  # columns with a warning (U117)
  # (sort()[1] is the lowest bib_id; min() gave the warning "no non-missing
  # arguments to min" for every paper that cites none of the listed papers)
  summary_table <- table |>
    dplyr::summarise(bib_id = sort(bib_id)[1], .by = c(paper_id, doi)) |>
    tidyr::pivot_wider(
      names_from = doi, values_from = bib_id,
      names_prefix = "miscite_"
    )

  # determine the traffic light ----
  # no commonly miscited paper cited: nothing to check, so "na", as
  # ref_retraction and ref_replication do
  tl <- dplyr::case_when(
    nrow(table) > 0 ~ "yellow",
    .default = "na"
  )

  # report text for each possible traffic light ----
  if (nrow(table) == 0) {
    summary_text <- "No citations to papers in the miscitation database were found."
    report <- paste(checked_text, summary_text)
  } else {
    to_warn <- xrefs[, c("doi", "warning", "reftext")] |>
      unique()

    # papers, not rows of the table: a paper has a row for each sentence and
    # warning, and one row without a sentence when no citation of it was found
    n_papers <- dplyr::n_distinct(tolower(table$doi))
    summary_text <- sprintf("We found %d commonly miscited paper%s among the references.", n_papers, plural(n_papers))

    report <- character(0)
    for (i in seq_along(to_warn$doi)) {
      warn_doi <- to_warn$doi[[i]]
      all_instances <- unique(xrefs$citation[xrefs$doi == warn_doi & !is.na(xrefs$citation)])
      instances <- head(all_instances, 5)

      n_head <- length(instances)
      n_all <- length(all_instances)
      instance_n <- ifelse(n_head < n_all,
        sprintf("%i of %i", n_head, n_all),
        sprintf("%i", n_head)
      )

      report[[i]] <- sprintf(
        "**%s**\n\n%s\n\n%s\n\n%s",
        warn_doi,
        to_warn$reftext[[i]],
        to_warn$warning[[i]],
        if (n_all == 0) "We found no sentence that cites this paper." else
          sprintf("*%s Instance%s:*\n\n%s", instance_n, plural(n_all),
                  paste(">", instances, collapse = "\n\n"))
      )
    }
    report <- c(paste(checked_text, "Check that your text describes each paper below correctly. This module does not judge how a paper is cited, so correct citations are listed too."), report)
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
