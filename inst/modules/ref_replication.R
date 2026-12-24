#' Replication Check
#'
#' @description
#' This module checks references and warns for citations of original studies for which replication or reproduction studies exist in the FLoRA database.
#'
#' @details
#' The Replication Check module compares the reference list against original studies in the FLoRA (FORRT Library of Reproduction and Replication Attempts) database based on the DOI. If a study in the database is found, a reminder is provided that a replication or reproduction of the original study exists, and that it should be cited where appropriate.
#'
#' No reminder is given when the paper already cites that replication or reproduction, or is that replication. A reference matches when it has the replication's DOI or another DOI FLoRA gives for it (a preprint, the individual report of a study in a project paper, or that project paper), or when its text contains both the replication's title (of at least 20 characters, compared as words in lower case) and the surname of its first author. The title and surname also find a replication cited without a DOI or as another version, and keep apart replications with the same title by different authors. When the original's own reference has both, it does not count. The paper itself counts as the replication when it has the replication's DOI or its title.
#'
#' No reminder is given either for a replication or reproduction published two or more calendar years after the paper, which the authors could not have cited: the year in brackets in FLoRA's reference is compared with the year of the paper's publication date (`published_date` in `info`). A paper without a publication date, such as a manuscript, gets every reminder.
#'
#' Original studies are found only by DOI: the DOI in the paper's reference list, or one looked up with `add_bib_match()` before the module runs (see `ref_table()`). A cited original without a DOI is not checked.
#'
#' It is possible the original study was cited for other reasons than the empirical claim tested, or that the replication/reproduction in the FLoRA database is for only one of the studies in the paper, and not the study the authors discuss.
#'
#' metacheck looks for a newer FLoRA once a day (see `FLoRA()`), and `FLoRA_update()` looks at once. For more information, see <https://forrt.org/replication-hub/flora/>.
#'
#' @keywords reference
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#' @author Lukas Wallrich (\email{l.wallrich@bbk.ac.uk})
#'
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param show_outcomes logical. If TRUE, include the replication or
#'   reproduction outcome in the report table. Default is FALSE.
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
ref_replication <- function(paper, show_outcomes = FALSE, llm = llm_use()) {
  # create table ----
  refs <- ref_table(paper)
  # the number of references, with and without a DOI
  n_refs <- nrow(unique(refs[, c("paper_id", "bib_id")]))
  bib <- dplyr::filter(refs, !is.na(doi), doi != "")

  # If there are no rows, return immediately
  if (nrow(bib) == 0) {
    norefs <- list(
      traffic_light = "na",
      summary_text = "We found no references with DOIs, so none could be checked against FLoRA."
    )
    return(norefs)
  }
  # (a reference with several bib_match rows is in bib several times)
  n_doi <- nrow(unique(bib[, c("paper_id", "bib_id")]))

  ## join to flora table
  flora <- FLoRA() |>
    dplyr::select(
      doi = doi_o,
      replication_ref = apa_ref_r,
      replication_doi = doi_r,
      replication_url = url_r,
      replication_title = title_r,
      replication_alt = alt_identifier_r,
      replication_outcome = outcome,
      replication_type = type,
      original_ref = apa_ref_o
    )
  # FLoRA gives a few DOIs as the URL, without "https://doi.org/"
  bare <- flora$replication_doi %in% c(NA, "") & grepl("^10\\.", flora$replication_url)
  flora$replication_doi[bare] <- flora$replication_url[bare]

  # DOIs compared without a resolver prefix, with percent-encoding undone
  # ("%3c" for "<"), and in lower case, as DOIs are; the reference keeps its
  # own DOI (U157)
  no_prefix <- \(x) sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", trimws(x),
                        ignore.case = TRUE)
  doi_key <- function(x) {
    x <- no_prefix(x)
    x[!is.na(x)] <- curl::curl_unescape(x[!is.na(x)])
    tolower(x)
  }
  # words in lower case, without punctuation, with a space at each end so
  # that a title or a name is found only as whole words
  words <- function(x) {
    x[is.na(x)] <- ""
    paste0(" ", trimws(tolower(gsub("[^\\p{L}\\p{N}]+", " ", x, perl = TRUE))), " ")
  }
  # the surname of a reference's first author: the last word before the first
  # comma or "(" ("Nauts, S., ...", "Max Korbmacher, Ching Kwan, ...",
  # "Open Science Collaboration (2015)")
  first_author <- \(ref) sub("^.* ", "", trimws(words(sub("^\\s*([^,(]+).*$", "\\1", ref))))

  bib$.doi_key <- doi_key(bib$doi)
  flora$.doi_key <- doi_key(flora$doi)
  flora$doi <- NULL
  # a paper can cite an original twice, and FLoRA lists several replications
  table <- dplyr::inner_join(bib, flora, by = ".doi_key",
                             relationship = "many-to-many")
  table$.doi_key <- NULL
  bib$.doi_key <- NULL
  n_matched <- nrow(table)

  ## each replication's DOIs: its DOI, the DOIs among its alternative
  ## identifiers (a preprint, a project paper's individual report, or the
  ## project paper itself), and its URL when that is a DOI link. FLoRA
  ## separates identifiers by commas
  split_ids <- \(x) if (is.na(x)) character(0) else strsplit(x, ",\\s*")[[1]]
  rep_ids <- lapply(seq_len(nrow(table)), \(i) {
    x <- doi_key(c(table$replication_doi[i], split_ids(table$replication_alt[i]),
                   table$replication_url[i]))
    unique(x[!is.na(x) & grepl("^10\\.", x)])
  })

  ## remove rows that are already cited by the same paper: checked against
  ## every paper's references, paper B citing a replication hid paper A's
  ## citation of the original (U116). A reference matches by any of the
  ## replication's DOIs, or when its text holds both the replication's title
  ## and its first author's surname: this finds the replication cited
  ## without a DOI (#716), as another version with its own DOI (a preprint),
  ## or with a title the PDF reader ran into the journal name. The surname
  ## keeps apart replications with the same title, such as two
  ## reproductions of one original, or a replication titled like its original
  cited <- split(doi_key(bib$doi), bib$paper_id)
  # (a reference without text by its details in the reference list: a
  # replication cited there without a DOI was suggested as not cited)
  ref_words <- split(words(.ref_shown(refs$text, refs, paper)), refs$paper_id)
  rep_title <- words(table$replication_title)
  rep_author <- paste0(" ", first_author(table$replication_ref), " ")
  by_title <- nchar(rep_title) >= 22 & nchar(rep_author) >= 4  # title of 20+ characters
  in_text <- \(i, txt) by_title[i] & grepl(rep_title[i], txt, fixed = TRUE) &
    grepl(rep_author[i], txt, fixed = TRUE)
  # (two originals have the first author of their replication and its title
  # within their own: their own reference is not that of the replication)
  ref_dois <- split(doi_key(refs$doi), refs$paper_id)
  orig_doi <- doi_key(table$doi)
  orig_words <- words(table$original_ref)
  table$original_ref <- NULL
  already_cited <- vapply(seq_len(nrow(table)), \(i) {
    pid <- as.character(table$paper_id[i])
    txt <- ref_words[[pid]]
    if (in_text(i, orig_words[i])) txt <- txt[!ref_dois[[pid]] %in% orig_doi[i]]
    any(rep_ids[[i]] %in% cited[[pid]]) || any(in_text(i, txt))
  }, logical(1))
  table <- table[!already_cited, ]
  rep_ids <- rep_ids[!already_cited]
  rep_title <- rep_title[!already_cited]
  by_title <- by_title[!already_cited]

  ## remove rows whose replication is the citing paper itself: a replication
  ## report cites the original it replicates, and was told to cite itself
  ## (#695: 6 rows in 5 of 149 Meta-Psychology papers). FLoRA can list only
  ## the preprint or thesis of a published paper, so the paper's own title
  ## counts as well
  own <- paper_table(paper, "info", c("doi", "title", "published_date"))
  if (!"title" %in% names(own)) own$title <- rep(NA_character_, nrow(own))
  if (!"published_date" %in% names(own)) own$published_date <- rep(NA_character_, nrow(own))
  own_doi <- doi_key(own$doi[match(table$paper_id, own$paper_id)])
  own_title <- words(own$title[match(table$paper_id, own$paper_id)])
  is_self <- vapply(seq_len(nrow(table)), \(i)
    (!is.na(own_doi[i]) && nzchar(own_doi[i]) && own_doi[i] %in% rep_ids[[i]]) ||
      (by_title[i] && own_title[i] == rep_title[i]),
    logical(1))
  table <- table[!is_self, ]

  ## FLoRA has a few pairs in two rows, which differ only in the replication's
  ## other identifiers or in the quote
  rep_link <- ifelse(table$replication_doi %in% c(NA, ""),
                     table$replication_url, table$replication_doi)
  table <- table[!duplicated(data.frame(
    table[c("paper_id", "bib_id", "replication_ref", "replication_type", "replication_outcome")],
    rep_link)), ]

  ## remove rows whose replication came out more than a year after the paper:
  ## the authors could not have cited it (#716: a replication of 2023 was
  ## suggested to a paper of 2021). The replication's year is the one in
  ## brackets in FLoRA's reference; the paper's is that of `published_date`.
  ## A year's difference stays, as a paper can cite a replication in press.
  ## Without either year the row stays: a manuscript has no publication date,
  ## and its authors can still cite every replication
  own_year <- .ref_replication_year(own$published_date[match(table$paper_id, own$paper_id)])
  rep_year <- .ref_replication_year(table$replication_ref, in_brackets = TRUE)
  is_later <- !is.na(own_year) & !is.na(rep_year) & rep_year > own_year + 1L
  # each pair of an original and a replication counts once, also when a paper
  # cites the original twice (e.g. its DOI in two spellings) or two papers do
  pair <- \(t) paste(doi_key(t$doi), t$replication_doi, t$replication_url,
                     t$replication_ref, t$replication_type)
  n_later <- dplyr::n_distinct(pair(table[is_later, ]))
  table <- table[!is_later, ]

  # Remove trailing URLs from reference text to avoid duplication with link,
  # except in a project paper's reference that names the individual report
  # ("... Individual report available at https://osf.io/yt5q8/"): that URL is
  # the report itself, while the link added below is the project paper's DOI
  report_at <- "available at:?\\s+https?://"
  names_report <- grepl(report_at, table$replication_ref, ignore.case = TRUE)
  table$replication_ref[!names_report] <- trimws(gsub(
    "https?://[^[:space:]]+$", "",
    table$replication_ref[!names_report], ignore.case = TRUE
  ))

  # traffic_light ----
  tl <- if (nrow(table)) "info" else "na"

  # summary_table ----
  # (each pair once per paper)
  summary_table <- dplyr::summarise(
    table[!duplicated(paste(table$paper_id, pair(table))), ],
    .by = "paper_id",
    replications = dplyr::n(),
  )

  # what was left out for its date, said in the report
  later_text <- if (n_later > 0) sprintf(
    " We left out %d replication%s or reproduction%s published more than a year after the paper.",
    n_later, plural(n_later), plural(n_later)) else ""

  # summary_text & report ----
  if (nrow(table) == 0) {
    summary_text <- if (n_matched > 0) {
      "We found no replications or reproductions in the FLoRA database to add for the originals you cited."
    } else {
      "No citations to original studies in the FLoRA database were found."
    }
    report <- sprintf(
      "%s %s%s",
      .ref_checked_text(n_doi, n_refs), summary_text, later_text
    )
  } else {
    ## summary_text ----
    types <- table$replication_type[!duplicated(pair(table))]
    n_replications <- sum(types == "replication", na.rm = TRUE)
    n_reproductions <- sum(types == "reproduction", na.rm = TRUE)
    n_originals <- dplyr::n_distinct(doi_key(table$doi))

    if (n_reproductions == 0) {
      summary_text <- sprintf(
        "We found %d replication%s for %d original%s you cited.",
        n_replications, plural(n_replications), n_originals, plural(n_originals)
      )
    } else if (n_replications == 0) {
      summary_text <- sprintf(
        "We found %d reproduction%s for %d original%s you cited.",
        n_reproductions, plural(n_reproductions), n_originals, plural(n_originals)
      )
    } else {
      summary_text <- sprintf(
        "We found %d replication%s and %d reproduction%s for %d original%s you cited.",
        n_replications, plural(n_replications),
        n_reproductions, plural(n_reproductions),
        n_originals, plural(n_originals)
      )
    }

    ## report_text ----
    has_both_types <- n_replications > 0 && n_reproductions > 0

    if (n_reproductions == 0) {
      study_type_text <- plural(n_replications, "replication study", "replication studies")
      col_header <- "Replication"
    } else if (n_replications == 0) {
      study_type_text <- plural(n_reproductions, "reproduction study", "reproduction studies")
      col_header <- "Reproduction"
    } else {
      study_type_text <- "replication/reproduction studies"
      col_header <- "Replication/Reproduction"
    }

    report_text <- sprintf(
      "%s %s%s\n\nCheck if you are aware of the %s, and cite %s where appropriate.",
      .ref_checked_text(n_doi, n_refs), summary_text, later_text, study_type_text,
      plural(n_replications + n_reproductions, "it", "them")
    )

    ## report_table ----
    report_table <- table[, c("text", "replication_ref")]
    report_table$text <- .ref_shown(table$text, table, paper)
    # the individual report's URL (after "available at") becomes a link
    ref_html <- table$replication_ref
    at <- regexpr(report_at, ref_html, ignore.case = TRUE)
    report_part <- substring(ref_html, at)
    ref_html[names_report] <- paste0(
      substring(ref_html, 1, at - 1),
      gsub("(https?://)([^[:space:]]+)",
           "<a href='\\1\\2' target='_blank'>\\2</a>", report_part)
    )[names_report]

    # Create links using DOI if available, otherwise use URL
    has_doi <- !is.na(table$replication_doi) & table$replication_doi != ""
    # Format DOI links with doi: prefix to match format_ref() output
    rep_doi <- no_prefix(table$replication_doi)
    # an older DOI can hold "<" and ">", which would break the link
    doi_links <- link(
      url = paste0("https://doi.org/", gsub(">", "%3E", gsub("<", "%3C", rep_doi, fixed = TRUE), fixed = TRUE)),
      text = paste0("doi:", .report_html_escape_text(rep_doi))
    )
    replication_links <- ifelse(has_doi, doi_links, link(table$replication_url))

    # Only label entries with type if both replications and reproductions are present
    if (has_both_types) {
      type_label <- tools::toTitleCase(table$replication_type)
      report_table$replication_ref <- sprintf(
        "<b>[%s]</b> %s %s",
        type_label,
        ref_html,
        replication_links
      )
    } else {
      report_table$replication_ref <- sprintf(
        "%s %s",
        ref_html,
        replication_links
      )
    }
    names(report_table) <- c("Reference", col_header)

    # the type is in the column header, or in each row's label
    if (show_outcomes) {
      report_table$Outcome <- table$replication_outcome
    }

    ## report ----
    colwidths <- if (show_outcomes) c(.35, .45, .2) else c(.5, .5)
    report <- c(report_text, scroll_table(report_table, colwidths = colwidths))
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  )
}
