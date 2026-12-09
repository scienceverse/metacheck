#' Affiliation Check
#'
#' @description
#' Check whether every listed author has an institutional affiliation in the
#' manuscript metadata.
#'
#' @details
#' Inspects the `author` and `affiliation` tables of a paper (as extracted by
#' `bibr`, GROBID, or publisher JATS/XML). For each listed author, checks
#' whether at least one institutional affiliation is linked via
#' `affiliation$author_ids` (or `author$affiliation` when present) and reports
#' any authors without an affiliation, as well as ROR identifiers when available.
#'
#' If affiliations are present in the document metadata but not linked to
#' individual authors via `author_ids`, the module reports them and returns a
#' yellow light so an editor can confirm that every author is covered.
#'
#' @keywords general
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a list
affiliation_check <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  ids <- paper_id(paper)
  au <- tryCatch(paper_table(paper, "author"), error = \(e) NULL)
  aff <- tryCatch(paper_table(paper, "affiliation"), error = \(e) NULL)

  fmt_name <- function(df, i) {
    lit <- if ("literal" %in% names(df)) as.character(df$literal[i]) else NA_character_
    giv <- if ("given" %in% names(df)) as.character(df$given[i]) else NA_character_
    fam <- if ("family" %in% names(df)) as.character(df$family[i]) else NA_character_
    if (!is.na(fam) && nzchar(trimws(fam))) {
      parts <- c(if (!is.na(giv) && nzchar(trimws(giv))) trimws(giv), trimws(fam))
      return(paste(parts, collapse = " "))
    }
    if (!is.na(lit) && nzchar(trimws(lit))) return(trimws(lit))
    sprintf("Author %d", i)
  }

  fmt_aff <- function(df, i) {
    txt <- if ("text" %in% names(df)) as.character(df$text[i]) else NA_character_
    inst <- if ("institution" %in% names(df)) as.character(df$institution[i]) else NA_character_
    if (!is.na(txt) && nzchar(trimws(txt))) return(trimws(txt))
    if (!is.na(inst) && nzchar(trimws(inst))) return(trimws(inst))
    ""
  }

  rows <- list()
  sum_rows <- list()

  for (pid in ids) {
    au_p <- if (is.data.frame(au) && nrow(au)) {
      if ("paper_id" %in% names(au)) au[au$paper_id == pid, , drop = FALSE] else au
    } else NULL
    aff_p <- if (is.data.frame(aff) && nrow(aff)) {
      if ("paper_id" %in% names(aff)) aff[aff$paper_id == pid, , drop = FALSE] else aff
    } else NULL

    n_au <- if (is.data.frame(au_p)) nrow(au_p) else 0L
    n_aff <- if (is.data.frame(aff_p)) nrow(aff_p) else 0L

    if (n_au == 0L) {
      sum_rows[[length(sum_rows) + 1L]] <- data.frame(
        paper_id = pid,
        n_authors = 0L,
        n_affiliations = n_aff,
        n_with_affiliation = 0L,
        n_missing_affiliation = 0L,
        all_affiliated = NA,
        stringsAsFactors = FALSE
      )
      next
    }

    has_author_ids <- n_aff > 0L && "author_ids" %in% names(aff_p) &&
      any(lengths(aff_p$author_ids) > 0L)
    has_direct_col <- "affiliation" %in% names(au_p) &&
      any(!is.na(au_p$affiliation) & nzchar(trimws(as.character(au_p$affiliation))))

    unlinked_text <- if (n_aff > 0L && !has_author_ids && !has_direct_col) {
      vals <- vapply(seq_len(n_aff), \(j) fmt_aff(aff_p, j), character(1))
      vals <- vals[nzchar(vals)]
      paste(vals, collapse = "; ")
    } else ""

    n_with <- 0L
    for (i in seq_len(n_au)) {
      aid <- if ("author_id" %in% names(au_p)) suppressWarnings(as.integer(au_p$author_id[i])) else i
      nm <- fmt_name(au_p, i)
      matched_affs <- character(0)
      matched_rors <- character(0)

      if (has_author_ids && !is.na(aid)) {
        for (j in seq_len(n_aff)) {
          aids <- suppressWarnings(as.integer(unlist(aff_p$author_ids[[j]])))
          if (aid %in% aids) {
            label <- fmt_aff(aff_p, j)
            if (nzchar(label)) matched_affs <- c(matched_affs, label)
            if ("ror" %in% names(aff_p)) {
              r <- as.character(aff_p$ror[j])
              if (!is.na(r) && nzchar(trimws(r))) matched_rors <- c(matched_rors, trimws(r))
            }
          }
        }
      }
      if (!length(matched_affs) && has_direct_col) {
        direct <- as.character(au_p$affiliation[i])
        if (!is.na(direct) && nzchar(trimws(direct))) matched_affs <- trimws(direct)
      }

      has_one <- length(matched_affs) > 0L
      if (has_one) n_with <- n_with + 1L

      rows[[length(rows) + 1L]] <- data.frame(
        paper_id = pid,
        author_id = aid,
        author = nm,
        affiliation = if (has_one) paste(unique(matched_affs), collapse = "; ") else NA_character_,
        ror = if (length(matched_rors)) paste(unique(matched_rors), collapse = "; ") else NA_character_,
        has_affiliation = has_one,
        unlinked_affiliations = nzchar(unlinked_text),
        stringsAsFactors = FALSE
      )
    }

    sum_rows[[length(sum_rows) + 1L]] <- data.frame(
      paper_id = pid,
      n_authors = as.integer(n_au),
      n_affiliations = as.integer(n_aff),
      n_with_affiliation = as.integer(n_with),
      n_missing_affiliation = as.integer(n_au - n_with),
      all_affiliated = if (nzchar(unlinked_text)) NA else (n_with == n_au),
      stringsAsFactors = FALSE
    )
  }

  table <- if (length(rows)) {
    dplyr::bind_rows(rows)
  } else {
    data.frame(
      paper_id = character(0), author_id = integer(0), author = character(0),
      affiliation = character(0), ror = character(0),
      has_affiliation = logical(0), unlinked_affiliations = logical(0),
      stringsAsFactors = FALSE
    )
  }
  summary_table <- dplyr::bind_rows(sum_rows)

  total_au <- sum(summary_table$n_authors, na.rm = TRUE)
  total_with <- sum(summary_table$n_with_affiliation, na.rm = TRUE)
  total_aff <- sum(summary_table$n_affiliations, na.rm = TRUE)
  has_unlinked <- any(table$unlinked_affiliations %in% TRUE)

  if (total_au == 0L) {
    tl <- "na"
    summary_text <- "No author metadata was found in the paper, so affiliations could not be checked."
    report <- summary_text
  } else if (total_with == total_au) {
    tl <- "green"
    summary_text <- sprintf(
      "All %d author%s have a listed institutional affiliation.",
      total_au, plural(total_au)
    )
    report <- c(summary_text, scroll_table(table[, c("author", "affiliation", "ror"), drop = FALSE], maxrows = 10))
  } else if (total_with == 0L && total_aff == 0L) {
    tl <- "red"
    summary_text <- sprintf(
      "No institutional affiliations were found for any of the %d author%s.",
      total_au, plural(total_au)
    )
    report <- c(
      summary_text,
      "Check that institutional affiliations are provided for every author on the title page.",
      scroll_table(table[, c("author", "has_affiliation"), drop = FALSE], maxrows = 10)
    )
  } else if (has_unlinked && total_with == 0L) {
    tl <- "yellow"
    summary_text <- sprintf(
      "Found %d affiliation%s for %d author%s, but they are not linked to individual authors; verify by hand.",
      total_aff, plural(total_aff), total_au, plural(total_au)
    )
    report <- summary_text
  } else {
    tl <- "yellow"
    missing_au <- table$author[!(table$has_affiliation %in% TRUE)]
    summary_text <- sprintf(
      "%d of %d author%s have a linked affiliation; %d missing (%s).",
      total_with, total_au, plural(total_au),
      length(missing_au), paste(utils::head(missing_au, 5), collapse = ", ")
    )
    report <- c(
      summary_text,
      scroll_table(table[, c("author", "affiliation", "has_affiliation"), drop = FALSE], maxrows = 10)
    )
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(n_authors = 0L, n_affiliations = 0L, n_with_affiliation = 0L, n_missing_affiliation = 0L),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
