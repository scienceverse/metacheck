#' Search text
#'
#' Search the text of a paper or list of paper objects. Also works on the table results of a `text_search()` call.
#'
#' @details
#' To search only some sections, filter the result on its `section_type` column, for example `text_search(paper, "power") |> dplyr::filter(section_type == "method")`. Possible section types are abstract, intro, method, results, discussion, references, acknowledgment, funding, endnote, footnote, table, figure, and unknown. The reference section is searched only when `include_refs = TRUE`.
#'
#' @param paper a paper object or a list of paper objects
#' @param pattern the regex pattern to search for, if a vector with length > 1, the patterns will be searched separately and combined
#' @param return the kind of text to return, the full sentence, paragraph, header, or section that the text is in, or just the (regex) match, or all body text for a paper (paper_id)
#' @param ignore.case whether to ignore case when text searching
#' @param fixed logical. If TRUE, pattern is a string to be matched as is. Overrides all conflicting arguments.
#' @param perl logical. Should Perl-compatible regexps be used?
#' @param exclude should matches be included or excluded
#' @param search_header also search the header
#' @param include_refs whether to include the reference section in the search
#' @param tables whether to also search the cells of the paper's tables. Each row of a table is searched as one line of text, in which a value in a column headed by a statistic is written as in a sentence ("Conflict, b = 0.41, t = 5.25, p < .001"). The result then has the columns `place` ("table_cell" for a table row; "body", "table_note" or "figure_caption" for the text) and `table_id`. A table row has a `text_id` of 1,000,000,000 or more, so that it comes after the text, and is a paragraph of its own (`paragraph_id` equal to `text_id`). Only a paper or a list of papers has tables.
#'
#' @return a data frame of matches
#' @export
#'
#' @examples
#' paper <- demopaper()
#' all_text <- text_search(paper)
#' study <- text_search(paper, "study")
#' equations <- text_search(paper, "\\b\\S+\\s*(=|<)\\s*[0-9\\.]+", return = "match")
#' no_numbers <- text_search(paper, "\\d", exclude = TRUE)
text_search <- function(paper, pattern = ".*",
                        return = c("sentence", "paragraph", "section", "header", "match", "paper_id"),
                        ignore.case = TRUE,
                        fixed = FALSE,
                        perl = FALSE,
                        exclude = FALSE,
                        search_header = FALSE,
                        include_refs = FALSE,
                        tables = TRUE) {
  return <- match.arg(return)
  text <- NULL # hack to stop cmdcheck warning :(
  if (isTRUE(fixed)) ignore.case <- FALSE

  # Validate all patterns upfront before preparing tables
  if (is.null(pattern) || length(pattern) == 0L) {
    stop("Check the pattern argument: pattern must be non-empty.", call. = FALSE)
  }
  for (p in pattern) {
    tryCatch(
      grep(p, "test",
        ignore.case = ignore.case,
        perl = perl, fixed = fixed
      ),
      error = function(e) {
        stop("Check the pattern argument in '", p, "':\n",
          e$message,
          call. = FALSE
        )
      }
    )
  }

  # Prepare the joined text+section table once (session-memoized for papers)
  prep <- .text_search_prepare(paper, tables = isTRUE(tables))
  text_tbl <- prep$text
  missing_cols <- prep$missing_cols

  # filter reference section ----
  if (include_refs) {
    ft <- text_tbl
  } else {
    section_filter <- !text_tbl$section_type %in% "references"
    ft <- text_tbl[section_filter, , drop = FALSE]
  }

  all_cols <- names(ft)
  paragraph_marker <- "<~p~>"

  # Fast one-pass path for return = "sentence" (both single & multi-pattern)
  if (return == "sentence") {
    if (length(pattern) == 1L) {
      match_rows <- .search_kept(pattern, ft$text, "sentence",
                                 ignore.case = ignore.case,
                                 perl = perl, fixed = fixed)
      if (search_header) {
        header_match_rows <- .search_kept(pattern, ft$header, "header",
                                          ignore.case = ignore.case,
                                          perl = perl, fixed = fixed)
        match_rows <- match_rows | header_match_rows
      }
      if (exclude) match_rows <- !match_rows
      ft_match_all <- ft[match_rows, , drop = FALSE]
    } else if (exclude) {
      # Intersection of excluded rows = rows matching NONE of the patterns
      keep <- rep(TRUE, nrow(ft))
      for (p in pattern) {
        mr <- .search_kept(p, ft$text, "sentence",
                           ignore.case = ignore.case,
                           perl = perl, fixed = fixed)
        if (search_header) {
          hmr <- .search_kept(p, ft$header, "header",
                              ignore.case = ignore.case,
                              perl = perl, fixed = fixed)
          mr <- mr | hmr
        }
        keep <- keep & !mr
      }
      ft_match_all <- ft[keep, , drop = FALSE]
    } else {
      # Union in pattern order, preserving exact bind_rows() + unique() order
      idx_list <- lapply(pattern, function(p) {
        mr <- .search_kept(p, ft$text, "sentence",
                           ignore.case = ignore.case,
                           perl = perl, fixed = fixed)
        if (search_header) {
          hmr <- .search_kept(p, ft$header, "header",
                              ignore.case = ignore.case,
                              perl = perl, fixed = fixed)
          mr <- mr | hmr
        }
        which(mr)
      })
      idx <- unlist(idx_list, use.names = FALSE)
      if (length(idx)) idx <- idx[!duplicated(idx)]
      ft_match_all <- ft[idx, , drop = FALSE]
    }

    if (nrow(ft_match_all) > 0) {
      ft_match_all$text <- gsub("\\s+", " ", ft_match_all$text)
      ft_match_all$text <- gsub(" , ", ", ", ft_match_all$text, fixed = TRUE)
      ft_match_all$text <- gsub(paragraph_marker, "\n\n", ft_match_all$text, fixed = TRUE)
      ft_match_all <- ft_match_all[, all_cols, drop = FALSE]
    } else {
      ft_match_all <- ft[c(), , drop = FALSE]
    }

    ft_match_unique <- unique(ft_match_all) |> dplyr::tibble()
    if ("text" %in% missing_cols) ft_match_unique$text <- NULL
    if (is.atomic(paper)) ft_match_unique <- ft_match_unique$text
    return(ft_match_unique)
  }

  # Precompute recombined paragraphs once when needed for multi-pattern calls
  ft_p <- NULL
  sec_header <- NULL
  if (return != "match") {
    pgroups <- c("section_type", "header", "section_id", "paragraph_id", "paper_id")
    ft_p <- dplyr::summarise(ft,
      text = paste(text, collapse = " "),
      .by = dplyr::all_of(pgroups)
    )
    if (return == "section") {
      sec_header <- ft[!duplicated(ft[, c("section_id", "paper_id"), drop = FALSE]),
                       c("section_id", "paper_id", "header"), drop = FALSE]
    }
  }

  run_one_pattern <- function(p) {
    # get all rows with a text match ----
    match_rows <- .search_kept(p, ft$text, "sentence",
                               ignore.case = ignore.case,
                               perl = perl, fixed = fixed)

    # add all rows with a header match ----
    if (search_header) {
      header_match_rows <- .search_kept(p, ft$header, "header",
                                        ignore.case = ignore.case,
                                        perl = perl, fixed = fixed)
      match_rows <- match_rows | header_match_rows
    }

    if (exclude) match_rows <- !match_rows
    ft_match <- ft[match_rows, , drop = FALSE]

    if (return == "match") {
      ft_match_all <- ft_match
      matches <- .search_kept(p, ft_match$text, "sentence",
                              ignore.case = ignore.case,
                              perl = perl, fixed = fixed,
                              search = gregexpr)
      ft_match_all$text <- regmatches(ft_match$text, matches)
      text_lens <- lengths(ft_match_all$text)
      rowrep <- rep(seq_along(text_lens), text_lens)
      longtext <- unlist(ft_match_all$text)
      ft_match_all <- ft_match_all[rowrep, , drop = FALSE]
      if (is.null(longtext)) longtext <- character(0)
      ft_match_all$text <- longtext
    } else {
      if (return == "paragraph") {
        groups <- c("section_type", "header", "section_id", "paragraph_id", "paper_id")
      } else if (return == "header") {
        groups <- c("section_type", "header", "section_id", "paper_id")
      } else if (return == "section") {
        groups <- c("section_type", "section_id", "paper_id")
      } else if (return == "paper_id") {
        groups <- c("paper_id")
      }

      ft_match_all <- dplyr::semi_join(ft_p, ft_match, by = groups) |>
        dplyr::summarise(
          text = paste(text, collapse = paragraph_marker),
          .by = dplyr::all_of(groups)
        )

      # each section's header: grouped without it, the header column was NA
      # (coi_check's overinclusive tables named no section) (U80)
      if (return == "section" && nrow(ft_match_all) > 0) {
        ft_match_all <- dplyr::left_join(ft_match_all, sec_header,
                                         by = c("section_id", "paper_id"))
      }
    }

    if (return == "match") {
      ft_match_all <- ft_match_all[, all_cols, drop = FALSE]
    } else if (nrow(ft_match_all) > 0) {
      # add back sentence and paragraph markers
      ft_match_all$text <- gsub("\\s+", " ", ft_match_all$text)
      ft_match_all$text <- gsub(" , ", ", ", ft_match_all$text, fixed = TRUE)
      ft_match_all$text <- gsub(paragraph_marker, "\n\n", ft_match_all$text, fixed = TRUE)
      missing_match_cols <- setdiff(all_cols, names(ft_match_all))
      for (mc in missing_match_cols) {
        ft_match_all[[mc]] <- NA
      }
      ft_match_all <- ft_match_all[, all_cols, drop = FALSE]
    } else {
      # empty df with same structure
      ft_match_all <- ft[c(), , drop = FALSE]
    }

    if (return == "match") {
      out <- dplyr::tibble(ft_match_all)
    } else {
      out <- unique(ft_match_all) |> dplyr::tibble()
    }
    if ("text" %in% missing_cols) out$text <- NULL
    if (is.atomic(paper)) out <- out$text
    out
  }

  if (length(pattern) == 1L) {
    return(run_one_pattern(pattern))
  }

  matches <- lapply(pattern, run_one_pattern)
  if (is.atomic(paper)) {
    if (exclude) {
      return(Reduce(intersect, matches) |> unique())
    }
    return(unlist(matches, use.names = FALSE) |> unique())
  }
  if (exclude) {
    Reduce(dplyr::intersect, matches) |> unique()
  } else {
    do.call(dplyr::bind_rows, args = matches) |> unique()
  }
}

# Prepare the joined text+section table for text_search() / text_expand().
# Memoized per active run session for scivrs_paper / scivrs_paperlist objects.
.text_search_prepare <- function(paper, tables = FALSE) {
  if (.is_paper(paper) || .is_paper_list(paper)) {
    return(.session_memo("text_search_prep", paper, function() {
      text <- paper_table(paper, "text")
      sections <- paper_table(paper, "section")
      cols <- c("section_id", "paper_id", "header", "section_type")
      with_sections <- function(text) {
        if (all(cols %in% names(sections))) .text_join_sections(text, sections, cols) else text
      }
      text <- with_sections(text)
      # the rows of the tables, after the text (.table_lines())
      if (tables) {
        text$place <- .p_place(text, paper)
        text$table_id <- rep(NA_integer_, nrow(text))
        lines <- .table_lines(paper)
        if (nrow(lines)) {
          lines <- with_sections(lines[, c("text", "text_id", "paragraph_id", "section_id",
                                           "paper_id", "place", "table_id")])
          text <- dplyr::bind_rows(text, lines)
        }
      }
      .text_ensure_required_cols(text)
    }, extra = tables))
  }

  if (is.data.frame(paper)) {
    text <- paper
  } else if (is.vector(paper) && is.character(paper)) {
    text <- data.frame(text = paper)
  } else {
    stop("The paper argument doesn't seem to be a scivrs_paper object or a list of paper objects")
  }
  .text_ensure_required_cols(text)
}

# Fast unique-key lookup attaching `header` and `section_type` from `sections`
# onto `text`, falling back to dplyr::left_join() whenever keys are duplicated,
# contain NAs, or overlap existing columns in `text`.
.text_join_sections <- function(text, sections, cols) {
  can_fast <- !any(c("header", "section_type") %in% names(text)) &&
    all(c("section_id", "paper_id") %in% names(text)) &&
    !anyNA(text$section_id) && !anyNA(sections$section_id) &&
    !anyNA(text$paper_id) && !anyNA(sections$paper_id)

  if (can_fast) {
    if (nrow(sections) == 0L) {
      idx <- rep(NA_integer_, nrow(text))
      text$header <- sections$header[idx]
      text$section_type <- sections$section_type[idx]
      return(text)
    }
    one_paper <- length(unique(sections$paper_id)) == 1L &&
      (nrow(text) == 0L || all(text$paper_id == sections$paper_id[[1L]]))
    if (one_paper) {
      if (!anyDuplicated(sections$section_id)) {
        idx <- match(text$section_id, sections$section_id)
        text$header <- sections$header[idx]
        text$section_type <- sections$section_type[idx]
        return(text)
      }
    } else {
      sec_key <- paste0(sections$paper_id, "\x1f", sections$section_id)
      if (!anyDuplicated(sec_key)) {
        txt_key <- paste0(text$paper_id, "\x1f", text$section_id)
        idx <- match(txt_key, sec_key)
        text$header <- sections$header[idx]
        text$section_type <- sections$section_type[idx]
        return(text)
      }
    }
  }

  dplyr::left_join(
    text, sections[, cols],
    by = cols[1:2],
    relationship = "many-to-many"
  )
}

.text_ensure_required_cols <- function(text) {
  required_cols <- c("text", "text_id", "section_id", "paragraph_id",
                     "paper_id", "header", "section_type")
  missing_cols <- setdiff(required_cols, names(text))
  for (m in missing_cols) {
    text[[m]] <- rep(NA, nrow(text))
  }
  if ("text" %in% missing_cols) text$text <- text[[1]]
  list(text = text, missing_cols = missing_cols)
}

#' @rdname text_search
#' @export
search_text <- text_search

# grepl() and gregexpr() for text_search(). When the search of a text gives a warning, most
# often PCRE's "match limit exceeded" (the pattern needed too many steps on
# one sentence), grepl() still returns a result: that text counts as not
# matching and every other text was searched as usual. A tryCatch() around
# grepl() returned nothing at all instead, so one hard sentence emptied the
# search of a whole paper list without a word (#645: extract_eq() returned 0
# rows for 21 papers and for the whole corpus around each). Now the result is
# kept, and one warning says how many texts could not be searched and why.
# `what` names the texts in that warning ("sentence" or "header"); `search`
# is grepl or gregexpr (which gives -1, no match, for such a text).
.search_kept <- function(pattern, x, what = "sentence", ..., search = grepl) {
  problems <- character(0)
  found <- withCallingHandlers(
    search(pattern, x, ...),
    warning = function(w) {
      problems <<- c(problems, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  # a text that could not be read (invalid UTF-8) counts as not matching
  if (is.logical(found)) found[is.na(found)] <- FALSE

  if (length(problems) > 0) {
    # R gives one warning per text, "PCRE error 'match limit exceeded' for
    # element 2": the reason is the message without its element number
    reasons <- sub("\\s*for element \\d+\\s*$", "", problems)
    reasons <- unique(trimws(gsub("\\s+", " ", reasons)))
    # extract_eq()'s pattern is over 1,000 characters
    shown <- if (nchar(pattern) > 60) paste0(substr(pattern, 1, 60), "...") else pattern
    n <- length(problems)
    warning(n, " ", what,
            if (n == 1) " was not searched and counts" else "s were not searched and count",
            " as not matching the pattern '",
            shown, "': ", paste(reasons, collapse = "; "),
            call. = FALSE)
  }

  found
}
