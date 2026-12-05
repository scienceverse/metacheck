#' Search text
#'
#' Search the text of a paper or list of paper objects. Also works on the table results of a `text_search()` call.
#'
#' @details
#' The section argument can take a vector of section names, or a PERL regular expression (use ".*" to match all sections). Possible section types are abstract, intro, method, results, discussion, references, acknowledgment, funding, endnote, footnote, table, figure, and unknown. The default includes all sections except references, tables and figures.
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
                        include_refs = FALSE) {
  return <- match.arg(return)
  text <- NULL # hack to stop cmdcheck warning :(
  if (isTRUE(fixed)) ignore.case <- FALSE

  # iterate and combine if multiple patterns ----
  if (length(pattern) > 1) {
    matches <- lapply(pattern, \(p) {
      text_search(paper, p, return,
                  ignore.case, fixed, perl,
                  exclude, search_header, include_refs)
    })

    if (exclude) {
      # identify entries in all returned tables
      tbl <- Reduce(dplyr::intersect, matches) |> unique()
    } else {
      # combine all returned tables and exclude duplicates
      tbl <- do.call(dplyr::bind_rows, args = matches) |> unique()
    }

    return(tbl)
  }

  # test pattern for errors (TODO: deal with warnings + errors)
  test_pattern <- tryCatch(
    grep(pattern, "test",
      ignore.case = ignore.case,
      perl = perl, fixed = fixed
    ),
    error = function(e) {
      stop("Check the pattern argument in '", pattern, "':\n",
        e$message,
        call. = FALSE
      )
    }
  )

  if (is.data.frame(paper)) {
    text <- paper
  } else if (.is_paper(paper) || .is_paper_list(paper)) {
    text <- paper_table(paper, "text")

    # add headers and section types
    sections <- paper_table(paper, "section")
    cols <- c("section_id", "paper_id", "header", "section_type")
    if (all(cols %in% names(sections))) {
      text <- dplyr::left_join(
        text, sections[, cols],
        by = cols[1:2],
        # TODO: figure out why this is needed
        relationship = "many-to-many" # quiet some warnings?
      )
    }
  } else if (is.vector(paper) && is.character(paper)) {
    text <- data.frame(text = paper)
  } else {
    stop("The paper argument doesn't seem to be a scivrs_paper object or a list of paper objects")
  }

  # make sure all columns exist
  required_cols <- c("text", "text_id", "section_id", "paragraph_id",
                     "paper_id", "header", "section_type")
  missing_cols <- setdiff(required_cols, names(text))
  for (m in missing_cols) {
    text[[m]] <- rep(NA, nrow(text))
  }

  if ("text" %in% missing_cols) text$text <- text[[1]]

  # filter reference section ----
  if (include_refs) {
    section_filter <- rep(TRUE, nrow(text))
  } else {
    section_filter <- !text$section_type %in% "references"
  }
  ft <- text[section_filter, ]

  # get all rows with a text match ----
  match_rows <- .search_kept(pattern, ft$text, "sentence",
                             ignore.case = ignore.case,
                             perl = perl, fixed = fixed)

  # add all rows with a header match ----
  if (search_header) {
    header_match_rows <- .search_kept(pattern, ft$header, "header",
                                      ignore.case = ignore.case,
                                      perl = perl, fixed = fixed)
    match_rows <- match_rows | header_match_rows
  }

  if (exclude) match_rows <- !match_rows
  ft_match <- ft[match_rows, ]

  # add back the other parts----
  paragraph_marker <- "<~p~>"

  if (return == "sentence") {
    ft_match_all <- ft_match
  } else if (return == "match") {
    ft_match_all <- ft_match
    matches <- .search_kept(pattern, ft_match$text, "sentence",
                            ignore.case = ignore.case,
                            perl = perl, fixed = fixed,
                            search = gregexpr)
    ft_match_all$text <- regmatches(ft_match$text, matches)
    text_lens <- sapply(ft_match_all$text, length)
    rowrep <- rep(seq_along(text_lens), text_lens)
    longtext <- unlist(ft_match_all$text)
    ft_match_all <- ft_match_all[rowrep, ]
    if (is.null(longtext)) longtext <- character(0)
    ft_match_all$text <- longtext
  } else {
    # recombine paragraphs first
    pgroups <- c("section_type", "header", "section_id", "paragraph_id", "paper_id")
    ft_p <- dplyr::summarise(ft,
      text = paste(text, collapse = " "),
      .by = dplyr::all_of(pgroups)
    )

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
      sec_header <- ft[!duplicated(ft[, c("section_id", "paper_id")]),
                       c("section_id", "paper_id", "header")]
      ft_match_all <- dplyr::left_join(ft_match_all, sec_header,
                                       by = c("section_id", "paper_id"))
    }
  }

  all_cols <- names(ft)

  if (return == "match") {
    ft_match_all <- ft_match_all[, all_cols]
  } else if (nrow(ft_match_all) > 0) {
    # add back sentence and paragraph markers
    ft_match_all$text <- gsub("\\s+", " ", ft_match_all$text)
    ft_match_all$text <- gsub(" , ", ", ", ft_match_all$text)
    ft_match_all$text <- gsub(paragraph_marker, "\n\n", ft_match_all$text)
    missing_match_cols <- setdiff(all_cols, names(ft_match_all))
    for (mc in missing_match_cols) {
      ft_match_all[[mc]] <- NA
      # ft_match_all[[mc]] <- methods::as(ft_match_all[[mc]], typeof(ft[[mc]]))
    }
    ft_match_all <- ft_match_all[, all_cols]
  } else {
    # empty df with same structure
    ft_match_all <- ft[c(), ]
  }

  if (return == "match") {
    ft_match_unique <- dplyr::tibble(ft_match_all)
  } else {
    ft_match_unique <- unique(ft_match_all) |> dplyr::tibble()
  }

  # remove all-NA columns
  # for (n in names(ft_match_unique)) {
  #   if (all(is.na(ft_match_unique[[n]]))) {
  #     ft_match_unique[[n]] <- NULL
  #   }
  # }

  # remove text if read from first column
  if ("text" %in% missing_cols) ft_match_unique$text <- NULL

  # return vector if input is vector
  if (is.atomic(paper)) ft_match_unique <- ft_match_unique$text

  return(ft_match_unique)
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
