#' Expand text
#'
#' If you have a table resulting from `text_search()` or a module return object, you can expand the text column to the full sentence, paragraph, or section. You can also set `plus` and `minus` to append and prepend sentences to the result (only when `expand_to` is "sentence").
#'
#' @param results_table the table to expand
#' @param paper a metacheck paper object or a list of paper objects to look up the expanded text from
#' @param expand_to whether to expand to the sentence, paragraph, div, or section level
#' @param plus append additional sentences after the target expansion
#' @param minus prepend additional sentences before the target expansion
#'
#' @returns a results table with the expanded text
#' @export
#'
#' @examples
#' # single paper search
#' paper <- demopaper()
#' res_tbl <- text_search(paper, "p =", return = "match")
#' expanded <- text_expand(res_tbl, paper)
#'
#' # with the sentences before and after
#' res_tbl <- text_search(paper, "error")
#' expanded <- text_expand(res_tbl, paper, plus = 1, minus = 1)
text_expand <- function(results_table,
                        paper,
                        expand_to = c("sentence", "paragraph", "div", "section"),
                        plus = 0, minus = 0) {
  paper_id <- section_id <- paragraph_id <- text_id <- text <- expanded <- NULL # ugh cmdcheck

  # check results_table and extract table if object
  if (!is.data.frame(results_table)) {
    if (inherits(results_table, "metacheck_module_output")) {
      results_table <- results_table$table
    } else if (.is_paper(results_table)) {
      results_table <- results_table$text
    } else {
      stop("The results table was not a table or object containing a table")
    }
  }

  expand_to <- match.arg(expand_to)
  if ((minus > 0 || plus > 0) && expand_to != "sentence") {
    message("Plus and minus only work when expand_to == 'sentence'")
  }

  # Short-circuit empty results without summarizing the whole paper
  if (nrow(results_table) == 0L) {
    out <- results_table
    out$expanded <- character(0)
    return(out)
  }

  # set up full text table from session-prepared text (skips regex ".*" scan) ----
  by <- c("paper_id", "section_id", "paragraph_id", "text_id", "text")
  prep <- .text_search_prepare(paper, tables = TRUE)
  ft_all <- prep$text
  ft_all <- ft_all[!ft_all$section_type %in% "references", , drop = FALSE]

  # Pre-filter to only rows whose grouping keys appear in results_table before
  # cleaning text and summarizing sentences/paragraphs.
  prefilter_cols <- switch(
    expand_to,
    sentence = if (minus > 0 || plus > 0) {
      c("paper_id", "section_id", "paragraph_id")
    } else {
      c("paper_id", "section_id", "paragraph_id", "text_id")
    },
    paragraph = c("paper_id", "section_id", "paragraph_id"),
    div = c("paper_id", "section_id", "paragraph_id"),
    section = c("paper_id", "section_id")
  )
  keep_mask <- rep(TRUE, nrow(ft_all))
  for (col in intersect(prefilter_cols, names(results_table))) {
    keep_mask <- keep_mask & (ft_all[[col]] %in% results_table[[col]])
  }
  ft <- ft_all[keep_mask, by, drop = FALSE]

  if (nrow(ft) > 0L) {
    ft$text <- gsub("\\s+", " ", ft$text)
    ft$text <- gsub(" , ", ", ", ft$text, fixed = TRUE)
    ft$text <- gsub("<~p~>", "\n\n", ft$text, fixed = TRUE)
    ft <- unique(ft)
  }

  # set up expand_to ----
  if (expand_to == "sentence") {
    by <- by[1:4]
    text <- ft |>
      dplyr::summarise(
        expanded = paste(text, collapse = " "),
        .by = dplyr::all_of(by)
      )
  } else {
    # collapse sentences within paragraphs separated by spaces
    by <- by[1:3]
    text_p <- ft |>
      dplyr::summarise(
        expanded = paste(text, collapse = " "),
        .by = dplyr::all_of(by)
      )

    if (expand_to == "section") {
      # collapse paragraphs within sections separated by line breaks
      by <- by[1:2]
    }

    text <- text_p |>
      dplyr::summarise(
        expanded = paste(expanded, collapse = "\n\n"),
        .by = dplyr::all_of(by)
      )
  }

  # expand sentences ----
  if ((minus > 0 || plus > 0) && expand_to == "sentence") {
    # cut down to relevant sentences
    text <- lapply(-minus:plus, function(offset) {
      coords <- results_table[c("paper_id", "section_id", "paragraph_id", "text_id")]
      coords$exp_text_id <- coords$text_id + offset
      coords
    }) |>
      do.call(rbind, args = _) |>
      unique() |>
      dplyr::left_join(text, by = c("paper_id", "section_id", "paragraph_id", "exp_text_id" = "text_id")) |>
      dplyr::filter(!is.na(expanded)) |>
      dplyr::summarise(
        expanded = paste(expanded, collapse = " "),
        .by = dplyr::all_of(c("paper_id", "section_id", "paragraph_id", "text_id"))
      )
  }

  # join to results and process
  join_by <- intersect(by, names(results_table))
  expanded_table <- results_table |>
    dplyr::left_join(text, by = join_by, suffix = c("", ".full"))

  # if expanded doesn't match anything, at least return the text
  expanded_table$expanded <- ifelse(is.na(expanded_table$expanded),
    expanded_table$text,
    expanded_table$expanded
  )

  return(expanded_table)
}

#' @rdname text_expand
#' @export
expand_text <- text_expand
