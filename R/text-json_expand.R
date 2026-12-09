#' Expand a JSON column
#'
#' It is useful to ask an LLM to return data in JSON structured format, but can be frustrating to extract the data, especially where the LLM makes syntax mistakes. This function tries to expand a column with a JSON-formatted response into columns and deals with it gracefully (sets an 'error' column to "parsing error") if there are errors. It also fixes column data types, if possible.
#'
#' @param table the table with a column to expand
#' @param col the name or index of the column to expand (defaults to "answer" or the first column)
#' @param suffix the suffix for the extracted columns if they conflict with names in the table
#'
#' @returns the table plus the expanded columns
#' @export
#'
#' @examples
#' table <- data.frame(
#'   paper_id = 1:5,
#'   answer = c(
#'     '{"number": "1", "letter": "A", "bool": true}',
#'     '{"number": "2", "letter": "B", "bool": "FALSE"}',
#'     '{"number": "3", "letter": "", "bool": null}',
#'     "oh no, the LLM misunderstood",
#'     '{"number": "5", "letter": ["E", "F"], "bool": false}'
#'   )
#' )
#'
#' expanded <- json_expand(table, "answer")
#' expanded
json_expand <- function(table, col = "answer", suffix = c("", ".json")) {
  # handle non-table input
  if (is.vector(table)) table <- data.frame(json = table)
  # nothing to expand: the join below stopped on the empty expansion
  # ("Join columns in `y` must be present in the data", U151)
  if (nrow(table) == 0) return(table)
  if (is.null(table[[col]])) col <- 1

  table$.temp_id. <- seq_along(table[[1]])

  # expand JSON text
  to_expand <- table[[col]]
  expanded <- lapply(seq_along(to_expand), \(i) {
    tryCatch(
      {
        json <- gsub('"null"', "null", to_expand[[i]])
        json <- gsub(".*```json\\s*\\n", "", json)
        json <- gsub("\\n\\s*```.*", "", json)
        # jsonlite reads a "_row" key as row names, so that column was lost
        # and nested values next to it were mangled; read it as an ordinary
        # column under another name, then give it its name back (U9)
        json <- gsub('"_row"(\\s*:)', '".json_expand_row."\\1', json)
        # Never let jsonlite::fromJSON() treat untrusted text as a URL to fetch
        # or a local path to read (D27): parse strictly from an in-memory
        # rawConnection so fromJSON() never touches the network or filesystem
        # (while still accepting valid inputs like UTF-8 BOM that fromJSON handles).
        if (!is.character(json) || length(json) != 1L || is.na(json) || !nzchar(trimws(json))) {
          stop("invalid JSON")
        }
        con <- rawConnection(charToRaw(enc2utf8(json)), open = "rb")
        on.exit(close(con), add = TRUE)
        j <- jsonlite::fromJSON(con)
        restore_row <- function(x) {
          if (is.list(x)) {
            names(x)[names(x) %in% ".json_expand_row."] <- "_row"
            x[] <- lapply(x, restore_row)
          }
          x
        }
        j <- restore_row(j)
        # nested objects as columns of their own ("v.k"): turned into text
        # whole, each row read "c(1, NA)" (U9)
        if (is.data.frame(j)) j <- jsonlite::flatten(j)
        if (length(j) == 0) {
          j <- data.frame(error = NA_character_)
        }

        if (is.atomic(j) && is.null(names(j))) {
          j <- data.frame(error = "not a list")
        }

        # j <- lapply(j, \(x) I(list(x)))
        if (!is.data.frame(j)) {
          j <- lapply(j, paste, collapse = ";")
        }

        # make all character to avoid bind conflicts
        j[] <- lapply(j, as.character)
        j$.temp_id. <- i

        j
      },
      error = \(e) {
        return(data.frame(.temp_id. = i, error = "parsing error"))
      }
    )
  }) |>
    do.call(dplyr::bind_rows, args = _)


  # fix data types from making all char
  for (i in names(expanded)) {
    expanded[[i]] <- utils::type.convert(expanded[[i]], as.is = TRUE)
  }

  # get rid of error column if exists and no errors
  if (!is.null(expanded[["error"]]) && all(is.na(expanded$error))) {
    expanded$error <- NULL
  }

  # add expanded to table
  joined_tbl <- dplyr::left_join(table, expanded, by = ".temp_id.", suffix = suffix)
  joined_tbl$.temp_id. <- NULL

  return(joined_tbl)
}
