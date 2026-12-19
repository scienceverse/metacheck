#' The address of the Scienceverse Database search API
#'
#' Datasette on metacheck's SURF server (scienceverse/surf-research-cloud,
#' tasks/scienceverse_api.yml), or the address in the environment variable
#' SCIENCEVERSE_API_URL.
#' @noRd
.scienceverse_api_url <- function() {
  rep_if(Sys.getenv("SCIENCEVERSE_API_URL"),
         "https://metacheckserve.metacheck.src.surf-hosted.nl/scienceverse-api",
         replace = "")
}

#' Ask the Scienceverse Database search API
#'
#' One GET request for one page of rows (`_shape=objects`, with the column
#' names: `_extra=columns`, which Datasette 1.0 gives only when asked). The
#' server allows
#' 120 requests a minute per address and answers 429 above that, and 503
#' while it restarts with a new database: both are tried again, up to 3
#' times. An error answer stops with the server's message.
#'
#' @param path the path after the API's address, such as
#'   "scienceverse/variables.json"
#' @param query a named list of query parameters
#' @param api_url the API's address
#'
#' @returns a list: `rows` (a list of rows, each a named list), `columns`,
#'   `truncated`, and `next` (the token for the next page, or NULL)
#' @noRd
.scienceverse_get <- function(path, query = list(),
                              api_url = .scienceverse_api_url()) {
  req <- .mc_request(paste0(sub("/+$", "", api_url), "/", path))
  req <- do.call(httr2::req_url_query,
                 c(list(req), query, `_shape` = "objects", `_extra` = "columns")) |>
    httr2::req_retry(max_tries = 3, retry_on_failure = TRUE,
                     is_transient = \(resp) httr2::resp_status(resp) %in%
                       c(429, 502, 503, 504),
                     backoff = \(i) 20 * i) |>
    httr2::req_error(is_error = \(resp) FALSE) |>
    httr2::req_timeout(120)
  resp <- httr2::req_perform(req)
  body <- tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE),
    error = \(e) NULL)
  if (httr2::resp_status(resp) != 200 || !is.list(body) ||
      isFALSE(body$ok)) {
    msg <- if (is.list(body) && length(body$error)) body$error else
      paste("HTTP", httr2::resp_status(resp))
    # Datasette's own pages give an error as HTML
    msg <- gsub("\\s+", " ", gsub("<[^>]+>", "", msg))
    stop("The Scienceverse Database search API: ", trimws(msg), call. = FALSE)
  }
  nxt <- body[["next"]]
  if (!(is.character(nxt) || is.numeric(nxt)) || length(nxt) != 1) nxt <- NULL
  list(rows = body$rows,
       columns = unique(unlist(body$columns)),
       truncated = isTRUE(body$truncated),
       `next` = if (!is.null(nxt)) as.character(nxt))
}

#' Rows from the search API as a data frame
#'
#' All pages' rows are converted together, so a column whose values are
#' numbers on one page and text on another becomes text, and a missing
#' value (null) becomes NA.
#'
#' @param rows a list of rows, each a named list
#' @param columns the column names, used when there are no rows
#' @returns a data frame
#' @noRd
.scienceverse_df <- function(rows, columns) {
  if (length(rows) == 0) {
    df <- rep(list(character()), length(columns)) |>
      stats::setNames(columns) |>
      as.data.frame(check.names = FALSE)
    return(df)
  }
  json <- jsonlite::toJSON(rows, auto_unbox = TRUE, null = "null",
                           na = "null", digits = NA)
  df <- jsonlite::fromJSON(json, simplifyVector = TRUE)
  df <- as.data.frame(df, check.names = FALSE)
  # a column that is null in every row is not in fromJSON's result
  for (col in setdiff(columns, names(df))) df[[col]] <- NA
  df[, intersect(c(columns, names(df)), names(df)), drop = FALSE]
}

#' Search the Scienceverse Database
#'
#' Searches the Scienceverse Database (the studies, data files, variables,
#' scales, code files and references that metacheck found in open data
#' repositories, \url{https://www.scienceverse.org/scienceverse-database/})
#' through its search API on metacheck's SURF server. Every result has every
#' word of `q` (in any order, in any of the fields searched), and is given
#' with the study it belongs to.
#'
#' What each kind of result is searched by:
#' \describe{
#'   \item{variables}{name, label, question and value codes}
#'   \item{scales}{name, instrument, code, abbreviation, items and answers}
#'   \item{studies}{title, authors, keywords, description and DOI}
#'   \item{code}{the text of the code files}
#'   \item{references}{the cited works' title, authors, journal and DOI}
#' }
#'
#' The search API gives at most 1000 results for one search, best matches
#' first; a warning says when there are more. [scienceverse_table()] gives
#' all rows of a table that match, and [scienceverse_sql()] any query. Set
#' the environment variable `SCIENCEVERSE_API_URL` to use another server.
#'
#' @param q the words to search for
#' @param what what to search: "variables", "scales", "studies", "code" or
#'   "references"
#'
#' @returns a data frame with one row per result
#' @export
#' @seealso [scienceverse_table()], [scienceverse_sql()]
#'
#' @examples
#' \donttest{
#' # try(): when the server does not answer, the error is shown and the examples go on
#' try(scienceverse_search("rosenberg self-esteem", "scales"))
#' }
scienceverse_search <- function(q, what = c("variables", "scales", "studies",
                                            "code", "references")) {
  what <- match.arg(what)
  if (!is.character(q) || length(q) != 1 || is.na(q)) {
    stop("q must be one character string", call. = FALSE)
  }
  page <- .scienceverse_get(paste0("scienceverse/search_", what, ".json"),
                            list(q = q))
  if (page$truncated) {
    warning("More than ", length(page$rows), " results: only the best ",
            length(page$rows), " are given. Use more words, or ",
            "scienceverse_table() or scienceverse_sql() for all.",
            call. = FALSE)
  }
  .scienceverse_df(page$rows, page$columns)
}

#' Rows of a table of the Scienceverse Database
#'
#' Gives the rows of one table of the Scienceverse Database that match the
#' filters, through its search API on metacheck's SURF server, 1000 rows per
#' request. The tables are described in the database's
#' \href{https://github.com/scienceverse/scienceverse-database/blob/main/scripts/build_api_db.py}{scripts/build_api_db.py};
#' the main ones are studies, authors, files, variables, scales,
#' scale_items, code_files, works and study_references.
#'
#' Each filter is a column name and a value: `study_id = "psyarxiv-egra2_v3"`
#' keeps the rows with that value. A name can end in an operation:
#' `n__gt = 100` (greater than), `__gte`, `__lt`, `__lte`, `__not`,
#' `__contains`, `__startswith`, `__isnull = 1`, or `__in =
#' "a,b"` (one of these values).
#'
#' @param table the table's name
#' @param ... filters (see Details)
#' @param search words to search for in the table's text columns, for tables
#'   with a search index (studies, variables, scales, works, code_texts)
#' @param max_rows the most rows to get; a warning says when the table has
#'   more that match
#'
#' @returns a data frame
#' @export
#' @seealso [scienceverse_search()], [scienceverse_sql()]
#'
#' @examples
#' \donttest{
#' # try(): when the server does not answer, the error is shown and the examples go on
#' try(scienceverse_table("scales", study_id = "psyarxiv-egra2_v3"))
#' }
scienceverse_table <- function(table, ..., search = NULL, max_rows = 10000) {
  if (!is.character(table) || length(table) != 1 ||
      !grepl("^[A-Za-z_][A-Za-z0-9_]*$", table)) {
    stop("table must be the name of one table", call. = FALSE)
  }
  filters <- list(...)
  if (length(filters) && (is.null(names(filters)) || any(names(filters) == ""))) {
    stop("every filter needs a column name, such as study_id = \"psyarxiv-egra2_v3\"",
         call. = FALSE)
  }
  filters <- lapply(filters, \(x) paste(x, collapse = ","))
  if (!is.null(search)) filters[["_search"]] <- search
  rows <- list()
  columns <- character()
  token <- NULL
  repeat {
    query <- c(filters, list(`_size` = min(1000, max_rows - length(rows))))
    if (!is.null(token)) query[["_next"]] <- token
    page <- .scienceverse_get(paste0("scienceverse/", table, ".json"), query)
    # SQLite reads an unknown column name as text, so a misspelled filter
    # gave no rows instead of an error
    if (is.null(token)) {
      unknown <- setdiff(sub("__[a-z]+$", "", setdiff(names(filters), "_search")),
                         page$columns)
      if (length(unknown)) {
        stop("The table ", table, " has no column ",
             paste(unknown, collapse = ", "), call. = FALSE)
      }
    }
    rows <- c(rows, page$rows)
    columns <- page$columns
    token <- page[["next"]]
    if (is.null(token) || length(page$rows) == 0) break
    if (length(rows) >= max_rows) {
      warning("More than ", max_rows, " rows match: only the first ",
              max_rows, " are given (max_rows).", call. = FALSE)
      break
    }
  }
  .scienceverse_df(rows, columns)
}

#' Ask the Scienceverse Database with SQL
#'
#' Runs one read-only SQLite query on the Scienceverse Database through its
#' search API on metacheck's SURF server. The server stops a query after 5
#' seconds and gives at most 1000 rows; a warning says when there were more
#' (page through them with `limit` and `offset`). The tables are described in
#' the database's
#' \href{https://github.com/scienceverse/scienceverse-database/blob/main/scripts/build_api_db.py}{scripts/build_api_db.py}.
#' The full-text indexes are the tables studies_fts, variables_fts,
#' scales_fts, works_fts and code_texts_fts (SQLite FTS5).
#'
#' @param sql the query
#' @param params a named list of values for parameters in the query, such
#'   as `list(study = "psyarxiv-egra2_v3")` for `:study`
#'
#' @returns a data frame
#' @export
#' @seealso [scienceverse_search()], [scienceverse_table()]
#'
#' @examples
#' \donttest{
#' # try(): when the server does not answer, the error is shown and the examples go on
#' try(scienceverse_sql("select source, count(*) as n from studies group by source"))
#' try(scienceverse_sql("select name, n_items, alpha from scales where study_id = :study",
#'                      params = list(study = "psyarxiv-egra2_v3")))
#' }
scienceverse_sql <- function(sql, params = list()) {
  if (!is.character(sql) || length(sql) != 1 || is.na(sql)) {
    stop("sql must be one character string", call. = FALSE)
  }
  if (!is.list(params) || (length(params) &&
      (is.null(names(params)) || any(names(params) == "")))) {
    stop("params must be a named list, such as list(study = \"psyarxiv-egra2_v3\")",
         call. = FALSE)
  }
  page <- .scienceverse_get("scienceverse/-/query.json", c(list(sql = sql), params))
  if (page$truncated) {
    warning("More than ", length(page$rows), " rows: only the first ",
            length(page$rows), " are given. Use limit and offset to get ",
            "the others.", call. = FALSE)
  }
  .scienceverse_df(page$rows, page$columns)
}
