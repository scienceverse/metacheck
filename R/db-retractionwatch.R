.rw_cache <- new.env(parent = emptyenv())

.rw_cache_sig <- function(int, ext) {
  fi_int <- file.info(int)
  fi_ext <- if (file.exists(ext)) file.info(ext) else NULL
  paste(
    int, format(as.numeric(fi_int$mtime), digits = 17), fi_int$size,
    ext, !is.null(fi_ext),
    if (!is.null(fi_ext)) format(as.numeric(fi_ext$mtime), digits = 17) else "",
    if (!is.null(fi_ext)) fi_ext$size else "",
    sep = "|"
  )
}

.rw_index <- function() {
  int <- system.file("databases/retractionwatch.Rds", package = "metacheck")
  ext <- tools::R_user_dir("metacheck", "data") |>
    file.path("retractionwatch.Rds")
  sig <- .rw_cache_sig(int, ext)

  if (identical(.rw_cache$sig, sig) && !is.null(.rw_cache$df)) {
    return(list(df = .rw_cache$df, doi_lower = .rw_cache$doi_lower))
  }

  # a row with a blank DOI matched every reference without a DOI in a join on
  # doi (ref_retraction filtered it first, other joins did not) (U15)
  no_blank <- function(x) {
    date <- attr(x, "date")
    x$doi <- trimws(x$doi)
    x <- x[!is.na(x$doi) & nzchar(x$doi), , drop = FALSE]
    attr(x, "date") <- date
    x
  }
  df <- no_blank(readRDS(int))

  if (file.exists(ext)) {
    ext_rw <- no_blank(readRDS(ext))
    ext_date <- attr(ext_rw, "date")
    int_date <- attr(df, "date")
    # a copy downloaded before the dates of the notices were kept (#716) has
    # no `retraction_date`, which ref_retraction reports
    if (ext_date > int_date && "retraction_date" %in% names(ext_rw)) {
      df <- ext_rw
    }
  }

  doi_lower <- tolower(df$doi)
  .rw_cache$sig <- sig
  .rw_cache$df <- df
  .rw_cache$doi_lower <- doi_lower
  list(df = df, doi_lower = doi_lower)
}

#' RetractionWatch data
#'
#' DOIs and nature of statements from the RetractionWatch database. Use `rw_date()` to find the date it was downloaded, and `rw_update()` to update it.
#'
#' @format A data frame with 65000+ rows and 3 columns:
#' \describe{
#'   \item{doi}{Document ID}
#'   \item{retractionwatch}{Nature of note(s), separated by ";"}
#'   \item{retraction_date}{The date of each note ("YYYY-MM-DD"), separated by
#'     ";" in the order of `retractionwatch`; the earliest date when the
#'     database has several notes of one nature for a document}
#' }
#'
#' A copy downloaded with `rw_update()` before the dates were kept (metacheck
#' 0.5.2.30) is not used: the built-in table is used until `rw_update()` is
#' run again.
#' @source \url{https://api.labs.crossref.org/data/retractionwatch}, or
#'   \url{https://gitlab.com/crossref/retraction-watch-data}
#'
#' @returns a data frame
#' @export
#'
#' @examples
#' retractionwatch() |> head()
retractionwatch <- function() {
  .rw_index()$df
}

#' @rdname retractionwatch
#' @export
rw <- retractionwatch

#' Get date retractionwatch was updated
#'
#' @returns the date
#' @export
#'
#' @examples
#' rw_date()
rw_date <- function() {
  attr(retractionwatch(), "date")
}

#' Update retractionwatch
#'
#' metacheck comes with a built-in data frame called `retractionwatch`. We update it regularly, but you can use this function to download the newest version. The download is >50MB, but this function will summarise the information into a smaller version (~0.5 MB) and delete the original file.
#'
#' The data come from the Crossref Labs API. Crossref is retiring that API;
#' when it cannot be reached, Crossref's copy on GitLab
#' (<https://gitlab.com/crossref/retraction-watch-data>) is used.
#'
#' @returns the path to the data frame (invisibly)
#' @export
#'
#' @examples
#' \dontrun{
#' # downloads the Retraction Watch database into tools::R_user_dir("metacheck", "data")
#' rw_update()
#' }
rw_update <- function() {

  # download newest RW update
  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout))
  options(timeout = 300)

  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)

  # Crossref is retiring the Labs API, so its copy on GitLab is the fallback
  # (#305). On 10 November 2026 the Labs file was still the newer one: it had
  # 29 records (up to Record ID 74700) that GitLab's (up to 74620) had not.
  # A failed download is not read as the data: the Labs API answers a refused
  # request (e.g. one without an email address) with status 200 and an error
  # message in JSON, so the file must start with the Retraction Watch columns.
  urls <- c(
    paste0("https://api.labs.crossref.org/data/retractionwatch?", email()),
    "https://gitlab.com/crossref/retraction-watch-data/-/raw/main/retraction_watch.csv"
  )
  ok <- FALSE
  for (url in urls) {
    resp <- tryCatch(
      .mc_request(url) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform(path = tmp),
      error = \(e) NULL
    )
    if (!is.null(resp) && httr2::resp_status(resp) == 200) {
      header <- tryCatch(readLines(tmp, n = 1, warn = FALSE),
                         error = \(e) "")
      if (length(header) && grepl("OriginalPaperDOI", header[[1]], fixed = TRUE) &&
          grepl("RetractionNature", header[[1]], fixed = TRUE)) {
        ok <- TRUE
        break
      }
    }
  }
  if (!ok) {
    stop("Could not download the Retraction Watch data from ",
         paste(sub("\\?.*$", "", urls), collapse = " or "), call. = FALSE)
  }

  # decrease size
  retractionwatch <- .rw_summarise(utils::read.csv(tmp))

  attr(retractionwatch, "date") <- Sys.Date()

  # how/where to save this file?
  # https://blog.r-hub.io/2020/03/12/user-preferences/
  dir <- tools::R_user_dir("metacheck", "data")
  dir.create(dir, FALSE, TRUE)
  path <- file.path(dir, "retractionwatch.Rds")
  saveRDS(retractionwatch, path, compress = "xz")

  invisible(path)
}

#' The Retraction Watch file as metacheck's small table
#'
#' One row per document: the natures of its notes and the date of each. The
#' natures of one document keep the order of the file; of several notes of one
#' nature the earliest date is kept, as that is when a reader could first know
#' of it. Records without a DOI or a nature are left out.
#'
#' @param x the Retraction Watch file as a data frame, with the columns
#'   `OriginalPaperDOI`, `RetractionNature` and `RetractionDate` (written as
#'   month/day/year, "6/8/2023 0:00")
#' @returns a data frame with `doi`, `retractionwatch` and `retraction_date`
#'   (see [retractionwatch()])
#' @noRd
.rw_summarise <- function(x) {
  doi <- kind <- date <- NULL
  date_iso <- as.character(as.Date(as.character(x$RetractionDate), format = "%m/%d/%Y"))
  x <- data.frame(doi = trimws(x$OriginalPaperDOI),
                  kind = x$RetractionNature,
                  date = date_iso)
  x <- x[!is.na(x$doi) & x$doi != "unavailable" & x$doi != "" &   # U15
           !is.na(x$kind) & x$kind != "", , drop = FALSE]
  earliest <- function(d) if (all(is.na(d))) "" else min(d, na.rm = TRUE)
  x |>
    dplyr::summarise(date = earliest(date), .by = c(doi, kind)) |>
    dplyr::summarise(retractionwatch = paste(kind, collapse = ";"),
                     retraction_date = paste(date, collapse = ";"),
                     .by = doi) |>
    as.data.frame()
}
