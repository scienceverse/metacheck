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
  .rw_refresh()
  int <- system.file("databases/retractionwatch.Rds", package = "metacheck")
  ext <- .rw_local_path()
  sig <- .rw_cache_sig(int, ext)

  if (identical(.rw_cache$sig, sig) && !is.null(.rw_cache$df)) {
    return(list(df = .rw_cache$df, doi_lower = .rw_cache$doi_lower))
  }

  # a row with a blank DOI matched every reference without a DOI in a join on
  # doi (ref_retraction filtered it first, other joins did not) (U15)
  no_blank <- function(x) {
    labels <- attributes(x)[intersect(c("date", "source", "source_sha256"), names(attributes(x)))]
    x$doi <- trimws(x$doi)
    x <- x[!is.na(x$doi) & nzchar(x$doi), , drop = FALSE]
    for (n in names(labels)) attr(x, n) <- labels[[n]]
    x
  }
  df <- no_blank(readRDS(int))

  if (file.exists(ext)) {
    ext_rw <- tryCatch(no_blank(readRDS(ext)), error = \(e) NULL)
    # a copy downloaded before the dates of the notices were kept (#716) has
    # no `retraction_date`, which ref_retraction reports
    if (.rw_usable(ext_rw, df)) {
      df <- ext_rw
    }
  }

  # a few DOIs are percent-encoded ("%3c" for "<") or end in a piece of a web
  # address ("#..."); only these are cleaned, as cleaning all takes seconds
  doi_lower <- df$doi
  coded <- grepl("[%#]", doi_lower)
  doi_lower[coded] <- doi_clean(doi_lower[coded])
  doi_lower <- tolower(doi_lower)
  .rw_cache$sig <- sig
  .rw_cache$df <- df
  .rw_cache$doi_lower <- doi_lower
  list(df = df, doi_lower = doi_lower)
}

# A downloaded copy is used when it is from the same or a later date than the
# built-in one and has every built-in column (a copy downloaded before the dates
# of the notices were kept, #716, has no `retraction_date`)
.rw_usable <- function(local, builtin) {
  is.data.frame(local) && all(names(builtin) %in% names(local)) &&
    isTRUE(attr(local, "date") >= attr(builtin, "date"))
}

#' RetractionWatch data
#'
#' DOIs and nature of statements from the Retraction Watch database, which Crossref keeps and updates every day. metacheck comes with a copy, and `retractionwatch()` (and the module `ref_retraction`) looks for a newer one at most once a day (option `metacheck.rw.check`, in days; `FALSE` never looks): first metacheck's own daily summary in its online snapshots (\url{https://github.com/scienceverse/snapshots}, at the European Open Science Cloud (EOSC) and then on GitHub), then Crossref's file on GitLab (\url{https://gitlab.com/crossref/retraction-watch-data}), summarised on this computer, and, when the copy in use is more than a week old, the Crossref Labs API. A newer copy is kept in `tools::R_user_dir("metacheck", "data")` and used from then on. Without an internet connection, or when no source answers, the copy kept last is used, or else the built-in one, without an error. `rw_date()` gives the date of the copy in use (the day Crossref last changed the file), and `attr(retractionwatch(), "source")` where it comes from.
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
#' 0.5.2.30) is not used.
#' @source \url{https://gitlab.com/crossref/retraction-watch-data}, or
#'   \url{https://api.labs.crossref.org/data/retractionwatch}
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
#' @returns the date of the copy that `retractionwatch()` uses: the day Crossref last changed the Retraction Watch file (for a copy from the Crossref Labs API, or one downloaded before metacheck 0.6.0.38, the day it was downloaded)
#' @export
#'
#' @examples
#' rw_date()
rw_date <- function() {
  attr(retractionwatch(), "date")
}

#' Update retractionwatch
#'
#' metacheck comes with a built-in copy of the Retraction Watch database, and `retractionwatch()` looks for a newer one once a day. `rw_update()` looks now, in the same order (metacheck's online snapshots, Crossref's file on GitLab, the Crossref Labs API; see [retractionwatch()]), and keeps the copy it gets in `tools::R_user_dir("metacheck", "data")`, also when it is not newer than the one in use. Crossref's file is more than 60 MB; it is summarised into a smaller table (about 0.5 MB) and not kept.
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
  got <- .rw_refresh(force = TRUE)
  if (!is.data.frame(got)) {
    stop("The Retraction Watch data could not be downloaded from metacheck's snapshots, GitLab or the Crossref Labs API; check the internet connection and try again", call. = FALSE)
  }
  invisible(.rw_local_path())
}

# Where retractionwatch() keeps a downloaded copy
.rw_local_path <- function() {
  file.path(tools::R_user_dir("metacheck", "data"), "retractionwatch.Rds")
}

# The places a newer copy is looked for, in order: metacheck's summary in the
# online snapshots (see .db_snapshot_bases()), Crossref's file on GitLab, and
# the Crossref Labs API, which Crossref is retiring (#305)
.rw_sources <- function() {
  c(lapply(.db_snapshot_bases(), \(u) list(kind = "snapshot", url = u)),
    list(list(kind = "gitlab", url = "https://gitlab.com/crossref/retraction-watch-data",
              api = "https://gitlab.com/api/v4/projects/crossref%2Fretraction-watch-data"),
         list(kind = "labs", url = "https://api.labs.crossref.org/data/retractionwatch")))
}

.rw_cache_check <- new.env(parent = emptyenv())

# Looks for a newer copy at most once a day (getOption("metacheck.rw.check"),
# in days; FALSE never), and keeps it at .rw_local_path(). The sources are asked
# in order (.rw_sources()); the first that answers decides, except a snapshot
# more than a week old (its daily update stopped), after which GitLab is asked
# too. Each request has a short time limit and no repeats, so without a
# connection this takes a few seconds once a day. With `force`, the daily limit
# is left out and the copy got is kept even when it is not newer. Gives the copy
# kept (a data frame), "current" when the newest copy is the one in use, or NULL
# when nothing was looked for or no source answered.
.rw_refresh <- function(force = FALSE) {
  stamp <- file.path(tools::R_user_dir("metacheck", "data"), "retractionwatch_checked.txt")
  if (force) {
    .db_stamp(stamp)
  } else if (!.db_check_due(stamp, getOption("metacheck.rw.check", 1), .rw_cache_check)) {
    return(invisible(NULL))
  }

  builtin <- readRDS(system.file("databases/retractionwatch.Rds", package = "metacheck"))
  local <- if (file.exists(.rw_local_path())) tryCatch(readRDS(.rw_local_path()), error = \(e) NULL)
  in_use <- if (.rw_usable(local, builtin)) local else builtin
  current <- if (force) NULL else in_use

  for (src in .rw_sources()) {
    got <- tryCatch(switch(src$kind,
      snapshot = .rw_from_snapshot(src$url, current, names(builtin)),
      gitlab = .rw_from_gitlab(src$url, src$api, current),
      labs = .rw_from_labs(src$url, current)
    ), error = \(e) NULL)
    if (is.null(got)) next
    if (identical(got, "stale")) next
    if (identical(got, "current")) return(invisible("current"))
    if (!force && !isTRUE(attr(got, "date") >= attr(in_use, "date"))) return(invisible("current"))
    saveRDS(got, .rw_local_path(), compress = "xz")
    return(invisible(got))
  }
  invisible(NULL)
}

# metacheck's daily summary in the online snapshots (databases/manifest.json,
# databases/retractionwatch/retractionwatch.csv, made by the snapshots'
# databases/publish.R from Crossref's file on GitLab): the copy, "current" when
# it is the copy in use, "stale" when it is more than a week old, or NULL when
# it cannot be read or lacks a column metacheck needs
.rw_from_snapshot <- function(base, current, columns) {
  snap <- .db_snapshot_entry(base, "retractionwatch", columns)
  if (is.null(snap)) return(NULL)
  entry <- snap$entry
  if (!is.null(current) && identical(attr(current, "source_sha256"), entry$sha256_source)) return("current")
  if (Sys.Date() - snap$checked > 7) return("stale")
  date <- as.Date(entry$version %||% "", optional = TRUE)
  if (is.na(date)) return(NULL)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.db_fetch(paste0(base, "/", snap$file$path), tmp))) return(NULL)
  if (!identical(unname(tools::md5sum(tmp)), snap$file$md5)) return(NULL)
  df <- as.data.frame(readr::read_csv(tmp, col_types = readr::cols(.default = "c"),
                                      na = character(0), progress = FALSE))
  if (!nrow(df) || !all(columns %in% names(df))) return(NULL)
  .rw_label(df, date, entry$source, entry$sha256_source)
}

# Crossref's file on GitLab, summarised here. GitLab's API gives the file's
# sha256 and its last commit in the headers of a small request, so the 60 MB
# file is only downloaded when it changed; it is downloaded at that commit, so
# the sha256 belongs to the file got (checked when digest is installed).
.rw_from_gitlab <- function(repo, api, current) {
  h <- .db_head(paste0(api, "/repository/files/retraction_watch.csv?ref=main"))
  sha <- h[["x-gitlab-content-sha256"]]
  commit <- h[["x-gitlab-last-commit-id"]]
  if (is.null(sha) || is.null(commit)) return(NULL)
  if (!is.null(current) && identical(attr(current, "source_sha256"), sha)) return("current")
  info <- .db_fetch_json(paste0(api, "/repository/commits/", commit))
  date <- as.Date(substr(info$committed_date %||% "", 1, 10), optional = TRUE)
  if (is.na(date)) return(NULL)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.db_fetch(paste0(repo, "/-/raw/", commit, "/retraction_watch.csv"), tmp))) return(NULL)
  if (requireNamespace("digest", quietly = TRUE) &&
      !identical(digest::digest(tmp, algo = "sha256", file = TRUE), sha)) return(NULL)
  df <- .rw_read_raw(tmp)
  if (is.null(df)) return(NULL)
  .rw_label(df, date, paste0(repo, "/-/blob/", commit, "/retraction_watch.csv"), sha)
}

# The Crossref Labs API, which Crossref is retiring (#305). It gives no date or
# checksum, so it is asked only when the copy in use is more than a week old
# (or by rw_update()), and its copy is dated the day it was downloaded.
.rw_from_labs <- function(url, current) {
  if (!is.null(current) && isTRUE(Sys.Date() - attr(current, "date") <= 7)) return("current")
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.db_fetch(paste0(url, "?", email()), tmp))) return(NULL)
  df <- .rw_read_raw(tmp)
  if (is.null(df)) return(NULL)
  .rw_label(df, Sys.Date(), url, NA_character_)
}

# Crossref's Retraction Watch file summarised (.rw_summarise()), or NULL when the
# file is not that file: the Labs API answers a refused request (e.g. one
# without an email address) with status 200 and an error message in JSON
.rw_read_raw <- function(path) {
  header <- tryCatch(readLines(path, n = 1, warn = FALSE), error = \(e) "")
  if (!length(header) || !all(vapply(c("OriginalPaperDOI", "RetractionNature", "RetractionDate"),
                                     grepl, logical(1), x = header[[1]], fixed = TRUE))) return(NULL)
  df <- .rw_summarise(utils::read.csv(path))
  if (!nrow(df)) return(NULL)
  df
}

.rw_label <- function(df, date, source, sha256) {
  attr(df, "date") <- date
  attr(df, "source") <- source
  attr(df, "source_sha256") <- sha256
  df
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
