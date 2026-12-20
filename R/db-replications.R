.flora_cache <- new.env(parent = emptyenv())

.miscite_cache <- new.env(parent = emptyenv())

.miscite_db <- function() {
  path <- system.file("databases/miscite.Rds", package = "metacheck")
  fi <- file.info(path)
  sig <- paste(path, format(as.numeric(fi$mtime), digits = 17), fi$size, sep = "|")
  if (identical(.miscite_cache$sig, sig) && !is.null(.miscite_cache$df)) {
    return(.miscite_cache$df)
  }
  df <- readRDS(path)
  .miscite_cache$sig <- sig
  .miscite_cache$df <- df
  df
}

#' FORRT Library of Reproduction and Replication Attempts (FLoRA)
#'
#' FLoRA database containing DOIs of original studies and replications. metacheck comes with a copy, and `FLoRA()` looks for a newer one at most once a day (option `metacheck.flora.check`, in days; `FALSE` never looks): first metacheck's own daily summary of FLoRA in its online snapshots (\url{https://github.com/scienceverse/snapshots}, on GitHub and then at the EOSC), then the `flora.csv` that FORRT prepares every night in \url{https://github.com/forrtproject/flora-validation}, summarised on this computer, then the latest FLoRA version on Zenodo. A newer copy is kept in `tools::R_user_dir("metacheck", "data")` and used from then on. Without an internet connection, or when no source answers, `FLoRA()` uses the copy it kept last, or else the built-in one, without an error. `FLoRA_date()` gives the date of the copy in use, `attr(FLoRA(), "version")` its version (the date FORRT prepared the file, or the Zenodo version) and `attr(FLoRA(), "source")` where it comes from.
#'
#' @format A data frame with 10 columns:
#' \describe{
#'   \item{doi_o}{DOI of original study}
#'   \item{apa_ref_o}{APA reference of original study}
#'   \item{doi_r}{DOI of replication study (may be NA if url_r is provided)}
#'   \item{apa_ref_r}{APA reference of replication study}
#'   \item{url_r}{URL of replication study (used when DOI is not available)}
#'   \item{title_r}{title of replication study}
#'   \item{alt_identifier_r}{other identifiers of the replication study, separated by commas: a preprint, the individual report of a study in a project paper, or that project paper}
#'   \item{outcome}{replication outcome; for a reproduction, its computational reproducibility and robustness outcomes (e.g., "computationally reproducible, robustness not checked")}
#'   \item{outcome_quote}{quote describing replication outcome}
#'   \item{type}{replication or reproduction}
#' }
#' @source FORRT's FLoRA repository, \url{https://github.com/forrtproject/flora-validation}, and FLoRA releases on Zenodo, \doi{10.5281/zenodo.24461022} (all versions)
#'
#' @returns a data frame
#' @export
#'
#' @examples
#' FLoRA()
FLoRA <- function() {
  .FLoRA_refresh()
  int <- system.file("databases/FLoRA.Rds", package = "metacheck")
  ext <- .FLoRA_local_path()

  fi_int <- file.info(int)
  fi_ext <- if (file.exists(ext)) file.info(ext) else NULL
  sig <- paste(
    int, format(as.numeric(fi_int$mtime), digits = 17), fi_int$size,
    ext, !is.null(fi_ext),
    if (!is.null(fi_ext)) format(as.numeric(fi_ext$mtime), digits = 17) else "",
    if (!is.null(fi_ext)) fi_ext$size else "",
    sep = "|"
  )
  if (identical(.flora_cache$sig, sig) && !is.null(.flora_cache$df)) {
    return(.flora_cache$df)
  }

  df <- readRDS(int)

  # a downloaded copy is used when it is from the same or a later date and has
  # every built-in column (the former OSF download lacks some)
  if (!is.null(fi_ext)) {
    ext_FLoRA <- tryCatch(readRDS(ext), error = \(e) NULL)
    if (is.data.frame(ext_FLoRA) && all(names(df) %in% names(ext_FLoRA)) &&
        isTRUE(attr(ext_FLoRA, "date") >= attr(df, "date"))) {
      df <- ext_FLoRA
    }
  }

  .flora_cache$sig <- sig
  .flora_cache$df <- df
  df
}

#' Get date of the FLoRA copy in use
#'
#' @returns the date of the FLoRA copy that `FLoRA()` uses: the day FORRT prepared it, or the publication date of its Zenodo version
#' @export
#'
#' @examples
#' FLoRA_date()
FLoRA_date <- function() {
  attr(FLoRA(), "date")
}

#' Update FLoRA
#'
#' metacheck comes with a built-in copy of FLoRA, and `FLoRA()` looks for a newer one once a day. `FLoRA_update()` looks now, in the same order as `FLoRA()` (metacheck's online snapshots, FORRT's repository, Zenodo; see [FLoRA()]), and keeps the copy it gets in `tools::R_user_dir("metacheck", "data")`, also when it is not newer than the one in use.
#'
#' @returns the path to the data frame (invisibly)
#' @export
#'
#' @examples
#' \dontrun{
#' # downloads FLoRA into tools::R_user_dir("metacheck", "data")
#' FLoRA_update()
#' }
FLoRA_update <- function() {
  got <- .FLoRA_refresh(force = TRUE)
  if (is.null(got)) {
    stop("FLoRA could not be downloaded from metacheck's snapshots, FORRT's repository or Zenodo; check the internet connection and try again", call. = FALSE)
  }
  invisible(.FLoRA_local_path())
}

# Where FLoRA() keeps a downloaded copy
.FLoRA_local_path <- function() {
  file.path(tools::R_user_dir("metacheck", "data"), "FLoRA.Rds")
}

# The places a newer FLoRA is looked for, in order: metacheck's summary in the
# online snapshots (at getOption("metacheck.snapshot.url"), by default GitHub,
# and then at the EOSC; FALSE leaves these out), FORRT's nightly file, and the
# latest version on Zenodo
.FLoRA_sources <- function() {
  snap <- getOption("metacheck.snapshot.url", .prereg_snapshot_url)
  snap <- if (is.character(snap) && length(snap) && nzchar(snap[1])) {
    unique(sub("/+$", "", c(snap[1], "https://s3.eu-1.iaas.open-science-cloud.ec.europa.eu/metacheck")))
  } else character(0)
  c(lapply(snap, \(u) list(kind = "snapshot", url = u)),
    list(list(kind = "forrt", url = "https://raw.githubusercontent.com/forrtproject/flora-validation/main/output"),
         list(kind = "zenodo", url = "https://zenodo.org/api/records/24461022/versions/latest")))
}

# Looks for a newer FLoRA at most once a day (getOption("metacheck.flora.check"),
# in days; FALSE never), and keeps it at .FLoRA_local_path(). The sources are
# asked in order (.FLoRA_sources()); the first that answers decides, except a
# snapshot more than a week old (its daily update stopped), after which FORRT is
# asked too. Each request has a short time limit and no repeats, so without a
# connection this takes a few seconds once a day. With `force`, the daily limit
# is left out and the copy got is kept even when it is not newer. Gives the copy
# kept (a data frame), "current" when the newest copy is the one in use, or NULL
# when nothing was looked for or no source answered.
.FLoRA_refresh <- function(force = FALSE) {
  stamp <- file.path(tools::R_user_dir("metacheck", "data"), "FLoRA_checked.txt")
  if (!force) {
    every <- getOption("metacheck.flora.check", 1)
    if (isFALSE(every) || !is.numeric(every) || isTRUE(.flora_cache$checked)) return(invisible(NULL))
    .flora_cache$checked <- TRUE
    last <- suppressWarnings(as.numeric(tryCatch(readLines(stamp, n = 1, warn = FALSE), error = \(e) NA)))
    if (every > 0 && length(last) && !is.na(last) && as.numeric(Sys.time()) - last < every * 86400) return(invisible(NULL))
  }
  dir.create(dirname(stamp), recursive = TRUE, showWarnings = FALSE)
  # the attempt counts also when there is no connection: once a day is enough
  try(writeLines(sprintf("%.0f", as.numeric(Sys.time())), stamp), silent = TRUE)

  builtin <- readRDS(system.file("databases/FLoRA.Rds", package = "metacheck"))
  local <- if (file.exists(.FLoRA_local_path())) tryCatch(readRDS(.FLoRA_local_path()), error = \(e) NULL)
  in_use <- if (is.data.frame(local) && all(names(builtin) %in% names(local)) &&
                isTRUE(attr(local, "date") >= attr(builtin, "date"))) local else builtin
  current <- if (force) NULL else in_use

  for (src in .FLoRA_sources()) {
    got <- tryCatch(switch(src$kind,
      snapshot = .FLoRA_from_snapshot(src$url, current, names(builtin)),
      forrt = .FLoRA_from_forrt(src$url, current, names(builtin)),
      zenodo = .FLoRA_from_zenodo(src$url, current, names(builtin))
    ), error = \(e) NULL)
    if (is.null(got)) next
    if (identical(got, "stale")) next
    if (identical(got, "current")) return(invisible("current"))
    if (!force && !isTRUE(attr(got, "date") >= attr(in_use, "date"))) return(invisible("current"))
    saveRDS(got, .FLoRA_local_path(), compress = "xz")
    return(invisible(got))
  }
  invisible(NULL)
}

# A file at an address on the web, or under a folder on disk (a copy of the
# snapshots, or tests), to `path`: TRUE when it was got, else NULL. A short time
# to connect, and no repeats, so a computer without a connection is not kept
# waiting.
.FLoRA_fetch <- function(url, path) {
  if (!grepl("^https?://", url)) {
    from <- path.expand(url)
    if (!file.exists(from)) return(NULL)
    return(if (file.copy(from, path, overwrite = TRUE)) TRUE else NULL)
  }
  resp <- tryCatch(
    .mc_request(url, low_speed_time = 30) |>
      httr2::req_options(connecttimeout = 5L) |>
      httr2::req_timeout(300) |>
      httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform(path = path),
    error = \(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) != 200) return(NULL)
  TRUE
}

.FLoRA_fetch_json <- function(url) {
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.FLoRA_fetch(url, tmp))) return(NULL)
  tryCatch(jsonlite::fromJSON(paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                              simplifyVector = FALSE),
           error = \(e) NULL)
}

.FLoRA_read_csv <- function(path, na) {
  as.data.frame(readr::read_csv(path, col_types = readr::cols(.default = "c"),
                                na = na, progress = FALSE))
}

# metacheck's daily summary in the online snapshots (databases/manifest.json,
# databases/flora/flora.csv, made by the snapshots' databases/publish.R): the
# copy, "current" when it is the copy in use, "stale" when it is more than a
# week old, or NULL when it cannot be read or lacks a column metacheck needs
.FLoRA_from_snapshot <- function(base, current, columns) {
  manifest <- .FLoRA_fetch_json(paste0(base, "/databases/manifest.json"))
  entry <- manifest$databases$flora
  file <- entry$files[[1]]
  if (is.null(file$path) || !all(columns %in% unlist(entry$columns))) return(NULL)
  date <- as.Date(substr(entry$prepared_at %||% "", 1, 10), optional = TRUE)
  if (is.na(date)) return(NULL)
  if (!is.null(current) && identical(attr(current, "source_sha256"), entry$sha256_source)) return("current")
  if (Sys.Date() - date > 7) return("stale")
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.FLoRA_fetch(paste0(base, "/", file$path), tmp))) return(NULL)
  if (!identical(unname(tools::md5sum(tmp)), file$md5)) return(NULL)
  df <- .FLoRA_read_csv(tmp, na = "")
  if (!nrow(df) || !all(columns %in% names(df))) return(NULL)
  .FLoRA_label(df, date, entry$version, entry$source, entry$sha256_source)
}

# FORRT's nightly flora.csv (output/flora.csv, with
# output/flora_release_manifest.json), summarised here
.FLoRA_from_forrt <- function(base, current, columns) {
  made <- .FLoRA_fetch_json(paste0(base, "/flora_release_manifest.json"))
  date <- as.Date(substr(made$generated_at %||% "", 1, 10), optional = TRUE)
  if (is.null(made$md5) || is.na(date)) return(NULL)
  if (!is.null(current) && identical(attr(current, "source_sha256"), made$sha256)) return("current")
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.FLoRA_fetch(paste0(base, "/flora.csv"), tmp))) return(NULL)
  if (!identical(unname(tools::md5sum(tmp)), made$md5)) return(NULL)
  df <- .FLoRA_summarise(.FLoRA_read_csv(tmp, na = c("", "NA")))
  if (!nrow(df) || !all(columns %in% names(df))) return(NULL)
  .FLoRA_label(df, date, format(date), paste0(base, "/flora.csv"), made$sha256)
}

# The latest FLoRA version on Zenodo (its record answers with the latest
# version's record), summarised here
.FLoRA_from_zenodo <- function(url, current, columns) {
  record <- .FLoRA_fetch_json(url)
  date <- as.Date(record$metadata$publication_date %||% "", optional = TRUE)
  if (is.na(date)) return(NULL)
  if (!is.null(current) && !isTRUE(date > attr(current, "date"))) return("current")
  csv <- Filter(\(f) identical(f$key, "flora.csv"), record$files)
  if (!length(csv)) return(NULL)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (is.null(.FLoRA_fetch(csv[[1]]$links$self, tmp))) return(NULL)
  if (!identical(unname(tools::md5sum(tmp)), sub("^md5:", "", csv[[1]]$checksum))) return(NULL)
  # every field is text (see the release's CODEBOOK.md)
  df <- .FLoRA_summarise(.FLoRA_read_csv(tmp, na = c("", "NA")))
  if (!nrow(df) || !all(columns %in% names(df))) return(NULL)
  df <- .FLoRA_label(df, date, record$metadata$version, paste0("https://doi.org/", record$doi), NA_character_)
  attr(df, "doi") <- record$doi
  df
}

.FLoRA_label <- function(df, date, version, source, sha256) {
  attr(df, "date") <- date
  attr(df, "version") <- version
  attr(df, "source") <- source
  attr(df, "source_sha256") <- sha256
  df
}

#' Summarise the FLoRA release's flora.csv
#'
#' Keeps rows with a DOI for the original study and a DOI or URL for the
#' replication, and the 10 columns metacheck uses. The Zenodo release leaves
#' `outcome` and `outcome_quote` empty for a reproduction, which has a
#' computational reproducibility and a robustness outcome instead; these are
#' combined into `outcome` ("computationally reproducible, robustness not
#' checked") and `outcome_quote`.
#'
#' @param raw the data frame read from flora.csv
#'
#' @returns a data frame
#' @keywords internal
.FLoRA_summarise <- function(raw) {
  has <- \(x) !is.na(x) & x != ""
  # paste the non-missing values of each row, or NA when there are none
  paste_rows <- function(..., sep) {
    m <- cbind(...)
    m[!has(m)] <- NA
    apply(m, 1, \(x) if (all(is.na(x))) NA_character_ else
      paste(x[!is.na(x)], collapse = sep))
  }

  repro <- raw$type %in% "reproduction" & !has(raw$outcome)
  if (any(repro)) {
    r <- raw[repro, ]
    comp <- ifelse(r$outcome_computation %in% "not checked",
                   "computation not checked", r$outcome_computation)
    rob <- ifelse(r$outcome_robustness %in% "not checked",
                  "robustness not checked", r$outcome_robustness)
    raw$outcome[repro] <- paste_rows(comp, rob, sep = ", ")
    comp_q <- ifelse(has(r$outcome_computational_quote),
                     paste0("Computational reproducibility: ", r$outcome_computational_quote), NA)
    rob_q <- ifelse(has(r$outcome_robustness_quote),
                    paste0("Robustness: ", r$outcome_robustness_quote), NA)
    raw$outcome_quote[repro] <- paste_rows(comp_q, rob_q, sep = "\n\n")
  }

  # Remove rows without doi for original study, and without doi or url for replication
  rows <- has(raw$doi_o) & (has(raw$doi_r) | has(raw$url_r))

  # Keep 10 columns
  cols <- c("doi_o", "apa_ref_o", "doi_r", "apa_ref_r", "url_r", "title_r",
            "alt_identifier_r", "outcome", "outcome_quote", "type")
  dplyr::distinct(raw[rows, cols])
}

#' The year of a date, or the first year in brackets of a reference
#'
#' Used by the module ref_replication to leave out a replication published
#' after the paper that cites its original (#716).
#'
#' @param x dates ("2022-01-06", "2015-05", "2005") or, with `in_brackets`,
#'   references in APA form ("Nauts, S., ... (2014). Forming ...")
#' @param in_brackets whether to take the first year written in brackets
#' @returns integer, NA where there is no year
#' @noRd
.ref_replication_year <- function(x, in_brackets = FALSE) {
  x <- as.character(x)
  pattern <- if (in_brackets) "[(]((1[5-9]|20)[0-9]{2})[a-z]?[,)]" else "^((1[5-9]|20)[0-9]{2})(-|$)"
  m <- regmatches(x, regexec(pattern, x))
  suppressWarnings(as.integer(vapply(m, \(v) if (length(v) > 1) v[[2]] else NA_character_, character(1))))
}
