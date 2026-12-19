# The files of a platform's records in one form.
#
# Every platform lists the files of a record in its own way: Zenodo gives
# `key`, `size` and `links$self`, Figshare `name`, `size` and `download_url`,
# Dryad `path` and a link to follow, and so on. repo_check, and the checks
# that read its file table, need one form: the record's link, the file's
# name, its path within the record, its address and its size. The functions
# here make that form from the tables the *_info() functions return, which
# keep each platform's own columns. repo_check had a block of its own for
# each platform.

# A file's type from its extension (`file_types`); NA without a known one
# and for a name without an extension.
.repo_file_type <- function(file_name) {
  base <- basename(file_name)
  ext <- tolower(sub("^.*\\.", "", base))
  ext[!is.na(file_name) & !grepl("\\.", base)] <- NA_character_
  metacheck::file_types$type[match(ext, metacheck::file_types$ext)]
}

# For one platform (`service`), the function that reads one file of a
# record's listing: `entry(f, i)` gives file `f` of record `i` of `info` as a
# list with file_name, file_url and file_size, file_path when it differs from
# the name, and any further column. When a record's files are a data frame
# (LDbase, CKAN), `f` is the data frame.
.repo_file_entry <- function(service, info) {
  # a field of a listing as one text or number; NA when it is missing or empty
  na_chr <- function(v) as.character(v %empty_or% NA_character_)
  na_num <- function(v) as.numeric(v %empty_or% NA_real_)
  figshare <- function(f, i) list(
    file_name = na_chr(f$name),
    # the file's folder within the record, where the listing gives one
    file_path = as.character(f$path %empty_or% f$name %empty_or% NA_character_),
    file_url = na_chr(f$download_url), file_size = na_num(f$size))
  dataone_hosts <- if (service == "dataone") .dataone_hosts()
  switch(
    service,
    zenodo = function(f, i) list(
      file_name = na_chr(f$key),
      file_url = if (!is.null(f$links) && length(f$links$self) > 0) as.character(f$links$self) else NA_character_,
      file_size = na_num(f$size)),
    dataverse = function(f, i) {
      # name, size and URL; a file Dataverse converted on upload (a .tab
      # made from a .sav) as it was uploaded (#582)
      fe <- .dataverse_file_entry(f, info$dataverse_host[[i]])
      # file_path holds the file's folder within the dataset (A2-4)
      list(file_name = fe$name, file_path = fe$path, file_url = fe$url,
           file_size = fe$size, file_restricted = isTRUE(f$restricted))
    },
    figshare = figshare,
    # 4TU.ResearchData runs the Figshare program
    researchdata4tu = figshare,
    dryad = function(f, i) {
      # Each file's own `_links.stash:download.href` is a relative path under
      # datadryad.org, as the API gives it
      dl_href <- f$`_links`$`stash:download`$href %empty_or% NA_character_
      list(file_name = na_chr(f$path),
           file_url = if (!is.na(dl_href)) paste0("https://datadryad.org", dl_href) else NA_character_,
           file_size = na_num(f$size),
           # the size Dryad reports for the whole dataset, on each of its files
           repo_size = as.numeric((info$storage_size %||% rep(NA_real_, nrow(info)))[[i]]))
    },
    reshare = function(f, i) list(
      file_name = na_chr(f$filename),
      file_url = sub("^http://", "https://", f$uri %empty_or% NA_character_),
      file_size = na_num(f$filesize)),
    mendeley = function(f, i) {
      cd <- f$content_details %||% list()
      list(file_name = na_chr(f$filename), file_url = na_chr(cd$download_url), file_size = na_num(cd$size))
    },
    dataone = function(f, i) {
      host <- info$dataone_host[[i]]
      api_base <- NULL
      for (h in dataone_hosts) if (identical(h$host, host)) api_base <- h$api_base
      list(file_name = na_chr(f$key),
           file_url = if (!is.null(api_base) && length(f$pid) > 0 && !is.na(f$pid))
             paste0("https://", host, api_base, "object/", utils::URLencode(f$pid, reserved = TRUE))
           else NA_character_,
           file_size = na_num(f$size))
    },
    ldbase = function(d, i) list(
      file_name = d$file_name, file_path = d$file_path, file_url = d$file_url, file_size = NA_real_),
    ckan = function(d, i) list(
      file_name = d$file_name, file_path = d$file_path, file_url = d$file_url, file_size = d$file_size),
    stop("no file listing is known for the platform '", service, "'")
  )
}

# The files of the records in a platform's *_info() table (`info`, its links
# in the column `url_col`) as rows of repo_check's file table: repo_url,
# file_name, file_path, file_url, file_location (NA: not downloaded),
# file_size, any column of the platform's own, and file_type. `service`
# names the platform (see .repo_file_entry()). A table without rows or
# without the column `files` gives a table without rows. One data frame is
# made per record, not per file (5000 files: 3.4 s before, 0.06 s).
.repo_standard_files <- function(info, url_col, service) {
  if (!nrow(info) || !"files" %in% names(info)) return(data.frame(repo_name = character(0)))
  # A table in which no record was read gives the table without rows that it
  # gave when unread records had no column `files`, so that repo_check's
  # empty tables keep the order of their columns. The unread records of
  # Zenodo, LDbase and CKAN had the column already, and their empty table is
  # made below, as before.
  got_files <- c("dataverse", "figshare", "researchdata4tu", "dryad", "reshare", "mendeley", "dataone")
  if (service %in% got_files && "error" %in% names(info) && !anyNA(info$error) &&
      all(vapply(info$files, \(f) is.null(f) || NROW(f) == 0, NA))) {
    return(data.frame(repo_name = character(0)))
  }
  entry <- .repo_file_entry(service, info)
  rows <- lapply(seq_len(nrow(info)), function(i) {
    files_i <- info$files[[i]]
    if (is.null(files_i) || NROW(files_i) == 0) return(NULL)
    e <- if (is.data.frame(files_i)) entry(files_i, i) else {
      per <- lapply(files_i, entry, i = i)
      nm <- names(per[[1]])
      lapply(stats::setNames(nm, nm), \(k) unlist(lapply(per, `[[`, k)))
    }
    more <- e[setdiff(names(e), c("file_name", "file_path", "file_url", "file_size"))]
    out <- data.frame(
      repo_url = as.character(info[[url_col]][[i]]),
      file_name = as.character(e$file_name),
      file_path = as.character(e$file_path %||% e$file_name),
      file_url = e$file_url,
      file_location = NA_character_,
      file_size = e$file_size
    )
    if (length(more)) cbind(out, as.data.frame(more)) else out
  })
  out <- dplyr::bind_rows(rows)
  out$file_type <- if (nrow(out) > 0) .repo_file_type(out$file_name) else character(0)
  # A restricted Dataverse file is listed but served only on request, so
  # download_repo_files() does not ask for it. The column exists only when a
  # file needs it.
  if ("file_restricted" %in% names(out) && !any(out$file_restricted)) out$file_restricted <- NULL
  out
}
