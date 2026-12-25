# Retrieving the parts of an OSF project that are not files. A project is often
# used as a record as much as a store: the wiki holds the protocol or the
# reading of the results, and the activity log is the only account of when
# things changed. Downloading the files alone throws that away, so
# osf_file_download(metadata = TRUE) writes it alongside them.
#
# Formats follow what each thing actually is. Wikis are served as Markdown, so
# they are saved as .md and keep their headings. Logs are tabular, so they are
# a .csv that can be sorted and filtered. Everything structured is written as
# .json exactly as the API returned it, with a short README.md summarising it
# for a reader who just opens the folder.

#' Name of the folder metadata is written to inside a project's download folder
#' @keywords internal
.osf_meta_dir <- "_osf_metadata"

#' Retrieve one OSF API listing as a parsed table
#'
#' A thin wrapper so every metadata call reports a failure the same way, and so
#' one unavailable endpoint (a private wiki, say) never stops the rest.
#'
#' @param url the API URL
#'
#' @returns the parsed `data` element, or NULL when there is none or it could not
#'   be read; an empty `list()` with an `osf_error` attribute when the OSF
#'   blocked the request or it failed (see [osf_get_all_pages()])
#' @keywords internal
.osf_meta_get <- function(url) {
  out <- tryCatch(osf_get_all_pages(url), error = \(e) .osf_error_result("request_failed"))
  if (isTRUE(attr(out, "osf_error") %in% c("blocked", "request_failed"))) return(out)
  if (!is.null(attr(out, "osf_error")) || length(out) == 0) return(NULL)
  out
}

#' Download an OSF project's wikis
#'
#' Each wiki page is written as its own Markdown file, named after the page.
#' Only the current version is downloaded: the OSF keeps every revision, but
#' fetching them all is one request per revision and produces a directory of
#' near-identical files, which is rarely what an archive needs.
#'
#' @param osf_id the OSF node ID
#' @param meta_dir the folder to write into
#'
#' @returns a data frame of the wikis written, or NULL when the node has none; a
#'   data frame without rows when the OSF did not answer for the list of wikis
#' @keywords internal
.osf_download_wikis <- function(osf_id, meta_dir) {
  osf_api <- getOption("metacheck.osf.api")
  wikis <- .osf_meta_get(sprintf("%s/nodes/%s/wikis/", osf_api, osf_id))
  if (!is.null(attr(wikis, "osf_error"))) return(data.frame(file = character(0)))
  if (is.null(wikis) || !is.data.frame(wikis) || nrow(wikis) == 0) return(NULL)

  att <- wikis$attributes
  name <- att$name %||% rep(NA_character_, nrow(wikis))
  url <- wikis$links$download %||% rep(NA_character_, nrow(wikis))

  written <- character(nrow(wikis))
  for (i in seq_len(nrow(wikis))) {
    if (is.na(url[[i]]) || !nzchar(url[[i]])) next
    body <- tryCatch({
      # Wiki content is served as text/markdown, not as a JSON:API document.
      # .osf_headers() asks for application/vnd.api+json, which this endpoint
      # answers with HTTP 406, so the Accept header is overridden here while
      # the authorisation header it adds is kept.
      resp <- .mc_request(url[[i]]) |>
        .osf_headers() |>
        httr2::req_headers(Accept = "text/markdown, text/plain, */*") |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform()
      if (httr2::resp_status(resp) != 200) NULL else httr2::resp_body_string(resp)
    }, error = \(e) NULL)
    if (is.null(body)) next

    # The wiki page name becomes a file name, so it goes through the same
    # sanitising as any other OSF name.
    fname <- paste0("wiki_", path_sanitize(name[[i]] %||% paste0("page", i),
                                           keep_sep = FALSE), ".md")
    writeLines(body, file.path(meta_dir, fname), useBytes = TRUE)
    written[[i]] <- fname
  }

  data.frame(
    wiki_id = wikis$id %||% NA_character_,
    name = name,
    size = att$size %||% NA_integer_,
    date_modified = att$date_modified %||% NA_character_,
    file = written
  )
}

#' Download an OSF project's activity log
#'
#' Written as a CSV, because a log is tabular and is read by sorting and
#' filtering it. Each entry's `params` field is a nested structure with up to
#' 14 members; the ones that are simple values become columns, and the few that
#' are themselves nested (`contributors`, `urls`, `params_node`) are dropped,
#' because a CSV cell cannot hold them. Every entry's date and action are
#' always kept, so the record of what happened and when is complete.
#'
#' @param osf_id the OSF node ID
#' @param meta_dir the folder to write into
#'
#' @returns the log as a data frame, or NULL when it could not be read
#' @keywords internal
.osf_download_logs <- function(osf_id, meta_dir) {
  osf_api <- getOption("metacheck.osf.api")
  logs <- .osf_meta_get(sprintf("%s/nodes/%s/logs/", osf_api, osf_id))
  if (is.null(logs) || !is.data.frame(logs) || nrow(logs) == 0) return(NULL)

  att <- logs$attributes
  # %empty_or% (not %||%) because a column can come back as a length-zero
  # value rather than NULL, which would otherwise break this data.frame()
  # call with "arguments imply differing number of rows".
  out <- data.frame(
    date = att$date %empty_or% NA_character_,
    action = att$action %empty_or% NA_character_
  )

  # Flatten whichever params are simple vectors; anything nested (contributors,
  # urls, params_node) stays in the JSON rather than being mangled into a cell.
  params <- att$params
  if (is.data.frame(params)) {
    for (nm in names(params)) {
      v <- params[[nm]]
      if (is.atomic(v) && length(v) == nrow(out)) out[[nm]] <- v
    }
  }

  readr::write_csv(out, file.path(meta_dir, "logs.csv"))
  out
}

#' The licence number of an OSF record
#'
#' A project's, registration's or preprint's record names its licence by the
#' OSF's number for it (`relationships$license$data$id`), so the record
#' [osf_info()] asks for anyway holds it, at no extra request. (Asking for
#' the licence's name in that request does not work: through `/guids/`, the
#' OSF keeps only the last of two `embed=` parts, and the contributors would
#' be lost; checked 2026-12-15.) [.osf_license_name()] gives the name.
#'
#' @param data one record of an OSF API answer
#'
#' @returns the licence number, or NA when the record has none (no licence
#'   set, a file, a user)
#' @keywords internal
.osf_license_id <- function(data) {
  id <- tryCatch(data$relationships$license$data$id, error = \(e) NULL)
  id <- as.character(unlist(id))[1]
  if (is.na(id) || !nzchar(id)) NA_character_ else id
}

# The OSF's licences by number. The numbers do not change: the 19 licences
# of the OSF's list (/licenses/, 2015 and 2021) and two of 2018 that projects
# still carry but the list leaves out (CC-BY-SA 4.0 and CC-BY-NC-ND 4.0),
# read from the OSF on 2026-12-15. They cover every licence (13 kinds) of
# the 245 of 940 OSF repositories linked by preprints of the report sites
# that have one.
.osf_license_list <- c(
  `563c1cf88c5e4a3877f9e970` = "Academic Free License (AFL) 3.0",
  `563c1cf88c5e4a3877f9e96d` = "Apache License 2.0",
  `563c1cf88c5e4a3877f9e96b` = "Artistic License 2.0",
  `563c1cf88c5e4a3877f9e968` = "BSD 2-Clause \"Simplified\" License",
  `563c1cf88c5e4a3877f9e967` = "BSD 3-Clause \"New\"/\"Revised\" License",
  `563c1cf88c5e4a3877f9e96a` = "CC-By Attribution 4.0 International",
  `60bf983b58510b0009a5a9a4` = "CC-BY Attribution-No Derivatives 4.0 International",
  `60bf992258510b0009a5a9a6` = "CC-BY Attribution-NonCommercial 4.0 International",
  `5ad7979bc69830002d8190e3` = "CC-By Attribution-NonCommercial-NoDerivatives 4.0 International",
  `60bf99e058510b0009a5a9a9` = "CC-BY Attribution-NonCommercial-ShareAlike 4.0 International",
  `5ad7979bc69830002d8190e2` = "CC-By Attribution-ShareAlike 4.0 International",
  `563c1cf88c5e4a3877f9e96c` = "CC0 1.0 Universal",
  `563c1cf88c5e4a3877f9e971` = "Eclipse Public License 1.0",
  `563c1cf88c5e4a3877f9e974` = "GNU General Public License (GPL) 2.0",
  `563c1cf88c5e4a3877f9e973` = "GNU General Public License (GPL) 3.0",
  `563c1cf88c5e4a3877f9e969` = "GNU Lesser General Public License (LGPL) 2.1",
  `563c1cf88c5e4a3877f9e966` = "GNU Lesser General Public License (LGPL) 3.0",
  `563c1cf88c5e4a3877f9e972` = "MIT License",
  `563c1cf88c5e4a3877f9e96f` = "Mozilla Public License 2.0",
  `563c1cf88c5e4a3877f9e965` = "No license",
  `563c1cf88c5e4a3877f9e96e` = "Other"
)

# Session cache of the names of licences not in .osf_license_list
# (.osf_license_name()). Cleared by osf_cache_clear().
.osf_license_names <- new.env(parent = emptyenv())

#' The names of OSF licences, from their numbers
#'
#' The OSF names a licence by a number that does not change, so the names of
#' the OSF's licences are kept in `.osf_license_list` and cost no request.
#' Only a number not in that list (a licence the OSF added later) is asked
#' for (`/licenses/<id>/`), once a session; a name the OSF did not give is
#' not kept, so it is asked again.
#'
#' @param ids licence numbers, as [.osf_license_id()] gives them
#'
#' @returns the licence names, NA for a number that is NA or could not be read
#' @keywords internal
.osf_license_name <- function(ids) {
  ids <- as.character(ids)
  osf_api <- getOption("metacheck.osf.api")
  unknown <- setdiff(unique(ids[!is.na(ids) & nzchar(ids)]),
                     c(names(.osf_license_list), ls(.osf_license_names)))
  for (id in unknown) {
    resp <- tryCatch(
      .mc_request(sprintf("%s/licenses/%s/", osf_api, id)) |>
        .osf_headers() |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform(),
      error = \(e) NULL)
    if (is.null(resp) || httr2::resp_status(resp) != 200) next
    nm <- tryCatch(httr2::resp_body_json(resp)$data$attributes$name, error = \(e) NULL)
    if (is.character(nm) && length(nm) == 1 && nzchar(nm)) assign(id, nm, envir = .osf_license_names)
  }
  vapply(ids, \(id) {
    if (is.na(id)) return(NA_character_)
    if (id %in% names(.osf_license_list)) return(.osf_license_list[[id]])
    if (exists(id, envir = .osf_license_names, inherits = FALSE)) return(get(id, envir = .osf_license_names))
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

#' Get an OSF project's or registration's own record
#'
#' A registration is not a node to the OSF API: `/nodes/<id>/` answers 404
#' for it, and its record (licence included) is at `/registrations/<id>/`
#' (#486, reported 2026-10-15 for registration tp78a). So `/nodes/` is asked
#' first, which costs nothing extra for a project, and `/registrations/` only
#' after a 404.
#'
#' @param osf_id the OSF node or registration ID
#' @param query the query string, e.g. `"?embed=license"`
#'
#' @returns the parsed `data` element, or NULL when it could not be read
#' @keywords internal
.osf_node_record <- function(osf_id, query = "") {
  osf_api <- getOption("metacheck.osf.api")
  for (kind in c("nodes", "registrations")) {
    resp <- tryCatch(
      .mc_request(sprintf("%s/%s/%s/%s", osf_api, kind, osf_id, query)) |>
        .osf_headers() |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform(),
      error = \(e) NULL)
    if (is.null(resp)) return(NULL)
    status <- httr2::resp_status(resp)
    if (status == 200)
      return(tryCatch(httr2::resp_body_json(resp, simplifyVector = TRUE)$data,
                      error = \(e) NULL))
    if (status != 404) return(NULL)
  }
  NULL
}

#' Collect an OSF project's structured metadata
#'
#' Everything that is a record rather than a file: the node's own attributes,
#' its contributors, licence, citation, tags, and any registrations or forks of
#' it. Returned as a list so it can be written verbatim as JSON.
#'
#' @param osf_id the OSF node ID
#'
#' @returns a named list of metadata
#' @keywords internal
.osf_node_metadata <- function(osf_id) {
  osf_api <- getOption("metacheck.osf.api")

  node <- .osf_node_record(osf_id, "?embed=license&embed=bibliographic_contributors")

  att <- node$attributes
  users <- node$embeds$bibliographic_contributors$data$embeds$users$data

  contributors <- list()
  if (!is.null(users) && length(users$attributes$full_name) > 0) {
    ua <- users$attributes
    contributors <- lapply(seq_along(ua$full_name), \(j) {
      list(name = ua$full_name[[j]],
           given_name = ua$given_name[[j]] %||% NA_character_,
           family_name = ua$family_name[[j]] %||% NA_character_,
           orcid = ua$social$orcid[[j]] %||% NA_character_)
    })
  }

  citation <- .osf_meta_get(sprintf("%s/nodes/%s/citation/", osf_api, osf_id))
  regs <- .osf_meta_get(sprintf("%s/nodes/%s/registrations/", osf_api, osf_id))
  forks <- .osf_meta_get(sprintf("%s/nodes/%s/forks/", osf_api, osf_id))

  list(
    osf_id = osf_id,
    osf_url = paste0("https://osf.io/", osf_id),
    title = att$title %||% NA_character_,
    description = att$description %||% NA_character_,
    category = att$category %||% NA_character_,
    public = att$public %||% NA,
    date_created = att$date_created %||% NA_character_,
    date_modified = att$date_modified %||% NA_character_,
    tags = att$tags %||% character(0),
    license = node$embeds$license$data$attributes$name %||% NA_character_,
    node_license = att$node_license %||% NULL,
    contributors = contributors,
    citation = if (is.null(citation)) NULL else citation$attributes,
    registrations = if (is.data.frame(regs)) regs$id else NULL,
    forks = if (is.data.frame(forks)) forks$id else NULL,
    retrieved = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  )
}

#' Write a readable summary of what was archived
#'
#' `metadata.json` holds everything exactly, but nothing about it is readable
#' by opening the folder. This is the file a person finds first.
#'
#' @param meta the list from [.osf_node_metadata()]
#' @param wikis the table from [.osf_download_wikis()], or NULL
#' @param logs the table from [.osf_download_logs()], or NULL
#' @param meta_dir the folder to write into
#'
#' @returns the path written, invisibly
#' @keywords internal
.osf_write_readme <- function(meta, wikis, logs, meta_dir) {
  # `%||%` only catches NULL; the API returns NA for a field it has no value
  # for, which would otherwise print as the literal "NA".
  said <- function(x, fallback) {
    if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
      fallback
    } else {
      as.character(x[[1]])
    }
  }

  ln <- c(
    paste("#", said(meta$title, meta$osf_id)),
    "",
    paste0("Archived from <", meta$osf_url, "> on ", meta$retrieved, "."),
    ""
  )

  desc <- said(meta$description, "")
  if (nzchar(desc)) {
    ln <- c(ln, "## Description", "", desc, "")
  }

  # A record the OSF did not show has no `public`; that is not a private
  # project, nor one without a licence.
  unread <- is.na(meta$public)
  details <- c(
    sprintf("- OSF ID: %s", meta$osf_id),
    sprintf("- Category: %s", said(meta$category, "unknown")),
    sprintf("- Visibility: %s", if (unread) "unknown" else if (meta$public) "public" else "private"),
    sprintf("- Created: %s", said(meta$date_created, "unknown")),
    sprintf("- Last modified: %s", said(meta$date_modified, "unknown")),
    sprintf("- License: %s", said(meta$license, if (unread) "could not be read" else "none recorded on the OSF"))
  )
  if (length(meta$tags) > 0) {
    details <- c(details, sprintf("- Tags: %s", paste(meta$tags, collapse = ", ")))
  }
  ln <- c(ln, "## Project", "", details, "")

  if (length(meta$contributors) > 0) {
    who <- vapply(meta$contributors, \(c) {
      if (!is.na(c$orcid) && nzchar(c$orcid)) {
        sprintf("- %s (ORCID %s)", c$name, c$orcid)
      } else sprintf("- %s", c$name)
    }, character(1))
    ln <- c(ln, "## Contributors", "", who, "")
  }

  # Every item is described either way, so "no wiki" is stated rather than left
  # to be inferred from a missing line -- the reader can always tell the
  # difference between "this project had none" and "this was never retrieved".
  got_wikis <- !is.null(wikis) && nrow(wikis) > 0 && any(nzchar(wikis$file))
  contents <- if (got_wikis) {
    sprintf("- %d wiki page%s: %s", sum(nzchar(wikis$file)),
            plural(sum(nzchar(wikis$file))),
            paste(wikis$file[nzchar(wikis$file)], collapse = ", "))
  } else if (is.null(wikis)) {
    "- Wiki pages: none (this project has no wiki)"
  } else {
    "- Wiki pages: could not be read"
  }

  contents <- c(contents, if (!is.null(logs) && nrow(logs) > 0) {
    sprintf("- logs.csv: %d activity log entr%s, %s to %s",
            nrow(logs), if (nrow(logs) == 1) "y" else "ies",
            substr(min(logs$date, na.rm = TRUE), 1, 10),
            substr(max(logs$date, na.rm = TRUE), 1, 10))
  } else {
    "- logs.csv: empty (no activity log could be retrieved)"
  })

  # Say what is actually in the file. It holds the project's own record --
  # title, description, tags, licence, contributors, dates, citation -- and a
  # list of the wiki pages, but not their text (that is in the .md files) and
  # not the activity log (that is logs.csv). Claiming "everything above" was
  # wrong, and wrong in the direction that matters: someone reading only the
  # JSON would think they had the log.
  contents <- c(contents, paste(
    "- metadata.json: the project's title, description, tags, licence,",
    "contributors, dates and citation, as the OSF API returned them"))
  ln <- c(ln, "## This folder", "", contents, "")

  path <- file.path(meta_dir, "README.md")
  writeLines(ln, path, useBytes = TRUE)
  invisible(path)
}

#' Download an OSF Project's Metadata
#'
#' Retrieves the parts of an OSF project that are not files -- its wiki pages,
#' its activity log, and its descriptive metadata -- and writes them into an
#' `_osf_metadata` folder inside `download_to`. Called by [osf_file_download()]
#' when `metadata = TRUE`, and usable on its own.
#'
#' A project is often a record as much as a store: the wiki may hold the
#' protocol or the interpretation of the results, and the activity log is the
#' only account of when things changed. An archive of the files alone loses
#' that.
#'
#' Each thing is written in the form it actually takes:
#'
#' * `wiki_<name>.md` -- one file per wiki page. The OSF serves wikis as
#'   Markdown, so headings and lists survive. Only the current version is
#'   downloaded.
#' * `logs.csv` -- the activity log, one row per entry. Nested fields are left
#'   to `metadata.json`.
#' * `metadata.json` -- title, description, tags, licence, contributors with
#'   ORCIDs, dates, citation, registrations and forks, as the API returned them.
#' * `README.md` -- a readable summary of all of the above.
#'
#' Every project gets the same four kinds of file, whether or not it has
#' anything to put in them, so a folder's structure never depends on what the
#' project happened to contain.
#'
#' @param osf_id an OSF node ID
#' @param download_to the project's download folder; the metadata folder is
#'   created inside it
#' @param pb a progress bar passed from another function
#'
#' @returns the path to the metadata folder, invisibly
#' @keywords internal
.osf_metadata_download <- function(osf_id, download_to, pb = NULL) {
  osf_id <- osf_check_id(osf_id)[[1]]
  if (is.na(osf_id)) return(invisible(NULL))

  meta_dir <- file.path(download_to, .osf_meta_dir)
  dir.create(meta_dir, showWarnings = FALSE, recursive = TRUE)

  if (!is.null(pb)) {
    sprintf("Retrieving metadata for %s", osf_id) |>
      list(what = _) |>
      pb$tick(0, tokens = _)
  }

  wikis <- .osf_download_wikis(osf_id, meta_dir)
  logs <- .osf_download_logs(osf_id, meta_dir)
  meta <- .osf_node_metadata(osf_id)

  # An index of what else was written, so the JSON says where the parts it does
  # not contain have gone: wiki TEXT is in the .md files, the activity log is
  # in logs.csv. Without this a reader of the JSON alone has no way to know a
  # log was retrieved at all.
  meta$wikis <- if (is.null(wikis)) list() else wikis
  meta$files_written <- list(
    wiki_pages = if (is.null(wikis)) character(0) else
      wikis$file[nzchar(wikis$file)],
    logs = if (is.null(logs)) NULL else
      list(file = "logs.csv", entries = nrow(logs),
           first = min(logs$date, na.rm = TRUE),
           last = max(logs$date, na.rm = TRUE))
  )
  jsonlite::write_json(meta, file.path(meta_dir, "metadata.json"),
                       auto_unbox = TRUE, pretty = TRUE, null = "null")

  # Written even when the project has no log, so every archived project has the
  # same files and a missing one always means something went wrong rather than
  # "this project had none".
  if (is.null(logs)) {
    readr::write_csv(data.frame(date = character(0), action = character(0)),
                     file.path(meta_dir, "logs.csv"))
  }

  .osf_write_readme(meta, wikis, logs, meta_dir)

  invisible(meta_dir)
}
