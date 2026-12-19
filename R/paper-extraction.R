#' Summarise bibr extraction quality diagnostics
#'
#' Reads the \code{extraction} metadata block of one or more paper objects
#' (populated by bibr schema 12.x / 13.x exports) and reports whether extraction
#' recorded abstentions, incomplete-extraction signals, or warnings.
#'
#' @param paper a \code{scivrs_paper} or \code{scivrs_paperlist} object
#'
#' @returns a data frame with one row per paper and columns \code{paper_id},
#'   \code{producer}, \code{schema_version}, \code{abstained},
#'   \code{incomplete}, \code{n_warnings}, and \code{warnings}
#' @export
#'
#' @examples
#' paper <- demopaper()
#' extraction_quality(paper)
extraction_quality <- function(paper) {
  papers <- if (.is_paper_list(paper)) unclass(paper) else list(paper)
  if (!length(papers)) {
    return(data.frame(
      paper_id = character(0),
      producer = character(0),
      schema_version = character(0),
      abstained = logical(0),
      incomplete = logical(0),
      n_warnings = integer(0),
      warnings = character(0),
      stringsAsFactors = FALSE
    ))
  }

  rows <- lapply(papers, .extraction_quality_one)
  do.call(rbind, rows)
}

.extraction_quality_one <- function(p) {
  pid <- as.character(.field(p, "paper_id", NA_character_))[[1L]]
  info <- .field(p, "info")
  sv <- if (is.data.frame(info) && nrow(info) && "schema_version" %in% names(info)) {
    as.character(info$schema_version[[1L]])
  } else {
    NA_character_
  }

  ext <- .field(p, "extraction")
  if (!is.list(ext)) ext <- list()

  prod_obj <- .field(ext, "producer")
  producer <- if (is.list(prod_obj)) {
    as.character(.field(prod_obj, "name", NA_character_))[[1L]]
  } else {
    NA_character_
  }

  # Collect warning codes/messages
  raw_warns <- .field(ext, "warnings")
  warn_strs <- character(0)
  if (is.list(raw_warns) && length(raw_warns)) {
    warn_strs <- vapply(raw_warns, function(w) {
      if (is.list(w)) {
        code <- as.character(.field(w, "code", ""))[[1L]]
        msg <- as.character(.field(w, "message", ""))[[1L]]
        if (nzchar(code) && nzchar(msg)) paste0(code, ": ", msg)
        else if (nzchar(code)) code
        else msg
      } else {
        as.character(w)[[1L]]
      }
    }, character(1))
    warn_strs <- warn_strs[!is.na(warn_strs) & nzchar(trimws(warn_strs))]
  }

  # Abstention signals (extraction$qualification, extraction$diagnostics, warnings)
  abstained <- FALSE
  incomplete <- FALSE

  qual <- .field(ext, "qualification")
  if (is.list(qual)) {
    q_status <- tolower(as.character(.field(qual, "status", ""))[[1L]])
    if (q_status %in% c("abstain", "abstained", "rejected", "failed")) {
      abstained <- TRUE
    } else if (q_status %in% c("partial", "incomplete", "degraded")) {
      incomplete <- TRUE
    }
    if (isTRUE(.field(qual, "abstained", FALSE))) abstained <- TRUE
  }

  diag <- .field(ext, "diagnostics")
  if (is.list(diag)) {
    if (isTRUE(.field(diag, "abstained", FALSE)) ||
        isTRUE(.field(diag, "front_matter_abstained", FALSE))) {
      abstained <- TRUE
    }
    if (isTRUE(.field(diag, "incomplete", FALSE)) ||
        isTRUE(.field(diag, "truncated", FALSE))) {
      incomplete <- TRUE
    }
  }

  val <- .field(ext, "validation")
  if (is.list(val) && identical(.field(val, "valid"), FALSE)) {
    incomplete <- TRUE
  }

  if (length(warn_strs)) {
    low <- tolower(warn_strs)
    if (any(grepl("abstain", low, fixed = TRUE))) abstained <- TRUE
    if (any(grepl("incomplete|truncat|partial_extraction|missing_pages", low, perl = TRUE))) {
      incomplete <- TRUE
    }
  }

  data.frame(
    paper_id = pid,
    producer = producer,
    schema_version = sv,
    abstained = abstained,
    incomplete = incomplete,
    n_warnings = length(warn_strs),
    warnings = paste(warn_strs, collapse = "; "),
    stringsAsFactors = FALSE
  )
}
