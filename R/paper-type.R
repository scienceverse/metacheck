# bibr paper-type and metadata-statement helpers (D84, D85).
#
# bibr classifies each paper into info$paper_type (empirical, review,
# meta_analysis, case_study, commentary, corrigendum, erratum, retraction,
# unknown) with optional info$paper_type_confidence. Modules that only apply
# to papers collecting data (ethics_check) or reporting original research
# (open_practices) skip papers bibr confidently classifies as another type.

.PAPER_TYPE_MIN_CONFIDENCE <- 0.7
.PAPER_NO_LIVE_DATA <- c("review", "meta_analysis", "commentary",
                         "corrigendum", "erratum", "retraction")
.PAPER_NO_RESEARCH <- c("commentary", "corrigendum", "erratum", "retraction")
.PAPER_NOTICE_TYPES <- c("corrigendum", "erratum", "retraction")

.paper_type_name <- function(kind) {
  if (identical(kind, "meta_analysis")) return("a meta-analysis")
  if (identical(kind, "erratum")) return("an erratum")
  paste0("a ", gsub("_", " ", as.character(kind)))
}

# Fill NA entries in a `.paper_notice()` vector from confident bibr
# `info$paper_type` classifications (used when `use_bibr = TRUE`, D85).
.paper_notice_with_bibr <- function(paper, notice, types) {
  skipped <- .paper_skipped_types(paper, types)
  if (!length(skipped)) return(notice)
  pids <- names(notice)
  if (is.null(pids)) return(notice)
  fill <- is.na(notice) & pids %in% names(skipped)
  if (any(fill)) {
    notice[fill] <- vapply(
      skipped[pids[fill]], .paper_type_name, character(1),
      USE.NAMES = FALSE
    )
  }
  notice
}

.paper_skipped_types <- function(paper, types, min_conf = .PAPER_TYPE_MIN_CONFIDENCE) {
  info <- tryCatch(paper_table(paper, "info"), error = \(e) NULL)
  if (!is.data.frame(info) || !nrow(info) ||
      !all(c("paper_id", "paper_type") %in% names(info))) {
    return(stats::setNames(character(0), character(0)))
  }
  kind <- as.character(info$paper_type)
  conf <- if ("paper_type_confidence" %in% names(info)) {
    suppressWarnings(as.numeric(info$paper_type_confidence))
  } else {
    rep(NA_real_, nrow(info))
  }
  ok <- !is.na(kind) & nzchar(kind) & (kind %in% types) &
    (is.na(conf) | conf >= min_conf)
  if (!any(ok)) return(stats::setNames(character(0), character(0)))
  pids <- as.character(info$paper_id[ok])
  kinds <- kind[ok]
  keep <- !duplicated(pids)
  stats::setNames(kinds[keep], pids[keep])
}

# Read bibr's info$funding_statement fallback for papers not matched by text
# regexes and not declaring structured funders (D84).
.funding_bibr_statements <- function(paper, skip_ids = character(0)) {
  empty <- data.frame(paper_id = character(0), text = character(0), stringsAsFactors = FALSE)
  info <- tryCatch(paper_table(paper, "info"), error = \(e) NULL)
  if (!is.data.frame(info) || !nrow(info) ||
      !all(c("paper_id", "funding_statement") %in% names(info))) {
    return(empty)
  }
  pids <- as.character(info$paper_id)
  raw <- as.character(info$funding_statement)
  clean <- trimws(gsub("[[:space:]]+", " ", ifelse(is.na(raw), "", raw)))
  keep <- nzchar(clean) & !(pids %in% as.character(skip_ids)) & !duplicated(pids)
  if (!any(keep)) return(empty)
  data.frame(paper_id = pids[keep], text = clean[keep], stringsAsFactors = FALSE)
}
