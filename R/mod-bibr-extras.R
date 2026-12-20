# Compiled helpers for the three bibr-backed modules ported from pytacheck:
# - author_check (ORCID ISO 7064 check digit, affiliations, ROR, CRediT)
# - license_check (SPDX/URL/statement/text cascade)
# - figure_table_refs (xref + body-text mention cascade for figures & tables)

# ---- author_check helpers ---------------------------------------------------

.author_orcid_valid <- function(orcid) {
  if (is.na(orcid) || !nzchar(as.character(orcid))) return(NA)
  m <- regexec("([0-9]{4})-?([0-9]{4})-?([0-9]{4})-?([0-9]{3}[0-9Xx])",
               as.character(orcid), perl = TRUE)
  hit <- regmatches(as.character(orcid), m)[[1L]]
  if (length(hit) < 5L) return(FALSE)
  digits <- toupper(paste0(hit[2:5], collapse = ""))
  chars <- strsplit(digits, "", fixed = TRUE)[[1L]]
  total <- 0L
  for (i in seq_len(15L)) {
    total <- (total + as.integer(chars[[i]])) * 2L
  }
  check <- (12L - (total %% 11L)) %% 11L
  expected <- if (check == 10L) "X" else as.character(check)
  identical(chars[[16L]], expected)
}

.author_is_missing <- function(v) {
  if (is.null(v) || length(v) == 0L) return(TRUE)
  if (is.list(v)) return(FALSE)
  all(is.na(v) | !nzchar(as.character(v)))
}

.author_paper_rows <- function(p) {
  empty <- data.frame(
    author_id = integer(0), name = character(0), person = logical(0),
    orcid = character(0), orcid_valid = logical(0), corresponding = logical(0),
    email = character(0), affiliations = integer(0), ror_matched = integer(0),
    credit_roles = integer(0), stringsAsFactors = FALSE
  )
  authors <- .field(p, "author")
  if (!is.data.frame(authors) || !nrow(authors)) return(empty)

  affs <- .field(p, "affiliation")
  matches <- .field(p, "affiliation_match")
  matched_ids <- character(0)
  if (is.data.frame(matches) && nrow(matches) && "affiliation_id" %in% names(matches)) {
    if ("service" %in% names(matches)) {
      matches <- matches[as.character(matches$service) %in% "ror", , drop = FALSE]
    }
    matched_ids <- unique(as.character(matches$affiliation_id))
  }
  # bibr 12.6 also carries direct ROR identifiers on the affiliation table itself
  if (is.data.frame(affs) && nrow(affs) &&
      all(c("affiliation_id", "ror") %in% names(affs))) {
    has_ror <- !is.na(affs$ror) & nzchar(trimws(as.character(affs$ror)))
    if (any(has_ror)) {
      matched_ids <- unique(c(matched_ids, as.character(affs$affiliation_id[has_ror])))
    }
  }

  of_author <- list()
  if (is.data.frame(affs) && nrow(affs) &&
      all(c("affiliation_id", "author_ids") %in% names(affs))) {
    for (i in seq_len(nrow(affs))) {
      aid <- as.character(affs$affiliation_id[[i]])
      ids_i <- affs$author_ids[[i]]
      if (is.list(ids_i)) ids_i <- unlist(ids_i, use.names = FALSE)
      ids_i <- as.character(ids_i)
      ids_i <- ids_i[!is.na(ids_i) & nzchar(ids_i)]
      for (a in ids_i) {
        of_author[[a]] <- c(of_author[[a]], aid)
      }
    }
  }
  linked <- length(of_author) > 0L || !(is.data.frame(affs) && nrow(affs) > 0L)

  n <- nrow(authors)
  get_col <- function(col) if (col %in% names(authors)) authors[[col]] else rep(NA, n)
  col_aid <- get_col("author_id")
  col_lit <- get_col("literal")
  col_giv <- get_col("given")
  col_fam <- get_col("family")
  col_orc <- get_col("orcid")
  col_cor <- get_col("corresponding")
  col_eml <- get_col("email")
  col_crd <- if ("credit_roles" %in% names(authors)) authors[["credit_roles"]] else vector("list", n)

  out_aid <- suppressWarnings(as.integer(col_aid))
  out_name <- character(n)
  out_person <- logical(n)
  out_orcid <- rep(NA_character_, n)
  out_oval <- rep(NA, n)
  out_corr <- logical(n)
  out_email <- rep(NA_character_, n)
  out_aff <- rep(NA_integer_, n)
  out_ror <- rep(NA_integer_, n)
  out_cred <- integer(n)

  for (i in seq_len(n)) {
    lit <- col_lit[[i]]
    is_person <- .author_is_missing(lit)
    out_person[[i]] <- is_person
    if (!is_person) {
      out_name[[i]] <- as.character(lit)
    } else {
      parts <- c(
        if (!.author_is_missing(col_giv[[i]])) as.character(col_giv[[i]]),
        if (!.author_is_missing(col_fam[[i]])) as.character(col_fam[[i]])
      )
      out_name[[i]] <- if (length(parts)) paste(parts, collapse = " ") else paste("author", col_aid[[i]])
    }

    orc <- col_orc[[i]]
    if (!.author_is_missing(orc)) {
      out_orcid[[i]] <- as.character(orc)
      out_oval[[i]] <- .author_orcid_valid(out_orcid[[i]])
    }
    out_corr[[i]] <- isTRUE(as.logical(col_cor[[i]]))
    if (!.author_is_missing(col_eml[[i]])) {
      out_email[[i]] <- as.character(col_eml[[i]])
    }

    if (linked) {
      a_key <- as.character(col_aid[[i]])
      aids <- if (!is.na(a_key) && !is.null(of_author[[a_key]])) of_author[[a_key]] else character(0)
      out_aff[[i]] <- length(aids)
      out_ror[[i]] <- sum(aids %in% matched_ids)
    }
    cr <- col_crd[[i]]
    out_cred[[i]] <- if (is.list(cr)) length(unlist(cr, use.names = FALSE))
                     else if (is.character(cr)) sum(!is.na(cr) & nzchar(cr))
                     else 0L
  }

  data.frame(
    author_id = out_aid, name = out_name, person = out_person,
    orcid = out_orcid, orcid_valid = out_oval, corresponding = out_corr,
    email = out_email, affiliations = out_aff, ror_matched = out_ror,
    credit_roles = out_cred, stringsAsFactors = FALSE
  )
}

.author_problems <- function(tbl) {
  out <- character(0)
  n <- nrow(tbl)
  if (!n) return(out)
  people <- ifelse(is.na(tbl$person), TRUE, tbl$person)
  no_orcid <- tbl$name[people & is.na(tbl$orcid)]
  bad <- tbl$name[tbl$orcid_valid %in% FALSE]
  no_aff <- tbl$name[tbl$affiliations %in% 0L]
  if (length(bad)) {
    out <- c(out, sprintf("The ORCID of %s has an invalid check digit.", paste(bad, collapse = ", ")))
  }
  if (length(no_orcid)) {
    out <- c(out, sprintf("%d of %d authors have no ORCID: %s.",
                          length(no_orcid), sum(people), paste(no_orcid, collapse = ", ")))
  }
  if (length(no_aff)) {
    out <- c(out, sprintf("%d of %d authors have no affiliation: %s.",
                          length(no_aff), n, paste(no_aff, collapse = ", ")))
  }
  if (!any(tbl$corresponding %in% TRUE)) {
    out <- c(out, "No corresponding author is marked.")
  }
  out
}

.author_check_run <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  papers <- if (.is_paper_list(paper)) unclass(paper) else list(paper)
  ids <- paper_id(paper)
  parts <- lapply(seq_along(papers), function(i) {
    rows <- .author_paper_rows(papers[[i]])
    rows$paper_id <- rep(as.character(ids[[i]]), nrow(rows))
    rows
  })
  table <- dplyr::as_tibble(dplyr::bind_rows(parts))

  summary_table <- data.frame(
    paper_id = as.character(ids),
    authors = vapply(ids, \(id) sum(table$paper_id == id), integer(1), USE.NAMES = FALSE),
    with_orcid = vapply(ids, \(id) sum(table$paper_id == id & !is.na(table$orcid)), integer(1), USE.NAMES = FALSE),
    with_affiliation = vapply(ids, \(id) sum(table$paper_id == id & (table$affiliations > 0L) %in% TRUE), integer(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )

  report <- ""
  if (length(papers) > 1L) {
    tl <- if (nrow(table)) "info" else "na"
    flagged <- sum(vapply(ids, function(id) {
      g <- table[table$paper_id == id, , drop = FALSE]
      nrow(g) > 0L && length(.author_problems(g)) > 0L
    }, logical(1)))
    summary_text <- sprintf("%d of %d papers lack some author information.", flagged, length(ids))
  } else if (!nrow(table)) {
    tl <- "na"
    summary_text <- "No authors were found."
  } else {
    problems <- .author_problems(table)
    if (length(problems)) {
      tl <- "yellow"
      summary_text <- paste(problems, collapse = " ")
      report <- paste0(
        summary_text,
        " ORCIDs and affiliations (ideally with a ROR identifier) let readers and ",
        "indexing services tell authors apart and credit their work."
      )
    } else {
      tl <- "green"
      summary_text <- sprintf(
        "All %d authors have an ORCID and an affiliation, and a corresponding author is marked.",
        nrow(table)
      )
      report <- summary_text
    }
  }

  list(
    table = table,
    summary_table = dplyr::as_tibble(summary_table),
    na_replace = list(authors = 0L, with_orcid = 0L, with_affiliation = 0L),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

# Read a single string from an info or match row, or a nested funder entry.
.bibr_info_field <- function(info, field, i = 1L) {
  val <- .field(info, field)
  if (is.data.frame(info) && length(val) >= i) val <- val[[i]]
  if (!is.character(val) || length(val) != 1L || is.na(val)) return(NA_character_)
  val <- trimws(gsub("[[:space:]]+", " ", val))
  if (nzchar(val)) val else NA_character_
}

# bibr scores a successful lookup of the paper's own DOI as 1, even if the
# returned DOI differs. Check both identifiers (#861). The 0.99 floor also
# admits the same-DOI examples in bibr's 12 and 13 schema fixtures.
.bibr_info_matches <- function(p) {
  im <- .field(p, "info_match")
  score <- .field(im, "score")
  if (!is.data.frame(im) || !nrow(im) || !is.numeric(score) ||
      !is.character(im[["doi"]])) return(data.frame())
  paper_doi <- .bibr_info_field(.field(p, "info"), "doi")
  same_doi <- .bibr12_doi(im$doi) == .bibr12_doi(paper_doi)
  keep <- which(same_doi & score >= 0.99 & score <= 1)
  im[keep[order(score[keep], decreasing = TRUE)], , drop = FALSE]
}

# ---- license_check helpers --------------------------------------------------

.license_open_prefixes <- c("CC-BY", "CC-BY-SA", "CC0", "PDDL", "ODC-BY")

.license_spdx <- function(kind, version = NULL) {
  kind <- gsub(" ", "-", toupper(kind), fixed = TRUE)
  base <- if (kind %in% c("0", "ZERO")) "CC0" else paste0("CC-", kind)
  if (!is.null(version) && !is.na(version) && nzchar(version)) paste0(base, "-", version) else base
}

.license_from_text <- function(text) {
  if (is.na(text) || !nzchar(text)) return(NA_character_)
  s <- as.character(text)

  m <- regexec(
    "creativecommons\\.org/(?:licenses/(by(?:-(?:nc|sa|nd)){0,2})|publicdomain/(zero|mark))/(?:([0-9](?:\\.[0-9])?))?",
    s, ignore.case = TRUE, perl = TRUE
  )
  h <- regmatches(s, m)[[1L]]
  if (length(h) >= 4L) {
    if (nzchar(h[[3L]])) {
      return(if (tolower(h[[3L]]) == "zero") "CC0-1.0" else "CC-PDM-1.0")
    }
    return(.license_spdx(h[[2L]], h[[4L]]))
  }

  m <- regexec(
    "\\bCC[- ]?(BY(?:[- ](?:NC|SA|ND)){0,2}|0)\\b(?:[- ]([0-9]\\.[0-9]))?",
    s, ignore.case = TRUE, perl = TRUE
  )
  h <- regmatches(s, m)[[1L]]
  if (length(h) >= 3L) {
    return(.license_spdx(h[[2L]], h[[3L]]))
  }

  m <- regexec(
    "Creative Commons (Attribution(?:[- ](?:Non-?Commercial|Share-?Alike|No-?Deriv(?:atives|s)?)){0,2})(?: License)?(?:,? (?:version )?([0-9]\\.[0-9]))?",
    s, ignore.case = TRUE, perl = TRUE
  )
  h <- regmatches(s, m)[[1L]]
  if (length(h) >= 3L) {
    words <- tolower(h[[2L]])
    codes <- c(
      if (grepl("commercial", words, fixed = TRUE)) "NC",
      if (grepl("share", words, fixed = TRUE)) "SA",
      if (grepl("deriv", words, fixed = TRUE)) "ND"
    )
    return(.license_spdx(paste(c("BY", codes), collapse = "-"), h[[3L]]))
  }

  if (grepl("all rights reserved", s, ignore.case = TRUE)) {
    return("all-rights-reserved")
  }
  NA_character_
}

.license_kind <- function(spdx) {
  if (is.na(spdx) || !nzchar(spdx)) return(NA_character_)
  up <- toupper(spdx)
  if (identical(up, "ALL-RIGHTS-RESERVED") || grepl("-(NC|ND)\\b", up, perl = TRUE)) {
    return("restricted")
  }
  if (identical(up, "CC-PDM-1.0") ||
      any(up == .license_open_prefixes | startsWith(up, paste0(.license_open_prefixes, "-")))) {
    return("open")
  }
  "other"
}

.license_paper_row <- function(p) {
  info <- .field(p, "info")
  url <- .bibr_info_field(info, "license_url")
  text <- .bibr_info_field(info, "license")
  spdx <- .bibr_info_field(info, "license_spdx")
  if (is.na(spdx)) {
    for (cand in c(url, text)) {
      if (!is.na(cand)) {
        got <- .license_from_text(cand)
        if (!is.na(got)) { spdx <- got; break }
      }
    }
  }
  found_by <- "bibr"
  statement <- if (!is.na(text)) text else if (!is.na(url)) url else spdx
  if (is.na(spdx)) {
    found_by <- NA_character_
    statement <- NA_character_
    url <- NA_character_
    sents <- tryCatch(text_search(p)$text, error = \(e) character(0))
    sents <- as.character(sents[!is.na(sents)])
    mention <- grepl("creative ?commons|\\bCC[- ]?(?:BY|0)\\b|all rights reserved",
                     sents, ignore.case = TRUE, perl = TRUE)
    for (s in sents[mention]) {
      got <- .license_from_text(s)
      if (!is.na(got)) {
        spdx <- got
        found_by <- "text"
        statement <- s
        break
      }
    }
  }
  # A preprint can have a different license from the version of record.
  # Even "all rights reserved" in the document takes precedence.
  if (is.na(spdx)) {
    im <- .bibr_info_matches(p)
    for (i in seq_len(nrow(im))) {
      matched_url <- .bibr_info_field(im, "license_url", i)
      spdx <- .bibr_info_field(im, "license_spdx", i)
      if (is.na(spdx)) spdx <- .license_from_text(matched_url)
      if (is.na(spdx)) next
      url <- matched_url
      statement <- if (!is.na(url)) url else spdx
      found_by <- "match"
      break
    }
  }
  if (identical(spdx, "all-rights-reserved")) spdx <- NA_character_
  kind <- if (!is.na(spdx)) .license_kind(spdx) else if (!is.na(found_by)) "restricted" else NA_character_
  data.frame(
    license = spdx,
    license_kind = kind,
    license_url = url,
    statement = statement,
    found_by = found_by,
    stringsAsFactors = FALSE
  )
}

.license_check_run <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  papers <- if (.is_paper_list(paper)) unclass(paper) else list(paper)
  ids <- as.character(paper_id(paper))
  rows <- lapply(seq_along(papers), function(i) {
    r <- .license_paper_row(papers[[i]])
    r$paper_id <- ids[[i]]
    r
  })
  every <- dplyr::bind_rows(rows)
  table <- dplyr::as_tibble(every[!is.na(every$found_by), , drop = FALSE])
  summary_table <- dplyr::tibble(
    paper_id = every$paper_id,
    license = every$license,
    open = ifelse(is.na(every$license_kind), NA, every$license_kind == "open"),
    found_by = every$found_by
  )

  report <- ""
  if (length(papers) > 1L) {
    tl <- if (nrow(table)) "info" else "na"
    matched <- summary_table$found_by %in% "match"
    n_open <- sum(summary_table$open %in% TRUE & !matched)
    n_matched <- sum(matched)
    n_missing <- length(papers) - nrow(table)
    if (n_matched) {
      summary_text <- sprintf(
        paste0("An open license was found in %d of %d papers. For %d paper%s, only a matched record ",
               "gives a license, which may differ from the document's license."),
        n_open, length(papers), n_matched, plural(n_matched))
      if (n_missing) {
        summary_text <- paste(summary_text, sprintf(
          "No license was found for %d paper%s.", n_missing, plural(n_missing)))
      }
      report <- summary_text
    } else {
      summary_text <- sprintf(
        "%d of %d papers have an open license; %d have no license that could be found.",
        n_open, length(papers), n_missing
      )
    }
  } else if (!nrow(table)) {
    tl <- "na"
    summary_text <- "No license was found."
  } else {
    name <- if (!is.na(table$license[[1L]])) table$license[[1L]] else "All rights reserved"
    kind <- table$license_kind[[1L]]
    tl <- if (identical(kind, "open")) "green" else "yellow"
    if (identical(table$found_by[[1L]], "match")) {
      tl <- "info"
      summary_text <- sprintf("The matched record lists %s. The checked document may have a different license.", name)
      report <- summary_text
    } else if (identical(kind, "open")) {
      summary_text <- sprintf("The paper has an open license: %s.", name)
      report <- summary_text
    } else if (identical(kind, "restricted")) {
      summary_text <- sprintf("The paper's license restricts reuse: %s.", name)
      report <- paste0(
        summary_text,
        " A license that forbids commercial reuse or derivatives (or all rights ",
        "reserved) keeps the paper from being reused in teaching material, ",
        "reviews and text mining; consider CC BY."
      )
    } else {
      summary_text <- sprintf("The paper's license is not a Creative Commons one: %s.", name)
      report <- summary_text
    }
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(open = FALSE),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

# ---- figure_table_refs helpers ----------------------------------------------

.ftr_escape_regex <- function(x) {
  gsub("([][{}()+*^$.|\\\\?])", "\\\\\\1", x)
}

.ftr_mention_pattern <- function(kind, label) {
  word <- if (identical(kind, "figure")) "fig(?:ure)?s?\\.?" else "tables?"
  lab <- .ftr_escape_regex(label)
  paste0("\\b", word, "\\s*(?:[\\w.]+\\s*(?:,|and|&|-|\u2013|to)\\s*)*", lab, "(?!\\d)(?![.,]\\d)")
}

.ftr_float_name <- function(kind, label) {
  word <- if (identical(kind, "figure")) "Figure" else "Table"
  if (startsWith(tolower(label), substr(tolower(word), 1L, 3L))) label else paste(word, label)
}

.ftr_paper_rows <- function(p) {
  empty <- data.frame(
    kind = character(0), float_id = character(0), label = character(0),
    caption_text_id = integer(0), caption = character(0),
    references = integer(0), first_text_id = integer(0), found_by = character(0),
    stringsAsFactors = FALSE
  )
  parts <- list()
  for (spec in list(c("figure", "figure_id"), c("table", "table_id"))) {
    kind <- spec[[1L]]
    id_col <- spec[[2L]]
    tbl <- .field(p, kind)
    if (!is.data.frame(tbl) || !nrow(tbl) || !(id_col %in% names(tbl))) next
    parts[[length(parts) + 1L]] <- data.frame(
      kind = rep(kind, nrow(tbl)),
      float_id = as.character(tbl[[id_col]]),
      label = if ("label" %in% names(tbl)) as.character(tbl$label) else rep(NA_character_, nrow(tbl)),
      caption_text_id = if ("text_id" %in% names(tbl)) suppressWarnings(as.integer(tbl$text_id)) else rep(NA_integer_, nrow(tbl)),
      caption = if ("caption" %in% names(tbl)) as.character(tbl$caption) else rep(NA_character_, nrow(tbl)),
      stringsAsFactors = FALSE
    )
  }
  if (!length(parts)) return(empty)
  floats <- dplyr::bind_rows(parts)

  captions <- unique(floats$caption_text_id[!is.na(floats$caption_text_id)])

  xref_map <- list()
  xref <- .field(p, "xref")
  if (is.data.frame(xref) && nrow(xref) &&
      all(c("xref_type", "target_id") %in% names(xref))) {
    ok <- xref$xref_type %in% c("figure", "table") & !is.na(xref$target_id)
    if (any(ok)) {
      tids <- if ("text_id" %in% names(xref)) suppressWarnings(as.integer(xref$text_id[ok])) else rep(NA_integer_, sum(ok))
      # Exclude cross-references sitting inside caption rows, matching the text fallback
      in_cap <- !is.na(tids) & (tids %in% captions)
      keys <- paste(xref$xref_type[ok], as.character(xref$target_id[ok]), sep = "\u001f")
      for (i in which(!in_cap)) {
        xref_map[[keys[[i]]]] <- c(xref_map[[keys[[i]]]], tids[[i]])
      }
    }
  }

  sents <- tryCatch(text_search(p), error = \(e) data.frame(text_id = integer(0), text = character(0)))
  body_mask <- if (nrow(sents)) !(sents$text_id %in% captions) & !is.na(sents$text) else logical(0)
  body_tids <- if (nrow(sents)) suppressWarnings(as.integer(sents$text_id[body_mask])) else integer(0)
  body_txt <- if (nrow(sents)) as.character(sents$text[body_mask]) else character(0)

  n <- nrow(floats)
  refs <- rep(NA_integer_, n)
  first_tid <- rep(NA_integer_, n)
  found_by <- rep(NA_character_, n)

  for (i in seq_len(n)) {
    k <- paste(floats$kind[[i]], floats$float_id[[i]], sep = "\u001f")
    hits <- xref_map[[k]]
    how <- if (length(hits)) "xref" else NA_character_
    lab <- floats$label[[i]]
    if (!length(hits) && !is.na(lab) && nzchar(lab) && length(body_txt)) {
      pat <- .ftr_mention_pattern(floats$kind[[i]], lab)
      matched <- grepl(pat, body_txt, ignore.case = TRUE, perl = TRUE)
      if (any(matched)) {
        hits <- body_tids[matched]
        how <- "text"
      }
    }
    known <- hits[!is.na(hits)]
    refs[[i]] <- if (length(hits) || (!is.na(lab) && nzchar(lab))) length(hits) else NA_integer_
    first_tid[[i]] <- if (length(known)) min(known) else NA_integer_
    found_by[[i]] <- how
  }

  floats$references <- refs
  floats$first_text_id <- first_tid
  floats$found_by <- found_by

  # Deduplicate repeated floats (e.g. PDF TEI listing the same kind + label twice)
  labelled <- !is.na(floats$label) & nzchar(floats$label)
  dup_key <- paste(floats$kind, floats$label, sep = "\u001f")
  if (any(labelled & duplicated(dup_key))) {
    keep <- rep(TRUE, nrow(floats))
    for (dk in unique(dup_key[labelled & duplicated(dup_key)])) {
      idx <- which(labelled & dup_key == dk)
      first_i <- idx[[1L]]
      keep[idx[-1L]] <- FALSE
      r_vals <- floats$references[idx]
      floats$references[[first_i]] <- if (all(is.na(r_vals))) NA_integer_ else max(r_vals, na.rm = TRUE)
      t_vals <- floats$first_text_id[idx]
      floats$first_text_id[[first_i]] <- if (all(is.na(t_vals))) NA_integer_ else min(t_vals, na.rm = TRUE)
      fb <- floats$found_by[idx]
      floats$found_by[[first_i]] <- if (any(fb %in% "xref")) "xref"
                                    else if (any(!is.na(fb))) fb[!is.na(fb)][[1L]]
                                    else NA_character_
    }
    floats <- floats[keep, , drop = FALSE]
  }
  floats
}

.figure_table_refs_run <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  papers <- if (.is_paper_list(paper)) unclass(paper) else list(paper)
  ids <- as.character(paper_id(paper))
  parts <- lapply(seq_along(papers), function(i) {
    rows <- .ftr_paper_rows(papers[[i]])
    rows$paper_id <- rep(ids[[i]], nrow(rows))
    rows
  })
  table <- dplyr::bind_rows(parts)
  table$caption_text_id <- NULL
  table <- dplyr::as_tibble(table)

  summary_table <- dplyr::tibble(
    paper_id = ids,
    floats = vapply(ids, \(id) sum(table$paper_id == id), integer(1), USE.NAMES = FALSE),
    unreferenced = vapply(ids, \(id) sum(table$paper_id == id & table$references %in% 0L),
                          integer(1), USE.NAMES = FALSE)
  )

  missing <- table[table$references %in% 0L, , drop = FALSE]
  checked <- sum(!is.na(table$references))
  names_miss <- if (nrow(missing)) {
    mapply(.ftr_float_name, missing$kind, missing$label, SIMPLIFY = TRUE, USE.NAMES = FALSE)
  } else character(0)

  report <- ""
  if (length(papers) > 1L) {
    tl <- if (nrow(table)) "info" else "na"
    summary_text <- sprintf(
      "%d of %d papers have a figure or table that is not referred to in the text.",
      sum(summary_table$unreferenced > 0L), length(ids)
    )
  } else if (!nrow(table)) {
    tl <- "na"
    summary_text <- "No figures or tables were found."
  } else if (checked == 0L) {
    tl <- "na"
    summary_text <- paste0(
      "The figures and tables have no labels and no linked references, so they ",
      "could not be checked."
    )
  } else if (!length(names_miss)) {
    tl <- "green"
    summary_text <- sprintf("All %d figures and tables are referred to in the text.", checked)
    report <- summary_text
  } else {
    tl <- "yellow"
    summary_text <- sprintf(
      "%d of %d figures and tables %s not referred to in the text: %s.",
      length(names_miss), checked,
      if (length(names_miss) == 1L) "is" else "are",
      paste(names_miss, collapse = ", ")
    )
    report <- paste0(
      summary_text,
      " Refer to every figure and table in the text, so readers know ",
      "what it shows and when to look at it; if it is not needed, consider removing it."
    )
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(floats = 0L, unreferenced = 0L),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
