#' CRediT Contributor Roles Check
#'
#' @description
#' Check for a CRediT author contribution statement and verify bidirectional
#' consistency between credited contributors and the paper's author list.
#'
#' @details
#' Checks two things requested in manuscript editorial screening (#571):
#'
#' 1. **Presence** of CRediT contributor roles (either structured in
#'    `paper$author$credit_roles` as extracted by `bibr`/JATS XML, or written in
#'    an Author Contributions / CRediT section or sentence).
#' 2. **Bidirectional consistency** against the author list (`paper$author`):
#'    every listed author should have at least one CRediT role, and every person
#'    credited with a CRediT role in the statement should appear in the author
#'    list.
#'
#' Supports both common CRediT statement layouts: *author-first*
#' (`"Alice Smith: Conceptualization, Methodology. Bob Jones: Software."`) and
#' *role-first* (`"Conceptualization: A.S., B.J.; Software: B.J."`), matching
#' authors by full name, initials (`A.S.` / `AS`), first initial + surname
#' (`A. Smith`), or unambiguous surname.
#'
#' @keywords general
#'
#' @author Jakub Werner
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a list
credit_check <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  ids <- paper_id(paper)
  au_all <- tryCatch(paper_table(paper, "author"), error = \(e) NULL)
  sec_all <- tryCatch(paper_table(paper, "section"), error = \(e) NULL)
  tx_all <- tryCatch(paper_table(paper, "text"), error = \(e) NULL)

  # The 14 ANSI/NISO Z39.104-2022 CRediT roles with tolerant regexes
  role_patterns <- c(
    "Conceptualization" = "conceptual(?:ization|isation)",
    "Data curation" = "data\\s+curation",
    "Formal analysis" = "formal\\s+analys(?:is|es)",
    "Funding acquisition" = "funding\\s+acquisition",
    "Investigation" = "investigation",
    "Methodology" = "methodology",
    "Project administration" = "project\\s+administration",
    "Resources" = "resources",
    "Software" = "software",
    "Supervision" = "supervision",
    "Validation" = "validation",
    "Visualization" = "visual(?:ization|isation)",
    "Writing - original draft" = "writing\\s*[-–—:,]?\\s*original\\s+draft(?:\\s+preparation)?",
    "Writing - review & editing" = "writing\\s*[-–—:,]?\\s*review\\s*(?:&|and)\\s*editing"
  )
  any_role_rx <- paste0("(?i)\\b(?:", paste(role_patterns, collapse = "|"), ")\\b")

  norm_str <- function(x) {
    x <- tolower(trimws(as.character(x)))
    x <- chartr("\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff",
                "aaaaaaceeeeiiiinoooooouuuuyy", x)
    gsub("[^a-z0-9 ]+", " ", x) |> gsub("\\s+", " ", x = _) |> trimws()
  }

  canonical_roles <- function(txt) {
    hits <- names(role_patterns)[vapply(role_patterns, \(rx) grepl(rx, txt, ignore.case = TRUE, perl = TRUE), logical(1))]
    unique(hits)
  }

  author_keys <- function(au_p) {
    if (!is.data.frame(au_p) || !nrow(au_p)) return(list())
    n <- nrow(au_p)
    fams <- if ("family" %in% names(au_p)) as.character(au_p$family) else rep(NA_character_, n)
    givs <- if ("given" %in% names(au_p)) as.character(au_p$given) else rep(NA_character_, n)
    lits <- if ("literal" %in% names(au_p)) as.character(au_p$literal) else rep(NA_character_, n)
    fam_norm <- norm_str(ifelse(is.na(fams), "", fams))
    fam_counts <- table(fam_norm[nzchar(fam_norm)])

    lapply(seq_len(n), function(i) {
      g <- if (!is.na(givs[i])) trimws(givs[i]) else ""
      f <- if (!is.na(fams[i])) trimws(fams[i]) else ""
      l <- if (!is.na(lits[i])) trimws(lits[i]) else ""
      disp <- if (nzchar(f)) trimws(paste(g, f)) else if (nzchar(l)) l else sprintf("Author %d", i)
      keys <- character(0)
      if (nzchar(disp)) keys <- c(keys, norm_str(disp))
      if (nzchar(l)) keys <- c(keys, norm_str(l))
      if (nzchar(f)) {
        fn <- norm_str(f)
        if (nzchar(g)) {
          g_parts <- strsplit(norm_str(g), " ")[[1]]
          g_parts <- g_parts[nzchar(g_parts)]
          g_init <- paste(substr(g_parts, 1, 1), collapse = "")
          f_parts <- strsplit(fn, " ")[[1]]
          f_parts <- f_parts[nzchar(f_parts)]
          f_init <- paste(substr(f_parts, 1, 1), collapse = "")
          if (nzchar(g_init) && nzchar(f_init)) {
            keys <- c(keys,
                      paste0(g_init, f_init),
                      paste0(substr(g_init, 1, 1), f_init),
                      paste(substr(g_init, 1, 1), fn),
                      paste(fn, substr(g_init, 1, 1)))
          }
        }
        # surname alone only when unambiguous among co-authors
        if (nzchar(fn) && identical(as.integer(fam_counts[[fn]]), 1L)) {
          keys <- c(keys, fn)
        }
      }
      list(display = disp, keys = unique(keys[nzchar(keys)]))
    })
  }

  match_person <- function(token, au_info) {
    tok <- norm_str(token)
    if (!nzchar(tok)) return(NA_integer_)
    tok_compact <- gsub(" ", "", tok, fixed = TRUE)
    for (i in seq_along(au_info)) {
      ks <- au_info[[i]]$keys
      if (tok %in% ks || tok_compact %in% gsub(" ", "", ks, fixed = TRUE)) return(i)
    }
    NA_integer_
  }

  split_people <- function(chunk) {
    chunk <- trimws(gsub("\\band\\b|&", ",", chunk, ignore.case = TRUE, perl = TRUE))
    parts <- unlist(strsplit(chunk, "[,;]", perl = TRUE))
    parts <- trimws(gsub("^[\\-–—:•*]+|[.\\s]+$", "", parts, perl = TRUE))
    # filter out empty, boilerplate, or role words
    parts <- parts[nzchar(parts) & nchar(parts) <= 60]
    parts <- parts[!grepl("^(?:all\\s+authors|none|n/a|na|the\\s+authors?|credit|author\\s+contributions?|et\\s+al|lead|equal|supporting|lead\\s+author|equal\\s+contribution|supporting\\s+role)$",
                          parts, ignore.case = TRUE, perl = TRUE)]
    parts <- parts[!grepl(any_role_rx, parts, perl = TRUE)]
    parts
  }

  # Extract CRediT statement text for one paper
  find_statement <- function(pid) {
    tx_p <- if (is.data.frame(tx_all) && nrow(tx_all)) {
      if ("paper_id" %in% names(tx_all)) tx_all[tx_all$paper_id == pid, , drop = FALSE] else tx_all
    } else NULL
    if (!is.data.frame(tx_p) || !nrow(tx_p)) return("")

    sec_p <- if (is.data.frame(sec_all) && nrow(sec_all)) {
      if ("paper_id" %in% names(sec_all)) sec_all[sec_all$paper_id == pid, , drop = FALSE] else sec_all
    } else NULL

    chunks <- character(0)
    if (is.data.frame(sec_p) && nrow(sec_p) && all(c("header", "section_id") %in% names(sec_p))) {
      h_flat <- gsub("[^a-z]", "", tolower(sec_p$header %||% ""))
      is_contrib <- grepl("authorcontributions?|credit(?:author)?statement|contributorship|contributorroles?",
                          h_flat, perl = TRUE)
      if ("section_type" %in% names(sec_p)) {
        is_contrib <- is_contrib | (sec_p$section_type %in% "author_contributions")
      }
      if (any(is_contrib)) {
        sids <- sec_p$section_id[is_contrib]
        chunks <- c(chunks, tx_p$text[tx_p$section_id %in% sids])
      }
    }
    if (!length(chunks)) {
      # Fall back to sentences naming CRediT or at least 2 official roles
      cand <- tx_p$text[!is.na(tx_p$text)]
      keep <- vapply(cand, function(s) {
        grepl("\\bCRediT\\b|author\\s+contributions?\\s*[:\\-]|contributor\\s+roles?", s, ignore.case = TRUE, perl = TRUE) ||
          length(canonical_roles(s)) >= 2L
      }, logical(1))
      chunks <- cand[keep]
    }
    paste(chunks[!is.na(chunks) & nzchar(trimws(chunks))], collapse = " ")
  }

  # Parse (person -> roles) pairs from statement text
  parse_statement <- function(stmt) {
    if (!nzchar(trimws(stmt))) return(list())
    # Strip leading header prefix like "Author Contributions:" or "CRediT authorship contribution statement:"
    clean <- sub("^\\s*(?:CRediT\\s+(?:authorship\\s+)?contribution\\s+statement|Author\\s+contributions?|Contributor\\s+roles?)\\s*[:\\-–—]?\\s*",
                 "", stmt, ignore.case = TRUE, perl = TRUE)

    assignments <- list() # list of list(person = ..., roles = ...)

    # Strategy 1: Role-first with colon ("Conceptualization: Alice Smith, Bob Jones; Methodology: A.S.")
    role_first_rx <- paste0("(", paste(role_patterns, collapse = "|"), ")(?:\\s*\\((?:lead|equal|supporting)\\))?\\s*:\\s*")
    m_all <- gregexpr(role_first_rx, clean, ignore.case = TRUE, perl = TRUE)[[1]]
    if (length(m_all) >= 1L && m_all[1] > 0L) {
      mlen <- attr(m_all, "match.length")
      starts <- as.integer(m_all)
      ends <- starts + as.integer(mlen) - 1L
      for (k in seq_along(starts)) {
        role_txt <- substr(clean, starts[k], ends[k])
        roles <- canonical_roles(role_txt)
        val_start <- ends[k] + 1L
        val_end <- if (k < length(starts)) starts[k + 1L] - 1L else nchar(clean)
        if (val_start > val_end) next
        val <- substr(clean, val_start, val_end)
        # stop at sentence break if next sentence isn't a role
        val <- sub("[.;]\\s*$", "", trimws(val))
        ppl <- split_people(val)
        for (p_nm in ppl) {
          assignments[[length(assignments) + 1L]] <- list(person = p_nm, roles = roles)
        }
      }
      if (length(assignments)) return(assignments)
    }

    # Strategy 2: Author-first ("Alice Smith: Conceptualization, Methodology. Bob Jones: Software.")
    # Split on ". " or "; " before "Name:" segments
    segs <- unlist(strsplit(clean, "(?:[.;]\\s+|\\n+)", perl = TRUE))
    for (seg in segs) {
      seg <- trimws(seg)
      if (!grepl(":", seg, fixed = TRUE)) next
      pos <- regexpr(":", seg, fixed = TRUE)[1]
      lhs <- trimws(substr(seg, 1L, pos - 1L))
      rhs <- trimws(substr(seg, pos + 1L, nchar(seg)))
      roles <- canonical_roles(rhs)
      if (!length(roles)) next
      ppl <- split_people(lhs)
      for (p_nm in ppl) {
        assignments[[length(assignments) + 1L]] <- list(person = p_nm, roles = roles)
      }
    }
    if (length(assignments)) return(assignments)

    # Strategy 3: Role-first with dash ("Conceptualization - Alice Smith, Bob Jones; Software - B.J.")
    role_dash_rx <- paste0("(", paste(role_patterns, collapse = "|"), ")\\s*[-–—]\\s*")
    m_dash <- gregexpr(role_dash_rx, clean, ignore.case = TRUE, perl = TRUE)[[1]]
    if (length(m_dash) >= 1L && m_dash[1] > 0L) {
      mlen <- attr(m_dash, "match.length")
      starts <- as.integer(m_dash)
      ends <- starts + as.integer(mlen) - 1L
      for (k in seq_along(starts)) {
        roles <- canonical_roles(substr(clean, starts[k], ends[k]))
        val_start <- ends[k] + 1L
        val_end <- if (k < length(starts)) starts[k + 1L] - 1L else nchar(clean)
        if (val_start > val_end) next
        val <- sub("[.;]\\s*$", "", trimws(substr(clean, val_start, val_end)))
        for (p_nm in split_people(val)) {
          assignments[[length(assignments) + 1L]] <- list(person = p_nm, roles = roles)
        }
      }
    }
    assignments
  }

  rows <- list()
  sum_rows <- list()

  for (pid in ids) {
    au_p <- if (is.data.frame(au_all) && nrow(au_all)) {
      if ("paper_id" %in% names(au_all)) au_all[au_all$paper_id == pid, , drop = FALSE] else au_all
    } else NULL
    au_info <- author_keys(au_p)
    n_au <- length(au_info)

    # 1. Structured credit_roles on paper$author
    meta_roles <- vector("list", n_au)
    has_meta_roles <- FALSE
    if (n_au > 0L && "credit_roles" %in% names(au_p)) {
      for (i in seq_len(n_au)) {
        raw_r <- as.character(unlist(au_p$credit_roles[[i]]))
        raw_r <- raw_r[!is.na(raw_r) & nzchar(trimws(raw_r))]
        if (length(raw_r)) {
          has_meta_roles <- TRUE
          meta_roles[[i]] <- unique(raw_r)
        }
      }
    }

    # 2. Text statement
    stmt <- find_statement(pid)
    has_stmt_text <- nzchar(trimws(stmt))
    parsed <- parse_statement(stmt)

    # Combine roles per author + collect unmatched credited persons
    au_roles <- meta_roles
    au_sources <- ifelse(lengths(meta_roles) > 0L, "metadata", "")
    extra_people <- list() # name -> character vector of roles

    all_authors_phrase <- grepl("\\ball\\s+authors\\b", stmt, ignore.case = TRUE, perl = TRUE)
    for (entry in parsed) {
      idx <- match_person(entry$person, au_info)
      if (!is.na(idx)) {
        au_roles[[idx]] <- unique(c(au_roles[[idx]], entry$roles))
        au_sources[idx] <- if (nzchar(au_sources[idx]) && au_sources[idx] != "text") "both" else "text"
      } else {
        key <- entry$person
        extra_people[[key]] <- unique(c(extra_people[[key]], entry$roles))
      }
    }
    # If statement says "All authors contributed to ..." and had valid roles, note it
    if (all_authors_phrase && n_au > 0L && !length(parsed)) {
      stmt_roles <- canonical_roles(stmt)
      if (length(stmt_roles)) {
        for (i in seq_len(n_au)) {
          au_roles[[i]] <- unique(c(au_roles[[i]], stmt_roles))
          au_sources[i] <- if (nzchar(au_sources[i])) "both" else "text"
        }
      }
    }

    statement_found <- has_meta_roles || has_stmt_text
    n_with <- sum(lengths(au_roles) > 0L)
    n_missing <- n_au - n_with
    n_extra <- length(extra_people)

    for (i in seq_len(n_au)) {
      r_i <- au_roles[[i]]
      has_r <- length(r_i) > 0L
      rows[[length(rows) + 1L]] <- data.frame(
        paper_id = pid,
        person = au_info[[i]]$display,
        in_author_list = TRUE,
        has_credit_role = has_r,
        roles = if (has_r) paste(r_i, collapse = "; ") else NA_character_,
        source = if (nzchar(au_sources[i])) au_sources[i] else NA_character_,
        status = if (has_r) "ok" else "missing_role",
        stringsAsFactors = FALSE
      )
    }
    for (nm in names(extra_people)) {
      rows[[length(rows) + 1L]] <- data.frame(
        paper_id = pid,
        person = nm,
        in_author_list = FALSE,
        has_credit_role = TRUE,
        roles = paste(extra_people[[nm]], collapse = "; "),
        source = "text",
        status = "not_an_author",
        stringsAsFactors = FALSE
      )
    }

    consistent <- if (!statement_found) {
      FALSE
    } else if (n_au == 0L) {
      NA
    } else {
      n_missing == 0L && n_extra == 0L
    }

    sum_rows[[length(sum_rows) + 1L]] <- data.frame(
      paper_id = pid,
      statement_found = statement_found,
      n_authors = as.integer(n_au),
      n_authors_with_roles = as.integer(n_with),
      n_authors_missing_roles = as.integer(n_missing),
      n_credited_not_authors = as.integer(n_extra),
      consistent = consistent,
      stringsAsFactors = FALSE
    )
  }

  table <- if (length(rows)) {
    dplyr::bind_rows(rows)
  } else {
    data.frame(
      paper_id = character(0), person = character(0),
      in_author_list = logical(0), has_credit_role = logical(0),
      roles = character(0), source = character(0), status = character(0),
      stringsAsFactors = FALSE
    )
  }
  summary_table <- dplyr::bind_rows(sum_rows)

  any_stmt <- any(summary_table$statement_found %in% TRUE)
  total_au <- sum(summary_table$n_authors, na.rm = TRUE)
  total_missing <- sum(summary_table$n_authors_missing_roles, na.rm = TRUE)
  total_extra <- sum(summary_table$n_credited_not_authors, na.rm = TRUE)

  if (!any_stmt) {
    tl <- "red"
    summary_text <- "No CRediT author contribution statement was detected."
    report <- paste(
      summary_text,
      "Add a CRediT statement listing contributor roles for every author."
    )
  } else if (total_au == 0L) {
    tl <- "yellow"
    summary_text <- "A CRediT statement was found, but no author list metadata was available to verify consistency."
    report <- summary_text
  } else if (total_missing == 0L && total_extra == 0L) {
    tl <- "green"
    summary_text <- sprintf(
      "CRediT statement is consistent: all %d author%s have assigned roles and no uncredited names appear.",
      total_au, plural(total_au)
    )
    report <- c(summary_text, scroll_table(table[, c("person", "roles", "status"), drop = FALSE], maxrows = 15))
  } else {
    tl <- "yellow"
    bits <- character(0)
    if (total_missing > 0L) {
      miss_names <- table$person[table$status == "missing_role"]
      bits <- c(bits, sprintf("%d author%s without a CRediT role (%s)",
                              total_missing, plural(total_missing),
                              paste(utils::head(miss_names, 5), collapse = ", ")))
    }
    if (total_extra > 0L) {
      extra_names <- table$person[table$status == "not_an_author"]
      bits <- c(bits, sprintf("%d credited %s not matched to the author list (%s)",
                              total_extra, plural(total_extra, "person", "people"),
                              paste(utils::head(extra_names, 5), collapse = ", ")))
    }
    summary_text <- paste0("CRediT statement found, with inconsistencies: ", paste(bits, collapse = "; "), ".")
    report <- c(
      summary_text,
      scroll_table(table[, c("person", "in_author_list", "roles", "status"), drop = FALSE], maxrows = 15)
    )
  }

  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(
      statement_found = FALSE, n_authors = 0L,
      n_authors_with_roles = 0L, n_authors_missing_roles = 0L,
      n_credited_not_authors = 0L
    ),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
