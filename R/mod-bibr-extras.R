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
  no_aff <- tbl$name[people & tbl$affiliations %in% 0L]
  if (length(bad)) {
    out <- c(out, sprintf("The ORCID%s of %s %s an invalid check digit.", plural(length(bad)),
                          paste(bad, collapse = ", "), plural(length(bad), "has", "have")))
  }
  if (length(no_orcid)) {
    out <- c(out, sprintf("No ORCID was found in the paper for %d of %d authors: %s.",
                          length(no_orcid), sum(people), paste(no_orcid, collapse = ", ")))
  }
  if (length(no_aff)) {
    out <- c(out, sprintf("No affiliation was found in the paper for %d of %d authors: %s.",
                          length(no_aff), sum(people), paste(no_aff, collapse = ", ")))
  }
  if (!any(tbl$corresponding %in% TRUE)) {
    out <- c(out, "No corresponding author was found in the paper.")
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
    summary_text <- sprintf(
      "Authors were found in %d of %d papers. For %d of these, some author information was not found or is not valid.",
      sum(summary_table$authors > 0L), length(ids), flagged
    )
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
        if (any(grepl("ORCID|affiliation", problems))) paste0(
          " ORCIDs and affiliations (ideally with a ROR identifier) let readers and ",
          "indexing services tell authors apart and credit their work."
        ),
        if (!any(table$corresponding)) " Naming a corresponding author tells readers whom to contact."
      )
    } else {
      tl <- "green"
      # the number of affiliations is NA when they are not linked to the authors
      summary_text <- if (anyNA(table$affiliations)) {
        "Every person named as an author has an ORCID, and a corresponding author is marked. It could not be read which author has which affiliation."
      } else {
        "Every person named as an author has an ORCID and an affiliation, and a corresponding author is marked."
      }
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

# ---- license_check helpers --------------------------------------------------

.license_open_prefixes <- c("CC-BY", "CC-BY-SA", "CC0", "PDDL", "ODC-BY")

# whether each sentence is about the license of the article itself, not of its
# data, a figure, a map, a questionnaire or its accepted manuscript
.license_of_article <- function(s) {
  has <- function(...) grepl(paste0("(?s)", ...), s, ignore.case = TRUE, perl = TRUE)
  other <- paste0(
    "\\b(?:data(?! mining)|datasets?|codes?|scripts?|software|fig(?:ures?|s)?|images?|photo\\w*|map(?:s|ping)?|",
    "openstreetmap|stimuli|materials|questionnaires?|scales?|items|supplement\\w*|accepted manuscript|",
    "reprinted|reproduced|republished|redrawn|adapted|modified|igo)\\b")
  article <- paste0(
    "(?<!\\bin |\\bfor |\\bwith |\\bciting )\\bthis (?:is an? )?(?:open[- ]access )?",
    "(?:article|paper|work|publication|preprint|manuscript)\\b|",
    "\\b(?:the (?:article|paper)|this (?:document|contribution|review|report|chapter|letter|study)) is ",
    "(?:published|licen[cs]ed|distributed)\\b|\\barticle content\\b|",
    "\\b(?:este|cet|dieser|dieses|questo) (?:\\S+ ){0,3}(?:art[\u00edi]culo|artigo|article|artikel|articolo|werk)\\b|",
    "\\bopen[- ]access article|\\bre-?use (?:permitted|allowed)|",
    "\\bpermits (?:unrestricted )?use, (?:sharing, adaptation, )?distribution|",
    "\\bit is made available under\\b")
  # how a publisher's line about the license starts
  start <- paste0(
    "^\\W{0,3}(?:copyright\\b|\u00a9|the author\\(s\\) [0-9]{4}\\b|open access\\b|licen[cs]e:|",
    "(?:published|distributed|licen[cs]ed|available) under\\b|",
    "published (?:on|by) .{1,80}?\\b(?:under|open access)\\b|",
    "(?:see|to view a copy of this licen[cs]e,? visit) https?://creativecommons|",
    "weitere details zur lizenz\\b)")
  # nothing else may be named before the article
  has("^(?:(?!", other, ").)*?(?:", article, ")") | (has(start) & !has(other))
}

.license_spdx <- function(kind, version = NULL) {
  kind <- gsub(" ", "-", toupper(kind), fixed = TRUE)
  base <- if (kind %in% c("0", "ZERO")) "CC0" else paste0("CC-", kind)
  if (!is.null(version) && !is.na(version) && nzchar(version)) paste0(base, "-", version) else base
}

.license_from_text <- function(text) {
  if (is.na(text) || !nzchar(text)) return(NA_character_)
  # any dash, with or without spaces, joins the parts of a license's name:
  # Wiley prints U+2010, Science Advances "BY--NC", a line break "BY- NC"
  s <- gsub("\\s*[-\u2010-\u2015\u2212]+\\s*", "-", as.character(text), perl = TRUE)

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
    # not a number ("CC 0.85", "2 cc 0.9% saline")
    "\\bCC[- ]?(BY(?:[- ](?:NC|SA|ND)){0,2}|0(?![.,][0-9]))\\b(?:[- ]([0-9]\\.[0-9]))?",
    s, ignore.case = TRUE, perl = TRUE
  )
  h <- regmatches(s, m)[[1L]]
  if (length(h) >= 3L) {
    return(.license_spdx(h[[2L]], h[[3L]]))
  }

  m <- regexec(
    "Creative Commons (Attribution(?:(?:[- ]|, )(?:Non[- ]?Commercial|Share[- ]?Alike|No[- ]?Deriv(?:atives|s)?)){0,2})(?: License)?(?:,? (?:version )?([0-9]\\.[0-9]))?",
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

.license_info_field <- function(p, field) {
  info <- .field(p, "info")
  if (!is.data.frame(info) || !nrow(info) || !(field %in% names(info))) return(NA_character_)
  val <- info[[field]][[1L]]
  if (is.na(val) || !is.character(val)) return(NA_character_)
  val <- trimws(gsub("[[:space:]]+", " ", val))
  if (nzchar(val)) val else NA_character_
}

.license_paper_row <- function(p) {
  url <- .license_info_field(p, "license_url")
  text <- .license_info_field(p, "license")
  spdx <- .license_info_field(p, "license_spdx")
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
  # Fallback to bibr's info_match (Crossref / OpenAlex license metadata) before
  # scanning body text.
  if (is.na(spdx)) {
    im <- .field(p, "info_match")
    if (is.data.frame(im) && nrow(im)) {
      for (i in seq_len(nrow(im))) {
        im_spdx <- if ("license_spdx" %in% names(im)) im$license_spdx[[i]] else NA_character_
        im_url <- if ("license_url" %in% names(im)) im$license_url[[i]] else NA_character_
        if (!is.na(im_spdx) && is.character(im_spdx) && nzchar(trimws(im_spdx))) {
          spdx <- trimws(im_spdx)
          # the address of this record, not one of the paper's that names no
          # license the check knows
          url <- if (!is.na(im_url) && is.character(im_url) && nzchar(trimws(im_url))) trimws(im_url) else NA_character_
          statement <- if (!is.na(url)) url else spdx
          break
        }
        if (!is.na(im_url) && is.character(im_url) && nzchar(trimws(im_url))) {
          got <- .license_from_text(trimws(im_url))
          if (!is.na(got)) {
            spdx <- got
            url <- trimws(im_url)
            statement <- url
            break
          }
        }
      }
    }
  }
  if (is.na(spdx)) {
    found_by <- NA_character_
    statement <- NA_character_
    sents <- tryCatch(text_search(p)$text, error = \(e) character(0))
    sents <- gsub("\u00a0", " ", as.character(sents[!is.na(sents)]), fixed = TRUE)
    mention <- grepl("creative ?commons|\\bCC[- \u2010-\u2015]?(?:BY|0)\\b|all rights reserved",
                     sents, ignore.case = TRUE, perl = TRUE)
    own <- sents[mention]
    own <- own[.license_of_article(own)]
    got <- vapply(own, .license_from_text, character(1), USE.NAMES = FALSE)
    # a Creative Commons license before "all rights reserved"
    first <- c(which(!got %in% c(NA, "all-rights-reserved")), which(got %in% "all-rights-reserved"))[1]
    if (!is.na(first)) {
      spdx <- got[first]
      found_by <- "text"
      statement <- own[first]
      url <- NA_character_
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
    open = ifelse(is.na(every$license_kind), NA, every$license_kind == "open")
  )

  report <- ""
  if (length(papers) > 1L) {
    tl <- if (nrow(table)) "info" else "na"
    n_open <- sum(summary_table$open %in% TRUE)
    summary_text <- sprintf(
      "%d of %d papers have an open license; for %d we found no license of the paper that this check knows.",
      n_open, length(papers), length(papers) - nrow(table)
    )
  } else if (!nrow(table)) {
    tl <- "na"
    summary_text <- "We found no license of the paper that this check knows."
  } else {
    name <- if (!is.na(table$license[[1L]])) table$license[[1L]] else "All rights reserved"
    kind <- table$license_kind[[1L]]
    if (identical(kind, "open")) {
      tl <- "green"
      summary_text <- sprintf("The paper has an open license: %s.", name)
      report <- summary_text
    } else if (identical(kind, "restricted")) {
      tl <- "yellow"
      summary_text <- sprintf("The paper's license restricts reuse: %s.", name)
      report <- paste0(
        summary_text,
        " A license with NC does not allow commercial reuse, one with ND does not ",
        "allow sharing changed or translated versions, and \"all rights reserved\" ",
        "allows little reuse without permission; consider CC BY, if you can choose ",
        "the license."
      )
    } else {
      tl <- "yellow"
      summary_text <- sprintf(
        "This check does not know the paper's license (%s), so look up whether it allows reuse.", name)
      report <- summary_text
    }
  }

  list(
    table = table,
    summary_table = summary_table,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

# ---- figure_table_refs helpers ----------------------------------------------

.ftr_escape_regex <- function(x) {
  gsub("([][{}()+*^$.|\\\\?])", "\\\\\\1", x)
}

# The parts of a label that holds a word ("Scheme1", "ExtendedDataFig.1" or
# "Keyresourcestable", as the readers remove spaces): the words before "figure" or
# "table", that word, and the number. NULL for the number alone ("1", "S1", "III").
.ftr_label_words <- function(label) {
  own <- regmatches(label, regexec(paste0(
    "^((?:(?!(?:fig(?:ure)?|table)(?!\\p{L}))[\\p{L} .])*)(fig(?:ure)?|table|)\\.?\\s*",
    "([A-Z]?[0-9][0-9A-Z.-]*|)$"), label, ignore.case = TRUE, perl = TRUE))[[1L]][-1L]
  if (length(own) && (nzchar(own[[2L]]) || (grepl("\\p{L}{3}", own[[1L]], perl = TRUE) && nzchar(own[[3L]])))) own
}

.ftr_mention_pattern <- function(kind, label) {
  words <- c(figure = "fig(?:ure)?s?\\.?", table = "(?:tables?|tabs?\\.)")
  word <- words[[kind]]
  own <- .ftr_label_words(label)
  if (length(own)) {
    word <- if (nzchar(own[[2L]])) words[[if (grepl("^fig", own[[2L]], ignore.case = TRUE)) "figure" else "table"]] else
      "(?:e?s\\b)?"  # "Schemes 1 and 2"
    before <- gsub("[ .]", "", own[[1L]])
    if (nzchar(before)) word <- paste0(gsub("(.)", "\\1[\\\\s.]*", before), word)
    label <- own[[3L]]
  }
  # "2" is not in "25" or "2.5", and "I" not in "II" or "table is"
  end <- if (grepl("[0-9]$", label)) "(?!\\d)(?!\\.\\d)" else "(?!\\w)"
  # (no "\\b" at the start: it does not know the letters of other alphabets)
  paste0("(?<![\\p{L}\\p{N}_])", word,
         "\\s*(?:[\\w.]+\\s*(?:,\\s*(?:and\\b|&)|,|\\band\\b|&|-|\u2013|\\bto\\b)\\s*)*",
         .ftr_escape_regex(label), end)
}

# "Figures 1-3" as "Figures 1, 2, 3", which names Figure 2 too; also "S1-S3" and "1a-3b"
.ftr_spell_ranges <- function(x) {
  at <- gregexpr(paste0("(?<![\\w.])([A-Z]?)[0-9]{1,2}[a-z]?\\s*(?:\\p{Pd}|\u2212|(?:to|through)\\b)\\s*",
                        "\\1?[0-9]{1,2}(?![0-9%]|[A-Za-z]{2}|\\.[0-9])"), x, perl = TRUE)
  regmatches(x, at) <- lapply(regmatches(x, at), \(found) vapply(found, \(range) {
    n <- as.integer(regmatches(range, gregexpr("[0-9]+", range))[[1L]])
    if (n[[1L]] < n[[2L]]) paste0(sub("[0-9].*$", "", range), n[[1L]]:n[[2L]], collapse = ", ") else range
  }, character(1)))
  x
}

# A row that only marks where a figure or table goes ("[Insert Table 2 about here]",
# "Figure 1 here", "Insert Table 2")
.ftr_place_note <- local({
  floats <- "(?:fig(?:ure)?s?\\.?|tables?)\\s*\\w+(?:\\s*(?:,|and|&)\\s*\\w+)*"
  here <- "\\s+(?:goes\\s+)?(?:(?:about|near|around|approximately)\\s+)?here"
  paste0("^\\W*(?:please\\s+)?(?:(?:insert|place)\\s+", floats, "(?:", here, ")?|", floats, here, ")\\W*$")
})

.ftr_float_name <- function(kind, label, caption) {
  if (!length(.ftr_label_words(label))) return(paste(if (identical(kind, "figure")) "Figure" else "Table", label))
  # as printed, with its spaces
  printed <- regexpr(paste0("^", .ftr_mention_pattern(kind, label)), caption, ignore.case = TRUE, perl = TRUE)
  if (printed %in% 1L) regmatches(caption, printed) else label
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
  # the readers list "Scheme 1" as the figure "1"; its caption has the word
  printed <- "(?s)^(scheme|chart|plate|box)\\.?\\s*([A-Z]?[0-9]+)\\b.*$"
  other <- grepl(printed, floats$caption, ignore.case = TRUE, perl = TRUE) &
    (sub(printed, "\\2", floats$caption, ignore.case = TRUE, perl = TRUE) == floats$label) %in% TRUE
  floats$label[other] <- sub(printed, "\\1 \\2", floats$caption[other], ignore.case = TRUE, perl = TRUE)

  # rows that do not refer to a figure or table: captions, and notes for its place
  sents <- tryCatch(text_search(p), error = \(e) data.frame(text_id = integer(0), text = character(0)))
  notes <- grepl(.ftr_place_note, sents$text, ignore.case = TRUE, perl = TRUE)
  captions <- unique(c(floats$caption_text_id[!is.na(floats$caption_text_id)],
                       suppressWarnings(as.integer(sents$text_id[notes]))))

  xref_map <- list()
  xref <- .field(p, "xref")
  if (is.data.frame(xref) && nrow(xref) &&
      all(c("xref_type", "target_id") %in% names(xref))) {
    ok <- xref$xref_type %in% c("figure", "table") & !is.na(xref$target_id)
    if (any(ok)) {
      tids <- if ("text_id" %in% names(xref)) suppressWarnings(as.integer(xref$text_id[ok])) else rep(NA_integer_, sum(ok))
      # Exclude cross-references sitting inside these rows, matching the text fallback
      in_cap <- !is.na(tids) & (tids %in% captions)
      keys <- paste(xref$xref_type[ok], as.character(xref$target_id[ok]), sep = "\u001f")
      for (i in which(!in_cap)) {
        xref_map[[keys[[i]]]] <- c(xref_map[[keys[[i]]]], tids[[i]])
      }
    }
  }

  body_mask <- if (nrow(sents)) !(sents$text_id %in% captions) & !is.na(sents$text) else logical(0)
  body_tids <- if (nrow(sents)) suppressWarnings(as.integer(sents$text_id[body_mask])) else integer(0)
  body_txt <- if (nrow(sents)) as.character(sents$text[body_mask]) else character(0)
  body_spelled <- .ftr_spell_ranges(body_txt)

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
      matched <- grepl(pat, body_txt, ignore.case = TRUE, perl = TRUE) |
        grepl(pat, body_spelled, ignore.case = TRUE, perl = TRUE)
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
    mapply(.ftr_float_name, missing$kind, missing$label, missing$caption, SIMPLIFY = TRUE, USE.NAMES = FALSE)
  } else character(0)

  # a figure or table with neither a label nor a linked reference is in the
  # table, but could not be checked: say so
  left_out <- nrow(table) - checked
  left_text <- if (left_out > 0L) sprintf(
    " %d more %s no label and no linked reference, so %s could not be checked.",
    left_out, plural(left_out, "has", "have"), plural(left_out, "it", "they")
  ) else ""

  report <- ""
  if (length(papers) > 1L) {
    tl <- if (nrow(table)) "info" else "na"
    n_papers <- sum(summary_table$unreferenced > 0L)
    summary_text <- sprintf(
      "%d of %d papers %s a figure or table that is not referred to in the text.",
      n_papers, length(ids), plural(n_papers, "has", "have")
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
    summary_text <- paste0(
      if (checked == 1L) "The only figure or table" else sprintf("All %d figures and tables", checked),
      if (left_out > 0L) " that could be checked" else "",
      plural(checked, " is", " are"), " referred to in the text.", left_text
    )
    report <- summary_text
  } else {
    tl <- "yellow"
    summary_text <- sprintf(
      "%d of %d figures and tables %s not referred to in the text: %s.",
      length(names_miss), checked,
      if (length(names_miss) == 1L) "is" else "are",
      paste(names_miss, collapse = ", ")
    )
    summary_text <- paste0(summary_text, left_text)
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
