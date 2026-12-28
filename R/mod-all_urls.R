# Helper functions for the all_urls module (D82).
# Combines bibr/TEI/JATS hyperlinks from paper$url with plain-text URLs from
# extract_urls(), filtering bare dotted non-URLs (e.g. pwr.t.test, is.na(x),
# 1.9.12.31, data.csv) against the ICANN Public Suffix List TLDs.

.all_urls_tld_cache <- new.env(parent = emptyenv())

.all_urls_tlds <- function() {
  if (!is.null(.all_urls_tld_cache$tlds)) return(.all_urls_tld_cache$tlds)
  path <- system.file("extdata", "tlds.txt", package = "metacheck")
  if (!nzchar(path) || !file.exists(path)) {
    return(character(0))
  }
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  tlds <- tolower(lines[grepl("^[A-Za-z0-9]+$", lines)])
  .all_urls_tld_cache$tlds <- tlds
  tlds
}

.all_urls_strip_trailing <- function(u) {
  if (is.na(u) || !nzchar(u)) return(u)
  trailing <- c(".", ",", ";", ":", "!", "?", "'", "\"", ")", "]", "}", ">")
  pairs <- c(")" = "(", "]" = "[", "}" = "{", ">" = "<")
  while (nzchar(u)) {
    n <- nchar(u)
    last <- substr(u, n, n)
    if (!(last %in% trailing)) break
    if (last %in% names(pairs)) {
      op <- pairs[[last]]
      n_open <- lengths(regmatches(u, gregexpr(op, u, fixed = TRUE)))
      n_close <- lengths(regmatches(u, gregexpr(last, u, fixed = TRUE)))
      if (n_open >= n_close) break
    }
    u <- substr(u, 1L, n - 1L)
  }
  u
}

.all_urls_cut <- function(u) {
  if (is.na(u) || !nzchar(u)) return(u)
  chars <- strsplit(u, "", fixed = TRUE)[[1L]]
  depth <- 0L
  cut_at <- NA_integer_
  for (i in seq_along(chars)) {
    ch <- chars[[i]]
    if (ch == "(") {
      depth <- depth + 1L
    } else if (ch == ")") {
      if (depth == 0L) {
        cut_at <- i - 1L
        break
      }
      depth <- depth - 1L
    }
  }
  if (!is.na(cut_at)) {
    u <- if (cut_at <= 0L) "" else substr(u, 1L, cut_at)
  }
  .all_urls_strip_trailing(u)
}

.all_urls_key <- function(u) {
  if (is.na(u)) return("")
  k <- .all_urls_strip_trailing(trimws(u))
  k <- sub("^(?:doi:|[a-z][a-z0-9+.-]*://)", "", k, ignore.case = TRUE, perl = TRUE)
  k <- tolower(chartr("\u2010\u2011", "--", k))
  if (startsWith(k, "www.")) k <- substring(k, 5L)
  # "doi:10.1234/x" and "https://doi.org/10.1234/x" are one address
  k <- sub("^(?:dx\\.)?doi\\.org/(?=10\\.)", "", k, perl = TRUE)
  sub("/+$", "", k)
}

.all_urls_absolute <- function(u) {
  if (is.na(u) || !nzchar(u)) return(NA_character_)
  # (a hyphen printed as U+2010 or U+2011 is a plain one in the address)
  u <- chartr("\u2010\u2011", "--", .all_urls_strip_trailing(trimws(u)))
  if (grepl("^(?:doi:|10\\.\\d{4,9}/)", u, ignore.case = TRUE, perl = TRUE)) {
    return(paste0("https://doi.org/", sub("^doi:\\s*", "", u, ignore.case = TRUE)))
  }
  if (grepl("^[a-z][a-z0-9+.-]*://", u, ignore.case = TRUE)) {
    return(u)
  }
  if (grepl("^(?:mailto|tel|urn|info):", u, ignore.case = TRUE, perl = TRUE)) {
    return(u)
  }
  paste0("https://", u)
}

.all_urls_domain <- function(u) {
  if (is.na(u) || !nzchar(u)) return(NA_character_)
  parts <- tryCatch(httr2::url_parse(u), error = \(e) NULL)
  host <- .field(parts, "hostname")
  if (is.null(host) || !nzchar(host)) return(NA_character_)
  host <- tolower(host)
  if (startsWith(host, "www.")) host <- substring(host, 5L)
  host
}

.all_urls_is_bare_host <- function(text) {
  low <- tolower(text)
  !(startsWith(low, "http://") || startsWith(low, "https://") ||
    startsWith(low, "doi:") || startsWith(low, "www.") ||
    grepl("/", sub("/+$", "", low), fixed = TRUE))
}

.all_urls_invisible <- "[\u00ad\u200b-\u200d\u2060\ufeff]+"

.all_urls_double_resolver <- "^https?://(?:dx\\.)?doi\\.org/(?=https?://)"

.all_urls_repair <- function(text, sentence, tlds, at = NULL) {
  if (is.na(text) || !nzchar(text)) return(NA_character_)
  sentence <- if (is.na(sentence)) "" else as.character(sentence)
  if (is.null(at)) at <- regexpr(text, sentence, fixed = TRUE)[[1L]]
  before <- if (at > 1L) substr(sentence, 1L, at - 1L) else ""
  after <- if (at > 0L) substring(sentence, at + nchar(text)) else ""
  # A missed first part of the host must have both its scheme and a
  # discretionary break marker before we join it to the matched text.
  wrapped <- regexec(paste0("\\b(https?://[\\w-]+)", .all_urls_invisible, "\\s*$"),
                     before, ignore.case = TRUE, perl = TRUE)
  prefix <- regmatches(before, wrapped)[[1L]]
  if (length(prefix) && !grepl("^(?:doi:|[a-z][a-z0-9+.-]*://)", text,
                               ignore.case = TRUE, perl = TRUE)) {
    text <- paste0(prefix[[2L]], text)
    before <- substr(before, 1L, wrapped[[1L]][1L] - 1L)
  }
  if (nzchar(before)) {
    m_pre <- regexpr("[\\p{L}\\p{N}_.-]*[\\p{L}\\p{N}_-]$", before, perl = TRUE)
    if (m_pre > 0L) {
      prefix <- substr(before, m_pre, nchar(before))
      text <- paste0(prefix, text)
      before <- if (m_pre > 1L) substr(before, 1L, m_pre - 1L) else ""
    }
  }
  m_sch <- regexpr("\\b[a-z][a-z0-9+.-]*://$", before, ignore.case = TRUE, perl = TRUE)
  if (m_sch > 0L && !grepl("^(?:doi:|[a-z][a-z0-9+.-]*://)", text, ignore.case = TRUE, perl = TRUE)) {
    sch <- substr(before, m_sch, nchar(before))
    text <- paste0(sch, text)
    before <- if (m_sch > 1L) substr(before, 1L, m_sch - 1L) else ""
  }
  text <- .all_urls_cut(gsub(.all_urls_invisible, "", text, perl = TRUE))
  text <- sub("^doi:\\s*(?=https?://(?:dx\\.)?doi\\.org/)", "", text,
              ignore.case = TRUE, perl = TRUE)
  if (!nzchar(trimws(before))) {
    text <- sub("^[0-9]{1,3}(?=www\\.)", "", text, ignore.case = TRUE, perl = TRUE)
  }
  # A lost space after sentence punctuation can look like another TLD.
  if (grepl("\\.[A-Z][a-z]{2,}$", text, perl = TRUE)) {
    base <- sub("\\.[^.]+$", "", text)
    if (!(tolower(sub("^.*\\.", "", text)) %in% tlds) &&
        tolower(sub("^.*\\.", "", base)) %in% tlds &&
        grepl(".", base, fixed = TRUE) &&
        !grepl("/", sub("^[a-zA-Z][a-zA-Z0-9+.-]*://", "", base), fixed = TRUE)) {
      text <- base
    }
  }
  if (!nzchar(text)) return(NA_character_)
  # A DOI suffix such as OSF.IO/AB12 is not a second URL.
  if (!grepl("^(?:doi:|[a-z][a-z0-9+.-]*://)", text, ignore.case = TRUE, perl = TRUE) &&
      grepl("\\b10\\.\\d{4,9}/\\S*$", before, perl = TRUE)) return(NA_character_)
  if (!.all_urls_is_bare_host(text)) return(text)

  host <- sub(":.*$", "", sub("/+$", "", text))
  if (!grepl(".", host, fixed = TRUE) || grepl("..", host, fixed = TRUE) ||
      grepl("^[0-9]{1,3}(?:\\.[0-9]{1,3}){3}$", host, perl = TRUE)) {
    return(NA_character_)
  }
  tld <- tolower(sub("^.*\\.", "", host))
  if (!(tld %in% tlds) || grepl("_", host, fixed = TRUE) || tolower(host) == "et.al" ||
      host %in% c("B.Sc", "M.Sc", "D.Sc", "Co.Ltd") ||
      startsWith(after, "(") || endsWith(before, "/") ||
      grepl("^(\\.?[-−]\\d|\\s*<\\s*-|\\s*=\\s*\\w+\\$)", after, perl = TRUE) ||
      grepl("^\\d+[kmu]?[NWJ]\\.(?:mm|cm|m|kg|s)$", host, perl = TRUE) ||
      (grepl("^(?:[A-Z]\\.)+[A-Z][a-zA-Z]*$", host, perl = TRUE) &&
       grepl("\\b[A-Z]\\.(?:[A-Z]\\.|,)", paste(before, after), perl = TRUE)) ||
      grepl("@(?:[\\p{L}\\p{N}_.-]+\\.)?\\s*$", before, perl = TRUE) ||
      (tld %in% c("py", "pl", "sh", "md") &&
        grepl("\\b(scripts?|code|files?|python|perl|shell|programs?|software|github|workflows?|functions?|commands?|pipelines?)\\b",
              sentence, ignore.case = TRUE, perl = TRUE)) ||
      (tld == "zip" && grepl("\\b(?:file|data)\\s+\\w+\\s*:\\s*$", before,
                             ignore.case = TRUE, perl = TRUE))) {
    return(NA_character_)
  }
  text
}

# .all_urls_repair() for each row that extract_urls() found, with the sentence
# it stands in: NA for a name with a dot that is no address ("data.csv")
.all_urls_repaired <- function(found, sentences) {
  key <- \(x) paste(x$paper_id, x$text_id, sep = "\u001f")
  sentence <- sentences$text[match(key(found), key(sentences))]
  as.character(mapply(.all_urls_repair, found$text, sentence,
                      MoreArgs = list(tlds = .all_urls_tlds())))
}

.all_urls_summary <- function(n) {
  if (n == 0) return("We found no URLs.")
  sprintf("We found %d possible URL%s.", n, plural(n))
}

.all_urls_link_target <- function(href, link_text, sentence = "") {
  if (is.na(href)) return(NA_character_)
  u <- sub("\\.+$", "", gsub("[[:space:]]+", "", as.character(href)))
  u <- gsub(.all_urls_invisible, "", u, perl = TRUE)
  if (!nzchar(u)) return(NA_character_)
  # A converter may have prepended http:// to a DOI or an email.
  # Keep a literal URL the authors printed, even if it is broken.
  printed <- !is.na(sentence) && grepl(u, sentence, fixed = TRUE)
  if (grepl("^10\\.\\d{4,9}/\\S+$", u, perl = TRUE) ||
      (!printed && grepl("^https?://10\\.\\d{4,9}/\\S+$", u, ignore.case = TRUE, perl = TRUE))) {
    return(paste0("https://doi.org/", sub("^https?://", "", u, ignore.case = TRUE)))
  }
  if (grepl("^https?://[^/:@]+@[^/@]+/?$", u, ignore.case = TRUE)) return(NA_character_)
  if (!printed) u <- sub(.all_urls_double_resolver, "", u, ignore.case = TRUE, perl = TRUE)
  parts <- tryCatch(httr2::url_parse(u), error = \(e) NULL)
  scheme <- tolower(.field(parts, "scheme", ""))
  host <- .field(parts, "hostname", "")
  if (scheme %in% c("http", "https", "ftp")) {
    return(if (grepl(".", host, fixed = TRUE)) u else NA_character_)
  }
  if (scheme %in% c("mailto", "javascript", "data", "vbscript")) return(NA_character_)
  if (identical(scheme, "") && grepl("^www\\.[^/]+\\.[^/]+(?:/|$)", u, ignore.case = TRUE, perl = TRUE)) {
    return(.all_urls_absolute(u))
  }
  if (scheme %in% c("", "file")) {
    shown <- if (!is.na(link_text) && is.character(link_text)) {
      gsub("[[:space:]]+", "", link_text)
    } else ""
    looks <- grepl("^(?:https?://|doi:|www\\.)|^[[:alnum:]_-]+(?:\\.[[:alnum:]_-]+)*\\.[a-z]{2,}(?:/|$)",
                   shown, ignore.case = TRUE, perl = TRUE)
    return(if (nzchar(shown) && looks) .all_urls_absolute(shown) else NA_character_)
  }
  u
}

.all_urls_whole_links <- function(rows) {
  n <- nrow(rows)
  if (n == 0L) return(rows)
  url <- as.character(rows$url)
  start <- suppressWarnings(as.integer(rows$start))
  end <- suppressWarnings(as.integer(rows$end))
  where <- paste(rows$paper_id, rows$text_id, sep = "\u001f")
  sent <- ifelse(is.na(rows$text), "", as.character(rows$text))

  valid_s <- !is.na(start)
  at_keys <- paste(where[valid_s], start[valid_s], url[valid_s], sep = "\u001f")
  drop <- rep(FALSE, n)

  for (i in seq_len(n)) {
    if (is.na(start[[i]])) next
    m <- regexpr("^(?:doi:|[a-z][a-z0-9+.-]*://)", url[[i]], ignore.case = TRUE, perl = TRUE)
    if (m <= 0L) next
    sch_len <- attr(m, "match.length")
    sch <- substr(url[[i]], 1L, sch_len)
    rest <- substring(url[[i]], sch_len + 1L)
    cut_u <- paste0(sch, .all_urls_cut(rest))
    if (!identical(cut_u, url[[i]])) {
      k <- paste(where[[i]], start[[i]], cut_u, sep = "\u001f")
      if (k %in% at_keys) drop[[i]] <- TRUE
    }
  }

  placed <- which(!drop & !is.na(start) & !is.na(end))
  if (length(placed) > 1L) {
    ord <- order(as.character(rows$paper_id[placed]), as.character(rows$text_id[placed]), start[placed])
    placed <- placed[ord]
    prev <- NA_integer_
    for (i in placed) {
      piece <- sub("^(?:doi:|[a-z][a-z0-9+.-]*://)", "", url[[i]], ignore.case = TRUE, perl = TRUE)
      if (!is.na(prev) &&
          identical(where[[prev]], where[[i]]) &&
          startsWith(piece, "-") &&
          start[[i]] >= end[[prev]] && start[[i]] <= end[[prev]] + 1L) {
        gap <- if (start[[i]] > end[[prev]]) {
          substr(sent[[i]], end[[prev]] + 1L, start[[i]])
        } else ""
        if (!nzchar(trimws(gap))) {
          url[[prev]] <- paste0(url[[prev]], piece)
          end[[prev]] <- end[[i]]
          drop[[i]] <- TRUE
          next
        }
      }
      prev <- i
    }
  }

  rows$url <- url
  rows$end <- end
  rows[!drop, , drop = FALSE]
}

# A table can have no caption. Its links still belong to the paper, but have
# no position in a sentence. Match table IDs within each paper of a list.
.all_urls_table_rows <- function(paper, links, sentences) {
  if (!nrow(links)) return(data.frame())
  rows <- sentences[rep(NA_integer_, nrow(links)), , drop = FALSE]
  rows$paper_id <- links$paper_id
  rows$section_type <- "table"
  tbls <- paper_table(paper, "table")
  if (nrow(tbls) && "table_id" %in% names(tbls)) {
    idx <- match(
      paste(links$paper_id, links$table_id, sep = "\u001f"),
      paste(tbls$paper_id, tbls$table_id, sep = "\u001f")
    )
    # Keep the existing caption reference when there is one. A captionless
    # table has no sentence ID and still contributes its links.
    for (col in intersect(c("text_id", "section_id", "page_number"), names(tbls))) {
      rows[[col]] <- tbls[[col]][idx]
    }
    valid <- paste(rows$paper_id, rows$text_id, sep = "\u001f") %in%
      paste(sentences$paper_id, sentences$text_id, sep = "\u001f")
    rows$text_id[!valid] <- NA_integer_
    if ("label" %in% names(tbls)) rows$header <- tbls$label[idx]
    sections <- paper_table(paper, "section")
    if (nrow(sections) && "section_id" %in% names(sections) && "section_id" %in% names(rows)) {
      idx <- match(
        paste(rows$paper_id, rows$section_id, sep = "\u001f"),
        paste(sections$paper_id, sections$section_id, sep = "\u001f")
      )
      for (col in intersect(c("header", "section_type"), names(sections))) {
        rows[[col]] <- dplyr::coalesce(sections[[col]][idx], rows[[col]])
      }
    }
  }
  rows$url <- links$url
  rows$link_text <- links$link_text
  rows$start <- links$start
  rows
}

.all_urls_link_rows <- function(paper, sentences, ctx_map, with_furniture = FALSE) {
  links <- tryCatch(paper_table(paper, "url"), error = \(e) data.frame())
  if (!is.data.frame(links) || !nrow(links) || !"href" %in% names(links)) {
    return(data.frame())
  }
  if (!"paper_id" %in% names(links)) links$paper_id <- paper_id(paper)[[1L]]
  if (!"text_id" %in% names(links)) links$text_id <- NA_integer_
  if (!"table_id" %in% names(links)) links$table_id <- NA_integer_
  links$furniture <- if (with_furniture && "where" %in% names(links)) {
    links$where %in% "furniture" & is.na(links$text_id) & is.na(links$table_id)
  } else FALSE
  keep <- !is.na(links$href) & (!is.na(links$text_id) | !is.na(links$table_id) | links$furniture)
  links <- links[keep, , drop = FALSE]
  if (!nrow(links)) return(data.frame())
  if (!"link_text" %in% names(links)) links$link_text <- NA_character_
  if (!"start" %in% names(links)) links$start <- NA_integer_
  if (!"end" %in% names(links)) links$end <- NA_integer_

  keys <- paste(links$paper_id, links$text_id, sep = "\u001f")
  urls <- mapply(.all_urls_link_target, links$href, links$link_text, unname(ctx_map[keys]),
                 SIMPLIFY = TRUE, USE.NAMES = FALSE)
  keep <- !is.na(urls)
  if (!any(keep)) return(data.frame())
  links <- links[keep, c("paper_id", "text_id", "table_id", "link_text", "start", "end", "furniture"), drop = FALSE]
  links$url <- urls[keep]
  other <- is.na(links$text_id)
  cells <- .all_urls_table_rows(paper, links[other & !links$furniture, , drop = FALSE], sentences)
  if (any(links$furniture)) {
    extra <- links[links$furniture, c("paper_id", "text_id", "link_text", "start", "url"), drop = FALSE]
    extra$section_type <- "furniture"
    cells <- dplyr::bind_rows(cells, extra)
  }
  links <- links[!other, , drop = FALSE]
  links$furniture <- NULL
  links$table_id <- NULL
  sent_u <- sentences[!duplicated(paste(sentences$paper_id, sentences$text_id, sep = "\u001f")),
                      , drop = FALSE]
  rows <- dplyr::inner_join(links, sent_u, by = c("paper_id", "text_id"))
  rows <- .all_urls_whole_links(rows)
  # Retain the caption ID for reporting, but a link in a cell and a URL
  # printed independently in the caption are separate occurrences.
  rows$.cell <- rep(FALSE, nrow(rows))
  if (nrow(cells)) {
    cells$.cell <- TRUE
    rows <- dplyr::bind_rows(rows, cells)
  }
  if (!nrow(rows)) return(data.frame())
  rows$text <- rows$url
  rows$source <- "link"
  rows
}

.all_urls_merge <- function(links, found, positions) {
  if (!nrow(links)) return(found)
  if (!nrow(found)) return(links)

  text <- as.character(links$text)
  url <- as.character(links$url)
  shown <- as.character(links$link_text)

  link_keys <- paste(links$paper_id, links$text_id, sep = "\u001f")
  placed <- !links$.cell
  by_sent <- split(which(placed), link_keys[placed])

  keep_found <- logical(nrow(found))
  for (j in seq_len(nrow(found))) {
    written <- as.character(found$text[[j]])
    k <- .all_urls_key(written)
    skey <- paste(found$paper_id[[j]], found$text_id[[j]], sep = "\u001f")
    cand <- by_sent[[skey]]
    same <- NA_integer_
    if (length(cand)) {
      bare <- .all_urls_is_bare_host(written)
      for (i in cand) {
        start <- links$start[[i]]
        if (positions[[j]] >= 0L && !is.na(start)) {
          # A label can be much shorter than its destination.
          end <- links$end[[i]]
          if (is.na(end)) {
            label <- if (is.na(shown[[i]]) || !nzchar(shown[[i]])) url[[i]] else shown[[i]]
            end <- start + nchar(label)
          }
          if (positions[[j]] + nchar(written) <= start || positions[[j]] >= end) next
        }
        lk <- .all_urls_key(url[[i]])
        if (identical(k, lk) ||
            (!is.na(shown[[i]]) && identical(k, .all_urls_key(shown[[i]])) &&
               grepl("^(?:https?://|doi:|www\\.)|^[[:alnum:]_-]+(?:\\.[[:alnum:]_-]+)*\\.[a-z]{2,}(?:/|$)",
                     shown[[i]], ignore.case = TRUE, perl = TRUE))) {
          same <- i
          break
        }
        # A record and its file can both appear in a sentence. Prefer an
        # exact match, using prefix matches only at the same occurrence.
        if (!is.na(same)) next
        if (startsWith(k, lk) ||
            (startsWith(lk, k) && !bare) ||
            (startsWith(k, "-") && endsWith(lk, k))) {
          same <- i
        }
      }
    }
    if (is.na(same)) {
      keep_found[[j]] <- TRUE
    } else if (!is.na(shown[[same]]) && nzchar(shown[[same]]) &&
               (!identical(.all_urls_key(url[[same]]), k) ||
                !identical(.all_urls_key(shown[[same]]), k))) {
      # A longer path under a labelled link (e.g. "Open Science Framework" ->
      # https://osf.io/ beside printed https://osf.io/abcde) is a separate URL,
      # unless the label itself is a prefix of the printed token (glued word).
      if (startsWith(k, paste0(.all_urls_key(url[[same]]), "/")) &&
          !startsWith(k, .all_urls_key(shown[[same]]))) {
        keep_found[[j]] <- TRUE
      } else {
        next
      }
    } else if (nchar(k) > nchar(.all_urls_key(url[[same]]))) {
      text[[same]] <- written
      url[[same]] <- .all_urls_absolute(written)
    } else if (identical(k, .all_urls_key(url[[same]]))) {
      text[[same]] <- written
    }
  }

  links$text <- text
  links$url <- url
  extra <- found[keep_found, , drop = FALSE]
  extra$start <- positions[keep_found]
  extra$start[extra$start < 0L] <- NA_integer_
  dplyr::bind_rows(links, extra)
}

# PDF layouts can place publisher notices and figure permalinks in the same
# sections as prose. Keep links on descriptive words, including supplements.
.all_urls_publication_link <- function(url, shown, sentence, doi, kind, header) {
  if (is.na(sentence)) sentence <- ""
  if (is.na(header)) header <- ""
  key <- .all_urls_key(.all_urls_absolute(url))
  if (grepl("^\\s*(?:reviewed|edited|handled) by\\s*:", sentence, ignore.case = TRUE, perl = TRUE) &&
      grepl("/(?:people|profiles?|editors?|reviewers?)/[^/]+", key, perl = TRUE) &&
      !is.na(shown) && nzchar(trimws(shown)) && !identical(.all_urls_key(shown), key)) {
    return(TRUE)
  }
  if (grepl("^orcid\\.org/\\d{4}-\\d{4}-\\d{4}-\\d{3}[\\dx]$", key, perl = TRUE)) {
    author <- paste0("^(?:author\\s+)?orcid(?:s| ids?)?$|^(?:corresponding authors?|authors?",
                     "(?: affiliations?)?|correspondence(?: to)?)$")
    return(grepl(author, sub(":$", "", trimws(header)), ignore.case = TRUE, perl = TRUE) ||
      (identical(kind, "footnote") && grepl("\\be-?mail\\b|@", sentence, ignore.case = TRUE, perl = TRUE)))
  }
  target <- sub("^(?:dx\\.)?doi\\.org/", "", key, perl = TRUE)
  is_doi <- !identical(target, key) || grepl("^10\\.\\d{4,9}/", target, perl = TRUE)
  history <- paste0("\\b(?:reviewed preprint|preprint posted|sent for review|version of record",
                    "|editorial history of this (?:article|paper))\\b")
  if (is_doi && grepl(history, paste(header, sentence), ignore.case = TRUE, perl = TRUE)) {
    # Publication history can link dates to preprints, reviews and responses.
    if (!is.na(shown) && grepl("^\\d{1,2}\\s+[A-Za-z]+\\s+\\d{4}$", trimws(shown), perl = TRUE)) {
      return(TRUE)
    }
    if (!is.na(doi) && nzchar(doi) && startsWith(target, doi) &&
        (identical(target, doi) || grepl("^\\.\\d+(?:\\.|$)", substring(target, nchar(doi) + 1L), perl = TRUE))) {
      return(TRUE)
    }
  }
  if (!is.na(shown) && nzchar(trimws(shown)) && !identical(.all_urls_key(shown), key) &&
      !grepl("^(?:https?://|www\\.|(?:doi:\\s*)?10\\.\\d{4,9}/)", shown, ignore.case = TRUE, perl = TRUE)) {
    return(FALSE)
  }
  matches <- function(pattern) grepl(pattern, sentence, ignore.case = TRUE, perl = TRUE)
  if (startsWith(key, "creativecommons.org/")) {
    return(!identical(kind, "caption") && matches(paste0(
      "\\b(?:to (?:view|see) a copy of (?:this|the) licen[cs]e",
      "|(?:this|the) (?:article|work|paper) is (?:distributed|licen[cs]ed)",
      "|open[ -]access article|distributed under the terms|licensee)\\b"
    )))
  }
  if (grepl("/(?:reprints|[\\w-]*permissions)\\b", key, perl = TRUE)) {
    return(matches("\\breprints? and permissions?|article reuse guidelines"))
  }
  citation <- paste0("^\\s*(?:citation\\s*:|(?:(?:how to )?cite this (?:article|paper)|please cite as",
                     "|originally published in|the complete bibliographic information|when linking to this article)\\b)")
  notice <- matches(citation)
  if (!is_doi) {
    return(notice || matches("\\barticle reuse guidelines\\b") ||
      (!is.na(doi) && nzchar(doi) && grepl(doi, tolower(sentence), fixed = TRUE) && matches("\\bURL\\s*:")))
  }
  if (is.na(doi) || !nzchar(doi) || !startsWith(target, doi)) return(FALSE)
  suffix <- substring(target, nchar(doi) + 1L)
  if (nzchar(suffix)) {
    return(grepl("^(?:\\.[gt]\\d{3}|/(?:fig|table)-\\d+)$", suffix, perl = TRUE))
  }
  locator <- sub("^(?:doi:\\s*)?(?:https?://)?(?:(?:dx\\.)?doi\\.org/)?", "",
                 tolower(trimws(sentence)), perl = TRUE)
  alone <- identical(sub("[ .]+$", "", locator), target)
  alone || notice || grepl(citation, header, ignore.case = TRUE, perl = TRUE) ||
    matches("\\bpublished (?:by|in|online)\\b|\u00a9") ||
    matches("^\\s*(?:first published|latest published|published, .*papers in press)\\b")
}

.all_urls_article_rows <- function(table, paper, ctx_map) {
  info <- paper_table(paper, "info")
  doi <- if ("doi" %in% names(info)) {
    tolower(trimws(info$doi[match(table$paper_id, info$paper_id)]))
  } else {
    rep(NA_character_, nrow(table))
  }
  kind <- if ("kind" %in% names(table)) as.character(table$kind) else rep("", nrow(table))
  header <- if ("header" %in% names(table)) as.character(table$header) else rep("", nrow(table))
  keys <- paste(table$paper_id, table$text_id, sep = "\u001f")
  remove <- mapply(
    .all_urls_publication_link, dplyr::coalesce(table$url, table$text), table$link_text,
    unname(ctx_map[keys]), doi, kind, header, USE.NAMES = FALSE
  )
  table[!remove, , drop = FALSE]
}

.all_urls_run <- function(paper, scope = "main") {
  tlds <- .all_urls_tlds()
  sentences <- text_search(paper)
  sent_keys <- paste(sentences$paper_id, sentences$text_id, sep = "\u001f")
  uniq_idx <- !duplicated(sent_keys)
  ctx_map <- stats::setNames(as.character(sentences$text[uniq_idx]), sent_keys[uniq_idx])

  found <- extract_urls(paper)
  base_cols <- names(found)
  positions <- integer()
  if (nrow(found)) {
    f_keys <- paste(found$paper_id, found$text_id, sep = "\u001f")
    f_ctx <- unname(ctx_map[f_keys])
    # Repeated matches in a sentence can have different contexts. Only
    # the occurrence inside a DOI, for example, should be left out.
    cursor <- integer(length(ctx_map))
    idx <- match(f_keys, names(ctx_map))
    pos <- rep(-1L, length(f_keys))
    for (i in seq_along(f_keys)) {
      j <- idx[[i]]
      if (is.na(j) || is.na(f_ctx[[i]]) || is.na(found$text[[i]])) next
      at <- regexpr(found$text[[i]], substring(f_ctx[[i]], cursor[[j]] + 1L), fixed = TRUE)[[1L]]
      if (at > 0L) {
        pos[[i]] <- cursor[[j]] + at
        cursor[[j]] <- pos[[i]] + nchar(found$text[[i]]) - 1L
      }
    }
    repaired <- mapply(.all_urls_repair, found$text, f_ctx, at = pos,
                       MoreArgs = list(tlds = tlds),
                       SIMPLIFY = TRUE, USE.NAMES = FALSE)
    keep <- !is.na(repaired)
    found <- found[keep, , drop = FALSE]
    found$text <- repaired[keep]
    positions <- ifelse(pos[keep] > 0L, pos[keep] - 1L, -1L)
  }
  found$source <- rep("text", nrow(found))

  links <- .all_urls_link_rows(paper, sentences, ctx_map, with_furniture = identical(scope, "with_furniture"))
  table <- .all_urls_merge(links, found, positions)

  if (!"url" %in% names(table)) table$url <- rep(NA_character_, nrow(table))
  if (!"link_text" %in% names(table)) table$link_text <- rep(NA_character_, nrow(table))
  if (!"start" %in% names(table)) table$start <- rep(NA_integer_, nrow(table))
  if (nrow(table) && identical(scope, "article")) table <- .all_urls_article_rows(table, paper, ctx_map)

  if (nrow(table)) {
    p_levels <- unique(as.character(sentences$paper_id))
    p_ord <- match(as.character(table$paper_id), p_levels)
    p_ord[is.na(p_ord)] <- length(p_levels) + 1L

    at_pos <- vapply(seq_len(nrow(table)), function(i) {
      st <- suppressWarnings(as.integer(table$start[[i]]))
      if (!is.na(st)) return(st)
      if (is.na(table$text_id[[i]])) return(0L)
      skey <- paste(table$paper_id[[i]], table$text_id[[i]], sep = "\u001f")
      s <- unname(ctx_map[skey])
      if (is.na(s)) return(0L)
      needle <- if (!is.na(table$link_text[[i]]) && nzchar(table$link_text[[i]])) {
        table$link_text[[i]]
      } else {
        table$text[[i]]
      }
      pos <- regexpr(needle, s, fixed = TRUE)[[1L]]
      if (pos > 0L) as.integer(pos) else as.integer(nchar(s) + 1L)
    }, integer(1))

    ord <- order(p_ord, table$text_id, at_pos)
    table <- table[ord, , drop = FALSE]
    rownames(table) <- NULL

    miss_u <- is.na(table$url)
    if (any(miss_u)) {
      table$url[miss_u] <- vapply(table$text[miss_u], .all_urls_absolute,
                                  character(1), USE.NAMES = FALSE)
    }
    table$domain <- vapply(table$url, .all_urls_domain, character(1), USE.NAMES = FALSE)
  } else {
    table$domain <- character(0)
  }

  added <- c("link_text", "url", "domain", "source")
  out_cols <- c(setdiff(base_cols, added), added)
  for (col in setdiff(out_cols, names(table))) {
    table[[col]] <- rep(NA_character_, nrow(table))
  }
  table <- dplyr::as_tibble(table[, out_cols, drop = FALSE])

  summary_table <- dplyr::count(table, paper_id, name = "urls")
  tl <- if (nrow(table)) "info" else "na"

  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    summary_text = .all_urls_summary(nrow(table)),
    report = scroll_table(data.frame(URL = table$url), escape = TRUE)
  )
}
