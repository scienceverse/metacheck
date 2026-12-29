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
  k <- tolower(k)
  if (startsWith(k, "www.")) k <- substring(k, 5L)
  sub("/+$", "", k)
}

.all_urls_absolute <- function(u) {
  if (is.na(u) || !nzchar(u)) return(NA_character_)
  u <- .all_urls_strip_trailing(trimws(u))
  if (grepl("^doi:", u, ignore.case = TRUE)) {
    return(paste0("https://doi.org/", trimws(substring(u, 5L), which = "left")))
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

.all_urls_repair <- function(text, sentence, tlds) {
  if (is.na(text) || !nzchar(text)) return(NA_character_)
  sentence <- if (is.na(sentence)) "" else as.character(sentence)
  at <- regexpr(text, sentence, fixed = TRUE)[[1L]]
  before <- if (at > 1L) substr(sentence, 1L, at - 1L) else ""
  if (nzchar(before)) {
    m_pre <- regexpr("[[:alnum:]_.-]*[[:alnum:]_-]$", before, perl = TRUE)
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
  after <- ""
  if (at > 0L) {
    end_pos <- at + nchar(text) - 1L
    # recompute position in sentence using the repaired token
    at2 <- regexpr(text, sentence, fixed = TRUE)[[1L]]
    if (at2 > 0L) end_pos <- at2 + nchar(text) - 1L
    if (end_pos < nchar(sentence)) {
      after <- substr(sentence, end_pos + 1L, end_pos + 1L)
    }
  }
  text <- .all_urls_cut(text)
  if (!nzchar(text)) return(NA_character_)
  if (!.all_urls_is_bare_host(text)) return(text)

  host <- sub(":.*$", "", sub("/+$", "", text))
  if (grepl("^[0-9]{1,3}(?:\\.[0-9]{1,3}){3}$", host, perl = TRUE)) {
    return(NA_character_)
  }
  tld <- tolower(sub("^.*\\.", "", host))
  if (!(tld %in% tlds) || identical(after, "(") || endsWith(before, "/")) {
    return(NA_character_)
  }
  text
}

.all_urls_link_target <- function(href, link_text) {
  if (is.na(href)) return(NA_character_)
  u <- sub("\\.+$", "", gsub("[[:space:]]+", "", as.character(href)))
  if (!nzchar(u)) return(NA_character_)
  parts <- tryCatch(httr2::url_parse(u), error = \(e) NULL)
  scheme <- tolower(.field(parts, "scheme", ""))
  host <- .field(parts, "hostname", "")
  if (scheme %in% c("http", "https", "ftp")) {
    return(if (grepl(".", host, fixed = TRUE)) u else NA_character_)
  }
  if (identical(scheme, "mailto")) return(NA_character_)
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
  rows[!drop, , drop = FALSE]
}

.all_urls_link_rows <- function(paper, sentences) {
  if (!nrow(sentences)) return(data.frame())
  links <- tryCatch(paper_table(paper, "url"), error = \(e) data.frame())
  if (!is.data.frame(links) || !nrow(links) || !all(c("href", "text_id") %in% names(links))) {
    return(data.frame())
  }
  if (!"paper_id" %in% names(links)) links$paper_id <- paper_id(paper)[[1L]]
  # bibr 12.5+/13.0 records links printed inside table cells with text_id = NA
  # and table_id set; resolve them to their table's caption text_id so they are
  # kept rather than silently dropped. `from_table` keeps the table of such a
  # link, so that .all_urls_merge() can tell it is the URL that text_search()
  # found in a row of that table, and move it there.
  links$from_table <- rep(NA_integer_, nrow(links))
  if ("table_id" %in% names(links) && any(is.na(links$text_id) & !is.na(links$table_id))) {
    tbls <- tryCatch(paper_table(paper, "table", c("paper_id", "table_id", "text_id")),
                     error = \(e) data.frame())
    if (is.data.frame(tbls) && nrow(tbls) &&
        all(c("paper_id", "table_id", "text_id") %in% names(tbls))) {
      tkey <- paste(tbls$paper_id, tbls$table_id, sep = "\u001f")
      lkey <- paste(links$paper_id, links$table_id, sep = "\u001f")
      fill <- is.na(links$text_id) & !is.na(links$table_id)
      m <- match(lkey[fill], tkey)
      resolved <- tbls$text_id[m]
      ok_res <- !is.na(resolved)
      if (any(ok_res)) {
        links$text_id[which(fill)[ok_res]] <- resolved[ok_res]
        links$from_table[which(fill)[ok_res]] <- as.integer(links$table_id[which(fill)[ok_res]])
      }
    }
  }
  links <- links[!is.na(links$href) & !is.na(links$text_id), , drop = FALSE]
  if (!nrow(links)) return(data.frame())
  if (!"link_text" %in% names(links)) links$link_text <- NA_character_
  if (!"start" %in% names(links)) links$start <- NA_integer_
  if (!"end" %in% names(links)) links$end <- NA_integer_

  urls <- mapply(.all_urls_link_target, links$href, links$link_text,
                 SIMPLIFY = TRUE, USE.NAMES = FALSE)
  keep <- !is.na(urls)
  if (!any(keep)) return(data.frame())
  links <- links[keep, c("paper_id", "text_id", "link_text", "start", "end", "from_table"), drop = FALSE]
  links$url <- urls[keep]

  sent_u <- sentences[!duplicated(paste(sentences$paper_id, sentences$text_id, sep = "\u001f")),
                      , drop = FALSE]
  rows <- dplyr::inner_join(links, sent_u, by = c("paper_id", "text_id"))
  if (!nrow(rows)) return(data.frame())
  rows <- .all_urls_whole_links(rows)
  rows$end <- NULL
  rows$text <- rows$url
  rows$source <- "link"
  rows
}

.all_urls_merge <- function(links, found) {
  if (!nrow(links)) return(found)
  if (!nrow(found)) return(links)

  text <- as.character(links$text)
  url <- as.character(links$url)
  shown <- as.character(links$link_text)

  link_keys <- paste(links$paper_id, links$text_id, sep = "\u001f")
  by_sent <- split(seq_len(nrow(links)), link_keys)
  # links from table cells, by table: a URL found in a row of a table is
  # compared with the links of that table, which stand at its caption. The
  # link that matches is moved to that row, once (`moved`): the same URL in
  # another row of the table is a link of its own
  moved <- logical(nrow(links))
  place_cols <- setdiff(intersect(names(found), names(links)),
                        c("text", "url", "link_text", "start", "source"))
  in_table <- if ("from_table" %in% names(links)) which(!is.na(links$from_table)) else integer(0)
  by_table <- split(in_table, paste(links$paper_id[in_table], links$from_table[in_table], sep = "\u001f"))
  found_table <- if ("table_id" %in% names(found)) found$table_id else rep(NA_integer_, nrow(found))

  keep_found <- logical(nrow(found))
  for (j in seq_len(nrow(found))) {
    written <- as.character(found$text[[j]])
    k <- .all_urls_key(written)
    skey <- paste(found$paper_id[[j]], found$text_id[[j]], sep = "\u001f")
    cand <- by_sent[[skey]]
    in_row <- length(cand)
    if (!is.na(found_table[[j]])) {
      at_caption <- by_table[[paste(found$paper_id[[j]], found_table[[j]], sep = "\u001f")]]
      cand <- c(cand, at_caption[!moved[at_caption]])
    }
    same <- NA_integer_
    if (length(cand)) {
      bare <- .all_urls_is_bare_host(written)
      for (i in cand) {
        lk <- .all_urls_key(url[[i]])
        if (identical(k, lk) ||
            startsWith(k, lk) ||
            (startsWith(lk, k) && !bare) ||
            (startsWith(k, "-") && endsWith(lk, k))) {
          same <- i
          break
        }
      }
    }
    if (!is.na(same) && match(same, cand) > in_row) {
      for (col in place_cols) links[[col]][[same]] <- found[[col]][[j]]
      moved[[same]] <- TRUE
    }
    if (is.na(same)) {
      keep_found[[j]] <- TRUE
    } else if (!is.na(shown[[same]]) && nzchar(shown[[same]]) && !identical(.all_urls_key(shown[[same]]), k)) {
      next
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
  dplyr::bind_rows(links, extra)
}

.all_urls_run <- function(paper) {
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  tlds <- .all_urls_tlds()
  sentences <- text_search(paper)
  sent_keys <- paste(sentences$paper_id, sentences$text_id, sep = "\u001f")
  uniq_idx <- !duplicated(sent_keys)
  ctx_map <- stats::setNames(as.character(sentences$text[uniq_idx]), sent_keys[uniq_idx])

  found <- extract_urls(paper)
  base_cols <- names(found)
  if (nrow(found)) {
    f_keys <- paste(found$paper_id, found$text_id, sep = "\u001f")
    f_ctx <- unname(ctx_map[f_keys])
    repaired <- mapply(.all_urls_repair, found$text, f_ctx,
                       MoreArgs = list(tlds = tlds),
                       SIMPLIFY = TRUE, USE.NAMES = FALSE)
    keep <- !is.na(repaired)
    found <- found[keep, , drop = FALSE]
    found$text <- repaired[keep]
  }
  found$source <- rep("text", nrow(found))

  links <- .all_urls_link_rows(paper, sentences)
  table <- .all_urls_merge(links, found)

  if (!"url" %in% names(table)) table$url <- rep(NA_character_, nrow(table))
  if (!"link_text" %in% names(table)) table$link_text <- rep(NA_character_, nrow(table))
  if (!"start" %in% names(table)) table$start <- rep(NA_integer_, nrow(table))

  if (nrow(table)) {
    p_levels <- unique(as.character(sentences$paper_id))
    p_ord <- match(as.character(table$paper_id), p_levels)
    p_ord[is.na(p_ord)] <- length(p_levels) + 1L

    at_pos <- vapply(seq_len(nrow(table)), function(i) {
      st <- suppressWarnings(as.integer(table$start[[i]]))
      if (!is.na(st)) return(st)
      skey <- paste(table$paper_id[[i]], table$text_id[[i]], sep = "\u001f")
      s <- ctx_map[[skey]]
      if (is.null(s) || is.na(s)) return(0L)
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
    traffic_light = tl
  )
}
