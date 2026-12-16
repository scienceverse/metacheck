# Word (.docx): citations found in the text by author and year ----
#
# A Word file without citation fields (a reference list typed by hand, or
# rendered by Quarto with a CSL style) has nothing that ties a citation to
# its reference, so every reference counted as never cited (#767). The
# parsed reference list (R/import-docx-refs-fallback.R) gives each
# reference's first author and year; where the text names both, in
# brackets ("(Long & Konkle, 2017; Hortensius et al., 2016)") or as part
# of the sentence ("MacLeod (1991)"), the citation becomes the same
# cross-reference a citation field's text becomes (see `.word_inline()`).

#' Mark the author-year citations of a document's blocks
#'
#' @param blocks the body's blocks (see `.word_blocks()`); paragraphs and
#'   list items are read, headings, tables and captions are not
#' @param refs the references, in the order `.docx_to_bibr12()` numbers
#'   them (`r1`, `r2`, ...): `authors` (first one's `family`) and `year`
#' @returns `blocks`, with each citation wrapped in
#'   `<xref ref-type="bibr" rid="...">`
#' @noRd
.docx_cite_author_year <- function(blocks, refs) {
  family <- vapply(refs, \(r) {
    a <- r$authors
    if (!length(a)) NA_character_ else a[[1]]$family %||% NA_character_
  }, character(1))
  year <- vapply(refs, \(r) as.character(r$year %||% NA_character_), character(1))
  ok <- !is.na(family) & nzchar(family) & !is.na(year) & grepl("^[0-9]{4}[a-z]?$", year)
  if (!any(ok)) return(blocks)
  rid <- paste0("r", which(ok))
  family <- .tei_esc(family[ok])
  year <- year[ok]
  # the name as a whole word; a name with a regular-expression character is
  # taken as it is written
  esc <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  name_re <- paste0("(?<![[:alpha:]])", esc(family), "(?![[:alpha:]])")
  year_re <- paste0("(?<![0-9])", year, "(?![0-9a-z])")

  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    if (identical(b$type, "p") && is.character(b$text)) {
      blocks[[i]]$text <- .docx_cite_text(b$text, rid, name_re, year_re)
    } else if (identical(b$type, "list")) {
      blocks[[i]]$items <- lapply(b$items, \(t) .docx_cite_text(t, rid, name_re, year_re))
    }
  }
  blocks
}

#' Wrap the author-year citations of one text in cross-references
#'
#' A citation in brackets is the text between the brackets, with every
#' reference it names (split at semicolons, so "(A, 2001; B, 2002)" names
#' two); a citation in the sentence is the name, "et al." or a second
#' name, and the year in brackets. A citation inside another match is
#' left to the outer one.
#' @param text a paragraph's text with JATS inline markup
#' @param rid,name_re,year_re one id, name pattern and year pattern per
#'   reference
#' @noRd
.docx_cite_text <- function(text, rid, name_re, year_re) {
  found <- list()
  take <- function(start, end, rids) {
    found[[length(found) + 1L]] <<- data.frame(start = start, end = end, rids = paste(rids, collapse = " "))
  }
  # in brackets: a bracket pair that holds a year
  m <- gregexpr("\\(([^()]*?(?<![0-9])[12][0-9]{3}[a-z]?(?![0-9])[^()]*)\\)", text, perl = TRUE)[[1]]
  if (m[1] != -1) {
    starts <- attr(m, "capture.start")[, 1]
    lens <- attr(m, "capture.length")[, 1]
    for (k in seq_along(starts)) {
      inner <- substr(text, starts[k], starts[k] + lens[k] - 1L)
      rids <- character(0)
      # an entity's semicolon ("Long &amp; Konkle") does not end a piece
      pieces <- strsplit(gsub("&(amp|lt|gt|quot|apos|#[0-9]+);", " ", inner), ";", fixed = TRUE)[[1]]
      for (piece in pieces) {
        hit <- vapply(seq_along(rid), \(j) {
          grepl(name_re[j], piece, perl = TRUE) && grepl(year_re[j], piece, perl = TRUE)
        }, logical(1))
        rids <- c(rids, rid[hit])
      }
      if (length(rids)) take(starts[k], starts[k] + lens[k] - 1L, unique(rids))
    }
  }
  # in the sentence: "Name (2001)", "Name et al. (2001)", "Name and Name (2001)"
  for (j in seq_along(rid)) {
    pat <- paste0(name_re[j], "(?:\\s+et\\s+al\\.?|\\s*,?\\s*(?:&amp;|and)\\s+[^\\s(,;]+)?\\s*\\(",
                  year_re[j], "\\)")
    m <- gregexpr(pat, text, perl = TRUE)[[1]]
    if (m[1] == -1) next
    for (k in seq_along(m)) take(m[k], m[k] + attr(m, "match.length")[k] - 1L, rid[j])
  }
  if (!length(found)) return(text)
  found <- do.call(rbind, found)
  found <- found[order(found$start, -found$end), , drop = FALSE]
  # one match inside or across another: the first and longest stays
  keep <- rep(TRUE, nrow(found))
  last_end <- 0L
  for (k in seq_len(nrow(found))) {
    if (found$start[k] <= last_end) keep[k] <- FALSE else last_end <- found$end[k]
  }
  found <- found[keep, , drop = FALSE]
  out <- character(0)
  pos <- 1L
  for (k in seq_len(nrow(found))) {
    wrapped <- .docx_xref_wrap(text, found$start[k], found$end[k], found$rids[k])
    if (is.null(wrapped)) next
    out <- c(out, substr(text, pos, found$start[k] - 1L), wrapped)
    pos <- found$end[k] + 1L
  }
  paste0(paste(out, collapse = ""), substr(text, pos, nchar(text)))
}

#' Wrap one citation of a text with inline markup in a cross-reference
#'
#' A citation found by its characters can begin or end inside bold or
#' italic text or a link ("<bold>Scale (</bold>Name, 2010)", or a
#' Paperpile link that holds only part of the citation): wrapped as it is,
#' the cross-reference and that element cross, and the paper's XML cannot
#' be read at all (six of 270 Word preprints). A closing tag at the start
#' of the citation, or an opening tag at its end, is left outside it; an
#' element that still crosses it is closed at its edge and opened again on
#' the other side, so no text, formatting or link is lost.
#' @param text a paragraph's text with JATS inline markup
#' @param start,end the citation's first and last character in `text`
#' @param rids the references it cites ("r1 r3")
#' @returns the citation as `<xref>` markup, to take the place of
#'   `substr(text, start, end)`; NULL when it starts or ends inside a tag
#'   (an address with brackets in it) or its markup cannot be put right
#' @noRd
.docx_xref_wrap <- function(text, start, end, rids) {
  inside_tag <- function(upto) {
    s <- substr(text, 1L, upto)
    lt <- regexpr("<[^>]*$", s)
    lt > 0
  }
  if (inside_tag(start - 1L) || inside_tag(end)) return(NULL)
  tag_re <- "<(/?)([A-Za-z][-A-Za-z0-9:]*)(?:\\s[^>]*)?(/?)>"
  # each tag's whole text, name, and whether it opens, closes or stands alone
  tags_of <- function(s) {
    m <- gregexpr(tag_re, s, perl = TRUE)[[1]]
    if (m[1] == -1) return(data.frame(tag = character(0), name = character(0), kind = character(0)))
    tag <- regmatches(s, list(m))[[1]]
    name <- sub(tag_re, "\\2", tag, perl = TRUE)
    kind <- ifelse(startsWith(tag, "</"), "close", ifelse(endsWith(tag, "/>"), "empty", "open"))
    data.frame(tag = tag, name = name, kind = kind)
  }
  # a closing tag at the start, or an opening tag at the end, is left out
  span <- substr(text, start, end)
  lead_out <- trail_out <- ""
  repeat {
    lead <- regmatches(span, regexpr("^</[^>]+>", span))
    trail <- regmatches(span, regexpr("<[A-Za-z][^>]*[^/]>$|<[A-Za-z]>$", span))
    if (!length(lead) && !length(trail)) break
    if (length(lead)) {
      start <- start + nchar(lead)
      lead_out <- paste0(lead_out, lead)
      span <- substr(span, nchar(lead) + 1L, nchar(span))
    }
    if (length(trail)) {
      end <- end - nchar(trail)
      trail_out <- paste0(trail, trail_out)
      span <- substr(span, 1L, nchar(span) - nchar(trail))
    }
  }
  if (!nzchar(trimws(gsub("<[^>]*>", "", span)))) return(NULL)
  # the elements the citation closes (opened before it) and leaves open
  closes <- character(0)
  stack <- data.frame(tag = character(0), name = character(0))
  tg <- tags_of(span)
  for (i in seq_len(nrow(tg))) {
    if (tg$kind[i] == "open") {
      stack <- rbind(stack, tg[i, c("tag", "name")])
    } else if (tg$kind[i] == "close") {
      if (nrow(stack) && stack$name[nrow(stack)] == tg$name[i]) {
        stack <- stack[-nrow(stack), , drop = FALSE]
      } else if (nrow(stack)) {
        return(NULL)
      } else {
        closes <- c(closes, tg$name[i])
      }
    }
  }
  # the elements open where the citation starts, innermost last
  before <- data.frame(tag = character(0), name = character(0))
  pre <- tags_of(substr(text, 1L, start - 1L))
  for (i in seq_len(nrow(pre))) {
    if (pre$kind[i] == "open") {
      before <- rbind(before, pre[i, c("tag", "name")])
    } else if (pre$kind[i] == "close" && nrow(before) && before$name[nrow(before)] == pre$name[i]) {
      before <- before[-nrow(before), , drop = FALSE]
    }
  }
  reopen <- character(0)
  if (length(closes)) {
    n_before <- nrow(before)
    if (length(closes) > n_before) return(NULL)
    outer <- before[seq(n_before, n_before - length(closes) + 1L), , drop = FALSE]
    if (!identical(outer$name, closes)) return(NULL)
    # closed before the cross-reference, opened again inside it
    reopen <- rev(outer$tag)
  }
  close_tags <- function(names) paste(sprintf("</%s>", names), collapse = "")
  paste0(
    lead_out,
    close_tags(closes),
    sprintf("<xref ref-type=\"bibr\" rid=\"%s\">", rids),
    paste(reopen, collapse = ""),
    span,
    close_tags(rev(stack$name)),
    "</xref>",
    paste(stack$tag, collapse = ""),
    trail_out
  )
}
