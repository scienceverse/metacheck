# Headings in a Word file that no heading style marks
#
# An author often makes a heading by hand: a paragraph in the body style, set
# bold or centred, reading "Method". Without these the paper has no sections.
# The rules follow bibr's reader of Word files (bibr/input/heading_cues.py and
# docx_native.py), which uses them for paragraphs that are bold throughout;
# here a centred paragraph counts as well. No model is involved.
#
# `.word_blocks()` (R/import-office.R) marks such a paragraph as a heading
# made by hand (`hand`: "bold" or "centred"); `.word_hand_headings()` then decides, with the
# whole document in view, which of them stay headings.

#' The bold and centred setting of each paragraph or character style
#'
#' A style without a setting of its own takes that of the style it is based
#' on.
#'
#' @param st the w:style nodes (prefixes removed)
#' @returns a list of two named logical vectors (style id -> TRUE/FALSE):
#'   `bold` and `center`
#' @noRd
.word_style_traits <- function(st) {
  if (!length(st)) return(list(bold = logical(0), center = logical(0)))
  ids <- vapply(st, \(s) xml2::xml_attr(s, "w-styleId") %NA% "", "")
  based <- vapply(st, \(s) xml2::xml_attr(.xml_first(s, "./basedOn"), "w-val") %NA% "", "")
  own_bold <- vapply(st, \(s) .word_on(.xml_first(s, "./rPr/b")), NA)
  jc <- vapply(st, \(s) xml2::xml_attr(.xml_first(s, "./pPr/jc"), "w-val") %NA% "", "")
  own_center <- ifelse(nzchar(jc), jc == "center", NA)

  inherit <- function(own) {
    out <- own
    for (i in seq_along(ids)) {
      k <- i
      steps <- 0L
      while (is.na(out[[i]]) && nzchar(based[[k]]) && steps < 20L) {
        k <- match(based[[k]], ids)
        if (is.na(k)) break
        out[[i]] <- own[[k]]
        steps <- steps + 1L
      }
    }
    out[is.na(out)] <- FALSE
    stats::setNames(out, ids)
  }
  list(bold = inherit(own_bold), center = inherit(own_center))
}

#' Whether an on/off setting (w:b) is on: TRUE, FALSE, or NA when absent
#'
#' Word switches a setting off with "0", "false" or "off"; "none" is the
#' value of an underline that is absent. `.word_inline()` had a list of its
#' own without "off", so bold written as w:val="off" was read as bold (I-14).
#' @noRd
.word_on <- function(node) {
  if (inherits(node, "xml_missing")) return(NA)
  !(xml2::xml_attr(node, "w-val") %NA% "true") %in% c("0", "false", "off", "none")
}

#' Whether a paragraph's text is bold throughout, or the paragraph is centred
#'
#' @param p a w:p node (prefixes removed)
#' @param traits see `.word_style_traits()`
#' @returns "centred", "bold", or "" for neither
#' @noRd
.word_bold_or_centred <- function(p, traits) {
  sid <- xml2::xml_attr(.xml_first(p, "./pPr/pStyle"), "w-val") %NA% ""
  style_is <- function(which, id) nzchar(id) && isTRUE(unname(traits[[which]][id]))

  jc <- xml2::xml_attr(.xml_first(p, "./pPr/jc"), "w-val") %NA% ""
  if (if (nzchar(jc)) jc == "center" else style_is("center", sid)) return("centred")

  runs <- .xml_all(p, ".//r[t[normalize-space(.) != '']]")
  if (!length(runs)) return("")
  for (r in runs) {
    bold <- .word_on(.xml_first(r, "./rPr/b"))
    if (is.na(bold)) {
      rs <- xml2::xml_attr(.xml_first(r, "./rPr/rStyle"), "w-val") %NA% ""
      bold <- if (style_is("bold", rs)) TRUE else style_is("bold", sid)
    }
    if (!bold) return("")
  }
  "bold"
}

#' Whether a short text has the shape of a heading
#'
#' At most 20 words and 200 characters, with a letter; not ending in a comma,
#' semicolon or colon (a lead-in such as "Keywords:"); a full stop at the end
#' only when it is at most six words ("2. Methods."); not a caption ("Table 1
#' ...") and not a reference entry (a year in brackets followed by a full stop
#' or comma, a year and volume, a DOI or a web address).
#'
#' @param plain the paragraph's text, without markup
#' @returns logical
#' @noRd
.word_reads_as_heading <- function(plain) {
  plain <- trimws(plain)
  words <- strsplit(plain, "\\s+")[[1]]
  n <- nchar(plain)
  if (!n || n > 200 || length(words) > 20) return(FALSE)
  if (!grepl("[[:alpha:]]", plain)) return(FALSE)
  last <- substr(plain, n, n)
  if (last %in% c(",", ";", ":")) return(FALSE)
  if (last == "." && length(words) > 6) return(FALSE)
  if (grepl(.word_caption_start, plain, ignore.case = TRUE, perl = TRUE)) return(FALSE)
  !grepl(.word_reference_entry, plain, ignore.case = TRUE, perl = TRUE)
}

.word_caption_start <- paste0(
  "^(supplementa(ry|l)\\s+)?(fig(ure)?|table|tabla|tabela|tableau|tabelle|tabel|",
  "figura|abbildung|figuur)(?![[:alpha:]])")

.word_reference_entry <- paste0(
  "\\((1[6-9]|20)\\d{2}[a-z]?(,[^)]{0,30})?\\)\\s*[.,]",
  "|\\b(1[6-9]|20)\\d{2}\\s*;\\s*\\d",
  "|\\b10\\.\\d{4,9}/|https?://|\\bwww\\.")

# Headings a manuscript's body starts with: bold or centred lines above the
# first of them are its title page (title, authors, affiliations)
.word_body_openers <- c(
  "abstract", "summary", "introduction", "background", "keywords", "key words",
  "method", "methods", "significance statement", "public significance statement")

# Labels of the parts of a title page, which stay headings
.word_title_page_labels <- c(
  "affiliations", "author affiliations", "authors and affiliations",
  "author information", "author note", "authors", "corresponding author",
  "correspondence", "highlights", "running head")

#' A heading's text in lower case, without its number and closing mark
#' @noRd
.word_heading_key <- function(text) {
  t <- tolower(.tei_squish(.blk_plain(text)))
  t <- sub("^[0-9]+(\\.[0-9]+)*\\.?\\s*", "", t)
  sub("[.:]+$", "", trimws(t))
}

#' Decide which headings made by hand stay headings
#'
#' With the whole document in view: a bold or centred line above the first
#' "Abstract" or "Introduction" is part of the title page, and is text unless
#' it is a title page's label; the first of them is the title when the
#' document has no paragraph in a title style. Under a line that only names
#' a table or figure ("Table 1"), it is that table's title. After the
#' references heading, a line with a year is a reference. A heading that
#' stays is one level below the last heading with a heading style above it,
#' so that a hand-made heading inside a styled section is its subsection.
#'
#' @param blocks the blocks of `.word_blocks()`
#' @returns the blocks, without the `hand` mark
#' @noRd
.word_hand_headings <- function(blocks) {
  # a paragraph in the title style is the title only at the top of the
  # document: below the first text, or when it names a part ("References"),
  # it is a heading the author set in that style (it was left out as a
  # second title, with the references under it)
  in_body <- FALSE
  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    if (identical(b$type, "title")) {
      if (in_body || !is.na(.blk_heading_kind(b$text))) {
        blocks[[i]] <- .blk_h(b$text, 1L)
        in_body <- TRUE
      }
    } else if (b$type %in% c("h", "p", "list", "table")) {
      in_body <- TRUE
    }
  }

  is_hand <- vapply(blocks, \(b) !is.null(b$hand), TRUE)
  if (!any(is_hand)) return(blocks)

  demote <- function(i) {
    blocks[[i]] <<- .blk_p(blocks[[i]]$text)
    is_hand[[i]] <<- FALSE
  }
  key <- vapply(blocks, \(b) if (b$type %in% c("h", "p")) .word_heading_key(b$text) else "", "")
  has_title <- any(vapply(blocks, \(b) identical(b$type, "title"), TRUE))

  # the title page
  # (also "Abstract" and "Keywords" in the other languages that are known)
  in_other_language <- vapply(seq_along(blocks), \(i) {
    nzchar(key[[i]]) && nchar(key[[i]]) < 60 &&
      .blk_heading_kind(blocks[[i]]$text) %in% c("abstract", "keywords")
  }, TRUE)
  opener <- which(key %in% .word_body_openers | in_other_language)[1]
  first <- which(vapply(blocks, \(b) b$type %in% c("h", "p"), TRUE))[1]
  if (!has_title && isTRUE(is_hand[[first]]) && !isTRUE(opener == first) &&
      !.blk_not_title(.blk_plain(blocks[[first]]$text))) {
    blocks[[first]] <- list(type = "title", text = blocks[[first]]$text)
    is_hand[[first]] <- FALSE
  }
  if (!is.na(opener) && opener > 1L) {
    for (i in which(is_hand & seq_along(blocks) < opener)) {
      if (!key[[i]] %in% .word_title_page_labels) demote(i)
    }
  }

  # a table's or figure's title, and entries of the reference list
  in_refs <- FALSE
  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    if (b$type == "h" && !is_hand[[i]]) in_refs <- identical(.blk_heading_kind(b$text), "references")
    if (!is_hand[[i]]) next
    if (identical(.blk_heading_kind(b$text), "references")) {
      in_refs <- TRUE
      next
    }
    prev <- if (i > 1L && blocks[[i - 1L]]$type == "p") .blk_plain(blocks[[i - 1L]]$text) else ""
    if (grepl(paste0(.word_caption_start, "\\s*S?[0-9]+[a-z]?\\.?\\s*$"), prev, ignore.case = TRUE, perl = TRUE) ||
        (in_refs && grepl("\\b(1[6-9]|20)\\d{2}\\b", .blk_plain(b$text)))) {
      demote(i)
    }
  }

  # levels
  styled <- 0L
  for (i in seq_along(blocks)) {
    if (blocks[[i]]$type != "h") next
    if (is_hand[[i]]) {
      blocks[[i]]$level <- styled + 1L
    } else {
      styled <- blocks[[i]]$level
    }
    blocks[[i]]$hand <- NULL
  }
  blocks
}
