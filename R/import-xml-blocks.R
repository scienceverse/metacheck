# Publisher XML: formats without JATS's structure ----
#
# Many XML formats hold an article without marking its parts the way JATS
# does: word processors (Word, OpenDocument), DocBook, Acrobat's "Save as
# XML", web pages, typesetting exports, the output of PDF and OCR tools, and
# journals' own formats. Each reader for such a format turns the file into a
# list of blocks (headings with their level, paragraphs, lists, tables,
# figures, notes, references) and the article's metadata; `.jats_from_blocks()`
# writes these as JATS, and the paper is read from that JATS as any JATS file
# is (see R/import-jats.R). Headings that name the abstract, the keywords or
# the references are recognised here, in every language the readers met
# (English, Spanish, Portuguese, French, German, Dutch, Italian).

#' Search a document that has no namespaces
#'
#' `.xml_first()` and `.xml_all()` collect the document's
#' namespaces before every search, by walking through the whole document. A
#' reader does tens of thousands of searches, so a Word file with many
#' elements took minutes. A document read by `.xml_read_plain()` has no
#' namespaces, and a search path without prefixes does not use them, so these
#' give the same result without the walk.
#'
#' @param x a node or set of nodes
#' @param xpath the search path, without prefixes
#' @returns as `.xml_first()` and `.xml_all()`
#' @noRd
.xml_first <- function(x, xpath) xml2::xml_find_first(x, xpath, ns = .xml_no_ns)

#' @rdname dot-xml_first
#' @noRd
.xml_all <- function(x, xpath) xml2::xml_find_all(x, xpath, ns = .xml_no_ns)

.xml_no_ns <- structure(character(0), names = character(0), class = "xml_namespace")

#' The text of the first node a search path finds, spaces tidied; "" when absent
#'
#' Every reader had a copy of this (`.xml_text1()`, `.xml_text1()`, and a local
#' `m1()` in four readers); they are one function now (I-14).
#'
#' @param node a node; NULL or a missing node gives ""
#' @param xpath the search path, without prefixes; "." is the node itself
#' @returns a string
#' @noRd
.xml_text1 <- function(node, xpath = ".") {
  if (is.null(node) || inherits(node, "xml_missing")) return("")
  n <- .xml_first(node, xpath)
  if (inherits(n, "xml_missing")) "" else .tei_squish(xml2::xml_text(n))
}

#' A text inside an element, escaped; "" for an empty text
#'
#' The readers of Elsevier, Wiley and plain XML each had this as a local
#' `wrap()`; they are one function now (I-14).
#'
#' @param tag the element's name
#' @param x the text
#' @returns a string
#' @noRd
.xml_wrap <- function(tag, x) if (nzchar(x)) sprintf("<%s>%s</%s>", tag, .tei_esc(x), tag) else ""

#' An XML file as UTF-8 text, with namespace prefixes removed
#'
#' Reads a file in any encoding (UTF-8, UTF-16 with its byte order mark, or
#' the encoding the XML declaration names), removes namespace declarations and
#' the prefixes of element and attribute names (w:p -> p, text:h -> h,
#' xlink:href -> xlink-href), and parses it, recovering from the errors
#' hand-made formats contain.
#'
#' @param path path to the XML file
#' @param txt the file's text instead of the path
#' @returns an xml2 document
#' @noRd
.xml_read_plain <- function(path, txt = NULL) {
  if (is.null(txt)) txt <- .xml_text_utf8(path)
  # undeclared HTML entities (&nbsp;) as characters
  ents <- c(nbsp = 160, ndash = 8211, mdash = 8212, hellip = 8230, lsquo = 8216,
            rsquo = 8217, ldquo = 8220, rdquo = 8221, middot = 183, copy = 169,
            reg = 174, deg = 176, plusmn = 177, times = 215, laquo = 171, raquo = 187,
            shy = 173, eacute = 233, aacute = 225, iacute = 237, oacute = 243,
            uacute = 250, ntilde = 241, ccedil = 231, atilde = 227, otilde = 245,
            agrave = 224, egrave = 232, uuml = 252, ouml = 246, auml = 228)
  for (e in names(ents)) {
    txt <- gsub(paste0("&", e, ";"), paste0("&#", ents[[e]], ";"), txt, fixed = TRUE)
  }
  # control characters XML does not allow (typesetting exports keep them)
  txt <- gsub("[\\x01-\\x08\\x0B\\x0C\\x0E-\\x1F]", "", txt, perl = TRUE)
  txt <- gsub("&#(x0*[0-8bcef]|x0*1[0-9a-f]|0*[0-8]|0*1[1-24-9]|0*2[0-9]|0*3[01]);", "", txt,
              perl = TRUE, ignore.case = TRUE)
  txt <- sub("^\\s*<\\?xml[^>]*\\?>", "", txt, perl = TRUE)
  txt <- gsub("\\sxmlns(:[A-Za-z0-9_.-]+)?\\s*=\\s*(\"[^\"]*\"|'[^']*')", "", txt, perl = TRUE)
  txt <- gsub("<(/?)[A-Za-z0-9_.-]+:([A-Za-z0-9_.-]+)", "<\\1\\2", txt, perl = TRUE)
  # one prefixed attribute per tag at a time: repeat until none is left
  for (i in 1:100) {
    # (a tag, not a comment or declaration; a "?" in a link before the
    # attribute does not end the tag)
    new <- gsub("(<[A-Za-z][^<>]*?)\\s([A-Za-z0-9_.-]+):([A-Za-z0-9_.-]+)\\s*=", "\\1 \\2-\\3=",
                txt, perl = TRUE)
    if (identical(new, txt)) break
    txt <- new
  }
  xml <- tryCatch(xml2::read_xml(txt, options = c("RECOVER", "NOERROR", "NOWARNING", "HUGE", "NOBLANKS")),
                  error = function(e) NULL)
  if (!is.null(xml)) return(xml)
  .xml_parse_lenient(txt)
}

#' Parse broken XML with the HTML parser
#'
#' xml2 stops at the first error of a file the XML parser gives up on (an
#' end tag that does not match, an attribute without quotes); the HTML parser
#' reads on. It treats some names as a web page's (it moves `<title>` and
#' `<body>`, closes a `<p>` before a list): those are renamed before parsing
#' and back after. Element names come out in lower case.
#'
#' @param txt the document's text
#' @returns an xml2 document (its root is the file's first element; several
#'   top elements are put under `<document>`)
#' @noRd
.xml_parse_lenient <- function(txt) {
  special <- c("html", "head", "body", "title", "p", "meta", "link", "base", "style", "script",
               "caption", "label", "object", "source", "map", "form", "select", "option",
               "button", "input", "frame", "iframe", "noscript", "template", "col", "colgroup",
               "address", "list", "li", "dd", "dt", "a", "font", "center")
  pat <- paste0("<(/?)(", paste(special, collapse = "|"), ")(?=[\\s/>])")
  txt <- gsub(pat, "<\\1xprot-\\2", txt, perl = TRUE, ignore.case = TRUE)
  html <- xml2::read_html(txt, options = c("RECOVER", "NOERROR", "NOWARNING", "HUGE", "NOBLANKS"))
  for (n in .xml_all(html, "//*[starts-with(local-name(), 'xprot-')]")) {
    xml2::xml_set_name(n, sub("^xprot-", "", xml2::xml_name(n)))
  }
  top <- .xml_all(html, "/html/body/*")
  if (!length(top)) stop("the file could not be parsed as XML", call. = FALSE)
  if (length(top) == 1) return(xml2::xml_new_root(top[[1]]))
  doc <- xml2::xml_new_root("document")
  for (t in top) xml2::xml_add_child(doc, t)
  doc
}

#' A text file's content as UTF-8, whatever its encoding
#' @noRd
.xml_text_utf8 <- function(path) {
  raw <- readBin(path, "raw", file.size(path))
  if (length(raw) >= 2 && ((raw[1] == as.raw(0xff) && raw[2] == as.raw(0xfe)) ||
                           (raw[1] == as.raw(0xfe) && raw[2] == as.raw(0xff)))) {
    enc <- if (raw[1] == as.raw(0xff)) "UTF-16LE" else "UTF-16BE"
    txt <- iconv(list(raw[-(1:2)]), enc, "UTF-8")
  } else {
    if (length(raw) >= 3 && all(raw[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) raw <- raw[-(1:3)]
    raw <- raw[raw != as.raw(0)]
    txt <- rawToChar(raw)
    decl <- regmatches(txt, regexpr("^\\s*<\\?xml[^>]*encoding\\s*=\\s*[\"']([^\"']+)", txt, useBytes = TRUE))
    enc <- if (length(decl)) toupper(sub("^.*[\"']", "", decl)) else "UTF-8"
    if (enc %in% c("UTF-8", "UTF8", "US-ASCII", "ASCII")) {
      Encoding(txt) <- "UTF-8"
      # a file that says UTF-8 and is not: read it as Windows-1252
      if (!validUTF8(txt)) txt <- iconv(txt, "WINDOWS-1252", "UTF-8", sub = "?")
    } else {
      txt <- iconv(txt, enc, "UTF-8", sub = "?")
    }
  }
  if (is.na(txt)) stop("the file's text could not be read in any encoding", call. = FALSE)
  txt
}

#' An element's content as JATS inline markup
#'
#' Text is kept; elements named in `rules` become JATS's italic, bold,
#' superscript, subscript and links; elements in `rules$skip` are left out,
#' those in `rules$space` stand for a space (a line break); any other element
#' gives its own content.
#'
#' @param node an xml2 node
#' @param rules a list of lower-case local element names: `italic`, `bold`,
#'   `sup`, `sub`, `link` (with `href`, a function of the node giving the
#'   address), `skip`, `space`
#' @returns a character string of JATS inline markup
#' @noRd
.blk_inline <- function(node, rules) {
  out <- character(0)
  for (ch in xml2::xml_contents(node)) {
    type <- xml2::xml_type(ch)
    if (type %in% c("text", "cdata")) {
      out <- c(out, .tei_esc(xml2::xml_text(ch)))
      next
    }
    if (type != "element") next
    nm <- tolower(sub("^.*:", "", xml2::xml_name(ch)))
    if (nm %in% rules$skip) next
    if (nm %in% rules$space) {
      out <- c(out, " ", .blk_inline(ch, rules), " ")
      next
    }
    inner <- .blk_inline(ch, rules)
    piece <- if (nm %in% rules$italic) {
      paste0("<italic>", inner, "</italic>")
    } else if (nm %in% rules$bold) {
      paste0("<bold>", inner, "</bold>")
    } else if (nm %in% rules$sup) {
      paste0("<sup>", inner, "</sup>")
    } else if (nm %in% rules$sub) {
      paste0("<sub>", inner, "</sub>")
    } else if (nm %in% rules$link && !is.null(rules$href)) {
      href <- rules$href(ch)
      if (length(href) == 1 && !is.na(href) && grepl("^(https?|ftp)://|^www\\.|^10\\.[0-9]{4,}/", href)) {
        sprintf("<ext-link href=\"%s\">%s</ext-link>", .tei_attr(href), inner)
      } else inner
    } else inner
    out <- c(out, piece)
  }
  paste(out, collapse = "")
}

#' Plain text of a piece of JATS inline markup
#' @noRd
.blk_plain <- function(markup) {
  x <- gsub("<[^>]+>", "", markup)
  x <- gsub("&lt;", "<", gsub("&gt;", ">", x, fixed = TRUE), fixed = TRUE)
  .tei_squish(gsub("&amp;", "&", x, fixed = TRUE))
}

# Block constructors: a heading, a paragraph, a list, a table, a figure, a
# footnote, a reference. `text` is JATS inline markup.
.blk_h <- function(text, level = 1L) list(type = "h", text = text, level = as.integer(level))
.blk_p <- function(text) list(type = "p", text = text)
.blk_list <- function(items, ordered = FALSE) list(type = "list", items = items, ordered = ordered)
.blk_table <- function(rows, caption = "", head_rows = 0L) {
  list(type = "table", rows = rows, caption = caption, head_rows = as.integer(head_rows))
}
.blk_fig <- function(caption) list(type = "fig", caption = caption)
.blk_note <- function(text, label = "") list(type = "note", text = text, label = label)
.blk_ref <- function(text) list(type = "ref", text = text)

# Headings that name a part of an article, in the languages met
.blk_heading_words <- list(
  abstract = "^(abstract|summary|resumen|resumo|r[e\u00e9]sum[e\u00e9]|zusammenfassung|samenvatting|riassunto|sommario|sintesi|abstrak|abstraksi|ringkasan|intisari|[o\u00f6]zet|streszczenie|abstrakt|tiivistelm[a\u00e4]|sammanfattning|sammendrag|\u0430\u043d\u043d\u043e\u0442\u0430\u0446\u0438\u044f|\u6458\u8981)$",
  keywords = "^(key ?words|keywords|palabras clave|palavras[- ]chave|mots[- ]cl[e\u00e9]s|schl[u\u00fc]sselw[o\u00f6]rter|trefwoorden|parole chiave|descriptores|descritores|kata kunci|anahtar (kelimeler|s[o\u00f6]zc[u\u00fc]kler)|s[l\u0142]owa kluczowe|nyckelord|\u043a\u043b\u044e\u0447\u0435\u0432\u044b\u0435 \u0441\u043b\u043e\u0432\u0430|\u5173\u952e\u8bcd)$",
  references = paste0("^(references?|reference list|bibliography|literature cited|works cited|cited literature|literature|referencias( bibliogr[a\u00e1]ficas)?|refer[e\u00ea]ncias( bibliogr[a\u00e1]ficas)?|bibliograf[i\u00ed]a|bibliografia|r[e\u00e9]f[e\u00e9]rences( bibliographiques)?|literatur(verzeichnis)?|literatuur|riferimenti bibliografici|",
    # further forms in English, and the heading in other languages
    "references cited|cited references|list of references|references and notes|",
    "bibliographie|quellen(verzeichnis)?|referenzen|referenties|literatuurlijst|riferimenti|",
    "daftar pustaka|daftar rujukan|daftar referensi|referensi|kepustakaan|pustaka|rujukan|",
    "kaynak[c\u00e7]a|kaynaklar|literatura|seznam literatury|bibliografie|referin[t\u021b]e|",
    "referenser|referanser|referencer|litteratur|l[a\u00e4]hteet|irodalom|hivatkoz[a\u00e1]sok|",
    "\u0431\u0438\u0431\u043b\u0438\u043e\u0433\u0440\u0430\u0444\u0438\u044f|(\u0441\u043f\u0438\u0441\u043e\u043a )?\u043b\u0438\u0442\u0435\u0440\u0430\u0442\u0443\u0440[\u0430\u044b]|",
    "\u53c2\u8003\u6587\u732e|\u53c3\u8003\u6587\u737b|\u5f15\u7528\u6587\u732e|\ucc38 ?\uace0 ?\ubb38 ?\ud5cc|\u0627\u0644\u0645\u0631\u0627\u062c\u0639|\u0645\u0646\u0627\u0628\u0639)$")
)

#' What a heading names: "abstract", "keywords", "references", or NA
#' @noRd
.blk_heading_kind <- function(text) {
  t <- tolower(.blk_plain(text))
  t <- .tei_squish(gsub("^[0-9ivx.]+\\s+|[[:punct:]]+$|^[[:punct:]]+", "", t))
  for (k in names(.blk_heading_words)) if (grepl(.blk_heading_words[[k]], t)) return(k)
  NA_character_
}

#' Whether an entry under the references heading looks like a reference
#'
#' A reference has a year (1600 to 2099), "n.d.", "in press" or
#' "forthcoming", or a DOI; a figure or table caption, an appendix's or
#' supplement's label, does not count even with a year in it. Used to end a
#' reference list at its last such entry: what follows it under the same
#' heading (figure captions, a table, the authors' statements) is not part
#' of the list (`.blk_reference_list_end()`).
#' @param text entries, as markup
#' @returns one TRUE or FALSE per entry
#' @noRd
.blk_is_reference_entry <- function(text) {
  plain <- .blk_plain(text)
  caption <- grepl(paste0(
    "^\\s*(fig(ure)?s?|figura|abbildung|figuur|gr[a\u00e1]fico|table|tabla|tabela|tableau|tabelle|tabel|",
    "appendix|anhang|ap[e\u00e9]ndice|annexe?|supplementary|supplemental)\\b\\.?\\s*[A-Z0-9]"),
    plain, ignore.case = TRUE, perl = TRUE)
  signal <- grepl(paste0(
    "(?<![0-9])(1[6-9]|20)[0-9]{2}[a-z]?(?![0-9])|\\bn\\.\\s?d\\.|\\bin press\\b|\\bforthcoming\\b|",
    "\\b10\\.[0-9]{4,9}/"), plain, ignore.case = TRUE, perl = TRUE)
  signal & !caption
}

#' Where a reference list ends
#'
#' At its last entry that looks like a reference
#' (`.blk_is_reference_entry()`), and past it for each next entry that is
#' shaped like a reference (`.blk_reference_shaped()`): software and web
#' pages are often cited without a year (on 270 Word preprints, a numbered
#' list ended in three such references).
#' @param entries a list with one character vector of entries per block
#' @returns the position in `entries`, or 0 when no entry looks like one
#' @noRd
.blk_reference_list_end <- function(entries) {
  is_ref <- vapply(entries, \(e) length(e) > 0 && any(.blk_is_reference_entry(e)), logical(1))
  if (!any(is_ref)) return(0L)
  end <- max(which(is_ref))
  while (end < length(entries)) {
    e <- .blk_plain(entries[[end + 1L]])
    e <- e[nzchar(trimws(e))]
    if (!length(e) || !.blk_reference_shaped(e[1])) break
    end <- end + 1L
  }
  end
}

#' Whether an entry without a year is shaped like a reference
#'
#' Its parts are separated by full stops inside the line ("Chang W, et al.
#' shiny: Web Application Framework for R. R package documentation.
#' Available from: ..."): two or more, or one with a part in brackets. A
#' sentence of prose has its full stop at the end; a caption or a note
#' ("Table 1.", "Note.") is not a reference.
#' @param text one entry, as plain text
#' @noRd
.blk_reference_shaped <- function(text) {
  label <- grepl(paste0(
    "^\\s*(fig(ure)?s?|figura|abbildung|figuur|gr[a\u00e1]fico|table|tabla|tabela|tableau|tabelle|tabel|",
    "appendix|anhang|ap[e\u00e9]ndice|annexe?|supplementary|supplemental|notes?|source)\\b"),
    text, ignore.case = TRUE, perl = TRUE)
  # full stops followed by more text, not those of initials ("J. B.") or "et al."
  stops <- lengths(regmatches(text, gregexpr("(?<!\\b[[:upper:]])(?<!\\bal)\\.\\s+\\S", text, perl = TRUE)))
  brackets <- grepl("\\([^)]+\\)|\\[[^]]+\\]", text, perl = TRUE)
  !label & (stops >= 2 | (stops >= 1 & brackets))
}

#' Whether a line cannot be an article's title: a section's name, an article
#' type, a table or figure caption, or a line of the journal's details
#' @noRd
.blk_not_title <- function(text) {
  t <- tolower(.tei_squish(gsub("[[:punct:]]+$", "", text)))
  if (!is.na(.blk_heading_kind(t))) return(TRUE)
  sections <- paste0(
    "^([0-9ivx.]+\\s+)?(introduc(tion|ci\u00F3n|cion|\u00E3o|ao|tie)|einleitung|background|antecedentes|",
    "methods?|methodology|materials? and methods|metodolog\u00EDa|metodologia|m\u00E9todos?|metodos?|",
    "results?|resultados|discussion|discusi\u00F3n|discusion|discuss\u00E3o|conclusions?|conclusiones|",
    "conclus\u00F5es|conclusoes|acknowledge?ments?|agradecimientos|agradecimentos)$")
  types <- paste0(
    "^(original (research )?(article|paper)|research (article|paper)|review( article)?|",
    "art[i\u00ED]culo (original|de (investigaci[o\u00F3]n|revisi[o\u00F3]n))|artigo (original|de revis[a\u00E3]o)|",
    "editorial|short communication|case report|letter|commentary|ensayo|ensaio)$")
  caption <- "^(table|tabla|tabel|tabela|tableau|figure|figura|fig\\.?|gr[a\u00E1]fico|chart)\\s*[0-9]"
  journal <- "\\b(issn|e-issn|doi|vol\\.?|volume|n\u00BA|issue)\\b|^(https?://|www\\.)|^[0-9]"
  # a short line that starts with an article type ("Research Article Open
  # access", a template's "Type of the Paper (Article, Review...)")
  # (only labels no title starts with: not "review" or "letter")
  type_start <- nchar(t) < 60 && grepl(paste0(
    "^(type of (the )?paper|original (research )?(article|paper)|research (article|paper)|",
    "short communication|case report|art[i\u00ED]culo original|artigo original)\\b"), t)
  grepl(sections, t) || grepl(types, t) || type_start || grepl(caption, t) || grepl(journal, t)
}

# A paragraph that starts with a part's name: "Abstract: ...", "Keywords: ..."
.blk_lead <- "^\\s*(<[^>]+>)*\\s*(%s)\\s*(</[^>]+>)*\\s*[:.\u2014\u2013-]\\s*"

#' Write blocks and metadata as a JATS article
#'
#' @param blocks a list of blocks (see `.blk_h()` and the others)
#' @param meta a list: `title`, `subtitle`, `authors` (a list of lists with
#'   `given`, `family`, `literal`, `email`, `orcid`, `affs`), `abstract`
#'   (paragraphs as markup), `keywords`, `doi`, `journal`, `issn`,
#'   `publisher`, `volume`, `issue`, `fpage`, `lpage`, `date` (ISO 8601),
#'   `language`, `license_url`, `article_type`, `refs` (references as markup),
#'   `extra_refs` (`<ref>` elements already built, e.g. from a citation
#'   manager's structured fields, spliced into `<ref-list>` as given),
#'   `extra_meta` (raw XML spliced into `<article-meta>` as given),
#'   `version` (the format, for the producer's version)
#' @returns the JATS article as a string
#' @noRd
.jats_from_blocks <- function(blocks, meta = list()) {
  esc <- .tei_esc
  get <- function(x) { v <- meta[[x]]; if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1]) }
  wrap <- .xml_wrap
  abstract <- meta$abstract %||% character(0)
  keywords <- meta$keywords %||% character(0)
  refs <- meta$refs %||% character(0)
  notes <- character(0)
  title <- meta$title_markup %||% esc(get("title"))

  # a paragraph that is only a part's name is that part's heading (text from
  # PDF and OCR tools has no headings)
  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    if (b$type == "p" && nchar(.blk_plain(b$text)) < 60 && !is.na(.blk_heading_kind(b$text))) {
      blocks[[i]] <- .blk_h(b$text, 1L)
    }
  }
  # also when it is an item of a list (a heading numbered by the list:
  # "6. References"): the list is divided there
  is_part <- function(x) nchar(.blk_plain(x)) < 60 && !is.na(.blk_heading_kind(x))
  divided <- list()
  for (b in blocks) {
    items <- if (b$type == "list") unlist(b$items) else character(0)
    part <- vapply(items, is_part, TRUE, USE.NAMES = FALSE)
    if (!any(part)) {
      divided <- c(divided, list(b))
      next
    }
    run <- cumsum(part)
    for (r in unique(run)) {
      these <- items[run == r]
      if (r > 0) {
        divided <- c(divided, list(.blk_h(these[1], 1L)))
        these <- these[-1]
      }
      if (length(these)) {
        rest <- b
        rest$items <- as.list(these)
        divided <- c(divided, list(rest))
      }
    }
  }
  blocks <- divided
  has_year <- function(x) grepl("(^|[^0-9])(1[6-9]|20)[0-9]{2}([^0-9]|$)", .blk_plain(x))
  # the entries of a reference list set as a table (a number in the first
  # column, the reference in the next), when most rows have a year
  table_refs <- function(b) {
    rows <- vapply(b$rows, \(r) {
      r <- unlist(r)
      if (length(r) > 1 && grepl("^[[(]?[0-9]{0,3}[])]?[.]?$", trimws(.blk_plain(r[1])))) r <- r[-1]
      .tei_squish(paste(r, collapse = " "))
    }, character(1))
    rows <- rows[nzchar(.blk_plain(rows))]
    if (length(rows) && mean(vapply(rows, has_year, TRUE)) >= 0.5) rows else character(0)
  }

  # the abstract, keywords and references, by their headings ----
  keep <- rep(TRUE, length(blocks))
  entries <- vector("list", length(blocks))
  i <- 1L
  while (i <= length(blocks)) {
    b <- blocks[[i]]
    kind <- if (b$type == "h") .blk_heading_kind(b$text) else NA_character_
    if (!is.na(kind)) {
      j <- i + 1L
      got <- character(0)
      taken <- i
      in_sub <- FALSE
      # an abstract ends at the next heading of any level: in a Word file
      # made by Quarto or Pandoc the abstract's heading is level 1 and the
      # sections' are level 2, and the whole paper was read as its abstract
      ends <- function(j) {
        blocks[[j]]$type == "h" && (kind == "abstract" || blocks[[j]]$level <= b$level)
      }
      # a reference list divided under subheadings ("Journals", "Books"):
      # no entry stands under the list's own heading, and most paragraphs
      # under the next heading have a year
      subdivided <- function(j) {
        if (kind != "references" || (length(got) && !in_sub)) return(FALSE)
        if (!is.na(.blk_heading_kind(blocks[[j]]$text))) return(FALSE)
        k <- j + 1L
        under <- character(0)
        while (k <= length(blocks) && blocks[[k]]$type != "h") {
          if (blocks[[k]]$type %in% c("p", "ref")) under <- c(under, blocks[[k]]$text)
          if (blocks[[k]]$type == "list") under <- c(under, unlist(blocks[[k]]$items))
          k <- k + 1L
        }
        length(under) > 0 && mean(vapply(under, has_year, TRUE)) >= 0.5
      }
      while (j <= length(blocks)) {
        bj <- blocks[[j]]
        if (ends(j)) {
          if (!subdivided(j)) break
          in_sub <- TRUE
          taken <- c(taken, j)
          j <- j + 1L
          next
        }
        more <- if (bj$type %in% c("p", "ref")) {
          bj$text
        } else if (bj$type == "list") {
          unlist(bj$items)
        } else if (bj$type == "table" && kind == "references") {
          table_refs(bj)
        } else {
          character(0)
        }
        got <- c(got, more)
        entries[[j]] <- more
        # what is not an entry (a figure or table placed after the list)
        # stays in the paper
        if (length(more) || kind != "references" || bj$type == "h") taken <- c(taken, j)
        j <- j + 1L
      }
      if (kind == "references" && j > i + 1L) {
        # the list ends at its last entry that looks like a reference: what
        # follows it under the heading (figure captions, a table, the
        # authors' statements) is not a reference and stays in the paper.
        # With a citation manager's references (`extra_refs`) and no such
        # entry, nothing under the heading is a list: the manager's list
        # was taken out of the body, and what is left is other text
        under <- seq(i + 1L, j - 1L)
        end <- .blk_reference_list_end(entries[under])
        if (end > 0L || length(meta$extra_refs)) {
          last <- if (end > 0L) under[end] else i
          got <- unlist(entries[under[under <= last]]) %||% character(0)
          taken <- taken[taken <= last]
        }
      }
      if (kind == "abstract" && !length(abstract) && length(got)) {
        abstract <- got
        keep[i:(j - 1L)] <- FALSE
      } else if (kind == "abstract" && length(abstract)) {
        # a second abstract (another language) stays in the text
      } else if (kind == "keywords" && length(got)) {
        if (!length(keywords)) keywords <- trimws(unlist(strsplit(.blk_plain(paste(got, collapse = "; ")), "[;,\u00b7]")))
        keep[i:(j - 1L)] <- FALSE
      } else if (kind == "references") {
        refs <- c(refs, got)
        keep[taken] <- FALSE
        # a footnote placed after the list is still a footnote
        for (k in setdiff(seq(i, j - 1L), taken)) {
          if (blocks[[k]]$type == "note") {
            notes <- c(notes, sprintf("<fn>%s<p>%s</p></fn>", wrap("label", blocks[[k]]$label %||% ""), blocks[[k]]$text))
            keep[k] <- FALSE
          }
        }
      }
      i <- j
      next
    }
    if (b$type == "p") {
      plain <- b$text
      ab <- sprintf(.blk_lead, "abstract|summary|resumen|resumo|r\u00e9sum\u00e9|resume")
      kw <- sprintf(.blk_lead, "key ?words|keywords|palabras clave|palavras[- ]chave|mots[- ]cl\u00e9s|descriptores|descritores")
      if (!length(abstract) && grepl(ab, plain, ignore.case = TRUE, perl = TRUE)) {
        # as plain text: the part's name can open formatting that closes
        # after the text ("<bold>Abstract: We ...</bold>")
        abstract <- .tei_esc(.blk_plain(sub(ab, "", plain, ignore.case = TRUE, perl = TRUE)))
        keep[i] <- FALSE
      } else if (grepl(kw, plain, ignore.case = TRUE, perl = TRUE)) {
        if (!length(keywords)) {
          kws <- .blk_plain(sub(kw, "", plain, ignore.case = TRUE, perl = TRUE))
          keywords <- trimws(unlist(strsplit(kws, "[;,\u00b7]")))
        }
        keep[i] <- FALSE
      }
    }
    if (b$type == "ref") {
      refs <- c(refs, b$text)
      keep[i] <- FALSE
    }
    if (b$type == "note") {
      notes <- c(notes, sprintf("<fn>%s<p>%s</p></fn>", wrap("label", b$label %||% ""), b$text))
      keep[i] <- FALSE
    }
    i <- i + 1L
  }
  blocks <- blocks[keep]
  keywords <- keywords[nzchar(keywords)]
  # the title, when the format names none: the first heading or short
  # paragraph among the first blocks that is not a section's name, an article
  # type, a caption or a line of the journal's details
  if (sum(grepl("[[:alpha:]]", strsplit(.blk_plain(title), "")[[1]])) < 3) title <- ""
  if (!nzchar(title)) {
    for (k in seq_len(min(5L, length(blocks)))) {
      b <- blocks[[k]]
      if (!b$type %in% c("h", "p")) next
      t <- .blk_plain(b$text)
      if (nchar(t) >= 15 && nchar(t) <= 300 && !.blk_not_title(t)) {
        title <- b$text
        blocks <- blocks[-k]
        break
      }
    }
  }

  # the body: headings open sections, nested by level ----
  out <- character(0)
  open <- integer(0)
  close_to <- function(level) {
    while (length(open) && open[length(open)] >= level) {
      out <<- c(out, "</sec>")
      open <<- open[-length(open)]
    }
  }
  for (b in blocks) {
    piece <- switch(
      b$type,
      h = {
        close_to(b$level)
        open <- c(open, b$level)
        sprintf("<sec><title>%s</title>", b$text)
      },
      p = if (nzchar(.blk_plain(b$text))) sprintf("<p>%s</p>", b$text) else "",
      list = sprintf("<list list-type=\"%s\">%s</list>", if (isTRUE(b$ordered)) "order" else "bullet",
                     paste0("<list-item><p>", unlist(b$items), "</p></list-item>", collapse = "")),
      table = {
        rows <- vapply(seq_along(b$rows), \(k) {
          cell <- if (k <= b$head_rows) "th" else "td"
          paste0("<tr>", paste0("<", cell, ">", b$rows[[k]], "</", cell, ">", collapse = ""), "</tr>")
        }, character(1))
        lab <- regmatches(.blk_plain(b$caption), regexpr("^(table|tabla|tabela|tableau|tabelle|tabel)\\s*[0-9]+", .blk_plain(b$caption), ignore.case = TRUE))
        sprintf("<table-wrap>%s%s<table>%s</table></table-wrap>",
                if (length(lab)) wrap("label", lab) else "",
                if (nzchar(b$caption)) sprintf("<caption><p>%s</p></caption>", b$caption) else "",
                paste(rows, collapse = ""))
      },
      fig = {
        lab <- regmatches(.blk_plain(b$caption), regexpr("^(fig(ure)?|figura|abbildung|figuur)\\.?\\s*[0-9]+", .blk_plain(b$caption), ignore.case = TRUE))
        sprintf("<fig>%s<caption><p>%s</p></caption></fig>", if (length(lab)) wrap("label", lab) else "", b$caption)
      },
      ""
    )
    out <- c(out, piece)
  }
  close_to(-Inf)

  # references: a DOI or web address in a reference is its link ----
  ref_xml <- vapply(seq_along(refs), \(k) {
    r <- refs[[k]]
    if (!grepl("<ext-link", r, fixed = TRUE)) {
      r <- gsub("((https?://(dx\\.)?doi\\.org/)?\\b10\\.[0-9]{4,9}/[^[:space:]<>\"]+[^[:space:]<>\".,;)])",
                "<ext-link href=\"\\1\">\\1</ext-link>", r, perl = TRUE)
    }
    sprintf("<ref id=\"r%d\"><mixed-citation>%s</mixed-citation></ref>", k, r)
  }, character(1))
  # references already built from a citation manager's structured fields
  # (an <element-citation>, not plain text): given whole, not re-derived
  ref_xml <- c(ref_xml, as.character(meta$extra_refs %||% list()))

  # front matter ----
  authors <- meta$authors %||% list()
  aff_all <- unique(unlist(lapply(authors, `[[`, "affs")))
  aff_all <- aff_all[!is.na(aff_all) & nzchar(aff_all)]
  contribs <- vapply(authors, \(a) {
    g <- function(x) { v <- a[[x]]; if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1]) }
    name <- if (nzchar(g("family"))) {
      paste0("<name>", wrap("surname", g("family")), wrap("given-names", g("given")), "</name>")
    } else if (nzchar(g("literal"))) {
      # a name written as one string: its last word is the family name
      parts <- strsplit(.tei_squish(g("literal")), " ")[[1]]
      paste0("<name>", wrap("surname", parts[length(parts)]),
             wrap("given-names", paste(parts[-length(parts)], collapse = " ")), "</name>")
    } else return("")
    rid <- match(a$affs %||% character(0), aff_all)
    paste0("<contrib contrib-type=\"author\">",
           if (nzchar(g("orcid"))) wrap("contrib-id", g("orcid")) |> sub(pattern = "<contrib-id>", replacement = "<contrib-id contrib-id-type=\"orcid\">", fixed = TRUE) else "",
           name, wrap("email", g("email")),
           paste0(sprintf("<xref ref-type=\"aff\" rid=\"aff%d\"/>", rid[!is.na(rid)]), collapse = ""),
           "</contrib>")
  }, character(1))
  affs <- if (length(aff_all)) paste0(sprintf("<aff id=\"aff%d\">", seq_along(aff_all)), esc(aff_all), "</aff>", collapse = "") else ""
  date <- get("date")
  pub_date <- if (grepl("^[0-9]{4}", date)) {
    p <- strsplit(substr(date, 1, 10), "-", fixed = TRUE)[[1]]
    sprintf("<pub-date pub-type=\"epub\">%s%s<year>%s</year></pub-date>",
            if (length(p) >= 3) wrap("day", p[3]) else "", if (length(p) >= 2) wrap("month", p[2]) else "", p[1])
  } else ""
  front <- paste0(
    "<front><journal-meta><journal-title-group>", wrap("journal-title", get("journal")),
    "</journal-title-group>",
    if (nzchar(get("issn"))) sprintf("<issn pub-type=\"epub\">%s</issn>", esc(get("issn"))) else "",
    "<publisher>", wrap("publisher-name", get("publisher")), "</publisher></journal-meta>",
    "<article-meta>",
    if (nzchar(get("doi"))) sprintf("<article-id pub-id-type=\"doi\">%s</article-id>", esc(sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", get("doi"), ignore.case = TRUE))) else "",
    "<title-group><article-title>", title, "</article-title>", wrap("subtitle", get("subtitle")), "</title-group>",
    "<contrib-group>", paste(contribs[nzchar(contribs)], collapse = ""), "</contrib-group>", affs,
    pub_date, wrap("volume", get("volume")), wrap("issue", get("issue")),
    wrap("fpage", get("fpage")), wrap("lpage", get("lpage")),
    if (nzchar(get("license_url"))) sprintf("<permissions><license href=\"%s\"/></permissions>", .tei_attr(get("license_url"))) else "",
    if (length(abstract)) paste0("<abstract>", paste0("<p>", abstract, "</p>", collapse = ""), "</abstract>") else "",
    if (length(keywords)) paste0("<kwd-group>", paste0("<kwd>", esc(keywords), "</kwd>", collapse = ""), "</kwd-group>") else "",
    meta$extra_meta %||% "",
    "</article-meta></front>"
  )
  paste0(
    sprintf("<article dtd-version=\"%s\"%s%s>", .tei_attr(get("version") %NA% "unknown"),
            if (nzchar(get("language"))) sprintf(" xml:lang=\"%s\"", .tei_attr(get("language"))) else "",
            if (nzchar(get("article_type"))) sprintf(" article-type=\"%s\"", .tei_attr(get("article_type"))) else ""),
    front, "<body>", paste(out, collapse = ""), "</body>",
    "<back>", if (length(notes)) paste0("<fn-group>", paste(notes, collapse = ""), "</fn-group>") else "",
    "<ref-list>", paste(ref_xml, collapse = ""), "</ref-list></back></article>"
  )
}

#' Read blocks and metadata as a paper
#'
#' @param xml_path the file the blocks were read from
#' @param blocks,meta see `.jats_from_blocks()`
#' @param producer the reader's name, for `extraction$producer`
#' @param input_format the kind of file, for `info$input_format`
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.blocks_to_bibr12 <- function(xml_path, blocks, meta, producer, input_format = "xml") {
  jats <- .jats_from_blocks(blocks, meta)
  # the XML is metacheck's own, built from the file's text: when it is not
  # well formed, the fault is metacheck's, which the parser's message alone
  # ("Opening and ending tag mismatch: xref line 1 and bold") does not say
  xml <- tryCatch(xml2::read_xml(jats, options = "HUGE"), error = function(e) {
    stop("metacheck turned the file's text into XML that is not well formed (",
         conditionMessage(e), "). This is a fault in metacheck, not in the file: ",
         "please report it at https://github.com/scienceverse/metacheck/issues",
         call. = FALSE)
  })
  .jats_to_bibr12(xml_path, xml = xml, input_format = input_format, producer = producer)
}
