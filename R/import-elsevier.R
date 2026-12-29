# Publisher XML: Elsevier ----
#
# Elsevier delivers full text (its Article Retrieval API, and the text-mining
# links it registers with CrossRef) in its own XML: a
# <full-text-retrieval-response> with the article in Elsevier's journal
# article DTD (the ce:, ja: and sb: elements). The article is translated into
# JATS, element by element (ce:section is a JATS <sec>, ce:cross-ref an
# <xref>, sb:reference an <element-citation>), and read as JATS from there
# (see R/import-jats.R).

#' Elsevier XML with its namespace prefixes removed
#'
#' Elsevier's elements keep their prefixes (ce:para, sb:title) when the
#' namespaces are stripped, so the prefixes are removed from the text before
#' it is read: from element names (ce:para -> para) and, so that two
#' attributes never get the same name, written into attribute names
#' (xlink:href -> xlink-href). Namespace declarations are removed.
#'
#' @param path path to the Elsevier XML file
#' @returns an xml2 document
#' @noRd
.elsevier_read <- function(path) {
  txt <- rawToChar(readBin(path, "raw", file.size(path)))
  Encoding(txt) <- "UTF-8"
  txt <- gsub("\\sxmlns(:[A-Za-z0-9_.-]+)?=\"[^\"]*\"", "", txt, perl = TRUE)
  # element names, in start and end tags
  txt <- gsub("<(/?)[A-Za-z0-9_.-]+:([A-Za-z0-9_.-]+)", "<\\1\\2", txt, perl = TRUE)
  # attribute names inside tags: (?<=\s) name with a prefix, followed by =
  txt <- gsub("(<[^<>]*?)\\s([A-Za-z0-9_.-]+):([A-Za-z0-9_.-]+)=", "\\1 \\2-\\3=",
              txt, perl = TRUE)
  # a tag can hold several prefixed attributes: repeat until none is left
  for (i in 1:5) {
    new <- gsub("(<[^<>]*?)\\s([A-Za-z0-9_.-]+):([A-Za-z0-9_.-]+)=", "\\1 \\2-\\3=",
                txt, perl = TRUE)
    if (identical(new, txt)) break
    txt <- new
  }
  xml2::read_xml(txt, options = "HUGE")
}

#' A CALS table (Elsevier's tgroup/row/entry) as an XHTML table (tr/td)
#'
#' Column spans come from an entry's first and last column names (namest,
#' nameend) and the order of the colspec elements, row spans from morerows.
#' @noRd
.els_cals_to_xhtml <- function(tgroup) {
  cols <- xml2::xml_attr(.xml_all(tgroup, "./colspec"), "colname")
  for (entry in .xml_all(tgroup, ".//entry")) {
    st <- match(xml2::xml_attr(entry, "namest"), cols)
    en <- match(xml2::xml_attr(entry, "nameend"), cols)
    if (!is.na(st) && !is.na(en) && en > st) xml2::xml_set_attr(entry, "colspan", en - st + 1)
    mr <- suppressWarnings(as.integer(xml2::xml_attr(entry, "morerows")))
    if (!is.na(mr) && mr > 0) xml2::xml_set_attr(entry, "rowspan", mr + 1)
    xml2::xml_set_name(entry, if (length(.xml_all(entry, "ancestor::thead"))) "th" else "td")
  }
  for (row in .xml_all(tgroup, ".//row")) xml2::xml_set_name(row, "tr")
  xml2::xml_remove(.xml_all(tgroup, "./colspec | ./spanspec"))
  xml2::xml_set_name(tgroup, "table")
}

#' Put Elsevier's boxes in the text, in the form of a JATS box
#'
#' A box stands among the floats, and `<float-anchor>` marks its place in the
#' text; only figures and tables were read from there. The box goes after the
#' paragraph with its first anchor, or at the end of the text when it has none.
#' A figure or table inside a box joins the other floats.
#'
#' @param art the Elsevier article element (prefixes removed), changed in place
#' @param body,floats its body and floats elements
#' @noRd
.els_boxes <- function(art, body, floats) {
  if (inherits(body, "xml_missing")) return(invisible(art))
  if (!inherits(floats, "xml_missing")) {
    for (box in .xml_all(floats, "./textbox")) {
      anchors <- .xml_all(body, ".//float-anchor")
      at <- anchors[xml2::xml_attr(anchors, "refid") %in% xml2::xml_attr(box, "id")]
      if (length(at)) {
        para <- .xml_first(at[[1]], "ancestor::*[self::para or self::display][last()]")
        xml2::xml_add_sibling(if (inherits(para, "xml_missing")) at[[1]] else para, box)
      } else {
        end <- .xml_first(body, "./sections")
        if (inherits(end, "xml_missing")) next
        xml2::xml_add_child(end, box)
      }
      xml2::xml_remove(box)
    }
    for (f in .xml_all(art, ".//textbox//figure | .//textbox//table[caption or label]")) {
      xml2::xml_add_child(floats, f)
      xml2::xml_remove(f)
    }
  }
  for (box in .xml_all(art, ".//textbox")) {
    # the caption is the box's title
    cap <- .xml_first(box, "./caption")
    if (!inherits(cap, "xml_missing")) {
      title <- .tei_squish(xml2::xml_text(cap))
      for (k in xml2::xml_children(cap)) xml2::xml_remove(k)
      t <- xml2::xml_add_child(cap, "title")
      xml2::xml_text(t) <- title
    }
    # its paragraphs and sections stand in it directly
    repeat {
      wrap <- .xml_first(box, "./textbox-body | ./sections")
      if (inherits(wrap, "xml_missing")) break
      for (k in xml2::xml_children(wrap)) xml2::xml_add_sibling(wrap, k, .where = "before")
      xml2::xml_remove(wrap)
    }
  }
  invisible(art)
}

#' Rename Elsevier's body elements to their JATS names, in place
#'
#' @param art the Elsevier article element (prefixes removed)
#' @param kind named character vector: element id -> JATS ref-type
#' @noRd
.els_rename <- function(art, kind) {
  ren <- function(xpath, name) {
    for (n in .xml_all(art, xpath)) xml2::xml_set_name(n, name)
  }
  # formulas: displayed ones in <display>, the rest inline
  for (f in .xml_all(art, ".//formula")) {
    disp <- identical(xml2::xml_name(xml2::xml_parent(f)), "display")
    xml2::xml_set_name(f, if (disp) "disp-formula" else "inline-formula")
  }
  # cross-references: JATS names the kind of target
  for (x in .xml_all(art, ".//cross-ref | .//cross-refs")) {
    rid <- strsplit(xml2::xml_attr(x, "refid") %||% "", "\\s+")[[1]]
    type <- unname(kind[rid[rid %in% names(kind)]])[1]
    xml2::xml_set_name(x, "xref")
    xml2::xml_set_attr(x, "rid", paste(rid, collapse = " "))
    if (!is.na(type %||% NA)) xml2::xml_set_attr(x, "ref-type", type)
  }
  for (x in .xml_all(art, ".//inter-ref")) {
    xml2::xml_set_name(x, "ext-link")
    xml2::xml_set_attr(x, "href", xml2::xml_attr(x, "xlink-href"))
  }
  # a non-breaking or thin space element is a space
  for (x in .xml_all(art, ".//hsp | .//vsp")) {
    xml2::xml_set_name(x, "x")
    xml2::xml_text(x) <- " "
  }
  xml2::xml_remove(.xml_all(art, ".//float-anchor | .//e-component | .//alt-text"))
  for (tg in .xml_all(art, ".//tgroup")) .els_cals_to_xhtml(tg)
  ren(".//section", "sec")
  ren(".//section-title", "title")
  ren(".//para | .//simple-para | .//note-para", "p")
  ren(".//inf", "sub")
  ren(".//small-caps", "sc")
  ren(".//footnote | .//table-footnote", "fn")
  ren(".//display | .//enunciation | .//textbox-body", "x")
  ren(".//textbox", "boxed-text")
  invisible(art)
}

#' Translate an Elsevier full-text response into JATS
#'
#' @param xml the response, read with `.elsevier_read()`
#' @returns the JATS article as a string
#' @noRd
.elsevier_to_jats <- function(xml) {
  core <- .xml_first(xml, "//coredata")
  art <- .xml_first(xml, "//serial-item/*[1] | //nonserial-item/*[1]")
  if (inherits(art, "xml_missing")) {
    stop("the Elsevier XML has no article text (originalText), only its metadata",
         call. = FALSE)
  }
  # a short article (an editorial, a correction) has a simple-head and -tail
  head <- .xml_first(art, "./head | ./simple-head | ./book-review-head")
  body <- .xml_first(art, "./body")
  tail <- .xml_first(art, "./tail | ./simple-tail")
  floats <- .xml_first(art, "./floats")
  esc <- .tei_esc
  wrap <- .xml_wrap
  str <- function(nodes) paste(vapply(nodes, as.character, character(1)), collapse = "\n")

  # the kind of each id a cross-reference can point to
  kind_of <- function(xpath, type) {
    ids <- xml2::xml_attr(.xml_all(art, xpath), "id")
    stats::setNames(rep(type, length(ids)), ids)[!is.na(ids)]
  }
  kind <- c(kind_of(".//bib-reference", "bibr"), kind_of(".//figure", "fig"),
            kind_of(".//table", "table"), kind_of(".//footnote", "fn"),
            kind_of(".//formula", "disp-formula"))

  # authors and affiliations (before renaming) ----
  contribs <- character(0)
  affs <- character(0)
  for (g in .xml_all(head, "./author-group")) {
    group_affs <- xml2::xml_attr(.xml_all(g, "./affiliation"), "id")
    for (a in .xml_all(g, "./affiliation")) {
      txt <- .xml_text1(a, "./textfn")
      if (!nzchar(txt)) {
        tmp <- .xml_copy(a)
        xml2::xml_remove(.xml_all(tmp, "./label"))
        txt <- .tei_squish(xml2::xml_text(tmp))
      }
      affs <- c(affs, sprintf("<aff id=\"%s\">%s</aff>", .tei_attr(xml2::xml_attr(a, "id") %||% ""), esc(txt)))
    }
    for (au in .xml_all(g, "./author")) {
      rid <- xml2::xml_attr(.xml_all(au, "./cross-ref"), "refid")
      rid <- unlist(strsplit(rid[!is.na(rid)], "\\s+"))
      # an author who points to none of the group's affiliations has them all
      if (!any(rid %in% group_affs)) rid <- c(rid, group_affs[!is.na(group_affs)])
      orcid <- xml2::xml_attr(au, "orcid") %||% NA_character_
      email <- .xml_text1(au, "./e-address[@type='email' or not(@type)]")
      # CRediT roles, with the vocabulary's link
      roles <- vapply(.xml_all(au, "./contributor-role"), \(r) {
        uri <- xml2::xml_attr(r, "role")
        sprintf("<role%s>%s</role>",
                if (!is.na(uri)) sprintf(" vocab-term-identifier=\"%s\"", .tei_attr(uri)) else "",
                esc(.tei_squish(xml2::xml_text(r))))
      }, character(1))
      contribs <- c(contribs, paste0(
        "<contrib contrib-type=\"author\"><name>", wrap("surname", .xml_text1(au, "./surname")),
        wrap("given-names", .xml_text1(au, "./given-name")), "</name>",
        if (!is.na(orcid) && nzchar(orcid)) sprintf("<contrib-id contrib-id-type=\"orcid\">%s</contrib-id>", esc(orcid)) else "",
        wrap("email", email), paste(roles, collapse = ""),
        paste0(sprintf("<xref ref-type=\"aff\" rid=\"%s\"/>", .tei_attr(rid)), collapse = ""),
        "</contrib>"))
    }
  }

  # references (before renaming) ----
  refs <- vapply(.xml_all(art, ".//bib-reference"), \(b) {
    id <- xml2::xml_attr(b, "id") %||% ""
    printed <- .xml_text1(b, "./source-text")
    r <- .xml_first(b, ".//reference")
    if (inherits(r, "xml_missing")) {
      other <- .xml_text1(b, ".//other-ref")
      if (!nzchar(other)) other <- printed
      return(sprintf("<ref id=\"%s\"><mixed-citation>%s</mixed-citation></ref>", .tei_attr(id), esc(other)))
    }
    persons <- function(xpath, type) {
      p <- .xml_all(r, xpath)
      if (!length(p)) return("")
      names <- vapply(p, \(x) {
        if (xml2::xml_name(x) == "collaboration") return(wrap("collab", .tei_squish(xml2::xml_text(x))))
        paste0("<name>", wrap("surname", .xml_text1(x, "./surname")),
               wrap("given-names", .xml_text1(x, "./given-name")), "</name>")
      }, character(1))
      sprintf("<person-group person-group-type=\"%s\">%s</person-group>", type, paste(names, collapse = ""))
    }
    host <- .xml_first(r, "./host")
    issue <- .xml_first(host, "./issue")
    book <- .xml_first(host, "./edited-book | ./book")
    is_journal <- !inherits(issue, "xml_missing")
    title <- .xml_text1(r, "./contribution/title/maintitle")
    source <- if (is_journal) {
      .xml_text1(issue, "./series/title/maintitle")
    } else {
      .xml_text1(book, "./title/maintitle")
    }
    if (!is_journal && !nzchar(source) && !nzchar(title)) source <- .xml_text1(host, ".//maintitle")
    year <- .xml_text1(host, ".//date")
    doi <- .xml_text1(host, "./doi")
    if (!nzchar(doi)) doi <- .xml_text1(r, ".//doi")
    url <- xml2::xml_attr(.xml_first(r, ".//inter-ref"), "xlink-href")
    cit <- paste0(
      sprintf("<element-citation publication-type=\"%s\">", if (is_journal) "journal" else if (!inherits(book, "xml_missing")) "book" else "other"),
      persons("./contribution/authors/author | ./contribution/authors/collaboration", "author"),
      persons(".//editors/editor", "editor"),
      if (!is_journal && !inherits(book, "xml_missing") && nzchar(title)) wrap("chapter-title", title) else wrap("article-title", title),
      wrap("source", source), wrap("year", year),
      wrap("volume", .xml_text1(issue, "./series/volume-nr")),
      wrap("issue", .xml_text1(issue, "./issue-nr")),
      wrap("fpage", .xml_text1(host, "./pages/first-page")),
      wrap("lpage", .xml_text1(host, "./pages/last-page")),
      wrap("elocation-id", .xml_text1(host, "./article-number")),
      wrap("publisher-name", .xml_text1(host, ".//publisher/name")),
      if (nzchar(doi)) sprintf("<pub-id pub-id-type=\"doi\">%s</pub-id>", esc(doi)) else "",
      if (!is.na(url) && nzchar(url %||% "")) sprintf("<ext-link href=\"%s\">%s</ext-link>", .tei_attr(url), esc(url)) else "",
      "</element-citation>",
      # the reference as printed, for the reference text
      if (nzchar(printed)) sprintf("<mixed-citation specific-use=\"source-text\">%s</mixed-citation>", esc(printed)) else ""
    )
    sprintf("<ref id=\"%s\">%s</ref>", .tei_attr(id), cit)
  }, character(1))

  # abstract and keywords (before renaming) ----
  abstracts <- .xml_all(head, "./abstract")
  cls <- xml2::xml_attr(abstracts, "class")
  main <- abstracts[cls %in% c("author", NA)]
  if (!length(main)) main <- abstracts[!cls %in% c("author-highlights", "graphical", "teaser")]
  keywords <- .xml_all(head, "./keywords[not(@class) or @class='keyword']/keyword")
  kwd <- vapply(keywords, \(k) wrap("kwd", .tei_squish(xml2::xml_text(k))), character(1))
  # other keyword groups (JEL codes) are subject terms
  other_kwd <- vapply(.xml_all(head, "./keywords[@class and not(@class='keyword')]"), \(g) {
    terms <- vapply(.xml_all(g, "./keyword"), \(k) wrap("kwd", .tei_squish(xml2::xml_text(k))), "")
    sprintf("<kwd-group kwd-group-type=\"%s\">%s</kwd-group>",
            .tei_attr(tolower(xml2::xml_attr(g, "class"))), paste(terms, collapse = ""))
  }, character(1))

  # dates, copyright, handling editor, funders (before renaming) ----
  date_xml <- function(name, type) {
    d <- .xml_all(head, paste0("./", name))
    if (!length(d)) return("")
    d <- d[[length(d)]] # the last revision
    y <- xml2::xml_attr(d, "year")
    if (is.na(y)) return("")
    sprintf("<date date-type=\"%s\">%s%s<year>%s</year></date>", type,
            if (!is.na(xml2::xml_attr(d, "day"))) wrap("day", xml2::xml_attr(d, "day")) else "",
            if (!is.na(xml2::xml_attr(d, "month"))) wrap("month", xml2::xml_attr(d, "month")) else "",
            esc(y))
  }
  history <- paste0(date_xml("date-received", "received"), date_xml("date-revised", "rev-recd"),
                    date_xml("date-accepted", "accepted"))
  if (nzchar(history)) history <- paste0("<history>", history, "</history>")
  cr <- .xml_first(art, "./item-info/copyright")
  copyright <- paste0(
    wrap("copyright-statement", .xml_text1(core, "./copyright")),
    if (!inherits(cr, "xml_missing") && !is.na(xml2::xml_attr(cr, "year"))) wrap("copyright-year", xml2::xml_attr(cr, "year")) else "",
    if (!inherits(cr, "xml_missing")) wrap("copyright-holder", .tei_squish(xml2::xml_text(cr))) else "")
  header_notes <- vapply(.xml_all(head, "./miscellaneous"), \(m) {
    t <- .tei_squish(xml2::xml_text(m))
    if (!nzchar(t)) return("")
    is_editor <- grepl("^(handling|associate|action|guest)? ?editor", t, ignore.case = TRUE)
    sprintf("<fn fn-type=\"%s\"><p>%s</p></fn>", if (is_editor) "edited-by" else "other", esc(t))
  }, character(1))
  funders <- vapply(.xml_all(xml, "//funding-list/funding"), \(f) {
    name <- .xml_text1(f, "./funding-agency")
    if (!nzchar(name)) name <- .xml_text1(f, "./funding-agency-matched-string")
    if (!nzchar(name)) return("")
    # SciVal's funder ids are the Crossref Funder Registry's
    fid <- regmatches(.xml_text1(f, "./funding-agency-id"), regexpr("[0-9]{9,}$", .xml_text1(f, "./funding-agency-id")))
    awards <- vapply(.xml_all(f, "./funding-id"), \(a) wrap("award-id", .tei_squish(xml2::xml_text(a))), "")
    sprintf("<award-group><funding-source><institution-wrap><institution>%s</institution>%s</institution-wrap></funding-source>%s</award-group>",
            esc(name),
            if (length(fid)) sprintf("<institution-id institution-id-type=\"doi\">10.13039/%s</institution-id>", fid) else "",
            paste(awards, collapse = ""))
  }, character(1))
  funders <- funders[nzchar(funders)]
  funding_xml <- if (length(funders)) paste0("<funding-group>", paste(funders, collapse = ""), "</funding-group>") else ""

  # declared section roles become JATS section types
  for (s in .xml_all(art, ".//section[@role]")) {
    xml2::xml_set_attr(s, "sec-type", xml2::xml_attr(s, "role"))
  }
  # supplementary components: their label and description, before the
  # renaming drops them from the text
  supp <- vapply(.xml_all(art, ".//e-component"), \(e) {
    sprintf("<supplementary-material>%s%s</supplementary-material>",
            wrap("label", .xml_text1(e, "./label")),
            if (nzchar(.xml_text1(e, "./alt-text"))) sprintf("<caption><p>%s</p></caption>", esc(.xml_text1(e, "./alt-text"))) else "")
  }, character(1))

  # the article's own elements, renamed to JATS ----
  .els_boxes(art, body, floats)
  .els_rename(art, kind)
  for (a in main) {
    xml2::xml_remove(.xml_all(a, "./title")) # "Abstract"
    for (s in .xml_all(a, "./abstract-sec")) xml2::xml_set_name(s, "sec")
  }
  abstract <- if (length(main)) {
    paste0("<abstract>", paste(vapply(xml2::xml_children(main[[1]]), as.character, character(1)), collapse = ""), "</abstract>")
  } else ""

  # the notes about the authors and the article: footnotes to the title,
  # correspondence, footnotes to the authors ----
  # (a correspondence may repeat its text as a tagged address: only the text)
  corresp <- vapply(.xml_all(head, "./author-group/correspondence"), \(n) {
    sprintf("<corresp>%s%s</corresp>", wrap("label", .xml_text1(n, "./label")),
            esc(.xml_text1(n, "./text")))
  }, character(1))
  for (n in .xml_all(head, "./article-footnote")) xml2::xml_set_name(n, "fn")
  author_fns <- vapply(.xml_all(head, "./fn | ./author-group/fn"), as.character, character(1))
  author_notes <- paste(c(corresp, author_fns, header_notes), collapse = "")

  # statements and back matter
  back <- character(0)
  for (b in .xml_all(tail, "./biography")) {
    xml2::xml_set_name(b, "bio")
    back <- c(back, as.character(b))
  }
  stmt <- function(nodes, type) {
    vapply(nodes, \(n) {
      xml2::xml_set_name(n, "sec")
      xml2::xml_set_attr(n, "sec-type", type)
      as.character(n)
    }, character(1))
  }
  back <- c(back, stmt(.xml_all(art, ".//data-availability"), "data-availability"))
  back <- c(back, stmt(.xml_all(art, ".//conflict-of-interest"), "COI-statement"))
  for (a in .xml_all(art, ".//acknowledgment")) {
    xml2::xml_set_name(a, "ack")
    back <- c(back, as.character(a))
  }
  for (ap in .xml_all(art, ".//appendices")) {
    for (s in .xml_all(ap, "./sec")) xml2::xml_set_name(s, "app")
    xml2::xml_set_name(ap, "app-group")
    back <- c(back, as.character(ap))
  }
  sections <- if (inherits(body, "xml_missing")) "" else str(.xml_all(body, "./sections/*"))

  # floats ----
  fig_tab <- if (inherits(floats, "xml_missing")) list() else xml2::xml_children(floats)
  float_jats <- vapply(fig_tab, \(f) {
    name <- xml2::xml_name(f)
    id <- .tei_attr(xml2::xml_attr(f, "id") %||% "")
    label <- .xml_text1(f, "./label")
    cap <- .xml_first(f, "./caption")
    cap <- if (inherits(cap, "xml_missing")) "" else paste0("<caption>", paste(vapply(xml2::xml_children(cap), as.character, character(1)), collapse = ""), "</caption>")
    if (name == "figure") {
      return(sprintf("<fig id=\"%s\">%s%s</fig>", id, wrap("label", label), cap))
    }
    if (name == "table") {
      tab <- .xml_first(f, "./table")
      foot <- .xml_all(f, "./legend | ./fn")
      foot <- if (length(foot)) {
        paste0("<table-wrap-foot>", paste(vapply(foot, \(x) {
          xml2::xml_set_name(x, "fn")
          as.character(x)
        }, character(1)), collapse = ""), "</table-wrap-foot>")
      } else ""
      return(sprintf("<table-wrap id=\"%s\">%s%s%s%s</table-wrap>", id, wrap("label", label), cap,
                     if (inherits(tab, "xml_missing")) "" else as.character(tab), foot))
    }
    ""
  }, character(1))

  # metadata ----
  ct <- function(name) .xml_text1(core, paste0("./", name))
  doi <- ct("doi")
  date <- ct("coverDate")
  lic <- .xml_text1(core, "./openaccessUserLicense")
  pmid <- .xml_text1(xml, "//pubmed-id")
  issn <- ct("issn")
  if (grepl("^[0-9]{7}[0-9Xx]$", issn)) issn <- paste0(substr(issn, 1, 4), "-", substr(issn, 5, 8))
  pub_date_xml <- if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date)) {
    sprintf("<pub-date pub-type=\"ppub\"><day>%s</day><month>%s</month><year>%s</year></pub-date>",
            substr(date, 9, 10), substr(date, 6, 7), substr(date, 1, 4))
  } else ""
  title_node <- .xml_first(head, "./title")
  title <- if (inherits(title_node, "xml_missing")) esc(ct("title")) else
    paste(vapply(xml2::xml_contents(title_node), as.character, character(1)), collapse = "")
  front <- paste0(
    "<front><journal-meta><journal-title-group>", wrap("journal-title", ct("publicationName")),
    "</journal-title-group>", if (nzchar(issn)) sprintf("<issn pub-type=\"epub\">%s</issn>", esc(issn)) else "",
    "<publisher>", wrap("publisher-name", ct("publisher")), "</publisher></journal-meta>",
    "<article-meta>",
    if (nzchar(doi)) sprintf("<article-id pub-id-type=\"doi\">%s</article-id>", esc(doi)) else "",
    if (nzchar(pmid)) sprintf("<article-id pub-id-type=\"pmid\">%s</article-id>", esc(pmid)) else "",
    "<title-group><article-title>", title, "</article-title></title-group>",
    "<contrib-group>", paste(contribs, collapse = ""), "</contrib-group>", paste(affs, collapse = ""),
    if (nzchar(author_notes)) paste0("<author-notes>", author_notes, "</author-notes>") else "",
    pub_date_xml, wrap("volume", ct("volume")), wrap("issue", ct("issueIdentifier")),
    wrap("fpage", ct("startingPage")), wrap("lpage", ct("endingPage")),
    history,
    "<permissions>", copyright,
    if (nzchar(lic)) sprintf("<license href=\"%s\"/>", .tei_attr(lic)) else "",
    "</permissions>",
    abstract,
    if (length(kwd)) paste0("<kwd-group>", paste(kwd, collapse = ""), "</kwd-group>") else "",
    paste(other_kwd, collapse = ""), funding_xml,
    "</article-meta></front>"
  )

  version <- xml2::xml_attr(art, "version") %||% NA_character_
  # Elsevier's document subtype, in JATS's words where the meaning is plain
  # (fla: full-length article); any other code is kept as given
  sub_type <- xml2::xml_attr(art, "docsubtype")
  art_type <- c(fla = "research-article", rev = "review-article", sco = "brief-report",
                edi = "editorial", err = "correction", dis = "discussion")[sub_type]
  if (is.na(art_type)) art_type <- sub_type
  paste0(
    sprintf("<article dtd-version=\"%s\"%s>", .tei_attr(if (is.na(version)) "unknown" else version),
            if (!is.na(art_type)) sprintf(" article-type=\"%s\"", .tei_attr(art_type)) else ""),
    front,
    "<body>", sections, "</body>",
    "<back>", paste(back, collapse = "\n"),
    "<ref-list>", paste(refs, collapse = "\n"), "</ref-list></back>",
    "<floats-group>", paste(float_jats, collapse = "\n"), paste(supp, collapse = "\n"),
    "</floats-group>",
    "</article>"
  )
}

#' Convert an Elsevier full-text XML file to a paper
#'
#' @param xml_path path to the XML the Elsevier Article Retrieval API returns
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.elsevier_to_bibr12 <- function(xml_path) {
  jats <- .elsevier_to_jats(.elsevier_read(xml_path))
  xml <- xml2::read_xml(jats, options = "HUGE")
  .jats_to_bibr12(xml_path, xml = xml, input_format = "xml", producer = "elsevier")
}
