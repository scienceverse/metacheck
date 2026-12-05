# Publisher XML: metadata records ----
#
# Some full-text links give a record of the article's metadata instead of its
# text: the XML a publisher sends to PubMed (<ArticleSet>) and PubMed's own
# records (<PubmedArticleSet>), the XML a publisher sends to Crossref
# (<doi_batch>), to DOAJ (<records>), an EndNote export (<xml><records>), and
# the Islamic World Science Citation Center's format (<XML><ISCJOURNAL>).
# They give the title, authors with their affiliations, journal, volume,
# pages, date, DOI, keywords, the abstract (the paper's only text) and often
# the references. A file can hold several articles; the first is read, with a
# warning.

#' The first record of a file, with a warning when there are more
#' @noRd
.rec_first <- function(records, what) {
  if (!length(records)) stop("the file holds no ", what, call. = FALSE)
  if (length(records) > 1) {
    warning("the file holds ", length(records), " ", what, "s; the first is read", call. = FALSE)
  }
  records[[1]]
}

#' A record's abstract paragraphs as markup
#' @noRd
.rec_abstract <- function(node) {
  if (is.null(node) || inherits(node, "xml_missing")) return(character(0))
  ps <- .xml_all(node, ".//p | .//AbstractText")
  txt <- if (length(ps)) vapply(ps, \(p) {
    lab <- xml2::xml_attr(p, "Label")
    paste0(if (!is.na(lab)) paste0(lab, ": ") else "", .tei_squish(xml2::xml_text(p)))
  }, "") else .tei_squish(xml2::xml_text(node))
  .tei_esc(txt[nzchar(txt)])
}

#' Convert a PubMed record to a paper
#'
#' Two forms: the XML a publisher sends to PubMed (<ArticleSet>), and
#' PubMed's own records (<PubmedArticleSet>, as efetch gives them). PubMed's
#' own record puts the volume, issue and date under <JournalIssue>, names the
#' journal <Title>, the given name <ForeName> and the pages <Pagination>, and
#' gives the PMID, the article's ids, the keywords and the references around
#' <Article> rather than inside it.
#' @param xml_path path to the XML file
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.pubmed_to_bibr12 <- function(xml_path) {
  xml <- .xml_read_plain(xml_path)
  a <- .rec_first(.xml_all(xml, "//Article"), "article")
  rec <- .xml_first(a, "ancestor::PubmedArticle")
  j <- .xml_first(a, "./Journal")
  ji <- .xml_first(j, "./JournalIssue")
  if (inherits(ji, "xml_missing")) ji <- j
  pd <- .xml_first(ji, "./PubDate")
  dp <- c(.xml_text1(pd, "./Year"), .xml_text1(pd, "./Month"), .xml_text1(pd, "./Day"))
  # PubMed writes the month as a word ("Apr"), or only a range ("2015 Apr-Jun")
  mon <- match(tolower(substr(dp[2], 1, 3)), tolower(month.abb))
  if (!is.na(mon)) dp[2] <- sprintf("%02d", mon)
  if (!nzchar(dp[1]) && grepl("^[0-9]{4}", .xml_text1(pd, "./MedlineDate"))) {
    dp <- c(substr(.xml_text1(pd, "./MedlineDate"), 1, 4), "", "")
  }
  date <- paste(dp[nzchar(dp)], collapse = "-")
  authors <- lapply(.xml_all(a, "./AuthorList/Author"), \(au) {
    list(given = trimws(paste(.xml_text1(au, "./FirstName | ./ForeName"), .xml_text1(au, "./MiddleName"))),
         family = .xml_text1(au, "./LastName"), literal = .xml_text1(au, "./CollectiveName"),
         orcid = .xml_text1(au, "./Identifier[@Source='ORCID']"),
         affs = vapply(.xml_all(au, "./Affiliation | ./AffiliationInfo/Affiliation"), \(f) .tei_squish(xml2::xml_text(f)), ""))
  })
  # the first of the article's own and the record's
  first_of <- function(xpath_a, xpath_rec) {
    x <- .xml_text1(a, xpath_a)
    if (nzchar(x)) x else .xml_text1(rec, xpath_rec)
  }
  doi <- first_of("./ELocationID[@EIdType='doi'] | ./ArticleIdList/ArticleId[@IdType='doi']",
                  "./PubmedData/ArticleIdList/ArticleId[@IdType='doi']")
  pmid <- first_of("./ArticleIdList/ArticleId[@IdType='pubmed']", "./MedlineCitation/PMID")
  pmcid <- first_of("./ArticleIdList/ArticleId[@IdType='pmc']", "./PubmedData/ArticleIdList/ArticleId[@IdType='pmc']")
  kw <- vapply(c(.xml_all(a, ".//Object[@Type='keyword']/Param[@Name='value'] | .//Keyword"),
                 .xml_all(rec, "./MedlineCitation/KeywordList/Keyword")), \(k) .tei_squish(xml2::xml_text(k)), "")
  refs <- vapply(c(.xml_all(a, ".//ReferenceList/Reference/Citation"),
                   .xml_all(rec, "./PubmedData/ReferenceList/Reference/Citation")), \(r) .tei_esc(.tei_squish(xml2::xml_text(r))), "")
  ids <- paste0(
    if (nzchar(pmid)) sprintf("<article-id pub-id-type=\"pmid\">%s</article-id>", .tei_esc(pmid)) else "",
    if (nzchar(pmcid)) sprintf("<article-id pub-id-type=\"pmc\">%s</article-id>", .tei_esc(pmcid)) else "")
  meta <- list(title = .xml_text1(a, "./ArticleTitle"), authors = authors,
               abstract = .rec_abstract(.xml_first(a, "./Abstract")),
               keywords = kw, doi = doi, journal = .xml_text1(j, "./JournalTitle | ./Title"), issn = .xml_text1(j, "./Issn | ./ISSN"),
               publisher = .xml_text1(j, "./PublisherName"), volume = .xml_text1(ji, "./Volume"), issue = .xml_text1(ji, "./Issue"),
               fpage = .xml_text1(a, "./FirstPage | ./Pagination/StartPage"), lpage = .xml_text1(a, "./LastPage | ./Pagination/EndPage"),
               date = date, language = .xml_text1(a, "./Language"), refs = refs, extra_meta = ids, version = "pubmed")
  .blocks_to_bibr12(xml_path, list(), meta, "pubmed")
}

#' Convert a Crossref deposit (<doi_batch>) to a paper
#' @param xml_path path to the XML file
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.crossref_to_bibr12 <- function(xml_path) {
  xml <- .xml_read_plain(xml_path)
  # the deposited works, whatever their type (journal_article,
  # posted_content, report-paper_metadata, content_item, peer_review...): an
  # element with a title and a DOI
  items <- .xml_all(xml, paste0(
    "//body//*[titles and doi_data][not(ancestor::citation_list)]",
    "[not(self::journal_issue) and not(self::journal_metadata) and not(self::proceedings_metadata)]"))
  a <- .rec_first(items, "article")
  journal <- .xml_first(a, "ancestor::journal/journal_metadata")
  issue <- .xml_first(a, "ancestor::journal/journal_issue")
  date_of <- function(node) {
    pd <- .xml_first(node, "./publication_date")
    p <- c(.xml_text1(pd, "./year"), .xml_text1(pd, "./month"), .xml_text1(pd, "./day"))
    p[2:3] <- ifelse(nzchar(p[2:3]), sprintf("%02d", suppressWarnings(as.integer(p[2:3]))), "")
    paste(p[nzchar(p) & p != "NA"], collapse = "-")
  }
  date <- date_of(a)
  if (!nzchar(date)) date <- date_of(issue)
  authors <- lapply(.xml_all(a, "./contributors/person_name[@contributor_role='author' or not(@contributor_role)] | ./contributors/organization[@contributor_role='author']"), \(p) {
    list(given = .xml_text1(p, "./given_name"), family = .xml_text1(p, "./surname"),
         literal = if (xml2::xml_name(p) == "organization") .tei_squish(xml2::xml_text(p)) else "",
         orcid = .xml_text1(p, "./ORCID"),
         affs = vapply(.xml_all(p, "./affiliation | ./affiliations//institution_name"), \(f) .tei_squish(xml2::xml_text(f)), ""))
  })
  refs <- vapply(.xml_all(a, "./citation_list/citation"), \(c) {
    u <- .xml_text1(c, "./unstructured_citation")
    if (nzchar(u)) return(.tei_esc(u))
    parts <- c(.xml_text1(c, "./author"), .xml_text1(c, "./cYear"), .xml_text1(c, "./article_title | ./series_title | ./volume_title"),
               .xml_text1(c, "./journal_title"), .xml_text1(c, "./volume"), .xml_text1(c, "./first_page"))
    doi <- .xml_text1(c, "./doi")
    .tei_esc(paste(c(parts[nzchar(parts)], if (nzchar(doi)) paste0("https://doi.org/", doi)), collapse = ". "))
  }, "")
  lic <- .xml_text1(a, ".//program/license_ref | .//license_ref")
  meta <- list(title = .xml_text1(a, "./titles/title"), subtitle = .xml_text1(a, "./titles/subtitle"),
               authors = authors, abstract = .rec_abstract(.xml_first(a, "./abstract")),
               doi = .xml_text1(a, "./doi_data/doi"), journal = .xml_text1(journal, "./full_title"),
               issn = .xml_text1(journal, "./issn[@media_type='electronic'] | ./issn"),
               volume = .xml_text1(issue, "./journal_volume/volume"), issue = .xml_text1(issue, "./issue"),
               fpage = .xml_text1(a, "./pages/first_page"), lpage = .xml_text1(a, "./pages/last_page"),
               date = date, license_url = lic, refs = refs[nzchar(refs)],
               language = xml2::xml_attr(a, "language") %NA% "",
               version = paste0("crossref-", xml2::xml_attr(xml2::xml_root(xml), "version") %NA% "unknown"))
  .blocks_to_bibr12(xml_path, list(), meta, "crossref")
}

#' Convert a DOAJ article record (<records>) to a paper
#' @param xml_path path to the XML file
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.doaj_to_bibr12 <- function(xml_path) {
  xml <- .xml_read_plain(xml_path)
  r <- .rec_first(.xml_all(xml, "//record"), "article")
  aff_nodes <- .xml_all(r, "./affiliationsList/affiliationName")
  aff <- stats::setNames(vapply(aff_nodes, \(f) .tei_squish(xml2::xml_text(f)), ""), xml2::xml_attr(aff_nodes, "affiliationId"))
  authors <- lapply(.xml_all(r, "./authors/author"), \(au) {
    id <- .xml_text1(au, "./affiliationId")
    list(literal = .xml_text1(au, "./name"), email = .xml_text1(au, "./email"), orcid = .xml_text1(au, "./orcid_id"),
         affs = if (nzchar(id) && id %in% names(aff)) unname(aff[id]) else character(0))
  })
  meta <- list(title = .xml_text1(r, "./title"), authors = authors,
               abstract = .rec_abstract(.xml_first(r, "./abstract")),
               keywords = vapply(.xml_all(r, "./keywords/keyword"), \(k) .tei_squish(xml2::xml_text(k)), ""),
               doi = .xml_text1(r, "./doi"), journal = .xml_text1(r, "./journalTitle"),
               issn = if (nzchar(.xml_text1(r, "./eissn"))) .xml_text1(r, "./eissn") else .xml_text1(r, "./issn"),
               publisher = .xml_text1(r, "./publisher"), volume = .xml_text1(r, "./volume"), issue = .xml_text1(r, "./issue"),
               fpage = .xml_text1(r, "./startPage"), lpage = .xml_text1(r, "./endPage"),
               date = .xml_text1(r, "./publicationDate"), language = .xml_text1(r, "./language"), version = "doaj")
  .blocks_to_bibr12(xml_path, list(), meta, "doaj")
}

#' Convert an EndNote XML export (<xml><records>) to a paper
#' @param xml_path path to the XML file
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.endnote_to_bibr12 <- function(xml_path) {
  xml <- .xml_read_plain(xml_path)
  r <- .rec_first(.xml_all(xml, "//records/record"), "record")
  authors <- lapply(.xml_all(r, "./contributors/authors/author"), \(au) {
    a <- .tei_squish(xml2::xml_text(au))
    if (grepl(",", a)) list(family = trimws(sub(",.*$", "", a)), given = trimws(sub("^[^,]*,", "", a))) else list(literal = a)
  })
  doi <- regmatches(.xml_text1(r, "./electronic-resource-num"), regexpr("10\\.[0-9]{4,9}/\\S+", .xml_text1(r, "./electronic-resource-num")))
  pages <- strsplit(.xml_text1(r, "./pages"), "\\s*[-\u2013]\\s*")[[1]]
  meta <- list(title = .xml_text1(r, "./titles/title"), authors = authors,
               abstract = .rec_abstract(.xml_first(r, "./abstract")),
               keywords = vapply(.xml_all(r, "./keywords/keyword"), \(k) .tei_squish(xml2::xml_text(k)), ""),
               doi = if (length(doi)) doi else "",
               journal = if (nzchar(.xml_text1(r, "./periodical/full-title"))) .xml_text1(r, "./periodical/full-title") else .xml_text1(r, "./titles/secondary-title"),
               issn = .xml_text1(r, "./isbn"), volume = .xml_text1(r, "./volume"), issue = .xml_text1(r, "./number"),
               fpage = if (length(pages)) pages[1] else "", lpage = if (length(pages) > 1) pages[2] else "",
               date = .xml_text1(r, "./dates/year"), language = .xml_text1(r, "./language"), version = "endnote")
  .blocks_to_bibr12(xml_path, list(), meta, "endnote")
}

#' Convert the Islamic World Science Citation Center's format (<XML>
#' <ISCJOURNAL>) to a paper
#' @param xml_path path to the XML file
#' @returns a paper object in bibr export schema 12.x form
#' @noRd
.isc_to_bibr12 <- function(xml_path) {
  xml <- .xml_read_plain(xml_path)
  j <- .xml_first(xml, "//ISCJOURNAL")
  a <- .rec_first(.xml_all(xml, "//ARTICLES/ARTICLE"), "article")
  # the English parts (TitleE, NameE) when there are, else the others
  pick <- function(node, en, other) { v <- .xml_text1(node, en); if (nzchar(v)) v else .xml_text1(node, other) }
  authors <- lapply(.xml_all(a, "./AUTHORS/AUTHOR"), \(au) {
    list(given = trimws(paste(pick(au, "./NameE", "./Name"), pick(au, "./MidNameE", "./MidName"))),
         family = pick(au, "./FamilyE", "./Family"), email = .xml_text1(au, "./EMAILS/Email"),
         affs = vapply(.xml_all(au, "./Organizations/Organization"), \(f) .tei_squish(xml2::xml_text(f)), ""))
  })
  abs <- .xml_all(a, "./ABSTRACTS/ABSTRACT")
  abs_txt <- vapply(abs, \(x) .xml_text1(x, "./CONTENT"), "")
  abs_txt <- abs_txt[nzchar(abs_txt)]
  # the DOI next to the article, or inside it
  doi <- .xml_text1(a, "./DOI")
  if (!nzchar(doi)) doi <- .xml_text1(a, "preceding-sibling::DOI[1]")
  meta <- list(title = pick(a, "./TitleE", "./TitleF"), authors = authors,
               abstract = if (length(abs_txt)) .tei_esc(gsub("<[^>]+>", " ", abs_txt[1])) else character(0),
               keywords = vapply(.xml_all(a, "./KEYWORDS/KEYWORD/KeyText"), \(k) .tei_squish(xml2::xml_text(k)), ""),
               doi = doi, volume = .xml_text1(j, "./VOL"), issue = .xml_text1(j, "./NO"), date = .xml_text1(j, "./YEAR"),
               fpage = .xml_text1(a, "./PAGES/PAGE/FPAGE"), lpage = .xml_text1(a, "./PAGES/PAGE/TPAGE"),
               refs = vapply(.xml_all(a, "./REFRENCES/REFRENCE/REF | ./REFERENCES/REFERENCE/REF"), \(r) .tei_esc(.tei_squish(xml2::xml_text(r))), ""),
               version = "isc")
  .blocks_to_bibr12(xml_path, list(), meta, "isc")
}
