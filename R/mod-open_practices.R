# Internal helpers for the open_practices module (compiled into package namespace).

.open_practices_repo_hosts <- c(
  "osf.io", "github.com", "gitlab.com", "researchbox.org", "zenodo.org",
  "figshare.com", "figsh.com", "datadryad.org", "dataverse.org",
  "dataverse.harvard.edu", "dataverse.nl", "data.mendeley.com",
  "data.4tu.nl", "ldbase.org", "openicpsr.org", "icpsr.umich.edu",
  "psycharchives.org", "reshare.ukdataservice.ac.uk", "ukdataservice.ac.uk",
  "ukbiobank.ac.uk", "kaggle.com", "clinicalstudydatarequest.com",
  "ourworldindata.org", "hdl.handle.net"
)

.open_practices_repo_doi_prefixes <- paste0(
  "^(?:10\\.17605/|10\\.5281/|10\\.25592/|10\\.6084/|10\\.5061/|",
  "10\\.7910/dvn/|10\\.17632/|10\\.4121/|10\\.33009/|10\\.3886/|",
  "10\\.23668/|20\\.500\\.12034/|10\\.5255/ukda-sn)"
)

#' Whether each URL or DOI points to a recognised open repository (offline)
#'
#' @param x character vector of URLs or DOIs
#' @returns logical vector of the same length
#' @noRd
.is_repo_address <- function(x) {
  if (!length(x)) return(logical(0))
  s <- tolower(trimws(as.character(x)))
  out <- rep(FALSE, length(s))
  ok <- !is.na(s) & nzchar(s) & !grepl("tvyxz", s, fixed = TRUE)
  if (!any(ok)) return(out)
  bare <- sub("^doi:\\s*", "", s[ok], perl = TRUE)
  bare <- sub("^(?:https?://)?(?:(?:dx\\.)?doi\\.org/)?", "", bare, perl = TRUE)
  bare <- sub("^www\\.", "", sub("/+$", "", bare, perl = TRUE), perl = TRUE)
  hit <- grepl(.open_practices_repo_doi_prefixes, bare, perl = TRUE)
  not_doi <- !hit & !grepl("^(?:10|20)\\.\\d{4,9}/", bare, perl = TRUE)
  if (any(not_doi)) {
    u <- bare[not_doi]
    host <- sub("[/?#].*$", "", u, perl = TRUE)
    host <- sub(":\\d+$", "", host, perl = TRUE)
    known <- vapply(host, function(h) {
      nzchar(h) && (
        h %in% .open_practices_repo_hosts ||
          any(endsWith(h, paste0(".", .open_practices_repo_hosts))) ||
          startsWith(h, "dataverse.")
      )
    }, logical(1))
    rem <- which(!known & grepl(".", host, fixed = TRUE))
    if (length(rem)) {
      reg <- tryCatch(.registry_match_hosts(paste0("https://", u[rem])),
                      error = \(e) rep(NA_integer_, length(rem)))
      known[rem] <- !is.na(reg)
    }
    hit[not_doi] <- known
  }
  out[ok] <- hit
  out
}

#' Sentences without the links that lead to the article itself
#'
#' A link leads to the article when its address holds the article's own DOI
#' (the article's page, and a supplement the publisher stores under that DOI:
#' "https://doi.org/10.1371/journal.pone.0123456.s001"), or is a publisher-hosted
#' address or DOI listed as a supplement (`paper$supplement`) that does not
#' point to a recognised external repository. Such a link is no sign of a
#' repository.
#'
#' @param text the sentences
#' @param id the paper each sentence is from
#' @param paper a paper object or paperlist object
#' @returns the sentences, each without the words that hold such a link
#' @noRd
.open_practices_without_own_links <- function(text, id, paper) {
  if (!length(text)) return(as.character(text))
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  names(papers) <- paper_id(paper)
  norm_addr <- function(v) {
    v <- tolower(trimws(as.character(v)))
    sub("^(https?://)?((dx[.])?doi[.]org/)?", "", v)
  }
  own <- lapply(papers, function(p) {
    art <- norm_addr(p$info$doi %||% character(0))
    art <- art[!is.na(art) & nchar(art) > 6]
    sup <- p$supplement
    sup_vals <- if (is.data.frame(sup)) c(sup[["doi"]], sup[["url"]]) else character(0)
    sup_vals <- as.character(sup_vals)
    sup_vals <- sup_vals[!is.na(sup_vals) & nzchar(trimws(sup_vals))]
    if (length(sup_vals)) {
      sup_norm <- norm_addr(sup_vals)
      is_art <- if (length(art)) {
        Reduce(`|`, lapply(art, function(d) grepl(d, sup_norm, fixed = TRUE)), logical(length(sup_norm)))
      } else {
        logical(length(sup_norm))
      }
      # External repository links in paper$supplement (OSF, Zenodo, Figshare,
      # Dryad, GitHub, etc.) are repository deposits, not own article links.
      sup_norm <- sup_norm[is_art | !.is_repo_address(sup_vals)]
    } else {
      sup_norm <- character(0)
    }
    x <- c(art, sup_norm)
    unique(x[!is.na(x) & nchar(x) > 6])
  })
  vapply(seq_along(text), function(i) {
    o <- own[[as.character(id[[i]])]]
    if (!length(o) || is.na(text[[i]])) return(as.character(text[[i]]))
    w <- strsplit(text[[i]], "[[:space:]]+")[[1]]
    lw <- tolower(w)
    mine <- Reduce(`|`, lapply(o, function(d) grepl(d, lw, fixed = TRUE)), logical(length(w)))
    paste(w[!mine], collapse = " ")
  }, character(1))
}

#' Recognised data repository links surfaced in `paper$supplement`
#'
#' Returns a named list (one character vector per paper_id) of formatted
#' repository links from `paper$supplement` whose `url` or `doi` points to
#' a recognised repository (not holding the article's own DOI) and that
#' correspond to shared data (a data file by extension, or a repository
#' link without a single file name whose label/caption does not name a
#' non-data-only item such as a figure, table, or appendix).
#'
#' @param paper a paper object or paperlist object
#' @returns named list of character vectors, keyed by `paper_id`
#' @noRd
.open_practices_supplement_repos <- function(paper) {
  ids <- paper_id(paper)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  out <- stats::setNames(vector("list", length(ids)), ids)
  for (i in seq_along(papers)) {
    p <- papers[[i]]
    sup <- p$supplement
    if (!is.data.frame(sup) || !nrow(sup)) {
      out[[i]] <- character(0)
      next
    }
    art <- tolower(trimws(as.character(p$info$doi %||% NA_character_)[1]))
    art <- sub("^(https?://)?((dx[.])?doi[.]org/)?", "", art)
    has_art <- !is.na(art) && nchar(art) > 6

    urls <- if ("url" %in% names(sup)) as.character(sup$url) else rep(NA_character_, nrow(sup))
    dois <- if ("doi" %in% names(sup)) as.character(sup$doi) else rep(NA_character_, nrow(sup))
    fnames <- if ("file_name" %in% names(sup)) as.character(sup$file_name) else rep(NA_character_, nrow(sup))
    labels <- if ("label" %in% names(sup)) as.character(sup$label) else rep(NA_character_, nrow(sup))
    captions <- if ("caption" %in% names(sup)) as.character(sup$caption) else rep(NA_character_, nrow(sup))

    url_repo <- .is_repo_address(urls)
    doi_repo <- .is_repo_address(dois)
    entries <- character(0)
    seen <- character(0)
    for (j in seq_len(nrow(sup))) {
      addr <- if (url_repo[[j]]) {
        trimws(urls[[j]])
      } else if (doi_repo[[j]]) {
        d <- sub("^(?:https?://)?(?:(?:dx\\.)?doi\\.org/)?|^doi:\\s*", "",
                 trimws(dois[[j]]), ignore.case = TRUE, perl = TRUE)
        paste0("https://doi.org/", d)
      } else {
        NA_character_
      }
      if (is.na(addr) || !nzchar(addr)) next
      norm <- tolower(sub("[/.]+$", "", sub("^(?:https?://)?(?:www\\.)?", "", addr, ignore.case = TRUE, perl = TRUE), perl = TRUE))
      if (has_art && grepl(art, norm, fixed = TRUE)) next

      fn <- if (is.na(fnames[[j]])) "" else trimws(fnames[[j]])
      if (nzchar(fn)) {
        is_data <- data_classify_files(basename(fn)) %in% "data"
      } else {
        lbl_s <- if (is.na(labels[[j]])) "" else trimws(labels[[j]])
        cap_s <- if (is.na(captions[[j]])) "" else trimws(captions[[j]])
        desc <- trimws(paste(lbl_s, cap_s))
        is_data <- !nzchar(desc) ||
          grepl("\\bdata", desc, ignore.case = TRUE) ||
          !grepl("\\b(fig(ure)?s?|tables?|appendi(x|ces)|checklists?|protocols?|questionnaires?|prism[a]?|consort|strobe|code|scripts?)\\b",
                 desc, ignore.case = TRUE)
      }
      if (!isTRUE(is_data) || norm %in% seen) next
      seen <- c(seen, norm)
      lbl <- if (is.na(labels[[j]])) "" else trimws(labels[[j]])
      entries <- c(entries, if (nzchar(lbl)) paste0(lbl, " (", addr, ")") else addr)
    }
    out[[i]] <- entries
  }
  out
}

#' Whether a data file is among the supplements a publisher's XML lists
#'
#' @param paper a paper object or paperlist object
#' @returns a named logical vector, one value per paper: NA when no
#'   supplement is listed with a file name
#' @noRd
.open_practices_supplement_data <- function(paper) {
  ids <- paper_id(paper)
  files <- tryCatch(supplement_files(paper, lookup = FALSE), error = \(e) NULL)
  out <- stats::setNames(rep(NA, length(ids)), ids)
  if (!is.data.frame(files) || !nrow(files)) return(out)
  files <- files[!is.na(files$file_name) & nzchar(files$file_name), , drop = FALSE]
  is_data <- data_classify_files(basename(files$file_name)) %in% "data"
  for (id in intersect(ids, files$paper_id)) out[[id]] <- any(is_data[files$paper_id == id])
  out
}

# A numbered data file of an article's supplement, as a sentence names it:
# "S1 Data", "S2 Dataset", "Source data 1", "Supplementary Data 3", "Data
# S1", "Dataset S2". A file the authors deposited with the article and
# labelled as data, unlike the supplement in general ("supplemental data for
# this article", "supplementary material").
.open_practices_data_item <- paste0(
  "\\b(S[0-9]+[A-Z]? (Data|Dataset)s?",
  "|(Source|Supplementa(l|ry)|Supporting|Underlying) (Data|Dataset)s? ?S?[0-9]+",
  "|(Data|Dataset)s? ?S[0-9]+|(Data|Dataset) (File|Set) S?[0-9]+)\\b")

# The words that make a sentence about availability one about analysis code. Of
# "analy..." only the nouns count ("the analysis files", "these analyses can be
# found at"), not the verb: "The datasets generated and/or analysed during the
# current study are available ...", the sentence that Springer Nature and other
# publishers give their authors for the data, says nothing about code. The code
# of SPSS is called syntax, and that of Stata a do-file.
# "Codes" are also those of a classification, which the word before them names
# ("country codes", "item meaning codes"): the plural counts only without such a
# word ("data and codes", "the associated codes") or with one about programs.
.open_practices_codes <- paste0(
  "(^|[.,;:(&/]|\\b(and|or|as|with|the|all|any|some|both|our|its|these|their|own|new|",
  "related|relevant|associated|corresponding|accompanying|supporting|underlying|",
  "necessary|required|following|original|full|complete|custom(i[sz]ed)?|in-house|",
  "source|computer|computational|numerical|program(ming)?|simulation|model+ing|",
  "implementation|experiment|",
  "processing|learning|training|evaluation|plotting|replication|reproduction|statistical|",
  "matlab|stata|sas|spss|mplus|stan|java|julia|fortran|c\\+\\+|github))\\s*\\bcodes\\b")
.open_practices_code_words <- c("\\bcode\\b",
                                .open_practices_codes,
                                "\\bsyntax\\b",
                                "\\bdo[- ]?files?\\b",
                                "\\bsoftware\\b",
                                "\\bscript",
                                "\\banaly(sis|ses|tic)",
                                "\\bpython\\b")

# A code that names an entry of a database ("in the Protein Data Bank under
# accession code 9X0E") or of a classification ("ICD-10-CM code") is no analysis
# code, and neither is the syntax that a study is about ("the syntax
# experiments", "data on syntax")
.open_practices_other_code <- paste0(
  "\\b(accession|PDB( ID)?|(ICD|CPT)([- ]?[0-9]+)?(-[A-Z]+)?|diagnosis|billing|postal|zip|QR)\\s+codes?\\b",
  # as in "Diagnostic terminology/codes/system"
  "|\\bcodes(?=/)",
  # only when the entry follows ("under code 7XYZ", "under the code
  # 10.5061/dryad.1ab"), not a version ("our open-access code v1.0 is available")
  "|\\b(access|entry|identification|under|under the|with the)\\s+codes?:?\\s+",
  "(?!(v[0-9]{1,2}|[0-9]{1,2}[.][0-9]{1,3})([.][0-9]{1,3}){0,2}(?![.]?[\\w/]))(?=[\\w-]*[0-9])",
  "|\\bsyntax\\s+(experiment|stud(y|ies)|task|test|trial|condition|stimul|item|sentence|measure|score)|\\bon\\s+syntax\\b")

#' Whether a sentence is about analysis code
#'
#' @param text the sentences
#' @returns logical, per sentence
#' @noRd
.open_practices_names_code <- function(text) {
  text <- gsub(.open_practices_other_code, " ", text, ignore.case = TRUE, perl = TRUE)
  grepl(paste(.open_practices_code_words, collapse = "|"), text, ignore.case = TRUE) |
    # a capital R only: ignoring case, the statistic "r(68) = .58" counted as
    # code (U107)
    grepl("\\bR\\b", text)
}

# The places a sentence can name for data, code or materials, in the order in
# which they decide the answer for a paper:
# - "repository";
# - "supplement_data": a numbered data file of the supplement ("The data
#   underlying this figure can be found in S1 Data", "Source data 1"), a
#   file the authors deposited with the article and labelled as data;
# - "third_party": data of others, which the authors used or which someone
#   else holds ("downloaded from", "owned by", "used under licence");
# - "on_request";
# - "not_shared": the sentence says the data are not available or shared;
# - "supplement": in the article or its supplement, without a data file
#   named (also the publisher's sentence for any supplement, whose only link
#   leads to the article itself);
# - "later": promised, also in a named repository when no link is given;
# - "no_data": the article has no data of its own.
.open_practices_kinds <- c("repository", "supplement_data", "third_party", "on_request",
                           "not_shared", "supplement", "later", "no_data")

#' Whether a sentence offers something on request
#'
#' Also "on a reasonable request" and "on the reasonable request", which the
#' words in between kept from being found; ignoring case ("ON REQUEST", U107).
#' Not a sentence that says the opposite ("Individual data are not available
#' on request due to the ethics agreement term", #750): the denial must stand
#' directly before the request, as "not publicly available, but available on
#' request" is an offer.
#'
#' @param text the sentences
#' @returns logical, per sentence
#' @noRd
.open_practices_on_request <- function(text) {
  denied <- paste0(
    "\\b(not|cannot|can't|can not|unable to|no longer|never)\\s+(be\\s+)?(made\\s+)?",
    "(publicly\\s+|openly\\s+)?(available|accessible|provided|shared|share|released|given|obtained)",
    "\\s+(even\\s+)?(up)?(", .open_practices_request, ")")
  grepl(.open_practices_request, text, ignore.case = TRUE) & !grepl(denied, text, ignore.case = TRUE)
}

# Something is offered on request: the word itself, with up to three words
# before it ("on reasonable written request"); the data are to be had from
# the authors, also when no request is named ("will be made available by the
# authors, without undue reservation"); or the reader is told whom to ask
.open_practices_request <- paste0(
  "(on|by)\\s+(\\w+\\s+){0,3}request",
  "|\\brequested from\\b",
  "|\\b(available|obtained|obtainable|provided|shared|accessible|accessed)\\s+(by|from|through|via)\\s+the\\s+",
  "(corresponding\\s+|first\\s+|lead\\s+|senior\\s+|study\\s+)?(authors?|investigators?|research team)\\b",
  "|\\brequests?\\s+(to\\s+access|for)\\b[^.]{0,60}\\b(directed|addressed|sent|made|submitted)\\s+to\\b",
  "|\\b(by|upon)\\s+contacting\\b",
  "|\\bcontact(ing)?\\s+the\\s+(corresponding\\s+|first\\s+|lead\\s+|senior\\s+)?authors?\\b")

# A sentence that denies that data are available or shared: a word of denial
# shortly before a word of availability, or restrictions that apply
.open_practices_denial <- paste0(
  "\\b(not(?! only)|cannot|can't|can not|unable|no longer|never|nor)\\b[^.;]{0,50}",
  "\\b(availab|accessib|share\\b|shared|sharing|provided|deposit|releas|disclos|public)",
  "|\\brestrictions? appl",
  "|\\bno (additional |further |other |more )?(data|datasets?|data sets?) (are|is|will be|were) (made )?(available|shared)\\b")

# Data of others: the authors got the data from a source, or someone else
# holds them and decides who gets them
.open_practices_third_party <- paste0(
  # what the authors did, not what a reader can do ("can be retrieved from")
  "\\b(was|were|been|we|authors) (downloaded|retrieved|sourced) from\\b",
  "|\\bpublicly available (data|datasets?|data sets?|databases?)\\b",
  "|\\bpreviously published (data|datasets?|data sets?)\\b",
  "|\\bthird[- ]part(y|ies)\\b",
  "|\\b(owned|held|managed|maintained|curated|controlled) by\\b|\\bproperty of\\b",
  "|\\bused under licen[cs]e\\b",
  "|\\bdata (owner|custodian|provider|holder|controller)s?\\b",
  "|\\brestrictions? appl(y|ies) to the availability\\b",
  "|\\bappl(y|ication|ications) (to|through|via)\\b",
  "|\\bwith (the )?permission (of|from)\\b",
  "|\\bwe used\\b[^.]{0,60}\\b(data|datasets?|data sets?)\\b[^.]{0,60}\\bfrom\\b")
# "available from Statsbomb": from a named party that is not the authors (the
# capital letter is tested with the case kept)
.open_practices_from_party <- paste0(
  "\\b[Aa]vailable from (the )?(?!Corresponding|Authors?\\b|First|Senior|Lead|Principal|[A-Z][.])[A-Z]")

# In the article itself or its supplement
.open_practices_in_article <- paste0(
  # "within the paper", "are included in this article"; not any mention of
  # the article ("for replicating the results in this manuscript")
  "\\b(within|(included|contained|presented|present|provided|available|found|reported|given|shown|described|are|is)\\s+in)",
  "\\s+(this|the|our)\\s+(published\\s+|present\\s+|current\\s+|main\\s+)?",
  "(article|paper|manuscript|text)\\b",
  "|\\bsupplementa(l|ry)\\b|\\bsupporting information\\b|\\bappendi(x|ces)\\b|\\badditional files?\\b")

# Promised for later
.open_practices_later <- paste0(
  "\\bwill be (made )?(publicly |openly |freely )?",
  "(available|deposited|shared|released|uploaded|published|archived|stored|posted)\\b",
  "|\\bwill (deposit|share|release|upload|publish|post)\\b",
  "|\\b(up)?on (publication|acceptance)\\b|\\bafter (publication|acceptance)\\b|\\bembargo")

# No data of the article's own: the sentence says so in as many words
.open_practices_no_data_said <- paste0(
  "\\bno (new |original |additional |primary |underlying )?(data|datasets?|data sets?)\\b[^.]{0,30}",
  "\\b(generated|created|collected|analy[sz]ed|produced|used|associated|reported)\\b")
# ... or says that sharing data does not apply
.open_practices_no_data <- paste0(
  .open_practices_no_data_said,
  "|\\bnot applicable\\b",
  "|\\bdoes not (report|contain|include) (any )?(new |original )?data\\b")

# Something else than data is named before the first word of availability
# in the sentence
.open_practices_other_first <- paste0(
  # "access the code" is what the reader does; "access them" is about the data
  "^(?:(?!\\b(availab|deposit|found|access(?!\\s+(the|our|all)\\b)|provid|shar|upload|stor|releas|includ|https?:)).)*",
  # not the supplement ("Supplementary material")
  "\\b(code|codes|scripts?|software|packages?|algorithms?|(?<!supplementary )(?<!supplemental )materials?|",
  "stimuli|questionnaires?|",
  "protocols?|documents?|forms?|pre-?regist\\w*|pre-?print\\w*|analysis plans?)\\b")

# The part of a sentence that says something is not in a repository
.open_practices_denied_repo <- paste0(
  "\\b(not|never|nor)\\s+(?!only\\b)(\\w+\\s+){0,3}",
  "(available|accessible|deposited|shared|stored|archived|uploaded|posted|placed|published|provided)",
  "\\s+(in|on|at|to|through|via)\\s+(a|an|any|the|our)\\s+([\\w-]+\\s+){0,3}(repositor|archive)",
  "[^,;.]*?(?=\\s(but|however|while|whereas)\\b|[,;.]|$)")

# Something is in a repository already
.open_practices_there_already <- paste0(
  "\\b(is|are|was|were|been) (\\w+ly )?",
  "(available|deposited|shared|stored|archived|uploaded|published|in|on|at)\\b",
  "|\\bcan be (\\w+ly )?(found|accessed|downloaded|obtained|viewed)\\b",
  "|\\bwe (have |also )*(deposited|shared|stored|archived|uploaded|published|posted)\\b")

# A reason for not sharing data
.open_practices_reason <- paste0(
  "consent|ethic|privacy|private|confidential|identif|sensitive|commercial|proprietary|",
  "licen[cs]e|legal|agreement|regulation|GDPR|restrict|protect|anonym")

#' The place a sentence names for data, code or materials
#'
#' The tests in order. (1) Data of others, before a repository, so that "we
#' used two datasets (GSE25099, GSE139869) from the GEO database" is not the
#' authors' shared data. (2) A repository: a link, or a repository word in a
#' sentence that denies nothing ("The consent does not open for storage of
#' data in repositories" names no place). A repository that is only promised
#' ("will be deposited in a public repository upon acceptance"), without a
#' link, is "later". (3) A numbered data file of the
#' supplement. (4) A request. (5) A denial. (6) The article or its
#' supplement. (7) Later. (8) No data.
#'
#' @param text the sentences
#' @param is_data whether each sentence is about data (the kinds for data
#'   only are not given to a sentence about code or materials)
#' @param in_repo whether each names a repository (a word, or a finder's link)
#' @param has_link whether each holds a link that does not lead to the article
#' @param own_link whether each holds a link that leads to the article itself
#' @returns one of `.open_practices_kinds` per sentence, or NA
#' @noRd
.open_practices_sentence_kind <- function(text, is_data, in_repo, has_link, own_link) {
  if (!length(text)) return(character(0))
  has <- function(pattern, ...) grepl(pattern, text, ..., perl = TRUE)
  request <- .open_practices_on_request(text)
  denial <- has(.open_practices_denial, ignore.case = TRUE) & !request
  third <- is_data & (has(.open_practices_third_party, ignore.case = TRUE) |
                        (has(.open_practices_from_party) & !in_repo)) &
    # "we share the data set we analyzed at the OSF" is the authors', also
    # when the data came from others
    !(in_repo & has(paste0("\\bwe (have |also )*(share|shared|deposit|deposited|upload|uploaded|post|posted)\\b",
                           "((?!\\b(code|scripts?|syntax|materials?)\\b)[^.;]){0,30}\\bdata"), ignore.case = TRUE))
  out <- rep(NA_character_, length(text))
  set <- function(which, kind) out[is.na(out) & which] <<- kind
  # first of all a sentence that says no data were produced: "Data sharing
  # does not apply to this article as no datasets were generated" is neither
  # data of others ("apply to") nor data in the article ("this article")
  set(is_data & has(.open_practices_no_data_said, ignore.case = TRUE) & !in_repo, "no_data")
  set(third, "third_party")
  set(in_repo & !has_link & !request & has(.open_practices_later, ignore.case = TRUE) &
        !has(.open_practices_there_already, ignore.case = TRUE), "later")
  set(in_repo & (has_link | !denial), "repository")
  set(is_data & has(.open_practices_data_item, ignore.case = TRUE), "supplement_data")
  set(request, "on_request")
  set(is_data & denial, "not_shared")
  set(own_link | (is_data & has(.open_practices_in_article, ignore.case = TRUE)), "supplement")
  set(is_data & has(.open_practices_later, ignore.case = TRUE), "later")
  set(is_data & has(.open_practices_no_data, ignore.case = TRUE), "no_data")
  out
}

#' The sentences of a paper's data availability statement
#'
#' The sentences of a section typed as data availability; for a paper without
#' such a section, the statement the publisher's XML declares
#' (`info$data_availability`), divided into sentences.
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame with a row per sentence: `paper_id`, `text_id` (NA
#'   for a declared statement that is not in the text) and `text`
#' @noRd
.open_practices_data_statement <- function(paper, use_bibr = FALSE) {
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  ids <- paper_id(paper)
  rows <- lapply(seq_along(papers), function(i) {
    p <- papers[[i]]
    se <- p$section
    tx <- p$text
    if (is.data.frame(se) && is.data.frame(tx) && "section_type" %in% names(se)) {
      # also a section under an open-practices heading ("Research
      # Transparency Statement", "Open Practices Statement"), which the
      # reader leaves among the sections of the text
      by_heading <- vapply(se$header, function(h) identical(.jats_extra_statement(h), "open_practices"), logical(1))
      in_statement <- tx$section_id %in%
        se$section_id[se$section_type %in% "data_availability" | by_heading]
      if (any(in_statement))
        return(data.frame(paper_id = ids[[i]], text_id = tx$text_id[in_statement],
                          text = tx$text[in_statement]))
    }
    declared <- as.character(p$info[["data_availability"]] %||% NA_character_)[1]
    if ((is.na(declared) || !nzchar(trimws(declared))) && isTRUE(use_bibr)) {
      declared <- as.character(p$info[["open_practices_statement"]] %||% NA_character_)[1]
    }
    if (is.na(declared) || !nzchar(trimws(declared))) return(NULL)
    sentences <- trimws(strsplit(declared, "(?<=[.!?])\\s+(?=[A-Z])", perl = TRUE)[[1]])
    data.frame(paper_id = ids[[i]], text_id = NA_integer_, text = sentences[nzchar(sentences)])
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(data.frame(paper_id = character(0), text_id = integer(0), text = character(0)))
  do.call(rbind, rows)
}

#' The sentences in which a repository finder finds a link
#'
#' The finders of `.repository_links()` are run on the given sentences only.
#' A Handle is left out (it must be asked on the web where it leads), and so
#' is an R package on CRAN (a package the paper uses is not shared code).
#'
#' @param paper a paper object or paperlist object
#' @param sentences a table of sentences with `paper_id` and `text_id`
#' @returns the sentences with such a link, each as "<paper_id> <text_id>"
#' @noRd
.open_practices_repo_sentences <- function(paper, sentences) {
  if (!nrow(sentences)) return(character(0))
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  ids <- paper_id(paper)
  # each paper with only these sentences, and the links marked in them
  small <- lapply(seq_along(papers), function(i) {
    p <- papers[[i]]
    keep <- sentences$text_id[sentences$paper_id %in% ids[[i]]]
    if (!length(keep) || !is.data.frame(p$text)) return(NULL)
    p$text <- p$text[p$text$text_id %in% keep, , drop = FALSE]
    if (is.data.frame(p$url) && "text_id" %in% names(p$url))
      p$url <- p$url[p$url$text_id %in% keep, , drop = FALSE]
    if (is.data.frame(p$supplement) && "text_id" %in% names(p$supplement))
      p$supplement <- p$supplement[p$supplement$text_id %in% keep, , drop = FALSE]
    p
  })
  small <- small[!vapply(small, is.null, logical(1))]
  if (!length(small)) return(character(0))
  found <- tryCatch(.repository_links(if (length(small) == 1) small[[1]] else paperlist(small),
                                      except = c("handle", "cran")),
                    error = \(e) list())
  lower <- tolower(sentences$text)
  out <- character(0)
  for (links in found) {
    if (!is.data.frame(links) || !nrow(links)) next
    pid <- as.character(links[["paper_id"]] %||% rep(NA_character_, nrow(links)))
    if (length(small) == 1) pid[is.na(pid)] <- small[[1]]$paper_id
    tid <- links[["text_id"]] %||% rep(NA_integer_, nrow(links))
    out <- c(out, paste(pid, tid)[!is.na(tid)])
    # a finder lists a link once per paper: the other sentences that hold it
    # are found by the link itself, or its accession number
    for (col in intersect(c("href", "accession"), names(links))) {
      v <- tolower(as.character(links[[col]]))
      for (k in which(!is.na(v) & nchar(v) > 5)) {
        hit <- sentences$paper_id %in% pid[[k]] & grepl(v[[k]], lower, fixed = TRUE)
        out <- c(out, paste(sentences$paper_id, sentences$text_id)[hit])
      }
    }
  }
  unique(out)
}

#' The open-science badges a publisher's XML declares
#'
#' From the paper's subject table (bibr export schema 12.6), where the terms
#' of the scheme "open-science-badge" are the badges the journal awarded.
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame with a row per paper: `paper_id`, `badge_data`,
#'   `badge_materials` and `badge_prereg` (TRUE or FALSE for a paper read
#'   from a publisher's XML, else NA)
#' @noRd
.open_practices_badges <- function(paper) {
  ids <- paper_id(paper)
  out <- data.frame(paper_id = ids, badge_data = NA, badge_materials = NA, badge_prereg = NA)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  for (i in seq_along(papers)) {
    s <- papers[[i]]$subject
    if (!is.data.frame(s) || !all(c("scheme", "term") %in% names(s))) next
    # only a publisher's XML can declare a badge: a paper read from a PDF or
    # a Word file has the same, empty, table and does not say
    if (!isTRUE(papers[[i]]$info[["input_format"]] %in% c("jats", "xml"))) next
    # the badge's code ("open-data") or its name ("Open Data")
    b <- tolower(paste(s$term, s$code %||% "")[s$scheme %in% "open-science-badge"])
    out$badge_data[i] <- any(grepl("data", b))
    out$badge_materials[i] <- any(grepl("material", b))
    out$badge_prereg[i] <- any(grepl("prereg", b))
  }
  out
}

#' The article's licence and declared author contributions
#'
#' Two things an article can be open about, each from what the article
#' declares (a paper read from a publisher's XML) and from its text (its
#' peer review is the peer_review module's):
#' \itemize{
#'   \item licence: the licence the publisher declares; open when it is a
#'     Creative Commons licence or a public-domain dedication;
#'   \item author contributions: roles declared per author, or a section
#'     whose heading names the authors' contributions; in CRediT when the
#'     roles are declared in that vocabulary, or the section uses at least
#'     two of its 14 role names, one of them a name that other lists of
#'     contributions do not use ("data curation", not "supervision").
#' }
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame with a row per paper: `paper_id`, `license` (its
#'   short name),
#'   `license_url`, `license_open` (NA without a declared licence),
#'   `contributions`, `contributions_credit` and `contributions_source`; a
#'   source is "text", "metadata" or "both", NA when neither found it
#' @noRd
.open_practices_indicators <- function(paper) {
  ids <- paper_id(paper)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  source_of <- function(text, meta) {
    if (text && meta) "both" else if (meta) "metadata" else if (text) "text" else NA_character_
  }
  rows <- lapply(seq_along(papers), function(i) {
    p <- papers[[i]]
    lic <- .article_license(p)
    con <- .contributions_declared(p)
    data.frame(
      paper_id = ids[[i]],
      license = lic$name, license_url = lic$url, license_open = lic$open,
      contributions = con$meta || con$text,
      contributions_credit = con$credit,
      contributions_source = source_of(con$text, con$meta))
  })
  do.call(rbind, rows)
}

#' The licence an article declares
#'
#' @param p a paper object
#' @returns a list: `url`, `name` (the short name of a Creative Commons
#'   licence, "CC BY 4.0"; else NA) and `open` (TRUE for a Creative Commons
#'   licence or a public-domain dedication, FALSE for another licence, NA
#'   when the article declares none)
#' @noRd
.article_license <- function(p) {
  url <- p$info[["license_url"]] %||% NA_character_
  url <- as.character(url)[1]
  if (is.na(url) || !nzchar(url)) return(list(url = NA_character_, name = NA_character_, open = NA))
  cc <- regmatches(url, regexec("creativecommons\\.org/(licenses|publicdomain)/([a-z-]+)(/([0-9.]+))?", tolower(url)))[[1]]
  if (!length(cc)) return(list(url = url, name = NA_character_, open = FALSE))
  kind <- if (cc[2] == "publicdomain") if (cc[3] == "zero") "CC0" else "Public Domain Mark" else paste("CC", toupper(cc[3]))
  list(url = url, name = trimws(paste(kind, cc[5])), open = TRUE)
}

# The 14 roles of the CRediT taxonomy (https://credit.niso.org)
.credit_role_names <- c(
  "conceptuali[sz]ation", "data curation", "formal analysis", "funding acquisition",
  "investigation", "methodology", "project administration", "resources", "software",
  "supervision", "validation", "visuali[sz]ation", "writing.{1,5}original draft",
  "writing.{1,5}review (and|&) editing")

#' Whether an article declares its authors' contributions
#'
#' @param p a paper object
#' @returns a list: `meta` (roles declared per author in the CRediT
#'   vocabulary), `text` (a section whose heading names the authors'
#'   contributions) and `credit` (the roles are CRediT's: declared so, or the
#'   section uses at least two of its role names, one of them a name that
#'   other lists of contributions do not use)
#' @noRd
.contributions_declared <- function(p) {
  au <- p$author
  meta <- is.data.frame(au) && "credit_roles" %in% names(au) && any(lengths(au$credit_roles) > 0)
  text <- FALSE
  credit_text <- FALSE
  se <- p$section
  tx <- p$text
  if (is.data.frame(se) && nrow(se) && is.data.frame(tx) && "section_id" %in% names(tx)) {
    by_heading <- vapply(se$header, function(h) identical(.statement_heading(h), "contribution"), logical(1))
    is_con <- se$section_type %in% "author_contributions" | by_heading
    if (any(is_con)) {
      text <- TRUE
      words <- tolower(paste(tx$text[tx$section_id %in% se$section_id[is_con]], collapse = " "))
      role <- vapply(.credit_role_names, grepl, logical(1), x = words, perl = TRUE)
      # "methodology", "supervision", "resources", "software", "investigation",
      # "validation" and "visualization" are in other lists of contributions too
      credit_text <- sum(role) >= 2 && any(role[c(1:4, 7, 13:14)])
    }
  }
  list(meta = meta, text = text, credit = meta || credit_text)
}
