#' Open Practices Check
#'
#' @description
#' This module searches for open data, code, materials, and registration statements.
#'
#' @details
#' It is much faster than the previous ODDPub version of this module, and has a lower false negative rate, but also a higher false positive rate.
#'
#' For a paper read from a publisher's XML, the summary table also gives the open-science badges the journal awarded (`badge_data`, `badge_materials`, `badge_prereg`); they are NA for a paper read from a PDF.
#'
#' The summary table also says under which licence the article is published (`license`, `license_open`, which is TRUE for every Creative Commons licence, also one with NC or ND), and whether the authors' contributions are declared, and in the CRediT taxonomy (`contributions`, `contributions_credit`; from what the article declares, from its text, or from both: `contributions_source`). Whether the peer review is public is the peer_review module's.
#'
#' A link to the article itself (an address that holds the article's own DOI, or one the publisher's XML lists as a supplement) is not a repository; a repository is found by its words, or by a link that the finders of repo_check recognise (not an R package on CRAN). Some DOIs show their repository only when they are looked up on the internet (at DataCite, doi.org or hdl.handle.net); such a DOI does not count when these do not answer. Each sentence in the table has a `sharing` category: one of the kinds listed below for the data availability statement, from "repository" to "no_data", or NA when it names no place ("supplement_data" means that it names a numbered data file of the supplement, such as "S1 Data"). Data count as shared in a repository or as a data file of the supplement. The summary table gives the answer per paper (`data_sharing`, `code_sharing`, `materials_sharing`) and whether a data file is among the supplements the publisher's XML lists (`supplement_data_file`). A paper whose data are available only on request is red; one that also promises a repository is not.
#'
#' The data availability statement of the article (the sentences of a section of that type, or the statement the publisher's XML declares) is sorted into one kind, `data_statement_kind`: "repository", "supplement_data", "third_party" (the data come from, or are held by, someone else), "on_request", "not_shared", "supplement" (in the article or its supplement), "later", "no_data" (the article has no data of its own), "other" (none of these) or "none" (no statement). `data_statement` holds its text, and `data_statement_reason` says whether a statement of kind "not_shared" or "third_party" gives a reason. When an article has a statement, the statement alone decides whether the data are only on request (`data_on_request`). A statement that the data are not shared, and an article without a statement, do not change the colour.
#'
#' @keywords general
#'
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param use_bibr logical; when `TRUE`, respects confident bibr
#'   `info$paper_type` classifications for non-research articles (`commentary`,
#'   `corrigendum`, `erratum`, `retraction`) and falls back to bibr 12.6
#'   `info$open_practices_statement` when no data availability statement is
#'   present (opt-in pending validation; default `FALSE`)
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
open_practices <- function(paper, use_bibr = FALSE, llm = llm_use()) {
  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # search for words associated with shared data, code, materials or reg

  ## patterns ----
  # also "on a reasonable request" and "on the reasonable request", which the
  # words in between kept from being found (#750)
  # and the other ways a sentence offers something on request
  # (.open_practices_request)
  on_request <- .open_practices_request
  availability <- c("\\bavailab",
                    "\\bsupplement",
                    "\\barchive",
                    # "have been deposited in the Protein Data Bank" (#755)
                    "\\bdeposit",
                    "\\baccess",
                    "\\bshare",
                    "\\bonline\\b",
                    "\\bfound\\b",
                    "\\bfind\\b",
                    "\\bdetailed\\b",
                    "\\bsee\\b")
  repo_words <- c("http", # url
                  "repositor",
                  "archive",
                  #"\\b\\d{4}\\b", # year in a citations
                  "\\bosf\\b",
                  "open science framework",
                  "researchbox",
                  "zenodo",
                  "github",
                  "figshare",
                  "datadryad",
                  "kaggle",
                  "mendeley",
                  "ldbase",
                  "ukbiobank",
                  "ukdataservice",
                  "dataverse",
                  "clinicalstudydatarequest",
                  "ourworldindata",
                  on_request)

  # A printed doi: or www. address can name a location without a scheme.
  # Require a sharing clause, excluding survey hosts and figure or citation
  # DOIs. As with http, the address alone is no evidence of a repository.
  bare_address <- "\\b(doi:\\s*10[.][0-9]{4,9}/[a-z0-9]|www[.][a-z0-9-]+[.][a-z])"
  bare_share <- paste0(
    "\\b(data(sets?)?|code|scripts?|software|materials?|questionnaires?|instruments?)\\b",
    "[^.;!?]{0,90}\\b(available|accessible|deposited|(can|may) be (accessed|downloaded|obtained|found))\\b",
    "[^.;!?]{0,45}\\b(at|from|via|on|through|in)\\b[^.;!?]{0,80}", bare_address
  )
  bare_prereg <- paste0("\\bpre-?regist(ered|ration)\\s+(on|at|via)\\s+", bare_address)

  data_words <- c("data")
  materials_words <- c("\\bmaterials?\\b",
                       "\\bquestionnaires?\\b",
                       "\\binstruments?\\b",
                       "\\bfigures?\\b",
                       "\\bplots?\\b")
  # omit "supplemental material"?
  prereg_words <- c("pre-?regist",
                    "aspredicted")
  # sentences that say data, code or materials are available ...
  data <- paper |>
    text_search(data_words) |>
    text_search(availability)
  code <- text_search(paper, availability)
  code <- code[.open_practices_names_code(code$text), , drop = FALSE]
  materials <- paper |>
    text_search(materials_words) |>
    text_search(availability)

  # ... and where: a repository word, a link one of the repository finders
  # recognises (.repository_links(), the list repo_check reads from), or a
  # numbered data file of the supplement. The finders see what the words
  # miss: "The underlying data can be found at doi:10.5061/dryad.qd4vd71"
  # has no web address, and "at GEO under accession number GSE153232" names
  # the repository by a number. They are run on these sentences only, as on
  # the whole paper they doubled the time the module takes.
  key <- function(x) paste(x$paper_id, x$text_id)
  # the sentences of the data availability statement (#750), which are
  # sorted into a kind below, are given to the finders too
  statement <- .open_practices_data_statement(paper, use_bibr = isTRUE(use_bibr))
  candidates <- dplyr::distinct(dplyr::bind_rows(
    data, code, materials,
    statement[!is.na(statement$text_id), c("paper_id", "text_id", "text"), drop = FALSE]))
  linked <- .open_practices_repo_sentences(paper, candidates)
  named_item <- function(x) grepl(.open_practices_data_item, x$text, ignore.case = TRUE)
  with_place <- function(x, items = FALSE) {
    bare <- grepl(bare_share, x$text, ignore.case = TRUE, perl = TRUE)
    dplyr::bind_rows(text_search(x, repo_words),
                     x[key(x) %in% linked | bare | (items & named_item(x)), , drop = FALSE]) |>
      dplyr::distinct()
  }
  data <- with_place(data, items = TRUE)
  data$data <- rep(TRUE, nrow(data))
  code <- with_place(code)
  code$code <- rep(TRUE, nrow(code))
  materials <- with_place(materials)
  materials$materials <- rep(TRUE, nrow(materials))

  prereg <- paper |>
    text_search(prereg_words) |>
    text_search("non-?pre-?regist", exclude = TRUE) |>
    text_search("\\b(not|neither|nor|never)\\s+(been\\s+)?((formally|officially|publicly)\\s+)?pre-?regist", exclude = TRUE) |>
    text_search(c(repo_words, bare_prereg))
  prereg$prereg <- TRUE

  # table ----
  # put in a sensible naming scheme and order
  by <- setdiff(names(code), "code")
  table <- dplyr::full_join(data, code, by = by) |>
    dplyr::full_join(materials, by = by) |>
    dplyr::full_join(prereg, by = by)
  # replace NAs with FALSE
  table$data[is.na(table$data)] <- FALSE
  table$code[is.na(table$code)] <- FALSE
  table$materials[is.na(table$materials)] <- FALSE
  table$prereg[is.na(table$prereg)] <- FALSE

  # flag on_request
  # ignoring case, as the repository search does: "ON REQUEST" passed that
  # search but was not flagged (U107)
  # not a sentence that says the opposite ("Individual data are not available
  # on request due to the ethics agreement term", #750)
  table$on_request <- .open_practices_on_request(table$text)

  # re-order by paper_id (same as paper) and text_id (inc)
  paper_ids <- paper_id(paper)
  table$paper_id <- factor(table$paper_id, paper_ids)
  table <- dplyr::arrange(table, paper_id, text_id)
  table$paper_id <- as.character(table$paper_id)

  # summary_table ----
  # sentences that only matched repo_words because of "on request"
  # are flagged in the table, but do not count as open sharing.
  # Nor does a link that leads to the article itself: any web address was
  # taken as a repository, so the sentence a publisher adds to every article
  # with a supplement ("Supplemental data for this article can be accessed
  # online at https://doi.org/<the article's DOI>") counted as openly shared
  # data, for 282 of the 394 "open data" articles of the Journal of Sports
  # Sciences (#751). A link leads to the article when its address holds the
  # article's own DOI, or is one the publisher's XML lists as a supplement
  # (.open_practices_own_links()); the words of the sentence do not matter.
  without_own <- .open_practices_without_own_links(table$text, table$paper_id, paper)
  # A web address alone is no repository either: the address of the form to
  # request access counted as one. A repository is one that is named (the
  # words above) or one whose link a finder recognises.
  # A Handle is the lasting address of an item in a repository (the finder
  # for Handles is not run here, so the address itself is the sign).
  known_repo <- paste(c(setdiff(repo_words, c(on_request, "http")), "hdl[.]handle[.]net/"),
                      collapse = "|")
  in_repo <- grepl(known_repo, without_own, ignore.case = TRUE)
  in_repo <- in_repo | key(table) %in% linked

  # where each sentence says the data, code or materials are
  # (.open_practices_kinds, see .open_practices_sentence_kind()); NA for a
  # sentence that names no place
  kinds <- .open_practices_kinds
  sentence_kind <- function(x, is_data) {
    without <- .open_practices_without_own_links(x$text, x$paper_id, paper)
    by_finder <- !is.na(x$text_id) & key(x) %in% linked
    .open_practices_sentence_kind(
      x$text, is_data = is_data,
      in_repo = by_finder | grepl(known_repo, without, ignore.case = TRUE),
      has_link = by_finder | grepl("https?://|www[.]", without, ignore.case = TRUE),
      own_link = !is.na(x$text) & without != x$text)
  }
  table$sharing <- sentence_kind(table, table$data)
  table$sharing[table$prereg & !(table$data | table$code | table$materials)] <- NA_character_
  # data of others, which the authors used, are not the authors' shared data
  in_repo <- in_repo & !(table$data & table$sharing %in% "third_party" &
                           !(table$code | table$materials))
  # nor is a repository that is only promised, or one that the sentence denies
  affirmed <- gsub(.open_practices_denied_repo, "", without_own, ignore.case = TRUE, perl = TRUE)
  in_repo <- in_repo & !table$sharing %in% "later" &
    (key(table) %in% linked | grepl(paste0("https?://|", known_repo), affirmed, ignore.case = TRUE))
  # the answer for a paper, in the order of `kinds`: a request comes before
  # the supplement, as the publisher's sentence about the supplement stands
  # in every article that has one
  best <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) NA_character_ else kinds[min(match(x, kinds))]
  }

  summary_table <- table |>
    dplyr::mutate(.in_repo = in_repo) |>
    summarise(data_open = any(data & sharing %in% c("repository", "supplement_data")),
              code_open = any(code & .in_repo),
              materials_open = any(materials & .in_repo),
              prereg_open = any(prereg),
              on_request = any(on_request),
              data_sharing = best(sharing[data]),
              code_sharing = best(sharing[code]),
              materials_sharing = best(sharing[materials]),
              data_statements = list(unique(text[data])),
              code_statements = list(unique(text[code])),
              materials_statements = list(unique(text[materials])),
              prereg_statements = list(unique(text[prereg])),
              .by = paper_id)
  # one row per paper: a paper without a flagged sentence had none, so a
  # list with one such paper was reported as a single paper, and those
  # papers did not count as "neither" (U106)
  summary_table <- dplyr::left_join(data.frame(paper_id = paper_ids),
                                    summary_table, by = "paper_id")
  for (col in c("data_open", "code_open", "materials_open", "prereg_open", "on_request"))
    summary_table[[col]][is.na(summary_table[[col]])] <- FALSE
  for (col in c("data_statements", "code_statements", "materials_statements", "prereg_statements"))
    summary_table[[col]][vapply(summary_table[[col]], is.null, logical(1))] <- list(character(0))
  data_na <- sapply(summary_table$data_statements, length) == 0
  summary_table$data_statements[data_na] <- NA_character_
  code_na <- sapply(summary_table$code_statements, length) == 0
  summary_table$code_statements[code_na] <- NA_character_
  materials_na <- sapply(summary_table$materials_statements, length) == 0
  summary_table$materials_statements[materials_na] <- NA_character_
  prereg_na <- sapply(summary_table$prereg_statements, length) == 0
  summary_table$prereg_statements[prereg_na] <- NA_character_

  # whether a data file is among the supplements the publisher's XML lists
  # (NA when it lists none, as for a paper read from a PDF). A paper that
  # points to its supplement, and says nothing of a request, has shared data
  # when the supplement holds a data file.
  summary_table$supplement_data_file <-
    unname(.open_practices_supplement_data(paper)[summary_table$paper_id])
  by_file <- summary_table$data_sharing %in% "supplement" & summary_table$supplement_data_file %in% TRUE
  summary_table$data_sharing[by_file] <- "supplement_data"
  summary_table$data_open[by_file] <- TRUE

  # the data availability statement ----
  # What the article's own statement says about its data (#750), sorted into
  # one kind: the kinds of a sentence, "other" for a statement that names
  # none of them, and "none" for an article without a statement. Before, a
  # statement that the data are not shared, or are in the article, was not
  # recognised at all, as it names no repository; "we did not detect open
  # sharing" hid the difference between authors who explain why the data
  # cannot be shared and authors who say nothing.
  statement$kind <- sentence_kind(statement, rep(TRUE, nrow(statement)))
  # a sentence of the statement in which something else than data (code,
  # materials, a preregistration, documents) is the thing said to be
  # available says nothing about the data ("The RetroFit code is freely
  # available on GitHub" after "data are available from the corresponding
  # author"; "The study protocol and consent forms are available on
  # request"): it is named before the first word of availability, so
  # "deposited in the PDB with the accession codes" and "the files are in
  # Zenodo, and the MATLAB codes on request" stay
  statement$kind[grepl(.open_practices_other_first, statement$text, ignore.case = TRUE, perl = TRUE) &
                   !grepl("\\bdata", statement$text, ignore.case = TRUE)] <- NA_character_
  summary_table$data_statement <- NA_character_
  summary_table$data_statement_kind <- "none"
  summary_table$data_statement_reason <- NA
  for (i in seq_len(nrow(summary_table))) {
    st <- statement[statement$paper_id %in% summary_table$paper_id[[i]], , drop = FALSE]
    if (!nrow(st)) next
    summary_table$data_statement[[i]] <- paste(st$text, collapse = " ")
    kind <- best(st$kind)
    if (kind %in% "supplement" && summary_table$supplement_data_file[[i]] %in% TRUE) kind <- "supplement_data"
    summary_table$data_statement_kind[[i]] <- if (is.na(kind)) "other" else kind
    # whether a statement that does not share the data says why
    if (kind %in% c("not_shared", "third_party"))
      summary_table$data_statement_reason[[i]] <-
        any(grepl(.open_practices_reason, st$text, ignore.case = TRUE))
  }
  # the statement, when there is one, decides whether the data are only on
  # request: a sentence elsewhere in the text may be about other data ("...
  # companies are required to share this information on request")
  has_statement <- !summary_table$data_statement_kind %in% "none"
  # a repository the statement names counts as shared data, also when the
  # sentence has none of the words the search above looks for ("All
  # sequencing files can be obtained from GEO under accession GSE298325")
  by_statement <- summary_table$data_statement_kind %in% c("repository", "supplement_data")
  summary_table$data_open[by_statement] <- TRUE
  # a recognised data repository link surfaced in paper$supplement (e.g. bibr
  # v13 supplement[].url pointing to OSF/Zenodo/Figshare/Dryad), when no
  # statement denies or restricts sharing
  supp_repos <- .open_practices_supplement_repos(paper)
  has_supp_repo <- vapply(summary_table$paper_id, function(pid) length(supp_repos[[pid]]) > 0L, logical(1))
  by_supp_repo <- !summary_table$data_open & has_supp_repo &
    summary_table$data_statement_kind %in% c("none", "other", "supplement") &
    !(summary_table$data_statement_kind %in% "none" &
        summary_table$data_sharing %in% c("on_request", "not_shared", "third_party", "no_data", "later"))
  summary_table$data_open[by_supp_repo] <- TRUE
  summary_table$data_sharing[
    by_supp_repo & (is.na(summary_table$data_sharing) | summary_table$data_sharing %in% "supplement")
  ] <- "repository"
  summary_table$data_on_request <- ifelse(has_statement,
                                          summary_table$data_statement_kind %in% "on_request",
                                          summary_table$data_sharing %in% "on_request")
  # not only on request when the article promises a repository as well
  promised <- table$data & table$sharing %in% "later" & grepl(known_repo, without_own, ignore.case = TRUE)
  summary_table$data_on_request <- summary_table$data_on_request &
    !summary_table$paper_id %in% table$paper_id[promised]

  # the badges the publisher awarded ----
  # A publisher's XML declares the open-science badges of an article (Open
  # Data, Open Materials, Preregistered; Psychological Science and other
  # journals that award them): what the journal itself checked, next to what
  # the search above found in the text. TRUE or FALSE for a paper read from a
  # publisher's XML, NA for one read from a PDF, which does not say.
  badges <- .open_practices_badges(paper)
  k <- match(summary_table$paper_id, badges$paper_id)
  summary_table$badge_data <- badges$badge_data[k]
  summary_table$badge_materials <- badges$badge_materials[k]
  summary_table$badge_prereg <- badges$badge_prereg[k]
  # What the publisher declares wins over a search that found nothing: a
  # badge counts as shared data, materials or a preregistration also when no
  # sentence was found. The reverse stays as it is: a sentence without a
  # badge is the search's answer alone. `*_source` says where each answer is
  # from: "text", "metadata" (the badge) or "both"; NA when neither found it.
  source_of <- function(text, meta) {
    ifelse(text & meta %in% TRUE, "both",
           ifelse(meta %in% TRUE, "metadata", ifelse(text, "text", NA_character_)))
  }
  summary_table$data_source <- source_of(summary_table$data_open, summary_table$badge_data)
  summary_table$materials_source <- source_of(summary_table$materials_open, summary_table$badge_materials)
  summary_table$prereg_source <- source_of(summary_table$prereg_open, summary_table$badge_prereg)
  summary_table$data_open <- summary_table$data_open | summary_table$badge_data %in% TRUE
  # a badge without a sentence: the journal checked that the data are shared
  summary_table$data_sharing[summary_table$data_source %in% "metadata"] <- "repository"
  summary_table$materials_sharing[summary_table$materials_source %in% "metadata"] <- "repository"
  summary_table$materials_open <- summary_table$materials_open | summary_table$badge_materials %in% TRUE
  summary_table$prereg_open <- summary_table$prereg_open | summary_table$badge_prereg %in% TRUE

  # the article's licence, author contributions ----
  # Two more things an article can be open about (see
  # .open_practices_indicators()): columns of the summary table and lines of
  # a single paper's report. They do not change the traffic light.
  indicators <- .open_practices_indicators(paper)
  k <- match(summary_table$paper_id, indicators$paper_id)
  for (col in setdiff(names(indicators), "paper_id")) summary_table[[col]] <- indicators[[col]][k]

  # a notice about another article (a correction, a retraction) reports no
  # study: without shared data or code it is "na" (see .paper_notice()); in a
  # list such a notice is not counted with the papers that shared neither
  notice <- .paper_notice(paper)
  if (isTRUE(use_bibr)) {
    notice <- .paper_notice_with_bibr(paper, notice, .PAPER_NO_RESEARCH)
  }
  summary_table$notice <- unname(notice[summary_table$paper_id])
  notice_neither <- !is.na(summary_table$notice) & !summary_table$data_open & !summary_table$code_open

  # traffic_light ----
  # summary_text ----
  if (nrow(summary_table) > 1) {
    tl <- "info"
    # summary for a paperlist
    summary_text <- sprintf(
      "%d paper%s shared both data and code, %d only data, %d only code, and %d neither.",
      sum(summary_table$data_open & summary_table$code_open),
      plural(sum(summary_table$data_open & summary_table$code_open)),
      sum(summary_table$data_open & !summary_table$code_open),
      sum(!summary_table$data_open & summary_table$code_open),
      sum(!summary_table$data_open & !summary_table$code_open & !notice_neither)
    )
    # with use_bibr, a commentary is among them, which is no notice
    comments <- any(summary_table$notice[notice_neither] %in% "a commentary")
    if (all(notice_neither)) {
      tl <- "na"
      summary_text <- sprintf("Neither shared data nor code detected; all %d papers are notices about another article%s, where none is expected.",
                              nrow(summary_table), if (comments) " or commentaries" else "")
    } else if (any(notice_neither)) {
      summary_text <- paste(summary_text, sprintf(
        "Not counted: %d notice%s about another article (a correction, a retraction)%s that shared neither, where none is expected.",
        sum(notice_neither), plural(sum(notice_neither)),
        if (comments) plural(sum(notice_neither), " or commentary", " or commentaries") else ""))
    }
  } else if (nrow(summary_table) == 0) {
      summary_text <- "Neither shared data nor code detected."
      # yellow, not red, until a validation shows people agree with most of its
      # red findings: red for 70 of 149 Meta-Psychology papers (#695, point 2)
      tl <- "yellow"
  } else {
    # summary for a single paper
    if (summary_table$data_open == TRUE &
        summary_table$code_open == TRUE) {
      summary_text <- "Shared data and code detected."
      tl <- "green"
    } else if (summary_table$data_open == TRUE &
               summary_table$code_open == FALSE) {
      summary_text <- "Shared data detected."
      tl <- "yellow"
    } else if (summary_table$data_open == FALSE &
               summary_table$code_open == TRUE) {
      summary_text <- "Shared code detected."
      tl <- "yellow"
    } else {
      summary_text <- "Neither shared data nor code detected."
      tl <- "yellow"   # see above (#695, point 2)
    }

    if (summary_table$data_on_request && !summary_table$data_open) {
      # red: the data are in no repository, only promised on request
      summary_text <- gsub("\\.$", "; data is available only on request.", summary_text)
      tl <- "red"
    } else if (summary_table$on_request) {
      summary_text <- gsub("\\.$", "; some sharing is only on request.", summary_text)
      tl <- "yellow"   # see above (#695, point 2)
    }
  }

  # report ----
  data_report <- NULL
  code_report <- NULL
  on_request_report <- NULL

  if (nrow(summary_table) == 1) {
    # the sentences of the data availability statement of these kinds, which
    # need not be in the table
    said <- function(k) unique(trimws(gsub("\\s+", " ", statement$text[statement$kind %in% k])))
    only_on_request <- summary_table$data_on_request && !summary_table$data_open
    # data_report
    if (!summary_table$data_open) {
      # the article says why, and the report quotes it below
      quoted_below <- only_on_request ||
        summary_table$data_statement_kind %in% c("third_party", "not_shared", "later", "no_data")
      data_report <- if (quoted_below)
        "We did not detect open sharing of data. What the article says about its data is quoted below." else if (any(promised))
        sprintf("The article says that data will be in a repository, and we found no link to them:\n\n> %s",
                paste(unique(table$text[promised]), collapse = "\n\n> ")) else
        "We did not detect open sharing of data, which could be because there is no data related to this article, or the repository is not recognized by our code. If there is data, please consider sharing it in a repository."
      # a sentence whose only link leads to the article itself (#751)
      in_supplement <- unique(table$text[table$data & table$sharing %in% "supplement"])
      if (length(in_supplement)) {
        files <- summary_table$supplement_data_file
        data_report <- c(data_report, sprintf(
          "The article points to its own supplement%s:\n\n> %s",
          if (is.na(files)) "" else if (files) ", which holds a data file" else ", which holds no data file",
          paste(in_supplement, collapse = "\n\n> ")))
      }
    } else if (summary_table$data_source %in% "metadata") {
      data_report <- "Data was openly shared for this article, according to the Open Data badge the journal awarded; we did not find a sentence that says where."
    } else {
      pid0 <- summary_table$paper_id[[1]]
      quotes <- list(table$text[table$data & table$sharing %in% kinds[1:2]], said(kinds[1:2]),
                     table$text[table$data & table$sharing %in% "supplement"], said("supplement"),
                     supp_repos[[pid0]])
      quotes <- unique(c(Filter(length, quotes), "")[[1]])
      data_report <- sprintf(
        "Data was openly shared for this article, based on the following text:\n\n> %s",
        paste(quotes, collapse = "\n\n> ")
      )
    }

    # code_report
    code_later <- unique(table$text[table$code & table$sharing %in% "later"])
    if (!summary_table$code_open && length(code_later)) {
      code_report <- sprintf("The article says that code will be shared later, and we found no link to it:\n\n> %s",
                             paste(code_later, collapse = "\n\n> "))
    } else if (!summary_table$code_open) {
      code_report <- "We did not detect open sharing of code, which could be because there is no code related to this article, or the repository is not recognized by our code. If there is code, please consider sharing it in a repository."
    } else {
      code_report <- sprintf(
        "Code was openly shared for this article, based on the following text:\n\n> %s",
        paste(table$text[table$code & in_repo], collapse = "\n\n> ")
      )
    }

    # on_request
    if (summary_table$on_request || only_on_request) {
      on_request_report <- sprintf(
        "%s This is based on the following text:\n\n> %s",
        if (only_on_request)
          "Data available upon request is too often not available after some years have passed. Upload the data to a repository, under restriction if need be, so that files are stored and in principle accessible in the future."
        else "Some of the data, code or materials are shared on request. Please consider a repository instead, under restriction if need be, so that the files are stored and in principle accessible in the future.",
        # each sentence once, in one paragraph: sprintf() over the sentences
        # repeated the whole paragraph for each one (U107)
        paste(gsub("\n\n", "\n\n> ", unique(c(table$text[table$on_request],
                                               if (only_on_request) said("on_request")))),
              collapse = "\n\n> ")
      )
    }
  }

  # what the data availability statement says, when it is not a repository,
  # a data file of the supplement or a request (those are reported above)
  statement_report <- NULL
  if (nrow(summary_table) == 1) {
    quoted <- sprintf("\n\n> %s", summary_table$data_statement)
    statement_report <- switch(
      summary_table$data_statement_kind,
      not_shared = sprintf(
        "The data availability statement says that the data are not shared, %s:%s",
        if (summary_table$data_statement_reason %in% TRUE) "and gives a reason" else "and we did not recognise a reason",
        quoted),
      third_party = sprintf(
        "The data availability statement says that the data come from, or are held by, someone else:%s", quoted),
      supplement = sprintf(
        "The data availability statement says that the data are in the article or its supplement:%s", quoted),
      later = sprintf(
        "The data availability statement says that the data will be shared later, and we found no link to them in a repository that we recognise:%s", quoted),
      no_data = sprintf(
        "The data availability statement says that there are no data to share:%s", quoted),
      other = sprintf(
        "The article has a data availability statement that we could not sort into a kind:%s", quoted),
      NULL)
  }

  # badges
  badge_report <- NULL
  if (nrow(summary_table) == 1) {
    got <- c("Open Data", "Open Materials", "Preregistered")[
      c(summary_table$badge_data, summary_table$badge_materials, summary_table$badge_prereg) %in% TRUE]
    if (length(got)) {
      badge_report <- sprintf("The journal awarded this article the open-science badge%s %s.",
                              plural(length(got)), paste(got, collapse = ", "))
    }
  }

  # licence, author contributions
  indicator_report <- NULL
  if (nrow(summary_table) == 1) {
    indicator_report <- c(
      # NC and ND licences limit reuse, so they are not called open here
      if (summary_table$license_open %in% TRUE) sprintf(
        "The article is published under %s: %s (%s).",
        if (grepl("\\b(NC|ND)\\b", summary_table$license))
          "a Creative Commons licence that limits reuse" else "an open licence",
        summary_table$license, summary_table$license_url),
      if (summary_table$contributions %in% TRUE) sprintf(
        "The article declares what each author contributed%s.",
        if (summary_table$contributions_credit %in% TRUE) ", in the roles of the CRediT taxonomy" else ""))
  }

  report <- c(
    data_report,
    code_report,
    on_request_report,
    statement_report,
    badge_report,
    indicator_report
  )

  # a single notice without shared data or code (see above)
  if (nrow(summary_table) == 1 && notice_neither) {
    tl <- "na"
    summary_text <- sprintf("Neither shared data nor code detected; this is %s, where none is expected.", notice)
    report <- summary_text
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = list(data_open = FALSE, code_open = FALSE),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}
