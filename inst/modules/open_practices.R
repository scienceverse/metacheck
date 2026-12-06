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
#' The summary table also says under which licence the article is published (`license`, `license_open`), and whether the authors' contributions are declared, and in the CRediT taxonomy (`contributions`, `contributions_credit`; from what the article declares, from its text, or from both: `contributions_source`). Whether the peer review is public is the peer_review module's.
#'
#' A link to the article itself (an address that holds the article's own DOI, or one the publisher's XML lists as a supplement) is not a repository; a repository is found by its words, or by a link that the finders of repo_check recognise. Each sentence in the table has a `sharing` category: "repository", "supplement_data" (it names a numbered data file of the supplement, such as "S1 Data"), "on_request" or "supplement". Data count as shared in a repository or as a data file of the supplement. The summary table gives the answer per paper (`data_sharing`, `code_sharing`, `materials_sharing`) and whether a data file is among the supplements the publisher's XML lists (`supplement_data_file`). A paper whose data are available only on request is red.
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
#'
#' @returns a list
open_practices <- function(paper) {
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

  data_words <- c("data")
  # a capital R only (searched separately, below): ignoring case, the
  # statistic "r(68) = .58" counted as code (U107)
  code_words <- c("\\bcode\\b",
                  "\\bsoftware\\b",
                  "\\bscript",
                  "\\banaly",
                  "\\bpython\\b")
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
  code <- dplyr::bind_rows(text_search(paper, code_words),
                           text_search(paper, "\\bR\\b", ignore.case = FALSE)) |>
    dplyr::distinct() |>
    text_search(availability)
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
  statement <- .open_practices_data_statement(paper)
  candidates <- dplyr::distinct(dplyr::bind_rows(
    data, code, materials,
    statement[!is.na(statement$text_id), c("paper_id", "text_id", "text"), drop = FALSE]))
  linked <- .open_practices_repo_sentences(paper, candidates)
  named_item <- function(x) grepl(.open_practices_data_item, x$text, ignore.case = TRUE)
  with_place <- function(x, items = FALSE) {
    dplyr::bind_rows(text_search(x, repo_words),
                     x[key(x) %in% linked | (items & named_item(x)), , drop = FALSE]) |>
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
    text_search("not\\s+pre-?regist", exclude = TRUE) |>
    text_search(repo_words)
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
  summary_table$data_on_request <- ifelse(has_statement,
                                          summary_table$data_statement_kind %in% "on_request",
                                          summary_table$data_sharing %in% "on_request")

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
  summary_table$notice <- unname(notice[summary_table$paper_id])
  notice_neither <- !is.na(summary_table$notice) & !summary_table$data_open & !summary_table$code_open

  # traffic_light ----
  # summary_text ----
  if (nrow(summary_table) > 1) {
    tl <- "info"
    # summary for a paperlist
    summary_text <- sprintf(
      "%d papers shared both data and code, %d only data, %d only code, and %d neither.",
      sum(summary_table$data_open & summary_table$code_open),
      sum(summary_table$data_open & !summary_table$code_open),
      sum(!summary_table$data_open & summary_table$code_open),
      sum(!summary_table$data_open & !summary_table$code_open & !notice_neither)
    )
    if (all(notice_neither)) {
      tl <- "na"
      summary_text <- sprintf("Neither shared data nor code detected; all %d papers are notices about another article, where none is expected.",
                              nrow(summary_table))
    } else if (any(notice_neither)) {
      summary_text <- paste(summary_text, sprintf(
        "Not counted: %d notice%s about another article (a correction, a retraction) that shared neither, where none is expected.",
        sum(notice_neither), plural(sum(notice_neither))))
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
    # data_report
    if (!summary_table$data_open) {
      data_report <- "We did not detect open sharing of data, which could be because there is no data related to this article, or the repository is not recognized by our code. If there is data, please consider sharing it in a repository."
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
      data_report <- sprintf(
        "Data was openly shared for this article, based on the following text:\n\n> %s",
        paste(unique(table$text[table$data & table$sharing %in% (
          if (any(table$data & table$sharing %in% kinds[1:2])) kinds[1:2] else "supplement")]),
          collapse = "\n\n> ")
      )
    }

    # code_report
    if (!summary_table$code_open) {
      code_report <- "We did not detect open sharing of code, which could be because there is no code related to this article, or the repository is not recognized by our code. If there is code, please consider sharing it in a repository."
    } else {
      code_report <- sprintf(
        "Code was openly shared for this article, based on the following text:\n\n> %s",
        paste(table$text[table$code & in_repo], collapse = "\n\n> ")
      )
    }

    # on_request
    if (summary_table$on_request) {
      on_request_report <- sprintf(
        "%s This is based on the following text:\n\n> %s",
        if (summary_table$data_on_request && !summary_table$data_open)
          "Data available upon request is too often not available after some years have passed. Upload the data to a repository, under restriction if need be, so that files are stored and in principle accessible in the future."
        else "Some materials are shared on request, which is not an acceptable method of sharing.",
        # each sentence once, in one paragraph: sprintf() over the sentences
        # repeated the whole paragraph for each one (U107)
        paste(gsub("\n\n", "\n\n> ", unique(table$text[table$on_request])),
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
        if (summary_table$data_statement_reason %in% TRUE) "and gives a reason" else "without giving a reason",
        quoted),
      third_party = sprintf(
        "The data availability statement says that the data come from, or are held by, someone else:%s", quoted),
      supplement = sprintf(
        "The data availability statement says that the data are in the article or its supplement:%s", quoted),
      later = sprintf(
        "The data availability statement says that the data will be shared later, without a link:%s", quoted),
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
      if (summary_table$license_open %in% TRUE) sprintf(
        "The article is published under an open licence: %s (%s).",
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

#' Sentences without the links that lead to the article itself
#'
#' A link leads to the article when its address holds the article's own DOI
#' (the article's page, and a supplement the publisher stores under that DOI:
#' "https://doi.org/10.1371/journal.pone.0123456.s001"), or is an address or
#' DOI the publisher's XML lists as a supplement (`paper$supplement`). Such a
#' link is no sign of a repository.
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
  own <- lapply(papers, function(p) {
    sup <- p$supplement
    x <- c(p$info$doi, if (is.data.frame(sup)) c(sup[["doi"]], sup[["url"]]))
    x <- tolower(trimws(as.character(x)))
    # an address is compared without its scheme and "doi.org/"
    x <- sub("^(https?://)?((dx[.])?doi[.]org/)?", "", x)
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
# - "later": promised, without a place;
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
  "\\b(not|cannot|can't|can not|unable|no longer|never|nor)\\b[^.;]{0,50}",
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
  "\\bwill be (made )?(publicly |openly |freely )?(available|deposited|shared|released|uploaded|published)\\b",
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
  "^(?:(?!\\b(availab|deposit|found|access|provid|shar|upload|stor|releas|includ|https?:)).)*",
  # not the supplement ("Supplementary material")
  "\\b(code|codes|scripts?|software|packages?|algorithms?|(?<!supplementary )(?<!supplemental )materials?|",
  "stimuli|questionnaires?|",
  "protocols?|documents?|forms?|pre-?regist\\w*|analysis plans?)\\b")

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
#' data in repositories" names no place). (3) A numbered data file of the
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
                        (has(.open_practices_from_party) & !in_repo))
  out <- rep(NA_character_, length(text))
  set <- function(which, kind) out[is.na(out) & which] <<- kind
  # first of all a sentence that says no data were produced: "Data sharing
  # does not apply to this article as no datasets were generated" is neither
  # data of others ("apply to") nor data in the article ("this article")
  set(is_data & has(.open_practices_no_data_said, ignore.case = TRUE) & !in_repo, "no_data")
  set(third, "third_party")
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
.open_practices_data_statement <- function(paper) {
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
    if (!papers[[i]]$info$input_format %in% c("jats", "xml")) next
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
#'     two of its 14 role names.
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
#'   section uses at least two of its role names)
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
      credit_text <- sum(vapply(.credit_role_names, grepl, logical(1), x = words, perl = TRUE)) >= 2
    }
  }
  list(meta = meta, text = text, credit = meta || credit_text)
}
