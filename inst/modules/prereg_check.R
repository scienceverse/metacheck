#' Preregistration Check
#'
#' @description
#' Retrieve information from preregistrations in a standardised way,
#' and make them easier to check.
#'
#' @details
#' The Preregistration Check module identifies preregistrations on the OSF and AsPredicted based on links in the manuscript, retrieves the preregistration text, and organizes the information into a template. The module retrieves text from the OSF with its API, and from AsPredicted with ResearchBox's API when a ResearchBox key is set (see `rbox_token()`), or else from the preregistration's web page. The information in the preregistration is returned. An AsPredicted link that could not be read is named in the report, with the reason; `aspredicted_not_read` in the summary table counts these links, and the table `aspredicted_not_read` has them.
#'
#' The module can’t extract information from non-structured preregistration templates (i.e., where the preregistration is uploaded in a single text field) and it can’t retrieve information in preregistrations that are stored as text documents on the OSF.
#'
#' When the article links an OSF project and not the registration, the registrations made from that project are read, and the report says that the article links the project. When the sentence with the link says the study was registered, no registration was made from the project, and the sentence links no registration and names no other registry, the report says so and the check is yellow: a project can be changed after the fact. An Open-Ended Registration, the OSF's free-text template that is also used to store a fixed copy of files, counts as a preregistration only when the article says, without denying it, that the study was preregistered, or the sentence with the link says it was registered; otherwise it is named in the report and not counted (`open_ended_not_counted`). When the arrow package is installed, registrations on the OSF, ClinicalTrials.gov, PROSPERO and the registries of the WHO network are first looked up in metacheck's online snapshots (github.com/scienceverse/snapshots, at the European Open Science Cloud or else GitHub). The OSF, ClinicalTrials.gov and PROSPERO are asked only for what is not found there, the OSF once per linked id. A snapshot can be some time behind; `options(metacheck.snapshot.url = FALSE)` turns this off. The answers are kept for the session (`osf_cache_clear()`).
#'
#' The module also finds the registration numbers of other study registries in the text and links of the article (`registration_ids()`): ClinicalTrials.gov, ISRCTN, the EU registers (EudraCT, CTIS), the WHO's primary clinical trial registries (ANZCTR, ChiCTR, DRKS, CTRI, jRCT and UMIN, PACTR, IRCT, the Netherlands Trial Register, ReBEC, CRiS, TCTR and others), PROSPERO and INPLASY, Research Registry, the EU PAS Register, the HKU Clinical Trials Registry, the AEA RCT Registry, EGAP, RIDIE, PreclinicalTrials.eu and the Animal Study Registry. These are named in the report with a link to the record where one can be made, and returned as `registrations`; they are not counted in `preregistration`. The summary table gives their number (`registrations_other`) and the numbers themselves (`registration_ids`). The study's own registrations on ClinicalTrials.gov (`ctgov_info()`, up to 100 in one request), ISRCTN (`isrctn_info()`, up to 40 in one request), DRKS (`drks_info()`, one request every 10 seconds), the EU Clinical Trials Register (`euctr_info()`, up to 5 in one request), CTIS (`ctis_info()`, one request each), the AEA RCT Registry (`aea_info()`, one request each), PreclinicalTrials.eu (`pcte_info()`, all in one request), the Animal Study Registry (`asr_info()`, its DataCite metadata), INPLASY (`inplasy_info()`, the protocol's PDF) , PROSPERO (`prospero_info()`, one request each) and, from a snapshot of the WHO ICTRP when there is one (`ictrp_info()`, no requests to the registries), the other registries of the WHO network (ANZCTR, ChiCTR, CRiS, CTRI, jRCT and UMIN, IRCT, PACTR, the Dutch register and others) are read. For ClinicalTrials.gov the report gives when each was registered and the study started, the sample size and the primary outcomes; ClinicalTrials.gov gives the current version of a registration, which may have been changed since the study started. For ISRCTN, which keeps the earlier text of a changed item, it gives when the trial was registered and recruitment started, which items have changed, and the primary outcomes as registered. For PROSPERO, which keeps every version, it gives when the review was registered and started, how far the review was when it was registered, which items have changed since, and the main outcomes as registered. They are returned as `registration_info`, and `registered_after_start` in the summary table counts those registered after the study started (for a review on PROSPERO: after data extraction had started, or, when the record does not give the stage of the review, after its start date), which makes the check yellow. A registration that could not be read, because the registry did not answer or does not have the number, is named with the reason, which is also in the column `error` of `registrations`. The content of the other registries is not read yet.
#'
#' The summary table also says what the article itself states: `not_preregistered` (with the sentence in `not_preregistered_statement`) when it says the study was not preregistered, and `registered_report` when the article type or the title names a Registered Report.
#'
#' In the table, `sample_size_text` is the answer about the sample size as it was written, and `sample_size` the sample size as a whole number only when the whole answer is one ("120", "1,200"; not "14 people"), as the other registries give it.
#'
#' If you want to extend the package to be able to download information from other registries, reach out to the Metacheck development team.

#'
#' @keywords method
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param cache if TRUE, reuse a previously cached AsPredicted preregistration,
#'   or registration in another registry (such as ClinicalTrials.gov or
#'   PROSPERO), instead of asking again, and store the ones read (see
#'   `aspredicted_info()` and `repo_info_cache_clear()`). OSF registrations are
#'   kept for the session only
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
prereg_check <- function(paper, cache = FALSE, llm = llm_use()) {
  # paper <- psychsci[[218]] # to test
  # and paper <- xml[["09567976251396084"]] for multiple aspredicted
  # osf: paper <- xml[["09567976221114055"]]
  # osf: paper <- psychsci[31:40]

  # table ----
  links_ap <- aspredicted_links(paper)
  links_osf <- osf_links(paper)
  # addresses that work in the report: an article also writes "osf.io/abcde",
  # "doi:10.17605/OSF.IO/ABCDE" or "http://http://osf.io/abcde". An AsPredicted
  # link with http:// and with https:// is one
  links_osf$href <- sub("^(?!https?://[a-z][a-z0-9.-]*/).*?((www\\.)?osf\\.io/?[^/]*)", "https://\\L\\1\\E",
                        links_osf$href, ignore.case = TRUE, perl = TRUE)
  links_ap$href <- sub("^(?!https://[a-z]).*?(?=(www\\.)?aspredicted\\.org)", "https://",
                       links_ap$href, ignore.case = TRUE, perl = TRUE)
  # AsPredicted's home page is no preregistration
  links_ap <- links_ap[!.ap_path(links_ap$href) %in% "", , drop = FALSE]
  # registration numbers of the other registries (ClinicalTrials.gov, ISRCTN,
  # the WHO's primary registries, PROSPERO, ...): found and named, not read
  regs_other <- registration_ids(paper)
  # a WHO Universal Trial Number identifies a trial and is no registration of it
  regs_other <- regs_other[!regs_other$registry %in% "utn", , drop = FALSE]

  # what the article itself says ----
  # Whether it says the study was (not) preregistered, and whether it is a
  # Registered Report (#749): without this, "no registration found" could not
  # be told from "the authors say there is none". Read from the text, so it
  # costs no request.
  said <- .prereg_statements(paper)
  # every result leaves through here: the summary table gets the columns for
  # what the article says, and the report the sentences about it
  finish <- function(resp, flagged = NULL) {
    st <- resp$summary_table
    for (col in c("project_without_registration", "open_ended_not_counted", "aspredicted_not_read")) {
      st[[col]] <- unname(flagged[[col]][st$paper_id]) %||% rep(0L, nrow(st))
      st[[col]][is.na(st[[col]])] <- 0L
    }
    i <- match(st$paper_id, said$paper_id)
    st$not_preregistered <- !is.na(said$not_preregistered[i])
    # "" and not NA, which the summary of a list replaces with 0
    st$not_preregistered_statement <- ifelse(st$not_preregistered, said$not_preregistered[i], "")
    st$registered_report <- said$registered_report[i] %in% TRUE
    # the registrations of the study in other registries, per paper ("" and
    # not NA); a trial the article only mentions is not counted
    own <- regs_other[regs_other$role == "registration", , drop = FALSE]
    mentioned <- regs_other[regs_other$role != "registration", , drop = FALSE]
    n_other <- c(table(own$paper_id))
    st$registrations_other <- unname(n_other[st$paper_id])
    st$registrations_other[is.na(st$registrations_other)] <- 0L
    st$registration_ids <- vapply(st$paper_id, \(p)
      paste(own$id[own$paper_id %in% p], collapse = "; "), character(1), USE.NAMES = FALSE)
    # the study's own registrations in the registries metacheck reads
    # (.prereg_readers(): ClinicalTrials.gov, ISRCTN, PROSPERO) are read, each number
    # once; the other registries are named only
    info_by <- list()
    # why a registration could not be read (NA when it was)
    own$error <- rep(NA_character_, nrow(own))
    for (rv in intersect(names(.prereg_readers()), unique(own$read_via))) {
      x <- .prereg_readers()[[rv]]$info(own[own$read_via %in% rv, , drop = FALSE], cache = cache)
      own$error[own$read_via %in% rv] <- x$error
      x <- x[is.na(x$error), , drop = FALSE]
      # one row per registration of a paper ("CRD42018089581" and its record
      # link "PROSPERO record 89581" are one)
      x <- x[!duplicated(paste(x$paper_id, x$url)), , drop = FALSE]
      if (nrow(x) > 0) info_by[[rv]] <- x
    }
    late <- do.call(rbind, lapply(info_by, \(x)
      x[x$registered_prospectively %in% FALSE, c("paper_id", "id"), drop = FALSE]))
    if (is.null(late)) late <- data.frame(paper_id = character(0), id = character(0))
    n_late <- c(table(late$paper_id))
    st$registered_after_start <- unname(n_late[st$paper_id])
    st$registered_after_start[is.na(st$registered_after_start)] <- 0L
    resp$summary_table <- st
    regs_other$error <- rep(NA_character_, nrow(regs_other))
    regs_other$error[regs_other$role == "registration"] <- own$error
    resp$registrations <- regs_other
    if (length(info_by) > 0) resp$registration_info <- dplyr::bind_rows(info_by)

    as_table <- function(x) {
      shown <- data.frame(
        registry = x$registry_name,
        registration = ifelse(is.na(x$url), x$id, link(x$url, x$id))
      )
      if (!all(is.na(x$error))) shown$reason <- x$error
      if (nrow(st) > 1) shown <- cbind(paper_id = x$paper_id, shown)
      shown
    }
    if (nrow(regs_other) > 0) {
      old_summary <- resp$summary_text
      other_text <- NULL
      if (nrow(own) > 0) {
        reg_names <- unique(own$registry_name)
        if (identical(resp$summary_text, "No preregistration links were found."))
          resp$summary_text <- "No OSF or AsPredicted preregistration links were found."
        resp$summary_text <- paste(resp$summary_text, sprintf(
          "We found %d registration%s in other registries (%s).",
          nrow(own), plural(nrow(own)), paste(reg_names, collapse = ", ")))
        if (nrow(late) > 0) resp$summary_text <- paste(resp$summary_text, sprintf(
          "%d %s registered after the study started%s.",
          nrow(late), plural(nrow(late), "was", "were"),
          # a record without the stage of the review was judged by its start date
          if (any(late$id %in% info_by$prospero$id) &&
              all(info_by$prospero$data_extraction_started_at_registration[
                info_by$prospero$registered_prospectively %in% FALSE] %in% TRUE))
            " (for a review: after data extraction had started)" else ""))
        for (rv in names(info_by))
          other_text <- c(other_text, .prereg_readers()[[rv]]$report(info_by[[rv]], nrow(st) > 1))
        # a registry that did not answer, or does not have the number: told
        # apart from a registry metacheck has no reader for
        failed <- own[!is.na(own$error), , drop = FALSE]
        if (nrow(failed) > 0) {
          resp$summary_text <- paste(resp$summary_text, sprintf(
            "%d registration%s could not be read.", nrow(failed), plural(nrow(failed))))
          other_text <- c(other_text,
            sprintf("%d registration%s could not be read, for the reason given. Check %s by hand, and check the number%s in the article:",
                    nrow(failed), plural(nrow(failed)), plural(nrow(failed), "it", "them"),
                    plural(nrow(failed))),
            scroll_table(as_table(failed))
          )
        }
        unread <- own[!own$read_via %in% names(.prereg_readers()), , drop = FALSE]
        if (nrow(unread) > 0) {
          unread_names <- unique(unread$registry_name)
          other_text <- c(other_text,
            sprintf("The article names %d registration%s in %s that metacheck cannot read yet. Check %s by hand, and compare %s with the article:",
                    nrow(unread), plural(nrow(unread)),
                    plural(length(unread_names), "a registry", "registries"),
                    plural(nrow(unread), "it", "them"), plural(nrow(unread), "it", "them")),
            scroll_table(as_table(unread))
          )
        }
      }
      # trials the article names without saying they are its own (an earlier
      # trial, the trials of a review): shown apart, not counted
      if (nrow(mentioned) > 0) other_text <- c(other_text, collapse_section(c(
        sprintf("The article also names %d registered stud%s without saying %s the study's own registration:",
                nrow(mentioned), plural(nrow(mentioned), "y", "ies"),
                plural(nrow(mentioned), "it is", "they are")),
        scroll_table(as_table(mentioned))
      ), "Other registered studies named in the article"))
      if (is.null(resp$report)) {
        resp$report <- resp$summary_text
      } else if (identical(resp$report[[1]], old_summary)) {
        resp$report[[1]] <- resp$summary_text
      }
      resp$report <- c(resp$report, other_text)
      if (nrow(own) > 0 && identical(resp$traffic_light, "na")) resp$traffic_light <- "info"
      # a registration submitted after the study started
      if (nrow(late) > 0 && resp$traffic_light %in% c("na", "info")) resp$traffic_light <- "yellow"
    }

    # an AsPredicted link that could not be read has to be checked by hand:
    # when nothing else was found, not "na", which gets no section in the full
    # report, and the check is kept in the brief report
    if (any(st$aspredicted_not_read > 0)) {
      resp$aspredicted_not_read <- ap_not_read
      if (identical(resp$traffic_light, "na")) {
        resp$traffic_light <- "info"
        resp$brief <- TRUE
      }
    }

    said_text <- NULL
    if (nrow(st) == 1) {
      if (st$not_preregistered) said_text <- c(said_text, sprintf(
        "The article seems to say that a study, or a part of one, was not preregistered:\n\n> %s",
        st$not_preregistered_statement))
      if (st$registered_report) said_text <- c(said_text,
        "The article type or the title names a Registered Report.")
    } else if (nrow(st) > 1) {
      n_not <- sum(st$not_preregistered)
      n_rr <- sum(st$registered_report)
      if (n_not > 0) said_text <- c(said_text, sprintf(
        "%d article%s seem%s to say that a study, or a part of one, was not preregistered.",
        n_not, plural(n_not), plural(n_not, "s", "")))
      if (n_rr > 0) said_text <- c(said_text, sprintf(
        "%d article%s %s a Registered Report in the article type or the title.",
        n_rr, plural(n_rr), plural(n_rr, "names", "name")))
    }
    if (length(said_text) > 0) {
      if (is.null(resp$report)) resp$report <- resp$summary_text
      resp$report <- c(resp$report, said_text)
      if (identical(resp$traffic_light, "na")) resp$traffic_light <- "info"
    }
    resp
  }

  ## no links ----
  if (nrow(links_ap) == 0 && nrow(links_osf) == 0) {
    resp <- list(
      traffic_light = "na",
      summary_text = "No preregistration links were found.",
      summary_table = .per_paper_table(paper,
                preregistration = 0
      )
    )
    return(finish(resp))
  }

  ## AsPredicted preregs ----
  # Only with AsPredicted links: aspredicted_info() first checks that
  # aspredicted.org is online, so an OSF-only paper failed offline (U109).
  ap_offline <- FALSE
  table_ap <- if (nrow(links_ap) > 0) {
    # it stops when aspredicted.org cannot be found: then the links are named
    # as not read, and the paper's other registrations are still looked at
    tryCatch(
      suppressMessages(aspredicted_info(links_ap$href, cache = cache)),
      error = \(e) {
        if (!grepl("seems to be offline", conditionMessage(e), fixed = TRUE)) stop(e)
        ap_offline <<- TRUE
        data.frame(ap_url = links_ap$href, error = conditionMessage(e))
      })
  } else {
    data.frame()
  }
  # A preregistration that could not be read is named in the report with the
  # reason, like an OSF registration that cannot be accessed: it was a row
  # with every field empty, counted as a preregistration found.
  ap_failed <- if ("error" %in% names(table_ap)) !is.na(table_ap$error) else
    rep(FALSE, nrow(table_ap))
  inaccessible_ap <- if (any(ap_failed)) {
    unique(paste0(table_ap$ap_url[ap_failed], " (", table_ap$error[ap_failed], ")"))
  } else {
    character(0)
  }
  ap_not_read <- links_ap[links_ap$href %in% table_ap$ap_url[ap_failed], , drop = FALSE]
  ap_not_read <- unique(data.frame(
    paper_id = ap_not_read$paper_id,
    link = ap_not_read$href,
    error = table_ap$error[match(ap_not_read$href, table_ap$ap_url)]
  ))
  ap_schema_table <- ap_schema(table_ap[!ap_failed, , drop = FALSE])

  ## OSF prereg ----
  osf_ids <- links_osf$href |>
    osf_check_id() |>
    unique()
  osf_ids <- osf_ids[!is.na(osf_ids)]
  # One request per linked id (.osf_lookup()): the answer says what the id
  # is, holds the record of a registration, and for a project the
  # registrations made from it. Before, a registration took a request for
  # its type and one for its record, and a project's registrations were not
  # looked at (#749).
  lookups <- stats::setNames(lapply(osf_ids, .osf_lookup), osf_ids)
  link_types <- vapply(lookups, \(x) x$type %||% NA_character_, character(1))
  bare_id <- function(x) tolower(sub("[?#/].*$", "", x))
  # A validly-formed OSF id that cannot be read (private, embargoed,
  # withdrawn, or deleted) is a different finding from "not a registration at
  # all" (see #361), so keep that distinction instead of letting both read
  # identically as "no registration was linked".
  # Not an id that was read through another link to it, with its view-only key.
  was_read <- bare_id(osf_ids) %in% bare_id(osf_ids[link_types %in% c("registrations", "nodes")])
  inaccessible_ids <- osf_ids[link_types %in% "inaccessible" & !was_read]
  # A link the OSF did not answer for (no connection, a server error, too
  # many requests, or a refusal without a reason) could not be checked at all:
  # it may be a registration, and it is not known to be private or withdrawn
  # (#541)
  unreachable_ids <- osf_ids[link_types %in% "unreachable" & !was_read]

  # the registrations: those the article links, then those made from a
  # project it links, also when another article of the list links the
  # registration itself; each is kept once per article below
  regs <- list()
  for (id in osf_ids[link_types %in% "registrations"]) {
    info <- lookups[[id]]$info
    if (is.null(info$id) || !is.null(regs[[info$id]])) next
    regs[[info$id]] <- list(info = info, via = NA_character_)
  }
  project_ids <- osf_ids[link_types %in% "nodes"]
  for (id in project_ids) {
    for (info in lookups[[id]]$registrations) {
      if (is.null(info$id)) next
      regs[[paste(info$id, bare_id(id))]] <- list(info = info, via = bare_id(id))
    }
  }

  # whether the sentence that holds a link says the study was registered
  links_osf$id <- bare_id(osf_check_id(links_osf$href))
  links_osf$claim <- paste(links_osf$paper_id, links_osf$text_id) %in% said$claim_sentences
  href_of <- function(ids) {
    unique(links_osf$href[links_osf$id %in% bare_id(ids)])
  }

  # A project the article calls registered, from which no registration was
  # made: an OSF project can be changed at any time, so it does not do what
  # the article says (#749). Not when the same sentence gives the registration
  # elsewhere, as the project is then the place of the data ("was preregistered
  # at <link>, and the data are at <link>"): it links a registration, or a page
  # that could not be read and may be one, or it names another registry
  no_reg <- vapply(project_ids, \(id) length(lookups[[id]]$registrations) == 0, logical(1))
  sentence <- \(x) paste(x$paper_id, x$text_id)
  may_be_reg <- c(osf_ids[link_types %in% "registrations"], inaccessible_ids, unreachable_ids)
  numbers <- .prereg_numbers_in(said$claim_text)
  names_registry <- grepl("(?i:aspredicted|clinicaltrials\\.gov|\\bprospero\\b)|As Predicted", said$claim_text, perl = TRUE) |
    seq_along(said$claim_text) %in% numbers$i[!numbers$registry %in% "utn"]
  reg_given <- c(sentence(links_ap), sentence(regs_other[regs_other$role == "registration", ]),
                 sentence(links_osf[links_osf$id %in% bare_id(may_be_reg), ]),
                 said$claim_sentences[names_registry])
  project_only <- links_osf[links_osf$id %in% bare_id(project_ids[no_reg]) & links_osf$claim &
                              !sentence(links_osf) %in% reg_given, , drop = FALSE]
  project_only <- project_only[!duplicated(paste(project_only$paper_id, project_only$id)), , drop = FALSE]
  project_only_text <- if (nrow(project_only) > 0) sprintf(
    "The article says the study was registered, but the linked OSF %s; a project can be changed after the fact: %s.",
    plural(length(unique(project_only$href)), "page is a project, not a registration",
           "pages are projects, not registrations"),
    paste(link(unique(project_only$href)), collapse = ", "))
  flagged <- list(
    project_without_registration = c(table(project_only$paper_id)),
    open_ended_not_counted = integer(0),
    aspredicted_not_read = c(table(ap_not_read$paper_id))
  )

  ## no registrations ----
  if (length(regs) == 0 & length(inaccessible_ids) == 0 &
      length(unreachable_ids) == 0 & nrow(table_ap) == 0) {
    resp <- list(
      traffic_light = if (nrow(project_only) > 0) "yellow" else "na",
      summary_text = paste(c(
        sprintf("We found %d OSF link%s, but no registrations.",
                nrow(links_osf), nrow(links_osf) |> plural()),
        if (nrow(project_only) > 0) sprintf(
          "The article calls %d linked OSF project%s registered.",
          nrow(project_only), nrow(project_only) |> plural())
      ), collapse = " "),
      na_replace = 0,
      summary_table = .per_paper_table(paper,
                preregistration = 0
      )
    )
    if (nrow(project_only) > 0) resp$report <- c(resp$summary_text, project_only_text)
    return(finish(resp, flagged))
  }

  inaccessible_regs <- href_of(inaccessible_ids)
  unreachable_regs <- href_of(unreachable_ids)

  ## read the registrations ----
  ps <- lapply(regs, \(r) {
    c(osf_prereg_extract(r$info), list(via_project = r$via))
  }) |> unname()

  # make sure all items are not lists. Each AsPredicted preregistration is
  # its own row: collapsing the whole table pasted every one of the call into
  # a single row whose link matched no paper (paper_id NA, every paper
  # counting 0), and a missing field became the text "NA" (U109).
  ap_rows <- lapply(seq_len(nrow(ap_schema_table)), \(i) as.list(ap_schema_table[i, , drop = FALSE]))
  collapse_field <- \(v) if (length(v) > 0 && all(is.na(v))) NA_character_ else
    paste(v, collapse = "\n\n")
  prereg_schemas <- c(ps, ap_rows) |>
    lapply(\(x) lapply(x, collapse_field))
  prereg_info <- do.call(dplyr::bind_rows, prereg_schemas)
  # collapse_field() made every field text; the sample size is a number, as
  # in the other registries, and the answer is in sample_size_text (#889)
  if ("sample_size_text" %in% names(prereg_info))
    prereg_info$sample_size <- .prereg_sample_count(prereg_info$sample_size_text)

  ## every registration inaccessible, nothing else found ----
  # The sentences naming the links that could not be read, used below
  inaccessible_summary <- c(
    if (length(inaccessible_regs) > 0) sprintf(
      "%d OSF link%s could not be accessed (private, embargoed, withdrawn or deleted, or a wrong address).",
      length(inaccessible_regs), length(inaccessible_regs) |> plural()
    ),
    if (length(unreachable_regs) > 0) sprintf(
      "%d OSF link%s could not be checked, because the OSF did not answer or refused the request.",
      length(unreachable_regs), length(unreachable_regs) |> plural()
    ),
    if (length(inaccessible_ap) > 0) sprintf(
      "%d AsPredicted link%s could not be read.",
      length(inaccessible_ap), length(inaccessible_ap) |> plural()
    )
  )
  inaccessible_text <- c(
    if (length(inaccessible_regs) > 0) sprintf(
      "The following OSF link%s could not be accessed and may be private, embargoed, withdrawn or deleted, or the address may be wrong: %s.",
      length(inaccessible_regs) |> plural(),
      paste(inaccessible_regs, collapse = ", ")
    ),
    if (length(unreachable_regs) > 0) sprintf(
      "The OSF did not answer for the following link%s (no connection, a server error, or too many requests) or refused the request, so %s could not be checked; %s may be a registration. Run the check again later, or open the link%s: %s.",
      length(unreachable_regs) |> plural(),
      plural(length(unreachable_regs), "it", "they"),
      plural(length(unreachable_regs), "it", "any of them"),
      length(unreachable_regs) |> plural(),
      paste(unreachable_regs, collapse = ", ")
    ),
    if (length(inaccessible_ap) > 0) sprintf(
      "The following AsPredicted link%s could not be read, for the reason given: %s.",
      length(inaccessible_ap) |> plural(),
      paste(inaccessible_ap, collapse = ", ")
    )
  )
  # Without a ResearchBox API key AsPredicted's web pages are read, which stop
  # after AsPredicted's captcha. In the apps and the API (metacheck.keys.shared,
  # see api_keys_use()) the visitor cannot run R, so is pointed to the app's
  # key field instead of rbox_token().
  no_key_text <- if (nrow(links_ap) > 0 && !ap_offline && !nzchar(rbox_token())) {
    paste0(
      "No ResearchBox API key is set, so AsPredicted preregistrations are read ",
      "from AsPredicted's web pages. AsPredicted asks for a ",
      "captcha after several pages, after which no more are read. ",
      if (isTRUE(getOption("metacheck.keys.shared"))) {
        "You can enter your own ResearchBox key under \"Your own API keys\""
      } else {
        "Set a key with `rbox_token()`"
      },
      " (make one at ", .key_services$researchbox$url, ")."
    )
  }

  if (nrow(prereg_info) == 0 &&
      (length(inaccessible_regs) > 0 || length(unreachable_regs) > 0 ||
       length(inaccessible_ap) > 0)) {
    n_links <- nrow(links_osf) + nrow(links_ap)
    resp <- list(
      traffic_light = if (nrow(project_only) > 0) "yellow" else "na",
      summary_text = paste(
        sprintf(
          "We found %d %s link%s, but no accessible registrations.",
          n_links, if (nrow(links_ap) > 0) "OSF or AsPredicted" else "OSF",
          n_links |> plural()
        ),
        paste(inaccessible_summary, collapse = " ")
      ),
      na_replace = 0,
      summary_table = .per_paper_table(paper,
                preregistration = 0
      ),
      report = c(inaccessible_text, no_key_text, project_only_text)
    )
    return(finish(resp, flagged))
  }

  if (!"via_project" %in% names(prereg_info)) prereg_info$via_project <- rep(NA_character_, nrow(prereg_info))
  if (nrow(prereg_info)) {
    # Joined by OSF id, or by the AsPredicted address without scheme, "www."
    # and case: http://, upper-case, view_only and path links matched no
    # paper (paper_id NA, every paper counting 0), and a link given twice in
    # a paper counted its registration twice (U110). A registration found
    # through a project is joined by the project's id, which is what the
    # paper links.
    link_key <- function(x) {
      id <- suppressWarnings(osf_check_id(x))
      osf <- !is.na(id)
      key <- tolower(sub("/+$", "", sub("^(https?://)?(www\\.)?", "", x)))
      key[osf] <- paste0("osf:", tolower(sub("[?#/].*$", "", id[osf])))
      key
    }
    paper_ids <- data.frame(
      paper_id = c(links_ap$paper_id, links_osf$paper_id),
      key = link_key(c(links_ap$href, links_osf$href))
    ) |> dplyr::distinct()
    prereg_info$key <- link_key(prereg_info$link)
    via <- !is.na(prereg_info$via_project)
    prereg_info$key[via] <- paste0("osf:", prereg_info$via_project[via])
    prereg_info <- dplyr::left_join(prereg_info, paper_ids, by = "key", relationship = "many-to-many")
    prereg_info$key <- NULL
    # each once per article: also when it links a registration and the project
    # it was made from, or an AsPredicted page with and without "www."
    prereg_info <- prereg_info[!duplicated(paste(prereg_info$paper_id, tolower(prereg_info$id))), , drop = FALSE]
  }

  # An Open-Ended Registration is the OSF's free-text template, which is
  # also used to store a fixed copy of data or materials: it counts as a
  # preregistration only when the article itself says, without denying it,
  # that the study was preregistered, or the sentence with the link says it
  # was registered (#324). The OSF record alone cannot tell the two apart.
  open_ended <- prereg_info$template_name %in% "Open-Ended Registration"
  linked_id <- ifelse(is.na(prereg_info$via_project), tolower(prereg_info$id), prereg_info$via_project)
  claimed <- prereg_info$paper_id %in% said$paper_id[said$prereg_claim] |
    paste(prereg_info$paper_id, linked_id) %in%
      paste(links_osf$paper_id, links_osf$id)[links_osf$claim]
  prereg_info$counted <- !(open_ended & !claimed)
  counted <- prereg_info[prereg_info$counted, , drop = FALSE]
  not_counted <- prereg_info[!prereg_info$counted, , drop = FALSE]
  flagged$open_ended_not_counted <- c(table(not_counted$paper_id))
  open_ended_text <- if (nrow(not_counted) > 0) vapply(unique(not_counted$link), \(l) sprintf(
    "%s is an Open-Ended Registration. This template is also used to store a fixed copy of files, and the article does not say the study was preregistered, so it is not counted as a preregistration.",
    link(l)), character(1))
  # a registration found through the project the article links
  via_rows <- counted[!is.na(counted$via_project), , drop = FALSE]
  via_text <- if (nrow(via_rows) > 0) vapply(unique(via_rows$via_project), \(p) {
    found <- unique(via_rows$link[via_rows$via_project %in% p])
    sprintf("The article links the OSF project %s, not the registration. %s made from this project %s: %s.",
            paste(link(href_of(p)), collapse = ", "),
            plural(length(found), "A registration", "Registrations"),
            plural(length(found), "is", "are"),
            paste(link(found), collapse = ", "))
  }, character(1))
  # the OSF removes the answers of a registration that is withdrawn
  withdrawn <- unique(counted$link[counted[["description"]] %in% "WITHDRAWN"])
  withdrawn_text <- if (length(withdrawn) > 0) sprintf(
    "%s %s withdrawn: the OSF no longer shows the answers, so %s cannot be compared with the article.",
    paste(link(withdrawn), collapse = ", "), plural(length(withdrawn), "was", "were"),
    plural(length(withdrawn), "it", "they"))

  # traffic light ----
  # yellow when the article calls a project registered that has no
  # registration; info when a preregistration was read
  tl <- if (nrow(project_only) > 0) "yellow" else "info"

  # summary_text ----
  summary_text <- sprintf(
    "We found %d preregistration%s.",
    nrow(counted), nrow(counted) |> plural()
  )
  # An inaccessible registration is a real finding, not "nothing was linked"
  # -- name it in the same headline sentence a reader sees first, rather than
  # only in the fuller report text below, so it isn't missed wherever
  # summary_text alone is surfaced (e.g. a paperlist's summary_table).
  if (length(inaccessible_summary) > 0) {
    summary_text <- paste(c(summary_text, inaccessible_summary), collapse = " ")
  }
  if (nrow(not_counted) > 0) summary_text <- paste(summary_text, sprintf(
    "%d Open-Ended Registration%s not counted.",
    nrow(not_counted), plural(nrow(not_counted), " was", "s were")))
  if (nrow(project_only) > 0) summary_text <- paste(summary_text, sprintf(
    "The article calls %d linked OSF project%s registered.",
    nrow(project_only), nrow(project_only) |> plural()))

  ## summary output for paperlists ----
  summary_table <- .per_paper_table(paper, preregistration = 0)
  n_counted <- c(table(counted$paper_id))
  hit <- summary_table$paper_id %in% names(n_counted)
  summary_table$preregistration[hit] <- unname(n_counted[summary_table$paper_id[hit]])

  # nothing counted: the links, what could not be read, and why
  if (nrow(counted) == 0) {
    return(finish(list(
      table = prereg_info,
      summary_table = summary_table,
      na_replace = 0,
      traffic_light = if (nrow(project_only) > 0) "yellow" else "na",
      report = c(summary_text, open_ended_text, project_only_text, inaccessible_text, no_key_text),
      summary_text = summary_text
    ), flagged))
  }

  # report ----
  has_sample_size <- "sample_size_text" %in% names(counted)
  report_text <- if (!all(counted$link %in% withdrawn)) sprintf(
    "Meta-scientific research has shown that deviations from preregistrations are often not reported or checked, and that they often concern the sample size, the exclusion criteria and the statistical analysis. We recommend manually checking the full preregistration at the link%s above%s.",
    nrow(counted) |> plural(),
    ifelse(has_sample_size, ", and have provided the preregistered sample size", "")
  )
  # inaccessible_text (made above) names which links were skipped and why, so
  # a reader checking the paper can go verify them by hand instead of the
  # report reading as if no registration were ever linked there.

  prereg_link_table <- data.frame(
    id = link(counted$link, counted$id),
    title = counted$title,
    template = counted$template_name
  )

  if (has_sample_size) {
    # the answer as it was written (#889)
    samplesize_table <- data.frame(id = counted$id, sample_size = counted$sample_size_text)
  } else {
    samplesize_table <- NULL
  }

  ## prereg table ----
  # Remove columns where all values are NA, and the two that say how the
  # registration was found
  shown <- counted[, setdiff(names(counted), c("via_project", "counted")), drop = FALSE]
  prereg_table <- shown[
    , colSums(!is.na(shown)) > 0, drop = FALSE
  ] |>
    t() |>
    as.data.frame()

  # Add row names as a proper column (first column)
  prereg_table <- cbind(Field = rownames(prereg_table), prereg_table)

  # Rename columns "Preregistration 1", "Preregistration 2", ...
  n_prereg <- ncol(prereg_table) - 1 # subtract the 'Field' column
  colnames(prereg_table)[-1] <- paste0("Preregistration ", seq_len(n_prereg))

  ## guidance ----
  guidance <- c(
    "For metascientific articles demonstrating the rate of deviations from preregistrations, see:",
    format_ref(vandenAkker2024),
    format_ref(Claesen2021),
    "For educational material on how to report deviations from preregistrations, see:",
    format_ref(Lakens2024)
  )

  report <- c(
    summary_text,
    scroll_table(prereg_link_table),
    via_text,
    withdrawn_text,
    report_text,
    open_ended_text,
    project_only_text,
    inaccessible_text,
    no_key_text,
    scroll_table(samplesize_table),
    collapse_section(
      scroll_table(prereg_table, maxrows = 5),
      "Full Preregistration"
    ),
    collapse_section(guidance)
  )

  # return a list ----
  finish(list(
    table = prereg_info,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    report = report,
    summary_text = summary_text
  ), flagged)
}
