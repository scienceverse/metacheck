#' Preregistration Check
#'
#' @description
#' Retrieve information from preregistrations in a standardised way,
#' and make them easier to check.
#'
#' @details
#' The Preregistration Check module identifies preregistrations on the OSF and AsPredicted based on links in the manuscript, retrieves the preregistration text, and organizes the information into a template. The module retrieves text from the OSF with its API, and from AsPredicted with ResearchBox's API when a ResearchBox key is set (see `rbox_token()`), or else from the preregistration's web page. The information in the preregistration is returned. An AsPredicted link that could not be read is named in the report, with the reason.
#'
#' The module can’t extract information from non-structured preregistration templates (i.e., where the preregistration is uploaded in a single text field) and it can’t retrieve information in preregistrations that are stored as text documents on the OSF.
#'
#' When the article links an OSF project and not the registration, the registrations made from that project are read, and the report says that the article links the project. When the sentence with the link says the study was registered, and no registration was made from the project, the report says so and the check is yellow: a project can be changed after the fact. An Open-Ended Registration, the OSF's free-text template that is also used to store a fixed copy of files, counts as a preregistration only when the article says, without denying it, that the study was preregistered, or the sentence with the link says it was registered; otherwise it is named in the report and not counted (`open_ended_not_counted`). The OSF is asked once per linked id, and the answers are kept for the session (`osf_cache_clear()`).
#'
#' The summary table also says what the article itself states: `not_preregistered` (with the sentence in `not_preregistered_statement`) when it says the study was not preregistered, and `registered_report` when the article type or the title names a Registered Report.
#'
#' If you want to extend the package to be able to download information from other preregistration sites, reach out to the Metacheck development team.

#'
#' @keywords method
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#' @author Lisa DeBruine (\email{lisa.debruine@glasgow.ac.uk})
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param cache if TRUE, reuse a previously cached AsPredicted preregistration
#'   (see `aspredicted_info()` and `repo_info_cache_clear()`) instead of asking
#'   again
#'
#' @returns a list
prereg_check <- function(paper, cache = FALSE) {
  # paper <- psychsci[[218]] # to test
  # and paper <- xml[["09567976251396084"]] for multiple aspredicted
  # osf: paper <- xml[["09567976221114055"]]
  # osf: paper <- psychsci[31:40]

  # table ----
  links_ap <- aspredicted_links(paper)
  links_osf <- osf_links(paper)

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
    for (col in c("project_without_registration", "open_ended_not_counted")) {
      st[[col]] <- unname(flagged[[col]][st$paper_id]) %||% rep(0L, nrow(st))
      st[[col]][is.na(st[[col]])] <- 0L
    }
    i <- match(st$paper_id, said$paper_id)
    st$not_preregistered <- !is.na(said$not_preregistered[i])
    # "" and not NA, which the summary of a list replaces with 0
    st$not_preregistered_statement <- ifelse(st$not_preregistered, said$not_preregistered[i], "")
    st$registered_report <- said$registered_report[i] %in% TRUE
    resp$summary_table <- st

    said_text <- NULL
    if (nrow(st) == 1) {
      if (st$not_preregistered) said_text <- c(said_text, sprintf(
        "The article states that the study was not preregistered:\n\n> %s",
        st$not_preregistered_statement))
      if (st$registered_report) said_text <- c(said_text,
        "The article is a Registered Report.")
    } else if (nrow(st) > 1) {
      n_not <- sum(st$not_preregistered)
      n_rr <- sum(st$registered_report)
      if (n_not > 0) said_text <- c(said_text, sprintf(
        "%d article%s state%s that the study was not preregistered.",
        n_not, plural(n_not), plural(n_not, "s", "")))
      if (n_rr > 0) said_text <- c(said_text, sprintf(
        "%d article%s %s a Registered Report.", n_rr, plural(n_rr), plural(n_rr, "is", "are")))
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
  table_ap <- if (nrow(links_ap) > 0) {
    suppressMessages(aspredicted_info(links_ap$href, cache = cache))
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
  inaccessible_ids <- osf_ids[link_types %in% "inaccessible"]
  # A link the OSF did not answer for (no connection, a server error, too
  # many requests) could not be checked at all: it may be a registration, and
  # it is not known to be private or withdrawn (#541)
  unreachable_ids <- osf_ids[link_types %in% "unreachable"]

  # the registrations: those the article links, then those made from a
  # project it links; each once
  regs <- list()
  for (id in osf_ids[link_types %in% "registrations"]) {
    info <- lookups[[id]]$info
    if (is.null(info$id) || !is.null(regs[[info$id]])) next
    regs[[info$id]] <- list(info = info, via = NA_character_)
  }
  project_ids <- osf_ids[link_types %in% "nodes"]
  for (id in project_ids) {
    for (info in lookups[[id]]$registrations) {
      if (is.null(info$id) || !is.null(regs[[info$id]])) next
      regs[[info$id]] <- list(info = info, via = bare_id(id))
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
  # the article says (#749)
  no_reg <- vapply(project_ids, \(id) length(lookups[[id]]$registrations) == 0, logical(1))
  project_only <- links_osf[links_osf$id %in% bare_id(project_ids[no_reg]) & links_osf$claim, , drop = FALSE]
  project_only <- project_only[!duplicated(paste(project_only$paper_id, project_only$id)), , drop = FALSE]
  project_only_text <- if (nrow(project_only) > 0) sprintf(
    "The article says the study was registered, but the linked OSF page is a project, not a registration; a project can be changed after the fact: %s.",
    paste(link(unique(project_only$href)), collapse = ", "))
  flagged <- list(
    project_without_registration = c(table(project_only$paper_id)),
    open_ended_not_counted = integer(0)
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

  ## every registration inaccessible, nothing else found ----
  # The sentences naming the links that could not be read, used below
  inaccessible_summary <- c(
    if (length(inaccessible_regs) > 0) sprintf(
      "%d registration link%s could not be accessed (private, embargoed, or withdrawn).",
      length(inaccessible_regs), length(inaccessible_regs) |> plural()
    ),
    if (length(unreachable_regs) > 0) sprintf(
      "%d OSF link%s could not be checked, because the OSF did not answer.",
      length(unreachable_regs), length(unreachable_regs) |> plural()
    ),
    if (length(inaccessible_ap) > 0) sprintf(
      "%d AsPredicted link%s could not be read.",
      length(inaccessible_ap), length(inaccessible_ap) |> plural()
    )
  )
  inaccessible_text <- c(
    if (length(inaccessible_regs) > 0) sprintf(
      "The following registration link%s could not be accessed and may be private, embargoed, or withdrawn: %s.",
      length(inaccessible_regs) |> plural(),
      paste(inaccessible_regs, collapse = ", ")
    ),
    if (length(unreachable_regs) > 0) sprintf(
      "The OSF did not answer for the following link%s (no connection, a server error, or too many requests), so %s could not be checked; it may be a registration. Run the check again later, or open the link%s: %s.",
      length(unreachable_regs) |> plural(),
      plural(length(unreachable_regs), "it", "they"),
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
  no_key_text <- if (nrow(links_ap) > 0 && !nzchar(rbox_token())) {
    paste0(
      "These AsPredicted preregistrations were read from AsPredicted's web ",
      "pages, because no ResearchBox API key is set. AsPredicted asks for a ",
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
    prereg_info <- dplyr::left_join(prereg_info, paper_ids, by = "key")
    prereg_info$key <- NULL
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
  has_sample_size <- "sample_size" %in% names(counted)
  report_text <- sprintf(
    "Meta-scientific research has shown that deviations from preregistrations are often not reported or checked, and that the most common deviations concern the sample size. We recommend manually checking the full preregistration at the link%s above%s.",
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
    samplesize_table <- counted[, c("id", "sample_size")]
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
    "For educational material on how to report deviations from preregistrations, see:",
    format_ref(Lakens2024)
  )

  report <- c(
    summary_text,
    scroll_table(prereg_link_table),
    via_text,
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

#' What the article says about preregistration
#'
#' From the sentences that hold "regist": whether one says, without denying
#' it, that the study was preregistered; the sentence that says it was not;
#' and which sentences say something was registered (for the link a sentence
#' holds). A Registered Report is known by the article type a publisher's
#' XML declares, or by its title.
#'
#' @param paper a paper object or paperlist object
#' @returns a list: `paper_id`, `prereg_claim` (logical), `not_preregistered`
#'   (the sentence, or NA) and `registered_report` (logical), one value per
#'   paper; `claim_sentences`, "paper_id text_id" of each sentence that says
#'   something was registered
#' @noRd
.prereg_statements <- function(paper) {
  ids <- paper_id(paper) %||% character(0)
  papers <- if (.is_paper_list(paper)) paper else list(paper)
  sent <- text_search(paper, "regist")
  text <- sent$text %||% character(0)
  # A denial of the registering itself: the word of denial stands at the
  # verb ("was not preregistered", "did not want to preregister", "none of
  # the experiments was preregistered"), at the noun ("no preregistration"),
  # or in the word ("non-preregistered"). A denial of something else in the
  # sentence is none: "there were no deviations from the preregistration",
  # "none met the pre-registered exclusion criteria", "not confirmed by our
  # preregistered analyses".
  denied <- grepl(paste0(
    "\\b(not|never)\\s+(\\w+\\s+){0,2}?(pre-?)?regist(er|ered)\\b",
    # "wasn't", also with the typographic apostrophe (U+2019)
    "|n['", intToUtf8(0x2019), "]t\\s+(\\w+\\s+){0,2}?(pre-?)?regist(er|ered)\\b",
    "|\\b(none|neither)\\s+of\\b[^.;]{0,60}\\b(was|were)\\s+(pre-?)?registered\\b",
    "|\\b(no|without)\\s+(prior\\s+|formal\\s+)?(pre-?)?registration\\b",
    "|\\bnon-?(pre-?)?regist|\\bun(pre-?)?registered\\b"),
    text, ignore.case = TRUE, perl = TRUE)
  prereg <- grepl("pre-?regist", text, ignore.case = TRUE)
  # "was not preregistered"; "not registered" only of a study, review,
  # protocol, trial, analysis or hypothesis
  not_prereg <- denied & (prereg | grepl(paste0(
    "\\b(study|studies|review|protocol|trial|experiments?|analys[ei]s|hypothes[ei]s)\\b",
    "[^.;]{0,60}\\b(not|never)\\s+(been\\s+)?(prospectively\\s+)?registered"),
    text, ignore.case = TRUE))
  # a sentence about the registered study, not about people ("registered
  # nurses", "registered users")
  claim <- !denied & (prereg | grepl(
    "\\bregistered\\s+(on|at|with|in|under|via|through|prospectively|online|prior|before|a\\s+priori)\\b|\\b(was|were|been|is|are)\\s+(prospectively\\s+|pre-?)?registered\\b|\\bregistration\\b",
    text, ignore.case = TRUE))
  by_paper <- function(which, value) {
    vapply(ids, \(id) value(sent[which & sent$paper_id %in% id, , drop = FALSE]), value(sent[0, , drop = FALSE]))
  }
  registered_report <- vapply(papers, \(p) {
    type <- as.character(p$info[["article_type"]] %||% NA_character_)[1]
    title <- as.character(p$info[["title"]] %||% NA_character_)[1]
    grepl("registered report", paste(type, title), ignore.case = TRUE)
  }, logical(1))
  prereg_claim <- unname(by_paper(prereg & !denied, \(x) nrow(x) > 0))
  # "These analyses were not preregistered" in an article that elsewhere
  # says the study was preregistered denies a part, not the study: the
  # statement is kept only for an article that nowhere says it was
  not_preregistered <- unname(by_paper(not_prereg, \(x) if (nrow(x)) x$text[[1]] else NA_character_))
  not_preregistered[prereg_claim] <- NA_character_
  list(
    paper_id = ids,
    prereg_claim = prereg_claim,
    not_preregistered = not_preregistered,
    registered_report = unname(registered_report[seq_along(ids)]),
    claim_sentences = paste(sent$paper_id, sent$text_id)[claim]
  )
}

# references

vandenAkker2024 <- bibentry(
  bibtype = "Article",
  title = "The potential of preregistration in psychology: Assessing preregistration producibility and preregistration-study consistency",
  author = c(
    person("O. R.", "van den Akker"),
    person("M.", "Bakker"),
    person("M. A. L. M.", "van Assen"),
    person("C. R.", "Pennington"),
    person("L.", "Verweij"),
    person("M. M.", "Elsherif"),
    person("A.", "Claesen"),
    person("S. D. M.", "Gaillard"),
    person("S. K.", "Yeung"),
    person("J.-L.", "Frankenberger"),
    person("K.", "Krautter"),
    person("J. P.", "Cockcroft"),
    person("K. S.", "Kreuer"),
    person("T. R.", "Evans"),
    person("F. M.", "Heppel"),
    person("S. F.", "Schoch"),
    person("M.", "Korbmacher"),
    person("Y.", "Yamada"),
    person("N.", "Albayrak-Aydemir"),
    person("J. M.", "Wicherts")
  ),
  journal = "Psychological Methods",
  year = 2024,
  doi = "10.1037/met0000687"
)

Lakens2024 <- bibentry(
  bibtype = "Article",
  author  = "Lakens, Daniël",
  year    = 2024,
  title   = "When and How to Deviate From a Preregistration",
  journal = "Collabra: Psychology",
  volume  = 10,
  number  = 1,
  pages   = "117094",
  doi     = "10.1525/collabra.117094"
)

# helper functions ----

## OSF preregistration dispatch ----

# Identify a registration by its schema_id, then extract its responses. Each OSF
# registration template has a permanent schema_id
# (info$relationships$registration_schema$data$id). The schema *name*
# (registration_supplement) is not a reliable key because the OSF revises
# templates under the same name with incompatible response-key formats.
#
# Almost all templates are handled by one generic, schema-driven extractor
# (osf_pr_schema), which reads each field's human-readable label from the schema
# and maps it to a canonical field. This works for both schema formats:
# - "blocks" (modern): responses keyed by block position ("344-2"); label is the
#   question-label display_text.
# - "pages" (legacy): responses keyed by qid ("q19"); label is the question title.
# The only exceptions are schemas whose answers are nested too deeply to carry a
# usable label at the response-key level (see osf_special_handlers).
osf_prereg_extract <- function(info) {
  if (isTRUE(info$attributes$withdrawn)) {
    return(withdrawn(info))
  }

  schema_id <- info$relationships$registration_schema$data$id %||% NA_character_

  # A few schemas store answers under deeply nested, section-relative keys with
  # no usable field label at the response-key level (e.g. the original pages
  # version of the van 't Veer template). These need dedicated extractors.
  handler <- osf_special_handlers()[[schema_id]]
  if (!is.null(handler)) {
    return(handler(info))
  }

  # Everything else is read generically from the schema's field labels, which
  # works for both blocks-format and flat pages-format schemas (old and new).
  osf_pr_schema(info)
}

# map of schema_id -> dedicated extractor, for schemas the generic, label-driven
# extractor cannot handle (deeply nested, unlabelled-at-key-level). Wrapped in a
# function so it is evaluated at dispatch time, after the extractors are defined.
osf_special_handlers <- function() {
  list(
    # Pre-Registration in Social Psychology (van 't Veer & Giner-Sorolla, 2016)
    "5730e99a9ad5a102c5745a8a" = prsp  # original pages version (deeply nested)
  )
}

## Generic schema-driven extractor ----

# Extract responses from any registration whose schema carries human-readable
# field labels, for both schema formats:
# - blocks: response key "<grp>-<pos>"; label = the question-label display_text
#   preceding the input block at position <pos>.
# - pages (flat): response key is the question qid (possibly with a ".question"
#   /".uploader" sub-key); label = that question's title.
# Labels are mapped to canonical prereg_schema fields via osf_label_to_field().
# Deeply nested pages schemas (e.g. old van 't Veer) have no usable label at the
# response-key level and are handled by dedicated functions instead.
osf_pr_schema <- function(info) {
  common <- common_osf(info)

  responses <- info$attributes$registration_responses
  if (length(responses) == 0) {
    return(common)
  }

  # response key -> human-readable label, from the schema
  key_labels <- osf_schema_labels(info)
  if (length(key_labels) == 0) {
    return(common) # couldn't fetch schema; return common info only
  }

  keys <- names(responses)

  # reserved names set by common_osf() take precedence over schema fields, so a
  # schema field labelled e.g. "Title" cannot collide with the registration's
  # own title (which would create a duplicate column downstream).
  reserved <- names(common)

  extra <- list()
  for (i in seq_along(keys)) {
    # pages keys match directly; blocks keys ("<grp>-<pos>") match on position
    lookup <- function(k) if (k %in% names(key_labels)) key_labels[[k]] else NULL
    label <- lookup(keys[i])
    if (is.null(label)) {
      label <- lookup(sub("^.*-", "", keys[i]))
    }
    if (is.null(label) || is.na(label) || !nzchar(label)) next

    field <- osf_label_to_field(label)
    if (field %in% reserved) next

    value <- responses[[keys[i]]]
    value <- paste(unlist(value), collapse = " ") |> trimws()
    if (!nzchar(value)) next

    # if several labels map to the same canonical field, join them
    if (is.null(extra[[field]])) {
      extra[[field]] <- value
    } else {
      extra[[field]] <- paste(extra[[field]], value, sep = " ")
    }
  }

  c(common, extra)
}

# Fetch a registration's schema and return a named character vector mapping each
# possible response key to its human-readable field label. Handles both schema
# formats (blocks via display_text, pages via question titles).
osf_schema_labels <- function(info) {
  schema_url <- info$relationships$registration_schema$links$related$href
  if (is.null(schema_url)) return(character(0))
  # a template's labels do not change, so they are asked once per session
  # and not once per registration (.osf_schema_cache, osf_cache_clear())
  use_cache <- isTRUE(getOption("metacheck.osf.cache", TRUE))
  if (use_cache && exists(schema_url, envir = .osf_schema_cache, inherits = FALSE)) {
    return(get(schema_url, envir = .osf_schema_cache))
  }
  keep <- function(labels) {
    if (use_cache && length(labels) > 0) assign(schema_url, labels, envir = .osf_schema_cache)
    labels
  }

  schema <- tryCatch(
    .mc_request(schema_url) |>
      .osf_headers() |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_retry(
        max_tries = 3,
        is_transient = \(resp) httr2::resp_status(resp) == 429
      ) |>
      httr2::req_perform() |>
      httr2::resp_body_json(simplifyVector = FALSE),
    error = \(e) NULL
  )
  schema <- schema$data$attributes$schema

  if (!is.null(schema$blocks)) {
    return(keep(osf_blocks_labels(schema$blocks)))
  }
  if (!is.null(schema$pages)) {
    return(keep(osf_pages_labels(schema$pages)))
  }
  character(0)
}

# blocks format: key = "<grp>-<pos>" -> the question-label display_text that
# precedes the input block at 0-indexed position <pos>. Keyed by position
# (the "<grp>-" prefix is constant within a registration), with a duplicate
# entry under the bare position so either form resolves.
osf_blocks_labels <- function(blocks) {
  input_types <- c(
    "long-text-input", "short-text-input", "single-select-input",
    "multi-select-input", "file-input", "contributors-input"
  )

  labels <- character(0)
  last_label <- NA_character_
  for (i in seq_along(blocks)) {
    bt <- blocks[[i]]$block_type %||% NA_character_
    if (isTRUE(bt == "question-label")) {
      last_label <- blocks[[i]]$display_text %||% NA_character_
    }
    if (bt %in% input_types) {
      labels[[as.character(i - 1L)]] <- last_label
    }
  }
  labels
}

# pages format: key = question qid -> a usable field label. The schema title is
# preferred, but some templates (e.g. AsPredicted) use long full-sentence titles
# as prompts while giving the qid a clean semantic name ("sample", "analyses");
# in that case the qid is the better label. Object-type questions store answers
# under "<qid>.question"/"<qid>.uploader" sub-keys, so map those too.
osf_pages_labels <- function(pages) {
  labels <- character(0)
  for (p in pages) {
    for (q in p$questions) {
      qid <- q$qid %||% NA_character_
      if (is.na(qid)) next
      title <- q$title %||% NA_character_

      # prefer a short title; fall back to the qid when the title is missing or
      # is a long sentence (a prompt rather than a field name)
      title_is_label <- !is.na(title) && nzchar(title) &&
        nchar(title) <= 40 && !grepl("[?]", title)
      label <- if (title_is_label) title else qid

      labels[[qid]] <- label
      labels[[paste0(qid, ".question")]] <- label
      labels[[paste0(qid, ".uploader")]] <- label
    }
  }
  labels
}

# Map a schema field label (display_text) to a canonical prereg_schema field.
# Research-core labels (in their various OSF casings) map to shared canonical
# names so the same concept lines up across templates; unmapped labels fall
# back to a slugified version so no information is dropped.
osf_label_to_field <- function(label) {
  # U+FFFE/U+FFFF (non-characters) made tolower() stop the module (U111)
  key <- tolower(trimws(gsub("\uFFFE|\uFFFF", "", label)))
  if (key %in% names(osf_label_field)) {
    return(unname(osf_label_field[[key]]))
  }

  # slug fallback: lowercase, non-alphanumerics -> "_", trim repeats
  slug <- gsub("[^a-z0-9]+", "_", key)
  slug <- gsub("^_+|_+$", "", slug)
  if (!nzchar(slug)) "field" else slug
}

# Dictionary of research-core field labels -> canonical prereg_schema fields.
# Keys are lowercased display_text; multiple labels (and casings) intentionally
# collapse onto the same canonical field.
osf_label_field <- c(
  # research questions / hypotheses
  "research question"                  = "research_questions",
  "research questions"                 = "research_questions",
  "research question(s)"               = "research_questions",
  "primary research question(s)"       = "research_questions",
  "research questions or hypotheses"   = "research_questions",
  "research questions or hypothesis"   = "research_questions",
  "hypothesis"                         = "research_questions",
  "hypotheses"                         = "research_questions",
  "expectations / hypotheses"          = "research_questions",
  # description / background
  "description"                        = "description",
  "study description"                  = "description",
  "background"                         = "description",
  "summary"                            = "description",
  # study design / type
  "study design"                       = "study_design_overview",
  "study type"                         = "study_type",
  "number of conditions"               = "study_design_overview",
  "conditions"                         = "study_design_overview",
  # variables
  "manipulated variables"              = "manipulated_variables",
  "measured variables"                 = "measured_variables",
  "independent variables"              = "design_independent_variables",
  "dependent variables"                = "design_dependent_variables",
  "dependent variable"                 = "design_dependent_variables",
  "dependent"                          = "design_dependent_variables",
  "indices"                            = "indices",
  # blinding / randomisation
  "blinding of experimental treatments" = "blinding",
  "randomization"                      = "randomization",
  # data
  "existing data"                      = "existing_data",
  "explanation of existing data"       = "existing_data_explanation",
  "data collection procedures"         = "data_collection_procedures",
  "data collection"                    = "data_collection_started",
  "data"                               = "data_collection_started",
  # sample size
  "sample size"                        = "sample_size",
  "sample size rationale"              = "sample_size_rationale",
  "sampling and sample size"           = "sample_size",
  "my target sample size is"           = "sample_size",
  "the rationale for my sample size is" = "sample_size_rationale",
  "sample"                             = "sample_size",
  "stopping rule"                      = "stopping_rule",
  "stopping criteria"                  = "stopping_rule",
  "starting and stopping rules"        = "stopping_rule",
  # analysis
  "statistical models"                 = "statistical_tests",
  "statistical technique"              = "statistical_tests",
  "analyses"                           = "statistical_tests",
  "analyses2"                          = "additional_analyses",
  "transformations"                    = "transformations",
  "data transformations"               = "transformations",
  "planned data transformations"       = "transformations",
  "inference criteria"                 = "inference_criteria",
  "method of correction"               = "multiple_testing_correction",
  "reliability criteria"               = "reliability_criteria",
  "exploratory analysis"               = "exploratory_analyses",
  "other planned analysis"             = "exploratory_analyses",
  # exclusions / missing data / outliers
  "data exclusion"                     = "data_exclusion_criteria",
  "data inclusion and exclusion"       = "data_exclusion_criteria",
  "inclusion and exclusion criteria"   = "data_exclusion_criteria",
  "specific exclusion criteria"        = "data_exclusion_criteria",
  "outliers"                           = "outliers_and_exclusions",
  "outliers and exclusions"            = "outliers_and_exclusions",
  "missing data"                       = "missing_data_handling",
  # replication
  "replication importance"             = "replication_importance",
  # other
  "other"                              = "additional_comments",
  "additional information"             = "additional_comments",
  "context and additional information" = "additional_comments"
)

## AsPredicted Schema

ap_schema <- function(table_ap) {
  if (nrow(table_ap) == 0) {
    return(data.frame())
  }

  ap_id <- table_ap$ap_url |>
    sub("^https://aspredicted\\.org/", "", x = _) |>
    sub("\\.pdf.*", "", x = _) |>
    sub("blind\\.php\\?x\\=", "", x = _)

  # a column aspredicted_info() did not give (an older cached result) is NA
  col <- \(name) if (name %in% names(table_ap)) table_ap[[name]] else NA_character_

  data.frame(
    template_name = "AsPredicted",
    id = ap_id,
    link = table_ap$ap_url,
    # (`AP_title` in a result of before the column was called `title`)
    title = dplyr::coalesce(col("title"), col("AP_title")),
    date_created = col("AP_created"),
    date_registered = col("AP_registered"),
    existing_data_explanation = col("AP_data"),
    research_questions = col("AP_hypotheses"),
    design_dependent_variables = col("AP_key_dv"),
    study_design_overview = col("AP_conditions"),
    statistical_tests = col("AP_analyses"),
    outliers_and_exclusions = col("AP_outliers"),
    # version 1.05 of AsPredicted's questions asks about secondary analyses
    # where version 2.00 asks about outliers
    exploratory_analyses = col("AP_secondary"),
    sample_size = col("AP_sample_size"),
    additional_comments = col("AP_anything_else")
  )
}

## Common OSF
common_osf <- function(info) {
  ra <- info$attributes

  list(
    template_name = ra$registration_supplement,
    title = ra$title,
    id = info$id,
    link = paste0("https://osf.io/", info$id),
    date_created = ra$date_created,
    date_modified = ra$date_modified,
    date_registered = ra$date_registered,
    embargo_end_date = ra$embargo_end_date,
    ia_url = ra$ia_url
  )
}


## Withdrawn ----
withdrawn <- function(info) {
  ra <- info$attributes

  common <- common_osf(info)
  extra <- list(
    description = "WITHDRAWN"
  )

  c(common, extra)
}

## Pre-Registration in Social Psychology (van 't Veer & Giner-Sorolla, 2016): Pre-Registration ----
prsp <- function(info) {
  ra <- info$attributes
  # read through an environment, where `$` matches a key exactly: on the list
  # it matched partially, so a missing "84-5" returned "84-56" (U111)
  rr <- ra$registration_responses
  if (!is.list(rr) || is.null(names(rr))) rr <- list()
  prereg_answers <- list2env(rr[nzchar(names(rr))], parent = emptyenv())

  common <- common_osf(info)

  extra <- list(
    research_questions =
      paste(c(
        prereg_answers$`description-hypothesis.question1a`,
        prereg_answers$`84-5`
      ), collapse = " "),
    hypotheses_interactions =
      paste(c(
        prereg_answers$`description-hypothesis.question2a`,
        prereg_answers$`84-7`
      ), collapse = " "),
    manipulation_checks =
      paste(c(
        prereg_answers$`description-hypothesis.question3a`,
        prereg_answers$`84-9`
      ), collapse = " "),
    theoretical_rationale =
      paste(c(
        prereg_answers$`recommended-hypothesis.question5a`,
        prereg_answers$`recommended-hypothesis.question6a`,
        prereg_answers$`84-14`, prereg_answers$`84-16`
      ), collapse = " "),
    design_independent_variables =
      paste(c(
        prereg_answers$`description-methods.design.question2a`,
        prereg_answers$`84-23`
      ), collapse = " "),
    design_dependent_variables =
      paste(c(
        prereg_answers$`description-methods.design.question2b`,
        prereg_answers$`84-25`
      ), collapse = " "),
    design_covariates_moderators =
      prereg_answers$`description-methods.design.question3b`,
    data_exclusion_criteria =
      paste(c(
        prereg_answers$`description-methods.planned-sample.question4b`,
        prereg_answers$`84-30`
      ), collapse = " "),
    data_collection_procedures =
      paste(
        c(
          prereg_answers$`description-methods.planned-sample.question5b`,
          prereg_answers$`description-methods.procedure.question10b`,
          prereg_answers$`84-32`, prereg_answers$`84-44`,
          prereg_answers$`84-47`, prereg_answers$`84-49`
        ),
        collapse = " "
      ),
    sample_size =
      paste(c(
        prereg_answers$`description-methods.planned-sample.question6b`,
        prereg_answers$`84-34`, prereg_answers$`84-36`
      ), collapse = " "),
    stopping_rule =
      paste(c(
        prereg_answers$`description-methods.planned-sample.question7b`,
        prereg_answers$`84-38`
      ), collapse = " "),
    outliers_and_exclusions =
      paste(c(
        prereg_answers$`description-methods.exclusion-criteria.question8b`,
        prereg_answers$`84-41`
      ), collapse = " "),
    fail_safe_exclusion_levels = prereg_answers$`recommended-methods.procedure.question9b`,
    indices =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question1c`,
        prereg_answers$`confirmatory-analyses-second.second.question1c`,
        prereg_answers$`confirmatory-analyses-third.third.question1c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question1c`,
        prereg_answers$`confirmatory-analyses-further.further.question1c`,
        prereg_answers$`84-56`, prereg_answers$`84-68`,
        prereg_answers$`84-80`, prereg_answers$`84-92`
      ), collapse = " "),
    statistical_tests =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question2c`,
        prereg_answers$`confirmatory-analyses-second.second.question2c`,
        prereg_answers$`confirmatory-analyses-third.third.question2c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question2c`,
        prereg_answers$`confirmatory-analyses-further.further.question2c`,
        prereg_answers$`84-58`, prereg_answers$`84-70`,
        prereg_answers$`84-82`, prereg_answers$`84-94`,
        prereg_answers$`84-126`
      ), collapse = " "),
    rationale_covariate =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question3c`,
        prereg_answers$`confirmatory-analyses-second.second.question3c`,
        prereg_answers$`confirmatory-analyses-third.third.question3c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question3c`,
        prereg_answers$`confirmatory-analyses-further.further.question3c`,
        prereg_answers$`84-62`, prereg_answers$`84-74`,
        prereg_answers$`84-84`, prereg_answers$`84-96`
      ), collapse = " "),
    variables_roles_in_analyses =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question4c`,
        prereg_answers$`confirmatory-analyses-second.second.question4c`,
        prereg_answers$`confirmatory-analyses-third.third.question4c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question4c`,
        prereg_answers$`confirmatory-analyses-further.further.question4c`,
        prereg_answers$`84-60`, prereg_answers$`84-72`,
        prereg_answers$`84-86`, prereg_answers$`84-98`
      ), collapse = " "),
    inference_criteria =
      paste(c(
        prereg_answers$`confirmatory-analyses-first.first.question5c`,
        prereg_answers$`confirmatory-analyses-second.second.question5c`,
        prereg_answers$`confirmatory-analyses-third.third.question5c`,
        prereg_answers$`confirmatory-analyses-fourth.fourth.question5c`,
        prereg_answers$`confirmatory-analyses-further.further.question5c`,
        prereg_answers$`84-64`, prereg_answers$`84-76`,
        prereg_answers$`84-88`, prereg_answers$`84-100`
      ), collapse = " "),
    multiple_testing_correction =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question6c`,
        prereg_answers$`84-116`
      ), collapse = " "),
    missing_data_handling =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question7c`,
        prereg_answers$`84-118`
      ), collapse = " "),
    reliability_criteria =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question8c`,
        prereg_answers$`84-120`
      ), collapse = " "),
    transformations =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question9c`,
        prereg_answers$`84-122`
      ), collapse = " "),
    assumptions_and_contingencies =
      paste(c(
        prereg_answers$`recommended-analysis.specify.question10c`,
        prereg_answers$`84-124`
      ), collapse = " "),
    data_collection_started =
      paste(c(
        prereg_answers$`datacompletion`,
        prereg_answers$`84-130`
      ), collapse = " "),
    data_looked =
      paste(c(
        prereg_answers$`looked`,
        prereg_answers$`84-134`
      ), collapse = " "),
    project_dates_start_end =
      paste(c(
        prereg_answers$`dataCollectionDates`,
        prereg_answers$`84-138`
      ), collapse = " "),
    additional_comments =
      paste(c(
        prereg_answers$`additionalComments`,
        prereg_answers$`84-140`
      ), collapse = " ")
  )

  c(common, extra)
}

# prereg schema ----
prereg_schema <- data.frame(
  id = NA_character_,
  date_created = NA_character_,
  template_name = NA_character_,
  registration_narrative_summary = NA_character_,
  title = NA_character_,
  authors = NA_character_,
  description = NA_character_,
  research_questions = NA_character_,
  hypotheses_main = NA_character_,
  hypotheses_interactions = NA_character_,
  manipulation_checks = NA_character_,
  theoretical_rationale = NA_character_,
  additional_comments = NA_character_,
  project_dates_start_end = NA_character_,
  study_type = NA_character_,
  study_design_overview = NA_character_,
  design_independent_variables = NA_character_,
  design_dependent_variables = NA_character_,
  design_covariates_moderators = NA_character_,
  blinding = NA_character_,
  randomization = NA_character_,
  manipulated_variables = NA_character_,
  measured_variables = NA_character_,
  indices = NA_character_,
  existing_data = NA_character_,
  existing_data_explanation = NA_character_,
  data_collection_procedures = NA_character_,
  data_collection_location = NA_character_,
  data_collection_started = NA_character_,
  data_looked = NA_character_,
  sample_size = NA_character_,
  sample_size_rationale = NA_character_,
  stopping_rule = NA_character_,
  fail_safe_exclusion_levels = NA_character_,
  statistical_tests = NA_character_,
  additional_analyses = NA_character_,
  transformations = NA_character_,
  inference_criteria = NA_character_,
  multiple_testing_correction = NA_character_,
  assumptions_and_contingencies = NA_character_,
  variables_roles_in_analyses = NA_character_,
  rationale_covariate = NA_character_,
  reliability_criteria = NA_character_,
  data_exclusion_criteria = NA_character_,
  outliers_and_exclusions = NA_character_,
  missing_data_handling = NA_character_,
  exploratory_analyses = NA_character_,
  replication_description = NA_character_,
  replication_importance = NA_character_,
  effect_size_original = NA_character_,
  confidence_interval_original = NA_character_,
  original_study_conducted = NA_character_,
  region = NA_character_,
  original_sample_size = NA_character_,
  original_population = NA_character_,
  original_data_collection = NA_character_,
  original_materials_available = NA_character_,
  instruction_similarities = NA_character_,
  measure_similarities = NA_character_,
  stimuli_similarities = NA_character_,
  procedure_similarities = NA_character_,
  location_similarities = NA_character_,
  remuneration_similarities = NA_character_,
  participant_similarities = NA_character_,
  differences_influencing_effects = NA_character_,
  date_modified = NA_character_,
  date_registered = NA_character_,
  embargo_end_date = NA_character_,
  ia_url = NA_character_
)

