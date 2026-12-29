#' Ethics Approval Check
#'
#' @description
#' This module searches for statements of ethics approval, IRB approval,
#' institutional review board approval, and related terms.
#'
#' @details
#' The module looks in every sentence for a statement about ethics, and gives
#' its kind (`ethics_kind`; the patterns are in `R/ethics-statements.R`):
#' - `approval`: an ethics committee approved or reviewed the study. The names
#'   of committees differ: institutional review board (IRB), research ethics
#'   committee, "Committee on Activities Involving Human Subjects", "Human
#'   Investigation Committee", animal care and use committee (IACUC), "Comité
#'   d'éthique", "Ethikkommission". Short abbreviations (REC, REB, DEC, IEC,
#'   IvD, CEEA) count only beside a word such as "approved" or "ethics", as
#'   they also stand for other things (IEC is a technical standard, a type of
#'   cell and a French grant);
#' - `not_needed`: no approval was needed, the study was exempt, or the paper
#'   says that it had no human participants or animals;
#' - `permit`: another authority approved the study (a ministry, a university,
#'   a data protection agency), or the authors had a permit or licence;
#' - `rules`: the study followed ethical rules (the Declaration of Helsinki,
#'   the guidelines of the American Psychological Association) or the law on
#'   animal research, and the sentence names no approval.
#'
#' Under a heading about ethics, short sentences count too ("Not applicable.",
#' "This study was approved by MIT.").
#'
#' Not counted: ethics as a topic, the editorial board of a journal, the
#' Committee on Publication Ethics, approval of the manuscript by its authors
#' or of a drug by an agency, and a template line the authors have not filled
#' in ("[Add ethics approval ... here.]"). Informed consent alone is no
#' statement either; the report says so when it is all the paper mentions.
#'
#' **When a statement is expected**
#'
#' The module sorts each paper by where its data came from (the internal
#' `.data_source()`; the signs and how the rule was tested are described in
#' `R/data-source.R`):
#' - `own`: the authors collected data from people or animals, for this paper,
#'   in an earlier study of their own, or (a protocol) will collect them;
#' - `existing_records`: records about individual people that the authors
#'   obtained for this study, such as hospital records or a cohort;
#' - `existing_unclear`: existing data about people from a source the module
#'   could not identify;
#' - `open_resource`: an open resource any researcher can use, such as UK
#'   Biobank or NHANES;
#' - `none`: no data about people or animals (a review, simulation,
#'   commentary, theory, tutorial, coding of published papers, or figures
#'   about groups);
#' - `uncertain`: the signs were missing or pointed both ways;
#' - `other_language`: the article is not in English, and the module, which
#'   looks for English words, does not judge it;
#' - `no_text`: the paper has no text.
#'
#' A statement is expected for `own`, `existing_records` and
#' `existing_unclear`. A paper without a statement in these classes, or in
#' `uncertain`, is flagged. The module reads the text, and the results of
#' `power`, `stat_p_exact`, `stat_check`, `repo_check`, `data_check` and
#' `prereg_check` when they ran before it (run it after them); without
#' `stat_p_exact`, it finds the p-values in the text.
#'
#' On 2,013 journal articles in English, drawn at random from 34 collections
#' and not used to make the rules, the module reported 535 as lacking a
#' statement, and 472 of these (88%) did lack one (the earlier version: 463 of
#' 728, 64%). It reported 472 of the 498 articles (95%) that needed a statement
#' and had none. Whether an article needed and had a statement was judged by
#' language-model readers, not by people. The main errors: people's data in an
#' open resource the module does not know, articles that describe other studies
#' in the words of a new one, plants or insects that were "recruited", and tissue
#' or animals mentioned only once.
#'
#' **With a language model**
#'
#' When a large language model is used (`llm_use(TRUE)`, or `llm = TRUE` for
#' this module), it gets one question about each paper that would be flagged:
#' who or what was studied, how the authors got the data, and whether there is
#' a statement. It reads the title, the abstract, the method and other sentences
#' that may matter. The paper stays flagged only when the model also says that
#' it needs a statement and finds none. A statement the model finds counts only
#' when the words it quotes are in the paper (`ethics_source` is then "llm").
#' Papers that are not in English, which the rules do not judge, are judged by
#' the model alone. Papers that the rules do not flag are not sent to the model.
#'
#' The columns `llm_studied`, `llm_origin` and `llm_statement` give its answers,
#' and `data_source_rules` the class of the rules. `data_source` can then also be
#' `animals_observed`: animals that were only watched or counted, for which no
#' statement is expected. The model gives one answer about a paper that analyses
#' an open dataset and also has participants of its own. When the rules find that
#' people were paid, or recruited on a platform such as Prolific, the paper
#' therefore stays flagged when the model says that the data are open or not
#' about people. When more papers need a question than `llm_max_calls()`
#' allows, or the model gives no usable answer, the result of the rules is used.
#'
#' The traffic light is red when the rules and the model both say, each on their
#' own, that the authors collected data from people, and neither finds a
#' statement. It is yellow for every other paper that may lack one: records about
#' people, animals or tissue, articles in other languages, papers the rules were
#' not sure about, papers for which the two disagree, and papers for which no
#' sentence can be shown that the rules found or that the model quoted word for
#' word. The report then shows the sentence closest to the words of the model,
#' or names the parts of the paper that the model read. Without a model it is
#' never red. The column `ethics_flag` gives the color of each paper. On the
#' validation articles and on 454 articles of Collabra: Psychology, Open Mind and
#' the Journal of Sports Sciences, 690 of 700 red reports (99%) were right, and 34
#' of 73 yellow reports about articles in English (47%). On the three journals
#' alone, which were not used to make the rules, this was 239 of 245 and 12 of 36.
#'
#' On the 2,013 articles in English, with the model gpt-oss:120b, 469 of 493
#' reports (95%) were right, and 469 of the 498 missing statements (94%) were
#' reported. The requirement that the quoted words are in the paper was added
#' after this test. After repairs of mistakes in *Psychological Science* (#961),
#' 473 of 492 reports were right, and 473 of the 498 missing statements were
#' reported; these articles had by then also been used to improve the rules. Of 87 articles in other languages, the model reported 30, 18
#' of them rightly, and 18 of the 22 missing statements. Other models have not
#' been validated. See scienceverse/validation, folder ethics_check.
#'
#' @keywords general
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param use_bibr logical; when `TRUE`, respects confident bibr
#'   `info$paper_type` classifications for non-live-data papers (`review`,
#'   `meta_analysis`, `commentary`, `corrigendum`, `erratum`, `retraction`),
#'   treating them as `data_source = "none"` / `needs_ethics = FALSE` (opt-in
#'   pending validation; default `FALSE`)
#' @param seed a seed for the LLM
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`
#'
#' @returns a list
ethics_check <- function(paper, use_bibr = FALSE, seed = 8675309, llm = llm_use()) {

  ## ethics statements ----
  table <- text_search(paper)
  table$ethics_kind <- .ethics_kind(table$text, table$header)
  table <- table[!is.na(table$ethics_kind), ]
  table$ethics <- rep(TRUE, nrow(table))
  if (!"text" %in% names(table)) table$text <- character(0)

  # where the data came from ----
  # read from the text, and from the results of the modules that ran before
  # this one (see .data_source() in R/data-source.R). A for loop, not
  # lapply(): get_prev_outputs() looks two frames up for the chain.
  prev <- list()
  for (m in c("power", "stat_p_exact", "stat_check", "repo_check", "data_check", "prereg_check")) {
    if (is.null(get_prev_outputs(m, "traffic_light"))) next
    prev[[m]] <- list(table = get_prev_outputs(m, "table"),
                      ownership = get_prev_outputs(m, "ownership"))
  }
  ds <- .data_source(paper, prev = prev)
  source_table <- ds$evidence
  # the sentences that show the authors' own data collection, under the
  # name the run scripts of the preprint repositories count (totals.py)
  source_table$live_data <- source_table$sign %in% "own"

  # re-order by paper_id and text_id
  paper_ids <- paper_id(paper)
  table$paper_id <- factor(table$paper_id, paper_ids)
  table <- dplyr::arrange(table, paper_id, text_id)
  table$paper_id <- as.character(table$paper_id)

  # summary_table ----
  all_ids <- data.frame(paper_id = paper_ids)

  if (nrow(table) > 0) {
    ethics_summary <- table |>
      summarise(
        ethics_approved = any(ethics),
        # the strongest kind the paper has
        ethics_kind = intersect(.es_kinds, ethics_kind)[1],
        ethics_statements = list(unique(text[ethics])),
        .by = paper_id
      )
    ethics_na <- lengths(ethics_summary$ethics_statements) == 0
    ethics_summary$ethics_statements[ethics_na] <- NA_character_
  } else {
    ethics_summary <- dplyr::tibble(
      paper_id = character(0),
      ethics_approved = logical(0),
      ethics_kind = character(0),
      ethics_statements = list()
    )
  }

  source_summary <- ds$summary
  names(source_summary)[names(source_summary) == "signs"] <- "data_source_signs"
  source_summary$data_source_statements <- lapply(source_summary$paper_id, \(id) {
    s <- unique(source_table$text[source_table$paper_id == id])
    if (length(s)) s else NA_character_
  })

  summary_table <- all_ids |>
    dplyr::left_join(ethics_summary, by = "paper_id") |>
    dplyr::left_join(source_summary, by = "paper_id")
  summary_table$ethics_approved[is.na(summary_table$ethics_approved)] <- FALSE
  # vapply()/lengths(), not sapply(): for no papers sapply() returned list(),
  # and indexing with it stopped ("invalid subscript type 'list'", U79)
  ethics_null <- vapply(summary_table$ethics_statements, is.null, logical(1))
  summary_table$ethics_statements[ethics_null] <- NA_character_

  # Optional bibr paper_type override (D85): non-live-data papers confidently
  # classified by bibr do not require an ethics statement.
  if (isTRUE(use_bibr)) {
    skipped <- .paper_skipped_types(paper, .PAPER_NO_LIVE_DATA)
    if (length(skipped)) {
      hit <- summary_table$paper_id %in% names(skipped)
      if (any(hit)) {
        hit_ids <- summary_table$paper_id[hit]
        summary_table$data_source[hit] <- "none"
        summary_table$needs_ethics[hit] <- FALSE
        summary_table$data_source_signs[hit] <- paste0(
          "bibr paper_type: ", unname(skipped[hit_ids])
        )
        summary_table$data_source_statements[hit] <- rep(list(NA_character_), sum(hit))
        if (nrow(source_table)) {
          source_table <- source_table[!(source_table$paper_id %in% hit_ids), , drop = FALSE]
        }
      }
    }
  }

  # The ethics statement the article declares (a paper read from a
  # publisher's XML has it in `info$ethics_statement`) wins over a search
  # that found nothing: it is the statement. `ethics_source` says where the
  # statement is from: "text", "metadata" or "both"; NA when neither.
  declared <- .ethics_declared(paper)
  k <- match(summary_table$paper_id, declared$paper_id)
  in_meta <- !is.na(k)
  in_text <- summary_table$ethics_approved
  summary_table$ethics_source <- ifelse(in_text & in_meta, "both",
                                        ifelse(in_meta, "metadata", ifelse(in_text, "text", NA_character_)))
  only_meta <- in_meta & !in_text
  summary_table$ethics_approved[only_meta] <- TRUE
  summary_table$ethics_statements[only_meta] <- as.list(declared$text[k[only_meta]])
  summary_table$ethics_kind[only_meta] <- .ethics_kind(declared$text[k[only_meta]], rep("Ethics statement", sum(only_meta)))

  # ask an LLM about the papers that would be flagged ----
  # and about those in another language, which the rules do not judge
  answers <- NULL   # one row per paper the LLM was asked about
  llm_note <- NULL  # why the LLM gave no answers
  if (llm_use()) {
    ask <- !summary_table$ethics_approved &
      (summary_table$needs_ethics %in% TRUE | summary_table$data_source %in% c("uncertain", "other_language"))
    n_ask <- sum(ask)
    if (n_ask > llm_max_calls()) {
      llm_note <- sprintf(
        "The papers were not checked by the LLM: this needs %d calls, but the maximum number of calls is set to %d. Set `llm_max_calls(%d)` (or higher) to allow it.",
        n_ask, llm_max_calls(), n_ask
      )
    } else if (n_ask > 0) {
      # the parts of each article that the model reads (`sent`) are kept
      # apart from the question, so that the question stays as it was
      questions <- .ethics_questions(paper, summary_table$paper_id[ask])
      asked <- .ethics_ask(questions[c("paper_id", "input")], seed)
      if (!is.null(asked)) {
        answers <- .ethics_verdict(asked$table)
        answers$sent <- questions$sent[match(answers$paper_id, questions$paper_id)]
      }
      n_failed <- if (is.null(answers)) n_ask else sum(!answers$answered)
      if (n_failed == n_ask) {
        answers <- NULL
        llm_note <- "The LLM check failed to run, so this result comes from the search rules alone."
      } else if (n_failed > 0) {
        llm_note <- sprintf("The LLM gave no usable answer for %d paper%s; the result for %s comes from the search rules alone.",
                            n_failed, plural(n_failed), plural(n_failed, "it", "them"))
      }
    }
  }
  if (!is.null(answers)) {
    a <- answers[match(summary_table$paper_id, answers$paper_id), ]
    answered <- a$answered %in% TRUE
    summary_table$data_source_rules <- summary_table$data_source
    summary_table$llm_studied <- a$studied
    summary_table$llm_origin <- a$origin
    summary_table$llm_statement <- a$statement

    # the class of the rules stays when the LLM cannot tell where the data came
    # from, and when the paper says that people were paid or recruited on a
    # platform: the LLM gives one answer, and can choose an open dataset the
    # paper also analyses
    paid <- summary_table$data_source %in% "own" &
      grepl("payment or a recruitment platform", summary_table$data_source_signs, fixed = TRUE)
    kept <- answered & paid & !a$data_source %in% c("own", "existing_records")
    changed <- answered & a$data_source != summary_table$data_source & !kept &
      !(a$data_source %in% "existing_unclear" & summary_table$needs_ethics %in% TRUE)
    summary_table$data_source[changed] <- a$data_source[changed]
    summary_table$needs_ethics[changed] <- a$data_source[changed] %in% c("own", "existing_records", "existing_unclear")
    summary_table$data_source_signs[changed] <- "the answer of a language model"
    summary_table$data_source_statements[changed] <- as.list(ifelse(nzchar(a$data_quote), a$data_quote, NA_character_)[changed])
    source_table <- source_table[!source_table$paper_id %in% summary_table$paper_id[changed], , drop = FALSE]

    found <- answered & !is.na(a$ethics_kind)
    summary_table$ethics_approved[found] <- TRUE
    summary_table$ethics_kind[found] <- a$ethics_kind[found]
    summary_table$ethics_statements[found] <- as.list(a$statement_quote[found])
    summary_table$ethics_source[found] <- "llm"
  }

  # traffic_light + summary_text ----
  # A statement is expected for the authors' own data and for records
  # obtained for the study; a paper whose data source is uncertain is
  # flagged too, as we could not rule out that it needs one.
  needs     <- summary_table$needs_ethics %in% TRUE
  uncertain <- summary_table$data_source %in% "uncertain"
  approved  <- summary_table$ethics_approved
  # red: the search rules and the LLM both say, each on their own, that the
  # authors collected data from people, and neither found a statement. Nearly
  # all of these reports are right; of the other reports about half are
  missing <- (needs | uncertain) & !approved
  certain <- if (is.null(answers)) rep(FALSE, length(missing)) else {
    missing & answered & summary_table$data_source_rules %in% "own" &
      a$studied %in% "people" & a$origin %in% "collected" & !a$quote_missing %in% TRUE &
      # and a sentence of the paper can be shown: one the search rules found, or
      # the words of the model when they are in the paper
      (summary_table$paper_id %in% source_table$paper_id | (nzchar(a$data_quote) & !a$data_quote_closest %in% TRUE))
  }
  summary_table$ethics_flag <- ifelse(certain, "red", ifelse(missing, "yellow", NA_character_))
  n_check   <- sum(needs | uncertain)
  n_missing <- sum(needs & !approved)
  n_unsure  <- sum(uncertain & !approved)
  n_red     <- sum(certain)
  n_yellow  <- sum(missing) - n_red
  tl <- if (n_red > 0) {
    "red"
  } else if (n_yellow > 0) {
    # without an LLM never red: too many reports of the search rules alone are wrong (#695, point 2)
    "yellow"
  } else if (n_check > 0) {
    "green"
  } else {
    "na"
  }
  n <- nrow(summary_table)
  summary_text <- if (!is.null(answers) && n_red + n_yellow > 0) {
    paste(c(
      if (n_red > 0) sprintf(
        "%d of %d paper%s reported data that the authors collected from people, and lacked an ethics statement.",
        n_red, n, plural(n)),
      if (n_yellow > 0) sprintf(
        "%d of %d paper%s might need an ethics statement, and we found none.",
        n_yellow, n, plural(n))
    ), collapse = " ")
  } else if (n_missing + n_unsure > 0) {
    paste0(
      if (n_missing > 0) sprintf(
        "%d of %d paper%s appeared to report data about people or animals that need an ethics statement, and lacked one.",
        n_missing, n, plural(n)),
      if (n_missing > 0 && n_unsure > 0) " ",
      if (n_unsure > 0) sprintf(
        "For %d of %d paper%s we could not tell whether %s data about people or animals, and found no ethics statement.",
        n_unsure, n, plural(n), if (n_unsure == 1) "it reports" else "they report")
    )
  } else if (n_check > 0) {
    "All papers that appeared to report data about people or animals that need an ethics statement contained one."
  } else {
    "No papers appeared to report data about people or animals that need an ethics statement."
  }
  n_language <- sum(summary_table$data_source %in% "other_language")
  if (n_language > 0) {
    not_read <- sprintf("%d of %d paper%s appeared not to be in English, and could not be checked.", n_language, n, plural(n))
    summary_text <- if (n_language == n) not_read else paste(summary_text, not_read)
  }
  summary_text <- paste(c(summary_text, llm_note), collapse = " ")

  # report ----
  # each statement quoted once: one found at several text_ids was quoted
  # each time (U102)
  report <- NULL

  if (nrow(summary_table) == 1) {
    quote <- \(x, max = 3) paste0("> ", utils::head(unique(x), max), collapse = "\n\n")
    src <- summary_table$data_source[[1]]
    is_approved <- summary_table$ethics_approved[[1]]
    statements <- unique(table$text[table$ethics])
    # the declared statement, when the search found none
    if (!length(statements) && is_approved) statements <- unlist(summary_table$ethics_statements[[1]])
    evidence <- source_table$text
    judged <- !is.null(answers)
    changed <- judged && !identical(src, summary_table$data_source_rules[[1]])
    if (changed) evidence <- answers$data_quote[nzchar(answers$data_quote)]
    # no sentence from the search rules: the words of the model, or the
    # sentence closest to them
    if (judged && !length(evidence)) evidence <- answers$data_quote[nzchar(answers$data_quote)]
    closest <- judged && length(evidence) && answers$data_quote_closest %in% TRUE && identical(evidence, answers$data_quote)
    # the words of the model when they are not in the paper word for word
    said <- if (judged) substr(gsub("\\s+", " ", answers$data_quote_model), 1, 300) else ""
    loose <- judged && nzchar(said) && (closest || !length(evidence))
    signs <- summary_table$data_source_signs[[1]]

    main <- switch(src,
      own = if (is_approved) {
        "The paper appears to report data that the authors collected from people or animals, and it has an ethics statement."
      } else if (certain) {
        "The paper reports data that the authors collected from people, but we found no ethics statement. Such data need one: approval by an ethics committee, or a reason why none was needed. The study may have been approved; if so, add the approval to the paper. This report can be wrong when the paper reviews or analyses the studies of others."
      } else {
        "The paper appears to report data that the authors collected from people or animals, but we found no ethics statement. Such data need one: approval by an ethics committee, or a reason why none was needed. We based this on the sentences below. A paper can describe someone else's study in the same words; if these data are not the authors' own, no statement is needed."
      },
      existing_records = if (is_approved) {
        "The paper appears to analyse records about individual people that the authors obtained for this study, and it has an ethics statement."
      } else {
        "The paper appears to analyse records about individual people that the authors obtained for this study, such as hospital records or a cohort, but we found no ethics statement. Such analyses usually need an approval or a waiver from an ethics committee."
      },
      existing_unclear = if (is_approved) {
        "The paper appears to analyse data about people, from a source we could not identify, and it has an ethics statement."
      } else {
        "The paper appears to analyse data about people, but we could not tell where the data came from. If the authors collected them, or obtained records for this study, an ethics statement is needed. If they come from an open resource such as UK Biobank or NHANES, it is not. We found no ethics statement."
      },
      open_resource = "The paper appears to analyse an open resource, which needs no ethics statement of its own.",
      animals_observed = "The paper appears to report data about animals that were only watched, counted or recorded, so we do not expect an ethics statement.",
      none = if (changed) {
        "The paper does not appear to report data about individual people or animals, so we do not expect an ethics statement."
      } else sprintf("The paper does not appear to report data about individual people or animals (%s), so we do not expect an ethics statement.",
                     if (nzchar(signs)) paste("we found:", signs) else
                       "we found no method part, no sample description and no statistical results, and at most one sign that the authors collected data"),
      uncertain = if (is_approved) {
        "We could not tell whether this paper reports data about people or animals, but it has an ethics statement."
      } else {
        "We could not tell whether this paper reports data about people or animals: the signs we look for were missing or pointed both ways. If it does, it needs an ethics statement, and we found none."
      },
      other_language = "The article does not appear to be in English. This check looks for English words, so it cannot tell whether an ethics statement is needed.",
      no_text = "The paper has too little text to check."
    )
    if (!length(evidence) || loose) main <- sub(" We based this on the sentences below.", "", main, fixed = TRUE)
    parts <- main
    if (length(evidence) > 0 && closest) {
      parts <- c(parts, paste0("The language model based this on words such as \"", said, "\". These are not in the paper word for word. This is the sentence of the paper closest to them:\n\n", quote(evidence)))
    } else if (loose) {
      parts <- c(parts, paste0("The language model based this on words such as \"", said, "\". We could not find these words, or a sentence like them, in the parts of the paper that it read (", answers$sent, "), so please check them."))
    } else if (length(evidence) > 0) {
      parts <- c(parts, paste0("We based this on:\n\n", quote(evidence)))
    } else if (judged && src %in% c("own", "existing_records", "existing_unclear", "uncertain")) {
      parts <- c(parts, paste0("We cannot show a sentence of the paper for this: the language model did not point to one. It read ", answers$sent, "."))
    } else if (nzchar(signs) && !src %in% "none" && !identical(signs, "the answer of a language model")) {
      parts <- c(parts, paste0("We based this on: ", signs, "."))
    }
    if (judged) parts <- c(parts, .ethics_llm_text(summary_table, answers, asked))
    if (!is.null(llm_note)) parts <- c(parts, llm_note)
    if (is_approved && summary_table$ethics_kind[[1]] %in% "rules" && summary_table$needs_ethics[[1]] %in% TRUE) {
      parts <- c(parts, "The statement says that the study followed ethical rules, but not that an ethics committee approved it or that no approval was needed.")
    }
    if (is_approved && summary_table$ethics_kind[[1]] %in% "not_needed" && src %in% "own") {
      parts <- c(parts, "The statement says that no approval was needed, or that the study had no human participants or animals. Check that this is right for these data.")
    }
    if (!is_approved && summary_table$needs_ethics[[1]] %in% TRUE && grepl("consent", signs, fixed = TRUE)) {
      parts <- c(parts, "The paper mentions informed consent. That is not an approval by an ethics committee.")
    }
    if (is_approved) {
      parts <- c(parts, paste0("Ethics statement:\n\n", quote(statements, Inf)))
    }
    report <- paste(parts, collapse = "\n\n")
  }

  # return a list ----
  result <- list(
    table = dplyr::bind_rows(table, source_table),
    summary_table = summary_table,
    na_replace = list(ethics_approved = FALSE),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
  # the full answers of the LLM, with its quotes and explanations
  if (!is.null(answers)) result$llm_answers <- answers[setdiff(names(answers), "input")]
  result
}

#' What the LLM added, for the report about one paper
#'
#' @param summary_table the summary table of ethics_check, one row
#' @param answers the output of `.ethics_verdict()`, one row
#' @param asked the output of `.ethics_ask()`
#' @returns a string
#' @noRd
.ethics_llm_text <- function(summary_table, answers, asked) {
  language <- summary_table$data_source_rules %in% "other_language"
  reason <- if (language) {
    "because our search rules only work for articles in English"
  } else {
    "because our search rules found no ethics statement and could not rule out that one is needed"
  }
  outcome <- if (summary_table$ethics_source %in% "llm") {
    "It found the statement below. Check that this statement is about this study."
  } else if (answers$answered && !answers$data_source %in% c("own", "existing_records", "existing_unclear") &&
             summary_table$needs_ethics %in% TRUE) {
    "It judged that the data are not about people or animals, or come from an open resource. The paper also says that people were paid or recruited on a platform, so we still expect a statement about them."
  } else if (!summary_table$needs_ethics %in% TRUE) {
    "It judged that no statement is needed. A language model can be wrong; if the authors did collect data from people or animals, or obtained records about them, a statement is needed."
  } else {
    paste(c(
      if (answers$quote_missing) {
        "It also judged that a statement is needed. It named one, but the words it quoted are not in the text it read, so we did not count it."
      } else {
        "It also judged that a statement is needed, and found none."
      },
      if (language) {
        "In our validation with the model gpt-oss:120b, 60% of such reports about articles in other languages were right (18 of 30), so please check this yourself."
      } else if (summary_table$ethics_flag %in% "red") {
        "In our validation with the model gpt-oss:120b, 99% of such reports were right (690 of 700)."
      }
    ), collapse = " ")
  }
  if (!language && summary_table$ethics_flag %in% "yellow") {
    outcome <- paste(outcome, "This report is uncertain. In our validation with the model gpt-oss:120b, 47% of such reports were right (34 of 73), so please check yourself whether the study needed an ethics statement, and whether the paper has one.")
  }
  paste(c(
    sprintf("We asked the LLM model '%s' about this paper, %s.", asked$model, reason),
    outcome,
    if (!asked$structured) "The provider does not support structured outputs for this schema, so prompt-based extraction was used instead."
  ), collapse = " ")
}

#' The ethics statement an article declares
#'
#' @param paper a paper object or paperlist object
#' @returns a data frame: `paper_id` and `text`, a row per paper whose info
#'   table has a declared statement (a paper read from a publisher's XML)
#' @noRd
.ethics_declared <- function(paper) {
  empty <- data.frame(paper_id = character(0), text = character(0))
  info <- tryCatch(paper_table(paper, "info"), error = function(e) NULL)
  if (!is.data.frame(info) || !all(c("paper_id", "ethics_statement") %in% names(info))) return(empty)
  has <- !is.na(info$ethics_statement) & nzchar(info$ethics_statement)
  # some publishers list any text here: "The authors have nothing to report.",
  # or only that consent was given
  text <- as.character(info$ethics_statement)
  has <- has & (!is.na(.ethics_kind(text, rep("Ethics statement", length(text)))) |
    !.ds_has("nothing to report|consent", text))
  data.frame(paper_id = as.character(info$paper_id[has]), text = text[has])
}
