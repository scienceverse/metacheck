#' Tortured Phrases
#'
#' @description
#' List all sentences that include words in the 'tortured phrases' database: odd replacements of established terms, such as 'preparation data' for 'training data' or 'counterfeit consciousness' for 'artificial intelligence'.
#'
#' @details
#' Tortured phrases are typically produced by software that rewrites text to hide plagiarism, and are a sign that a paper may come from a paper mill. The module searches the text of the paper, without the reference list, for the tortured phrases that the [Problematic Paper Screener](https://dbrech.irit.fr/pls/apex/f?p=9999:5::::::) (PPS) uses (see `pps_tortured()`). The list is downloaded the first time the module runs, from metacheck's [daily copy](https://github.com/scienceverse/snapshots) of the PPS's lists or, when that cannot be reached, from the PPS itself; a newer list is looked for once a day, and `pps_update()` gets it now.
#'
#' Phrases are matched as whole words within one sentence, in any letter case. Commas, slashes and brackets must be the same as in the phrase, so 'Material preparation, data collection' does not match 'preparation data'. A hyphen between the words of the phrase counts as a space ('pre-handling' matches 'pre handling'), but a phrase hyphenated to a word outside it does not match ('self-regulated learning' does not match 'regulated learning'). A few fingerprints ask for words near each other instead of a phrase (such as 'oblivious' and 'blind'): these words match in any order within one sentence, with up to 20 other words between them, and commas, slashes and brackets do not matter. Some fingerprints combine phrases: they also require another phrase in the paper (AND, OR), or are not counted when another word is in the paper (NOT), such as 'surface highlights' when the paper mentions 'specular' highlights. These are applied to the whole paper.
#'
#' The PPS lists a paper when it has 5 or more different tortured phrases, or 1 or more 'obvious' ones. The PPS list does not say which phrases are obvious, and some phrases on the list are ordinary terms in some fields (such as 'feedback processing' and 'neural organization' in psychology and neuroscience). The module therefore gives a red light for 5 or more different phrases, a yellow light for 2 to 4, and a green light for 1, which is still listed in the table.
#'
#' <validation>The module was run on 10,076 papers: 4,724 published papers (BMC Oral Health, International Journal of Oral Science, Journal of Sports Science and Medicine, PLOS ONE and Frontiers in Psychology; PLOS ONE was read both from PDF and from publisher XML, with the same results) and 5,352 preprints (medRxiv, PsyArXiv, SocArXiv, EdArXiv, EcoEvoRxiv, MetaArXiv and SportRxiv). 128 papers had 1 phrase (green): all were ordinary terms in their field, such as 'feedback processing' or 'neural organization'. 3 papers had 2 phrases (yellow), of which 1 was likely real ('DDoS assault' and 'energy effectiveness', in a paper on wireless sensor networks) and 2 were ordinary uses ('Euclidean separation' with 'Mahalanobis separation'; 'discourse samples' with 'neural organization'). No paper had 5 or more (red). Before commas, hyphens and brackets were taken into account, 44 more papers had a phrase, all running across punctuation ('Material preparation, data collection'). The module took 0.03 to 0.05 seconds per paper. How many papers with tortured phrases the module finds has not yet been checked on papers flagged by the Problematic Paper Screener.</validation>
#'
#' @keywords general
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @param paper a paper object or paperlist object
#' @param llm whether this check may use the language model (TRUE or FALSE); the default copies the global setting `llm_use()`. This check calls no model itself, so the value has no effect yet
#'
#' @returns a list
tortured_phrases <- function(paper, llm = llm_use()) {
  # Not a default module: tortured phrases are rare. In 10,076 papers (4,724
  # published, 5,352 preprints) only 1 paper had a likely real case, so this
  # module is not worth running by default; run it when asked for.

  # nothing to check in an empty paper or list: "na", not red or green
  if (.paper_is_empty(paper)) return(.empty_input_result(paper))

  # table ----
  # the list is downloaded the first time it is needed
  pps <- tryCatch(.pps_index(), error = \(e) NULL)
  if (is.null(pps)) {
    return(list(
      traffic_light = "fail",
      summary_text = "The 'tortured phrases' database could not be downloaded from metacheck's daily copy or from the Problematic Paper Screener, so the text was not checked."
    ))
  }
  sentences <- text_search(paper)
  hits <- .pps_match(sentences, pps$terms)

  table <- sentences[hits$row, , drop = FALSE]
  # the phrase as the sentence writes it ("DDoS assault", not "ddos assault")
  table$tortured_phrase <- .pps_as_written(hits$term, table$text)
  table$expected <- pps$df$expected[hits$fp_id]
  table$fingerprint <- pps$df$fingerprint[hits$fp_id]
  table <- dplyr::relocate(table, tortured_phrase, expected, fingerprint, .after = text)

  # summary_table ----
  # the number of different phrases: one phrase can be in several fingerprints
  # ("delicate information", alone and with "sensitive data")
  summary_table <- dplyr::distinct(data.frame(paper_id = table$paper_id, term = hits$term)) |>
    dplyr::count(paper_id, name = "tortured_phrases")

  # traffic light ----
  n_max <- if (nrow(summary_table)) max(summary_table$tortured_phrases) else 0
  # a single phrase is green: in 10,076 papers it was never a real case
  tl <- if (n_max >= 5) "red" else if (n_max >= 2) "yellow" else "green"

  # summary_text ----
  # sentences, not phrases: a sentence with two phrases is counted once
  n_fp <- length(unique(hits$term))
  n_sent <- length(unique(hits$row))
  found <- sprintf("We found %d sentence%s that include%s words in the 'tortured phrases' database.",
                   n_sent, ifelse(n_sent == 1, "", "s"), ifelse(n_sent == 1, "s", ""))
  summary_text <- if (n_fp == 0) {
    "No sentences include words in the 'tortured phrases' database."
  } else {
    found
  }

  # report ----
  if (n_fp == 0) {
    report <- c(
      "No sentences include words in the 'tortured phrases' database of the Problematic Paper Screener.",
      sprintf("We used the database as it was on %s.", format(attr(pps$df, "date")))
    )
  } else {
    # what the database holds, the same for every light
    about <- "The database lists odd replacements of established terms, such as 'preparation data' for 'training data', which are typically produced by software that rewrites text to hide plagiarism."
    contain <- sprintf("%s %d %sphrase%s from the database%s.",
                       ifelse(n_sent == 1, "This sentence contains", "These sentences contain"),
                       n_fp, ifelse(n_fp == 1, "", "different "), ifelse(n_fp == 1, "", "s"),
                       ifelse(tl == "green" && n_fp > 1, ", no more than 1 per paper", ""))
    report_text <- if (tl == "red") {
      paste(found, contain, about,
            "The Problematic Paper Screener lists papers with 5 or more such phrases as possibly problematic. Check whether the text was rewritten by such software, and use the established terms.")
    } else if (tl == "yellow") {
      paste(found, contain, about,
            "Some phrases in the database are also ordinary terms in some fields. Check each sentence, and use the established term where the phrase replaces one.")
    } else {
      paste(found, contain, about,
            sprintf("A single phrase is usually an ordinary use of the words, as some phrases in the database are ordinary terms in some fields. Check %s sentence, and use the established term if the phrase replaces one.",
                    ifelse(n_sent == 1, "the", "each")))
    }

    guidance <- c(
      "For the study that identified tortured phrases, see:",
      format_ref(tortured_ref),
      "For the Problematic Paper Screener, which keeps the 'tortured phrases' database, see:",
      format_ref(pps_ref),
      sprintf("We used the 'tortured phrases' database as it was on %s, downloaded from %s. New tortured phrases can be reported on the [Fingerprints page of the Problematic Paper Screener](https://dbrech.irit.fr/pls/apex/f?p=9999:5::::::). Update the database with `pps_update()`.",
              format(attr(pps$df, "date")),
              local({
                source <- attr(pps$df, "source") %||% ""
                if (grepl("/databases/pps/", source, fixed = TRUE)) {
                  "metacheck's [daily copy](https://github.com/scienceverse/snapshots) of the Problematic Paper Screener's list"
                } else if (grepl("problematic-paper-screener-backup", source, fixed = TRUE)) {
                  # a list downloaded by metacheck 0.6.0.38 or earlier
                  "its former [backup on GitHub](https://github.com/scienceverse/problematic-paper-screener-backup), as the Problematic Paper Screener could not be reached"
                } else {
                  "the Problematic Paper Screener"
                }
              }))
    )

    cols <- c("tortured_phrase", "expected", "text", "header")
    # a phrase in two fingerprints with the same established term is shown once
    once <- !duplicated(data.frame(hits$row, hits$term, table$expected))
    report_table <- table[once, cols, drop = FALSE]
    # for some phrases the database gives no term, only "???" or "(?)"
    report_table$expected <- sub("^[?()]+$", "not given in the database", report_table$expected)
    names(report_table) <- c("Phrase in the Database", "Established Term", "Text", "Section Header")

    report <- c(
      report_text,
      scroll_table(report_table),
      collapse_section(guidance)
    )
  }

  # return list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = 0,
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

tortured_ref <- bibentry(
  bibtype = "Misc",
  title = "Tortured phrases: A dubious writing style emerging in science. Evidence of critical issues affecting established journals",
  author = c(person(given = "G.", family = "Cabanac"),
             person(given = "C.", family = "Labbé"),
             person(given = "A.", family = "Magazinov")),
  year = "2021",
  publisher = "arXiv",
  doi = "10.48550/arXiv.2107.06751"
)

pps_ref <- bibentry(
  bibtype = "Misc",
  title = "The 'Problematic Paper Screener' automatically selects suspect publications for post-publication (re)assessment",
  author = c(person(given = "G.", family = "Cabanac"),
             person(given = "C.", family = "Labbé"),
             person(given = "A.", family = "Magazinov")),
  year = "2022",
  publisher = "arXiv",
  doi = "10.48550/arXiv.2210.04895"
)
