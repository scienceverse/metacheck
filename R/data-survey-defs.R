# -- Qualtrics survey-definition (.qsf) parsing --------------------------------
# A .qsf is JSON: one object with SurveyEntry (survey metadata) and
# SurveyElements (an array of elements). The question elements have
# Element == "SQ"; their Payload carries the wording and response options. The
# exported data column name is the Payload's DataExportTag; matrix / multi-answer
# questions expand into one column per Choice, named <DataExportTag>_<choiceKey>
# (an explicit ChoiceDataExportTags overrides the suffix). We reconstruct those
# names so the labels join data_check's columns, but the reconstruction is not
# guaranteed to match every export version's headers (Qualtrics has inserted an
# "x" into some matrix column names -- see ropensci/qualtRics#144); a row that
# finds no matching data column simply contributes no label. Everything here is
# deterministic -- no LLM, no network, jsonlite only.

# Strip HTML tags / entities from Qualtrics display text to plain prose.
.qsf_strip_html <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  x <- as.character(x)[1]
  if (is.na(x)) return(NA_character_)
  x <- gsub("<[^>]+>", " ", x)          # tags
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("[[:space:]]+", " ", x)     # collapse whitespace (incl. newlines)
  x <- trimws(x)
  if (nzchar(x)) x else NA_character_
}

# The display text of a Qualtrics Choices / Answers option object. Each option is
# keyed by its code and holds a `Display` string (occasionally a nested list).
.qsf_option_display <- function(opt) {
  d <- opt$Display %||% opt$display %||% NULL
  if (is.list(d)) d <- unlist(d, use.names = FALSE)[1]
  .qsf_strip_html(d)
}

# Encode a Choices- or Answers-style option list (code -> option object) as the
# same value-labels JSON haven uses ({"1":"Strongly disagree",...}), so it flows
# through the identical codebook / OSD machinery.
.qsf_value_labels <- function(opts) {
  if (is.null(opts) || !length(opts)) return(NA_character_)
  codes  <- names(opts)
  labels <- vapply(opts, .qsf_option_display, character(1))
  .encode_value_labels(codes, labels)
}

# Reconstruct the export column name for one choice of a matrix / multi-answer
# question, matching exactly what Qualtrics writes to the CSV header. `tag` is
# the question DataExportTag ("SV", "POWER.PP1"); `choice_tag` is that choice's
# ChoiceDataExportTag when present (else NA); `code` is the raw choice key.
# Qualtrics stores the choice tag in one of two shapes:
#   (a) the FULL column name Qualtrics exports for this choice -- which may or may
#       not share the question's prefix. Examples: "SV_1" (shares stem "SV"),
#       "POWER.PP1_1" (shares "POWER.PP1"), and -- critically -- "STATUS.PP1_8"
#       for a question tagged "POWER.PP1" (a matrix whose choice tags carry a
#       DIFFERENT alpha stem than the question). All three ARE the CSV column.
#   (b) a bare per-choice suffix: a pure number ("1", "12") or a short reserved
#       token ("TEXT"), which must be appended to the question tag: "Q3_1".
# The old rule only recognised (a) when the choice tag started with the question
# tag, so a differently-stemmed choice tag ("STATUS.PP1_8") was wrongly prefixed
# to "POWER.PP1_STATUS.PP1_8" and never matched the data. Correct test: a choice
# tag is a FULL column name when it carries its OWN alphabetic stem (a letter
# followed later by a separator), i.e. it is more than a bare numeric/reserved
# suffix. Then use it verbatim; otherwise append it to the question tag.
.qsf_export_col <- function(tag, choice_tag, code) {
  tag <- trimws(as.character(tag))
  if (!is.na(choice_tag) && nzchar(choice_tag)) {
    ct <- trimws(choice_tag)
    # (a1) shares the question's stem -> full column name, verbatim.
    if (startsWith(tolower(ct), tolower(paste0(tag, "_"))) ||
        identical(tolower(ct), tolower(tag)))
      return(ct)
    # (a2) carries its OWN alpha stem then a separator (STATUS.PP1_8, Q17_2):
    # this IS the exported column name even though it does not share `tag`.
    if (grepl("[A-Za-z].*[._-]", ct, perl = TRUE))
      return(ct)
    # (b) a bare numeric/reserved suffix -> append to the question tag.
    return(paste0(tag, "_", ct))
  }
  paste0(tag, "_", code)
}

#' Parse a Qualtrics survey-definition file (.qsf) into codebook variables
#'
#' Reads the survey object's questions and returns one row per data column the
#' export would produce, carrying the item wording and the coded response
#' options -- the same shape as the other `parse_codebook()` back-ends, so the
#' rows join the codebook / scale pipeline unchanged. The `group` column holds
#' each question's `DataExportTag` stem, a high-confidence scale-block signal.
#'
#' Column-name reconstruction: simple questions use the `DataExportTag`; matrix
#' and multi-answer questions expand to `<DataExportTag>_<choiceCode>` (honouring
#' `ChoiceDataExportTags` when present). For a matrix (Likert) question the
#' `Choices` are the items (one column each) and the `Answers` are the shared
#' response scale points (the value labels); for single/multiple choice the
#' `Choices` are themselves the value labels.
#'
#' @param path path to a `.qsf` file
#'
#' @returns a data.frame of variable definitions (`codebook_variable`, `label`,
#'   `codebook_source`, `group`, `value_labels`, `missing_values`, `question`,
#'   `parse_method`), or `NULL` when the file is not a parseable QSF
#'   or yields no questions.
#' @export
#' @keywords internal
#' @examples
#' # a minimal Qualtrics survey file with one question
#' qsf <- tempfile(fileext = ".qsf")
#' writeLines('{"SurveyEntry": {"SurveyName": "Demo"}, "SurveyElements": [{"Element": "SQ",
#'   "PrimaryAttribute": "QID1", "Payload": {"QuestionText": "How old are you?",
#'   "DataExportTag": "age", "QuestionType": "TE", "QuestionID": "QID1"}}]}', qsf)
#' parse_qsf(qsf)
parse_qsf <- function(path) {
  if (!file.exists(path)) return(NULL)
  src <- basename(path)
  j <- tryCatch(
    jsonlite::fromJSON(readChar(path, file.info(path)$size, useBytes = TRUE),
                       simplifyVector = FALSE),
    error = function(e) NULL)
  if (is.null(j) || is.null(j$SurveyElements)) return(NULL)

  sq <- Filter(function(e) identical(e$Element, "SQ"), j$SurveyElements)
  if (!length(sq)) return(NULL)

  rows <- list()
  # `label` is the concise per-column wording (the matrix item, the choice), used
  # for matching and OSD translations; `question` is the full question stem
  # (shared across a matrix's items). For a simple question the two coincide.
  # `scale_group` is the DataExportTag stem -- the authoritative scale-block
  # signal. It is deliberately NOT the `group` column: `group` means the
  # experiment/study scope to match_column_labels, and the stem is not that.
  add <- function(var, label, scale_group, value_labels = NA_character_,
                  question = NULL) {
    var <- trimws(as.character(var))
    if (!nzchar(var)) return(invisible())
    rows[[length(rows) + 1L]] <<- data.frame(
      codebook_variable = var,
      label             = label %||% NA_character_,
      codebook_source   = src,
      group             = NA_character_,
      value_labels      = value_labels %||% NA_character_,
      missing_values    = NA_character_,
      question          = question %||% label %||% NA_character_,
      coding_instructions = NA_character_,
      scale_group       = scale_group %||% NA_character_
    )
  }

  for (e in sq) {
    p <- e$Payload
    if (is.null(p)) next
    tag <- p$DataExportTag %||% p$QuestionID %||% NULL
    if (is.null(tag) || !nzchar(trimws(as.character(tag)))) next
    tag <- trimws(as.character(tag))
    qtext <- .qsf_strip_html(p$QuestionText)
    qtype <- as.character(p$QuestionType %||% "")
    selector <- as.character(p$Selector %||% "")
    choices <- p$Choices
    answers <- p$Answers
    # Per-choice export tags carry the export column suffix. Build the full
    # export column name from the question tag and the choice tag exactly as
    # Qualtrics writes it to the CSV. Qualtrics stores ChoiceDataExportTags in
    # one of two shapes: the FULL column name already including the stem
    # ("SV_1", "POWER.PP1_1") or a bare per-choice suffix ("1"). The previous
    # code always did paste0(tag, "_", choicetag), which doubled the stem for
    # the first shape ("SV" + "SV_1" -> "SV_SV_1") so those columns never
    # matched the data. .qsf_export_col() reconciles both shapes: when the
    # choice tag already begins with the question tag it IS the column name;
    # otherwise the tag is prepended. Bare numeric codes fall back to tag_code.
    ctags <- p$ChoiceDataExportTags
    export_col <- function(code) {
      ct <- if (is.list(ctags) && !is.null(ctags[[code]]) &&
                nzchar(trimws(as.character(ctags[[code]]))))
        trimws(as.character(ctags[[code]])) else NA_character_
      .qsf_export_col(tag, ct, code)
    }

    is_matrix <- grepl("matrix", qtype, ignore.case = TRUE)
    is_multi  <- grepl("MAVR|MACOL|MSB", selector, ignore.case = TRUE)

    if (is_matrix && !is.null(choices) && length(choices)) {
      # One column per item (Choice); shared response labels come from Answers.
      # label = the item statement; question = the shared stem.
      vl <- .qsf_value_labels(answers)
      for (code in names(choices)) {
        stmt <- .qsf_option_display(choices[[code]])
        # (an item without text is NA, not NULL, so %||% never fell back)
        add(export_col(code), if (is.na(stmt)) qtext else stmt, tag, vl,
            question = qtext)
      }
    } else if (is_multi && !is.null(choices) && length(choices)) {
      # Check-all-that-apply: one binary column per selectable choice.
      # label = the choice; question = the shared stem.
      for (code in names(choices)) {
        opt <- .qsf_option_display(choices[[code]])
        add(export_col(code), if (is.na(opt)) qtext else opt, tag,
            question = qtext)
      }
    } else if (!is.null(choices) && length(choices)) {
      # Single-answer choice question: one column, Choices are the value labels.
      add(tag, qtext, tag, .qsf_value_labels(choices))
    } else {
      # Text entry / other: wording only, no coded options.
      add(tag, qtext, tag)
    }
  }

  if (!length(rows)) return(NULL)
  out <- dplyr::bind_rows(rows)
  out$parse_method <- "qsf"
  out
}

# -- LimeSurvey survey-structure (.lss) parsing --------------------------------
# A .lss is XML: a <document> with one element per database table (questions,
# subquestions, answers, groups, surveys, ...), each holding <fields> and
# <rows>. Up to LimeSurvey 3 the wording is in the tables themselves (columns
# `question` and `answer`, one row per language); from LimeSurvey 4 it is in
# the tables question_l10ns and answer_l10ns. The exported data column is the
# question code (`title`); a question with subquestions gives one column per
# subquestion, named <title>_<subquestion code> in the R, SPSS and Stata
# exports (the CSV export writes <title>[<subquestion code>]). Checked on
# survey files of LimeSurvey 2.05, 3, 4, 5 and 6 from research deposits.

# One table of a .lss as a data frame of text columns; NULL when it has no rows.
.lss_table <- function(x, name) {
  rows <- xml2::xml_find_all(x, sprintf("/document/%s/rows/row", name))
  if (!length(rows)) return(NULL)
  fields <- xml2::xml_text(xml2::xml_find_all(x, sprintf("/document/%s/fields/fieldname", name)))
  if (!length(fields)) return(NULL)
  out <- lapply(fields, function(f) xml2::xml_text(xml2::xml_find_first(rows, paste0("./", f))))
  names(out) <- fields
  as.data.frame(out, check.names = FALSE)
}

# The rows of one language; all rows when the table has no language column.
.lss_language <- function(df, lang) {
  if (is.null(df) || !"language" %in% names(df)) return(df)
  keep <- df$language %in% lang
  if (!any(keep)) keep <- df$language %in% df$language[1]
  df[keep, , drop = FALSE]
}

# The answers of the question types whose answer options are fixed by
# LimeSurvey and so are not written in the file.
.lss_fixed_answers <- list(
  "5" = c("1" = "1", "2" = "2", "3" = "3", "4" = "4", "5" = "5"),
  A = c("1" = "1", "2" = "2", "3" = "3", "4" = "4", "5" = "5"),
  B = stats::setNames(as.character(1:10), 1:10),
  C = c(Y = "Yes", U = "Uncertain", N = "No"),
  E = c(I = "Increase", S = "Same", D = "Decrease"),
  G = c(F = "Female", M = "Male"),
  Y = c(Y = "Yes", N = "No"),
  M = c(Y = "Yes"),
  P = c(Y = "Yes")
)

#' Parse a LimeSurvey survey-structure file (.lss) into codebook variables
#'
#' Reads the questions, subquestions and answer options of a LimeSurvey survey
#' and returns one row per data column the export would produce, in the same
#' form as [parse_qsf()], so the rows join the codebook and scale checks
#' unchanged. The wording is taken in the survey's base language.
#'
#' Column names: a question without subquestions uses its code; a question with
#' subquestions gives `<code>_<subquestion code>`; an array with two axes
#' `<code>_<row code>_<column code>`; a dual-scale array `<code>_<row code>_0`
#' and `_1`; a ranking question `<code>_1`, `<code>_2`, ...; the text field of
#' "Other" `<code>_other`, and a comment field `<code>_comment` or
#' `<code>_<subquestion code>comment`.
#'
#' @param path path to a `.lss` file
#'
#' @returns a data.frame of variable definitions (`codebook_variable`, `label`,
#'   `codebook_source`, `group`, `value_labels`, `missing_values`, `question`,
#'   `coding_instructions`, `scale_group`, `parse_method`), or `NULL` when the
#'   file is not a LimeSurvey survey or has no questions.
#' @export
#' @keywords internal
#' @examples
#' # a minimal LimeSurvey file with one question
#' lss <- tempfile(fileext = ".lss")
#' writeLines('<?xml version="1.0" encoding="UTF-8"?>
#' <document><LimeSurveyDocType>Survey</LimeSurveyDocType>
#' <questions><fields><fieldname>qid</fieldname><fieldname>parent_qid</fieldname>
#' <fieldname>type</fieldname><fieldname>title</fieldname>
#' <fieldname>question</fieldname><fieldname>language</fieldname></fields>
#' <rows><row><qid>1</qid><parent_qid>0</parent_qid><type>N</type>
#' <title>age</title><question>How old are you?</question>
#' <language>en</language></row></rows></questions></document>', lss)
#' parse_lss(lss)
parse_lss <- function(path) {
  if (!file.exists(path)) return(NULL)
  src <- basename(path)
  x <- tryCatch(xml2::read_xml(path), error = function(e) NULL)
  if (is.null(x)) return(NULL)
  doctype <- xml2::xml_text(xml2::xml_find_first(x, "/document/LimeSurveyDocType"))
  if (!doctype %in% "Survey") return(NULL)

  q <- .lss_table(x, "questions")
  if (is.null(q) || !all(c("qid", "type", "title") %in% names(q))) return(NULL)
  sq <- .lss_table(x, "subquestions")
  ans <- .lss_table(x, "answers")

  # the base language of the survey; without one, the first language listed
  lang <- xml2::xml_text(xml2::xml_find_first(x, "/document/surveys/rows/row/language"))
  if (is.na(lang) || !nzchar(lang))
    lang <- xml2::xml_text(xml2::xml_find_first(x, "/document/languages/language"))

  # the wording: in the tables themselves (to LimeSurvey 3) or in the
  # *_l10ns tables (from LimeSurvey 4)
  q <- .lss_language(q, lang)
  sq <- .lss_language(sq, lang)
  ans <- .lss_language(ans, lang)
  q_l10n <- .lss_language(.lss_table(x, "question_l10ns"), lang)
  a_l10n <- .lss_language(.lss_table(x, "answer_l10ns"), lang)
  wording <- function(df) {
    if (is.null(df)) return(df)
    if (!"question" %in% names(df))
      df$question <- if (is.null(q_l10n)) NA_character_ else
        q_l10n$question[match(df$qid, q_l10n$qid)]
    df$question <- vapply(df$question, .qsf_strip_html, character(1), USE.NAMES = FALSE)
    df
  }
  q <- wording(q)
  sq <- wording(sq)
  if (!is.null(ans)) {
    if (!"answer" %in% names(ans))
      ans$answer <- if (is.null(a_l10n) || !"aid" %in% names(ans)) NA_character_ else
        a_l10n$answer[match(ans$aid, a_l10n$aid)]
    ans$answer <- vapply(ans$answer, .qsf_strip_html, character(1), USE.NAMES = FALSE)
  }

  # very old files keep the subquestions in the table of questions
  num <- function(v) suppressWarnings(as.numeric(v))
  if ("parent_qid" %in% names(q)) {
    is_sub <- !q$parent_qid %in% c("0", "", NA)
    if (any(is_sub)) sq <- dplyr::bind_rows(sq, q[is_sub, , drop = FALSE])
    q <- q[!is_sub, , drop = FALSE]
  }
  if (!nrow(q)) return(NULL)
  col <- function(df, name) if (name %in% names(df)) df[[name]] else rep(NA_character_, nrow(df))

  # the order of the survey: the groups, then the questions in each
  grp <- .lss_table(x, "groups")
  g_order <- if (!is.null(grp) && all(c("gid", "group_order") %in% names(grp)))
    num(grp$group_order[match(col(q, "gid"), grp$gid)]) else rep(0, nrow(q))
  q <- q[order(g_order, num(col(q, "question_order"))), , drop = FALSE]

  subs_of <- function(qid, scale = NULL) {
    if (is.null(sq)) return(NULL)
    s <- sq[sq$parent_qid %in% qid, , drop = FALSE]
    if (!is.null(scale)) s <- s[num(col(s, "scale_id")) %in% scale | (scale == 0 & is.na(num(col(s, "scale_id")))), , drop = FALSE]
    s[order(num(col(s, "question_order"))), , drop = FALSE]
  }
  answers_of <- function(qid, type, scale = 0) {
    fixed <- .lss_fixed_answers[[type]]
    if (!is.null(fixed)) return(.encode_value_labels(names(fixed), unname(fixed)))
    if (is.null(ans)) return(NA_character_)
    a <- ans[ans$qid %in% qid, , drop = FALSE]
    sc <- num(col(a, "scale_id"))
    a <- a[sc %in% scale | (scale == 0 & is.na(sc)), , drop = FALSE]
    if (!nrow(a)) return(NA_character_)
    a <- a[order(num(col(a, "sortorder"))), , drop = FALSE]
    .encode_value_labels(a$code, a$answer)
  }

  rows <- list()
  add <- function(var, label, scale_group, value_labels = NA_character_, question = NULL) {
    var <- trimws(as.character(var))
    if (is.na(var) || !nzchar(var)) return(invisible())
    rows[[length(rows) + 1L]] <<- data.frame(
      codebook_variable = var,
      label = label %NA% (question %||% NA_character_),
      codebook_source = src,
      group = NA_character_,
      value_labels = value_labels %||% NA_character_,
      missing_values = NA_character_,
      question = question %||% label %||% NA_character_,
      coding_instructions = NA_character_,
      scale_group = scale_group
    )
  }

  for (i in seq_len(nrow(q))) {
    type <- q$type[i]
    tag <- trimws(q$title[i])
    qid <- q$qid[i]
    qtext <- q$question[i]
    if (is.na(tag) || !nzchar(tag) || type %in% "X") next  # X shows text only

    if (type %in% c("A", "B", "C", "E", "F", "H", "M", "P", "Q", "K")) {
      # one column per subquestion; the answers are shared
      s <- subs_of(qid)
      vl <- if (type %in% c("Q", "K")) NA_character_ else answers_of(qid, type)
      for (k in seq_len(NROW(s))) {
        add(paste0(tag, "_", s$title[k]), s$question[k], tag, vl, question = qtext)
        if (type %in% "P")
          add(paste0(tag, "_", s$title[k], "comment"), s$question[k], tag, question = qtext)
      }
      if (!NROW(s)) add(tag, qtext, tag, vl)
    } else if (type %in% c(":", ";")) {
      # an array with two axes: a column per row and column of the array
      sy <- subs_of(qid, 0)
      sx <- subs_of(qid, 1)
      for (k in seq_len(NROW(sy))) {
        if (!NROW(sx)) add(paste0(tag, "_", sy$title[k]), sy$question[k], tag, question = qtext)
        for (m in seq_len(NROW(sx)))
          add(paste0(tag, "_", sy$title[k], "_", sx$title[m]),
              paste(c(sy$question[k], sx$question[m])[!is.na(c(sy$question[k], sx$question[m]))], collapse = ": "),
              tag, question = qtext)
      }
    } else if (type %in% "1") {
      # a dual-scale array: two columns per subquestion, each with its answers
      s <- subs_of(qid)
      for (k in seq_len(NROW(s))) for (scale in 0:1)
        add(paste0(tag, "_", s$title[k], "_", scale), s$question[k], tag,
            answers_of(qid, type, scale), question = qtext)
    } else if (type %in% "R") {
      # a ranking: a column per rank, each holding the code of an answer
      vl <- answers_of(qid, type)
      n <- if (is.null(ans)) 0 else sum(ans$qid %in% qid)
      if (!n) n <- NROW(subs_of(qid))
      for (k in seq_len(n)) add(paste0(tag, "_", k), qtext, tag, vl)
      if (!n) add(tag, qtext, tag, vl)
    } else {
      # one column: text, number, date, or one answer from a list
      add(tag, qtext, tag, answers_of(qid, type))
      if (type %in% "O") add(paste0(tag, "_comment"), qtext, tag)
    }
    # the text field of "Other"
    if (col(q, "other")[i] %in% "Y") add(paste0(tag, "_other"), qtext, tag)
  }

  if (!length(rows)) return(NULL)
  out <- dplyr::bind_rows(rows)
  out$parse_method <- "lss"
  out
}

# Map free-text experiment context strings to canonical group codes, e.g.
# "Experiment 1" -> "ex1", "Study 2a" -> "ex2a", "Pilot 1" -> "pilot1".
.infer_group <- function(context_str) {
  vapply(context_str, function(s) {
    if (is.null(s) || is.na(s) || !nzchar(trimws(as.character(s))))
      return(NA_character_)
    s <- trimws(as.character(s))
    m <- regmatches(s, regexpr("(?i)pilot\\s*(\\d+[a-z]?)", s, perl = TRUE))
    if (length(m) > 0 && nzchar(m)) {
      num <- sub("(?i)pilot\\s*", "", m, perl = TRUE)
      return(paste0("pilot", tolower(num)))
    }
    m <- regmatches(s, regexpr("(?i)(experiment|study)\\s*(\\d+[a-z]?)", s, perl = TRUE))
    if (length(m) > 0 && nzchar(m)) {
      num <- sub("(?i)(experiment|study)\\s*", "", m, perl = TRUE)
      return(paste0("ex", tolower(num)))
    }
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# A codebook row for a range of variables ("V1-V10") as one row for each of
# them. With `columns` (the names of the data columns) only a range that names
# one of them: a row "18-65" would give 48 variables.
.expand_variable_ranges <- function(codebook_vars_df, columns = NULL) {
  # The second number may repeat the prefix ("V1-V10") or not ("V1-10"); only
  # the second form was expanded, though the comment named the first (U58).
  range_pat <- "^([A-Za-z]*)\\s*(\\d+)\\s*[-\u2013]\\s*(?:\\1)?(\\d+)$"
  range_rows <- grep(range_pat, codebook_vars_df$codebook_variable, perl = TRUE)
  if (!length(range_rows)) return(codebook_vars_df)
  vars <- as.list(codebook_vars_df$codebook_variable)
  for (i in range_rows) {
    parts <- regmatches(vars[[i]], regexec(range_pat, vars[[i]], perl = TRUE))[[1]]
    start <- as.integer(parts[3]); end <- as.integer(parts[4])
    if (is.na(start) || is.na(end) || start > end) next
    each <- paste0(parts[2], seq(start, end))
    if (is.null(columns) || any(normalize_varname(each) %in% normalize_varname(columns)))
      vars[[i]] <- each
  }
  # a variable's own row stays before that of a range that holds it
  rows <- order(lengths(vars) > 1)
  out <- codebook_vars_df[rep(rows, lengths(vars)[rows]), , drop = FALSE]
  out$codebook_variable <- unlist(vars[rows])
  out
}

#' Match data columns against codebook variable definitions (rules only)
#'
#' For each column in `columns_df`, find codebook variables whose normalised
#' name matches, respecting experiment-group scoping. Resolves multiple
#' definitions by haven priority, then rule-based label-equivalence
#' (`normalize_label`); genuinely differing labels are flagged
#' `conflicting_definition`. The LLM tiers (fuzzy matching, semantic merge) are
#' applied separately by codebook_check when `llm_use(TRUE)`.
#'
#' @param columns_df data columns to label (needs `paper_id`, `source_file`,
#'   `column_name`; optional `group`/`experiment_group`)
#' @param codebook_vars_df parsed codebook variables (from [parse_codebook()])
#'
#' @returns a data.frame with one row per input column: `paper_id`,
#'   `source_file`, `column_name`, `group`, `label`, `codebook_variable`,
#'   `label_source`, `label_status`, `label_method`.
#' @export
#' @keywords internal
#' @examples
#' cb <- parse_codebook(file.path(demofile("repo"), "documentation",
#'                                "stroop_data_codebook.csv"))
#' cols <- data.frame(paper_id = "stroop_effect", source_file = "stroop_data.csv",
#'                    column_name = c("congruent", "incongruent"))
#' match_column_labels(cols, cb)[, c("column_name", "label")]
match_column_labels <- function(columns_df, codebook_vars_df) {
  .same_id <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  col_group <- if ("group" %in% names(columns_df)) columns_df$group else
               if ("experiment_group" %in% names(columns_df)) columns_df$experiment_group else
               rep(NA_character_, nrow(columns_df))

  make_empty <- function(status = "unlabelled") {
    data.frame(
      paper_id          = columns_df$paper_id,
      source_file       = columns_df$source_file,
      column_name       = columns_df$column_name,
      group             = col_group,
      label             = NA_character_,
      codebook_variable = NA_character_,
      label_source      = NA_character_,
      label_status      = status,
      label_method      = NA_character_,
      value_labels      = NA_character_,
      missing_values    = NA_character_,
      question          = NA_character_,
      coding_instructions = NA_character_,
      scale_group       = NA_character_
    )
  }

  if (is.null(columns_df) || nrow(columns_df) == 0) return(make_empty())
  if (is.null(codebook_vars_df) || nrow(codebook_vars_df) == 0)
    return(make_empty())

  norm_col <- normalize_varname(columns_df$column_name)

  codebook_vars_df <- .expand_variable_ranges(codebook_vars_df)

  norm_var <- normalize_varname(codebook_vars_df$codebook_variable)
  n <- nrow(columns_df)
  label_out <- cbk_var_out <- src_out <- label_method_out <- rep(NA_character_, n)
  status_out <- rep("unlabelled", n)
  # DDI-derived per-variable properties carried from the matched codebook rows.
  vl_out <- mv_out <- q_out <- ci_out <- rep(NA_character_, n)
  # QSF scale-block stem (parse_qsf's scale_group), carried onto the data column.
  sg_out <- rep(NA_character_, n)
  # First non-NA value of a codebook column across the applicable matches (used
  # to carry value_labels/missing_values/question onto the data column).
  first_present <- function(rows, col)
    if (col %in% names(rows)) {
      v <- rows[[col]][!is.na(rows[[col]]) & nzchar(as.character(rows[[col]]))]
      if (length(v) > 0) as.character(v[1]) else NA_character_
    } else NA_character_

  # A codebook variable must belong to the SAME paper as the column it labels.
  # Without this, a column named e.g. "age" or "condition" (extremely common
  # across unrelated studies) would match ANY paper's codebook variable of the
  # same normalised name when this function runs once across a whole
  # paperlist -- columns_df/codebook_vars_df both span every paper in that
  # case, not just one. columns_df always carries paper_id (from data_check),
  # and codebook_check.R stamps it onto codebook_vars_df too -- but this
  # function is also called directly in tests with a minimal codebook_vars_df
  # that has no paper_id column at all, so that case falls back to the
  # pre-fix behaviour (match by name only) rather than silently matching
  # nothing.
  col_paper_id <- columns_df$paper_id %||% rep(NA_character_, n)
  has_var_paper_id <- "paper_id" %in% names(codebook_vars_df)
  var_paper_id <- if (has_var_paper_id) codebook_vars_df$paper_id else NULL

  for (i in seq_len(n)) {
    name_idx <- if (has_var_paper_id) {
      # files checked without a paper have paper_id NA on both sides, and
      # NA == NA matched nothing: no codebook ever labelled a column of a
      # local folder (#651)
      which(norm_var == norm_col[i] & .same_id(var_paper_id, col_paper_id[i]))
    } else {
      which(norm_var == norm_col[i])
    }
    if (length(name_idx) == 0) next
    cg <- col_group[i]

    matches  <- codebook_vars_df[name_idx, , drop = FALSE]
    scoped   <- matches[!is.na(matches$group), , drop = FALSE]
    unscoped <- matches[ is.na(matches$group), , drop = FALSE]
    # A column without a group matches only labels without one: with cg NA
    # the comparisons were NA and selected rows of NAs, bogus labels (U58).
    in_group     <- !is.na(cg) & scoped$group %in% cg
    same_group   <- scoped[in_group, , drop = FALSE]
    applicable   <- rbind(unscoped, same_group)
    other_scoped <- scoped[!in_group, , drop = FALSE]

    # A codebook row without a label (a .jasp/.omv column read with haven
    # that has no variable label) does not label the column: the column stays
    # unlabelled here, so a later source can label it. Its value labels and
    # other properties still count (below). All-empty labels stopped
    # codebook_check with "replacement has length zero" (#520, item 1).
    with_label <- function(d) d[!is.na(d$label) & nzchar(trimws(d$label)), , drop = FALSE]
    labelled_rows <- with_label(applicable)
    other_labelled <- with_label(other_scoped)

    if (nrow(applicable) == 0) {
      if (nrow(other_labelled) > 0) {
        status_out[i]  <- "ambiguous_experiment"
        label_out[i]   <- paste(unique(other_labelled$label), collapse = " | ")
        cbk_var_out[i] <- paste(unique(other_labelled$codebook_variable), collapse = " | ")
        src_out[i]     <- paste(unique(other_labelled$codebook_source), collapse = " | ")
      }
      next
    }

    distinct_labels <- unique(labelled_rows$label)
    if (length(distinct_labels) > 1) {
      haven_rows <- if ("parse_method" %in% names(labelled_rows))
        labelled_rows[!is.na(labelled_rows$parse_method) &
                        labelled_rows$parse_method == "haven", , drop = FALSE] else
        labelled_rows[0, , drop = FALSE]
      norm_labels <- normalize_label(distinct_labels)
      if (nrow(haven_rows) > 0) {
        status_out[i]       <- "labelled"
        label_out[i]        <- haven_rows$label[which.max(nchar(haven_rows$label))]
        cbk_var_out[i]      <- haven_rows$codebook_variable[1]
        src_out[i]          <- paste(unique(haven_rows$codebook_source), collapse = " | ")
        label_method_out[i] <- "haven_priority"
      } else if (length(unique(norm_labels)) == 1) {
        status_out[i]       <- "labelled"
        label_out[i]        <- distinct_labels[which.max(nchar(distinct_labels))]
        cbk_var_out[i]      <- labelled_rows$codebook_variable[1]
        src_out[i]          <- paste(unique(labelled_rows$codebook_source), collapse = " | ")
        label_method_out[i] <- "merged_rules"
      } else {
        status_out[i]  <- "conflicting_definition"
        label_out[i]   <- paste(distinct_labels, collapse = " | ")
        cbk_var_out[i] <- paste(unique(labelled_rows$codebook_variable), collapse = " | ")
        src_out[i]     <- paste(unique(labelled_rows$codebook_source), collapse = " | ")
      }
    } else if (length(distinct_labels) == 1) {
      status_out[i]  <- "labelled"
      label_out[i]   <- distinct_labels[1]
      cbk_var_out[i] <- labelled_rows$codebook_variable[1]
      src_out[i]     <- paste(unique(labelled_rows$codebook_source), collapse = " | ")
    }

    # Carry the DDI-derived properties from the matched codebook rows onto the
    # data column (independent of which label won: a variable's code list /
    # question is the same whichever source described it).
    vl_out[i]   <- first_present(applicable, "value_labels")
    mv_out[i]   <- first_present(applicable, "missing_values")
    q_out[i]    <- first_present(applicable, "question")
    ci_out[i]   <- first_present(applicable, "coding_instructions")
    sg_out[i]   <- first_present(applicable, "scale_group")
  }

  # -- Deterministic .qsf QUESTION-TAG fallback --------------------------------
  # A Qualtrics matrix / text-entry question exports one column per cell, and the
  # export cell naming does not always match the .qsf's reconstructed item name
  # (a text-entry matrix Q1914 exports Q1914_1_1, Q1914_2_1, ... while the .qsf
  # records Q1914_4, Q1914_5). Exact-name matching then leaves those columns
  # unlabelled. But the .qsf still tells us, with CERTAINTY, which QUESTION the
  # column belongs to: its `scale_group` is the question's DataExportTag, and the
  # column name begins with that tag. So we match on the question TAG (a prefix
  # relationship), not the exact item name, and assign the QUESTION-level label
  # and value labels. This never guesses a specific wrong item -- it claims only
  # the question, which the shared tag makes certain. Uses the LONGEST matching
  # .qsf tag so a column is attributed to the most specific question. Runs only on
  # still-unlabelled columns and only against .qsf-sourced scale_group tags.
  #
  # EXCEPT: Qualtrics also auto-exports per-question PARADATA columns under the
  # same tag prefix -- <tag>_First.Click / _Last.Click / _Page.Submit /
  # _Click.Count record response TIMING in seconds, not an answer. They are not
  # "the question" in any sense the label/value_labels could correctly describe
  # (claiming the question's response codes, e.g. a 1-4 Likert range, onto a
  # column of continuous seconds produces a false "out of range" flag on nearly
  # every value downstream in data_check_scale_values()). These suffixes are
  # Qualtrics-reserved and never legitimate item suffixes, so they are excluded
  # from the tag match entirely rather than mislabelled.
  qsf_paradata_re <- "_(First\\.Click|Last\\.Click|Page\\.Submit|Click\\.Count)$"
  # the codebook rows that carry the question tag of a survey file
  qsf_rows <- if (all(c("scale_group", "question") %in% names(codebook_vars_df))) {
    keep <- if ("parse_method" %in% names(codebook_vars_df))
      !is.na(codebook_vars_df$parse_method) &
        codebook_vars_df$parse_method %in% c("qsf", "lss") else
      rep(TRUE, nrow(codebook_vars_df))
    sg <- codebook_vars_df$scale_group
    which(keep & !is.na(sg) & nzchar(sg))
  } else integer(0)

  if (length(qsf_rows) > 0) {
    for (i in which(status_out == "unlabelled")) {
      cn <- columns_df$column_name[i]
      if (is.na(cn) || grepl(qsf_paradata_re, cn, perl = TRUE, ignore.case = TRUE)) next
      # only the survey files of the column's own paper, as in the loop above:
      # the question "Q5" of another paper labelled this paper's column "Q5_1"
      rows_i <- if (has_var_paper_id)
        qsf_rows[.same_id(var_paper_id[qsf_rows], col_paper_id[i])] else qsf_rows
      tg <- codebook_vars_df$scale_group[rows_i]
      tg <- tg[startsWith(cn, paste0(tg, "_")) | tg == cn]
      if (!length(tg)) next
      # the longest tag is the most specific question; the first codebook row
      # of that tag carries the question wording and the value labels
      best <- tg[which.max(nchar(tg))]
      same_tag <- !is.na(codebook_vars_df$scale_group) &
        codebook_vars_df$scale_group == best
      if (has_var_paper_id)
        same_tag <- same_tag & .same_id(var_paper_id, col_paper_id[i])
      r <- which(same_tag)[1]
      status_out[i]       <- "labelled"
      label_out[i]        <- codebook_vars_df$question[r]
      cbk_var_out[i]      <- codebook_vars_df$scale_group[r]
      src_out[i]          <- codebook_vars_df$codebook_source[r]
      # A LimeSurvey column that is not named as the survey names it was
      # renamed by the authors (B3niveaux_PS for the subquestion code SQPS),
      # who often recode it as well (Y to 1), so the question is given but not
      # the coded answers, which would flag every value as out of range.
      from_lss <- "parse_method" %in% names(codebook_vars_df) &&
        codebook_vars_df$parse_method[r] %in% "lss"
      label_method_out[i] <- if (from_lss) "lss_question_tag" else "qsf_question_tag"
      vl_out[i]   <- if (from_lss) NA_character_ else codebook_vars_df$value_labels[r]
      q_out[i]    <- codebook_vars_df$question[r]
      sg_out[i]   <- codebook_vars_df$scale_group[r]
    }
  }

  label_method_out[status_out == "labelled" & is.na(label_method_out)] <- "rules"

  data.frame(
    paper_id          = columns_df$paper_id,
    source_file       = columns_df$source_file,
    column_name       = columns_df$column_name,
    group             = col_group,
    label             = label_out,
    codebook_variable = cbk_var_out,
    label_source      = src_out,
    label_status      = status_out,
    label_method      = label_method_out,
    value_labels      = vl_out,
    missing_values    = mv_out,
    question          = q_out,
    coding_instructions = ci_out,
    scale_group       = sg_out
  )
}

