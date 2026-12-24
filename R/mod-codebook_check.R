# Internal helpers for the codebook_check module (compiled into package namespace).

# ── Module-local helpers ──────────────────────────────────────────────────────

# One column-documentation table per source file inside a Quarto tabset (mirrors
# data_check's file_tabset). `tbl` must include a `source_file` column.
# Always emits a canonical `.panel-tabset` (D132); static and checklist reports
# rewrite tabsets to stacked `#####` headings at render time.
codebook_file_tabset <- function(tbl) {
  files <- unique(tbl$source_file)
  if (length(files) == 0) return(NULL)
  # at most .report_file_tabs() files (R/report-helpers.R), with a note when
  # there are more, so the report stays small for large deposits
  files <- .report_file_tabs(files)
  note <- attr(files, "note")
  # Blank-line-separate every block so Pandoc parses each `## file` as a tab
  # heading rather than swallowing it into the preceding table block.
  tabs <- vapply(files, function(f) {
    sub <- tbl[tbl$source_file == f, setdiff(names(tbl), "source_file"),
               drop = FALSE]
    paste(c(paste0("## ", f), scroll_table(sub, maxrows = 25)), collapse = "\n\n")
  }, character(1))
  paste(c(note, "::: {.panel-tabset}", tabs, ":::"), collapse = "\n\n")
}

# LLM tier 1: parse unstructured codebook text (a character vector of lines) into
# variable definitions. Returns a data.frame (with an "llm_model" attribute) or
# NULL. Chunks lines in blocks of 100, capped at `max_chunks` calls.
codebook_parse_llm <- function(lines, src, model, params, max_chunks = 10L) {
  chunks <- split(lines, ceiling(seq_along(lines) / 100))
  chunks <- chunks[seq_len(min(length(chunks), max_chunks))]

  # Wrap the array in a single-field object: Groq's gpt-oss-20b rejects a
  # top-level bare array schema (HTTP 400 json_validate_failed). llm()'s
  # .unnest_result() unwraps the single field back into rows.
  type_spec <- ellmer::type_object(
    variables = ellmer::type_array(
      ellmer::type_object(
        variable_name = ellmer::type_string("Exact variable name/code in the data file"),
        label         = ellmer::type_string("Verbatim description text from the codebook"),
        experiment_context = ellmer::type_string(
          "Experiment/study heading if stated, else empty", required = FALSE)
      )
    )
  )
  prompt <- paste(
    "You are extracting variable definitions from a psychology research codebook or README.",
    "For each variable that has both a name and a verbatim description, return the exact",
    "variable name, the description copied verbatim (do not paraphrase), and the experiment",
    "or study heading it appears under (empty if none). Omit variables without a description."
  )

  out <- list()
  model_used <- NA_character_
  for (ch in chunks) {
    txt <- paste(ch, collapse = "\n")
    resp <- tryCatch(
      llm(text = data.frame(text = txt), text_col = "text",
          system_prompt = prompt, type = type_spec, model = model,
          params = params, phase = "Parsing codebook"),
      error = function(e) NULL
    )
    resp <- .strip_llm_wrapper(resp, "variables")
    if (is.null(resp) || nrow(resp) == 0) next
    if (is.na(model_used)) model_used <- attr(resp, "llm")$model %||% NA_character_
    vn <- resp$variable_name %||% character(0)
    keep <- !is.na(vn) & nzchar(trimws(vn))
    if (!any(keep)) next
    ec <- if ("experiment_context" %in% names(resp))
      as.character(resp$experiment_context[keep]) else NA_character_
    out[[length(out) + 1L]] <- data.frame(
      codebook_variable = as.character(vn[keep]),
      label             = as.character(resp$label[keep]),
      codebook_source   = src,
      group             = .infer_group(ec),
      parse_method      = "llm"
    )
  }
  if (length(out) == 0) return(NULL)
  res <- dplyr::bind_rows(out)
  attr(res, "llm_model") <- model_used
  res
}

# Identify psychometric scales in the data with an LLM.
#
# Strategy: ONE call per file (not per block). For each readable data file we
# collect its Likert-eligible columns (via .detect_scale_blocks) plus any
# codebook item wording, and ask the model to SEGMENT them into scales and name
# each — a single structured response listing {scale, confidence, columns}. This
# replaces the previous one-call-per-block loop (which fired dozens of calls on
# a multi-file repo). Files that share an identical Likert-column signature
# (e.g. sample1/2/3-informant.csv) are identified once and the result reused, so
# the number of LLM calls is the number of DISTINCT survey layouts, not files.
#
# Returns a data.frame (source_file, column_name, scale, confidence), one row
# per item column of a confidently identified scale, with attributes
# `llm_model`, `n_detected` (files with scale-like content) and `n_skipped`.
# Retrieve sentences from the paper that mention a scale block, to give the LLM
# the manuscript's own naming as context. Searches for (a) the block's
# variable-name prefixes as whole-word tokens (authors often name variables
# after the instrument, e.g. `panas_1`), and (b) the most distinctive content
# words from the item labels (rare words like "enthusiastic" pin down PANAS).
# Returns up to `max_sent` unique sentences, or character(0).
.scale_paper_context <- function(paper, prefixes, labels, max_sent = 6L) {
  terms <- character(0)
  # Informative prefixes only (drop generic Q/V/x and very short ones).
  pfx <- unique(prefixes[nzchar(prefixes) & nchar(prefixes) >= 3 &
                         !grepl("^(col|var|item|value|resp)$", prefixes)])
  # Prefixes may contain regex metacharacters; escape them before use.
  if (length(pfx) > 0)
    terms <- c(terms, sprintf("\\b%s\\b", .regex_escape(pfx)))
  # Distinctive item words: content words >= 5 chars from the labels, the rarer
  # the better; take a handful so the search stays specific.
  lab_txt <- labels[!is.na(labels) & nzchar(labels)]
  if (length(lab_txt) > 0) {
    words <- unlist(strsplit(tolower(paste(lab_txt, collapse = " ")), "[^a-z]+"))
    words <- words[nchar(words) >= 5]
    words <- names(sort(table(words)))          # rarest first
    words <- utils::head(words[!words %in% .scale_stopwords], 6L)
    if (length(words) > 0)
      terms <- c(terms, sprintf("\\b%s\\b", words))
  }
  if (length(terms) == 0) return(character(0))

  sents <- tryCatch(
    text_search(paper, pattern = terms, return = "sentence", ignore.case = TRUE),
    error = function(e) NULL)
  if (is.null(sents) || nrow(sents) == 0) return(character(0))
  s <- unique(trimws(as.character(sents$text)))
  s <- s[nzchar(s)]
  utils::head(s, max_sent)
}

# Scale dictionary: the curated `scales` dataset (see R/scales.R / data-raw/
# scales.R), one row per instrument with name / acronym / code / source. Loaded
# once and cached. Acronyms may collide (AQ, MFQ, SDS, ...); the matcher
# disambiguates a collision from the codebook and paper text. Read with
# metacheck:: (#844): a dataset is kept in the package's store of lazy data,
# not in its namespace, so get() found it only when metacheck was attached.
.scale_dictionary <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    d <- tryCatch(metacheck::scales, error = function(e) NULL)
    if (is.null(d)) d <- data.frame(name = character(), acronym = character(),
                                    code = character(), source = character())
    cached <<- d
    d
  }
})

# Task dictionary: the `tasks` dataset (see R/tasks.R / data-raw/tasks.R), one
# row per behavioural task with name / acronym / code / atlas_id. Same shape and
# same role as `.scale_dictionary()`, so the text-matching helpers below work on
# either without modification.
.task_dictionary <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    d <- tryCatch(metacheck::tasks, error = function(e) NULL)
    if (is.null(d)) d <- data.frame(name = character(), acronym = character(),
                                    code = character(), atlas_id = character())
    cached <<- d
    d
  }
})

# Regex matching an instrument in running text: its full name (tolerant of
# spacing/dash/punctuation) OR its acronym as a whole word. Built per dictionary
# row. NA acronym -> name only.
#
# The separator class must include BOTH apostrophes. The name is split on
# non-alphanumerics, so "Raven's" becomes the tokens Raven + s, and rejoining
# them with a class that lacks an apostrophe produces `Raven[\s._/-]*s`, which
# cannot match the literal "Raven's". That silently made every possessive
# instrument unmatchable in paper text — 19 of them across the two dictionaries
# (Raven's Advanced Progressive Matrices, Children's Depression Inventory,
# Addenbrooke's Cognitive Examination, ...). Both the ASCII (') and typographic
# (’) forms are included because manuscripts and the dictionaries use both.
.scale_text_pattern <- function(name, acronym) {
  toks <- unlist(strsplit(name, "[^A-Za-z0-9]+"))
  toks <- toks[nzchar(toks)]
  # the name as whole words; its words are joined by the same class the name
  # was split on, so that every name matches itself (colons, brackets, dashes)
  parts <- if (length(toks)) paste0("\\b", paste(.regex_escape(toks),
    collapse = "[^A-Za-z0-9]*"), "\\b") else character(0)
  # the acronym as a whole word in the capitals the dictionary gives it: BRIEF,
  # TOLD, FAST and BIAS are ordinary words too
  if (!is.na(acronym) && nzchar(acronym))
    parts <- c(parts, paste0("(?-i:\\b", .regex_escape(acronym), "\\b)"))
  paste(parts, collapse = "|")
}

# Scan the paper's full text for dictionary instruments mentioned by name or
# acronym. Returns the canonical names found, to corroborate a data-proposed
# scale (and to offer the LLM confirmable candidates). Cheap regex over the text.
.scan_paper_for_scales <- function(paper) {
  .scan_paper_with_dict(paper, .scale_dictionary())
}

# Precompute fixed-string prefilter needles and PCRE patterns once per
# dictionary so .scan_paper_with_dict() avoids hundreds of PCRE compiles/scans
# for instruments whose required literal tokens cannot appear in the paper.
.dict_scan_index <- local({
  cache <- new.env(parent = emptyenv())
  function(dict) {
    n <- nrow(dict)
    key <- paste0(n, "|", dict$name[1L], "|", dict$name[n], "|",
                  if ("acronym" %in% names(dict)) dict$acronym[1L] else "")
    entry <- cache[[key]]
    if (!is.null(entry) && identical(entry$names, dict$name) &&
        identical(entry$acronyms, dict$acronym)) {
      return(entry)
    }
    toks_list <- lapply(as.character(dict$name), function(nm) {
      t <- unlist(strsplit(nm, "[^A-Za-z0-9]+"))
      tolower(t[nzchar(t)])
    })
    longest_tok <- vapply(toks_list, function(t) {
      if (!length(t)) "" else t[[which.max(nchar(t))]]
    }, character(1))
    first_tok <- vapply(toks_list, function(t) {
      if (!length(t)) "" else t[[1L]]
    }, character(1))
    n_toks <- lengths(toks_list)
    acrs <- as.character(dict$acronym)
    has_acr <- !is.na(acrs) & nzchar(acrs)
    pats <- vapply(seq_len(n), function(i) {
      .scale_text_pattern(dict$name[i], dict$acronym[i])
    }, character(1))
    entry <- list(
      names = dict$name,
      acronyms = dict$acronym,
      longest_tok = longest_tok,
      first_tok = first_tok,
      n_toks = n_toks,
      acrs = acrs,
      has_acr = has_acr,
      pats = pats
    )
    cache[[key]] <- entry
    entry
  }
})

# Scan a paper's text for any dictionary's instruments. Factored out of
# .scan_paper_for_scales so the SAME matching applies to tasks: a task is
# named in a manuscript exactly the way a scale is ("participants completed a
# Stroop task"), and the `tasks` dataset carries the same name/acronym columns.
.scan_paper_with_dict <- function(paper, dict) {
  if (!.is_paper(paper) || is.null(paper$text) || nrow(paper$text) == 0)
    return(character(0))
  if (is.null(dict) || nrow(dict) == 0) return(character(0))

  idx <- .dict_scan_index(dict)
  dict_sig <- list(n = nrow(dict), names = dict$name, acronyms = dict$acronym)
  .session_memo("codebook_dict_scan", paper, function() {
    hay <- paste(as.character(paper$text$text), collapse = " \n ")
    hay_low <- tolower(hay)
    hay_words_low <- unique(unlist(strsplit(hay_low, "[^a-z0-9]+")))

    n <- nrow(dict)
    hit <- logical(n)
    for (i in seq_len(n)) {
      # Fast, mathematically sound literal prefilter: a match requires either
      # the name's tokens in hay_low (exact word for 1-token names, fixed
      # substring for multi-token names) OR the exact case-sensitive acronym.
      cand <- FALSE
      nt <- idx$n_toks[[i]]
      if (nt == 0L) {
        cand <- TRUE
      } else if (nt == 1L) {
        cand <- idx$first_tok[[i]] %in% hay_words_low
      } else {
        cand <- grepl(idx$longest_tok[[i]], hay_low, fixed = TRUE) &&
          (identical(idx$first_tok[[i]], idx$longest_tok[[i]]) ||
             grepl(idx$first_tok[[i]], hay_low, fixed = TRUE))
      }
      if (!cand && idx$has_acr[[i]]) {
        cand <- grepl(idx$acrs[[i]], hay, fixed = TRUE)
      }
      if (cand) {
        hit[[i]] <- isTRUE(tryCatch(
          grepl(idx$pats[[i]], hay, perl = TRUE, ignore.case = TRUE),
          error = function(e) FALSE
        ))
      }
    }
    unique(dict$name[hit])
  }, extra = dict_sig)
}

# Task names mentioned in the paper text. Used to corroborate a task proposed by
# the data, and reported on its own: a task named in the manuscript but absent
# from the data is exactly the "measured but not shared" signal codebook_check
# already reports for scales.
.scan_paper_for_tasks <- function(paper) {
  found <- .scan_paper_with_dict(paper, .task_dictionary())
  found[!.task_name_no_task(found)]
}

# Common words to exclude from "distinctive item word" searches.
.scale_stopwords <- c("scale","agree","disagree","strongly","never","always",
  "sometimes","often","rarely","please","following","statement","question",
  "response","really","think","feel","would","about","which","there","their",
  "other","because","being")

# Does the identified scale name (or a parenthesised acronym within it) appear
# in the retrieved paper sentences? Used to corroborate an identification (a
# hit here promotes the identification's confidence to "high").
#
# Full multi-word names are matched as a bare (fixed) substring — safe, since
# a specific multi-word phrase colliding by accident with unrelated prose is
# implausible. A bare 3-letter ACRONYM is a different risk entirely: as an
# unanchored substring it matches inside ordinary words too (verified against
# real text: "MES" inside "ti-MES", "EAS" inside "incr-EAS-ed", "RES" inside
# "the r-ES-ults" all falsely "corroborated" an unrelated identification under
# the old code) — the same class of bug fixed in .missing_label_re/
# .concept_is_rt elsewhere in this codebase. The acronym is therefore matched
# with \b...\b word-boundary anchoring, mirroring .scale_text_pattern()'s
# already-correct acronym handling (used a few lines above for the paper-wide
# regex scan), instead of joining the other needles' `fixed = TRUE` search.
.scale_name_in_text <- function(scale, sentences) {
  if (!nzchar(scale) || length(sentences) == 0) return(FALSE)
  hay <- tolower(paste(sentences, collapse = " \n "))
  # The full name (with and without a parenthesised acronym suffix).
  name_needles <- unique(tolower(c(scale, sub("\\s*\\(.*\\)\\s*$", "", scale))))
  name_needles <- name_needles[nchar(name_needles) >= 3]
  if (any(vapply(name_needles, function(n) grepl(n, hay, fixed = TRUE), logical(1))))
    return(TRUE)
  # Any ALL-CAPS acronym in parentheses (e.g. "(PANAS)"), word-boundary matched.
  acr <- regmatches(scale, gregexpr("\\(([A-Z][A-Za-z0-9-]{1,})\\)", scale))[[1]]
  acr <- unique(tolower(gsub("[()]", "", acr)))
  acr <- acr[nchar(acr) >= 2]
  if (!length(acr)) return(FALSE)
  pat <- paste0("\\b(", paste(.regex_escape(acr), collapse = "|"), ")\\b")
  grepl(pat, hay, perl = TRUE)
}

# Propagate a named scale across same-file, same-prefix sibling columns. The
# LLM (or the rules namer) often names a block but echoes back only some of its
# item columns, leaving a few unnamed; and a codebook match may cover only part
# of a family. For each source_file, every unnamed column whose name-prefix
# matches a NAMED column's prefix inherits that column's scale + confidence
# (verbatim — same prefix, same instrument, same block). Only fills empty cells,
# never overwrites; when two named prefixes would both apply (they cannot, a
# prefix is unique per column) the first is used. Deterministic, no LLM.
.propagate_scale_by_prefix <- function(labels_df) {
  if (is.null(labels_df) || !nrow(labels_df) ||
      !all(c("source_file", "column_name", "scale") %in% names(labels_df)))
    return(labels_df)
  named <- !is.na(labels_df$scale) & nzchar(labels_df$scale)
  if (!any(named)) return(labels_df)
  has_source <- "scale_source" %in% names(labels_df)
  pref <- .scale_name_prefix(labels_df$column_name)
  for (f in unique(labels_df$source_file[named])) {
    in_f <- labels_df$source_file == f
    # prefix -> (scale, confidence, source) from this file's named columns
    nk <- in_f & named
    key <- pref[nk]
    # first named occurrence per prefix
    first <- !duplicated(key)
    map_scale <- stats::setNames(labels_df$scale[nk][first], key[first])
    map_conf  <- stats::setNames(labels_df$scale_confidence[nk][first], key[first])
    map_src   <- if (has_source)
      stats::setNames(labels_df$scale_source[nk][first], key[first]) else NULL
    # fill unnamed columns in this file whose prefix is a named one
    fill <- in_f & !named & pref %in% names(map_scale)
    if (any(fill)) {
      labels_df$scale[fill]            <- unname(map_scale[pref[fill]])
      labels_df$scale_confidence[fill] <- unname(map_conf[pref[fill]])
      if (has_source)
        labels_df$scale_source[fill]   <- unname(map_src[pref[fill]])
    }
  }
  labels_df
}

# Rules-only scale namer (no LLM), against the `scales` dictionary. The DATA
# proposes: a detected Likert block's shared name-prefix is matched to the
# dictionary's acronyms/names; the codebook item wording and the paper text then
# CONFIRM or DISAMBIGUATE the candidate(s). Conservative by design — a wrong
# scale label is worse than a missing one.
#
# For each block:
#   1. Propose candidates whose acronym (or a name token) equals the block prefix.
#   2. Corroborate each candidate: does the instrument's name/acronym appear in
#      (a) the codebook item wording of these columns [checked first], or
#      (b) the paper text?
#   3. Resolve:
#        * exactly one candidate corroborated  -> name it, confidence "high".
#        * one candidate, no corroboration, but the prefix is a "safe" acronym
#          (>= 4 chars) -> name it, confidence "medium" (data-only).
#        * zero candidates, or >= 2 candidates and not exactly one corroborated,
#          or a single short-acronym candidate with no corroboration -> ABSTAIN.
# Returns (source_file, column_name, scale, confidence, scale_source="matched"),
# with an "n_detected" attribute (files with scale-like blocks).
.identify_scales_rules <- function(previews, labels_df, paper) {
  empty <- structure(
    data.frame(source_file = character(), column_name = character(),
               scale = character(), confidence = character(),
               scale_source = character()),
    n_detected = 0L)
  if (is.null(previews) || !length(previews)) return(empty)
  dict <- .scale_dictionary()
  if (nrow(dict) == 0) return(empty)

  # Fast prefix -> candidate dictionary rows. Key on the acronym AND on the
  # first content token of the name, both normalized like a variable prefix.
  norm_pref <- function(x) tolower(gsub("[^a-z0-9]", "", tolower(x)))
  dict$.akey <- norm_pref(dict$acronym)
  cand_for_prefix <- function(pfx) {
    p <- norm_pref(pfx)
    if (!nzchar(p)) return(integer(0))
    which(dict$.akey == p)          # acronym-prefix match (collisions -> several)
  }

  # Per-column codebook wording (label + question), for corroboration.
  lbl_key <- paste(labels_df$source_file, labels_df$column_name, sep = "\x01")
  wording_of <- function(file, cols) {
    i <- match(paste(file, cols, sep = "\x01"), lbl_key)
    i <- i[!is.na(i)]
    if (!length(i)) return("")
    parts <- c(labels_df$label[i],
               if ("question" %in% names(labels_df)) labels_df$question[i])
    paste(parts[!is.na(parts) & nzchar(parts)], collapse = " ")
  }

  # Computed per-file below (paper_hay_for()), not once here: on a paperlist
  # run `paper` is never a single scivrs_paper, so a bare .is_paper(paper)
  # check would always be FALSE (silently skipping paper-text corroboration
  # for every corpus run -- this matcher runs even with llm_use(FALSE), the
  # default for a corpus run, so this was silently degrading the DEFAULT
  # path, not just an opt-in LLM tier). Per-file also avoids pooling every
  # paper's text together as corroboration evidence for any one file.
  file_paper_id <- if ("paper_id" %in% names(labels_df))
    stats::setNames(labels_df$paper_id, labels_df$source_file) else
    stats::setNames(character(0), character(0))
  paper_for_file <- function(file) {
    pid <- unname(file_paper_id[file])
    if (is.na(pid) || !.is_paper_list(paper)) return(paper)
    paper[[pid]] %||% paper
  }
  paper_hay_for <- function(file) {
    p <- paper_for_file(file)
    if (!.is_paper(p) || is.null(p$text) || nrow(p$text) == 0) return("")
    paste(as.character(p$text$text), collapse = " \n ")
  }

  # Does instrument `i`'s FULL NAME appear in `hay`? Corroboration deliberately
  # requires the full name, NOT the bare acronym: an acronym like "BES" in a
  # paper may stand for a different instrument (Breakup Emotions Scale, not the
  # dictionary's Binge Eating Scale), so a bare-acronym hit must never confirm a
  # dictionary expansion. (The manuscript-first prefix matcher handles the
  # acronym-defined-in-text case correctly; this rules fallback stays strict.)
  corroborates <- function(i, hay) {
    if (!nzchar(hay)) return(FALSE)
    pat <- .scale_text_pattern(dict$name[i], NA_character_)   # name only
    isTRUE(tryCatch(grepl(pat, hay, perl = TRUE, ignore.case = TRUE),
                    error = function(e) FALSE))
  }

  # How many of this block's items are the reference instrument's OWN items,
  # matched by wording? A signal INDEPENDENT of the name: the name test asks
  # "does the paper mention the PANAS?", this asks "are these actually the
  # PANAS's items?". Used only to break a tie the name test could not (several
  # candidates corroborated, or an acronym collision like AQ), never to make a
  # match the name test rejected. 0 when the codebook records no item wording,
  # which is the common case and correctly contributes nothing.
  n_items_matched <- function(i, file, cols) {
    ref <- .scale_reference(.scale_ref_code(dict$name[i], dict))
    if (is.null(ref)) return(0L)
    w <- stats::setNames(vapply(cols, function(c) {
      j <- match(paste(file, c, sep = "\x01"), lbl_key)
      if (is.na(j)) return(NA_character_)
      parts <- c(labels_df$label[j],
                 if ("question" %in% names(labels_df)) labels_df$question[j])
      parts <- parts[!is.na(parts) & nzchar(parts)]
      if (!length(parts)) NA_character_ else parts[1]
    }, character(1)), cols)
    m <- .scale_match_items(w, ref)
    if (is.null(m)) 0L else sum(!is.na(m$ref_item_id))
  }

  out <- list(); n_detected <- 0L
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) < .scale_min_items) next
    blocks <- .detect_scale_blocks(df)
    if (length(blocks) == 0) next
    n_detected <- n_detected + 1L

    for (cols in blocks) {
      nms    <- names(df)[cols]
      prefix <- .scale_name_prefix(nms[[1]])
      cand   <- cand_for_prefix(prefix)
      if (length(cand) == 0) next               # data proposes nothing

      cb_hay <- wording_of(file, nms)           # codebook wording FIRST
      # Corroborate each candidate: codebook, then paper.
      cb_ok <- vapply(cand, corroborates, logical(1), hay = cb_hay)
      pp_ok <- vapply(cand, corroborates, logical(1), hay = paper_hay_for(file))
      corr  <- cb_ok | pp_ok

      pick <- NA_integer_; conf <- NA_character_
      if (sum(corr) == 1L) {
        pick <- cand[corr]; conf <- "high"      # unambiguous, text-confirmed
      } else if (sum(corr) > 1L) {
        # Several candidates named in the text (an acronym collision: AQ =
        # Autism Spectrum Quotient AND Aggression Questionnaire). The name test
        # cannot separate them. Item wording can: whichever candidate's OWN
        # items are in this block is the one administered. Requires a clear
        # winner on >= 2 matched items — a single shared item is the kind of
        # generic wording ("I feel calm") that two instruments both contain.
        hits <- vapply(cand[corr], n_items_matched, integer(1),
                       file = file, cols = nms)
        if (max(hits) >= 2L && sum(hits == max(hits)) == 1L) {
          pick <- cand[corr][which.max(hits)]
          conf <- "high"                        # confirmed by the items themselves
        }
      } else if (sum(corr) == 0L && length(cand) == 1L &&
                 nchar(norm_pref(dict$acronym[cand])) >= 4L) {
        pick <- cand; conf <- "medium"          # data-only, safe acronym
      }
      # else: 0 candidates left, several still tied on item evidence, or a lone
      # short-acronym with no corroboration -> ABSTAIN.

      if (!is.na(pick))
        out[[length(out) + 1L]] <- data.frame(
          source_file = file, column_name = nms,
          scale = dict$name[pick], confidence = conf,
          scale_source = "matched")
    }
  }

  res <- if (length(out)) dplyr::bind_rows(out) else empty
  attr(res, "n_detected") <- n_detected
  res
}

# ── Task identification (data side) ───────────────────────────────────────────
# The scale matcher keys on a Likert block sharing a name prefix. A behavioural
# task produces nothing of the kind: its data is either one row per TRIAL
# (subject, trial, condition, rt, correct) or one aggregated column per
# condition (stroop_rt_congruent), and reaction times fail the Likert gate by
# construction. So tasks need their own matcher over the same contract:
# per-column rows of (source_file, column_name, scale, confidence,
# scale_source) that `apply_scale()` folds into labels_df.
#
# Evidence is combined from three places, and a task is named only when the DATA
# says "a task is here" AND the NAME is corroborated:
#   * the data: an rt/accuracy column, or a block of 0/1 accuracy items
#     (.detect_task_columns / .detect_accuracy_blocks in data_check_helpers.R)
#   * the column names: a task acronym or name token as a prefix (iat_*, stroop_*)
#   * the paper text: the task's full name, never a bare acronym
#
# Abstention is cheap and deliberate. A task that goes unrecognised costs a
# report line; a task named wrongly asserts that a paper ran a paradigm it did
# not. When the evidence does not converge, no name is emitted and the columns
# are still reported as task-like but unnamed.
.identify_tasks_rules <- function(previews, labels_df, paper) {
  empty <- structure(
    data.frame(source_file = character(), column_name = character(),
               scale = character(), confidence = character(),
               scale_source = character()),
    n_detected = 0L)
  if (is.null(previews) || !length(previews)) return(empty)
  dict <- .task_dictionary()
  if (nrow(dict) == 0) return(empty)

  norm_pref <- function(x) tolower(gsub("[^a-z0-9]", "", tolower(x)))
  dict$.akey <- norm_pref(dict$acronym)
  # Also key on the first content token of the name, so a `stroop_*` prefix
  # reaches "color-word stroop task" even though its acronym is empty.
  first_tok <- function(nm) {
    toks <- unlist(strsplit(tolower(nm), "[^a-z0-9]+"))
    toks <- toks[nzchar(toks) & !(toks %in% c("the","a","an","of","task","test"))]
    if (length(toks)) toks[1] else ""
  }
  dict$.nkey <- vapply(dict$name, first_tok, character(1))

  # Computed per-file below (paper_hay_for()), not once here: on a paperlist
  # run `paper` is never a single scivrs_paper, so a bare .is_paper(paper)
  # check would always be FALSE (silently skipping paper-text corroboration
  # for every corpus run -- this matcher runs even with llm_use(FALSE), the
  # default for a corpus run). Per-file also avoids pooling every paper's
  # text together as corroboration evidence for any one file's task columns.
  file_paper_id <- if ("paper_id" %in% names(labels_df))
    stats::setNames(labels_df$paper_id, labels_df$source_file) else
    stats::setNames(character(0), character(0))
  paper_for_file <- function(file) {
    pid <- unname(file_paper_id[file])
    if (is.na(pid) || !.is_paper_list(paper)) return(paper)
    paper[[pid]] %||% paper
  }
  paper_hay_for <- function(file) {
    p <- paper_for_file(file)
    if (!.is_paper(p) || is.null(p$text) || nrow(p$text) == 0) return("")
    paste(as.character(p$text$text), collapse = " \n ")
  }

  # Corroboration requires the FULL NAME in the text, never a bare acronym —
  # the same rule the scale matcher uses, and for the same reason: "IAT" and
  # "CRT" are ambiguous outside their context. Reads `file` from the enclosing
  # for-loop below rather than taking it as a parameter, since its only
  # caller (corr <- vapply(cand, corroborates, ...)) is inside that loop.
  corroborates <- function(i) {
    paper_hay <- paper_hay_for(file)
    if (!nzchar(paper_hay)) return(FALSE)
    pat <- .scale_text_pattern(dict$name[i], NA_character_)
    isTRUE(tryCatch(grepl(pat, paper_hay, perl = TRUE, ignore.case = TRUE),
                    error = function(e) FALSE))
  }

  out <- list(); n_detected <- 0L
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || !is.data.frame(df) || !ncol(df)) next
    if (!.is_task_data(df)) next          # no rt / accuracy signal in this file
    n_detected <- n_detected + 1L

    task_cols <- .detect_task_columns(df)
    acc_blocks <- .detect_accuracy_blocks(df)

    # Candidate column groups: each rt/accuracy column on its own, plus each
    # accuracy block as a unit. A group's prefix is what we try to name.
    groups <- list()
    for (k in seq_len(nrow(task_cols)))
      groups[[length(groups) + 1L]] <- task_cols$column_name[k]
    for (b in acc_blocks)
      groups[[length(groups) + 1L]] <- names(df)[b]

    for (cols in groups) {
      # Strip the rt/acc/condition marker to leave the task's own prefix:
      # "stroop_rt_congruent" -> "stroop", "raven_1" -> "raven".
      pfx <- .scale_name_prefix(cols[[1]])
      pfx <- sub(paste0("[._ -]?(", "rt|reaction[._ -]?time|response[._ -]?time|",
                        "latency|acc|accuracy|correct|error|hit|miss",
                        ")([._ -].*)?$"), "", pfx, perl = TRUE)
      pfx <- gsub("[._ -]+$", "", pfx)
      p <- norm_pref(pfx)
      if (!nzchar(p) || nchar(p) < 3L) next   # "rt" alone names no task

      cand <- which(dict$.akey == p | norm_pref(dict$.nkey) == p)
      if (!length(cand)) next

      corr <- vapply(cand, corroborates, logical(1))
      pick <- NA_integer_; conf <- NA_character_
      if (sum(corr) == 1L) {
        pick <- cand[corr]; conf <- "high"     # data + text agree
      } else if (sum(corr) > 1L) {
        # Several task names corroborated by one prefix (8 Stroop variants, 8
        # n-backs). The text cannot separate them and neither can the columns,
        # so abstain rather than pick the alphabetically-first paradigm.
        next
      } else if (length(cand) == 1L && nchar(p) >= 4L) {
        pick <- cand; conf <- "medium"         # data-only, distinctive prefix
      }
      if (is.na(pick)) next

      out[[length(out) + 1L]] <- data.frame(
        source_file = file, column_name = cols,
        scale = dict$name[pick], confidence = conf,
        scale_source = "task_matched")
    }
  }

  res <- if (length(out)) dplyr::bind_rows(out) else empty
  attr(res, "n_detected") <- n_detected
  res
}

# ── Prefix-group scale pipeline ───────────────────────────────────────────────
# A dataset's own COLUMN NAMES are the most reliable scale signal available: a
# run of columns sharing a leading abbreviation (BSQ_*, MBSC_*, BDS_*, DEM_*) is
# almost always one instrument, and the paper text names what the abbreviation
# stands for. This pipeline is manuscript-first and dictionary-independent:
#   1. group columns by leading abbreviation (any consistent PREFIX_*, not just
#      Likert blocks) -> candidate scales, with column count + max item number;
#   2. search the paper for each abbreviation (text_search) -> sentences;
#   3. ONE LLM call maps groups -> named scales from those sentences (with the
#      dictionary offered only as a hint). Unmatched groups are KEPT, unnamed.
# This fixes the failure where BES_* (Breakup Emotions Scale, named in the paper)
# was mislabelled "Binge Eating Scale" by a bare-acronym dictionary match.

# The leading abbreviation of a column name: the first token before an
# underscore/dot/dash/space, or a trailing-number split when there is no
# separator (Q1 -> Q, panas1 -> panas). Lower-cased for grouping; the display
# form keeps the original case of the first column.
.scale_prefix_of <- function(nm) {
  x <- trimws(nm)
  # token before the first separator (underscore, dot, dash or space)
  seg <- sub("[_. -].*$", "", x)
  if (identical(seg, x)) {
    # no separator: strip a trailing number (panas1 -> panas, Q1 -> Q)
    seg <- sub("[0-9]+$", "", x)
  }
  seg
}

# Group a data file's columns into scale blocks by the SHARED LEADING STRING that
# ADJACENT columns have in common — not by guessing each column's prefix in
# isolation. This recognises a block however its items are named: neoNeuroticism
# /neoAnxiety/neoAnger (camelCase word suffix), PANASPositive/PANASNegative
# (all-caps + word), bfi_1/bfi_2 (separator + number), panas1/panas2 (number),
# all collapse to their common stem (neo, PANAS, bfi, panas). The old approach
# only worked when a per-column rule (cut at separator / strip trailing digits)
# happened to extract the same stem, so it missed prefix+word conventions.
#
# Two guards keep the shared-stem idea from over-grouping:
#   * ADJACENCY — a block is a RUN of consecutive columns. Real item batteries
#     are exported in order, so two different instruments that merely share their
#     first characters (panasX at col 3, panicY at col 80) cannot merge.
#   * SEPARATOR BREAK — when the shared stem contains a separator (_ . - space),
#     the stem ends at the first separator (bfi_1/bfi_2 -> bfi, not bfi_), which
#     also prevents panas_* and panic_* running past their "panas"/"panic" stems.
# The residual case (two adjacent instruments named with no separator and sharing
# >= min_chars, e.g. panasPos1 next to panicFreq) is accepted as vanishingly rare.
.scale_group_min_chars <- 3L

# Leading stem shared by two names: the full common leading run, with only a
# TRAILING separator trimmed (the item delimiter). We must NOT cut at the FIRST
# separator: a stem like "Q1.RR_P_" (shared by Q1.RR_P_1/Q1.RR_P_2) has its first
# separator right after "Q1", and cutting there would collapse every Q1.* column
# into one "Q1" blob and break real subscales. Trailing-only trim gives
# "Q1.RR_P_" -> "Q1.RR_P" and "bfi_" -> "bfi", both correct.
.scale_shared_stem <- function(a, b) {
  n <- min(nchar(a), nchar(b))
  if (n == 0) return("")
  ca <- substr(a, 1, n); cb <- substr(b, 1, n)
  k <- 0L
  for (i in seq_len(n)) {
    if (substr(ca, i, i) != substr(cb, i, i)) break
    k <- i
  }
  if (k == 0L) return("")
  sub("[^A-Za-z0-9]+$", "", substr(a, 1, k))
}

# Alphabetic scale prefix: the leading run of a name up to (not including) the
# first digit, with a trailing separator trimmed. Used to MERGE adjacent runs
# that a zero-padded numbering split into two stems: AQ01..AQ09 share stem "AQ0"
# and AQ10..AQ20 share "AQ1", but both have alpha-prefix "AQ", so they are one
# scale. Sub-scale names that carry a word segment (CRS_EXP, CRS_IDE) keep that
# segment because it is alphabetic, so those stay correctly separate.
.scale_alpha_prefix <- function(nm) {
  p <- sub("[0-9].*$", "", nm)        # cut at the first digit
  p <- sub("[._ -]+$", "", p)         # trim a trailing separator
  tolower(p)
}

# Collapse a loop/stimulus index out of a block stem, so the SAME instrument
# repeated across many stimuli or loop iterations maps to one canonical stem.
# A wide survey that shows one matrix for N stimuli exports N stem families that
# differ only by an embedded index: POWER.PP1, POWER.PP2, ... POWER.PP170 (or
# Q3_1_, Q3_2_, ...). Each is the SAME questionnaire, so they should be one
# block, not 170. This strips a trailing `<sep><letters><digits>` or `<sep><digits>`
# index token (`.PP170`, `_2`, `-stim12`) from the stem's tail, returning the
# instrument base (`power`, `q3`). Returns the lowercased stem unchanged when no
# such trailing index is present, so a stem that is a plain instrument name
# (`PANAS`, `BFI`) is never altered. The alphabetic base must remain >= 2 letters,
# so we never collapse a stem down to nothing.
.scale_loop_base <- function(stem) {
  s <- tolower(stem)
  # peel a trailing index token: optional separator, optional letters, digits.
  base <- sub("[._ -]?[a-z]*[0-9]+$", "", s, perl = TRUE)
  base <- sub("[._ -]+$", "", base)
  # only accept the collapse when a real alphabetic base survives.
  if (sum(grepl("[a-z]", strsplit(base, "")[[1]])) >= 2) base else s
}

# Do two adjacent columns belong to the SAME instrument/subscale, i.e. do they
# differ ONLY by item number? True when, after their shared leading stem, BOTH
# remainders are just an item number (optional separator + digits, to the end).
# This keeps a real numbering run together (matwarmth1/matwarmth2, AQ01/AQ10 ->
# same) while SPLITTING two different word-stems that merely share leading letters
# (matwarmth6/mataggr1 -> different constructs; neighdev/neighcur -> two
# subscales; Q1.RR_P_1/Q1.SS_X_2 -> different subscales). A remainder that still
# contains a LETTER means a different word segment, so the columns are NOT the
# same construct and the run must break.
.scale_same_number_run <- function(a, b) {
  stem <- .scale_shared_stem(a, b)
  if (!nzchar(stem)) return(FALSE)
  ra <- substring(a, nchar(stem) + 1L)
  rb <- substring(b, nchar(stem) + 1L)
  num_only <- function(r) grepl("^[._ -]?[0-9]*$", r)   # sep? + digits, to end
  num_only(ra) && num_only(rb)
}

# Within one prefix block, split the columns into genuine scale ITEMS and DERIVED
# columns (a summed/averaged score, a mean, an attention check) that authors
# named with the same prefix but that are NOT items. Two independent signals,
# assessed relative to the block's own majority:
#
#   1. NAMING ANOMALY. When most columns end in a number (the item-numbering
#      convention, AQ01..AQ20), a column that does NOT — i.e. it ends in a WORD
#      (AQ_SUM, AQ_CHILD, CRT_Check) — breaks the pattern and is suspect. A word
#      suffix matching a known aggregate token (sum/mean/total/score/avg/index/
#      check/count) is treated as derived outright, even without the number test,
#      unless most of the block's columns end in that same word: then the word
#      is part of the block's naming (CES.D_1_index ... CES.D_19_index), not
#      the mark of a score.
#   2. VALUE ANOMALY, from the preview values: relative to the item columns, a
#      column is derived when it is NON-INTEGER while the items are integer (a
#      MEAN like 4.3 among 1-5 ratings), or its observed range is much wider than
#      the block's typical item range (a 0-7 SUM among 0-1 items).
#
# Returns list(items = <col names>, derived = <col names>, totals_only = <lgl>).
# A block with too few columns, or where the split would leave < min_items items,
# is left intact (all columns treated as items) to avoid over-pruning a small
# genuine scale. `totals_only` is TRUE when the block has NO genuine item columns
# — every (or nearly every) column looks like an aggregated total/average — so it
# is an orphan score block, not an item battery (e.g. IERQ_pos/persp/sooth/model,
# four subscale totals with no items shared).
.AGG_TOKEN_RE <- "(sum|mean|total|score|avg|average|index|composite|check|count)$"

# Does one column, on its own values, look like a TOTAL or AVERAGE rather than a
# raw rating item? Two absolute signals (no item block needed to compare against):
#   * AVERAGE-like: it carries non-integer values (4.666, 4.25) — a raw Likert
#     item is integer, a mean is not.
#   * TOTAL-like: its observed spread (max - min) exceeds 10 — wider than any
#     plausible single rating item, i.e. a summed score.
# `st` is list(rng, int) as computed in .scale_split_items; NULL (no data) -> NA.
.col_looks_like_total <- function(st) {
  if (is.null(st)) return(NA)
  (!isTRUE(st$int)) || (is.finite(st$rng) && st$rng > 10)
}

.scale_split_items <- function(cols, df = NULL, min_items = .scale_min_items,
                               marked = character(0)) {
  keep_all <- function(totals_only = FALSE)
    list(items = cols, derived = character(0), totals_only = totals_only)

  # Reader-invented placeholder names (…N, STEM…N, V1, X.1, col_N) are NOT scale
  # items — they are what read.csv/readxl fabricate for blank/duplicate headers
  # (e.g. a "CDA" banner row spread into CDA…4 … CDA…113). Drop them BEFORE any
  # item logic, so a block made of them loses its items and never becomes a scale.
  # Uses the same .is_placeholder_name() as the read-time header repair, so the two
  # cannot disagree about what counts as a fabricated name.
  cols <- cols[!.is_placeholder_name(cols)]
  if (length(cols) < min_items) return(keep_all())

  suffix <- sub("^.*?[._ -]", "", cols)            # segment after first separator
  ends_num  <- grepl("[0-9]$", cols)
  is_word   <- grepl("[A-Za-z]$", cols)
  agg_token <- grepl(.AGG_TOKEN_RE, tolower(suffix)) | grepl(.AGG_TOKEN_RE, tolower(cols))
  agg_word  <- ifelse(agg_token, sub("^.*?([a-z]+)$", "\\1", tolower(cols)), NA)
  shared    <- names(which(table(agg_word) > length(cols) / 2))
  agg_token <- agg_token & !agg_word %in% shared

  # Naming anomaly only fires when a clear numbering convention exists: the
  # MAJORITY of columns end in a number. Then word-suffix columns are anomalies.
  numbered_block <- mean(ends_num) >= 0.5
  name_flag <- agg_token | (numbered_block & is_word & !ends_num)
  # items joined by a mark for reversed (SDO3R, .scale_number_groups()) end
  # in a letter but are items; only the value tests below apply to them
  name_flag[cols %in% marked] <- FALSE

  # Value anomaly, when preview values are available for these columns.
  value_flag <- rep(FALSE, length(cols))
  abs_total  <- rep(NA, length(cols))              # per-column absolute total test
  if (!is.null(df) && all(cols %in% names(df))) {
    numify <- function(x) suppressWarnings(as.numeric(as.character(x)))
    stats <- lapply(cols, function(c) {
      v <- numify(df[[c]]); v <- v[is.finite(v)]
      if (!length(v)) return(NULL)
      list(rng = diff(range(v)), int = all(v == round(v)))
    })
    abs_total <- vapply(stats, .col_looks_like_total, logical(1))
    item_idx <- which(!name_flag)                  # provisional items set the norm
    if (length(item_idx) >= 2) {
      item_rngs <- vapply(item_idx, function(i)
        if (is.null(stats[[i]])) NA_real_ else stats[[i]]$rng, numeric(1))
      item_int  <- vapply(item_idx, function(i)
        if (is.null(stats[[i]])) NA else stats[[i]]$int, logical(1))
      med_rng   <- stats::median(item_rngs, na.rm = TRUE)
      items_are_integer <- isTRUE(mean(item_int, na.rm = TRUE) >= 0.5)
      for (j in seq_along(cols)) {
        st <- stats[[j]]; if (is.null(st)) next
        wider   <- is.finite(med_rng) && med_rng > 0 && st$rng > 1.5 * med_rng
        non_int <- items_are_integer && !st$int
        if (wider || non_int) value_flag[j] <- TRUE
      }
    }
  }

  # totals-only: after removing name-flagged aggregates, do the REMAINING columns
  # still all look like totals/averages? Then there is no item battery here — the
  # whole block is orphan score columns. Requires the value evidence (abs_total)
  # to be present and to cover >= 80% of the remaining columns.
  rest <- which(!name_flag)
  totals_only <- FALSE
  if (length(rest)) {
    at <- abs_total[rest]
    if (all(!is.na(at)) && mean(at) >= 0.8) totals_only <- TRUE
  }

  derived_mask <- name_flag | value_flag
  # Never strip so much that a real scale falls below the item minimum: if the
  # remaining items are too few, keep everything (better a slightly noisy block
  # than a dropped scale). The totals_only verdict still rides along, so a block
  # of all-totals is flagged even though its columns are kept.
  if (sum(!derived_mask) < min_items)
    return(keep_all(totals_only = totals_only))
  list(items = cols[!derived_mask], derived = cols[derived_mask],
       totals_only = totals_only)
}

# Splits a group of items into the scales it holds, from the correlations
# between the items. The items are clustered (average linkage, distance
# 1 - |r|) and cut in two; the cut is kept when each part has at least
# `min_part` items, the mean |r| between the parts is below half the mean
# |r| within them, and the parts also differ in how they look: no name
# pattern (the name with every number replaced by #) or no answer range
# (lowest and highest value) is found in both parts. The parts are split
# again in the same way. Without that last condition, 19 of 94 groups that
# held one labelled scale were split on 50 labelled data files; with it,
# none, while a group holding two scales of different formats is still
# split. Groups of fewer than 2 * min_part items, of more than `max_items`
# items (the correlations grow with the square of their number), or whose
# correlations cannot all be computed are left whole. Returns a list of
# character vectors, in the order of `cols`.
.scale_split_by_correlation <- function(cols, df, min_part = 3L, max_items = 200L) {
  if (is.null(df) || length(cols) < 2L * min_part || length(cols) > max_items ||
      !all(cols %in% names(df))) return(list(cols))
  X <- as.data.frame(lapply(df[cols], function(x) {
    if (inherits(x, "haven_labelled") || is.factor(x)) x <- as.vector(unclass(x))
    suppressWarnings(as.numeric(as.character(x)))
  }), check.names = FALSE)
  if (any(vapply(X, function(v) !isTRUE(stats::sd(v, na.rm = TRUE) > 0), logical(1))))
    return(list(cols))
  R <- suppressWarnings(stats::cor(X, use = "pairwise.complete.obs"))
  if (anyNA(R)) return(list(cols))
  look <- gsub("[0-9]+", "#", tolower(cols))
  rng <- vapply(X, function(v) paste(range(v, na.rm = TRUE), collapse = "-"), character(1))
  names(look) <- names(rng) <- cols
  mean_abs <- function(M) mean(abs(M))
  split_rec <- function(cc) {
    if (length(cc) < 2L * min_part) return(list(cc))
    h <- stats::hclust(stats::as.dist(1 - abs(R[cc, cc])), method = "average")
    cl <- stats::cutree(h, 2)
    a <- cc[cl == 1]; b <- cc[cl == 2]
    if (length(a) < min_part || length(b) < min_part) return(list(cc))
    within <- mean(c(abs(R[a, a][upper.tri(R[a, a])]), abs(R[b, b][upper.tri(R[b, b])])))
    if (mean_abs(R[a, b]) >= within / 2) return(list(cc))
    if (length(intersect(look[a], look[b])) && length(intersect(rng[a], rng[b])))
      return(list(cc))
    c(split_rec(a), split_rec(b))
  }
  parts <- split_rec(cols)
  parts[order(vapply(parts, function(p) match(p[[1]], cols), 1L))]
}

# .qualtrics_col_stem() lives in R/data_check_helpers.R so it is in the package
# namespace: match_column_labels() (an R/ function) needs it for the Qualtrics
# stem fallback, and R/ functions are not in scope for module-only definitions.

# Build the QSF/Qualtrics arguments for .scale_prefix_groups() for one file: the
# authoritative column -> block-stem map from a parsed .qsf (labels_df$scale_group
# scoped to this file), and whether the data frame is a Qualtrics export (used
# only when no .qsf map is available). Returns list(scale_group=, qualtrics=).
.scale_group_args <- function(df, file, labels_df) {
  sg <- NULL
  if (!is.null(labels_df) && "scale_group" %in% names(labels_df) &&
      all(c("source_file", "column_name") %in% names(labels_df))) {
    fr <- labels_df[!is.na(labels_df$scale_group) & nzchar(labels_df$scale_group) &
                      labels_df$source_file == file, , drop = FALSE]
    if (nrow(fr) > 0)
      sg <- stats::setNames(fr$scale_group, fr$column_name)
  }
  list(scale_group = sg,
       qualtrics = is.null(sg) && data_check_is_qualtrics(df))
}

# `scale_group`: an optional named character vector (column name -> authoritative
# block stem, from a parsed .qsf via labels_df$scale_group). When supplied, those
# stems define blocks directly (the reliable signal), and the character-run
# heuristic is applied only to the columns no stem claims. `qualtrics`: when TRUE
# and no scale_group is given, blocks are recovered from the Qualtrics <stem>_<N>
# export-naming convention (.qualtrics_col_stem) before the heuristic runs.
# ── Paradata: columns nobody measured ─────────────────────────────────────────
# Not everything in a data file is data. Survey platforms and experiment software
# add columns recording HOW a response was given (response times, click counts,
# trial indices), WHERE it was given (browser, screen geometry, software version),
# and in WHAT ORDER items were shown. Survey methodology calls the first group
# PARADATA, and that name is used here for the whole set: all of it is excluded
# for the same reason, being a by-product of collection rather than an
# observation of a participant.
#
# This is the "not everything in a data file is data" filter. An instrument is
# never named from these columns, so a wide export does not spend one LLM group
# per housekeeping column, and they are still DESCRIBED in the inventory so every
# column carries a description for Psych-DS compliance. Nothing is discarded —
# the columns are classified, not dropped.
#
# Recognition is deliberately CONSERVATIVE. Wrongly excluding a real measurement
# loses a variable silently, which is worse than leaving a stray timing column in
# the inventory, so every rule matches a closed, known vocabulary, and the
# platform-specific rules fire only on a file detected as that platform.

# Paradata channel tokens attached per item by trial-level exports (Behaverse
# wide pivots, Qualtrics timing). Matched as whole, delimiter-bounded segments,
# so a substantive name that merely contains one of these words as a fragment is
# not caught.
.PARADATA_CHANNEL_RE <- paste0(
  "(^|[_. -])(",
  "trial_index|stimulus_type|stimulus_description|response_time|",
  "response_validation_time|validation_time|response_option_index|",
  "response_description|first[_ ]?click|last[_ ]?click|page[_ ]?submit|",
  "click[_ ]?count|timing|timer|reaction[_ ]?time",
  ")([_. -]|$)")

# Qualtrics PAGE-TIMER columns. When a survey has a Timing question, Qualtrics
# exports four fixed channels per timed page — First Click, Last Click, Page
# Submit, Click Count — and GLUES the "timing" stem straight onto the item name
# with no delimiter, in dot-separated CamelCase: `eraitem16timing_First.Click`,
# `Q8timing_Page.Submit`. The delimiter-bounded .PARADATA_CHANNEL_RE misses
# these because there is no boundary before "timing" and the two-word channels
# are dot-joined (First.Click), not underscore/space. This closed, unambiguous
# Qualtrics vocabulary is matched here regardless of the preceding character, so
# a real item does not drag its three/four timer columns into a "scale". The
# channels are only ever timer metadata, so relaxing the left boundary for them
# cannot swallow a substantive item.
.QUALTRICS_TIMER_RE <- paste0(
  # The four page-timer channels, dot/underscore/space joined, appearing anywhere
  # in the name. Qualtrics attaches them under a `time`/`timing` stem that is
  # itself glued to the item name (`demo1time_First.Click`,
  # `eraitem16timing_Page.Submit`), so the channel words are the reliable anchor.
  "(first[_. -]?click|last[_. -]?click|page[_. -]?submit|click[_. -]?count)([_. -]|$)|",
  # The `time`/`timing` timer stem when immediately followed by a channel word,
  # OR a delimiter-terminated `timing`. NOT a bare `time`: that is a legitimate
  # substantive variable (`sleep_time`, `time_spent`), and only the `timing`
  # spelling or a following channel word is an unambiguous Qualtrics timer.
  "tim(e|ing)[_. -]*(first|last|page|click)|timing([_. -]|$)")

# The columns each trial-level platform ADDS that are collection bookkeeping,
# not data a researcher analyses: browser/OS diagnostics, media-load flags,
# screen geometry, DOM node ids, per-trial pauses/timeouts, stimulus geometry.
#
# A DENYLIST, deliberately: a jsPsych/Inquisit export also carries the
# researcher's OWN custom columns (stim, resp1, correct_response, stimcolor),
# which are often the most important data — an allowlist of "known platform
# columns" would wrongly drop those. So only the KNOWN housekeeping is
# enumerated and everything else is kept. Matched case-insensitively.
.PARADATA_PLATFORM_COLS <- list(
  # jsPsych core + common browser-check/plugin bookkeeping.
  jspsych  = c("success", "timeout", "failed_images", "failed_audio",
               "failed_video", "trial_index", "time_elapsed", "internal_node_id",
               "width", "height", "webaudio", "browser", "browser_version",
               "mobile", "os", "fullscreen", "vsync_rate", "webcam", "microphone",
               "view_history", "plugin_version"),
  # Inquisit reserved columns (the numbered stimulus geometry is added by RE).
  inquisit = c("date", "time", "build", "pretrialpause", "posttrialpause",
               "windowcenter", "trialduration", "trialtimeout", "blocktimeout",
               "inwindow"),
  # Native Behaverse paradata channels other than the substantive response.
  behaverse = c("stimulus_onset", "response_validation_time", "validation_time")
)

# Inquisit numbered stimulus channels: the ITEM is data (the shown content), the
# geometry (vertical/horizontal position, onset time, internal number) is
# paradata. Only the geometry families are matched; stimulusitem<n> is kept.
.PARADATA_INQUISIT_STIM_RE <- "^stimulus(number|vpos|hpos|onset)[0-9]+$"

# PsychoPy paradata is SUFFIX-based, not a fixed name list: component/loop names
# are study-specific (serialport_cue6_2.started, edloop.thisRepN), so the machine
# columns are recognised by their trailing role. Loop counters (.thisN/.thisIndex
# /.thisRepN/.thisTrialN/.ran) and component timing (.started/.stopped) are
# paradata; the RESPONSE channels (.rt/.keys/.corr/.response) are data and are
# NOT matched here, so they survive. Plus PsychoPy's fixed run-metadata columns.
.PARADATA_PSYCHOPY_RE <- "[.](this(n|index|repn|trialn)|ran|started|stopped)$"
.PARADATA_PSYCHOPY_META_COLS <- c("psychopyversion", "framerate", "expname",
                                  "date", "os", "session", "expstart")

# Is a column name a paradata CHANNEL, judged from the name alone? Covers the
# per-item channels of a trial-level wide pivot and the Qualtrics page timers.
# The Behaverse ANSWER channel `response_numeric` is deliberately NOT matched,
# so real items survive. Vectorised; returns a logical the length of `nm`.
.paradata_name <- function(nm) {
  x <- tolower(nm)
  (grepl(.PARADATA_CHANNEL_RE, x, perl = TRUE) |
     grepl(.QUALTRICS_TIMER_RE, x, perl = TRUE)) &
    !grepl("response_numeric", x, fixed = TRUE)
}

# Given column names and a detected `format` (jspsych/inquisit/behaverse/
# psychopy), which columns are that platform's collection bookkeeping? A column
# qualifies only when it is a KNOWN housekeeping name for that platform (or an
# Inquisit stimulus-geometry / PsychoPy loop-counter channel). Every other column
# — including the researcher's custom experimental columns — is kept; `response`
# and `stimulus` are never in the denylist. For an absent or unrecognised format
# nothing is flagged. The caller must have confirmed the platform, because these
# vocabularies are only safe within their own platform: a survey column named
# "browser" or "date" elsewhere is a legitimate variable.
.paradata_platform_col <- function(col_names, format) {
  n <- length(col_names)
  if (n == 0 || is.null(format) || is.na(format) || !nzchar(format))
    return(rep(FALSE, n))
  deny <- .PARADATA_PLATFORM_COLS[[format]]
  low  <- tolower(trimws(col_names))
  out  <- if (is.null(deny)) rep(FALSE, n) else low %in% tolower(deny)
  if (identical(format, "inquisit"))
    out <- out | grepl(.PARADATA_INQUISIT_STIM_RE, low, perl = TRUE)
  if (identical(format, "psychopy"))
    out <- out |
      grepl(.PARADATA_PSYCHOPY_RE, low, perl = TRUE) |
      low %in% .PARADATA_PSYCHOPY_META_COLS
  out
}

# Which trial-level platform produced this data frame, if any? One of
# jspsych/inquisit/psychopy/behaverse, or NULL when the file matches no platform.
# Gating the per-platform vocabularies on this is what keeps them safe.
.paradata_format <- function(df) {
  if (data_check_is_jspsych(df))   return("jspsych")
  if (data_check_is_inquisit(df))  return("inquisit")
  if (data_check_is_psychopy(df))  return("psychopy")
  if (data_check_is_behaverse(df)) return("behaverse")
  NULL
}

# Is each column of `df` paradata rather than a substantive measurement? Five
# sources, ORed — a column is paradata if ANY fires:
#   * paradata channels (response/validation times, trial/stimulus channels,
#     Qualtrics page timers);
#   * reserved survey-platform metadata (StartDate, Duration, ResponseId, ...);
#   * Qualtrics display-order/randomisation columns (`<Q>_DO_<...>`);
#   * free-text-entry overflow columns (`*_TEXT`);
#   * per-platform trial-level bookkeeping, applied only when the file is
#     DETECTED as that platform so a survey column named "browser" or "date"
#     elsewhere is never touched.
# Returns a logical of length ncol(df); logical(0) for a zero-column frame.
.paradata_col <- function(df) {
  nm <- names(df)
  if (length(nm) == 0) return(logical(0))

  out <- .paradata_name(nm) |
    !is.na(.qualtrics_tag_cols(nm)) |          # reserved platform metadata
    .qualtrics_is_display_order(nm) |          # `_DO_` randomisation order
    grepl("_TEXT$", nm, perl = TRUE)           # free-text-entry overflow

  # Trial-level platform bookkeeping, gated on per-file platform detection.
  fmt <- .paradata_format(df)
  if (!is.null(fmt)) out <- out | .paradata_platform_col(nm, fmt)
  out
}

# Retained as the name the scale-grouping call sites use, so the intent at those
# sites ("skip what is not analysable") stays readable.
.scale_is_nonanalytic_col <- function(df) .paradata_col(df)

# Self-label export MACHINERY columns in labels_df so they are excluded from the
# codebook-matching LLM while still being fully described (Psych-DS compliant).
# For each source file present in `previews`, computes the machinery mask with
# the SAME rule scale detection uses (.scale_is_nonanalytic_col, which covers
# paradata, survey-platform metadata, display-order, and platform task
# housekeeping), and for every still-`unlabelled` machinery column sets a
# deterministic label. `label_status = "labelled"` removes it from the LLM tiers
# (which only see `unlabelled`/`conflicting_definition`); `label_method` records
# it was a rule, not the model, and tells codebook_check not to count the column
# as documented. A column the codebook actually documented is left
# untouched. Files with no preview are skipped (nothing to detect from).
.codebook_label_machinery <- function(labels_df, previews) {
  if (is.null(labels_df) || nrow(labels_df) == 0 ||
      is.null(previews) || length(previews) == 0) return(labels_df)
  if (!all(c("source_file", "column_name", "label_status") %in% names(labels_df)))
    return(labels_df)

  for (f in intersect(unique(labels_df$source_file), names(previews))) {
    df <- previews[[f]]
    if (is.null(df) || ncol(df) == 0) next
    mask <- .scale_is_nonanalytic_col(df)
    # Not a response time without an item number, which is often what the study
    # measured ("stroop_reaction_time"), nor status, progress and finished
    # outside a Qualtrics export ("status" can be marital status)
    nm <- tolower(names(df))
    mask <- mask & (grepl("[0-9]", nm) |
      !grepl("(^|[_. -])(response_time|reaction[_ ]?time)([_. -]|$)", nm))
    if (!data_check_is_qualtrics(df)) mask <- mask & !nm %in% c("status", "progress", "finished")
    machine_cols <- names(df)[mask]
    if (!length(machine_cols)) next
    rows <- labels_df$source_file == f &
      labels_df$column_name %in% machine_cols &
      labels_df$label_status == "unlabelled"
    if (!any(rows)) next
    labels_df$label[rows]        <- "Column that the survey or experiment software probably added."
    labels_df$label_status[rows] <- "labelled"
    labels_df$label_method[rows] <- "paradata_rule"
  }
  labels_df
}

# How many columns no codebook describes among those that data_check left out of
# its table, in the tables it described only in outline (#908). The rules are
# those for the other columns, match_column_labels() and
# .codebook_label_machinery(). A column that a codebook labels under its own
# name is set apart first: those rules go through the columns one by one, which
# takes minutes for tens of thousands of them.
.codebook_other_unmatched <- function(outlined_tables, columns_df, codebook_vars_df) {
  labelled <- codebook_vars_df[!is.na(codebook_vars_df$label) & nzchar(trimws(codebook_vars_df$label)), , drop = FALSE]
  n <- vapply(seq_len(NROW(outlined_tables)), function(i) {
    all_names <- outlined_tables$column_names[[i]]
    described <- columns_df[columns_df$source_file %in% outlined_tables$source_file[i], , drop = FALSE]
    known <- labelled$codebook_variable[labelled$paper_id %in% outlined_tables$paper_id[i]]
    left <- setdiff(all_names, described$column_name)
    left <- left[!normalize_varname(left) %in% normalize_varname(known)]
    if (!length(left)) return(0L)
    left <- match_column_labels(data.frame(
      paper_id = outlined_tables$paper_id[i], source_file = outlined_tables$source_file[i],
      column_name = left, group = described$group[1]), labelled)
    header <- stats::setNames(as.data.frame(matrix(NA, 0, length(all_names))), all_names)
    left <- .codebook_label_machinery(left, stats::setNames(list(header), outlined_tables$source_file[i]))
    sum(left$label_status == "unlabelled")
  }, integer(1))
  sum(n)
}

# Per-file warning for DUPLICATED column names. A survey export whose loop/merge
# iterations are not encoded into the column name repeats the same header many
# times (e.g. POWER.PP1_1 appearing 171×, once per stimulus). The reader keeps
# them, but they cannot be told apart, so a codebook can document the name only
# once and every analysis has to guess which repetition is which. This is a
# data-quality signal for the authors, not a metacheck error — so it is surfaced
# as a warning naming the worst-repeated columns, never a hard failure. Returns a
# character vector of warning lines (one per affected file), empty when none.
# `min_repeat` is the count at which a repeated name is worth flagging. In place
# of a data frame, `previews` can hold the names of its columns.
.codebook_duplicate_name_warnings <- function(previews, min_repeat = 2L) {
  if (is.null(previews) || length(previews) == 0) return(character(0))
  out <- character(0)
  for (f in names(previews)) {
    nm <- if (is.data.frame(previews[[f]])) names(previews[[f]]) else previews[[f]]
    if (length(nm) == 0) next
    tab <- table(nm)
    dup <- tab[tab >= min_repeat]
    if (!length(dup)) next
    dup <- sort(dup, decreasing = TRUE)
    ex  <- utils::head(names(dup), 5)
    out <- c(out, sprintf(
      "**Duplicated column names in `%s`.** %d column name%s appear%s more than once (worst: %s), so %d of the file's %d columns share a name with another. This usually means a survey loop/merge exported repeated blocks without numbering each iteration; the repeats cannot be told apart and can only be documented once. Consider re-exporting with per-iteration column names.",
      f, length(dup), plural(length(dup)), if (length(dup) == 1) "s" else "",
      paste(sprintf("`%s`\u00d7%d", ex, as.integer(dup[ex])), collapse = ", "),
      sum(as.integer(dup)), length(nm)))
  }
  out
}

# Groups of columns whose names are the same apart from one number: the
# item number, wherever it stands in the name (bfi_1, CES.D_1_index,
# q_24_SNSatti, KH1correct, ac_threshold_right_baseline_500hz). Each run of
# digits in a name gives one key, the name with that run replaced by "#". A
# column takes the key that the most columns share, and of keys shared by
# as many columns, the one of the last number (items are numbered last more
# often than first: SS_1.0 takes SS_#.0, Q8.1_3 takes Q8.1_#). Keys are
# compared in lower case. A group needs min_cols columns. The name shown for
# a group is its key's text before the "#", or after it when the text
# before has fewer than two letters (q_#_SNSatti shows SNSatti); separators
# at either end are removed.
#
# Reverse-scored items are often stored only under the item's name with a
# mark for reversed added (neuro_1 neuro_2 neuro_3r, SDO1 SDO2 SDO3R,
# item.4.rev, R_abl2). With join_marks, a column whose key is another key
# with such a mark at its end or start takes that other key, when at least
# two columns have the other key and none of them has the column's number
# (a column with the same number is the item itself, so the marked column
# is a copy and is left alone). The marks are the spellings of reversed and
# recoded found in the column names of 1,742 studies on 2026-12-11. Such
# columns are named in `marked`, so that .scale_prefix_groups() can check
# that they go with the other items. A mark without its unmarked key (a
# whole scale stored as q1r q2r q3r) is a group of its own, as before.
#
# Returns a list of list(cols, stem, ap, by_number = TRUE, marked), in the
# order of the columns.
.scale_reversal_mark_end <- paste0(
  "[_. -]?(r|rev|reversed?|reverse[_. ]?(coded|scored)|rc|recoded?|inv|",
  "inverse|inverted|to[_. ]?reverse)$")
.scale_reversal_mark_start <- "^(r|rev|reversed?|inv|neg)[_. -]?"
.scale_number_groups <- function(nms, min_cols = .scale_min_items, join_marks = TRUE) {
  if (length(nms) < min_cols) return(list())
  m <- gregexpr("[0-9]+", nms)
  keys <- lapply(seq_along(nms), function(j) {
    st <- m[[j]]
    if (st[1] == -1L) return(character(0))
    len <- attr(st, "match.length")
    tolower(vapply(seq_along(st), function(i)
      paste0(substr(nms[j], 1L, st[i] - 1L), "#",
             substring(nms[j], st[i] + len[i])), character(1)))
  })
  # the number at each key's "#"
  nums <- lapply(regmatches(nms, m), as.numeric)
  joined <- lapply(keys, function(k) logical(length(k)))
  if (join_marks) {
    flat <- data.frame(key = unlist(keys), num = unlist(nums))
    key_nums <- split(flat$num, flat$key)
    for (j in seq_along(keys)) for (i in seq_along(keys[[j]])) {
      k <- keys[[j]][i]
      for (base in unique(c(sub(.scale_reversal_mark_end, "", k),
                            sub(.scale_reversal_mark_start, "", k)))) {
        if (base == k || !grepl("#", base, fixed = TRUE) ||
            is.null(key_nums[[base]])) next
        other <- key_nums[[base]]
        if (length(unique(other)) >= 2L && !nums[[j]][i] %in% other) {
          keys[[j]][i] <- base
          joined[[j]][i] <- TRUE
          break
        }
      }
    }
  }
  n_share <- table(unlist(lapply(keys, unique)))
  pick_i <- vapply(keys, function(k) {
    if (!length(k)) return(NA_integer_)
    n <- as.integer(n_share[k])
    if (max(n) < min_cols) return(NA_integer_)
    max(which(n == max(n)))
  }, integer(1))
  pick <- vapply(seq_along(keys), function(j)
    if (is.na(pick_i[j])) NA_character_ else keys[[j]][pick_i[j]], character(1))
  is_marked <- vapply(seq_along(keys), function(j)
    !is.na(pick_i[j]) && joined[[j]][pick_i[j]], logical(1))
  # a key's group is the columns that took it, which can be fewer than the
  # columns that share it
  sizes <- table(pick[!is.na(pick)])
  pick[!is.na(pick) & pick %in% names(sizes)[sizes < min_cols]] <- NA_character_
  out <- list()
  for (k in unique(pick[!is.na(pick)])) {
    in_k <- !is.na(pick) & pick == k
    cols <- nms[in_k]
    marked <- nms[in_k & is_marked]
    # all marked (the unmarked columns took other keys): nothing to compare
    if (length(marked) == length(cols)) marked <- character(0)
    # the name shown comes from the first column without a mark
    j <- match(setdiff(cols, marked)[[1]], nms)
    st <- m[[j]]; len <- attr(st, "match.length")
    # the varying number's position in that column's name
    i <- pick_i[j]
    before <- sub("[^A-Za-z0-9]+$", "", substr(nms[j], 1L, st[i] - 1L))
    after  <- sub("^[^A-Za-z0-9]+", "", substring(nms[j], st[i] + len[i]))
    n_let  <- function(x) nchar(gsub("[^A-Za-z]", "", x))
    stem <- if (n_let(before) >= 2L || n_let(after) < 2L) before else after
    # a group without a name that starts with a letter and has two letters
    # is left to the run heuristic (as emit() in .scale_prefix_groups()
    # would refuse it)
    if (!grepl("^[A-Za-z]", stem) || n_let(stem) < 2L) next
    out[[length(out) + 1L]] <- list(cols = cols, stem = stem,
                                    ap = .scale_alpha_prefix(stem),
                                    by_number = TRUE, marked = marked)
  }
  out
}

# Whether columns joined to a group by a mark for reversed
# (.scale_number_groups()) go with the group's other items: the mean |r|
# between the marked and the other items is at least half the mean |r|
# among the other items (the measure .scale_split_by_correlation() uses to
# keep a group whole). |r| is used because a marked item may be stored
# before its reversal. TRUE when it cannot be computed (no data, no
# variation, or more than max_items items), as the names are evidence too.
.scale_marked_join_ok <- function(unmarked, marked, df, max_items = 200L) {
  cols <- c(unmarked, marked)
  if (is.null(df) || !all(cols %in% names(df)) || length(cols) > max_items)
    return(TRUE)
  X <- as.data.frame(lapply(df[cols], function(x) {
    if (inherits(x, "haven_labelled") || is.factor(x)) x <- as.vector(unclass(x))
    suppressWarnings(as.numeric(as.character(x)))
  }), check.names = FALSE)
  R <- suppressWarnings(stats::cor(X, use = "pairwise.complete.obs"))
  within  <- abs(R[unmarked, unmarked, drop = FALSE])
  within  <- within[upper.tri(within)]
  between <- abs(R[marked, unmarked, drop = FALSE])
  if (!any(is.finite(within)) || !any(is.finite(between))) return(TRUE)
  mean(between, na.rm = TRUE) >= mean(within, na.rm = TRUE) / 2
}

.scale_prefix_groups <- function(df, min_cols = .scale_min_items,
                                 min_chars = .scale_group_min_chars,
                                 scale_group = NULL, qualtrics = FALSE) {
  # Drop non-analytic MACHINERY columns before grouping — paradata channels,
  # reserved survey-platform metadata, Qualtrics display-order/randomisation, and
  # free-text overflow. None is a scale item, so none should reach scale naming
  # or the LLM; they are still described elsewhere in the inventory. This is what
  # stops a wide Qualtrics/Behaverse export's thousands of housekeeping columns
  # from becoming junk "scales" (or one LLM group each), and unsplits real
  # instruments the interleaved channels had fragmented.
  nonanalytic <- .scale_is_nonanalytic_col(df)
  if (any(nonanalytic)) df <- df[, !nonanalytic, drop = FALSE]
  all_nms <- names(df)
  if (length(all_nms) < min_cols) return(list())

  # Authoritative block claims: column -> block stem. From a parsed .qsf
  # (scale_group) when available, else the Qualtrics <stem>_<N> naming shape.
  # These columns are grouped by the claim and excluded from the character-run
  # heuristic below, which only sees the columns no claim covers.
  claim <- stats::setNames(rep(NA_character_, length(all_nms)), all_nms)
  if (!is.null(scale_group)) {
    hit <- intersect(all_nms, names(scale_group))
    claim[hit] <- as.character(scale_group[hit])
  } else if (isTRUE(qualtrics)) {
    claim[] <- vapply(all_nms, .qualtrics_col_stem, character(1))
  }
  # A claim is only kept when its stem covers at least min_cols columns here — a
  # lone claimed column is not a block, and should fall through to the heuristic.
  claimed_stems <- names(which(table(claim[!is.na(claim)]) >= min_cols))
  claim[!(claim %in% claimed_stems)] <- NA_character_

  # Columns whose names are the same apart from one number (the item number,
  # wherever it stands: CES.D_1_index, q_24_SNSatti, KH1correct) are grouped
  # first (.scale_number_groups()); the run heuristic below sees only the
  # columns left over. On 50 labelled data files, grouping by name with the
  # numbers taken out found 84% of the labelled scales, the runs alone 73%.
  num_groups <- .scale_number_groups(all_nms[is.na(claim[all_nms])], min_cols)
  # columns joined by a mark for reversed stay only when they go with the
  # other items; otherwise the group's columns are grouped again without
  # joining (.scale_marked_join_ok())
  num_groups <- unlist(lapply(num_groups, function(g) {
    if (!length(g$marked) ||
        .scale_marked_join_ok(setdiff(g$cols, g$marked), g$marked, df))
      return(list(g))
    .scale_number_groups(g$cols, min_cols, join_marks = FALSE)
  }), recursive = FALSE)
  in_num <- unlist(lapply(num_groups, `[[`, "cols"), use.names = FALSE)

  # The heuristic walks only the UNCLAIMED columns, in original order.
  nms <- all_nms[is.na(claim[all_nms]) & !all_nms %in% in_num]

  # Walk columns in order, extending a run while each next column shares a
  # >= min_chars stem with the run's stem. Emit a block when a run is long enough.
  # Pass 1: collect maximal runs of adjacent columns sharing a >= min_chars stem.
  runs <- list()
  push_run <- function(cols, stem) {
    if (length(cols)) runs[[length(runs) + 1L]] <<- list(cols = cols, stem = stem)
  }
  run_cols <- character(0); run_stem <- ""
  for (nm in nms) {
    if (is.na(nm) || !nzchar(nm)) { push_run(run_cols, run_stem); run_cols <- character(0); run_stem <- ""; next }
    if (length(run_cols) == 0) { run_cols <- nm; run_stem <- nm; next }
    stem <- .scale_shared_stem(run_stem, nm)
    # Extend only when the run shares a long-enough stem AND the new column
    # differs from the run's LAST column by item number alone (same word-stem).
    # The last-column comparison catches an alphabetic break at the boundary
    # (matwarmth6 -> mataggr1, neighdev7 -> neighcur1) that the progressively
    # shortened run stem would otherwise hide.
    same_word <- .scale_same_number_run(run_cols[[length(run_cols)]], nm)
    if (nchar(stem) >= min_chars && same_word) {
      run_cols <- c(run_cols, nm); run_stem <- stem
    } else {
      push_run(run_cols, run_stem)
      run_cols <- nm; run_stem <- nm
    }
  }
  push_run(run_cols, run_stem)

  # Pass 2: MERGE adjacent runs whose alphabetic prefix matches. Zero-padded
  # numbering splits one scale into two stems ("AQ0" for AQ01..AQ09, "AQ1" for
  # AQ10..AQ20); both share alpha-prefix "AQ", so they are one instrument. Merged
  # runs adopt the alpha-prefix as their stem so the block is named "AQ", not
  # "AQ0". Only NON-EMPTY alpha-prefixes merge (a purely numeric stem does not).
  merged <- list()
  for (r in runs) {
    ap <- .scale_alpha_prefix(r$cols[[1]])
    if (length(merged)) {
      last <- merged[[length(merged)]]
      if (nzchar(ap) && identical(ap, last$ap)) {
        last$cols <- c(last$cols, r$cols)
        merged[[length(merged)]] <- last
        next
      }
    }
    merged[[length(merged) + 1L]] <- list(cols = r$cols, stem = r$stem, ap = ap)
  }
  # the groups by number join here, in the order of their first column, so
  # that the loop collapse below also applies to them
  if (length(num_groups)) {
    merged <- c(merged, num_groups)
    merged <- merged[order(vapply(merged, function(m) match(m$cols[[1]], all_nms), 1L))]
  }

  # Pass 2.5: COLLAPSE loop/stimulus repetitions. One instrument shown for many
  # stimuli exports many stem families differing only by an embedded index
  # (POWER.PP1, POWER.PP2, ... -> base "power"). Group the merged runs by their
  # loop-collapsed base and union each group's columns, so the repeated matrix
  # becomes ONE block instead of N. Only collapses when >= 2 runs share a base
  # AND that base is shorter than the stems (i.e. a real index was stripped), so
  # distinct instruments that merely share leading letters are never merged. The
  # kept display stem is the collapsed base (upper-cased from the first column).
  if (length(merged) > 1) {
    bases <- vapply(merged, function(m) .scale_loop_base(m$stem), character(1))
    collapsed <- list()
    for (b in unique(bases)) {
      grp <- merged[bases == b]
      # A collapse is real only if >= 2 runs share the base and the base is
      # genuinely shorter than the stems it came from (an index was removed).
      shortened <- any(nchar(b) < vapply(grp, function(m) nchar(tolower(m$stem)),
                                         integer(1)))
      if (length(grp) >= 2 && shortened) {
        cols <- unlist(lapply(grp, `[[`, "cols"), use.names = FALSE)
        disp <- toupper(substr(grp[[1]]$cols[[1]], 1, nchar(b)))
        collapsed[[length(collapsed) + 1L]] <-
          list(cols = cols, stem = disp, ap = .scale_alpha_prefix(disp))
      } else {
        for (m in grp) collapsed[[length(collapsed) + 1L]] <- m
      }
    }
    merged <- collapsed
  }

  out <- list()
  emit <- function(cols, stem, min_stem = min_chars, marked = character(0)) {
    if (length(cols) < min_cols || nchar(stem) < min_stem) return(invisible())
    # The stem must be a real variable-name prefix: it has to START WITH A LETTER
    # and contain at least two letters. This rejects placeholder / auto-named
    # columns that read.csv/readxl invent for BLANK headers ("...13", "...14" ->
    # stem "...1"), spreadsheet fillers ("X.1", "V1"), and pure-digit/punctuation
    # stems — none of which are scale items. Without this guard, a block of
    # unnamed columns is mistaken for a scale and (once an LLM names it) written
    # as a bogus scale definition.
    if (!grepl("^[A-Za-z]", stem) ||
        sum(grepl("[A-Za-z]", strsplit(stem, "")[[1]])) < 2) return(invisible())
    # Separate genuine items from derived/aggregate columns (AQ_SUM, CRS_MEAN,
    # CRT_Check) that share the prefix but are not items. Items drive naming and
    # likert_options; derived columns are recorded but not counted as items.
    split   <- .scale_split_items(cols, df, min_items = min_cols, marked = marked)
    items   <- split$items
    if (length(items) < min_cols) return(invisible())
    # A "totals-only" block (no genuine items, only aggregated scores) is only
    # flagged when the prefix is a plausible instrument abbreviation: >= 3 leading
    # letters. This guards against short coincidental prefixes (RT reaction times,
    # ID) whose wide/non-integer values are not scale totals.
    n_lead_letters <- nchar(sub("^([A-Za-z]+).*$", "\\1", stem))
    totals_only <- isTRUE(split$totals_only) && n_lead_letters >= 3L
    # a group can hold more than one scale: split it by the correlations of
    # its items (.scale_split_by_correlation()); the derived columns go
    # with the first part
    parts <- if (totals_only) list(items) else .scale_split_by_correlation(items, df)
    for (p in seq_along(parts)) {
      items_p <- parts[[p]]
      nums <- suppressWarnings(as.integer(sub(".*?([0-9]+)$", "\\1",
               grep("[0-9]+$", items_p, value = TRUE))))
      # Key per emitted run (not per stem): a stem that recurs in a second,
      # non-adjacent run must NOT overwrite the first block. Suffix on collision.
      key <- tolower(stem); base <- key; i <- 2L
      while (!is.null(out[[key]])) { key <- paste0(base, "#", i); i <- i + 1L }
      out[[key]] <<- list(
        prefix      = base,               # the stem (shared by same-name runs)
        display     = stem,               # original-case shared stem
        columns     = items_p,            # genuine items only
        derived     = if (p == 1L) split$derived else character(0),
        totals_only = totals_only,        # block is orphan totals, no items found
        n_columns   = length(items_p),
        max_item    = if (length(nums)) max(nums, na.rm = TRUE) else NA_integer_)
    }
  }

  for (m in merged) {
    # A merged block is displayed by its alpha-prefix (AQ); an unmerged run keeps
    # its shared stem. A genuine alpha-prefix from numbered items (AQ, RSE) may be
    # only 2 chars, so relax the stem-length floor to 2 for it; the "at least two
    # letters" guard in emit() still rejects junk stems.
    if (isTRUE(m$by_number)) {
      emit(m$cols, m$stem, min_stem = 2L, marked = m$marked)
    } else if (nzchar(m$ap) && grepl("^[A-Za-z]{2,}$", m$ap)) {
      stem <- toupper(substr(m$cols[[1]], 1, nchar(m$ap)))
      emit(m$cols, stem, min_stem = 2L)
    } else {
      emit(m$cols, m$stem)
    }
  }

  # Authoritative claimed blocks (QSF / Qualtrics), emitted through the SAME
  # emit() so item/derived splitting and the stem guards apply identically. Each
  # claimed stem's columns are kept in their data-frame order. min_stem = 2 so a
  # short-but-real export tag (e.g. "AQ") is not rejected on length alone.
  for (stem in claimed_stems) {
    cols <- all_nms[!is.na(claim[all_nms]) & claim[all_nms] == stem]
    emit(cols, stem, min_stem = 2L)
  }
  out
}

# Retrieve paper sentences mentioning an abbreviation (whole-word) or its
# spaced-out form, via metacheck's text_search. Returns unique sentences.
.scale_prefix_sentences <- function(paper, prefixes, max_sent = 40L) {
  if (!.is_paper(paper) || is.null(paper$text) || nrow(paper$text) == 0)
    return(character(0))
  pfx <- unique(prefixes[nzchar(prefixes)])
  if (length(pfx) == 0) return(character(0))
  pats <- sprintf("\\b%s\\b", .regex_escape(pfx))
  sents <- tryCatch(
    text_search(paper, pattern = pats, return = "sentence",
                ignore.case = TRUE, perl = TRUE),
    error = function(e) NULL)
  if (is.null(sents) || !nrow(sents)) return(character(0))
  s <- unique(trimws(as.character(sents$text)))
  utils::head(s[nzchar(s)], max_sent)
}

# Words that signal a sentence is DESCRIBING a measurement instrument. Retrieving
# on these (as well as on the column prefix) surfaces the manuscript's own scale
# descriptions even when the abbreviation the authors used differs from the data
# column names — e.g. a 98-column block named "Response.*" whose instrument the
# text calls the "Teleological Beliefs Scale (TBS)". Without this, the sentence
# that says "the TBS contains 98 statements across six categories" is never
# retrieved (no "Response" token), so the block stays unnamed.
.SCALE_SIGNAL_WORDS <- c(
  "scale", "scales", "subscale", "subscales", "questionnaire", "questionnaires",
  "inventory", "inventories", "measure", "measures", "instrument", "instruments",
  "test", "battery", "index", "items", "item")

# Retrieve sentences that DESCRIBE a scale: those containing a scale-signalling
# word AND at least one Capitalized multi-word name or a parenthetical acronym
# (the two ways instruments are introduced: "Teleological Beliefs Scale (TBS)").
# Kept separate from the prefix search so the two sets can be pooled and capped.
.scale_description_sentences <- function(paper, max_sent = 60L) {
  if (!.is_paper(paper) || is.null(paper$text) || nrow(paper$text) == 0)
    return(character(0))
  signal <- paste0("\\b(", paste(.SCALE_SIGNAL_WORDS, collapse = "|"), ")\\b")
  sents <- tryCatch(
    text_search(paper, pattern = signal, return = "sentence",
                ignore.case = TRUE, perl = TRUE),
    error = function(e) NULL)
  if (is.null(sents) || !nrow(sents)) return(character(0))
  s <- unique(trimws(as.character(sents$text)))
  s <- s[nzchar(s)]
  # Send every scale-signal sentence to the LLM; do NOT pre-filter on surface
  # form. Whether a sentence names an instrument is the LLM's judgement, not the
  # regex's — a scale in lower case ("the grit scale") or described without a
  # proper-noun name would otherwise be removed before the model ever sees it.
  # The capitals/acronym cue now lives in the prompt as guidance instead.
  utils::head(s, max_sent)
}

# BLOCKED: the LLM steps of codebook_check that FIND scales do not add enough
# to run them currently, so they are switched off here, whatever llm_use() or
# the module's `llm` argument says:
#   1. the instruments the paper names ("Identifying scales in the
#      manuscript", .identify_scales_text_llm());
#   2. matching groups of columns to those instruments ("Matching scales to
#      text", .identify_scales_prefix_llm(), Stage 1);
#   3. the scales the model makes up from the columns itself ("Identifying
#      scales" and "Labelling scales", .identify_scales_selfgen(), Stage 3).
# Measured on 2026-12-13 with gpt-oss 120b: the model found the scales of a
# data file no better than the rules (73% found / 77% correct against 76% /
# 80%, 80 deposits, 223 scales), and the whole module with llm_use(TRUE) found
# the same scales as without, at the cost of many requests. NAMING the scales
# the rules found is not blocked (.scale_names_llm(), "Naming scales"): there
# the model helps (names taken from the paper agreed with the labels for 79%),
# and it runs with llm_use(TRUE), `llm = TRUE` or `llm_scale_names = TRUE`.
# Parsing a codebook and matching columns to codebook entries are not blocked
# either: they were not measured. The code of each step is kept: to run them
# again, return llm_use() here.
.scale_llm_find <- function() {
  FALSE
}

# TEXT-ONLY scale detection: name the instruments the MANUSCRIPT describes, with
# no reference to the data. `.identify_scales_prefix_llm()` can only name a scale
# that surfaced as a column group sharing a leading abbreviation, so it is blind
# to instruments whose columns are named after item content (`accomplished`,
# `snobbish`, ...) — the AP-HP and PANAS-X blocks in collabra.38634 are exactly
# that, and produce no group at all. This reads the paper instead, so the report
# can tell an author which instruments have no item-level data to match.
#
# Recall is deliberately favoured over precision: an instrument that is only
# cited (not administered) is returned with administered = "unclear" rather than
# dropped, and the REPORT (not this function) applies the capitalisation gate.
# Returns a data.frame (scale_name, acronym, n_items, administered, confidence)
# or NULL.
.identify_scales_text_llm <- function(paper, model, params) {
  # BLOCKED: this LLM step does not add enough to run it currently, see
  # .scale_llm_find()
  if (!.scale_llm_find() || !.is_paper(paper)) return(NULL)
  sents <- .scale_description_sentences(paper, max_sent = 30L)
  if (!length(sents)) return(NULL)

  type_spec <- ellmer::type_object(
    scales = ellmer::type_array(ellmer::type_object(
      scale_name = ellmer::type_string(
        "Full name of the instrument, exactly as capitalised in the text."),
      acronym    = ellmer::type_string("Its acronym as given in the text, or empty."),
      n_items    = ellmer::type_string("Number of items if stated, else empty."),
      administered = ellmer::type_string(
        "Did the authors administer this to their own participants? yes, unclear, or no."),
      confidence = ellmer::type_string("high, medium, or low."))))

  prompt <- paste(
    "You are given sentences from a research paper. List every psychometric",
    "instrument (scale, questionnaire, inventory, test) that the AUTHORS",
    "ADMINISTERED TO PARTICIPANTS in this study.",
    "GUIDANCE:",
    "(1) Instrument names are FREQUENTLY written in Capitalised Words, often",
    "defined once as 'Full Name of Scale (ABBR)', and a parenthetical ALL-CAPS",
    "acronym is a strong signal. But capitalisation is NOT required: an instrument",
    "named in lower case ('the grit scale', 'a life-orientation test') or",
    "described without a formal proper name ('a seven-item measure of perceived",
    "stress') still counts. Judge from meaning, not capitalisation. Return each",
    "distinct instrument once, using the fullest name the text gives it.",
    "(2) An author-year citation ('Gentile et al., 2013') is the REFERENCE for a",
    "scale, NOT its name. Never return an author name as the scale_name.",
    "(3) Prefer instruments the authors ADMINISTERED TO PARTICIPANTS in this",
    "study. When it is unclear whether an instrument was administered here or",
    "only cited from prior work, INCLUDE it and mark confidence 'low'. Recall",
    "matters more than precision: it is better to list a scale that turns out not",
    "to have been administered than to miss one that was.",
    "(4) Use 'administered' to record whether the text shows the authors gave this",
    "instrument to their own participants: 'yes', 'unclear', or 'no'.")

  resp <- tryCatch(
    llm(text = data.frame(text = paste("-", sents, collapse = "\n")),
        text_col = "text", system_prompt = prompt, type = type_spec,
        model = model, params = params,
        phase = "Identifying scales in the manuscript"),
    error = function(e) NULL)
  resp <- .strip_llm_wrapper(resp, "scales")
  if (is.null(resp) || !nrow(resp) || !"scale_name" %in% names(resp)) return(NULL)

  keep <- c("scale_name", "acronym", "n_items", "administered", "confidence")
  resp <- resp[, intersect(keep, names(resp)), drop = FALSE]
  resp$scale_name <- trimws(as.character(resp$scale_name))
  resp <- resp[nzchar(resp$scale_name), , drop = FALSE]
  resp <- resp[!duplicated(tolower(resp$scale_name)), , drop = FALSE]
  if (!nrow(resp)) return(NULL)
  resp
}

# Build the "#### Scales in the manuscript" report section from text-detected
# instruments. `matched` = scale names already accounted for in the data (from
# labels_df), so a scale whose items ARE shared is not warned about; pass
# character(0) when there is no data at all, and every detected scale is
# reported. Returns character(0) when the LLM named no instruments.
.scale_text_report <- function(text_scales, matched = character(0)) {
  if (is.null(text_scales) || !nrow(text_scales)) return(character(0))
  # Trust the LLM's judgement of what is an instrument: do NOT re-filter its
  # output on capitalisation. Scale names are not always capitalised ("the grit
  # scale"), and the model was asked to return lower-case instruments too, so a
  # capitalisation gate here would silently discard exactly those.
  # A field's value, or "" when missing: nzchar(NA) is TRUE, so an NA name,
  # acronym or item count was printed as "NA" / "NA items" (U93).
  val <- function(x) {
    x <- trimws(x %||% "")
    if (!length(x) || is.na(x)) "" else x
  }
  ts <- text_scales[vapply(text_scales$scale_name, \(x) nzchar(val(x)), logical(1)), ,
                    drop = FALSE]
  if (!nrow(ts)) return(character(0))

  # Drop instruments already identified in the shared data: same name, or the
  # detected acronym matches a matched scale name (BFI/NPI vs the data's BIG/NARC
  # column prefixes, which .scales_to_osd() names in full).
  if (length(matched)) {
    m <- tolower(matched)
    hit <- tolower(ts$scale_name) %in% m |
      vapply(seq_len(nrow(ts)), function(i) {
        # matched literally, as a whole word: unescaped, "C++" or "(X" was an
        # invalid pattern and stopped the module (U93)
        a <- tolower(val(ts$acronym[i]))
        nzchar(a) && any(grepl(paste0("(?<![[:alnum:]_])", .regex_escape(a),
                                      "(?![[:alnum:]_])"), m, perl = TRUE))
      }, logical(1))
    ts <- ts[!hit, , drop = FALSE]
  }
  if (!nrow(ts)) return(character(0))

  lines <- vapply(seq_len(nrow(ts)), function(i) {
    bits <- c(
      if (nzchar(val(ts$acronym[i]))) val(ts$acronym[i]),
      if (nzchar(val(ts$n_items[i]))) paste0(val(ts$n_items[i]), " items"),
      if (identical(tolower(val(ts$administered[i])), "unclear"))
        "possibly not administered here")
    sprintf("- **%s**%s", ts$scale_name[i],
            if (length(bits)) paste0(" (", paste(bits, collapse = "; "), ")") else "")
  }, character(1))

  c("#### Scales in the manuscript",
    sprintf(paste0(
      "The manuscript describes %d instrument%s whose item-level data we could ",
      "not find. De-identified item-level responses are far more valuable to ",
      "share than total scores: they let others check the scoring, the ",
      "reverse-coding, and the reliability, and let the items be reused. ",
      "Consider sharing the raw item responses for:"),
      nrow(ts), plural(nrow(ts))),
    lines,
    paste0("(Detected from the manuscript text; an instrument mentioned only in ",
           "passing may be listed here in error.)"))
}

# ONE-CALL LLM matcher: given every prefix group in a file (with column counts,
# max item numbers, and item wording) plus every paper sentence that mentions
# those abbreviations, ask the model to name each group's instrument FROM THE
# TEXT. The scale dictionary is offered only as a hint. A group the text does not
# name is returned with an empty scale (kept, unnamed). Returns a data.frame
# (source_file, prefix, columns list-col, scale, scale_full, confidence,
# scale_source, n_columns, max_item), one row per group, or NULL.
.identify_scales_prefix_llm <- function(previews, labels_df, paper, model, params,
                                        max_calls = 40L) {
  if (is.null(previews) || !length(previews)) return(NULL)
  dict <- .scale_dictionary()
  lbl_key <- if (all(c("source_file","column_name") %in% names(labels_df)))
    paste(labels_df$source_file, labels_df$column_name, sep = "\x01") else character(0)
  # file -> owning paper_id, so .scale_paper_context() below searches only
  # THAT paper's text -- without this, passing the whole (possibly multi-paper)
  # `paper` argument through pools every paper's sentences together, so a
  # scale abbreviation in one paper could get "confirmed" by another paper's
  # unrelated prose describing a different instrument.
  file_paper_id <- if ("paper_id" %in% names(labels_df))
    stats::setNames(labels_df$paper_id, labels_df$source_file) else
    stats::setNames(character(0), character(0))
  paper_for_file <- function(file) {
    pid <- unname(file_paper_id[file])
    if (is.na(pid) || !.is_paper_list(paper)) return(paper)
    paper[[pid]] %||% paper
  }
  wording_of <- function(file, cols) {
    if (!length(lbl_key)) return(character(0))
    i <- match(paste(file, cols, sep = "\x01"), lbl_key)
    i <- i[!is.na(i)]
    if (!length(i)) return(character(0))
    w <- c(labels_df$label[i],
           if ("question" %in% names(labels_df)) labels_df$question[i])
    unique(w[!is.na(w) & nzchar(w)])
  }

  type_spec <- ellmer::type_object(
    scales = ellmer::type_array(ellmer::type_object(
      prefix     = ellmer::type_string("The column-name abbreviation, exactly as given."),
      scale_name = ellmer::type_string(
        "The instrument this abbreviation stands for, named or clearly described in the provided sentences (e.g. 'Breakup Distress Scale'). Empty if the text does not identify it."),
      confidence = ellmer::type_string("high, medium, or low."))))
  prompt <- paste(
    "A dataset's columns are grouped by a leading abbreviation; each group is",
    "likely one questionnaire/scale. You are given, for each group, its",
    "abbreviation, how many columns it has, the highest item number, and (if any)",
    "the item wording; plus sentences from the paper (some mention the group's",
    "abbreviation, others describe an instrument), and an optional list of known",
    "instruments. For EACH group, give the instrument the abbreviation stands",
    "for, taken from the paper sentences.",
    "GUIDANCE:",
    "(1) A scale/questionnaire/test is almost always referred to by a proper name",
    "in Capitalised Words, e.g. 'Anthropomorphism Questionnaire', 'Teleological",
    "Beliefs Scale', 'Centrality of Religiosity Scale' \u2014 often defined once as",
    "'Full Name of Scale (ABBR)'. Return that Capitalised name, not a lowercase",
    "paraphrase.",
    "(2) An author-year citation like 'Neave et al., 2015' or 'Huber & Huber,",
    "2012' is the REFERENCE for a scale, NOT the scale's name. Never return an",
    "author name as the scale_name.",
    "(3) Use the counts to match: a group's column count (and highest item",
    "number) should line up with a count stated in the text (e.g. 'the AQ",
    "contains 20 items', or 'the scale has 98 statements across six categories of",
    "14, 14, 25, 10, 25, and 10'). Prefer the instrument whose stated size matches",
    "the group's size, even if the abbreviation differs from the column prefix.",
    "(4) If the text does not identify the group, return an empty scale_name for",
    "it \u2014 do NOT guess and do NOT force a known instrument. Return one entry per",
    "group.")

  out <- list(); model_used <- NA_character_; n_calls <- 0L
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) == 0) next
    sga <- .scale_group_args(df, file, labels_df)
    groups <- .scale_prefix_groups(df, scale_group = sga$scale_group,
                                   qualtrics = sga$qualtrics)
    if (length(groups) == 0) next

    # Sentences to give the model: (a) those mentioning this file's abbreviations,
    # PLUS (b) sentences that describe an instrument by name (Capitalised name /
    # acronym near a scale-signalling word). (b) is essential when the column
    # prefix differs from the manuscript's abbreviation (e.g. "Response.*" columns
    # described as the "Teleological Beliefs Scale") — otherwise that description
    # is never retrieved. Pooled and de-duplicated; prefix sentences come first.
    # this file's own paper: `paper` is a list for a paper list, so no
    # sentences were sent at all (U91)
    prefixes <- vapply(groups, function(g) g$display, character(1))
    p <- paper_for_file(file)
    sents <- if (.is_paper(p))
      unique(c(.scale_prefix_sentences(p, prefixes),
               .scale_description_sentences(p))) else character(0)

    # Dictionary hints: known instruments whose acronym equals a group prefix.
    hint_rows <- dict[toupper(gsub("[^A-Za-z0-9]","",dict$acronym)) %in%
                        toupper(prefixes) & nzchar(dict$acronym), , drop = FALSE]
    hints <- if (nrow(hint_rows))
      paste(sprintf("%s = %s", hint_rows$acronym, hint_rows$name), collapse = "; ") else ""

    # Build the group listing sent to the model.
    grp_txt <- vapply(names(groups), function(g) {
      gg <- groups[[g]]
      wd <- wording_of(file, gg$columns)
      sprintf("- %s: %d columns, highest item number %s%s",
              gg$display, gg$n_columns,
              if (is.na(gg$max_item)) "unknown" else as.character(gg$max_item),
              if (length(wd)) paste0("; item wording: ",
                paste(utils::head(wd, 6), collapse = " | ")) else "")
    }, character(1))

    sents <- utils::head(sents, 60L)   # cap the pooled evidence
    text_in <- paste0(
      "Column groups in this data file:\n", paste(grp_txt, collapse = "\n"),
      if (length(sents)) paste0("\n\nSentences from the paper (abbreviation mentions and instrument descriptions):\n",
        paste("-", sents, collapse = "\n")) else "\n\n(No relevant paper sentences found.)",
      if (nzchar(hints)) paste0("\n\nKnown instruments (hints only, confirm from the text): ", hints) else "")

    resp <- NULL
    # BLOCKED: this LLM step does not add enough to run it currently, see
    # .scale_llm_find(); the groups of columns are made as before, without
    # the model's names
    if (.scale_llm_find() && n_calls < max_calls) {
      n_calls <- n_calls + 1L
      resp <- tryCatch(
        llm(text = data.frame(text = text_in), text_col = "text",
            system_prompt = prompt, type = type_spec, model = model,
            params = params, phase = "Matching scales to text"),
        error = function(e) NULL)
      resp <- .strip_llm_wrapper(resp, "scales")
      if (!is.null(resp) && is.na(model_used))
        model_used <- attr(resp, "llm")$model %||% NA_character_
    }

    # Map LLM answers back to groups by prefix; keep EVERY group (named or not).
    named <- stats::setNames(rep(NA_character_, length(groups)), names(groups))
    conf  <- stats::setNames(rep(NA_character_, length(groups)), names(groups))
    if (!is.null(resp) && nrow(resp) && "prefix" %in% names(resp)) {
      rk <- tolower(trimws(as.character(resp$prefix)))
      for (k in names(groups)) {
        j <- which(rk == k)
        if (!length(j)) next
        sn <- trimws(as.character(resp$scale_name[j[1]] %||% ""))
        if (!is.na(sn) && nzchar(sn) &&
            !tolower(sn) %in% c("unknown","unclear","na","none")) {
          named[k] <- sn
          cf <- tolower(trimws(as.character(resp$confidence[j[1]] %||% "medium")))
          conf[k] <- if (cf %in% c("high","medium","low")) cf else "medium"
        }
      }
    }

    for (k in names(groups)) {
      gg <- groups[[k]]
      out[[length(out) + 1L]] <- data.frame(
        source_file = file, prefix = gg$display,
        scale = named[k] %||% NA_character_,
        confidence = conf[k] %||% NA_character_,
        scale_source = if (!is.na(named[k])) "manuscript" else NA_character_,
        n_columns = gg$n_columns, max_item = gg$max_item,
        totals_only = isTRUE(gg$totals_only),
        columns = I(list(gg$columns)), stringsAsFactors = FALSE)
    }
    # no break at the call cap: the call above is capped already, and the
    # break also stopped listing the groups of the remaining files, even with
    # llm_use(FALSE) and max_calls = 0 (U92)
  }

  res <- if (length(out)) do.call(rbind, out) else NULL
  if (!is.null(res)) attr(res, "llm_model") <- model_used
  res
}

# Response scale for a block of columns, letting the CODEBOOK LEAD, in the
# shape of the OpenScales specification (OSD 1.1.0, section C2, "Named
# Response Scales"): `points`, `min`, `max` (= min + points - 1) and
# `labels`, one translation key per point ("likert_1" for the lowest), NULL
# (null in the JSON) for a point without a label.
#   1. If the codebook gives value labels for the block's columns, the range
#      runs from the lowest to the highest code (declared missings left out)
#      and each labelled code gets its label; points without a label are null
#      and only their number is shown (`show_numbers = "labeled_only"`).
#   2. Otherwise the OBSERVED min/max from data_check's column statistics,
#      with every label null (we do not know them).
#   3. If neither gives a whole-number range of at most 13 points, `options`
#      is NULL and the caller writes no `likert_options`; `range` then holds
#      the observed min and max, when known (for a `vas` item).
# Returns list(options, text (label text by key, for the translations),
# source ("codebook" or "observed"), range).
.osd_likert_options <- function(cols, source_file, columns_df, labels_df) {
  key <- function(df) paste(df$source_file, df$column_name, sep = "\x01")
  want <- paste(source_file, cols, sep = "\x01")
  # a range of whole numbers of at most 13 points, as rating scales have
  likert_range <- function(lo, hi) is.finite(lo) && is.finite(hi) && hi > lo &&
    lo == round(lo) && hi == round(hi) && (hi - lo) <= 12
  options_of <- function(lo, hi, labelled = list()) {
    points <- as.integer(hi - lo + 1L)
    labels <- rep(list(NULL), points)
    text <- character(0)
    for (code in names(labelled)) {
      k <- as.integer(code) - lo + 1L
      labels[k] <- list(paste0("likert_", k))
      text[paste0("likert_", k)] <- labelled[[code]]
    }
    opts <- list(points = points, min = lo, max = hi, labels = labels)
    if (length(text) && length(text) < points) opts$show_numbers <- "labeled_only"
    list(options = opts, text = text)
  }

  # 1. Codebook value labels (per column); use the first column that has them,
  #    since a block shares one response scale.
  if (!is.null(labels_df) && nrow(labels_df) > 0 &&
      all(c("source_file", "column_name") %in% names(labels_df)) &&
      "value_labels" %in% names(labels_df)) {
    lk <- key(labels_df)
    for (w in want) {
      i <- match(w, lk)
      if (is.na(i)) next
      vl <- .decode_value_labels(labels_df$value_labels[i])
      if (is.null(vl) || !length(vl)) next
      codes <- suppressWarnings(as.numeric(names(vl)))
      # the missing-value codes, written with reasons ({"99":"Refused"}) or
      # as a bare list (["99"], a codebook's or SPSS's codes without labels)
      miss  <- names(.FAIR_repo_decode_missing(labels_df$missing_values[i] %||% NA_character_))
      if (length(miss)) {
        drop <- names(vl) %in% miss | codes %in% suppressWarnings(as.numeric(miss))
        codes <- codes[!drop]; vl <- vl[!drop]
      }
      keep <- !is.na(codes) & codes == round(codes) & !duplicated(codes)
      codes <- codes[keep]; vl <- vl[keep]
      if (length(codes) >= 2 && likert_range(min(codes), max(codes))) {
        o <- options_of(min(codes), max(codes),
                        stats::setNames(as.list(as.character(vl)), codes))
        return(list(options = o$options, text = o$text, source = "codebook"))
      }
    }
  }

  # 2. Observed statistics from data_check. Use the MEDIAN of each column's min
  #    and max across the block, not the block-wide min/max — a scale block is
  #    often contaminated by a few aggregate columns the authors named with the
  #    same prefix (e.g. a summed neoTotal alongside the 1-5 items). Those totals
  #    have a much wider range and would dominate a min/max/n_unique aggregate
  #    (that is where a bogus "points: 85" came from). The median is robust to a
  #    minority of such columns and reflects the range the bulk of items share.
  #    `points` is the RANGE (max - min + 1), never n_unique (distinct observed
  #    values != response options for a score column).
  range <- NULL
  if (!is.null(columns_df) && nrow(columns_df) > 0 &&
      all(c("source_file", "column_name", "min", "max") %in% names(columns_df))) {
    ck <- key(columns_df)
    idx <- which(ck %in% want)
    if (length(idx)) {
      mn <- suppressWarnings(stats::median(as.numeric(columns_df$min[idx]), na.rm = TRUE))
      mx <- suppressWarnings(stats::median(as.numeric(columns_df$max[idx]), na.rm = TRUE))
      # Only claim a scale when the median range is a small integer-like span
      # (a plausible rating scale). A score-dominated block whose median range
      # is wide emits NOTHING rather than a wrong likert_options.
      if (likert_range(mn, mx)) {
        o <- options_of(mn, mx)
        return(list(options = o$options, text = character(0), source = "observed"))
      }
      if (is.finite(mn) && is.finite(mx) && mx > mn) range <- c(min = mn, max = mx)
    }
  }
  list(options = NULL, text = character(0), source = NULL, range = range)
}

# Express identified scales in the OpenScales OSD JSON structure, as faithfully
# as the available evidence allows — one object per (file, scale-group),
# following the OSD specification 1.1.0 (github.com/stmueller/OpenScales,
# documentation/SPECIFICATION.md; .osd_problems() checks a record against
# its required fields). The response scale lets the codebook lead (see
# .osd_likert_options). Every item has a `text_key` into `translations`,
# under the language code `default` (the spec's code for a language that is
# not known): the item wording from the codebook labels, else the column
# name (listed in `_metacheck$item_text_from_column_name`), and the answer
# labels. metacheck-specific facts (source file, provenance, confidence,
# reliability) live in the top-level `_metacheck` block: the spec lets
# converters add such keys, starting with `_`, and readers ignore them. The
# code is the instrument's OpenScales code when it is a known one, else a
# slug of its name or column prefix.
#
# Every group yields an object, named or not: which groups are scales the
# selection rule decided before (.scale_groups_by_rule()).
.scales_to_osd <- function(scale_groups, columns_df = NULL, labels_df = NULL,
                           dict = .scale_dictionary()) {
  if (is.null(scale_groups) || !nrow(scale_groups)) return(list())

  # Codebook label lookup for translations (id -> item wording).
  lbl_key <- if (!is.null(labels_df) && nrow(labels_df) > 0 &&
                 all(c("source_file", "column_name") %in% names(labels_df)))
    paste(labels_df$source_file, labels_df$column_name, sep = "\x01") else character(0)
  # Non-empty scalar or NA — guards a missing column (NULL) or NA cell, so
  # `if (...)` never sees a zero-length/NA condition.
  ok <- function(x) length(x) == 1L && !is.na(x) && nzchar(x)
  label_of <- function(file, col) {
    if (!length(lbl_key)) return(NA_character_)
    i <- match(paste(file, col, sep = "\x01"), lbl_key)
    if (is.na(i)) return(NA_character_)
    w <- if ("label" %in% names(labels_df)) labels_df$label[i] else NA_character_
    if (ok(w)) return(w)
    if ("question" %in% names(labels_df) && ok(labels_df$question[i]))
      return(labels_df$question[i])
    NA_character_
  }

  # Scale names (across the whole paper) that HAVE a genuine item block — a named
  # group that is NOT totals-only. A totals-only group whose scale name is in this
  # set is the redundant aggregate of items we already exported; one with a name
  # NOT in the set is an orphan total (items not shared) and is flagged with a
  # warning. Matched by scale NAME, so it works across files.
  tot_col <- if ("totals_only" %in% names(scale_groups))
    !is.na(scale_groups$totals_only) & scale_groups$totals_only else
    rep(FALSE, nrow(scale_groups))
  has_items_for <- {
    nm <- scale_groups$scale
    real <- !is.na(nm) & nzchar(nm) & !tot_col
    unique(tolower(nm[real]))
  }

  out <- lapply(seq_len(nrow(scale_groups)), function(i) {
    r <- scale_groups[i, ]
    cols <- r$columns[[1]]
    named <- !is.na(r$scale) && nzchar(r$scale)
    totals_only <- "totals_only" %in% names(r) && isTRUE(r$totals_only)
    # A totals-only block whose scale ALSO has a real item block elsewhere is the
    # redundant aggregate of those items; one without is an orphan total
    # (flagged below).
    redundant_total <- totals_only && named &&
      tolower(r$scale) %in% has_items_for
    # A group without a name is recorded as unnamed, whatever its answers
    # (0/1, -3 to 3, a 1 to 5 scale): which groups are scales the selection
    # rule decided (.scale_groups_by_rule()). Its source was NA, which
    # .osd_code_and_provenance() took for a scale named in the manuscript.
    eff_source  <- if (named) r$scale_source else "unnamed_block"
    cp <- .osd_code_and_provenance(r$scale, r$prefix, eff_source, dict)

    # Item wording -> translations; every item's text_key is its id. An item
    # without wording gets its column name as its text.
    wording <- stats::setNames(vapply(cols, function(c) label_of(r$source_file, c),
                                      character(1)), cols)
    documented <- !is.na(wording) & nzchar(wording)
    translations_en <- as.list(wording[documented])

    lopts <- .osd_likert_options(cols, r$source_file, columns_df, labels_df)
    lik <- lopts$options
    # (an answer label's key must not be the id of an item)
    clash <- intersect(names(lopts$text), cols)
    if (length(clash)) {
      new_key <- function(k) ifelse(k %in% names(lopts$text), paste0("answer_", k), k)
      lik$labels <- lapply(lik$labels, function(k) if (is.null(k)) NULL else new_key(k))
      names(lopts$text) <- new_key(names(lopts$text))
    }
    code <- if (length(cp$ref_code) == 1 && !is.na(cp$ref_code) && nzchar(cp$ref_code))
      cp$ref_code else cp$code

    scale_info <- Filter(Negate(is.null), list(
      name         = if (named) r$scale else "",
      code         = code,
      abbreviation = r$prefix))

    # Reference instrument (OpenScales), when this scale is a known one. Gives
    # the published item text, item count and reverse-keying to compare the
    # shared data against. NULL for manuscript-only / self-generated labels.
    reference <- .scale_reference(cp$ref_code)
    ref_match <- .scale_match_items(wording, reference)

    # The OSD spec (section 3) makes scale_info, likert_options, dimensions,
    # items and scoring ALL required; likert_options may be null when no item
    # uses the likert type, and dimensions/scoring may be empty for an unscored
    # instrument. Emit all five so the file is conformant.
    definition <- list(scale_info = scale_info)
    # `definition$likert_options <- NULL` would DELETE the key rather than set
    # it to null, and the spec requires the key to be present. Single-bracket
    # assignment of list(NULL) keeps it, and jsonlite(null = "null") then
    # writes `"likert_options": null`.
    definition["likert_options"] <- list(lik)

    # The item type: likert with a response scale; else a visual analogue
    # scale (vas) over the observed range; else a short entry. Reverse-keying
    # is NOT written here: the spec declares it via signed weights in
    # `scoring` (see below).
    definition$items <- lapply(seq_along(cols), function(k) {
      it <- list(id = cols[k], type = if (!is.null(lik)) "likert" else
        if (!is.null(lopts$range)) "vas" else "short", text_key = cols[k])
      if (is.null(lik) && !is.null(lopts$range)) {
        it$min <- unname(lopts$range[["min"]]); it$max <- unname(lopts$range[["max"]])
      }
      it
    })
    # the item of the reference instrument each column matched (metacheck's
    # own information, in _metacheck)
    reference_items <- if (!is.null(ref_match)) {
      j <- match(cols, ref_match$column_name)
      m <- !is.na(j) & !is.na(ref_match$ref_item_id[j])
      if (any(m)) stats::setNames(as.list(unname(ref_match$ref_item_id[j[m]])), cols[m])
    }

    # ── dimensions + scoring (spec sections 7 and 9) ─────────────────────────
    # Reverse-keying belongs here, as a signed coding map: 1 = forward,
    # -1 = reverse. This is the spec's authoritative form and the only one a
    # conformant runner acts on. It also defines what reverse MEANS
    # numerically: contribution = likert_options.min + likert_options.max -
    # response, which is why an emitted -1 is only meaningful alongside the
    # likert_options we write above.
    #
    # Only items whose wording matched the reference instrument can be coded,
    # because only those have a known direction. When nothing matched there is
    # no defensible scoring block, so both dimensions and scoring are emitted
    # EMPTY (an empty array / object, which the spec explicitly permits) rather
    # than guessing that every item is forward-coded.
    coding <- NULL
    if (!is.null(ref_match)) {
      m <- ref_match[!is.na(ref_match$ref_reverse), , drop = FALSE]
      if (nrow(m))
        coding <- stats::setNames(
          as.list(ifelse(m$ref_reverse, -1L, 1L)), m$column_name)
    }

    if (!is.null(coding) && length(coding)) {
      dim_id <- .osd_safe_code(if (named) r$scale else r$prefix)
      dim_id <- tolower(gsub("-", "_", dim_id))
      definition$dimensions <- list(list(
        id   = dim_id,
        name = if (named) r$scale else r$prefix,
        description = sprintf(
          "Total score over the %d item%s matched to the reference instrument. %d reverse-keyed.",
          length(coding), plural(length(coding)),
          sum(unlist(coding) == -1L))))
      definition$scoring <- stats::setNames(list(list(
        method = "sum_coded",
        items  = coding,
        description = paste("Reverse-coding taken from the reference",
                            "instrument's published scoring, not inferred",
                            "from the data."))), dim_id)
    } else {
      # Spec: dimensions may be an empty array, scoring an empty object.
      definition$dimensions <- list()
      definition$scoring    <- stats::setNames(list(), character(0))
    }
    # A totals-only block with NO item block anywhere: an orphan aggregate score.
    # We still record it (it names a scale that was clearly measured), but flag it
    # as total-only and warn that the items were not found.
    orphan_total <- totals_only && !redundant_total
    total_note <- if (orphan_total)
      paste("Detected as the total/average score for this scale, but no",
            "item-level columns were found. The individual items may not be",
            "shared, or are labelled differently. Consider sharing item-level",
            "data or labelling items clearly so the scale can be verified.") else NULL

    # Link to the published instrument, when there is one. `items_matched` is
    # how many of THIS block's columns were identified in the reference by their
    # wording; when it is short of the reference's `n_items`, the scale looks
    # incompletely shared (or the items are worded differently) — recorded, not
    # silently reconciled. Observed data is never overwritten by the registry.
    ref_block <- if (!is.null(reference)) {
      n_matched <- if (is.null(ref_match)) 0L else sum(!is.na(ref_match$ref_item_id))
      rm_meta <- reference$meta
      # Reliabilities are per-subscale; report the range rather than a single
      # number, since most instruments here have several dimensions.
      alphas <- if (!is.null(reference$scoring)) reference$scoring$alpha else NULL
      alphas <- alphas[!is.na(alphas)]
      Filter(Negate(is.null), list(
        registry      = "OpenScales",
        code          = rm_meta$code,
        name          = rm_meta$name,
        license       = if (nzchar(rm_meta$license)) rm_meta$license else NULL,
        citation      = if (nzchar(rm_meta$citation)) rm_meta$citation else NULL,
        url           = if (nzchar(rm_meta$url)) rm_meta$url else NULL,
        n_items       = rm_meta$n_items,
        n_reverse     = rm_meta$n_reverse,
        items_matched = n_matched,
        alpha_range   = if (length(alphas))
          list(min = min(alphas), max = max(alphas)) else NULL,
        note = if (n_matched > 0L && n_matched < rm_meta$n_items)
          sprintf(paste("Matched %d of the reference instrument's %d items by",
                        "wording. The remaining items may not be shared, or may",
                        "be worded differently in this codebook."),
                  n_matched, rm_meta$n_items)
        else if (n_matched == 0L)
          paste("The scale NAME matches a known instrument, but no item wording",
                "could be matched to it \u2014 the codebook may not record item text,",
                "or this may be a different version of the instrument.")
        else NULL))
    } else NULL

    # metacheck provenance extension (kept out of the spec's objects, as the
    # top-level `_metacheck`). source_files is always a list: one entry now,
    # extended when the same scale is found in other data files (see
    # .osd_dedup_by_source).
    mc <- Filter(Negate(is.null), list(
      scale_source    = cp$source,
      provenance      = cp$provenance,
      confidence      = if (!is.na(r$confidence)) r$confidence else NULL,
      kind            = if (orphan_total) "scale_total_only" else NULL,
      # answers scored correct (1) or incorrect (0), a test rather than ratings
      # (.scale_items_scored_correct())
      item_scoring    = if (.scale_items_scored_correct(cols, r$source_file, columns_df, labels_df))
        "correct_incorrect",
      note            = total_note,
      reference       = ref_block,
      source_files    = as.list(r$source_file),
      n_columns       = r$n_columns,
      declared_length = if (!is.na(r$max_item)) r$max_item else NULL,
      # what the scripts and stored score columns say about these columns
      # (.scale_groups_add_evidence())
      evidence        = if ("evidence" %in% names(r) && length(r$evidence[[1]]))
        r$evidence[[1]],
      # the selection rule's probability that the columns are a scale, and
      # the sources that proposed them (.scale_groups_by_rule())
      rule_p          = if ("rule_p" %in% names(r) && !is.na(r$rule_p)) r$rule_p,
      rule_sources    = if ("rule_sources" %in% names(r) && !is.na(r$rule_sources) &&
                            nzchar(r$rule_sources)) r$rule_sources,
      # where the response scale came from: the codebook or the data
      response_source = lopts$source,
      reference_items = reference_items,
      item_text_from_column_name = if (!all(documented)) as.list(cols[!documented])))

    text <- c(as.list(stats::setNames(cols, cols)), translations_en, as.list(lopts$text))
    text <- text[!duplicated(names(text), fromLast = TRUE)]
    osd <- list(osd_version = "1.1.0", definition = definition,
                translations = list(default = text))
    osd[["_metacheck"]] <- mc
    attr(osd, "code")  <- code
    attr(osd, "orphan_total") <- orphan_total
    attr(osd, "scale") <- if (named) r$scale else NA_character_
    # Identity for cross-file de-duplication: the same instrument administered in
    # several data files repeats the same columns (FightN155.csv, FightN127.csv).
    # Key on scale name (or code) + the exact item set, so "same scale, different
    # file" collapses to one definition while "same name, different items" stays
    # separate.
    attr(osd, "dedup_key") <- paste(tolower(code),
                                     paste(sort(cols), collapse = "\x01"),
                                     sep = "\x02")
    osd
  })

  .osd_dedup_by_source(Filter(Negate(is.null), out))
}

# Collapse OSD objects that describe the SAME scale seen in multiple source files
# (identical dedup_key) into a single definition, recording every file it appears
# in under _metacheck$source_files. The first occurrence is kept; later
# duplicates only contribute their source file(s). Non-duplicate scales pass
# through unchanged (source_files stays length 1).
.osd_dedup_by_source <- function(osds) {
  if (!length(osds)) return(osds)
  keys <- vapply(osds, function(o) attr(o, "dedup_key") %||% "", character(1))
  kept <- list(); seen <- list()   # key -> index into kept
  for (i in seq_along(osds)) {
    o <- osds[[i]]; k <- keys[[i]]
    if (nzchar(k) && !is.null(seen[[k]])) {
      j <- seen[[k]]
      mc <- kept[[j]][["_metacheck"]]
      mc$source_files <- as.list(unique(c(unlist(mc$source_files),
                                          unlist(o[["_metacheck"]]$source_files))))
      kept[[j]][["_metacheck"]] <- mc
      next
    }
    kept[[length(kept) + 1L]] <- o
    if (nzchar(k)) seen[[k]] <- length(kept)
  }
  kept
}

# What in one scale record (an element of .scales_to_osd()) does not meet the
# required parts of the OpenScales specification, OSD 1.1.0
# (github.com/stmueller/OpenScales, documentation/SPECIFICATION.md): the
# bundle's three keys, other top-level keys only when they start with "_";
# scale_info's name and code; every item's id (unique), type and text_key;
# every translation key an item or answer label uses present in each
# language; likert_options' points, min, max (= min + points - 1) and one
# label (a key or null) per point; scoring as an object whose blocks have a
# known method; each dimension's id and name, the id a key of scoring.
# Returns a character vector of problems, empty when there are none.
.osd_problems <- function(osd) {
  out <- character(0)
  bad <- function(...) out <<- c(out, paste0(...))
  str1 <- function(x) is.character(x) && length(x) == 1 && !is.na(x)
  if (!is.list(osd)) return("the record is not a list")
  if (!str1(osd$osd_version)) bad("osd_version is not a string")
  other <- setdiff(names(osd), c("osd_version", "definition", "translations"))
  if (length(other <- other[!startsWith(other, "_")]))
    bad("top-level keys that do not start with _: ", paste(other, collapse = ", "))
  d <- osd$definition
  if (!is.list(d)) return(c(out, "definition is missing"))
  tr <- osd$translations
  if (!is.list(tr) || !length(tr) || is.null(names(tr)))
    bad("translations is missing or not keyed by language")
  si <- d$scale_info
  if (!str1(si$name)) bad("scale_info$name is not a string")
  if (!str1(si$code) || !nzchar(si$code)) bad("scale_info$code is missing")
  types <- c("inst", "section", "likert", "vas", "grid", "multi", "multicheck", "short", "long")
  items <- d$items
  if (!is.list(items) || !length(items)) bad("there are no items")
  keys <- character(0)
  for (it in items) {
    if (!str1(it$id)) bad("an item without an id")
    if (!str1(it$type) || !it$type %in% types) bad("item ", it$id, ": type is missing or unknown")
    if (!identical(it$type, "section")) {
      if (!str1(it$text_key)) bad("item ", it$id, ": text_key is missing") else keys <- c(keys, it$text_key)
    }
  }
  ids <- vapply(items, function(it) if (str1(it$id)) it$id else "", "")
  if (anyDuplicated(ids)) bad("item ids are not unique")
  lo <- d$likert_options
  if (!is.null(lo)) {
    whole <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x == round(x)
    if (!whole(lo$points) || !whole(lo$min) || !whole(lo$max)) {
      bad("likert_options: points, min and max must be whole numbers")
    } else if (lo$max != lo$min + lo$points - 1) {
      bad("likert_options: max is not min + points - 1")
    }
    if (!is.list(lo$labels) || length(lo$labels) != (lo$points %||% -1))
      bad("likert_options: labels must have one entry per point")
    lab <- unlist(Filter(Negate(is.null), lo$labels %||% list()))
    if (!all(vapply(lo$labels %||% list(), function(x) is.null(x) || str1(x), TRUE)))
      bad("likert_options: a label is neither a key nor null")
    keys <- c(keys, lab)
  } else if (any(vapply(items, function(it) identical(it$type, "likert") && is.null(it$likert_points), TRUE))) {
    bad("likert items without likert_options")
  }
  for (lang in names(tr)) {
    miss <- setdiff(keys, names(tr[[lang]]))
    if (length(miss)) bad("translations$", lang, " lacks the keys ", paste(miss, collapse = ", "))
  }
  sc <- d$scoring
  if (!is.list(sc) || (length(sc) && is.null(names(sc)))) bad("scoring is not an object")
  methods <- c("mean_coded", "sum_coded", "sd", "weighted_sum", "weighted_mean",
               "sum_correct", "max", "min")
  for (k in names(sc)) if (!str1(sc[[k]]$method) || !sc[[k]]$method %in% methods)
    bad("scoring$", k, ": method is missing or unknown")
  for (dm in d$dimensions %||% list()) {
    if (!str1(dm$id) || !str1(dm$name)) bad("a dimension without id or name")
    else if (!dm$id %in% names(sc)) bad("dimension ", dm$id, " has no scoring block")
  }
  out
}

# Add the reliability of each scale's items (.scale_reliability()) to its
# OpenScales record, as _metacheck$reliability, computed in the
# first data file the scale was found in (`file`), and, for a scale found in
# more than one data file, as _metacheck$reliability_by_file: the
# reliability in each of them, by file (each data file has its own
# respondents). Values are rounded to 3 decimals. A record whose files or
# items are not in `previews` is left as is.
.osd_add_reliability <- function(osds, previews) {
  if (!length(osds) || !length(previews)) return(osds)
  lapply(osds, function(o) {
    ids <- vapply(o$definition$items %||% list(), function(it) it$id %||% "", character(1))
    files <- unlist(o[["_metacheck"]]$source_files)
    files <- unique(files[files %in% names(previews)])
    if (!length(files) || length(ids) < 2) return(o)
    by_file <- Filter(Negate(is.null), stats::setNames(lapply(files, function(f)
      .osd_reliability_in(previews[[f]], ids, f)), files))
    if (!length(by_file)) return(o)
    o[["_metacheck"]]$reliability <- by_file[[1]]
    if (length(by_file) > 1) o[["_metacheck"]]$reliability_by_file <- by_file
    o
  })
}

# The reliability of the items `ids` in the data frame `df` of data file `f`
# (see .osd_add_reliability()), or NULL when fewer than 2 items are in it.
.osd_reliability_in <- function(df, ids, f) {
  r3 <- function(x) if (is.null(x)) NULL else round(x, 3)
  ids <- ids[ids %in% names(df)]
  if (length(ids) < 2) return(NULL)
  one <- function(cols) {
    rel <- .scale_reliability(df[, cols, drop = FALSE])
    Filter(Negate(is.null), list(
      n_items = rel$n_items, n_complete = rel$n_complete,
      alpha = r3(rel$alpha), alpha_standardized = r3(rel$alpha_standardized),
      omega_total = r3(rel$omega_total), mean_r = r3(rel$mean_r),
      alpha_as_stored = r3(rel$alpha_as_stored),
      reversed = if (length(rel$reversed)) as.list(rel$reversed),
      item_rest_r = if (length(rel$item_rest_r)) as.list(r3(rel$item_rest_r)),
      dropped = if (length(rel$dropped)) as.list(rel$dropped),
      note = rel$note))
  }
  rel <- one(ids)
  # items that no respondent answered all of can be parallel versions of
  # the scale, each answered by other respondents (.scale_versions()):
  # then the reliability is given for each version
  vers <- if (rel$n_complete < 10L) .scale_versions(df[, ids, drop = FALSE])
  if (length(vers)) {
    rel$note <- sprintf(paste("the items are in %d parallel versions, each",
                              "answered by other respondents; reliability",
                              "is given for each version"), length(vers))
    rel$versions <- lapply(vers, function(v) c(list(items = as.list(v)), one(v)))
  }
  c(list(file = f), rel)
}

# Removes the groups of columns that are not scales, judged from their
# answers (.scale_reliability()): a group with fewer than `min_rows` rows in
# which every item has a value, unless its items are parallel versions
# answered by different respondents (.scale_versions()); and a group whose
# items barely go together, Cronbach's alpha below `min_alpha` after
# reverse-worded items are reversed. On 50 labelled data files, 23 of 28
# groups without complete rows were not scales, and the other 5 were
# parallel versions or ratings by 100 raters; an alpha below .3 marked 4
# groups that were not scales and no scale.
#
# A group named from the paper or the codebook is kept whatever its answers
# say: scale_source "manuscript", "task_matched", or "matched" with high
# confidence (a name the dictionary found confirmed in the text). A name
# the language model made up from the items is not such evidence.
#
# Returns `scale_groups` without the removed groups, with the attribute
# "dropped": a data frame of the removed groups (source_file, prefix,
# scale, columns, n_complete, alpha, reason).
.scale_groups_filter <- function(scale_groups, previews, min_rows = 10L,
                                 min_alpha = 0.3) {
  none <- data.frame(source_file = character(), prefix = character(),
                     scale = character(), columns = I(list()),
                     n_complete = integer(), alpha = numeric(),
                     reason = character())
  if (is.null(scale_groups) || !nrow(scale_groups)) {
    if (!is.null(scale_groups)) attr(scale_groups, "dropped") <- none
    return(scale_groups)
  }
  src <- scale_groups$scale_source %||% rep(NA_character_, nrow(scale_groups))
  conf <- scale_groups$confidence %||% rep(NA_character_, nrow(scale_groups))
  named_outside <- src %in% c("manuscript", "task_matched") |
    (src %in% "matched" & conf %in% "high")
  reason <- rep(NA_character_, nrow(scale_groups))
  n_complete <- rep(NA_integer_, nrow(scale_groups))
  alpha <- rep(NA_real_, nrow(scale_groups))
  for (i in seq_len(nrow(scale_groups))) {
    df <- previews[[scale_groups$source_file[i]]]
    if (is.null(df)) next
    cols <- intersect(scale_groups$columns[[i]], names(df))
    if (length(cols) < 2) next
    rel <- .scale_reliability(df[, cols, drop = FALSE], min_rows = min_rows)
    n_complete[i] <- rel$n_complete
    alpha[i] <- rel$alpha
    if (rel$n_complete < min_rows) {
      if (is.null(.scale_versions(df[, cols, drop = FALSE], min_rows = min_rows)))
        reason[i] <- sprintf("fewer than %d rows with a value for every item", min_rows)
    } else if (is.na(rel$alpha)) {
      reason[i] <- "fewer than two items that vary"
    } else if (rel$alpha < min_alpha) {
      reason[i] <- sprintf("Cronbach's alpha %.2f, below %.2f", rel$alpha, min_alpha)
    }
  }
  drop <- !is.na(reason) & !named_outside
  out <- scale_groups[!drop, , drop = FALSE]
  for (a in setdiff(names(attributes(scale_groups)), c("names", "row.names", "class")))
    attr(out, a) <- attr(scale_groups, a)
  attr(out, "dropped") <- if (any(drop)) data.frame(
    source_file = scale_groups$source_file[drop], prefix = scale_groups$prefix[drop],
    scale = scale_groups$scale[drop], columns = I(scale_groups$columns[drop]),
    n_complete = n_complete[drop], alpha = alpha[drop], reason = reason[drop]) else none
  out
}

# LLM self-generated scale labels. For scale-like blocks that matched NO known
# instrument (still unnamed in labels_df), generate a short CONSTRUCT label from
# the evidence — the codebook item wording of the block's columns and paper
# sentences that mention the block's variables. This is a distinct category from
# a dictionary match: scale_source = "self_generated". It is GROUNDED — the model
# is told to use only the provided text and to return nothing when the text does
# not describe what the items measure, so it never invents a construct from bare
# column names. Only runs with an LLM. Returns (source_file, column_name, scale,
# confidence, scale_source), or an empty frame; NULL is treated as empty.
.identify_scales_selfgen <- function(previews, labels_df, paper, model, params,
                                     columns_df = NULL, text_scales = NULL,
                                     max_calls = 40L) {
  empty <- data.frame(source_file = character(), column_name = character(),
                      scale = character(), confidence = character(),
                      scale_source = character())
  if (is.null(previews) || !length(previews)) return(empty)

  named_key <- if (all(c("source_file","column_name","scale") %in% names(labels_df)))
    paste(labels_df$source_file, labels_df$column_name,
          sep = "\x01")[!is.na(labels_df$scale) & nzchar(labels_df$scale %||% "")] else
    character(0)
  lbl_key <- paste(labels_df$source_file, labels_df$column_name, sep = "\x01")
  wording_of <- function(file, cols) {
    i <- match(paste(file, cols, sep = "\x01"), lbl_key)
    i <- i[!is.na(i)]
    if (!length(i)) return(character(0))
    w <- c(labels_df$label[i],
           if ("question" %in% names(labels_df)) labels_df$question[i])
    w[!is.na(w) & nzchar(w)]
  }
  # Per-file, not once: on a paperlist run `paper` is never a single
  # scivrs_paper object, so a bare .is_paper(paper) check here would always be
  # FALSE (silently skipping manuscript-text context for every corpus run),
  # and passing the whole paperlist through to .scale_paper_context() would
  # pool every paper's sentences together for whichever file is currently
  # being processed.
  file_paper_id <- if ("paper_id" %in% names(labels_df))
    stats::setNames(labels_df$paper_id, labels_df$source_file) else
    stats::setNames(character(0), character(0))
  paper_for_file <- function(file) {
    pid <- unname(file_paper_id[file])
    if (is.na(pid) || !.is_paper_list(paper)) return(paper)
    paper[[pid]] %||% paper
  }
  have_paper_for <- function(file) {
    p <- paper_for_file(file)
    .is_paper(p) && !is.null(p$text) && nrow(p$text) > 0
  }

  type_spec <- ellmer::type_object(
    construct = ellmer::type_string(
      "Short construct label for what these items measure (e.g. 'Institutional Trust', 'Environmental Concern'), or empty if the text does not say."),
    confidence = ellmer::type_string("high, medium, or low."))
  prompt <- paste(
    "You are given ONE block of survey/rating items from a dataset: their column",
    "names (which often contain meaningful words), any documented item wording,",
    "and (optionally) sentences from the paper that mention these variables. The",
    "block does NOT match a known published instrument. Give a short, natural",
    "CONSTRUCT LABEL for what the block measures (e.g. 'Positive trait ratings',",
    "'Environmental Concern'). Base it on the provided evidence \u2014 you MAY use",
    "meaningful words in the column names (including non-English words, e.g.",
    "Spanish 'buena'=good, 'mala'=bad) together with the wording and sentences.",
    "Only return an empty construct if the column names are opaque codes with no",
    "interpretable words AND there is no wording or paper text. Never invent a",
    "published scale name; describe the construct in plain words.")

  # Candidate blocks per file: the strict Likert blocks PLUS rating-like prefix
  # groups (0-100 sliders etc.) the Likert detector misses. Each entry is the
  # block's column names; deduplicated by the column set so a block found by both
  # detectors is asked about once.
  candidate_blocks <- function(df, file) {
    blocks <- lapply(.detect_scale_blocks(df), function(ci) names(df)[ci])
    sga <- .scale_group_args(df, file, labels_df)
    for (g in .scale_prefix_groups(df, scale_group = sga$scale_group,
                                   qualtrics = sga$qualtrics)) {
      if (.scale_block_is_ratinglike(g$columns, file, columns_df))
        blocks[[length(blocks) + 1L]] <- g$columns
    }
    unique(blocks)
  }

  out <- list(); model_used <- NA_character_; n_calls <- 0L
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) < .scale_min_items) next
    for (nms in candidate_blocks(df, file)) {
      keys <- paste(file, nms, sep = "\x01")
      if (any(keys %in% named_key)) next          # already named — skip
      wording <- wording_of(file, nms)
      ctx <- if (have_paper_for(file))
        .scale_paper_context(paper_for_file(file), .scale_name_prefix(nms[[1]]), wording) else
        character(0)
      # Descriptive words in the column names themselves (letters-only tokens of
      # >= 3 chars, minus a stray item-index token). A block whose names carry
      # real words CAN be labelled from them; a block of opaque codes cannot.
      name_tokens <- unique(unlist(strsplit(tolower(nms), "[^a-z]+")))
      name_tokens <- name_tokens[nchar(name_tokens) >= 3L]
      # Need SOME evidence: wording, paper context, or interpretable name tokens.
      if (length(wording) == 0 && length(ctx) == 0 && length(name_tokens) == 0)
        next
      # A tokens-only identification is inherently weaker; cap its confidence.
      tokens_only <- length(wording) == 0 && length(ctx) == 0
      if (n_calls >= max_calls) break
      n_calls <- n_calls + 1L

      text_in <- paste0(
        "Column names:\n", paste("-", nms, collapse = "\n"),
        "\n\nItem wording:\n",
        if (length(wording)) paste("-", wording, collapse = "\n") else "(none documented)",
        if (length(ctx)) paste0(
          "\n\nRelevant paper sentences:\n", paste("-", ctx, collapse = "\n")) else "")
      resp <- tryCatch(
        llm(text = data.frame(text = text_in), text_col = "text",
            system_prompt = prompt, type = type_spec, model = model,
            params = params, phase = "Labelling scales"),
        error = function(e) NULL)
      if (is.null(resp) || nrow(resp) == 0 || !"construct" %in% names(resp)) next
      if (is.na(model_used)) model_used <- attr(resp, "llm")$model %||% NA_character_
      construct <- trimws(as.character(resp$construct[[1]] %||% ""))
      if (is.na(construct) || !nzchar(construct) ||
          tolower(construct) %in% c("unknown","unclear","na","none")) next
      conf <- tolower(trimws(as.character(resp$confidence[[1]] %||% "medium")))
      if (!conf %in% c("high","medium","low")) conf <- "medium"
      if (tokens_only) conf <- "low"
      out[[length(out) + 1L]] <- data.frame(
        source_file = file, column_name = nms,
        scale = construct, confidence = conf, scale_source = "self_generated")
    }
    if (n_calls >= max_calls) break
  }
  res <- if (length(out)) dplyr::bind_rows(out) else empty
  res <- .selfgen_merge_synonyms(res)
  attr(res, "llm_model") <- model_used
  res
}

# Collapse SYNONYMOUS self-generated labels WITHIN a file. When one underlying
# construct is exported as several stem-families (or the LLM, asked once per
# block, returns near-identical wording — "Emotion Recognition",
# "Emotion Recognition Empathic Accuracy", "Emotion Identification"), the paper
# ends up with dozens of almost-duplicate .osd files for what is really one
# task. This pass merges such rows so one construct becomes one scale.
#
# The merge rule is deliberately CONSERVATIVE — it only unites two labels when
# one's word set is a SUBSET of (or equal to) the other's, after dropping
# stopwords. So "emotion recognition" folds into "emotion recognition empathic
# accuracy" (subset), but "relationship satisfaction" and "emotion recognition"
# stay separate (disjoint word sets). Fuzzy/partial-overlap matching is avoided
# on purpose: over-merging would silently fuse genuinely different scales, a
# worse error than leaving two near-duplicates. The winning label is the SHORTER
# one (the more general construct name), and every merged block's columns keep
# their rows, only their `scale` value is rewritten to the winner.
.selfgen_merge_synonyms <- function(res) {
  if (is.null(res) || !nrow(res) || !"scale" %in% names(res)) return(res)
  stop_words <- c("scale","score","scores","ratings","rating","assessment",
                  "task","level","levels","during","the","of","a","an","and",
                  "or","for","to","in","on","data","metrics","measure")
  toks <- function(s) {
    # lower-cased first: "Emotion Recognition" became "motion ecognition" (U92)
    t <- unique(strsplit(gsub("[^a-z ]+", " ", tolower(s)), "\\s+")[[1]])
    t <- t[nchar(t) > 0 & !t %in% stop_words]
    t
  }
  for (f in unique(res$source_file)) {
    idx <- which(res$source_file == f)
    if (length(idx) < 2L) next
    names_f <- unique(res$scale[idx])
    if (length(names_f) < 2L) next
    tk <- lapply(names_f, toks)
    # Order candidates by token-set size so shorter (more general) names win and
    # absorb their supersets. canon maps each name -> the label it collapses to.
    ord   <- order(vapply(tk, length, integer(1)))
    canon <- stats::setNames(names_f, names_f)
    for (a in ord) {
      for (b in ord) {
        if (a == b) next
        # b is a superset of a (a's words all appear in b) -> b collapses to a's
        # canonical label. Skip empty token sets (opaque names) — never merge on
        # "no evidence".
        if (length(tk[[a]]) && all(tk[[a]] %in% tk[[b]]))
          canon[[names_f[b]]] <- canon[[names_f[a]]]
      }
    }
    res$scale[idx] <- unname(canon[res$scale[idx]])
  }
  res
}

# The tables without the columns data_check found to be derived from other
# columns: recoded copies (`copy_of`) and scores of item blocks (`score_of`),
# see .table_relations(). Tables are matched to data_check's rows by their
# key (source_file), the name previews are stored under.
.drop_derived_columns <- function(previews, columns_df) {
  if (!length(previews) || !is.data.frame(columns_df) || !nrow(columns_df)) return(previews)
  derived <- rep(FALSE, nrow(columns_df))
  for (f in intersect(c("copy_of", "score_of"), names(columns_df)))
    derived <- derived | (!is.na(columns_df[[f]]) & nzchar(columns_df[[f]]))
  if (!any(derived)) return(previews)
  drop <- split(columns_df$column_name[derived], columns_df$source_file[derived])
  for (f in intersect(names(drop), names(previews))) {
    df <- previews[[f]]
    if (!is.data.frame(df)) next
    previews[[f]] <- df[, !names(df) %in% drop[[f]], drop = FALSE]
  }
  previews
}

# Rating answers stored as text with their numbers ("1 (Not at all)",
# "7 = Strongly agree"): data_check orders them by those numbers
# (answer_order "numbers in the answers", .col_answer_order()), but the
# column stays text, so the scale steps, which read numbers, saw no ratings
# (990 columns of 27 PsyArXiv preprints were in no scale for this reason).
# For the scale steps each such column is replaced by the number of each
# answer (.answer_numbers()); neutral answers ("Don't know", "NA") become
# missing. The copy of data_check's table gets the minimum, maximum, mean,
# sd, distinct values and representation of the numbers. A column whose
# answers in the table do not all carry one different number stays as it
# was. Returns list(previews, columns).
.scale_numbers_from_answers <- function(previews, columns_df) {
  out <- list(previews = previews, columns = columns_df)
  if (!length(previews) || !is.data.frame(columns_df) || !nrow(columns_df) ||
      !all(c("answer_order", "source_file", "column_name") %in% names(columns_df)))
    return(out)
  rows <- which(columns_df$answer_order %in% "numbers in the answers")
  set <- function(r, field, v) {
    if (!field %in% names(columns_df)) return()
    columns_df[[field]][r] <<- if (is.character(columns_df[[field]])) as.character(v) else v
  }
  for (r in rows) {
    f <- columns_df$source_file[r]; cn <- columns_df$column_name[r]
    df <- previews[[f]]
    if (!is.data.frame(df) || !cn %in% names(df)) next
    x <- df[[cn]]
    if (!is.character(x) && !is.factor(x)) next
    x <- trimws(as.character(x))
    x[!nzchar(x)] <- NA
    u <- unique(x[!is.na(x)])
    num <- if (length(u)) .answer_numbers(u)
    if (is.null(num)) next
    num[!is.finite(num)] <- NA
    y <- num[match(x, u)]
    if (!any(!is.na(y))) next
    df[[cn]] <- y
    previews[[f]] <- df
    v <- y[!is.na(y)]
    set(r, "min", min(v)); set(r, "max", max(v))
    set(r, "mean", mean(v)); set(r, "sd", if (length(v) > 1) stats::sd(v) else NA)
    set(r, "n_unique", length(unique(v)))
    set(r, "whole", all(v == floor(v)))
    set(r, "representation", "numeric")
  }
  list(previews = previews, columns = columns_df)
}

codebook_identify_scales <- function(previews, labels_df, model, params,
                                     paper = NULL, max_calls = 40L,
                                     text_scales = NULL) {
  lbl_key <- paste(labels_df$source_file, labels_df$column_name, sep = "\x01")
  label_of <- function(file, col) {
    i <- match(paste(file, col, sep = "\x01"), lbl_key)
    if (is.na(i)) return(NA_character_)
    labels_df$label[i]
  }
  file_paper_id <- if ("paper_id" %in% names(labels_df))
    stats::setNames(labels_df$paper_id, labels_df$source_file) else
    stats::setNames(character(0), character(0))
  paper_for_file <- function(file) {
    pid <- unname(file_paper_id[file])
    if (is.na(pid) || !.is_paper_list(paper)) return(paper)
    paper[[pid]]
  }
  # Checked per-file below (paper_for_file(rep_file)), not once here: on a
  # paperlist run, bare `paper` is never a single scivrs_paper object, so
  # gating on .is_paper(paper) here would always be FALSE and silently skip
  # manuscript-text scale identification for every corpus run.
  have_paper_text_for <- function(file) {
    p <- paper_for_file(file)
    .is_paper(p) && !is.null(p$text) && nrow(p$text) > 0
  }

  # Scales the paper names outright. Offering these as candidates lets the model
  # CONFIRM a stated instrument — far more reliable than guessing from item
  # wording — so they lift identifications to high confidence when the columns
  # match. Two sources, unioned:
  #   text_scales — the manuscript read by an LLM (passed in; already computed
  #     once for the report warning, so this costs no extra call). Finds
  #     instruments no dictionary holds, e.g. a scale the authors built.
  #   .scan_paper_for_scales — dictionary regex. Kept as a floor: it still works
  #     with llm_use(FALSE), and catches a dictionary instrument the LLM omitted.
  llm_named <- if (!is.null(text_scales) && nrow(text_scales)) {
    text_scales$scale_name
  } else {
    character(0)
  }
  # Computed per-file inside the loop below (paper_scales_for()), not once
  # here: on a paperlist run there is no single `paper` to scan, and each
  # file's candidate list should come from its OWN paper's text only.
  paper_scales_for <- function(file) {
    if (!have_paper_text_for(file)) return(character(0))
    union(llm_named, .scan_paper_for_scales(paper_for_file(file)))
  }

  # Per file: the Likert-eligible columns (flattened across blocks) and their
  # wording, plus a signature (ordered column names) for cross-file dedup.
  file_items <- list()
  for (file in names(previews)) {
    df <- previews[[file]]
    if (is.null(df) || ncol(df) < .scale_min_items) next
    cols <- unlist(.detect_scale_blocks(df), use.names = FALSE)
    if (length(cols) == 0) next
    nms  <- names(df)[cols]
    labs <- vapply(nms, function(cn) label_of(file, cn), character(1))
    file_items[[file]] <- list(
      nms = nms, labs = labs,
      sig = paste(nms, collapse = "\x1f"))
  }
  n_detected <- length(file_items)
  if (n_detected == 0) {
    res <- data.frame(source_file = character(), column_name = character(),
                      scale = character(), confidence = character())
    attr(res, "llm_model") <- NA_character_
    attr(res, "n_detected") <- 0L; attr(res, "n_skipped") <- 0L
    return(res)
  }

  # The model returns an array: one entry per scale it finds in the file.
  type_spec <- ellmer::type_object(
    scales = ellmer::type_array(
      ellmer::type_object(
        scale = ellmer::type_string(
          "Common published name of the instrument these items form (e.g. 'PANAS', 'Rosenberg Self-Esteem Scale')."),
        confidence = ellmer::type_string("high, medium, or low."),
        columns = ellmer::type_array(
          ellmer::type_string("An exact item column name belonging to this scale."))
      )
    )
  )
  prompt <- paste(
    "You are given the survey-item columns of one data file, each as",
    "'<number>. <variable_name>: <item wording>' (wording omitted when unknown).",
    "Split these columns into the distinct psychometric scales they form, and",
    "name each scale. For every scale you recognise, return its common published",
    "name (e.g. PANAS, Rosenberg Self-Esteem Scale, Big Five Inventory, SVO",
    "Slider), a confidence, and the exact list of its member column names.",
    "Base identification on: the item wording; a well-known variable-name prefix",
    "(RSE, PANAS, BFI, PSS, DOS); and \u2014 most reliably \u2014 any instruments named in",
    "the paper's text or sentences provided below. When the paper names an",
    "instrument and the items plausibly match it, confirm that instrument.",
    "",
    "Only report a scale you are REASONABLY CERTAIN of: use confidence 'high'",
    "when the paper names the instrument or the items are an unmistakable match,",
    "'medium' when the name/wording strongly implies a specific published",
    "instrument, and DO NOT report the scale at all (omit it) when you would only",
    "be guessing. Never invent a scale for generic names like Q1, V3, item5, and",
    "never report 'low' confidence \u2014 omit those instead."
  )

  # Deduplicate by signature: identify once per distinct survey layout.
  sigs      <- vapply(file_items, function(x) x$sig, character(1))
  uniq_sigs <- unique(sigs)

  # Which signatures actually have a basis to identify (would cost an LLM call)?
  # A signature with no wording and only generic names is skipped for free.
  has_basis <- function(sig) {
    it  <- file_items[[names(file_items)[sigs == sig][[1]]]]
    prefixes    <- vapply(it$nms, .scale_name_prefix, character(1))
    has_wording <- sum(!is.na(it$labs) & nzchar(it$labs)) >= 2L
    all_generic <- all(!nzchar(prefixes) |
                       grepl("^(v|q|x|col|var|item|value)$", prefixes))
    has_wording || !all_generic
  }
  callable_sigs <- Filter(has_basis, uniq_sigs)
  n_skipped     <- length(uniq_sigs) - length(callable_sigs)

  # Upfront gate: if identifying every distinct survey layout would exceed the
  # call budget, skip the whole scale tier (do not identify a partial subset).
  if (length(callable_sigs) > max_calls) {
    res <- data.frame(source_file = character(), column_name = character(),
                      scale = character(), confidence = character())
    attr(res, "llm_model")  <- NA_character_
    attr(res, "n_detected") <- n_detected
    attr(res, "n_skipped")  <- n_skipped
    attr(res, "gated")      <- cap_gate_count(
      length(callable_sigs), "codebook_max_calls", max_calls,
      "survey layout", context = "scale identification", action = "identify")
    attr(res, "n_needed")   <- length(callable_sigs)
    return(res)
  }

  out <- list(); model_used <- NA_character_

  for (sig in callable_sigs) {
    files_here <- names(file_items)[sigs == sig]
    rep_file   <- files_here[[1]]
    it <- file_items[[rep_file]]
    nms <- it$nms; labs <- it$labs

    prefixes <- vapply(nms, .scale_name_prefix, character(1))

    items   <- ifelse(!is.na(labs) & nzchar(labs), paste0(nms, ": ", labs), nms)
    listing <- paste(seq_along(items), items, sep = ". ", collapse = "\n")

    # Paper context: sentences from the manuscript that mention this block's
    # variable-name prefix or its distinctive item words. The Methods section
    # usually names the instrument outright ("the 20-item PANAS ..."), which
    # lets the model confirm rather than guess. Only when a paper is available.
    ctx <- if (have_paper_text_for(rep_file))
      .scale_paper_context(paper_for_file(rep_file), prefixes, labs) else character(0)
    paper_scales <- paper_scales_for(rep_file)
    text_in <- listing
    if (length(paper_scales) > 0)
      text_in <- paste0(
        text_in,
        "\n\nInstruments named in the paper's text (candidates to confirm if the",
        " items match one of them): ", paste(paper_scales, collapse = ", "))
    if (length(ctx) > 0)
      text_in <- paste0(
        text_in,
        "\n\nRelevant sentences from the paper (may name the instrument):\n",
        paste("-", ctx, collapse = "\n"))

    resp <- tryCatch(
      llm(text = data.frame(text = text_in), text_col = "text",
          system_prompt = prompt, type = type_spec, model = model,
          params = params, phase = "Identifying scales"),
      error = function(e) NULL)
    resp <- .strip_llm_wrapper(resp, "scales")
    if (is.null(resp) || nrow(resp) == 0 || !"scale" %in% names(resp)) next
    if (is.na(model_used)) model_used <- attr(resp, "llm")$model %||% NA_character_

    for (k in seq_len(nrow(resp))) {
      scale <- trimws(as.character(resp$scale[[k]]))
      conf  <- tolower(trimws(as.character(resp$confidence[[k]] %||% "")))
      # A model may return an array entry with a missing scale/confidence
      # (nzchar(NA) is NA, which would error the `if`); treat NA as empty/skip.
      if (is.na(scale)) scale <- ""
      if (is.na(conf))  conf  <- ""
      if (!nzchar(scale) || tolower(scale) %in% c("unknown", "unclear", "na") ||
          conf == "low")
        next
      cols_k <- resp$columns[[k]]
      cols_k <- as.character(unlist(cols_k))
      cols_k <- cols_k[cols_k %in% nms]                 # only real columns
      if (length(cols_k) < .scale_min_items) next       # ignore tiny fragments
      # Corroboration: if the identified scale name (or its acronym) appears in
      # the retrieved paper sentences OR matches an instrument the regex scan
      # found named in the paper, the manuscript itself names this instrument —
      # promote to high confidence.
      final_conf <- if (nzchar(conf)) conf else "medium"
      if ((length(ctx) > 0 && .scale_name_in_text(scale, ctx)) ||
          (length(paper_scales) > 0 && .scale_name_in_text(scale, paper_scales)))
        final_conf <- "high"
      # Apply this identification to EVERY file sharing the signature.
      for (f in files_here)
        out[[length(out) + 1L]] <- data.frame(
          source_file = f, column_name = cols_k,
          scale = scale, confidence = final_conf)
    }
  }

  res <- if (length(out) > 0) dplyr::bind_rows(out) else
    data.frame(source_file = character(), column_name = character(),
               scale = character(), confidence = character())
  attr(res, "llm_model")  <- model_used
  attr(res, "n_detected") <- n_detected
  attr(res, "n_skipped")  <- n_skipped
  res
}

# LLM tiers 2+3: fuzzy-match still-unlabelled columns to still-unmatched codebook
# variables, and merge conflicting label definitions into a canonical label.
# Returns list(labels_df, n_matched, n_merged, model).
codebook_match_llm <- function(labels_df, columns_df, codebook_vars_df,
                               model, params, max_calls = 40L) {
  n_matched <- 0L
  n_merged  <- 0L
  model_used <- NA_character_
  gates <- character(0)
  norm_col <- normalize_varname(labels_df$column_name)

  # Each tier counts its requests first and is skipped whole when it needs more
  # than max_calls (cap_gate_count()), like the other LLM tiers of
  # codebook_check: without this, a deposit of 59 data files with 7,096
  # unlabelled column names and 13,753 codebook variables asked for one request
  # per 50 x 50 block, about 39,000 requests (two days on a GPU), nearly all
  # answered with no match.

  # Tier: merge conflicting definitions.
  # Grouped by paper_id + column_name, not column_name alone: two different
  # papers can share a column name (e.g. "age"), and without paper_id in the
  # key, idx1 below would pick just the FIRST paper's row across the whole
  # corpus and apply its resolved label to every other paper's same-named
  # column too.
  conflict_idx <- which(labels_df$label_status == "conflicting_definition")
  if (length(conflict_idx) > 0) {
    conflict_keys <- paste(labels_df$paper_id[conflict_idx],
                           labels_df$column_name[conflict_idx], sep = "\x01")
    conflict_cols <- unique(conflict_keys)
    gate <- cap_gate_count(length(conflict_cols), "codebook_max_calls", max_calls,
                           "column with conflicting labels",
                           context = "label merging", action = "merge")
    if (!is.null(gate)) {
      gates <- c(gates, gate)
      conflict_cols <- character(0)
    }
    type_spec <- ellmer::type_object(
      equivalent = ellmer::type_boolean("Whether all labels describe the same construct"),
      canonical  = ellmer::type_string("Best single label if equivalent, else empty",
                                        required = FALSE)
    )
    prompt <- paste(
      "You are reviewing whether multiple label definitions for the same variable in a",
      "psychology dataset describe the same construct. If they do, return equivalent=true and",
      "the most human-readable single label as canonical; otherwise equivalent=false."
    )
    for (key in conflict_cols) {
      match_pos <- conflict_idx[conflict_keys == key]
      idx1 <- match_pos[1]
      cn <- labels_df$column_name[idx1]
      labs <- strsplit(labels_df$label[idx1], " | ", fixed = TRUE)[[1]]
      txt <- sprintf("Column: %s\nCandidate labels:\n%s", cn,
                     paste0("- ", labs, collapse = "\n"))
      resp <- tryCatch(
        llm(text = data.frame(text = txt), text_col = "text",
            system_prompt = prompt, type = type_spec, model = model,
            params = params, phase = "Matching codebook columns"),
        error = function(e) NULL
      )
      if (is.null(resp) || nrow(resp) == 0) next
      if (is.na(model_used)) model_used <- attr(resp, "llm")$model %||% NA_character_
      if (!isTRUE(resp$equivalent[1])) next
      canonical <- resp$canonical[1] %||% ""
      if (is.na(canonical) || !nzchar(canonical)) next
      apply_idx <- match_pos
      labels_df$label[apply_idx]        <- canonical
      labels_df$label_status[apply_idx] <- "labelled"
      labels_df$label_method[apply_idx] <- "merged_llm"
      n_merged <- n_merged + length(apply_idx)
    }
  }

  # Tier: fuzzy-match unlabelled columns to unmatched codebook variables.
  # Run once PER PAPER (the for (pid in ...) loop below), not once across the
  # whole labels_df/codebook_vars_df: unlab_cols and unmatched_vars would
  # otherwise span every paper in a paperlist run, and the match-back at
  # "rows <- which(norm_col == pnc & ...)" keys only on normalised name, so a
  # column named e.g. "age" in one paper could get fuzzy-matched to a
  # different paper's "age" codebook variable. The batching/prompt logic
  # inside is unchanged from before -- only the paper_id scoping is new.
  # The columns and codebook variables of each paper are worked out first, so
  # the requests of all papers can be counted before any is sent. (A paper's
  # sets do not change when another paper's columns get labels.)
  fuzzy_sets <- function(pid) {
    # %in%, not ==: a local folder checked without a paper has paper_id NA
    # (#651), and NA == NA selects nothing
    labels_paper_idx <- which(labels_df$paper_id %in% pid)
    cbk_paper_idx    <- which(codebook_vars_df$paper_id %in% pid)
    documented <- labels_df$label_status %in% c("labelled", "llm")
    unlabelled_idx <- labels_paper_idx[labels_df$label_status[labels_paper_idx] == "unlabelled"]
    matched_norm <- unique(normalize_varname(
      labels_df$codebook_variable[documented & labels_df$paper_id %in% pid &
                                  !is.na(labels_df$codebook_variable)]
    ))
    unmatched_vars <- codebook_vars_df[
      cbk_paper_idx[!normalize_varname(codebook_vars_df$codebook_variable[cbk_paper_idx]) %in% matched_norm],
      , drop = FALSE
    ]
    # A codebook variable without a label does not label a column, as in the
    # match by name (match_column_labels()): 2,403 of the 2,533 columns this
    # step matched in the Meta-Psychology run got no label and still counted
    # as documented (#695, point 32)
    unmatched_vars <- unmatched_vars[!is.na(unmatched_vars$label) &
                                       nzchar(trimws(as.character(unmatched_vars$label))), , drop = FALSE]
    n_cols <- length(unique(labels_df$column_name[unlabelled_idx]))
    list(unlabelled_idx = unlabelled_idx, unmatched_vars = unmatched_vars,
         n_requests = ceiling(n_cols / 50) * ceiling(nrow(unmatched_vars) / 50))
  }
  paper_ids_here <- unique(labels_df$paper_id)
  sets <- lapply(paper_ids_here, fuzzy_sets)
  n_requests <- sum(vapply(sets, function(s) s$n_requests, numeric(1)))
  gate <- cap_gate_count(n_requests, "codebook_max_calls", max_calls,
                         "request", context = "matching unlabelled columns to codebook variables",
                         action = "send")
  if (!is.null(gate)) {
    gates <- c(gates, gate)
    sets <- list()
  }
  for (si in seq_along(sets)) {
  unlabelled_idx <- sets[[si]]$unlabelled_idx
  unmatched_vars <- sets[[si]]$unmatched_vars

  if (length(unlabelled_idx) > 0 && nrow(unmatched_vars) > 0) {
    unlab_cols <- unique(labels_df$column_name[unlabelled_idx])
    # Object-wrapped array (see note above): gpt-oss-20b 400s on a bare array.
    type_spec <- ellmer::type_object(
      matches = ellmer::type_array(
        ellmer::type_object(
          column_name       = ellmer::type_string("Exact column name from the data list"),
          codebook_variable = ellmer::type_string("Exact variable name from the codebook list")
        )
      )
    )
    prompt <- paste(
      "You are matching data column names to codebook variable names for a psychology dataset.",
      "Return only confident pairings referring to the same construct (abbreviations, naming",
      "conventions, underscores vs spaces). Do not guess; both names must appear verbatim in",
      "the lists provided."
    )
    norm_unmatched <- normalize_varname(unmatched_vars$codebook_variable)

    # Batch both sides so a large repo (hundreds of unlabelled columns and/or
    # codebook variables) never sends one oversized request -> HTTP 400. Each
    # call pairs a block of columns against a block of codebook variables; the
    # response indices are validated against the verbatim names anyway, so the
    # cross-batch product still matches correctly.
    col_batches <- split(seq_along(unlab_cols),
                         ceiling(seq_along(unlab_cols) / 50))
    var_batches <- split(seq_len(nrow(unmatched_vars)),
                         ceiling(seq_len(nrow(unmatched_vars)) / 50))

    for (ci in col_batches) {
      cols_b <- unlab_cols[ci]
      for (vi in var_batches) {
        vars_b <- unmatched_vars$codebook_variable[vi]
        txt <- paste0(
          "Data columns (unlabelled):\n",
          paste(seq_along(cols_b), cols_b, sep = ". ", collapse = "\n"),
          "\n\nCodebook variables (unmatched):\n",
          paste(seq_along(vars_b), vars_b, sep = ". ", collapse = "\n")
        )
        resp <- tryCatch(
          llm(text = data.frame(text = txt), text_col = "text",
              system_prompt = prompt, type = type_spec, model = model,
              params = params, phase = "Matching codebook columns"),
          error = function(e) NULL
        )
        resp <- .strip_llm_wrapper(resp, "matches")
        if (is.null(resp) || nrow(resp) == 0 ||
            !all(c("column_name", "codebook_variable") %in% names(resp))) next
        if (is.na(model_used)) model_used <- attr(resp, "llm")$model %||% NA_character_
        for (k in seq_len(nrow(resp))) {
          pnc <- normalize_varname(resp$column_name[k])
          pnv <- normalize_varname(resp$codebook_variable[k])
          if (!pnc %in% norm_col[unlabelled_idx] || !pnv %in% norm_unmatched) next
          var_row <- which(norm_unmatched == pnv)[1]
          # only the columns still without a label: a column matched in an
          # earlier batch was matched again, and counted twice
          rows <- unlabelled_idx[norm_col[unlabelled_idx] == pnc &
                                   labels_df$label_status[unlabelled_idx] == "unlabelled"]
          if (length(rows) == 0 || is.na(var_row)) next
          labels_df$label[rows]             <- unmatched_vars$label[var_row]
          labels_df$codebook_variable[rows] <- unmatched_vars$codebook_variable[var_row]
          labels_df$label_source[rows]      <- unmatched_vars$codebook_source[var_row]
          labels_df$label_status[rows]      <- "llm"
          labels_df$label_method[rows]      <- "llm"
          n_matched <- n_matched + length(rows)
        }
      }
    }
  }
  } # end for (si in seq_along(sets)): one paper each

  list(labels_df = labels_df, n_matched = n_matched, n_merged = n_merged,
       model = model_used, gates = gates)
}
